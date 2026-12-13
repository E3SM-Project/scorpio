/** @file
 * Utility functions for Asynchronous I/O using HDF5
 */

#include <iostream>
#include <cassert>
#include <cstring>
#include <cstdlib>
#include <string>
#include <numeric>
#include <functional>
#include <vector>

extern "C"{

#include <pio_config.h>
#include <stdio.h>
#include <stdbool.h>
#include <stdarg.h>
#if PIO_ENABLE_LOGGING
#include <unistd.h>
#endif /* PIO_ENABLE_LOGGING */
#include <pio.h>
} // extern "C"
#include "pio_timer.h"
#include <pio_internal.h>
#include "spio_async_op.hpp"
#include "spio_async_utils.hpp"
#include "spio_async_tpool.hpp"
#include "spio_file_mvcache.h"
#include "spio_dbg_utils.hpp"
#include "spio_dt_converter.hpp"
#include "spio_hdf5_utils.hpp"
#include "spio_async_tcomm.hpp"
#include "spio_iosys_utils.hpp"
#include "pio_rearr_contig.hpp"

struct Hdf5_create_info{
  file_desc_t *file;
  std::string fname;
};

struct Hdf5_def_var_info{
  file_desc_t *file;
  std::string vname;
  nc_type xtype;
  int ndims;
  std::vector<int> dimids;
  int varid;
};

struct Hdf5_put_att_info{
  file_desc_t *file;
  int varid;
  std::string aname;
  nc_type atype;
  PIO_Offset alen;
  void *abuf;
};

struct Hdf5_enddef_info{
  file_desc_t *file;
};

struct Hdf5_put_var_info{
  file_desc_t *file;
  int varid;
  std::vector<PIO_Offset> start;
  std::vector<PIO_Offset> count;
  std::vector<PIO_Offset> stride;
  nc_type xtype;
  PIO_Offset vbuf_sz;
  void *vbuf;
};

struct Hdf5_set_frame_info{
  file_desc_t *file;
  int varid;
  int frame;
};

struct Hdf5_wcache{
  file_desc_t *file;
  int nvars;
  int fndims;
  std::vector<int> varids;
  std::shared_ptr<io_desc_t> iodesc;
  std::vector<int> frame;

  /* FIXME: Since wcache is only used by async write ops we can
   * directly use the async I/O desc info from iodesc, without
   * caching io_desc_info from the caller
   */
  /* Cache the io_desc_info from the caller, i.e., sync/async I/O desc
   * info returned by  iodesc->select_io_desc_info(), to determine if
   * the call is sync/async. The async write with async I/O desc is
   * currently only implemented for HDF5[C] + PIO_REARR_CONTIG
   *
   * io_desc_info is not owned by wcache
   */
  io_desc_info_t *io_desc_info;

  bool wr_fillbuf;
  void *iobuf;
  std::size_t iobuf_sz;
  void *fillbuf;
  std::size_t fillbuf_sz;

  Hdf5_wcache(file_desc_t *file, int nvars, int fndims,
    const int *varids, std::shared_ptr<io_desc_t> iodesc, bool wr_fillbuf, const int *frame);
  ~Hdf5_wcache();
};

Hdf5_wcache::Hdf5_wcache(file_desc_t *file, int nvars, int fndims,
  const int *varids, std::shared_ptr<io_desc_t> iodesc, bool wr_fillbuf, const int *frame):
    file(file), nvars(nvars), fndims(fndims), iodesc(iodesc),
    io_desc_info(NULL),
    wr_fillbuf(wr_fillbuf), iobuf(NULL), iobuf_sz(0),
    fillbuf(NULL), fillbuf_sz(0)
{
  assert(file && (nvars > 0) && (fndims > 0) && varids && iodesc);

  /* Cache varids and frames (one frame, the frame being written,
   * for each varid)
   */
  this->varids.resize(nvars);
  std::copy(varids, varids + nvars, this->varids.begin());

  if(frame){
    this->frame.resize(nvars);
    std::copy(frame, frame + nvars, this->frame.begin());
  }

  /* FIXME: Copy/init iobuf and fillbuf here */
}

Hdf5_wcache::~Hdf5_wcache()
{
  /* Don't delete cached iodesc ptr (we don't own it) */

  if(iobuf) { brel(iobuf); iobuf = NULL; }
  if(fillbuf) { brel(fillbuf); fillbuf = NULL; }
}

/* Global vars */
std::atomic<int> SPIO_Util::GVars::npend_hdf5_async_ops;

#ifdef _HDF5
namespace Util{
  /* Each variable writes out one or more regions of data. However all variables have the
   * same I/O decomposition and write the same regions (within the variable) of data. The
   * region info is the same across all variables
   * Note: Different variables (among nvars variables) could be writing out different
   * timesteps/records (while still writing the same region - within the record)
   */
  struct RInfo{
    /* The starts(:) for this region - local to this process */
    std::vector<hsize_t> starts;
    /* The counts(:) for this region - local to this process */
    std::vector<hsize_t> counts;
    /* Total number of elements written out, locally, for this region */
    std::size_t nelems;
  };
} // namespace Util

/* Update the the start frame for all regions in reg_infos, based on the variable's current frame */
static inline void update_reg_infos_start_frame(std::vector<Util::RInfo> &reg_infos, const var_desc_t *vdesc, const int frame)
{
  /* If the variable has records/frames then update the starts(:) to the provided frame/record number */
  if(vdesc->record >= 0){
    for(std::vector<Util::RInfo>::iterator iter = reg_infos.begin(); iter != reg_infos.end(); ++iter){
      assert(iter->starts.size() > 0);
      iter->starts[0] = frame;
    }
  }
}

void spio_iosys_async_op_hdf5_create_free(void *pdata)
{
  //SPIO_Util::Dbg_Util::Stdout_logger(__func__);
  if(pdata){
    delete(static_cast<Hdf5_create_info *>(pdata));
  }
}

int spio_iosys_async_op_hdf5_create(void *pdata)
{
  int ret = PIO_NOERR;

  Hdf5_create_info *cinfo = static_cast<Hdf5_create_info *>(pdata);

  assert(cinfo && cinfo->file && cinfo->file->iosystem);
  //SPIO_Util::Dbg_Util::Stdout_logger(std::string(__func__) + cinfo->fname);

  ret = spio_hdf5_create(cinfo->file->iosystem, cinfo->file, cinfo->fname.c_str());

  cinfo->file->npend_ops--;
  SPIO_Util::GVars::npend_hdf5_async_ops--;

  return ret;
}

int spio_iosys_async_hdf5_create_op_add(file_desc_t *file, const char *filename)
{
  int ret = PIO_NOERR;

  assert(file && file->iosystem && filename);

  iosystem_desc_t *ios = file->iosystem;

  if(!SPIO_Util::Iosys_Util::is_file_owning_io_proc(ios, file)){
    return PIO_NOERR;
  }

  Hdf5_create_info *cinfo = new Hdf5_create_info{file, filename};

  /* Create async task */
  SPIO_Util::Async_op op = {SPIO_Util::Async_op::Op_type::SPIO_ASYNC_HDF5_CREATE_OP,
                            static_cast<void *>(cinfo),
                            spio_iosys_async_op_hdf5_create,
                            pio_async_poke_func_unavail,
                            spio_iosys_async_op_hdf5_create_free};

  /* One more pending op using this iodesc & file */
  file->npend_ops++;
  SPIO_Util::GVars::npend_hdf5_async_ops++;

  /* Get the mt queue and queue the async task */
  ret = pio_async_tpool_op_add(op);
  if(ret != PIO_NOERR){
    LOG((1, "Adding file pending ops to tpool failed, ret = %d", ret));
    return pio_err(ios, NULL, ret, __FILE__, __LINE__,
                    "Internal error while adding asynchronous pending operation (to create file = %s) to the thread pool (iosystem = %d). Adding the asynchronous operation failed", filename, ios->iosysid);
  }

  return PIO_NOERR;
}

void spio_iosys_async_op_hdf5_def_var_free(void *pdata)
{
  //SPIO_Util::Dbg_Util::Stdout_logger(__func__);
  if(pdata){
    delete(static_cast<Hdf5_def_var_info *>(pdata));
  }
}

int spio_iosys_async_op_hdf5_def_var(void *pdata)
{
  int ret = PIO_NOERR;

  Hdf5_def_var_info *def_var_info = static_cast<Hdf5_def_var_info *>(pdata);
  //SPIO_Util::Dbg_Util::Stdout_logger(std::string(__func__) + ": fname = " + def_var_info->file->fname + ", vname: " + def_var_info->vname);

  assert(def_var_info && def_var_info->file && def_var_info->file->iosystem);

  ret = spio_hdf5_def_var(def_var_info->file->iosystem, def_var_info->file,
          def_var_info->vname.c_str(), def_var_info->xtype, def_var_info->ndims,
          def_var_info->dimids.data(), def_var_info->varid);

  def_var_info->file->npend_ops--;
  SPIO_Util::GVars::npend_hdf5_async_ops--;

  return ret;
}

int spio_iosys_async_hdf5_def_var_op_add(file_desc_t *file, const char *name,
      nc_type xtype, int ndims, const int *dimidsp, int varid)
{
  int ret = PIO_NOERR;

  assert(file && file->iosystem && name);

  iosystem_desc_t *ios = file->iosystem;

  if(!SPIO_Util::Iosys_Util::is_file_owning_io_proc(ios, file)){
    return PIO_NOERR;
  }

  Hdf5_def_var_info *def_var_info = new Hdf5_def_var_info{file, name, xtype, ndims,
                                  {dimidsp, dimidsp + ndims}, varid};

  /* Create async task */
  SPIO_Util::Async_op op = {SPIO_Util::Async_op::Op_type::SPIO_ASYNC_HDF5_DEF_VAR_OP,
                            static_cast<void *>(def_var_info),
                            spio_iosys_async_op_hdf5_def_var,
                            pio_async_poke_func_unavail,
                            spio_iosys_async_op_hdf5_def_var_free};

  /* One more pending op using this iodesc & file */
  file->npend_ops++;
  SPIO_Util::GVars::npend_hdf5_async_ops++;

  /* Get the mt queue and queue the async task */
  ret = pio_async_tpool_op_add(op);
  if(ret != PIO_NOERR){
    LOG((1, "Adding file pending ops to tpool failed, ret = %d", ret));
    return pio_err(ios, NULL, ret, __FILE__, __LINE__,
                    "Internal error while adding asynchronous pending operation (to define var = %s, in file = %s) to the thread pool (iosystem = %d). Adding the asynchronous operation failed", name, pio_get_fname_from_file(file), ios->iosysid);
  }

  return PIO_NOERR;
}

void spio_iosys_async_op_hdf5_put_att_free(void *pdata)
{
  //SPIO_Util::Dbg_Util::Stdout_logger(__func__);
  if(pdata){
    Hdf5_put_att_info *info = static_cast<Hdf5_put_att_info *>(pdata);
    free(info->abuf);
    delete(info);
  }
}

int spio_iosys_async_op_hdf5_put_att(void *pdata)
{
  int ret = PIO_NOERR;

  Hdf5_put_att_info *info = static_cast<Hdf5_put_att_info *>(pdata);

  assert(info && info->file && info->file->iosystem);
  assert((info->varid >= 0) || (info->varid == PIO_GLOBAL));
  assert(info->alen >= 0);
  //SPIO_Util::Dbg_Util::Stdout_logger(std::string(__func__) + ": fname = " + info->file->fname + ", aname: " + info->aname);

  ret = spio_hdf5_put_att(info->file->iosystem, info->file,
          info->varid, info->aname.c_str(), info->atype,
          info->alen, info->abuf);

  info->file->npend_ops--;
  SPIO_Util::GVars::npend_hdf5_async_ops--;

  return ret;
}

int spio_iosys_async_hdf5_put_att_op_add(file_desc_t *file, int varid,
      const char *aname, nc_type atype, PIO_Offset alen, const void *abuf)
{
  int ret = PIO_NOERR;

  assert(file && file->iosystem && aname && (alen >= 0) && ((alen == 0) || abuf));
  assert((varid >= 0) || (varid = PIO_GLOBAL));

  iosystem_desc_t *ios = file->iosystem;

  if(!SPIO_Util::Iosys_Util::is_file_owning_io_proc(ios, file)){
    return PIO_NOERR;
  }

  void *buf = malloc(alen * spio_get_nc_type_size(atype));
  if(buf == NULL){
    return pio_err(ios, file, PIO_ENOMEM, __FILE__, __LINE__,
                      "Queuing asynchronous op/task for writing attribute (%s, variable=%s, file=%s) using PIO_IOTYPE_HDF5x failed. Unable to allocate memory (%lld bytes) for caching attribute value", aname, pio_get_vname_from_file(file, varid), pio_get_fname_from_file(file), static_cast<long long int>(alen));
  }

  memcpy(buf, abuf, alen * spio_get_nc_type_size(atype));

  Hdf5_put_att_info *info = new Hdf5_put_att_info{file, varid, aname, atype, alen, buf};

  /* Create async task */
  SPIO_Util::Async_op op = {SPIO_Util::Async_op::Op_type::SPIO_ASYNC_HDF5_PUT_ATT_OP,
                            static_cast<void *>(info),
                            spio_iosys_async_op_hdf5_put_att,
                            pio_async_poke_func_unavail,
                            spio_iosys_async_op_hdf5_put_att_free};

  /* One more pending op using this iodesc & file */
  file->npend_ops++;
  SPIO_Util::GVars::npend_hdf5_async_ops++;

  /* Get the mt queue and queue the async task */
  ret = pio_async_tpool_op_add(op);
  if(ret != PIO_NOERR){
    LOG((1, "Adding file pending ops to tpool failed, ret = %d", ret));
    return pio_err(ios, NULL, ret, __FILE__, __LINE__,
                    "Internal error while adding asynchronous pending operation (to define attribute = %s, for var = %s in file = %s) to the thread pool (iosystem = %d). Adding the asynchronous operation failed", aname, pio_get_vname_from_file(file, varid), pio_get_fname_from_file(file), ios->iosysid);
  }

  return PIO_NOERR;
}

void spio_iosys_async_op_hdf5_enddef_free(void *pdata)
{
  //SPIO_Util::Dbg_Util::Stdout_logger(__func__);
  if(pdata){
    delete(static_cast<Hdf5_enddef_info *>(pdata));
  }
}

int spio_iosys_async_op_hdf5_enddef(void *pdata)
{
  int ret = PIO_NOERR;

  Hdf5_enddef_info *info = static_cast<Hdf5_enddef_info *>(pdata);

  assert(info && info->file && info->file->iosystem);
  //SPIO_Util::Dbg_Util::Stdout_logger(std::string(__func__) + ": fname = " + info->file->fname);

  ret = spio_hdf5_enddef(info->file->iosystem, info->file);

  info->file->npend_ops--;
  SPIO_Util::GVars::npend_hdf5_async_ops--;

  return ret;
}

int spio_iosys_async_hdf5_enddef_op_add(file_desc_t *file)
{
  int ret = PIO_NOERR;

  assert(file && file->iosystem);

  iosystem_desc_t *ios = file->iosystem;

  if(!SPIO_Util::Iosys_Util::is_file_owning_io_proc(ios, file)){
    return PIO_NOERR;
  }

  Hdf5_enddef_info *info = new Hdf5_enddef_info{file};

  /* Create async task */
  SPIO_Util::Async_op op = {SPIO_Util::Async_op::Op_type::SPIO_ASYNC_HDF5_ENDDEF_OP,
                            static_cast<void *>(info),
                            spio_iosys_async_op_hdf5_enddef,
                            pio_async_poke_func_unavail,
                            spio_iosys_async_op_hdf5_enddef_free};

  /* One more pending op using this file */
  file->npend_ops++;
  SPIO_Util::GVars::npend_hdf5_async_ops++;

  /* Get the mt queue and queue the async task */
  ret = pio_async_tpool_op_add(op);
  if(ret != PIO_NOERR){
    LOG((1, "Adding file pending ops to tpool failed, ret = %d", ret));
    return pio_err(ios, NULL, ret, __FILE__, __LINE__,
                    "Internal error while adding asynchronous pending operation (to end define mode in file = %s) to the thread pool (iosystem = %d). Adding the asynchronous operation failed", pio_get_fname_from_file(file), ios->iosysid);
  }

  return PIO_NOERR;
}

void spio_iosys_async_op_hdf5_put_var_free(void *pdata)
{
  //SPIO_Util::Dbg_Util::Stdout_logger(__func__);
  if(pdata){
    Hdf5_put_var_info *info = static_cast<Hdf5_put_var_info *>(pdata);
    free(info->vbuf);
    delete(info);
  }
}

int spio_iosys_async_op_hdf5_put_var(void *pdata)
{
  int ret = PIO_NOERR;

  Hdf5_put_var_info *info = static_cast<Hdf5_put_var_info *>(pdata);

  assert(info && info->file && info->file->iosystem);
  assert((info->varid >= 0) || (info->varid == PIO_GLOBAL));
  //SPIO_Util::Dbg_Util::Stdout_logger(std::string(__func__) + ": fname = " + info->file->fname + ", varid=" + std::to_string(info->varid));

  ret = spio_hdf5_put_var(info->file->iosystem, info->file,
          info->varid,
          (!info->start.empty()) ? (info->start.data()) : NULL,
          (!info->count.empty()) ? (info->count.data()) : NULL,
          (!info->stride.empty()) ? (info->stride.data()) : NULL,
          info->xtype, info->vbuf);

  info->file->npend_ops--;
  SPIO_Util::GVars::npend_hdf5_async_ops--;

  return ret;
}

int spio_iosys_async_hdf5_put_var_op_add(file_desc_t *file, int varid,
      const PIO_Offset *start, const PIO_Offset *count, const PIO_Offset *stride,
      nc_type xtype, const void *vbuf)
{
  int ret = PIO_NOERR;

  assert(file && file->iosystem && (varid >= 0) && vbuf);

  iosystem_desc_t *ios = file->iosystem;

  if(!SPIO_Util::Iosys_Util::is_file_owning_io_proc(ios, file)){
    return PIO_NOERR;
  }

  int ndims = file->hdf5_vars[varid].ndims;
  PIO_Offset vbuf_sz = 0;
  if(count){
    vbuf_sz = std::accumulate(count, count + ndims, 1, std::multiplies<PIO_Offset>());
  }
  else{
    int *dimids = file->hdf5_vars[varid].hdf5_dimids;
    vbuf_sz = std::accumulate(dimids, dimids + ndims, 1,
                [file](PIO_Offset acc_sz, const int &dimid){
                  return acc_sz * file->hdf5_dims[dimid].len;
                });
  }

  vbuf_sz *= spio_get_nc_type_size(xtype);

  void *buf = malloc(vbuf_sz);
  if(buf == NULL){
    return pio_err(ios, file, PIO_ENOMEM, __FILE__, __LINE__,
                      "Queuing asynchronous op/task for writing variable(%s, varid=%d, file=%s) using PIO_IOTYPE_HDF5x failed. Unable to allocate memory (%lld bytes) for caching variable value", pio_get_vname_from_file(file, varid), varid, pio_get_fname_from_file(file), static_cast<long long int>(vbuf_sz));
  }

  memcpy(buf, vbuf, vbuf_sz);

  Hdf5_put_var_info *info = new Hdf5_put_var_info{file, varid,
                                  (start) ? std::vector<PIO_Offset>{start, start + ndims} : std::vector<PIO_Offset>{},
                                  (count) ? std::vector<PIO_Offset>{count, count + ndims} : std::vector<PIO_Offset>{},
                                  (stride) ? std::vector<PIO_Offset>{stride, stride + ndims} : std::vector<PIO_Offset>{},
                                  xtype, vbuf_sz, buf};

  /* Create async task */
  SPIO_Util::Async_op op = {SPIO_Util::Async_op::Op_type::SPIO_ASYNC_HDF5_PUT_VAR_OP,
                            static_cast<void *>(info),
                            spio_iosys_async_op_hdf5_put_var,
                            pio_async_poke_func_unavail,
                            spio_iosys_async_op_hdf5_put_var_free};

  /* One more pending op using this file */
  file->npend_ops++;
  SPIO_Util::GVars::npend_hdf5_async_ops++;

  /* Get the mt queue and queue the async task */
  ret = pio_async_tpool_op_add(op);
  if(ret != PIO_NOERR){
    LOG((1, "Adding file pending ops to tpool failed, ret = %d", ret));
    return pio_err(ios, NULL, ret, __FILE__, __LINE__,
                    "Internal error while adding asynchronous pending operation (to write/put var = %s in file = %s) to the thread pool (iosystem = %d). Adding the asynchronous operation failed", pio_get_vname_from_file(file, varid), pio_get_fname_from_file(file), ios->iosysid);
  }

  return PIO_NOERR;
}

void spio_iosys_async_op_hdf5_set_frame_free(void *pdata)
{
  //SPIO_Util::Dbg_Util::Stdout_logger(__func__);
  if(pdata){
    delete(static_cast<Hdf5_set_frame_info *>(pdata));
  }
}

int spio_iosys_async_op_hdf5_set_frame(void *pdata)
{
  int ret = PIO_NOERR;

  Hdf5_set_frame_info *info = static_cast<Hdf5_set_frame_info *>(pdata);

  assert(info && info->file && info->file->iosystem);
  //SPIO_Util::Dbg_Util::Stdout_logger(std::string(__func__) + ": fname = " + info->file->fname + ", frame=" + std::to_string(info->frame));

  ret = spio_hdf5_set_frame(info->file, info->varid, info->frame);

  info->file->npend_ops--;
  SPIO_Util::GVars::npend_hdf5_async_ops--;

  return ret;
}

int spio_iosys_async_hdf5_set_frame_op_add(file_desc_t *file, int varid, int frame)
{
  int ret = PIO_NOERR;

  assert(file && file->iosystem && (varid >= 0) && (frame >= 0));

  iosystem_desc_t *ios = file->iosystem;

  if(!SPIO_Util::Iosys_Util::is_file_owning_io_proc(ios, file)){
    return PIO_NOERR;
  }

  Hdf5_set_frame_info *info = new Hdf5_set_frame_info{file, varid, frame};

  /* Create async task */
  SPIO_Util::Async_op op = {SPIO_Util::Async_op::Op_type::SPIO_ASYNC_HDF5_SET_FRAME_OP,
                            static_cast<void *>(info),
                            spio_iosys_async_op_hdf5_set_frame,
                            pio_async_poke_func_unavail,
                            spio_iosys_async_op_hdf5_set_frame_free};

  /* One more pending op using this iodesc & file */
  file->npend_ops++;
  SPIO_Util::GVars::npend_hdf5_async_ops++;

  /* Get the mt queue and queue the async task */
  ret = pio_async_tpool_op_add(op);
  if(ret != PIO_NOERR){
    LOG((1, "Adding file pending ops to tpool failed, ret = %d", ret));
    return pio_err(ios, NULL, ret, __FILE__, __LINE__,
                    "Internal error while adding asynchronous pending operation (to set frame to %d for variable = %s in file = %s) to the thread pool (iosystem = %d). Adding the asynchronous operation failed", frame, pio_get_vname_from_file(file, varid), pio_get_fname_from_file(file), ios->iosysid);
  }

  return PIO_NOERR;
}

#endif // _HDF5

int spio_wait_all_hdf5_async_ops(int iosysid)
{
  //SPIO_Util::Dbg_Util::Stdout_logger(std::string(__func__) + ", iosysid=" + std::to_string(iosysid));
  unsigned long long int sleep_time = 0;
  /* Sleep for 0.5 seconds */
  const int SLEEP_TIME_IN_MILLISECONDS = 500;
  /* Warn every 2 seconds */
  const int WARN_TIME_IN_MILLISECONDS = 500;
  while(SPIO_Util::GVars::npend_hdf5_async_ops > 0){
    std::this_thread::sleep_for(std::chrono::milliseconds(SLEEP_TIME_IN_MILLISECONDS));
    sleep_time += SLEEP_TIME_IN_MILLISECONDS;
    if((SPIO_Util::GVars::npend_hdf5_async_ops > 0) && (sleep_time % WARN_TIME_IN_MILLISECONDS == 0)){
      std::string warn_msg = std::string("Continuing to wait on all HDF5 async ops... ") +
                              "(Elapsed time = " + std::to_string(sleep_time) + " ms)";
      PIOc_warn(iosysid, PIO_DEFAULT, __FILE__, __LINE__, warn_msg.c_str());
    }
  }

  return PIO_NOERR;
}

#ifdef _HDF5
/* Write one dataset (variable) to file immediately via a single H5Dwrite()
 * call, then release its two dataspaces - the "write one dataset
 * immediately" logic used by pio_iosys_async_op_hdf5_write_impl(), in
 * exactly one place:
 *
 *  - When PIO_USE_HDF5_MULTI_DATASET_IO is OFF, every variable in a
 *    pio_iosys_async_op_hdf5_write_impl() call is written this way.
 *  - When PIO_USE_HDF5_MULTI_DATASET_IO is ON, this is used only as the
 *    runtime fallback for a call whose wcache->varids[] contain a duplicate
 *    (the same dataset appearing twice, e.g. several buffered record/frame
 *    writes to one variable flushed together), which H5Dwrite_multi()
 *    cannot batch - see spio_hdf5_md_write_has_duplicate_varids(). Mirrors
 *    pio_darray_int.cpp:spio_hdf5_write_one_dataset_now() (the sync path's
 *    parallel helper, same shape) - kept separate per-file rather than
 *    shared, per this plan's Architecture note (see the comment above
 *    pio_iosys_async_op_hdf5_write_impl()'s own md_* array declarations
 *    below).
 *
 * mem_space_id and file_space_id are consumed by this call: both are
 * H5Sclose()d here (regardless of whether the write itself succeeds),
 * matching the behavior this helper replaces. Returns PIO_NOERR on success,
 * or the return value of pio_err() (describing the specific HDF5 call that
 * failed) otherwise. nvars/varid are passed through only to keep the error
 * messages identical to the ones this logic used to report inline.
 */
static int spio_hdf5_async_write_one_dataset_now(iosystem_desc_t *ios, file_desc_t *file, int nvars,
                                                  int varid, hid_t file_var_ntype_id, hid_t mem_space_id,
                                                  hid_t file_space_id, const void *wbuf)
{
  if(H5Dwrite(file->hdf5_vars[varid].hdf5_dataset_id, file_var_ntype_id, mem_space_id, file_space_id,
               file->dxplid_coll, wbuf) < 0){
    return pio_err(ios, file, PIO_EHDF5ERR, __FILE__, __LINE__,
                   "Writing variables (number of variables = %d) to file (%s, ncid=%d) using HDF5 iotype failed. "
                   "The low level (HDF5) I/O library call failed to write the dataset associated with variable (%s, varid=%d)",
                   nvars, pio_get_fname_from_file(file), file->pio_ncid, pio_get_vname_from_file(file, varid), varid);
  }

#if SPIO_HDF5_FLUSH_AFTER_COLL_WR
  if(H5Fflush(file->hdf5_file_id, H5F_SCOPE_LOCAL) < 0){
    H5Eprint2(H5E_DEFAULT, stderr);
    return pio_err(ios, file, PIO_EHDF5ERR, __FILE__, __LINE__,
                   "Writing variables (number of variables = %d) to file (%s, ncid=%d) using HDF5 iotype failed. "
                   "The low level (HDF5) I/O library call failed to flush the dataset associated with variable (%s, varid=%d)",
                   nvars, pio_get_fname_from_file(file), file->pio_ncid, pio_get_vname_from_file(file, varid), varid);
  }
#endif

  if(H5Sclose(file_space_id) < 0){
    return pio_err(ios, file, PIO_EHDF5ERR, __FILE__, __LINE__,
                   "Writing variables (number of variables = %d) to file (%s, ncid=%d) using HDF5 iotype failed. "
                   "The low level (HDF5) I/O library call failed to release a dataspace copied from the dataset associated with variable (%s, varid=%d)",
                   nvars, pio_get_fname_from_file(file), file->pio_ncid, pio_get_vname_from_file(file, varid), varid);
  }

  if(H5Sclose(mem_space_id) < 0){
    return pio_err(ios, file, PIO_EHDF5ERR, __FILE__, __LINE__,
                   "Writing variables (number of variables = %d) to file (%s, ncid=%d) using HDF5 iotype failed. "
                   "The low level (HDF5) I/O library call failed to release a simple (or NULL) dataspace for variable (%s, varid=%d)",
                   nvars, pio_get_fname_from_file(file), file->pio_ncid, pio_get_vname_from_file(file, varid), varid);
  }

  return PIO_NOERR;
}
#endif // _HDF5

/* The body of pio_iosys_async_op_hdf5_write(), separated out so that the
 * pending-op counters (iodesc->nasync_pend_ops, file->npend_ops and
 * SPIO_Util::GVars::npend_hdf5_async_ops) can be decremented on *every* exit
 * path, including the error returns below. Leaking a pending-op count on an
 * error used to be harmless because nothing ever waited on those counters;
 * now that close/sync actually drain file->npend_ops (see
 * spio_wait_file_async_pend_ops() in pio_file.cpp) a leaked count would stall
 * the application until the async-op timeout expires. */
static int pio_iosys_async_op_hdf5_write_impl(void *pdata)
{
#ifdef _HDF5
  /* FIXME: Add futures */
  int ret = PIO_NOERR;
  Hdf5_wcache *wcache = static_cast<struct Hdf5_wcache *>(pdata);
  assert(wcache);
  //SPIO_Util::Dbg_Util::Stdout_logger(std::string(__func__) + ", fname=" + wcache->file->fname + ", nvars=" + std::to_string(wcache->nvars));

  file_desc_t *file = wcache->file;
  int nvars = wcache->nvars;
  int fndims = wcache->fndims;
  io_desc_t *iodesc = wcache->iodesc.get();

  assert(file && (nvars > 0) && (fndims > 0) && iodesc);
  assert((file->iotype == PIO_IOTYPE_HDF5) || (file->iotype == PIO_IOTYPE_HDF5C));

  iosystem_desc_t *ios = file->iosystem;
  var_desc_t *v1desc = file->varlist + wcache->varids[0];

  /* io_desc_info selected (sync or async) when this op was queued - use it,
   * rather than iodesc->sync_io_desc_info directly, so an async-dispatched
   * write uses the async rearranger's region/communicator info. */
  assert(wcache->io_desc_info);
  io_desc_info_t &io_desc_info = *(wcache->io_desc_info);
  bool is_async = (wcache->io_desc_info == iodesc->async_io_desc_info);

  assert(ios && v1desc);
  assert(is_async ? ios->io_comm_info->is_async_io_proc() : ios->io_comm_info->is_sync_io_proc());

  bool wr_fillbuf = wcache->wr_fillbuf;

  //int num_regions = (wr_fillbuf) ? io_desc_info.maxfillregions : io_desc_info.maxregions;
  io_region *region = (wr_fillbuf) ? io_desc_info.fillregion : io_desc_info.firstregion;
  PIO_Offset llen = (wr_fillbuf) ? io_desc_info.holegridsize : io_desc_info.llen;
  void *iobuf = (wr_fillbuf) ? (wcache->fillbuf) : (wcache->iobuf);
  std::size_t iobuf_sz = (wr_fillbuf) ? (wcache->fillbuf_sz) : (wcache->iobuf_sz);

  /* region (fillregion/firstregion) is legitimately NULL when this rank has
   * no local holes/data (under the selected sync/async view) to write - the
   * while(region) loop below then leaves reg_nelems at 0 and the per-variable
   * loop further down takes the "no data on this IO task" branch, which
   * still issues region's collective H5Dwrite() with a NULL selection so
   * this rank stays in step with peers that do have data. Only require a
   * non-NULL region when there is actually buffered data to write. */
  assert((region || (iobuf_sz == 0)) && (nvars * llen * io_desc_info.mpitype_size == static_cast<PIO_Offset>(iobuf_sz)));
  assert(((iobuf_sz == 0) && !iobuf) || ((iobuf_sz != 0) && iobuf));

  /* Info on all regions */
  std::vector<Util::RInfo> vreg_infos;
  /* Total number of elements written out for all the regions. Since all variables write
   * out the same regions - since they use the same I/O decomposition - the total number
   * of elements written out for each variable will be the same (reg_nelems)
   */
  hsize_t reg_nelems = 0;

  /* Collect region info, starts/counts etc, for all regions */
  while(region){
    std::size_t start[fndims], count[fndims];

    ret = spio_find_start_count(io_desc_info.ndims, io_desc_info.dimlen, fndims, v1desc, region, start, count);
    if(ret != PIO_NOERR){
      return pio_err(ios, file, ret, __FILE__, __LINE__,
                      "Writing variables (number of variables = %d) to file (%s, ncid=%d) failed. Internal error finding start/count for the I/O regions written out from the I/O process", nvars, pio_get_fname_from_file(file), file->pio_ncid);
    }

    std::size_t nelems = std::accumulate(count, count + fndims, 1, std::multiplies<std::size_t>());

    /* Note: The region info is tied to the first variable, we need to update the variable specific
     * sections, start(:) based on the record/frame being written out, later
     */
    if(nelems > 0){
      std::vector<hsize_t> tmp_start(start, start + fndims);
      std::vector<hsize_t> tmp_count(count, count + fndims);
      vreg_infos.push_back({tmp_start, tmp_count, nelems});
      reg_nelems += static_cast<hsize_t>(nelems);
    }
    region = region->next;
  }

  std::size_t num_regions = vreg_infos.size();

  /* Write data - one variable at a time (all regions for a variable written out in a single call) */
  var_desc_t *vdesc = NULL;
  void *bufptr = NULL;
#if PIO_USE_HDF5_MULTI_DATASET_IO
  /* Batch all nvars datasets sharing this decomposition into a single
   * H5Dwrite_multi() call below instead of one H5Dwrite() call per variable -
   * mirrors pio_darray_int.cpp:write_darray_multi_par()'s HDF5 case (see its
   * own comment for the full rationale) using the same md_*
   * array-building/assert/flush-once pattern. Kept as a separate, parallel
   * implementation rather than a shared helper with write_darray_multi_par():
   * the two functions pre-collect region info into different concrete types
   * (std::vector<Util::RInfo> here vs. raw PIO_Offset** there) and sit in
   * different enclosing control flow, so a shared loop body would need a
   * type-erased or templated signature more invasive than this plan's scope
   * justifies.
   *
   * EXCEPT: PIOc_write_darray()'s wmulti_buffer can legitimately flush
   * several pending writes to the SAME variable (e.g. several record/frame
   * writes with no intervening sync) as one nvars-sized call with
   * wcache->varids[] containing a repeated entry. H5Dwrite_multi() cannot
   * have the same dataset appear twice in one batch (confirmed: it aborts
   * the whole process via an internal HDF5 assertion), so when that happens
   * for this call, fall back to writing every variable immediately (exactly
   * the #else/OFF-build behavior) instead of batching - see use_md_write
   * below. Mirrors write_darray_multi_par()'s identical, identically
   * documented fallback. */
  bool use_md_write = !spio_hdf5_md_write_has_duplicate_varids(wcache->varids.data(), nvars);
  std::vector<hid_t> md_dset_ids, md_mem_type_ids, md_mem_space_ids, md_file_space_ids;
  std::vector<const void*> md_bufs;
  if(use_md_write){
    md_dset_ids.reserve(nvars);
    md_mem_type_ids.reserve(nvars);
    md_mem_space_ids.reserve(nvars);
    md_file_space_ids.reserve(nvars);
    md_bufs.reserve(nvars);
  }
#endif
  for(int vidx = 0; vidx < nvars; vidx++){
    hid_t file_space_id = H5Dget_space(file->hdf5_vars[wcache->varids[vidx]].hdf5_dataset_id);
    if(file_space_id == H5I_INVALID_HID){
      return pio_err(ios, file, PIO_EHDF5ERR, __FILE__, __LINE__,
                     "Writing variables (number of variables = %d) to file (%s, ncid=%d) using HDF5 iotype failed. "
                     "The low level (HDF5) I/O library call failed to make a copy of the dataspace of the dataset associated with variable (%s, varid=%d)",
                     nvars, pio_get_fname_from_file(file), file->pio_ncid, pio_get_vname_from_file(file, wcache->varids[vidx]), wcache->varids[vidx]);
    }

    hid_t mem_space_id = H5I_INVALID_HID;
    if(reg_nelems > 0){
      /* Get the var info. */
      vdesc = file->varlist + wcache->varids[vidx];

      /* Update the generic region info with variable-specific info */
      /* If this is a record (or quasi-record) var, set the start for
       * the record dimension. */
      if((fndims > 1) && (vdesc->record > 0)){
        assert(static_cast<int>(wcache->frame.size()) == nvars);
        update_reg_infos_start_frame(vreg_infos, vdesc, wcache->frame[vidx]);
      }

      /* Create a hyperslab of all the regions written out for a variable */
      H5S_seloper_t op = H5S_SELECT_SET;
      for(std::size_t ireg = 0; ireg < num_regions; ireg++){
        /* Union hyperslabs of all regions */
        if(H5Sselect_hyperslab(file_space_id, op, static_cast<hsize_t *>(vreg_infos[ireg].starts.data()), NULL, static_cast<hsize_t *>(vreg_infos[ireg].counts.data()), NULL) < 0){
          return pio_err(ios, file, PIO_EHDF5ERR, __FILE__, __LINE__,
                         "Writing variables (number of variables = %d) to file (%s, ncid=%d) using HDF5 iotype failed. "
                         "The low level (HDF5) I/O library call failed to select a hyperslab region for a dataspace copied from the dataset associated with variable (%s, varid=%d)",
                         nvars, pio_get_fname_from_file(file), file->pio_ncid, pio_get_vname_from_file(file, wcache->varids[vidx]), wcache->varids[vidx]);
        }

        op = H5S_SELECT_OR;
      }

      /* Total number of elements across all regions = 
       *  total number of elements written out with this hyperslab = reg_nelems
       */
      mem_space_id = H5Screate_simple(1, &reg_nelems, NULL);
      if(mem_space_id == H5I_INVALID_HID){
        return pio_err(ios, file, PIO_EHDF5ERR, __FILE__, __LINE__,
                       "Writing variables (number of variables = %d) to file (%s, ncid=%d) using HDF5 iotype failed. "
                       "The low level (HDF5) I/O library call failed to create a new simple dataspace for variable (%s, varid=%d)",
                       nvars, pio_get_fname_from_file(file), file->pio_ncid, pio_get_vname_from_file(file, wcache->varids[vidx]), wcache->varids[vidx]);
      }

      /* Get a pointer to the data. This buffer points to data from all the regions written out for this variable */
      bufptr = (void *)((char *)iobuf + vidx * io_desc_info.mpitype_size * llen);
    }
    else{
      /* No data, across all regions, to write on this IO task */
      if(H5Sselect_none(file_space_id) < 0){
        return pio_err(ios, file, PIO_EHDF5ERR, __FILE__, __LINE__,
                       "Writing variables (number of variables = %d) to file (%s, ncid=%d) using HDF5 iotype failed. "
                       "The low level (HDF5) I/O library call failed to reset the selection region for a dataspace copied from the dataset associated with variable (%s, varid=%d)",
                       nvars, pio_get_fname_from_file(file), file->pio_ncid, pio_get_vname_from_file(file, wcache->varids[vidx]), wcache->varids[vidx]);
      }

      mem_space_id = H5Screate(H5S_NULL);
      if(mem_space_id == H5I_INVALID_HID){
        return pio_err(ios, file, PIO_EHDF5ERR, __FILE__, __LINE__,
                       "Writing variables (number of variables = %d) to file (%s, ncid=%d) using HDF5 iotype failed. "
                       "The low level (HDF5) I/O library call failed to create a new NULL dataspace for variable (%s, varid=%d)",
                       nvars, pio_get_fname_from_file(file), file->pio_ncid, pio_get_vname_from_file(file, wcache->varids[vidx]), wcache->varids[vidx]);
      }

      bufptr = NULL;
    }

    /* Collective write - for all regions in a single variable */
    hid_t mem_type_id = spio_nc_type_to_hdf5_type(io_desc_info.piotype);
    if(mem_type_id == H5I_INVALID_HID){
      return pio_err(ios, file, PIO_EHDF5ERR, __FILE__, __LINE__,
                     "Writing variables (number of variables = %d) to file (%s, ncid=%d) using HDF5 iotype failed. "
                     "Unsupported memory type (type=%x) for variable (%s, varid=%d)",
                     nvars, pio_get_fname_from_file(file), file->pio_ncid, io_desc_info.piotype, pio_get_vname_from_file(file, wcache->varids[vidx]), wcache->varids[vidx]);
    }

    hid_t file_var_type_id = H5Dget_type(file->hdf5_vars[wcache->varids[vidx]].hdf5_dataset_id);
    if(file_var_type_id == H5I_INVALID_HID){
      return pio_err(ios, file, PIO_EHDF5ERR, __FILE__, __LINE__,
                     "Writing variables (number of variables = %d) to file (%s, ncid=%d) using HDF5 iotype failed. "
                     "Unable to query the type of variable (%s, varid=%d)",
                     nvars, pio_get_fname_from_file(file), file->pio_ncid, pio_get_vname_from_file(file, wcache->varids[vidx]), wcache->varids[vidx]);
    }

    hid_t file_var_ntype_id = H5Tget_native_type(file_var_type_id, H5T_DIR_DEFAULT);
    assert(file_var_ntype_id != H5I_INVALID_HID);

    /* When HDF5 filters (e.g. data compression) are enabled collective writes fail when datatype conversion is required for writing user data.
     * So we manually perform the data conversion here before passing it to HDF5. When filters are not enabled the write might succeed but HDF5
     * might be switching off collective writes (hurts performance) when datatype conversion is required
     * FIXME: Disable datatype conversion when filters are not enabled on the dataset
     */
    void *wbuf = bufptr;
    if((reg_nelems > 0) && !H5Tequal(mem_type_id, file_var_ntype_id)){
      assert(file->dt_converter);
      wbuf = static_cast<SPIO_Util::File_Util::DTConverter *>(file->dt_converter)->convert(iodesc->ioid, bufptr, io_desc_info.mpitype_size * reg_nelems,
              io_desc_info.piotype, spio_hdf5_type_to_pio_type(file_var_ntype_id));
      if(wbuf == NULL){
        return pio_err(ios, file, PIO_EHDF5ERR, __FILE__, __LINE__,
                       "Writing variables (number of variables = %d) to file (%s, ncid=%d) using HDF5 iotype failed. "
                       "Unable to convert the type (from %d to %d) of variable (%s, varid=%d)",
                       nvars, pio_get_fname_from_file(file), file->pio_ncid, io_desc_info.piotype,
                       spio_hdf5_type_to_pio_type(file_var_ntype_id), pio_get_vname_from_file(file, wcache->varids[vidx]), wcache->varids[vidx]);
      }
    }

#if PIO_USE_HDF5_MULTI_DATASET_IO
    if(use_md_write){
      /* Defer the write: collect this variable's dataset/type/space/buffer into
       * the md_* arrays declared above and write all nvars datasets together,
       * after this loop, in a single H5Dwrite_multi() call.
       *
       * wbuf is safe to hold onto past this loop iteration, until the batched
       * call below runs: it is either bufptr itself - an offset into
       * wcache->iobuf/wcache->fillbuf, stable for this whole function's
       * lifetime - or a freshly bget()-allocated conversion buffer returned by
       * DTConverter::convert() above, which is retained (not reused or
       * overwritten) until DTConverter::free(ncid) runs elsewhere, well after
       * this function returns. So holding nvars such pointers here until after
       * the batched call is exactly as safe as the unbatched (#else) code below
       * already holding one such pointer implicitly across its own
       * per-variable H5Dwrite()/H5Fflush() calls. */
      md_dset_ids.push_back(file->hdf5_vars[wcache->varids[vidx]].hdf5_dataset_id);
      md_mem_type_ids.push_back(file_var_ntype_id);
      md_mem_space_ids.push_back(mem_space_id);
      md_file_space_ids.push_back(file_space_id);
      md_bufs.push_back(wbuf);
    }
    else{
      /* This call's wcache->varids[] contain a duplicate (the same dataset
       * appearing more than once, e.g. several buffered record/frame writes
       * to one variable flushed together) - H5Dwrite_multi() cannot batch
       * that, so write this variable immediately instead, exactly as the
       * #else/OFF-build path below does. */
      if((ret = spio_hdf5_async_write_one_dataset_now(ios, file, nvars, wcache->varids[vidx], file_var_ntype_id,
                                                        mem_space_id, file_space_id, wbuf)) != PIO_NOERR){
          return ret;
      }
    }
#else
    if((ret = spio_hdf5_async_write_one_dataset_now(ios, file, nvars, wcache->varids[vidx], file_var_ntype_id,
                                                      mem_space_id, file_space_id, wbuf)) != PIO_NOERR){
        return ret;
    }
#endif
  }

#if PIO_USE_HDF5_MULTI_DATASET_IO
  if(use_md_write){
    /* Every rank executing this op runs the identical for(vidx...) loop above
     * with the same nvars, so every rank is guaranteed to have pushed exactly
     * nvars entries onto each md_* array by this point. This assert is a
     * correctness backstop (fail loudly instead of silently calling a
     * mismatched collective), mirroring write_darray_multi_par()'s identical
     * assert. */
    assert(md_dset_ids.size() == static_cast<std::size_t>(nvars));
    if(H5Dwrite_multi(static_cast<size_t>(nvars), md_dset_ids.data(), md_mem_type_ids.data(),
                        md_mem_space_ids.data(), md_file_space_ids.data(),
                        file->dxplid_coll, md_bufs.data()) < 0){
      return pio_err(ios, file, PIO_EHDF5ERR, __FILE__, __LINE__,
                     "Writing variables (number of variables = %d) to file (%s, ncid=%d) using HDF5 "
                     "iotype failed. The low level (HDF5) I/O library call failed to write a batch "
                     "of %d datasets in a single H5Dwrite_multi() call (variables: %s)",
                     nvars, pio_get_fname_from_file(file), file->pio_ncid, nvars,
                     spio_hdf5_md_write_err_varlist(file, wcache->varids.data(), nvars).c_str());
    }

#if SPIO_HDF5_FLUSH_AFTER_COLL_WR
    /* Flush ONCE for the whole batch, not once per variable - this changes the
     * flush count from nvars to 1 relative to the per-variable (#else) path,
     * which is the correct behavior for "flush after [the] collective write"
     * when there is now one collective write instead of nvars, but is a real,
     * deliberate behavior change worth this comment (and the commit message)
     * stating explicitly - mirrors write_darray_multi_par()'s identical,
     * identically-documented change. */
    if(H5Fflush(file->hdf5_file_id, H5F_SCOPE_LOCAL) < 0){
      H5Eprint2(H5E_DEFAULT, stderr);
      return pio_err(ios, file, PIO_EHDF5ERR, __FILE__, __LINE__,
                     "Writing variables (number of variables = %d) to file (%s, ncid=%d) using HDF5 "
                     "iotype failed. The low level (HDF5) I/O library call failed to flush after a "
                     "batched H5Dwrite_multi() call (variables: %s)",
                     nvars, pio_get_fname_from_file(file), file->pio_ncid,
                     spio_hdf5_md_write_err_varlist(file, wcache->varids.data(), nvars).c_str());
    }
#endif

    for(int i = 0; i < nvars; i++){
      if(H5Sclose(md_file_space_ids[i]) < 0){
        return pio_err(ios, file, PIO_EHDF5ERR, __FILE__, __LINE__,
                       "Writing variables (number of variables = %d) to file (%s, ncid=%d) using HDF5 iotype failed. "
                       "The low level (HDF5) I/O library call failed to release a dataspace copied from the dataset associated with variable (%s, varid=%d)",
                       nvars, pio_get_fname_from_file(file), file->pio_ncid, pio_get_vname_from_file(file, wcache->varids[i]), wcache->varids[i]);
      }

      if(H5Sclose(md_mem_space_ids[i]) < 0){
        return pio_err(ios, file, PIO_EHDF5ERR, __FILE__, __LINE__,
                       "Writing variables (number of variables = %d) to file (%s, ncid=%d) using HDF5 iotype failed. "
                       "The low level (HDF5) I/O library call failed to release a simple (or NULL) dataspace for variable (%s, varid=%d)",
                       nvars, pio_get_fname_from_file(file), file->pio_ncid, pio_get_vname_from_file(file, wcache->varids[i]), wcache->varids[i]);
      }
    }
  } /* endif (use_md_write) - else every variable was already written and
     * closed immediately inside the for(vidx...) loop above via
     * spio_hdf5_async_write_one_dataset_now(). */
#endif

  /* FIXME: Is this barrier needed ?
   * This op can run for either role - on the sync I/O ranks (is_async ==
   * false) or on the disjoint async I/O ranks (is_async == true, see
   * is_async's computation and the role assert above) - depending on which
   * io_desc_info was selected when the op was queued. TComm_info caches
   * per-role comms (get_io_comm() for the sync role, get_async_io_comm()
   * for the async role; the "wrong" role's comm is MPI_COMM_NULL on a rank
   * that only owns the other role), so the comm barriered on here must be
   * selected using is_async, matching the role actually executing this op,
   * rather than unconditionally using get_io_comm() (which is
   * MPI_COMM_NULL on async-only I/O ranks and would abort the barrier). */
  MPI_Barrier(is_async ? ios->tcomm_info->get_async_io_comm() : ios->tcomm_info->get_io_comm());

  return PIO_NOERR;
#else // _HDF5
  assert(0);
  return PIO_EINTERNAL;
#endif // _HDF5
}

int pio_iosys_async_op_hdf5_write(void *pdata)
{
#ifdef _HDF5
  Hdf5_wcache *wcache = static_cast<struct Hdf5_wcache *>(pdata);
  assert(wcache);

  int ret = pio_iosys_async_op_hdf5_write_impl(pdata);

  /* One less pending op using this iodesc & file - decremented here, rather
   * than at the end of the body above, so that it also happens when the body
   * returns early with an error (see the comment on
   * pio_iosys_async_op_hdf5_write_impl()) */
  wcache->iodesc->nasync_pend_ops--;
  wcache->file->npend_ops--;
  SPIO_Util::GVars::npend_hdf5_async_ops--;

  return ret;
#else // _HDF5
  assert(0);
  return PIO_EINTERNAL;
#endif // _HDF5
}

void pio_iosys_async_op_hdf5_write_free(void *pdata)
{
  //SPIO_Util::Dbg_Util::Stdout_logger(__func__);
#ifdef _HDF5
  Hdf5_wcache *wcache = static_cast<struct Hdf5_wcache *>(pdata);
  assert(wcache);


  delete(wcache);
#else // _HDF5
  assert(0);
#endif // _HDF5
}

int pio_iosys_async_hdf5_write_op_add(file_desc_t *file, int nvars, int fndims,
      const int *varids, std::shared_ptr<io_desc_t> iodesc, int fill, const int *frame)
{
#ifdef _HDF5
  int ret = PIO_NOERR;

  assert(file && (nvars > 0) && (fndims > 0) && varids && iodesc);

  iosystem_desc_t *ios = file->iosystem;
  assert(ios);

  /* Select the io_desc_info_t (sync or async) that this write targets, and
   * gate on the role-correct membership check: an async-dispatched write
   * (CONTIG/BOX/SUBSET rearranger, PIO_USE_ASYNC_WR_THREAD on) is only
   * queued/executed on async I/O procs, everything else (including the flag
   * compiled off, where select_io_desc_info() always returns
   * sync_io_desc_info) keeps the original sync I/O proc gate. */
  io_desc_info_t &sel_desc = iodesc->select_io_desc_info(file->iotype, file);
  bool is_async_write = (&sel_desc == iodesc->async_io_desc_info);

  if(!(is_async_write ? ios->io_comm_info->is_async_io_proc() : ios->io_comm_info->is_sync_io_proc())){
    return PIO_NOERR;
  }

  Hdf5_wcache *wcache = new Hdf5_wcache(file, nvars, fndims, varids, iodesc,
    (fill) ? true : false, frame);
  wcache->io_desc_info = &sel_desc;

  /* We need to copy the iobuf/fillbuf since the mvcache gets reused for future writes */
  /* Copy iobuf/fillvalue */
  var_desc_t *v1desc = file->varlist + varids[0];
  //PIO_Offset llen = fill ? sel_desc.holegridsize : sel_desc.llen;
  if(fill){
    /* fillbuf holds nvars copies of the per-variable hole-fill region (see
     * the matching allocation/population in PIOc_write_darray_multi_impl(),
     * pio_darray.cpp, which now also sizes v1desc->fillbuf using
     * select_io_desc_info() so it agrees with sel_desc here on which
     * sync/async view - and thus which physical I/O rank's holegridsize -
     * applies). */
    std::size_t fillbuf_sz = nvars * sel_desc.holegridsize * sel_desc.mpitype_size;
    /* On I/O processes with no holes (after rearrangement) to fill, for this
     * rank's selected view, fillbuf_sz will be 0 - "needsfill" is a
     * decomposition-wide (not per-rank) flag, so an I/O proc can reach here
     * with nothing local to fill. The op is still queued and executed (see
     * pio_iosys_async_op_hdf5_write_impl()): H5Dwrite() below is collective
     * (file->dxplid_coll), so every rank in the (async or sync) io comm must
     * call it the same number of times - a rank with no local hole still
     * participates with a NULL dataspace selection (H5Sselect_none()),
     * rather than skipping the call, which would leave peer ranks blocked
     * forever in their own collective H5Dwrite(). */
    if(fillbuf_sz > 0){
      wcache->fillbuf = bget(fillbuf_sz);
      if(!wcache->fillbuf){
        return pio_err(ios, file, PIO_ENOMEM, __FILE__, __LINE__,
                        "Queuing asynchronous op/task for writing fillvalue for variables (number of variables = %d) to file (%s, ncid=%d) using PIO_IOTYPE_HDF5x failed. Unable to allocate memory (%lld bytes) for caching variable fillvalue", nvars, pio_get_fname_from_file(file), file->pio_ncid, static_cast<long long int>(fillbuf_sz));
      }

      /* v1desc->fillbuf is allocated/populated (pio_darray.cpp) using the
       * same select_io_desc_info()-selected view as sel_desc above, so it is
       * non-NULL here exactly when fillbuf_sz > 0. */
      std::memcpy(wcache->fillbuf, v1desc->fillbuf, fillbuf_sz);
      wcache->fillbuf_sz = fillbuf_sz;
    }
  }
  else{
    /* Copy buffer, with rearranged data, for nvars */
    std::size_t iobuf_sz = nvars * sel_desc.llen * sel_desc.mpitype_size;
    /* Same reasoning as the fillbuf_sz == 0 case above: an I/O proc with no
     * local data (after rearrangement) to write, for this rank's selected
     * view, must still queue (and execute) the op to keep the collective
     * H5Dwrite() in sync with its peers. */
    if(iobuf_sz > 0){
      wcache->iobuf = bget(iobuf_sz);
      if(!wcache->iobuf){
        return pio_err(ios, file, PIO_ENOMEM, __FILE__, __LINE__,
                        "Queuing asynchronous op/task for writing fillvalue for variables (number of variables = %d) to file (%s, ncid=%d) using PIO_IOTYPE_HDF5x failed. Unable to allocate memory (%lld bytes) for caching variable data for all the variables", nvars, pio_get_fname_from_file(file), file->pio_ncid, static_cast<long long int>(iobuf_sz));
      }

      void *iobuf = spio_file_mvcache_get(file, iodesc->ioid);
      assert(iobuf);
      std::memcpy(wcache->iobuf, iobuf, iobuf_sz);
      wcache->iobuf_sz = iobuf_sz;
    }
  }

  /* Create async task
   *
   * Tag this op SPIO_ASYNC_HDF5_MD_WRITE_OP, instead of the plain
   * SPIO_ASYNC_HDF5_WRITE_OP, whenever PIO_USE_HDF5_MULTI_DATASET_IO is ON -
   * this op's wait_fn (pio_iosys_async_op_hdf5_write() ->
   * pio_iosys_async_op_hdf5_write_impl()) batches its nvars datasets into a
   * single H5Dwrite_multi() call in that build. A tracing label only (see
   * spio_async_op.hpp's Op_type doc comment): nothing switches on Op_type by
   * value other than op_type_to_string()'s logging.
   *
   * Deliberately NOT applied to pio_iosys_async_hdf5_rearr_write_op_add()'s
   * own Async_op construction below: that op's wait_fn also reaches
   * pio_iosys_async_op_hdf5_write_impl() internally (as its "write half",
   * see pio_iosys_async_op_hdf5_rearr_write_impl()) and so batches exactly
   * the same way when the macro is ON, but keeps its unconditional
   * SPIO_ASYNC_HDF5_REARR_WRITE_OP tag - see this task's commit message for
   * the full reasoning (plan review finding F1). */
  SPIO_Util::Async_op op = {
#if PIO_USE_HDF5_MULTI_DATASET_IO
                            SPIO_Util::Async_op::Op_type::SPIO_ASYNC_HDF5_MD_WRITE_OP,
#else
                            SPIO_Util::Async_op::Op_type::SPIO_ASYNC_HDF5_WRITE_OP,
#endif
                            static_cast<void *>(wcache),
                            pio_iosys_async_op_hdf5_write,
                            pio_async_poke_func_unavail,
                            pio_iosys_async_op_hdf5_write_free};

  /* One more pending op using this iodesc & file */
  iodesc->nasync_pend_ops++;
  file->npend_ops++;
  SPIO_Util::GVars::npend_hdf5_async_ops++;

  /* Get the mt queue and queue the async task */
  ret = pio_async_tpool_op_add(op);
  if(ret != PIO_NOERR){
    LOG((1, "Adding file pending ops to tpool failed, ret = %d", ret));
    return pio_err(ios, NULL, ret, __FILE__, __LINE__,
                    "Internal error while adding asynchronous pending operation (to write %d variables in file = %s) to the thread pool (iosystem = %d). Adding the asynchronous operation failed", nvars, pio_get_fname_from_file(file), ios->iosysid);
  }

  return PIO_NOERR;
#else // _HDF5
  assert(0);
  return PIO_EINTERNAL;
#endif // _HDF5
}


#if PIO_USE_ASYNC_WR_REARR
/* Combined async rearrange+write op for the CONTIG rearranger.
 *
 * By the time this is queued, the cheap phase (aggregation, over agg_comm_,
 * run on every rank - compute and I/O - at its usual cost) has already
 * happened synchronously, on the application thread, via
 * Contig_rearr::aggregate_comp2io() - see PIOc_write_darray_multi_impl()
 * (pio_darray.cpp). Only ranks where Contig_rearr::is_agg_root() is true got
 * a non-NULL agg_buf back from that call, and only those ranks ever reach
 * pio_iosys_async_hdf5_rearr_write_op_add() below. This op defers just the
 * costly phase (rearrangement, over rearr_comm_ - I/O ranks only, a
 * guaranteed local no-op elsewhere) and the HDF5 write that follows it to
 * the async write thread pool.
 */
struct Hdf5_rearr_wcache{
  /* The HDF5 write half of this op. Owned. Its iobuf is allocated,
   * populated (by the rearranger below), and released entirely on the
   * worker thread - unlike pio_iosys_async_hdf5_write_op_add()'s, which
   * bgets on the app thread and brels on the worker. */
  Hdf5_wcache *wcache;

  /* The AGGREGATED compute-side data, produced synchronously on the
   * application thread by Contig_rearr::aggregate_comp2io() before this op
   * was queued. Owned here: malloc'd by aggregate_comp2io(), std::free()d
   * by ~Hdf5_rearr_wcache(). Ownership transfers by pointer - there is NO
   * copy of the user's original compute-side buffer, and none is needed:
   * that buffer was already consumed by the aggregation before
   * PIOc_write_darray_multi_impl() returned. Never NULL for a queued op:
   * this op is only ever queued where Contig_rearr::is_agg_root() is true. */
  void *agg_buf;
  std::size_t agg_buf_sz;

  /* Elements (not bytes) in the rearranged destination buffer the worker
   * allocates: rlen == io_desc_info->llen * nvars. */
  std::size_t rlen;

  /* needsfill is io_desc_info->needsfill; fillvalue holds nvars elements
   * (nvars * piotype_size bytes), copied at queue time from the flat
   * fillvalue buffer the caller passes (matching how
   * PIOc_write_darray_multi_impl()'s own synchronous CONTIG fill prefill,
   * pio_darray.cpp, already treats its fillvalue parameter - a flat,
   * nvars * mpitype_size-byte buffer, not a per-variable array of
   * pointers, regardless of the public API's const void** declaration).
   * The worker prefills the rearranged buffer from this before rearranging
   * - see pio_iosys_async_op_hdf5_rearr_write_impl() below. */
  bool needsfill;
  std::vector<char> fillvalue;

  Hdf5_rearr_wcache(file_desc_t *file, int nvars, int fndims,
    const int *varids, std::shared_ptr<io_desc_t> iodesc, const int *frame);
  ~Hdf5_rearr_wcache();
};

Hdf5_rearr_wcache::Hdf5_rearr_wcache(file_desc_t *file, int nvars, int fndims,
    const int *varids, std::shared_ptr<io_desc_t> iodesc, const int *frame):
    agg_buf(NULL), agg_buf_sz(0), rlen(0), needsfill(false)
{
  /* CONTIG async rearrange+write never writes a separate hole-fill buffer:
   * the DARRAY_FILL second pass (pio_darray.cpp) is PIO_REARR_SUBSET-only. */
  wcache = new Hdf5_wcache(file, nvars, fndims, varids, iodesc, /*wr_fillbuf=*/false, frame);
}

Hdf5_rearr_wcache::~Hdf5_rearr_wcache()
{
  delete(wcache);
  if(agg_buf){ std::free(agg_buf); agg_buf = NULL; }
}

int pio_iosys_async_op_hdf5_rearr_write_impl(void *pdata)
{
#ifdef _HDF5
  int ret = PIO_NOERR;
  Hdf5_rearr_wcache *rwcache = static_cast<Hdf5_rearr_wcache *>(pdata);
  assert(rwcache && rwcache->wcache);

  Hdf5_wcache *wcache = rwcache->wcache;
  io_desc_info_t *io_desc_info = wcache->io_desc_info;
  assert(io_desc_info && io_desc_info->rearr && io_desc_info->rearr->is_init());
  assert(rwcache->agg_buf);

  iosystem_desc_t *ios = wcache->file->iosystem;
  assert(ios);

  if(rwcache->rlen > 0){
    wcache->iobuf_sz = rwcache->rlen * io_desc_info->mpitype_size;
    wcache->iobuf = bget(wcache->iobuf_sz);
    if(!(wcache->iobuf)){
      return pio_err(ios, wcache->file, PIO_ENOMEM, __FILE__, __LINE__,
                      "Asynchronously rearranging and writing variables (number of variables = %d) to file (%s, ncid=%d) using PIO_IOTYPE_HDF5x failed. Unable to allocate memory (%lld bytes) for the rearranged destination buffer", wcache->nvars, pio_get_fname_from_file(wcache->file), wcache->file->pio_ncid, static_cast<long long int>(wcache->iobuf_sz));
    }

    /* Prefill the rearranged destination with the fill value before
     * rearranging - the rearrange only overwrites the elements covered by
     * this rank's data, so any element never covered by any compute rank's
     * contribution must already hold the fill value. Must happen here, on
     * the worker, immediately before the rearrange - leaving it on the
     * application thread (as the synchronous path still does, for
     * mv_iobuf) would require the destination buffer to exist there, which
     * is exactly what deferring the rearrange removes. */
    if(rwcache->needsfill){
      PIO_Offset localiobuflen = static_cast<PIO_Offset>(rwcache->rlen) / wcache->nvars;
      for(int nv = 0; nv < wcache->nvars; nv++){
        for(PIO_Offset i = 0; i < localiobuflen; i++){
          std::memcpy(&((char *)wcache->iobuf)[io_desc_info->mpitype_size * (i + nv * localiobuflen)],
                 &(rwcache->fillvalue[nv * io_desc_info->mpitype_size]), io_desc_info->mpitype_size);
        }
      }
    }
  }

  /* The costly phase: collective on rearr_comm_ (I/O ranks only -
   * Contig_rearr::rearrange_data() is a guaranteed local no-op elsewhere,
   * since rearr_comm_ is MPI_COMM_NULL there). This is the only rearranger
   * communicator a worker thread ever touches - agg_comm_ and union_comm
   * are never touched off the application thread (see
   * PIOc_write_darray_multi_impl()), so this cannot race a compute rank's
   * (or another file's, sharing this ioid's) use of agg_comm_. */
  ret = io_desc_info->rearr->rearrange_aggregated_to_io(rwcache->agg_buf, rwcache->agg_buf_sz,
          wcache->iobuf, wcache->iobuf_sz, wcache->nvars);
  if(ret != PIO_NOERR){
    return pio_err(ios, wcache->file, ret, __FILE__, __LINE__,
                    "Asynchronously rearranging and writing variables (number of variables = %d) to file (%s, ncid=%d) using PIO_IOTYPE_HDF5x failed. Rearranging the aggregated data to the I/O ranks failed", wcache->nvars, pio_get_fname_from_file(wcache->file), wcache->file->pio_ncid);
  }

  /* agg_buf is dead from here - freed by ~Hdf5_rearr_wcache(), not here, so
   * there is a single free site regardless of which path below is taken. */

  /* Write half, mirroring pio_iosys_async_hdf5_write_op_add()'s own role
   * gate verbatim: a rank with rlen == 0 (not an I/O rank for this file's
   * selected view) has nothing to write and must not enter the trailing
   * collective MPI_Barrier inside pio_iosys_async_op_hdf5_write_impl(). */
  bool is_async = (io_desc_info == wcache->iodesc->async_io_desc_info);
  if(is_async ? ios->io_comm_info->is_async_io_proc() : ios->io_comm_info->is_sync_io_proc()){
    ret = pio_iosys_async_op_hdf5_write_impl(wcache);
    if(ret != PIO_NOERR){
      return pio_err(ios, wcache->file, ret, __FILE__, __LINE__,
                      "Asynchronously rearranging and writing variables (number of variables = %d) to file (%s, ncid=%d) using PIO_IOTYPE_HDF5x failed. The write half of the operation failed", wcache->nvars, pio_get_fname_from_file(wcache->file), wcache->file->pio_ncid);
    }
  }

  return PIO_NOERR;
#else // _HDF5
  assert(0);
  return PIO_EINTERNAL;
#endif // _HDF5
}

int pio_iosys_async_op_hdf5_rearr_write(void *pdata)
{
#ifdef _HDF5
  Hdf5_rearr_wcache *rwcache = static_cast<Hdf5_rearr_wcache *>(pdata);
  assert(rwcache && rwcache->wcache);

  int ret = pio_iosys_async_op_hdf5_rearr_write_impl(pdata);

  /* One less pending op using this iodesc & file - decremented here, on
   * every exit path (success or failure), matching
   * pio_iosys_async_op_hdf5_write()'s own discipline: a leaked count would
   * stall PIOc_sync()/close and permanently defer this decomposition's
   * free in PIOc_freedecomp_impl(). */
  rwcache->wcache->iodesc->nasync_pend_ops--;
  rwcache->wcache->file->npend_ops--;
  SPIO_Util::GVars::npend_hdf5_async_ops--;

  return ret;
#else // _HDF5
  assert(0);
  return PIO_EINTERNAL;
#endif // _HDF5
}

void pio_iosys_async_op_hdf5_rearr_write_free(void *pdata)
{
#ifdef _HDF5
  Hdf5_rearr_wcache *rwcache = static_cast<Hdf5_rearr_wcache *>(pdata);
  assert(rwcache);

  delete(rwcache);
#else // _HDF5
  assert(0);
#endif // _HDF5
}

int pio_iosys_async_hdf5_rearr_write_op_add(file_desc_t *file, int nvars, int fndims,
      const int *varids, std::shared_ptr<io_desc_t> iodesc, const int *frame,
      void *agg_buf, std::size_t agg_buf_sz, const void *fillvalue)
{
#ifdef _HDF5
  int ret = PIO_NOERR;

  assert(file && file->iosystem && (nvars > 0) && (fndims > 0) && varids && iodesc);
  /* agg_buf_sz == 0 is a legitimate value here, NOT a sign of a missing
   * buffer: Contig_rearr::aggregate_comp2io() mallocs agg_buf_sz bytes
   * unconditionally on every agg-root rank, and an agg-root's own
   * aggregated chunk (nvars * agg_iochunk_sz_ * elem_mpi_type_sz_) can
   * legitimately be empty - e.g. an unevenly distributed or "holes"
   * decomposition where this I/O rank's assigned portion of the global
   * array has zero elements for this variable/call. malloc(0) on this
   * platform returns a valid, non-NULL pointer (confirmed by this exact
   * assert previously firing in that case, via
   * pio_decomp_tests_1d_np2_nio2_st1's nc_wr_1d_bc_with_holes scenario),
   * so agg_buf is still non-NULL and this rank must still queue (and its
   * worker thread must still run) the op below: rearrange_data() is
   * COLLECTIVE on rearr_comm_ across every I/O rank, including this one,
   * regardless of how much data it personally contributes - skipping the
   * op here would leave this rank out of that collective while another
   * I/O rank's worker thread waits on it. */
  assert(agg_buf);

  iosystem_desc_t *ios = file->iosystem;
  assert(ios);

  io_desc_info_t &sel_desc = iodesc->select_io_desc_info(file->iotype, file);
  assert((sel_desc.rearranger == PIO_REARR_CONTIG) && sel_desc.rearr);

  /* This function is only ever called on agg-root ranks - the ranks
   * Contig_rearr::aggregate_comp2io() handed a non-NULL agg_buf to (see
   * PIOc_write_darray_multi_impl(), pio_darray.cpp). This coincides exactly
   * with the role gate pio_iosys_async_hdf5_write_op_add() already uses for
   * the plain HDF5 write op (confirmed by inspection of role_is_io_proc()/
   * create_agg_comm(): both reduce to is_async_io_proc() when sel_desc is
   * the async view, is_sync_io_proc() otherwise) - the invariant
   * PIOc_sync_impl()/spio_hard_closefile()'s existing is_file_owning_io_proc()
   * gates rely on; if this assert ever fires, those gates need revisiting. */
  assert(sel_desc.rearr->is_agg_root());

  Hdf5_rearr_wcache *rwcache = new Hdf5_rearr_wcache(file, nvars, fndims, varids, iodesc, frame);
  rwcache->wcache->io_desc_info = &sel_desc;
  rwcache->agg_buf = agg_buf;
  rwcache->agg_buf_sz = agg_buf_sz;

  rwcache->rlen = static_cast<std::size_t>(sel_desc.llen) * nvars;

  if(sel_desc.needsfill){
    rwcache->needsfill = true;
    std::size_t fillvalue_sz = static_cast<std::size_t>(nvars) * sel_desc.piotype_size;
    rwcache->fillvalue.resize(fillvalue_sz);
    std::memcpy(rwcache->fillvalue.data(), fillvalue, fillvalue_sz);
  }

  /* One more pending op using this iodesc & file - the same counters
   * pio_iosys_async_hdf5_write_op_add() increments, so the existing
   * is_file_owning_io_proc()-gated drains in PIOc_sync_impl()/
   * spio_hard_closefile() need no widening (see the assert above). */
  iodesc->nasync_pend_ops++;
  file->npend_ops++;
  SPIO_Util::GVars::npend_hdf5_async_ops++;

  /* Create async task */
  SPIO_Util::Async_op op = {SPIO_Util::Async_op::Op_type::SPIO_ASYNC_HDF5_REARR_WRITE_OP,
                            static_cast<void *>(rwcache),
                            pio_iosys_async_op_hdf5_rearr_write,
                            pio_async_poke_func_unavail,
                            pio_iosys_async_op_hdf5_rearr_write_free};

  ret = pio_async_tpool_op_add(op);
  if(ret != PIO_NOERR){
    LOG((1, "Adding file pending ops to tpool failed, ret = %d", ret));
    return pio_err(ios, NULL, ret, __FILE__, __LINE__,
                    "Internal error while adding asynchronous pending operation (to rearrange and write %d variables in file = %s) to the thread pool (iosystem = %d). Adding the asynchronous operation failed", nvars, pio_get_fname_from_file(file), ios->iosysid);
  }

  return PIO_NOERR;
#else // _HDF5
  assert(0);
  return PIO_EINTERNAL;
#endif // _HDF5
}

Hdf5_rearr_rcache::~Hdf5_rearr_rcache()
{
  if(iobuf){ std::free(iobuf); iobuf = NULL; }
}

/* Async CONTIG rearrange_io2comp() op - DELIBERATELY NEVER QUEUED by any
 * production code path (see the doc comment on Hdf5_rearr_rcache and on
 * pio_iosys_async_hdf5_rearr_read_op_add() below). Implemented for
 * symmetry with the write side above, and because requirement 2 of the
 * plan this was added for (docs/superpowers/plans/2026-11-25-async-contig-
 * rearrangement-plan.md) asks for both directions to exist as real,
 * compiling code.
 *
 * Unlike the write side, this is NOT phase-split into a synchronous prefix
 * and a deferred suffix: rearrange_io2comp() runs the costly, I/O-only
 * rearrange_data() FIRST and the cheap, compute+I/O disperse_data() SECOND.
 * The write side's split works because its cheap phase (aggregation) is a
 * synchronous PREFIX feeding the deferred, costly phase; here the
 * deferrable (costly) phase would be the prefix and the cheap phase
 * consumes ITS output, so splitting would just force the application
 * thread to block on the async op before running disperse_data() anyway -
 * zero gain, for the cost of a second op type and hand-off buffer. One
 * call wraps the whole thing instead. */
int pio_iosys_async_op_hdf5_rearr_read_impl(void *pdata)
{
  int ret = PIO_NOERR;
  Hdf5_rearr_rcache *rcache = static_cast<Hdf5_rearr_rcache *>(pdata);
  assert(rcache && rcache->io_desc_info && rcache->io_desc_info->rearr &&
         rcache->io_desc_info->rearr->is_init());

  ret = rcache->io_desc_info->rearr->rearrange_io2comp(rcache->iobuf, rcache->iobuf_sz,
          rcache->array, rcache->array_sz, rcache->nvars);
  if(ret != PIO_NOERR){
    return pio_err(NULL, rcache->file, ret, __FILE__, __LINE__,
                    "Asynchronously rearranging data (number of variables = %d) from I/O tasks to compute tasks using PIO_IOTYPE_HDF5x failed. Rearranging I/O data to compute tasks (rearrange_io2comp()) failed", rcache->nvars);
  }

  return PIO_NOERR;
}

int pio_iosys_async_op_hdf5_rearr_read(void *pdata)
{
  Hdf5_rearr_rcache *rcache = static_cast<Hdf5_rearr_rcache *>(pdata);
  assert(rcache);

  int ret = pio_iosys_async_op_hdf5_rearr_read_impl(pdata);

  /* One less pending op using this iodesc - decremented here, on every exit
   * path (success or failure), matching the write op's own discipline. Not
   * reached by any production path (this op is never queued), but kept
   * consistent so pio_iosys_async_hdf5_rearr_read_op_add() below is
   * genuinely usable, not just a stub. */
  if(rcache->iodesc){
    rcache->iodesc->nasync_pend_ops--;
  }
  if(rcache->file){
    rcache->file->npend_ops--;
  }
  SPIO_Util::GVars::npend_hdf5_async_ops--;

  return ret;
}

void pio_iosys_async_op_hdf5_rearr_read_free(void *pdata)
{
  Hdf5_rearr_rcache *rcache = static_cast<Hdf5_rearr_rcache *>(pdata);
  assert(rcache);

  delete(rcache);
}

/* op-add for the async CONTIG rearrange_io2comp() op above.
 *
 * NEVER CALLED BY ANY PRODUCTION CODE PATH. Exists for symmetry with the
 * write side's op-add and as a possible building block for a future
 * batched/deferred read API. Two hard constraints are why no production
 * caller exists today:
 *
 * (1) `array` is the CALLER's buffer and the read API (PIOc_read_darray())
 * must return it filled before the application can safely use it - there
 * is no point at which a read can be correctly left in flight across the
 * read call's return. Any future caller of this op-add would need to
 * immediately follow it with a drain (e.g. spio_wait_iodesc_async_pend_ops())
 * before returning to the application, making the "async" queueing here
 * pure overhead for a single read - it would only pay off batched across
 * several reads sharing one drain.
 *
 * (2) This op's _impl calls rearrange_io2comp(), which includes
 * disperse_data() on agg_comm_ - a communicator spanning compute AND I/O
 * ranks (see Contig_rearr::create_agg_comm()). It is therefore the one
 * piece of this whole feature that would put an agg_comm_ collective on a
 * worker thread if ever queued for real. Wiring it into a production read
 * path would break the Global Constraints invariant - that only
 * I/O-owning ranks ever hold a pending asynchronous rearrange op - relied
 * on by Tasks 7, 8 and 9 of the plan this op was added for (the
 * I/O-rank-gated drains, and PIOc_freedecomp()'s defer-to-finalize
 * agreement), and would require revisiting all three before doing so.
 *
 * Takes ownership of iobuf unconditionally (including on its own failure
 * paths), matching pio_iosys_async_hdf5_rearr_write_op_add()'s discipline
 * for agg_buf. Does NOT take ownership of array - the caller's buffer is
 * never freed by this op. */
int pio_iosys_async_hdf5_rearr_read_op_add(file_desc_t *file, int varid, int nvars,
      std::shared_ptr<io_desc_t> iodesc, void *iobuf, std::size_t iobuf_sz,
      void *array, std::size_t array_sz)
{
  int ret = PIO_NOERR;

  assert(iodesc && (nvars > 0) && array);

  Hdf5_rearr_rcache *rcache = new Hdf5_rearr_rcache();
  rcache->file = file;
  rcache->varid = varid;
  rcache->iodesc = iodesc;
  rcache->io_desc_info = (file) ? &(iodesc->select_io_desc_info(file->iotype, file)) :
                                   &(iodesc->sync_io_desc_info);
  rcache->iobuf = iobuf;
  rcache->iobuf_sz = iobuf_sz;
  rcache->array = array;
  rcache->array_sz = array_sz;
  rcache->nvars = nvars;

  iodesc->nasync_pend_ops++;
  if(file){ file->npend_ops++; }
  SPIO_Util::GVars::npend_hdf5_async_ops++;

  SPIO_Util::Async_op op = {SPIO_Util::Async_op::Op_type::SPIO_ASYNC_HDF5_REARR_READ_OP,
                            static_cast<void *>(rcache),
                            pio_iosys_async_op_hdf5_rearr_read,
                            pio_async_poke_func_unavail,
                            pio_iosys_async_op_hdf5_rearr_read_free};

  ret = pio_async_tpool_op_add(op);
  if(ret != PIO_NOERR){
    LOG((1, "Adding file pending ops to tpool failed, ret = %d", ret));
    return pio_err(NULL, file, ret, __FILE__, __LINE__,
                    "Internal error while adding asynchronous pending operation (to rearrange %d variables from I/O to compute tasks) to the thread pool. Adding the asynchronous operation failed", nvars);
  }

  return PIO_NOERR;
}
#endif /* PIO_USE_ASYNC_WR_REARR */
