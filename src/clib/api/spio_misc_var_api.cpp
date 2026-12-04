#include "pio_config.h"
#include "pio.h"
#include "pio_internal.h"
#include "pio_api_impl.h"
#include "spio_tracer.hpp"
#include "spio_gptl_utils.hpp"

#if defined(SPIO_API_HOOK_INCLUDE)
#include SPIO_API_HOOK_INCLUDE
#endif

/* APIs for file variables */
int PIOc_inq_varid(int ncid, const char *name, int *varidp)
{
#if SPIO_ENABLE_API_TIMING
  SPIO_Util::GPTL_Util::GPTL_timer func_timer("SPIO:PIOc_inq_varx");
#endif
  int ret = PIO_NOERR;
#if defined(SPIO_PRE_API_HOOK)
  SPIO_PRE_API_HOOK;
#endif
#if SPIO_ENABLE_API_TRACING
  SPIO_Util::Tracer::Timed_func_call_tracer tr("PIOc_inq_varid");
  tr.set_file_id(ncid).add_arg("ncid", ncid).
    add_arg("*name", name).add_arg("*varidp", varidp).flush();
#endif
  ret = PIOc_inq_varid_impl(ncid, name, varidp);

#if SPIO_ENABLE_API_TRACING
  tr.set_var_id(ncid, (varidp) ? (*varidp) : -1);
  tr.add_rval("*varidp", (varidp) ? (*varidp) : -1);
#endif
#if defined(SPIO_POST_API_HOOK)
  SPIO_POST_API_HOOK;
#endif
  return ret;
}

int PIOc_inq_var(int ncid, int varid, char *name, int namelen, nc_type *xtypep, int *ndimsp,
                 int *dimidsp, int *nattsp)
{
#if SPIO_ENABLE_API_TIMING
  SPIO_Util::GPTL_Util::GPTL_timer func_timer("SPIO:PIOc_inq_varx");
#endif
  int ret = PIO_NOERR;
#if defined(SPIO_PRE_API_HOOK)
  SPIO_PRE_API_HOOK;
#endif
#if SPIO_ENABLE_API_TRACING
  SPIO_Util::Tracer::Timed_func_call_tracer tr("PIOc_inq_var");
  tr.set_file_id(ncid).add_arg("ncid", ncid).add_arg("varid", varid).
    add_arg("*name", name).add_arg("namelen", namelen).
    add_arg("*xtypep", xtypep).add_arg("*ndimsp", ndimsp).
    add_arg("*dimidsp", dimidsp).add_arg("*nattsp", nattsp).flush();
#endif
  ret = PIOc_inq_var_impl(ncid, varid, name, namelen, xtypep, ndimsp,
                           dimidsp, nattsp);

#if SPIO_ENABLE_API_TRACING
  tr.add_rval("*name", (namelen > 0) ? name : "").
    add_rval("*xtypep", (xtypep) ? (static_cast<int>(*xtypep)) : 0).
    add_rval("*ndimsp", (ndimsp) ? (*ndimsp) : 0).
    add_rval("*nattsp", (nattsp) ? (*nattsp) : 0);

  if(ndimsp && (*ndimsp > 0) && dimidsp){
    for(int i=0; i<*ndimsp; i++){
      tr.set_dim_id(ncid, dimidsp[i]);
    }
    tr.add_rval("*dimidsp", dimidsp, *ndimsp);
  }
#endif

#if defined(SPIO_POST_API_HOOK)
  SPIO_POST_API_HOOK;
#endif
  return ret;
}

int PIOc_inq_varname(int ncid, int varid, char *name, int namelen)
{
#if SPIO_ENABLE_API_TIMING
  SPIO_Util::GPTL_Util::GPTL_timer func_timer("SPIO:PIOc_inq_varx");
#endif
  int ret = PIO_NOERR;
#if defined(SPIO_PRE_API_HOOK)
  SPIO_PRE_API_HOOK;
#endif
#if SPIO_ENABLE_API_TRACING
  SPIO_Util::Tracer::Timed_func_call_tracer tr("PIOc_inq_varname");
  tr.set_file_id(ncid).add_arg("ncid", ncid).add_arg("varid", varid).
    add_arg("*name", static_cast<void *>(name)).add_arg("namelen", namelen).flush();
#endif
  ret = PIOc_inq_varname_impl(ncid, varid, name, namelen);

#if SPIO_ENABLE_API_TRACING
  tr.add_rval("*name", name);
#endif
#if defined(SPIO_POST_API_HOOK)
  SPIO_POST_API_HOOK;
#endif
  return ret;
}

int PIOc_inq_vartype(int ncid, int varid, nc_type *xtypep)
{
#if SPIO_ENABLE_API_TIMING
  SPIO_Util::GPTL_Util::GPTL_timer func_timer("SPIO:PIOc_inq_varx");
#endif
  int ret = PIO_NOERR;
#if defined(SPIO_PRE_API_HOOK)
  SPIO_PRE_API_HOOK;
#endif
#if SPIO_ENABLE_API_TRACING
  SPIO_Util::Tracer::Timed_func_call_tracer tr("PIOc_inq_vartype");
  tr.set_file_id(ncid).add_arg("ncid", ncid).add_arg("varid", varid).
    add_arg("*xtypep", xtypep).flush();
#endif
  ret = PIOc_inq_vartype_impl(ncid, varid, xtypep);

#if SPIO_ENABLE_API_TRACING
  tr.add_rval("*xtypep", (xtypep) ? (static_cast<int>(*xtypep)) : 0);
#endif
#if defined(SPIO_POST_API_HOOK)
  SPIO_POST_API_HOOK;
#endif
  return ret;
}

int PIOc_inq_varndims(int ncid, int varid, int *ndimsp)
{
#if SPIO_ENABLE_API_TIMING
  SPIO_Util::GPTL_Util::GPTL_timer func_timer("SPIO:PIOc_inq_varx");
#endif
  int ret = PIO_NOERR;
#if defined(SPIO_PRE_API_HOOK)
  SPIO_PRE_API_HOOK;
#endif
#if SPIO_ENABLE_API_TRACING
  SPIO_Util::Tracer::Timed_func_call_tracer tr("PIOc_inq_varndims");
  tr.set_file_id(ncid).add_arg("ncid", ncid).add_arg("varid", varid).
    add_arg("*ndimsp", ndimsp).flush();
#endif
  ret = PIOc_inq_varndims_impl(ncid, varid, ndimsp);

#if SPIO_ENABLE_API_TRACING
  tr.add_rval("*ndimsp", (ndimsp) ? (*ndimsp) : 0);
#endif
#if defined(SPIO_POST_API_HOOK)
  SPIO_POST_API_HOOK;
#endif
  return ret;
}

int PIOc_inq_vardimid(int ncid, int varid, int *dimidsp)
{
#if SPIO_ENABLE_API_TIMING
  SPIO_Util::GPTL_Util::GPTL_timer func_timer("SPIO:PIOc_inq_varx");
#endif
  int ret = PIO_NOERR;
#if defined(SPIO_PRE_API_HOOK)
  SPIO_PRE_API_HOOK;
#endif
#if SPIO_ENABLE_API_TRACING
  SPIO_Util::Tracer::Timed_func_call_tracer tr("PIOc_inq_vardimid");
  tr.set_file_id(ncid).add_arg("ncid", ncid).add_arg("varid", varid).
    add_arg("*dimidsp", dimidsp).flush();
#endif
  ret = PIOc_inq_vardimid_impl(ncid, varid, dimidsp);

#if SPIO_ENABLE_API_TRACING
  int ndims = 0;
  int rval = PIOc_inq_varndims_impl(ncid, varid, &ndims);
  if((rval == PIO_NOERR) && dimidsp){
    tr.add_rval("*dimidsp", dimidsp, ndims);
  }
#endif
#if defined(SPIO_POST_API_HOOK)
  SPIO_POST_API_HOOK;
#endif
  return ret;
}

int PIOc_inq_varnatts(int ncid, int varid, int *nattsp)
{
#if SPIO_ENABLE_API_TIMING
  SPIO_Util::GPTL_Util::GPTL_timer func_timer("SPIO:PIOc_inq_varx");
#endif
  int ret = PIO_NOERR;
#if defined(SPIO_PRE_API_HOOK)
  SPIO_PRE_API_HOOK;
#endif
#if SPIO_ENABLE_API_TRACING
  SPIO_Util::Tracer::Timed_func_call_tracer tr("PIOc_inq_varnatts");
  tr.set_file_id(ncid).add_arg("ncid", ncid).add_arg("varid", varid).
    add_arg("*nattsp", nattsp).flush();
#endif
  ret = PIOc_inq_varnatts_impl(ncid, varid, nattsp);

#if SPIO_ENABLE_API_TRACING
  tr.add_rval("*nattsp", (nattsp) ? (*nattsp) : 0);
#endif
#if defined(SPIO_POST_API_HOOK)
  SPIO_POST_API_HOOK;
#endif
  return ret;
}

int PIOc_def_var(int ncid, const char *name, nc_type xtype,  int ndims,
                 const int *dimidsp, int *varidp)
{
#if SPIO_ENABLE_API_TIMING
  SPIO_Util::GPTL_Util::GPTL_timer func_timer("SPIO:PIOc_def_var");
#endif
  int ret = PIO_NOERR;
#if defined(SPIO_PRE_API_HOOK)
  SPIO_PRE_API_HOOK;
#endif
#if SPIO_ENABLE_API_TRACING
  assert(ndims >= 0);
  SPIO_Util::Tracer::Timed_func_call_tracer tr("PIOc_def_var");
  tr.set_file_id(ncid).add_arg("ncid", ncid).add_arg("*name", name).
    add_arg("xtype", static_cast<long long int>(xtype)).
    add_arg("ndims", ndims).add_arg("*dimidsp", dimidsp, ndims).
    add_arg("*varidp", varidp).flush();
#endif
  ret = PIOc_def_var_impl(ncid, name, xtype,  ndims, dimidsp, varidp);

#if SPIO_ENABLE_API_TRACING
  tr.set_var_id(ncid, (varidp) ? (*varidp) : -1);
  tr.add_rval("*varidp", (varidp) ? (*varidp) : -1);
#endif
#if defined(SPIO_POST_API_HOOK)
  SPIO_POST_API_HOOK;
#endif
  return ret;
}

int PIOc_set_fill(int ncid, int fillmode, int *old_modep)
{
#if SPIO_ENABLE_API_TIMING
  //SPIO_Util::GPTL_Util::GPTL_timer func_timer("SPIO:PIOc_set_fill");
#endif
  int ret = PIO_NOERR;
#if defined(SPIO_PRE_API_HOOK)
  SPIO_PRE_API_HOOK;
#endif
#if SPIO_ENABLE_API_TRACING
  SPIO_Util::Tracer::Timed_func_call_tracer tr("PIOc_set_fill");
  tr.set_file_id(ncid).add_arg("ncid", ncid).add_arg("fillmode", fillmode).
    add_arg("*old_modep", old_modep).flush();
#endif
  ret = PIOc_set_fill_impl(ncid, fillmode, old_modep);

#if SPIO_ENABLE_API_TRACING
  tr.add_rval("*old_modep", (old_modep) ? (*old_modep) : -1);
#endif
#if defined(SPIO_POST_API_HOOK)
  SPIO_POST_API_HOOK;
#endif
  return ret;
}

int PIOc_def_var_fill(int ncid, int varid, int no_fill, const void *fill_value)
{
#if SPIO_ENABLE_API_TIMING
  //SPIO_Util::GPTL_Util::GPTL_timer func_timer("SPIO:PIOc_def_var_fill");
#endif
#if defined(SPIO_PRE_API_HOOK)
  SPIO_PRE_API_HOOK;
#endif
#if SPIO_ENABLE_API_TRACING
  SPIO_Util::Tracer::Timed_func_call_tracer tr("PIOc_def_var_fill");
  tr.set_file_id(ncid).add_arg("ncid", ncid).add_arg("varid", varid).
    add_arg("no_fill", no_fill).add_arg("*fill_value", fill_value).flush();
#endif
  int ret = PIOc_def_var_fill_impl(ncid, varid, no_fill, fill_value);
#if defined(SPIO_POST_API_HOOK)
  SPIO_POST_API_HOOK;
#endif
  return ret;
}

int PIOc_inq_var_fill(int ncid, int varid, int *no_fill, void *fill_valuep)
{
#if SPIO_ENABLE_API_TIMING
  SPIO_Util::GPTL_Util::GPTL_timer func_timer("SPIO:PIOc_inq_varx");
#endif
#if defined(SPIO_PRE_API_HOOK)
  SPIO_PRE_API_HOOK;
#endif
#if SPIO_ENABLE_API_TRACING
  SPIO_Util::Tracer::Timed_func_call_tracer tr("PIOc_inq_var_fill");
  tr.set_file_id(ncid).add_arg("ncid", ncid).add_arg("varid", varid).
    add_arg("*no_fill", no_fill).add_arg("*fill_valuep", fill_valuep).flush();
#endif
  int ret = PIOc_inq_var_fill_impl(ncid, varid, no_fill, fill_valuep);
#if defined(SPIO_POST_API_HOOK)
  SPIO_POST_API_HOOK;
#endif
  return ret;
}

int PIOc_rename_var(int ncid, int varid, const char *name)
{
#if SPIO_ENABLE_API_TIMING
  SPIO_Util::GPTL_Util::GPTL_timer func_timer("SPIO:PIOc_rename_var");
#endif
#if defined(SPIO_PRE_API_HOOK)
  SPIO_PRE_API_HOOK;
#endif
#if SPIO_ENABLE_API_TRACING
  SPIO_Util::Tracer::Timed_func_call_tracer tr("PIOc_rename_var");
  tr.set_file_id(ncid).add_arg("ncid", ncid).add_arg("varid", varid).
    add_arg("*name", name).flush();
#endif
  int ret = PIOc_rename_var_impl(ncid, varid, name);
#if defined(SPIO_POST_API_HOOK)
  SPIO_POST_API_HOOK;
#endif
  return ret;
}

/* APIs for data/variable compression. These settings only apply to netCDF-4 files for now */
int PIOc_def_var_deflate(int ncid, int varid, int shuffle, int deflate,
                         int deflate_level)
{
#if SPIO_ENABLE_API_TIMING
  SPIO_Util::GPTL_Util::GPTL_timer func_timer("SPIO:PIOc_def_var_deflate");
#endif
#if defined(SPIO_PRE_API_HOOK)
  SPIO_PRE_API_HOOK;
#endif
#if SPIO_ENABLE_API_TRACING
  SPIO_Util::Tracer::Timed_func_call_tracer tr("PIOc_def_var_deflate");
  tr.set_file_id(ncid).add_arg("ncid", ncid).add_arg("varid", varid).
    add_arg("shuffle", shuffle).add_arg("deflate", deflate).
    add_arg("deflate_level", deflate_level).flush();
#endif
  int ret = PIOc_def_var_deflate_impl(ncid, varid, shuffle, deflate, deflate_level);
#if defined(SPIO_POST_API_HOOK)
  SPIO_POST_API_HOOK;
#endif
  return ret;
}

int PIOc_inq_var_deflate(int ncid, int varid, int *shufflep, int *deflatep,
                         int *deflate_levelp)
{
#if SPIO_ENABLE_API_TIMING
  SPIO_Util::GPTL_Util::GPTL_timer func_timer("SPIO:PIOc_inq_varx");
#endif
  int ret = PIO_NOERR;
#if defined(SPIO_PRE_API_HOOK)
  SPIO_PRE_API_HOOK;
#endif
#if SPIO_ENABLE_API_TRACING
  SPIO_Util::Tracer::Timed_func_call_tracer tr("PIOc_inq_var_deflate");
  tr.set_file_id(ncid).add_arg("ncid", ncid).add_arg("varid", varid).
    add_arg("*shufflep", shufflep).add_arg("*deflatep", deflatep).
    add_arg("*deflate_levelp", deflate_levelp).flush();
#endif
  ret = PIOc_inq_var_deflate_impl(ncid, varid, shufflep, deflatep, deflate_levelp);

#if SPIO_ENABLE_API_TRACING
  tr.add_rval("*shufflep", (shufflep) ? (*shufflep) : -1).
    add_rval("*deflatep", (deflatep) ? (*deflatep) : -1).
    add_rval("*deflate_levelp", (deflate_levelp) ? (*deflate_levelp) : -1);
#endif
#if defined(SPIO_POST_API_HOOK)
  SPIO_POST_API_HOOK;
#endif
  return ret;
}

/* PIOc_inq_var_szip() is not implemented
int PIOc_inq_var_szip(int ncid, int varid, int *options_maskp, int *pixels_per_blockp)
{
  return PIOc_inq_var_szip_impl(ncid, varid, options_maskp, pixels_per_blockp);
}
*/

int PIOc_def_var_chunking(int ncid, int varid, int storage, const PIO_Offset *chunksizesp)
{
#if SPIO_ENABLE_API_TIMING
  SPIO_Util::GPTL_Util::GPTL_timer func_timer("SPIO:PIOc_def_var_chunking");
#endif
#if defined(SPIO_PRE_API_HOOK)
  SPIO_PRE_API_HOOK;
#endif
#if SPIO_ENABLE_API_TRACING
  SPIO_Util::Tracer::Timed_func_call_tracer tr("PIOc_def_var_chunking");
  tr.set_file_id(ncid).add_arg("ncid", ncid).add_arg("varid", varid).
    add_arg("storage", storage).add_arg("*chunksizesp", chunksizesp).flush();
#endif
  int ret = PIOc_def_var_chunking_impl(ncid, varid, storage, chunksizesp);
#if defined(SPIO_POST_API_HOOK)
  SPIO_POST_API_HOOK;
#endif
  return ret;
}

int PIOc_inq_var_chunking(int ncid, int varid, int *storagep, PIO_Offset *chunksizesp)
{
#if SPIO_ENABLE_API_TIMING
  SPIO_Util::GPTL_Util::GPTL_timer func_timer("SPIO:PIOc_inq_varx");
#endif
  int ret = PIO_NOERR;
#if defined(SPIO_PRE_API_HOOK)
  SPIO_PRE_API_HOOK;
#endif
#if SPIO_ENABLE_API_TRACING
  SPIO_Util::Tracer::Timed_func_call_tracer tr("PIOc_inq_var_chunking");
  tr.set_file_id(ncid).add_arg("ncid", ncid).add_arg("varid", varid).
    add_arg("*storagep", storagep).add_arg("*chunksizesp", chunksizesp).flush();
#endif
  ret = PIOc_inq_var_chunking_impl(ncid, varid, storagep, chunksizesp);

#if SPIO_ENABLE_API_TRACING
  tr.add_rval("*storagep", (storagep) ? (*storagep) : -1).
    add_rval("*chunksizesp", (chunksizesp) ? (*chunksizesp) : -1);
#endif
#if defined(SPIO_POST_API_HOOK)
  SPIO_POST_API_HOOK;
#endif
  return ret;
}

int PIOc_def_var_endian(int ncid, int varid, int endian)
{
#if SPIO_ENABLE_API_TIMING
  //SPIO_Util::GPTL_Util::GPTL_timer func_timer("SPIO:PIOc_def_var_endian");
#endif
#if defined(SPIO_PRE_API_HOOK)
  SPIO_PRE_API_HOOK;
#endif
#if SPIO_ENABLE_API_TRACING
  SPIO_Util::Tracer::Timed_func_call_tracer tr("PIOc_def_var_endian");
  tr.set_file_id(ncid).add_arg("ncid", ncid).add_arg("varid", varid).
    add_arg("endian", endian).flush();
#endif
  int ret = PIOc_def_var_endian_impl(ncid, varid, endian);
#if defined(SPIO_POST_API_HOOK)
  SPIO_POST_API_HOOK;
#endif
  return ret;
}

int PIOc_inq_var_endian(int ncid, int varid, int *endianp)
{
#if SPIO_ENABLE_API_TIMING
  SPIO_Util::GPTL_Util::GPTL_timer func_timer("SPIO:PIOc_inq_varx");
#endif
  int ret = PIO_NOERR;
#if defined(SPIO_PRE_API_HOOK)
  SPIO_PRE_API_HOOK;
#endif
#if SPIO_ENABLE_API_TRACING
  SPIO_Util::Tracer::Timed_func_call_tracer tr("PIOc_inq_var_endian");
  tr.set_file_id(ncid).add_arg("ncid", ncid).add_arg("varid", varid).
    add_arg("*endianp", endianp).flush();
#endif
  ret = PIOc_inq_var_endian_impl(ncid, varid, endianp);

#if SPIO_ENABLE_API_TRACING
  tr.add_rval("*endianp", (endianp) ? (*endianp) : -1);
#endif
#if defined(SPIO_POST_API_HOOK)
  SPIO_POST_API_HOOK;
#endif
  return ret;
}

int PIOc_set_var_chunk_cache(int ncid, int varid, PIO_Offset size, PIO_Offset nelems,
                             float preemption)
{
#if SPIO_ENABLE_API_TIMING
  SPIO_Util::GPTL_Util::GPTL_timer func_timer("SPIO:PIOc_set_var_chunk_cache");
#endif
#if defined(SPIO_PRE_API_HOOK)
  SPIO_PRE_API_HOOK;
#endif
#if SPIO_ENABLE_API_TRACING
  SPIO_Util::Tracer::Timed_func_call_tracer tr("PIOc_set_var_chunk_cache");
  tr.set_file_id(ncid).add_arg("ncid", ncid).add_arg("varid", varid).
    add_arg("size", static_cast<long long int>(size)).
    add_arg("nelems", static_cast<long long int>(nelems)).
    add_arg("preemption", preemption).flush();
#endif
  int ret = PIOc_set_var_chunk_cache_impl(ncid, varid, size, nelems, preemption);
#if defined(SPIO_POST_API_HOOK)
  SPIO_POST_API_HOOK;
#endif
  return ret;
}

int PIOc_get_var_chunk_cache(int ncid, int varid, PIO_Offset *sizep, PIO_Offset *nelemsp,
                             float *preemptionp)
{
#if SPIO_ENABLE_API_TIMING
  SPIO_Util::GPTL_Util::GPTL_timer func_timer("SPIO:PIOc_inq_varx");
#endif
  int ret = PIO_NOERR;
#if defined(SPIO_PRE_API_HOOK)
  SPIO_PRE_API_HOOK;
#endif
#if SPIO_ENABLE_API_TRACING
  SPIO_Util::Tracer::Timed_func_call_tracer tr("PIOc_get_var_chunk_cache");
  tr.set_file_id(ncid).add_arg("ncid", ncid).add_arg("varid", varid).
    add_arg("*sizep", sizep).add_arg("*nelemsp", nelemsp).
    add_arg("*preemptionp", preemptionp).flush();
#endif
  ret = PIOc_get_var_chunk_cache_impl(ncid, varid, sizep, nelemsp, preemptionp);

#if SPIO_ENABLE_API_TRACING
  tr.add_rval("*sizep", (sizep) ? (static_cast<long long int>(*sizep)) : 0).
    add_rval("*nelemsp", (nelemsp) ? (static_cast<long long int>(*nelemsp)) : 0).
    add_rval("*preemptionp", (preemptionp) ? (*preemptionp) : 0);
#endif
#if defined(SPIO_POST_API_HOOK)
  SPIO_POST_API_HOOK;
#endif
  return ret;
}
