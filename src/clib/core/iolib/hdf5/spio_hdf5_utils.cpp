/** @file
 * Utility functions for using the HDF5 library
 */
#include <pio_config.h>
#include <pio.h>
#include <pio_internal.h>
#include <dirent.h>
#include <sys/stat.h>
#include <unistd.h>
#include <stdlib.h>
#include <iostream>
#include <sstream>
#include <string>
#include <regex>
#include <vector>
#include <array>
#include <iostream>
#include <algorithm>
//#include "spio_io_summary.h"
#include "spio_file_mvcache.h"
#include "spio_dt_converter.hpp"
//#include "spio_hash.h"
//#include "pio_rearr_contig.hpp"
//#include "spio_decomp_logger.hpp"
#include "spio_async_utils.hpp"
#include "spio_async_tcomm.hpp"
#include <typeinfo>
#include <vector>
#include <string>
#include <algorithm>
#include <mutex>
#include <unordered_set>

#include "spio_hdf5_utils.hpp"
#include "pio_sdecomps_regex.hpp"
#include "spio_iosys_utils.hpp"
/* Include headers for HDF5 compression filters */
#if PIO_USE_HDF5
#include <hdf5.h>
#ifdef _SPIO_HAS_H5Z_ZFP
#include "H5Zzfp_lib.h"
#include "H5Zzfp_props.h"
#endif
#ifdef _SPIO_HAS_H5Z_BLOSC2
#include "blosc2_filter.h"
#endif
#endif

#ifdef _HDF5
const char *SPIO_HDF5_ATT_NETCDF4_DIMID = "_Netcdf4Dimid";
const char *SPIO_HDF5_ATT_NETCDF4_COORDINATES = "_Netcdf4Coordinates";

int spio_hdf5_create(iosystem_desc_t *ios, file_desc_t *file, const char *filename)
{
  int mpierr = MPI_SUCCESS, ret = PIO_NOERR;

  assert(ios && file && filename);
  assert((file->iotype == PIO_IOTYPE_HDF5) || (file->iotype == PIO_IOTYPE_HDF5C));
  assert(SPIO_Util::Iosys_Util::is_file_owning_io_proc(ios, file));

  /* Defensively disable HDF5's internal MPI_File_sync() around independent
   * writes unless the user/launch script has already set this explicitly
   * (setenv's overwrite=0 never clobbers an existing value). On some
   * filesystems/ROMIO ADIO drivers (observed on ANL's compute-386* NFS-
   * backed nodes), HDF5's H5D__ioinfo_adjust() refuses to downgrade a
   * collective write to independent I/O unless HDF5_DO_MPI_FILE_SYNC=FALSE
   * is set, aborting instead with a fatal "requires MPI_File_sync" error
   * (seen on test_put_get_str_idx's offset write to var1d_midx). This is an
   * HDF5-internal, env-var-only knob with no direct C API, so setenv() is
   * the only way to set it; the existing H5Fset_mpi_atomicity() workaround
   * below (SPIO_DISABLE_HDF5_MPI_FILE_SYNC) does not actually substitute
   * for it - it was confirmed active and still failing on exactly this
   * failure mode. Must happen before any HDF5 call that might trigger an
   * independent write.
   */
  setenv("HDF5_DO_MPI_FILE_SYNC", "FALSE", 0);

  if(file->mode & PIO_NOCLOBBER){
    /* No clobber : Check if file exists from all processes */
    struct stat sd;
    if(0 == stat(filename, &sd)){
      return pio_err(ios, NULL, PIO_EEXIST, __FILE__, __LINE__,
                     "Creating file (%s) using HDF5 iotype failed. "
                     "The HDF5 file already exists and PIO_NOCLOBBER mode is specified",
                     filename);
    }
  }
  else{
    /* Clobber mode : Delete HDF5 file (from root I/O proc) if it exists.
     * The rank-0 test must pick the rank out of the same comm the barrier
     * below synchronizes on (and that the fapl is built from) - for an
     * async-routed file that is the async I/O comm. Using the sync I/O comm
     * rank here on a disjoint topology would test a rank number that has no
     * relationship to the ranks actually running this code (and, for a rank
     * with no sync I/O comm at all, would come from a default-constructed
     * Comm_info whose rank is 0 - so either every async rank unlinks, or
     * none does). */
    if((file->uses_async_io ? ios->tcomm_info->get_async_io_comm_rank()
                             : ios->tcomm_info->get_io_comm_rank()) == 0){
      struct stat sd;
      if(0 == stat(filename, &sd)) { unlink(filename); }
    }

    /* Wait for root process (that might delete an existing file) */
    if((mpierr = MPI_Barrier(file->uses_async_io ? ios->tcomm_info->get_async_io_comm() : ios->tcomm_info->get_io_comm()))){
      return check_mpi(ios, file, mpierr, __FILE__, __LINE__);
    }
  }

  MPI_Info *pinfo = ios->tcomm_info->create_mpi_info();
  if(!pinfo){
    return pio_err(ios, file, PIO_EHDF5ERR, __FILE__, __LINE__,
                   "Creating file (%s) using HDF5 iotype failed. "
                   "Failed to create MPI Info object for the file", filename);
  }

  hid_t fcpl_id = H5Pcreate(H5P_FILE_CREATE);
  if(fcpl_id == H5I_INVALID_HID){
    return pio_err(ios, file, PIO_EHDF5ERR, __FILE__, __LINE__,
                   "Creating file (%s) using HDF5 iotype failed. "
                   "The low level (HDF5) I/O library call failed to create a new file creation property list",
                   filename);
  }

  if(H5Pset_link_creation_order(fcpl_id, H5P_CRT_ORDER_TRACKED | H5P_CRT_ORDER_INDEXED) < 0){
    return pio_err(ios, file, PIO_EHDF5ERR, __FILE__, __LINE__,
                   "Creating file (%s) using HDF5 iotype failed. "
                   "The low level (HDF5) I/O library call failed to set tracking and indexing of link creation order",
                   filename);
  }

  /* H5DSattach_scale calls (even with MPI_Barrier) might fail or hang if attribute creation
   * order is tracked or indexed. Before we have a better workaround, temporarily disable
   * tracking and indexing of attribute creation order. */
#if 0
  if(H5Pset_attr_creation_order(fcpl_id, H5P_CRT_ORDER_TRACKED | H5P_CRT_ORDER_INDEXED) < 0){
    return pio_err(ios, file, PIO_EHDF5ERR, __FILE__, __LINE__,
                   "Creating file (%s) using HDF5 iotype failed. "
                   "The low level (HDF5) I/O library call failed to set tracking and indexing of attribute creation order",
                   filename);
  }
#endif

  hid_t fapl_id = H5Pcreate(H5P_FILE_ACCESS);
  if(fapl_id == H5I_INVALID_HID){
    return pio_err(ios, file, PIO_EHDF5ERR, __FILE__, __LINE__,
                   "Creating file (%s) using HDF5 iotype failed. "
                   "The low level (HDF5) I/O library call failed to create a new file access property list",
                   filename);
  }

  if(H5Pset_fapl_mpio(fapl_id, file->uses_async_io ? ios->tcomm_info->get_async_io_comm() : ios->tcomm_info->get_io_comm(), *pinfo) < 0){
    return pio_err(ios, file, PIO_EHDF5ERR, __FILE__, __LINE__,
                   "Creating file (%s) using HDF5 iotype failed. "
                   "The low level (HDF5) I/O library call failed to store the user-supplied MPI IO parameters",
                   filename);
  }

  file->hdf5_file_id = H5Fcreate(filename, H5F_ACC_TRUNC, fcpl_id, fapl_id);
  if(file->hdf5_file_id == H5I_INVALID_HID){
    return pio_err(ios, file, PIO_EHDF5ERR, __FILE__, __LINE__,
                   "Creating file (%s) using HDF5 iotype failed. "
                   "The low level (HDF5) I/O library call failed to create a new HDF5 file",
                   filename);
  }

#if SPIO_DISABLE_HDF5_MPI_FILE_SYNC
  /* This is essentially the same as setting env variable, HDF5_DO_MPI_FILE_SYNC=FALSE */
  if(H5Fset_mpi_atomicity(file->hdf5_file_id, false) < 0){
    std::string warn_msg = std::string("Unable to turn off MPI file syncing for HDF5 output") +
                            "( file = " + pio_get_fname_from_file(file) + ")";
    PIOc_warn(ios->iosysid, file->pio_ncid, __FILE__, __LINE__, warn_msg.c_str());
  }
#endif

  if(H5Pclose(fcpl_id) < 0){
    return pio_err(ios, file, PIO_EHDF5ERR, __FILE__, __LINE__,
                   "Creating file (%s) using HDF5 iotype failed. "
                   "The low level (HDF5) I/O library call failed to close a file creation property list",
                   filename);
  }

  if(H5Pclose(fapl_id) < 0){
    return pio_err(ios, file, PIO_EHDF5ERR, __FILE__, __LINE__,
                   "Creating file (%s) using HDF5 iotype failed. "
                   "The low level (HDF5) I/O library call failed to close a file access property list",
                   filename);
  }

  /* Set up collective dataset transfer property list */
  file->dxplid_coll = H5Pcreate(H5P_DATASET_XFER);
  if(file->dxplid_coll == H5I_INVALID_HID){
    return pio_err(ios, file, PIO_EHDF5ERR, __FILE__, __LINE__,
                   "Creating file (%s) using HDF5 iotype failed. "
                   "The low level (HDF5) I/O library call failed to create a new dataset transfer property list (collective data transfer)",
                   filename);
  }

  if(H5Pset_dxpl_mpio(file->dxplid_coll, H5FD_MPIO_COLLECTIVE) < 0){
    return pio_err(ios, file, PIO_EHDF5ERR, __FILE__, __LINE__,
                   "Creating file (%s) using HDF5 iotype failed. "
                   "The low level (HDF5) I/O library call failed to set data transfer mode to collective",
                   filename);
  }

  /* Set up this file's second dataset transfer property list, dxplid_indep.
   * Despite the name (kept to avoid a wide, purely-cosmetic rename), this is
   * NOT an independent (non-collective) transfer mode: H5Pset_dxpl_mpio()
   * below sets H5FD_MPIO_COLLECTIVE, same as dxplid_coll - H5Dwrite()/
   * H5Dread() calls made with dxplid_indep are still collective HDF5 calls
   * that every rank sharing the dataset's communicator must invoke. The only
   * difference from dxplid_coll is H5Pset_dxpl_mpio_collective_opt() just
   * below, which permits (but does not require) HDF5 to satisfy that
   * collective call via independent low-level MPI-IO operations rather than
   * collective I/O. */
  file->dxplid_indep = H5Pcreate(H5P_DATASET_XFER);
  if(file->dxplid_indep == H5I_INVALID_HID){
    return pio_err(ios, file, PIO_EHDF5ERR, __FILE__, __LINE__,
                   "Creating file (%s) using HDF5 iotype failed. "
                   "The low level (HDF5) I/O library call failed to create a new dataset transfer property list (collective data transfer, individual low-level I/O)",
                   filename);
  }

  if(H5Pset_dxpl_mpio(file->dxplid_indep, H5FD_MPIO_COLLECTIVE) < 0){
    return pio_err(ios, file, PIO_EHDF5ERR, __FILE__, __LINE__,
                   "Creating file (%s) using HDF5 iotype failed. "
                   "The low level (HDF5) I/O library call failed to set data transfer mode to collective",
                   filename);
  }

  if(H5Pset_dxpl_mpio_collective_opt(file->dxplid_indep, H5FD_MPIO_INDIVIDUAL_IO) < 0){
    return pio_err(ios, file, PIO_EHDF5ERR, __FILE__, __LINE__,
                   "Creating file (%s) using HDF5 iotype failed. "
                   "The low level (HDF5) I/O library call failed to permit individual (vs. collective) low-level I/O for the collective data transfer",
                   filename);
  }

  /* Writing _NCProperties attribute */
  const char* attr_name = "_NCProperties";
  char nc_properties[PIO_MAX_NAME];
  unsigned int major, minor, release;

  if(H5get_libversion(&major, &minor, &release) < 0){
    return pio_err(ios, file, PIO_EHDF5ERR, __FILE__, __LINE__,
                   "Creating file (%s) using HDF5 iotype failed. "
                   "The low level (HDF5) I/O library call failed to retrieve the the version of the HDF5 library",
                   filename);
  }

  snprintf(nc_properties, PIO_MAX_NAME,
           "version=2,scorpio=%d.%d.%d,hdf5=%1u.%1u.%1u",
           PIO_VERSION_MAJOR, PIO_VERSION_MINOR, PIO_VERSION_PATCH,
           major, minor, release);

  hid_t attr_id;
  hsize_t asize = strlen(nc_properties);
  hid_t loc_id = file->hdf5_file_id;

  hid_t space_id = H5Screate(H5S_SCALAR);
  if(space_id == H5I_INVALID_HID){
    return pio_err(ios, file, PIO_EHDF5ERR, __FILE__, __LINE__,
                   "Creating file (%s) using HDF5 iotype failed. "
                   "The low level (HDF5) I/O library call failed to create a new scalar dataspace",
                   filename);
  }

  hid_t h5_string_type = H5Tcopy(H5T_C_S1);
  if(h5_string_type == H5I_INVALID_HID){
    return pio_err(ios, file, PIO_EHDF5ERR, __FILE__, __LINE__,
                   "Creating file (%s) using HDF5 iotype failed. "
                   "The low level (HDF5) I/O library call failed to make a copy of the predefined string datatype in C",
                   filename);
  }

  assert(asize > 0);
  if(H5Tset_size(h5_string_type, asize) < 0){
    return pio_err(ios, file, PIO_EHDF5ERR, __FILE__, __LINE__,
                   "Creating file (%s) using HDF5 iotype failed. "
                   "The low level (HDF5) I/O library call failed to set the total size (%ld bytes) for a derived C-style string datatype",
                   filename, asize);
  }

  if(H5Tset_strpad(h5_string_type, H5T_STR_NULLTERM) < 0){
    return pio_err(ios, file, PIO_EHDF5ERR, __FILE__, __LINE__,
                   "Creating file (%s) using HDF5 iotype failed. "
                   "The low level (HDF5) I/O library call failed to define the type of padding (NULL-terminated) used for a derived C-style string datatype",
                   filename);
  }

  if(H5Tset_cset(h5_string_type, H5T_CSET_ASCII) < 0){
    return pio_err(ios, file, PIO_EHDF5ERR, __FILE__, __LINE__,
                   "Creating file (%s) using HDF5 iotype failed. "
                   "The low level (HDF5) I/O library call failed to set the character set (US ASCII) to be used in a derived C-style string datatype",
                   filename);
  }

  /* H5Aexists() returns zero (false), a positive (true) or a negative (failure) value */
  htri_t att_exists = H5Aexists(loc_id, attr_name);
  if(att_exists > 0) { assert(0); }
  else if(att_exists == 0){
    attr_id = H5Acreate2(loc_id, attr_name, h5_string_type, space_id, H5P_DEFAULT, H5P_DEFAULT);
    if(attr_id == H5I_INVALID_HID){
      return pio_err(ios, file, PIO_EHDF5ERR, __FILE__, __LINE__,
                     "Creating file (%s) using HDF5 iotype failed. "
                     "The low level (HDF5) I/O library call failed to create a new attribute (%s) attached to the file",
                     filename, attr_name);
    }
  }
  else{
    /* Error determining whether an attribute with a given name exists on an object */
    return pio_err(ios, file, PIO_EHDF5ERR, __FILE__, __LINE__,
                   "Creating file (%s) using HDF5 iotype failed. "
                   "The low level (HDF5) I/O library call failed to determine whether an attribute (%s) exists on the file",
                   filename, attr_name);
  }

  if(H5Awrite(attr_id, h5_string_type, nc_properties) < 0){
    return pio_err(ios, file, PIO_EHDF5ERR, __FILE__, __LINE__,
                   "Creating file (%s) using HDF5 iotype failed. "
                   "The low level (HDF5) I/O library call failed to write an attribute (%s) attached to the file",
                   filename, attr_name);
  }

  if(H5Sclose(space_id) < 0){
    return pio_err(ios, file, PIO_EHDF5ERR, __FILE__, __LINE__,
                   "Creating file (%s) using HDF5 iotype failed. "
                   "The low level (HDF5) I/O library call failed to release a scalar dataspace",
                   filename);
  }

  if(H5Aclose(attr_id) < 0){
    return pio_err(ios, file, PIO_EHDF5ERR, __FILE__, __LINE__,
                   "Creating file (%s) using HDF5 iotype failed. "
                   "The low level (HDF5) I/O library call failed to close an attribute (%s) attached to the file",
                   filename, attr_name);
  }

  if(H5Tclose(h5_string_type) < 0){
    return pio_err(ios, file, PIO_EHDF5ERR, __FILE__, __LINE__,
                   "Creating file (%s) using HDF5 iotype failed. "
                   "The low level (HDF5) I/O library call failed to release a derived C-style string datatype "
                   "used by an attribute (%s) attached to the file",
                   filename, attr_name);
  }

  return PIO_NOERR;
}

/* Create HDF5 dataset property ID */
static hid_t spio_create_hdf5_dataset_pid(iosystem_desc_t *ios, file_desc_t *file, const char *var_name, const std::vector<hsize_t> &max_dim_sz, nc_type var_type)
{
  herr_t ret;
  hid_t dpid = H5I_INVALID_HID;

  std::size_t var_ndims = max_dim_sz.size();

  assert((ios != NULL) && (file != NULL) && (var_ndims >= 0));

  bool var_has_more_than_four_dims = (max_dim_sz.size() > 4) ? true : false;
  bool var_has_only_unlimited_dims = true;
  bool var_is_scalar = true;
  for(std::vector<hsize_t>::const_iterator citer = max_dim_sz.cbegin(); citer != max_dim_sz.cend(); ++citer){
    if(*citer != H5S_UNLIMITED){
      var_has_only_unlimited_dims = false;
      if(*citer != 1) { var_is_scalar = false; }
    }
  }

  /* Initialize the compression filter property list */
  dpid = H5Pcreate(H5P_DATASET_CREATE);
  assert(dpid != H5I_INVALID_HID);

  /* We currently support compression for non-scalar data */
  if(file->iotype != PIO_IOTYPE_HDF5C) return dpid;
  if((var_ndims < 1) || (var_type == NC_CHAR)){
    std::string msg("Disabling HDF5 compression for variable");
      msg += std::string("(name=") + std::string(var_name) + std::string(", file=") + std::string(pio_get_fname_from_file(file)) + std::string(")");
      msg += (var_ndims < 1) ? std::string(" since its a scalar variable") : std::string(" since its a string/char variable");
    PIOc_warn(ios->iosysid, file->fh, __FILE__, __LINE__, msg.c_str());
    return dpid;
  }

  /* Check if any variables have compression disabled by the user */
  /* FIXME: Variables written out in a chunk size different from the one defined can cause hangs
   * e.g. E3SM variables : decomp_type, numlev, hwrt_prec, avgflag, fillvalue,
   *  meridional_complement, zonal_complement
   */
#ifndef SPIO_NO_CXX_REGEX
  std::regex vname_override_rgx(SPIO_OVERRIDE_HDF5_COMPRESSION_VNAME_REGEX);
  if(var_name && std::regex_match(std::string(var_name), vname_override_rgx)){
    std::string msg("Disabling HDF5 compression for variable");
      msg += std::string("(name=") + std::string(var_name) + std::string(", file=") + std::string(pio_get_fname_from_file(file)) + std::string(")");
      msg += std::string(" since it matches the user specified regex");
      msg += std::string(" (SPIO_OVERRIDE_HDF5_COMPRESSION_VNAME_REGEX=\"") + std::string(SPIO_OVERRIDE_HDF5_COMPRESSION_VNAME_REGEX) + std::string("\")");
    PIOc_warn(ios->iosysid, file->fh, __FILE__, __LINE__, msg.c_str());
    return dpid;
  }
#endif

#ifdef _SPIO_HDF5_USE_COMPRESSION

#ifdef _SPIO_HDF5_USE_LOSSY_COMPRESSION

#ifdef _SPIO_HAS_H5Z_ZFP
  /* Avoid ZFP compression for vars with only unlimited dims */
  if(var_has_only_unlimited_dims || var_is_scalar || var_has_more_than_four_dims){
    std::string msg("Disabling HDF5 ZFP compression for variable");
      msg += std::string("(name=") + std::string(var_name) + std::string(", file=") + std::string(pio_get_fname_from_file(file)) + std::string(")");
      msg += (var_has_only_unlimited_dims) ? std::string(" since it only has unlimited dims") :
              ((var_is_scalar) ? std::string(" since it is essentially a scalar variable") : std::string(" since variable has more than 4 dimensions"));
    PIOc_warn(ios->iosysid, file->fh, __FILE__, __LINE__, msg.c_str());
    return dpid;
  }

  if(SPIO_HDF5_ZFP_COMPRESSION_MODE == "H5Z_ZFP_MODE_RATE"){
    /* Lossy compression : Fixed bit rate : Number of bits used for compressed values is fixed, e.g. 16 */
    ret = H5Pset_zfp_rate(dpid, SPIO_HDF5_ZFP_COMPRESSION_RATE);
    if(ret < 0){
      PIOc_warn(ios->iosysid, file->fh, __FILE__, __LINE__, "Setting HDF5 ZFP filter compression rate failed (ignoring specific compression bit rate)");
    }
  }
  else if(SPIO_HDF5_ZFP_COMPRESSION_MODE == "H5Z_ZFP_MODE_PRECISION"){
    /* Lossy compression : Fixed precision Variable bit rate : Number of bits used for original value is fixed. e.g. 16 */
    ret = H5Pset_zfp_precision(dpid, SPIO_HDF5_ZFP_PRECISION);
    if(ret < 0){
      PIOc_warn(ios->iosysid, file->fh, __FILE__, __LINE__, "Setting HDF5 ZFP filter relative error bound failed (continuing with the default error bounds)");
    }
  }
  else if(SPIO_HDF5_ZFP_COMPRESSION_MODE == "H5Z_ZFP_MODE_ACCURACY"){
    /* Lossy compression : Fixed accuracy Variable bit rate : Absolute error between original and compressed values is bound e.g. 0.001 */
    ret = H5Pset_zfp_accuracy(dpid, SPIO_HDF5_ZFP_ACCURACY);
    if(ret < 0){
      PIOc_warn(ios->iosysid, file->fh, __FILE__, __LINE__, "Setting HDF5 ZFP filter absolute error bound failed (continuing with the default error bounds)");
    }
  }
  else if(SPIO_HDF5_ZFP_COMPRESSION_MODE == "H5Z_ZFP_MODE_REVERSIBLE"){
    /* Lossless compression */
    ret = H5Pset_zfp_reversible(dpid);
    if(ret < 0){
      PIOc_warn(ios->iosysid, file->fh, __FILE__, __LINE__, "Setting HDF5 ZFP filter for lossless compression failed (ignoring compression option)");
    }
  }
#endif

#else /* lossless compression, ifdef _SPIO_HDF5_USE_LOSSY_COMPRESSION */

#ifdef _SPIO_HAS_H5Z_BLOSC2
  /* Lossless compression : Default Blosc2 + ZSTD */
  unsigned int cd_values[7];
  cd_values[4] = SPIO_HDF5_BLOSC2_COMPRESSION_LEVEL; // compression level
  cd_values[5] = SPIO_HDF5_BLOSC2_SHUFFLE_METHOD; // shuffle option
  cd_values[6] = SPIO_HDF5_BLOSC2_COMPRESSION_LIBRARY; // Use ZSTD for compression
  ret = H5Pset_filter(dpid, FILTER_BLOSC2, H5Z_FLAG_OPTIONAL, 7, cd_values);
  if(ret < 0){
    PIOc_warn(ios->iosysid, file->fh, __FILE__, __LINE__, "User requested lossless compression, but setting HDF5 Blosc2 filter failed. Writing data without compression");
  }
#endif

#endif /* ifdef _SPIO_HDF5_USE_LOSSY_COMPRESSION */

#endif /* ifdef _SPIO_HDF5_USE_COMPRESSION */

  /* By default HDF5 does not track the order of creation of the attributes. So the attributes
   * appear based on the alphanumeric order, of the attribute name, in the file. However,
   * H5DSattach_scale calls (even with MPI_Barrier) might fail or hang if attribute creation
   * order is tracked or indexed. Before we have a better workaround, temporarily disable
   * tracking and indexing of attribute creation order.
   */
#if 0
  if(H5Pset_attr_creation_order(dcpl_id, H5P_CRT_ORDER_TRACKED | H5P_CRT_ORDER_INDEXED) < 0){
    return pio_err(ios, file, PIO_EHDF5ERR, __FILE__, __LINE__,
                   "Defining variable (%s, varid = %d) in file (%s, ncid=%d) using HDF5 iotype failed. "
                   "The low level (HDF5) I/O library call failed to set tracking and indexing of attribute creation order",
                   name, varid, pio_get_fname_from_file(file), file->pio_ncid);
  }
#endif

  return dpid;
}

/* Get default chunk size (no of elems) - across each dimension - for variable data. The
 * max chunk size (across all dimensions) is specified via PIO_CHUNK_SIZE (in bytes)
 */
static inline std::vector<hsize_t> spio_get_dim_chunk_sz(iosystem_desc_t *ios, file_desc_t *file,
  const std::string &vname,
  const std::vector<std::string> &dim_names, const std::vector<hsize_t> &dim_sz,
  const std::vector<PIO_Offset> &default_dim_chunk_sz, nc_type xtype)
{
  const std::string fname(file->fname);
  const std::string dim_chunk_info(SPIO_DIM_CHUNK_INFO);
  bool user_provided_dim_chunk_info = !dim_chunk_info.empty();

  std::size_t ndims = dim_sz.size();
  std::vector<hsize_t> dim_chunk_sz = dim_sz;

  /* Unlimited dimensions have a chunk size of 1 */
  std::transform(dim_chunk_sz.begin(), dim_chunk_sz.end(), dim_chunk_sz.begin(),
                  [](hsize_t i) { return (i != H5S_UNLIMITED) ? i : 1; });

  /* No chunking for scalars and 1D vars */
  if(ndims <= 1) { return dim_chunk_sz; }

  /* Search/Match using ioid is not required, passing -1 for ioid */
  if(!PIO_Util::spio_chunk_regex_match(-1, fname, vname)){
    std::string msg = std::string("Disabling chunking for variable. File name ")
                        + "(" + fname + ")" + " or variable name " + "(" + vname
                        + ") did not match chunking regex "
                        + "(SPIO_ENABLE_CHUNKING_REGEX = " + SPIO_ENABLE_CHUNKING_REGEX + ")";
    PIOc_warn(ios->iosysid, file->fh, __FILE__, __LINE__, msg.c_str());
    return dim_chunk_sz;
  }

  /* Number of elements corresponding to PIO_CHUNK_SIZE */
  double chunk_nelems = static_cast<double>(PIO_CHUNK_SIZE)/static_cast<double>(spio_get_nc_type_size(xtype));
  /* Assuming that elements are evenly distributed across all non-unlimited dimensions,
   * Total (across all dimensions) chunked elements = (d * d * ...(n -1) times), where d is the size of each
   * dimension
   */
  hsize_t chunk_per_dim_nelems = static_cast<hsize_t>(pow(chunk_nelems, 1.0/(ndims - 1) ));

  for(std::size_t i = 0; i < ndims; i++){
    if(!user_provided_dim_chunk_info){
      /* Chunk size across UNLIMITED dimension is 1 */
      dim_chunk_sz[i] = (dim_sz[i] != H5S_UNLIMITED) ? (std::min(chunk_per_dim_nelems, dim_sz[i])) : 1;
    }
    else{
      /* User specified dim chunk info, if default_dim_chunk_sz (parsed from user provided dim chunk info)
       * is 0 no chunking for that dim.
       */
      if(default_dim_chunk_sz[i] != 0){
        dim_chunk_sz[i] = default_dim_chunk_sz[i];
        std::string msg = std::string("Setting user specified chunk size for variable. File name ")
                            + "(" + fname + ")" + ", variable name " + "(" + vname + ")"
                            + ", dimension name " + "(" + dim_names[i] + ")"
                            + ", chunk size = " + std::to_string(static_cast<long>(dim_chunk_sz[i]));
        PIOc_warn(ios->iosysid, file->fh, __FILE__, __LINE__, msg.c_str());
      }
    }
  }

  return dim_chunk_sz;
}

/* Create an HDF5 string type - ASCII + null terminated */
static inline hid_t spio_create_hdf5_str_type(void )
{
  hid_t st = H5Tcopy(H5T_C_S1);
  if(st != H5I_INVALID_HID){
    if(H5Tset_strpad(st, H5T_STR_NULLTERM) < 0){
      H5Tclose(st);
      return H5I_INVALID_HID;
    }
    if(H5Tset_cset(st, H5T_CSET_ASCII) < 0){
      H5Tclose(st);
      return H5I_INVALID_HID;
    }
  }

  return st;
}

/* Write a hidden coordinates attribute (_Netcdf4Coordinates), which lists the dimids of the variable. */
static inline int spio_add_nc_hidden_coord(iosystem_desc_t *ios, file_desc_t *file, int varid,
                                            int ndims, const int *dimidsp)
{
  assert(ios && file && (varid >= 0) && (ndims >= 0));

  /* No coordinate atttribute for scalars */
  if(ndims == 0) { return PIO_NOERR; }

  assert(dimidsp);

  /* Writing "_Netcdf4Coordinates" hidden attribute. This attribute stores the dimension ids of the
   * variable dimensions in an integer array.
   * This attribute is required for NetCDF to read HDF5 output
   */
  const char* attr_name = SPIO_HDF5_ATT_NETCDF4_COORDINATES;

  /* Sanity check : Ensure that "_Netcdf4Coordinates" attribute does not exist */
  htri_t attr_exists = H5Aexists(file->hdf5_vars[varid].hdf5_dataset_id, attr_name);
  assert(attr_exists == 0);

  /* Create dataspace for the attribute i.e., space for integer array to store the dimension ids */
  std::array<hsize_t, 1> coords_len = {static_cast<hsize_t>(ndims)};
  hid_t coords_space_id = H5Screate_simple(1, coords_len.data(), NULL);
  if(coords_space_id == H5I_INVALID_HID){
    return pio_err(ios, file, PIO_EHDF5ERR, __FILE__, __LINE__,
                   "Defining variable (%s, varid = %d) in file (%s, ncid=%d) using HDF5 iotype failed. "
                   "The low level (HDF5) I/O library call failed to create a new simple dataspace",
                   pio_get_vname_from_file(file, varid), varid, pio_get_fname_from_file(file), file->pio_ncid);
  }

  /* Create the hidden attribute */
  hid_t coords_att_id = H5Acreate2(file->hdf5_vars[varid].hdf5_dataset_id, attr_name,
                                    H5T_NATIVE_INT, coords_space_id, H5P_DEFAULT, H5P_DEFAULT);
  if(coords_att_id == H5I_INVALID_HID){
    return pio_err(ios, file, PIO_EHDF5ERR, __FILE__, __LINE__,
                   "Defining variable (%s, varid = %d) in file (%s, ncid=%d) using HDF5 iotype failed. "
                   "The low level (HDF5) I/O library call failed to create a new attribute (%s) attached to the variable",
                   pio_get_vname_from_file(file, varid), varid, pio_get_fname_from_file(file), file->pio_ncid, attr_name);
  }

  /* Write the dimension ids */
  if(H5Awrite(coords_att_id, H5T_NATIVE_INT, dimidsp) < 0){
    return pio_err(ios, file, PIO_EHDF5ERR, __FILE__, __LINE__,
                   "Defining variable (%s, varid = %d) in file (%s, ncid=%d) using HDF5 iotype failed. "
                   "The low level (HDF5) I/O library call failed to write an attribute (%s) attached to the variable",
                   pio_get_vname_from_file(file, varid), varid, pio_get_fname_from_file(file), file->pio_ncid, attr_name);
  }

  if(H5Aclose(coords_att_id) < 0){
    return pio_err(ios, file, PIO_EHDF5ERR, __FILE__, __LINE__,
                   "Defining variable (%s, varid = %d) in file (%s, ncid=%d) using HDF5 iotype failed. "
                   "The low level (HDF5) I/O library call failed to close an attribute (%s) attached to the variable",
                   pio_get_vname_from_file(file, varid), varid, pio_get_fname_from_file(file), file->pio_ncid, attr_name);
  }

  if(H5Sclose(coords_space_id) < 0){
    return pio_err(ios, file, PIO_EHDF5ERR, __FILE__, __LINE__,
                   "Defining variable (%s, varid = %d) in file (%s, ncid=%d) using HDF5 iotype failed. "
                   "The low level (HDF5) I/O library call failed to release a simple dataspace",
                   pio_get_vname_from_file(file, varid), varid, pio_get_fname_from_file(file), file->pio_ncid);
  }

  return PIO_NOERR;
}

int spio_hdf5_def_var(iosystem_desc_t *ios, file_desc_t *file, const char *name,
                      nc_type xtype, int ndims, const int *dimidsp, int varid)
{
  int ret = PIO_NOERR;

  assert(ios && file && name && ndims >= 0 && varid >= 0);
  assert((ndims == 0) || dimidsp);
  assert((file->iotype == PIO_IOTYPE_HDF5) || (file->iotype == PIO_IOTYPE_HDF5C));
  assert(SPIO_Util::Iosys_Util::is_file_owning_io_proc(ios, file));

  /* Cache the dim sizes for HDF5 calls */
  std::vector<hsize_t> dim_sz(ndims), max_dim_sz(ndims);
  std::vector<PIO_Offset> default_dim_chunk_sz(ndims);
  std::vector<std::string> dim_names(ndims);
  for(int i = 0; i < ndims; i++){
    if(file->hdf5_dims[dimidsp[i]].len != PIO_UNLIMITED){
      dim_sz[i] = max_dim_sz[i] = file->hdf5_dims[dimidsp[i]].len;
    }
    else{
      dim_sz[i] = 1;
      max_dim_sz[i] = H5S_UNLIMITED;
    }
    default_dim_chunk_sz[i] = file->hdf5_dims[dimidsp[i]].chunk_sz;
    dim_names[i] = file->hdf5_dims[dimidsp[i]].name;
  }

  /* Create HDF5 dataset (and optionally add filters as needed) */
  hid_t dcpl_id = spio_create_hdf5_dataset_pid(ios, file, name, max_dim_sz, xtype);
  if(dcpl_id == H5I_INVALID_HID){
    return pio_err(ios, file, PIO_EHDF5ERR, __FILE__, __LINE__,
                   "Defining variable (%s, varid = %d) in file (%s, ncid=%d) using HDF5 iotype failed. "
                   "The low level (HDF5) I/O library call failed to create a new dataset creation property list",
                   name, varid, pio_get_fname_from_file(file), file->pio_ncid);
  }

  file->hdf5_vars[varid].hdf5_type = (xtype == NC_CHAR) ? spio_create_hdf5_str_type() : spio_nc_type_to_hdf5_type(xtype);
  assert(file->hdf5_vars[varid].hdf5_type != H5I_INVALID_HID);

  /* Set default chunk size for variable data */
  if(ndims > 0){
    if(H5Pset_chunk(dcpl_id, ndims, spio_get_dim_chunk_sz(ios, file, name, dim_names, max_dim_sz, default_dim_chunk_sz, xtype).data()) < 0){
      return pio_err(ios, file, PIO_EHDF5ERR, __FILE__, __LINE__,
                     "Defining variable (%s, varid = %d) in file (%s, ncid=%d) using HDF5 iotype failed. "
                     "The low level (HDF5) I/O library call failed to set the size of the chunks used to store a chunked layout dataset",
                     name, varid, pio_get_fname_from_file(file), file->pio_ncid);
    }
  }

  /* Create a simple dataspace to define the global variable dimensions */
  hid_t sid = H5Screate_simple(ndims, dim_sz.data(), max_dim_sz.data());
  if(sid == H5I_INVALID_HID){
    return pio_err(ios, file, PIO_EHDF5ERR, __FILE__, __LINE__,
                   "Defining variable (%s, varid = %d) in file (%s, ncid=%d) using HDF5 iotype failed. "
                   "The low level (HDF5) I/O library call failed to create a new simple dataspace",
                   name, varid, pio_get_fname_from_file(file), file->pio_ncid);
  }

  /* Define the variable */
  const char* dataset_name = (file->hdf5_vars[varid].alt_name == NULL)? name : file->hdf5_vars[varid].alt_name;
  file->hdf5_vars[varid].hdf5_dataset_id = H5Dcreate2(file->hdf5_file_id, dataset_name, file->hdf5_vars[varid].hdf5_type,
                                                      sid, H5P_DEFAULT, dcpl_id, H5P_DEFAULT);
  if(file->hdf5_vars[varid].hdf5_dataset_id < 0){
    return pio_err(ios, file, PIO_EHDF5ERR, __FILE__, __LINE__,
                   "Defining variable (%s, varid = %d) in file (%s, ncid=%d) using HDF5 iotype failed. "
                   "The low level (HDF5) I/O library call failed to create a new dataset (%s) for the variable",
                   name, varid, pio_get_fname_from_file(file), file->pio_ncid, dataset_name);
  }

  if(H5Sclose(sid) < 0){
    return pio_err(ios, file, PIO_EHDF5ERR, __FILE__, __LINE__,
                   "Defining variable (%s, varid = %d) in file (%s, ncid=%d) using HDF5 iotype failed. "
                   "The low level (HDF5) I/O library call failed to release a simple dataspace",
                   name, varid, pio_get_fname_from_file(file), file->pio_ncid);
  }

  if(H5Pclose(dcpl_id) < 0){
    return pio_err(ios, file, PIO_EHDF5ERR, __FILE__, __LINE__,
                   "Defining variable (%s, varid = %d) in file (%s, ncid=%d) using HDF5 iotype failed. "
                   "The low level (HDF5) I/O library call failed to close a dataset creation property list",
                   name, varid, pio_get_fname_from_file(file), file->pio_ncid);
  }

  /* Add a hidden attribute, "_Netcdf4Coordinates", to store var dimension ids so that NetCDF can read the var */
  if(spio_add_nc_hidden_coord(ios, file, varid, ndims, dimidsp) != PIO_NOERR){
    return pio_err(ios, file, PIO_EHDF5ERR, __FILE__, __LINE__,
                   "Defining variable (%s, varid = %d) in file (%s, ncid=%d) using HDF5 iotype failed. "
                   "Adding NetCDF hidden coordinate attribute failed",
                   pio_get_vname_from_file(file, varid), varid, pio_get_fname_from_file(file), file->pio_ncid);
  }

  return PIO_NOERR;
}

static int spio_hdf5_sync_defs(iosystem_desc_t *ios, file_desc_t *file)
{
  int i = 0, ret = PIO_NOERR;

  assert(ios && file);
  assert((file->iotype == PIO_IOTYPE_HDF5) || (file->iotype == PIO_IOTYPE_HDF5C));
  assert(SPIO_Util::Iosys_Util::is_file_owning_io_proc(ios, file));

  /* Step 1 : Process dimensions with no coordinate variables associated with it */
  for(i = 0; i < file->hdf5_num_dims; i++){
    /* For dimensions without an associated coordinate var, define them here. However since the
     * the user can call redef() multiple times define it only its not already defined/valid
     */
    if(!file->hdf5_dims[i].has_coord_var && (file->hdf5_dims[i].hdf5_dataset_id == H5I_INVALID_HID)){
      hid_t space_id, dcpl_id = H5I_INVALID_HID, dimscale_id;
      hsize_t dims[1], max_dims[1], chunk_dims[1] = {1};

      dcpl_id = H5Pcreate(H5P_DATASET_CREATE);
      if(dcpl_id == H5I_INVALID_HID){
        return pio_err(ios, file, PIO_EHDF5ERR, __FILE__, __LINE__,
                       "Syncing definitions of variables/attributes in file (%s, ncid=%d) using HDF5 iotype failed. "
                       "The low level (HDF5) I/O library call failed to create a new dataset creation property list",
                       pio_get_fname_from_file(file), file->pio_ncid);
      }

      /* H5DSattach_scale calls (even with MPI_Barrier) might fail or hang if attribute creation
       * order is tracked or indexed. Before we have a better workaround, temporarily disable
       * tracking and indexing of attribute creation order. */
#if 0
      if(H5Pset_attr_creation_order(dcpl_id, H5P_CRT_ORDER_TRACKED | H5P_CRT_ORDER_INDEXED) < 0){
        return pio_err(ios, file, PIO_EHDF5ERR, __FILE__, __LINE__,
                       "Syncing definitions of variables/attributes in file (%s, ncid=%d) using HDF5 iotype failed. "
                       "The low level (HDF5) I/O library call failed to set tracking and indexing of attribute creation order",
                       pio_get_fname_from_file(file), file->pio_ncid);
      }
#endif

      /* Set size of dataset to size of dimension. */
      max_dims[0] = dims[0] = file->hdf5_dims[i].len;

      /* If this dimension scale is unlimited, set up chunking with a chunksize of 1. */
      if(max_dims[0] == PIO_UNLIMITED){
        max_dims[0] = H5S_UNLIMITED;

        if(H5Pset_chunk(dcpl_id, 1, chunk_dims) < 0){
          return pio_err(ios, file, PIO_EHDF5ERR, __FILE__, __LINE__,
                         "Syncing definitions of variables/attributes in file (%s, ncid=%d) using HDF5 iotype failed. "
                         "The low level (HDF5) I/O library call failed to set the size of the chunks used to store a chunked layout dataset",
                         pio_get_fname_from_file(file), file->pio_ncid);
        }
      }

      space_id = H5Screate_simple(1, dims, max_dims);
      if(space_id == H5I_INVALID_HID){
        return pio_err(ios, file, PIO_EHDF5ERR, __FILE__, __LINE__,
                       "Syncing definitions of variables/attributes in file (%s, ncid=%d) using HDF5 iotype failed. "
                       "The low level (HDF5) I/O library call failed to create a new simple dataspace",
                       pio_get_fname_from_file(file), file->pio_ncid);
      }

      /* Create a dataset that will be converted to a dimension scale. */
      dimscale_id = H5Dcreate2(file->hdf5_file_id, file->hdf5_dims[i].name, H5T_IEEE_F32BE,
                               space_id, H5P_DEFAULT, dcpl_id, H5P_DEFAULT);
      if(dimscale_id < 0){
        return pio_err(ios, file, PIO_EHDF5ERR, __FILE__, __LINE__,
                       "Syncing definitions of variables/attributes in file (%s, ncid=%d) using HDF5 iotype failed. "
                       "The low level (HDF5) I/O library call failed to create a new dataset (%s) that will be converted to a dimension scale",
                       pio_get_fname_from_file(file), file->pio_ncid, file->hdf5_dims[i].name);
      }

      char dimscale_name[PIO_MAX_NAME];
      snprintf(dimscale_name, PIO_MAX_NAME, "%s%10d", "This is a netCDF dimension but not a netCDF variable.", (int)dims[0]);

      if(H5DSset_scale(dimscale_id, dimscale_name) < 0){
        return pio_err(ios, file, PIO_EHDF5ERR, __FILE__, __LINE__,
                       "Syncing definitions of variables/attributes in file (%s, ncid=%d) using HDF5 iotype failed. "
                       "The low level (HDF5) I/O library call failed to convert a dataset (for dimension %s) to a dimension scale",
                       pio_get_fname_from_file(file), file->pio_ncid, file->hdf5_dims[i].name);
      }

      file->hdf5_dims[i].hdf5_dataset_id = dimscale_id;

      /* Write a special attribute (_Netcdf4Dimid) for the netCDF-4 dimension ID. */
      hid_t dimid_att_id;
      htri_t attr_exists;

      hid_t dimid_space_id = H5Screate(H5S_SCALAR);
      if(dimid_space_id == H5I_INVALID_HID){
        return pio_err(ios, file, PIO_EHDF5ERR, __FILE__, __LINE__,
                       "Syncing definitions of variables/attributes in file (%s, ncid=%d) using HDF5 iotype failed. "
                       "The low level (HDF5) I/O library call failed to create a new scalar dataspace",
                       pio_get_fname_from_file(file), file->pio_ncid);
      }

      /* Writing _Netcdf4Dimid attribute */
      const char* attr_name = SPIO_HDF5_ATT_NETCDF4_DIMID;

      /* H5Aexists() returns zero (false), a positive (true) or a negative (failure) value */
      attr_exists = H5Aexists(dimscale_id, attr_name);
      if(attr_exists > 0) { assert(0); }
      else if(attr_exists == 0){
        dimid_att_id = H5Acreate2(dimscale_id, attr_name,
                                  H5T_NATIVE_INT, dimid_space_id, H5P_DEFAULT, H5P_DEFAULT);
        if(dimid_att_id == H5I_INVALID_HID){
          return pio_err(ios, file, PIO_EHDF5ERR, __FILE__, __LINE__,
                         "Syncing definitions of variables/attributes in file (%s, ncid=%d) using HDF5 iotype failed. "
                         "The low level (HDF5) I/O library call failed to create a new attribute (%s) attached to a dimension scale (%s)",
                         pio_get_fname_from_file(file), file->pio_ncid, attr_name, file->hdf5_dims[i].name);
        }
      }
      else{
        /* Error determining whether an attribute with a given name exists on an object */
        return pio_err(ios, file, PIO_EHDF5ERR, __FILE__, __LINE__,
                       "Syncing definitions of variables/attributes in file (%s, ncid=%d) using HDF5 iotype failed. "
                       "The low level (HDF5) I/O library call failed to determine whether an attribute (%s) exists on a dimension scale (%s)",
                       pio_get_fname_from_file(file), file->pio_ncid, attr_name, file->hdf5_dims[i].name);
      }

      if(H5Awrite(dimid_att_id, H5T_NATIVE_INT, &i) < 0){
        return pio_err(ios, file, PIO_EHDF5ERR, __FILE__, __LINE__,
                       "Syncing definitions of variables/attributes in file (%s, ncid=%d) using HDF5 iotype failed. "
                       "The low level (HDF5) I/O library call failed to write an attribute (%s) attached to a dimension scale (%s)",
                       pio_get_fname_from_file(file), file->pio_ncid, attr_name, file->hdf5_dims[i].name);
      }

      if(H5Sclose(dimid_space_id) < 0){
        return pio_err(ios, file, PIO_EHDF5ERR, __FILE__, __LINE__,
                       "Syncing definitions of variables/attributes in file (%s, ncid=%d) using HDF5 iotype failed. "
                       "The low level (HDF5) I/O library call failed to release a scalar dataspace",
                       pio_get_fname_from_file(file), file->pio_ncid);
      }

      if(H5Aclose(dimid_att_id) < 0){
        return pio_err(ios, file, PIO_EHDF5ERR, __FILE__, __LINE__,
                       "Syncing definitions of variables/attributes in file (%s, ncid=%d) using HDF5 iotype failed. "
                       "The low level (HDF5) I/O library call failed to close an attribute (%s) attached to a dimension scale (%s)",
                       pio_get_fname_from_file(file), file->pio_ncid, attr_name, file->hdf5_dims[i].name);
      }

      if(H5Sclose(space_id) < 0){
        return pio_err(ios, file, PIO_EHDF5ERR, __FILE__, __LINE__,
                       "Syncing definitions of variables/attributes in file (%s, ncid=%d) using HDF5 iotype failed. "
                       "The low level (HDF5) I/O library call failed to release a simple dataspace",
                       pio_get_fname_from_file(file), file->pio_ncid);
      }

      if(H5Pclose(dcpl_id) < 0){
        return pio_err(ios, file, PIO_EHDF5ERR, __FILE__, __LINE__,
                       "Syncing definitions of variables/attributes in file (%s, ncid=%d) using HDF5 iotype failed. "
                       "The low level (HDF5) I/O library call failed to close a dataset creation property list",
                       pio_get_fname_from_file(file), file->pio_ncid);
      }
    }
  }

  /* Step 2 : Process coordinate variables and associated dimensions */
  for(i = 0; i < file->hdf5_num_vars; i++){
    /* Note: For async I/O operations enddef() calls queued before
     * the HDF5 variable is defined will see partially initialized
     * "files" (file->hdf5_vars[i] is partially inited)
     */
    if(file->hdf5_vars[i].hdf5_dataset_id == H5I_INVALID_HID) { continue; }
    /* Upgrade the dataset of a coordinate variable to a dimension scale */
    if(file->hdf5_vars[i].is_coord_var){
      /* Write a special attribute (_Netcdf4Dimid) for the netCDF-4 dimension ID. */
      hid_t dimscale_id = file->hdf5_vars[i].hdf5_dataset_id;
      hid_t dimid_att_id;
      htri_t attr_exists;

      /* Writing _Netcdf4Dimid attribute */
      const char* attr_name = SPIO_HDF5_ATT_NETCDF4_DIMID;

      attr_exists = H5Aexists(dimscale_id, attr_name);
      if(attr_exists < 0){
        /* Error determining whether an attribute with a given name exists on an object */
        return pio_err(ios, file, PIO_EHDF5ERR, __FILE__, __LINE__,
                       "Syncing definitions of variables/attributes in file (%s, ncid=%d) using HDF5 iotype failed. "
                       "The low level (HDF5) I/O library call failed to determine whether an attribute (%s) exists on a dimension scale (%s)",
                       pio_get_fname_from_file(file), file->pio_ncid, attr_name, file->hdf5_vars[i].name);
      }

      if(attr_exists > 0){
        /* If redef/enddef is called, potentially multiple times,
         * this attribute might already have been created
         */
        continue;
      }

      if(H5DSset_scale(file->hdf5_vars[i].hdf5_dataset_id, file->hdf5_vars[i].name) < 0){
        return pio_err(ios, file, PIO_EHDF5ERR, __FILE__, __LINE__,
                       "Syncing definitions of variables/attributes in file (%s, ncid=%d) using HDF5 iotype failed. "
                       "The low level (HDF5) I/O library call failed to convert a dataset (for coordinate variable %s) to a dimension scale",
                       pio_get_fname_from_file(file), file->pio_ncid, file->hdf5_vars[i].name);
      }

      assert(file->hdf5_vars[i].ndims > 0);
      int dimid = file->hdf5_vars[i].hdf5_dimids[0];
      file->hdf5_dims[dimid].hdf5_dataset_id = file->hdf5_vars[i].hdf5_dataset_id;

      hid_t dimid_space_id = H5Screate(H5S_SCALAR);
      if(dimid_space_id == H5I_INVALID_HID){
        return pio_err(ios, file, PIO_EHDF5ERR, __FILE__, __LINE__,
                       "Syncing definitions of variables/attributes in file (%s, ncid=%d) using HDF5 iotype failed. "
                       "The low level (HDF5) I/O library call failed to create a new scalar dataspace",
                       pio_get_fname_from_file(file), file->pio_ncid);
      }

      dimid_att_id = H5Acreate2(dimscale_id, attr_name,
                                H5T_NATIVE_INT, dimid_space_id, H5P_DEFAULT, H5P_DEFAULT);
      if(dimid_att_id == H5I_INVALID_HID){
        return pio_err(ios, file, PIO_EHDF5ERR, __FILE__, __LINE__,
                       "Syncing definitions of variables/attributes in file (%s, ncid=%d) using HDF5 iotype failed. "
                       "The low level (HDF5) I/O library call failed to create a new attribute (%s) attached to a dimension scale (%s)",
                       pio_get_fname_from_file(file), file->pio_ncid, attr_name, file->hdf5_vars[i].name);
      }

      if(H5Awrite(dimid_att_id, H5T_NATIVE_INT, &dimid) < 0){
        return pio_err(ios, file, PIO_EHDF5ERR, __FILE__, __LINE__,
                       "Syncing definitions of variables/attributes in file (%s, ncid=%d) using HDF5 iotype failed. "
                       "The low level (HDF5) I/O library call failed to write an attribute (%s) attached to a dimension scale (%s)",
                       pio_get_fname_from_file(file), file->pio_ncid, attr_name, file->hdf5_vars[i].name);
      }

      if(H5Aclose(dimid_att_id) < 0){
        return pio_err(ios, file, PIO_EHDF5ERR, __FILE__, __LINE__,
                       "Syncing definitions of variables/attributes in file (%s, ncid=%d) using HDF5 iotype failed. "
                       "The low level (HDF5) I/O library call failed to close an attribute (%s) attached to a dimension scale (%s)",
                       pio_get_fname_from_file(file), file->pio_ncid, attr_name, file->hdf5_vars[i].name);
      }

      if(H5Sclose(dimid_space_id) < 0){
        return pio_err(ios, file, PIO_EHDF5ERR, __FILE__, __LINE__,
                       "Syncing definitions of variables/attributes in file (%s, ncid=%d) using HDF5 iotype failed. "
                       "The low level (HDF5) I/O library call failed to release a scalar dataspace",
                       pio_get_fname_from_file(file), file->pio_ncid);
      }
    }
  }

  /* Step 3 : Process rest of the variables (These are non-coordinate variables). The coordinate
   * variables and associated dimensions need to be defined (Step 2) before we start processing
   * all variables.
   */
  for(i = 0; i < file->hdf5_num_vars; i++){
    /* Note: The def_var for this variable could still be cached (waiting to be executed in future),
     * so proceed attaching the scale only for "defined vars"
     */
    if(!file->hdf5_vars[i].is_coord_var && (file->hdf5_vars[i].hdf5_dataset_id != H5I_INVALID_HID)){
      /* Not a coordinate var */
      int ndims = file->hdf5_vars[i].ndims;
      if(ndims > 0){
        int* dimids = file->hdf5_vars[i].hdf5_dimids;
        for(int j = 0; j < ndims; j++){
          /* Unlike Steps 1 and 2 above, this used to be unconditional,
           * because the only callers of spio_hdf5_enddef()/
           * spio_hdf5_sync_defs() were the original (write-side) def/enddef
           * flow, where re-running this loop on a redef()/enddef() cycle for
           * an already-attached dataset was the extent of the "repeat call"
           * concern. A native HDF5 reopen (spio_hdf5_reopen(), used for a
           * read-only reopen of a SCORPIO-written file) populates
           * file->hdf5_vars[]/hdf5_dims[] with dataset handles for
           * dimension-scale attachments that already exist on disk, and
           * spio_hdf5_close() unconditionally calls spio_hdf5_enddef() to
           * "handle pending defines" - so, for a reopened file, this loop
           * would otherwise call H5DSattach_scale() again on a scale that is
           * already attached. H5DSattach_scale() writes to the file (it
           * updates the DIMENSION_LIST/REFERENCE_LIST attributes), which
           * fails outright on a reopened file's handle (opened read-only by
           * spio_hdf5_reopen()) with an HDF5 "no write intent on file"
           * error. Checking H5DSis_attached() first makes this idempotent,
           * matching Step 1's hdf5_dataset_id/H5I_INVALID_HID check and Step
           * 2's H5Aexists() check just above.
           */
          htri_t is_attached = H5DSis_attached(file->hdf5_vars[i].hdf5_dataset_id,
                                                file->hdf5_dims[dimids[j]].hdf5_dataset_id, j);
          if(is_attached < 0){
            return pio_err(ios, file, PIO_EHDF5ERR, __FILE__, __LINE__,
                           "Syncing definitions of variables/attributes in file (%s, ncid=%d) using HDF5 iotype failed. "
                           "The low level (HDF5) I/O library call failed to determine whether a dimension scale (for dimension %s) is already attached to the %dth dimension of a dataset (for variable %s)",
                           pio_get_fname_from_file(file), file->pio_ncid, file->hdf5_dims[dimids[j]].name, j, file->hdf5_vars[i].name);
          }

          if(is_attached > 0){
            /* Already attached (e.g. a native HDF5 reopen of an already
             * fully-defined file) - nothing to do for this dimension. */
            continue;
          }

          if(H5DSattach_scale(file->hdf5_vars[i].hdf5_dataset_id, file->hdf5_dims[dimids[j]].hdf5_dataset_id, j) < 0){
            return pio_err(ios, file, PIO_EHDF5ERR, __FILE__, __LINE__,
                           "Syncing definitions of variables/attributes in file (%s, ncid=%d) using HDF5 iotype failed. "
                           "The low level (HDF5) I/O library call failed to attach a dimension scale (for dimension %s) to %dth dimension of a dataset (for variable %s)",
                           pio_get_fname_from_file(file), file->pio_ncid, file->hdf5_dims[dimids[j]].name, j, file->hdf5_vars[i].name);
          }

          /* According to HDF5 developers, the H5DS routines are not parallel, so all the ranks are going to be
           * doing the same operations. At some point, with enough iterations of the loop, HDF5 might get out of
           * step between the ranks.
           * Workaround: place a barrier to sync H5DSattach_scale calls.
           */
          MPI_Barrier(file->uses_async_io ? ios->tcomm_info->get_async_io_comm() : ios->tcomm_info->get_io_comm());
        }
      }
    }
  }
  return PIO_NOERR;
}

int spio_hdf5_enddef(iosystem_desc_t *ios, file_desc_t *file)
{
  return spio_hdf5_sync_defs(ios, file);
}

int spio_hdf5_copy_att(iosystem_desc_t *ios, file_desc_t *ifile, int ivarid, const char *name,
                        file_desc_t *ofile, int ovarid)
{
  int ret = PIO_NOERR;

  assert(ios && ifile && ofile && name);
  assert((ifile->iotype == PIO_IOTYPE_HDF5) || (ifile->iotype == PIO_IOTYPE_HDF5C));
  assert((ofile->iotype == PIO_IOTYPE_HDF5) || (ofile->iotype == PIO_IOTYPE_HDF5C));
  assert(SPIO_Util::Iosys_Util::is_file_owning_io_proc(ios, ifile) && SPIO_Util::Iosys_Util::is_file_owning_io_proc(ios, ofile));

  /* Error message template */
  const std::string err_msg = std::string("Copying attribute (") + name + ") associated with variable (varid=" + std::to_string(ivarid) + " in input file (" + pio_get_fname_from_file(ifile) + ", ncid=" + std::to_string(ifile->pio_ncid) + ") to variable (varid=" + std::to_string(ovarid) + ") in file (" + pio_get_fname_from_file(ofile) + ", ncid=" + std::to_string(ofile->pio_ncid) + ") using HDF5 iotype failed.";

  /* Sync any pending defs (attributes) */
  ret = spio_hdf5_sync_defs(ios, ifile);
  if(ret == PIO_NOERR){ ret = spio_hdf5_sync_defs(ios, ofile); }

  /* Read attribute from the input file */
  hid_t iloc_id = (ivarid == PIO_GLOBAL) ? ifile->hdf5_file_id : ifile->hdf5_vars[ivarid].hdf5_dataset_id;

  hid_t iattr_id = H5Aopen(iloc_id, name, H5P_DEFAULT);
  if(iattr_id == H5I_INVALID_HID){
      const std::string lerr_msg = " The low level (HDF5) I/O library call failed to open attribute in input file";
      return pio_err(ios, ifile, PIO_EHDF5ERR, __FILE__, __LINE__, "%s", (err_msg + lerr_msg).c_str());
  }

  hsize_t asize = H5Aget_storage_size(iattr_id);
  hid_t h5_space = H5Aget_space(iattr_id);
  hid_t h5_xtype = H5Aget_type(iattr_id);
  if((asize <= 0) || (h5_space == H5I_INVALID_HID) || (h5_xtype == H5I_INVALID_HID)){
    const std::string lerr_msg = std::string(" The low level (HDF5) I/O library call to ") + ((asize <= 0) ? " get storage size failed" : ((h5_space == H5I_INVALID_HID) ? " get dataspace of attribute failed" : " get type of attribute failed"));
    if(h5_xtype != H5I_INVALID_HID) { H5Tclose(h5_xtype); }
    if(h5_space != H5I_INVALID_HID) { H5Sclose(h5_space); }
    H5Aclose(iattr_id);
    return pio_err(ios, ifile, PIO_EHDF5ERR, __FILE__, __LINE__, "%s", (err_msg + lerr_msg).c_str());
  }

  void *abuf = malloc(static_cast<std::size_t>(asize));
  if(!abuf){
    const std::string lerr_msg = std::string(" Allocating ") + std::to_string(static_cast<std::size_t>(asize)) + " bytes for reading attribute failed";
    H5Tclose(h5_xtype); H5Sclose(h5_space); H5Aclose(iattr_id);
    return pio_err(ios, ifile, PIO_ENOMEM, __FILE__, __LINE__, "%s", (err_msg + lerr_msg).c_str());
  }

  if(H5Aread(iattr_id, h5_xtype, abuf) < 0){
    const std::string lerr_msg = " Reading attribute from input file failed";
    free(abuf); H5Tclose(h5_xtype); H5Sclose(h5_space); H5Aclose(iattr_id);
    return pio_err(ios, ifile, PIO_ENOMEM, __FILE__, __LINE__, "%s", (err_msg + lerr_msg).c_str());
  }

  /* Create attribute in output file and write to it */
  hid_t oloc_id = (ovarid == PIO_GLOBAL) ? ofile->hdf5_file_id : ofile->hdf5_vars[ovarid].hdf5_dataset_id;

  hid_t oattr_id = H5Acreate2(oloc_id, name, h5_xtype, h5_space, H5P_DEFAULT, H5P_DEFAULT);
  if(oattr_id == H5I_INVALID_HID){
    const std::string lerr_msg = " Creating attribute in ouput file failed";
    free(abuf); H5Tclose(h5_xtype); H5Sclose(h5_space); H5Aclose(iattr_id);
    return pio_err(ios, ofile, PIO_ENOMEM, __FILE__, __LINE__, "%s", (err_msg + lerr_msg).c_str());
  }

  if(H5Awrite(oattr_id, h5_xtype, abuf) < 0){
    const std::string lerr_msg = " Writing attribute to output file failed";
    H5Aclose(oattr_id); free(abuf); H5Tclose(h5_xtype); H5Sclose(h5_space); H5Aclose(iattr_id);
    return pio_err(ios, ofile, PIO_ENOMEM, __FILE__, __LINE__, "%s", (err_msg + lerr_msg).c_str());
  }

  H5Aclose(oattr_id); free(abuf); H5Tclose(h5_xtype); H5Sclose(h5_space); H5Aclose(iattr_id);

  return PIO_NOERR;
}

int spio_hdf5_put_att(iosystem_desc_t *ios, file_desc_t *file, int varid, const char *name,
                      nc_type atttype, PIO_Offset len, const void *op)
{
  int ret = PIO_NOERR;
  hid_t attr_id;
  hid_t space_id;
  hsize_t asize = len;
  htri_t att_exists;
  hid_t loc_id;
  hid_t h5_xtype;

  assert(ios && file && name && op);
  assert((file->iotype == PIO_IOTYPE_HDF5) || (file->iotype == PIO_IOTYPE_HDF5C));
  assert(SPIO_Util::Iosys_Util::is_file_owning_io_proc(ios, file));

  if(varid == PIO_GLOBAL){
    loc_id = file->hdf5_file_id;
  }
  else{
    loc_id = file->hdf5_vars[varid].hdf5_dataset_id;
  }

  if(atttype == NC_CHAR){
    /* String type */
    if(asize == 0){
      space_id = H5Screate(H5S_NULL);
    }
    else{
      space_id = H5Screate(H5S_SCALAR);
    }

    if(space_id == H5I_INVALID_HID){
      return pio_err(ios, file, PIO_EHDF5ERR, __FILE__, __LINE__,
                     "Writing attribute (%s) associated with variable (varid=%d) to file (%s, ncid=%d) using HDF5 iotype failed. "
                     "The low level (HDF5) I/O library call failed to create a new scalar dataspace",
                     name, varid, pio_get_fname_from_file(file), file->pio_ncid);
    }

    h5_xtype = H5Tcopy(H5T_C_S1);
    if(h5_xtype == H5I_INVALID_HID){
      return pio_err(ios, file, PIO_EHDF5ERR, __FILE__, __LINE__,
                     "Writing attribute (%s) associated with variable (varid=%d) to file (%s, ncid=%d) using HDF5 iotype failed. "
                     "The low level (HDF5) I/O library call failed to make a copy of the predefined string datatype in C",
                     name, varid, pio_get_fname_from_file(file), file->pio_ncid);
    }

    /* For empty strings, asize is 0, while H5Tset_size() requires that size must be positive */
    if(H5Tset_size(h5_xtype, (asize == 0 ? 1 : asize)) < 0){
      return pio_err(ios, file, PIO_EHDF5ERR, __FILE__, __LINE__,
                     "Writing attribute (%s) associated with variable (varid=%d) to file (%s, ncid=%d) using HDF5 iotype failed. "
                     "The low level (HDF5) I/O library call failed to set the total size (%ld bytes) for a derived C-style string datatype",
                     name, varid, pio_get_fname_from_file(file), file->pio_ncid, (asize == 0 ? 1 : asize));
    }

    if(H5Tset_strpad(h5_xtype, H5T_STR_NULLTERM) < 0){
      return pio_err(ios, file, PIO_EHDF5ERR, __FILE__, __LINE__,
                     "Writing attribute (%s) associated with variable (varid=%d) to file (%s, ncid=%d) using HDF5 iotype failed. "
                     "The low level (HDF5) I/O library call failed to define the type of padding (NULL-terminated) used for a derived C-style string datatype",
                     name, varid, pio_get_fname_from_file(file), file->pio_ncid);
    }

    if(H5Tset_cset(h5_xtype, H5T_CSET_ASCII) < 0){
      return pio_err(ios, file, PIO_EHDF5ERR, __FILE__, __LINE__,
                     "Writing attribute (%s) associated with variable (varid=%d) to file (%s, ncid=%d) using HDF5 iotype failed. "
                     "The low level (HDF5) I/O library call failed to set the character set (US ASCII) to be used in a derived C-style string datatype",
                     name, varid, pio_get_fname_from_file(file), file->pio_ncid);
    }
  }
  else{
    space_id = H5Screate_simple(1, &asize, &asize);
    if(space_id == H5I_INVALID_HID){
      return pio_err(ios, file, PIO_EHDF5ERR, __FILE__, __LINE__,
                     "Writing attribute (%s) associated with variable (varid=%d) to file (%s, ncid=%d) using HDF5 iotype failed. "
                     "The low level (HDF5) I/O library call failed to create a new simple dataspace",
                     name, varid, pio_get_fname_from_file(file), file->pio_ncid);
    }

    h5_xtype = spio_nc_type_to_hdf5_type(atttype);
    if(h5_xtype == H5I_INVALID_HID){
      return pio_err(ios, file, PIO_EHDF5ERR, __FILE__, __LINE__,
                     "Writing attribute (%s) associated with variable (varid=%d) to file (%s, ncid=%d) using HDF5 iotype failed. "
                     "Unsupported variable type (type=%x)",
                     name, varid, pio_get_fname_from_file(file), file->pio_ncid, atttype);
    }
  }

  /* H5Aexists() returns zero (false), a positive (true) or a negative (failure) value */
  att_exists = H5Aexists(loc_id, name);
  if(att_exists > 0){
    attr_id = H5Aopen(loc_id, name, H5P_DEFAULT);
    if(attr_id == H5I_INVALID_HID){
      return pio_err(ios, file, PIO_EHDF5ERR, __FILE__, __LINE__,
                     "Writing attribute (%s) associated with variable (varid=%d) to file (%s, ncid=%d) with HDF5 iotype failed. "
                     "The low level (HDF5) I/O library call failed to open this existing attribute",
                     name, varid, pio_get_fname_from_file(file), file->pio_ncid);
    }
  }
  else if(att_exists == 0){
    attr_id = H5Acreate2(loc_id, name, h5_xtype, space_id, H5P_DEFAULT, H5P_DEFAULT);
    if(attr_id == H5I_INVALID_HID){
      return pio_err(ios, file, PIO_EHDF5ERR, __FILE__, __LINE__,
                     "Writing attribute (%s) associated with variable (varid=%d) to file (%s, ncid=%d) using HDF5 iotype failed. "
                     "The low level (HDF5) I/O library call failed to create a new attribute",
                     name, varid, pio_get_fname_from_file(file), file->pio_ncid);
    }
  }
  else{
    /* Error determining whether an attribute with a given name exists on an object */
    return pio_err(ios, file, PIO_EHDF5ERR, __FILE__, __LINE__,
                   "Writing attribute (%s) associated with variable (varid=%d) to file (%s, ncid=%d) using HDF5 iotype failed. "
                   "The low level (HDF5) I/O library call failed to determine whether this attribute exists",
                   name, varid, pio_get_fname_from_file(file), file->pio_ncid);
  }

  if(H5Awrite(attr_id, h5_xtype, op) < 0){
    return pio_err(ios, file, PIO_EHDF5ERR, __FILE__, __LINE__,
                   "Writing attribute (%s) associated with variable (varid=%d) to file (%s, ncid=%d) using HDF5 iotype failed. "
                   "The low level (HDF5) I/O library call failed to write this attribute",
                   name, varid, pio_get_fname_from_file(file), file->pio_ncid);
  }

  if(H5Sclose(space_id) < 0){
    return pio_err(ios, file, PIO_EHDF5ERR, __FILE__, __LINE__,
                   "Writing attribute (%s) associated with variable (varid=%d) to file (%s, ncid=%d) using HDF5 iotype failed. "
                   "The low level (HDF5) I/O library call failed to release a simple dataspace",
                   name, varid, pio_get_fname_from_file(file), file->pio_ncid);
  }

  if(H5Aclose(attr_id) < 0){
    return pio_err(ios, file, PIO_EHDF5ERR, __FILE__, __LINE__,
                   "Writing attribute (%s) associated with variable (varid=%d) to file (%s, ncid=%d) using HDF5 iotype failed. "
                   "The low level (HDF5) I/O library call failed to close this attribute",
                   name, varid, pio_get_fname_from_file(file), file->pio_ncid);
  }

  /* String attribute */
  if(atttype == NC_CHAR){
    if(H5Tclose(h5_xtype) < 0){
      return pio_err(ios, file, PIO_EHDF5ERR, __FILE__, __LINE__,
                     "Writing attribute (%s) associated with variable (varid=%d) to file (%s, ncid=%d) using HDF5 iotype failed. "
                     "The low level (HDF5) I/O library call failed to release a derived C-style string datatype used by this attribute",
                     name, varid, pio_get_fname_from_file(file), file->pio_ncid);
    }
  }

  return PIO_NOERR;
}

/* Read an attribute's value directly via the HDF5 API, using whatever
 * dataset/file handle this file's hdf5_vars[]/hdf5_file_id currently holds
 * (e.g. the handles populated by a native HDF5 reopen - see
 * spio_hdf5_reopen.cpp - for a file whose file->fh is not a valid netCDF
 * id). H5Aread() performs the same on-the-fly numeric type conversion
 * between the attribute's on-disk type and memtype that nc_get_att_*()
 * callers rely on elsewhere in this library.
 */
int spio_hdf5_get_att(iosystem_desc_t *ios, file_desc_t *file, int varid, const char *name,
                      nc_type memtype, void *ip)
{
  hid_t attr_id;
  hid_t loc_id;
  hid_t h5_memtype;
  htri_t att_exists;

  assert(ios && file && name && ip);
  assert((file->iotype == PIO_IOTYPE_HDF5) || (file->iotype == PIO_IOTYPE_HDF5C));

  if(varid == PIO_GLOBAL){
    loc_id = file->hdf5_file_id;
  }
  else{
    loc_id = file->hdf5_vars[varid].hdf5_dataset_id;
  }

  /* H5Aexists() returns zero (false), a positive (true) or a negative (failure) value */
  att_exists = H5Aexists(loc_id, name);
  if(att_exists <= 0){
    return pio_err(ios, file, PIO_ENOTATT, __FILE__, __LINE__,
                   "Reading attribute (%s) associated with variable (varid=%d) from file (%s, ncid=%d) using HDF5 iotype failed. "
                   "The attribute does not exist",
                   name, varid, pio_get_fname_from_file(file), file->pio_ncid);
  }

  attr_id = H5Aopen(loc_id, name, H5P_DEFAULT);
  if(attr_id == H5I_INVALID_HID){
    return pio_err(ios, file, PIO_EHDF5ERR, __FILE__, __LINE__,
                   "Reading attribute (%s) associated with variable (varid=%d) from file (%s, ncid=%d) using HDF5 iotype failed. "
                   "The low level (HDF5) I/O library call failed to open this attribute",
                   name, varid, pio_get_fname_from_file(file), file->pio_ncid);
  }

  if(memtype == NC_CHAR){
    /* A string attribute is written (see spio_hdf5_put_att()) as a scalar
     * dataspace with a fixed-size H5T_STRING type sized to the exact
     * string length - except a zero-length string, which uses an
     * H5S_NULL dataspace and has nothing to read back. */
    hid_t aspace_id = H5Aget_space(attr_id);
    if(aspace_id == H5I_INVALID_HID){
      H5Aclose(attr_id);
      return pio_err(ios, file, PIO_EHDF5ERR, __FILE__, __LINE__,
                     "Reading attribute (%s) associated with variable (varid=%d) from file (%s, ncid=%d) using HDF5 iotype failed. "
                     "The low level (HDF5) I/O library call failed to get the dataspace of this attribute",
                     name, varid, pio_get_fname_from_file(file), file->pio_ncid);
    }

    bool is_null_space = (H5Sget_simple_extent_type(aspace_id) == H5S_NULL);
    if(H5Sclose(aspace_id) < 0){
      H5Aclose(attr_id);
      return pio_err(ios, file, PIO_EHDF5ERR, __FILE__, __LINE__,
                     "Reading attribute (%s) associated with variable (varid=%d) from file (%s, ncid=%d) using HDF5 iotype failed. "
                     "The low level (HDF5) I/O library call failed to release the dataspace of this attribute",
                     name, varid, pio_get_fname_from_file(file), file->pio_ncid);
    }

    if(!is_null_space){
      hid_t atype_id = H5Aget_type(attr_id);
      if(atype_id == H5I_INVALID_HID){
        H5Aclose(attr_id);
        return pio_err(ios, file, PIO_EHDF5ERR, __FILE__, __LINE__,
                       "Reading attribute (%s) associated with variable (varid=%d) from file (%s, ncid=%d) using HDF5 iotype failed. "
                       "The low level (HDF5) I/O library call failed to get the type of this attribute",
                       name, varid, pio_get_fname_from_file(file), file->pio_ncid);
      }

      if(H5Aread(attr_id, atype_id, ip) < 0){
        H5Tclose(atype_id);
        H5Aclose(attr_id);
        return pio_err(ios, file, PIO_EHDF5ERR, __FILE__, __LINE__,
                       "Reading attribute (%s) associated with variable (varid=%d) from file (%s, ncid=%d) using HDF5 iotype failed. "
                       "The low level (HDF5) I/O library call failed to read this attribute",
                       name, varid, pio_get_fname_from_file(file), file->pio_ncid);
      }

      if(H5Tclose(atype_id) < 0){
        H5Aclose(attr_id);
        return pio_err(ios, file, PIO_EHDF5ERR, __FILE__, __LINE__,
                       "Reading attribute (%s) associated with variable (varid=%d) from file (%s, ncid=%d) using HDF5 iotype failed. "
                       "The low level (HDF5) I/O library call failed to release the type of this attribute",
                       name, varid, pio_get_fname_from_file(file), file->pio_ncid);
      }
    }
  }
  else{
    h5_memtype = (memtype == PIO_LONG_INTERNAL) ? H5T_NATIVE_LONG : spio_nc_type_to_hdf5_type(memtype);
    if(h5_memtype == H5I_INVALID_HID){
      H5Aclose(attr_id);
      return pio_err(ios, file, PIO_EBADTYPE, __FILE__, __LINE__,
                     "Reading attribute (%s) associated with variable (varid=%d) from file (%s, ncid=%d) using HDF5 iotype failed. "
                     "Unsupported memory type (type=%x)",
                     name, varid, pio_get_fname_from_file(file), file->pio_ncid, memtype);
    }

    if(H5Aread(attr_id, h5_memtype, ip) < 0){
      H5Aclose(attr_id);
      return pio_err(ios, file, PIO_EHDF5ERR, __FILE__, __LINE__,
                     "Reading attribute (%s) associated with variable (varid=%d) from file (%s, ncid=%d) using HDF5 iotype failed. "
                     "The low level (HDF5) I/O library call failed to read this attribute",
                     name, varid, pio_get_fname_from_file(file), file->pio_ncid);
    }
  }

  if(H5Aclose(attr_id) < 0){
    return pio_err(ios, file, PIO_EHDF5ERR, __FILE__, __LINE__,
                   "Reading attribute (%s) associated with variable (varid=%d) from file (%s, ncid=%d) using HDF5 iotype failed. "
                   "The low level (HDF5) I/O library call failed to close this attribute",
                   name, varid, pio_get_fname_from_file(file), file->pio_ncid);
  }

  return PIO_NOERR;
}

int spio_hdf5_put_var(iosystem_desc_t *ios, file_desc_t *file, int varid,
                      const PIO_Offset *start, const PIO_Offset *count,
                      const PIO_Offset *stride, nc_type xtype, const void *buf)
{
  int ret = PIO_NOERR;
  hsize_t dims[H5S_MAX_RANK];
  hsize_t mdims[H5S_MAX_RANK];

  assert(ios && file && varid >= 0 && buf);
  assert((file->iotype == PIO_IOTYPE_HDF5) || (file->iotype == PIO_IOTYPE_HDF5C));
  assert(SPIO_Util::Iosys_Util::is_file_owning_io_proc(ios, file));

  hid_t file_space_id = H5Dget_space(file->hdf5_vars[varid].hdf5_dataset_id);
  if(file_space_id == H5I_INVALID_HID){
    return pio_err(ios, file, PIO_EHDF5ERR, __FILE__, __LINE__,
                   "Writing variable (%s, varid=%d) to file (%s, ncid=%d) using HDF5 iotype failed. "
                   "The low level (HDF5) I/O library call failed to make a copy of the dataspace of the dataset associated with this variable",
                   pio_get_vname_from_file(file, varid), varid, pio_get_fname_from_file(file), file->pio_ncid);
  }

  if(H5Sget_simple_extent_dims(file_space_id, dims, mdims) < 0){
    return pio_err(ios, file, PIO_EHDF5ERR, __FILE__, __LINE__,
                   "Writing variable (%s, varid=%d) to file (%s, ncid=%d) using HDF5 iotype failed. "
                   "The low level (HDF5) I/O library call failed to retrieve dimension size and maximum size of a dataspace copied from the dataset associated with this variable",
                   pio_get_vname_from_file(file, varid), varid, pio_get_fname_from_file(file), file->pio_ncid);
  }

  int ndims = file->hdf5_vars[varid].ndims;

  /* Extend record dimension if needed */
  if(ndims > 0 && start != NULL && count != NULL && mdims[0] == H5S_UNLIMITED && dims[0] < (hsize_t)(start[0] + count[0])){
    dims[0] = (hsize_t) (start[0] + count[0]);

    if(H5Sclose(file_space_id) < 0){
      return pio_err(ios, file, PIO_EHDF5ERR, __FILE__, __LINE__,
                     "Writing variable (%s, varid=%d) to file (%s, ncid=%d) using HDF5 iotype failed. "
                     "The low level (HDF5) I/O library call failed to release a dataspace copied from the dataset associated with this variable",
                     pio_get_vname_from_file(file, varid), varid, pio_get_fname_from_file(file), file->pio_ncid);
    }

    if(H5Dextend(file->hdf5_vars[varid].hdf5_dataset_id, dims) < 0){
      return pio_err(ios, file, PIO_EHDF5ERR, __FILE__, __LINE__,
                     "Writing variable (%s, varid=%d) to file (%s, ncid=%d) using HDF5 iotype failed. "
                     "The low level (HDF5) I/O library call failed to extend the dataset associated with this variable",
                     pio_get_vname_from_file(file, varid), varid, pio_get_fname_from_file(file), file->pio_ncid);
    }

    file_space_id = H5Dget_space(file->hdf5_vars[varid].hdf5_dataset_id);
    if(file_space_id == H5I_INVALID_HID){
      return pio_err(ios, file, PIO_EHDF5ERR, __FILE__, __LINE__,
                     "Writing variable (%s, varid=%d) to file (%s, ncid=%d) using HDF5 iotype failed. "
                     "The low level (HDF5) I/O library call failed to make a copy of the dataspace of the dataset (extended) associated with this variable",
                     pio_get_vname_from_file(file, varid), varid, pio_get_fname_from_file(file), file->pio_ncid);
    }
  }

  hsize_t hstart[(ndims > 0) ? ndims : 1];
  hsize_t hcount[(ndims > 0) ? ndims : 1];
  hsize_t hstride[(ndims > 0) ? ndims : 1];
  hsize_t nelems = 0;

  for(int i = 0; i < ndims; i++){
    if(start){
      hstart[i] = (hsize_t) start[i];
    }
    else{
      hstart[i] = 0;
    }
    hcount[i] = 0;
    hstride[i] = 1;
  }

  /* Only the IO master does the IO.
   *
   * Which rank that is depends on how this *file* is routed, not on the
   * comm topology alone: for a write-capable, async-routed file
   * (file->uses_async_io) the ranks running this function are the async I/O
   * procs (see this function's is_file_owning_io_proc() assert above), and
   * on a disjoint sync/async topology no async I/O proc is ever the sync I/O
   * master - so testing get_sync_io_master() here would leave hcount[]/
   * nelems at zero on every participating rank and silently write nothing
   * while still returning PIO_NOERR. Same role-aware selection as
   * SPIO_Util::Iosys_Util::is_file_owning_io_proc(). */
  if((file->uses_async_io ? ios->io_comm_info->get_async_io_master()
                           : ios->io_comm_info->get_sync_io_master()) == MPI_ROOT){
    if(count){
      for(int i = 0; i < ndims; i++){
        hcount[i] = (hsize_t)count[i];
      }
    }
    else{
      for(int i = 0; i < ndims; i++){
        hcount[i] = dims[i];
      }
    }

    nelems = (ndims > 0) ? 1 : 0;
    for(int i = 0; i < ndims; i++){
      nelems *= hcount[i];
    }

    if(stride){
      for(int i = 0; i < ndims; i++){
        hstride[i] = (stride[i] > 0) ? ((hsize_t)stride[i]) : 1 ;
      }
    }
  }

  hid_t mem_space_id = H5Screate_simple(ndims, hcount, hcount);
  if(mem_space_id == H5I_INVALID_HID){
    return pio_err(ios, file, PIO_EHDF5ERR, __FILE__, __LINE__,
                   "Writing variable (%s, varid=%d) to file (%s, ncid=%d) using HDF5 iotype failed. "
                   "The low level (HDF5) I/O library call failed to create a new simple dataspace",
                   pio_get_vname_from_file(file, varid), varid, pio_get_fname_from_file(file), file->pio_ncid);
  }

  if(ndims > 0){
    if(H5Sselect_hyperslab(file_space_id, H5S_SELECT_SET, hstart, hstride, hcount, NULL) < 0){
      H5Eprint2(H5E_DEFAULT, stderr);
      return pio_err(ios, file, PIO_EHDF5ERR, __FILE__, __LINE__,
                     "Writing variable (%s, varid=%d) to file (%s, ncid=%d) using HDF5 iotype failed. "
                     "The low level (HDF5) I/O library call failed to select a hyperslab region for a dataspace copied from the dataset associated with this variable",
                     pio_get_vname_from_file(file, varid), varid, pio_get_fname_from_file(file), file->pio_ncid);
    }
  }

  hid_t mem_type_id;
  if(xtype == NC_CHAR){
    /* String type */
    mem_type_id = H5Tcopy(H5T_C_S1);
    if(mem_type_id == H5I_INVALID_HID){
      return pio_err(ios, file, PIO_EHDF5ERR, __FILE__, __LINE__,
                     "Writing variable (%s, varid=%d) to file (%s, ncid=%d) using HDF5 iotype failed. "
                     "The low level (HDF5) I/O library call failed to make a copy of the predefined string datatype in C",
                     pio_get_vname_from_file(file, varid), varid, pio_get_fname_from_file(file), file->pio_ncid);
    }

    if(H5Tset_strpad(mem_type_id, H5T_STR_NULLTERM) < 0){
      return pio_err(ios, file, PIO_EHDF5ERR, __FILE__, __LINE__,
                     "Writing variable (%s, varid=%d) to file (%s, ncid=%d) using HDF5 iotype failed. "
                     "The low level (HDF5) I/O library call failed to define the type of padding (NULL-terminated) used for a derived C-style string datatype",
                     pio_get_vname_from_file(file, varid), varid, pio_get_fname_from_file(file), file->pio_ncid);
    }

    if(H5Tset_cset(mem_type_id, H5T_CSET_ASCII) < 0){
      return pio_err(ios, file, PIO_EHDF5ERR, __FILE__, __LINE__,
                     "Writing variable (%s, varid=%d) to file (%s, ncid=%d) using HDF5 iotype failed. "
                     "The low level (HDF5) I/O library call failed to set the character set (US ASCII) to be used in a derived C-style string datatype",
                     pio_get_vname_from_file(file, varid), varid, pio_get_fname_from_file(file), file->pio_ncid);
    }
  }
  else{
    mem_type_id = spio_nc_type_to_hdf5_type(xtype);
    if(mem_type_id == H5I_INVALID_HID){
      return pio_err(ios, file, PIO_EHDF5ERR, __FILE__, __LINE__,
                     "Writing variable (%s, varid=%d) to file (%s, ncid=%d) using HDF5 iotype failed. "
                     "Unsupported memory type (type=%x)",
                     pio_get_vname_from_file(file, varid), varid, pio_get_fname_from_file(file), file->pio_ncid, xtype);
    }
  }

  hid_t file_var_type_id = H5Dget_type(file->hdf5_vars[varid].hdf5_dataset_id);
  assert(file_var_type_id != H5I_INVALID_HID);

  hid_t file_var_ntype_id = H5Tget_native_type(file_var_type_id, H5T_DIR_DEFAULT);
  assert(file_var_ntype_id != H5I_INVALID_HID);

  void *wbuf = NULL;
  bool dt_conv_reqd = (nelems > 0) && !H5Tequal(mem_type_id, file_var_ntype_id);
  if(dt_conv_reqd){
    assert(file->dt_converter);
    wbuf = static_cast<SPIO_Util::File_Util::DTConverter *>(file->dt_converter)->convert(buf, spio_get_nc_type_size(xtype) * nelems, xtype, spio_hdf5_type_to_pio_type(file_var_ntype_id));
    assert(wbuf != NULL);
    if(wbuf == NULL){
      return pio_err(ios, file, PIO_EINTERNAL, __FILE__, __LINE__,
                     "Writing variable (%s, varid=%d) to file (%s, ncid=%d) using HDF5 iotype failed. "
                     "Unable to convert buffer from %d (buffer type in memory) to %d (variable type in file)",
                     pio_get_vname_from_file(file, varid), varid, pio_get_fname_from_file(file), file->pio_ncid, static_cast<int>(xtype), spio_hdf5_type_to_pio_type(file_var_ntype_id));
    }
  }

  /* Collective write (dxplid_indep permits individual low-level I/O, but the
   * H5Dwrite() call itself is still collective - see dxplid_indep's setup
   * above in spio_hdf5_create(), and similarly in spio_hdf5_reopen.cpp). */
  if(H5Dwrite(file->hdf5_vars[varid].hdf5_dataset_id, file_var_ntype_id, mem_space_id,
                file_space_id, file->dxplid_indep, (dt_conv_reqd) ? wbuf : buf) < 0){
    H5Eprint2(H5E_DEFAULT, stderr);
    return pio_err(ios, file, PIO_EHDF5ERR, __FILE__, __LINE__,
                   "Writing variable (%s, varid=%d) to file (%s, ncid=%d) using HDF5 iotype failed. "
                   "The low level (HDF5) I/O library call failed to write the dataset associated with this variable",
                   pio_get_vname_from_file(file, varid), varid, pio_get_fname_from_file(file), file->pio_ncid);
  }

  if(dt_conv_reqd){
    brel(wbuf);
  }

  if(H5Sclose(mem_space_id) < 0){
    return pio_err(ios, file, PIO_EHDF5ERR, __FILE__, __LINE__,
                   "Writing variable (%s, varid=%d) to file (%s, ncid=%d) using HDF5 iotype failed. "
                   "The low level (HDF5) I/O library call failed to release a simple dataspace",
                   pio_get_vname_from_file(file, varid), varid, pio_get_fname_from_file(file), file->pio_ncid);
  }

  if(xtype == NC_CHAR){
    if(H5Tclose(mem_type_id) < 0){
      return pio_err(ios, file, PIO_EHDF5ERR, __FILE__, __LINE__,
                     "Writing variable (%s, varid=%d) to file (%s, ncid=%d) using HDF5 iotype failed. "
                     "The low level (HDF5) I/O library call failed to release a derived C-style string datatype used by this variable",
                     pio_get_vname_from_file(file, varid), varid, pio_get_fname_from_file(file), file->pio_ncid);
    }
  }

  if(H5Sclose(file_space_id) < 0){
    return pio_err(ios, file, PIO_EHDF5ERR, __FILE__, __LINE__,
                   "Writing variable (%s, varid=%d) to file (%s, ncid=%d) using HDF5 iotype failed. "
                   "The low level (HDF5) I/O library call failed to release a dataspace copied from the dataset associated with this variable",
                   pio_get_vname_from_file(file, varid), varid, pio_get_fname_from_file(file), file->pio_ncid);
  }

  return PIO_NOERR;
}

int spio_hdf5_get_var(iosystem_desc_t *ios, file_desc_t *file, int varid,
                      const PIO_Offset *start, const PIO_Offset *count,
                      const PIO_Offset *stride, nc_type xtype, void *buf)
{
  hsize_t dims[H5S_MAX_RANK];
  hsize_t mdims[H5S_MAX_RANK];

  assert(ios && file && varid >= 0 && buf);
  assert((file->iotype == PIO_IOTYPE_HDF5) || (file->iotype == PIO_IOTYPE_HDF5C));
  assert(SPIO_Util::Iosys_Util::is_file_owning_io_proc(ios, file));

  hid_t file_space_id = H5Dget_space(file->hdf5_vars[varid].hdf5_dataset_id);
  if(file_space_id == H5I_INVALID_HID){
    return pio_err(ios, file, PIO_EHDF5ERR, __FILE__, __LINE__,
                   "Reading variable (%s, varid=%d) from file (%s, ncid=%d) using HDF5 iotype failed. "
                   "The low level (HDF5) I/O library call failed to make a copy of the dataspace of the dataset associated with this variable",
                   pio_get_vname_from_file(file, varid), varid, pio_get_fname_from_file(file), file->pio_ncid);
  }

  if(H5Sget_simple_extent_dims(file_space_id, dims, mdims) < 0){
    return pio_err(ios, file, PIO_EHDF5ERR, __FILE__, __LINE__,
                   "Reading variable (%s, varid=%d) from file (%s, ncid=%d) using HDF5 iotype failed. "
                   "The low level (HDF5) I/O library call failed to retrieve dimension size and maximum size of a dataspace copied from the dataset associated with this variable",
                   pio_get_vname_from_file(file, varid), varid, pio_get_fname_from_file(file), file->pio_ncid);
  }

  int ndims = file->hdf5_vars[varid].ndims;

  hsize_t hstart[(ndims > 0) ? ndims : 1];
  hsize_t hcount[(ndims > 0) ? ndims : 1];
  hsize_t hstride[(ndims > 0) ? ndims : 1];
  hsize_t nelems = 0;

  for(int i = 0; i < ndims; i++){
    if(start){
      hstart[i] = (hsize_t) start[i];
    }
    else{
      hstart[i] = 0;
    }
    hcount[i] = 0;
    hstride[i] = 1;
  }

  /* Only the IO master does the IO - selected by this file's own routing
   * role, not by the comm topology alone. See the identical (and more
   * fully explained) selection in spio_hdf5_put_var() above: on a disjoint
   * sync/async topology an async-routed file's owning ranks are never the
   * sync I/O master, so a get_sync_io_master() test here would leave
   * hcount[]/nelems at zero and silently read nothing into the caller's
   * buffer while returning PIO_NOERR. */
  if((file->uses_async_io ? ios->io_comm_info->get_async_io_master()
                           : ios->io_comm_info->get_sync_io_master()) == MPI_ROOT){
    if(count){
      for(int i = 0; i < ndims; i++){
        hcount[i] = (hsize_t)count[i];
      }
    }
    else{
      for(int i = 0; i < ndims; i++){
        hcount[i] = dims[i];
      }
    }

    nelems = (ndims > 0) ? 1 : 0;
    for(int i = 0; i < ndims; i++){
      nelems *= hcount[i];
    }

    if(stride){
      for(int i = 0; i < ndims; i++){
        hstride[i] = (stride[i] > 0) ? ((hsize_t)stride[i]) : 1 ;
      }
    }
  }

  hid_t mem_space_id = H5Screate_simple(ndims, hcount, hcount);
  if(mem_space_id == H5I_INVALID_HID){
    return pio_err(ios, file, PIO_EHDF5ERR, __FILE__, __LINE__,
                   "Reading variable (%s, varid=%d) from file (%s, ncid=%d) using HDF5 iotype failed. "
                   "The low level (HDF5) I/O library call failed to create a new simple dataspace",
                   pio_get_vname_from_file(file, varid), varid, pio_get_fname_from_file(file), file->pio_ncid);
  }

  if(ndims > 0){
    if(H5Sselect_hyperslab(file_space_id, H5S_SELECT_SET, hstart, hstride, hcount, NULL) < 0){
      H5Eprint2(H5E_DEFAULT, stderr);
      return pio_err(ios, file, PIO_EHDF5ERR, __FILE__, __LINE__,
                     "Reading variable (%s, varid=%d) from file (%s, ncid=%d) using HDF5 iotype failed. "
                     "The low level (HDF5) I/O library call failed to select a hyperslab region for a dataspace copied from the dataset associated with this variable",
                     pio_get_vname_from_file(file, varid), varid, pio_get_fname_from_file(file), file->pio_ncid);
    }
  }

  hid_t mem_type_id;
  if(xtype == NC_CHAR){
    /* String type */
    mem_type_id = H5Tcopy(H5T_C_S1);
    if(mem_type_id == H5I_INVALID_HID){
      return pio_err(ios, file, PIO_EHDF5ERR, __FILE__, __LINE__,
                     "Reading variable (%s, varid=%d) from file (%s, ncid=%d) using HDF5 iotype failed. "
                     "The low level (HDF5) I/O library call failed to make a copy of the predefined string datatype in C",
                     pio_get_vname_from_file(file, varid), varid, pio_get_fname_from_file(file), file->pio_ncid);
    }

    if(H5Tset_strpad(mem_type_id, H5T_STR_NULLTERM) < 0){
      return pio_err(ios, file, PIO_EHDF5ERR, __FILE__, __LINE__,
                     "Reading variable (%s, varid=%d) from file (%s, ncid=%d) using HDF5 iotype failed. "
                     "The low level (HDF5) I/O library call failed to define the type of padding (NULL-terminated) used for a derived C-style string datatype",
                     pio_get_vname_from_file(file, varid), varid, pio_get_fname_from_file(file), file->pio_ncid);
    }

    if(H5Tset_cset(mem_type_id, H5T_CSET_ASCII) < 0){
      return pio_err(ios, file, PIO_EHDF5ERR, __FILE__, __LINE__,
                     "Reading variable (%s, varid=%d) from file (%s, ncid=%d) using HDF5 iotype failed. "
                     "The low level (HDF5) I/O library call failed to set the character set (US ASCII) to be used in a derived C-style string datatype",
                     pio_get_vname_from_file(file, varid), varid, pio_get_fname_from_file(file), file->pio_ncid);
    }
  }
  else{
    mem_type_id = spio_nc_type_to_hdf5_type(xtype);
    if(mem_type_id == H5I_INVALID_HID){
      return pio_err(ios, file, PIO_EHDF5ERR, __FILE__, __LINE__,
                     "Reading variable (%s, varid=%d) from file (%s, ncid=%d) using HDF5 iotype failed. "
                     "Unsupported memory type (type=%x)",
                     pio_get_vname_from_file(file, varid), varid, pio_get_fname_from_file(file), file->pio_ncid, xtype);
    }
  }

  hid_t file_var_type_id = H5Dget_type(file->hdf5_vars[varid].hdf5_dataset_id);
  assert(file_var_type_id != H5I_INVALID_HID);

  hid_t file_var_ntype_id = H5Tget_native_type(file_var_type_id, H5T_DIR_DEFAULT);
  assert(file_var_ntype_id != H5I_INVALID_HID);

  /* We manually perform datatype conversion (instead of letting HDF5 do it),
   * matching the read-side pattern already used for decomposed HDF5 reads
   * (see pio_darray_int.cpp). */
  bool dt_conv_reqd = (nelems > 0) && !H5Tequal(mem_type_id, file_var_ntype_id);
  void *native_buf = NULL;
  void *read_buf = buf;
  if(dt_conv_reqd){
    std::size_t native_buf_sz = nelems *
        SPIO_Util::File_Util::DTConverter::size_of(spio_hdf5_type_to_pio_type(file_var_ntype_id));
    native_buf = bget(native_buf_sz);
    if(native_buf == NULL){
      /* Release the two type ids this function opened above, exactly as the
       * sibling error returns below (the H5Dread failure and the
       * converted_buf failure) already do - without this, both leak. */
      H5Tclose(file_var_ntype_id);
      H5Tclose(file_var_type_id);
      return pio_err(ios, file, PIO_ENOMEM, __FILE__, __LINE__,
                     "Reading variable (%s, varid=%d) from file (%s, ncid=%d) using HDF5 iotype failed. "
                     "Out of memory allocating a scratch buffer (%lld bytes) for datatype conversion",
                     pio_get_vname_from_file(file, varid), varid, pio_get_fname_from_file(file), file->pio_ncid,
                     (long long int) native_buf_sz);
    }
    read_buf = native_buf;
  }

  /* Collective read (dxplid_indep permits individual low-level I/O, but the
   * H5Dread() call itself is still collective - see dxplid_indep's setup
   * above in spio_hdf5_create(), and similarly in spio_hdf5_reopen.cpp). */
  if(H5Dread(file->hdf5_vars[varid].hdf5_dataset_id, (dt_conv_reqd) ? file_var_ntype_id : mem_type_id,
             mem_space_id, file_space_id, file->dxplid_indep, read_buf) < 0){
    H5Eprint2(H5E_DEFAULT, stderr);
    if(native_buf){
      brel(native_buf);
    }
    H5Tclose(file_var_ntype_id);
    H5Tclose(file_var_type_id);
    return pio_err(ios, file, PIO_EHDF5ERR, __FILE__, __LINE__,
                   "Reading variable (%s, varid=%d) from file (%s, ncid=%d) using HDF5 iotype failed. "
                   "The low level (HDF5) I/O library call failed to read the dataset associated with this variable",
                   pio_get_vname_from_file(file, varid), varid, pio_get_fname_from_file(file), file->pio_ncid);
  }

  if(dt_conv_reqd){
    assert(file->dt_converter);
    std::size_t native_buf_sz = nelems *
        SPIO_Util::File_Util::DTConverter::size_of(spio_hdf5_type_to_pio_type(file_var_ntype_id));
    void *converted_buf = static_cast<SPIO_Util::File_Util::DTConverter *>(file->dt_converter)->convert(
            native_buf, native_buf_sz, spio_hdf5_type_to_pio_type(file_var_ntype_id), xtype);
    if(converted_buf == NULL){
      brel(native_buf);
      int file_var_pio_type = spio_hdf5_type_to_pio_type(file_var_ntype_id);
      H5Tclose(file_var_ntype_id);
      H5Tclose(file_var_type_id);
      return pio_err(ios, file, PIO_EINTERNAL, __FILE__, __LINE__,
                     "Reading variable (%s, varid=%d) from file (%s, ncid=%d) using HDF5 iotype failed. "
                     "Unable to convert buffer from %d (variable type in file) to %d (buffer type in memory)",
                     pio_get_vname_from_file(file, varid), varid, pio_get_fname_from_file(file), file->pio_ncid,
                     file_var_pio_type, static_cast<int>(xtype));
    }
    memcpy(buf, converted_buf, spio_get_nc_type_size(xtype) * nelems);
    brel(converted_buf);
    brel(native_buf);
  }

  /* Both type handles have had their last use by this point (the datatype
   * conversion block above is the only consumer of file_var_ntype_id after
   * the H5Dread). Released here so the success path does not leak an HDF5
   * type id per call - this is a read path, so it is called far more often
   * than the equivalent (pre-existing, untouched) leak in
   * spio_hdf5_put_var(). */
  H5Tclose(file_var_ntype_id);
  H5Tclose(file_var_type_id);

  if(H5Sclose(mem_space_id) < 0){
    return pio_err(ios, file, PIO_EHDF5ERR, __FILE__, __LINE__,
                   "Reading variable (%s, varid=%d) from file (%s, ncid=%d) using HDF5 iotype failed. "
                   "The low level (HDF5) I/O library call failed to release a simple dataspace",
                   pio_get_vname_from_file(file, varid), varid, pio_get_fname_from_file(file), file->pio_ncid);
  }

  if(xtype == NC_CHAR){
    if(H5Tclose(mem_type_id) < 0){
      return pio_err(ios, file, PIO_EHDF5ERR, __FILE__, __LINE__,
                     "Reading variable (%s, varid=%d) from file (%s, ncid=%d) using HDF5 iotype failed. "
                     "The low level (HDF5) I/O library call failed to release a derived C-style string datatype used by this variable",
                     pio_get_vname_from_file(file, varid), varid, pio_get_fname_from_file(file), file->pio_ncid);
    }
  }

  if(H5Sclose(file_space_id) < 0){
    return pio_err(ios, file, PIO_EHDF5ERR, __FILE__, __LINE__,
                   "Reading variable (%s, varid=%d) from file (%s, ncid=%d) using HDF5 iotype failed. "
                   "The low level (HDF5) I/O library call failed to release a dataspace copied from the dataset associated with this variable",
                   pio_get_vname_from_file(file, varid), varid, pio_get_fname_from_file(file), file->pio_ncid);
  }

  return PIO_NOERR;
}

int spio_hdf5_close(iosystem_desc_t *ios, file_desc_t *file)
{
  int i = 0;
  int ierr = PIO_NOERR;

  assert(ios && file);
  assert((file->iotype == PIO_IOTYPE_HDF5) || ((file->iotype == PIO_IOTYPE_HDF5C)));
  assert(SPIO_Util::Iosys_Util::is_file_owning_io_proc(ios, file));

  /* Handle pending defines here
   * e.g. If user calls close() without an enddef()
   */
  ierr = spio_hdf5_enddef(ios, file);
  if(ierr != PIO_NOERR){
    return pio_err(ios, file, PIO_EHDF5ERR, __FILE__, __LINE__,
                   "Closing file (%s, ncid=%d) using HDF5 iotype failed. "
                   "Processing pending defines (variables, dimensions) failed",
                   pio_get_fname_from_file(file), file->pio_ncid);
  }

  /* Since close is always an async op, when async thread is used, we do not need
   * to explicitly wait for async ops to complete
   * i.e., we don't need spio_wait_all_hdf5_async_ops() here
   */
  if(H5Pclose(file->dxplid_coll) < 0){
    return pio_err(ios, file, PIO_EHDF5ERR, __FILE__, __LINE__,
                   "Closing file (%s, ncid=%d) using HDF5 iotype failed. "
                   "The low level (HDF5) I/O library call failed to close a dataset transfer property list (collective data transfer)",
                   pio_get_fname_from_file(file), file->pio_ncid);
  }

  if(H5Pclose(file->dxplid_indep) < 0){
    return pio_err(ios, file, PIO_EHDF5ERR, __FILE__, __LINE__,
                   "Closing file (%s, ncid=%d) using HDF5 iotype failed. "
                   "The low level (HDF5) I/O library call failed to close a dataset transfer property list (collective data transfer, individual low-level I/O)",
                   pio_get_fname_from_file(file), file->pio_ncid);
  }

  for(i = 0; i < file->hdf5_num_dims; i++){
    if(!file->hdf5_dims[i].has_coord_var){
      if(H5Dclose(file->hdf5_dims[i].hdf5_dataset_id) < 0){
        return pio_err(ios, file, PIO_EHDF5ERR, __FILE__, __LINE__,
                       "Closing file (%s, ncid=%d) using HDF5 iotype failed. "
                       "The low level (HDF5) I/O library call failed to close a dataset created for a dimension (%s, dimid = %d)",
                       pio_get_fname_from_file(file), file->pio_ncid, file->hdf5_dims[i].name, i);
      }
    }
  }

  for(i = 0; i < file->hdf5_num_vars; i++){
    if(H5Dclose(file->hdf5_vars[i].hdf5_dataset_id) < 0){
      return pio_err(ios, file, PIO_EHDF5ERR, __FILE__, __LINE__,
                     "Closing file (%s, ncid=%d) using HDF5 iotype failed. "
                     "The low level (HDF5) I/O library call failed to close a dataset created for a variable (%s, varid = %d)",
                     pio_get_fname_from_file(file), file->pio_ncid, file->hdf5_vars[i].name, i);
    }

    if(file->hdf5_vars[i].nc_type == NC_CHAR){
      if(H5Tclose(file->hdf5_vars[i].hdf5_type) < 0){
        return pio_err(ios, file, PIO_EHDF5ERR, __FILE__, __LINE__,
                       "Closing file (%s, ncid=%d) using HDF5 iotype failed. "
                       "The low level (HDF5) I/O library call failed to release a derived C-style string datatype created for a variable (%s, varid = %d)",
                       pio_get_fname_from_file(file), file->pio_ncid, file->hdf5_dims[i].name, i);
      }
    }
  }

  if(H5Fclose(file->hdf5_file_id) < 0){
    return pio_err(ios, file, PIO_EHDF5ERR, __FILE__, __LINE__,
                   "Closing file (%s, ncid=%d) using HDF5 iotype failed. "
                   "The low level (HDF5) I/O library call failed to terminate access to an HDF5 file",
                   pio_get_fname_from_file(file), file->pio_ncid);
  }

  return PIO_NOERR;
}

int spio_hdf5_set_frame(file_desc_t *file, int varid, int frame)
{
  assert(file && file->iosystem && (frame >= 0));
  iosystem_desc_t *ios = file->iosystem;
  assert(SPIO_Util::Iosys_Util::is_file_owning_io_proc(ios, file));

  hsize_t dims[H5S_MAX_RANK];
  hsize_t mdims[H5S_MAX_RANK];

  /* Get current dimension size */
  hid_t file_space_id = H5Dget_space(file->hdf5_vars[varid].hdf5_dataset_id);
  if(file_space_id == H5I_INVALID_HID){
    return pio_err(ios, file, PIO_EHDF5ERR, __FILE__, __LINE__,
                   "Setting frame to variable (%s, varid=%d) in file (%s, ncid=%d) using HDF5 iotype failed. "
                   "The low level (HDF5) I/O library call failed to make a copy of the dataspace of the dataset associated with this variable",
                   pio_get_vname_from_file(file, varid), varid, pio_get_fname_from_file(file), file->pio_ncid);
  }

  int ndim = H5Sget_simple_extent_dims(file_space_id, dims, mdims);
  if(ndim < 0){
    return pio_err(ios, file, PIO_EHDF5ERR, __FILE__, __LINE__,
                   "Setting frame to variable (%s, varid=%d) in file (%s, ncid=%d) using HDF5 iotype failed. "
                   "The low level (HDF5) I/O library call failed to retrieve dimension size and maximum size of a dataspace copied from the dataset associated with this variable",
                   pio_get_vname_from_file(file, varid), varid, pio_get_fname_from_file(file), file->pio_ncid);
  }

  if(H5Sclose(file_space_id) < 0){
    return pio_err(ios, file, PIO_EHDF5ERR, __FILE__, __LINE__,
                   "Setting frame to variable (%s, varid=%d) in file (%s, ncid=%d) using HDF5 iotype failed. "
                   "The low level (HDF5) I/O library call failed to release a dataspace copied from the dataset associated with this variable",
                   pio_get_vname_from_file(file, varid), varid, pio_get_fname_from_file(file), file->pio_ncid);
  }

  /* Extend record dimension if needed */
  if(ndim > 0 && mdims[0] == H5S_UNLIMITED && dims[0] < (hsize_t)(frame + 1)){
    dims[0] = frame + 1;
    if(H5Dextend(file->hdf5_vars[varid].hdf5_dataset_id, dims) < 0){
      return pio_err(ios, file, PIO_EHDF5ERR, __FILE__, __LINE__,
                     "Setting frame to variable (%s, varid=%d) in file (%s, ncid=%d) using HDF5 iotype failed. "
                     "The low level (HDF5) I/O library call failed to extend the dataset associated with this variable",
                     pio_get_vname_from_file(file, varid), varid, pio_get_fname_from_file(file), file->pio_ncid);
    }
  }

  /* Note: file->varlist[varid].record is *not* set here. Both callers
   * (PIOc_setframe_impl()'s synchronous branch, and the deferred
   * PIO_USE_ASYNC_WR_THREAD op executed by the single async worker thread)
   * are only ever reached after PIOc_setframe_impl() has already set
   * file->varlist[varid].record = frame synchronously, on the calling
   * thread, before either branch runs (pioc.cpp). Re-assigning it here too
   * used to be a harmless-looking redundant write for the synchronous path,
   * but for the async path it is a genuine data race: the worker thread can
   * run this function for an *earlier* setframe() call well after the main
   * thread has already raced ahead and synchronously set record to a later
   * frame (the main thread does not wait for this op to be dispatched/run).
   * That stale write intermittently clobbered the live record value right
   * as PIOc_write_darray_impl() read it to cache the frame number for the
   * write-multi-buffer (wmb->frame[]), corrupting which frame/record a
   * batched write actually targeted. Confirmed via instrumentation: wmb's
   * cached frame number for one write call was observed to read back as an
   * earlier call's frame number, reproducing the
   * nc_wr_rd_2d_unlim_dim_* HDF5/HDF5C darray frame-aliasing test failures. */

  return PIO_NOERR;
}

int spio_hdf5_get_cur_dim_len(iosystem_desc_t *ios, file_desc_t *file,
                              hid_t dim_dataset_id, const char *dim_name, PIO_Offset *lenp)
{
  hid_t sid = H5Dget_space(dim_dataset_id);
  if(sid == H5I_INVALID_HID){
    return pio_err(ios, file, PIO_EHDF5ERR, __FILE__, __LINE__,
                   "Inquiring the current length of dimension (%s) in file (%s, ncid=%d) using "
                   "HDF5 iotype failed. The low level (HDF5) I/O library call failed to get the "
                   "dataspace of the dimension-scale dataset",
                   dim_name, pio_get_fname_from_file(file), file->pio_ncid);
  }

  /* dim_dataset_id is not always a 1-D dimension-scale dataset: the "pure
   * dimension" (no coordinate variable) fallback in
   * spio_hdf5_get_unlimited_dimlen() calls this with a real variable's
   * dataset instead, whose rank is that variable's ndims (e.g. 6 for a 6-D
   * variable). H5Sget_simple_extent_dims() writes one hsize_t per dimension
   * of the dataspace's actual rank into the buffer it is given, regardless
   * of the buffer's size, so a buffer sized for only 1 dimension overflows
   * the stack for any higher-rank dataset. Only dims[0] (the dimension's own
   * axis, always the variable's first/slowest dimension by convention) is
   * ever used below.
   */
  hsize_t dims[H5S_MAX_RANK] = {0};
  if(H5Sget_simple_extent_dims(sid, dims, NULL) < 0){
    H5Sclose(sid);
    return pio_err(ios, file, PIO_EHDF5ERR, __FILE__, __LINE__,
                   "Inquiring the current length of dimension (%s) in file (%s, ncid=%d) using "
                   "HDF5 iotype failed. The low level (HDF5) I/O library call failed to get the "
                   "extent of the dimension-scale dataset",
                   dim_name, pio_get_fname_from_file(file), file->pio_ncid);
  }
  H5Sclose(sid);

  *lenp = static_cast<PIO_Offset>(dims[0]);
  return PIO_NOERR;
}

int spio_hdf5_get_unlimited_dimlen(iosystem_desc_t *ios, file_desc_t *file,
                                   int dimid, PIO_Offset *lenp)
{
  assert(ios && file && lenp);
  assert(0 <= dimid && dimid < file->hdf5_num_dims);

  if(file->hdf5_dims[dimid].has_coord_var){
    if(file->hdf5_dims[dimid].hdf5_dataset_id == H5I_INVALID_HID){
      *lenp = 0;
      return PIO_NOERR;
    }
    return spio_hdf5_get_cur_dim_len(ios, file, file->hdf5_dims[dimid].hdf5_dataset_id,
                                      file->hdf5_dims[dimid].name, lenp);
  }

  /* Pure dimension (no coordinate variable) - its own dataset is never
   * extended, so derive the current length from the real variables that use
   * it instead (the dimension is always a variable's first dimension).
   */
  PIO_Offset max_len = 0;
  for(int i = 0; i < file->hdf5_num_vars; i++){
    if((file->hdf5_vars[i].ndims <= 0) || !file->hdf5_vars[i].hdf5_dimids ||
       (file->hdf5_vars[i].hdf5_dimids[0] != dimid) ||
       (file->hdf5_vars[i].hdf5_dataset_id == H5I_INVALID_HID)){
      continue;
    }

    PIO_Offset var_len = 0;
    int ret = spio_hdf5_get_cur_dim_len(ios, file, file->hdf5_vars[i].hdf5_dataset_id,
                                        file->hdf5_vars[i].name, &var_len);
    if(ret != PIO_NOERR){
      return ret;
    }

    if(var_len > max_len){
      max_len = var_len;
    }
  }

  *lenp = max_len;
  return PIO_NOERR;
}

PIO_Offset spio_hdf5_get_dim_chunk_sz_from_chunk_info(const std::string &dim_name)
{
  const std::string dim_chunk_info(SPIO_DIM_CHUNK_INFO);
  bool user_provided_dim_chunk_info = !dim_chunk_info.empty();

  if(!user_provided_dim_chunk_info) { return 0; }

  /* FIXME: Parse it once - hdf5 init - instead of re-parsing when each dim is defined */
  /* FIXME: Since C++ regex support is limited for some compilers using streams for now */
  /* SPIO_DIM_CHUNK_INFO = "DIM1_NAME:DIM1_CHUNK_SZ;DIM2_NAME:DIM2_CHUNK_SZ;" */

  std::istringstream istr(dim_chunk_info);
  std::string dim_info_tok, dim_name_tok, dim_chunk_sz_tok;
  const char dim_info_delim = ';';
  const char chunk_info_delim = ':';

  while(std::getline(istr, dim_info_tok, dim_info_delim)){
    std::size_t pos = 0;
    if((pos = dim_info_tok.find(chunk_info_delim, 0)) != std::string::npos){
      dim_name_tok = dim_info_tok.substr(0, pos);
      if((dim_name_tok == dim_name) && (pos + 1 < dim_info_tok.size())){
        dim_chunk_sz_tok = dim_info_tok.substr(pos + 1);
        return static_cast<PIO_Offset>(std::stoi(dim_chunk_sz_tok));
      }
    }
  }

  return 0;
}

/* Build a comma-separated "name(varid)" list for varids[0..nvars-1], for use
 * in error messages reported by a multi-dataset HDF5 I/O call that spans
 * more than one variable (e.g. H5Dwrite_multi(), or its enclosing flush) -
 * see the declaration in spio_hdf5_utils.hpp for why this is shared (not
 * static).
 *
 * Guarded on PIO_USE_HDF5_MULTI_DATASET_IO (in addition to the enclosing
 * _HDF5 guard) since its only two callers - write_darray_multi_par()
 * (pio_darray_int.cpp) and pio_iosys_async_op_hdf5_write_impl()
 * (spio_async_hdf5_utils.cpp) - are themselves only compiled when that
 * feature is on; without this, the function would be dead code compiled
 * (unused) into every HDF5-enabled build regardless of whether multi-dataset
 * I/O was requested (final-review fix wave, Minor #11).
 */
#if PIO_USE_HDF5_MULTI_DATASET_IO
std::string spio_hdf5_md_write_err_varlist(file_desc_t *file, const int *varids, int nvars)
{
  assert(file && varids && (nvars > 0));

  std::ostringstream oss;
  for(int i = 0; i < nvars; i++){
    if(i > 0){
      oss << ", ";
    }
    oss << pio_get_vname_from_file(file, varids[i]) << "(" << varids[i] << ")";
  }

  return oss.str();
}

/* Returns true iff any value appears more than once among varids[0..nvars-1]
 * - see the declaration in spio_hdf5_utils.hpp for why this check is needed
 * and why it is shared (not static). nvars is typically small (a handful),
 * so a simple, obviously-correct std::unordered_set-based check is preferred
 * over a cleverer one - correctness matters far more than micro-performance
 * here.
 */
bool spio_hdf5_md_write_has_duplicate_varids(const int *varids, int nvars)
{
  assert(varids && (nvars > 0));

  std::unordered_set<int> seen_varids;
  for(int i = 0; i < nvars; i++){
    if(!seen_varids.insert(varids[i]).second){
      return true;
    }
  }

  return false;
}
#endif /* PIO_USE_HDF5_MULTI_DATASET_IO */
#endif
