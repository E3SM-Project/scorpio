#include "pio_config.h"
#include "pio.h"
#include "pio_internal.h"
#include "pio_api_impl.h"
#include "spio_tracer.hpp"
#include "spio_gptl_utils.hpp"
#if defined(SPIO_API_HOOK_INCLUDE)
#include SPIO_API_HOOK_INCLUDE
#endif

/* ================= Read/Write APIs for distributed data ================ */
int PIOc_advanceframe(int ncid, int varid)
{
#if SPIO_ENABLE_API_TIMING
  SPIO_Util::GPTL_Util::GPTL_timer func_timer("SPIO:PIOc_advanceframe");
#endif
#if defined(SPIO_PRE_API_HOOK)
  SPIO_PRE_API_HOOK;
#endif
#if SPIO_ENABLE_API_TRACING
  SPIO_Util::Tracer::Timed_func_call_tracer tr("PIOc_advanceframe");
  tr.set_file_id(ncid).add_arg("ncid", ncid).add_arg("varid", varid).flush();
#endif
  int ret = PIOc_advanceframe_impl(ncid, varid);
#if defined(SPIO_POST_API_HOOK)
  SPIO_POST_API_HOOK;
#endif
  return ret;
}

int PIOc_setframe(int ncid, int varid, int frame)
{
#if SPIO_ENABLE_API_TIMING
  SPIO_Util::GPTL_Util::GPTL_timer func_timer("SPIO:PIOc_setframe");
#endif
#if defined(SPIO_PRE_API_HOOK)
  SPIO_PRE_API_HOOK;
#endif
#if SPIO_ENABLE_API_TRACING
  SPIO_Util::Tracer::Timed_func_call_tracer tr("PIOc_setframe");
  tr.set_file_id(ncid).add_arg("ncid", ncid).add_arg("varid", varid).
    add_arg("frame", frame).flush();
#endif
  int ret = PIOc_setframe_impl(ncid, varid, frame);
#if defined(SPIO_POST_API_HOOK)
  SPIO_POST_API_HOOK;
#endif
  return ret;
}

int PIOc_write_darray(int ncid, int varid, int ioid, PIO_Offset arraylen, const void *array,
                      const void *fillvalue)
{
#if SPIO_ENABLE_API_TIMING
  SPIO_Util::GPTL_Util::GPTL_timer func_timer("SPIO:PIOc_write_darray");
#endif
#if defined(SPIO_PRE_API_HOOK)
  SPIO_PRE_API_HOOK;
#endif
#if SPIO_ENABLE_API_TRACING
  SPIO_Util::Tracer::Timed_func_call_tracer tr("PIOc_write_darray");
  tr.set_file_id(ncid).add_arg("ncid", ncid).add_arg("varid", varid).
    add_arg("ioid", ioid).add_arg("arraylen", static_cast<long long int>(arraylen)).
    add_arg("*array", array).add_arg("*fillvalue", fillvalue).flush();
#endif
  int ret = PIOc_write_darray_impl(ncid, varid, ioid, arraylen, array, fillvalue);
#if defined(SPIO_POST_API_HOOK)
  SPIO_POST_API_HOOK;
#endif
  return ret;
}

int PIOc_write_darray_multi(int ncid, const int *varids, int ioid, int nvars, PIO_Offset arraylen,
                            const void *array, const int *frame, const void **fillvalue, bool flushtodisk)
{
#if SPIO_ENABLE_API_TIMING
  SPIO_Util::GPTL_Util::GPTL_timer func_timer("SPIO:PIOc_write_darray_multi");
#endif
#if defined(SPIO_PRE_API_HOOK)
  SPIO_PRE_API_HOOK;
#endif
#if SPIO_ENABLE_API_TRACING
  SPIO_Util::Tracer::Timed_func_call_tracer tr("PIOc_write_darray_multi");
  tr.set_file_id(ncid).add_arg("ncid", ncid).add_arg("*varids", varids).
    add_arg("ioid", ioid).add_arg("nvars", nvars).
    add_arg("arraylen", static_cast<long long int>(arraylen)).
    add_arg("*array", array).add_arg("*frame", frame).
    add_arg("*fillvalue", fillvalue).
    add_arg("flushtodisk", flushtodisk).flush();
#endif
  int ret = PIOc_write_darray_multi_impl(ncid, varids, ioid, nvars, arraylen,
                                      array, frame, fillvalue, flushtodisk);
#if defined(SPIO_POST_API_HOOK)
  SPIO_POST_API_HOOK;
#endif
  return ret;
}

int PIOc_read_darray(int ncid, int varid, int ioid, PIO_Offset arraylen, void *array)
{
#if SPIO_ENABLE_API_TIMING
  SPIO_Util::GPTL_Util::GPTL_timer func_timer("SPIO:PIOc_read_darray");
#endif
#if defined(SPIO_PRE_API_HOOK)
  SPIO_PRE_API_HOOK;
#endif
#if SPIO_ENABLE_API_TRACING
  SPIO_Util::Tracer::Timed_func_call_tracer tr("PIOc_read_darray");
  tr.set_file_id(ncid).add_arg("ncid", ncid).add_arg("varid", varid).
    add_arg("ioid", ioid).add_arg("arraylen", static_cast<long long int>(arraylen)).
    add_arg("*array", array).flush();
#endif
  int ret = PIOc_read_darray_impl(ncid, varid, ioid, arraylen, array);
#if defined(SPIO_POST_API_HOOK)
  SPIO_POST_API_HOOK;
#endif
  return ret;
}

int PIOc_get_local_array_size(int ioid)
{
#if SPIO_ENABLE_API_TIMING
  //SPIO_Util::GPTL_Util::GPTL_timer func_timer("SPIO:PIOc_get_local_array_size");
#endif
#if defined(SPIO_PRE_API_HOOK)
  SPIO_PRE_API_HOOK;
#endif
  /* FIXME: How should we trace these non I/O system specific functions? */
  int ret = PIOc_get_local_array_size_impl(ioid);
#if defined(SPIO_POST_API_HOOK)
  SPIO_POST_API_HOOK;
#endif
  return ret;
}
