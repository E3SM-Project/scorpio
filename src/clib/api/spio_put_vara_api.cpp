#include "pio_config.h"
#include "pio.h"
#include "pio_internal.h"
#include "pio_api_impl.h"
#include "spio_tracer.hpp"
#include "spio_gptl_utils.hpp"

#if defined(SPIO_API_HOOK_INCLUDE)
#include SPIO_API_HOOK_INCLUDE
#endif

/* APIs for writing a hyperslab of non-distributed data/variable */
int PIOc_put_vara(int ncid, int varid, const PIO_Offset *start, const PIO_Offset *count,
                  const void *buf)
{
#if SPIO_ENABLE_API_TIMING
  SPIO_Util::GPTL_Util::GPTL_timer func_timer("SPIO:PIOc_put_varx");
#endif
#if defined(SPIO_PRE_API_HOOK)
  SPIO_PRE_API_HOOK;
#endif
#if SPIO_ENABLE_API_TRACING
  SPIO_Util::Tracer::Timed_func_call_tracer tr("PIOc_put_vara");
  tr.set_file_id(ncid).add_arg("ncid", ncid).
    add_arg("varid", varid).add_arg("*start", start).
    add_arg("*count", count).add_arg("*buf", buf).flush();
#endif
  int ret = PIOc_put_vara_impl(ncid, varid, start, count, buf);
#if defined(SPIO_POST_API_HOOK)
  SPIO_POST_API_HOOK;
#endif
  return ret;
}

int PIOc_put_vara_text(int ncid, int varid, const PIO_Offset *start,
                       const PIO_Offset *count, const char *op)
{
#if SPIO_ENABLE_API_TIMING
  SPIO_Util::GPTL_Util::GPTL_timer func_timer("SPIO:PIOc_put_varx");
#endif
#if defined(SPIO_PRE_API_HOOK)
  SPIO_PRE_API_HOOK;
#endif
#if SPIO_ENABLE_API_TRACING
  SPIO_Util::Tracer::Timed_func_call_tracer tr("PIOc_put_vara_text");
  tr.set_file_id(ncid).add_arg("ncid", ncid).
    add_arg("varid", varid).add_arg("*start", start).
    add_arg("*count", count).add_arg("*op", static_cast<const void *>(op)).flush();
#endif
  int ret = PIOc_put_vara_text_impl(ncid, varid, start, count, op);
#if defined(SPIO_POST_API_HOOK)
  SPIO_POST_API_HOOK;
#endif
  return ret;
}

int PIOc_put_vara_schar(int ncid, int varid, const PIO_Offset *start,
                        const PIO_Offset *count, const signed char *op)
{
#if SPIO_ENABLE_API_TIMING
  SPIO_Util::GPTL_Util::GPTL_timer func_timer("SPIO:PIOc_put_varx");
#endif
#if defined(SPIO_PRE_API_HOOK)
  SPIO_PRE_API_HOOK;
#endif
#if SPIO_ENABLE_API_TRACING
  SPIO_Util::Tracer::Timed_func_call_tracer tr("PIOc_put_vara_schar");
  tr.set_file_id(ncid).add_arg("ncid", ncid).
    add_arg("varid", varid).add_arg("*start", start).
    add_arg("*count", count).add_arg("*op", op).flush();
#endif
  int ret = PIOc_put_vara_schar_impl(ncid, varid, start, count, op);
#if defined(SPIO_POST_API_HOOK)
  SPIO_POST_API_HOOK;
#endif
  return ret;
}

int PIOc_put_vara_short(int ncid, int varid, const PIO_Offset *start, const PIO_Offset *count,
                        const short *op)
{
#if SPIO_ENABLE_API_TIMING
  SPIO_Util::GPTL_Util::GPTL_timer func_timer("SPIO:PIOc_put_varx");
#endif
#if defined(SPIO_PRE_API_HOOK)
  SPIO_PRE_API_HOOK;
#endif
#if SPIO_ENABLE_API_TRACING
  SPIO_Util::Tracer::Timed_func_call_tracer tr("PIOc_put_vara_short");
  tr.set_file_id(ncid).add_arg("ncid", ncid).
    add_arg("varid", varid).add_arg("*start", start).
    add_arg("*count", count).add_arg("*op", op).flush();
#endif
  int ret = PIOc_put_vara_short_impl(ncid, varid, start, count, op);
#if defined(SPIO_POST_API_HOOK)
  SPIO_POST_API_HOOK;
#endif
  return ret;
}

int PIOc_put_vara_int(int ncid, int varid, const PIO_Offset *start, const PIO_Offset *count,
                      const int *op)
{
#if SPIO_ENABLE_API_TIMING
  SPIO_Util::GPTL_Util::GPTL_timer func_timer("SPIO:PIOc_put_varx");
#endif
#if defined(SPIO_PRE_API_HOOK)
  SPIO_PRE_API_HOOK;
#endif
#if SPIO_ENABLE_API_TRACING
  SPIO_Util::Tracer::Timed_func_call_tracer tr("PIOc_put_vara_int");
  tr.set_file_id(ncid).add_arg("ncid", ncid).
    add_arg("varid", varid).add_arg("*start", start).
    add_arg("*count", count).add_arg("*op", op).flush();
#endif
  int ret = PIOc_put_vara_int_impl(ncid, varid, start, count, op);
#if defined(SPIO_POST_API_HOOK)
  SPIO_POST_API_HOOK;
#endif
  return ret;
}

int PIOc_put_vara_long(int ncid, int varid, const PIO_Offset *start, const PIO_Offset *count,
                       const long *op)
{
#if SPIO_ENABLE_API_TIMING
  SPIO_Util::GPTL_Util::GPTL_timer func_timer("SPIO:PIOc_put_varx");
#endif
#if defined(SPIO_PRE_API_HOOK)
  SPIO_PRE_API_HOOK;
#endif
#if SPIO_ENABLE_API_TRACING
  SPIO_Util::Tracer::Timed_func_call_tracer tr("PIOc_put_vara_long");
  tr.set_file_id(ncid).add_arg("ncid", ncid).
    add_arg("varid", varid).add_arg("*start", start).
    add_arg("*count", count).add_arg("*op", op).flush();
#endif
  int ret = PIOc_put_vara_long_impl(ncid, varid, start, count, op);
#if defined(SPIO_POST_API_HOOK)
  SPIO_POST_API_HOOK;
#endif
  return ret;
}

int PIOc_put_vara_float(int ncid, int varid, const PIO_Offset *start,
                        const PIO_Offset *count, const float *op)
{
#if SPIO_ENABLE_API_TIMING
  SPIO_Util::GPTL_Util::GPTL_timer func_timer("SPIO:PIOc_put_varx");
#endif
#if defined(SPIO_PRE_API_HOOK)
  SPIO_PRE_API_HOOK;
#endif
#if SPIO_ENABLE_API_TRACING
  SPIO_Util::Tracer::Timed_func_call_tracer tr("PIOc_put_vara_float");
  tr.set_file_id(ncid).add_arg("ncid", ncid).
    add_arg("varid", varid).add_arg("*start", start).
    add_arg("*count", count).add_arg("*op", op).flush();
#endif
  int ret = PIOc_put_vara_float_impl(ncid, varid, start, count, op);
#if defined(SPIO_POST_API_HOOK)
  SPIO_POST_API_HOOK;
#endif
  return ret;
}

int PIOc_put_vara_double(int ncid, int varid, const PIO_Offset *start, const PIO_Offset *count,
                         const double *op)
{
#if SPIO_ENABLE_API_TIMING
  SPIO_Util::GPTL_Util::GPTL_timer func_timer("SPIO:PIOc_put_varx");
#endif
#if defined(SPIO_PRE_API_HOOK)
  SPIO_PRE_API_HOOK;
#endif
#if SPIO_ENABLE_API_TRACING
  SPIO_Util::Tracer::Timed_func_call_tracer tr("PIOc_put_vara_double");
  tr.set_file_id(ncid).add_arg("ncid", ncid).
    add_arg("varid", varid).add_arg("*start", start).
    add_arg("*count", count).add_arg("*op", op).flush();
#endif
  int ret = PIOc_put_vara_double_impl(ncid, varid, start, count, op);
#if defined(SPIO_POST_API_HOOK)
  SPIO_POST_API_HOOK;
#endif
  return ret;
}

int PIOc_put_vara_uchar(int ncid, int varid, const PIO_Offset *start, const PIO_Offset *count,
                        const unsigned char *op)
{
#if SPIO_ENABLE_API_TIMING
  SPIO_Util::GPTL_Util::GPTL_timer func_timer("SPIO:PIOc_put_varx");
#endif
#if defined(SPIO_PRE_API_HOOK)
  SPIO_PRE_API_HOOK;
#endif
#if SPIO_ENABLE_API_TRACING
  SPIO_Util::Tracer::Timed_func_call_tracer tr("PIOc_put_vara_uchar");
  tr.set_file_id(ncid).add_arg("ncid", ncid).
    add_arg("varid", varid).add_arg("*start", start).
    add_arg("*count", count).add_arg("*op", op).flush();
#endif
  int ret = PIOc_put_vara_uchar_impl(ncid, varid, start, count, op);
#if defined(SPIO_POST_API_HOOK)
  SPIO_POST_API_HOOK;
#endif
  return ret;
}

int PIOc_put_vara_ushort(int ncid, int varid, const PIO_Offset *start,
                         const PIO_Offset *count, const unsigned short *op)
{
#if SPIO_ENABLE_API_TIMING
  SPIO_Util::GPTL_Util::GPTL_timer func_timer("SPIO:PIOc_put_varx");
#endif
#if defined(SPIO_PRE_API_HOOK)
  SPIO_PRE_API_HOOK;
#endif
#if SPIO_ENABLE_API_TRACING
  SPIO_Util::Tracer::Timed_func_call_tracer tr("PIOc_put_vara_ushort");
  tr.set_file_id(ncid).add_arg("ncid", ncid).
    add_arg("varid", varid).add_arg("*start", start).
    add_arg("*count", count).add_arg("*op", op).flush();
#endif
  int ret = PIOc_put_vara_ushort_impl(ncid, varid, start, count, op);
#if defined(SPIO_POST_API_HOOK)
  SPIO_POST_API_HOOK;
#endif
  return ret;
}

int PIOc_put_vara_uint(int ncid, int varid, const PIO_Offset *start,
                       const PIO_Offset *count, const unsigned int *op)
{
#if SPIO_ENABLE_API_TIMING
  SPIO_Util::GPTL_Util::GPTL_timer func_timer("SPIO:PIOc_put_varx");
#endif
#if defined(SPIO_PRE_API_HOOK)
  SPIO_PRE_API_HOOK;
#endif
#if SPIO_ENABLE_API_TRACING
  SPIO_Util::Tracer::Timed_func_call_tracer tr("PIOc_put_vara_uint");
  tr.set_file_id(ncid).add_arg("ncid", ncid).
    add_arg("varid", varid).add_arg("*start", start).
    add_arg("*count", count).add_arg("*op", op).flush();
#endif
  int ret = PIOc_put_vara_uint_impl(ncid, varid, start, count, op);
#if defined(SPIO_POST_API_HOOK)
  SPIO_POST_API_HOOK;
#endif
  return ret;
}

int PIOc_put_vara_longlong(int ncid, int varid, const PIO_Offset *start,
                           const PIO_Offset *count, const long long *op)
{
#if SPIO_ENABLE_API_TIMING
  SPIO_Util::GPTL_Util::GPTL_timer func_timer("SPIO:PIOc_put_varx");
#endif
#if defined(SPIO_PRE_API_HOOK)
  SPIO_PRE_API_HOOK;
#endif
#if SPIO_ENABLE_API_TRACING
  SPIO_Util::Tracer::Timed_func_call_tracer tr("PIOc_put_vara_longlong");
  tr.set_file_id(ncid).add_arg("ncid", ncid).
    add_arg("varid", varid).add_arg("*start", start).
    add_arg("*count", count).add_arg("*op", op).flush();
#endif
  int ret = PIOc_put_vara_longlong_impl(ncid, varid, start, count, op);
#if defined(SPIO_POST_API_HOOK)
  SPIO_POST_API_HOOK;
#endif
  return ret;
}

int PIOc_put_vara_ulonglong(int ncid, int varid, const PIO_Offset *start,
                            const PIO_Offset *count, const unsigned long long *op)
{
#if SPIO_ENABLE_API_TIMING
  SPIO_Util::GPTL_Util::GPTL_timer func_timer("SPIO:PIOc_put_varx");
#endif
#if defined(SPIO_PRE_API_HOOK)
  SPIO_PRE_API_HOOK;
#endif
#if SPIO_ENABLE_API_TRACING
  SPIO_Util::Tracer::Timed_func_call_tracer tr("PIOc_put_vara_ulonglong");
  tr.set_file_id(ncid).add_arg("ncid", ncid).
    add_arg("varid", varid).add_arg("*start", start).
    add_arg("*count", count).add_arg("*op", op).flush();
#endif
  int ret = PIOc_put_vara_ulonglong_impl(ncid, varid, start, count, op);
#if defined(SPIO_POST_API_HOOK)
  SPIO_POST_API_HOOK;
#endif
  return ret;
}
