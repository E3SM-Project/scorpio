#include "pio_config.h"
#include "pio.h"
#include "pio_internal.h"
#include "pio_api_impl.h"
#include "spio_tracer.hpp"
#include "spio_gptl_utils.hpp"

#if defined(SPIO_API_HOOK_INCLUDE)
#include SPIO_API_HOOK_INCLUDE
#endif

/* ================= File meta-data APIs ============== */
int PIOc_redef(int ncid)
{
#if SPIO_ENABLE_API_TIMING
  SPIO_Util::GPTL_Util::GPTL_timer func_timer("SPIO:PIOc_redef");
#endif
#if defined(SPIO_PRE_API_HOOK)
  SPIO_PRE_API_HOOK;
#endif
#if SPIO_ENABLE_API_TRACING
  SPIO_Util::Tracer::Timed_func_call_tracer tr("PIOc_redef");
  tr.set_file_id(ncid).add_arg("ncid", ncid).flush();
#endif
  int ret = PIOc_redef_impl(ncid);
#if defined(SPIO_POST_API_HOOK)
  SPIO_POST_API_HOOK;
#endif
  return ret;
}

int PIOc_enddef(int ncid)
{
#if SPIO_ENABLE_API_TIMING
  SPIO_Util::GPTL_Util::GPTL_timer func_timer("SPIO:PIOc_enddef");
#endif
#if defined(SPIO_PRE_API_HOOK)
  SPIO_PRE_API_HOOK;
#endif
#if SPIO_ENABLE_API_TRACING
  SPIO_Util::Tracer::Timed_func_call_tracer tr("PIOc_enddef");
  tr.set_file_id(ncid).add_arg("ncid", ncid).flush();
#endif
  int ret = PIOc_enddef_impl(ncid);
#if defined(SPIO_POST_API_HOOK)
  SPIO_POST_API_HOOK;
#endif
  return ret;
}

int PIOc_inq_format(int ncid, int *formatp)
{
#if SPIO_ENABLE_API_TIMING
  SPIO_Util::GPTL_Util::GPTL_timer func_timer("SPIO:PIOc_inqx");
#endif
  int ret = PIO_NOERR;

#if defined(SPIO_PRE_API_HOOK)
  SPIO_PRE_API_HOOK;
#endif
#if SPIO_ENABLE_API_TRACING
  SPIO_Util::Tracer::Timed_func_call_tracer tr("PIOc_inq_format");
  tr.set_file_id(ncid).add_arg("ncid", ncid).
    add_arg("*formatp", formatp).flush();
#endif
  ret = PIOc_inq_format_impl(ncid, formatp);

#if SPIO_ENABLE_API_TRACING
  tr.add_rval("*formatp", formatp);
#endif
#if defined(SPIO_POST_API_HOOK)
  SPIO_POST_API_HOOK;
#endif
  return ret;
}

int PIOc_inq(int ncid, int *ndimsp, int *nvarsp, int *ngattsp, int *unlimdimidp)
{
#if SPIO_ENABLE_API_TIMING
  SPIO_Util::GPTL_Util::GPTL_timer func_timer("SPIO:PIOc_inqx");
#endif
  int ret = PIO_NOERR;

#if defined(SPIO_PRE_API_HOOK)
  SPIO_PRE_API_HOOK;
#endif
#if SPIO_ENABLE_API_TRACING
  SPIO_Util::Tracer::Timed_func_call_tracer tr("PIOc_inq");
  tr.set_file_id(ncid).add_arg("ncid", ncid).
    add_arg("*ndimsp", ndimsp).add_arg("*nvarsp", nvarsp).
    add_arg("*ngattsp", ngattsp).add_arg("*unlimdimidp", unlimdimidp).flush();
#endif
  ret = PIOc_inq_impl(ncid, ndimsp, nvarsp, ngattsp, unlimdimidp);

#if SPIO_ENABLE_API_TRACING
  tr.add_rval("*ndimsp", ndimsp).add_rval("*nvarsp", nvarsp).
    add_rval("*ngattsp", ngattsp).add_rval("*unlimdimidp", unlimdimidp);
#endif
#if defined(SPIO_POST_API_HOOK)
  SPIO_POST_API_HOOK;
#endif
  return ret;
}

int PIOc_inq_ndims(int ncid, int *ndimsp)
{
#if SPIO_ENABLE_API_TIMING
  SPIO_Util::GPTL_Util::GPTL_timer func_timer("SPIO:PIOc_inqx");
#endif
  int ret = PIO_NOERR;

#if defined(SPIO_PRE_API_HOOK)
  SPIO_PRE_API_HOOK;
#endif
#if SPIO_ENABLE_API_TRACING
  SPIO_Util::Tracer::Timed_func_call_tracer tr("PIOc_inq_ndims");
  tr.set_file_id(ncid).add_arg("ncid", ncid).
    add_arg("*ndimsp", ndimsp).flush();
#endif
  ret = PIOc_inq_ndims_impl(ncid, ndimsp);

#if SPIO_ENABLE_API_TRACING
  tr.add_rval("*ndimsp", (ndimsp) ? (*ndimsp) : 0);
#endif
#if defined(SPIO_POST_API_HOOK)
  SPIO_POST_API_HOOK;
#endif
  return ret;
}

int PIOc_inq_nvars(int ncid, int *nvarsp)
{
#if SPIO_ENABLE_API_TIMING
  SPIO_Util::GPTL_Util::GPTL_timer func_timer("SPIO:PIOc_inqx");
#endif
  int ret = PIO_NOERR;

#if defined(SPIO_PRE_API_HOOK)
  SPIO_PRE_API_HOOK;
#endif
#if SPIO_ENABLE_API_TRACING
  SPIO_Util::Tracer::Timed_func_call_tracer tr("PIOc_inq_nvars");
  tr.set_file_id(ncid).add_arg("ncid", ncid).
    add_arg("*nvarsp", nvarsp).flush();
#endif
  ret = PIOc_inq_nvars_impl(ncid, nvarsp);

#if SPIO_ENABLE_API_TRACING
  tr.add_rval("*nvarsp", (nvarsp) ? (*nvarsp) : 0);
#endif
#if defined(SPIO_POST_API_HOOK)
  SPIO_POST_API_HOOK;
#endif
  return ret;
}

int PIOc_inq_natts(int ncid, int *ngattsp)
{
#if SPIO_ENABLE_API_TIMING
  SPIO_Util::GPTL_Util::GPTL_timer func_timer("SPIO:PIOc_inqx");
#endif
  int ret = PIO_NOERR;

#if defined(SPIO_PRE_API_HOOK)
  SPIO_PRE_API_HOOK;
#endif
#if SPIO_ENABLE_API_TRACING
  SPIO_Util::Tracer::Timed_func_call_tracer tr("PIOc_inq_natts");
  tr.set_file_id(ncid).add_arg("ncid", ncid).
    add_arg("*ngattsp", ngattsp).flush();
#endif
  ret = PIOc_inq_natts_impl(ncid, ngattsp);

#if SPIO_ENABLE_API_TRACING
  tr.add_rval("*ngattsp", (ngattsp) ? (*ngattsp) : 0);
#endif
#if defined(SPIO_POST_API_HOOK)
  SPIO_POST_API_HOOK;
#endif
  return ret;
}

int PIOc_inq_unlimdim(int ncid, int *unlimdimidp)
{
#if SPIO_ENABLE_API_TIMING
  SPIO_Util::GPTL_Util::GPTL_timer func_timer("SPIO:PIOc_inqx");
#endif
  int ret = PIO_NOERR;

#if defined(SPIO_PRE_API_HOOK)
  SPIO_PRE_API_HOOK;
#endif
#if SPIO_ENABLE_API_TRACING
  SPIO_Util::Tracer::Timed_func_call_tracer tr("PIOc_inq_unlimdim");
  tr.set_file_id(ncid).add_arg("ncid", ncid).
    add_arg("*unlimdimidp", unlimdimidp).flush();
#endif
  ret = PIOc_inq_unlimdim_impl(ncid, unlimdimidp);

#if SPIO_ENABLE_API_TRACING
  tr.add_rval("*unlimdimidp", (unlimdimidp) ? (*unlimdimidp) : -1);
#endif
#if defined(SPIO_POST_API_HOOK)
  SPIO_POST_API_HOOK;
#endif
  return ret;
}

int PIOc_inq_unlimdims(int ncid, int *nunlimdimsp, int *unlimdimidsp)
{
#if SPIO_ENABLE_API_TIMING
  SPIO_Util::GPTL_Util::GPTL_timer func_timer("SPIO:PIOc_inqx");
#endif
  int ret = PIO_NOERR;

#if defined(SPIO_PRE_API_HOOK)
  SPIO_PRE_API_HOOK;
#endif
#if SPIO_ENABLE_API_TRACING
  SPIO_Util::Tracer::Timed_func_call_tracer tr("PIOc_inq_unlimdims");
  tr.set_file_id(ncid).add_arg("ncid", ncid).
    add_arg("*nunlimdimsp", nunlimdimsp).
    add_arg("*unlimdimidsp", unlimdimidsp).flush();
#endif
  ret = PIOc_inq_unlimdims_impl(ncid, nunlimdimsp, unlimdimidsp);

#if SPIO_ENABLE_API_TRACING
  tr.add_rval("*nunlimdimsp", (nunlimdimsp) ? (*nunlimdimsp) : 0);
  if(nunlimdimsp && (*nunlimdimsp > 0)){
    tr.add_rval("*unlimdimidp", unlimdimidsp, *nunlimdimsp);
  }
#endif
#if defined(SPIO_POST_API_HOOK)
  SPIO_POST_API_HOOK;
#endif
  return ret;
}

int PIOc_inq_type(int ncid, nc_type xtype, char *name, PIO_Offset *sizep)
{
#if SPIO_ENABLE_API_TIMING
  SPIO_Util::GPTL_Util::GPTL_timer func_timer("SPIO:PIOc_inqx");
#endif
  int ret = PIO_NOERR;

#if defined(SPIO_PRE_API_HOOK)
  SPIO_PRE_API_HOOK;
#endif
#if SPIO_ENABLE_API_TRACING
  SPIO_Util::Tracer::Timed_func_call_tracer tr("PIOc_inq_type");
  tr.set_file_id(ncid).add_arg("ncid", ncid).
    add_arg("xtype", static_cast<int>(xtype)).
    add_arg("*name", name).add_arg("*sizep", sizep).flush();
#endif
  ret = PIOc_inq_type_impl(ncid, xtype, name, sizep);

#if SPIO_ENABLE_API_TRACING
  tr.add_rval("*name", name).add_rval("*sizep", sizep);
#endif
#if defined(SPIO_POST_API_HOOK)
  SPIO_POST_API_HOOK;
#endif
  return ret;
}
