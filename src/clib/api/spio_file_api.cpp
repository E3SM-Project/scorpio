#include "pio_config.h"
#include "pio.h"
#include "pio_internal.h"
#include "pio_api_impl.h"
#include "spio_tracer.hpp"
#include "spio_gptl_utils.hpp"

#if defined(SPIO_API_HOOK_INCLUDE)
#include SPIO_API_HOOK_INCLUDE
#endif

/* ================= File APIs ================= */
int PIOc_deletefile(int iosysid, const char *filename)
{
#if SPIO_ENABLE_API_TIMING
  SPIO_Util::GPTL_Util::GPTL_timer func_timer("SPIO:PIOc_deletefile");
#endif
#if defined(SPIO_PRE_API_HOOK)
  SPIO_PRE_API_HOOK;
#endif
#if SPIO_ENABLE_API_TRACING
  SPIO_Util::Tracer::Timed_func_call_tracer tr("PIOc_deletefile");
  tr.set_iosys_id(iosysid).add_arg("iosysid", iosysid).
    add_arg("*filename", filename).flush();
#endif
  int ret = PIOc_deletefile_impl(iosysid, filename);
#if defined(SPIO_POST_API_HOOK)
  SPIO_POST_API_HOOK;
#endif
  return ret;
}

int PIOc_createfile(int iosysid, int *ncidp, const int *iotype, const char *fname, int mode)
{
#if SPIO_ENABLE_API_TIMING
  SPIO_Util::GPTL_Util::GPTL_timer func_timer("SPIO:PIOc_createfile");
#endif
  int ret = PIO_NOERR;
#if defined(SPIO_PRE_API_HOOK)
  SPIO_PRE_API_HOOK;
#endif
#if SPIO_ENABLE_API_TRACING
  SPIO_Util::Tracer::Timed_func_call_tracer tr("PIOc_createfile");
  tr.set_iosys_id(iosysid).add_arg("iosysid", iosysid).
    add_arg("*ncidp", ncidp).add_arg("*iotype", iotype).
    add_arg("*fname", fname).add_arg("mode", mode).flush();
#endif
  ret = PIOc_createfile_impl(iosysid, ncidp, iotype, fname, mode);

#if SPIO_ENABLE_API_TRACING
  tr.add_rval("*ncidp", ncidp);
#endif
#if defined(SPIO_POST_API_HOOK)
  SPIO_POST_API_HOOK;
#endif
  return ret;
}

int PIOc_create(int iosysid, const char *path, int cmode, int *ncidp)
{
#if SPIO_ENABLE_API_TIMING
  SPIO_Util::GPTL_Util::GPTL_timer func_timer("SPIO:PIOc_create");
#endif
  int ret = PIO_NOERR;
#if defined(SPIO_PRE_API_HOOK)
  SPIO_PRE_API_HOOK;
#endif
#if SPIO_ENABLE_API_TRACING
  SPIO_Util::Tracer::Timed_func_call_tracer tr("PIOc_create");
  tr.set_iosys_id(iosysid).add_arg("iosysid", iosysid).
    add_arg("*path", path).add_arg("cmode", cmode).
    add_arg("*ncidp", ncidp).flush();
#endif
  ret = PIOc_create_impl(iosysid, path, cmode, ncidp);

#if SPIO_ENABLE_API_TRACING
  tr.add_rval("*ncidp", ncidp);
#endif
#if defined(SPIO_POST_API_HOOK)
  SPIO_POST_API_HOOK;
#endif
  return ret;
}

int PIOc_openfile(int iosysid, int *ncidp, int *iotype, const char *fname, int mode)
{
#if SPIO_ENABLE_API_TIMING
  SPIO_Util::GPTL_Util::GPTL_timer func_timer("SPIO:PIOc_openfile");
#endif
  int ret = PIO_NOERR;
#if defined(SPIO_PRE_API_HOOK)
  SPIO_PRE_API_HOOK;
#endif
#if SPIO_ENABLE_API_TRACING
  SPIO_Util::Tracer::Timed_func_call_tracer tr("PIOc_openfile");
  tr.set_iosys_id(iosysid).add_arg("iosysid", iosysid).
    add_arg("*ncidp", ncidp).add_arg("*iotype", iotype).
    add_arg("*fname", fname).add_arg("mode", mode).flush();
#endif
  ret = PIOc_openfile_impl(iosysid, ncidp, iotype, fname, mode);

#if SPIO_ENABLE_API_TRACING
  tr.add_rval("*ncidp", ncidp).add_rval("*iotype", iotype);
#endif
#if defined(SPIO_POST_API_HOOK)
  SPIO_POST_API_HOOK;
#endif
  return ret;
}

int PIOc_openfile2(int iosysid, int *ncidp, int *iotype, const char *fname, int mode)
{
#if SPIO_ENABLE_API_TIMING
  SPIO_Util::GPTL_Util::GPTL_timer func_timer("SPIO:PIOc_openfile2");
#endif
  int ret = PIO_NOERR;
#if defined(SPIO_PRE_API_HOOK)
  SPIO_PRE_API_HOOK;
#endif
#if SPIO_ENABLE_API_TRACING
  SPIO_Util::Tracer::Timed_func_call_tracer tr("PIOc_openfile2");
  tr.set_iosys_id(iosysid).add_arg("iosysid", iosysid).
    add_arg("*ncidp", ncidp).add_arg("*iotype", iotype).
    add_arg("*fname", fname).add_arg("mode", mode).flush();
#endif
  ret = PIOc_openfile2_impl(iosysid, ncidp, iotype, fname, mode);

#if SPIO_ENABLE_API_TRACING
  tr.add_rval("*ncidp", ncidp).add_rval("*iotype", iotype);
#endif
#if defined(SPIO_POST_API_HOOK)
  SPIO_POST_API_HOOK;
#endif
  return ret;
}

int PIOc_openfile_retry(int iosysid, int *ncidp, int *iotype,
                        const char *filename, int mode, int retry)
{
#if SPIO_ENABLE_API_TIMING
  SPIO_Util::GPTL_Util::GPTL_timer func_timer("SPIO:PIOc_openfile_retry");
#endif
  int ret = PIO_NOERR;
#if defined(SPIO_PRE_API_HOOK)
  SPIO_PRE_API_HOOK;
#endif
#if SPIO_ENABLE_API_TRACING
  SPIO_Util::Tracer::Timed_func_call_tracer tr("PIOc_openfile_retry");
  tr.set_iosys_id(iosysid).add_arg("iosysid", iosysid).
    add_arg("*ncidp", ncidp).add_arg("*iotype", iotype).
    add_arg("*filename", filename).add_arg("mode", mode).add_arg("retry", retry).flush();
#endif
  ret = PIOc_openfile_retry_impl(iosysid, ncidp, iotype, filename, mode, retry);

#if SPIO_ENABLE_API_TRACING
  tr.add_rval("*ncidp", ncidp).add_rval("*iotype", iotype);
#endif
#if defined(SPIO_POST_API_HOOK)
  SPIO_POST_API_HOOK;
#endif
  return ret;
}

int PIOc_open(int iosysid, const char *path, int mode, int *ncidp)
{
#if SPIO_ENABLE_API_TIMING
  SPIO_Util::GPTL_Util::GPTL_timer func_timer("SPIO:PIOc_open");
#endif
  int ret = PIO_NOERR;
#if defined(SPIO_PRE_API_HOOK)
  SPIO_PRE_API_HOOK;
#endif
#if SPIO_ENABLE_API_TRACING
  SPIO_Util::Tracer::Timed_func_call_tracer tr("PIOc_open");
  tr.set_iosys_id(iosysid).add_arg("iosysid", iosysid).
    add_arg("*path", path).add_arg("mode", mode).
    add_arg("*ncidp", ncidp).flush();
#endif
  ret = PIOc_open_impl(iosysid, path, mode, ncidp);

#if SPIO_ENABLE_API_TRACING
  tr.add_rval("*ncidp", ncidp);
#endif
#if defined(SPIO_POST_API_HOOK)
  SPIO_POST_API_HOOK;
#endif
  return ret;
}

int PIOc_closefile(int ncid)
{
#if SPIO_ENABLE_API_TIMING
  SPIO_Util::GPTL_Util::GPTL_timer func_timer("SPIO:PIOc_closefile");
#endif
#if defined(SPIO_PRE_API_HOOK)
  SPIO_PRE_API_HOOK;
#endif
#if SPIO_ENABLE_API_TRACING
  SPIO_Util::Tracer::Timed_func_call_tracer tr("PIOc_closefile");
  tr.set_file_id(ncid).add_arg("ncid", ncid).flush();
#endif
  int ret = PIOc_closefile_impl(ncid);
#if defined(SPIO_POST_API_HOOK)
  SPIO_POST_API_HOOK;
#endif
  return ret;
}

int PIOc_File_is_Open(int ncid)
{
#if SPIO_ENABLE_API_TIMING
  //SPIO_Util::GPTL_Util::GPTL_timer func_timer("SPIO:PIOc_File_is_Open");
#endif
#if defined(SPIO_PRE_API_HOOK)
  SPIO_PRE_API_HOOK;
#endif
#if SPIO_ENABLE_API_TRACING
  SPIO_Util::Tracer::Timed_func_call_tracer tr("PIOc_File_is_Open");
  tr.set_file_id(ncid).add_arg("ncid", ncid).flush();
#endif
  int ret = PIOc_File_is_Open_impl(ncid);
#if defined(SPIO_POST_API_HOOK)
  SPIO_POST_API_HOOK;
#endif
  return ret;
}

/* Set the error hanlding for a file. */
int PIOc_Set_File_Error_Handling(int ncid, int method)
{
#if SPIO_ENABLE_API_TIMING
  //SPIO_Util::GPTL_Util::GPTL_timer func_timer("SPIO:PIOc_Set_File_Error_Handling");
#endif
#if defined(SPIO_PRE_API_HOOK)
  SPIO_PRE_API_HOOK;
#endif
#if SPIO_ENABLE_API_TRACING
  SPIO_Util::Tracer::Timed_func_call_tracer tr("PIOc_Set_File_Error_Handling");
  tr.set_file_id(ncid).add_arg("ncid", ncid).add_arg("method", method).flush();
#endif
  int ret = PIOc_Set_File_Error_Handling_impl(ncid, method);
#if defined(SPIO_POST_API_HOOK)
  SPIO_POST_API_HOOK;
#endif
  return ret;
}

int PIOc_sync(int ncid)
{
#if SPIO_ENABLE_API_TIMING
  SPIO_Util::GPTL_Util::GPTL_timer func_timer("SPIO:PIOc_sync");
#endif
#if defined(SPIO_PRE_API_HOOK)
  SPIO_PRE_API_HOOK;
#endif
#if SPIO_ENABLE_API_TRACING
  SPIO_Util::Tracer::Timed_func_call_tracer tr("PIOc_sync");
  tr.set_file_id(ncid).add_arg("ncid", ncid).flush();
#endif
  int ret = PIOc_sync_impl(ncid);
#if defined(SPIO_POST_API_HOOK)
  SPIO_POST_API_HOOK;
#endif
  return ret;
}
