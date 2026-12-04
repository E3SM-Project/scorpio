#include "pio_config.h"
#include "pio.h"
#include "pio_internal.h"
#include "pio_api_impl.h"
#include <string>

#if defined(SPIO_API_HOOK_INCLUDE)
#include SPIO_API_HOOK_INCLUDE
#endif

/* ========== APIs to get information about the library =========== */
int PIOc_get_version_major(void )
{
#if defined(SPIO_PRE_API_HOOK)
  SPIO_PRE_API_HOOK;
#endif
  int ret = PIO_VERSION_MAJOR;
#if defined(SPIO_POST_API_HOOK)
  SPIO_POST_API_HOOK;
#endif
  return ret;
}

int PIOc_get_version_minor(void )
{
#if defined(SPIO_PRE_API_HOOK)
  SPIO_PRE_API_HOOK;
#endif
  int ret = PIO_VERSION_MINOR;
#if defined(SPIO_POST_API_HOOK)
  SPIO_POST_API_HOOK;
#endif
  return ret;
}

int PIOc_get_version_patch(void )
{
#if defined(SPIO_PRE_API_HOOK)
  SPIO_PRE_API_HOOK;
#endif
  int ret = PIO_VERSION_PATCH;
#if defined(SPIO_POST_API_HOOK)
  SPIO_POST_API_HOOK;
#endif
  return ret;
}

int PIOc_get_version_string(char *vstr, int len)
{
#if defined(SPIO_PRE_API_HOOK)
  SPIO_PRE_API_HOOK;
#endif
  if(vstr && (len > 0)){
    const std::string SEP = ".";
    std::string v = std::to_string(PIO_VERSION_MAJOR) + SEP +
                    std::to_string(PIO_VERSION_MINOR) + SEP +
                    std::to_string(PIO_VERSION_PATCH);
    strncpy(vstr, v.c_str(), len);
  }

  int ret = PIO_NOERR;
#if defined(SPIO_POST_API_HOOK)
  SPIO_POST_API_HOOK;
#endif
  return ret;
}

int PIOc_get_version_hash(char *vstr, int len)
{
#if defined(SPIO_PRE_API_HOOK)
  SPIO_PRE_API_HOOK;
#endif
  if(vstr && (len > 0)){
    strncpy(vstr, PIO_VERSION_HASH, len);
  }

  int ret = PIO_NOERR;
#if defined(SPIO_POST_API_HOOK)
  SPIO_POST_API_HOOK;
#endif
  return ret;
}

int PIOc_get_version(int *major, int *minor, int *patch, char *vstr, int vstr_len)
{
#if defined(SPIO_PRE_API_HOOK)
  SPIO_PRE_API_HOOK;
#endif
  if(major){
    *major = PIO_VERSION_MAJOR;
  }
  if(minor){
    *minor = PIO_VERSION_MINOR;
  }
  if(patch){
    *patch = PIO_VERSION_PATCH;
  }

  int ret = PIOc_get_version_string(vstr, vstr_len);
#if defined(SPIO_POST_API_HOOK)
  SPIO_POST_API_HOOK;
#endif
  return ret;
}

