#include "pio_config.h"
#include "pio.h"
#include "pio_internal.h"
#include "pio_api_impl.h"
//#include "spio_gptl_utils.hpp"

#if defined(SPIO_API_HOOK_INCLUDE)
#include SPIO_API_HOOK_INCLUDE
#endif

/* ========== Error handling APIs =========== */
int PIOc_strerror(int pioerr, char *errmsg, size_t errmsg_sz)
{
#if SPIO_ENABLE_API_TIMING
  //SPIO_Util::GPTL_Util::GPTL_timer func_timer("SPIO:PIOc_strerror");
#endif
#if defined(SPIO_PRE_API_HOOK)
  SPIO_PRE_API_HOOK;
#endif
  /* FIXME: Handle non I/O system specific calls */
  int ret = PIOc_strerror_impl(pioerr, errmsg, errmsg_sz);
#if defined(SPIO_POST_API_HOOK)
  SPIO_POST_API_HOOK;
#endif
  return ret;
}

int PIOc_set_log_level(int level)
{
#if SPIO_ENABLE_API_TIMING
  //SPIO_Util::GPTL_Util::GPTL_timer func_timer("SPIO:PIOc_set_log_level");
#endif
#if defined(SPIO_PRE_API_HOOK)
  SPIO_PRE_API_HOOK;
#endif
  /* FIXME: Handle non I/O system specific calls */
  int ret = PIOc_set_log_level_impl(level);
#if defined(SPIO_POST_API_HOOK)
  SPIO_POST_API_HOOK;
#endif
  return ret;
}


