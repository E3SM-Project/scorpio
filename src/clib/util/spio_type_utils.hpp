#ifndef __SPIO_TYPE_UTILS_HPP__
#define __SPIO_TYPE_UTILS_HPP__

#include "pio_config.h"
#include "pio.h"
#include "pio_internal.h"
#include "pio_types.hpp"

#include <cassert>
#include <limits>
#include <type_traits>
#include <iostream>

namespace SPIO_Util{
  /* FIXME: Use std::in_range<>() once we move to C++20 */
  /* FIXME: Ignoring char types for now, use std::in_range<>() to be correct */
  /* Check that val of integral type F ("from type") is in range of integral type T ("to type")
   * e.g.
   * unsigned long long off = 10;
   * // Make sure that the offset, off, can be stored in an int
   * // (offset value is in range of an int)
   * assert(SPIO_Util::int_in_range<int>(off));
   */

  /* Since comparing signed and unsigned integrals results in automatic conversion of signed to
   * unsigned, we explicitly handle -ve values. Also when comparing integrals with different
   * sizes/types we need to consider overflow and underflow
   */

  /* Case 1 : Both "from type", F, and "to type", T, have the same signedness. e.g. Both are "signed int"s */
  template<typename T, typename F>
  constexpr typename std::enable_if<(std::is_signed<T>::value && std::is_signed<F>::value) ||
    (!std::is_signed<T>::value && !std::is_signed<F>::value), bool>::type
    int_in_range(F val)
  {
    static_assert(std::is_integral<T>::value, "Type needs to be an integral type");
    static_assert(std::is_integral<F>::value, "Type needs to be an integral type");

    return( (val <= std::numeric_limits<T>::max()) &&
            (val >= std::numeric_limits<T>::min()) );
  }

  /* Case 2 : Signed "from type", F, and unsigned "to type", T. e.g. F is "signed int" and T is "unsigned long long int" */
  template<typename T, typename F>
  constexpr typename std::enable_if<!std::is_signed<T>::value && std::is_signed<F>::value, bool>::type
    int_in_range(F val)
  {
    static_assert(std::is_integral<T>::value, "Type needs to be an integral type");
    static_assert(std::is_integral<F>::value, "Type needs to be an integral type");

    if(val < 0){
      /* Negative numbers cannot be represented in "unsigned" types */
      return false;
    }

    /* val is >=0  */
    return( (val <= std::numeric_limits<T>::max()) &&
            (val >= std::numeric_limits<T>::min()) );
  }

  /* Case 3 : Unsigned "from type", F, and signed "to type", T. e.g. F is "unsigned long int" and T is "signed int" */
  template<typename T, typename F>
  constexpr typename std::enable_if<std::is_signed<T>::value && !std::is_signed<F>::value, bool>::type
    int_in_range(F val)
  {
    static_assert(std::is_integral<T>::value, "Type needs to be an integral type");
    static_assert(std::is_integral<F>::value, "Type needs to be an integral type");

    static_assert(std::numeric_limits<T>::max() >= 0, "Type (\"to type\") needs to be able to represent non-negative integers (max representable value >= 0)");
    /* If min can be > 0 we need to check "val >= min" accounting for "signed min" when min < 0 */
    static_assert(std::numeric_limits<T>::min() <= 0, "Type (\"to type\") min representable value needs to be <= 0. Types with positive min values are not supported for now.");

    /* val is >=0  */
    return(val <= std::numeric_limits<T>::max());
  }
} // namespace SPIO_Util

#endif // __SPIO_TYPE_UTILS_HPP__
