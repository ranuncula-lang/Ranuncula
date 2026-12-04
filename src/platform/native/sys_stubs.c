/* io.monotonic: 単調な時計 (ナノ秒) */
#include <time.h>
#include <caml/mlvalues.h>
#include <caml/alloc.h>

value rana_monotonic_ns(value unit) {
  struct timespec ts;
  clock_gettime(CLOCK_MONOTONIC, &ts);
  return caml_copy_int64((int64_t)ts.tv_sec * 1000000000LL + ts.tv_nsec);
}
