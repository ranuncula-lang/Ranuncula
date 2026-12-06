/* io.monotonic: monotonic clock (nanoseconds) */
#include <time.h>
#include <caml/mlvalues.h>
#include <caml/alloc.h>

value rana_monotonic_ns(value unit) {
  struct timespec ts;
  clock_gettime(CLOCK_MONOTONIC, &ts);
  return caml_copy_int64((int64_t)ts.tv_sec * 1000000000LL + ts.tv_nsec);
}

/* io.run (0.26, D-2): turn the signal numbers OCaml's Unix returns (fixed negative values) into OS signal numbers */
extern int caml_convert_signal_number(int);
value rana_os_signal_number(value s) {
  return Val_int(caml_convert_signal_number(Int_val(s)));
}
