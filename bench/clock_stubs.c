/* The monotonic clock of the latency rows, read as Rust's std::time::Instant
   reads it: CLOCK_UPTIME_RAW on macOS, CLOCK_MONOTONIC elsewhere. */

#include <time.h>

#include <caml/mlvalues.h>

#ifdef __APPLE__
#define BENCH_CLOCK CLOCK_UPTIME_RAW
#else
#define BENCH_CLOCK CLOCK_MONOTONIC
#endif

static intnat clock_ns(void)
{
  struct timespec ts;
  clock_gettime(BENCH_CLOCK, &ts);
  return (intnat)ts.tv_sec * 1000000000 + (intnat)ts.tv_nsec;
}

intnat bench_clock_ns(value unit)
{
  (void)unit;
  return clock_ns();
}

value bench_clock_ns_byte(value unit)
{
  (void)unit;
  return Val_long(clock_ns());
}
