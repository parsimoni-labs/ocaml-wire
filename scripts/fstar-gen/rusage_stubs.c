#include <caml/alloc.h>
#include <caml/mlvalues.h>

#ifndef _WIN32
#include <sys/resource.h>
#include <unistd.h>
#endif

/* The peak resident memory of the waited-for children, in megabytes: 0 where
   getrusage is missing. ru_maxrss is in bytes on macOS, in kilobytes
   elsewhere. */
value wire_fstar_children_maxrss(value unit)
{
  double mb = 0.0;
  (void)unit;
#ifndef _WIN32
  struct rusage ru;
  if (getrusage(RUSAGE_CHILDREN, &ru) == 0) {
#ifdef __APPLE__
    mb = (double)ru.ru_maxrss / 1048576.0;
#else
    mb = (double)ru.ru_maxrss / 1024.0;
#endif
  }
#endif
  return caml_copy_double(mb);
}

/* The machine's physical memory, in megabytes: 0 where sysconf cannot say. */
value wire_fstar_physical_memory(value unit)
{
  double mb = 0.0;
  (void)unit;
#if !defined(_WIN32) && defined(_SC_PHYS_PAGES) && defined(_SC_PAGESIZE)
  long pages = sysconf(_SC_PHYS_PAGES);
  long size = sysconf(_SC_PAGESIZE);
  if (pages > 0 && size > 0)
    mb = (double)pages * (double)size / 1048576.0;
#endif
  return caml_copy_double(mb);
}

/* The clock ticks of a second, the unit of /proc's CPU times: 0 where
   sysconf cannot say. */
value wire_fstar_clock_ticks(value unit)
{
  long ticks = 0;
  (void)unit;
#if !defined(_WIN32) && defined(_SC_CLK_TCK)
  ticks = sysconf(_SC_CLK_TCK);
  if (ticks < 0)
    ticks = 0;
#endif
  return Val_long(ticks);
}

/* The size of a memory page, in bytes: 0 where sysconf cannot say. */
value wire_fstar_page_size(value unit)
{
  long size = 0;
  (void)unit;
#if !defined(_WIN32) && defined(_SC_PAGESIZE)
  size = sysconf(_SC_PAGESIZE);
  if (size < 0)
    size = 0;
#endif
  return Val_long(size);
}
