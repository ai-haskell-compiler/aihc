/*
 * The CPU time of the process and of its child processes that ended, in
 * nanoseconds. The stage report uses it when the compile has one
 * capability. Then the time does not include the time that the process
 * waits for a processor, for example when other processes use the
 * machine. The child processes are the C compilers that the backend runs.
 *
 * aihc_cpu_time_ns returns 0 when the platform cannot give the time.
 */

#include <stdint.h>

#if defined(_WIN32)

uint64_t aihc_cpu_time_ns(void) { return 0; }

#else

#include <sys/resource.h>

static uint64_t usage_ns(int who) {
  struct rusage usage;
  if (getrusage(who, &usage) != 0) {
    return 0;
  }
  uint64_t user = (uint64_t)usage.ru_utime.tv_sec * 1000000000u +
                  (uint64_t)usage.ru_utime.tv_usec * 1000u;
  uint64_t system = (uint64_t)usage.ru_stime.tv_sec * 1000000000u +
                    (uint64_t)usage.ru_stime.tv_usec * 1000u;
  return user + system;
}

uint64_t aihc_cpu_time_ns(void) {
  return usage_ns(RUSAGE_SELF) + usage_ns(RUSAGE_CHILDREN);
}

#endif
