/* The edge counters and the fork server of a program that `aihc fuzz`
   built. See countFuzzEdge in the Lir lowering and "Fuzz a program" in the
   user guide.

   A unit with edge counters refers to aihc_fuzz_map. Thus the linker takes
   this file only for a program that has such a unit.

   The fuzzer starts the program one time, with these variables:

     AIHC_FUZZ_DIRECTORY   A directory with the files "map" and "input".
     AIHC_FUZZ_TIMEOUT_MS  The CPU time limit of one run.

   After the start of the runtime, and before the first Haskell code, the
   program becomes a server. For each byte on its standard input, it makes
   one child process. The child is the run: it reads "input" as its standard
   input and continues to the Haskell main. The server waits for the child
   and writes the wait status to its standard output, as an int. The counters
   are in the shared file "map", so the fuzzer can read them. The end of the
   standard input stops the server.

   The start of the runtime does not use the input. Thus the server does it
   one time, and the runs do not do it again.

   Each run starts from the same memory. Thus an evaluated constant or a
   changed IORef of one run cannot change the next run.

   Without the variables, the program runs as usual. */

/* setitimer and siginfo need a POSIX feature level under -std=c11 on
   Linux. */
// NOLINTNEXTLINE(bugprone-reserved-identifier)
#define _DEFAULT_SOURCE
// NOLINTNEXTLINE(bugprone-reserved-identifier)
#define _DARWIN_C_SOURCE

#include "aihc_runtime.h"

#include <errno.h>
#include <fcntl.h>
#include <signal.h>
#include <stdint.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <sys/mman.h>
#include <sys/resource.h>
#include <sys/time.h>
#include <sys/wait.h>
#include <unistd.h>

/* The largest page size of the host. A mapping can replace the counters only
   when they start at a page. */
#if defined(__APPLE__)
#define AIHC_FUZZ_PAGE_BYTES 16384
#else
#define AIHC_FUZZ_PAGE_BYTES 65536
#endif

_Alignas(AIHC_FUZZ_PAGE_BYTES) uint8_t aihc_fuzz_map[AIHC_FUZZ_MAP_BYTES];
uint64_t aihc_fuzz_previous;

/* A program that waits uses no CPU time. Its limit is this number of CPU
   time limits, in elapsed time. */
#define AIHC_FUZZ_WAIT_FACTOR 10

static _Noreturn void aihc_fuzz_fail(const char *message) {
  fprintf(stderr, "aihc fuzz server: %s: %s\n", message, strerror(errno));
  _exit(1);
}

/* Read or write all bytes. The result is 0 at the end of the input. */
static int aihc_fuzz_read(int descriptor, void *buffer, size_t size) {
  for (size_t done = 0; done < size;) {
    ssize_t count = read(descriptor, (char *)buffer + done, size - done);
    if (count == 0) {
      return 0;
    }
    if (count < 0) {
      if (errno == EINTR) {
        continue;
      }
      aihc_fuzz_fail("cannot read a request");
    }
    done += (size_t)count;
  }
  return 1;
}

static void aihc_fuzz_write(int descriptor, const void *buffer, size_t size) {
  for (size_t done = 0; done < size;) {
    ssize_t count = write(descriptor, (const char *)buffer + done, size - done);
    if (count < 0) {
      if (errno == EINTR) {
        continue;
      }
      aihc_fuzz_fail("cannot write a status");
    }
    done += (size_t)count;
  }
}

static int aihc_fuzz_open(const char *directory, const char *name, int flags) {
  size_t size = strlen(directory) + strlen(name) + 2;
  char *path = malloc(size);
  if (path == NULL) {
    aihc_fuzz_fail("out of memory");
  }
  snprintf(path, size, "%s/%s", directory, name);
  int descriptor = open(path, flags | O_CLOEXEC);
  if (descriptor < 0) {
    aihc_fuzz_fail("cannot open a file of the fuzzer");
  }
  free(path);
  return descriptor;
}

static struct itimerval aihc_fuzz_time(uint64_t milliseconds) {
  struct itimerval time = {
      .it_value = {.tv_sec = (time_t)(milliseconds / 1000),
                   .tv_usec = (suseconds_t)(milliseconds % 1000 * 1000)}};
  return time;
}

/* Stop the process with the signal after the time. */
static void aihc_fuzz_limit(int timer, int number, uint64_t milliseconds) {
  sigset_t signals;
  sigemptyset(&signals);
  sigaddset(&signals, number);
  signal(number, SIG_DFL);
  sigprocmask(SIG_UNBLOCK, &signals, NULL);
  struct itimerval limit = aihc_fuzz_time(milliseconds);
  if (setitimer(timer, &limit, NULL) != 0) {
    aihc_fuzz_fail("cannot set the time limit");
  }
}

/* The child of the server: it has the input as its standard input and no
   standard output. */
static void aihc_fuzz_child(int input, int output, uint64_t milliseconds) {
  if (lseek(input, 0, SEEK_SET) != 0 || dup2(input, STDIN_FILENO) < 0 ||
      dup2(output, STDOUT_FILENO) < 0) {
    aihc_fuzz_fail("cannot set the standard streams of a run");
  }
  aihc_fuzz_limit(ITIMER_PROF, SIGPROF, milliseconds);
  aihc_fuzz_limit(ITIMER_REAL, SIGALRM, milliseconds * AIHC_FUZZ_WAIT_FACTOR);
}

/* The current run, and a mark that the server stopped it. */
static volatile sig_atomic_t aihc_fuzz_run;
static volatile sig_atomic_t aihc_fuzz_stopped;

static void aihc_fuzz_stop_run(int number) {
  (void)number;
  aihc_fuzz_stopped = 1;
  kill((pid_t)aihc_fuzz_run, SIGKILL);
}

/* Wait for the run and give its wait status. A program can ignore the two
   signals of its time limits. Thus the server stops a run that continues
   after them. The status is then the status of a run that SIGALRM stopped. */
static int aihc_fuzz_wait(pid_t child, uint64_t milliseconds) {
  struct sigaction action = {.sa_handler = aihc_fuzz_stop_run};
  sigemptyset(&action.sa_mask);
  aihc_fuzz_run = (sig_atomic_t)child;
  aihc_fuzz_stopped = 0;
  if (sigaction(SIGALRM, &action, NULL) != 0) {
    aihc_fuzz_fail("cannot set the time limit");
  }
  struct itimerval limit = aihc_fuzz_time(milliseconds);
  struct itimerval none = {{0, 0}, {0, 0}};
  int status = 0;
  int timer = setitimer(ITIMER_REAL, &limit, NULL);
  while (timer == 0 && waitpid(child, &status, 0) < 0) {
    if (errno != EINTR) {
      aihc_fuzz_fail("cannot wait for a run");
    }
  }
  if (timer != 0 || setitimer(ITIMER_REAL, &none, NULL) != 0) {
    aihc_fuzz_fail("cannot set the time limit");
  }
  return aihc_fuzz_stopped ? SIGALRM : status;
}

/* The state of the server between its two steps. */
static uint64_t aihc_fuzz_milliseconds;
static int aihc_fuzz_input;
static int aihc_fuzz_output;
static int aihc_fuzz_requests;
static int aihc_fuzz_replies;

/* The second step. The runtime calls it at the end of its start. Then the
   process has only one thread, so a fork copies all of the program. The
   function returns only in a run. */
static void aihc_fuzz_serve(void) {
  /* The first reply tells the fuzzer that the program has a server. */
  int status = AIHC_FUZZ_HELLO;
  aihc_fuzz_write(aihc_fuzz_replies, &status, sizeof(status));
  char request;
  while (aihc_fuzz_read(aihc_fuzz_requests, &request, sizeof(request))) {
    pid_t child = fork();
    if (child < 0) {
      aihc_fuzz_fail("cannot make a process for a run");
    }
    if (child == 0) {
      close(aihc_fuzz_requests);
      close(aihc_fuzz_replies);
      aihc_fuzz_child(aihc_fuzz_input, aihc_fuzz_output,
                      aihc_fuzz_milliseconds);
      return;
    }
    status = aihc_fuzz_wait(child, aihc_fuzz_milliseconds *
                                       (AIHC_FUZZ_WAIT_FACTOR + 1));
    aihc_fuzz_write(aihc_fuzz_replies, &status, sizeof(status));
  }
  _exit(0);
}

/* The first step, before main. It reads and removes the variables, because
   the start of the runtime copies the environment for the program. */
__attribute__((constructor)) static void aihc_fuzz_prepare(void) {
  const char *directory = getenv("AIHC_FUZZ_DIRECTORY");
  const char *limit = getenv("AIHC_FUZZ_TIMEOUT_MS");
  if (directory == NULL || limit == NULL) {
    return;
  }
  aihc_fuzz_milliseconds = strtoull(limit, NULL, 10);
  int map = aihc_fuzz_open(directory, "map", O_RDWR);
  aihc_fuzz_input = aihc_fuzz_open(directory, "input", O_RDONLY);
  aihc_fuzz_output = open("/dev/null", O_WRONLY | O_CLOEXEC);
  /* The program must not see the variables of the server. */
  unsetenv("AIHC_FUZZ_DIRECTORY");
  unsetenv("AIHC_FUZZ_TIMEOUT_MS");
  /* The runs get their own standard streams, so the server moves its
     streams to descriptors that a run closes. */
  aihc_fuzz_requests = fcntl(STDIN_FILENO, F_DUPFD_CLOEXEC, 3);
  aihc_fuzz_replies = fcntl(STDOUT_FILENO, F_DUPFD_CLOEXEC, 3);
  if (aihc_fuzz_output < 0 || aihc_fuzz_requests < 0 || aihc_fuzz_replies < 0) {
    aihc_fuzz_fail("cannot open the streams of the server");
  }
  if (mmap(aihc_fuzz_map, sizeof(aihc_fuzz_map), PROT_READ | PROT_WRITE,
           MAP_SHARED | MAP_FIXED, map, 0) == MAP_FAILED) {
    aihc_fuzz_fail("cannot map the counters");
  }
  close(map);
  struct rlimit core = {0, 0};
  (void)setrlimit(RLIMIT_CORE, &core);
  aihc_program_start_hook = aihc_fuzz_serve;
}
