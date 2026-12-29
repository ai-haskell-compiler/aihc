#if defined(__linux__) && !defined(_GNU_SOURCE)
// NOLINTNEXTLINE(bugprone-reserved-identifier)
#define _GNU_SOURCE
#endif

/* clock_gettime and CLOCK_MONOTONIC need a POSIX feature level under
   -std=c11 on glibc. The name is reserved by design: it is the macro the
   standard defines for this purpose. */
// NOLINTNEXTLINE(bugprone-reserved-identifier)
#define _POSIX_C_SOURCE 200809L
/* MAP_ANONYMOUS is not in POSIX. glibc and Darwin hide it when
   _POSIX_C_SOURCE is set unless these macros ask for the native set as
   well. */
// NOLINTNEXTLINE(bugprone-reserved-identifier)
#define _DEFAULT_SOURCE
// NOLINTNEXTLINE(bugprone-reserved-identifier)
#define _DARWIN_C_SOURCE

#include "aihc_runtime_internal.h"

#include <errno.h>
#include <fcntl.h>
#include <inttypes.h>
#include <limits.h>
#include <poll.h>
#include <pthread.h>
#include <signal.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <sys/mman.h>
#include <sys/stat.h>
#include <time.h>
#include <unistd.h>

#if defined(__APPLE__)
#include <mach-o/dyld.h>
#include <mach/mach.h>
#include <mach/vm_prot.h>
#elif defined(__linux__)
#include <link.h>
#endif

extern char **environ;

static AihcIoHandle aihc_standard_input = {.backend_token = 0,
                                           .capabilities = AIHC_IO_READABLE};
static AihcIoHandle aihc_standard_output = {.backend_token = 1,
                                            .capabilities = AIHC_IO_WRITABLE};
static AihcIoHandle aihc_standard_error = {.backend_token = 2,
                                           .capabilities = AIHC_IO_WRITABLE};

_Noreturn void aihc_host_fail(const char *message) {
  fprintf(stderr, "aihc runtime: %s\n", message);
  abort();
}

_Noreturn void aihc_exit_process(int64_t status) {
  aihc_runtime_statistics_report();
  exit((int)status);
}

#if defined(__APPLE__) || defined(__linux__)
static int aihc_image_range_contains(uintptr_t start, uint64_t length,
                                     uintptr_t address, size_t size) {
  return address >= start && address - start < length &&
         size <= length - (address - start);
}

#endif

#if defined(__APPLE__)
int aihc_host_image_contains(const void *anchor, uintptr_t address,
                             size_t size) {
  const struct mach_header *header = _dyld_get_image_header(0);
  if (header == NULL || header->magic != MH_MAGIC_64) {
    return 0;
  }
  intptr_t slide = _dyld_get_image_vmaddr_slide(0);
  const uint8_t *commands =
      (const uint8_t *)header + sizeof(struct mach_header_64);
  int found_anchor = 0;
  int found_address = 0;
  for (uint32_t index = 0; index < header->ncmds; ++index) {
    const struct load_command *command = (const struct load_command *)commands;
    if (command->cmd == LC_SEGMENT_64) {
      const struct segment_command_64 *segment =
          (const struct segment_command_64 *)command;
      uintptr_t start = (uintptr_t)segment->vmaddr + (uintptr_t)slide;
      if ((segment->initprot & VM_PROT_READ) != 0) {
        found_anchor |= aihc_image_range_contains(start, segment->vmsize,
                                                  (uintptr_t)anchor, 1);
        found_address |=
            aihc_image_range_contains(start, segment->vmsize, address, size);
      }
    }
    commands += command->cmdsize;
  }
  return found_anchor && found_address;
}

size_t aihc_host_image_ranges(uintptr_t *starts, uintptr_t *ends,
                              size_t capacity) {
  const struct mach_header *header = _dyld_get_image_header(0);
  if (header == NULL || header->magic != MH_MAGIC_64) {
    return 0;
  }
  intptr_t slide = _dyld_get_image_vmaddr_slide(0);
  const uint8_t *commands =
      (const uint8_t *)header + sizeof(struct mach_header_64);
  size_t count = 0;
  for (uint32_t index = 0; index < header->ncmds && count < capacity; ++index) {
    const struct load_command *command = (const struct load_command *)commands;
    if (command->cmd == LC_SEGMENT_64) {
      const struct segment_command_64 *segment =
          (const struct segment_command_64 *)command;
      if ((segment->initprot & VM_PROT_READ) != 0 && segment->vmsize != 0) {
        starts[count] = (uintptr_t)segment->vmaddr + (uintptr_t)slide;
        ends[count] = starts[count] + (uintptr_t)segment->vmsize;
        ++count;
      }
    }
    commands += command->cmdsize;
  }
  return count;
}
#elif defined(__linux__)
typedef struct {
  uintptr_t anchor;
  uintptr_t address;
  size_t size;
  int found;
} AihcImageProbe;

static int aihc_image_probe(struct dl_phdr_info *image, size_t info_size,
                            void *context) {
  (void)info_size;
  AihcImageProbe *probe = context;
  int found_anchor = 0;
  int found_address = 0;
  for (size_t index = 0; index < image->dlpi_phnum; ++index) {
    const ElfW(Phdr) *segment = &image->dlpi_phdr[index];
    if (segment->p_type == PT_LOAD && (segment->p_flags & PF_R) != 0) {
      uintptr_t start = image->dlpi_addr + segment->p_vaddr;
      found_anchor |=
          aihc_image_range_contains(start, segment->p_memsz, probe->anchor, 1);
      found_address |= aihc_image_range_contains(start, segment->p_memsz,
                                                 probe->address, probe->size);
    }
  }
  if (found_anchor) {
    probe->found = found_address;
  }
  return found_anchor;
}

int aihc_host_image_contains(const void *anchor, uintptr_t address,
                             size_t size) {
  AihcImageProbe probe = {
      .anchor = (uintptr_t)anchor, .address = address, .size = size};
  dl_iterate_phdr(aihc_image_probe, &probe);
  return probe.found;
}

typedef struct {
  uintptr_t *starts;
  uintptr_t *ends;
  size_t capacity;
  size_t count;
} AihcImageRanges;

/* The first object that dl_iterate_phdr gives is the program. */
static int aihc_image_ranges_probe(struct dl_phdr_info *image, size_t info_size,
                                   void *context) {
  (void)info_size;
  AihcImageRanges *ranges = context;
  for (size_t index = 0;
       index < image->dlpi_phnum && ranges->count < ranges->capacity; ++index) {
    const ElfW(Phdr) *segment = &image->dlpi_phdr[index];
    if (segment->p_type == PT_LOAD && (segment->p_flags & PF_R) != 0 &&
        segment->p_memsz != 0) {
      uintptr_t start = image->dlpi_addr + segment->p_vaddr;
      ranges->starts[ranges->count] = start;
      ranges->ends[ranges->count] = start + segment->p_memsz;
      ++ranges->count;
    }
  }
  return 1;
}

size_t aihc_host_image_ranges(uintptr_t *starts, uintptr_t *ends,
                              size_t capacity) {
  AihcImageRanges ranges = {
      .starts = starts, .ends = ends, .capacity = capacity, .count = 0};
  dl_iterate_phdr(aihc_image_ranges_probe, &ranges);
  return ranges.count;
}
#else
int aihc_host_image_contains(const void *anchor, uintptr_t address,
                             size_t size) {
  (void)anchor;
  (void)address;
  (void)size;
  return 0;
}

size_t aihc_host_image_ranges(uintptr_t *starts, uintptr_t *ends,
                              size_t capacity) {
  (void)starts;
  (void)ends;
  (void)capacity;
  return 0;
}
#endif

/* Workers. See "Workers" in docs/multi-threaded-rts-design.md. */
/* The wake-up descriptors: one pipe for each capability. The idle wait
   polls the read end, and a write to the write end ends the wait. */
static int (*aihc_wake_pipes)[2];
static uint64_t aihc_wake_pipe_count;

static void aihc_posix_check(int result, const char *message) {
  if (result != 0) {
    aihc_fail(message);
  }
}

void *aihc_host_lock_new(void) {
  pthread_mutex_t *lock = malloc(sizeof(*lock));
  if (lock == NULL) {
    aihc_fail("out of memory");
  }
  aihc_posix_check(pthread_mutex_init(lock, NULL), "cannot make a lock");
  return lock;
}

void aihc_host_lock_acquire(void *lock) {
  aihc_posix_check(pthread_mutex_lock(lock), "lock failed");
}

void aihc_host_lock_release(void *lock) {
  aihc_posix_check(pthread_mutex_unlock(lock), "unlock failed");
}

void *aihc_host_recursive_lock_new(void) {
  pthread_mutex_t *lock = malloc(sizeof(*lock));
  pthread_mutexattr_t attributes;
  if (lock == NULL) {
    aihc_fail("out of memory");
  }
  aihc_posix_check(pthread_mutexattr_init(&attributes), "cannot make a lock");
  aihc_posix_check(
      pthread_mutexattr_settype(&attributes, PTHREAD_MUTEX_RECURSIVE),
      "cannot make a lock");
  aihc_posix_check(pthread_mutex_init(lock, &attributes), "cannot make a lock");
  aihc_posix_check(pthread_mutexattr_destroy(&attributes),
                   "cannot make a lock");
  return lock;
}

void *aihc_host_condition_new(void) {
  pthread_cond_t *condition = malloc(sizeof(*condition));
  if (condition == NULL) {
    aihc_fail("out of memory");
  }
  aihc_posix_check(pthread_cond_init(condition, NULL),
                   "cannot make a condition");
  return condition;
}

void aihc_host_condition_wait(void *condition, void *lock) {
  aihc_posix_check(pthread_cond_wait(condition, lock), "wait failed");
}

void aihc_host_condition_broadcast(void *condition) {
  aihc_posix_check(pthread_cond_broadcast(condition), "signal failed");
}

void aihc_host_wake(AihcCapability *capability) {
  if (capability->index >= aihc_wake_pipe_count) {
    aihc_fail("capability has no wake-up descriptor");
  }
  /* A full pipe already ends the wait, so a failed write is harmless. */
  char byte = 0;
  (void)!write(aihc_wake_pipes[capability->index][1], &byte, 1);
}

/* Read every byte of the wake-up descriptor of a capability. */
static void aihc_posix_drain_wake(const AihcCapability *capability) {
  char bytes[64];
  while (read(aihc_wake_pipes[capability->index][0], bytes, sizeof(bytes)) >
         0) {
  }
}

static void *aihc_worker_main(void *argument) {
  aihc_cost_profile_thread(argument);
  aihc_worker_run(argument);
}

/* A worker runs Haskell code, which can use as much C stack as the main
   thread. */
#define AIHC_WORKER_STACK_BYTES ((size_t)8 << 20)

/* Make one wake-up descriptor for each capability. */
static void aihc_posix_make_wake_pipes(uint64_t count) {
  int (*pipes)[2] = calloc(count, sizeof(*pipes));
  if (pipes == NULL) {
    aihc_fail("out of memory");
  }
  for (uint64_t index = 0; index < count; ++index) {
    if (pipe(pipes[index]) != 0) {
      aihc_fail("cannot make a wake-up descriptor");
    }
    for (int end = 0; end < 2; ++end) {
      int descriptor = pipes[index][end];
      if (fcntl(descriptor, F_SETFL, fcntl(descriptor, F_GETFL) | O_NONBLOCK) !=
              0 ||
          fcntl(descriptor, F_SETFD, FD_CLOEXEC) != 0) {
        aihc_fail("cannot set up a wake-up descriptor");
      }
    }
  }
  aihc_wake_pipes = pipes;
  aihc_wake_pipe_count = count;
}

int aihc_host_wake_prepare(AihcMachine *machine) {
  if (aihc_wake_pipe_count == 0) {
    aihc_posix_make_wake_pipes(machine->capability_count);
  }
  return 1;
}

static void *aihc_handover_worker_main(void *argument) {
  aihc_cost_profile_thread(argument);
  aihc_handover_worker_run(argument);
}

int aihc_host_handover_worker_start(AihcCapability *capability) {
  pthread_attr_t attributes;
  aihc_posix_check(pthread_attr_init(&attributes), "worker setup failed");
  aihc_posix_check(
      pthread_attr_setdetachstate(&attributes, PTHREAD_CREATE_DETACHED),
      "worker setup failed");
  aihc_posix_check(
      pthread_attr_setstacksize(&attributes, AIHC_WORKER_STACK_BYTES),
      "worker setup failed");
  pthread_t thread;
  aihc_posix_check(pthread_create(&thread, &attributes,
                                  aihc_handover_worker_main, capability),
                   "cannot start a worker");
  aihc_posix_check(pthread_attr_destroy(&attributes), "worker setup failed");
  return 1;
}

static void *aihc_bound_worker_main(void *argument) {
  AihcCapability *capability = aihc_bound_worker_wait(argument);
  if (capability == NULL) {
    aihc_host_thread_exit();
  }
  aihc_cost_profile_thread(capability);
  aihc_bound_worker_run(capability);
}

int aihc_host_bound_worker_start(AihcBoundTask *task) {
  pthread_attr_t attributes;
  aihc_posix_check(pthread_attr_init(&attributes), "worker setup failed");
  aihc_posix_check(
      pthread_attr_setdetachstate(&attributes, PTHREAD_CREATE_DETACHED),
      "worker setup failed");
  aihc_posix_check(
      pthread_attr_setstacksize(&attributes, AIHC_WORKER_STACK_BYTES),
      "worker setup failed");
  pthread_t thread;
  aihc_posix_check(
      pthread_create(&thread, &attributes, aihc_bound_worker_main, task),
      "cannot start a bound thread");
  aihc_posix_check(pthread_attr_destroy(&attributes), "worker setup failed");
  return 1;
}

/* rtsSupportsBoundThreads of base. */
int64_t aihc_rts_supports_bound_threads(void) { return 1; }

_Noreturn void aihc_host_thread_exit(void) { pthread_exit(NULL); }

void aihc_host_workers_start(AihcCapability *capability) {
  AihcMachine *machine = capability->machine;
  uint64_t count = machine->capability_count;
  if (aihc_wake_pipe_count == 0) {
    aihc_posix_make_wake_pipes(count);
  }
  for (uint64_t index = 0; index < count; ++index) {
    machine->capabilities[index]->inbox_lock = aihc_host_lock_new();
  }
  pthread_attr_t attributes;
  aihc_posix_check(pthread_attr_init(&attributes), "worker setup failed");
  aihc_posix_check(
      pthread_attr_setdetachstate(&attributes, PTHREAD_CREATE_DETACHED),
      "worker setup failed");
  aihc_posix_check(
      pthread_attr_setstacksize(&attributes, AIHC_WORKER_STACK_BYTES),
      "worker setup failed");
  for (uint64_t index = 1; index < count; ++index) {
    pthread_t thread;
    aihc_posix_check(pthread_create(&thread, &attributes, aihc_worker_main,
                                    machine->capabilities[index]),
                     "cannot start a worker");
  }
  aihc_posix_check(pthread_attr_destroy(&attributes), "worker setup failed");
}

/* The interval of the ticker. See "Context switches" in
   docs/multi-threaded-rts-design.md. */
#define AIHC_TICK_NS ((uint64_t)20000000)

static void *aihc_ticker_main(void *argument) {
  AihcMachine *machine = argument;
  for (;;) {
    aihc_host_sleep_ns(AIHC_TICK_NS);
    aihc_machine_tick(machine);
  }
  return NULL;
}

void aihc_host_ticker_start(AihcMachine *machine) {
  pthread_attr_t attributes;
  aihc_posix_check(pthread_attr_init(&attributes), "ticker setup failed");
  aihc_posix_check(
      pthread_attr_setdetachstate(&attributes, PTHREAD_CREATE_DETACHED),
      "ticker setup failed");
  pthread_t thread;
  aihc_posix_check(
      pthread_create(&thread, &attributes, aihc_ticker_main, machine),
      "cannot start the ticker");
  aihc_posix_check(pthread_attr_destroy(&attributes), "ticker setup failed");
}

static void *aihc_marker_thread_main(void *argument) {
  aihc_gc_marker_main(argument);
  return NULL;
}

void aihc_host_marker_start(AihcMachine *machine) {
  pthread_attr_t attributes;
  aihc_posix_check(pthread_attr_init(&attributes), "marker setup failed");
  aihc_posix_check(
      pthread_attr_setdetachstate(&attributes, PTHREAD_CREATE_DETACHED),
      "marker setup failed");
  aihc_posix_check(
      pthread_attr_setstacksize(&attributes, AIHC_WORKER_STACK_BYTES),
      "marker setup failed");
  pthread_t thread;
  aihc_posix_check(
      pthread_create(&thread, &attributes, aihc_marker_thread_main, machine),
      "cannot start the marker thread");
  aihc_posix_check(pthread_attr_destroy(&attributes), "marker setup failed");
}

void aihc_program_environment_initialize(void) {
  aihc_environment_initialize(environ);
}

/* The alignment of a large heap mapping. Linux gives a transparent huge
   page only to a range that has the alignment and the size of a huge page:
   2 MiB on AMD64 and on ARM64 with 4 KiB pages. Then one page fault
   supplies 2 MiB of a new mapping, and not 4 KiB, so a heap that grows
   takes much less time in the kernel. Other hosts have no such pages, so
   they keep the region alignment. */
#if defined(__linux__) && defined(MADV_HUGEPAGE)
#define AIHC_HOST_HUGE_PAGE_BYTES ((size_t)2 << 20)
_Static_assert(AIHC_HOST_HUGE_PAGE_BYTES % AIHC_REGION_BYTES == 0,
               "a huge page holds a whole number of regions");
#endif

/* Each run of regions is one private anonymous mapping. The mapping takes
   the bytes of one alignment more, so an aligned address falls inside it,
   and the slack on both sides goes back at once. A run of the size of a
   huge page or more has the alignment of a huge page, and the runtime asks
   the kernel for huge pages there. The usual system policy gives huge
   pages only on request. A refusal changes nothing: the mapping then has
   small pages. */
uint8_t *aihc_host_map_regions(size_t count) {
  if (count > (SIZE_MAX >> AIHC_REGION_SHIFT) - 1) {
    return NULL;
  }
  size_t bytes = count << AIHC_REGION_SHIFT;
  size_t alignment = AIHC_REGION_BYTES;
#if defined(AIHC_HOST_HUGE_PAGE_BYTES)
  if (bytes >= AIHC_HOST_HUGE_PAGE_BYTES) {
    alignment = AIHC_HOST_HUGE_PAGE_BYTES;
  }
#endif
  if (bytes > SIZE_MAX - alignment) {
    return NULL;
  }
  void *mapping = mmap(NULL, bytes + alignment, PROT_READ | PROT_WRITE,
                       MAP_PRIVATE | MAP_ANONYMOUS, -1, 0);
  if (mapping == MAP_FAILED) {
    return NULL;
  }
  uintptr_t start = (uintptr_t)mapping;
  uintptr_t aligned = (start + alignment - 1) & ~(uintptr_t)(alignment - 1);
  size_t head = (size_t)(aligned - start);
  if (head != 0 && munmap(mapping, head) != 0) {
    aihc_fail("cannot trim a heap mapping");
  }
  size_t tail = alignment - head;
  if (tail != 0 && munmap((uint8_t *)aligned + bytes, tail) != 0) {
    aihc_fail("cannot trim a heap mapping");
  }
#if defined(AIHC_HOST_HUGE_PAGE_BYTES)
  if (alignment == AIHC_HOST_HUGE_PAGE_BYTES) {
    (void)madvise((void *)aligned, bytes, MADV_HUGEPAGE);
  }
#endif
  return (uint8_t *)aligned;
}

void aihc_host_discard_regions(void *base, size_t count) {
#if defined(__APPLE__)
  /* On macOS, MADV_DONTNEED keeps the pages. MADV_FREE_REUSABLE gives them
     back and removes them from the resident count at once, as the system
     allocator does. */
  (void)madvise(base, count << AIHC_REGION_SHIFT, MADV_FREE_REUSABLE);
#else
  (void)madvise(base, count << AIHC_REGION_SHIFT, MADV_DONTNEED);
#endif
}

int aihc_host_unmap_regions(void *base, size_t count) {
  if (munmap(base, count << AIHC_REGION_SHIFT) != 0) {
    aihc_fail("cannot unmap heap regions");
  }
  return 0;
}

/* The kernel of Darwin keeps the resident bytes and their maximum. Linux
   gives the resident pages in /proc/self/statm and the maximum in
   kilobytes as VmHWM in /proc/self/status. The statistics read these only
   when they write a report or a line of the memory log. */
#if defined(__APPLE__)
static int aihc_host_task_info(mach_task_basic_info_data_t *info) {
  mach_msg_type_number_t count = MACH_TASK_BASIC_INFO_COUNT;
  return task_info(mach_task_self(), MACH_TASK_BASIC_INFO, (task_info_t)info,
                   &count) == KERN_SUCCESS;
}

uint64_t aihc_host_resident_bytes(void) {
  mach_task_basic_info_data_t info;
  return aihc_host_task_info(&info) ? (uint64_t)info.resident_size : 0;
}

uint64_t aihc_host_resident_max_bytes(void) {
  mach_task_basic_info_data_t info;
  return aihc_host_task_info(&info) ? (uint64_t)info.resident_size_max : 0;
}
#elif defined(__linux__)
uint64_t aihc_host_resident_bytes(void) {
  FILE *file = fopen("/proc/self/statm", "r");
  if (file == NULL) {
    return 0;
  }
  unsigned long long size = 0;
  unsigned long long resident = 0;
  int read = fscanf(file, "%llu %llu", &size, &resident);
  (void)fclose(file);
  long page = sysconf(_SC_PAGESIZE);
  return read == 2 && page > 0 ? (uint64_t)resident * (uint64_t)page : 0;
}

uint64_t aihc_host_resident_max_bytes(void) {
  FILE *file = fopen("/proc/self/status", "r");
  if (file == NULL) {
    return 0;
  }
  char line[256];
  uint64_t bytes = 0;
  while (fgets(line, sizeof(line), file) != NULL) {
    unsigned long long kilobytes = 0;
    if (sscanf(line, "VmHWM: %llu kB", &kilobytes) == 1) {
      bytes = (uint64_t)kilobytes * 1024U;
      break;
    }
  }
  (void)fclose(file);
  return bytes;
}
#else
uint64_t aihc_host_resident_bytes(void) { return 0; }
uint64_t aihc_host_resident_max_bytes(void) { return 0; }
#endif

#if defined(__linux__)
/* Read the start of a file into the buffer as a string. The result is the
   number of bytes, or zero when the file cannot be read. The collector
   calls this, thus it uses no stream and allocates nothing. */
static size_t aihc_host_read_text(const char *path, char *buffer,
                                  size_t capacity) {
  int descriptor;
  do {
    descriptor = open(path, O_RDONLY | O_CLOEXEC);
  } while (descriptor == -1 && errno == EINTR);
  if (descriptor == -1) {
    return 0;
  }
  size_t length = 0;
  while (length + 1 < capacity) {
    ssize_t count = read(descriptor, buffer + length, capacity - 1 - length);
    if (count == -1 && errno == EINTR) {
      continue;
    }
    if (count <= 0) {
      break;
    }
    length += (size_t)count;
  }
  (void)close(descriptor);
  buffer[length] = 0;
  return length;
}

/* /proc/self/statm gives the pages of the program, the resident pages, and
   the resident pages of files and shared memory. The kernel can drop the
   pages of a file, thus they are not a part of the private bytes. */
uint64_t aihc_host_private_bytes(void) {
  char text[128];
  if (aihc_host_read_text("/proc/self/statm", text, sizeof(text)) == 0) {
    return 0;
  }
  char *cursor = text;
  unsigned long long fields[3] = {0, 0, 0};
  for (int index = 0; index < 3; ++index) {
    char *end = cursor;
    fields[index] = strtoull(cursor, &end, 10);
    if (end == cursor) {
      return 0;
    }
    cursor = end;
  }
  long page = sysconf(_SC_PAGESIZE);
  if (page <= 0 || fields[1] < fields[2]) {
    return 0;
  }
  return (uint64_t)(fields[1] - fields[2]) * (uint64_t)page;
}

/* The limit that one control group file gives, or zero for no limit. The
   file has one decimal number, or the word max. Version 1 gives a number
   near the largest signed value for no limit. */
static uint64_t aihc_host_group_limit(const char *path) {
  char text[64];
  if (aihc_host_read_text(path, text, sizeof(text)) == 0) {
    return 0;
  }
  char *end = text;
  unsigned long long limit = strtoull(text, &end, 10);
  if (end == text || limit >= (UINT64_C(1) << 60)) {
    return 0;
  }
  return (uint64_t)limit;
}

/* The least limit of a control group and of the groups above it. The
   path is the mount of the memory controller, then the group of the
   process, then the name of the limit file. */
static uint64_t aihc_host_group_tree_limit(const char *mount, char *group,
                                           const char *file) {
  uint64_t least = 0;
  for (;;) {
    char path[1024];
    int length = snprintf(path, sizeof(path), "%s%s/%s", mount, group, file);
    if (length > 0 && (size_t)length < sizeof(path)) {
      uint64_t limit = aihc_host_group_limit(path);
      if (limit != 0 && (least == 0 || limit < least)) {
        least = limit;
      }
    }
    char *slash = strrchr(group, '/');
    if (slash == NULL) {
      return least;
    }
    *slash = 0;
  }
}

/* The memory limit of the control group of the process. Each line of
   /proc/self/cgroup is "id:controllers:group". Version 2 has one line with
   no controllers. Version 1 has one line whose controllers include
   memory. */
uint64_t aihc_host_memory_limit_bytes(void) {
  char text[4096];
  if (aihc_host_read_text("/proc/self/cgroup", text, sizeof(text)) == 0) {
    return 0;
  }
  uint64_t least = 0;
  char *line = text;
  while (line != NULL && *line != 0) {
    char *next = strchr(line, '\n');
    if (next != NULL) {
      *next = 0;
      ++next;
    }
    char *controllers = strchr(line, ':');
    char *group = controllers == NULL ? NULL : strchr(controllers + 1, ':');
    if (group != NULL) {
      *group = 0;
      ++group;
      ++controllers;
      uint64_t limit = 0;
      if (*controllers == 0) {
        limit =
            aihc_host_group_tree_limit("/sys/fs/cgroup", group, "memory.max");
      } else {
        /* The controllers are a list with commas. */
        for (char *name = controllers; name != NULL;) {
          char *comma = strchr(name, ',');
          size_t size = comma == NULL ? strlen(name) : (size_t)(comma - name);
          if (size == 6 && memcmp(name, "memory", 6) == 0) {
            limit = aihc_host_group_tree_limit("/sys/fs/cgroup/memory", group,
                                               "memory.limit_in_bytes");
          }
          name = comma == NULL ? NULL : comma + 1;
        }
      }
      if (limit != 0 && (least == 0 || limit < least)) {
        least = limit;
      }
    }
    line = next;
  }
  return least;
}
#else
/* The other hosts give no private bytes apart from the resident bytes, and
   no memory limit of the process. */
uint64_t aihc_host_private_bytes(void) { return aihc_host_resident_bytes(); }
uint64_t aihc_host_memory_limit_bytes(void) { return 0; }
#endif

uint64_t aihc_host_monotonic_ns(void) {
  struct timespec now;
  if (clock_gettime(CLOCK_MONOTONIC, &now) != 0) {
    aihc_fail("monotonic clock is unavailable");
  }
  return (uint64_t)now.tv_sec * UINT64_C(1000000000) + (uint64_t)now.tv_nsec;
}

int64_t aihc_host_processor_count(void) {
  long count = sysconf(_SC_NPROCESSORS_ONLN);
  return count < 1 ? 1 : (int64_t)count;
}

int aihc_host_write_file(const char *path, const void *bytes, size_t length) {
  int descriptor;
  do {
    descriptor = open(path, O_WRONLY | O_CREAT | O_TRUNC, 0666);
  } while (descriptor == -1 && errno == EINTR);
  if (descriptor == -1) {
    return errno;
  }
  const uint8_t *cursor = bytes;
  size_t remaining = length;
  while (remaining != 0) {
    ssize_t written = write(descriptor, cursor, remaining);
    if (written < 0) {
      if (errno == EINTR) {
        continue;
      }
      int error = errno;
      close(descriptor);
      return error;
    }
    cursor += written;
    remaining -= (size_t)written;
  }
  if (close(descriptor) == -1) {
    return errno;
  }
  return 0;
}

void *aihc_io_stdin(void) { return &aihc_standard_input; }

void *aihc_io_stdout(void) { return &aihc_standard_output; }

void *aihc_io_stderr(void) { return &aihc_standard_error; }

/* The capabilities an open mode asks for, or zero when the mode is not one
   of the four an open request numbers. */
static uint32_t aihc_posix_capabilities(int64_t mode) {
  switch (mode) {
  case 0:
    return AIHC_IO_READABLE;
  case 1:
  case 2:
    return AIHC_IO_WRITABLE;
  case 3:
    return AIHC_IO_READABLE | AIHC_IO_WRITABLE;
  default:
    return 0;
  }
}

int64_t aihc_io_descriptor_mode(int64_t descriptor) {
  if (descriptor < 0 || descriptor > INT_MAX) {
    return aihc_io_error(AIHC_IO_ERROR_BAD_DESCRIPTOR);
  }
  int flags = fcntl((int)descriptor, F_GETFL);
  if (flags == -1) {
    return aihc_io_error(errno);
  }
  switch (flags & O_ACCMODE) {
  case O_RDONLY:
    return 0;
  case O_WRONLY:
    return (flags & O_APPEND) != 0 ? 2 : 1;
  case O_RDWR:
    return 3;
  default:
    return aihc_io_error(AIHC_IO_ERROR_INVALID_ARGUMENT);
  }
}

/* The handle borrows the descriptor and does not open one. The runtime
   never changes the flags of the descriptor. See aihc_posix_prepare. A close
   of the handle closes the descriptor, as a Handle over it promises. */
void *aihc_io_adopt(AihcCapability *capability, int64_t descriptor,
                    int64_t mode) {
  AihcIoHandle *handle = aihc_io_handle_new(capability);
  if (descriptor < 0 || descriptor > INT_MAX) {
    handle->error = AIHC_IO_ERROR_BAD_DESCRIPTOR;
    return handle;
  }
  uint32_t capabilities = aihc_posix_capabilities(mode);
  if (capabilities == 0) {
    handle->error = AIHC_IO_ERROR_INVALID_ARGUMENT;
    return handle;
  }
  if (fcntl((int)descriptor, F_GETFD) == -1) {
    handle->error = errno;
    return handle;
  }
  handle->backend_token = (uintptr_t)descriptor;
  handle->capabilities = capabilities;
  handle->closed = 0;
  handle->append = mode == 2;
  return handle;
}

static int aihc_posix_descriptor(const AihcIoHandle *handle) {
  return (int)handle->backend_token;
}

int64_t aihc_io_handle_descriptor(void *opaque_handle) {
  const AihcIoHandle *handle = opaque_handle;
  return aihc_posix_descriptor(handle);
}

int64_t aihc_io_handle_position(void *opaque_handle) {
  (void)opaque_handle;
  return -1;
}

int64_t aihc_io_handle_set_position(void *opaque_handle, int64_t position) {
  (void)opaque_handle;
  (void)position;
  return -1;
}

int64_t aihc_io_handle_size(void *opaque_handle) {
  (void)opaque_handle;
  return -1;
}

static int64_t aihc_posix_open(AihcIoRequest *request) {
  void *opaque_path = request->buffer;
  int64_t requested_length = (int64_t)request->length;
  int64_t requested_mode = request->mode;
  if (requested_length < 0 || (uint64_t)requested_length >= SIZE_MAX ||
      (opaque_path == NULL && requested_length != 0)) {
    return aihc_io_error(AIHC_IO_ERROR_INVALID_ARGUMENT);
  }
  size_t length = (size_t)requested_length;
  if (length != 0 && memchr(opaque_path, 0, length) != NULL) {
    return aihc_io_error(AIHC_IO_ERROR_INVALID_ARGUMENT);
  }
  AihcRootFrame frame;
  aihc_roots_enter(request->capability, &frame, 0, NULL);
  char *path = aihc_byte_array_contents(
      aihc_host_byte_array(request->capability, &frame, length + 1));
  if (length != 0) {
    memcpy(path, opaque_path, length);
  }

  int flags;
  uint32_t capabilities;
  switch (requested_mode) {
  case 0:
    flags = O_RDONLY;
    capabilities = AIHC_IO_READABLE;
    break;
  case 1:
    flags = O_WRONLY | O_CREAT | O_TRUNC;
    capabilities = AIHC_IO_WRITABLE;
    break;
  case 2:
    flags = O_WRONLY | O_CREAT | O_APPEND;
    capabilities = AIHC_IO_WRITABLE;
    break;
  case 3:
    flags = O_RDWR | O_CREAT;
    capabilities = AIHC_IO_READABLE | AIHC_IO_WRITABLE;
    break;
  default:
    aihc_roots_leave(request->capability, &frame);
    return aihc_io_error(AIHC_IO_ERROR_INVALID_ARGUMENT);
  }

  int descriptor;
  do {
    descriptor = open(path, flags | O_NONBLOCK, 0666);
  } while (descriptor == -1 && errno == EINTR);
  int open_error = errno;
  aihc_roots_leave(request->capability, &frame);
  if (descriptor == -1) {
    return aihc_io_error(open_error);
  }
  AihcIoHandle *handle = request->handle;
  handle->backend_token = (uintptr_t)descriptor;
  handle->capabilities = capabilities;
  handle->closed = 0;
  handle->nonblocking = 1;
  return 0;
}

/* The runtime does not change the flags of a descriptor that it did not
   open, for example stdin, stdout, stderr, or a pipe from fdToHandle. The
   O_NONBLOCK flag belongs to the open file description, and other processes
   can share the description. A pager that shares the terminal with stdin
   then gets EAGAIN and stops. GHC also keeps these descriptors in blocking
   mode. aihc_posix_borrowed_ready examines such a descriptor before each
   transfer. */
static int aihc_posix_prepare(AihcIoRequest *request) {
  (void)request;
  return 0;
}

/* Find out if a read or a write of a descriptor that the runtime did not
   open can start without a block. The result is 0 when the descriptor is
   not ready, and 1 when the transfer can start. The result is -1 when an
   error occurs, and then *result holds the error.

   A descriptor that is already in non-blocking mode needs no check: the
   transfer gives EAGAIN. A regular file or a block device does not block.
   For other descriptors, the function uses poll with a time of zero. After
   POLLIN, a read gives the available bytes and does not block. After
   POLLOUT, a pipe or a socket has space for at least PIPE_BUF bytes. Thus
   the function limits a write to PIPE_BUF bytes, and the write does not
   block. The caller writes the remaining bytes in a subsequent request.
   Another process can read the same bytes between poll and the read. Then
   the read blocks until more input comes, as the read of GHC does on its
   safe-call thread. */
static int aihc_posix_borrowed_ready(AihcIoRequest *request, size_t *length,
                                     int64_t *result) {
  int descriptor = aihc_posix_descriptor(request->handle);
  int flags = fcntl(descriptor, F_GETFL);
  if (flags == -1) {
    *result = aihc_io_error(errno);
    return -1;
  }
  if ((flags & O_NONBLOCK) != 0) {
    return 1;
  }
  struct stat status;
  if (fstat(descriptor, &status) == -1) {
    *result = aihc_io_error(errno);
    return -1;
  }
  if (S_ISREG(status.st_mode) || S_ISBLK(status.st_mode)) {
    return 1;
  }
  struct pollfd entry = {
      .fd = descriptor,
      .events = request->kind == AIHC_IO_READ ? POLLIN : POLLOUT,
      .revents = 0,
  };
  int ready;
  do {
    ready = poll(&entry, 1, 0);
  } while (ready == -1 && errno == EINTR);
  if (ready == -1) {
    *result = aihc_io_error(errno);
    return -1;
  }
  if (ready == 0) {
    return 0;
  }
  /* An error or a hang-up makes the descriptor ready. The transfer then
     reports the condition. macOS gives POLLNVAL for some open devices, for
     example /dev/null. */
  if (request->kind == AIHC_IO_WRITE && *length > PIPE_BUF) {
    *length = PIPE_BUF;
  }
  return 1;
}

/* Examine the descriptor of a wait request without a block. The request
   ends when the descriptor is ready, when it has an error, or at the
   deadline. An error or a hang-up makes the descriptor ready, as in GHC.
   The read or write that follows then reports the condition. macOS gives
   POLLNVAL for some devices, for example /dev/null, that are open. Thus
   POLLNVAL is an error only when fcntl also refuses the descriptor. */
static int aihc_posix_try_wait(AihcIoRequest *request, int64_t *result) {
  struct pollfd descriptor = {
      .fd = aihc_posix_descriptor(request->handle),
      .events = request->mode == 0 ? POLLIN : POLLOUT,
      .revents = 0,
  };
  for (;;) {
    int ready = poll(&descriptor, 1, 0);
    if (ready > 0) {
      *result = (descriptor.revents & POLLNVAL) != 0 &&
                        fcntl(descriptor.fd, F_GETFD) == -1
                    ? aihc_io_error(EBADF)
                    : 1;
      return 1;
    }
    if (ready == 0) {
      break;
    }
    if (errno != EINTR) {
      *result = aihc_io_error(errno);
      return 1;
    }
  }
  if (aihc_host_monotonic_ns() >= request->deadline) {
    *result = 0;
    return 1;
  }
  return 0;
}

static int aihc_posix_try_request(AihcIoRequest *request, int64_t *result) {
  /* A timer that has not expired stays pending, so that every other green
     thread keeps running while it waits. aihc_posix_poll bounds its wait by
     the earliest deadline and comes back here to collect the expired ones. */
  if (request->kind == AIHC_IO_TIMER) {
    /* Another capability can end the wait of a transaction in retry. See
       aihc_stm_wake_waiters. */
    if (aihc_host_monotonic_ns() <
        __atomic_load_n(&request->deadline, __ATOMIC_SEQ_CST)) {
      return 0;
    }
    *result = __atomic_load_n(&request->mode, __ATOMIC_SEQ_CST) ==
                      AIHC_STM_WAIT_ABANDONED
                  ? 0
                  : 1;
    return 1;
  }
  if (request->kind == AIHC_IO_OPEN) {
    *result = aihc_posix_open(request);
    return 1;
  }
  if (request->kind == AIHC_IO_WAIT) {
    return aihc_posix_try_wait(request, result);
  }
  size_t length = request->length;
  if (!request->handle->nonblocking) {
    int ready = aihc_posix_borrowed_ready(request, &length, result);
    if (ready <= 0) {
      return ready != 0;
    }
  }
  for (;;) {
    ssize_t transferred;
    uint8_t *bytes = request->buffer + request->offset;
    if (request->kind == AIHC_IO_READ) {
      transferred = read(aihc_posix_descriptor(request->handle), bytes, length);
    } else {
      transferred =
          write(aihc_posix_descriptor(request->handle), bytes, length);
    }
    if (transferred >= 0) {
      *result = (int64_t)transferred;
      return 1;
    }
    if (errno == EINTR) {
      continue;
    }
    if (errno == EAGAIN || errno == EWOULDBLOCK) {
      return 0;
    }
    *result = aihc_io_error(errno);
    return 1;
  }
}

static int64_t aihc_posix_finish_request(AihcIoRequest *request,
                                         int64_t result) {
  (void)request;
  return result;
}

static void aihc_complete_all_io_with_error(AihcCapability *capability,
                                            int error) {
  AihcIoRequest *request = capability->io_requests_head;
  capability->io_requests_head = NULL;
  capability->io_requests_tail = NULL;
  capability->io_request_count = 0;
  while (request != NULL) {
    AihcIoRequest *next = request->next;
    aihc_resume_io_request(capability, request, aihc_io_error(error));
    request = next;
  }
}

/* How long poll may wait: nothing when the caller may not block, the
   earliest timer deadline when one is pending, and forever otherwise.
   poll takes whole milliseconds, so the deadline rounds up; a wait that
   returns early only costs one more round of the scheduler loop. */
static int aihc_posix_poll_timeout(int may_block, int has_timer,
                                   uint64_t earliest) {
  if (!may_block) {
    return 0;
  }
  if (!has_timer) {
    return -1;
  }
  uint64_t now = aihc_host_monotonic_ns();
  if (earliest <= now) {
    return 0;
  }
  uint64_t milliseconds = (earliest - now + 999999) / 1000000;
  if (milliseconds > (uint64_t)INT_MAX) {
    return INT_MAX;
  }
  return (int)milliseconds;
}

static AihcIoPollOutcome aihc_posix_poll(AihcCapability *capability,
                                         int may_block) {
  /* With workers, a wait that may block is the idle wait of the
     capability. A wait that may block also polls the wake-up descriptor in
     the first slot when it exists: a safe call that returns writes to it to
     take the capability back. */
  int idle = may_block && capability->machine->workers_active != 0;
  int wake = may_block && capability->index < aihc_wake_pipe_count;
  if (capability->io_request_count == 0 && !idle) {
    return AIHC_IO_POLL_PROGRESS;
  }
  /* The scheduler polls at each switch of threads. When each request is a
     timer and no timer can be at its deadline, the poll has nothing to do.
     This test costs one clock read, and an examination of each request
     costs a time that increases with the number of sleeping threads. */
  if (!may_block && !capability->io_has_descriptors &&
      !__atomic_load_n(&capability->io_timer_woken, __ATOMIC_SEQ_CST) &&
      aihc_host_monotonic_ns() < capability->io_timer_earliest) {
    return AIHC_IO_POLL_PROGRESS;
  }
  /* The flag goes to zero before the poll reads the deadlines. Thus a wake
     after this point sets the flag again, or the poll sees its deadline. */
  __atomic_store_n(&capability->io_timer_woken, 0, __ATOMIC_SEQ_CST);
  size_t count = wake ? 1 : 0;
  size_t first = count;
  int has_timer = 0;
  uint64_t earliest = UINT64_MAX;
  for (AihcIoRequest *request = capability->io_requests_head; request != NULL;
       request = request->next) {
    if (request->kind == AIHC_IO_TIMER) {
      has_timer = 1;
      uint64_t deadline = __atomic_load_n(&request->deadline, __ATOMIC_SEQ_CST);
      if (deadline < earliest) {
        earliest = deadline;
      }
    } else {
      ++count;
      /* A wait request with a deadline also bounds the wait of poll. */
      if (request->kind == AIHC_IO_WAIT && request->deadline != UINT64_MAX) {
        has_timer = 1;
        if (request->deadline < earliest) {
          earliest = request->deadline;
        }
      }
    }
  }
  /* Timer requests need no descriptor slot. */
  if (count > SIZE_MAX / sizeof(struct pollfd)) {
    aihc_fail("poll buffer is too large");
  }
  AihcRootFrame frame;
  aihc_roots_enter(capability, &frame, 0, NULL);
  struct pollfd *descriptors =
      count == 0 ? NULL
                 : aihc_byte_array_contents(aihc_host_byte_array(
                       capability, &frame, sizeof(*descriptors) * count));
  aihc_record_allocation(capability);
  if (wake) {
    descriptors[0].fd = aihc_wake_pipes[capability->index][0];
    descriptors[0].events = POLLIN;
  }
  size_t index = first;
  for (AihcIoRequest *request = capability->io_requests_head; request != NULL;
       request = request->next) {
    if (request->kind == AIHC_IO_TIMER) {
      continue;
    }
    if (descriptors == NULL || index >= count) {
      aihc_fail("IO poll descriptor count changed");
    }
    descriptors[index].fd = aihc_posix_descriptor(request->handle);
    descriptors[index].events =
        request->kind == AIHC_IO_READ ||
                (request->kind == AIHC_IO_WAIT && request->mode == 0)
            ? POLLIN
            : POLLOUT;
    ++index;
  }
  if (idle) {
    aihc_idle_enter(capability);
  }
  int ready = poll(descriptors, (nfds_t)count,
                   aihc_posix_poll_timeout(may_block, has_timer, earliest));
  int error = errno;
  if (idle) {
    aihc_idle_exit(capability);
  }
  if (wake) {
    aihc_posix_drain_wake(capability);
  }
  if (ready == -1) {
    aihc_roots_leave(capability, &frame);
    /* The requests stay as they are, so the next poll examines each. */
    capability->io_timer_earliest = 0;
    if (error != EINTR) {
      aihc_complete_all_io_with_error(capability, error);
    }
    return AIHC_IO_POLL_PROGRESS;
  }

  AihcIoRequest **link = &capability->io_requests_head;
  AihcIoRequest *tail = NULL;
  uint64_t now = aihc_host_monotonic_ns();
  uint64_t kept_earliest = UINT64_MAX;
  int kept_descriptors = 0;
  index = first;
  while (*link != NULL) {
    AihcIoRequest *request = *link;
    int64_t result = 0;
    int complete = 0;
    if (request->kind == AIHC_IO_TIMER) {
      /* One clock read serves each timer. A timer whose deadline is after
         that read is not at its deadline. */
      uint64_t deadline = __atomic_load_n(&request->deadline, __ATOMIC_SEQ_CST);
      if (deadline <= now) {
        complete = aihc_posix_try_request(request, &result);
      }
      if (!complete && deadline < kept_earliest) {
        kept_earliest = deadline;
      }
    } else {
      if (descriptors == NULL || index >= count) {
        aihc_fail("IO poll descriptor count changed");
      }
      short events = descriptors[index++].revents;
      if ((events & POLLNVAL) != 0 && request->kind != AIHC_IO_WAIT) {
        result = aihc_io_error(EBADF);
        complete = 1;
      } else if (events != 0 || request->kind == AIHC_IO_WAIT) {
        /* A wait request with no event can be at its deadline. */
        complete = aihc_posix_try_request(request, &result);
      }
    }
    if (complete) {
      *link = request->next;
      /* The thread goes on the run queue before the request leaves the
         count, as the deadlock test of the scheduler requires. */
      aihc_resume_io_request(capability, request, result);
      __atomic_sub_fetch(&capability->io_request_count, 1, __ATOMIC_SEQ_CST);
    } else {
      if (request->kind != AIHC_IO_TIMER) {
        kept_descriptors = 1;
      }
      tail = request;
      link = &request->next;
    }
  }
  capability->io_requests_tail = tail;
  capability->io_timer_earliest = kept_earliest;
  capability->io_has_descriptors = kept_descriptors;
  aihc_roots_leave(capability, &frame);
  return AIHC_IO_POLL_PROGRESS;
}

static const AihcIoBackend aihc_posix_io_backend = {
    aihc_posix_prepare,
    aihc_posix_try_request,
    aihc_posix_finish_request,
    aihc_posix_poll,
};

const AihcIoBackend *aihc_host_io_backend(void) {
  /* As GHC's runtime does at its start, ignore SIGPIPE. A write to a pipe
     without a reader then fails with EPIPE, and the top handler of base
     ends the program quietly when the write was to the standard output. A
     program can install its own SIGPIPE action later. */
  struct sigaction ignore;
  memset(&ignore, 0, sizeof ignore);
  sigemptyset(&ignore.sa_mask);
  ignore.sa_handler = SIG_IGN;
  (void)sigaction(SIGPIPE, &ignore, NULL);
  /* The wasm32 linker cannot extend a pointer relocation into a 64-bit slot. */
  aihc_standard_input.header = (AihcSlot)(uintptr_t)&aihc_io_handle_info;
  aihc_standard_output.header = (AihcSlot)(uintptr_t)&aihc_io_handle_info;
  aihc_standard_error.header = (AihcSlot)(uintptr_t)&aihc_io_handle_info;
  return &aihc_posix_io_backend;
}

int64_t aihc_io_close(void *opaque_handle) {
  AihcIoHandle *handle = opaque_handle;
  if (handle == NULL || handle->closed) {
    return aihc_io_error(AIHC_IO_ERROR_BAD_DESCRIPTOR);
  }
  handle->closed = 1;
  if (close(aihc_posix_descriptor(handle)) == -1) {
    return aihc_io_error(errno);
  }
  return 0;
}

_Noreturn int64_t aihc_io_raise_error(int64_t error) {
  fprintf(stderr, "aihc runtime: IO error %" PRId64 "\n", error);
  abort();
}

void aihc_host_sleep_ns(uint64_t duration) {
  struct timespec remaining = {.tv_sec = (time_t)(duration / 1000000000),
                               .tv_nsec = (long)(duration % 1000000000)};
  while (nanosleep(&remaining, &remaining) != 0) {
    if (errno != EINTR) {
      aihc_fail("STM timer wait failed");
    }
  }
}

/* GHC's rtsTimerSignal: the signal of the interval timer of the runtime.
   System.Posix.Signals.reservedSignals holds it. aihc runs no interval timer,
   but the result must be a valid signal, so the runtime gives the SIGVTALRM
   that GHC gives. */
int rtsTimerSignal(void) { return SIGVTALRM; }

/* The action codes of GHC's rts/Signals.h. Aihc.Hackage.Headers writes the
   same values into the rts/Signals.h that package C code includes. */
enum {
  AIHC_SIGNAL_DEFAULT = -1,
  AIHC_SIGNAL_IGNORE = -2,
  AIHC_SIGNAL_ERROR = -3,
  AIHC_SIGNAL_HANDLER = -4,
  AIHC_SIGNAL_HANDLER_ONCE = -5
};

/* The C handler of a signal that has a Haskell handler. It records the
   delivery, and the runtime starts a Haskell thread that runs the handler.
   See "Signals" in aihc_runtime.c. Only operations that are safe in a
   signal handler occur here. */
static void aihc_signal_handler(int signal_number, siginfo_t *info,
                                void *context) {
  (void)context;
  int saved_errno = errno;
  aihc_signal_record(signal_number, info, sizeof(*info));
  errno = saved_errno;
}

_Static_assert(sizeof(siginfo_t) <= AIHC_SIGNAL_INFO_BYTES,
               "siginfo_t is larger than the runtime copy");

/* GHC's stg_sig_install, which System.Posix.Signals.installHandler calls.
   The runtime sets the default and the ignore actions through sigaction.
   For a Haskell handler (the codes AIHC_SIGNAL_HANDLER and
   AIHC_SIGNAL_HANDLER_ONCE) it installs aihc_signal_handler. The once code
   gives SA_RESETHAND, thus the next delivery has the default action, as in
   GHC. GHC.Conc.Signal.setHandler gives the dispatch action to the runtime
   before the handler can run.

   The previous action code comes from the operating system, not from a table.
   Thus an action that the process inherits, for example an ignored SIGHUP
   under nohup, gives AIHC_SIGNAL_IGNORE. aihc_signal_handler gives
   AIHC_SIGNAL_HANDLER. A C handler that other code installed gives
   AIHC_SIGNAL_DEFAULT, as an unknown signal does in GHC.

   The mask is the sigset_t of the signals that the system blocks while the
   handler runs, or null. */
int stg_sig_install(int signal_number, int action, void *mask) {
  struct sigaction requested;
  struct sigaction previous;
  memset(&requested, 0, sizeof requested);
  sigemptyset(&requested.sa_mask);
  switch (action) {
  case AIHC_SIGNAL_DEFAULT:
    requested.sa_handler = SIG_DFL;
    break;
  case AIHC_SIGNAL_IGNORE:
    requested.sa_handler = SIG_IGN;
    break;
  case AIHC_SIGNAL_HANDLER:
  case AIHC_SIGNAL_HANDLER_ONCE:
    requested.sa_sigaction = aihc_signal_handler;
    requested.sa_flags = SA_SIGINFO;
    if (action == AIHC_SIGNAL_HANDLER_ONCE) {
      requested.sa_flags |= SA_RESETHAND;
    }
    if (mask != NULL) {
      requested.sa_mask = *(const sigset_t *)mask;
    }
    break;
  default:
    return AIHC_SIGNAL_ERROR;
  }
  if (signal_number == SIGCHLD && nocldstop != 0) {
    requested.sa_flags |= SA_NOCLDSTOP;
  }
  if (signal_number <= 0 ||
      sigaction(signal_number, &requested, &previous) != 0) {
    return AIHC_SIGNAL_ERROR;
  }
  if ((previous.sa_flags & SA_SIGINFO) != 0 &&
      previous.sa_sigaction == aihc_signal_handler) {
    return AIHC_SIGNAL_HANDLER;
  }
  return previous.sa_handler == SIG_IGN ? AIHC_SIGNAL_IGNORE
                                        : AIHC_SIGNAL_DEFAULT;
}

/* GHC's genericRaise from rts/RtsUtils.c. On Darwin and the BSDs,
   System.Posix.Signals.raiseSignal calls it in place of raise. On these
   systems, raise in a process with many OS threads can send the signal to
   a different thread. The runtime has worker OS threads, thus it sends the
   signal to the calling thread, as the threaded GHC runtime does. */
int genericRaise(int signal_number) {
  int result = pthread_kill(pthread_self(), signal_number);
  if (result != 0) {
    errno = result;
    return -1;
  }
  return 0;
}

void aihc_exit_by_signal(int64_t signal_number) {
  aihc_runtime_statistics_report();
  struct sigaction default_action;
  memset(&default_action, 0, sizeof default_action);
  sigemptyset(&default_action.sa_mask);
  default_action.sa_handler = SIG_DFL;
  if (sigaction((int)signal_number, &default_action, NULL) != 0) {
    return;
  }
  sigset_t unblocked;
  sigemptyset(&unblocked);
  sigaddset(&unblocked, (int)signal_number);
  (void)pthread_sigmask(SIG_UNBLOCK, &unblocked, NULL);
  /* raise sends the signal to this OS thread, which does not block it,
     thus the default action occurs before raise returns. */
  (void)raise((int)signal_number);
}
