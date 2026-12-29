#include "aihc_runtime_internal.h"
#include "aihc_wasm_internal.h"

#include <errno.h>
#include <fcntl.h>
#include <limits.h>
#include <stddef.h>
#include <unistd.h>

extern int64_t aihc_wasip3_start_read(int32_t target, int32_t descriptor,
                                      uint64_t offset, unsigned char *bytes,
                                      size_t length);
extern int64_t aihc_wasip3_start_write(int32_t target, int32_t descriptor,
                                       uint64_t offset, int32_t append,
                                       const unsigned char *bytes,
                                       size_t length);
extern int64_t aihc_wasip3_start_open(const unsigned char *path, size_t length,
                                      int32_t mode);
extern void aihc_wasip3_close(int32_t descriptor);
extern int64_t aihc_wasip3_file_size(int32_t descriptor);
extern uint64_t aihc_wasip3_monotonic_ns(void);
extern int64_t aihc_wasip3_start_timer(uint64_t deadline);

static AihcIoHandle aihc_standard_input = {.backend_token = 0,
                                           .capabilities = AIHC_IO_READABLE};
static AihcIoHandle aihc_standard_output = {.backend_token = 1,
                                            .capabilities = AIHC_IO_WRITABLE};
static AihcIoHandle aihc_standard_error = {.backend_token = 2,
                                           .capabilities = AIHC_IO_WRITABLE};

/* The message of the last failure, or NULL. A trap has no message. Thus, a
   host that can read the memory of the instance, such as the engine of
   Template Haskell, reads the message from this variable after the trap. */
const char *volatile aihc_host_failure_message = NULL;

_Noreturn void aihc_host_fail(const char *message) {
  aihc_host_failure_message = message;
  __builtin_trap();
}

/* The exit path of this host does not call the statistics hook: every file
   write on this host is one asynchronous stream that the driver pumps,
   which the exit path cannot wait for. The statistics hook stays documented
   in docs/native-runtime-objects.md. aihc_wasip3.c reads the environment
   for aihc_program_environment_initialize. */

uint64_t aihc_host_monotonic_ns(void) { return aihc_wasip3_monotonic_ns(); }

/* The linker supplies this symbol at the end of the static data. */
// NOLINTNEXTLINE(bugprone-reserved-identifier)
extern const char __data_end;

int aihc_host_image_contains(const void *anchor, uintptr_t address,
                             size_t size) {
  uintptr_t end = (uintptr_t)&__data_end;
  return (uintptr_t)anchor < end && address != 0 && address < end &&
         size <= end - address;
}

/* WASI gives no processor count. */
int64_t aihc_host_processor_count(void) { return 1; }

/* WASM keeps one capability, so it has no workers and no locks. The
   runtime reaches the functions below that fail only with workers. */
void aihc_host_workers_start(AihcCapability *capability) {
  (void)capability;
  aihc_fail("this host has one capability");
}

/* Without threads, a safe call keeps the capability. */
int aihc_host_wake_prepare(AihcMachine *machine) {
  (void)machine;
  return 0;
}

int aihc_host_handover_worker_start(AihcCapability *capability) {
  (void)capability;
  return 0;
}

/* Without threads, no thread is bound to an OS thread. */
int aihc_host_bound_worker_start(AihcBoundTask *task) {
  (void)task;
  return 0;
}

/* rtsSupportsBoundThreads of base. */
int64_t aihc_rts_supports_bound_threads(void) { return 0; }

_Noreturn void aihc_host_thread_exit(void) {
  aihc_fail("this host has one capability");
}

void aihc_host_marker_start(AihcMachine *machine) {
  (void)machine;
  aihc_fail("this host has one capability");
}

/* WASI P3 has no threads, so no ticker interrupts a long computation. */
void aihc_host_ticker_start(AihcMachine *machine) { (void)machine; }

void aihc_host_sleep_ns(uint64_t duration) {
  (void)duration;
  aihc_fail("this host has one capability");
}

_Noreturn void aihc_exit_process(int64_t status) {
  (void)status;
  aihc_fail("this host has one capability");
}

void aihc_host_wake(AihcCapability *capability) { (void)capability; }

void *aihc_host_lock_new(void) { aihc_fail("this host has one capability"); }

void aihc_host_lock_acquire(void *lock) { (void)lock; }

void aihc_host_lock_release(void *lock) { (void)lock; }

void *aihc_host_recursive_lock_new(void) {
  aihc_fail("this host has one capability");
}

void *aihc_host_condition_new(void) {
  aihc_fail("this host has one capability");
}

void aihc_host_condition_wait(void *condition, void *lock) {
  (void)condition;
  (void)lock;
}

void aihc_host_condition_broadcast(void *condition) { (void)condition; }

/* A region is one WebAssembly page, so a run of regions is a growth of the
   linear memory by that many pages, and the previous page count is the
   address of the run. Linear memory never shrinks. */
_Static_assert(AIHC_REGION_BYTES == 65536, "a region is one wasm page");

uint8_t *aihc_host_map_regions(size_t count) {
  size_t previous = __builtin_wasm_memory_grow(0, count);
  if (previous == (size_t)-1) {
    return NULL;
  }
  return (uint8_t *)(uintptr_t)(previous << AIHC_REGION_SHIFT);
}

/* Linear memory has no pages to give back. */
void aihc_host_discard_regions(void *base, size_t count) {
  (void)base;
  (void)count;
}

int aihc_host_unmap_regions(void *base, size_t count) {
  (void)base;
  (void)count;
  return 1;
}

/* The linear memory is the resident memory, and it never shrinks. */
uint64_t aihc_host_resident_bytes(void) {
  return (uint64_t)__builtin_wasm_memory_size(0) << AIHC_REGION_SHIFT;
}

uint64_t aihc_host_resident_max_bytes(void) {
  return aihc_host_resident_bytes();
}

/* The linear memory has no pages of files, and the host gives no limit. */
uint64_t aihc_host_private_bytes(void) { return aihc_host_resident_bytes(); }
uint64_t aihc_host_memory_limit_bytes(void) { return 0; }

int aihc_host_write_file(const char *path, const void *bytes, size_t length) {
  (void)path;
  (void)bytes;
  (void)length;
  return AIHC_IO_ERROR_NOT_SUPPORTED;
}

void *aihc_io_stdin(void) { return &aihc_standard_input; }

void *aihc_io_stdout(void) { return &aihc_standard_output; }

void *aihc_io_stderr(void) { return &aihc_standard_error; }

/* A P3 descriptor is a resource the component owns, not a number the program
   can be handed. A descriptor that a program holds as a number came from the
   libc, which keeps a table of them, so these entry points adopt a libc
   descriptor: a read or a write of it is a libc call. The run task may block,
   so such a call completes in place. GHC.IO.Handle.FD.fdToHandle takes this
   path, as openBinaryTempFile and the Handle of a file the program opened
   with a libc call do. */
static int aihc_libc_descriptor_is(const AihcIoHandle *handle) {
  return handle->backend_token >= AIHC_LIBC_FD_TOKEN_BASE;
}

static int aihc_libc_descriptor(const AihcIoHandle *handle) {
  return (int)(handle->backend_token - AIHC_LIBC_FD_TOKEN_BASE);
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

void *aihc_io_adopt(AihcCapability *capability, int64_t descriptor,
                    int64_t mode) {
  AihcIoHandle *handle = aihc_io_handle_new(capability);
  if (descriptor < 0 || descriptor > INT_MAX) {
    handle->error = AIHC_IO_ERROR_BAD_DESCRIPTOR;
    return handle;
  }
  uint32_t capabilities;
  switch (mode) {
  case 0:
    capabilities = AIHC_IO_READABLE;
    break;
  case 1:
  case 2:
    capabilities = AIHC_IO_WRITABLE;
    break;
  case 3:
    capabilities = AIHC_IO_READABLE | AIHC_IO_WRITABLE;
    break;
  default:
    handle->error = AIHC_IO_ERROR_INVALID_ARGUMENT;
    return handle;
  }
  if (fcntl((int)descriptor, F_GETFD) == -1) {
    handle->error = errno;
    return handle;
  }
  handle->backend_token = AIHC_LIBC_FD_TOKEN_BASE + (uintptr_t)descriptor;
  handle->capabilities = capabilities;
  handle->closed = 0;
  handle->append = mode == 2;
  return handle;
}

int64_t aihc_io_handle_descriptor(void *opaque_handle) {
  const AihcIoHandle *handle = opaque_handle;
  return aihc_libc_descriptor_is(handle) ? aihc_libc_descriptor(handle) : -1;
}

/* A file that the runtime opened itself has no descriptor in the libc, so the
   handle keeps its position, which the next read or write starts from. The
   standard streams, a response body and a libc descriptor have none. */
static int aihc_wasip3_has_position(const AihcIoHandle *handle) {
  return handle != &aihc_standard_input && handle != &aihc_standard_output &&
         handle != &aihc_standard_error && !aihc_libc_descriptor_is(handle) &&
         handle->backend_token < (uintptr_t)AIHC_HTTP_TOKEN_BASE &&
         !handle->closed;
}

int64_t aihc_io_handle_position(void *opaque_handle) {
  const AihcIoHandle *handle = opaque_handle;
  return aihc_wasip3_has_position(handle) ? (int64_t)handle->position : -1;
}

int64_t aihc_io_handle_set_position(void *opaque_handle, int64_t position) {
  AihcIoHandle *handle = opaque_handle;
  if (position < 0 || !aihc_wasip3_has_position(handle)) {
    return -1;
  }
  handle->position = (uint64_t)position;
  return 0;
}

/* A file that the runtime opened has a size that WASI can give. A libc
   descriptor gives its size through the libc. */
int64_t aihc_io_handle_size(void *opaque_handle) {
  const AihcIoHandle *handle = opaque_handle;
  if (!aihc_wasip3_has_position(handle)) {
    return -1;
  }
  return aihc_wasip3_file_size((int32_t)handle->backend_token);
}

/* Read or write a libc descriptor, which blocks the run task until the host
   answers. */
static int64_t aihc_libc_transfer(AihcIoRequest *request) {
  const AihcIoHandle *handle = request->handle;
  uint8_t *bytes = request->buffer + request->offset;
  for (;;) {
    ssize_t transferred =
        request->kind == AIHC_IO_READ
            ? read(aihc_libc_descriptor(handle), bytes, request->length)
            : write(aihc_libc_descriptor(handle), bytes, request->length);
    if (transferred >= 0) {
      return (int64_t)transferred;
    }
    if (errno != EINTR) {
      return aihc_io_error(errno);
    }
  }
}

static int aihc_wasip3_prepare(AihcIoRequest *request) {
  (void)request;
  return 0;
}

static int aihc_wasip3_try_request(AihcIoRequest *request, int64_t *result) {
  if (request->kind == AIHC_IO_TIMER) {
    *result = aihc_wasip3_start_timer(request->deadline);
    return *result != INT64_MIN;
  }
  /* WASI gives no cheap readiness test for these streams. A wait request
     ends at once and reports the descriptor ready. The read or write that
     follows then blocks until the host answers. */
  if (request->kind == AIHC_IO_WAIT) {
    *result = 1;
    return 1;
  }
  if (request->kind == AIHC_IO_OPEN) {
    *result = aihc_wasip3_start_open(request->buffer, request->length,
                                     (int32_t)request->mode);
    return *result != INT64_MIN;
  }
  if (aihc_libc_descriptor_is(request->handle)) {
    *result = aihc_libc_transfer(request);
    return 1;
  }
  size_t length = request->length;
  if (length > INT32_MAX) {
    length = INT32_MAX;
  }
  int32_t target;
  if (request->handle == &aihc_standard_input) {
    target = 0;
  } else if (request->handle == &aihc_standard_output) {
    target = 1;
  } else if (request->handle == &aihc_standard_error) {
    target = 2;
  } else if (request->handle->backend_token >= AIHC_HTTP_TOKEN_BASE) {
    target = 4;
  } else {
    target = 3;
  }
  if (request->kind == AIHC_IO_READ) {
    *result = aihc_wasip3_start_read(
        target, (int32_t)request->handle->backend_token,
        request->handle->position, request->buffer + request->offset, length);
  } else {
    *result = aihc_wasip3_start_write(
        target, (int32_t)request->handle->backend_token,
        request->handle->position, request->handle->append,
        request->buffer + request->offset, length);
  }
  return *result != INT64_MIN;
}

static int64_t aihc_wasip3_finish_request(AihcIoRequest *request,
                                          int64_t result) {
  if (request->kind == AIHC_IO_OPEN) {
    if (result < 0) {
      return result;
    }
    uint32_t capabilities;
    switch (request->mode) {
    case 0:
      capabilities = AIHC_IO_READABLE;
      break;
    case 1:
    case 2:
      capabilities = AIHC_IO_WRITABLE;
      break;
    case 3:
      capabilities = AIHC_IO_READABLE | AIHC_IO_WRITABLE;
      break;
    default:
      return aihc_io_error(AIHC_IO_ERROR_INVALID_ARGUMENT);
    }
    AihcIoHandle *handle = request->handle;
    handle->backend_token = (uintptr_t)result;
    handle->capabilities = capabilities;
    handle->closed = 0;
    handle->append = request->mode == 2;
    return 0;
  }
  if (request->kind == AIHC_IO_TIMER || request->kind == AIHC_IO_WAIT) {
    return result;
  }
  if (result >= 0 && request->handle != &aihc_standard_input &&
      request->handle != &aihc_standard_output &&
      request->handle != &aihc_standard_error &&
      !aihc_libc_descriptor_is(request->handle)) {
    request->handle->position += (uint64_t)result;
  }
  return result;
}

static AihcIoPollOutcome aihc_wasip3_poll(AihcCapability *capability,
                                          int may_block) {
  (void)capability;
  return may_block ? AIHC_IO_POLL_SUSPENDED : AIHC_IO_POLL_PROGRESS;
}

static const AihcIoBackend aihc_wasip3_io_backend = {
    aihc_wasip3_prepare,
    aihc_wasip3_try_request,
    aihc_wasip3_finish_request,
    aihc_wasip3_poll,
};

const AihcIoBackend *aihc_host_io_backend(void) {
  /* The wasm32 linker cannot extend a pointer relocation into a 64-bit slot. */
  aihc_standard_input.header = (AihcSlot)(uintptr_t)&aihc_io_handle_info;
  aihc_standard_output.header = (AihcSlot)(uintptr_t)&aihc_io_handle_info;
  aihc_standard_error.header = (AihcSlot)(uintptr_t)&aihc_io_handle_info;
  return &aihc_wasip3_io_backend;
}

int64_t aihc_io_close(void *opaque_handle) {
  AihcIoHandle *handle = opaque_handle;
  if (handle == NULL || handle->closed) {
    return aihc_io_error(AIHC_IO_ERROR_BAD_DESCRIPTOR);
  }
  handle->closed = 1;
  if (aihc_libc_descriptor_is(handle)) {
    return close(aihc_libc_descriptor(handle)) == -1 ? aihc_io_error(errno) : 0;
  }
  if (handle != &aihc_standard_input && handle != &aihc_standard_output &&
      handle != &aihc_standard_error) {
    aihc_wasip3_close((int32_t)handle->backend_token);
  }
  return 0;
}

_Noreturn int64_t aihc_io_raise_error(int64_t error) {
  (void)error;
  __builtin_trap();
}

/* GHC's stg_sig_install. WASI has no signals, so each request gets the
   STG_SIG_ERR code of GHC's rts/Signals.h. */
int stg_sig_install(int signal_number, int action, void *mask) {
  (void)signal_number;
  (void)action;
  (void)mask;
  return -3;
}

/* WASI has no signals, so the caller continues with its own exit. */
void aihc_exit_by_signal(int64_t signal_number) { (void)signal_number; }
