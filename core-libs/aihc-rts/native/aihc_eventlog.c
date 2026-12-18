/* The eventlog: a binary file in the format of the GHC eventlog. GHC tools
   such as ghc-events, ThreadScope, and eventlog2html read it.

   +RTS -l starts it, and +RTS -ol<file> names the file. The default file is
   <program>.eventlog in the working directory, as in GHC. -l can take event
   classes, as in GHC: s (scheduler), g (collector), u (user events), and a
   (all). A minus sign before a class removes that class. The GHC classes p,
   f, and T are accepted, but this runtime has no such events.

   The format is big-endian. The file starts with a header that declares each
   event type and the size of its payload. Then the data section holds the
   events, each with its type number and a timestamp in nanoseconds since the
   start of the runtime. Each capability writes into its own buffer. A full
   buffer goes to the file as one block. A block starts with a block marker
   event that gives the size of the block, the time of its last event, and
   the capability. The process events (the capability set, the program
   arguments, the clock) go in a buffer whose block names no capability.

   A buffer has a lock flag. The capability that owns a buffer is nearly
   always the only writer, so the flag costs one uncontended atomic
   operation. The flag lets the end of the program flush a buffer while a
   worker still runs. The order of the locks is: the flag of a buffer, then
   the file lock.

   See "Eventlog" in docs/native-runtime-objects.md. */

/* clock_gettime, CLOCK_REALTIME, and getppid need a POSIX feature level
   under -std=c11 on glibc. The name is reserved by design: it is the macro
   the standard defines for this purpose. Darwin then hides its native set
   unless _DARWIN_C_SOURCE asks for it. */
// NOLINTNEXTLINE(bugprone-reserved-identifier)
#define _POSIX_C_SOURCE 200809L
// NOLINTNEXTLINE(bugprone-reserved-identifier)
#define _DARWIN_C_SOURCE

#include "aihc_runtime.h"
#include "aihc_runtime_internal.h"

#include <stdint.h>
#include <stdlib.h>
#include <string.h>

#if !defined(__wasm__)
#include <stdio.h>
#include <time.h>
#include <unistd.h>
#endif

/* The event type numbers of GHC, from rts/include/rts/EventLogConstants.h. */
enum {
  AIHC_EVENT_CREATE_THREAD = 0,
  AIHC_EVENT_RUN_THREAD = 1,
  AIHC_EVENT_STOP_THREAD = 2,
  AIHC_EVENT_MIGRATE_THREAD = 4,
  AIHC_EVENT_GC_START = 9,
  AIHC_EVENT_GC_END = 10,
  AIHC_EVENT_REQUEST_SEQ_GC = 11,
  AIHC_EVENT_REQUEST_PAR_GC = 12,
  AIHC_EVENT_BLOCK_MARKER = 18,
  AIHC_EVENT_USER_MSG = 19,
  AIHC_EVENT_CAPSET_CREATE = 25,
  AIHC_EVENT_CAPSET_DELETE = 26,
  AIHC_EVENT_CAPSET_ASSIGN_CAP = 27,
  AIHC_EVENT_CAPSET_REMOVE_CAP = 28,
  AIHC_EVENT_RTS_IDENTIFIER = 29,
  AIHC_EVENT_PROGRAM_ARGS = 30,
  AIHC_EVENT_OSPROCESS_PID = 32,
  AIHC_EVENT_OSPROCESS_PPID = 33,
  AIHC_EVENT_WALL_CLOCK_TIME = 43,
  AIHC_EVENT_CAP_CREATE = 45,
  AIHC_EVENT_CAP_DELETE = 46,
  AIHC_EVENT_HEAP_ALLOCATED = 49,
  AIHC_EVENT_HEAP_SIZE = 50,
  AIHC_EVENT_HEAP_LIVE = 51,
  AIHC_EVENT_HEAP_INFO_GHC = 52,
  AIHC_EVENT_GC_STATS_GHC = 53,
  AIHC_EVENT_GC_GLOBAL_SYNC = 54,
  AIHC_EVENT_USER_MARKER = 58,
  AIHC_EVENT_IPE = 169,
  AIHC_EVENT_USER_BINARY_MSG = 181,
};

/* The markers of the file structure. */
#define AIHC_EVENT_HEADER_BEGIN UINT32_C(0x68647262)
#define AIHC_EVENT_HEADER_END UINT32_C(0x68647265)
#define AIHC_EVENT_DATA_BEGIN UINT32_C(0x64617462)
#define AIHC_EVENT_DATA_END UINT16_C(0xffff)
#define AIHC_EVENT_HET_BEGIN UINT32_C(0x68657462)
#define AIHC_EVENT_HET_END UINT32_C(0x68657465)
#define AIHC_EVENT_ET_BEGIN UINT32_C(0x65746200)
#define AIHC_EVENT_ET_END UINT32_C(0x65746500)

/* The size of a variable-size event in the header. */
#define AIHC_EVENT_VARIABLE UINT16_C(0xffff)

/* The capability set of the process: all capabilities. */
#define AIHC_EVENT_CAPSET 0
#define AIHC_CAPSET_TYPE_OSPROCESS 2

/* The stop statuses of GHC, from rts/include/rts/EventLogFormat.h. */
enum {
  AIHC_STOP_THREAD_YIELDING = 3,
  AIHC_STOP_THREAD_BLOCKED = 4,
  AIHC_STOP_THREAD_FINISHED = 5,
  AIHC_STOP_FOREIGN_CALL = 6,
  AIHC_STOP_BLOCKED_ON_MVAR = 7,
  AIHC_STOP_BLOCKED_ON_BLACKHOLE = 8,
  AIHC_STOP_BLOCKED_ON_STM = 12,
  AIHC_STOP_BLOCKED_ON_MSG_THROW_TO = 16,
};

/* A block marker event: the type, the time, the block size, the end time,
   and the capability. */
#define AIHC_EVENT_BLOCK_MARKER_BYTES (2 + 8 + 4 + 8 + 2)
/* A capability buffer holds this many bytes, as the buffer of GHC does. */
#define AIHC_EVENT_BUFFER_BYTES ((size_t)2 << 20)
/* The process buffer holds only the start and the end events. */
#define AIHC_EVENT_PROCESS_BUFFER_BYTES ((size_t)64 << 10)
/* The largest payload of a variable-size event. */
#define AIHC_EVENT_PAYLOAD_MAX ((size_t)UINT16_MAX)
/* The largest payload of an IPE event. The process buffer must hold it. */
#define AIHC_EVENT_IPE_PAYLOAD_MAX ((size_t)4096)
/* The capability number of a block with no capability. */
#define AIHC_EVENT_NO_CAPABILITY UINT16_C(0xffff)
/* The most capabilities that the runtime makes. Equal to the limit in
   aihc_gc.c. */
#define AIHC_EVENT_CAPABILITY_MAX 256

typedef struct {
  uint8_t *bytes;
  size_t capacity;
  size_t used;
  /* The time of the last event of the block, or the start of the block. */
  uint64_t last_time;
  /* The capability number that the block marker gives. */
  uint16_t capability;
  /* Not zero while a writer holds the buffer. */
  uint8_t locked;
  /* The thread that runs here after its RUN_THREAD event, or zero. */
  uint64_t running;
} AihcEventBuffer;

int aihc_eventlog_scheduler_enabled;
int aihc_eventlog_gc_enabled;
int aihc_eventlog_user_enabled;

/* The parts of the request, which the option parser sets before the
   machine starts. */
static int aihc_eventlog_requested;
static int aihc_eventlog_classes;
static char *aihc_eventlog_path;

enum {
  AIHC_EVENT_CLASS_SCHEDULER = 1,
  AIHC_EVENT_CLASS_GC = 2,
  AIHC_EVENT_CLASS_USER = 4,
  AIHC_EVENT_CLASS_DEFAULT = 7,
};

#if !defined(__wasm__)

static FILE *aihc_eventlog_file;
static void *aihc_eventlog_file_lock;
static uint64_t aihc_eventlog_start_ns;
static AihcEventBuffer *aihc_eventlog_buffers[AIHC_EVENT_CAPABILITY_MAX];
static AihcEventBuffer aihc_eventlog_process_buffer;
/* The number of capabilities that have a CAP_CREATE event. */
static uint64_t aihc_eventlog_announced;
/* The capability of the last event of this OS thread, for the user events,
   whose foreign call gives no capability. */
static _Thread_local int64_t aihc_eventlog_thread_capability = -1;

static uint64_t aihc_eventlog_now(void) {
  return aihc_host_monotonic_ns() - aihc_eventlog_start_ns;
}

static uint8_t *aihc_put16(uint8_t *cursor, uint16_t value) {
  cursor[0] = (uint8_t)(value >> 8);
  cursor[1] = (uint8_t)value;
  return cursor + 2;
}

static uint8_t *aihc_put32(uint8_t *cursor, uint32_t value) {
  cursor = aihc_put16(cursor, (uint16_t)(value >> 16));
  return aihc_put16(cursor, (uint16_t)value);
}

static uint8_t *aihc_put64(uint8_t *cursor, uint64_t value) {
  cursor = aihc_put32(cursor, (uint32_t)(value >> 32));
  return aihc_put32(cursor, (uint32_t)value);
}

static uint8_t *aihc_put_bytes(uint8_t *cursor, const void *bytes,
                               size_t length) {
  memcpy(cursor, bytes, length);
  return cursor + length;
}

static void aihc_eventlog_write(const void *bytes, size_t length) {
  if (length != 0 && fwrite(bytes, 1, length, aihc_eventlog_file) != length) {
    aihc_fail("cannot write the eventlog");
  }
}

static void aihc_buffer_lock(AihcEventBuffer *buffer) {
  while (__atomic_exchange_n(&buffer->locked, 1, __ATOMIC_ACQUIRE) != 0) {
    while (__atomic_load_n(&buffer->locked, __ATOMIC_RELAXED) != 0) {
    }
  }
}

static void aihc_buffer_unlock(AihcEventBuffer *buffer) {
  __atomic_store_n(&buffer->locked, 0, __ATOMIC_RELEASE);
}

/* Start a new block: a block marker whose size and end time the flush
   writes. */
static void aihc_buffer_open_block(AihcEventBuffer *buffer) {
  buffer->used = AIHC_EVENT_BLOCK_MARKER_BYTES;
  buffer->last_time = aihc_eventlog_now();
}

/* Write the block of a buffer to the file. The caller holds the buffer. */
static void aihc_buffer_flush(AihcEventBuffer *buffer) {
  if (buffer->used <= AIHC_EVENT_BLOCK_MARKER_BYTES ||
      aihc_eventlog_file == NULL) {
    return;
  }
  uint8_t *cursor = buffer->bytes;
  cursor = aihc_put16(cursor, AIHC_EVENT_BLOCK_MARKER);
  /* The block marker is the first event of its block. */
  uint64_t first_time = buffer->last_time;
  const uint8_t *first = buffer->bytes + AIHC_EVENT_BLOCK_MARKER_BYTES + 2;
  if (buffer->used > AIHC_EVENT_BLOCK_MARKER_BYTES + 10) {
    first_time = 0;
    for (unsigned index = 0; index < 8; ++index) {
      first_time = first_time << 8 | first[index];
    }
  }
  cursor = aihc_put64(cursor, first_time);
  cursor = aihc_put32(cursor, (uint32_t)buffer->used);
  cursor = aihc_put64(cursor, buffer->last_time);
  (void)aihc_put16(cursor, buffer->capability);
  aihc_host_lock_acquire(aihc_eventlog_file_lock);
  aihc_eventlog_write(buffer->bytes, buffer->used);
  aihc_host_lock_release(aihc_eventlog_file_lock);
  aihc_buffer_open_block(buffer);
}

/* Reserve one event of the given payload size and write its type and its
   time. The caller holds the buffer. */
static uint8_t *aihc_buffer_event(AihcEventBuffer *buffer, uint16_t type,
                                  size_t payload) {
  size_t size = 2 + 8 + payload;
  if (buffer->used + size > buffer->capacity) {
    aihc_buffer_flush(buffer);
  }
  uint64_t now = aihc_eventlog_now();
  if (now < buffer->last_time) {
    now = buffer->last_time;
  }
  buffer->last_time = now;
  uint8_t *cursor = buffer->bytes + buffer->used;
  buffer->used += size;
  cursor = aihc_put16(cursor, type);
  return aihc_put64(cursor, now);
}

static void aihc_buffer_init(AihcEventBuffer *buffer, size_t capacity,
                             uint16_t capability) {
  buffer->bytes = malloc(capacity);
  if (buffer->bytes == NULL) {
    aihc_fail("out of memory");
  }
  buffer->capacity = capacity;
  buffer->capability = capability;
  buffer->running = 0;
  buffer->locked = 0;
  aihc_buffer_open_block(buffer);
}

/* The CAP_CREATE and CAPSET_ASSIGN_CAP events of a capability. The caller
   holds the process buffer. */
static void aihc_eventlog_announce_locked(uint64_t index) {
  uint8_t *cursor = aihc_buffer_event(&aihc_eventlog_process_buffer,
                                      AIHC_EVENT_CAP_CREATE, 2);
  (void)aihc_put16(cursor, (uint16_t)index);
  cursor = aihc_buffer_event(&aihc_eventlog_process_buffer,
                             AIHC_EVENT_CAPSET_ASSIGN_CAP, 6);
  cursor = aihc_put32(cursor, AIHC_EVENT_CAPSET);
  (void)aihc_put16(cursor, (uint16_t)index);
}

/* The buffer of a capability, held. A capability that setNumCapabilities
   adds gets its buffer and its CAP_CREATE event here. The result is NULL
   after the end of the eventlog. */
static AihcEventBuffer *aihc_eventlog_acquire(uint64_t index) {
  if (index >= AIHC_EVENT_CAPABILITY_MAX) {
    return NULL;
  }
  AihcEventBuffer *buffer =
      __atomic_load_n(&aihc_eventlog_buffers[index], __ATOMIC_ACQUIRE);
  if (buffer == NULL) {
    aihc_buffer_lock(&aihc_eventlog_process_buffer);
    buffer = aihc_eventlog_buffers[index];
    if (buffer == NULL && aihc_eventlog_file != NULL) {
      buffer = calloc(1, sizeof(*buffer));
      if (buffer == NULL) {
        aihc_fail("out of memory");
      }
      aihc_buffer_init(buffer, AIHC_EVENT_BUFFER_BYTES, (uint16_t)index);
      while (aihc_eventlog_announced <= index) {
        aihc_eventlog_announce_locked(aihc_eventlog_announced++);
      }
      __atomic_store_n(&aihc_eventlog_buffers[index], buffer, __ATOMIC_RELEASE);
    }
    aihc_buffer_unlock(&aihc_eventlog_process_buffer);
    if (buffer == NULL) {
      return NULL;
    }
  }
  aihc_buffer_lock(buffer);
  if (buffer->bytes == NULL) {
    aihc_buffer_unlock(buffer);
    return NULL;
  }
  aihc_eventlog_thread_capability = (int64_t)index;
  return buffer;
}

/* A variable-size event whose payload is a capability set and a text. */
static void aihc_eventlog_capset_text(uint16_t type, const char *text,
                                      size_t length) {
  if (length > AIHC_EVENT_PAYLOAD_MAX - 4) {
    length = AIHC_EVENT_PAYLOAD_MAX - 4;
  }
  uint8_t *cursor =
      aihc_buffer_event(&aihc_eventlog_process_buffer, type, 2 + 4 + length);
  cursor = aihc_put16(cursor, (uint16_t)(4 + length));
  cursor = aihc_put32(cursor, AIHC_EVENT_CAPSET);
  (void)aihc_put_bytes(cursor, text, length);
}

static void aihc_eventlog_capset_word(uint16_t type, uint32_t value) {
  uint8_t *cursor = aihc_buffer_event(&aihc_eventlog_process_buffer, type, 8);
  cursor = aihc_put32(cursor, AIHC_EVENT_CAPSET);
  (void)aihc_put32(cursor, value);
}

typedef struct {
  uint16_t type;
  /* The payload size, or AIHC_EVENT_VARIABLE. */
  uint16_t size;
  const char *description;
} AihcEventType;

static const AihcEventType aihc_event_types[] = {
    {AIHC_EVENT_CREATE_THREAD, 4, "Create thread"},
    {AIHC_EVENT_RUN_THREAD, 4, "Run thread"},
    {AIHC_EVENT_STOP_THREAD, 10, "Stop thread"},
    {AIHC_EVENT_MIGRATE_THREAD, 6, "Migrate thread"},
    {AIHC_EVENT_GC_START, 0, "Starting GC"},
    {AIHC_EVENT_GC_END, 0, "Finished GC"},
    {AIHC_EVENT_REQUEST_SEQ_GC, 0, "Request sequential GC"},
    {AIHC_EVENT_REQUEST_PAR_GC, 0, "Request parallel GC"},
    {AIHC_EVENT_BLOCK_MARKER, 14, "Block marker"},
    {AIHC_EVENT_USER_MSG, AIHC_EVENT_VARIABLE, "User message"},
    {AIHC_EVENT_CAPSET_CREATE, 6, "Create capability set"},
    {AIHC_EVENT_CAPSET_DELETE, 4, "Delete capability set"},
    {AIHC_EVENT_CAPSET_ASSIGN_CAP, 6, "Add capability to capability set"},
    {AIHC_EVENT_CAPSET_REMOVE_CAP, 6, "Remove capability from capability set"},
    {AIHC_EVENT_RTS_IDENTIFIER, AIHC_EVENT_VARIABLE, "RTS name and version"},
    {AIHC_EVENT_PROGRAM_ARGS, AIHC_EVENT_VARIABLE, "Program arguments"},
    {AIHC_EVENT_OSPROCESS_PID, 8, "Process ID"},
    {AIHC_EVENT_OSPROCESS_PPID, 8, "Parent process ID"},
    {AIHC_EVENT_WALL_CLOCK_TIME, 16, "Wall clock time"},
    {AIHC_EVENT_CAP_CREATE, 2, "Create capability"},
    {AIHC_EVENT_CAP_DELETE, 2, "Delete capability"},
    {AIHC_EVENT_HEAP_ALLOCATED, 12, "Total heap mem ever allocated"},
    {AIHC_EVENT_HEAP_SIZE, 12,
     "Current heap size (number of allocated mblocks)"},
    {AIHC_EVENT_HEAP_LIVE, 12, "Current heap live data"},
    {AIHC_EVENT_HEAP_INFO_GHC, 38, "Heap static parameters"},
    {AIHC_EVENT_GC_STATS_GHC, 58, "GC statistics"},
    {AIHC_EVENT_GC_GLOBAL_SYNC, 0, "Synchronise stop-the-world GC"},
    {AIHC_EVENT_USER_MARKER, AIHC_EVENT_VARIABLE, "User marker"},
    {AIHC_EVENT_IPE, AIHC_EVENT_VARIABLE, "An IPE entry"},
    {AIHC_EVENT_USER_BINARY_MSG, AIHC_EVENT_VARIABLE, "User binary message"},
};

static void aihc_eventlog_write_header(void) {
  size_t capacity = 64;
  size_t count = sizeof(aihc_event_types) / sizeof(aihc_event_types[0]);
  for (size_t index = 0; index < count; ++index) {
    capacity += 20 + strlen(aihc_event_types[index].description);
  }
  uint8_t *header = malloc(capacity);
  if (header == NULL) {
    aihc_fail("out of memory");
  }
  uint8_t *cursor = header;
  cursor = aihc_put32(cursor, AIHC_EVENT_HEADER_BEGIN);
  cursor = aihc_put32(cursor, AIHC_EVENT_HET_BEGIN);
  for (size_t index = 0; index < count; ++index) {
    const AihcEventType *type = &aihc_event_types[index];
    size_t length = strlen(type->description);
    cursor = aihc_put32(cursor, AIHC_EVENT_ET_BEGIN);
    cursor = aihc_put16(cursor, type->type);
    cursor = aihc_put16(cursor, type->size);
    cursor = aihc_put32(cursor, (uint32_t)length);
    cursor = aihc_put_bytes(cursor, type->description, length);
    /* No extra information. */
    cursor = aihc_put32(cursor, 0);
    cursor = aihc_put32(cursor, AIHC_EVENT_ET_END);
  }
  cursor = aihc_put32(cursor, AIHC_EVENT_HET_END);
  cursor = aihc_put32(cursor, AIHC_EVENT_HEADER_END);
  cursor = aihc_put32(cursor, AIHC_EVENT_DATA_BEGIN);
  aihc_eventlog_write(header, (size_t)(cursor - header));
  free(header);
}

/* The default file: the last part of the program name, and .eventlog. */
static char *aihc_eventlog_default_path(void) {
  int64_t size = aihc_program_arguments_size();
  char *arguments = malloc(size > 0 ? (size_t)size : 1);
  if (arguments == NULL) {
    aihc_fail("out of memory");
  }
  const char *name = "aihc";
  if (size > 0 && aihc_program_arguments_copy(arguments, size) == size &&
      arguments[0] != 0) {
    name = arguments;
    for (const char *cursor = arguments; *cursor != 0; ++cursor) {
      if (*cursor == '/') {
        name = cursor + 1;
      }
    }
  }
  size_t size_bytes = strlen(name) + sizeof(".eventlog");
  char *path = malloc(size_bytes);
  if (path == NULL) {
    aihc_fail("out of memory");
  }
  (void)snprintf(path, size_bytes, "%s.eventlog", name);
  free(arguments);
  return path;
}

/* Append a text and its final zero, cut to the room that is left. */
static uint8_t *aihc_eventlog_put_text(uint8_t *cursor, const uint8_t *end,
                                       const char *text) {
  size_t length = strlen(text);
  if (end <= cursor) {
    return cursor;
  }
  if (length > (size_t)(end - cursor) - 1) {
    length = (size_t)(end - cursor) - 1;
  }
  cursor = aihc_put_bytes(cursor, text, length);
  *cursor = 0;
  return cursor + 1;
}

/* One IPE event for each entry of the info table map, in the format of
   GHC: the info table address, then the table name, the closure type, the
   type, the label, the module, and the source location, each a text with a
   final zero. The source location is the file, a colon, and the span. The
   caller holds the process buffer. */
static void aihc_eventlog_info_sources_locked(void) {
  size_t count = aihc_info_source_count();
  for (size_t index = 0; index < count; ++index) {
    const AihcInfoSource *source = aihc_info_source_at(index);
    char closure_type[24];
    char location[1024];
    char span[64];
    (void)snprintf(closure_type, sizeof(closure_type), "%lld",
                   (long long)aihc_info_source_closure_type(source));
    (void)aihc_info_source_span(source, span, sizeof(span));
    (void)snprintf(location, sizeof(location), "%s:%s",
                   aihc_info_source_text(source, AIHC_INFO_SOURCE_FILE), span);
    const char *texts[] = {
        aihc_info_source_text(source, AIHC_INFO_SOURCE_LABEL),
        closure_type,
        "",
        aihc_info_source_text(source, AIHC_INFO_SOURCE_NAME),
        aihc_info_source_text(source, AIHC_INFO_SOURCE_MODULE),
        location,
    };
    size_t payload = 8;
    for (size_t text = 0; text < sizeof(texts) / sizeof(texts[0]); ++text) {
      payload += strlen(texts[text]) + 1;
    }
    if (payload > AIHC_EVENT_IPE_PAYLOAD_MAX) {
      payload = AIHC_EVENT_IPE_PAYLOAD_MAX;
    }
    uint8_t *cursor = aihc_buffer_event(&aihc_eventlog_process_buffer,
                                        AIHC_EVENT_IPE, 2 + payload);
    cursor = aihc_put16(cursor, (uint16_t)payload);
    const uint8_t *end = cursor + payload;
    cursor = aihc_put64(cursor, (uint64_t)(uintptr_t)source->entry->info);
    for (size_t text = 0; text < sizeof(texts) / sizeof(texts[0]); ++text) {
      cursor = aihc_eventlog_put_text(cursor, end, texts[text]);
    }
    /* A cut payload ends with zeros. */
    while (cursor < end) {
      *cursor++ = 0;
    }
  }
}

/* The process events at the start: the capability set, the runtime name,
   the program arguments, the process IDs, and the clock. */
static void aihc_eventlog_process_start(const AihcMachine *machine) {
  AihcEventBuffer *buffer = &aihc_eventlog_process_buffer;
  aihc_buffer_lock(buffer);
  uint8_t *cursor = aihc_buffer_event(buffer, AIHC_EVENT_CAPSET_CREATE, 6);
  cursor = aihc_put32(cursor, AIHC_EVENT_CAPSET);
  (void)aihc_put16(cursor, AIHC_CAPSET_TYPE_OSPROCESS);
  static const char identifier[] = "AIHC rts";
  aihc_eventlog_capset_text(AIHC_EVENT_RTS_IDENTIFIER, identifier,
                            sizeof(identifier) - 1);
  int64_t size = aihc_program_arguments_size();
  if (size > 0) {
    char *arguments = malloc((size_t)size);
    if (arguments == NULL) {
      aihc_fail("out of memory");
    }
    if (aihc_program_arguments_copy(arguments, size) == size) {
      aihc_eventlog_capset_text(AIHC_EVENT_PROGRAM_ARGS, arguments,
                                (size_t)size);
    }
    free(arguments);
  }
  aihc_eventlog_capset_word(AIHC_EVENT_OSPROCESS_PID, (uint32_t)getpid());
  aihc_eventlog_capset_word(AIHC_EVENT_OSPROCESS_PPID, (uint32_t)getppid());
  struct timespec now;
  if (clock_gettime(CLOCK_REALTIME, &now) == 0) {
    cursor = aihc_buffer_event(buffer, AIHC_EVENT_WALL_CLOCK_TIME, 16);
    cursor = aihc_put32(cursor, AIHC_EVENT_CAPSET);
    cursor = aihc_put64(cursor, (uint64_t)now.tv_sec);
    (void)aihc_put32(cursor, (uint32_t)now.tv_nsec);
  }
  while (aihc_eventlog_announced < machine->capability_count &&
         aihc_eventlog_announced < AIHC_EVENT_CAPABILITY_MAX) {
    aihc_eventlog_announce_locked(aihc_eventlog_announced++);
  }
  /* The heap parameters. The runtime has three generations: the nursery,
     gen1, and gen2. It has no megablocks, thus the block size is the size
     of a nursery block in both fields. */
  const AihcCapability *first = machine->capabilities[0];
  cursor = aihc_buffer_event(buffer, AIHC_EVENT_HEAP_INFO_GHC, 38);
  cursor = aihc_put32(cursor, AIHC_EVENT_CAPSET);
  cursor = aihc_put16(cursor, 3);
  cursor = aihc_put64(
      cursor, machine->heap_limit_enabled ? machine->heap_max_bytes : 0);
  cursor = aihc_put64(cursor, first->nursery_bytes);
  cursor = aihc_put64(cursor, first->nursery_block_bytes);
  (void)aihc_put64(cursor, first->nursery_block_bytes);
  aihc_eventlog_info_sources_locked();
  /* The process events go to the file at once, so they come before the
     events of the capabilities. */
  aihc_buffer_flush(buffer);
  aihc_buffer_unlock(buffer);
}

void aihc_eventlog_start(AihcMachine *machine) {
  if (!aihc_eventlog_requested || aihc_eventlog_file != NULL) {
    return;
  }
  aihc_eventlog_start_ns = aihc_host_monotonic_ns();
  if (aihc_eventlog_path == NULL) {
    aihc_eventlog_path = aihc_eventlog_default_path();
  }
  aihc_eventlog_file = fopen(aihc_eventlog_path, "wb");
  if (aihc_eventlog_file == NULL) {
    aihc_fail("cannot open the eventlog file");
  }
  aihc_eventlog_file_lock = aihc_host_lock_new();
  aihc_buffer_init(&aihc_eventlog_process_buffer,
                   AIHC_EVENT_PROCESS_BUFFER_BYTES, AIHC_EVENT_NO_CAPABILITY);
  aihc_eventlog_write_header();
  aihc_eventlog_process_start(machine);
  aihc_eventlog_scheduler_enabled =
      (aihc_eventlog_classes & AIHC_EVENT_CLASS_SCHEDULER) != 0;
  aihc_eventlog_gc_enabled = (aihc_eventlog_classes & AIHC_EVENT_CLASS_GC) != 0;
  aihc_eventlog_user_enabled =
      (aihc_eventlog_classes & AIHC_EVENT_CLASS_USER) != 0;
  RtsFlags.TraceFlags.scheduler = aihc_eventlog_scheduler_enabled != 0;
  RtsFlags.TraceFlags.gc = aihc_eventlog_gc_enabled != 0;
  RtsFlags.TraceFlags.user = aihc_eventlog_user_enabled != 0;
}

/* Write each buffer and close the file. A worker that still runs finds its
   buffer closed and drops its events. */
static void aihc_eventlog_flush_all(int close) {
  if (aihc_eventlog_file == NULL) {
    return;
  }
  for (uint64_t index = 0; index < AIHC_EVENT_CAPABILITY_MAX; ++index) {
    AihcEventBuffer *buffer =
        __atomic_load_n(&aihc_eventlog_buffers[index], __ATOMIC_ACQUIRE);
    if (buffer == NULL) {
      continue;
    }
    aihc_buffer_lock(buffer);
    if (buffer->bytes != NULL) {
      aihc_buffer_flush(buffer);
      if (close) {
        free(buffer->bytes);
        buffer->bytes = NULL;
      }
    }
    aihc_buffer_unlock(buffer);
  }
  AihcEventBuffer *process = &aihc_eventlog_process_buffer;
  aihc_buffer_lock(process);
  aihc_buffer_flush(process);
  aihc_host_lock_acquire(aihc_eventlog_file_lock);
  if (close) {
    uint8_t end[2];
    (void)aihc_put16(end, AIHC_EVENT_DATA_END);
    aihc_eventlog_write(end, sizeof(end));
    if (fclose(aihc_eventlog_file) != 0) {
      aihc_fail("cannot write the eventlog");
    }
    aihc_eventlog_file = NULL;
  } else if (fflush(aihc_eventlog_file) != 0) {
    aihc_fail("cannot write the eventlog");
  }
  aihc_host_lock_release(aihc_eventlog_file_lock);
  aihc_buffer_unlock(process);
}

void aihc_eventlog_finish(void) {
  if (aihc_eventlog_file == NULL) {
    return;
  }
  aihc_eventlog_scheduler_enabled = 0;
  aihc_eventlog_gc_enabled = 0;
  aihc_eventlog_user_enabled = 0;
  RtsFlags.TraceFlags = (AihcTraceFlags){0};
  aihc_eventlog_flush_all(1);
}

void aihc_eventlog_flush(void) { aihc_eventlog_flush_all(0); }

void aihc_eventlog_create_thread(AihcCapability *capability,
                                 const AihcThread *thread) {
  AihcEventBuffer *buffer = aihc_eventlog_acquire(capability->index);
  if (buffer != NULL) {
    uint8_t *cursor = aihc_buffer_event(buffer, AIHC_EVENT_CREATE_THREAD, 4);
    (void)aihc_put32(cursor, (uint32_t)thread->id);
    aihc_buffer_unlock(buffer);
  }
}

void aihc_eventlog_run_thread(AihcCapability *capability,
                              const AihcThread *thread) {
  AihcEventBuffer *buffer = aihc_eventlog_acquire(capability->index);
  if (buffer != NULL) {
    uint8_t *cursor = aihc_buffer_event(buffer, AIHC_EVENT_RUN_THREAD, 4);
    (void)aihc_put32(cursor, (uint32_t)thread->id);
    buffer->running = thread->id;
    aihc_buffer_unlock(buffer);
  }
}

/* The GHC stop status of a thread that leaves its capability. */
static uint16_t aihc_eventlog_stop_status(const AihcThread *thread) {
  switch (thread->blocked_kind) {
  case AIHC_BLOCKED_NONE:
    return AIHC_STOP_THREAD_YIELDING;
  case AIHC_BLOCKED_MVAR:
    return AIHC_STOP_BLOCKED_ON_MVAR;
  case AIHC_BLOCKED_BLACKHOLE:
    return AIHC_STOP_BLOCKED_ON_BLACKHOLE;
  case AIHC_BLOCKED_STM:
    return AIHC_STOP_BLOCKED_ON_STM;
  case AIHC_BLOCKED_THROW_TO:
    return AIHC_STOP_BLOCKED_ON_MSG_THROW_TO;
  case AIHC_BLOCKED_FINISHED:
    return AIHC_STOP_THREAD_FINISHED;
  default:
    return AIHC_STOP_THREAD_BLOCKED;
  }
}

static void aihc_eventlog_stop_with(AihcCapability *capability,
                                    const AihcThread *thread, uint16_t status) {
  AihcEventBuffer *buffer = aihc_eventlog_acquire(capability->index);
  if (buffer == NULL) {
    return;
  }
  /* A thread stops once after each run. */
  if (buffer->running == thread->id) {
    uint8_t *cursor = aihc_buffer_event(buffer, AIHC_EVENT_STOP_THREAD, 10);
    cursor = aihc_put32(cursor, (uint32_t)thread->id);
    cursor = aihc_put16(cursor, status);
    (void)aihc_put32(cursor, 0);
    buffer->running = 0;
  }
  aihc_buffer_unlock(buffer);
}

void aihc_eventlog_stop_thread(AihcCapability *capability,
                               const AihcThread *thread) {
  aihc_eventlog_stop_with(capability, thread,
                          aihc_eventlog_stop_status(thread));
}

void aihc_eventlog_foreign_call(AihcCapability *capability,
                                const AihcThread *thread) {
  aihc_eventlog_stop_with(capability, thread, AIHC_STOP_FOREIGN_CALL);
}

void aihc_eventlog_migrate_thread(AihcCapability *capability,
                                  const AihcThread *thread, uint64_t target) {
  AihcEventBuffer *buffer = aihc_eventlog_acquire(capability->index);
  if (buffer != NULL) {
    uint8_t *cursor = aihc_buffer_event(buffer, AIHC_EVENT_MIGRATE_THREAD, 6);
    cursor = aihc_put32(cursor, (uint32_t)thread->id);
    (void)aihc_put16(cursor, (uint16_t)target);
    aihc_buffer_unlock(buffer);
  }
}

void aihc_eventlog_gc_start(AihcCapability *capability, int global) {
  AihcEventBuffer *buffer = aihc_eventlog_acquire(capability->index);
  if (buffer == NULL) {
    return;
  }
  if (global) {
    (void)aihc_buffer_event(buffer, AIHC_EVENT_REQUEST_PAR_GC, 0);
    (void)aihc_buffer_event(buffer, AIHC_EVENT_GC_GLOBAL_SYNC, 0);
  }
  (void)aihc_buffer_event(buffer, AIHC_EVENT_GC_START, 0);
  aihc_buffer_unlock(buffer);
}

void aihc_eventlog_gc_end(AihcCapability *capability, unsigned generation,
                          uint64_t copied_bytes) {
  AihcEventBuffer *buffer = aihc_eventlog_acquire(capability->index);
  if (buffer == NULL) {
    return;
  }
  AihcMachine *machine = capability->machine;
  (void)aihc_buffer_event(buffer, AIHC_EVENT_GC_END, 0);
  /* The payload of GHC 8 and later: the capability set, the generation, the
     copied, slop, and fragmentation bytes, the collector thread count, and
     the largest, total, and balanced copied bytes of a thread. This
     collector copies on one thread. */
  uint8_t *cursor = aihc_buffer_event(buffer, AIHC_EVENT_GC_STATS_GHC, 58);
  cursor = aihc_put32(cursor, AIHC_EVENT_CAPSET);
  cursor = aihc_put16(cursor, (uint16_t)generation);
  cursor = aihc_put64(cursor, copied_bytes);
  cursor = aihc_put64(cursor, 0);
  cursor = aihc_put64(cursor, 0);
  cursor = aihc_put32(cursor, 1);
  cursor = aihc_put64(cursor, copied_bytes);
  cursor = aihc_put64(cursor, copied_bytes);
  (void)aihc_put64(cursor, copied_bytes);
  /* The counters of other capabilities can change during a local
     collection. Each read is atomic, and the sum is an estimate. */
  uint64_t allocated = 0;
  uint64_t nurseries = 0;
  for (uint64_t index = 0; index < machine->capability_count; ++index) {
    AihcCapability *each = machine->capabilities[index];
    allocated += __atomic_load_n(&each->heap_allocated_bytes, __ATOMIC_RELAXED);
    nurseries += __atomic_load_n(&each->nursery_bytes, __ATOMIC_RELAXED);
  }
  uint64_t live = __atomic_load_n(&machine->heap_live_bytes, __ATOMIC_RELAXED);
  cursor = aihc_buffer_event(buffer, AIHC_EVENT_HEAP_ALLOCATED, 12);
  cursor = aihc_put32(cursor, AIHC_EVENT_CAPSET);
  (void)aihc_put64(cursor, allocated);
  /* The heap size is the live data and the nurseries. */
  cursor = aihc_buffer_event(buffer, AIHC_EVENT_HEAP_SIZE, 12);
  cursor = aihc_put32(cursor, AIHC_EVENT_CAPSET);
  (void)aihc_put64(cursor, live + nurseries);
  cursor = aihc_buffer_event(buffer, AIHC_EVENT_HEAP_LIVE, 12);
  cursor = aihc_put32(cursor, AIHC_EVENT_CAPSET);
  (void)aihc_put64(cursor, live);
  aihc_buffer_unlock(buffer);
}

/* A user message, marker or binary message. A message or a marker is UTF-8
   text. A binary message can hold any bytes. */
static void aihc_eventlog_user(uint16_t type, const void *text,
                               int64_t length) {
  if (!aihc_eventlog_user_enabled || length < 0) {
    return;
  }
  size_t size = (size_t)length;
  if (size > AIHC_EVENT_PAYLOAD_MAX - 2) {
    size = AIHC_EVENT_PAYLOAD_MAX - 2;
  }
  int64_t index = aihc_eventlog_thread_capability;
  AihcEventBuffer *buffer =
      index < 0 ? NULL : aihc_eventlog_acquire((uint64_t)index);
  if (buffer == NULL) {
    buffer = &aihc_eventlog_process_buffer;
    aihc_buffer_lock(buffer);
    if (aihc_eventlog_file == NULL) {
      aihc_buffer_unlock(buffer);
      return;
    }
  }
  uint8_t *cursor = aihc_buffer_event(buffer, type, 2 + size);
  cursor = aihc_put16(cursor, (uint16_t)size);
  (void)aihc_put_bytes(cursor, text, size);
  aihc_buffer_unlock(buffer);
}

void aihc_eventlog_user_message(const char *text, int64_t length) {
  aihc_eventlog_user(AIHC_EVENT_USER_MSG, text, length);
}

void aihc_eventlog_user_marker(const char *text, int64_t length) {
  aihc_eventlog_user(AIHC_EVENT_USER_MARKER, text, length);
}

void aihc_eventlog_user_binary(const void *bytes, int64_t length) {
  aihc_eventlog_user(AIHC_EVENT_USER_BINARY_MSG, bytes, length);
}

#else

/* The wasm hosts have no eventlog. */
void aihc_eventlog_start(AihcMachine *machine) {
  (void)machine;
  if (aihc_eventlog_requested) {
    aihc_fail("this host has no eventlog");
  }
}
void aihc_eventlog_finish(void) {}
void aihc_eventlog_flush(void) {}
void aihc_eventlog_create_thread(AihcCapability *capability,
                                 const AihcThread *thread) {
  (void)capability;
  (void)thread;
}
void aihc_eventlog_run_thread(AihcCapability *capability,
                              const AihcThread *thread) {
  (void)capability;
  (void)thread;
}
void aihc_eventlog_stop_thread(AihcCapability *capability,
                               const AihcThread *thread) {
  (void)capability;
  (void)thread;
}
void aihc_eventlog_foreign_call(AihcCapability *capability,
                                const AihcThread *thread) {
  (void)capability;
  (void)thread;
}
void aihc_eventlog_migrate_thread(AihcCapability *capability,
                                  const AihcThread *thread, uint64_t target) {
  (void)capability;
  (void)thread;
  (void)target;
}
void aihc_eventlog_gc_start(AihcCapability *capability, int global) {
  (void)capability;
  (void)global;
}
void aihc_eventlog_gc_end(AihcCapability *capability, unsigned generation,
                          uint64_t copied_bytes) {
  (void)capability;
  (void)generation;
  (void)copied_bytes;
}
void aihc_eventlog_user_message(const char *text, int64_t length) {
  (void)text;
  (void)length;
}
void aihc_eventlog_user_marker(const char *text, int64_t length) {
  (void)text;
  (void)length;
}
void aihc_eventlog_user_binary(const void *bytes, int64_t length) {
  (void)bytes;
  (void)length;
}

#endif

int64_t aihc_eventlog_user_active(void) {
  return __atomic_load_n(&aihc_eventlog_user_enabled, __ATOMIC_RELAXED);
}

AihcRtsFlags RtsFlags;

/* The -l option: an optional list of event classes. The option parser
   calls this with the text after -l. */
void aihc_eventlog_request(const char *classes) {
  aihc_eventlog_requested = 1;
  /* As in GHC, the list starts from the default classes. A letter adds
     its class, and a minus sign before a letter removes it. */
  int classes_value = AIHC_EVENT_CLASS_DEFAULT;
  for (const char *cursor = classes; *cursor != 0; ++cursor) {
    int remove = 0;
    if (*cursor == '-') {
      remove = 1;
      ++cursor;
    }
    int bit;
    switch (*cursor) {
    case 's':
      bit = AIHC_EVENT_CLASS_SCHEDULER;
      break;
    case 'g':
      bit = AIHC_EVENT_CLASS_GC;
      break;
    case 'u':
      bit = AIHC_EVENT_CLASS_USER;
      break;
    case 'a':
      bit = AIHC_EVENT_CLASS_DEFAULT;
      break;
    /* Sparks, futures, ticky counters, and the nonmoving collector: this
       runtime has no such events. */
    case 'p':
    case 'f':
    case 'T':
    case 'n':
      bit = 0;
      break;
    default:
      aihc_fail("unknown event class in RTS option -l");
    }
    classes_value = remove ? classes_value & ~bit : classes_value | bit;
  }
  aihc_eventlog_classes = classes_value;
}

/* The -ol<file> option. The text belongs to the argument buffer, thus the
   runtime keeps a copy. */
void aihc_eventlog_set_path(const char *path) {
  if (*path == 0) {
    aihc_fail("missing file for RTS option -ol");
  }
  size_t length = strlen(path);
  char *copy = malloc(length + 1);
  if (copy == NULL) {
    aihc_fail("out of memory");
  }
  memcpy(copy, path, length + 1);
  free(aihc_eventlog_path);
  aihc_eventlog_path = copy;
}
