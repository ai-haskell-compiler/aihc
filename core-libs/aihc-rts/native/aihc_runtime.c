#include "aihc_runtime.h"
#include "aihc_runtime_internal.h"

#include <errno.h>
#include <stddef.h>
#include <stdlib.h>
#include <string.h>

/* Match the offsets in aihc_constants.lir on both pointer widths. */
_Static_assert(offsetof(AihcCapability, machine) == 0 * sizeof(void *),
               "capability machine ABI");
_Static_assert(offsetof(AihcCapability, exit_code) == 1 * sizeof(void *),
               "capability exit_code ABI");
_Static_assert(offsetof(AihcCapability, heap_next) == 2 * sizeof(void *),
               "capability heap_next ABI");
_Static_assert(offsetof(AihcCapability, heap_limit) == 3 * sizeof(void *),
               "capability heap_limit ABI");
_Static_assert(offsetof(AihcCapability, stack_next) == 4 * sizeof(void *),
               "capability stack_next ABI");
_Static_assert(offsetof(AihcCapability, heap_start) == 5 * sizeof(void *),
               "capability heap_start ABI");
_Static_assert(offsetof(AihcCapability, current_thread) == 6 * sizeof(void *),
               "capability current_thread ABI");
_Static_assert(offsetof(AihcCapability, nursery_bytes) ==
                   6 * sizeof(void *) + 8,
               "capability nursery_bytes ABI");
_Static_assert(offsetof(AihcCapability, pause_top) == 6 * sizeof(void *) + 16,
               "capability pause_top ABI");
_Static_assert(offsetof(AihcCapability, profile_code) ==
                   7 * sizeof(void *) + 16,
               "capability profile_code ABI");
_Static_assert(offsetof(AihcCapability, profile_frame) ==
                   8 * sizeof(void *) + 16,
               "capability profile_frame ABI");
_Static_assert(offsetof(AihcCapability, stack_limit) == 9 * sizeof(void *) + 16,
               "capability stack_limit ABI");
_Static_assert(offsetof(AihcCapability, index) == 10 * sizeof(void *) + 16,
               "capability index ABI");
_Static_assert(offsetof(AihcCapability, replay_slots) ==
                   10 * sizeof(void *) + 24,
               "capability replay_slots ABI");

/* Five words, five bytes, one byte of padding, and a two-byte constructor
   index, rounded up to a word. This matches
   @AIHC_INFO_BYTES in aihc_constants.lir. */
_Static_assert(sizeof(AihcInfo) == 4 * sizeof(void *) + 8,
               "info-table size ABI");
_Static_assert(_Alignof(AihcInfo) >= 4, "info tables need two header tag bits");

#if UINTPTR_MAX == UINT64_MAX
_Static_assert(offsetof(AihcInfo, field_is_pointer) == 8,
               "info-table bitmap ABI");
_Static_assert(offsetof(AihcInfo, backend_entry) == 16,
               "info-table backend-entry ABI");
_Static_assert(offsetof(AihcInfo, srt) == 24, "info-table SRT ABI");
_Static_assert(offsetof(AihcInfo, field_count) == 32,
               "info-table field-count ABI");
_Static_assert(offsetof(AihcInfo, remaining_arity) == 34,
               "info-table remaining-arity ABI");
_Static_assert(offsetof(AihcInfo, frame_kind) == 35,
               "info-table frame-kind ABI");
_Static_assert(offsetof(AihcInfo, object_kind) == 37,
               "info-table object-kind ABI");
_Static_assert(offsetof(AihcInfo, needs_eval) == 36,
               "info-table needs-eval ABI");
_Static_assert(offsetof(AihcInfo, constructor_index) == 38,
               "info-table constructor-index ABI");
_Static_assert(sizeof(AihcInfo) == 40, "info-table size ABI");
_Static_assert(offsetof(AihcInfoWithNext, next) == 40, "info-table next ABI");
_Static_assert(offsetof(AihcSrt, object_count) == 8, "SRT object-count ABI");
_Static_assert(offsetof(AihcSrt, child_count) == 12, "SRT child-count ABI");
_Static_assert(offsetof(AihcSrt, entries) == 16, "SRT entries ABI");
_Static_assert(offsetof(AihcResume, kind) == 0, "resume kind ABI");
_Static_assert(offsetof(AihcResume, function) == 8, "resume function ABI");
_Static_assert(offsetof(AihcResume, continuation) == 16,
               "resume continuation ABI");
_Static_assert(offsetof(AihcResume, value) == 24, "resume value ABI");
_Static_assert(offsetof(AihcResume, count) == 32, "resume count ABI");
_Static_assert(offsetof(AihcThread, id) == 8, "thread identifier ABI");
_Static_assert(offsetof(AihcStableName, value) == 8, "stable-name value ABI");
_Static_assert(offsetof(AihcStableName, hash) == 16, "stable-name hash ABI");
_Static_assert(offsetof(AihcStableName, next) == 24, "stable-name next ABI");
_Static_assert(sizeof(AihcStableName) == 32, "stable-name size ABI");
_Static_assert(offsetof(AihcMVar, full) == 8, "MVar full-flag ABI");
_Static_assert(offsetof(AihcMVar, value) == 16, "MVar value ABI");
#elif UINTPTR_MAX == UINT32_MAX
_Static_assert(offsetof(AihcInfo, field_is_pointer) == 4,
               "info-table bitmap ABI");
_Static_assert(offsetof(AihcInfo, backend_entry) == 8,
               "info-table backend-entry ABI");
_Static_assert(offsetof(AihcInfo, srt) == 12, "info-table SRT ABI");
_Static_assert(offsetof(AihcInfo, field_count) == 16,
               "info-table field-count ABI");
_Static_assert(offsetof(AihcInfo, remaining_arity) == 18,
               "info-table remaining-arity ABI");
_Static_assert(offsetof(AihcInfo, frame_kind) == 19,
               "info-table frame-kind ABI");
_Static_assert(offsetof(AihcInfo, object_kind) == 21,
               "info-table object-kind ABI");
_Static_assert(offsetof(AihcInfo, needs_eval) == 20,
               "info-table needs-eval ABI");
_Static_assert(offsetof(AihcInfo, constructor_index) == 22,
               "info-table constructor-index ABI");
_Static_assert(sizeof(AihcInfo) == 24, "info-table size ABI");
_Static_assert(offsetof(AihcInfoWithNext, next) == 24, "info-table next ABI");
_Static_assert(offsetof(AihcSrt, object_count) == 4, "SRT object-count ABI");
_Static_assert(offsetof(AihcSrt, child_count) == 8, "SRT child-count ABI");
_Static_assert(offsetof(AihcSrt, entries) == 12, "SRT entries ABI");
_Static_assert(offsetof(AihcResume, kind) == 0, "resume kind ABI");
_Static_assert(offsetof(AihcResume, function) == 8, "resume function ABI");
_Static_assert(offsetof(AihcResume, continuation) == 12,
               "resume continuation ABI");
_Static_assert(offsetof(AihcResume, value) == 16, "resume value ABI");
_Static_assert(offsetof(AihcResume, count) == 24, "resume count ABI");
_Static_assert(offsetof(AihcThread, id) == 8, "thread identifier ABI");
_Static_assert(offsetof(AihcStableName, value) == 8, "stable-name value ABI");
_Static_assert(offsetof(AihcStableName, hash) == 16, "stable-name hash ABI");
_Static_assert(offsetof(AihcMVar, full) == 8, "MVar full-flag ABI");
_Static_assert(offsetof(AihcMVar, value) == 16, "MVar value ABI");
_Static_assert(offsetof(AihcStableName, next) == 24, "stable-name next ABI");
_Static_assert(sizeof(AihcStableName) == 32, "stable-name size ABI");
#endif

/* Copy the record to fixed-width slots, then release its object references. */
void aihc_lir_take_resume(AihcCapability *capability, AihcResume *resume,
                          uint64_t *slots) {
  /* The schedule cleared the stack pointer, so the resumption sets it after
     its top frame. A continuation is the top frame of the thread. An
     application returns to its continuation, and a raise unwinds from it,
     so that frame is the top frame for both. */
  if (resume->kind == AIHC_RESUME_CONTINUE) {
    aihc_stack_resume_after(capability, resume->function);
  } else if (resume->continuation != NULL) {
    aihc_stack_resume_after(capability, resume->continuation);
  }
  /* aihc_lir_resume loads the stack pointer and not the stack limit. */
  aihc_stack_set_limit(capability);
  slots[0] = resume->kind;
  slots[1] = (uintptr_t)resume->function;
  slots[2] = (uintptr_t)resume->continuation;
  slots[3] = resume->value;
  slots[4] = resume->count;
  memset(resume, 0, sizeof(*resume));
}

_Noreturn void aihc_fail(const char *message) { aihc_host_fail(message); }

static const AihcResume *aihc_schedule(AihcCapability *capability);
static void aihc_try_deliver_locked(AihcCapability *capability,
                                    AihcThread *thread);
static void aihc_cancel_wait_locked(AihcCapability *capability,
                                    AihcThread *thread);
static int aihc_take_interrupt(AihcCapability *capability, AihcThread *current);
static const AihcResume *aihc_select_or_raise(AihcCapability *capability,
                                              AihcThread *thread);
static void aihc_workers_start(AihcCapability *capability);

/* aihc_lir_eval reads the needs_eval byte of a thunk table through a header
   with bit zero. The load gives the object kind, which must then select the
   case that follows field zero. */
_Static_assert(offsetof(AihcInfo, object_kind) ==
                   offsetof(AihcInfo, needs_eval) + 1,
               "object-kind position for a header with bit zero");
_Static_assert((int)AIHC_OBJECT_THUNK == (int)AIHC_NEEDS_EVAL_FOLLOW,
               "object kind of a thunk with bit zero");

/* aihc_helpers.lir defines the indirection table, because the update of a
   thunk without waiters writes it there. */
extern const AihcInfo aihc_indirection_info;
extern const AihcInfo aihc_lir_chunk_forward_info;
static const AihcInfo aihc_io_request_info = {
    .object_kind = AIHC_OBJECT_IO_REQUEST,
};
static const AihcInfo aihc_thread_info = {
    .frame_kind = AIHC_FRAME_NONE,
    .needs_eval = AIHC_NEEDS_EVAL_OWNER,
    .object_kind = AIHC_OBJECT_THREAD,
    .constructor_index = AIHC_INFO_NOT_VALUE_INDEX,
};
static const AihcInfo aihc_blackhole_waiter_info = {
    .object_kind = AIHC_OBJECT_BLACKHOLE_WAITER,
};
static const AihcInfo aihc_blackhole_queue_info = {
    .needs_eval = AIHC_NEEDS_EVAL_OWNER,
    .object_kind = AIHC_OBJECT_BLACKHOLE_QUEUE,
    .constructor_index = AIHC_INFO_NOT_VALUE_INDEX,
};
static const AihcInfo aihc_mvar_info = {
    .object_kind = AIHC_OBJECT_MVAR,
};
static const AihcInfo aihc_mvar_waiter_info = {
    .object_kind = AIHC_OBJECT_MVAR_WAITER,
};
static const AihcInfo aihc_transaction_info = {
    .object_kind = AIHC_OBJECT_TRANSACTION,
};
static const AihcInfo aihc_transaction_write_info = {
    .object_kind = AIHC_OBJECT_TRANSACTION_WRITE,
};
static const AihcInfo aihc_transaction_timer_info = {
    .object_kind = AIHC_OBJECT_TRANSACTION_TIMER,
};

/* Native records contain C pointers, whose width depends on the target. */
static uint64_t aihc_record_words(size_t bytes) {
  return (bytes + sizeof(AihcSlot) - 1) / sizeof(AihcSlot);
}

void aihc_record_allocation(AihcCapability *capability) {
  if (capability->allocation_count == UINT64_MAX) {
    aihc_fail("allocation counter overflow");
  }
  ++capability->allocation_count;
}

uint64_t aihc_array_words(int64_t count) {
  /* The bound matches the plausibility check of aihc_array_new. */
  if (count < 0 || (uint64_t)count > UINT64_C(2305843009213693949)) {
    aihc_fail("boxed-array size is invalid");
  }
  return (uint64_t)count + 2;
}

/* Compute the complete allocation charge before a collection can occur. */
uint64_t aihc_byte_array_words(int64_t size, uint64_t pinned,
                               int64_t alignment) {
  if (size < 0) {
    aihc_fail("invalid byte array size");
  }
  if (alignment <= 0 ||
      ((uint64_t)alignment & ((uint64_t)alignment - 1)) != 0) {
    aihc_fail("invalid byte array alignment");
  }
  uint64_t occupied = size == 0 ? 1 : (uint64_t)size;
  /* A pinned block is at an offset in its allocation when the alignment is
     above the natural alignment of a block. See aihc_pinned_offset. */
  uint64_t slack = pinned ? aihc_pinned_offset((uint64_t)alignment) : 0;
  uint64_t overhead =
      sizeof(AihcByteArray) + (pinned ? sizeof(AihcPinnedBlock) : 0);
  if (slack > SIZE_MAX - overhead - 7 ||
      occupied > SIZE_MAX - overhead - 7 - slack) {
    aihc_fail("byte array allocation is too large");
  }
  return (overhead + occupied + slack + 7) / sizeof(AihcSlot);
}

uint64_t aihc_byte_array_resize_words(void *opaque_array, int64_t size) {
  AihcByteArray *array = opaque_array;
  if (array == NULL) {
    aihc_fail("attempted to resize a null byte array");
  }
  return aihc_byte_array_words(size, aihc_byte_array_pinned(array),
                               (int64_t)aihc_byte_array_alignment(array));
}

/* The payload alignment of an array, which a resize keeps. A pinned block at
   an offset holds the alignment in the word before it. Other blocks have the
   natural alignment, and a movable array has the alignment of a word. */
uint64_t aihc_byte_array_alignment(void *opaque_array) {
  AihcByteArray *array = opaque_array;
  if (!aihc_byte_array_pinned(array)) {
    return sizeof(AihcSlot);
  }
  const AihcPinnedBlock *block = aihc_pinned_block_of((const AihcValue *)array);
  if ((block->bytes & AIHC_PINNED_ALIGNED) == 0) {
    return AIHC_PINNED_NATURAL_ALIGNMENT;
  }
  return aihc_pinned_recorded_alignment(block);
}

uint64_t aihc_byte_array_pin(void *opaque_array) {
  AihcByteArray *array = opaque_array;
  return aihc_byte_array_pinned(array) ? aihc_byte_array_alignment(array) : 0;
}

static AihcSlot aihc_make_header(const AihcInfo *info) {
  if (info == NULL) {
    aihc_fail("info table is null");
  }
  switch (info->object_kind) {
  case AIHC_OBJECT_CLOSURE:
  case AIHC_OBJECT_THUNK:
  case AIHC_OBJECT_NODE:
  case AIHC_OBJECT_PARTIAL_CONSTRUCTOR:
    return aihc_info_header(info);
  default:
    aihc_fail("attempted to allocate an invalid object kind");
  }
}

uint64_t aihc_object_words(const AihcInfo *info) {
  uint64_t field_words = info->field_count;
  if (field_words == 0 && (info->object_kind == AIHC_OBJECT_THUNK ||
                           info->object_kind == AIHC_OBJECT_BLACKHOLE ||
                           info->object_kind == AIHC_OBJECT_INDIRECTION)) {
    field_words = 1;
  }
  return 1 + field_words;
}

/* The words of an object without its era word. */
static uint64_t aihc_value_base_words(const AihcValue *value) {
  switch (aihc_value_kind(value)) {
  case AIHC_OBJECT_IO_HANDLE:
    return aihc_record_words(sizeof(AihcIoHandle));
  case AIHC_OBJECT_IO_REQUEST:
    return aihc_record_words(sizeof(AihcIoRequest));
  case AIHC_OBJECT_BYTE_ARRAY:
    return aihc_byte_array_object_words(((const AihcByteArray *)value)->size);
  case AIHC_OBJECT_STABLE_NAME:
    return aihc_record_words(sizeof(AihcStableName));
  case AIHC_OBJECT_WEAK:
    return AIHC_WEAK_WORDS;
  case AIHC_OBJECT_THREAD:
    return aihc_record_words(sizeof(AihcThread));
  case AIHC_OBJECT_BLACKHOLE_WAITER:
    return aihc_record_words(sizeof(AihcBlackholeWaiter));
  case AIHC_OBJECT_BLACKHOLE_QUEUE:
    return aihc_record_words(sizeof(AihcBlackholeQueue));
  case AIHC_OBJECT_MVAR:
    return aihc_record_words(sizeof(AihcMVar));
  case AIHC_OBJECT_MVAR_WAITER:
    return aihc_record_words(sizeof(AihcMVarWaiter));
  case AIHC_OBJECT_TRANSACTION:
    return aihc_record_words(sizeof(AihcTransaction));
  case AIHC_OBJECT_TRANSACTION_WRITE:
    return aihc_record_words(sizeof(AihcTransactionWrite));
  case AIHC_OBJECT_TRANSACTION_TIMER:
    return aihc_record_words(sizeof(AihcTransactionTimer));
  default:
    break;
  }
  if (aihc_value_kind(value) == AIHC_OBJECT_ARRAY) {
    return 2 + aihc_array_length(value);
  }
  /* A partial constructor spends field zero on its applied count, and its
     shared info table cannot say how wide this stage is. */
  if (aihc_value_kind(value) == AIHC_OBJECT_PARTIAL_CONSTRUCTOR) {
    return 2 + aihc_partial_applied(value);
  }
  return aihc_object_words(aihc_value_info_table(value));
}

uint64_t aihc_value_words(const AihcValue *value) {
  return aihc_value_base_words(value) + AIHC_ERA_WORDS;
}

/* A frame is a closure, so its info table gives its words. */
uint64_t aihc_frame_words(const AihcValue *frame) {
  return aihc_object_words(aihc_frame_info_table(frame));
}

/* The era of the heap census -he. GHC.Profiling.Eras calls these functions
   with the names of the GHC runtime. The era starts at one. Era zero is for
   the objects that have no era. */
uint64_t aihc_heap_era = 1;

void setUserEra(uint64_t era) {
  __atomic_store_n(&aihc_heap_era, era, __ATOMIC_RELAXED);
}

uint64_t getUserEra(void) {
  return __atomic_load_n(&aihc_heap_era, __ATOMIC_RELAXED);
}

uint64_t incrementUserEra(uint64_t increment) {
  return __atomic_add_fetch(&aihc_heap_era, increment, __ATOMIC_RELAXED);
}

uint64_t aihc_array_length(const AihcValue *array) {
  if (array == NULL || aihc_value_kind(array) != AIHC_OBJECT_ARRAY) {
    aihc_fail("boxed-array primitive received a non-array");
  }
  return array->fields[0];
}

AihcSlot *aihc_array_elements(AihcValue *array) {
  (void)aihc_array_length(array);
  return array->fields + 1;
}

/* aihc_array_new, aihc_array_index, aihc_array_write, and the info table
   they share live in core-libs/aihc-rts/native/aihc_array.lir.
   aihc_array_length and aihc_array_elements stay here: the collector walks
   arrays through them, including the ones the GC fuzz harness builds with
   info tables of its own. */

/* aihc_mutvar_*, aihc_stable_name_*, the byte-array primitives, and the RTS
   option parser live in core-libs/aihc-rts/native/aihc_mutvar.lir,
   aihc_stable_name.lir, aihc_byte_array.lir, and aihc_runtime_options.lir.
   The two accessors below reach the stable-name fields of the shared machine.
 */

AihcStableName **aihc_stable_names(AihcCapability *capability) {
  return &capability->machine->stable_names;
}

uint64_t aihc_stable_name_take_hash(AihcCapability *capability) {
  if (capability->machine->next_stable_name > (uint64_t)INT64_MAX) {
    aihc_fail("stable-name counter overflow");
  }
  return capability->machine->next_stable_name++;
}

void aihc_memory_copy(void *destination, const void *source, uint64_t length) {
  memcpy(destination, source, (size_t)length);
}

void aihc_memory_move(void *destination, const void *source, uint64_t length) {
  memmove(destination, source, (size_t)length);
}

/* The sign of memcmp as minus one, zero, or one. */
int64_t aihc_memory_compare(const void *left, const void *right,
                            uint64_t length) {
  int order = memcmp(left, right, (size_t)length);
  return (int64_t)(order > 0) - (int64_t)(order < 0);
}

void aihc_memory_set(void *destination, uint64_t byte, uint64_t length) {
  memset(destination, (int)(byte & 0xff), (size_t)length);
}

/* The RTS option parser, the environment parser, and the argument store
   live in core-libs/aihc-rts/native/aihc_runtime_options.lir. This flattens a
   list of C strings for them: the width of a C pointer is the one thing a
   Lir unit does not know. */
extern int64_t aihc_parse_runtime_arguments(AihcCapability *, AihcRootFrame *,
                                            const void *, int64_t);
extern int64_t aihc_parse_runtime_environment(AihcCapability *, AihcRootFrame *,
                                              const void *, int64_t);

static int64_t aihc_runtime_import(const void *buffer, int64_t length,
                                   int64_t (*parse)(AihcCapability *,
                                                    AihcRootFrame *,
                                                    const void *, int64_t)) {
  AihcCapability *capability = aihc_machine_initialize();
  if (capability->machine->program_started) {
    return -1;
  }
  AihcRootFrame frame;
  aihc_roots_enter(capability, &frame, 0, NULL);
  int64_t result = parse(capability, &frame, buffer, length);
  aihc_roots_leave(capability, &frame);
  return result;
}

/* The first program argument that the host gave. The host can release its
   own copy of the arguments after the import, so the runtime keeps one. */
static char *aihc_initial_program_name;

const char *aihc_program_initial_name(void) {
  return aihc_initial_program_name;
}

/* Copy the first string of an argument buffer. A buffer without a
   terminated first string keeps no name: the import rejects it. */
static void aihc_keep_initial_program_name(const void *buffer, int64_t length) {
  free(aihc_initial_program_name);
  aihc_initial_program_name = NULL;
  if (buffer == NULL || length <= 0) {
    return;
  }
  const char *end = memchr(buffer, 0, (size_t)length);
  if (end == NULL) {
    return;
  }
  size_t size = (size_t)(end - (const char *)buffer) + 1;
  char *name = malloc(size);
  if (name == NULL) {
    aihc_fail("out of memory for the program name");
  }
  memcpy(name, buffer, size);
  aihc_initial_program_name = name;
}

int64_t aihc_runtime_arguments_initialize(const void *buffer, int64_t length) {
  /* The import can collect and move the buffer, so copy the name first. */
  aihc_keep_initial_program_name(buffer, length);
  return aihc_runtime_import(buffer, length, aihc_parse_runtime_arguments);
}

int64_t aihc_runtime_environment_initialize(const void *buffer,
                                            int64_t length) {
  return aihc_runtime_import(buffer, length, aihc_parse_runtime_environment);
}

static void aihc_strings_initialize(size_t count, char *const strings[],
                                    int64_t (*initialize)(const void *,
                                                          int64_t),
                                    const char *invalid_message) {
  if (count != 0 && strings == NULL) {
    aihc_fail(invalid_message);
  }
  size_t length = 0;
  for (size_t index = 0; index < count; ++index) {
    if (strings[index] == NULL) {
      aihc_fail(invalid_message);
    }
    size_t string_length = strlen(strings[index]);
    if ((uint64_t)string_length >= (uint64_t)INT64_MAX - (uint64_t)length) {
      aihc_fail(invalid_message);
    }
    length += string_length + 1;
  }
  AihcCapability *capability = aihc_machine_initialize();
  if (capability->machine->program_started) {
    aihc_fail("runtime imports require startup");
  }
  AihcRootFrame frame;
  aihc_roots_enter(capability, &frame, 0, NULL);
  uint8_t *buffer = aihc_byte_array_contents(
      aihc_host_byte_array(capability, &frame, length));
  size_t offset = 0;
  for (size_t index = 0; index < count; ++index) {
    size_t string_length = strlen(strings[index]);
    memcpy(buffer + offset, strings[index], string_length);
    offset += string_length + 1;
  }
  if (initialize(buffer, (int64_t)length) != 0) {
    aihc_roots_leave(capability, &frame);
    aihc_fail(invalid_message);
  }
  aihc_roots_leave(capability, &frame);
}

void aihc_program_arguments_initialize(int argc, char *const argv[]) {
  if (argc < 0) {
    aihc_fail("invalid initial program arguments");
  }
  aihc_strings_initialize((size_t)argc, argv, aihc_runtime_arguments_initialize,
                          "invalid initial program arguments");
}

void aihc_environment_initialize(char *const envp[]) {
  size_t count = 0;
  while (envp != NULL && envp[count] != NULL) {
    ++count;
  }
  aihc_strings_initialize(count, envp, aihc_runtime_environment_initialize,
                          "invalid program environment");
}

/* The capability of the process, for the statistics report: the exit path of
   the POSIX host has no capability at hand. */
static AihcCapability *aihc_process_capability;
static int aihc_statistics_reported;

/* The report is formatted by hand: snprintf would pull the stdio layer of
   libc into the WASI P3 runtime, and that layer imports WASI preview 1. */
static char *aihc_append_text(char *cursor, const char *text) {
  while (*text != 0) {
    *cursor++ = *text++;
  }
  return cursor;
}

/* Twenty digits hold every uint64_t. */
static char *aihc_append_decimal(char *cursor, uint64_t value) {
  char digits[20];
  size_t count = 0;
  do {
    digits[count++] = (char)('0' + value % 10);
    value /= 10;
  } while (value != 0);
  while (count != 0) {
    *cursor++ = digits[--count];
  }
  return cursor;
}

/* A histogram as a JSON object. The array ends at the last entry that is
   not zero. */
static char *aihc_append_histogram(char *cursor, const char *name,
                                   const AihcHistogram *histogram) {
  cursor = aihc_append_text(cursor, name);
  cursor = aihc_append_text(cursor, "{\"max\": ");
  cursor = aihc_append_decimal(cursor, histogram->maximum);
  cursor = aihc_append_text(cursor, ", \"sum\": ");
  cursor = aihc_append_decimal(cursor, histogram->sum);
  cursor = aihc_append_text(cursor, ", \"log2\": [");
  unsigned used = AIHC_HISTOGRAM_BUCKETS;
  while (used != 0 && histogram->counts[used - 1] == 0) {
    --used;
  }
  for (unsigned index = 0; index < used; ++index) {
    if (index != 0) {
      cursor = aihc_append_text(cursor, ", ");
    }
    cursor = aihc_append_decimal(cursor, histogram->counts[index]);
  }
  return aihc_append_text(cursor, "]}");
}

/* The most bytes that aihc_append_collector writes: 17 histograms of at
   most 1100 bytes each, and 64 numbers with their names. */
#define AIHC_COLLECTOR_TEXT_BYTES 24576

/* The names of the stop causes and of the stop phases, in the order of
   their enumerations. */
static const char *const aihc_stop_cause_names[AIHC_STOP_CAUSE_COUNT] = {
    "gen2_step", "full", "collection", "nursery", "sweep"};
static const char *const aihc_stop_phase_names[AIHC_STOP_PHASE_COUNT] = {
    "wait_ns", "copy_ns",         "cycle_start_ns",
    "mark_ns", "cycle_finish_ns", "sweep_ns"};

/* The stops by their cause. */
static char *aihc_append_stops(char *cursor) {
  cursor = aihc_append_text(cursor, ",\n  \"stops\": {");
  for (unsigned cause = 0; cause < AIHC_STOP_CAUSE_COUNT; ++cause) {
    cursor = aihc_append_text(cursor, cause == 0 ? "\n   \"" : ",\n   \"");
    cursor = aihc_append_text(cursor, aihc_stop_cause_names[cause]);
    cursor = aihc_append_histogram(
        cursor, "\": {\"stop_ns\": ", &aihc_stop_cause_ns[cause]);
    for (unsigned phase = 0; phase < AIHC_STOP_PHASE_COUNT; ++phase) {
      cursor = aihc_append_text(cursor, ", \"");
      cursor = aihc_append_text(cursor, aihc_stop_phase_names[phase]);
      cursor = aihc_append_text(cursor, "\": ");
      cursor = aihc_append_decimal(cursor, aihc_stop_phase_ns[cause][phase]);
    }
    cursor = aihc_append_text(cursor, "}");
  }
  return aihc_append_text(cursor, "}");
}

/* The collector profile as one JSON member. See "Collector profile" in
   docs/native-runtime-objects.md. */
static char *aihc_append_collector(char *cursor, const AihcMachine *machine) {
  AihcGcProfile *profile = malloc(sizeof(*profile));
  if (profile == NULL) {
    aihc_fail("out of memory");
  }
  aihc_gc_profile_sum(machine, profile);
  cursor = aihc_append_histogram(
      cursor, ",\n \"collector\": {\"minor_ns\": ", &profile->collection_ns[0]);
  cursor = aihc_append_histogram(
      cursor, ",\n  \"gen1_ns\": ", &profile->collection_ns[1]);
  cursor = aihc_append_histogram(
      cursor, ",\n  \"full_ns\": ", &profile->collection_ns[2]);
  cursor = aihc_append_histogram(
      cursor, ",\n  \"mutator_pause_ns\": ", &profile->mutator_pause_ns);
  cursor = aihc_append_histogram(cursor, ",\n  \"stop_ns\": ", &aihc_stop_ns);
  cursor = aihc_append_histogram(cursor,
                                 ",\n  \"stop_wait_ns\": ", &aihc_stop_wait_ns);
  cursor = aihc_append_histogram(cursor, ",\n  \"park_ns\": ", &aihc_park_ns);
  cursor = aihc_append_stops(cursor);
  cursor = aihc_append_histogram(
      cursor, ",\n  \"survivor_bytes\": ", &profile->survivor_bytes);
  cursor = aihc_append_histogram(
      cursor, ",\n  \"promotion_bytes\": ", &profile->promotion_bytes);
  cursor = aihc_append_histogram(cursor, ",\n  \"escape_collection_bytes\": ",
                                 &profile->escape_collection_bytes);
  cursor = aihc_append_histogram(cursor, ",\n  \"push_collection_bytes\": ",
                                 &profile->push_collection_bytes);
  cursor = aihc_append_histogram(
      cursor, ",\n  \"push_copy_bytes\": ", &profile->push_copy_bytes);
  const struct {
    const char *name;
    uint64_t value;
  } numbers[] = {
      {",\n  \"nursery_survivor_bytes\": ", profile->nursery_survivor_bytes},
      {", \"gen1_survivor_bytes\": ", profile->gen1_survivor_bytes},
      {", \"gen1_collected_bytes\": ", profile->gen1_collected_bytes},
      {",\n  \"promotion_nursery_bytes\": ", profile->promotion_nursery_bytes},
      {", \"promotion_gen1_bytes\": ", profile->promotion_gen1_bytes},
      {", \"promotion_blocked_count\": ", profile->promotion_blocked_count},
      {", \"push_copy_blocked_count\": ", profile->push_copy_blocked_count},
      {",\n  \"shared_mark_count\": ", profile->shared_mark_count},
      {", \"shared_mark_ns\": ", profile->shared_mark_ns},
      {", \"shared_mark_bytes\": ", profile->shared_mark_bytes},
      {", \"shared_mark_deferred_count\": ",
       profile->shared_mark_deferred_count},
      {",\n  \"snapshot_own_count\": ", profile->snapshot_own_count},
      {", \"snapshot_own_ns\": ", profile->snapshot_own_ns},
      {", \"snapshot_own_max_ns\": ", profile->snapshot_own_max_ns},
      {", \"snapshot_leader_count\": ", profile->snapshot_leader_count},
      {", \"snapshot_leader_ns\": ", profile->snapshot_leader_ns},
      {",\n  \"marker_thread_count\": ", profile->marker_thread_count},
      {", \"marker_thread_ns\": ", profile->marker_thread_ns},
      {", \"marker_thread_bytes\": ", profile->marker_thread_bytes},
      {",\n  \"update_gen1_count\": ", profile->update_gen1_count},
      {", \"update_old_count\": ", profile->update_old_count},
      {", \"store_gen1_count\": ", profile->store_gen1_count},
      {", \"store_old_count\": ", profile->store_old_count},
      {",\n  \"cycle_count\": ", profile->cycle_count},
      {", \"cycle_start_bytes\": ", profile->cycle_start_bytes},
      {", \"cycle_promoted_bytes\": ", profile->cycle_promoted_bytes},
      {", \"cycle_kept_bytes\": ", profile->cycle_kept_bytes},
      {",\n  \"exact_count\": ", profile->exact_count},
      {", \"exact_before_bytes\": ", profile->exact_before_bytes},
      {", \"exact_live_bytes\": ", profile->exact_live_bytes},
      {",\n  \"full_other_count\": ",
       profile->full_cause_counts[AIHC_FULL_CAUSE_OTHER]},
      {", \"full_inflated_count\": ",
       profile->full_cause_counts[AIHC_FULL_CAUSE_INFLATED]},
      {", \"full_degraded_count\": ",
       profile->full_cause_counts[AIHC_FULL_CAUSE_DEGRADED]},
      {", \"full_limit_count\": ",
       profile->full_cause_counts[AIHC_FULL_CAUSE_LIMIT]}};
  for (size_t index = 0; index < sizeof(numbers) / sizeof(numbers[0]);
       ++index) {
    cursor = aihc_append_text(cursor, numbers[index].name);
    cursor = aihc_append_decimal(cursor, numbers[index].value);
  }
  free(profile);
  return aihc_append_text(cursor, "}");
}

/* The tables of the units that counted an object. Each unit adds its own
   table, from any capability. */
static AihcAllocationTable *aihc_allocation_tables;

void aihc_allocation_profile_register(AihcAllocationTable *table) {
  uint64_t unregistered = 0;
  if (!__atomic_compare_exchange_n(&table->registered, &unregistered, 1, 0,
                                   __ATOMIC_ACQ_REL, __ATOMIC_RELAXED)) {
    return;
  }
  AihcAllocationTable *head =
      __atomic_load_n(&aihc_allocation_tables, __ATOMIC_ACQUIRE);
  do {
    table->next = head;
  } while (!__atomic_compare_exchange_n(&aihc_allocation_tables, &head, table,
                                        1, __ATOMIC_RELEASE, __ATOMIC_ACQUIRE));
}

/* One line of the allocation report: an info table name and its counts,
   summed over the units that have a counter with the name. */
typedef struct {
  const char *name;
  uint64_t objects;
  uint64_t words;
} AihcAllocationEntry;

static int aihc_allocation_name_order(const void *left, const void *right) {
  return strcmp(((const AihcAllocationEntry *)left)->name,
                ((const AihcAllocationEntry *)right)->name);
}

/* The order of the allocation report: the most bytes first. */
static int aihc_allocation_order(const void *left, const void *right) {
  uint64_t left_words = ((const AihcAllocationEntry *)left)->words;
  uint64_t right_words = ((const AihcAllocationEntry *)right)->words;
  return left_words < right_words ? 1 : left_words > right_words ? -1 : 0;
}

/* The counters of every registered table that counted an object, one entry
   for each name, the most bytes first. The result is malloc'd. */
static AihcAllocationEntry *aihc_allocation_entries(uint64_t *count) {
  uint64_t total = 0;
  for (AihcAllocationTable *table = aihc_allocation_tables; table != NULL;
       table = table->next) {
    total += table->size;
  }
  *count = 0;
  if (total == 0) {
    return NULL;
  }
  AihcAllocationEntry *entries = malloc(total * sizeof(*entries));
  if (entries == NULL) {
    aihc_fail("out of memory");
  }
  uint64_t used = 0;
  for (AihcAllocationTable *table = aihc_allocation_tables; table != NULL;
       table = table->next) {
    for (uint64_t index = 0; index < table->size; ++index) {
      if (table->counts[2 * index] != 0) {
        entries[used].name = table->names[index];
        entries[used].objects = table->counts[2 * index];
        entries[used].words = table->counts[2 * index + 1];
        ++used;
      }
    }
  }
  qsort(entries, used, sizeof(*entries), aihc_allocation_name_order);
  uint64_t merged = 0;
  for (uint64_t index = 0; index < used; ++index) {
    if (merged != 0 &&
        strcmp(entries[merged - 1].name, entries[index].name) == 0) {
      entries[merged - 1].objects += entries[index].objects;
      entries[merged - 1].words += entries[index].words;
    } else {
      entries[merged++] = entries[index];
    }
  }
  qsort(entries, merged, sizeof(*entries), aihc_allocation_order);
  *count = merged;
  return entries;
}

/* A JSON string. A name holds no control character, so only a quote and a
   backslash need an escape. */
static char *aihc_append_json_string(char *cursor, const char *text) {
  *cursor++ = '"';
  for (; *text != 0; ++text) {
    if (*text == '"' || *text == '\\') {
      *cursor++ = '\\';
    }
    *cursor++ = *text;
  }
  *cursor++ = '"';
  return cursor;
}

/* The counters as a JSON array, one object for each info table name that
   allocated, the most bytes first. */
static char *aihc_append_allocations(char *cursor,
                                     const AihcAllocationEntry *entries,
                                     uint64_t count) {
  cursor = aihc_append_text(cursor, ", \"allocations\": [");
  for (uint64_t index = 0; index < count; ++index) {
    cursor = aihc_append_text(cursor, index == 0 ? "\n  {\"name\": "
                                                 : ",\n  {\"name\": ");
    cursor = aihc_append_json_string(cursor, entries[index].name);
    cursor = aihc_append_text(cursor, ", \"objects\": ");
    cursor = aihc_append_decimal(cursor, entries[index].objects);
    cursor = aihc_append_text(cursor, ", \"bytes\": ");
    cursor = aihc_append_decimal(cursor, 8 * entries[index].words);
    *cursor++ = '}';
  }
  return aihc_append_text(cursor, "]");
}

/* The memory accounts as JSON fields. See "Memory accounts" in
   docs/native-runtime-objects.md. */
static char *aihc_append_memory_accounts(char *cursor,
                                         const AihcMachine *machine,
                                         const AihcMemoryAccounts *accounts) {
  static const char *const names[AIHC_ACCOUNT_COUNT] = {
      [AIHC_ACCOUNT_FREE] = ", \"free_max_bytes\": ",
      [AIHC_ACCOUNT_NURSERY] = ", \"nursery_max_bytes\": ",
      [AIHC_ACCOUNT_GEN1] = ", \"gen1_max_bytes\": ",
      [AIHC_ACCOUNT_GEN2] = ", \"gen2_max_bytes\": ",
      [AIHC_ACCOUNT_LARGE] = ", \"large_max_bytes\": ",
      [AIHC_ACCOUNT_PINNED] = ", \"pinned_max_bytes\": ",
      [AIHC_ACCOUNT_STACK] = ", \"stack_max_bytes\": ",
      [AIHC_ACCOUNT_COMPACT] = ", \"compact_max_bytes\": "};
  cursor = aihc_append_text(cursor, ", \"max_live_bytes\": ");
  cursor = aihc_append_decimal(cursor, machine->heap_max_live_bytes);
  cursor = aihc_append_text(cursor, ", \"resident_max_bytes\": ");
  cursor = aihc_append_decimal(cursor, aihc_host_resident_max_bytes());
  cursor = aihc_append_text(cursor, ", \"mapped_bytes\": ");
  cursor = aihc_append_decimal(cursor, accounts->regions.mapped_bytes);
  cursor = aihc_append_text(cursor, ", \"mapped_max_bytes\": ");
  cursor = aihc_append_decimal(cursor, accounts->regions.mapped_max_bytes);
  for (unsigned account = 0; account < AIHC_ACCOUNT_COUNT; ++account) {
    cursor = aihc_append_text(cursor, names[account]);
    cursor = aihc_append_decimal(cursor, accounts->regions.max_bytes[account]);
  }
  cursor = aihc_append_text(cursor, ", \"pinned_c_bytes\": ");
  cursor = aihc_append_decimal(cursor, accounts->pinned_c_bytes);
  cursor = aihc_append_text(cursor, ", \"pinned_c_max_bytes\": ");
  cursor = aihc_append_decimal(cursor, accounts->pinned_c_max_bytes);
  cursor = aihc_append_text(cursor, ", \"gen2_peak_segment_bytes\": ");
  cursor = aihc_append_decimal(cursor, accounts->gen2_peak_segment_bytes);
  cursor = aihc_append_text(cursor, ", \"gen2_peak_slot_bytes\": ");
  return aihc_append_decimal(cursor, accounts->gen2_peak_slot_bytes);
}

void (*aihc_cost_profile_finish)(void);
void (*aihc_hpc_finish)(void);
void (*aihc_cost_profile_allocation)(AihcCapability *capability);

void aihc_runtime_statistics_report(void) {
  aihc_eventlog_finish();
  aihc_heap_profile_finish();
  if (aihc_cost_profile_finish != NULL) {
    void (*finish)(void) = aihc_cost_profile_finish;
    aihc_cost_profile_finish = NULL;
    finish();
  }
  aihc_ticky_report();
  if (aihc_hpc_finish != NULL) {
    void (*finish)(void) = aihc_hpc_finish;
    aihc_hpc_finish = NULL;
    finish();
  }
  AihcCapability *capability = aihc_process_capability;
  aihc_memory_log_finish(capability == NULL ? NULL : capability->machine);
  const char *path = aihc_rts_stats_path();
  if (path == NULL || capability == NULL || aihc_statistics_reported) {
    return;
  }
  aihc_statistics_reported = 1;
  aihc_gc_record_peak(capability);
  /* The counts of the capabilities add up. */
  uint64_t allocated = 0;
  uint64_t escapes = 0;
  uint64_t pushes = 0;
  uint64_t sparks[AIHC_SPARK_EVENT_COUNT] = {0};
  uint64_t copied[3] = {0, 0, 0};
  uint64_t kind_time[3] = {0, 0, 0};
  uint64_t mark_time = 0;
  uint64_t sweep_time = 0;
  for (uint64_t index = 0; index < capability->machine->capability_count;
       ++index) {
    AihcCapability *each = capability->machine->capabilities[index];
    aihc_heap_account(each);
    allocated += each->heap_allocated_bytes;
    escapes += each->escape_count;
    pushes += each->push_count;
    for (unsigned event = 0; event < AIHC_SPARK_EVENT_COUNT; ++event) {
      sparks[event] += each->spark_events[event];
    }
    for (unsigned generation = 0; generation < 3; ++generation) {
      copied[generation] += each->gc_copied_bytes[generation];
      kind_time[generation] += each->gc_kind_time_ns[generation];
    }
    mark_time += each->gc_mark_time_ns;
    sweep_time += each->gc_sweep_time_ns;
  }
  AihcMemoryAccounts accounts;
  aihc_memory_accounts(&accounts);
  /* The fixed text is less than 1550 bytes and the fifty-three numbers take
     at most 1060. An allocation entry takes its name, which can double
     with escapes, and at most 90 more bytes. */
  size_t capacity = 2816 + AIHC_COLLECTOR_TEXT_BYTES;
  uint64_t entry_count = 0;
  AihcAllocationEntry *entries = aihc_allocation_entries(&entry_count);
  for (uint64_t index = 0; index < entry_count; ++index) {
    capacity += 2 * strlen(entries[index].name) + 90;
  }
  char *text = malloc(capacity);
  if (text == NULL) {
    aihc_fail("out of memory");
  }
  char *cursor = text;
  cursor = aihc_append_text(cursor, "{\"schema\": 8, \"peak_heap_bytes\": ");
  cursor = aihc_append_decimal(cursor, capability->machine->heap_peak_bytes);
  cursor = aihc_append_text(cursor, ", \"allocated_bytes\": ");
  cursor = aihc_append_decimal(cursor, allocated);
  cursor = aihc_append_text(cursor, ", \"gc_count\": ");
  cursor = aihc_append_decimal(cursor, capability->machine->gc_count);
  cursor = aihc_append_text(cursor, ", \"gc_time_ns\": ");
  cursor = aihc_append_decimal(cursor, capability->machine->gc_time_ns);
  cursor = aihc_append_text(cursor, ", \"gc_max_pause_ns\": ");
  cursor = aihc_append_decimal(cursor, capability->machine->gc_max_pause_ns);
  cursor = aihc_append_text(cursor, ", \"live_bytes\": ");
  cursor = aihc_append_decimal(cursor, capability->machine->heap_live_bytes);
  cursor = aihc_append_text(cursor, ", \"gc_minor_count\": ");
  cursor = aihc_append_decimal(cursor, capability->machine->gc_minor_count);
  cursor = aihc_append_text(cursor, ", \"gc_gen1_count\": ");
  cursor = aihc_append_decimal(cursor, capability->machine->gc_gen1_count);
  cursor = aihc_append_text(cursor, ", \"gc_full_count\": ");
  cursor = aihc_append_decimal(cursor, capability->machine->gc_full_count);
  cursor = aihc_append_text(cursor, ", \"escape_count\": ");
  cursor = aihc_append_decimal(cursor, escapes);
  cursor = aihc_append_text(cursor, ", \"push_count\": ");
  cursor = aihc_append_decimal(cursor, pushes);
  static const char *const reason_names[AIHC_GC_REASON_COUNT] = {
      ", \"gc_nursery_count\": ", ", \"gc_barrier_count\": ",
      ", \"gc_large_count\": ",   ", \"gc_escape_count\": ",
      ", \"gc_push_count\": ",    ", \"gc_heap_limit_count\": ",
      ", \"gc_request_count\": "};
  for (unsigned reason = 0; reason < AIHC_GC_REASON_COUNT; ++reason) {
    cursor = aihc_append_text(cursor, reason_names[reason]);
    cursor = aihc_append_decimal(cursor,
                                 capability->machine->gc_reason_counts[reason]);
  }
  cursor = aihc_append_text(cursor, ", \"gc_gen2_limit_count\": ");
  cursor =
      aihc_append_decimal(cursor, capability->machine->gc_gen2_limit_count);
  cursor = aihc_append_text(cursor, ", \"gc_soft_limit_count\": ");
  cursor =
      aihc_append_decimal(cursor, capability->machine->gc_soft_limit_count);
  cursor = aihc_append_text(cursor, ", \"gc_copied_gen1_bytes\": ");
  cursor = aihc_append_decimal(cursor, copied[1]);
  cursor = aihc_append_text(cursor, ", \"gc_copied_gen2_bytes\": ");
  cursor = aihc_append_decimal(cursor, copied[2]);
  cursor = aihc_append_text(cursor, ", \"gc_minor_time_ns\": ");
  cursor = aihc_append_decimal(cursor, kind_time[0]);
  cursor = aihc_append_text(cursor, ", \"gc_gen1_time_ns\": ");
  cursor = aihc_append_decimal(cursor, kind_time[1]);
  cursor = aihc_append_text(cursor, ", \"gc_full_time_ns\": ");
  cursor = aihc_append_decimal(cursor, kind_time[2]);
  cursor = aihc_append_text(cursor, ", \"gc_mark_time_ns\": ");
  cursor = aihc_append_decimal(cursor, mark_time);
  cursor = aihc_append_text(cursor, ", \"gc_sweep_time_ns\": ");
  cursor = aihc_append_decimal(cursor, sweep_time);
  cursor = aihc_append_text(cursor, ", \"gc_marked_bytes\": ");
  cursor = aihc_append_decimal(cursor, capability->machine->gc_marked_bytes);
  cursor = aihc_append_text(cursor, ", \"gc_swept_free_bytes\": ");
  cursor =
      aihc_append_decimal(cursor, capability->machine->gc_swept_free_bytes);
  cursor = aihc_append_text(cursor, ", \"stm_commit_count\": ");
  cursor = aihc_append_decimal(cursor, capability->machine->stm_commit_count);
  cursor = aihc_append_text(cursor, ", \"stm_wait_count\": ");
  cursor = aihc_append_decimal(cursor, capability->machine->stm_wait_count);
  cursor = aihc_append_text(cursor, ", \"stm_wake_count\": ");
  cursor = aihc_append_decimal(cursor, capability->machine->stm_wake_count);
  static const char *const spark_names[AIHC_SPARK_EVENT_COUNT] = {
      [AIHC_SPARK_CREATED] = ", \"spark_created_count\": ",
      [AIHC_SPARK_DUD] = ", \"spark_dud_count\": ",
      [AIHC_SPARK_OVERFLOWED] = ", \"spark_overflowed_count\": ",
      [AIHC_SPARK_CONVERTED] = ", \"spark_converted_count\": ",
      [AIHC_SPARK_COLLECTED] = ", \"spark_collected_count\": ",
      [AIHC_SPARK_FIZZLED] = ", \"spark_fizzled_count\": ",
      [AIHC_SPARK_SHARED] = ", \"spark_shared_count\": "};
  for (unsigned event = 0; event < AIHC_SPARK_EVENT_COUNT; ++event) {
    cursor = aihc_append_text(cursor, spark_names[event]);
    cursor = aihc_append_decimal(cursor, sparks[event]);
  }
  cursor = aihc_append_memory_accounts(cursor, capability->machine, &accounts);
  cursor = aihc_append_collector(cursor, capability->machine);
  if (entries != NULL) {
    cursor = aihc_append_allocations(cursor, entries, entry_count);
    free(entries);
  }
  cursor = aihc_append_text(cursor, "}\n");
  if (aihc_host_write_file(path, text, (size_t)(cursor - text)) != 0) {
    aihc_fail("cannot write the runtime statistics file");
  }
  free(text);
}

/* Visit a field that holds a value. The field is stored again only when
   the visit changes it, as aihc_visit_slot does. */
static void aihc_visit_value(AihcValue **value, AihcRootVisitor visitor,
                             void *context) {
  AihcValue *old = *value;
  AihcValue *visited =
      (AihcValue *)(uintptr_t)visitor((AihcSlot)(uintptr_t)old, context);
  if (visited != old) {
    *value = visited;
  }
}

static void *aihc_visit_pointer(void *pointer, AihcRootVisitor visitor,
                                void *context) {
  return (void *)(uintptr_t)visitor((AihcSlot)(uintptr_t)pointer, context);
}

/* Visit a field of a runtime record that names another record, as
   aihc_visit_value does. A field has the width of a C pointer, which is
   not the width of a slot on wasm32. */
#define AIHC_VISIT_FIELD(field, visitor, context)                              \
  do {                                                                         \
    __typeof__(field) aihc_old_field = (field);                                \
    __typeof__(field) aihc_visited_field =                                     \
        aihc_visit_pointer(aihc_old_field, (visitor), (context));              \
    if (aihc_visited_field != aihc_old_field) {                                \
      (field) = aihc_visited_field;                                            \
    }                                                                          \
  } while (0)

static AihcMachine aihc_machine;

/* Whether the continuation of a waiter record is safe to visit. A record of
   a wait names the frame that its thread suspended with. An asynchronous
   exception cancels the wait by a change of the epoch of the thread, and the
   record stays in the queue of its MVar, thunk, or target thread. The thread
   then pops the frame. Later, the address can be in the middle of a frame,
   also of a different stack that took the chunk. A collector that visits
   that address reads a word that is not a header. Thus a stale frame is
   deleted from the record here.

   A record is stale only when its epoch is not the epoch of its thread. The
   wakers use the same rule. The epoch only increases, so a stale record
   cannot become current again. Do not compare the frame with the top of the
   stack: a collection can visit the record of a current wait after a
   different capability woke the thread and the thread suspended again at a
   different frame. The deletion of that frame makes the wake resume the
   thread with no frame. The record keeps its thread, and a thread record
   does not move, so the read of the epoch is safe. A continuation that is
   not a frame is an ordinary value. */
static int aihc_waiter_frame_current(const AihcThread *thread,
                                     const AihcValue *continuation,
                                     uint64_t epoch) {
  if (continuation == NULL || thread == NULL ||
      aihc_region_kind(continuation) != AIHC_REGION_STACK) {
    return 1;
  }
  return __atomic_load_n(&thread->wait_epoch, __ATOMIC_ACQUIRE) == epoch;
}

/* Trace native records through their C layouts on both target word sizes. */
int aihc_visit_runtime_object(AihcValue *object, AihcRootVisitor visitor,
                              void *context) {
  switch (aihc_value_kind(object)) {
  case AIHC_OBJECT_IO_HANDLE:
  case AIHC_OBJECT_BYTE_ARRAY:
    /* A byte array has no pointer fields, and its payload follows its
       header wherever the array is. */
    return 1;
  case AIHC_OBJECT_IO_REQUEST: {
    AihcIoRequest *request = (AihcIoRequest *)object;
    AIHC_VISIT_FIELD(request->handle, visitor, context);
    AIHC_VISIT_FIELD(request->next, visitor, context);
    aihc_visit_value(&request->buffer_owner, visitor, context);
    aihc_visit_value(&request->continuation, visitor, context);
    AIHC_VISIT_FIELD(request->thread, visitor, context);
    return 1;
  }
  case AIHC_OBJECT_STABLE_NAME:
    /* The collector processes the referent and lookup link as weak pointers. */
    return 1;
  case AIHC_OBJECT_WEAK: {
    /* The collector does not trace the key. It traces the value and the
       finalizers of a live weak object through the weak lists. The
       finalizers of a dead weak object stay alive until they run. */
    AihcWeak *weak = (AihcWeak *)object;
    if ((weak->state & AIHC_WEAK_STATE_MASK) == AIHC_WEAK_DEAD) {
      if (weak->finalizer != 0) {
        aihc_visit_slot(&weak->finalizer, visitor, context);
      }
      if (weak->foreign_finalizers != 0) {
        aihc_visit_slot(&weak->foreign_finalizers, visitor, context);
      }
    }
    return 1;
  }
  case AIHC_OBJECT_THREAD: {
    /* The resumption and the transaction are roots of the capability, which
       aihc_visit_roots visits. The link of the run queue names another
       thread record, and every thread record is in gen2. */
    AihcThread *thread = (AihcThread *)object;
    AIHC_VISIT_FIELD(thread->next, visitor, context);
    /* The wait, the queued messages, and the exception to raise are fields
       of the record, not roots: a thread that nothing reaches must not keep
       the frames of its wait alive. A store into them goes through the
       write barrier. */
    aihc_visit_value(&thread->blocked_on, visitor, context);
    AIHC_VISIT_FIELD(thread->pending_head, visitor, context);
    AIHC_VISIT_FIELD(thread->pending_tail, visitor, context);
    aihc_visit_value(&thread->async_exception, visitor, context);
    AIHC_VISIT_FIELD(thread->async_next, visitor, context);
    return 1;
  }
  case AIHC_OBJECT_BLACKHOLE_WAITER: {
    AihcBlackholeWaiter *waiter = (AihcBlackholeWaiter *)object;
    if (!aihc_waiter_frame_current(waiter->thread, waiter->continuation,
                                   waiter->epoch)) {
      waiter->continuation = NULL;
    }
    AIHC_VISIT_FIELD(waiter->thread, visitor, context);
    aihc_visit_value(&waiter->continuation, visitor, context);
    AIHC_VISIT_FIELD(waiter->next, visitor, context);
    return 1;
  }
  case AIHC_OBJECT_BLACKHOLE_QUEUE: {
    AihcBlackholeQueue *queue = (AihcBlackholeQueue *)object;
    AIHC_VISIT_FIELD(queue->owner, visitor, context);
    aihc_visit_value(&queue->thunk, visitor, context);
    AIHC_VISIT_FIELD(queue->head, visitor, context);
    AIHC_VISIT_FIELD(queue->tail, visitor, context);
    AIHC_VISIT_FIELD(queue->next, visitor, context);
    return 1;
  }
  case AIHC_OBJECT_MVAR: {
    AihcMVar *mvar = (AihcMVar *)object;
    if (mvar->full) {
      aihc_visit_slot(&mvar->value, visitor, context);
    }
    AIHC_VISIT_FIELD(mvar->readers_head, visitor, context);
    AIHC_VISIT_FIELD(mvar->readers_tail, visitor, context);
    AIHC_VISIT_FIELD(mvar->takers_head, visitor, context);
    AIHC_VISIT_FIELD(mvar->takers_tail, visitor, context);
    AIHC_VISIT_FIELD(mvar->putters_head, visitor, context);
    AIHC_VISIT_FIELD(mvar->putters_tail, visitor, context);
    return 1;
  }
  case AIHC_OBJECT_MVAR_WAITER: {
    AihcMVarWaiter *waiter = (AihcMVarWaiter *)object;
    if (!aihc_waiter_frame_current(waiter->thread, waiter->continuation,
                                   waiter->epoch)) {
      waiter->continuation = NULL;
    }
    AIHC_VISIT_FIELD(waiter->thread, visitor, context);
    aihc_visit_value(&waiter->continuation, visitor, context);
    aihc_visit_slot(&waiter->value, visitor, context);
    AIHC_VISIT_FIELD(waiter->next, visitor, context);
    return 1;
  }
  case AIHC_OBJECT_TRANSACTION: {
    AihcTransaction *transaction = (AihcTransaction *)object;
    AIHC_VISIT_FIELD(transaction->writes, visitor, context);
    AIHC_VISIT_FIELD(transaction->parent, visitor, context);
    AIHC_VISIT_FIELD(transaction->reads, visitor, context);
    return 1;
  }
  case AIHC_OBJECT_TRANSACTION_WRITE: {
    AihcTransactionWrite *write = (AihcTransactionWrite *)object;
    aihc_visit_value(&write->variable, visitor, context);
    aihc_visit_slot(&write->value, visitor, context);
    AIHC_VISIT_FIELD(write->next, visitor, context);
    return 1;
  }
  case AIHC_OBJECT_TRANSACTION_TIMER: {
    AihcTransactionTimer *timer = (AihcTransactionTimer *)object;
    aihc_visit_value(&timer->variable, visitor, context);
    aihc_visit_slot(&timer->final, visitor, context);
    return 1;
  }
  default:
    return 0;
  }
}

struct AihcCallbackSlot {
  AihcBackendEntry entry;
  AihcCapability *capability;
  AihcValue *closure;
  struct AihcCallbackSlot *next;
};

_Static_assert(sizeof(AihcCallbackSlot) == 4 * sizeof(void *),
               "callback slot must have four pointer fields");

struct AihcCallbackFrame {
  AihcCallbackFrame *previous;
  AihcCapability *capability;
  AihcValue *closure;
  AihcValue *continuation;
  /* The stack limit of the code that made the foreign call. The callback
     can enter another chunk, so the leave gives the limit back. */
  uint8_t *stack_limit;
  uint64_t result;
  int complete;
};

_Static_assert(sizeof(AihcCallbackFrame) <= 64,
               "callback frame exceeds its LIR stack space");

static AihcCallbackSlot *aihc_callback_slots;

/* The capability that made the last foreign call on this thread. The C
   function of a foreign export has no slot that names a capability, so it
   runs Haskell code on this one. */
static _Thread_local AihcCapability *aihc_thread_capability;

static AihcBackendEntry aihc_callback_create_locked(AihcCapability *capability,
                                                    AihcValue *closure,
                                                    AihcCallbackSlot *slots,
                                                    uint64_t count);

static void aihc_take_inbox(AihcCapability *capability);
static int aihc_inbox_used(AihcCapability *capability);
static const AihcResume *aihc_schedule(AihcCapability *capability);
extern void aihc_lir_worker_enter(AihcCapability *capability,
                                  const AihcResume *resume);
typedef struct AihcSafeCall AihcSafeCall;
static void aihc_move_threads(AihcCapability *capability, uint64_t pushes);
static uint64_t aihc_available_capabilities(AihcMachine *machine);
static uint64_t aihc_surplus_threads(const AihcCapability *capability,
                                     uint64_t kept, uint64_t limit);
static void aihc_spark_threads_check(AihcCapability *capability);
static void aihc_busy_check(AihcCapability *capability, uint64_t root_count,
                            AihcSlot *roots, const AihcSrt *srt);

/* Before a safe foreign call, give the runnable threads of the capability
   to idle capabilities. They do not wait for the call. A thread that the
   call wakes later still waits. The first threads of the queue stay, up to
   the given number. The roots of the caller are in its foreign frame, so the
   collection of the move can run here. */
static void aihc_move_runnable_threads(AihcCapability *capability,
                                       uint64_t kept) {
  aihc_take_inbox(capability);
  if (capability->run_queue_head == NULL) {
    return;
  }
  uint64_t available = aihc_available_capabilities(capability->machine);
  if (available == 0) {
    return;
  }
  aihc_spark_threads_check(capability);
  aihc_move_threads(capability,
                    aihc_surplus_threads(capability, kept, available));
}

/* Give up the capability for a safe foreign call. The roots of the caller
   are in its foreign frame and the context is in the capability, as at a
   safepoint. Thus a stop does not wait for the call, and its leader can
   collect the local heap of this capability. */
static void aihc_capability_release(AihcCapability *capability) {
  AihcMachine *machine = capability->machine;
  aihc_host_lock_acquire(machine->stop_lock);
  --machine->running_count;
  ++machine->foreign_count;
  aihc_host_condition_broadcast(machine->stop_condition);
  aihc_host_lock_release(machine->stop_lock);
}

/* Take back the capability after a safe foreign call. The capability does
   not run during a stop. */
static void aihc_capability_reacquire(AihcCapability *capability) {
  AihcMachine *machine = capability->machine;
  aihc_host_lock_acquire(machine->stop_lock);
  while (machine->stop_requested) {
    aihc_host_condition_wait(machine->stop_condition, machine->stop_lock);
  }
  --machine->foreign_count;
  ++machine->running_count;
  aihc_host_lock_release(machine->stop_lock);
  /* A cycle can have started during the call. */
  aihc_gc_snapshot_resume(capability, 0, NULL);
}

/* A safe call that saved the context of its thread. The record belongs to
   the OS thread of the call, and the calls of one OS thread nest: a call
   in a callback ends before the callback. See "Safe calls" in
   docs/multi-threaded-rts-design.md. */
struct AihcSafeCall {
  /* The enclosing safe call of the same OS thread. */
  AihcSafeCall *outer;
  /* The link of the safe_calls list of the capability. */
  AihcSafeCall *next;
  /* The link of the returner queue of the capability. */
  AihcSafeCall *waiting;
  AihcCapability *capability;
  AihcForeignFrame *frame;
  /* The thread of the call and its context: the stack pointer and the
     highest live frame. The thread continues at this stack pointer. */
  AihcThread *thread;
  uint8_t *stack_next;
  AihcValue *top;
  /* Not zero when the release gave the capability to a worker. */
  uint8_t handed;
  /* Not zero when the holder of the capability gave it to this call. */
  uint8_t granted;
};

static _Thread_local AihcSafeCall *aihc_safe_call_top;
/* Records that the calls of this OS thread can use again. */
static _Thread_local AihcSafeCall *aihc_safe_call_spare;
/* Not zero on an OS thread that aihc_handover_worker_run started. */
static _Thread_local int aihc_thread_is_handover_worker;

/* Whether a capability has threads to run now or later: a runnable thread,
   a thread in its inbox, or an IO request. */
static int aihc_capability_has_work(AihcCapability *capability) {
  return capability->run_queue_head != NULL ||
         capability->io_request_count != 0 || aihc_inbox_used(capability);
}

/* Make the lock and the condition of the handover, and the wake-up
   descriptors. The result is zero when the host has no threads. Only the
   holder of the capability calls this function. */
static int aihc_handover_prepare(AihcCapability *capability) {
  if (capability->handover_lock != NULL) {
    return 1;
  }
  if (!aihc_host_wake_prepare(capability->machine)) {
    return 0;
  }
  capability->handover_condition = aihc_host_condition_new();
  capability->handover_lock = aihc_host_lock_new();
  return 1;
}

/* Wait until a grant gives the capability to this OS thread as a worker.
   The caller holds the handover lock. */
static void aihc_handover_wait_grant_locked(AihcCapability *capability) {
  ++capability->spares_waiting;
  aihc_host_condition_broadcast(capability->handover_condition);
  while (capability->spare_grants == 0) {
    aihc_host_condition_wait(capability->handover_condition,
                             capability->handover_lock);
  }
  --capability->spare_grants;
  --capability->spares_waiting;
}

/* Bound threads. See "Bound threads" in docs/multi-threaded-rts-design.md.
   A bound thread runs only on the OS thread of its task. The capability
   that runs the thread first keeps it: the thread does not move to another
   capability after that. When the schedule of a capability selects a
   thread that must run on a different OS thread, it gives the capability
   to that OS thread, and the OS thread that gave it waits. */
struct AihcBoundTask {
  /* The link of the bound_tasks list of the machine. */
  AihcBoundTask *next;
  AihcMachine *machine;
  /* The number of the bound thread. A thread record can move, and its
     number does not change. */
  uint64_t thread_id;
  /* The capability of the thread, or null before its first schedule. */
  AihcCapability *capability;
  /* Not zero when a schedule gave the capability to this OS thread. */
  uint8_t granted;
  /* Not zero when the thread ended before it ran on this OS thread. */
  uint8_t cancelled;
};

/* The task of this OS thread, or null on an OS thread that is not bound. */
static _Thread_local AihcBoundTask *aihc_bound_task_current;
/* Not zero on the OS thread of a bound thread that ended. Such an OS thread
   ends when it would wait for a grant of a spare worker. */
static _Thread_local int aihc_thread_retired;

/* The task of a thread, or null when the thread is not bound. */
static AihcBoundTask *aihc_bound_task_find(AihcMachine *machine,
                                           uint64_t thread_id) {
  if (__atomic_load_n(&machine->bound_count, __ATOMIC_ACQUIRE) == 0) {
    return NULL;
  }
  aihc_host_lock_acquire(machine->bound_lock);
  AihcBoundTask *task = machine->bound_tasks;
  while (task != NULL && task->thread_id != thread_id) {
    task = task->next;
  }
  aihc_host_lock_release(machine->bound_lock);
  return task;
}

/* The task of a thread that the capability selects. A task that has no
   capability yet takes this one. */
static AihcBoundTask *aihc_bound_task_claim(AihcCapability *capability,
                                            const AihcThread *thread) {
  AihcMachine *machine = capability->machine;
  if (__atomic_load_n(&machine->bound_count, __ATOMIC_ACQUIRE) == 0) {
    return NULL;
  }
  aihc_host_lock_acquire(machine->bound_lock);
  AihcBoundTask *task = machine->bound_tasks;
  while (task != NULL && task->thread_id != thread->id) {
    task = task->next;
  }
  if (task != NULL && task->capability == NULL) {
    task->capability = capability;
  }
  AihcCapability *owner = task == NULL ? NULL : task->capability;
  aihc_host_lock_release(machine->bound_lock);
  if (owner != NULL && owner != capability) {
    aihc_fail("a bound thread moved to another capability");
  }
  return task;
}

/* Give the capability of a task to its OS thread. */
static void aihc_bound_grant(AihcBoundTask *task) {
  AihcMachine *machine = task->machine;
  aihc_host_lock_acquire(machine->bound_lock);
  task->granted = 1;
  aihc_host_condition_broadcast(machine->bound_condition);
  aihc_host_lock_release(machine->bound_lock);
}

/* Wait until a schedule gives the capability to the OS thread of a task.
   The result is zero when the thread of the task ended on another OS
   thread before it ran on this one. */
static int aihc_bound_wait(AihcBoundTask *task) {
  AihcMachine *machine = task->machine;
  aihc_host_lock_acquire(machine->bound_lock);
  while (!task->granted) {
    aihc_host_condition_wait(machine->bound_condition, machine->bound_lock);
  }
  task->granted = 0;
  int cancelled = task->cancelled;
  aihc_host_lock_release(machine->bound_lock);
  return !cancelled;
}

/* Give the capability to a spare worker, or start a worker when none
   waits. The caller holds the capability. */
static void aihc_spare_grant(AihcCapability *capability) {
  if (!aihc_handover_prepare(capability)) {
    aihc_fail("cannot give the capability to another OS thread");
  }
  int start = 0;
  aihc_host_lock_acquire(capability->handover_lock);
  ++capability->spare_grants;
  if (capability->spare_grants >
      capability->spares_waiting + capability->spares_starting) {
    ++capability->spares_starting;
    start = 1;
  }
  aihc_host_condition_broadcast(capability->handover_condition);
  aihc_host_lock_release(capability->handover_lock);
  if (start && !aihc_host_handover_worker_start(capability)) {
    aihc_fail("cannot start a worker");
  }
}

/* This OS thread gave the capability to another OS thread. Wait until it
   gets the capability again: an OS thread of a bound thread waits for its
   own grant, and another OS thread waits as a spare worker. The OS thread
   of a bound thread that ended does not wait. It ends. The caller does not
   hold the handover lock. */
static void aihc_os_thread_wait(AihcCapability *capability) {
  AihcBoundTask *own = aihc_bound_task_current;
  if (own != NULL) {
    if (!aihc_bound_wait(own)) {
      aihc_fail("a bound thread ended on another OS thread");
    }
    return;
  }
  if (aihc_thread_retired) {
    aihc_host_thread_exit();
  }
  aihc_host_lock_acquire(capability->handover_lock);
  aihc_handover_wait_grant_locked(capability);
  aihc_host_lock_release(capability->handover_lock);
}

/* The schedule of the capability selects the first thread of its run
   queue. When that thread must run on another OS thread, give the
   capability to that OS thread, and wait until this OS thread gets the
   capability again. The result is zero when this OS thread runs the
   thread. */
static int aihc_bound_switch(AihcCapability *capability) {
  AihcBoundTask *own = aihc_bound_task_current;
  if (own == NULL && __atomic_load_n(&capability->machine->bound_count,
                                     __ATOMIC_ACQUIRE) == 0) {
    return 0;
  }
  AihcBoundTask *task =
      aihc_bound_task_claim(capability, capability->run_queue_head);
  if (task == own) {
    return 0;
  }
  /* This OS thread can wait as a spare worker. */
  if (!aihc_handover_prepare(capability)) {
    aihc_fail("cannot give the capability to another OS thread");
  }
  capability->current_thread = NULL;
  capability->stack_next = NULL;
  aihc_stack_set_limit(capability);
  if (task != NULL) {
    aihc_bound_grant(task);
  } else {
    aihc_spare_grant(capability);
  }
  aihc_os_thread_wait(capability);
  return 1;
}

/* Remove the task of a thread that ended. The thread ended on the OS thread
   of its task: that OS thread is not bound any more, and it runs other
   threads until it would wait as a spare worker. A thread that ended
   before it ran on the OS thread of its task ends that OS thread. */
static void aihc_bound_thread_done(AihcMachine *machine, uint64_t thread_id) {
  if (__atomic_load_n(&machine->bound_count, __ATOMIC_ACQUIRE) == 0) {
    return;
  }
  aihc_host_lock_acquire(machine->bound_lock);
  AihcBoundTask **link = &machine->bound_tasks;
  while (*link != NULL && (*link)->thread_id != thread_id) {
    link = &(*link)->next;
  }
  AihcBoundTask *task = *link;
  if (task != NULL) {
    *link = task->next;
    __atomic_sub_fetch(&machine->bound_count, 1, __ATOMIC_RELEASE);
    if (task != aihc_bound_task_current) {
      task->cancelled = 1;
      task->granted = 1;
      aihc_host_condition_broadcast(machine->bound_condition);
    }
  }
  aihc_host_lock_release(machine->bound_lock);
  if (task != NULL && task == aihc_bound_task_current) {
    aihc_bound_task_current = NULL;
    aihc_thread_retired = 1;
    free(task);
  }
}

int64_t aihc_bind_thread(AihcCapability *capability, AihcThread *thread) {
  AihcMachine *machine = capability->machine;
  if (machine->bound_lock == NULL) {
    return 0;
  }
  AihcBoundTask *task = calloc(1, sizeof(*task));
  if (task == NULL) {
    aihc_fail("out of memory");
  }
  task->machine = machine;
  task->thread_id = thread->id;
  /* The object lock guards the end of a thread. A thread that ended gets no
     task. */
  int add = 0;
  aihc_object_lock(machine);
  if (thread->blocked_kind != AIHC_BLOCKED_FINISHED) {
    aihc_host_lock_acquire(machine->bound_lock);
    AihcBoundTask *each = machine->bound_tasks;
    while (each != NULL && each->thread_id != thread->id) {
      each = each->next;
    }
    if (each == NULL) {
      task->next = machine->bound_tasks;
      machine->bound_tasks = task;
      __atomic_add_fetch(&machine->bound_count, 1, __ATOMIC_RELEASE);
      add = 1;
    }
    aihc_host_lock_release(machine->bound_lock);
  }
  aihc_object_unlock(machine);
  if (!add) {
    free(task);
    return 1;
  }
  if (!aihc_host_bound_worker_start(task)) {
    aihc_fail("cannot start a bound thread");
  }
  return 1;
}

int64_t aihc_thread_bound(AihcCapability *capability, AihcThread *thread) {
  return aihc_bound_task_find(capability->machine, thread->id) != NULL;
}

AihcCapability *aihc_bound_worker_wait(AihcBoundTask *task) {
  if (!aihc_bound_wait(task)) {
    free(task);
    return NULL;
  }
  aihc_bound_task_current = task;
  /* The main thread can end on this OS thread after its bound thread
     ended. Then the process ends, as on a worker. */
  aihc_thread_is_handover_worker = 1;
  return task->capability;
}

_Noreturn void aihc_bound_worker_run(AihcCapability *capability) {
  aihc_lir_worker_enter(capability, aihc_schedule(capability));
  aihc_fail("a bound thread returned");
}

/* The holder of the capability is at a safepoint of the scheduler, and its
   last thread is suspended. Give the capability to the oldest returned
   safe call. When none waits and idle is not zero, leave the capability
   free. In both cases, wait until a grant gives the capability back to
   this OS thread. */
static void aihc_handover_yield(AihcCapability *capability, int idle) {
  aihc_host_lock_acquire(capability->handover_lock);
  AihcSafeCall *call = capability->returners_head;
  if (call == NULL && !idle) {
    aihc_host_lock_release(capability->handover_lock);
    return;
  }
  capability->current_thread = NULL;
  capability->stack_next = NULL;
  aihc_stack_set_limit(capability);
  if (call != NULL) {
    capability->returners_head = call->waiting;
    if (capability->returners_head == NULL) {
      capability->returners_tail = NULL;
    }
    call->waiting = NULL;
    __atomic_sub_fetch(&capability->returner_count, 1, __ATOMIC_SEQ_CST);
    call->granted = 1;
  } else {
    capability->handover_free = 1;
  }
  if (aihc_bound_task_current != NULL || aihc_thread_retired) {
    /* The wait of a spare worker wakes the returned call. This OS thread
       does not wait as a spare worker, so it wakes the call itself. */
    aihc_host_condition_broadcast(capability->handover_condition);
    aihc_host_lock_release(capability->handover_lock);
    aihc_os_thread_wait(capability);
    return;
  }
  aihc_handover_wait_grant_locked(capability);
  aihc_host_lock_release(capability->handover_lock);
}

/* Release the capability for a safe call and save the context of the
   thread, so another OS thread can run the capability during the call.
   The roots of the thread are in the foreign frame, and its stack keeps
   its frames up to the highest live frame, as for a suspended thread. The
   result is zero when the context cannot be saved. The caller then keeps
   the capability. */
static int aihc_handover_release(AihcCapability *capability,
                                 AihcForeignFrame *frame, AihcSafeCall *call) {
  AihcMachine *machine = capability->machine;
  AihcValue *top =
      aihc_safe_call_top_frame(capability, frame->count, frame->roots);
  if (top == NULL || capability->callback_frames != NULL ||
      !aihc_handover_prepare(capability)) {
    return 0;
  }
  if (call == NULL) {
    call = aihc_safe_call_spare;
    if (call != NULL) {
      aihc_safe_call_spare = call->outer;
    } else {
      call = malloc(sizeof(*call));
      if (call == NULL) {
        aihc_fail("out of memory");
      }
    }
    *call = (AihcSafeCall){
        .outer = aihc_safe_call_top, .capability = capability, .frame = frame};
    aihc_safe_call_top = call;
    call->next = capability->safe_calls;
    capability->safe_calls = call;
  }
  call->thread = capability->current_thread;
  call->stack_next = capability->stack_next;
  call->top = top;
  call->handed = 0;
  call->granted = 0;
  /* As at a context switch: claim the thunks of the update frames, so
     another thread waits for them, and mark the top of the stack. */
  aihc_thread_pause(capability, top);
  aihc_stack_note_top(top);
  /* Other threads can run on the capability during the call, so the
     thread stops here and runs again when the call returns. */
  if (aihc_eventlog_scheduler_enabled) {
    aihc_eventlog_foreign_call(capability, call->thread);
  }
  capability->current_thread = NULL;
  capability->stack_next = NULL;
  capability->pause_top = NULL;
  aihc_stack_set_limit(capability);
  int work = aihc_capability_has_work(capability);
  /* The count of safe calls goes up before a worker runs: the worker must
     not report a deadlock while this call can still give work. */
  if (machine->stop_lock != NULL) {
    aihc_host_lock_acquire(machine->stop_lock);
    if (!work) {
      --machine->running_count;
    }
    ++machine->foreign_count;
    aihc_host_condition_broadcast(machine->stop_condition);
    aihc_host_lock_release(machine->stop_lock);
  }
  int start = 0;
  aihc_host_lock_acquire(capability->handover_lock);
  if (work) {
    call->handed = 1;
    ++capability->spare_grants;
    if (capability->spare_grants >
        capability->spares_waiting + capability->spares_starting) {
      ++capability->spares_starting;
      start = 1;
    }
    aihc_host_condition_broadcast(capability->handover_condition);
  } else {
    capability->handover_free = 1;
  }
  aihc_host_lock_release(capability->handover_lock);
  if (start && !aihc_host_handover_worker_start(capability)) {
    aihc_fail("cannot start a worker");
  }
  frame->allow_callbacks = AIHC_FOREIGN_HANDOVER;
  return 1;
}

/* Take the capability back after a safe call that released it with
   aihc_handover_release, and restore the context of the thread. */
static void aihc_handover_acquire(AihcCapability *capability,
                                  AihcSafeCall *call) {
  AihcMachine *machine = capability->machine;
  int granted = 0;
  aihc_host_lock_acquire(capability->handover_lock);
  if (capability->handover_free) {
    capability->handover_free = 0;
  } else {
    if (capability->returners_tail == NULL) {
      capability->returners_head = call;
    } else {
      capability->returners_tail->waiting = call;
    }
    capability->returners_tail = call;
    __atomic_add_fetch(&capability->returner_count, 1, __ATOMIC_SEQ_CST);
    /* The holder gives the capability back at its next schedule: a
       context switch ends the running thread, and the wake-up ends an
       idle wait. */
    __atomic_store_n(&capability->context_switch, 1, __ATOMIC_SEQ_CST);
    __atomic_store_n(&capability->heap_limit, (uint8_t *)NULL,
                     __ATOMIC_SEQ_CST);
    aihc_host_wake(capability);
    while (!call->granted) {
      aihc_host_condition_wait(capability->handover_condition,
                               capability->handover_lock);
    }
    granted = 1;
  }
  aihc_host_lock_release(capability->handover_lock);
  if (machine->stop_lock != NULL) {
    aihc_host_lock_acquire(machine->stop_lock);
    if (!granted) {
      /* The free capability does not run during a stop. */
      while (machine->stop_requested) {
        aihc_host_condition_wait(machine->stop_condition, machine->stop_lock);
      }
      ++machine->running_count;
    }
    --machine->foreign_count;
    aihc_host_lock_release(machine->stop_lock);
    /* A granted capability counts as running, so it parks when a stop
       started after the grant. */
    if (granted) {
      aihc_safepoint(capability, 0, NULL);
    } else {
      aihc_gc_snapshot_resume(capability, 0, NULL);
    }
  }
  capability->current_thread = call->thread;
  capability->stack_next = call->stack_next;
  aihc_stack_enter_chunk(capability, call->top);
  if (aihc_eventlog_scheduler_enabled) {
    aihc_eventlog_run_thread(capability, call->thread);
  }
  aihc_stack_set_limit(capability);
  call->frame->allow_callbacks = AIHC_FOREIGN_SAFE;
}

static void aihc_stm_wake_waiters(AihcMachine *machine, int64_t mode);

/* Without workers, a transaction in retry can wait for a safe call of its
   capability. See aihc_stm_wait_request. When the call ends, each waiter
   runs its transaction again. If the transaction retries and no other
   thread can commit, it then raises BlockedIndefinitelyOnSTM. */
static void aihc_stm_wake_after_safe_call(AihcMachine *machine) {
  if (!machine->workers_active &&
      __atomic_load_n(&machine->stm_waiters, __ATOMIC_SEQ_CST) != NULL) {
    aihc_stm_wake_waiters(machine, AIHC_STM_WAIT_WOKEN);
  }
}

/* Remove the record of a safe call that ends. */
static void aihc_safe_call_end(AihcCapability *capability, AihcSafeCall *call) {
  AihcSafeCall **link = &capability->safe_calls;
  while (*link != call) {
    if (*link == NULL) {
      aihc_fail("a safe call is not on its capability");
    }
    link = &(*link)->next;
  }
  *link = call->next;
  aihc_safe_call_top = call->outer;
  call->outer = aihc_safe_call_spare;
  aihc_safe_call_spare = call;
}

/* The worker of a handover. It waits for a grant, and then it runs the
   threads of the capability. */
_Noreturn void aihc_handover_worker_run(AihcCapability *capability) {
  aihc_thread_is_handover_worker = 1;
  aihc_host_lock_acquire(capability->handover_lock);
  --capability->spares_starting;
  aihc_handover_wait_grant_locked(capability);
  aihc_host_lock_release(capability->handover_lock);
  aihc_lir_worker_enter(capability, aihc_schedule(capability));
  aihc_fail("a worker returned");
}

void aihc_foreign_enter(AihcCapability *capability, AihcForeignFrame *frame,
                        AihcSlot *roots, uint64_t count, const AihcSrt *srt,
                        uint64_t allow_callbacks) {
  *frame = (AihcForeignFrame){capability->foreign_frames, roots, count, srt,
                              allow_callbacks};
  aihc_thread_capability = capability;
  capability->foreign_frames = frame;
  /* A safe call can block for a long time, for example in waitpid. A stop
     that ran during a collection holds the capability. */
  if (allow_callbacks != AIHC_FOREIGN_SAFE || capability->stop_depth != 0) {
    return;
  }
  AihcMachine *machine = capability->machine;
  if (machine->stop_lock != NULL) {
    aihc_move_runnable_threads(capability, 0);
  }
  /* Other threads of the capability run during the call on another OS
     thread. Without other threads, the call only releases the capability
     for a stop, and a single-threaded program pays no handover. After the
     first handover, every safe call saves its context, because a returned
     call can take the free capability. */
  if ((capability->handover_lock != NULL ||
       aihc_capability_has_work(capability)) &&
      aihc_handover_release(capability, frame, NULL)) {
    return;
  }
  if (machine->stop_lock != NULL) {
    frame->allow_callbacks = AIHC_FOREIGN_RELEASED;
    aihc_capability_release(capability);
  }
}

void aihc_foreign_leave(AihcCapability *capability, AihcForeignFrame *frame) {
  AihcSafeCall *call = aihc_safe_call_top;
  if (call != NULL && call->frame != frame) {
    call = NULL;
  }
  if (frame->allow_callbacks == AIHC_FOREIGN_HANDOVER) {
    if (call == NULL) {
      aihc_fail("a safe call has no record");
    }
    aihc_handover_acquire(capability, call);
  } else if (frame->allow_callbacks == AIHC_FOREIGN_RELEASED) {
    aihc_capability_reacquire(capability);
  }
  if (call != NULL) {
    aihc_safe_call_end(capability, call);
    aihc_stm_wake_after_safe_call(capability->machine);
  }
  /* Other OS threads can add frames to the list during a handover, so the
     frame need not be the first. */
  AihcForeignFrame **link = &capability->foreign_frames;
  while (*link != frame) {
    if (*link == NULL) {
      aihc_fail("foreign frames are out of order");
    }
    link = &(*link)->previous;
  }
  *link = frame->previous;
}

AihcBackendEntry aihc_callback_create(AihcCapability *capability,
                                      AihcValue *closure,
                                      AihcCallbackSlot *slots, uint64_t count) {
  /* A local collection of another capability walks the list under the heap
     lock. */
  aihc_heap_lock(capability->machine);
  AihcBackendEntry entry =
      aihc_callback_create_locked(capability, closure, slots, count);
  aihc_heap_unlock(capability->machine);
  return entry;
}

static AihcBackendEntry aihc_callback_create_locked(AihcCapability *capability,
                                                    AihcValue *closure,
                                                    AihcCallbackSlot *slots,
                                                    uint64_t count) {
  for (uint64_t index = 0; index < count; ++index) {
    AihcCallbackSlot *slot = &slots[index];
    AihcCallbackSlot *registered = aihc_callback_slots;
    while (registered != NULL && registered != slot) {
      registered = registered->next;
    }
    if (registered == NULL) {
      slot->next = aihc_callback_slots;
      aihc_callback_slots = slot;
    }
    if (slot->closure == NULL) {
      slot->capability = capability;
      slot->closure = closure;
      return slot->entry;
    }
  }
  aihc_fail("foreign callback pool is exhausted");
}

void aihc_free_haskell_fun_ptr(AihcBackendEntry entry) {
  if (entry == NULL) {
    return;
  }
  aihc_heap_lock(&aihc_machine);
  for (AihcCallbackSlot *slot = aihc_callback_slots; slot != NULL;
       slot = slot->next) {
    if (slot->entry == entry && slot->closure != NULL) {
      slot->closure = NULL;
      slot->capability = NULL;
      aihc_heap_unlock(&aihc_machine);
      return;
    }
  }
  aihc_heap_unlock(&aihc_machine);
  aihc_fail("invalid foreign callback release");
}

void hs_free_fun_ptr(AihcBackendEntry entry) {
  aihc_free_haskell_fun_ptr(entry);
}

void freeHaskellFunctionPtr(void *entry) {
  aihc_free_haskell_fun_ptr((AihcBackendEntry)entry);
}

static void aihc_callback_frame_enter(AihcCallbackFrame *frame,
                                      AihcCapability *capability,
                                      AihcValue *closure,
                                      AihcCallbackSlot *slot,
                                      const AihcInfo *stop_info) {
  /* During a handover, other OS threads can add frames to the list, and
     the call of this OS thread has a record. */
  AihcSafeCall *call = aihc_safe_call_top;
  int handover = call != NULL && call->capability == capability &&
                 call->frame->allow_callbacks == AIHC_FOREIGN_HANDOVER;
  AihcForeignFrame *foreign =
      handover ? call->frame : capability->foreign_frames;
  if (foreign != NULL && foreign->allow_callbacks == AIHC_FOREIGN_UNSAFE) {
    aihc_fail("an unsafe foreign call cannot enter a Haskell callback");
  }
  /* The callback runs Haskell code, so it needs the capability that the
     safe call gave up. The callback leave gives it up again. */
  if (handover && call != NULL) {
    aihc_handover_acquire(capability, call);
  } else if (foreign != NULL &&
             foreign->allow_callbacks == AIHC_FOREIGN_RELEASED) {
    aihc_capability_reacquire(capability);
    foreign->allow_callbacks = AIHC_FOREIGN_SAFE;
  }
  *frame = (AihcCallbackFrame){0};
  frame->previous = capability->callback_frames;
  frame->capability = capability;
  /* The capability can collect its local heap when it takes the
     capability again, and that collection can move the closure of a slot. */
  frame->closure = slot != NULL ? slot->closure : closure;
  frame->stack_limit = capability->stack_limit;
  capability->callback_frames = frame;
  /* The callback runs on the stack of the thread that made the foreign call.
     Its stop frame goes above the frames of that thread. When the callback
     enters the stop frame, the stack pointer is back where it was. A
     collector walks the frames of a chunk through their parents, and it
     records that it scanned every frame below the first frame of the walk.
     Thus the field of the stop frame is the top frame of the foreign call,
     the parent of the stop frame. Without it, a collection in the callback
     does not scan the frames of the caller. */
  AihcValue *parent =
      foreign == NULL
          ? NULL
          : aihc_top_live_frame(capability, foreign->count, foreign->roots);
  frame->continuation = aihc_stack_push(capability, 2, &parent);
  frame->continuation->header = aihc_frame_word(stop_info);
  frame->continuation->fields[0] = (AihcSlot)(uintptr_t)parent;
  aihc_stack_enter_chunk(capability, frame->continuation);
}

void aihc_callback_enter(AihcCallbackFrame *frame, AihcBackendEntry entry,
                         const AihcInfo *stop_info) {
  AihcCallbackSlot *slot = aihc_callback_slots;
  while (slot != NULL && slot->entry != entry) {
    slot = slot->next;
  }
  if (slot == NULL || slot->closure == NULL) {
    aihc_fail("invalid foreign callback");
  }
  aihc_callback_frame_enter(frame, slot->capability, NULL, slot, stop_info);
}

void aihc_callback_export_enter(AihcCallbackFrame *frame, AihcValue *closure,
                                const AihcInfo *stop_info) {
  AihcCapability *capability = aihc_thread_capability;
  if (capability == NULL || capability->foreign_frames == NULL) {
    aihc_fail("a foreign export was called outside a foreign call of Haskell "
              "code");
  }
  aihc_callback_frame_enter(frame, capability, closure, NULL, stop_info);
}

AihcCapability *aihc_callback_machine(AihcCallbackFrame *frame) {
  return frame->capability;
}

AihcValue *aihc_callback_closure(AihcCallbackFrame *frame) {
  return frame->closure;
}

AihcValue *aihc_callback_continuation(AihcCallbackFrame *frame) {
  return frame->continuation;
}

void aihc_callback_return(AihcCapability *capability, uint64_t result) {
  if (capability->callback_frames == NULL) {
    aihc_fail("callback return has no callback frame");
  }
  capability->callback_frames->result = result;
  capability->callback_frames->complete = 1;
}

uint64_t aihc_callback_leave(AihcCallbackFrame *frame) {
  if (!frame->complete || frame->capability->callback_frames != frame) {
    aihc_fail("a foreign callback did not complete synchronously");
  }
  uint64_t result = frame->result;
  AihcCapability *capability = frame->capability;
  capability->callback_frames = frame->previous;
  capability->stack_limit = frame->stack_limit;
  AihcSafeCall *call = aihc_safe_call_top;
  if (call != NULL && call->capability == capability &&
      call->frame->allow_callbacks == AIHC_FOREIGN_SAFE &&
      capability->stop_depth == 0 && capability->callback_frames == NULL &&
      aihc_handover_release(capability, call->frame, call)) {
    return result;
  }
  AihcForeignFrame *foreign = call != NULL && call->capability == capability
                                  ? call->frame
                                  : capability->foreign_frames;
  if (foreign != NULL && foreign->allow_callbacks == AIHC_FOREIGN_SAFE &&
      capability->machine->stop_lock != NULL && capability->stop_depth == 0 &&
      capability->callback_frames == NULL) {
    foreign->allow_callbacks = AIHC_FOREIGN_RELEASED;
    aihc_capability_release(capability);
  }
  return result;
}

/* Static objects are not visited here. They never move, so a collector marks
   and scans the ones it finds reachable instead of treating all of them as
   roots. */
/* A thread record is in gen2 and never moves, but its resumption and its
   transaction name objects of the capability that runs the thread. These
   fields and the blackhole queues are roots of the capability, not fields
   of a global object. Thus
   a store into them needs no write barrier. Each thread with a stack is
   visited. A thread that nothing reaches keeps them until a gen2 cycle
   frees its record. A thread with a resumption is on the run queue. */
/* A transaction and its logs belong to one thread, and only that thread
   reads or changes them. A log entry is a young object, but a collection
   can promote the transaction or an older entry into gen2 first. The store
   of the next entry then gives a global object a young referent. A local
   collection without a stop does not scan the gen2 entries of its
   remembered set, so every collection updates these links here. */
static void aihc_visit_log_links(AihcMachine *machine,
                                 AihcTransactionWrite **log,
                                 AihcRootVisitor visitor, void *context) {
  for (AihcTransactionWrite **link = log; *link != NULL;
       link = &(*link)->next) {
    *link = aihc_visit_pointer(*link, visitor, context);
    AihcTransactionWrite *entry = *link;
    if (!aihc_value_is_young(machine, entry)) {
      entry->value = visitor(entry->value, context);
    }
  }
}

static void aihc_visit_transaction_links(AihcMachine *machine,
                                         AihcTransaction **transaction,
                                         AihcRootVisitor visitor,
                                         void *context) {
  for (AihcTransaction **link = transaction; *link != NULL;
       link = &(*link)->parent) {
    *link = aihc_visit_pointer(*link, visitor, context);
    AihcTransaction *each = *link;
    if (!aihc_value_is_young(machine, each)) {
      aihc_visit_log_links(machine, &each->writes, visitor, context);
      aihc_visit_log_links(machine, &each->reads, visitor, context);
    }
  }
}

static void aihc_visit_thread_roots(AihcMachine *machine,
                                    const AihcCapability *owner,
                                    AihcRootVisitor visitor, void *context) {
  for (AihcStack *stack = machine->stacks; stack != NULL; stack = stack->next) {
    AihcThread *thread = stack->thread;
    if (owner != NULL && thread->capability != owner->index) {
      continue;
    }
    aihc_visit_one_thread_roots(machine, thread, visitor, context);
  }
}

/* Whether the value field of a resumption is a pointer: the value of a
   continuation or of an application, or the value of a put or the
   exception of a throwTo that a cancelled wait does again. */
static int aihc_resume_value_is_pointer(uint64_t kind, uint64_t count) {
  switch (kind) {
  case AIHC_RESUME_CONTINUE:
  case AIHC_RESUME_APPLY:
    return count == 1;
  case AIHC_RESUME_WAIT:
    return count == AIHC_WAIT_MVAR_PUT || count == AIHC_WAIT_THROW_TO;
  default:
    return 0;
  }
}

void aihc_visit_one_thread_roots(AihcMachine *machine, AihcThread *thread,
                                 AihcRootVisitor visitor, void *context) {
  aihc_visit_transaction_links(machine, &thread->transaction, visitor, context);
  thread->queues = aihc_visit_pointer(thread->queues, visitor, context);
  aihc_visit_value(&thread->resume_function, visitor, context);
  aihc_visit_value(&thread->resume_continuation, visitor, context);
  if (aihc_resume_value_is_pointer(thread->resume_kind, thread->resume_count)) {
    thread->resume_value = visitor(thread->resume_value, context);
  }
  /* A global queue of the thread can name an older young queue of the
     thread. A local collection without a stop drops the global objects
     from the remembered set, so every collection updates these links
     here. The collector holds the object lock, which guards the links. */
  for (AihcBlackholeQueue *queue = thread->queues; queue != NULL;
       queue = queue->next) {
    if (!aihc_value_is_young(machine, queue)) {
      queue->next = aihc_visit_pointer(queue->next, visitor, context);
    }
  }
}

void aihc_visit_capability_roots(AihcCapability *capability,
                                 AihcRootVisitor visitor, void *context) {
  for (AihcCallbackSlot *slot = aihc_callback_slots; slot != NULL;
       slot = slot->next) {
    if (slot->capability == capability) {
      aihc_visit_value(&slot->closure, visitor, context);
    }
  }
  for (AihcCallbackFrame *frame = capability->callback_frames; frame != NULL;
       frame = frame->previous) {
    aihc_visit_value(&frame->closure, visitor, context);
    aihc_visit_value(&frame->continuation, visitor, context);
  }
  aihc_visit_value(&capability->signal_dispatch, visitor, context);
  /* The dead weak objects keep their finalizers until a finalizer thread
     runs them. */
  for (uint64_t index = 0; index < capability->weak_queue_count; ++index) {
    capability->weak_queue[index] =
        aihc_visit_pointer(capability->weak_queue[index], visitor, context);
  }
  for (AihcForeignFrame *frame = capability->foreign_frames; frame != NULL;
       frame = frame->previous) {
    for (uint64_t index = 0; index < frame->count; ++index) {
      frame->roots[index] = visitor(frame->roots[index], context);
    }
  }
  /* A thread in a safe call that saved its context is in no queue and does
     not run. */
  for (AihcSafeCall *call = capability->safe_calls; call != NULL;
       call = call->next) {
    call->thread = aihc_visit_pointer(call->thread, visitor, context);
  }
  aihc_visit_value(&capability->deadlock_exception, visitor, context);
  aihc_visit_value(&capability->selected_resume.function, visitor, context);
  aihc_visit_value(&capability->selected_resume.continuation, visitor, context);
  if (aihc_resume_value_is_pointer(capability->selected_resume.kind,
                                   capability->selected_resume.count)) {
    capability->selected_resume.value =
        visitor(capability->selected_resume.value, context);
  }
  capability->current_thread =
      aihc_visit_pointer(capability->current_thread, visitor, context);
  capability->run_queue_head =
      aihc_visit_pointer(capability->run_queue_head, visitor, context);
  capability->run_queue_tail =
      aihc_visit_pointer(capability->run_queue_tail, visitor, context);
  /* Other capabilities append to the inbox under its lock, also during a
     local collection of this capability. */
  if (capability->inbox_lock != NULL) {
    aihc_host_lock_acquire(capability->inbox_lock);
  }
  capability->inbox_head =
      aihc_visit_pointer(capability->inbox_head, visitor, context);
  capability->inbox_tail =
      aihc_visit_pointer(capability->inbox_tail, visitor, context);
  if (capability->inbox_lock != NULL) {
    aihc_host_lock_release(capability->inbox_lock);
  }
  capability->io_requests_head =
      aihc_visit_pointer(capability->io_requests_head, visitor, context);
  capability->io_requests_tail =
      aihc_visit_pointer(capability->io_requests_tail, visitor, context);
  /* Only the capability links and unlinks its waiting requests, and it
     does so without a write barrier. A request can be older than the
     requests and the objects that it names. Thus the fields of each
     waiting request are roots of the capability, as the fields of a thread
     record are. A request is pinned, so it does not move. */
  for (AihcIoRequest *request = capability->io_requests_head; request != NULL;
       request = request->next) {
    (void)aihc_visit_runtime_object((AihcValue *)request, visitor, context);
  }
  aihc_visit_host_roots(capability, visitor, context);
}

void aihc_visit_machine_roots(AihcMachine *machine, uint64_t root_count,
                              AihcSlot *roots, AihcRootVisitor visitor,
                              void *context) {
  aihc_visit_thread_roots(machine, NULL, visitor, context);
  aihc_visit_value(&machine->global_array, visitor, context);
  for (uint64_t index = 0; index < machine->global_count; ++index) {
    machine->globals[index] = visitor(machine->globals[index], context);
  }
  for (uint64_t index = 0; index < root_count; ++index) {
    roots[index] = visitor(roots[index], context);
  }
  for (uint64_t index = 0; index < machine->transaction_timer_count; ++index) {
    machine->transaction_timers[index] = aihc_visit_pointer(
        machine->transaction_timers[index], visitor, context);
  }
  aihc_visit_value(&machine->weak_dispatch, visitor, context);
  for (uint64_t index = 0; index < 3; ++index) {
    aihc_rts_set_root(
        index, aihc_visit_pointer(aihc_rts_root(index), visitor, context));
  }
}

void aihc_visit_roots(AihcCapability *capability, uint64_t root_count,
                      AihcSlot *roots, AihcRootVisitor visitor, void *context) {
  aihc_visit_capability_roots(capability, visitor, context);
  aihc_visit_machine_roots(capability->machine, root_count, roots, visitor,
                           context);
}

/* The roots of a local collection that runs while the other capabilities
   run: the roots of the capability, the roots of the caller, and the roots
   of the threads of the capability. The roots of the machine and the
   threads of other capabilities name no object of this local heap. */
void aihc_visit_local_roots(AihcCapability *capability, uint64_t root_count,
                            AihcSlot *roots, AihcRootVisitor visitor,
                            void *context) {
  aihc_visit_capability_roots(capability, visitor, context);
  for (uint64_t index = 0; index < root_count; ++index) {
    roots[index] = visitor(roots[index], context);
  }
  aihc_visit_thread_roots(capability->machine, capability, visitor, context);
}

void aihc_ensure_heap(AihcCapability *capability, uint64_t words,
                      uint64_t root_count, AihcSlot *roots,
                      const AihcSrt *srt) {
  aihc_gc_ensure(capability, words, root_count, roots, srt);
}

/* Place one object in heap the caller has already reserved. Compiled code
   inlines the same two steps - bump the heap pointer, write the header - and
   the slow apply path below is the only caller left in the runtime. */
static AihcValue *aihc_place_node(AihcCapability *capability,
                                  const AihcInfo *info, uint64_t words) {
  AihcValue *value = aihc_gc_allocate(capability, words);
  value->header = aihc_make_header(info);
  return value;
}

/* One stage of a constructor that is not saturated yet. Its width is not in
   the info table - every stage of the constructor shares one - so the caller
   names the slots and the object records them in field zero. */
static AihcValue *aihc_place_partial(AihcCapability *capability,
                                     const AihcInfo *info, uint64_t applied) {
  AihcValue *value = aihc_place_node(capability, info, 2 + applied);
  value->fields[0] = applied;
  return value;
}

uint64_t aihc_allocation_count(const AihcCapability *capability) {
  return capability->allocation_count;
}

void aihc_reset_allocation_count(AihcCapability *capability) {
  capability->allocation_count = 0;
}

uint64_t aihc_heap_allocated_bytes(AihcCapability *capability) {
  aihc_heap_account(capability);
  return capability->heap_allocated_bytes;
}

void aihc_reset_heap_allocated_bytes(AihcCapability *capability) {
  aihc_heap_account(capability);
  capability->heap_allocated_bytes = 0;
}

/* The stage of a closure after the given number of stages. Closures keep a
   chain of info tables: each stage names the slots it holds and points at
   the stage after it. */
const AihcInfo *aihc_next_application_info(const AihcInfo *info,
                                           uint64_t stages,
                                           uint64_t supplied_count) {
  const AihcInfo *next = info;
  for (uint64_t stage = 0; stage < stages; ++stage) {
    const AihcInfo *current = next;
    /* Only a closure that takes two or more groups has a next stage. */
    if (current->remaining_arity < 2) {
      aihc_fail("application does not match static info-table transition");
    }
    next = aihc_info_next(current);
    if (next == NULL || next->remaining_arity + 1 != current->remaining_arity ||
        next->field_count < current->field_count) {
      aihc_fail("application does not match static info-table transition");
    }
  }
  if (next->field_count - info->field_count != supplied_count) {
    aihc_fail("application does not match static info-table transition");
  }
  return next;
}

/* The info table a partial constructor takes on once it has the given slots.
   A stage that fills the last slot becomes the saturated constructor and
   drops the applied count; every earlier stage keeps the shared partial info
   table it already has. */
const AihcInfo *aihc_applied_constructor_info(const AihcInfo *info,
                                              uint64_t applied) {
  if (info->object_kind != AIHC_OBJECT_PARTIAL_CONSTRUCTOR) {
    aihc_fail("applied a value that is not a partial constructor");
  }
  const AihcInfo *saturated = aihc_info_next(info);
  if (saturated == NULL) {
    aihc_fail("applied a value that is not a partial constructor");
  }
  if (applied > saturated->field_count) {
    aihc_fail("constructor application overruns the constructor");
  }
  return applied == saturated->field_count ? saturated : info;
}

/* Extend one object by the given slots. A closure grows by the given number
   of stages of its own chain; a partial constructor keeps its single shared
   info table until the last slot arrives and it becomes the saturated
   constructor. */
static AihcValue *aihc_copy_with_fields(AihcCapability *capability,
                                        AihcValue **value_pointer,
                                        uint64_t stages, uint64_t count,
                                        const AihcSlot *fields,
                                        AihcValue **continuation_pointer) {
  AihcValue *value = *value_pointer;
  const AihcInfo *info = aihc_value_info_table(value);
  int partial = info->object_kind == AIHC_OBJECT_PARTIAL_CONSTRUCTOR;
  uint64_t original_count =
      partial ? aihc_partial_applied(value) : info->field_count;
  const AihcInfo *next_info =
      partial ? aihc_applied_constructor_info(info, original_count + count)
              : aihc_next_application_info(info, stages, count);
  /* Both stages of a constructor index the saturated bitmap, so the pointer
     map of the arriving slots is the same array either way. */
  const uint8_t *field_is_pointer = next_info->field_is_pointer;
  int next_partial = next_info->object_kind == AIHC_OBJECT_PARTIAL_CONSTRUCTOR;
  uint64_t words =
      next_partial ? 2 + original_count + count : aihc_object_words(next_info);

  uint64_t pointer_count = 0;
  for (uint64_t index = 0; index < count; ++index) {
    if (field_is_pointer[original_count + index]) {
      ++pointer_count;
    }
  }
  AihcSlot roots[2 + pointer_count];
  /* The caller removed the tag. A root obeys the rule for pointer tags. */
  roots[0] = aihc_tag_pointer(value, aihc_info_tag(info));
  roots[1] = (AihcSlot)*continuation_pointer;
  uint64_t root_index = 2;
  for (uint64_t index = 0; index < count; ++index) {
    if (field_is_pointer[original_count + index]) {
      roots[root_index++] = fields[index];
    }
  }

  /* The apply helper is entered by a tail call, so the static references of
     the function that applied the value are dead: the roots above carry
     everything the application needs. */
  aihc_ensure_heap(capability, words, 2 + pointer_count, roots, NULL);
  value = aihc_untag(roots[0]);
  *value_pointer = value;
  *continuation_pointer = (AihcValue *)roots[1];

  /* The stage that fills the last slot becomes a saturated node and drops the
     applied count, so the result decides the allocator, not the source. */
  AihcValue *copy =
      next_partial
          ? aihc_place_partial(capability, next_info, original_count + count)
          : aihc_place_node(capability, next_info, words);
  const AihcSlot *original_fields = partial ? aihc_partial_fields_const(value)
                                            : aihc_value_fields_const(value);
  AihcSlot *copy_fields =
      next_partial ? aihc_partial_fields(copy) : aihc_value_fields(copy);
  for (uint64_t index = 0; index < original_count; ++index) {
    copy_fields[index] = original_fields[index];
  }
  root_index = 2;
  for (uint64_t index = 0; index < count; ++index) {
    copy_fields[original_count + index] =
        field_is_pointer[original_count + index] ? roots[root_index++]
                                                 : fields[index];
  }
  return (AihcValue *)(uintptr_t)aihc_tag_pointer(copy,
                                                  aihc_info_tag(next_info));
}

/* A thread record is in the global heap from the start: a ThreadId# can
   move between capabilities, and the record never moves. The new stack
   goes into *stack: the head of the stack list of the machine is not the
   new stack when another capability makes a thread at the same time. */
static AihcThread *aihc_thread_new(AihcCapability *capability,
                                   AihcStack **stack) {
  AihcThread *thread = (AihcThread *)aihc_gc_allocate_global(
      capability, aihc_record_words(sizeof(*thread)));
  thread->header = (AihcSlot)(uintptr_t)&aihc_thread_info;
  thread->id = __atomic_add_fetch(&capability->machine->next_thread_id, 1,
                                  __ATOMIC_RELAXED);
  thread->resume_kind = AIHC_RESUME_NONE;
  thread->spark = 0;
  thread->saved_errno = 0;
  thread->resume_function = NULL;
  thread->resume_continuation = NULL;
  thread->resume_value = 0;
  thread->resume_count = 0;
  thread->stm_retry_token = 0;
  thread->next = NULL;
  thread->transaction = NULL;
  thread->queues = NULL;
  thread->capability = capability->index;
  thread->mask_state = AIHC_MASK_UNMASKED;
  thread->blocked_kind = AIHC_BLOCKED_NONE;
  thread->blocked_on = NULL;
  thread->wait_epoch = 0;
  thread->pending_head = NULL;
  thread->pending_tail = NULL;
  thread->async_exception = NULL;
  thread->async_next = NULL;
  thread->async_listed = 0;
  *stack = aihc_stack_new(capability, thread);
  if (aihc_eventlog_scheduler_enabled) {
    aihc_eventlog_create_thread(capability, thread);
  }
  return thread;
}

/* The result is a pointer, because the lowering declares the result of this
   call as an address. A pointer is four bytes on a 32-bit target. */
AihcThread *aihc_my_thread_id(AihcCapability *capability) {
  return capability->current_thread;
}

/* The number of a thread, as rts_getThreadId in the GHC RTS API. A library
   gives the ThreadId# to C as an address, for example text-show. */
uint64_t rts_getThreadId(void *thread) { return ((AihcThread *)thread)->id; }

/* The thread can run on a different capability, and that capability can
   change the state at the same time. The result is a snapshot, as in GHC.

   A transaction that retries waits in a timer request, and only such a wait
   makes a timer request. Thus an IO wait on a timer request is an STM wait.
   The object lock guards the wait fields, so the request stays the request
   of the wait while the call reads it. */
int64_t aihc_set_deadlock_exception(AihcCapability *capability,
                                    AihcValue *exception) {
  AihcMachine *machine = capability->machine;
  if (__atomic_load_n(&machine->deadlock_capability, __ATOMIC_SEQ_CST) !=
      NULL) {
    return 0;
  }
  capability->deadlock_exception = exception;
  __atomic_store_n(&machine->deadlock_capability, capability, __ATOMIC_SEQ_CST);
  return 1;
}

int64_t aihc_thread_status(AihcCapability *capability, AihcThread *thread) {
  AihcMachine *machine = capability->machine;
  aihc_object_lock(machine);
  int64_t kind = (int64_t)thread->blocked_kind;
  if (kind == AIHC_BLOCKED_IO &&
      ((const AihcIoRequest *)thread->blocked_on)->kind == AIHC_IO_TIMER) {
    kind = AIHC_BLOCKED_STM;
  }
  aihc_object_unlock(machine);
  return kind;
}

/* Append a list of threads to a queue. Thread records are global, and the
   link replaces a null link, so it needs no barrier: an append into an
   inbox runs under the inbox lock, which a barrier must not wait under. */
static void aihc_queue_append(AihcThread **head, AihcThread **tail,
                              AihcThread *first, AihcThread *last) {
  if (*tail == NULL) {
    __atomic_store_n(head, first, __ATOMIC_SEQ_CST);
  } else {
    (*tail)->next = first;
  }
  *tail = last;
}

/* A thread comes before a spark. Ask a capability that runs a spark thread for
   a switch at its next heap check. The capability can write its heap limit at
   the same time, and then the request is lost. A later heap check finds the
   thread in the inbox. See aihc_spark_check. */
static void aihc_spark_interrupt(AihcCapability *capability) {
  __atomic_store_n(&capability->context_switch, 1, __ATOMIC_SEQ_CST);
  __atomic_store_n(&capability->heap_limit, (uint8_t *)NULL, __ATOMIC_SEQ_CST);
}

/* Put a thread on the run queue of its own capability. A woken thread goes
   back to the capability that ran it, because its stack can name objects of
   the local heap of that capability. Another capability gets the thread in
   its inbox, and a wake-up when it is in the idle wait. The idle wait sets
   its flag before it looks at the inbox for the last time, and the flag and
   the inbox are in this order here. Thus either the wait finds the thread,
   or this function finds the flag. */
static void aihc_enqueue_thread(AihcCapability *capability,
                                AihcThread *thread) {
  if (thread->next != NULL) {
    aihc_fail("attempted to enqueue an already queued thread");
  }
  AihcCapability *target =
      capability->machine->capabilities[thread->capability];
  if (target == capability) {
    aihc_queue_append(&target->run_queue_head, &target->run_queue_tail, thread,
                      thread);
    return;
  }
  aihc_host_lock_acquire(target->inbox_lock);
  aihc_queue_append(&target->inbox_head, &target->inbox_tail, thread, thread);
  aihc_host_lock_release(target->inbox_lock);
  if (__atomic_load_n(&target->idle, __ATOMIC_SEQ_CST)) {
    aihc_host_wake(target);
  } else if (__atomic_load_n(&target->spark_running, __ATOMIC_RELAXED)) {
    aihc_spark_interrupt(target);
  }
}

/* Move the inbox of a capability into its run queue. */
static void aihc_take_inbox(AihcCapability *capability) {
  if (capability->inbox_lock == NULL) {
    return;
  }
  aihc_host_lock_acquire(capability->inbox_lock);
  AihcThread *first = capability->inbox_head;
  AihcThread *last = capability->inbox_tail;
  capability->inbox_head = NULL;
  capability->inbox_tail = NULL;
  aihc_host_lock_release(capability->inbox_lock);
  if (first != NULL) {
    aihc_queue_append(&capability->run_queue_head, &capability->run_queue_tail,
                      first, last);
  }
}

/* Whether the inbox of a capability holds a thread. */
static int aihc_inbox_used(AihcCapability *capability) {
  if (capability->inbox_lock == NULL) {
    return 0;
  }
  aihc_host_lock_acquire(capability->inbox_lock);
  int used = capability->inbox_head != NULL;
  aihc_host_lock_release(capability->inbox_lock);
  return used;
}

static AihcThread *aihc_dequeue_thread(AihcCapability *capability) {
  AihcThread *thread = capability->run_queue_head;
  if (thread == NULL) {
    aihc_fail("no runnable threads");
  }
  capability->run_queue_head = thread->next;
  if (capability->run_queue_head == NULL) {
    capability->run_queue_tail = NULL;
  }
  /* The link to the next thread is deleted from an old record. The barrier
     shades it, so a gen2 cycle that took its snapshot with the thread on
     the queue still marks the threads behind it. */
  aihc_write_barrier(capability, (AihcValue *)thread);
  thread->next = NULL;
  return thread;
}

void aihc_set_field(AihcCapability *capability, AihcValue *value,
                    uint64_t index, AihcSlot field) {
  aihc_count_escape(capability, value, field);
  aihc_write_barrier(capability, value);
  __atomic_store_n(&aihc_value_fields(value)[index], field, __ATOMIC_RELEASE);
}

void aihc_set_exit_status(AihcCapability *capability, int64_t status) {
  capability->machine->exit_status = status;
}

int64_t aihc_get_exit_status(const AihcCapability *capability) {
  return capability->machine->exit_status;
}

static AihcCapability aihc_initial_capability;

AihcCapability *aihc_machine_initialize(void) {
  if (aihc_initial_capability.heap_start == NULL) {
    static AihcCapability *initial_capabilities[1] = {&aihc_initial_capability};
    aihc_machine = (AihcMachine){.capabilities = initial_capabilities,
                                 .capability_count = 1};
    aihc_initial_capability = (AihcCapability){.machine = &aihc_machine};
    aihc_gc_init(&aihc_initial_capability);
    aihc_machine.next_stable_name = 1;
    aihc_machine.io_backend = aihc_host_io_backend();
    aihc_process_capability = &aihc_initial_capability;
  }
  return &aihc_initial_capability;
}

/* The program arguments and the environment are roots of the machine,
   which every capability reads, and a local collection without a stop does
   not visit the roots of the machine. With several capabilities, an array
   that a capability installs is in its local heap, so the install takes an
   immovable copy outside the heap. A collection takes the copy for a static
   object. A later install does not free it, because a reader on another
   capability can still read it, and installs are rare. */
void *aihc_rts_publish_array(void *opaque_array) {
  AihcByteArray *array = opaque_array;
  if (aihc_machine.capability_count < 2 ||
      !aihc_value_is_young(&aihc_machine, array)) {
    return array;
  }
  size_t size = (size_t)array->size;
  /* A pinned array has a block header before it. This copy is not on a
     pinned list, thus its block header is zero. */
  AihcPinnedBlock *block =
      calloc(1, sizeof(AihcPinnedBlock) + sizeof(AihcByteArray) +
                    (size == 0 ? 1 : size));
  if (block == NULL) {
    aihc_fail("out of memory");
  }
  AihcByteArray *copy = (AihcByteArray *)block->object;
  *copy = (AihcByteArray){.header =
                              (AihcSlot)(uintptr_t)&aihc_pinned_byte_array_info,
                          .size = array->size};
  memcpy(aihc_byte_array_payload(copy), aihc_byte_array_payload(array), size);
  return copy;
}

/* Host imports need fixed addresses. Retained process data can move after
 * import. */
static void aihc_finish_imports(AihcCapability *capability) {
  for (uint64_t index = 0; index < 3; ++index) {
    AihcValue *source = aihc_rts_root(index);
    if (source == NULL) {
      continue;
    }
    int64_t bytes;
    if (index == 0) {
      bytes = aihc_program_arguments_size();
    } else if (index == 1) {
      bytes = aihc_program_environment_size();
    } else {
      bytes = (int64_t)aihc_byte_array_get_size(source);
    }
    if (bytes == 0) {
      aihc_rts_set_root(index, NULL);
      continue;
    }
    aihc_ensure_heap(capability, aihc_byte_array_words(bytes, 0, 1), 0, NULL,
                     NULL);
    source = aihc_rts_root(index);
    void *array = aihc_byte_array_new(capability, bytes);
    memcpy(aihc_byte_array_contents(array), aihc_byte_array_contents(source),
           (size_t)bytes);
    aihc_rts_set_root(index, array);
  }
}

void (*aihc_program_start_hook)(void);

AihcCapability *aihc_machine_new(uint64_t global_count) {
  AihcCapability *capability = aihc_machine_initialize();
  if (capability->machine->program_started) {
    aihc_fail("program capability already started");
  }
  if (capability->root_frames != NULL) {
    aihc_fail("program start requires completed host scopes");
  }
  aihc_finish_imports(capability);
  /* Startup scopes have ended. Collect temporary imports before the limit
   * applies. */
  aihc_gc_collect(capability, 0, 0, NULL, NULL);
  aihc_gc_apply_options(capability);
  capability->machine->heap_max_bytes = aihc_rts_heap_max_bytes();
  capability->machine->heap_limit_enabled = aihc_rts_heap_limit_enabled() != 0;
  capability->machine->soft_limit_bytes = aihc_gc_soft_limit();
  aihc_gc_apply_limit(capability);
  aihc_gc_collect(capability, 0, 0, NULL, NULL);
  /* The capabilities exist now, and the main thread does not. */
  aihc_eventlog_start(capability->machine);
  if (global_count > INT64_MAX / sizeof(*capability->machine->globals)) {
    aihc_fail("global table is too large");
  }
  if (global_count != 0) {
    int64_t bytes =
        (int64_t)(global_count * sizeof(*capability->machine->globals));
    aihc_ensure_heap(capability, aihc_byte_array_words(bytes, 1, 1), 0, NULL,
                     NULL);
    capability->machine->global_array =
        aihc_byte_array_new_pinned(capability, bytes);
    capability->machine->globals =
        aihc_byte_array_contents(capability->machine->global_array);
    /* A new byte array keeps the old bytes of its memory. Each collection
       visits each global, and the next collection can occur before the
       program sets them. Thus, each global must start as null. */
    memset(capability->machine->globals, 0, (size_t)bytes);
  }
  capability->machine->global_count = global_count;
  aihc_gc_ensure(capability, aihc_record_words(sizeof(AihcThread)), 0, NULL,
                 NULL);
  AihcStack *stack;
  capability->current_thread = aihc_thread_new(capability, &stack);
  capability->stack_next = aihc_stack_base(stack);
  if (aihc_eventlog_scheduler_enabled) {
    aihc_eventlog_run_thread(capability, capability->current_thread);
  }
  aihc_stack_set_limit(capability);
  capability->machine->program_started = 1;
  /* The lock of the bound threads exists before the first forkOS, because
     two capabilities can bind a thread at the same time. */
  if (aihc_rts_supports_bound_threads()) {
    capability->machine->bound_lock = aihc_host_lock_new();
    capability->machine->bound_condition = aihc_host_condition_new();
  }
  if (aihc_program_start_hook != NULL) {
    aihc_program_start_hook();
  }
  if (capability->machine->capability_count > 1) {
    aihc_workers_start(capability);
  }
  return capability;
}

void aihc_no_match(void) { aihc_fail("no matching case alternative"); }

AihcValue *aihc_apply_slow(AihcCapability *capability, AihcValue *function,
                           uint64_t stages, uint64_t count,
                           const AihcSlot *arguments,
                           AihcValue **continuation) {
  /* Compiled code can hand the function with a pointer tag. */
  function = aihc_untag_pointer(function);
  if (function == NULL) {
    aihc_fail("attempted to apply null");
  }
  while (aihc_value_kind(function) == AIHC_OBJECT_INDIRECTION) {
    function = aihc_untag(function->fields[0]);
    if (function == NULL) {
      aihc_fail("indirection points to null");
    }
  }
  switch (aihc_value_kind(function)) {
  case AIHC_OBJECT_CLOSURE: {
    uint64_t arity = aihc_value_arity(function);
    if (arity <= stages) {
      aihc_fail("closure application does not require the slow path");
    }
    return aihc_copy_with_fields(capability, &function, stages, count,
                                 arguments, continuation);
  }
  case AIHC_OBJECT_PARTIAL_CONSTRUCTOR: {
    if (aihc_partial_applied(function) + count > aihc_partial_total(function)) {
      aihc_fail("constructor application overruns the constructor");
    }
    return aihc_copy_with_fields(capability, &function, stages, count,
                                 arguments, continuation);
  }
  case AIHC_OBJECT_NODE:
    aihc_fail("saturated constructor was applied");
  default:
    aihc_fail("attempted to apply a non-function value");
  }
}

static void aihc_suspend_apply(AihcThread *thread, AihcValue *function,
                               AihcValue *continuation) {
  thread->resume_kind = AIHC_RESUME_APPLY;
  thread->resume_function = function;
  thread->resume_continuation = continuation;
  aihc_stack_note_top(continuation);
  thread->resume_count = 0;
}

static void aihc_suspend_raise(AihcThread *thread, AihcValue *exception,
                               AihcValue *continuation) {
  thread->resume_kind = AIHC_RESUME_RAISE;
  thread->resume_function = exception;
  thread->resume_continuation = continuation;
  aihc_stack_note_top(continuation);
  thread->resume_count = 0;
}

static void aihc_suspend_continue(AihcThread *thread, AihcValue *continuation,
                                  uint64_t count, AihcSlot value) {
  if (count > 1) {
    aihc_fail("suspended continuation has too many immediate values");
  }
  thread->resume_kind = AIHC_RESUME_CONTINUE;
  thread->resume_function = continuation;
  thread->resume_continuation = NULL;
  aihc_stack_note_top(continuation);
  thread->resume_value = value;
  thread->resume_count = (uint8_t)count;
}

static void aihc_suspend_eval(AihcThread *thread, AihcValue *value,
                              AihcValue *continuation) {
  thread->resume_kind = AIHC_RESUME_EVAL;
  thread->resume_function = value;
  thread->resume_continuation = continuation;
  aihc_stack_note_top(continuation);
  thread->resume_count = 0;
}

/* Continue a thread with the result of a thunk that another evaluation
   finished. Field zero of the thunk is not always in weak head normal
   form: an asynchronous exception puts an AP_STACK thunk there, and an
   update can store a result that is not a value. Compiled code reads the
   value of a continuation without a check. Thus the thread evaluates such
   an object first. */
static void aihc_suspend_result(AihcThread *thread, AihcValue *continuation,
                                AihcSlot value) {
  AihcValue *object = aihc_untag(value);
  if (aihc_value_info_table(object)->needs_eval != AIHC_NEEDS_EVAL_NONE) {
    aihc_suspend_eval(thread, object, continuation);
  } else {
    /* A thunk that updates itself can be a value now, and the pointers to
       it have no tag. */
    if (aihc_tag_of(value) == 0) {
      value = aihc_tag_pointer(object,
                               aihc_info_tag(aihc_value_info_table(object)));
    }
    aihc_suspend_continue(thread, continuation, 1, value);
  }
}

static void aihc_suspend_wait(AihcThread *thread, AihcWaitKind wait,
                              AihcValue *object, AihcSlot value,
                              AihcValue *continuation) {
  thread->resume_kind = AIHC_RESUME_WAIT;
  thread->resume_function = object;
  thread->resume_continuation = continuation;
  aihc_stack_note_top(continuation);
  thread->resume_value = value;
  thread->resume_count = (uint8_t)wait;
}

/* How the waiters of a thunk wake: with its value, with an exception, or
   to evaluate the thunk again. */
typedef enum {
  AIHC_WAKE_VALUE,
  AIHC_WAKE_RAISE,
  AIHC_WAKE_EVAL,
} AihcWakeMode;

static AihcValue *aihc_update_blackhole_mode(AihcCapability *capability,
                                             AihcValue *object,
                                             AihcValue *value,
                                             AihcWakeMode mode,
                                             AihcValue **exception);

/* Record the wait of a thread, so an asynchronous exception can cancel it.
   The caller holds the object lock. A thread record is in gen2, so the
   store of a young record goes through the write barrier. */
static void aihc_thread_block(AihcCapability *capability, AihcThread *thread,
                              uint64_t kind, AihcValue *request) {
  aihc_write_barrier(capability, (AihcValue *)thread);
  thread->blocked_kind = (uint8_t)kind;
  thread->blocked_on = request;
}

/* The wait of a thread ended. The caller holds the object lock. */
static void aihc_thread_unblock(AihcCapability *capability,
                                AihcThread *thread) {
  aihc_write_barrier(capability, (AihcValue *)thread);
  thread->blocked_kind = AIHC_BLOCKED_NONE;
  thread->blocked_on = NULL;
}

/* Whether a waiter record belongs to the current wait of its thread. */
static int aihc_waiter_live(const AihcThread *thread, uint64_t epoch) {
  return thread != NULL && thread->wait_epoch == epoch;
}

static const AihcResume *aihc_select_thread(AihcCapability *capability,
                                            AihcThread *thread) {
  AihcResume *resume = &capability->selected_resume;
  /* The resumption moves from one root of the capability to another, so
     it needs no barrier. */
  resume->kind = thread->resume_kind;
  resume->function = thread->resume_function;
  resume->continuation = thread->resume_continuation;
  resume->value = thread->resume_value;
  resume->count = thread->resume_count;
  thread->resume_kind = AIHC_RESUME_NONE;
  thread->resume_function = NULL;
  thread->resume_continuation = NULL;
  thread->resume_value = 0;
  thread->resume_count = 0;
  capability->current_thread = thread;
  if (capability->spark_running != thread->spark) {
    __atomic_store_n(&capability->spark_running, thread->spark,
                     __ATOMIC_RELAXED);
    capability->spark_wait_ns = 0;
  }
  if (resume->kind != AIHC_RESUME_APPLY &&
      resume->kind != AIHC_RESUME_CONTINUE &&
      resume->kind != AIHC_RESUME_RAISE && resume->kind != AIHC_RESUME_EVAL &&
      resume->kind != AIHC_RESUME_WAIT) {
    aihc_fail("thread has no suspended continuation");
  }
  return resume;
}

int64_t aihc_io_error(int error) { return -((int64_t)error) - 1; }

static void aihc_stm_forget_waiter(AihcMachine *machine,
                                   AihcIoRequest *request);

void aihc_resume_io_request(AihcCapability *capability, AihcIoRequest *request,
                            int64_t result) {
  AihcThread *thread = request->thread;
  AihcValue *continuation = request->continuation;
  request->state = AIHC_IO_COMPLETED;
  request->result = result;
  /* An asynchronous exception cancelled the wait of a request without a
     thread. The request ends, and nothing waits for its result. A timer can
     end the wait of a transaction before a commit removes its waiter. After
     this, the request can be garbage, so its waiter must go. */
  if (thread == NULL) {
    request->next = NULL;
    if (request->kind == AIHC_IO_TIMER) {
      aihc_stm_forget_waiter(capability->machine, request);
    }
    return;
  }
  /* The thread and the continuation are deleted from an old record, as in
     aihc_dequeue_thread. */
  aihc_write_barrier(capability, (AihcValue *)request);
  request->thread = NULL;
  request->continuation = NULL;
  request->next = NULL;
  aihc_object_lock(capability->machine);
  aihc_thread_unblock(capability, thread);
  aihc_object_unlock(capability->machine);
  aihc_suspend_continue(thread, continuation, 0, 0);
  aihc_enqueue_thread(capability, thread);
}

/* Take the last thread of the run queue. */
static AihcThread *aihc_dequeue_last_thread(AihcCapability *capability) {
  AihcThread *last = capability->run_queue_tail;
  if (last == capability->run_queue_head) {
    return aihc_dequeue_thread(capability);
  }
  AihcThread *before = capability->run_queue_head;
  while (before->next != last) {
    before = before->next;
  }
  /* As in aihc_dequeue_thread, the link is deleted from an old record. */
  aihc_write_barrier(capability, (AihcValue *)before);
  before->next = NULL;
  capability->run_queue_tail = before;
  return last;
}

/* Whether a thread can move to another capability. A bound thread stays on
   its capability, and a finalizer thread stays with its queue. For a spark
   thread, see aihc_spark_threads_check. */
static int aihc_thread_movable(AihcMachine *machine, const AihcThread *thread) {
  const AihcCapability *home = machine->capabilities[thread->capability];
  return thread->id != home->weak_thread &&
         !(thread->spark && home->spark_threads_stay) &&
         aihc_bound_task_find(machine, thread->id) == NULL;
}

/* Take the last thread of the run queue that can move, or null when no
   thread can move. */
static AihcThread *aihc_dequeue_last_movable(AihcCapability *capability) {
  AihcMachine *machine = capability->machine;
  if (capability->weak_thread == 0 && !capability->spark_threads_stay &&
      __atomic_load_n(&machine->bound_count, __ATOMIC_ACQUIRE) == 0) {
    return capability->run_queue_head == NULL
               ? NULL
               : aihc_dequeue_last_thread(capability);
  }
  AihcThread *last = NULL;
  AihcThread *last_before = NULL;
  AihcThread *before = NULL;
  for (AihcThread *thread = capability->run_queue_head; thread != NULL;
       before = thread, thread = thread->next) {
    if (aihc_thread_movable(machine, thread)) {
      last = thread;
      last_before = before;
    }
  }
  if (last == NULL) {
    return NULL;
  }
  /* As in aihc_dequeue_last_thread, the links are deleted from old
     records. */
  if (last_before == NULL) {
    capability->run_queue_head = last->next;
  } else {
    aihc_write_barrier(capability, (AihcValue *)last_before);
    last_before->next = last->next;
  }
  if (capability->run_queue_tail == last) {
    capability->run_queue_tail = last_before;
  }
  aihc_write_barrier(capability, (AihcValue *)last);
  last->next = NULL;
  return last;
}

/* Whether a capability waits in the idle wait with nothing to run. Only
   its own worker touches its run queue, which is empty in the idle wait. */
static int aihc_capability_available(AihcCapability *capability) {
  return __atomic_load_n(&capability->idle, __ATOMIC_SEQ_CST) &&
         !aihc_inbox_used(capability);
}

/* The number of capabilities in the idle wait with an empty inbox. */
static uint64_t aihc_available_capabilities(AihcMachine *machine) {
  uint64_t available = 0;
  for (uint64_t index = 0; index < machine->capability_count; ++index) {
    available += aihc_capability_available(machine->capabilities[index]);
  }
  return available;
}

/* The number of threads of the run queue after the first kept ones, up to a
   limit. The finalizer thread stays here and does not count. A spark thread
   that stays does not count. */
static uint64_t aihc_surplus_threads(const AihcCapability *capability,
                                     uint64_t kept, uint64_t limit) {
  uint64_t surplus = 0;
  for (const AihcThread *thread = capability->run_queue_head;
       thread != NULL && surplus < limit; thread = thread->next) {
    if (thread->id == capability->weak_thread ||
        (thread->spark && capability->spark_threads_stay)) {
      continue;
    }
    if (kept != 0) {
      --kept;
    } else {
      ++surplus;
    }
  }
  return surplus;
}

/* Decide if the spark threads of the run queue can move now. A spark thread
   that stopped in the middle of a spark is a surplus thread, for example when
   the thread that waited for an earlier spark wakes. Frequently that thread
   only takes the value and waits for the next spark, and then the spark thread
   continues here. A move makes the data of the evaluation global, and the rest
   of the evaluation can then be much slower. Thus the spark thread moves only
   after it waited for some time.

   The move usually needs a collection of this local heap, and the program can
   have thousands of sparks. Thus these collections get only a part of the time
   of the capability. When
   the spark threads can move, put them behind the other threads, because the
   last thread of the queue moves first. The thread that made the sparks
   usually reaches much more of the local heap, so it stays here. */
#define AIHC_SPARK_WAIT_NS UINT64_C(5000000)

static void aihc_spark_threads_check(AihcCapability *capability) {
  uint64_t sparks = 0;
  uint64_t others = 0;
  if (__atomic_load_n(&capability->machine->spark_threads_used,
                      __ATOMIC_RELAXED)) {
    for (const AihcThread *thread = capability->run_queue_head; thread != NULL;
         thread = thread->next) {
      if (thread->spark) {
        ++sparks;
      } else {
        ++others;
      }
    }
  }
  capability->spark_threads_stay = 0;
  if (sparks != 0) {
    uint64_t now = aihc_host_monotonic_ns();
    if (capability->spark_wait_ns == 0) {
      capability->spark_wait_ns = now;
    }
    capability->spark_threads_stay =
        now < capability->spark_wait_ns + AIHC_SPARK_WAIT_NS ||
        now < capability->spark_collect_ns;
  }
  if (capability->spark_threads_stay || others == 0) {
    return;
  }
  while (capability->run_queue_head->spark) {
    AihcThread *thread = aihc_dequeue_thread(capability);
    aihc_queue_append(&capability->run_queue_head, &capability->run_queue_tail,
                      thread, thread);
  }
}

/* The collections for sparks use at most one part in this number of the time
   of the capability. */
#define AIHC_SPARK_COLLECT_SHARE UINT64_C(5)

/* A collection for a spark started at a time and ends now. */
static void aihc_spark_collected(AihcCapability *capability, uint64_t start) {
  uint64_t end = aihc_host_monotonic_ns();
  capability->spark_collect_ns =
      end + (AIHC_SPARK_COLLECT_SHARE - 1) * (end - start);
}

/* Push surplus threads to idle capabilities. See "Thread movement" in
   docs/multi-threaded-rts-design.md. A pushed thread can name objects of
   the local heap of this capability. Thus a collection first moves each
   young survivor of the local heap into gen2 (see aihc_move_threads). The
   capability keeps the first thread of its queue and gives each other
   thread to an idle capability, as GHC does. Without a preemption tick, a
   thread that stays here can wait for a long computation of the first. The
   finalizer thread is not a reason for a push: a collection puts it before
   the thread that it interrupted, and a push moved all data of that thread
   into gen2 for a few short finalizers. */
static void aihc_push_threads(AihcCapability *capability) {
  AihcMachine *machine = capability->machine;
  if (__atomic_load_n(&machine->idle_count, __ATOMIC_SEQ_CST) == 0 ||
      capability->run_queue_head == NULL ||
      capability->run_queue_head->next == NULL) {
    return;
  }
  /* The count stops at the number of idle capabilities, so a long queue
     costs no walk at each schedule. */
  uint64_t available = aihc_available_capabilities(machine);
  if (available == 0) {
    return;
  }
  aihc_spark_threads_check(capability);
  aihc_move_threads(capability, aihc_surplus_threads(capability, 1, available));
}

/* Promote the closure of a thread that has not run since its fork, and
   give zero when the thread can reach more than its closure. Its stack then
   holds only the frame that ends the thread, which has no fields. The
   promotion copies the closure and needs no collection, unless the closure
   reaches a mutable object. */
static int aihc_promote_unstarted_thread(AihcCapability *capability,
                                         AihcThread *thread) {
  AihcValue *continuation = thread->resume_continuation;
  if (thread->resume_kind != AIHC_RESUME_APPLY || continuation == NULL ||
      thread->transaction != NULL || thread->queues != NULL ||
      (uint8_t *)continuation != aihc_stack_base(aihc_stack_of(continuation))) {
    return 0;
  }
  capability->pause_top = NULL;
  AihcSlot function = aihc_escape(capability, (const AihcValue *)thread,
                                  (AihcSlot)(uintptr_t)thread->resume_function);
  if (function == AIHC_ESCAPE_COLLECT) {
    return 0;
  }
  aihc_write_barrier(capability, (AihcValue *)thread);
  thread->resume_function = (AihcValue *)(uintptr_t)function;
  return 1;
}

/* Move at most a number of threads from the end of the run queue to idle
   capabilities, one thread to each. A moved thread must name no object of
   this local heap. A thread that has not run gets a copy of its closure.
   Each other thread gets a copy of its young graph, when the graph is small
   and a copy can promote each object of it. For the remaining threads, a
   collection first moves the young objects that they reach into gen2.
   That collection copies gen1 only when a thread reaches an object of it. The
   other survivors of the local heap stay local: a collection that moved every
   survivor made each later store of the threads that stay here an escape. */
static void aihc_move_threads(AihcCapability *capability, uint64_t pushes) {
  AihcMachine *machine = capability->machine;
  uint64_t targets = 0;
  for (uint64_t index = 0; index < machine->capability_count; ++index) {
    if (aihc_capability_available(machine->capabilities[index])) {
      ++targets;
    }
  }
  if (pushes > targets) {
    pushes = targets;
  }
  uint64_t queued = 0;
  for (const AihcThread *thread = capability->run_queue_head; thread != NULL;
       thread = thread->next) {
    queued += (uint64_t)aihc_thread_movable(machine, thread);
  }
  if (pushes > queued) {
    pushes = queued;
  }
  if (pushes == 0) {
    return;
  }
  /* The moved threads are the last ones of the queue that can move. They
     stay on the queue during the collection, which is a root of it. */
  AihcThread **promoted = malloc(pushes * sizeof(*promoted));
  if (promoted == NULL) {
    aihc_fail("out of memory");
  }
  uint64_t promoted_count = 0;
  uint64_t position = 0;
  int sparks = 0;
  for (AihcThread *thread = capability->run_queue_head; thread != NULL;
       thread = thread->next) {
    if (!aihc_thread_movable(machine, thread)) {
      continue;
    }
    if (position >= queued - pushes &&
        !aihc_promote_unstarted_thread(capability, thread) &&
        !aihc_promote_thread_copy(capability, thread)) {
      promoted[promoted_count++] = thread;
      sparks |= thread->spark;
    }
    ++position;
  }
  if (promoted_count != 0) {
    uint64_t start = sparks ? aihc_host_monotonic_ns() : 0;
    aihc_promote_threads(capability, promoted, promoted_count);
    if (sparks) {
      aihc_spark_collected(capability, start);
    }
  }
  free(promoted);
  for (uint64_t index = 0; index < machine->capability_count && pushes != 0 &&
                           capability->run_queue_head != NULL;
       ++index) {
    AihcCapability *target = machine->capabilities[index];
    if (!aihc_capability_available(target)) {
      continue;
    }
    AihcThread *thread = aihc_dequeue_last_movable(capability);
    if (thread == NULL) {
      break;
    }
    thread->capability = target->index;
    if (aihc_eventlog_scheduler_enabled) {
      aihc_eventlog_migrate_thread(capability, thread, target->index);
    }
    aihc_stack_move(thread, target);
    aihc_enqueue_thread(capability, thread);
    ++capability->push_count;
    --pushes;
  }
}

/* The interval between two busy checks of a capability. */
#define AIHC_BUSY_CHECK_NS UINT64_C(1000000)

/* A thread goes back to the capability that ran it: its IO requests, its
   transaction waits, and its wakes from other capabilities. The worker
   looks at them only in its schedule. Without a preemption tick, a long
   computation of the running thread then holds these threads while other
   capabilities are idle. Thus a failed heap check of the mutator polls the
   IO requests without a wait and pushes the runnable threads to idle
   capabilities. It does this only when a capability is idle and this one
   has such a thread, and at most once in each interval. The foreign frame
   publishes the roots and the SRT of the caller for the collection of the
   push. */
static void aihc_busy_check(AihcCapability *capability, uint64_t root_count,
                            AihcSlot *roots, const AihcSrt *srt) {
  AihcMachine *machine = capability->machine;
  if (!machine->workers_active || capability->stop_depth != 0 ||
      __atomic_load_n(&machine->idle_count, __ATOMIC_RELAXED) == 0) {
    return;
  }
  if (capability->io_request_count == 0 && capability->run_queue_head == NULL &&
      __atomic_load_n(&capability->inbox_head, __ATOMIC_RELAXED) == NULL) {
    return;
  }
  uint64_t now = aihc_host_monotonic_ns();
  if (now < capability->busy_check_ns) {
    return;
  }
  capability->busy_check_ns = now + AIHC_BUSY_CHECK_NS;
  /* The poll can set errno, and the thread continues without a schedule
     after the check. */
  int saved_errno = errno;
  AihcForeignFrame frame;
  aihc_foreign_enter(capability, &frame, roots, root_count, srt,
                     AIHC_FOREIGN_UNSAFE);
  (void)machine->io_backend->poll(capability, 0);
  /* A finalizer thread takes the place of the thread that the collection
     interrupted, so that thread stays. See aihc_push_threads. The first thread
     also stays when a spark thread runs. It comes before the spark, so it runs
     after the next context switch, and then the spark thread can move. The
     first thread usually made the sparks, and its move makes all data that it
     reaches global. */
  int spark = capability->current_thread->spark != 0;
  aihc_move_runnable_threads(capability,
                             spark || capability->current_thread->id ==
                                          capability->weak_thread);
  if (spark && capability->run_queue_head != NULL) {
    __atomic_store_n(&capability->context_switch, 1, __ATOMIC_SEQ_CST);
  }
  aihc_foreign_leave(capability, &frame);
  errno = saved_errno;
}

/* Sparks. See "Sparks" in docs/multi-threaded-rts-design.md.

   A spark is a thunk that a different capability can evaluate. spark# puts
   the thunk into the private pool of its capability, with no atomic
   operation. The thunk can name objects of the local heap, thus no other
   capability reads that pool. When a capability has no work, the owner of a
   private pool promotes its oldest thunk into gen2 at its next heap check and
   moves it to the shared pool. Thus the promotion cost is only for the sparks
   that a different capability takes. */

static void aihc_ticker_ensure(AihcMachine *machine);

/* The number of shared sparks for each capability that runs a shared spark and
   has no private spark. */
#define AIHC_SPARK_AHEAD UINT64_C(2)
/* The words of the largest thunk that a spark thread copies. */
#define AIHC_SPARK_COPY_WORDS UINT64_C(64)

AihcValue *aihc_spark_thunk(AihcValue *value) {
  while (value != NULL && aihc_tag_of((AihcSlot)(uintptr_t)value) == 0) {
    AihcSlot header = __atomic_load_n(&value->header, __ATOMIC_ACQUIRE);
    if ((header & AIHC_HEADER_TAG_MASK) != 0) {
      return NULL;
    }
    AihcObjectKind kind = aihc_header_is_tag_word(header)
                              ? aihc_header_kind(header)
                              : aihc_header_info_table(header)->object_kind;
    if (kind == AIHC_OBJECT_THUNK) {
      return value;
    }
    if (kind != AIHC_OBJECT_INDIRECTION) {
      return NULL;
    }
    value = (AihcValue *)(uintptr_t)__atomic_load_n(&value->fields[0],
                                                    __ATOMIC_ACQUIRE);
  }
  return NULL;
}

/* The number of sparks that the shared pool needs. */
static uint64_t aihc_spark_demand(const AihcMachine *machine) {
  uint64_t wanted =
      __atomic_load_n(&machine->idle_count, __ATOMIC_RELAXED) +
      AIHC_SPARK_AHEAD *
          __atomic_load_n(&machine->spark_hungry_count, __ATOMIC_RELAXED);
  uint64_t shared =
      __atomic_load_n(&machine->shared_spark_count, __ATOMIC_RELAXED);
  return wanted > shared ? wanted - shared : 0;
}

uint64_t aihc_spark_new(AihcCapability *capability, AihcValue *value) {
  AihcMachine *machine = capability->machine;
  /* One capability cannot evaluate a spark before the program needs it. */
  if (!machine->workers_active) {
    return 0;
  }
  AihcValue *thunk = aihc_spark_thunk(value);
  if (thunk == NULL) {
    ++capability->spark_events[AIHC_SPARK_DUD];
    return 0;
  }
  /* A recursive computation usually evaluates its newest sparks first. Drop
     them here, so that they do not fill the pool before the next collection. */
  uint64_t count = capability->spark_count;
  while (count != 0 &&
         aihc_spark_thunk(
             capability->sparks[(capability->spark_first + count - 1) %
                                AIHC_SPARK_POOL_SIZE]) == NULL) {
    ++capability->spark_events[AIHC_SPARK_FIZZLED];
    --count;
  }
  if (count == AIHC_SPARK_POOL_SIZE) {
    ++capability->spark_events[AIHC_SPARK_OVERFLOWED];
    return 0;
  }
  if (capability->sparks == NULL) {
    capability->sparks =
        malloc(AIHC_SPARK_POOL_SIZE * sizeof(*capability->sparks));
    if (capability->sparks == NULL) {
      aihc_fail("out of memory");
    }
  }
  capability->sparks[(capability->spark_first + count) % AIHC_SPARK_POOL_SIZE] =
      thunk;
  __atomic_store_n(&capability->spark_count, count + 1, __ATOMIC_RELAXED);
  ++capability->spark_events[AIHC_SPARK_CREATED];
  /* A zero heap limit makes the next heap check fail, which then does the
     handoff. */
  if (!capability->spark_deferred && aihc_spark_demand(machine) != 0) {
    __atomic_store_n(&capability->heap_limit, (uint8_t *)NULL,
                     __ATOMIC_RELAXED);
  }
  return 0;
}

/* Take a spark from the private pool: the oldest for another capability, and
   the newest for this one, as GHC does. The oldest spark of a recursive
   computation usually has the most work. The sparks that a thread evaluated
   go out of the pool. */
static AihcValue *aihc_spark_take_private(AihcCapability *capability,
                                          int oldest) {
  while (capability->spark_count != 0) {
    uint64_t count = capability->spark_count - 1;
    uint64_t first = capability->spark_first;
    AihcValue *thunk = aihc_spark_thunk(
        capability
            ->sparks[oldest ? first : (first + count) % AIHC_SPARK_POOL_SIZE]);
    if (oldest) {
      capability->spark_first = (first + 1) % AIHC_SPARK_POOL_SIZE;
    }
    __atomic_store_n(&capability->spark_count, count, __ATOMIC_RELAXED);
    if (thunk != NULL) {
      return thunk;
    }
    if (oldest) {
      capability->spark_kept = AIHC_SPARK_KEPT_NO;
    }
    ++capability->spark_events[AIHC_SPARK_FIZZLED];
  }
  return NULL;
}

/* Put a spark back as the oldest or the newest spark of the private pool. */
static void aihc_spark_put_private(AihcCapability *capability, AihcValue *thunk,
                                   int oldest) {
  uint64_t count = capability->spark_count;
  uint64_t first = capability->spark_first;
  if (oldest) {
    first = (first + AIHC_SPARK_POOL_SIZE - 1) % AIHC_SPARK_POOL_SIZE;
    capability->spark_first = first;
    capability->sparks[first] = thunk;
  } else {
    capability->sparks[(first + count) % AIHC_SPARK_POOL_SIZE] = thunk;
  }
  __atomic_store_n(&capability->spark_count, count + 1, __ATOMIC_RELAXED);
}

/* Take an old spark for another capability. A thread that made a list of sparks
   usually evaluates the oldest one next. When another capability gets that
   spark, both evaluate it, and then both go to the next one. Thus a handoff
   keeps the oldest spark back one time and gives the sparks behind it. When the
   oldest spark has no value at the next handoff, the thread did not need it,
   for example in a recursive computation. Then it is the best spark to give. */
static AihcValue *aihc_spark_take_old(AihcCapability *capability) {
  AihcValue *oldest = aihc_spark_take_private(capability, 1);
  uint64_t kept = capability->spark_kept;
  capability->spark_kept = AIHC_SPARK_KEPT_NO;
  if (oldest == NULL || kept == AIHC_SPARK_KEPT_BEFORE) {
    return oldest;
  }
  AihcValue *next = aihc_spark_take_private(capability, 1);
  if (next == NULL && kept == AIHC_SPARK_KEPT_NO) {
    return oldest;
  }
  aihc_spark_put_private(capability, oldest, 1);
  capability->spark_kept = AIHC_SPARK_KEPT_NOW;
  return next;
}

/* Put a global thunk into the shared pool and wake one idle capability. The
   idle wait sets its flag before it reads the count, and this function changes
   the count before it reads the flag. Thus either the wait finds the spark, or
   this function wakes the capability. */
static void aihc_spark_share(AihcCapability *capability, AihcValue *thunk) {
  AihcMachine *machine = capability->machine;
  aihc_host_lock_acquire(machine->spark_lock);
  uint64_t count = machine->shared_spark_count;
  int room = count < machine->shared_spark_capacity;
  if (room) {
    machine->shared_sparks[(machine->shared_spark_first + count) %
                           machine->shared_spark_capacity] = thunk;
    __atomic_store_n(&machine->shared_spark_count, count + 1, __ATOMIC_SEQ_CST);
  }
  aihc_host_lock_release(machine->spark_lock);
  if (!room) {
    ++capability->spark_events[AIHC_SPARK_OVERFLOWED];
    return;
  }
  ++capability->spark_events[AIHC_SPARK_SHARED];
  if (__atomic_load_n(&machine->idle_count, __ATOMIC_SEQ_CST) == 0) {
    return;
  }
  for (uint64_t index = 0; index < machine->capability_count; ++index) {
    AihcCapability *each = machine->capabilities[index];
    if (__atomic_load_n(&each->idle, __ATOMIC_SEQ_CST) &&
        !__atomic_exchange_n(&each->spark_wake, 1, __ATOMIC_SEQ_CST)) {
      aihc_host_wake(each);
      return;
    }
  }
}

/* Take the oldest spark of the shared pool that no thread evaluated. */
static AihcValue *aihc_spark_take_shared(AihcCapability *capability) {
  AihcMachine *machine = capability->machine;
  while (__atomic_load_n(&machine->shared_spark_count, __ATOMIC_SEQ_CST) != 0) {
    AihcValue *thunk = NULL;
    aihc_host_lock_acquire(machine->spark_lock);
    uint64_t count = machine->shared_spark_count;
    if (count != 0) {
      thunk = machine->shared_sparks[machine->shared_spark_first];
      machine->shared_spark_first =
          (machine->shared_spark_first + 1) % machine->shared_spark_capacity;
      __atomic_store_n(&machine->shared_spark_count, count - 1,
                       __ATOMIC_SEQ_CST);
    }
    aihc_host_lock_release(machine->spark_lock);
    if (thunk == NULL) {
      return NULL;
    }
    AihcValue *live = aihc_spark_thunk(thunk);
    if (live != NULL) {
      /* The pool is weak, so the marking can have missed the thunk. */
      aihc_spark_shade(capability, live);
      return live;
    }
    ++capability->spark_events[AIHC_SPARK_FIZZLED];
  }
  return NULL;
}

static void aihc_spark_set_hungry(AihcCapability *capability, int hungry) {
  if (hungry && !capability->spark_hungry) {
    __atomic_add_fetch(&capability->machine->spark_hungry_count, 1,
                       __ATOMIC_SEQ_CST);
  } else if (!hungry && capability->spark_hungry) {
    __atomic_sub_fetch(&capability->machine->spark_hungry_count, 1,
                       __ATOMIC_SEQ_CST);
  }
  capability->spark_hungry = (uint64_t)hungry;
}

/* Ask one capability with private sparks for a handoff. Its next heap check
   fails then. The capability can write its heap limit at the same time, and
   then a later heap check does the handoff. */
static void aihc_spark_ask(AihcCapability *capability) {
  AihcMachine *machine = capability->machine;
  if (aihc_spark_demand(machine) == 0) {
    return;
  }
  for (uint64_t index = 1; index < machine->capability_count; ++index) {
    AihcCapability *other = machine->capabilities[(capability->index + index) %
                                                  machine->capability_count];
    if (__atomic_load_n(&other->spark_count, __ATOMIC_RELAXED) != 0 &&
        !__atomic_load_n(&other->spark_deferred, __ATOMIC_RELAXED)) {
      __atomic_store_n(&other->heap_limit, (uint8_t *)NULL, __ATOMIC_SEQ_CST);
      return;
    }
  }
}

/* Move private sparks to the shared pool while the shared pool needs them.
   The top frame of the running thread is a root. The promotion needs it: the
   pause claims each thunk under evaluation, and only then the promotion can
   copy the other thunks. */
static void aihc_spark_handoff(AihcCapability *capability, AihcValue *top,
                               uint64_t root_count, AihcSlot *roots,
                               const AihcSrt *srt) {
  AihcMachine *machine = capability->machine;
  if (capability->spark_count == 0) {
    return;
  }
  aihc_spark_set_hungry(capability, 0);
  uint64_t wanted = aihc_spark_demand(machine);
  if (wanted == 0 ||
      (capability->spark_deferred &&
       aihc_host_monotonic_ns() < capability->spark_collect_ns)) {
    return;
  }
  uint64_t share = __atomic_load_n(&machine->spark_share_ns, __ATOMIC_RELAXED);
  if (share != 0 && aihc_host_monotonic_ns() < share) {
    __atomic_store_n(&capability->spark_deferred, 1, __ATOMIC_RELAXED);
    return;
  }
  __atomic_store_n(&capability->spark_deferred, 0, __ATOMIC_RELAXED);
  aihc_thread_pause(capability, top);
  if (capability->spark_kept == AIHC_SPARK_KEPT_NOW) {
    capability->spark_kept = AIHC_SPARK_KEPT_BEFORE;
  }
  for (; wanted != 0; --wanted) {
    AihcValue *thunk = aihc_spark_take_old(capability);
    if (thunk == NULL) {
      return;
    }
    capability->pause_top = top;
    AihcSlot global =
        aihc_escape(capability, (const AihcValue *)capability->current_thread,
                    (AihcSlot)(uintptr_t)thunk);
    if (global == AIHC_ESCAPE_COLLECT) {
      uint64_t start = aihc_host_monotonic_ns();
      if (start < capability->spark_collect_ns) {
        aihc_spark_put_private(capability, thunk, 1);
        __atomic_store_n(&capability->spark_deferred, 1, __ATOMIC_RELAXED);
        return;
      }
      global = (AihcSlot)(uintptr_t)aihc_promote(capability, thunk, root_count,
                                                 roots, srt);
      aihc_spark_collected(capability, start);
    }
    aihc_spark_share(capability, aihc_untag(global));
  }
}

/* The work for sparks at a failed heap check of the mutator. */
static void aihc_spark_check(AihcCapability *capability, uint64_t root_count,
                             AihcSlot *roots, const AihcSrt *srt) {
  if (!capability->machine->workers_active || capability->stop_depth != 0) {
    return;
  }
  /* A thread comes before a spark. */
  if (capability->spark_running &&
      __atomic_load_n(&capability->inbox_head, __ATOMIC_RELAXED) != NULL) {
    __atomic_store_n(&capability->context_switch, 1, __ATOMIC_SEQ_CST);
  }
  if (capability->spark_count == 0 ||
      aihc_spark_demand(capability->machine) == 0) {
    return;
  }
  AihcValue *top = aihc_top_live_frame(capability, root_count, roots);
  if (top != NULL) {
    /* The wake-up of a capability can set errno. */
    int saved_errno = errno;
    aihc_spark_handoff(capability, top, root_count, roots, srt);
    errno = saved_errno;
  }
}

/* The running thread starts the evaluation of a value now. If the value is the
   oldest spark, the spark goes out of the pool. Without this step, a handoff
   at the same heap check gives the thunk to a different capability, and both
   evaluate it. Frequently a thread makes its sparks and then evaluates the
   first of them. */
static void aihc_spark_forget(AihcCapability *capability, AihcValue *value) {
  if (capability->spark_count == 0) {
    return;
  }
  AihcValue *thunk = aihc_spark_thunk(value);
  AihcValue *oldest = aihc_spark_take_private(capability, 1);
  if (oldest == NULL) {
    return;
  }
  if (oldest == thunk) {
    ++capability->spark_events[AIHC_SPARK_FIZZLED];
  } else {
    aihc_spark_put_private(capability, oldest, 1);
  }
}

/* The estimated time of one update of a global thunk, with the promotion of its
   value. */
#define AIHC_SPARK_UPDATE_NS UINT64_C(200)

/* A spark thread evaluated a shared spark or stops. The value of a shared spark
   is global, and each thunk that the value names is then global too. When the
   value is a lazy list of small elements, the updates of these thunks take more
   time than the other work. Another capability that evaluates such a spark does
   not make the program faster. When the updates took more than half of the time
   of the spark, the next handoffs wait. Thus such sparks also use at most one
   part in AIHC_SPARK_COLLECT_SHARE of the time. */
static void aihc_spark_shared_end(AihcCapability *capability) {
  uint64_t start = capability->spark_shared_ns;
  if (start == 0) {
    return;
  }
  capability->spark_shared_ns = 0;
  uint64_t updates =
      aihc_gc_old_updates(capability) - capability->spark_shared_updates;
  uint64_t end = aihc_host_monotonic_ns();
  if (2 * updates * AIHC_SPARK_UPDATE_NS > end - start) {
    __atomic_store_n(&capability->machine->spark_share_ns,
                     end + (AIHC_SPARK_COLLECT_SHARE - 1) * (end - start),
                     __ATOMIC_RELAXED);
  }
}

/* Whether a capability without a runnable thread has a spark to evaluate. */
static int aihc_spark_available(AihcCapability *capability) {
  AihcValue *thunk = aihc_spark_take_private(capability, 0);
  if (thunk != NULL) {
    aihc_spark_put_private(capability, thunk, 0);
    return 1;
  }
  return __atomic_load_n(&capability->machine->shared_spark_count,
                         __ATOMIC_SEQ_CST) != 0;
}

/* Start a spark thread: a thread that evaluates one spark after the other. Its
   stack has only the frame that ends a thread. aihc_thread_done takes the
   sparks, thus the thread starts at that frame. */
static void aihc_spark_start_thread(AihcCapability *capability) {
  /* The scheduler is a safepoint, thus the reservation can collect. */
  aihc_ensure_heap(capability, aihc_record_words(sizeof(AihcThread)), 0, NULL,
                   NULL);
  /* A spark must not keep a thread that wakes later from running. */
  aihc_ticker_ensure(capability->machine);
  __atomic_store_n(&capability->machine->spark_threads_used, 1,
                   __ATOMIC_RELAXED);
  AihcStack *stack;
  AihcThread *thread = aihc_thread_new(capability, &stack);
  thread->spark = 1;
  AihcValue *done = (AihcValue *)aihc_stack_base(stack);
  done->header = aihc_frame_word(capability->machine->thread_done_info);
  aihc_suspend_continue(thread, done, 1, 0);
  aihc_enqueue_thread(capability, thread);
}

typedef struct AihcStmWaiter AihcStmWaiter;

/* A transaction that waits in retry. */
struct AihcStmWaiter {
  AihcIoRequest *request;
  struct AihcStmWaiter *next;
  /* The link that points to this record: the head of the list, or the
     next field of the record before it. Thus a removal does not search the
     list. */
  struct AihcStmWaiter **link;
  /* Not zero when the variables that the transaction read are not known.
     Then each commit with writes ends the wait. Otherwise only a commit
     that writes one of the read variables ends it. See
     aihc_stm_wake_writers. */
  uint8_t any_commit;
  uint64_t read_count;
  /* The addresses of the read variables. Each one is an old object, and
     an old object does not move. */
  AihcValue *reads[];
};

/* Remove a waiter from the list. The caller holds the STM wait lock. */
static void aihc_stm_unlink_waiter(AihcStmWaiter *waiter) {
  *waiter->link = waiter->next;
  if (waiter->next != NULL) {
    waiter->next->link = waiter->link;
  }
  waiter->request->stm_waiter = NULL;
}

/* Without workers, the machine has no STM wait lock. Only one OS thread
   then uses the list of waiters, and it needs no lock. */
static void aihc_stm_waiters_lock(AihcMachine *machine) {
  if (machine->stm_wait_lock != NULL) {
    aihc_host_lock_acquire(machine->stm_wait_lock);
  }
}

static void aihc_stm_waiters_unlock(AihcMachine *machine) {
  if (machine->stm_wait_lock != NULL) {
    aihc_host_lock_release(machine->stm_wait_lock);
  }
}

/* Remove the waiter of a request from the list, if it is there. */
static void aihc_stm_forget_waiter(AihcMachine *machine,
                                   AihcIoRequest *request) {
  aihc_stm_waiters_lock(machine);
  AihcStmWaiter *waiter = request->stm_waiter;
  if (waiter != NULL) {
    if (request->deadline == UINT64_MAX) {
      --machine->stm_forever_count;
    }
    aihc_stm_unlink_waiter(waiter);
    free(waiter);
  }
  aihc_stm_waiters_unlock(machine);
}

/* End the wait of one transaction that waits in retry. The caller holds
   the STM wait lock and removed the waiter from the list. The deadline
   store comes before the read of the idle flag, and the idle wait sets the
   flag before it reads the deadlines. Thus either the wait sees the
   deadline, or this function wakes the capability. The stores occur under
   the lock: aihc_stm_wait_result removes a waiter under the lock, and after
   that its request can be garbage. */
static void aihc_stm_end_wait(AihcMachine *machine, AihcStmWaiter *waiter,
                              int64_t mode) {
  AihcIoRequest *request = waiter->request;
  request->stm_waiter = NULL;
  ++machine->stm_wake_count;
  __atomic_store_n(&request->mode, mode, __ATOMIC_SEQ_CST);
  __atomic_store_n(&request->deadline, 0, __ATOMIC_SEQ_CST);
  __atomic_store_n(&request->capability->io_timer_woken, 1, __ATOMIC_SEQ_CST);
  AihcCapability *owner = request->capability;
  if (__atomic_load_n(&owner->idle, __ATOMIC_SEQ_CST)) {
    aihc_host_wake(owner);
  }
  free(waiter);
}

/* End the wait of each transaction that waits in retry. Each one runs
   again, or raises BlockedIndefinitelyOnSTM when it is abandoned. */
static void aihc_stm_wake_waiters(AihcMachine *machine, int64_t mode) {
  aihc_stm_waiters_lock(machine);
  AihcStmWaiter *waiter = machine->stm_waiters;
  machine->stm_waiters = NULL;
  machine->stm_forever_count = 0;
  while (waiter != NULL) {
    AihcStmWaiter *next = waiter->next;
    aihc_stm_end_wait(machine, waiter, mode);
    waiter = next;
  }
  aihc_stm_waiters_unlock(machine);
}

/* Whether a commit that wrote the variables can change what a waiter
   read. A written variable can be young, and then it is not in the read
   set of a waiter that knows its reads: such a waiter read only old
   objects. */
static int aihc_stm_waiter_reads_any(const AihcStmWaiter *waiter,
                                     AihcTransactionWrite *const *writes,
                                     uint64_t write_count) {
  if (waiter->any_commit) {
    return 1;
  }
  for (uint64_t read = 0; read < waiter->read_count; ++read) {
    for (uint64_t write = 0; write < write_count; ++write) {
      if (waiter->reads[read] == writes[write]->variable) {
        return 1;
      }
    }
  }
  return 0;
}

/* End the wait of each transaction in retry that read a variable of a
   commit. A transaction that read none of them would see the same values
   and retry again, so its wait continues. This is the watcher list of
   docs/multi-threaded-rts-design.md, as a scan of the waiters: a commit
   compares each written variable with each read of each waiter. A waiter
   whose reads are not known ends its wait at each commit. The caller holds
   the object lock. Thus the abort of a transaction, which records the
   commit count, and its wait are not between the writes and this scan. */
static void aihc_stm_wake_writers(AihcMachine *machine,
                                  AihcTransactionWrite *const *writes,
                                  uint64_t write_count) {
  aihc_stm_waiters_lock(machine);
  AihcStmWaiter *waiter = machine->stm_waiters;
  while (waiter != NULL) {
    AihcStmWaiter *next = waiter->next;
    if (aihc_stm_waiter_reads_any(waiter, writes, write_count)) {
      if (waiter->request->deadline == UINT64_MAX) {
        --machine->stm_forever_count;
      }
      aihc_stm_unlink_waiter(waiter);
      aihc_stm_end_wait(machine, waiter, AIHC_STM_WAIT_WOKEN);
    }
    waiter = next;
  }
  aihc_stm_waiters_unlock(machine);
}

/* End the wait of the newest transaction that waits in retry, if its
   thread is newer than the thread after. The transaction raises
   BlockedIndefinitelyOnSTM. See aihc_deadlock_raise. The result is zero
   when no such waiter has a thread. */
static int aihc_stm_abandon_newest(AihcMachine *machine,
                                   const AihcThread *after) {
  aihc_stm_waiters_lock(machine);
  AihcStmWaiter **newest = NULL;
  for (AihcStmWaiter **link = &machine->stm_waiters; *link != NULL;
       link = &(*link)->next) {
    const AihcThread *thread = (*link)->request->thread;
    if (thread != NULL && (after == NULL || thread->id > after->id) &&
        (newest == NULL || thread->id > (*newest)->request->thread->id)) {
      newest = link;
    }
  }
  if (newest == NULL) {
    aihc_stm_waiters_unlock(machine);
    return 0;
  }
  AihcStmWaiter *waiter = *newest;
  AihcIoRequest *request = waiter->request;
  aihc_stm_unlink_waiter(waiter);
  if (request->deadline == UINT64_MAX) {
    --machine->stm_forever_count;
  }
  __atomic_store_n(&request->mode, AIHC_STM_WAIT_ABANDONED, __ATOMIC_SEQ_CST);
  __atomic_store_n(&request->deadline, 0, __ATOMIC_SEQ_CST);
  __atomic_store_n(&request->capability->io_timer_woken, 1, __ATOMIC_SEQ_CST);
  AihcCapability *owner = request->capability;
  if (__atomic_load_n(&owner->idle, __ATOMIC_SEQ_CST)) {
    aihc_host_wake(owner);
  }
  free(waiter);
  aihc_stm_waiters_unlock(machine);
  return 1;
}

/* Whether each IO request of a capability without workers is a
   transaction that waits in retry without a timer. */
static int aihc_stm_only_forever_waits(AihcCapability *capability) {
  AihcMachine *machine = capability->machine;
  aihc_stm_waiters_lock(machine);
  uint64_t forever = machine->stm_forever_count;
  aihc_stm_waiters_unlock(machine);
  return capability->io_request_count == forever;
}

enum {
  AIHC_MACHINE_WORK,
  AIHC_MACHINE_NO_WORK,
  /* Only transactions that wait in retry without a timer: no thread can
     commit, so the waits never end. */
  AIHC_MACHINE_STM_DEADLOCK
};

/* Whether a capability has work: an IO request, a runnable thread, a
   thread in its inbox, a shared spark, or an interrupt with a throwTo to
   deliver. A capability evaluates its private sparks before it waits. A
   completed IO request puts its thread on the run queue before it leaves
   the count, so a reader that sees no request also sees the thread. A
   sender sets the interrupt before it waits. */
static int aihc_machine_work(AihcMachine *machine) {
  if (__atomic_load_n(&machine->deadlock_pending, __ATOMIC_SEQ_CST) ||
      __atomic_load_n(&machine->shared_spark_count, __ATOMIC_SEQ_CST) != 0) {
    return AIHC_MACHINE_WORK;
  }
  uint64_t requests = 0;
  for (uint64_t index = 0; index < machine->capability_count; ++index) {
    AihcCapability *each = machine->capabilities[index];
    requests += __atomic_load_n(&each->io_request_count, __ATOMIC_SEQ_CST);
    if (__atomic_load_n(&each->run_queue_head, __ATOMIC_SEQ_CST) != NULL ||
        __atomic_load_n(&each->interrupt, __ATOMIC_SEQ_CST) ||
        aihc_inbox_used(each)) {
      return AIHC_MACHINE_WORK;
    }
  }
  if (requests == 0) {
    return AIHC_MACHINE_NO_WORK;
  }
  aihc_host_lock_acquire(machine->stm_wait_lock);
  uint64_t forever = machine->stm_forever_count;
  aihc_host_lock_release(machine->stm_wait_lock);
  return requests == forever ? AIHC_MACHINE_STM_DEADLOCK : AIHC_MACHINE_WORK;
}

/* The newest thread that waits for an MVar and has no exception to raise,
   or null. A thread that forks a thread has a smaller id than it. */
static AihcThread *aihc_deadlock_newest_mvar(AihcMachine *machine) {
  AihcThread *newest = NULL;
  for (AihcStack *stack = machine->stacks; stack != NULL; stack = stack->next) {
    AihcThread *thread = stack->thread;
    if (thread->blocked_kind == AIHC_BLOCKED_MVAR &&
        thread->async_exception == NULL &&
        (newest == NULL || thread->id > newest->id)) {
      newest = thread;
    }
  }
  return newest;
}

/* Start the raise of BlockedIndefinitelyOnMVar after a deadlock test found
   no work. The caller is the only capability that runs, thus no other
   capability changes the wait fields of a thread. The deadlock capability
   raises the exception in its scheduler, because the raise can collect.
   The result is zero when base gave no exception or when no thread waits
   for an MVar. */
static int aihc_deadlock_begin(AihcMachine *machine) {
  AihcCapability *owner =
      __atomic_load_n(&machine->deadlock_capability, __ATOMIC_SEQ_CST);
  if (owner == NULL || aihc_deadlock_newest_mvar(machine) == NULL) {
    return 0;
  }
  /* The flag is work, thus the next deadlock test does not start the raise
     again. The flag store comes before the read of the idle flag, and the
     idle wait sets the idle flag before it reads the work. Thus either the
     wait sees the flag, or this function wakes the capability. */
  __atomic_store_n(&machine->deadlock_pending, 1, __ATOMIC_SEQ_CST);
  if (__atomic_load_n(&owner->idle, __ATOMIC_SEQ_CST)) {
    aihc_host_wake(owner);
  }
  return 1;
}

/* Raise BlockedIndefinitelyOnMVar in the newest thread that waits for an
   MVar. GHC raises it in each blocked thread that a collection does not
   reach from a root. The runtime does not find these roots. A program can
   keep a thread with a root, for example with a stable pointer, and the
   older threads often wait for the result of a newer thread. Thus the
   runtime raises the exception in one thread at each deadlock: the newest
   blocked thread. Its handler can then end the wait of an older thread.
   When the deadlock stays, the next deadlock test raises an exception in
   the next thread. As in GHC, the masking state does not stop the raise.
   The caller is the scheduler of the deadlock capability, which is a
   safepoint. No other capability runs between the deadlock test and the
   raise, thus the newest thread is the same. */
static void aihc_deadlock_raise(AihcCapability *capability) {
  AihcMachine *machine = capability->machine;
  /* A thread of another capability cannot keep a value of the local heap
     of this capability. */
  AihcValue *exception = capability->deadlock_exception;
  if (machine->capability_count > 1 &&
      aihc_value_is_young(machine, (AihcValue *)(uintptr_t)aihc_untag(
                                       (AihcSlot)(uintptr_t)exception))) {
    exception = aihc_promote(capability, exception, 0, NULL, NULL);
    capability->deadlock_exception = exception;
  }
  aihc_object_lock(machine);
  AihcThread *thread = aihc_deadlock_newest_mvar(machine);
  if (thread != NULL) {
    aihc_write_barrier(capability, (AihcValue *)thread);
    thread->async_exception = exception;
    aihc_cancel_wait_locked(capability, thread);
    aihc_enqueue_thread(capability, thread);
  }
  aihc_object_unlock(machine);
  /* The threads are in their queues before the flag goes, so a deadlock
     test always sees work. */
  __atomic_store_n(&machine->deadlock_pending, 0, __ATOMIC_SEQ_CST);
}

/* Enter the idle wait. The last running capability tests for a deadlock:
   no capability runs, and no capability has work. Then the newest blocked
   thread raises an exception: BlockedIndefinitelyOnMVar when it waits for
   an MVar, and BlockedIndefinitelyOnSTM when its transaction waits in
   retry. See aihc_deadlock_raise. */
void aihc_idle_enter(AihcCapability *capability) {
  AihcMachine *machine = capability->machine;
  aihc_host_lock_acquire(machine->stop_lock);
  if (machine->running_count == 1 && machine->foreign_count == 0 &&
      !machine->stop_requested) {
    switch (aihc_machine_work(machine)) {
    case AIHC_MACHINE_NO_WORK:
      if (aihc_deadlock_begin(machine)) {
        break;
      }
      aihc_host_lock_release(machine->stop_lock);
      aihc_fail("no runnable threads");
    case AIHC_MACHINE_STM_DEADLOCK:
      if (aihc_stm_abandon_newest(machine,
                                  aihc_deadlock_newest_mvar(machine)) ||
          aihc_deadlock_begin(machine)) {
        break;
      }
      /* No waiter names a thread: each wait ends. */
      aihc_stm_wake_waiters(machine, AIHC_STM_WAIT_ABANDONED);
      break;
    default:
      break;
    }
  }
  --machine->running_count;
  aihc_host_condition_broadcast(machine->stop_condition);
  aihc_host_lock_release(machine->stop_lock);
}

/* Leave the idle wait. A capability does not run during a stop. */
void aihc_idle_exit(AihcCapability *capability) {
  AihcMachine *machine = capability->machine;
  aihc_host_lock_acquire(machine->stop_lock);
  while (machine->stop_requested) {
    aihc_host_condition_wait(machine->stop_condition, machine->stop_lock);
  }
  ++machine->running_count;
  aihc_host_lock_release(machine->stop_lock);
  /* A cycle can have started during the idle wait. */
  aihc_gc_snapshot_resume(capability, 0, NULL);
}

void aihc_capability_object_lock(AihcCapability *capability) {
  aihc_object_lock(capability->machine);
}

void aihc_capability_object_unlock(AihcCapability *capability) {
  aihc_object_unlock(capability->machine);
}

void aihc_heap_lock(AihcMachine *machine) {
  if (machine->heap_lock != NULL) {
    aihc_host_lock_acquire(machine->heap_lock);
  }
}

void aihc_heap_unlock(AihcMachine *machine) {
  if (machine->heap_lock != NULL) {
    aihc_host_lock_release(machine->heap_lock);
  }
}

void aihc_object_lock(AihcMachine *machine) {
  if (machine->object_lock != NULL) {
    aihc_host_lock_acquire(machine->object_lock);
  }
}

void aihc_object_unlock(AihcMachine *machine) {
  if (machine->object_lock != NULL) {
    aihc_host_lock_release(machine->object_lock);
  }
}

AihcHistogram aihc_stop_ns;
AihcHistogram aihc_stop_wait_ns;
AihcHistogram aihc_park_ns;
AihcHistogram aihc_stop_cause_ns[AIHC_STOP_CAUSE_COUNT];
uint64_t aihc_stop_phase_ns[AIHC_STOP_CAUSE_COUNT][AIHC_STOP_PHASE_COUNT];
/* The cause of the active stop. The leader of the stop writes and reads
   it. */
static AihcStopCause aihc_stop_cause;
/* The time of the request of the active stop. The leader of the stop
   writes and reads it, with the stop lock. */
static uint64_t aihc_stop_requested_ns;

/* Park until the stop ends. The caller holds the stop lock and runs. A
   parked capability still counts as running, because its thread is in no
   queue, and the deadlock test must not miss it. */
static void aihc_park(AihcMachine *machine) {
  uint64_t started_ns = aihc_host_monotonic_ns();
  ++machine->parked_count;
  aihc_host_condition_broadcast(machine->stop_condition);
  while (machine->stop_requested) {
    aihc_host_condition_wait(machine->stop_condition, machine->stop_lock);
  }
  --machine->parked_count;
  aihc_histogram_add(&aihc_park_ns, aihc_host_monotonic_ns() - started_ns);
}

void aihc_safepoint(AihcCapability *capability, uint64_t root_count,
                    AihcSlot *roots) {
  AihcMachine *machine = capability->machine;
  if (machine->stop_lock == NULL || capability->stop_depth != 0) {
    return;
  }
  if (__atomic_load_n(&machine->stop_requested, __ATOMIC_ACQUIRE)) {
    /* A root frame publishes the roots, so the collection of the leader
       updates them. */
    AihcRootFrame frame;
    aihc_roots_enter(capability, &frame, root_count, roots);
    aihc_host_lock_acquire(machine->stop_lock);
    if (machine->stop_requested) {
      aihc_park(machine);
    }
    aihc_host_lock_release(machine->stop_lock);
    aihc_roots_leave(capability, &frame);
  }
  /* The stop can have started a gen2 cycle. The capability takes its part
     of the snapshot before it runs program code. A capability that was
     not running during that stop takes its part at its first safepoint. */
  aihc_gc_snapshot_resume(capability, root_count, roots);
}

void aihc_stop_phase_add(const AihcCapability *capability, AihcStopPhase phase,
                         uint64_t duration_ns) {
  if (capability->machine->stop_lock != NULL && capability->stop_depth != 0) {
    aihc_stop_phase_ns[aihc_stop_cause][phase] += duration_ns;
  }
}

void aihc_stop_begin(AihcCapability *capability, AihcStopCause cause,
                     uint64_t root_count, AihcSlot *roots) {
  AihcMachine *machine = capability->machine;
  if (machine->stop_lock == NULL || capability->stop_depth++ != 0) {
    return;
  }
  AihcRootFrame frame;
  aihc_roots_enter(capability, &frame, root_count, roots);
  aihc_host_lock_acquire(machine->stop_lock);
  /* Another leader goes first. This capability parks, and then it leads
     its own stop. */
  while (machine->stop_requested) {
    aihc_park(machine);
  }
  __atomic_store_n(&machine->stop_requested, 1, __ATOMIC_RELEASE);
  aihc_stop_requested_ns = aihc_host_monotonic_ns();
  /* Every running capability except the leader parks. */
  while (machine->parked_count + 1 != machine->running_count) {
    aihc_host_condition_wait(machine->stop_condition, machine->stop_lock);
  }
  uint64_t wait_ns = aihc_host_monotonic_ns() - aihc_stop_requested_ns;
  aihc_histogram_add(&aihc_stop_wait_ns, wait_ns);
  aihc_stop_cause = cause;
  aihc_stop_phase_ns[cause][AIHC_STOP_PHASE_WAIT] += wait_ns;
  aihc_host_lock_release(machine->stop_lock);
  aihc_roots_leave(capability, &frame);
  aihc_gc_stop_started(capability, cause);
}

void aihc_stop_end(AihcCapability *capability) {
  AihcMachine *machine = capability->machine;
  if (machine->stop_lock == NULL || --capability->stop_depth != 0) {
    return;
  }
  aihc_host_lock_acquire(machine->stop_lock);
  uint64_t stop_ns = aihc_host_monotonic_ns() - aihc_stop_requested_ns;
  aihc_histogram_add(&aihc_stop_ns, stop_ns);
  aihc_histogram_add(&aihc_stop_cause_ns[aihc_stop_cause], stop_ns);
  __atomic_store_n(&machine->stop_requested, 0, __ATOMIC_RELEASE);
  aihc_host_condition_broadcast(machine->stop_condition);
  aihc_host_lock_release(machine->stop_lock);
  aihc_gc_stop_ended(capability);
}

static int aihc_signal_waiting(const AihcCapability *capability);
static void aihc_ticker_ensure(AihcMachine *machine);
static void aihc_signal_start_handlers(AihcCapability *capability);
static void aihc_weak_start_finalizers(AihcCapability *capability);

/* Do the collection that a program asked for. The schedule calls this
   function at its safepoint. The roots of the capability are in its
   records there, thus the collection needs no other roots.
   A requester first sets the generation and then takes its number. This
   function first reads the count and then takes the generation. Thus a
   request that the count includes was made before the collection starts.
   The collection serves the requests up to that count. A request that the
   count does not include can lose its generation to this function. Then
   no collection serves it, and the requester asks again. */
static void aihc_serve_collection_request(AihcCapability *capability) {
  AihcMachine *machine = capability->machine;
  if (__atomic_load_n(&machine->gc_request_generation, __ATOMIC_ACQUIRE) == 0) {
    return;
  }
  uint64_t served =
      __atomic_load_n(&machine->gc_request_count, __ATOMIC_SEQ_CST);
  uint64_t requested =
      __atomic_exchange_n(&machine->gc_request_generation, 0, __ATOMIC_SEQ_CST);
  if (requested == 0) {
    return;
  }
  if (requested == 1) {
    aihc_gc_collect_minor(capability, 0, NULL, NULL);
  } else {
    aihc_gc_collect_generation(capability, (unsigned)(requested - 1), 0, NULL,
                               NULL);
  }
  uint64_t done =
      __atomic_load_n(&machine->gc_request_served, __ATOMIC_RELAXED);
  while (done < served && !__atomic_compare_exchange_n(
                              &machine->gc_request_served, &done, served, 0,
                              __ATOMIC_RELEASE, __ATOMIC_RELAXED)) {
  }
}

uint64_t aihc_rts_request_collection(int64_t generation) {
  AihcMachine *machine = &aihc_machine;
  uint64_t wanted = generation < 0   ? 1
                    : generation > 2 ? 3
                                     : (uint64_t)generation + 1;
  uint64_t current =
      __atomic_load_n(&machine->gc_request_generation, __ATOMIC_RELAXED);
  while (current < wanted &&
         !__atomic_compare_exchange_n(&machine->gc_request_generation, &current,
                                      wanted, 0, __ATOMIC_SEQ_CST,
                                      __ATOMIC_RELAXED)) {
  }
  return __atomic_add_fetch(&machine->gc_request_count, 1, __ATOMIC_SEQ_CST);
}

uint64_t aihc_rts_collection_served(void) {
  return __atomic_load_n(&aihc_machine.gc_request_served, __ATOMIC_ACQUIRE);
}

static const AihcResume *aihc_schedule(AihcCapability *capability) {
  if (capability->callback_frames != NULL) {
    aihc_fail("a foreign callback cannot suspend");
  }
  AihcMachine *machine = capability->machine;
  /* The thread stops, so the timer deadline of its transaction no longer
     belongs to the capability. The thread can continue on another
     capability, or another thread can begin a transaction here. */
  capability->stm_deadline_thread = 0;
  /* The thread that ran here is suspended: its record names its top frame,
     and the next thread sets the stack pointer when it resumes. Until then
     the capability runs no stack, so a collection in the schedule takes the
     stack of that thread for a suspended stack, as in the idle wait. */
  capability->stack_next = NULL;
  /* A thread that starts a wait while it is masked interruptibly, or that
     sends a throwTo, takes its own oldest message instead of the wait. */
  AihcThread *previous = capability->current_thread;
  if (previous != NULL) {
    previous->saved_errno = errno;
    if (aihc_eventlog_scheduler_enabled) {
      aihc_eventlog_stop_thread(capability, previous);
    }
  }
  if (previous != NULL && previous->pending_head != NULL &&
      previous->blocked_kind != AIHC_BLOCKED_NONE) {
    aihc_object_lock(machine);
    aihc_try_deliver_locked(capability, previous);
    aihc_object_unlock(machine);
  }
  /* The capability runs no thread now. The current thread is a root, so an
     idle capability that keeps it holds a finished thread, and the
     finalizers of that thread do not run. A thread that is not finished has
     other references. */
  capability->current_thread = NULL;
  __atomic_store_n(&capability->spark_running, 0, __ATOMIC_RELAXED);
  aihc_spark_set_hungry(capability, 0);
  for (;;) {
    /* The scheduler is a safepoint: the roots of the capability are in its
       records. */
    aihc_safepoint(capability, 0, NULL);
    aihc_serve_collection_request(capability);
    /* A safe call returned, and its thread continues on its own OS thread.
       This OS thread waits until it gets the capability again. */
    if (__atomic_load_n(&capability->returner_count, __ATOMIC_SEQ_CST) != 0) {
      aihc_handover_yield(capability, 0);
      continue;
    }
    if (__atomic_load_n(&machine->deadlock_pending, __ATOMIC_SEQ_CST) &&
        capability->deadlock_exception != NULL) {
      aihc_deadlock_raise(capability);
    }
    aihc_take_inbox(capability);
    if (__atomic_load_n(&capability->interrupt, __ATOMIC_RELAXED)) {
      (void)aihc_take_interrupt(capability, NULL);
    }
    aihc_signal_start_handlers(capability);
    aihc_weak_start_finalizers(capability);
    (void)machine->io_backend->poll(capability, 0);
    if (capability->run_queue_head != NULL) {
      if (machine->workers_active) {
        aihc_push_threads(capability);
      }
      /* A bound thread runs only on its own OS thread, and the OS thread of
         a bound thread runs only that thread. */
      if (aihc_bound_switch(capability)) {
        continue;
      }
      /* The thread runs on this OS thread now, with its own errno. A
         thread that continues without a schedule keeps errno as it is. */
      AihcThread *next = aihc_dequeue_thread(capability);
      errno = next->saved_errno;
      if (aihc_eventlog_scheduler_enabled) {
        aihc_eventlog_run_thread(capability, next);
      }
      return aihc_select_or_raise(capability, next);
    }
    if (machine->workers_active) {
      if (aihc_spark_available(capability)) {
        aihc_spark_start_thread(capability);
        continue;
      }
      /* A push into the inbox, a shared spark, a completed IO request, or a
         timer ends the idle wait. */
      /* An idle capability runs no stack. A thread that it ran can run on
         another capability now, and the collector must not take the old
         stack pointer for the top of that stack. */
      capability->stack_next = NULL;
      __atomic_store_n(&capability->spark_wake, 0, __ATOMIC_SEQ_CST);
      __atomic_store_n(&capability->idle, 1, __ATOMIC_SEQ_CST);
      __atomic_add_fetch(&machine->idle_count, 1, __ATOMIC_SEQ_CST);
      aihc_spark_ask(capability);
      /* A sender of a throwTo sets the interrupt flag before it reads the
         idle flag, and this wait sets the idle flag before it reads the
         interrupt flag. Thus either the sender wakes the wait, or the wait
         does not start. */
      if (!aihc_inbox_used(capability) &&
          !__atomic_load_n(&capability->interrupt, __ATOMIC_SEQ_CST) &&
          __atomic_load_n(&machine->shared_spark_count, __ATOMIC_SEQ_CST) ==
              0) {
        (void)machine->io_backend->poll(capability, 1);
      }
      __atomic_store_n(&capability->idle, 0, __ATOMIC_SEQ_CST);
      __atomic_sub_fetch(&machine->idle_count, 1, __ATOMIC_SEQ_CST);
      continue;
    }
    /* Without workers, only this capability can commit. If each of its
       requests is a transaction that waits in retry without a timer, and
       no safe call can return, no wait can end. Then the newest blocked
       thread raises an exception, as in aihc_idle_enter. */
    if (capability->io_request_count != 0 && capability->safe_calls == NULL &&
        !__atomic_load_n(&machine->deadlock_pending, __ATOMIC_SEQ_CST) &&
        aihc_stm_only_forever_waits(capability)) {
      if (!aihc_stm_abandon_newest(machine,
                                   aihc_deadlock_newest_mvar(machine)) &&
          !aihc_deadlock_begin(machine)) {
        /* No waiter names a thread: each wait ends. */
        aihc_stm_wake_waiters(machine, AIHC_STM_WAIT_ABANDONED);
      }
      continue;
    }
    if (capability->io_request_count != 0) {
      if (capability->machine->io_backend->poll(capability, 1) ==
          AIHC_IO_POLL_SUSPENDED) {
        return NULL;
      }
      continue;
    }
    /* A thread in a safe call can return and give work. The capability is
       free until then. */
    if (capability->safe_calls != NULL) {
      aihc_handover_yield(capability, 1);
      continue;
    }
    if (aihc_deadlock_begin(machine)) {
      continue;
    }
    aihc_fail("no runnable threads");
  }
}

/* The caller reserves sixteen slots. This operation cannot collect. */
static AihcIoRequest *aihc_io_request_new(AihcCapability *capability) {
  AihcIoRequest *request = (AihcIoRequest *)aihc_gc_allocate_pinned(
      capability, aihc_record_words(sizeof(*request)));
  request->header = (AihcSlot)(uintptr_t)&aihc_io_request_info;
  request->capability = capability;
  return request;
}

const AihcInfo aihc_io_handle_info = {.object_kind = AIHC_OBJECT_IO_HANDLE};

AihcIoHandle *aihc_io_handle_new(AihcCapability *capability) {
  AihcIoHandle *handle = (AihcIoHandle *)aihc_gc_allocate(
      capability, aihc_record_words(sizeof(AihcIoHandle)));
  *handle = (AihcIoHandle){.header = (AihcSlot)(uintptr_t)&aihc_io_handle_info,
                           .closed = 1};
  return handle;
}

/* Retain a pinned owner when the address names its payload.
   External buffers remain the caller's responsibility. */
static int aihc_io_request_buffer(AihcIoRequest *request, uint8_t *buffer,
                                  size_t offset, size_t length) {
  AihcCapability *capability = request->capability;
  uintptr_t address = (uintptr_t)buffer;
  /* A buffer in a region that moves is rejected. A large byte array never
     moves, and the lookup below finds it. */
  switch (aihc_region_kind(buffer)) {
  case AIHC_REGION_NURSERY:
  case AIHC_REGION_GEN1:
  case AIHC_REGION_GEN2:
  case AIHC_REGION_FROM1:
    return 0;
  default:
    break;
  }
  AihcMachine *machine = capability->machine;
  aihc_heap_lock(machine);
  int owned = 1;
  uintptr_t start = 0;
  uint64_t size = 0;
  AihcByteArray *array = aihc_pinned_array_containing(buffer, &start, &size);
  if (array != NULL) {
    uint64_t available = size - (address - start);
    if (offset > available || length > available - offset) {
      owned = 0;
    } else {
      aihc_write_barrier(capability, (AihcValue *)request);
      request->buffer_owner = (AihcValue *)array;
    }
  }
  aihc_heap_unlock(machine);
  if (!owned) {
    return 0;
  }
  request->buffer = buffer;
  request->offset = offset;
  request->length = length;
  return 1;
}

static AihcIoRequest *aihc_io_submit(AihcCapability *capability,
                                     AihcIoKind kind, AihcIoHandle *handle,
                                     uint8_t *buffer, int64_t offset,
                                     int64_t length) {
  AihcIoRequest *request = aihc_io_request_new(capability);
  request->kind = kind;
  request->state = AIHC_IO_SUBMITTED;
  aihc_write_barrier(capability, (AihcValue *)request);
  request->handle = handle;
  if (handle == NULL || handle->closed) {
    request->state = AIHC_IO_COMPLETED;
    request->result = aihc_io_error(AIHC_IO_ERROR_BAD_DESCRIPTOR);
    return request;
  }
  if (offset < 0 || length < 0 || (uint64_t)offset > SIZE_MAX ||
      (uint64_t)length > SIZE_MAX - (size_t)offset ||
      (buffer == NULL && length != 0)) {
    request->state = AIHC_IO_COMPLETED;
    request->result = aihc_io_error(AIHC_IO_ERROR_INVALID_ARGUMENT);
    return request;
  }
  uint32_t required_capability =
      kind == AIHC_IO_READ ? AIHC_IO_READABLE : AIHC_IO_WRITABLE;
  if ((handle->capabilities & required_capability) == 0) {
    request->state = AIHC_IO_COMPLETED;
    request->result = aihc_io_error(AIHC_IO_ERROR_BAD_DESCRIPTOR);
    return request;
  }
  if (!aihc_io_request_buffer(request, buffer, (size_t)offset,
                              (size_t)length)) {
    request->state = AIHC_IO_COMPLETED;
    request->result = aihc_io_error(AIHC_IO_ERROR_INVALID_ARGUMENT);
  }
  return request;
}

static AihcIoRequest *aihc_io_submit_open_request(AihcCapability *capability,
                                                  uint8_t *path,
                                                  int64_t requested_length,
                                                  int64_t requested_mode) {
  AihcIoRequest *request = aihc_io_request_new(capability);
  request->kind = AIHC_IO_OPEN;
  AihcIoHandle *open_handle = aihc_io_handle_new(capability);
  aihc_write_barrier(capability, (AihcValue *)request);
  request->handle = open_handle;
  request->state = AIHC_IO_SUBMITTED;
  if (requested_length < 0 || (uint64_t)requested_length > SIZE_MAX ||
      (path == NULL && requested_length != 0) || requested_mode < 0 ||
      requested_mode > 3) {
    request->state = AIHC_IO_COMPLETED;
    request->result = aihc_io_error(AIHC_IO_ERROR_INVALID_ARGUMENT);
    return request;
  }
  if (!aihc_io_request_buffer(request, path, 0, (size_t)requested_length)) {
    request->state = AIHC_IO_COMPLETED;
    request->result = aihc_io_error(AIHC_IO_ERROR_INVALID_ARGUMENT);
  }
  request->mode = requested_mode;
  return request;
}

int64_t aihc_io_open_result_error(void *result) {
  return ((AihcIoHandle *)result)->error;
}

int64_t aihc_memory_write_byte(void *opaque_buffer, int64_t offset,
                               int64_t value) {
  if (opaque_buffer == NULL || offset < 0 || value < 0 || value > UINT8_MAX) {
    return aihc_io_error(AIHC_IO_ERROR_INVALID_ARGUMENT);
  }
  ((uint8_t *)opaque_buffer)[(size_t)offset] = (uint8_t)value;
  return 0;
}

int64_t aihc_memory_read_byte(const void *opaque_buffer, int64_t offset) {
  if (opaque_buffer == NULL || offset < 0) {
    return aihc_io_error(AIHC_IO_ERROR_INVALID_ARGUMENT);
  }
  const uint8_t *buffer = opaque_buffer;
  return buffer[offset];
}

/* errno is a macro over a thread-local location, so a foreign import cannot
   name it. Foreign.C.Error reads and clears it through these instead. The
   setter reports the previous value so that it has a result to return. */
int64_t aihc_errno_get(void) { return (int64_t)errno; }

int64_t aihc_errno_set(int64_t value) {
  int previous = errno;
  errno = (int)value;
  return (int64_t)previous;
}

void *aihc_io_submit_read(AihcCapability *capability, void *opaque_handle,
                          void *opaque_buffer, int64_t offset, int64_t length) {
  return aihc_io_submit(capability, AIHC_IO_READ, opaque_handle, opaque_buffer,
                        offset, length);
}

void *aihc_io_submit_write(AihcCapability *capability, void *opaque_handle,
                           void *opaque_buffer, int64_t offset,
                           int64_t length) {
  return aihc_io_submit(capability, AIHC_IO_WRITE, opaque_handle, opaque_buffer,
                        offset, length);
}

void *aihc_io_submit_open(AihcCapability *capability, void *opaque_path,
                          int64_t length, int64_t mode) {
  return aihc_io_submit_open_request(capability, opaque_path, length, mode);
}

/* Submit a wait until the descriptor of the handle is ready for input
   (output zero) or for output (output one). A negative number of
   milliseconds waits with no deadline. Zero milliseconds only examines the
   descriptor. hWaitForInput and hReady use this. */
void *aihc_io_submit_wait(AihcCapability *capability, void *opaque_handle,
                          int64_t output, int64_t milliseconds) {
  AihcIoHandle *handle = opaque_handle;
  AihcIoRequest *request = aihc_io_request_new(capability);
  request->kind = AIHC_IO_WAIT;
  request->state = AIHC_IO_SUBMITTED;
  aihc_write_barrier(capability, (AihcValue *)request);
  request->handle = handle;
  request->buffer = NULL;
  request->buffer_owner = NULL;
  request->offset = 0;
  request->length = 0;
  request->mode = output;
  if (handle == NULL || handle->closed) {
    request->state = AIHC_IO_COMPLETED;
    request->result = aihc_io_error(AIHC_IO_ERROR_BAD_DESCRIPTOR);
    return request;
  }
  if (output != 0 && output != 1) {
    request->state = AIHC_IO_COMPLETED;
    request->result = aihc_io_error(AIHC_IO_ERROR_INVALID_ARGUMENT);
    return request;
  }
  uint32_t required_capability =
      output == 0 ? AIHC_IO_READABLE : AIHC_IO_WRITABLE;
  if ((handle->capabilities & required_capability) == 0) {
    request->state = AIHC_IO_COMPLETED;
    request->result = aihc_io_error(AIHC_IO_ERROR_BAD_DESCRIPTOR);
    return request;
  }
  if (milliseconds < 0) {
    request->deadline = UINT64_MAX;
  } else {
    uint64_t now = aihc_host_monotonic_ns();
    uint64_t span = (uint64_t)milliseconds;
    request->deadline =
        span > (UINT64_MAX - now) / 1000000 ? UINT64_MAX : now + span * 1000000;
  }
  return request;
}

int64_t aihc_io_take_result(void *opaque_request) {
  AihcIoRequest *request = opaque_request;
  if (request == NULL || request->state != AIHC_IO_COMPLETED) {
    aihc_fail("attempted to consume an incomplete IO request");
  }
  int64_t result = request->result;
  request->state = AIHC_IO_CONSUMED;
  request->buffer_owner = NULL;
  return result;
}

void *aihc_io_take_open_result(void *opaque_request) {
  AihcIoRequest *request = opaque_request;
  int64_t result = aihc_io_take_result(request);
  request->handle->error = result < 0 ? -result - 1 : 0;
  return request->handle;
}

static const AihcResume *aihc_resume_current(AihcCapability *capability,
                                             AihcValue *continuation) {
  aihc_suspend_continue(capability->current_thread, continuation, 0, 0);
  return aihc_select_thread(capability, capability->current_thread);
}

static const AihcResume *aihc_resume_current_value(AihcCapability *capability,
                                                   AihcValue *continuation,
                                                   AihcSlot value) {
  aihc_suspend_continue(capability->current_thread, continuation, 1, value);
  return aihc_select_thread(capability, capability->current_thread);
}

static AihcMVarWaiter *aihc_mvar_waiter_new(AihcCapability *capability,
                                            const AihcMVar *mvar,
                                            AihcValue *continuation,
                                            AihcSlot value) {
  AihcMVarWaiter *waiter = (AihcMVarWaiter *)aihc_record_allocate(
      capability, (const AihcValue *)mvar, aihc_record_words(sizeof(*waiter)));
  waiter->header = (AihcSlot)(uintptr_t)&aihc_mvar_waiter_info;
  waiter->next = NULL;
  waiter->thread = capability->current_thread;
  waiter->continuation = continuation;
  aihc_stack_note_top(continuation);
  aihc_thread_pause(capability, continuation);
  waiter->value = value;
  /* The caller holds the object lock, which guards the wait fields. */
  waiter->epoch = capability->current_thread->wait_epoch;
  aihc_thread_block(capability, capability->current_thread, AIHC_BLOCKED_MVAR,
                    (AihcValue *)(uintptr_t)mvar);
  /* A global waiter names a frame, which the remembered set keeps reached
     until its chunk is old. A young waiter takes no entry. */
  aihc_write_barrier(capability, (AihcValue *)waiter);
  return waiter;
}

static void aihc_mvar_append_waiter(AihcCapability *capability,
                                    AihcMVarWaiter **head,
                                    AihcMVarWaiter **tail,
                                    AihcMVarWaiter *waiter) {
  if (*tail == NULL) {
    *head = waiter;
  } else {
    aihc_write_barrier(capability, (AihcValue *)*tail);
    (*tail)->next = waiter;
  }
  *tail = waiter;
}

static AihcMVarWaiter *aihc_mvar_pop_waiter(AihcCapability *capability,
                                            AihcMVarWaiter **head,
                                            AihcMVarWaiter **tail) {
  for (;;) {
    AihcMVarWaiter *waiter = *head;
    if (waiter == NULL) {
      return NULL;
    }
    *head = waiter->next;
    if (*head == NULL) {
      *tail = NULL;
    }
    /* The link to the next waiter is deleted from an old record, as in
       aihc_dequeue_thread. */
    aihc_write_barrier(capability, (AihcValue *)waiter);
    waiter->next = NULL;
    /* An asynchronous exception cancelled the wait of a waiter whose epoch
       is not the epoch of its thread. Its value is not put. */
    if (aihc_waiter_live(waiter->thread, waiter->epoch)) {
      return waiter;
    }
  }
}

/* A woken waiter gives its continuation to its thread. The waiter can stay
   in the remembered set after this, and the frame is popped later, so the
   waiter keeps no pointer to it. */
static void aihc_mvar_wake(AihcCapability *capability, AihcMVarWaiter *waiter,
                           uint64_t count, AihcSlot value) {
  AihcValue *continuation = waiter->continuation;
  waiter->continuation = NULL;
  aihc_thread_unblock(capability, waiter->thread);
  aihc_suspend_continue(waiter->thread, continuation, count, value);
  aihc_enqueue_thread(capability, waiter->thread);
}

static AihcMVar *aihc_checked_mvar(void *opaque_mvar) {
  /* Compiled code can hand the variable with a pointer tag. */
  AihcMVar *mvar = (AihcMVar *)aihc_untag((AihcSlot)(uintptr_t)opaque_mvar);
  if (mvar == NULL) {
    aihc_fail("attempted an operation on a null MVar");
  }
  return mvar;
}

void *aihc_mvar_new(AihcCapability *capability) {
  AihcMVar *mvar = (AihcMVar *)aihc_gc_allocate(
      capability, aihc_record_words(sizeof(*mvar)));
  mvar->header = (AihcSlot)(uintptr_t)&aihc_mvar_info;
  __atomic_store_n(&mvar->full, (uint8_t)0, __ATOMIC_RELEASE);
  mvar->value = 0;
  mvar->readers_head = NULL;
  mvar->readers_tail = NULL;
  mvar->takers_head = NULL;
  mvar->takers_tail = NULL;
  mvar->putters_head = NULL;
  mvar->putters_tail = NULL;
  return mvar;
}

/* The object lock guards the state and the waiters of every MVar. A
   blocked thread schedules after the lock is free: a wake from another
   capability before the schedule puts the thread into the inbox, and the
   schedule takes it from there. */
const AihcResume *aihc_mvar_read(AihcCapability *capability, void *opaque_mvar,
                                 AihcValue *continuation) {
  AihcMVar *mvar = aihc_checked_mvar(opaque_mvar);
  AihcMachine *machine = capability->machine;
  aihc_object_lock(machine);
  aihc_write_barrier(capability, (AihcValue *)mvar);
  if (mvar->full) {
    AihcSlot value = mvar->value;
    aihc_object_unlock(machine);
    return aihc_resume_current_value(capability, continuation, value);
  }
  AihcMVarWaiter *waiter =
      aihc_mvar_waiter_new(capability, mvar, continuation, 0);
  aihc_mvar_append_waiter(capability, &mvar->readers_head, &mvar->readers_tail,
                          waiter);
  aihc_object_unlock(machine);
  return aihc_schedule(capability);
}

/* Whether an operation on the MVar needs no object lock. Only the threads of
   this capability reach a young MVar, and they do not run now. A thread of
   this capability adds each waiter, so no other capability uses an MVar with
   empty queues. */
static int aihc_mvar_is_private(const AihcMachine *machine,
                                const AihcMVar *mvar) {
  /* The queues of a global MVar can change now, so the test of the age comes
     first. */
  return machine->object_lock != NULL && aihc_value_is_young(machine, mvar) &&
         mvar->readers_head == NULL && mvar->takers_head == NULL &&
         mvar->putters_head == NULL;
}

const AihcResume *aihc_mvar_take(AihcCapability *capability, void *opaque_mvar,
                                 AihcValue *continuation) {
  AihcMVar *mvar = aihc_checked_mvar(opaque_mvar);
  AihcMachine *machine = capability->machine;
  if (aihc_mvar_is_private(machine, mvar) && mvar->full) {
    AihcSlot taken = mvar->value;
    aihc_write_barrier(capability, (AihcValue *)mvar);
    __atomic_store_n(&mvar->full, (uint8_t)0, __ATOMIC_RELEASE);
    mvar->value = 0;
    return aihc_resume_current_value(capability, continuation, taken);
  }
  aihc_object_lock(machine);
  aihc_write_barrier(capability, (AihcValue *)mvar);
  if (!mvar->full) {
    AihcMVarWaiter *waiter =
        aihc_mvar_waiter_new(capability, mvar, continuation, 0);
    aihc_mvar_append_waiter(capability, &mvar->takers_head, &mvar->takers_tail,
                            waiter);
    aihc_object_unlock(machine);
    return aihc_schedule(capability);
  }

  AihcSlot value = mvar->value;
  AihcMVarWaiter *putter = aihc_mvar_pop_waiter(capability, &mvar->putters_head,
                                                &mvar->putters_tail);
  if (putter == NULL) {
    __atomic_store_n(&mvar->full, (uint8_t)0, __ATOMIC_RELEASE);
    mvar->value = 0;
  } else {
    mvar->value = putter->value;
    aihc_mvar_wake(capability, putter, 0, 0);
  }
  aihc_object_unlock(machine);
  return aihc_resume_current_value(capability, continuation, value);
}

/* With several capabilities, a put into a global MVar promotes the value
   first. The promotion can collect, and a collection does not move a global
   MVar. */
const AihcResume *aihc_mvar_put(AihcCapability *capability, void *opaque_mvar,
                                AihcSlot value, AihcValue *continuation) {
  AihcMVar *mvar = aihc_checked_mvar(opaque_mvar);
  /* With several capabilities, the put pauses the thread first. A put that
     is an escape then copies an unclaimed thunk safely, and the pause does
     not depend on the age of the MVar. */
  if (capability->machine->capability_count > 1) {
    aihc_thread_pause(capability, continuation);
  }
  /* The promotion comes before the lock, because it can collect. */
  value = aihc_escape_in_operation(capability, (const AihcValue *)mvar, value,
                                   continuation);
  AihcMachine *machine = capability->machine;
  if (aihc_mvar_is_private(machine, mvar) && !mvar->full) {
    aihc_write_barrier(capability, (AihcValue *)mvar);
    __atomic_store_n(&mvar->full, (uint8_t)1, __ATOMIC_RELEASE);
    mvar->value = value;
    return aihc_resume_current(capability, continuation);
  }
  aihc_object_lock(machine);
  aihc_write_barrier(capability, (AihcValue *)mvar);
  if (mvar->full) {
    AihcMVarWaiter *waiter =
        aihc_mvar_waiter_new(capability, mvar, continuation, value);
    aihc_mvar_append_waiter(capability, &mvar->putters_head,
                            &mvar->putters_tail, waiter);
    aihc_object_unlock(machine);
    return aihc_schedule(capability);
  }

  AihcMVarWaiter *reader;
  while ((reader = aihc_mvar_pop_waiter(capability, &mvar->readers_head,
                                        &mvar->readers_tail)) != NULL) {
    aihc_mvar_wake(capability, reader, 1, value);
  }
  AihcMVarWaiter *taker =
      aihc_mvar_pop_waiter(capability, &mvar->takers_head, &mvar->takers_tail);
  if (taker == NULL) {
    aihc_count_escape(capability, (AihcValue *)mvar, value);
    __atomic_store_n(&mvar->full, (uint8_t)1, __ATOMIC_RELEASE);
    mvar->value = value;
  } else {
    aihc_mvar_wake(capability, taker, 1, value);
  }
  aihc_object_unlock(machine);
  return aihc_resume_current(capability, continuation);
}

/* The non-blocking MVar operations. None of them suspends the caller, so each
   one is an ordinary runtime call rather than a CPS call. Compiled code
   reads the full flag of isEmptyMVar# itself, at the offset asserted above.
   The take and the read give the value, or zero for an empty variable, so
   the flag and the value come from one state of the variable. */
AihcSlot aihc_mvar_try_take(AihcCapability *capability, void *opaque_mvar) {
  AihcMVar *mvar = aihc_checked_mvar(opaque_mvar);
  AihcMachine *machine = capability->machine;
  aihc_object_lock(machine);
  aihc_write_barrier(capability, (AihcValue *)mvar);
  if (!mvar->full) {
    aihc_object_unlock(machine);
    return 0;
  }
  AihcSlot value = mvar->value;
  AihcMVarWaiter *putter = aihc_mvar_pop_waiter(capability, &mvar->putters_head,
                                                &mvar->putters_tail);
  if (putter == NULL) {
    __atomic_store_n(&mvar->full, (uint8_t)0, __ATOMIC_RELEASE);
    mvar->value = 0;
  } else {
    mvar->value = putter->value;
    aihc_mvar_wake(capability, putter, 0, 0);
  }
  aihc_object_unlock(machine);
  return value;
}

AihcSlot aihc_mvar_try_read(AihcCapability *capability, void *opaque_mvar) {
  AihcMVar *mvar = aihc_checked_mvar(opaque_mvar);
  aihc_object_lock(capability->machine);
  AihcSlot value = mvar->full ? mvar->value : 0;
  aihc_object_unlock(capability->machine);
  return value;
}

/* The result is two when the put is an escape whose promotion needs a
   collection. The caller then collects at its store safepoint and tries
   again. */
uint64_t aihc_mvar_try_put(AihcCapability *capability, void *opaque_mvar,
                           AihcSlot value) {
  AihcMVar *mvar = aihc_checked_mvar(opaque_mvar);
  if (mvar->full) {
    capability->pause_top = NULL;
    return 0;
  }
  value = aihc_escape(capability, (const AihcValue *)mvar, value);
  if (value == AIHC_ESCAPE_COLLECT) {
    return 2;
  }
  AihcMachine *machine = capability->machine;
  aihc_object_lock(machine);
  if (mvar->full) {
    aihc_object_unlock(machine);
    return 0;
  }
  aihc_write_barrier(capability, (AihcValue *)mvar);
  AihcMVarWaiter *reader;
  while ((reader = aihc_mvar_pop_waiter(capability, &mvar->readers_head,
                                        &mvar->readers_tail)) != NULL) {
    aihc_mvar_wake(capability, reader, 1, value);
  }
  AihcMVarWaiter *taker =
      aihc_mvar_pop_waiter(capability, &mvar->takers_head, &mvar->takers_tail);
  if (taker == NULL) {
    aihc_count_escape(capability, (AihcValue *)mvar, value);
    __atomic_store_n(&mvar->full, (uint8_t)1, __ATOMIC_RELEASE);
    mvar->value = value;
  } else {
    aihc_mvar_wake(capability, taker, 1, value);
  }
  aihc_object_unlock(machine);
  return 1;
}

const AihcResume *aihc_await_io(AihcCapability *capability,
                                void *opaque_request, AihcValue *continuation) {
  AihcIoRequest *request = opaque_request;
  if (request == NULL) {
    aihc_fail("attempted to await a null IO request");
  }
  if (request->state == AIHC_IO_COMPLETED) {
    return aihc_resume_current(capability, continuation);
  }
  if (request->state != AIHC_IO_SUBMITTED) {
    aihc_fail("attempted to await an IO request more than once");
  }
  AihcSlot roots[] = {(AihcSlot)(uintptr_t)request,
                      (AihcSlot)(uintptr_t)continuation};
  AihcRootFrame frame;
  aihc_roots_enter(capability, &frame, 2, roots);
  int error = capability->machine->io_backend->prepare(request);
  if (error != 0) {
    request->state = AIHC_IO_COMPLETED;
    request->result = aihc_io_error(error);
    aihc_roots_leave(capability, &frame);
    return aihc_resume_current(capability, (AihcValue *)(uintptr_t)roots[1]);
  }

  int64_t result = 0;
  if (capability->machine->io_backend->try_request(request, &result)) {
    request->state = AIHC_IO_COMPLETED;
    request->result =
        capability->machine->io_backend->finish_request(request, result);
    aihc_roots_leave(capability, &frame);
    return aihc_resume_current(capability, (AihcValue *)(uintptr_t)roots[1]);
  }

  continuation = (AihcValue *)(uintptr_t)roots[1];
  aihc_roots_leave(capability, &frame);
  request->state = AIHC_IO_PENDING;
  aihc_write_barrier(capability, (AihcValue *)request);
  request->thread = capability->current_thread;
  request->continuation = continuation;
  aihc_stack_note_top(continuation);
  aihc_thread_pause(capability, continuation);
  aihc_object_lock(capability->machine);
  aihc_thread_block(capability, capability->current_thread, AIHC_BLOCKED_IO,
                    (AihcValue *)request);
  aihc_object_unlock(capability->machine);
  if (capability->io_requests_tail == NULL) {
    capability->io_requests_head = request;
  } else {
    capability->io_requests_tail->next = request;
  }
  capability->io_requests_tail = request;
  if (request->kind != AIHC_IO_TIMER) {
    capability->io_has_descriptors = 1;
  } else {
    uint64_t deadline = __atomic_load_n(&request->deadline, __ATOMIC_SEQ_CST);
    if (deadline < capability->io_timer_earliest) {
      capability->io_timer_earliest = deadline;
    }
  }
  __atomic_add_fetch(&capability->io_request_count, 1, __ATOMIC_SEQ_CST);
  return aihc_schedule(capability);
}

/* The header of a thunk that is not in the state Claiming. The object lock
   does not exclude that state: the entry of an AP_STACK thunk claims without
   a lock, and an update takes the state without a lock. See
   aihc_ap_stack_enter and aihc_thunk_publish. The worker does two stores and
   takes no lock between them, so the wait is short, and the caller can hold the
   object lock. */
static AihcSlot aihc_thunk_settled_header(const AihcValue *thunk) {
  unsigned spins = 0;
  for (;;) {
    AihcSlot header = __atomic_load_n(&thunk->header, __ATOMIC_ACQUIRE);
    if ((header & AIHC_HEADER_TAG_MASK) != AIHC_HEADER_TAG_MASK) {
      return header;
    }
    if (++spins >= 1024) {
      aihc_host_sleep_ns(1000);
      spins = 0;
    }
  }
}

/* Field zero of a thunk with bit zero alone names its owner thread, a blackhole
   queue of its owner, or the value. A thread record and a queue have kinds
   that no Haskell value has. */
static AihcThread *aihc_thunk_owner(const AihcValue *thunk,
                                    AihcBlackholeQueue **queue) {
  /* C promotes a dependent load to an acquire load. The word is the owner
     or the value, and a value can carry a pointer tag. */
  AihcValue *word =
      aihc_untag(__atomic_load_n(&thunk->fields[0], __ATOMIC_ACQUIRE));
  *queue = NULL;
  switch (aihc_value_info_table(word)->object_kind) {
  case AIHC_OBJECT_THREAD:
    return (AihcThread *)word;
  case AIHC_OBJECT_BLACKHOLE_QUEUE:
    *queue = (AihcBlackholeQueue *)word;
    return (*queue)->owner;
  default:
    return NULL;
  }
}

/* Remove a queue from the list of its owner. The list is a root of the
   capability, and a link between two queues takes the write barrier. */
static void aihc_unlink_queue(AihcCapability *capability,
                              AihcBlackholeQueue *queue) {
  AihcBlackholeQueue **link = &queue->owner->queues;
  AihcBlackholeQueue *previous = NULL;
  while (*link != NULL && *link != queue) {
    previous = *link;
    link = &previous->next;
  }
  if (*link == NULL) {
    aihc_fail("blackhole queue is not on the list of its owner");
  }
  if (previous != NULL) {
    aihc_write_barrier(capability, (AihcValue *)previous);
  }
  *link = queue->next;
  aihc_write_barrier(capability, (AihcValue *)queue);
  queue->next = NULL;
}

/* Wake the waiters of a queue with a value, with an exception, or with
   the thunk to evaluate again. */
static void aihc_wake_queue(AihcCapability *capability,
                            AihcBlackholeQueue *queue, AihcSlot value,
                            AihcWakeMode mode) {
  AihcBlackholeWaiter *waiter = queue->head;
  while (waiter != NULL) {
    AihcBlackholeWaiter *next = waiter->next;
    AihcValue *continuation = waiter->continuation;
    AihcThread *thread = waiter->thread;
    /* The thread and the frame are deleted from an old record, as in
       aihc_mvar_pop_waiter. The barrier shades them, so a gen2 cycle that
       took its snapshot with the thread on this queue still marks the
       thread. The run queue is a root, and the cycle does not scan it
       again. */
    aihc_write_barrier(capability, (AihcValue *)waiter);
    /* As for an MVar waiter: the frame is popped later. */
    waiter->continuation = NULL;
    waiter->thread = NULL;
    /* An asynchronous exception cancelled the wait of a waiter whose epoch
       is not the epoch of its thread. */
    if (aihc_waiter_live(thread, waiter->epoch)) {
      aihc_thread_unblock(capability, thread);
      switch (mode) {
      case AIHC_WAKE_RAISE:
        aihc_suspend_raise(thread, (AihcValue *)(uintptr_t)value, continuation);
        break;
      case AIHC_WAKE_EVAL:
        aihc_suspend_eval(thread, (AihcValue *)(uintptr_t)value, continuation);
        break;
      default:
        aihc_suspend_result(thread, continuation, value);
        break;
      }
      aihc_enqueue_thread(capability, thread);
    }
    waiter = next;
  }
}

/* A thread finds a claimed thunk. On one capability the owner runs on this
   capability, so the thread attaches itself to the queue of the thunk at
   once. The first waiter makes the queue. The eval helper reserved the
   waiter and the queue before it entered the C runtime. A collection on that
   path can follow an evaluated thunk to its value, so a value continues the
   thread. */
static void aihc_attach_waiter(AihcCapability *capability, AihcValue *value,
                               AihcThread *owner, AihcBlackholeQueue *queue,
                               AihcValue *continuation);

const AihcResume *aihc_block_on_blackhole(AihcCapability *capability,
                                          AihcValue *value,
                                          AihcValue *continuation) {
  AihcThread *current = capability->current_thread;
  /* Compiled code can hand the value with a pointer tag. The tag stays
     on a value that continues the thread. */
  AihcSlot given = (AihcSlot)(uintptr_t)value;
  value = aihc_untag_pointer(value);
  if (value == NULL) {
    aihc_fail("attempted to block on null");
  }
  /* The pause claims the thunks of this thread before it waits. The object
     lock covers the look at the owner and the attach, so an update on
     another capability cannot miss the waiter. */
  aihc_stack_note_top(continuation);
  aihc_thread_pause(capability, continuation);
  AihcMachine *machine = capability->machine;
  aihc_object_lock(machine);
  AihcBlackholeQueue *queue = NULL;
  int blackhole =
      (aihc_thunk_settled_header(value) & AIHC_HEADER_EVALUATING) != 0;
  AihcThread *owner = blackhole ? aihc_thunk_owner(value, &queue) : NULL;
  if (owner == NULL) {
    AihcSlot result = blackhole ? value->fields[0] : given;
    aihc_object_unlock(machine);
    aihc_suspend_result(current, continuation, result);
    return aihc_select_thread(capability, current);
  }
  /* A spark thread that needs the value of its own thunk waits without end. The
     program can have no need for that value, thus it does not stop here. */
  if (owner == current && !current->spark) {
    aihc_fail("blackholed thunk re-entered");
  }
  aihc_attach_waiter(capability, value, owner, queue, continuation);
  aihc_object_unlock(machine);
  return aihc_schedule(capability);
}

/* Attach the current thread to the queue of a thunk that another thread
   claimed. The first waiter makes the queue. The caller holds the object
   lock, and it reserved the waiter and the queue. */
static void aihc_attach_waiter(AihcCapability *capability, AihcValue *value,
                               AihcThread *owner, AihcBlackholeQueue *queue,
                               AihcValue *continuation) {
  AihcThread *current = capability->current_thread;
  /* A waiter of a global thunk is global. */
  const AihcValue *container = queue == NULL ? value : (const AihcValue *)queue;
  AihcBlackholeWaiter *waiter = (AihcBlackholeWaiter *)aihc_record_allocate(
      capability, container, aihc_record_words(sizeof(*waiter)));
  waiter->header = (AihcSlot)(uintptr_t)&aihc_blackhole_waiter_info;
  waiter->thread = current;
  waiter->continuation = continuation;
  waiter->next = NULL;
  waiter->epoch = current->wait_epoch;
  aihc_thread_block(capability, current, AIHC_BLOCKED_BLACKHOLE, value);
  /* A global waiter names a frame, which the remembered set keeps reached
     until its chunk is old. A young waiter takes no entry. */
  aihc_write_barrier(capability, (AihcValue *)waiter);
  if (queue == NULL) {
    /* A queue of a global thunk is global. */
    queue = (AihcBlackholeQueue *)aihc_record_allocate(
        capability, value, aihc_record_words(sizeof(*queue)));
    queue->header = (AihcSlot)(uintptr_t)&aihc_blackhole_queue_info;
    queue->owner = owner;
    queue->thunk = value;
    queue->head = waiter;
    queue->tail = waiter;
    /* The global queues of the owner come before its young queues. Another
       capability walks the list only to a global queue, so it never reads
       or writes a young queue, which a local collection of the owner copies
       without the object lock. A young queue has a young thunk, so only the
       capability of the owner adds it. */
    AihcBlackholeQueue **link = &owner->queues;
    AihcBlackholeQueue *previous = NULL;
    if (aihc_value_is_young(capability->machine, queue)) {
      while (*link != NULL &&
             !aihc_value_is_young(capability->machine, *link)) {
        previous = *link;
        link = &previous->next;
      }
    }
    if (previous != NULL) {
      aihc_write_barrier(capability, (AihcValue *)previous);
    }
    queue->next = *link;
    *link = queue;
    /* A global queue can name a younger queue of its owner and the waiter,
       so it goes into the remembered set. A young queue takes no entry. */
    aihc_write_barrier(capability, (AihcValue *)queue);
    aihc_write_barrier(capability, value);
    __atomic_store_n(&value->fields[0], (AihcSlot)(uintptr_t)queue,
                     __ATOMIC_RELEASE);
  } else {
    aihc_write_barrier(capability, (AihcValue *)queue->tail);
    queue->tail->next = waiter;
    aihc_write_barrier(capability, (AihcValue *)queue);
    queue->tail = waiter;
  }
}

/* noDuplicate#: the evaluations of the thread must not run twice. The walk
   claims the thunk of each update frame that no pause processed, from the
   lowest such frame up. It marks each frame that it passes. A thunk that
   another thread claimed, or that another evaluation finished, means that this
   evaluation is a duplicate from that frame on. The thread then gives up the
   frames above it. The walk did not claim the thunks of those frames. The
   thread waits for that thunk with the parent continuation of the frame, or
   it continues there with the value. On one capability every suspension
   pauses, so no duplicate exists, but the walk is the same. See
   "noDuplicate#" in docs/multi-threaded-rts-design.md. */
const AihcResume *aihc_no_duplicate(AihcCapability *capability,
                                    AihcValue *continuation) {
  AihcThread *current = capability->current_thread;
  if (current == NULL) {
    aihc_fail("noDuplicate# without a running thread");
  }
  AihcMachine *machine = capability->machine;
  aihc_object_lock(machine);
  /* The new frames, from the top. The claims start at the lowest frame, so a
     duplicate frame stops them before the frames above it. Thus the walk gives
     no claim back. A claim deletes field zero of a thunk without an owner
     word, so such a thunk cannot go back to its code. */
  AihcValue **frames = NULL;
  size_t count = 0;
  size_t capacity = 0;
  for (AihcValue *frame = continuation;
       frame != NULL && aihc_region_kind(frame) == AIHC_REGION_STACK;
       frame = (AihcValue *)(uintptr_t)frame->fields[0]) {
    const AihcInfo *info = aihc_frame_info_table(frame);
    if (info->frame_kind == AIHC_FRAME_STOP || info->field_count == 0 ||
        (frame->header & AIHC_FRAME_PROCESSED) != 0) {
      break;
    }
    if (count == capacity) {
      capacity = capacity == 0 ? 64 : capacity * 2;
      AihcValue **grown = realloc(frames, capacity * sizeof(*frames));
      if (grown == NULL) {
        aihc_fail("out of memory");
      }
      frames = grown;
    }
    frames[count++] = frame;
  }
  AihcValue *lowest = NULL;
  while (count != 0 && lowest == NULL) {
    AihcValue *frame = frames[--count];
    if (aihc_frame_info_table(frame)->frame_kind == AIHC_FRAME_UPDATE) {
      AihcValue *thunk = (AihcValue *)(uintptr_t)frame->fields[1];
      if (aihc_value_info_table(thunk)->object_kind ==
              AIHC_OBJECT_INDIRECTION ||
          aihc_value_info_table(thunk)->needs_eval == AIHC_NEEDS_EVAL_NONE) {
        /* Another evaluation finished the thunk, and a collection made it an
           indirection. Field zero is the value. A thunk that updates itself
           is the value. */
        lowest = frame;
      } else {
        if ((aihc_thunk_settled_header(thunk) & AIHC_HEADER_TAG_MASK) == 0) {
          aihc_write_barrier(capability, thunk);
          aihc_thunk_claim(thunk, current);
          /* An update takes no lock for a thunk that no thread claimed. It
             can thus finish the thunk before this claim, which then does
             nothing. */
          (void)aihc_thunk_settled_header(thunk);
        }
        AihcBlackholeQueue *queue = NULL;
        if (aihc_thunk_owner(thunk, &queue) != current) {
          lowest = frame;
        }
      }
    }
    frame->header |= AIHC_FRAME_PROCESSED;
  }
  free(frames);
  if (lowest == NULL) {
    aihc_object_unlock(machine);
    return aihc_resume_current(capability, continuation);
  }
  AihcValue *thunk = (AihcValue *)(uintptr_t)lowest->fields[1];
  AihcValue *parent = (AihcValue *)(uintptr_t)lowest->fields[0];
  if (aihc_value_info_table(thunk)->needs_eval == AIHC_NEEDS_EVAL_NONE) {
    aihc_object_unlock(machine);
    aihc_suspend_result(current, parent, (AihcSlot)(uintptr_t)thunk);
    return aihc_select_thread(capability, current);
  }
  AihcBlackholeQueue *queue = NULL;
  AihcThread *owner = aihc_thunk_owner(thunk, &queue);
  if (owner == NULL) {
    /* Another evaluation finished the thunk: field zero is its result. */
    AihcSlot value = __atomic_load_n(&thunk->fields[0], __ATOMIC_ACQUIRE);
    aihc_object_unlock(machine);
    aihc_suspend_result(current, parent, value);
    return aihc_select_thread(capability, current);
  }
  aihc_stack_note_top(parent);
  aihc_attach_waiter(capability, thunk, owner, queue, parent);
  aihc_object_unlock(machine);
  return aihc_schedule(capability);
}
const AihcResume *aihc_complete_io(AihcCapability *capability, int64_t result) {
  AihcIoRequest *request = capability->io_requests_head;
  if (request == NULL) {
    aihc_fail("IO completion has no pending request");
  }
  capability->io_requests_head = request->next;
  --capability->io_request_count;
  int64_t request_result =
      capability->machine->io_backend->finish_request(request, result);
  aihc_resume_io_request(capability, request, request_result);

  while (capability->io_requests_head != NULL) {
    request = capability->io_requests_head;
    if (!capability->machine->io_backend->try_request(request,
                                                      &request_result)) {
      break;
    }
    request_result = capability->machine->io_backend->finish_request(
        request, request_result);
    capability->io_requests_head = request->next;
    --capability->io_request_count;
    aihc_resume_io_request(capability, request, request_result);
  }
  if (capability->io_requests_head == NULL) {
    capability->io_requests_tail = NULL;
  }
  return aihc_schedule(capability);
}

/* The direct update of GRIN: the thunk becomes an indirection. Only a
   program in the GRIN text format has this operation. The lowering of
   Haskell code makes update frames, which use aihc_update_blackhole. The
   stores have no order and look for no waiters, so a thunk that two
   capabilities share must not take this update. */
AihcValue *aihc_update(AihcCapability *capability, AihcValue *object,
                       AihcValue *value) {
  if (object == NULL || value == NULL) {
    aihc_fail("attempted to update with null");
  }
  AihcSlot stored = aihc_escape(capability, object, (AihcSlot)(uintptr_t)value);
  if (stored == AIHC_ESCAPE_COLLECT) {
    return NULL;
  }
  value = (AihcValue *)(uintptr_t)stored;
  aihc_write_barrier_update(capability, object);
  /* An indirection has two words, and the rest of the thunk is slop. The
     collector never walks it: it follows an indirection of a generation it
     copies and leaves an older one in place. A heap walker, such as the
     collector fuzz driver, does walk old generations, so the slop reads as
     zero words, which no object header is. */
  uint64_t words = aihc_value_words(object) - AIHC_ERA_WORDS;
  object->fields[0] = (AihcSlot)value;
  object->header = (AihcSlot)(uintptr_t)&aihc_indirection_info;
  for (uint64_t index = 1; index < words - 1; ++index) {
    object->fields[index] = 0;
  }
  aihc_era_indirection(object, words);
  return value;
}

/* The update of a thunk at the end of its evaluation. The value goes into
   field zero, and the header keeps the thunk table with bit zero. A thunk
   that no pause claimed is the usual case. A claimed thunk can have a queue
   of this thread, whose waiters wake. The collector follows an evaluated
   thunk to its value, as it follows an indirection. */
AihcValue *aihc_update_blackhole(AihcCapability *capability, AihcValue *object,
                                 AihcValue *value) {
  return aihc_update_blackhole_mode(capability, object, value, AIHC_WAKE_VALUE,
                                    NULL);
}

/* The update popped its frame, so the thunk is a plain root here. While this
   capability waits for the collection, another evaluation can finish the
   thunk. The collection then follows the thunk to that value, and an update
   must not write into the value. The value stands, as it does for an
   indirection in aihc_update_blackhole_mode. The value can be an AP_STACK
   thunk of a frozen evaluation. That thunk continues the same evaluation, so
   its update with this result is correct. */
uint64_t aihc_update_collect(AihcCapability *capability, AihcSlot *roots) {
  aihc_escape_collect(capability, 3, roots, NULL);
  if (aihc_tag_of(roots[1]) != 0) {
    return 0;
  }
  AihcObjectKind kind =
      aihc_value_info_table((AihcValue *)(uintptr_t)roots[1])->object_kind;
  return kind == AIHC_OBJECT_THUNK || kind == AIHC_OBJECT_INDIRECTION;
}

/* Update a thunk that was in the state Thunk with the given header, without
   the object lock. The result is zero when the thunk is in a different state
   now, and the update then stored nothing.

   The swap takes the state Claiming before the store of the value. A store
   of the value before the swap could replace the queue of a claim that came
   after the load of the header. The waiters of that queue then never wake.
   In the state Claiming, no other thread stores into the thunk, and each
   reader loads the header again. The stores need no lock and have no
   safepoint between them, so the state is short. */
static int aihc_thunk_publish(AihcValue *thunk, AihcSlot header,
                              AihcValue *value) {
  if (!__atomic_compare_exchange_n(&thunk->header, &header,
                                   header | AIHC_HEADER_TAG_MASK, 0,
                                   __ATOMIC_ACQ_REL, __ATOMIC_RELAXED)) {
    return 0;
  }
  __atomic_store_n(&thunk->fields[0], (AihcSlot)(uintptr_t)value,
                   __ATOMIC_RELEASE);
  __atomic_store_n(&thunk->header, header | AIHC_HEADER_EVALUATING,
                   __ATOMIC_RELEASE);
  return 1;
}

/* The update of a thunk. The waiters of its queue get the value, or with
   AIHC_WAKE_EVAL, they evaluate the thunk again. A frozen evaluation uses
   that mode: the value is an AP_STACK thunk, not a value in weak head
   normal form. With AIHC_WAKE_RAISE, the value is a frozen raise, and the
   waiters get its exception, as an evaluation of the thunk gives it. The
   update then gives that exception to the caller too, because a promotion
   can move it. */
static AihcValue *aihc_update_blackhole_mode(AihcCapability *capability,
                                             AihcValue *object,
                                             AihcValue *value,
                                             AihcWakeMode mode,
                                             AihcValue **exception) {
  if (object == NULL || value == NULL) {
    aihc_fail("attempted to update with null");
  }
  AihcObjectKind kind = aihc_value_info_table(object)->object_kind;
  if (kind == AIHC_OBJECT_INDIRECTION) {
    /* Another evaluation of the thunk finished first, and a collection
       made the thunk an indirection to that value. The value stands. That
       update woke the waiters, and nothing claims an indirection. */
    return value;
  }
  if (aihc_value_info_table(object)->needs_eval == AIHC_NEEDS_EVAL_NONE) {
    /* A thunk that updates itself is a value now, because another evaluation
       of it finished first. That value stands. */
    return value;
  }
  if (kind != AIHC_OBJECT_THUNK) {
    aihc_fail("attempted to update a cell that is not a thunk");
  }
  AihcMachine *machine = capability->machine;
  /* A thunk of the local heap is reachable only by the threads of this
     capability, which do not run now. Its update is no escape, and without
     a queue it needs no lock. Most thunks that reach this function are old
     thunks of gen1, which the inline update leaves here. */
  if (aihc_value_is_young(machine, object)) {
    AihcSlot local_header = __atomic_load_n(&object->header, __ATOMIC_ACQUIRE);
    AihcBlackholeQueue *local_queue = NULL;
    if ((local_header & AIHC_HEADER_TAG_MASK) != AIHC_HEADER_TAG_MASK) {
      if ((local_header & AIHC_HEADER_EVALUATING) != 0) {
        (void)aihc_thunk_owner(object, &local_queue);
      }
      if (local_queue == NULL) {
        capability->pause_top = NULL;
        aihc_write_barrier_update_local(capability, object);
        __atomic_store_n(&object->fields[0], (AihcSlot)(uintptr_t)value,
                         __ATOMIC_RELEASE);
        __atomic_store_n(&object->header, local_header | AIHC_HEADER_EVALUATING,
                         __ATOMIC_RELEASE);
        return value;
      }
    }
  }
  /* The promotion comes before the object lock, because it can collect. A
     frozen evaluation gives an AP_STACK thunk, whose frames can name a
     thunk under evaluation, so it takes the general escape. A frozen raise
     has no frames. Its exception is a value of the evaluation, as the
     value of an update is, so it takes the escape of an update. */
  AihcSlot stored =
      mode == AIHC_WAKE_EVAL
          ? aihc_escape(capability, object, (AihcSlot)(uintptr_t)value)
          : aihc_escape_update(capability, object, (AihcSlot)(uintptr_t)value);
  if (stored == AIHC_ESCAPE_COLLECT) {
    return NULL;
  }
  /* The update deletes the owner or the queue in field zero and every free
     variable, so the barrier shades them. */
  aihc_count_escape(capability, object, (AihcSlot)(uintptr_t)value);
  value = (AihcValue *)(uintptr_t)stored;
  if (mode == AIHC_WAKE_RAISE) {
    /* Field two of a frozen raise is its exception. The read comes before
       the stores below: after them, another capability can enter the frozen
       raise, and that entry clears its fields. The object lock does not
       prevent this, because the entry takes no lock. The rest of this
       update has no safepoint, so no collection can move or free the
       exception before the caller gets it. */
    *exception = (AihcValue *)(uintptr_t)aihc_value_fields_const(value)[2];
  }
  aihc_write_barrier_update(capability, object);
  /* A thunk that no pause claimed has no waiters, so the update needs no
     lock. */
  AihcSlot header = __atomic_load_n(&object->header, __ATOMIC_ACQUIRE);
  if ((header & AIHC_HEADER_TAG_MASK) == 0 &&
      aihc_thunk_publish(object, header, value)) {
    return value;
  }
  /* A thunk of the local heap is reachable only by the threads of this
     capability, which do not run now. Without a queue, its update needs no
     lock either. A queue is on the list of its owner, which other
     capabilities change under the lock. */
  if (aihc_value_is_young(machine, object)) {
    AihcBlackholeQueue *local_queue = NULL;
    if ((header & AIHC_HEADER_EVALUATING) != 0) {
      (void)aihc_thunk_owner(object, &local_queue);
    }
    if (local_queue == NULL) {
      __atomic_store_n(&object->fields[0], (AihcSlot)(uintptr_t)value,
                       __ATOMIC_RELEASE);
      __atomic_store_n(&object->header, header | AIHC_HEADER_EVALUATING,
                       __ATOMIC_RELEASE);
      return value;
    }
  }
  aihc_object_lock(machine);
  /* The state is Claimed or Evaluated, because no thunk goes back to the state
     Thunk. Each other store into the thunk now takes the lock. */
  header = aihc_thunk_settled_header(object);
  AihcBlackholeQueue *queue = NULL;
  if ((header & AIHC_HEADER_EVALUATING) != 0) {
    (void)aihc_thunk_owner(object, &queue);
  }
  /* Both stores are release stores: the value is in field zero before a
     reader can see bit zero. */
  __atomic_store_n(&object->fields[0], (AihcSlot)(uintptr_t)value,
                   __ATOMIC_RELEASE);
  __atomic_store_n(&object->header, header | AIHC_HEADER_EVALUATING,
                   __ATOMIC_RELEASE);
  if (queue != NULL) {
    /* The queue of the owner, or the queue of another thread when this
       evaluation is a duplicate. The value stands, and the waiters get it
       now. */
    aihc_unlink_queue(capability, queue);
    AihcSlot wake = (AihcSlot)(uintptr_t)value;
    if (mode == AIHC_WAKE_EVAL) {
      wake = (AihcSlot)(uintptr_t)object;
    } else if (mode == AIHC_WAKE_RAISE) {
      wake = (AihcSlot)(uintptr_t)*exception;
    }
    aihc_wake_queue(capability, queue, wake, mode);
  }
  aihc_object_unlock(machine);
  return value;
}
/* Whether the running thread claimed a thunk. A collection deletes the
   free variables of a claimed thunk (see aihc_drop_free_variables), so an
   exception must not put such a thunk back to its code. Only the owner
   changes field zero from the owner to its queue, so the owner reads it
   without the object lock. */
static int aihc_thunk_claimed_by_current(AihcCapability *capability,
                                         AihcValue *thunk) {
  if (aihc_value_info_table(thunk)->object_kind != AIHC_OBJECT_THUNK) {
    return 0;
  }
  AihcSlot header = __atomic_load_n(&thunk->header, __ATOMIC_ACQUIRE);
  if ((header & AIHC_HEADER_TAG_MASK) != AIHC_HEADER_EVALUATING) {
    return 0;
  }
  AihcBlackholeQueue *queue = NULL;
  return aihc_thunk_owner(thunk, &queue) == capability->current_thread;
}

/* Asynchronous exceptions. See "Asynchronous exceptions" in
   docs/exceptions.md.

   A thread has a masking state. maskAsyncExceptions# and the other mask
   operations push a restore-mask frame with the old state, set the new
   state, and apply the action. The restore-mask frame sets the old state
   again when the action returns, and so does an exception that unwinds
   through it.

   throwTo puts a message on the queue of the target and blocks the sender
   until the target takes the message. Only the capability of the target
   takes messages for it. Another capability lists the target on the
   async_targets list of that capability, sets its interrupt flag, and
   stores zero to its heap limit. The next heap check of the running thread
   there then fails, and the runtime looks at the list.

   The delivery freezes each evaluation between the top of the stack and
   the first catch frame. The frames above an update frame go into an
   AP_STACK thunk, and the thunk of the update frame becomes an indirection
   to it. A later evaluation of the thunk pushes the frames again and
   continues the work. Then the exception unwinds the frames that are left,
   as a synchronous exception does. */

extern const AihcInfo aihc_lir_restore_mask_info;
extern const AihcInfo aihc_lir_ap_stack_info;
extern const AihcInfo aihc_lir_cps_update_info;

/* The words of a restore-mask frame: the header, the parent, the state. */
#define AIHC_RESTORE_MASK_WORDS 3
/* The words of an AP_STACK thunk: the header, the owner word, the top
   frame copy, the function, the value, and the packed kind, count, and
   masking state. */
#define AIHC_AP_STACK_WORDS 6
/* See safepoint_misses in AihcCapability. */
#define AIHC_SAFEPOINT_MISSES 64

static const AihcResume *aihc_raise_async(AihcCapability *capability,
                                          AihcThread *thread);

/* Push a restore-mask frame above the given parent. The stack pointer of
   the capability must be directly above the parent. */
static AihcValue *aihc_push_restore_mask(AihcCapability *capability,
                                         AihcValue *parent, uint64_t state) {
  AihcValue *frame =
      aihc_stack_push(capability, AIHC_RESTORE_MASK_WORDS, &parent);
  frame->header = aihc_frame_word(&aihc_lir_restore_mask_info);
  frame->fields[0] = (AihcSlot)(uintptr_t)parent;
  frame->fields[1] = state;
  return frame;
}

static const AihcResume *aihc_resume_apply(AihcCapability *capability,
                                           AihcValue *function,
                                           AihcValue *continuation) {
  aihc_suspend_apply(capability->current_thread, function, continuation);
  return aihc_select_thread(capability, capability->current_thread);
}

/* Whether a thread takes an asynchronous exception now: it is unmasked, or
   it is masked interruptibly and waits in an interruptible operation. Every
   wait of this runtime is interruptible. */
static int aihc_async_deliverable(const AihcThread *thread) {
  if (thread->blocked_kind == AIHC_BLOCKED_FINISHED) {
    return 0;
  }
  return thread->mask_state == AIHC_MASK_UNMASKED ||
         (thread->mask_state == AIHC_MASK_INTERRUPTIBLE &&
          thread->blocked_kind != AIHC_BLOCKED_NONE);
}

/* Take the oldest message of the queue of a thread that a sender still
   waits for, and wake that sender. The caller holds the object lock. */
static AihcValue *aihc_take_message_locked(AihcCapability *capability,
                                           AihcThread *thread) {
  for (;;) {
    AihcMVarWaiter *message = thread->pending_head;
    if (message == NULL) {
      return NULL;
    }
    aihc_write_barrier(capability, (AihcValue *)thread);
    thread->pending_head = message->next;
    if (thread->pending_head == NULL) {
      thread->pending_tail = NULL;
    }
    aihc_write_barrier(capability, (AihcValue *)message);
    message->next = NULL;
    AihcThread *sender = message->thread;
    if (!aihc_waiter_live(sender, message->epoch)) {
      continue;
    }
    AihcValue *continuation = message->continuation;
    AihcValue *exception = (AihcValue *)(uintptr_t)message->value;
    message->thread = NULL;
    message->continuation = NULL;
    aihc_thread_unblock(capability, sender);
    aihc_suspend_continue(sender, continuation, 0, 0);
    aihc_enqueue_thread(capability, sender);
    return exception;
  }
}

/* The thread ended or will never take its messages: wake each sender. The
   caller holds the object lock. */
static void aihc_release_messages_locked(AihcCapability *capability,
                                         AihcThread *thread) {
  while (aihc_take_message_locked(capability, thread) != NULL) {
  }
}

/* Remove a timer request from the requests of the capability. */
static void aihc_cancel_timer(AihcCapability *capability,
                              AihcIoRequest *request) {
  AihcIoRequest *previous = NULL;
  for (AihcIoRequest **link = &capability->io_requests_head; *link != NULL;
       link = &(*link)->next) {
    if (*link == request) {
      *link = request->next;
      if (capability->io_requests_tail == request) {
        capability->io_requests_tail = previous;
      }
      request->next = NULL;
      request->state = AIHC_IO_COMPLETED;
      request->result = 0;
      __atomic_sub_fetch(&capability->io_request_count, 1, __ATOMIC_SEQ_CST);
      return;
    }
    previous = *link;
  }
}

/* Find the waiter record of the current wait of a thread in a list of an
   MVar or in the messages of a target thread. */
static AihcMVarWaiter *aihc_find_waiter(AihcMVarWaiter *head,
                                        const AihcThread *thread) {
  for (AihcMVarWaiter *waiter = head; waiter != NULL; waiter = waiter->next) {
    if (waiter->thread == thread && waiter->epoch == thread->wait_epoch) {
      return waiter;
    }
  }
  return NULL;
}

/* Cancel the wait of a thread of this capability. Its resumption then does
   the wait again: it evaluates the thunk of a blackhole wait, or it starts
   the MVar operation, the throwTo, or the IO wait again. The asynchronous
   exception that cancels the wait freezes the evaluation above it with
   this resumption. A later evaluation of a frozen thunk thus waits again,
   as the block frames of GHC do. The thunk itself can never go back to its
   code, because a collection can have deleted its free variables (see
   aihc_drop_free_variables). The caller holds the object lock. */
static void aihc_cancel_wait_locked(AihcCapability *capability,
                                    AihcThread *thread) {
  AihcValue *continuation = NULL;
  AihcValue *object = thread->blocked_on;
  AihcResumeKind kind = AIHC_RESUME_WAIT;
  AihcWaitKind wait = AIHC_WAIT_IO;
  AihcSlot value = 0;
  switch (thread->blocked_kind) {
  case AIHC_BLOCKED_MVAR:
  case AIHC_BLOCKED_BLACKHOLE:
  case AIHC_BLOCKED_THROW_TO: {
    if (thread->blocked_kind == AIHC_BLOCKED_BLACKHOLE) {
      kind = AIHC_RESUME_EVAL;
    } else if (thread->blocked_kind == AIHC_BLOCKED_THROW_TO) {
      AihcMVarWaiter *message = aihc_find_waiter(
          ((AihcThread *)(uintptr_t)object)->pending_head, thread);
      if (message == NULL) {
        aihc_fail("cancelled throwTo has no message");
      }
      wait = AIHC_WAIT_THROW_TO;
      value = message->value;
    } else {
      AihcMVar *mvar = (AihcMVar *)(uintptr_t)object;
      AihcMVarWaiter *putter = aihc_find_waiter(mvar->putters_head, thread);
      if (aihc_find_waiter(mvar->takers_head, thread) != NULL) {
        wait = AIHC_WAIT_MVAR_TAKE;
      } else if (aihc_find_waiter(mvar->readers_head, thread) != NULL) {
        wait = AIHC_WAIT_MVAR_READ;
      } else if (putter != NULL) {
        wait = AIHC_WAIT_MVAR_PUT;
        value = putter->value;
      } else {
        aihc_fail("cancelled MVar wait has no waiter");
      }
    }
    /* The waiter record of the wait no longer matches the thread. The top
       frame of the stack is the continuation of the wait: the wait noted
       it. */
    ++thread->wait_epoch;
    for (AihcStack *stack = capability->machine->stacks; stack != NULL;
         stack = stack->next) {
      if (stack->thread == thread) {
        continuation = stack->top;
        break;
      }
    }
    break;
  }
  case AIHC_BLOCKED_IO: {
    AihcIoRequest *request = (AihcIoRequest *)object;
    aihc_write_barrier(capability, (AihcValue *)request);
    continuation = request->continuation;
    request->thread = NULL;
    request->continuation = NULL;
    if (request->kind == AIHC_IO_TIMER) {
      /* The wait of a transaction that retries. A wait that no commit woke
         has a waiter, which goes first: after the cancel, the request can
         be garbage. Then the timer goes, and aihc_wait_io_again runs the
         transaction again. */
      if (request->mode == AIHC_STM_WAIT_TIMER) {
        aihc_stm_forget_waiter(capability->machine, request);
      }
      aihc_cancel_timer(capability, request);
    } else if (request->kind == AIHC_IO_TIMER) {
      /* The wait of a transaction in retry stops. The request leaves the
         list of waiters. Its deadline becomes zero, so the next poll that
         examines the requests removes it. No thread waits for the request,
         so a late removal does no harm. A search of the requests of the
         capability for each cancelled wait, or a poll that examines each
         request after each cancel, costs too much time when many threads
         sleep. */
      aihc_stm_forget_waiter(capability->machine, request);
      __atomic_store_n(&request->deadline, 0, __ATOMIC_SEQ_CST);
    }
    break;
  }
  default:
    aihc_fail("cancelled a thread that does not wait");
  }
  if (continuation == NULL) {
    aihc_fail("cancelled wait has no continuation");
  }
  aihc_thread_unblock(capability, thread);
  if (kind == AIHC_RESUME_EVAL) {
    aihc_suspend_eval(thread, object, continuation);
  } else {
    aihc_suspend_wait(thread, wait, object, value, continuation);
  }
}

/* Deliver the oldest message to a thread of this capability that does not
   run, when the thread takes it now. A waiting thread stops its wait and
   goes on the run queue. A thread on the run queue stays there. Either
   one raises the exception when the scheduler selects it. The caller holds
   the object lock. */
static void aihc_try_deliver_locked(AihcCapability *capability,
                                    AihcThread *thread) {
  if (thread->blocked_kind == AIHC_BLOCKED_FINISHED) {
    aihc_release_messages_locked(capability, thread);
    return;
  }
  if (thread->async_exception != NULL || thread->pending_head == NULL ||
      !aihc_async_deliverable(thread)) {
    return;
  }
  AihcValue *exception = aihc_take_message_locked(capability, thread);
  if (exception == NULL) {
    return;
  }
  aihc_write_barrier(capability, (AihcValue *)thread);
  thread->async_exception = exception;
  if (thread->blocked_kind != AIHC_BLOCKED_NONE) {
    aihc_cancel_wait_locked(capability, thread);
    aihc_enqueue_thread(capability, thread);
  }
}

/* Interrupt a capability: its running thread reaches the runtime at its
   next heap check. The flag comes first, so a refill that writes the heap
   limit after it sees the flag and stores zero again. */
static void aihc_interrupt_capability(AihcCapability *target) {
  __atomic_store_n(&target->interrupt, 1, __ATOMIC_SEQ_CST);
  __atomic_store_n(&target->heap_limit, (uint8_t *)NULL, __ATOMIC_SEQ_CST);
  if (__atomic_load_n(&target->idle, __ATOMIC_SEQ_CST)) {
    aihc_host_wake(target);
  }
}

/* Give a thread with messages to its capability. The caller holds the
   object lock. */
static void aihc_list_async_target_locked(AihcCapability *capability,
                                          AihcThread *thread) {
  AihcCapability *owner = capability->machine->capabilities[thread->capability];
  if (owner == capability) {
    aihc_try_deliver_locked(capability, thread);
    return;
  }
  if (!thread->async_listed) {
    thread->async_listed = 1;
    thread->async_next = owner->async_targets;
    owner->async_targets = thread;
  }
  aihc_interrupt_capability(owner);
}

void aihc_machine_tick(AihcMachine *machine) {
  for (uint64_t index = 0; index < machine->capability_count; ++index) {
    AihcCapability *capability = machine->capabilities[index];
    if (!__atomic_load_n(&capability->idle, __ATOMIC_SEQ_CST)) {
      __atomic_store_n(&capability->context_switch, 1, __ATOMIC_SEQ_CST);
      __atomic_store_n(&capability->heap_limit, (uint8_t *)NULL,
                       __ATOMIC_SEQ_CST);
    }
  }
}

/* Start the ticker if it does not run. A test driver that must see the same
   heap limits on each run builds the runtime without it. */
static void aihc_ticker_ensure(AihcMachine *machine) {
#ifndef AIHC_NO_TICKER
  if (!__atomic_exchange_n(&machine->ticker_started, 1, __ATOMIC_SEQ_CST)) {
    aihc_host_ticker_start(machine);
  }
#else
  (void)machine;
#endif
}

void aihc_heap_limit_rearm(AihcCapability *capability) {
  __atomic_thread_fence(__ATOMIC_SEQ_CST);
  if (__atomic_load_n(&capability->interrupt, __ATOMIC_SEQ_CST) ||
      __atomic_load_n(&capability->context_switch, __ATOMIC_SEQ_CST)) {
    __atomic_store_n(&capability->heap_limit, (uint8_t *)NULL,
                     __ATOMIC_SEQ_CST);
  }
}

/* Take the interrupt of the capability: deliver to the listed threads that
   do not run. The result says whether the running thread has a message
   that it takes now. */
static int aihc_take_interrupt(AihcCapability *capability,
                               AihcThread *current) {
  if (__atomic_exchange_n(&capability->interrupt, 0, __ATOMIC_SEQ_CST)) {
    aihc_object_lock(capability->machine);
    AihcThread *thread = capability->async_targets;
    capability->async_targets = NULL;
    while (thread != NULL) {
      AihcThread *next = thread->async_next;
      thread->async_next = NULL;
      thread->async_listed = 0;
      if (thread != current) {
        aihc_list_async_target_locked(capability, thread);
      }
      thread = next;
    }
    aihc_object_unlock(capability->machine);
  }
  return current != NULL && current->pending_head != NULL &&
         current->blocked_kind == AIHC_BLOCKED_NONE &&
         current->mask_state == AIHC_MASK_UNMASKED;
}

/* Deliver the oldest message to the running thread, whose resumption the
   arguments describe. The result is null when no message is left. */
static const AihcResume *aihc_deliver_current(AihcCapability *capability,
                                              AihcResumeKind kind,
                                              AihcValue *function,
                                              AihcValue *continuation,
                                              uint64_t count, AihcSlot value) {
  AihcThread *thread = capability->current_thread;
  aihc_object_lock(capability->machine);
  AihcValue *exception = aihc_take_message_locked(capability, thread);
  aihc_object_unlock(capability->machine);
  if (exception == NULL) {
    return NULL;
  }
  thread->resume_kind = kind;
  thread->resume_function = function;
  thread->resume_continuation = continuation;
  thread->resume_count = (uint8_t)count;
  thread->resume_value = value;
  aihc_write_barrier(capability, (AihcValue *)thread);
  thread->async_exception = exception;
  return aihc_raise_async(capability, thread);
}

/* Whether a delivery from the frame top can put the innermost evaluation
   back to its thunk. The work above top cannot continue later, so the
   thunk of the first update frame must start again from its code. That is
   not possible when this thread claimed the thunk: a collection can have
   deleted its free variables. Then the delivery waits for a place where
   the work can continue later, which freezes the thunk. A catch frame
   above every update frame ends the delivery first. */
static int aihc_innermost_thunk_restartable(AihcCapability *capability,
                                            AihcValue *top) {
  for (AihcValue *frame = top; frame != NULL;
       frame = (AihcValue *)(uintptr_t)aihc_value_fields_const(frame)[0]) {
    const AihcInfo *info = aihc_frame_info_table(frame);
    switch (info->frame_kind) {
    case AIHC_FRAME_CATCH:
    case AIHC_FRAME_STOP:
      return 1;
    case AIHC_FRAME_UPDATE:
      return !aihc_thunk_claimed_by_current(
          capability,
          (AihcValue *)(uintptr_t)aihc_value_fields_const(frame)[1]);
    default:
      break;
    }
  }
  return 1;
}

/* A failed heap check of the running thread, with the roots of the
   compiled code. The computation of the code cannot continue elsewhere, so
   the delivery starts at the top frame among the roots, and the innermost
   evaluation goes back to a thunk. */
const AihcResume *aihc_heap_collect(AihcCapability *capability, uint64_t words,
                                    uint64_t root_count, AihcSlot *roots,
                                    const AihcSrt *srt) {
  /* An interrupt or a tick waits for an evaluation, where the work can
     continue later, for some heap checks. */
  int waiting = __atomic_load_n(&capability->interrupt, __ATOMIC_RELAXED) ||
                __atomic_load_n(&capability->context_switch, __ATOMIC_RELAXED);
  int give_up = 0;
  if (waiting) {
    give_up = ++capability->safepoint_misses >= AIHC_SAFEPOINT_MISSES;
    if (give_up) {
      capability->safepoint_misses = 0;
      __atomic_store_n(&capability->context_switch, 0, __ATOMIC_SEQ_CST);
      /* The code here cannot stop and continue later, so the request for a
         switch is dropped. The ticker asks again after an interval, but it
         runs only after the first fork. A signal asks one time only, thus
         the ticker must run while a signal waits. See aihc_signal_waiting
         for the order of the two operations. */
      if (aihc_signal_waiting(capability)) {
        aihc_ticker_ensure(capability->machine);
      }
    }
  }
  if (give_up && __atomic_load_n(&capability->interrupt, __ATOMIC_RELAXED) &&
      aihc_take_interrupt(capability, capability->current_thread)) {
    AihcValue *top = aihc_top_live_frame(capability, root_count, roots);
    if (top != NULL && aihc_innermost_thunk_restartable(capability, top)) {
      const AihcResume *resume =
          aihc_deliver_current(capability, AIHC_RESUME_NONE, NULL, top, 0, 0);
      if (resume != NULL) {
        return resume;
      }
    } else {
      /* No root names a frame, or the innermost evaluation cannot start
         again. The next heap check, or a place where the work can continue
         later, tries again. */
      __atomic_store_n(&capability->interrupt, 1, __ATOMIC_SEQ_CST);
    }
  }
  aihc_spark_check(capability, root_count, roots, srt);
  aihc_busy_check(capability, root_count, roots, srt);
  aihc_gc_refill(capability, words, root_count, roots, srt);
  aihc_heap_limit_rearm(capability);
  return NULL;
}

static const AihcResume *aihc_replay_suspend(AihcCapability *capability,
                                             AihcValue *closure);

/* Whether a context switch of the running thread must go to the schedule,
   because the schedule has other work. A returned safe call waits for the
   capability in the schedule. A collection that found dead weak objects
   asks for the switch, and the schedule starts the finalizer thread. A
   signal also asks for it, and the schedule starts the handler thread.
   Without this test, a signal waited until a computation that never blocks
   came to its end. A callback cannot suspend, so its thread continues. */
static int aihc_switch_has_work(const AihcCapability *capability) {
  return capability->callback_frames == NULL &&
         (capability->run_queue_head != NULL ||
          __atomic_load_n(&capability->returner_count, __ATOMIC_SEQ_CST) != 0 ||
          aihc_weak_batch_waiting(capability) ||
          aihc_signal_waiting(capability));
}

/* Continue the stack in the next chunk when the frames that a function
   pushes do not fit in the current chunk. The function runs again from its
   entry, so its highest live frame takes the place of the forward frame that
   a push in compiled code gives as the parent.

   A function that takes its own frame reads the fields of that frame, and
   the parent of the frame is its continuation. Thus the frame is copied
   above the forward frame. That frame is the highest live frame, because the
   function pushed nothing yet. The compiler checks that it fits in one chunk
   with the frames that the function pushes. For each other function, the
   highest frame is the continuation, and the forward frame replaces it.

   A function that wants stack words always has such a frame in a root. Field
   zero of the frame that it pushes is its continuation, and the continuation
   is an argument or a field of the own frame, which is the first argument. */
static void aihc_replay_grow(AihcCapability *capability, uint64_t stack_words,
                             int own_frame, uint64_t root_count,
                             AihcSlot *roots) {
  if (stack_words == 0 ||
      capability->stack_next + stack_words * sizeof(AihcSlot) <=
          capability->stack_limit) {
    return;
  }
  AihcValue *top = aihc_top_live_frame(capability, root_count, roots);
  if (top == NULL) {
    aihc_fail("a stack growth without a continuation");
  }
  AihcValue *replacement;
  if (own_frame) {
    aihc_gc_frame_read(capability, top);
    uint64_t words = aihc_frame_words(top);
    AihcValue *parent = (AihcValue *)(uintptr_t)aihc_value_fields(top)[0];
    AihcValue *copy = aihc_stack_grow(capability, capability->stack_next,
                                      words + stack_words, parent);
    memcpy(copy, top, words * sizeof(AihcSlot));
    copy->header &= ~AIHC_FRAME_PROCESSED;
    aihc_value_fields(copy)[0] =
        (AihcSlot)(uintptr_t)copy - AIHC_STACK_CHUNK_FORWARD_BYTES;
    capability->stack_next = (uint8_t *)copy + words * sizeof(AihcSlot);
    replacement = copy;
  } else {
    uint8_t *next = (uint8_t *)aihc_stack_grow(
        capability, capability->stack_next, stack_words, top);
    capability->stack_next = next;
    replacement = (AihcValue *)(next - AIHC_STACK_CHUNK_FORWARD_BYTES);
  }
  for (uint64_t index = 0; index < root_count; ++index) {
    if (aihc_untag(roots[index]) == top) {
      roots[index] = (AihcSlot)(uintptr_t)replacement;
    }
  }
}

/* The failed heap check or stack check of a function that can run again from
   its entry. The first replay slot is the code of the function, and its
   arguments follow. The info table is the table of the replay closure of the
   function, which says which arguments are pointers. The high 15 bits of the
   words are the words of the frames that the function pushes. The bit below
   them says that the function takes its own frame.

   When a tick or an asynchronous exception waits for the thread, the state
   of the function goes into a replay closure, and the result is a
   resumption. Otherwise the call collects as aihc_heap_collect does, and the
   result is null. The helper then loads the arguments and the context, and
   it enters the function again. */
const AihcResume *aihc_heap_collect_replay(AihcCapability *capability,
                                           uint64_t packed_words,
                                           const AihcSrt *srt,
                                           const AihcInfo *info) {
  AihcSlot *slots = capability->replay_slots;
  uint64_t words = packed_words & ((UINT64_C(1) << 48) - 1);
  int own_frame = ((packed_words >> 48) & 1) != 0;
  uint64_t stack_words = packed_words >> 49;
  uint64_t argument_count = info->field_count - AIHC_REPLAY_FIRST_ARGUMENT;
  const uint8_t *is_pointer =
      info->field_is_pointer == NULL
          ? NULL
          : info->field_is_pointer + AIHC_REPLAY_FIRST_ARGUMENT;
  AihcSlot roots[AIHC_REPLAY_ARGUMENT_LIMIT];
  uint64_t root_count = 0;
  for (uint64_t index = 0; index < argument_count; ++index) {
    if (is_pointer != NULL && is_pointer[index]) {
      roots[root_count++] = slots[1 + index];
    }
  }
  uint64_t closure_words = 1 + (uint64_t)info->field_count;
  int suspend = 0;
  /* A failed stack check alone needs no collection. */
  int heap_fits = stack_words != 0 &&
                  capability->heap_next <= capability->heap_limit &&
                  words * (1 + AIHC_ERA_WORDS) * sizeof(AihcSlot) <=
                      (size_t)(capability->heap_limit - capability->heap_next);
  if (!heap_fits) {
    int wanted = 0;
    if (__atomic_load_n(&capability->interrupt, __ATOMIC_RELAXED) &&
        aihc_take_interrupt(capability, capability->current_thread)) {
      wanted = 1;
    }
    if (__atomic_load_n(&capability->context_switch, __ATOMIC_RELAXED)) {
      wanted = 1;
    }
    if (wanted && aihc_top_live_frame(capability, root_count, roots) != NULL) {
      capability->safepoint_misses = 0;
      aihc_gc_refill(capability, closure_words, root_count, roots, srt);
      suspend = 1;
    } else {
      /* No root names a frame. A later heap check takes the message. */
      if (wanted && capability->current_thread != NULL &&
          capability->current_thread->pending_head != NULL) {
        __atomic_store_n(&capability->interrupt, 1, __ATOMIC_SEQ_CST);
      }
      aihc_spark_check(capability, root_count, roots, srt);
      aihc_busy_check(capability, root_count, roots, srt);
      aihc_gc_refill(capability, words, root_count, roots, srt);
      if (wanted) {
        /* The function makes its reservation again from its entry. A zero
           heap limit makes that reservation fail again, and the thread then
           loops without end. Thus this reservation gets the limit of the
           nursery. The flags stay set, so the next refill sets the limit to
           zero again, and a later heap check takes the tick or the
           message. */
        aihc_heap_limit_open(capability);
      } else {
        aihc_heap_limit_rearm(capability);
      }
    }
  }
  if (!suspend) {
    aihc_replay_grow(capability, stack_words, own_frame, root_count, roots);
  }
  root_count = 0;
  for (uint64_t index = 0; index < argument_count; ++index) {
    if (is_pointer != NULL && is_pointer[index]) {
      slots[1 + index] = roots[root_count++];
    }
  }
  if (!suspend) {
    return NULL;
  }
  AihcValue *closure = aihc_gc_allocate(capability, closure_words);
  closure->header = aihc_make_header(info);
  closure->fields[0] = 0;
  closure->fields[1] = slots[0];
  closure->fields[AIHC_REPLAY_SRT_FIELD] = (AihcSlot)(uintptr_t)srt;
  memcpy(&closure->fields[AIHC_REPLAY_FIRST_ARGUMENT], slots + 1,
         argument_count * sizeof(AihcSlot));
  return aihc_replay_suspend(capability, closure);
}

void aihc_replay_restore(AihcCapability *capability, const AihcValue *closure,
                         AihcValue *continuation) {
  const AihcInfo *info = aihc_value_info_table(closure);
  uint64_t argument_count = info->field_count - AIHC_REPLAY_FIRST_ARGUMENT;
  capability->replay_slots[0] = closure->fields[1];
  memcpy(capability->replay_slots + 1,
         &closure->fields[AIHC_REPLAY_FIRST_ARGUMENT],
         argument_count * sizeof(AihcSlot));
  capability->replay_slots[1 + closure->fields[0]] =
      (AihcSlot)(uintptr_t)continuation;
}

/* The marker of a replay info table. Its counts are zero, so a walk of it
   reaches nothing. See aihc_object_srt. */
AihcSrt aihc_replay_srt;

/* The state of a function that its replay helper put into a closure: the
   fields hold the code, the static reference table, and the arguments. The
   highest live frame among the arguments is the continuation of the
   function. */
static const AihcResume *aihc_replay_suspend(AihcCapability *capability,
                                             AihcValue *closure) {
  const AihcInfo *info = aihc_value_info_table(closure);
  /* Only a pointer field can name the frame. */
  AihcSlot pointers[AIHC_REPLAY_ARGUMENT_LIMIT];
  uint64_t count = 0;
  for (uint64_t index = AIHC_REPLAY_FIRST_ARGUMENT; index < info->field_count;
       ++index) {
    if (info->field_is_pointer[index]) {
      pointers[count++] = closure->fields[index];
    }
  }
  AihcValue *continuation = aihc_top_live_frame(capability, count, pointers);
  if (continuation == NULL) {
    aihc_fail("replay closure without a continuation");
  }
  uint64_t position = 0;
  for (uint64_t index = AIHC_REPLAY_FIRST_ARGUMENT; index < info->field_count;
       ++index) {
    if (info->field_is_pointer[index] &&
        aihc_untag(closure->fields[index]) == continuation) {
      position = index - AIHC_REPLAY_FIRST_ARGUMENT;
      break;
    }
  }
  closure->fields[0] = position;
  /* The entry gives the argument its new continuation. The old pointer must
     not stay in the closure: the closure can outlive the frame, and the
     address can hold other frames later. */
  closure->fields[AIHC_REPLAY_FIRST_ARGUMENT + position] = 0;
  AihcThread *current = capability->current_thread;
  if (current->pending_head != NULL &&
      current->mask_state == AIHC_MASK_UNMASKED) {
    const AihcResume *resume = aihc_deliver_current(
        capability, AIHC_RESUME_APPLY, closure, continuation, 0, 0);
    if (resume != NULL) {
      return resume;
    }
  }
  if (__atomic_exchange_n(&capability->context_switch, 0, __ATOMIC_SEQ_CST)) {
    aihc_suspend_apply(current, closure, continuation);
    aihc_thread_pause(capability, continuation);
    capability->stack_next = NULL;
    (void)capability->machine->io_backend->poll(capability, 0);
    aihc_take_inbox(capability);
    if (aihc_switch_has_work(capability)) {
      aihc_enqueue_thread(capability, current);
      return aihc_schedule(capability);
    }
    return aihc_select_thread(capability, current);
  }
  return aihc_resume_apply(capability, closure, continuation);
}

/* The failed heap check of an evaluation: the roots are the value and the
   continuation. The evaluation can continue later, so the delivery freezes
   it whole. */
const AihcResume *aihc_eval_collect(AihcCapability *capability, uint64_t words,
                                    AihcSlot *roots) {
  AihcValue *value = (AihcValue *)(uintptr_t)roots[0];
  AihcValue *continuation = (AihcValue *)(uintptr_t)roots[1];
  if (__atomic_load_n(&capability->interrupt, __ATOMIC_RELAXED) &&
      aihc_take_interrupt(capability, capability->current_thread)) {
    const AihcResume *resume = aihc_deliver_current(
        capability, AIHC_RESUME_EVAL, value, continuation, 0, 0);
    if (resume != NULL) {
      return resume;
    }
  }
  capability->safepoint_misses = 0;
  /* A tick asks for a context switch. The evaluation can continue later, so
     the thread goes to the end of the run queue, as with yield#. The poll
     comes first: a thread whose timer or IO completed then runs before
     this thread. */
  if (__atomic_exchange_n(&capability->context_switch, 0, __ATOMIC_SEQ_CST)) {
    AihcThread *current = capability->current_thread;
    aihc_suspend_eval(current, value, continuation);
    aihc_thread_pause(capability, continuation);
    capability->stack_next = NULL;
    (void)capability->machine->io_backend->poll(capability, 0);
    aihc_take_inbox(capability);
    if (aihc_switch_has_work(capability)) {
      aihc_enqueue_thread(capability, current);
      return aihc_schedule(capability);
    }
    return aihc_select_thread(capability, current);
  }
  aihc_spark_forget(capability, value);
  return aihc_heap_collect(capability, words, 2, roots, NULL);
}

/* The scheduler selects a thread. An exception that a delivery gave it is
   raised now. */
static const AihcResume *aihc_select_or_raise(AihcCapability *capability,
                                              AihcThread *thread) {
  if (thread->async_exception != NULL) {
    capability->current_thread = thread;
    return aihc_raise_async(capability, thread);
  }
  return aihc_select_thread(capability, thread);
}

/* Masking */

static uint64_t aihc_mask_state_at_least(uint64_t state, uint64_t floor) {
  if (state == AIHC_MASK_UNINTERRUPTIBLE || floor == AIHC_MASK_UNMASKED) {
    return state;
  }
  if (floor == AIHC_MASK_UNINTERRUPTIBLE) {
    return floor;
  }
  return state == AIHC_MASK_UNMASKED ? floor : state;
}

static const AihcResume *aihc_set_mask(AihcCapability *capability,
                                       AihcValue *action,
                                       AihcValue *continuation,
                                       uint64_t state) {
  AihcThread *thread = capability->current_thread;
  uint64_t previous = thread->mask_state;
  if (previous != state) {
    continuation = aihc_push_restore_mask(capability, continuation, previous);
    thread->mask_state = (uint8_t)(state);
  }
  if (state == AIHC_MASK_UNMASKED && thread->pending_head != NULL) {
    const AihcResume *resume = aihc_deliver_current(
        capability, AIHC_RESUME_APPLY, action, continuation, 0, 0);
    if (resume != NULL) {
      return resume;
    }
  }
  return aihc_resume_apply(capability, action, continuation);
}

const AihcResume *aihc_mask_async_exceptions(AihcCapability *capability,
                                             AihcValue *action,
                                             AihcValue *continuation) {
  return aihc_set_mask(capability, action, continuation,
                       AIHC_MASK_INTERRUPTIBLE);
}

const AihcResume *aihc_mask_uninterruptible(AihcCapability *capability,
                                            AihcValue *action,
                                            AihcValue *continuation) {
  return aihc_set_mask(capability, action, continuation,
                       AIHC_MASK_UNINTERRUPTIBLE);
}

const AihcResume *aihc_unmask_async_exceptions(AihcCapability *capability,
                                               AihcValue *action,
                                               AihcValue *continuation) {
  return aihc_set_mask(capability, action, continuation, AIHC_MASK_UNMASKED);
}

int64_t aihc_get_masking_state(AihcCapability *capability) {
  return (int64_t)capability->current_thread->mask_state;
}

/* The entry of a restore-mask frame: the action returned a value. */
const AihcResume *aihc_restore_mask(AihcCapability *capability,
                                    AihcValue *frame, AihcSlot value) {
  AihcThread *thread = capability->current_thread;
  AihcValue *parent = (AihcValue *)(uintptr_t)frame->fields[0];
  thread->mask_state = (uint8_t)(frame->fields[1]);
  if (thread->mask_state == AIHC_MASK_UNMASKED &&
      thread->pending_head != NULL) {
    const AihcResume *resume = aihc_deliver_current(
        capability, AIHC_RESUME_CONTINUE, parent, NULL, 1, value);
    if (resume != NULL) {
      return resume;
    }
  }
  return aihc_resume_current_value(capability, parent, value);
}

/* throwTo */

const AihcResume *aihc_throw_to(AihcCapability *capability, AihcThread *target,
                                AihcValue *exception, AihcValue *continuation) {
  AihcThread *current = capability->current_thread;
  if (target == NULL) {
    aihc_fail("throwTo received a null thread");
  }
  if (target == current) {
    /* The exception is raised at once, also when the thread is masked. */
    aihc_suspend_continue(current, continuation, 0, 0);
    aihc_write_barrier(capability, (AihcValue *)current);
    current->async_exception = exception;
    return aihc_raise_async(capability, current);
  }
  /* The message goes into the queue of a global thread record, so the
     exception is promoted first. The promotion can collect. */
  exception = (AihcValue *)(uintptr_t)aihc_escape_in_operation(
      capability, (const AihcValue *)target, (AihcSlot)(uintptr_t)exception,
      continuation);
  AihcMVarWaiter *message = (AihcMVarWaiter *)aihc_record_allocate(
      capability, (const AihcValue *)target,
      aihc_record_words(sizeof(*message)));
  message->header = (AihcSlot)(uintptr_t)&aihc_mvar_waiter_info;
  message->thread = current;
  message->continuation = continuation;
  message->value = (AihcSlot)(uintptr_t)exception;
  message->next = NULL;
  message->epoch = current->wait_epoch;
  aihc_write_barrier(capability, (AihcValue *)message);
  aihc_stack_note_top(continuation);
  aihc_thread_pause(capability, continuation);
  AihcMachine *machine = capability->machine;
  aihc_object_lock(machine);
  if (target->blocked_kind == AIHC_BLOCKED_FINISHED) {
    /* The message is not queued, but it can stay in the remembered set.
       The frame is popped later and other frames can then use its address,
       so the message must not name the frame. */
    aihc_write_barrier(capability, (AihcValue *)message);
    message->thread = NULL;
    message->continuation = NULL;
    aihc_object_unlock(machine);
    return aihc_resume_current(capability, continuation);
  }
  aihc_write_barrier(capability, (AihcValue *)target);
  if (target->pending_tail == NULL) {
    target->pending_head = message;
  } else {
    aihc_write_barrier(capability, (AihcValue *)target->pending_tail);
    target->pending_tail->next = message;
  }
  target->pending_tail = message;
  aihc_thread_block(capability, current, AIHC_BLOCKED_THROW_TO,
                    (AihcValue *)target);
  aihc_list_async_target_locked(capability, target);
  aihc_object_unlock(machine);
  return aihc_schedule(capability);
}

/* Do an IO wait again that an asynchronous exception cancelled. The
   continuation reads the result from the request. The cancel removed the
   wait of a transaction that retries, and the transaction runs again:
   this is always correct, because a transaction that must still wait
   retries again. Another request stays in the list of the capability that
   made it, and it can complete without a thread. When it is complete, the
   evaluation continues. Otherwise the thread waits for it again on that
   capability. On another capability the thread lets the other threads run
   and tries again, because only the capability of the request completes
   it. */
static const AihcResume *aihc_wait_io_again(AihcCapability *capability,
                                            AihcIoRequest *request,
                                            AihcValue *continuation) {
  AihcThread *current = capability->current_thread;
  if (request->kind == AIHC_IO_TIMER) {
    request->state = AIHC_IO_COMPLETED;
    request->result = 1;
    return aihc_resume_current(capability, continuation);
  }
  if (request->state == AIHC_IO_COMPLETED) {
    return aihc_resume_current(capability, continuation);
  }
  if (request->state != AIHC_IO_PENDING) {
    aihc_fail("a cancelled IO wait has an invalid request");
  }
  if (request->capability != capability) {
    aihc_suspend_wait(current, AIHC_WAIT_IO, (AihcValue *)request, 0,
                      continuation);
    aihc_thread_pause(capability, continuation);
    aihc_enqueue_thread(capability, current);
    return aihc_schedule(capability);
  }
  aihc_write_barrier(capability, (AihcValue *)request);
  request->thread = current;
  request->continuation = continuation;
  aihc_stack_note_top(continuation);
  aihc_thread_pause(capability, continuation);
  aihc_object_lock(capability->machine);
  aihc_thread_block(capability, current, AIHC_BLOCKED_IO, (AihcValue *)request);
  aihc_object_unlock(capability->machine);
  return aihc_schedule(capability);
}

/* Do a wait again that an asynchronous exception cancelled. See
   AIHC_RESUME_WAIT and aihc_cancel_wait_locked. */
const AihcResume *aihc_wait_again(AihcCapability *capability, AihcValue *object,
                                  AihcValue *continuation, AihcSlot value,
                                  uint64_t wait) {
  switch (wait) {
  case AIHC_WAIT_MVAR_TAKE:
    return aihc_mvar_take(capability, object, continuation);
  case AIHC_WAIT_MVAR_READ:
    return aihc_mvar_read(capability, object, continuation);
  case AIHC_WAIT_MVAR_PUT:
    return aihc_mvar_put(capability, object, value, continuation);
  case AIHC_WAIT_THROW_TO:
    return aihc_throw_to(capability, (AihcThread *)(uintptr_t)object,
                         (AihcValue *)(uintptr_t)value, continuation);
  case AIHC_WAIT_IO:
    return aihc_wait_io_again(capability, (AihcIoRequest *)(uintptr_t)object,
                              continuation);
  default:
    aihc_fail("invalid cancelled wait");
  }
}

/* Freezing */

/* The packed kind, count, and masking state of an AP_STACK thunk. */
static uint64_t aihc_ap_stack_meta(AihcResumeKind kind, uint64_t count,
                                   uint64_t mask) {
  return kind | (count << 8) | (mask << 16);
}

/* Copy a stack frame to the heap. The copy is an ordinary object, so it has
   the info table in its header, and it has a null parent. A mark of a pause
   stays with the frame: the copy goes on top of another stack when it resumes,
   and the frames below it there can have no mark. The caller reserved the
   words. */
static AihcValue *aihc_frame_copy_to_heap(AihcCapability *capability,
                                          const AihcValue *frame) {
  uint64_t words = aihc_frame_words(frame);
  AihcValue *copy = aihc_gc_allocate(capability, words);
  memcpy(copy, frame, words * sizeof(AihcSlot));
  copy->header = (AihcSlot)(uintptr_t)aihc_frame_info_table(frame);
  aihc_value_fields(copy)[0] = 0;
  return copy;
}

/* Push a heap copy of a frame. The parent of the new frame is the given
   continuation. The push does not collect, so the heap copies stay where they
   are. */
static AihcValue *aihc_frame_copy_to_stack(AihcCapability *capability,
                                           const AihcValue *source,
                                           AihcValue *continuation) {
  const AihcInfo *info = aihc_value_info_table(source);
  uint64_t words = aihc_object_words(info);
  AihcValue *frame = aihc_stack_push(capability, words, &continuation);
  memcpy(frame, source, words * sizeof(AihcSlot));
  frame->header = aihc_frame_word(info);
  aihc_value_fields(frame)[0] = (AihcSlot)(uintptr_t)continuation;
  return frame;
}

/* Copy the frames from top up to the update frame into a new AP_STACK
   thunk. The caller reserved the words. Each copy links to the copy below
   it, and the lowest copy has a null parent. The forward frames of chunk
   boundaries belong to the stack and are left out, as in control0#. */
static AihcValue *aihc_build_ap_stack(AihcCapability *capability,
                                      AihcValue *top, AihcValue *update,
                                      AihcResumeKind kind, AihcValue *function,
                                      AihcSlot value, uint64_t count,
                                      uint64_t mask) {
  AihcValue *ap = aihc_gc_allocate(capability, AIHC_AP_STACK_WORDS);
  ap->header = aihc_make_header(&aihc_lir_ap_stack_info);
  ap->fields[0] = 0;
  ap->fields[1] = 0;
  ap->fields[2] = (AihcSlot)(uintptr_t)function;
  ap->fields[3] = aihc_resume_value_is_pointer(kind, count) ? value : 0;
  ap->fields[4] = aihc_ap_stack_meta(kind, count, mask);
  AihcValue *previous = NULL;
  for (AihcValue *frame = top; frame != update;
       frame = (AihcValue *)(uintptr_t)aihc_value_fields_const(frame)[0]) {
    if (aihc_frame_info_table(frame) == &aihc_lir_chunk_forward_info) {
      continue;
    }
    AihcValue *copy = aihc_frame_copy_to_heap(capability, frame);
    if (previous == NULL) {
      ap->fields[1] = (AihcSlot)(uintptr_t)copy;
    } else {
      aihc_value_fields(previous)[0] = (AihcSlot)(uintptr_t)copy;
    }
    previous = copy;
  }
  return ap;
}

static uint64_t aihc_segment_words(AihcValue *top, AihcValue *update) {
  uint64_t words = AIHC_AP_STACK_WORDS;
  for (AihcValue *frame = top; frame != update;
       frame = (AihcValue *)(uintptr_t)aihc_value_fields_const(frame)[0]) {
    if (aihc_frame_info_table(frame) != &aihc_lir_chunk_forward_info) {
      words += aihc_frame_words(frame);
    }
  }
  return words;
}

/* Raise the asynchronous exception of the thread, which is the current
   thread of the capability. The resumption of the thread describes the top
   of its stack. */
static const AihcResume *aihc_raise_async(AihcCapability *capability,
                                          AihcThread *thread) {
  AihcResumeKind kind = thread->resume_kind;
  AihcValue *function = thread->resume_function;
  AihcValue *top = thread->resume_continuation;
  uint64_t count = thread->resume_count;
  AihcSlot value = thread->resume_value;
  if (kind == AIHC_RESUME_CONTINUE) {
    top = function;
    function = NULL;
  }
  /* A pending synchronous raise is dropped: the asynchronous exception
     unwinds the same frames. */
  int resumable = kind == AIHC_RESUME_APPLY || kind == AIHC_RESUME_CONTINUE ||
                  kind == AIHC_RESUME_EVAL || kind == AIHC_RESUME_WAIT;
  if (kind != AIHC_RESUME_APPLY && kind != AIHC_RESUME_CONTINUE &&
      kind != AIHC_RESUME_WAIT) {
    count = 0;
    value = 0;
  }
  thread->resume_kind = AIHC_RESUME_NONE;
  thread->resume_function = NULL;
  thread->resume_continuation = NULL;
  thread->resume_count = 0;
  thread->resume_value = 0;
  if (top == NULL) {
    aihc_fail("asynchronous exception without a continuation");
  }
  /* The frames of the thread do not move. The values of the resumption
     can, so they are roots of each collection. The collection scans the
     running stack only from a frame that a root names, and compiled code
     gives no root here. Thus the top frame that stays is a root too, and
     the collection scans it and the frames below it. The value is the last
     root, because it is a root only when it is a pointer. */
  AihcSlot roots[3] = {(AihcSlot)(uintptr_t)function, 0, value};
  uint64_t mask = thread->mask_state;
  AihcValue *segment = top;
  AihcValue *frame = top;
  for (;;) {
    if (frame == NULL ||
        aihc_frame_info_table(frame)->object_kind != AIHC_OBJECT_CLOSURE) {
      aihc_fail("exception chain contains a non-continuation value");
    }
    aihc_gc_frame_read(capability, frame);
    const AihcInfo *info = aihc_frame_info_table(frame);
    AihcValue *parent =
        (AihcValue *)(uintptr_t)aihc_value_fields_const(frame)[0];
    if (info->frame_kind == AIHC_FRAME_CATCH ||
        info->frame_kind == AIHC_FRAME_STOP) {
      break;
    }
    if (info->frame_kind == AIHC_FRAME_RESTORE_MASK) {
      /* The unwind passes the frame, so its state holds for the handler.
         A frozen copy sets it again when the work continues. */
      thread->mask_state = (uint8_t)(aihc_value_fields_const(frame)[1]);
    }
    if (info->frame_kind != AIHC_FRAME_UPDATE) {
      frame = parent;
      continue;
    }
    AihcValue *frozen =
        (AihcValue *)(uintptr_t)aihc_value_fields_const(frame)[1];
    /* With several capabilities, a global thunk would make the AP_STACK
       thunk and everything its frames name global. The work that continues
       later then updates global thunks with local values, and each update
       is an escape. That costs more than the work again, so a global thunk
       goes back to its code. A thunk that this thread claimed cannot go
       back to its code, because a collection can have deleted its free
       variables. It always freezes. When the thread was about to raise a
       synchronous exception, the frozen work raises it again. */
    int claimed = aihc_thunk_claimed_by_current(capability, frozen);
    if ((resumable && (claimed || capability->machine->capability_count == 1 ||
                       aihc_value_is_young(capability->machine, frozen))) ||
        (claimed && kind == AIHC_RESUME_RAISE)) {
      roots[1] = (AihcSlot)(uintptr_t)segment;
      aihc_gc_refill(capability, aihc_segment_words(segment, frame),
                     aihc_resume_value_is_pointer(kind, count) ? 3 : 2, roots,
                     NULL);
      AihcValue *ap = aihc_build_ap_stack(capability, segment, frame, kind,
                                          (AihcValue *)(uintptr_t)roots[0],
                                          roots[2], count, mask);
      for (;;) {
        AihcValue *thunk =
            (AihcValue *)(uintptr_t)aihc_value_fields_const(frame)[1];
        if (aihc_update_blackhole_mode(capability, thunk, ap, AIHC_WAKE_EVAL,
                                       NULL) != NULL) {
          break;
        }
        /* The copies of the frames above the update frame are in the
           AP_STACK thunk now. The update frame and the frames below it stay
           on the stack. */
        AihcSlot escape_roots[2] = {(AihcSlot)(uintptr_t)ap,
                                    (AihcSlot)(uintptr_t)frame};
        aihc_escape_collect(capability, 2, escape_roots, NULL);
        ap = (AihcValue *)(uintptr_t)escape_roots[0];
      }
    } else if (claimed) {
      aihc_fail("asynchronous exception cannot freeze a claimed thunk");
    }
    /* Otherwise the work above the frame cannot continue, and the thunk
       goes back to its code. No pause of this thread claimed it, so the
       entry wrote nothing into it, and its free variables are intact. */
    /* The evaluation below continues with the value of this thunk. */
    kind = AIHC_RESUME_EVAL;
    roots[0] = aihc_value_fields_const(frame)[1];
    roots[2] = 0;
    count = 0;
    resumable = 1;
    mask = thread->mask_state;
    segment = parent;
    frame = parent;
  }
  AihcValue *exception = thread->async_exception;
  aihc_write_barrier(capability, (AihcValue *)thread);
  thread->async_exception = NULL;
  if (thread->transaction != NULL) {
    thread->stm_retry_token = AIHC_STM_INTERRUPTED;
  }
  return aihc_raise(capability, exception, segment);
}

/* The entry of an AP_STACK thunk: push copies of the frozen frames above
   the continuation of the evaluation, and continue the frozen work. */
const AihcResume *aihc_ap_stack_enter(AihcCapability *capability, AihcValue *ap,
                                      AihcValue *continuation) {
  AihcThread *thread = capability->current_thread;
  if (thread == NULL) {
    aihc_fail("AP_STACK thunk entered without a running thread");
  }
  /* The evaluation claims the thunk at once and drops its payload, as GHC
     does with an AP_STACK under evaluation. Otherwise the copies of the
     frames keep what they named alive while the work runs: a list that
     the work consumes, for example. Another evaluation of the thunk waits
     for this one, so it does not read the cleared fields. The claim leaves
     a thunk that another capability claims now, and field zero names no owner
     until that claim ends. */
  aihc_thunk_claim(ap, thread);
  (void)aihc_thunk_settled_header(ap);
  AihcBlackholeQueue *queue = NULL;
  if (aihc_thunk_owner(ap, &queue) != thread) {
    aihc_suspend_eval(thread, ap, continuation);
    return aihc_select_thread(capability, thread);
  }
  uint64_t meta = ap->fields[4];
  AihcResumeKind kind = meta & 0xff;
  uint64_t count = (meta >> 8) & 0xff;
  uint64_t mask = meta >> 16;
  AihcValue *top = (AihcValue *)(uintptr_t)ap->fields[1];
  AihcValue *function = (AihcValue *)(uintptr_t)ap->fields[2];
  AihcSlot value = ap->fields[3];
  aihc_write_barrier(capability, ap);
  ap->fields[1] = 0;
  ap->fields[2] = 0;
  ap->fields[3] = 0;
  aihc_stack_resume_after(capability, continuation);
  /* An evaluation that pushes no update frame leaves the update to the thunk.
     See selfUpdatingThunkArity in the Lir lowering. */
  if (aihc_frame_info_table(continuation)->frame_kind != AIHC_FRAME_UPDATE ||
      continuation->fields[1] != (AihcSlot)(uintptr_t)ap) {
    AihcValue *parent = continuation;
    AihcValue *frame = aihc_stack_push(
        capability, 3, &parent); /* the header, the parent, and the thunk */
    frame->header = aihc_frame_word(&aihc_lir_cps_update_info);
    frame->fields[0] = (AihcSlot)(uintptr_t)parent;
    frame->fields[1] = (AihcSlot)(uintptr_t)ap;
    continuation = frame;
  }
  /* The frozen work ran with its own masking state. A restore-mask frame
     gives the state of this thread back when the work returns. */
  if (thread->mask_state != mask) {
    continuation =
        aihc_push_restore_mask(capability, continuation, thread->mask_state);
    thread->mask_state = (uint8_t)(mask);
  }
  /* The copies are linked from the top down, and a push must go from the
     bottom up. */
  uint64_t index = 0;
  uint64_t capacity = 0;
  AihcValue **frames = NULL;
  for (AihcValue *frame = top; frame != NULL;
       frame = (AihcValue *)(uintptr_t)aihc_value_fields_const(frame)[0]) {
    if (index == capacity) {
      capacity = capacity == 0 ? 16 : capacity * 2;
      AihcValue **grown = realloc(frames, capacity * sizeof(*frames));
      if (grown == NULL) {
        aihc_fail("out of memory");
      }
      frames = grown;
    }
    frames[index++] = frame;
  }
  AihcValue *resumed = continuation;
  while (index != 0) {
    resumed = aihc_frame_copy_to_stack(capability, frames[--index], resumed);
  }
  free(frames);
  switch (kind) {
  case AIHC_RESUME_CONTINUE:
    aihc_suspend_continue(thread, resumed, count, value);
    break;
  case AIHC_RESUME_APPLY:
    aihc_suspend_apply(thread, function, resumed);
    thread->resume_count = (uint8_t)count;
    thread->resume_value = value;
    break;
  case AIHC_RESUME_EVAL:
    aihc_suspend_eval(thread, function, resumed);
    break;
  case AIHC_RESUME_RAISE:
    aihc_suspend_raise(thread, function, resumed);
    break;
  case AIHC_RESUME_WAIT:
    aihc_suspend_wait(thread, (AihcWaitKind)count, function, value, resumed);
    break;
  default:
    aihc_fail("AP_STACK thunk has an invalid resumption");
  }
  return aihc_select_thread(capability, thread);
}

/* A synchronous exception unwinds the update frame of a thunk that this
   thread claimed. A collection can have deleted the free variables of the
   thunk, so the thunk cannot go back to its code. As in GHC, the thunk is
   updated with a thunk that raises the exception again: an AP_STACK thunk
   with no frames. The waiters evaluate the thunk, and they get the
   exception. The exception is a root of each collection. The frames of the
   thread do not move, but a collection scans the running stack only from a
   frame that a root names. Compiled code gives no root at a raise, so the
   update frame is a root too. Then the collection scans this frame and the
   frames below it, and it updates what they name. It does not scan the
   frames above, which the unwind passed. Returns the exception, which can
   have moved. */
static AihcValue *aihc_update_with_raise(AihcCapability *capability,
                                         AihcValue *frame,
                                         AihcValue *exception) {
  AihcSlot roots[3] = {(AihcSlot)(uintptr_t)exception,
                       (AihcSlot)(uintptr_t)frame, 0};
  aihc_gc_ensure(capability, AIHC_AP_STACK_WORDS, 2, roots, NULL);
  exception = (AihcValue *)(uintptr_t)roots[0];
  AihcValue *ap = aihc_build_ap_stack(capability, frame, frame,
                                      AIHC_RESUME_RAISE, exception, 0, 0,
                                      capability->current_thread->mask_state);
  for (;;) {
    AihcValue *thunk =
        (AihcValue *)(uintptr_t)aihc_value_fields_const(frame)[1];
    /* An escape promotes the AP_STACK thunk and the exception that it
       names. The raise continues with the promoted exception. */
    if (aihc_update_blackhole_mode(capability, thunk, ap, AIHC_WAKE_RAISE,
                                   &exception) != NULL) {
      return exception;
    }
    roots[0] = (AihcSlot)(uintptr_t)ap;
    roots[1] = (AihcSlot)(uintptr_t)exception;
    roots[2] = (AihcSlot)(uintptr_t)frame;
    aihc_escape_collect(capability, 3, roots, NULL);
    ap = (AihcValue *)(uintptr_t)roots[0];
    exception = (AihcValue *)(uintptr_t)roots[1];
  }
}

const AihcResume *aihc_raise(AihcCapability *capability, AihcValue *exception,
                             AihcValue *continuation) {
  if (exception == NULL) {
    aihc_fail("attempted to raise a null exception");
  }
  for (;;) {
    if (continuation == NULL ||
        aihc_frame_info_table(continuation)->object_kind !=
            AIHC_OBJECT_CLOSURE) {
      aihc_fail("exception chain contains a non-continuation value");
    }
    /* The walk pops the frame, so the marking of an active gen2 cycle
       scans it first. */
    aihc_gc_frame_read(capability, continuation);
    const AihcInfo *info = aihc_frame_info_table(continuation);
    const AihcSlot *fields = aihc_value_fields_const(continuation);
    switch (info->frame_kind) {
    case AIHC_FRAME_FORWARD:
    case AIHC_FRAME_NORMAL:
      if (info->field_count < 1) {
        aihc_fail("normal continuation has no parent");
      }
      continuation = (AihcValue *)(uintptr_t)fields[0];
      break;
    case AIHC_FRAME_CATCH: {
      if (info->field_count < 2) {
        aihc_fail("catch continuation has an invalid layout");
      }
      AihcValue *handler = (AihcValue *)(uintptr_t)fields[1];
      AihcValue *parent = (AihcValue *)(uintptr_t)fields[0];
      /* The handler runs masked. An unmasked thread gets a restore-mask
         frame above the parent, which unmasks it again when the handler
         returns. The pushes do not collect. */
      AihcThread *thread = capability->current_thread;
      uint64_t masked =
          aihc_mask_state_at_least(thread->mask_state, AIHC_MASK_INTERRUPTIBLE);
      if (masked != thread->mask_state) {
        aihc_stack_resume_after(capability, parent);
        parent = aihc_push_restore_mask(capability, parent, thread->mask_state);
        thread->mask_state = (uint8_t)(masked);
      }
      AihcResume *resume = &capability->selected_resume;
      resume->kind = AIHC_RESUME_APPLY;
      resume->function = handler;
      resume->continuation = parent;
      resume->value = (AihcSlot)(uintptr_t)exception;
      resume->count = 1;
      return resume;
    }
    case AIHC_FRAME_UPDATE:
      if (info->field_count < 2) {
        aihc_fail("update continuation has an invalid layout");
      }
      /* A thunk that no pause of this thread claimed goes back to its code
         as it is: the entry wrote nothing into it, and its free variables
         are intact. A thunk that another thread claimed or that another
         evaluation finished stays as it is. */
      if (aihc_thunk_claimed_by_current(capability,
                                        (AihcValue *)(uintptr_t)fields[1])) {
        exception = aihc_update_with_raise(capability, continuation, exception);
      }
      continuation = (AihcValue *)(uintptr_t)fields[0];
      break;
    case AIHC_FRAME_PROMPT:
      /* An exception passes through a prompt as GHC's does: the prompt
         delimits control0#, not raise#. */
      if (info->field_count < 2) {
        aihc_fail("prompt continuation has an invalid layout");
      }
      continuation = (AihcValue *)(uintptr_t)fields[0];
      break;
    case AIHC_FRAME_STOP:
      /* As in GHC, an exception that no handler catches ends only a forked
         thread. The handler of forkIO is not there when the exception
         comes before the thread starts. */
      if (info == capability->machine->thread_done_info) {
        aihc_stack_resume_after(capability, continuation);
        return aihc_thread_done(capability);
      }
      aihc_fail("uncaught Haskell exception");
    case AIHC_FRAME_RESTORE_MASK:
      /* The unwind passes the frame, so the state it saved holds again. */
      if (info->field_count < 2) {
        aihc_fail("restore-mask continuation has an invalid layout");
      }
      capability->current_thread->mask_state = (uint8_t)(fields[1]);
      continuation = (AihcValue *)(uintptr_t)fields[0];
      break;
    default:
      aihc_fail("exception chain contains a non-frame closure");
    }
  }
}

/* What control0# hands its function: the topmost captured frame. The
   frames between the top and the prompt are the continuation. They are on
   the stack, and the stack reuses their bytes when the prompt returns, so
   the capture copies them to the managed heap. The copies keep their info
   tables and captures. Each copy links to the copy below it, and the lowest
   copy has a null parent. A resume never writes the copies, so it can
   resume the same record any number of times. */
static const uint8_t aihc_continuation_field_is_pointer[] = {1};
static const AihcInfo aihc_continuation_info = {
    .field_count = 1,
    .field_is_pointer = aihc_continuation_field_is_pointer,
    .frame_kind = AIHC_FRAME_NONE,
    .object_kind = AIHC_OBJECT_NODE,
    .constructor_index = AIHC_INFO_NO_CONSTRUCTOR_INDEX,
};

/* The parent of a frame in a chain that control0# or a resume walks. Both
   walks stop at a prompt frame, so the frames they cross are the ones an
   exception would cross too, minus the ones a capture must refuse: an update
   frame, because the thunk it belongs to is not reentrant and the frame
   marks the start of another state thread, and a stop frame, because the
   chain has ended without a prompt. */
static AihcValue *aihc_captured_frame_parent(AihcValue *frame, int capturing) {
  if (frame == NULL ||
      aihc_frame_info_table(frame)->object_kind != AIHC_OBJECT_CLOSURE) {
    aihc_fail("continuation chain contains a non-continuation value");
  }
  const AihcInfo *info = aihc_frame_info_table(frame);
  switch (info->frame_kind) {
  case AIHC_FRAME_FORWARD:
  case AIHC_FRAME_NORMAL:
  case AIHC_FRAME_CATCH:
  case AIHC_FRAME_PROMPT:
    if (info->field_count < 1) {
      aihc_fail("continuation frame has no parent");
    }
    return (AihcValue *)(uintptr_t)aihc_value_fields_const(frame)[0];
  case AIHC_FRAME_UPDATE:
    aihc_fail(capturing ? "control0# cannot capture a continuation that "
                          "contains a thunk under evaluation"
                        : "captured continuation contains an update frame");
  case AIHC_FRAME_STOP:
    aihc_fail(capturing ? "control0# found no prompt frame with its tag"
                        : "captured continuation reached a stop frame");
  case AIHC_FRAME_RESTORE_MASK:
    if (info->field_count < 1) {
      aihc_fail("continuation frame has no parent");
    }
    return (AihcValue *)(uintptr_t)aihc_value_fields_const(frame)[0];
  default:
    aihc_fail("continuation chain contains a non-frame closure");
  }
}

static int aihc_is_prompt_frame(const AihcValue *frame, const AihcValue *tag) {
  const AihcInfo *info = aihc_frame_info_table(frame);
  return info->frame_kind == AIHC_FRAME_PROMPT && info->field_count >= 2 &&
         (const AihcValue *)(uintptr_t)aihc_value_fields_const(frame)[1] == tag;
}

const AihcResume *aihc_control0(AihcCapability *capability, AihcValue *tag,
                                AihcValue *function, AihcValue *continuation) {
  if (tag == NULL) {
    aihc_fail("control0# received a null prompt tag");
  }
  uint64_t words = 1 + aihc_continuation_info.field_count;
  AihcValue *prompt = continuation;
  while (!aihc_is_prompt_frame(prompt, tag)) {
    /* The capture copies the frame and pops it, so the marking of an
       active gen2 cycle scans it first. */
    aihc_gc_frame_read(capability, prompt);
    words += aihc_frame_words(prompt);
    prompt = aihc_captured_frame_parent(prompt, 1);
  }
  aihc_gc_frame_read(capability, prompt);

  /* Compiled code transfers to the resumption straight after this call, so
     the calling function's static references are dead here. Frames do not
     move. The continuation is a root so that the collector scans the frames
     before this call copies them. */
  AihcSlot roots[2] = {(AihcSlot)(uintptr_t)function,
                       (AihcSlot)(uintptr_t)continuation};
  aihc_gc_refill(capability, words, 2, roots, NULL);
  function = (AihcValue *)(uintptr_t)roots[0];

  AihcValue *captured = aihc_place_node(capability, &aihc_continuation_info,
                                        1 + aihc_continuation_info.field_count);
  aihc_value_fields(captured)[0] = 0;
  AihcValue *previous = NULL;
  for (AihcValue *frame = continuation; frame != prompt;
       frame = aihc_captured_frame_parent(frame, 1)) {
    /* The forward frame of a chunk boundary belongs to the stack, not to
       the computation: the pushes of a resume make their own. */
    if (aihc_frame_info_table(frame) == &aihc_lir_chunk_forward_info) {
      continue;
    }
    AihcValue *copy = aihc_frame_copy_to_heap(capability, frame);
    if (previous == NULL) {
      aihc_value_fields(captured)[0] = (AihcSlot)(uintptr_t)copy;
    } else {
      aihc_value_fields(previous)[0] = (AihcSlot)(uintptr_t)copy;
    }
    previous = copy;
  }

  /* The prompt frame is popped with the frames above it: the function runs
     under the prompt's parent. */
  AihcResume *resume = &capability->selected_resume;
  resume->kind = AIHC_RESUME_APPLY;
  resume->function = function;
  resume->continuation =
      (AihcValue *)(uintptr_t)aihc_value_fields_const(prompt)[0];
  resume->value = (AihcSlot)(uintptr_t)captured;
  resume->count = 1;
  return resume;
}

const AihcResume *aihc_continuation_resume(AihcCapability *capability,
                                           AihcValue *captured,
                                           AihcValue *action,
                                           AihcValue *continuation) {
  if (captured == NULL ||
      aihc_value_info_table(captured) != &aihc_continuation_info) {
    aihc_fail("resumed value is not a captured continuation");
  }
  /* The copies are linked from the top down, and a push must go from the
     bottom up. Thus one walk collects the copies in an array, and the pushes
     read the array from its end. */
  uint64_t count = 0;
  uint64_t capacity = 0;
  AihcValue **frames = NULL;
  for (AihcValue *frame =
           (AihcValue *)(uintptr_t)aihc_value_fields_const(captured)[0];
       frame != NULL;
       frame = (AihcValue *)(uintptr_t)aihc_value_fields_const(frame)[0]) {
    if (count == capacity) {
      capacity = capacity == 0 ? 16 : capacity * 2;
      AihcValue **grown = realloc(frames, capacity * sizeof(*frames));
      if (grown == NULL) {
        aihc_fail("out of memory");
      }
      frames = grown;
    }
    frames[count++] = frame;
  }

  /* The resumer's continuation is the top of the stack. Each pushed copy
     links to the frame below it, and the lowest one links to the resumer's
     continuation, where the prompt frame used to be. Pushes do not collect,
     so the heap copies stay where they are. */
  aihc_stack_resume_after(capability, continuation);
  AihcValue *resumed = continuation;
  while (count != 0) {
    resumed = aihc_frame_copy_to_stack(capability, frames[--count], resumed);
  }
  free(frames);

  AihcResume *resume = &capability->selected_resume;
  resume->kind = AIHC_RESUME_APPLY;
  resume->function = action;
  resume->continuation = resumed;
  resume->value = 0;
  resume->count = 0;
  return resume;
}

/* Start a thread that applies the action, with the given masking state.
   The caller reserved the words of the thread record. */
/* Make a thread that runs an action. The caller puts it on a queue. */
static AihcThread *aihc_thread_start(AihcCapability *capability,
                                     AihcValue *action, uint8_t mask) {
  if (capability->machine->thread_done_info == NULL) {
    aihc_fail("thread completion continuation is not initialized");
  }
  AihcStack *stack;
  /* A second thread needs the ticker, so a long computation of one thread
     does not keep the others from running. */
  aihc_ticker_ensure(capability->machine);
  AihcThread *child = aihc_thread_new(capability, &stack);
  child->mask_state = mask;
  /* The new stack starts with the frame that ends the thread. */
  AihcValue *done = (AihcValue *)aihc_stack_base(stack);
  done->header = aihc_frame_word(capability->machine->thread_done_info);
  aihc_suspend_apply(child, action, done);
  return child;
}

static AihcThread *aihc_fork_masked(AihcCapability *capability,
                                    AihcValue *action, uint8_t mask) {
  AihcThread *child = aihc_thread_start(capability, action, mask);
  aihc_enqueue_thread(capability, child);
  return child;
}

AihcSlot aihc_fork(AihcCapability *capability, AihcValue *action) {
  /* As in GHC, the child starts with the masking state of its parent. */
  return (AihcSlot)aihc_fork_masked(capability, action,
                                    capability->current_thread->mask_state);
}

/* Signals. The host signal handler records each delivery in the tables
   below and wakes the dispatch capability, as a timer tick does. The
   scheduler of that capability then starts one thread for each delivery,
   as the scheduler of GHC starts its signal handler threads. Each thread
   runs the dispatch action of base, which takes one delivery and calls
   GHC.Conc.Signal.runHandlersPtr.

   No Haskell thread waits for a signal. Such a thread would never end, and
   the runtime would wait for it instead of raising BlockedIndefinitely in a
   thread that waits for an MVar that no thread fills. */
#define AIHC_SIGNAL_LIMIT 65
/* The deliveries that wait for aihc_signal_take, for each signal. */
static uint64_t aihc_signal_pending[AIHC_SIGNAL_LIMIT];
/* The siginfo_t of the last delivery of each signal. A delivery that
   arrives while a reader copies the bytes can mix two records, which is
   accepted, because both records are of the same signal. */
static uint8_t aihc_signal_info[AIHC_SIGNAL_LIMIT][AIHC_SIGNAL_INFO_BYTES];
/* The deliveries that have no thread yet. */
static uint64_t aihc_signal_unstarted;
/* The capability whose root is the dispatch action, or null before the
   first aihc_signal_set_dispatch. */
static AihcCapability *aihc_signal_capability;

void aihc_signal_record(int signal_number, const void *info, uint64_t size) {
  if (signal_number <= 0 || signal_number >= AIHC_SIGNAL_LIMIT) {
    return;
  }
  uint8_t *target = aihc_signal_info[signal_number];
  for (uint64_t index = 0; index < AIHC_SIGNAL_INFO_BYTES; ++index) {
    target[index] = info != NULL && index < size
                        ? ((const uint8_t *)info)[index]
                        : (uint8_t)0;
  }
  __atomic_add_fetch(&aihc_signal_pending[signal_number], 1, __ATOMIC_SEQ_CST);
  __atomic_add_fetch(&aihc_signal_unstarted, 1, __ATOMIC_SEQ_CST);
  AihcCapability *capability =
      __atomic_load_n(&aihc_signal_capability, __ATOMIC_SEQ_CST);
  if (capability != NULL) {
    /* A running thread goes to the scheduler at its next heap check, and
       the write to the wake-up descriptor ends an idle wait. */
    __atomic_store_n(&capability->context_switch, 1, __ATOMIC_SEQ_CST);
    __atomic_store_n(&capability->heap_limit, (uint8_t *)NULL,
                     __ATOMIC_SEQ_CST);
    aihc_host_wake(capability);
  }
}

int64_t aihc_signal_set_dispatch(AihcCapability *capability,
                                 AihcValue *action) {
  if (__atomic_load_n(&aihc_signal_capability, __ATOMIC_SEQ_CST) != NULL) {
    return 1;
  }
  /* The signal handler writes to the wake-up descriptor of the capability,
     thus the descriptors must exist before the handler can read the
     capability. */
  if (!aihc_host_wake_prepare(capability->machine)) {
    return 0;
  }
  capability->signal_dispatch = action;
  __atomic_store_n(&aihc_signal_capability, capability, __ATOMIC_SEQ_CST);
  /* A delivery before this call has no thread yet. */
  if (__atomic_load_n(&aihc_signal_unstarted, __ATOMIC_SEQ_CST) != 0) {
    __atomic_store_n(&capability->context_switch, 1, __ATOMIC_SEQ_CST);
    __atomic_store_n(&capability->heap_limit, (uint8_t *)NULL,
                     __ATOMIC_SEQ_CST);
  }
  return 1;
}

int64_t aihc_signal_take(void **info) {
  for (int signal_number = 1; signal_number < AIHC_SIGNAL_LIMIT;
       ++signal_number) {
    uint64_t count =
        __atomic_load_n(&aihc_signal_pending[signal_number], __ATOMIC_SEQ_CST);
    while (count != 0) {
      if (__atomic_compare_exchange_n(&aihc_signal_pending[signal_number],
                                      &count, count - 1, 0, __ATOMIC_SEQ_CST,
                                      __ATOMIC_SEQ_CST)) {
        uint8_t *copy = malloc(AIHC_SIGNAL_INFO_BYTES);
        if (copy == NULL) {
          aihc_fail("out of memory");
        }
        memcpy(copy, aihc_signal_info[signal_number], AIHC_SIGNAL_INFO_BYTES);
        *info = copy;
        return signal_number;
      }
    }
  }
  *info = NULL;
  return -1;
}

/* Whether this capability must start a handler thread. A signal adds to the
   count first, and then it asks for a context switch. A caller that clears
   the request reads the count after that, and the two operations are
   sequentially consistent. Thus the caller sees the count, or the request
   of the signal comes after the clear and stays. */
static int aihc_signal_waiting(const AihcCapability *capability) {
  return capability->signal_dispatch != NULL &&
         __atomic_load_n(&aihc_signal_unstarted, __ATOMIC_SEQ_CST) != 0;
}

/* Start one thread for each delivery that has no thread yet. Only the
   dispatch capability starts them. As in GHC, a handler thread starts
   unmasked. */
static void aihc_signal_start_handlers(AihcCapability *capability) {
  if (!aihc_signal_waiting(capability)) {
    return;
  }
  uint64_t count =
      __atomic_exchange_n(&aihc_signal_unstarted, 0, __ATOMIC_SEQ_CST);
  for (uint64_t index = 0; index < count; ++index) {
    /* The scheduler is a safepoint, thus the reservation can collect. The
       collection moves the action, so the start reads it again. */
    aihc_ensure_heap(capability, aihc_record_words(sizeof(AihcThread)), 0, NULL,
                     NULL);
    (void)aihc_fork_masked(capability, capability->signal_dispatch,
                           AIHC_MASK_UNMASKED);
  }
}

/* Start a finalizer thread when dead weak objects of the capability wait for
   their finalizers and no finalizer thread runs. The thread takes the dead weak
   objects one at a time, so one thread is sufficient. As in GHC, the thread
   starts unmasked. */
static void aihc_weak_start_finalizers(AihcCapability *capability) {
  if (!aihc_weak_batch_waiting(capability)) {
    return;
  }
  /* The scheduler is a safepoint, thus the reservation can collect. The
     collection moves the action, so the start reads it again. */
  aihc_ensure_heap(capability, aihc_record_words(sizeof(AihcThread)), 0, NULL,
                   NULL);
  /* The thread goes to the front of the run queue. Thus a thread that
     called performGC continues after the finalizers ran. As in
     aihc_queue_append, a link between threads needs no barrier. */
  AihcThread *child = aihc_thread_start(
      capability, capability->machine->weak_dispatch, AIHC_MASK_UNMASKED);
  capability->weak_thread = child->id;
  child->next = capability->run_queue_head;
  __atomic_store_n(&capability->run_queue_head, child, __ATOMIC_SEQ_CST);
  if (capability->run_queue_tail == NULL) {
    capability->run_queue_tail = child;
  }
  /* The collection asked for a switch only to start this thread. Without
     this clear, the new thread stops at its first heap check, before its
     finalizers run. A returned safe call keeps its switch. */
  __atomic_store_n(&capability->context_switch, 0, __ATOMIC_SEQ_CST);
  if (__atomic_load_n(&capability->returner_count, __ATOMIC_SEQ_CST) != 0) {
    __atomic_store_n(&capability->context_switch, 1, __ATOMIC_SEQ_CST);
  }
}

const AihcResume *aihc_yield(AihcCapability *capability,
                             AihcValue *continuation) {
  AihcThread *current = capability->current_thread;
  aihc_suspend_continue(current, continuation, 0, 0);
  aihc_thread_pause(capability, continuation);
  aihc_enqueue_thread(capability, current);
  return aihc_schedule(capability);
}

/* Select the next spark of a spark thread. The stack of the thread has only its
   lowest frame. The result is null when the thread must end: no spark is
   available, or the scheduler has other work, which comes before a spark. A
   signal and a message set a request for a switch too, but the request alone
   does not end the thread, because nothing would clear it. */
static const AihcResume *aihc_spark_next(AihcCapability *capability,
                                         AihcThread *thread, AihcValue *done) {
  aihc_spark_shared_end(capability);
  for (;;) {
    if (aihc_switch_has_work(capability) || thread->pending_head != NULL ||
        __atomic_load_n(&capability->inbox_head, __ATOMIC_RELAXED) != NULL ||
        __atomic_load_n(&capability->interrupt, __ATOMIC_RELAXED)) {
      return NULL;
    }
    /* The return to the frame popped it. Its word stays on the stack, but a
       pause can have marked it. */
    done->header = aihc_frame_word(capability->machine->thread_done_info);
    aihc_stack_resume_after(capability, done);
    AihcSlot roots[2] = {(AihcSlot)(uintptr_t)done, 0};
    aihc_spark_handoff(capability, done, 1, roots, NULL);
    AihcValue *thunk = aihc_spark_take_private(capability, 0);
    if (thunk != NULL) {
      aihc_spark_set_hungry(capability, 0);
      capability->spark_shared_ns = 0;
    } else {
      thunk = aihc_spark_take_shared(capability);
      if (thunk == NULL) {
        return NULL;
      }
      capability->spark_shared_ns = aihc_host_monotonic_ns();
      capability->spark_shared_updates = aihc_gc_old_updates(capability);
      aihc_spark_set_hungry(capability, 1);
      aihc_spark_ask(capability);
    }
    thread->mask_state = AIHC_MASK_UNMASKED;
    uint64_t words = aihc_value_words(thunk) - AIHC_ERA_WORDS;
    if (words > AIHC_SPARK_COPY_WORDS ||
        aihc_region_kind(thunk) == AIHC_REGION_OUTSIDE ||
        aihc_value_info_table(thunk) == &aihc_lir_ap_stack_info) {
      /* A pause claims a large thunk or a static thunk, and an interrupted
         evaluation claims itself. */
      ++capability->spark_events[AIHC_SPARK_CONVERTED];
      aihc_suspend_eval(thread, thunk, done);
      return aihc_select_thread(capability, thread);
    }
    /* The thread claims the thunk before the evaluation, so the evaluation uses
       a private copy of it. An update frame then gives the value to the
       thunk. */
    roots[1] = (AihcSlot)(uintptr_t)thunk;
    aihc_ensure_heap(capability, AIHC_SPARK_COPY_WORDS, 2, roots, NULL);
    thunk = aihc_spark_thunk((AihcValue *)(uintptr_t)roots[1]);
    if (thunk != NULL) {
      words = aihc_value_words(thunk) - AIHC_ERA_WORDS;
      AihcValue *copy = aihc_gc_allocate(capability, words);
      /* A claim of another thread can change the header and field zero during
         this copy. Then the claim below fails. */
      copy->header = __atomic_load_n(&thunk->header, __ATOMIC_ACQUIRE) &
                     ~AIHC_HEADER_TAG_MASK;
      for (uint64_t index = 0; index + 1 < words; ++index) {
        copy->fields[index] =
            __atomic_load_n(&thunk->fields[index], __ATOMIC_ACQUIRE);
      }
      if (aihc_thunk_claim_early(capability, thunk, thread)) {
        ++capability->spark_events[AIHC_SPARK_CONVERTED];
        AihcValue *parent = done;
        AihcValue *frame = aihc_stack_push(
            capability, 3, &parent); /* the header, the parent, and the thunk */
        frame->header = aihc_frame_word(&aihc_lir_cps_update_info);
        frame->fields[0] = (AihcSlot)(uintptr_t)parent;
        frame->fields[1] = (AihcSlot)(uintptr_t)thunk;
        aihc_suspend_eval(thread, copy, frame);
        return aihc_select_thread(capability, thread);
      }
    }
    ++capability->spark_events[AIHC_SPARK_FIZZLED];
  }
}

const AihcResume *aihc_thread_done(AihcCapability *capability) {
  /* The thread entered the frame at the bottom of its stack, so no frame of
     the stack is live. */
  AihcStack *stack = aihc_stack_of(capability->stack_next - 1);
  if (stack->thread != capability->current_thread) {
    aihc_fail("finished thread does not own the current stack");
  }
  AihcThread *thread = capability->current_thread;
  if (thread->spark) {
    const AihcResume *resume = aihc_spark_next(
        capability, thread, (AihcValue *)aihc_stack_base(stack));
    if (resume != NULL) {
      return resume;
    }
  }
  /* A throwTo to a finished thread does nothing, so its senders continue. */
  /* An asynchronous exception between two finalizers ends the finalizer
     thread before the queue is empty. The scheduler then starts another
     one. */
  if (thread->id == capability->weak_thread) {
    capability->weak_thread = 0;
  }
  aihc_object_lock(capability->machine);
  aihc_thread_block(capability, thread, AIHC_BLOCKED_FINISHED, NULL);
  aihc_release_messages_locked(capability, thread);
  aihc_object_unlock(capability->machine);
  aihc_stack_release(capability, stack);
  capability->stack_next = NULL;
  aihc_bound_thread_done(capability->machine, thread->id);
  return aihc_schedule(capability);
}

void aihc_set_thread_done_continuation(AihcCapability *capability,
                                       AihcValue *thread_done_continuation) {
  const AihcInfo *info = thread_done_continuation == NULL
                             ? NULL
                             : aihc_frame_info_table(thread_done_continuation);
  if (info == NULL || info->object_kind != AIHC_OBJECT_CLOSURE ||
      info->remaining_arity != 1 || info->field_count != 0) {
    aihc_fail("invalid thread completion continuation");
  }
  capability->machine->thread_done_info = info;
}

AihcEntry aihc_halt(AihcCapability *capability) {
  if (capability->index != 0 || aihc_thread_is_handover_worker) {
    /* The main thread ran on a worker, which did not start the program.
       The process ends here, as main ends it after its exit function. */
    aihc_exit_process(0);
  }
  return capability->exit_code;
}

_Noreturn void aihc_worker_run(AihcCapability *capability) {
  aihc_lir_worker_enter(capability, aihc_schedule(capability));
  aihc_fail("a worker returned");
}

/* Give each capability except the first a worker. The first capability
   waits until every worker is in its idle wait, so the first push of the
   program does not depend on the speed of the OS threads. */
static void aihc_workers_start(AihcCapability *capability) {
  AihcMachine *machine = capability->machine;
  /* The startup data is in the local heap of this capability: the program
     arguments, the environment, and the global table are roots of the
     machine, which other capabilities read. A local collection without a
     stop does not visit the roots of the machine, so this data becomes
     global first. */
  aihc_promote_all(capability, AIHC_GC_REASON_REQUEST, 0, NULL, NULL);
  machine->heap_lock = aihc_host_recursive_lock_new();
  /* The region table and the gen2 segment lists get locks of their own,
     so a promotion does not wait for a collection that holds the heap
     lock. */
  aihc_gc_workers_init();
  /* One recursive lock serves as both: a collection under the heap lock
     claims thunks, and an MVar operation under the object lock can take
     the heap lock, so two locks would need opposite orders. */
  machine->object_lock = machine->heap_lock;
  machine->stop_lock = aihc_host_lock_new();
  machine->stop_condition = aihc_host_condition_new();
  machine->stm_wait_lock = aihc_host_lock_new();
  machine->spark_lock = aihc_host_lock_new();
  /* The demand is not more than this number. */
  machine->shared_spark_capacity = AIHC_SPARK_AHEAD * machine->capability_count;
  machine->shared_sparks =
      malloc(machine->shared_spark_capacity * sizeof(*machine->shared_sparks));
  if (machine->shared_sparks == NULL) {
    aihc_fail("out of memory");
  }
  machine->running_count = machine->capability_count;
  machine->workers_active = 1;
  aihc_host_workers_start(capability);
  aihc_gc_marker_start(machine);
  while (__atomic_load_n(&machine->idle_count, __ATOMIC_SEQ_CST) + 1 <
         machine->capability_count) {
    aihc_host_sleep_ns(100000);
  }
}

static void aihc_stm_expire_timers(AihcCapability *capability);

/* Each nested transaction keeps its own reverse write log. */
uint64_t aihc_stm_begin(AihcCapability *capability) {
  if (capability->current_thread->transaction == NULL) {
    aihc_stm_expire_timers(capability);
    capability->stm_deadline_thread = capability->current_thread->id;
    capability->stm_deadline = UINT64_MAX;
    capability->stm_read_count = 0;
    capability->stm_reads_unknown = 0;
    capability->current_thread->stm_retry_token = 0;
  }
  uint64_t words = aihc_record_words(sizeof(AihcTransaction));
  AihcTransaction *transaction =
      (AihcTransaction *)aihc_gc_allocate(capability, words);
  transaction->header = (AihcSlot)(uintptr_t)&aihc_transaction_info;
  transaction->writes = NULL;
  transaction->reads = NULL;
  transaction->parent = capability->current_thread->transaction;
  capability->current_thread->transaction = transaction;
  return 0;
}

uint64_t aihc_stm_active(AihcCapability *capability) {
  return capability->current_thread->transaction != NULL;
}

/* Add an entry to a log of a transaction. The caller reserved it. */
static void aihc_log_add(AihcCapability *capability,
                         AihcTransaction *transaction,
                         AihcTransactionWrite **log, AihcValue *variable,
                         AihcSlot value) {
  uint64_t words = aihc_record_words(sizeof(AihcTransactionWrite));
  AihcTransactionWrite *entry =
      (AihcTransactionWrite *)aihc_gc_allocate(capability, words);
  entry->header = (AihcSlot)(uintptr_t)&aihc_transaction_write_info;
  entry->variable = variable;
  entry->value = value;
  entry->next = *log;
  aihc_write_barrier(capability, (AihcValue *)transaction);
  *log = entry;
}

uint64_t aihc_tvar_write(AihcCapability *capability, AihcValue *variable,
                         AihcSlot value) {
  variable = aihc_untag_pointer(variable);
  AihcTransaction *transaction = capability->current_thread->transaction;
  if (transaction == NULL) {
    aihc_fail("TVar write outside a transaction");
  }
  aihc_log_add(capability, transaction, &transaction->writes, variable, value);
  return 0;
}

/* Whether every read in the log of a transaction still sees the value that
   it saw. */
static int aihc_transaction_valid(const AihcTransaction *transaction) {
  for (const AihcTransactionWrite *read = transaction->reads; read != NULL;
       read = read->next) {
    if (__atomic_load_n(&read->variable->fields[1], __ATOMIC_ACQUIRE) !=
        read->value) {
      return 0;
    }
  }
  return 1;
}

/* Add the variables that an aborted top-level transaction read to the reads
   of the capability. A retry waits for a commit that writes one of them.
   The log has the reads of the nested transactions too. A young variable can
   move, so its address does not identify it. Then the retry waits for any
   commit, as when the reads belong to another thread. See
   aihc_stm_wait_request. */
static void aihc_stm_record_reads(AihcCapability *capability,
                                  const AihcTransaction *transaction) {
  if (capability->stm_deadline_thread != capability->current_thread->id ||
      capability->stm_reads_unknown) {
    return;
  }
  for (const AihcTransactionWrite *read = transaction->reads; read != NULL;
       read = read->next) {
    if (aihc_value_is_young(capability->machine, read->variable)) {
      capability->stm_reads_unknown = 1;
      return;
    }
    if (capability->stm_read_count == capability->stm_read_capacity) {
      uint64_t capacity = capability->stm_read_capacity == 0
                              ? 16
                              : capability->stm_read_capacity * 2;
      AihcValue **reads =
          realloc(capability->stm_reads, (size_t)capacity * sizeof(*reads));
      if (reads == NULL) {
        aihc_fail("out of memory");
      }
      capability->stm_reads = reads;
      capability->stm_read_capacity = capacity;
    }
    capability->stm_reads[capability->stm_read_count++] = read->variable;
  }
}

/* Put a log in front of another one. */
static void aihc_log_prepend(AihcCapability *capability, AihcTransaction *owner,
                             AihcTransactionWrite **log,
                             AihcTransactionWrite *first) {
  if (first == NULL) {
    return;
  }
  AihcTransactionWrite *last = first;
  while (last->next != NULL) {
    last = last->next;
  }
  aihc_write_barrier(capability, (AihcValue *)last);
  last->next = *log;
  aihc_write_barrier(capability, (AihcValue *)owner);
  *log = first;
}

/* The abort gives 1 when each read still holds. The abort of a nested
   transaction drops its writes and gives its reads to its parent. The
   result of the parent depends on them: when the left branch of orElse
   retries, a change of a variable that it read can let it succeed. Thus
   the parent must validate them at its own end. The nested abort does not
   validate the reads of its parents, because the top-level transaction
   does this at its end. Otherwise a transaction with many nested aborts
   validates its first reads many times.

   An asynchronous exception does not come from the reads. Its abort always
   gives 1, because the caller drops the exception at 0, and the throwTo is
   already done. */
uint64_t aihc_stm_abort(AihcCapability *capability) {
  AihcTransaction *transaction = capability->current_thread->transaction;
  if (transaction == NULL) {
    aihc_fail("STM abort outside a transaction");
  }
  aihc_object_lock(capability->machine);
  AihcThread *thread = capability->current_thread;
  int interrupted = thread->stm_retry_token == AIHC_STM_INTERRUPTED;
  int valid = interrupted || aihc_transaction_valid(transaction);
  if (transaction->parent != NULL) {
    aihc_log_prepend(capability, transaction->parent,
                     &transaction->parent->reads, transaction->reads);
  } else {
    aihc_stm_record_reads(capability, transaction);
  }
  /* The reads of a valid transaction hold at this commit count. A retry
     that follows waits for a later commit. The count is a field of the
     thread: a context switch can run another thread of this capability
     before the wait, and an abort of that thread must not change it. If a
     handler in the transaction caught an asynchronous exception, the reads
     are not validated. The mark stays then, and a retry does not wait. */
  if (!interrupted) {
    thread->stm_retry_token = capability->machine->stm_commit_count;
  }
  aihc_object_unlock(capability->machine);
  capability->current_thread->transaction = transaction->parent;
  return (uint64_t)valid;
}

/* The commit gives 1 when it applied the writes, 0 when a read no longer
   holds and the transaction must run again, and 2 when the promotion of a
   written value needs a collection. The caller then collects at its store
   safepoint and commits again. A nested commit gives its logs to its
   parent. */
static uint64_t aihc_stm_commit_locked(AihcCapability *capability);

/* Promote the written values of a top-level transaction. A promotion
   copies the graph of a value, and that graph can be large. The values
   belong to the transaction alone until the commit stores them, so the
   promotions need no object lock. Gives 2 when a promotion needs a
   collection, as the commit does. A commit that fails after this step
   leaves promoted values that nothing names. */
static uint64_t aihc_stm_promote_writes(AihcCapability *capability) {
  AihcTransaction *transaction = capability->current_thread->transaction;
  if (transaction == NULL || transaction->parent != NULL) {
    return 1;
  }
  AihcValue *top = capability->pause_top;
  for (AihcTransactionWrite *write = transaction->writes; write != NULL;
       write = write->next) {
    capability->pause_top = top;
    AihcSlot stored = aihc_escape(capability, write->variable, write->value);
    if (stored == AIHC_ESCAPE_COLLECT) {
      capability->pause_top = NULL;
      return 2;
    }
    if (stored != write->value) {
      aihc_write_barrier(capability, (AihcValue *)write);
      write->value = stored;
    }
  }
  /* The commit reads the pause frame again. */
  capability->pause_top = top;
  return 1;
}

/* The object lock makes the check of the reads and the writes one step for
   the other capabilities. The promotions come before the lock, so the lock
   time does not depend on the size of the written values. */
uint64_t aihc_stm_commit(AihcCapability *capability) {
  if (capability->machine->capability_count > 1 &&
      aihc_stm_promote_writes(capability) == 2) {
    return 2;
  }
  aihc_object_lock(capability->machine);
  uint64_t result = aihc_stm_commit_locked(capability);
  aihc_object_unlock(capability->machine);
  return result;
}

static uint64_t aihc_stm_commit_locked(AihcCapability *capability) {
  AihcValue *top = capability->pause_top;
  capability->pause_top = NULL;
  AihcTransaction *transaction = capability->current_thread->transaction;
  if (transaction == NULL) {
    aihc_fail("STM commit outside a transaction");
  }
  AihcTransaction *parent = transaction->parent;
  if (parent != NULL) {
    aihc_log_prepend(capability, parent, &parent->writes, transaction->writes);
    aihc_log_prepend(capability, parent, &parent->reads, transaction->reads);
    capability->current_thread->transaction = parent;
    return 1;
  }
  if (!aihc_transaction_valid(transaction)) {
    capability->current_thread->transaction = NULL;
    return 0;
  }
  /* A global variable gets a global value. The promotions come first, so a
     promotion that needs a collection leaves every variable as it was. */
  uint64_t count = 0;
  for (AihcTransactionWrite *write = transaction->writes; write != NULL;
       write = write->next) {
    capability->pause_top = top;
    AihcSlot stored = aihc_escape(capability, write->variable, write->value);
    if (stored == AIHC_ESCAPE_COLLECT) {
      capability->pause_top = NULL;
      return 2;
    }
    if (stored != write->value) {
      aihc_write_barrier(capability, (AihcValue *)write);
      write->value = stored;
    }
    ++count;
  }
  capability->pause_top = NULL;
  /* The log has the newest write first, and the newest write of a variable
     must be its final value. */
  AihcTransactionWrite **writes = NULL;
  if (count != 0) {
    writes = malloc(count * sizeof(*writes));
    if (writes == NULL) {
      aihc_fail("out of memory");
    }
  }
  uint64_t index = count;
  for (AihcTransactionWrite *write = transaction->writes; write != NULL;
       write = write->next) {
    writes[--index] = write;
  }
  for (index = 0; index < count; ++index) {
    AihcTransactionWrite *write = writes[index];
    aihc_count_escape(capability, write->variable, write->value);
    aihc_write_barrier(capability, write->variable);
    __atomic_store_n(&write->variable->fields[1], write->value,
                     __ATOMIC_RELEASE);
  }
  if (count != 0) {
    ++capability->machine->stm_commit_count;
    aihc_stm_wake_writers(capability->machine, writes, count);
  }
  free(writes);
  capability->current_thread->transaction = NULL;
  return 1;
}

/* The binary heap of the pending timers. The parent of index i is at
   (i - 1) / 2, and no deadline is before the deadline of its parent. Thus
   an addition and an expiry cost a time that increases with the logarithm
   of the number of timers. The caller holds the object lock. */
static void aihc_timer_heap_push(AihcMachine *machine,
                                 AihcTransactionTimer *timer) {
  if (machine->transaction_timer_count == machine->transaction_timer_capacity) {
    uint64_t capacity = machine->transaction_timer_capacity == 0
                            ? 64
                            : machine->transaction_timer_capacity * 2;
    AihcTransactionTimer **timers = realloc(machine->transaction_timers,
                                            (size_t)capacity * sizeof(*timers));
    if (timers == NULL) {
      aihc_fail("out of memory");
    }
    machine->transaction_timers = timers;
    machine->transaction_timer_capacity = capacity;
  }
  AihcTransactionTimer **timers = machine->transaction_timers;
  uint64_t index = machine->transaction_timer_count;
  while (index != 0) {
    uint64_t parent = (index - 1) / 2;
    if (timers[parent]->deadline <= timer->deadline) {
      break;
    }
    timers[index] = timers[parent];
    index = parent;
  }
  timers[index] = timer;
  __atomic_store_n(&machine->transaction_timer_count,
                   machine->transaction_timer_count + 1, __ATOMIC_RELEASE);
}

/* Remove the timer with the earliest deadline from the heap. The heap
   must not be empty. The caller holds the object lock. */
static AihcTransactionTimer *aihc_timer_heap_pop(AihcMachine *machine) {
  AihcTransactionTimer **timers = machine->transaction_timers;
  AihcTransactionTimer *first = timers[0];
  uint64_t count = machine->transaction_timer_count - 1;
  __atomic_store_n(&machine->transaction_timer_count, count, __ATOMIC_RELEASE);
  if (count == 0) {
    return first;
  }
  AihcTransactionTimer *last = timers[count];
  uint64_t index = 0;
  for (;;) {
    uint64_t child = index * 2 + 1;
    if (child >= count) {
      break;
    }
    if (child + 1 < count &&
        timers[child + 1]->deadline < timers[child]->deadline) {
      ++child;
    }
    if (last->deadline <= timers[child]->deadline) {
      break;
    }
    timers[index] = timers[child];
    index = child;
  }
  timers[index] = last;
  return first;
}

AihcValue *aihc_tvar_delay(AihcCapability *capability, int64_t delay,
                           AihcSlot initial, AihcSlot final) {
  uint64_t timer_words = aihc_record_words(sizeof(AihcTransactionTimer));
  /* The caller reserves the variable and timer together. With several
     capabilities, the timer list of the machine is global, so the timer and
     its variable are global too. */
  int global = capability->machine->capability_count > 1 && delay > 0;
  AihcSlot start = delay <= 0 ? final : initial;
  /* A variable with a timer has a second element, its timer. */
  int64_t elements = delay > 0 ? 2 : 1;
  AihcValue *variable =
      global
          ? aihc_array_initialize(
                aihc_gc_allocate_global(capability, aihc_array_words(elements)),
                elements, start)
          : aihc_array_new(capability, elements, start);
  if (delay > 0) {
    AihcTransactionTimer *timer =
        (AihcTransactionTimer *)(global ? aihc_gc_allocate_global(capability,
                                                                  timer_words)
                                        : aihc_gc_allocate(capability,
                                                           timer_words));
    timer->header = (AihcSlot)(uintptr_t)&aihc_transaction_timer_info;
    timer->variable = variable;
    timer->final = final;
    uint64_t now = aihc_host_monotonic_ns();
    uint64_t maximum = UINT64_MAX - now;
    timer->deadline = (uint64_t)delay > maximum / 1000
                          ? UINT64_MAX
                          : now + (uint64_t)delay * 1000;
    aihc_write_barrier(capability, variable);
    __atomic_store_n(&variable->fields[2], (AihcSlot)(uintptr_t)timer,
                     __ATOMIC_RELEASE);
    AihcMachine *machine = capability->machine;
    aihc_object_lock(machine);
    aihc_timer_heap_push(machine, timer);
    aihc_object_unlock(machine);
  }
  return variable;
}

/* An expired timer writes its variable, as a commit does. Thus an expiry
   also increments the commit count and wakes the transactions in retry. A
   thread can read the variable, abort, and then start its wait after the
   expiry. The changed count then ends that wait at once. Without the
   change, the thread waits for a commit that possibly does not occur. */
static void aihc_stm_expire_timers(AihcCapability *capability) {
  AihcMachine *machine = capability->machine;
  if (__atomic_load_n(&machine->transaction_timer_count, __ATOMIC_ACQUIRE) ==
      0) {
    return;
  }
  aihc_object_lock(machine);
  uint64_t now = aihc_host_monotonic_ns();
  int expired = 0;
  while (machine->transaction_timer_count != 0 &&
         machine->transaction_timers[0]->deadline <= now) {
    AihcTransactionTimer *timer = aihc_timer_heap_pop(machine);
    aihc_write_barrier(capability, timer->variable);
    __atomic_store_n(&timer->variable->fields[1], timer->final,
                     __ATOMIC_RELEASE);
    /* A transaction that reads the variable after this does not wait for
       the timer. */
    __atomic_store_n(&timer->deadline, UINT64_MAX, __ATOMIC_SEQ_CST);
    expired = 1;
  }
  /* An expiry changes only the variables of its timers. A transaction that
     read one of them waits until the deadline of that timer, so the poll
     ends that wait, and this function wakes no waiter. A transaction that
     read the variable before the expiry and retries after it sees a new
     commit count, and runs again at once. */
  if (expired) {
    ++machine->stm_commit_count;
  }
  aihc_object_unlock(machine);
}

/* A read inside a transaction sees the newest write of the transaction and
   of its parents. Another read goes into the read log, which the caller
   reserved. A transaction observes one timer state until it commits or
   retries. */
AihcSlot aihc_tvar_read(AihcCapability *capability, AihcValue *variable) {
  variable = aihc_untag_pointer(variable);
  AihcTransaction *transaction = capability->current_thread->transaction;
  if (transaction == NULL) {
    return aihc_tvar_read_io(capability, variable);
  }
  for (const AihcTransaction *each = transaction; each != NULL;
       each = each->parent) {
    for (const AihcTransactionWrite *write = each->writes; write != NULL;
         write = write->next) {
      if (write->variable == variable) {
        return write->value;
      }
    }
  }
  /* The variable of a pending timer changes at the deadline of the timer.
     The deadline is read before the value: an expiry between the two
     reads then gives an early wake, and not a lost one. Another thread can
     have begun a transaction on this capability since this one began.
     Then the retry does not use the deadline. See aihc_stm_wait_request. */
  if (variable->fields[0] == 2 &&
      capability->stm_deadline_thread == capability->current_thread->id) {
    const AihcTransactionTimer *timer =
        (const AihcTransactionTimer *)(uintptr_t)__atomic_load_n(
            &variable->fields[2], __ATOMIC_ACQUIRE);
    uint64_t deadline = __atomic_load_n(&timer->deadline, __ATOMIC_SEQ_CST);
    if (deadline < capability->stm_deadline) {
      capability->stm_deadline = deadline;
    }
  }
  AihcSlot value = __atomic_load_n(&variable->fields[1], __ATOMIC_ACQUIRE);
  aihc_log_add(capability, transaction, &transaction->reads, variable, value);
  return value;
}

AihcSlot aihc_tvar_read_io(AihcCapability *capability, AihcValue *variable) {
  variable = aihc_untag_pointer(variable);
  if (!aihc_stm_active(capability)) {
    aihc_stm_expire_timers(capability);
  }
  return __atomic_load_n(&variable->fields[1], __ATOMIC_ACQUIRE);
}

/* The request of a transaction that retries. A commit after the reads of
   the transaction ends the wait at once. Otherwise the request waits for
   the next commit or the earliest deadline of the STM timers that the
   transaction read, also without workers. Without
   workers, a thread in a safe call of the capability can commit when the
   call returns, and another thread of the capability can commit while this
   thread waits. As in GHC, the transaction does not run again before one
   of these events, thus a waiting thread does not take time from the other
   threads. When only such waits remain, the machine has a deadlock. See
   aihc_idle_enter and aihc_schedule. */
void *aihc_stm_wait_request(AihcCapability *capability) {
  AihcMachine *machine = capability->machine;
  AihcIoRequest *request = aihc_io_request_new(capability);
  request->kind = AIHC_IO_TIMER;
  request->mode = AIHC_STM_WAIT_TIMER;
  request->deadline = UINT64_MAX;
  request->stm_waiter = NULL;
  aihc_object_lock(machine);
  AihcThread *thread = capability->current_thread;
  if (capability->stm_deadline_thread == thread->id) {
    /* Only a commit or one of the timers that the transaction read can
       change what it read. */
    request->deadline = capability->stm_deadline;
  } else if (machine->transaction_timer_count != 0) {
    /* Another transaction began on this capability after the transaction
       of this thread, so the timers of its reads are not known. The
       earliest timer comes before each of them. */
    request->deadline = machine->transaction_timers[0]->deadline;
  }
  /* A context switch can run another thread between the abort and this
     request, and that thread can commit. */
  if (machine->stm_commit_count !=
      capability->current_thread->stm_retry_token) {
    aihc_object_unlock(machine);
    request->state = AIHC_IO_COMPLETED;
    request->result = 1;
    return request;
  }
  /* The reads of the capability belong to this thread only when no other
     thread began a transaction here since this thread began its own, and
     this thread did not stop between the two. */
  int known = capability->stm_deadline_thread == thread->id &&
              !capability->stm_reads_unknown;
  uint64_t read_count = known ? capability->stm_read_count : 0;
  AihcStmWaiter *waiter =
      malloc(sizeof(*waiter) + (size_t)read_count * sizeof(AihcValue *));
  if (waiter == NULL) {
    aihc_fail("out of memory");
  }
  waiter->any_commit = !known;
  waiter->read_count = read_count;
  if (read_count != 0) {
    memcpy(waiter->reads, capability->stm_reads,
           (size_t)read_count * sizeof(AihcValue *));
  }
  waiter->request = request;
  aihc_stm_waiters_lock(machine);
  waiter->next = machine->stm_waiters;
  waiter->link = &machine->stm_waiters;
  if (waiter->next != NULL) {
    waiter->next->link = &waiter->next;
  }
  machine->stm_waiters = waiter;
  request->stm_waiter = waiter;
  if (request->deadline == UINT64_MAX) {
    ++machine->stm_forever_count;
  }
  ++machine->stm_wait_count;
  aihc_stm_waiters_unlock(machine);
  aihc_object_unlock(machine);
  request->state = AIHC_IO_SUBMITTED;
  return request;
}

int64_t aihc_stm_wait_result(AihcCapability *capability, void *request) {
  AihcMachine *machine = capability->machine;
  /* A timer ended the wait, so the request can still be in the list. */
  aihc_stm_forget_waiter(machine, request);
  int64_t result = aihc_io_take_result(request);
  if (result < 0) {
    aihc_fail("STM timer wait failed");
  }
  aihc_stm_expire_timers(capability);
  return result;
}

/* GHC's RTS API, as far as package C code uses it. unix, process, posix-pty
   and rawfilepath stop the interval timer and block the user signals around
   fork, so that the child inherits neither. aihc runs no interval timer, since
   its scheduler is cooperative, and installs no signal handlers, so each call
   has nothing to undo. rtsSupportsBoundThreads answers for a runtime without
   OS threads. */
void startTimer(void) {}

void stopTimer(void) {}

void blockUserSignals(void) {}

void unblockUserSignals(void) {}

int rtsSupportsBoundThreads(void) { return 0; }

/* The C copy of the program arguments that getProgArgv gives. GHC keeps the
   arguments as a C vector, and System.Posix.Env.ByteString.getArgs reads that
   vector. aihc keeps them as one buffer of zero-terminated strings, so
   getProgArgv makes a vector from that buffer. It makes a new vector only when
   the arguments change, for example in withArgs. Thus a vector that a caller
   reads stays valid until the arguments change, as in GHC. The lock is a spin
   lock, because more than one capability can call getProgArgv. */
static char aihc_program_argv_lock;
static char *aihc_program_argv_strings;
static int64_t aihc_program_argv_size;
static char **aihc_program_argv_vector;
static int aihc_program_argv_count;

/* Copy the current argument buffer into new memory. withArgs on another
   capability can change the size between the two calls, so the copy tries
   again until the size stays the same. */
static char *aihc_program_arguments_snapshot(int64_t *size) {
  for (;;) {
    int64_t expected = aihc_program_arguments_size();
    char *strings = malloc(expected == 0 ? 1 : (size_t)expected);
    if (strings == NULL) {
      aihc_fail("out of memory for the program arguments");
    }
    int64_t actual = aihc_program_arguments_copy(strings, expected);
    if (actual == expected) {
      *size = expected;
      return strings;
    }
    free(strings);
  }
}

void getProgArgv(int *argc, char **argv[]) {
  int64_t size = 0;
  char *strings = aihc_program_arguments_snapshot(&size);
  while (__atomic_test_and_set(&aihc_program_argv_lock, __ATOMIC_ACQUIRE)) {
  }
  if (aihc_program_argv_vector != NULL && size == aihc_program_argv_size &&
      memcmp(strings, aihc_program_argv_strings, (size_t)size) == 0) {
    free(strings);
  } else {
    int count = 0;
    for (int64_t index = 0; index < size; ++index) {
      count += strings[index] == 0;
    }
    char **vector = malloc(((size_t)count + 1) * sizeof *vector);
    if (vector == NULL) {
      aihc_fail("out of memory for the program arguments");
    }
    int64_t offset = 0;
    for (int index = 0; index < count; ++index) {
      vector[index] = strings + offset;
      offset += (int64_t)strlen(strings + offset) + 1;
    }
    vector[count] = NULL;
    free(aihc_program_argv_vector);
    free(aihc_program_argv_strings);
    aihc_program_argv_strings = strings;
    aihc_program_argv_size = size;
    aihc_program_argv_vector = vector;
    aihc_program_argv_count = count;
  }
  if (argc != NULL) {
    *argc = aihc_program_argv_count;
  }
  if (argv != NULL) {
    *argv = aihc_program_argv_vector;
  }
  __atomic_clear(&aihc_program_argv_lock, __ATOMIC_RELEASE);
}

/* GHC's forkProcess runs a Haskell action in a child process. The aihc
   runtime cannot continue its capabilities in a child process, so it does not
   fork. The ENOSYS error makes System.Posix.Process.forkProcess throw an
   IOError of the type UnsupportedOperation. */
int forkProcess(void *entry) {
  (void)entry;
  errno = ENOSYS;
  return -1;
}

/* A non-zero value tells stg_sig_install to give SA_NOCLDSTOP to a SIGCHLD
   action, so that a stopped child does not send SIGCHLD. The type is HsInt,
   because System.Posix.Signals reads and writes it as a Ptr Int. */
int64_t nocldstop = 0;

uint64_t aihc_clock_monotonic_ns(void) { return aihc_host_monotonic_ns(); }

/* The stable pointers that C code freed and that GHC.Stable did not yet
   remove from its table. A spin lock keeps the record, because C code can
   free a pointer on each capability. */
static uintptr_t *aihc_freed_stable_ptrs = NULL;
static size_t aihc_freed_stable_ptr_count = 0;
static size_t aihc_freed_stable_ptr_capacity = 0;
static int aihc_freed_stable_ptr_lock = 0;

static void aihc_freed_stable_ptr_acquire(void) {
  while (
      __atomic_exchange_n(&aihc_freed_stable_ptr_lock, 1, __ATOMIC_ACQUIRE)) {
  }
}

static void aihc_freed_stable_ptr_release(void) {
  __atomic_store_n(&aihc_freed_stable_ptr_lock, 0, __ATOMIC_RELEASE);
}

/* The copies of stable pointers that getStablePtr made. The stable pointer
   table is a Haskell value, so C code cannot add an entry to it. Thus a copy
   is the same stable pointer, and this record counts the copies of each
   stable pointer that are not free yet. A free of a stable pointer with a
   copy removes one copy and keeps the entry. */
typedef struct AihcStablePtrCopies {
  uintptr_t stable_ptr;
  uint64_t count;
} AihcStablePtrCopies;

static AihcStablePtrCopies *aihc_stable_ptr_copies = NULL;
static size_t aihc_stable_ptr_copy_count = 0;
static size_t aihc_stable_ptr_copy_capacity = 0;

/* Remove one copy of the stable pointer, if it has one. The caller holds
   the lock of the freed stable pointers. This gives 1 when it removed a
   copy, and 0 when the stable pointer has no copy. */
static int aihc_stable_ptr_copy_remove(uintptr_t stable_ptr) {
  for (size_t index = 0; index < aihc_stable_ptr_copy_count; index++) {
    if (aihc_stable_ptr_copies[index].stable_ptr == stable_ptr) {
      aihc_stable_ptr_copies[index].count--;
      if (aihc_stable_ptr_copies[index].count == 0) {
        aihc_stable_ptr_copies[index] =
            aihc_stable_ptr_copies[--aihc_stable_ptr_copy_count];
      }
      return 1;
    }
  }
  return 0;
}

void *deRefStablePtr(void *stable_ptr) { return stable_ptr; }

void *getStablePtr(void *value) {
  uintptr_t stable_ptr = (uintptr_t)value;
  if (stable_ptr == 0) {
    aihc_fail("getStablePtr: the stable pointer is null");
  }
  aihc_freed_stable_ptr_acquire();
  for (size_t index = 0; index < aihc_stable_ptr_copy_count; index++) {
    if (aihc_stable_ptr_copies[index].stable_ptr == stable_ptr) {
      aihc_stable_ptr_copies[index].count++;
      aihc_freed_stable_ptr_release();
      return value;
    }
  }
  if (aihc_stable_ptr_copy_count == aihc_stable_ptr_copy_capacity) {
    size_t capacity = aihc_stable_ptr_copy_capacity == 0
                          ? 16
                          : aihc_stable_ptr_copy_capacity * 2;
    AihcStablePtrCopies *grown =
        realloc(aihc_stable_ptr_copies, capacity * sizeof(*grown));
    if (grown == NULL) {
      aihc_freed_stable_ptr_release();
      aihc_fail("getStablePtr: out of memory");
    }
    aihc_stable_ptr_copies = grown;
    aihc_stable_ptr_copy_capacity = capacity;
  }
  aihc_stable_ptr_copies[aihc_stable_ptr_copy_count++] =
      (AihcStablePtrCopies){.stable_ptr = stable_ptr, .count = 1};
  aihc_freed_stable_ptr_release();
  return value;
}

int64_t aihc_stable_ptr_remove_copy(int64_t stable_ptr) {
  aihc_freed_stable_ptr_acquire();
  int removed = aihc_stable_ptr_copy_remove((uintptr_t)stable_ptr);
  aihc_freed_stable_ptr_release();
  return removed;
}

void hs_free_stable_ptr(void *stable_ptr) {
  if (stable_ptr == NULL) {
    return;
  }
  aihc_freed_stable_ptr_acquire();
  if (aihc_stable_ptr_copy_remove((uintptr_t)stable_ptr)) {
    aihc_freed_stable_ptr_release();
    return;
  }
  if (aihc_freed_stable_ptr_count == aihc_freed_stable_ptr_capacity) {
    size_t capacity = aihc_freed_stable_ptr_capacity == 0
                          ? 16
                          : aihc_freed_stable_ptr_capacity * 2;
    uintptr_t *grown =
        realloc(aihc_freed_stable_ptrs, capacity * sizeof(*grown));
    if (grown == NULL) {
      /* The value stays alive. This is a leak, not a fault. */
      aihc_freed_stable_ptr_release();
      return;
    }
    aihc_freed_stable_ptrs = grown;
    aihc_freed_stable_ptr_capacity = capacity;
  }
  aihc_freed_stable_ptrs[aihc_freed_stable_ptr_count++] = (uintptr_t)stable_ptr;
  aihc_freed_stable_ptr_release();
}

/* GHC.Stable imports this function with the result type Int. Int has 64
   bits on each target, but uintptr_t has 32 bits on wasm32. Thus the result
   type is int64_t, so that the two declarations have the same signature. */
int64_t aihc_take_freed_stable_ptr(void) {
  uintptr_t stable_ptr = 0;
  aihc_freed_stable_ptr_acquire();
  if (aihc_freed_stable_ptr_count > 0) {
    stable_ptr = aihc_freed_stable_ptrs[--aihc_freed_stable_ptr_count];
  }
  aihc_freed_stable_ptr_release();
  return (int64_t)stable_ptr;
}

int64_t aihc_capability_count(void) {
  return (int64_t)__atomic_load_n(&aihc_machine.capability_count,
                                  __ATOMIC_ACQUIRE);
}

int64_t aihc_processor_count(void) { return aihc_host_processor_count(); }

/* A collection on another capability can change a counter while this reads
   it, so each read is atomic. The allocated bytes are the bytes that each
   capability counted at its last collection or statistics report. */
uint64_t aihc_rts_statistic(int64_t index) {
  AihcMachine *machine = &aihc_machine;
  switch ((AihcStatistic)index) {
  case AIHC_STATISTIC_GC_COUNT:
    return __atomic_load_n(&machine->gc_count, __ATOMIC_RELAXED);
  case AIHC_STATISTIC_MAJOR_GC_COUNT:
    return __atomic_load_n(&machine->gc_full_count, __ATOMIC_RELAXED);
  case AIHC_STATISTIC_ALLOCATED_BYTES: {
    uint64_t total = 0;
    uint64_t count =
        __atomic_load_n(&machine->capability_count, __ATOMIC_ACQUIRE);
    for (uint64_t each = 0; each < count; ++each) {
      total += __atomic_load_n(
          &machine->capabilities[each]->heap_allocated_bytes, __ATOMIC_RELAXED);
    }
    return total;
  }
  case AIHC_STATISTIC_MAX_LIVE_BYTES:
    return __atomic_load_n(&machine->heap_max_live_bytes, __ATOMIC_RELAXED);
  case AIHC_STATISTIC_PEAK_HEAP_BYTES:
    return __atomic_load_n(&machine->heap_peak_bytes, __ATOMIC_RELAXED);
  case AIHC_STATISTIC_GC_TIME_NS:
    return __atomic_load_n(&machine->gc_time_ns, __ATOMIC_RELAXED);
  case AIHC_STATISTIC_LIVE_BYTES:
    return __atomic_load_n(&machine->heap_live_bytes, __ATOMIC_RELAXED);
  case AIHC_STATISTIC_LAST_GENERATION:
    return __atomic_load_n(&machine->gc_last_generation, __ATOMIC_RELAXED);
  }
  return 0;
}
