/* The reference counts of a build with AIHC_REFERENCE_COUNTS. The compiled
   code changes the counts itself, and it calls this unit when a count gets to
   zero and for the rare operations. See docs/reference-counts.md.

   The counts are in shadow mode: an object whose count is zero gives up the
   references that it holds, but its memory stays until the collector frees
   it. */

#include "aihc_runtime_internal.h"

#include <stdio.h>
#include <stdlib.h>

#if defined(AIHC_REFERENCE_COUNTED)

extern const AihcInfo aihc_lir_ap_stack_info;

/* A build with AIHC_REFERENCE_COUNTS=check calls these for each operation. */
#if defined(AIHC_REFERENCE_COUNT_CHECKS)
#define AIHC_COUNT_NOTE(field) (++aihc_count_statistics.field)
#else
#define AIHC_COUNT_NOTE(field) ((void)0)
#endif

AihcCountStatistics aihc_count_statistics;

/* The dead objects whose references are not dropped yet. The drop of a long
   list thus needs no C stack. */
static AihcValue **aihc_count_dead;
static uint64_t aihc_count_dead_length;
static uint64_t aihc_count_dead_capacity;

static void aihc_count_push_dead(AihcValue *object) {
  if (aihc_count_dead_length == aihc_count_dead_capacity) {
    uint64_t capacity =
        aihc_count_dead_capacity == 0 ? 1024 : 2 * aihc_count_dead_capacity;
    AihcValue **grown =
        realloc(aihc_count_dead, capacity * sizeof(*aihc_count_dead));
    if (grown == NULL) {
      aihc_fail("out of memory");
    }
    aihc_count_dead = grown;
    aihc_count_dead_capacity = capacity;
  }
  aihc_count_dead[aihc_count_dead_length++] = object;
}

static void aihc_count_wrong(const char *operation, const AihcValue *object) {
  if (aihc_count_statistics.wrong++ < 20) {
    const AihcInfo *info = aihc_value_info_table(object);
    fprintf(stderr,
            "aihc: wrong reference count: %s of a dead object %p, info %p, "
            "kind %u, fields %u\n",
            operation, (const void *)object, (const void *)info,
            (unsigned)info->object_kind, (unsigned)info->field_count);
    if (getenv("AIHC_REFERENCE_COUNT_ABORT") != NULL) {
      abort();
    }
  }
}

static void aihc_count_drop_later(AihcSlot slot) {
  if (!aihc_is_counted(slot)) {
    return;
  }
  AihcValue *object = (AihcValue *)(uintptr_t)slot;
  AihcSlot *count = aihc_count_of(object);
#if defined(AIHC_REFERENCE_COUNT_CHECKS)
  if (*count < AIHC_COUNT_ONE) {
    aihc_count_wrong("drop of a field", object);
    return;
  }
#endif
  AIHC_COUNT_NOTE(cascade_drops);
  *count -= AIHC_COUNT_ONE;
  if (*count < AIHC_COUNT_ONE) {
    aihc_count_push_dead(object);
  }
}

/* The value of an evaluated thunk, or zero. */
static AihcSlot aihc_count_thunk_value(const AihcValue *thunk) {
  if ((thunk->header & AIHC_HEADER_EVALUATING) == 0) {
    return 0;
  }
  AihcSlot word = thunk->fields[0];
  AihcObjectKind kind = aihc_value_kind(aihc_untag(word));
  return kind == AIHC_OBJECT_THREAD || kind == AIHC_OBJECT_BLACKHOLE_QUEUE
             ? 0
             : word;
}

/* Visit each reference that an object holds. */
static void aihc_count_visit(AihcValue *object, void (*visit)(AihcSlot),
                             int entered) {
  const AihcInfo *info = aihc_value_info_table(object);
  switch (info->object_kind) {
  case AIHC_OBJECT_NODE:
  case AIHC_OBJECT_CLOSURE:
    for (uint64_t index = 0; index < info->field_count; ++index) {
      if (info->field_is_pointer[index]) {
        visit(object->fields[index]);
      }
    }
    return;
  case AIHC_OBJECT_PARTIAL_CONSTRUCTOR: {
    const AihcSlot *fields = aihc_partial_fields_const(object);
    uint64_t applied = aihc_partial_applied(object);
    for (uint64_t index = 0; index < applied; ++index) {
      if (info->field_is_pointer[index]) {
        visit(fields[index]);
      }
    }
    return;
  }
  case AIHC_OBJECT_THUNK: {
    AihcSlot value = aihc_count_thunk_value(object);
    if (value != 0) {
      visit(value);
      return;
    }
    /* The free variables of an entered thunk moved into the evaluation. The
       frames of a frozen evaluation have no counts. */
    if (entered || info == &aihc_lir_ap_stack_info) {
      return;
    }
    for (uint64_t index = 1; index < info->field_count; ++index) {
      if (info->field_is_pointer[index]) {
        visit(object->fields[index]);
      }
    }
    return;
  }
  case AIHC_OBJECT_INDIRECTION:
    visit(object->fields[0]);
    return;
  case AIHC_OBJECT_ARRAY: {
    uint64_t length = aihc_array_length(object);
    for (uint64_t index = 0; index < length; ++index) {
      visit(object->fields[1 + index]);
    }
    return;
  }
  case AIHC_OBJECT_MVAR: {
    const AihcMVar *mvar = (const AihcMVar *)object;
    if (mvar->full) {
      visit(mvar->value);
    }
    return;
  }
  default:
    return;
  }
}

/* The count of an object got to zero. The object gives up its references. */
void aihc_count_zero(AihcValue *object) {
  uint64_t start = aihc_count_dead_length;
  for (;;) {
    AihcSlot *count = aihc_count_of(object);
    int entered = (*count & AIHC_COUNT_ENTERED) != 0;
    *count = 0;
    AIHC_COUNT_NOTE(frees);
    aihc_count_visit(object, aihc_count_drop_later, entered);
    if (aihc_count_dead_length == start) {
      return;
    }
    object = aihc_count_dead[--aihc_count_dead_length];
  }
}

/* Consume a reference to an object whose fields the caller copied. */
void aihc_count_open_all(AihcValue *object) {
  if (!aihc_is_counted((AihcSlot)(uintptr_t)object)) {
    return;
  }
  AihcSlot *count = aihc_count_of(object);
#if defined(AIHC_REFERENCE_COUNT_CHECKS)
  aihc_count_checked_open(object);
#endif
  if (*count == AIHC_COUNT_ONE) {
    *count = 0;
    return;
  }
  *count -= AIHC_COUNT_ONE;
  aihc_count_visit(object, aihc_count_dup_checked, 0);
}

/* Drop what a frame holds. Field zero is the parent frame. */
void aihc_count_drop_frame(AihcValue *frame) {
  const AihcInfo *info = aihc_value_info_table(frame);
  for (uint64_t index = 1; index < info->field_count; ++index) {
    if (info->field_is_pointer[index]) {
      aihc_count_drop_checked(aihc_value_fields(frame)[index]);
    }
  }
}

/* Keep what a frame holds for ever: a copy of the frame can run again. */
void aihc_count_stick_frame(AihcValue *frame) {
  const AihcInfo *info = aihc_value_info_table(frame);
  for (uint64_t index = 1; index < info->field_count; ++index) {
    if (info->field_is_pointer[index]) {
      aihc_count_stick(aihc_value_fields(frame)[index]);
    }
  }
}

void aihc_count_stick_object(AihcValue *object) {
  aihc_count_stick((AihcSlot)(uintptr_t)object);
}

/* A second evaluation enters a thunk whose free variables moved out. */
void aihc_count_reenter(AihcValue *thunk) {
  AIHC_COUNT_NOTE(reentries);
  aihc_count_visit(thunk, aihc_count_dup_checked, 0);
}

/* Consume a reference to an evaluated thunk or an indirection, and own its
   value. The compiled code calls this only in a build with checks, and for
   the cases that are not inline. */
void aihc_count_follow(AihcValue *thunk, AihcSlot value) {
  if (!aihc_is_counted((AihcSlot)(uintptr_t)thunk)) {
    aihc_count_dup_checked(value);
    return;
  }
  AihcSlot *count = aihc_count_of(thunk);
#if defined(AIHC_REFERENCE_COUNT_CHECKS)
  if (*count < AIHC_COUNT_ONE) {
    aihc_count_wrong("evaluation", thunk);
    aihc_count_dup_checked(value);
    return;
  }
#endif
  AIHC_COUNT_NOTE(follows);
  if (*count < 2 * AIHC_COUNT_ONE) {
    *count = 0;
    AIHC_COUNT_NOTE(frees);
    return;
  }
  *count -= AIHC_COUNT_ONE;
  aihc_count_dup_checked(value);
}

/* An evaluation starts. The thunk keeps the reference of the evaluation. */
void aihc_count_enter(AihcValue *thunk) {
  if (!aihc_is_counted((AihcSlot)(uintptr_t)thunk)) {
    return;
  }
  AihcSlot *count = aihc_count_of(thunk);
#if defined(AIHC_REFERENCE_COUNT_CHECKS)
  if (*count < AIHC_COUNT_ONE) {
    aihc_count_wrong("evaluation", thunk);
  }
#endif
  AIHC_COUNT_NOTE(enters);
  if ((*count & AIHC_COUNT_ENTERED) != 0) {
    aihc_count_reenter(thunk);
  } else {
    *count |= AIHC_COUNT_ENTERED;
  }
}

/* An evaluation starts, and it makes no update. */
void aihc_count_enter_single(AihcValue *thunk) {
  aihc_count_enter(thunk);
  aihc_count_drop_checked((AihcSlot)(uintptr_t)thunk);
}

/* An evaluation ends. The result is one when no other reference to the thunk
   exists: then the thunk needs no update, and the result moves to the parent
   frame. Otherwise the thunk gets one more reference to the result. */
int64_t aihc_count_update(AihcValue *thunk, AihcSlot result) {
  if (!aihc_is_counted((AihcSlot)(uintptr_t)thunk)) {
    AIHC_COUNT_NOTE(static_updates);
    aihc_count_dup_checked(result);
    return 0;
  }
  AihcSlot *count = aihc_count_of(thunk);
#if defined(AIHC_REFERENCE_COUNT_CHECKS)
  if (*count < AIHC_COUNT_ONE) {
    aihc_count_wrong("update", thunk);
    aihc_count_dup_checked(result);
    return 0;
  }
#endif
  if (*count < 2 * AIHC_COUNT_ONE) {
    *count = 0;
    AIHC_COUNT_NOTE(frees);
    AIHC_COUNT_NOTE(unique_updates);
    return 1;
  }
  AIHC_COUNT_NOTE(shared_updates);
  *count -= AIHC_COUNT_ONE;
  aihc_count_dup_checked(result);
  return 0;
}

/* The array operations. The compiled code calls them before a copy or a
   shrink, and after the initialization of a new array. */
void aihc_count_copy_elements(const AihcValue *source, uint64_t source_offset,
                              AihcValue *target, uint64_t target_offset,
                              uint64_t count) {
  source = aihc_untag_pointer((AihcValue *)(uintptr_t)source);
  target = aihc_untag_pointer(target);
  if (source_offset > aihc_array_length(source) ||
      count > aihc_array_length(source) - source_offset ||
      target_offset > aihc_array_length(target) ||
      count > aihc_array_length(target) - target_offset) {
    return;
  }
  for (uint64_t index = 0; index < count; ++index) {
    aihc_count_dup_checked(source->fields[1 + source_offset + index]);
  }
  for (uint64_t index = 0; index < count; ++index) {
    aihc_count_drop_checked(target->fields[1 + target_offset + index]);
  }
}

void aihc_count_drop_elements(const AihcValue *array, uint64_t first) {
  array = aihc_untag_pointer((AihcValue *)(uintptr_t)array);
  uint64_t length = aihc_array_length(array);
  for (uint64_t index = first; index < length; ++index) {
    aihc_count_drop_checked(array->fields[1 + index]);
  }
}

void aihc_count_dup_elements(const AihcValue *array) {
  array = aihc_untag_pointer((AihcValue *)(uintptr_t)array);
  uint64_t length = aihc_array_length(array);
  for (uint64_t index = 0; index < length; ++index) {
    aihc_count_dup_checked(array->fields[1 + index]);
  }
}

/* The operations of a build with checks. */
void aihc_count_checked_dup(AihcValue *object) {
  if (*aihc_count_of(object) < AIHC_COUNT_ONE) {
    aihc_count_wrong("dup", object);
    return;
  }
  AIHC_COUNT_NOTE(dups);
  aihc_count_dup((AihcSlot)(uintptr_t)object);
}

void aihc_count_checked_drop(AihcValue *object) {
  if (*aihc_count_of(object) < AIHC_COUNT_ONE) {
    aihc_count_wrong("drop", object);
    return;
  }
  AIHC_COUNT_NOTE(drops);
  aihc_count_drop((AihcSlot)(uintptr_t)object);
}

void aihc_count_checked_open(AihcValue *object) {
  AihcSlot count = *aihc_count_of(object);
  if (count < AIHC_COUNT_ONE) {
    aihc_count_wrong("open", object);
    return;
  }
  AIHC_COUNT_NOTE(opens);
  if (count == AIHC_COUNT_ONE) {
    AIHC_COUNT_NOTE(unique_opens);
    AIHC_COUNT_NOTE(frees);
  }
}

void aihc_count_dup_checked(AihcSlot slot) {
#if defined(AIHC_REFERENCE_COUNT_CHECKS)
  if (aihc_is_counted(slot)) {
    aihc_count_checked_dup((AihcValue *)(uintptr_t)slot);
  }
#else
  aihc_count_dup(slot);
#endif
}

void aihc_count_drop_checked(AihcSlot slot) {
#if defined(AIHC_REFERENCE_COUNT_CHECKS)
  if (aihc_is_counted(slot)) {
    aihc_count_checked_drop((AihcValue *)(uintptr_t)slot);
  }
#else
  aihc_count_drop(slot);
#endif
}

#if defined(AIHC_REFERENCE_COUNT_CHECKS)
/* The address of the program, to give an info table as a symbol address. */
#if defined(__APPLE__)
extern const char _mh_execute_header[];
#define AIHC_PROGRAM_START _mh_execute_header
#else
extern const char __executable_start[];
#define AIHC_PROGRAM_START __executable_start
#endif

/* The leaked objects by info table, in a table with open addresses. */
#define AIHC_COUNT_LEAK_TABLE 16384
static struct {
  const AihcInfo *info;
  uint64_t objects;
} aihc_count_leaks[AIHC_COUNT_LEAK_TABLE];

static void aihc_count_note_leak(const AihcInfo *info) {
  uint64_t slot = ((uintptr_t)info >> 3) % AIHC_COUNT_LEAK_TABLE;
  for (uint64_t probe = 0; probe < AIHC_COUNT_LEAK_TABLE; ++probe) {
    if (aihc_count_leaks[slot].info == NULL ||
        aihc_count_leaks[slot].info == info) {
      aihc_count_leaks[slot].info = info;
      ++aihc_count_leaks[slot].objects;
      return;
    }
    slot = (slot + 1) % AIHC_COUNT_LEAK_TABLE;
  }
}
#endif

/* A dead object of a nursery, after a minor collection. An object that the
   counts did not free is a leak: a cycle, or a reference that the runtime
   does not count. */
void aihc_count_note_dead(const AihcValue *object, uint64_t words) {
#if defined(AIHC_REFERENCE_COUNT_CHECKS)
  AihcSlot count = *aihc_count_of(object);
  AihcObjectKind kind = aihc_value_kind(object);
  aihc_count_statistics.dead_words += words;
  ++aihc_count_statistics.dead_objects;
  if (count < AIHC_COUNT_ONE) {
    return;
  }
  if (count >= AIHC_COUNT_STICKY) {
    aihc_count_statistics.sticky_words += words;
    return;
  }
  ++aihc_count_statistics.leaked_objects;
  aihc_count_note_leak(aihc_value_info_table(object));
  aihc_count_statistics.leaked_words[kind < 32 ? kind : 31] += words;
#else
  (void)object;
  (void)words;
#endif
}

void aihc_count_report(void) {
#if defined(AIHC_REFERENCE_COUNT_CHECKS)
  const char *path = getenv("AIHC_REFERENCE_COUNT_REPORT");
  if (path == NULL) {
    return;
  }
  FILE *file = fopen(path, "w");
  if (file == NULL) {
    return;
  }
  const AihcCountStatistics *s = &aihc_count_statistics;
#define AIHC_COUNT_LINE(field)                                                 \
  fprintf(file, "%s %llu\n", #field, (unsigned long long)s->field)
  AIHC_COUNT_LINE(wrong);
  AIHC_COUNT_LINE(dups);
  AIHC_COUNT_LINE(drops);
  AIHC_COUNT_LINE(cascade_drops);
  AIHC_COUNT_LINE(opens);
  AIHC_COUNT_LINE(unique_opens);
  AIHC_COUNT_LINE(enters);
  AIHC_COUNT_LINE(reentries);
  AIHC_COUNT_LINE(follows);
  AIHC_COUNT_LINE(unique_updates);
  AIHC_COUNT_LINE(shared_updates);
  AIHC_COUNT_LINE(static_updates);
  AIHC_COUNT_LINE(frees);
  AIHC_COUNT_LINE(dead_objects);
  AIHC_COUNT_LINE(dead_words);
  AIHC_COUNT_LINE(sticky_words);
  AIHC_COUNT_LINE(leaked_objects);
#undef AIHC_COUNT_LINE
  for (unsigned kind = 0; kind < 32; ++kind) {
    if (s->leaked_words[kind] != 0) {
      fprintf(file, "leaked_words kind %u %llu\n", kind,
              (unsigned long long)s->leaked_words[kind]);
    }
  }
  for (uint64_t slot = 0; slot < AIHC_COUNT_LEAK_TABLE; ++slot) {
    if (aihc_count_leaks[slot].info != NULL) {
      fprintf(file, "leak_info 0x%llx %llu\n",
              (unsigned long long)((const char *)aihc_count_leaks[slot].info -
                                   AIHC_PROGRAM_START),
              (unsigned long long)aihc_count_leaks[slot].objects);
    }
  }
  fclose(file);
#endif
}

#else

/* ISO C does not permit an empty translation unit. */
typedef int AihcNoReferenceCounts;

#endif
