#include "aihc_snapshot.h"

#include <inttypes.h>
#include <stdio.h>
#include <stdlib.h>

typedef struct {
  AihcValue **objects;
  uint64_t object_count;
  uint64_t object_capacity;
  uint64_t constructor_count;
  const AihcSnapshotConstructor *constructors;
  uint64_t function_count;
  const AihcSnapshotFunction *functions;
} SnapshotState;

static void snapshot_fail(const char *message) {
  fprintf(stderr, "aihc snapshot: %s\n", message);
  exit(1);
}

static const AihcSnapshotConstructor *
find_constructor(const SnapshotState *state, uintptr_t info) {
  for (uint64_t index = 0; index < state->constructor_count; ++index) {
    if (state->constructors[index].info == info) {
      return &state->constructors[index];
    }
  }
  return NULL;
}

static const AihcSnapshotFunction *find_function(const SnapshotState *state,
                                                 uintptr_t info) {
  for (uint64_t index = 0; index < state->function_count; ++index) {
    if (state->functions[index].info == info) {
      return &state->functions[index];
    }
  }
  return NULL;
}

static uint64_t location_for_object(SnapshotState *state, AihcValue *object) {
  for (uint64_t index = 0; index < state->object_count; ++index) {
    if (state->objects[index] == object) {
      return index;
    }
  }
  if (state->object_count == state->object_capacity) {
    uint64_t capacity =
        state->object_capacity == 0 ? 8 : state->object_capacity * 2;
    AihcValue **objects = realloc(state->objects, sizeof(*objects) * capacity);
    if (objects == NULL) {
      snapshot_fail("out of memory");
    }
    state->objects = objects;
    state->object_capacity = capacity;
  }
  uint64_t location = state->object_count++;
  state->objects[location] = object;
  return location;
}

static void print_scalar(AihcSlot value, AihcSnapshotRep rep) {
  union {
    uint32_t bits;
    float value;
  } float_value = {.bits = (uint32_t)value};
  union {
    uint64_t bits;
    double value;
  } double_value = {.bits = (uint64_t)value};

  switch (rep) {
  case AIHC_SNAPSHOT_INT:
  case AIHC_SNAPSHOT_INT64:
    printf("%" PRId64, (int64_t)value);
    return;
  case AIHC_SNAPSHOT_INT8:
    printf("%" PRId8, (int8_t)value);
    return;
  case AIHC_SNAPSHOT_INT16:
    printf("%" PRId16, (int16_t)value);
    return;
  case AIHC_SNAPSHOT_INT32:
    printf("%" PRId32, (int32_t)value);
    return;
  case AIHC_SNAPSHOT_WORD:
  case AIHC_SNAPSHOT_WORD64:
    printf("%" PRIu64, (uint64_t)value);
    return;
  case AIHC_SNAPSHOT_WORD8:
    printf("%" PRIu8, (uint8_t)value);
    return;
  case AIHC_SNAPSHOT_WORD16:
    printf("%" PRIu16, (uint16_t)value);
    return;
  case AIHC_SNAPSHOT_WORD32:
    printf("%" PRIu32, (uint32_t)value);
    return;
  case AIHC_SNAPSHOT_ADDR:
    printf("0x%" PRIxPTR, (uintptr_t)value);
    return;
  case AIHC_SNAPSHOT_FLOAT:
    printf("%.9g", (double)float_value.value);
    return;
  case AIHC_SNAPSHOT_DOUBLE:
    printf("%.17g", double_value.value);
    return;
  case AIHC_SNAPSHOT_POINTER:
    snapshot_fail("attempted to print a pointer as a scalar");
  }
  snapshot_fail("unknown runtime representation");
}

/* The kind of an object as a snapshot shows it. An evaluated thunk keeps
   its thunk table with bit zero, and field zero is its value, so it shows as
   an indirection. A claimed thunk names its owner there instead: a thread
   record or a blackhole queue. */
static AihcObjectKind snapshot_kind(const AihcValue *object) {
  AihcObjectKind kind = aihc_value_kind(object);
  if (kind == AIHC_OBJECT_BLACKHOLE) {
    const AihcValue *word = (const AihcValue *)(uintptr_t)object->fields[0];
    AihcObjectKind owner = aihc_value_info_table(word)->object_kind;
    if (owner != AIHC_OBJECT_THREAD && owner != AIHC_OBJECT_BLACKHOLE_QUEUE) {
      return AIHC_OBJECT_INDIRECTION;
    }
  }
  return kind;
}

static void discover_value(SnapshotState *state, AihcSlot slot,
                           AihcSnapshotRep rep);

static void discover_fields(SnapshotState *state, const AihcSlot *fields,
                            uint64_t count, uint64_t rep_count,
                            const AihcSnapshotRep *field_reps) {
  if (count > rep_count) {
    snapshot_fail("node contains more fields than its descriptor");
  }
  for (uint64_t index = 0; index < count; ++index) {
    discover_value(state, fields[index], field_reps[index]);
  }
}

static void discover_object(SnapshotState *state, AihcValue *object) {
  uint64_t previous_count = state->object_count;
  location_for_object(state, object);
  if (previous_count == state->object_count) {
    return;
  }

  AihcObjectKind kind = snapshot_kind(object);
  switch (kind) {
  case AIHC_OBJECT_NODE:
  case AIHC_OBJECT_PARTIAL_CONSTRUCTOR: {
    const AihcSnapshotConstructor *constructor =
        find_constructor(state, aihc_value_info(object));
    if (constructor == NULL) {
      snapshot_fail("constructor descriptor is missing");
    }
    uint64_t count = kind == AIHC_OBJECT_NODE ? constructor->field_count
                                              : aihc_value_count(object);
    const AihcSlot *fields = kind == AIHC_OBJECT_NODE
                                 ? aihc_value_fields_const(object)
                                 : aihc_partial_fields_const(object);
    discover_fields(state, fields, count, constructor->field_count,
                    constructor->field_reps);
    return;
  }
  case AIHC_OBJECT_CLOSURE:
  case AIHC_OBJECT_THUNK: {
    const AihcSnapshotFunction *function =
        find_function(state, aihc_value_info(object));
    if (function == NULL) {
      snapshot_fail("function descriptor is missing");
    }
    /* Field zero of a thunk is its owner word, not a free variable. */
    uint64_t skipped = kind == AIHC_OBJECT_THUNK ? 1 : 0;
    uint64_t count = aihc_value_count(object) - skipped;
    discover_fields(state, aihc_value_fields_const(object) + skipped, count,
                    function->parameter_count, function->parameter_reps);
    return;
  }
  case AIHC_OBJECT_INDIRECTION:
    discover_value(state, object->fields[0], AIHC_SNAPSHOT_POINTER);
    return;
  case AIHC_OBJECT_ARRAY: {
    uint64_t count = object->fields[0];
    const AihcSlot *elements = object->fields + 1;
    for (uint64_t index = 0; index < count; ++index) {
      discover_value(state, elements[index], AIHC_SNAPSHOT_POINTER);
    }
    return;
  }
  case AIHC_OBJECT_BLACKHOLE:
  case AIHC_OBJECT_THREAD:
    return;
  default:
    snapshot_fail("unknown heap object tag");
  }
}

static void discover_value(SnapshotState *state, AihcSlot slot,
                           AihcSnapshotRep rep) {
  if (rep == AIHC_SNAPSHOT_POINTER && slot != 0) {
    discover_object(state, (AihcValue *)slot);
  }
}

static void print_value(SnapshotState *state, AihcSlot slot,
                        AihcSnapshotRep rep) {
  if (rep != AIHC_SNAPSHOT_POINTER) {
    print_scalar(slot, rep);
    return;
  }
  if (slot == 0) {
    fputs("<null>", stdout);
    return;
  }
  printf("@%" PRIu64, location_for_object(state, (AihcValue *)slot));
}

static void print_fields(SnapshotState *state, const AihcSlot *fields,
                         uint64_t count, uint64_t rep_count,
                         const AihcSnapshotRep *field_reps) {
  if (count > rep_count) {
    snapshot_fail("node contains more fields than its descriptor");
  }
  for (uint64_t index = 0; index < count; ++index) {
    putchar(' ');
    print_value(state, fields[index], field_reps[index]);
  }
}

static void print_object(SnapshotState *state, const AihcValue *object) {
  AihcObjectKind kind = snapshot_kind(object);
  switch (kind) {
  case AIHC_OBJECT_NODE:
  case AIHC_OBJECT_PARTIAL_CONSTRUCTOR: {
    const AihcSnapshotConstructor *constructor =
        find_constructor(state, aihc_value_info(object));
    if (constructor == NULL) {
      snapshot_fail("constructor descriptor is missing");
    }
    fputs("C", stdout);
    fputs(constructor->name, stdout);
    uint64_t count;
    const AihcSlot *fields;
    if (kind == AIHC_OBJECT_PARTIAL_CONSTRUCTOR) {
      /* The shared info table names the saturated width, so the slots still
         outstanding are what it has yet to be given. */
      printf("/%" PRIu64,
             aihc_partial_total(object) - aihc_partial_applied(object));
      count = aihc_value_count(object);
      fields = aihc_partial_fields_const(object);
    } else {
      count = constructor->field_count;
      fields = aihc_value_fields_const(object);
    }
    print_fields(state, fields, count, constructor->field_count,
                 constructor->field_reps);
    return;
  }
  case AIHC_OBJECT_CLOSURE:
  case AIHC_OBJECT_THUNK: {
    const AihcSnapshotFunction *function =
        find_function(state, aihc_value_info(object));
    if (function == NULL) {
      snapshot_fail("function descriptor is missing");
    }
    uint64_t skipped = 0;
    if (kind == AIHC_OBJECT_CLOSURE) {
      printf("P%s/%" PRIu64, function->name, aihc_value_arity(object));
    } else {
      printf("F%s", function->name);
      /* Field zero of a thunk is its owner word, not a free variable. */
      skipped = 1;
    }
    print_fields(state, aihc_value_fields_const(object) + skipped,
                 aihc_value_count(object) - skipped, function->parameter_count,
                 function->parameter_reps);
    return;
  }
  case AIHC_OBJECT_INDIRECTION:
    fputs("Indirection ", stdout);
    print_value(state, object->fields[0], AIHC_SNAPSHOT_POINTER);
    return;
  case AIHC_OBJECT_ARRAY: {
    uint64_t count = object->fields[0];
    const AihcSlot *elements = object->fields + 1;
    fputs("Array#[", stdout);
    for (uint64_t index = 0; index < count; ++index) {
      if (index != 0) {
        fputs(", ", stdout);
      }
      print_value(state, elements[index], AIHC_SNAPSHOT_POINTER);
    }
    putchar(']');
    return;
  }
  case AIHC_OBJECT_BLACKHOLE:
    fputs("<blackhole>", stdout);
    return;
  case AIHC_OBJECT_THREAD:
    fputs("ThreadId#", stdout);
    return;
  default:
    snapshot_fail("unknown heap object tag");
  }
}

void aihc_snapshot_dump(uint64_t result_count, const AihcSlot *results,
                        const AihcSnapshotRep *result_reps,
                        uint64_t allocated_bytes, uint64_t constructor_count,
                        const AihcSnapshotConstructor *constructors,
                        uint64_t function_count,
                        const AihcSnapshotFunction *functions) {
  SnapshotState state = {
      .constructor_count = constructor_count,
      .constructors = constructors,
      .function_count = function_count,
      .functions = functions,
  };

  for (uint64_t index = 0; index < result_count; ++index) {
    discover_value(&state, results[index], result_reps[index]);
  }

  fputs("return: ", stdout);
  if (result_count == 0) {
    fputs("()", stdout);
  } else if (result_count == 1) {
    print_value(&state, results[0], result_reps[0]);
  } else {
    putchar('(');
    for (uint64_t index = 0; index < result_count; ++index) {
      if (index != 0) {
        fputs(", ", stdout);
      }
      print_value(&state, results[index], result_reps[index]);
    }
    putchar(')');
  }

  if (state.object_count == 0) {
    fputs("\nheap: []\n", stdout);
  } else {
    fputs("\nheap:\n", stdout);
    for (uint64_t location = 0; location < state.object_count; ++location) {
      printf("  @%" PRIu64 " = ", location);
      print_object(&state, state.objects[location]);
      putchar('\n');
    }
  }
  printf("allocated bytes: %" PRIu64 "\n", allocated_bytes);
  free(state.objects);
}

/* The replay collector of a program with forced collections. A block refill
   does not move an object, so this function collects first. The arguments of
   the function are in the replay slots of the capability. */
const AihcResume *aihc_snapshot_collect_replay(AihcCapability *capability,
                                               uint64_t packed_words,
                                               const AihcSrt *srt,
                                               const AihcInfo *info) {
  AihcSlot roots[AIHC_REPLAY_ARGUMENT_LIMIT];
  uint64_t positions[AIHC_REPLAY_ARGUMENT_LIMIT];
  uint64_t root_count = 0;
  for (uint64_t index = AIHC_REPLAY_FIRST_ARGUMENT; index < info->field_count;
       ++index) {
    if (info->field_is_pointer != NULL && info->field_is_pointer[index]) {
      positions[root_count] = 1 + index - AIHC_REPLAY_FIRST_ARGUMENT;
      roots[root_count] = capability->replay_slots[positions[root_count]];
      ++root_count;
    }
  }
  aihc_gc_collect(capability, packed_words & ((UINT64_C(1) << 48) - 1),
                  root_count, roots, srt);
  for (uint64_t index = 0; index < root_count; ++index) {
    capability->replay_slots[positions[index]] = roots[index];
  }
  return aihc_heap_collect_replay(capability, packed_words, srt, info);
}
