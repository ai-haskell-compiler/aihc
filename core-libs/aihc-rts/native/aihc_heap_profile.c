/* The heap profile of the RTS options -hT and -hi. See "Heap profile" in
   docs/native-runtime-objects.md.

   A census counts the bytes of the live heap objects. The collector takes
   a census at the end of a full collection, when the census interval
   (-i<seconds>, 0.1 seconds by default) ended since the last census. When
   the interval ends, the next collection is a full collection, so the
   census comes at the next collection after the interval. A full
   collection runs a whole gen2 cycle, thus each heap object that the
   census sees is live at that time. See aihc_heap_census in aihc_gc.c.

   -hT puts the objects into one band for each object kind. -hi puts them
   into one band for each info table. -he puts them into one band for each
   era, which the era word of each object gives. Only a program built with
   --profile has era words. See docs/aihc-manual/src/developers/
   heap-eras.md. The band of an info table has the
   name of its function or constructor when the unit of the table was built
   with --profile, because such a table names a cost-centre descriptor
   after its byte fields. The band of another table has the object kind
   and the address of the table.

   The profile is a file in the GHC .hp format. Each census writes one
   sample to the file at once, so hp2ps and eventlog2html can read a
   profile of a program that still runs. */

/* snprintf, strtod, and the stdio functions need no feature macro, but
   ctime_r and localtime_r need the POSIX level under -std=c11. */
// NOLINTNEXTLINE(bugprone-reserved-identifier)
#define _POSIX_C_SOURCE 200809L

#include "aihc_runtime.h"
#include "aihc_runtime_internal.h"

#include <stdint.h>
#include <stdlib.h>
#include <string.h>

int aihc_heap_profile_mode;
int aihc_memory_log_enabled;

#if !defined(__wasm__)

#include <inttypes.h>
#include <stdio.h>
#include <time.h>

/* The readable segments of the image that a name lookup examines. */
#define AIHC_HEAP_PROFILE_MAX_RANGES 32
/* The default census interval: 0.1 seconds, as in GHC. */
#define AIHC_HEAP_PROFILE_DEFAULT_INTERVAL_NS UINT64_C(100000000)
/* The object kinds that -hT gives a band. A kind above the last one goes
   to the band of unknown objects. */
#define AIHC_HEAP_PROFILE_KINDS 32U

static uint64_t aihc_heap_profile_interval_ns =
    AIHC_HEAP_PROFILE_DEFAULT_INTERVAL_NS;
static char *aihc_heap_profile_stem;
static FILE *aihc_heap_profile_file;
/* The time of the start of the profile, and of the last census. The
   profile starts when the option parser reads -h, before the machine
   starts. */
static uint64_t aihc_heap_profile_start_ns;
static uint64_t aihc_heap_profile_last_ns;
/* The exit of the program can come while a worker collects. The lock
   keeps the last sample and the close of the file apart from a census,
   and a census after the close writes nothing. */
static int aihc_heap_profile_lock;
static int aihc_heap_profile_finished;

static uintptr_t aihc_heap_profile_range_starts[AIHC_HEAP_PROFILE_MAX_RANGES];
static uintptr_t aihc_heap_profile_range_ends[AIHC_HEAP_PROFILE_MAX_RANGES];
static size_t aihc_heap_profile_range_count;
static int aihc_heap_profile_ranges_read;

/* The bytes of each kind in the running census of -hT. */
static uint64_t aihc_heap_profile_kind_bytes[AIHC_HEAP_PROFILE_KINDS + 1];

/* The bytes of each info table in the running census of -hi: an open
   address table with linear probes, keyed by the address of the table. */
typedef struct {
  const AihcInfo *info;
  uint64_t bytes;
} AihcHeapProfileEntry;

static AihcHeapProfileEntry *aihc_heap_profile_entries;

/* The bytes of each era in the running census of -he: an open address
   table with linear probes, keyed by the era. A slot with zero bytes is
   free, because each object has one word or more. */
typedef struct {
  uint64_t era;
  uint64_t bytes;
} AihcHeapProfileEra;

static AihcHeapProfileEra *aihc_heap_profile_eras;
/* Zero or a power of two. */
static size_t aihc_heap_profile_era_capacity;
static size_t aihc_heap_profile_era_count;
/* Zero or a power of two. */
static size_t aihc_heap_profile_capacity;
static size_t aihc_heap_profile_count_used;

/* One band of a sample: its name and its bytes. */
typedef struct {
  char *name;
  uint64_t bytes;
} AihcHeapProfileBand;

static const char *aihc_heap_profile_kind_name(unsigned kind) {
  switch (kind) {
  case AIHC_OBJECT_NODE:
    return "CONSTR";
  case AIHC_OBJECT_CLOSURE:
    return "FUN";
  case AIHC_OBJECT_THUNK:
    return "THUNK";
  case AIHC_OBJECT_PARTIAL_CONSTRUCTOR:
    return "CONSTR_PARTIAL";
  case AIHC_OBJECT_INDIRECTION:
    return "IND";
  case AIHC_OBJECT_BLACKHOLE:
    return "BLACKHOLE";
  case AIHC_OBJECT_ARRAY:
    return "MUT_ARR_PTRS";
  case AIHC_OBJECT_THREAD:
    return "TSO";
  case AIHC_OBJECT_RUNTIME:
    return "RUNTIME";
  case AIHC_OBJECT_TRANSACTION:
    return "TREC";
  case AIHC_OBJECT_TRANSACTION_WRITE:
    return "TREC_WRITE";
  case AIHC_OBJECT_TRANSACTION_TIMER:
    return "TREC_TIMER";
  case AIHC_OBJECT_MVAR:
    return "MVAR";
  case AIHC_OBJECT_MVAR_WAITER:
    return "MVAR_WAITER";
  case AIHC_OBJECT_BLACKHOLE_WAITER:
    return "BLACKHOLE_WAITER";
  case AIHC_OBJECT_BLACKHOLE_QUEUE:
    return "BLOCKING_QUEUE";
  case AIHC_OBJECT_STABLE_NAME:
    return "STABLE_NAME";
  case AIHC_OBJECT_BYTE_ARRAY:
    return "ARR_WORDS";
  case AIHC_OBJECT_IO_REQUEST:
    return "IO_REQUEST";
  case AIHC_OBJECT_IO_HANDLE:
    return "IO_HANDLE";
  case AIHC_OBJECT_WEAK:
    return "WEAK";
  default:
    return "UNKNOWN";
  }
}

/* The -hT band of an object. A continuation frame that control0# copied
   to the heap has its own band. A thunk that a thread evaluates is a
   blackhole. */
static unsigned aihc_heap_profile_kind_of(const AihcValue *object) {
  const AihcInfo *info = aihc_value_info_table(object);
  if (info->frame_kind != AIHC_FRAME_NONE) {
    return AIHC_HEAP_PROFILE_KINDS;
  }
  unsigned kind = aihc_value_kind(object);
  return kind < AIHC_HEAP_PROFILE_KINDS ? kind : AIHC_HEAP_PROFILE_KINDS - 1U;
}

static const char *aihc_heap_profile_band_name(unsigned band) {
  return band == AIHC_HEAP_PROFILE_KINDS ? "FRAME"
                                         : aihc_heap_profile_kind_name(band);
}

/* Whether the image holds the complete range. A name lookup reads only
   such a range, because a table without a descriptor has other data after
   its byte fields. */
static int aihc_heap_profile_in_image(uintptr_t address, size_t size) {
  if (!aihc_heap_profile_ranges_read) {
    aihc_heap_profile_range_count = aihc_host_image_ranges(
        aihc_heap_profile_range_starts, aihc_heap_profile_range_ends,
        AIHC_HEAP_PROFILE_MAX_RANGES);
    aihc_heap_profile_ranges_read = 1;
  }
  for (size_t index = 0; index < aihc_heap_profile_range_count; ++index) {
    uintptr_t start = aihc_heap_profile_range_starts[index];
    uintptr_t end = aihc_heap_profile_range_ends[index];
    if (address >= start && address < end && size <= end - address) {
      return 1;
    }
  }
  return 0;
}

/* The cost-centre descriptor that an info table names, or NULL. Only a
   table of a unit built with --profile names one, after its byte fields.
   A table with a next stage has that word there instead. The cost-centre
   profiler reads the descriptor of a frame in the same way. */
static const AihcCostCentre *
aihc_heap_profile_descriptor(const AihcInfo *info) {
  uintptr_t address = (uintptr_t)info;
  if ((address & (sizeof(uintptr_t) - 1)) != 0 ||
      !aihc_heap_profile_in_image(address,
                                  sizeof(AihcInfo) + sizeof(uintptr_t))) {
    return NULL;
  }
  if (info->object_kind == AIHC_OBJECT_PARTIAL_CONSTRUCTOR ||
      (info->object_kind == AIHC_OBJECT_CLOSURE &&
       info->remaining_arity >= 2)) {
    return NULL;
  }
  uintptr_t descriptor = *(const uintptr_t *)(address + sizeof(AihcInfo));
  if ((descriptor & (sizeof(uint64_t) - 1)) != 0 ||
      !aihc_heap_profile_in_image(descriptor, sizeof(AihcCostCentre))) {
    return NULL;
  }
  const AihcCostCentre *centre = (const AihcCostCentre *)descriptor;
  return centre->magic == AIHC_COST_CENTRE_MAGIC ? centre : NULL;
}

/* A copy of a text in a new buffer. A band name is one word in the .hp
   format, so the copy has an underscore for each space. */
static char *aihc_heap_profile_word(const char *text) {
  size_t length = strlen(text);
  char *copy = malloc(length + 1);
  if (copy == NULL) {
    aihc_fail("out of memory");
  }
  memcpy(copy, text, length + 1);
  for (size_t index = 0; index < length; ++index) {
    if (copy[index] == ' ' || copy[index] == '\t') {
      copy[index] = '_';
    }
  }
  return copy;
}

/* The -hi band name of an info table: the kind, the package, the module,
   and the name of a table with a descriptor or with an entry in the info
   table map. An entry with a known span adds the file and the span.
   Otherwise, the name is the kind and the address of the table. */
static char *aihc_heap_profile_info_name(const AihcInfo *info) {
  char buffer[1024];
  const char *kind = info->frame_kind != AIHC_FRAME_NONE
                         ? "FRAME"
                         : aihc_heap_profile_kind_name(info->object_kind);
  const AihcCostCentre *centre = aihc_heap_profile_descriptor(info);
  const AihcInfoSource *source = centre == NULL ? aihc_info_source(info) : NULL;
  if (centre != NULL) {
    (void)snprintf(buffer, sizeof(buffer), "%s:%s:%s:%s", kind, centre->package,
                   centre->module, centre->name);
  } else if (source != NULL) {
    char span[64];
    int length =
        snprintf(buffer, sizeof(buffer), "%s:%s:%s:%s", kind,
                 aihc_info_source_text(source, AIHC_INFO_SOURCE_PACKAGE),
                 aihc_info_source_text(source, AIHC_INFO_SOURCE_MODULE),
                 aihc_info_source_text(source, AIHC_INFO_SOURCE_NAME));
    if (aihc_info_source_span(source, span, sizeof(span)) > 0 && length > 0 &&
        (size_t)length < sizeof(buffer)) {
      (void)snprintf(buffer + length, sizeof(buffer) - (size_t)length, "@%s:%s",
                     aihc_info_source_text(source, AIHC_INFO_SOURCE_FILE),
                     span);
    }
  } else {
    (void)snprintf(buffer, sizeof(buffer), "%s@0x%" PRIxPTR, kind,
                   (uintptr_t)info);
  }
  return aihc_heap_profile_word(buffer);
}

static void aihc_heap_profile_entries_grow(void) {
  size_t capacity =
      aihc_heap_profile_capacity == 0 ? 1024 : 2 * aihc_heap_profile_capacity;
  AihcHeapProfileEntry *entries = calloc(capacity, sizeof(*entries));
  if (entries == NULL) {
    aihc_fail("out of memory");
  }
  for (size_t index = 0; index < aihc_heap_profile_capacity; ++index) {
    const AihcHeapProfileEntry *entry = &aihc_heap_profile_entries[index];
    if (entry->info == NULL) {
      continue;
    }
    size_t slot = ((uintptr_t)entry->info >> 3) & (capacity - 1);
    while (entries[slot].info != NULL) {
      slot = (slot + 1) & (capacity - 1);
    }
    entries[slot] = *entry;
  }
  free(aihc_heap_profile_entries);
  aihc_heap_profile_entries = entries;
  aihc_heap_profile_capacity = capacity;
}

static void aihc_heap_profile_add_info(const AihcInfo *info, uint64_t bytes) {
  if (2 * (aihc_heap_profile_count_used + 1) > aihc_heap_profile_capacity) {
    aihc_heap_profile_entries_grow();
  }
  size_t mask = aihc_heap_profile_capacity - 1;
  size_t slot = ((uintptr_t)info >> 3) & mask;
  while (aihc_heap_profile_entries[slot].info != NULL &&
         aihc_heap_profile_entries[slot].info != info) {
    slot = (slot + 1) & mask;
  }
  if (aihc_heap_profile_entries[slot].info == NULL) {
    aihc_heap_profile_entries[slot].info = info;
    ++aihc_heap_profile_count_used;
  }
  aihc_heap_profile_entries[slot].bytes += bytes;
}

static size_t aihc_heap_profile_era_slot(uint64_t era, size_t mask) {
  return (size_t)((era * UINT64_C(0x9e3779b97f4a7c15)) >> 32) & mask;
}

static void aihc_heap_profile_eras_grow(void) {
  size_t capacity = aihc_heap_profile_era_capacity == 0
                        ? 64
                        : 2 * aihc_heap_profile_era_capacity;
  AihcHeapProfileEra *eras = calloc(capacity, sizeof(*eras));
  if (eras == NULL) {
    aihc_fail("out of memory");
  }
  for (size_t index = 0; index < aihc_heap_profile_era_capacity; ++index) {
    const AihcHeapProfileEra *entry = &aihc_heap_profile_eras[index];
    if (entry->bytes == 0) {
      continue;
    }
    size_t slot = aihc_heap_profile_era_slot(entry->era, capacity - 1);
    while (eras[slot].bytes != 0) {
      slot = (slot + 1) & (capacity - 1);
    }
    eras[slot] = *entry;
  }
  free(aihc_heap_profile_eras);
  aihc_heap_profile_eras = eras;
  aihc_heap_profile_era_capacity = capacity;
}

static void aihc_heap_profile_add_era(uint64_t era, uint64_t bytes) {
  if (2 * (aihc_heap_profile_era_count + 1) > aihc_heap_profile_era_capacity) {
    aihc_heap_profile_eras_grow();
  }
  size_t mask = aihc_heap_profile_era_capacity - 1;
  size_t slot = aihc_heap_profile_era_slot(era, mask);
  while (aihc_heap_profile_eras[slot].bytes != 0 &&
         aihc_heap_profile_eras[slot].era != era) {
    slot = (slot + 1) & mask;
  }
  if (aihc_heap_profile_eras[slot].bytes == 0) {
    aihc_heap_profile_eras[slot].era = era;
    ++aihc_heap_profile_era_count;
  }
  aihc_heap_profile_eras[slot].bytes += bytes;
}

static int aihc_heap_profile_era_order(const void *left, const void *right) {
  uint64_t a = ((const AihcHeapProfileEra *)left)->era;
  uint64_t b = ((const AihcHeapProfileEra *)right)->era;
  return (a > b) - (a < b);
}

/* The option of the mode, for the JOB line. */
static const char *aihc_heap_profile_option(void) {
  switch (aihc_heap_profile_mode) {
  case AIHC_HEAP_PROFILE_BY_TYPE:
    return "-hT";
  case AIHC_HEAP_PROFILE_BY_ERA:
    return "-he";
  default:
    return "-hi";
  }
}

/* The default file is the program name with .hp added, in the current
   directory, as in GHC. -po<stem> gives the stem in place of the program
   name. */
static void aihc_heap_profile_open(void) {
  if (aihc_heap_profile_file != NULL) {
    return;
  }
  const char *stem = aihc_heap_profile_stem;
  if (stem == NULL) {
    const char *program = aihc_program_initial_name();
    if (program == NULL) {
      program = "aihc";
    }
    const char *base = strrchr(program, '/');
    stem = base == NULL ? program : base + 1;
  }
  size_t size = strlen(stem) + sizeof(".hp");
  char *path = malloc(size);
  if (path == NULL) {
    aihc_fail("out of memory");
  }
  (void)snprintf(path, size, "%s.hp", stem);
  aihc_heap_profile_file = fopen(path, "w");
  if (aihc_heap_profile_file == NULL) {
    fprintf(stderr, "aihc runtime: cannot write the heap profile %s\n", path);
    free(path);
    aihc_fail("cannot open the heap profile file");
  }
  free(path);
  const char *program = aihc_program_initial_name();
  time_t now = time(NULL);
  struct tm local;
  char date[64] = "";
  if (localtime_r(&now, &local) != NULL) {
    (void)strftime(date, sizeof(date), "%a %b %e %H:%M %Y", &local);
  }
  fprintf(aihc_heap_profile_file,
          "JOB \"%s +RTS %s -RTS\"\nDATE \"%s\"\nSAMPLE_UNIT \"seconds\"\n"
          "VALUE_UNIT \"bytes\"\n",
          program == NULL ? "aihc" : program, aihc_heap_profile_option(), date);
}

static double aihc_heap_profile_seconds(uint64_t now_ns) {
  return (double)(now_ns - aihc_heap_profile_start_ns) / 1e9;
}

static int aihc_heap_profile_compare(const void *left, const void *right) {
  return strcmp(((const AihcHeapProfileBand *)left)->name,
                ((const AihcHeapProfileBand *)right)->name);
}

/* Write the bands of a sample in the order of their names. Two tables can
   have the same name, for example two tables of one function, so the
   bytes of one name add up. */
static void aihc_heap_profile_write_bands(AihcHeapProfileBand *bands,
                                          size_t count) {
  qsort(bands, count, sizeof(*bands), aihc_heap_profile_compare);
  size_t index = 0;
  while (index < count) {
    uint64_t bytes = bands[index].bytes;
    size_t next = index + 1;
    while (next < count && strcmp(bands[next].name, bands[index].name) == 0) {
      bytes += bands[next].bytes;
      ++next;
    }
    fprintf(aihc_heap_profile_file, "%s\t%" PRIu64 "\n", bands[index].name,
            bytes);
    index = next;
  }
}

void aihc_heap_profile_request(const char *mode) {
  if (strcmp(mode, "T") == 0) {
    aihc_heap_profile_mode = AIHC_HEAP_PROFILE_BY_TYPE;
  } else if (strcmp(mode, "i") == 0) {
    aihc_heap_profile_mode = AIHC_HEAP_PROFILE_BY_INFO;
  } else if (strcmp(mode, "e") == 0) {
    /* Only the objects of a profile build have an era word. */
    if (AIHC_ERA_WORDS == 0) {
      aihc_fail("the RTS option -he needs a program built with aihc build "
                "--profile");
    }
    aihc_heap_profile_mode = AIHC_HEAP_PROFILE_BY_ERA;
  } else {
    aihc_fail("unknown heap profile in RTS option -h: use -hT, -hi, or -he");
  }
  aihc_heap_profile_start_ns = aihc_host_monotonic_ns();
  aihc_heap_profile_last_ns = aihc_heap_profile_start_ns;
}

void aihc_heap_profile_set_interval(const char *seconds) {
  char *end = NULL;
  double value = strtod(seconds, &end);
  if (*seconds == 0 || end == NULL || *end != 0 || !(value >= 0.0) ||
      value > 1e9) {
    aihc_fail("invalid census interval in RTS option -i");
  }
  aihc_heap_profile_interval_ns = (uint64_t)(value * 1e9);
}

/* The text belongs to the argument buffer, thus the runtime keeps a
   copy. */
void aihc_heap_profile_set_stem(const char *stem) {
  if (*stem == 0) {
    aihc_fail("missing file stem for RTS option -po");
  }
  size_t length = strlen(stem);
  char *copy = malloc(length + 1);
  if (copy == NULL) {
    aihc_fail("out of memory");
  }
  memcpy(copy, stem, length + 1);
  free(aihc_heap_profile_stem);
  aihc_heap_profile_stem = copy;
}

int aihc_heap_profile_due(void) {
  if (aihc_heap_profile_mode == AIHC_HEAP_PROFILE_NONE) {
    return 0;
  }
  if (__atomic_load_n(&aihc_heap_profile_finished, __ATOMIC_RELAXED)) {
    return 0;
  }
  uint64_t now = aihc_host_monotonic_ns();
  uint64_t last = __atomic_load_n(&aihc_heap_profile_last_ns, __ATOMIC_RELAXED);
  return now - last >= aihc_heap_profile_interval_ns;
}

static void aihc_heap_profile_acquire(void) {
  while (__atomic_exchange_n(&aihc_heap_profile_lock, 1, __ATOMIC_ACQUIRE)) {
    while (__atomic_load_n(&aihc_heap_profile_lock, __ATOMIC_RELAXED)) {
    }
  }
}

static void aihc_heap_profile_release(void) {
  __atomic_store_n(&aihc_heap_profile_lock, 0, __ATOMIC_RELEASE);
}

void aihc_heap_profile_begin(void) {
  memset(aihc_heap_profile_kind_bytes, 0, sizeof(aihc_heap_profile_kind_bytes));
  if (aihc_heap_profile_entries != NULL) {
    memset(aihc_heap_profile_entries, 0,
           aihc_heap_profile_capacity * sizeof(*aihc_heap_profile_entries));
  }
  aihc_heap_profile_count_used = 0;
  if (aihc_heap_profile_eras != NULL) {
    memset(aihc_heap_profile_eras, 0,
           aihc_heap_profile_era_capacity * sizeof(*aihc_heap_profile_eras));
  }
  aihc_heap_profile_era_count = 0;
}

void aihc_heap_profile_count(const AihcValue *object, uint64_t bytes) {
  if (aihc_heap_profile_mode == AIHC_HEAP_PROFILE_BY_TYPE) {
    aihc_heap_profile_kind_bytes[aihc_heap_profile_kind_of(object)] += bytes;
  } else if (aihc_heap_profile_mode == AIHC_HEAP_PROFILE_BY_ERA) {
    /* The era word is the last word of the object. */
    aihc_heap_profile_add_era(
        ((const AihcSlot *)object)[bytes / sizeof(AihcSlot) - 1], bytes);
  } else {
    aihc_heap_profile_add_info(aihc_value_info_table(object), bytes);
  }
}

void aihc_heap_profile_end(void) {
  aihc_heap_profile_acquire();
  if (aihc_heap_profile_finished) {
    aihc_heap_profile_release();
    return;
  }
  aihc_heap_profile_open();
  uint64_t now = aihc_host_monotonic_ns();
  __atomic_store_n(&aihc_heap_profile_last_ns, now, __ATOMIC_RELAXED);
  double seconds = aihc_heap_profile_seconds(now);
  fprintf(aihc_heap_profile_file, "BEGIN_SAMPLE %.2f\n", seconds);
  if (aihc_heap_profile_mode == AIHC_HEAP_PROFILE_BY_TYPE) {
    AihcHeapProfileBand bands[AIHC_HEAP_PROFILE_KINDS + 1];
    size_t count = 0;
    for (unsigned band = 0; band <= AIHC_HEAP_PROFILE_KINDS; ++band) {
      if (aihc_heap_profile_kind_bytes[band] != 0) {
        bands[count].name = (char *)aihc_heap_profile_band_name(band);
        bands[count].bytes = aihc_heap_profile_kind_bytes[band];
        ++count;
      }
    }
    aihc_heap_profile_write_bands(bands, count);
  } else if (aihc_heap_profile_mode == AIHC_HEAP_PROFILE_BY_ERA) {
    /* The bands of the eras are in the order of the eras. Each era has one
       entry, so no two bands have the same name. */
    AihcHeapProfileEra *eras =
        malloc((aihc_heap_profile_era_count + 1) * sizeof(*eras));
    if (eras == NULL) {
      aihc_fail("out of memory");
    }
    size_t count = 0;
    for (size_t index = 0; index < aihc_heap_profile_era_capacity; ++index) {
      if (aihc_heap_profile_eras[index].bytes != 0) {
        eras[count++] = aihc_heap_profile_eras[index];
      }
    }
    qsort(eras, count, sizeof(*eras), aihc_heap_profile_era_order);
    for (size_t index = 0; index < count; ++index) {
      fprintf(aihc_heap_profile_file, "%" PRIu64 "\t%" PRIu64 "\n",
              eras[index].era, eras[index].bytes);
    }
    free(eras);
  } else if (aihc_heap_profile_count_used != 0) {
    AihcHeapProfileBand *bands =
        malloc(aihc_heap_profile_count_used * sizeof(*bands));
    if (bands == NULL) {
      aihc_fail("out of memory");
    }
    size_t count = 0;
    for (size_t index = 0; index < aihc_heap_profile_capacity; ++index) {
      const AihcHeapProfileEntry *entry = &aihc_heap_profile_entries[index];
      if (entry->info != NULL) {
        bands[count].name = aihc_heap_profile_info_name(entry->info);
        bands[count].bytes = entry->bytes;
        ++count;
      }
    }
    aihc_heap_profile_write_bands(bands, count);
    for (size_t index = 0; index < count; ++index) {
      free(bands[index].name);
    }
    free(bands);
  }
  fprintf(aihc_heap_profile_file, "END_SAMPLE %.2f\n", seconds);
  /* A tool can read the profile of a program that still runs. */
  (void)fflush(aihc_heap_profile_file);
  aihc_heap_profile_release();
}

/* GHC ends the profile with an empty sample at the time of the exit. */
void aihc_heap_profile_finish(void) {
  if (aihc_heap_profile_mode == AIHC_HEAP_PROFILE_NONE) {
    return;
  }
  aihc_heap_profile_acquire();
  if (aihc_heap_profile_finished) {
    aihc_heap_profile_release();
    return;
  }
  aihc_heap_profile_open();
  double seconds = aihc_heap_profile_seconds(aihc_host_monotonic_ns());
  fprintf(aihc_heap_profile_file, "BEGIN_SAMPLE %.2f\nEND_SAMPLE %.2f\n",
          seconds, seconds);
  if (fclose(aihc_heap_profile_file) != 0) {
    aihc_fail("cannot write the heap profile");
  }
  aihc_heap_profile_file = NULL;
  __atomic_store_n(&aihc_heap_profile_finished, 1, __ATOMIC_RELAXED);
  aihc_heap_profile_release();
}

/* The memory log of the RTS option -om<file>. See "Memory accounts" in
   docs/native-runtime-objects.md.

   The end of each gen2 cycle writes one line with the memory accounts and
   the time since the option was read. The exit writes one more line. The
   counters are kept for the statistics in any case, so the log costs
   nothing between two cycles. The first line names the columns, and the
   columns are separated by tabs, so a plot program reads the file as it
   is. The end of a cycle holds the heap lock, and the exit can come while
   a worker collects, so the lock keeps the lines and the close apart. */

static FILE *aihc_memory_log_file;
static uint64_t aihc_memory_log_start_ns;
static int aihc_memory_log_lock;

void aihc_memory_log_request(const char *path) {
  if (*path == 0) {
    aihc_fail("missing file name for RTS option -om");
  }
  if (aihc_memory_log_file != NULL) {
    (void)fclose(aihc_memory_log_file);
  }
  aihc_memory_log_file = fopen(path, "w");
  if (aihc_memory_log_file == NULL) {
    fprintf(stderr, "aihc runtime: cannot write the memory log %s\n", path);
    aihc_fail("cannot open the memory log file");
  }
  fputs("seconds\tevent\tfull_gc_count\tresident_bytes\tmapped_bytes\t"
        "nursery_bytes\tgen1_bytes\tgen2_bytes\tlarge_bytes\tpinned_bytes\t"
        "stack_bytes\tcompact_bytes\tfree_bytes\tpinned_c_bytes\t"
        "gen2_slot_bytes\tlive_bytes\n",
        aihc_memory_log_file);
  aihc_memory_log_start_ns = aihc_host_monotonic_ns();
  aihc_memory_log_enabled = 1;
}

static void aihc_memory_log_acquire(void) {
  while (__atomic_exchange_n(&aihc_memory_log_lock, 1, __ATOMIC_ACQUIRE)) {
    while (__atomic_load_n(&aihc_memory_log_lock, __ATOMIC_RELAXED)) {
    }
  }
}

static void aihc_memory_log_release(void) {
  __atomic_store_n(&aihc_memory_log_lock, 0, __ATOMIC_RELEASE);
}

/* The caller holds the log lock, and the file is open. */
static void aihc_memory_log_line(const AihcMachine *machine,
                                 const char *event) {
  AihcMemoryAccounts accounts;
  aihc_memory_accounts(&accounts);
  const uint64_t *bytes = accounts.regions.bytes;
  double seconds =
      (double)(aihc_host_monotonic_ns() - aihc_memory_log_start_ns) / 1e9;
  fprintf(
      aihc_memory_log_file,
      "%.3f\t%s\t%" PRIu64 "\t%" PRIu64 "\t%" PRIu64 "\t%" PRIu64 "\t%" PRIu64
      "\t%" PRIu64 "\t%" PRIu64 "\t%" PRIu64 "\t%" PRIu64 "\t%" PRIu64
      "\t%" PRIu64 "\t%" PRIu64 "\t%" PRIu64 "\t%" PRIu64 "\n",
      seconds, event, machine == NULL ? UINT64_C(0) : machine->gc_full_count,
      aihc_host_resident_bytes(), accounts.regions.mapped_bytes,
      bytes[AIHC_ACCOUNT_NURSERY], bytes[AIHC_ACCOUNT_GEN1],
      bytes[AIHC_ACCOUNT_GEN2], bytes[AIHC_ACCOUNT_LARGE],
      bytes[AIHC_ACCOUNT_PINNED], bytes[AIHC_ACCOUNT_STACK],
      bytes[AIHC_ACCOUNT_COMPACT], bytes[AIHC_ACCOUNT_FREE],
      accounts.pinned_c_bytes,
      machine == NULL ? UINT64_C(0)
                      : __atomic_load_n(&machine->gen2.bytes, __ATOMIC_RELAXED),
      machine == NULL
          ? UINT64_C(0)
          : __atomic_load_n(&machine->heap_live_bytes, __ATOMIC_RELAXED));
}

void aihc_memory_log_cycle(const AihcMachine *machine) {
  aihc_memory_log_acquire();
  if (aihc_memory_log_file != NULL) {
    aihc_memory_log_line(machine, "cycle");
    /* A line is complete in the file at once, so a plot of a program that
       still runs reads whole lines. */
    (void)fflush(aihc_memory_log_file);
  }
  aihc_memory_log_release();
}

void aihc_memory_log_finish(const AihcMachine *machine) {
  if (!aihc_memory_log_enabled) {
    return;
  }
  aihc_memory_log_acquire();
  if (aihc_memory_log_file != NULL) {
    aihc_memory_log_line(machine, "exit");
    if (fclose(aihc_memory_log_file) != 0) {
      aihc_memory_log_file = NULL;
      aihc_memory_log_release();
      aihc_fail("cannot write the memory log");
    }
    aihc_memory_log_file = NULL;
  }
  aihc_memory_log_release();
}

#else

/* The wasm hosts have no heap profile. */
void aihc_heap_profile_request(const char *mode) {
  (void)mode;
  aihc_fail("this host has no heap profile");
}
void aihc_heap_profile_set_interval(const char *seconds) {
  (void)seconds;
  aihc_fail("this host has no heap profile");
}
void aihc_heap_profile_set_stem(const char *stem) {
  (void)stem;
  aihc_fail("this host has no heap profile");
}
int aihc_heap_profile_due(void) { return 0; }
void aihc_heap_profile_begin(void) {}
void aihc_heap_profile_count(const AihcValue *object, uint64_t bytes) {
  (void)object;
  (void)bytes;
}
void aihc_heap_profile_end(void) {}
void aihc_heap_profile_finish(void) {}

/* The wasm hosts have no memory log either. */
void aihc_memory_log_request(const char *path) {
  (void)path;
  aihc_fail("this host has no memory log");
}
void aihc_memory_log_cycle(const AihcMachine *machine) { (void)machine; }
void aihc_memory_log_finish(const AihcMachine *machine) { (void)machine; }

#endif
