/* The info table map: the source of each info table of the units built
   with --info-table-map. See "Info table provenance design" in the
   developer manual.

   Each such unit has one table of info table sources, and puts the address
   of the table in the registry section. The linker joins the registry
   sections of all objects into one array. This file adds one null word to
   the array, so the section is in each executable, also when no unit has a
   table.

   The first lookup reads each table of the registry and makes one array of
   all entries, in the order of the address of the info table. A lookup is
   then a binary search in that array. */

#include "aihc_runtime.h"
#include "aihc_runtime_internal.h"

#include <stdint.h>
#include <stdlib.h>
#include <string.h>

#if !defined(__wasm__)

#include <stdio.h>

_Static_assert(sizeof(AihcInfoSourceEntry) == 40,
               "the lowering writes entries of 40 bytes");

#if defined(__APPLE__)
#define AIHC_INFO_SOURCES_SECTION "__DATA,__aihc_info_src,regular,no_dead_strip"
extern const AihcInfoSources *const
    aihc_info_sources_start[] __asm("section$start$__DATA$__aihc_info_src");
extern const AihcInfoSources *const
    aihc_info_sources_stop[] __asm("section$end$__DATA$__aihc_info_src");
#else
#define AIHC_INFO_SOURCES_SECTION "aihc_info_sources"
// NOLINTBEGIN(bugprone-reserved-identifier)
extern const AihcInfoSources *const __start_aihc_info_sources[];
extern const AihcInfoSources *const __stop_aihc_info_sources[];
// NOLINTEND(bugprone-reserved-identifier)
#define aihc_info_sources_start __start_aihc_info_sources
#define aihc_info_sources_stop __stop_aihc_info_sources
#endif

/* The attribute that keeps the null word when the link removes unused
   sections. On ELF, `used` does not set SHF_GNU_RETAIN, and the start and
   stop symbols do not keep a section with LLD. Mach-O uses the
   no_dead_strip attribute of the section. */
#if defined(__has_attribute)
#if __has_attribute(retain) && !defined(__APPLE__)
#define AIHC_INFO_SOURCES_RETAIN __attribute__((retain))
#endif
#endif
#if !defined(AIHC_INFO_SOURCES_RETAIN)
#define AIHC_INFO_SOURCES_RETAIN
#endif

/* The null word that makes sure that the section exists. The word is not
   const, so the section has the same flags as the sections of the units. */
__attribute__((used, section(AIHC_INFO_SOURCES_SECTION)))
AIHC_INFO_SOURCES_RETAIN static const AihcInfoSources *aihc_info_sources_none =
    NULL;

/* The entries of all tables, in the order of the info table address. */
static AihcInfoSource *aihc_info_source_array;
static size_t aihc_info_source_count_value;
static int aihc_info_source_ready;
static int aihc_info_source_lock;

static int aihc_info_source_compare(const void *left, const void *right) {
  uintptr_t a = (uintptr_t)((const AihcInfoSource *)left)->entry->info;
  uintptr_t b = (uintptr_t)((const AihcInfoSource *)right)->entry->info;
  return a < b ? -1 : a > b ? 1 : 0;
}

/* Read the registry once. */
static void aihc_info_source_load(void) {
  if (__atomic_load_n(&aihc_info_source_ready, __ATOMIC_ACQUIRE)) {
    return;
  }
  while (__atomic_exchange_n(&aihc_info_source_lock, 1, __ATOMIC_ACQUIRE)) {
    while (__atomic_load_n(&aihc_info_source_lock, __ATOMIC_RELAXED)) {
    }
  }
  if (!__atomic_load_n(&aihc_info_source_ready, __ATOMIC_RELAXED)) {
    (void)aihc_info_sources_none;
    const AihcInfoSources *const *first = aihc_info_sources_start;
    const AihcInfoSources *const *last = aihc_info_sources_stop;
    size_t count = 0;
    for (const AihcInfoSources *const *cursor = first; cursor < last;
         ++cursor) {
      if (*cursor != NULL && (*cursor)->magic == AIHC_INFO_SOURCES_MAGIC) {
        count += (size_t)(*cursor)->count;
      }
    }
    AihcInfoSource *array = NULL;
    if (count > 0) {
      array = malloc(count * sizeof(*array));
      if (array == NULL) {
        aihc_fail("out of memory");
      }
      size_t index = 0;
      for (const AihcInfoSources *const *cursor = first; cursor < last;
           ++cursor) {
        const AihcInfoSources *table = *cursor;
        if (table == NULL || table->magic != AIHC_INFO_SOURCES_MAGIC) {
          continue;
        }
        for (uint64_t entry = 0; entry < table->count; ++entry) {
          array[index].entry = &table->entries[entry];
          array[index].strings = table->strings;
          ++index;
        }
      }
      qsort(array, count, sizeof(*array), aihc_info_source_compare);
    }
    aihc_info_source_array = array;
    aihc_info_source_count_value = count;
    __atomic_store_n(&aihc_info_source_ready, 1, __ATOMIC_RELEASE);
  }
  __atomic_store_n(&aihc_info_source_lock, 0, __ATOMIC_RELEASE);
}

const AihcInfoSource *aihc_info_source(const AihcInfo *info) {
  aihc_info_source_load();
  size_t low = 0;
  size_t high = aihc_info_source_count_value;
  while (low < high) {
    size_t middle = low + (high - low) / 2;
    const AihcInfo *found = aihc_info_source_array[middle].entry->info;
    if (found == info) {
      return &aihc_info_source_array[middle];
    }
    if ((uintptr_t)found < (uintptr_t)info) {
      low = middle + 1;
    } else {
      high = middle;
    }
  }
  return NULL;
}

size_t aihc_info_source_count(void) {
  aihc_info_source_load();
  return aihc_info_source_count_value;
}

const AihcInfoSource *aihc_info_source_at(size_t index) {
  aihc_info_source_load();
  return index < aihc_info_source_count_value ? &aihc_info_source_array[index]
                                              : NULL;
}

const AihcInfoSource *aihc_info_source_of(const AihcValue *value) {
  value = aihc_untag_pointer(value);
  while (value != NULL &&
         aihc_value_info_table(value)->object_kind == AIHC_OBJECT_INDIRECTION) {
    value = aihc_untag(value->fields[0]);
  }
  return value == NULL ? NULL : aihc_info_source(aihc_value_info_table(value));
}

const char *aihc_info_source_text(const AihcInfoSource *source, int64_t field) {
  const AihcInfoSourceEntry *entry = source->entry;
  uint32_t offset = 0;
  switch (field) {
  case AIHC_INFO_SOURCE_NAME:
    offset = entry->name;
    break;
  case AIHC_INFO_SOURCE_LABEL:
    /* An empty label is the same as the name. */
    offset = entry->label != 0 ? entry->label : entry->name;
    break;
  case AIHC_INFO_SOURCE_MODULE:
    offset = entry->module;
    break;
  case AIHC_INFO_SOURCE_PACKAGE:
    offset = entry->package;
    break;
  case AIHC_INFO_SOURCE_FILE:
    offset = entry->file;
    break;
  default:
    break;
  }
  return source->strings + offset;
}

int64_t aihc_info_source_closure_type(const AihcInfoSource *source) {
  const AihcInfo *info = source->entry->info;
  /* The numbers of GHC, from rts/include/rts/storage/ClosureTypes.h. */
  if (info->frame_kind != AIHC_FRAME_NONE) {
    return 30; /* RET_SMALL */
  }
  switch (info->object_kind) {
  case AIHC_OBJECT_NODE:
    return 1; /* CONSTR */
  case AIHC_OBJECT_CLOSURE:
    return 8; /* FUN */
  case AIHC_OBJECT_THUNK:
    return 15; /* THUNK */
  case AIHC_OBJECT_PARTIAL_CONSTRUCTOR:
    return 25; /* PAP */
  default:
    return 0; /* INVALID_OBJECT */
  }
}

int64_t aihc_info_source_span(const AihcInfoSource *source, char *buffer,
                              int64_t size) {
  const AihcInfoSourceEntry *entry = source->entry;
  if (size <= 0) {
    return 0;
  }
  int length = 0;
  if (entry->start_line == 0) {
    buffer[0] = 0;
  } else if (entry->start_line == entry->end_line) {
    length = snprintf(buffer, (size_t)size, "%u:%u-%u", entry->start_line,
                      entry->start_column, entry->end_column);
  } else {
    length = snprintf(buffer, (size_t)size, "%u:%u-%u:%u", entry->start_line,
                      entry->start_column, entry->end_line, entry->end_column);
  }
  if (length < 0) {
    buffer[0] = 0;
    return 0;
  }
  return length < size ? length : size - 1;
}

#else

/* The WebAssembly host has no info table map. */
const AihcInfoSource *aihc_info_source(const AihcInfo *info) {
  (void)info;
  return NULL;
}

size_t aihc_info_source_count(void) { return 0; }

const AihcInfoSource *aihc_info_source_at(size_t index) {
  (void)index;
  return NULL;
}

const AihcInfoSource *aihc_info_source_of(const AihcValue *value) {
  (void)value;
  return NULL;
}

const char *aihc_info_source_text(const AihcInfoSource *source, int64_t field) {
  (void)source;
  (void)field;
  return "";
}

int64_t aihc_info_source_closure_type(const AihcInfoSource *source) {
  (void)source;
  return 0;
}

int64_t aihc_info_source_span(const AihcInfoSource *source, char *buffer,
                              int64_t size) {
  (void)source;
  if (size > 0) {
    buffer[0] = 0;
  }
  return 0;
}

#endif
