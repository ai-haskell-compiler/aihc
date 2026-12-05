/* The ticky counters of a program built with --ticky. See "Ticky counters"
   in docs/native-runtime-objects.md.

   Each unit gives a table with the names of its counters and the bytes of
   one counter row. When the code of the unit finds no rows in its table, it
   calls aihc_ticky_register. The registration gives the table one row for
   each capability. Each row starts on its own 128-byte line, so two
   capabilities do not write the same cache line, and a count needs no
   atomic operation. At exit, aihc_ticky_report adds up the rows and writes
   one JSON file. */

#include "aihc_runtime.h"
#include "aihc_runtime_internal.h"

#include <stdint.h>
#include <stdlib.h>
#include <string.h>

/* The cache line of the Apple M-series cores. A row starts at a multiple
   of it. */
#define AIHC_TICKY_LINE_BYTES 128

/* The tables of the units that counted. Each unit adds its own table, from
   any capability. */
static AihcTickyTable *aihc_ticky_tables;

/* The rows of each table: the capability count at the first registration.
   Zero until then. */
static uint64_t aihc_ticky_row_count;

uint64_t aihc_ticky_rows(void) {
  uint64_t rows = __atomic_load_n(&aihc_ticky_row_count, __ATOMIC_ACQUIRE);
  return rows == 0 ? UINT64_MAX : rows;
}

uint64_t *aihc_ticky_register(AihcCapability *capability,
                              AihcTickyTable *table) {
  uint64_t *counts = __atomic_load_n(&table->counts, __ATOMIC_ACQUIRE);
  if (counts != NULL) {
    return counts;
  }
  uint64_t unregistered = 0;
  if (!__atomic_compare_exchange_n(&table->registered, &unregistered, 1, 0,
                                   __ATOMIC_ACQ_REL, __ATOMIC_ACQUIRE)) {
    /* A different capability registers the table. It gives the rows
       soon. */
    while ((counts = __atomic_load_n(&table->counts, __ATOMIC_ACQUIRE)) ==
           NULL) {
    }
    return counts;
  }
  uint64_t rows = 0;
  uint64_t wanted = capability->machine->capability_count;
  if (!__atomic_compare_exchange_n(&aihc_ticky_row_count, &rows, wanted, 0,
                                   __ATOMIC_ACQ_REL, __ATOMIC_ACQUIRE)) {
    wanted = rows;
  }
  if (table->row_bytes % AIHC_TICKY_LINE_BYTES != 0 ||
      table->row_bytes < 8 * table->size) {
    aihc_fail("a ticky table has an invalid row size");
  }
  /* calloc gives no alignment of a line. One more line of bytes lets the
     rows start on a line. The rows stay until the process exits. */
  size_t bytes = (size_t)(wanted * table->row_bytes) + AIHC_TICKY_LINE_BYTES;
  uint8_t *block = calloc(1, bytes);
  if (block == NULL) {
    aihc_fail("out of memory");
  }
  uintptr_t start = ((uintptr_t)block + AIHC_TICKY_LINE_BYTES - 1) &
                    ~(uintptr_t)(AIHC_TICKY_LINE_BYTES - 1);
  counts = (uint64_t *)start;
  table->rows = wanted;
  AihcTickyTable *head = __atomic_load_n(&aihc_ticky_tables, __ATOMIC_ACQUIRE);
  do {
    table->next = head;
  } while (!__atomic_compare_exchange_n(&aihc_ticky_tables, &head, table, 1,
                                        __ATOMIC_RELEASE, __ATOMIC_ACQUIRE));
  __atomic_store_n(&table->counts, counts, __ATOMIC_RELEASE);
  return counts;
}

/* One function of the report: its name and its entries, summed over the
   rows. */
typedef struct {
  const char *name;
  uint64_t entries;
} AihcTickyEntry;

/* The order of the report: the most entries first, then the name. */
static int aihc_ticky_order(const void *left, const void *right) {
  const AihcTickyEntry *a = left;
  const AihcTickyEntry *b = right;
  if (a->entries != b->entries) {
    return a->entries < b->entries ? 1 : -1;
  }
  return strcmp(a->name, b->name);
}

/* The report is formatted by hand: snprintf would pull the stdio layer of
   libc into the WASI P3 runtime. See aihc_runtime.c. */
static char *aihc_ticky_text(char *cursor, const char *text) {
  while (*text != 0) {
    *cursor++ = *text++;
  }
  return cursor;
}

static char *aihc_ticky_decimal(char *cursor, uint64_t value) {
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

/* A name holds no control character, so only a quote and a backslash need
   an escape. */
static char *aihc_ticky_string(char *cursor, const char *text) {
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

/* The value of AIHC_TICKY in the environment of the program, or NULL. The
   result is malloc'd. */
static char *aihc_ticky_variable(void) {
  static const char prefix[] = "AIHC_TICKY=";
  int64_t size = aihc_program_environment_size();
  if (size <= 0) {
    return NULL;
  }
  char *buffer = malloc((size_t)size + 1);
  if (buffer == NULL) {
    aihc_fail("out of memory");
  }
  int64_t copied = aihc_program_environment_copy(buffer, size);
  buffer[copied < 0 ? 0 : copied] = 0;
  char *result = NULL;
  for (int64_t offset = 0; offset < copied;) {
    const char *each = buffer + offset;
    size_t length = strlen(each);
    if (length > sizeof(prefix) - 1 &&
        memcmp(each, prefix, sizeof(prefix) - 1) == 0) {
      size_t value = length - (sizeof(prefix) - 1);
      free(result);
      result = malloc(value + 1);
      if (result == NULL) {
        aihc_fail("out of memory");
      }
      memcpy(result, each + sizeof(prefix) - 1, value + 1);
    }
    offset += (int64_t)length + 1;
  }
  free(buffer);
  return result;
}

/* The AIHC_TICKY file, or the name of the program with .ticky.json. The
   result is malloc'd. */
static char *aihc_ticky_path(void) {
  char *path = aihc_ticky_variable();
  if (path != NULL) {
    return path;
  }
  const char *program = aihc_program_initial_name();
  if (program == NULL) {
    program = "aihc";
  }
  const char *base = strrchr(program, '/');
  base = base == NULL ? program : base + 1;
  static const char suffix[] = ".ticky.json";
  size_t length = strlen(base);
  path = malloc(length + sizeof(suffix));
  if (path == NULL) {
    aihc_fail("out of memory");
  }
  memcpy(path, base, length);
  memcpy(path + length, suffix, sizeof(suffix));
  return path;
}

void aihc_ticky_report(void) {
  AihcTickyTable *tables =
      __atomic_exchange_n(&aihc_ticky_tables, NULL, __ATOMIC_ACQ_REL);
  if (tables == NULL) {
    return;
  }
  uint64_t total = 0;
  for (AihcTickyTable *table = tables; table != NULL; table = table->next) {
    total += table->size;
  }
  AihcTickyEntry *entries = malloc((total == 0 ? 1 : total) * sizeof(*entries));
  if (entries == NULL) {
    aihc_fail("out of memory");
  }
  /* The fixed text is below 100 bytes. A function takes its name, which can
     double with escapes, and at most 50 more bytes. */
  size_t capacity = 128;
  uint64_t used = 0;
  for (AihcTickyTable *table = tables; table != NULL; table = table->next) {
    uint64_t row_words = table->row_bytes / 8;
    for (uint64_t index = 0; index < table->size; ++index) {
      uint64_t sum = 0;
      for (uint64_t row = 0; row < table->rows; ++row) {
        sum += table->counts[row * row_words + index];
      }
      /* The sizes of the tables add up to total, so used stays below
         it. The test tells the static analysis. */
      if (sum != 0 && used < total) {
        entries[used].name = table->names[index];
        entries[used].entries = sum;
        capacity += 2 * strlen(table->names[index]) + 50;
        ++used;
      }
    }
  }
  qsort(entries, used, sizeof(*entries), aihc_ticky_order);
  char *text = malloc(capacity);
  if (text == NULL) {
    aihc_fail("out of memory");
  }
  char *cursor = text;
  cursor = aihc_ticky_text(cursor, "{\"version\": 1, \"rows\": ");
  cursor = aihc_ticky_decimal(cursor, tables->rows);
  cursor = aihc_ticky_text(cursor, ", \"functions\": [");
  for (uint64_t index = 0; index < used; ++index) {
    cursor = aihc_ticky_text(cursor, index == 0 ? "\n  {\"name\": "
                                                : ",\n  {\"name\": ");
    cursor = aihc_ticky_string(cursor, entries[index].name);
    cursor = aihc_ticky_text(cursor, ", \"entries\": ");
    cursor = aihc_ticky_decimal(cursor, entries[index].entries);
    *cursor++ = '}';
  }
  cursor = aihc_ticky_text(cursor, "]}\n");
  char *path = aihc_ticky_path();
  if (aihc_host_write_file(path, text, (size_t)(cursor - text)) != 0) {
    aihc_fail("cannot write the ticky counters file");
  }
  free(path);
  free(text);
  free(entries);
}
