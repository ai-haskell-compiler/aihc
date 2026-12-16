/* The program coverage of a program built with --coverage. See "Program
   coverage" in the user guide and Aihc.Fc.Coverage in the compiler.

   Each module with tick boxes has one table with the layout of
   HpcModuleInfo of the GHC runtime, and one word after it. The code of the
   module calls aihc_hpc_register at its first tick. The registration adds
   the counters of the module in the .tix file of an earlier run, and puts
   the table in the list of hs_hpc_rootModule. At exit, aihc_hpc_report
   writes the counters of all modules to the .tix file, in the format of
   the hpc package.

   The file is HPCTIXFILE, or the name of the program with .tix added, in
   the current directory, as in GHC. */

#include "aihc_runtime.h"
#include "aihc_runtime_internal.h"

#include <errno.h>
#include <fcntl.h>
#include <stddef.h>
#include <stdint.h>
#include <stdlib.h>
#include <string.h>
#include <unistd.h>

_Static_assert(offsetof(AihcHpcModule, registered) == 40,
               "the compiler writes the registered word at offset 40");

/* The modules that ticked, newest first. */
static AihcHpcModule *aihc_hpc_modules;

/* One module of the .tix file of an earlier run. */
typedef struct {
  char *name;
  uint64_t hash;
  uint64_t count;
  uint64_t *ticks;
  /* Whether a module of this run took the counters. */
  int taken;
} AihcHpcOldModule;

static AihcHpcOldModule *aihc_hpc_old;
static size_t aihc_hpc_old_count;

/* 0 before the first registration, 1 during the read of the old file, and
   2 after it. */
static int aihc_hpc_state;

/* The modules that ticked, as the hpc package reads them in
   Trace.Hpc.Reflect. */
AihcHpcModule *hs_hpc_rootModule(void) {
  return __atomic_load_n(&aihc_hpc_modules, __ATOMIC_ACQUIRE);
}

/* The value of a variable in the environment of the program, or NULL. The
   result is malloc'd. */
static char *aihc_hpc_variable(const char *prefix) {
  size_t prefix_length = strlen(prefix);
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
    if (length > prefix_length && memcmp(each, prefix, prefix_length) == 0) {
      size_t value = length - prefix_length;
      free(result);
      result = malloc(value + 1);
      if (result == NULL) {
        aihc_fail("out of memory");
      }
      memcpy(result, each + prefix_length, value + 1);
    }
    offset += (int64_t)length + 1;
  }
  free(buffer);
  return result;
}

/* The HPCTIXFILE file, or the name of the program with .tix. The result
   is malloc'd. */
static char *aihc_hpc_path(void) {
  char *path = aihc_hpc_variable("HPCTIXFILE=");
  if (path != NULL) {
    return path;
  }
  const char *program = aihc_program_initial_name();
  if (program == NULL) {
    program = "aihc";
  }
  const char *base = strrchr(program, '/');
  base = base == NULL ? program : base + 1;
  static const char suffix[] = ".tix";
  size_t length = strlen(base);
  path = malloc(length + sizeof(suffix));
  if (path == NULL) {
    aihc_fail("out of memory");
  }
  memcpy(path, base, length);
  memcpy(path + length, suffix, sizeof(suffix));
  return path;
}

/* The bytes of a file with a zero after them, or NULL when the file does
   not exist or the read fails. */
static char *aihc_hpc_read_file(const char *path) {
  int descriptor;
  do {
    descriptor = open(path, O_RDONLY);
  } while (descriptor == -1 && errno == EINTR);
  if (descriptor == -1) {
    return NULL;
  }
  size_t capacity = 4096;
  size_t used = 0;
  char *bytes = malloc(capacity);
  if (bytes == NULL) {
    aihc_fail("out of memory");
  }
  for (;;) {
    if (used + 1 >= capacity) {
      capacity *= 2;
      char *larger = realloc(bytes, capacity);
      if (larger == NULL) {
        aihc_fail("out of memory");
      }
      bytes = larger;
    }
    ssize_t count = read(descriptor, bytes + used, capacity - used - 1);
    if (count < 0) {
      if (errno == EINTR) {
        continue;
      }
      free(bytes);
      close(descriptor);
      return NULL;
    }
    if (count == 0) {
      break;
    }
    used += (size_t)count;
  }
  close(descriptor);
  bytes[used] = 0;
  return bytes;
}

static const char *aihc_hpc_space(const char *cursor) {
  while (*cursor == ' ' || *cursor == '\n' || *cursor == '\t' ||
         *cursor == '\r') {
    ++cursor;
  }
  return cursor;
}

/* A decimal number, or NULL when the text has none. */
static const char *aihc_hpc_number(const char *cursor, uint64_t *value) {
  cursor = aihc_hpc_space(cursor);
  if (*cursor < '0' || *cursor > '9') {
    return NULL;
  }
  uint64_t result = 0;
  while (*cursor >= '0' && *cursor <= '9') {
    result = result * 10 + (uint64_t)(*cursor - '0');
    ++cursor;
  }
  *value = result;
  return cursor;
}

/* A string in quotes, with the escapes of a backslash and of a quote. The
   result is malloc'd. A module name has no other escape. */
static const char *aihc_hpc_string(const char *cursor, char **value) {
  cursor = aihc_hpc_space(cursor);
  if (*cursor != '"') {
    return NULL;
  }
  ++cursor;
  const char *start = cursor;
  while (*cursor != '"') {
    if (*cursor == 0) {
      return NULL;
    }
    cursor += *cursor == '\\' && cursor[1] != 0 ? 2 : 1;
  }
  char *result = malloc((size_t)(cursor - start) + 1);
  if (result == NULL) {
    aihc_fail("out of memory");
  }
  size_t length = 0;
  for (const char *each = start; each < cursor; ++each) {
    if (*each == '\\') {
      ++each;
    }
    result[length++] = *each;
  }
  result[length] = 0;
  *value = result;
  return cursor + 1;
}

/* Read the modules of the .tix file of an earlier run. A file that does
   not have the format gives no modules. */
static void aihc_hpc_read_old(void) {
  char *path = aihc_hpc_path();
  char *text = aihc_hpc_read_file(path);
  free(path);
  if (text == NULL) {
    return;
  }
  size_t capacity = 0;
  const char *cursor = text;
  static const char keyword[] = "TixModule";
  for (;;) {
    const char *found = strstr(cursor, keyword);
    if (found == NULL) {
      break;
    }
    cursor = found + sizeof(keyword) - 1;
    AihcHpcOldModule module = {NULL, 0, 0, NULL, 0};
    cursor = aihc_hpc_string(cursor, &module.name);
    if (cursor == NULL) {
      break;
    }
    cursor = aihc_hpc_number(cursor, &module.hash);
    if (cursor != NULL) {
      cursor = aihc_hpc_number(cursor, &module.count);
    }
    if (cursor != NULL) {
      cursor = aihc_hpc_space(cursor);
      cursor = *cursor == '[' ? cursor + 1 : NULL;
    }
    if (cursor != NULL) {
      module.ticks =
          calloc(module.count == 0 ? 1 : module.count, sizeof(uint64_t));
      if (module.ticks == NULL) {
        aihc_fail("out of memory");
      }
      for (uint64_t index = 0; index < module.count && cursor != NULL;
           ++index) {
        if (index != 0) {
          cursor = aihc_hpc_space(cursor);
          cursor = *cursor == ',' ? cursor + 1 : NULL;
        }
        if (cursor != NULL) {
          cursor = aihc_hpc_number(cursor, &module.ticks[index]);
        }
      }
    }
    if (cursor != NULL) {
      cursor = aihc_hpc_space(cursor);
      cursor = *cursor == ']' ? cursor + 1 : NULL;
    }
    if (cursor == NULL) {
      free(module.name);
      free(module.ticks);
      break;
    }
    if (aihc_hpc_old_count == capacity) {
      capacity = capacity == 0 ? 16 : 2 * capacity;
      AihcHpcOldModule *larger =
          realloc(aihc_hpc_old, capacity * sizeof(*aihc_hpc_old));
      if (larger == NULL) {
        aihc_fail("out of memory");
      }
      aihc_hpc_old = larger;
    }
    aihc_hpc_old[aihc_hpc_old_count++] = module;
  }
  free(text);
}

static void aihc_hpc_report(void);

void aihc_hpc_register(AihcHpcModule *module) {
  uint64_t unregistered = 0;
  if (!__atomic_compare_exchange_n(&module->registered, &unregistered, 1, 0,
                                   __ATOMIC_ACQ_REL, __ATOMIC_ACQUIRE)) {
    return;
  }
  /* The first registration reads the old file. A registration on a
     different capability waits for the read. */
  int state = 0;
  if (__atomic_compare_exchange_n(&aihc_hpc_state, &state, 1, 0,
                                  __ATOMIC_ACQ_REL, __ATOMIC_ACQUIRE)) {
    aihc_hpc_read_old();
    aihc_hpc_finish = aihc_hpc_report;
    __atomic_store_n(&aihc_hpc_state, 2, __ATOMIC_RELEASE);
  } else {
    while (__atomic_load_n(&aihc_hpc_state, __ATOMIC_ACQUIRE) != 2) {
    }
  }
  /* The counters of an earlier run of the same module go on. A module
     with a different hash is a different build: its counters start at
     zero, and the report does not write the old counters. Two modules of
     the same name take the counters of the file once. */
  for (size_t index = 0; index < aihc_hpc_old_count; ++index) {
    AihcHpcOldModule *old = &aihc_hpc_old[index];
    if (strcmp(old->name, module->modName) != 0) {
      continue;
    }
    int same = old->hash == module->hashNo && old->count == module->tickCount;
    if (!__atomic_exchange_n(&old->taken, 1, __ATOMIC_ACQ_REL) && same) {
      for (uint64_t tick = 0; tick < old->count; ++tick) {
        module->tixArr[tick] += old->ticks[tick];
      }
      module->from_file = 1;
    }
  }
  AihcHpcModule *head = __atomic_load_n(&aihc_hpc_modules, __ATOMIC_ACQUIRE);
  do {
    module->next = head;
  } while (!__atomic_compare_exchange_n(&aihc_hpc_modules, &head, module, 1,
                                        __ATOMIC_RELEASE, __ATOMIC_ACQUIRE));
}

/* The report is formatted by hand, as the ticky report is. */
static char *aihc_hpc_text(char *cursor, const char *text) {
  while (*text != 0) {
    *cursor++ = *text++;
  }
  return cursor;
}

static char *aihc_hpc_decimal(char *cursor, uint64_t value) {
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

static char *aihc_hpc_quoted(char *cursor, const char *text) {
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

static char *aihc_hpc_module_text(char *cursor, int first, const char *name,
                                  uint64_t hash, uint64_t count,
                                  const uint64_t *ticks) {
  cursor = aihc_hpc_text(cursor, first ? " TixModule " : ", TixModule ");
  cursor = aihc_hpc_quoted(cursor, name);
  *cursor++ = ' ';
  cursor = aihc_hpc_decimal(cursor, hash);
  *cursor++ = ' ';
  cursor = aihc_hpc_decimal(cursor, count);
  cursor = aihc_hpc_text(cursor, " [");
  for (uint64_t index = 0; index < count; ++index) {
    if (index != 0) {
      *cursor++ = ',';
    }
    cursor = aihc_hpc_decimal(cursor, ticks[index]);
  }
  *cursor++ = ']';
  return cursor;
}

/* The order of the modules in the file: by name. */
static int aihc_hpc_order(const void *left, const void *right) {
  const AihcHpcModule *a = *(const AihcHpcModule *const *)left;
  const AihcHpcModule *b = *(const AihcHpcModule *const *)right;
  return strcmp(a->modName, b->modName);
}

/* Write the counters of the modules of this run, and the modules of the
   old file that this run did not tick, to the .tix file. */
static void aihc_hpc_report(void) {
  AihcHpcModule *modules = __atomic_load_n(&aihc_hpc_modules, __ATOMIC_ACQUIRE);
  size_t count = 0;
  size_t capacity = 32;
  for (AihcHpcModule *module = modules; module != NULL; module = module->next) {
    ++count;
    capacity +=
        2 * strlen(module->modName) + 80 + 21 * (size_t)module->tickCount;
  }
  for (size_t index = 0; index < aihc_hpc_old_count; ++index) {
    capacity += 2 * strlen(aihc_hpc_old[index].name) + 80 +
                21 * (size_t)aihc_hpc_old[index].count;
  }
  AihcHpcModule **sorted = malloc((count == 0 ? 1 : count) * sizeof(*sorted));
  char *text = malloc(capacity);
  if (sorted == NULL || text == NULL) {
    aihc_fail("out of memory");
  }
  size_t used = 0;
  for (AihcHpcModule *module = modules; module != NULL && used < count;
       module = module->next) {
    sorted[used++] = module;
  }
  qsort(sorted, used, sizeof(*sorted), aihc_hpc_order);
  char *cursor = aihc_hpc_text(text, "Tix [");
  int first = 1;
  for (size_t index = 0; index < used; ++index) {
    cursor = aihc_hpc_module_text(
        cursor, first, sorted[index]->modName, sorted[index]->hashNo,
        sorted[index]->tickCount, sorted[index]->tixArr);
    first = 0;
  }
  for (size_t index = 0; index < aihc_hpc_old_count; ++index) {
    const AihcHpcOldModule *old = &aihc_hpc_old[index];
    if (!old->taken) {
      cursor = aihc_hpc_module_text(cursor, first, old->name, old->hash,
                                    old->count, old->ticks);
      first = 0;
    }
  }
  cursor = aihc_hpc_text(cursor, "]\n");
  char *path = aihc_hpc_path();
  if (aihc_host_write_file(path, text, (size_t)(cursor - text)) != 0) {
    aihc_fail("cannot write the coverage file");
  }
  free(path);
  free(text);
  free(sorted);
}
