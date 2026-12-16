/* The loader of a native engine.

   A native engine is a program that runs code that the compiler loads into
   its memory. The engine of the repl (aihc_repl_engine.c) and the image of
   native splices (SpliceImage.hs) have this file. The compiler compiles
   each module to a native object and applies the relocations itself
   (Aihc.Native.Load). No linker runs for a module. This file gives the
   compiler the memory for the code and the addresses of the symbols of the
   program. The protocol code of the engine calls
   aihc_native_loader_command for each line that it does not know.

   The commands are:

     symbols HEX...            Reply the address of each symbol, by its
                               name in hexadecimal. The address of an
                               unknown symbol is zero.
     allocate SIZE             Reply the address of SIZE bytes that the
                               program can read and write. The memory is
                               near the code of the program.
     write ADDRESS HEX         Copy the bytes to the address.
     protect ADDRESS SIZE MODE Set the access of the pages to r, rw, or rx.

   The numbers are hexadecimal. */

#if defined(__APPLE__)
// NOLINTNEXTLINE(bugprone-reserved-identifier)
#define _DARWIN_C_SOURCE
#else
// NOLINTNEXTLINE(bugprone-reserved-identifier)
#define _GNU_SOURCE
#endif

#include <dlfcn.h>
#include <stdint.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <sys/mman.h>
#include <unistd.h>

#if defined(__APPLE__)
#include <libkern/OSCacheControl.h>
#endif

/* The reply to the command that runs: "ok" and its text, or "error " and
   a message. */
static char *loader_reply;

static void engine_abort(const char *message) {
  fprintf(stderr, "aihc native loader: %s\n", message);
  exit(70);
}

static void set_reply(const char *prefix, const char *text) {
  size_t size = strlen(prefix) + strlen(text) + 1;
  free(loader_reply);
  loader_reply = malloc(size);
  if (loader_reply == NULL)
    engine_abort("out of memory");
  snprintf(loader_reply, size, "%s%s", prefix, text);
}

static void reply_ok(const char *text) { set_reply("ok", text); }

static void reply_error(const char *text) { set_reply("error ", text); }

/* The memory for loaded code: one reservation near the program, and the
   offset of its first free byte. */
static unsigned char *arena;
static size_t arena_size;
static size_t arena_used;

/* An object of the program. The arena must be near it. */
static int arena_anchor;

static int hexadecimal_digit(char digit) {
  if (digit >= '0' && digit <= '9')
    return digit - '0';
  if (digit >= 'a' && digit <= 'f')
    return digit - 'a' + 10;
  if (digit >= 'A' && digit <= 'F')
    return digit - 'A' + 10;
  return -1;
}

/* Decode hexadecimal text in place. The result is the number of bytes, or
   -1 if the text is not hexadecimal. */
static long decode_hexadecimal(char *text, size_t digits) {
  if (digits % 2 != 0)
    return -1;
  unsigned char *bytes = (unsigned char *)text;
  for (size_t index = 0; index < digits / 2; index++) {
    int high = hexadecimal_digit(text[2 * index]);
    int low = hexadecimal_digit(text[2 * index + 1]);
    if (high < 0 || low < 0)
      return -1;
    bytes[index] = (unsigned char)(high * 16 + low);
  }
  return (long)(digits / 2);
}

/* Reserve the arena. Each relocation of the loaded code that names a
   symbol of the program must reach that symbol: a 32-bit offset on AMD64,
   and a page in 4 GB on ARM64. Thus the arena must be near the program.
   The function asks for addresses after the program and before it, in
   steps of 64 MB, and uses the first reservation that is near the anchor.
   The system can put small regions, such as those of malloc, at random
   addresses near the program, so the arena is not large. */
static int reserve_arena(void) {
  const size_t size = (size_t)1 << 28;
  const uintptr_t step = (uintptr_t)1 << 26;
  const uintptr_t limit = (uintptr_t)3 << 29;
  uintptr_t anchor = (uintptr_t)&arena_anchor;
  for (int attempt = 2; attempt <= 64; attempt++) {
    uintptr_t offset = step * (uintptr_t)(attempt / 2);
    uintptr_t hint;
    if (attempt % 2 == 0)
      hint = anchor + offset;
    else if (anchor > offset + size)
      hint = anchor - offset - size;
    else
      continue;
    hint &= ~(uintptr_t)0xfffff;
    void *found = mmap((void *)hint, size, PROT_NONE,
                       MAP_PRIVATE | MAP_ANON | MAP_NORESERVE, -1, 0);
    if (found == MAP_FAILED)
      continue;
    uintptr_t start = (uintptr_t)found;
    uintptr_t end = start + size;
    uintptr_t far = start > anchor ? end - anchor : anchor - start;
    if (far <= limit) {
      arena = found;
      arena_size = size;
      return 1;
    }
    munmap(found, size);
  }
  return 0;
}

/* The page size of the loaded code. It is the page size of macOS on
   ARM64, and a multiple of the page size of the other systems. */
#define ENGINE_PAGE ((size_t)16384)

static void command_allocate(char *argument) {
  char *end = NULL;
  unsigned long long size = strtoull(argument, &end, 16);
  if (end == argument || *end != '\0') {
    reply_error("the size is not a number");
    return;
  }
  if (arena == NULL && !reserve_arena()) {
    reply_error("cannot reserve memory near the program");
    return;
  }
  size_t rounded = ((size_t)size + ENGINE_PAGE - 1) & ~(ENGINE_PAGE - 1);
  if (rounded > arena_size - arena_used) {
    reply_error("the memory for loaded code is full");
    return;
  }
  unsigned char *start = arena + arena_used;
  if (rounded > 0 && mprotect(start, rounded, PROT_READ | PROT_WRITE) != 0) {
    reply_error("cannot make the memory writable");
    return;
  }
  arena_used += rounded;
  char text[32];
  snprintf(text, sizeof text, " %llx", (unsigned long long)(uintptr_t)start);
  reply_ok(text);
}

/* If the range is in the part of the arena that the compiler allocated. */
static int in_arena(uintptr_t address, size_t size) {
  uintptr_t start = (uintptr_t)arena;
  return arena != NULL && address >= start && address - start <= arena_used &&
         size <= arena_used - (address - start);
}

static void command_write(char *argument) {
  char *end = NULL;
  unsigned long long address = strtoull(argument, &end, 16);
  if (end == argument || *end != ' ') {
    reply_error("the address is not a number");
    return;
  }
  char *text = end + 1;
  long count = decode_hexadecimal(text, strlen(text));
  if (count < 0) {
    reply_error("the bytes are not hexadecimal text");
    return;
  }
  if (!in_arena((uintptr_t)address, (size_t)count)) {
    reply_error("the bytes are outside the memory for loaded code");
    return;
  }
  memcpy((void *)(uintptr_t)address, text, (size_t)count);
  reply_ok("");
}

static void command_protect(char *argument) {
  unsigned long long address = 0;
  unsigned long long size = 0;
  char mode[4] = {0};
  if (sscanf(argument, "%llx %llx %3s", &address, &size, mode) != 3) {
    reply_error("the protect command is not correct");
    return;
  }
  if (!in_arena((uintptr_t)address, (size_t)size)) {
    reply_error("the pages are outside the memory for loaded code");
    return;
  }
  int protection;
  if (strcmp(mode, "r") == 0)
    protection = PROT_READ;
  else if (strcmp(mode, "rw") == 0)
    protection = PROT_READ | PROT_WRITE;
  else if (strcmp(mode, "rx") == 0)
    protection = PROT_READ | PROT_EXEC;
  else {
    reply_error("the access is not r, rw, or rx");
    return;
  }
  void *start = (void *)(uintptr_t)address;
  if (protection == (PROT_READ | PROT_EXEC)) {
#if defined(__APPLE__)
    sys_icache_invalidate(start, (size_t)size);
#else
    __builtin___clear_cache((char *)start, (char *)start + size);
#endif
  }
  if (mprotect(start, (size_t)size, protection) != 0) {
    reply_error("cannot set the access of the pages");
    return;
  }
  reply_ok("");
}

static void command_symbols(char *argument) {
  size_t capacity = 64;
  size_t length = 0;
  char *reply = malloc(capacity);
  if (reply == NULL)
    engine_abort("out of memory");
  reply[0] = '\0';
  char *cursor = argument;
  while (*cursor != '\0') {
    while (*cursor == ' ')
      cursor++;
    if (*cursor == '\0')
      break;
    char *word = cursor;
    while (*cursor != '\0' && *cursor != ' ')
      cursor++;
    int last = *cursor == '\0';
    *cursor = '\0';
    long count = decode_hexadecimal(word, strlen(word));
    if (count < 0) {
      free(reply);
      reply_error("a symbol name is not hexadecimal text");
      return;
    }
    word[count] = '\0';
    void *address = dlsym(RTLD_DEFAULT, word);
    char text[32];
    int written = snprintf(text, sizeof text, " %llx",
                           (unsigned long long)(uintptr_t)address);
    if (length + (size_t)written + 1 > capacity) {
      while (length + (size_t)written + 1 > capacity)
        capacity *= 2;
      char *grown = realloc(reply, capacity);
      if (grown == NULL)
        engine_abort("out of memory");
      reply = grown;
    }
    memcpy(reply + length, text, (size_t)written + 1);
    length += (size_t)written;
    if (!last)
      cursor++;
  }
  reply_ok(reply);
  free(reply);
}

/* If the range is in the memory that the compiler allocated. */
int aihc_native_loader_owns(uintptr_t address, size_t size) {
  return in_arena(address, size);
}

/* Do a command of the loader. The result is NULL if the line is not a
   command of the loader. Otherwise, it is the reply line, which the caller
   does not free. */
const char *aihc_native_loader_command(char *line) {
  if (strncmp(line, "symbols ", 8) == 0)
    command_symbols(line + 8);
  else if (strncmp(line, "allocate ", 9) == 0)
    command_allocate(line + 9);
  else if (strncmp(line, "write ", 6) == 0)
    command_write(line + 6);
  else if (strncmp(line, "protect ", 8) == 0)
    command_protect(line + 8);
  else
    return NULL;
  return loader_reply;
}
