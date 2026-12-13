/* The guest side of the native engine of the repl.

   The compiler starts this program, compiles each input to a native
   object, and loads the object into the memory of this process. It does
   not link a library or an executable for an input. The compiler applies
   the relocations itself (Aihc.Native.Load). This file gives it the
   memory, the addresses of the symbols of the program, and the run of a
   closure.

   The protocol is the protocol of the WebAssembly engine
   (bin/aihc/compiler/wasm/runtime/driver.mjs), with more commands. The
   compiler writes commands to the standard input of the process, one line
   for each command. The program writes "ok" and the result, or "error"
   and a message, to its standard output. The program writes "ok" one time
   when it is ready.

   aihc_repl_engine_start moves the protocol to new file descriptors.
   After that, descriptor 0 reads /dev/null, and descriptors 1 and 2 write
   to pipes. A thread reads the pipes and writes their bytes to the
   protocol as "stdout HEX" and "stderr HEX" lines. Before the reply to a
   command, the program writes all the bytes in the pipes. Thus, the
   compiler gets the output of a closure before the reply of its run.

   The commands are:

     start                     Reply "ok".
     symbols HEX...            Reply the address of each symbol, by its
                               name in hexadecimal. The address of an
                               unknown symbol is zero.
     allocate SIZE             Reply the address of SIZE bytes that the
                               program can read and write. The memory is
                               near the code of the program.
     write ADDRESS HEX         Copy the bytes to the address.
     protect ADDRESS SIZE MODE Set the access of the pages to r, rw, or rx.
     run ADDRESS               Run the closure at the address. The reply is
                               "ok", or "error" and the text of the
                               exception of the closure.

   The numbers are hexadecimal. */

#if defined(__APPLE__)
// NOLINTNEXTLINE(bugprone-reserved-identifier)
#define _DARWIN_C_SOURCE
#else
// NOLINTNEXTLINE(bugprone-reserved-identifier)
#define _GNU_SOURCE
#endif

#include <dlfcn.h>
#include <errno.h>
#include <fcntl.h>
#include <poll.h>
#include <pthread.h>
#include <stdint.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <sys/mman.h>
#include <unistd.h>

#if defined(__APPLE__)
#include <libkern/OSCacheControl.h>
#endif

static FILE *engine_input;
static FILE *engine_output;

/* The read ends of the pipes of the standard output and of the standard
   error. */
static int output_pipes[2] = {-1, -1};

/* The lock of engine_output and of the pipes. */
static pthread_mutex_t output_lock = PTHREAD_MUTEX_INITIALIZER;

/* The failure of the closure that runs, or NULL. */
static char *failure;

/* If a closure runs. The first call of aihc_repl_engine_next has no
   closure before it. */
static int running;

/* The memory for loaded code: one reservation near the program, and the
   offset of its first free byte. */
static unsigned char *arena;
static size_t arena_size;
static size_t arena_used;

/* An object of the program. The arena must be near it. */
static int arena_anchor;

static void engine_abort(const char *message) {
  fprintf(stderr, "aihc repl engine: %s\n", message);
  exit(70);
}

static void write_hexadecimal(FILE *stream, const unsigned char *bytes,
                              size_t length) {
  static const char digits[] = "0123456789abcdef";
  for (size_t index = 0; index < length; index++) {
    fputc(digits[bytes[index] >> 4], stream);
    fputc(digits[bytes[index] & 15], stream);
  }
}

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

/* Write the bytes in the pipes to the protocol. The caller holds
   output_lock. A pipe that has no bytes does not stop the call. */
static void forward_output(void) {
  static const char *const names[2] = {"stdout ", "stderr "};
  unsigned char buffer[4096];
  for (int stream = 0; stream < 2; stream++) {
    for (;;) {
      /* The pipes do not block (O_NONBLOCK). Thus this read does not
         block in the critical section. */
      // NOLINTNEXTLINE(clang-analyzer-unix.BlockInCriticalSection)
      ssize_t count = read(output_pipes[stream], buffer, sizeof buffer);
      if (count <= 0)
        break;
      fputs(names[stream], engine_output);
      write_hexadecimal(engine_output, buffer, (size_t)count);
      fputc('\n', engine_output);
    }
  }
  fflush(engine_output);
}

/* The thread that writes the output of the program while a closure runs.
 */
static void *forward_thread(void *argument) {
  (void)argument;
  struct pollfd descriptors[2] = {{output_pipes[0], POLLIN, 0},
                                  {output_pipes[1], POLLIN, 0}};
  for (;;) {
    int ready = poll(descriptors, 2, -1);
    if (ready < 0 && errno != EINTR)
      return NULL;
    pthread_mutex_lock(&output_lock);
    forward_output();
    pthread_mutex_unlock(&output_lock);
  }
}

/* Write one reply line, after the output of the program. A line break or
   a tab in the text becomes a space, as in the driver of the WebAssembly
   engine. */
static void write_reply(const char *prefix, const char *text) {
  pthread_mutex_lock(&output_lock);
  forward_output();
  fputs(prefix, engine_output);
  for (const char *cursor = text; *cursor != '\0'; cursor++) {
    char character = *cursor;
    fputc(character == '\n' || character == '\r' || character == '\t'
              ? ' '
              : character,
          engine_output);
  }
  fputc('\n', engine_output);
  fflush(engine_output);
  pthread_mutex_unlock(&output_lock);
}

static void reply_ok(const char *text) { write_reply("ok", text); }

static void reply_error(const char *text) { write_reply("error ", text); }

/* The next line from the compiler, without its line break, or NULL at the
   end of the input. The caller frees the line. */
static char *read_line(void) {
  char *line = NULL;
  size_t capacity = 0;
  ssize_t length = getline(&line, &capacity, engine_input);
  if (length < 0) {
    free(line);
    return NULL;
  }
  if (length > 0 && line[length - 1] == '\n')
    line[length - 1] = '\0';
  return line;
}

static void close_on_exec(int descriptor) {
  int flags = fcntl(descriptor, F_GETFD);
  if (flags < 0 || fcntl(descriptor, F_SETFD, flags | FD_CLOEXEC) < 0)
    engine_abort("cannot set the flags of a descriptor");
}

/* Move the protocol away from the standard streams, and send the standard
   output and the standard error to the protocol. */
void aihc_repl_engine_start(void) {
  int input = dup(0);
  int output = dup(1);
  if (input < 0 || output < 0)
    engine_abort("cannot copy the standard streams");
  close_on_exec(input);
  close_on_exec(output);
  int empty = open("/dev/null", O_RDONLY);
  if (empty < 0 || dup2(empty, 0) < 0)
    engine_abort("cannot replace the standard input");
  close(empty);
  for (int stream = 0; stream < 2; stream++) {
    int ends[2];
    if (pipe(ends) < 0 || dup2(ends[1], stream + 1) < 0)
      engine_abort("cannot make the pipes of the standard streams");
    close(ends[1]);
    close_on_exec(ends[0]);
    int flags = fcntl(ends[0], F_GETFL);
    if (flags < 0 || fcntl(ends[0], F_SETFL, flags | O_NONBLOCK) < 0)
      engine_abort("cannot set the flags of a pipe");
    output_pipes[stream] = ends[0];
  }
  engine_input = fdopen(input, "r");
  engine_output = fdopen(output, "w");
  if (engine_input == NULL || engine_output == NULL)
    engine_abort("cannot open the protocol streams");
  pthread_t thread;
  if (pthread_create(&thread, NULL, forward_thread, NULL) != 0)
    engine_abort("cannot start the output thread");
  pthread_detach(thread);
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

/* Reply to the last command, and give the address of the next closure.
   The result is NULL at the end of the input. */
void *aihc_repl_engine_next(void) {
  if (running && failure != NULL) {
    reply_error(failure);
  } else {
    reply_ok("");
  }
  running = 0;
  free(failure);
  failure = NULL;
  for (;;) {
    char *line = read_line();
    if (line == NULL)
      return NULL;
    if (strcmp(line, "start") == 0) {
      reply_ok("");
    } else if (strncmp(line, "symbols ", 8) == 0) {
      command_symbols(line + 8);
    } else if (strncmp(line, "allocate ", 9) == 0) {
      command_allocate(line + 9);
    } else if (strncmp(line, "write ", 6) == 0) {
      command_write(line + 6);
    } else if (strncmp(line, "protect ", 8) == 0) {
      command_protect(line + 8);
    } else if (strncmp(line, "run ", 4) == 0) {
      char *end = NULL;
      unsigned long long address = strtoull(line + 4, &end, 16);
      if (end != line + 4 && *end == '\0' && in_arena((uintptr_t)address, 8)) {
        free(line);
        running = 1;
        return (void *)(uintptr_t)address;
      }
      write_reply("error unknown closure ", line + 4);
    } else {
      write_reply("error the guest cannot do the command ", line);
    }
    free(line);
  }
}

/* The closure raised an exception. */
void aihc_repl_engine_fail(const char *message, int64_t length) {
  size_t size = length < 0 ? 0 : (size_t)length;
  free(failure);
  failure = malloc(size + 1);
  if (failure == NULL)
    engine_abort("out of memory");
  memcpy(failure, message, size);
  failure[size] = '\0';
}
