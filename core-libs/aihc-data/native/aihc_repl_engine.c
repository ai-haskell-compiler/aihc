/* The guest side of the native engine of the repl.

   The compiler starts this program, compiles each input to a native
   object, and loads the object into the memory of this process. It does
   not link a library or an executable for an input. The compiler applies
   the relocations itself (Aihc.Native.Load). aihc_native_loader.c gives it
   the memory and the addresses of the symbols of the program. This file
   gives the protocol, the output of the program, and the run of a
   closure.

   The protocol is the protocol of the WebAssembly engine
   (core-libs/aihc-data/wasm/driver.mjs), with more commands. The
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
     symbols, allocate, write, and protect
                               The commands of aihc_native_loader.c.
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

#include <errno.h>
#include <fcntl.h>
#include <poll.h>
#include <pthread.h>
#include <stdint.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <unistd.h>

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

/* The commands that load code: aihc_native_loader.c. */
extern const char *aihc_native_loader_command(char *line);
extern int aihc_native_loader_owns(uintptr_t address, size_t size);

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
    } else if (strncmp(line, "run ", 4) == 0) {
      char *end = NULL;
      unsigned long long address = strtoull(line + 4, &end, 16);
      if (end != line + 4 && *end == '\0' &&
          aihc_native_loader_owns((uintptr_t)address, 8)) {
        free(line);
        running = 1;
        return (void *)(uintptr_t)address;
      }
      write_reply("error unknown closure ", line + 4);
    } else {
      const char *loaded = aihc_native_loader_command(line);
      if (loaded != NULL)
        write_reply("", loaded);
      else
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
