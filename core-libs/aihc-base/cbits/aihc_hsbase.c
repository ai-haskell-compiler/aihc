/*
 * The C functions of the base package of GHC that packages import.
 *
 * In GHC, base compiles these functions out of line. Hackage packages call
 * them with ccall imports, for example
 * "HsBase.h __hscore_o_rdonly" in unliftio. Without these definitions,
 * the link of such a package stops with an undefined reference.
 *
 * A platform that does not define a flag gets the value 0, as in GHC.
 */
#include <fcntl.h>
#include <stdio.h>

#ifndef O_NOCTTY
#define O_NOCTTY 0
#endif
#ifndef O_NONBLOCK
#define O_NONBLOCK 0
#endif
#ifndef O_BINARY
#define O_BINARY 0
#endif

/* GHC gives these reserved names, and packages link against them. */
// NOLINTBEGIN(bugprone-reserved-identifier)
int __hscore_o_rdonly(void);
int __hscore_o_wronly(void);
int __hscore_o_rdwr(void);
int __hscore_o_append(void);
int __hscore_o_creat(void);
int __hscore_o_excl(void);
int __hscore_o_trunc(void);
int __hscore_o_noctty(void);
int __hscore_o_nonblock(void);
int __hscore_o_binary(void);

int __hscore_o_rdonly(void) { return O_RDONLY; }
int __hscore_o_wronly(void) { return O_WRONLY; }
int __hscore_o_rdwr(void) { return O_RDWR; }
int __hscore_o_append(void) { return O_APPEND; }
int __hscore_o_creat(void) { return O_CREAT; }
int __hscore_o_excl(void) { return O_EXCL; }
int __hscore_o_trunc(void) { return O_TRUNC; }
int __hscore_o_noctty(void) { return O_NOCTTY; }
int __hscore_o_nonblock(void) { return O_NONBLOCK; }
int __hscore_o_binary(void) { return O_BINARY; }
// NOLINTEND(bugprone-reserved-identifier)

/*
 * Write a format string and its one argument to the standard error output.
 * The base package of GHC also has this function, and packages such as
 * text-show import it.
 */
void debugBelch2(const char *format, char *argument);

void debugBelch2(const char *format, char *argument) {
  (void)fprintf(stderr, format, argument);
}
