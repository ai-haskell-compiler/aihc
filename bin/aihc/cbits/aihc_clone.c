/*
 * Make a copy-on-write clone of a file. The build cache uses it to put
 * one artifact in two places without a second copy of its disk blocks.
 *
 * aihc_clone_file returns 0 when it made the clone. It returns 1 when the
 * file system or the platform cannot clone. Then the caller copies the
 * file. In both cases, the destination must not exist before the call.
 */

#if defined(__APPLE__)

#include <copyfile.h>
#include <stddef.h>

int aihc_clone_file(const char *source, const char *destination) {
  /* COPYFILE_CLONE_FORCE fails when the file system cannot clone. */
  return copyfile(source, destination, NULL, COPYFILE_CLONE_FORCE) == 0 ? 0 : 1;
}

#elif defined(__linux__)

#include <fcntl.h>
#include <linux/fs.h>
#include <sys/ioctl.h>
#include <unistd.h>

int aihc_clone_file(const char *source, const char *destination) {
  int input = open(source, O_RDONLY | O_CLOEXEC);
  if (input < 0) {
    return 1;
  }
  int output = open(destination, O_WRONLY | O_CREAT | O_EXCL | O_CLOEXEC, 0644);
  if (output < 0) {
    close(input);
    return 1;
  }
  int result = ioctl(output, FICLONE, input);
  close(input);
  close(output);
  if (result != 0) {
    unlink(destination);
    return 1;
  }
  return 0;
}

#else

int aihc_clone_file(const char *source, const char *destination) {
  (void)source;
  (void)destination;
  return 1;
}

#endif
