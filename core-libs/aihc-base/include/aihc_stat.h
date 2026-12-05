/*
 * The struct stat accessors of System.Posix.Internals.
 *
 * A Haskell module cannot read a field of a C structure or ask for its
 * size. These inline functions do that against the platform headers, and
 * each capi import of System.Posix.Internals calls one of them.
 */
#ifndef AIHC_STAT_H
#define AIHC_STAT_H

#include <sys/stat.h>
#include <sys/types.h>
#include <time.h>

#define AIHC_SIZEOF_STAT ((int)sizeof(struct stat))

static inline mode_t aihc_st_mode(struct stat *st) { return st->st_mode; }
static inline off_t aihc_st_size(struct stat *st) { return st->st_size; }
static inline time_t aihc_st_mtime(struct stat *st) { return st->st_mtime; }
static inline dev_t aihc_st_dev(struct stat *st) { return st->st_dev; }
static inline ino_t aihc_st_ino(struct stat *st) { return st->st_ino; }

static inline int aihc_s_isreg(mode_t mode) { return S_ISREG(mode); }
static inline int aihc_s_isdir(mode_t mode) { return S_ISDIR(mode); }
static inline int aihc_s_ischr(mode_t mode) { return S_ISCHR(mode); }
static inline int aihc_s_isblk(mode_t mode) { return S_ISBLK(mode); }
static inline int aihc_s_isfifo(mode_t mode) { return S_ISFIFO(mode); }
static inline int aihc_s_issock(mode_t mode) { return S_ISSOCK(mode); }

/* The size of a regular file, with one fstat call. The result is -1 for a
   descriptor that is not a regular file, and for an fstat error. Then the
   caller finds the size with lseek. */
static inline long long aihc_regular_file_size(int descriptor) {
  struct stat st;
  if (fstat(descriptor, &st) != 0 || !S_ISREG(st.st_mode)) {
    return -1;
  }
  return (long long)st.st_size;
}

/* Whether a descriptor is a directory. The result is 0 for an fstat
   error, and then a read gives the error. */
static inline int aihc_fd_is_directory(int descriptor) {
  struct stat st;
  return fstat(descriptor, &st) == 0 && S_ISDIR(st.st_mode);
}

#endif
