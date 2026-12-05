#ifndef OCHAT_DESCRIPTOR_BIRTH_H
#define OCHAT_DESCRIPTOR_BIRTH_H

#include <stdint.h>
#include <sys/stat.h>
#ifdef __linux__
#include <fcntl.h>
#include <linux/stat.h>
#include <sys/syscall.h>
#include <unistd.h>
#endif

/* Observe the creation time of an already opened object. Filesystems which
   cannot prove it must leave ordinary reads available and decline recovery. */
static inline int ochat_descriptor_birth(int fd, const struct stat *metadata,
                                         int64_t *seconds, int64_t *nanoseconds) {
#if defined(__APPLE__)
  (void)fd;
  *seconds = metadata->st_birthtimespec.tv_sec;
  *nanoseconds = metadata->st_birthtimespec.tv_nsec;
#elif defined(__linux__) && defined(SYS_statx) && defined(STATX_BTIME)
  (void)metadata;
  struct statx extended;
  if (syscall(SYS_statx, fd, "", AT_EMPTY_PATH, STATX_BTIME, &extended) != 0 ||
      (extended.stx_mask & STATX_BTIME) == 0) return 0;
  *seconds = extended.stx_btime.tv_sec;
  *nanoseconds = extended.stx_btime.tv_nsec;
#else
  (void)fd;
  (void)metadata;
  (void)seconds;
  (void)nanoseconds;
  return 0;
#endif
#if defined(__APPLE__) || (defined(__linux__) && defined(SYS_statx) && defined(STATX_BTIME))
  return *seconds > 0 && *nanoseconds >= 0 && *nanoseconds < 1000000000;
#endif
}

#endif
