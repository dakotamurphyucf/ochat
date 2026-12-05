#define _GNU_SOURCE
#include <caml/alloc.h>
#include <caml/memory.h>
#include <caml/mlvalues.h>
#include <caml/unixsupport.h>
#include <dirent.h>
#include <errno.h>
#include <fcntl.h>
#include <inttypes.h>
#include <stdio.h>
#include <string.h>
#include <sys/stat.h>
#include <sys/xattr.h>
#include <unistd.h>

#ifdef __APPLE__
#include <sys/acl.h>
#include <sys/attr.h>
#include <sys/mount.h>
#endif
#include "descriptor_birth.h"

CAMLprim value ochat_workspace_file_birth(value descriptor) {
  CAMLparam1(descriptor);
  int fd = Int_val(descriptor);
  struct stat status;
  int64_t seconds, nanoseconds;
  if (fstat(fd, &status) < 0 ||
      !ochat_descriptor_birth(fd, &status, &seconds, &nanoseconds))
    CAMLreturn(caml_copy_string(""));
  char text[48];
  snprintf(text, sizeof(text), "%" PRId64 ".%09" PRId64, seconds, nanoseconds);
  CAMLreturn(caml_copy_string(text));
}

/* Keep unsupported extended metadata on the original object. Never silently
   discard ACLs, file flags or extended attributes when replacing a file. */
CAMLprim value ochat_workspace_file_plain_metadata(value descriptor) {
  CAMLparam1(descriptor);
  int fd = Int_val(descriptor);
#ifdef __APPLE__
  struct stat status;
  if (fstat(fd, &status) < 0) caml_uerror("fstat", Nothing);
  if (status.st_flags != 0) CAMLreturn(Val_false);
  acl_t acl = acl_get_fd_np(fd, ACL_TYPE_EXTENDED);
  if (acl != NULL) {
    acl_entry_t first;
    int result = acl_get_entry(acl, ACL_FIRST_ENTRY, &first);
    int error = errno;
    acl_free(acl);
    if (result == 0) CAMLreturn(Val_false);
    /* FIRST_ENTRY on this kernel-returned, empty ACL reports EINVAL. */
    if (error != EINVAL) {
      errno = error;
      caml_uerror("acl_get_entry", Nothing);
    }
  } else if (errno != ENOENT) {
    caml_uerror("acl_get_fd_np", Nothing);
  }
  /* macOS can attach this system attribute even to a fresh plain file.
     A newly created inode receives its own provenance. */
  static const char provenance[] = "com.apple.provenance";
  char names[sizeof(provenance)];
  ssize_t attrs = flistxattr(fd, names, sizeof(names), 0);
  if (attrs < 0 && errno == ERANGE) CAMLreturn(Val_false);
  if (attrs == sizeof(provenance) && memcmp(names, provenance, sizeof(names)) == 0)
    CAMLreturn(Val_true);
#elif defined(__linux__)
  ssize_t attrs = flistxattr(fd, NULL, 0);
#else
#error "Workspace file custody requires a supported metadata implementation"
#endif
  if (attrs < 0) caml_uerror("flistxattr", Nothing);
  CAMLreturn(Val_bool(attrs == 0));
}

/* The caller supplies a single validated child. Eio's confined resolver may
   follow a symlink as part of its resolution and sends different flags on
   different backends. Use the same literal leaf flags on both platforms. */
CAMLprim value ochat_workspace_file_open_child(value parent, value name, value directory) {
  CAMLparam3(parent, name, directory);
  int flags = O_RDONLY | O_NONBLOCK | O_NOFOLLOW | O_CLOEXEC;
  if (Bool_val(directory)) flags |= O_DIRECTORY;
  int fd = openat(Int_val(parent), String_val(name), flags);
  if (fd < 0) caml_uerror("openat workbench member", Nothing);
  CAMLreturn(Val_int(fd));
}

CAMLprim value ochat_workspace_file_permissions(value descriptor, value mode, value uid, value gid) {
  CAMLparam4(descriptor, mode, uid, gid);
  int fd = Int_val(descriptor);
  struct stat status;
  if (fstat(fd, &status) < 0) caml_uerror("fstat", Nothing);
  if ((status.st_uid != (uid_t)Int64_val(uid) || status.st_gid != (gid_t)Int64_val(gid)) &&
      fchown(fd, (uid_t)Int64_val(uid), (gid_t)Int64_val(gid)) < 0)
    caml_uerror("fchown", Nothing);
  if (fchmod(fd, (mode_t)Int_val(mode)) < 0) caml_uerror("fchmod", Nothing);
  CAMLreturn(Val_unit);
}

CAMLprim value ochat_workspace_file_rename_exclusive(value parent, value from, value to) {
  CAMLparam3(parent, from, to);
  int fd = Int_val(parent);
  int result;
#ifdef __APPLE__
  result = renameatx_np(fd, String_val(from), fd, String_val(to), RENAME_EXCL);
#elif defined(SYS_renameat2)
  result = syscall(SYS_renameat2, fd, String_val(from), fd, String_val(to), 1 /* RENAME_NOREPLACE */);
#else
  result = -1;
  errno = ENOSYS;
#endif
  if (result < 0) caml_uerror("rename without replacement", Nothing);
  CAMLreturn(Val_unit);
}

/* Open a new directory stream on the anchored inode. Stop after the first
   surplus entry so untrusted directory contents cannot grow memory or work. */
CAMLprim value ochat_workspace_directory_has_entry_count(value directory, value count) {
  CAMLparam2(directory, count);
  int fd = openat(Int_val(directory), ".", O_RDONLY | O_DIRECTORY | O_CLOEXEC);
  if (fd < 0) caml_uerror("openat working-copy directory", Nothing);
  DIR *stream = fdopendir(fd);
  if (stream == NULL) {
    int error = errno;
    close(fd);
    errno = error;
    caml_uerror("fdopendir working copy", Nothing);
  }
  intnat remaining = Long_val(count);
  errno = 0;
  struct dirent *entry;
  while ((entry = readdir(stream)) != NULL) {
    if (strcmp(entry->d_name, ".") == 0 || strcmp(entry->d_name, "..") == 0)
      continue;
    if (--remaining < 0) break;
  }
  int error = errno;
  if (closedir(stream) < 0 && error == 0) error = errno;
  if (error != 0) {
    errno = error;
    caml_uerror("readdir working copy", Nothing);
  }
  CAMLreturn(Val_bool(remaining == 0));
}

CAMLprim value ochat_workspace_file_can_exchange(value parent) {
  CAMLparam1(parent);
#ifdef __APPLE__
  int fd = Int_val(parent);
  struct statfs volume;
  struct attrlist query = {
    .bitmapcount = ATTR_BIT_MAP_COUNT,
    .volattr = ATTR_VOL_INFO | ATTR_VOL_CAPABILITIES
  };
  struct { uint32_t length; vol_capabilities_attr_t attributes; } reply;
  if (fstatfs(fd, &volume) < 0) caml_uerror("fstatfs", Nothing);
  /* Scope the Darwin implementation to the locally qualified kernel driver.
     Virtual and remote filesystems can implement different rename semantics. */
  if (!(volume.f_flags & MNT_LOCAL) || strcmp(volume.f_fstypename, "apfs") != 0)
    CAMLreturn(Val_false);
  if (fgetattrlist(fd, &query, &reply, sizeof(reply), 0) < 0)
    caml_uerror("fgetattrlist volume capabilities", Nothing);
  uint32_t supported = reply.attributes.capabilities[VOL_CAPABILITIES_INTERFACES];
  uint32_t valid = reply.attributes.valid[VOL_CAPABILITIES_INTERFACES];
  CAMLreturn(Val_bool((supported & valid & VOL_CAP_INT_RENAME_SWAP) != 0));
#elif defined(SYS_renameat2)
  /* The exchange syscall itself rejects an unsupported Linux filesystem. */
  CAMLreturn(Val_true);
#else
  CAMLreturn(Val_false);
#endif
}

CAMLprim value ochat_workspace_file_exchange(value from_dir, value from, value to_dir, value to) {
  CAMLparam4(from_dir, from, to_dir, to);
  int result;
#ifdef __APPLE__
  result = renameatx_np(Int_val(from_dir), String_val(from), Int_val(to_dir), String_val(to),
                       RENAME_SWAP | RENAME_NOFOLLOW_ANY);
#elif defined(SYS_renameat2)
  result = syscall(SYS_renameat2, Int_val(from_dir), String_val(from), Int_val(to_dir), String_val(to),
                   2 /* RENAME_EXCHANGE */);
#else
  result = -1;
  errno = ENOSYS;
#endif
  if (result < 0) caml_uerror("exchange workbench source", Nothing);
  CAMLreturn(Val_unit);
}
