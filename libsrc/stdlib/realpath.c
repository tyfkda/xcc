/* realpath.c - Return the canonicalized absolute pathname */
#include <errno.h>
#include <limits.h>
#include <stdbool.h>
#include <stdlib.h>
#include <string.h>
#include <sys/stat.h>
#include <unistd.h>

#if !defined(__wasm)

#define MAX_SYMLINKS  40

static int resolve_path(const char *path, char *result) {
  char work[PATH_MAX];
  size_t res_len;

  if (path[0] == '/') {
    result[0] = '/';
    result[1] = '\0';
    res_len = 1;
    ++path;
  } else {
    if (getcwd(result, PATH_MAX) == NULL)
      return -1;
    res_len = strlen(result);
    if (res_len == 0) {
      result[0] = '/';
      result[1] = '\0';
      res_len = 1;
    }
  }

  size_t path_len = strlen(path);
  if (path_len >= sizeof(work)) {
    errno = ENAMETOOLONG;
    return -1;
  }
  memcpy(work, path, path_len + 1);

  int symlinks = 0;
  char *p = work;
  while (*p != '\0') {
    while (*p == '/')
      ++p;
    if (*p == '\0')
      break;

    char *end = strchr(p, '/');
    bool has_trailing_slash = (end != NULL);
    if (end == NULL)
      end = p + strlen(p);
    size_t comp_len = end - p;

    if (comp_len == 1 && p[0] == '.') {
      p = end;
      continue;
    }

    if (comp_len == 2 && p[0] == '.' && p[1] == '.') {
      if (res_len > 1) {
        while (res_len > 1 && result[res_len - 1] != '/')
          --res_len;
        if (res_len > 1)
          --res_len;
        result[res_len] = '\0';
      }
      p = end;
      continue;
    }

    size_t prev_len = res_len;
    size_t sep = (res_len > 1) ? 1 : 0;
    if (res_len + sep + comp_len >= PATH_MAX) {
      errno = ENAMETOOLONG;
      return -1;
    }
    if (sep)
      result[res_len++] = '/';
    memcpy(result + res_len, p, comp_len);
    res_len += comp_len;
    result[res_len] = '\0';

    // Use readlink() directly instead of lstat() so it also works on
    // environments like spike/pk on macOS where fstatat(AT_SYMLINK_NOFOLLOW)
    // fails with EINVAL due to flag mismatch.
    char linkbuf[PATH_MAX];
    int saved_errno = errno;
    ssize_t link_len = readlink(result, linkbuf, sizeof(linkbuf) - 1);
    if (link_len >= 0) {
      if (++symlinks > MAX_SYMLINKS) {
        errno = ELOOP;
        return -1;
      }
      linkbuf[link_len] = '\0';

      size_t rest_len = strlen(end);
      if ((size_t)link_len + rest_len >= sizeof(work)) {
        errno = ENAMETOOLONG;
        return -1;
      }
      char next[PATH_MAX];
      memcpy(next, linkbuf, link_len);
      memcpy(next + link_len, end, rest_len + 1);
      memcpy(work, next, link_len + rest_len + 1);
      p = work;

      if (linkbuf[0] == '/') {
        result[0] = '/';
        result[1] = '\0';
        res_len = 1;
      } else {
        res_len = prev_len;
        result[res_len] = '\0';
      }
      continue;
    }

    if (errno != EINVAL)
      return -1;
    errno = saved_errno;

    if (has_trailing_slash) {
      struct stat st;
      if (stat(result, &st) < 0)
        return -1;
      if (!S_ISDIR(st.st_mode)) {
        errno = ENOTDIR;
        return -1;
      }
    }

    p = end;
  }

  return 0;
}

#else  // __wasm

extern ssize_t _canonicalize_path_cwd(char *buf, ssize_t size, const char *path);

static int resolve_path(const char *path, char *result) {
  ssize_t len = _canonicalize_path_cwd(result, PATH_MAX, path);
  if (len < 0) {
    errno = ENOENT;
    return -1;
  }
  if (len >= PATH_MAX) {
    errno = ENAMETOOLONG;
    return -1;
  }

  bool has_trailing_slash = (len > 1 && result[len - 1] == '/');
  if (has_trailing_slash)
    result[--len] = '\0';

  struct stat st;
  if (stat(result, &st) < 0)
    return -1;
  if (has_trailing_slash && !S_ISDIR(st.st_mode)) {
    errno = ENOTDIR;
    return -1;
  }
  return 0;
}
#endif

char *realpath(const char *path, char *resolved_path) {
  if (path == NULL) {
    errno = EINVAL;
    return NULL;
  }
  if (*path == '\0') {
    errno = ENOENT;
    return NULL;
  }

  void *allocated = NULL;
  if (resolved_path == NULL) {
    resolved_path = allocated = malloc(PATH_MAX);
    if (resolved_path == NULL)
      return NULL;
  }

  if (resolve_path(path, resolved_path) == 0)
    return resolved_path;

  free(allocated);
  return NULL;
}
