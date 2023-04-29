#include "unistd.h"
#include "_syscall.h"

#if defined(__NR_dup2)
int dup2(int oldfd, int newfd) {
  int ret;
  SYSCALL_RET(__NR_dup2, ret, "r"(oldfd), "r"(newfd));
  SET_ERRNO(ret);
  return ret;
}

#elif defined(__NR_dup3)
#include "sys/stat.h"

int dup2(int oldfd, int newfd) {
  if (oldfd == newfd) {
    struct stat st;
    if (fstat(oldfd, &st) != 0)
      return -1;
    return newfd;
  }
  return dup3(oldfd, newfd, 0);
}
#endif
