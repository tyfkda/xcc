#include "unistd.h"
#include "_syscall.h"

#if defined(__NR_dup3)
int dup3(int oldfd, int newfd, int flags) {
  int ret;
  SYSCALL_RET(__NR_dup3, ret, "r"(oldfd), "r"(newfd), "r"(flags));
  SET_ERRNO(ret);
  return ret;
}
#endif
