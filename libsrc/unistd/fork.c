#include "unistd.h"
#include "_syscall.h"

#if defined(__NR_fork)
pid_t fork(void) {
  pid_t ret;
  SYSCALL_RET(__NR_fork, ret);
  SET_ERRNO(ret);
  return ret;
}

#elif defined(__NR_clone)
#include "signal.h"

static pid_t _clone(unsigned long flags, void *stack, int *ptid, unsigned long tls, int *ctid) {
  pid_t ret;
  SYSCALL_RET(__NR_clone, ret, "r"(flags), "r"(stack), "r"(ptid), "r"(tls), "r"(ctid));
  SET_ERRNO(ret);
  return ret;
}

pid_t fork(void) {
  return _clone(SIGCHLD, NULL, NULL, 0, NULL);
}

#elif defined(__NR_clone3)
#include "signal.h"

pid_t fork(void) {
  struct clone_args cl_args = {
    .exit_signal = SIGCHLD,
  };
  return clone3(&cl_args, sizeof(cl_args));
}
#endif
