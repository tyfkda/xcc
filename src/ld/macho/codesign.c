#include "../config.h"
#include "codesign.h"

#include <stdio.h>
#include <stdlib.h>
#include <sys/wait.h>
#include <unistd.h>

bool adhoc_codesign(const char *ofn) {
  pid_t pid = fork();
  if (pid < 0) {
    perror("fork failed");
    return false;
  }
  if (pid == 0) {
    char *argv[] = {"codesign", "-s", "-", "-f", (char*)ofn, NULL};
    execvp("codesign", argv);
    perror("codesign failed");
    return false;
  }
  int status = 0;
  if (waitpid(pid, &status, 0) < 0) {
    perror("waitpid failed");
    return false;
  }
  return WIFEXITED(status) && WEXITSTATUS(status) == 0;
}
