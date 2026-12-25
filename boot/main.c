#define _GNU_SOURCE
#include <fcntl.h>
#include <limits.h>
#include <signal.h>
#include <stdint.h>
#include <stdio.h>
#include <stdlib.h>
#include <unistd.h>
#ifdef __APPLE__
#include <mach-o/dyld.h>
#endif
#include "host.h"

/* Descriptors the program left open without close-on-exec, such as a listening
   socket, would keep their files and ports from the program started again;
   a blocked signal would stay blocked in it. */
static int restart(const char *program, const char *argv[]) {
  sigset_t none;
  sigemptyset(&none);
  sigprocmask(SIG_SETMASK, &none, NULL);
  /* Marked rather than closed, since the program's other threads may still run
     until the exec and reuse a closed number; Linux before 5.11 cannot
     mark them. */
#ifdef __linux__
  if (close_range(3, ~0U, CLOSE_RANGE_CLOEXEC) != 0) closefrom(3);
#else
  for (int fd = getdtablesize() - 1; fd >= 3; fd--) fcntl(fd, F_SETFD, FD_CLOEXEC);
#endif
  execv(program, (char *const *)argv);
  perror(program);
  return 1;
}

int main(int argc, const char *argv[]) {
  char resolved[PATH_MAX];
#ifdef __APPLE__
  char own[PATH_MAX];
  uint32_t own_size = sizeof own;
  const char *self = _NSGetExecutablePath(own, &own_size) == 0 ? own : NULL;
#else
  const char *self = "/proc/self/exe";
#endif
  const char *program = self && realpath(self, resolved) ? resolved : argv[0];
  int status = host_run(program, argc, argv);
  return host_restart_requested() ? restart(program, argv) : status;
}
