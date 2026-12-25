#define _GNU_SOURCE
#include <errno.h>
#include <fcntl.h>
#include <signal.h>
#include <stdlib.h>
#include <string.h>
#include <unistd.h>
#ifdef __APPLE__
#include <TargetConditionals.h>
#endif
#include "scheme.h"
#include "host.h"

extern char _binary_petite_boot_start[], _binary_petite_boot_end[];
extern char _binary_scheme_boot_start[], _binary_scheme_boot_end[];
extern char _binary_program_boot_start[], _binary_program_boot_end[];

/* Chez runs its signal handlers only once the main thread runs Scheme code
   again, which an idle program never does, so a taken signal is written to a
   pipe that a thread of the kernel waits on. The write end never blocks: a
   handler that waited for a full pipe would never return. */
static int signal_pipe[2];

static void write_signal(int sig) {
  int saved = errno;
  unsigned char number = (unsigned char)sig;
  ssize_t written = write(signal_pipe[1], &number, 1);
  (void)written;
  errno = saved;
}

/* SA_RESTART, so that a signal cuts short fewer of other threads' system calls. */
static int host_take_signal(int sig) {
  struct sigaction action;
  memset(&action, 0, sizeof action);
  action.sa_handler = write_signal;
  sigemptyset(&action.sa_mask);
  action.sa_flags = SA_RESTART;
  return sigaction(sig, &action, NULL);
}

static int host_wait_signal(void) {
  unsigned char number;
  for (;;) {
    ssize_t n = read(signal_pipe[0], &number, 1);
    if (n == 1) return number;
    if (n < 0 && errno == EINTR) continue;
    return -1;
  }
}

static int restart_requested;

static void host_request_restart(void) {
  restart_requested = 1;
}

int host_restart_requested(void) {
  return restart_requested;
}

/* Chez's machine type does not say: portable bytecode's names no system. */
static const char *host_system(void) {
#if defined(__linux__)
  return "linux";
#elif defined(__APPLE__) && TARGET_OS_IOS
  return "ios";
#elif defined(__APPLE__) && TARGET_OS_OSX
  return "macos";
#else
#error "this system is not known"
#endif
}

int host_run(const char *program, int argc, const char *argv[]) {
#ifdef __linux__
  if (pipe2(signal_pipe, O_CLOEXEC) != 0) return 1;
#else
  if (pipe(signal_pipe) != 0) return 1;
  if (fcntl(signal_pipe[0], F_SETFD, FD_CLOEXEC) != 0) return 1;
  if (fcntl(signal_pipe[1], F_SETFD, FD_CLOEXEC) != 0) return 1;
#endif
  if (fcntl(signal_pipe[1], F_SETFL, O_NONBLOCK) != 0) return 1;
  /* Chez takes signals too, and gives none back when it ends. */
  static struct sigaction before[NSIG];
  for (int sig = 1; sig < NSIG; sig++) sigaction(sig, NULL, &before[sig]);
  /* Chez gives scheme-start every argument but argv[0], so the program's
     path goes first. */
  const char **arguments = malloc((argc + 2) * sizeof(char *));
  if (arguments == NULL) return 1;
  arguments[0] = argv[0];
  arguments[1] = program;
  for (int i = 1; i <= argc; i++) arguments[i + 1] = argv[i];
  Sscheme_init(0);
  Sregister_boot_file_bytes("petite", _binary_petite_boot_start,
                            _binary_petite_boot_end - _binary_petite_boot_start);
  Sregister_boot_file_bytes("scheme", _binary_scheme_boot_start,
                            _binary_scheme_boot_end - _binary_scheme_boot_start);
  Sregister_boot_file_bytes("program", _binary_program_boot_start,
                            _binary_program_boot_end - _binary_program_boot_start);
  Sbuild_heap(argv[0], 0);
  Sforeign_symbol("host_take_signal", (void *)host_take_signal);
  Sforeign_symbol("host_wait_signal", (void *)host_wait_signal);
  Sforeign_symbol("host_request_restart", (void *)host_request_restart);
  Sforeign_symbol("host_system", (void *)host_system);
  int status = Sscheme_start(argc + 1, arguments);
  for (int sig = 1; sig < NSIG; sig++) sigaction(sig, &before[sig], NULL);
  Sscheme_deinit();
  free(arguments);
  return status;
}
