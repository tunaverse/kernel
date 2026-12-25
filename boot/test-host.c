#include <pthread.h>
#include <signal.h>
#include <stdio.h>
#include <unistd.h>
#include "host.h"

static const char *program, *arguments[] = {"example", "one", "two words", NULL};
static int status = -1;
static volatile sig_atomic_t interrupted;

static void note_interrupt(int sig) { (void)sig; interrupted = 1; }

static void *run(void *unused) {
  (void)unused;
  status = host_run(program, 3, arguments);
  return NULL;
}

int main(int argc, char *argv[]) {
  pthread_t thread;
  if (argc != 2) return 2;
  program = argv[1];
  signal(SIGINT, note_interrupt);
  alarm(60);
  if (pthread_create(&thread, NULL, run, NULL) != 0 || pthread_join(thread, NULL) != 0) return 2;
  printf("status %d, restart %d\n", status, host_restart_requested());
  raise(SIGINT);
  usleep(100000);
  printf("interrupted %d\n", (int)interrupted);
  return 0;
}
