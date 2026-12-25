/* Runs the program on the calling thread and returns its exit status once the program has
   ended. program is the path, as realpath gives it, whose folder holds
   the program's plugins; argv[0] is the name it was run by. Once in a process:
   threads of the ended program stay blocked in C, and Chez cannot start again
   beside them. */
int host_run(const char *program, int argc, const char *argv[]);

/* Whether the program that ended asked to be started again. */
int host_restart_requested(void);
