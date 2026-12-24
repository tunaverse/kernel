/* Runs Tuna on the calling thread and returns its exit status once Tuna has
   ended. program is the path, as realpath gives it, whose folder holds
   Tuna's plugins; argv[0] is the name it was run by. Once in a process:
   threads of the ended Tuna stay blocked in C, and Chez cannot start again
   beside them. */
int tuna_run(const char *program, int argc, const char *argv[]);

/* Whether the Tuna that ended asked to be started again. */
int tuna_restart_requested(void);
