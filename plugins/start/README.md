# start

Starts Tuna: reads the command line's flags, which `tuna --help` lists, then has the plugin manager, `plugins`, install and load what the configuration names. `tuna --install` installs the libraries Tuna's own plugins name and compiles every plugin; `tuna --test` and `--test-file=` hand over to `test-runner`, which nothing else loads.

start and `plugins` load before the configuration is read, so no line in it replaces them; `tuna --start=FOLDER` loads start from FOLDER instead, and the install gives what FOLDER does not hold.
