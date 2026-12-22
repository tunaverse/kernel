# start

Starts Tuna: reads the command line's flags, which `tuna --help` lists, then has the plugin manager, `plugins`, install and load what the configuration reaches. `tuna --install` installs and compiles everything the configuration reaches without running it; `tuna --update NAME=COMMIT` updates the configuration's plugins, moving the sources named; `tuna --library-directories` prints the library folders of the plugins in the working folder, for a tool that reads their source; `tuna --test` and `--test-file=` hand over to `test-runner`, which nothing else loads.

start and `plugins` load before the configuration is read, so no line in it replaces them; `tuna --start=FOLDER` loads start from FOLDER instead, and the program gives what FOLDER does not hold.
