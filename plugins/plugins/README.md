# plugins

The plugin manager: reads the configuration's `use-plugin` and `library` lines, fetches and builds the plugins they name and the libraries each plugin's `tuna.deps` names, keeps their commits, and reads the configuration again when it reloads. It loads before the configuration, so only `tuna --start=FOLDER` replaces it.
