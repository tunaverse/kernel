# plugins

The plugin manager: reads the configuration's `use-plugin` and `library` lines, fetches and builds the plugins they name and the libraries each plugin's `tuna.deps` names, and keeps their commits. A plugin installed while Tuna runs loads at once; an update or a removal takes effect when Tuna restarts. It loads before the configuration, so only `tuna --start=FOLDER` replaces it.
