# test-runner

`tuna --test PATH…` runs test files, each in a child Tuna with a home of its own whose configuration takes every plugin from the working tree the file is in; a plugin folder stands for the `.ss` files in its `tests/`. A plugin's test modules sit in its `tests/lib`, named after it with `-test`. `tests/tuna.manifest` names chez-test, which gives every test file `(test)`.
