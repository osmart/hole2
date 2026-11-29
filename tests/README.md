# Tests for hole2

All tests are published under the GPLv3 or higher (because they use 
bash_test_tools from https://github.com/thorsteinssonh/bash_test_tools
which is published under GPLv3+). (`bash_test_tools` is included and
was modified to (1) work on macOS (with reduced functionality) and (2)
to work inside dumb TERM environments such as GitHub actions.)

1. install hole under a PREFIX directory, eg
   ```
   PREFIX=${HOME}/hole2
   make PREFIX=$PREFIX install
   ```

2. run the test script with
   ```
   PREFIX=${PREFIX} ./test_hole2.sh
   ```
   from the tests/ directory.

Note that at the moment only `hole2`, `sph_process`, and `sos_triangle` are
tested.


