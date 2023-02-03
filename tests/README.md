# Tests for hole2

All tests are published under the GPLv3 or higher (because they use 
bash_test_tools from https://github.com/thorsteinssonh/bash_test_tools
which is published under GPLv3+).

1. install hole under a PREFIX directory, eg
   ```
   PREFIX=/usr/local
   make install PREFIX=$PREFIX install
   ```

2. run the test script with
   ```
   PREFIX=${PREFIX} ./test_hole2.sh
   ```
   from the tests/ directory.


