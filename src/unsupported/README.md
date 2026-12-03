The machine_dep.* files in this directory are maintained for historical
reasons but they are not supported anymore. The machine_dep.g77 and 
machine_dep.win64 in the src/ directory are known to work on Linux/macOS
and Windows64 (with msys2) and contain changes that are not present in
the files in the src/unsupported/machine_dep.*; importantly, the sources
themselves were also changed and will therefore not compile cleanly 
anymore with the unsupported files.

See PR https://github.com/osmart/hole2/pull/22/ for when the first changes
were made. Commit 72222c23a95c84ea26da29f3f7321d6866575d4d is the last one
that may compile with the unsupported files.

