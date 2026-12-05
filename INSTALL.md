# Installation of the open source version of HOLE

To build the HOLE programs from source, follow the instructions
below. All platforms use the `gfortran` compiler. The following
platforms are tested in CI:

- Linux (x86_64, aarch64/arm64), see [Compiling from source on Linux or macOS](#compiling-from-source-on-linux-or-macos)
- macOS (x86_64, arm64), see [Compiling from source on Linux or macOS](#compiling-from-source-on-linux-or-macos)
- Windows (x86_64), see [Compiling from source on Windows](#compiling-from-source-on-windows)

Pre-built conda-forge packages are available for some platforms;
see [README.md](README.md#conda-forge-packages).


## Compiling from source on Linux or macOS

If your Fortran compiler is `gfortran` then all the defaults should
work for you and you can say

     cd src
     make -j 4

(where `-j 4` will run on four cores -- adjust as necessary).


If you have another Fortran compiler then you need to *always set the
`FC` variable when you invoke `make`*. In the example below I use
`FC=gfortran-mp-15` to show how to set it. 

    cd src
    make -j 4 FC=gfortran-mp-15
	

By default, `hole` and other binaries are put in the `exe` directory
at the root of the distribution.

The build only runs the compiler and standard tools (`sed`, `ar`) and
never executes any of the compiled programs, so it also works when
cross-compiling (e.g., in conda-forge builds).


### Installation of standard executables

If you want to install the **standard HOLE executables** (`hole`,
`sph_process`, `sos_triangle`, `qpt_conv`) and data files in a
*different location* than the `exe` directory then set the `PREFIX`
Makefile variable. For example, to install in `$HOME/hole2` run

    cd src
    make PREFIX=$HOME/hole2 install 

(Executables will be by default in `BIN_DIR=$PREFIX/bin` and data in
`DATA_DIR=$PREFIX/share/hole2`.)

The core executables are the ones used in the [HOLE: Example
Application](http://www.holeprogram.org/doc/index.html#_example_application)
in the official docs.

If you used a custom FORTRAN compiler, specify it again

    cd src
    make PREFIX=$HOME/hole2 FC=gfortran-mp-15 install 


### Installation of other executables

The hole distribution contains other executables that can be installed
separately:

For the **optional programs** (`labqpt`, `qplot`,
`vdwdot`, `vmd_triangles_to_lines`):

    cd src
    make PREFIX=$HOME/hole2 install-opt 

For the **2D mapping programs** (`make_post_map`, `bln2gnu`,
`make_post2gnu`, `capost2gnu`, `grd2gnu`):

    cd src
    make PREFIX=$HOME/hole2 install-2dmap

(Note that in all cases you need the `FC` variable for a custom FORTRAN 
compiler as explained above.)
### Cleaning up

After installation, or to start again from a clean source tree,
you can remove intermediate files with

    cd src
    make clean


## Compiling from source on Windows

On Windows, HOLE can be compiled with `gfortran` from
[MSYS2](https://www.msys2.org/). Install MSYS2, open an MSYS2 terminal
and install the compiler with

    pacman -S mingw-w64-ucrt-x86_64-gcc-fortran

Then open a PowerShell window and run the build script in the `src`
directory

    cd src
    Set-ExecutionPolicy -Scope Process -ExecutionPolicy Bypass
    .\build_windows.ps1

(The script expects MSYS2 in its default location `C:\msys64`. If you
use a different compiler, set the `FC` and `CC` environment variables
before you run the script.)

All executables (`hole.exe`, `sph_process.exe`, ...) are put in the
`exe` directory at the root of the distribution. The executables do
not need MSYS2 to run, so you can use them directly from `exe` or copy
them to any other directory. The radius files are in the `rad`
directory.

If you want to install the executables and the radius files in a
*different location* then use the `-Prefix` option. For example, to
install in `C:\hole2` run

    .\build_windows.ps1 -Prefix C:\hole2

(Executables will be in `C:\hole2\bin` and data in
`C:\hole2\share\hole2`.)


## Version information

All programs print a header with the HOLE release, its date and the
license, for example

     HOLE release 2.3.2 (03 December 2026)
     
     usage subject to Apache License, Version 2.0
     see http://www.apache.org/licenses/LICENSE-2.0


These values are taken from the `HoleVersion`, `HoleDate`,
`HoleBuildDetail` and `HoleRestrict` variables in
[`source.apache`](source.apache) when the file `src/vertim.f` is
generated from the template `src/vertim.f.in` during the build. You
do not need to do anything for a normal build.

If you modify the sources then you should consider changing
`HoleVersion` or `HoleBuildDetail` so that your binaries can be told
apart from the official release. Any of the four values can be
overridden without editing `source.apache`, as described below. (The
values must be short enough for the generated lines of `vertim.f` to
fit into 72 columns.)


### Linux and macOS

Set a `make` variable of the same name, for example

    cd src
    make HoleBuildDetail="modified version, based on HOLE 2.3.2"

or set an environment variable of the same name

    cd src
    export HoleBuildDetail="modified version, based on HOLE 2.3.2"
    make

`src/vertim.f` is checked on every `make`, so a changed value is
picked up without `make clean`, and only `vertim.f` is recompiled.

**Note**: If you set the variables as make variables then you **must
use the same values again** when running `make install`, e.g.,

    make HoleBuildDetail="modified version, based on HOLE 2.3.2" install

otherwise the binaries are rebuilt with the defaults from
`source.apache`.


### Windows

`build_windows.ps1` reads the same variables from `source.apache`.
To override a value, set an environment variable of the same name in
the PowerShell window before running the script, for example

    cd src
    $env:HoleBuildDetail = "modified version, based on HOLE 2.3.2"
    .\build_windows.ps1

The variable stays set for the rest of the PowerShell session; remove
it with `Remove-Item Env:HoleBuildDetail` to go back to the value in
`source.apache`.
