# hole

[![CI](https://github.com/osmart/hole2/actions/workflows/ci.yml/badge.svg)](https://github.com/osmart/hole2/actions/workflows/ci.yml) [![Anaconda-Server Badge](https://anaconda.org/conda-forge/hole2/badges/version.svg)](https://anaconda.org/conda-forge/hole2) [![License Apache 2.0](https://anaconda.org/conda-forge/hole2/badges/license.svg)](https://anaconda.org/conda-forge/hole2)

A program to analyze the pore dimensions of ion channels. 

Please see the homepage http://www.holeprogram.org/ for further information.

## Supported platforms

* Linux (x86_64 and aarch64/arm64 tested)
* macOS (arm64 and Intel (x86_64) tested)
* Windows (x86_64 tested)

## Installation

The hole suite of programs can be compiled on all supported platforms from source with a working *gfortran* compiler.
*conda-forge* packages are available for some platforms.

Pre-built binaries of (very) old versions of hole can be found at http://www.holeprogram.org/.


### From source

**Source code** is available at https://github.com/osmart/hole2/ . Compiling requires a working FORTRAN compiler and is fully supported on **Linux** and **macOS**; on **Windows** `hole2` can be compiled with `gfortran` from MSYS2. See [INSTALL.md](INSTALL.md) for installation instructions.


### conda-forge packages

* For **Linux**, the [hole2 conda-forge package](https://anaconda.org/conda-forge/hole2) is  available and can be installed with
  ```bash
  mamba install -c conda-forge hole2
  ```
* For **macOS** with *Intel chips* (x86_64)  an _experimental_ conda-forge [hole2 package](https://anaconda.org/conda-forge/hole2) is also available. 

  We currently do not have conda-forge packages for the newer **ARM64 (e.g., M1/M2) chips**, see issue [#27](https://github.com/osmart/hole2/issues/27), but you can compile `hole2` from source yourself as described under [Compiling from source on Linux or macOS](INSTALL.md#compiling-from-source-on-linux-or-macos) in [INSTALL.md](INSTALL.md).
* For **Windows**, currently no packages are available (see issue [#28](https://github.com/osmart/hole2/issues/28)) and you need to compile `hole2` yourself, see [Compiling on Windows](INSTALL.md#compiling-from-source-on-windows) in [INSTALL.md](INSTALL.md).


## Usage

`hole` reads its control file from standard input and writes its results to standard output:

```bash
hole < hole.inp > hole.out
```

A minimal control file `hole.inp` looks like

```
coord  myprotein.pdb
radius ~/hole2/rad/simple.rad
sphpdb hole_out.sph
endrad 5.
```

See the [HOLE documentation](http://www.holeprogram.org/doc/index.html) for all options and the other programs.

### Windows

On **Windows** the programs work the same way, with a few differences:

* The executables end in `.exe`. In `cmd` run `hole.exe < hole.inp > hole.out`; in PowerShell use
  ```powershell
  Get-Content hole.inp | .\hole.exe
  ```
* `~` is not expanded in file names: use full or relative paths, e.g. `radius C:\hole2\rad\simple.rad`.
* Output files have Windows (CRLF) line endings.
