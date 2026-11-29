# hole

[![CI](https://github.com/osmart/hole2/actions/workflows/ci.yml/badge.svg)](https://github.com/osmart/hole2/actions/workflows/ci.yml) [![Anaconda-Server Badge](https://anaconda.org/conda-forge/hole2/badges/version.svg)](https://anaconda.org/conda-forge/hole2) [![License Apache 2.0](https://anaconda.org/conda-forge/hole2/badges/license.svg)](https://anaconda.org/conda-forge/hole2)

A program to analyze the pore dimensions of ion channels. 

Please see the homepage http://www.holeprogram.org/ for further information.

## Supported platforms

* Linux (x86_64 tested)
* macOS (arm64 tested; Intel chips confirmed to work but not tested)

## Installation

### From source

**Source code** is available at https://github.com/osmart/hole2/ . Compiling requires a working FORTRAN compiler and is fully supported on **Linux** and **macOS**. See [INSTALL.md](INSTALL.md) for installation instructions.


### conda-forge packages

* For **Linux**, the [hole2 conda-forge package](https://anaconda.org/conda-forge/hole2) is  available and can be installed with
  ```bash
  mamba install -c conda-forge hole2
  ```
* For **macOS** with *Intel chips* (x86_64)  an _experimental_ conda-forge [hole2 package](https://anaconda.org/conda-forge/hole2) is also available. 

  The newer **ARM64 (M1/M2) chips are currently not supported** as a conda-forge package, see issue [#3](https://github.com/osmart/hole2/issues/3), but you can compile `hole2` from source yourself.
* For **Windows** no packages are available and you need to compile `hole2` yourself. Although this has never been officially supported, users have been successful compiling with MinGW-w64, see issue [#16](https://github.com/osmart/hole2/issues/16).
