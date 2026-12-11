[![Release](https://img.shields.io/github/release/swat-model/SWIFT.svg?style=flat-square)](https://github.com/swat-model/SWIFT/releases)
# SWIFT

The **Soil and Water Integrated Flow Tool** ([SWIFT](https://swift.gitbook.io/docs)) is an open-source model for rapidly estimating sediment and nutrient loads from small watersheds in the United States. Built upon the foundation of the SWAT+ framework, SWIFT leverages readily available data—such as watershed size, land use, and geographic location—to generate load estimates along with distributions that capture the inherent uncertainties of the estimation process. It employs export coefficients originally derived from the Soil and Water Assessment Tool (SWAT) and incorporates delivery ratios informed by the Conservation Effects and Assessment Project (CEAP). This approach makes SWIFT a practical tool for assessing non-point source pollution, soil erosion prevention, and the broader environmental impacts of land use and management practices.

Release 1.0.0 is the code described in the paper "The Soil and Water Integrated Flow Tool (SWIFT): Model Development". It reads `hru_exco.swf` in the multi-line layout that SWAT+ wrote before August 2024. The `main` branch has the same model and also reads the one-line layout that current SWAT+ writes. To cite SWIFT, see [CITATION.cff](CITATION.cff).

The build setup in this repository was adapted from the SWAT+ repository. The repository's earlier history, from when it held the SWAT+ source, is kept on the `archive/swatplus-era` branch.


## Repository

Get the SWIFT sources by cloning the repository using `git`.

```bash
$ git clone https://github.com/swat-model/SWIFT.git
```

Or download a release from the [releases page](https://github.com/swat-model/SWIFT/releases), for example:

```bash
$ wget https://github.com/swat-model/SWIFT/archive/refs/tags/1.0.0.zip
```

## Directory Structure

The directory structure is shown below. The `build` directory gets created and populated during the generation of the `cmake` files and the `cmake` build. 

```
swift
├── build
│   ├── ...
│   ├── *.mod
│   ├── Testing
│   └── CMakeFiles
│       ├── Makefile.cmake
│       ├── ...
│       └── swift-<ver>.dir
│           ├── *.mod.tstamp
│           ├── src
│           └── ...
├── src                       ---> contains all swift Fortran source files
│   └── *.f90
├── test                      ---> contains the test scripts
│   ├── spcheck.py
│   └── ...
├── doc                       ---> contains all hosted documentation
├── CMakeLists.txt            ---> cmake project file
├── ford.md.in                ---> FORD Documentation creation project
├── README.md                 ---> this file
└── ...
```

## Developing SWIFT

This GitHub repository is setup to build, test, and deploy SWIFT using the CMake tool. CMake is a cross-platform build tool that can be used at the command line but it is also supported through various IDEs, etc. More information can be found at [http://cmake.org](http://cmake.org). 

In addition to CMake, the following tools are also needed:

- `git` tool for version control
- `make` tool (for building)
- GNU `gfortran` or Intel `ifx` or `ifort` (for compiling and linking).
- `python3` (for running the regression tests)
- `ford` (for documentation generation)

Use the operating system's preferred way of adding those tools to your installation. There is certainly more than one way of getting and installing them.

__The following sections are emphasizing various development aspects.__

* [Configuring, Building, Installing SWIFT using cmake](doc/Building.md)
- [Scenario Testing](doc/Testing.md)

- [Tagging and Versioning](doc/Tagging.md)

- [Developing in Visual Studio](doc/VS-Win.md)

- [FORTRAN Coding Conventions (alpha)](doc/coding_conventions.md)

## Documentation and References

SWIFT source documentation can be generated with FORD (`ford ford.md` after configuring with CMake). It is not hosted online yet.

! Planned [SWIFT Input/Output Documentation on Gitbook]()

[SWIFT at TAMU](https://blackland.tamu.edu/news/2023/acre-and-swift/)


