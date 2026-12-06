# Linux Build Guide

If you have not cloned the `jasp-desktop` repository, please head back to the [build introduction](jasp-building-guide.md), and after cloning the repo, and updating the submodules continue with the rest of this article.

## Requirements

- Libraries
	- `autoconf`<sup>1</sup>
	- `bison`<sup>1</sup>
	- `boost (>=1.78)`<sup>1</sup>
	- `cmake (>3.21)`<sup>1</sup>
	- `gcc`<sup>1</sup>
	- `gcc-fortran`<sup>1</sup>
	- `git`<sup>1</sup>
	- `glpk`
	- `flex`<sup>1</sup>
	- `jags`
	- `libarchive (>=3.5)`
	- `librdata`
	- `libsodium`
	- `openssl (>= 1.1.1)`<sup>1</sup>
	- `patchelf`<sup>1</sup>
	- `readstat`<sup>2</sup>
	- `sqlite`
	- `V8` (for `jaspProcess`)
	- `zlib`<sup>1</sup>
	- `freexl`<sup>2</sup>

- Qt 6.10 or newer (the GitHub CI builds with 6.10)
	- Qt Creator

<sup>1</sup> *make dependencies (i.e., required for building but not for running JASP)*

<sup>2</sup> *JASP's CMake script does not download these for you on Linux. Install ReadStat with your package manager if your distribution has a package (e.g., `libreadstat-dev` on recent Ubuntu, `readstat` on Arch), otherwise build it from source as described below. For FreeXL, build JASP's fork (see below): it contains fixes the upstream `freexl` packages lack.*

### Installing Dependencies

Based on your system, you can install the mentioned libraries using your package manager.

On Ubuntu, you can use `apt`.

```
sudo apt install libboost-dev libarchive-dev libxcb-xkb-dev libxcb-xkb1 libxcb-xinerama0 libxcb-cursor0 libxkbcommon-dev libxkbcommon-x11-dev autoconf zlib1g zlib1g-dev cmake gfortran build-essential flex libssl-dev libgl1-mesa-dev libsqlite3-dev r-base libglpk-dev libminizip-dev librdata-dev libsodium-dev jags
# required by some R packages that the modules use
sudo apt install libharfbuzz-dev libfribidi-dev libfreetype6-dev libpng-dev libtiff-dev libjpeg-dev libcurl4-openssl-dev libmpfr-dev libfontconfig1-dev libcairo2-dev netcdf-bin
# shared libraries Qt (WebEngine) needs that a minimal installation may lack
sudo apt install libnss3-dev libnspr4-dev libxcomposite-dev libxdamage-dev libxrandr-dev libxtst-dev libxi-dev libasound2-dev libxkbfile-dev
```

Building ReadStat from source (if your distribution has no package for it) and building JASP's FreeXL fork works like this; it is what the Ubuntu CI workflow (`.github/workflows/ubuntu.yml`) does:

```
wget https://github.com/WizardMac/ReadStat/releases/download/v1.1.9/readstat-1.1.9.tar.gz
tar -xzf readstat-1.1.9.tar.gz && cd readstat-1.1.9
./configure && make CFLAGS='-Wno-error=use-after-free' CXXFLAGS='-Wno-error=use-after-free' && sudo make install
cd ..
git clone https://github.com/jasp-stats/freexl.git
cd freexl && ./configure && make && sudo make install
```

> ⚠️ Some of these libraries might not be up-to-date and as a result JASP will complain. If this happens, you need to download, make and install those libraries individually. Alternatively, you can use the [Linux version of Homebrew](https://docs.brew.sh/Homebrew-on-Linux) and install the up-to-dated libraries locally.

On Manjaro / Arch

```
sudo pacman -Syu autoconf bison boost cmake gcc gcc-fortran git glpk flex libarchive libsodium minizip openssl patchelf r readstat zlib
# librdata: install it from your package sources if available, otherwise build it from source
# freexl: build JASP's fork as shown above for Ubuntu (the Arch libfreexl package lacks its fixes)
# JAGS and Google's V8 are only available through the aur
# Note that only jaspProcess requires V8 and V8 takes a lot of time to compile
# To install them using the `yay` aur helper run:
yay -Syu jags v8-r
```

On Fedora/RHEL

```
sudo dnf group install "C Development Tools and Libraries"
sudo dnf install cairo-devel gsl-devel readline-devel readstat-devel gfortran libXt-devel libcurl-devel boost-devel lapack-devel libsqlite3x-devel openssl-devel libarchive-devel mesa-libGL-devel libxkbcommon-devel boost-static harfbuzz-devel fribidi-devel freetype-devel libpng-devel libtiff-devel libjpeg-devel cairo-devel mpfr-devel glpk-devel
```

We recommend you compile and install R from source to a location in your home folder and set this installation path in the `CUSTOM_R_PATH CMAKE` variable. 

Additionally recommend you install JAGS from [source](https://mcmc-jags.sourceforge.io/) and do not make use of platform binaries which may be provided by your distro. If needed you can add the JAGS path to the `CMAKE_PREFIX_PATH` variable.


### Qt Framework and Qt Creator

You also need Qt Creator and Qt 6 to be able to build and test JASP's libraries and GUI. For this, 

- You need to download and install the Qt installer from [Qt website](https://www.qt.io/download).
- After downloading the installer, run the installer and make sure that the following packages are selected for installation
	- **Qt**
		- **Qt 6.10** (or newer)
			- [x] Desktop gcc 64-bit
			- [x] Qt Shader Tools 
			- **Additional Libraries**
				- [x] Qt Web Engine
				- [x] Qt Web Channel
				- [x] Qt Positioning
				- [x] Qt HTTP Server
				- [x] Qt Network Authorization
		- **Developer and Designer Tools**
			- **Qt Creator**
			- [x] Qt Creator Debug Symbols
			- [x] CMake
			- [x] Ninja

> 💡 Sometimes, dependeing on your Linux distribution, you might be able to get the Qt libraries using your package manager. For instance, if you are running any variant of an Arch Linux, e.g., Manjaro, `pacman` readily offers the latest build of the Qt libraries, and you can download it by running the following command, `pacman -Syu qt6`.

### Configuring and Building JASP Desktop

After installing all the libraries and the Qt library, open the Qt Creator, and open the `jasp-desktop/CMakeLists.txt`. This initiates the configuration of the `jasp-desktop/`. 

On Linux, you can configure the `jasp-desktop` to use a custom R installation on your system, to do so, you can set the `CUSTOM_R_PATH` variable to the home of your R installation, e.g., `/usr/lib64/R`.

In addition, so that your R installation is not polluted, CMake installs all its R packages into the build folder by default (`LINUX_LOCAL_BUILD` is `ON`). In this case JASP uses `<build-folder>/R/library` as its R library. Set `LINUX_LOCAL_BUILD` to `OFF` to use the library of your R installation instead (needed if you want to install JASP, e.g., on Flatpak); outside Flatpak, the build tools (Rcpp, RInside, renv and the bundle manager) stay in the build folder either way.


## Module Bundles
Each module is now delivered through our own R binary package repo. For Windows and MacOS we have some assurances on easily available binary packages from CRAN so we can prepackage these bundles and make them available via our own servers.
However these are not available for linux, so you will have to roll your own.
To make this a bit easier we have placed some R scripts in `jasp-desktop/Tools`, which can be used to build one or more bundles easily.

### Building All Modules
Often when building JASP you want to have the common modules available to you. The following commands and a good deal of patience will get you there:
```
cd jasp-desktop/Tools
./buildAllDefaultJaspModules.R
```

This will create a folder `jasp-desktop/Tools/ModuleBundleBuildDir/Modules/` where it will clone the modules listed in the script (not necessarily every module JASP offers).
After cloning all of these modules it will build and install them all to `jasp-desktop/Modules/local` making them available for each build of JASP, even if you cleaned the buildfolder completely.

### Building Some Modules
The previously mentioned script achieves the build of each module by calling `./buildModuleBundlesLocally.R ModuleBundleBuildDir/Modules/*` in `Tools`.
If you want to reinstall those modules (possibly after checking out different commits in there) you can of course run that line yourself.
And suppose you have a module installed anywhere and you would like to simply build and install only that module you can run `./buildModuleBundlesLocally.R /path/to/your/module`.

## Using the VS Code Dev Container

The repository includes a ready-to-use Dev Container that provides all build dependencies (CMake, Ninja, R, JAGS, Qt 6.10.3, …) preconfigured.

### Prerequisites
- Docker or a compatible container runtime
- VS Code with the Dev Containers extension

### Open in the Dev Container
1. Open the `jasp-desktop` folder in VS Code.
2. When prompted, select “Reopen in Container” (or open the Command Palette and run “Dev Containers: Reopen in Container”).


### Build & run inside the container

You can build either with terminal, by opening a new terminal and:

```shell
mkdir ~/.config
export GITHUB_PAT=<your GitHub token>
export Qt6_DIR=/opt/Qt/6.10.3/gcc_64/lib/cmake
CMAKE_PREFIX_PATH=/opt/Qt/6.10.3/gcc_64/lib/cmake/ cmake -GNinja  -S . -B jasp-build
cmake --build jasp-build --target all -j6

# Start JASP desktop application
./jasp-build/Desktop/JASP
```

```shell
QTWEBENGINE_REMOTE_DEBUGGING=8123 ./jasp-build/Desktop/JASP
# In VS code, forward port 8123 to localhost:8123
# In Chrome or Edge, open http://localhost:8123 to inspect the webengine process
```

If X11 says no then allow local X clients:

```bash
xhost +local:
# and try again
```

If you see the JASP window is fully black then resize the window to force a redraw
or add `--safeGraphics`.

You can also use QT creator with

```shell
/opt/Qt/Tools/QtCreator/bin/qtcreator
```