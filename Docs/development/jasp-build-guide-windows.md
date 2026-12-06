# Windows Build Guide

This page lists only what is specific to Windows. Cloning the repository, installing Qt and Qt Creator, setting up a `GITHUB_PAT`, and configuring and building JASP are described in the [building guide](jasp-building-guide.md); follow it, and come here for step 2, the platform requirements.

## Requirements

- [Microsoft Visual Studio](https://visualstudio.microsoft.com/downloads/) 2022 (MSVC v143) or 2026 (MSVC v145), with the C++ desktop tools and the C++ Redistributable MSMs
- Qt 6.10 or newer with the **MSVC 2022 64-bit** kit, see [Installing Qt](#installing-qt)
- [Rtools45](https://cran.r-project.org/bin/windows/Rtools/rtools45/rtools.html), for building the R interface and the data importers
- ReadStat and librdata, built inside Rtools45, see [Full Desktop Importer Dependencies](#full-desktop-importer-dependencies)
- [Conan](https://github.com/conan-io/conan/releases): the latest Conan 2 release

CMake downloads R for you. Only 64-bit x86 (x64) builds are supported: CMake downloads the x64 build of R and uses the x86_64 toolchain of Rtools45.

### Installing Visual Studio

Before everything else, install Microsoft Visual Studio with the C++ libraries and tools JASP needs. CMake supports Visual Studio 2022 (MSVC toolset v143) and Visual Studio 2026 (MSVC toolset v145); the GitHub CI and the release buildbot use Visual Studio 2022.

- Download Visual Studio Community from the [Microsoft website](https://visualstudio.microsoft.com/downloads/)
	- Head to the bottom of the page, select the Windows, and then for the languages and platforms, select the C++. This should give you an installer with all the C++ tools and libraries that we need.
- If you are installing the VS with C++ Community, you don't need to add or modify your installation, however, if you are downloading the general version, you need to make sure that the following packages are being installed.
	- During the installation, you will be asked asked to customize your installation, in this section, here, make sure to select the followings, 
		- From the "Workloads" tab, select the "Desktop Development with C++" item. This package includes several tools, and you should make sure that the followings are selected from the right panel,
			- C++ code desktop features (probably pre-selected)
			- The MSVC x64/x86 build tools (v143 for VS 2022, v145 for VS 2026)
			- A Windows SDK
			- Just-In-Time debugger
			- C++ profiling tools
			- C++ CMake Tools for Windows
		- From the "Individual Components" tab, search and select the following
			- The C++ Redistributable MSMs ("C++ 2022 Redistributable MSMs" in VS 2022)

CMake stops with "`Microsoft_VC14x_CRT_x64.msm` cannot be found" if the Redistributable MSMs are missing: it looks for the merge module in `<VS_PATH>\Redist\MSVC\v14x\MergeModules` (see `Tools/CMake/Config.cmake`). `VS_PATH` defaults to `C:\Program Files\Microsoft Visual Studio\2022\Community\VC`. For any other edition or version, set the `VS_PATH` CMake variable to the `VC` folder of your installation, e.g. `C:\Program Files\Microsoft Visual Studio\2022\Enterprise\VC` (as the CI does) or, for Visual Studio 2026, `C:\Program Files\Microsoft Visual Studio\18\Community\VC`. Set it before the first configuration (e.g. `-DVS_PATH=...` on the command line, or in the initial CMake configuration in Qt Creator). CMake caches the merge-module path it derives from `VS_PATH` as `VC_MERGE_MODULE_PATH_NATIVE`, so if you change `VS_PATH` after a failed configuration, also delete that cache entry (or start with a fresh build folder) before you run CMake again.

### Installing Qt

In the Qt online installer, select the components listed in [Install Qt and Qt Creator](jasp-building-guide.md#install-qt-and-qt-creator) in the building guide, plus these Windows-specific ones:

- **Qt**
	- **Qt 6.10** or newer
		- [x] MSVC 2022 64-bit
- **Developer and Designer Tools**
	- [x] Qt Creator CDB Debugger Support
	- [x] Debugging Tools for Windows

The MSVC 2022 64-bit kit is the one the CI and the release buildbot use; the two debugger components let you debug JASP in Qt Creator.

### Installing Rtools45

Download the Rtools45 from [here](https://cran.r-project.org/bin/windows/Rtools/rtools45/rtools.html) and *preferably* install it in the **default** path, i.e., `C:\rtools45`.

> ⚠️ This is important because JASP build system expects to find Rtools45 in the default path. If Rtools45 is installed somewhere else, set the `RTOOLS45_HOME` environment variable to the Rtools45 installation root, or set the CMake cache variables explicitly: `RTOOLS_PATH` for the UCRT package folder, `RTOOLS_STATIC_TOOLCHAIN_PATH` for the static toolchain, and `RTOOLS_BUILD_TOOLS_PATH` for the MSYS build tools.

#### R-Interface and Syntax Builds

For syntax-only builds and for `R-Interface`, installing Rtools45 is enough. You do not need to install extra UCRT packages such as Boost, jsoncpp, ReadStat, or librdata for `R-Interface`.

On Windows, CMake builds `R-Interface` with the Rtools45 `static.posix` compiler toolchain and the MSYS build tools that come with Rtools45. This keeps the produced `R-Interface` DLLs from depending on extra MinGW runtime DLLs.

#### Full Desktop Importer Dependencies

The full Desktop build also links the Windows data importers against ReadStat and librdata. These importer dependencies are separate from `R-Interface`. Until they are provided by Conan or bootstrapped automatically by CMake, install only the source-build tools and runtime libraries needed for those importers.

Open the "Rtools45 64-bit UCRT" shell and run:

```bash
pacman -S --needed --noconfirm make autoconf-wrapper automake-wrapper git libtool mingw-w64-ucrt-x86_64-gcc mingw-w64-ucrt-x86_64-bzip2 mingw-w64-ucrt-x86_64-xz mingw-w64-ucrt-x86_64-libiconv
```

Do not install the old broad package set here. In particular, `mingw-w64-ucrt-x86_64-boost`, `mingw-w64-ucrt-x86_64-jsoncpp`, and `mingw-w64-ucrt-x86_64-readstat` are not required for the `R-Interface` fix and can hide dependency problems.

#### Downloading and Building ReadStat and librdata (on Rtools45)

Download the [ReadStat 1.1.9 release tarball](https://github.com/WizardMac/ReadStat/releases/download/v1.1.9/readstat-1.1.9.tar.gz) to a working directory. The expected SHA256 is:

```text
3a232b9e852d10173e2f25da9155afe2e129a30d1fc6c9aac142cdc5cbfe527e
```

Then build and install ReadStat and librdata from the "Rtools45 64-bit UCRT" shell, as the Windows CI workflow (`.github/workflows/windows.yml`) does.

To build ReadStat:
```bash
unset CFLAGS CPPFLAGS
tar -xzf readstat-1.1.9.tar.gz
cd readstat-1.1.9
./configure --disable-dependency-tracking --host=$MINGW_CHOST --build=$MINGW_CHOST --prefix=$MINGW_PREFIX CFLAGS='-g -O2 -Wno-error=use-after-free' CXXFLAGS='-g -O2 -Wno-error=use-after-free'
sed -i 's/-D_spawnv=spawnv//g' Makefile
make -j2
make install
cd ..
```

To build librdata:
```bash
git clone https://github.com/WizardMac/librdata.git
cd librdata
git checkout 33bd276ecb0bbcd8997ccc71a544149b3da0d940
./autogen.sh
./configure --disable-dependency-tracking --host=$MINGW_CHOST --build=$MINGW_CHOST --prefix=$MINGW_PREFIX
make -j2
make install
```

This builds and installs the importer libraries inside the Rtools45 UCRT environment where JASP will look for them. If any of these steps goes wrong, a full Desktop build cannot configure the importer targets.

#### Adding Rtools45 to your PATH

It is usually enough to install Rtools45 in the default location. If you use a custom Rtools45 installation or Qt Creator cannot find Rtools tools while configuring, add the relevant Rtools paths to the Qt Creator build environment or set the CMake variables listed above.

For a default install, the most common path to add is `C:\rtools45\ucrt64\bin`. Keep the Visual Studio and Qt paths before the Rtools paths (in Qt Creator: "Build Environment" under "Projects -> Build") so that Qt Creator and CMake do not pick the wrong compiler tools.

### Installing Conan

We are using Conan to manage some of the dependencies of JASP on Windows, so you need to make sure that Conan is installed in your system.

You can download Conan from their [GitHub Release page](https://github.com/conan-io/conan/releases). Make sure that you are downloading the latest Conan 2 release, as the Windows CI does: JASP's `conanfile.py` uses the Conan 2 API and does not work with Conan 1, the build calls `conan create --test-missing` (added in Conan 2.3.0), and older Conan 2 releases may not find the recent package versions JASP pins. You can also install Conan using Python, `pip install --upgrade conan`.

> ⚠️ Make sure that you select a box which prompt you for whether or not to add the Conan to your PATH. You should make sure that the box is checked and Conan can be found in your PATH; otherwise, you might run into a problem later.

After installing Conan, you should make sure that Conan is configured correctly. Open the Windows Terminal, or the Command Prompt, and run the following commands:

```bash
conan profile detect --name default
conan profile show
```

You should see something like below (`compiler.version` is `194` for recent Visual Studio 2022 releases and `195` for Visual Studio 2026). You can edit the `default` file in `path\to\user\username\.conan2\profiles` by notepad. CMake later uses this template to modify some of its parameters and download and prepare the dependencies accordingly. For instance, if you are building a Debug version of JASP, CMake will change this profile to account for that.

```
[settings]
arch=x86_64
build_type=Release
compiler=msvc
compiler.cppstd=20
compiler.runtime=dynamic
compiler.runtime_type=Release
compiler.version=194
os=Windows
[conf]
tools.cmake.cmaketoolchain:generator=Ninja

```

> 💡 Although CMake and Qt Creator will run Conan process for you, if it's your very first time configuring JASP, and you ran into any problem, you can run the Conan command manually. If things go wrong, CMake configuration will stop and tells you what you should do to resolve the Conan issue. Sometimes it might even solve the problem, especially if you run it in the "Developer command prompt" of Visual Studio.

### Configuring and Building JASP Desktop

Continue with [Configure and Build in Qt Creator](jasp-building-guide.md#configure-and-build-in-qt-creator) or the [command line build](jasp-building-guide.md#command-line-build) in the building guide. In Qt Creator, select the "Desktop Qt 6.x.y MSVC2022 64bit" kit (with the Qt version you installed).

> ⚠️ If you do not select the **Desktop** MSVC kit, you cannot build JASP.

### Creating an Installer
CMake can package your build as a ZIP file (`zip` target) and as an MSIX installer (`msix` target). To create an MSIX that may be distributed standalone and on the Microsoft Store, see the [Windows installer guide](windows-installer.md). You do not need the WIX Toolset: CMake still looks for it, but has no WIX target any more.
