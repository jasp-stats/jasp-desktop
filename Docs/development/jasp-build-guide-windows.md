# Windows Build Guide

If you have not cloned the `jasp-desktop` repository, please head back to the [build introduction](jasp-building-guide.md), and after cloning the repo, and updating the submodules continue with the rest of this article.

## Requirements

- [Microsoft Visual Studio](https://visualstudio.microsoft.com/downloads/)
- [Qt Creator](https://www.qt.io/download) / Qt 6.10 or newer (the GitHub CI builds with 6.10, the release buildbots with 6.12)
- [RTools45](https://cran.r-project.org/bin/windows/Rtools/rtools45/rtools.html), for building the R interface and R modules
- [Conan](https://github.com/conan-io/conan/releases): the latest Conan 2 release
- [WIX Toolset](https://wixtoolset.org), if you want to distribute JASP, i.e., creating an installer.

### Installing Visual Studio

Before everything, you need to download and install the Microsoft Visual Studio and make sure that it contains all the necessary C++ libraries and tools. Please follow the steps below:

- Download the Visual Studio with C++ Community Edition 2022 from [Microsoft website](https://visualstudio.microsoft.com/downloads/)
	- Head to the bottom of the page, select the Windows, and then for the languages and platforms, select the C++. This should give you an installer with all the C++ tools and libraries that we need.
- If you are installing the VS with C++ Community, you don't need to add or modify your installation, however, if you are downloading the general version, you need to make sure that the following packages are being installed.
	- During the installation, you will be asked asked to customize your installation, in this section, here, make sure to select the followings, 
		- From the "Workloads" tab, select the "Desktop Development with C++" item. This package includes several tools, and you should make sure that the followings are selected from the right panel,
			- C++ code desktop features (probably pre-selected)
			- MSVC v143 - VS 2022 C++ x64/x86 build tools
			- Windows 10 SDK
			- Just-In-Time debugger
			- C++ profiling tools
			- C++ CMake Tools for Windows
		- From the "Individual Components" tab, search and select the following
			- C++ 2022 Redistributable MSMs

### Installing Qt Creator and Qt 6

You also need Qt Creator and Qt 6 to be able to build and test JASP's libraries and GUI. For this, 

- You need to download and install the Qt installer from [Qt website](https://www.qt.io/download-open-source).
- Make sure you scroll all the way down to where the FAQ starts and find the button "Download the Qt online installer". This gives access to both proprietary and open-source installs. They want to hide the open-source installs real bad to get people to buy a developer license but it isn't necessary for us. You *do* need a Qt account but you can signup straight from the installer.
- After downloading the installer, run the installer and make sure that the following packages are selected for installation
	- **Qt**
		- **Qt 6.10** or newer (the GitHub CI builds with 6.10, the release buildbots with 6.12)
			- [x] MSVC 2022 64-bit
			- [x] MSVC 2022 ARM64 (Optional)
			- [x] Qt Shader Tools 
			- **Additional Libraries**
				- [x] Qt Web Engine
				- [x] Qt Web Channel
				- [x] Qt Positioning
				- [x] Qt HTTP Server
				- [x] Qt Network Authorization
		- **Developer and Designer Tools**
			- **Qt Creator**
			- [x] Qt Creator CDB Debugger Support 
			- [x] Qt Creator Debug Symbols
			- [x] Debugging Tools for Windows
			- [x] CMake
			- [x] Ninja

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

Then build and install it from the "Rtools45 64-bit UCRT" shell:

To build ReadStat:
```bash
tar -xzf readstat-1.1.9.tar.gz
cd readstat-1.1.9
./configure --disable-dependency-tracking --host=$MINGW_CHOST --build=$MINGW_CHOST --prefix=$MINGW_PREFIX CFLAGS='-g -O2 -Wno-error=use-after-free' CXXFLAGS='-g -O2 -Wno-error=use-after-free'
make -j2
make install
```

To build librdata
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

For a default install, the most common path to add is `C:\rtools45\ucrt64\bin`. Keep the Visual Studio and Qt paths before Rtools paths so Qt Creator does not accidentally pick the wrong compiler tools.

### Installing Conan

We are using Conan to manage some of the dependencies of JASP on Windows, so you need to make sure that Conan is installed in your system.

You can download Conan from their [GitHub Release page](https://github.com/conan-io/conan/releases). Make sure that you are downloading the latest Conan 2 release, as the Windows CI does: JASP's `conanfile.py` uses the Conan 2 API and does not work with Conan 1, the build calls `conan create --test-missing` (added in Conan 2.3.0), and older Conan 2 releases may not find the recent package versions JASP pins. You can also install Conan using Python, `pip install --upgrade conan`.

> ⚠️ Make sure that you select a box which prompt you for whether or not to add the Conan to your PATH. You should make sure that the box is checked and Conan can be found in your PATH; otherwise, you might run into a problem later.

After installing Conan, you should make sure that Conan is configured correctly. Open the Windows Terminal, or the Command Prompt, and run the following commands:

```bash
conan profile detect --name default
conan profile show
```

You should see something like below, you can edit the `default` file in `path\to\user\username\.conan2\profiles` by notepad. CMake later uses this template to modify some of its parameters and download and prepare the dependencies accordingly. For instance, if you are building a Debug version of JASP, CMake will change this profile to account for that.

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

### Configuring JASP Desktop

At this point, you are ready to start configuring and building JASP. Open the Qt Creator, and select "File → Open Project", then find and open the `CMakeLists.txt` file inside the `jasp-desktop` folder. By opening this file, you are opening the entire JASP project, and and you will be prompted to "Manage Kits". Here you want to select the "Desktop Qt 6.x.y MSVC2022 64bit" kit (with the Qt version you installed) by checking the checkbox next to it. 

> ⚠️ This is an important step, and if you miss selecting the **Desktop** kit, you will not be able to build JASP.

After selecting your kit, you can select the "Create Configuration", and observe the Qt Creator starting to configure your project. You can see the progress of the CMake configuration in the "General Messages" output panel, usually Ctrl+6.

If this is your first time preparing your project, CMake is going to configure **everything**, and as a result the *very first* configuration is going to be time confusing depending on your settings, internet speed, and computer performance. During the configuration, CMake downloads and instance of R, unpack it and place it in the appropriate location inside the build folder. In addition, it looks for all the necessary libraries and programs required as well. If any of the requirement isn't met, CMake will stop the configuration and notify you about the problem. However, if everything else is prepared correctly, you will not receive any errors, and your project will be configured, and you will see a set of messages as below:

```
-- Configuring done
-- Generating done
-- Build files have been written to: <path-to-your-build-folder>
```

#### R-Interface 

CMake builds `R-Interface` with the Rtools45 static compiler toolchain when necessary. You do not need to install the full Desktop importer dependencies or the old broad UCRT package set for `R-Interface`.

If Rtools45 is not installed in `C:\rtools45`, set `RTOOLS45_HOME` or configure `RTOOLS_PATH`, `RTOOLS_STATIC_TOOLCHAIN_PATH`, and `RTOOLS_BUILD_TOOLS_PATH` in CMake. If Qt Creator or CMake picks the wrong compiler, check the "Build Environment" section under "Projects -> Build" and keep the Visual Studio and Qt paths before the Rtools paths.

#### Configuring the CMake Variables

CMake can to some extend configure the JASP project for you. Here are a few of the variables that you can use to customize your build,

- `GITHUB_PAT`
	- If you don't have a `GITHUB_PAT`, please check the [build introduction](jasp-building-guide.md)
	- After creating a new PAT, you can set that `GITHUB_PAT` variable in two ways,
		- If you are using the Qt Creator, under the "Project Settings" on the left panel, find and click on the "Environment" item. Here, you can "Add" a new variable, `GITHUB_PAT`, and for its value enter the PAT that you've created. 
	- If you are using the command line, CMake looks for this variable in your environment variable and is able to automatically find and use it, if your `GITHUB_PAT` can be found in your environment variables.
		- Adding this like to your `.bash_profile`, or `.zshrc` will facilitate this process, `export GITHUB_PAT=your github pat`

Remember that you need to re-run the CMake configuration every time you change any of the variables.

### Building JASP

Before attempting to build JASP, configure the CMake again, by pressing the "Run CMake" button, and wait for everything to finish. If you didn't get any errors, you can start building JASP by pressing "Build" button.


### Creating an MSIX Installer
To turn your JASP build into an installer that may be distributed standalone and on the Microsoft Store see our guide [here](windows-installer.md).
