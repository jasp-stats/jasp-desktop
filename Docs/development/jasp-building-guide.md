Guide for Building JASP
=======================

This page covers the steps that are the same on every platform. The platform guides list only what differs:

- [macOS](jasp-build-guide-macos.md)
- [Linux](jasp-build-guide-linux.md)
- [Windows](jasp-build-guide-windows.md)

The steps are:

1. [Clone the repository](#clone-the-jasp-desktop-repository).
2. [Install the requirements of your platform](#install-the-platform-requirements), as described in its platform guide.
3. [Install Qt and Qt Creator](#install-qt-and-qt-creator).
4. [Create a `GITHUB_PAT`](#github_pat) and make it available before you configure.
5. Configure and build JASP, either [in Qt Creator](#configure-and-build-in-qt-creator) or [from the command line](#command-line-build).

## Clone the `jasp-desktop` Repository

If you are not familiar with Git and GitHub, you may want to read our brief [git tutorial](git-guide.md) first.

Clone the `jasp-desktop` repository from your terminal:

```bash
git clone https://github.com/jasp-stats/jasp-desktop.git
```

This creates a folder named `jasp-desktop` in your current directory. Then initialise the submodules:

```bash
cd jasp-desktop
git submodule update --init
```

## Install the Platform Requirements

Follow the requirements section of the [macOS](jasp-build-guide-macos.md), [Linux](jasp-build-guide-linux.md) or [Windows](jasp-build-guide-windows.md) guide. Install the compiler toolchain (Xcode on macOS, Visual Studio on Windows) before Qt, so that Qt Creator detects it and sets up the Desktop kit for you.

On Linux you can instead use the [Dev Container](jasp-build-guide-linux.md#using-the-vs-code-dev-container), which comes with the requirements and Qt preinstalled; you can then skip the next step.

## Install Qt and Qt Creator

You need Qt 6 to build JASP, and Qt Creator is the easiest way to configure, build and debug it. Use Qt 6.10 or newer: the GitHub CI builds with Qt 6.10, the release buildbots with Qt 6.12.

- Download the Qt online installer from the [Qt website](https://www.qt.io/download-open-source). Scroll down to where the FAQ starts and use the "Download the Qt online installer" button. The open-source version is all you need; you do need a Qt account, which you can create from within the installer.
- Run the installer and select at least the following:
	- **Qt**
		- **Qt 6.10** or newer
			- [x] The desktop kit for your platform: see your platform guide
			- **Additional Libraries**
				- [x] Qt WebEngine
				- [x] Qt WebChannel
				- [x] Qt Positioning
				- [x] Qt HTTP Server
				- [x] Qt Network Authorization
	- **Developer and Designer Tools**
		- [x] Qt Creator
		- [x] Qt Creator Debug Symbols
		- [x] CMake
		- [x] Ninja

CMake requires Qt WebEngine, Qt WebChannel, Qt HTTP Server and Qt Network Authorization on top of the desktop kit (see `Tools/CMake/Libraries.cmake`); Qt WebEngine as shipped by the installer also needs Qt Positioning. The other modules JASP uses, such as Qt SVG, Qt SQL and the Qt Quick modules, come with the desktop kit. CMake does not need Qt Shader Tools; the CI installs it, but you can leave it out.

The platform guides name any extra kits or tools you need on that platform.

## GITHUB_PAT

We use R both inside JASP and while building it. During the first configuration, [renv](https://github.com/rstudio/renv) restores a few R packages (Rcpp, RInside and the dependencies of `jaspModuleBundleManager`), and in doing so it can query the GitHub API. Anonymous requests easily run into GitHub's rate limit.

That looks like this:
```
Error: failed to resolve remote 'jasp-stats/jaspBase' -- failed to retrieve 'https://api.github.com/repos/jasp-stats/jaspBase' [error code 22]
In addition: Warning message:
curl: (22) The requested URL returned error: 403  
Traceback (most recent calls last):
26: pkgbuild::with_bui...
```

To avoid this, create a personal access token (PAT) under `Settings -> Developer settings -> Personal access tokens` on GitHub, or [click here](https://github.com/settings/tokens/new).
For the public requests the build normally makes, the token needs no scopes or permissions; a bundle URL that points to a draft (unpublished) release asset needs a token that can read that draft: it must belong to an account with write access to the repository (only those see drafts) and be allowed to read its contents (a fine-grained token with *Contents: read* on that repository, or a classic token with the `repo` scope).
![Shows the settings page on github](img/GithubPersonalToken.png)

The token matters for:

- the GitHub API requests renv makes while restoring packages during configuration;
- module bundles whose URL in `Modules/remote-bundles.json` is an `api.github.com` asset URL (draft releases). `install-modules.R` sends the token only with those URLs. The bundles currently listed use plain `github.com/.../releases/download/...` URLs, which are downloaded without the token. (On Linux you build the module bundles yourself, see the [Linux guide](jasp-build-guide-linux.md#module-bundles).)

The build reads the token from the `GITHUB_PAT` environment variable. Because renv runs during the first configuration, the variable has to be set before CMake runs for the first time, or you have to run CMake again after setting it. You can set it in one of these ways:

- **System-wide** (recommended): set `GITHUB_PAT` as an environment variable of your user account before you start Qt Creator or run CMake. Instances of R outside JASP can then use it as well. On macOS and Linux, add `export GITHUB_PAT=<your token>` to your `~/.zshrc` or `~/.bash_profile`; on Windows, add it under "Edit environment variables for your account". This is also what you need for a [command line build](#command-line-build). Qt Creator started from Finder or an application launcher does not read your shell startup files: start it from a terminal in which the variable is set, or set `GITHUB_PAT` in Qt Creator's own environment settings (under "Preferences -> Environment -> System"), before you open the project.
- **In Qt Creator** (works on every platform): Qt Creator configures the project as soon as you open it and pick a kit, before you can edit its environment. So after opening the project (see [below](#configure-and-build-in-qt-creator)), go to the "Projects" pane, and under "Build Environment" press "Details". Use "Add" to create a variable called `GITHUB_PAT` with your token as its value. Then run CMake again ("Build -> Run CMake").
![Shows the projects pane of qt creator with an example of a GITHUB_PAT](img/GithubPatEnv.png)

Setting `-DGITHUB_PAT=<token>` on the CMake command line does not replace the environment variable: renv and the module download read the environment. Note also that CMake compiles the token it finds into your build as JASP's default token (`GITHUB_PAT_DEF`, see `Tools/CMake/Config.cmake`), so do not distribute a build made with your personal token.

A running JASP can use a different token: under `Preferences -> Advanced`, uncheck "Use default PAT for Github" and paste a token into the "Private GITHUB_PAT" field. This affects what JASP itself passes to R, for example when installing modules, not the build.

## Configure and Build in Qt Creator

Once the requirements of your platform are installed:

1. Open Qt Creator, choose "File -> Open Project", and open the `CMakeLists.txt` file in your `jasp-desktop` folder.
2. When Qt Creator asks you to configure the project, select the **Desktop** kit of the Qt version you installed (your platform guide names it) and press "Configure Project".
3. Qt Creator now runs CMake. You can follow its progress in the "General Messages" output panel. The first configuration takes a while: CMake downloads R (on Windows and macOS), restores R packages and checks all requirements. If a requirement is missing, CMake stops and tells you what to install. If it finishes without errors, the last messages look like this:

```
-- Configuring done
-- Generating done
-- Build files have been written to: <path-to-your-build-folder>
```

4. Press "Build" (the hammer icon), and when the build has finished, run JASP with the "Run" button (the green triangle) in the lower left corner.

JASP's CMake configuration has several variables to customise your build; you find them in the "Projects" pane under "CMake". The most useful ones are described in the [command line section](#command-line-build) and in the platform guides. Whenever you change a variable, press "Run CMake" to configure again before you build.

## Command line build

If you prefer the command line over Qt Creator, you can configure and build from the `jasp-desktop` folder once the requirements of your platform are installed:

```bash
cmake -GNinja -S . -B build -DBUILD_TESTS=ON -DCMAKE_PREFIX_PATH="$HOME/Qt/6.10.3/macos"
cmake --build build
```

`CMAKE_PREFIX_PATH` points CMake at the Qt kit you installed; replace the example with your own, e.g. `~/Qt/6.10.3/gcc_64` on Linux or `C:/Qt/6.10.3/msvc2022_64` on Windows. CMake also needs `ninja` on your `PATH`: install it with your package manager, or add the `Tools/Ninja` folder of your Qt installation to `PATH`. On Windows, run these commands from a Visual Studio "x64 Native Tools" command prompt (or call `vcvars64.bat` first) so that CMake finds the compiler.

Add `-DINSTALL_R_MODULES=OFF` to the first command for a much faster build that skips installing the R modules at build time. Analyses then run with modules that are already installed (for example by an earlier build in the same folder) or that you install later from within JASP. `-DBUILD_TESTS=ON` also builds the test executables; which ones there are and how to run them is described in [`AGENTS.md`](../../AGENTS.md#tests) at the root of the repository.
