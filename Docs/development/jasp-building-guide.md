Guide for Building JASP
=======================

Before you start building JASP, you need to clone its repository. If you are not familiar with Git, and GitHub, you may want to read our brief [git tutorial](git-guide.md). 

## Clone the `jasp-desktop` Repository

If you know how git work, then we are going to start by cloning the `jasp-desktop` repository by writing the following commands into your terminal:

```bash
git clone https://github.com/jasp-stats/jasp-desktop.git
```

If everything goes right, you now have a folder named `jasp-desktop` in your current directory. Now, we need to update JASP submodules by executing the following commands:

```bash
cd jasp-desktop
git submodule update --init
```

## GITHUB_PAT
We use R both inside JASP and during building. During the buildprocess [renv](https://github.com/rstudio/renv) restores a few R packages (Rcpp, RInside and the dependencies of `jaspModuleBundleManager`) On Windows and macOS the prebuilt module bundles are downloaded from GitHub (see `Modules/remote-bundles.json`); on Linux you build the module bundles yourself, see the [Linux guide](jasp-build-guide-linux.md#module-bundles).
As it does so it often queries [github](https://github.com), this can run foul of the rate limiter they have for anonymous requests. 

This look like:
```
Error: failed to resolve remote 'jasp-stats/jaspBase' -- failed to retrieve 'https://api.github.com/repos/jasp-stats/jaspBase' [error code 22]
In addition: Warning message:
curl: (22) The requested URL returned error: 403  
Traceback (most recent calls last):
26: pkgbuild::with_bui...
```

Luckily it is easy to solve, just create a personal access token just to let github know you are not trying to DDOS them (I guess).
You can create one under `Settings -> Developer settings -> Personal access tokens" or just [click here](https://github.com/settings/tokens/new).
You don't need to give it any scopes/permissions. 
![Shows the settings page on github](img/GithubPersonalToken.png)
This will generate a hashcode and you can copy it to a environment variable.
This can be done systemwide and that has the advantage that instances of R can also use it.

The simplest cross-platform way will be described here though, just open up the projects pane in qt creator.
(The project can be opened by choosing "jasp-desktop/CMakeLists.txt" under "Open Project")
Under the header 'Build Environment' press 'Details'. Then use 'Add' on the right of the panel to to include an environment variable called `GITHUB_PAT` and paste the token you create in github as the value.
![Shows the projects pane of qt creator with an example of a GITHUB_PAT](img/GithubPatEnv.png)
This can also be set in JASP itself under `Preferences -> Advanced`.

It is also possible to set it as a CMAKE variable if you prefer that.

## Command line build

If you prefer the command line over Qt Creator, you can configure and build from the `jasp-desktop` folder once the platform specific requirements below are installed:

```bash
cmake -GNinja -S . -B build -DBUILD_TESTS=ON -DCMAKE_PREFIX_PATH="$HOME/Qt/6.10.3/macos"
cmake --build build
```

`CMAKE_PREFIX_PATH` points CMake at the Qt kit you installed; replace the example with your own, e.g. `~/Qt/6.10.3/gcc_64` on Linux or `C:/Qt/6.10.3/msvc2022_64` on Windows. CMake also needs `ninja` on your `PATH`: install it with your package manager, or add the `Tools/Ninja` folder of your Qt installation to `PATH`. On Windows, run these commands from a Visual Studio "x64 Native Tools" command prompt (or call `vcvars64.bat` first) so that CMake finds the compiler.

Add `-DINSTALL_R_MODULES=OFF` to the first command for a much faster build that skips installing the R modules at build time. Analyses then run with modules that are already installed (for example by an earlier build in the same folder) or that you install later from within JASP. `-DBUILD_TESTS=ON` also builds the test executables; which ones there are and how to run them is described in [`AGENTS.md`](../../AGENTS.md#tests) at the root of the repository.

## Platform Specific Build Guides

Now that we have everything downloaded and updated, you can continue to your our system specific build guides, 

- [macOS](jasp-build-guide-macos.md)
- [Linux](jasp-build-guide-linux.md)
- [Windows](jasp-build-guide-windows.md)
