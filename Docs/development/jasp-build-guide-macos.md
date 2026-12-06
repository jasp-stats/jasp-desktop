# macOS Build Guide

This page lists only what is specific to macOS. Cloning the repository, installing Qt and Qt Creator, setting up a `GITHUB_PAT`, and configuring and building JASP are described in the [building guide](jasp-building-guide.md); follow it, and come here for step 2, the platform requirements.

## Requirements

- [Xcode](https://apps.apple.com/us/app/xcode/id497799835?mt=12)
- [Homebrew](https://brew.sh), with Conan, CMake, Ninja and a few build tools
- Qt 6.10 or newer with the **macOS** desktop kit, see [Install Qt and Qt Creator](jasp-building-guide.md#install-qt-and-qt-creator)
- A code-signing identity, which can be a self-signed one (see [Code signing](#code-signing))

CMake downloads and prepares the following for you; you do not need to install them:

- R (`R.framework`)
- GNU Fortran, unpacked into the build's `R.framework` (see [GNU Fortran](#gnu-fortran))
- ReadStat
- JAGS

### Install Xcode

You can install Xcode from the [Mac App Store](https://apps.apple.com/us/app/xcode/id497799835?mt=12).

> ⚠️ This takes a while, and it has to finish before you can continue.

### Qt

In the Qt online installer, select the **macOS** desktop kit under your Qt version, plus the components listed in the [building guide](jasp-building-guide.md#install-qt-and-qt-creator).

> 💡 Instead of the Qt online installer you can also install Qt with Homebrew, `brew install qt`, and point `CMAKE_PREFIX_PATH` at it.

### Homebrew and Homebrew Packages (Conan, CMake, etc.)

You can install Homebrew with the following command, which might ask you to install the Xcode Command Line Tools. If it does, please do so.

```bash
/bin/bash -c "$(curl -fsSL https://raw.githubusercontent.com/Homebrew/install/HEAD/install.sh)"
```

> ⚠️ Pay close attention to the output of this command. If you run into problems installing Homebrew, check their [documentation](https://docs.brew.sh) and ask for help in [GitHub Discussions](https://github.com/orgs/Homebrew/discussions).

Then install the other requirements:

```bash
brew install conan cmake bison flex pkg-config automake autoconf create-dmg parallel ninja
```

`parallel` (GNU Parallel) is needed for the `install` target: it signs the installed `R.framework` and `JASP.app` (`Tools/macOS/ParallelSigner.sh.in`). `create-dmg` is only needed for the `dmg` target. CMake does not stop if either is missing, so a missing tool only shows up when the step that uses it fails.

### GNU Fortran

You do not need to install gfortran to configure and build JASP. When CMake prepares `R.framework`, it downloads gfortran 14.2 (`Tools/CMake/R.cmake`), unpacks it inside the build's `R.framework`, and looks for `gfortran` only there. It uses that copy to build JAGS.

However, the `etc/Makeconf` of the copied R still points R at `/opt/gfortran/bin/gfortran`, where CRAN's gfortran installer puts it; CMake does not rewrite that path. So if you install R packages that contain Fortran code from source with JASP's R, for example the dependencies of a module you develop, install the gfortran package from [CRAN's macOS tools page](https://mac.r-project.org/tools/) first (at the time of writing, [gfortran-14.2-universal.pkg](https://mac.r-project.org/tools/gfortran-14.2-universal.pkg)).

### Code signing

JASP copies R into its build folder, and to do so it has to change all executables and libraries inside it.
These changes break the code signatures of those files, and macOS refuses to run them.
CMake therefore signs them again, which needs a signing identity. At JASP we use an official certificate from Apple, which also allows us to distribute JASP.
If you only want to build and run JASP locally, you do not need such a certificate: create your own key and set the `LOCAL_CODESIGN_IDENTITY` environment variable to it, as described in [this guide](self-signing-macos.md). Without that variable CMake signs with JASP's own identity, which works only on machines that hold JASP's Apple certificate.

## Configure and Build

Continue with [Configure and Build in Qt Creator](jasp-building-guide.md#configure-and-build-in-qt-creator) or the [command line build](jasp-building-guide.md#command-line-build) in the building guide. In Qt Creator, select the kit of the macOS Qt you installed.

## Troubleshooting

Here is a list of issues we encountered in the past and possible solutions for them.

### When creating a .dmg installer

- If under Build Steps `install` and `dmg` targets are selected, and the following error occurs:

```
CMake Error at cmake_install.cmake:69 (file):
  file cannot create directory: /usr/local/JASP.app/Contents/Resources.
  Maybe need administrative privileges.
```

Check `CMAKE_INSTALL_PREFIX` variable. It should be set to `<path-to-your-build-folder>/Install`

- When `dmg` target is selected and the following error occurs:

```
AppleEvent timed out. (-1712)
Failed running AppleScript
```

1. Try `brew upgrade create-dmg`
2. Go to System preferences -> Security & Privacy -> Privacy -> Accessibility, and add the Terminal application (you may need to use your admin password to unlock the option). [See here.](https://github.com/create-dmg/create-dmg/issues/72#issuecomment-447400844)


- When `dmg` target is selected and the following error occurs:

```
hdiutil: attach failed - Device not configured
Device name:     
```

Try disabling Spotlight indexing: `sudo mdutil -i off`. [See here.](https://github.com/electron-userland/electron-builder/issues/4606#issuecomment-667641621)
