# Working with the development repository

This document describes how the `jasp-desktop` repository is organised and how the different pieces (core code, submodules, R modules) reach your machine. For *building* JASP, start with the [JASP building guide](jasp-building-guide.md); for *developing an analysis module*, see [Developing modules](jasp-module-workflow.md).

## Branches

- `development` is the default branch where new features are developed. Base your pull requests on it.
- `stable` tracks the current release: bug fixes only, always expected to build and run.

## What lives where

The `jasp-desktop` repository contains everything needed to build the JASP application:

| path | contents |
|------|----------|
| `Common/`, `CommonData/`, `QMLComponents/`, `Desktop/`, `Engine/` | The C++/Qt core: data layer, QML controls, desktop UI, and the R engine |
| `R-Interface/`, `SyntaxInterface/` | The bridge that runs R analyses (also used outside JASP by jaspSyntax) |
| `Resources/` | Data library, help, themes and other runtime resources |
| `Tests/` | C++/QML tests and the gate/fuzz test harness |
| `Tools/` | Build scripts, CMake helpers, jaspTools (submodule) |
| `Docs/` | Developer and user documentation |

Five repositories are git submodules of `jasp-desktop` (see `.gitmodules`):

- `Engine/jaspBase` — the R package that analyses are written against
- `Engine/jaspModuleBundleManager` — installs and manages module bundles
- `Tools/jaspTools` — the R package for previewing, debugging and testing analyses
- `Tests/gatetest/jasp-mcp` — the MCP layer used by the gate tests
- `Tests/verificationtest/jasp-verification-project` — verified example files

The statistical analyses themselves (jaspAnova, jaspTTests, ...) are **not** submodules: each module is its own repository under [jasp-stats](https://github.com/jasp-stats) and is delivered to JASP as a *module bundle* (an R package plus its dependencies, installed by `jaspModuleBundleManager`). The bundles JASP knows about are listed in `Modules/remote-bundles.json`.

## Keeping submodules up to date

After cloning, or whenever a submodule pointer changed upstream:

```bash
git fetch --all
git submodule update --init
git submodule update --remote
```

`git submodule update --remote` checks out the `master` branch of each submodule, so accepted submodule PRs reach everyone who runs it. Note that a plain `git rebase` of `jasp-desktop` does **not** update the submodules themselves — run the commands above afterwards.

## Getting R modules into your build

There are three ways, depending on what you are doing:

1. **Nothing to do** — JASP installs the remote bundles from `Modules/remote-bundles.json` on first run (or you install modules through the module menu from inside JASP).
2. **Build bundles locally** — clone the module repos and run the scripts in `Tools/` (`buildAllDefaultJaspModules.R`, `buildModuleBundlesLocally.R`); they install into `Modules/local`, which every build picks up. See the [Linux build guide](jasp-build-guide-linux.md#module-bundles) for the details (Windows and macOS can use the prebuilt bundles).
3. **Develop a module** — install your module folder as a *developer module* under `Preferences > Advanced`; see [Developing workflow in JASP for modules](jasp-module-workflow.md).

## Editing in submodules

Be careful with editing in the submodules: they are copies of the `jasp-stats` repositories, and even if you have push rights you should go through the proper channels, i.e. PR + review (see the [git guide](git-guide.md) for the workflow).
