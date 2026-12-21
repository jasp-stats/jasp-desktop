# Documentation for developers

Everything below lives in this folder unless noted otherwise.

## Getting started

- [`JASP building guide`](jasp-building-guide.md) — clone, submodules, `GITHUB_PAT`; links to the per-platform guides
  - [Linux build guide](jasp-build-guide-linux.md)
  - [macOS build guide](jasp-build-guide-macos.md)
  - [Windows build guide](jasp-build-guide-windows.md)
- [`JASP git guide`](git-guide.md) — how we work with Git and GitHub (forks, rebasing, PRs)
- [Working with the development repository](using-development-repository.md) — what lives where, the five submodules, and how R modules reach your build (bundles, not submodules)

## Building a JASP analysis (module development)

- [`Tutorial: develop a JASP module`](jasp-modules-tutorial.md) — **main entry point** for anyone writing their own module
- [Developing modules](jasp-module-workflow.md) — the development workflow: install as developer module, refresh cycle
- [`Detailed JASP module structure`](jasp-module-structure.md) — `Description.qml`, the `inst/` layout, and every property of the menu entries
- [`JASP QML guide`](jasp-qml-guide.md) — every input control, variables lists, layout, and [dataset selection for multi-dataset analyses](jasp-qml-guide.md#selecting-the-dataset-of-a-list-multi-dataset-aware-analyses)
- [`How to write an R analysis for JASP`](r-analyses-guide.md) — the `jaspResults` API: tables, plots, text, containers, state, errors
- [Analyses on multiple datasets](multi-dataset-analyses.md) — how one analysis can use variables from several datasets at once (the `datasets` contract)
- [`Data layer`](data-layer.md) — column types (including currency/date/datetime), self-describing storage, and constructed datasets (R code, long-to-wide, wide-to-long, merge)
- [`Analysis skeleton`](analysis-skeleton.R) — a base to build your new analysis upon
- [`JASP R style guide`](r-style-guide.md) — follow this for any `R` file you write
- [Option names style guide](guide-option-names.md) — naming options consistently (they become the arguments of the generated syntax wrappers)
- [Guide to `Upgrades.qml`](jasp-upgrade-qml.md) — keep older saved files working when options or analyses change
- [`Unit tests`](r-unit-test-guide.md) — testing analyses with `jaspTools` (tables, plots, `.jasp`-file tests, CI)
- [`jaspSyntax`](jasp-syntax-guide.md) — building, installing and using the R package that runs JASP analyses outside the app
- [Preparing analyses options for the syntax mode](project-renaming-options-for-syntax.md) — the option-renaming guide (status note: wrappers are generated automatically these days)

## Reference and policy

- [`JASP error list`](jasp-error-list.md) — the error messages JASP produces; reuse before you invent
- [`License information`](jasp-licensing.md) — how JASP is licensed
- [`Software for humans`](jasp-human-guide.md) — opinion piece on JASP analysis UI
- [Background materials](jasp-background-materials.md) — the skills you need, and where to learn them
- Translation: the [guideline for translators](jasp-guideline-translators.md) (Weblate workflow), the [technical background](translate.md) (how `.po` files are built), and the [source-file rules](jasp-translation-rules.md) (`qsTr`, `%1` placeholders, ...)

## Platform, packaging and operations

- [Windows installer](windows-installer.md) and [MSIX nightly testing](msix-nightly-testing.md) — signing your own builds
- [Self-signing on macOS](self-signing-macos.md) — a local codesigning certificate
- [Binary packages as direct R library paths](windows-binary-pkgs-libpaths.md) — Windows module-bundle layout, implemented October 2026
- [`wipJunction` handover](wipJunction-handover.md) — handover notes for the retired Windows junction farm
- [Windows Sandbox, EFS & the Save crash](windows-sandbox-efs-save-crash.md) — analysis + plan for the MSIX save crash

## Feature documentation

- [AI bridge](aiBridge/) — architecture diagrams and plans for the AI assistant (`Desktop/ai/`)
- [Vovk-Sellke MPR](r-vs-mpr.md) — historical: how the VS-MPR column was added to analyses (the current API version is in the [R analyses guide](r-analyses-guide.md))
- [Gate tests / fuzzer](../../Tests/gatetest/README.md) — running every analysis headless via the RPC/MCP layer, and the option fuzzer

## User-facing howtos

User-facing guides live in [`Docs/user-guide/`](../user-guide/): [command-line batch mode](../user-guide/command-line-batch-howto.md), [R commander batch](../user-guide/r-commander-batch-howto.md) and [logging](../user-guide/logging-howto.md).
