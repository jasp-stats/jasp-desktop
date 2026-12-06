# Documentation for developers

New to JASP development? Start with the [`Tutorial: develop a JASP module`](jasp-modules-tutorial.md): it is the entry point for anyone wanting to write their own JASP modules.

### Getting started & building

- [`JASP building guide`](jasp-building-guide.md) The steps common to all platforms: cloning JASP, installing Qt, setting up a `GITHUB_PAT`, and building in Qt Creator or from the command line
	- [`macOS`](jasp-build-guide-macos.md) macOS-specific requirements and steps
	- [`Linux`](jasp-build-guide-linux.md) Linux-specific requirements and steps, including the Dev Container
	- [`Windows`](jasp-build-guide-windows.md) Windows-specific requirements and steps
- [`Self-signing on macOS`](self-signing-macos.md) Create your own codesigning certificate for local macOS builds
- [`Windows installer`](windows-installer.md) Build and sign MSIX installers yourself
- [`MSIX nightly testing`](msix-nightly-testing.md) Install the certificate needed to test the MSIX nightlies
- [`JASP git guide`](git-guide.md) Brief intro to how we work with Git

### Modules & analyses

- [`Tutorial: develop a JASP module`](jasp-modules-tutorial.md) What a module is and how to install a module you are working on
- [`Developing modules`](jasp-module-workflow.md) Workflow for developing a (new) module
- [`Detailed JASP module structure`](jasp-module-structure.md) The files of a module, including `Description.qml`
- [`QML interfaces guide`](jasp-qml-guide.md) The QML components for analysis input panels, with a [style example](jasp-qml-style-example.qml)
- [`Upgrades.qml`](jasp-upgrade-qml.md) Keep older `.jasp` files loading after you change options or analyses
- [`How to write an R analysis for JASP`](r-analyses-guide.md) General overview of how to write an analysis with `jaspResults`
- [`JASP R style guide`](r-style-guide.md) Follow this style for any `R` file you write!
- [`Option names style guide`](guide-option-names.md) How to name options so the syntax mode stays consistent
- [`Unit tests`](r-unit-test-guide.md) Write and run unit tests for analyses
- [`jaspSyntax`](jasp-syntax-guide.md) Build, install and use the R package that runs JASP analyses in R
- [`Software for humans`](jasp-human-guide.md) Opinion piece on error messages and analysis UI
- [`Background materials`](jasp-background-materials.md) Curated learning materials for the skills you need

### Translation

- [`Guideline for translators`](jasp-guideline-translators.md) How to help translate JASP
- [`Translation rules`](jasp-translation-rules.md) Rules for marking strings for translation in the source files
- [`How translation works`](translate.md) Technical background on translation in JASP

### Internals & investigations

- [`Binary packages as R library paths`](windows-binary-pkgs-libpaths.md) How module R packages are found on Windows
- [`Windows sandbox, EFS & the save crash`](windows-sandbox-efs-save-crash.md) Analysis and implementation plan
- [`QtQml GC crash`](qv4-gc-crash.md) Investigation of the `QV4::markDrain` crash
- [`aiBridge/`](aiBridge/) Design notes and diagrams for the AI feature

### Licensing

- [`License information`](jasp-licensing.md) How JASP is licensed

### User guides

- [`Logging`](../user-guide/logging-howto.md) Turn logging on and find the logfiles
- [`Command line batch runs`](../user-guide/command-line-batch-howto.md) Run a `.jasp` file against several data files
- [`R in JASP batch analyses`](../user-guide/r-commander-batch-howto.md) Create several analyses at once with R in JASP
