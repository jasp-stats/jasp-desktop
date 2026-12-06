# Developing workflow in JASP for modules
So you want to develop a module for JASP? Great!

## Step 1. Install a latest version of JASP

### Windows & macOs
The easiest way to do so is downloading the latest [nightly for your system](https://static.jasp-stats.org/Nightlies/).

### Linux

0. Installing JASP in Linux requires flatpak. Please follow [this link](https://flatpak.org/setup/) if you haven't installed it yet.
1. Add the `flathub-beta` repository with: 

```sh
flatpak remote-add --if-not-exists flathub-beta https://flathub.org/beta-repo/flathub-beta.flatpakrepo
```

3. Install the latest jasp beta with:

```sh
flatpak install flathub-beta org.jaspstats.JASP
```

4. Open it in development mode:

```sh
flatpak run --branch=beta --devel org.jaspstats.JASP
```

> [!WARNING]
> JASP will remember from which branch it was launched.
> To go back to the "normal" jasp, run: 
> ```sh
> flatpak run --branch=stable org.jaspstats.JASP
> ```

#### Problems?
Some users experienced the following error:
```sh
error: runtime/org.kde.Sdk/x86_64/6.7 not installed
```
This can be fixed by manually installing the missing runtime:
```sh
flatpak install org.kde.Sdk
```
and choosing the appropriate version (`6.7` in this example).

### From source (advanced)
In case you want to go the hard way and compile JASP from source, please follow our JASP building guides:

- [For Windows](./jasp-build-guide-windows.md)
- [For macOS](./jasp-build-guide-macos.md)
- [For Linux](./jasp-build-guide-linux.md)

## Step 2. Develop your module
We recommend you to create a new module by forking [this template](https://github.com/jasp-stats/jaspModuleTemplate).
If you prefer, you can fork one of the existing modules in [jasp-stats](https://github.com/jasp-stats).

To start developing your own module you should first understand the [structure of a module](jasp-module-structure.md).
Initially you do not need to add any of the .qml, .R or icon files, but you should minimally have the `Description.qml`, `DESCRIPTION` and `NAMESPACE`.
Forking the aforementioned module template will make all of this for you.

In order to test your module while developing, you'll need to install it on JASP as a development module.
This takes two steps: install the module as an R package into a project library with `renv` ([Step 3](#step-3-install-your-module-into-a-project-library)), then tell JASP where that library is ([Step 4](#step-4-load-it-in-jasp-as-a-developer-module)).

## Step 3. Install your module into a project library
JASP loads a developer module, and the R packages it needs, from an R library that you point it to: the project library.
JASP only uses that library and its own R library, not the libraries of your own R installation, so every package the module needs must be installed in the project library.
The easiest way to fill it is `renv`, which installs the package versions listed in the module's `renv.lock`.

First get the code of the module, for instance with `git clone` or `git checkout`.
An example using `jaspAnova`:

```sh
# in a terminal:
git clone https://github.com/jasp-stats/jaspAnova
cd jaspAnova
R
```

If you don't have `renv` installed already you can get it by running `install.packages('renv')`.

### Install the module and its dependencies
Then, in R, from the module folder (set `moduleName` to the `Package` field of the module's `DESCRIPTION`):

```r
# In R, started from the module folder:
moduleName <- "jaspAnova"   # the Package field of the module's DESCRIPTION
lib <- file.path(path.expand("~"), "jasp-dev-libs", moduleName)

local({   # stops at the first error, also when pasted into R
  # 1. Create a project library for this module
  dir.create(lib, recursive = TRUE, showWarnings = FALSE)
  stopifnot(dir.exists(lib))

  # 2. Fill it with the package versions in renv.lock
  renv::restore(library = lib)

  # 3. renv skips locked packages that R's own library already has, but JASP
  #    does not use that library: install those into lib too
  lock    <- renv::lockfile_read("renv.lock")$Packages
  skipped <- lock[setdiff(names(lock), list.files(lib))]
  specs   <- vapply(skipped, function(p) {
    if (identical(p$RemoteType, "github"))
      paste0(p$RemoteUsername, "/", p$RemoteRepo, "@", p$RemoteSha)
    else if (identical(p$Source, "Repository"))
      paste0(p$Package, "@", p$Version)
    else stop("Install ", p$Package, " ", p$Version, " into ", lib, " by hand")
  }, "")
  if (length(specs)) renv::install(specs, library = lib)

  #    and check that lib has the locked versions (and commits)
  for (p in lock) {
    d <- packageDescription(p$Package, lib.loc = lib)
    if (!is.list(d) || d$Version != p$Version ||
        (identical(p$RemoteType, "github") && !identical(d$RemoteSha, p$RemoteSha)))
      stop(p$Package, " in ", lib, " does not match renv.lock")
  }

  # 4. Install only the module itself, so the locked versions stay as they are
  status <- system2(file.path(R.home("bin"), "R"),
                    c("CMD", "INSTALL", "-l", shQuote(lib), "."))
  if (status != 0) stop("Installing the module failed")

  # 5. Give this path to JASP
  print(normalizePath(lib))
})
```

The last line prints the project library; enter exactly that path in JASP in [Step 4](#step-4-load-it-in-jasp-as-a-developer-module).
Running the first `renv` command for a project might trigger `renv::init`, which asks you to agree to `renv` managing some files; answer `Y`.

Some notes on this code:

- Each module gets its own project library under `jasp-dev-libs` in your home folder. Do not share one library between modules: restoring the `renv.lock` of one module can replace package versions that another module needs.
- Do not use your normal R library, and do not use `tempdir()`: R deletes that folder when the R session ends, and JASP then no longer finds your module.
- The library is passed to `renv` explicitly. Do not set it with `.libPaths()` alone: `.libPaths()` silently ignores a folder that does not exist, which leaves `renv` working in your normal library.
- Do not add `clean = TRUE` to `renv::restore()`: with `library = lib` it can remove packages from the module's default `renv` library instead of from `lib`.
- `renv::restore()` leaves out locked packages that the library of your R installation already has in the same version, including recommended packages such as `lattice`. JASP has its own R and does not see that library, so step 3 installs those into the project library as well: from their package repository at the locked version, or from GitHub at the locked commit. For a package from another source it stops and asks you to install that package into the project library yourself. It then stops if a locked package in the project library has another version, or another commit, than `renv.lock` lists.
- The steps run inside one `local({ ... })` block, so the first error stops all of them, also when you paste the code into R; the path is printed only when everything worked. `moduleName` and `lib` stay defined for the commands below.
- Step 4 installs only the module, with `R CMD INSTALL`. `renv::install('.')` would resolve the dependencies in `DESCRIPTION` again, and can replace a version that `renv.lock` pins, for instance a `jaspBase` commit, by the latest one.

If the module has no `renv.lock`, `renv::restore()` stops with an error.
Then run only the first three lines of the code (up to `lib <- ...`), `dir.create(lib, recursive = TRUE)` and `renv::install('.', library = lib)`, and give JASP the path that `normalizePath(lib)` returns. `renv::install()` installs the module together with the dependencies listed in its `DESCRIPTION` (packages from GitHub, such as `jaspBase`, need to be listed under `Remotes`).
Dependencies that are already installed in one of your own R libraries are not copied into `lib`, so JASP may not find them: install those into `lib` explicitly with `renv::install(<package>, library = lib)`, or add a `renv.lock` to the module.

### Installing extra packages
To run analyses in R while developing you might want `jaspTools`, which is not on CRAN: `renv::install('jasp-stats/jaspTools', library = lib)` installs it from GitHub into your project library.
`renv::install()` resets the library paths when it is done, so put the project library first again before you load it: `.libPaths(c(lib, .libPaths()))`, then `library(jaspTools)`.
The same goes for any other package you need.

If you add a dependency to your module, record it in `renv.lock` with `renv::snapshot()`, excluding the packages that are only there for your own convenience:

```r
renv::snapshot(library = lib, exclude = c('jaspTools'))
```

`jaspTools` should never be a dependency of a JASP module.
To learn more about project libraries, read the `renv` [getting started guide](https://rstudio.github.io/renv/articles/renv.html).

## Step 4. Load it in JASP as a developer module
1. Open JASP.
2. Click on the menu in the top left corner.
3. Navigate to `Preferences`, then `Advanced`.
4. Place a checkmark before `Developer mode`. A `Development module` section appears.
5. In `Project library:`, enter the path that Step 3 printed. You can also click the `Project library:` button to browse for the folder.
6. In `Module name:`, enter the package name of your module, as listed in its `DESCRIPTION` (for instance `jaspAnova`).
7. Go back to JASP's main window and click on the plus symbol in the top right corner.
8. Click on `Install Developer Module`. Until both fields of step 5 and 6 are filled in, this button reads `Select a Developer Module` and opens the preferences instead.

![](./img/dev-jasp.png)

JASP remembers both preferences, but it does not load the developer module on startup: after restarting JASP, click `Install Developer Module` again.

## Step 5. The development cycle
At this point you can start adding the various files the module requires. It is advisable to start with the .qml interface file before adding the analysis in R.

JASP loads your developer module from the project library, not from your source folder, so it does not see your changes automatically.
After every change:

1. Reinstall the module into the project library: run the Step 3 code again from the module folder; once the project library is complete, only the module itself is reinstalled (for a module without `renv.lock`, run `renv::install('.', library = lib)` again).
2. Refresh the module in JASP, in one of these ways:
   - Click on the refresh symbol next to your module in the Modules list (the plus symbol in the top right corner), or press `Ctrl+Shift+D`. This reinstalls the developer module and picks up every change, including the menu in `Description.qml`.
   - On Windows and Linux, press `Ctrl+Shift+R` after changing only R code. This restarts the module's R engine and reruns the module's open analyses.
   - On Windows and Linux, press `Ctrl+Shift+U` after changing only analysis `.qml` files. This reloads the forms of the module's open analyses.

On macOS, use `Cmd` instead of `Ctrl`, but after a reinstall always refresh with the refresh symbol or `Cmd+Shift+D`.
For a project library made as in Step 3, JASP on macOS normally runs the developer module from a patched copy of that library, and only those two update the copy: `Cmd+Shift+R` and `Cmd+Shift+U` reload the old copy.
If you add a checkbox in your .qml file, this checkbox will then also appear on the analysis input panel of your module.
Similarly, if you change the title of your module in the Description.qml file this will change on the ribbon.
As such JASP becomes a development tool, making it much easier to check your changes are correct as you make them.
