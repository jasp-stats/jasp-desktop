
Detailed JASP module structure
================================

## Structure of a JASP module

Modules in JASP follow the general structure of an R package. From now on, we'll assume the reader is familiar with R packaging. If not, check out these excellent materials: Software Carpentries' [R packaging course](https://carpentries-incubator.github.io/lesson-R-packaging/index.html) and, if you want to go deeper, the [R packages book](https://r-pkgs.org/).

On top of it, we provide a graphical user interface. We'll use Qt's `qml` files for this. `qml` files allows us to describe a user interface in terms of their visual components using plain text. More information about the `qml` format can be found [here](https://doc.qt.io/qt-6/qmlapplications.html).

In a nutshell, a JASP module provides no more (and no less) than a user-friendly graphical interface for an underlying R package. See a graphical summary below:

![](./img/puzzle.svg)

## Detailed structure
A module folder looks like a standard R package + some [qml](https://doc.qt.io/qt-6/qmlapplications.html) files in the `inst/` folder:

```sh
.
├── <module_name>.Rproj
├── DESCRIPTION             # Describes the package and lists its dependencies
├── LICENSE
├── NAMESPACE               # Controls function importing
├── NEWS.md                 # (Optional) Changes per version
├── R                       # Where the package functions live
│   └── functions.R
│   └── more-functions.R
│   └── ...
├── README.md
├── renv.lock               # Versions of the R packages the module depends on, for renv
├── po                      # (Optional) Translation sources (R-*.po, QML-*.po)
├── examples                # (Optional) Example .jasp files
├── tests/                  # (Optional) Unit tests
│
│  # === So far, this is just a standard R package ===
│  # === Interaction with JASP starts below === 
│ 
└──inst
    ├── Description.qml     # Builds the ribbon menu
    ├── Upgrades.qml        # Optional
    ├── qmldir              # (Optional) Shares QML components with other modules
    ├──  qml                # Folder containing one or more...
    │   └── analysis_1.qml  # ... module's menus
    │   └── ...
    │   └── translations    # (Optional) Compiled QML translations (.qm)
    ├── po                  # (Optional) Compiled R translations (.mo)
    ├── help                # (Optional) Module's help files
    │   └── ...
    └── icons               # (Optional) Module's icons
        ├── <module_name>.svg
        └── ...
```

The functionality of those files can be graphically summarized as follows:

```mermaid
graph TD
R["R functions"] -- imported via --> NAMESPACE -- called by --> qmls["qml files"] -- to create--> Analyses
Analyses & help & icons & aesthetics["other aesthetics"] -- coordinated by --> Description.qml -- to create --> Menu["Graphical menu"]
```

### `Description.qml`
`Description.qml` is the main configuration file for a JASP Module. It will coordinate all the moving parts in order to create the graphical menu we are aiming for.

It contains a `Description` qml root object where you can add `Package`'s and `Analysis`, `GroupTitle` and `Separator` objects to.

Click below to see an example. In the next lines, we'll dissect it to understand each of its elements.

<details>
	<summary>Example</summary>
  
  ```qml
import QtQuick
import JASP.Module

Description
{
      title: 		    "Amazing module"
      description: 	"This is a totally amazing module."
      icon: 		"amazingIcon.svg"
    
	GroupTitle
	{
		title:    "English Analyses"
		icon:     "englishFlag.svg"
	}

	Analysis
	{
		title:	"Analysis One"
		qml:	"analysisOne.qml"
		func: 	"analysisOne"
	}

	Analysis
	{
		title: 	"Analysis Two with a very long name that might look bad in a menu"
		menu:	"Analysis Two"
		qml:	"analyseTwee.qml"
		func:	"analysisTwo"
	} 

	Separator {}

	GroupTitle
	{
		title:	"Nederlandse Analyses"
		icon:  	"dutchFlag.svg"
	}

	Analysis
	{
		title:    "Analyse een"
		qml:      "analyseEen.qml"
		func:     "analyseEen"
	}

	Analysis
	{
		title:    	"Analyse twee"
		qml:      	"analyseTwee.qml"
		func:    	"analyseTwee"
		icon:    	"romanNumeralII.svg"
	}
}
  ```
</details>

You can see more `Description.qml` files in the wild at virtually any of [our modules on GitHub](https://github.com/jasp-stats).

#### Module Description
So the root object of your `Description.qml` is a `Description` object that has the following properties:

  | property          | description                                                                                                                                                                         |
  |-------------------|-------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------|
  | `title`           | The user-friendly name that is shown in the ribbonbar (top of JASP) and the modules-menu (the right-hand-side menu in JASP).                                                        |
  | `description`     | A description of the module that will be shown during install.                                                                                                                      |
  | `icon`            | The filename of the icon to show in the ribbonbar.                                                                                                                                  |
  | `requiresData`    | Optional: Whether the analyses and/or module require a dataset or not. This is the default for each `Analysis`; it is `true` if not set.                                           |
  | `preloadData`     | Optional: Whether the analyses can handle getting the dataset as an argument to the R-function. This is the default for each `Analysis`; it is `true` if not set.                  |
  | `hasWrappers`     | Optional: Whether the analyses have "wrappers" generated for them, which means they are usable with syntax mode. See `hasWrapper` under [Analysis](#analysis).                     |
  | `alwaysSaveState` | Optional: Overrides whether the state and plot objects are always saved, ignoring the user preference.                                                                              |
  | `neverSaveState`  | Optional: Overrides whether the state and plot objects are never saved, ignoring the user preference.                                                                               |
  | `minJaspVersion`  | Optional: The oldest JASP version the module works with, for instance `"1.0.0"`. An older JASP refuses to load the module and tells the user which version it requires. See the note below the table. |
  | `maxJaspVersion`  | Optional: The newest JASP version the module works with. A newer JASP refuses to load the module.                                                                                  |
  | `useSubMenus`     | Optional: If `true`, each `GroupTitle` and `GroupTitleSmall` becomes an entry of the ribbon menu that opens a submenu with the entries that follow it, up to the next `GroupTitle` or `GroupTitleSmall`. Default `false`. |

`minJaspVersion` and `maxJaspVersion` were added after JASP 0.99.0. JASP 0.99.0 and older do not know these properties and fail to load a `Description.qml` that sets them, instead of showing the version message.

The name, version, author, maintainer, website and license of the module are taken from its [DESCRIPTION](#package-metadata) file (the fields `Package`, `Version`, `Author`, `Maintainer`, `Website` and `License`).
`Description` still accepts the properties `name`, `version`, `author`, `maintainer`, `website` and `license`, so that older `Description.qml` files keep loading, but ignores their values.
The same goes for `multiDataSetAware`, on `Description` and on `Analysis`: it is deprecated and ignored, so you can remove it.

#### Submenu(s) specification
A very important part of [Description.qml](#descriptionqml) is the menu specification, as this makes it possible for a user of your module to actually run your analyses. You specify the analyses your module offers, what their titles are, which [options form](#qml) they use and which R-functions should be called to run them. Furthermore you can add separators between groups of analyses and you can add headers with icons inside the menu to make it clearer what category each group of analyses embodies. 

This menu is specified by a succession of `GroupTitle`, `GroupTitleSmall`, `Separator` and `Analysis` QML objects.
Each of them also accepts these two fields:

  | fieldname | description                                                                                                  |
  |-----------|--------------------------------------------------------------------------------------------------------------|
  | `enabled` | Optional: Set to `false` to leave the entry out of the menu. Default `true`.                                 |
  | `debug`   | Optional: Set to `true` to show the entry only when `Developer mode` is enabled in JASP. Default `false`.    |

##### Analysis
Analyses are the most important element, and you should always have at least one of these. Otherwise your module doesn't do *anything*. It represents, unsurprisingly, one of your analyses. It has the following fields:

  | fieldname      | description                                                                                                                                                                                         |
  |----------------|-----------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------|
  | `title`        | Name of the analysis and, if `menu` is missing, the text shown in the ribbonbutton-menu.                                                                                                            |
  | `func`         | Name of the main R function of an analysis, this should be part of your R-code.                                                                                                                     |
  | `qml`          | Optional: Filename of the qml file associated with an analysis, it must be located in the [qml folder](#qml). If it isn't filled `func + ".qml"` is used.                                           |
  | `menu`         | Optional: Text shown in the menu that opens when the ribbonbutton is clicked. If it isn't entered `title` is used.                                                                                  |
  | `icon`         | Optional: Filename of the icon to show next to `title` in the menu.                                                                                                                                 |
  | `requiresData` | Optional: Whether it requires a dataset or not. If not entered the default is taken from Description.                                                                                               |
  | `preloadData`  | Optional: Whether it can handle getting the dataset as an argument to the R-function. If not entered the default is taken from Description.                                                         |
  | `hasWrapper`   | Optional: Whether this analysis has a generated wrapper, like `hasWrappers` in Description does for all analyses. JASP then runs the analysis by calling `<func>Internal` instead of `<func>`. Default `false`. |

##### GroupTitle
A nice big header for your menu, can have an icon and it will be clearly visible. Useful for breaking up the list in, for instance, "Bayesian" and "Classical".
It has the following fields:

  | fieldname | description                                                                                              |
  |-----------|----------------------------------------------------------------------------------------------------------|
  | `title`   | The text of the header shown in the ribbonbutton-menu.                                                   |
  | `icon`    | Optional: Filename of the icon to show next to `title` in the menu, can be used by analyses and headers. |

##### GroupTitleSmall
A smaller version of `GroupTitle`, with the same fields: the header is less tall and uses a smaller font. Like `GroupTitle`, it starts a new submenu when `useSubMenus` is `true`.
  
##### Separator
A nice line to break your menu even better than a GroupTitle would do.
It has no properties besides `enabled` and `debug`.

### `qml/`
The qml folder is where you place your [qml](https://en.wikipedia.org/wiki/QML) files. In practice you probably want to have at least a single qml file per analysis. You can then specify which file to use per analysis in the [menu](#submenus-specification), the names should include the extension `.qml` as well. A detailed guide on creating QML files can be found [here](jasp-qml-guide.md). As an aside, if you want to go for creating you own reusable qml components you can store them here as well. This is described in more detail [here](jasp-qml-guide.md#advanced-usage).

### `help/`
The help folder is where you place the documentation for your module. You should name the helpfile for each analysis with the exact same name as the `func` of that analysis, with the same capitalisation and the extension `.md` (for instance, jaspRegression has `inst/help/RegressionLinear.md` for `func: "RegressionLinear"`). 
- **Image**:To be able to refer to another helpfile or an image in your module's  helpfile or in the `info` field of the = options in QML you can use a special string.
This string is `%HELP_FOLDER%` and when loaded it will be replaced with the path to the `help`-folder of your module.
So suppose you have an image in `module/help/img/picture.png`, to link to it you would put `"%HELP_FOLDER%/img/picture.png"` in your markdown.
- **Math**:If you want to add math expressions to help documentation, use TeX/LaTeX code into `\\\\(...\\\\)` or `$...$` for inline style, and use `\\\\[...\\\\]` or `$$...$$` for block style math expressions, note that you may need to escape characters such `$\\alpha+\\beta$` to get $\alpha+\beta$.
- **R Code**:Suppose want to display example R code block or highlighting in the help documentation, you can use ` ```r ``` ` with your R code.

### `icons/`
The icons folder is where you should place all icons you want to show, aka one for the ribbonbar that opens the [menu](#submenus-specification) and possibly more for use with headers and/or analyses. Preferably this is an [svg](https://nl.wikipedia.org/wiki/Scalable_Vector_Graphics) because this scales very gracefully. You could also use [png](https://nl.wikipedia.org/wiki/Portable_network_graphics) or [jpg](https://nl.wikipedia.org/wiki/JPEG) but since these do not scale very well they could make your icon look pretty bad on some computers.  If you specify an icon somewhere in [Description.qml](#descriptionqml) you should include the extension but not the path. As an example, the file `ModuleName/inst/icons/myGorgeousIcon.svg` would be specified only as `myGorgeousIcon.svg` and JASP will make sure to retrieve it from this directory.

### `R/`
In the R folder you should place your R file(s). You could add all your analyses into one file, or store separately them into separate files (recommended). You might event want to separate the reusable parts of your code further into their own file(s). The important part is that the name(s) of your main function(s) match the name(s) you specified under `func` in the analysis-entries of the [menu](#submenus-specification). If the analysis has a wrapper (`hasWrappers` or `hasWrapper`), the function JASP calls is `<func>Internal`, and `<func>` is the generated wrapper (a file in `R/` ending in `Wrapper.R`, which says it is generated) that makes the analysis usable from R and syntax mode. A detailed guide on creating R analyses can be found [here](r-analyses-guide.md).

### Package Metadata
Because a JASP Module is also an R package it should contain a [DESCRIPTION](https://cran.r-project.org/doc/manuals/r-devel/R-exts.html#The-DESCRIPTION-file) file and a [NAMESPACE](https://cran.r-project.org/doc/manuals/r-devel/R-exts.html#Package-namespaces) file. 
JASP reads the name, version, author, maintainer, website and license of the module from DESCRIPTION (see [Module Description](#module-description)), and its Imports field to see which other JASP modules your module needs.
JASP does not install the R dependencies listed in DESCRIPTION when it loads a module: released modules come as prebuilt bundles (`.JASPModule` files) that contain the module and the R packages it needs, and a developer module is loaded from an R library you filled yourself with `renv`, from the module's `renv.lock`.
JASP loads the module as an actual R-package, which means you must export each of the main-analysis-functions in the NAMESPACE file to make sure JASP can see these functions (for an analysis with a wrapper JASP calls `<func>Internal`, so export it next to the wrapper `<func>`).

To actually use this shiny new module and work on it see: [development workflow](./jasp-module-workflow.md).

### `Upgrades.qml`
The optional Upgrades.qml file contains any upgrades that must be done on older, saved, versions of your analyses. So this is only of importance after you release a second or later version of your module and it will allow for seamless loading of these older files. For more information on this, see [the manual on Upgrades.qml](jasp-upgrade-qml.md).

### Other files
- `po/` holds the translation sources of the module (`R-*.po` and `QML-*.po`, with their `.pot` templates); the compiled translations go into `inst/po/` (R) and `inst/qml/translations/` (QML).
- `inst/qmldir` turns (some of) your qml files into a QML module, so other modules can reuse your components; see [the QML guide](jasp-qml-guide.md#custom-imports).
- `examples/` holds example `.jasp` files.
- `NEWS.md` lists the changes per version of the module.
