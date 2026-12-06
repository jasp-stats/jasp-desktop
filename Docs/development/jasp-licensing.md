
JASP Licensing
==============

JASP is made up of two parts, or executables. The *JASP* graphical user interface, and the *JASP engine* responsible for running the analyses in the background.

 - As an executable binary, the JASP graphical user interface is released under the [GNU Affero General Public License, version 3](https://www.gnu.org/licenses/agpl.txt)
 - As an executable binary, the JASP engine is released under the [GNU General Public License, version 2](https://www.gnu.org/licenses/gpl2.txt)

The license texts are in the repository: `COPYING.txt` (AGPL3) at the top level and `Engine/COPYING` (GPL2). `NOTICE.txt` covers the R logo and Qt; the third-party code inside the source tree (jsoncpp, base64, SimpleCrypt, toml++) carries its own license header.

The JASP source code itself is licensed:

 - Common: GPL2+
 - Engine: GPL2+
 - Desktop: AGPL3+

The repository has more C++ folders than these three. The table lists every folder that is built into JASP, what it is built into, and the license headers its source files (`.c`, `.cpp`, `.h`, `.hpp`, `.cc`, `.mm`) carry. Counted with a script on the files tracked in git, December 2026; "other" means a third-party license (jsoncpp, base64, SimpleCrypt, toml++).

| Folder | Built as | AGPL3+ | GPL2+ | other | no header |
|---|---|---|---|---|---|
| `Common` | static library | 5 | 12 | 13 | 16 |
| `CommonData` | static library | 15 | 6 | 3 | 34 |
| `QMLComponents` | static library (QML module) | 133 | 0 | 0 | 71 |
| `R-Interface` | static library; on Windows a DLL built with MinGW | 0 | 3 | 0 | 0 |
| `SyntaxInterface` | shared library for the jaspSyntax R package | 1 | 2 | 0 | 0 |
| `Engine` | the `JASPEngine` executable | 0 | 3 | 0 | 0 |
| `Desktop` | `JASPDesktopLib` and the `JASP` executable | 88 | 37 | 1 | 185 |

The JASP graphical user interface, with the filename *JASP*, is built from the *Desktop* folder and the libraries it links: *QMLComponents*, *CommonData* and *Common* (`Desktop/CMakeLists.txt`). As a binary, it is released under the AGPL3 (GPL2+ code can be combined with it because GPL2+ can be treated as GPL3, and the GPL3 and the AGPL3 are compatible).

The JASP engine, with the filename *JASPEngine*, is built from the *Engine* folder and links *QMLComponents*, *CommonData*, *Common* and *R-Interface* (on Windows a separate DLL; `Engine/CMakeLists.txt`). As a binary, it is released under the GPL2 (and cannot be released under the GPL3 because, at present, it has a number of R package dependencies which are GPL2 only). See the open question below.

The R code that runs the analyses is not in this repository's `Engine` folder. It lives in the `Engine/jaspBase` submodule and in the module repositories (`jaspDescriptives`, `jaspRegression`, …). jaspBase and the modules checked for this document (jaspDescriptives, jaspRegression) declare GPL version 2 or later in their `DESCRIPTION` files, and their own `.R` files that carry a header use the GPL2+ header shown below. Code copied from other packages keeps its upstream notice (for example the MASS `stepAIC` code in jaspRegression). A few `.R` helper files are in `CommonData/R/`.

Open question for the maintainers
---------------------------------

This section states facts only; it does not draw a legal conclusion.

 - This document says the engine binary is released under the GPL2, and `Engine/COPYING` is the GPL2 text.
 - `Engine/CMakeLists.txt` (`target_link_libraries(JASPEngine …)`) links `QMLComponents` and `CommonData` into the engine, besides `Common` (and `R-Interface`, which on Windows is a separate DLL).
 - Per the table above, `QMLComponents` has 133 files with the AGPL3+ header and none with the GPL2+ header; `CommonData` has 15 AGPL3+ and 6 GPL2+ headers; `Common`, listed above as GPL2+, has 5 files with the AGPL3+ header (`otoolstuff.cpp`, `tempfiles.{h,cpp}`, `utils.{h,cpp}`).
 - `SyntaxInterface`, a shared library loaded by an R package, links `Common`, `CommonData`, `QMLComponents` and `R-Interface`.

Whether the engine binary can still be distributed under the GPL2 only, and which header new files in `CommonData`, `QMLComponents`, `R-Interface` and `SyntaxInterface` should carry, is for the maintainers to decide.

Contributing to JASP
====================

Individuals contributing to the JASP project should ensure that correct copyright and license statements are added to the beginnings of all source files.

Copyright declarations in source code
-------------------------------------

JASP source files should contain a copyright declaration (followed by the license details). If you are contributing as a *University of Amsterdam* employee, the University holds the copyright, and the copyright assignment should be something like:

    // Copyright (C) 2013-2015 University of Amsterdam

If you are contributing a new file (that you have written), and are not an employee of the University of Amsterdam, then you should place a copyright assignment with your name:

    // Copyright (C) 2015 John Smith

If you are modifying or adding to an existing file in the JASP project, then simply add your name to the copyright holders:

    // Copyright (C) 2013-2015 University of Amsterdam, John Smith


License statement in source code
--------------------------------

Following the copyright statement, a statement of the license should follow. For `CommonData`, `QMLComponents`, `R-Interface` and `SyntaxInterface`, see the open question above.

### Desktop

.c, .cpp, and .h files in Desktop should have the following AGPL3+ header (year and copyright holders may vary).

    //
    // Copyright (C) 2015 University of Amsterdam
    //
    // This program is free software: you can redistribute it and/or modify
    // it under the terms of the GNU Affero General Public License as
    // published by the Free Software Foundation, either version 3 of the
    // License, or (at your option) any later version.
    //
    // This program is distributed in the hope that it will be useful,
    // but WITHOUT ANY WARRANTY; without even the implied warranty of
    // MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
    // GNU Affero General Public License for more details.
    //
    // You should have received a copy of the GNU Affero General Public
    // License along with this program.  If not, see
    // <http://www.gnu.org/licenses/>.
    //

### Engine, Common

.c, .cpp, and .h files in Engine and Common should have the following GPL2+ header (year and copyright holders may vary).

    //
    // Copyright (C) 2015 University of Amsterdam
    //
    // This program is free software: you can redistribute it and/or modify
    // it under the terms of the GNU General Public License as published by
    // the Free Software Foundation, either version 2 of the License, or
    // (at your option) any later version.
    //
    // This program is distributed in the hope that it will be useful,
    // but WITHOUT ANY WARRANTY; without even the implied warranty of
    // MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
    // GNU General Public License for more details.
    //
    // You should have received a copy of the GNU General Public License
    // along with this program.  If not, see <http://www.gnu.org/licenses/>.
    //

### R code

.R files (in jaspBase, the module repositories and `CommonData/R`) should have the following GPL2+ header (note that this is the same as above, but the lines begin with #'es) (year and copyright holders may vary).

    #
    # Copyright (C) 2013-2015 University of Amsterdam
    #
    # This program is free software: you can redistribute it and/or modify
    # it under the terms of the GNU General Public License as published by
    # the Free Software Foundation, either version 2 of the License, or
    # (at your option) any later version.
    #
    # This program is distributed in the hope that it will be useful,
    # but WITHOUT ANY WARRANTY; without even the implied warranty of
    # MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
    # GNU General Public License for more details.
    #
    # You should have received a copy of the GNU General Public License
    # along with this program.  If not, see <http://www.gnu.org/licenses/>.
    #
