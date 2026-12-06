# Translation in JASP: a guide for developers

This guide is for developers who write code that shows text to users. It explains how to mark that text for translation in R, QML and C++, which rules the text has to follow, and how translations get from Weblate into JASP.

If you want to translate JASP, read the [guideline for translators](jasp-guideline-translators.md) instead: translating needs nothing more than a Weblate account.

## Contents

- [Overview](#overview)
- [Marking strings in R](#marking-strings-in-r)
- [Marking strings in QML](#marking-strings-in-qml)
- [Marking strings in C++](#marking-strings-in-c)
- [Rules for all translatable text](#rules-for-all-translatable-text)
- [The i18n check in module repositories](#the-i18n-check-in-module-repositories)
- [The weekly translation workflow](#the-weekly-translation-workflow)
- [Adding a language](#adding-a-language)
- [References](#references)

## Overview

Translators work on [Weblate](https://hosted.weblate.org/projects/jasp/). Each analysis module has two Weblate components, one for the strings of the input panel (QML) and one for the strings of the results (R); jasp-desktop has one, `jaspdesktop`, for the interface. The component names are set by `QML_REPO` and `R_REPO` in the repository's `.github/workflows/translations.yml` and usually follow the module name (`jaspfactor-qml`, `jaspfactor-r`), but not always: jaspQualityControl uses `jaspprocesscontrol-qml` and `jaspprocesscontrol-r`. If the names in a module's workflow look wrong, ask in that module's repository. Strings that come from jaspBase or jaspGraphs are translated in those packages' own components (`jaspbase`, `jaspgraphs`) and catalogs, not in the module's. Weblate opens pull requests with new translations on the repository the component belongs to, and a weekly GitHub Actions workflow merges them and regenerates the translation files.

The files, where `xx` is a language code such as `nl` or `zh_Hans`:

| Repository | Template (`.pot`) | Translations (`.po`) | Compiled |
|---|---|---|---|
| jasp-desktop | `Desktop/po/jaspDesktop.pot` | `Desktop/po/jaspDesktop-xx.po` | `Resources/Translations/jaspDesktop-xx.qm` |
| module, QML | `po/QML-<module>.pot` | `po/QML-xx.po` | `inst/qml/translations/<module>-xx.qm` |
| module, R | `po/R-<module>.pot` | `po/R-xx.po` | `inst/po/xx/LC_MESSAGES/R-<module>.mo` |

Do not edit these files by hand: the workflow regenerates the `.pot`, `.qm` and `.mo` files, and translations come in through Weblate.

At runtime JASP loads the `.qm` files of the language chosen in Preferences > Interface > Preferred language, both its own and those in each module's `qml/translations` folder. The R engine sets `LANG` and `LANGUAGE` to the same language code, so R's `gettext()` finds the module's `.mo` file.

## Marking strings in R

Wrap every string that the user sees in `gettext()`, and use `gettextf()` when values have to be inserted. `gettextf()` translates the format string and then fills it in like `sprintf()`.

```r
table$title <- gettext("Descriptive Statistics")
table$addFootnote(gettextf("The analysis uses the variable %s.", options$dependent))
```

Only the first argument of `gettextf()` and the strings inside `gettext()` are extracted. Strings passed directly to `stop()`, `warning()` or `message()` are **not** extracted (the extraction script in jasp-actions deliberately skips these calls), so wrap them too: `stop(gettext("The variable contains no observations."))`.

**More than one placeholder: number them.** Word order differs between languages, so with two or more placeholders use numbered ones, `%1$s`, `%2$s` and so on, so that a translator can reorder them. Number all placeholders of the string, starting at `%1$`, and do not mix numbered and unnumbered ones; the [i18n check](#the-i18n-check-in-module-repositories) catches some of these mistakes. A numbered argument may be used more than once, but always with the same conversion: `sprintf("%1$s equals %1$d", 4L)` is an error in R.

```r
# Wrong: two unnumbered placeholders
gettextf("Number of factor levels is %s in %s", nLevels, variable)

# Right
gettextf("Number of factor levels is %1$s in %2$s", nLevels, variable)
gettextf("%1$s of the observations, %2$.1f complete cases were used.", label, nComplete)
```

**A literal `%`.** Write it as `%%` inside `gettextf()`. Do not use `gettext()` for a string that contains a `%`: the i18n check rejects it.

```r
gettextf("%s%% CI for Mean Difference", 100 * options$ciLevel)
```

**Do not build sentences from pieces.** Replace `paste()`, `paste0()` and `sprintf()` around user-visible text with one `gettextf()` call, so that the translator sees the whole sentence. Pasting complete, separately translated sentences together is fine.

```r
# Wrong
paste0(100 * options$ciLevel, "% CI for Proportion")

# Right
gettextf("%s%% CI for Proportion", 100 * options$ciLevel)
```

**Do not nest translation calls.** A `gettext()` inside the arguments of `gettextf()` is not extracted, so its string never reaches Weblate. Translate it on its own line, and when the choice is between words of one title, translate the whole alternatives so that the grammar can agree in every language:

```r
# Wrong: "Prior" and "Posterior" are not extracted, and a translated word
# may not fit the translated sentence around it
gettextf("Conditional %s Plots", if (type == "Prior") gettext("Prior") else gettext("Posterior"))

# Right
if (type == "Prior") gettext("Conditional Prior Plots") else gettext("Conditional Posterior Plots")
```

**Plural forms.** When a message depends on a count, use `ngettext()` with two complete messages instead of translating the singular and plural words separately:

```r
sprintf(ngettext(length(miss),
                 "Variable %s contains missing values.",
                 "Variables %s contain missing values."),
        paste(sQuote(miss), collapse = ", "))
```

**Plot expressions.** Strings inside an `expression()` are not extracted. Build the expression with `bquote()` and translate the text part:

```r
# Instead of: expression(paste("Population proportion", ~theta))
xName <- bquote(paste(.(gettext("Population proportion")), ~theta))
```

**Special characters.** `\uXXXX` escapes inside `gettext()` work: the extraction writes the actual character to the `.pot` file and the runtime lookup finds the translation (for example `gettext("Under H\u2080")` in jaspPower). A string that consists only of a symbol, such as `"\u03B1"`, needs no translation; just use the string.

## Marking strings in QML

Wrap literal strings in `qsTr()` and insert values with `%1`, `%2` and `.arg()`. Qt placeholders are already numbered, so translators can reorder them.

```qml
Text { text: qsTr("File %1 of %2").arg(counter).arg(total) }
```

By default, the translation context of a `qsTr()` string is the base name of the QML file (a `pragma Translator` line in the file overrides it). The same text in files with different names gives separate entries on Weblate, but files with the same name in different folders share one entry: jaspMachineLearning has two `ClusterMeans.qml` files with `qsTr("Cluster means")` and a single entry for both. If such strings need different translations, give them a disambiguation, `qsTr("Cluster means", "table title")`, or an explicit context with `qsTranslate("Context", "text")`.

Do not put a URL inside `qsTr()`; pass it with `.arg()`:

```qml
text: qsTr("More information is available at %1.").arg("https://jasp-stats.org")
```

## Marking strings in C++

Use `tr()` in classes that have the `Q_OBJECT` macro, where the class name is the translation context, and in any class that declares `Q_DECLARE_TR_FUNCTIONS(Context)`, whatever its base class, as the data importers in `Desktop/data/importers/` do (`DatabaseImporter` is a `QObject` subclass without `Q_OBJECT`; the macro gives it its own context). Use `QObject::tr()` only where neither is available. Do not change an existing `tr()` into `QObject::tr()`: that changes the context, and the existing translations no longer match. A `QObject` subclass with neither macro inherits `tr()` with its base class as context, while lupdate files the string under the subclass name, so the translation is never found. Placeholders work as in QML:

```cpp
errorMsg = tr("Refreshing the analysis may change the results.");
errorMsg = tr("Cannot find a source %1 for VariableList %2").arg(dropKey).arg(listView->name());
```

lupdate scans the `.cpp`, `.h` and `.qml` files of the whole repository. Strings in `.cpp.in` and `.h.in` files are not extracted, even though the workflow passes these extensions.

## Rules for all translatable text

- Translators see each string on its own: the location in the code is stripped from the translation files. Keep sentences whole and make each string understandable without the code around it.
- Do not choose between words inside a sentence; choose between whole sentences. Not `gettextf("File %s is %s protected", file, if (rw) "write" else "read")`, but `if (rw) gettextf("File %s is write protected", file) else gettextf("File %s is read protected", file)`.
- Do not mark empty strings (`gettext("")`, `qsTr("")`): in the `.po` format the empty string is reserved for the file header.
- Do not put URLs in translatable strings; insert them as a placeholder value.

## The i18n check in module repositories

Module repositories run `.github/workflows/i18nCheck.yml` on every push and pull request that changes `.R`, `.qml`, `.po` or `.yml` files. It calls the reusable workflow `.github/workflows/i18nCheck.yml` in [jasp-actions](https://github.com/jasp-stats/jasp-actions), which installs the R packages `potools` and `cli` and runs [`translations/i18nCheck.R`](https://github.com/jasp-stats/jasp-actions/blob/master/translations/i18nCheck.R) in the repository root. jasp-desktop has no such check.

The check fails on some common mistakes in the R code: empty `gettext("")` calls, several unnumbered placeholders in one message, badly numbered placeholders, a `%` inside `gettext()` instead of `gettextf()`, and URLs inside translatable strings. It also fails on `po/R-*.po` files that `tools::checkPoFile()` rejects, for example a translation whose placeholders do not match the English text, and on `po/QML-*.po` translations that consist only of spaces. In QML it only reports empty `qsTr()` calls and URLs inside `qsTr()`. The check catches only part of the mistakes the rules above describe, so passing it does not prove a string is right; `i18nCheck.R` in jasp-actions is the authority on what exactly it checks.

## The weekly translation workflow

Every repository with translations has a `.github/workflows/translations.yml` that runs once a week, early on Saturday (UTC), and can also be started by hand. In jasp-desktop it always works on the `development` branch. In modules a scheduled run works on the default branch, but a run started by hand works on, and pushes to, the branch it was started from, while it merges the Weblate pull requests into their own target branch. Start manual runs from the default branch. It sets the Weblate component names (`QML_REPO`, `R_REPO`) and runs two actions from jasp-actions:

1. [`wlcLock`](https://github.com/jasp-stats/jasp-actions/tree/master/wlcLock) commits pending changes on Weblate and locks the components, so that nobody translates while the files are regenerated.
2. [`translations`](https://github.com/jasp-stats/jasp-actions/tree/master/translations) then:
   1. installs R and the GNU gettext tools, and runs `findAndMergeWeblate.sh`, which approves and squash-merges the open pull requests by Weblate (at most two per run);
   2. checks out the branch, installs Qt 6.8 and runs `generateLanguageFiles.sh`: `lupdate` extracts the QML and C++ strings into the `.pot` file and updates the `.po` file of each language, `msgattrib` removes obsolete entries and source locations, and `lrelease` compiles each `.po` file into a `.qm` file;
   3. in modules, runs `translate.R`, which extracts the R strings into `po/R-<module>.pot`, merges them into every `po/R-xx.po` with `msgmerge`, and compiles each into `inst/po/xx/LC_MESSAGES/R-<module>.mo` with `msgfmt`;
   4. commits the changed files as "updated translation files" and pushes them directly to the branch;
   5. resets and unlocks the Weblate components, which then pick up the new strings.

jasp-desktop translations are part of the next nightly build or release, but only for languages that are in the workflow's `LANGUAGE_CODES` list and enabled in JASP (see [Adding a language](#adding-a-language)); for other languages the `.qm` file is not rebuilt or not used. A module translation reaches JASP only once a module release that contains it is the bundle JASP installs: on Windows and macOS the versions listed in `Modules/remote-bundles.json`, which can differ per platform; Flatpak builds use prebuilt modules instead. Users can also update a module from within JASP.

## Adding a language

Translators start a new language on Weblate (see the [guideline for translators](jasp-guideline-translators.md#adding-languages)); Weblate then adds the `.po` files through its pull requests. Whether the language appears in JASP depends on:

- `generateLanguageFiles.sh` in jasp-actions has a fixed list of language codes (`LANGUAGE_CODES`). Only the QML and C++ translations of these languages are updated and compiled into `.qm` files. The R translations do not depend on this list: `translate.R` handles every `po/R-*.po` file except `po/R-en@quot.po` (it generates the `en@quot` catalog itself from the template).
- `LanguageModel::LanguageInfo::_allowedLanguages` in `Desktop/utilities/languagemodel.cpp` lists the languages JASP offers. A `.qm` file of a language that is not in this list is ignored. The boolean says whether the translation is complete; incomplete languages are marked "(incomplete)" in the language menu.
- The language menu is built from the desktop's own files, `Resources/Translations/jaspDesktop-xx.qm`. A module's `.qm` file is only used for a language that the desktop already offers, so a language translated only in a module cannot be selected.

## References

- [Weblate project of JASP](https://hosted.weblate.org/projects/jasp/)
- [jasp-actions translations folder](https://github.com/jasp-stats/jasp-actions/tree/master/translations)
- [Writing source code for translation (Qt)](https://doc.qt.io/qt-6/i18n-source-translation.html)
- [Internationalization with Qt Quick](https://doc.qt.io/qt-6/qtquick-internationalization.html)
- [GNU gettext manual](https://www.gnu.org/software/gettext/manual/gettext.html)
- [Translating R packages (R Core)](https://developer.r-project.org/Translations30.html)
