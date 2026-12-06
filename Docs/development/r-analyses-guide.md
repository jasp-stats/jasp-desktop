How to Write R Analyses for JASP
================================

This document will guide you through the process of writing an R analysis for JASP.

## Prerequisites

In order to get the most out of this guide, we recommend you to fulfill two prerequisites:

First, this guide assumes that you have knowledge about basic R concepts, such as functions and packaging.

Second, be aware that a JASP module also requires working with `QML` files for creating the interface. It is possible to learn this language on the go, especially if you use [our template](https://github.com/jasp-stats/jaspModuleTemplate). This being said, this could be a good moment for taking a look at our [QML guide](jasp-qml-guide.md).

If you feel you're not yet there, we invite you to take a look at our [JASP background materials](jasp-background-materials.md).

---

Every JASP R analysis will consist of several types of functions:
1. a single main analysis function that organizes the analysis and its output,
2. one or multiple create functions that create output elements (such as tables and plots), and
3. one or multiple fill up functions that compute results and fill the output elements.

In the remainder of this document, you will learn how to write these types of functions. Explanations will be illustrated using a simplified version of the Binomial Test from [jaspFrequencies](https://github.com/jasp-stats/jaspFrequencies). Its form has the options `variables`, `testValue`, `alternative`, `ci`, `ciLevel`, `vovkSellke` and `descriptivesPlot`; unlike the real analysis it has no optional Counts variable and its plot shows no confidence interval, so every row of the data is one observation. If you're writing a simple analysis it may suffice to work through steps 1 to 5. During these steps you will learn how to write a straightforward analysis that contains a table and a plot. The addenda at the end of this guide cover, among other things, (1) how multiple related tables or plots may be grouped together and (2) how we write analyses whose tables and plots revolve around a single computed model (as opposed to separately calculating results for each table and/or plot).

Please note that R code for JASP should follow JASP's [R style guide](r-style-guide.md), option names should follow the [option name guide](guide-option-names.md), and every text shown to the user must be translatable (see [translation rules](jasp-translation-rules.md)): wrap it in `gettext()` or `gettextf()`.

Table of Contents:
- [Step 1 - Creating the Main Analysis Function](#step-1---creating-the-main-analysis-function)
  * [Step 1.1 - The Arguments](#step-11---the-arguments)
- [Step 2 - Checking if Results can be Computed](#step-2---checking-if-results-can-be-computed)
- [Step 3 - The Dataset](#step-3---the-dataset)
  * [A note on column names](#a-note-on-column-names)
- [Step 4 - Checking for Errors](#step-4---checking-for-errors)
  * [Step 4.1 - Stopping the Analysis Yourself](#step-41---stopping-the-analysis-yourself)
- [Step 5 - Creating Output Tables and Plots](#step-5---creating-output-tables-and-plots)
  * [Step 5.1 - Tables](#step-51---tables)
    + [Step 5.1.1 - Title](#step-511---title)
    + [Step 5.1.2 - Dependencies](#step-512---dependencies)
    + [Step 5.1.3 - Citations](#step-513---citations)
    + [Step 5.1.4 - Column Specification](#step-514---column-specification)
    + [Step 5.1.5 - Expected Table Size](#step-515---expected-table-size)
    + [Step 5.1.6 - Footnotes](#step-516---footnotes)
    + [Step 5.1.7 - Adding the Table to the Output](#step-517---adding-the-table-to-the-output)
    + [Step 5.1.8 - Filling the table](#step-518---filling-the-table)
    + [Step 5.1.9 - Reporting Errors](#step-519---reporting-errors)
    + [Step 5.1.10 - Multiple Tables](#step-5110---multiple-tables)
  * [Step 5.2 - Plots](#step-52---plots)
    + [Step 5.2.1 - Creating a JASP Plot](#step-521---creating-a-jasp-plot)
    + [Step 5.2.2 - Dependencies](#step-522---dependencies)
    + [Step 5.2.3 - Citations](#step-523---citations)
    + [Step 5.2.4 - Adding the Plot to the Output](#step-524---adding-the-plot-to-the-output)
    + [Step 5.2.5 - Filling the Plot](#step-525---filling-the-plot)
    + [Step 5.2.6 - Reporting Errors](#step-526---reporting-errors)
    + [Step 5.2.7 - Multiple Plots](#step-527---multiple-plots)
  * [Step 5.3 - Text](#step-53---text)
    + [Step 5.3.1 - Displaying Text in JASP](#step-531---displaying-text-in-jasp)
    + [Step 5.3.2 - Dependencies](#step-532---dependencies)
    + [Step 5.3.3 - Adding the Text to the Output](#step-533---adding-the-text-to-the-output)
    + [Step 5.3.4 - Formatting the Text](#step-534---formatting-the-text)
    + [Step 5.3.5 - Multiple Texts](#step-535---multiple-texts)
- [ADDENDUM I - Grouping Multiple Output Elements Together](#addendum-i---grouping-multiple-output-elements-together)
  * [Creating a JASP Container](#creating-a-jasp-container)
  * [Using a Container](#using-a-container)
  * [Dependencies](#dependencies)
    + [Value Remains in Option](#value-remains-in-option)
  * [Propagating Errors Through a Container](#propagating-errors-through-a-container)
- [ADDENDUM II - Reusing Results for Multiple Output Elements](#addendum-ii---reusing-results-for-multiple-output-elements)
  * [Creating a JASP State](#creating-a-jasp-state)
  * [Dependencies](#dependencies-1)
  * [Computing Results](#computing-results)
  * [Storing Results in the State](#storing-results-in-the-state)
  * [Retrieving the State Object](#retrieving-the-state-object)
- [ADDENDUM III - Images](#addendum-iii---images)
- [ADDENDUM IV - Math](#addendum-iv---math)
- [ADDENDUM V - Wrappers and R Syntax](#addendum-v---wrappers-and-r-syntax)
- [ADDENDUM VI - Analyses that Use Multiple Datasets](#addendum-vi---analyses-that-use-multiple-datasets)
- [ADDENDUM VII - Progress Bar](#addendum-vii---progress-bar)
- [Testing Your Analysis](#testing-your-analysis)

## Step 1 - Creating the Main Analysis Function
Each analysis in JASP needs a main analysis function. This function will provide an overview of all output elements and steps that are needed to conduct the full analysis. The name of the function must match the (case sensitive) name you specified in the `func` property of the [`Analysis`](jasp-module-structure.md#analysis) in your `inst/Description.qml` file.

The example in this guide assumes a module without wrappers, so the function is called `BinomialTest`. If the module sets `hasWrappers: true` (as jaspFrequencies does), JASP calls `<func>Internal` instead, so the function you write must then be called `BinomialTestInternal`, and `BinomialTest` is the generated wrapper; see [ADDENDUM V - Wrappers and R Syntax](#addendum-v---wrappers-and-r-syntax).

### Step 1.1 - The Arguments
The main analysis function has the following arguments:
- `jaspResults`: the object that will contain all results from this analysis and connects them to the output
- `dataset`: a `data.frame` with the data the analysis needs, already loaded by JASP (see [Step 3 - The Dataset](#step-3---the-dataset))
- `options`: a named list of interface options selected by the user; each name matches the name of a QML component

An analysis that works with more than one dataset gets `dataset = NULL` and an extra argument `datasets`; see [ADDENDUM VI - Analyses that Use Multiple Datasets](#addendum-vi---analyses-that-use-multiple-datasets).

<details>
	<summary>Code</summary>

  ```r
  BinomialTest <- function(jaspResults, dataset, options) {
    # the next steps fill in the body of this function
  }
  ```

</details>

## Step 2 - Checking if Results can be Computed
Analyses usually require a minimum input before they can run. For example, an analysis might need at least one value, or some data, to be provided by the user. The behavior of the code should be different depending on this value being already provided or not. For instance, it should show tables but filled with dots instead of actual results, plots including just the axes, ... See an example in the diagram below:

```mermaid
flowchart LR
A(["Start"]) --> Decision{"Is all input provided?"} --yes--> B["Compute results and show them"]
Decision --"not yet"--> C["Print empty results placeholder"]
```

We have to determine early in the analysis whether we are ready to compute the results. In the Binomial Test, at least one variable is needed in order to compute results:

<details>
  <summary>Code</summary>

  ```r
  BinomialTest <- function(jaspResults, dataset, options) {

    ready <- (length(options$variables) > 0) # Only TRUE if 1 or more variables are provided

    options <- .parseAndStoreFormulaOptions(jaspResults, options, "testValue")

    # the next steps continue here
  }
  ```

</details>

The test value comes from a `FormulaField`, in which the user may also type a formula such as `1/2`. `.parseAndStoreFormulaOptions()` replaces `options$testValue` with the computed number, keeps what the user typed in `options$testValueUnparsed`, and stores the number in a state in `jaspResults`, so it is computed only once.

## Step 3 - The Dataset
JASP loads the data before it calls your analysis and passes it as `dataset`. This is controlled by the `preloadData` property in `inst/Description.qml`: it can be set for the whole module on the `Description` object, or for a single `Analysis`, and it defaults to `true` (see [the Description.qml documentation](jasp-module-structure.md#module-description)). With `preloadData: false`, `dataset` is `NULL` and the analysis has to read the data itself, for example with `readDataSetByVariableTypes()`. An analysis that uses multiple datasets always gets its data preloaded, in `datasets` (see [ADDENDUM VI - Analyses that Use Multiple Datasets](#addendum-vi---analyses-that-use-multiple-datasets)).

Reading data is always a tricky matter. Computers are devoid of common sense, so very often we have to explicitly specify how variables must be interpreted (are they a scale?, a nominal?, an ordinal?, ...). Each column in the data has a type set on it, which is how it is shown in the dataviewer. However, for an analysis you might well want to get a different type, just for that analysis. Or even get a scale *and* a nominal version of the column.
The preloading of data in JASP actually takes that into account and adds every column selected in any qml component to a dataset, converted to exactly the type requested by the user.
Just like you can write `columnName.scale` or `columnName.nominal` in a JASP filter or computed column.

### A note on column names
The column names in `dataset` are encoded: they look like `JASPColumn_D<dsId>_F<filterId>_<n>_Encoded`, where `<dsId>` and `<filterId>` identify the dataset and the filter and `<n>` the column. The encoding lets JASP handle any character in a column name, also when a dependency of your analysis cannot. The variable names in `options` are encoded the same way, so you can use them directly and should not encode them again:

```r
dataset[[options$variables[1]]]
```

JASP decodes the output for you: the text in tables, footnotes and titles is decoded before it reaches the results, and the axis titles and legend titles of a ggplot2 plot are decoded before the plot is drawn. Other text in a plot, such as axis tick labels, is only decoded after ggplot2 has laid out the plot, so the space reserved for it is based on the much longer encoded name. If you use column names as tick labels, decode them yourself with `decodeColNames()` (`encodeColNames()` does the opposite), for example:

```r
plot <- ggplot2::ggplot(plotData, ggplot2::aes(x = variable, y = value)) +
  ggplot2::scale_x_discrete(labels = decodeColNames)
```

## Step 4 - Checking for Errors
Checking for errors is a strong form of what we did in [Step 2 - Checking if Results can be Computed](#step-2---checking-if-results-can-be-computed). Even when an analysis has the right number and types of inputs, it might still crash. Think for instance of divisions by zero, numerical overloads, ...

We can expand our logical diagram with an extra verification step:

```mermaid
flowchart LR
A(["Start"]) --> Decision{"Is all input provided?"} --yes--> Test{"The input has errors?"}
Test --yes--> Interrupt["Don't compute and warn user"]
Test --"no"--> B["Compute results and show them"]
Decision --"not yet"--> C["Print empty results placeholder"]
```

The error checks that should be conducted depend on the analysis. Most common error checks are implemented in the convenience function `.hasErrors(dataset, type, custom, message, exitAnalysisIfErrors, ...)`. The arguments you can supply are as follows:

- `dataset`: the dataset to check, usually the `dataset` argument of your analysis
- `type`: vector of strings containing names of the checks -- see below.
- `custom`: either a function or a named list of functions. If you wish to check for something that is not included you can include your own checks here. If a function returns a character string `.hasErrors` assumes it is an error. If a function returns `NULL` then no error will be reported. E.g., `function() { if (options$testValue == 1 && options$alternative == "greater") return(gettext("Cannot test the hypothesis that the test value is greater than 1.")) }`
- `message`: `short` or `default` [default: `default`], should only the first failure of a check be reported in footnote style (`short`), or should every check failure be mentioned in multi-line form?
- `exitAnalysisIfErrors`: boolean [default: `FALSE`], should the entire analysis be aborted when a failing check is encountered (`TRUE`), or should the analysis continue running (`FALSE`).
- `...`: arguments passed on to each individual error check -- see below.

`.hasErrors` returns `FALSE` when all checks pass (unless you specify `exitAnalysisIfErrors=TRUE`, in which case a failing check stops the analysis). Otherwise it returns a list with the error `message` and an element for each failed check, named after the check: `list(message=..., error-check-name1=..., error-check-name2=...)`. That element holds the variables that failed the check when the check reports them, and `TRUE` otherwise (for example for `varCovMatrix` and for named custom checks). An unnamed custom check (a single function) adds only to the `message`.

Each error check can be further customized by supplying check-specific arguments. For `.hasErrors` to understand where each argument has to go you need to prefix them with the checks name. So if check `aCheck` has argument `anArg` that you wish to supply with `value` then you call `aCheck.anArg = value`. If multiple checks have the same argument then you can also specify `all.anArg = value`; the `all.` prefix supplies it to all checks with argument `anArg`. Note that for most checks you can specify the `target` variable they must check, e.g., `aCheck.target=options$dependent`, you can (1) specify these targets individually per check, or (2) use `all.target=options$dependent` or (3) omit the target to automatically check all columns in the provided dataset. The check names and arguments are as follows (\* denotes required arguments):

1. `infinity`: Check for infinity in a variable.
- `target`: string vector indicating the target variables.
- `grouping`: string vector indicating the grouping variables.
- `groupingLevel`: vector indicating the level of each of the grouping variables.

2. `negativeValues`: Check for negative values in a variable.
- `target`: string vector indicating the target variables.
- `grouping`: string vector indicating the grouping variables.
- `groupingLevel`: vector indicating the level of each of the grouping variables.

3. `missingValues`: Check for missing values in a variable.
- `target`: string vector indicating the target variables.
- `grouping`: string vector indicating the grouping variables.
- `groupingLevel`: vector indicating the level of each of the grouping variables.

4. `limits`: Check if a variable is between certain limits.
- `target`: string vector indicating the target variables.
- `min`:  number [default: `-Inf`] indicating minimum allowed (inclusive).
- `max`: number [default: `Inf`] indicating maximum allowed (inclusive).

5. `observations`: Check the number of observations in a variable.
- `target`: string vector indicating the target variable.
- `grouping`: string vector indicating the grouping variables.
- `groupingLevel`: vector indicating the level of each of the grouping variables.
- `amount`\*: string vector indicating the amount to check for (e.g. '< 2', or '!= 2').

6. `observationsPairwise`: Check the number of observations per pair.
- `target`: string vector indicating a target pair.
- `grouping`: string vector indicating the grouping variables.
- `groupingLevel`: vector indicating the level of each of the grouping variables.
- `amount`\*: string vector indicating the amount to check for (e.g. '< 2', or '!= 2').

7. `factorLevels`: Check if there are the required amount of levels in factors.
- `target`: string vector indicating the target variables.
- `amount`\*: string vector indicating the amount to check for (e.g. '< 2', or '!= 2').

8. `variance`: Check for a certain variance in a variable.
- `target`: string vector indicating the target variables.
- `grouping`: string vector indicating the grouping variables.
- `groupingLevel`: vector indicating the level of each of the grouping variables.
- `equalTo`: single number [default: `0`].

9. `varCovMatrix`: Check if data is square, symmetrical and/or positive-definite
- `nrow`: boolean [default: `TRUE`], specifying if dataset must be square.
- `symm` boolean [default: `TRUE`], specifying if dataset must be symmetrical.
- `posdef` boolean [default: `TRUE`], specifying if dataset must be positive-definite.

10. `varCovData`: Check if the matrix returned by specified function is positive definite.
- `target`: string vector indicating the target variables.
- `grouping`: string vector indicating the grouping variables.
- `corFun`: a function [default: `stats::cor`] that calculates a correlation matrix or covariance matrix (e.g., `cor` or `cov` are recommended)
- `corArgs`: list with additional arguments to `corFun`, i.e. `use = "pairwise"`.

11. `modelInteractions`: In case of interactions, check whether all main effects and lower-order interaction terms are in the model.
- `modelTerms`\*: a list of models terms, generated by specifying `listViewType: JASP.Interaction` in an AssignedVariablesList.

12. `duplicateColumns`: Check if a variable occurs more than once in the dataset.
- `target`: string vector indicating the target variables [default: all variables in the dataset].
- `grouping`: string vector indicating the grouping variables.

13. `missingRows`: Check if too many rows consist entirely of missing values.
- `target`: string vector indicating the target variables (without `grouping`, a single target currently never fails the check; use two or more).
- `grouping`: a single grouping variable (more than one is not supported).
- `maximumPercentageMissing`: number [default: `30`], the highest allowed percentage of rows in which all target variables are missing.

Some examples:

<details>
	<summary>Code</summary>

  ```r
    # Error check: Weird data for dependent variable in each level of the grouping variable
    .hasErrors(dataset, type = c('observations', 'variance', 'infinity'),
              all.target = options$variables, all.grouping = options$groupingVariable,
              observations.amount = c('< 3'), exitAnalysisIfErrors = TRUE)
  ```

  ```r
    # Error check: Check for non-positive definite variance-covariance matrix
    covnwt <- stats::cov
    .hasErrors(dataset, type = 'varCovData',
              varCovData.target = c(options$dependent, options$covariates),
              varCovData.corFun = covnwt, exitAnalysisIfErrors = TRUE)
  ```

</details>

For the Binomial Test, we need to make sure that there is a least one factor level for each variable and that we have at least one observation for each level of the variables.

<p><details>
	<summary>Code</summary>

  ```r
  BinomialTest <- function(jaspResults, dataset, options) {

    ready <- (length(options$variables) > 0)

    options <- .parseAndStoreFormulaOptions(jaspResults, options, "testValue")

    if (ready)
      .binomCheckErrors(dataset, options)

    # the next steps continue here
  }
  ```

</details></p>

Where `.binomCheckErrors()` looks like:

<p><details>
	<summary>Code</summary>

  ```r
  .binomCheckErrors <- function(dataset, options) {
    # Error Check 1: Number of levels of the variables
    .hasErrors(dataset = dataset, type = "factorLevels",
               factorLevels.target  = options$variables, factorLevels.amount  = "< 1",
               exitAnalysisIfErrors = TRUE)

    # Error check 2: 0 observations for a level of a variable
    for (variable in options$variables) {
        .hasErrors(dataset = dataset, type = "observations",
        observations.target = variable, observations.amount  = "< 1",
        observations.grouping = variable, exitAnalysisIfErrors = TRUE)

    }

  }
  ```

</details></p>

### Step 4.1 - Stopping the Analysis Yourself
If your analysis finds a problem that `.hasErrors()` does not check for and continuing makes no sense, call `.quitAnalysis(message)`. It stops the analysis with a `validationError`, so the user sees your message instead of a crash report. This is also what `.hasErrors(..., exitAnalysisIfErrors = TRUE)` does when a check fails.

```r
if (nlevels(dataset[[options$variables[1]]]) > 50)
  .quitAnalysis(gettext("The variable has more than 50 levels."))
```

## Step 5 - Creating Output Tables and Plots
It is now time to think about our output. What tables and plots do we want to display? In most analyses you will have one main output table that is always shown and then a number of tables and plots that are optional. As a table is almost always shown we will first start explaining how to create it.

### Step 5.1 - Tables
At this point we start using `jaspResults` which was passed into our function at the start of the analysis. `jaspResults` is used to store all our results. It also helps us figure out if we can re-use any of our tables and plots between calls to our analysis function. Whereas this may sound complex, there is an easy way to check for it: we can just check whether the table we want to make is defined (i.e. not `NULL`) in `jaspResults`. If it is not defined (i.e. `NULL`), the table needs to be created:

<p><details>
	<summary>Code</summary>

  ```r
  BinomialTest <- function(jaspResults, dataset, options) {

    ready <- (length(options$variables) > 0)

    options <- .parseAndStoreFormulaOptions(jaspResults, options, "testValue")

    if (ready)
      .binomCheckErrors(dataset, options)

    if (is.null(jaspResults[["binomialTable"]]))
      .binomTableMain(jaspResults, dataset, options, ready)

    # the next steps continue here
  }
  ```

</details></p>

Don't worry about the name `"binomialTable"` nor the function `.binomTableMain` for now. We'll show where this comes from in [Step 5.1.7 - Adding the Table to the Output](#step-517---adding-the-table-to-the-output).

The steps below build `.binomTableMain()` piece by piece; each code block only shows the lines that the step adds. [Step 5.1.8 - Filling the table](#step-518---filling-the-table) shows the complete function.

#### Step 5.1.1 - Title
A table is a bit more than just a `data.frame`. It contains attributes such as a title, dependencies, etc. Let's start by creating a JASP table object and giving it a title that will be displayed in the output:

<details>
	<summary>Code</summary>

  ```r
  .binomTableMain <- function(jaspResults, dataset, options, ready) {
    binomialTable <- createJaspTable(title = gettext("Binomial Test"))

    # the next steps continue here
  }
  ```

</details>

#### Step 5.1.2 - Dependencies
Now we need to specify the analysis options on which the table depends. If the value of any of these options changes, the table will be removed from the output and needs to be newly computed. However, if none of these options changes the next time the analysis is called, the table can be reused:

<details>
	<summary>Code</summary>

  ```r
    binomialTable$dependOn(c("variables", "testValue", "alternative", "ci", "ciLevel", "vovkSellke"))
  ```

</details>

#### Step 5.1.3 - Citations
Many analyses in JASP are based on the work of others and it is important we give them credit. To add citations to a JASP table you can use `$addCitation()`. You do not have to cite JASP itself: JASP adds the JASP Team citation to every analysis.

<details>
	<summary>Code</summary>

  ```r
    binomialTable$addCitation("Clopper, C. J., & Pearson, E. S. (1934). The use of confidence or fiducial limits illustrated in the case of the binomial. Biometrika, 26(4), 404-413.")
  ```

</details>

#### Step 5.1.4 - Column Specification
We'll also have to specify what columns our table will have. Some columns are always part of the table. Others depend on whether the user selected the corresponding option in the interface or not. Each column requires a description of what it is and how it should be displayed. The descriptions may contain any of the following (\* denotes required fields):
  - `name`\*: the column identifier
  - `title`\*: displayed at the top of the column; if not specified (set to `""`) the `name` argument is used
  - `type`\*: one of `string`, `number`, `integer` or `pvalue` (or the less common `mixed` and `separator`)
  - `format`: format specifiers for `type` is `number` (multiple can be specified, separated by semicolons), default value is `sf:4;dp:3`:
      - `dp:X` - format to X decimal places
      - `sf:X` - format to X significant figures
      - `p:X`  - if the value is less than X, substitute `< X` in its place (`p:.001` is common)
      - `pc`   - format the number as a percentage (multiply it by 100, and add a % sign) (does not work in conjunction with sf)
      - `monetary` or `monetary:X` - format the number as an amount of money in currency X, a currency code such as `USD` or `JPY` (default `EUR`)
      - `thousands` - use thousands separators
      - `~`    - put `~` in front of the number, to show that it is approximate
  - `combine`: boolean specifying if cells in the column should be merged if they contain the same value
  - `overtitle`: adds a title which is positioned above all columns that specify the same overtitle (often used for confidence intervals, where the lower and upper bound are in separate columns, but the added overtitle groups them together)

<p><details>
	<summary>Code</summary>

  ```r
    binomialTable$addColumnInfo(name = "variable",   title = gettext("Variable"),   type = "string", combine = TRUE)
    binomialTable$addColumnInfo(name = "level",      title = gettext("Level"),      type = "string")
    binomialTable$addColumnInfo(name = "counts",     title = gettext("Counts"),     type = "integer")
    binomialTable$addColumnInfo(name = "total",      title = gettext("Total"),      type = "integer")
    binomialTable$addColumnInfo(name = "proportion", title = gettext("Proportion"), type = "number")
    binomialTable$addColumnInfo(name = "p",          title = gettext("p"),          type = "pvalue")

    if (options$vovkSellke) # This column is only added if the user selects it
      binomialTable$addColumnInfo(name = "vovkSellke", title = gettext("VS-MPR"), type = "number", format = "sf:4")

    if (options$ci) {
      binomialTable$addColumnInfo(name = "lowerCI", title = gettext("Lower"), type = "number", format = "sf:4",
        overtitle = gettextf("%s%% CI for Proportion", 100 * options$ciLevel))
      binomialTable$addColumnInfo(name = "upperCI", title = gettext("Upper"), type = "number", format = "sf:4",
        overtitle = gettextf("%s%% CI for Proportion", 100 * options$ciLevel))
    }
  ```

</details></p>

Another setting you may consider tweaking is whether JASP should display all columns it receives data for, or only the columns which were specified through `$addColumnInfo()`. This can be useful as results function are often blown up by complicated, nested if-statements in order to compute only the necessary statistics. By using `$showSpecifiedColumnsOnly`, we can avoid this complexity by computing the results for all statistics (even those that the user does not require). Note that the default behaviour is to show all columns for which data is received, unless `$showSpecifiedColumnsOnly` is set to `TRUE`.

<p><details>
	<summary>Code</summary>

  ```r
    binomialTable$showSpecifiedColumnsOnly <- TRUE
  ```

 </details></p>

In the example given above, the column description added through `$addColumnInfo()` with `name = "vovkSellke"` will only be included when the `vovkSellke` checkbox in the interface is checked. By setting `$showSpecifiedColumnsOnly` to `TRUE` it does not matter if we include the Vovk-Sellke statistic in our results anyway, as it won't be added to the table.

#### Step 5.1.5 - Expected Table Size
Optionally, we can tell JASP how many rows (and columns if you did not specify them with `$addColumnInfo()`) our table will have through `$setExpectedSize()`. In analyses that do not take a lot of time to run (_i.e._, their computations are quick) this is not really required. In this case, JASP will default to showing an empty table with a single row filled with dots until it receives your actual results. However, if your analysis is slow, it's recommended to create an empty table of the correct size and then fill this table row by row. The binomial test is quick, but we'll add it anyway:

<details>
	<summary>Code</summary>

  ```r
    if (ready)
      binomialTable$setExpectedSize(length(options$variables))
  ```

</details>

#### Step 5.1.6 - Footnotes
If we wish to display a message about the table output we can do so with a footnote. This message will be displayed below the table and may refer to the table as a whole, a column, an entire row or to a specific cell in specific. To add a footnote use `$addFootnote()` with the following arguments (\* denotes required arguments):
- `message`\*: string message we wish to display below the table
- `symbol`: a symbol (for example the unicode character `⁺`) that will be used to connect the footnote to a specific column, row or cell. JASP will automatically allocate symbols for you, so in general you should not use this argument, unless you have a good reason to choose a symbol yourself
- `colNames`: string (vector) with column name(s) the footnote will point to (if used in conjunction with `rowNames`, the footnote will point to the intersecting cell(s))
- `rowNames`: string (vector) with row name(s) the footnote will point to (if used in conjunction with `colNames`, the footnote will point to the intersecting cell(s))

<details>
	<summary>Code</summary>

  ```r
    note <- switch(options$alternative,
                   "twoSided" = gettextf("Proportions tested against value: %s.", options$testValueUnparsed),
                   "greater"  = gettextf("For all tests, the alternative hypothesis specifies that the proportion is greater than %s.", options$testValueUnparsed),
                   "less"     = gettextf("For all tests, the alternative hypothesis specifies that the proportion is less than %s.", options$testValueUnparsed)
    )
    binomialTable$addFootnote(note)
  ```

</details>

#### Step 5.1.7 - Adding the Table to the Output
The markup part of the table is complete and we can now give it to `jaspResults` (and if we're not ready to compute anything we're done all together). `jaspResults` will automatically send updates of partial results as it receives them. Consequently, the user sees the output grow as you move through the analysis and add tables and plots:

<details>
	<summary>Code</summary>

  ```r
    jaspResults[["binomialTable"]] <- binomialTable # This is the crucial step to output the table

    if (!ready)
      return() # If not ready, do nothing
  ```

</details>


#### Step 5.1.8 - Filling the table
If we are indeed ready, then it is time to fill the table with computed results. This will be the final thing our table function does and we can return after we fill the table. Note that in this example we compute the results in the "fill function" although this is not strictly necessary. You can also create a dedicated function to compute results. Having separate functions is especially useful when multiple output elements make use of the same computed results. For more information on how to approach this see [ADDENDUM II - Reusing Results for Multiple Output Elements](#addendum-ii---reusing-results-for-multiple-output-elements).

This is the complete function:

<p><details>
	<summary>Code</summary>

  ```r
  .binomTableMain <- function(jaspResults, dataset, options, ready) {
    binomialTable <- createJaspTable(title = gettext("Binomial Test"))

    binomialTable$dependOn(c("variables", "testValue", "alternative", "ci", "ciLevel", "vovkSellke"))

    binomialTable$addCitation("Clopper, C. J., & Pearson, E. S. (1934). The use of confidence or fiducial limits illustrated in the case of the binomial. Biometrika, 26(4), 404-413.")

    binomialTable$addColumnInfo(name = "variable",   title = gettext("Variable"),   type = "string", combine = TRUE)
    binomialTable$addColumnInfo(name = "level",      title = gettext("Level"),      type = "string")
    binomialTable$addColumnInfo(name = "counts",     title = gettext("Counts"),     type = "integer")
    binomialTable$addColumnInfo(name = "total",      title = gettext("Total"),      type = "integer")
    binomialTable$addColumnInfo(name = "proportion", title = gettext("Proportion"), type = "number")
    binomialTable$addColumnInfo(name = "p",          title = gettext("p"),          type = "pvalue")

    if (options$vovkSellke)
      binomialTable$addColumnInfo(name = "vovkSellke", title = gettext("VS-MPR"), type = "number", format = "sf:4")

    if (options$ci) {
      binomialTable$addColumnInfo(name = "lowerCI", title = gettext("Lower"), type = "number", format = "sf:4",
        overtitle = gettextf("%s%% CI for Proportion", 100 * options$ciLevel))
      binomialTable$addColumnInfo(name = "upperCI", title = gettext("Upper"), type = "number", format = "sf:4",
        overtitle = gettextf("%s%% CI for Proportion", 100 * options$ciLevel))
    }

    binomialTable$showSpecifiedColumnsOnly <- TRUE

    if (ready)
      binomialTable$setExpectedSize(length(options$variables))

    note <- switch(options$alternative,
                   "twoSided" = gettextf("Proportions tested against value: %s.", options$testValueUnparsed),
                   "greater"  = gettextf("For all tests, the alternative hypothesis specifies that the proportion is greater than %s.", options$testValueUnparsed),
                   "less"     = gettextf("For all tests, the alternative hypothesis specifies that the proportion is less than %s.", options$testValueUnparsed)
    )
    binomialTable$addFootnote(note)

    jaspResults[["binomialTable"]] <- binomialTable

    if (!ready)
      return()

    .binomFillTableMain(binomialTable, dataset, options)

    return()
  }
  ```

</details></p>

Oftentimes, we need to add one row for each dependent variable or for each predictor. Therefore, the results are often added in for loops. In the example provided below, one row with results is added for each level of each dependent variable. It is important to note that we add these rows directly to the `binomialTable` we pass into the function and do not need to do anything further to `jaspResults`. The reason for this is that JASP tables are special objects that can use pass-by-reference mechanics. In this case `binomialTable` is passed by reference, which means that we are not just passing a copy of `binomialTable`, but an alias to the variable `binomialTable` from `.binomTableMain`. Consequently, any changes we make to `binomialTable` in `.binomFillTableMain` will be reflected by changes in `binomialTable` in `.binomTableMain`. And, as we added `binomialTable` to `jaspResults[["binomialTable"]]` earlier, all changes are automatically incorporated there, too. This means we do not need to return anything from the function and can simply exit with `NULL`.

<details>
	<summary>Code</summary>

  ```r
  .binomFillTableMain <- function(binomialTable, dataset, options) {

    alternative <- if (options$alternative == "twoSided") "two.sided" else options$alternative

    for (variable in options$variables) {
      data <- na.omit(dataset[[variable]])

      for (level in levels(data)) {
        counts <- sum(data == level)
        test   <- stats::binom.test(x = counts, n = length(data), p = options$testValue,
                                    alternative = alternative, conf.level = options$ciLevel)

        binomialTable$addRows(list(variable   = variable,
                                   level      = level,
                                   counts     = counts,
                                   total      = length(data),
                                   proportion = counts / length(data),
                                   p          = test$p.value,
                                   vovkSellke = VovkSellkeMPR(test$p.value),
                                   lowerCI    = test$conf.int[1],
                                   upperCI    = test$conf.int[2]))
      }
    }

    return()
  }
  ```

</details>

Note that `$addRows()` also takes a second argument: `rowNames`, you can use this when you want to add a footnote for a specific row. If you would like to enter all data rows in one go then you can use `setData()`, this function accepts vectors, lists, matrices and data.frames.


#### Step 5.1.9 - Reporting Errors
It's entirely possible that an analysis still crashes even after our error checking in [Step 4 - Checking for Errors](#step-4---checking-for-errors). There are two things we can about this. One, nothing at all. If the analysis crashes it will crash hard and message 'the analysis terminated unexpectedly' will be shown. This would be the situation in step 5.1.8. On the other hand, we could also try to still compute other results if possible (_i.e._, there might be a different part of the analysis which could still be computed) and then exit the analysis normally. To accomplish the second situation you will have to use R's `try()` and combine it with JASP's `$setError()`. In `.binomFillTableMain()`, the call to `stats::binom.test()` then becomes:

<details>
	<summary>Code</summary>

  ```r
        test <- try(stats::binom.test(x = counts, n = length(data), p = options$testValue,
                                      alternative = alternative, conf.level = options$ciLevel))

        if (inherits(test, "try-error")) {
          errorMessage <- as.character(test)
          binomialTable$setError(errorMessage)
          return()
        }
  ```

</details>

#### Step 5.1.10 - Multiple Tables
You might wish to add more tables to your analysis in which case you can simply repeat the steps above. Of course, it is possible that you have multiple tables that all need the same computed results and you do not wish to compute these again, this situation is described in [ADDENDUM II - Reusing Results for Multiple Output Elements](#addendum-ii---reusing-results-for-multiple-output-elements). Similarly, you might wish to visually group multiple output elements together, the steps needed to accomplish this are described in [ADDENDUM I - Grouping Multiple Output Elements Together](#addendum-i---grouping-multiple-output-elements-together).

### Step 5.2 - Plots
We have one table so far, let's create a plot, too. This will be the final output from our analysis, so we can return once we've created it.

<p><details>
	<summary>Code</summary>

  ```r
  BinomialTest <- function(jaspResults, dataset, options) {

    ready <- (length(options$variables) > 0)

    options <- .parseAndStoreFormulaOptions(jaspResults, options, "testValue")

    if (ready)
      .binomCheckErrors(dataset, options)

    if (is.null(jaspResults[["binomialTable"]]))
      .binomTableMain(jaspResults, dataset, options, ready)

    if (options$descriptivesPlot && is.null(jaspResults[["binomialPlot"]]))
      .binomPlotDescriptives(jaspResults, dataset, options, ready)

    return()
  }
  ```

</details></p>

The origin of the name `"binomialPlot"` will become apparent in [Step 5.2.4 - Adding the Plot to the Output](#step-524---adding-the-plot-to-the-output). As for the table, the code blocks of the next steps only show the lines that each step adds; [Step 5.2.5 - Filling the Plot](#step-525---filling-the-plot) shows the complete function.

#### Step 5.2.1 - Creating a JASP Plot
A JASP plot requires fairly little markup. All we have to do at the start is create a JASP plot object with a title, a width and height (in pixels):

<details>
	<summary>Code</summary>

  ```r
  .binomPlotDescriptives <- function(jaspResults, dataset, options, ready) {
    binomialPlot <- createJaspPlot(title = gettext("Descriptives"),  width = 480, height = 320)

    # the next steps continue here
  }
  ```

</details>

#### Step 5.2.2 - Dependencies
Now we need to specify the analysis options on which the plot depends. If the value of any of these options changes, the plot will be removed from the output and needs to be newly computed. However, if none of these options changes the next time the analysis is called, the plot can be reused:

<details>
	<summary>Code</summary>

  ```r
    binomialPlot$dependOn(c("variables", "testValue", "descriptivesPlot"))
  ```

</details>

#### Step 5.2.3 - Citations
Many analyses in JASP are based on the work of others and it is important we give them credit. To add citations to a JASP plot you can use `$addCitation()`, just as for a table.

<details>
	<summary>Code</summary>

  ```r
    binomialPlot$addCitation("Clopper, C. J., & Pearson, E. S. (1934). The use of confidence or fiducial limits illustrated in the case of the binomial. Biometrika, 26(4), 404-413.")
  ```

</details>

#### Step 5.2.4 - Adding the Plot to the Output
We can now give it to `jaspResults` (and if we're not ready to compute anything we're done all together). When JASP receives a JASP plot object without an actual plot (_i.e._, ggplot) it will automatically show an empty plot of the correct size in the output.

<details>
	<summary>Code</summary>

  ```r
    jaspResults[["binomialPlot"]] <- binomialPlot

    if (!ready)
      return()
  ```

</details>

#### Step 5.2.5 - Filling the Plot
If we are indeed ready, then it is time to create a ggplot object. This will be the final thing our plot function does and we can return after we created the plot. This is the complete function:

<p><details>
	<summary>Code</summary>

  ```r
  .binomPlotDescriptives <- function(jaspResults, dataset, options, ready) {
    binomialPlot <- createJaspPlot(title = gettext("Descriptives"),  width = 480, height = 320)

    binomialPlot$dependOn(c("variables", "testValue", "descriptivesPlot"))

    binomialPlot$addCitation("Clopper, C. J., & Pearson, E. S. (1934). The use of confidence or fiducial limits illustrated in the case of the binomial. Biometrika, 26(4), 404-413.")

    jaspResults[["binomialPlot"]] <- binomialPlot

    if (!ready)
      return()

    .binomFillPlotDescriptives(binomialPlot, dataset, options)

    return()
  }
  ```

</details></p>

Just like we did with the table earlier, we can use the pass-by-reference mechanics of `binomialPlot` to avoid having to return anything from our plotting function. Instead we just set the `plotObject` property of `binomialPlot` to a ggplot object. Use ggplot2 (directly or through [jaspGraphs](https://github.com/jasp-stats/jaspGraphs)) for your plots: JASP accepts a few other kinds of plots, but plot editing only works for ggplot2 plots.

<details>
	<summary>Code</summary>

  ```r
  .binomFillPlotDescriptives <- function(binomialPlot, dataset, options) {

    plotData <- .binomPlotData(dataset, options)

    plot <- ggplot2::ggplot(plotData, ggplot2::aes(x = label, y = proportion)) +
      ggplot2::geom_point(size = 4) +
      ggplot2::labs(x = gettext("Level"), y = gettext("Proportion"))

    binomialPlot$plotObject <- plot

    return()
  }
  ```

</details>

The data for the plot come from a helper that computes the proportion of each level of each variable. The labels are used as tick labels, so they contain the decoded variable names (see [A note on column names](#a-note-on-column-names)):

<details>
	<summary>Code</summary>

  ```r
  .binomPlotData <- function(dataset, options) {

    plotData <- NULL
    for (variable in options$variables) {
      data     <- na.omit(dataset[[variable]])
      plotData <- rbind(plotData, data.frame(
        label      = paste(decodeColNames(variable), levels(data), sep = ": "),
        proportion = as.numeric(table(data)) / length(data)
      ))
    }

    return(plotData)
  }
  ```

</details>

#### Step 5.2.6 - Reporting Errors
It's entirely possible that an analysis still crashes even after our error checking in [Step 4 - Checking for Errors](#step-4---checking-for-errors). There are two things we can about this. One, nothing at all. If the analysis crashes it will crash hard and 'the analysis terminated unexpectedly' will be shown. This would be the situation in step 5.2.5. On the other hand, we could also still try to compute other results if possible (i.e., there might be a different part of the analysis which could still be computed) and then exit the analysis normally. To accomplish the second situation you will have to use R's `try()` and combine it with JASP's `$setError()`.

<details>
	<summary>Code</summary>

  ```r
  .binomFillPlotDescriptives <- function(binomialPlot, dataset, options) {

    plotData <- try(.binomPlotData(dataset, options))

    if (inherits(plotData, "try-error")) {
      errorMessage <- as.character(plotData)
      binomialPlot$setError(errorMessage)
      return()
    }

    plot <- ggplot2::ggplot(plotData, ggplot2::aes(x = label, y = proportion)) +
      ggplot2::geom_point(size = 4) +
      ggplot2::labs(x = gettext("Level"), y = gettext("Proportion"))

    binomialPlot$plotObject <- plot

    return()
  }
  ```

</details>

#### Step 5.2.7 - Multiple Plots
You might wish to add more plots to your analysis in which case you can simply repeat the steps above. Of course, it is possible that you have multiple plots that all need the same computed results and you do not wish to compute these again, this situation is described in [ADDENDUM II - Reusing Results for Multiple Output Elements](#addendum-ii---reusing-results-for-multiple-output-elements). Similarly, you might wish to visually group multiple output elements together, the steps needed to accomplish this are described in [ADDENDUM I - Grouping Multiple Output Elements Together](#addendum-i---grouping-multiple-output-elements-together).

### Step 5.3 - Text
You might want to display some output in the form of a text block, without attaching it to a table or a plot. All you need to do is create a JASP HTML object with the text you want to display, and define its dependencies similar to the way we defined them for tables and plots.

#### Step 5.3.1 - Displaying Text in JASP
A JASP HTML element is fairly simple. You just need to provide it the formatted text that you want to display.

<details>
	<summary>Code</summary>

  ```r
  binomTextDescriptives <- createJaspHtml(text = gettextf("The variable %s has more than %d unique values and is omitted.", variable, 2))
  ```

</details>

#### Step 5.3.2 - Dependencies
The dependencies for text can be defined the same way as we did for tables and plots. You specify the options on which the text output depends. If the value of any of these options changes, the text is generated again, and if none of the options changes, the same text can be reused.

<details>
	<summary>Code</summary>

  ```r
  binomTextDescriptives <- createJaspHtml(text = gettextf("The variable %1$s has more than %2$d unique values and is omitted.", variable, 2))
  binomTextDescriptives$dependOn(c("variable", "distribution"))
  ```

</details>

#### Step 5.3.3 - Adding the Text to the Output
We can now give the text to `jaspResults` to display.

<details>
	<summary>Code</summary>

  ```r
  jaspResults[["binomTextDescriptives"]] <- binomTextDescriptives
  ```

</details>

#### Step 5.3.4 - Formatting the Text
Text in JASP can be formatted using [HTML tags](https://www.w3schools.com/html/html_formatting.asp) to highlight certain parts. The following code shows an example. Here, the text enclosed between \<b\> and \<\/b\> will be **bold**, and the text between \<i\> and \<\/i\> will be <i>italicized</i>.

<p><details>
	<summary>Code</summary>

  ```r
  binomTextDescriptives <- createJaspHtml(text = gettextf("The variable <b>%1$s</b> has more than <i>%2$d</i> unique values and is omitted.", variable, 2))
  ```

</details></p>

#### Step 5.3.5 - Multiple Texts
To add more text blocks to your analysis, you can simply repeat the steps above. If you need to reuse certain results to avoid regeneration of some text output, you can look at [ADDENDUM II - Reusing Results for Multiple Output Elements](#addendum-ii---reusing-results-for-multiple-output-elements). Similarly, the steps needed to visually group multiple output elements together are described in [ADDENDUM I - Grouping Multiple Output Elements Together](#addendum-i---grouping-multiple-output-elements-together).


ADDENDUM I - Grouping Multiple Output Elements Together
------------------------------------------------------

It is possible to create visually and functionally distinct groupings in your analysis. An example of a visual grouping can be seen in the following image, where "Descriptives Plots" and "facGender" are both groupings:

![Image Visual Grouping](/Docs/development/img/r-guide/example_visual_grouping.png)

What we mean by functional grouping is a set of tables and plots that all rely on the same dependencies and/or computed results. You may not wish to create a visual grouping, but you might still want to make use of the shared properties of the different output elements. Whether you wish to create a visual and/or functional grouping does not matter terribly much, they both make use of the same mechanic: JASP containers. For all intents and purposes a container can be thought of as a normal list in R, you can add objects to it and then retrieve them again at a later point.

### Creating a JASP Container
It's simple to create a container through `createJaspContainer()`:

<p><details>
	<summary>Code</summary>

  ```r
  modelContainer <- createJaspContainer(title = gettext("Some Title"))
  jaspResults[["modelContainer"]] <- modelContainer
  ```

</details></p>

Note that when we omit the title argument we do not get a visually distinct grouping in our output, but instead only make a functional grouping.

We can nest as many containers as we want:

<details>
	<summary>Code</summary>

  ```r
  modelContainer <- createJaspContainer(title = gettext("Some Title"))
  deeperModelContainer <- createJaspContainer(title = gettext("Some Title Too"))
  jaspResults[["modelContainer"]] <- modelContainer

  modelContainer[["deeperModelContainer"]] <- deeperModelContainer
  ```

</details>

### Using a Container
It's fairly straightforward to make use of a container as it doesn't change the way we insert a table or a plot.

<details>
	<summary>Code</summary>

  ```r
  mixedContainer <- createJaspContainer(title = gettext("Collection of a Table and a Plot"))
  jaspResults[["mixedContainer"]] <- mixedContainer

  plot <- createJaspPlot(title = gettext("Plot"),  width = 320, height = 320)
  table <- createJaspTable(title = gettext("Table"))

  mixedContainer[["plot"]] <- plot
  # or
  jaspResults[["mixedContainer"]][["table"]] <- table
  ```

</details>

### Dependencies
The neat thing about a container is that the dependencies we set on it are implicitly added to its contents. So instead of setting the same dependencies on all the tables and plots in the container, we only have to add them once on the container itself. And so when a relevant option changes, the container (and all its contents) is removed.

<p><details>
	<summary>Code</summary>

  ```r
  mixedContainer <- createJaspContainer(title = gettext("Collection of a Table and a Plot"))
  mixedContainer$dependOn(c("opt1", "opt2", "opt3"))
  jaspResults[["mixedContainer"]] <- mixedContainer

  plot <- createJaspPlot(title = gettext("Plot"),  width = 320, height = 320)
  table <- createJaspTable(title = gettext("Table"))

  mixedContainer[["plot"]] <- plot
  mixedContainer[["table"]] <- table
  ```

</details></p>

Of course we can still also set dependencies on the tables and plots in the container:

<p><details>
	<summary>Code</summary>

  ```r
  mixedContainer <- createJaspContainer(title = gettext("Collection of a Table and a Plot"))
  mixedContainer$dependOn(c("opt1", "opt2", "opt3"))
  jaspResults[["mixedContainer"]] <- mixedContainer

  plot <- createJaspPlot(title = gettext("Plot"),  width = 320, height = 320)
  plot$dependOn("opt4")
  table <- createJaspTable(title = gettext("Table"))
  table$dependOn("opt5")

  mixedContainer[["plot"]] <- plot
  mixedContainer[["table"]] <- table
  ```

</details></p>

In the above example, if the value changes of `"opt1"`, `"opt2"` or `"opt3"` then the container is discarded and as a result so are both the table and plot. However, if only `"opt4"` changes in value, then both the container and the table can be reused.

#### Value Remains in Option
We can go one step further still. We can tell JASP to look at the actual values of an option. To exemplify what we mean, suppose we have code that generates descriptive plots for all the variables a user assigns to `independentVariables`. The user decides to add four variables to `independentVariables` and they get plotted. Now, if the user decides to remove one of the variables, objectively `independentVariables` changes in value and, if specified through the first argument in `$dependOn()`, it should be discarded. This would be quite wasteful, as all plots were already generated; we only need to remove the plot of the variable that the user removed. To accomplish this, we can tell JASP that an output element must be kept while a specific value of an option remains in the option. For example, we would like to keep the descriptives plot for `variable1` as long as `variable1` is assigned to `independentVariables`. We can may do this through the argument `optionContainsValue` in `$dependOn()`. This argument takes a named list that may contain multiple `option`=`value` pairs:

<details>
	<summary>Code</summary>

  ```r
  # only create the container if it does not exist yet, otherwise its plots are thrown away
  if (is.null(jaspResults[["descriptivePlotContainer"]])) {
    descriptivePlotContainer <- createJaspContainer(title = gettext("Descriptive Plots"))
    descriptivePlotContainer$dependOn(c("ci", "descriptivesPlot"))
    jaspResults[["descriptivePlotContainer"]] <- descriptivePlotContainer
  }
  descriptivePlotContainer <- jaspResults[["descriptivePlotContainer"]]

  # create empty plots in the output
  for (variable in options$independentVariables) {
    # check if the plot for this variable was already created previously
    if (!is.null(descriptivePlotContainer[[variable]]))
      next
    plot <- createJaspPlot(title = variable,  width = 480, height = 320)
    plot$dependOn(optionContainsValue=list(independentVariables=variable))
    descriptivePlotContainer[[variable]] <- plot
  }

  # now we can start adding actual plot objects given that they do not yet exist
  ```

</details>

### Propagating Errors Through a Container
Suppose we are in the process of adding multiple output elements to a container, but encounter an error early on. We know that the remaining tables and plots cannot be filled with results, but they must be told as much. We could create an error object and pass this along between the functions, but this is a little cumbersome. Instead, we can set the error on the container and then all the contents of this container will receive an error status automatically. All we have to do at that point is check if our container's `$getError()` returns `TRUE` and if so only display empty tables and plots. The error message will automatically be shown on top of the first output element of the container.

<details>
	<summary>Code</summary>

  ```r
  mixedContainer <- createJaspContainer(title = gettext("Collection of a Table and a Plot"))
  jaspResults[["mixedContainer"]] <- mixedContainer

  mixedContainer$setError(gettext("This is an error message"))

  plot <- createJaspPlot(title = gettext("Plot"),  width = 320, height = 320)
  table <- createJaspTable(title = gettext("Table"))

  mixedContainer[["plot"]] <- plot
  mixedContainer[["table"]] <- table

  if (mixedContainer$getError())
    return()

  .fillInPlot(plot)
  .fillInTable(table)
  ```

</details>


ADDENDUM II - Reusing Results for Multiple Output Elements
---------------------------------------------------------
There are multiple approaches to the way you can write an analysis (e.g., computing statistics in a different function than where they are used to fill a table/plot). This really does not matter and comes down to preference. However, in some situations it's much better to implement your analysis in a certain way. In this section we will cover one of those situations: computing results once and then using those results for multiple tables and plots. To exemplify this situation we will use code snippets from the Binomial Test we created above. Recall that in [Step 5.1.8 - Filling the table](#step-518---filling-the-table) we showed how you may calculate results and then add these results as rows of a JASP table. Our first action will be to split computing statistics from filling the table -- computing results should happen in its own dedicated function.

<p><details>
	<summary>Code</summary>

  ```r
  .binomComputeResults <- function(dataset, options) {

    alternative <- if (options$alternative == "twoSided") "two.sided" else options$alternative

    results <- list()
    for (variable in options$variables) {
      data <- na.omit(dataset[[variable]])

      for (level in levels(data)) {
        counts <- sum(data == level)
        test   <- stats::binom.test(x = counts, n = length(data), p = options$testValue,
                                    alternative = alternative, conf.level = options$ciLevel)

        # one row of the table
        results[[variable]][[level]] <- list(variable   = variable,
                                             level      = level,
                                             counts     = counts,
                                             total      = length(data),
                                             proportion = counts / length(data),
                                             p          = test$p.value,
                                             vovkSellke = VovkSellkeMPR(test$p.value),
                                             lowerCI    = test$conf.int[1],
                                             upperCI    = test$conf.int[2])
      }
    }

    return(results)
  }
  ```

</details></p>

However, this approach poses two problems, (1) there is no way to store these results and avoid performing the computations every time our analysis is run. And (2) we have no efficient way to pass the results object around between the functions that use the results to fill tables and plots.

### Creating a JASP State
In a JASP state we may store any R object and all the stored R objects will be available during subsequent runs of the analysis, given that the dependencies have not changed. They are hidden from the user and only available to the analysis. Creating a JASP state is much like creating a JASP container. We'll now give `.binomComputeResults()` a `jaspResults` argument and create the state at its start:

<details>
	<summary>Code</summary>

  ```r
  .binomComputeResults <- function(jaspResults, dataset, options) {

    binomResults <- createJaspState()
    jaspResults[["binomResults"]] <- binomResults

    # the next steps continue here
  }
  ```

</details>

### Dependencies
Now we need to specify the analysis options on which the state object will depend. If the value of any of these options changes, the state object will be removed and needs to be newly computed. However, if none of these options changes the next time the analysis is called, the state object can be reused:

<details>
	<summary>Code</summary>

  ```r
    binomResults$dependOn(c("variables", "testValue", "alternative", "ciLevel"))
  ```

</details>

### Computing Results
Next come the computations, which are the same as in the first version of `.binomComputeResults()` above; the complete function is shown in the next section.

### Storing Results in the State
We computed our results and are ready to use them to fill any table and plot that requires them. But first we must store them in the JASP state `$object` so we may fetch them at any point during this analysis or a subsequent run.

<details>
	<summary>Code</summary>

  ```r
  .binomComputeResults <- function(jaspResults, dataset, options) {

    binomResults <- createJaspState()
    jaspResults[["binomResults"]] <- binomResults
    binomResults$dependOn(c("variables", "testValue", "alternative", "ciLevel"))

    alternative <- if (options$alternative == "twoSided") "two.sided" else options$alternative

    results <- list()
    for (variable in options$variables) {
      data <- na.omit(dataset[[variable]])

      for (level in levels(data)) {
        counts <- sum(data == level)
        test   <- stats::binom.test(x = counts, n = length(data), p = options$testValue,
                                    alternative = alternative, conf.level = options$ciLevel)

        results[[variable]][[level]] <- list(variable   = variable,
                                             level      = level,
                                             counts     = counts,
                                             total      = length(data),
                                             proportion = counts / length(data),
                                             p          = test$p.value,
                                             vovkSellke = VovkSellkeMPR(test$p.value),
                                             lowerCI    = test$conf.int[1],
                                             upperCI    = test$conf.int[2])
      }
    }

    binomResults$object <- results

    return()
  }
  ```

</details>

### Retrieving the State Object
At this point we have the functionality to compute the binomial results whenever we need them, in whichever table or plot. Furthermore, the results may be retrieved directly from `jaspResults` without us having to pass it around. To exemplify how you could approach the retrieval process of these results, we'll rewrite [Step 5.1.8 - Filling the table](#step-518---filling-the-table) to make use of `.binomComputeResults()`. Only the end of `.binomTableMain()` changes:

<p><details>
	<summary>Code</summary>

  ```r
  .binomTableMain <- function(jaspResults, dataset, options, ready) {
    binomialTable <- createJaspTable(title = gettext("Binomial Test"))

    # ... dependencies, citation, columns, expected size and footnote as in Step 5.1.8

    jaspResults[["binomialTable"]] <- binomialTable

    if (!ready)
      return()

    if (is.null(jaspResults[["binomResults"]]))
      .binomComputeResults(jaspResults, dataset, options)

    binomResults <- jaspResults[["binomResults"]]$object

    .binomFillTableMain(binomialTable, binomResults)

    return()
  }
  ```

</details></p>

And now `.binomFillTableMain()` takes the `binomResults` argument instead of `dataset` and `options`; each element of `binomResults` already is a complete row:

<details>
	<summary>Code</summary>

  ```r
  .binomFillTableMain <- function(binomialTable, binomResults) {

    for (variable in names(binomResults))
      for (row in binomResults[[variable]])
        binomialTable$addRows(row)

    return()
  }
  ```

</details>

ADDENDUM III - Images
---------------------------------------------------------
It is possible to ship images in your R-package (in inst/), these can be either png or svg.
They can then be used as desired in `<img>`'s in  `jaspHtml` to clarify things like introductory texts.
An example would be:

```r
createJaspHtml(title = "an image", text = '<img src="img:jaspLearnBayes/icons/person.png" width="500">')
```

As you might or might not have noticed, it doesnt say "file://" but "img:", this is important because JASP has to understand the path.
The first element of the path must always be the name of the module that shipped the image, in this case `jaspLearnBayes`.
JASP then replaces that part with the actual directory on the users computer.
The end result is an image in the results, enjoy!

ADDENDUM IV - Math
---------------------------------------------------------
Math expressions will clearly show the analysis method or pretty displaying in the output. If you want them showing in output just add your [TeX](https://en.wikipedia.org/wiki/TeX)/[LaTex](https://www.latex-project.org/help/) code with the built-in `jaspBase::mathExpression()` function.
- Escape the backslash character for TeX/LaTeX code
```r
jaspBase::mathExpression("\\alpha ^ \\beta")
```
- Use the raw character constant without too many escape
```r
jaspBase::mathExpression(r"{\alpha ^ \beta}")
```
So we will get math expressions showing like this $\alpha^\beta$ inline.
- If you need to render a block math expression, just set `inline=FALSE`:
```r
jaspBase::mathExpression(r"{ \bar{x} = \frac{\sum_i^n x_i}{n} }", inline = FALSE)
```
then we will get math expression as
$$\bar{x} = \frac{\sum_i^n x_i}{n}$$
showing for display mode.

ADDENDUM V - Wrappers and R Syntax
---------------------------------------------------------
A module can make its analyses callable from R (for example with the syntax that JASP shows when you click the R icon of an analysis, see the [jaspSyntax guide](jasp-syntax-guide.md)). To do so it sets `hasWrappers: true` on the `Description` in `inst/Description.qml`, or `hasWrapper: true` on a single `Analysis`. Then:

- every analysis needs a wrapper `<func>`, a function with an argument and its default for the options of the form. Generate the wrappers with `jaspSyntax::generateModuleWrappers(<path of the module>)`, which writes them to files `R/<func>Wrapper.R` (or `jaspSyntax::generateAnalysisWrapper()` for one analysis), and regenerate them whenever the options of a form change. Do not edit these files: they start with `This is a generated file. Don't change it!`. Give the options names that are valid R argument names (the generator does not check this fully); `data`, `datasets` and `version` get no argument. The `func` of an analysis must not itself end in `Internal`: no wrapper file is written for such a function. Check the generated wrapper. The *Generate Wrapper* button that JASP shows with the R syntax in developer mode only displays the text,
- JASP itself calls `<func>Internal`, so the main analysis function you write is called, for example, `BinomialTestInternal`,
- both functions have to be exported from the package; the wrappers do not contain `@export`, see [NAMESPACE in the unit test guide](r-unit-test-guide.md#namespace) for how to export them.

ADDENDUM VI - Analyses that Use Multiple Datasets
---------------------------------------------------------
An analysis can use columns from more than one dataset or filter when its form lets the user choose the dataset of a variables list, through the `dataSetSelectionOption` property of that list. JASP then always preloads the data, whatever `preloadData` says, and calls the analysis with `dataset = NULL` and an extra argument `datasets`:

```r
MyAnalysis <- function(jaspResults, dataset, options, datasets) {
  # datasets is a named list of data.frames, one per filter
}
```

The names of `datasets` are filter ids, the value that the dataset selection option holds, and the attribute `"dataSetNames"` gives the dataset title of each entry. When the analysis has data, `datasets` also contains the analysis' own filter (named in the attribute `"primarySliceKey"`), even when no option refers to it, so look up the entries your options select instead of looping over all of them. The variable names in `options` are encoded for the dataset they come from, so you index a column with `datasets[[key]][[options$variables[1]]]`. `readDataSetByVariableTypes()` and the other functions that read "the" dataset stop with an error in such an analysis. The comment "the datasets contract" in `R/common.R` of [jaspBase](https://github.com/jasp-stats/jaspBase) describes all of it.

ADDENDUM VII - Progress Bar
---------------------------------------------------------
For an analysis that takes a while, show a progress bar: call `startProgressbar(expectedTicks, label)` with the number of steps and a short label (longer than 80 characters gets cut off), and `progressbarTick()` after each step.

```r
startProgressbar(length(options$variables), gettext("Computing the binomial tests"))
for (variable in options$variables) {
  # compute the results for this variable
  progressbarTick()
}
```

Testing Your Analysis
---------------------------------------------------------
Every analysis should have unit tests, which you write and run with jaspTools; see the [R unit test guide](r-unit-test-guide.md).
