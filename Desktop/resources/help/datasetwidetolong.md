How to use Wide-to-long
=======================

"Wide to long" reshapes a dataset from wide form to long form: columns that belong together (the repeated measurements of one variable) are stacked into a single value column, one row per measurement occasion.

*   **Id columns**: identify each case; they are repeated on every stacked row.
*   **Measure groups**: each group is one set of wide columns that belong together and becomes one value column in the result. Use "Add measure group" for more than one. The value column's name and the levels are derived from the group's column names: the longest common prefix becomes the value name and the remainders become the levels (e.g. `RT_pre`/`RT_post` gives value column `RT` with levels `pre`/`post`). All groups must span the same levels - one column per measurement occasion - otherwise the pane warns and blocks the apply.
*   **Levels column name**: the name of the new column that holds the levels (the measurement occasions).

Example: with id column `patient` and one measure group `RT_pre`/`RT_post`, the result has one row per patient per occasion, with the columns `patient`, a levels column (named in the field below) containing "pre"/"post", and the value column `RT`.

As everywhere in JASP, clicking a column's type icon opens a menu with all column types (scale, ordinal, nominal, date, datetime, currency): picking one transforms the data entering the reshape to the requested type on demand, while the source column keeps its own type. Types the column cannot serve (the numeric-like ones on a text column) are greyed out.
