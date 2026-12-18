How to use Long-to-wide
=======================

"Long to wide" reshapes a dataset from long form to wide form: rows that belong together (identified by the id columns) are combined into a single wide row, and the levels of the condition columns become separate columns.

*   **Id columns**: identify which long rows belong to the same case. One wide row is produced per unique combination of their values, and they are kept as they are.
*   **Condition columns**: a nominal or ordinal column whose levels indicate the measurement occasion (e.g. "pre"/"post"). Each level becomes its own wide column. Multiple condition columns are combined (their level values pasted together with "_").
*   **Measure columns**: the value columns that get spread over the conditions.

Example: with id column `patient`, condition column `time` (levels "pre"/"post") and measure column `bloodpressure`, the result has one row per patient with the columns `patient`, `bloodpressure.pre` and `bloodpressure.post`.

The preview under the lists shows the generated wide column names (measure name, a dot, and the condition level combination). Each generated name can be overridden by typing a custom name in the field next to it. The preview needs the condition columns to have levels; for columns without labels it bows out with a warning - the conversion itself always runs on the data's values.

As everywhere in JASP, clicking a column's type icon opens a menu with all column types (scale, ordinal, nominal, date, datetime, currency): picking one transforms the data entering the reshape to the requested type on demand, while the source column keeps its own type. Types the column cannot serve (the numeric-like ones on a text column) are greyed out.
