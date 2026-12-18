How to use Merge datasets
=======================

"Merge datasets" combines several loaded datasets column-wise into one: rows are matched by shared key columns, and every input contributes the columns you include from it.

*   **Inputs**: a merge starts with two inputs, already filled in with the loaded datasets (the merged dataset itself is never offered); "Add input dataset" adds more. The first input is the anchor: its rows (and the chosen "Keep rows" behavior) determine the result's rows. Every further input has a "Keep rows" dropdown: only matching rows (inner), all rows of the first dataset (left), all rows of this dataset (right), or all rows of both (full).
*   **Key columns**: the shared identifiers that match the inputs' rows to each other. They are matched positionally: the first key column of every input is matched against the first key column of the first input, and so on - so every input needs the same number of key columns. Key columns can have different names in different datasets. When the inputs share an id-like column (such as `id` or `participantId`), it is selected as the key for you; the other inputs also follow the first input's key choice when they have a column with the same name.
*   **Columns to include**: which of each input's columns end up in the result, besides the key columns. All columns are included by default; uncheck the ones you do not need.

Example: dataset A has `patient` and `bloodpressure`, dataset B has `pid` and `medication`; merge them with A's key `patient` and B's key `pid` to get one dataset with `patient`, `bloodpressure` and `medication`.

As everywhere in JASP, clicking a column's type icon opens a menu with all column types (scale, ordinal, nominal, date, datetime, currency): picking one transforms the data entering the merge to the requested type on demand, while the source column keeps its own type. Types the column cannot serve (the numeric-like ones on a text column) are greyed out.
