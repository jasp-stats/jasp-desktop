How to use the dataset constructor
=======================

The "Constructor" dataset type builds your dataset with drag &amp; drop nodes, the same way the computed column and filter constructors work - but the result is a whole dataset: the constructor generates the R code (a `data.frame`) that defines the dataset's rows and columns.

The palette on the left shows the columns of the input data (the dataset as loaded, through the selected input filter). Drag a column into the constructor to use its values; drag functions from the function palette to transform or combine them. Each column's type icon shows its type, and clicking the icon on a placed column opens a menu with all column types (scale, ordinal, nominal, date, datetime, currency): pick one and the data entering the constructor is transformed to the requested type on demand, while the original column in the dataset keeps its own type. Types the slot does not accept (and the numeric-like ones on a text column) are greyed out.

To use a column of another dataset or filter, use the outward-reference picker (the palette's catalog section): those columns are inserted as qualified references and the run loads that slice for you.

The read-only R code display under the constructor shows exactly what will run. Clicking "Apply dataset" applies the constructed dataset; until then nothing changes. The constructor's own undo/redo applies to the node edits, just like in the other constructors.
