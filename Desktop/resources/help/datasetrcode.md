How to use the dataset R code
=============================

With the "R code" dataset type you define the whole dataset with a piece of R code, exactly like a computed column, but for all rows and columns at once. The code must return a `data.frame`: its columns become the dataset's columns and its rows the dataset's rows.

To refer to a column of the input data (the dataset as it is loaded, through the selected input filter), simply enter its name. JASP makes sure it refers to the correct data. If you want the data transformed to a specific type you can append the wanted type, so a column named `chestnut` can be converted as `chestnut.scale`, `chestnut.ordinal` or `chestnut.nominal`. The original column in the dataset keeps its own type; only the data entering your code is transformed.

To use a column of another dataset (or another filter), click "Insert reference" and pick it: the reference is inserted as `Dataset.Column` for another dataset's default filter, as `Filter.Column` when the filter name is unique across all datasets, or as `Dataset.Filter.Column` otherwise (append the wanted type, e.g. `.scale`, to transform it). The run makes sure that slice is loaded.

Some examples, which of course only work if your data contains those columns:

*   **New dataset with two derived columns**

	data.frame(doubled = contNormal * 2, label = facGender)

*   **Filtering rows and renaming on the way**

	data.frame(V1 = V1, score = contNormal)[contNormal > 0, ]

*   **Combining columns from another dataset**

	data.frame(key = V1, extra = Second.contExpon)

The code is only applied when you click "Apply dataset". Until then you can freely edit and preview it. The note below the editor warns about references that cannot be resolved as you type; the run itself fails loudly (with the engine's error message in the same spot) when something cannot be resolved there.
