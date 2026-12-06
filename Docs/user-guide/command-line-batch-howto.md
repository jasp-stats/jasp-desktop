# Running a JASP file against several data files from the command line

JASP can take an existing `.jasp` file, swap its data for another data file, wait for every
analysis to finish, and write the results out again. Point it at a list of data files (or whole
folders) and it does that once per file, which makes it useful for a monthly report, a set of
measurements that arrives per subject, or any other situation where the analyses stay the same and
only the data changes.

Running a `.jasp` file against data files is part of **JASP Enterprise**. A build without
Enterprise refuses data files after the `.jasp` file and does not recognize the options marked
*Enterprise only* in the table below. (In the source code this is the `PRO` build option, checked
through `AppInfo::proMode()`.)

In JASP Enterprise you can also put such a run together inside JASP itself, under *File* >
*Sync Data* > *Batch*. That page has the options below that are about which files to use, and shows the commandline it is going
to run, so it doubles as a way to write the line you want to use here.

## The short version

```
JASP <jasp file> [<data file> ...] [options]
```

Take `weights.jasp`, run it against three data files and drop an HTML report next to each of them:

```
JASP weights.jasp january.csv february.csv march.csv
```

Same thing for every data file in a folder (and its subfolders), as PDF, collected in one place:

```
JASP weights.jasp --inputDataDir ./measurements --outputDir ./reports --exportType=Pdf
```

`--inputDataDir` can be used more than once, and together with data files named one by one:

```
JASP weights.jasp extra.csv --inputDataDir ./2025 --inputDataDir ./2026
```

## What actually happens

For each data file JASP:

1. loads the `.jasp` file, so every run starts from the same analyses and options;
2. synchronizes the data with the data file, the way the *Synchronisation* button does inside JASP;
3. waits until all analyses have finished refreshing on the new data;
4. exports the results, unless you asked it not to;
5. closes, unless you asked it to stay open.

**Every data file gets its own JASP process.** JASP starts a fresh copy of itself per data file, so
one file cannot influence the next: each one starts from the `.jasp` file again. The only exception
is a single data file named on the command line without any `--inputDataDir`, which is
handled in the JASP you started.

Those processes are started one after the other, each one waited for before the next begins — except
with `--keepJASPOpen`, where none of them ever finishes on its own. There they are all started at
once and left to you, so a folder of twenty data files leaves you with twenty JASPs running side by
side. Waiting is also the only reason the exit code can say anything about a data file, so with
`--keepJASPOpen` a failure means "could not be started" and nothing more.

## Options

| Option | Enterprise only | What it does |
| --- | --- | --- |
| `--inputDataDir <folder>` | yes | Use every data file in this folder *and its subfolders* instead of naming them one by one. Give it more than once to use several folders. |
| `--outputDir <folder>` | yes | Write all results here. Without it, each result lands next to its own data file. The folder must already exist. |
| `--exportType=Html/Pdf/Jasp/No` | yes | Default is Html. If `No` is used, only synchronize and refresh is done: can be useful to check that a set of data files runs through without errors. |
| `--keepMissingColsWhenSyncing` | yes | Keep columns that the new data file does not have, instead of removing them. See below. |
| `--keepJASPOpen` | yes | Leave JASP open at the end instead of closing it. With several data files that means a JASP per data file, all open at once. |
| `--save` | no | Save the `.jasp` file after refreshing. Same as `--exportType=Jasp` |
| `--timeOut=<minutes>` | no | How long to wait for the analyses of one data file. Default is 10. |
| `--logToFile` | no | Write logging to a file, for when a run does something you did not expect. Not passed on to the JASPs started per data file, so it only works for a single data file named on the command line without `--inputDataDir`. |

`--save`, `--timeOut` and `--logToFile` are accepted by every build, because they also serve other
command-line uses such as `--unitTest`. A batch run itself still needs JASP Enterprise.

## Which files count as data files

Anything JASP can import: `.csv`, `.txt`, `.tsv`, `.sav`, `.zsav`, `.por`, `.xpt`, `.ods`, `.xls`,
`.xlsx`, `.dta`, `.sas7bdat`, `.sas7bcat`, `.rdata`, `.rds`, `.mwx` and `.mpx`.

`.jasp`, `.html` and `.pdf` files are not data files, so `--inputDataDir` skips them and you can
safely point it at a folder that also holds the results of an earlier run.

A data file is run only once, even when it is found more than once: named by itself as well as being
in a folder, or in a folder that is given together with one of its subfolders.

## Where the results end up

The result is named after the data file, in the folder given by `--outputDir`, or next to the data
file when that option is absent:

```
measurements/january.csv   ->   reports/january.html
```

One thing to watch: the name is taken up to the **first** dot, not the last. A data file called
`january.2026.csv` produces `january.html`, so a folder holding `january.2026.csv` and
`january.2027.csv` would have them overwrite each other. Give such files a name without extra dots,
or use `--outputDir` per run.

The folder a data file is in is not part of the name either, so `2025/january.csv` and
`2026/january.csv` both produce `reports/january.html` when they share an `--outputDir`, and the one
that runs last overwrites the other. Leave `--outputDir` out to write each result next to its own data file.

## Keeping columns that disappeared

By default, a column that the `.jasp` file uses but the new data file does not have is removed, and
the analyses using it will report that their variable is gone.

With `--keepMissingColsWhenSyncing` those columns are kept instead, so the
analyses keep their variables. The columns of the new data file
are added next to the ones already there rather than taking their place.

Because each data file gets its own JASP process, this starts fresh every time.

## Exit codes

For unattended batches, the exit code covers importing, refreshing analyses, and exporting.

| Code | Meaning |
| --- | --- |
| `0` | All data files completed without errors (warnings may still be reported). |
| `1` | At least one data file failed, or there was nothing to synchronize with. |

A data file counts as failed if its template or data could not be imported, an analysis reports
an error, an export fails, or the worker crashes or times out. Processing continues with the next
file. The deadline is `--timeOut` minutes, with ten seconds of grace before a stuck worker is killed.
`--exportType=No` still waits for the analyses and checks their results.

Workers run hidden and report JASP warning messages without opening dialogs. They use the supplied
data file and do not automatically reload the template's original linked data source.

For a folder or list of data files, standard output shows progress, then errors and warnings
grouped by input file, and a summary:

```
Batch summary: 4 data files; successes: 3; errors: 1; warnings: 2.
```

Successes and errors count data files; warnings count distinct JASP warning messages per file.
Raw runtime diagnostics on standard error (including Chromium messages) are shown separately,
excluded from the warning count, and do not by themselves make an analysis fail.
An HTML report containing an analysis error counts as a failed file.

With `--keepJASPOpen`, the exit code and launch summary cover starting the visible windows only;
their analyses are not monitored for completion.

## Examples

Check that a set of data files still runs, without producing reports:

```
JASP weights.jasp --inputDataDir ./measurements --exportType=No
```

Give slow analyses more room and keep the refreshed data:

```
JASP weights.jasp big-january.csv big-february.csv --timeOut=45 --exportType=Jasp
```

Look at the result of a single data file in JASP itself instead of exporting it:

```
JASP weights.jasp january.csv --exportType=No --keepJASPOpen
```

Same for a handful of data files, giving you one JASP per file to look through:

```
JASP weights.jasp january.csv february.csv march.csv --exportType=No --keepJASPOpen
```

From a shell script, acting on the exit code:

```bash
if JASP weights.jasp --inputDataDir ./measurements --outputDir ./reports; then
    echo "all reports written"
else
    echo "at least one data file failed, see the output above"
fi
```

## When something goes wrong

* If a run fails without a clear message, run the failing data file on its own with `--logToFile` and look at the log.
* Use `--exportType=No` together with `--keepJASPOpen` and one data file to inspect the
  synchronized data by hand.
