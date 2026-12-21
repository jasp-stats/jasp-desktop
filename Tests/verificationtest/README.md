# Verification tests (full-testmode parts)

Two regression parts beyond the unit-test executables, plus the orchestrator
that runs everything (`run_full_regression.sh`, see below).

## 1. Verification-project comparison — `run_verification.sh`

Runs the **jasp-verification-project's own harness** (submodule
`jasp-verification-project/`, pinned commit) against this build's JASP. The
harness itself lives in the verification repo (`run_verification.py` there,
see its README) so that new verification files contributed by module authors
travel with the machinery that checks them; this wrapper only checks
prerequisites (submodule cloned, JASP binary present) and skips gracefully
when they are missing.

```bash
Tests/verificationtest/run_verification.sh                 # whole project
Tests/verificationtest/run_verification.sh --only Friedman # subset
```

Exit code 0 = pass or skip, 1 = verification failures. The report JSON is
written to `$VERIFICATION_REPORT` (default `build/verificationtest-runs/report.json`),
per-file JASP logs and fresh results next to it.

## 2. Data-library comparison — `datalibrarytest.py`

Every module bundle ships its Data Library (`DataLibrary.qml` + example .jasp
files whose stored `index.html` is the golden output). This part drives the
app's **own** comparison machinery — `resultXmlCompare::compareResults`
(`Desktop/resultstesting/`), exposed as `JASP --unitTest <file.jasp>` —
headless (`-platform offscreen`) for every data-library entry of every
installed module bundle (the bundle a module's manifest points to), in
parallel, and aggregates the verdicts.

```bash
python3 Tests/verificationtest/datalibrarytest.py            # all modules
python3 Tests/verificationtest/datalibrarytest.py --only jaspRegression
```

Exit code 0 = pass or skip, 1 = files whose refreshed output differs from
their stored golden (diffs in `build/datalibrarytest-runs/logs/`). Because the
comparison is the app's exact table-structure comparison, *any* drift between
a module's current output and its stored examples (renamed headers, number
formatting, added columns) is reported; use `--save`-style refreshes or the
diffs to triage whether the examples or the module need updating.

## 3. Orchestrator — `run_full_regression.sh`

Runs the unit-test executables, the verification-project comparison and the
data-library check, and writes one consolidated report. See
`run_full_regression.sh --help`.

## ctest

All parts carry the `verificationtest` label (exclude with
`ctest -LE verificationtest`):

```bash
ctest -R verificationProjectTest --output-on-failure
ctest -R dataLibraryTest --output-on-failure
ctest -R fullRegression --output-on-failure      # the orchestrator
```

They need no xvfb-run (the scripts run JASP with `-platform offscreen`
themselves) but do need a built JASP and, for the data-library part, the
module bundles under `build/Modules`.
