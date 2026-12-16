# Autostat Report Example Scripts

Reference copies of deterministic Autostat Report scripts written against the `jaspAutostatReport` R package (`Engine/jaspAutostatReport`). See [`../SCRIPT_GUIDE.md`](../SCRIPT_GUIDE.md) for the full authoring guide.

## Included scripts

- `jaspAnova/Anova.R` — Between-subjects ANOVA (`jaspAnova::Anova`)
- `jaspRegression/Correlation.R` — Classical Correlation (`jaspRegression::Correlation`)
- `jaspRegression/CorrelationBayesian.R` — Bayesian Correlation (`jaspRegression::CorrelationBayesian`)
- `jaspRegression/RegressionLinear.R` — Classical Linear Regression (`jaspRegression::RegressionLinear`)
- `jaspRegression/RegressionLinearBayesian.R` — Bayesian Linear Regression (`jaspRegression::RegressionLinearBayesian`)
- `jaspTTests/TTestIndependentSamples.R` — Independent Samples T-Test (`jaspTTests::TTestIndependentSamples`)
- `jaspTTests/TTestBayesianIndependentSamples.R` — Bayesian Independent Samples T-Test (`jaspTTests::TTestBayesianIndependentSamples`)

## Script resolution order in JASP

When the user clicks the **Autostat Report** button on an analysis, `AutostatReportManager` checks three locations in order (first match wins):

1. `<appData>/autostatreport/<module>/<AnalysisName>.R` — user/developer override (Linux: `~/.local/share/JASP/JASP/autostatreport/...`; takes effect on the next click with no rebuild)
2. `<module>/inst/scripts/autostatreport/<AnalysisName>.R` — canonical location shipped inside the JASP module package
3. `Resources/autostatreport/<module>/<AnalysisName>.R` — app-bundled demo fallback

## Script contract (`jaspAutostatReport`)

Each script defines `autostatreport_main(analysisId)` and is sourced into a child environment of the `jaspAutostatReport` namespace (`ar_*`, `el_md`, `el_ref`, `fmt_*`, `bf_evidence_category` are available unqualified):

1. `ar_get_options(analysisId)` — read the source analysis's current options.
2. `ar_create_and_run(module, analysis, options)` — create and run a sibling analysis on the source's dataset/filter with `lockForm = TRUE`, `aiLabel = FALSE`, and title `<source title> (Autostat Report)`.
3. `ar_results(sib)` — read and normalize `jaspResults.rds`.
4. Build `elements` starting with `el_md(ar_general_intro())`, interleaving `el_md(...)` prose and `el_ref(...)` table/plot references.
5. `ar_compose_results(sib, elements)` — compose into the sibling and freeze it read-only (`readOnly = TRUE` by default).
