# LC50/LD50 Analyzer

[![DOI](https://zenodo.org/badge/DOI/10.5281/zenodo.25092596.svg)](https://doi.org/10.5281/zenodo.25092596)
[![License: GPL v3](https://img.shields.io/badge/License-GPLv3-blue.svg)](LICENSE)

**Online application:** https://elnagy.shinyapps.io/lc50-analyzer/

A Shiny application for entering, validating and analysing toxicity bioassay data: an Excel-like data-entry sheet with live validation and a fixed control rule, Standard analysis (Probit/Logit with fiducial or delta-method limits) and Advanced analysis (12 `drc` candidate models with transparent model selection).

## Running

```r
install.packages(c("shiny", "bslib", "rhandsontable", "DT", "readxl", "readr", "writexl",
                   "jsonlite", "htmlwidgets", "ggplot2", "scales", "openxlsx", "zip",
                   "base64enc", "MASS", "testthat"))
install.packages("drc")      # Advanced mode (developed against drc 4.0-0)
install.packages("ecotox")   # optional: used only by the test suite
shiny::runGitHub("lc50-analyzer", "ElNagy-Lab")   # run directly from GitHub
# or, after downloading/cloning this repository, from its root folder:
# shiny::runApp()
```

Developed against R 4.3, shiny 1.8, bslib 0.6, rhandsontable 0.3.9 (Handsontable 6.2.2). The UI font (IBM Plex Sans) loads from Google Fonts; without internet the browser falls back to the system font.

Use **User guide** in the header to view (new browser tab) or download the illustrated PDF manual in English or Arabic; the files live in `www/guide/`.

Use **Examples** in the header to open the examples dialog: 2 Standard-mode and 12 Advanced-mode **synthetic** datasets (one per supported drc model family) and the **Data with Errors** validation example. Each can be previewed (the table opens under the example) and loaded straight into its analysis tab. See "Synthetic validation datasets" below.

There is one data-entry format: one row per concentration batch with Concentration, Total Exposed and Dead (rows with the same concentration are allowed and are combined in the summary).

## Deploying

The public instance at https://elnagy.shinyapps.io/lc50-analyzer/ is deployed to shinyapps.io from the repository root:

```r
files <- c("app.R", list.files("R", full.names = TRUE),
           list.files("www", recursive = TRUE, full.names = TRUE),   # includes www/guide/*.pdf
           "examples/problem_example.csv",
           list.files("examples/synthetic", pattern = "\\.csv$", full.names = TRUE))
rsconnect::deployApp(appDir = ".", appFiles = files, appName = "lc50-analyzer")
```

R sources are kept pure ASCII (Arabic strings use `\\u` escapes) so they load identically in any locale, including Windows.

## Tests

```bash
Rscript tests/testthat.R                 # unit tests incl. statistical validation, pure R, no browser
python3 tests/e2e/browser_test.py        # 31 data-entry browser checks; start the app on port 8765 first
python3 tests/e2e/analysis_test.py       # 42 standard-analysis browser checks
python3 tests/e2e/advanced_test.py       # 25 advanced-analysis browser checks
python3 tests/e2e/examples_test.py       # 15 Examples-dialog checks
python3 tests/e2e/guide_test.py          # 16 User-guide dialog checks (view + download, EN + AR)
```

Unit tests cover count validation, incomplete-row handling, readiness gating, control separation, the fixed 5%/20% control rule including both boundaries, the required control, refusal of multi-control imports, Abbott correction (no overwrite, no double application, negatives kept, 100% control), 0%/100% preservation, the Probit/Logit engine against ecotox and MASS::dose.p, sorting and filtered-edit integrity, mode conversion, paste parsing, and XLSX/CSV export–re-import round trips.

The browser test exercises the control table (label, exposed and dead only; the 5%, 10% and 30% cases and their messages), typing and multi-row paste, stable row IDs, live derived values, cell highlighting, message-click navigation, the error filter with edits merged back, moving zero-concentration rows to controls, both mode-conversion dialogs including pooling and snapshot restore, CSV import with mapping, Abbott display, XLSX export and full session restore, the paste dialog, fill-down and row duplication.

## Project layout

```
app.R                    UI layout and orchestration
R/00_constants.R         columns, labels, fixed control rule, QC heuristics
R/utils_parse.R          strict numeric parsing, ID generation, formatting
R/data_model.R           raw tables, merging grid edits, row operations, mode conversion
R/derive.R               Alive / Mortality, concentration and control summaries
R/validation.R           all validation rules, readiness, grid flags
R/controls.R             fixed control rule, Abbott correction
R/io.R                   import, mapping, export workbook, restore
R/analysis_ready.R       analysis-ready dataset (contract for analysis modules)
R/analysis_engine.R      Probit/Logit fitting, LC1-LC99, fiducial and delta-method limits
R/analysis_plots.R       ggplot2 figures
R/analysis_export.R      result tables, workbook, HTML report, zip package
R/mod_analysis.R         Standard analysis interface
R/advanced_engine.R      drc candidate models, status, selection rules, LC1-LC99
R/advanced_plots.R       Advanced figures (same style as Standard)
R/advanced_export.R      Advanced tables, workbook, report, packages
R/mod_advanced.R         Advanced analysis interface
R/table_widgets.R        DT tables with green/red/amber shading
R/examples.R             examples catalog (manifest-driven) and loader
R/user_guide.R           User guide dialog (EN/AR PDFs in www/guide)
R/grid_widget.R          rhandsontable configuration
R/mod_*.R                Shiny modules: sheets (treatments, control), setup, validation, io
www/app.js, www/app.css  grid bridge and styling
www/guide/               LC50_Analyzer_User_Guide_EN.pdf, LC50_Analyzer_User_Guide_AR.pdf
examples/                Data with Errors; synthetic/ = 14 validation datasets, scripts, report
tests/                   unit tests and browser test
```

## Data architecture

The state is one list held in a `reactiveVal`, with separate parts for each concern:

1. **Raw treatment observations** (`state$treatments`): every value stored as text exactly as entered, with a stable `row_id`.
2. **Raw control observations** (`state$controls`): separate table for the single control, rows identified by position.
3. **Validation results**: recomputed from raw data on every change (`validate_dataset()`), never stored back into raw data.
4. **Derived summaries**: `concentration_summary()` and `control_summary()`, recomputed from raw data.
5. **Corrected mortality**: `correction_table()`, a separate side-by-side table.
6. **Analysis-ready dataset**: `build_analysis_dataset()`, a new object built from raw data.

Sorting, filtering, summarising and correcting never modify raw observations. Every structural action (import, sort, delete, mode conversion, moving rows, correction and threshold changes, export) is written to the transformation log, visible in the **Log** tab and exported with the data.

## Spreadsheet behaviour

**Covered by automated tests:** cell edits; adding a chosen number of rows (number box next to **Add rows**); multi-row paste through Handsontable's paste code path, including past the last row (rows are added as needed); live Alive and Mortality (%); fill down; row duplication; deleting rows from the sheet; view filters with edits merged back; server-side sorting. The sheets have no automatic empty row at the end, and a new dataset starts with 5 empty rows.

**Provided by Handsontable and configured here, but not covered by the automated tests:** arrow, Tab and Enter navigation; pasting from the real system clipboard (Excel / Google Sheets); the drag fill handle; column resizing; the right-click context menu items; Ctrl+D. Try them manually in your target browser.

**Row identity.** Each treatment row has a stable ID that is not shown. The browser keeps the IDs aligned with the rows (also when rows are inserted, deleted or pasted) and sends them with every change, so validation messages, filtering, sorting and exports always refer to the correct observation. IDs appear only in exports and the log.

**Validation display.** Results are pushed to the sheet without reloading it, so the cursor and undo history are preserved while typing. Hover a highlighted cell to read its message.

## Validation

Four severity levels are used:

- **Blocking errors** (red) prevent readiness. Examples: non-numeric, negative or zero concentration in the treatment sheet (zero is reserved for controls); invalid Total or Dead counts; Dead greater than Total; unit text or decimal commas in numbers; a row-level unit that differs from the experiment unit; pasted header rows; control mortality above 20%.
- **Incomplete** (amber) marks rows still being filled. They do not count as errors until **Validate now** is pressed, but they still prevent readiness.
- **Scientific warnings** are shown and grouped, and must be marked as reviewed before the status becomes Ready. If the warnings change, review is required again.
- **Information** covers items such as duplicate concentrations, 0%/100% concentrations, unsorted rows and design guidance.

Strict number parsing: `1,5` and `1,000` are rejected with an explanation (ambiguous separators), and `8 mg/L` is rejected with "enter the number only". Nothing is coerced silently.

**Duplicate concentrations** are allowed. Rows sharing a concentration are pooled (deaths and exposed summed) for the summary and for classical Probit/Logit. For `drc`, each row is passed as its own binomial observation, which gives the same likelihood for the pooled fit while keeping row-level structure available for overdispersion checks.

The Data entry page has two tabs: **Treatments** (control and treatment sheets) and **Log** (transformation log). Grouped summaries, corrections and model results are shown in the Standard analysis tab.

The heuristic thresholds (minimum number of concentrations, spacing ratio, size of a decrease that counts as non-monotonic, small n) are in `QC_DEFAULTS` and can be adjusted.

## Control and Abbott correction

There is **one control**, and it is **required**. It is a single row at the top of the Treatments tab, labelled "Control"; the user enters only Total Exposed and Dead. Alive and Mortality (%) are calculated. There is no control ID, control type, design choice or protocol setting. If an imported file has several control rows, they are combined into the single control (exposed and dead summed) and a notification says so; if any of them has invalid counts the import is refused.

The rule is fixed (`CONTROL_RULE` in `R/00_constants.R`):

| Control mortality | What happens | Message |
|---|---|---|
| ≤ 5% | No correction | Information: "no correction needed" |
| more than 5% up to 20% | Abbott correction applied automatically | Information: "Abbott correction will be applied" |
| > 20% | Data invalid, analysis blocked | Blocking error |
| not entered | Analysis blocked | Incomplete (error after **Validate now**) |

Exactly 5% gets no correction and exactly 20% is still corrected.

- Corrected (%) = 100 × (Treatment − Control) / (100 − Control), computed once from raw counts in the analysis (Abbott_Correction sheet of the results workbook). Raw counts are never overwritten.
- Negative corrected values are kept and flagged with a warning, not truncated. Applying a correction twice raises an error.
- The analysis dataset carries the original treatment and control counts plus the control mortality. Corrected proportions are for display only.
- Rows with concentration 0 entered as treatments are a blocking error; a button moves them to the control.
- An import containing more than one control type (e.g. untreated and solvent) is refused with an explanation rather than merged, and importing with "Append" when a control already exists is refused.

## 0% and 100% mortality

All concentrations are used, including several concentrations with 0% or 100% mortality; there is no endpoint filtering. Binomial Probit and Logit models use these observations directly. No 0% or 100% value is ever replaced with an arbitrary percentage. Runs of 0% or 100% concentrations produce an information message only.

## Standard analysis (Probit / Logit)

Open the **Standard analysis (Probit / Logit)** tab, choose the settings and press **Run analysis**. Models are fitted only on that button (never automatically); if data or settings change afterwards an "Out of date" banner appears. The analysis runs only when the data are ready (no blocking errors or incomplete rows, valid control).

**Settings:** Probit, Logit, or both (same observations, compared side by side); confidence level 90/95/99%; fiducial (Fieller) or delta-method limits; heterogeneity threshold `het_sig` (default 0.15); exclusion of specific concentrations, each with a required reason (shown in every log and export); Reset settings.

**Model.** `glm(cbind(dead, alive) ~ log10(concentration), binomial(link))` on one binomial observation per concentration (rows with the same concentration are summed; logged). No prior weights are combined with the two-column response. Estimates are back-transformed (`LC = 10^m`). The control is not a dose in the regression; zero concentrations never reach the log scale.

**Confidence limits.** Fiducial: Finney (1971) eq. 4.35, with g = t²·v₁₁/b₁². When g ≥ 1 the limits do not exist and are reported as `NA` with the reason, never as numbers. Delta method: m ± crit·SE(m) on the log10 scale. If the Pearson goodness-of-fit p-value is below `het_sig`, the covariance matrix is multiplied by h = X²/df and t(df) replaces z (Finney 1971, p. 72).

**Why not `ecotox::LC_probit()` / `LC_logit()` directly.** Their source (ecotox 1.4.4) was checked before use. `LC_probit()` stops with `object 'var_b0' not found` for any non-NULL `conf_type` (including `"fl"`), `LC_logit()` ignores `conf_type` and always returns fiducial limits, neither returns delta-method limits, the returned `n` is the number of concentrations, and the returned `se` is exponentiated. When g ≥ 1 ecotox returns limits that do not bracket the estimate. This module therefore fits the models itself; the test suite checks it against ecotox fiducial limits (with and without a heterogeneity factor) and `MASS::dose.p` estimates and standard errors, requiring agreement to 1e-8.

**Abbott correction.** When the control rule calls for it (5–20%), corrected proportions are fitted with prior weights = number exposed. Responses are then not integer counts, so log-likelihood, AIC, BIC and goodness-of-fit statistics are approximate; this is stated in every output. Negative corrected values are set to 0 for fitting only (logged; the negative value stays in the tables).

**Status labels.** Successful fit / Fit completed with warnings / Unreliable estimation (g ≥ 1, unstable slope, possible separation) / Failed estimation (no fit, non-positive slope, no convergence, complete separation). Convergence alone is never reported as reliability.

**Outputs.**
- Summary cards: LC50 with limits, status, convergence, Pearson p, concentrations used, whether LC50 lies in the tested range.
- Concentration–response figure: probit mortality axis (1%–99%) against Log Concentration (log10 values on an evenly spaced axis), fitted Probit and Logit as solid lines. Options: show the observed points (off by default); LC20, LC50 and LC80 reference lines (dashed) with their values written on the plot (one level: next to its line; several: listed in the upper-left corner). The axis widens, up to 1.5 log units, so a selected LC outside the data stays visible. 0% and 100% points (infinite on the probit scale) are drawn on the bottom and top edges. Downloads, the figures zip and the report use the options currently selected.
- Result shading: key results are green when acceptable and red when they need attention (amber = fit completed with warnings): Pearson goodness-of-fit p ≥ 0.05 and its X²; slope p < 0.05; likelihood-ratio p < 0.05; converged; no heterogeneity factor needed; g < 0.4; each LC green when inside the tested range with both limits estimable. The same shading appears in the interface, the HTML report and the workbook. The 0.05 level is a conventional choice, set in `FLAG_ALPHA`.
- Tables A–F: case processing summary, model summary, parameter estimates, Pearson goodness-of-fit chi-square, observed and predicted mortality by concentration, and LC10–LC90 (model, p, LC, lower and upper limit; full LC1–LC99 in the LC estimates tab).
- Probit vs Logit: comparison table on the same observations. For each fit statistic the better value is shaded green (higher log-likelihood and Pearson p; lower deviance, Pearson X², AIC and heterogeneity factor; LC50, its limits and the slope are not shaded). Notes explain AIC and why the Pearson test does not choose a link function.
- LC1–LC99 and LC10–LC90 figures.
- Downloads: **complete results (.zip)**; workbook (.xlsx; sheets `Original_Data` … `Session_Metadata`, the comparison sheet with the same green shading, numbers kept numeric); LC1–LC99 CSV; HTML report (all tables and figures embedded at 300 dpi); **figures (.zip)** with every figure as PNG and TIFF at 300 dpi; each figure also downloads on its own.

**Not included:** a PDF report (the HTML report can be printed to PDF from the browser), residual diagnostics, and replicate-level modelling (the app uses one grouped data format).

## Advanced analysis (drc)

Open **Advanced analysis (drc)**, choose a strategy and press **Run analysis**. It uses the same prepared data as Standard mode (all concentrations including 0% and 100%, Abbott correction when the control requires it, the control reported separately and never passed to `log10()`), so the two modes are directly comparable.

**Strategies:** automatic search (all candidate models), compare a chosen subset, or a single model.

**Candidate models (drc 4.0-0, verified against the installed package and its manual):** LN.2 (= Probit), LL.2 (= Logit), LL.3 (upper limit estimated), LL.3u (lower limit / background estimated), LL.4, LL.5, W1.2, W2.2, W1.3, W2.3, W1.4, W2.4. The Model guide tab lists the family, free parameters, fixed or estimated limits and minimum data for each. A model is fitted only when the number of concentrations exceeds its number of free parameters; otherwise it is listed as *Not fitted* with no numbers.

**Verified facts the implementation relies on:**
- `drm(p ~ conc, weights = n, type = "binomial")` uses the same likelihood constant as `glm()`: LL.2 reproduces the Standard Logit and LN.2 the Standard Probit (LC50 and log-likelihood to 1e-6, tested), so AIC/BIC are comparable across all models and with Standard mode.
- `ED()` defaults to *relative* levels (halfway between the fitted limits). For mortality the LC50 is the concentration giving 50% mortality, so `type = "absolute"` with levels p/100 is used. Levels a curve cannot reach (e.g. LC99 when the upper limit is 0.7) are `NA` with the status "not reachable by this model".
- Confidence limits: delta method on the log scale, LC·exp(±crit·SE/LC), with the heterogeneity factor and t(df) when the Pearson p-value is below `het_sig` (same rule as Standard mode).

**Model status (five categories, never merged):** Not fitted (too few concentrations) · Failed to converge (including numerical failures such as a singular Hessian under complete separation, caught per model so the analysis continues) · Converged – implausible or unstable (fitted limits outside 0–100%, mortality not increasing, parameters not identifiable, LC50 not reached, or SE(LC50) > 100% of the estimate) · Converged – poor fit (Pearson p < 0.05) · Adequate fit. Goodness-of-fit statistics are `NA` when fitted probabilities leave 0–1, never negative.

**Selection rules:** (1) only eligible models (adequate or poor fit) are compared; (2) best AIC among them; (3) among eligible models with adequate fit and ΔAIC ≤ 2, the fewest free parameters wins (ties: lower AIC); (4) if none fits adequately, the best-AIC model is reported with a warning. ΔAIC is shown for eligible models only. The decision card explains the choice from the actual numbers and warns when BIC prefers another model, when an excluded model had a lower AIC, when a heterogeneity factor was applied, under complete separation, and when the LC50 is extrapolated. No composite score is used.

**Outputs:** decision and selected-model cards; concentration–response plot in the Standard style (probit axis, Log Concentration, points, LC20/50/80 lines, optional overlay of all eligible models); model comparison table with green/red/amber shading, ΔAIC chart (no fabricated values for failed models) and LC50 forest plot; Tables 1 and 3–6 (case summary, parameters, goodness of fit, observed vs predicted, LC10–LC90); LC1–LC99 for any eligible model; model guide; log and warnings. Downloads: complete package (.zip), workbook with the 13 required sheets, LC1–LC99 CSV, model comparison CSV, HTML report (observed results separated from the automated interpretation; print to PDF from the browser), and figures as PNG + TIFF at 300 or 600 dpi.

**Not included:** residual diagnostic plots (removed from Standard mode at the user's request; the Residuals sheet of the workbook has the Pearson residuals of every model), replicate-level random-effects models (the app uses one grouped data format), and a native PDF report.

## Synthetic validation datasets

`examples/synthetic/` holds 14 simulated datasets (software validation and demonstration only, not experimental data), the scripts that produce them and the validation report.

| File | Purpose |
|---|---|
| `generate_synthetic_examples.R` | Draws each dataset once from drc's own model function (`fct$fct`) with a fixed seed; writes the CSVs and `synthetic_manifest.csv` (model, parameters, design, seed). |
| `validate_synthetic_examples.R` | Runs every CSV through the real pipeline (import → mapping → state → `run_standard_analysis()` / `run_advanced_analysis()`); writes `validation_results.rds` and `validation_summary.csv`; **exits with status 1 if any dataset fails**. |
| `build_validation_report.R` | Builds `Synthetic_Dataset_Model_Comparison_Report.html` from the stored results only (a PDF copy is included). |

Reproduce from the app root:
```bash
Rscript examples/synthetic/generate_synthetic_examples.R
Rscript examples/synthetic/validate_synthetic_examples.R
Rscript examples/synthetic/build_validation_report.R
```

**Criteria.** Standard: the intended link has the lower AIC by ≥ 2 with Pearson p ≥ 0.05. Advanced: the app selects the generating model with adequate fit, and every eligible competitor with the same or fewer parameters is ≥ 2 AIC worse (more complex models that contain the true model are rejected by the simpler-model rule, not by AIC).

**Design.** The concentration range of each dataset is solved from its generating curve so that expected mortality runs from about 1.5% to 98.5% (1%–99% of the way between estimated limits), evenly spaced on the log scale: **no dataset has a 0% or 100% group** (the generator accepts at most one of each and stops otherwise; a test checks that there are none). The sample size per concentration is the smallest value from the ladder 100 … 8,000 whose expected counts give a margin of ≥ 10 AIC units, decided before sampling.

**Result: 14 PASS, 0 INCONCLUSIVE, 0 FAIL**, with one documented redesign: W1.3 (ADV_09) with 500 per concentration drew a sample that favoured LL.3 by 5.9 AIC units (LL.3 selected); the next ladder step (1,000 per concentration, new seed) recovered it. Sample sizes range from 200 to 8,000 per concentration (LL.5); with typical bioassay sizes the app will usually, and appropriately, select a two-parameter model. The control in every synthetic dataset has 1% mortality so the Abbott rule never alters the data; for models with an estimated lower limit the treated-group baseline is therefore a treatment-associated effect by design.

The report ends with **"Why each dataset favours its model"**: a guide relating curve shape to model family (thin vs heavy tails → Probit vs Logit; quick early rise and slow approach to the top → Weibull type 1; the reverse → Weibull type 2; plateau below 100% → upper limit; baseline above 0% → lower limit) and, for every dataset, the measured shape (asymmetry ratio A = (log ED50 − log ED10)/(log ED90 − log ED50), observed limits, tail predictions) with the AIC penalty of models lacking that feature.

**Defects found and fixed during this validation** (both covered by tests):
- drc 4.0-0 computes the binomial log-likelihood with `log(choose(total, success))`, which overflows to `Inf` when a concentration has more than about 1,030 organisms, making every model "non-finite". The app now evaluates the same formula with `lgamma` (identical to drc's value otherwise, to 1e-14).
- Fitted probabilities of exactly 0 or 1 in floating point (e.g. a Weibull curve at the highest concentration) had made goodness of fit undefined for valid fits; only probabilities truly outside 0–1 now make it undefined.

The two former examples are kept only as test fixtures in `tests/fixtures/` and are not listed in the interface. `examples/problem_example.csv` (Data with Errors) is unchanged.

## Import and export

**Import:**
- Accepts CSV, XLSX (with sheet choice) and saved sessions (`.rds`).
- All values are read as text, and a mapping step assigns columns to fields, with automatic guesses.
- The mapping step warns about likely mismatches, such as Dead exceeding Total in most rows (columns probably swapped).
- Numbers stored as text in Excel are flagged for confirmation.
- A "record type" column (value `control`), or the "concentration 0 rows are the control" option, routes rows to the control table.

**Paste block:** a dialog with a preview and column mapping, for large blocks.

**Export:**
- **Complete workbook (.xlsx):** a README sheet, metadata (units, the control rule and the correction applied), raw treatments, raw controls, concentration summary, control summary, corrections, validation report and transformation log. Raw and derived sheets are clearly labelled.
- **Raw CSV:** treatments and controls with a `record_type` column, re-importable.
- **Summary CSV** and **validation report CSV.**

All rows are exported unless "only rows visible in the current filter" is ticked. Re-importing an exported workbook restores the full session; this round trip is tested.

## Integration with the analysis modules

```r
a <- build_analysis_dataset(state)   # also available as analysis() inside the server
obs <- get_analysis_input(a)         # stops if not ready or the control is missing / above 20%
# a$observations       row-level counts: row_id, concentration, n, dead
# a$controls           control counts;  a$control_mortality, a$control_status
# a$correction         method + reference mortality (counts are never corrected)
# a$included_concentrations, a$endpoint_filter, a$transformations, a$validation
```

In the server, **Prepare analysis dataset** stores this object in `analysis_input()`. That is where the Probit/Logit and `drc` modules should connect.

## Limitations

- **Undo history resets when the sheet reloads.** This happens after server-side actions such as import, toolbar sort, toolbar delete or duplicate, mode change, filter change and loading an example. Undo works normally while typing and pasting.
- **Filtering and sorting use toolbar controls.** The free Handsontable 6 has no built-in column filters, so filters run on the server and hidden rows are merged back by their hidden IDs. Clicking a column header does not sort; the toolbar sort is numeric-aware.
- **Hidden tabs update when shown.** Shiny defers updating a sheet in a tab that is not visible; it refreshes as soon as the tab is opened.
- **The control rule is fixed in code.** To change the 5% / 20% boundaries, edit `CONTROL_RULE`; there is no setting in the interface by design.
- **Row unit column appears only after import.** It is shown only when imported data contain a unit column, to report mismatches.
- **Clipboard.** Pasting uses Ctrl+V; the context menu has no "Paste" item because browsers often block clipboard reads from menus. Pasting from Excel was simulated in tests, not done with a real clipboard.
- **Only checked in headless Chromium.** The interface has not been tested in other browsers or with assistive technology.

## Reproducing the results of the paper

The folder `paper/` contains the R scripts that produced every number, table and figure in the accompanying manuscript. See `paper/README.md`.

## Citation

If you use LC50/LD50 Analyzer, please cite the archived software:

Nagy M, Shahen M, Ageba M. LC50/LD50 Analyzer (version 1.0.0). Zenodo; 2026. https://doi.org/10.5281/zenodo.25092596

A `CITATION.cff` file is provided, so GitHub shows a "Cite this repository" button. The citation of the accompanying article will be added after publication.

## License

LC50/LD50 Analyzer is free software released under the GNU General Public License v3.0; see [LICENSE](LICENSE).
