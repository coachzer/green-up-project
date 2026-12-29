---
name: verify-waste-data
description: Checks the combined waste CSVs cell by cell against the raw ARSO workbooks. Use after changing green-up-project.qmd, analysis.qmd or a raw workbook, when adding a year, or before numbers from this repo are used elsewhere.
---

# Verify the waste data

**Property:** every measure in `Interface/Visualization/data/*_combined.csv` and `trt_management_22_23_24.csv` equals the value recomputed from the raw workbooks, within 1e-6 t, except for the differences listed in the baselines. The largest exception is `coll_municipal` 2018–2019, which is by collector's town. If it breaks, wrong tonnages reach the dashboard and any project that reuses them.

## Run

1. Render `green-up-project.qmd`, then `analysis.qmd`. The checks read the CSVs on disk, so stale ones give a stale answer.
2. Run `verification/run.sh`. `--quick` skips the negative control.

| Part | Checks |
|---|---|
| `check_schema.R` | Every combined CSV matches the shared schema in `Interface/Visualization/R/dataset_schema.R` |
| `check_filters.R` | The real `filter_codes()` and `filter_df_by_codes()` on every pair of sample codes |
| `check_collection.py` | `gnr_*` and `coll_*`, recomputed with exact fractions |
| `check_treatment.py` | `trt_*`, plus the next-year storage link |
| `checks.py` | Shared by both: scope, and no blank measures or wrong waste categories |
| `negative_control.py` | Both checkers reject CSVs damaged on purpose |

## Read the result

`PASS` means the differences are exactly those in `baseline_collection.txt` and `baseline_treatment.txt`. It does not mean there are none.

- **`NEW`**: a difference that was not there before. `DIFF` is raw then CSV, in tonnes. Find the row in the raw workbook first. If raw agrees with the CSV, the checker is wrong; otherwise the pipeline is.
- **`GONE`**: a known difference was fixed. Confirm that was the intent, then rerun that checker with `--write-baseline`.

To add a year, extend `YEARS` and the table ranges in `check_treatment.py` and the workbook lists in `check_collection.py`.

Never write a baseline to silence a `NEW` line you cannot explain.

## Rules the checkers share with the pipeline

These are decisions, not facts from the source. Change both sides together.

- 2016 generation: a company's management row takes its generation row's region when the two tables disagree. Gozdarstvo Grča is the exception: both its rows go to JUGOVZHODNA SLOVENIJA.
- 2020 collection storage: only `Poročilo == "ODP-zbiranje"` rows count.
- 2020 treatment management: a blank input code is in scope by output code, and its input name and category say "Not reported".
- Waste received for treatment: `waste_newly_received` is the total without the 1 January stock. The checker adds up its six sources instead.
- Treatment storage from 2022: the code is that of the stored waste, not the treated input. End of year is the next calendar year's opening stock, 0 if that table lacks the series. `next_year_start` is `NA` in 2021, because the stock was redefined in 2022.

## Not covered

- Whether ARSO's own figures are right.
- The daily rates and plots in `analysis.qmd`, the dashboard's own sums, and the simulation.
- The municipality-to-region map.
- R code on future inputs. No verifier runs on R, so this is a full check of the current files, not a proof of the code.

## Coverage record

Covers `green-up-project.qmd` and `analysis.qmd` up to the `write_combined_dataset` of each combined CSV. Last confirmed at commit `d40ce31`. If `git diff e51b604 -- '*.qmd'` is not empty, run the checks, then update this commit.
