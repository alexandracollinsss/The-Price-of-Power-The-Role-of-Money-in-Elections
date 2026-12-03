# MS&E 226 Project: Predicting and Explaining 2022 U.S. House Winners

## The holdout is not in this repository

The holdout, the original DIME download, and the cleaned file from before the split all contain holdout
candidates. They are kept outside this repository and outside every folder an AI tool works in.
**Do not open, explore, or share them, and do not give them to AI tools or agents.**

**Use `data/dime_transformed.csv` for all exploration, preprocessing, and modeling.**

In Part 2, one team member runs the saved pipeline and the inference model on the holdout once, with no AI
tool open in that folder, after checking that the holdout's MD5 checksum matches `data/split/holdout_md5.txt`.
Only summary metrics and coefficient tables are shared (`results/holdout_*.csv`, `results/inference_holdout.csv`,
`results/inference_comparison.csv`); no individual holdout rows are saved.

## Files

### Part 1 (data preparation, exploration, prediction)

| Path | What it is |
|---|---|
| `code/01_clean.R` | Filters to 2022 House candidates, removes inactive filings and duplicates, and creates the `won` outcome (Section 3) |
| `code/02_split.R` | Sets aside the 20% holdout and saves the split (Section 4) |
| `code/03_missing_data.R` | Compares ways of handling missing values (Section 5(e)) |
| `code/05_exploration` | Exploratory analysis of which predictors are associated with winning (Section 5) |
| `code/pipeline_functions.R` | Feature building, preprocessing, and model fitting used by `04_prediction.R` |
| `code/04_prediction.R` | Trains, tunes, and compares the prediction models with cross-validation, and saves the final pipeline (Section 6) |
| `code/06_prediction_figures.R` | Makes Figure 6.1 from the saved Section 6 results |

### Part 2 (holdout prediction, inference, stakeholder guidance)

| Path | What it is |
|---|---|
| `code/07_holdout_prediction.R` | Section 2: applies the saved Part 1 pipelines to the holdout once and reports the same metrics; also runs the name-and-state duplicate check and the check for districts with more than one recorded winner on the holdout |
| `code/inference_functions.R` | Section 3: defines the logistic regression used for inference (specification chosen on development data only, then kept fixed for every sample) and the shared fitting code |
| `code/08_inference.R` | Section 3(a)-(b): fits that regression on the development data and, given the holdout path, on the holdout; compares the two |
| `code/09_bootstrap.R` | Section 3(c): bootstrap 95% intervals (2,000 resamples, seed 226) for the development-data model, compared with the standard regression intervals; also the diagnostics explaining the differences (Figures 3.2 and 3.3) |
| `code/10_multiple_testing.R` | Section 3(d): Bonferroni and Benjamini-Hochberg adjusted p-values for the nine predictor coefficients (Figure 3.4) |
| `code/11_stakeholder_guidance.R` | Section 4: numbers used in the stakeholder guidance (combined money association with a bootstrap interval, odds ratios as win probabilities, non-incumbents by primary result) |

### Data and results

| Path | What it is |
|---|---|
| `data/dime_transformed.csv` | Development data: 1,839 candidates |
| `data/split/split_assignments.csv` | Each candidate ID's assignment: `dev`, `holdout`, `removed_duplicate`, or `removed_outcome_error` |
| `data/split/holdout_md5.txt` | Checksum to confirm the holdout is unchanged |
| `results/results_missing_data.csv` | Results from `03_missing_data.R` |
| `results/*_prediction*`, `results/fig_6_1_prediction.png`, `results/fig_prediction_logloss.png` | Results and figures from `04_prediction.R` and `06_prediction_figures.R` |
| `results/final_pipeline.rds` | Saved final pipeline, run once on the holdout in Part 2 |
| `results/full_cycle_benchmark_pipeline.rds` | Saved benchmark pipeline that uses full-cycle fundraising (retrospective only) |
| `results/holdout_prediction.csv`, `results/holdout_calibration.csv` | Holdout metrics and calibration from `07_holdout_prediction.R` |
| `results/inference_dev.csv`, `results/inference_holdout.csv`, `results/inference_comparison.csv` | Coefficient tables from `08_inference.R` (development, holdout, and side by side) |
| `results/inference_bootstrap.csv`, `results/inference_bootstrap_diagnostics.csv` | Standard vs bootstrap intervals and the diagnostics, from `09_bootstrap.R` |
| `results/inference_multiple_testing.csv` | Raw and adjusted p-values and significance, from `10_multiple_testing.R` |
| `results/stakeholder_guidance.csv` | Numbers from `11_stakeholder_guidance.R` |
| `results/fig_bootstrap_table.png`, `results/fig_bootstrap_forest.png`, `results/fig_bootstrap_diagnostics.png` | Table and plots from `09_bootstrap.R` (Figures 3.2 and 3.3; the diagnostics table is not in the report) |
| `results/fig_multiple_testing_table.png` | Table from `10_multiple_testing.R` (Figure 3.4) |

## Getting the data

Data: Bonica, Adam. 2024. *Database on Ideology, Money in Politics, and Elections: Public version 4.0.*
Stanford University Libraries. https://data.stanford.edu/dime. License: ODC-BY 1.0.

Download the Recipients/Candidates 1979-2024 file (`dime_recipients_1979_2024.csv.gz`) from that page and save it as
`data/do_not_read/dime_og.csv.gz`. This is only needed to rebuild the development data (`01_clean.R`, `02_split.R`);
the development data and saved split are already in the repository.

## Reproducing the results

Run every command from the project folder (the one that contains `code/` and `data/`).

**Part 1.** The development data and saved split are already in the repository, so reproducing the analysis only
needs these scripts, in this order:

```bash
Rscript code/03_missing_data.R
Rscript code/05_exploration
Rscript code/04_prediction.R
Rscript code/06_prediction_figures.R
```

`05_exploration` writes its figures and tables to the project folder; the other scripts write to `results/`.

**Part 2, development data only.** These scripts need only `data/dime_transformed.csv` (no holdout). Each takes a
few seconds, except `09_bootstrap.R` and `11_stakeholder_guidance.R`, which each refit the model 2,000 times:

```bash
Rscript code/08_inference.R            
Rscript code/09_bootstrap.R            
Rscript code/10_multiple_testing.R     
Rscript code/11_stakeholder_guidance.R 
```

**Part 2, holdout steps.** Run once by one team member, with no AI tool open on the holdout folder, passing the
holdout's location. Both scripts check the holdout's checksum first and save only summary results:

```bash
Rscript code/07_holdout_prediction.R /path/to/house2022_holdout.csv   
Rscript code/08_inference.R /path/to/house2022_holdout.csv            
```

`01_clean.R` and `02_split.R` rebuild the development data from the original DIME file. They
also recreate the holdout in `data/holdout/`, so only run them if necessary, and move the holdout and
`data/do_not_read/` back out of the project afterward.

## Seeds and software

- Holdout split seed: 226
- Cross-validation: 10 folds, with fold seed 226 for model selection and 227 as a robustness check
- Bootstrap (Sections 3(c) and 4): 2,000 resamples of the 1,793 Democratic and Republican development candidates, seed 226
- Software: R 4.5.2 (data preparation and missing-data comparison) and R 4.4.3 (prediction);
  data.table 1.18, rpart 4.1, glmnet 4.1-10, ranger 0.18.0. `05_exploration` uses base R only.
- Part 2 scripts (`08`-`11`): R 4.5.3, data.table 1.18.6.1, and `ggplot2` 4.0.4 and `gridExtra` 2.3.1
  for the figures in `09_bootstrap.R` and `10_multiple_testing.R` (install with
  `install.packages(c("data.table", "ggplot2", "gridExtra"))`; the figures are skipped if the last two are missing).
 
