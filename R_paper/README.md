# The scripts of the paper

This folder holds every script that produces something for the paper, and nothing else. It is being built in December 2026: the cleaning, the sample, the estimation and the check of a run are here; the scripts that make the exhibits follow (see "Still to come"). This README covers what exists. The scripts of the run of December 2026 stay in `R/` as they are.

## What the folder relies on

`R_paper/` sources no file outside itself and reads nothing that the scripts in `R/` wrote. It relies on these things outside itself:

- `renv.lock`, the package versions, and `.Rprofile`, which activates renv, in the project root;
- `config.local.R` (git-ignored, in the project root), with `SECURE_DIR` and `DROPBOX_DIR` of the machine;
- the working directory: every script runs from the project root;
- the inputs that no script here makes: the raw exports, the sampling frame, BAFA's files and the census on the secure drive, and the public inputs in Dropbox (`public_data_dropbox/`: the design of the vignettes, the dispatch log, Eurostat's postcodes and degree days, the geodata). One public input was built by a script outside this folder, once: `geodata/plz_bundesland.csv`, the lookup of postcodes and federal states, by `R/geodata/build_plz_bundesland.R`. It is not built again, so that script stays where it is.

Every script starts with `source(file.path("R_paper", "setup.R"))`, which loads the packages, `config.R` (every path and constant) and the functions in `functions/`.

## The sample

One sample for everything (Max, 2026-12-02 and 2026-12-03): the experts who completed the questionnaire, have a profession (HVAC installer, chimney sweep or energy adviser) and a district (the NUTS 3 region of their postcode), and who have an arm of the experiment and at least one answered vignette. `02_define_sample.R` defines it once and writes `sample.rds` and `answers.rds`. Every script that describes or models the experts reads these two files.

## The models

Panel mixed logits with one normal, correlated random constant per option, estimated by simulated maximum likelihood, separately for the two arms of the experiment (with and without district heating as an option). The heat pump is the option whose utility is 0; the gas and the oil heating are one option.

| Model | Terms | Answers |
|---|---|---|
| `house` (Model 1) | the attributes of the house and the random constants | questions 1 and 2 |
| `main` (Model 2) | `house` and every characteristic of the expert and the firm | question 3 |

Three more fits stand behind them and are no models of the paper: `house_without_yd` and `main_without_yd`, the two models without the term for a house built in 2000 at 70 kWh (project README, "How models are compared", entry of 2026-12-03), and `facts`, the main model without the stated prices and the expected price changes.

Each fit starts from the estimates of a fit it nests: `house_without_yd` → `house`; `house_without_yd` → `main_without_yd` → `main`; `house` → `facts`. So a fit cannot end below the fit it starts from (Claude's proposal, agreed by Max, 2026-12-04). That is all the chain guarantees; `check_results.R` reports the gain in the log-likelihood of every nested pair, also of the pairs that no start connects (`house` in `main`, `facts` in `main`).

The characteristics of the main model are those of the protocol in the project README, but one: "heard of the carbon price" (Q18) passes the rule of 95% and is in no model of the paper (Max, 2026-12-04; the protocol's entry of that date), as well over 95% of the experts have heard of it, so its coefficients would rest on the few who have not. Every variable is coded once, in `functions/regressors.R`, for the estimation and for everything computed from the models.

## The scripts, in their order

| Script | What it does | Writes |
|---|---|---|
| `01_clean_data.R` | from the raw exports to one row per person, through the steps in `cleaning/`; makes every data decision that does not depend on the sample | `data/survey_main.rds`, `vignettes_long.rds`, `experts.rds`, `vignettes.rds`; `cleaning/codebook.csv`, `unread_values.csv` |
| `02_define_sample.R` | the sample, the answers, the values at which the models are centred and that fill a blank, the rule of 95% | `data/sample.rds`, `answers.rds`, `reference_values.rds`; `cleaning/sample_flow.rds` |
| `06_estimate_models.R` | for one arm per run: counts the experts behind each value of a characteristic × option, then estimates the five fits with their standard errors | `models/<arm>/cells.csv`, `models/<arm>/<fit>/model.rds`, `scores.rds`, `results.rds`, `results.xlsx` |
| `check_results.R` | a text summary of the run with aggregates only, for someone without access to the secure drive | `check_results.txt` |

Two stops protect the models. `02_define_sample.R` stops if the rule of 95% gives another verdict than the list of 28 November 2026, so that no run changes the model by itself. `06_estimate_models.R` stops before any estimation if nobody with some value of a characteristic ever chose some option, as that coefficient would have no finite estimate; it names the cell. The rule agreed for such a cell (Max, 2026-12-03) is to fix that one coefficient at 0 and to stop only if the cell is at a base value or more than one characteristic is hit. Fixing a coefficient is not built yet, so for now the run stops at every empty cell, and no fit of the arm is estimated, `house` included (Claude's proposal, agreed by Max, 2026-12-04).

## How to run

In RStudio: open `energy_expert_survey.Rproj`, open a script, click "Source". In a terminal (PowerShell), from the project root.

Where PowerShell does not know `Rscript`, because R's folder is not on the PATH (as on Max's computer), every new window first needs this line, before the commands below and those under "Tests":

```powershell
$env:Path = "C:\Program Files\R\R-4.6.2\bin;" + $env:Path; $env:RENV_CONFIG_SANDBOX_ENABLED = "FALSE"
```

The first part puts R 4.6.2, the version that `renv.lock` records, on the PATH of that window only; the second keeps two R sessions that start at the same time, as the two arms do, from waiting on each other at renv's lock. Then:

```powershell
Rscript R_paper/01_clean_data.R
Rscript R_paper/02_define_sample.R

# The two arms at the same time, each in its own window with half the cores
$env:EES_N_WORKERS = "4"; Rscript R_paper/06_estimate_models.R fw
$env:EES_N_WORKERS = "4"; Rscript R_paper/06_estimate_models.R nofw

Rscript R_paper/check_results.R
```

From RStudio the arm is set by `Sys.setenv(EES_ARM = "fw")` in the console before sourcing `06_estimate_models.R`.

**A quick run first.** With `$env:EES_QUICK_RUN = "1"` in the window before `Rscript` (or `QUICK_RUN <- TRUE` in `config.R`), the estimation uses few draws and writes to `paper/quick/`, so that it is never taken for the real run. It shows whether the data are read, the cells are filled and the fits converge, before the full run is started. `check_results.R` summarises the quick run if it is started the same way.

A fit that exists and whose data, formula and settings have not changed is loaded, not estimated again, so a run can be repeated or continued. A script is never edited while a run reads it.

## Where the output goes

Nothing is written into the project folder. Everything goes to `SECURE_DIR/paper/`:

```
paper/
  data/        the cleaned data, the sample and its answers       personal data
  cleaning/    the codebook and what the cleaning counted
  models/      <arm>/cells.csv; <arm>/<fit>/model.rds, scores.rds (personal data), results.rds, results.xlsx, code_state.rds
  results/     the saved numbers of the scripts to come (aggregates)
  exhibits/    tables/, figures/, maps/: what goes into the slides and the paper
  deck/        the deck of every exhibit
  logs/        one log per script; no script writes its log yet
  check_results.txt
  quick/       models/ ... check_results.txt of a quick run
```

## Having a run checked

Claude Code has no access to the secure drive. To have a run checked, source `check_results.R` and share `check_results.txt`. It shows the sample flow, what the raw stage could not read, the rule of 95%, the reference values and, per arm, the cells, the fits (convergence, whether each was estimated on the experts who are in the sample now, whether any fit ended below a fit it nests, and the state of the code that made each fit: the commit, and whether the files of `R_paper/` were as committed, from `code_state.rds` beside the fit, "not recorded" for a fit made before that record existed), the answers and shares of the options, the coefficients and the standard deviations and correlations of the constants. `same_experts` says who the experts of a fit are, not what they answered: after a change to the cleaning, `06_estimate_models.R` estimates again the fits whose data changed. Counts and shares print as they are, however small (Max, 2026-12-04); the means and quartiles of the reference values rest on at least 10 answers, as `02_define_sample.R` stops before one would rest on fewer.

## Tests

On synthetic data only, in a session with `CLAUDECODE=1`, which reads and writes a temporary folder (`EES_SYNTHETIC_DIR`) in place of the secure drive:

```powershell
Rscript R_paper/tests/simulate_data.R     # invented data with the structure of the survey
Rscript R_paper/01_clean_data.R
Rscript R_paper/02_define_sample.R
Rscript R_paper/tests/test_pipeline.R
```

`tests/test_pipeline.R` checks, on cases planted in the synthetic data, that the cleaning and the sample do what they say, and that the two stops above stop.

`tests/test_paper_equivalence.R`, in the project's `tests/` folder, compares this folder with the scripts of December: the same cleaned data apart from the changes of 3 December 2026 and, on December's data and sample, the same regressors, formulas and inputs to mlogit. Its last part evaluates the likelihood once at December's estimates, on the regressors that this folder makes, and compares it with December's log-likelihood; for that it reads the saved results of December's models (`results.rds`, aggregates) and no saved model. It is the one file that reads both sets of scripts, it runs on the real data too (source it after `01_clean_data.R`; it prints PASS or FAIL and changes nothing), and it goes when the scripts of December do.

The estimation core (`functions/fit_mixed_logit.R`, `post_estimation.R`, `simulated_likelihood.R`, `compute_ames.R`) is a copy of `R/functions/` without a change; its tests are still those in the project's `tests/` folder. So are `checks.R`, `tables.R`, `figures.R`, `questionnaire.R` and `text_summary.R`. The last part of `tests/test_paper_equivalence.R` checks that every function file in both folders is still the same as its original, so that a fix in one reaches the other, also for a file copied later; `exhibits.R`, `frame.R` and `labels.R` were changed on purpose and are named there as such.

## Still to come

- the cleaning report of the paper, which saves the counts of what each cleaning rule did; for now the cleaning prints them to its log;
- `03_describe_sample.R`, `04_validate_survey.R`, `05_model_free.R`: the summary statistics, the validation of the survey and the analysis without a model;
- `07_house_effects.R`, `08_heterogeneity.R`, `09_explained.R`: the exhibits of the three research questions, from what `06_estimate_models.R` saved; with them the pooled test of the term for a house built in 2000 at 70 kWh on the sample of the paper, which is reported and decides nothing;
- `10_build_deck.R`: a deck of every exhibit, to flip through; `run_all.R`;
- the jackknife over experts (CV3) next to the cluster-robust sandwich (Max, 2026-12-04; the project README, "Changes to the protocol"), built with the exhibits of the research questions: for each expert one Newton step from the full estimate on the likelihood without that expert, from that expert's scores and that expert's part of the Hessian, so that no model is estimated again. `post_estimation()` sums the parts of the Hessian over the experts, so they are computed as it computes the Hessian, without the sum; its copy stays as it is, or changes in both folders, as the last part of `tests/test_paper_equivalence.R` requires. The text, the Wald tests of the research blocks and the Krinsky-Robb draws of the effects use the jackknife's variance, and the tables mark a coefficient that rests on fewer than 10 experts. Where one expert alone fills a cell, the coefficient has no estimate without that expert, which one step cannot show; what the jackknife reports there is set in the econometrics report before the paper's tests are computed;
- `docs/`: every econometric detail of what was done, the data contract, and the list of robustness checks. The econometrics report has a section on the jackknife (Max, 2026-12-04): why the sandwich can be too small with this many parameters per expert, the Newton step, its check against full re-estimations without a few experts, what it reports where one expert alone fills a cell, how to read the ratio of the two standard errors, and the effects' intervals from the sandwich as a check;
- the tests of the estimation core, moved here; the sections of `check_results.R` on the effects.

## Where decisions are recorded

Next to the code that implements them, with name and date. A choice marked "Claude's proposal, open" is not decided. The protocol for choosing the model is public in the project README ("How models are compared").
