# The scripts of the paper

This folder holds every script that produces something for the paper, and nothing else. It is being built in December 2026: the cleaning, the sample, the estimation and the check of a run are here (block 1), and so are the description of the sample, the validation of the survey, the analysis without a model and the deck of the exhibits (block 2); the exhibits of the three research questions follow (see "Still to come"). This README covers what exists. The scripts of the run of December 2026 stay in `R/` as they are.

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
| `01_clean_data.R` | from the raw exports to one row per person, through the steps in `cleaning/`; makes every data decision that does not depend on the sample | `data/survey_main.rds`, `vignettes_long.rds`, `experts.rds`, `vignettes.rds`; `cleaning/codebook.csv`, `unread_values.csv`, `price_rule.rds` (the median and the bounds of the stated prices) |
| `02_define_sample.R` | the sample, the answers, the values at which the models are centred and that fill a blank, the rule of 95% | `data/sample.rds`, `answers.rds`, `reference_values.rds`; `cleaning/sample_flow.rds` |
| `03_describe_sample.R` | the design, the sample flow, who the experts are, the two arms, the recommendations and how they move with each attribute, the experts' own practice, the response by profession | 12 exhibits, 14 numbers of the text |
| `04_validate_survey.R` | the response by mailing and by state, where people left the questionnaire, completers against break-offs, durations, the draw of the vignettes and its balance, the position of a vignette, which characteristics were answered, how the cleaning assigned the profession and treated the prices, the heat pumps of the experts' practice by state, the expected prices, the barriers and the customers' criteria | 18 exhibits, all for the appendix |
| `05_model_free.R` | the analysis without a model: the agreement of pairs of answers, the variance components of the answers, the region's part, the parts that the attributes and the characteristics explain, with a bootstrap over experts; the answers per expert against no differences between experts; the vignettes ranked by their share of heat pumps | 9 exhibits, 12 numbers; `results/model_free.rds` |
| `06_estimate_models.R` | for one arm per run: counts the experts behind each value of a characteristic × option and behind each side of a 0/1 term with one coefficient for all options, then estimates the five fits with their standard errors | `models/<arm>/cells.csv`, `models/<arm>/<fit>/model.rds`, `scores.rds`, `results.rds`, `results.xlsx` |
| `10_build_deck.R` | a deck of every exhibit that exists, one per slide, in the order of the paper, to flip through | `deck/paper_exhibits.pdf` |
| `check_results.R` | a text summary of the run with aggregates only, for someone without access to the secure drive | `check_results.txt` |

`03_describe_sample.R`, `04_validate_survey.R` and `05_model_free.R` need only the cleaned data and the sample, not the models, so they can run while `06_estimate_models.R` does; among themselves one after another, as each adds its rows to the same list of exhibits.

Three choices of 4 December 2026 shape the analysis without a model, all agreed by Max. First, the variance that the characteristics explain is corrected for the noise of their coefficients with the leave-one-out variance of Kline, Saggio and Sølvsten (2020). The robust variance used before was too small with about 40 characteristics, most of all in the smaller arm. Second, a share of the variance of the house or the expert effects, or a value corrected by a reliability, has Fieller's interval, which stays valid where the variance it divides by is near 0; the tables also show the standard deviations behind the shares. Fieller replaced the percentile intervals agreed that morning, which the noise added by each bootstrap replicate would have shifted. `tests/test_coverage.R` checks that they cover a known truth. Both parts compute their noise correction anew in each bootstrap replicate, for the experts it draws, as a bootstrap repeats the whole estimator (Claude's proposal for both parts after Max asked on 5 December 2026 that the problem of the correction held fixed be fixed; agreed by Max the same day). `tests/test_estimators.R` checks that the replicates centre on the estimate, where the estimate's correction held fixed would leave them above it by about the correction. The house part's correction keeps the variance clustered by expert, where the expert part's takes the leave-one-out variance: at the size of the arms the two differ by a few percent of the correction (the r-reviewer's estimate of 5 December 2026, not kept), which the econometrics report will state (see "Still to come"; Claude's recommendation, agreed by Max, 2026-12-05). Until then the house part held its correction fixed (agreed by Max, 2026-11-30), as the expert part did until the night before: held fixed, a replicate that draws an expert twice moved that expert's noise in the variance explained together with the variance of the expert effects, and with all characteristics Fieller's interval covered a true share of 50% in only 89% of the 100 data sets of `tests/test_coverage.R` as committed in eba168a, run on the code before that commit, against 99% with the correction computed anew. In the test of 5 December 2026, with 400 data sets per share, the intervals covered the share that the attributes explain in 99.2% and 99.5%, the share that all characteristics explain in 97.8% to 99.8%, and the share of the profession alone in 94.5% to 99.8%; the notes of 05 give these numbers and say where the intervals err on the wide side. The corrected correlation of `03_describe_sample.R` is unbounded wherever the corrected slope is, as both divide by the same reliability, and one above 1 in absolute value is marked. Third, the balance of the draw is tested first on what was asked before the vignettes, then on every characteristic, with p-values from 999 permutations and Holm over the levels; and two checks join those of the draw: whether pairs of vignettes are drawn together as often as a uniform draw implies, and whether an expert's vignettes share a level of an attribute as often as it implies, which the expert variance of `05_model_free.R` takes for granted. Each direction has a test of its own: houses alike more often than by chance would inflate the variance of the expert effects (r-reviewer, agreed by Max, 2026-12-05); houses alike less often would shrink it, so that the share of it that the characteristics explain would come out too large (Claude's recommendation, agreed by Max, 2026-12-05). The second test has little power, as six houses can share a level only a little less often than by chance. A 0/1 term of the balance test that only one expert has, or lacks, would make the F of every level rest on that expert. Asked before the vignettes, it stops `04_validate_survey.R` before the test and is named; in the test on all characteristics, where it can be a fuel's dummy for a rise, a fall or a blank, it is left out and named in the note; the models give such dummies one coefficient for all options, the rises and falls pooled over the fuels, and `06_estimate_models.R` counts the cells of those terms. `04_validate_survey.R` and `05_model_free.R` take some minutes each, for their permutations and bootstrap.

Two stops protect the models. `02_define_sample.R` stops if the rule of 95% gives another verdict than the list of 28 November 2026, so that no run changes the model by itself. `06_estimate_models.R` stops before any estimation if nobody with some value of a characteristic ever chose some option, as that coefficient would have no finite estimate; it names the cell. Since 5 December 2026 it also counts the cells of each 0/1 term that has one coefficient for all options (each fuel's dummies for a blank price and a blank expected change, and the three dummies of the expected change): among the decisions where the term differs between the options, the experts who ever chose an option where it is 1, and those who ever chose one where it is 0; an empty side has no finite estimate either, and `fit_mixed_logit()` sees only some of these cases (r-reviewer, agreed by Max, 2026-12-05). If it stops at such a term, the researchers decide what to do with it; the recommendation, agreed by Max on 5 December 2026, is to merge that fuel's dummy with another or to drop it, and to record the change in the project README. The rule agreed for such a cell (Max, 2026-12-03) is to fix that one coefficient at 0 and to stop only if the cell is at a base value or more than one characteristic is hit. Fixing a coefficient is not built yet, so for now the run stops at every empty cell, and no fit of the arm is estimated, `house` included (Claude's proposal, agreed by Max, 2026-12-04).

## The exhibits

Each script that writes a table, a figure or a map adds one row per file to `exhibits/exhibits.csv`: its id, the part of the paper (the data and the survey, or one of the three questions), whether it is meant for the main text or the appendix, its caption, and the state of the code that wrote it: when, the commit, and whether the files of `R_paper/` and `renv.lock` were as committed ("as committed", "changed", or "unknown" where git could not be asked). A script replaces its own rows each time it runs and deletes its files that it no longer writes, so the list is always that of the current code. A number that the text quotes is a LaTeX macro in `exhibits/numbers.tex`, written by the script that computes it, so that no number is typed by hand.

`10_build_deck.R` builds the deck from the list alone: a slide that names, per script, when it wrote its exhibits, the commit and whether the code was as committed; then the main text part by part, the appendix in the same order, one exhibit per slide; and a last slide that names any listed exhibit whose file is missing. It can be built after any single script, so its exhibits may come from different runs: the slide on the code says which. Block 2 lists 39 exhibits, 12 of them for the main text; which of them the paper keeps is decided on the deck.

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

# The exhibits without a model, one after another
Rscript R_paper/03_describe_sample.R
Rscript R_paper/04_validate_survey.R
Rscript R_paper/05_model_free.R
Rscript R_paper/10_build_deck.R

# The two arms at the same time, each in its own window with half the cores
$env:EES_N_WORKERS = "4"; Rscript R_paper/06_estimate_models.R fw
$env:EES_N_WORKERS = "4"; Rscript R_paper/06_estimate_models.R nofw

Rscript R_paper/check_results.R
```

`04_validate_survey.R` reads `cleaning/price_rule.rds`, which `01_clean_data.R` writes since 4 December 2026; after a cleaning older than that, `01_clean_data.R` and `02_define_sample.R` run again first. The rules of the cleaning did not change, only what it saves.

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
  results/     the saved numbers of the scripts (aggregates): model_free.rds, with the state of the code
  exhibits/    tables/, figures/, maps/: what goes into the slides and the paper;
               exhibits.csv, the list of them; numbers.tex and numbers.csv
  deck/        paper_exhibits.pdf, the deck of every exhibit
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
Rscript R_paper/tests/test_pipeline.R     # runs 03, 04, 05 and 10 itself
Rscript R_paper/tests/test_estimators.R
Rscript R_paper/tests/test_coverage.R     # 34 minutes on four R sessions; when an interval method changes
```

`tests/test_pipeline.R` checks, on cases planted in the synthetic data, that the cleaning and the sample do what they say, and that the two stops above stop, `06_estimate_models.R` both at an empty cell of a characteristic and at an empty side of a 0/1 term with one coefficient for all options (one expert of arm nofw alone without a price of electricity, who recommends only the gas heating). It then runs 03, 04, 05 and `10_build_deck.R` and checks that each lists exactly its exhibits and numbers, that every listed exhibit has a file of this run and records the state of the code, that the deck shows them all, and that the expert part of 05 counts the blanks it fills as `sample.rds` has them. Last, on a copy in which one expert got a vignette twice and another skipped one, it checks that the counters of the draw in `04_validate_survey.R` show each of them and that `05_model_free.R` stops, as an expert who answered a house twice would pair with themselves; on the same copy, 60 experts were given the same six houses of one heat demand, as a draw that got stuck would give them, which both tests of the pairs of vignettes must reject, while 12 experts of arm nofw were each given six different houses of one heat demand, which only the test of levels shared more often must reject, and one expert alone expects district heating to get cheaper, a term that `04_validate_survey.R` must leave out of the test on all characteristics and name; and, on a copy in which one expert alone has a service area of up to 100 km, a term asked before the vignettes, that `04_validate_survey.R` stops before the balance test and names that term, as the F of every level would rest on that expert. On that copy, 30 experts of arm nofw were each given six houses that split every attribute evenly, as a design in balanced blocks would give them, which only the test of levels shared less often must reject.

`tests/test_estimators.R` checks each estimator against a value computed by hand or one that a simulation knows. For the analysis without a model: the agreement of pairs of answers and its baselines on four experts by hand, also under the weights of a bootstrap replicate and for the seven answers as registered; the answers per expert without differences between experts on three experts by hand; Fieller's interval by hand; on answers simulated with known variances, the variance components, kappa, the region's part, the excess variance of the answers per expert (30 times the variance of the expert effects) and the variance that the attributes and the characteristics explain, less its noise; the same where the attributes and the characteristics explain nothing, and the region's part where there is none, in the districts of the synthetic experts with their few experts each, at the size of each arm, where the robust variance that the expert part used before is shown to fail at the size of the smaller arm; an expert alone in a level of a characteristic, whom the noise correction counts; and the noise corrections of both parts in a bootstrap replicate, computed a second way with the replicate written out as rows: the expert part's from refits without each expert, with the expert alone drawn twice and with an expert who is alone in a level only in the replicate, and the house part's from the regression of the answers with a variance clustered by expert; the house part's also at equal weights against fixest's clustered variance, from which it was computed until 5 December 2026; that the replicate takes both off; and that the replicates of both parts centre on the estimate, where the estimate's correction held fixed would not (project profile, 5 December 2026). Block 3 adds the measures of the tastes and one effect computed by hand.

`tests/test_coverage.R` checks that Fieller's intervals cover a known truth at the size of the smaller arm, as they replaced intervals agreed before (project profile, 4 December 2026): the shares of `05_model_free.R` (the part of the house effects that the attributes explain, the parts of the expert effects that the characteristics and the profession explain, and the district's and the state's part) on 400 simulated data sets of each of four kinds, and the corrected slope and correlation of `03_describe_sample.R` on 400. Each data set draws its experts with replacement from the synthetic arm with district heating, as the bootstrap takes them, and seeds its own data and its own bootstrap. Each kind has large effects where its own measures are checked; the fourth has a rare option that a few experts name again and again, as an option with few recommendations may look on the real data (the redraw of the experts and the fourth kind: Claude's proposals, agreed by Max on 5 December 2026). A check passes if at least 92% of its 400 intervals cover the truth, so that an interval that covers in 90% fails with a chance of 0.90 and a valid 95% interval passes with 0.996 (project profile, 5 December 2026), and if at least half of the data sets have a bounded interval, as an unbounded one covers whatever the truth (the second condition: Claude's proposal of 4 December 2026, agreed by Max on 5 December). The data sets run on `N_WORKERS` R sessions; with four the test took 34 minutes, so it runs when an interval method changes, not with every run.

`tests/test_paper_equivalence.R`, in the project's `tests/` folder, compares this folder with the scripts of December: the same cleaned data apart from the changes of 3 December 2026 and, on December's data and sample, the same regressors, formulas and inputs to mlogit. Its last part evaluates the likelihood once at December's estimates, on the regressors that this folder makes, and compares it with December's log-likelihood; for that it reads the saved results of December's models (`results.rds`, aggregates) and no saved model. It is the one file that reads both sets of scripts, it runs on the real data too (source it after `01_clean_data.R`; it prints PASS or FAIL and changes nothing), and it goes when the scripts of December do.

The estimation core (`functions/fit_mixed_logit.R`, `post_estimation.R`, `simulated_likelihood.R`, `compute_ames.R`) is a copy of `R/functions/` without a change; its tests are still those in the project's `tests/` folder. So are `checks.R`, `tables.R`, `figures.R`, `questionnaire.R` and `text_summary.R`. The last part of `tests/test_paper_equivalence.R` checks that every function file in both folders is still the same as its original, so that a fix in one reaches the other, also for a file copied later; `exhibits.R`, `frame.R` and `labels.R` were changed on purpose and are named there as such.

## Still to come

- the cleaning report of the paper, which saves the counts of what each cleaning rule did; for now the cleaning prints them to its log;
- `07_house_effects.R`, `08_heterogeneity.R`, `09_explained.R` (block 3): the exhibits of the three research questions, from what `06_estimate_models.R` saved; with them the pooled test of the term for a house built in 2000 at 70 kWh on the sample of the paper, which is reported and decides nothing; `run_all.R`;
- with block 3, a section of `check_results.R` that prints, per fit, the coefficients with the largest ratio of the sandwich's to the model-based standard error, next to the jackknife's (Claude's recommendation, agreed by Max, 2026-12-04): in the full run of 4 December the inflation of the quick run's sandwich in arm nofw was gone, and a residue remained only in coefficients that rest on thin cells. A refit with 5,000 draws stays the check of pass 2;
- the jackknife over experts (CV3) next to the cluster-robust sandwich (Max, 2026-12-04; the project README, "Changes to the protocol"), built with the exhibits of the research questions: for each expert one Newton step from the full estimate on the likelihood without that expert, from that expert's scores and that expert's part of the Hessian, so that no model is estimated again. `post_estimation()` sums the parts of the Hessian over the experts, so they are computed as it computes the Hessian, without the sum; its copy stays as it is, or changes in both folders, as the last part of `tests/test_paper_equivalence.R` requires. The text, the Wald tests of the research blocks and the Krinsky-Robb draws of the effects use the jackknife's variance, and the tables mark a coefficient that rests on fewer than 10 experts. Where one expert alone fills a cell, the coefficient has no estimate without that expert, which one step cannot show; what the jackknife reports there is set in the econometrics report before the paper's tests are computed;
- `docs/`: every econometric detail of what was done, the data contract, and the list of robustness checks. The econometrics report has a section on the jackknife (Max, 2026-12-04): why the sandwich can be too small with this many parameters per expert, the Newton step, its check against full re-estimations without a few experts, what it reports where one expert alone fills a cell, how to read the ratio of the two standard errors, and the effects' intervals from the sandwich as a check. It also says why the house part of `05_model_free.R` corrects with the variance clustered by expert and the expert part with the leave-one-out variance, and by how much the two differ at the size of the arms (Max, 2026-12-05);
- the tests of the estimation core, moved here; the sections of `check_results.R` on the effects.

## Where decisions are recorded

Next to the code that implements them, with name and date. A choice marked "Claude's proposal, open" is not decided. The protocol for choosing the model is public in the project README ("How models are compared").
