# Energy experts survey: cleaning, summary statistics, mixed logit models

A survey of heating experts (energy advisers, HVAC installers, chimney sweeps) in Germany, twelve
mailing waves. Each expert sees six vignettes of a household and its heating system and recommends a heating technology. This repository holds the code from the raw LimeSurvey exports to the estimated models. It holds no data and no results.

**Two sets of scripts.** `R/`, which this README describes, holds the run of December 2026. `R_paper/` is being built since 2026-12-03: every script that produces something for the paper, and nothing else, on one sample and with two models; it is self-contained and has its own `R_paper/README.md`. The protocol under "How models are compared" holds for both.

## Where everything lives

All paths are built in `config.R` from two roots, which each machine sets in a git-ignored `config.local.R` in the project root: `SECURE_DIR`, the survey's folder on the secure drive (`.../wave_1_2026`), and `DROPBOX_DIR`, the Dropbox folder that holds `public_data_dropbox/`. Nothing else differs between machines.

```r
SECURE_DIR <- "I:/.../energy_experts_survey/wave_1_2026"
DROPBOX_DIR <- "C:/Users/<you>/Dropbox/Heating Transition/analysis_survey"
```

`SECURE_DIR` holds `260909_raw_energy_expert_survey_data/` (the raw exports, with `limesurvey-syntax/`), `260909_cleaned_energy_expert_survey_data/`, `260915_scraped_data/` (the sampling frame), `BAFA/` (BAFA's funded heating systems, `docs/data_notes.md`), `census/` (the census of 2022's buildings by region) and `output/`.

| | Holds | Shared with |
|---|---|---|
| **Secure drive** | raw exports, cleaned data, sampling frame, BAFA's funded heating systems, and all output, as fitted models contain the data | the project team on the drive; personal data |
| **Dropbox** | non-sensitive inputs in `public_data_dropbox/`: design matrix, batch overview, geodata, degree days | the coauthors |
| **This folder** | code only | everyone, through GitHub |

```text
wave_1_2026/output/                  on the secure drive
  cleaning/                          cleaning_report.xlsx, codebook
  full_sample/summary_statistics/    everyone who started: all summary statistics, with response rates
  main_sample/summary_statistics/    the experts of the models, both arms: the sample the paper describes
  district_heating/                  one folder per estimation script
    summary_statistics/              tables/  figures/  maps/  summary_statistics.pdf, this arm's sample
    heterogeneity/                   R/run_heterogeneity.R: the measures of R1 and R2
    m4pe/                            model.rds  results.rds  results.xlsx
    m6pe/                            one folder per model
    model_comparison/                model_comparison.xlsx  model_comparison.rds
    run_info.rds                     the sample, arm and outcomes, for R/run_output.R
  no_district_heating/               the same
  district_heating_grouped/          the same, with gas and oil as one outcome: the main run
  no_district_heating_grouped/       the same
  exhibits/                          R/run_output.R: the exhibits of the models for the paper
    district_heating_grouped/        tables/  figures/  maps/  exhibits.pdf, one folder per run
    across_runs/                     the arms side by side; gas and oil as one outcome or apart
    numbers.tex                      the numbers the text quotes, as LaTeX macros
```

## How to run

```r
renv::restore()                                  # once per computer
source("R/run_cleaning.R")                       # raw exports to experts.rds, vignettes.rds, the report
source("tests/selftest.R")                       # checks on the result
source("R/check_cleaning.R")                     # counts of what the cleaning did, to share for checking
source("R/run_summary_statistics.R")             # the full sample, with response rates, and the main sample
source("R/estimation/district_heating_grouped.R")     # main run, arm fw: sample, summary statistics, models, comparison
source("R/estimation/no_district_heating_grouped.R")  # main run, arm nofw
source("R/run_pooled_tests.R")                   # the tests of both arms pooled: whether year × demand enters
source("R/estimation/district_heating.R")        # the registered choice set, gas and oil heating apart, arm fw
source("R/estimation/no_district_heating.R")     # the same for arm nofw
source("R/run_heterogeneity.R")                  # the measures of R1 and R2, from the saved models
source("R/run_output.R")                         # the exhibits of the models: tables, figures, maps, decks
source("R/check_results.R")                      # a text summary of every run, to share for checking
```

**The run of December 2026** (selection note, section 5; Max, 2026-11-28) goes in two passes, set by `run_pass` at the top of the two grouped scripts, so that each pass can be started on its own:

1. **Pass 1.** Start both grouped scripts at once, each in an R session of its own with about half the cores: in PowerShell, `$env:EES_N_WORKERS = "4"` before `Rscript R/estimation/district_heating_grouped.R`, and the same in a second window for `no_district_heating_grouped.R`. The fits use one core each, so two scripts at once use the computer better than one after the other. When both are done, `Rscript R/run_pooled_tests.R`: it prints whether year × demand enters the main model of both arms, and saves the verdict to `pooled_tests/`.
2. **Pass 2.** Once no script runs, set `run_pass <- 2` in both grouped scripts and start them as in pass 1, then the two ungrouped scripts, which belong to pass 2 only. A script of pass 2 stops if the pooled test is missing, or was made on other estimates than its folder holds. When both grouped scripts are done, `R/run_pooled_tests.R` again, for the pooled test of the slope model.

`EES_N_WORKERS` sets the R sessions for the Hessian, the Krinsky-Robb draws, the effects and the folds of one R session, without editing `config.R`; the cross-validation uses at most four.

`R/check_results.R` writes `check_results.txt` to the output folder: for every estimation folder it finds, each model's formula, fit, convergence and coefficients, the comparison, and every set of effects with its checks, side by side. It needs no change when the estimation scripts change. It prints aggregates only, never an answer, a text or an ID, so the file can be shared with someone who has no access to the secure drive. Counts and shares print as they are, however few experts are behind them (Max, 2026-12-04; until then such a number printed as `<10`). A probability or an effect averaged over fewer than 10 observed experts (a state, an answer) is a mean of the model's predictions, not a count or a share, so it still prints as `<10` and enters no comparison.

`R/check_cleaning.R` writes `check_cleaning.txt` to the output folder, a second file of that kind (Max, 2026-12-03). It reads the cleaned data as they are and changes nothing. It counts what the code of the cleaning cannot show: experts without an arm or with fewer than six answers, what the cut of the employees and the rules for the prices removed, the texts behind "Keine Empfehlung" by the technologies they name, repeat attempts, and, for each characteristic of the main model with a coefficient per option, the experts with each of its values who ever chose each option. "The sample" in it is the sample of the paper: completed, with a profession and a district (NUTS 3). It prints counts only, never an answer, a text or an ID, each count as it is, however small (Max, 2026-12-04; until then a count behind which fewer than 10 experts stood printed as `<10`).

`R/run_output.R` writes the exhibits of the models for the paper to `exhibits/` in the output folder. For every estimation folder these are the tables, figures and maps of each model and of the models compared; across the folders, the arms side by side. Each folder has a deck, `exhibits.pdf`, to check them. The script reads only what the estimation scripts saved, so it takes minutes, and a run with nothing changed writes nothing. Its settings at the top say which runs are the main ones, which model is the main specification, which models to compare and which numbers the text quotes. It finds the rest itself; a new term or effect only needs its label in `R/functions/labels.R`. It shows every coefficient, effect and probability, however few experts are behind it, and the exhibits and decks may go to the coauthors and into the paper as they are (Max, 2026-11-24); `check_results.txt` keeps it for the probabilities and effects averaged over the observed experts (above). See `docs/results_contract.md`, "The output script".

Open `energy_expert_survey.Rproj` first, or run `Rscript <file>` from this folder. Requires R 4.6.2. The decks need `pdflatex` (MiKTeX) on R's PATH: if `Sys.which("pdflatex")` is empty, the run skips them with a message, and the rest runs. A re-run reloads every model, result and set of summary statistics whose inputs have not changed, so changing one model re-estimates that model only.

**A first run to see that everything runs:** set `QUICK_RUN <- TRUE` in `config.R`. The models then use 100 draws, the AMEs 1,000 and Krinsky-Robb 200, nothing is cross-validated, and everything goes to `output_quick/`, so that it is never taken for the real output. Set it back to `FALSE` for the real run, which estimates every model again. To make a quick run while a full run is going, do not edit `config.R`: the full run's next script would read it when it starts. Start a second R session with the environment variable `EES_QUICK_RUN=1` instead (in PowerShell `$env:EES_QUICK_RUN = "1"` before `Rscript`). The run of December 2026 cross-validates the four models of pass 1, which adds five estimations per model; on four sessions that is several hours per script.

## An estimation script is yours to edit

There is one script per data set in `R/estimation/`. Each goes through the same steps in plain sight:

1. **The sample.** Load the cleaned data, one `filter()` per step, and save `run_info.rds`, which tells the output script what the run is.
2. **Summary statistics** of exactly that sample.
3. **`make_regressors()`**, one function that turns source variables into regressors. The same function builds the data and the states of the AMEs, so nothing is coded twice.
4. **The reference state and the effects**: `at_neutral`, the households, the lists of `changes` and the populations, in the source variables.
5. **The models.** You write the lists of terms once, those with one coefficient for all technologies and those with one per technology; `mixed_logit_formula()` makes each model's formula from them, and `fit_mixed_logit()` and `post_estimation()` estimate it. The research terms of the main model enter if the cleaning found them available (step 06, section 15), so a script does not choose them. The grouped scripts run the models of their pass (`run_pass`, "How to run").
6. **The effects of every model**: one loop calls `compute_ames()` for each set of effects of each model (`sets_of_model`), with the changes of that model's terms (`changes_of_model`); then the main model's probabilities by state, for the maps (`observed_states`).
7. **`compare_models()`** at the end.

To add a variable: one line in `make_regressors()`, its column in a list of terms, its reference value in `at_neutral`, and, for a variable of the expert, its name in `expert_variables`, which both populations carry. Its effect is a change in one of the lists, and that list goes into `changes_of_model` for every model that has the term. Models that do not use it stay loaded. To study another sample: copy a script and change its filters and its folder name.

A variant of a script carries a suffix, writes to its own folder and keeps the sample label of its data set (Max, 2026-11-12). The variants so far, `*_grouped.R`, group the outcomes (Max, 2026-11-14): the gas and the oil heating are one outcome, `Gas- oder Ölheizung`, priced by gas, as oil is recommended too rarely for a coefficient of its own on every term. The grouping happens in the script; `vig_rec` stays as it is. Since 2026-11-16 the grouped scripts are the main run in both arms, and the ungrouped scripts are kept (Max, 2026-11-16). In the quick run on the real data, the random constants of the gas and the oil heating were almost perfectly correlated in arm fw. Grouping them also gives both arms the same outcomes. The grouped and the ungrouped models have different outcomes, so `compare_models()` cannot compare the two: they compare only descriptively, through the effects on the outcomes they share. In the ungrouped scripts, the effect on the gas heating plus that on the oil heating is the effect on the two together.

| Function | What it does |
|---|---|
| `fit_mixed_logit()` | Estimates your formula with `mlogit`. Keeps the fixes that a direct call would miss: the order of the random constants, starting values from a nested model, Halton primes by group, the restart after code 2 or 3 (code 2 since 2026-11-15, as it can stop below the maximum), the re-evaluation at code 2. Stops before estimating, and names the term, if a term has missing values or no finite estimate |
| `post_estimation()` | Standard errors clustered by expert, Krinsky-Robb draws, standard deviations and correlations of the constants, fit and diagnostics. Writes `results.rds` and `results.xlsx` |
| `compute_ames()` | The change in every probability for any change, of attributes or covariates, for any profile, with Krinsky-Robb standard errors and percentile intervals: at one reference expert, or averaged over the observed experts or their answers (`population`), at any reference vignette (`at`). Four kinds of effect, one function: `docs/results_contract.md` |
| `compare_models()` | The protocol below. Writes `model_comparison.xlsx`, in `model_comparison/` or the folder named, with the weights of every robust test |
| `pool_tests()` | The robust LR tests of both arms pooled into one, with the weights of both; `R/run_pooled_tests.R` calls it |
| `run_summary_statistics()` | All tables, figures and maps of a sample, and the deck |

`results.xlsx` starts with the sheets to read: overview and fit, coefficients by technology, standard
deviations and correlations of the constants, then one sheet `ame_<name>` per set of effects, the main set (`observed_reference`, `MAIN_AMES` in `config.R`) first: the probabilities at the baseline in %, then every effect in percentage points with its Krinsky-Robb standard error and 95% interval, with filters. The long sheets with every digit follow, with grey tabs. The fields of `results.rds` are in `docs/results_contract.md`, so that later scripts can build any table or figure from them.

On a model with 113 parameters and 1,500 simulated experts, on an 8-core laptop, a Hessian takes at most about 11 minutes, against about 2 hours before, and all AMEs of a model at a reference expert about a minute; the effects over the observed experts take about 125 times as long as in a quick run, some hours per set (per 1,000 experts about 1.5 to 3 hours on eight sessions at 5,000 prediction draws, `docs/results_contract.md`). The main set of every model uses 5,000 prediction draws, the other households and the answers 1,000 (`N_DRAWS_PREDICTION_OTHER`), which together take about a quarter of the time, and less since the households lost the attribute changes (2026-11-16). With four models per script, a full run of both scripts was estimated at about 25 hours on eight sessions. With the eight steps of the covariates (12 models in arm fw, 11 in nofw), the effects alone take about five times as long, scaled from the synthetic runs, so a full run takes several days; none of this is measured on the real data yet. The two `*_grouped.R` scripts, the main run since 2026-11-16, take roughly two thirds of that, by their parameters ((4pe) has 90 instead of 111 in arm fw, 70 instead of 90 in nofw) and one outcome fewer; running the ungrouped scripts as well adds the full amount. Both are estimates, not measured. `mlogit()` itself takes as long as it takes. Lower `N_WORKERS` in `config.R` if something else runs on the computer. The cross-validation runs on four sessions, as a fold of (6pe) needs an estimated 3 to 4 GB per session.

## How models are compared

**The protocol of 2026-11-28** (Max), for the run of December 2026, recorded here before that run so that the public repository dates it. The pre-registration (AsPredicted #291609, 18 May 2026) fixes the model. R1 asks how much the experts differ: a mixed logit with the household's attributes and correlated random constants and no characteristic of the expert, not even the profession, whose variances and covariances of the constants are the answer. R2 asks which characteristics explain it: the same model plus "the set of comprehensively available characteristics", and the variance of the constants that is left is the heterogeneity they do not explain. So the main model is the R2 model. The registration defines its characteristics by a rule, not by a list, so the list is written down below, before the run. One specification choice is left to a test fixed in advance; every other test is reported and chooses nothing.

**The terms of the main model, by rule and argument, not by tests.** A question is a candidate if it is a characteristic of the expert or the firm, what distinguishes two experts before either looks at a house: who they are, the firm and its market, the preferences over risk and time, the heating at home, and the prices they face and expect. A candidate enters if it was asked of every expert, not routed, and answered by at least 95% of the completers in each arm. This is judged once, in the cleaning, on all completers of each arm, not on a sample that already requires the variable (`R/cleaning/06_experts_vignettes.R`, section 15, and the sheet `availability` of the cleaning report), and the estimation scripts read which candidates pass, so that no script chooses. Not candidates: the expert's own assessments of the technologies (Q19) and of what customers want (Q28), and what the expert did (the heat pump share of Q10b and Q11b). They are other expressions of the leaning that the random constants measure, or its outcome, so in the model they would explain the heterogeneity by restating it, a "bad control" (Angrist and Pischke 2009, sec. 3.2.3). The time and risk preferences pass the rule, but they stay out of the main model until their staircases are checked on the data before the run (Max, 2026-11-28).

| Question | Verdict | Coding |
|---|---|---|
| Q2 category of the firm | in | the profession, three groups |
| Q0a owner or managing director | in, if available | one dummy |
| Q3 employees | in, if available | log of 1 + employees |
| Q4 revenue | out | a second measure of the firm's size; one measure per concept |
| Q6 service area | in, if available | distance bands, "nationwide" joined with "up to 100 km", as the soft launch had no "nationwide"; "offers none" and "other" count as blanks |
| Q7 main customer groups | in, if available | private households ranked first (the paper's models: another group ranked first, "Changes to the protocol", 2026-12-06) |
| Q15 energy prices | in | each technology's own log price, with the dummies for a blank price |
| Q17 expected price change | in | four answer categories |
| Q18 carbon price known | in, if available (out of the paper's models: "Changes to the protocol", 2026-12-04) | one dummy: has heard of the carbon price on heating fuels |
| Q18b the carbon price's current level | out | asked only if Q18 is yes; it asks for the current level, which is in the gas and oil prices of Q15 (Claude's correction, agreed by Max, 2026-11-30) |
| time and risk preferences (staircases) | a reference model | the staircase scores |
| Q19a to c barriers, Q28 customers' criteria | out; a reference model | the number of barriers ticked for each kind of heating; the kind of the criterion ranked first: a cost, a technical one, or future-proof (which criterion is which kind: Claude's proposal, open) |
| Q20 heating at home | in | four groups (the paper's models: three, "other or not stated" with gas or oil, "Changes to the protocol", 2026-12-06) |
| Q21 year of birth | in | age |
| Q22 highest degree | in, if available | a university degree against vocational training (no degree, an apprenticeship, a master craftsman or technician), one dummy; free text that cannot be mapped counts as a blank (Max, 2026-11-29; until then three groups, but an apprenticeship or no degree held about 1% of the completers in arm fw and 2% in nofw) |
| Q23 year training was completed | in | years since training |
| Q24 continuing education | in | a course on heat pumps in the last three years |
| Q0 postcode | not a characteristic | place enters as heating degree days, a control beyond the registration |
| Q6a district heating in the area | not a characteristic | it defines the arm |
| Q0b, Q8, Q10a, Q10b, Q11b, Q11c, Q24a | out | routed, so not asked of every expert |

Every inclusion is tested, but no test removes one: dropping a term because its test fails would decide R2's answer with the test that reports it, and the terms kept would look more important than they are (Leeb and Pötscher 2005). Codings are fixed by argument, as a coding chosen by a test pre-tests the term, and they are as compact as the argument allows, as each column costs one coefficient per technology. A blank in a research term is set to its arm's mean, a dummy to its share, each dummy of a category to the share of its level, so that R1 and the main model keep every completer with a profession (Claude's proposal, agreed by Max, 2026-11-28); the rules for a blank that existed stay (the heating at home "not stated", a blank course counted as no, the dummies for a blank price or expectation). The heat pumps BAFA funded at the expert's postcode, like the heat pump share, are partly what the experts there recommended, so they validate the vignettes rather than enter the main model. The prices enter with one coefficient on each technology's own log price, where the registered form has one per technology: a deviation, declared as such.

**The one test: year × demand.** The design leaves out combinations of construction year and heat demand, so their interaction is a specification choice the registration does not cover. It enters the main model of both arms if, and only if:

0. the main model and the main model + year × demand are valid maxima in both arms, on the same sample and draws: a scaled gradient g'H⁻¹g of at most 0.1 (one more Newton step would add at most about 0.05 log points), a condition number of the Hessian of at most 10⁸, and a log-likelihood at least that of every model of the folder it nests. Convergence and a positive definite Hessian are already enforced when a model is fitted;
1. the cluster-robust likelihood-ratio test, pooled over the two arms, rejects the main model at 5%.

The arms are independent samples, so the statistic of "irrelevant in both arms" is LR_fw + LR_nofw, and its null distribution the sum of weighted χ²(1) with the weights of both arms: the eigenvalues of (RH⁻¹R')⁻¹(RVR'), with H the Hessian, V the cluster-robust sandwich and R the derivative of the restrictions (Kent 1982; Vuong 1989, Theorem 3.3; White 1982). If the model were correctly specified, every weight would be 1 and this the χ²(df). The p-value is the share of 10⁶ simulated draws at or above the pooled LR. One decision on the evidence of both arms: adopting the term where either arm rejects would need a correction for two tests, and adopting it only where both reject would rarely let it in in the smaller arm. The test alone decides, as its error rate is known; with one choice there is no correction for multiple tests. The simulation noise of the LR is its standard deviation over 12 sets of randomly shifted Halton draws (Train 2009, ch. 9); for the pooled test the two arms' standard deviations add in squares, and a pooled LR within two of them of the critical value is flagged. `compare_models()` saves the weights of each test (sheet `robust_weights`), and `pool_tests()` pools them: `R/run_pooled_tests.R`, after pass 1 of both arms. The main model is reported both with and without the term, as inference after a data-driven choice is distorted, if little with one choice (Leeb and Pötscher 2005).

**Reported, not deciding.** Each has a purpose of its own; none changes the main model.

- **Cross-validation by expert**, for R1, R1 + year × demand, the main model and the main model + year × demand of the grouped scripts: 5 folds within each group, the same for every model, each fold estimated from the full-sample estimates, each held-out expert scored by the log of the simulated probability of their whole sequence of answers. It is the direct check of overfitting. It does not decide, as it is strict: for terms that are truly 0, the larger model's expected gain out of sample is about −0.625 df log points with 5 folds (Stone 1977). The profile's "every model is cross-validated" (Max, 2026-11-09) dates from when it was a gate; since 2026-11-28 only these four are (Max).
- **The check of A4**, the same covariance matrix of the random constants in the three professions: the robust LR test of the main model against the same model with one matrix per profession, at 5%, outside the rule and without cross-validation (after the slides of 14 December).
- **The Wald tests of the research blocks** in the main model, cluster-robust, W = θ'V⁻¹θ against χ²(df), with Holm (1979) within each research question: the characteristics, for R2, each its own block; the prices and the expectations; the household's attributes, each its own block. `compare_models()` makes them in the main model with and without year × demand, so that they exist for the final one (sheet `block_tests`, `p_holm`).
- **The slope model**: the final main model plus every attribute × profession interaction, tested against the final main model with the robust LR test, in each arm and pooled as above. It answers a research question, whether the professions react differently to the same house, so its test is a result, not a choice.
- **Three reference models**: the final main model plus the heat pumps BAFA funded at the expert's postcode on applications of 2021 to 2023 (`docs/data_notes.md`), plus the time and risk preferences, or plus the barriers and the customers' criteria, each with the Wald test of its block. They show how much of what the main model leaves unexplained lines up with those terms. The main model stays as it is, whatever they show: if they moved terms into it, its characteristics would again be chosen by tests, in two steps.
- **The registered choice set**, R1 and the main model with gas and oil apart (the ungrouped scripts), whose headline numbers stand next to the grouped ones; and **the registered robustness check**, the final main model without the fastest and the slowest 5% of the time on the vignettes, within each arm.

**The models of the run of December 2026** (Max, 2026-11-28), per arm; "final" means with year × demand if the test adopts it.

| Model | Scripts | Pass | Sets of effects | Cross-validated |
|---|---|---|---|---|
| `r1`: R1, the attributes and the random constants | grouped | 1 | every set that applies | yes |
| `r1_yd`: R1 + year × demand | grouped | 1 | the main set; every set that applies in pass 2, if adopted | yes |
| `r2`: the main model, the registered R2 | grouped | 1 | every set | yes |
| `r2_yd`: the main model + year × demand | grouped | 1 | the main set; every set in pass 2, if adopted | yes |
| `r2_slopes`: final main + attribute × profession | grouped | 2 | the main set | no |
| `r2_bafa`, `r2_preferences`, `r2_views`: the reference models | grouped | 2 | the main set | no |
| `r2_trimmed`: final main without the fastest and slowest 5% | grouped | 2 | the main set | no |
| final `r1` and final `r2`, with gas and oil apart | ungrouped | 2 | R1 every set that applies; the main model the main set | no |
| final main with covariances by group (A4) | grouped | after the slides | the main set | no |

The names `r1` and `r2` and their variants are Max's (2026-11-28). R1 has no term of the expert, so the sets at the other households do not apply to it. R1 and the main model share the sample, the draws and the attributes, so that the share of R1's variance that the characteristics explain compares like with like. The models of the full run, (4) to (4pe)_8, `m4pe_s` and (6pe) in arm fw, stay saved in their folders and are not estimated again (Max, 2026-11-26); they stand on the full run's sample, which required age and the year of training. `compare_models()` runs with `rule = "none"` in this run: it computes and reports every measure of the first rule below, writes "not deciding" as its proposal, and writes to `comparison_pass_1/` and `comparison_pass_2/`, so that the first rule's `model_comparison/` stays as it was read. A change to the protocol is recorded here, with name and date.

**Changes to the protocol.**

On 2026-12-02 (Max), after the results of the run of December 2026 had been read: the paper stands on one sample for every exhibit, the experts who completed the questionnaire, have a profession, and have a district, the NUTS 3 region of their postcode. The models of December stand on every completer of an arm with a profession, 2,543 experts. The district leaves out about 50 of them, who gave no usable postcode or one that Eurostat's list does not hold (mostly P.O. boxes and large customers), and who had the mean of the heating degree days in December's models. The reason does not come from an estimate: the degree days, the maps and the tables of the sample then describe the same experts as the models. December's models stay saved, so that the paper can say what the requirement changes.

On 2026-12-03 (Max): the two models of the paper, R1 and the main model, hold year × demand, as the test above adopted the term on 30 November 2026, on December's sample. On the paper's sample the pooled test is computed again and reported, but it decides nothing: a second test on a sample defined later would be a second chance at the choice. Both models are also estimated without the term and reported, as promised above.

On 2026-12-03 (Max), with the scripts of the paper (`R_paper/`), before any of its models was estimated, four points of how the rules above are applied:

1. The sample of the paper also requires an arm of the experiment and at least one answered vignette. The questionnaire required both of a completer, so this is expected to leave out nobody.
2. The means at which the continuous terms are centred, the quartiles that define a change from the 25th to the 75th percentile, and the values that fill a blank (the arm's mean or share) are computed over the paper's sample. In December they were computed over all completers with a profession.
3. The term of the employees is the log of 1 + the employees as answered. In December an answer beyond the 0.5% tails of the answers counted as a blank and had the arm's mean; an impossible answer still does.
4. The rule of availability is judged on all completers of each arm, as before. In `R_paper/` the verdicts of the table above are written into the code, and `R_paper/02_define_sample.R` computes the rule again and stops if a verdict differs, so that no run changes the model by itself.

On 2026-12-04 (Max), before any model of the paper was estimated: "heard of the carbon price" (Q18) leaves the main model of the paper. It passes the rule of availability, but well over 95% of the experts have heard of it, so its coefficients would rest on the few who have not. The stated level (Q18b) cannot take its place: it was asked only of experts who know the carbon price, a routed question, which the rule excludes. The decision was taken after the results of December had been read, whose main model held the term; its reason is the share of the experts who have heard of it, a count, not an estimate.

On 2026-12-04 (Max, on Claude's proposal), before any model of the paper was estimated: the standard errors. The main model has about 120 parameters on about 600 experts in the arm without district heating, and some of its coefficients rest on a few experts, those with a rare value of a characteristic who chose a given option. There the cluster-robust sandwich can understate the variance, as each expert's contribution is measured at an estimate that the expert helped to fit (MacKinnon, Nielsen and Webb 2023). The paper therefore reports next to the sandwich a jackknife over experts (CV3): the variance of how far the estimates move when one expert is left out. Each move is computed by one Newton step from the full estimate, on the likelihood without that expert, so that no model is estimated again and the draws of the other experts stay as they are. The text and the Wald tests of the research blocks above use the jackknife's variance, the tests with Holm as before; the tables show both standard errors and mark a coefficient that rests on fewer than 10 experts. The robust likelihood-ratio tests keep the sandwich in their weights, as defined above. The Krinsky-Robb draws of the effects take the jackknife's variance too (Max, later the same day), so that the text, the tables and the figures rest on one variance; intervals from the sandwich are a check in the econometrics report. Like the entry above, this was decided after the results of December had been read; its reasons are the number of parameters per expert and the counts of the cells, not the size or the significance of any coefficient.

On 2026-12-06 (Max), after the paper's models had been estimated and their check file read, two codings of the main model of the paper:

1. The heating at home "other or not stated" joins the reference group, which becomes "gas, oil, another heating, or not stated" (on Claude's recommendation). The group mixes the answer "other", whose text is not read, with the experts who left the question blank, so its coefficients have no clear reading; and in the arm without district heating it holds a few dozen experts, so that two of its cells, the experts of the group who ever chose an option, held fewer than 10. The heating at home now has two dummies, a heat pump and another renewable heating, and the main model one coefficient fewer per option. The cleaned data and the description of the sample keep the four groups. One of the group's coefficients was also near the screen of barely identified coefficients in the exhibits of the third research question; the reasons above do not rest on it.
2. The main customers enter as "another group than the private households ranked first", against the private households, the larger group, so that the constants are those of an expert whose main customers are private households. This changes no fit: the likelihood, every test and every share stay as they are, and the coefficient of the term changes its sign.

Both were decided after the results had been read. Their reasons are the counts of the experts behind the coefficients and what a group means, not the size or the significance of any coefficient; the other codings were reviewed and stay as they are, year × demand included. The registered coding of the heating at home, four groups, is on the list of robustness checks. Every model of the paper will be estimated again with these codings, before any of its results is quoted.

On 2026-12-06 (Max, on Claude's recommendations), after the paper's models had been estimated and their check file read, and before they are estimated again with the codings above, two points of the standard errors and the robustness checks:

1. The jackknife over experts of 4 December takes, for some experts, the true move in place of its one-step approximation. In the arm without district heating, for Model 1 and the main model, the likelihood without an expert is maximised for every expert behind a coefficient that rests on fewer than 10 experts, for the three experts with the largest one-step moves, and for 20 experts drawn at random. In the arm with district heating, the same is done for the experts who carry half of the jackknife variance of one element of the main model's covariance matrix of the tastes, the one in the row of the gas or oil heating and the column of district heating, at most eight, and once without all of them together. Every such maximum that converges replaces that expert's step in the jackknife from which the text, the Wald tests and the intervals are computed, as an exact move is better than its approximation; a maximum that does not converge keeps the step, and the steps are kept and reported beside the result. If a standard error changes by more than 10%, Max sees the numbers before anything that rests on it is quoted. Until now the step served every expert, checked against the true maxima of five experts.
2. The main model is also estimated with a stated price outside half to twice the median price of its fuel counted as not stated, in both arms, as a robustness check, whatever the checks show. The main model keeps the prices as stated (Max, 2026-12-04).

Both were decided after the results had been read. Their reasons are the accuracy of the one-step approximation where few experts carry a coefficient, and the spread of the stated prices, not the size or the significance of any coefficient.

On 2026-12-07 (Max), after the paper's models had been estimated on 1,000 draws and their check file read, and before the run: the paper's results come from a final run in which every fit of both arms is estimated on 5,000 Halton draws per expert instead of 1,000, as the likelihood of some experts rests on very few of the 1,000 draws. The run was to count as stable if the standard deviations and correlations of the tastes in Model 1, and the share of their variance that the characteristics leave unexplained in each comparison of the third research question (share (a)), moved by less than 0.1 of their jackknife standard errors from the run on 1,000 draws of the same specification.

On 2026-12-08 (Max, on Claude's proposal), after the final run on 5,000 draws had been read, and before any check of the new kind ran: how the error of the simulation is judged. The run did not meet the bar of 7 December. But a move from 1,000 to 5,000 draws measures mostly the error of the run on 1,000, so that bar could not have confirmed the run on 5,000 even if it were accurate. The check now measures, for the run that is reported, the part of the simulation error that differs from one set of draws to the next (`R_paper/11_replicate_draws.R`, section 22 of its check file): each fit is maximised four more times, on draws of the same kind and number with the Halton points shifted at random, and the run counts as stable if, for each of the numbers above in both arms, the standard deviation of its five estimates is below 0.1 of its jackknife standard error; a number whose true standard deviation is below that bar takes less than 1% of its variance from the draws. If it fails, the draws are raised by the factor that the largest of these standard deviations implies, and the check is repeated; nothing else changes. Its properties, computed before it ran (Claude, 2026-12-08): each standard deviation rests on five estimates and is known only to within about a third, so with the 77 numbers of both arms the check errs towards a fail (a number at 0.07 of its standard error shows 0.1 or more with a chance of about 9%, one at 0.05 with about 0.3%), while a number at 0.13 passes with a chance of about a third; and it does not see the bias of the simulated log-likelihood, which every set of draws of the same number shares. The comparison with the run on fewer draws stays, for the appendix. The draws will change too: each expert's draws will be placed where that expert's answers are likely, and weighted so that the simulated likelihood estimates the same likelihood (importance sampling). That is a change of the simulator, not of the model, the sample or the estimator, and it will be recorded here when it is built (`R_paper/README.md`, "Still to come"). The reasons are the accuracy of the simulation, not the size or the significance of any coefficient.

On 2026-12-08 (Max asked for it the same day; how it is built, its pilot and what follows from the pilot's verdict are Claude's proposals, open), before it ran on the real data: importance sampling, built, and its pilot. Each expert's draws are placed around the mode of the posterior of that expert's tastes given their answers, at the fit's maximum on the plain draws, with the spread of the posterior's curvature there (Laplace's approximation); a tenth of the draws stays where the model puts them, and each draw is weighted by the model's density over the density it was drawn from, so that the simulated likelihood estimates the same likelihood without bias and no weight exceeds 10 (`R_paper/functions/importance_sampling.R`). Where the last diagonal element of the Cholesky factor of the tastes' covariance lies within two jackknife standard errors of 0, half of the moved draws go to the mirror image in that coordinate, as the likelihood does not change with that element's sign. The draws and weights stay fixed while the likelihood is maximised. On the synthetic data on 500 draws, each expert's simulated log-likelihood lies about seven times nearer that on 20,000 plain draws than the plain one on 500 does, and the maximum about four times nearer (`R_paper/tests/test_importance_sampling.R`). The pilot (`R_paper/11_replicate_draws.R` with `EES_IMPORTANCE_PILOT`, section 22b of its check file) repeats the whole procedure on the run's draws and on the four sets of draws of the check of the draws, each set from its own maximum on the plain draws, and applies the rule of the entry above to its five estimates: if it passes, the final run takes importance sampling on 5,000 draws; if not, that rule raises the number of draws, and whether only up to a limit, above which Max decides, is fixed before the pilot runs (decisions 29.4). The model, the sample and the estimator do not change; the reasons are the accuracy of the simulation, not the size or the significance of any coefficient.

### The first rule, from 2026-11-09 to 2026-11-28

Until the protocol above, `compare_models()` proposed the steps of the covariates by a rule of five gates. Its verdicts on the full run go to the paper's appendix. It was replaced (Max, 2026-11-28) because it chose the expert's characteristics by tests, which the registration does not allow, and the standard errors then ignore the search; because its steps built on each other, so that the main model they led to was never tested itself; because it tested a bad control, the heat pump share; and because the arms got different families of tests, with no rule to reconcile them. The rule was changed after results had been seen; that is defensible because these reasons are general, not the verdicts, and because the appendix reports what the first rule proposed. It stays in the code as `rule = "first rule"`, the default of `compare_models()`.

No single measure settles it. Among the seminar's models, the LR test preferred (6pe) to (4pe) while AIC and BIC did the opposite, and classical and robust tests disagreed on (4p) against (6p). `compare_models()` therefore runs one fixed protocol over the questions declared at the end of a script, and writes one `decision` sheet with one row per question:

| Step | Question | Measure |
|---|---|---|
| Validity | Is it a maximum? | Scaled gradient, condition number, log-likelihood at least that of every model it nests. A model that did not converge, or whose Hessian is not positive definite, stops the script earlier, in `fit_mixed_logit()` or `post_estimation()` |
| Noise | Is the gain more than simulation noise? | Log-likelihood and LR on fresh Halton draws |
| Nested test | Is the extra structure there? | Robust and classical LR, Holm correction across the declared tests |
| Non-nested test | Which is closer to the data? | Vuong test on per-expert log-likelihoods |
| Parsimony | Is it worth its parameters? | AIC, BIC with experts as N, robust TIC |
| Out of sample | Does it predict new experts? | 5-fold cross-validation by expert, for every model |
| Absolute fit | Does it reproduce the data? | Predicted and observed shares |
| Substance | Do the answers change? | Largest change in the AMEs both models have, and largest AME only the larger model has |
| Final model | Is it stable? | Robust Wald test of each block |

**The rule, fixed before results are read.** A larger model is accepted only if it is valid, the robust test rejects at 5% after Holm, the gain survives fresh draws, and cross-validation improves by more than one paired standard error (BIC falls, if it was not run or a fold failed). If tests and parsimony disagree, the smaller stays. If all agree but no AME moves by 1 percentage point, the smaller stays as the main model and the larger is reported as robustness. An AME that only the larger model has, such as a price effect in (4p) against (4), counts as moving from 0, if its 95% interval excludes 0. Of two models that do not nest each other, one is preferred only if Vuong's test and cross-validation (or BIC) agree on it; otherwise the data cannot decide. The rule proposes and the researchers decide: the column `final_decision` of the sheet `decision` is theirs, also for
terms of direct research interest that stay regardless. A nested test that cannot be computed, because its restrictions are not independent at the estimates, is not compared. The reason warns if the robust test rests on few experts.

**The main model of the full run** (Max, 2026-11-23) was `m4pe_s`, (4pe) with steps 1, 2, 6 and 7, in both arms, chosen after reading the model comparison of the full run of the grouped scripts; one specification for both arms. Since 2026-11-28 the main model is `r2` (above), and `m4pe_s` keeps its name and its saved results. As the steps add up, none of them was that model: (4pe)_7 also holds steps 3 to 5. `m4pe_s` starts from (4pe)_2, which it nests, is cross-validated like every model, and gets every set of effects and the probabilities by state (`observed_states`) for the maps; the Wald tests of the blocks were made in it (then the argument `final_model` of `compare_models()`). It enters no question of the rule, so the decision sheet stays as it was read. Its step 7, the heat pump share of the past year, may take over part of the associations of the expert's other characteristics (`docs/open_issues.md`, section 4). A run of a script whose other models are saved estimates only this model, its effects and its cross-validation. (4pe) keeps the `observed_states` it had as the main model in its saved results until it is estimated again; the exhibits read that set only from the main model. The ungrouped scripts need a run with `m4pe_s` before the output script sets the gas and the oil heating as one outcome against apart; until then that comparison is left out and named on the last page of the deck.

**Changes to the rule.** On 2026-11-14 (Max), after the quick run on the real data had been read, the AME step switched from the effects at a reference expert (`neutral`) to the main AME, `observed_reference`, the average over the observed experts at the reference vignette, read for the three groups and not for the pooled row, whose narrower interval could let an added effect count on its own. A change to what the rule reads is recorded here, with name and date.
On 2026-11-14, with the eight steps of the covariates (Claude's proposals, agreed by Max on 2026-11-16): the sets of (4), (4p), (4pe) and (6pe) gain the joint change of year and demand (`built_2000_demand_70`), and those of (4pe) and (6pe) the large expected rise of each fuel (`expects_large_rise_<fuel>`, there equal to the rise of up to 10%), which count as added AMEs where the smaller model lacks them and as shared ones otherwise; and an effect leaves out the units whose regressors its change does not move, so that a row that was an exact 0 is blank and drops out of the comparison. With the steps, the Holm family grows from three questions to eleven in arm fw and from two to ten in nofw, so the earlier questions face a stricter level.
On 2026-11-15, with the price relative to gas (Claude's proposal, agreed by Max): the price changes keep their definition, each fuel's reported price from its 25th to its 75th percentile, but `price_gas` now moves every technology other than the gas heating and no recommendation, where it moved only the gas heating before. The price effects that (4p) adds over (4) change with it.
On 2026-11-15, with the heat pump share no longer required (Claude's proposal, agreed by Max): every model's sample widens by the experts without the share of their group. The sets of steps 7 and 8 gain the effect `hp_share_na`, from the mean share to none, which counts as an added AME in step 7. The share effects average over the experts with a share.
On 2026-11-17, with each technology's own log price (Max): `price_gas` moves only the gas heating, as it did in the ungrouped scripts before 2026-11-15, and in the grouped scripts only the gas or oil heating. The price effects that (4p) adds over (4) change with it.
On 2026-11-23, with the main model `m4pe_s` (Max): no question is added, so the Holm family stays as it was. The validity step compares each model with every model of its folder that it nests, so (4pe)_7 and (4pe)_8, which nest `m4pe_s`, must now also end at least as high as it does; that is what the change can hit, and a model that fails it is not compared in its tests. The Wald tests of the blocks move from (4pe) to `m4pe_s`, and the block of the expectations holds all four categories of Q17 (Claude's proposal, 2026-11-23, open).

The gates are not redundant. In one run on synthetic data, with equal covariances by group and 100 draws per expert, the robust test wrongly rejected them (LR 61.2, robust p 0.006), and only the fresh draws (mean LR 39.9) and cross-validation caught it. That is one draw, not an error rate, and at 1,000 draws the fresh-draw gate will bind less often.

## Summary statistics

`run_summary_statistics()` works on any sample: what does not apply, such as response rates in a sub-sample, is skipped and listed in the deck. Exhibits exist for all experts and for each expert group, unless they compare the groups themselves.
`summary_statistics.pdf` shows the current version of everything: it is rebuilt whenever the sample, the code or an input changes, and a run that changes nothing leaves it alone. If it is open in a PDF viewer, the run says so; close it and run again. 
`exhibits.csv` lists each exhibit with its caption and whether it is meant for the main text or the appendix.

Tables are LaTeX fragments: numbers with N, mean, SD and quartiles, answers with N and shares. Figures and maps are PDFs, in the project's original colours. Every cell is shown, however few answers or contacts are behind it, and no table shows a minimum or maximum (Max, 2026-11-24; until then no statistic rested on fewer than 10 answers and no response rate on fewer than 30 contacts). The exhibits and the deck may go to the coauthors and into the paper as they are.

## Things to know before analysing

- **The arm is not randomised.** Q6a routes each expert into the arm with (`fw`) or without (`nofw`) the district-heating option, so comparisons between the two scripts are descriptive. `Fernwärme` is an answer only in `fw`.
- **One row per person.** A person who started twice keeps the furthest attempt: 4,176 questionnaires are 3,937 persons,  of whom 2,551 completed. Every expert has their own token (Max, 2026-12-03): the twelve mailings, which the code calls waves, are one survey.
- **Response rates by group mix two sources.** The denominator is the mailing list, the numerator the answer to Q2: without the token lists, a response cannot be matched to its list.
- **`NA` in `expert_group`** means Q2 was not answered or no category was ticked. Eight completers have no group.
- **`NA` in `own_heating` and `heat_pump_at_home`** means the expert stopped before Q20; `Keine Angabe` means Q20 was left blank. Completers all reached Q20, so the estimation samples hold no `NA` there.
- **`vig_rec` has seven levels:** the six technologies and `Keine Empfehlung`, the pre-registered seventh option. Free text without a coded answer counts as `Keine Empfehlung`. `NA` means the vignette was not answered.
- **Soft launch.** Q6 had no "bundesweit" option, and Q7 was a different ranking task. Filter on `is_softlaunch` before pooling those.
- **Design.** No house built in 2000 is unrenovated (200 kWh/m²) or has oil heating. `compute_ames()` leaves out of an effect every expert or answer that the change takes into such a house, and every one whose regressors it does not move (a household that already has the level named; a covariate that enters only for another group, such as the heat pump share installed for anyone but HVAC installers): such effects are blank, and `n_experts` says how many an effect averages over (Max, 2026-11-14; the regressors rather than the variables: Claude's proposal, 2026-11-14, open). A reference state itself is not checked. `att_heat_demand` is the same split as `att_renovation`.
- **Vignettes are nested in experts.** All standard errors are clustered by expert.
- **The sample of the models** (Max, 2026-11-28): every completer of the arm with a group, in every model of the run of December 2026, as all of them but the fast/slow check share one sample; a blank in a research term is set to the arm's mean or share ("How models are compared"). The paper's sample also requires a district (Max, 2026-12-02; "Changes to the protocol"). From 2026-11-14 to the full run of 17 to 23 November: completers with a group, age and year of training, in every model, as all models share one sample. Until 2026-11-15 it also required the heat pump share of the expert's group. That dropped about 18% of the experts, almost all of whom were never asked Q10b: offices that ticked only engineering or only "other", and advisers and sweeps with no household in Q10a (`docs/data_contract.md`). Since then a missing share is set to the mean of the group, with a dummy `hp_share_na` per technology in steps 7 and 8, read as "not asked or no answer" (Claude's proposal, agreed by Max, 2026-11-15). After (4pe) eight steps add the covariates one block at a time, each model `m4pe_<k>` tested against the one before: year × demand, Q17 in four categories, the heating at home in four groups, the years since training, age, a course on heat pumps, the heat pump share of the past year, and the chimney sweeps' own slope of that share (`docs/open_issues.md`, section 1). The main model, `m4pe_s`, is (4pe) with steps 1, 2, 6 and 7 (Max, 2026-11-23; "How models are compared").
- **Prices** (Max, 2026-11-17): the term `log_price` holds, in each technology's rows, the log of its fuel's price, 0 at the fuel's mean, and 0 for no recommendation, the option without a price, with one coefficient for all technologies. A logit compares utilities, so the heat pump against the gas heating moves with the log of the electricity price over the gas price: the relative price is in the model without a ratio as a regressor. In logs the COP is a constant in the rows of the heat pump and the hybrid, which the constants of the technologies take up, so no COP enters the models. A blank price counts as the fuel's mean, with one dummy per fuel in its own technology's rows (electricity in the heat pump's and the hybrid's), exactly where its filled price enters. Read the effects of those dummies (`price_na_<fuel>`) as "price not known", not as price effects (Claude's proposal, agreed by Max, 2026-11-15). A price change moves the reported price from its 25th to its 75th percentile, and with it only the technologies that use that fuel. From 2026-11-15 to 2026-11-17 the term was the log price relative to gas, which priced no recommendation as if it used gas (`docs/open_issues.md`, section 1).
- **"AME"** has two meanings here, always averaged over the random constants. The main one (Max, 2026-11-14), set `observed_reference`: over the observed experts (`population` of `compute_ames()`), each expert keeps their own characteristics, the change is made to each of them at the reference vignette, and the changes in probability are averaged over the experts (a profile is a group of them; "All experts" weights the groups by their share of the sample). At a reference expert (no `population`, set `neutral`, kept to compare with earlier results): one fictitious expert, e.g. with mean prices, which is an effect at representative values. In a nonlinear model the two differ; the first is what Stata's `margins` computes for the observed experts (`margins, at()` for the reference vignette). The random constants are averaged over their distribution in the population, not conditioned on each expert's own answers. Prices, expected rises, a heat pump at home and degree days are not randomised, so their effects are associations either way.

## The code

```text
config.R                       the roots, every path, the survey's constants
R/setup.R                      packages, figure settings, sources all functions
R/run_cleaning.R               step 1, runs R/cleaning/
R/check_cleaning.R             after the cleaning, counts of what it did, to share
R/run_summary_statistics.R     step 2, the full sample and the main sample
R/estimation/                  step 3, one script per data set; these are the files to edit
R/run_pooled_tests.R           after each pass of the run of December 2026, the tests of both arms pooled
R/run_heterogeneity.R          after the estimation scripts, the measures of R1 and R2 from the saved models
R/check_results.R              after a run, a text summary of every estimation folder, to share
R/run_output.R                 step 4, the exhibits of the models for the paper; settings at the top
R/model_output/                the functions of the output script
R/functions/                   the estimation functions, labels and colours, table and figure helpers
R/summary_statistics/          one function per block of the summary statistics, and the deck
R/geodata/                     builds the postcode lookup, once
tests/                         synthetic data and tests
docs/                          the columns of the cleaned data, the results, notes on the data, open issues
```

Every data decision is made once, in `R/cleaning/06_experts_vignettes.R`, with its reason and date in the comments. English labels and colours are in `R/functions/labels.R`. More on the data, such as how the waves are merged and how the state is derived from the postcode, is in `docs/data_notes.md`. `docs/open_issues.md` holds what the rebuild left for the researchers: the decisions taken, what to check on the real runs, and the statistical and identification issues to keep in mind for the paper.

## Testing without the real data

`tests/simulate_data.R` writes synthetic data with the real column names, answer levels and waves and invented values: routing, break-offs, repeat attempts, answers in the wrong unit, typos, and recommendations from a mixed logit with known parameters. A session with `CLAUDECODE=1` reads and writes only these, in a temporary folder (`config.R`), and never the secure drive.

| Test                                                    | What it shows                                                                           |
| ------------------------------------------------------- | --------------------------------------------------------------------------------------- |
| `selftest.R`                                            | Checks on the cleaned data; also on the real data, so run it after every cleaning       |
| `test_cleaning_equivalence.R`                           | The new cleaning step reproduces the old functions, apart from the intended differences |
| `test_estimation_equivalence.R`                         | Standard errors and AMEs reproduce the old functions                                    |
| `test_simulated_likelihood.R`, `test_estimation_core.R` | The fast likelihood matches `mlogit`; estimation and post-estimation work               |
| `test_compute_ames.R`                                   | AMEs against a computation by hand                                                      |
| `test_compare_models.R`                                 | The protocol reaches the right verdict where the truth is known; so does the pooled test |
| `test_sections.R`, `test_deck.R`                        | Every exhibit in every sample, small cells shown, the deck                              |
| `test_output.R`                                         | The output script: every exhibit, nothing hidden, a missing label or model, numbers by hand |
| `test_check_cleaning.R`                                 | `R/check_cleaning.R` counts the cases planted for every line, prints the small counts as they are, and prints no text or ID |

`selftest.R` is the only one meant for the real data.

## Earlier code

The code of the first policy brief and of the seminar of 2 November 2026, with all its models, is at the git tag `pre-restructure`. Its results stay in Dropbox, `output_dropbox/`.
