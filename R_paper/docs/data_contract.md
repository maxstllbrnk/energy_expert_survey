# The data of the paper's scripts

What the scripts of `R_paper/` write on the secure drive, one file at a time: its unit and key, what it holds, and whether it holds data of the experts or only aggregates. The folders are set in `config.R`. `docs/data_contract.md` at the project root describes the cleaned data of the scripts of December (`R/`); the columns of `experts.rds` and `vignettes.rds` are the same here, with the changes listed below.

**Data of the experts never leave the secure drive**: everything under `data/`, and in `models/` the files `model.rds`, `scores.rds` and every `*_moves.rds`. Neither do the logs in `logs/`: they hold what the scripts print, model estimates and counts of small cells included, and a copy of the check file, with none of the rules that the check file follows. When a script fails, Max decides, after a look, whether to send Claude the error message at the end of its log. Of the aggregates, `check_results.txt` comes to Claude, and the exhibits and the deck may go to the coauthors and into the paper (project profile, "Confidential data"); the rest stays on the drive.

## Where

`<secure drive>/paper/` below is the folder `PAPER_FOLDER` of `config.R`: `paper_updated/` since 14 December 2026 (Max), so that the runs until then stay in `paper/` as they are.

| Folder | In `config.R` | Written by |
|---|---|---|
| `<secure drive>/paper/data/` | `CLEAN_DATA_DIR` | 01, 02 |
| `<secure drive>/paper/cleaning/` | `REPORT_DIR` | 01, 02 |
| `<secure drive>/paper/models/<arm>/` | `MODELS_DIR` | 06, and the effects of 07 and 09 |
| `<secure drive>/paper/results/` | `RESULTS_DIR` | 03, 05, 07, 08, 09 |
| `<secure drive>/paper/exhibits/` | `EXHIBITS_DIR` | 03, 04, 05, 07, 08, 09 |
| `<secure drive>/paper/deck/` | `DECK_DIR` | 10 |
| `<secure drive>/paper/logs/` | `LOGS_DIR` | `run_all.R` |
| `<secure drive>/paper/check_results.txt` | `CHECK_FILE` | `check_results.R` |
| `<secure drive>/paper/<final run>/report/` | `REPORT_BUILD_DIR` | 12, in the final run with importance sampling only |

A quick run (`QUICK_RUN`, or `EES_QUICK_RUN=1`) keeps `data/` and `cleaning/` and writes everything else to `paper/quick/`. A session of Claude Code (`CLAUDECODE=1`) reads and writes the same layout in the folder of synthetic data, `EES_SYNTHETIC_DIR`.

## `data/`: data of the experts

### From `01_clean_data.R`

- **`survey_main.rds`, `vignettes_long.rds`**, each also as `.csv` and `.xlsx`: one row per started questionnaire, and per started questionnaire × vignette; the answers as given, nothing decided yet. As in December.
- **`experts.rds`**: one row per person, key `resp_uid`, break-offs included; every data decision that does not depend on the sample. The columns of December's contract, with the paper's changes (Max, 2026-12-03 and 2026-12-04):
  - the term of the firm's size is log(1 + employees) of every possible answer, without the cut of the 0.5% tails (`log_employees`);
  - `adv_households_valid`: the households advised in the last year (Q10a) as answered, `NA` where the answer is impossible, below 0, or blank, and where it lies above `HOUSEHOLDS_MAX`, 5,000 (Max, 2026-12-18); without the cut of the 0.5% tails, which stays in `adv_households_clean` (Max, 2026-12-14);
  - `log_households`: log(1 + `adv_households_valid`) of the energy advisers and chimney sweeps whom Q2 routed to Q10a (a tick of energy advice or chimney sweeping); `NA` for the HVAC installers, for the energy advisers not routed to it, and for a blank (Max, 2026-12-14);
  - `households_not_asked`: 1 for an energy adviser whom Q2 did not route to Q10a, 0 for one who was routed to it, `NA` for the other professions (Max, 2026-12-14). Step 06 stops if anyone not routed answered Q10a;
  - `bundesland` is the state of the lookup of postcodes, kept for the response rates; the sample's state is set in 02;
  - `n_vignettes_answered` is counted again from the final rows of `vignettes.rds` (`cleaning/06_experts_vignettes.R`, section 16);
  - no new rule reads free text; the rules that existed stay.
- **`vignettes.rds`**: one row per person × vignette, key `resp_uid` × `vig_num`. As in December: `att_*` are character, `vig_rec` is `NA` where the vignette was not answered, and free text without a coded answer is `Keine Empfehlung`.

### From `02_define_sample.R`

- **`sample.rds`**: one row per expert of the sample, key `resp_uid`. The sample: completed, with a profession and a district (the NUTS 3 region of the postcode), an arm, and at least one answered vignette. Every column of `experts.rds`, and:
  - `n_answered`: the answered vignettes, counted from `vignettes.rds`;
  - `bundesland`: the state that the NUTS 3 code names;
  - `bundesland_lookup`: the state of the lookup of postcodes.
- **`answers.rds`**: one row per expert of the sample × answered vignette, key `resp_uid` × `vig_num`. Columns: `vig_num`, `vignette_id`, `vig_rec` (the answer), `vig_time`, `att_*`, `arm`, `expert_group`, and `option`, the option of the models (the gas and the oil heating as one, `OPTION_OF_RECOMMENDATION` in `functions/regressors.R`).
- **`reference_values.rds`**: a list of aggregates over the sample, each resting on at least 10 answers, or 02 stops:
  - `prices`: per fuel, the number of stated prices, their mean, and their 25th and 75th percentiles;
  - `hdd`: the same for the heating degree days;
  - `covariates`: the same for each continuous characteristic; for `log_households`, over the energy advisers and chimney sweeps who answered;
  - `arm_values`: per arm, what fills a blank of each characteristic whose blank a model fills (a mean, a share, or the shares of a category's levels);
  - `availability`: the rule of 95%, per characteristic and arm: the completers, the share of them who answered, the verdict, and the share answered in the sample next to it; for the households advised (Q10a), routed and outside the rule, the completers and experts are those who were asked, the energy advisers and chimney sweeps whom Q2 routed to it; `availability_share` is the bar, 0.95;
  - `n_experts`, `n_experts_by_arm`, and `sample_hash`, a short code of who is in each arm's sample;
  - `date`.

## `cleaning/`: aggregates

- **`codebook.xlsx`** and `codebook.csv`: the variables of the questionnaire (01).
- **`unread_values.rds`** and `unread_values.csv`: per variable, how many values the raw stage could not read as a label, a number or a date (01).
- **`price_rule.rds`**: per fuel, the median of the stated prices and the bounds of the rule that marks a price as not usable (01). The band of `main_band` is set around this median.
- **`sample_flow.rds`**: from the started questionnaires to the sample, step by step; the sample by arm and profession; the answered vignettes per expert; how many states the NUTS 3 code changed; the answers to Q10a above `HOUSEHOLDS_MAX` by arm and profession, which count as not stated (Max, 2026-12-18) (02).

## `models/<arm>/`: one folder per arm, `fw` and `nofw` (06, and 11)

- **`cells.rds`** and `cells.csv`: counts of the experts behind each value of a characteristic × option, and behind each side of a 0/1 term with one coefficient for all options, each named by the model's term.
- **`likelihood_noise.rds`**: the log-likelihoods of `main_without_yd` and `main` on 12 sets of fresh draws.
- **`nesting.rds`** (aggregates): one row per pair of `FIT_NESTS`, a fit and a fit it nests: whether both have the same draws and weights (`same_draws`), the smaller fit's own log-likelihood, the larger fit's, the larger fit's log-likelihood at the smaller fit's maximum with the added coefficients at 0 (`log_likelihood_smaller_on_larger`), the gain on the larger fit's likelihood (`gain`, at least 0 at a maximum), the gain across the two fits' own log-likelihoods (`gain_across`), and the fingerprints of both fits' results; with its own fingerprint (Max, 2026-12-09, decisions 34.3 (i)).
- **`replicates.rds`** (11, the check of the draws; aggregates): the five fits of the two models maximised again on `N_REPLICATES` sets of draws, the Halton points shifted at random. It holds the shifts (one row per set, one column per prime), the parameters of each fit at the reported maximum and at each replicate (`thetas`), one row per fit × replicate on how the maximum went (`maxima`: converged, restarts, gradients, the scaled gradient, the log-likelihood at the start and at the maximum, the minutes, an error), one row per measure × replicate (`measures`: the standard deviations and correlations of the tastes of `house` and `house_without_yd`, share (a) of the three comparisons of 09, and Model 2's variance of each taste; replicate 0 is the reported maximum, and a replicate that did not converge has no value), the most memory R used in the session of 11 and in each replicate's session, in GB (`peak_gb_main`, `peak_gb_sessions`), the fingerprints of the fits' results, the state of the code, and its own fingerprint.
- **`<fit>/`**, one folder per fit: `house_without_yd`, `house` (Model 1), `main_without_yd`, `main` (Model 2), `facts`, `main_band`:
  - `model.rds`: the fitted model; it holds the data of the experts;
  - `scores.rds`: each expert's scores; data of the experts;
  - `results.rds` and `results.xlsx`: coefficients, standard errors, the fit and every count (aggregates; they stay on the drive);
  - `code_state.rds`: the commit of the code that estimated the fit, and whether `R_paper/` and `renv.lock` were as committed;
  - `jackknife.rds`: the jackknife over experts, its variance, standard errors and diagnostics (aggregates);
  - `jackknife_moves.rds`: each expert's move, with the true maxima in place of the steps where a check computed them, and the steps beside them; data of the experts;
  - in arm nofw, for `house` and `main`: `newton_check.rds` (aggregates) and `newton_check_moves.rds` (data of the experts), the true maxima without the experts of the thin cells, the three with the largest moves and 20 drawn at random (15.3 (c));
  - in arm fw, for `main`: `thin_check.rds` (aggregates) and `thin_check_moves.rds` (data of the experts), the check of the element of L that few experts carry (15.7);
  - in `main_band`: `band.rds`, how many stated prices the band counts as not stated, and the error where the fit or its jackknife stopped.
- **`<fit>/jackknife/`**, for `house` and `main`: `results.rds` and `results.xlsx`, the effects of 07 and 09, drawn with the jackknife's variance (aggregates).

## `results/`: aggregates

The saved numbers of the exhibits, each with the `sample_hash` of the sample it was computed on: `pair_choosers.rds` (03: per arm the experts who named each option and each pair of options, for 12), `model_free.rds` (05), `house.rds` (07), `spread.rds` (08) and `explained.rds` (09).

## `exhibits/`, `deck/`, `logs/`, `check_results.txt`, `report/`

- **`exhibits/`**: `tables/`, `figures/`, `maps/`; `exhibits.csv`, one row per exhibit with the state of the code that wrote it; `numbers.tex` and `numbers.csv`, the numbers of the text as LaTeX macros. Every cell is shown, however few answers are behind it (project profile, the exception of 2026-12-04).
- **`deck/`**: `paper_exhibits.pdf`, every exhibit of the list, with its `.tex`, its `.log` and the style file `econslides.sty`.
- **`logs/`**: one log per script, warnings and messages included, and `run_all.log`, what the window of `run_all.R` showed, run after run. They stay on the drive (above).
- **`check_results.txt`**: the summary that comes to Claude. Counts and shares print as they are; a mean or a quantile over fewer than 10 experts prints as "<10". Numbers of the experts that a check of section 14 left out print unnamed (the exceptions of the profile).
- **`report/`** (12, in the final run with importance sampling only): `report_numbers.tex`, the numbers of the data that the econometrics report quotes, as `\setrn{Name}{value}`; `exhibits/`, the tables of the data it shows; `exhibits.csv`, the script, time, commit and state of the code of each; a copy of the report's source and bibliography; `empirical_strategy.pdf` and `empirical_strategy_short.pdf` with their logs. Aggregates only: counts, shares, estimates of the models and summaries of the checks; a median or a 10th percentile over experts rests on at least 10 of them, or 12 stops.
