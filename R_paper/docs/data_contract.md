# The data of the paper's scripts

What the scripts of `R_paper/` write on the secure drive, one file at a time: its unit and key, what it holds, and whether it holds data of the experts or only aggregates. The folders are set in `config.R`. `docs/data_contract.md` at the project root describes the cleaned data of the scripts of December (`R/`); the columns of `experts.rds` and `vignettes.rds` are the same here, with the changes listed below.

**Data of the experts never leave the secure drive**: everything under `data/`, and in `models/` the files `model.rds`, `scores.rds` and every `*_moves.rds`. Neither do the logs in `logs/`: they hold what the scripts print, model estimates and counts of small cells included, and a copy of the check file, with none of the rules that the check file follows. When a script fails, Max decides, after a look, whether to send Claude the error message at the end of its log. Of the aggregates, `check_results.txt` comes to Claude, and the exhibits and the deck may go to the coauthors and into the paper (project profile, "Confidential data"); the rest stays on the drive.

## Where

`<secure drive>/paper/` below is the folder `PAPER_FOLDER` of `config.R`: `paper_261224/` since the changes of 24 December 2026 to how a blank is treated (Max, 2026-12-24, on Claude's proposal), so that the runs of 14 to 23 December stay in `paper_updated/` (Max, 2026-12-14) and those until then in `paper/` as they are.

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
  - `log_revenue`: the log of the middle, in euros, of the class the expert gave for the revenue of the last fiscal year (Q4; `REVENUE_MIDPOINTS` in `config.R`, the open class above €3 million at €4.5 million); `NA` for a blank. Model 2's term of the revenue (Max, 2026-12-24); `firm_revenue` keeps the class as answered. Step 06 stops at a class the list does not name;
  - `households_not_asked`: 1 for an energy adviser whom Q2 did not route to Q10a, 0 for one who was routed to it, `NA` for the other professions (Max, 2026-12-14). Step 06 stops if anyone not routed answered Q10a;
  - `price_<fuel>_kwh`: a stated price counts as not usable, and is `NA`, where it lies more than a factor of 4 above or below the median answer for its fuel (`PRICE_VALID_FACTOR` in `cleaning/06_experts_vignettes.R`; Max, 2026-12-24; a factor of 5 until then). `price_<fuel>_treatment` says what happened to the answer, and `price_<fuel>_newly_unusable` is `TRUE` for an answer that the bounds of 4 count as not usable and those of 5 did not;
  - `hp_course`: 1 if the expert completed a course on heat pumps, or as an electrician for heat pumps, in the last three years (Q24), 0 if the expert answered either of the two and named neither, `NA` where neither is answered (Max, 2026-12-24; until then a blank counted as no course). Step 06 stops at an answer to either that is not "Ja" or "Nein";
  - `own_heating_group`: the heating at home (Q20) in four groups, "Conventional", "Heat pump", "Other renewable" and "Other" (the answer "Sonstiges"); `NA` where the heating is not stated or the expert never saw Q20 (Max, 2026-12-24; until then these sat in one group with "Sonstiges", "Other or not stated");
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
  - `covariates`: the same for each continuous characteristic; for `log_households`, over the energy advisers and chimney sweeps who answered; for `log_revenue`, whose values are the six middles of the classes, 02 stops where the 25th and the 75th percentile are not the middles of two different classes;
  - `arm_values`: per arm, what fills a blank of each characteristic whose blank a model fills: a mean, a share, or the shares of a category's levels. Since 2026-12-24 (Max) every blank of Model 2 is filled so, so the list also holds a course on heat pumps (`hp_course`, the share with a course), the heating at home (`own_heating_group`, the shares of its groups among those who stated it), and per fuel of the arm `log_price_<fuel>` (the mean log price of those who stated a usable one) and `pexp_<fuel>` (the shares who expect a rise of any size, a rise of more than 10%, and a fall, among those who answered);
  - `availability`: the rule of 95%, per characteristic and arm: the completers, the share of them who answered, the verdict, and the share answered in the sample next to it; for the households advised (Q10a), routed and outside the rule, the completers and experts are those who were asked, the energy advisers and chimney sweeps whom Q2 routed to it; `availability_share` is the bar, 0.95;
  - `n_experts`, `n_experts_by_arm`, and `sample_hash`, a short code of who is in each arm's sample;
  - `date`.

## `cleaning/`: aggregates

- **`codebook.xlsx`** and `codebook.csv`: the variables of the questionnaire (01).
- **`unread_values.rds`** and `unread_values.csv`: per variable, how many values the raw stage could not read as a label, a number or a date (01).
- **`price_rule.rds`**: per fuel, the median of the stated prices and the bounds of the rule that marks a price as not usable; in `settings`, the factor of the bounds (`valid_factor`, 4) and the factor until 2026-12-24 (`former_factor`, 5) (01). The band of `main_band`, a factor of 2, is set around this median.
- **`sample_flow.rds`**: from the started questionnaires to the sample, step by step; the sample by arm and profession; the answered vignettes per expert; how many states the NUTS 3 code changed; the answers to Q10a above `HOUSEHOLDS_MAX` by arm and profession, which count as not stated (Max, 2026-12-18); per fuel, arm and profession the stated prices, those that the bounds count as not usable, and those newly so since the bounds are a factor of 4 (`prices_not_usable`; Max, 2026-12-24); by arm and profession the experts without a blank in any question behind a term of Model 2 (`complete_cases`), and a short code of who they are in each arm (`complete_hash`), the sample of the fits on the complete cases (02).

## `models/<arm>/`: one folder per arm, `fw` and `nofw` (06, and 11)

- **`cells.rds`** and `cells.csv`: counts of the experts behind each value of a characteristic × option, and behind each side of a 0/1 term with one coefficient for all options, each named by the model's term.
- **`likelihood_noise.rds`**: the log-likelihoods of `main_without_yd` and `main` on 12 sets of fresh draws.
- **`nesting.rds`** (aggregates): one row per pair of `FIT_NESTS`, a fit and a fit it nests: whether both have the same draws and weights (`same_draws`), the smaller fit's own log-likelihood, the larger fit's, the larger fit's log-likelihood at the smaller fit's maximum with the added coefficients at 0 (`log_likelihood_smaller_on_larger`), the gain on the larger fit's likelihood (`gain`, at least 0 at a maximum), the gain across the two fits' own log-likelihoods (`gain_across`), and the fingerprints of both fits' results; with its own fingerprint (Max, 2026-12-09, decisions 34.3 (i)).
- **`replicates.rds`** (11, the check of the draws; aggregates): the five fits of the two models maximised again on `N_REPLICATES` sets of draws, the Halton points shifted at random. It holds the shifts (one row per set, one column per prime), the parameters of each fit at the reported maximum and at each replicate (`thetas`), one row per fit × replicate on how the maximum went (`maxima`: converged, restarts, gradients, the scaled gradient, the log-likelihood at the start and at the maximum, the minutes, an error), one row per measure × replicate (`measures`: the standard deviations and correlations of the tastes of `house` and `house_without_yd`, share (a) of the three comparisons of 09, and Model 2's variance of each taste; replicate 0 is the reported maximum, and a replicate that did not converge has no value), the most memory R used in the session of 11 and in each replicate's session, in GB (`peak_gb_main`, `peak_gb_sessions`), the fingerprints of the fits' results, the state of the code, and its own fingerprint.
- **`<fit>/`**, one folder per fit: `house_without_yd`, `house` (Model 1), `main_without_yd`, `main` (Model 2), `facts`, and the four robustness fits, which no script but 09 (for `tab_blank_robustness`) and the check file reads: `main_band` (Model 2 with the band of the stated prices), `main_dummies` (Model 2 with a dummy for each fuel's blank price and blank expected change, the coding until 2026-12-24), `house_complete` and `main_complete` (Models 1 and 2 on the experts without a blank):
  - `model.rds`: the fitted model; it holds the data of the experts;
  - `scores.rds`: each expert's scores; data of the experts;
  - `results.rds` and `results.xlsx`: coefficients, standard errors, the fit and every count (aggregates; they stay on the drive);
  - `code_state.rds`: the commit of the code that estimated the fit, and whether `R_paper/` and `renv.lock` were as committed;
  - `jackknife.rds`: the jackknife over experts, its variance, standard errors and diagnostics (aggregates);
  - `jackknife_moves.rds`: each expert's move, with the true maxima in place of the steps where a check computed them, and the steps beside them; data of the experts;
  - in arm nofw, for `house` and `main`: `newton_check.rds` (aggregates) and `newton_check_moves.rds` (data of the experts), the true maxima without the experts of the thin cells, the three with the largest moves and 20 drawn at random (15.3 (c));
  - in arm fw, for `main`: `thin_check.rds` (aggregates) and `thin_check_moves.rds` (data of the experts), the check of the element of L that few experts carry (15.7);
  - in `main_band`: `band.rds`, how many stated prices the band counts as not stated, and the error where the fit or its jackknife stopped;
  - in `main_dummies`, `house_complete` and `main_complete`: `robustness.rds`, the number of experts the fit is estimated on, its cells where they are not the models' (those of the dummies in `main_dummies`, those of the complete cases in the two others; `cells.rds` of the arm holds the models' cells only), the fingerprints of the fit's results and of Model 1's and Model 2's, and the error where the fit, its cells or its jackknife stopped (`band.rds` holds the same fields). They have no effects, no pair in `nesting.rds` and no replicates in `replicates.rds`.
- **`<fit>/jackknife/`**, for `house` and `main`: `results.rds` and `results.xlsx`, the effects of 07 and 09, drawn with the jackknife's variance (aggregates).

## `results/`: aggregates

The saved numbers of the exhibits, each with the `sample_hash` of the sample it was computed on: `pair_choosers.rds` (03: per arm the experts who named each option and each pair of options, for 12), `model_free.rds` (05), `house.rds` (07), `spread.rds` (08) and `explained.rds` (09). In `explained.rds`, `robustness` holds question 3 under the other two treatments of a blank (Max, 2026-12-24): the comparisons, what the characteristics explain in each, its parts, the Wald tests, the fits with their experts, parameters and fingerprints, the bar on the experts per parameter of a fit on a part of the experts (`min_experts_per_parameter`, that of `config.R` when 09 ran) with the verdict per comparison (`shown`; FALSE: computed, and its column of the table left empty), and the reason where a comparison is left out because a robustness fit is missing.

## `exhibits/`, `deck/`, `logs/`, `check_results.txt`, `report/`

- **`exhibits/`**: `tables/`, `figures/`, `maps/`; `exhibits.csv`, one row per exhibit with the state of the code that wrote it; `numbers.tex` and `numbers.csv`, the numbers of the text as LaTeX macros. Every cell is shown, however few answers are behind it (project profile, the exception of 2026-12-04).
- **`deck/`**: `paper_exhibits.pdf`, every exhibit of the list, with its `.tex`, its `.log` and the style file `econslides.sty`.
- **`logs/`**: one log per script, warnings and messages included, and `run_all.log`, what the window of `run_all.R` showed, run after run. They stay on the drive (above).
- **`check_results.txt`**: the summary that comes to Claude. Counts and shares print as they are; a mean or a quantile over fewer than 10 experts prints as "<10". Numbers of the experts that a check of section 14 left out print unnamed (the exceptions of the profile).
- **`report/`** (12, in the final run with importance sampling only): `report_numbers.tex`, the numbers of the data that the econometrics report quotes, as `\setrn{Name}{value}`; `exhibits/`, the tables of the data it shows; `exhibits.csv`, the script, time, commit and state of the code of each; a copy of the report's source and bibliography; `empirical_strategy.pdf` and `empirical_strategy_short.pdf` with their logs. Aggregates only: counts, shares, estimates of the models and summaries of the checks; a median or a 10th percentile over experts rests on at least 10 of them, or 12 stops.
