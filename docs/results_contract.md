# The estimation functions and their output

## Output tree

```text
<OUTPUT_DIR>/
  cleaning/                         cleaning_report.xlsx, cleaning_report.rds, codebook
  full_sample/summary_statistics/   everyone who started: everything, including response rates and the deck
  main_sample/summary_statistics/   the experts of the models, both arms pooled (Max, 2026-12-01)
  district_heating/                 one folder per estimation script
    summary_statistics/             tables/ figures/ maps/ exhibits.csv summary_statistics.pdf fingerprint.rds
    m4pe/                           model.rds  results.rds  results.xlsx  scores.rds  cross_validation.rds
    model_comparison/               model_comparison.rds  model_comparison.xlsx: the first rule, the full run
    comparison_pass_1/              the same, of pass 1 of the run of December 2026 (grouped scripts)
    comparison_pass_2/              the same, of pass 2
    heterogeneity/                  R/run_heterogeneity.R: heterogeneity.rds and .xlsx, the measures of R1 and R2
    run_info.rds                    sample_label, arm, variant: what the run is, for R/run_output.R
  no_district_heating/              the same
  district_heating_grouped/         the same, with gas and oil as one outcome: the main run
  no_district_heating_grouped/      the same
  pooled_tests/                     R/run_pooled_tests.R: pooled_tests_comparison_pass_<k>.rds and .xlsx
  exhibits/                         R/run_output.R, see "The output script" at the end
```

`scores.rds` (2026-11-28) holds each expert's scores at the estimates, `experts` (in the order of the rows), `scores` (experts x coefficients) and the `fingerprint` of the results, for a sandwich over two models on the same experts: the share of R1's variance of the constants that R2 explains combines both models, so its variance needs their stacked scores (the heterogeneity plan, section 0). With the inverse Hessians of `results.rds`, the joint covariance matrix is G/(G−1) H⁻¹BH⁻¹, with H block-diagonal and B the sum over experts of the outer products of the stacked scores; its diagonal blocks are each model's `vcov`. `post_estimation()` writes it, also for saved results that lack it, with one evaluation of the likelihood. Not an aggregate, so it stays next to `model.rds`, on the secure drive.

The run of December 2026 leaves the models of the full run, (4) to (4pe)_8, `m4pe_s` and (6pe), in their folders, on their own sample; `run_info.rds` describes the sample of the run of December 2026, which is every completer of the arm with a group.

The outcomes of a model are in `results$outcomes`: in the `*_grouped.R` scripts the gas and the oil
heating are one outcome, `Gas- oder Ölheizung` (label "Gas or oil heating", `OUTCOME_LABELS` in
`labels.R`, which orders and names the outcomes of `results.xlsx`).

`model.rds` holds the fitted `mlogit` object, with the data in it. `results.rds` holds
aggregates only. `cross_validation.rds` exists for the models of `cv_models` in
`compare_models()` and holds one held-out log-likelihood per expert, so that a new run need not
estimate the folds again. It is not an aggregate either, so it stays next to `model.rds`. It is
saved also if a fold failed: delete it to run its folds again. While the folds run, each writes
`cross_validation_fold_<k>.rds`, so that a run that is cut off resumes with the folds it had;
they go once `cross_validation.rds` is written.

A quick run (`QUICK_RUN` in `config.R`) writes the same tree to `output_quick/`.

## `fit_mixed_logit()` and `post_estimation()`

Written and tested; see `R/functions/`. `fit_mixed_logit()` takes starting values either from a model it nests on the same data (`start_from`, with the check that the log-likelihood there equals that model's) or, since 2026-11-28, from a model with exactly its parameters on other data (`start_values_from`, without that check, for the model without the fastest and the slowest 5%). `mixed_logit_formula(generic, specific)` builds its formula from the terms with one coefficient for all technologies and those with one per technology. The fitted model has `$name` and `$fit_info`
(`reference`, `outcomes`, `random`, `fixed_parameters`, `start_from`, `log_likelihood_start`,
`n_draws`, `minutes`, `fingerprint`, `restarts_at_code_2`). `restarts_at_code_2` marks a model
estimated since `fit_mixed_logit()` restarts after code 2 as after code 3 (2026-11-15): a saved
model without it that ended with code 2 is estimated again, and with it every model that starts
from it; the others load.

## `results.rds`: a list

| Field | Content |
|---|---|
| `name`, `label`, `folder`, `formula` (text), `reference`, `outcomes` (reference first) | what the model is |
| `random` | tibble: `name`, `column`, `technology` of each random constant, in mlogit's order |
| `fixed_parameters` | named vector of the elements of L fixed at 0, or `NULL` |
| `coefficients` | `coef(model)`, named |
| `vcov`, `inverse_hessian`, `meat` | K x K, named: clustered covariance, H^-1, sum of the outer products of the scores |
| `coefficient_table` | `parameter`, `estimate`, `se`, `z`, `p`, `ci_low`, `ci_high` |
| `constant_table` | `parameter` (`sd.<constant>`, `cor.<constant>:<constant>`), `type`, `estimate`, `se`, `ci_low_kr`, `ci_high_kr` |
| `theta_draws` | Krinsky-Robb draws, one row per draw, named columns |
| `fit` | one row: `n_choices`, `n_experts`, `n_parameters`, `n_draws_per_expert`, `log_likelihood`, `log_likelihood_constants_only`, `mcfadden_r2`, `aic`, `bic`, `trace_hinv_b`, `tic` |
| `diagnostics` | list: `code`, `iterations`, `max_gradient`, `scaled_gradient`, `smallest_eigenvalue`, `condition_number`, `start_from`, `log_likelihood_start`, `minutes_estimation` |
| `choice_counts`, `sample_hash` | recommendations in the sample; hash of the experts, to check that models share one sample |
| `ames` | named list, one element per call of `compute_ames()`; see below |
| `term_support`, `constant_support` | the experts behind each coefficient: `parameter`, `column`, `technology`, `experts_with_term` (a value other than 0 in a row of its technology, in any row for a term with one coefficient), `experts_choosing` (of them, those who chose the coefficient's technology; for a term with one coefficient, an alternative in whose row it is not 0); and behind each group's constants: `group`, `technology`, `experts`, `experts_choosing`. Counts, added to saved results when they load (2026-11-16); the output script used them for its minimum cell until 2026-11-24, and no longer reads them |
| `n_draws_kr`, `fingerprint`, `git_commit`, `date` | how it was made |

## `compute_ames()`

```r
ames <- compute_ames(
  results,            # from post_estimation()
  make_regressors,    # the script's function: one row per state -> one row per state x alternative
  name = "at_means",  # the name of this set of effects: sheets ame_<name>, baseline_<name>
  at = list(att_income = "65.000 € brutto im Jahr", price_gas_kwh = 12, heat_pump_at_home = 0),
  changes = list(
    income_low = list(to = list(att_income = "unter 40.000 € brutto im Jahr")),
    gas_q25_q75 = list(from = list(price_gas_kwh = 10), to = list(price_gas_kwh = 14))
  ),
  profiles = c("Energy advisers", "HVAC installers", "Chimney sweeps"),
  n_draws = N_DRAWS_PREDICTION,
  keep_draws = TRUE,  # FALSE: no Krinsky-Robb draws saved (sets other than the main one)
  n_workers = N_WORKERS,
  force = FALSE
)
```

- `name`: at most 27 characters, as the sheet `ame_<name>` may hold 31.
- `at`: source variables of `make_regressors()`, one value each, set for every unit. Without a `population`, the whole reference state; with one, only what is the same for everyone, usually the reference vignette.
- `changes`: named list. Each change sets `from` (optional, default: the unit as it is, that is `at` and the profile's columns without a population) and `to`, on top of the unit. Several variables may change together. The effect is P(`to`) - P(`from`), for every outcome, each the average over the profile's units. A state is built in this order: the unit (`at` and the profile's columns without a population), then the change's, so a change can also move the group. `to` does not build on `from`: both are set on the unit, so a change with `from` must set the same variables on both sides, and stops otherwise.
- **What an effect leaves out** (Max, 2026-11-14): every unit whose regressors the change does not move, because it already has the level named or because the variable enters the model only for another group or not at all (the regressors rather than the variables: Claude's proposal, 2026-11-14, open), and every unit that `from` or `to` takes outside the design of the vignettes (`is_in_design()` in `labels.R`: no house built in 2000 is unrenovated or has oil heating). At a household such a change is blank; over the answers it averages over the answers that remain, and `n_units` and `n_experts` say how many. Without the attributes `att_build_year`, `att_current_heating` and `att_heat_demand` among the columns, every state counts as inside the design.
- `profiles`: without a population a character vector sets `expert_group`, or a named list of lists sets any column, e.g. `list("All experts" = list(expert_group = "Energy advisers"))`. With one the same lists select the units whose value is among the given ones: `list("All experts" = list())` is everyone, `list("Advisers with a heat pump" = list(expert_group = "Energy advisers", heat_pump_at_home = 1))` those.
- `population`: `NULL` (a reference expert per profile), or a table with one row per unit: `resp_uid` and the source variables of `make_regressors()` that `at` does not set. Keep only these columns, as each is copied for every state. A unit is an expert (one row per expert) or an answer (one row per expert x vignette).
- `exclude_na` (default `TRUE`): with a population, an effect leaves out the units whose own value of a variable it sets is missing, unless it sets that variable to `NA` in `from` or `to`. A price change from the 25th to the 75th percentile is thus averaged over the experts who reported that price; `n_experts` in the table says how many. `FALSE`: nobody is left out.
- `check_sample` (default `TRUE`): stops if the experts of the population are not those of the model's estimation sample (`sample_hash`). `FALSE` for another population on purpose.
- `n_draws`: Halton draws of the prediction. The Krinsky-Robb draws are those of the results (`N_DRAWS_KR`, 5,000 in a real run). The main set uses `N_DRAWS_PREDICTION` (5,000 in a real run); the other households and the answers `N_DRAWS_PREDICTION_OTHER` (1,000) (Max, 2026-11-14): against 20,000 draws, at standard deviations of the constants as large as the models', 1,000 draws move an effect by at most 0.16 percentage points and a baseline probability by 0.36, 5,000 draws by 0.05 and 0.11 (synthetic (4pe), 2026-11-14).
- `keep_draws` (default `TRUE`): save the Krinsky-Robb draws of the averages in `draws`, for differences between effects later. The estimation scripts keep them for the main set only, as they take about 70 MB per set over observed experts at 5,000 draws, and the file is read and written by every call.
- States go through `make_regressors()`, the same function that built the data, so no variable
  is coded twice. It must keep the columns it is given, make one row per state x alternative
  with the column `alternative`, and must not use `vig_rec`.
- Coefficient names tell how a column enters: `<column>:<technology>` (one coefficient per
  technology, `(Intercept):<technology>` is 1) and `<column>` (one coefficient for all, the value
  differs by alternative). Stops if a coefficient has no column.
- Prediction draws: Halton draws, `qnorm(mlogit:::halton(prime, n_draws, 100))`, primes 2, 3,
  5, ... by random constant, restarting per group. The same draws at the estimates and at every
  Krinsky-Robb draw, so that the spread reflects only the uncertainty in theta. Overflow
  protection as in the old `predict_probabilities()`.
- The Krinsky-Robb loop runs on `n_workers` R sessions (`rscript_args = "--vanilla"`), in
  chunks of draws.

### Four kinds of effect, one function

What the units are decides what an effect is. Every probability is the average of the model's probability over the profile's units, at the Halton draws of the random constants; an effect is the difference of two such averages.

| | `population` | `at` | An effect is |
|---|---|---|---|
| A | `NULL` | the whole reference state | the change at one fictitious reference expert per profile (the earlier "AME") |
| B | the experts | the reference vignette | the average change over the observed experts, each keeping their own characteristics, as if all had seen the reference vignette |
| C | the answers (expert x vignette) | `list()` | the same over the vignettes the experts answered, which is the design's mix of households |
| D | the experts | another household | as B for that household |

```r
# B, and D by another `at`: observed experts, the reference vignette set for everyone
population_experts <- experts %>%
  filter(resp_uid %in% decisions$resp_uid) %>%
  select(resp_uid, all_of(expert_variables))   # the expert's source variables
results_m4pe <- compute_ames(
  results_m4pe, make_regressors, name = "observed_reference",
  at = at_vignette,                      # only the att_* variables
  changes = c(attribute_changes, price_changes, expectation_changes, expert_changes),
  profiles = c(list("All experts" = list()),
               list("Energy advisers" = list(expert_group = "Energy advisers")),
               list("HVAC installers" = list(expert_group = "HVAC installers")),
               list("Chimney sweeps" = list(expert_group = "Chimney sweeps"))),
  population = population_experts
)
# C: the answers, nothing set; each attribute change with `from` at its reference level
# (attribute_changes_answers in the estimation scripts), see the notes below
population_answers <- decisions %>% select(resp_uid, vig_num, all_of(expert_variables), starts_with("att_"))
results_m4pe <- compute_ames(results_m4pe, make_regressors, name = "answers", at = list(),
                             changes = attribute_changes_answers, population = population_answers,
                             profiles = list("All experts" = list()),
                             n_draws = N_DRAWS_PREDICTION_OTHER, keep_draws = FALSE)
```

**The sets of the estimation scripts** (Max, 2026-11-14), for every model until 2026-11-28; in the run of December 2026, every set that applies for R1, the main model and a model the pooled test adopts, and the main set only for every other model (Max, 2026-11-28; `sets_of_model` in section 8 of each script). Each over the experts of the sample by group and pooled: `observed_reference` (B, the main set, `MAIN_AMES` in `config.R`, which leads the workbook and which `compare_models()` reads for the three groups), `observed_inefficient` (oil heating and 200 kWh), `observed_efficient` (built in 2000, 70 kWh, underfloor heating), `observed_old_poor` (a couple in their 60s with an income below 40,000; all D; these three with the changes of the expert's terms only, not of the attributes, since 2026-11-16, Max), `answers` (C, the attribute changes only) and `neutral` (A, one reference expert per group, to compare with earlier results, at the draws of the main set, as it takes about a minute). Each model has the changes of its own terms (`changes_of_model`), so that `compare_models()` counts an effect only the larger model has as an added one. The joint change of all expected rises is dropped (Max, 2026-11-14). For the main model only, `observed_states`: every expert at the reference household, one profile per federal state with experts, the probabilities only (no changes), for the maps of the output script (Claude's proposal, agreed by Max, 2026-11-16).

Notes on the units:

- The change of a variable sets it for every unit that the effect includes: `from = list(price_gas_kwh = q25), to = list(price_gas_kwh = q75)` puts every included expert at the 25th and then at the 75th percentile, whatever they reported; `to` alone moves each expert from their own value, and a unit already at that value is left out. For the usual AME over the answers, give `from` the reference level, as the estimation scripts do for version C. For the effect of not answering, give `from` the reference value (as the lists in the estimation scripts do), so that it is a reporter at the mean against a non-reporter, whatever the unit's own answer. With a population, a variable that one side sets to `NA` has to be set by the other side too: the call stops otherwise, as the experts who did not answer would add an effect of 0 to the average.
- An expert in no profile costs nothing; a profile that selects nobody stops.
- The probabilities are averaged inside the Krinsky-Robb loop, in blocks of units over `n_workers` sessions: `results.rds` holds the averages and nothing at the level of experts or answers. The size of the design matrix (units x states x outcomes x coefficients) is printed, and the call stops above 8 GB.
- The work is about units x states x outcomes x prediction draws x Krinsky-Robb draws, so a call at the 5,000 and 5,000 draws of a real run costs about 125 times the same call in a quick run (`QUICK_RUN` in `config.R`, 1,000 and 200 draws). Timing the quick run on the real data and multiplying by 125 is the best estimate. Measured on synthetic data (2026-11-12), (4pe) of `district_heating.R`: 703 experts, 7 outcomes, 31 changes (52 states per expert), quick-run draws, two sessions: about 130 seconds per call, up to 300 with other jobs on the computer. At full draws that is about 4.5 hours on two sessions and 1 to 1.5 on eight; per 1,000 experts about 1.5 to 3 hours per call on eight sessions. Each estimation script makes five such calls per model, four households and the answers, the main set at 5,000 prediction draws and the other four at 1,000, which costs about a fifth, and less since the households carry only the expert's changes (2026-11-16). The effects over the answers cost two states per answer and change (with `from`), so the attributes alone cost about twice as much as all changes over the experts. The effects of (4) and (4p) cost less over the experts, as they have fewer changes (9 and 29 states per expert, against 52). A reference expert costs a minute; `n_draws` can be lowered per call. Estimated for a full run of both scripts, all sets of every model, eight sessions: about 25 hours; with 5,000 prediction draws for every set, about 65.
- Over all the answers of the sample, the average probabilities need not equal the shares of the recommendations. A multinomial logit with a constant for every outcome reproduces the shares exactly. In a mixed logit, at the maximum, the average of each expert's probabilities given their own answers (their posterior) matches the shares, while `compute_ames()` averages the unconditional probabilities, over the population's distribution of the constants. With large standard deviations of the constants the two can differ by a few points in a correct model, so no message is given (2026-11-14).
- The log says which effects leave experts out of the average (`exclude_na`) and by how many at most, and which effects leave out every unit of every profile and are blank (no change there, outside the design, or not answered). `results.rds` and `results.xlsx` show every count, however small (Max, 2026-11-12): they stay on the secure drive and are not shared. The exhibits of the output script also show every count since 2026-11-24, and may be shared (Max); `check_results.txt` prints every count as it is since 2026-12-04 (Max), and keeps the minimum cell for a probability or an effect averaged over the observed experts.

Adds to `results$ames[[name]]` a list:

| Field | Content |
|---|---|
| `table` | `profile`, `effect`, `outcome`, `p_from`, `p_to`, `ame`, `se`, `z`, `p`, `ci_low`, `ci_high` (ame +- 1.96 se), `ci_low_kr`, `ci_high_kr` (percentiles), `n_units`, `n_experts` (the units and distinct experts the effect averages over: 1 and `NA` for a reference expert, 0 and blank numbers if no unit of the profile is included) |
| `baseline` | `profile`, `outcome`, `probability`, `se`, `ci_low_kr`, `ci_high_kr`, `n_units`, `n_experts`: the units as they are (at `at`) |
| `draws` | per profile: states x outcomes x Krinsky-Robb draws of the averages, states named `baseline`, `<effect>\|from`, `<effect>\|to` (`NaN` for a state that leaves out every unit); `NULL` with `keep_draws = FALSE` |
| `moved_terms` | per effect, the columns of `make_regressors()` that its change moves for at least one unit; added to saved sets when they load (2026-11-16). The output script read them to hide the effects of a term that few experts carry until 2026-11-24, and no longer reads them |
| `at`, `changes`, `profiles`, `n_draws`, `n_draws_kr`, `fingerprint`, `date` | how it was made |
| `population` | `NULL` without a population; otherwise `experts`, `units` and `exclude_na`, no data |

It saves `results.rds` and rewrites `results.xlsx`, and returns the updated `results`. A call with
the same arguments on the same coefficients loads instead of computing.

## `results.xlsx`

The sheets to read come first, with frozen headers: `overview`,
`coefficients_by_technology`, `constants_sd`, `constants_correlations`, then one sheet `ame_<name>` per set of effects (Max, 2026-11-14), the main set (`MAIN_AMES` in `config.R`) first and the others in the order they were first computed, then `effect_definitions` and `choice_counts`. The long sheets with every digit follow, with grey tabs: `fit`, `coefficients`.

An `ame_<name>` sheet has one row per profile x effect x outcome, the probabilities at the baseline first in each profile (`effect` "Probability at the baseline"). Columns: `profile`, `effect`, `outcome`, `experts` (over observed experts or answers: how many the row averages over), `answers` (over answers only), `estimate` (% for a probability, percentage points for an effect), `se` (Krinsky-Robb), `ci_low` and `ci_high` (the 95% Krinsky-Robb percentile interval), `excludes_0` (`yes` or `no`, for an effect), `p_from` and `p_to` (%). Every digit is kept and two are shown; filters are on. A blank effect left out every unit of its profile.

## `compare_models()`

```r
comparison <- compare_models(
  est_dir,
  tests = tribble(
    ~question,                     ~smaller, ~larger,
    "Do the prices matter?",       "m4",     "m4p",
    "Levels or logs?",             "m4p",    "m4pl",
    "Do covariances differ?",      "m4pe",   "m6pe"
  ),
  blocks = list(                                       # optional, Wald tests: by model,
    m4pe = list(                                       #   family and block; Holm within
      "Prices and expectations" = list(                #   each family (2026-11-28)
        prices = c("price", "gas_price_na"),
        expectations = c("expects_rise", "gas_rise_na")
      )
    ),
    m4p = list()                                       # an empty list: validity only
  ),
  ame_name = "at_means",                               # optional, the AMEs to compare
  ame_profiles = EXPERT_GROUPS,                        # optional, the profiles they are read for
  cv_models = c("m4", "m4p", "m4pl", "m4pe", "m6pe"),  # optional, the models to cross-validate
  rule = "first rule",    # or "none": every measure, no proposal (the run of December 2026)
  folder = "model_comparison",  # the folder in est_dir the sheets go to
  ame_threshold = 0.01,   # an AME moving by less than this (1 pp) counts as immaterial
  alpha = 0.05,
  n_fresh_draws = 12,
  n_workers = N_WORKERS
)
```

It reads every model folder in `est_dir` whose sample is that of a model it names, as a larger
model must not lie below any model it nests, whether or not a test names that model; a model on
another sample nests none of them, so its `model.rds` is not read (2026-11-28). `tests` may have no
rows. The rule is at the top of `R/functions/compare_models.R` and in the README. Writes
`<est_dir>/<folder>/model_comparison.rds` and `.xlsx`, one sheet each: `decision`, `validity`
(with the `fingerprint` of each model's results), `fit`, `nested_tests`, `non_nested_tests`,
`fresh_draws`, `cross_validation`, `absolute_fit`, `ame_changes`, `block_tests` (`model`,
`family`, `block`, `statistic`, `df`, `p`, `p_holm`, `rejects_after_holm`), `robust_weights`
(every weight of each robust test: `question`, `smaller`, `larger`, `weight_number`, `weight`;
2026-11-28). The column `final_decision` of `decision` is for the researchers; with
`rule = "none"` the column `proposal` reads "not deciding". A new run overwrites the workbook,
and a workbook with `final_decision` filled in is first kept as a copy,
`model_comparison_<date_time>.xlsx`.

## `pool_tests()`

```r
pooled <- pool_tests(
  arm_dirs = c(fw = file.path(OUTPUT_DIR, "district_heating_grouped"),
               nofw = file.path(OUTPUT_DIR, "no_district_heating_grouped")),
  folder = "comparison_pass_1",   # the comparisons of both arms to pool
  alpha = 0.05,
  output_dir = file.path(OUTPUT_DIR, "pooled_tests")
)
```

The robust LR tests of every nested test that both arms' comparisons hold, pooled (selection
note 3.1 and 3.3; Max, 2026-11-28): the sum of the arms' LRs against the sum of weighted χ²(1)
with the weights of both arms, 10⁶ draws. It stops if an arm's comparison was made on other
estimates than its folder holds (the fingerprints of `validity`). Writes
`<output_dir>/pooled_tests_<folder>.rds` and `.xlsx` and returns a list: `tests`, one row per
test: `question`, `smaller`, `larger`, `arms`, `all_valid`, `lr`, `df`, `p_classical`,
`p_robust`, `critical_value`, `mean_weight`, `lr_noise_sd` (the arms' SDs of the LR on fresh
draws, added in squares), `near_critical_value` (the pooled LR within two of them of the
critical value), `rejects` (every model valid in every arm, the robust test computed in every
arm, and the robust p below alpha), `verdict`, `by_arm`; `weights`, by arm; `fingerprints`, of
the results each arm compared, which the scripts of the next pass check; `folder`, `alpha`,
`robust_draws`, `date`. `R/run_pooled_tests.R` calls it for each pass that both grouped scripts
have finished.

`ame_changes` has three quantities per test: `AME`, the effects both models define alike, as the
change between them; `AME the larger model adds`, the effects only the larger model has, as the
change from 0; and `baseline probability`. The rule's 1 pp step counts the rows of the first two
that move by 1 pp, an added AME only if its 95% Krinsky-Robb interval (`ci_low_kr`, `ci_high_kr`)
excludes 0 (Max, 2026-11-09). An effect of the same name that the two models define differently
counts in neither. The estimation scripts compare the main set, `observed_reference`, for the
three groups only (`ame_profiles = EXPERT_GROUPS`, Max, 2026-11-14): the pooled row's interval is
narrower than its groups', so it could let an added AME count where no group's would.

## `heterogeneity_measures()`

```r
heterogeneity_measures(
  est_dir = file.path(OUTPUT_DIR, "district_heating_grouped"),
  comparisons = tribble(~smaller, ~larger, "r1", "r2"),
  characteristic_columns = CHARACTERISTIC_COLUMNS
)
```

The measures of R1 and R2 of the heterogeneity note (sections 3 to 7), from the saved models of one estimation folder (2026-12-01). `R/run_heterogeneity.R` calls it for every folder, after the estimation scripts and before `R/run_output.R`. A comparison is a smaller model and a larger one that adds terms of the expert, on the same sample: R1 and the main model, and the main model and each reference model. A comparison whose models the folder does not have yet is left out, and named. It reads `results.rds` and `scores.rds` of both models and `model.rds` of the larger, so it runs on the secure drive; it writes aggregates only, to `<est_dir>/heterogeneity/heterogeneity.rds` and `.xlsx`, and loads them again when no input, setting or code has changed.

It stops if the larger model does not nest the smaller on the same sample, if a `scores.rds` does not belong to its `results.rds`, if the joint covariance matrix of the two models does not reproduce each model's own, if a term the larger model adds varies within an expert (the slope model), if a term it adds has no characteristic in `CHARACTERISTIC_COLUMNS`, or if the data do not hold the design's 128 houses.

`heterogeneity.rds` is a list:

- `spread`: one row per model, measure and contrast: `model`, `measure`, `technology_1`, `technology_2` (the reference for a technology against it; NA for the sum over all pairs), `estimate`, `ci_low`, `ci_high` (percentiles of the model's own Krinsky-Robb draws). The measures per technology: `sd`, `p90_p10`, `mor`, `icc`, `var_house`, `mor_house`, `mor_house_bias` (without an interval), `or_demand` (the demand OR: one expert's odds at a house built in 1970 with 200 kWh/m² over those at 70 kWh/m², exp(b_200 − b_70), signed and without a correction for noise, as the estimate of a single contrast is unbiased for the log odds ratio; Max, 2026-12-02, the contrast Claude's proposal, open), `share_house`, `share_expert`, `share_noise`; per pair of outcomes: `pair_sd`, `pair_p90_p10`, `pair_mor`, `variance_error_share` (without an interval); `sum_pairs_technologies`, the sum over the pairs of technologies of the variances of the differences of the leanings, the headline, and `sum_pairs`, the same over every pair of outcomes, "no recommendation" included (Max, 2026-12-01: "no recommendation" is no technology, and it also holds free text that could not be coded; `NO_RECOMMENDATION`).
- `explained`: one row per comparison, measure and contrast (each pair of outcomes, "All pairs of technologies", the headline, and "All pairs", "no recommendation" included): `var_smaller`, `var_larger`, `var_shift` (the variance over the experts of the shift the added terms give, less the noise of their coefficients), `share_residual` (a), `share_direct` (b), `share_within` (b'), with intervals from draws of the joint sandwich over the experts' stacked scores, seeded `HETEROGENEITY_SEED`.
- `characteristics`: each characteristic's Shapley part per technology against the reference: `shapley_share` (of the smaller model's variance; the parts add to share (b)) and `shapley_of_explained` (of `var_shift`).
- `superiority`: the probability of superiority of each term the larger model adds with one coefficient per technology: `column`, `characteristic`, `unit` (1, or the interquartile range of a term centred at its mean), `gamma`, `estimate`, intervals from the larger model's Krinsky-Robb draws.
- `comparisons`: one row per comparison: `smaller`, `larger`, `n_experts`, `n_houses`, `n_draws_joint`, `n_draws_kr`, `joint_difference`; and `run`, `date`, `fingerprint`.

A variance of fitted values (of x'β over the houses, of the shift over the experts, and each Shapley part) subtracts the noise of the coefficients, tr(SV), at the estimate and twice in each draw, so that the draws centre on the estimate (Claude's proposal, agreed by Max, 2026-12-01). The MORs, the house MOR and the expert's, and the SDs of the random constants are reported as estimated, as is usual, so that the house and the expert are compared alike; both MORs are somewhat too large by the estimation error. How much is kept as a check, not taken off, and shown in `check_results.txt`: `mor_house_bias`, the mean of the log house MOR over the Krinsky-Robb draws less its value at the estimate (a parametric bootstrap), and `variance_error_share`, per pair of outcomes, the first-order estimation error in the variance of the pair's leanings, the sum over the columns of L of Var(L_ak − L_bk), as a share of that variance (Claude's proposal, agreed by Max, 2026-12-02). From 2026-12-01 to 2026-12-02 each pair of houses had (x_v − x_w)'V(x_v − x_w) taken off its square, with a floor at 0; in a simulation that put the median below the truth by more than the bias it removed. Every term the larger model adds counts among what explains, whether asked before or after the vignettes, the degree days included (Max, 2026-12-01). The probability of superiority of a continuous term compares its 25th with its 75th percentile over the completed questionnaires of both arms (`reference_values.rds`), as the AMEs do; the continuous terms are listed by name in `CONTINUOUS_COLUMNS`. `final_models()` gives the final R1 and main model from the pooled test of pass 1, for `R/run_heterogeneity.R` and `R/run_output.R`, so that no verdict is written into the code.

Each comparison saves the fingerprints of the two models' results (`fingerprint_smaller`, `fingerprint_larger`). The output script shows the measures only if they equal those of the `results.rds` it collected; otherwise, or for a file without them, block F is left out and the deck says why (it fails closed). A run that stops deletes the old file first, so nothing stale is left.

## The output script: `R/run_output.R`

The exhibits of the models for the paper, from what the estimation scripts saved (Max, 2026-11-16): the settings in `R/run_output.R`, the functions in `R/model_output/` (not `R/output/`, as `.gitignore` ignores every folder of that name). Run it after the estimation scripts; it reads no `model.rds` and computes no effect again, so it takes minutes, and a run with nothing changed writes nothing (`fingerprint.rds`).

```text
<OUTPUT_DIR>/exhibits/
  <estimation folder>/   tables/ figures/ maps/ exhibits.csv exhibits.pdf   one per run
  across_runs/           the same, for the arms and the outcomes as one or apart
  numbers.tex            LaTeX macros of the numbers the text quotes
  log.txt                every message and warning of the last run
```

**What it reads.** `run_info.rds` of each estimation folder (`sample_label`, `arm`, `variant`; section 2 of every estimation script writes it since 2026-11-16, and a folder without it is left out and named; a new variant script gives its run a `variant` of its own, with its label in `VARIANT_LABELS`), `results.rds` of every model, `model_comparison.rds`, and the column `final_decision` of `model_comparison.xlsx`, which only the workbook holds. After a new run of `compare_models()` your decisions are in the dated copy of the workbook and show as "open" until entered again.

**What you set**, at the top of `R/run_output.R`: the main run of each arm (`main_runs`), the runs with the gas and the oil heating apart (`separate_runs`), the main model, the models that get every exhibit (`full_models`), the comparisons within a run (`models_compared`), the numbers the text quotes (`text_numbers`), and the estimation folders it leaves out (`runs_left_out`, with what the exhibits lose by it; since 2026-12-01 `district_heating`, whose models of November have terms the code no longer labels). Everything else it finds: runs, models, sets of effects, profiles, outcomes, effects and terms. A new model gets its own exhibits and enters a comparison once it is named there; a model a run does not have is left out of that comparison and named. A term, effect, set, model or outcome without a label in `labels.R` (`TERM_LABELS`, `EFFECT_LABELS` with its block and unit, `SET_LABELS`, `MODEL_LABELS`, `OUTCOME_LABELS`, `OUTCOME_COLOURS`) stops it, with the list of every label missing.

**The exhibits.** Each folder has a deck, `exhibits.pdf`, one frame per exhibit, with what was left out, and why, on its last page.

| Block | Exhibits |
|---|---|
| A. The main model | its coefficients (each group's own constant, the terms by technology, the terms with one coefficient, the spread of the random constants); the standard deviations and correlations of the constants; the effects of the main set as a table per profile and per outcome, and as figures by block, for all experts and by group; for every model that gets every exhibit, slide versions of the household's coefficients and of the main set's baseline and household effects for all experts (`tab_coefficients_<model>_household`; the effects in two tables, `tab_effects_<model>_household` with the baseline, the couple and their heating, and `tab_effects_<model>_building` with the year, the heat demand and the distribution; with their standard errors, never the stars alone (Max, 2026-12-02); the outcomes in a word as in block F; placement `slides` in `exhibits.csv`, as they shorten tables of the paper; Claude's proposal, 2026-12-02, open); the effects over the answers; the expert's terms at the four households; the probabilities at the four households |
| B. Robustness of its effects | the attribute effects under three definitions (a reference expert, the observed experts, the answers); the differences between the groups, from the Krinsky-Robb draws of the main set |
| C. The models compared | per comparison of the settings: fit and the test against the model before with the rule's proposal and your decision; the terms with one coefficient and the spread of the constants; the coefficients of each outcome; the effects of the main set in each model; then every question of the rule, how each estimation ended, and the predicted against the observed shares |
| D. Every other model | its coefficients, constants, and the effects of the main set for all experts |
| E. Maps | the probability of each recommendation at the reference household by state, from the set `observed_states` of the main model: any set of the main model whose profiles are all federal states is drawn as maps |
| F. How much the experts differ (R1, R2) | from `heterogeneity/heterogeneity.rds` (2026-12-01), per model: the SD of each leaning with P90/P10, the MOR, the house MOR, the demand OR (Max, 2026-12-02) and the ICC (`tab_spread_<model>`); the shares of house, expert and noise (`tab_variance_parts_<model>`); every pair of outcomes as SDs (`tab_pairs_<model>`) and as MOR with P90/P10 (`tab_pairs_odds_<model>`); the map of the outcomes (`fig_pairs_map_<model>`). Per comparison, named by its larger model: the shares (a), (b) and (b') per technology and over all pairs (`tab_explained_<larger>`), per pair (`tab_explained_pairs_<larger>`), each characteristic's Shapley part (`tab_shapley_<larger>`), the probability of superiority of each term (`tab_superiority_<larger>`). Unlike the other blocks, these tables give 95% percentile intervals in brackets below the estimates rather than standard errors with stars, as SDs, ratios of odds and shares are bounded and skewed (Claude's proposal, agreed by Max, 2026-12-01); the tables of the pairs as odds, the shares per pair, the Shapley parts and the probability of superiority give the estimates alone, with their intervals in `heterogeneity.xlsx` |
| Across runs | the arms side by side (figures by block, a table per outcome, the models and the rule's questions, the households); in each arm the gas and the oil heating as one outcome or apart, on the outcomes both have, and the grouped outcome against the sum of its parts |

**Conventions** (Max, 2026-11-16). Tables give standard errors in parentheses and stars at 10, 5 and 1% (for the effects from the Krinsky-Robb standard error), figures the 95% Krinsky-Robb percentile interval. A row shows a group's own value: the constant plus the group's shift, its standard error from the clustered covariance of the sum. The models are numbered (1), (2), ... in a table, each with what it adds (`MODEL_LABELS`). The arms are compared side by side, without a test of their difference, as they are not randomised. The correlations of the constants are a table. The gas or oil heating has the gas heating's colour. The notes of every table and figure that shows a term of the expert (its characteristics, reported prices or price expectations) say that only the household's attributes are assigned at random, so the estimates of those terms are associations, not causal effects (Max, 2026-11-17; `association_note()` in `estimate_exhibits.R`). Since 2026-11-23 (Claude's proposals, agreed by Max): the notes of a table of effects say that its stars take the effect over its Krinsky-Robb standard error as normal, while the figures show the percentile interval of the same draws, which can differ where the draws are skewed (`set_note()`); the stars of the differences between groups are after Holm's correction over the three pairs of each effect and outcome, where a pair counts if the change applies to both groups; the notes and captions call the main model "the main model" rather than giving its code, and every table that lists models by their code (every question of the rule, in each run and in both arms; how each estimation ended) explains the codes in its notes (`MODEL_CODES_NOTE` in `labels.R`).

**No minimum cell** (Max, 2026-11-24: the rule on showing individual results does not apply to the output of the models): the exhibits show every coefficient, own constant, standard deviation and correlation of the constants, effect, probability and state, however few experts are behind it, and every cell of the fit to the observed shares (`compare_models()` no longer needs 10 decisions for a level since 2026-11-24, Max). `collect_results()` gives every cell the status "shown", or "not applicable" for an effect that leaves out every unit. Until 2026-11-24 a cell over fewer than 10 experts was hidden, and so was a coefficient that fewer than 10 experts carried, with every effect that moves its term; that code is in the git history (commit 2c3379d). `check_results.R` keeps the minimum cell, as its file comes to Claude: a probability or an effect averaged over fewer than 10 observed experts prints as "<10". Its counts and shares print as they are since 2026-12-04 (Max). The table of the rule's questions has the rule's largest change of an effect as a column (Max, 2026-11-24): the larger of the largest change in an effect both models share and the largest effect only the larger model has, in the set the rule reads. The exhibits and their decks may go to the coauthors and into the paper as they are (Max, 2026-11-24).

**Krinsky-Robb draws** are paired only within one model, for the differences between groups and the sums of outcomes: every model draws them from the same seed (`post_estimation()`), so the draws of two models are tied in a way that has nothing to do with their sampling.
