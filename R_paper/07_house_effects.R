################################################################################
# 07_house_effects.R — question 1: how the advice depends on the house, from
#                      Model 1 (`house`): the effect of each change of the
#                      house at the reference vignette; the attributes'
#                      coefficients in Models 1 and 2 side by side; the
#                      Wald tests of the attributes in both (Model 1's quoted,
#                      Model 2's the protocol's, as the check); the fit of the
#                      five models
# Inputs : MODELS_DIR/<arm>/<fit>/results.rds and jackknife.rds of the five
#          fits, MODELS_DIR/<arm>/cells.rds and nesting.rds
#          (06_estimate_models.R); CLEAN_DATA_DIR/sample.rds, answers.rds and
#          reference_values.rds
# Outputs: EXHIBITS_DIR/figures/fig_house_effects.pdf;
#          EXHIBITS_DIR/tables/tab_house_effects.tex,
#          tab_house_coefficients_<arm>.tex, tab_house_tests.tex, tab_fit.tex;
#          numbers.tex; the list of exhibits; RESULTS_DIR/house.rds
#          (aggregates, which check_results.R reads); the effects in
#          MODELS_DIR/<arm>/house/jackknife/results.rds
# Checks : the fits are of the sample of the reference values and each
#          jackknife of its fit (load_fit()); every effect is computed. No
#          minimum cell (Max, 2026-11-24 and 2026-12-04, project profile)
################################################################################
# Model 1 answers question 1 (decisions of 3 December, 8.3): the attributes of
# the house and a random constant per option, nothing that was asked after the
# vignettes. As the houses were drawn at random, independently of the experts,
# Model 2 estimates the same coefficients of the attributes; the appendix shows
# both side by side.
# The effects: at the reference vignette, each change of one attribute from its
# reference level, and year and demand together, for an expert drawn at random
# from the arm, that is averaged over the random constants; in Model 1 that is
# the same for every expert, so one expert stands for all (compute_ames()
# without a population). Standard errors from Krinsky-Robb draws of the
# jackknife's covariance matrix (README, "Changes to the protocol",
# 2026-12-04).
# Tests: the Wald test of each attribute across the options, with Holm over the
# attributes (README, "How models are compared"), in Model 1, whose tests the
# text quotes for question 1, as its coefficients and effects come from Model 1,
# and in Model 2, where the protocol makes them, as the check (Max, 2026-12-08:
# README, "Changes to the protocol"; until then the text quoted Model 2's,
# decisions of 3 December, 15.6); with the jackknife's variance, which leaves
# out a direction that one expert alone holds up (14.4, agreed on 2026-12-06),
# and the sandwich's as the check.

source(file.path("R_paper", "setup.R"))
SCRIPT_NAME <- "07_house_effects.R"
FITS <- c("house", "main", "facts", "house_without_yd", "main_without_yd")
HOUSE_TERMS <- c(ATTRIBUTE_TERMS, YEAR_X_DEMAND)
# The attributes and the effects in the names of the numbers of the text
# (letters only)
HOUSE_MACRO_NAMES <- c(
  age_60 = "AgeSixty",
  income_low = "IncomeLow",
  heating_oil = "HeatingOil",
  replacement_urgent = "ReplacementUrgent",
  built_2000 = "BuiltTwoThousand",
  demand_70 = "DemandSeventy",
  demand_200 = "DemandTwoHundred",
  floor_heating = "FloorHeating",
  built_2000_x_demand_70 = "YearDemand",
  built_2000_demand_70 = "BuiltTwoThousandDemandSeventy"
)

# 1. Data ----------------------------------------------------------------------
sample <- readRDS(file.path(CLEAN_DATA_DIR, "sample.rds"))
answers <- readRDS(file.path(CLEAN_DATA_DIR, "answers.rds"))
reference_values <- readRDS(file.path(CLEAN_DATA_DIR, "reference_values.rds"))
check_unique(sample, "resp_uid")
check_unique(answers, c("resp_uid", "vig_num"))

# 2. Per arm: the fits, the cells behind the coefficients, the tests -----------
fits <- list()
technologies <- list()
fingerprints <- list()
tests <- tibble()
fit_table <- tibble()
for (arm_code in ARMS) {
  fits[[arm_code]] <- list()
  fingerprints[[arm_code]] <- list()
  for (fit_name in FITS) {
    fits[[arm_code]][[fit_name]] <- load_fit(arm_code, fit_name, reference_values)
    fingerprints[[arm_code]][[fit_name]] <- fits[[arm_code]][[fit_name]]$copy$fingerprint
  }
  technologies[[arm_code]] <- technologies_of(fits[[arm_code]]$house$results)

  # (a) The cells behind each coefficient of Models 1 and 2: the marks of a
  # coefficient on fewer than MIN_N experts and of one that one expert alone
  # holds up (functions/jackknife.R)
  cells <- readRDS(file.path(MODELS_DIR, arm_code, "cells.rds"))
  mixers <- option_mixers(answers %>%
                            filter(arm == arm_code))
  for (fit_name in c("house", "main")) {
    fits[[arm_code]][[fit_name]]$support <-
      coefficient_cells(fits[[arm_code]][[fit_name]]$results, cells, mixers)
  }

  # (b) The Wald tests of the attributes, in Models 2 and 1, with the
  # jackknife's variance and with the sandwich's
  for (fit_name in c("main", "house")) {
    fit <- fits[[arm_code]][[fit_name]]
    families <- test_families(fit$results, arm_code)["The attributes of the house"]
    tests <- bind_rows(
      tests,
      wald_tests(fit$results, fit$jackknife$vcov, families,
                 directions = alone_directions(fit$results, cells)) %>%
        mutate(arm = arm_code, fit = fit_name, variance = "jackknife"),
      wald_tests(fit$results, fit$results$vcov, families) %>%
        mutate(arm = arm_code, fit = fit_name, variance = "sandwich")
    )
  }

  # (c) The fit of each model, and whether it ends at least as high as every
  # fit it nests (the protocol's validity, README): on its own simulated
  # likelihood, at the maximum of the fit it nests (nesting.rds of 06,
  # nested_fit_gains(); Max, 2026-12-09, decisions 34.3 (i)), as with
  # importance sampling the fits' own log-likelihoods come from draws placed by
  # different proposals. 07 stops here where nesting.rds is of other fits, and
  # in a run with importance sampling also where it is missing; on plain draws
  # without it, the fits' own log-likelihoods are on the same draws.
  results_of_arm <- list()
  for (fit_name in FITS) {
    results_of_arm[[fit_name]] <- fits[[arm_code]][[fit_name]]$results
  }
  nesting <- nested_fit_gains(file.path(MODELS_DIR, arm_code), results_of_arm)
  if (nesting$source %in% c("missing", "of other fits")) {
    stop("nesting.rds of arm ", arm_code, " is ", nesting$source, ": run ",
         "06_estimate_models.R ", arm_code, " again")
  }
  for (fit_name in FITS) {
    results <- fits[[arm_code]][[fit_name]]$results
    below <- nesting$pairs$below[nesting$pairs$larger == fit_name]
    above_nested <- NA
    if (length(below) > 0) {
      above_nested <- !any(below)
    }
    fit_table <- bind_rows(fit_table, tibble(
      arm = arm_code,
      fit = fit_name,
      experts = results$fit$n_experts,
      answers = results$fit$n_choices,
      parameters = results$fit$n_parameters,
      log_likelihood = results$fit$log_likelihood,
      mcfadden_r2 = results$fit$mcfadden_r2,
      scaled_gradient = results$diagnostics$scaled_gradient,
      condition_number = results$diagnostics$condition_number,
      above_nested = above_nested
    ))
  }
}
n_draws_model <- fits[[ARMS[1]]]$house$results$fit$n_draws_per_expert
n_draws_kr <- fits[[ARMS[1]]]$house$copy$n_draws_kr
for (arm_code in ARMS) {
  for (fit_name in FITS) {
    if (fits[[arm_code]][[fit_name]]$results$fit$n_draws_per_expert != n_draws_model ||
        fits[[arm_code]][[fit_name]]$copy$n_draws_kr != n_draws_kr) {
      stop("The fits differ in their number of draws, which the deck and the report quote once")
    }
  }
}

# 3. The effects of the house in Model 1 ---------------------------------------
#' From one row per state, with the source variables, to the regressors in one
#' row per state x option, as 06_estimate_models.R builds them; arm_code is the
#' arm of the loop below
make_regressors <- function(states) {
  states <- code_attributes(states)
  states <- code_characteristics(states, reference_values, arm_code)
  expand_options(states, arm_code)
}
profiles <- list()
profiles[[ALL_EXPERTS]] <- list()
effects <- list()
for (arm_code in ARMS) {
  changes <- effect_changes(arm_code, reference_values)
  copy <- compute_ames(fits[[arm_code]]$house$copy, make_regressors, name = "house",
                       at = c(reference_vignette(),
                              reference_expert(reference_values, arm_code)),
                       changes = changes$attributes, profiles = profiles)
  effects[[arm_code]] <- copy$ames$house
  if (anyNA(effects[[arm_code]]$table$ame)) {
    stop("An effect of the house is blank in arm ", arm_code, ": ",
         paste(unique(effects[[arm_code]]$table$effect[is.na(effects[[arm_code]]$table$ame)]),
               collapse = ", "))
  }
}

# Aggregates only, with the fingerprints of the results they were computed
# from (project profile) and the state of the code
support <- list()
effect_tables <- list()
for (arm_code in ARMS) {
  support[[arm_code]] <- list(house = fits[[arm_code]]$house$support,
                              main = fits[[arm_code]]$main$support)
  effect_tables[[arm_code]] <- list(table = effects[[arm_code]]$table,
                                    baseline = effects[[arm_code]]$baseline)
}
saveRDS(list(sample_hash = reference_values$sample_hash,
             code_state = record_code_state(),
             fingerprints = fingerprints,
             n_draws_kr = n_draws_kr,
             tests = tests,
             fit_table = fit_table,
             effects = effect_tables,
             support = support),
        file.path(RESULTS_DIR, "house.rds"))

# 4. What the tables share -----------------------------------------------------
all_technologies <- names(OUTCOME_LABELS)[names(OUTCOME_LABELS) %in%
                                            unlist(technologies)]
all_options <- c(REFERENCE_OPTION, all_technologies)
effect_labels <- setNames(EFFECT_LABELS$label, EFFECT_LABELS$effect)
term_labels <- setNames(TERM_LABELS$label, TERM_LABELS$term)
exhibits <- tibble()
numbers <- character(0)

# 5. The effects of the house --------------------------------------------------
# One panel per arm: the probability at the reference vignette, then each
# change; below each number its standard error
cells <- tibble()
panels <- c()
for (arm_code in ARMS) {
  table <- effects[[arm_code]]$table
  baseline <- effects[[arm_code]]$baseline
  options_of_arm <- c(REFERENCE_OPTION, technologies[[arm_code]])
  row_estimate <- tibble(label = latex_text("Probability at the reference vignette (%)"))
  row_se <- tibble(label = "")
  for (option in all_options) {
    row_estimate[[option]] <- ""
    row_se[[option]] <- ""
    if (option %in% options_of_arm) {
      baseline_row <- baseline %>%
        filter(profile == ALL_EXPERTS, outcome == option)
      row_estimate[[option]] <- fmt_num(100 * baseline_row$probability, 1)
      row_se[[option]] <- paste0("(", fmt_num(100 * baseline_row$se, 1), ")")
    }
  }
  cells <- bind_rows(cells, row_estimate, row_se)
  effect_names <- unique(table$effect)
  for (effect_name in effect_names) {
    row_estimate <- tibble(label = latex_text(effect_labels[[effect_name]]))
    row_se <- tibble(label = "")
    for (option in all_options) {
      row_estimate[[option]] <- ""
      row_se[[option]] <- ""
      if (option %in% options_of_arm) {
        effect_row <- table %>%
          filter(profile == ALL_EXPERTS, effect == effect_name, outcome == option)
        row_estimate[[option]] <- fmt_num(100 * effect_row$ame, 1)
        row_se[[option]] <- paste0("(", fmt_num(100 * effect_row$se, 1), ")")
      }
    }
    cells <- bind_rows(cells, row_estimate, row_se)
  }
  panels[latex_text(ARM_LABELS[[arm_code]])] <- 2 * (1 + length(effect_names))
}
# The effects are for an expert drawn at random from the arm, averaged over the
# random constants; built in 2000 at 70 kWh/m² is both together, from 1970 at
# 120 kWh/m², with the term for that combination; the standard errors over the
# Krinsky-Robb draws of the jackknife's covariance matrix. The notes say it
# short since 2026-12-09 (Q3 (a)), the reading guide and the report in full.
id <- "tab_house_effects"
table_custom(
  cells, file.path(EXHIBITS_DIR, exhibit_path(id, "table")),
  notes = latex_text(paste(
    note_start(sample, "Model 1"), "First row: each option's probability at the",
    "reference vignette, in percent. Below: its change, in percentage points,",
    "when one attribute moves from its reference level; built in 2000 at 70",
    "kWh/m²: both at once. Standard errors in parentheses (jackknife).",
    short_columns_note(all_options)
  )),
  col_names = c("", label_of(all_options, OUTCOME_LABELS_SHORT, "outcome")),
  panels = panels
)
exhibits <- bind_rows(exhibits, exhibit_row(
  "house", id, "table", "The changes in probability with each attribute of the house",
  "appendix"
))

# The same numbers as a figure, in the main part, the table in the backup (Max,
# 2026-12-09, ToDos/exhibits_plan_261209.md, 2.1 and Q4 (a)): each change with
# its 95% interval from the Krinsky-Robb draws, and in the first row of each
# panel the probability at the reference vignette (Max, 2026-12-09)
points <- tibble()
baselines <- tibble()
for (arm_code in ARMS) {
  table <- effects[[arm_code]]$table %>%
    filter(profile == ALL_EXPERTS)
  points <- bind_rows(points, tibble(
    arm = arm_code,
    option = table$outcome,
    change = label_of(table$effect, effect_labels, "effect"),
    estimate = 100 * table$ame,
    ci_low = 100 * table$ci_low_kr,
    ci_high = 100 * table$ci_high_kr
  ))
  baseline <- effects[[arm_code]]$baseline %>%
    filter(profile == ALL_EXPERTS)
  baselines <- bind_rows(baselines, tibble(
    arm = arm_code,
    option = baseline$outcome,
    probability = 100 * baseline$probability,
    se = 100 * baseline$se
  ))
}
# A change without an interval would be drawn as a hollow point; Model 1 has no
# cell of a characteristic that could leave one without
if (anyNA(points$ci_low) || anyNA(points$ci_high)) {
  stop("An effect of the house has no interval")
}
exhibits <- bind_rows(exhibits, effect_figures(
  points, baselines, "fig_house_effects", "house",
  "How does each attribute of the house change the advice?", "main",
  note = paste(
    note_start(sample, "Model 1"), "First row: each option's probability at the",
    "reference vignette, in percent, with its standard error. Below: its change,",
    "in percentage points, when one attribute moves from its reference level,",
    "with 95% intervals (jackknife). Built in 2000 at 70 kWh/m²: both at once."
  )
))

# The numbers of the text: per arm and option, the probability at the reference
# vignette, every effect with its standard error, and, since 2027-01-02 (Max, for
# the introduction and section 5.1, where they were typed),
#   houseProb<Change><Option><Group>     the probability after the change, in
#                                        percent: that at the reference vignette
#                                        plus the effect, before rounding
#   houseEffectBuiltTwoThousandAtSeventy<Option><Group>   the effect of built in
#                                        2000 on the house at 70 kWh/m²: that of
#                                        both changes at once less that of 70
#                                        kWh/m² alone
#   houseBaselineRenewable<Group>        the heat pump, the hybrid, the pellet and
#                                        the district heating (where it was an
#                                        option) together at the reference
#                                        vignette, as in shareRecRenewable of 03
# None of the three has a standard error, so the text gives them as they are and
# does not say that one differs from 0 or from another number. Every effect starts
# at the reference vignette (effect_changes())
stopifnot(all(RENEWABLE_OPTIONS %in% all_options))
for (arm_code in ARMS) {
  arm_macro <- str_to_title(arm_code)
  table <- effects[[arm_code]]$table
  baseline <- effects[[arm_code]]$baseline
  renewable_rows <- baseline %>%
    filter(profile == ALL_EXPERTS, outcome %in% RENEWABLE_OPTIONS)
  numbers[paste0("houseBaselineRenewable", arm_macro)] <-
    fmt_num(100 * sum(renewable_rows$probability), 1)
  for (option in c(REFERENCE_OPTION, technologies[[arm_code]])) {
    option_macro <- OUTCOME_MACRO_NAMES[[option]]
    baseline_row <- baseline %>%
      filter(profile == ALL_EXPERTS, outcome == option)
    numbers[paste0("houseBaseline", option_macro, arm_macro)] <-
      fmt_num(100 * baseline_row$probability, 1)
    for (effect_name in unique(table$effect)) {
      effect_row <- table %>%
        filter(profile == ALL_EXPERTS, effect == effect_name, outcome == option)
      name <- paste0("houseEffect", HOUSE_MACRO_NAMES[[effect_name]], option_macro,
                     arm_macro)
      numbers[name] <- fmt_num(100 * effect_row$ame, 1)
      numbers[paste0(name, "Se")] <- fmt_num(100 * effect_row$se, 1)
      numbers[paste0("houseProb", HOUSE_MACRO_NAMES[[effect_name]], option_macro,
                     arm_macro)] <-
        fmt_num(100 * (baseline_row$probability + effect_row$ame), 1)
    }
    of_option <- table %>%
      filter(profile == ALL_EXPERTS, outcome == option)
    numbers[paste0("houseEffectBuiltTwoThousandAtSeventy", option_macro, arm_macro)] <-
      fmt_num(100 * (of_option$ame[of_option$effect == "built_2000_demand_70"] -
                       of_option$ame[of_option$effect == "demand_70"]), 1)
  }
}

# 6. The coefficients of the house in Models 1 and 2 ---------------------------
house_term_labels <- setNames(label_of(HOUSE_TERMS, term_labels, "term"), HOUSE_TERMS)
for (arm_code in ARMS) {
  panel_fits <- list()
  panel_fits[[FIT_LABELS_SHORT[["house"]]]] <- fits[[arm_code]]$house
  panel_fits[[FIT_LABELS_SHORT[["main"]]]] <- fits[[arm_code]]$main
  table_cells <- coefficient_table_cells(panel_fits, house_term_labels,
                                         technologies[[arm_code]])
  id <- paste0("tab_house_coefficients_", arm_code)
  table_custom(
    table_cells$cells, file.path(EXHIBITS_DIR, exhibit_path(id, "table")),
    notes = latex_text(paste(
      note_start(sample, "Models 1 and 2", arm_code), "Coefficients in log-odds,",
      "per option against the heat pump and each attribute's reference level. In",
      "parentheses: jackknife, then sandwich standard errors.",
      MARKS_NOTE, short_columns_note(technologies[[arm_code]])
    )),
    col_names = c("", label_of(technologies[[arm_code]], OUTCOME_LABELS_SHORT, "outcome")),
    panels = table_cells$panels
  )
  exhibits <- bind_rows(exhibits, exhibit_row(
    "house", id, "table",
    paste0("The coefficients of the house in Models 1 and 2. ", ARM_LABELS[[arm_code]]),
    "appendix"
  ))
}

# The largest odds ratio, exp of the absolute coefficient, among the attributes
# other than the heat demand, over every option and both arms in Model 1, which
# section 5.2 of the paper sets against the smallest median odds ratio (Max,
# 2026-12-28). It takes each attribute at the reference vignette: at 70 kWh/m² the
# construction year's odds ratio also holds the term of the two together, and
# can be the larger one, so the largest of these is a number of its own
other_attributes <- setdiff(ATTRIBUTE_TERMS, c("demand_70", "demand_200"))
odds_ratios <- c()
odds_ratios_year_70 <- c()
for (arm_code in ARMS) {
  coefficients <- fits[[arm_code]]$house$jackknife$se
  for (option in technologies[[arm_code]]) {
    parameters <- paste0(other_attributes, ":", option)
    # Built in 2000 rather than 1970, at 70 kWh/m²
    parameters_year_70 <- paste0(c("built_2000", YEAR_X_DEMAND), ":", option)
    if (!all(c(parameters, parameters_year_70) %in% coefficients$parameter)) {
      stop("Model 1 of arm ", arm_code, " lacks a coefficient of the attributes for ",
           option)
    }
    estimates <- coefficients$estimate[match(parameters, coefficients$parameter)]
    odds_ratios <- c(odds_ratios, exp(abs(estimates)))
    estimates <- coefficients$estimate[match(parameters_year_70, coefficients$parameter)]
    odds_ratios_year_70 <- c(odds_ratios_year_70, exp(abs(sum(estimates))))
  }
}
numbers["houseOddsRatioLargestOther"] <- fmt_num(max(odds_ratios), 1)
numbers["houseOddsRatioLargestYearAtSeventy"] <- fmt_num(max(odds_ratios_year_70), 1)

# 7. The Wald tests of the attributes ------------------------------------------
test_columns <- tribble(
  ~fit,    ~variance,   ~column,
  "house", "jackknife", "df",
  "house", "jackknife", "statistic",
  "house", "jackknife", "p",
  "house", "sandwich",  "p",
  "main",  "jackknife", "df",
  "main",  "jackknife", "statistic",
  "main",  "jackknife", "p",
  "main",  "sandwich",  "p"
)
cells <- tibble()
panels <- c()
for (arm_code in ARMS) {
  blocks_of_arm <- unique(tests$block[tests$arm == arm_code])
  for (block_name in blocks_of_arm) {
    row <- tibble(label = latex_text(term_labels[[block_name]]))
    for (k in seq_len(nrow(test_columns))) {
      test <- tests %>%
        filter(arm == arm_code, fit == test_columns$fit[k],
               variance == test_columns$variance[k], block == block_name)
      if (nrow(test) != 1) {
        stop("No test of ", block_name, " in ", test_columns$fit[k], ", arm ", arm_code)
      }
      text <- p_text(test$p_holm)
      if (test_columns$column[k] == "df") {
        text <- fmt_int(test$df)
        if (test$left_out > 0) {
          text <- paste0(text, MARK_ALONE)
        }
      }
      if (test_columns$column[k] == "statistic") {
        text <- fmt_num(test$statistic, 1)
      }
      row[[paste(test_columns$fit[k], test_columns$variance[k],
                 test_columns$column[k])]] <- text
    }
    cells <- bind_rows(cells, row)
  }
  panels[latex_text(ARM_LABELS[[arm_code]])] <- length(blocks_of_arm)
}
id <- "tab_house_tests"
table_custom(
  cells, file.path(EXHIBITS_DIR, exhibit_path(id, "table")),
  notes = latex_text(paste(
    note_start(sample, "Models 1 and 2"), "Wald test that all coefficients of an",
    "attribute are 0: Model 1's quoted, Model 2's the protocol's check. Jackknife",
    "variance, the sandwich as a check; p after Holm over the attributes. b: one",
    "expert alone fills a cell, and df leaves out that direction."
  )),
  col_names = c("", rep(c("df", "W", "p", "p, sandwich"), 2)),
  header = c(" " = 1, "Model 1, quoted" = 4, "Model 2 (the protocol's), check" = 4),
  panels = panels
)
exhibits <- bind_rows(exhibits, exhibit_row(
  "house", id, "table", "Does each attribute move the advice? The Wald tests",
  "appendix"
))
# The numbers of the text: the p of each attribute's test, after Holm, with the
# jackknife's variance, in both models
for (arm_code in ARMS) {
  for (fit_name in c("main", "house")) {
    of_fit <- tests %>%
      filter(arm == arm_code, fit == fit_name, variance == "jackknife")
    for (k in seq_len(nrow(of_fit))) {
      numbers[paste0("houseTestP", str_to_title(fit_name),
                     HOUSE_MACRO_NAMES[[of_fit$block[k]]], str_to_title(arm_code))] <-
        p_text(of_fit$p_holm[k])
    }
  }
}

# 8. The fit of the five models ------------------------------------------------
cells <- tibble()
panels <- c()
for (arm_code in ARMS) {
  of_arm <- fit_table %>%
    filter(arm == arm_code)
  for (k in seq_len(nrow(of_arm))) {
    gradient_text <- fmt_num(of_arm$scaled_gradient[k], 4)
    if (of_arm$scaled_gradient[k] < 0.0001) {
      gradient_text <- "$<$0.0001"
    }
    above_text <- "--"
    if (!is.na(of_arm$above_nested[k])) {
      above_text <- if_else(of_arm$above_nested[k], "Yes", "No")
    }
    cells <- bind_rows(cells, tibble(
      label = latex_text(FIT_LABELS_SHORT[[of_arm$fit[k]]]),
      experts = fmt_int(of_arm$experts[k]),
      answers = fmt_int(of_arm$answers[k]),
      parameters = fmt_int(of_arm$parameters[k]),
      log_likelihood = fmt_num(of_arm$log_likelihood[k], 1),
      mcfadden_r2 = fmt_num(of_arm$mcfadden_r2[k], 3),
      scaled_gradient = gradient_text,
      above_nested = above_text
    ))
  }
  panels[latex_text(ARM_LABELS[[arm_code]])] <- nrow(of_arm)
}
id <- "tab_fit"
# With importance sampling, the likelihood the column compares on, and why the
# log-likelihoods of two fits differ also by their simulations (decisions 34.3
# (i)): both log-likelihoods of the last column are on the fit's own simulated
# likelihood, whose draws importance sampling places by the fit's own proposals;
# the fits without year × demand take those of the same model with it. In
# short since 2026-12-09 (Q3 (a)), as the report points to it.
nesting_sentence <- ""
if (IMPORTANCE_FINAL) {
  nesting_sentence <- paste(
    "With importance sampling, two fits' log-likelihoods also differ by their",
    "simulations; the last column does not."
  )
}
# McFadden's R²: 1 less the log-likelihood over that of a model with constants
# only. Scaled gradient: g'H⁻¹g at the estimate, g the gradient and H the
# Hessian, close to 0 at a maximum whatever the units of the coefficients
# (README, "How models are compared"). The last column: whether the fit's
# log-likelihood at its maximum is at least its log-likelihood at the maximum
# of every fit it nests, with the coefficients it adds at 0, as a maximum must be
table_custom(
  cells, file.path(EXHIBITS_DIR, exhibit_path(id, "table")),
  notes = latex_text(paste(
    note_start(sample, "Five fits"), "McFadden's R²: against constants only.",
    "Scaled gradient: g'H⁻¹g, at most", MAX_SCALED_GRADIENT, "by the protocol.",
    "Last column: whether the fit's maximum is at least its value at each nested",
    "fit's maximum.", nesting_sentence
  )),
  col_names = c("", "Experts", "Answers", "Parameters", "Log-likelihood",
                "McFadden's R²", "Scaled gradient", "At least the fits it nests") %>%
    multiline_header(width = 12),
  panels = panels
)
exhibits <- bind_rows(exhibits, exhibit_row(
  "house", id, "table", "The fit of the five models", "appendix"
))

# 9. The list of exhibits and the numbers --------------------------------------
register_exhibits(exhibits, SCRIPT_NAME)
register_numbers(numbers, SCRIPT_NAME)
message(SCRIPT_NAME, ": done; the aggregates in ", file.path(RESULTS_DIR, "house.rds"))
