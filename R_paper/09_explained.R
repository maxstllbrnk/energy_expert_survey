################################################################################
# 09_explained.R — question 3: how much of the experts' differences their
#                  characteristics predict, from Model 2 (`main`) and from the
#                  facts alone (`facts`), each against Model 1 (`house`); the
#                  tests and the effects of the characteristics; the
#                  coefficients of Model 2; the term for a house built in 2000
#                  at 70 kWh/m² with and without
# Inputs : MODELS_DIR/<arm>/<fit>/results.rds, jackknife.rds and
#          jackknife_moves.rds of the five fits, and model.rds of main, facts
#          and main_without_yd; MODELS_DIR/<arm>/cells.rds and
#          likelihood_noise.rds, and MODELS_DIR/fw/main/thin_check.rds for a
#          sentence of the notes (06_estimate_models.R); RESULTS_DIR/spread.rds
#          (08_heterogeneity.R) and model_free.rds (05_model_free.R);
#          CLEAN_DATA_DIR/sample.rds, answers.rds and reference_values.rds
# Outputs: EXHIBITS_DIR/tables/tab_explained.tex, tab_characteristics_tests.tex,
#          tab_explained_parts_<arm>.tex, tab_explained_pairs.tex,
#          tab_main_coefficients_<arm>.tex, tab_main_prices.tex,
#          tab_year_demand.tex, tab_year_demand_measures.tex,
#          tab_profession_effects.tex, tab_characteristics_effects_<arm>.tex;
#          figures/fig_explained_blocks.pdf (where an option has a bounded
#          part); numbers.tex; the list of exhibits;
#          RESULTS_DIR/explained.rds (aggregates, with the check of 14.5,
#          which check_results.R reads);
#          the effects in MODELS_DIR/<arm>/main/jackknife/results.rds
# Checks : the fits are of the sample of the reference values and each
#          jackknife and its moves of its fit (load_fit()); the joint jackknife
#          of two models reproduces each model's own; 08 and 05 ran on these
#          fits and this sample; the noise of the likelihood ratio is of these
#          fits. No minimum cell (Max, 2026-11-24 and 2026-12-04, project
#          profile)
################################################################################
# The measures (functions/model_measures.R, explained_measures(); decisions of
# 3 December, 8.4 and 3.11; review of the measures, 4.5 and 4.7), per pair of
# options and per option against the heat pump:
#   (a)          1 - Var_larger / Var_house: the share of the variance of the
#                tastes in Model 1 that the larger model's terms take up
#   noise part   the part of (a) that terms explaining nothing would produce;
#                (a) less it is the number the text quotes
#   (b')         the variance of the predicted shift over itself plus the
#                larger model's variance of the tastes, inside one model
#   parts        each block's and each characteristic's part of the predicted
#                shift, adding to 100%, once more without the barely identified
#                coefficients (the screen, review 4.7)
# Inference: joint draws of both models from the jackknife's moves (decisions
# of 3 December, 14.5; Claude's recommendation, agreed by Max on 2026-12-06),
# the variance of the shift less its noise once at the estimate and twice in a
# draw (14.6, agreed the same day). (a), its noise part and (a) less it show
# the interval that a coverage check over simulated estimates finds nearer 95%
# among the estimates where it is bounded, Efron's bias-corrected (BC) or the
# percentile interval, one method for every row (Max, 2026-12-06, 15.4 (b) and
# 17.3 (b); share_coverage()); every other measure the percentile interval. A
# row whose interval covers less than 90% in that check is marked c, with its
# coverage in the note (17.4 (b)); a row where fewer than 2.5% of the draws lie
# on one side of the estimate is marked d, as its interval does not contain the
# estimate (17.5 (b); draw_intervals()).
# Tests: the protocol's Wald tests, with Holm within each family, with the
# jackknife's variance; a direction that one expert alone holds up (one per
# such cell, which may move several coefficients together) is left out of its
# block, and the differences across it stay in (14.4 and 14.10, with the
# independent check of 2026-12-05; Claude's recommendation, agreed by Max on
# 2026-12-06); the sandwich's tests of
# the full blocks as the check. The pooled test of year x demand on the
# paper's sample is reported and decides nothing (README, 2026-12-03); its
# weights keep the sandwich (README, 2026-12-04). December's test, which
# adopted the term, is not read (14.8; Claude's recommendation, agreed by Max
# on 2026-12-06).
# Effects: over the experts of each arm at the reference vignette, from the
# jackknife's draws; these take hours in a full run, so they come last and the
# exhibits before them are registered first.

source(file.path("R_paper", "setup.R"))
SCRIPT_NAME <- "09_explained.R"
FITS <- c("house", "main", "facts", "house_without_yd", "main_without_yd")
COMPARISONS <- tribble(
  ~comparison,   ~smaller,           ~larger,
  "house_main",  "house",            "main",
  "house_facts", "house",            "facts",
  "without_yd",  "house_without_yd", "main_without_yd"
)

# 1. Data ----------------------------------------------------------------------
sample <- readRDS(file.path(CLEAN_DATA_DIR, "sample.rds"))
answers <- readRDS(file.path(CLEAN_DATA_DIR, "answers.rds"))
reference_values <- readRDS(file.path(CLEAN_DATA_DIR, "reference_values.rds"))
check_unique(sample, "resp_uid")
check_unique(answers, c("resp_uid", "vig_num"))
sample_sentence <- paper_sample_note(sample)
spread <- readRDS(file.path(RESULTS_DIR, "spread.rds"))
model_free <- readRDS(file.path(RESULTS_DIR, "model_free.rds"))
if (!identical(spread$sample_hash, reference_values$sample_hash) ||
    !identical(model_free$sample_hash, reference_values$sample_hash)) {
  stop("spread.rds or model_free.rds is of another sample: run 05 and 08 again")
}
if (is.null(model_free$arms[[ARMS[1]]]$share_intervals)) {
  stop("model_free.rds has no intervals of the shares: run 05_model_free.R again")
}

# 2. Per arm: the fits, the measures, the tests --------------------------------
fits <- list()
support_main <- list()
explained <- tibble()
parts <- tibble()
coverage <- tibble()
sandwich_check <- tibble()
screened <- list()
joint_difference <- c()
tests <- tibble()
arm_tests <- list()
technologies <- list()
fingerprints <- list()
for (arm_code in ARMS) {
  fits[[arm_code]] <- list()
  fingerprints[[arm_code]] <- list()
  moves <- list()
  for (fit_name in FITS) {
    fit <- load_fit(arm_code, fit_name, reference_values)
    moves[[fit_name]] <- readRDS(file.path(MODELS_DIR, arm_code, fit_name,
                                           "jackknife_moves.rds"))
    if (!identical(moves[[fit_name]]$fingerprint, fit$jackknife$fingerprint) ||
        !identical(moves[[fit_name]]$maxima_fingerprint,
                   fit$jackknife$maxima_fingerprint)) {
      stop("The moves of the fit ", fit_name, " of arm ", arm_code, " are not of ",
           "its jackknife: run 06_estimate_models.R ", arm_code, " again")
    }
    fits[[arm_code]][[fit_name]] <- fit
    fingerprints[[arm_code]][[fit_name]] <- fit$copy$fingerprint
  }
  technologies[[arm_code]] <- technologies_of(fits[[arm_code]]$main$results)
  # 08 must have run on these fits of Model 1
  for (fit_name in c("house", "house_without_yd")) {
    if (!identical(spread$fingerprints[[arm_code]][[fit_name]],
                   fits[[arm_code]][[fit_name]]$copy$fingerprint)) {
      stop("spread.rds is of other fits of arm ", arm_code, ": run 08 again")
    }
  }

  # (a) The cells behind each coefficient of Model 2: the mark of a coefficient
  # on fewer than MIN_N experts, and those one expert alone holds up (14.4);
  # the elements of L by the experts who chose their options in some but not
  # all of their vignettes (option_mixers())
  cells <- readRDS(file.path(MODELS_DIR, arm_code, "cells.rds"))
  mixers <- option_mixers(answers %>%
                            filter(arm == arm_code))
  support_main[[arm_code]] <- coefficient_cells(fits[[arm_code]]$main$results,
                                                cells, mixers)

  # (b) The measures of each comparison. model.rds holds the data of the
  # experts; each is read, used for the contrasts and dropped.
  for (k in seq_len(nrow(COMPARISONS))) {
    smaller <- fits[[arm_code]][[COMPARISONS$smaller[k]]]
    larger <- fits[[arm_code]][[COMPARISONS$larger[k]]]
    model_large <- readRDS(file.path(MODELS_DIR, arm_code, COMPARISONS$larger[k],
                                     "model.rds"))
    contrasts <- expert_contrasts(model_large, smaller$copy, larger$copy)
    rm(model_large)
    blocks <- added_blocks(contrasts$added, larger$copy$outcomes, arm_code)
    # vcov_check: the larger model's sandwich, for the check of 14.5 (Max,
    # 2026-12-06), which check_results.txt prints
    measures <- explained_measures(
      smaller$copy, larger$copy, moves[[COMPARISONS$smaller[k]]],
      moves[[COMPARISONS$larger[k]]], contrasts, blocks, COMPARISONS$comparison[k],
      coverage_estimates = N_COVERAGE_ESTIMATES, vcov_check = larger$results$vcov
    )
    explained <- bind_rows(explained, measures$explained %>%
                             mutate(arm = arm_code))
    sandwich_check <- bind_rows(sandwich_check, measures$sandwich_check %>%
                                  mutate(arm = arm_code))
    parts <- bind_rows(parts, measures$parts %>%
                         mutate(arm = arm_code))
    coverage <- bind_rows(coverage, measures$coverage %>%
                            mutate(arm = arm_code))
    screened[[paste(arm_code, COMPARISONS$comparison[k])]] <- measures$screened
    joint_difference[paste(arm_code, COMPARISONS$comparison[k])] <-
      measures$joint_difference
    message("Arm ", arm_code, ", ", COMPARISONS$comparison[k], ": ",
            length(contrasts$added), " added coefficients, ",
            length(measures$screened), " screened")
  }

  # (c) The protocol's Wald tests of the characteristics in Model 2, with the
  # jackknife's variance and with the sandwich's. The jackknife's tests leave
  # out each direction that one expert alone holds up (alone_directions()).
  main <- fits[[arm_code]]$main
  families <- test_families(main$results, arm_code)
  families <- families[c("The characteristics", "Prices and expectations")]
  directions <- alone_directions(main$results, cells)
  tests <- bind_rows(
    tests,
    wald_tests(main$results, main$jackknife$vcov, families,
               directions = directions) %>%
      mutate(arm = arm_code, variance = "jackknife"),
    wald_tests(main$results, main$results$vcov, families) %>%
      mutate(arm = arm_code, variance = "sandwich")
  )

  # (d) The likelihood ratio of year x demand in this arm, with its noise on
  # fresh draws (06_estimate_models.R)
  noise <- readRDS(file.path(MODELS_DIR, arm_code, "likelihood_noise.rds"))
  noise_fingerprint <- rlang::hash(list(
    fits[[arm_code]]$main_without_yd$results$fingerprint,
    main$results$fingerprint, "12 sets of shifted Halton draws"
  ))
  if (!identical(noise$fingerprint, noise_fingerprint)) {
    stop("likelihood_noise.rds of arm ", arm_code, " is of other fits: run ",
         "06_estimate_models.R ", arm_code, " again")
  }
  arm_tests[[arm_code]] <- nested_test(fits[[arm_code]]$main_without_yd$results,
                                       main$results, noise = noise$sd)
}

# (e) The interval of (a), its noise part and (a) less it, one method for every
# row (Max, 2026-12-06, decisions of 3 December, 15.4 (b)): Efron's
# bias-corrected interval (BC) if the coverage check of explained_measures()
# finds it nearer 95% than the percentile interval for the technologies;
# otherwise the percentile interval stays. "Nearer" (Max, 2026-12-06, 17.3
# (b)): the mean distance of the coverage from 95% among the simulated
# estimates whose interval is bounded, as both methods are unbounded in the
# same estimates and can be told apart only where they are bounded; over the
# rows of the technologies against the heat pump, in both arms and every
# comparison, whose interval the tables show (bounded at the estimate). No
# recommendation is not judged: its shares are too uncertain to be read
# (decisions of 3 December, 3.8). Where no row is left, the percentile
# interval stays, and no interval of the technologies is shown anyway. The
# percentile interval is kept in percentile_low and percentile_high.
if (nrow(coverage) == 0) {
  stop("The coverage check of (a) did not run: N_COVERAGE_ESTIMATES is 0")
}
coverage_keys <- c("arm", "comparison", "measure", "technology_1", "technology_2")
shown_keys <- explained %>%
  filter(measure %in% SHARE_MEASURES, is.finite(ci_low)) %>%
  select(all_of(coverage_keys))
judged <- coverage %>%
  filter(technology_2 == REFERENCE_OPTION, technology_1 != NONE_OPTION) %>%
  inner_join(shown_keys, by = coverage_keys, relationship = "one-to-one")
# A row shown at the estimate but bounded in none of its simulated estimates
# has no coverage among the bounded: it cannot be judged, and is counted
unjudged_rows <- sum(is.na(judged$bounded_covered_bc))
judged <- judged %>%
  filter(!is.na(bounded_covered_bc))
coverage_distance <- c(percentile = NA_real_, bc = NA_real_)
share_interval <- "percentile"
if (nrow(judged) > 0) {
  coverage_distance <- c(
    percentile = mean(abs(judged$bounded_covered_percentile - 0.95)),
    bc = mean(abs(judged$bounded_covered_bc - 0.95))
  )
  if (coverage_distance[["bc"]] < coverage_distance[["percentile"]]) {
    share_interval <- "bc"
  }
}
# The simulated estimates the choice rests on: those bounded, over the rows
judged_estimates <- sum(round(judged$bounded * judged$n_estimates))
explained <- explained %>%
  mutate(percentile_low = ci_low, percentile_high = ci_high)
if (share_interval == "bc") {
  explained <- explained %>%
    mutate(ci_low = if_else(measure %in% SHARE_MEASURES, bc_low, ci_low),
           ci_high = if_else(measure %in% SHARE_MEASURES, bc_high, ci_high))
}
# Each row's coverage of the chosen interval among the bounded estimates, and
# the marks (17.4 (b), 17.5 (b)), on the rows whose interval is shown: c, it
# covers less than LOW_COVERAGE there, or no simulated estimate is bounded; d,
# fewer than 2.5% of its draws lie on one side of the estimate
coverage$coverage <- coverage$bounded_covered_percentile
if (share_interval == "bc") {
  coverage$coverage <- coverage$bounded_covered_bc
}
explained <- explained %>%
  left_join(coverage %>%
              select(all_of(coverage_keys), coverage),
            by = coverage_keys, relationship = "one-to-one") %>%
  mutate(is_shown = measure %in% SHARE_MEASURES & is.finite(ci_low),
         low_coverage = is_shown & (is.na(coverage) | coverage < LOW_COVERAGE),
         one_sided = is_shown & one_sided %in% TRUE) %>%
  select(-is_shown)
message("The interval of (a), its noise part and (a) less it: ", share_interval,
        " (mean distance of the coverage from 95% among the bounded estimates, ",
        "over ", nrow(judged), " rows of the technologies shown and ",
        judged_estimates, " estimates: percentile ",
        round(100 * coverage_distance[["percentile"]], 2), " points, BC ",
        round(100 * coverage_distance[["bc"]], 2), "; ", unjudged_rows,
        " shown rows bounded in no estimate); rows shown with a coverage below ",
        100 * LOW_COVERAGE, "%: ", sum(explained$low_coverage), "; with fewer than ",
        "2.5% of the draws on one side of the estimate: ", sum(explained$one_sided))

# 3. The pooled test of year x demand, and per arm -----------------------------
year_demand <- bind_rows(
  pooled_test(arm_tests) %>%
    mutate(row = "pooled"),
  pooled_test(arm_tests["fw"]) %>%
    mutate(row = "fw"),
  pooled_test(arm_tests["nofw"]) %>%
    mutate(row = "nofw")
)
n_draws_model <- fits[[ARMS[1]]]$main$results$fit$n_draws_per_expert
n_draws_kr <- fits[[ARMS[1]]]$main$copy$n_draws_kr
for (arm_code in ARMS) {
  for (fit_name in FITS) {
    if (fits[[arm_code]][[fit_name]]$results$fit$n_draws_per_expert != n_draws_model ||
        fits[[arm_code]][[fit_name]]$copy$n_draws_kr != n_draws_kr) {
      stop("The fits differ in their number of draws, which the notes quote once")
    }
  }
}

# Aggregates only, with the fingerprints of the results they were computed
# from (project profile) and the state of the code
saveRDS(list(sample_hash = reference_values$sample_hash,
             code_state = record_code_state(),
             fingerprints = fingerprints,
             n_draws_kr = n_draws_kr,
             explained = explained, parts = parts, screened = screened,
             sandwich_check = sandwich_check,
             coverage = coverage, share_interval = share_interval,
             coverage_distance = coverage_distance,
             judged = c(rows = nrow(judged), estimates = judged_estimates,
                        unjudged_rows = unjudged_rows),
             joint_difference = joint_difference, tests = tests,
             year_demand = year_demand,
             arm_tests = arm_tests,
             support = support_main),
        file.path(RESULTS_DIR, "explained.rds"))

# 4. What the tables share -----------------------------------------------------
all_technologies <- names(OUTCOME_LABELS)[names(OUTCOME_LABELS) %in%
                                            unlist(technologies)]
interval_sentence <- draws_sentence(n_draws_kr)
# The taste for the gas or oil heating in arm fw's Model 2 rests in effect on
# few experts (17.6 (iii)), and how far it moves without those who carry the
# element of L (20.3.1 (c)), in the notes of the tables that show it
thin_sentence <- thin_taste_sentence(fits[[THIN_CHECK$arm]][[THIN_CHECK$fit]]$jackknife)
# Which interval (a), its noise part and (a) less it show, why, and which rows
# are marked (Max, 2026-12-06, decisions of 3 December, 15.4 (b), 17.3 (b) to
# 17.5 (b)); the coverages in plain text, as latex_text() escapes the % sign
percent_text <- function(x) {
  text <- paste0(formatC(100 * x, format = "f", digits = 1), "%")
  text[is.na(x)] <- "not measured, as none of its simulated estimates is bounded"
  text
}
coverage_range <- function(column) {
  paste(percent_text(min(judged[[column]])), "to", percent_text(max(judged[[column]])))
}
COMPARISON_LABELS <- c(
  house_main = "Model 2 against Model 1",
  house_facts = "the facts against Model 1",
  without_yd = "Model 2 against Model 1, both without the term for a house built in 2000 at 70 kWh/m²"
)
SHARE_MEASURE_LABELS <- c(share_residual = "(a)", noise_part = "noise part",
                          share_adjusted = "(a) less noise")
#' The sentences on the interval of (a), its noise part and (a) less it, for a
#' table that shows the rows `shown` of explained: the method and how it was
#' chosen, and the marks of the rows this table shows, c with each row's
#' coverage and d, as the tables show different rows (r-reviewer of 2026-12-06)
share_interval_text <- function(shown) {
  shown_share <- shown %>%
    filter(measure %in% SHARE_MEASURES, is.finite(ci_low))
  low <- shown_share %>%
    filter(low_coverage)
  n_one_sided <- sum(shown_share$one_sided)
  method_text <- "the percentiles, as above."
  if (share_interval == "bc") {
    method_text <- paste("Efron's bias-corrected percentiles (BC), as the draws of these",
                         "ratios lie off the estimate: the levels of BC move with the",
                         "share of the draws below the estimate, so that BC is the",
                         "percentile interval where half of them lie below it, and moves",
                         "up where more do.")
  }
  choice_text <- paste("No row of the technologies against the heat pump shows an",
                       "interval, so the percentile interval stays.")
  if (nrow(judged) > 0) {
    choice_text <- paste(
      "The method was chosen by a check that takes the estimates as the truth and",
      "draws", fmt_int(N_COVERAGE_ESTIMATES), "estimates of the covariance matrices",
      "of the tastes in both models from the jackknife's variance, each with its",
      "own draws: the method whose coverage lies nearer 95% on average among the",
      "estimates where its interval is bounded, over the", fmt_int(nrow(judged)),
      "rows of the technologies against the heat pump whose interval the tables",
      "show, in both arms and the three comparisons. There the 95% intervals of BC",
      "covered", coverage_range("bounded_covered_bc"), "and the percentiles",
      paste0(coverage_range("bounded_covered_percentile"), ".")
    )
  }
  low_text <- ""
  if (nrow(low) > 0) {
    rows_text <- paste0(
      label_of(low$technology_1, OUTCOME_LABELS, "outcome"), " against ",
      str_to_lower(label_of(low$technology_2, OUTCOME_LABELS, "outcome")), ", ",
      label_of(low$arm, ARM_LABELS, "arm"), ", ",
      label_of(low$comparison, COMPARISON_LABELS, "comparison"), ", ",
      label_of(low$measure, SHARE_MEASURE_LABELS, "measure"), ": ",
      percent_text(low$coverage)
    )
    low_text <- paste0(
      "c: in that check the interval covered less than ", 100 * LOW_COVERAGE,
      "% of the estimates where it is bounded, so it is less reliable than its ",
      "level says: ", paste(rows_text, collapse = "; "), "."
    )
  }
  one_sided_text <- ""
  if (n_one_sided > 0) {
    one_sided_text <- paste(
      "d: fewer than 2.5% of the draws lie on one side of the estimate, so the",
      "interval does not contain it, a sign that a variance is near 0; no interval",
      "can be trusted there."
    )
  }
  paste(
    "The intervals of (a), its noise part and (a) less it are", method_text,
    choice_text, low_text, one_sided_text,
    "The check sees the curvature of the ratios; it cannot see the simulation",
    "error of the fits, a distribution of the estimates that is not normal, or a",
    "variance that rests on a few experts."
  )
}
comparison_sentence <- paste(
  "Share (a): the share of the variance of the tastes in Model 1 that the",
  "larger model's terms take up, 1 less the variance of the taste for the",
  "option against the heat pump in the larger model over that in Model 1.",
  "Noise part: the part of (a) that terms which explain nothing would produce,",
  "as the variance of the tastes falls by the noise of their estimated",
  "coefficients, tr(S V) over the variance in Model 1 (S the covariance of the",
  "terms over the experts, V that of the coefficients); (a) less it is the",
  "counterpart of an adjusted R²."
)
#' One row of explained, or none. explained holds a pair in the order of the
#' model's options, the tables in that of OUTCOME_LABELS; a measure of a pair
#' does not depend on its order, so either order is the pair (until 2026-12-06
#' only the first was looked up, and the pairs held in the other order were
#' left blank)
explained_row <- function(arm_code, comparison_name, measure_name, option_1, option_2) {
  row <- explained %>%
    filter(arm == arm_code, comparison == comparison_name, measure == measure_name,
           (technology_1 == option_1 & technology_2 == option_2) |
             (technology_1 == option_2 & technology_2 == option_1))
  if (nrow(row) > 1) {
    stop("The measure ", measure_name, " holds the pair ", option_1, ", ", option_2,
         " twice in arm ", arm_code)
  }
  row
}
#' The marks of a row's interval, c and d (17.4 (b), 17.5 (b)): as LaTeX for a
#' table, or as letters for numbers.tex
row_marks <- function(row, as_letters = FALSE) {
  marks <- c()
  if (isTRUE(row$low_coverage)) {
    marks <- c(marks, "c")
  }
  if (isTRUE(row$one_sided)) {
    marks <- c(marks, "d")
  }
  if (as_letters) {
    return(paste(marks, collapse = ""))
  }
  latex <- c(c = MARK_LOW_COVERAGE, d = MARK_ONE_SIDED)
  paste(latex[marks], collapse = "")
}
#' A row's estimate and interval, the interval with its marks
explained_cells <- function(arm_code, comparison_name, measure_name, option_1, option_2) {
  row <- explained_row(arm_code, comparison_name, measure_name, option_1, option_2)
  if (nrow(row) == 0) {
    return(c("", ""))
  }
  c(fmt_pct(row$estimate),
    paste0(interval_text(100 * row$ci_low, 100 * row$ci_high, 1), row_marks(row)))
}
exhibits <- tibble()
numbers <- character(0)

# 5. How much the characteristics explain --------------------------------------
explained_columns <- tribble(
  ~column,             ~comparison,   ~measure,
  "facts_a",           "house_facts", "share_residual",
  "facts_noise",       "house_facts", "noise_part",
  "facts_adjusted",    "house_facts", "share_adjusted",
  "all_a",             "house_main",  "share_residual",
  "all_noise",         "house_main",  "noise_part",
  "all_adjusted",      "house_main",  "share_adjusted"
)
cells <- tibble()
panels <- c()
for (arm_code in ARMS) {
  options_of_arm <- c(REFERENCE_OPTION, technologies[[arm_code]])
  intervals <- model_free$arms[[arm_code]]$share_intervals
  for (option in options_of_arm) {
    row_estimate <- tibble(label = latex_text(OUTCOME_LABELS[[option]]))
    row_interval <- tibble(label = "")
    for (k in seq_len(nrow(explained_columns))) {
      values <- explained_cells(arm_code, explained_columns$comparison[k],
                                explained_columns$measure[k], option, REFERENCE_OPTION)
      row_estimate[[explained_columns$column[k]]] <- values[1]
      row_interval[[explained_columns$column[k]]] <- values[2]
    }
    # Without a model: the shares of 05, with Fieller's interval
    for (set_name in c("all", "profession")) {
      share <- intervals[intervals$option == option & intervals$set == set_name, ]
      text <- c("", "")
      if (nrow(share) == 1) {
        text[1] <- fmt_pct(share$estimate)
        text[2] <- interval_text(100 * share$ci_low, 100 * share$ci_high, 1)
      }
      row_estimate[[paste0("free_", set_name)]] <- text[1]
      row_interval[[paste0("free_", set_name)]] <- text[2]
    }
    cells <- bind_rows(cells, row_estimate, row_interval)
  }
  panels[latex_text(ARM_LABELS[[arm_code]])] <- 2 * length(options_of_arm)
}
# The rows of explained that the table shows, for the sentence on the interval
shown_rows <- explained %>%
  filter(comparison %in% explained_columns$comparison,
         measure %in% explained_columns$measure, technology_2 == REFERENCE_OPTION)
id <- "tab_explained"
table_custom(
  cells, file.path(EXHIBITS_DIR, exhibit_path(id, "table")),
  notes = latex_text(paste(
    sample_sentence, fits_sentence(c("house", "main", "facts"), n_draws_model),
    "The facts: the characteristics of Model 2 without the stated prices and",
    "the expected changes. Per option against the heat pump, the heat pump",
    "being the reference of the tastes.", comparison_sentence, interval_sentence,
    share_interval_text(shown_rows), RATIO_INTERVAL_SENTENCE, thin_sentence,
    ARMS_NOT_RANDOM_SENTENCE,
    "Without a model: the share of the variance of the expert effects, each",
    "expert's probability of naming the option over the houses, that all",
    "characteristics or the profession alone explain, from the regression of",
    "the answers on the characteristics with expert and house effects; with",
    "Fieller's interval from the bootstrap over experts (the table of the",
    "parts without a model). It is on the scale of probabilities, (a) on that",
    "of log-odds, so the two are not the same number."
  )),
  col_names = c("", "(a)", "Noise part", "(a) less noise", "(a)", "Noise part",
                "(a) less noise", "All", "Profession") %>%
    multiline_header(width = 10),
  header = c(" " = 1, "The facts" = 3, "All characteristics" = 3,
             "Without a model" = 2),
  panels = panels
)
exhibits <- bind_rows(exhibits, exhibit_row(
  "characteristics", id, "table",
  "How much of the experts' differences do their characteristics predict?", "main"
))
for (arm_code in ARMS) {
  for (option in technologies[[arm_code]]) {
    for (comparison_name in c("house_main", "house_facts")) {
      # The interval without its marks; beside it the coverage of the chosen
      # interval in the check, among the bounded estimates ("--" where the
      # interval is unbounded or no simulated estimate was bounded), and its
      # marks as letters, "none" where it has none, so that the text never
      # quotes a marked interval without saying so (17.4 (b), 17.5 (b))
      row <- explained_row(arm_code, comparison_name, "share_adjusted",
                           option, REFERENCE_OPTION)
      name <- paste0("explainedAdjusted",
                     if_else(comparison_name == "house_main", "All", "Facts"),
                     OUTCOME_MACRO_NAMES[[option]], str_to_title(arm_code))
      numbers[name] <- fmt_pct(row$estimate)
      numbers[paste0(name, "Interval")] <- interval_text(100 * row$ci_low,
                                                         100 * row$ci_high, 1)
      numbers[paste0(name, "Coverage")] <- "--"
      if (is.finite(row$ci_low) && !is.na(row$coverage)) {
        numbers[paste0(name, "Coverage")] <- fmt_pct(row$coverage)
      }
      marks <- row_marks(row, as_letters = TRUE)
      numbers[paste0(name, "Marks")] <- if_else(marks == "", "none", marks)
    }
  }
}

# 6. Which blocks carry the prediction -----------------------------------------
# An option of an arm whose parts all have unbounded intervals stays out of the
# figure, and its column stays in the table of the parts by characteristic,
# whose parts add up to those of the blocks (15.5 (b) said "its row"; the table
# has the options as columns); the block "Prices" shows
# as "Prices and expectations" (Max, 2026-12-06, decisions of 3 December, 15.5
# (b); figure_parts() and BLOCK_LABELS). Where no option of either arm has a
# bounded part, as on the synthetic data, whose characteristics predict
# nothing, there is no figure: it is not registered, and register_exhibits()
# deletes the file of an earlier run (Claude's reading of 15.5 (b), open).
screen_labels <- c("FALSE" = "Every coefficient",
                   "TRUE" = "Without the barely identified coefficients")
figure <- figure_parts(parts)
if (nrow(figure$shown) == 0) {
  message("fig_explained_blocks is not drawn: in both arms, every interval of ",
          "the parts of every option is unbounded")
} else {
  shown_technologies <- all_technologies[all_technologies %in%
                                           figure$shown$technology]
  outcome_levels <- unname(OUTCOME_LABELS_SHORT[shown_technologies])
  block_levels <- rev(label_of(BLOCK_ORDER, BLOCK_LABELS, "block"))
  block_parts <- figure$shown %>%
    mutate(block = factor(label_of(name, BLOCK_LABELS, "block"),
                          levels = block_levels),
           outcome = factor(label_of(technology, OUTCOME_LABELS_SHORT, "outcome"),
                            levels = outcome_levels),
           arm_label = factor(label_of(arm, ARM_LABELS, "arm"),
                              levels = unname(ARM_LABELS[ARMS])),
           series = factor(screen_labels[as.character(screened)],
                           levels = unname(screen_labels)),
           interval = if_else(is.finite(ci_low) & is.finite(ci_high), "bounded",
                              "unbounded"))
  # position_dodge(): the two series side by side within each block, grouped by
  # the series alone, so that a dashed line stays next to its point. An unbounded
  # interval, from -Inf to Inf, runs dashed across the whole panel.
  plot <- ggplot(block_parts, aes(x = estimate, y = block, colour = series,
                                  shape = series)) +
    geom_vline(xintercept = 0, colour = COLOUR_INK, linewidth = 0.3) +
    geom_linerange(aes(xmin = ci_low, xmax = ci_high, group = series,
                       linetype = interval), linewidth = 0.4,
                   position = position_dodge(width = 0.6)) +
    geom_point(size = 1.1, position = position_dodge(width = 0.6)) +
    scale_x_continuous(labels = label_percent(accuracy = 1)) +
    scale_colour_manual(values = c(COLOUR_BAR, COLOUR_INK)) +
    scale_shape_manual(values = SERIES_SHAPES[1:2]) +
    scale_linetype_manual(values = c(bounded = "solid", unbounded = "22"),
                          guide = "none") +
    facet_grid(arm_label ~ outcome, scales = "free_x",
               labeller = labeller(arm_label = label_wrap_gen(width = 18))) +
    labs(x = "Part of the variance of the predicted shift", y = NULL,
         colour = NULL, shape = NULL) +
    theme(strip.text.x = element_text(size = figure_font_size - 1.5),
          strip.text.y = element_text(size = figure_font_size - 2, angle = 0,
                                      hjust = 0),
          axis.text.y = element_text(size = figure_font_size - 2),
          axis.text.x = element_text(size = figure_font_size - 2.5),
          legend.text = element_text(size = figure_font_size - 2),
          panel.grid.major.y = element_blank(),
          panel.spacing.x = unit(8, "pt"))
  id <- "fig_explained_blocks"
  save_figure(plot, file.path(EXHIBITS_DIR, exhibit_path(id, "figure")),
              size = "tall")
  exhibits <- bind_rows(exhibits, exhibit_row(
    "characteristics", id, "figure",
    "Which characteristics carry the prediction of Model 2?", "main",
    note = paste(
      sample_sentence, fits_sentence(c("house", "main"), n_draws_model),
      "Per option against the heat pump: the variance of the shift that the",
      "characteristics of Model 2 predict for each expert's taste, split into",
      "the five blocks, each block's part its covariance with the whole shift,",
      "less its noise, over the shift's variance, so that the parts add to 100%",
      "and do not depend on the order of the blocks. A part says which",
      "characteristics carry the prediction, not how much of the experts'",
      "differences each explains. Without the barely identified coefficients:",
      "the same, with the coefficients of a 0/1 term whose jackknife standard",
      "error is above", SCREEN_SE, "or whose estimate is above", SCREEN_ESTIMATE,
      "in absolute value set to 0 (review of the measures, 4.7); the",
      "coefficients of a continuous term are on the scale of its unit and stay.",
      "Lines: 95% intervals,",
      "percentiles over joint Krinsky-Robb draws of both models from the",
      "jackknife over experts. A dashed line across the whole panel: the",
      "interval is unbounded, as the variance of the predicted shift does not lie",
      "more than 1.96 standard errors of its draws above 0, where Fieller's",
      "interval would be unbounded too.", figure$sentence, PRICES_BLOCK_SENTENCE,
      same_carrier_sentence(shown_technologies),
      sub("In the columns", "In the panels",
          short_columns_note(shown_technologies))
    )
  ))
}

for (arm_code in ARMS) {
  for (option in technologies[[arm_code]]) {
    for (block_name in BLOCK_ORDER) {
      part <- parts %>%
        filter(arm == arm_code, comparison == "house_main", kind == "block",
               technology == option, name == block_name, !screened)
      if (nrow(part) == 1) {
        # gsub("[^A-Za-z]", ""): drops every character that is not a letter, as
        # the name of a LaTeX macro has letters only
        numbers[paste0("blockPart", gsub("[^A-Za-z]", "", block_name),
                       OUTCOME_MACRO_NAMES[[option]], str_to_title(arm_code))] <-
          fmt_pct(part$estimate)
      }
    }
  }
}

# 7. The tests of the characteristics ------------------------------------------
test_labels <- CHARACTERISTIC_LABELS
cells <- tibble()
panels <- c()
for (family_name in unique(tests$family)) {
  block_names <- unique(tests$block[tests$family == family_name])
  for (block_name in block_names) {
    row <- tibble(label = latex_text(test_labels[[block_name]]))
    for (arm_code in ARMS) {
      jackknife_test <- tests %>%
        filter(arm == arm_code, variance == "jackknife", family == family_name,
               block == block_name)
      sandwich_test <- tests %>%
        filter(arm == arm_code, variance == "sandwich", family == family_name,
               block == block_name)
      df_text <- fmt_int(jackknife_test$df)
      if (jackknife_test$left_out > 0) {
        df_text <- paste0(df_text, MARK_ALONE)
      }
      row[[paste(arm_code, "df")]] <- df_text
      row[[paste(arm_code, "statistic")]] <- fmt_num(jackknife_test$statistic, 1)
      row[[paste(arm_code, "p")]] <- p_text(jackknife_test$p_holm)
      row[[paste(arm_code, "p_sandwich")]] <- p_text(sandwich_test$p_holm)
    }
    cells <- bind_rows(cells, row)
  }
  panels[latex_text(family_name)] <- length(block_names)
}
arm_header <- rep(4, length(ARMS))
names(arm_header) <- multiline_header(ARM_LABELS[ARMS], width = 40)
id <- "tab_characteristics_tests"
table_custom(
  cells, file.path(EXHIBITS_DIR, exhibit_path(id, "table")),
  notes = latex_text(paste(
    sample_sentence, fits_sentence("main", n_draws_model), "Per characteristic,",
    "the Wald test that all its coefficients are 0, across the options, against",
    "chi-squared with df degrees of freedom; the stated prices and the expected",
    "changes, with one coefficient for all options, as two blocks. W and p with",
    "the covariance matrix of the jackknife over experts (CV3); the last column",
    "with the cluster-robust sandwich, as a check. p after Holm's correction",
    "within each panel, the protocol's families (README, \"How models are",
    "compared\"): the characteristics; the stated prices and the expected",
    "changes; the attributes of the house, in the table of the tests of the",
    "house: in Model 1, which the text quotes, and in Model 2, the protocol's,",
    "as the check.",
    "These are not the paper's three questions. Having heard of the carbon",
    "price, a test of the first family in December, is in no model of the",
    "paper, so that family has one test fewer. The heating degree days are a",
    "control, without a test.",
    "b: where one expert alone fills a cell of the characteristic (who with a",
    "value ever chose an option), the coefficients have no estimate without",
    "that expert in one direction, which the jackknife's test leaves out, so df",
    "counts fewer; the differences across it stay in the test, and the",
    "sandwich's test keeps every coefficient. In the smaller arm the tests of",
    "characteristics with a rare level reject too often at their nominal level",
    "(review of the measures, 6.6)."
  )),
  col_names = c("", rep(c("df", "W", "p", "p, sandwich"), length(ARMS))),
  header = c(" " = 1, arm_header),
  panels = panels
)
exhibits <- bind_rows(exhibits, exhibit_row(
  "characteristics", id, "table",
  "Do the characteristics predict the tastes? The protocol's tests", "main"
))

# 8. The parts of each characteristic ------------------------------------------
characteristic_order <- names(CHARACTERISTIC_LABELS)
for (arm_code in ARMS) {
  cells <- tibble()
  panels <- c()
  for (is_screened in c(FALSE, TRUE)) {
    names_of_arm <- intersect(characteristic_order,
                              parts$name[parts$arm == arm_code & parts$kind == "characteristic"])
    for (characteristic in names_of_arm) {
      row_estimate <- tibble(label = latex_text(CHARACTERISTIC_LABELS[[characteristic]]))
      row_interval <- tibble(label = "")
      for (option in technologies[[arm_code]]) {
        part <- parts %>%
          filter(arm == arm_code, comparison == "house_main", kind == "characteristic",
                 technology == option, name == characteristic,
                 screened == is_screened)
        row_estimate[[option]] <- fmt_pct(part$estimate)
        row_interval[[option]] <- interval_text(100 * part$ci_low, 100 * part$ci_high, 1)
      }
      cells <- bind_rows(cells, row_estimate, row_interval)
    }
    panels[latex_text(screen_labels[[as.character(is_screened)]])] <- 2 * length(names_of_arm)
  }
  n_screened <- length(screened[[paste(arm_code, "house_main")]])
  id <- paste0("tab_explained_parts_", arm_code)
  table_custom(
    cells, file.path(EXHIBITS_DIR, exhibit_path(id, "table")),
    notes = latex_text(paste(
      sample_sentence, ARM_LABELS[[arm_code]], "only.",
      fits_sentence(c("house", "main"), n_draws_model), "Per option against the",
      "heat pump: each characteristic's part of the variance of the shift that",
      "Model 2 predicts for each expert's taste, its covariance with the whole",
      "shift less its noise, over the shift's variance; the parts add to 100%.",
      "A part says which characteristics carry the prediction, not how much of",
      "the experts' differences each explains. Without the barely identified",
      "coefficients: the", n_screened, "coefficients of a 0/1 term whose",
      "jackknife standard error is above", SCREEN_SE, "or whose estimate is",
      "above", SCREEN_ESTIMATE, "in absolute value set to 0.", interval_sentence,
      RATIO_INTERVAL_SENTENCE, same_carrier_sentence(technologies[[arm_code]]),
      short_columns_note(technologies[[arm_code]])
    )),
    col_names = c("", label_of(technologies[[arm_code]], OUTCOME_LABELS_SHORT, "outcome")),
    panels = panels
  )
  exhibits <- bind_rows(exhibits, exhibit_row(
    "characteristics", id, "table",
    paste0("Which characteristics carry the prediction? ", ARM_LABELS[[arm_code]]),
    "appendix"
  ))
}

# 9. Every pair of options -----------------------------------------------------
pairs <- outcome_pairs(c(REFERENCE_OPTION, all_technologies))
pair_columns <- tribble(
  ~column,     ~measure,
  "a",         "share_residual",
  "adjusted",  "share_adjusted",
  "within",    "share_within"
)
cells <- tibble()
for (m in seq_len(nrow(pairs))) {
  row_estimate <- tibble(label = latex_text(paste(
    OUTCOME_LABELS[[pairs$technology_1[m]]], "and",
    str_to_lower(OUTCOME_LABELS[[pairs$technology_2[m]]])
  )))
  row_interval <- tibble(label = "")
  for (arm_code in ARMS) {
    for (k in seq_len(nrow(pair_columns))) {
      values <- explained_cells(arm_code, "house_main", pair_columns$measure[k],
                                pairs$technology_1[m], pairs$technology_2[m])
      row_estimate[[paste(arm_code, pair_columns$column[k])]] <- values[1]
      row_interval[[paste(arm_code, pair_columns$column[k])]] <- values[2]
    }
  }
  cells <- bind_rows(cells, row_estimate, row_interval)
}
arm_header <- rep(3, length(ARMS))
names(arm_header) <- multiline_header(ARM_LABELS[ARMS], width = 30)
# The rows of explained that the table shows, for the sentence on the interval
shown_rows <- explained %>%
  filter(comparison == "house_main", measure %in% pair_columns$measure)
id <- "tab_explained_pairs"
table_custom(
  cells, file.path(EXHIBITS_DIR, exhibit_path(id, "table")),
  notes = latex_text(paste(
    sample_sentence, fits_sentence(c("house", "main"), n_draws_model),
    "Per pair of options, the taste for the first against the second, which does",
    "not depend on which option is the reference.", comparison_sentence,
    "(b'): the variance of the shift that Model 2's characteristics predict",
    "for the pair, less its noise, over itself plus the variance of the tastes",
    "that Model 2 leaves, both from Model 2.", interval_sentence,
    share_interval_text(shown_rows), RATIO_INTERVAL_SENTENCE, thin_sentence,
    ARMS_NOT_RANDOM_SENTENCE
  )),
  col_names = c("", rep(c("(a)", "(a) less noise", "(b')"), length(ARMS))) %>%
    multiline_header(width = 10),
  header = c(" " = 1, arm_header)
)
exhibits <- bind_rows(exhibits, exhibit_row(
  "characteristics", id, "table",
  "How much of the experts' differences between any two options do the characteristics predict?",
  "appendix"
))

# 10. The coefficients of Model 2 ----------------------------------------------
term_labels <- setNames(TERM_LABELS$label, TERM_LABELS$term)
coefficient_panels <- list(
  "Constant" = "(Intercept)",
  "The house" = c(ATTRIBUTE_TERMS, YEAR_X_DEMAND),
  "Profession" = CHARACTERISTIC_TERMS$profession,
  "Heating degree days" = CHARACTERISTIC_TERMS$hdd,
  "Person" = unlist(CHARACTERISTIC_TERMS[names(CHARACTERISTIC_BLOCKS)[
    CHARACTERISTIC_BLOCKS == "Person"]], use.names = FALSE),
  "Firm" = unlist(CHARACTERISTIC_TERMS[names(CHARACTERISTIC_BLOCKS)[
    CHARACTERISTIC_BLOCKS == "Firm"]], use.names = FALSE)
)
coefficient_note <- paste(
  "Below each coefficient, in parentheses: its standard error from the",
  "jackknife over experts (CV3), then that of the cluster-robust sandwich,",
  "clustered by expert.", MARKS_NOTE
)
for (arm_code in ARMS) {
  main <- fits[[arm_code]]$main
  main$support <- support_main[[arm_code]]
  cells <- tibble()
  panels <- c()
  for (panel in names(coefficient_panels)) {
    terms <- coefficient_panels[[panel]]
    table_part <- coefficient_table_cells(
      setNames(list(main), panel),
      setNames(label_of(terms, term_labels, "term"), terms),
      technologies[[arm_code]]
    )
    cells <- bind_rows(cells, table_part$cells)
    panels <- c(panels, table_part$panels)
  }
  id <- paste0("tab_main_coefficients_", arm_code)
  table_custom(
    cells, file.path(EXHIBITS_DIR, exhibit_path(id, "table")),
    notes = latex_text(paste(
      sample_sentence, ARM_LABELS[[arm_code]], "only.",
      fits_sentence("main", n_draws_model), "Per option, the coefficients of",
      "the log-odds of the option against the heat pump; the stated prices and",
      "the expected changes, with one coefficient for all options, in the table",
      "of the prices. The continuous characteristics are centred at their means",
      "over the sample, so the constant is that of an energy adviser at the",
      "means, with a gas or oil heating at home, another heating or none stated,",
      "private households the main customers, and the base level of every",
      "other characteristic.", coefficient_note,
      short_columns_note(technologies[[arm_code]])
    )),
    col_names = c("", label_of(technologies[[arm_code]], OUTCOME_LABELS_SHORT, "outcome")),
    panels = panels
  )
  exhibits <- bind_rows(exhibits, exhibit_row(
    "characteristics", id, "table",
    paste0("The coefficients of Model 2. ", ARM_LABELS[[arm_code]]), "appendix"
  ))
}

# The terms with one coefficient for all options, both arms side by side
generic_order <- unique(c(generic_terms("fw")$prices, generic_terms("nofw")$prices,
                          generic_terms("fw")$expectations,
                          generic_terms("nofw")$expectations))
cells <- tibble()
for (term in generic_order) {
  row_estimate <- tibble(label = latex_text(term_labels[[term]]))
  row_se <- tibble(label = "")
  for (arm_code in ARMS) {
    se <- fits[[arm_code]]$main$jackknife$se
    support <- support_main[[arm_code]]
    k <- match(term, se$parameter)
    estimate_text <- ""
    se_text <- ""
    if (!is.na(k)) {
      s <- match(term, support$parameter)
      mark <- ""
      se_jackknife <- fmt_num(se$se_jackknife[k], 3)
      if (support$alone[s]) {
        mark <- MARK_ALONE
        se_jackknife <- "--"
      } else if (support$fewest[s] < MIN_N) {
        mark <- MARK_FEW_EXPERTS
      }
      estimate_text <- paste0(fmt_num(se$estimate[k], 3), mark)
      se_text <- paste0("(", se_jackknife, "; ", fmt_num(se$se_sandwich[k], 3), ")")
    }
    row_estimate[[arm_code]] <- estimate_text
    row_se[[arm_code]] <- se_text
  }
  cells <- bind_rows(cells, row_estimate, row_se)
}
id <- "tab_main_prices"
table_custom(
  cells, file.path(EXHIBITS_DIR, exhibit_path(id, "table")),
  notes = latex_text(paste(
    sample_sentence, fits_sentence("main", n_draws_model), "The terms with one",
    "coefficient for all options: the log of the price the expert states for the",
    "energy carrier of each option, 0 at its mean and for no recommendation; a",
    "dummy per energy carrier for a price not stated, which counts as the mean;",
    "the expected change of that carrier's price against \"about the same\", and",
    "a dummy per carrier for no answer. District heating is an option in one",
    "arm only.", coefficient_note
  )),
  col_names = c("", multiline_header(ARM_LABELS[ARMS], width = 22))
)
exhibits <- bind_rows(exhibits, exhibit_row(
  "characteristics", id, "table",
  "The coefficients of the prices and the expected price changes in Model 2",
  "appendix"
))

# 11. The term for a house built in 2000 at 70 kWh/m² ---------------------------
test_rows <- c(fw = ARM_LABELS[["fw"]], nofw = ARM_LABELS[["nofw"]],
               pooled = "Both arms, pooled")
cells <- tibble()
for (row_name in names(test_rows)) {
  test <- year_demand %>%
    filter(row == row_name)
  valid_text <- if_else(test$all_valid, "yes", "no")
  cells <- bind_rows(cells, tibble(
    label = latex_text(test_rows[[row_name]]),
    lr = fmt_num(test$lr, 2),
    df = fmt_int(test$df),
    critical = fmt_num(test$critical_value, 2),
    p_robust = p_text(test$p_robust),
    p_classical = p_text(test$p_classical),
    noise = fmt_num(test$noise_sd, 2),
    valid = valid_text
  ))
}
pooled <- year_demand %>%
  filter(row == "pooled")
id <- "tab_year_demand"
table_custom(
  cells, file.path(EXHIBITS_DIR, exhibit_path(id, "table")),
  notes = latex_text(paste(
    sample_sentence, fits_sentence(c("main_without_yd", "main"), n_draws_model),
    "The robust likelihood-ratio test of the term for a house built in 2000 at",
    "70 kWh/m²: LR, twice the difference of the two log-likelihoods, against the",
    "weighted sum of chi-squared(1) whose weights come from the cluster-robust",
    "sandwich (Kent 1982); pooled, the sum of both arms' LR against both arms'",
    "weights. Critical value at 5% and the robust p from 1,000,000 draws;",
    "classical p against chi-squared(df). Noise: the standard deviation of the",
    "LR over 12 sets of fresh draws of the random constants. Valid: both fits",
    "are maxima (scaled gradient, condition number, and the larger fit at least",
    "as high). The term was adopted by the pooled test of 30 November 2026 on",
    "the sample of then (README, \"How models are compared\"); this test on the",
    "paper's sample is reported and decides nothing."
  )),
  col_names = c("", "LR", "df", "Critical value", "p, robust", "p, classical",
                "Noise SD", "Valid") %>%
    multiline_header(width = 10)
)
exhibits <- bind_rows(exhibits, exhibit_row(
  "house", id, "table",
  "The term for a house built in 2000 at 70 kWh/m²: the pooled test on the paper's sample",
  "appendix"
))
numbers["yearDemandPooledLr"] <- fmt_num(pooled$lr, 2)
numbers["yearDemandPooledPRobust"] <- p_text(pooled$p_robust)
numbers["yearDemandPooledRejects"] <- if_else(pooled$rejects, "rejects", "does not reject")

# The headline numbers of questions 2 and 3 with and without the term
spread_measures_of <- spread$measures
with_without <- function(arm_code, option, kind) {
  values <- c()
  for (with_term in c(TRUE, FALSE)) {
    if (kind %in% c("sd", "mor")) {
      fit_name <- if_else(with_term, "house", "house_without_yd")
      row <- spread_measures_of %>%
        filter(arm == arm_code, model == fit_name, measure == kind,
               technology_1 == option, technology_2 == REFERENCE_OPTION)
      values <- c(values, fmt_num(row$estimate, 2),
                  interval_text(row$ci_low, row$ci_high, 2))
    } else {
      comparison_name <- if_else(with_term, "house_main", "without_yd")
      values <- c(values, explained_cells(arm_code, comparison_name, "share_adjusted",
                                          option, REFERENCE_OPTION))
    }
  }
  values
}
cells <- tibble()
panels <- c()
for (arm_code in ARMS) {
  for (option in technologies[[arm_code]]) {
    row_estimate <- tibble(label = latex_text(OUTCOME_LABELS[[option]]))
    row_interval <- tibble(label = "")
    for (kind in c("sd", "mor", "adjusted")) {
      values <- with_without(arm_code, option, kind)
      row_estimate[[paste(kind, "with")]] <- values[1]
      row_interval[[paste(kind, "with")]] <- values[2]
      row_estimate[[paste(kind, "without")]] <- values[3]
      row_interval[[paste(kind, "without")]] <- values[4]
    }
    cells <- bind_rows(cells, row_estimate, row_interval)
  }
  panels[latex_text(ARM_LABELS[[arm_code]])] <- 2 * length(technologies[[arm_code]])
}
# The rows of explained that the table shows, for the sentence on the interval
shown_rows <- explained %>%
  filter(comparison %in% c("house_main", "without_yd"), measure == "share_adjusted",
         technology_2 == REFERENCE_OPTION)
id <- "tab_year_demand_measures"
table_custom(
  cells, file.path(EXHIBITS_DIR, exhibit_path(id, "table")),
  notes = latex_text(paste(
    sample_sentence, "With: Models 1 and 2 as in the paper; without: both",
    "without the term for a house built in 2000 at 70 kWh/m². SD of the taste",
    "and median odds ratio as in the table of the spread, from Model 1;",
    "(a) less noise as in the table of what the characteristics explain, Model",
    "2 against Model 1.", interval_sentence, share_interval_text(shown_rows),
    RATIO_INTERVAL_SENTENCE, thin_sentence
  )),
  col_names = c("", rep(c("With", "Without"), 3)),
  header = c(" " = 1, "SD of the taste" = 2, "Median odds ratio" = 2,
             "(a) less noise, all characteristics" = 2),
  panels = panels
)
exhibits <- bind_rows(exhibits, exhibit_row(
  "house", id, "table",
  "Questions 2 and 3 with and without the term for a house built in 2000 at 70 kWh/m²",
  "appendix"
))

# The exhibits so far, before the long loop of the effects
register_exhibits(exhibits, SCRIPT_NAME)
register_numbers(numbers, SCRIPT_NAME)
message(SCRIPT_NAME, ": the measures and the tests are done; now the effects")

# 12. The effects of the characteristics over the experts ----------------------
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
for (group in EXPERT_GROUPS) {
  profiles[[group]] <- list(expert_group = group)
}
effects <- list()
for (arm_code in ARMS) {
  changes <- effect_changes(arm_code, reference_values)
  population <- sample %>%
    filter(arm == arm_code) %>%
    select(resp_uid, all_of(characteristic_sources(arm_code)))
  copy <- compute_ames(fits[[arm_code]]$main$copy, make_regressors,
                       name = "characteristics", at = reference_vignette(),
                       changes = changes$characteristics, profiles = profiles,
                       population = population)
  effects[[arm_code]] <- copy$ames$characteristics
  effects[[arm_code]]$of_characteristic <- changes$of_characteristic
  # The changes that move a coefficient one expert alone holds up: the
  # jackknife has no standard error for it, so the tables show none for them
  # (decisions of 3 December, 14.4 (b)). moved_terms: the columns of the
  # regressors that each change moves.
  terms_of_main <- coefficient_parts(fits[[arm_code]]$main$results)$terms
  support <- support_main[[arm_code]]
  alone_columns <- terms_of_main$column[terms_of_main$parameter %in%
                                          support$parameter[support$alone]]
  effects_alone <- c()
  for (effect_name in names(effects[[arm_code]]$moved_terms)) {
    if (any(effects[[arm_code]]$moved_terms[[effect_name]] %in% alone_columns)) {
      effects_alone <- c(effects_alone, effect_name)
    }
  }
  effects[[arm_code]]$alone <- effects_alone
}
ALONE_EFFECTS_NOTE <- paste(
  "b: the change moves a coefficient that one expert alone holds up (the only",
  "expert with a value who ever chose an option, or the heat pump), so the",
  "jackknife over experts has no standard error for it (--)."
)

# 13. The profession: held fixed, and as the professions are -------------------
effect_labels <- setNames(EFFECT_LABELS$label, EFFECT_LABELS$effect)
all_options <- c(REFERENCE_OPTION, all_technologies)
cells <- tibble()
panels <- c()
any_alone <- FALSE
for (arm_code in ARMS) {
  table <- effects[[arm_code]]$table
  draws <- effects[[arm_code]]$draws
  # effect: the change whose coefficients the row rests on, for the mark b
  rows <- list(
    profession_hvac = list(kind = "fixed", effect = "profession_hvac"),
    profession_sweep = list(kind = "fixed", effect = "profession_sweep"),
    raw_hvac = list(kind = "raw", effect = "profession_hvac", group = "HVAC installers",
                    label = "HVAC installers less energy advisers, as they are"),
    raw_sweep = list(kind = "raw", effect = "profession_sweep", group = "Chimney sweeps",
                     label = "Chimney sweeps less energy advisers, as they are")
  )
  for (row_name in names(rows)) {
    row_spec <- rows[[row_name]]
    label <- row_spec$label
    if (row_spec$kind == "fixed") {
      label <- paste0(effect_labels[[row_name]], ", all else held fixed")
    }
    is_alone <- row_spec$effect %in% effects[[arm_code]]$alone
    row_estimate <- tibble(label = latex_text(label))
    if (is_alone) {
      row_estimate$label <- paste0(row_estimate$label, MARK_ALONE)
      any_alone <- TRUE
    }
    row_se <- tibble(label = "")
    for (option in all_options) {
      row_estimate[[option]] <- ""
      row_se[[option]] <- ""
      if (!option %in% c(REFERENCE_OPTION, technologies[[arm_code]])) {
        next
      }
      if (row_spec$kind == "fixed") {
        effect_row <- table %>%
          filter(profile == ALL_EXPERTS, effect == row_name, outcome == option)
        estimate <- effect_row$ame
        se <- effect_row$se
      } else {
        # The difference between the professions' probabilities at the
        # reference vignette, each with their own characteristics: from the
        # draws of the averages, the same draws for both
        difference_draws <- draws[[row_spec$group]]["baseline", option, ] -
          draws[["Energy advisers"]]["baseline", option, ]
        baseline <- effects[[arm_code]]$baseline
        estimate <- baseline$probability[baseline$profile == row_spec$group &
                                           baseline$outcome == option] -
          baseline$probability[baseline$profile == "Energy advisers" &
                                 baseline$outcome == option]
        se <- sd(difference_draws)
      }
      row_estimate[[option]] <- fmt_num(100 * estimate, 1)
      row_se[[option]] <- paste0("(", fmt_num(100 * se, 1), ")")
      if (is_alone) {
        row_se[[option]] <- "(--)"
      }
    }
    cells <- bind_rows(cells, row_estimate, row_se)
  }
  panels[latex_text(ARM_LABELS[[arm_code]])] <- 2 * length(rows)
}
effects_note <- paste(
  "Over the experts of the arm, each at the reference vignette with their own",
  "characteristics: the change in the probability of naming each option, in",
  "percentage points, averaged over the experts and over the random constants.",
  "In parentheses, the standard error over", fmt_int(n_draws_kr), "Krinsky-Robb",
  "draws of the coefficients from the covariance matrix of the jackknife over",
  "experts (CV3)."
)
# What the effects of the characteristics are (Max, 2026-12-05, decisions of 3
# December, 14.16.3)
ASSOCIATION_SENTENCE <- paste(
  "The characteristics vary only between experts: each number compares experts",
  "who differ in it, all else held fixed, and is not an effect of the",
  "characteristic. The stated prices and the expected changes were asked after",
  "the vignettes."
)
id <- "tab_profession_effects"
notes_text <- paste(
  sample_sentence, fits_sentence("main", n_draws_model), effects_note,
  "All else held fixed: every expert once as an energy adviser and once in",
  "the other profession. As they are: the probability of the experts of the",
  "profession less that of the energy advisers, each with their own",
  "characteristics, so that it also holds how the professions differ in every",
  "other characteristic.", ASSOCIATION_SENTENCE, REFERENCE_VIGNETTE_SENTENCE,
  short_columns_note(all_options)
)
if (any_alone) {
  notes_text <- paste(notes_text, ALONE_EFFECTS_NOTE)
}
table_custom(
  cells, file.path(EXHIBITS_DIR, exhibit_path(id, "table")),
  notes = latex_text(notes_text),
  col_names = c("", label_of(all_options, OUTCOME_LABELS_SHORT, "outcome")),
  panels = panels
)
exhibits <- bind_rows(exhibits, exhibit_row(
  "characteristics", id, "table",
  "How the advice differs by profession, at the same house", "main"
))

# 14. Every characteristic -----------------------------------------------------
for (arm_code in ARMS) {
  table <- effects[[arm_code]]$table
  of_characteristic <- effects[[arm_code]]$of_characteristic %>%
    mutate(block = CHARACTERISTIC_BLOCKS[characteristic])
  options_of_arm <- c(REFERENCE_OPTION, technologies[[arm_code]])
  cells <- tibble()
  panels <- c()
  for (block_name in BLOCK_ORDER) {
    effects_of_block <- of_characteristic$effect[of_characteristic$block == block_name]
    for (effect_name in effects_of_block) {
      is_alone <- effect_name %in% effects[[arm_code]]$alone
      row_estimate <- tibble(label = latex_text(effect_labels[[effect_name]]))
      if (is_alone) {
        row_estimate$label <- paste0(row_estimate$label, MARK_ALONE)
      }
      row_se <- tibble(label = "")
      for (option in options_of_arm) {
        effect_row <- table %>%
          filter(profile == ALL_EXPERTS, effect == effect_name, outcome == option)
        row_estimate[[option]] <- fmt_num(100 * effect_row$ame, 1)
        row_se[[option]] <- paste0("(", fmt_num(100 * effect_row$se, 1), ")")
        if (is_alone) {
          row_se[[option]] <- "(--)"
        }
        if (is.na(effect_row$ame)) {
          row_se[[option]] <- ""
        }
      }
      cells <- bind_rows(cells, row_estimate, row_se)
    }
    panels[latex_text(label_of(block_name, BLOCK_LABELS, "block"))] <-
      2 * length(effects_of_block)
  }
  id <- paste0("tab_characteristics_effects_", arm_code)
  notes_text <- paste(
    sample_sentence, ARM_LABELS[[arm_code]], "only.",
    fits_sentence("main", n_draws_model), effects_note, REFERENCE_VIGNETTE_SENTENCE,
    "Each change with all else held fixed: the profession from an energy",
    "adviser; the stated price of an energy carrier from its 25th to its 75th",
    "percentile over the sample, which moves every option that it prices; a",
    "price not stated against the mean; the expected change of a carrier's",
    "price from \"about the same\"; the other continuous characteristics from",
    "their 25th to their 75th percentile; the 0/1 characteristics from 0 to 1;",
    "a category from its base level. An expert whose own answer to the",
    "question a change sets is blank is left out of that change's average.",
    ASSOCIATION_SENTENCE, short_columns_note(options_of_arm)
  )
  if (length(effects[[arm_code]]$alone) > 0) {
    notes_text <- paste(notes_text, ALONE_EFFECTS_NOTE)
  }
  table_custom(
    cells, file.path(EXHIBITS_DIR, exhibit_path(id, "table")),
    notes = latex_text(notes_text),
    col_names = c("", label_of(options_of_arm, OUTCOME_LABELS_SHORT, "outcome")),
    panels = panels
  )
  exhibits <- bind_rows(exhibits, exhibit_row(
    "characteristics", id, "table",
    paste0("How the advice differs with each characteristic, at the same house. ",
           ARM_LABELS[[arm_code]]),
    "appendix"
  ))
}

# 15. The list of exhibits and the numbers --------------------------------------
register_exhibits(exhibits, SCRIPT_NAME)
register_numbers(numbers, SCRIPT_NAME)
message(SCRIPT_NAME, ": done; the measures in ", file.path(RESULTS_DIR, "explained.rds"))
