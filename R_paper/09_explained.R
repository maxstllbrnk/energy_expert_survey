################################################################################
# 09_explained.R — question 3: how far apart the experts' advice would be, and
#                  each option's share, if the experts differed only in their
#                  characteristics (Model 2, `main`); how much of their
#                  differences these predict, from Model 2 and from the
#                  facts alone (`facts`), each against Model 1 (`house`); the
#                  tests and the effects of the characteristics; the
#                  coefficients of Model 2; the term for a house built in 2000
#                  at 70 kWh/m² with and without
# Inputs : MODELS_DIR/<arm>/<fit>/results.rds, jackknife.rds and
#          jackknife_moves.rds of the five fits, and model.rds of main, facts
#          and main_without_yd; MODELS_DIR/<arm>/cells.rds and
#          likelihood_noise.rds (06_estimate_models.R); where they exist, the
#          robustness fits main_dummies, house_complete and main_complete with
#          their robustness.rds; RESULTS_DIR/spread.rds
#          (08_heterogeneity.R) and model_free.rds (05_model_free.R);
#          CLEAN_DATA_DIR/sample.rds, answers.rds and reference_values.rds
# Outputs: EXHIBITS_DIR/figures/fig_spread_characteristics.pdf,
#          fig_residual_taste.pdf, fig_explained.pdf, fig_explained_blocks.pdf
#          and fig_explained_characteristics.pdf (both where an option has a
#          bounded part), fig_profession_effects.pdf,
#          fig_characteristics_<block>.pdf (prices, person, firm; a block
#          with more rows than a figure holds in parts, _2, _3);
#          EXHIBITS_DIR/tables/tab_spread_characteristics.tex,
#          tab_residual_taste.tex, tab_explained_<arm>.tex,
#          tab_blank_robustness.tex,
#          tab_characteristics_tests.tex, tab_explained_parts_<arm>.tex,
#          tab_explained_pairs.tex, tab_main_coefficients_<arm>.tex,
#          tab_main_prices.tex, tab_year_demand.tex,
#          tab_year_demand_measures.tex, tab_profession_effects.tex,
#          tab_characteristics_effects_<arm>.tex; numbers.tex; the list of
#          exhibits;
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
#                The exhibits say, as section 4 of the paper: (a) the unadjusted
#                share explained, its noise part the noise share, (a) less it the
#                noise-adjusted share explained (Max, 2026-12-28)
#   (b')         the variance of the predicted shift over itself plus the
#                larger model's variance of the tastes, inside one model
#   mor_same     the median odds ratio of two experts with the same
#                characteristics: that of 08 to the power of the square root of
#                1 less the noise-adjusted share explained (Max, 2026-12-28;
#                the noise-adjusted share on Claude's recommendation, agreed the
#                same day: functions/model_measures.R); a number of the text, in
#                no exhibit
#   parts        each block's and each characteristic's part of the predicted
#                shift, adding to 100%, once more without the barely identified
#                coefficients (the screen, review 4.7)
# From Model 2 alone (Max, 2026-12-15, ToDos/walkthrough_plan_261214.md,
# section 11; expert_spread_measures()): the probabilities of the experts at the
# reference house if they differed only in their characteristics, the taste
# that these do not explain at its median (Max, 2026-12-23), next to Model 1's
# over all tastes; and each option's share with that taste at its median. The
# shifts are as estimated, so the box holds the noise of their coefficients,
# which widens it where the characteristics explain little and can narrow a box
# that is wide in truth (tests/test_expert_spread.R; worded with that condition
# since 2026-12-24); the box is an illustration, without intervals, and the
# inference rests on
# the shares net of noise and the Wald tests (Max, 2026-12-23). The width of the
# first once more averaged over that taste, and from the fit without the prices
# and expectations, which were asked after the vignettes (Max, 2026-12-15,
# section 11.1 of the plan).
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
# How a blank is treated (Max, 2026-12-24; README, "Changes to the protocol"):
# Model 2 sets a blank to the group's mean or share, without a dummy. The same
# measures from the two robustness checks of 06 (ROBUSTNESS_FITS in
# functions/model_exhibits.R): Model 2 with a dummy for each blank price and
# each blank expected change, against Model 1; and both models on the experts
# who answered every question behind a term of Model 2. same_sample: whether
# the fits are of every expert of the group. label: the column of
# tab_blank_robustness.
ROBUSTNESS_COMPARISONS <- tribble(
  ~comparison,          ~smaller,         ~larger,         ~same_sample, ~label,
  "house_main_dummies", "house",          "main_dummies",  TRUE,         "With a dummy for each blank price and expectation",
  "complete_cases",     "house_complete", "main_complete", FALSE,        "Only experts without a blank"
)

# 1. Data ----------------------------------------------------------------------
sample <- readRDS(file.path(CLEAN_DATA_DIR, "sample.rds"))
answers <- readRDS(file.path(CLEAN_DATA_DIR, "answers.rds"))
reference_values <- readRDS(file.path(CLEAN_DATA_DIR, "reference_values.rds"))
check_unique(sample, "resp_uid")
check_unique(answers, c("resp_uid", "vig_num"))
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
expert_spread <- tibble()
n_experts_spread <- c()
houses <- design_houses()
tests <- tibble()
arm_tests <- list()
technologies <- list()
fingerprints <- list()
robustness_explained <- tibble()
robustness_parts <- tibble()
robustness_tests <- tibble()
robustness_fits <- tibble()
robustness_problems <- character(0)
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
    # Model 2 alone: the experts at their characteristics, and the same from the
    # fit without the prices and expectations (Max, 2026-12-15)
    if (COMPARISONS$comparison[k] %in% c("house_main", "house_facts")) {
      spread_larger <- expert_spread_measures(larger$copy, contrasts, houses,
                                              COMPARISONS$larger[k])
      expert_spread <- bind_rows(expert_spread, spread_larger$measures %>%
                                   mutate(arm = arm_code))
      n_experts_spread[arm_code] <- spread_larger$n_experts
    }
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

  # (e) How a blank is treated (Max, 2026-12-24): the same measures and tests
  # from the robustness fits of 06 (ROBUSTNESS_COMPARISONS, section 1 above).
  # A robustness fit cannot stop a run (project profile, rule of 2026-12-07):
  # where a fit stopped in 06, is of another run than Models 1 and 2, or
  # anything here stops, the comparison is left out and its reason kept
  # (robustness_problems), which the table and check_results.R show. A
  # comparison of fits on a subsample of the experts (same_sample FALSE) is
  # computed like the other, but tab_blank_robustness shows its column only
  # where each of its two fits has MIN_EXPERTS_PER_PARAMETER experts per
  # parameter (config.R): `shown` below.
  # tryCatch(): runs the lines between the braces, and on an error returns what
  # `error =` gives, here the error's message; the lines assign as they would
  # outside it.
  for (k in seq_len(nrow(ROBUSTNESS_COMPARISONS))) {
    comparison_name <- ROBUSTNESS_COMPARISONS$comparison[k]
    problem <- tryCatch({
      loaded <- list()
      loaded_moves <- list()
      for (fit_name in c(ROBUSTNESS_COMPARISONS$smaller[k],
                         ROBUSTNESS_COMPARISONS$larger[k])) {
        if (!fit_name %in% ROBUSTNESS_FITS) {
          loaded[[fit_name]] <- fits[[arm_code]][[fit_name]]
          loaded_moves[[fit_name]] <- moves[[fit_name]]
          next
        }
        info_file <- file.path(MODELS_DIR, arm_code, fit_name,
                               ROBUSTNESS_INFO_FILE[[fit_name]])
        if (!file.exists(info_file)) {
          stop("06 has not estimated ", fit_name)
        }
        info <- readRDS(info_file)
        if (!is.na(info$error)) {
          stop(fit_name, " stopped in 06: ", info$error)
        }
        if (!is.na(info$jackknife_error)) {
          stop("the jackknife of ", fit_name, " stopped in 06: ", info$jackknife_error)
        }
        # The experts the fit has to rest on: the arm's sample, or the complete
        # cases that 02 counted (r-reviewer, 2026-12-24)
        sample_hash <- reference_values$sample_hash[[arm_code]]
        if (!ROBUSTNESS_COMPARISONS$same_sample[k]) {
          complete_hash <- readRDS(file.path(REPORT_DIR, "sample_flow.rds"))$complete_hash
          if (is.null(complete_hash)) {
            stop("sample_flow.rds has no complete cases: run 02_define_sample.R again")
          }
          sample_hash <- complete_hash[[arm_code]]
        }
        fit <- load_fit(arm_code, fit_name, reference_values, sample_hash = sample_hash)
        if (!identical(info$fingerprint, fit$results$fingerprint) ||
            !identical(info$fingerprint_house,
                       fits[[arm_code]]$house$results$fingerprint) ||
            !identical(info$fingerprint_main, main$results$fingerprint)) {
          stop(fit_name, " is of another run of 06 than Models 1 and 2")
        }
        fit_moves <- readRDS(file.path(MODELS_DIR, arm_code, fit_name,
                                       "jackknife_moves.rds"))
        if (!identical(fit_moves$fingerprint, fit$jackknife$fingerprint) ||
            !identical(fit_moves$maxima_fingerprint, fit$jackknife$maxima_fingerprint)) {
          stop("the moves of ", fit_name, " are not of its jackknife")
        }
        fit$cells <- info$cells
        loaded[[fit_name]] <- fit
        loaded_moves[[fit_name]] <- fit_moves
      }
      smaller <- loaded[[ROBUSTNESS_COMPARISONS$smaller[k]]]
      larger <- loaded[[ROBUSTNESS_COMPARISONS$larger[k]]]
      # Whether the table shows the comparison: the thinner of its two fits
      # decides, and only where they are on a subsample of the experts
      shown <- TRUE
      if (!ROBUSTNESS_COMPARISONS$same_sample[k]) {
        per_parameter <- c(
          smaller$results$fit$n_experts / smaller$results$fit$n_parameters,
          larger$results$fit$n_experts / larger$results$fit$n_parameters
        )
        shown <- min(per_parameter) >= MIN_EXPERTS_PER_PARAMETER
      }
      model_large <- readRDS(file.path(MODELS_DIR, arm_code,
                                       ROBUSTNESS_COMPARISONS$larger[k], "model.rds"))
      contrasts <- expert_contrasts(model_large, smaller$copy, larger$copy)
      rm(model_large)
      blocks <- added_blocks(contrasts$added, larger$copy$outcomes, arm_code)
      # Without the coverage check and the check of the sandwich: the rows take
      # the interval that the check of Model 2 chooses (step (f))
      measures <- explained_measures(
        smaller$copy, larger$copy, loaded_moves[[ROBUSTNESS_COMPARISONS$smaller[k]]],
        loaded_moves[[ROBUSTNESS_COMPARISONS$larger[k]]], contrasts, blocks,
        comparison_name
      )
      # The tests of the larger fit, as (c), with the cells 06 counted for it
      families_larger <- test_families(larger$results, arm_code)
      families_larger <- families_larger[c("The characteristics",
                                           "Prices and expectations")]
      tests_larger <- wald_tests(
        larger$results, larger$jackknife$vcov, families_larger,
        directions = alone_directions(larger$results, larger$cells)
      )
      robustness_explained <- bind_rows(robustness_explained, measures$explained %>%
                                          mutate(arm = arm_code))
      robustness_parts <- bind_rows(robustness_parts, measures$parts %>%
                                      mutate(arm = arm_code))
      robustness_tests <- bind_rows(robustness_tests, tests_larger %>%
                                      mutate(arm = arm_code, comparison = comparison_name))
      robustness_fits <- bind_rows(robustness_fits, tibble(
        arm = arm_code,
        comparison = comparison_name,
        experts = larger$results$fit$n_experts,
        parameters_smaller = smaller$results$fit$n_parameters,
        parameters_larger = larger$results$fit$n_parameters,
        shown = shown,
        log_likelihood = larger$results$fit$log_likelihood,
        fingerprint_smaller = smaller$results$fingerprint,
        fingerprint_larger = larger$results$fingerprint
      ))
      NA_character_
    }, error = function(e) conditionMessage(e))
    if (!is.na(problem)) {
      robustness_problems[paste(arm_code, comparison_name)] <- problem
      message("Arm ", arm_code, ", ", comparison_name, " is left out: ", problem)
    }
  }
}

# (f) The interval of (a), its noise part and (a) less it, one method for every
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
# The rows of the robustness checks of (e) take the same interval, without a
# coverage check of their own, so they carry no mark c
if (nrow(robustness_explained) > 0) {
  robustness_explained <- robustness_explained %>%
    mutate(percentile_low = ci_low, percentile_high = ci_high)
  if (share_interval == "bc") {
    robustness_explained <- robustness_explained %>%
      mutate(ci_low = if_else(measure %in% SHARE_MEASURES, bc_low, ci_low),
             ci_high = if_else(measure %in% SHARE_MEASURES, bc_high, ci_high))
  }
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
      stop("The fits differ in their number of draws, which the deck and the report quote once")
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
             expert_spread = expert_spread,
             n_experts_spread = n_experts_spread,
             n_draws_expert = c(own_average = N_DRAWS_EXPERT,
                                pooled = N_DRAWS_EXPERT_POOLED),
             year_demand = year_demand,
             arm_tests = arm_tests,
             support = support_main,
             # How a blank is treated ((e) of section 2): fits, one row per
             # arm x comparison that could be computed, with the fingerprints
             # of its two fits, their parameters and whether the table shows
             # it; problems, why another could not; the bar on the experts per
             # parameter that `shown` was judged by, which a file written
             # before 2026-12-25 does not have, so that its readers ask for 09
             # again rather than show a column unjudged
             robustness = list(comparisons = ROBUSTNESS_COMPARISONS,
                               explained = robustness_explained,
                               parts = robustness_parts,
                               tests = robustness_tests,
                               fits = robustness_fits,
                               problems = robustness_problems,
                               min_experts_per_parameter = MIN_EXPERTS_PER_PARAMETER)),
        file.path(RESULTS_DIR, "explained.rds"))

# 4. What the tables share -----------------------------------------------------
all_technologies <- names(OUTCOME_LABELS)[names(OUTCOME_LABELS) %in%
                                            unlist(technologies)]
# The notes are short since 2026-12-09 (Max, ToDos/exhibits_plan_261209.md, Q3
# (a): at most NOTE_MAX_WORDS words): the model and the experts
# (note_start()), the units, the marks, the interval in a word. The rest is
# said once, on the deck's reading slides (docs/exhibit_guide.csv) and in the
# report: the intervals of the effects and the measures are percentiles over
# the Krinsky-Robb draws of the jackknife's covariance matrix (CV3); share (a)
# is 1 less the variance of the taste for the option against the heat pump in
# the larger model over that in Model 1, its noise part the part that terms
# explaining nothing would produce (tr(S V) over the variance in Model 1, S the
# covariance of the terms over the experts, V that of the coefficients), and
# (a) less it the counterpart of an adjusted R². Since 2026-12-09 the notes no
# longer carry the sentence of 17.6 (iii) on the taste for the gas or oil
# heating in arm fw (thin_taste_sentence()), which section 14 of the check
# file and the report hold (Max, Q3 (a), table 3.4 of the plan).
interval_sentence <- "95% intervals in brackets."
#' The sentence of a note on the intervals of an exhibit that shows the rows
#' `shown` of explained: the method in a word, BC for (a), its noise part and
#' (a) less it where 09 chose it (15.4 (b), 17.3 (b)), and the marks c and d of
#' the rows it shows, a clause each (17.4 (b), 17.5 (b)). How the interval was
#' chosen, and the coverage of each marked row, are in section 19 of the check
#' file and in the report (Max, 2026-12-09, Q3 (a), table 3.4 of the plan).
#'
#' @param shown the rows of explained that the exhibit shows
#' @param kind  "table": intervals in brackets, marks as letters; "figure":
#'              intervals as lines, a marked row as a hollow point
#' @param others the exhibit's columns with an interval that are not shares of
#'              SHARE_MEASURES and so keep the percentile interval where 09
#'              chose BC, in words ("Within Model 2"); NULL where there are none
#' @return plain text
share_interval_text <- function(shown, kind = "table", others = NULL) {
  shown_share <- shown %>%
    filter(measure %in% SHARE_MEASURES, is.finite(ci_low))
  # Shorter since 2026-12-09 (Q3 (a)): the jackknife, the intervals' default,
  # is named on the deck's slide of what the notes leave out; until then
  # "95% intervals in brackets (jackknife; BC for the shares)", "c: under 90%
  # coverage in its check" and "Hollow: marked c or d in the table."
  # Since 2026-12-14 every method the exhibit uses is named (the rule of 37.8
  # (c) of the decisions of 3 December, agreed by Max): BC for the shares where
  # 09 chose it, and the percentile interval for the columns others names,
  # which are not shares of SHARE_MEASURES, or for every column where 09 kept
  # it; until then "(BC for shares)" or nothing
  method <- " (percentiles)"
  if (share_interval == "bc" && nrow(shown_share) > 0) {
    method <- " (BC)"
    if (!is.null(others)) {
      method <- paste0(" (BC; ", others, ": percentiles)")
    }
  }
  if (kind == "figure") {
    text <- paste0("Lines: 95% intervals", method, "; dashed: unbounded.")
    if (any(shown_share$low_coverage | shown_share$one_sided)) {
      text <- paste(text, "Hollow: c or d in the tables.")
    }
    return(text)
  }
  text <- paste0("95% intervals", method, ".")
  if (any(shown_share$low_coverage)) {
    # "below" and "or unmeasured" since 2026-12-14, a word shorter than "under"
    # and ", or not measured", so that the longest note of tab_explained_pairs
    # stays within NOTE_MAX_WORDS with every mark on (r-reviewer, 2026-12-14)
    text <- paste0(text, " c: coverage below ", 100 * LOW_COVERAGE, "%")
    # A shown row bounded in none of its simulated estimates is marked c too,
    # "not measured" (Claude's reading, agreed by Max on 2026-12-07, 19.3 (b))
    if (any(shown_share$low_coverage & is.na(shown_share$coverage))) {
      text <- paste0(text, " or unmeasured")
    }
    text <- paste0(text, ".")
  }
  if (any(shown_share$one_sided)) {
    text <- paste(text, "d: draws all on one side.")
  }
  text
}
#' One row of explained, or none. explained holds a pair in the order of the
#' model's options, the tables in that of OUTCOME_LABELS; a measure of a pair
#' does not depend on its order, so either order is the pair (until 2026-12-06
#' only the first was looked up, and the pairs held in the other order were
#' left blank)
#'
#' @param rows the measures to look in: explained, or those of the robustness
#'             checks of how a blank is treated (robustness_explained)
explained_row <- function(arm_code, comparison_name, measure_name, option_1, option_2,
                          rows = explained) {
  # No comparison of the robustness checks could be computed
  if (nrow(rows) == 0) {
    return(rows)
  }
  row <- rows %>%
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
explained_cells <- function(arm_code, comparison_name, measure_name, option_1, option_2,
                            rows = explained) {
  row <- explained_row(arm_code, comparison_name, measure_name, option_1, option_2,
                       rows = rows)
  if (nrow(row) == 0) {
    return(c("", ""))
  }
  c(fmt_pct(row$estimate),
    paste0(interval_text(100 * row$ci_low, 100 * row$ci_high, 1), row_marks(row)))
}
exhibits <- tibble()
numbers <- character(0)

# 5. If the experts differed only in their characteristics ---------------------
# Max, 2026-12-15 (ToDos/walkthrough_plan_261214.md, section 11): the box plot and
# the median taste of question 2, from Model 2. Each expert of the sample keeps
# the characteristics they answered, and the taste that these do not explain is
# set to its median, 0 (Max, 2026-12-23: "as if saying each experts tastes
# depends only on the observed characteristics"), so that each expert's taste is
# what their characteristics predict. Its spread over the experts is how far
# apart their advice would be if they differed in nothing else. From 15 to 23
# December the probabilities were averaged over that taste instead, which the
# table keeps as a column. Neither width is a share of what the characteristics
# explain: at 0 a rare option's box sits where the logit's curve is flat (report,
# section 8.4). The shifts are fitted values, at the estimated coefficients,
# whose noise spreads them further than the true ones. So the box is an
# illustration, without intervals, and the inference rests on the shares net of
# noise and the Wald tests (Max, 2026-12-23; expert_spread_measures()). The
# prices and expectations, asked after the vignettes, are among the
# characteristics, so the spread is an association.
all_options <- c(REFERENCE_OPTION, all_technologies)
all_option_levels <- label_of(all_options, OUTCOME_LABELS, "outcome")
arm_levels <- unname(ARM_LABELS[ARMS])
# Side by side within an option, the first arm or series above
beside <- position_dodge(width = 0.6, orientation = "y", reverse = TRUE)
#' One measure of one option of one arm, as estimated, without an interval
#' (Max, 2026-12-23), or an empty cell where the arm does not have the option
#'
#' @param from "main": Model 2's measures above; "facts": those of Model 2 without
#'             prices and expectations; "house": Model 1's, of 08
#' @param kind "pct" a share, in percent; "points" a difference of two shares, in
#'             percentage points; "range" a width already in points
expert_cell <- function(arm_code, from, measure_name, option, kind) {
  rows <- expert_spread
  if (from == "house") {
    rows <- spread$measures
  }
  row <- rows %>%
    filter(arm == arm_code, model == from, measure == measure_name,
           technology_1 == option, technology_2 == REFERENCE_OPTION)
  if (!option %in% c(REFERENCE_OPTION, technologies[[arm_code]])) {
    return("")
  }
  if (nrow(row) != 1) {
    stop(nrow(row), " rows of ", measure_name, " of ", option, " in arm ", arm_code,
         ", model ", from, ": run 08 again")
  }
  if (kind == "pct") {
    return(fmt_pct(row$estimate))
  }
  if (kind == "points") {
    return(fmt_num(100 * row$estimate, 1))
  }
  fmt_num(row$estimate, 1)
}

# (a) The box plot (since 2026-12-23 only in the deck's backup, not for the
# paper: Max, as its widths depend on how the residual taste is set and on where
# an option's probability lies, so they can mislead). Per arm and option
# two boxes: Model 1's of fig_probability_spread (08), the experts drawn from
# the distribution of all tastes, and Model 2's, the experts of the sample at
# their characteristics with the residual taste at its median (Max,
# 2026-12-23); the dot the mean of each box. Each width as estimated, without
# its interval (Max, 2026-12-23): the figure illustrates, and Model 1's interval
# is in tab_probability_spread (08). A file of 09 from before 23 December lacks
# Model 2's box at the median: 09 makes it anew, so only check_results.R and 12
# meet such a file.
box_measures <- tribble(
  ~model,  ~measure,                  ~column,
  "house", "prob_p10_reference",      "p10",
  "house", "prob_p25_reference",      "p25",
  "house", "prob_p50_reference",      "p50",
  "house", "prob_p75_reference",      "p75",
  "house", "prob_p90_reference",      "p90",
  "house", "share_average_reference", "mean",
  "house", "prob_range_reference",    "range",
  "main",  "median_p10_reference",    "p10",
  "main",  "median_p25_reference",    "p25",
  "main",  "median_p50_reference",    "p50",
  "main",  "median_p75_reference",    "p75",
  "main",  "median_p90_reference",    "p90",
  "main",  "share_median_reference",  "mean",
  "main",  "median_range_reference",  "range"
)
box_columns_of_figure <- c("p10", "p25", "p50", "p75", "p90", "mean", "range")
box_series <- c(house = "All their differences (Model 1)",
                main = "Only their characteristics (Model 2)")
boxes <- bind_rows(spread$measures, expert_spread) %>%
  filter(technology_2 == REFERENCE_OPTION) %>%
  # inner_join(): only the measures of the list, each of its model
  inner_join(box_measures, by = c("model", "measure"), relationship = "many-to-one") %>%
  # In percent, as the axis shows them; the width already is in points
  mutate(estimate = if_else(column == "range", estimate, 100 * estimate)) %>%
  select(arm, model, technology_1, column, estimate) %>%
  pivot_wider(names_from = column, values_from = estimate) %>%
  mutate(option_label = factor(label_of(technology_1, OUTCOME_LABELS, "outcome"),
                               levels = all_option_levels),
         arm_label = factor(label_of(arm, ARM_LABELS, "arm"), levels = arm_levels),
         series = factor(unname(box_series[model]), levels = unname(box_series)),
         range_text = fmt_num(range, 0))
if (!all(box_columns_of_figure %in% names(boxes)) ||
    anyNA(boxes[, box_columns_of_figure]) ||
    nrow(boxes) != 2 * (length(unlist(technologies)) + length(ARMS))) {
  stop("The boxes of Models 1 and 2 are not complete: run 08 again")
}
box_colours <- c(COLOUR_INK, COLOUR_BAR)
names(box_colours) <- box_series
# Wider than in the other figures, for the two lines of text of a row
beside_boxes <- position_dodge(width = 0.75, orientation = "y", reverse = TRUE)
# geom_linerange(): the whiskers; geom_crossbar(): the box with a line at the
# median; the width right of each whisker
plot <- ggplot(boxes, aes(y = option_label, group = series)) +
  geom_linerange(aes(xmin = p10, xmax = p90, colour = series), position = beside_boxes,
                 linewidth = 0.4) +
  geom_crossbar(aes(x = p50, xmin = p25, xmax = p75, colour = series, fill = series),
                position = beside_boxes, width = 0.55, linewidth = 0.35, alpha = 0.35,
                orientation = "y") +
  geom_point(aes(x = mean, shape = series), position = beside_boxes,
             colour = COLOUR_INK, fill = "white", size = 1, stroke = 0.35) +
  geom_text(aes(x = p90, label = range_text), position = beside_boxes,
            hjust = -0.12, size = (figure_font_size - 2.5) / .pt, colour = COLOUR_INK) +
  scale_colour_manual(values = box_colours) +
  scale_fill_manual(values = box_colours) +
  scale_shape_manual(values = SERIES_SHAPES[1:2]) +
  scale_y_discrete(limits = rev(all_option_levels)) +
  # Room right of 100 for the widths
  scale_x_continuous(limits = c(0, 115), breaks = seq(0, 100, 25),
                     expand = expansion(mult = c(0, 0))) +
  facet_wrap(~arm_label, ncol = length(ARMS)) +
  labs(x = "Probability of the recommendation at the reference house (%)", y = NULL,
       colour = NULL, fill = NULL, shape = NULL) +
  theme(panel.grid.major.y = element_blank(),
        strip.text = element_text(size = figure_font_size - 1),
        axis.text = element_text(size = figure_font_size - 2),
        legend.key.size = unit(8, "pt"))
id <- "fig_spread_characteristics"
save_figure(plot, file.path(EXHIBITS_DIR, exhibit_path(id, "figure")), size = "full")
exhibits <- bind_rows(exhibits, exhibit_row(
  "characteristics", id, "figure",
  "How differently would experts advise if only their characteristics differed?",
  "deck",
  note = paste(
    note_start(sample, "Models 1 and 2"), "Probabilities at the reference house.",
    "Model 2: each expert at their characteristics, the taste these do not",
    "explain at its median; its box also holds the estimates' noise. Box: 25th",
    "to 75th percentile; line: median; whiskers: 10th to 90th, width in points;",
    "dot: mean. Associations, not effects."
  )
))

# Its table (deck only, as the figure): the five widths, and the percentiles of
# Model 2's box, as estimated, without intervals (Max, 2026-12-23). Model 2 over
# all its differences, the taste that the characteristics do not explain drawn
# for each expert, is a check: it should be close to Model 1. The fourth width
# is that of the characteristics in the fit without the stated prices and the
# expected changes, which were asked after the vignettes, so that they could
# follow from the advice (Max, 2026-12-15, section 11.1 of the plan), at the
# median as the box. The fifth averages each expert's probability over that
# taste, the box from 15 to 23 December, beside the box at its median (Max,
# 2026-12-23), labelled in full, as "the same" would point to the fourth. The
# figure keeps the two boxes. The numbers of the box at the median are
# named Median..., those averaged Prob..., as before 23 December.
box_columns <- tribble(
  ~column,    ~from,   ~measure,                 ~kind,   ~macro,
  "model_1",  "house", "prob_range_reference",   "range", "",
  "pooled",   "main",  "pooled_range_reference", "range", "PooledRange",
  "range",    "main",  "median_range_reference", "range", "MedianRange",
  "facts",    "facts", "median_range_reference", "range", "MedianRangeFacts",
  "averaged", "main",  "prob_range_reference",   "range", "ProbRange",
  "p10",      "main",  "median_p10_reference",   "pct",   "MedianTen",
  "p25",      "main",  "median_p25_reference",   "pct",   "MedianTwentyFive",
  "p50",      "main",  "median_p50_reference",   "pct",   "MedianMedian",
  "p75",      "main",  "median_p75_reference",   "pct",   "MedianSeventyFive",
  "p90",      "main",  "median_p90_reference",   "pct",   "MedianNinety"
)
# (b) The shares with the taste that the characteristics do not explain at its
# median, 0 (fig_residual_taste and tab_residual_taste, deck only since
# 2026-12-23, as the box: Max): as
# fig_median_taste of 08, with the experts' characteristics kept. The step from
# the share averaged over these tastes to that with them at 0 is within Model 2;
# Model 1's share with every taste at its median, the characteristics' part
# included, stands beside it.
residual_columns <- tribble(
  ~column,                ~from,   ~measure,                     ~kind,    ~macro,
  "average",              "main",  "share_average",              "pct",    "ShareAverage",
  "median",               "main",  "share_median",               "pct",    "ShareMedian",
  "difference",           "main",  "share_difference",           "points", "ShareDifference",
  "model_1",              "house", "share_median",               "pct",    "",
  "average_reference",    "main",  "share_average_reference",    "pct",    "ShareAverageReference",
  "median_reference",     "main",  "share_median_reference",     "pct",    "ShareMedianReference",
  "difference_reference", "main",  "share_difference_reference", "points", "ShareDifferenceReference",
  "model_1_reference",    "house", "share_median_reference",     "pct",    ""
)
#' The rows of a table of these measures, one per option, each measure as
#' estimated, a panel per arm, and the numbers of the text: Model 2's as
#' explained<macro><Option><Arm>, as Model 1's are spread<macro><...> in 08
expert_table <- function(columns) {
  cells <- tibble()
  panels <- c()
  table_numbers <- character(0)
  for (arm_code in ARMS) {
    options_of_arm <- c(REFERENCE_OPTION, technologies[[arm_code]])
    for (option in options_of_arm) {
      row_estimate <- tibble(label = latex_text(OUTCOME_LABELS[[option]]))
      for (k in seq_len(nrow(columns))) {
        value <- expert_cell(arm_code, columns$from[k], columns$measure[k], option,
                             columns$kind[k])
        row_estimate[[columns$column[k]]] <- value
        if (columns$macro[k] != "") {
          name <- paste0("explained", columns$macro[k], OUTCOME_MACRO_NAMES[[option]],
                         str_to_title(arm_code))
          table_numbers[name] <- value
        }
      }
      cells <- bind_rows(cells, row_estimate)
    }
    panels[latex_text(ARM_LABELS[[arm_code]])] <- length(options_of_arm)
  }
  list(cells = cells, panels = panels, numbers = table_numbers)
}
table <- expert_table(box_columns)
numbers <- c(numbers, table$numbers)
id <- "tab_spread_characteristics"
table_custom(
  table$cells, file.path(EXHIBITS_DIR, exhibit_path(id, "table")),
  notes = latex_text(paste(
    note_start(sample, "Models 1 and 2"), "Probabilities at the reference house,",
    "as estimated. Characteristics only, the estimates' noise included:",
    "the taste these do not explain at its median, also without prices and",
    "expectations, estimated anew; last, averaged over it. All",
    "differences: that taste drawn; a check against Model 1. Associations, not",
    "effects."
  )),
  col_names = c("", "Model 1", "Model 2, all differences",
                "Model 2, characteristics only", "The same, without prices and expectations",
                "Characteristics only, averaged over the residual taste",
                "10th", "25th", "50th", "75th", "90th") %>%
    multiline_header(width = 15),
  header = c(" " = 1, "Width, 10th to 90th percentile (points)" = 5,
             "Model 2, characteristics only: percentile" = 5),
  panels = table$panels
)
exhibits <- bind_rows(exhibits, exhibit_row(
  "characteristics", id, "table",
  "How the experts' probabilities would spread with their characteristics alone",
  "deck"
))

# The figure of the shares: per option and arm, averaged over the taste that the
# characteristics do not explain (hollow) and with it at its median (filled),
# joined by a line, as estimated, without intervals (Max, 2026-12-23); a cross
# for Model 1's share with every taste at its median
residual_measures <- tribble(
  ~from,   ~measure,                  ~where,      ~taste,
  "main",  "share_average",           "houses",    "average",
  "main",  "share_median",            "houses",    "median",
  "house", "share_median",            "houses",    "model_1",
  "main",  "share_average_reference", "reference", "average",
  "main",  "share_median_reference",  "reference", "median",
  "house", "share_median_reference",  "reference", "model_1"
)
where_labels <- c(houses = "Over the 128 houses", reference = "At the reference house")
residual_points <- bind_rows(spread$measures, expert_spread) %>%
  filter(technology_2 == REFERENCE_OPTION) %>%
  # inner_join(): only the measures of the list, each of its model
  inner_join(residual_measures, by = c("model" = "from", "measure"),
             relationship = "many-to-one") %>%
  mutate(estimate = 100 * estimate,
         option_label = factor(label_of(technology_1, OUTCOME_LABELS, "outcome"),
                               levels = all_option_levels),
         arm_label = factor(label_of(arm, ARM_LABELS, "arm"), levels = arm_levels),
         where_label = factor(unname(where_labels[where]), levels = unname(where_labels)),
         fill_key = if_else(taste == "average", "none", as.character(arm_label)))
points_main <- residual_points %>%
  filter(taste != "model_1")
points_model_1 <- residual_points %>%
  filter(taste == "model_1")
residual_lines <- points_main %>%
  select(arm_label, option_label, where_label, taste, estimate) %>%
  pivot_wider(names_from = taste, values_from = estimate)
plot <- ggplot(points_main, aes(y = option_label, group = arm_label)) +
  geom_linerange(data = residual_lines,
                 aes(xmin = pmin(average, median), xmax = pmax(average, median),
                     colour = arm_label),
                 position = beside, linewidth = 0.6) +
  geom_point(aes(x = estimate, shape = arm_label, fill = fill_key), position = beside,
             colour = COLOUR_INK, size = 1.4, stroke = 0.35) +
  # shape 4: a cross
  geom_point(data = points_model_1, aes(x = estimate), position = beside,
             colour = COLOUR_INK, shape = 4, size = 1.3, stroke = 0.45) +
  scale_colour_manual(values = ARM_COLOURS[arm_levels], limits = arm_levels) +
  scale_shape_manual(values = SERIES_SHAPES[1:2], limits = arm_levels) +
  scale_fill_manual(values = c(ARM_COLOURS[arm_levels], none = "white"), guide = "none") +
  scale_y_discrete(limits = rev(all_option_levels)) +
  scale_x_continuous(limits = c(0, NA), expand = expansion(mult = c(0, 0.04))) +
  facet_wrap(~where_label, ncol = 2) +
  # override.aes: the symbols of the legend filled in the arm's colour
  guides(shape = guide_legend(override.aes = list(fill = unname(ARM_COLOURS[arm_levels])))) +
  labs(x = "Share of the recommendations (%)", y = NULL, colour = NULL, shape = NULL) +
  theme(panel.grid.major.y = element_blank(),
        strip.text = element_text(size = figure_font_size - 1),
        axis.text = element_text(size = figure_font_size - 2),
        legend.key.size = unit(8, "pt"))
id <- "fig_residual_taste"
save_figure(plot, file.path(EXHIBITS_DIR, exhibit_path(id, "figure")), size = "full")
exhibits <- bind_rows(exhibits, exhibit_row(
  "characteristics", id, "figure",
  "Which share would each option have if experts differed only in their characteristics?",
  "deck",
  note = paste(
    note_start(sample, "Models 1 and 2"), "Model 2, each expert at their",
    "characteristics: hollow, averaged over the taste these do not explain;",
    "filled, that taste at its median. Cross: Model 1, every taste at its median.",
    "As estimated. A thought experiment, not a forecast."
  )
))
table <- expert_table(residual_columns)
numbers <- c(numbers, table$numbers)
id <- "tab_residual_taste"
table_custom(
  table$cells, file.path(EXHIBITS_DIR, exhibit_path(id, "table")),
  notes = latex_text(paste(
    note_start(sample, "Models 1 and 2"), "Each option's share, as estimated.",
    "Model 2: each expert at their characteristics; the residual taste is what",
    "these do not explain. Model 1: every taste at its median. A thought",
    "experiment, not a forecast."
  )),
  col_names = c("", rep(c("Averaged over the residual taste",
                          "Residual taste at its median", "Difference (points)",
                          "Model 1, median taste"), 2)) %>%
    multiline_header(width = 13),
  header = c(" " = 1, "Over the 128 houses of the design" = 4,
             "At the reference house" = 4),
  panels = table$panels
)
exhibits <- bind_rows(exhibits, exhibit_row(
  "characteristics", id, "table",
  "The shares of the options if experts differed only in their characteristics",
  "deck"
))

# 6. How much the characteristics explain --------------------------------------
# In words since 2026-12-10 (Max, after his look at the deck of the run on 5,000
# draws: "nobody knows what is meant by (a)"; "The facts" says nothing), and in
# those of section 4 of the paper since 2026-12-28 (Max: "yes, rename the table
# terms"): share (a) is the "Unadjusted share explained", the share of the
# variance of the experts' tastes in Model 1 that the characteristics explain;
# its noise part the "Noise share"; (a) less it the "Noise-adjusted share
# explained"; until then "Share explained", "Noise part" and "Net of noise". The
# facts are "All but prices and expectations", after all characteristics, which
# the figure shows
explained_columns <- tribble(
  ~column,             ~comparison,   ~measure,
  "all_a",             "house_main",  "share_residual",
  "all_noise",         "house_main",  "noise_part",
  "all_adjusted",      "house_main",  "share_adjusted",
  "facts_a",           "house_facts", "share_residual",
  "facts_noise",       "house_facts", "noise_part",
  "facts_adjusted",    "house_facts", "share_adjusted"
)
# One table per arm, in the backup (decisions 34.3 (c); Max, 2026-12-09,
# ToDos/exhibits_plan_261209.md, Q4 (a)); the heat pump's row holds only the
# shares without a model, as the tastes are against it
for (arm_code in ARMS) {
  cells <- tibble()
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
  # The rows of explained that the table shows, for the sentence on the
  # intervals. The share without a model is that of the variance of the expert
  # effects, each expert's probability of naming the option over the houses,
  # from the regression of the answers on the characteristics with expert and
  # house effects, on the scale of probabilities, where the models' share
  # explained is on that of log-odds (the table of the parts without a model, 05)
  shown_rows <- explained %>%
    filter(arm == arm_code, comparison %in% explained_columns$comparison,
           measure %in% explained_columns$measure, technology_2 == REFERENCE_OPTION)
  id <- paste0("tab_explained_", arm_code)
  table_custom(
    cells, file.path(EXHIBITS_DIR, exhibit_path(id, "table")),
    notes = latex_text(paste(
      note_start(sample, "Models 1 and 2", arm_code), "In percent; noise share:",
      "what random characteristics would explain.",
      share_interval_text(shown_rows), RATIO_INTERVAL_SENTENCE,
      "Without a model: Fieller's interval.", ARMS_NOT_RANDOM_SENTENCE
    )),
    col_names = c("", rep(c("Unadjusted share explained", "Noise share",
                            "Noise-adjusted share explained"), 2),
                  "All", "Profession") %>%
      multiline_header(width = 10),
    header = c(" " = 1, "All characteristics" = 3,
               "All but prices and expectations" = 3, "Without a model" = 2)
  )
  exhibits <- bind_rows(exhibits, exhibit_row(
    "characteristics", id, "table",
    paste0("How much of the experts' differences do their characteristics predict? ",
           ARM_LABELS[[arm_code]]),
    "appendix"
  ))
}

# The figure of the noise-adjusted share explained, in the main part (Max,
# 2026-12-09, 2.3 of the plan): per option, all characteristics against Model 1,
# with the interval the tables show; a row marked c or d as a hollow point, an
# unbounded interval as a dashed line across the panel, as in
# fig_explained_blocks. Since 2026-12-10 all characteristics only, the arms in
# one panel in their two colours, as the figures of the effects, and the axis in
# words (Max, after his look at the deck of the run on 5,000 draws: "The facts"
# says nothing, and fig_explained_blocks splits all characteristics into their
# parts; "nobody knows what is meant by (a)"). Until then a panel per arm with
# two series, the facts and all characteristics, the axis "(a) less noise".
figure_rows <- tibble()
for (arm_code in ARMS) {
  for (option in technologies[[arm_code]]) {
    row <- explained_row(arm_code, "house_main", "share_adjusted", option,
                         REFERENCE_OPTION)
    if (nrow(row) != 1) {
      stop("No noise-adjusted share explained of ", option, " in arm ", arm_code)
    }
    figure_rows <- bind_rows(figure_rows, tibble(
      arm = arm_code,
      option = option,
      estimate = 100 * row$estimate,
      ci_low = 100 * row$ci_low,
      ci_high = 100 * row$ci_high,
      marked = isTRUE(row$low_coverage) || isTRUE(row$one_sided)
    ))
  }
}
option_levels <- rev(label_of(all_technologies, OUTCOME_LABELS, "outcome"))
figure_rows <- figure_rows %>%
  mutate(option_label = factor(label_of(option, OUTCOME_LABELS, "outcome"),
                               levels = option_levels),
         arm_label = factor(label_of(arm, ARM_LABELS, "arm"), levels = arm_levels),
         interval = if_else(is.finite(ci_low) & is.finite(ci_high), "bounded",
                            "unbounded"),
         fill_key = if_else(marked, "none", as.character(arm_label)))
# An unbounded interval, from -Inf to Inf, runs dashed across the whole panel
plot <- ggplot(figure_rows, aes(x = estimate, y = option_label)) +
  geom_vline(xintercept = 0, colour = COLOUR_INK, linewidth = 0.3) +
  geom_linerange(aes(xmin = ci_low, xmax = ci_high, colour = arm_label,
                     group = arm_label, linetype = interval),
                 position = beside, linewidth = 0.45) +
  geom_point(aes(shape = arm_label, fill = fill_key, group = arm_label),
             position = beside, colour = COLOUR_INK, size = 1.4, stroke = 0.3) +
  scale_colour_manual(values = ARM_COLOURS[arm_levels], limits = arm_levels) +
  scale_shape_manual(values = c(21, 24), limits = arm_levels) +
  scale_fill_manual(values = c(ARM_COLOURS[arm_levels], none = "white"), guide = "none") +
  scale_linetype_manual(values = c(bounded = "solid", unbounded = "22"), guide = "none") +
  # override.aes: the symbols of the legend filled in the arm's colour
  guides(shape = guide_legend(override.aes = list(fill = unname(ARM_COLOURS[arm_levels])))) +
  # The measure's name in section 4 of the paper, since 2026-12-28 (Max, as in
  # the tables); until then "Expert variance explained by the characteristics,
  # net of noise (%)"
  labs(x = "Noise-adjusted share explained (%)",
       y = NULL, colour = NULL, shape = NULL) +
  theme(panel.grid.major.y = element_blank(),
        axis.text = element_text(size = figure_font_size - 2),
        legend.key.size = unit(8, "pt"))
id <- "fig_explained"
save_figure(plot, file.path(EXHIBITS_DIR, exhibit_path(id, "figure")), size = "full")
shown_rows <- explained %>%
  filter(comparison == "house_main", measure == "share_adjusted",
         technology_2 == REFERENCE_OPTION)
exhibits <- bind_rows(exhibits, exhibit_row(
  "characteristics", id, "figure",
  "How much of the experts' differences do their characteristics predict?", "main",
  note = paste(
    note_start(sample, "Models 1 and 2"), "Per option against the heat pump: the",
    "share of Model 1's taste variance that Model 2's characteristics explain, net",
    "of what random characteristics would explain.",
    share_interval_text(shown_rows, "figure"), ARMS_NOT_RANDOM_SENTENCE
  )
))
# The shares of the text, by the start of their names: the noise-adjusted share
# with all characteristics and without the prices and expectations, and, for all
# characteristics, the two shares behind it in the paper's words, the unadjusted
# share explained and the noise share (section 5.3 of the paper, 2026-12-28)
share_macros <- tribble(
  ~name,                    ~comparison,   ~measure,
  "explainedAdjustedAll",   "house_main",  "share_adjusted",
  "explainedAdjustedFacts", "house_facts", "share_adjusted",
  "explainedUnadjustedAll", "house_main",  "share_residual",
  "explainedNoiseShareAll", "house_main",  "noise_part"
)
for (arm_code in ARMS) {
  for (option in technologies[[arm_code]]) {
    for (k in seq_len(nrow(share_macros))) {
      # The interval without its marks; beside it the coverage of the chosen
      # interval in the check, among the bounded estimates ("--" where the
      # interval is unbounded or no simulated estimate was bounded), and its
      # marks as letters, "none" where it has none, so that the text never
      # quotes a marked interval without saying so (17.4 (b), 17.5 (b))
      row <- explained_row(arm_code, share_macros$comparison[k], share_macros$measure[k],
                           option, REFERENCE_OPTION)
      name <- paste0(share_macros$name[k], OUTCOME_MACRO_NAMES[[option]],
                     str_to_title(arm_code))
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
# The largest noise-adjusted share over the options and both arms, and the
# largest upper bound of their intervals, so that a sentence on "at most" stays
# right when a run changes which option has it (section 5.3; quoting the upper
# bound is Max's idea of 2026-12-28); "unbounded" where any of these intervals
# is. The largest of several upper bounds is no 95% bound on the largest share,
# and it can be another option's than the largest estimate: so beside each, whose
# it is (LargestOf, LargestUpperOf) and the marks of that interval
largest <- shown_rows[which.max(shown_rows$estimate), ]
largest_upper <- shown_rows[which.max(shown_rows$ci_high), ]
numbers["explainedAdjustedAllLargest"] <- fmt_pct(largest$estimate)
numbers["explainedAdjustedAllLargestOf"] <- paste0(
  OUTCOME_LABELS[[largest$technology_1]], ", ", ARM_LABELS[[largest$arm]])
numbers["explainedAdjustedAllLargestUpper"] <- "unbounded"
if (is.finite(largest_upper$ci_high)) {
  numbers["explainedAdjustedAllLargestUpper"] <- fmt_pct(largest_upper$ci_high)
}
numbers["explainedAdjustedAllLargestUpperOf"] <- paste0(
  OUTCOME_LABELS[[largest_upper$technology_1]], ", ", ARM_LABELS[[largest_upper$arm]])
marks <- row_marks(largest_upper, as_letters = TRUE)
numbers["explainedAdjustedAllLargestUpperMarks"] <- if_else(marks == "", "none", marks)
# The median odds ratio of two experts with the same characteristics, to set
# beside that of any two experts in section 5.2, spreadMor<Option><Arm> of 08,
# with two decimals as there (section 5.3; asked for by Max, 2026-12-28). Its
# interval is the percentile interval, as that of 08; its coverage is not checked,
# so it has no marks: those of the noise-adjusted share, on which it rests, are in
# explainedAdjustedAll<Option><Arm>Marks. Whether the characteristics lower the
# ratio is for that share's interval, not for a comparison of the two ratios'
# intervals. Where that share is negative, this ratio exceeds that of any two
# experts and the text does not quote it.
for (arm_code in ARMS) {
  for (option in technologies[[arm_code]]) {
    row <- explained_row(arm_code, "house_main", "mor_same", option, REFERENCE_OPTION)
    if (nrow(row) != 1) {
      stop("No median odds ratio at the same characteristics of ", option, " in arm ",
           arm_code)
    }
    name <- paste0("explainedMorSame", OUTCOME_MACRO_NAMES[[option]],
                   str_to_title(arm_code))
    numbers[name] <- fmt_num(row$estimate, 2)
    numbers[paste0(name, "Interval")] <- interval_text(row$ci_low, row$ci_high, 2)
  }
}

# How a blank is treated (Max, 2026-12-24; README, "Changes to the protocol"):
# the noise-adjusted share explained, all characteristics, under Model 2's
# treatment (the group's mean or share, no dummy) and under the two robustness
# checks of 06 ((e) of section 2): with a dummy for each blank price and each
# blank expected change, which is how these blanks were coded until then, and
# on the experts without a blank, where nothing is filled. With a mean or a
# share, an expert who left a question blank is at the group's mean of its
# terms and adds nothing to what they explain, so the share errs low (with
# blanks unrelated to the tastes by about the share of blanks, as the report's
# example of the fill shows on made-up numbers; not measured on the data, as it
# depends on the missing answers); a dummy adds what those who left a blank have in common,
# which is no answer of theirs; the complete cases are another, smaller set of
# experts. One table, a panel per group, in the appendix. A comparison that
# could not be computed shows "--", and section 19b of the check file says why.
# A comparison of fits with fewer experts per parameter than
# MIN_EXPERTS_PER_PARAMETER (config.R; `shown` of (e), section 2) keeps its
# number of experts and is empty below it: the bar lies below Model 2's own
# experts per parameter on all experts, so it asks no more of a robustness fit
# than of Model 2, and a column on far fewer experts per coefficient would read
# as a result all the same. The note gives the bar, the numbers of the text are
# "--", and section 19b of the check file prints the comparison with a flag.
# The experts per parameter print with two decimals, so that a fit near the bar
# does not print on its other side.
# The robustness rows take Model 2's interval method and have no coverage check
# of their own, so they carry no mark c.
if (nrow(robustness_explained) > 0) {
  robustness_explained <- robustness_explained %>%
    mutate(low_coverage = FALSE,
           one_sided = measure %in% SHARE_MEASURES & is.finite(ci_low) &
             one_sided %in% TRUE)
}
robustness_macros <- c(house_main_dummies = "Dummies", complete_cases = "Complete")
numbers["robustnessMinExpertsPerParameter"] <- as.character(MIN_EXPERTS_PER_PARAMETER)
cells <- tibble()
panels <- c()
# The comparisons below the bar, as "<arm> <comparison>"
not_shown <- character(0)
for (arm_code in ARMS) {
  row_experts <- tibble(
    label = "Experts",
    model_2 = fmt_int(fits[[arm_code]]$main$results$fit$n_experts)
  )
  for (k in seq_len(nrow(ROBUSTNESS_COMPARISONS))) {
    comparison_name <- ROBUSTNESS_COMPARISONS$comparison[k]
    n_experts <- "--"
    per_parameter <- "--"
    if (nrow(robustness_fits) > 0) {
      of_comparison <- robustness_fits %>%
        filter(arm == arm_code, comparison == comparison_name)
      if (nrow(of_comparison) == 1) {
        n_experts <- fmt_int(of_comparison$experts)
        # Of the larger fit, which has the most parameters, so the fewest
        # experts per parameter of the two
        per_parameter <- fmt_num(of_comparison$experts / of_comparison$parameters_larger, 2)
        if (!of_comparison$shown) {
          not_shown <- c(not_shown, paste(arm_code, comparison_name))
        }
      }
    }
    row_experts[[comparison_name]] <- n_experts
    numbers[paste0("robustnessExperts", robustness_macros[[comparison_name]],
                   str_to_title(arm_code))] <- n_experts
    # For the text, where the fits are on a subsample of the experts
    if (!ROBUSTNESS_COMPARISONS$same_sample[k]) {
      numbers[paste0("robustnessPerParameter", robustness_macros[[comparison_name]],
                     str_to_title(arm_code))] <- per_parameter
    }
  }
  cells <- bind_rows(cells, row_experts)
  for (option in technologies[[arm_code]]) {
    values <- explained_cells(arm_code, "house_main", "share_adjusted", option,
                              REFERENCE_OPTION)
    row_estimate <- tibble(label = latex_text(OUTCOME_LABELS[[option]]),
                           model_2 = values[1])
    row_interval <- tibble(label = "", model_2 = values[2])
    for (k in seq_len(nrow(ROBUSTNESS_COMPARISONS))) {
      comparison_name <- ROBUSTNESS_COMPARISONS$comparison[k]
      row <- explained_row(arm_code, comparison_name, "share_adjusted", option,
                           REFERENCE_OPTION, rows = robustness_explained)
      # "--" where the comparison could not be computed; the number of the text
      # has the interval without its mark, which the table shows
      values <- c("--", "")
      interval <- "--"
      if (nrow(row) == 1) {
        interval <- interval_text(100 * row$ci_low, 100 * row$ci_high, 1)
        values <- c(fmt_pct(row$estimate), paste0(interval, row_marks(row)))
      }
      value_of_text <- values[1]
      # Below the bar: empty in the table, "--" in the text
      if (paste(arm_code, comparison_name) %in% not_shown) {
        values <- c("", "")
        value_of_text <- "--"
        interval <- "--"
      }
      row_estimate[[comparison_name]] <- values[1]
      row_interval[[comparison_name]] <- values[2]
      name <- paste0("explainedAdjusted", robustness_macros[[comparison_name]],
                     OUTCOME_MACRO_NAMES[[option]], str_to_title(arm_code))
      numbers[name] <- value_of_text
      numbers[paste0(name, "Interval")] <- interval
    }
    cells <- bind_rows(cells, row_estimate, row_interval)
  }
  panels[latex_text(ARM_LABELS[[arm_code]])] <- 1 + 2 * length(technologies[[arm_code]])
}
shown_rows <- explained %>%
  filter(comparison == "house_main", measure == "share_adjusted",
         technology_2 == REFERENCE_OPTION)
if (nrow(robustness_explained) > 0) {
  shown_rows <- bind_rows(shown_rows, robustness_explained %>%
                            filter(measure == "share_adjusted",
                                   technology_2 == REFERENCE_OPTION,
                                   !paste(arm, comparison) %in% not_shown))
}
# The headers say how each column treats a blank; the note says who the last
# column leaves out (the rule of 2026-12-21). Short, so that it stays within
# NOTE_MAX_WORDS with the marks c and d and the last sentence on, which
# tests/test_explained_branches.R counts (r-reviewer, 2026-12-24)
notes_text <- paste(
  note_start(sample), "Noise-adjusted share explained, in percent. Last column:",
  "Models 1 and 2 both without the experts with a blank answer.",
  share_interval_text(shown_rows), RATIO_INTERVAL_SENTENCE
)
if (length(not_shown) > 0) {
  notes_text <- paste0(notes_text, " Empty column: fewer than ",
                       MIN_EXPERTS_PER_PARAMETER, " experts per parameter.")
}
if (length(robustness_problems) > 0) {
  notes_text <- paste(notes_text, "--: not estimated.")
}
id <- "tab_blank_robustness"
table_custom(
  cells, file.path(EXHIBITS_DIR, exhibit_path(id, "table")),
  notes = latex_text(notes_text),
  col_names = c("", "Model 2: the group's mean or share",
                ROBUSTNESS_COMPARISONS$label) %>%
    multiline_header(width = 22),
  panels = panels
)
exhibits <- bind_rows(exhibits, exhibit_row(
  "characteristics", id, "table",
  "How much the characteristics explain under other treatments of a blank answer",
  "appendix"
))

# 7. Which blocks carry the prediction -----------------------------------------
# Two figures of the same parts, each on one axis for every option: the five
# blocks (fig_explained_blocks), and within the three blocks that hold more than
# one characteristic each characteristic's part (fig_explained_characteristics,
# Max, 2026-12-28, for section 5.3 of the paper: "what explains the taste
# deviations also within the blocks"). A characteristic's part is of the whole
# predicted variance, not of its block's, so the parts of a block add up to the
# block's part in the first figure; a share of the block's own part would divide
# by a number near 0 for some blocks. The profession and the heating degree days
# are one characteristic each, whose part is their block's.
# No recommendation stays out of both figures (Max, 2026-12-28: "Just exclude
# the no recommendation from the figure. It can be in the table in the
# appendix"), as its wide intervals can set the axis of every option; so does
# an option of an arm whose parts all have unbounded intervals. The columns of
# both stay in the tables of the parts by characteristic, whose parts add up to
# those of the blocks (15.5 (b) said "its row"; the table has the options as
# columns). The block "Prices" shows as "Prices and expectations" (Max,
# 2026-12-06, decisions of 3 December, 15.5 (b); figure_parts() and
# BLOCK_LABELS). Where no option of either arm has a
# bounded part, as on the synthetic data, whose characteristics predict
# nothing, there is no figure: it is not registered, and register_exhibits()
# deletes the file of an earlier run (Claude's reading of 15.5 (b), agreed by
# Max on 2026-12-06, 17.7).
screen_labels <- c("FALSE" = "Every coefficient",
                   "TRUE" = "Without the barely identified coefficients")
# The arms where the screen sets a coefficient to 0: only these show the series
# without the barely identified coefficients (figure_parts(); Claude's proposal
# of 2026-12-28, open)
arms_screened <- c()
for (arm_code in ARMS) {
  if (length(screened[[paste(arm_code, "house_main")]]) > 0) {
    arms_screened <- c(arms_screened, arm_code)
  }
}
# In full (the reading guide, the report): the variance of the shift that the
# characteristics of Model 2 predict for each expert's taste (the predicted
# taste deviation of the paper), split into parts: the covariance of a block or
# a characteristic with the whole shift, less its noise, over the shift's
# variance, so that the parts add to 100% and do not depend on the order; a part
# says which characteristics carry the prediction, not how much of the experts'
# differences each explains. Without the barely identified coefficients: those
# of a 0/1 term whose jackknife standard error is above SCREEN_SE or whose
# estimate is above SCREEN_ESTIMATE in absolute value set to 0 (review of the
# measures, 4.7); those of a continuous term stay. The intervals: percentiles
# over joint Krinsky-Robb draws of both models from the jackknife; unbounded
# where the variance of the predicted shift does not lie more than 1.96 standard
# errors of its draws above 0.
#' The note of a figure of the parts
#'
#' @param figure the list of figure_parts()
#' @param text   what the parts are, in words
parts_note <- function(figure, text) {
  shown_technologies <- all_technologies[all_technologies %in% figure$shown$technology]
  screen_sentence <- ""
  if (any(figure$shown$screened)) {
    screen_sentence <- "Hollow: without the barely identified coefficients."
  }
  # str_squish(): one space between the words where a sentence is empty
  str_squish(paste(
    note_start(sample, "Model 2"), text,
    "95% intervals (percentiles); dashed: unbounded.", figure$sentence, screen_sentence,
    same_carrier_sentence(shown_technologies), short_columns_note(shown_technologies)
  ))
}
figure <- figure_parts(parts, "block", arms_screened)
if (nrow(figure$shown) == 0) {
  message("fig_explained_blocks and fig_explained_characteristics are not drawn: ",
          "in both arms, every interval of the parts of every option but no ",
          "recommendation is unbounded")
} else {
  drawn <- parts_figure(figure$shown, BLOCK_LABELS[BLOCK_ORDER])
  block_parts <- drawn$rows
  id <- "fig_explained_blocks"
  save_figure(drawn$plot, file.path(EXHIBITS_DIR, exhibit_path(id, "figure")),
              size = "full")
  exhibits <- bind_rows(exhibits, exhibit_row(
    "characteristics", id, "figure",
    "Which characteristics carry the prediction of Model 2?", "main",
    # Of what the shares are is in the title of the axis, so that the note has
    # room for what the block of the prices holds
    note = parts_note(figure, paste("Shares net of noise.", PRICES_BLOCK_SENTENCE))
  ))

  # The characteristics of the blocks that hold more than one, in the order of
  # the blocks and of CHARACTERISTIC_LABELS
  characteristics_shown <- c()
  for (block_name in BLOCK_ORDER) {
    of_block <- names(CHARACTERISTIC_LABELS)[
      CHARACTERISTIC_BLOCKS[names(CHARACTERISTIC_LABELS)] == block_name]
    if (length(of_block) > 1) {
      characteristics_shown <- c(characteristics_shown, of_block)
    }
  }
  figure <- figure_parts(parts, "characteristic", arms_screened)
  figure$shown <- figure$shown %>%
    filter(name %in% characteristics_shown)
  drawn <- parts_figure(figure$shown,
                        CHARACTERISTIC_LABELS_SHORT[characteristics_shown],
                        BLOCK_LABELS[CHARACTERISTIC_BLOCKS[characteristics_shown]])
  characteristic_parts <- drawn$rows
  id <- "fig_explained_characteristics"
  save_figure(drawn$plot, file.path(EXHIBITS_DIR, exhibit_path(id, "figure")),
              size = "tall")
  exhibits <- bind_rows(exhibits, exhibit_row(
    "characteristics", id, "figure",
    "Which characteristics carry the prediction within the blocks?", "main",
    note = parts_note(figure, paste(
      "Shares of the predicted taste deviations' variance, net of noise, summing to",
      "the blocks'."
    ))
  ))
}

# The numbers of the text: each block's and each characteristic's part, with its
# interval (the intervals and the characteristics since 2026-12-28, for section
# 5.3 of the paper). The names, letters only, as LaTeX asks of a macro:
# blockPart<Block><Option><Arm> and
# characteristicPart<Characteristic><Option><Arm>, with "Interval" at the end
for (arm_code in ARMS) {
  parts_of_arm <- parts %>%
    filter(arm == arm_code, comparison == "house_main", !screened)
  for (k in seq_len(nrow(parts_of_arm))) {
    part <- parts_of_arm[k, ]
    # gsub("[^A-Za-z]", ""): drops every character that is not a letter;
    # str_to_title(): "years_since_training" as YearsSinceTraining
    part_name <- part$name
    if (part$kind == "characteristic") {
      part_name <- str_to_title(gsub("_", " ", part_name, fixed = TRUE))
    }
    name <- paste0(part$kind, "Part", gsub("[^A-Za-z]", "", part_name),
                   OUTCOME_MACRO_NAMES[[part$technology]], str_to_title(arm_code))
    numbers[name] <- fmt_pct(part$estimate)
    numbers[paste0(name, "Interval")] <- interval_text(100 * part$ci_low,
                                                       100 * part$ci_high, 1)
  }
}

# 8. The tests of the characteristics ------------------------------------------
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
  # In full (the reading guide, the report): the Wald test against chi-squared
  # with df degrees of freedom; the families of the protocol (README, "How
  # models are compared"): the characteristics; the stated prices and the
  # expected changes; the attributes of the house, in tab_house_tests. Having
  # heard of the carbon price, a test of the first family in December, is in
  # no model of the paper; the heating degree days are a control, without a
  # test. b: the differences across the direction left out stay in the test,
  # and the sandwich's test keeps every coefficient. In the smaller arm the
  # tests of characteristics with a rare level reject too often at their
  # nominal level (review of the measures, 6.6).
  notes = latex_text(paste(
    note_start(sample, "Model 2"), "Wald test that all coefficients of a",
    "characteristic are 0; prices and expectations as two blocks. Jackknife",
    "variance, the sandwich as a check; p after Holm within each panel, the",
    "protocol's families. b: one expert alone fills a cell, and df leaves out",
    "that direction."
  )),
  col_names = c("", rep(c("df", "W", "p", "p, sandwich"), length(ARMS))),
  header = c(" " = 1, arm_header),
  panels = panels
)
exhibits <- bind_rows(exhibits, exhibit_row(
  "characteristics", id, "table",
  "Do the characteristics predict the tastes? The protocol's tests", "appendix"
))

# 9. The parts of each characteristic ------------------------------------------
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
      note_start(sample, "Model 2", arm_code), "Each characteristic's part of the",
      "predicted shift's variance, net of noise. Lower panel:", n_screened,
      "barely identified coefficients set to 0.",
      interval_sentence, RATIO_INTERVAL_SENTENCE,
      same_carrier_sentence(technologies[[arm_code]]),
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

# 10. Every pair of options -----------------------------------------------------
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
  # In full: the taste for the first option against the second does not
  # depend on which option is the reference; (b'), "Within Model 2" since
  # 2026-12-10, is the variance of the shift that Model 2's characteristics
  # predict for the pair, less its noise, over itself plus the variance of the
  # tastes that Model 2 leaves, both from Model 2. The columns in words since
  # 2026-12-10 (Max: "nobody knows what is meant by (a)"), until then "(a)", "(a)
  # less noise" and "(b')"
  notes = latex_text(paste(
    note_start(sample, "Models 1 and 2"), "Within Model 2: predicted shift's",
    "variance net of noise over it plus residual variance.",
    share_interval_text(shown_rows, others = "Within Model 2"), RATIO_INTERVAL_SENTENCE,
    ARMS_NOT_RANDOM_SENTENCE
  )),
  col_names = c("", rep(c("Unadjusted share explained",
                          "Noise-adjusted share explained", "Within Model 2"),
                        length(ARMS))) %>%
    multiline_header(width = 10),
  header = c(" " = 1, arm_header)
)
exhibits <- bind_rows(exhibits, exhibit_row(
  "characteristics", id, "table",
  "How much of the experts' differences between any two options do the characteristics predict?",
  "appendix"
))

# 11. The coefficients of Model 2 ----------------------------------------------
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
  "Standard errors in parentheses: jackknife, then sandwich.", MARKS_NOTE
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
    # In full: the stated prices and the expected changes, with one
    # coefficient for all options, are in tab_main_prices; the continuous
    # characteristics are centred at their means over the sample, so the
    # constant is that of an energy adviser at the means, with a gas, oil or
    # another heating at home (a heating not stated is a blank since
    # 2026-12-24), private households the main customers, and the base level
    # of every other characteristic
    notes = latex_text(paste(
      note_start(sample, "Model 2", arm_code), "Per option against the heat pump,",
      "in log-odds. Constant: an energy adviser at the means and base levels.",
      coefficient_note, short_columns_note(technologies[[arm_code]])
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
  # In full: the log of the price the expert states for the energy carrier of
  # each option, 0 at its mean and for no recommendation; the expected change
  # of that carrier's price against "about the same". A price not stated takes
  # the group's mean of the log price and no answer on the expected change the
  # group's share of each change, without a dummy (Max, 2026-12-24; until then
  # a dummy per carrier for each). District heating is an option in one arm
  # only.
  notes = latex_text(paste(
    note_start(sample, "Model 2"), "One coefficient for all options: the log",
    "stated price, 0 at its mean; the expected change against \"about the",
    "same\". Blanks: the group's mean or share.", coefficient_note
  )),
  col_names = c("", multiline_header(ARM_LABELS[ARMS], width = 22))
)
exhibits <- bind_rows(exhibits, exhibit_row(
  "characteristics", id, "table",
  "The coefficients of the prices and the expected price changes in Model 2",
  "appendix"
))

# 12. The term for a house built in 2000 at 70 kWh/m² ---------------------------
test_rows <- c(fw = ARM_LABELS[["fw"]], nofw = ARM_LABELS[["nofw"]],
               pooled = "Both groups, pooled")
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
  # In full: LR is twice the difference of the two log-likelihoods, against
  # the weighted sum of chi-squared(1) whose weights come from the
  # cluster-robust sandwich (Kent 1982); the critical value at 5% and the
  # robust p from 1,000,000 draws; the classical p against chi-squared(df);
  # valid: both fits are maxima (scaled gradient, condition number, the larger
  # fit at least as high). The term was adopted by the pooled test of 30
  # November 2026 on the sample of then (README, "How models are compared").
  notes = latex_text(paste(
    note_start(sample, "Model 2 with and without year × demand"), "Robust",
    "likelihood-ratio test (Kent 1982); pooled: both groups' LR against both groups'",
    "weights. Noise: the SD of LR over 12 sets of fresh draws. Valid: both fits",
    "are maxima. Adopted by the test of 30 November on that sample; this one",
    "decides nothing."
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
    note_start(sample), "Without: Models 1 and 2 without year × demand. SD and",
    "median odds ratio: Model 1; share explained: Model 2 against 1.",
    share_interval_text(shown_rows, others = "SD and median odds ratio"),
    RATIO_INTERVAL_SENTENCE
  )),
  col_names = c("", rep(c("With", "Without"), 3)),
  header = c(" " = 1, "SD of the taste" = 2, "Median odds ratio" = 2,
             "Noise-adjusted share explained, all characteristics" = 2),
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

# 13. The effects of the characteristics over the experts ----------------------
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
# b in the tables and in the figures: the change moves a coefficient that one
# expert alone holds up (the only expert with a value who ever chose an
# option, or the heat pump), so the jackknife over experts has no standard
# error for it (--); a figure draws it as a hollow point without an interval
ALONE_EFFECTS_NOTE <- "b: one expert alone in a cell, so no standard error."
ALONE_FIGURE_NOTE <- "Hollow: no interval (b)."
# What the effects of the characteristics are (Max, 2026-12-05, decisions of 3
# December, 14.16.3): the characteristics vary only between experts, each
# number compares experts who differ in it, all else held fixed, and is not
# an effect of the characteristic; the stated prices and the expected changes
# were asked after the vignettes. In its short form since 2026-12-09 (Max, Q3
# (a), table 3.4 of the plan)
ASSOCIATION_SENTENCE <- paste(
  "Associations, not effects: characteristics vary only between experts, most",
  "asked after the vignettes."
)
# The effects are over the experts of the arm, each at the reference vignette
# with their own characteristics, the change in the probability of naming each
# option averaged over the experts and over the random constants; the standard
# errors and intervals over the Krinsky-Robb draws of the jackknife's
# covariance matrix. The probability at the reference vignette in the first
# row of each panel of the figures is that of the experts as they are (Max,
# 2026-12-09: on every figure of effects); each change starts from its own
# setting, which the notes say.
#' The probabilities at the reference vignette of the arm's experts as they
#' are, for the first row of the figures, in percent
reference_probabilities <- function() {
  baselines <- tibble()
  for (arm_code in ARMS) {
    baseline <- effects[[arm_code]]$baseline %>%
      filter(profile == ALL_EXPERTS)
    baselines <- bind_rows(baselines, tibble(
      arm = arm_code,
      option = baseline$outcome,
      probability = 100 * baseline$probability,
      se = 100 * baseline$se
    ))
  }
  baselines
}

# 14. The profession: held fixed, and as the professions are -------------------
effect_labels <- setNames(EFFECT_LABELS$label, EFFECT_LABELS$effect)
cells <- tibble()
panels <- c()
any_alone <- FALSE
# The figure's points, with the interval of each row: the effects' percentiles,
# and for the professions as they are those of the difference of the draws
profession_points <- tibble()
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
        interval <- c(effect_row$ci_low_kr, effect_row$ci_high_kr)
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
        interval <- quantile(difference_draws, c(0.025, 0.975), names = FALSE)
      }
      row_estimate[[option]] <- fmt_num(100 * estimate, 1)
      row_se[[option]] <- paste0("(", fmt_num(100 * se, 1), ")")
      if (is_alone) {
        row_se[[option]] <- "(--)"
        interval <- c(NA_real_, NA_real_)
      }
      profession_points <- bind_rows(profession_points, tibble(
        arm = arm_code,
        option = option,
        change = label,
        estimate = 100 * estimate,
        ci_low = 100 * interval[1],
        ci_high = 100 * interval[2]
      ))
    }
    cells <- bind_rows(cells, row_estimate, row_se)
  }
  panels[latex_text(ARM_LABELS[[arm_code]])] <- 2 * length(rows)
}
# Every expert once as an energy adviser and once in the other profession; as
# they are: the probability of the experts of the profession less that of the
# energy advisers, each with their own characteristics, so that it also holds
# how the professions differ in every other characteristic
profession_sentence <- paste(
  "Percentage points against an energy adviser: held fixed, every expert as",
  "either; as they are, each profession's own experts."
)
id <- "tab_profession_effects"
notes_text <- paste(
  note_start(sample, "Model 2"), profession_sentence,
  "Standard errors in parentheses."
)
if (any_alone) {
  notes_text <- paste(notes_text, ALONE_EFFECTS_NOTE)
}
table_custom(
  cells, file.path(EXHIBITS_DIR, exhibit_path(id, "table")),
  notes = latex_text(paste(notes_text, ASSOCIATION_SENTENCE,
                           short_columns_note(all_options))),
  col_names = c("", label_of(all_options, OUTCOME_LABELS_SHORT, "outcome")),
  panels = panels
)
exhibits <- bind_rows(exhibits, exhibit_row(
  "characteristics", id, "table",
  "The changes in probability by profession, at the same house", "appendix"
))
# The same as a figure, in the main part (Max, 2026-12-09, 2.3 of the plan),
# with Max's title of the table (14.16.3)
figure_note <- paste(note_start(sample, "Model 2"), profession_sentence,
                     "95% intervals (jackknife).")
if (any_alone) {
  figure_note <- paste(figure_note, ALONE_FIGURE_NOTE)
}
exhibits <- bind_rows(exhibits, effect_figures(
  profession_points, reference_probabilities(), "fig_profession_effects",
  "characteristics", "How the advice differs by profession, at the same house",
  "main", note = paste(figure_note, ASSOCIATION_SENTENCE)
))

# 15. Every characteristic -----------------------------------------------------
# Where each change starts, all else held fixed: the profession from an energy
# adviser; the stated price of an energy carrier from its 25th to its 75th
# percentile over the sample, which moves every option that it prices; the
# expected change of a carrier's price from "about the same" (no change to a
# blank since 2026-12-24, when a blank became the group's mean or share and
# lost its dummy: Max); the other continuous characteristics from their 25th to
# their 75th percentile; the 0/1 characteristics from 0 to 1; a category from
# its base level. An expert whose own answer to the question a change sets is
# blank is left out of that change's average.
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
    note_start(sample, "Model 2", arm_code), "Percentage points, all else held",
    "fixed: prices, continuous ones P25 to P75; others from base. Standard",
    "errors in parentheses."
  )
  if (length(effects[[arm_code]]$alone) > 0) {
    notes_text <- paste(notes_text, ALONE_EFFECTS_NOTE)
  }
  table_custom(
    cells, file.path(EXHIBITS_DIR, exhibit_path(id, "table")),
    notes = latex_text(paste(notes_text, ASSOCIATION_SENTENCE,
                             short_columns_note(options_of_arm))),
    col_names = c("", label_of(options_of_arm, OUTCOME_LABELS_SHORT, "outcome")),
    panels = panels
  )
  exhibits <- bind_rows(exhibits, exhibit_row(
    "characteristics", id, "table",
    paste0("The changes in probability with each characteristic, at the same house. ",
           ARM_LABELS[[arm_code]]),
    "appendix"
  ))
}

# The numbers of the text (Max, 2026-12-29, for section 5.3 of the paper): every
# change of these tables, in percentage points, with its standard error. The
# names, letters only: difference<Change><Option><Arm>, the change as
# effect_changes() names it, and "Se" at the end for the standard error ("--"
# where one expert alone holds a coefficient up, as in the tables). Each is the
# probability after the change less that before it, and keeps its sign: a chimney
# sweep or an HVAC installer less an energy adviser, the 75th less the 25th
# percentile, 1 less 0, a category less its base. "difference", not "effect":
# each number compares experts who differ in the characteristic
for (arm_code in ARMS) {
  table <- effects[[arm_code]]$table %>%
    filter(profile == ALL_EXPERTS, !is.na(ame))
  for (k in seq_len(nrow(table))) {
    # "profession_sweep" as ProfessionSweep, "area_50km" as AreaFiftykm
    change_name <- gsub("50", "fifty", table$effect[k], fixed = TRUE)
    change_name <- gsub("100", "hundred", change_name, fixed = TRUE)
    change_name <- str_to_title(gsub("_", " ", change_name, fixed = TRUE))
    name <- paste0("difference", gsub(" ", "", change_name, fixed = TRUE),
                   OUTCOME_MACRO_NAMES[[table$outcome[k]]], str_to_title(arm_code))
    numbers[name] <- fmt_num(100 * table$ame[k], 1)
    numbers[paste0(name, "Se")] <- fmt_num(100 * table$se[k], 1)
    if (table$effect[k] %in% effects[[arm_code]]$alone) {
      numbers[paste0(name, "Se")] <- "--"
    }
  }
}

# The same as figures, both arms in each, in the main part (Max, 2026-12-09,
# 2.3 of the plan): one per group of blocks, the profession in its own figure
# above; a group with more rows than a figure holds goes on in parts
figure_groups <- list(
  prices = list(blocks = "Prices", title = "prices and expectations",
                starts = paste("prices from P25 to P75, expectations against",
                               "\"about the same\".")),
  person = list(blocks = "Person", title = "the person",
                starts = paste("continuous characteristics from P25 to P75, the",
                               "others from their base.")),
  firm = list(blocks = c("Firm", "Heating degree days"),
              title = "the firm and the degree days",
              starts = paste("continuous characteristics from P25 to P75, the",
                             "others from their base."))
)
for (group_name in names(figure_groups)) {
  group <- figure_groups[[group_name]]
  points <- tibble()
  for (arm_code in ARMS) {
    of_group <- effects[[arm_code]]$of_characteristic %>%
      mutate(block = CHARACTERISTIC_BLOCKS[characteristic]) %>%
      filter(block %in% group$blocks)
    # The rows in the order of BLOCK_ORDER, then of the changes
    of_group <- of_group[order(match(of_group$block, BLOCK_ORDER)), ]
    table <- effects[[arm_code]]$table %>%
      filter(profile == ALL_EXPERTS, effect %in% of_group$effect, !is.na(ame)) %>%
      mutate(order = match(effect, of_group$effect)) %>%
      arrange(order)
    alone <- table$effect %in% effects[[arm_code]]$alone
    points <- bind_rows(points, tibble(
      arm = arm_code,
      option = table$outcome,
      change = label_of(table$effect, effect_labels, "effect"),
      estimate = 100 * table$ame,
      ci_low = if_else(alone, NA_real_, 100 * table$ci_low_kr),
      ci_high = if_else(alone, NA_real_, 100 * table$ci_high_kr)
    ))
  }
  figure_note <- paste(note_start(sample, "Model 2"), "Changes in percentage points,",
                       "all else held fixed, with 95% intervals (jackknife):",
                       group$starts)
  if (anyNA(points$ci_low)) {
    figure_note <- paste(figure_note, ALONE_FIGURE_NOTE)
  }
  exhibits <- bind_rows(exhibits, effect_figures(
    points, reference_probabilities(), paste0("fig_characteristics_", group_name),
    "characteristics",
    paste0("How the advice differs with each characteristic, at the same house: ",
           group$title),
    "main", note = paste(figure_note, ASSOCIATION_SENTENCE)
  ))
}

# 16. The list of exhibits and the numbers --------------------------------------
register_exhibits(exhibits, SCRIPT_NAME)
register_numbers(numbers, SCRIPT_NAME)
message(SCRIPT_NAME, ": done; the measures in ", file.path(RESULTS_DIR, "explained.rds"))
