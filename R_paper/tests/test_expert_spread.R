################################################################################
# test_expert_spread.R — does Model 2's spread of the advice over the experts'
#                        characteristics come out right?
# Inputs : a synthetic run of the paper up to 06_estimate_models.R in both arms:
#          the fits house, main and facts with their jackknife and model.rds;
#          sample.rds and reference_values.rds
# Outputs: the checks and their numbers in the log; no files. Stops at the end
#          if a check failed.
# Checks : expert_spread_measures() (functions/model_measures.R; Max,
#          2026-12-15, ToDos/walkthrough_plan_261214.md, section 11; the shifts
#          as estimated, and the box with the residual taste at its median, since
#          2026-12-23), per arm:
#          - the shares and the box at the estimate against a computation of
#            its own from the experts' answers through code_characteristics()
#            and expand_options(), as 09 builds its effects, not from the
#            contrasts, with a loop over the draws; for Model 2 and for Model 2
#            without the prices and expectations, whose width 09 shows too;
#          - truth 0: with every characteristic's coefficient 0, every expert has
#            the same probabilities, so both widths, at the median and averaged,
#            are 0 and the shares at a residual taste of 0 are those of any one
#            expert;
#          - what the notes say of the box at the median and of the width
#            averaged over the residual taste, that the noise of the estimates
#            is in them and widens them where the characteristics explain
#            little: over simulated estimates drawn from a normal around a truth
#            with the jackknife's covariance matrix, as share_coverage() draws
#            them, the mean width less the true width, at truth 0 and at a
#            planted truth (a profession effect on two options and a large
#            effect of the dummy for expecting a fall). At truth 0 it must be
#            above 0 by three standard errors of the mean in every option, and
#            at the planted truth smaller than at 0 in every option. At the
#            planted truth the box of an option need not be wider than the true
#            one: noise in the utilities pulls high and low probabilities
#            together, so a box that is wide in truth can come out narrower.
#            How many widths do is printed without a verdict; the numbers are
#            printed, for the econometrics report. Until 2026-12-23 the planted
#            truth was asserted to be wider too, which held with the plant of
#            then and does not hold in general (2026-12-24);
#          - an arm of fewer than 10 x MIN_N experts stops the function.
#          Until 2026-12-22 the test also checked the correction of the shifts
#          for the noise of their coefficients, which went on 2026-12-23 (Max).
################################################################################
# Run from the project root, in a session with CLAUDECODE=1, after
# R_paper/06_estimate_models.R in both arms (a few minutes):
#   Rscript R_paper/tests/test_expert_spread.R

source(file.path("R_paper", "setup.R"))
if (!USE_SYNTHETIC_DATA) {
  stop("R_paper/tests/test_expert_spread.R runs on synthetic data only")
}

# 1. Tools, the fits and the experts -------------------------------------------
# The simulated estimates of check 4 per arm and truth. With 50, the mean width
# has a standard error of a seventh of the widths' spread over the estimates.
N_SIMULATED <- 50
#' One line of the log, and whether the check passed
check <- function(label, passed) {
  passed <- isTRUE(passed)
  cat(sprintf("%-88s %s\n", label, if (passed) "PASS" else "FAIL"))
  passed
}
outcomes <- c()

reference_values <- readRDS(file.path(CLEAN_DATA_DIR, "reference_values.rds"))
sample <- readRDS(file.path(CLEAN_DATA_DIR, "sample.rds"))
houses <- design_houses()
# What the function takes of one fit that adds terms to Model 1
load_larger <- function(arm_code, fit_name) {
  house <- load_fit(arm_code, "house", reference_values)
  larger <- load_fit(arm_code, fit_name, reference_values)
  model_larger <- readRDS(file.path(MODELS_DIR, arm_code, fit_name, "model.rds"))
  contrasts <- expert_contrasts(model_larger, house$copy, larger$copy)
  list(results = larger$copy, contrasts = contrasts)
}
# Model 2, which every check takes, and Model 2 without the prices and
# expectations, for the first
fits <- list()
fits_facts <- list()
for (arm_code in ARMS) {
  fits[[arm_code]] <- load_larger(arm_code, "main")
  fits_facts[[arm_code]] <- load_larger(arm_code, "facts")
}
#' The measures of one arm at given values of the coefficients, as a named
#' vector, "<measure>|<option>|<reference>". fit: Model 2 unless another is given
measures_of <- function(arm_code, theta, fit = fits[[arm_code]]) {
  results <- fit$results
  results$coefficients <- theta
  measures <- expert_spread_measures(results, fit$contrasts, houses, "main")$measures
  values <- measures$estimate
  names(values) <- paste(measures$measure, measures$technology_1, measures$technology_2,
                         sep = "|")
  values
}
#' The name of a measure of one option
key <- function(measure, option, arm_code) {
  paste0(measure, "|", option, "|", fits[[arm_code]]$results$reference)
}

# 2. The shares and the box against a computation of its own ---------------------
fits_of_test <- list(main = fits, facts = fits_facts)
for (fit_name in names(fits_of_test)) {
  for (arm_code in ARMS) {
    fit <- fits_of_test[[fit_name]][[arm_code]]
    results <- fit$results
    theta <- results$coefficients
    options_of_arm <- ARM_OPTIONS[[arm_code]]
    # Each expert's utilities of every option at each house, without the random
    # constants, against the heat pump: from the answers, coded as the models code
    # them, a row per expert x house x option
    population <- sample %>%
      filter(arm == arm_code) %>%
      select(resp_uid, all_of(characteristic_sources(arm_code)))
    population <- population[match(fit$contrasts$experts,
                                   population$resp_uid), ]
    # The reference house first, then the 128 houses of the design, every
    # combination of the levels inside it
    combinations <- expand.grid(split(DESIGN_LEVELS$level, DESIGN_LEVELS$attribute),
                                stringsAsFactors = FALSE)
    combinations <- as_tibble(combinations[is_in_design(combinations), ])
    all_houses <- bind_rows(as_tibble(reference_vignette()), combinations)
    n_houses <- nrow(all_houses)
    # cross_join(): every house with every expert, the experts within a house
    states <- all_houses %>%
      mutate(house_number = seq_len(n_houses)) %>%
      cross_join(population)
    rows <- expand_options(code_characteristics(code_attributes(states), reference_values,
                                                arm_code), arm_code)
    rows[["(Intercept)"]] <- 1
    terms <- coefficient_parts(results)$terms
    utility <- numeric(nrow(rows))
    for (k in seq_len(nrow(terms))) {
      applies <- is.na(terms$technology[k]) | rows$alternative == terms$technology[k]
      utility[applies] <- utility[applies] +
        rows[[terms$column[k]]][applies] * theta[[terms$parameter[k]]]
    }
    # array: options x experts x houses, the heat pump's utility taken off
    utility <- array(utility, dim = c(length(options_of_arm), nrow(population), n_houses))
    heat_pump <- match(results$reference, options_of_arm)
    for (option in seq_along(options_of_arm)) {
      if (option != heat_pump) {
        utility[option, , ] <- utility[option, , ] - utility[heat_pump, , ]
      }
    }
    utility[heat_pump, , ] <- 0
    # The tastes of the draws common to all experts, and of each expert's own block,
    # draws x options in the order of options_of_arm, 0 for the heat pump
    L <- matrix(0, nrow(results$random), nrow(results$random))
    for (i in seq_len(nrow(results$random))) {
      for (j in seq_len(i)) {
        parameter <- paste0("chol.", results$random$name[j], ":", results$random$name[i])
        if (parameter %in% names(theta)) {
          L[i, j] <- theta[[parameter]]
        }
      }
    }
    tastes_of <- function(n_draws) {
      z <- matrix(NA_real_, n_draws, nrow(results$random))
      for (k in seq_len(nrow(results$random))) {
        z[, k] <- qnorm(mlogit:::halton(HALTON_PRIMES[k], n_draws, 100))
      }
      tastes <- matrix(0, n_draws, length(options_of_arm))
      tastes[, match(results$random$technology, options_of_arm)] <- z %*% t(L)
      tastes
    }
    common_tastes <- tastes_of(N_DRAWS_EXPERT)
    own_tastes <- tastes_of(nrow(population) * N_DRAWS_EXPERT_POOLED)
    # Each expert's probabilities at the reference house averaged over the common
    # draws, one draw at a time
    reference_utility <- t(utility[, , 1])
    expert_probability <- matrix(0, nrow(population), length(options_of_arm))
    for (r in seq_len(N_DRAWS_EXPERT)) {
      exp_utility <- exp(sweep(reference_utility, 2, common_tastes[r, ], "+"))
      expert_probability <- expert_probability + exp_utility / rowSums(exp_utility)
    }
    expert_probability <- expert_probability / N_DRAWS_EXPERT
    # With every residual taste at 0: at the reference house, each expert's
    # probabilities (the box) and their mean, and over the houses
    expert_median <- exp(reference_utility) / rowSums(exp(reference_utility))
    median_reference <- colMeans(expert_median)
    median_houses <- numeric(length(options_of_arm))
    average_houses <- numeric(length(options_of_arm))
    pooled <- matrix(NA_real_, nrow(own_tastes), length(options_of_arm))
    for (expert in seq_len(nrow(population))) {
      own <- (expert - 1) * N_DRAWS_EXPERT_POOLED + seq_len(N_DRAWS_EXPERT_POOLED)
      house_utility <- t(utility[, expert, -1])
      exp_house <- exp(house_utility)
      median_houses <- median_houses + colMeans(exp_house / rowSums(exp_house)) / nrow(population)
      for (r in own) {
        exp_draw <- exp(sweep(house_utility, 2, own_tastes[r, ], "+"))
        average_houses <- average_houses +
          colMeans(exp_draw / rowSums(exp_draw)) / length(own) / nrow(population)
        exp_pooled <- exp(reference_utility[expert, ] + own_tastes[r, ])
        pooled[r, ] <- exp_pooled / sum(exp_pooled)
      }
    }
    values <- measures_of(arm_code, theta, fit = fit)
    largest_gap <- 0
    for (option in options_of_arm) {
      k <- match(option, options_of_arm)
      median_percentiles <- quantile(expert_median[, k], c(0.10, 0.25, 0.50, 0.75, 0.90),
                                     names = FALSE)
      percentiles <- quantile(expert_probability[, k], c(0.10, 0.25, 0.50, 0.75, 0.90),
                              names = FALSE)
      pooled_percentiles <- quantile(pooled[, k], c(0.10, 0.50, 0.90), names = FALSE)
      by_hand <- c(
        share_median = median_houses[k], share_average = average_houses[k],
        share_difference = median_houses[k] - average_houses[k],
        share_median_reference = median_reference[k],
        share_average_reference = mean(expert_probability[, k]),
        share_difference_reference = median_reference[k] - mean(expert_probability[, k]),
        median_p10_reference = median_percentiles[1],
        median_p25_reference = median_percentiles[2],
        median_p50_reference = median_percentiles[3],
        median_p75_reference = median_percentiles[4],
        median_p90_reference = median_percentiles[5],
        median_range_reference = 100 * (median_percentiles[5] - median_percentiles[1]),
        prob_p10_reference = percentiles[1], prob_p25_reference = percentiles[2],
        prob_p50_reference = percentiles[3], prob_p75_reference = percentiles[4],
        prob_p90_reference = percentiles[5],
        prob_range_reference = 100 * (percentiles[5] - percentiles[1]),
        pooled_p50_reference = pooled_percentiles[2],
        pooled_range_reference = 100 * (pooled_percentiles[3] - pooled_percentiles[1]),
        pooled_average_reference = mean(pooled[, k])
      )
      by_function <- values[key(names(by_hand), option, arm_code)]
      largest_gap <- max(largest_gap, abs(by_hand - by_function))
    }
    outcomes <- c(outcomes, check(
      paste0("(2) ", arm_code, ", ", fit_name, ": the shares and the box, by hand"),
      length(values) == 25 * length(options_of_arm) && !anyNA(values) &&
        largest_gap < 1e-8
    ))
    cat(sprintf("    largest difference %.2e; %d experts, %d options\n", largest_gap,
                nrow(population), length(options_of_arm)))
  }
}

# 3. Truth 0 ----------------------------------------------------------------------
#' A truth of one arm. kind "zero": every coefficient of a characteristic 0;
#' "planted": with a profession effect on two options and a large effect of
#' the dummy for expecting a fall, a 0/1 term with one coefficient for all
#' options. Until 2026-12-24 the large effect sat on the 0/1 term with the
#' largest standard error, in both arms the dummy for a blank expected change
#' of the pellet price, which left Model 2 that day (Max).
truth_of <- function(arm_code, kind) {
  results <- fits[[arm_code]]$results
  added <- fits[[arm_code]]$contrasts$added
  truth <- results$coefficients
  truth[added] <- 0
  if (kind == "planted") {
    stopifnot("expects_fall" %in% added)
    truth["is_hvac:Hybridheizung"] <- 1
    truth["is_sweep:Pelletheizung"] <- -1
    truth["expects_fall"] <- 2
  }
  truth
}
for (arm_code in ARMS) {
  options_of_arm <- ARM_OPTIONS[[arm_code]]
  values <- measures_of(arm_code, truth_of(arm_code, "zero"))
  widths <- values[c(key("median_range_reference", options_of_arm, arm_code),
                     key("prob_range_reference", options_of_arm, arm_code))]
  # With no shift, each expert's probability at the median, and averaged over
  # the common draws, is the same, so the 10th percentile is that probability,
  # and so is the mean of each
  same <- c(values[key("median_p10_reference", options_of_arm, arm_code)] -
              values[key("share_median_reference", options_of_arm, arm_code)],
            values[key("prob_p10_reference", options_of_arm, arm_code)] -
              values[key("share_average_reference", options_of_arm, arm_code)])
  outcomes <- c(outcomes, check(
    paste0("(3) ", arm_code, ", truth 0: every width is 0, every expert the same"),
    length(widths) == 2 * length(options_of_arm) && !anyNA(c(widths, same)) &&
      max(abs(widths)) < 1e-10 && max(abs(same)) < 1e-12
  ))
}

# 4. The box over simulated estimates around a truth ----------------------------------
# Per arm and truth, the mean width over the simulated estimates less the true
# width, per option, for the box at the median and for the width averaged over
# the residual taste, as the table's note says of both that the noise widens
# them (r-reviewer, 2026-12-23). A width cannot fall below 0, so at the truth 0
# the check asks for a margin of three standard errors, not only a gap above 0
# (r-reviewer, 2026-12-23). At the planted truth the widths that are not wider
# than the truth are counted and printed, without a verdict (header).
gaps_of <- list()
for (arm_code in ARMS) {
  for (kind in c("zero", "planted")) {
    truth <- truth_of(arm_code, kind)
    options_of_arm <- ARM_OPTIONS[[arm_code]]
    width_keys <- c(key("median_range_reference", options_of_arm, arm_code),
                    key("prob_range_reference", options_of_arm, arm_code))
    true_widths <- measures_of(arm_code, truth)[width_keys]
    # The seed right before the draws (project profile)
    set.seed(20261223)
    estimates <- MASS::mvrnorm(N_SIMULATED, mu = truth,
                               Sigma = fits[[arm_code]]$results$vcov)
    widths <- matrix(NA_real_, N_SIMULATED, length(width_keys))
    for (s in seq_len(N_SIMULATED)) {
      theta <- estimates[s, ]
      names(theta) <- names(truth)
      widths[s, ] <- measures_of(arm_code, theta)[width_keys]
    }
    gaps <- tibble(
      width = rep(c("median", "averaged"), each = length(options_of_arm)),
      option = rep(options_of_arm, 2),
      true = unname(true_widths),
      mean_estimate = colMeans(widths),
      gap = mean_estimate - true,
      # apply(m, 2, sd): the standard deviation of each column
      se_gap = apply(widths, 2, sd) / sqrt(N_SIMULATED)
    )
    gaps_of[[paste(arm_code, kind)]] <- gaps
    cat("\n", arm_code, ", truth ", kind, ": the width of the box at the median and ",
        "the width averaged over the residual taste, in points, the truth and the ",
        "mean over ", N_SIMULATED, " simulated estimates\n", sep = "")
    print(gaps %>%
            mutate(true = round(true, 2), mean_estimate = round(mean_estimate, 2),
                   gap = round(gap, 2), se_gap = round(se_gap, 2)))
    if (kind == "zero") {
      outcomes <- c(outcomes, check(
        paste0("(4) ", arm_code, ", truth zero: in every option both widths as ",
               "estimated are wider than the truth, by 3 SE"),
        all(gaps$gap > 3 * gaps$se_gap)
      ))
    } else {
      cat("(4) ", arm_code, ", truth planted: no verdict; ",
          sum(gaps$gap <= 3 * gaps$se_gap), " of ", nrow(gaps), " widths are not wider ",
          "than the truth by 3 SE, ", sum(gaps$gap < -3 * gaps$se_gap),
          " of them narrower by 3 SE\n", sep = "")
    }
  }
  # What the notes and the report say: the noise widens the box where the
  # characteristics explain little. At the planted truth they explain more in
  # every option than at the truth 0, so the gap must be smaller in every one
  zero <- gaps_of[[paste(arm_code, "zero")]]
  planted <- gaps_of[[paste(arm_code, "planted")]]
  outcomes <- c(outcomes, check(
    paste0("(4) ", arm_code, ": in every option the gap is smaller at the planted ",
           "truth than at 0"),
    identical(zero$option, planted$option) && identical(zero$width, planted$width) &&
      all(planted$true > 0) &&
      all(planted$gap < zero$gap - 2 * sqrt(planted$se_gap^2 + zero$se_gap^2))
  ))
}

# 5. An arm that is too small ----------------------------------------------------------
fit <- fits[["nofw"]]
# One expert fewer than the percentiles need
few <- fit$contrasts
kept <- seq_len(10 * MIN_N - 1)
few$experts <- few$experts[kept]
for (technology in names(few$contrasts)) {
  few$contrasts[[technology]] <- few$contrasts[[technology]][kept, , drop = FALSE]
}
# tryCatch(): the message of the error, where one stops the function
message_few <- tryCatch({
  expert_spread_measures(fit$results, few, houses, "main")
  "no error"
}, error = function(e) conditionMessage(e))
outcomes <- c(outcomes, check(
  paste0("(5) ", 10 * MIN_N - 1, " experts: the function stops"),
  str_detect(message_few, fixed("would rest on fewer than"))
))

# 6. The verdict -------------------------------------------------------------------
cat("\n", sum(outcomes), " of ", length(outcomes), " checks passed\n", sep = "")
if (!all(outcomes)) {
  stop(sum(!outcomes), " checks of R_paper/tests/test_expert_spread.R failed")
}
