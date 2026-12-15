################################################################################
# test_expert_spread.R — does Model 2's spread of the advice over the experts'
#                        characteristics come out right, and does its correction
#                        for the noise of the coefficients find a known truth?
# Inputs : a synthetic run of the paper up to 06_estimate_models.R in both arms:
#          the fits house, main and facts with their jackknife and model.rds;
#          sample.rds and reference_values.rds
# Outputs: the checks and their numbers in the log; no files. Stops at the end
#          if a check failed.
# Checks : expert_spread_measures() (functions/model_measures.R; Max,
#          2026-12-15, ToDos/walkthrough_plan_261214.md, section 11), per arm:
#          - the shares and the box at the estimate, without the correction,
#            against a computation of its own from the experts' answers through
#            code_characteristics() and expand_options(), as 09 builds its
#            effects, not from the contrasts, with a loop over the draws; for
#            Model 2 and for Model 2 without the prices and expectations, whose
#            width 09 shows too;
#          - truth 0, at the size of each arm: with every characteristic's
#            coefficient 0, every expert has the same probabilities, and the
#            true width is 0. Over simulated estimates drawn from a normal
#            around that truth with the jackknife's covariance matrix, the
#            corrected width must be on average under 40% of the width without
#            the correction. A group of one coefficient keeps 0.48 of its
#            noise's variance after step (1) alone, about 70% of the width, so
#            the bar fails without step (2);
#          - a planted truth, a profession effect on two options and a large
#            effect of the 0/1 term with the largest standard error: the
#            corrected widths must be nearer the true ones than those without
#            the correction in every option, and on average within 40% of their
#            distance;
#          - a dense truth, every coefficient of a characteristic one standard
#            error in size with a random sign (r-reviewer, 2026-12-15, as a
#            correction that works on groups could pass where few matter only):
#            the corrected widths must on average be nearer the true ones;
#          - the Krinsky-Robb draws of the corrected width, over simulated
#            estimates: at the planted truth their mean less the estimate must on
#            average be under 30% of the same gap without the correction, where
#            the draws add the noise once more (the rule agreed on 2026-12-05).
#            At truth 0 they cannot centre, as a variance net of noise cannot
#            fall below 0 (the rule of 14 December on measures near a kink), and
#            the bar is 50%. At the planted truth the percentile interval must
#            cover the true width in 90% of the estimates on average over the
#            options; at truth 0 its coverage is printed, without a bar, as its
#            lower end is no test of a width of 0;
#          - the residual taste as estimated: with the noise that the shifts lose
#            put back into its covariance matrix, as share (a) net of noise puts
#            it back into the variance of Model 2, no width and no share may move
#            by more than 1 point (r-reviewer, 2026-12-15);
#          - a direction without variance: where one expert alone holds a
#            coefficient up, the jackknife's variance is 0 in it
#            (jackknife_experts()), so that less noise comes off than the
#            coefficient has. With one coefficient's row and column of the
#            covariance matrix at 0, the function must still run, and take less
#            noise off that coefficient's option and the same off the others;
#          - an arm of fewer than 10 x MIN_N experts stops the function;
#          - one R session and two give the same numbers.
################################################################################
# Run from the project root, in a session with CLAUDECODE=1, after
# R_paper/06_estimate_models.R in both arms (about 6 minutes on 2 sessions):
#   Rscript R_paper/tests/test_expert_spread.R

source(file.path("R_paper", "setup.R"))
if (!USE_SYNTHETIC_DATA) {
  stop("R_paper/tests/test_expert_spread.R runs on synthetic data only")
}

# 1. Tools, the fits and the experts -------------------------------------------
# The simulated estimates of checks 3 and 4, and of check 5 the estimates and
# their Krinsky-Robb draws. With 40 estimates, a coverage of 95% has a standard
# error of 3.4 points, one of 90% of 4.7.
N_SIMULATED <- 200
N_CENTRE_ESTIMATES <- 40
N_CENTRE_DRAWS <- 100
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
  list(
    results = larger$copy,
    contrasts = contrasts,
    blocks = added_blocks(contrasts$added, larger$copy$outcomes, arm_code)
  )
}
# Model 2, which every check takes, and Model 2 without the prices and
# expectations, for the first
fits <- list()
fits_facts <- list()
for (arm_code in ARMS) {
  fits[[arm_code]] <- load_larger(arm_code, "main")
  fits_facts[[arm_code]] <- load_larger(arm_code, "facts")
}
#' The measures of one arm at given values of the coefficients, the noise taken
#' off noise_times times at each: rows x measures. fit: Model 2 unless another
#' is given
measures_of <- function(arm_code, theta_rows, noise_times, n_workers = N_WORKERS,
                        fit = fits[[arm_code]]) {
  expert_spread_measures(fit$results, fit$contrasts, fit$blocks, houses, "main",
                         n_workers = n_workers, theta_rows = theta_rows,
                         noise_times = noise_times)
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
    # With every residual taste at 0: at the reference house, and over the houses
    median_reference <- colMeans(exp(reference_utility) / rowSums(exp(reference_utility)))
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
    values <- measures_of(arm_code, matrix(theta, 1), noise_times = 0, fit = fit)[1, ]
    largest_gap <- 0
    for (option in options_of_arm) {
      k <- match(option, options_of_arm)
      by_hand <- c(
        share_median = median_houses[k], share_average = average_houses[k],
        share_median_reference = median_reference[k],
        share_average_reference = mean(expert_probability[, k]),
        prob_p10_reference = quantile(expert_probability[, k], 0.10, names = FALSE),
        prob_p50_reference = quantile(expert_probability[, k], 0.50, names = FALSE),
        prob_p90_reference = quantile(expert_probability[, k], 0.90, names = FALSE),
        pooled_p25_reference = quantile(pooled[, k], 0.25, names = FALSE),
        pooled_average_reference = mean(pooled[, k])
      )
      by_function <- values[key(names(by_hand), option, arm_code)]
      largest_gap <- max(largest_gap, abs(by_hand - by_function))
    }
    outcomes <- c(outcomes, check(
      paste0("(2) ", arm_code, ", ", fit_name, ": the shares and the box, uncorrected, by hand"),
      largest_gap < 1e-8
    ))
    cat(sprintf("    largest difference %.2e; %d experts, %d options\n", largest_gap,
                nrow(population), length(options_of_arm)))
  }
}

# 3. and 4. Simulated estimates around a known truth -------------------------------
#' The widths of the box over simulated estimates around a truth, the estimates
#' drawn from a normal around it with the jackknife's covariance matrix, as
#' share_coverage() draws them: per option the true width, and the mean over the
#' estimates of the corrected width and of that without the correction
simulate_widths <- function(arm_code, truth, seed) {
  results <- fits[[arm_code]]$results
  true_values <- measures_of(arm_code, matrix(truth, 1), noise_times = 0)[1, ]
  # The seed right before the draws (project profile)
  set.seed(seed)
  estimates <- MASS::mvrnorm(N_SIMULATED, mu = truth, Sigma = results$vcov)
  values <- measures_of(arm_code, estimates, rep(1, N_SIMULATED))
  widths <- tibble()
  for (option in ARM_OPTIONS[[arm_code]]) {
    corrected <- values[, key("prob_range_reference", option, arm_code)]
    raw <- values[, key("raw_range_reference", option, arm_code)]
    widths <- bind_rows(widths, tibble(
      option = option, true = true_values[[key("prob_range_reference", option, arm_code)]],
      se_corrected = sd(corrected) / sqrt(N_SIMULATED),
      corrected = mean(corrected), raw = mean(raw)
    ))
  }
  widths
}
#' A truth of one arm. kind "zero": every coefficient of a characteristic 0;
#' "planted": with a profession effect and a large one of the 0/1 term with the
#' largest standard error; "dense": every one of them one standard error in size,
#' with a random sign
truth_of <- function(arm_code, kind) {
  results <- fits[[arm_code]]$results
  added <- fits[[arm_code]]$contrasts$added
  blocks <- fits[[arm_code]]$blocks
  truth <- results$coefficients
  truth[added] <- 0
  if (kind == "dense") {
    set.seed(20261218)
    signs <- sample(c(-1, 1), length(added), replace = TRUE)
    truth[added] <- signs * sqrt(diag(results$vcov))[added]
  }
  if (kind == "planted") {
    continuous <- c(unlist(CHARACTERISTIC_TERMS[CONTINUOUS_CHARACTERISTICS],
                           use.names = FALSE), "log_price")
    dummies <- added[!blocks$column %in% continuous]
    noisiest <- dummies[which.max(sqrt(diag(results$vcov))[dummies])]
    truth["is_hvac:Hybridheizung"] <- 1
    truth["is_sweep:Pelletheizung"] <- -1
    truth[noisiest] <- 2
  }
  truth
}
for (arm_code in ARMS) {
  zero <- simulate_widths(arm_code, truth_of(arm_code, "zero"), seed = 20261215)
  cat("\n", arm_code, ", truth 0: the width of the box in points\n", sep = "")
  print(zero %>%
          mutate(ratio = round(corrected / raw, 2), se_corrected = round(se_corrected, 2),
                 corrected = round(corrected, 2), raw = round(raw, 2)))
  outcomes <- c(outcomes, check(
    paste0("(3) ", arm_code, ", truth 0: the true width is 0 in every option"),
    all(zero$true == 0)
  ), check(
    paste0("(3) ", arm_code, ", truth 0: the corrected width is under 40% of the uncorrected"),
    all(zero$corrected < 0.4 * zero$raw)
  ))
  planted <- simulate_widths(arm_code, truth_of(arm_code, "planted"), seed = 20261216)
  cat("\n", arm_code, ", planted truth: the width of the box in points\n", sep = "")
  print(planted %>%
          mutate(bias = round(corrected - true, 2), bias_raw = round(raw - true, 2),
                 true = round(true, 2), se_corrected = round(se_corrected, 2),
                 corrected = round(corrected, 2), raw = round(raw, 2)))
  outcomes <- c(outcomes, check(
    paste0("(4) ", arm_code, ", planted truth: nearer the true width than without, every option"),
    all(abs(planted$corrected - planted$true) < abs(planted$raw - planted$true))
  ), check(
    paste0("(4) ", arm_code, ", planted truth: on average within 40% of the uncorrected distance"),
    mean(abs(planted$corrected - planted$true)) < 0.4 * mean(abs(planted$raw - planted$true))
  ))
  dense <- simulate_widths(arm_code, truth_of(arm_code, "dense"), seed = 20261219)
  cat("\n", arm_code, ", dense truth: the width of the box in points\n", sep = "")
  print(dense %>%
          mutate(bias = round(corrected - true, 2), bias_raw = round(raw - true, 2),
                 true = round(true, 2), se_corrected = round(se_corrected, 2),
                 corrected = round(corrected, 2), raw = round(raw, 2)))
  outcomes <- c(outcomes, check(
    paste0("(4) ", arm_code, ", dense truth: on average nearer the true width than without"),
    mean(abs(dense$corrected - dense$true)) < mean(abs(dense$raw - dense$true))
  ))
}

# 5. The Krinsky-Robb draws of the width ------------------------------------------
# Over simulated estimates around a truth: how far the mean of the draws lies
# from the estimate, with the correction and without, and how often the
# percentile interval covers the true width
for (arm_code in ARMS) {
  results <- fits[[arm_code]]$results
  options_of_arm <- ARM_OPTIONS[[arm_code]]
  for (kind in c("planted", "zero")) {
    truth <- truth_of(arm_code, kind)
    true_values <- measures_of(arm_code, matrix(truth, 1), noise_times = 0)[1, ]
    # Per simulated estimate a block of rows: the estimate, its noise taken off
    # once, and its draws below it, theirs twice. All in one matrix, so that the
    # R sessions start once.
    block <- N_CENTRE_DRAWS + 1
    theta_rows <- matrix(NA_real_, N_CENTRE_ESTIMATES * block, length(truth))
    for (n in seq_len(N_CENTRE_ESTIMATES)) {
      # Each estimate sets its own seed (project profile)
      set.seed(20261217 + n)
      estimate <- MASS::mvrnorm(1, mu = truth, Sigma = results$vcov)
      draws <- MASS::mvrnorm(N_CENTRE_DRAWS, mu = estimate, Sigma = results$vcov)
      theta_rows[(n - 1) * block + seq_len(block), ] <- rbind(estimate, draws)
    }
    values <- measures_of(arm_code, theta_rows,
                          rep(c(1, rep(2, N_CENTRE_DRAWS)), N_CENTRE_ESTIMATES))
    rows <- tibble()
    for (n in seq_len(N_CENTRE_ESTIMATES)) {
      of_estimate <- (n - 1) * block + seq_len(block)
      for (option in options_of_arm) {
        corrected <- values[of_estimate, key("prob_range_reference", option, arm_code)]
        raw <- values[of_estimate, key("raw_range_reference", option, arm_code)]
        interval <- quantile(corrected[-1], c(0.025, 0.975), names = FALSE)
        true_width <- true_values[[key("prob_range_reference", option, arm_code)]]
        rows <- bind_rows(rows, tibble(
          option = option, gap = mean(corrected[-1]) - corrected[[1]],
          gap_raw = mean(raw[-1]) - raw[[1]],
          covered = interval[1] <= true_width & true_width <= interval[2]
        ))
      }
    }
    by_option <- rows %>%
      group_by(option) %>%
      summarise(gap = mean(gap), gap_raw = mean(gap_raw),
                coverage = mean(covered), .groups = "drop")
    cat("\n", arm_code, ", truth ", kind, ": the mean of the draws of the width less the ",
        "estimate, in points, with the correction and without, and the coverage of the ",
        "95% interval with it\n", sep = "")
    print(by_option %>%
            mutate(gap = round(gap, 2), gap_raw = round(gap_raw, 2),
                   coverage = round(coverage, 3)))
    ratio <- mean(abs(by_option$gap)) / mean(abs(by_option$gap_raw))
    cat(sprintf("    the gap with the correction over that without: %.2f; mean coverage %.3f\n",
                ratio, mean(by_option$coverage)))
    if (kind == "planted") {
      outcomes <- c(outcomes, check(
        paste0("(5) ", arm_code, ", planted truth: the draws of the corrected width centre"),
        ratio < 0.3
      ), check(
        paste0("(5) ", arm_code, ", planted truth: the interval covers the true width in 90%"),
        mean(by_option$coverage) >= 0.90
      ))
    } else {
      outcomes <- c(outcomes, check(
        paste0("(5) ", arm_code, ", truth 0: the draws lie under half as far off as without"),
        ratio < 0.5
      ))
    }
  }
}

# 6. The residual taste as estimated ------------------------------------------------
# The shifts lose the noise of their coefficients, the covariance matrix of the
# residual taste keeps its estimate (the rule of 14 December, decisions 37.13, Q8
# (a)), though that noise makes it smaller by about as much. What the measures
# would be with the noise put back, at the estimate.
#' The noise of the predicted shifts, technologies x technologies in the order of
#' results$random: the covariance over the experts of the shifts that the
#' coefficients' estimation error alone gives
shift_noise <- function(arm_code) {
  fit <- fits[[arm_code]]
  added <- fit$contrasts$added
  V_added <- fit$results$vcov[added, added]
  random_options <- fit$results$random$technology
  n_experts <- length(fit$contrasts$experts)
  noise <- matrix(0, length(random_options), length(random_options))
  for (j in seq_along(random_options)) {
    centred_j <- scale(fit$contrasts$contrasts[[random_options[j]]], scale = FALSE)
    for (l in seq_along(random_options)) {
      centred_l <- scale(fit$contrasts$contrasts[[random_options[l]]], scale = FALSE)
      noise[j, l] <- sum((centred_j %*% V_added) * centred_l) / n_experts
    }
  }
  noise
}
for (arm_code in ARMS) {
  results <- fits[[arm_code]]$results
  K_r <- nrow(results$random)
  L <- matrix(0, K_r, K_r)
  for (i in seq_len(K_r)) {
    for (j in seq_len(i)) {
      parameter <- paste0("chol.", results$random$name[j], ":", results$random$name[i])
      L[i, j] <- results$coefficients[[parameter]]
    }
  }
  # chol(): the upper triangular factor, t() of it the lower one, as L; of both
  # matrices, so that both have the same signs and so the same draws
  L_estimated <- t(chol(L %*% t(L)))
  L_with_noise <- t(chol(L %*% t(L) + shift_noise(arm_code)))
  as_estimated <- results$coefficients
  with_noise <- results$coefficients
  for (i in seq_len(K_r)) {
    for (j in seq_len(i)) {
      parameter <- paste0("chol.", results$random$name[j], ":", results$random$name[i])
      as_estimated[[parameter]] <- L_estimated[i, j]
      with_noise[[parameter]] <- L_with_noise[i, j]
    }
  }
  values <- measures_of(arm_code, rbind(as_estimated, with_noise), c(1, 1))
  changes <- tibble()
  for (option in ARM_OPTIONS[[arm_code]]) {
    # As estimated in the first row, with the noise put back in the second; the
    # names differ from the columns', which tibble() would take instead
    width_rows <- values[, key("prob_range_reference", option, arm_code)]
    reference_rows <- 100 * values[, key("share_average_reference", option, arm_code)]
    houses_rows <- 100 * values[, key("share_average", option, arm_code)]
    changes <- bind_rows(changes, tibble(
      option = option, width = width_rows[[1]],
      width_change = width_rows[[2]] - width_rows[[1]],
      reference_change = reference_rows[[2]] - reference_rows[[1]],
      houses_change = houses_rows[[2]] - houses_rows[[1]]
    ))
  }
  cat("\n", arm_code, ": the width, and what the noise put back into the residual taste ",
      "changes in it and in the shares averaged over that taste, in points\n", sep = "")
  print(changes %>%
          mutate(width = round(width, 2), width_change = round(width_change, 2),
                 reference_change = round(reference_change, 2),
                 houses_change = round(houses_change, 2)))
  largest_change <- max(abs(c(changes$width_change, changes$reference_change,
                              changes$houses_change)))
  outcomes <- c(outcomes, check(
    paste0("(6) ", arm_code, ": the noise put back into the residual taste moves nothing by 1"),
    largest_change < 1
  ))
}

# 7. A direction without variance, and an arm that is too small ---------------------
arm_code <- "nofw"
fit <- fits[[arm_code]]
held_up <- "is_hvac:Keine Empfehlung"
lone <- fit$results
stopifnot(held_up %in% fit$contrasts$added)
lone$vcov[held_up, ] <- 0
lone$vcov[, held_up] <- 0
lone$theta_draws[, held_up] <- lone$coefficients[[held_up]]
with_variance <- expert_spread_measures(fit$results, fit$contrasts, fit$blocks, houses,
                                        "main")
without_variance <- expert_spread_measures(lone, fit$contrasts, fit$blocks, houses, "main")
# one-to-one: both hold the same options and groups
noises <- with_variance$corrections %>%
  inner_join(without_variance$corrections, by = c("technology", "group"),
             suffix = c("", "_lone"), relationship = "one-to-one")
moved <- noises$technology == "Keine Empfehlung" &
  noises$group %in% c("profession", "whole shift")
cat("\nnofw, the noise of no recommendation's shift: ",
    round(noises$noise[moved & noises$group == "whole shift"], 3), ", and ",
    round(noises$noise_lone[moved & noises$group == "whole shift"], 3),
    " with ", held_up, " without variance\n", sep = "")
outcomes <- c(outcomes, check(
  "(7) a coefficient without variance: less noise comes off its option, the same off the others",
  sum(moved) == 2 && nrow(noises) == nrow(with_variance$corrections) &&
    all(noises$noise_lone[moved] < noises$noise[moved]) &&
    max(abs(noises$noise_lone[!moved] - noises$noise[!moved])) < 1e-12 &&
    !anyNA(without_variance$measures$estimate)
))
# One expert fewer than the percentiles need
few <- fit$contrasts
kept <- seq_len(10 * MIN_N - 1)
few$experts <- few$experts[kept]
for (technology in names(few$contrasts)) {
  few$contrasts[[technology]] <- few$contrasts[[technology]][kept, , drop = FALSE]
}
# tryCatch(): the message of the error, where one stops the function
message_few <- tryCatch({
  expert_spread_measures(fit$results, few, fit$blocks, houses, "main")
  "no error"
}, error = function(e) conditionMessage(e))
outcomes <- c(outcomes, check(
  paste0("(7) ", 10 * MIN_N - 1, " experts: the function stops"),
  str_detect(message_few, fixed("would rest on fewer than"))
))

# 8. One R session and two --------------------------------------------------------
arm_code <- ARMS[length(ARMS)]
draws <- fits[[arm_code]]$results$theta_draws[1:20, ]
one <- measures_of(arm_code, draws, rep(2, 20), n_workers = 1)
two <- measures_of(arm_code, draws, rep(2, 20), n_workers = 2)
outcomes <- c(outcomes, check("(8) One R session and two give the same numbers",
                              identical(one, two)))

# 9. The verdict -------------------------------------------------------------------
cat("\n", sum(outcomes), " of ", length(outcomes), " checks passed\n", sep = "")
if (!all(outcomes)) {
  stop(sum(!outcomes), " checks of R_paper/tests/test_expert_spread.R failed")
}
