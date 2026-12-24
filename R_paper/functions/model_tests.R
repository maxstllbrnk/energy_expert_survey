################################################################################
# model_tests.R — the tests of the paper: the Wald tests of the research blocks,
#                 and the pooled likelihood-ratio test of the term for a house
#                 built in 2000 at 70 kWh on the paper's sample, which is
#                 reported and decides nothing
# Inputs : the results of the fits (post_estimation()) and their jackknife
#          (jackknife_experts()); for the noise of the likelihood ratio, the
#          fitted models (model.rds)
# Outputs: none; 06_estimate_models.R saves the noise, 07 and 09 the tests
# Checks : a block's coefficients exist; the larger model nests the smaller
################################################################################
# The protocol (README, "How models are compared"), as December's
# compare_models() and run_pooled_tests.R implement it:
#   Wald  W = theta_b' V_b^{-1} theta_b against chi-squared with as many degrees
#         of freedom as the block has coefficients, with Holm (1979) within each
#         family: the characteristics, each its own block (the degree days are a
#         control, without a test); the prices and the expectations; the
#         attributes of the house, each its own block, and year x demand. V is
#         the jackknife's (README, 2026-12-04), the sandwich's a check. A
#         direction without an estimate when one expert is left out is dropped
#         from its block's test, and the contrasts across it are tested
#         (decisions of 3 December, 14.4 and 14.10; Claude's recommendation,
#         agreed by Max on 2026-12-06).
#   LR    2 (logL_larger - logL_smaller), against the weighted sum of
#         chi-squared(1) whose weights are the eigenvalues of
#         (R H^{-1} R')^{-1} (R V R'), V the sandwich (Kent 1982; White 1982):
#         "the robust likelihood-ratio tests keep the sandwich in their weights"
#         (README, 2026-12-04). Pooled over the arms: LR_fw + LR_nofw against the
#         weighted sum with both arms' weights, at 5%. Valid if both models are
#         valid maxima in both arms: a scaled gradient of at most 0.1, a
#         condition number of the Hessian of at most 1e8, and the larger fit at
#         least as high as the smaller. The simulation noise of the LR: its
#         standard deviation over 12 sets of shifted Halton draws; a pooled LR
#         within two of it of the critical value is flagged.

# The validity of a maximum and the robust test's draws, as in December
MAX_SCALED_GRADIENT <- 0.1
MAX_CONDITION_NUMBER <- 1e8
ROBUST_DRAWS <- 1e6

#' The Wald tests of a model's blocks, with Holm within each family
#'
#' A direction without an estimate (alone_directions(): a cell that one expert
#' alone fills) is dropped from its block: the test is of the block's contrasts
#' that do not move along it, R theta with R a basis of the complement, with as
#' many degrees of freedom fewer as the directions span within the block
#' (decisions of 3 December, 14.4, with the independent check of 2026-12-05).
#'
#' @param results    the results of the model
#' @param V          the covariance matrix of the coefficients to test with
#' @param families   named list of families, each a named list of blocks, each
#'                   the names of the block's coefficients
#' @param directions list of named vectors over the coefficients
#'                   (alone_directions()); empty: every block is tested whole
#' @return tibble: family, block, df, left_out (how many degrees of freedom the
#'   directions took), statistic, p, p_holm
wald_tests <- function(results, V, families, directions = list()) {
  tests <- tibble()
  for (family in names(families)) {
    blocks <- families[[family]]
    family_rows <- tibble()
    for (block in names(blocks)) {
      parameters <- blocks[[block]]
      missing_parameters <- setdiff(parameters, names(results$coefficients))
      if (length(missing_parameters) > 0) {
        stop("Model ", results$name, " lacks coefficients of the block ", block, ": ",
             paste(missing_parameters, collapse = ", "))
      }
      # R: the contrasts tested, one per row; all coefficients without a direction
      R <- diag(length(parameters))
      D <- matrix(0, length(parameters), 0)
      for (direction in directions) {
        on_block <- direction[parameters]
        if (any(on_block != 0)) {
          D <- cbind(D, on_block)
        }
      }
      if (ncol(D) > 0) {
        # qr(): the columns of Q after the rank are orthogonal to every
        # direction, and span the contrasts that do not move along them
        decomposition <- qr(D)
        Q <- qr.Q(decomposition, complete = TRUE)
        R <- t(Q[, -seq_len(decomposition$rank), drop = FALSE])
      }
      statistic <- NA_real_
      if (nrow(R) > 0) {
        contrast <- R %*% results$coefficients[parameters]
        V_contrast <- R %*% V[parameters, parameters, drop = FALSE] %*% t(R)
        statistic <- as.numeric(t(contrast) %*% solve(V_contrast) %*% contrast)
      }
      family_rows <- bind_rows(family_rows, tibble(
        family = family,
        block = block,
        df = nrow(R),
        left_out = length(parameters) - nrow(R),
        statistic = statistic,
        p = pchisq(statistic, df = nrow(R), lower.tail = FALSE)
      ))
    }
    # p.adjust(method = "holm"): Holm's step-down correction within the family
    family_rows$p_holm <- p.adjust(family_rows$p, method = "holm")
    tests <- bind_rows(tests, family_rows)
  }
  tests
}

#' The families of the Wald tests of one model, as the protocol has them
#'
#' @param results  the results of the model
#' @param arm_name "fw" or "nofw", for the fuels of the generic terms
#' @return named list of families, each a named list of blocks of coefficient
#'   names; a family the model has no coefficient of is left out
test_families <- function(results, arm_name) {
  technologies <- setdiff(results$outcomes, results$reference)
  parameters <- names(results$coefficients)
  # The coefficients of a term, one per option or one for all
  of_term <- function(terms) {
    per_option <- c()
    for (term in terms) {
      per_option <- c(per_option, paste0(term, ":", technologies))
    }
    c(per_option[per_option %in% parameters], terms[terms %in% parameters])
  }
  characteristics <- list()
  for (characteristic in setdiff(names(CHARACTERISTIC_TERMS), "hdd")) {
    characteristics[[characteristic]] <- of_term(CHARACTERISTIC_TERMS[[characteristic]])
  }
  # With the dummies for a blank, which only the robustness fit main_dummies
  # has: two more blocks there, and none in the models, as a block without a
  # coefficient is left out below
  generic <- generic_terms(arm_name, blank_dummies = TRUE)
  prices <- list(prices = of_term(generic$prices),
                 expectations = of_term(generic$expectations),
                 blank_prices = of_term(generic$blank_prices),
                 blank_expectations = of_term(generic$blank_expectations))
  attributes <- list()
  for (term in c(ATTRIBUTE_TERMS, YEAR_X_DEMAND)) {
    attributes[[term]] <- of_term(term)
  }
  families <- list(
    "The characteristics" = characteristics,
    "Prices and expectations" = prices,
    "The attributes of the house" = attributes
  )
  # lengths(): the number of coefficients of each block
  for (family in names(families)) {
    blocks <- families[[family]]
    families[[family]] <- blocks[lengths(blocks) > 0]
  }
  families[lengths(families) > 0]
}

#' The robust test of a larger model against the smaller one it nests, in one
#' arm: the LR, its weights and whether both are valid maxima
#'
#' @param results_small, results_large the results of the two fits
#' @param noise         the standard deviation of the LR on fresh draws
#'                      (likelihood_noise()), NA if not computed
#' @return list: lr, df, weights, valid, validity (text), noise_sd
nested_test <- function(results_small, results_large, noise = NA_real_) {
  added <- setdiff(names(results_large$coefficients), names(results_small$coefficients))
  if (!all(names(results_small$coefficients) %in% names(results_large$coefficients))) {
    stop(results_large$name, " does not nest ", results_small$name)
  }
  lr <- 2 * (results_large$fit$log_likelihood - results_small$fit$log_likelihood)
  # The weights: the eigenvalues of (R H^{-1} R')^{-1} (R V R'), computed as those
  # of C'^{-1} (R V R') C^{-1}, C'C = R H^{-1} R', which are the same and come
  # from a symmetric matrix
  inverse_hessian <- results_large$inverse_hessian[added, added, drop = FALSE]
  V <- results_large$vcov[added, added, drop = FALSE]
  C_inverse <- solve(chol(inverse_hessian))
  # eigen(only.values = TRUE): the eigenvalues of a matrix
  weights <- eigen(t(C_inverse) %*% V %*% C_inverse, symmetric = TRUE,
                   only.values = TRUE)$values
  # Valid maxima: both close to a maximum, well conditioned, and the larger at
  # least as high as the smaller
  problems <- c()
  for (results in list(results_small, results_large)) {
    if (results$diagnostics$scaled_gradient > MAX_SCALED_GRADIENT) {
      problems <- c(problems, paste0(results$name, ": scaled gradient above ",
                                     MAX_SCALED_GRADIENT))
    }
    if (results$diagnostics$condition_number > MAX_CONDITION_NUMBER) {
      problems <- c(problems, paste0(results$name, ": condition number above ",
                                     MAX_CONDITION_NUMBER))
    }
  }
  if (lr < 0) {
    problems <- c(problems, paste0(results_large$name, " ends below ",
                                   results_small$name))
  }
  list(lr = lr, df = length(added), weights = weights,
       valid = length(problems) == 0,
       validity = if (length(problems) == 0) "valid" else paste(problems, collapse = "; "),
       noise_sd = noise)
}

#' The LR of two nested fits pooled over the arms, against the weighted sum of
#' chi-squared(1) with every arm's weights. Reported only (README, 2026-12-03).
#'
#' @param arm_tests named list by arm of nested_test()
#' @param alpha     the level
#' @return tibble with one row: lr, df, p_classical, p_robust, critical_value,
#'   noise_sd, near_critical_value, all_valid, rejects
pooled_test <- function(arm_tests, alpha = 0.05) {
  lr <- 0
  df <- 0
  weights <- c()
  noise_variance <- 0
  all_valid <- TRUE
  for (arm_name in names(arm_tests)) {
    lr <- lr + arm_tests[[arm_name]]$lr
    df <- df + arm_tests[[arm_name]]$df
    weights <- c(weights, arm_tests[[arm_name]]$weights)
    noise_variance <- noise_variance + arm_tests[[arm_name]]$noise_sd^2
    all_valid <- all_valid && arm_tests[[arm_name]]$valid
  }
  # rchisq(df = 1): draws of Z^2; the seed right here, as in December
  set.seed(20261128)
  weighted_sum <- numeric(ROBUST_DRAWS)
  for (weight in weights) {
    weighted_sum <- weighted_sum + weight * rchisq(ROBUST_DRAWS, df = 1)
  }
  critical_value <- quantile(weighted_sum, 1 - alpha, names = FALSE)
  p_robust <- NA_real_
  p_classical <- NA_real_
  if (lr >= 0) {
    p_robust <- mean(weighted_sum >= lr)
    p_classical <- pchisq(lr, df = df, lower.tail = FALSE)
  }
  noise_sd <- sqrt(noise_variance)
  tibble(
    lr = lr,
    df = df,
    p_classical = p_classical,
    p_robust = p_robust,
    critical_value = critical_value,
    mean_weight = mean(weights),
    noise_sd = noise_sd,
    near_critical_value = !is.na(noise_sd) && abs(lr - critical_value) < 2 * noise_sd,
    all_valid = all_valid,
    rejects = all_valid && !is.na(p_robust) && p_robust < alpha
  )
}

#' The log-likelihood of each model at its estimates on fresh sets of draws:
#' randomly shifted Halton sequences, one shift per prime, (u + shift) mod 1
#' (Train 2009, section 9.3.4), the same shifts for every model, so that the
#' difference between two models does not reflect different draws. As December's
#' compare_models() computed it. A model with importance sampling
#' (model$importance) has its fresh draws moved to its proposals and weighted,
#' as its estimation's draws are (fresh_log_likelihood()); the two fits of the
#' test of year x demand share their proposals (decisions 29.6 (b) (iii)), so
#' they share the fresh draws and weights too.
#'
#' @param models   named list of fitted models (model.rds)
#' @param results  named list of their results, the same names
#' @param n_sets   sets of fresh draws
#' @param n_workers R sessions
#' @param shifts   NULL: n_sets sets of random shifts; or a matrix, sets x
#'                 primes, the columns named by prime (a test passes shifts of
#'                 0, which give the estimation's draws)
#' @return matrix, sets x models, of log-likelihoods
likelihood_noise <- function(models, results, n_sets = 12, n_workers = N_WORKERS,
                             shifts = NULL) {
  # The prime of each random constant: one per constant, in mlogit's order
  primes_of <- list()
  for (model_name in names(models)) {
    primes_of[[model_name]] <- HALTON_PRIMES[seq_len(nrow(results[[model_name]]$random))]
  }
  all_primes <- sort(unique(unlist(primes_of)))
  if (is.null(shifts)) {
    # The seed right here, as in December (project profile)
    set.seed(20261101)
    shifts <- matrix(runif(n_sets * length(all_primes)), n_sets, length(all_primes),
                     dimnames = list(NULL, all_primes))
  }
  n_sets <- nrow(shifts)
  cluster <- parallel::makeCluster(n_workers, rscript_args = "--vanilla")
  on.exit(parallel::stopCluster(cluster))
  parallel::clusterExport(cluster, c("simulated_likelihood", "importance_draws",
                                     "halton_points"))
  values <- matrix(NA_real_, n_sets, length(models),
                   dimnames = list(NULL, names(models)))
  for (model_name in names(models)) {
    prepared <- prepare_likelihood(models[[model_name]])
    # The sessions make their own draws, so they get no copy of the fit's
    prepared$Z <- NULL
    prepared$weights <- NULL
    # parLapply(): lapply on the sessions; they get the arguments after the
    # function
    set_values <- parallel::parLapply(
      cluster, seq_len(n_sets), fresh_log_likelihood,
      theta = results[[model_name]]$coefficients, prepared = prepared,
      primes = primes_of[[model_name]], shifts = shifts
    )
    values[, model_name] <- unlist(set_values)
  }
  values
}

#' The log-likelihood at the estimates on one set of fresh draws, on an R session
#' of its own: the matrices of step (d) of prepare_likelihood() from the shifted
#' sequences, and with importance sampling those draws moved to the model's
#' proposals and weighted, as prepare_likelihood() moves the estimation's
#' (importance_draws()). Outside likelihood_noise(), so that the sessions get
#' only its arguments, not the models.
#'
#' The session makes the sequences itself, one random constant at a time, and
#' lets the plain draws go once they are moved: until 8 December it got the
#' sequences and kept the plain draws beside the moved ones, about 5.1 GB per
#' session in arm fw on 12,000 draws with importance sampling, where a set's
#' sequences take about 17 seconds to make there (both measured on the
#' synthetic data and scaled: R_paper/tests/measure_final_memory.R, and a
#' timing on the size of the real arm, not kept).
#'
#' @param set      which set: a row of shifts
#' @param theta    the coefficients of the model
#' @param prepared prepare_likelihood() of the model, without its draws
#' @param primes   the prime of each random constant, one per constant
#' @param shifts   sets x primes, the columns named by prime
#' @return the log-likelihood
fresh_log_likelihood <- function(set, theta, prepared, primes, shifts) {
  # halton_points(): the points of a prime's sequence that mlogit:::halton()
  # gives, without its first 100, the same numbers in less memory
  # (functions/simulated_likelihood.R); shifted, (u + shift) mod 1; qnorm():
  # from uniform to standard normal; experts x draws, the draws of one expert
  # consecutive in the sequence, as prepare_likelihood() takes them
  Z <- vector("list", length(primes))
  for (k in seq_along(primes)) {
    u <- halton_points(primes[k], prepared$n_draws * prepared$n_experts, 100)
    u <- (u + shifts[set, as.character(primes[k])]) %% 1
    Z[[k]] <- t(matrix(qnorm(u), nrow = prepared$n_draws, ncol = prepared$n_experts))
    rm(u)
  }
  if (is.null(prepared$importance)) {
    prepared$Z <- Z
  } else {
    moved <- importance_draws(Z, prepared$importance)
    rm(Z)
    prepared$Z <- moved$Z
    prepared$weights <- moved$weights
    rm(moved)
  }
  # gc(): gives the memory of the plain draws back before the likelihood
  invisible(gc())
  simulated_likelihood(theta, prepared, want_scores = FALSE)$log_likelihood
}
