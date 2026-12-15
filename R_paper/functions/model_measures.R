################################################################################
# model_measures.R — how much the experts differ (question 2) and how much of it
#                    the characteristics predict (question 3), from the saved
#                    fits: the measures of December (R/functions/
#                    heterogeneity_measures.R) as the paper keeps them
# Inputs : the results of the fits with the jackknife's variance
#          (jackknife_results()); for question 3 the experts' moves of both
#          models (jackknife_moves.rds) and the larger model's data (model.rds)
# Outputs: none; 08_heterogeneity.R and 09_explained.R save what they return
# Checks : the joint covariance matrix of two models reproduces each model's own;
#          the larger model adds only terms of the expert; every added term has
#          its block
################################################################################
# The measures (heterogeneity note, sections 3 to 7; Max, 2026-11-26 to
# 2026-12-02; for the paper, decisions of 3 December, 8.4, 3.10 and 3.11). A
# model has random constants eta_i ~ N(0, Sigma): each expert's taste for each
# option against the heat pump.
#   sd_j       the standard deviation of the taste for j
#   MOR        exp(sqrt(2) z_0.75 sd_j): the median ratio of the odds of two
#              experts drawn at random (Larsen and Merlo 2005)
#   ICC        sd_j^2 / (sd_j^2 + pi^2/3)
#   house      Var(x_v' beta_j) over the 128 houses of the design, less its
#              noise (below); with sd_j^2 and pi^2/3 the shares of the house, the
#              expert and the rest (McKelvey and Zavoina 1975)
#   OR         one expert's odds ratio of each change of the house against the
#              reference vignette, exp(beta), at a house built in 1970 for heat
#              demand (3.10): the yardstick next to the MOR
#   pairs      the standard deviation and MOR of every pair of options j, k from
#              Var(eta_j - eta_k), which does not depend on the reference, and
#              the correlations of the tastes
#   shares     the share of each option, the heat pump's among them, over the
#              128 houses of the design: with every taste at its median, which
#              is 0 as the tastes are normal, and averaged over the tastes, and
#              the difference (Max, 2026-12-07: the heat pump's share if every
#              expert had the median taste; the definition is Claude's
#              proposal, agreed by Max on 2026-12-14, decisions of 3 December,
#              26.6 and 37.13)
# Gone (8.4): P90/P10, the house MOR, the probability of superiority, share (b),
# the sums over the pairs.
#
# A comparison: Model 1 (`house`) and a larger model that adds terms of the
# expert (`main`, `facts`), on the same experts. Per pair of options:
#   (a)        1 - Var_larger / Var_smaller, from the two models' constants: the
#              headline (8.4 i)
#   noise      tr(S V_added) / Var_smaller: the part of (a) that noise alone
#              produces, as added terms that explain nothing would still lower
#              the larger model's variance by about tr(S V_added) (review of 3
#              December, 4.7); (a) less it is the number the text quotes, the
#              counterpart of an adjusted R^2
#   (b')       Var(s_i) / (Var(s_i) + Var_larger), from the larger model alone:
#              s_i the shift the added terms give expert i's taste
#   parts      each characteristic's and each block's part of Var(s_i),
#              Cov(c_ik, s_i), as a share of Var(s_i): they add to 100% and
#              say which characteristics carry the prediction, not which share
#              of the heterogeneity each explains (review, 4.5); once more
#              without the barely identified coefficients (the screen, 4.7)
# Inference: Krinsky-Robb draws from the jackknife's variance (14.5, agreed by
# Max on 2026-12-06), of one model for its own measures, and for a comparison joint draws of both models
# from each expert's stacked moves, as December stacked the scores. A variance of
# fitted values, Var(x'beta) or Var(s_i), is too large by the noise of the
# coefficients: its estimate subtracts tr(S V), S the covariance of the
# regressors and V that of the coefficients (Kline, Saggio and Sølvsten 2020),
# and a draw, which adds the same noise once more, twice, so that the draws
# centre on the estimate (Claude's proposal, agreed by Max, 2026-12-01; rule (a)
# of 2026-12-05 in Claude's reading, agreed by Max on 2026-12-06, 14.6). The
# noise part of (a) is subtracted once in every draw, as a draw does not fit the
# characteristics again. The standard deviations and the MORs are reported as
# estimated (2026-12-02). The intervals are the 2.5th and 97.5th percentiles of
# the draws. Share (a), its noise part and (a) less it also get Efron's
# bias-corrected percentile interval (BC), as their draws lie off their
# estimates; 09 shows, for all their rows, the one of the two intervals that a
# coverage check at the estimates finds nearer 95% among the estimates whose
# interval is bounded, and marks a row that covers less than 90% there or whose
# draws lie almost all on one side of its estimate (Max, 2026-12-06, decisions
# 15.4 (b), 17.3 (b) to 17.5 (b); share_coverage()). The interval of a ratio
# of 09 is shown only where what it divides by lies more than 1.96 standard
# errors of its draws above 0, otherwise unbounded, as Fieller's interval
# would be: for (b') and the
# parts (Max, 2026-12-05, decisions 14.16.1 (b)), and for (a), its noise part
# and (a) less it, which 14.16.1 left to 14.13, by the rule agreed with it
# (Claude's reading, agreed by Max on 2026-12-05, decisions 14.17). The ratios
# of 08 need no such rule: a correlation stays between -1 and 1, and the ICC and
# the shares of the latent variance divide by a total that holds pi^2/3
# (Claude's reading, open). The mean and the standard deviation of each measure's draws
# are saved next to its interval, for the check file, which must not read them
# from an interval that the rule can make unbounded.

# The seed of the joint draws of two models, set right before them (project
# profile): new draws, never paired with a model's own
HETEROGENEITY_SEED <- 20261201

# Share (a), its noise part and (a) less it: the ratios whose draws lie off
# their estimates (14.13), with two intervals each, the percentile interval and
# Efron's bias-corrected one (BC), of which 09 shows the one that the coverage
# check finds nearer 95% (Max, 2026-12-06, decisions of 3 December, 15.4 (b)).
# The seed of that check's first simulated estimate; each one sets its own,
# this plus its number (project profile).
SHARE_MEASURES <- c("share_residual", "noise_part", "share_adjusted")
COVERAGE_SEED <- 20261206
# Below this coverage in the check, among the estimates where the interval is
# bounded, a row of these three is marked in the tables of 09, its coverage in
# the note (Max, 2026-12-06, decisions of 3 December, 17.4 (b))
LOW_COVERAGE <- 0.9

# The screen of barely identified coefficients (review of 3 December, 4.7): a
# standard error above this, or an estimate above this in absolute value, with
# the jackknife's standard error (14.9), for the 0/1 terms only (explained_measures())
SCREEN_SE <- 1.5
SCREEN_ESTIMATE <- 4

#' The covariance matrix of the random constants, with the reference outcome:
#' Sigma = L L', from the elements of L in theta, and a row and column of zeros
#' for the reference, in the order of the outcomes
#'
#' @param theta   the coefficients, named as in results$coefficients
#' @param results the results of the model
#' @return matrix, outcomes x outcomes
constants_covariance <- function(theta, results) {
  random_names <- results$random$name
  K_r <- length(random_names)
  L <- matrix(0, K_r, K_r)
  for (i in seq_len(K_r)) {
    for (j in seq_len(i)) {
      parameter <- paste0("chol.", random_names[j], ":", random_names[i])
      if (parameter %in% names(theta)) {
        L[i, j] <- theta[[parameter]]
      }
    }
  }
  Sigma <- L %*% t(L)
  outcomes <- results$outcomes
  Sigma_full <- matrix(0, length(outcomes), length(outcomes),
                       dimnames = list(outcomes, outcomes))
  Sigma_full[results$random$technology, results$random$technology] <- Sigma
  Sigma_full
}

#' Every pair of outcomes once: technology_1 after technology_2 in the order of
#' the outcomes, so that the reference, the first outcome, is always
#' technology_2. a and b are the positions.
outcome_pairs <- function(outcomes) {
  pairs <- tibble()
  for (a in seq_along(outcomes)) {
    for (b in seq_len(a - 1)) {
      pairs <- bind_rows(pairs, tibble(a = a, b = b, technology_1 = outcomes[a],
                                       technology_2 = outcomes[b]))
    }
  }
  pairs
}

#' The names of the elements of L of a model, "chol.<column>:<row>", in the
#' order of the rows and, within a row, of the columns
#'
#' @param results the results of the model
#' @return character vector, the elements that results$coefficients holds
l_elements <- function(results) {
  random_names <- results$random$name
  elements <- c()
  for (i in seq_along(random_names)) {
    for (j in seq_len(i)) {
      elements <- c(elements, paste0("chol.", random_names[j], ":", random_names[i]))
    }
  }
  elements[elements %in% names(results$coefficients)]
}

#' The variance of the taste for each pair of options, Var(eta_a - eta_b), for
#' many values of L at once, as constants_covariance() gives it for one: the
#' sum over the columns j of L of (sum over the rows i of c_i L_ij)^2, c the
#' pair's +1 for its first option and -1 for its second (the reference has no
#' random constant), so that every value takes a few products of matrices
#'
#' @param L_values matrix: rows the values, columns the elements of L of the
#'                 model, named as in results$coefficients
#' @param results  the results of the model
#' @param pairs    outcome_pairs() of the model's outcomes
#' @return matrix: rows of L_values x pairs
pair_variances <- function(L_values, results, pairs) {
  random_names <- results$random$name
  random_outcomes <- results$random$technology
  K_r <- length(random_names)
  signs <- matrix(0, K_r, nrow(pairs))
  for (m in seq_len(nrow(pairs))) {
    signs[random_outcomes == pairs$technology_1[m], m] <- 1
    signs[random_outcomes == pairs$technology_2[m], m] <- -1
  }
  variances <- matrix(0, nrow(L_values), nrow(pairs))
  for (j in seq_len(K_r)) {
    # W: the sign of each element of column j of L in each pair
    W <- matrix(0, ncol(L_values), nrow(pairs))
    for (i in j:K_r) {
      position <- match(paste0("chol.", random_names[j], ":", random_names[i]),
                        colnames(L_values))
      if (!is.na(position)) {
        W[position, ] <- signs[i, ]
      }
    }
    variances <- variances + (L_values %*% W)^2
  }
  variances
}

#' The houses of the design: every combination of the levels inside it, coded as
#' the models code them (code_attributes()), one row per house
#'
#' @return matrix, 128 houses x the terms of the house (ATTRIBUTE_TERMS and
#'   YEAR_X_DEMAND)
design_houses <- function() {
  # expand.grid(): every combination of the levels, one column per attribute
  combinations <- expand.grid(split(DESIGN_LEVELS$level, DESIGN_LEVELS$attribute),
                              stringsAsFactors = FALSE)
  combinations <- combinations[is_in_design(combinations), ]
  houses <- code_attributes(as_tibble(combinations))
  as.matrix(houses[, c(ATTRIBUTE_TERMS, YEAR_X_DEMAND)])
}

#' The terms a larger model adds, per expert: their value in each outcome's row
#' less that in the reference's row, the shift they give the expert's taste
#'
#' @param model         the larger model, from model.rds
#' @param results_small the results of the smaller model
#' @param results_large the results of the larger model
#' @return list: experts (resp_uid), added (the coefficients the larger model
#'   adds), contrasts (by outcome: experts x added; all 0 for the reference)
expert_contrasts <- function(model, results_small, results_large) {
  # One row per decision x alternative; model.matrix(): one column per
  # coefficient that is not an element of L
  X_long <- model.matrix(model)
  # idx(): the index of the model's data, the decision (chid), the alternative
  # and the expert of each row (package dfidx, which mlogit uses)
  index <- idx(model)
  expert <- as.character(index$resp_uid)
  alternative <- as.character(index$alternative)
  decision <- as.character(index$chid)
  reference <- results_large$reference
  added <- setdiff(colnames(X_long), names(results_small$coefficients))
  if (length(added) == 0) {
    stop("The larger model adds no term to the smaller")
  }
  # The added terms must be the expert's, the same in all of an expert's
  # decisions: each row against the first row of its expert and alternative.
  # match(): the position of the first equal key.
  key <- paste(expert, alternative, sep = "|")
  first_row <- match(key, key)
  differs <- abs(X_long[, added, drop = FALSE] -
                   X_long[first_row, added, drop = FALSE]) > 1e-12
  if (any(differs)) {
    stop("The terms the larger model adds must be the same in all of an ",
         "expert's decisions; these vary: ",
         paste(added[colSums(differs) > 0], collapse = ", "))
  }
  # The added terms in each expert's first decision
  experts <- unique(expert)
  first_decision <- decision[match(experts, expert)]
  is_first <- decision %in% first_decision
  reference_rows <- which(is_first & alternative == reference)
  reference_rows <- reference_rows[match(experts, expert[reference_rows])]
  contrasts <- list()
  for (outcome in results_large$outcomes) {
    rows <- which(is_first & alternative == outcome)
    rows <- rows[match(experts, expert[rows])]
    contrasts[[outcome]] <- X_long[rows, added, drop = FALSE] -
      X_long[reference_rows, added, drop = FALSE]
    rownames(contrasts[[outcome]]) <- NULL
  }
  list(experts = experts, added = added, contrasts = contrasts)
}

#' The block of the paper (CHARACTERISTIC_BLOCKS) and the characteristic of each
#' coefficient a larger model adds
#'
#' @param added    the names of the added coefficients
#' @param outcomes the outcomes of the model
#' @param arm_name "fw" or "nofw", for the fuels of the generic terms
#' @return tibble: parameter, column, characteristic, block
added_blocks <- function(added, outcomes, arm_name) {
  # Every name a coefficient of a characteristic can have, with its term and
  # its characteristic: "<term>:<option>", or the term itself for the terms
  # with one coefficient for all options, which belong to the prices and the
  # expectations (generic_terms())
  characteristic_terms <- c(CHARACTERISTIC_TERMS, generic_terms(arm_name))
  known <- tibble()
  for (characteristic in names(characteristic_terms)) {
    for (column in characteristic_terms[[characteristic]]) {
      known <- bind_rows(known, tibble(
        parameter = c(column, paste0(column, ":", outcomes)),
        column = column,
        characteristic = characteristic
      ))
    }
  }
  k <- match(added, known$parameter)
  if (anyNA(k)) {
    stop("No characteristic in CHARACTERISTIC_TERMS or generic_terms() for ",
         paste(added[is.na(k)], collapse = ", "))
  }
  tibble(parameter = added, column = known$column[k],
         characteristic = known$characteristic[k],
         block = unname(CHARACTERISTIC_BLOCKS[known$characteristic[k]]))
}

#' The measures of how much the experts differ, for one model: at the estimate,
#' with percentile intervals over its Krinsky-Robb draws
#'
#' @param results    the results of the model, with the jackknife's variance
#'                   and draws (jackknife_results())
#' @param houses     design_houses()
#' @param model_name the fit, for the rows
#' @param vcov_check the sandwich's covariance matrix of the same fit
#'                   (results.rds), for the check of 14.5; NULL: no check
#' @return list: measures (tibble: model, measure, technology_1, technology_2 (the
#'   reference for a technology against it; for the shares of the options,
#'   share_median, share_average and share_difference over the houses of the
#'   design, and the same with the suffix _reference at the reference house, the
#'   option and the reference, also for the heat pump's own share), estimate,
#'   ci_low, ci_high,
#'   and draw_mean and draw_sd, the mean and the standard deviation of the draws),
#'   draws (draws x measures, for the tests), sandwich_check (tibble: model,
#'   technology_1, technology_2, var_house_jackknife and var_house_sandwich,
#'   the house's variance at the estimate with its correction from each
#'   variance; no rows without vcov_check)
spread_measures <- function(results, houses, model_name, vcov_check = NULL) {
  # 1. What the measures need --------------------------------------------------
  outcomes <- results$outcomes
  reference <- results$reference
  technologies <- setdiff(outcomes, reference)
  pairs <- outcome_pairs(outcomes)
  z_75 <- qnorm(0.75)
  noise <- pi^2 / 3
  # The terms of the house that the model has: every attribute, and the term
  # for a house built in 2000 at 70 kWh where the model has it (not the fits
  # *_without_yd)
  has_term <- c()
  for (term in colnames(houses)) {
    has_term[term] <- all(paste0(term, ":", technologies) %in% names(results$coefficients))
  }
  if (!all(has_term[ATTRIBUTE_TERMS])) {
    stop("Model ", model_name, " lacks attributes of the house: ",
         paste(ATTRIBUTE_TERMS[!has_term[ATTRIBUTE_TERMS]], collapse = ", "))
  }
  houses <- houses[, has_term, drop = FALSE]
  # The reference house, every attribute at its reference level
  # (reference_vignette()), coded as the models code it, in the columns of the
  # houses: the shares of the options there (Max, 2026-12-09)
  reference_state <- as_tibble(reference_vignette())
  reference_coded <- code_attributes(reference_state)
  reference_house <- as.matrix(reference_coded[, colnames(houses)])
  # Each technology's coefficients of the house, and the noise they add to the
  # variance of x'beta over the houses: tr(S V), S the covariance of the houses'
  # columns, with equal weights as the design draws every house equally often.
  # scale(scale = FALSE): each column less its mean. crossprod(A): t(A) %*% A.
  S_houses <- crossprod(scale(houses, scale = FALSE)) / nrow(houses)
  house_parameters <- list()
  correction <- c()
  correction_check <- c()
  for (technology in technologies) {
    parameters <- paste0(colnames(houses), ":", technology)
    if (!all(parameters %in% names(results$coefficients))) {
      stop("Model ", model_name, " lacks terms of the house for ", technology)
    }
    house_parameters[[technology]] <- parameters
    correction[technology] <- sum(diag(
      S_houses %*% results$vcov[parameters, parameters, drop = FALSE]
    ))
    if (!is.null(vcov_check)) {
      correction_check[technology] <- sum(diag(
        S_houses %*% vcov_check[parameters, parameters, drop = FALSE]
      ))
    }
  }
  # The shares of the options over the houses of the design (Max, 2026-12-07):
  # with every taste at its median, 0, and averaged over the tastes a = L z, z
  # standard normal, the same draws at the estimate and in every Krinsky-Robb
  # draw, so that the interval holds the uncertainty of the coefficients only.
  # The elements of L as constants_covariance() places them.
  constant_names <- paste0("(Intercept):", technologies)
  if (!all(constant_names %in% names(results$coefficients))) {
    stop("Model ", model_name, " lacks the constant of a technology: the shares of ",
         "the options need one set of constants")
  }
  random_column <- match(technologies, results$random$technology)
  K_r <- nrow(results$random)
  l_rows <- c()
  l_columns <- c()
  l_parameters <- c()
  for (i in seq_len(K_r)) {
    for (j in seq_len(i)) {
      parameter <- paste0("chol.", results$random$name[j], ":", results$random$name[i])
      if (parameter %in% names(results$coefficients)) {
        l_rows <- c(l_rows, i)
        l_columns <- c(l_columns, j)
        l_parameters <- c(l_parameters, parameter)
      }
    }
  }
  # The draws z: Halton draws as compute_ames() makes them for the effects, one
  # prime per random constant. mlogit:::halton(): a Halton sequence, here
  # without its first 100 elements; qnorm(): from uniform to standard normal.
  taste_draws <- matrix(NA_real_, N_DRAWS_PREDICTION, K_r)
  for (k in seq_len(K_r)) {
    taste_draws[, k] <- qnorm(mlogit:::halton(HALTON_PRIMES[k], N_DRAWS_PREDICTION, 100))
  }
  # The estimation error in the variance of each pair of tastes, to first order:
  # with Sigma = L L' that variance is the sum over the columns k of L of
  # (L_ak - L_bk)^2, so it is too large by the sum of Var(L_ak - L_bk). Kept as
  # a check, not taken off (2026-12-02). L[row, k] is "chol.<name k>:<name row>".
  random_names <- results$random$name
  random_row <- match(outcomes, results$random$technology)
  pair_error <- numeric(nrow(pairs))
  for (m in seq_len(nrow(pairs))) {
    for (k in seq_along(random_names)) {
      weights <- c()
      if (!is.na(random_row[pairs$a[m]]) && k <= random_row[pairs$a[m]]) {
        weights[paste0("chol.", random_names[k], ":",
                       random_names[random_row[pairs$a[m]]])] <- 1
      }
      if (!is.na(random_row[pairs$b[m]]) && k <= random_row[pairs$b[m]]) {
        weights[paste0("chol.", random_names[k], ":",
                       random_names[random_row[pairs$b[m]]])] <- -1
      }
      weights <- weights[names(weights) %in% names(results$coefficients)]
      if (length(weights) > 0) {
        V_elements <- results$vcov[names(weights), names(weights), drop = FALSE]
        pair_error[m] <- pair_error[m] + as.numeric(t(weights) %*% V_elements %*% weights)
      }
    }
  }

  # 2. Every measure at one value of the coefficients --------------------------
  # times_noise: how often the noise is subtracted from Var(x'beta), once at the
  # estimate and twice in a draw. The names: measure|technology_1|technology_2.
  measures_at <- function(theta, times_noise) {
    Sigma <- constants_covariance(theta, results)
    values <- c()
    for (technology in technologies) {
      variance <- Sigma[technology, technology]
      fitted <- as.numeric(houses %*% theta[house_parameters[[technology]]])
      var_house <- mean((fitted - mean(fitted))^2) -
        times_noise * correction[[technology]]
      total <- var_house + variance + noise
      key <- paste0("|", technology, "|", reference)
      values[paste0("sd", key)] <- sqrt(variance)
      values[paste0("mor", key)] <- exp(sqrt(2) * z_75 * sqrt(variance))
      values[paste0("icc", key)] <- variance / (variance + noise)
      values[paste0("var_house", key)] <- var_house
      values[paste0("share_house", key)] <- var_house / total
      values[paste0("share_expert", key)] <- variance / total
      values[paste0("share_noise", key)] <- noise / total
      # The odds ratio of each change of the house against the reference
      # vignette, as one expert sees it
      for (term in colnames(houses)) {
        values[paste0("or_", term, key)] <- exp(theta[[paste0(term, ":", technology)]])
      }
      # The comparison of fig_mor_heat_demand with an interval of its own (Max,
      # 2026-12-14, decisions of 3 December, 37.8 (b), Claude's recommendation):
      # the median odds ratio over the odds ratio of the reference house at 200
      # against 120 kWh/m², taken as its distance from 1 (the ratio or its
      # inverse, whichever is at least 1), as the figure compares the two on a
      # logarithmic axis. Above 1: two experts at the same house differ more
      # than one expert's odds move between the two houses. It is exp of the
      # log median odds ratio less the absolute log odds ratio.
      or_200 <- values[[paste0("or_demand_200", key)]]
      values[paste0("mor_over_demand_200", key)] <- values[[paste0("mor", key)]] /
        max(or_200, 1 / or_200)
    }
    for (m in seq_len(nrow(pairs))) {
      a <- pairs$a[m]
      b <- pairs$b[m]
      pair_variance <- Sigma[a, a] + Sigma[b, b] - 2 * Sigma[a, b]
      pair_sd <- sqrt(max(pair_variance, 0))
      key <- paste0("|", outcomes[a], "|", outcomes[b])
      values[paste0("pair_sd", key)] <- pair_sd
      values[paste0("pair_mor", key)] <- exp(sqrt(2) * z_75 * pair_sd)
      # The correlation of two tastes against the heat pump; none with the
      # reference, whose taste is 0
      if (outcomes[b] != reference) {
        values[paste0("correlation", key)] <- Sigma[a, b] / sqrt(Sigma[a, a] * Sigma[b, b])
      }
    }
    # The shares of the options over the houses. exp_house: houses x
    # technologies, exp of the house's part and the constant, the heat pump's
    # utility being 0.
    exp_house <- matrix(NA_real_, nrow(houses), length(technologies))
    for (position in seq_along(technologies)) {
      technology <- technologies[position]
      exp_house[, position] <- exp(as.numeric(houses %*% theta[house_parameters[[technology]]]) +
                                     theta[[constant_names[position]]])
    }
    # (i) Every taste at its median, 0: the logit's shares at each house,
    # averaged over the houses
    denominator <- 1 + rowSums(exp_house)
    share_median <- c(mean(1 / denominator), colMeans(exp_house / denominator))
    # (ii) Averaged over the tastes. exp_taste: draws x technologies, exp(a).
    # The share of technology j is the mean over draws r and houses h of
    # exp(a_rj) exp_house[h, j] / (1 + sum_k exp(a_rk) exp_house[h, k]), which
    # takes two products of matrices. tcrossprod(A, B): A %*% t(B).
    L <- matrix(0, K_r, K_r)
    L[cbind(l_rows, l_columns)] <- theta[l_parameters]
    exp_taste <- exp(taste_draws %*% t(L))[, random_column, drop = FALSE]
    inverse_denominator <- 1 / (1 + tcrossprod(exp_taste, exp_house))
    share_average <- c(mean(inverse_denominator),
                       colMeans(exp_taste * (inverse_denominator %*% exp_house)) /
                         nrow(houses))
    # (iii) The same two shares at the reference house alone (Max, 2026-12-09).
    # exp_reference: exp of each technology's house part there and its constant
    exp_reference <- numeric(length(technologies))
    for (position in seq_along(technologies)) {
      technology <- technologies[position]
      exp_reference[position] <- exp(as.numeric(reference_house %*%
                                                  theta[house_parameters[[technology]]]) +
                                       theta[[constant_names[position]]])
    }
    reference_median <- c(1, exp_reference) / (1 + sum(exp_reference))
    # sweep(m, 2, v, "*"): multiplies each column of m by its element of v, here
    # each draw's exp(a) by the house's part; the product of a draws x
    # technologies matrix with a vector of one value per draw scales each row
    exp_reference_taste <- sweep(exp_taste, 2, exp_reference, "*")
    reference_inverse <- 1 / (1 + rowSums(exp_reference_taste))
    reference_average <- c(mean(reference_inverse),
                           colMeans(exp_reference_taste * reference_inverse))
    # (iv) How the experts' probabilities spread at the reference house (Max,
    # 2026-12-14, his supervisor's idea): each draw of the tastes is an expert,
    # and each option's probability over these experts has percentiles; their
    # mean is reference_average. The 10th to 90th percentile, in percentage
    # points as the figure shows it, is the width the text quotes. The 50th
    # percentile is the median expert's probability of that option, which is
    # not the share at the median taste (reference_median), where every taste
    # is 0 at once. probability: draws x options, the heat pump first.
    probability <- cbind(reference_inverse, exp_reference_taste * reference_inverse)
    probability_levels <- c(p10 = 0.10, p25 = 0.25, p50 = 0.50, p75 = 0.75,
                            p90 = 0.90)
    all_options <- c(reference, technologies)
    for (k in seq_along(all_options)) {
      key <- paste0("|", all_options[k], "|", reference)
      values[paste0("share_median", key)] <- share_median[k]
      values[paste0("share_average", key)] <- share_average[k]
      values[paste0("share_difference", key)] <- share_median[k] - share_average[k]
      values[paste0("share_median_reference", key)] <- reference_median[k]
      values[paste0("share_average_reference", key)] <- reference_average[k]
      values[paste0("share_difference_reference", key)] <- reference_median[k] -
        reference_average[k]
      percentiles <- quantile(probability[, k], probability_levels, names = FALSE)
      for (level in seq_along(probability_levels)) {
        values[paste0("prob_", names(probability_levels)[level], "_reference", key)] <-
          percentiles[level]
      }
      values[paste0("prob_range_reference", key)] <- 100 * (percentiles[5] -
                                                              percentiles[1])
    }
    values
  }

  # 3. At the estimate and in every draw ---------------------------------------
  estimate <- measures_at(results$coefficients, times_noise = 1)
  draws <- results$theta_draws
  colnames(draws) <- names(results$coefficients)
  draw_values <- matrix(NA_real_, nrow(draws), length(estimate),
                        dimnames = list(NULL, names(estimate)))
  for (s in seq_len(nrow(draws))) {
    draw_values[s, ] <- measures_at(draws[s, ], times_noise = 2)
  }

  # 4. One row per measure, and the check of each pair's variance --------------
  # str_split_fixed(): the parts of each name between the "|"
  parts <- str_split_fixed(names(estimate), fixed("|"), 3)
  measures <- tibble(
    model = model_name,
    measure = parts[, 1],
    technology_1 = parts[, 2],
    technology_2 = parts[, 3],
    estimate = unname(estimate),
    # apply(m, 2, f): f applied to each column, i.e. over the draws
    ci_low = unname(apply(draw_values, 2, quantile, probs = 0.025, na.rm = TRUE)),
    ci_high = unname(apply(draw_values, 2, quantile, probs = 0.975, na.rm = TRUE)),
    # colMeans(): the mean of each column
    draw_mean = unname(colMeans(draw_values)),
    draw_sd = unname(apply(draw_values, 2, sd))
  )
  pair_keys <- paste0("pair_sd|", outcomes[pairs$a], "|", outcomes[pairs$b])
  measures <- bind_rows(measures, tibble(
    model = model_name, measure = "variance_error_share",
    technology_1 = outcomes[pairs$a], technology_2 = outcomes[pairs$b],
    estimate = pair_error / estimate[pair_keys]^2,
    ci_low = NA_real_, ci_high = NA_real_, draw_mean = NA_real_, draw_sd = NA_real_
  ))

  # 5. The check of 14.5: the house's variance with the sandwich's correction --
  # The tables take the jackknife's variance for every draw and every
  # correction; the house's variance with its correction computed from the
  # sandwich's variance is a check, at the estimate only, in check_results.txt
  # and the econometrics report (Max, 2026-12-06, decisions of 3 December, 14.5)
  sandwich_check <- tibble()
  if (!is.null(vcov_check)) {
    for (technology in technologies) {
      fitted <- as.numeric(houses %*% results$coefficients[house_parameters[[technology]]])
      uncorrected <- mean((fitted - mean(fitted))^2)
      sandwich_check <- bind_rows(sandwich_check, tibble(
        model = model_name, technology_1 = technology, technology_2 = reference,
        var_house_jackknife = uncorrected - correction[[technology]],
        var_house_sandwich = uncorrected - correction_check[[technology]]
      ))
    }
  }
  list(measures = measures, draws = draw_values, sandwich_check = sandwich_check)
}

# The correction of expert_spread_measures(): the expected changes of Q17, one
# answer in three dummies, which the correction treats as one group
EXPECTATION_COLUMNS <- c("expects_rise", "expects_rise_large", "expects_fall")

#' How far apart the advice would be if the experts differed only in their
#' characteristics, from Model 2, and each option's share with every residual
#' taste at its median (Max, 2026-12-15, ToDos/walkthrough_plan_261214.md,
#' section 11, with Claude's recommendations, the second step of the correction
#' among them, agreed by Max the same day, section 11.1)
#'
#' Each expert of the sample keeps the characteristics they answered: the shift
#' s_ij that the added terms give their taste for option j against the heat
#' pump (expert_contrasts()). Their residual taste a_i is drawn from the
#' model's normal distribution, by Halton draws, the same in every Krinsky-Robb
#' draw: N_DRAWS_EXPERT draws common to all experts for each expert's own
#' average, so that the simulation error does not spread the experts, and a
#' block of N_DRAWS_EXPERT_POOLED draws per expert where the experts are
#' averaged or pooled.
#'   share_median(_reference)   each option's share with every residual taste
#'                              at 0, averaged over the experts, over the 128
#'                              houses (each with equal weight) or at the
#'                              reference house
#'   share_average(_reference)  averaged over the residual tastes too, over the
#'                              houses with each expert's own block of draws
#'   share_difference(...)      the first less the second, as spread_measures()
#'   prob_p10 to prob_p90_reference, prob_range_reference: at the reference
#'                              house, each expert's probability averaged over
#'                              their own draws, the probability that an expert
#'                              with exactly these characteristics names the
#'                              option; its percentiles over the experts, and
#'                              the width from the 10th to the 90th in
#'                              percentage points. Its mean is
#'                              share_average_reference.
#' The correction. The shifts are fitted values: the estimation noise of the
#' coefficients spreads them further than the true ones (the noise part of
#' share (a)), and the rule of 14 December (decisions of 3 December, 37.13, Q8
#' (a)) takes that noise off where it can be much of a measure, the variances
#' of fitted values. So each group of coefficients that codes one answer (a
#' characteristic; of the prices and expectations the log price, the three
#' expected changes, and each blank of a fuel) has its part of the shift pulled
#' towards that part's mean over the experts, by
#' sqrt(max(0, 1 - k tr(S V) / Var)): Var the variance of the part over the
#' experts, S the covariance of its terms over the experts, V that of its
#' coefficients (the jackknife's), k = 1 at the estimate and 2 in a
#' Krinsky-Robb draw, which adds the noise once more (as 09's variance of the
#' shift, decisions 14.6). Per group, as the noise sits in the coefficients of
#' few experts, and one factor for the whole shift would also shrink the
#' well-measured ones. Then the deviations of the whole shift are scaled so that
#' their variance over the experts is the shift's variance less k times its
#' noise, the variance net of noise that explained_measures() takes for (b'), as
#' a group whose truth is 0 keeps about half its noise after the first step: the
#' groups set the shape, the whole shift the level. The residual covariance
#' matrix stays as estimated (the same rule), without the noise that the shifts
#' lose; R_paper/tests/test_expert_spread.R, section 6, measures what that noise
#' put back would change. Three limits, left as they are (Max, 2026-12-15,
#' section 11.1 of the plan): some noise stays in the width where the
#' truth is 0, as a variance cannot fall below 0 (the same test, sections 3 and
#' 5); the noise is taken off each shift against the heat pump, not off the
#' difference between two other options; and where one expert alone holds a
#' coefficient up, the jackknife's variance is 0 in that direction, so that too
#' little noise comes off there (check_results.R, section 19, says so; section
#' 7 of the test). Without the correction, for the check file:
#'   raw_share_median(_reference), raw_range_reference
#'   pooled_p10 to pooled_p90_reference, pooled_range_reference,
#'   pooled_average_reference: every draw of every expert pooled, Model 2's
#'                              whole spread, which should look like Model 1's
#'                              (prob_*_reference of spread_measures())
#'
#' @param results    the results of the larger model, with the jackknife's
#'                   variance and draws (jackknife_results())
#' @param contrasts  expert_contrasts() of the larger model against Model 1
#' @param blocks     added_blocks() of its added coefficients
#' @param houses     design_houses()
#' @param model_name the fit, for the rows
#' @param n_workers  the R sessions for the Krinsky-Robb draws
#' @param theta_rows, noise_times for the test only: a matrix of values of the
#'                   coefficients, one row each, and how often the noise is taken
#'                   off at each; returns the measures there (rows x measures)
#'                   in place of the list
#' @return list: measures (tibble: model, measure, technology_1, technology_2
#'   (the option and the reference), estimate, ci_low, ci_high (the percentile
#'   interval), draw_mean, draw_sd, below (the share of the draws below the
#'   estimate) and one_sided (fewer than 2.5% of the draws on one side of it,
#'   draw_intervals())), corrections (tibble, at the estimate: model,
#'   technology, group, variance, noise, factor), n_experts
expert_spread_measures <- function(results, contrasts, blocks, houses, model_name,
                                   n_workers = N_WORKERS, theta_rows = NULL,
                                   noise_times = NULL) {
  # 1. What the measures need --------------------------------------------------
  outcomes <- results$outcomes
  reference <- results$reference
  technologies <- setdiff(outcomes, reference)
  added <- contrasts$added
  if (!identical(blocks$parameter, added)) {
    stop("Model ", model_name, ": the blocks are not of the added coefficients")
  }
  n_experts <- length(contrasts$experts)
  # A 10th or 90th percentile has a tenth of the experts beyond it: at least
  # MIN_N, as check_results.R prints them (project profile, "Confidential data")
  if (n_experts < 10 * MIN_N) {
    stop("Model ", model_name, ": the 10th and the 90th percentile over ", n_experts,
         " experts would rest on fewer than ", MIN_N)
  }
  # The terms of the house the model has, the reference house, and each
  # technology's coefficients of the house, as spread_measures() takes them
  has_term <- c()
  for (term in colnames(houses)) {
    has_term[term] <- all(paste0(term, ":", technologies) %in% names(results$coefficients))
  }
  if (!all(has_term[ATTRIBUTE_TERMS])) {
    stop("Model ", model_name, " lacks attributes of the house")
  }
  houses <- houses[, has_term, drop = FALSE]
  reference_coded <- code_attributes(as_tibble(reference_vignette()))
  reference_house <- as.matrix(reference_coded[, colnames(houses)])
  house_parameters <- list()
  for (technology in technologies) {
    house_parameters[[technology]] <- paste0(colnames(houses), ":", technology)
  }
  constant_names <- paste0("(Intercept):", technologies)
  if (!all(unlist(house_parameters) %in% names(results$coefficients)) ||
      !all(constant_names %in% names(results$coefficients))) {
    stop("Model ", model_name, " lacks a term of the house or a constant")
  }
  # The groups of the correction, one answer each
  group <- blocks$characteristic
  group[blocks$column == "log_price"] <- "log_price"
  group[blocks$column %in% EXPECTATION_COLUMNS] <- "expectations"
  is_blank <- blocks$characteristic %in% c("prices", "expectations") &
    !blocks$column %in% c("log_price", EXPECTATION_COLUMNS)
  group[is_blank] <- blocks$column[is_blank]
  groups <- unique(group)
  # Per technology and group: the contrasts of its terms, and the noise of its
  # part of the shift, tr(S V). A group none of whose terms differs between the
  # experts in a technology's row moves no expert's shift there, and is left out.
  V_added <- results$vcov[added, added, drop = FALSE]
  correction_terms <- list()
  # And the noise of the whole shift of each technology, tr(S V) over all its
  # terms, as explained_measures() takes it for the pair with the heat pump
  noise_total <- c()
  for (technology in technologies) {
    S_all <- crossprod(scale(contrasts$contrasts[[technology]], scale = FALSE)) / n_experts
    noise_total[technology] <- sum(diag(S_all %*% V_added))
    correction_terms[[technology]] <- list()
    for (group_name in groups) {
      positions <- which(group == group_name)
      group_contrasts <- contrasts$contrasts[[technology]][, positions, drop = FALSE]
      # scale(scale = FALSE): each column less its mean; crossprod(A): t(A) %*% A
      S <- crossprod(scale(group_contrasts, scale = FALSE)) / n_experts
      if (all(S == 0)) {
        next
      }
      correction_terms[[technology]][[group_name]] <- list(
        positions = positions,
        contrasts = group_contrasts,
        noise = sum(diag(S %*% V_added[positions, positions, drop = FALSE]))
      )
    }
  }
  # The elements of L as constants_covariance() places them
  random_column <- match(technologies, results$random$technology)
  K_r <- nrow(results$random)
  l_rows <- c()
  l_columns <- c()
  l_parameters <- c()
  for (i in seq_len(K_r)) {
    for (j in seq_len(i)) {
      parameter <- paste0("chol.", results$random$name[j], ":", results$random$name[i])
      if (parameter %in% names(results$coefficients)) {
        l_rows <- c(l_rows, i)
        l_columns <- c(l_columns, j)
        l_parameters <- c(l_parameters, parameter)
      }
    }
  }
  # The draws of the residual tastes, Halton draws as spread_measures() makes
  # them: mlogit:::halton() without its first 100 elements, qnorm() from
  # uniform to standard normal. common_draws, the same for every expert, for
  # each expert's own average: with draws of their own, the simulation error
  # alone would spread the experts, 1 to 2 points at 50 draws on the synthetic
  # data although their truth is the same (a diagnostic of 2026-12-15, not
  # kept). pooled_draws, a block
  # of N_DRAWS_EXPERT_POOLED for each expert, as mlogit gives them in the
  # estimation, for the pooled box and the shares over the houses. Kept here,
  # as measures_at() runs in R sessions that do not know config.R.
  n_common <- N_DRAWS_EXPERT
  n_pooled <- N_DRAWS_EXPERT_POOLED
  common_draws <- matrix(NA_real_, n_common, K_r)
  pooled_draws <- matrix(NA_real_, n_experts * n_pooled, K_r)
  for (k in seq_len(K_r)) {
    common_draws[, k] <- qnorm(mlogit:::halton(HALTON_PRIMES[k], n_common, 100))
    pooled_draws[, k] <- qnorm(mlogit:::halton(HALTON_PRIMES[k], n_experts * n_pooled,
                                               100))
  }
  draw_expert <- rep(seq_len(n_experts), each = n_pooled)
  probability_levels <- c(p10 = 0.10, p25 = 0.25, p50 = 0.50, p75 = 0.75, p90 = 0.90)
  all_options <- c(reference, technologies)

  # 2. The shifts at one value of the coefficients ------------------------------
  # raw: experts x technologies, s_ij. corrected, in two steps: (1) each
  # group's part pulled towards its mean, by sqrt(max(0, 1 - k noise /
  # variance)), which sets the shape; (2) the deviations of the whole shift
  # from its mean scaled so that their variance is the shift's variance less
  # k times its noise (at least 0), which sets the level. Step (2), as a
  # group whose truth is 0 keeps about half of its noise after step (1) (the
  # mean of max(0, chi2(1) - 1) is 0.48, not 0); with it, the variance of the
  # corrected shift over the experts is the variance of the shift net of
  # noise that explained_measures() takes for (b'). Where step (1) leaves no
  # deviation, step (2) scales the raw ones. factor and variance: per
  # "<technology>|<group>"; scale_factor and variance_total, noise_total: per
  # technology.
  shifts_at <- function(theta, times_noise) {
    theta_added <- theta[added]
    raw <- matrix(0, n_experts, length(technologies))
    corrected <- matrix(0, n_experts, length(technologies))
    factors <- c()
    variances <- c()
    scale_factors <- c()
    variances_total <- c()
    for (position in seq_along(technologies)) {
      technology <- technologies[position]
      # The terms of no group: constant over the experts in this row
      in_group <- c()
      for (term in correction_terms[[technology]]) {
        in_group <- c(in_group, term$positions)
      }
      rest <- setdiff(seq_along(added), in_group)
      if (length(rest) > 0) {
        raw[, position] <- as.numeric(
          contrasts$contrasts[[technology]][, rest, drop = FALSE] %*% theta_added[rest]
        )
      }
      # Step (1): the deviation of each group's part from its mean, pulled in
      shrunk <- numeric(n_experts)
      for (group_name in names(correction_terms[[technology]])) {
        term <- correction_terms[[technology]][[group_name]]
        part <- as.numeric(term$contrasts %*% theta_added[term$positions])
        part_mean <- mean(part)
        variance <- mean((part - part_mean)^2)
        factor <- 1
        if (variance > 0) {
          factor <- sqrt(max(0, 1 - times_noise * term$noise / variance))
        }
        raw[, position] <- raw[, position] + part
        shrunk <- shrunk + factor * (part - part_mean)
        factors[paste0(technology, "|", group_name)] <- factor
        variances[paste0(technology, "|", group_name)] <- variance
      }
      # Step (2): the level, the variance of the shift less its noise
      raw_mean <- mean(raw[, position])
      variance_total <- mean((raw[, position] - raw_mean)^2)
      target <- max(0, variance_total - times_noise * noise_total[[technology]])
      if (mean(shrunk^2) == 0) {
        shrunk <- raw[, position] - raw_mean
      }
      scale_factor <- 0
      if (mean(shrunk^2) > 0) {
        scale_factor <- sqrt(target / mean(shrunk^2))
      }
      corrected[, position] <- raw_mean + scale_factor * shrunk
      scale_factors[technology] <- scale_factor
      variances_total[technology] <- variance_total
    }
    list(raw = raw, corrected = corrected, factors = factors, variances = variances,
         scale_factors = scale_factors, variances_total = variances_total)
  }

  # 3. Every measure at one value of the coefficients ---------------------------
  # The probabilities of the options, the heat pump first, from exp of each
  # technology's utility against the heat pump: rows x technologies
  probability_of <- function(exp_utility) {
    inverse <- 1 / (1 + rowSums(exp_utility))
    cbind(inverse, exp_utility * inverse)
  }
  # Each option's share over the houses, the heat pump first, for rows of exp
  # of the expert's part (the shift, with the residual taste or without):
  # the mean over the rows r and the houses h of g_rj e_hj / (1 + sum_k g_rk
  # e_hk), which takes two products of matrices, as in spread_measures().
  # tcrossprod(A, B): A %*% t(B).
  shares_over_houses <- function(exp_expert, exp_house) {
    inverse <- 1 / (1 + tcrossprod(exp_expert, exp_house))
    c(mean(inverse), colMeans(exp_expert * (inverse %*% exp_house)) / nrow(exp_house))
  }
  # Each expert's probabilities averaged over the same draws of the residual
  # tastes, the heat pump first: the mean over the draws r of e_ik t_rk / (1 +
  # sum_l e_il t_rl), e of the expert's part and t of the draw's, which takes
  # two products of matrices
  averages_over_tastes <- function(exp_expert, exp_taste) {
    inverse <- 1 / (1 + tcrossprod(exp_expert, exp_taste))
    cbind(rowMeans(inverse), exp_expert * (inverse %*% exp_taste) / nrow(exp_taste))
  }
  measures_at <- function(theta, times_noise) {
    shifts <- shifts_at(theta, times_noise)
    exp_house <- matrix(NA_real_, nrow(houses), length(technologies))
    exp_reference <- numeric(length(technologies))
    for (position in seq_along(technologies)) {
      technology <- technologies[position]
      parameters <- house_parameters[[technology]]
      constant <- theta[[constant_names[position]]]
      exp_house[, position] <- exp(as.numeric(houses %*% theta[parameters]) + constant)
      exp_reference[position] <- exp(as.numeric(reference_house %*% theta[parameters]) +
                                       constant)
    }
    L <- matrix(0, K_r, K_r)
    L[cbind(l_rows, l_columns)] <- theta[l_parameters]
    exp_common <- exp(common_draws %*% t(L))[, random_column, drop = FALSE]
    exp_pooled <- exp(pooled_draws %*% t(L))[, random_column, drop = FALSE]
    exp_shift <- exp(shifts$corrected)
    exp_shift_raw <- exp(shifts$raw)
    # (i) At the reference house. sweep(m, 2, v, "*"): each column of m times
    # its element of v.
    expert_reference <- sweep(exp_shift, 2, exp_reference, "*")
    expert_reference_raw <- sweep(exp_shift_raw, 2, exp_reference, "*")
    median_reference <- colMeans(probability_of(expert_reference))
    raw_median_reference <- colMeans(probability_of(expert_reference_raw))
    expert_probability <- averages_over_tastes(expert_reference, exp_common)
    expert_probability_raw <- averages_over_tastes(expert_reference_raw, exp_common)
    pooled_raw <- probability_of(exp_pooled * expert_reference_raw[draw_expert, , drop = FALSE])
    average_reference <- colMeans(expert_probability)
    # (ii) Over the houses
    median_houses <- shares_over_houses(exp_shift, exp_house)
    raw_median_houses <- shares_over_houses(exp_shift_raw, exp_house)
    average_houses <- shares_over_houses(
      exp_pooled * exp_shift[draw_expert, , drop = FALSE], exp_house
    )
    values <- c()
    for (k in seq_along(all_options)) {
      key <- paste0("|", all_options[k], "|", reference)
      values[paste0("share_median", key)] <- median_houses[k]
      values[paste0("share_average", key)] <- average_houses[k]
      values[paste0("share_difference", key)] <- median_houses[k] - average_houses[k]
      values[paste0("share_median_reference", key)] <- median_reference[k]
      values[paste0("share_average_reference", key)] <- average_reference[k]
      values[paste0("share_difference_reference", key)] <- median_reference[k] -
        average_reference[k]
      values[paste0("raw_share_median", key)] <- raw_median_houses[k]
      values[paste0("raw_share_median_reference", key)] <- raw_median_reference[k]
      percentiles <- quantile(expert_probability[, k], probability_levels, names = FALSE)
      raw_percentiles <- quantile(expert_probability_raw[, k], probability_levels,
                                  names = FALSE)
      pooled_percentiles <- quantile(pooled_raw[, k], probability_levels, names = FALSE)
      for (level in seq_along(probability_levels)) {
        level_name <- names(probability_levels)[level]
        values[paste0("prob_", level_name, "_reference", key)] <- percentiles[level]
        values[paste0("pooled_", level_name, "_reference", key)] <- pooled_percentiles[level]
      }
      values[paste0("prob_range_reference", key)] <- 100 * (percentiles[5] - percentiles[1])
      values[paste0("raw_range_reference", key)] <- 100 * (raw_percentiles[5] -
                                                             raw_percentiles[1])
      values[paste0("pooled_range_reference", key)] <- 100 * (pooled_percentiles[5] -
                                                                pooled_percentiles[1])
      values[paste0("pooled_average_reference", key)] <- mean(pooled_raw[, k])
    }
    values
  }

  # 4. At the estimate and in every draw ----------------------------------------
  # Every measure at many values of the coefficients, one row each, k times the
  # noise taken off in row k: in n_workers R sessions, each a consecutive chunk
  # of the rows, as compute_ames() splits its draws. The sessions start with
  # --vanilla, which measures_at() allows, as it needs base R only.
  values_at <- function(theta_rows, noise_times) {
    # force(): evaluated here, as the sessions do not know the caller's values
    force(noise_times)
    colnames(theta_rows) <- names(results$coefficients)
    values_of_rows <- function(rows) {
      first <- measures_at(theta_rows[rows[1], ], noise_times[rows[1]])
      values <- matrix(NA_real_, length(rows), length(first))
      values[1, ] <- first
      for (r in seq_along(rows)[-1]) {
        values[r, ] <- measures_at(theta_rows[rows[r], ], noise_times[rows[r]])
      }
      colnames(values) <- names(first)
      values
    }
    n_rows <- nrow(theta_rows)
    n_chunks <- min(n_workers, n_rows)
    rows_of_chunk <- split(seq_len(n_rows), ceiling(seq_len(n_rows) * n_chunks / n_rows))
    if (n_chunks > 1) {
      cluster <- parallel::makeCluster(n_chunks, rscript_args = "--vanilla")
      on.exit(parallel::stopCluster(cluster))
      # parLapply(): lapply on the sessions
      return(do.call(rbind, parallel::parLapply(cluster, rows_of_chunk, values_of_rows)))
    }
    values_of_rows(seq_len(n_rows))
  }
  # The test of the correction (R_paper/tests/test_expert_spread.R) asks for the
  # measures at values it plants
  if (!is.null(theta_rows)) {
    return(values_at(theta_rows, noise_times))
  }
  estimate <- measures_at(results$coefficients, times_noise = 1)
  draw_values <- values_at(results$theta_draws, rep(2, nrow(results$theta_draws)))
  if (!identical(colnames(draw_values), names(estimate))) {
    stop("The measures of the draws are not those of the estimate")
  }
  intervals <- draw_intervals(draw_values, estimate)
  # str_split_fixed(): the parts of each name between the "|"
  parts <- str_split_fixed(names(estimate), fixed("|"), 3)
  measures <- tibble(
    model = model_name,
    measure = parts[, 1],
    technology_1 = parts[, 2],
    technology_2 = parts[, 3],
    estimate = unname(estimate),
    ci_low = unname(intervals$percentile_low),
    ci_high = unname(intervals$percentile_high),
    draw_mean = unname(colMeans(draw_values)),
    # apply(m, 2, sd): the standard deviation of each column, over the draws
    draw_sd = unname(apply(draw_values, 2, sd)),
    below = unname(intervals$below),
    one_sided = unname(intervals$one_sided)
  )
  # The correction at the estimate, per technology and group (step (1)), and per
  # technology for the whole shift (step (2), group "whole shift")
  at_estimate <- shifts_at(results$coefficients, times_noise = 1)
  keys <- str_split_fixed(names(at_estimate$factors), fixed("|"), 2)
  noises <- c()
  for (k in seq_len(nrow(keys))) {
    noises[k] <- correction_terms[[keys[k, 1]]][[keys[k, 2]]]$noise
  }
  corrections <- bind_rows(
    tibble(model = model_name, technology = keys[, 1], group = keys[, 2],
           variance = unname(at_estimate$variances), noise = noises,
           factor = unname(at_estimate$factors)),
    tibble(model = model_name, technology = technologies, group = "whole shift",
           variance = unname(at_estimate$variances_total[technologies]),
           noise = unname(noise_total[technologies]),
           factor = unname(at_estimate$scale_factors[technologies]))
  )
  list(measures = measures, corrections = corrections, n_experts = n_experts)
}

#' The two 95% intervals of each column of draws: the percentile interval, and
#' Efron's bias-corrected percentile interval (BC; Efron 1982), whose levels
#' Phi(2 z0 - 1.96) and Phi(2 z0 + 1.96) move with z0, the normal quantile of
#' the share of the draws below the estimate. Where that share is one half the
#' two are the same; where more draws lie below, BC moves up. Both as
#' quantile(type = 7) computes them, from the sorted draws.
#'
#' Both intervals contain the estimate exactly where at least 2.5% of the draws
#' lie on each side of it (|z0| <= 1.96). Beyond that neither does, and BC rests
#' on the outermost draws. Such a column is marked one_sided and keeps its BC
#' interval: the draws lie almost all on one side of the estimate, a sign that
#' a variance is near 0, and no interval can be trusted there (Max, 2026-12-06,
#' decisions of 3 December, 17.5 (b); until then BC fell back on the percentile
#' interval there, which lies on the side of the draws, away from where BC's
#' correction puts the truth).
#'
#' @param draws     matrix: rows the draws, columns the quantities; no NA
#' @param estimates the estimate of each column
#' @return list: below (the share of the draws below the estimate, per column),
#'   percentile_low, percentile_high, bc_low, bc_high, one_sided (TRUE where
#'   fewer than 2.5% of the draws lie on one side of the estimate)
draw_intervals <- function(draws, estimates) {
  if (anyNA(draws) || anyNA(estimates)) {
    stop("draw_intervals(): a draw or an estimate is missing")
  }
  n <- nrow(draws)
  columns <- seq_len(ncol(draws))
  # apply(m, 2, sort): each column sorted; matrix() keeps one draw a matrix
  sorted <- matrix(apply(draws, 2, sort), nrow = n)
  # The value of each column at its level p, as quantile(type = 7): between the
  # sorted draws around 1 + (n - 1) p
  at_level <- function(levels) {
    h <- 1 + (n - 1) * levels
    lower <- floor(h)
    upper <- pmin(lower + 1, n)
    sorted[cbind(lower, columns)] +
      (h - lower) * (sorted[cbind(upper, columns)] - sorted[cbind(lower, columns)])
  }
  # sweep(draws, 2, estimates, "<"): TRUE where a draw lies below its column's
  # estimate. The share is kept half a draw from 0 and 1, where z0 would be
  # infinite.
  below <- colMeans(sweep(draws, 2, estimates, "<"))
  z0 <- qnorm(pmin(pmax(below, 0.5 / n), 1 - 0.5 / n))
  percentile_low <- at_level(rep(0.025, length(columns)))
  percentile_high <- at_level(rep(0.975, length(columns)))
  bc_low <- at_level(pnorm(2 * z0 + qnorm(0.025)))
  bc_high <- at_level(pnorm(2 * z0 + qnorm(0.975)))
  one_sided <- below < 0.025 | below > 0.975
  list(below = below, percentile_low = percentile_low, percentile_high = percentile_high,
       bc_low = bc_low, bc_high = bc_high, one_sided = one_sided)
}

#' How often the percentile interval and the BC interval of share (a), its
#' noise part and (a) less it cover their values at the estimates, taken as the
#' truth (Max, 2026-12-06, decisions of 3 December, 15.4 (b)). Each simulated
#' estimate of the elements of L of both models is drawn from their joint
#' normal with the jackknife's variance, and gets its own Krinsky-Robb draws
#' around it, as many as 09 draws around the estimate; both intervals are
#' computed on the same estimates and draws, so that they are compared in pairs,
#' and each estimate sets its own seed. Two coverages per method: among all
#' simulated estimates, an interval that the rule of the ratios leaves
#' unbounded covering; and among the estimates whose interval is bounded, by
#' which 09 chooses the method and marks a row (Max, 2026-12-06, decisions of 3
#' December, 17.3 (b) and 17.4 (b)), as the two methods are unbounded in the
#' same estimates and can be told apart only where they are bounded. The check
#' sees the curvature of the ratios, which moves their draws off the estimate;
#' it cannot see the simulation error of the fits, an L that is not normal, or
#' a variance that rests on a few experts.
#'
#' @param theta_hat     the estimates of both models, stacked as in
#'                      explained_measures()
#' @param V_joint       their joint covariance matrix, from the jackknife
#' @param results_small, results_large the two models' results
#' @param pairs         outcome_pairs() of the larger model's outcomes
#' @param noise_of_pair the noise of each pair, tr(S V_added)
#' @param n_estimates   the simulated estimates
#' @param n_draws       the draws around each
#' @return tibble: measure, technology_1, technology_2, truth, covered_percentile
#'   and covered_bc (the shares of the estimates whose interval covers, an
#'   unbounded one covering), bounded (the share with a bounded interval),
#'   bounded_covered_percentile and bounded_covered_bc (the shares that cover
#'   among the bounded estimates; NA where none is), one_sided (the share where
#'   the interval is bounded and fewer than 2.5% of the draws lie on one side of
#'   the estimate, draw_intervals()), below (the mean share of the draws below
#'   their estimate), n_estimates
share_coverage <- function(theta_hat, V_joint, results_small, results_large, pairs,
                           noise_of_pair, n_estimates, n_draws) {
  # 1. The elements of L of both models, their values and joint covariance ----
  names_small <- names(results_small$coefficients)
  names_large <- names(results_large$coefficients)
  L_small <- l_elements(results_small)
  L_large <- l_elements(results_large)
  positions <- c(match(L_small, names_small),
                 length(names_small) + match(L_large, names_large))
  in_small <- seq_along(L_small)
  in_large <- length(L_small) + seq_along(L_large)
  theta_L <- theta_hat[positions]
  V_L <- V_joint[positions, positions]
  # A root of V_L from its eigenvalues, as MASS::mvrnorm() draws: a value is
  # theta_L + root z, z standard normal
  eigen_V <- eigen(V_L, symmetric = TRUE)
  root <- eigen_V$vectors %*% diag(sqrt(pmax(eigen_V$values, 0)), length(theta_L))
  d <- length(theta_L)

  # The three ratios of every pair, for rows of values of L of both models:
  # values, rows x (measures x pairs), and var_small, Model 1's variance of each
  # pair, for the rule of the ratios
  share_values <- function(L_rows) {
    small <- L_rows[, in_small, drop = FALSE]
    large <- L_rows[, in_large, drop = FALSE]
    colnames(small) <- L_small
    colnames(large) <- L_large
    var_small <- pair_variances(small, results_small, pairs)
    var_large <- pair_variances(large, results_large, pairs)
    noise_part <- sweep(1 / var_small, 2, noise_of_pair, "*")
    list(values = cbind(1 - var_large / var_small, noise_part,
                        1 - var_large / var_small - noise_part),
         var_small = var_small)
  }

  # 2. The truth: the ratios at the estimates --------------------------------
  truth <- share_values(matrix(theta_L, nrow = 1))$values[1, ]

  # 3. The simulated estimates, each with its draws ---------------------------
  # Counted per row: the estimates whose interval covers, with an unbounded one
  # covering; those whose interval is bounded, and of these the ones that cover
  # (the coverage among the bounded estimates, by which 09 chooses and marks:
  # 17.3 (b), 17.4 (b)); those bounded where fewer than 2.5% of the draws lie on
  # one side of the estimate (draw_intervals())
  n_columns <- length(truth)
  covered_percentile <- numeric(n_columns)
  covered_bc <- numeric(n_columns)
  bounded_count <- numeric(n_columns)
  bounded_percentile <- numeric(n_columns)
  bounded_bc <- numeric(n_columns)
  one_sided_count <- numeric(n_columns)
  below_sum <- numeric(n_columns)
  for (r in seq_len(n_estimates)) {
    set.seed(COVERAGE_SEED + r)
    estimate <- theta_L + drop(root %*% rnorm(d))
    # sweep(m, 2, v, "+"): adds v to each row of m
    draws <- sweep(matrix(rnorm(n_draws * d), n_draws, d) %*% t(root), 2, estimate, "+")
    at_estimate <- share_values(matrix(estimate, nrow = 1))
    of_draws <- share_values(draws)
    intervals <- draw_intervals(of_draws$values, at_estimate$values[1, ])
    # The rule of the ratios: bounded only where Model 1's variance lies more
    # than 1.96 standard errors of its draws above 0; the same for the three
    # ratios of a pair
    bounded <- at_estimate$var_small[1, ] >
      qnorm(0.975) * apply(of_draws$var_small, 2, sd)
    bounded <- rep(bounded, length(SHARE_MEASURES))
    covers_percentile <- intervals$percentile_low <= truth & truth <= intervals$percentile_high
    covers_bc <- intervals$bc_low <= truth & truth <= intervals$bc_high
    covered_percentile <- covered_percentile + (!bounded | covers_percentile)
    covered_bc <- covered_bc + (!bounded | covers_bc)
    bounded_count <- bounded_count + bounded
    bounded_percentile <- bounded_percentile + (bounded & covers_percentile)
    bounded_bc <- bounded_bc + (bounded & covers_bc)
    # As explained_measures() marks it: only where the interval is bounded
    one_sided_count <- one_sided_count + (bounded & intervals$one_sided)
    below_sum <- below_sum + intervals$below
  }
  # Among the bounded estimates; NA where none is bounded
  among_bounded <- function(count) {
    share <- count / bounded_count
    share[bounded_count == 0] <- NA
    share
  }
  tibble(
    measure = rep(SHARE_MEASURES, each = nrow(pairs)),
    technology_1 = rep(pairs$technology_1, length(SHARE_MEASURES)),
    technology_2 = rep(pairs$technology_2, length(SHARE_MEASURES)),
    truth = truth,
    covered_percentile = covered_percentile / n_estimates,
    covered_bc = covered_bc / n_estimates,
    bounded = bounded_count / n_estimates,
    bounded_covered_percentile = among_bounded(bounded_percentile),
    bounded_covered_bc = among_bounded(bounded_bc),
    one_sided = one_sided_count / n_estimates,
    below = below_sum / n_estimates,
    n_estimates = n_estimates
  )
}

#' What the terms of a larger model predict of the spread of Model 1: share (a),
#' its noise part, (b'), and the parts of the predicted shift by characteristic
#' and by block, also without the barely identified coefficients
#'
#' @param results_small, results_large the two models' results with the
#'                                     jackknife's variance (jackknife_results())
#' @param moves_small, moves_large     their jackknife_moves.rds
#' @param contrasts                    expert_contrasts() of the larger model
#' @param blocks                       added_blocks() of the larger model
#' @param comparison                   "<smaller>_<larger>", for the rows
#' @param coverage_estimates           the simulated estimates of the coverage
#'                                     check of (a) and its two rows
#'                                     (share_coverage()); 0: no check
#' @param vcov_check                   the sandwich's covariance matrix of the
#'                                     larger model (results.rds), for the
#'                                     check of 14.5; NULL: no check
#' @return list: explained (comparison, measure, technology_1, technology_2,
#'   estimate, ci_low, ci_high (the percentile interval), draw_mean and draw_sd,
#'   the mean and the standard deviation of the draws, and for (a), its noise
#'   part and (a) less it below (the share of the draws below the estimate),
#'   bc_low and bc_high (the BC interval) and one_sided (TRUE where fewer than
#'   2.5% of the draws lie on one side of the estimate, draw_intervals(); FALSE
#'   where the interval is unbounded), NA for the other measures), parts
#'   (comparison, technology, kind (characteristic or block), name, screened
#'   (FALSE: every coefficient; TRUE: without the screened ones), estimate,
#'   ci_low, ci_high), screened (the coefficients the screen leaves out),
#'   joint_difference, n_draws, coverage (share_coverage(), with comparison; no
#'   rows without the check), draws (draws x pairs, for the tests: the
#'   corrected variances of the shift, with every coefficient and without the
#'   screened ones, each with its estimate, and the variances of the tastes in
#'   both models), sandwich_check (comparison, technology_1, technology_2, and
#'   at the estimate with the noise from the jackknife's and from the
#'   sandwich's variance: noise_part_*, share_adjusted_* and var_shift_*; no
#'   rows without vcov_check). The interval of a ratio is -Inf to Inf unless
#'   its denominator lies more than 1.96 standard errors of its draws above 0
#'   (14.16.1 (b); for (a) 14.17, agreed by Max on 2026-12-05).
explained_measures <- function(results_small, results_large, moves_small,
                               moves_large, contrasts, blocks, comparison,
                               coverage_estimates = 0, vcov_check = NULL) {
  # 1. The joint covariance matrix of both models' coefficients -----------------
  # Each expert's moves of both models side by side, in the order of the experts
  # of the contrasts and of the coefficients of each model:
  # (G - 1) / G sum_g d_g d_g', the jackknife of both models at once
  # setequal(): the same elements, in any order
  if (!setequal(moves_small$experts, moves_large$experts) ||
      !setequal(moves_large$experts, contrasts$experts)) {
    stop(comparison, ": the two models' moves and the contrasts are not of the ",
         "same experts")
  }
  names_small <- names(results_small$coefficients)
  names_large <- names(results_large$coefficients)
  K_s <- length(names_small)
  K_l <- length(names_large)
  stacked <- cbind(
    moves_small$moves[match(contrasts$experts, moves_small$experts), names_small,
                      drop = FALSE],
    moves_large$moves[match(contrasts$experts, moves_large$experts), names_large,
                      drop = FALSE]
  )
  G <- nrow(stacked)
  in_small <- seq_len(K_s)
  in_large <- K_s + seq_len(K_l)
  V_joint <- (G - 1) / G * crossprod(stacked)
  # Each diagonal block must be the model's own jackknife: otherwise the moves
  # are not those of the results, or the coefficients are not matched
  largest <- max(abs(results_small$vcov), abs(results_large$vcov))
  joint_difference <- max(
    abs(V_joint[in_small, in_small] - results_small$vcov[names_small, names_small]),
    abs(V_joint[in_large, in_large] - results_large$vcov[names_large, names_large])
  ) / largest
  if (joint_difference > 1e-6) {
    stop(comparison, ": the joint covariance matrix does not reproduce the ",
         "models' own (relative difference ", signif(joint_difference, 3), ")")
  }

  # 2. The estimate and the joint draws ----------------------------------------
  # Row 1 is the estimate, the others are the draws. The seed right here.
  n_draws <- results_large$n_draws_kr
  theta_hat <- c(unname(results_small$coefficients),
                 unname(results_large$coefficients))
  set.seed(HETEROGENEITY_SEED)
  joint_draws <- MASS::mvrnorm(n_draws, mu = theta_hat, Sigma = V_joint)
  theta_rows <- rbind(theta_hat, joint_draws)
  times_noise <- c(1, rep(2, n_draws))
  in_draws <- seq_len(n_draws) + 1

  # 3. The variance of every pair's tastes in both models, in every row ---------
  outcomes <- results_large$outcomes
  reference <- results_large$reference
  technologies <- setdiff(outcomes, reference)
  pairs <- outcome_pairs(outcomes)
  var_small <- matrix(NA_real_, nrow(theta_rows), nrow(pairs))
  var_large <- matrix(NA_real_, nrow(theta_rows), nrow(pairs))
  for (r in seq_len(nrow(theta_rows))) {
    # setNames(): the values, with these names
    Sigma_small <- constants_covariance(setNames(theta_rows[r, in_small], names_small),
                                        results_small)
    Sigma_large <- constants_covariance(setNames(theta_rows[r, in_large], names_large),
                                        results_large)
    # cbind(rows, columns): the cells at these positions
    var_small[r, ] <- Sigma_small[cbind(pairs$a, pairs$a)] +
      Sigma_small[cbind(pairs$b, pairs$b)] - 2 * Sigma_small[cbind(pairs$a, pairs$b)]
    var_large[r, ] <- Sigma_large[cbind(pairs$a, pairs$a)] +
      Sigma_large[cbind(pairs$b, pairs$b)] - 2 * Sigma_large[cbind(pairs$a, pairs$b)]
  }

  # 4. The screen: the added coefficients that are barely identified -----------
  added <- contrasts$added
  if (!setequal(added, blocks$parameter)) {
    stop(comparison, ": the blocks are not of the added coefficients")
  }
  # The thresholds are on the scale of a 0/1 term, so only those are screened: a
  # continuous term (the degree days per 1,000, age per 10 years, the log
  # price) has coefficients on the scale of its unit, and no thin cells
  # (independent check of 2026-12-05; Claude's reading, agreed by Max on
  # 2026-12-06, 14.10)
  se_added <- sqrt(diag(results_large$vcov))[added]
  estimate_added <- results_large$coefficients[added]
  continuous_columns <- c(unlist(CHARACTERISTIC_TERMS[CONTINUOUS_CHARACTERISTICS],
                                 use.names = FALSE), "log_price")
  is_dummy <- !blocks$column[match(added, blocks$parameter)] %in% continuous_columns
  screened <- added[is_dummy &
                      (se_added > SCREEN_SE | abs(estimate_added) > SCREEN_ESTIMATE)]

  # 5. The variance of the shift the added terms give each pair ----------------
  # theta' S theta for every row at once: rowSums((Theta S) * Theta). With the
  # screen, the screened coefficients count as 0 and their noise as none.
  theta_added <- theta_rows[, K_s + match(added, names_large), drop = FALSE]
  V_added <- results_large$vcov[added, added, drop = FALSE]
  keep <- !added %in% screened
  var_shift <- matrix(NA_real_, nrow(theta_rows), nrow(pairs))
  var_shift_screened <- matrix(NA_real_, nrow(theta_rows), nrow(pairs))
  noise_of_pair <- numeric(nrow(pairs))
  noise_of_pair_check <- rep(NA_real_, nrow(pairs))
  for (m in seq_len(nrow(pairs))) {
    contrast <- contrasts$contrasts[[pairs$technology_1[m]]] -
      contrasts$contrasts[[pairs$technology_2[m]]]
    S <- crossprod(scale(contrast, scale = FALSE)) / nrow(contrast)
    noise_of_pair[m] <- sum(diag(S %*% V_added))
    if (!is.null(vcov_check)) {
      noise_of_pair_check[m] <- sum(diag(S %*% vcov_check[added, added, drop = FALSE]))
    }
    var_shift[, m] <- rowSums((theta_added %*% S) * theta_added) -
      times_noise * noise_of_pair[m]
    S_kept <- S[keep, keep, drop = FALSE]
    theta_kept <- theta_added[, keep, drop = FALSE]
    var_shift_screened[, m] <- rowSums((theta_kept %*% S_kept) * theta_kept) -
      times_noise * sum(diag(S_kept %*% V_added[keep, keep, drop = FALSE]))
  }

  # 6. The shares, per pair ------------------------------------------------------
  # The noise part of (a) is the same in every row but for its denominator.
  # sweep(m, 2, v, "*"): multiplies each column of m by its element of v
  noise_part <- sweep(1 / var_small, 2, noise_of_pair, "*")
  columns <- list(
    var_smaller = var_small,
    var_larger = var_large,
    var_shift = var_shift,
    share_residual = 1 - var_large / var_small,
    noise_part = noise_part,
    share_adjusted = 1 - var_large / var_small - noise_part,
    share_within = var_shift / (var_shift + var_large)
  )
  # What each ratio divides by: share (a), its noise part and (a) less it by
  # Model 1's variance, (b') by the shift's variance plus the larger model's.
  # A ratio's interval only where its denominator lies more than 1.96 standard
  # errors of its draws above 0; otherwise unbounded, -Inf and Inf, as
  # Fieller's interval would be (Max, 2026-12-05, decisions 14.16.1 (b), for
  # (b'); for (a) and its two rows, which 14.16.1 left to 14.13, Claude's
  # reading of the rule agreed with it, agreed by Max on 2026-12-05, 14.17)
  denominators <- list(
    share_residual = var_small,
    noise_part = var_small,
    share_adjusted = var_small,
    share_within = var_shift + var_large
  )
  # (a), its noise part and (a) less it also get Efron's bias-corrected
  # interval and the share of their draws below the estimate, as their draws lie
  # off it (Max, 2026-12-06, decisions of 3 December, 15.4 (b)); 09 shows the
  # interval that the coverage check of step 8 finds nearer 95% among the
  # bounded estimates (17.3 (b))
  explained <- tibble()
  for (measure in names(columns)) {
    values <- columns[[measure]]
    ci_low <- apply(values[in_draws, , drop = FALSE], 2, quantile,
                    probs = 0.025, na.rm = TRUE)
    ci_high <- apply(values[in_draws, , drop = FALSE], 2, quantile,
                     probs = 0.975, na.rm = TRUE)
    below <- rep(NA_real_, nrow(pairs))
    bc_low <- rep(NA_real_, nrow(pairs))
    bc_high <- rep(NA_real_, nrow(pairs))
    one_sided <- rep(NA, nrow(pairs))
    if (measure %in% SHARE_MEASURES) {
      intervals <- draw_intervals(values[in_draws, , drop = FALSE], values[1, ])
      below <- intervals$below
      bc_low <- intervals$bc_low
      bc_high <- intervals$bc_high
      one_sided <- intervals$one_sided
    }
    if (measure %in% names(denominators)) {
      denominator <- denominators[[measure]]
      # apply(m, 2, sd): the standard deviation of each column, over the draws
      bounded <- denominator[1, ] >
        qnorm(0.975) * apply(denominator[in_draws, , drop = FALSE], 2, sd)
      ci_low[!bounded] <- -Inf
      ci_high[!bounded] <- Inf
      bc_low[!bounded & measure %in% SHARE_MEASURES] <- -Inf
      bc_high[!bounded & measure %in% SHARE_MEASURES] <- Inf
      # An unbounded row shows "unbounded", not the percentile interval, so
      # one_sided marks only rows with an interval (r-reviewer of 2026-12-06)
      one_sided[!bounded & measure %in% SHARE_MEASURES] <- FALSE
    }
    explained <- bind_rows(explained, tibble(
      comparison = comparison,
      measure = measure,
      technology_1 = pairs$technology_1,
      technology_2 = pairs$technology_2,
      estimate = values[1, ],
      ci_low = ci_low,
      ci_high = ci_high,
      draw_mean = colMeans(values[in_draws, , drop = FALSE]),
      draw_sd = apply(values[in_draws, , drop = FALSE], 2, sd),
      below = below,
      bc_low = bc_low,
      bc_high = bc_high,
      one_sided = one_sided
    ))
  }

  # 7. The parts of the shift, per technology against the heat pump ------------
  # Cov(c_k, s) = theta_k' (S theta)_k, less its part of the noise, for each
  # characteristic and each block, over the shift's variance: they add to 100%.
  # Once with every coefficient, once without the screened ones. Their
  # intervals only where the shift's variance lies more than 1.96 standard
  # errors of its draws above 0, as in step 6.
  parts <- tibble()
  for (technology in technologies) {
    m <- which(pairs$technology_1 == technology & pairs$technology_2 == reference)
    contrast <- contrasts$contrasts[[technology]]
    S <- crossprod(scale(contrast, scale = FALSE)) / nrow(contrast)
    for (is_screened in c(FALSE, TRUE)) {
      kept <- rep(TRUE, length(added))
      if (is_screened) {
        kept <- keep
      }
      S_kept <- S
      S_kept[!kept, ] <- 0
      S_kept[, !kept] <- 0
      theta_S <- theta_added %*% S_kept
      noise_by_column <- diag(S_kept %*% V_added)
      shift <- var_shift[, m]
      if (is_screened) {
        shift <- var_shift_screened[, m]
      }
      bounded <- shift[1] > qnorm(0.975) * sd(shift[in_draws])
      groups <- list(characteristic = blocks$characteristic, block = blocks$block)
      for (kind in names(groups)) {
        for (group_name in unique(groups[[kind]])) {
          own <- which(groups[[kind]] == group_name)
          part <- rowSums(theta_added[, own, drop = FALSE] * theta_S[, own, drop = FALSE]) -
            times_noise * sum(noise_by_column[own])
          share <- part / shift
          ci_low <- -Inf
          ci_high <- Inf
          if (bounded) {
            ci_low <- quantile(share[in_draws], 0.025, na.rm = TRUE, names = FALSE)
            ci_high <- quantile(share[in_draws], 0.975, na.rm = TRUE, names = FALSE)
          }
          parts <- bind_rows(parts, tibble(
            comparison = comparison, technology = technology, kind = kind,
            name = group_name, screened = is_screened,
            estimate = share[1],
            ci_low = ci_low,
            ci_high = ci_high
          ))
        }
      }
    }
  }

  # 8. The coverage check of (a) and its two rows ------------------------------
  # Both intervals at the estimates taken as the truth, from the same joint
  # covariance matrix and as many draws around each simulated estimate (Max,
  # 2026-12-06, decisions of 3 December, 15.4 (b); share_coverage())
  coverage <- tibble()
  if (coverage_estimates > 0) {
    coverage <- share_coverage(theta_hat, V_joint, results_small, results_large,
                               pairs, noise_of_pair, coverage_estimates, n_draws) %>%
      mutate(comparison = comparison)
  }

  # 9. The check of 14.5: the noise from the sandwich's variance ---------------
  # The tables take the jackknife's variance for every draw and every
  # correction; the noise part of (a), (a) less it and the variance of the
  # predicted shift with the noise computed from the larger model's sandwich
  # are a check, at the estimate only, in check_results.txt and the econometrics
  # report (Max, 2026-12-06, decisions of 3 December, 14.5). Row 1 of the rows
  # is the estimate, where the noise is taken off once.
  sandwich_check <- tibble()
  if (!is.null(vcov_check)) {
    uncorrected_shift <- var_shift[1, ] + noise_of_pair
    sandwich_check <- tibble(
      comparison = comparison,
      technology_1 = pairs$technology_1,
      technology_2 = pairs$technology_2,
      noise_part_jackknife = noise_of_pair / var_small[1, ],
      noise_part_sandwich = noise_of_pair_check / var_small[1, ],
      share_adjusted_jackknife = 1 - var_large[1, ] / var_small[1, ] -
        noise_of_pair / var_small[1, ],
      share_adjusted_sandwich = 1 - var_large[1, ] / var_small[1, ] -
        noise_of_pair_check / var_small[1, ],
      var_shift_jackknife = uncorrected_shift - noise_of_pair,
      var_shift_sandwich = uncorrected_shift - noise_of_pair_check
    )
  }

  list(explained = explained, parts = parts, screened = screened,
       joint_difference = joint_difference, n_draws = n_draws, coverage = coverage,
       sandwich_check = sandwich_check,
       draws = list(var_shift = var_shift[in_draws, , drop = FALSE],
                    var_shift_estimate = var_shift[1, ],
                    var_shift_screened = var_shift_screened[in_draws, , drop = FALSE],
                    var_shift_screened_estimate = var_shift_screened[1, ],
                    var_smaller = var_small[in_draws, , drop = FALSE],
                    var_larger = var_large[in_draws, , drop = FALSE]))
}
