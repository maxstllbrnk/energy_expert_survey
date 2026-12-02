################################################################################
# heterogeneity_measures.R — how much the experts differ (R1), and how much of
#                            it the terms of a larger model predict (R2), from
#                            the saved models of one estimation folder
# Inputs : <est_dir>/<model>/results.rds and scores.rds of every model compared,
#          and model.rds of each larger model. model.rds and scores.rds hold
#          data of the experts, so this runs where the estimation runs.
# Outputs: <est_dir>/heterogeneity/heterogeneity.rds and heterogeneity.xlsx,
#          aggregates only; R/run_output.R makes the exhibits from the .rds
# Checks : the larger model nests the smaller on the same sample; each expert's
#          scores belong to the saved results; the joint covariance matrix
#          reproduces each model's own; the terms the larger model adds are the
#          same in all of an expert's decisions; the data hold the design's houses
################################################################################
# The measures (heterogeneity note, sections 3 to 7; Max, 2026-11-26 to
# 2026-12-01). A model has random constants eta_i ~ N(0, Sigma): each expert's
# leaning toward each technology against the reference outcome, the heat pump.
#   sigma_j    the standard deviation of the leaning toward j
#   P90/P10    exp(2 z_0.9 sigma_j): the ratio of the odds of the experts at the
#              90th and at the 10th percentile of the leaning
#   MOR        exp(sqrt(2) z_0.75 sigma_j): the median ratio of the odds of two
#              experts drawn at random (Larsen and Merlo 2005). P90/P10 and the
#              MOR read the same sigma_j, so both are reported (Max, 2026-12-01)
#   ICC        sigma_j^2 / (sigma_j^2 + pi^2/3)
#   house      Var(x_v' beta_j) over the houses of the design, and the house MOR,
#              the median of exp|x_v' beta_j - x_w' beta_j| over every pair of
#              two houses, as estimated (below); with sigma_j^2 and pi^2/3, the
#              shares of the house, the expert and the noise (McKelvey and
#              Zavoina 1975)
#   demand OR  one expert's odds at a house built in 1970 with 200 kWh/m² (not
#              renovated) over those at the same house with 70 kWh/m² (fully
#              renovated), exp(b_200 - b_70): one feature of the house, the heat
#              demand, over its whole range in the design, next to the MOR (Max,
#              2026-12-02). Signed, with no correction for noise (Max,
#              2026-12-02): the estimate of a single contrast is unbiased for the
#              log odds ratio, whereas the house MOR takes absolute values, which
#              the noise inflates
#   pairs      the standard deviation, P90/P10 and MOR of every pair of outcomes
#              j, k, from Var(eta_j - eta_k) = sigma_j^2 + sigma_k^2 - 2 sigma_jk,
#              which does not depend on the reference; and the sum of the
#              variances over the pairs of technologies, the headline, and over
#              all pairs, (K+1) tr Sigma - 1' Sigma 1, "no recommendation"
#              included (Max, 2026-12-01)
# A comparison: a smaller model and a larger one that adds terms of the expert,
# on the same sample (R1 and the main model; the main model and a reference
# model). Per contrast (each technology against the reference, each pair of
# outcomes, and the sum over all pairs):
#   (a)  1 - Var_larger / Var_smaller, from the two models' constants
#   (b)  Var(s_i) / Var_smaller: s_i is the shift the added terms give expert i's
#        leaning in this contrast, its variance taken over the experts of the
#        sample
#   (b') Var(s_i) / (Var(s_i) + Var_larger), from the larger model alone
#   Shapley  each characteristic's part of Var(s_i): Cov(c_ik, s_i), c_ik the
#            shift from the characteristic's own terms (Fields 2003; Shorrocks
#            2013); per technology against the reference
#   PS       the probability of superiority of each term with one coefficient
#            per technology, in the larger model: Phi(gamma_jk u_k / (sqrt(2)
#            sigma_j)), u_k = 1 for a dummy, and for a continuous term (listed
#            in CONTINUOUS_COLUMNS) the distance from its 25th to its 75th
#            percentile over the completed questionnaires of both arms, as for
#            the AMEs (McGraw and Wong 1992)
# Inference: the Krinsky-Robb draws of a model for its own measures; for those
# that combine two models, draws from the joint sandwich over each expert's
# stacked scores of both models (post_estimation(), save_scores()). A variance of
# fitted values, of x'beta or of s_i, is inflated by the noise in the
# coefficients: its estimate subtracts tr(S V), S the covariance of the
# regressors and V that of the coefficients (Kline, Saggio and Sølvsten 2020).
# A draw adds the same noise once more, so each draw subtracts tr(S V) twice,
# and the draws centre on the estimate (Claude's proposal, agreed by Max,
# 2026-12-01). The MORs, the house MOR and the expert's, and the SDs of the
# constants are reported as estimated, as is usual, so that the house and the
# expert are compared alike; both MORs are somewhat too large by the estimation
# error. How much is kept as a check, not taken off: mor_house_bias, the mean of
# the log house MOR over the Krinsky-Robb draws less its value at the estimate
# (a parametric bootstrap), and variance_error_share, per pair of outcomes, the
# first-order estimation error in the variance of the pair's leanings as a
# share of it (Claude's proposal, agreed by Max, 2026-12-02). From 2026-12-01 to
# 2026-12-02 each pair of houses had (x_v - x_w)'V(x_v - x_w) taken off its
# square, with a floor at 0 (Max, 2026-12-01): a root of a corrected square is
# too small where the difference is large against its error, and the floor sets
# many pairs to 0, so in a simulation the median fell below the truth by more
# than the bias it removed. Every term the larger model adds counts among what
# explains, whether asked before or after the vignettes, the degree days
# included (Max, 2026-12-01).

# The answer that is no technology. The sums over pairs are given twice: over
# the pairs of technologies only, the headline, and over every pair of outcomes,
# "no recommendation" included (Max, 2026-12-01): "no recommendation" is no
# technology, and it also holds free text that could not be coded.
NO_RECOMMENDATION <- "Keine Empfehlung"

# The change of one feature of the house that the demand OR measures: the heat
# demand from 70 (from) to 200 kWh/m² (to), the terms of make_regressors()
# against 120 kWh/m², at a house built in 1970, where both levels exist (Max,
# 2026-12-02)
DEMAND_YARDSTICK <- c(from = "demand_70", to = "demand_200")

# The seed of the joint draws, set right before them (project profile). They are
# new draws of both models together, never paired with a model's own draws.
HETEROGENEITY_SEED <- 20261201

# Each characteristic's columns, as make_regressors() of the estimation scripts
# names them: one Shapley part each. The names as in RESEARCH_TERM_LABELS and
# REFERENCE_TERM_LABELS (labels.R). A column a model does not have is skipped (a
# candidate the rule of 95% left out, a fuel the arm does not price); a column a
# model adds that is not listed here stops heterogeneity_measures().
CHARACTERISTIC_COLUMNS <- list(
  profession = c("is_hvac", "is_sweep"),
  age = "expert_age_c",
  years_since_training = "years_since_training_c",
  education = "education_university",
  hp_course = "hp_course",
  own_heating = c("own_heat_pump", "own_renewable", "own_other_heating"),
  prices = c("log_price", "gas_price_na", "oil_price_na", "pellet_price_na",
             "hpelec_price_na", "dh_price_na"),
  expectations = c("expects_rise", "expects_rise_large", "expects_fall",
                   "gas_rise_na", "oil_rise_na", "pellet_rise_na",
                   "hpelec_rise_na", "dh_rise_na"),
  owner = "is_owner",
  employees = "log_employees_c",
  service_area = c("area_50km", "area_100km"),
  main_customers = "private_main_customer",
  carbon_price_heard = "heard_carbon_price",
  hdd = "hdd_c",
  bafa = "bafa_log_heat_pumps_c",
  preferences = c("tp_score_c", "risk_score_c"),
  views = c("barriers_renewable_c", "barriers_dh_c", "barriers_conventional_c",
            "criterion_technical", "criterion_future_proof")
)

# The continuous terms of the expert, by name: the probability of superiority
# compares their 25th and 75th percentile over the completed questionnaires of
# the three groups in both arms, from reference_values.rds, as the AMEs do
# (project profile, "Comparing terms on one scale"), in the units of
# make_regressors(): divided by `divisor` (age and the years since training in
# tens, degree days in thousands). reference_values holds the degree days apart
# from the other covariates. Every other term of the expert is 0/1 and compares
# 1 with 0; a term outside [0, 1] that is not listed here stops the script.
CONTINUOUS_COLUMNS <- tribble(
  ~column,                   ~variable,                ~divisor,
  "expert_age_c",            "age",                    10,
  "years_since_training_c",  "years_since_training",   10,
  "log_employees_c",         "log_employees",          1,
  "hdd_c",                   "hdd",                    1000,
  "tp_score_c",              "tp_score",               1,
  "risk_score_c",            "risk_score",             1,
  "barriers_renewable_c",    "barriers_renewable",     1,
  "barriers_dh_c",           "barriers_dh",            1,
  "barriers_conventional_c", "barriers_conventional",  1,
  "bafa_log_heat_pumps_c",   "bafa_log_heat_pumps",    1
)

#' The final R1 and main model of the run of December 2026: with year × demand
#' if, and only if, the pooled test of pass 1 rejects (README, "How models are
#' compared"). Read from the file of R/run_pooled_tests.R, as pass 2 of the
#' estimation scripts reads it, so that no verdict is written into the code.
#'
#' @param output_dir the output folder, OUTPUT_DIR
#' @return named character vector: r1, r2
final_models <- function(output_dir = OUTPUT_DIR) {
  pooled_file <- file.path(output_dir, "pooled_tests",
                           "pooled_tests_comparison_pass_1.rds")
  if (!file.exists(pooled_file)) {
    stop("The final models need the pooled test of pass 1: run pass 1 of both ",
         "grouped scripts, then R/run_pooled_tests.R")
  }
  pooled <- readRDS(pooled_file)
  test_year_x_demand <- pooled$tests %>%
    filter(smaller == "r2", larger == "r2_yd")
  if (nrow(test_year_x_demand) != 1) {
    stop("The pooled test of pass 1 has no test of r2 against r2_yd: ", pooled_file)
  }
  if (test_year_x_demand$rejects) {
    c(r1 = "r1_yd", r2 = "r2_yd")
  } else {
    c(r1 = "r1", r2 = "r2")
  }
}

#' The covariance matrix of the random constants, with the reference outcome:
#' Sigma = L L', from the elements of L in theta, and a row and column of zeros
#' for the reference, in the order of the outcomes
#'
#' @param theta   the coefficients, named as in results$coefficients
#' @param results the results of the model (post_estimation())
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

#' The houses of the design and the terms a larger model adds, from its data
#'
#' @param model         the larger model, from model.rds
#' @param results_small the results of the smaller model
#' @param results_large the results of the larger model
#' @return list: houses (one row per house of the design, one column per term
#'   with one coefficient per technology that varies within an expert, named
#'   without the technology), added (the names of the coefficients the larger
#'   model adds), contrasts (by outcome: experts x added, each term's value in the
#'   outcome's row less its value in the reference's row, all 0 for the
#'   reference), n_experts
heterogeneity_data <- function(model, results_small, results_large) {
  # (a) One row per decision x alternative, as in the likelihood
  # (prepare_likelihood()). model.matrix(): one column per coefficient that is not
  # an element of L.
  X_long <- model.matrix(model)
  index <- idx(model)
  expert <- as.character(index$resp_uid)
  alternative <- as.character(index$alternative)
  decision <- as.character(index$chid)
  reference <- results_large$reference
  technologies <- setdiff(results_large$outcomes, reference)

  # (b) Which columns vary within an expert: each row against the first row of
  # its expert and alternative. match(): the position of the first equal key.
  key <- paste(expert, alternative, sep = "|")
  first_row <- match(key, key)
  differs <- abs(X_long - X_long[first_row, , drop = FALSE]) > 1e-12
  varies <- colSums(differs) > 0
  added <- setdiff(colnames(X_long), names(results_small$coefficients))
  if (length(added) == 0) {
    stop("The larger model adds no term to the smaller")
  }
  if (any(varies[added])) {
    stop("The terms the larger model adds must be the expert's, the same in all ",
         "of an expert's decisions; these vary: ",
         paste(added[varies[added]], collapse = ", "))
  }

  # (c) The houses: the columns that vary within an expert. Each technology's
  # rows hold the same attributes, so the rows of the first technology give them,
  # one coefficient name per technology. endsWith(): whether each name ends with
  # the text. substr(): the name without ":<technology>". unique(): each house
  # once.
  house_columns <- colnames(X_long)[varies]
  first_columns <- house_columns[endsWith(house_columns,
                                          paste0(":", technologies[1]))]
  if (length(house_columns) != length(technologies) * length(first_columns)) {
    stop("A term that varies within an expert has one coefficient for all ",
         "technologies, which the houses cannot hold: ",
         paste(setdiff(house_columns, first_columns), collapse = ", "))
  }
  rows_first <- which(alternative == technologies[1])
  houses <- unique(X_long[rows_first, first_columns, drop = FALSE])
  colnames(houses) <- substr(first_columns, 1,
                             nchar(first_columns) - nchar(technologies[1]) - 1)
  rownames(houses) <- NULL
  # The design's houses: every combination of the levels inside the design.
  # expand.grid(): every combination, one column per attribute.
  combinations <- expand.grid(split(DESIGN_LEVELS$level, DESIGN_LEVELS$attribute),
                              stringsAsFactors = FALSE)
  n_design <- sum(is_in_design(combinations))
  if (nrow(houses) != n_design) {
    stop("The data hold ", nrow(houses), " different houses and the design ",
         n_design, ": a house nobody in the sample answered, or a term that ",
         "varies within an expert but is not an attribute of the house")
  }

  # (d) The added terms of each expert, in the expert's first decision: their
  # value in each outcome's row less that in the reference's row is the shift
  # they give the expert's leaning toward the outcome
  experts <- unique(expert)
  first_decision <- decision[match(experts, expert)]
  is_first <- decision %in% first_decision
  reference_rows <- which(is_first & alternative == reference)
  reference_rows <- reference_rows[match(experts, expert[reference_rows])]
  contrasts <- list()
  contrasts[[reference]] <- matrix(0, length(experts), length(added),
                                   dimnames = list(NULL, added))
  for (technology in technologies) {
    rows <- which(is_first & alternative == technology)
    rows <- rows[match(experts, expert[rows])]
    contrasts[[technology]] <- X_long[rows, added, drop = FALSE] -
      X_long[reference_rows, added, drop = FALSE]
    rownames(contrasts[[technology]]) <- NULL
  }
  list(houses = houses, added = added, contrasts = contrasts,
       n_experts = length(experts))
}

#' The measures of how much the experts differ, for one model: at the estimate,
#' with percentile intervals over its Krinsky-Robb draws
#'
#' @param results    the results of the model
#' @param houses     heterogeneity_data()$houses
#' @param model_name the model
#' @return tibble: model, measure, technology_1, technology_2 (the reference for
#'   a technology against it; NA for the sum over all pairs), estimate, ci_low,
#'   ci_high; the two diagnostics, mor_house_bias and variance_error_share, have
#'   NA for ci_low and ci_high
spread_measures <- function(results, houses, model_name) {
  # 1. What the measures need --------------------------------------------------
  outcomes <- results$outcomes
  reference <- results$reference
  technologies <- setdiff(outcomes, reference)
  pairs <- outcome_pairs(outcomes)
  z_90 <- qnorm(0.9)
  z_75 <- qnorm(0.75)
  noise <- pi^2 / 3
  # Each technology's coefficients of the house, those the model has (a model
  # without year x demand has none for it), and the noise they add to the
  # variance of x'beta: tr(S V), S the covariance of the houses' columns, with
  # equal weights as the design draws every house equally often
  # scale(scale = FALSE): each column less its mean. crossprod(A): t(A) %*% A.
  houses_centred <- scale(houses, scale = FALSE)
  S_houses <- crossprod(houses_centred) / nrow(houses)
  # The house MOR compares two houses: for every pair v, w, the difference of
  # their attributes. combn(n, 2): every pair of 1, ..., n, one column each.
  house_pairs <- combn(nrow(houses), 2)
  house_parameters <- list()
  house_values <- list()
  house_differences <- list()
  correction <- c()
  for (technology in technologies) {
    parameters <- paste0(colnames(houses), ":", technology)
    has_coefficient <- parameters %in% names(results$coefficients)
    house_parameters[[technology]] <- parameters[has_coefficient]
    house_values[[technology]] <- houses[, has_coefficient, drop = FALSE]
    V_house <- results$vcov[parameters[has_coefficient],
                            parameters[has_coefficient], drop = FALSE]
    correction[technology] <- sum(diag(
      S_houses[has_coefficient, has_coefficient, drop = FALSE] %*% V_house
    ))
    differences <- house_values[[technology]][house_pairs[1, ], , drop = FALSE] -
      house_values[[technology]][house_pairs[2, ], , drop = FALSE]
    house_differences[[technology]] <- differences
  }
  # The estimation error in the variance of each pair of leanings (step 4). With
  # Sigma = L L', that variance is the sum over the columns k of L of
  # (L_ak - L_bk)^2, so to first order it is too large by the sum of
  # Var(L_ak - L_bk), from the covariance matrix of the elements of L. The
  # reference has no row in L. L[row, k] is "chol.<name k>:<name row>", as in
  # constants_covariance().
  random_names <- results$random$name
  random_row <- match(outcomes, results$random$technology)
  pair_error <- numeric(nrow(pairs))
  for (m in seq_len(nrow(pairs))) {
    row_a <- random_row[pairs$a[m]]
    row_b <- random_row[pairs$b[m]]
    for (k in seq_along(random_names)) {
      weights <- c()
      if (!is.na(row_a) && k <= row_a) {
        weights[paste0("chol.", random_names[k], ":", random_names[row_a])] <- 1
      }
      if (!is.na(row_b) && k <= row_b) {
        weights[paste0("chol.", random_names[k], ":", random_names[row_b])] <- -1
      }
      weights <- weights[names(weights) %in% names(results$coefficients)]
      if (length(weights) > 0) {
        V_elements <- results$vcov[names(weights), names(weights), drop = FALSE]
        pair_error[m] <- pair_error[m] +
          as.numeric(t(weights) %*% V_elements %*% weights)
      }
    }
  }
  # The demand OR: the two coefficients of DEMAND_YARDSTICK. A model without
  # both terms has no demand OR.
  demand_parameters <- list()
  for (technology in technologies) {
    parameters <- paste0(DEMAND_YARDSTICK, ":", technology)
    if (all(parameters %in% names(results$coefficients))) {
      demand_parameters[[technology]] <- parameters
    }
  }

  # 2. Every measure at one value of the coefficients --------------------------
  # times_noise: how often the noise is subtracted from Var(x'beta), once at the
  # estimate and twice in a draw (header). The names: measure|technology_1|
  # technology_2.
  measures_at <- function(theta, times_noise) {
    Sigma <- constants_covariance(theta, results)
    values <- c()
    for (technology in technologies) {
      variance <- Sigma[technology, technology]
      sd <- sqrt(variance)
      fitted <- as.numeric(house_values[[technology]] %*%
                             theta[house_parameters[[technology]]])
      var_house <- mean((fitted - mean(fitted))^2) -
        times_noise * correction[[technology]]
      total <- var_house + variance + noise
      key <- paste0("|", technology, "|", reference)
      values[paste0("sd", key)] <- sd
      values[paste0("p90_p10", key)] <- exp(2 * z_90 * sd)
      values[paste0("mor", key)] <- exp(sqrt(2) * z_75 * sd)
      values[paste0("icc", key)] <- variance / (variance + noise)
      values[paste0("var_house", key)] <- var_house
      # The house MOR, as estimated (header): the median over every pair of
      # houses of the ratio of one expert's odds, the larger over the smaller
      difference <- as.numeric(house_differences[[technology]] %*%
                                 theta[house_parameters[[technology]]])
      values[paste0("mor_house", key)] <- exp(median(abs(difference)))
      if (!is.null(demand_parameters[[technology]])) {
        change <- theta[[demand_parameters[[technology]][2]]] -
          theta[[demand_parameters[[technology]][1]]]
        values[paste0("or_demand", key)] <- exp(change)
      }
      values[paste0("share_house", key)] <- var_house / total
      values[paste0("share_expert", key)] <- variance / total
      values[paste0("share_noise", key)] <- noise / total
    }
    sum_over_pairs <- 0
    sum_over_technologies <- 0
    for (m in seq_len(nrow(pairs))) {
      a <- pairs$a[m]
      b <- pairs$b[m]
      pair_variance <- Sigma[a, a] + Sigma[b, b] - 2 * Sigma[a, b]
      pair_sd <- sqrt(max(pair_variance, 0))
      key <- paste0("|", outcomes[a], "|", outcomes[b])
      values[paste0("pair_sd", key)] <- pair_sd
      values[paste0("pair_p90_p10", key)] <- exp(2 * z_90 * pair_sd)
      values[paste0("pair_mor", key)] <- exp(sqrt(2) * z_75 * pair_sd)
      sum_over_pairs <- sum_over_pairs + pair_variance
      if (!NO_RECOMMENDATION %in% c(outcomes[a], outcomes[b])) {
        sum_over_technologies <- sum_over_technologies + pair_variance
      }
    }
    values["sum_pairs_technologies|All pairs of technologies|"] <-
      sum_over_technologies
    values["sum_pairs|All pairs|"] <- sum_over_pairs
    values
  }

  # 3. At the estimate and in every draw ---------------------------------------
  estimate <- measures_at(results$coefficients, times_noise = 1)
  draws <- results$theta_draws
  if (ncol(draws) != length(results$coefficients)) {
    stop("Model ", model_name, ": its draws do not match its coefficients")
  }
  colnames(draws) <- names(results$coefficients)
  draw_values <- matrix(NA_real_, nrow(draws), length(estimate))
  for (s in seq_len(nrow(draws))) {
    draw_values[s, ] <- measures_at(draws[s, ], times_noise = 2)
  }
  colnames(draw_values) <- names(estimate)

  # 4. How large the estimation error is, not taken off (header) ----------------
  # (a) The house MOR: a draw is the estimate plus a second error of the same
  # kind, so the mean of the log house MOR over the draws less its value at the
  # estimate estimates its bias, in log-odds, kept as mor_house_bias
  diagnostics <- tibble()
  for (technology in technologies) {
    column <- paste0("mor_house|", technology, "|", reference)
    bias <- mean(log(draw_values[, column])) - log(estimate[[column]])
    diagnostics <- bind_rows(diagnostics, tibble(
      model = model_name, measure = "mor_house_bias", technology_1 = technology,
      technology_2 = reference, estimate = bias, ci_low = NA_real_,
      ci_high = NA_real_
    ))
  }
  # (b) The estimation error in the variance of each pair of leanings (step 1),
  # as a share of the estimated variance
  for (m in seq_len(nrow(pairs))) {
    column <- paste0("pair_sd|", outcomes[pairs$a[m]], "|", outcomes[pairs$b[m]])
    diagnostics <- bind_rows(diagnostics, tibble(
      model = model_name, measure = "variance_error_share",
      technology_1 = outcomes[pairs$a[m]], technology_2 = outcomes[pairs$b[m]],
      estimate = pair_error[m] / estimate[[column]]^2, ci_low = NA_real_,
      ci_high = NA_real_
    ))
  }

  # 5. One row per measure -----------------------------------------------------
  # str_split_fixed(): the parts of each name between the "|", one column each
  parts <- str_split_fixed(names(estimate), fixed("|"), 3)
  measures <- tibble(
    model = model_name,
    measure = parts[, 1],
    technology_1 = parts[, 2],
    # na_if(): NA where the value is "", the sum over all pairs
    technology_2 = na_if(parts[, 3], ""),
    estimate = unname(estimate),
    # apply(m, 2, f): f applied to each column, i.e. over the draws
    ci_low = unname(apply(draw_values, 2, quantile, probs = 0.025, na.rm = TRUE)),
    ci_high = unname(apply(draw_values, 2, quantile, probs = 0.975, na.rm = TRUE))
  )
  bind_rows(measures, diagnostics)
}

#' What the terms of a larger model predict of the spread of a smaller one: the
#' shares (a), (b) and (b'), each characteristic's Shapley part, and the
#' probability of superiority of each term
#'
#' @param results_small, results_large  the results of the two models
#' @param scores_small, scores_large     their scores.rds
#' @param data_large            heterogeneity_data() of the larger model
#' @param characteristic_columns named list: each characteristic's columns, as
#'                              make_regressors() names them
#' @param reference_values      reference_values.rds of the cleaning: the
#'                              quartiles of the continuous terms
#' @param comparison            "<smaller>_<larger>", for the rows
#' @return list: explained (comparison, measure, technology_1, technology_2,
#'   estimate, ci_low, ci_high), characteristics (comparison, technology,
#'   characteristic, measure, estimate, ci_low, ci_high), superiority
#'   (comparison, technology, column, characteristic, unit, gamma, estimate,
#'   ci_low, ci_high), joint_difference (the largest difference between a
#'   diagonal block of the joint covariance matrix and the model's own, relative
#'   to the largest entry), n_draws
explained_measures <- function(results_small, results_large, scores_small,
                               scores_large, data_large, characteristic_columns,
                               reference_values, comparison) {
  # 1. The joint covariance matrix of both models' coefficients -----------------
  # Each expert's scores of both models side by side, in the order of the
  # experts of the smaller model and of the coefficients of each model:
  # G / (G - 1) H^-1 B H^-1 with H block-diagonal (save_scores())
  # setequal(): the same elements, in any order
  if (!setequal(scores_small$experts, scores_large$experts)) {
    stop(comparison, ": the two models' scores are not of the same experts")
  }
  names_small <- names(results_small$coefficients)
  names_large <- names(results_large$coefficients)
  K_s <- length(names_small)
  K_l <- length(names_large)
  order_large <- match(scores_small$experts, scores_large$experts)
  stacked <- cbind(scores_small$scores[, names_small, drop = FALSE],
                   scores_large$scores[order_large, names_large, drop = FALSE])
  G <- nrow(stacked)
  in_small <- seq_len(K_s)
  in_large <- K_s + seq_len(K_l)
  bread <- matrix(0, K_s + K_l, K_s + K_l)
  bread[in_small, in_small] <- results_small$inverse_hessian[names_small, names_small]
  bread[in_large, in_large] <- results_large$inverse_hessian[names_large, names_large]
  V_joint <- G / (G - 1) * bread %*% crossprod(stacked) %*% bread
  # Each diagonal block must be the model's own covariance matrix: otherwise the
  # coefficients are not matched, or the scores are not those of the results
  # (each block holds one model's scores only, so the experts' order, which
  # match() sets by resp_uid, shows only in the blocks between the models)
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
  # Row 1 is the estimate, the others are the draws; times_noise as in
  # spread_measures(). The seed right here (project profile).
  n_draws <- results_large$n_draws_kr
  theta_hat <- c(unname(results_small$coefficients),
                 unname(results_large$coefficients))
  set.seed(HETEROGENEITY_SEED)
  joint_draws <- MASS::mvrnorm(n_draws, mu = theta_hat, Sigma = V_joint)
  theta_rows <- rbind(theta_hat, joint_draws)
  times_noise <- c(1, rep(2, n_draws))
  in_draws <- seq_len(n_draws) + 1

  # 3. The variance of every contrast in both models, in every row --------------
  outcomes <- results_large$outcomes
  reference <- results_large$reference
  technologies <- setdiff(outcomes, reference)
  pairs <- outcome_pairs(outcomes)
  var_small <- matrix(NA_real_, nrow(theta_rows), nrow(pairs))
  var_large <- matrix(NA_real_, nrow(theta_rows), nrow(pairs))
  for (r in seq_len(nrow(theta_rows))) {
    # setNames(): the values, with these names
    theta_small <- setNames(theta_rows[r, in_small], names_small)
    theta_large <- setNames(theta_rows[r, in_large], names_large)
    Sigma_small <- constants_covariance(theta_small, results_small)
    Sigma_large <- constants_covariance(theta_large, results_large)
    # cbind(rows, columns): the cells at these positions
    var_small[r, ] <- Sigma_small[cbind(pairs$a, pairs$a)] +
      Sigma_small[cbind(pairs$b, pairs$b)] - 2 * Sigma_small[cbind(pairs$a, pairs$b)]
    var_large[r, ] <- Sigma_large[cbind(pairs$a, pairs$a)] +
      Sigma_large[cbind(pairs$b, pairs$b)] - 2 * Sigma_large[cbind(pairs$a, pairs$b)]
  }

  # 4. The variance of the shift the added terms give each contrast ------------
  # theta' S theta for every row at once: rowSums((Theta S) * Theta)
  added <- data_large$added
  theta_added <- theta_rows[, K_s + match(added, names_large), drop = FALSE]
  V_added <- results_large$vcov[added, added, drop = FALSE]
  var_shift <- matrix(NA_real_, nrow(theta_rows), nrow(pairs))
  for (m in seq_len(nrow(pairs))) {
    contrast <- data_large$contrasts[[pairs$technology_1[m]]] -
      data_large$contrasts[[pairs$technology_2[m]]]
    S <- crossprod(scale(contrast, scale = FALSE)) / nrow(contrast)
    noise <- sum(diag(S %*% V_added))
    var_shift[, m] <- rowSums((theta_added %*% S) * theta_added) - times_noise * noise
  }

  # 5. The shares, per contrast and summed over pairs ------------------------
  # The sums: over the pairs of technologies, the headline, and over every pair,
  # "no recommendation" included (NO_RECOMMENDATION)
  explained <- tibble()
  contrast_rows <- bind_rows(
    pairs %>% select(technology_1, technology_2),
    tibble(technology_1 = c("All pairs of technologies", "All pairs"),
           technology_2 = NA_character_)
  )
  of_technologies <- !(pairs$technology_1 %in% NO_RECOMMENDATION |
                         pairs$technology_2 %in% NO_RECOMMENDATION)
  columns <- list(
    var_smaller = cbind(var_small,
                        rowSums(var_small[, of_technologies, drop = FALSE]),
                        rowSums(var_small)),
    var_larger = cbind(var_large,
                       rowSums(var_large[, of_technologies, drop = FALSE]),
                       rowSums(var_large)),
    var_shift = cbind(var_shift,
                      rowSums(var_shift[, of_technologies, drop = FALSE]),
                      rowSums(var_shift))
  )
  columns$share_residual <- 1 - columns$var_larger / columns$var_smaller
  columns$share_direct <- columns$var_shift / columns$var_smaller
  columns$share_within <- columns$var_shift / (columns$var_shift + columns$var_larger)
  for (measure in names(columns)) {
    values <- columns[[measure]]
    explained <- bind_rows(explained, contrast_rows %>% mutate(
      comparison = comparison,
      measure = measure,
      estimate = values[1, ],
      ci_low = apply(values[in_draws, , drop = FALSE], 2, quantile,
                     probs = 0.025, na.rm = TRUE),
      ci_high = apply(values[in_draws, , drop = FALSE], 2, quantile,
                      probs = 0.975, na.rm = TRUE)
    ))
  }
  explained <- explained %>%
    select(comparison, measure, technology_1, technology_2, estimate, ci_low,
           ci_high)

  # 6. Each characteristic's Shapley part, per technology against the reference
  # The characteristic of each added coefficient: the name without
  # ":<technology>", looked up in characteristic_columns
  column_of <- added
  for (technology in technologies) {
    has_suffix <- endsWith(added, paste0(":", technology))
    column_of[has_suffix] <- substr(added[has_suffix], 1,
                                    nchar(added[has_suffix]) - nchar(technology) - 1)
  }
  characteristic_of <- rep(NA_character_, length(added))
  for (characteristic in names(characteristic_columns)) {
    characteristic_of[column_of %in% characteristic_columns[[characteristic]]] <-
      characteristic
  }
  # anyNA(): whether any value is NA
  if (anyNA(characteristic_of)) {
    stop(comparison, ": no characteristic in characteristic_columns for ",
         paste(unique(column_of[is.na(characteristic_of)]), collapse = ", "))
  }
  characteristics <- tibble()
  for (technology in technologies) {
    m <- which(pairs$technology_1 == technology & pairs$technology_2 == reference)
    contrast <- data_large$contrasts[[technology]]
    S <- crossprod(scale(contrast, scale = FALSE)) / nrow(contrast)
    theta_S <- theta_added %*% S
    noise_by_column <- diag(S %*% V_added)
    for (characteristic in unique(characteristic_of)) {
      own <- which(characteristic_of == characteristic)
      # Cov(c_k, s) = theta_k' (S theta)_k, less its part of the noise
      part <- rowSums(theta_added[, own, drop = FALSE] * theta_S[, own, drop = FALSE]) -
        times_noise * sum(noise_by_column[own])
      shapley <- list(shapley_share = part / var_small[, m],
                      shapley_of_explained = part / var_shift[, m])
      for (measure in names(shapley)) {
        values <- shapley[[measure]]
        characteristics <- bind_rows(characteristics, tibble(
          comparison = comparison, technology = technology,
          characteristic = characteristic, measure = measure,
          estimate = values[1],
          ci_low = quantile(values[in_draws], 0.025, na.rm = TRUE, names = FALSE),
          ci_high = quantile(values[in_draws], 0.975, na.rm = TRUE, names = FALSE)
        ))
      }
    }
  }

  # 7. The probability of superiority, in the larger model alone ---------------
  # Its estimate and its own Krinsky-Robb draws
  draws_large <- results_large$theta_draws
  colnames(draws_large) <- names_large
  rows_large <- rbind(results_large$coefficients, draws_large)
  sd_large <- matrix(NA_real_, nrow(rows_large), length(technologies),
                     dimnames = list(NULL, technologies))
  for (r in seq_len(nrow(rows_large))) {
    Sigma <- constants_covariance(rows_large[r, ], results_large)
    sd_large[r, ] <- sqrt(diag(Sigma)[technologies])
  }
  superiority <- tibble()
  for (technology in technologies) {
    own_terms <- added[endsWith(added, paste0(":", technology))]
    for (parameter in own_terms) {
      column <- column_of[added == parameter]
      # A 0/1 term compares 1 with 0; a continuous one its 75th percentile with
      # its 25th, over the completed questionnaires of both arms
      # (CONTINUOUS_COLUMNS)
      unit <- 1
      if (column %in% CONTINUOUS_COLUMNS$column) {
        row <- CONTINUOUS_COLUMNS[CONTINUOUS_COLUMNS$column == column, ]
        quartiles <- if (row$variable == "hdd") {
          reference_values$hdd
        } else {
          reference_values$covariates[[row$variable]]
        }
        unit <- (quartiles$q75 - quartiles$q25) / row$divisor
      } else {
        values <- data_large$contrasts[[technology]][, parameter]
        if (any(values < 0 | values > 1)) {
          stop(comparison, ": ", column, " is not 0/1, so it needs its line in ",
               "CONTINUOUS_COLUMNS")
        }
      }
      values <- pnorm(rows_large[, parameter] * unit /
                        (sqrt(2) * sd_large[, technology]))
      superiority <- bind_rows(superiority, tibble(
        comparison = comparison, technology = technology, column = column,
        characteristic = characteristic_of[added == parameter], unit = unit,
        gamma = results_large$coefficients[[parameter]],
        estimate = values[1],
        ci_low = quantile(values[-1], 0.025, na.rm = TRUE, names = FALSE),
        ci_high = quantile(values[-1], 0.975, na.rm = TRUE, names = FALSE)
      ))
    }
  }

  list(explained = explained, characteristics = characteristics,
       superiority = superiority, joint_difference = joint_difference,
       n_draws = n_draws)
}

#' Every measure of one estimation folder, for the comparisons whose models it
#' has. Loads the saved measures if no input, setting or code has changed.
#'
#' @param est_dir                the estimation folder
#' @param comparisons            tibble: smaller, larger (model names)
#' @param characteristic_columns named list: each characteristic's columns
#' @param force                  TRUE: compute even if nothing changed
#' @return the measures, a list (see section 4), invisibly; NULL if the folder has
#'   no comparison's models
heterogeneity_measures <- function(est_dir, comparisons, characteristic_columns,
                                   force = FALSE) {
  run_name <- basename(est_dir)
  out_dir <- file.path(est_dir, "heterogeneity")
  out_file <- file.path(out_dir, "heterogeneity.rds")

  # 1. The comparisons this folder can make ------------------------------------
  # A model the folder does not have yet (before pass 2, or a script not yet
  # run) leaves its comparison out, and the message says so
  available <- tibble()
  for (k in seq_len(nrow(comparisons))) {
    smaller <- comparisons$smaller[k]
    larger <- comparisons$larger[k]
    needed <- c(file.path(est_dir, c(smaller, larger), "results.rds"),
                file.path(est_dir, c(smaller, larger), "scores.rds"),
                file.path(est_dir, larger, "model.rds"))
    if (all(file.exists(needed))) {
      available <- bind_rows(available, comparisons[k, ])
    } else {
      message(run_name, ": ", smaller, " against ", larger, " left out, as ",
              "these files are missing: ",
              paste(needed[!file.exists(needed)], collapse = ", "))
    }
  }
  if (nrow(available) == 0) {
    message(run_name, ": no comparison has its models, nothing computed")
    return(invisible(NULL))
  }

  # 2. Nothing changed? --------------------------------------------------------
  # Every file read, this code, the settings and the design. The quartiles of the
  # continuous terms come from the cleaning (CONTINUOUS_COLUMNS).
  # tools::md5sum(): a fingerprint of each file.
  reference_file <- file.path(CLEAN_DATA_DIR, "reference_values.rds")
  reference_values <- readRDS(reference_file)
  model_names <- unique(c(available$smaller, available$larger))
  input_files <- c(file.path(est_dir, model_names, "results.rds"),
                   file.path(est_dir, model_names, "scores.rds"),
                   file.path(est_dir, unique(available$larger), "model.rds"),
                   reference_file,
                   file.path("R", "functions", "heterogeneity_measures.R"))
  fingerprint <- rlang::hash(list(unname(tools::md5sum(input_files)), available,
                                  characteristic_columns, CONTINUOUS_COLUMNS,
                                  DESIGN_LEVELS, HETEROGENEITY_SEED))
  if (!force && file.exists(out_file)) {
    saved <- readRDS(out_file)
    if (identical(saved$fingerprint, fingerprint)) {
      message(run_name, ": nothing changed, the measures loaded from ", out_file)
      return(invisible(saved))
    }
  }
  # The old measures go before the new are computed, so that a run that stops
  # leaves none that the output script could show next to new models
  unlink(out_file)

  # 3. Each comparison ---------------------------------------------------------
  spread <- tibble()
  explained <- tibble()
  characteristics <- tibble()
  superiority <- tibble()
  info <- tibble()
  # the models whose spread is computed: once each, though a model can be in
  # two comparisons
  models_done <- character(0)
  for (k in seq_len(nrow(available))) {
    smaller <- available$smaller[k]
    larger <- available$larger[k]
    comparison <- paste0(smaller, "_", larger)
    message(run_name, ": ", smaller, " against ", larger)
    results_small <- readRDS(file.path(est_dir, smaller, "results.rds"))
    results_large <- readRDS(file.path(est_dir, larger, "results.rds"))
    scores_small <- readRDS(file.path(est_dir, smaller, "scores.rds"))
    scores_large <- readRDS(file.path(est_dir, larger, "scores.rds"))

    # (a) The two models compare like with like
    if (!identical(results_small$sample_hash, results_large$sample_hash)) {
      stop(comparison, ": the two models do not share their sample")
    }
    if (!all(names(results_small$coefficients) %in%
             names(results_large$coefficients))) {
      stop(comparison, ": the larger model must have every coefficient of the ",
           "smaller")
    }
    if (!identical(results_small$outcomes, results_large$outcomes) ||
        !identical(results_small$reference, results_large$reference)) {
      stop(comparison, ": the two models do not share their outcomes")
    }
    if (!all(c(results_small$random$column, results_large$random$column) ==
             "(Intercept)")) {
      stop(comparison, ": constants by group are not covered")
    }
    if (!identical(scores_small$fingerprint, results_small$fingerprint) ||
        !identical(scores_large$fingerprint, results_large$fingerprint)) {
      stop(comparison, ": a scores.rds does not belong to its results.rds; the ",
           "estimation script writes both again when it loads the model")
    }

    # (b) The data of the larger model, then each model's spread once
    model_large <- readRDS(file.path(est_dir, larger, "model.rds"))
    data_large <- heterogeneity_data(model_large, results_small, results_large)
    rm(model_large)
    if (data_large$n_experts != nrow(scores_large$scores)) {
      stop(comparison, ": the model's data and its scores differ in the experts")
    }
    for (model_name in c(smaller, larger)) {
      if (!model_name %in% models_done) {
        models_done <- c(models_done, model_name)
        message("  the spread of ", model_name)
        results <- if (model_name == smaller) results_small else results_large
        spread <- bind_rows(spread, spread_measures(results, data_large$houses,
                                                    model_name))
      }
    }

    # (c) What the larger model's terms explain
    message("  what ", larger, " explains of ", smaller)
    result <- explained_measures(results_small, results_large, scores_small,
                                 scores_large, data_large, characteristic_columns,
                                 reference_values, comparison)
    explained <- bind_rows(explained, result$explained)
    characteristics <- bind_rows(characteristics, result$characteristics)
    superiority <- bind_rows(superiority, result$superiority)
    info <- bind_rows(info, tibble(
      comparison = comparison, smaller = smaller, larger = larger,
      n_experts = data_large$n_experts, n_houses = nrow(data_large$houses),
      n_draws_joint = result$n_draws,
      n_draws_kr = nrow(results_large$theta_draws),
      joint_difference = result$joint_difference,
      # The results the measures stand on: the output script shows them only next
      # to these (section_heterogeneity())
      fingerprint_smaller = results_small$fingerprint,
      fingerprint_larger = results_large$fingerprint
    ))
  }

  # 4. Save --------------------------------------------------------------------
  # The workbook to read, then the .rds with the fingerprint, so that a run that
  # stops leaves nothing that counts as current
  measures <- list(run = run_name, comparisons = info, spread = spread,
                   explained = explained, characteristics = characteristics,
                   superiority = superiority, date = Sys.Date(),
                   fingerprint = fingerprint)
  dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)
  writexl::write_xlsx(list(comparisons = info, spread = spread,
                           explained = explained, characteristics = characteristics,
                           superiority = superiority),
                      file.path(out_dir, "heterogeneity.xlsx"))
  saveRDS(measures, out_file)
  message(run_name, ": the measures written to ", out_dir)
  invisible(measures)
}
