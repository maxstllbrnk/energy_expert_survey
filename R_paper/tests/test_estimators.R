################################################################################
# test_estimators.R — do the estimators of the paper recover a value computed by
#                     hand, or one that a simulation knows?
# Inputs : sample.rds and reference_values.rds of a synthetic run
#          (R_paper/02_define_sample.R), for the characteristics of the expert
#          part; the design of the vignettes from labels.R
# Outputs: one line per check in the log; no files. Stops at the end if a check
#          failed.
# Checks : the measures without a model (functions/model_free.R): the agreement
#          of pairs of answers and its two baselines on four experts by hand, also
#          under the weights of a bootstrap replicate and for the seven answers
#          as registered; the answers per expert without differences between
#          experts on three experts by hand; the draws of the bootstrap;
#          Fieller's interval by hand; on answers simulated with known
#          variances, the variance components, Fleiss' kappa, the region's part,
#          the excess variance of the answers per expert, and the variance that
#          the attributes and the characteristics explain, less its noise, with
#          the noise correction shown to matter; the same where they explain
#          nothing, and the region's part where there is none, in the districts
#          of the synthetic experts, at the size of each arm, with the robust
#          variance that the expert part used before shown to fail at the
#          smaller size; an expert alone in a level of a characteristic; and
#          the noise corrections of both parts in a bootstrap replicate by hand,
#          with an expert drawn twice and with an expert alone in a level only
#          in the replicate, and the house part's at equal weights against
#          fixest's clustered variance; and that the bootstrap replicates of both
#          parts centre on the estimate, where a correction held fixed would not.
#          The estimators of block 3 (the jackknife, the Wald tests, the
#          measures of the tastes) are tested in test_model_measures.R.
################################################################################
# Run from the project root, in a session with CLAUDECODE=1, after
# R_paper/02_define_sample.R:
#   Rscript R_paper/tests/test_estimators.R

source(file.path("R_paper", "setup.R"))
if (!USE_SYNTHETIC_DATA) {
  stop("R_paper/tests/test_estimators.R runs on synthetic data only")
}

# 1. Tools and the design --------------------------------------------------------
#' One line of the log, and whether the check passed
check <- function(label, passed) {
  passed <- isTRUE(passed)
  cat(sprintf("%-88s %s\n", label, if (passed) "PASS" else "FAIL"))
  passed
}

#' A check of a simulation: the mean of the estimates over the replicates against
#' the truth, within four of its Monte Carlo standard errors; the numbers on the
#' line below
check_simulated <- function(label, estimates, truth) {
  mean_estimate <- mean(estimates)
  monte_carlo_se <- sd(estimates) / sqrt(length(estimates))
  passed <- check(label, abs(mean_estimate - truth) <= 4 * monte_carlo_se)
  cat(sprintf("    mean %.5f, truth %.5f, Monte Carlo standard error %.5f\n",
              mean_estimate, truth, monte_carlo_se))
  passed
}

#' The variance over the houses or the experts, each with equal weight, divided
#' by n as the estimators take it
population_variance <- function(x) {
  mean((x - mean(x))^2)
}

#' The variance of a count of 0 to 6, from the shares of the counts
count_variance <- function(shares) {
  values <- 0:N_VIGNETTES
  sum(values^2 * shares) - sum(values * shares)^2
}

outcomes <- logical(0)

# The 128 vignettes of the design: every combination of the levels, without the
# houses built in 2000 that have oil heating or were never renovated.
# expand.grid(): one row per combination of the levels.
levels_of <- list()
for (attribute in unique(DESIGN_LEVELS$attribute)) {
  levels_of[[attribute]] <- DESIGN_LEVELS$level[DESIGN_LEVELS$attribute == attribute]
}
combinations <- as_tibble(expand.grid(levels_of, stringsAsFactors = FALSE))
design <- combinations[is_in_design(combinations), ]
design$vignette_id <- seq_len(nrow(design))
stopifnot(nrow(design) == 128)

#' Answers to vignettes of the design, with the columns of answers.rds that the
#' estimators read
#'
#' @param expert_ids      one per expert
#' @param answer_expert   the expert of each answer, a position in expert_ids
#' @param answer_vignette the vignette of each answer, a row of design
#' @param vig_rec         the recommendation of each answer, as registered
make_answers <- function(expert_ids, answer_expert, answer_vignette, vig_rec) {
  tibble(resp_uid = expert_ids[answer_expert],
         vignette_id = design$vignette_id[answer_vignette],
         arm = "fw", vig_rec = vig_rec,
         option = unname(OPTION_OF_RECOMMENDATION[vig_rec])) %>%
    left_join(design, by = "vignette_id", relationship = "many-to-one")
}

#' Answers drawn from the linear probability model of the simulations. Each
#' expert answers n_answers[k] different vignettes, drawn at random; the heat
#' pump with probability 0.45 + a + h, the gas heating with 0.30 - a, the pellet
#' heating with 0.25 - h, where a is the expert's effect and h the house's. So
#' the heat pump has both effects, the gas heating (in the models with the oil
#' heating) only the expert's, and the pellet heating only the house's.
draw_answers <- function(expert_ids, expert_effect, n_answers, house_effect) {
  answer_expert <- rep(seq_along(expert_ids), n_answers)
  answer_vignette <- integer(length(answer_expert))
  position <- 0
  for (k in seq_along(expert_ids)) {
    # sample.int(): n_answers[k] different vignettes
    answer_vignette[position + seq_len(n_answers[k])] <-
      sample.int(nrow(design), n_answers[k])
    position <- position + n_answers[k]
  }
  p_heat_pump <- 0.45 + expert_effect[answer_expert] + house_effect[answer_vignette]
  p_gas <- 0.30 - expert_effect[answer_expert]
  stopifnot(all(p_heat_pump >= 0), all(p_gas >= 0), all(p_heat_pump + p_gas <= 1))
  draw <- runif(length(answer_expert))
  vig_rec <- if_else(draw < p_heat_pump, "Wärmepumpe",
                     if_else(draw < p_heat_pump + p_gas, "Gasheizung", "Pelletheizung"))
  make_answers(expert_ids, answer_expert, answer_vignette, vig_rec)
}

heat_pump <- OUTCOME_LABELS[["Wärmepumpe"]]
gas <- OUTCOME_LABELS[["Gas- oder Ölheizung"]]
pellets <- OUTCOME_LABELS[["Pelletheizung"]]

# 2. The agreement by hand -----------------------------------------------------
# Four experts of the arm with district heating and three vignettes:
#   A: vignette 1 heat pump, 2 heat pump, 3 gas;  B: 1 heat pump, 2 pellets;
#   C: 1 gas, 3 oil;  D: 2 heat pump, 3 gas.
# The options of the models put the gas and the oil heating together.
# Two experts, the same house: of the ordered pairs of answers of different
# experts, vignette 1 has 2 of 6 that agree, vignette 2 2 of 6, vignette 3 6 of
# 6: (1/3 + 1/3 + 1) / 3 = 5/9; on the heat pump alone (1/3 + 1/3 + 0) / 3 = 2/9.
# The same expert, two houses: A 2 of 6, B 0 of 2, C 2 of 2, D 0 of 2:
# (1/3 + 0 + 1 + 0) / 4 = 1/3.
# The baseline: two experts at two houses, every pair of houses with equal
# weight. A house with itself is the agreement above, 1/3, 1/3 and 1; houses 1
# and 2 have 7 pairs of answers of different experts, of which 3 agree, houses 1
# and 3 2 of 7, houses 2 and 3 none of 7. Over the nine ordered pairs of houses:
# (1/3 + 1/3 + 1 + 2 x (3/7 + 2/7 + 0)) / 9 = 65/189. On the heat pump alone
# (1/3 + 1/3 + 0 + 2 x 3/7) / 9 = 32/189, so the heat pump's variance of the
# house effects is 2/9 - 32/189 = 10/189.
# The baseline of the same expert: two experts at two different houses, each
# expert counted once, every answer weighted by one over the expert's answers (A
# 1/3, the others 1/2). A with B, C or D: 4 pairs each of weight 1/6, with 1
# agreeing each; B with C, B with D, C with D: 3 pairs each of weight 1/4, with
# 0, 1 and 1 agreeing: (3/6 + 2/4) / (12/6 + 9/4) = 4/17.
# Fleiss' kappa, the house's share of the variance: (5/9 - 65/189) /
# (1 - 65/189) = 10/31; the expert's (1/3 - 4/17) / (1 - 65/189) = 315/2108.
hand_experts <- tibble(resp_uid = c("A", "B", "C", "D"),
                       expert_group = "Energy advisers", nuts3 = "D1",
                       bundesland = "S1")
hand_answers <- make_answers(
  hand_experts$resp_uid,
  answer_expert = c(1, 1, 1, 2, 2, 3, 3, 4, 4),
  answer_vignette = c(1, 2, 3, 1, 2, 1, 3, 2, 3),
  vig_rec = c("Wärmepumpe", "Wärmepumpe", "Gasheizung", "Wärmepumpe",
              "Pelletheizung", "Gasheizung", "Ölheizung", "Wärmepumpe", "Gasheizung")
)
hand <- prepare_answers(hand_experts, hand_answers, "fw", regressions = FALSE)
hand_core <- agreement_core(hand, rep(1, 4))
hand_measures <- answer_measures(hand, rep(1, 4))
outcomes <- c(outcomes, check(
  "By hand: two experts at the same house 5/9, on the heat pump 2/9; the same expert 1/3",
  abs(sum(hand_core$house) - 5 / 9) < 1e-12 &&
    abs(hand_core$house[[heat_pump]] - 2 / 9) < 1e-12 &&
    abs(sum(hand_core$expert) - 1 / 3) < 1e-12
))
outcomes <- c(outcomes, check(
  "By hand: the baseline over pairs of houses 65/189, the baseline of the same expert 4/17",
  abs(sum(hand_core$baseline) - 65 / 189) < 1e-12 &&
    abs(sum(hand_core$baseline_expert) - 4 / 17) < 1e-12
))
outcomes <- c(outcomes, check(
  "By hand: the heat pump's Var(h) 10/189; kappa of the house 10/31, of the expert 315/2108",
  abs(hand_measures[[paste0("var_h.", heat_pump)]] - 10 / 189) < 1e-12 &&
    abs(hand_measures[["agreement.kappa_house"]] - 10 / 31) < 1e-12 &&
    abs(hand_measures[["agreement.kappa_expert"]] - 315 / 2108) < 1e-12
))
# The seven answers as registered keep the gas and the oil heating apart. At
# vignette 3 A and D agree and C does not, 2 of 6, so the same house gives
# (1/3 + 1/3 + 1/3) / 3 = 1/3. The same expert: C now differs from themselves,
# (1/3 + 0 + 0 + 0) / 4 = 1/12. The baseline: vignette 3 with itself 1/3, the
# pairs of two houses as before, as C's gas at 1 and oil at 3 are one expert's:
# (1 + 2 x 5/7) / 9 = 17/63. The baseline of the same expert stays 4/17, as no
# pair of two experts changes. Kappa: (1/3 - 17/63) / (1 - 17/63) = 2/23 for the
# house; for the expert (1/12 - 4/17) / (1 - 17/63) = -651/3128, a negative
# variance, which is returned as it is.
outcomes <- c(outcomes, check(
  "By hand, as registered: 1/3, 1/12, 17/63; kappa 2/23 and -651/3128",
  abs(hand_measures[["registered.house"]] - 1 / 3) < 1e-12 &&
    abs(hand_measures[["registered.expert"]] - 1 / 12) < 1e-12 &&
    abs(hand_measures[["registered.baseline"]] - 17 / 63) < 1e-12 &&
    abs(hand_measures[["registered.kappa_house"]] - 2 / 23) < 1e-12 &&
    abs(hand_measures[["registered.kappa_expert"]] + 651 / 3128) < 1e-12
))
# A bootstrap replicate that draws A twice and D never: the two copies of A never
# form a pair. Vignette 1: A, A, B on the heat pump and C on gas, 4 agreeing
# pairs of 10; vignette 2: A, A and B, 0 of 4; vignette 3: A, A and C, 4 of 4:
# (2/5 + 0 + 1) / 3 = 7/15. The same expert: (2 x 1/3 + 0 + 1) / 4 = 5/12. The
# baseline: houses 1 and 2 have 7 pairs of answers of different experts, 2
# agreeing; houses 1 and 3 7, 2 agreeing; houses 2 and 3 5, none:
# (2/5 + 0 + 1 + 2 x (2/7 + 2/7 + 0)) / 9 = 89/315. The baseline of the same
# expert: each copy of A with B and with C, 4 pairs each of weight 1/6, 1
# agreeing each; B with C 3 pairs of weight 1/4, none: (4/6) / (16/6 + 3/4) =
# 8/41.
weighted_core <- agreement_core(hand, c(2, 1, 1, 0))
outcomes <- c(outcomes, check(
  "A replicate with A twice and D never: 7/15, 5/12, 89/315 and 8/41",
  abs(sum(weighted_core$house) - 7 / 15) < 1e-12 &&
    abs(sum(weighted_core$expert) - 5 / 12) < 1e-12 &&
    abs(sum(weighted_core$baseline) - 89 / 315) < 1e-12 &&
    abs(sum(weighted_core$baseline_expert) - 8 / 41) < 1e-12
))

# 3. The answers per expert by hand --------------------------------------------
# Three experts, each of whom answered the same six vignettes; the heat pump: A at
# vignettes 1 to 4, B at 1 and 2, C at 1, 3 and 5, gas otherwise. Without
# differences between experts, A's answer at a vignette is a draw with the share
# of B and C there: 1, 1/2, 1/2, 0, 1/2 and 0, so A's count is 1 plus a binomial
# of three draws of 1/2: 1 to 4 with 1/8, 3/8, 3/8 and 1/8. B's (from A and C: 1,
# 1/2, 1, 1/2, 1/2, 0) is 2 to 5 with the same; C's (from A and B: 1, 1, 1/2,
# 1/2, 0, 0) is 2 to 4 with 1/4, 1/2 and 1/4. Their mean, for 0 to 6: 0, 1/24,
# 1/4, 5/12, 1/4, 1/24, 0. Observed: 4, 2 and 3, a third each.
count_answers <- make_answers(
  hand_experts$resp_uid[1:3],
  answer_expert = rep(1:3, each = 6),
  answer_vignette = rep(1:6, 3),
  vig_rec = if_else(c(1:6 <= 4, 1:6 <= 2, 1:6 %in% c(1, 3, 5)), "Wärmepumpe",
                    "Gasheizung")
)
count_prepared <- prepare_answers(hand_experts[1:3, ], count_answers, "fw",
                                  regressions = FALSE)
count_heat_pump <- count_distributions(count_prepared) %>%
  filter(option == "Wärmepumpe")
outcomes <- c(outcomes, check(
  "By hand: the answers per expert without differences between experts, and observed",
  isTRUE(all.equal(count_heat_pump$expected,
                   c(0, 1 / 24, 1 / 4, 5 / 12, 1 / 4, 1 / 24, 0))) &&
    isTRUE(all.equal(count_heat_pump$observed, c(0, 0, 1 / 3, 1 / 3, 1 / 3, 0, 0)))
))

# 4. The draws of the bootstrap ------------------------------------------------
draws <- bootstrap_weights(5)
draws_again <- bootstrap_weights(5)
draws_other_seed <- bootstrap_weights(5, seed = AGREEMENT_SEED + 1)
draws_of_two <- bootstrap_weights(5, rows = c(2, 4))
outcomes <- c(outcomes, check(
  "bootstrap_weights(): five drawn with replacement, the same draws again, other ones by seed; rows",
  nrow(draws) == AGREEMENT_REPLICATES && all(rowSums(draws) == 5) &&
    any(draws > 1) && identical(draws, draws_again) &&
    !identical(draws, draws_other_seed) && all(rowSums(draws_other_seed) == 5) &&
    all(rowSums(draws_of_two) == 2) && all(draws_of_two[, c(1, 3, 5)] == 0)
))
# Fieller's interval by hand: a numerator of 2 and a denominator of 4, with
# replicates whose variances are 1 and covariance 0. The ratios r with
# (2 - 4 r)^2 <= z^2 (1 + r^2), z = 1.96, solve (16 - z^2) r^2 - 16 r + 4 - z^2
# <= 0, from (8 - z sqrt(20 - z^2)) / (16 - z^2) to (8 + z sqrt(20 - z^2)) /
# (16 - z^2). With a denominator of 1 the set is unbounded, as 1 < z^2 x 1.
unit <- sqrt(3 / 4) * c(1, -1, 1, -1)
unit_other <- sqrt(3 / 4) * c(1, 1, -1, -1)
by_hand <- (8 + c(-1, 1) * INTERVAL_Z * sqrt(20 - INTERVAL_Z^2)) / (16 - INTERVAL_Z^2)
outcomes <- c(outcomes, check(
  "By hand: Fieller's interval of 2/4 with unit variances; of 2/1 unbounded",
  isTRUE(all.equal(fieller_interval(2, 4, 2 + unit, 4 + unit_other), by_hand)) &&
    identical(fieller_interval(2, 1, 2 + unit, 1 + unit_other), c(-Inf, Inf))
))

# 5. Known variances: the variance components and the region's part -----------
# The house effect h, shared with section 6: a linear function of the heat demand
# and the heat distribution, centred over the 128 vignettes, and a part that no
# main effect of the attributes explains (the residuals of a random vector of +1
# and -1 regressed on the dummies of the attributes), each scaled to a variance
# of 0.005 over the vignettes, so Var(h) = 0.01.
set.seed(20261204)
dummies <- attribute_dummies(design)
X <- dummies$values
dummy_levels <- dummies$dummy_levels
gamma <- numeric(ncol(X))
gamma[dummy_levels$attribute == "att_heat_demand" & dummy_levels$level == "70"] <- 0.08
gamma[dummy_levels$attribute == "att_heat_demand" & dummy_levels$level == "200"] <- -0.06
gamma[dummy_levels$attribute == "att_heat_distribution"] <- 0.05
linear_part <- as.vector(X %*% gamma)
gamma <- gamma * sqrt(0.005 / population_variance(linear_part))
linear_part <- as.vector(X %*% gamma)
linear_part <- linear_part - mean(linear_part)
# lm.fit(): least squares; its residuals are uncorrelated with every dummy
unexplained <- lm.fit(cbind(1, X), sample(c(-1, 1), nrow(design), replace = TRUE))$residuals
unexplained <- unexplained * sqrt(0.005 / population_variance(unexplained))
house_effect <- linear_part + unexplained
stopifnot(abs(population_variance(house_effect) - 0.01) < 1e-12)

# 1,200 experts of one arm in 12 states of 10 districts of 10 experts each; one
# in ten answers three vignettes, the others six. The expert effect a is the sum
# of a part of the state (+0.06 in six states, -0.06 in the others), a part of
# the district (+0.06 or -0.06 at random) and the expert's own (+0.08 or -0.08
# at random), so Var(a) = 0.0036 + 0.0036 + 0.0064 = 0.0136. The answers follow
# draw_answers(). The truth:
#   Var(h): 0.01 for the heat pump and the pellet heating, 0 for the gas heating;
#   Var(a): 0.0136 for the heat pump and the gas heating, 0 for the pellets;
#   the variance of the heat pump's answers, p(1 - p) = 0.45 x 0.55;
#   kappa of the house 0.02 / 0.645 and of the expert 0.0272 / 0.645, where
#   0.645 sums p(1 - p) over the three options;
#   the district's part of a: the state's and the district's, 0.0072 / 0.0136;
#   the state's part: the state's and, as one in eleven pairs of experts of a
#   state share a district, an eleventh of the district's,
#   (0.0036 + 0.0036 / 11) / 0.0136;
#   the answers per expert vary more than without differences between experts
#   by 30 Var(a) = 0.408 for the heat pump, and by 0 for the pellets.
# Terms of the order of one over the experts and one over the districts are left
# out of the truth. Each check compares the mean over 50 replicates.
n_states <- 12
districts_per_state <- 10
experts_per_district <- 10
n_experts <- n_states * districts_per_state * experts_per_district
state_of <- rep(seq_len(n_states), each = districts_per_state * experts_per_district)
district_of <- rep(seq_len(n_states * districts_per_state), each = experts_per_district)
experts_a <- tibble(resp_uid = sprintf("E%04d", seq_len(n_experts)),
                    expert_group = "Energy advisers",
                    nuts3 = paste0("D", district_of), bundesland = paste0("S", state_of))
measures_a <- c(paste0("var_h.", c(heat_pump, pellets, gas)),
                paste0("var_a.", c(heat_pump, gas, pellets)),
                paste0("var_y.", heat_pump), "agreement.kappa_house",
                "agreement.kappa_expert", paste0("share_b_district.", heat_pump),
                paste0("share_b_state.", heat_pump), "pooled_b_district")
replicates_a <- 50
estimates_a <- matrix(NA_real_, replicates_a, length(measures_a) + 2,
                      dimnames = list(NULL, c(measures_a, "excess_heat_pump",
                                              "excess_pellets")))
set.seed(20261205)
for (r in seq_len(replicates_a)) {
  state_part <- sample(rep(c(-0.06, 0.06), n_states / 2))
  district_part <- sample(c(-0.06, 0.06), n_states * districts_per_state, replace = TRUE)
  own_part <- sample(c(-0.08, 0.08), n_experts, replace = TRUE)
  expert_effect <- state_part[state_of] + district_part[district_of] + own_part
  n_answers <- if_else(runif(n_experts) < 0.1, 3L, 6L)
  answers_a <- draw_answers(experts_a$resp_uid, expert_effect, n_answers, house_effect)
  prepared <- prepare_answers(experts_a, answers_a, "fw", regressions = FALSE)
  measures <- answer_measures(prepared, rep(1, length(prepared$expert_ids)))
  estimates_a[r, measures_a] <- measures[measures_a]
  distributions <- count_distributions(prepared)
  for (option_name in c("Wärmepumpe", "Pelletheizung")) {
    of_option <- distributions %>%
      filter(option == option_name)
    excess <- count_variance(of_option$observed) - count_variance(of_option$expected)
    column <- if_else(option_name == "Wärmepumpe", "excess_heat_pump", "excess_pellets")
    estimates_a[r, column] <- excess
  }
}
truth_a <- c(0.01, 0.01, 0, 0.0136, 0.0136, 0, 0.45 * 0.55, 0.02 / 0.645,
             0.0272 / 0.645, 0.0072 / 0.0136, (0.0036 + 0.0036 / 11) / 0.0136,
             0.0072 / 0.0136, 30 * 0.0136, 0)
labels_a <- c(
  "Simulated: Var(h) of the heat pump, 0.01",
  "Simulated: Var(h) of the pellet heating, 0.01",
  "Simulated: Var(h) of the gas heating, 0",
  "Simulated: Var(a) of the heat pump, 0.0136",
  "Simulated: Var(a) of the gas heating, 0.0136",
  "Simulated: Var(a) of the pellet heating, 0",
  "Simulated: the variance of the heat pump's answers, 0.45 x 0.55",
  "Simulated: Fleiss' kappa of the house",
  "Simulated: the expert's share of the variance",
  "Simulated: the district's part of the heat pump's expert effect",
  "Simulated: the state's part of the heat pump's expert effect",
  "Simulated: the district's part, pooled over the options",
  "Simulated: the heat pump's answers per expert vary more by 30 Var(a)",
  "Simulated: the pellets' answers per expert, without an expert effect, by 0"
)
for (k in seq_along(truth_a)) {
  outcomes <- c(outcomes, check_simulated(labels_a[k], estimates_a[, k], truth_a[k]))
}

# 6. Known variances: the parts that the attributes and the characteristics explain
# The experts of arm fw of the synthetic sample, with their characteristics; one
# in ten answers three vignettes. The house effect of section 5: the main effects
# of the attributes explain 0.005 of its variance of 0.01, the heat demand and
# the heat distribution each their Shapley value, their covariance with the
# linear part over the vignettes, the age of the couple nothing. The expert
# effect: 0.15 for an HVAC installer and -0.10 for a chimney sweep against an
# energy adviser, centred over these experts, plus the expert's own part of +s or
# -s at random, where s^2 is the variance of the profession's part: the
# profession explains s^2 of Var(a) = 2 s^2, and all characteristics together no
# more.
# The checks are on the explained variance less its noise, a share times the
# variance it divides, as that is what the noise correction acts on; Var(h) and
# Var(a) are checked in section 5. The shares themselves are ratios of two
# estimates from the same answers. With six answers per expert Var(a) is
# imprecise, and in a replicate where it comes out near 0 the share of the
# expert part goes far outside 0 to 100%, so that the mean of a share says
# little: their medians and the 5th and 95th percentiles over the replicates are
# shown for the record. Each check compares the mean over 150
# replicates. Without the correction for the noise of the coefficients the
# explained variances would be too large; the last check of each part shows that
# the simulation can tell.
sample_fw <- readRDS(file.path(CLEAN_DATA_DIR, "sample.rds")) %>%
  filter(arm == "fw")
reference_values <- readRDS(file.path(CLEAN_DATA_DIR, "reference_values.rds"))
coded_fw <- code_characteristics(sample_fw, reference_values, "fw")
profession_part <- 0.15 * coded_fw$is_hvac - 0.10 * coded_fw$is_sweep
profession_part <- profession_part - mean(profession_part)
own_size <- sqrt(population_variance(profession_part))
truth_shapley <- numeric(0)
for (attribute in c("att_heat_demand", "att_heat_distribution", "att_couple_age")) {
  is_attribute <- dummy_levels$attribute == attribute
  part <- as.vector(X[, is_attribute, drop = FALSE] %*% gamma[is_attribute])
  truth_shapley[attribute] <- mean((part - mean(part)) * linear_part)
}
attribute_labels <- DESIGN_LEVELS$attribute_label[
  match(names(truth_shapley), DESIGN_LEVELS$attribute)
]
house_all <- paste0("house_part.", heat_pump, ".all")
expert_all <- paste0("expert_part.", heat_pump, ".all")
# Each part, the variance its share divides, its truth and its line in the log
part_names <- c(
  house_all, paste0("house_part.", heat_pump, ".", attribute_labels),
  paste0("house_part.", pellets, ".all"),
  expert_all, paste0("expert_part.", heat_pump, ".profession"),
  paste0("expert_part.", heat_pump, ".", CHARACTERISTIC_LABELS[["profession"]]),
  paste0("expert_part.", heat_pump, ".", CHARACTERISTIC_LABELS[["owner"]]),
  paste0("expert_part.", gas, ".all")
)
part_denominators <- c(rep(paste0("var_h.", heat_pump), 4), paste0("var_h.", pellets),
                       rep(paste0("var_a.", heat_pump), 4), paste0("var_a.", gas))
part_truths <- c(0.005, truth_shapley, 0.005, rep(own_size^2, 3), 0, own_size^2)
part_labels <- c(
  "Simulated: the house variance all attributes explain, heat pump, 0.005",
  "Simulated: the house variance the heat demand explains (Shapley), heat pump",
  "Simulated: the house variance the heat distribution explains (Shapley), heat pump",
  "Simulated: the house variance the age of the couple explains (Shapley), 0",
  "Simulated: the house variance all attributes explain, pellet heating, 0.005",
  "Simulated: the expert variance all characteristics explain, heat pump",
  "Simulated: the expert variance the profession alone explains, heat pump",
  "Simulated: the expert variance the profession explains (Shapley), heat pump",
  "Simulated: the expert variance the owner explains (Shapley), heat pump, 0",
  "Simulated: the expert variance all characteristics explain, gas heating"
)
#' The noise correction of all characteristics at equal weights, one number per
#' option, as answer_measures() takes it off the estimate: expert_noise() on the
#' columns that are no combination of the others
noise_correction <- function(prepared) {
  expert <- prepared$expert
  in_sample <- expert$in_sample == 1
  # lm.fit(): least squares; a coefficient of NA for a column that is a
  # combination of the others
  fit <- lm.fit(cbind(1, expert$Z[in_sample, , drop = FALSE]),
                expert$shares[in_sample, 1])
  X <- cbind(1, expert$Z[, !is.na(fit$coefficients[-1]), drop = FALSE])
  expert_noise(X, expert$shares, expert$in_sample)$correction
}

#' The noise correction of the house part at equal weights, one number per
#' option, as answer_measures() takes it off the estimate
house_correction <- function(prepared) {
  house_noise(prepared$house$X, prepared$Y, prepared$answer_expert,
              prepared$answer_vignette, rep(1, length(prepared$expert_ids)))$correction
}

replicates_b <- 150
estimates_b <- matrix(NA_real_, replicates_b, length(part_names) + 4,
                      dimnames = list(NULL, c(part_names, "house_uncorrected",
                                              "expert_uncorrected", "house_share",
                                              "expert_share")))
set.seed(20261206)
for (r in seq_len(replicates_b)) {
  own_part <- sample(c(-own_size, own_size), nrow(sample_fw), replace = TRUE)
  expert_effect <- profession_part + own_part
  n_answers <- if_else(runif(nrow(sample_fw)) < 0.1, 3L, 6L)
  answers_b <- draw_answers(as.character(sample_fw$resp_uid), expert_effect,
                            n_answers, house_effect)
  prepared <- prepare_answers(sample_fw, answers_b, "fw", reference_values)
  measures <- answer_measures(prepared, rep(1, length(prepared$expert_ids)))
  for (k in seq_along(part_names)) {
    estimates_b[r, part_names[k]] <- measures[[part_names[k]]] *
      measures[[part_denominators[k]]]
  }
  # The same without the correction for the noise of the coefficients
  j <- match(heat_pump, prepared$outcomes)
  estimates_b[r, "house_uncorrected"] <- estimates_b[r, house_all] +
    house_correction(prepared)[j]
  estimates_b[r, "expert_uncorrected"] <- estimates_b[r, expert_all] +
    noise_correction(prepared)[j]
  estimates_b[r, "house_share"] <- measures[[house_all]]
  estimates_b[r, "expert_share"] <- measures[[expert_all]]
}
for (k in seq_along(part_names)) {
  outcomes <- c(outcomes, check_simulated(part_labels[k], estimates_b[, part_names[k]],
                                          part_truths[k]))
}
uncorrected_truths <- c(house = 0.005, expert = own_size^2)
for (part_name in names(uncorrected_truths)) {
  uncorrected <- estimates_b[, paste0(part_name, "_uncorrected")]
  monte_carlo_se <- sd(uncorrected) / sqrt(replicates_b)
  outcomes <- c(outcomes, check(
    paste0("Simulated: without its noise correction the ", part_name,
           " part would miss the truth"),
    abs(mean(uncorrected) - uncorrected_truths[[part_name]]) > 4 * monte_carlo_se
  ))
  cat(sprintf("    mean %.5f, truth %.5f, Monte Carlo standard error %.5f\n",
              mean(uncorrected), uncorrected_truths[[part_name]], monte_carlo_se))
}
cat("For the record, the heat pump's shares of 50%, the median and the 5th and 95th",
    "percentiles over the replicates:\n")
for (part_name in c("house", "expert")) {
  # quantile(): the median and the two percentiles
  percentiles <- quantile(estimates_b[, paste0(part_name, "_share")],
                          c(0.5, 0.05, 0.95))
  cat(sprintf("    the %s part %.1f%% (%.1f%% to %.1f%%)\n", part_name,
              100 * percentiles[1], 100 * percentiles[2], 100 * percentiles[3]))
}

# 7. Truth 0 at the size of each arm -------------------------------------------
# A noise correction is tested at the size of the smallest arm, with a truth of 0
# (project profile, 2026-12-04). The experts of arm fw of the synthetic sample,
# all of them and as many as the arm without district heating has, drawn at
# random, six answers each. The expert effect is the expert's own part only, +s
# or -s at random with s^2 = 0.005, so no characteristic explains any of it; the
# house effect is the part of section 5 that no main effect of the attributes
# explains (Var(h) = 0.005). So the variance that all characteristics, the
# profession and the attributes explain is 0, and so is the variance of the
# district's and the state's part of the expert effects, here in the districts
# and states of the synthetic experts, with one to a few experts each (section 5
# has ten per district; the r-reviewer, 2026-12-04). Each check compares the
# mean over 300 replicates. The last check shows that the simulation can tell:
# with the robust variance of the fit, HC0 times G/(G - 1), in place of the
# leave-one-out variance, on which the expert part rested until 2026-12-04, the
# characteristics would seem to explain part of the expert effects at the
# smaller size.

#' The noise correction of the expert part for option j as it was until
#' 2026-12-04: the trace of the characteristics' covariance times the robust
#' variance of the coefficients, HC0 times G/(G - 1)
robust_correction <- function(prepared, j) {
  expert <- prepared$expert
  in_sample <- expert$in_sample == 1
  Z <- expert$Z[in_sample, expert$sets$all, drop = FALSE]
  y <- expert$shares[in_sample, j]
  # lm.fit(): least squares; a coefficient of NA for a column that is a
  # combination of the others
  fit <- lm.fit(cbind(1, Z), y)
  X <- cbind(1, Z[, !is.na(fit$coefficients[-1]), drop = FALSE])
  # crossprod(A, B): t(A) %*% B, and crossprod(A) is t(A) %*% A
  inverse <- solve(crossprod(X))
  residual <- as.vector(y - X %*% (inverse %*% crossprod(X, y)))
  n_experts <- nrow(X)
  V <- n_experts / (n_experts - 1) * inverse %*% crossprod(X * residual) %*% inverse
  Sigma <- cov(X[, -1, drop = FALSE]) * (n_experts - 1) / n_experts
  sum(diag(Sigma %*% V[-1, -1, drop = FALSE]))
}

nofw_size <- sum(readRDS(file.path(CLEAN_DATA_DIR, "sample.rds"))$arm == "nofw")
own_size_0 <- sqrt(0.005)
replicates_0 <- 300
set.seed(20261207)
sizes <- list(fw = seq_len(nrow(sample_fw)),
              nofw = sort(sample(seq_len(nrow(sample_fw)), nofw_size)))
for (size_name in names(sizes)) {
  experts_0 <- sample_fw[sizes[[size_name]], ]
  estimates_0 <- matrix(NA_real_, replicates_0, 6,
                        dimnames = list(NULL, c("all", "profession", "house",
                                                "robust", "district", "state")))
  for (r in seq_len(replicates_0)) {
    own_part <- sample(c(-own_size_0, own_size_0), nrow(experts_0), replace = TRUE)
    answers_0 <- draw_answers(as.character(experts_0$resp_uid), own_part,
                              rep(6L, nrow(experts_0)), unexplained)
    prepared <- prepare_answers(experts_0, answers_0, "fw", reference_values)
    measures <- answer_measures(prepared, rep(1, length(prepared$expert_ids)))
    j <- match(heat_pump, prepared$outcomes)
    estimates_0[r, "all"] <- measures[[paste0("expert_explained.", heat_pump, ".all")]]
    estimates_0[r, "profession"] <-
      measures[[paste0("expert_explained.", heat_pump, ".profession")]]
    estimates_0[r, "house"] <- measures[[paste0("house_explained.", heat_pump, ".all")]]
    estimates_0[r, "robust"] <- estimates_0[r, "all"] +
      noise_correction(prepared)[j] - robust_correction(prepared, j)
    estimates_0[r, "district"] <- measures[[paste0("var_b_district.", heat_pump)]]
    estimates_0[r, "state"] <- measures[[paste0("var_b_state.", heat_pump)]]
  }
  size_label <- paste0("Truth 0, ", nrow(experts_0), " experts: ")
  outcomes <- c(outcomes, check_simulated(
    paste0(size_label, "the expert variance all characteristics explain"),
    estimates_0[, "all"], 0
  ))
  outcomes <- c(outcomes, check_simulated(
    paste0(size_label, "the expert variance the profession alone explains"),
    estimates_0[, "profession"], 0
  ))
  outcomes <- c(outcomes, check_simulated(
    paste0(size_label, "the house variance all attributes explain"),
    estimates_0[, "house"], 0
  ))
  outcomes <- c(outcomes, check_simulated(
    paste0(size_label, "the variance of the district's part of the expert effects"),
    estimates_0[, "district"], 0
  ))
  outcomes <- c(outcomes, check_simulated(
    paste0(size_label, "the variance of the state's part of the expert effects"),
    estimates_0[, "state"], 0
  ))
  if (size_name == "nofw") {
    robust <- estimates_0[, "robust"]
    monte_carlo_se <- sd(robust) / sqrt(replicates_0)
    outcomes <- c(outcomes, check(
      paste0(size_label, "with the robust variance (HC0) the expert part would miss"),
      abs(mean(robust)) > 4 * monte_carlo_se
    ))
    cat(sprintf("    mean %.5f, truth 0, Monte Carlo standard error %.5f\n",
                mean(robust), monte_carlo_se))
  }
}

# 8. An expert alone in a level of a characteristic ---------------------------
# One expert of arm fw with a service area of up to 100 km, all others up to 20
# km: that expert is alone in the level, has no fit without them, and takes the
# mean of the others' variances in the noise correction (expert_noise()), which
# counts them.
sample_alone <- sample_fw
sample_alone$service_area <- "Up to 20 km"
sample_alone$service_area[1] <- "Up to 100 km or nationwide"
answers_alone <- draw_answers(as.character(sample_alone$resp_uid),
                              rep(0, nrow(sample_alone)), rep(6L, nrow(sample_alone)),
                              house_effect)
prepared_alone <- prepare_answers(sample_alone, answers_alone, "fw", reference_values)
outcomes <- c(outcomes, check(
  "An expert alone in a level of a characteristic: counted, and the correction a number",
  prepared_alone$expert$n_alone == 1 &&
    all(is.finite(noise_correction(prepared_alone)))
))

# 9. The noise corrections in a bootstrap replicate ----------------------------
# answer_measures() computes the noise correction of both parts anew for the
# experts of each replicate: expert_noise() for the expert part, house_noise()
# for the house part (Max, 2026-12-05). An expert drawn k times counts k times,
# and the k copies are one expert with one noise. Each correction is computed
# here a second way, with the replicate written out as rows, one per draw:
#   - the expert part: each expert's variance from the fit without all of their
#     rows, refitted, or the mean over the others' rows where there is no fit
#     without them; and the variance of the coefficients summed over the
#     experts, each with the sum of their rows;
#   - the house part: each answer, as often as its expert was drawn, regressed on
#     its vignette's dummies, weighted by one over the vignette's rows
#     (lm.wfit()), and the variance of the coefficients clustered by expert, all
#     copies of an expert in one cluster, with G/(G - 1).
# Three replicates of the experts of section 8: one in which the expert alone in
# a level is drawn twice; one in which a level has two experts, of whom the
# replicate draws one twice and the other never, so that the expert is alone
# only in the replicate, as happens in the bootstrap wherever a level has few
# experts; and the estimate itself, where the house part's correction is also
# that of fixest's clustered variance, on which it rested until 2026-12-05. The
# last check shows that answer_measures() takes these corrections off, not those
# at equal weights, which would differ by the amounts printed below it.

#' The constant and the characteristics that answer_measures() keeps for these
#' weights: those that are no combination of the others among the experts
#' drawn (lm.wfit(): weighted least squares, a coefficient of NA for the others)
kept_characteristics <- function(expert, weights) {
  fit <- lm.wfit(cbind(1, expert$Z), expert$shares, weights)
  cbind(1, expert$Z[, !is.na(fit$coefficients[-1, 1]), drop = FALSE])
}

#' The expert part's noise correction and variance explained, by hand
#'
#' @param X       the constant and the characteristics kept, one row per expert
#' @param shares  the shares of the options, one row per expert
#' @param weights how often each expert was drawn
#' @return list: correction and explained, one number per option; n_alone, the
#'   experts drawn who have no fit without them
expert_by_hand <- function(X, shares, weights) {
  drawn <- which(weights > 0)
  copies <- weights[drawn]
  rows <- rep(drawn, copies)
  X_rows <- X[rows, , drop = FALSE]
  shares_rows <- shares[rows, , drop = FALSE]
  variance <- matrix(NA_real_, length(drawn), ncol(shares_rows))
  for (k in seq_along(drawn)) {
    is_other <- rows != drawn[k]
    X_other <- X_rows[is_other, , drop = FALSE]
    # qr()$rank: without the expert, a column is a combination of the others
    if (qr(X_other)$rank < ncol(X_rows)) {
      next
    }
    slopes_other <- solve(crossprod(X_other),
                          crossprod(X_other, shares_rows[is_other, , drop = FALSE]))
    share_k <- shares[drawn[k], ]
    variance[k, ] <- (share_k - colMeans(shares_rows)) *
      (share_k - as.vector(X[drawn[k], ] %*% slopes_other))
  }
  is_alone <- is.na(variance[, 1])
  inverse_rows <- solve(crossprod(X_rows))
  # sweep(): each column less its mean over the rows
  centred_rows <- sweep(X_rows[, -1, drop = FALSE], 2, colMeans(X_rows[, -1, drop = FALSE]))
  Sigma_rows <- crossprod(centred_rows) / nrow(X_rows)
  fitted_rows <- X_rows %*% (inverse_rows %*% crossprod(X_rows, shares_rows))
  correction <- numeric(ncol(shares_rows))
  explained <- numeric(ncol(shares_rows))
  for (j in seq_len(ncol(shares_rows))) {
    variance[is_alone, j] <- sum(copies[!is_alone] * variance[!is_alone, j]) /
      sum(copies[!is_alone])
    middle <- matrix(0, ncol(X_rows), ncol(X_rows))
    for (k in seq_along(drawn)) {
      # The sum of the expert's rows; outer(): its product with itself, a matrix
      row_sum <- copies[k] * X[drawn[k], ]
      middle <- middle + variance[k, j] * outer(row_sum, row_sum)
    }
    V <- inverse_rows %*% middle %*% inverse_rows
    correction[j] <- sum(diag(Sigma_rows %*% V[-1, -1, drop = FALSE]))
    explained[j] <- mean((fitted_rows[, j] - mean(fitted_rows[, j]))^2) - correction[j]
  }
  list(correction = correction, explained = explained, n_alone = sum(is_alone))
}

#' The house part's noise correction and variance explained, by hand
#'
#' @param prepared from prepare_answers()
#' @param weights  how often each expert was drawn
#' @return list: correction and explained, one number per option
house_by_hand <- function(prepared, weights) {
  # rep(): each answer as often as its expert was drawn
  rows <- rep(seq_along(prepared$answer_expert), weights[prepared$answer_expert])
  vignette_rows <- prepared$answer_vignette[rows]
  expert_rows <- prepared$answer_expert[rows]
  X1 <- cbind(1, prepared$house$X)
  X1_rows <- X1[vignette_rows, , drop = FALSE]
  rows_per_vignette <- tabulate(vignette_rows, nrow(X1))
  row_weight <- 1 / rows_per_vignette[vignette_rows]
  answered <- which(rows_per_vignette > 0)
  X1_answered <- X1[answered, , drop = FALSE]
  stopifnot(qr(X1_answered)$rank == ncol(X1))
  bread <- solve(crossprod(X1_rows * row_weight, X1_rows))
  centred <- sweep(X1_answered[, -1, drop = FALSE], 2,
                   colMeans(X1_answered[, -1, drop = FALSE]))
  Sigma <- crossprod(centred) / length(answered)
  n_clusters <- n_distinct(expert_rows)
  correction <- numeric(ncol(prepared$Y))
  explained <- numeric(ncol(prepared$Y))
  for (j in seq_len(ncol(prepared$Y))) {
    fit <- lm.wfit(X1_rows, prepared$Y[rows, j], row_weight)
    middle <- matrix(0, ncol(X1), ncol(X1))
    for (g in unique(expert_rows)) {
      is_g <- expert_rows == g
      score <- colSums(X1_rows[is_g, , drop = FALSE] *
                         (row_weight[is_g] * fit$residuals[is_g]))
      middle <- middle + outer(score, score)
    }
    V <- n_clusters / (n_clusters - 1) * bread %*% middle %*% bread
    correction[j] <- sum(diag(Sigma %*% V[-1, -1, drop = FALSE]))
    fitted <- X1_answered[, -1, drop = FALSE] %*% fit$coefficients[-1]
    explained[j] <- mean((fitted - mean(fitted))^2) - correction[j]
  }
  list(correction = correction, explained = explained)
}

#' The noise correction of the house part at equal weights from fixest's
#' clustered variance, as prepare_answers() computed it until 2026-12-05:
#' feols() of each answer on its vignette's dummies, weighted by one over the
#' vignette's answers, clustered by expert with G/(G - 1) only; 0 for an option
#' that nobody, or everybody, chose, which has no noise to correct
house_fixest <- function(prepared) {
  house_data <- as_tibble(prepared$house$X[prepared$answer_vignette, , drop = FALSE])
  house_data$resp_uid <- prepared$expert_ids[prepared$answer_expert]
  answers_per_vignette <- tabulate(prepared$answer_vignette, length(prepared$vignette_ids))
  house_data$weight <- 1 / answers_per_vignette[prepared$answer_vignette]
  # reformulate(): the formula y ~ the dummies
  house_formula <- reformulate(colnames(prepared$house$X), response = "y")
  n_v <- nrow(prepared$house$X)
  correction <- numeric(ncol(prepared$Y))
  for (j in seq_len(ncol(prepared$Y))) {
    if (n_distinct(prepared$Y[, j]) < 2) {
      next
    }
    house_data$y <- prepared$Y[, j]
    model <- fixest::feols(house_formula, data = house_data, weights = ~weight,
                           cluster = ~resp_uid, ssc = fixest::ssc(K.adj = FALSE))
    kept <- intersect(names(coef(model)), colnames(prepared$house$X))
    Sigma <- cov(prepared$house$X[, kept, drop = FALSE]) * (n_v - 1) / n_v
    correction[j] <- sum(diag(Sigma %*% vcov(model)[kept, kept, drop = FALSE]))
  }
  correction
}

#' The largest difference between two sets of numbers, relative to the largest
#' of the second
relative_difference <- function(x, by_hand) {
  max(abs(x - by_hand)) / max(abs(by_hand))
}

expert <- prepared_alone$expert
n_experts_alone <- length(prepared_alone$expert_ids)
alone_row <- match(as.character(sample_alone$resp_uid[1]),
                   as.character(prepared_alone$expert_ids))
set.seed(20261209)
# tabulate(): how often each expert was drawn
weights_r <- tabulate(sample(n_experts_alone, replace = TRUE), n_experts_alone)
weights_r[alone_row] <- 2
weights_g <- weights_r * expert$in_sample
noise_r <- expert_noise(kept_characteristics(expert, weights_g), expert$shares, weights_g)
expert_hand <- expert_by_hand(kept_characteristics(expert, weights_g), expert$shares,
                              weights_g)
outcomes <- c(outcomes, check(
  "A replicate, an expert alone drawn twice: expert_noise() as by hand",
  relative_difference(noise_r$correction, expert_hand$correction) < 1e-8 &&
    noise_r$n_alone == 1 && expert_hand$n_alone == 1
))
cat(sprintf("    largest relative difference %.2e, experts alone %d\n",
            relative_difference(noise_r$correction, expert_hand$correction),
            noise_r$n_alone))

# Two experts in the far level: at equal weights neither is alone. The replicate
# draws the first twice and the second never.
sample_two <- sample_alone
sample_two$service_area[2] <- "Up to 100 km or nationwide"
prepared_two <- prepare_answers(sample_two, answers_alone, "fw", reference_values)
far_rows <- match(as.character(sample_two$resp_uid[1:2]),
                  as.character(prepared_two$expert_ids))
weights_two <- weights_r
weights_two[far_rows] <- c(2, 0)
weights_two_g <- weights_two * prepared_two$expert$in_sample
noise_two <- expert_noise(kept_characteristics(prepared_two$expert, weights_two_g),
                          prepared_two$expert$shares, weights_two_g)
two_hand <- expert_by_hand(kept_characteristics(prepared_two$expert, weights_two_g),
                           prepared_two$expert$shares, weights_two_g)
outcomes <- c(outcomes, check(
  "A replicate, an expert alone only in it: counted, and expert_noise() as by hand",
  prepared_two$expert$n_alone == 0 && noise_two$n_alone == 1 && two_hand$n_alone == 1 &&
    relative_difference(noise_two$correction, two_hand$correction) < 1e-8
))
cat(sprintf("    alone at equal weights %d, in the replicate %d; largest relative difference %.2e\n",
            prepared_two$expert$n_alone, noise_two$n_alone,
            relative_difference(noise_two$correction, two_hand$correction)))

# The house part, at equal weights against fixest and by hand, and in the
# replicate by hand
equal_weights <- rep(1, n_experts_alone)
house_equal <- house_noise(prepared_alone$house$X, prepared_alone$Y,
                           prepared_alone$answer_expert, prepared_alone$answer_vignette,
                           equal_weights)
house_old <- house_fixest(prepared_alone)
house_equal_hand <- house_by_hand(prepared_alone, equal_weights)
outcomes <- c(outcomes, check(
  "At equal weights: house_noise() as fixest's clustered variance gave it, and as by hand",
  relative_difference(house_equal$correction, house_old) < 1e-8 &&
    relative_difference(house_equal$correction, house_equal_hand$correction) < 1e-8
))
cat(sprintf("    largest relative difference to fixest %.2e, to the hand %.2e\n",
            relative_difference(house_equal$correction, house_old),
            relative_difference(house_equal$correction, house_equal_hand$correction)))
house_r <- house_noise(prepared_alone$house$X, prepared_alone$Y,
                       prepared_alone$answer_expert, prepared_alone$answer_vignette,
                       weights_r)
house_hand <- house_by_hand(prepared_alone, weights_r)
outcomes <- c(outcomes, check(
  "A replicate, an expert drawn twice: house_noise() as by hand",
  relative_difference(house_r$correction, house_hand$correction) < 1e-8
))
cat(sprintf("    largest relative difference %.2e\n",
            relative_difference(house_r$correction, house_hand$correction)))

# answer_measures() in the replicate
measures_r <- answer_measures(prepared_alone, weights_r)
expert_explained_r <- numeric(0)
house_explained_r <- numeric(0)
for (j in seq_along(prepared_alone$outcomes)) {
  expert_explained_r[j] <- measures_r[[paste0("expert_explained.",
                                              prepared_alone$outcomes[j], ".all")]]
  house_explained_r[j] <- measures_r[[paste0("house_explained.",
                                             prepared_alone$outcomes[j], ".all")]]
}
expert_fixed <- relative_difference(noise_correction(prepared_alone), expert_hand$correction)
house_fixed <- relative_difference(house_correction(prepared_alone), house_hand$correction)
outcomes <- c(outcomes, check(
  "A replicate: answer_measures() takes off the corrections of its experts, in both parts",
  relative_difference(expert_explained_r, expert_hand$explained) < 1e-8 &&
    relative_difference(house_explained_r, house_hand$explained) < 1e-8 &&
    expert_fixed > 1e-3 && house_fixed > 1e-3
))
cat(sprintf(paste0("    largest relative difference: expert part %.2e, house part %.2e; ",
                   "the corrections at equal weights would differ by %.1f%% and %.1f%%\n"),
            relative_difference(expert_explained_r, expert_hand$explained),
            relative_difference(house_explained_r, house_hand$explained),
            100 * expert_fixed, 100 * house_fixed))

# 10. The replicates centre on the estimate ------------------------------------
# A correction subtracted from an estimate is computed anew in every bootstrap
# replicate, and its test checks that the replicates centre on the estimate
# (project profile, 2026-12-05). A replicate adds the noise of the coefficients
# a second time, and its own correction, about twice the estimate's, takes both
# off again: the mean over the replicates of the variance explained less its
# correction should be the estimate, up to the Monte Carlo error. Held fixed,
# the estimate's correction would leave the replicates above the estimate by
# about the correction itself; the check shows that it can tell. One data set
# of section 6 (arm fw of the synthetic sample; the attributes explain half of
# the house effects of the heat pump, the profession half of its expert
# effects), all characteristics, 297 replicates.
set.seed(20261215)
own_part <- sample(c(-own_size, own_size), nrow(sample_fw), replace = TRUE)
n_answers <- if_else(runif(nrow(sample_fw)) < 0.1, 3L, 6L)
answers_c <- draw_answers(as.character(sample_fw$resp_uid), profession_part + own_part,
                          n_answers, house_effect)
prepared_c <- prepare_answers(sample_fw, answers_c, "fw", reference_values)
n_experts_c <- length(prepared_c$expert_ids)
j <- match(heat_pump, prepared_c$outcomes)
centring_parts <- c(house = paste0("house_explained.", heat_pump, ".all"),
                    expert = paste0("expert_explained.", heat_pump, ".all"))
estimate_c <- answer_measures(prepared_c, rep(1, n_experts_c))[centring_parts]
names(estimate_c) <- names(centring_parts)
correction_c <- c(house = house_correction(prepared_c)[j],
                  expert = noise_correction(prepared_c)[j])
# Three sets of 99 replicates, each with a seed of its own (bootstrap_weights())
weights_c <- rbind(bootstrap_weights(n_experts_c, seed = 30261215),
                   bootstrap_weights(n_experts_c, seed = 30261216),
                   bootstrap_weights(n_experts_c, seed = 30261217))
corrected_c <- matrix(NA_real_, nrow(weights_c), 2,
                      dimnames = list(NULL, names(centring_parts)))
corrections_r <- corrected_c
for (r in seq_len(nrow(weights_c))) {
  corrected_c[r, ] <- answer_measures(prepared_c, weights_c[r, ])[centring_parts]
  # The corrections that answer_measures() took off in this replicate, as in
  # section 9
  weights_g <- weights_c[r, ] * prepared_c$expert$in_sample
  corrections_r[r, "house"] <- house_noise(prepared_c$house$X, prepared_c$Y,
                                           prepared_c$answer_expert,
                                           prepared_c$answer_vignette,
                                           weights_c[r, ])$correction[j]
  corrections_r[r, "expert"] <- expert_noise(kept_characteristics(prepared_c$expert,
                                                                  weights_g),
                                             prepared_c$expert$shares,
                                             weights_g)$correction[j]
}
# With the estimate's correction held fixed: each replicate's own correction
# added back, the estimate's taken off. sweep(): each column less its number.
held_fixed <- sweep(corrected_c + corrections_r, 2, correction_c)
# Per part: how far the mean of the replicates lies from the estimate, and its
# Monte Carlo standard error, as computed and held fixed
gap <- colMeans(corrected_c) - estimate_c
monte_carlo_se <- apply(corrected_c, 2, sd) / sqrt(nrow(corrected_c))
fixed_gap <- colMeans(held_fixed) - estimate_c
fixed_se <- apply(held_fixed, 2, sd) / sqrt(nrow(held_fixed))
outcomes <- c(outcomes, check(
  "The replicates centre on the estimate in both parts, and held fixed they would not",
  all(abs(gap) <= 4 * monte_carlo_se) && all(abs(fixed_gap) > 4 * fixed_se)
))
for (part_name in names(centring_parts)) {
  cat(sprintf(paste0("    %s part: estimate %.5f; replicates %+.5f from it (Monte Carlo ",
                     "standard error %.5f), held fixed %+.5f (%.5f); a replicate's ",
                     "correction %.2f times the estimate's\n"),
              part_name, estimate_c[[part_name]], gap[[part_name]],
              monte_carlo_se[[part_name]], fixed_gap[[part_name]], fixed_se[[part_name]],
              mean(corrections_r[, part_name]) / correction_c[[part_name]]))
}

# 11. The verdict --------------------------------------------------------------
cat("\n", sum(outcomes), " of ", length(outcomes), " checks passed\n", sep = "")
if (!all(outcomes)) {
  stop(sum(!outcomes), " checks of R_paper/tests/test_estimators.R failed")
}
