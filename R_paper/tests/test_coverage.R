################################################################################
# test_coverage.R — do Fieller's intervals cover a known truth at the size of
#                   the smaller arm?
# Inputs : sample.rds and reference_values.rds of a synthetic run
#          (R_paper/02_define_sample.R)
# Outputs: one line per check in the log; no files. Stops at the end if a check
#          failed.
# Checks : Fieller's intervals (fieller_interval(), functions/model_free.R)
#          replaced the percentile intervals agreed on 2026-12-04, so each use is
#          checked for coverage at a known truth at the size of the smaller arm
#          (project profile, 2026-12-04): the shares of 05_model_free.R (the
#          parts that the attributes and the characteristics explain, the
#          district's and the state's part of the expert effects) and the
#          corrected slope and correlation of 03_describe_sample.R
#          (practice_validation()). An interval covers if the truth lies within
#          it; an unbounded one always does. A check passes if at least 90% of
#          the data sets with an interval are covered, which a valid 95% interval
#          misses with a chance of about 1 in 100, and if at least half of all
#          data sets have a bounded interval: an unbounded interval covers
#          whatever the truth, so a check where most are unbounded would say
#          nothing (the second condition is Claude's proposal, open,
#          2026-12-04). The effects are set large enough for that, each kind of
#          data set large where its own measures are checked.
################################################################################
# Run from the project root, in a session with CLAUDECODE=1, after
# R_paper/02_define_sample.R. It takes about twenty minutes, so it runs when an
# interval method changes, not with every run:
#   Rscript R_paper/tests/test_coverage.R

source(file.path("R_paper", "setup.R"))
if (!USE_SYNTHETIC_DATA) {
  stop("R_paper/tests/test_coverage.R runs on synthetic data only")
}

# 1. Tools, the design and the house effects -----------------------------------
#' One line of the log, and whether the check passed
check <- function(label, passed) {
  passed <- isTRUE(passed)
  cat(sprintf("%-88s %s\n", label, if (passed) "PASS" else "FAIL"))
  passed
}

#' The variance over the houses or the experts, each with equal weight
population_variance <- function(x) {
  mean((x - mean(x))^2)
}

#' The coverage of a set of intervals: the check, and below it the share of the
#' intervals that cover, the share of the data sets with a bounded interval, the
#' number without an interval (NA: in 03, a reliability that is not positive,
#' where the table shows none) and the median width of the bounded ones
check_coverage <- function(label, low, high, truth) {
  has_interval <- !is.na(low)
  covers <- low[has_interval] <= truth & truth <= high[has_interval]
  is_bounded <- has_interval & is.finite(low) & is.finite(high)
  passed <- check(label, mean(covers) >= 0.9 && mean(is_bounded) >= 0.5)
  cat(sprintf("    covered %.1f%%, bounded %.1f%%, no interval %d, median width %.3f\n",
              100 * mean(covers), 100 * mean(is_bounded), sum(!has_interval),
              median(high[is_bounded] - low[is_bounded])))
  passed
}

outcomes <- logical(0)

# The 128 vignettes of the design (as in tests/test_estimators.R).
# expand.grid(): one row per combination of the levels.
levels_of <- list()
for (attribute in unique(DESIGN_LEVELS$attribute)) {
  levels_of[[attribute]] <- DESIGN_LEVELS$level[DESIGN_LEVELS$attribute == attribute]
}
combinations <- as_tibble(expand.grid(levels_of, stringsAsFactors = FALSE))
design <- combinations[is_in_design(combinations), ]
design$vignette_id <- seq_len(nrow(design))
stopifnot(nrow(design) == 128)

#' Answers drawn from a linear probability model as in tests/test_estimators.R,
#' with the expert effect taken from the gas and the pellet heating in equal
#' halves, to leave room for the larger effects below: each expert answers
#' n_answers[k] different vignettes, drawn at random; the heat pump with
#' probability 0.42 + a + h, the gas heating with 0.22 - a/2, the pellet heating
#' with the rest, 0.36 - a/2 - h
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
  p_heat_pump <- 0.42 + expert_effect[answer_expert] + house_effect[answer_vignette]
  p_gas <- 0.22 - expert_effect[answer_expert] / 2
  stopifnot(all(p_heat_pump >= 0), all(p_gas >= 0), all(p_heat_pump + p_gas <= 1))
  draw <- runif(length(answer_expert))
  vig_rec <- if_else(draw < p_heat_pump, "Wärmepumpe",
                     if_else(draw < p_heat_pump + p_gas, "Gasheizung", "Pelletheizung"))
  tibble(resp_uid = expert_ids[answer_expert],
         vignette_id = design$vignette_id[answer_vignette],
         arm = "fw", vig_rec = vig_rec,
         option = unname(OPTION_OF_RECOMMENDATION[vig_rec])) %>%
    left_join(design, by = "vignette_id", relationship = "many-to-one")
}

heat_pump <- OUTCOME_LABELS[["Wärmepumpe"]]

# The house effects: a part that the heat demand explains and a part that no
# main effect of the attributes explains (the residuals of a random vector of +1
# and -1 regressed on the dummies of the attributes), of equal variance over the
# vignettes, so the main effects explain half of Var(h). Large, Var(h) = 0.03,
# where the houses' share is checked; small, Var(h) = 0.0025, elsewhere, as the
# probabilities have to stay between 0 and 1.
set.seed(20261209)
dummies <- attribute_dummies(design)
is_demand <- dummies$dummy_levels$attribute == "att_heat_demand"
linear_part <- as.vector(dummies$values[, is_demand] %*% c(0.08, -0.06))
linear_part <- linear_part - mean(linear_part)
linear_part <- linear_part / sqrt(population_variance(linear_part))
# lm.fit(): least squares; its residuals are uncorrelated with every dummy
unexplained <- lm.fit(cbind(1, dummies$values),
                      sample(c(-1, 1), nrow(design), replace = TRUE))$residuals
unexplained <- unexplained / sqrt(population_variance(unexplained))
house_large <- sqrt(0.015) * (linear_part + unexplained)
house_small <- sqrt(0.00125) * (linear_part + unexplained)

# 2. The shares of 05_model_free.R ---------------------------------------------
# As many experts of arm fw of the synthetic sample as the arm without district
# heating has, drawn once, with their characteristics, districts and states; one
# in ten answers three vignettes, the others six. Three kinds of data set:
#   houses: the large house effects, and an expert effect of +0.05 or -0.05 at
#   random. The truth: the main effects of the attributes explain half of the
#   house effects' variance;
#   with the profession: the small house effects, and an expert effect of
#   0.15 for an HVAC installer and -0.10 for a chimney sweep against an energy
#   adviser, centred and scaled to a variance of 0.015, plus the expert's own
#   part of +s or -s at random, s^2 = 0.015. The truth: the profession, and all
#   characteristics together, explain half of the expert effects' variance;
#   without the profession: the small house effects, and the expert's own part
#   only, +s or -s with s^2 = 0.03. The truth: neither the characteristics nor
#   the district nor the state explain any of it.
# Two kinds for the experts, as the synthetic districts mix the professions by
# chance, so that a part of the profession would give the district a small part
# of its own. bootstrap_weights() sets the seed to AGREEMENT_SEED before its
# draws, as in 05, so every data set has the same replicates of the experts;
# each data set seeds its own answers.
sample_all <- readRDS(file.path(CLEAN_DATA_DIR, "sample.rds"))
reference_values <- readRDS(file.path(CLEAN_DATA_DIR, "reference_values.rds"))
sample_fw <- sample_all %>%
  filter(as.character(arm) == "fw")
nofw_size <- sum(as.character(sample_all$arm) == "nofw")
set.seed(20261210)
experts <- sample_fw[sort(sample(seq_len(nrow(sample_fw)), nofw_size)), ]
coded <- code_characteristics(experts, reference_values, "fw")
profession_part <- 0.15 * coded$is_hvac - 0.10 * coded$is_sweep
profession_part <- profession_part - mean(profession_part)
profession_part <- profession_part * sqrt(0.015 / population_variance(profession_part))
kinds <- c("houses", "with", "without")
kind_labels <- c(houses = "", with = " (with the profession)",
                 without = " (without the profession)")
shares <- tribble(
  ~kind,     ~label,                                              ~numerator,                       ~denominator,                   ~truth,
  "houses",  "the house variance all attributes explain",         "house_explained.%s.all",         "house_explained.%s.variance",  0.5,
  "with",    "the expert variance all characteristics explain",   "expert_explained.%s.all",        "expert_explained.%s.variance", 0.5,
  "with",    "the expert variance the profession alone explains", "expert_explained.%s.profession", "expert_explained.%s.variance", 0.5,
  "without", "the expert variance all characteristics explain",   "expert_explained.%s.all",        "expert_explained.%s.variance", 0,
  "without", "the expert variance the profession alone explains", "expert_explained.%s.profession", "expert_explained.%s.variance", 0,
  "without", "the district's part of the expert effects",         "var_b_district.%s",              "var_a_district.%s",            0,
  "without", "the state's part of the expert effects",            "var_b_state.%s",                 "var_a_state.%s",               0
)
data_sets_05 <- 100
low_05 <- matrix(NA_real_, data_sets_05, nrow(shares))
high_05 <- matrix(NA_real_, data_sets_05, nrow(shares))
for (k in seq_along(kinds)) {
  of_kind <- which(shares$kind == kinds[k])
  for (d in seq_len(data_sets_05)) {
    set.seed(20261210 + 1000 * k + d)
    signs <- sample(c(-1, 1), nrow(experts), replace = TRUE)
    if (kinds[k] == "houses") {
      expert_effect <- 0.05 * signs
      house_effect <- house_large
    } else if (kinds[k] == "with") {
      expert_effect <- profession_part + sqrt(0.015) * signs
      house_effect <- house_small
    } else {
      expert_effect <- sqrt(0.03) * signs
      house_effect <- house_small
    }
    n_answers <- if_else(runif(nrow(experts)) < 0.1, 3L, 6L)
    answers <- draw_answers(as.character(experts$resp_uid), expert_effect, n_answers,
                            house_effect)
    prepared <- prepare_answers(experts, answers, "fw", reference_values)
    measured <- bootstrap_measures(prepared)
    for (s in of_kind) {
      numerator <- sprintf(shares$numerator[s], heat_pump)
      denominator <- sprintf(shares$denominator[s], heat_pump)
      bounds <- fieller_interval(measured$estimate[[numerator]],
                                 measured$estimate[[denominator]],
                                 measured$replicates[, numerator],
                                 measured$replicates[, denominator])
      low_05[d, s] <- bounds[1]
      high_05[d, s] <- bounds[2]
    }
  }
}
cat("05_model_free.R:", data_sets_05, "data sets of each kind,", nrow(experts),
    "experts,", AGREEMENT_REPLICATES, "bootstrap replicates each\n")
for (s in seq_len(nrow(shares))) {
  outcomes <- c(outcomes, check_coverage(
    paste0("Fieller's interval covers ", shares$label[s], ", ",
           100 * shares$truth[s], "%", kind_labels[[shares$kind[s]]]),
    low_05[, s], high_05[, s], shares$truth[s]
  ))
}

# 3. The corrected slope and correlation of 03_describe_sample.R ----------------
# As many experts as the smallest comparison of 03 has in the arm without
# district heating (an arm and question: the professions asked, six answers, a
# heat pump share given), six answers each, the small house effects, an expert
# effect of +s or -s at random with s^2 = 0.03, and an own heat pump share of
# 30 + 100 a plus noise with a standard deviation of 15 points. The truth: the
# corrected slope 1, the corrected correlation 100 s / (100^2 s^2 + 15^2)^(1/2),
# the correlation of the own share with the expert effect.
nofw_six <- sample_all %>%
  filter(as.character(arm) == "nofw", n_answered == N_VIGNETTES)
size_q10b <- sum(nofw_six$expert_group %in% c("Energy advisers", "Chimney sweeps") &
                   !is.na(nofw_six$adv_share_hp_filled))
size_q11b <- sum(nofw_six$expert_group == "HVAC installers" &
                   !is.na(nofw_six$mix25_hp_filled))
panel_size <- min(size_q10b, size_q11b)
effect_size <- sqrt(0.03)
noise_size <- 15
truth_slope <- 1
truth_correlation <- 100 * effect_size / sqrt((100 * effect_size)^2 + noise_size^2)
set.seed(20261211)
experts_03 <- sample_fw[sort(sample(seq_len(nrow(sample_fw)), panel_size)), ]
data_sets_03 <- 200
bounds_03 <- matrix(NA_real_, data_sets_03, 4,
                    dimnames = list(NULL, c("slope_low", "slope_high",
                                            "correlation_low", "correlation_high")))
for (d in seq_len(data_sets_03)) {
  set.seed(20261211 + d)
  expert_effect <- sample(c(-effect_size, effect_size), panel_size, replace = TRUE)
  answers <- draw_answers(as.character(experts_03$resp_uid), expert_effect,
                          rep(N_VIGNETTES, panel_size), house_small)
  prepared <- prepare_answers(experts_03, answers, "fw", regressions = FALSE)
  # The own share, in the order of prepared$expert_ids
  effect_of <- expert_effect[match(prepared$expert_ids, experts_03$resp_uid)]
  own <- matrix(30 + 100 * effect_of + rnorm(length(effect_of), 0, noise_size),
                ncol = 1, dimnames = list(NULL, heat_pump))
  validation <- practice_validation(prepared, own, rep(TRUE, length(effect_of)))
  bounds_03[d, ] <- c(validation$corrected_slope_low, validation$corrected_slope_high,
                      validation$corrected_correlation_low,
                      validation$corrected_correlation_high)
}
cat("03_describe_sample.R:", data_sets_03, "data sets of", panel_size, "experts,",
    AGREEMENT_REPLICATES, "bootstrap replicates each\n")
outcomes <- c(outcomes, check_coverage(
  "Fieller's interval covers the corrected slope, 1",
  bounds_03[, "slope_low"], bounds_03[, "slope_high"], truth_slope
))
outcomes <- c(outcomes, check_coverage(
  sprintf("Fieller's interval covers the corrected correlation, %.3f", truth_correlation),
  bounds_03[, "correlation_low"], bounds_03[, "correlation_high"], truth_correlation
))

# 4. The verdict ---------------------------------------------------------------
cat("\n", sum(outcomes), " of ", length(outcomes), " checks passed\n", sep = "")
if (!all(outcomes)) {
  stop(sum(!outcomes), " checks of R_paper/tests/test_coverage.R failed")
}
