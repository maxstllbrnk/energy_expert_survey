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
#          it; an unbounded one always does. A check passes if at least 92% of
#          its 400 data sets with an interval are covered, and if at least half
#          of all its data sets have a bounded interval: an unbounded interval
#          covers whatever the truth, so a check where most are unbounded would
#          say nothing (the second condition: Claude's proposal of 2026-12-04,
#          agreed by Max on 2026-12-05). 400 data sets and a bar of 92% fail a
#          true coverage of 90% about 9 times in 10 and pass a valid 95%
#          interval almost always; the log prints both chances (project
#          profile, 2026-12-05: a coverage check is sized to fail the
#          undercoverage that motivated it). The effects are set large enough
#          for the second condition, each kind of data set large where its own
#          measures are checked.
################################################################################
# Run from the project root, in a session with CLAUDECODE=1, after
# R_paper/02_define_sample.R. The data sets run on N_WORKERS R sessions
# (config.R); with four ($env:EES_N_WORKERS = "4" in PowerShell) the test took
# 34 minutes on 2026-12-05, so it runs when an interval method changes, not with
# every run:
#   Rscript R_paper/tests/test_coverage.R

source(file.path("R_paper", "setup.R"))
if (!USE_SYNTHETIC_DATA) {
  stop("R_paper/tests/test_coverage.R runs on synthetic data only")
}

# 1. Tools, the size of the checks, the design and the house effects -----------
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

# The data sets of each check, and the share of them an interval has to cover.
# pbinom(): the chance of at most so many covered, if each data set is covered
# with the given chance
DATA_SETS <- 400
COVERAGE_BAR <- 0.92
covered_needed <- ceiling(COVERAGE_BAR * DATA_SETS)
cat(sprintf(paste0("A check passes with %d of its %d data sets covered or more: a ",
                   "valid 95%% interval passes with a chance of %.3f; one that covers ",
                   "in 90%% fails with a chance of %.2f, in 91%% with %.2f\n"),
            covered_needed, DATA_SETS,
            pbinom(covered_needed - 1, DATA_SETS, 0.95, lower.tail = FALSE),
            pbinom(covered_needed - 1, DATA_SETS, 0.90),
            pbinom(covered_needed - 1, DATA_SETS, 0.91)))

#' The coverage of a set of intervals: the check, and below it the share of the
#' intervals that cover, the share of the data sets with a bounded interval, the
#' number without an interval (NA: in 03, a reliability that is not positive,
#' where the table shows none) and the median width of the bounded ones
check_coverage <- function(label, low, high, truth) {
  has_interval <- !is.na(low)
  covers <- low[has_interval] <= truth & truth <= high[has_interval]
  is_bounded <- has_interval & is.finite(low) & is.finite(high)
  passed <- check(label, mean(covers) >= COVERAGE_BAR && mean(is_bounded) >= 0.5)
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

#' Answers drawn from a linear probability model: each expert answers
#' n_answers[k] different vignettes, drawn at random; the heat pump with its
#' expert's and its vignette's part of the probability, the first columns of
#' p_expert and p_house, the pellet heating with the second columns, the gas
#' heating with the rest
#'
#' @param expert_ids one per expert
#' @param n_answers  one per expert
#' @param p_expert   one row per expert: the heat pump's and the pellet
#'   heating's part of the probability that comes with the expert
#' @param p_house    one row per vignette of the design: the same for the house
draw_answers <- function(expert_ids, n_answers, p_expert, p_house) {
  answer_expert <- rep(seq_along(expert_ids), n_answers)
  answer_vignette <- integer(length(answer_expert))
  position <- 0
  for (k in seq_along(expert_ids)) {
    # sample.int(): n_answers[k] different vignettes
    answer_vignette[position + seq_len(n_answers[k])] <-
      sample.int(nrow(design), n_answers[k])
    position <- position + n_answers[k]
  }
  p_heat_pump <- p_expert[answer_expert, 1] + p_house[answer_vignette, 1]
  p_pellets <- p_expert[answer_expert, 2] + p_house[answer_vignette, 2]
  stopifnot(all(p_heat_pump >= 0), all(p_pellets >= 0),
            all(p_heat_pump + p_pellets <= 1))
  draw <- runif(length(answer_expert))
  vig_rec <- if_else(draw < p_heat_pump, "Wärmepumpe",
                     if_else(draw < p_heat_pump + p_pellets, "Pelletheizung",
                             "Gasheizung"))
  tibble(resp_uid = expert_ids[answer_expert],
         vignette_id = design$vignette_id[answer_vignette],
         arm = "fw", vig_rec = vig_rec,
         option = unname(OPTION_OF_RECOMMENDATION[vig_rec])) %>%
    left_join(design, by = "vignette_id", relationship = "many-to-one")
}

heat_pump <- OUTCOME_LABELS[["Wärmepumpe"]]
pellets <- OUTCOME_LABELS[["Pelletheizung"]]

# The house effects: a part that the heat demand explains and a part that no
# main effect of the attributes explains (the residuals of a random vector of +1
# and -1 regressed on the dummies of the attributes), of equal variance over the
# vignettes, so the main effects explain half of Var(h). Three sizes, as the
# probabilities have to stay between 0 and 1: large, Var(h) = 0.03, where the
# houses' share is checked against large expert effects; middle, Var(h) =
# 0.025, where it is checked beside a rare option, at a size at which the noise
# correction is a larger part of the variance explained; small, Var(h) =
# 0.0025, where only the experts' shares are checked. At the size of the smaller
# arm a share of a Var(h) of 0.0075 was unbounded in 39 of 40 data sets, and
# one of 0.015 in 20 of 40 (two trial runs of 2026-12-05, not kept): below
# about 0.02 the arm cannot carry the share, and the check would say nothing.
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
house_middle <- sqrt(0.0125) * (linear_part + unexplained)
house_small <- sqrt(0.00125) * (linear_part + unexplained)

# 2. The shares of 05_model_free.R ---------------------------------------------
# Each data set draws as many experts as the arm without district heating has,
# with replacement, from arm fw of the synthetic sample, with their
# characteristics, districts and states: the experts are a sample, as the
# bootstrap takes them, so the truth is that of arm fw's experts, the
# population of the test. Until 2026-12-05 the test held one draw of experts
# fixed, so that the bootstrap, which draws the experts and their
# characteristics anew, was wider than the spread over the data sets. One in ten
# experts answers three vignettes, the others six. Four kinds of data set (the
# redraw of the experts and the fourth kind: Claude's proposals of 2026-12-05,
# agreed by Max the same day):
#   houses: the large house effects for the heat pump, and an expert effect of
#   +0.05 or -0.05 at random. The truth: the main effects of the attributes
#   explain half of the house effects' variance;
#   with the profession: the small house effects, and an expert effect of
#   0.15 for an HVAC installer and -0.10 for a chimney sweep against an energy
#   adviser, centred and scaled to a variance of 0.015 over the population,
#   plus the expert's own part of +s or -s at random, s^2 = 0.015. The truth:
#   the profession, and all characteristics together, explain half of the
#   expert effects' variance;
#   without the profession: the small house effects, and the expert's own part
#   only, +s or -s with s^2 = 0.03. The truth: neither the characteristics nor
#   the district nor the state explain any of it;
#   rare: the pellet heating is rare and a few experts name it again and again,
#   as with an option that few recommend. An expert names it with probability
#   0.35 with a chance that depends on the profession (energy advisers 0.5, the
#   others 0.03), and with 0.03 otherwise, at every house; so the expert effects
#   are far from normal. The truth: the profession, and all characteristics
#   together, explain sum_g pi_g (q_g - q)^2 / (q (1 - q)) of their variance, with
#   pi_g the population's share of profession g, q_g its chance and q the mean
#   chance. The heat pump has 0.35, the middle house effects and no expert
#   effect. The truth: the main effects explain half of its house effects'
#   variance.
# In the first three kinds the gas heating has 0.22 less half the heat pump's
# expert effect, and the pellet heating the rest. Each data set seeds its draws
# itself, and its bootstrap with a seed of its own (bootstrap_measures()), so
# that the data sets do not share one set of replicates.
sample_all <- readRDS(file.path(CLEAN_DATA_DIR, "sample.rds"))
reference_values <- readRDS(file.path(CLEAN_DATA_DIR, "reference_values.rds"))
sample_fw <- sample_all %>%
  filter(as.character(arm) == "fw")
nofw_size <- sum(as.character(sample_all$arm) == "nofw")
coded <- code_characteristics(sample_fw, reference_values, "fw")
profession_part <- 0.15 * coded$is_hvac - 0.10 * coded$is_sweep
profession_part <- profession_part - mean(profession_part)
profession_part <- profession_part * sqrt(0.015 / population_variance(profession_part))
rare_chance <- c("Energy advisers" = 0.5, "HVAC installers" = 0.03,
                 "Chimney sweeps" = 0.03)
group_share <- numeric(0)
for (group in names(rare_chance)) {
  group_share[group] <- mean(as.character(sample_fw$expert_group) == group)
}
stopifnot(abs(sum(group_share) - 1) < 1e-12)
mean_chance <- sum(group_share * rare_chance)
truth_rare <- sum(group_share * (rare_chance - mean_chance)^2) /
  (mean_chance * (1 - mean_chance))

kinds <- c("houses", "with", "without", "rare")
kind_labels <- c(houses = "", with = " (with the profession)",
                 without = " (without the profession)", rare = " (a rare option)")
shares <- tribble(
  ~kind,     ~outcome,  ~label,                                              ~numerator,                       ~denominator,                   ~truth,
  "houses",  heat_pump, "the house variance all attributes explain",         "house_explained.%s.all",         "house_explained.%s.variance",  0.5,
  "with",    heat_pump, "the expert variance all characteristics explain",   "expert_explained.%s.all",        "expert_explained.%s.variance", 0.5,
  "with",    heat_pump, "the expert variance the profession alone explains", "expert_explained.%s.profession", "expert_explained.%s.variance", 0.5,
  "without", heat_pump, "the expert variance all characteristics explain",   "expert_explained.%s.all",        "expert_explained.%s.variance", 0,
  "without", heat_pump, "the expert variance the profession alone explains", "expert_explained.%s.profession", "expert_explained.%s.variance", 0,
  "without", heat_pump, "the district's part of the expert effects",         "var_b_district.%s",              "var_a_district.%s",            0,
  "without", heat_pump, "the state's part of the expert effects",            "var_b_state.%s",                 "var_a_state.%s",               0,
  "rare",    heat_pump, "the house variance all attributes explain, Var(h) 0.025", "house_explained.%s.all",   "house_explained.%s.variance",  0.5,
  "rare",    pellets,   "the pellet heating's expert variance all characteristics explain", "expert_explained.%s.all", "expert_explained.%s.variance", truth_rare,
  "rare",    pellets,   "the pellet heating's expert variance the profession explains", "expert_explained.%s.profession", "expert_explained.%s.variance", truth_rare
)

#' One data set of 05: its experts, their answers as its kind says, and
#' Fieller's interval of each share checked on that kind
#'
#' @param task list: kind, and d, the number of the data set
#' @return numeric vector, the low and the high bound of each share of
#'   `shares`, NA for the shares of other kinds
coverage_05 <- function(task) {
  k <- match(task$kind, kinds)
  set.seed(20261210 + 1000 * k + task$d)
  # The experts, drawn with replacement, each under a name of their own
  drawn <- sample(nrow(sample_fw), nofw_size, replace = TRUE)
  experts <- sample_fw[drawn, ]
  experts$resp_uid <- paste0("expert_", seq_len(nofw_size))
  signs <- sample(c(-1, 1), nofw_size, replace = TRUE)
  p_expert <- matrix(0, nofw_size, 2)
  p_house <- matrix(0, nrow(design), 2)
  if (task$kind == "rare") {
    chance <- rare_chance[as.character(experts$expert_group)]
    names_often <- runif(nofw_size) < chance
    p_expert[, 1] <- 0.35
    p_expert[, 2] <- 0.03 + 0.32 * names_often
    p_house[, 1] <- house_middle
  } else {
    if (task$kind == "houses") {
      expert_effect <- 0.05 * signs
      house_effect <- house_large
    } else if (task$kind == "with") {
      expert_effect <- profession_part[drawn] + sqrt(0.015) * signs
      house_effect <- house_small
    } else {
      expert_effect <- sqrt(0.03) * signs
      house_effect <- house_small
    }
    p_expert[, 1] <- 0.42 + expert_effect
    p_expert[, 2] <- 0.36 - expert_effect / 2
    p_house[, 1] <- house_effect
    p_house[, 2] <- -house_effect
  }
  n_answers <- if_else(runif(nofw_size) < 0.1, 3L, 6L)
  answers <- draw_answers(experts$resp_uid, n_answers, p_expert, p_house)
  prepared <- prepare_answers(experts, answers, "fw", reference_values)
  measured <- bootstrap_measures(prepared, seed = 30261210 + 1000 * k + task$d)
  bounds <- rep(NA_real_, 2 * nrow(shares))
  for (s in which(shares$kind == task$kind)) {
    numerator <- sprintf(shares$numerator[s], shares$outcome[s])
    denominator <- sprintf(shares$denominator[s], shares$outcome[s])
    bounds[c(2 * s - 1, 2 * s)] <- fieller_interval(
      measured$estimate[[numerator]], measured$estimate[[denominator]],
      measured$replicates[, numerator], measured$replicates[, denominator]
    )
  }
  bounds
}

# 3. The corrected slope and correlation of 03_describe_sample.R ----------------
# As many experts as the smallest comparison of 03 has in the arm without
# district heating (an arm and question: the professions asked, six answers, a
# heat pump share given), six answers each, the small house effects, an expert
# effect of +s or -s at random with s^2 = 0.03, and an own heat pump share of
# 30 + 100 a plus noise with a standard deviation of 15 points. The truth: the
# corrected slope 1, the corrected correlation 100 s / (100^2 s^2 + 15^2)^(1/2),
# the correlation of the own share with the expert effect. Neither depends on
# the characteristics, so the experts are drawn once.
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

#' One data set of 03: the answers and the own shares, and Fieller's intervals
#' of the corrected slope and correlation of the heat pump
#'
#' @param d the number of the data set
#' @return c(slope low, slope high, correlation low, correlation high)
coverage_03 <- function(d) {
  set.seed(20261211 + d)
  expert_effect <- sample(c(-effect_size, effect_size), panel_size, replace = TRUE)
  p_expert <- cbind(0.42 + expert_effect, 0.36 - expert_effect / 2)
  p_house <- cbind(house_small, -house_small)
  answers <- draw_answers(as.character(experts_03$resp_uid),
                          rep(N_VIGNETTES, panel_size), p_expert, p_house)
  prepared <- prepare_answers(experts_03, answers, "fw", regressions = FALSE)
  # The own share, in the order of prepared$expert_ids
  effect_of <- expert_effect[match(prepared$expert_ids, experts_03$resp_uid)]
  own <- matrix(30 + 100 * effect_of + rnorm(length(effect_of), 0, noise_size),
                ncol = 1, dimnames = list(NULL, heat_pump))
  validation <- practice_validation(prepared, own, rep(TRUE, length(effect_of)),
                                    seed = 30261211 + d)
  c(validation$corrected_slope_low, validation$corrected_slope_high,
    validation$corrected_correlation_low, validation$corrected_correlation_high)
}

# 4. The data sets, on N_WORKERS R sessions -------------------------------------
# makeCluster(): starts the sessions, with --vanilla so that each is ready at
# once, as in post_estimation(); clusterCall(): calls a function in each, here
# to give it this session's folder and package library; clusterEvalQ(): runs
# setup.R in each; clusterExport(): copies these objects into each;
# parLapply(): lapply on the sessions. stopCluster(): ends them.
tasks_05 <- list()
for (kind in kinds) {
  for (d in seq_len(DATA_SETS)) {
    tasks_05[[length(tasks_05) + 1]] <- list(kind = kind, d = d)
  }
}
started <- Sys.time()
cluster <- parallel::makeCluster(N_WORKERS, rscript_args = "--vanilla")
invisible(parallel::clusterCall(cluster, setwd, getwd()))
invisible(parallel::clusterCall(cluster, .libPaths, .libPaths()))
invisible(parallel::clusterEvalQ(cluster, source(file.path("R_paper", "setup.R"))))
parallel::clusterExport(cluster, c(
  "design", "draw_answers", "house_large", "house_middle", "house_small",
  "heat_pump", "sample_fw", "nofw_size", "reference_values", "profession_part",
  "rare_chance", "kinds", "shares", "coverage_05", "experts_03", "panel_size",
  "effect_size", "noise_size", "coverage_03"
))
bounds_05 <- parallel::parLapply(cluster, tasks_05, coverage_05)
bounds_03 <- parallel::parLapply(cluster, seq_len(DATA_SETS), coverage_03)
parallel::stopCluster(cluster)
cat(sprintf("%d data sets of each kind for 05 and %d for 03 on %d R sessions, %.0f minutes\n",
            DATA_SETS, DATA_SETS, N_WORKERS,
            as.numeric(difftime(Sys.time(), started, units = "mins"))))

# 5. The checks ----------------------------------------------------------------
# One row per data set of 05, two columns per share; rbind(): the vectors one
# below the other
bounds_05 <- do.call(rbind, bounds_05)
task_kind <- character(0)
for (task in tasks_05) {
  task_kind <- c(task_kind, task$kind)
}
cat("05_model_free.R:", DATA_SETS, "data sets of each kind,", nofw_size,
    "experts each,", AGREEMENT_REPLICATES, "bootstrap replicates each;",
    sprintf("the truth of a rare option %.3f\n", truth_rare))
for (s in seq_len(nrow(shares))) {
  of_kind <- task_kind == shares$kind[s]
  outcomes <- c(outcomes, check_coverage(
    paste0("Fieller's interval covers ", shares$label[s], ", ",
           round(100 * shares$truth[s], 1), "%", kind_labels[[shares$kind[s]]]),
    bounds_05[of_kind, 2 * s - 1], bounds_05[of_kind, 2 * s], shares$truth[s]
  ))
}
bounds_03 <- do.call(rbind, bounds_03)
cat("03_describe_sample.R:", DATA_SETS, "data sets of", panel_size, "experts,",
    AGREEMENT_REPLICATES, "bootstrap replicates each\n")
outcomes <- c(outcomes, check_coverage(
  "Fieller's interval covers the corrected slope, 1",
  bounds_03[, 1], bounds_03[, 2], truth_slope
))
outcomes <- c(outcomes, check_coverage(
  sprintf("Fieller's interval covers the corrected correlation, %.3f", truth_correlation),
  bounds_03[, 3], bounds_03[, 4], truth_correlation
))

# 6. The verdict ---------------------------------------------------------------
cat("\n", sum(outcomes), " of ", length(outcomes), " checks passed\n", sep = "")
if (!all(outcomes)) {
  stop(sum(!outcomes), " checks of R_paper/tests/test_coverage.R failed")
}
