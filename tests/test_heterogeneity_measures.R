################################################################################
# test_heterogeneity_measures.R — the measures of R1 and R2 on the synthetic run
# Inputs : the synthetic run of the grouped fw script in OUTPUT_DIR
#          (district_heating_grouped: r1_yd, r2_yd, r2_bafa, r2_slopes,
#          r2_trimmed, each with results.rds, scores.rds and model.rds)
# Outputs: <OUTPUT_DIR>/test_heterogeneity/, with copies of those models
# Checks : the identities between the measures (P90/P10 and the MOR read one
#          SD; a technology against the reference is its pair with the
#          reference; the sum over pairs; the shares of house, expert and noise
#          add to 1; the Shapley parts add to share (b)); the SDs equal those of
#          results.rds; the house MOR recomputed with its noise taken off, and
#          the demand OR, signed; the unit of the probability of superiority; the
#          variance of the shift, computed again from the utilities; the saved
#          measures are loaded when nothing changed; the stops for a larger model
#          that adds nothing, stands on another sample, adds a term of the house,
#          or adds a term no characteristic lists, for scores of another model or
#          not those of the results, and for data without every house
################################################################################
# About a minute. Run the estimation scripts on the synthetic data first (both
# passes), as the test reads their models.

source(file.path("R", "setup.R"))
# It copies models with their data and each expert's scores, so it never runs
# on the real data (project profile)
if (!USE_SYNTHETIC_DATA) {
  stop("This test copies models and their scores: run it on the synthetic data ",
       "only (CLAUDECODE=1)")
}
source_dir <- file.path(OUTPUT_DIR, "district_heating_grouped")
test_dir <- file.path(OUTPUT_DIR, "test_heterogeneity")
test_models <- c("r1_yd", "r2_yd", "r2_bafa", "r2_slopes", "r2_trimmed")
problems <- character(0)
check <- function(ok, what) {
  if (!isTRUE(ok)) {
    problems <<- c(problems, what)
    message("FAILED: ", what)
  } else {
    message("ok: ", what)
  }
}

# 1. The models, copied ---------------------------------------------------------
# Copies, so that the measures written here stay apart from the run's.
# file.copy(recursive = TRUE): copies each folder with its files.
if (!all(dir.exists(file.path(source_dir, test_models)))) {
  stop("The synthetic run lacks a model of ", paste(test_models, collapse = ", "),
       " in ", source_dir, ": run both passes of the grouped fw script first")
}
unlink(test_dir, recursive = TRUE)
dir.create(test_dir, recursive = TRUE)
is_copied <- file.copy(file.path(source_dir, test_models), test_dir,
                       recursive = TRUE)
if (!all(is_copied)) {
  stop("Could not copy the models into ", test_dir)
}
# The synthetic run of 2026-11-29 predates Q22 as one dummy (commit a4214e3), so
# its main model still has education_master; a later run has only
# education_university
test_columns <- CHARACTERISTIC_COLUMNS
test_columns$education <- c(test_columns$education, "education_master")

# 2. The measures --------------------------------------------------------------
comparisons <- tribble(
  ~smaller, ~larger,
  "r1_yd",  "r2_yd",
  "r2_yd",  "r2_bafa"
)
measures <- heterogeneity_measures(test_dir, comparisons, test_columns,
                                   force = TRUE)
spread <- measures$spread
explained <- measures$explained
check(nrow(measures$comparisons) == 2, "both comparisons computed")

# 3. Identities ----------------------------------------------------------------
# (a) P90/P10 and the MOR are exp(c sd), with c = 2 z_0.9 and sqrt(2) z_0.75
per_technology <- spread %>%
  filter(measure %in% c("sd", "p90_p10", "mor", "icc", "share_house",
                        "share_expert", "share_noise")) %>%
  select(model, measure, technology_1, estimate) %>%
  pivot_wider(names_from = measure, values_from = estimate)
check(max(abs(log(per_technology$p90_p10) - 2 * qnorm(0.9) * per_technology$sd)) < 1e-10,
      "P90/P10 = exp(2.56 sd)")
check(max(abs(log(per_technology$mor) - sqrt(2) * qnorm(0.75) * per_technology$sd)) < 1e-10,
      "MOR = exp(0.95 sd)")
# (b) The shares of house, expert and noise add to 1, and the ICC is the expert's
# part of expert and noise
check(max(abs(per_technology$share_house + per_technology$share_expert +
                per_technology$share_noise - 1)) < 1e-10,
      "house, expert and noise add to 1")
check(max(abs(per_technology$icc - per_technology$share_expert /
                (per_technology$share_expert + per_technology$share_noise))) < 1e-10,
      "ICC = expert / (expert + noise)")
# (c) A technology against the reference is its pair with the reference
reference <- readRDS(file.path(test_dir, "r1_yd", "results.rds"))$reference
pairs_with_reference <- spread %>%
  filter(measure == "pair_sd", technology_2 == reference) %>%
  select(model, technology_1, pair_sd = estimate)
joined <- per_technology %>%
  inner_join(pairs_with_reference, by = c("model", "technology_1"))
check(nrow(joined) == nrow(per_technology) &&
        max(abs(joined$sd - joined$pair_sd)) < 1e-10,
      "the pair with the reference is the technology's sd")
# (d) The sum over pairs is the sum of the pairs' variances
sums <- spread %>%
  filter(measure == "pair_sd") %>%
  group_by(model) %>%
  summarise(sum_of_squares = sum(estimate^2)) %>%
  ungroup() %>%
  inner_join(spread %>% filter(measure == "sum_pairs") %>%
               select(model, sum_pairs = estimate), by = "model")
check(max(abs(sums$sum_of_squares - sums$sum_pairs)) < 1e-8,
      "sum over pairs = sum of the pairs' variances")
# (d') The headline sum: over the pairs of technologies, no recommendation left
# out (Max, 2026-12-01)
technology_sums <- spread %>%
  filter(measure == "pair_sd", technology_1 != NO_RECOMMENDATION,
         technology_2 != NO_RECOMMENDATION) %>%
  group_by(model) %>%
  summarise(sum_of_squares = sum(estimate^2)) %>%
  ungroup() %>%
  inner_join(spread %>% filter(measure == "sum_pairs_technologies") %>%
               select(model, sum_pairs = estimate), by = "model")
check(nrow(technology_sums) == length(unique(spread$model)) &&
        max(abs(technology_sums$sum_of_squares - technology_sums$sum_pairs)) < 1e-8,
      "sum over the pairs of technologies = their variances without no recommendation")
# (e) The SDs equal those post_estimation() saved
for (model_name in unique(spread$model)) {
  results <- readRDS(file.path(test_dir, model_name, "results.rds"))
  saved <- results$constant_table %>%
    filter(type == "sd") %>%
    mutate(technology_1 = str_replace(parameter, "^sd\\.\\(Intercept\\):", ""))
  ours <- per_technology %>%
    filter(model == model_name) %>%
    inner_join(saved, by = "technology_1")
  check(nrow(ours) == nrow(saved) && max(abs(ours$sd - ours$estimate)) < 1e-10,
        paste("the SDs of", model_name, "equal results.rds"))
}
# (f) The variances of the smaller model in a comparison are its spread's
r1_variances <- explained %>%
  filter(comparison == "r1_yd_r2_yd", measure == "var_smaller",
         technology_2 == reference) %>%
  inner_join(per_technology %>% filter(model == "r1_yd"), by = "technology_1")
check(max(abs(r1_variances$estimate - r1_variances$sd^2)) < 1e-10,
      "var_smaller of a technology = its sd^2 in R1")
all_pairs <- explained %>%
  filter(comparison == "r1_yd_r2_yd", measure == "var_smaller",
         technology_1 == "All pairs")
check(abs(all_pairs$estimate - sums$sum_pairs[sums$model == "r1_yd"]) < 1e-8,
      "var_smaller over all pairs = R1's sum over pairs")
technology_pairs <- explained %>%
  filter(comparison == "r1_yd_r2_yd", measure == "var_smaller",
         technology_1 == "All pairs of technologies")
check(abs(technology_pairs$estimate -
            technology_sums$sum_pairs[technology_sums$model == "r1_yd"]) < 1e-8,
      "var_smaller over the pairs of technologies = R1's sum over them")
# (g) Share (a) is 1 - larger / smaller
shares <- explained %>%
  filter(comparison == "r1_yd_r2_yd") %>%
  select(measure, technology_1, technology_2, estimate) %>%
  pivot_wider(names_from = measure, values_from = estimate)
check(max(abs(shares$share_residual - (1 - shares$var_larger / shares$var_smaller))) < 1e-10,
      "share (a) = 1 - var_larger / var_smaller")
# (h) The Shapley parts add to share (b), per technology
shapley_sums <- measures$characteristics %>%
  filter(comparison == "r1_yd_r2_yd", measure == "shapley_share") %>%
  group_by(technology) %>%
  summarise(total = sum(estimate)) %>%
  ungroup() %>%
  inner_join(shares %>% filter(technology_2 == reference),
             by = c("technology" = "technology_1"))
check(max(abs(shapley_sums$total - shapley_sums$share_direct)) < 1e-10,
      "the Shapley parts add to share (b)")
# (i) The house MOR of R1, recomputed: over every pair of houses, the difference
# of x'beta with its noise taken off its square; never above the MOR without the
# correction
results_r1 <- readRDS(file.path(test_dir, "r1_yd", "results.rds"))
houses <- heterogeneity_data(readRDS(file.path(test_dir, "r2_yd", "model.rds")),
                             results_r1,
                             readRDS(file.path(test_dir, "r2_yd", "results.rds")))$houses
house_pairs <- combn(nrow(houses), 2)
for (technology in setdiff(results_r1$outcomes, reference)) {
  parameters <- paste0(colnames(houses), ":", technology)
  has_coefficient <- parameters %in% names(results_r1$coefficients)
  differences <- houses[house_pairs[1, ], has_coefficient, drop = FALSE] -
    houses[house_pairs[2, ], has_coefficient, drop = FALSE]
  beta <- results_r1$coefficients[parameters[has_coefficient]]
  V <- results_r1$vcov[parameters[has_coefficient], parameters[has_coefficient]]
  difference <- as.numeric(differences %*% beta)
  noise <- rowSums((differences %*% V) * differences)
  corrected <- exp(median(sqrt(pmax(difference^2 - noise, 0))))
  uncorrected <- exp(median(abs(difference)))
  ours <- spread$estimate[spread$model == "r1_yd" & spread$measure == "mor_house" &
                            spread$technology_1 == technology]
  check(abs(ours - corrected) < 1e-10 && ours <= uncorrected,
        paste("the house MOR corrected for noise,", technology))
}
# (i2) The demand OR of R1, recomputed from the two coefficients of the heat
# demand: signed, exp(b_200 - b_70), with no correction for noise (Max,
# 2026-12-02); its interval holds the estimate
for (technology in setdiff(results_r1$outcomes, reference)) {
  parameters <- paste0(DEMAND_YARDSTICK, ":", technology)
  change <- results_r1$coefficients[[parameters[2]]] -
    results_r1$coefficients[[parameters[1]]]
  ours <- spread %>%
    filter(model == "r1_yd", measure == "or_demand", technology_1 == technology)
  check(nrow(ours) == 1 && abs(ours$estimate - exp(change)) < 1e-10 &&
          ours$ci_low <= ours$estimate && ours$estimate <= ours$ci_high,
        paste("the demand OR, signed,", technology))
}
# (j) The unit of the probability of superiority: the interquartile range of the
# cleaning's reference values for a continuous term, in its units, and 1 for a
# 0/1 term
reference_values <- readRDS(file.path(CLEAN_DATA_DIR, "reference_values.rds"))
units <- measures$superiority %>%
  filter(comparison == "r1_yd_r2_yd")
age_unit <- (reference_values$covariates$age$q75 -
               reference_values$covariates$age$q25) / 10
check(all(abs(units$unit[units$column == "expert_age_c"] - age_unit) < 1e-12),
      "the unit of age is its interquartile range in tens of years")
check(all(units$unit[units$column == "hp_course"] == 1),
      "the unit of a 0/1 term is 1")

# 4. The variance of the shift, from the utilities -----------------------------
# Another route to Var(s_ij) before the noise is taken off: each alternative's
# utility from the terms the main model adds, in each expert's first decision, the
# technology's less the reference's, and its variance over the experts. The
# noise taken off is tr(S V), so the two differ by it.
model <- readRDS(file.path(test_dir, "r2_yd", "model.rds"))
results_small <- readRDS(file.path(test_dir, "r1_yd", "results.rds"))
results_large <- readRDS(file.path(test_dir, "r2_yd", "results.rds"))
X_long <- model.matrix(model)
added <- setdiff(colnames(X_long), names(results_small$coefficients))
index <- idx(model)
utilities <- tibble(
  expert = as.character(index$resp_uid),
  decision = as.character(index$chid),
  alternative = as.character(index$alternative),
  utility = as.numeric(X_long[, added] %*% results_large$coefficients[added])
)
first_decisions <- utilities %>%
  distinct(expert, decision) %>%
  group_by(expert) %>%
  slice(1) %>%
  ungroup()
shifts <- utilities %>%
  semi_join(first_decisions, by = c("expert", "decision")) %>%
  group_by(expert) %>%
  mutate(shift = utility - utility[alternative == reference]) %>%
  ungroup() %>%
  filter(alternative != reference)
V_added <- results_large$vcov[added, added]
for (technology in unique(shifts$alternative)) {
  shift <- shifts$shift[shifts$alternative == technology]
  variance_direct <- mean((shift - mean(shift))^2)
  rows <- which(as.character(index$alternative) == technology &
                  as.character(index$chid) %in% first_decisions$decision)
  reference_rows <- which(as.character(index$alternative) == reference &
                            as.character(index$chid) %in% first_decisions$decision)
  contrast <- X_long[rows, added] - X_long[reference_rows, added]
  S <- crossprod(scale(contrast, scale = FALSE)) / nrow(contrast)
  noise <- sum(diag(S %*% V_added))
  ours <- shares$var_shift[shares$technology_1 == technology &
                             shares$technology_2 == reference]
  check(abs(variance_direct - noise - ours) < 1e-8 * max(1, variance_direct),
        paste("the variance of the shift from the utilities,", technology))
}

# 5. Loaded when nothing changed -----------------------------------------------
# withCallingHandlers(): collects the messages while the code runs
loaded_messages <- character(0)
withCallingHandlers(
  heterogeneity_measures(test_dir, comparisons, test_columns),
  message = function(m) {
    loaded_messages <<- c(loaded_messages, conditionMessage(m))
    invokeRestart("muffleMessage")
  }
)
check(any(grepl("nothing changed", loaded_messages)),
      "the saved measures are loaded when nothing changed")

# 6. The stops -----------------------------------------------------------------
# Each comparison must stop with its message. tryCatch(): the error's message
# instead of stopping the test.
stop_message <- function(smaller, larger, columns = test_columns) {
  tryCatch({
    heterogeneity_measures(test_dir, tibble(smaller = smaller, larger = larger),
                           columns, force = TRUE)
    "no stop"
  }, error = function(e) conditionMessage(e))
}
check(grepl("adds no term", stop_message("r2_yd", "r2_yd")),
      "a larger model that adds nothing stops")
check(grepl("do not share their sample", stop_message("r2_yd", "r2_trimmed")),
      "a larger model on another sample stops")
check(grepl("must be the expert's", stop_message("r2_yd", "r2_slopes")),
      "a larger model that adds a term of the house stops")
columns_without_bafa <- test_columns
columns_without_bafa$bafa <- NULL
check(grepl("no characteristic", stop_message("r2_yd", "r2_bafa", columns_without_bafa)),
      "an added term that no characteristic lists stops")
# The scores of the main model, changed and put back: another model's scores,
# then scores that keep their fingerprint but are not those of the results, which
# only the joint covariance matrix shows (joint_difference above 0)
scores_file <- file.path(test_dir, "r2_yd", "scores.rds")
scores_saved <- readRDS(scores_file)
saveRDS(readRDS(file.path(test_dir, "r2_bafa", "scores.rds")), scores_file)
check(grepl("does not belong", stop_message("r1_yd", "r2_yd")),
      "the scores of another model stop")
scores_stressed <- scores_saved
scores_stressed$scores <- 2 * scores_stressed$scores
saveRDS(scores_stressed, scores_file)
check(grepl("does not reproduce", stop_message("r1_yd", "r2_yd")),
      "scores that are not those of the results stop")
saveRDS(scores_saved, scores_file)
# A design with more houses than the data hold: one more age of the couple
design_saved <- DESIGN_LEVELS
DESIGN_LEVELS <- bind_rows(DESIGN_LEVELS, tibble(
  attribute = "att_couple_age", attribute_label = "Age of the couple",
  level = "Mitte 80", level_label = "Mid-80s", is_reference = FALSE
))
check(grepl("different houses", stop_message("r1_yd", "r2_yd")),
      "data without every house of the design stop")
DESIGN_LEVELS <- design_saved

# 7. The result ------------------------------------------------------------------
message("\nR1 (r1_yd) against the main model (r2_yd), per technology:")
print(shares %>%
        filter(technology_2 == reference | technology_1 == "All pairs") %>%
        select(technology_1, var_smaller, var_larger, share_residual,
               share_direct, share_within),
      width = 120)
if (length(problems) > 0) {
  stop(length(problems), " checks failed: ", paste(problems, collapse = "; "))
}
message("All checks passed")
