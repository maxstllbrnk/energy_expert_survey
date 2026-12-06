################################################################################
# test_model_measures.R — do the jackknife, the Wald tests and the measures of
#                         the models (block 3) do what they say?
# Inputs : a synthetic run up to 06_estimate_models.R in arm nofw: the fits
#          house and main with their jackknife, jackknife_moves.rds and the
#          main fit's model.rds; cells.rds; reference_values.rds
# Outputs: one line per check in the log; a small fit of its own in
#          <synthetic folder>/test_model_measures/. Stops at the end if a check
#          failed.
# Checks : option_mixers() on four experts by hand; alone_directions() for each
#          of the five kinds of cell that one expert alone fills;
#          coefficient_cells(), each kind of count lowered on its own (a cell
#          of 06 of each kind, December's count, the mixers of an option), on
#          the coefficients that compare it and no other; wald_tests()
#          by hand on two coefficients, and on the profession of Model 2 that a
#          left-out direction takes one degree of freedom, that the statistic
#          does not move along it while it does without the direction, and that
#          leaving out one coefficient's direction is the test of the others;
#          on a small fit in which one expert alone has a dummy, that
#          jackknife_experts() counts that expert's H - H_g as not positive
#          definite and gives the expert a move of 0 along the dummy's
#          coefficients; that the screen of explained_measures() leaves out a
#          0/1 term with a large standard error and keeps a continuous one; and
#          rule (a) of 2026-12-05: over 20,000 Krinsky-Robb draws, the draws of
#          the house's variance (spread_measures()) and of the variance of the
#          predicted shift (explained_measures()) centre on the estimate, where
#          the noise taken off once in a draw would not; that the interval of a
#          ratio of explained_measures() is unbounded exactly where its
#          denominator does not lie more than 1.96 standard errors of its draws
#          above 0 (14.16.1 (b)), row by row, with every coefficient and without
#          the screened ones, on the fits as they are, with the added
#          coefficients four times as large, and with planted cases that set off
#          each branch of the rule (an option whose shift rests on one screened
#          coefficient, an option whose row of L is near 0); and that
#          taste_se_ratio()
#          gives 1 for the same matrix twice and moves only the standard
#          deviations and correlations of the option whose element of L is
#          wider (14.16.2 (c))
################################################################################
# Run from the project root, in a session with CLAUDECODE=1, after a synthetic
# run up to R_paper/06_estimate_models.R nofw:
#   Rscript R_paper/tests/test_model_measures.R
source(file.path("R_paper", "setup.R"))
if (!USE_SYNTHETIC_DATA) {
  stop("R_paper/tests/test_model_measures.R runs on synthetic data only")
}

# 1. Tools and the fits of the synthetic run -----------------------------------
#' One line of the log, and whether the check passed
check <- function(label, passed) {
  passed <- isTRUE(passed)
  cat(sprintf("%-92s %s\n", label, if (passed) "PASS" else "FAIL"))
  passed
}

#' The coefficients a direction of alone_directions() moves
moved_by <- function(direction) {
  names(direction)[direction != 0]
}

#' How far the mean of draws lies from the estimate, in Monte Carlo standard
#' errors of that mean: one value per column
off_centre <- function(draws, estimate) {
  (colMeans(draws) - estimate) / (apply(draws, 2, sd) / sqrt(nrow(draws)))
}

outcomes <- logical(0)
reference_values <- readRDS(file.path(CLEAN_DATA_DIR, "reference_values.rds"))
house <- load_fit("nofw", "house", reference_values)
main <- load_fit("nofw", "main", reference_values)
cells <- readRDS(file.path(MODELS_DIR, "nofw", "cells.rds"))
technologies <- setdiff(main$results$outcomes, main$results$reference)
stopifnot(main$results$reference == REFERENCE_OPTION, length(technologies) >= 3)
# The terms of the two professions that are not the base, as cells.rds names
# them (the base, the energy advisers, has none)
profession_cells <- cells %>%
  filter(characteristic == "profession")
hvac_term <- unique(profession_cells$term[profession_cells$value == "HVAC installers"])
sweep_term <- unique(profession_cells$term[profession_cells$value == "Chimney sweeps"])
stopifnot(length(hvac_term) == 1, length(sweep_term) == 1,
          all(is.na(profession_cells$term[profession_cells$value == "Energy advisers"])))
hvac <- paste0(hvac_term, ":", technologies)
sweep <- paste0(sweep_term, ":", technologies)
names(hvac) <- technologies
names(sweep) <- technologies
stopifnot(all(c(hvac, sweep, "gas_price_na") %in% names(main$results$coefficients)),
          all(cells$experts_choosing >= 2))

# 2. option_mixers() by hand ---------------------------------------------------
# e1 chose A twice and B once; e2 A twice; e3 C once; e4 B and C once each
cat("option_mixers():\n")
hand_answers <- tibble(
  resp_uid = c("e1", "e1", "e1", "e2", "e2", "e3", "e4", "e4"),
  option = c("A", "A", "B", "A", "A", "C", "B", "C")
)
hand_mixers <- option_mixers(hand_answers)
expected_mixers <- tibble(option = c("A", "B", "C"), experts_choosing = c(2, 2, 2),
                          mixers = c(1, 2, 1))
outcomes <- c(outcomes, check(
  "who ever chose each option, and who chose it in some but not all, on four experts",
  isTRUE(all.equal(as.data.frame(hand_mixers), as.data.frame(expected_mixers),
                   check.attributes = FALSE))
))

# 3. alone_directions(), one kind of cell at a time ----------------------------
# Each case sets one cell of a copy of cells.rds to one expert and names the
# coefficients the direction must move (decisions of 3 December, 14.4)
cat("\nalone_directions():\n")
direction_cases <- list(
  list(label = "value x option: that one coefficient",
       characteristic = "profession", value = "HVAC installers",
       option = "Keine Empfehlung", expected = hvac[["Keine Empfehlung"]]),
  list(label = "value x heat pump: the value's coefficients of every option",
       characteristic = "profession", value = "HVAC installers",
       option = REFERENCE_OPTION, expected = unname(hvac)),
  list(label = "base x option: every value's coefficient of that option",
       characteristic = "profession", value = "Energy advisers",
       option = "Pelletheizung",
       expected = c(hvac[["Pelletheizung"]], sweep[["Pelletheizung"]])),
  list(label = "base x heat pump: all of the characteristic's coefficients",
       characteristic = "profession", value = "Energy advisers",
       option = REFERENCE_OPTION, expected = c(unname(hvac), unname(sweep))),
  list(label = "a 0/1 term with one coefficient for all options: that coefficient",
       characteristic = "gas_price_na", value = "1", option = "its options",
       expected = "gas_price_na")
)
for (case in direction_cases) {
  planted_cells <- cells
  row <- which(planted_cells$characteristic == case$characteristic &
                 planted_cells$value == case$value &
                 planted_cells$option == case$option)
  stopifnot(length(row) == 1)
  planted_cells$experts_choosing[row] <- 1
  directions <- alone_directions(main$results, planted_cells)
  outcomes <- c(outcomes, check(
    case$label,
    length(directions) == 1 && setequal(moved_by(directions[[1]]), case$expected) &&
      all(directions[[1]][case$expected] == 1)
  ))
}
outcomes <- c(outcomes, check(
  "no cell with one expert: no direction",
  length(alone_directions(main$results, cells)) == 0
))

# 4. coefficient_cells(), one count at a time ----------------------------------
# Every count set to 50, then one lowered: the coefficients that compare it rest
# on it, and no other (decisions of 3 December, 14.4 and 14.9). The counts: the
# cells of 06, December's count of each coefficient (term_support) and the
# mixers of each option.
cat("\ncoefficient_cells():\n")
even_cells <- cells %>%
  mutate(experts = 60, experts_choosing = 50)
even_results <- main$results
even_results$term_support$experts_with_term <- 50
even_results$term_support$experts_choosing <- 50
even_mixers <- tibble(option = main$results$outcomes, experts_choosing = 50,
                      mixers = 50)
support <- coefficient_cells(even_results, even_cells, even_mixers)
outcomes <- c(outcomes, check(
  "every count 50: every coefficient rests on 50, none alone",
  nrow(support) == length(main$results$coefficients) && all(support$fewest == 50) &&
    !any(support$alone)
))

#' Whether exactly the coefficients `expected` rest on `count` and every other on
#' 50, and those alone are those expected (all of them where count is 1)
rests_on <- function(support, expected, count) {
  expected_alone <- character(0)
  if (count <= 1) {
    expected_alone <- expected
  }
  setequal(support$parameter[support$fewest == count], expected) &&
    all(support$fewest[!support$parameter %in% expected] == 50) &&
    setequal(support$parameter[support$alone], expected_alone)
}

cell_cases <- list(
  list(label = "value x option: that coefficient",
       characteristic = "profession", value = "HVAC installers",
       option = "Pelletheizung", count = 3, expected = hvac[["Pelletheizung"]]),
  list(label = "value x heat pump, one expert: every coefficient of the value, alone",
       characteristic = "profession", value = "Chimney sweeps",
       option = REFERENCE_OPTION, count = 1, expected = unname(sweep)),
  list(label = "base x option: every value's coefficient of that option",
       characteristic = "profession", value = "Energy advisers",
       option = "Hybridheizung", count = 4,
       expected = c(hvac[["Hybridheizung"]], sweep[["Hybridheizung"]])),
  list(label = "a 0/1 term with one coefficient, its other side: that coefficient",
       characteristic = "gas_price_na", value = "1", option = "the other options",
       count = 2, expected = "gas_price_na")
)
for (case in cell_cases) {
  planted_cells <- even_cells
  row <- which(planted_cells$characteristic == case$characteristic &
                 planted_cells$value == case$value &
                 planted_cells$option == case$option)
  stopifnot(length(row) == 1)
  planted_cells$experts_choosing[row] <- case$count
  support <- coefficient_cells(even_results, planted_cells, even_mixers)
  outcomes <- c(outcomes, check(case$label, rests_on(support, case$expected, case$count)))
}

# December's count, for a coefficient that no cell compares: the constant of
# the pellet heating
planted_results <- even_results
row <- which(planted_results$term_support$parameter == "(Intercept):Pelletheizung")
stopifnot(length(row) == 1)
planted_results$term_support$experts_choosing[row] <- 7
support <- coefficient_cells(planted_results, even_cells, even_mixers)
outcomes <- c(outcomes, check(
  "December's count: the constant of the pellet heating rests on its 7",
  rests_on(support, "(Intercept):Pelletheizung", 7)
))

# An element of L rests on the mixers of its options: those of the pellet
# heating's random constant on its mixers
parts <- coefficient_parts(main$results)
pellet_elements <- c()
for (k in seq_len(nrow(parts$cholesky))) {
  options_of_element <- main$results$random$technology[c(parts$cholesky$i[k],
                                                         parts$cholesky$j[k])]
  if ("Pelletheizung" %in% options_of_element) {
    pellet_elements <- c(pellet_elements, parts$cholesky$parameter[k])
  }
}
planted_mixers <- even_mixers
planted_mixers$mixers[planted_mixers$option == "Pelletheizung"] <- 5
support <- coefficient_cells(even_results, even_cells, planted_mixers)
outcomes <- c(outcomes, check(
  paste0("the ", length(pellet_elements), " elements of L of the pellet heating rest on ",
         "its 5 mixers"),
  length(pellet_elements) >= 2 && rests_on(support, pellet_elements, 5)
))

# 5. wald_tests() --------------------------------------------------------------
# By hand: theta = (1, 2), V = diag(1, 4). Whole, W = 1 + 4/4 = 2 on 2 degrees of
# freedom. Without the direction (1, 1), the contrast (1, -1)/sqrt(2): its value
# -1/sqrt(2), its variance (1 + 4)/2, W = 0.5 / 2.5 = 0.2 on 1.
cat("\nwald_tests():\n")
hand_results <- list(name = "hand", coefficients = c(a = 1, b = 2))
hand_V <- diag(c(1, 4))
dimnames(hand_V) <- list(c("a", "b"), c("a", "b"))
hand_family <- list(hand = list(both = c("a", "b")))
whole <- wald_tests(hand_results, hand_V, hand_family)
across <- wald_tests(hand_results, hand_V, hand_family,
                     directions = list(c(a = 1, b = 1)))
outcomes <- c(outcomes, check(
  "by hand: W = 2 on 2 degrees of freedom; without the direction (1, 1), 0.2 on 1",
  abs(whole$statistic - 2) < 1e-12 && whole$df == 2 && whole$left_out == 0 &&
    abs(across$statistic - 0.2) < 1e-12 && across$df == 1 && across$left_out == 1
))

# On the profession of Model 2, with the jackknife's variance
V_jackknife <- main$jackknife$vcov
profession_family <- list(test = list(profession = c(unname(hvac), unname(sweep))))
all_profession <- setNames(numeric(length(main$results$coefficients)),
                           names(main$results$coefficients))
all_profession[c(hvac, sweep)] <- 1
one_coefficient <- setNames(numeric(length(main$results$coefficients)),
                            names(main$results$coefficients))
one_coefficient[hvac[["Keine Empfehlung"]]] <- 1
shifted_results <- main$results
shifted_results$coefficients[c(hvac, sweep)] <-
  shifted_results$coefficients[c(hvac, sweep)] + 3
with_direction <- wald_tests(main$results, V_jackknife, profession_family,
                             directions = list(all_profession))
with_direction_shifted <- wald_tests(shifted_results, V_jackknife, profession_family,
                                     directions = list(all_profession))
whole_profession <- wald_tests(main$results, V_jackknife, profession_family)
whole_shifted <- wald_tests(shifted_results, V_jackknife, profession_family)
outcomes <- c(outcomes, check(
  "the direction of all eight coefficients takes one degree of freedom of eight",
  with_direction$df == 7 && with_direction$left_out == 1 && whole_profession$df == 8
))
outcomes <- c(outcomes, check(
  "W does not move when all eight coefficients move by 3 together",
  abs(with_direction_shifted$statistic - with_direction$statistic) <
    1e-8 * with_direction$statistic
))
outcomes <- c(outcomes, check(
  "the control: without the direction, the same move changes W",
  abs(whole_shifted$statistic - whole_profession$statistic) >
    0.01 * whole_profession$statistic
))
# Leaving out one coefficient's direction is the test of the other seven
others <- setdiff(c(hvac, sweep), hvac[["Keine Empfehlung"]])
without_one <- wald_tests(main$results, V_jackknife, profession_family,
                          directions = list(one_coefficient))
seven <- wald_tests(main$results, V_jackknife, list(test = list(seven = others)))
outcomes <- c(outcomes, check(
  "leaving out one coefficient's direction gives the test of the other seven",
  without_one$df == 7 && abs(without_one$statistic - seven$statistic) <
    1e-8 * seven$statistic
))
# Two directions that share a coefficient span two degrees of freedom
two <- wald_tests(main$results, V_jackknife, profession_family,
                  directions = list(one_coefficient, all_profession))
outcomes <- c(outcomes, check(
  "two directions on the block take two degrees of freedom",
  two$df == 6 && two$left_out == 2
))

# 6. The jackknife where one expert alone has a dummy --------------------------
# A small fit of its own: 40 experts with six decisions among three options and
# random constants; one expert alone has the dummy `lone`, and chose each option
# at least once, so that the dummy's two coefficients have an estimate that
# rests on that expert. Without that expert, H - H_g has a row and a column of
# zeros: not positive definite, and the move along the dummy's coefficients is
# 0, the generalised inverse's (functions/jackknife.R, section 4).
cat("\nThe jackknife where one expert alone has a dummy (a small fit):\n")
toy_dir <- file.path(SECURE_DIR, "test_model_measures")
unlink(toy_dir, recursive = TRUE)
dir.create(toy_dir, recursive = TRUE, showWarnings = FALSE)
toy_options <- c(REFERENCE_OPTION, "Pelletheizung", "Hybridheizung")
# The seed right here (project profile)
set.seed(20261206)
toy_decisions <- tibble()
for (i in 1:40) {
  taste <- c(0, rnorm(2, mean = c(-0.3, 0.2), sd = 1))
  chosen_options <- sample(toy_options, 6, replace = TRUE,
                           prob = exp(taste) / sum(exp(taste)))
  if (i == 1) {
    chosen_options <- toy_options[c(2, 2, 2, 1, 1, 3)]
  }
  toy_decisions <- bind_rows(toy_decisions, tibble(
    resp_uid = sprintf("toy_%02d", i), decision = 1:6, option = chosen_options,
    lone = as.numeric(i == 1)
  ))
}
toy_long <- tibble()
for (alternative_name in toy_options) {
  toy_long <- bind_rows(toy_long, toy_decisions %>%
                          mutate(alternative = alternative_name))
}
toy_long <- toy_long %>%
  arrange(resp_uid, decision, match(alternative, toy_options)) %>%
  mutate(chid = match(paste(resp_uid, decision), unique(paste(resp_uid, decision))),
         chosen = option == alternative)
toy_data <- dfidx(toy_long, idx = list(c("chid", "resp_uid"), "alternative"),
                  choice = "chosen", shape = "long")
toy_model <- fit_mixed_logit("toy_alone", mixed_logit_formula(character(0), c("1", "lone")),
                             toy_data, REFERENCE_OPTION, toy_dir, n_draws = 50)
toy_results <- post_estimation(toy_model, toy_dir, label = "toy", n_draws_kr = 50)
toy_jackknife <- jackknife_experts(toy_model, toy_results)
toy_moves <- readRDS(file.path(toy_dir, "toy_alone", "jackknife_moves.rds"))
lone_coefficients <- paste0("lone:", toy_options[-1])
lone_row <- which(toy_moves$experts == "toy_01")
outcomes <- c(outcomes, check(
  "the expert alone with the dummy is counted as not positive definite, no one else",
  toy_jackknife$not_positive_definite == 1
))
outcomes <- c(outcomes, check(
  "that expert's move along the dummy's coefficients is 0; the other moves are not",
  length(lone_row) == 1 &&
    all(abs(toy_moves$moves[lone_row, lone_coefficients]) < 1e-10) &&
    all(abs(toy_moves$moves[-lone_row, lone_coefficients]) > 0)
))
cat(sprintf("    the largest move of the other experts along the dummy: %.3g\n",
            max(abs(toy_moves$moves[-lone_row, lone_coefficients]))))

# 7. The screen of explained_measures() ----------------------------------------
# A 0/1 term and a continuous one of Model 2 are given a jackknife standard
# error of 2, above SCREEN_SE, by scaling their columns of every expert's move
# and their rows and columns of the variance alike: only the 0/1 term is
# screened (Claude's reading of the review, 4.7, open)
cat("\nThe screen of barely identified coefficients:\n")
moves_house <- readRDS(file.path(MODELS_DIR, "nofw", "house", "jackknife_moves.rds"))
moves_main <- readRDS(file.path(MODELS_DIR, "nofw", "main", "jackknife_moves.rds"))
main_model <- readRDS(file.path(MODELS_DIR, "nofw", "main", "model.rds"))
contrasts <- expert_contrasts(main_model, house$copy, main$copy)
rm(main_model)
blocks <- added_blocks(contrasts$added, main$copy$outcomes, "nofw")
dummy_coefficient <- paste0("hp_course:", technologies[1])
continuous_coefficient <- paste0(CHARACTERISTIC_TERMS$age, ":", technologies[1])
stopifnot(length(continuous_coefficient) == 1, "age" %in% CONTINUOUS_CHARACTERISTICS,
          all(c(dummy_coefficient, continuous_coefficient) %in% contrasts$added))
screen_copy <- main$copy
screen_moves <- moves_main
for (coefficient in c(dummy_coefficient, continuous_coefficient)) {
  factor <- 2 / sqrt(screen_copy$vcov[coefficient, coefficient])
  screen_moves$moves[, coefficient] <- screen_moves$moves[, coefficient] * factor
  screen_copy$vcov[coefficient, ] <- screen_copy$vcov[coefficient, ] * factor
  screen_copy$vcov[, coefficient] <- screen_copy$vcov[, coefficient] * factor
}
screen_copy$n_draws_kr <- 50
screened <- explained_measures(house$copy, screen_copy, moves_house, screen_moves,
                               contrasts, blocks, "house_main")$screened
outcomes <- c(outcomes, check(
  paste("a standard error of 2 screens the 0/1 term", dummy_coefficient,
        "and not the continuous", continuous_coefficient),
  identical(screened, dummy_coefficient)
))

# 8. Rule (a): the draws centre on the estimate --------------------------------
# A variance of fitted values is too large by the noise of the coefficients,
# tr(S V): the estimate takes it off once, a draw twice, so that the draws centre
# on the estimate (functions/model_measures.R). 20,000 draws, so that the mean of
# the draws is within four Monte Carlo standard errors of the estimate, and the
# noise taken off once would be many of them away.
cat("\nRule (a): the draws centre on the estimate, over 20,000 draws:\n")
n_test_draws <- 20000
# (a) The house's variance in Model 1 (spread_measures())
results_many <- house$results
results_many$n_draws_kr <- n_test_draws
house_many <- jackknife_results(results_many, house$jackknife)
houses <- design_houses()
spread <- spread_measures(house_many, houses, "house")
house_keys <- paste0("var_house|", technologies, "|", REFERENCE_OPTION)
house_estimate <- spread$measures %>%
  filter(measure == "var_house", technology_2 == REFERENCE_OPTION)
house_estimate <- house_estimate$estimate[match(technologies, house_estimate$technology_1)]
z_house <- off_centre(spread$draws[, house_keys, drop = FALSE], house_estimate)
# The noise of each technology, tr(S V), by hand: S the covariance of the
# houses' columns that Model 1 has, V that of their coefficients
houses_of_model <- houses[, colnames(houses) %in% c(ATTRIBUTE_TERMS, YEAR_X_DEMAND)]
S_houses <- cov(houses_of_model) * (nrow(houses_of_model) - 1) / nrow(houses_of_model)
noise_house <- c()
for (technology in technologies) {
  parameters <- paste0(colnames(houses_of_model), ":", technology)
  noise_house[technology] <- sum(diag(S_houses %*%
                                        house_many$vcov[parameters, parameters]))
}
z_house_once <- off_centre(spread$draws[, house_keys, drop = FALSE] +
                             rep(noise_house, each = n_test_draws), house_estimate)
outcomes <- c(outcomes, check(
  "the draws of the house's variance centre on the estimate, every option",
  all(abs(z_house) <= 4)
))
outcomes <- c(outcomes, check(
  "the control: with the noise taken off once, they would not",
  all(abs(z_house_once) > 4)
))
cat("    in Monte Carlo standard errors:", paste(round(z_house, 1), collapse = ", "),
    "| once:", paste(round(z_house_once, 1), collapse = ", "), "\n")

# (b) The variance of the shift that Model 2 predicts (explained_measures())
main_many <- main$copy
main_many$n_draws_kr <- n_test_draws
explained <- explained_measures(house$copy, main_many, moves_house, moves_main,
                                contrasts, blocks, "house_main")
z_shift <- off_centre(explained$draws$var_shift, explained$draws$var_shift_estimate)
# The noise of each pair, from the noise part of (a), its share of Model 1's
# variance, in the order of the pairs of the draws
pairs_order <- explained$explained %>%
  filter(measure == "var_shift")
noise_shift <- pairs_order %>%
  select(technology_1, technology_2) %>%
  left_join(explained$explained %>%
              filter(measure == "noise_part") %>%
              select(technology_1, technology_2, noise_part = estimate),
            by = c("technology_1", "technology_2"), relationship = "one-to-one") %>%
  left_join(explained$explained %>%
              filter(measure == "var_smaller") %>%
              select(technology_1, technology_2, var_smaller = estimate),
            by = c("technology_1", "technology_2"), relationship = "one-to-one") %>%
  mutate(noise = noise_part * var_smaller)
z_shift_once <- off_centre(explained$draws$var_shift +
                             rep(noise_shift$noise, each = n_test_draws),
                           explained$draws$var_shift_estimate)
outcomes <- c(outcomes, check(
  paste0("the draws of the variance of the predicted shift centre on the estimate, ",
         "every pair (", length(z_shift), ")"),
  all(abs(z_shift) <= 4)
))
outcomes <- c(outcomes, check(
  "the control: with the noise taken off once, they would not",
  all(abs(z_shift_once) > 4)
))
cat("    in Monte Carlo standard errors:", paste(round(z_shift, 1), collapse = ", "),
    "| once:", paste(round(z_shift_once, 1), collapse = ", "), "\n")

# 9. The interval of a ratio (14.16.1 (b)) -------------------------------------
# A ratio's interval only where its denominator lies more than 1.96 standard
# errors of its draws above 0, otherwise -Inf to Inf (for (b') and the parts
# Max, 2026-12-05; for (a) and its two rows Claude's reading, agreed by Max on
# 2026-12-05, 14.17). Checked
# row by row against the denominators computed here from the draws: Model 1's
# variance for (a), its noise part and (a) less it; the shift's variance plus
# Model 2's for (b'); the shift's variance for the parts, with every
# coefficient or without the screened ones. On three versions of the fits: as
# they are; with the coefficients Model 2 adds four times as large (their
# variance as it is), where the shift stands clear of 0; and with cases planted
# so that each branch of the rule acts whatever the synthetic data hold. In the
# last, every added coefficient is 0 but one HVAC coefficient of option A at 5,
# above SCREEN_ESTIMATE, which the screen leaves out: A's parts are bounded with
# every coefficient and unbounded without it, every other option's unbounded.
# And option B's row of L is a hundredth of what it is in both models, so that
# Model 1's variance of B, and the shift's plus Model 2's, cannot be told from 0.
cat("\nThe interval of a ratio, only where its denominator stands clear of 0:\n")
z_975 <- qnorm(0.975)
#' Which rows of explained_measures() the rule leaves bounded, from the draws
#' it returned and its estimates: per ratio row of explained (ratio: the
#' measure) and per row of the parts (ratio "part"), TRUE where bounded. With
#' "expected", what the rule implies; with "shown", what the function shows.
ratio_rows <- function(measures) {
  estimates <- measures$explained
  of_measure <- function(name) {
    rows <- estimates %>%
      filter(measure == name)
    rows$estimate
  }
  draws_sd <- function(draws) {
    apply(draws, 2, sd)
  }
  denominators <- list(
    share_residual = list(estimate = of_measure("var_smaller"),
                          sd = draws_sd(measures$draws$var_smaller)),
    share_within = list(estimate = of_measure("var_shift") + of_measure("var_larger"),
                        sd = draws_sd(measures$draws$var_shift +
                                        measures$draws$var_larger))
  )
  denominators$noise_part <- denominators$share_residual
  denominators$share_adjusted <- denominators$share_residual
  rows <- tibble()
  for (name in names(denominators)) {
    shown <- estimates %>%
      filter(measure == name)
    rows <- bind_rows(rows, tibble(
      ratio = name, technology_1 = shown$technology_1,
      technology_2 = shown$technology_2, screened = NA,
      expected = denominators[[name]]$estimate > z_975 * denominators[[name]]$sd,
      shown = is.finite(shown$ci_low) & is.finite(shown$ci_high)
    ))
  }
  # The parts of each technology against the heat pump divide by its pair's
  # shift, with every coefficient or without the screened ones: the column of
  # the draws in the order of the rows of var_shift
  shift_rows <- estimates %>%
    filter(measure == "var_shift")
  bounded_all <- measures$draws$var_shift_estimate >
    z_975 * draws_sd(measures$draws$var_shift)
  bounded_screened <- measures$draws$var_shift_screened_estimate >
    z_975 * draws_sd(measures$draws$var_shift_screened)
  parts <- measures$parts
  m <- match(paste(parts$technology, REFERENCE_OPTION),
             paste(shift_rows$technology_1, shift_rows$technology_2))
  stopifnot(!anyNA(m))
  bind_rows(rows, tibble(
    ratio = "part", technology_1 = parts$technology,
    technology_2 = REFERENCE_OPTION, screened = parts$screened,
    expected = if_else(parts$screened, bounded_screened[m], bounded_all[m]),
    shown = is.finite(parts$ci_low) & is.finite(parts$ci_high)
  ))
}
rows_as_is <- ratio_rows(explained)
strong_copy <- main$copy
strong_copy$coefficients[contrasts$added] <- 4 * strong_copy$coefficients[contrasts$added]
strong_copy$n_draws_kr <- 2000
strong <- explained_measures(house$copy, strong_copy, moves_house, moves_main,
                             contrasts, blocks, "house_main")
rows_strong <- ratio_rows(strong)
# The planted cases: option A, the first technology, and option B, the second
option_a <- technologies[1]
option_b <- technologies[2]
planted <- hvac[[option_a]]
stopifnot(planted %in% contrasts$added, SCREEN_ESTIMATE < 5)
planted_large <- main$copy
planted_large$coefficients[contrasts$added] <- 0
planted_large$coefficients[planted] <- 5
planted_small <- house$copy
random_of_b <- paste0("(Intercept):", option_b)
b_position <- match(random_of_b, planted_small$random$name)
stopifnot(!is.na(b_position),
          identical(planted_small$random$name, planted_large$random$name))
row_of_b <- paste0("chol.", planted_small$random$name[seq_len(b_position)], ":",
                   random_of_b)
stopifnot(all(row_of_b %in% names(planted_small$coefficients)),
          all(row_of_b %in% names(planted_large$coefficients)))
planted_small$coefficients[row_of_b] <- planted_small$coefficients[row_of_b] / 100
planted_large$coefficients[row_of_b] <- planted_large$coefficients[row_of_b] / 100
planted_cases <- explained_measures(planted_small, planted_large, moves_house,
                                    moves_main, contrasts, blocks, "house_main")
rows_planted <- ratio_rows(planted_cases)
versions <- list("as they are" = rows_as_is, "four times as large" = rows_strong,
                 "planted" = rows_planted)
for (version in names(versions)) {
  rows <- versions[[version]]
  outcomes <- c(outcomes, check(
    paste0(version, ": every ratio bounded exactly where its denominator stands ",
           "clear of 0 (", nrow(rows), " rows, ", sum(!rows$shown), " unbounded)"),
    all(rows$expected == rows$shown)
  ))
}
parts_strong <- rows_strong %>%
  filter(ratio == "part", !screened)
outcomes <- c(outcomes, check(
  paste0("four times as large: parts of the shift now bounded (",
         sum(parts_strong$shown), " of ", nrow(parts_strong), ")"),
  any(parts_strong$shown)
))
parts_planted <- rows_planted %>%
  filter(ratio == "part")
of_a <- parts_planted %>%
  filter(technology_1 == option_a)
not_of_a <- parts_planted %>%
  filter(technology_1 != option_a)
outcomes <- c(outcomes, check(
  paste0("planted: the screen leaves out exactly ", planted),
  identical(unname(planted_cases$screened), planted)
))
outcomes <- c(outcomes, check(
  paste0("planted: ", option_a, "'s parts bounded with every coefficient, ",
         "unbounded without the screened one"),
  nrow(of_a) > 0 && all(of_a$shown[!of_a$screened]) && !any(of_a$shown[of_a$screened]) &&
    any(of_a$screened) && any(!of_a$screened)
))
outcomes <- c(outcomes, check(
  paste0("planted: every other option's parts unbounded (", nrow(not_of_a), " rows)"),
  nrow(not_of_a) > 0 && !any(not_of_a$shown)
))
b_rows <- rows_planted %>%
  filter(technology_1 == option_b, technology_2 == REFERENCE_OPTION, ratio != "part")
a_within <- rows_planted %>%
  filter(technology_1 == option_a, technology_2 == REFERENCE_OPTION,
         ratio == "share_within")
outcomes <- c(outcomes, check(
  paste0("planted: (a), its noise part, (a) less it and (b') of ", option_b,
         " unbounded; (b') of ", option_a, " bounded"),
  setequal(b_rows$ratio, c("share_residual", "noise_part", "share_adjusted",
                           "share_within")) &&
    !any(b_rows$shown) && nrow(a_within) == 1 && a_within$shown
))
unbounded_rows <- bind_rows(explained$explained, explained$parts,
                            strong$explained, strong$parts,
                            planted_cases$explained, planted_cases$parts) %>%
  filter(!is.finite(ci_low) | !is.finite(ci_high))
outcomes <- c(outcomes, check(
  paste0("an unbounded interval runs from -Inf to Inf, never one-sided (",
         nrow(unbounded_rows), " rows)"),
  nrow(unbounded_rows) > 0 &&
    all(unbounded_rows$ci_low == -Inf & unbounded_rows$ci_high == Inf)
))

# 10. taste_se_ratio(), for the check of the Newton step (14.16.2 (c)) ---------
# The same covariance matrix twice gives ratios of exactly 1, as both draw from
# the same normal draws. With a diagonal matrix, a larger variance of the last
# option's diagonal element of L moves the standard errors of that option's
# standard deviation, pairs and correlations, and leaves every other one exactly
# as it is.
cat("\ntaste_se_ratio(), for the check of the Newton step:\n")
V_steps <- house$jackknife$vcov
same <- taste_se_ratio(house$results, V_steps, V_steps)
outcomes <- c(outcomes, check(
  paste0("the same matrix twice: every ratio 1 (", length(same), " standard ",
         "deviations and correlations)"),
  all(abs(same - 1) < 1e-12)
))
random_names <- house$results$random$name
last <- random_names[length(random_names)]
others <- random_names[-length(random_names)]
# diag(diag(V)): the diagonal of V as a diagonal matrix
V_diagonal <- diag(diag(V_steps))
dimnames(V_diagonal) <- dimnames(V_steps)
V_wider <- V_diagonal
last_element <- paste0("chol.", last, ":", last)
stopifnot(last_element %in% rownames(V_wider))
V_wider[last_element, last_element] <- 4 * V_wider[last_element, last_element]
wider <- taste_se_ratio(house$results, V_diagonal, V_wider)
moved <- c(paste0("sd.", last), paste0("pair_sd.", others, ":", last),
           paste0("cor.", others, ":", last))
stopifnot(all(moved %in% names(wider)))
outcomes <- c(outcomes, check(
  paste0("a wider element of L for ", last, ": its standard deviation's standard ",
         "error grows"),
  wider[[paste0("sd.", last)]] > 1
))
outcomes <- c(outcomes, check(
  paste0("and every standard deviation and correlation without ", last, " stays (",
         length(wider) - length(moved), ")"),
  all(abs(wider[setdiff(names(wider), moved)] - 1) < 1e-8)
))
cat("    the ratios that move:",
    paste0(names(wider[moved]), " ", round(wider[moved], 3), collapse = "; "), "\n")

# 11. The verdict --------------------------------------------------------------
if (!all(outcomes)) {
  stop(sum(!outcomes), " of ", length(outcomes),
       " checks of R_paper/tests/test_model_measures.R failed")
}
cat("\nAll", length(outcomes), "checks passed\n")
