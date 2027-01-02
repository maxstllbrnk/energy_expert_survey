################################################################################
# test_model_measures.R — do the jackknife, the Wald tests and the measures of
#                         the models (block 3) do what they say?
# Inputs : a synthetic run up to 09_explained.R (the tables of every pair of
#          08 and 09), after 06_estimate_models.R in both arms: in arm
#          nofw the fits house and main with their jackknife,
#          jackknife_moves.rds and model.rds; cells.rds; in both arms the
#          jackknives and the checks' true moves; in arm fw model.rds of
#          main and its check of 15.7; reference_values.rds, sample.rds,
#          answers.rds; REPORT_DIR/price_rule.rds; 07's house.rds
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
#          the noise taken off once in a draw would not; the median odds ratio
#          of two experts with the same characteristics (2026-12-28) from Model
#          1's and the noise-adjusted share, and its interval from the draws of
#          Model 2's variance plus the noise; that the interval of a
#          ratio of explained_measures() is unbounded exactly where its
#          denominator does not lie more than 1.96 standard errors of its draws
#          above 0 (14.16.1 (b)), row by row, with every coefficient and without
#          the screened ones, on the fits as they are, with the added
#          coefficients four times as large, and with planted cases that set off
#          each branch of the rule (an option whose shift rests on one screened
#          coefficient, an option whose row of L is near 0); and that
#          taste_se_ratio() gives 1 for the same matrix twice and moves only
#          the standard deviations and correlations of the option whose element
#          of L is wider (14.16.2 (c)); that figure_parts() leaves out no
#          recommendation in both arms (Max, 2026-12-28) and, of the other
#          options, exactly those of an arm whose parts are all unbounded there,
#          and that its note says so in one sentence (15.5 (b); since
#          2026-12-10); that it shows the series without the barely identified
#          coefficients only for an option of an arm where a part or an end of
#          its interval moves, value by value, and stops at a part without its
#          pair in the other series (Max, 2026-12-29); and, for the intervals
#          of (a) (15.4 (b)), pair_variances() against constants_covariance(),
#          draw_intervals() against quantile(), the BC columns of
#          explained_measures(), no unbounded row marked one-sided (the planted
#          row of L near 0, whose draws lie on one side), share_coverage()
#          against a slow loop by hand on the same seeds, and both coverages
#          near 95% where the ratios are nearly linear; and
#          thin_element_check() (15.7 (b), 17.6 (i)): the experts it leaves
#          out, chosen by their steps, its maxima against the steps and one
#          against nlminb() by hand, the maximum without all of them against
#          nlminb() by hand, its standard errors and effective experts, its
#          counts of planted prices, the true moves it saves, the state of the
#          code it records, that it loads, excludes and counts only the fuels
#          of priced options, and that maxima planted on the mirrored L are
#          turned back and counted and change no move, no summary and not the
#          jackknife (Q7 (a)); thin_coefficient_experts() (15.3 (c)) against
#          coefficient_cells() and one count of each kind by hand, its stop,
#          and the experts it names alone in a count, planted in a cell and
#          among the mixers;
#          newton_check() (15.3 (c)): its choice of experts by hand, each true
#          move a maximum without its expert (with a column of L turned back
#          turned again), its gaps by hand, that it loads, and maxima planted
#          on the mirrored L, as in thin_element_check();
#          jackknife_with_maxima() (17.6 (ii) (b)): the true moves in place of
#          the steps, everything that follows from them by hand, a maximum that
#          did not converge keeping its step, its two stops; that the
#          run's jackknives hold the converged maxima of their checks; that the
#          note of 09 on the taste that few experts carry
#          (thin_taste_sentence()) quotes the check the jackknife holds, the
#          moves without the experts left out in the standard errors the
#          tables use, with their direction in each combination of signs (21.4
#          (d)), a maximum that did not converge and one expert; that
#          the run's tables of every pair (tab_pairs, tab_correlations,
#          tab_explained_pairs) fill a pair's cells exactly where the arm has
#          both options, whichever order the measures hold it in; and that
#          part 4 of section 14c of the check file (22.3 (iv)), one Newton
#          step, gives the moves with an expert's likelihood simulated again
#          to within 0.05 jackknife standard errors of full refits, on arm
#          fw's Model 2, for every expert the check of 15.7 left out; and the
#          check of 14.5: that spread_measures() and explained_measures() give
#          the house's variance, the noise part of (a), (a) less it and the
#          variance of the predicted shift with the sandwich's correction as
#          by hand, the jackknife's as the measures, and change no measure;
#          and the shares of the options with the median taste of
#          spread_measures() (26.6): against a loop by hand over the houses and
#          at the reference house, the latter also against 07's baseline of
#          Model 1 (its estimate, the spread of its draws and its interval);
#          that they add up to 1, at the estimate and in every draw; and that
#          with L at 0 the two shares coincide; the median odds ratio over the
#          house's at 200 kWh/m² (37.8 (b)) and at 70 kWh/m² (2026-12-28) by
#          hand, at the estimate and in every draw, and unchanged where those
#          coefficients turn sign; and the numbers of the text for the step
#          from 70 to 120 kWh/m² in the run's numbers.csv, in both arms, by
#          hand from the fits; and, in the same way, the numbers of the text of
#          2 January 2027: the median odds ratio over the whole range of the
#          heat demand, each option's probability after each change of the house,
#          the effect of built in 2000 at 70 kWh/m² and the four renewable
#          options together at the reference vignette
################################################################################
# Run from the project root, in a session with CLAUDECODE=1, after a synthetic
# run up to R_paper/09_explained.R:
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
stopifnot(all(c(hvac, sweep, "expects_fall") %in% names(main$results$coefficients)),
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
       characteristic = "expects_fall", value = "1", option = "its options",
       expected = "expects_fall")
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
       characteristic = "expects_fall", value = "1", option = "the other options",
       count = 2, expected = "expects_fall")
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
# screened (Claude's reading of the review, 4.7, agreed by Max on 2026-12-06,
# 14.10)
cat("\nThe screen of barely identified coefficients:\n")
moves_house <- readRDS(file.path(MODELS_DIR, "nofw", "house", "jackknife_moves.rds"))
moves_main <- readRDS(file.path(MODELS_DIR, "nofw", "main", "jackknife_moves.rds"))
main_model <- readRDS(file.path(MODELS_DIR, "nofw", "main", "model.rds"))
contrasts <- expert_contrasts(main_model, house$copy, main$copy)
rm(main_model)
blocks <- added_blocks(contrasts$added, main$copy$outcomes, "nofw")
dummy_coefficient <- paste0("hp_course_taken:", technologies[1])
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

# 8b. The median odds ratio at the same characteristics -------------------------
# mor_same (Max, 2026-12-28), by hand in two ways: at the estimate from the MOR
# that 08's function gives Model 1 and the noise-adjusted share, MOR to the power
# sqrt(1 - share), which is how the paper explains it; and its interval from the
# draws of Model 2's variance plus the noise. The control: without the noise it
# would be smaller for every option.
cat("\nThe median odds ratio of two experts with the same characteristics:\n")
of_heat_pump <- explained$explained %>%
  filter(technology_2 == REFERENCE_OPTION) %>%
  select(technology_1, measure, estimate) %>%
  pivot_wider(names_from = measure, values_from = estimate) %>%
  left_join(spread$measures %>%
              filter(measure == "mor", technology_2 == REFERENCE_OPTION) %>%
              select(technology_1, mor = estimate),
            by = "technology_1", relationship = "one-to-one")
same_rows <- explained$explained %>%
  filter(measure == "mor_same")
same_draws <- exp(sqrt(2) * qnorm(0.75) *
                    sqrt(explained$draws$var_larger +
                           rep(noise_shift$noise, each = n_test_draws)))
# quantile() of each column: the 2.5th and the 97.5th percentile, one column each
same_interval <- apply(same_draws, 2, quantile, probs = c(0.025, 0.975), names = FALSE)
outcomes <- c(outcomes, check(
  paste0("the MOR of Model 1 to the power of the root of 1 less the noise-adjusted ",
         "share, every option (", nrow(of_heat_pump), ")"),
  nrow(of_heat_pump) == length(technologies) &&
    max(abs(of_heat_pump$mor_same -
              of_heat_pump$mor^sqrt(1 - of_heat_pump$share_adjusted))) < 1e-10
))
outcomes <- c(outcomes, check(
  paste0("its interval: the percentiles over the draws of Model 2's variance plus the ",
         "noise, every pair (", nrow(same_rows), ")"),
  identical(same_rows$technology_1, noise_shift$technology_1) &&
    identical(same_rows$technology_2, noise_shift$technology_2) &&
    max(abs(same_rows$ci_low - same_interval[1, ]),
        abs(same_rows$ci_high - same_interval[2, ])) < 1e-10
))
outcomes <- c(outcomes, check(
  "the control: without the noise it would be smaller, every option",
  all(exp(sqrt(2) * qnorm(0.75) * sqrt(of_heat_pump$var_larger)) <
        of_heat_pump$mor_same - 1e-6)
))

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
# The noise part of option b divides by Model 1's variance of its taste, a sum
# of squares of a row of L near 0, whose estimate lies below nearly all its
# draws: so nearly all draws of the noise part lie below its estimate. The row
# is unbounded, so it shows "unbounded" and is not marked one-sided
# (r-reviewer of 2026-12-06)
b_noise <- planted_cases$explained %>%
  filter(technology_1 == option_b, technology_2 == REFERENCE_OPTION,
         measure == "noise_part")
outcomes <- c(outcomes, check(
  paste0("planted: the noise part of ", option_b, " unbounded with its draws on one ",
         "side of the estimate (", round(100 * b_noise$below, 1), "% below), not ",
         "marked one-sided"),
  nrow(b_noise) == 1 && (b_noise$below < 0.025 || b_noise$below > 0.975) &&
    is.infinite(b_noise$ci_low) && identical(b_noise$one_sided, FALSE)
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

# 11. The figure of the parts of the shift (15.5 (b)) ---------------------------
# Hand-made parts of both arms: in fw, the gas or oil heating has every interval
# unbounded, in both series, and the hybrid heating a bounded interval in one
# series only; in nofw, the gas or oil heating is bounded. figure_parts() leaves
# out the gas or oil heating in fw alone, keeps the hybrid heating in fw with
# both series and the gas or oil heating in nofw, and its note says so in one
# sentence, the same whichever options are left out (since 2026-12-10, so that
# the note stays within NOTE_MAX_WORDS words). No recommendation, bounded in both
# arms, never enters the figure (Max, 2026-12-28), nor does a row of another
# comparison or of a characteristic. The series without the barely identified
# coefficients is shown only for an option of an arm where it differs from the one
# with every coefficient (Max, 2026-12-29): in nofw the two are the same, so the gas
# or oil heating shows one series there, bounded or not.
cat("\nThe figure of the parts of the shift (15.5 (b)):\n")
part_rows <- function(arm, technology, screened, bounded) {
  tibble(arm = arm, comparison = "house_main", technology = technology,
         kind = "block", name = BLOCK_ORDER, screened = screened, estimate = 0.2,
         ci_low = if (bounded) 0.1 else -Inf, ci_high = if (bounded) 0.3 else Inf)
}
gas_or_oil <- "Gas- oder Ölheizung"
planted_parts <- bind_rows(
  part_rows("fw", gas_or_oil, FALSE, FALSE),
  part_rows("fw", gas_or_oil, TRUE, FALSE),
  part_rows("fw", "Hybridheizung", FALSE, FALSE),
  part_rows("fw", "Hybridheizung", TRUE, TRUE),
  part_rows("nofw", gas_or_oil, FALSE, TRUE),
  part_rows("nofw", gas_or_oil, TRUE, TRUE),
  part_rows("fw", NONE_OPTION, FALSE, TRUE),
  part_rows("fw", NONE_OPTION, TRUE, TRUE),
  part_rows("nofw", NONE_OPTION, FALSE, TRUE),
  part_rows("fw", "Pelletheizung", FALSE, FALSE) %>%
    mutate(comparison = "house_facts"),
  part_rows("fw", "Pelletheizung", FALSE, FALSE) %>%
    mutate(kind = "characteristic")
)
figure <- figure_parts(planted_parts)
outcomes <- c(outcomes, check(
  "left out: the option whose every part is unbounded, in that arm only",
  nrow(figure$left_out) == 1 && figure$left_out$arm == "fw" &&
    figure$left_out$technology == gas_or_oil
))
outcomes <- c(outcomes, check(
  paste0("shown: the option bounded in one series, with both, and the other ",
         "arm's option, whose two series are the same, with one; no ",
         "recommendation, other comparison or kind never"),
  nrow(figure$shown) == 3 * length(BLOCK_ORDER) &&
    !any(figure$shown$arm == "fw" & figure$shown$technology == gas_or_oil) &&
    !any(figure$shown$technology == NONE_OPTION) &&
    sum(figure$shown$technology == "Hybridheizung") == 2 * length(BLOCK_ORDER) &&
    !any(figure$shown$screened & figure$shown$technology == gas_or_oil) &&
    all(figure$shown$comparison == "house_main" & figure$shown$kind == "block")
))
left_out_sentence <- paste("Left out: the option no recommendation, and any option of",
                           "a group unbounded throughout.")
outcomes <- c(outcomes, check(
  "the note says that no recommendation and another option are left out",
  figure$sentence == left_out_sentence
))
# Unbounded in both arms, and a second option left out in fw
both_arms <- planted_parts %>%
  mutate(ci_low = if_else(arm == "nofw" & technology == gas_or_oil, -Inf, ci_low),
         ci_high = if_else(arm == "nofw" & technology == gas_or_oil, Inf, ci_high)) %>%
  bind_rows(part_rows("fw", "Pelletheizung", FALSE, FALSE),
            part_rows("fw", "Pelletheizung", TRUE, FALSE))
figure_both <- figure_parts(both_arms)
outcomes <- c(outcomes, check(
  paste0("unbounded in both arms: left out of both, a second option left out in ",
         "fw, and the same sentence"),
  nrow(figure_both$left_out) == 3 &&
    setequal(paste(figure_both$left_out$arm, figure_both$left_out$technology),
             c(paste("fw", gas_or_oil), paste("nofw", gas_or_oil),
               "fw Pelletheizung")) &&
    figure_both$sentence == left_out_sentence
))
# Without the rows planted unbounded; the hybrid heating's in both series, as the
# second series needs the first beside it
figure_bounded <- figure_parts(planted_parts %>%
                                 filter(!is.infinite(ci_low), technology != "Hybridheizung"))
outcomes <- c(outcomes, check(
  "nothing unbounded: only no recommendation left out, and the note says so",
  nrow(figure_bounded$left_out) == 0 &&
    figure_bounded$sentence == "Left out: the option no recommendation."
))
# The series without the barely identified coefficients, case by case, on two
# options of fw and one of nofw whose two series are the same: none is shown. Then
# one value moves at a time, and that option alone, in that arm alone, shows the
# second series, with every block: one estimate by 0.01 percentage points; one end
# of an interval; one end that becomes infinite; and the part of a characteristic
# alone, which gives the figure of the blocks its second series too, as both
# figures judge an option on all of its parts. A gap of a rounding error, 1e-12,
# moves nothing.
same_series <- bind_rows(
  part_rows("fw", gas_or_oil, FALSE, TRUE),
  part_rows("fw", gas_or_oil, TRUE, TRUE),
  part_rows("fw", "Pelletheizung", FALSE, FALSE),
  part_rows("fw", "Pelletheizung", TRUE, FALSE),
  part_rows("fw", "Hybridheizung", FALSE, TRUE),
  part_rows("fw", "Hybridheizung", TRUE, TRUE),
  part_rows("nofw", gas_or_oil, FALSE, TRUE),
  part_rows("nofw", gas_or_oil, TRUE, TRUE),
  part_rows("fw", NONE_OPTION, FALSE, TRUE),
  part_rows("fw", NONE_OPTION, TRUE, TRUE) %>%
    mutate(estimate = 5)
)
same_series <- bind_rows(
  same_series,
  same_series %>%
    mutate(kind = "characteristic", name = paste("characteristic of", name))
)
outcomes <- c(outcomes, check(
  "the screen moves no recommendation alone: no option shows the second series",
  !any(figure_parts(same_series)$shown$screened) &&
    !any(figure_parts(same_series, "characteristic")$shown$screened) &&
    nrow(figure_parts(same_series)$shown) == 3 * length(BLOCK_ORDER)
))
# is_moved: the one row of the second series that each case moves
is_moved <- same_series$screened & same_series$arm == "fw" &
  same_series$technology == gas_or_oil & same_series$name == BLOCK_ORDER[2]
is_moved_characteristic <- same_series$screened & same_series$arm == "fw" &
  same_series$technology == gas_or_oil &
  same_series$name == paste("characteristic of", BLOCK_ORDER[2])
stopifnot(sum(is_moved) == 1, sum(is_moved_characteristic) == 1)
moved_cases <- list(
  "an estimate" = same_series %>%
    mutate(estimate = if_else(is_moved, estimate + 1e-4, estimate)),
  "the upper end of an interval" = same_series %>%
    mutate(ci_high = if_else(is_moved, ci_high + 0.05, ci_high)),
  "a lower end that becomes infinite" = same_series %>%
    mutate(ci_low = if_else(is_moved, -Inf, ci_low)),
  "a characteristic's part alone" = same_series %>%
    mutate(estimate = if_else(is_moved_characteristic, estimate + 1e-4, estimate))
)
for (case in names(moved_cases)) {
  for (kind_shown in c("block", "characteristic")) {
    second_series <- figure_parts(moved_cases[[case]], kind_shown)$shown %>%
      filter(screened)
    outcomes <- c(outcomes, check(
      paste0("the screen moves ", case, ": its option and arm alone show the second ",
             "series (", kind_shown, "s)"),
      nrow(second_series) == length(BLOCK_ORDER) && all(second_series$arm == "fw") &&
        all(second_series$technology == gas_or_oil)
    ))
  }
}
outcomes <- c(outcomes, check(
  "a gap of a rounding error moves nothing",
  !any(figure_parts(same_series %>%
                      mutate(estimate = if_else(screened, estimate + 1e-12, estimate))
                    )$shown$screened)
))
# try(silent = TRUE): goes on after an error, whose text it returns
missing_part <- try(figure_parts(same_series[same_series$screened | !same_series$name %in%
                                               BLOCK_ORDER[2], ]), silent = TRUE)
outcomes <- c(outcomes, check(
  "a part of the second series without its part in the first stops",
  inherits(missing_part, "try-error") && grepl("has no part with every", missing_part)
))
# The characteristics' parts are asked for by their kind (since 2026-12-28)
figure_characteristics <- figure_parts(planted_parts, "characteristic")
outcomes <- c(outcomes, check(
  "asked for the characteristics, it returns no block",
  nrow(figure_characteristics$shown) == 0 &&
    identical(figure_characteristics$left_out$technology, "Pelletheizung")
))
outcomes <- c(outcomes, check(
  "every characteristic of a figure or table has a short label too, once",
  identical(names(CHARACTERISTIC_LABELS_SHORT), names(CHARACTERISTIC_LABELS)) &&
    anyDuplicated(CHARACTERISTIC_LABELS_SHORT) == 0
))
outcomes <- c(outcomes, check(
  "every block has a label, and Prices reads \"Prices and expectations\"",
  all(BLOCK_ORDER %in% names(BLOCK_LABELS)) &&
    BLOCK_LABELS[["Prices"]] == "Prices and expectations"
))
outcomes <- c(outcomes, check(
  paste0("the sentence on the option priced like the heat pump names the hybrid ",
         "heating, and is empty without it"),
  grepl("Hybrid: priced like the heat pump, so 0 in the prices.",
        same_carrier_sentence(technologies), fixed = TRUE) &&
    same_carrier_sentence(setdiff(technologies, "Hybridheizung")) == ""
))

# 12. The two intervals of (a) and their coverage check (15.4 (b)) -------------
# pair_variances() gives what constants_covariance() gives; draw_intervals()
# gives quantile()'s percentiles, and BC at the levels Phi(2 z0 -/+ 1.96), the
# same as the percentiles where half the draws lie below the estimate;
# explained_measures() gives BC and the share below for (a) and its two rows
# only, unbounded where the percentile interval is; share_coverage() counts what
# a slow loop by hand counts, from constants_covariance() and quantile(); and
# where the variance is so small that the ratios are nearly linear, both
# intervals cover about 95%.
cat("\nThe two intervals of (a) and their coverage check (15.4 (b)):\n")
pairs_main <- outcome_pairs(main$results$outcomes)
#' Var(eta_a - eta_b) of every pair from constants_covariance(), one row at a
#' time: the slow way, for the checks
slow_pair_variances <- function(L_rows, results) {
  values <- matrix(NA_real_, nrow(L_rows), nrow(pairs_main))
  for (r in seq_len(nrow(L_rows))) {
    Sigma <- constants_covariance(L_rows[r, ], results)
    values[r, ] <- Sigma[cbind(pairs_main$a, pairs_main$a)] +
      Sigma[cbind(pairs_main$b, pairs_main$b)] -
      2 * Sigma[cbind(pairs_main$a, pairs_main$b)]
  }
  values
}
set.seed(20261207)
largest_gap <- 0
for (fit in list(house, main)) {
  L_names <- l_elements(fit$results)
  L_rows <- rbind(fit$results$coefficients[L_names],
                  MASS::mvrnorm(50, fit$results$coefficients[L_names],
                                fit$copy$vcov[L_names, L_names]))
  colnames(L_rows) <- L_names
  gap <- max(abs(pair_variances(L_rows, fit$results, pairs_main) -
                   slow_pair_variances(L_rows, fit$results)))
  largest_gap <- max(largest_gap, gap)
}
outcomes <- c(outcomes, check(
  paste0("pair_variances() = constants_covariance(), both fits, the estimate and 50 ",
         "draws (largest gap ", signif(largest_gap, 2), ")"),
  largest_gap < 1e-10
))

# draw_intervals() on 1,000 draws at the normal quantiles: half of them lie
# below 0, and 69% below 0.5
grid_draws <- matrix(qnorm(ppoints(1000)), ncol = 1)
at_zero <- draw_intervals(grid_draws, 0)
outcomes <- c(outcomes, check(
  "draw_intervals(): the percentiles are quantile()'s; half below, BC is the same",
  at_zero$below == 0.5 &&
    abs(at_zero$percentile_low - quantile(grid_draws, 0.025, names = FALSE)) < 1e-12 &&
    abs(at_zero$percentile_high - quantile(grid_draws, 0.975, names = FALSE)) < 1e-12 &&
    abs(at_zero$bc_low - at_zero$percentile_low) < 1e-12 &&
    abs(at_zero$bc_high - at_zero$percentile_high) < 1e-12
))
at_half <- draw_intervals(grid_draws, 0.5)
z0 <- qnorm(mean(grid_draws < 0.5))
outcomes <- c(outcomes, check(
  "more draws below the estimate: BC moves up, to quantile() at Phi(2 z0 -/+ 1.96)",
  at_half$bc_low > at_half$percentile_low && at_half$bc_high > at_half$percentile_high &&
    abs(at_half$bc_low - quantile(grid_draws, pnorm(2 * z0 + qnorm(0.025)),
                                  names = FALSE)) < 1e-12 &&
    abs(at_half$bc_high - quantile(grid_draws, pnorm(2 * z0 + qnorm(0.975)),
                                   names = FALSE)) < 1e-12 &&
    !at_half$one_sided
))
# Fewer than 2.5% of the draws on one side: the column is marked one-sided and
# keeps BC (Max, 2026-12-06, decisions of 3 December, 17.5 (b)), which then,
# like the percentile interval, excludes the estimate. Three columns: the
# estimate below every draw (its share kept half a draw from 0), 2% of the
# draws below it, and 3% below it, where both intervals still hold it.
edge_estimates <- c(min(grid_draws) - 1, quantile(grid_draws, 0.02, names = FALSE) + 1e-9,
                    quantile(grid_draws, 0.03, names = FALSE) + 1e-9)
edge <- draw_intervals(cbind(grid_draws, grid_draws, grid_draws), edge_estimates)
edge_z0 <- qnorm(c(0.5 / 1000, 0.02, 0.03))
edge_bc_low <- c()
edge_bc_high <- c()
for (k in 1:3) {
  edge_bc_low[k] <- quantile(grid_draws, pnorm(2 * edge_z0[k] + qnorm(0.025)), names = FALSE)
  edge_bc_high[k] <- quantile(grid_draws, pnorm(2 * edge_z0[k] + qnorm(0.975)), names = FALSE)
}
outcomes <- c(outcomes, check(
  paste0("below every draw and 2% below: one-sided, BC at quantile() at Phi(2 z0 -/+ 1.96) ",
         "and the estimate in neither interval; 3% below: in both"),
  identical(edge$one_sided, c(TRUE, TRUE, FALSE)) &&
    max(abs(edge$bc_low - edge_bc_low)) < 1e-12 &&
    max(abs(edge$bc_high - edge_bc_high)) < 1e-12 &&
    edge$bc_low[1] > edge_estimates[1] && edge$percentile_low[1] > edge_estimates[1] &&
    edge$bc_high[2] < edge_estimates[2] && edge$percentile_low[2] > edge_estimates[2] &&
    edge$bc_low[3] <= edge_estimates[3] && edge_estimates[3] <= edge$bc_high[3] &&
    edge$percentile_low[3] <= edge_estimates[3]
))

# explained_measures() of section 8 (b): BC and the share below for the three
# ratios only, and BC unbounded exactly where the percentile interval is
share_rows <- explained$explained %>%
  filter(measure %in% SHARE_MEASURES)
other_rows <- explained$explained %>%
  filter(!measure %in% SHARE_MEASURES)
outcomes <- c(outcomes, check(
  paste0("explained_measures(): BC and the share below for (a) and its two rows (",
         nrow(share_rows), "), none for the other measures"),
  !anyNA(share_rows$below) && !anyNA(share_rows$bc_low) &&
    all(share_rows$below >= 0 & share_rows$below <= 1) &&
    all(is.na(other_rows$below) & is.na(other_rows$bc_low) & is.na(other_rows$bc_high))
))
outcomes <- c(outcomes, check(
  "and BC is unbounded exactly where the percentile interval is",
  identical(is.infinite(share_rows$bc_low), is.infinite(share_rows$ci_low)) &&
    identical(is.infinite(share_rows$bc_high), is.infinite(share_rows$ci_high))
))
# The share below of (a), from the draws of both models' variances that
# explained_measures() returns, against the estimate: the estimate's row, not a
# draw, is what the draws are compared with
share_draws <- 1 - explained$draws$var_larger / explained$draws$var_smaller
residual_rows <- share_rows %>%
  filter(measure == "share_residual")
below_by_hand <- colMeans(sweep(share_draws, 2, residual_rows$estimate, "<"))
outcomes <- c(outcomes, check(
  "the share below of (a): its draws against its estimate, as counted by hand",
  nrow(residual_rows) == ncol(share_draws) &&
    max(abs(residual_rows$below - below_by_hand)) < 1e-12 &&
    all(residual_rows$one_sided == ((below_by_hand < 0.025 | below_by_hand > 0.975) &
                                      is.finite(residual_rows$ci_low)))
))

# share_coverage() against a slow loop by hand, on 20 estimates of 300 draws
# each: the same seeds, the same draws, constants_covariance() and quantile().
# The joint variance here is the two fits' own, side by side.
names_small <- names(house$results$coefficients)
names_large <- names(main$results$coefficients)
theta_joint <- c(unname(house$results$coefficients), unname(main$results$coefficients))
V_joint <- matrix(0, length(theta_joint), length(theta_joint))
V_joint[seq_along(names_small), seq_along(names_small)] <-
  house$copy$vcov[names_small, names_small]
V_joint[length(names_small) + seq_along(names_large),
        length(names_small) + seq_along(names_large)] <-
  main$copy$vcov[names_large, names_large]
var_small_hat <- slow_pair_variances(
  matrix(house$results$coefficients, nrow = 1,
         dimnames = list(NULL, names_small)), house$results)[1, ]
noise_test <- 0.05 * var_small_hat
n_by_hand <- 20
draws_by_hand <- 300
fast <- share_coverage(theta_joint, V_joint, house$results, main$results, pairs_main,
                       noise_test, n_by_hand, draws_by_hand)
L_small <- l_elements(house$results)
L_large <- l_elements(main$results)
positions <- c(match(L_small, names_small),
               length(names_small) + match(L_large, names_large))
eigen_V <- eigen(V_joint[positions, positions], symmetric = TRUE)
root <- eigen_V$vectors %*% diag(sqrt(pmax(eigen_V$values, 0)), length(positions))
#' The three ratios of every pair from constants_covariance(), the slow way
slow_shares <- function(L_rows) {
  small <- L_rows[, seq_along(L_small), drop = FALSE]
  large <- L_rows[, length(L_small) + seq_along(L_large), drop = FALSE]
  colnames(small) <- L_small
  colnames(large) <- L_large
  var_s <- slow_pair_variances(small, house$results)
  var_l <- slow_pair_variances(large, main$results)
  noise_part <- sweep(1 / var_s, 2, noise_test, "*")
  list(values = cbind(1 - var_l / var_s, noise_part, 1 - var_l / var_s - noise_part),
       var_s = var_s)
}
truth <- slow_shares(matrix(theta_joint[positions], nrow = 1))$values[1, ]
# Rows: covered with the percentiles and with BC, an unbounded interval
# covering; bounded; the share below; covered among the bounded, with each;
# bounded and one-sided, where BC too is kept (17.5 (b))
by_hand <- matrix(0, 7, length(truth))
for (r in seq_len(n_by_hand)) {
  set.seed(COVERAGE_SEED + r)
  estimate <- theta_joint[positions] + drop(root %*% rnorm(length(positions)))
  draws <- matrix(rnorm(draws_by_hand * length(positions)), draws_by_hand) %*% t(root)
  draws <- draws + matrix(estimate, draws_by_hand, length(positions), byrow = TRUE)
  at_estimate <- slow_shares(matrix(estimate, nrow = 1))
  of_draws <- slow_shares(draws)
  for (k in seq_along(truth)) {
    column <- of_draws$values[, k]
    below <- mean(column < at_estimate$values[1, k])
    z0_k <- qnorm(min(max(below, 0.5 / draws_by_hand), 1 - 0.5 / draws_by_hand))
    percentile <- quantile(column, c(0.025, 0.975), names = FALSE)
    bc <- quantile(column, pnorm(2 * z0_k + qnorm(c(0.025, 0.975))), names = FALSE)
    one_sided <- below < 0.025 || below > 0.975
    covers_percentile <- percentile[1] <= truth[k] && truth[k] <= percentile[2]
    covers_bc <- bc[1] <= truth[k] && truth[k] <= bc[2]
    pair <- (k - 1) %% nrow(pairs_main) + 1
    bounded <- at_estimate$var_s[1, pair] > qnorm(0.975) * sd(of_draws$var_s[, pair])
    by_hand[1, k] <- by_hand[1, k] + (!bounded || covers_percentile)
    by_hand[2, k] <- by_hand[2, k] + (!bounded || covers_bc)
    by_hand[3, k] <- by_hand[3, k] + bounded
    by_hand[4, k] <- by_hand[4, k] + below
    by_hand[5, k] <- by_hand[5, k] + (bounded && covers_percentile)
    by_hand[6, k] <- by_hand[6, k] + (bounded && covers_bc)
    by_hand[7, k] <- by_hand[7, k] + (bounded && one_sided)
  }
}
# Among the bounded, NA where none is: what share_coverage() saves
bounded_percentile_by_hand <- by_hand[5, ] / by_hand[3, ]
bounded_bc_by_hand <- by_hand[6, ] / by_hand[3, ]
bounded_percentile_by_hand[by_hand[3, ] == 0] <- NA
bounded_bc_by_hand[by_hand[3, ] == 0] <- NA
outcomes <- c(outcomes, check(
  paste0("share_coverage() = a slow loop by hand: the truth, both coverages, the ",
         "bounded share and the share below (", n_by_hand, " estimates, ",
         length(truth), " rows)"),
  max(abs(fast$truth - truth)) < 1e-10 &&
    max(abs(fast$covered_percentile - by_hand[1, ] / n_by_hand)) < 1e-12 &&
    max(abs(fast$covered_bc - by_hand[2, ] / n_by_hand)) < 1e-12 &&
    max(abs(fast$bounded - by_hand[3, ] / n_by_hand)) < 1e-12 &&
    max(abs(fast$below - by_hand[4, ] / n_by_hand)) < 1e-12
))
outcomes <- c(outcomes, check(
  paste0("and the coverages among the bounded estimates and the one-sided share (",
         sum(by_hand[3, ] > 0), " rows ever bounded)"),
  identical(is.na(fast$bounded_covered_percentile), is.na(bounded_percentile_by_hand)) &&
    identical(is.na(fast$bounded_covered_bc), is.na(bounded_bc_by_hand)) &&
    max(abs(fast$bounded_covered_percentile - bounded_percentile_by_hand), na.rm = TRUE) < 1e-12 &&
    max(abs(fast$bounded_covered_bc - bounded_bc_by_hand), na.rm = TRUE) < 1e-12 &&
    max(abs(fast$one_sided - by_hand[7, ] / n_by_hand)) < 1e-12
))

# Where the variance is so small that the ratios are nearly linear in L, both
# intervals cover about 95%: 1,000 estimates, so that a coverage of 95% falls
# outside 92.5% to 97.5% with a chance of about 3 in 10,000 per row
linear <- share_coverage(theta_joint, V_joint * 1e-4, house$results, main$results,
                         pairs_main, noise_test, 1000, 400) %>%
  filter(technology_2 == REFERENCE_OPTION)
outcomes <- c(outcomes, check(
  paste0("nearly linear: both intervals cover 92.5% to 97.5% in every row against ",
         "the heat pump (", nrow(linear), ")"),
  all(linear$covered_percentile >= 0.925 & linear$covered_percentile <= 0.975 &
        linear$covered_bc >= 0.925 & linear$covered_bc <= 0.975)
))
cat("    nearly linear, percentile:",
    paste(round(100 * linear$covered_percentile, 1), collapse = ", "),
    "| BC:", paste(round(100 * linear$covered_bc, 1), collapse = ", "), "\n")

# 13. The check of an element of L that few experts carry (15.7 (b)) -----------
# On arm nofw's Model 2, in a folder of its own, on two R sessions: the element
# of L between two options of different fuels with the fewest effective
# experts, at most three experts left out. Before the call, the three experts
# with the largest squares of their moves get planted prices, so that each count
# of those left out is above 0: the first a blank price and a blank expected
# change of the row's fuel and a price of the column's fuel below the band; the
# second a price of the row's fuel above the band and a blank price and
# expected change of the column's fuel; the third a price of each fuel that is
# not usable. Checked: the experts left out are those three, in that order;
# each maximum converged and lies at least as high as the step; the first
# maximum against one found by hand with nlminb() from the estimate; the moves
# with the steps and the standard errors with the maxima against the saved
# moves; the counts against counts by hand; a second call loads the check; an
# excluded expert is never left out; an element of no recommendation counts
# the prices of its other option's fuel only; and a maximum forced not to
# converge keeps its expert's step in the summaries with the maxima.
cat("\nThe check of an element of L that few experts carry (15.7 (b)):\n")
main_model <- readRDS(file.path(MODELS_DIR, "nofw", "main", "model.rds"))
thin_dir <- file.path(SECURE_DIR, "test_model_measures", "thin")
unlink(thin_dir, recursive = TRUE)
dir.create(thin_dir, recursive = TRUE, showWarnings = FALSE)
invisible(file.copy(file.path(MODELS_DIR, "nofw", "main", "jackknife_moves.rds"), thin_dir))
thin_results <- main$results
thin_results$folder <- thin_dir
theta_hat <- main$results$coefficients
G <- length(moves_main$experts)

# The elements of L with the options of their row and column
random_names <- main$results$random$name
random_options <- main$results$random$technology
element_options <- tibble()
for (i in seq_along(random_names)) {
  for (j in seq_len(i)) {
    element_options <- bind_rows(element_options, tibble(
      parameter = paste0("chol.", random_names[j], ":", random_names[i]),
      row_option = random_options[i], column_option = random_options[j]
    ))
  }
}
element_options <- element_options %>%
  filter(parameter %in% names(theta_hat)) %>%
  left_join(main$jackknife$se %>% select(parameter, effective_experts),
            by = "parameter", relationship = "one-to-one")
two_fuels <- element_options %>%
  filter(row_option %in% names(FUEL_OF_OPTION), column_option %in% names(FUEL_OF_OPTION))
two_fuels <- two_fuels[FUEL_OF_OPTION[two_fuels$row_option] !=
                         FUEL_OF_OPTION[two_fuels$column_option], ] %>%
  arrange(effective_experts)
thin_element <- two_fuels$parameter[1]
row_fuel <- FUEL_OF_OPTION[[two_fuels$row_option[1]]]
column_fuel <- FUEL_OF_OPTION[[two_fuels$column_option[1]]]

# The three experts with the largest squares of their moves, by hand, from the
# steps, from which the check chooses (the run's jackknife holds true maxima in
# place of some steps, 17.6 (ii) (b))
element_moves <- moves_main$moves_steps[, thin_element]
by_size <- order(element_moves^2, decreasing = TRUE)
top <- by_size[1:3]
expected_shares <- element_moves[top]^2 / sum(element_moves^2)
stopifnot(sum(expected_shares) < 0.5)
top_experts <- moves_main$experts[top]

# Their planted prices
price_rule <- readRDS(file.path(REPORT_DIR, "price_rule.rds"))$rule
median_of <- function(fuel) {
  price_rule$median[price_rule$fuel == fuel]
}
planted <- readRDS(file.path(CLEAN_DATA_DIR, "sample.rds")) %>%
  filter(arm == "nofw")
first <- planted$resp_uid == top_experts[1]
second <- planted$resp_uid == top_experts[2]
third <- planted$resp_uid == top_experts[3]
stopifnot(sum(first) == 1, sum(second) == 1, sum(third) == 1)
planted[[paste0("price_", row_fuel, "_kwh")]][first] <- NA
planted[[paste0("price_", row_fuel, "_treatment")]][first] <- "blank"
planted[[paste0("pexp_", row_fuel)]][first] <- NA
planted[[paste0("price_", column_fuel, "_kwh")]][first] <- median_of(column_fuel) / 3
planted[[paste0("price_", column_fuel, "_treatment")]][first] <- "as reported"
planted[[paste0("price_", row_fuel, "_kwh")]][second] <- median_of(row_fuel) * 3
planted[[paste0("price_", row_fuel, "_treatment")]][second] <- "as reported"
planted[[paste0("price_", column_fuel, "_kwh")]][second] <- NA
planted[[paste0("price_", column_fuel, "_treatment")]][second] <- "blank"
planted[[paste0("pexp_", column_fuel)]][second] <- NA
for (fuel in c(row_fuel, column_fuel)) {
  planted[[paste0("price_", fuel, "_kwh")]][third] <- NA
  planted[[paste0("price_", fuel, "_treatment")]][third] <- "not usable"
}

thin <- thin_element_check(main_model, thin_results, main$jackknife, thin_element,
                           planted, price_rule, share = 0.5, max_experts = 3,
                           n_workers = 2)
#' How many experts effectively carry a vector of moves
effective <- function(m) {
  sum(m^2)^2 / sum(m^4)
}
outcomes <- c(outcomes, check(
  paste0("left out: the three experts with the largest squares of their moves of ",
         thin_element, ", in that order"),
  thin$n_chosen == 3 && isTRUE(all.equal(thin$checks$share_of_variance, expected_shares)) &&
    isTRUE(all.equal(thin$carried_steps, sum(expected_shares))) &&
    isTRUE(all.equal(thin$effective_element[["steps"]], effective(unname(element_moves))))
))
outcomes <- c(outcomes, check(
  "the check records the state of the code that made it (rules of 4 December 2026)",
  !is.null(thin$code_state) && !is.na(thin$code_state$git_commit) &&
    !is.na(thin$code_state$git_clean)
))
outcomes <- c(outcomes, check(
  "each maximum converged and lies at least as high as the step",
  all(thin$checks$converged) && all(thin$checks$log_likelihood_gain >= 0)
))

# The moves with the steps, of the element and of the variance of the row's
# taste, in their jackknife standard errors with the steps
se_element <- main$jackknife$se$se_steps[main$jackknife$se$parameter == thin_element]
row_elements <- element_options$parameter[element_options$row_option ==
                                            two_fuels$row_option[1]]
variance_hat <- sum(theta_hat[row_elements]^2)
variance_moves <- rep(NA_real_, G)
for (g in seq_len(G)) {
  variance_moves[g] <- sum((theta_hat[row_elements] +
                              moves_main$moves_steps[g, row_elements])^2) - variance_hat
}
se_variance <- sqrt((G - 1) / G * sum(variance_moves^2))
outcomes <- c(outcomes, check(
  "the moves with the steps, of the element and of the row's variance, are the saved moves",
  isTRUE(all.equal(thin$checks$element_step, unname(element_moves[top]) / se_element)) &&
    isTRUE(all.equal(thin$checks$variance_step, variance_moves[top] / se_variance)) &&
    isTRUE(all.equal(thin$se_element[["steps"]], se_element)) &&
    isTRUE(all.equal(thin$se_variance[["steps"]], se_variance)) &&
    isTRUE(all.equal(thin$variance_estimate, variance_hat))
))

# One maximum by hand: nlminb() from the estimate, in the coefficients
# themselves, and its move from the true maximum with all experts. Of the three
# left out, the expert whose step lies furthest from their maximum, so that the
# check can tell a maximum from a step (on the synthetic data of 18 December
# 2026 the first expert's step lay within 0.001 standard errors of the maximum)
prepared <- prepare_likelihood(main_model)
k_by_hand <- which.max(abs(thin$checks$element_step - thin$checks$element_maximum))
g_first <- top[k_by_hand]
minus_without <- function(theta) {
  value <- simulated_likelihood(theta, prepared, want_scores = FALSE)
  -(value$log_likelihood - value$log_likelihood_expert[g_first])
}
minus_gradient_without <- function(theta) {
  value <- simulated_likelihood(theta, prepared)
  -(colSums(value$scores) - value$scores[g_first, ])
}
# nlminb(): base R's quasi-Newton minimiser of the PORT library
by_hand <- nlminb(theta_hat, minus_without, minus_gradient_without,
                  control = list(eval.max = 5000, iter.max = 2000, rel.tol = 1e-14))
centre <- drop(main$results$inverse_hessian %*%
                 colSums(simulated_likelihood(theta_hat, prepared)$scores))
move_by_hand <- (by_hand$par - theta_hat - centre)[[thin_element]] / se_element
outcomes <- c(outcomes, check(
  paste0("the maximum of the expert whose step lies furthest from it = nlminb() by hand ",
         "from the estimate, within 0.001 standard errors of the element, and the step is not"),
  by_hand$convergence == 0 &&
    abs(move_by_hand - thin$checks$element_maximum[k_by_hand]) < 0.001 &&
    abs(thin$checks$element_step[k_by_hand] - thin$checks$element_maximum[k_by_hand]) > 0.002
))
cat(sprintf("    the move of expert %d of the three: step %.4f, maximum %.4f, by hand %.4f\n",
            k_by_hand, thin$checks$element_step[k_by_hand],
            thin$checks$element_maximum[k_by_hand], move_by_hand))

# The standard errors with the maxima, from the saved moves and the maxima
moves_with_maxima <- unname(element_moves)
moves_with_maxima[top] <- thin$checks$element_maximum * se_element
variance_with_maxima <- variance_moves
variance_with_maxima[top] <- thin$checks$variance_maximum * se_variance
outcomes <- c(outcomes, check(
  "the standard errors with the maxima follow from the saved moves and the maxima",
  isTRUE(all.equal(thin$se_element[["maxima"]],
                   sqrt((G - 1) / G * sum(moves_with_maxima^2)))) &&
    isTRUE(all.equal(thin$se_variance[["maxima"]],
                     sqrt((G - 1) / G * sum(variance_with_maxima^2)))) &&
    isTRUE(all.equal(thin$carried_maxima,
                     sum(moves_with_maxima[top]^2) / sum(moves_with_maxima^2)))
))
outcomes <- c(outcomes, check(
  "and so do the effective experts of the element and of the row's variance (17.6 (iii))",
  isTRUE(all.equal(thin$effective_element[["maxima"]], effective(moves_with_maxima))) &&
    isTRUE(all.equal(thin$effective_variance[["steps"]], effective(variance_moves))) &&
    isTRUE(all.equal(thin$effective_variance[["maxima"]], effective(variance_with_maxima)))
))

# The true moves saved beside the check, which replace the steps
# (jackknife_with_maxima()): the three experts, their maxima, the fingerprint
saved_true <- readRDS(file.path(thin_dir, thin$moves_file))
outcomes <- c(outcomes, check(
  "the saved true moves: the three experts, their moves of the element, the check's fingerprint",
  identical(saved_true$experts, top_experts) && nrow(saved_true$true_moves) == 3 &&
    isTRUE(all.equal(unname(saved_true$true_moves[, thin_element]) / se_element,
                     thin$checks$element_maximum)) &&
    identical(saved_true$converged, thin$checks$converged) &&
    identical(saved_true$fingerprint, thin$fingerprint)
))

# Without all three together (17.6 (i)): converged, its move of the element
# against one found by hand with nlminb() from the estimate, and the sums of
# their moves one at a time
together <- thin$together
minus_without_top <- function(theta) {
  value <- simulated_likelihood(theta, prepared, want_scores = FALSE)
  -(value$log_likelihood - sum(value$log_likelihood_expert[top]))
}
minus_gradient_without_top <- function(theta) {
  value <- simulated_likelihood(theta, prepared)
  -(colSums(value$scores) - colSums(value$scores[top, , drop = FALSE]))
}
together_by_hand <- nlminb(theta_hat, minus_without_top, minus_gradient_without_top,
                           control = list(eval.max = 5000, iter.max = 2000, rel.tol = 1e-14))
move_together_by_hand <- (together_by_hand$par - theta_hat - centre)[[thin_element]] /
  se_element
outcomes <- c(outcomes, check(
  paste0("without all three together: converged, = nlminb() by hand within 0.001 ",
         "standard errors, and the sums of the moves one at a time"),
  isTRUE(together$converged) && together$scaled_gradient < 1e-6 &&
    together_by_hand$convergence == 0 &&
    abs(move_together_by_hand - together$element_move) < 0.001 &&
    isTRUE(all.equal(together$element_sum_steps, sum(thin$checks$element_step))) &&
    isTRUE(all.equal(together$element_sum_maxima, sum(thin$checks$element_maximum))) &&
    isTRUE(all.equal(together$variance_sum_steps, sum(thin$checks$variance_step))) &&
    isTRUE(all.equal(together$variance_sum_maxima, sum(thin$checks$variance_maximum)))
))
cat(sprintf(paste0("    without all three: the element moves %.4f (by hand %.4f); one at a ",
                   "time, the steps add to %.4f, the maxima to %.4f\n"),
            together$element_move, move_together_by_hand, together$element_sum_steps,
            together$element_sum_maxima))

# The counts of the prices, by hand
hand_counts <- tibble()
is_left_out <- planted$resp_uid %in% top_experts
for (fuel in c(row_fuel, column_fuel)) {
  price <- planted[[paste0("price_", fuel, "_kwh")]]
  treatment <- planted[[paste0("price_", fuel, "_treatment")]]
  kinds <- list(
    "price blank" = treatment == "blank",
    "price not usable" = treatment == "not usable",
    "price outside the band" = !is.na(price) &
      (price < median_of(fuel) / 2 | price > median_of(fuel) * 2),
    "expected change blank" = !planted[[paste0("pexp_", fuel)]] %in% names(EXPECTATION_CATEGORY)
  )
  for (kind_name in names(kinds)) {
    hand_counts <- bind_rows(hand_counts, tibble(
      fuel = fuel, kind = kind_name, chosen = sum(kinds[[kind_name]] & is_left_out),
      arm = sum(kinds[[kind_name]])
    ))
  }
}
compared <- hand_counts %>%
  left_join(thin$counts, by = c("fuel", "kind"), suffix = c("", "_saved"),
            relationship = "one-to-one")
outcomes <- c(outcomes, check(
  paste0("the counts of the prices of ", row_fuel, " and ", column_fuel, ": of the three ",
         "left out each above 0, and as counted by hand (", nrow(hand_counts), ")"),
  nrow(thin$counts) == 8 && nrow(compared) == 8 && all(compared$chosen > 0) &&
    all(compared$chosen == compared$chosen_saved) && all(compared$arm == compared$arm_saved) &&
    isTRUE(all.equal(compared$arm_share, compared$arm / nrow(planted)))
))

# A second call loads the check; an excluded expert is never left out; an
# element of no recommendation counts its other option's fuel only
# capture.output(type = "message"): the messages of a call, as text
second_messages <- capture.output(
  second <- thin_element_check(main_model, thin_results, main$jackknife, thin_element,
                               planted, price_rule, share = 0.5, max_experts = 3,
                               n_workers = 2),
  type = "message"
)
outcomes <- c(outcomes, check(
  "a second call with the same inputs loads the saved check",
  any(grepl("loaded, nothing changed", second_messages, fixed = TRUE)) &&
    identical(second, thin)
))
without_first <- thin_element_check(main_model, thin_results, main$jackknife, thin_element,
                                    planted, price_rule, exclude = top_experts[1],
                                    share = 0.5, max_experts = 1, n_workers = 2)
outcomes <- c(outcomes, check(
  "with the first expert excluded, the second is left out",
  without_first$n_chosen == 1 &&
    isTRUE(all.equal(without_first$checks$share_of_variance, expected_shares[2]))
))
none_element <- element_options %>%
  filter(row_option == NONE_OPTION, column_option %in% names(FUEL_OF_OPTION))
stopifnot(nrow(none_element) >= 1)
with_none <- thin_element_check(main_model, thin_results, main$jackknife,
                                none_element$parameter[1], planted, price_rule,
                                share = 0.5, max_experts = 1, n_workers = 2)
outcomes <- c(outcomes, check(
  paste0("an element of no recommendation and ", none_element$column_option[1],
         ": the prices of its fuel only"),
  identical(with_none$fuels, FUEL_OF_OPTION[[none_element$column_option[1]]]) &&
    nrow(with_none$counts) == 4 && all(with_none$counts$fuel == with_none$fuels)
))

# A maximum that did not converge is no maximum: the summaries with the maxima
# keep that expert's step, as jackknife_with_maxima() does, and the expert's
# row still shows the true move (r-reviewer, 2026-12-07). The synthetic data
# never reach it, so a copy of maximum_without_expert() marks the maximum
# without the first expert as not converged. local() keeps the original
# inside the copy, so that the R sessions, which take maximum_without_expert
# from the global environment (clusterExport()), find it; in a folder of its
# own.
original_maximum_without_expert <- maximum_without_expert
maximum_without_expert <- local({
  original <- original_maximum_without_expert
  forced_expert <- as.integer(top[1])
  function(g, start, prepared, R) {
    maximum <- original(g, start, prepared, R)
    if (identical(as.integer(g), forced_expert)) {
      maximum$converged <- FALSE
    }
    maximum
  }
})
forced_dir <- file.path(SECURE_DIR, "test_model_measures", "thin_not_converged")
unlink(forced_dir, recursive = TRUE)
dir.create(forced_dir, recursive = TRUE, showWarnings = FALSE)
invisible(file.copy(file.path(MODELS_DIR, "nofw", "main", "jackknife_moves.rds"), forced_dir))
forced_results <- thin_results
forced_results$folder <- forced_dir
forced <- thin_element_check(main_model, forced_results, main$jackknife, thin_element,
                             planted, price_rule, share = 0.5, max_experts = 3,
                             n_workers = 2)
maximum_without_expert <- original_maximum_without_expert
# The moves with the maxima: the true moves of the second and third experts,
# the step of the first
forced_element <- unname(element_moves)
forced_element[top[2:3]] <- forced$checks$element_maximum[2:3] * se_element
forced_variance <- variance_moves
forced_variance[top[2:3]] <- forced$checks$variance_maximum[2:3] * se_variance
forced_saved <- readRDS(file.path(forced_dir, forced$moves_file))
outcomes <- c(outcomes, check(
  paste0("a maximum that did not converge (forced on the first expert) keeps the step in ",
         "the summaries with the maxima, and the expert's row shows the true move"),
  identical(forced$checks$converged, c(FALSE, TRUE, TRUE)) &&
    identical(forced_saved$converged, c(FALSE, TRUE, TRUE)) &&
    isTRUE(all.equal(forced$checks$element_maximum, thin$checks$element_maximum)) &&
    isTRUE(all.equal(forced$se_element[["maxima"]],
                     sqrt((G - 1) / G * sum(forced_element^2)))) &&
    isTRUE(all.equal(forced$se_variance[["maxima"]],
                     sqrt((G - 1) / G * sum(forced_variance^2)))) &&
    isTRUE(all.equal(forced$carried_maxima,
                     sum(forced_element[top]^2) / sum(forced_element^2))) &&
    isTRUE(all.equal(forced$effective_element[["maxima"]], effective(forced_element))) &&
    isTRUE(all.equal(forced$together$element_sum_maxima,
                     sum(forced_element[top]) / se_element)) &&
    !isTRUE(all.equal(forced$se_element[["maxima"]], thin$se_element[["maxima"]]))
))

# A maximum on the mirrored L (Max, 2026-12-08, Q7 (a)): turning the sign of a
# whole column of L leaves the likelihood about the same, so a maximum without
# an expert may land on the mirror, which the synthetic data do not reach. A
# copy of maximum_without_expert() turns the last column of L (the last
# diagonal element alone) of the maxima without the first and the third
# expert, and the first column, with every option's element in it, of the
# maximum without all of them. The check must turn them back and count them;
# its moves must be the true moves of the forced check above (whose maxima are
# those without the plant), its summaries those of the check without the
# plant, and the jackknife with its maxima the one from the true moves by
# hand. In a folder of its own, as above.
stopifnot(all(thin$checks$columns_turned == 0), thin$together$columns_turned == 0)
last_column <- prepared$cholesky_names[prepared$cholesky_j == max(prepared$cholesky_j)]
first_column <- prepared$cholesky_names[prepared$cholesky_j == 1]
maximum_without_expert <- local({
  original <- original_maximum_without_expert
  mirrored_experts <- as.integer(top[c(1, 3)])
  last_names <- last_column
  first_names <- first_column
  function(g, start, prepared, R) {
    maximum <- original(g, start, prepared, R)
    if (length(g) == 1 && as.integer(g) %in% mirrored_experts) {
      maximum$theta[last_names] <- -maximum$theta[last_names]
    }
    if (length(g) > 1) {
      maximum$theta[first_names] <- -maximum$theta[first_names]
    }
    maximum
  }
})
mirror_dir <- file.path(SECURE_DIR, "test_model_measures", "thin_mirrored")
unlink(mirror_dir, recursive = TRUE)
dir.create(mirror_dir, recursive = TRUE, showWarnings = FALSE)
invisible(file.copy(file.path(MODELS_DIR, "nofw", "main", "jackknife_moves.rds"), mirror_dir))
mirror_results <- thin_results
mirror_results$folder <- mirror_dir
mirrored <- thin_element_check(main_model, mirror_results, main$jackknife, thin_element,
                               planted, price_rule, share = 0.5, max_experts = 3,
                               n_workers = 2)
maximum_without_expert <- original_maximum_without_expert
mirrored_saved <- readRDS(file.path(mirror_dir, mirrored$moves_file))
mirrored_jackknife <- jackknife_with_maxima(mirror_results, main$jackknife,
                                            list(thin = mirrored))
# The jackknife by hand: the steps, the three experts' true moves without the
# plant in their place
mirror_by_hand <- moves_main$moves_steps
mirror_by_hand[top, ] <- forced_saved$true_moves
outcomes <- c(outcomes, check(
  paste0("maxima on the mirrored L (planted: the last column of two, the first column of ",
         "the maximum without all) are turned back and counted, and the moves, the ",
         "summaries and the jackknife with the maxima are those without the plant"),
  identical(mirrored$checks$columns_turned, c(1L, 0L, 1L)) &&
    identical(lapply(mirrored_saved$turned, as.integer),
              list(max(prepared$cholesky_j), integer(0), max(prepared$cholesky_j))) &&
    mirrored$together$columns_turned == 1 &&
    identical(as.integer(mirrored_saved$turned_all), 1L) &&
    isTRUE(all.equal(mirrored_saved$true_moves, forced_saved$true_moves,
                     tolerance = 1e-10)) &&
    isTRUE(all.equal(mirrored$checks$element_maximum, thin$checks$element_maximum)) &&
    isTRUE(all.equal(mirrored$checks$variance_maximum, thin$checks$variance_maximum)) &&
    isTRUE(all.equal(mirrored$se_element, thin$se_element)) &&
    isTRUE(all.equal(mirrored$se_variance, thin$se_variance)) &&
    isTRUE(all.equal(mirrored$together$element_move, thin$together$element_move)) &&
    isTRUE(all.equal(mirrored$together$variance_move, thin$together$variance_move)) &&
    mirrored_jackknife$replaced == 3 &&
    isTRUE(all.equal(unname(mirrored_jackknife$se$se_jackknife),
                     unname(sqrt((G - 1) / G * colSums(mirror_by_hand^2)))))
))
rm(main_model, prepared)

# 14. The check of the Newton step and the jackknife with the true maxima ------
# (15.3 (c) and 17.6 (ii) (b), agreed by Max on 2026-12-06)
# (a) thin_coefficient_experts() on arm nofw's Model 2, with a threshold of 40
# experts so that each kind of count is below it: it names the coefficients
# that coefficient_cells() puts below the threshold, and no other; each count
# it takes is below the threshold; the experts of one cell, of one count of
# December and of the mixers of one option, found by hand, are among its
# experts; it stops where the members of a cell are fewer than counted; and it
# names the experts who alone fill a count, planted in a cell and among the
# mixers of an option.
# (b) newton_check() on arm nofw's Model 1, in a folder of its own: two
# planted experts of thin cells, given out of order, the one with the largest
# move among the others, and two drawn at random, with the expert of the
# largest move of all excluded; checked against the same choice by hand, each
# saved true move against the likelihood without the expert (its gradient
# there is near 0), the largest gap and its coefficient by hand, and that a
# second call loads it. (c) jackknife_with_maxima() on these maxima: without
# a check, the steps; with it, the true moves in place of the steps, the
# covariance matrix, standard errors and effective experts from the final
# moves, the changes of the standard errors, a new fingerprint, and both files
# written; a maximum that did not converge keeps its step; an expert from two
# checks, or a moves file of another check, stops it. (d) In the run, each
# jackknife holds as many true maxima as its checks converged.
cat("\nThe experts behind the thin coefficients (15.3 (c)):\n")
sample_nofw <- readRDS(file.path(CLEAN_DATA_DIR, "sample.rds")) %>%
  filter(arm == "nofw")
answers_nofw <- readRDS(file.path(CLEAN_DATA_DIR, "answers.rds")) %>%
  filter(arm == "nofw")
experts_nofw <- sample_nofw %>%
  select(resp_uid, all_of(characteristic_sources("nofw")))
# The decisions as 06_estimate_models.R codes them
choice_long_nofw <- answers_nofw %>%
  select(resp_uid, vig_num, option, starts_with("att_")) %>%
  left_join(experts_nofw, by = "resp_uid", relationship = "many-to-one") %>%
  arrange(resp_uid, vig_num) %>%
  mutate(chid = row_number()) %>%
  code_attributes() %>%
  code_characteristics(reference_values, "nofw") %>%
  expand_options("nofw") %>%
  mutate(chosen = option == as.character(alternative)) %>%
  arrange(chid, alternative)
coded_nofw <- code_characteristics(experts_nofw, reference_values, "nofw")

# The members of each cell below the threshold, by hand: the experts with the
# value who ever chose the option; for a 0/1 term with one coefficient, those
# with the term at 1 who ever chose an option where it is 1 ("its options") or
# 0 ("the other options"), in the decisions where it differs between options
# 40, or above the fewest mixers of an option, so that every kind of count is
# below it
mixers_nofw <- option_mixers(answers_nofw)
threshold <- max(40, min(mixers_nofw$mixers) + 1)
thin_cells_nofw <- cells %>%
  filter(experts_choosing < threshold)
members_by_hand <- list()
for (r in seq_len(nrow(thin_cells_nofw))) {
  characteristic <- thin_cells_nofw$characteristic[r]
  option_name <- thin_cells_nofw$option[r]
  if (characteristic %in% names(DISCRETE_CHARACTERISTICS)) {
    values <- as.character(coded_nofw[[DISCRETE_CHARACTERISTICS[[characteristic]]]])
    with_value <- coded_nofw$resp_uid[values %in% thin_cells_nofw$value[r]]
    who <- unique(answers_nofw$resp_uid[answers_nofw$option == option_name &
                                          answers_nofw$resp_uid %in% with_value])
  } else {
    # all_of(): the column named in `characteristic`. Without the rows of an
    # option whose fuel's expected change the expert left blank: there the term
    # holds the arm's share since 2026-12-24 and is on neither side
    # (count_cells() in 06_estimate_models.R). The fuel of each row's option,
    # and whether its expected change is a blank, from the answers
    fuel_of_row <- unname(FUEL_OF_OPTION[as.character(choice_long_nofw$alternative)])
    is_blank_row <- rep(FALSE, nrow(choice_long_nofw))
    for (fuel in ARM_FUELS[["nofw"]]) {
      is_blank_row <- is_blank_row |
        (fuel_of_row %in% fuel & is.na(choice_long_nofw[[paste0("pexp_", fuel)]]))
    }
    differs <- choice_long_nofw %>%
      select(chid, resp_uid, chosen, value = all_of(characteristic)) %>%
      filter(!is_blank_row) %>%
      group_by(chid) %>%
      filter(n_distinct(value) > 1) %>%
      ungroup()
    side <- if_else(option_name == "its options", 1, 0)
    who <- unique(differs$resp_uid[differs$chosen & differs$value == side])
  }
  members_by_hand[[paste(characteristic, thin_cells_nofw$value[r], option_name,
                         sep = "|")]] <- as.character(who)
}
stopifnot(length(members_by_hand) > 0)
thin_main <- thin_coefficient_experts(main$results, cells, members_by_hand,
                                      choice_long_nofw, answers_nofw, min_n = threshold)
support_main <- coefficient_cells(main$results, cells, mixers_nofw)
kinds_found <- c(cell = any(startsWith(thin_main$counts$count, "the cell")),
                 december = any(!startsWith(thin_main$counts$count, "the cell") &
                                  !startsWith(thin_main$counts$count, "the mixers")),
                 mixers = any(startsWith(thin_main$counts$count, "the mixers")))
outcomes <- c(outcomes, check(
  paste0("below ", threshold, " experts: the coefficients of coefficient_cells(), each ",
         "count below it, and every kind of count (", n_distinct(thin_main$counts$parameter),
         " coefficients, ", length(thin_main$experts), " experts)"),
  setequal(unique(thin_main$counts$parameter),
           support_main$parameter[support_main$fewest < threshold]) &&
    all(thin_main$counts$experts < threshold) && all(kinds_found) &&
    !anyDuplicated(thin_main$experts)
))
# One of each kind by hand: the members of the thinnest cell; December's count
# of one coefficient; the mixers of one option
thinnest_cell <- names(members_by_hand)[which.min(lengths(members_by_hand))]
# term_support holds the column and the technology of each coefficient
december_row <- main$results$term_support %>%
  filter(column != "(Intercept)",
         pmin(experts_with_term, experts_choosing) < threshold) %>%
  head(1)
stopifnot(nrow(december_row) == 1)
has_term <- choice_long_nofw[[december_row$column]] != 0 &
  !is.na(choice_long_nofw[[december_row$column]])
if (!is.na(december_row$technology)) {
  has_term <- has_term & as.character(choice_long_nofw$alternative) == december_row$technology
}
december_experts <- unique(as.character(choice_long_nofw$resp_uid[has_term &
                                                                     choice_long_nofw$chosen]))
if (december_row$experts_with_term < threshold) {
  december_experts <- unique(as.character(choice_long_nofw$resp_uid[has_term]))
}
mixer_option <- mixers_nofw$option[mixers_nofw$mixers < threshold][1]
mixer_experts <- answers_nofw %>%
  group_by(resp_uid) %>%
  summarise(chosen = sum(option == mixer_option), answered = n()) %>%
  filter(chosen > 0, chosen < answered)
outcomes <- c(outcomes, check(
  paste0("among its experts, by hand: the cell ", thinnest_cell, ", December's count of ",
         december_row$parameter, ", the mixers of ", mixer_option),
  !is.na(mixer_option) &&
    all(members_by_hand[[thinnest_cell]] %in% thin_main$experts) &&
    all(december_experts %in% thin_main$experts) &&
    all(as.character(mixer_experts$resp_uid) %in% thin_main$experts)
))
members_short <- members_by_hand
members_short[[thinnest_cell]] <- members_short[[thinnest_cell]][-1]
short_stops <- tryCatch({
  thin_coefficient_experts(main$results, cells, members_short, choice_long_nofw,
                           answers_nofw, min_n = threshold)
  FALSE
}, error = function(e) grepl("are not as many as counted", conditionMessage(e)))
outcomes <- c(outcomes, check(
  "and it stops where the members of a cell are fewer than counted",
  short_stops
))
# The experts who alone fill a count, whom 06 never leaves out (14.4;
# r-reviewer, 2026-12-06): in the run, as many as the counts of 1 at most, and
# none without such a count; planted, the one member left of the thinnest cell,
# and the one mixer left of an option whose other mixers are made to choose the
# heat pump in every answer
alone_in_run <- length(thin_main$alone) <= sum(thin_main$counts$experts == 1) &&
  (length(thin_main$alone) == 0) == (sum(thin_main$counts$experts == 1) == 0) &&
  all(thin_main$alone %in% thin_main$experts)
cells_alone <- cells
cell_parts <- str_split(thinnest_cell, fixed("|"))[[1]]
cell_row <- which(cells_alone$characteristic == cell_parts[1] &
                    cells_alone$value == cell_parts[2] & cells_alone$option == cell_parts[3])
stopifnot(length(cell_row) == 1, length(members_by_hand[[thinnest_cell]]) >= 2)
cells_alone$experts_choosing[cell_row] <- 1
members_alone <- members_by_hand
members_alone[[thinnest_cell]] <- members_by_hand[[thinnest_cell]][1]
stopifnot(nrow(mixer_experts) >= 2)
mixer_left <- as.character(mixer_experts$resp_uid[1])
answers_alone <- answers_nofw %>%
  mutate(option = as.character(option),
         option = if_else(resp_uid %in% mixer_experts$resp_uid[-1] & option == mixer_option,
                          REFERENCE_OPTION, option))
thin_alone <- thin_coefficient_experts(main$results, cells_alone, members_alone,
                                       choice_long_nofw, answers_alone, min_n = threshold)
outcomes <- c(outcomes, check(
  paste0("the experts alone in a count: in the run as many as its counts of 1 (",
         length(thin_main$alone), "); planted, the one left in the cell and of the mixers"),
  alone_in_run &&
    members_by_hand[[thinnest_cell]][1] %in% thin_alone$alone &&
    mixer_left %in% thin_alone$alone &&
    any(thin_alone$counts$count == paste("the mixers of", mixer_option) &
          thin_alone$counts$experts == 1)
))

cat("\nThe check of the Newton step (15.3 (c)):\n")
house_model <- readRDS(file.path(MODELS_DIR, "nofw", "house", "model.rds"))
newton_dir <- file.path(SECURE_DIR, "test_model_measures", "newton")
unlink(newton_dir, recursive = TRUE)
dir.create(newton_dir, recursive = TRUE, showWarnings = FALSE)
invisible(file.copy(file.path(MODELS_DIR, "nofw", "house", "jackknife_moves.rds"),
                    newton_dir))
newton_results <- house$results
newton_results$folder <- newton_dir
steps_house <- moves_house$moves_steps
se_steps_house <- house$jackknife$se$se_steps
theta_house <- house$results$coefficients

# The choice by hand: the planted experts of thin cells in the order of the
# experts, then the largest move among the others, then two at random; the
# expert with the largest move of all excluded
largest_move <- apply(abs(sweep(steps_house, 2, se_steps_house, "/")), 1, max)
excluded <- moves_house$experts[which.max(largest_move)]
planted_thin <- moves_house$experts[c(7, 3)]
stopifnot(!excluded %in% planted_thin)
candidates <- which(moves_house$experts != excluded)
chosen_thin <- candidates[moves_house$experts[candidates] %in% planted_thin]
others <- setdiff(candidates, chosen_thin)
chosen_largest <- others[which.max(largest_move[others])]
others <- setdiff(others, chosen_largest)
set.seed(JACKKNIFE_SEED)
chosen_random <- others[sample.int(length(others), 2)]
chosen_by_hand <- c(chosen_thin, chosen_largest, chosen_random)

newton <- newton_check(house_model, newton_results, house$jackknife, exclude = excluded,
                       thin_experts = planted_thin, n_largest = 1, n_random = 2,
                       n_workers = 2)
newton_moves <- readRDS(file.path(newton_dir, newton$moves_file))
outcomes <- c(outcomes, check(
  paste0("the experts: two of the thin cells in the order of the experts, the largest ",
         "move, two at random; the excluded expert never"),
  identical(newton_moves$experts, moves_house$experts[chosen_by_hand]) &&
    identical(newton$checks$kind, c("thin cell", "thin cell", "largest move",
                                    "drawn at random", "drawn at random")) &&
    !excluded %in% newton_moves$experts && newton$n_experts == length(moves_house$experts)
))
# Each true move against the likelihood without the expert: at theta_hat +
# centre + the move, the gradient without the expert is near 0, in the metric
# of the Hessian. A move whose column of L was turned back to the estimate's
# signs (Q7 (a); on the synthetic data one of these maxima lands on the
# mirrored L) is a maximum only with that column turned again, as the draws
# are not quite symmetric
prepared_house <- prepare_likelihood(house_model)
centre_house <- drop(house$results$inverse_hessian %*%
                       colSums(simulated_likelihood(theta_house, prepared_house)$scores))
gradient_by_hand <- c()
for (position in seq_along(chosen_by_hand)) {
  g <- chosen_by_hand[position]
  at_point <- theta_house + centre_house + newton_moves$true_moves[position, ]
  for (j in newton_moves$turned[[position]]) {
    column <- prepared_house$cholesky_names[prepared_house$cholesky_j == j]
    at_point[column] <- -at_point[column]
  }
  at_maximum <- simulated_likelihood(at_point, prepared_house)
  gradient <- colSums(at_maximum$scores) - at_maximum$scores[g, ]
  gradient_by_hand[position] <- drop(t(gradient) %*% house$results$inverse_hessian %*% gradient)
}
gaps <- abs(newton_moves$true_moves - steps_house[chosen_by_hand, , drop = FALSE]) /
  matrix(se_steps_house, length(chosen_by_hand), length(se_steps_house), byrow = TRUE)
outcomes <- c(outcomes, check(
  paste0("each saved true move is a maximum without its expert (largest scaled gradient ",
         signif(max(gradient_by_hand), 2), "), and the largest gap and its coefficient ",
         "by hand"),
  all(newton$checks$converged) && all(gradient_by_hand < 1e-5) &&
    isTRUE(all.equal(newton$checks$largest_difference, apply(gaps, 1, max))) &&
    identical(newton$checks$largest_parameter,
              colnames(steps_house)[apply(gaps, 1, which.max)]) &&
    all(newton$checks$log_likelihood_gain >= 0) && !is.null(newton$code_state)
))
second_newton_messages <- capture.output(
  second_newton <- newton_check(house_model, newton_results, house$jackknife,
                                exclude = excluded, thin_experts = planted_thin,
                                n_largest = 1, n_random = 2, n_workers = 2),
  type = "message"
)
outcomes <- c(outcomes, check(
  "a second call with the same inputs loads the saved check",
  any(grepl("loaded, nothing changed", second_newton_messages, fixed = TRUE)) &&
    identical(second_newton, newton)
))

cat("\nThe jackknife with the true maxima (17.6 (ii) (b)):\n")
G_house <- length(moves_house$experts)
with_steps <- jackknife_with_maxima(newton_results, house$jackknife, list())
outcomes <- c(outcomes, check(
  "without a check: the steps, nothing replaced, no change",
  with_steps$replaced == 0 && is.null(with_steps$change) &&
    isTRUE(all.equal(with_steps$vcov, with_steps$vcov_steps)) &&
    isTRUE(all.equal(with_steps$se$se_jackknife, with_steps$se$se_steps))
))
with_maxima <- jackknife_with_maxima(newton_results, house$jackknife, list(newton = newton))
final_by_hand <- steps_house
final_by_hand[chosen_by_hand, ] <- newton_moves$true_moves
V_by_hand <- (G_house - 1) / G_house * crossprod(final_by_hand)
se_by_hand <- sqrt(diag(V_by_hand))
is_L_house <- names(theta_house) %in% l_elements(house$results)
ratio_by_hand <- se_by_hand / se_steps_house
saved_jackknife <- readRDS(file.path(newton_dir, "jackknife.rds"))
saved_final <- readRDS(file.path(newton_dir, "jackknife_moves.rds"))
outcomes <- c(outcomes, check(
  paste0("with the check: the true moves in place of the steps, the matrix, the standard ",
         "errors and the effective experts by hand, the steps kept"),
  with_maxima$replaced == length(chosen_by_hand) && with_maxima$not_converged == 0 &&
    max(abs(with_maxima$vcov - V_by_hand)) < 1e-12 &&
    isTRUE(all.equal(with_maxima$se$se_jackknife, unname(se_by_hand))) &&
    isTRUE(all.equal(with_maxima$se$se_steps, se_steps_house)) &&
    isTRUE(all.equal(with_maxima$se$effective_experts,
                     unname(colSums(final_by_hand^2)^2 / colSums(final_by_hand^4)))) &&
    isTRUE(all.equal(with_maxima$vcov_steps, house$jackknife$vcov_steps))
))
outcomes <- c(outcomes, check(
  paste0("the changes of the standard errors: per coefficient, the largest without L, of ",
         "L and of the tastes, and the verdict the larger of the first and the last"),
  isTRUE(all.equal(unname(with_maxima$change$se_ratio), unname(ratio_by_hand))) &&
    identical(unname(with_maxima$change$is_L), is_L_house) &&
    isTRUE(all.equal(with_maxima$change$largest_change_coefficients,
                     max(abs(ratio_by_hand[!is_L_house] - 1)))) &&
    isTRUE(all.equal(with_maxima$change$largest_change_L,
                     max(abs(ratio_by_hand[is_L_house] - 1)))) &&
    isTRUE(all.equal(with_maxima$change$taste_se_ratio,
                     taste_se_ratio(house$results, house$jackknife$vcov_steps, V_by_hand))) &&
    isTRUE(all.equal(with_maxima$change$largest_se_change,
                     max(with_maxima$change$largest_change_coefficients,
                         with_maxima$change$largest_change_tastes)))
))
outcomes <- c(outcomes, check(
  "its fingerprint differs from that of the steps alone, and both files hold what it returns",
  !identical(with_maxima$maxima_fingerprint, with_steps$maxima_fingerprint) &&
    identical(saved_jackknife, with_maxima) &&
    max(abs(saved_final$moves - final_by_hand)) < 1e-12 &&
    identical(saved_final$moves_steps, steps_house) &&
    identical(saved_final$maxima_fingerprint, with_maxima$maxima_fingerprint)
))
# A maximum that did not converge keeps its step: the moves file with the
# first maximum marked so, under another name
planted_moves <- newton_moves
planted_moves$converged[1] <- FALSE
saveRDS(planted_moves, file.path(newton_dir, "planted_moves.rds"))
planted_check <- list(moves_file = "planted_moves.rds", fingerprint = newton$fingerprint)
with_one_kept <- jackknife_with_maxima(newton_results, house$jackknife,
                                       list(newton = planted_check))
kept_by_hand <- final_by_hand
kept_by_hand[chosen_by_hand[1], ] <- steps_house[chosen_by_hand[1], ]
kept_moves <- readRDS(file.path(newton_dir, "jackknife_moves.rds"))$moves
outcomes <- c(outcomes, check(
  "a maximum that did not converge keeps its step, and is counted",
  with_one_kept$replaced == length(chosen_by_hand) - 1 && with_one_kept$not_converged == 1 &&
    max(abs(kept_moves - kept_by_hand)) < 1e-12
))
twice_stops <- tryCatch({
  jackknife_with_maxima(newton_results, house$jackknife, list(a = newton, b = newton))
  FALSE
}, error = function(e) grepl("comes from two checks", conditionMessage(e)))
other_stops <- tryCatch({
  jackknife_with_maxima(newton_results, house$jackknife,
                        list(newton = list(moves_file = newton$moves_file,
                                           fingerprint = "another check")))
  FALSE
}, error = function(e) grepl("is not of the check", conditionMessage(e)))
outcomes <- c(outcomes, check(
  "an expert from two checks stops it, and so does a moves file of another check",
  twice_stops && other_stops
))

# A maximum on the mirrored L (Max, 2026-12-08, Q7 (a)), as in section 13. On
# the synthetic data one of these maxima lands on the mirrored L by itself,
# which the check turns back and counts; it must stay so. A copy of
# maximum_without_expert() turns the last column of L of the first maximum
# that did not land there, and the first column of the second. The check must
# turn them back and count them, and its moves, its gaps and the jackknife with
# its maxima must be those without the plant. In a folder of its own.
natural_turns <- newton$checks$columns_turned
cat("Maxima of the check that land on the mirrored L by themselves:",
    sum(natural_turns > 0), "of", length(natural_turns), "\n")
planted_positions <- which(natural_turns == 0)[1:2]
stopifnot(!anyNA(planted_positions))
house_last <- prepared_house$cholesky_names[prepared_house$cholesky_j ==
                                              max(prepared_house$cholesky_j)]
house_first <- prepared_house$cholesky_names[prepared_house$cholesky_j == 1]
maximum_without_expert <- local({
  original <- original_maximum_without_expert
  last_expert <- as.integer(chosen_by_hand[planted_positions[1]])
  first_expert <- as.integer(chosen_by_hand[planted_positions[2]])
  last_names <- house_last
  first_names <- house_first
  function(g, start, prepared, R) {
    maximum <- original(g, start, prepared, R)
    if (identical(as.integer(g), last_expert)) {
      maximum$theta[last_names] <- -maximum$theta[last_names]
    }
    if (identical(as.integer(g), first_expert)) {
      maximum$theta[first_names] <- -maximum$theta[first_names]
    }
    maximum
  }
})
newton_mirror_dir <- file.path(SECURE_DIR, "test_model_measures", "newton_mirrored")
unlink(newton_mirror_dir, recursive = TRUE)
dir.create(newton_mirror_dir, recursive = TRUE, showWarnings = FALSE)
invisible(file.copy(file.path(MODELS_DIR, "nofw", "house", "jackknife_moves.rds"),
                    newton_mirror_dir))
newton_mirror_results <- house$results
newton_mirror_results$folder <- newton_mirror_dir
newton_mirrored <- newton_check(house_model, newton_mirror_results, house$jackknife,
                                exclude = excluded, thin_experts = planted_thin,
                                n_largest = 1, n_random = 2, n_workers = 2)
maximum_without_expert <- original_maximum_without_expert
newton_mirrored_moves <- readRDS(file.path(newton_mirror_dir, newton_mirrored$moves_file))
newton_mirrored_jackknife <- jackknife_with_maxima(newton_mirror_results, house$jackknife,
                                                   list(newton = newton_mirrored))
expected_turns <- natural_turns
expected_turns[planted_positions] <- 1L
expected_turned <- newton_moves$turned
expected_turned[[planted_positions[1]]] <- max(prepared_house$cholesky_j)
expected_turned[[planted_positions[2]]] <- 1L
outcomes <- c(outcomes, check(
  paste0("maxima on the mirrored L (planted: the last column of one, the first column ",
         "of another; one there by itself) are turned back and counted, and the moves, ",
         "the gaps and the jackknife with the maxima are those without the plant"),
  identical(newton_mirrored$checks$columns_turned, expected_turns) &&
    identical(lapply(newton_mirrored_moves$turned, as.integer),
              lapply(expected_turned, as.integer)) &&
    isTRUE(all.equal(newton_mirrored_moves$true_moves, newton_moves$true_moves,
                     tolerance = 1e-10)) &&
    isTRUE(all.equal(newton_mirrored$checks$largest_difference,
                     newton$checks$largest_difference)) &&
    identical(newton_mirrored$checks$largest_parameter, newton$checks$largest_parameter) &&
    max(abs(newton_mirrored_jackknife$vcov - V_by_hand)) < 1e-12
))
rm(house_model, prepared_house)

# (d) The run: each jackknife holds as many true maxima as its checks
# converged, and the copy of 07 to 09 knows it (load_fit())
run_counts <- tibble()
for (arm_code in ARMS) {
  for (fit_name in c("house", "main", "main_band")) {
    fit_dir <- file.path(MODELS_DIR, arm_code, fit_name)
    converged <- 0
    for (check_file in c("newton_check_moves.rds", "thin_check_moves.rds")) {
      if (file.exists(file.path(fit_dir, check_file))) {
        converged <- converged + sum(readRDS(file.path(fit_dir, check_file))$converged)
      }
    }
    run_jackknife <- readRDS(file.path(fit_dir, "jackknife.rds"))
    run_counts <- bind_rows(run_counts, tibble(arm = arm_code, fit = fit_name,
                                               converged = converged,
                                               replaced = run_jackknife$replaced))
  }
}
outcomes <- c(outcomes, check(
  paste0("in the run, every jackknife holds the converged maxima of its checks (",
         paste0(run_counts$arm, " ", run_counts$fit, " ", run_counts$replaced,
                collapse = ", "), ")"),
  all(run_counts$converged == run_counts$replaced) &&
    run_counts$replaced[run_counts$arm == "nofw" & run_counts$fit == "house"] > 0 &&
    run_counts$replaced[run_counts$arm == "fw" & run_counts$fit == "main"] > 0
))
# The note of 09 on the taste that few experts carry (17.6 (iii)) quotes the
# check whose maxima the jackknife holds, and stops on a jackknife of other
# steps or of another check (r-reviewer, 2026-12-06)
thin_jackknife <- readRDS(file.path(MODELS_DIR, THIN_CHECK$arm, THIN_CHECK$fit,
                                    "jackknife.rds"))
other_steps <- thin_jackknife
other_steps$fingerprint <- "the steps of another run"
other_check <- thin_jackknife
other_check$check_fingerprints <- "another check"
stops_on <- function(jackknife) {
  tryCatch({
    thin_taste_sentence(jackknife)
    FALSE
  }, error = function(e) grepl("is not the check whose maxima", conditionMessage(e)))
}
outcomes <- c(outcomes, check(
  "the note of 09 quotes the check in the jackknife, and stops on other steps or another check",
  is.character(thin_taste_sentence(thin_jackknife)) && stops_on(other_steps) &&
    stops_on(other_check)
))
# Since 2026-12-07 (20.3.1 (c)) the note says how far the variance and the
# element move without the experts the check left out, from the maximum
# without all of them, in the jackknife standard errors with the maxima, which
# the tables use (the check saves them in those with the steps); where that
# maximum did not converge, it says so; and it names one expert as one. The
# last two are branches the synthetic data do not reach, forced on copies.
thin_saved <- readRDS(file.path(MODELS_DIR, THIN_CHECK$arm, THIN_CHECK$fit,
                                "thin_check.rds"))
note_now <- thin_taste_sentence(thin_jackknife)
variance_move_maxima <- thin_saved$together$variance_move *
  thin_saved$se_variance[["steps"]] / thin_saved$se_variance[["maxima"]]
element_move_maxima <- thin_saved$together$element_move *
  thin_saved$se_element[["steps"]] / thin_saved$se_element[["maxima"]]
# The verbs, written out here: "falls" below 0, "rises" above, "moves" where
# the move prints as 0.00; the element's verb only where it differs (21.4 (d))
verb_of <- function(move) {
  if (round(move, 2) < 0) {
    return("falls")
  }
  if (round(move, 2) > 0) {
    return("rises")
  }
  "moves"
}
element_verb <- ""
if (verb_of(element_move_maxima) != verb_of(variance_move_maxima)) {
  element_verb <- paste0(verb_of(element_move_maxima), " ")
}
expected_moves <- paste0("the variance ", verb_of(variance_move_maxima), " by ",
                         fmt_num(abs(variance_move_maxima), 2), " and the element ",
                         element_verb, "by ", fmt_num(abs(element_move_maxima), 2),
                         " of their jackknife standard errors.")
expected_share <- paste0(formatC(100 * thin_saved$carried_maxima, format = "f", digits = 0),
                         "% of the element's jackknife variance")
not_converged <- thin_saved
not_converged$together$converged <- FALSE
not_converged$checks$converged <- FALSE
not_converged_file <- file.path(tempdir(), "thin_check_not_converged.rds")
saveRDS(not_converged, not_converged_file)
note_not_converged <- thin_taste_sentence(thin_jackknife, thin_file = not_converged_file)
one_expert <- thin_saved
one_expert$n_chosen <- 1
one_expert_file <- file.path(tempdir(), "thin_check_one_expert.rds")
saveRDS(one_expert, one_expert_file)
note_one_expert <- thin_taste_sentence(thin_jackknife, thin_file = one_expert_file)
cat("   The note: ", note_now, "\n", sep = "")
outcomes <- c(outcomes, check(
  paste0("the note of 09 gives the moves without the experts left out in the standard ",
         "errors with the maxima (", expected_moves, "), their share of the element's ",
         "variance, and no claim on the intervals; a maximum that did not converge is ",
         "named, without moves; one expert is named as one"),
  grepl(expected_moves, note_now, fixed = TRUE) &&
    grepl(expected_share, note_now, fixed = TRUE) &&
    !grepl("level says", note_now, fixed = TRUE) &&
    grepl("did not converge", note_not_converged, fixed = TRUE) &&
    !grepl("(moves|falls|rises) by", note_not_converged) &&
    grepl("Without the one expert who carries ", note_one_expert, fixed = TRUE) &&
    !grepl("experts who carry", note_one_expert, fixed = TRUE)
))
# The direction of each move (Max, 2026-12-07, 21.4 (d)), on copies with each
# combination of signs, as the run has one; with the standard errors of the
# steps set to those of the maxima, a move prints as planted. A move that
# prints as 0.00 "moves".
direction_cases <- tibble(
  variance = c(-0.8, 0.8, -0.8, 0.8, 0.004, 0.004),
  element = c(0.6, 0.6, -0.6, -0.6, -0.6, -0.003),
  expected = c("the variance falls by 0.80 and the element rises by 0.60 of",
               "the variance rises by 0.80 and the element by 0.60 of",
               "the variance falls by 0.80 and the element by 0.60 of",
               "the variance rises by 0.80 and the element falls by 0.60 of",
               "the variance moves by 0.00 and the element falls by 0.60 of",
               "the variance moves by 0.00 and the element by 0.00 of")
)
direction_found <- logical(0)
parts_found <- logical(0)
for (k in seq_len(nrow(direction_cases))) {
  signed <- thin_saved
  signed$se_variance[["steps"]] <- signed$se_variance[["maxima"]]
  signed$se_element[["steps"]] <- signed$se_element[["maxima"]]
  signed$together$variance_move <- direction_cases$variance[k]
  signed$together$element_move <- direction_cases$element[k]
  signed_file <- file.path(tempdir(), "thin_check_signed.rds")
  saveRDS(signed, signed_file)
  direction_found[k] <- grepl(paste0(", ", direction_cases$expected[k], " their jackknife"),
                              thin_taste_sentence(thin_jackknife, thin_file = signed_file),
                              fixed = TRUE)
  # The same moves as the paper's numbers (Max, 2026-12-24): signed, as a verb
  # and as a size, each as planted
  signed_parts <- thin_taste_sentence(thin_jackknife, thin_file = signed_file, parts = TRUE)
  parts_found[k] <-
    signed_parts[["ThinVarianceMove"]] == fmt_num(direction_cases$variance[k], 2) &&
    signed_parts[["ThinVarianceVerb"]] == verb_of(direction_cases$variance[k]) &&
    signed_parts[["ThinVarianceMoveSize"]] == fmt_num(abs(direction_cases$variance[k]), 2) &&
    signed_parts[["ThinElementMove"]] == fmt_num(direction_cases$element[k], 2) &&
    signed_parts[["ThinElementVerb"]] == verb_of(direction_cases$element[k]) &&
    signed_parts[["ThinElementMoveSize"]] == fmt_num(abs(direction_cases$element[k]), 2)
}
outcomes <- c(outcomes, check(
  paste0("the note of 09 says in which direction the variance and the element move, ",
         "in each of ", nrow(direction_cases), " combinations of signs (21.4 (d))"),
  all(direction_found)
))
parts_not_converged <- thin_taste_sentence(thin_jackknife, thin_file = not_converged_file,
                                           parts = TRUE)
parts_one_expert <- thin_taste_sentence(thin_jackknife, thin_file = one_expert_file,
                                        parts = TRUE)
outcomes <- c(outcomes, check(
  paste0("the paper's numbers of the note (12's macros) follow the planted moves in each ",
         "of ", nrow(direction_cases), " combinations of signs; a maximum that did not ",
         "converge gives \"--\" for every move; one expert left out is 1"),
  all(parts_found) &&
    all(parts_not_converged[c("ThinVarianceMove", "ThinVarianceVerb", "ThinVarianceMoveSize",
                              "ThinElementMove", "ThinElementVerb",
                              "ThinElementMoveSize")] == "--") &&
    parts_not_converged[["ThinExperts"]] == fmt_int(thin_saved$n_experts) &&
    parts_one_expert[["ThinLeftOut"]] == "1"
))

# 15. The tables of every pair of options --------------------------------------
# The measures hold a pair in the order of the model's options, the tables in
# that of OUTCOME_LABELS; until 2026-12-06 the tables of 08 and 09 looked up the
# first order only, and left blank the pairs held in the other. In the run's
# tables, a pair's cells of an arm are filled exactly where the arm has both
# options: tab_pairs (08, two columns per arm), tab_correlations (08, one, the
# pairs without the heat pump) and tab_explained_pairs (09, three).
cat("\nThe tables of every pair of options:\n")
options_of_arm <- list()
for (arm_code in ARMS) {
  options_of_arm[[arm_code]] <- readRDS(file.path(MODELS_DIR, arm_code, "house",
                                                  "results.rds"))$outcomes
}
table_options <- names(OUTCOME_LABELS)[names(OUTCOME_LABELS) %in% unlist(options_of_arm)]
table_pairs <- outcome_pairs(table_options)
pair_tables <- tribble(
  ~id,                   ~columns_per_arm, ~with_reference,
  "tab_pairs",           2,                TRUE,
  "tab_correlations",    1,                FALSE,
  "tab_explained_pairs", 3,                TRUE
)
pair_rows <- tibble()
for (k in seq_len(nrow(pair_tables))) {
  table_lines <- readLines(file.path(EXHIBITS_DIR, exhibit_path(pair_tables$id[k], "table")),
                           encoding = "UTF-8")
  pairs_of_table <- table_pairs
  if (!pair_tables$with_reference[k]) {
    pairs_of_table <- table_pairs %>%
      filter(technology_2 != REFERENCE_OPTION)
  }
  for (m in seq_len(nrow(pairs_of_table))) {
    option_1 <- pairs_of_table$technology_1[m]
    option_2 <- pairs_of_table$technology_2[m]
    label <- latex_text(paste(OUTCOME_LABELS[[option_1]], "and",
                              str_to_lower(OUTCOME_LABELS[[option_2]])))
    line <- table_lines[startsWith(table_lines, paste0(label, " &"))]
    # The cells after the label, without the row's closing \\
    cells_of_row <- str_trim(str_split(str_remove(line, fixed("\\\\")), "&")[[1]])[-1]
    for (a in seq_along(ARMS)) {
      columns <- (a - 1) * pair_tables$columns_per_arm[k] +
        seq_len(pair_tables$columns_per_arm[k])
      pair_rows <- bind_rows(pair_rows, tibble(
        id = pair_tables$id[k], arm = ARMS[a], pair = label, lines = length(line),
        filled = length(line) == 1 && all(cells_of_row[columns] != ""),
        blank = length(line) == 1 && all(cells_of_row[columns] == ""),
        in_arm = all(c(option_1, option_2) %in% options_of_arm[[ARMS[a]]])
      ))
    }
  }
}
outcomes <- c(outcomes, check(
  paste0("each pair once per table, its cells filled where the arm has both options and ",
         "blank elsewhere (", nrow(pair_rows), " pairs x arms; ",
         sum(pair_rows$in_arm & !pair_rows$filled), " blank where they should be filled)"),
  all(pair_rows$lines == 1) && all(pair_rows$filled == pair_rows$in_arm) &&
    all(pair_rows$blank == !pair_rows$in_arm)
))

# 16. The direct test of the draws (22.3 (iv)) ---------------------------------
# Part 4 of section 14c of the check file simulates the likelihood of each
# expert the check of 15.7 left out again, on N_DRAWS_REDRAW draws of their
# own, and takes how far that changes the expert's move from one Newton step
# with the information of all experts (thin_element_diagnostic()). Here, on
# arm fw's Model 2, the check's fit, the step against full refits, for every
# expert the check left out: the maximum of the log-likelihood of all experts
# on the fit's draws (Q), and with the expert's likelihood on the new draws in
# place of theirs (Q'), each by BFGS from the estimate in the coordinates of
# maximum_without_expert(). The estimate without the expert does not involve
# that likelihood, so with the new draws the move of the element is the move
# with the fit's draws less the change Q' - Q, and that of the variance of the
# taste of its row the variance without the expert less that at the estimate
# plus Q' - Q. Checked: every refit converged; the moves part 4 gives lie
# within 0.05 jackknife standard errors of those of the refits; and the
# refits change some move by more than that, so that no step at all would
# fail. It prints each expert's moves. On the synthetic run of 2026-12-07 the
# largest gap was 0.034 and the largest change 0.12, both of the variance of
# one expert, whose move the step changed by 0.081: one step catches most of a
# change of up to about a tenth of a standard error, not all of it. A second
# step with the same H, not built, came within 0.015 (a scratch run of
# 2026-12-07, not kept). The synthetic experts carry little of the element's
# variance (3.6% at most), so this section does not reach a move of the size
# of an expert who carries most of it.
cat("\nThe direct test of the draws (22.3 (iv)):\n")
redraw_dir <- file.path(MODELS_DIR, THIN_CHECK$arm, THIN_CHECK$fit)
thin_redraw <- readRDS(file.path(redraw_dir, "thin_check.rds"))
answers_redraw <- readRDS(file.path(CLEAN_DATA_DIR, "answers.rds")) %>%
  filter(arm == THIN_CHECK$arm)
redraw <- thin_element_diagnostic(file.path(MODELS_DIR, THIN_CHECK$arm), THIN_CHECK$fit,
                                  thin_redraw, answers_redraw)$redraws
model_redraw <- readRDS(file.path(redraw_dir, "model.rds"))
results_redraw <- readRDS(file.path(redraw_dir, "results.rds"))
moves_redraw <- readRDS(file.path(redraw_dir, "jackknife_moves.rds"))
left_redraw <- readRDS(file.path(redraw_dir, "thin_check_moves.rds"))$experts
prepared_redraw <- prepare_likelihood(model_redraw)
halton_redraw <- eval(model_redraw$call$halton)
rm(model_redraw)
theta_redraw <- results_redraw$coefficients
# The new draws as part 4 takes them: the points of the estimation's Halton
# sequences after those of its last expert (test_check_results.R writes them
# out by hand)
n_fit_draws <- prepared_redraw$n_experts * prepared_redraw$n_draws
z_continued <- mlogit:::make.random.nb(n_fit_draws + N_DRAWS_REDRAW, prepared_redraw$K_r,
                                       halton_redraw)
z_new <- z_continued[n_fit_draws + seq_len(N_DRAWS_REDRAW), , drop = FALSE]
rm(z_continued)

#' The prepared likelihood of the expert in row n alone, on the draws z (draws
#' x random coefficients); the rows of X_long are ordered decision by decision,
#' each with its alternatives
alone_on_draws <- function(n, z) {
  decisions <- which(prepared_redraw$expert_idx == n)
  J <- prepared_redraw$n_alternatives
  copy <- prepared_redraw
  copy$X_long <- prepared_redraw$X_long[as.vector(outer(seq_len(J), (decisions - 1) * J,
                                                        "+")), , drop = FALSE]
  copy$x_chosen <- prepared_redraw$x_chosen[decisions, , drop = FALSE]
  copy$chosen <- prepared_redraw$chosen[decisions]
  copy$expert_idx <- rep(1L, length(decisions))
  copy$experts <- prepared_redraw$experts[n]
  copy$n_decisions <- length(decisions)
  copy$n_experts <- 1L
  copy$n_draws <- nrow(z)
  copy$random_value <- prepared_redraw$random_value[n, , drop = FALSE]
  for (k in seq_len(prepared_redraw$K_r)) {
    copy$Z[[k]] <- matrix(z[, k], nrow = 1)
  }
  copy
}

# R'R the information of all experts, as in maximum_without_expert()
information_root <- chol(solve(results_redraw$inverse_hessian[names(theta_redraw),
                                                              names(theta_redraw)]))
#' The maximum of the log-likelihood of all experts on the fit's draws, or with
#' the likelihood of the expert in row n on the copy `alone` in place of
#' theirs: BFGS from the estimate, theta = estimate + R^{-1} z, converged as in
#' maximum_without_expert()
refit_redraw <- function(n = NULL, alone = NULL) {
  objective <- function(z) {
    theta <- theta_redraw + backsolve(information_root, z)
    full <- simulated_likelihood(theta, prepared_redraw, want_scores = FALSE)
    value <- full$log_likelihood
    if (!is.null(alone)) {
      value <- value - full$log_likelihood_expert[n] +
        simulated_likelihood(theta, alone, want_scores = FALSE)$log_likelihood
    }
    -value
  }
  gradient <- function(z) {
    theta <- theta_redraw + backsolve(information_root, z)
    full <- simulated_likelihood(theta, prepared_redraw)
    value <- colSums(full$scores)
    if (!is.null(alone)) {
      value <- value - full$scores[n, ] + simulated_likelihood(theta, alone)$scores[1, ]
    }
    -forwardsolve(t(information_root), value)
  }
  fit <- optim(rep(0, length(theta_redraw)), objective, gradient, method = "BFGS",
               control = list(maxit = 2000, reltol = 1e-15))
  list(theta = theta_redraw + backsolve(information_root, fit$par),
       converged = fit$convergence == 0 && sum(gradient(fit$par)^2) < 1e-6)
}

# The moves of the element and of the variance of the taste of its row, and
# their jackknife standard errors, as part 4 takes them
element_redraw <- thin_redraw$element
i_row <- prepared_redraw$cholesky_i[prepared_redraw$cholesky_names == element_redraw]
row_elements_redraw <- prepared_redraw$cholesky_names[prepared_redraw$cholesky_i == i_row]
variance_at <- function(theta) {
  sum(theta[row_elements_redraw]^2)
}
G_redraw <- nrow(moves_redraw$moves)
element_moves_all <- moves_redraw$moves[, element_redraw]
variance_moves_all <- rep(NA_real_, G_redraw)
for (g in seq_len(G_redraw)) {
  variance_moves_all[g] <- variance_at(theta_redraw + moves_redraw$moves[g, ]) -
    variance_at(theta_redraw)
}
se_redraw <- c(element = sqrt((G_redraw - 1) / G_redraw * sum(element_moves_all^2)),
               variance = sqrt((G_redraw - 1) / G_redraw * sum(variance_moves_all^2)))

at_fit_draws <- refit_redraw()
converged_all <- at_fit_draws$converged
refit_rows <- tibble()
for (k in seq_along(left_redraw)) {
  n <- match(left_redraw[k], prepared_redraw$experts)
  at_new_draws <- refit_redraw(n, alone_on_draws(n, z_new))
  converged_all <- converged_all && at_new_draws$converged
  change <- at_new_draws$theta - at_fit_draws$theta
  move_k <- moves_redraw$moves[match(left_redraw[k], moves_redraw$experts), ]
  of_k <- redraw %>%
    filter(expert == k)
  refit_rows <- bind_rows(refit_rows, tibble(
    expert = k,
    quantity = c("element", "variance"),
    move_fit = c(of_k$move_fit[of_k$quantity == "element"],
                 of_k$move_fit[of_k$quantity == "variance"]),
    step = c(of_k$move_new[of_k$quantity == "element"],
             of_k$move_new[of_k$quantity == "variance"]),
    refit = c((move_k[[element_redraw]] - change[[element_redraw]]) / se_redraw[["element"]],
              (variance_at(theta_redraw + move_k) - variance_at(theta_redraw + change)) /
                se_redraw[["variance"]])
  ))
}
cat("Each expert's moves in jackknife standard errors: with the fit's draws, by",
    "part 4's step with the new draws, and by the refits with the new draws:
")
print(as.data.frame(refit_rows), digits = 3, row.names = FALSE)
largest_gap <- max(abs(refit_rows$step - refit_rows$refit))
largest_change <- max(abs(refit_rows$refit - refit_rows$move_fit))
outcomes <- c(outcomes, check(
  paste0("part 4's moves with the new draws lie within 0.05 jackknife SE of full refits, ",
         length(left_redraw), " experts (largest gap ", signif(largest_gap, 2),
         ", largest change ", signif(largest_change, 2), ")"),
  converged_all && nrow(refit_rows) == 2 * length(left_redraw) && largest_gap < 0.05 &&
    largest_change > 0.05
))
rm(prepared_redraw, z_new)

# 17. The check of 14.5: the corrections from the sandwich's variance ----------
# spread_measures() and explained_measures() give, at the estimate, the house's
# variance, the noise part of (a), (a) less it and the variance of the
# predicted shift with the correction from the sandwich's variance next to the
# jackknife's (Max, 2026-12-06, decisions of 3 December, 14.5). Checked: the
# jackknife's column is the measure the tables show; the sandwich's column by
# hand; the jackknife's variance passed as the check gives the same column
# twice; and the check changes no measure. 50 draws, as only the estimate is
# checked.
cat("\nThe check of 14.5, the corrections from the sandwich's variance:\n")
results_few <- house$results
results_few$n_draws_kr <- 50
house_few <- jackknife_results(results_few, house$jackknife)
spread_plain <- spread_measures(house_few, houses, "house")
spread_check <- spread_measures(house_few, houses, "house",
                                vcov_check = house$results$vcov)
spread_same <- spread_measures(house_few, houses, "house",
                               vcov_check = house_few$vcov)
sandwich_house <- spread_check$sandwich_check
house_table <- spread_check$measures %>%
  filter(measure == "var_house", technology_2 == REFERENCE_OPTION)
# The noise with each variance by hand, as in section 8: S_houses of the terms
# Model 1 has, tr(S V)
noise_sandwich <- c()
noise_jackknife <- c()
for (technology in technologies) {
  parameters <- paste0(colnames(houses_of_model), ":", technology)
  noise_sandwich[technology] <- sum(diag(S_houses %*%
                                           house$results$vcov[parameters, parameters]))
  noise_jackknife[technology] <- sum(diag(S_houses %*%
                                            house_few$vcov[parameters, parameters]))
}
row_of <- match(technologies, sandwich_house$technology_1)
outcomes <- c(outcomes, check(
  "spread_measures(): no rows of the check without vcov_check",
  nrow(spread_plain$sandwich_check) == 0
))
outcomes <- c(outcomes, check(
  "spread_measures(): the check changes no measure",
  isTRUE(all.equal(spread_plain$measures, spread_check$measures, tolerance = 0))
))
outcomes <- c(outcomes, check(
  "the house's variance with the jackknife's correction is the measure, every option",
  nrow(sandwich_house) == length(technologies) &&
    max(abs(sandwich_house$var_house_jackknife[row_of] -
              house_table$estimate[match(technologies, house_table$technology_1)])) < 1e-10
))
outcomes <- c(outcomes, check(
  "the house's variance with the sandwich's correction, by hand, every option",
  max(abs(sandwich_house$var_house_sandwich[row_of] -
            (sandwich_house$var_house_jackknife[row_of] + noise_jackknife -
               noise_sandwich))) < 1e-10 &&
    max(abs(noise_sandwich - noise_jackknife)) > 0
))
outcomes <- c(outcomes, check(
  "the jackknife's variance as the check gives the same column twice",
  max(abs(spread_same$sandwich_check$var_house_sandwich -
            spread_same$sandwich_check$var_house_jackknife)) < 1e-12
))

main_few <- main$copy
main_few$n_draws_kr <- 50
explained_plain <- explained_measures(house$copy, main_few, moves_house, moves_main,
                                      contrasts, blocks, "house_main")
explained_check <- explained_measures(house$copy, main_few, moves_house, moves_main,
                                      contrasts, blocks, "house_main",
                                      vcov_check = main$results$vcov)
explained_same <- explained_measures(house$copy, main_few, moves_house, moves_main,
                                     contrasts, blocks, "house_main",
                                     vcov_check = main_few$vcov)
sandwich_shift <- explained_check$sandwich_check
# The measures at the estimate, in the order of the check's pairs
measure_of <- function(measure_name) {
  rows <- explained_check$explained %>%
    filter(measure == measure_name)
  rows$estimate[match(paste(sandwich_shift$technology_1, sandwich_shift$technology_2),
                      paste(rows$technology_1, rows$technology_2))]
}
# The noise of each pair with each variance by hand: S the covariance over the
# experts of the difference of the two options' contrasts, tr(S V) of the
# added coefficients
added <- contrasts$added
noise_pair_sandwich <- c()
noise_pair_jackknife <- c()
for (m in seq_len(nrow(sandwich_shift))) {
  contrast <- contrasts$contrasts[[sandwich_shift$technology_1[m]]] -
    contrasts$contrasts[[sandwich_shift$technology_2[m]]]
  S <- cov(contrast) * (nrow(contrast) - 1) / nrow(contrast)
  noise_pair_sandwich[m] <- sum(diag(S %*% main$results$vcov[added, added]))
  noise_pair_jackknife[m] <- sum(diag(S %*% main_few$vcov[added, added]))
}
var_smaller <- measure_of("var_smaller")
outcomes <- c(outcomes, check(
  "explained_measures(): no rows of the check without vcov_check",
  nrow(explained_plain$sandwich_check) == 0
))
outcomes <- c(outcomes, check(
  "explained_measures(): the check changes no measure",
  isTRUE(all.equal(explained_plain$explained, explained_check$explained,
                   tolerance = 0)) &&
    isTRUE(all.equal(explained_plain$parts, explained_check$parts, tolerance = 0))
))
outcomes <- c(outcomes, check(
  paste0("the noise part, (a) less it and the shift's variance with the jackknife's ",
         "noise are the measures, every pair (", nrow(sandwich_shift), ")"),
  nrow(sandwich_shift) == nrow(outcome_pairs(main$results$outcomes)) &&
    max(abs(sandwich_shift$noise_part_jackknife - measure_of("noise_part")),
        abs(sandwich_shift$share_adjusted_jackknife - measure_of("share_adjusted")),
        abs(sandwich_shift$var_shift_jackknife - measure_of("var_shift"))) < 1e-10
))
outcomes <- c(outcomes, check(
  "the three with the sandwich's noise, by hand, every pair",
  max(abs(sandwich_shift$noise_part_sandwich - noise_pair_sandwich / var_smaller),
      abs(sandwich_shift$share_adjusted_sandwich -
            (measure_of("share_residual") - noise_pair_sandwich / var_smaller)),
      abs(sandwich_shift$var_shift_sandwich -
            (measure_of("var_shift") + noise_pair_jackknife - noise_pair_sandwich))) < 1e-10 &&
    max(abs(noise_pair_sandwich - noise_pair_jackknife)) > 0
))
outcomes <- c(outcomes, check(
  "the jackknife's variance as the check gives the same columns twice",
  max(abs(explained_same$sandwich_check$noise_part_sandwich -
            explained_same$sandwich_check$noise_part_jackknife),
      abs(explained_same$sandwich_check$share_adjusted_sandwich -
            explained_same$sandwich_check$share_adjusted_jackknife),
      abs(explained_same$sandwich_check$var_shift_sandwich -
            explained_same$sandwich_check$var_shift_jackknife)) < 1e-12
))
cat("    the house's variance, sandwich less jackknife:",
    paste(signif(sandwich_house$var_house_sandwich - sandwich_house$var_house_jackknife, 2),
          collapse = ", "),
    "| (a) less noise, sandwich less jackknife, against the heat pump:",
    paste(signif((sandwich_shift$share_adjusted_sandwich -
                    sandwich_shift$share_adjusted_jackknife)[
                      sandwich_shift$technology_2 == REFERENCE_OPTION], 2),
          collapse = ", "), "\n")

# 18. The shares of the options with the median taste (Max, 2026-12-07) --------
# spread_measures() takes two products of matrices for the share averaged over
# the tastes; here a slow loop by hand over the houses and the Halton draws, at
# the estimate of Model 1 in arm nofw. Then: the shares add up to 1, at the
# estimate and in every draw; with L at 0, the share averaged over the tastes is
# the share with the median taste. The same at the reference house (Max,
# 2026-12-09), by hand from the constants alone, and against 07's baseline.
cat("\nThe shares of the options with the median taste:\n")
spread_shares <- spread_measures(house$copy, houses, "house")
theta <- house$copy$coefficients
all_options <- c(REFERENCE_OPTION, technologies)
random <- house$copy$random
K_r <- nrow(random)
L_hand <- matrix(0, K_r, K_r)
for (i in seq_len(K_r)) {
  for (j in seq_len(i)) {
    parameter <- paste0("chol.", random$name[j], ":", random$name[i])
    if (parameter %in% names(theta)) {
      L_hand[i, j] <- theta[[parameter]]
    }
  }
}
z_hand <- matrix(NA_real_, N_DRAWS_PREDICTION, K_r)
for (k in seq_len(K_r)) {
  z_hand[, k] <- qnorm(mlogit:::halton(HALTON_PRIMES[k], N_DRAWS_PREDICTION, 100))
}
median_hand <- setNames(numeric(length(all_options)), all_options)
average_hand <- setNames(numeric(length(all_options)), all_options)
for (h in seq_len(nrow(houses_of_model))) {
  # The utility of each option at house h, the heat pump's 0
  utility <- c(0, setNames(numeric(length(technologies)), technologies))
  for (technology in technologies) {
    parameters <- paste0(colnames(houses_of_model), ":", technology)
    utility[technology] <- sum(houses_of_model[h, ] * theta[parameters]) +
      theta[[paste0("(Intercept):", technology)]]
  }
  median_hand <- median_hand + exp(utility) / sum(exp(utility))
  for (r in seq_len(N_DRAWS_PREDICTION)) {
    taste <- as.numeric(L_hand %*% z_hand[r, ])
    with_taste <- utility
    with_taste[random$technology] <- with_taste[random$technology] + taste
    average_hand <- average_hand + exp(with_taste) / sum(exp(with_taste))
  }
}
median_hand <- median_hand / nrow(houses_of_model)
average_hand <- average_hand / (nrow(houses_of_model) * N_DRAWS_PREDICTION)
share_of <- function(measures, measure_name) {
  rows <- measures %>%
    filter(measure == measure_name, technology_2 == REFERENCE_OPTION)
  rows$estimate[match(all_options, rows$technology_1)]
}
outcomes <- c(outcomes, check(
  "the share with the median taste, every option, against a loop by hand",
  max(abs(share_of(spread_shares$measures, "share_median") - median_hand)) < 1e-12
))
outcomes <- c(outcomes, check(
  "the share averaged over the tastes, every option, against a loop by hand",
  max(abs(share_of(spread_shares$measures, "share_average") - average_hand)) < 1e-12
))
outcomes <- c(outcomes, check(
  "the difference is the share with the median taste less the average",
  max(abs(share_of(spread_shares$measures, "share_difference") -
            (median_hand - average_hand))) < 1e-12
))
# At the reference house (Max, 2026-12-09) every attribute is at its reference
# level, so the house's part is 0 and each utility is the option's constant
# alone: by hand from the constants, which also checks that the reference
# vignette codes to 0 in every term of the house
utility_reference <- c(0, setNames(numeric(length(technologies)), technologies))
for (technology in technologies) {
  utility_reference[technology] <- theta[[paste0("(Intercept):", technology)]]
}
median_reference_hand <- exp(utility_reference) / sum(exp(utility_reference))
average_reference_hand <- setNames(numeric(length(all_options)), all_options)
# probability_hand: each draw of the tastes, an expert, and the probability of
# each option at the reference house, for the percentiles of
# fig_probability_spread (Max, 2026-12-14)
probability_hand <- matrix(NA_real_, N_DRAWS_PREDICTION, length(all_options),
                           dimnames = list(NULL, all_options))
for (r in seq_len(N_DRAWS_PREDICTION)) {
  taste <- as.numeric(L_hand %*% z_hand[r, ])
  with_taste <- utility_reference
  with_taste[random$technology] <- with_taste[random$technology] + taste
  probability_hand[r, ] <- exp(with_taste) / sum(exp(with_taste))
  average_reference_hand <- average_reference_hand + exp(with_taste) / sum(exp(with_taste))
}
average_reference_hand <- average_reference_hand / N_DRAWS_PREDICTION
outcomes <- c(outcomes, check(
  paste0("at the reference house: the shares with the median taste, averaged over ",
         "the tastes and their difference, every option, against a loop by hand ",
         "with the constants alone"),
  max(abs(share_of(spread_shares$measures, "share_median_reference") -
            median_reference_hand)) < 1e-12 &&
    max(abs(share_of(spread_shares$measures, "share_average_reference") -
              average_reference_hand)) < 1e-12 &&
    max(abs(share_of(spread_shares$measures, "share_difference_reference") -
              (median_reference_hand - average_reference_hand))) < 1e-12
))
# The percentiles of each option's probability over the simulated experts at the
# reference house (fig_probability_spread, Max, 2026-12-14), by hand from the
# loop above; their mean is the share averaged over the tastes, so the table's
# column of the mean takes share_average_reference; the width is the 90th less
# the 10th percentile and the interquartile range the 75th less the 25th (Max,
# 2026-12-28), both in percentage points; and the percentiles are in order
# in every Krinsky-Robb draw, as 08 stops otherwise
# share_keys(): the columns of the draws of a measure, one per option
share_keys <- function(measure_name) {
  paste0(measure_name, "|", all_options, "|", REFERENCE_OPTION)
}
probability_levels_hand <- c(p10 = 0.10, p25 = 0.25, p50 = 0.50, p75 = 0.75,
                             p90 = 0.90)
percentiles_match <- TRUE
percentiles_ordered <- TRUE
for (level in names(probability_levels_hand)) {
  percentile_hand <- numeric(0)
  for (option in all_options) {
    percentile_hand[option] <- quantile(probability_hand[, option],
                                        probability_levels_hand[[level]], names = FALSE)
  }
  measure_name <- paste0("prob_", level, "_reference")
  percentiles_match <- percentiles_match &&
    max(abs(share_of(spread_shares$measures, measure_name) - percentile_hand)) < 1e-12
}
for (level_position in 2:length(probability_levels_hand)) {
  lower_keys <- share_keys(paste0("prob_", names(probability_levels_hand)[level_position - 1],
                                  "_reference"))
  upper_keys <- share_keys(paste0("prob_", names(probability_levels_hand)[level_position],
                                  "_reference"))
  percentiles_ordered <- percentiles_ordered &&
    all(spread_shares$draws[, upper_keys] >= spread_shares$draws[, lower_keys])
}
outcomes <- c(outcomes, check(
  paste0("at the reference house, the 10th to 90th percentiles of each option's ",
         "probability over the simulated experts, against a loop by hand"),
  percentiles_match
))
outcomes <- c(outcomes, check(
  paste0("their mean is the share averaged over the tastes, the width is 100 times ",
         "the 90th less the 10th percentile, at the estimate and in every draw"),
  max(abs(colMeans(probability_hand) - average_reference_hand)) < 1e-12 &&
    max(abs(share_of(spread_shares$measures, "prob_range_reference") -
              100 * (share_of(spread_shares$measures, "prob_p90_reference") -
                       share_of(spread_shares$measures, "prob_p10_reference")))) < 1e-10 &&
    max(abs(spread_shares$draws[, share_keys("prob_range_reference")] -
              100 * (spread_shares$draws[, share_keys("prob_p90_reference")] -
                       spread_shares$draws[, share_keys("prob_p10_reference")]))) < 1e-10
))
outcomes <- c(outcomes, check(
  paste0("the interquartile range is 100 times the 75th less the 25th percentile, at ",
         "the estimate and in every draw"),
  max(abs(share_of(spread_shares$measures, "prob_iqr_reference") -
            100 * (share_of(spread_shares$measures, "prob_p75_reference") -
                     share_of(spread_shares$measures, "prob_p25_reference")))) < 1e-10 &&
    max(abs(spread_shares$draws[, share_keys("prob_iqr_reference")] -
              100 * (spread_shares$draws[, share_keys("prob_p75_reference")] -
                       spread_shares$draws[, share_keys("prob_p25_reference")]))) < 1e-10
))
outcomes <- c(outcomes, check(
  "the percentiles are in order in every Krinsky-Robb draw, every option",
  percentiles_ordered
))
# The same share by another code path: averaged over the tastes, it is the
# probability at the reference vignette that compute_ames() gives for Model 1,
# which 07 saves as the baseline of the effects of the house, on the same
# prediction draws and the same Krinsky-Robb draws (r-reviewer, 2026-12-09)
house_effects <- readRDS(file.path(RESULTS_DIR, "house.rds"))
baseline_07 <- house_effects$effects$nofw$baseline
baseline_rows <- match(all_options, baseline_07$outcome)
reference_rows <- spread_shares$measures %>%
  filter(measure == "share_average_reference", technology_2 == REFERENCE_OPTION)
reference_rows <- reference_rows[match(all_options, reference_rows$technology_1), ]
outcomes <- c(outcomes, check(
  paste0("at the reference house, the share averaged over the tastes is 07's baseline ",
         "of Model 1 in arm nofw, its estimate, the spread of its draws and its interval"),
  identical(house_effects$fingerprints$nofw$house, house$copy$fingerprint) &&
    !anyNA(baseline_rows) &&
    max(abs(reference_rows$estimate - baseline_07$probability[baseline_rows])) < 1e-10 &&
    max(abs(reference_rows$draw_sd - baseline_07$se[baseline_rows])) < 1e-10 &&
    max(abs(reference_rows$ci_low - baseline_07$ci_low_kr[baseline_rows])) < 1e-10 &&
    max(abs(reference_rows$ci_high - baseline_07$ci_high_kr[baseline_rows])) < 1e-10
))
outcomes <- c(outcomes, check(
  "the shares add up to 1, at the estimate and in every draw, also at the reference house",
  abs(sum(median_hand) - 1) < 1e-12 && abs(sum(average_hand) - 1) < 1e-12 &&
    max(abs(rowSums(spread_shares$draws[, share_keys("share_median")]) - 1)) < 1e-12 &&
    max(abs(rowSums(spread_shares$draws[, share_keys("share_average")]) - 1)) < 1e-12 &&
    max(abs(rowSums(spread_shares$draws[, share_keys("share_median_reference")]) - 1)) < 1e-12 &&
    max(abs(rowSums(spread_shares$draws[, share_keys("share_average_reference")]) - 1)) < 1e-12
))
# L at 0, at the estimate and in every draw: no spread of the tastes
without_spread <- house$copy
elements_of_L <- l_elements(without_spread)
without_spread$coefficients[elements_of_L] <- 0
without_spread$theta_draws[, match(elements_of_L, names(without_spread$coefficients))] <- 0
spread_none <- spread_measures(without_spread, houses, "house")
outcomes <- c(outcomes, check(
  paste0("with L at 0, the share averaged over the tastes is that with the median ",
         "taste, over the houses and at the reference house"),
  max(abs(share_of(spread_none$measures, "share_average") -
            share_of(spread_none$measures, "share_median"))) < 1e-12 &&
    max(abs(spread_none$draws[, share_keys("share_average")] -
              spread_none$draws[, share_keys("share_median")])) < 1e-12 &&
    max(abs(share_of(spread_none$measures, "share_average_reference") -
              share_of(spread_none$measures, "share_median_reference"))) < 1e-12 &&
    max(abs(spread_none$draws[, share_keys("share_average_reference")] -
              spread_none$draws[, share_keys("share_median_reference")])) < 1e-12
))
cat("   The heat pump's share in arm nofw, averaged over the tastes and with the",
    "median taste:", signif(average_hand[[REFERENCE_OPTION]], 3),
    signif(median_hand[[REFERENCE_OPTION]], 3), "; at the reference house:",
    signif(average_reference_hand[[1]], 3), signif(median_reference_hand[[1]], 3), "\n")

# 18b. The median odds ratio over the house's at 200 and at 70 kWh/m² ----------
# The comparisons of the lower panels of fig_mor_heat_demand and of the last two
# columns of tab_spread: with the house at 200 kWh/m² (Max, 2026-12-14, 37.8 (b))
# and with the step from 70 to 120 kWh/m² (Max, 2026-12-28). Each by hand from the SD
# of the taste and the coefficient of the
# house at that demand, exp(log MOR - |coefficient|), at the estimate of Model 1
# in arm nofw and in every draw; and with the sign of that coefficient turned
# for every option, at the estimate and in the draws, which must change nothing,
# as the comparison takes the house's ratio as its distance from 1. The turned
# copy reaches the branch of a ratio below 1 for every option that has it above.
z_75 <- qnorm(0.75)
draws_named <- house$copy$theta_draws
colnames(draws_named) <- names(house$copy$coefficients)
gap_by_hand <- function(theta_values, demand) {
  Sigma <- constants_covariance(theta_values, house$copy)
  values <- c()
  for (technology in technologies) {
    values[technology] <- exp(sqrt(2) * z_75 * sqrt(Sigma[technology, technology]) -
                                abs(theta_values[[paste0(demand, ":", technology)]]))
  }
  values
}
for (kwh in c("200", "70")) {
  cat("\nThe median odds ratio over the house's at", kwh, "kWh/m²:\n")
  demand <- paste0("demand_", kwh)
  gap_measure <- paste0("mor_over_", demand)
  gap_keys <- paste0(gap_measure, "|", technologies, "|", REFERENCE_OPTION)
  demand_parameters <- paste0(demand, ":", technologies)
  gap_draws_hand <- matrix(NA_real_, nrow(draws_named), length(technologies))
  for (s in seq_len(nrow(draws_named))) {
    gap_draws_hand[s, ] <- gap_by_hand(draws_named[s, ], demand)
  }
  gap_estimate <- spread_shares$measures %>%
    filter(measure == gap_measure, technology_2 == REFERENCE_OPTION)
  outcomes <- c(outcomes, check(
    paste0("the median odds ratio over the house's at ", kwh, " kWh/m², by hand at the ",
           "estimate and in every draw"),
    nrow(gap_estimate) == length(technologies) &&
      max(abs(gap_estimate$estimate[match(technologies, gap_estimate$technology_1)] -
                gap_by_hand(house$copy$coefficients, demand))) < 1e-10 &&
      max(abs(spread_shares$draws[, gap_keys] - gap_draws_hand)) < 1e-10
  ))
  turned <- house$copy
  turned$coefficients[demand_parameters] <- -turned$coefficients[demand_parameters]
  turned_columns <- match(demand_parameters, names(turned$coefficients))
  turned$theta_draws[, turned_columns] <- -turned$theta_draws[, turned_columns]
  spread_turned <- spread_measures(turned, houses, "house")
  turned_estimate <- spread_turned$measures %>%
    filter(measure == gap_measure, technology_2 == REFERENCE_OPTION)
  outcomes <- c(outcomes, check(
    paste0("the house's coefficient at ", kwh, " kWh/m² turned in sign changes the ",
           "comparison neither at the estimate nor in a draw"),
    max(abs(turned_estimate$estimate[match(technologies, turned_estimate$technology_1)] -
              gap_estimate$estimate[match(technologies, gap_estimate$technology_1)])) < 1e-12 &&
      max(abs(spread_turned$draws[, gap_keys] - spread_shares$draws[, gap_keys])) < 1e-12
  ))
  cat("   Options whose odds ratio at", kwh, "kWh/m² lies below 1 at the estimate:",
      sum(house$copy$coefficients[demand_parameters] < 0), "of", length(technologies),
      "(the turned copy has the others below 1)\n")
}

# The numbers of the text for the step from 70 to 120 kWh/m² in the run's
# numbers.csv, in both arms (Max, 2026-12-28): the odds ratio of 120 against 70
# kWh/m², which the model has as 70 against 120, must be exp(-coefficient), its
# interval the inverse of that of exp(coefficient) with the ends swapped; the
# median odds ratio over it, exp(log MOR - |coefficient|). By hand from the
# coefficients and the draws of Model 1. The text would otherwise quote a ratio
# in the other direction than the figure's mark unseen.
cat("\nThe numbers of the text for the step from 70 to 120 kWh/m²:\n")
run_numbers <- read_csv(file.path(EXHIBITS_DIR, "numbers.csv"), show_col_types = FALSE,
                        col_types = cols(.default = col_character()))
text_expected <- c()
text_turned <- c()
for (arm_code in ARMS) {
  fit_of_arm <- load_fit(arm_code, "house", reference_values)$copy
  draws_of_arm <- fit_of_arm$theta_draws
  colnames(draws_of_arm) <- names(fit_of_arm$coefficients)
  for (technology in setdiff(fit_of_arm$outcomes, REFERENCE_OPTION)) {
    parameter <- paste0("demand_70:", technology)
    coefficient <- fit_of_arm$coefficients[[parameter]]
    ends <- quantile(exp(draws_of_arm[, parameter]), c(0.025, 0.975), names = FALSE)
    # The comparison, at the estimate and in every draw
    log_mor <- sqrt(2) * z_75 *
      sqrt(constants_covariance(fit_of_arm$coefficients, fit_of_arm)[technology, technology])
    comparison_draws <- numeric(nrow(draws_of_arm))
    for (s in seq_len(nrow(draws_of_arm))) {
      Sigma <- constants_covariance(draws_of_arm[s, ], fit_of_arm)
      comparison_draws[s] <- exp(sqrt(2) * z_75 * sqrt(Sigma[technology, technology]) -
                                   abs(draws_of_arm[s, parameter]))
    }
    comparison_ends <- quantile(comparison_draws, c(0.025, 0.975), names = FALSE)
    macro_end <- paste0(OUTCOME_MACRO_NAMES[[technology]], str_to_title(arm_code))
    step_name <- paste0("spreadDemandFromSeventy", macro_end)
    comparison_name <- paste0("spreadMorOverDemandSeventy", macro_end)
    text_expected[step_name] <- fmt_num(exp(-coefficient), 2)
    text_expected[paste0(step_name, "Interval")] <- interval_text(1 / ends[2], 1 / ends[1], 2)
    text_expected[comparison_name] <- fmt_num(exp(log_mor - abs(coefficient)), 2)
    text_expected[paste0(comparison_name, "Interval")] <-
      interval_text(comparison_ends[1], comparison_ends[2], 2)
    # The control: the ratio in the model's direction, which must not be the one
    text_turned[step_name] <- fmt_num(exp(coefficient), 2)
  }
}
text_of_run <- setNames(run_numbers$value, run_numbers$name)
step_names <- grep("^spread(DemandFromSeventy|MorOverDemandSeventy)", run_numbers$name,
                   value = TRUE)
outcomes <- c(outcomes, check(
  paste0(length(text_expected), " numbers of the text for the step from 70 to 120 kWh/m², ",
         "each by hand from the fits"),
  setequal(step_names, names(text_expected)) &&
    all(text_of_run[names(text_expected)] == text_expected)
))
outcomes <- c(outcomes, check(
  "the odds ratio in the other direction would fail that check",
  any(text_of_run[names(text_turned)] != text_turned)
))

# The two numbers of the text on the widths of the probabilities (Max,
# 2026-12-28), in both arms, from the percentiles that 08 saved: the
# interquartile range of every option, with the interval of its measure, and how
# many times as wide the hybrid heating's 10th to 90th percentile is as the gas
# or oil heating's
cat("\nThe numbers of the text on the widths of the probabilities:\n")
saved_spread <- readRDS(file.path(RESULTS_DIR, "spread.rds"))$measures %>%
  filter(model == "house", technology_2 == REFERENCE_OPTION)
percentile_of <- function(arm_code, option, level) {
  saved_spread$estimate[saved_spread$arm == arm_code & saved_spread$technology_1 == option &
                          saved_spread$measure == paste0("prob_", level, "_reference")]
}
width_expected <- c()
for (arm_code in ARMS) {
  for (option in unique(saved_spread$technology_1[saved_spread$arm == arm_code])) {
    name <- paste0("spreadProbIqr", OUTCOME_MACRO_NAMES[[option]], str_to_title(arm_code))
    width_expected[name] <- fmt_num(100 * (percentile_of(arm_code, option, "p75") -
                                             percentile_of(arm_code, option, "p25")), 1)
    iqr_row <- saved_spread %>%
      filter(arm == arm_code, technology_1 == option, measure == "prob_iqr_reference")
    width_expected[paste0(name, "Interval")] <- interval_text(iqr_row$ci_low,
                                                              iqr_row$ci_high, 1)
  }
  width_expected[paste0("spreadProbRangeHybridOverGasOil", str_to_title(arm_code))] <-
    fmt_num((percentile_of(arm_code, "Hybridheizung", "p90") -
               percentile_of(arm_code, "Hybridheizung", "p10")) /
              (percentile_of(arm_code, "Gas- oder Ölheizung", "p90") -
                 percentile_of(arm_code, "Gas- oder Ölheizung", "p10")), 1)
}
width_names <- grep("^spreadProb(Iqr|RangeHybridOverGasOil)", run_numbers$name, value = TRUE)
outcomes <- c(outcomes, check(
  paste0(length(width_expected), " numbers of the text on the widths, each by hand from ",
         "the percentiles"),
  setequal(width_names, names(width_expected)) &&
    all(text_of_run[names(width_expected)] == width_expected)
))

# 18c. The numbers of the text of 2 January 2027 -------------------------------
# In both arms, each by hand from the coefficients of Model 1:
# (i) the median odds ratio over the odds ratio of 200 against 70 kWh/m² (08),
# at the estimate and in every draw, with its interval. The control: the same
# with the product of the two odds ratios against 120 kWh/m² in place of their
# quotient, which would take the two steps as opposite moves;
# (ii) the probability of each option after each change of the reference house
# (07), by the logit at that house averaged over the same draws of the tastes;
# the effect of built in 2000 at 70 kWh/m², from the two houses at 70 kWh/m²; and
# the four renewable options together at the reference house. The control: the
# effect of built in 2000 at 120 kWh/m² in place of that at 70 kWh/m².
cat("\nThe numbers of the text of 2 January 2027:\n")
renewable_hand <- c("Wärmepumpe", "Hybridheizung", "Pelletheizung", "Fernwärme")
range_expected <- c()
range_control <- c()
level_expected <- c()
level_control <- c()
for (arm_code in ARMS) {
  arm_macro <- str_to_title(arm_code)
  fit_of_arm <- load_fit(arm_code, "house", reference_values)$copy
  theta_of_arm <- fit_of_arm$coefficients
  draws_of_arm <- fit_of_arm$theta_draws
  colnames(draws_of_arm) <- names(theta_of_arm)
  options_of_arm <- setdiff(fit_of_arm$outcomes, REFERENCE_OPTION)
  for (technology in options_of_arm) {
    terms_full <- paste0(c("demand_200:", "demand_70:"), technology)
    comparison_at <- function(theta_values, sign_of_70) {
      Sigma <- constants_covariance(theta_values, fit_of_arm)
      exp(sqrt(2) * z_75 * sqrt(Sigma[technology, technology]) -
            abs(theta_values[[terms_full[1]]] + sign_of_70 * theta_values[[terms_full[2]]]))
    }
    comparison_draws <- numeric(nrow(draws_of_arm))
    for (s in seq_len(nrow(draws_of_arm))) {
      comparison_draws[s] <- comparison_at(draws_of_arm[s, ], -1)
    }
    ends <- quantile(comparison_draws, c(0.025, 0.975), names = FALSE)
    name <- paste0("spreadMorOverDemandFull", OUTCOME_MACRO_NAMES[[technology]], arm_macro)
    range_expected[name] <- fmt_num(comparison_at(theta_of_arm, -1), 2)
    range_expected[paste0(name, "Interval")] <- interval_text(ends[1], ends[2], 2)
    range_control[name] <- fmt_num(comparison_at(theta_of_arm, 1), 2)
  }

  # The probabilities at a house: the terms of the house that are 1 there
  random_of_arm <- fit_of_arm$random
  K_of_arm <- nrow(random_of_arm)
  L_of_arm <- matrix(0, K_of_arm, K_of_arm)
  z_of_arm <- matrix(NA_real_, N_DRAWS_PREDICTION, K_of_arm)
  for (i in seq_len(K_of_arm)) {
    z_of_arm[, i] <- qnorm(mlogit:::halton(HALTON_PRIMES[i], N_DRAWS_PREDICTION, 100))
    for (j in seq_len(i)) {
      parameter <- paste0("chol.", random_of_arm$name[j], ":", random_of_arm$name[i])
      if (parameter %in% names(theta_of_arm)) {
        L_of_arm[i, j] <- theta_of_arm[[parameter]]
      }
    }
  }
  tastes_of_arm <- z_of_arm %*% t(L_of_arm)
  colnames(tastes_of_arm) <- random_of_arm$technology
  probability_at <- function(terms_at_1) {
    exp_utility <- matrix(1, N_DRAWS_PREDICTION, 1 + length(options_of_arm),
                          dimnames = list(NULL, c(REFERENCE_OPTION, options_of_arm)))
    for (technology in options_of_arm) {
      utility <- theta_of_arm[[paste0("(Intercept):", technology)]]
      for (term in terms_at_1) {
        utility <- utility + theta_of_arm[[paste0(term, ":", technology)]]
      }
      exp_utility[, technology] <- exp(utility + tastes_of_arm[, technology])
    }
    100 * colMeans(exp_utility / rowSums(exp_utility))
  }
  at_reference <- probability_at(character(0))
  at_2000 <- probability_at("built_2000")
  at_70 <- probability_at("demand_70")
  at_2000_70 <- probability_at(c("built_2000", "demand_70", YEAR_X_DEMAND))
  levels_of_arm <- list(
    AgeSixty = probability_at("age_60"),
    IncomeLow = probability_at("income_low"),
    HeatingOil = probability_at("heating_oil"),
    ReplacementUrgent = probability_at("replacement_urgent"),
    BuiltTwoThousand = at_2000,
    DemandSeventy = at_70,
    DemandTwoHundred = probability_at("demand_200"),
    FloorHeating = probability_at("floor_heating"),
    BuiltTwoThousandDemandSeventy = at_2000_70
  )
  for (option in names(at_reference)) {
    macro_end <- paste0(OUTCOME_MACRO_NAMES[[option]], arm_macro)
    for (change in names(levels_of_arm)) {
      level_expected[paste0("houseProb", change, macro_end)] <-
        fmt_num(levels_of_arm[[change]][[option]], 1)
    }
    name <- paste0("houseEffectBuiltTwoThousandAtSeventy", macro_end)
    level_expected[name] <- fmt_num(at_2000_70[[option]] - at_70[[option]], 1)
    level_control[name] <- fmt_num(at_2000[[option]] - at_reference[[option]], 1)
  }
  level_expected[paste0("houseBaselineRenewable", arm_macro)] <-
    fmt_num(sum(at_reference[names(at_reference) %in% renewable_hand]), 1)
}
range_names <- grep("^spreadMorOverDemandFull", run_numbers$name, value = TRUE)
outcomes <- c(outcomes, check(
  paste0(length(range_expected), " numbers of the text for the whole range of the heat ",
         "demand, each by hand from the fits"),
  setequal(range_names, names(range_expected)) &&
    all(text_of_run[names(range_expected)] == range_expected)
))
outcomes <- c(outcomes, check(
  "the two steps taken as opposite moves would fail that check",
  any(text_of_run[names(range_control)] != range_control)
))
level_names <- grep("^house(Prob|EffectBuiltTwoThousandAtSeventy|BaselineRenewable)",
                    run_numbers$name, value = TRUE)
outcomes <- c(outcomes, check(
  paste0(length(level_expected), " numbers of the text for the probabilities after a ",
         "change of the house, each by hand from the fits"),
  setequal(level_names, names(level_expected)) &&
    all(text_of_run[names(level_expected)] == level_expected)
))
outcomes <- c(outcomes, check(
  "the effect of built in 2000 at 120 in place of 70 kWh/m² would fail that check",
  any(text_of_run[names(level_control)] != level_control)
))

# 19. The verdict --------------------------------------------------------------
if (!all(outcomes)) {
  stop(sum(!outcomes), " of ", length(outcomes),
       " checks of R_paper/tests/test_model_measures.R failed")
}
cat("\nAll", length(outcomes), "checks passed\n")
