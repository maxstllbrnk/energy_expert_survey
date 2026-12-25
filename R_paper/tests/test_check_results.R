################################################################################
# test_check_results.R — does R_paper/check_results.R keep out of
#                        check_results.txt what may not leave the secure drive?
# Inputs : a synthetic run of the paper up to its check file:
#          R_paper/tests/simulate_data.R, 01, 02, 06 in both arms, 07, 08, 09
# Outputs: one line per check in the log; two copies of the files that the
#          check script reads, with the planted cases, and the check file
#          written on each, in <synthetic folder>/test_check_results_<n>/; a
#          copy of arm fw's fits with the forced cases of section 14c, in
#          test_check_results_14c/.
#          Stops at the end if a check failed.
# Checks : on a copy, a group of fewer than MIN_N experts is planted behind a
#          mean or a quantile of each kind that the file masks: a stated price,
#          a continuous characteristic, the degree days and the arm's mean that
#          fills a blank (section 4), the probability of a profession and an
#          effect of 09 (section 17). Each prints as "<10", and its planted
#          value nowhere; an effect without a count of its experts prints as
#          "<10" too, as the mask fails closed. An extreme answer planted in
#          answers.rds and the respondent IDs never print. Every section
#          prints and none fails. Every count the file prints in sections 1,
#          3, 4, 6, 7, 8 and 12 to 20 equals a value counted here, from the
#          answers and the sample where it describes them and from the file a
#          script saved where it is that script's count; section 7's pairs of
#          a fit and a fit it nests print their added coefficients and the gain
#          across their own log-likelihoods as computed here, none below, and
#          without nesting.rds (a run of 06 before 9 December) the line that
#          says so, the gain on one likelihood that gain; a thin cell planted
#          at the base of the main customers prints as the base in section 6;
#          a cell planted with
#          one expert in arm nofw is counted in section 6 and holds up one
#          coefficient alone in section 13, where main_band is left out with
#          its note, and the table under each fit lists its coefficients on
#          fewer than 10 experts as coefficient_cells() gives them, with their
#          counts and cells (the tests of section 15 are those
#          09 saved before the plant; test_alone_cell.R runs 09 on such a
#          cell). Section 12 prints per jackknife the experts whose true maxima
#          replace their steps and the maxima not converged, as 06 saved them.
#          Section 14: in arm nofw, the check of the Newton step (15.3 (c))
#          prints per fit the experts of each kind, a planted maximum that did
#          not converge, a planted maximum whose column of L was turned back
#          (Model 1; Q7 (a)) and a check saved before that count (Model 2, "not
#          recorded"), the state of the code, each expert's row as 06 saved
#          it and the gaps by kind counted here (a median over fewer than
#          MIN_N experts as "<10", no largest gap), and whether its maxima are
#          those in the jackknife (Model 1's planted of another jackknife, so
#          "NO"); per fit whose jackknife holds
#          true maxima, the experts replaced, the verdict without the elements
#          of L and with the tastes, its word (a planted change of 12.3% prints
#          as above 10%), its line for L and its five largest changes of each
#          kind are those 06 saved (17.6 (ii) (b)); in arm fw, the check of the
#          element of L that few experts carry (15.7 (b), 17.6 (i)) prints that
#          its maxima are those in the jackknife, the experts of the arm counted
#          here, the effective experts and the
#          maximum without all of them, those left out, their maxima and the
#          counts of their prices as 06 saved them, the counts of the arm
#          counted here, a planted move of 1.23456e-12 and gain of 1e-100 in
#          scientific notation, planted maxima turned back to the estimate's
#          signs of L (one at a time and together, Q7 (a)), and a planted
#          state of the code; in the other
#          arm of each check, the line that says where it runs. Section 14b
#          prints per fuel the stated prices and those outside the band,
#          counted here, and each of Model 2's coefficients once next to
#          main_band's, with the change in its jackknife standard errors.
#          Section 14c, in the arm of the check of the element (21.4 (a)):
#          the move, share and place (pct_larger) of each expert left out in
#          each fit, counted here from the saved moves; what the 20 with the largest
#          moves and the arm chose, counted here from the answers; the
#          effective draws of those left out, the medians and the 10th
#          percentile, computed here by hand from the model's data, and the
#          log-likelihood; the moves and shares of those left out with their
#          likelihood simulated again (22.3 (iv)), from the continued Halton
#          draws and the scores computed here by hand; a median over fewer
#          than MIN_N experts stops it, one over MIN_N does not; on a copy of
#          the arm's fits
#          (test_check_results_14c/), a fit with the moves of another
#          jackknife, one without the element and one without a jackknife are
#          named as not shown, the experts of the fewest and the most effective
#          draws planted as those left out print the bands at the ends of the
#          arm, and, given the largest and the smallest move of a fit, those
#          of that fit (22.3 (ii)); every band printed holds more experts than
#          the rows printed in it, also where the rows nearly fill it; and
#          it stops on the moves of another check, on a check that is not the
#          jackknife's, where the draws do not give the log-likelihood and on
#          an odd number of new draws; in the other arm, where it runs. In
#          each arm one interval of share (a) is planted unbounded:
#          "[unbounded]" prints in section 19 as often as 09 saved such an
#          interval, an infinite bound never as a number, and how far the
#          planted row's draws lie from its estimate as the number its saved
#          mean and standard deviation give. Section 19 prints the coverage
#          check of (a) on the count of simulated estimates that 09 saved,
#          names the interval 09 chose, and has a row of it per comparison,
#          ratio and option; 09 saved (a) and its two rows with that interval
#          and every other measure with the percentiles (15.4 (b)); its choice
#          and its marks follow its criterion, recomputed here from what it
#          saved (17.3 (b) to 17.5 (b)), and the criterion's rows, estimates
#          and distances print as 09 saved them; in each arm the rows the
#          tables mark are listed, a bounded row planted c and one planted d
#          among them, and the unbounded one planted d too is not.
#          In each arm one p of section 15 is planted at 1e-100: it prints as
#          1e-100, not with a hundred digits, as setup.R turns scientific
#          notation off. The aggregates of 07 to 09
#          are of the fits on the drive (sections 12 and 17). Sections 18 and
#          19 print the values of 14.5 (the corrections from the sandwich's
#          variance) as 08 and 09 saved them, every row. Section 19 prints
#          Model 2's experts at their characteristics (Max, 2026-12-15; as
#          estimated since 2026-12-23) as 09 saved them, with Model 1's numbers
#          of 08 beside them, a row per option in each of its four tables, and
#          the noise's share of the variance of each option's predicted shift,
#          computed here from the measures of 09, with the warning where one
#          expert alone holds coefficients up (planted in nofw). On a second
#          copy, the same groups have MIN_N experts and their values print: the
#          searches of the first copy would have found them; its spread.rds and
#          explained.rds have no values of 14.5, and both sections say so; and
#          section 19 says that Model 2's experts were not computed in arm fw,
#          whose file has none of them, and asks for 09 again in arm nofw, whose
#          file has no box with the residual taste at its median, as from 15
#          December to the morning of 23 December; and section 19b asks for 09
#          again in each arm and flags no comparison, as its explained.rds has
#          no bar on the experts per parameter, as before 25 December. In
#          section 14d of the first copy each fit on the experts without a
#          blank prints its experts per parameter and where it stands against
#          the bar of config.R, as computed here, and those fits lie on both
#          sides of it; in section 19b the comparison below it is flagged.
################################################################################
# Run from the project root, in a session with CLAUDECODE=1, after a synthetic
# run of the scripts 01 to 09:
#   Rscript R_paper/tests/test_check_results.R
#
# What the file prints without a mask, and why no group is planted there: the
# effects of the house of 07 (section 16) are those of one expert at the
# reference values, as Model 1 has no term of the expert; coefficients,
# standard errors and the measures of 08 and 09 rest on the whole estimation
# sample (project profile, "Confidential data", the exception of 2026-11-14);
# counts and shares print as they are (Max, 2026-12-04).
source(file.path("R_paper", "setup.R"))
if (!USE_SYNTHETIC_DATA) {
  stop("R_paper/tests/test_check_results.R runs on synthetic data only")
}
synthetic_dir <- SECURE_DIR
masked <- paste0("<", MIN_N)

# The planted values, as the file would print them unmasked: the prices to two
# decimals, the other means and quartiles to four significant digits, the fill
# to three, a probability and an effect in percentage points with one decimal
PLANTED_SECTION_4 <- c("87.65", "76.54", "98.77", "66.68", "55.43", "77.88",
                       "3457", "3211", "3699")
PLANTED_FILL <- "91.2"
PLANTED_PRICE_FILL <- "83.5"
PLANTED_SECTION_17 <- c("77.7 (3.3)", "65.4 (1.1)")
# An effect without a count of its experts, which must print masked in both
# copies, as the mask fails closed (project profile)
PLANTED_NO_COUNT <- "54.3 (2.2)"
# A difference of the shares with the median taste at the smallest size the
# real data could reach, which must print in scientific notation (section 18)
PLANTED_SHARE_DIFFERENCE <- 1.23e-7

#' One line of the log, and whether the check passed
check <- function(label, passed) {
  passed <- isTRUE(passed)
  cat(sprintf("%-96s %s\n", label, if (passed) "PASS" else "FAIL"))
  passed
}

#' A copy of every file that check_results.R reads, with the cases planted for
#' groups of `planted_n` experts, and the check script run on it
#'
#' @param copy_dir  the copy's folder, in place of the synthetic folder
#' @param planted_n the experts behind each planted mean or quantile
#' @param without_check_145 TRUE: spread.rds and explained.rds lose the check
#'                  of 14.5, as files of 08 and 09 from before it was built
#' @return list: printed (the lines of the check file), check_file, copy_dir,
#'   answers (the copy's), n_options (of arm nofw), planted_19 (the rows of
#'   share (a) made unbounded, one per arm), experts_shown (the check script's
#'   count of experts with its noun, for a count the run never prints)
check_file_with_plants <- function(copy_dir, planted_n, without_check_145 = FALSE) {
  # 1. The copy: every file at the same place below the copy's folder as below
  # the synthetic folder. No scores.rds, which the check script does not read;
  # model.rds only of the fit of the check of the element of L, and the moves
  # beside the fits of its arm, which section 14c reads (21.4 (a)).
  unlink(copy_dir, recursive = TRUE)
  inputs <- c(file.path(REPORT_DIR, c("sample_flow.rds", "unread_values.rds",
                                      "price_rule.rds")),
              file.path(CLEAN_DATA_DIR, c("reference_values.rds", "answers.rds")),
              file.path(RESULTS_DIR, c("house.rds", "spread.rds", "explained.rds")))
  for (arm_name in ARMS) {
    inputs <- c(inputs, file.path(MODELS_DIR, arm_name, "cells.rds"))
    # list.dirs(): the folders inside a folder, here one per fit
    for (fit_folder in list.dirs(file.path(MODELS_DIR, arm_name), recursive = FALSE)) {
      inputs <- c(inputs,
                  file.path(fit_folder, c("results.rds", "code_state.rds",
                                          "jackknife.rds", "newton_check.rds",
                                          "thin_check.rds", "band.rds",
                                          "robustness.rds")),
                  file.path(fit_folder, "jackknife", "results.rds"))
      if (arm_name == THIN_CHECK$arm) {
        inputs <- c(inputs, file.path(fit_folder, "jackknife_moves.rds"))
      }
    }
  }
  inputs <- c(inputs, file.path(MODELS_DIR, THIN_CHECK$arm, THIN_CHECK$fit,
                                c("thin_check_moves.rds", "model.rds")))
  needed <- c(file.path(REPORT_DIR, "price_rule.rds"),
              file.path(CLEAN_DATA_DIR, c("reference_values.rds", "answers.rds")),
              file.path(RESULTS_DIR, c("house.rds", "spread.rds", "explained.rds")),
              file.path(MODELS_DIR, "nofw", "cells.rds"),
              file.path(MODELS_DIR, "nofw", "main", "jackknife", "results.rds"),
              file.path(MODELS_DIR, THIN_CHECK$arm, THIN_CHECK$fit,
                        c("thin_check.rds", "thin_check_moves.rds", "model.rds")),
              file.path(MODELS_DIR, NEWTON_CHECK$arm, NEWTON_CHECK$fits, "newton_check.rds"),
              file.path(MODELS_DIR, ARMS, "main_band", "band.rds"))
  # The three robustness fits of how a blank is treated (Max, 2026-12-24), each
  # with the record 06 saves beside it
  for (fit_name in c("main_dummies", "house_complete", "main_complete")) {
    needed <- c(needed, file.path(MODELS_DIR, ARMS, fit_name, "robustness.rds"),
                file.path(MODELS_DIR, ARMS, fit_name, "jackknife.rds"))
  }
  if (!all(file.exists(needed))) {
    stop("Run the scripts 01 to 09 on the synthetic data first; missing: ",
         paste(needed[!file.exists(needed)], collapse = ", "))
  }
  inputs <- inputs[file.exists(inputs)]
  stopifnot(all(startsWith(inputs, paste0(synthetic_dir, "/"))))
  # substring(): the text from a position on, here the path below the folder
  copies <- file.path(copy_dir, substring(inputs, nchar(synthetic_dir) + 2))
  names(copies) <- inputs
  for (input in inputs) {
    dir.create(dirname(copies[[input]]), recursive = TRUE, showWarnings = FALSE)
    file.copy(input, copies[[input]])
  }

  # 2. Section 4: a stated price, a continuous characteristic and the degree
  # days over planted_n answers, with values that no other number of the file
  # has (PLANTED_SECTION_4); the arm's mean that fills a blank of the age in
  # arm nofw over planted_n answers of the arm's experts in the sample, and the
  # arm's mean of the log price of gas that fills a blank price there (since
  # 2026-12-24) over planted_n stated prices
  reference_file <- copies[[file.path(CLEAN_DATA_DIR, "reference_values.rds")]]
  reference_values <- readRDS(reference_file)
  gas_row <- reference_values$prices$fuel == "gas"
  age_nofw <- reference_values$availability$variable == "age" &
    reference_values$availability$arm == "nofw"
  gas_price_nofw <- reference_values$availability$variable == "price_gas_kwh" &
    reference_values$availability$arm == "nofw"
  stopifnot(sum(gas_row) == 1, "age" %in% names(reference_values$covariates),
            sum(age_nofw) == 1, "age" %in% names(reference_values$arm_values$nofw),
            sum(gas_price_nofw) == 1,
            "log_price_gas" %in% names(reference_values$arm_values$nofw))
  reference_values$prices$n[gas_row] <- planted_n
  reference_values$prices$mean[gas_row] <- 87.6543
  reference_values$prices$q25[gas_row] <- 76.5432
  reference_values$prices$q75[gas_row] <- 98.7712
  reference_values$covariates$age$n <- planted_n
  reference_values$covariates$age$mean <- 66.6789
  reference_values$covariates$age$q25 <- 55.4321
  reference_values$covariates$age$q75 <- 77.8765
  reference_values$hdd$n <- planted_n
  reference_values$hdd$mean <- 3456.789
  reference_values$hdd$q25 <- 3210.987
  reference_values$hdd$q75 <- 3698.765
  reference_values$availability$share_answered_in_sample[age_nofw] <-
    planted_n / reference_values$availability$in_sample[age_nofw]
  reference_values$arm_values$nofw$age <- 91.2345
  reference_values$availability$share_answered_in_sample[gas_price_nofw] <-
    planted_n / reference_values$availability$in_sample[gas_price_nofw]
  reference_values$arm_values$nofw$log_price_gas <- 83.4567
  saveRDS(reference_values, reference_file)

  # 3. Section 17: the probability of the chimney sweeps of arm nofw, and the
  # effect of being an HVAC installer over the experts of the arm, each over
  # planted_n experts (PLANTED_SECTION_17); the effect of being a chimney sweep
  # without a count of its experts (PLANTED_NO_COUNT)
  copy_file <- copies[[file.path(MODELS_DIR, "nofw", "main", "jackknife", "results.rds")]]
  copy_results <- readRDS(copy_file)
  baseline <- copy_results$ames$characteristics$baseline
  sweeps <- which(baseline$profile == "Chimney sweeps")
  effects <- copy_results$ames$characteristics$table
  hvac <- which(effects$profile == ALL_EXPERTS & effects$effect == "profession_hvac")
  sweep <- which(effects$profile == ALL_EXPERTS & effects$effect == "profession_sweep")
  stopifnot(length(sweeps) >= 2, length(hvac) == length(sweeps),
            length(sweep) == length(sweeps))
  baseline$n_experts[sweeps] <- planted_n
  baseline$probability[sweeps[1]] <- 0.77712
  baseline$se[sweeps[1]] <- 0.03312
  effects$n_experts[hvac] <- planted_n
  effects$ame[hvac[1]] <- 0.65432
  effects$se[hvac[1]] <- 0.01111
  effects$n_experts[sweep] <- NA
  effects$ame[sweep[1]] <- 0.54321
  effects$se[sweep[1]] <- 0.02222
  copy_results$ames$characteristics$baseline <- baseline
  copy_results$ames$characteristics$table <- effects
  saveRDS(copy_results, copy_file)

  # 4. An extreme answer, one that no count can reach: 98,765.4 seconds on one
  # vignette
  answers_file <- copies[[file.path(CLEAN_DATA_DIR, "answers.rds")]]
  answers <- readRDS(answers_file)
  answers$vig_time[1] <- 98765.4
  saveRDS(answers, answers_file)

  # 5. Sections 6 and 13: a cell of arm nofw that one expert alone fills, a
  # value of the profession against an option other than the heat pump, so
  # that the coefficient of that value and option rests on that expert
  cells_file <- copies[[file.path(MODELS_DIR, "nofw", "cells.rds")]]
  cells <- readRDS(cells_file)
  alone_row <- which(cells$characteristic == "profession" &
                       cells$value == "HVAC installers" &
                       cells$option == "Keine Empfehlung")
  stopifnot(length(alone_row) == 1)
  cells$experts_choosing[alone_row] <- 1
  # And a thin cell at a base value, the private households as the main
  # customers x the gas or oil heating, which section 6 must print as the base,
  # as the term of the main customers is 1 at the other value (2026-12-06)
  base_row <- which(cells$characteristic == "main_customers" &
                      is.na(cells$term) &
                      cells$option == "Gas- oder Ölheizung")
  stopifnot(length(base_row) == 1)
  cells$experts_choosing[base_row] <- 7
  saveRDS(cells, cells_file)

  # 6. Section 19: in each arm, the interval of share (a) of one option, Model 2
  # against Model 1, made unbounded, as 09 saves it where Model 1's variance
  # cannot be told from 0. It must print "[unbounded]", and how far its draws
  # lie from the estimate must still print as a number, as the check script
  # reads the draws' standard deviation from its saved column, not from the
  # interval.
  explained_file <- copies[[file.path(RESULTS_DIR, "explained.rds")]]
  explained_copy <- readRDS(explained_file)
  planted_19 <- tibble()
  for (arm_name in ARMS) {
    row <- which(explained_copy$explained$arm == arm_name &
                   explained_copy$explained$comparison == "house_main" &
                   explained_copy$explained$measure == "share_residual" &
                   explained_copy$explained$technology_2 == REFERENCE_OPTION &
                   explained_copy$explained$technology_1 != NONE_OPTION &
                   is.finite(explained_copy$explained$ci_low))[1]
    stopifnot(!is.na(row))
    explained_copy$explained$ci_low[row] <- -Inf
    explained_copy$explained$ci_high[row] <- Inf
    planted_19 <- bind_rows(planted_19, explained_copy$explained[row, ])
    # And one bounded row of the noise part with fewer than 2.5% of its draws
    # on one side of the estimate, marked d (17.5 (b)), which the synthetic
    # data never have: the list of the marked rows must not be stuck without
    # it. The row just made unbounded is marked too: it prints "[unbounded]"
    # and must not be listed, as only rows whose interval is shown are marked.
    one_sided_row <- which(explained_copy$explained$arm == arm_name &
                             explained_copy$explained$comparison == "house_facts" &
                             explained_copy$explained$measure == "noise_part" &
                             is.finite(explained_copy$explained$ci_low))[1]
    stopifnot(!is.na(one_sided_row))
    explained_copy$explained$one_sided[one_sided_row] <- TRUE
    explained_copy$explained$one_sided[row] <- TRUE
    # And one bounded row of (a) less its noise whose interval covered 85.3% in
    # the coverage check, marked c (17.4 (b)), as the synthetic data mark such
    # rows in arm nofw only
    low_row <- which(explained_copy$explained$arm == arm_name &
                       explained_copy$explained$comparison == "without_yd" &
                       explained_copy$explained$measure == "share_adjusted" &
                       is.finite(explained_copy$explained$ci_low))[1]
    stopifnot(!is.na(low_row))
    explained_copy$explained$low_coverage[low_row] <- TRUE
    explained_copy$explained$coverage[low_row] <- 0.853
  }
  # Section 15: in each arm, the p after Holm of the jackknife's first test set
  # to 1e-100. setup.R turns scientific notation off, so the check script must
  # format a p itself, or this one prints with a hundred digits.
  for (arm_name in ARMS) {
    row <- which(explained_copy$tests$arm == arm_name &
                   explained_copy$tests$variance == "jackknife")[1]
    stopifnot(!is.na(row))
    explained_copy$tests$p_holm[row] <- 1e-100
  }
  # And in arm nofw, two coefficients of Model 2 that 09 saved as held up by one
  # expert alone, which the synthetic data never have: section 19 must warn that
  # the jackknife has no variance there, so that the noise share leaves their
  # noise out (r-reviewer, 2026-12-15 and 2026-12-23)
  if (!without_check_145) {
    stopifnot(!any(explained_copy$support$nofw$alone))
    explained_copy$support$nofw$alone[1:2] <- TRUE
  }
  # The check of 14.5 (Max, 2026-12-06) taken out, where asked: sections 18
  # and 19 must say that it was not computed, never print a 0 (project profile)
  if (without_check_145) {
    explained_copy$sandwich_check <- NULL
    # And Model 2's experts at their characteristics: in arm fw none, as in a
    # file of 09 from before 15 December, which section 19 must call not
    # computed; in arm nofw no box with the residual taste at its median, as in
    # a file from 15 December to the morning of 23 December (Max, 2026-12-23),
    # for which section 19 must ask for 09 again
    stopifnot(any(str_starts(explained_copy$expert_spread$measure, "median_")))
    explained_copy$expert_spread <- explained_copy$expert_spread %>%
      filter(arm != "fw", !str_starts(measure, "median_"))
    stopifnot(nrow(explained_copy$expert_spread) > 0)
    spread_file <- copies[[file.path(RESULTS_DIR, "spread.rds")]]
    # And, as a file of 09 from before 2026-12-25, no bar on the experts per
    # parameter and no verdict on the comparisons, for which section 19b must
    # ask for 09 again and flag no comparison
    stopifnot(!is.null(explained_copy$robustness$min_experts_per_parameter))
    explained_copy$robustness$min_experts_per_parameter <- NULL
    explained_copy$robustness$fits <- explained_copy$robustness$fits %>%
      select(-shown, -parameters_smaller, -parameters_larger)
    spread_copy <- readRDS(spread_file)
    spread_copy$sandwich_check <- NULL
    # And, as a file of 08 from before 9 December, no shares at the reference
    # house, which section 18 must call not computed
    spread_copy$measures <- spread_copy$measures %>%
      filter(!measure %in% c("share_average_reference", "share_median_reference",
                             "share_difference_reference"))
    saveRDS(spread_copy, spread_file)
  }
  saveRDS(explained_copy, explained_file)
  # Section 18: a difference of the shares with the median taste of 1.23e-7 in
  # arm fw, the size it takes for an option whose taste's variance is near 0,
  # which must print in scientific notation (rule of 2026-12-06; r-reviewer of
  # 2026-12-07)
  spread_plant_file <- copies[[file.path(RESULTS_DIR, "spread.rds")]]
  spread_plant <- readRDS(spread_plant_file)
  row <- which(spread_plant$measures$arm == "fw" & spread_plant$measures$model == "house" &
                 spread_plant$measures$measure == "share_difference")[1]
  stopifnot(!is.na(row))
  spread_plant$measures$estimate[row] <- PLANTED_SHARE_DIFFERENCE
  saveRDS(spread_plant, spread_plant_file)
  # Section 14: in the check of the element of L that few experts carry, a move
  # of 1.23456e-12 standard errors and a gain of the likelihood of 1e-100, the
  # smallest sizes the real data could reach: both must print in scientific
  # notation (rule of 2026-12-06)
  thin_file <- copies[[file.path(MODELS_DIR, THIN_CHECK$arm, THIN_CHECK$fit,
                                 "thin_check.rds")]]
  thin_copy <- readRDS(thin_file)
  thin_copy$checks$element_step[1] <- 1.23456e-12
  thin_copy$checks$log_likelihood_gain[1] <- 1e-100
  # And a state of the code that no run records, which the head line must show
  thin_copy$code_state <- list(git_commit = "abc1234", git_clean = TRUE)
  # And maxima whose column of L was turned back to the estimate's signs, one
  # left out one at a time and the maximum without all at once, which the
  # check file must count (Max, 2026-12-08, Q7 (a)); the synthetic data turn
  # none, so a count stuck at 0 would fail
  thin_copy$checks$columns_turned <- 0
  thin_copy$checks$columns_turned[1] <- 1
  thin_copy$together$columns_turned <- 1
  saveRDS(thin_copy, thin_file)
  # In fw's Model 2, a change of the standard errors of the tastes of 12.3%,
  # which must print as above the bar of 10% (14.9; 17.6 (ii) (b)), a branch
  # the synthetic data never reach
  jackknife_file <- copies[[file.path(MODELS_DIR, THIN_CHECK$arm, THIN_CHECK$fit,
                                      "jackknife.rds")]]
  jackknife_copy <- readRDS(jackknife_file)
  stopifnot(!is.null(jackknife_copy$change),
            jackknife_copy$change$largest_change_coefficients < 0.123)
  jackknife_copy$change$largest_change_tastes <- 0.123
  jackknife_copy$change$largest_se_change <- 0.123
  saveRDS(jackknife_copy, jackknife_file)
  # In nofw's Model 1, a maximum of the check of the Newton step that did not
  # converge, which the head line must count
  newton_file <- copies[[file.path(MODELS_DIR, NEWTON_CHECK$arm, "house",
                                   "newton_check.rds")]]
  newton_copy <- readRDS(newton_file)
  stopifnot(all(newton_copy$checks$converged))
  newton_copy$checks$converged[1] <- FALSE
  # And the fingerprint of a jackknife of another run, as a run of 06 that
  # stopped between the check and the jackknife leaves it: the check file must
  # say that these maxima are not those in the jackknife (r-reviewer,
  # 2026-12-06)
  newton_copy$jackknife_fingerprint <- "a jackknife of another run"
  # And a maximum whose column of L was turned back to the estimate's signs,
  # which the head line must count (Max, 2026-12-08, Q7 (a))
  newton_copy$checks$columns_turned <- 0
  newton_copy$checks$columns_turned[2] <- 1
  saveRDS(newton_copy, newton_file)
  # In nofw's Model 2, a check saved before the columns turned were counted:
  # its head line must say so, never print 0 (project profile)
  newton_main_file <- copies[[file.path(MODELS_DIR, NEWTON_CHECK$arm, "main",
                                        "newton_check.rds")]]
  newton_main <- readRDS(newton_main_file)
  newton_main$checks$columns_turned <- NULL
  saveRDS(newton_main, newton_main_file)

  # 7. The check script on the copy. It takes its folders from config.R, which
  # reads EES_SYNTHETIC_DIR when the script sources R_paper/setup.R; setup.R
  # again afterwards gives back the folders of the synthetic run. Sys.setenv():
  # sets an environment variable for this R session.
  Sys.setenv(EES_SYNTHETIC_DIR = copy_dir)
  check_env <- new.env()
  source(file.path("R_paper", "check_results.R"), encoding = "UTF-8",
         local = check_env)
  check_file <- CHECK_FILE
  Sys.setenv(EES_SYNTHETIC_DIR = synthetic_dir)
  source(file.path("R_paper", "setup.R"))
  stopifnot(startsWith(check_file, copy_dir))

  list(printed = readLines(check_file, encoding = "UTF-8"), check_file = check_file,
       copy_dir = copy_dir, answers = answers, n_options = length(sweeps),
       planted_19 = planted_19, experts_shown = check_env$experts_shown)
}

#' The lines of section `number` of a check file, of arm `arm_name` or, NA, of
#' the part before the arms or after them
section_lines <- function(printed, number, arm_name = NA) {
  from <- 0
  if (!is.na(arm_name)) {
    from <- which(str_detect(printed, paste0("^=+ arm ", arm_name, " =+$")))
  }
  headings <- which(str_detect(printed, paste0("^-- ", number, "\\. ")))
  heading <- headings[headings > from][1]
  ends <- which(str_detect(printed, "^-- |^=+ "))
  end <- ends[ends > heading][1]
  if (is.na(end)) {
    end <- length(printed) + 1
  }
  if (is.na(heading) || end <= heading + 1) {
    return(character(0))
  }
  printed[seq(heading + 1, end - 1)]
}

#' Which of `numbers` appear in the text as numbers of their own: not inside a
#' longer number, and not as the whole part of a decimal
numbers_found <- function(text, numbers) {
  found <- character(0)
  for (number in numbers) {
    # str_replace_all(): every match replaced, here "." by "\\."
    escaped <- str_replace_all(number, fixed("."), "\\.")
    if (str_detect(text, paste0("(?<![0-9.])", escaped, "(?![0-9]|\\.[0-9])"))) {
      found <- c(found, number)
    }
  }
  found
}

#' Which of `texts` appear in the text as they are
texts_found <- function(text, texts) {
  found <- character(0)
  for (planted in texts) {
    # fixed(): the text as it is, not as a pattern
    if (str_detect(text, fixed(planted))) {
      found <- c(found, planted)
    }
  }
  found
}

outcomes <- logical(0)

# 1. Groups of fewer than MIN_N experts ----------------------------------------
planted_n <- MIN_N - 3
run <- check_file_with_plants(file.path(synthetic_dir, "test_check_results_7"),
                              planted_n)
printed <- run$printed
file_text <- paste(printed, collapse = "\n")
cat("\nThe planted groups of", planted_n, "experts, and what may not print:\n")
section_4 <- section_lines(printed, "4")
for (row_name in c("gas", "age", "hdd")) {
  outcomes <- c(outcomes, check(
    paste0("4: the mean and quartiles of ", row_name, " over ", planted_n,
           " answers print as ", masked),
    any(str_detect(section_4, paste0("^ *", row_name, " +", planted_n,
                                     "( +", masked, "){3} *$")))
  ))
}
outcomes <- c(outcomes, check(
  paste0("4: the arm's mean of the age that fills a blank in nofw prints as ", masked),
  any(section_4 == paste0("      nofw, age: ", masked))
))
outcomes <- c(outcomes, check(
  paste0("4: the arm's mean of the log price of gas that fills a blank price in nofw ",
         "prints as ", masked, ", and its planted value nowhere"),
  any(section_4 == paste0("      nofw, log_price_gas: ", masked)) &&
    length(numbers_found(file_text, PLANTED_PRICE_FILL)) == 0
))
found_4 <- numbers_found(file_text, PLANTED_SECTION_4)
outcomes <- c(outcomes, check(
  "4: none of the planted means and quartiles is in the file",
  length(found_4) == 0
))
section_17 <- section_lines(printed, "17", "nofw")
outcomes <- c(outcomes, check(
  paste0("17: the probability of the chimney sweeps prints as ", masked, " in each option"),
  any(str_detect(section_17, paste0("^ *Chimney sweeps +", planted_n, "( +", masked,
                                    "){", run$n_options, "} *$")))
))
outcomes <- c(outcomes, check(
  paste0("17: the effect of being an HVAC installer prints as ", masked, " in each option"),
  any(str_detect(section_17, paste0("^ *profession_hvac +", planted_n, "( +", masked,
                                    "){", run$n_options, "} *$")))
))
outcomes <- c(outcomes, check(
  paste0("17: an effect without a count of its experts prints as ", masked, " in each option"),
  any(str_detect(section_17, paste0("^ *profession_sweep +NA( +", masked,
                                    "){", run$n_options, "} *$")))
))
found_17 <- texts_found(file_text, c(PLANTED_SECTION_17, PLANTED_NO_COUNT))
outcomes <- c(outcomes, check(
  "17: neither planted probability nor effect is in the file",
  length(found_17) == 0
))
outcomes <- c(outcomes, check(
  "the extreme answer (98,765.4 seconds) is not in the file",
  length(texts_found(file_text, c("98765", "98,765"))) == 0
))
ids_found <- texts_found(file_text, unique(as.character(run$answers$resp_uid)))
outcomes <- c(outcomes, check("no respondent ID is in the file", length(ids_found) == 0))

# 2. What must print -----------------------------------------------------------
cat("\nThe sections and the counters:\n")
heading_counts <- integer(0)
for (number in 1:20) {
  heading_counts[number] <- sum(str_detect(printed, paste0("^-- ", number, "\\. ")))
}
expected_headings <- c(rep(1, 5), rep(length(ARMS), 14), 1)
outcomes <- c(outcomes, check(
  "every section prints: 1 to 5 and 20 once, 6 to 19 once per arm",
  identical(as.integer(heading_counts), as.integer(expected_headings))
))
outcomes <- c(outcomes, check(
  "and 14b, 14c, 14d and 19b once per arm",
  sum(str_detect(printed, "^-- 14b\\. ")) == length(ARMS) &&
    sum(str_detect(printed, "^-- 14c\\. ")) == length(ARMS) &&
    sum(str_detect(printed, "^-- 14d\\. ")) == length(ARMS) &&
    sum(str_detect(printed, "^-- 19b\\. ")) == length(ARMS)
))
# Section 22, the check of the draws: the copy holds no replicates of
# 11_replicate_draws.R, so it gives no verdict, which is no failure;
# tests/test_replicate_draws.R checks what it prints with them
outcomes <- c(outcomes, check(
  "and 22 once, without a verdict, as the copy holds no replicates",
  sum(str_detect(printed, "^-- 22\\. ")) == 1 &&
    paste0("   No verdict (decisions 27.5.2): no arm has replicates of the fits on the ",
           "drive") %in% printed
))
# What guarded() and section() print when a part fails, a warning or a message
# (R_paper/functions/text_summary.R); "could not be read:" followed by a number
# is section 2's count of unread values, not a failure
went_wrong <- paste0("could not be (shown|counted|summarised):|",
                     "could not be read: [^0-9]|^ *Warning:|^ *Message:")
outcomes <- c(outcomes, check(
  "no section failed, nothing could not be read or counted, no warning or message",
  !any(str_detect(printed, went_wrong))
))
# Section 15: the p planted at 1e-100 prints as such in each arm, and no number
# of the section runs to 15 digits, as it would in fixed notation
p_readable <- TRUE
for (arm_name in ARMS) {
  lines_15 <- section_lines(printed, 15, arm_name)
  p_readable <- p_readable &&
    any(str_detect(lines_15, "(?<![0-9.])1e-100(?![0-9])")) &&
    !any(str_detect(lines_15, "[0-9]{15,}"))
}
outcomes <- c(outcomes, check(
  "15: a p of 1e-100 prints as 1e-100 in each arm, no number with 15 digits or more",
  p_readable
))

# Every count the file prints, against a value counted here: from the answers
# and the sample where the count describes them, and from the file a script
# saved where it is a count that script made (the flow of 02, the cells of 06,
# the jackknife, the Newton check, the reference values)
cat("\nThe counts, against values counted here:\n")

#' The path of a file of the first copy, at the same place below it as below
#' the synthetic folder
in_copy <- function(path) {
  file.path(run$copy_dir, substring(path, nchar(synthetic_dir) + 2))
}

#' The lines of a section without the blank ones and the spaces at their ends
section_text <- function(printed, number, arm_name = NA) {
  lines <- str_trim(section_lines(printed, number, arm_name), side = "right")
  lines[lines != ""]
}

#' The rows of a printed table that a pattern matches: one row per line, one
#' column per bracket of the pattern. str_match(): the parts of a text that the
#' brackets of a pattern catch.
matched_rows <- function(lines, pattern) {
  parts <- str_match(lines, pattern)
  parts[!is.na(parts[, 1]), , drop = FALSE]
}

#' A number as the check file prints a small one (formatC(format = "g")),
#' written out here rather than taken from the check script
small_text <- function(x, digits) {
  trimws(formatC(x, format = "g", digits = digits))
}

#' The words the check file must print for the state of the code of a saved
#' check, written out here rather than taken from the check script
state_words <- function(state) {
  if (is.null(state)) {
    return("code not recorded")
  }
  clean_words <- "unknown"
  if (isTRUE(state$git_clean)) {
    clean_words <- "as committed"
  }
  if (isFALSE(state$git_clean)) {
    clean_words <- "changed"
  }
  paste0("code at git ", state$git_commit, ", ", clean_words)
}

answers <- run$answers
sample <- readRDS(file.path(CLEAN_DATA_DIR, "sample.rds"))
reference_values <- readRDS(in_copy(file.path(CLEAN_DATA_DIR, "reference_values.rds")))
experts_of_arm <- c()
answers_of_arm <- c()
for (arm_name in ARMS) {
  experts_of_arm[arm_name] <- n_distinct(answers$resp_uid[answers$arm == arm_name])
  answers_of_arm[arm_name] <- sum(answers$arm == arm_name)
}

# Section 1: the flow as 02 saved it, its last line the experts of the answers;
# the sample by arm and profession, and by answered vignettes, counted here
sample_flow <- readRDS(in_copy(file.path(REPORT_DIR, "sample_flow.rds")))
flow <- sample_flow$flow
expected_1 <- paste("   Written", sample_flow$date)
for (i in seq_len(nrow(flow))) {
  line <- paste0("   ", flow$step[i], ": ", format(flow$n[i], big.mark = ","))
  if (i > 1) {
    line <- paste0(line, " | fewer than the line above by: ",
                   format(flow$lost[i], big.mark = ","))
  }
  expected_1 <- c(expected_1, line)
}
expected_1 <- c(expected_1, "   The sample by arm and profession:")
for (arm_name in ARMS) {
  for (group in EXPERT_GROUPS) {
    n_group <- n_distinct(answers$resp_uid[answers$arm == arm_name &
                                             answers$expert_group == group])
    expected_1 <- c(expected_1, paste0("      ", arm_name, ", ", group, ": ",
                                       format(n_group, big.mark = ",")))
  }
}
expected_1 <- c(expected_1, "   Experts by the number of vignettes they answered:")
per_expert <- answers %>%
  count(arm, resp_uid, name = "n_answered")
for (arm_name in ARMS) {
  of_arm <- per_expert$n_answered[per_expert$arm == arm_name]
  for (n_answered in sort(unique(of_arm))) {
    expected_1 <- c(expected_1, paste0("      ", arm_name, ", ", n_answered, " answered: ",
                                       format(sum(of_arm == n_answered), big.mark = ",")))
  }
}
expected_1 <- c(expected_1, paste0("   Experts whose state is that of their NUTS 3 ",
                                   "code, not that of the lookup of postcodes: ",
                                   format(sample_flow$n_state_moved, big.mark = ",")))
# The answers above the bound on the households advised (Max, 2026-12-18),
# counted here on the sample of the run, which the check script does not read;
# the simulator plants two
expected_1 <- c(expected_1, paste0("   Answers to Q10a above ",
                                   formatC(HOUSEHOLDS_MAX, format = "d", big.mark = ","),
                                   " households, which count as not stated (Max, ",
                                   "2026-12-18), by arm and profession:"))
run_sample <- readRDS(file.path(CLEAN_DATA_DIR, "sample.rds"))
is_above_bound <- coalesce(as.numeric(run_sample$adv_households) > HOUSEHOLDS_MAX, FALSE)
for (arm_name in ARMS) {
  for (group in EXPERT_GROUPS) {
    n_above <- sum(is_above_bound & run_sample$arm == arm_name &
                     run_sample$expert_group %in% group)
    expected_1 <- c(expected_1, paste0("      ", arm_name, ", ", group, ": ",
                                       format(n_above, big.mark = ",")))
  }
}
# The stated prices outside the cleaning's bounds, a factor of 4 around the
# median since 2026-12-24 (Max), per fuel of the models, counted here on the
# sample of the run from the cleaning's columns; the simulator plants prices of
# gas that only the narrower bounds hit
expected_1 <- c(expected_1, paste0("   Stated prices outside the cleaning's bounds, which ",
                                   "count as not stated, by fuel, arm and profession ",
                                   "(newly: inside the bounds of a factor of 5 that held ",
                                   "until 2026-12-24):"))
n_newly <- 0
for (fuel in unique(FUEL_OF_OPTION)) {
  treatment <- run_sample[[paste0("price_", fuel, "_treatment")]]
  newly_unusable <- run_sample[[paste0("price_", fuel, "_newly_unusable")]]
  for (arm_name in ARMS) {
    for (group in EXPERT_GROUPS) {
      of_group <- run_sample$arm == arm_name & run_sample$expert_group %in% group
      expected_1 <- c(expected_1, paste0(
        "      ", fuel, ", ", arm_name, ", ", group, ": stated ",
        format(sum(treatment[of_group] != "blank"), big.mark = ","), ", not usable ",
        format(sum(treatment[of_group] == "not usable"), big.mark = ","), ", newly ",
        format(sum(newly_unusable[of_group]), big.mark = ",")
      ))
      n_newly <- n_newly + sum(newly_unusable[of_group])
    }
  }
}
# The complete cases, the sample of house_complete and main_complete, as 02
# saved them (test_pipeline.R counts them by hand); below, sections 7 and 12
# compare them with the experts of those fits
expected_1 <- c(expected_1, paste0("   Experts without a blank in any question behind a ",
                                   "term of Model 2 (the complete cases, a robustness ",
                                   "check of how a blank is filled; Max, 2026-12-24), by ",
                                   "arm and profession:"))
complete_cases <- sample_flow$complete_cases
complete_of_arm <- c()
for (arm_name in ARMS) {
  for (group in EXPERT_GROUPS) {
    row <- which(complete_cases$arm == arm_name & complete_cases$expert_group == group)
    stopifnot(length(row) == 1)
    expected_1 <- c(expected_1, paste0("      ", arm_name, ", ", group, ": ",
                                       format(complete_cases$complete[row], big.mark = ","),
                                       " of ",
                                       format(complete_cases$experts[row], big.mark = ",")))
  }
  complete_of_arm[arm_name] <- sum(complete_cases$complete[complete_cases$arm == arm_name])
}
printed_1 <- section_text(printed, "1")
outcomes <- c(outcomes, check(
  paste0("1: the flow, the sample by arm and profession and by answered vignettes, ",
         "the answers above the bound on the households (", sum(is_above_bound),
         "), the stated prices outside the bounds (newly: ", n_newly,
         ") and the complete cases (", sum(complete_of_arm), ")"),
  length(printed_1) == length(expected_1) && setequal(printed_1, expected_1) &&
    flow$n[nrow(flow)] == n_distinct(answers$resp_uid) && sum(is_above_bound) > 0 &&
    n_newly > 0 && all(complete_of_arm >= MIN_N) &&
    all(complete_of_arm < experts_of_arm[names(complete_of_arm)])
))

# Section 3: the arm's experts in the sample, counted here; the completers of
# the arm as the reference values hold them
rows_3 <- matched_rows(section_text(printed, "3"), paste0(
  "^ *\\S+ +\\S+ +(\\S+) +.+? +(TRUE|FALSE|NA) +(fw|nofw) +([0-9]+) +\\S+ +",
  "([0-9]+) +\\S+ +(TRUE|FALSE|NA)$"))
availability <- reference_values$availability
row_of <- match(paste(rows_3[, 2], rows_3[, 4]),
                paste(availability$variable, availability$arm))
# The households advised (Q10a, since 2026-12-14) count among the experts whom
# Q2 routed to it, as 02 saved them, fewer than the arm's experts
is_households_row <- rows_3[, 2] == "log_households"
outcomes <- c(outcomes, check(
  paste0("3: completers and experts in the sample in all ", nrow(rows_3), " rows, ",
         "those of the households advised among the experts asked"),
  nrow(rows_3) >= 10 && !anyNA(row_of) &&
    all(as.numeric(rows_3[, 5]) == availability$completers[row_of]) &&
    all(as.numeric(rows_3[!is_households_row, 6]) ==
          experts_of_arm[rows_3[!is_households_row, 4]]) &&
    sum(is_households_row) == length(ARMS) &&
    all(as.numeric(rows_3[is_households_row, 6]) ==
          availability$in_sample[row_of[is_households_row]]) &&
    all(as.numeric(rows_3[is_households_row, 6]) <
          experts_of_arm[rows_3[is_households_row, 4]])
))

# Section 4: the experts of the sample, counted here; the answers behind each
# reference value, as saved (the gas price, the age and the degree days are
# the planted ones)
section_4 <- section_text(printed, "4")
experts_4 <- str_match(section_4[1], "experts: ([0-9,]+) \\(fw ([0-9,]+), nofw ([0-9,]+)\\)")
expected_n <- setNames(reference_values$prices$n, reference_values$prices$fuel)
expected_n[["hdd"]] <- reference_values$hdd$n
for (variable in names(reference_values$covariates)) {
  expected_n[[variable]] <- reference_values$covariates[[variable]]$n
}
rows_4 <- matched_rows(section_4, "^ *([a-z_]+) +([0-9]+) ")
rows_4 <- rows_4[rows_4[, 2] %in% names(expected_n), , drop = FALSE]
outcomes <- c(outcomes, check(
  paste0("4: the experts of the sample, and the answers behind ", nrow(rows_4),
         " reference values"),
  identical(as.numeric(str_remove_all(experts_4[1, 2:4], ",")),
            as.numeric(c(sum(experts_of_arm), experts_of_arm[["fw"]],
                         experts_of_arm[["nofw"]]))) &&
    nrow(rows_4) == length(expected_n) &&
    all(as.numeric(rows_4[, 3]) == expected_n[rows_4[, 2]])
))

# Whether each fit on the complete cases lies below the bar on the experts per
# parameter (MIN_EXPERTS_PER_PARAMETER in config.R), computed in the loop below
# and judged after it: the synthetic run has to reach both verdicts
below_bar_14d <- logical(0)
for (arm_name in ARMS) {
  est_dir <- file.path(MODELS_DIR, arm_name)
  # The fits of the arm, as the copy has them
  fits <- list()
  for (fit_folder in list.dirs(in_copy(est_dir), recursive = FALSE)) {
    if (file.exists(file.path(fit_folder, "results.rds"))) {
      fits[[basename(fit_folder)]] <- readRDS(file.path(fit_folder, "results.rds"))
    }
  }
  answers_arm <- answers %>%
    filter(arm == arm_name)
  # The fits on the complete cases (Max, 2026-12-24) stand on part of the arm's
  # experts: those without a blank, as is_complete_case() names them on the
  # sample of the run (test_pipeline.R checks it by hand, and section 1 above
  # their number against 02's). Their names are written out here.
  fits_on_complete <- c("house_complete", "main_complete")
  fits_of_all <- setdiff(names(fits), fits_on_complete)
  sample_of_arm <- run_sample %>%
    filter(arm == arm_name)
  complete_ids <- sample_of_arm$resp_uid[is_complete_case(sample_of_arm, arm_name)]
  experts_of_fit <- c()
  answers_of_fit <- c()
  for (fit_name in names(fits)) {
    experts_of_fit[fit_name] <- experts_of_arm[[arm_name]]
    answers_of_fit[fit_name] <- answers_of_arm[[arm_name]]
    if (fit_name %in% fits_on_complete) {
      experts_of_fit[fit_name] <- length(complete_ids)
      answers_of_fit[fit_name] <- sum(answers_arm$resp_uid %in% complete_ids)
    }
  }
  stopifnot(all(fits_on_complete %in% names(fits)),
            length(complete_ids) == complete_of_arm[[arm_name]])

  # Section 6: the counts of the cells, as 06 saved them in cells.rds
  cells_arm <- readRDS(in_copy(file.path(est_dir, "cells.rds")))
  thin_cells <- cells_arm %>%
    filter(experts_choosing < MIN_N)
  expected_6 <- paste0("   Cells: ", nrow(cells_arm), "; with fewer than ", MIN_N,
                       " experts choosing: ", nrow(thin_cells), "; with one: ",
                       sum(cells_arm$experts_choosing == 1), "; empty: ",
                       sum(cells_arm$experts_choosing == 0))
  # Each thin cell names the term that is 1 at its value, as "(term = 1)" since
  # 2026-12-07, or the base, but a 0/1 term with one coefficient, whose term is
  # its name
  for (i in seq_len(nrow(thin_cells))) {
    side <- ""
    if (is.na(thin_cells$term[i])) {
      side <- " (the base)"
    } else if (thin_cells$term[i] != thin_cells$characteristic[i]) {
      side <- paste0(" (", thin_cells$term[i], " = 1)")
    }
    expected_6 <- c(expected_6, paste0(
      "      ", thin_cells$characteristic[i], " = ", thin_cells$value[i], side,
      " x ", thin_cells$option[i], ": ", thin_cells$experts_choosing[i], " of ",
      thin_cells$experts[i], " experts with the value"
    ))
  }
  printed_6 <- section_text(printed, "6", arm_name)
  outcomes <- c(outcomes, check(
    paste0("6, ", arm_name, ": the cells, thin, with one and empty, and each thin cell"),
    length(printed_6) == length(expected_6) && all(printed_6 == expected_6)
  ))
  if (arm_name == "nofw") {
    outcomes <- c(outcomes, check(
      "6, nofw: the planted thin cell at the base of the main customers prints as the base",
      any(grepl("main_customers = 1 (the base) x Gas- oder Ölheizung: 7 of", printed_6,
                fixed = TRUE))
    ))
  }

  # Section 7: experts, answers and coefficients of each fit
  rows_7 <- matched_rows(section_text(printed, "7", arm_name),
                         "^ *(\\S+) +([0-9]+) +([0-9]+) +(TRUE|FALSE) +([0-9]+) ")
  rows_7 <- rows_7[rows_7[, 2] %in% names(fits), , drop = FALSE]
  parameters <- c()
  for (fit_name in rows_7[, 2]) {
    parameters[fit_name] <- length(fits[[fit_name]]$coefficients)
  }
  # same_experts: every fit stands on the experts of the sample now, the fits
  # on the complete cases on the complete cases of it (the code of who they are
  # that 02 saves in sample_flow.rds)
  outcomes <- c(outcomes, check(
    paste0("7, ", arm_name, ": experts, answers and coefficients of each of the ",
           length(fits), " fits, those on the complete cases with ", length(complete_ids),
           " experts, and each on the experts of the sample now"),
    nrow(rows_7) == length(fits) &&
      all(as.numeric(rows_7[, 3]) == experts_of_fit[rows_7[, 2]]) &&
      all(as.numeric(rows_7[, 4]) == answers_of_fit[rows_7[, 2]]) &&
      all(rows_7[, 5] == "TRUE") &&
      all(as.numeric(rows_7[, 6]) == parameters[rows_7[, 2]])
  ))

  # Section 7: each fit against the fits it nests (FIT_NESTS; decisions 34.3
  # (i)), one row per pair: the added coefficients, counted here, and the gain
  # across the two fits' own log-likelihoods, computed here. Without
  # nesting.rds (a run of 06 before 9 December, on plain draws) the gain on one
  # likelihood is that gain, the draws "same", with the line that says so.
  lines_7 <- section_text(printed, "7", arm_name)
  rows_nesting <- matched_rows(lines_7, paste0("^ *(\\S+) +(\\S+) +([0-9]+) +(same|own proposals) ",
                                               "+(-?[0-9.]+) +(-?[0-9.]+)"))
  nesting_saved <- file.exists(in_copy(file.path(MODELS_DIR, arm_name, "nesting.rds")))
  pairs_here <- tibble()
  for (larger in names(FIT_NESTS)) {
    for (smaller in FIT_NESTS[[larger]]) {
      pairs_here <- bind_rows(pairs_here, tibble(
        pair = paste(smaller, larger),
        added = length(fits[[larger]]$coefficients) - length(fits[[smaller]]$coefficients),
        gain_across = fits[[larger]]$fit$log_likelihood - fits[[smaller]]$fit$log_likelihood
      ))
    }
  }
  printed_pairs <- paste(rows_nesting[, 2], rows_nesting[, 3])
  in_here <- match(printed_pairs, pairs_here$pair)
  outcomes <- c(outcomes, check(
    paste0("7, ", arm_name, ": the ", nrow(pairs_here), " pairs of a fit and a fit it nests, ",
           "their added coefficients counted here and the gain across their own ",
           "log-likelihoods computed here, none below",
           if (nesting_saved) "" else "; without nesting.rds, on plain draws, said so"),
    nrow(rows_nesting) == nrow(pairs_here) && !any(is.na(in_here)) &&
      setequal(printed_pairs, pairs_here$pair) &&
      all(as.numeric(rows_nesting[, 4]) == pairs_here$added[in_here]) &&
      all(abs(as.numeric(rows_nesting[, 7]) - round(pairs_here$gain_across[in_here], 2)) < 0.006) &&
      !any(str_detect(lines_7, "BELOW THE FIT IT NESTS")) &&
      (nesting_saved || (
        any(startsWith(lines_7, "   No nesting.rds (a run of 06 before 9 December)")) &&
          all(rows_nesting[, 5] == "same") &&
          all(as.numeric(rows_nesting[, 6]) == as.numeric(rows_nesting[, 7]))))
  ))

  # Section 8: the answers per option and their share, counted here
  rows_8 <- matched_rows(section_text(printed, "8", arm_name),
                         "^ *(.+?) +([0-9]+) +([0-9.]+)$")
  expected_8 <- answers_arm %>%
    count(option, name = "answers") %>%
    mutate(pct = round(100 * answers / sum(answers), 1))
  row_of <- match(rows_8[, 2], expected_8$option)
  outcomes <- c(outcomes, check(
    paste0("8, ", arm_name, ": the answers per option and their share"),
    nrow(rows_8) == nrow(expected_8) && !anyNA(row_of) &&
      all(as.numeric(rows_8[, 3]) == expected_8$answers[row_of]) &&
      all(abs(as.numeric(rows_8[, 4]) - expected_8$pct[row_of]) < 1e-9)
  ))

  # Section 12: the experts of each jackknife, counted here; the experts whose
  # H - H_g is not positive definite, as 06 saved them
  rows_12 <- matched_rows(section_text(printed, "12", arm_name), paste0(
    "^ *(\\S+) +(TRUE|FALSE) +([0-9]+) +\\S+ +([0-9]+) +([0-9]+) +([0-9]+) "))
  not_positive <- c()
  replaced <- c()
  not_converged <- c()
  for (fit_name in rows_12[, 2]) {
    jackknife_copy <- readRDS(in_copy(file.path(est_dir, fit_name, "jackknife.rds")))
    not_positive[fit_name] <- jackknife_copy$not_positive_definite
    replaced[fit_name] <- jackknife_copy$replaced
    not_converged[fit_name] <- jackknife_copy$not_converged
  }
  outcomes <- c(outcomes, check(
    paste0("12, ", arm_name, ": the experts of each jackknife, those whose true maxima ",
           "replace their steps, the maxima not converged, and those whose H - H_g ",
           "is not positive definite"),
    nrow(rows_12) == length(fits) &&
      all(as.numeric(rows_12[, 4]) == experts_of_fit[rows_12[, 2]]) &&
      all(as.numeric(rows_12[, 5]) == replaced[rows_12[, 2]]) &&
      all(as.numeric(rows_12[, 6]) == not_converged[rows_12[, 2]]) &&
      all(as.numeric(rows_12[, 7]) == not_positive[rows_12[, 2]]) &&
      sum(replaced) > 0
  ))

  # Section 13: per fit, its coefficients, those on fewer than MIN_N experts and
  # those held up by one expert alone (coefficient_cells(), which
  # test_model_measures.R checks by hand); in nofw, the planted cell holds up
  # the one coefficient of HVAC installers x no recommendation in each fit
  # with the profession. The four robustness fits are left out, with the note
  # that says why, as 06 counts the cells of cells.rds on the data and the terms
  # of Models 1 and 2 (r-reviewer, 2026-12-06, for main_band)
  mixers_arm <- option_mixers(answers_arm)
  rows_13 <- matched_rows(section_text(printed, "13", arm_name), paste0(
    "^   (\\S+): ([0-9]+) coefficients; on fewer than ", MIN_N,
    " experts: ([0-9]+); held up by one expert alone: ([0-9]+)$"))
  expected_13 <- tibble()
  for (fit_name in rows_13[, 2]) {
    support <- coefficient_cells(fits[[fit_name]], cells_arm, mixers_arm)
    has_profession <- "is_hvac:Keine Empfehlung" %in% names(fits[[fit_name]]$coefficients)
    expected_13 <- bind_rows(expected_13, tibble(
      fit = fit_name, coefficients = length(fits[[fit_name]]$coefficients),
      thin = sum(support$fewest < MIN_N), alone = sum(support$alone),
      planted = as.numeric(arm_name == "nofw" && has_profession)
    ))
  }
  outcomes <- c(outcomes, check(
    paste0("13, ", arm_name, ": per fit its coefficients, those on fewer than ", MIN_N,
           " experts and those held up alone"),
    setequal(rows_13[, 2], setdiff(names(fits), c("main_band", "main_dummies",
                                                  fits_on_complete))) &&
      all(c("main_band", "main_dummies") %in% names(fits)) &&
      # str_squish(): the note's lines joined, whatever its line breaks
      str_detect(str_squish(paste(section_text(printed, "13", arm_name), collapse = " ")),
                 fixed(paste("main_band is not counted here, nor are main_dummies,",
                             "house_complete and main_complete"))) &&
      all(as.numeric(rows_13[, 3]) == expected_13$coefficients) &&
      all(as.numeric(rows_13[, 4]) == expected_13$thin) &&
      all(as.numeric(rows_13[, 5]) == expected_13$alone) &&
      all(expected_13$alone == expected_13$planted)
  ))
  # The table under each fit's line: its coefficients on fewer than MIN_N
  # experts as coefficient_cells() gives them, in the order printed, with the
  # cells each compares, 4, 2 or 0 as the note says (r-reviewer, 2026-12-07)
  section_13 <- section_text(printed, "13", arm_name)
  fit_lines_13 <- which(str_detect(section_13, paste0(
    "^   \\S+: [0-9]+ coefficients; on fewer than ", MIN_N, " experts: ")))
  note_line_13 <- which(str_detect(section_13, "^   fewest: the smallest count"))[1]
  tables_13 <- length(fit_lines_13) == nrow(rows_13) && !is.na(note_line_13)
  table_rows_seen <- 0
  for (k in seq_along(fit_lines_13)) {
    fit_name <- rows_13[k, 2]
    end <- c(fit_lines_13[-1], note_line_13)[k]
    table_lines <- section_13[fit_lines_13[k] + seq_len(max(0, end - fit_lines_13[k] - 1))]
    # str_match(): the parts of a row; the parameter may hold spaces
    table_rows <- str_match(table_lines, "^\\s*(.+?)\\s+([0-9]+)\\s+([0-9]+)\\s+(TRUE|FALSE)$")
    table_rows <- table_rows[!is.na(table_rows[, 1]), , drop = FALSE]
    table_rows_seen <- table_rows_seen + nrow(table_rows)
    expected_rows <- coefficient_cells(fits[[fit_name]], cells_arm, mixers_arm) %>%
      filter(fewest < MIN_N) %>%
      arrange(fewest, parameter)
    tables_13 <- tables_13 &&
      nrow(table_rows) == nrow(expected_rows) &&
      all(table_rows[, 2] == expected_rows$parameter) &&
      all(as.numeric(table_rows[, 3]) == expected_rows$fewest) &&
      all(as.numeric(table_rows[, 4]) == expected_rows$cells) &&
      all(as.logical(table_rows[, 5]) == expected_rows$alone) &&
      all(expected_rows$cells %in% c(0, 2, 4))
  }
  outcomes <- c(outcomes, check(
    paste0("13, ", arm_name, ": under each fit, its coefficients on fewer than ", MIN_N,
           " experts, their counts and cells (", table_rows_seen, " rows)"),
    tables_13 && (arm_name != "nofw" || table_rows_seen > 0)
  ))

  # Section 14, the check of the Newton step (15.3 (c)), in arm nofw: per fit,
  # the head line's counts of each kind of expert and of the maxima that did
  # not converge (one planted in Model 1), and the state of the code; each row
  # as 06 saved it (kind, rank, iterations, the coefficient of the largest
  # gap); the gaps by kind, counted here from the saved rows. In the other arm,
  # the line that says where it runs.
  section_14 <- section_text(printed, "14", arm_name)
  if (arm_name == NEWTON_CHECK$arm) {
    fit_lines <- which(str_detect(section_14, "^   [a-z_]+, computed .+ drawn at random, of "))
    same_14 <- length(fit_lines) == length(NEWTON_CHECK$fits)
    head_14 <- same_14
    kinds_14 <- same_14
    masked_14 <- FALSE
    shown_14 <- FALSE
    in_jackknife_14 <- same_14
    for (k in seq_along(fit_lines)) {
      fit_name <- str_match(section_14[fit_lines[k]], "^   ([a-z_]+), computed ")[, 2]
      end <- c(fit_lines[-1], length(section_14) + 1)[k]
      lines_of_fit <- section_14[fit_lines[k]:(end - 1)]
      saved_check <- readRDS(in_copy(file.path(est_dir, fit_name, "newton_check.rds")))
      saved <- saved_check$checks
      head_parts <- str_match(section_14[fit_lines[k]], paste0(
        "^   [a-z_]+, computed \\S+ in [0-9.]+ minutes, (.+?): ([0-9]+) experts? of the ",
        "thin cells, ([0-9]+) with the largest moves, ([0-9]+) drawn at random, of ",
        "([0-9,]+); not converged: ([0-9]+); with a column of L turned back: (.+)$"))
      # The maxima turned back (Q7 (a)), counted here from the saved rows; a
      # check saved before reads as not recorded
      expected_turned <- "not recorded (the check predates 8 December)"
      if ("columns_turned" %in% names(saved)) {
        expected_turned <- as.character(sum(saved$columns_turned > 0))
      }
      head_14 <- head_14 && !is.na(head_parts[1, 1]) &&
        head_parts[1, 2] == state_words(saved_check$code_state) &&
        as.numeric(head_parts[1, 3]) == sum(saved$kind == "thin cell") &&
        as.numeric(head_parts[1, 4]) == sum(saved$kind == "largest move") &&
        as.numeric(head_parts[1, 5]) == sum(saved$kind == "drawn at random") &&
        as.numeric(str_remove_all(head_parts[1, 6], ",")) == experts_of_arm[[arm_name]] &&
        as.numeric(head_parts[1, 7]) == sum(!saved$converged) &&
        head_parts[1, 8] == expected_turned
      rows_14 <- matched_rows(lines_of_fit, paste0(
        "^ *(thin cell|largest move|drawn at random) +([0-9]+) +(TRUE|FALSE) +([0-9]+) +",
        "\\S+ +\\S+ +(.+?) +\\S+$"))
      same_14 <- same_14 && nrow(rows_14) == nrow(saved) &&
        all(rows_14[, 2] == saved$kind) &&
        all(as.numeric(rows_14[, 3]) == saved$rank) &&
        all(rows_14[, 4] == as.character(saved$converged)) &&
        all(as.numeric(rows_14[, 5]) == saved$iterations) &&
        all(rows_14[, 6] == saved$largest_parameter)
      # A median over fewer than MIN_N experts prints as "<10", and no largest
      # gap prints (r-reviewer, 2026-12-07)
      by_kind <- saved %>%
        group_by(kind) %>%
        summarise(experts = n(), median = median(largest_difference),
                  above = sum(largest_difference > 0.1))
      expected_median <- formatC(by_kind$median, format = "f", digits = 3)
      expected_median[by_kind$experts < MIN_N] <- paste0("<", MIN_N)
      masked_14 <- masked_14 || any(by_kind$experts < MIN_N)
      shown_14 <- shown_14 || any(by_kind$experts >= MIN_N)
      rows_kind <- matched_rows(lines_of_fit, paste0(
        "^ *(thin cell|largest move|drawn at random) +([0-9]+) +(<", MIN_N, "|[0-9.]+) +",
        "([0-9]+)$"))
      row_of_kind <- match(rows_kind[, 2], by_kind$kind)
      kinds_14 <- kinds_14 && nrow(rows_kind) == nrow(by_kind) && !anyNA(row_of_kind) &&
        all(as.numeric(rows_kind[, 3]) == by_kind$experts[row_of_kind]) &&
        all(rows_kind[, 4] == expected_median[row_of_kind]) &&
        all(as.numeric(rows_kind[, 5]) == by_kind$above[row_of_kind]) &&
        !any(str_detect(lines_of_fit, "^ +kind +experts +largest"))
      # Model 1's check has the planted fingerprint of another jackknife
      in_jackknife_line <- lines_of_fit[str_detect(
        lines_of_fit, "^   These maxima are those in the jackknife of 07 to 09: ")]
      expected_word <- "yes"
      if (fit_name == "house") {
        expected_word <- paste0("NO: the check and the jackknife are of different runs; ",
                                "run 06 ", arm_name, " again")
      }
      in_jackknife_14 <- in_jackknife_14 && length(in_jackknife_line) == 1 &&
        in_jackknife_line == paste0("   These maxima are those in the jackknife of 07 ",
                                    "to 09: ", expected_word)
    }
    house_check <- readRDS(in_copy(file.path(est_dir, "house", "newton_check.rds")))$checks
    outcomes <- c(outcomes, check(
      paste0("14, ", arm_name, ": per fit the experts of each kind, the planted maximum ",
             "that did not converge, the planted maximum turned back (Model 1) and the ",
             "check saved before that count (Model 2, not recorded), and the state of ",
             "the code"),
      head_14 && length(fit_lines) == 2 && sum(!house_check$converged) == 1 &&
        sum(house_check$columns_turned > 0) == 1 &&
        any(str_detect(section_14, paste0(
          "^   house, computed .+; with a column of L turned back: 1$"))) &&
        any(str_detect(section_14, paste0(
          "^   main, computed .+; with a column of L turned back: not recorded \\(the ",
          "check predates 8 December\\)$")))
    ))
    outcomes <- c(outcomes, check(
      paste0("14, ", arm_name, ": each expert's kind, rank, convergence, iterations and the ",
             "coefficient of the largest gap, as 06 saved them"),
      same_14
    ))
    outcomes <- c(outcomes, check(
      paste0("14, ", arm_name, ": the gaps by kind, counted here from the saved rows; a ",
             "median over fewer than ", MIN_N, " experts prints as <", MIN_N, ", one over ",
             MIN_N, " or more as its value, and no largest gap prints"),
      kinds_14 && masked_14 && shown_14
    ))
    outcomes <- c(outcomes, check(
      paste0("14, ", arm_name, ": Model 2's maxima are those in its jackknife, and ",
             "Model 1's, planted of another jackknife, are not"),
      in_jackknife_14
    ))
  } else {
    outcomes <- c(outcomes, check(
      paste0("14, ", arm_name, ": the check of the Newton step runs in arm ",
             NEWTON_CHECK$arm, " only"),
      any(section_14 == paste0("   No check of the Newton step for the experts of the thin ",
                               "cells: it runs in arm ", NEWTON_CHECK$arm,
                               " only (15.3 (c))"))
    ))
  }

  # Section 14, per fit whose jackknife holds true maxima (17.6 (ii) (b)): the
  # experts replaced and the maxima that did not converge, the verdict's two
  # numbers and its word, the elements of L apart, and the five largest
  # changes of each kind, from the jackknife 06 saved. In fw's Model 2 a change
  # of the tastes of 12.3% is planted, which must print as above 10%.
  verdict_lines <- which(str_detect(section_14, "^   [a-z_]+: the true maxima of "))
  with_change <- c()
  for (fit_name in names(fits)) {
    jackknife_copy <- readRDS(in_copy(file.path(est_dir, fit_name, "jackknife.rds")))
    if (!is.null(jackknife_copy$change)) {
      with_change <- c(with_change, fit_name)
    }
  }
  verdict_14 <- length(verdict_lines) == length(with_change) && length(with_change) > 0
  largest_14 <- verdict_14
  for (k in seq_along(verdict_lines)) {
    fit_name <- str_match(section_14[verdict_lines[k]], "^   ([a-z_]+): ")[, 2]
    end <- c(verdict_lines[-1], length(section_14) + 1)[k]
    lines_of_fit <- section_14[verdict_lines[k]:(end - 1)]
    jackknife_copy <- readRDS(in_copy(file.path(est_dir, fit_name, "jackknife.rds")))
    change <- jackknife_copy$change
    verdict <- str_match(section_14[verdict_lines[k]], paste0(
      "^   [a-z_]+: the true maxima of ([0-9,]+) experts? replace their steps in the ",
      "jackknife of 07 to 09 \\(([0-9]+) not converged keep theirs\\); the standard ",
      "errors of the coefficients without the elements of L change by at most ",
      "([0-9.]+)%, those of the standard deviations and correlations of the tastes by ",
      "at most ([0-9.]+)%: (within 10%|ABOVE 10%)"))
    expected_word <- if_else(change$largest_se_change > 0.1, "ABOVE 10%", "within 10%")
    L_line <- matched_rows(lines_of_fit,
                           "^   Apart from the verdict, the elements of L: at most ([0-9.]+)%$")
    verdict_14 <- verdict_14 && fit_name %in% with_change && !is.na(verdict[1, 1]) &&
      as.numeric(verdict[1, 2]) == jackknife_copy$replaced &&
      as.numeric(verdict[1, 3]) == jackknife_copy$not_converged &&
      as.numeric(verdict[1, 4]) == round(100 * change$largest_change_coefficients, 1) &&
      as.numeric(verdict[1, 5]) == round(100 * change$largest_change_tastes, 1) &&
      verdict[1, 6] == expected_word && nrow(L_line) == 1 &&
      as.numeric(L_line[1, 2]) == round(100 * change$largest_change_L, 1)
    # The five largest of each kind, counted here from the saved ratios
    ratios <- bind_rows(
      tibble(kind = if_else(unname(change$is_L), "element of L", "coefficient"),
             parameter = names(change$se_ratio),
             change_pct = round(100 * (unname(change$se_ratio) - 1), 1)),
      tibble(kind = "taste", parameter = names(change$taste_se_ratio),
             change_pct = round(100 * (unname(change$taste_se_ratio) - 1), 1))
    )
    expected_largest <- tibble()
    for (kind_name in c("coefficient", "taste", "element of L")) {
      expected_largest <- bind_rows(expected_largest, ratios %>%
                                      filter(kind == kind_name) %>%
                                      arrange(desc(abs(change_pct))) %>%
                                      head(5))
    }
    rows_largest <- matched_rows(lines_of_fit, paste0(
      "^ *(coefficient|taste|element of L) +(.+?) +(-?[0-9.]+)( +([0-9]+|NA))?$"))
    largest_14 <- largest_14 && nrow(rows_largest) == nrow(expected_largest) &&
      all(rows_largest[, 2] == expected_largest$kind) &&
      all(rows_largest[, 3] == expected_largest$parameter) &&
      all(as.numeric(rows_largest[, 4]) == expected_largest$change_pct)
  }
  outcomes <- c(outcomes, check(
    paste0("14, ", arm_name, ": per fit with true maxima (", paste(with_change, collapse = ", "),
           "), the experts replaced, the verdict and its word, and L apart"),
    verdict_14 && (arm_name != "fw" ||
                     any(str_detect(section_14, "^   main: .+ by at most 12\\.3%: ABOVE 10%")))
  ))
  outcomes <- c(outcomes, check(
    paste0("14, ", arm_name, ": the five largest changes of each kind, counted from the ",
           "saved ratios"),
    largest_14
  ))

  # Section 14, the check of the element of L that few experts carry (15.7
  # (b), 17.6 (i)): in its arm, the experts of the arm, counted here; the
  # effective experts with the steps and the maxima, and the maximum without
  # all of them, as 06 saved them; the experts left out, their ranks and
  # iterations and the counts of their prices, as 06 saved them; the counts of
  # the prices in the arm, counted here from the sample and the cleaning's
  # medians; the planted move and gain in scientific notation. In the other
  # arm, the line that says where it runs.
  if (arm_name == THIN_CHECK$arm) {
    thin <- readRDS(in_copy(file.path(est_dir, THIN_CHECK$fit, "thin_check.rds")))
    # The state of the code, planted in the copy (abc1234, as committed)
    state_line <- matched_rows(section_14, paste0(
      "^   ", THIN_CHECK$fit, ", computed \\S+ in [0-9.]+ minutes, (.+?): chol\\..+, ",
      "estimate \\S+$"))
    effective_line <- matched_rows(section_14, paste0(
      "^   Effectively carried, \\(sum of the moves\\^2\\)\\^2 / sum of the moves\\^4, of ",
      "([0-9,]+) experts: the element by (\\S+) with the steps and (\\S+) with the ",
      "maxima; the variance of the taste for .+ by (\\S+) and (\\S+) \\(the notes"))
    together_line <- matched_rows(section_14, paste0(
      "^   Without all those left out, at once \\(converged: (TRUE|FALSE), scaled gradient ",
      "(\\S+)\\): the element moves by (\\S+) standard errors \\(the sum of their moves ",
      "one at a time: (\\S+) with the steps, (\\S+) with the maxima\\); the variance by ",
      "(\\S+) \\((\\S+), (\\S+)\\)$"))
    left_line <- matched_rows(section_14, paste0(
      "^   Left out one at a time: ([0-9,]+) experts?, carrying [0-9.]+% of its ",
      "jackknife variance with their steps and [0-9.]+% with their maxima \\(as many ",
      "as carry ([0-9]+)%, at most ([0-9,]+)\\)$"))
    # The fuels by their labels, as the check file names them
    prices_line <- matched_rows(section_14, paste0(
      "^   The prices of ", paste(tolower(FUEL_LABELS[thin$fuels]), collapse = " and "),
      " that those left out stated \\(([0-9,]+) experts?\\), and the arm \\(([0-9,]+) ",
      "experts?\\):$"))
    rows_thin <- matched_rows(section_14,
                              "^ *([0-9]+) +([0-9.]+) +(TRUE|FALSE) +([0-9]+) +")
    rows_prices <- matched_rows(section_14, paste0(
      "^ *(.+?) +(price blank|price not usable|price outside the band|expected ",
      "change blank) +([0-9]+) +([0-9]+) +([0-9.]+)$"))
    # The prices in the arm, counted here: a usable price outside the band, and
    # an expected change that is not one of the five answers
    sample_arm <- sample %>%
      filter(arm == arm_name)
    price_rule <- readRDS(file.path(REPORT_DIR, "price_rule.rds"))$rule
    expected_prices <- tibble()
    for (fuel_name in thin$fuels) {
      price <- sample_arm[[paste0("price_", fuel_name, "_kwh")]]
      treatment <- sample_arm[[paste0("price_", fuel_name, "_treatment")]]
      median_fuel <- price_rule$median[price_rule$fuel == fuel_name]
      # The counts before tibble(), in which a later argument would read the
      # column `fuel` rather than the loop's value
      counts_of_fuel <- c(sum(treatment == "blank"), sum(treatment == "not usable"),
                          sum(!is.na(price) & (price < median_fuel / thin$band |
                                                 price > median_fuel * thin$band)),
                          sum(!sample_arm[[paste0("pexp_", fuel_name)]] %in%
                                names(EXPECTATION_CATEGORY)))
      expected_prices <- bind_rows(expected_prices, tibble(
        fuel = fuel_name,
        kind = c("price blank", "price not usable", "price outside the band",
                 "expected change blank"),
        arm = counts_of_fuel
      ))
    }
    expected_prices <- expected_prices %>%
      left_join(thin$counts %>% select(fuel, kind, left_out = chosen),
                by = c("fuel", "kind"), relationship = "one-to-one")
    row_of <- match(paste(rows_prices[, 2], rows_prices[, 3]),
                    paste(FUEL_LABELS[expected_prices$fuel], expected_prices$kind))
    together <- thin$together
    outcomes <- c(outcomes, check(
      paste0("14, ", arm_name, ": the maxima of the check of the element are those in ",
             "the jackknife of ", THIN_CHECK$fit),
      sum(section_14 == paste0("   These maxima are those in the jackknife of 07 to 09: ",
                               "yes")) == 1
    ))
    outcomes <- c(outcomes, check(
      paste0("14, ", arm_name, ": the experts of the arm, counted here, and those left ",
             "out and the most, as 06 saved them"),
      nrow(effective_line) == 1 && nrow(left_line) == 1 && nrow(prices_line) == 1 &&
        as.numeric(str_remove_all(effective_line[1, 2], ",")) == experts_of_arm[[arm_name]] &&
        nrow(sample_arm) == experts_of_arm[[arm_name]] &&
        as.numeric(left_line[1, 2]) == thin$n_chosen &&
        as.numeric(left_line[1, 3]) == 100 * thin$share &&
        as.numeric(left_line[1, 4]) == thin$max_experts &&
        as.numeric(prices_line[1, 2]) == thin$n_chosen &&
        as.numeric(str_remove_all(prices_line[1, 3], ",")) == experts_of_arm[[arm_name]]
    ))
    outcomes <- c(outcomes, check(
      paste0("14, ", arm_name, ": the effective experts with the steps and the maxima, and ",
             "the maximum without all of them, as 06 saved them (17.6 (i), (iii))"),
      nrow(together_line) == 1 &&
        all(effective_line[1, 3:6] ==
              small_text(c(thin$effective_element[["steps"]],
                             thin$effective_element[["maxima"]],
                             thin$effective_variance[["steps"]],
                             thin$effective_variance[["maxima"]]), 3)) &&
        together_line[1, 2] == as.character(together$converged) &&
        all(together_line[1, 4:9] ==
              small_text(c(together$element_move, together$element_sum_steps,
                             together$element_sum_maxima, together$variance_move,
                             together$variance_sum_steps, together$variance_sum_maxima), 3))
    ))
    # The maxima turned back to the estimate's signs of L (Q7 (a)), as planted:
    # one of those left out one at a time, and the maximum without all at once
    turned_line <- matched_rows(section_14, paste0(
      "^   Maxima with a column of L turned back to the estimate's signs: ([0-9]+) of ",
      "the ([0-9]+) one at a time; without all at once: (turned|not turned)$"))
    outcomes <- c(outcomes, check(
      paste0("14, ", arm_name, ": the maxima turned back to the estimate's signs of L, ",
             "as planted (1 of ", nrow(thin$checks), " one at a time; together turned)"),
      nrow(turned_line) == 1 && sum(thin$checks$columns_turned > 0) == 1 &&
        as.numeric(turned_line[1, 2]) == 1 &&
        as.numeric(turned_line[1, 3]) == nrow(thin$checks) &&
        turned_line[1, 4] == "turned"
    ))
    outcomes <- c(outcomes, check(
      paste0("14, ", arm_name, ": the rank and the iterations of each of the ",
             nrow(thin$checks), " maxima, as 06 saved them"),
      nrow(rows_thin) == thin$n_chosen && nrow(thin$checks) == thin$n_chosen &&
        all(as.numeric(rows_thin[, 2]) == thin$checks$rank) &&
        all(as.numeric(rows_thin[, 5]) == thin$checks$iterations)
    ))
    outcomes <- c(outcomes, check(
      paste0("14, ", arm_name, ": the ", nrow(expected_prices), " counts of the stated ",
             "prices, of those left out as 06 saved them and of the arm counted here"),
      nrow(rows_prices) == nrow(expected_prices) && nrow(expected_prices) == 8 &&
        !anyNA(row_of) &&
        all(as.numeric(rows_prices[, 4]) == expected_prices$left_out[row_of]) &&
        all(as.numeric(rows_prices[, 5]) == expected_prices$arm[row_of]) &&
        all(as.numeric(rows_prices[, 6]) ==
              round(100 * expected_prices$arm[row_of] / experts_of_arm[[arm_name]], 1))
    ))
    outcomes <- c(outcomes, check(
      paste0("14, ", arm_name, ": the planted move of 1.23456e-12 and gain of 1e-100 ",
             "print in scientific notation"),
      length(texts_found(paste(section_14, collapse = "\n"),
                         c(" 1.23e-12 ", " 1.00e-100"))) == 2
    ))
    outcomes <- c(outcomes, check(
      paste0("14, ", arm_name, ": the state of the code of the check, as planted (",
             state_words(thin$code_state), ")"),
      nrow(state_line) == 1 && state_line[1, 2] == state_words(thin$code_state) &&
        state_words(thin$code_state) == "code at git abc1234, as committed"
    ))
    # One expert left out prints as "1 expert", a case the synthetic run does
    # not reach, as it leaves out eight (20.4)
    outcomes <- c(outcomes, check(
      paste0("14, ", arm_name, ": a count of one expert prints as \"1 expert\", others ",
             "as \"experts\""),
      run$experts_shown(1) == "1 expert" && run$experts_shown(8) == "8 experts" &&
        run$experts_shown(1887) == "1,887 experts"
    ))
  } else {
    outcomes <- c(outcomes, check(
      paste0("14, ", arm_name, ": the check of the element of L that few experts carry ",
             "runs in arm ", THIN_CHECK$arm, " only"),
      any(section_14 == paste0("   No check of an element of L that few experts carry: ",
                               "it runs in arm ", THIN_CHECK$arm, " only (15.7)"))
    ))
  }

  # Section 14b: the stated prices that the band counts as not stated, per
  # fuel, counted here from the sample and the cleaning's medians; Model 2's
  # and main_band's coefficients side by side, one row per coefficient, and the
  # change in Model 2's jackknife standard errors, from the jackknives saved
  section_14b <- section_text(printed, "14b", arm_name)
  band <- readRDS(in_copy(file.path(est_dir, "main_band", "band.rds")))
  band_head <- matched_rows(section_14b, paste0(
    "^   The stated prices that the band of a factor of (\\S+) counts as not stated, ",
    "of ([0-9,]+) experts:$"))
  rows_band <- matched_rows(section_14b, "^ *(.+?) +([0-9]+) +([0-9]+) +([0-9]+)$")
  price_rule <- readRDS(file.path(REPORT_DIR, "price_rule.rds"))$rule
  sample_arm <- sample %>%
    filter(arm == arm_name)
  expected_band <- tibble()
  for (fuel_name in ARM_FUELS[[arm_name]]) {
    price <- sample_arm[[paste0("price_", fuel_name, "_kwh")]]
    median_fuel <- price_rule$median[price_rule$fuel == fuel_name]
    counts_of_fuel <- c(sum(!is.na(price)), sum(price < median_fuel / PRICE_BAND, na.rm = TRUE),
                        sum(price > median_fuel * PRICE_BAND, na.rm = TRUE))
    expected_band <- bind_rows(expected_band, tibble(
      label = FUEL_LABELS[[fuel_name]], stated = counts_of_fuel[1],
      below = counts_of_fuel[2], above = counts_of_fuel[3]
    ))
  }
  row_of_band <- match(rows_band[, 2], expected_band$label)
  jackknife_main <- readRDS(in_copy(file.path(est_dir, "main", "jackknife.rds")))$se
  jackknife_band <- readRDS(in_copy(file.path(est_dir, "main_band", "jackknife.rds")))$se
  # A z of NA or Inf would print as such, so the pattern allows it
  rows_side <- matched_rows(section_14b, paste0(
    "^ *(.+?) +(-?[0-9.]+ \\((-?[0-9.]+|NA|NaN|-?Inf)\\)) +",
    "(-?[0-9.]+ \\((-?[0-9.]+|NA|NaN|-?Inf)\\)) +(-?[0-9.]+|NA|NaN|-?Inf)$"))
  expected_side <- jackknife_main %>%
    select(parameter, estimate_main = estimate, se_main = se_jackknife) %>%
    left_join(jackknife_band %>%
                select(parameter, estimate_band = estimate),
              by = "parameter", relationship = "one-to-one") %>%
    mutate(change = formatC((estimate_band - estimate_main) / se_main, format = "f",
                            digits = 2))
  row_of_side <- match(rows_side[, 2], expected_side$parameter)
  outcomes <- c(outcomes, check(
    paste0("14b, ", arm_name, ": the stated prices per fuel and those outside the band, ",
           "counted here (", paste0(expected_band$label, " ", expected_band$below, "/",
                                    expected_band$above, collapse = ", "), ")"),
    nrow(band_head) == 1 && band_head[1, 2] == small_text(PRICE_BAND, 3) &&
      as.numeric(str_remove_all(band_head[1, 3], ",")) == experts_of_arm[[arm_name]] &&
      band$n_experts == experts_of_arm[[arm_name]] &&
      nrow(rows_band) == nrow(expected_band) && !anyNA(row_of_band) &&
      all(as.numeric(rows_band[, 3]) == expected_band$stated[row_of_band]) &&
      all(as.numeric(rows_band[, 4]) == expected_band$below[row_of_band]) &&
      all(as.numeric(rows_band[, 5]) == expected_band$above[row_of_band])
  ))
  outcomes <- c(outcomes, check(
    paste0("14b, ", arm_name, ": each of Model 2's ", nrow(expected_side), " coefficients ",
           "once, with the change in its jackknife standard errors"),
    nrow(rows_side) == nrow(expected_side) && !anyNA(row_of_side) &&
      !anyDuplicated(row_of_side) &&
      all(rows_side[, 7] == expected_side$change[row_of_side])
  ))

  # Section 14d, the robustness fits of how a blank is treated (Max,
  # 2026-12-24), each next to the fit it is compared with: its experts and
  # coefficients, counted here; its thin cells, as 06 saved them beside it;
  # its coefficients common to all options, each once, and the ten that change
  # most, with the change in the other fit's jackknife standard errors and the
  # ratio of the standard errors, from the jackknives saved; and the two
  # medians over the coefficients that both fits have, computed here; all
  # without the elements of L, whose columns' signs the likelihood does not
  # identify, so that none of them may be among the rows
  section_14d <- section_text(printed, "14d", arm_name)
  compared_with <- c(main_dummies = "main", house_complete = "house",
                     main_complete = "main")
  head_lines_14d <- which(str_detect(section_14d, paste0(
    "^   (", paste(names(compared_with), collapse = "|"), ") \\(")))
  note_line_14d <- which(str_detect(section_14d, "^   fit, base: the robustness fit"))[1]
  two_decimals <- function(x) formatC(x, format = "f", digits = 2)
  shown_14d <- length(head_lines_14d) == length(compared_with) && !is.na(note_line_14d) &&
    !any(str_detect(section_14d, fixed("is not shown")))
  heads_14d <- shown_14d
  cells_14d <- shown_14d
  tables_14d <- shown_14d
  medians_14d <- shown_14d
  bars_14d <- shown_14d
  for (k in seq_along(head_lines_14d)) {
    if (!shown_14d) {
      next
    }
    fit_name <- names(compared_with)[k]
    base_name <- compared_with[[fit_name]]
    end <- c(head_lines_14d[-1], note_line_14d)[k]
    lines_of_fit <- section_14d[head_lines_14d[k]:(end - 1)]
    info <- readRDS(in_copy(file.path(est_dir, fit_name, "robustness.rds")))
    # The head line: the experts and coefficients of both fits, and whether
    # the two stand on the same answers
    words_same <- " (other experts, so the two are not comparable)"
    if (!fit_name %in% fits_on_complete) {
      words_same <- " (the same answers)"
    }
    head_parts <- str_match(lines_of_fit[1], paste0(
      "^   ", fit_name, " \\(.+\\): ([0-9,]+) experts, ([0-9]+) parameters, ",
      "log-likelihood -?[0-9.]+; ", base_name, ": ([0-9,]+) experts, ([0-9]+) ",
      "parameters, log-likelihood -?[0-9.]+(.*)$"))
    heads_14d <- heads_14d && !is.na(head_parts[1, 1]) &&
      as.numeric(str_remove_all(head_parts[1, 2], ",")) == experts_of_fit[[fit_name]] &&
      as.numeric(head_parts[1, 3]) == length(fits[[fit_name]]$coefficients) &&
      as.numeric(str_remove_all(head_parts[1, 4], ",")) == experts_of_fit[[base_name]] &&
      as.numeric(head_parts[1, 5]) == length(fits[[base_name]]$coefficients) &&
      head_parts[1, 6] == words_same && info$n_experts == experts_of_fit[[fit_name]]
    # A fit on the complete cases, a subsample of the experts: its experts per
    # parameter, computed here, against the bar of config.R, each fit on its
    # own; whether the table shows the comparison is 09's verdict, in section
    # 19b. No such line for a fit on all experts
    bar_line <- matched_rows(lines_of_fit, paste0(
      "^   Experts per parameter: ([0-9.]+) \\| (BELOW|at or above) the bar of ",
      MIN_EXPERTS_PER_PARAMETER, " for a fit on a subsample of the experts \\(whether ",
      "tab_blank_robustness shows its comparison: section 19b\\)$"))
    if (fit_name %in% fits_on_complete) {
      per_parameter <- experts_of_fit[[fit_name]] / length(fits[[fit_name]]$coefficients)
      below_bar_14d[paste(arm_name, fit_name)] <- per_parameter < MIN_EXPERTS_PER_PARAMETER
      bars_14d <- bars_14d && nrow(bar_line) == 1 &&
        bar_line[1, 2] == two_decimals(per_parameter) &&
        (bar_line[1, 3] == "BELOW") == (per_parameter < MIN_EXPERTS_PER_PARAMETER)
    } else {
      bars_14d <- bars_14d && nrow(bar_line) == 0
    }
    # Its cells, where 06 counted them for the fit (the terms or the experts
    # are not the models')
    cells_line <- matched_rows(lines_of_fit, paste0(
      "^   Its cells \\(as section 6\\): ([0-9]+); with fewer than ", MIN_N,
      " experts choosing: ([0-9]+); with one: ([0-9]+)$"))
    if (is.null(info$cells)) {
      cells_14d <- cells_14d && nrow(cells_line) == 0
    } else {
      cells_14d <- cells_14d && nrow(cells_line) == 1 &&
        as.numeric(cells_line[1, 2]) == nrow(info$cells) &&
        as.numeric(cells_line[1, 3]) == sum(info$cells$experts_choosing < MIN_N) &&
        as.numeric(cells_line[1, 4]) == sum(info$cells$experts_choosing == 1)
    }
    # Side by side, from the two jackknives: a coefficient that only one of the
    # fits has prints "." for the other, and has no change
    jackknife_fit <- readRDS(in_copy(file.path(est_dir, fit_name, "jackknife.rds")))$se
    jackknife_base <- readRDS(in_copy(file.path(est_dir, base_name, "jackknife.rds")))$se
    expected_side <- jackknife_fit %>%
      select(parameter, estimate_fit = estimate, se_fit = se_jackknife) %>%
      full_join(jackknife_base %>%
                  select(parameter, estimate_base = estimate, se_base = se_jackknife),
                by = "parameter", relationship = "one-to-one") %>%
      filter(!str_detect(parameter, "^chol\\.")) %>%
      mutate(change = (estimate_fit - estimate_base) / se_base,
             ratio = se_fit / se_base,
             change_text = if_else(is.na(change), ".", two_decimals(change)),
             ratio_text = if_else(is.na(ratio), ".", two_decimals(ratio)))
    # A coefficient common to all options has no option in its name, so no ":"
    common_here <- names(fits[[fit_name]]$coefficients)
    common_here <- common_here[!str_detect(common_here, fixed(":"))]
    ten_line <- which(str_detect(lines_of_fit, "^   The ten coefficients that change most"))
    side_pattern <- paste0(
      "^ *(.+?) +(\\.|-?[0-9.]+ \\((?:-?[0-9.]+|NA|NaN|-?Inf)\\)) +",
      "(\\.|-?[0-9.]+ \\((?:-?[0-9.]+|NA|NaN|-?Inf)\\)) +(\\.|-?[0-9.]+) +(\\.|[0-9.]+)$")
    if (length(ten_line) != 1) {
      tables_14d <- FALSE
      medians_14d <- FALSE
      next
    }
    rows_common <- matched_rows(lines_of_fit[seq_len(ten_line - 1)][-1], side_pattern)
    rows_ten <- matched_rows(lines_of_fit[-seq_len(ten_line)], side_pattern)
    row_of_common <- match(rows_common[, 2], expected_side$parameter)
    row_of_ten <- match(rows_ten[, 2], expected_side$parameter)
    both <- expected_side %>%
      filter(!is.na(change))
    largest_changes <- sort(abs(both$change), decreasing = TRUE)[seq_len(min(10, nrow(both)))]
    tables_14d <- tables_14d &&
      setequal(rows_common[, 2], common_here) && !anyDuplicated(rows_common[, 2]) &&
      !anyNA(row_of_common) &&
      all(rows_common[, 5] == expected_side$change_text[row_of_common]) &&
      all(rows_common[, 6] == expected_side$ratio_text[row_of_common]) &&
      nrow(rows_ten) == length(largest_changes) && !anyNA(row_of_ten) &&
      all(rows_ten[, 5] == expected_side$change_text[row_of_ten]) &&
      all(rows_ten[, 6] == expected_side$ratio_text[row_of_ten]) &&
      # the ten printed are the ten largest changes, largest first
      isTRUE(all.equal(abs(expected_side$change[row_of_ten]), largest_changes))
    median_parts <- str_match(lines_of_fit[ten_line], paste0(
      "of ([0-9]+) that both fits have \\(median of the absolute change: ([0-9.]+); ",
      "median of se_ratio: ([0-9.]+)\\):$"))
    medians_14d <- medians_14d && !is.na(median_parts[1, 1]) &&
      as.numeric(median_parts[1, 2]) == nrow(both) &&
      median_parts[1, 3] == two_decimals(median(abs(both$change))) &&
      median_parts[1, 4] == two_decimals(median(both$ratio))
  }
  # main_dummies has a dummy per fuel for a blank price and one for a blank
  # expected change that Model 2 has not, each a row of the first table with "."
  # for Model 2; the fits on the complete cases have the terms of their models
  dummies_here <- setdiff(names(fits$main_dummies$coefficients), names(fits$main$coefficients))
  section_squished <- str_squish(section_14d)
  dummies_shown <- TRUE
  for (dummy in dummies_here) {
    dummies_shown <- dummies_shown &&
      sum(str_detect(section_squished, paste0("^", dummy, " -?[0-9.]+ \\(.+\\) \\. \\. \\.$"))) == 1
  }
  outcomes <- c(outcomes, check(
    paste0("14d, ", arm_name, ": the three robustness fits of a blank, each with the ",
           "experts and coefficients of both fits counted here (the complete cases: ",
           length(complete_ids), " experts)"),
    heads_14d
  ))
  outcomes <- c(outcomes, check(
    paste0("14d, ", arm_name, ": the experts per parameter of each fit on the complete ",
           "cases, computed here, against the bar of ", MIN_EXPERTS_PER_PARAMETER,
           "; no such line for main_dummies"),
    bars_14d
  ))
  outcomes <- c(outcomes, check(
    paste0("14d, ", arm_name, ": the cells of each fit as 06 saved them beside it"),
    cells_14d
  ))
  outcomes <- c(outcomes, check(
    paste0("14d, ", arm_name, ": each coefficient common to all options once, and the ten ",
           "that change most, with the change and the ratio of the standard errors from ",
           "the jackknives saved, no element of L among them"),
    tables_14d && !any(str_detect(section_14d, fixed("chol.")))
  ))
  outcomes <- c(outcomes, check(
    paste0("14d, ", arm_name, ": the coefficients both fits have and the two medians over ",
           "them, computed here"),
    medians_14d
  ))
  outcomes <- c(outcomes, check(
    paste0("14d, ", arm_name, ": the ", length(dummies_here), " dummies for a blank that ",
           "only main_dummies has, each once with no estimate of Model 2 beside it"),
    length(dummies_here) == 2 * length(ARM_FUELS[[arm_name]]) &&
      all(str_detect(dummies_here, "_(price|rise)_na$")) && dummies_shown
  ))

  # Section 14c, the element of L that few experts carry from four sides (Max,
  # 2026-12-07, 21.4 (a) and 22.3 (iv)), in the arm of its check: part 1, the
  # move of the element without each expert the check left out, in each fit,
  # its share, its place and the fit's effective experts, counted here from the
  # moves 06 saved; part 2, what the experts with the largest moves chose,
  # counted here from the answers; part 3, the effective draws of each expert
  # left out, the medians of the 20 and of the arm and the arm's 10th
  # percentile, computed here by hand from the model's data, decision by
  # decision over the draws of the estimation, and the log-likelihood, which
  # the hand computation must give too; part 4, the moves and shares of each
  # expert left out with their likelihood simulated again, from Halton draws
  # and scores computed here by hand. A median over fewer than MIN_N experts
  # stops the section, and one over MIN_N does not. In the other arm, the line
  # that says where it runs. Part 1 shows the fits on all experts of the arm
  # (fits_of_all), not those on the complete cases, among whose experts one the
  # check left out need not be.
  section_14c <- section_text(printed, "14c", arm_name)
  if (arm_name == THIN_CHECK$arm) {
    thin <- readRDS(in_copy(file.path(est_dir, THIN_CHECK$fit, "thin_check.rds")))
    element <- thin$element
    left_out <- readRDS(in_copy(file.path(est_dir, THIN_CHECK$fit,
                                          "thin_check_moves.rds")))$experts
    one_decimal <- function(x) formatC(x, format = "f", digits = 1)
    # Where an expert stands in a fit or the arm: of all n_experts, how many
    # lie on one side, in %, with a band of b % at either end, b the smallest
    # whole percent of at least 1 that holds the rows printed and two more
    # (r-reviewer, 2026-12-07; Max, 2026-12-07, 22.3 (ii))
    within_ends <- function(count, n_experts) {
      band <- max(1, ceiling(100 * (length(count) + 2) / n_experts))
      pct <- 100 * count / n_experts
      text <- one_decimal(pct)
      text[pct < band] <- paste0("<", band)
      text[pct > 100 - band] <- paste0(">", 100 - band)
      text
    }
    # Whatever the band, it must hold more experts than the rows printed in
    # it, or the printed values would order it and show the end (r-reviewer,
    # 2026-12-07): per printed band, the experts of all whose share lies in it,
    # against the rows that print it
    bands_hold_more <- function(printed_text, count_all) {
      pct_all <- 100 * count_all / length(count_all)
      holds <- TRUE
      for (text in unique(printed_text[str_detect(printed_text, "^[<>]")])) {
        limit <- as.numeric(str_remove(text, "^[<>]"))
        in_band <- sum(pct_all < limit)
        if (str_detect(text, "^>")) {
          in_band <- sum(pct_all > limit)
        }
        holds <- holds && in_band > sum(printed_text == text)
      }
      holds
    }
    # Part 1, one row per fit and expert left out, as the file prints them
    expected_14c_1 <- tibble()
    larger_of_fit <- list()
    for (fit_name in fits_of_all) {
      moves_saved <- readRDS(in_copy(file.path(est_dir, fit_name, "jackknife_moves.rds")))
      jackknife_saved <- readRDS(in_copy(file.path(est_dir, fit_name, "jackknife.rds")))
      m <- moves_saved$moves[, element]
      se_here <- sqrt((length(m) - 1) / length(m) * sum(m^2))
      # For every expert of the fit, how many move the element more
      larger_all <- c()
      for (j in seq_along(m)) {
        larger_all[j] <- sum(abs(m) > abs(m[j]))
      }
      larger_of_fit[[fit_name]] <- larger_all
      rows_left_fit <- match(left_out, moves_saved$experts)
      place_here <- within_ends(larger_all[rows_left_fit], length(m))
      for (k in seq_along(left_out)) {
        move_k <- m[[rows_left_fit[k]]]
        expected_14c_1 <- bind_rows(expected_14c_1, tibble(
          fit = fit_name, expert = as.character(k),
          estimate = small_text(fits[[fit_name]]$coefficients[[element]], 3),
          se_jackknife = small_text(
            jackknife_saved$se$se_jackknife[jackknife_saved$se$parameter == element], 3),
          effective_experts = small_text(sum(m^2)^2 / sum(m^4), 3),
          move = small_text(move_k / se_here, 3),
          share_pct = formatC(100 * move_k^2 / sum(m^2), format = "f", digits = 1),
          pct_larger = place_here[k]
        ))
      }
    }
    rows_14c_1 <- matched_rows(section_14c, paste0(
      "^ *([a-z_]+) +([0-9]+) +(\\S+) +(\\S+) +(\\S+) +(\\S+) +([0-9.]+) +([<>]?[0-9.]+)$"))
    printed_14c_1 <- tibble(fit = rows_14c_1[, 2], expert = rows_14c_1[, 3],
                            estimate = rows_14c_1[, 4], se_jackknife = rows_14c_1[, 5],
                            effective_experts = rows_14c_1[, 6], move = rows_14c_1[, 7],
                            share_pct = rows_14c_1[, 8], pct_larger = rows_14c_1[, 9])
    outcomes <- c(outcomes, check(
      paste0("14c, ", arm_name, ": part 1, the move, share and place of each of the ",
             length(left_out), " experts left out in each of the ", length(fits_of_all),
             " fits, counted here from the saved moves"),
      nrow(printed_14c_1) == nrow(expected_14c_1) && nrow(expected_14c_1) > 0 &&
        nrow(anti_join(expected_14c_1, printed_14c_1,
                       by = names(expected_14c_1))) == 0 &&
        !any(str_detect(section_14c, "^   Not shown: "))
    ))
    # In the check's own fit the rows fill its top band, as the check chose
    # its experts by their moves there: the band must still hold more
    bands_1 <- TRUE
    filled_1 <- FALSE
    for (fit_name in fits_of_all) {
      printed_fit <- printed_14c_1$pct_larger[printed_14c_1$fit == fit_name]
      bands_1 <- bands_1 && bands_hold_more(printed_fit, larger_of_fit[[fit_name]])
      filled_1 <- filled_1 || sum(str_detect(printed_fit, "^<")) >= length(left_out) - 1
    }
    outcomes <- c(outcomes, check(
      paste0("14c, ", arm_name, ": part 1, each band at an end of a fit holds more experts ",
             "than the rows printed in it, also in a fit where all rows but at most one ",
             "print in its top band"),
      bands_1 && filled_1
    ))

    # Part 2: the 20 with the largest moves in the check's fit, and the arm
    moves_check <- readRDS(in_copy(file.path(est_dir, THIN_CHECK$fit, "jackknife_moves.rds")))
    m_check <- moves_check$moves[, element]
    top_experts <- moves_check$experts[order(abs(m_check), decreasing = TRUE)[1:20]]
    per_expert_14c <- answers_arm %>%
      group_by(resp_uid) %>%
      summarise(row_chosen = sum(option == thin$row_option),
                column_chosen = sum(option == thin$column_option),
                reference_chosen = sum(option == REFERENCE_OPTION),
                .groups = "drop") %>%
      mutate(is_top = resp_uid %in% top_experts)
    expected_14c_2 <- tibble(
      answer = c(paste0("chose ", thin$row_option, " ",
                        c("never", "once", "twice", "three times or more")),
                 paste0("chose ", thin$column_option, " at least once"),
                 paste0("never chose ", REFERENCE_OPTION)),
      condition = list(per_expert_14c$row_chosen == 0, per_expert_14c$row_chosen == 1,
                       per_expert_14c$row_chosen == 2, per_expert_14c$row_chosen >= 3,
                       per_expert_14c$column_chosen > 0,
                       per_expert_14c$reference_chosen == 0)
    )
    expected_14c_2$top <- NA_character_
    expected_14c_2$arm <- NA_character_
    for (k in seq_len(nrow(expected_14c_2))) {
      condition <- expected_14c_2$condition[[k]]
      expected_14c_2$top[k] <- as.character(sum(condition & per_expert_14c$is_top))
      expected_14c_2$arm[k] <- as.character(sum(condition))
    }
    rows_14c_2 <- matched_rows(section_14c, "^ *((never )?chose .+?) +([0-9]+) +([0-9]+)$")
    raise_line <- matched_rows(section_14c, paste0(
      "^   Of the 20, ([0-9]+) raise the element: it falls without each of them$"))
    outcomes <- c(outcomes, check(
      paste0("14c, ", arm_name, ": part 2, what the 20 experts with the largest moves ",
             "and the arm chose, counted here from the answers"),
      nrow(rows_14c_2) == nrow(expected_14c_2) &&
        all(rows_14c_2[, 2] == expected_14c_2$answer) &&
        all(rows_14c_2[, 4] == expected_14c_2$top) &&
        all(rows_14c_2[, 5] == expected_14c_2$arm) &&
        sum(per_expert_14c$is_top) == 20 && nrow(per_expert_14c) == experts_of_arm[[arm_name]] &&
        nrow(raise_line) == 1 &&
        as.numeric(raise_line[1, 2]) == sum(m_check[match(top_experts, moves_check$experts)] < 0)
    ))

    # Part 3, by hand: the log of the probability of each expert's answers at
    # each draw, the sum over their decisions of the utility of the option
    # chosen less the log of the sum of exp() of the utilities; the utility the
    # mean utility plus, for each random constant k of an option, the expert's
    # value of it times (L z)_k at the draw
    model_copy <- readRDS(in_copy(file.path(est_dir, THIN_CHECK$fit, "model.rds")))
    prepared <- prepare_likelihood(model_copy)
    # How the estimation drew its Halton draws, which part 4 continues
    halton_of_fit <- eval(model_copy$call$halton)
    rm(model_copy)
    theta <- fits[[THIN_CHECK$fit]]$coefficients
    L <- matrix(0, prepared$K_r, prepared$K_r)
    L[cbind(prepared$cholesky_i, prepared$cholesky_j)] <- theta[prepared$cholesky_names]
    mean_utility <- as.vector(prepared$X_long %*% theta[prepared$beta_names])
    J <- prepared$n_alternatives
    log_p <- matrix(0, prepared$n_experts, prepared$n_draws)
    for (d in seq_len(prepared$n_decisions)) {
      n <- prepared$expert_idx[d]
      utility <- matrix(mean_utility[(d - 1) * J + seq_len(J)], J, prepared$n_draws)
      for (k in seq_len(prepared$K_r)) {
        constant <- rep(0, prepared$n_draws)
        for (j in seq_len(k)) {
          constant <- constant + L[k, j] * prepared$Z[[j]][n, ]
        }
        option_k <- prepared$random_alternative[k]
        utility[option_k, ] <- utility[option_k, ] + prepared$random_value[n, k] * constant
      }
      log_p[n, ] <- log_p[n, ] + utility[prepared$chosen[d], ] - log(colSums(exp(utility)))
    }
    largest_here <- apply(log_p, 1, max)
    log_likelihood_here <- sum(largest_here + log(rowMeans(exp(log_p - largest_here))))
    weights_here <- exp(log_p - largest_here)
    weights_here <- weights_here / rowSums(weights_here)
    effective_here <- 1 / rowSums(weights_here^2)
    half_here <- c()
    for (n in seq_len(prepared$n_experts)) {
      sorted <- sort(weights_here[n, ], decreasing = TRUE)
      half_here[n] <- min(which(cumsum(sorted) >= 0.5))
    }
    rows_left <- match(left_out, prepared$experts)
    rows_top <- match(top_experts, prepared$experts)
    # For every expert of the arm, how many have fewer effective draws; at
    # either end of the arm, a band
    fewer_all <- c()
    for (n in seq_len(prepared$n_experts)) {
      fewer_all[n] <- sum(effective_here < effective_here[n])
    }
    fewer_text <- within_ends(fewer_all[rows_left], prepared$n_experts)
    expected_14c_3 <- tibble(
      group = c(paste0("left out by the check, expert ", seq_along(left_out)),
                "the 20 with the largest moves", "the arm", "the arm"),
      experts = c(rep("1", length(left_out)), "20",
                  rep(format(prepared$n_experts, big.mark = ","), 2)),
      statistic = c(rep("expert", length(left_out)), "median", "median", "10th percentile"),
      effective_draws = one_decimal(c(effective_here[rows_left],
                                      median(effective_here[rows_top]),
                                      median(effective_here),
                                      unname(quantile(effective_here, 0.1)))),
      draws_half = one_decimal(c(half_here[rows_left], median(half_here[rows_top]),
                                 median(half_here), unname(quantile(half_here, 0.1)))),
      arm_pct_fewer = c(fewer_text, NA, NA, NA)
    )
    rows_14c_3 <- matched_rows(section_14c, paste0(
      "^ *(left out by the check, expert [0-9]+|the 20 with the largest moves|the arm) +",
      "([0-9,]+) +(expert|median|10th percentile) +([0-9.]+) +([0-9.]+)( +([<>]?[0-9.]+))?$"))
    printed_14c_3 <- tibble(group = rows_14c_3[, 2], experts = rows_14c_3[, 3],
                            statistic = rows_14c_3[, 4], effective_draws = rows_14c_3[, 5],
                            draws_half = rows_14c_3[, 6], arm_pct_fewer = rows_14c_3[, 8])
    head_3 <- matched_rows(section_14c, paste0(
      "^   3\\. How many of the ([0-9,]+) draws carry each expert's likelihood, at the ",
      "estimate of ", THIN_CHECK$fit, " \\(the log-likelihood from the draws one at a ",
      "time: (\\S+); of the fit: (\\S+)\\):$"))
    fit_log_likelihood <- one_decimal(fits[[THIN_CHECK$fit]]$fit$log_likelihood)
    outcomes <- c(outcomes, check(
      paste0("14c, ", arm_name, ": part 3, the effective draws of the ", length(left_out),
             " experts left out, of the 20 and of the arm, computed here by hand, and the ",
             "log-likelihood (", fit_log_likelihood, ")"),
      abs(log_likelihood_here - fits[[THIN_CHECK$fit]]$fit$log_likelihood) < 1e-6 &&
        nrow(head_3) == 1 &&
        as.numeric(str_remove_all(head_3[1, 2], ",")) == prepared$n_draws &&
        head_3[1, 3] == fit_log_likelihood && head_3[1, 4] == fit_log_likelihood &&
        prepared$n_experts == experts_of_arm[[arm_name]] &&
        isTRUE(all.equal(printed_14c_3, expected_14c_3)) &&
        bands_hold_more(printed_14c_3$arm_pct_fewer[printed_14c_3$statistic == "expert"],
                        fewer_all)
    ))

    # Part 4, by hand (Max, 2026-12-07, 22.3 (iv)). The draws: with halton =
    # NA, mlogit gives random coefficient k the Halton sequence of the k-th
    # prime, drops its first 100 points and gives the expert in row n the next
    # R, from point 100 + (n - 1) R on, counted from 0, through qnorm(); the
    # new draws are the N_DRAWS_REDRAW points after those of the last expert.
    # Point t of the sequence of a prime p is the radical inverse of t, its
    # digits in base p mirrored at the point: written out here, and checked on
    # the estimation's draws of the first expert left out.
    radical_inverse <- function(t, p) {
      value <- numeric(length(t))
      for (digit in seq_len(ceiling(log(max(t) + 1, base = p)) + 1)) {
        value <- value + (t %% p) / p^digit
        t <- t %/% p
      }
      value
    }
    halton_by_hand <- function(first, count) {
      primes <- c(2, 3, 5, 7, 11, 13, 17, 19, 23, 29)
      z <- matrix(0, count, prepared$K_r)
      for (k in seq_len(prepared$K_r)) {
        z[, k] <- qnorm(radical_inverse(first + seq_len(count) - 1, primes[k]))
      }
      z
    }
    R_fit <- prepared$n_draws
    draws_of_fit <- list()
    for (k in seq_along(left_out)) {
      draws_of_fit[[k]] <- halton_by_hand(100 + (rows_left[k] - 1) * R_fit, R_fit)
    }
    stored_first <- matrix(0, R_fit, prepared$K_r)
    for (k in seq_len(prepared$K_r)) {
      stored_first[, k] <- prepared$Z[[k]][rows_left[1], ]
    }
    new_by_hand <- halton_by_hand(100 + prepared$n_experts * R_fit, N_DRAWS_REDRAW)
    # The log-likelihood of the expert in row n and its score at theta, on the
    # draws z (draws x random coefficients). At each draw, the log of the
    # probability of the expert's answers and its derivatives: for a
    # coefficient of the mean utility, summed over the decisions, its value at
    # the option chosen less its mean under the probabilities; for an element
    # L[k, i], the expert's value of random constant k times draw i times 1
    # where the option of k was chosen less its probability. The score weights
    # the draws by their probability over the sum over the draws.
    expert_by_hand <- function(n, z) {
      n_z <- nrow(z)
      # (L z)_k at each draw: draws x random coefficients
      constants <- z %*% t(L)
      log_p_n <- rep(0, n_z)
      gradient <- matrix(0, length(theta), n_z,
                         dimnames = list(c(prepared$beta_names, prepared$cholesky_names),
                                         NULL))
      for (d in which(prepared$expert_idx == n)) {
        rows_d <- (d - 1) * J + seq_len(J)
        x_d <- prepared$X_long[rows_d, , drop = FALSE]
        utility <- matrix(mean_utility[rows_d], J, n_z)
        for (k in seq_len(prepared$K_r)) {
          option_k <- prepared$random_alternative[k]
          utility[option_k, ] <- utility[option_k, ] +
            prepared$random_value[n, k] * constants[, k]
        }
        probability <- exp(utility) / matrix(colSums(exp(utility)), J, n_z, byrow = TRUE)
        chosen_d <- prepared$chosen[d]
        log_p_n <- log_p_n + log(probability[chosen_d, ])
        gradient[prepared$beta_names, ] <- gradient[prepared$beta_names, ] +
          x_d[chosen_d, ] - t(x_d) %*% probability
        for (e in seq_along(prepared$cholesky_names)) {
          option_k <- prepared$random_alternative[prepared$cholesky_i[e]]
          gradient[prepared$cholesky_names[e], ] <- gradient[prepared$cholesky_names[e], ] +
            prepared$random_value[n, prepared$cholesky_i[e]] *
            z[, prepared$cholesky_j[e]] * ((chosen_d == option_k) - probability[option_k, ])
        }
      }
      largest_n <- max(log_p_n)
      weights_n <- exp(log_p_n - largest_n) / sum(exp(log_p_n - largest_n))
      list(log_likelihood = largest_n + log(mean(exp(log_p_n - largest_n))),
           score = as.vector(gradient[names(theta), ] %*% weights_n))
    }
    # The moves of the check's fit with the maxima, of the element and of the
    # variance of the taste of its row, the sum of the squares of the row's
    # elements of L; each in its jackknife standard error from these moves.
    # The new draws move the estimate with all experts by one Newton step with
    # the information of all experts, and leave the estimate without the
    # expert as it is.
    i_of_row <- prepared$cholesky_i[prepared$cholesky_names == element]
    row_elements <- prepared$cholesky_names[prepared$cholesky_i == i_of_row]
    variance_of <- function(theta_at) {
      sum(theta_at[row_elements]^2)
    }
    final_moves <- moves_check$moves
    G_check <- nrow(final_moves)
    moves_by_quantity <- list(element = final_moves[, element],
                              variance = rep(NA_real_, G_check))
    for (g in seq_len(G_check)) {
      moves_by_quantity$variance[g] <- variance_of(theta + final_moves[g, ]) -
        variance_of(theta)
    }
    information_inverse <- fits[[THIN_CHECK$fit]]$inverse_hessian[names(theta), names(theta)]
    draw_sets <- list(new = seq_len(N_DRAWS_REDRAW),
                      first_half = seq_len(N_DRAWS_REDRAW / 2),
                      second_half = N_DRAWS_REDRAW / 2 + seq_len(N_DRAWS_REDRAW / 2))
    expected_14c_4 <- tibble()
    expected_change <- character(0)
    same_as_part_3 <- TRUE
    for (k in seq_along(left_out)) {
      n <- rows_left[k]
      row_of_moves <- match(left_out[k], moves_check$experts)
      # The expert's moves of every coefficient; [[ ]] takes one without its name
      move_k <- final_moves[row_of_moves, ]
      at_fit <- expert_by_hand(n, draws_of_fit[[k]])
      same_as_part_3 <- same_as_part_3 &&
        abs(at_fit$log_likelihood - (largest_here[n] + log(mean(exp(log_p[n, ] -
                                                                      largest_here[n]))))) < 1e-8
      new_moves <- list()
      for (set_name in names(draw_sets)) {
        at_set <- expert_by_hand(n, new_by_hand[draw_sets[[set_name]], , drop = FALSE])
        if (set_name == "new") {
          expected_change[k] <- small_text(at_set$log_likelihood - at_fit$log_likelihood, 3)
        }
        delta <- as.vector(information_inverse %*% (at_set$score - at_fit$score))
        names(delta) <- names(theta)
        new_moves[[set_name]] <- c(
          element = move_k[[element]] - delta[[element]],
          variance = variance_of(theta + move_k) - variance_of(theta + delta)
        )
      }
      for (quantity in c("element", "variance")) {
        m_all <- moves_by_quantity[[quantity]]
        se_quantity <- sqrt((G_check - 1) / G_check * sum(m_all^2))
        m_fit <- m_all[[row_of_moves]]
        m_new <- new_moves$new[[quantity]]
        expected_14c_4 <- bind_rows(expected_14c_4, tibble(
          expert = as.character(k), quantity = quantity,
          move_fit = small_text(m_fit / se_quantity, 3),
          move_new = small_text(m_new / se_quantity, 3),
          first_half = small_text(new_moves$first_half[[quantity]] / se_quantity, 3),
          second_half = small_text(new_moves$second_half[[quantity]] / se_quantity, 3),
          share_fit = one_decimal(100 * m_fit^2 / sum(m_all^2))
        ))
      }
    }
    rows_14c_4 <- matched_rows(section_14c, paste0(
      "^ *([0-9]+) +(element|variance) +(\\S+) +(\\S+) +(\\S+) +(\\S+) +",
      "([0-9.]+)$"))
    printed_14c_4 <- tibble(expert = rows_14c_4[, 2], quantity = rows_14c_4[, 3],
                            move_fit = rows_14c_4[, 4], move_new = rows_14c_4[, 5],
                            first_half = rows_14c_4[, 6], second_half = rows_14c_4[, 7],
                            share_fit = rows_14c_4[, 8])
    change_lines <- matched_rows(section_14c, paste0(
      "^   Expert ([0-9]+): the log-likelihood at the estimate with the new draws less ",
      "that with the fit's: (\\S+)$"))
    head_4 <- matched_rows(section_14c, paste0(
      "^   4\\. The likelihood of each expert left out, simulated again on ([0-9,]+) ",
      "draws of their own, the other experts keeping the fit's ([0-9,]+) \\(moves in the ",
      "jackknife standard errors of ", THIN_CHECK$fit, ", those the tables use; share ",
      "in %\\):$"))
    outcomes <- c(outcomes, check(
      paste0("14c, ", arm_name, ": part 4, the moves and shares of the ", length(left_out),
             " experts left out with their likelihood simulated again, and its change, ",
             "computed here by hand from the model's data and Halton draws written out"),
      is.na(halton_of_fit) && max(abs(draws_of_fit[[1]] - stored_first)) < 1e-10 &&
        same_as_part_3 && nrow(head_4) == 1 &&
        as.numeric(str_remove_all(head_4[1, 2], ",")) == N_DRAWS_REDRAW &&
        as.numeric(str_remove_all(head_4[1, 3], ",")) == R_fit &&
        nrow(expected_14c_4) == 2 * length(left_out) &&
        isTRUE(all.equal(printed_14c_4, expected_14c_4)) &&
        identical(change_lines[, 2], as.character(seq_along(left_out))) &&
        identical(change_lines[, 3], expected_change)
    ))
    rm(draws_of_fit, new_by_hand, stored_first)

    # A median over fewer than MIN_N experts may not print: with the 20 made
    # MIN_N - 3, the function behind the section stops; with MIN_N, it gives
    # the median of the MIN_N
    stops_14c <- tryCatch({
      thin_element_diagnostic(in_copy(est_dir), fits_of_all, thin, answers_arm,
                              n_top = MIN_N - 3)
      FALSE
    }, error = function(e) grepl(paste0("fewer than ", MIN_N), conditionMessage(e)))
    at_min_n <- thin_element_diagnostic(in_copy(est_dir), fits_of_all, thin, answers_arm,
                                        n_top = MIN_N)$draws
    rows_min_n <- match(MIN_N, at_min_n$experts)
    outcomes <- c(outcomes, check(
      paste0("14c, ", arm_name, ": a median over ", MIN_N - 3, " experts stops the section, ",
             "one over ", MIN_N, " is given"),
      stops_14c && !is.na(rows_min_n) &&
        isTRUE(all.equal(at_min_n$effective_draws[rows_min_n],
                         median(effective_here[match(
                           moves_check$experts[order(abs(m_check), decreasing = TRUE)[
                             seq_len(MIN_N)]], prepared$experts)])))
    ))

    # The branches the synthetic run does not reach (rule of 2026-12-06), on a
    # copy of the arm's fits in test_check_results_14c/: a fit whose moves are
    # not those of its jackknife, a fit without the element and a fit without a
    # jackknife are named as not shown, and the others shown; with the experts
    # of the fewest and the most effective draws in the arm planted as those
    # left out, their shares of the arm print as the bands at its ends
    # (r-reviewer, 2026-12-07), and with the largest and the smallest move of a
    # third fit given to them, so do their shares of that fit (22.3 (ii));
    # and it stops where thin_check_moves.rds is not of the check, where the
    # check is not the one whose maxima the jackknife holds, and where the
    # draws do not give the fit's log-likelihood
    forced_dir <- file.path(synthetic_dir, "test_check_results_14c")
    unlink(forced_dir, recursive = TRUE)
    for (fit_name in fits_of_all) {
      dir.create(file.path(forced_dir, fit_name), recursive = TRUE)
      for (file_name in c("jackknife.rds", "jackknife_moves.rds", "results.rds")) {
        file.copy(in_copy(file.path(est_dir, fit_name, file_name)),
                  file.path(forced_dir, fit_name, file_name))
      }
    }
    for (file_name in c("model.rds", "thin_check_moves.rds")) {
      file.copy(in_copy(file.path(est_dir, THIN_CHECK$fit, file_name)),
                file.path(forced_dir, THIN_CHECK$fit, file_name))
    }
    other_fits <- setdiff(fits_of_all, THIN_CHECK$fit)
    stopifnot(length(other_fits) >= 3)
    stale_file <- file.path(forced_dir, other_fits[1], "jackknife_moves.rds")
    stale_moves <- readRDS(stale_file)
    stale_moves$fingerprint <- "the moves of another jackknife"
    saveRDS(stale_moves, stale_file)
    without_file <- file.path(forced_dir, other_fits[2], "jackknife_moves.rds")
    without_moves <- readRDS(without_file)
    without_moves$moves <- without_moves$moves[, colnames(without_moves$moves) != element,
                                               drop = FALSE]
    saveRDS(without_moves, without_file)
    ends_file <- file.path(forced_dir, THIN_CHECK$fit, "thin_check_moves.rds")
    ends_moves <- readRDS(ends_file)
    ends_moves$experts <- prepared$experts[c(which.min(effective_here),
                                             which.max(effective_here))]
    saveRDS(ends_moves, ends_file)
    # In a third fit, the first expert planted gets a move ten times the
    # fit's largest, and the second a move of 0, the smallest
    ends_fit <- other_fits[3]
    ends_fit_file <- file.path(forced_dir, ends_fit, "jackknife_moves.rds")
    ends_fit_moves <- readRDS(ends_fit_file)
    rows_planted <- match(ends_moves$experts, ends_fit_moves$experts)
    largest_move <- max(abs(ends_fit_moves$moves[, element]))
    ends_fit_moves$moves[rows_planted[1], element] <- 10 * largest_move
    ends_fit_moves$moves[rows_planted[2], element] <- 0
    saveRDS(ends_fit_moves, ends_fit_file)
    forced <- thin_element_diagnostic(forced_dir, c(fits_of_all, "no_such_fit"), thin,
                                      answers_arm)
    expected_skipped <- c(paste0(other_fits[1], ": its moves are not those of its jackknife"),
                          paste0(other_fits[2], ": the fit has no ", element),
                          "no_such_fit: no jackknife")
    outcomes <- c(outcomes, check(
      paste0("14c, ", arm_name, ": a fit with the moves of another jackknife, one without ",
             "the element and one without a jackknife are not shown, and named"),
      setequal(forced$skipped, expected_skipped) &&
        setequal(unique(forced$fits$fit), setdiff(fits_of_all, other_fits[1:2]))
    ))
    # The two ends, as the bands for two rows print them (here "<1" and ">99")
    ends_text <- within_ends(c(0, prepared$n_experts - 1), prepared$n_experts)
    outcomes <- c(outcomes, check(
      paste0("14c, ", arm_name, ": the shares of the arm of the experts with the fewest and ",
             "the most effective draws print as \"", ends_text[1], "\" and \"",
             ends_text[2], "\""),
      identical(forced$draws$arm_pct_fewer[forced$draws$statistic == "expert"], ends_text) &&
        all(str_detect(ends_text, "^[<>]"))
    ))
    outcomes <- c(outcomes, check(
      paste0("14c, ", arm_name, ": in part 1, the shares of ", ends_fit, " of the experts ",
             "given its largest and its smallest move print as \"", ends_text[1],
             "\" and \"", ends_text[2], "\""),
      identical(forced$fits$pct_larger[forced$fits$fit == ends_fit], ends_text)
    ))
    stops_with <- function(thin_given, pattern) {
      tryCatch({
        thin_element_diagnostic(forced_dir, fits_of_all, thin_given, answers_arm)
        FALSE
      }, error = function(e) grepl(pattern, conditionMessage(e), fixed = TRUE))
    }
    thin_stale <- thin
    thin_stale$fingerprint <- "another check"
    thin_other <- thin
    thin_other$jackknife_fingerprint <- "another jackknife"
    results_file <- file.path(forced_dir, THIN_CHECK$fit, "results.rds")
    results_moved <- readRDS(results_file)
    results_moved$coefficients[1] <- results_moved$coefficients[1] + 0.1
    saveRDS(results_moved, results_file)
    # Part 4 splits its draws in two halves
    stops_odd <- tryCatch({
      thin_element_diagnostic(forced_dir, fits_of_all, thin, answers_arm, n_new = 3)
      FALSE
    }, error = function(e) grepl("must be an even number", conditionMessage(e), fixed = TRUE))
    outcomes <- c(outcomes, check(
      paste0("14c, ", arm_name, ": it stops on the moves of another check, on a check that ",
             "is not the jackknife's, where the draws do not give the log-likelihood, and ",
             "on an odd number of new draws"),
      stops_with(thin_stale, "is not of the check in thin_check.rds") &&
        stops_with(thin_other, "is not the check whose maxima the jackknife") &&
        stops_with(thin, "do not give the log-likelihood") && stops_odd
    ))
    rm(prepared, log_p, weights_here)
  } else {
    outcomes <- c(outcomes, check(
      paste0("14c, ", arm_name, ": the look at the element of L runs in arm ",
             THIN_CHECK$arm, " only"),
      identical(section_14c, paste0("   It runs in arm ", THIN_CHECK$arm, " only, with ",
                                    "the check of the element in section 14 (15.7)"))
    ))
  }

  # Section 15: per test its coefficients (df of the sandwich), counted here from
  # the names of the fit's coefficients, and df of the jackknife's test. The
  # file prints the tests that 07 and 09 saved, computed before the cell was
  # planted in the copy, when no cell held one expert: no direction is left out
  # (test_alone_cell.R runs 09 itself on such a cell).
  rows_15 <- matched_rows(section_text(printed, "15", arm_name), paste0(
    "^ *(\\S+) +(.+?) +(\\S+) +([0-9]+) +([0-9]+) +\\S+ +\\S+ +([0-9]+) +\\S+ +\\S+ +",
    "(TRUE|FALSE|NA)$"))
  same_15 <- nrow(rows_15) >= 10
  for (r in seq_len(nrow(rows_15))) {
    fit_name <- rows_15[r, 2]
    family <- rows_15[r, 3]
    block <- rows_15[r, 4]
    columns <- block
    if (family == "The characteristics") {
      columns <- CHARACTERISTIC_TERMS[[block]]
    }
    if (family == "Prices and expectations") {
      columns <- generic_terms(arm_name)[[block]]
    }
    terms <- coefficient_parts(fits[[fit_name]])$terms
    in_block <- sum(terms$column %in% columns)
    same_15 <- same_15 && in_block > 0 &&
      as.numeric(rows_15[r, 7]) == in_block &&
      as.numeric(rows_15[r, 6]) == 0 &&
      as.numeric(rows_15[r, 5]) == in_block
  }
  outcomes <- c(outcomes, check(
    paste0("15, ", arm_name, ": the coefficients and df of all ", nrow(rows_15),
           " tests, none with a direction left out"),
    same_15
  ))

  # Section 17: the experts of each profession, counted here; of each effect,
  # the experts of the sample with an answer to every question the change sets
  # (as compute_ames() leaves out a blank), counted here from the sample. The
  # planted rows of nofw: the chimney sweeps and the effect of being an HVAC
  # installer over planted_n experts, that of being a chimney sweep without a
  # count.
  section_17_arm <- section_text(printed, "17", arm_name)
  rows_17 <- matched_rows(section_17_arm, paste0(
    "^ *(", ALL_EXPERTS, "|", paste(EXPERT_GROUPS, collapse = "|"), ") +(\\S+) "))
  expected_17 <- c()
  expected_17[ALL_EXPERTS] <- experts_of_arm[[arm_name]]
  for (group in EXPERT_GROUPS) {
    expected_17[group] <- n_distinct(answers_arm$resp_uid[answers_arm$expert_group == group])
  }
  sample_arm <- sample %>%
    filter(arm == arm_name)
  changes <- effect_changes(arm_name, readRDS(file.path(CLEAN_DATA_DIR,
                                                        "reference_values.rds")))
  expected_effects <- c()
  for (effect_name in names(changes$characteristics)) {
    change <- changes$characteristics[[effect_name]]
    keep <- rep(TRUE, nrow(sample_arm))
    for (variable in union(names(change$from), names(change$to))) {
      if (!anyNA(c(change$from[[variable]], change$to[[variable]]))) {
        keep <- keep & !is.na(sample_arm[[variable]])
      }
    }
    expected_effects[effect_name] <- as.character(sum(keep))
  }
  if (arm_name == "nofw") {
    expected_17["Chimney sweeps"] <- planted_n
    expected_effects["profession_hvac"] <- as.character(planted_n)
    expected_effects["profession_sweep"] <- "NA"
  }
  rows_effects <- matched_rows(section_17_arm, "^ *([a-z][a-z0-9_]*) +(\\S+) ")
  rows_effects <- rows_effects[rows_effects[, 2] %in% names(expected_effects), , drop = FALSE]
  outcomes <- c(outcomes, check(
    paste0("17, ", arm_name, ": the experts of each profession and of each of the ",
           length(expected_effects), " effects"),
    nrow(rows_17) == length(expected_17) &&
      all(as.numeric(rows_17[, 3]) == expected_17[rows_17[, 2]]) &&
      nrow(rows_effects) == length(expected_effects) &&
      all(rows_effects[, 3] == expected_effects[rows_effects[, 2]])
  ))

  # Section 19: a ratio whose denominator cannot be told from 0 prints
  # "[unbounded]" (14.16.1 (b); for share (a) 14.17, agreed by Max on
  # 2026-12-05), as often as 09 saved such an interval among the rows the
  # section prints (the measures, the parts of the blocks, the parts within the
  # block of the prices, the line of no recommendation), the planted one
  # included, and an infinite bound never prints as a number. How far the planted row's draws lie from
  # its estimate prints as the number its saved mean and standard deviation
  # give, in the line of Model 2 against Model 1.
  explained_saved <- readRDS(in_copy(file.path(RESULTS_DIR, "explained.rds")))
  rows_19 <- explained_saved$explained %>%
    filter(arm == arm_name, technology_2 == REFERENCE_OPTION)
  screened_19 <- explained_saved$screened[[paste(arm_name, "house_main")]]
  parts_19 <- explained_saved$parts %>%
    filter(arm == arm_name, comparison == "house_main", kind == "block",
           !screened | length(screened_19) > 0)
  share_a_none <- rows_19 %>%
    filter(comparison == "house_main", technology_1 == NONE_OPTION,
           measure == "share_residual")
  # The parts of the characteristics within the block of the prices and
  # expectations, which the section prints since 6 December (15.5 (b))
  within_prices_19 <- explained_saved$parts %>%
    filter(arm == arm_name, comparison == "house_main", kind == "characteristic",
           name %in% names(CHARACTERISTIC_BLOCKS)[CHARACTERISTIC_BLOCKS == "Prices"],
           !screened | length(screened_19) > 0)
  expected_19 <- sum(is.infinite(rows_19$ci_low)) + sum(is.infinite(parts_19$ci_low)) +
    sum(is.infinite(share_a_none$ci_low)) + sum(is.infinite(within_prices_19$ci_low))
  section_19 <- section_text(printed, "19", arm_name)
  printed_19 <- sum(str_count(section_19, fixed("[unbounded]")))
  planted_row <- run$planted_19 %>%
    filter(arm == arm_name)
  planted_off_centre <- as.character(round(
    (planted_row$draw_mean - planted_row$estimate) /
      (planted_row$draw_sd / sqrt(explained_saved$n_draws_kr)), 1))
  planted_entry <- paste0("share_residual ", planted_row$technology_1, " ",
                          planted_off_centre)
  header_19 <- which(startsWith(section_19, "   house_main, coefficients screened: "))
  off_centre_19 <- which(startsWith(section_19,
                                    "   The mean of the draws less the estimate"))
  line_19 <- ""
  if (length(header_19) == 1 && any(off_centre_19 > header_19)) {
    line_19 <- section_19[min(off_centre_19[off_centre_19 > header_19])]
  }
  outcomes <- c(outcomes, check(
    paste0("19, ", arm_name, ": \"[unbounded]\" as often as 09 saved an unbounded ",
           "interval, the planted one included (", expected_19, "), no infinite ",
           "bound as a number"),
    nrow(planted_row) == 1 && printed_19 == expected_19 &&
      !any(str_detect(section_19, "-?Inf\\b"))
  ))
  outcomes <- c(outcomes, check(
    paste0("19, ", arm_name, ": the planted unbounded share (a) still prints how far ",
           "its draws lie from the estimate (", planted_off_centre, ")"),
    nrow(planted_row) == 1 &&
      (str_detect(line_19, fixed(paste0("; ", planted_entry, ";"))) ||
         endsWith(line_19, paste0("; ", planted_entry)))
  ))

  # The coverage check of (a) (15.4 (b)): the count of simulated estimates
  # printed is the one 09 saved, the interval named is the one 09 chose, and
  # its table has a row per comparison, ratio and option against the heat pump
  n_estimates_saved <- unique(explained_saved$coverage$n_estimates)
  coverage_of_arm <- explained_saved$coverage %>%
    filter(arm == arm_name, technology_2 == REFERENCE_OPTION)
  coverage_line <- section_19[startsWith(section_19, "   The coverage check, on ")]
  interval_line <- section_19[startsWith(
    section_19, "   (a), its noise part and (a) less it show the "
  )]
  chosen_words <- "the percentile interval"
  if (identical(explained_saved$share_interval, "bc")) {
    chosen_words <- "the bias-corrected (BC) interval"
  }
  # A row of the coverage check: its comparison, measure and option, six
  # coverages and the share below (the rows the tables mark have letters there)
  coverage_rows <- matched_rows(section_19, paste0(
    "^ *(", paste(unique(explained_saved$coverage$comparison), collapse = "|"),
    ") +(", paste(SHARE_MEASURES, collapse = "|"), ") +.+? +(([0-9.]+|--) +){6}[0-9.]+$"
  ))
  outcomes <- c(outcomes, check(
    paste0("19, ", arm_name, ": the coverage check on the ", n_estimates_saved,
           " estimates 09 saved, the interval it chose (",
           explained_saved$share_interval, "), a row per comparison, ratio and ",
           "option (", nrow(coverage_of_arm), ")"),
    length(n_estimates_saved) == 1 && length(coverage_line) == 1 &&
      startsWith(coverage_line, paste0("   The coverage check, on ",
                                       n_estimates_saved, " simulated estimates")) &&
      length(interval_line) == 1 &&
      str_detect(interval_line, fixed(paste0("show ", chosen_words, ", in both arms:"))) &&
      nrow(coverage_of_arm) > 0 && nrow(coverage_rows) == nrow(coverage_of_arm)
  ))
  # The criterion's rows, estimates and rows not judged, and its two distances,
  # as 09 saved them (17.3 (b)); the rows the tables mark (17.4 (b), 17.5 (b)),
  # counted here in the copy: the planted bounded rows, one marked c and one
  # one-sided, are listed with their marks, the planted unbounded one-sided
  # row, which prints "[unbounded]", is not
  judged_parts <- str_match(interval_line, paste0(
    "every comparison \\(17\\.3 \\(b\\)\\): ([0-9]+) rows and ([0-9]+) bounded ",
    "estimates; (\\S+) points from 95% for the percentile interval and (\\S+) for BC\\. ",
    "Rows shown but bounded in no simulated estimate, so not judged: ([0-9]+)$"))
  marked_line <- matched_rows(section_19, "^   Rows of this arm that the tables mark: ([0-9]+)$")
  marked_saved <- explained_saved$explained %>%
    filter(arm == arm_name, measure %in% SHARE_MEASURES, is.finite(ci_low),
           low_coverage | one_sided)
  coverage_words <- formatC(100 * marked_saved$coverage, format = "f", digits = 1)
  coverage_words[is.na(marked_saved$coverage)] <- "--"
  # str_squish(): the text with every run of spaces made one, so that a row
  # compares whatever the width of its columns
  expected_marked <- str_squish(paste(
    marked_saved$comparison, marked_saved$measure, marked_saved$technology_1,
    marked_saved$technology_2,
    paste0(if_else(marked_saved$low_coverage, "c", ""),
           if_else(marked_saved$one_sided, "d", "")),
    coverage_words, formatC(marked_saved$below, format = "f", digits = 3)
  ))
  unbounded_marked <- explained_saved$explained %>%
    filter(arm == arm_name, measure %in% SHARE_MEASURES, !is.finite(ci_low),
           low_coverage | one_sided)
  outcomes <- c(outcomes, check(
    paste0("19, ", arm_name, ": the criterion's rows, estimates and distances as 09 ",
           "saved them, and the marked rows counted here (", nrow(marked_saved),
           ", the planted c and d among them; not the unbounded one)"),
    !is.na(judged_parts[1, 1]) &&
      as.numeric(judged_parts[1, 2]) == explained_saved$judged[["rows"]] &&
      as.numeric(judged_parts[1, 3]) == explained_saved$judged[["estimates"]] &&
      judged_parts[1, 4] == small_text(100 * explained_saved$coverage_distance[["percentile"]], 3) &&
      judged_parts[1, 5] == small_text(100 * explained_saved$coverage_distance[["bc"]], 3) &&
      as.numeric(judged_parts[1, 6]) == explained_saved$judged[["unjudged_rows"]] &&
      nrow(marked_line) == 1 && as.numeric(marked_line[1, 2]) == nrow(marked_saved) &&
      all(expected_marked %in% str_squish(section_19)) &&
      any(marked_saved$low_coverage & marked_saved$coverage == 0.853) &&
      any(marked_saved$one_sided) && nrow(unbounded_marked) >= 1
  ))

  # Section 19b, what the characteristics explain under the other treatments of
  # a blank (Max, 2026-12-24), from the robustness fits: per comparison its two
  # fits, the experts of the larger one, counted here, and that it is of the
  # fits on the drive; per option the six measures of Model 2 and of the two
  # comparisons side by side, as 09 saved them; the Wald tests of each larger
  # fit and each block's share, as 09 saved them
  section_19b <- section_text(printed, "19b", arm_name)
  squished_19b <- str_squish(section_19b)
  robustness <- explained_saved$robustness
  comparisons_19b <- c(house_main_dummies = "main_dummies", complete_cases = "main_complete")
  smaller_19b <- c(house_main_dummies = "house", complete_cases = "house_complete")
  lines_ok <- !is.null(robustness) && !any(str_detect(section_19b, fixed("is not shown"))) &&
    !any(str_detect(section_19b, fixed("Not computed")))
  for (comparison_name in names(comparisons_19b)) {
    larger_name <- comparisons_19b[[comparison_name]]
    smaller_name <- smaller_19b[[comparison_name]]
    # The comparison on the complete cases is flagged where the thinner of its
    # two fits lies below the bar on the experts per parameter, computed here;
    # the line gives the larger fit's, the thinner of the two as it has the
    # more parameters
    flag <- ""
    if (comparison_name == "complete_cases") {
      parameters_larger <- length(fits[[larger_name]]$coefficients)
      per_parameter <- c(
        experts_of_fit[[smaller_name]] / length(fits[[smaller_name]]$coefficients),
        experts_of_fit[[larger_name]] / parameters_larger
      )
      if (min(per_parameter) < MIN_EXPERTS_PER_PARAMETER) {
        flag <- paste0(
          " | BELOW THE BAR of ", MIN_EXPERTS_PER_PARAMETER, " experts per parameter (",
          larger_name, ": ", parameters_larger, " parameters, ",
          formatC(per_parameter[2], format = "f", digits = 2),
          " experts per parameter): tab_blank_robustness leaves its column empty"
        )
      }
    }
    lines_ok <- lines_ok && any(section_19b == paste0(
      "   ", comparison_name, " (", smaller_name, " against ", larger_name,
      "): ", format(experts_of_fit[[larger_name]], big.mark = ","),
      " experts; of the fits now on the drive: TRUE", flag))
  }
  outcomes <- c(outcomes, check(
    paste0("19b, ", arm_name, ": both comparisons printed, each with its two fits, the ",
           "experts of the larger one counted here, of the fits on the drive, and the ",
           "one on the complete cases flagged where it lies below the bar of ",
           MIN_EXPERTS_PER_PARAMETER, " experts per parameter"),
    lines_ok && identical(robustness$min_experts_per_parameter, MIN_EXPERTS_PER_PARAMETER) &&
      !any(str_detect(section_19b, fixed("Run 09 again")))
  ))
  # An estimate with its interval as the file prints it, written out here
  with_interval <- function(estimate, low, high) {
    text <- paste0(small_text(estimate, 3), " [", small_text(low, 3), ", ",
                   small_text(high, 3), "]")
    text[is.infinite(low) | is.infinite(high)] <-
      paste0(small_text(estimate[is.infinite(low) | is.infinite(high)], 3), " [unbounded]")
    text
  }
  measures_19b <- c("var_smaller", "var_larger", "share_residual", "noise_part",
                    "share_adjusted", "share_within")
  rows_19b <- bind_rows(explained_saved$explained %>%
                          filter(comparison == "house_main"),
                        robustness$explained) %>%
    filter(arm == arm_name, technology_2 == REFERENCE_OPTION, measure %in% measures_19b) %>%
    mutate(value = with_interval(estimate, ci_low, ci_high))
  options_19b <- unique(rows_19b$technology_1)
  expected_rows_19b <- character(0)
  for (option in options_19b) {
    for (measure_name in measures_19b) {
      values <- c()
      for (comparison_name in c("house_main", names(comparisons_19b))) {
        value <- rows_19b$value[rows_19b$technology_1 == option &
                                  rows_19b$measure == measure_name &
                                  rows_19b$comparison == comparison_name]
        stopifnot(length(value) == 1)
        values <- c(values, value)
      }
      expected_rows_19b <- c(expected_rows_19b, paste(measure_name, paste(values, collapse = " ")))
    }
  }
  printed_measures_19b <- squished_19b[str_detect(
    squished_19b, paste0("^(", paste(measures_19b, collapse = "|"), ") "))]
  outcomes <- c(outcomes, check(
    paste0("19b, ", arm_name, ": per option against the heat pump (", length(options_19b),
           ") the six measures of Model 2 and of both comparisons, as 09 saved them"),
    length(options_19b) > 0 && all(paste0("   ", options_19b, ":") %in% section_19b) &&
      length(printed_measures_19b) == length(expected_rows_19b) &&
      setequal(printed_measures_19b, expected_rows_19b)
  ))
  # The Wald tests: per family and block one row, the larger fit of each
  # comparison in a column of its own; and each block's share, one row per
  # comparison and block
  tests_19b <- bind_rows(explained_saved$tests %>%
                           filter(variance == "jackknife") %>%
                           mutate(comparison = "house_main"),
                         robustness$tests) %>%
    filter(arm == arm_name) %>%
    mutate(value = paste0(round(statistic, 2), " on ", df, " df, p ", small_text(p, 3),
                          " (Holm ", small_text(p_holm, 3), ")"))
  tests_found <- TRUE
  for (i in seq_len(nrow(tests_19b))) {
    tests_found <- tests_found &&
      any(str_detect(squished_19b, fixed(tests_19b$value[i])))
  }
  blocks_with_dummies <- setdiff(
    robustness$tests$block[robustness$tests$arm == arm_name &
                             robustness$tests$comparison == "house_main_dummies"],
    explained_saved$tests$block[explained_saved$tests$arm == arm_name]
  )
  parts_19b <- bind_rows(explained_saved$parts %>%
                           filter(comparison == "house_main"),
                         robustness$parts) %>%
    filter(arm == arm_name, kind == "block", !screened)
  part_rows <- matched_rows(section_19b, paste0(
    "^ *(house_main|house_main_dummies|complete_cases) +(.+?) +-?[0-9.e+-]+ \\["))
  outcomes <- c(outcomes, check(
    paste0("19b, ", arm_name, ": the Wald tests of each larger fit as 09 saved them, p ",
           "before and after Holm (",
           nrow(tests_19b), "), the fit with the dummies with ", length(blocks_with_dummies),
           " more, and a row per comparison and block of the shares (",
           nrow(distinct(parts_19b, comparison, name)), ")"),
    nrow(tests_19b) > 0 && tests_found && length(blocks_with_dummies) == 2 &&
      nrow(part_rows) == nrow(distinct(parts_19b, comparison, name)) &&
      setequal(paste(part_rows[, 2], part_rows[, 3]),
               paste(parts_19b$comparison, parts_19b$name))
  ))
}
# The synthetic bar is set so that a run reaches both verdicts (config.R): a
# fit on the complete cases below it and one at or above it
outcomes <- c(outcomes, check(
  paste0("14d: the fits on the complete cases lie on both sides of the bar of ",
         MIN_EXPERTS_PER_PARAMETER, " experts per parameter (below it: ",
         paste(names(below_bar_14d)[below_bar_14d], collapse = ", "), ")"),
  length(below_bar_14d) == 2 * length(ARMS) && any(below_bar_14d) && !all(below_bar_14d)
))

# 09 saved (a), its noise part and (a) less it with the interval it chose, and
# every other measure with the percentiles (15.4 (b)); on the run, as the copy
# has a share (a) planted unbounded
explained_run <- readRDS(file.path(RESULTS_DIR, "explained.rds"))
share_rows <- explained_run$explained %>%
  filter(measure %in% SHARE_MEASURES)
other_rows <- explained_run$explained %>%
  filter(!measure %in% SHARE_MEASURES)
chosen_low <- share_rows$percentile_low
chosen_high <- share_rows$percentile_high
if (identical(explained_run$share_interval, "bc")) {
  chosen_low <- share_rows$bc_low
  chosen_high <- share_rows$bc_high
}
outcomes <- c(outcomes, check(
  paste0("19: 09 saved (a) and its two rows with the interval it chose (",
         explained_run$share_interval, "), the other measures with the percentiles"),
  explained_run$share_interval %in% c("percentile", "bc") && nrow(share_rows) > 0 &&
    identical(share_rows$ci_low, chosen_low) &&
    identical(share_rows$ci_high, chosen_high) &&
    identical(other_rows$ci_low, other_rows$percentile_low) &&
    identical(other_rows$ci_high, other_rows$percentile_high)
))
# The choice follows its criterion (17.3 (b)), recomputed here from what 09
# saved: over the rows of the technologies against the heat pump, no
# recommendation apart, whose interval is shown (bounded at the estimate), and
# among them those bounded in some simulated estimate, the mean distances of
# the coverages among the bounded estimates from 95%; the interval chosen is
# the nearer one. The marks follow too (17.4 (b), 17.5 (b)): c where a shown
# row's coverage of the chosen method lies below 90% or was never measured, d
# where fewer than 2.5% of its draws lie on one side of the estimate
shown_run <- explained_run$explained %>%
  filter(measure %in% SHARE_MEASURES, is.finite(ci_low)) %>%
  select(arm, comparison, measure, technology_1, technology_2)
judged_run <- explained_run$coverage %>%
  filter(technology_2 == REFERENCE_OPTION, technology_1 != NONE_OPTION) %>%
  semi_join(shown_run, by = c("arm", "comparison", "measure", "technology_1",
                              "technology_2"))
unjudged_here <- sum(is.na(judged_run$bounded_covered_bc))
judged_run <- judged_run %>%
  filter(!is.na(bounded_covered_bc))
distance_here <- c(percentile = mean(abs(judged_run$bounded_covered_percentile - 0.95)),
                   bc = mean(abs(judged_run$bounded_covered_bc - 0.95)))
choice_here <- "percentile"
if (distance_here[["bc"]] < distance_here[["percentile"]]) {
  choice_here <- "bc"
}
chosen_coverage <- explained_run$coverage$bounded_covered_percentile
if (choice_here == "bc") {
  chosen_coverage <- explained_run$coverage$bounded_covered_bc
}
marks_here <- explained_run$explained %>%
  left_join(explained_run$coverage %>%
              mutate(coverage_here = chosen_coverage) %>%
              select(arm, comparison, measure, technology_1, technology_2, coverage_here),
            by = c("arm", "comparison", "measure", "technology_1", "technology_2"),
            relationship = "one-to-one") %>%
  mutate(is_shown = measure %in% SHARE_MEASURES & is.finite(ci_low),
         c_here = is_shown & (is.na(coverage_here) | coverage_here < 0.9),
         d_here = is_shown & !is.na(below) & (below < 0.025 | below > 0.975))
# Until 2026-12-14 the check also required a row marked c on the synthetic
# data, so that 09's rule was seen to mark one. Since the households advised
# entered Model 2 (Max, 2026-12-14) the smallest coverage of a shown row lies
# just above 90% there, so no row is marked; the check prints that coverage, so
# that the margin is visible, and test_explained_branches.R forces the marks c
# and d through 09's tables.
smallest_shown <- min(marks_here$coverage_here[marks_here$is_shown], na.rm = TRUE)
outcomes <- c(outcomes, check(
  paste0("19: the choice follows its criterion, recomputed from the saved coverage (",
         choice_here, ", over ", nrow(judged_run), " rows), and so do the marks (c: ",
         sum(marks_here$c_here), ", d: ", sum(marks_here$d_here),
         "; the smallest coverage of a shown row ", sprintf("%.3f", smallest_shown), ")"),
  isTRUE(all.equal(explained_run$coverage_distance, distance_here)) &&
    identical(explained_run$share_interval, choice_here) &&
    identical(as.numeric(explained_run$judged),
              as.numeric(c(nrow(judged_run),
                           sum(round(judged_run$bounded * judged_run$n_estimates)),
                           unjudged_here))) &&
    identical(marks_here$low_coverage, marks_here$c_here) &&
    identical(marks_here$one_sided, marks_here$d_here) &&
    isTRUE(all.equal(marks_here$coverage[marks_here$is_shown],
                     marks_here$coverage_here[marks_here$is_shown])) &&
    (sum(marks_here$c_here) > 0) == (smallest_shown < 0.9)
))

# Section 20: df of the pooled test of year x demand, per arm the coefficients
# that main adds to main_without_yd, counted here from their names
added_of_arm <- c()
for (arm_name in ARMS) {
  with_term <- readRDS(in_copy(file.path(MODELS_DIR, arm_name, "main", "results.rds")))
  without_term <- readRDS(in_copy(file.path(MODELS_DIR, arm_name, "main_without_yd",
                                            "results.rds")))
  added_of_arm[arm_name] <- length(setdiff(names(with_term$coefficients),
                                           names(without_term$coefficients)))
}
section_20 <- section_text(printed, "20")
rows_20 <- matched_rows(section_20, "^ *\\S+ +([0-9]+) .* (pooled|fw|nofw)$")
lines_20 <- matched_rows(section_20, "^   (fw|nofw): LR \\S+ on ([0-9]+) df")
expected_20 <- c(added_of_arm, pooled = sum(added_of_arm))
outcomes <- c(outcomes, check(
  "20: df of the pooled test and of each arm",
  nrow(rows_20) == 3 && all(as.numeric(rows_20[, 2]) == expected_20[rows_20[, 3]]) &&
    nrow(lines_20) == 2 && all(as.numeric(lines_20[, 3]) == expected_20[lines_20[, 2]])
))

section_13 <- section_lines(printed, "13", "nofw")

# The mixers per option, counted here from the answers of arm nofw: per expert,
# how many of the answered vignettes chose the option
of_arm <- run$answers %>%
  filter(arm == "nofw")
expected_mixers <- tibble()
for (option_name in unique(of_arm$option)) {
  per_expert <- of_arm %>%
    group_by(resp_uid) %>%
    summarise(chosen = sum(option == option_name), answered = n(), .groups = "drop")
  expected_mixers <- bind_rows(expected_mixers, tibble(
    option = option_name,
    never = sum(per_expert$chosen == 0),
    mixers = sum(per_expert$chosen > 0 & per_expert$chosen < per_expert$answered),
    in_all = sum(per_expert$chosen == per_expert$answered)
  ))
}
# The table of the options: the lines before the first fit's line
first_fit_line <- which(str_detect(section_13, "^   [a-z_]+: [0-9]+ coefficients"))[1]
table_parts <- str_match(section_13[seq_len(first_fit_line - 1)],
                         "^ *(.+?) +([0-9]+) +([0-9]+) +([0-9]+)$")
table_parts <- table_parts[!is.na(table_parts[, 1]), , drop = FALSE]
printed_mixers <- tibble(option = table_parts[, 2],
                         never = as.numeric(table_parts[, 3]),
                         mixers = as.numeric(table_parts[, 4]),
                         in_all = as.numeric(table_parts[, 5]))
mixers_compared <- expected_mixers %>%
  full_join(printed_mixers, by = "option", suffix = c("_expected", "_printed"),
            relationship = "one-to-one")
outcomes <- c(outcomes, check(
  paste0("13: never, mixers and in all per option in nofw, as counted here (",
         nrow(expected_mixers), " options)"),
  nrow(expected_mixers) >= 2 &&
    nrow(mixers_compared) == nrow(expected_mixers) &&
    isTRUE(all(mixers_compared$never_expected == mixers_compared$never_printed &
                 mixers_compared$mixers_expected == mixers_compared$mixers_printed &
                 mixers_compared$in_all_expected == mixers_compared$in_all_printed))
))

# The aggregates of 07 to 09 and 09's copy of Model 2 are of the fits on the
# drive, in both arms: the copy did not change a fingerprint
for (arm_name in ARMS) {
  of_fits_lines <- str_subset(section_lines(printed, "12", arm_name),
                              "is of these fits: ")
  outcomes <- c(outcomes, check(
    paste0("12: house.rds, spread.rds and explained.rds are of the fits of ", arm_name),
    length(of_fits_lines) == 3 && !any(str_detect(of_fits_lines, "FALSE"))
  ))
  outcomes <- c(outcomes, check(
    paste0("17: the effects of 09 are of the current Model 2 of ", arm_name),
    any(section_lines(printed, "17", arm_name) ==
          "   Of the current Model 2 and its jackknife: TRUE")
  ))
}

# The check of 14.5 (Max, 2026-12-06): sections 18 and 19 print, at the
# estimate, the values with the correction from the jackknife's and from the
# sandwich's variance as 08 and 09 saved them, every row: in 18 per fit and
# option, in 19 per comparison and option against the heat pump.
# str_squish(): one space between the words, so a row is compared without the
# widths of print()
spread_saved <- readRDS(in_copy(file.path(RESULTS_DIR, "spread.rds")))
explained_saved_145 <- readRDS(in_copy(file.path(RESULTS_DIR, "explained.rds")))
# The fits of 08 that section 18 prints, from its measures (r-reviewer of
# 2026-12-07: not a number written here, which a new fit would make wrong)
fits_18 <- length(unique(spread_saved$measures$model))
for (arm_name in ARMS) {
  # The options against the heat pump of the arm, from Model 1's results
  options_145 <- length(readRDS(in_copy(file.path(MODELS_DIR, arm_name, "house",
                                                  "results.rds")))$outcomes) - 1
  expected_18 <- spread_saved$sandwich_check %>%
    filter(arm == arm_name) %>%
    mutate(row = str_squish(paste(technology_1, small_text(var_house_jackknife, 3),
                                  small_text(var_house_sandwich, 3),
                                  small_text(sqrt(pmax(var_house_jackknife, 0)), 3),
                                  small_text(sqrt(pmax(var_house_sandwich, 0)), 3))))
  rows_18 <- str_squish(section_text(printed, "18", arm_name))
  outcomes <- c(outcomes, check(
    paste0("18, ", arm_name, ": the house's variance with each correction (14.5), ",
           "every fit and option (", nrow(expected_18), ")"),
    nrow(expected_18) == fits_18 * options_145 &&
      all(expected_18$row %in% rows_18) &&
      !any(str_detect(rows_18, fixed("not computed")))
  ))
  # The shares at the reference house (Max, 2026-12-09): below their heading, a
  # row per option with the three values as saved, averaged over the tastes,
  # with the median taste and the difference, each "estimate [low, high]",
  # written out here from spread.rds. The rows are looked for only in the
  # lines of their table, so that the shares over the houses cannot pass for
  # them
  in_reference <- spread_saved$measures %>%
    filter(arm == arm_name, model == "house",
           measure %in% c("share_average_reference", "share_median_reference",
                          "share_difference_reference")) %>%
    mutate(value = paste0(small_text(estimate, 3), " [", small_text(ci_low, 3), ", ",
                          small_text(ci_high, 3), "]"))
  expected_reference <- tibble(technology_1 = unique(in_reference$technology_1))
  for (measure_name in c("share_average_reference", "share_median_reference",
                         "share_difference_reference")) {
    one_measure <- in_reference %>%
      filter(measure == measure_name) %>%
      select(technology_1, value)
    names(one_measure)[2] <- measure_name
    expected_reference <- left_join(expected_reference, one_measure, by = "technology_1")
  }
  expected_reference <- expected_reference %>%
    mutate(row = str_squish(paste(technology_1, share_average_reference,
                                  share_median_reference, share_difference_reference)))
  lines_18_all <- section_text(printed, "18", arm_name)
  reference_start <- which(str_detect(lines_18_all, fixed("at the reference house, averaged")))
  reference_table <- c()
  if (length(reference_start) == 1) {
    # The heading of the table, then a row per option
    reference_table <- str_squish(lines_18_all[reference_start + 1 +
                                                 seq_len(nrow(expected_reference))])
  }
  outcomes <- c(outcomes, check(
    paste0("18, ", arm_name, ": the shares at the reference house, a row per option with ",
           "its three values as saved (", nrow(expected_reference), ")"),
    nrow(expected_reference) == options_145 + 1 && nrow(in_reference) == 3 * nrow(expected_reference) &&
      length(reference_start) == 1 && all(expected_reference$row %in% reference_table)
  ))
  if (arm_name == "fw") {
    planted_18 <- formatC(PLANTED_SHARE_DIFFERENCE, format = "g", digits = 3)
    outcomes <- c(outcomes, check(
      paste0("18, fw: the planted difference of the shares with the median taste ",
             "prints in scientific notation, as ", planted_18),
      any(str_detect(rows_18, fixed(paste0(" ", planted_18, " ["))))
    ))
  }
  expected_19_145 <- explained_saved_145$sandwich_check %>%
    filter(arm == arm_name, technology_2 == REFERENCE_OPTION) %>%
    mutate(row = str_squish(paste(technology_1, small_text(noise_part_jackknife, 3),
                                  small_text(noise_part_sandwich, 3),
                                  small_text(share_adjusted_jackknife, 3),
                                  small_text(share_adjusted_sandwich, 3),
                                  small_text(var_shift_jackknife, 3),
                                  small_text(var_shift_sandwich, 3))))
  rows_19_145 <- str_squish(section_text(printed, "19", arm_name))
  outcomes <- c(outcomes, check(
    paste0("19, ", arm_name, ": the noise part, (a) less it and the shift's variance ",
           "with each noise (14.5), every comparison and option (",
           nrow(expected_19_145), ")"),
    nrow(expected_19_145) == length(unique(explained_saved_145$explained$comparison)) *
      options_145 &&
      all(expected_19_145$row %in% rows_19_145) &&
      !any(str_detect(rows_19_145, fixed("not computed")))
  ))
  # Model 2's experts at their characteristics (Max, 2026-12-15; as estimated
  # since 2026-12-23): four tables, each looked for only in the lines below its
  # heading, a row per option of the arm with every value as 09 saved it
  # ("house ...": as 08 saved Model 1's), the estimate only, written out here
  tables_19 <- list(
    "in points, as estimated (tab_spread_characteristics" = c(
      "house prob_range_reference", "main pooled_range_reference",
      "main median_range_reference", "facts median_range_reference",
      "main prob_range_reference"
    ),
    "The percentiles of the box at the median, as shares:" = c(
      "main median_p10_reference", "main median_p25_reference",
      "main median_p50_reference", "main median_p75_reference",
      "main median_p90_reference"
    ),
    "with it at its median (tab_residual_taste)" = c(
      "main share_average", "main share_median", "main share_difference",
      "house share_median"
    ),
    "The same at the reference house:" = c(
      "main share_average_reference", "main share_median_reference",
      "main share_difference_reference", "house share_median_reference"
    )
  )
  saved_19 <- bind_rows(explained_saved_145$expert_spread, spread_saved$measures) %>%
    filter(arm == arm_name, technology_2 == REFERENCE_OPTION) %>%
    mutate(key = paste(model, measure),
           value = small_text(estimate, 3))
  for (heading in names(tables_19)) {
    expected_rows <- c()
    for (option in c(REFERENCE_OPTION, setdiff(ARM_OPTIONS[[arm_name]], REFERENCE_OPTION))) {
      of_option <- saved_19 %>%
        filter(technology_1 == option)
      # match(): the values in the order of the table's columns
      values <- of_option$value[match(tables_19[[heading]], of_option$key)]
      expected_rows <- c(expected_rows, str_squish(paste(c(option, values), collapse = " ")))
    }
    start <- which(str_detect(rows_19_145, fixed(heading)))
    printed_rows <- c()
    if (length(start) == 1) {
      # The names of the columns, then a row per option
      printed_rows <- rows_19_145[start + 1 + seq_along(expected_rows)]
    }
    outcomes <- c(outcomes, check(
      paste0("19, ", arm_name, ": Model 2's experts, \"", heading, "\": every option as saved"),
      length(expected_rows) == options_145 + 1 && !any(str_detect(expected_rows, "NA")) &&
        setequal(printed_rows, expected_rows)
    ))
  }
  # The noise's share of the variance of each option's predicted shift, for
  # Model 2 and for Model 2 without the prices and expectations, a computation
  # of its own from the measures of 09: tr(S V) is the noise part of (a) times
  # Model 1's variance, and the shift's variance before the noise is taken off
  # is var_shift plus it
  expected_noise <- c()
  for (fit_name in c("main", "facts")) {
    for (option in setdiff(ARM_OPTIONS[[arm_name]], REFERENCE_OPTION)) {
      of_option <- explained_saved_145$explained %>%
        filter(arm == arm_name, comparison == paste0("house_", fit_name),
               technology_1 == option, technology_2 == REFERENCE_OPTION)
      noise <- of_option$estimate[of_option$measure == "noise_part"] *
        of_option$estimate[of_option$measure == "var_smaller"]
      shift_variance <- of_option$estimate[of_option$measure == "var_shift"] + noise
      expected_noise <- c(expected_noise, paste(
        fit_name, option, small_text(shift_variance, 3), small_text(noise, 3),
        formatC(noise / shift_variance, format = "f", digits = 2)
      ))
    }
  }
  start <- which(str_detect(rows_19_145, fixed("its noise tr(S V) and the noise's share")))
  printed_noise <- c()
  if (length(start) == 1) {
    printed_noise <- rows_19_145[start + 1 + seq_len(2 * options_145)]
  }
  outcomes <- c(outcomes, check(
    paste0("19, ", arm_name, ": the noise's share of each option's predicted shift, ",
           "as computed here"),
    length(expected_noise) == 2 * options_145 && !any(str_detect(expected_noise, "NA")) &&
      setequal(printed_noise, expected_noise)
  ))
  # The warning of the coefficients one expert alone holds up: planted in nofw
  expected_warnings <- 0
  if (arm_name == "nofw") {
    expected_warnings <- 1
  }
  outcomes <- c(outcomes, check(
    paste0("19, ", arm_name, ": the warning of coefficients held up by one expert, in nofw only"),
    sum(str_detect(rows_19_145, fixed("held up by one expert alone"))) == expected_warnings &&
      sum(str_detect(rows_19_145, fixed("WARNING: 2 of Model 2's coefficients"))) ==
        expected_warnings
  ))
}

# 3. The control: groups of MIN_N experts print --------------------------------
# The same plants over MIN_N experts are shown, so the searches above find a
# planted value wherever the file prints it. The control's spread.rds and
# explained.rds have no check of 14.5, as files of 08 and 09 from before it
control <- check_file_with_plants(file.path(synthetic_dir, "test_check_results_10"),
                                  MIN_N, without_check_145 = TRUE)
control_text <- paste(control$printed, collapse = "\n")
cat("\nThe control, the same groups with", MIN_N, "experts:\n")
outcomes <- c(outcomes, check(
  "4: every planted mean and quartile is in the file",
  setequal(numbers_found(control_text, PLANTED_SECTION_4), PLANTED_SECTION_4)
))
outcomes <- c(outcomes, check(
  "4: the planted arm's mean of the age in nofw is in the file",
  any(section_lines(control$printed, "4") == paste0("      nofw, age: ", PLANTED_FILL))
))
outcomes <- c(outcomes, check(
  "4: the planted arm's mean of the log price of gas in nofw is in the file",
  any(section_lines(control$printed, "4") ==
        paste0("      nofw, log_price_gas: ", PLANTED_PRICE_FILL))
))
outcomes <- c(outcomes, check(
  "17: the planted probability and effect are in the file",
  setequal(texts_found(control_text, PLANTED_SECTION_17), PLANTED_SECTION_17)
))
outcomes <- c(outcomes, check(
  paste0("17: the effect without a count of its experts still prints as ", masked),
  length(texts_found(control_text, PLANTED_NO_COUNT)) == 0 &&
    any(str_detect(section_lines(control$printed, "17", "nofw"),
                   paste0("^ *profession_sweep +NA( +", masked, "){",
                          control$n_options, "} *$")))
))
for (arm_name in ARMS) {
  lines_18 <- section_text(control$printed, "18", arm_name)
  lines_19 <- section_text(control$printed, "19", arm_name)
  outcomes <- c(outcomes, check(
    paste0("18, ", arm_name, ": a file of 08 without the shares at the reference ",
           "house says they were not computed, and prints no table of them"),
    sum(str_detect(lines_18, fixed("at the reference house: not computed"))) == 1 &&
      !any(str_detect(lines_18, fixed("at the reference house, averaged")))
  ))
  outcomes <- c(outcomes, check(
    paste0("18 and 19, ", arm_name, ": files without the check of 14.5 say it was ",
           "not computed, and print no table of it"),
    sum(str_detect(lines_18, fixed("(14.5): not computed"))) == fits_18 &&
      sum(str_detect(lines_19, fixed("(14.5): not computed"))) ==
        length(unique(explained_saved_145$explained$comparison)) &&
      !any(str_detect(c(lines_18, lines_19),
                      "standard deviation at the estimate|at the estimate, the noise"))
  ))
  # Arm fw: a file of 09 without Model 2's experts at their characteristics;
  # arm nofw: one without the box at the median of 23 December
  expected_line_19 <- "at their characteristics: not computed"
  if (arm_name == "nofw") {
    expected_line_19 <- "residual taste at its median (23 December): run 09 again"
  }
  outcomes <- c(outcomes, check(
    paste0("19, ", arm_name, ": a file of 09 without Model 2's box at the median ",
           "says so, and prints no table of them"),
    sum(str_detect(lines_19, fixed(expected_line_19))) == 1 &&
      !any(str_detect(lines_19, fixed("tab_spread_characteristics"))) &&
      !any(str_detect(lines_19, fixed("noise's share")))
  ))
  # A file of 09 from before the bar on the experts per parameter (2026-12-25)
  lines_19b <- section_text(control$printed, "19b", arm_name)
  outcomes <- c(outcomes, check(
    paste0("19b, ", arm_name, ": a file of 09 without the bar on the experts per ",
           "parameter asks for 09 again, and flags no comparison"),
    sum(lines_19b == paste0(
      "   09 did not judge the comparisons by the bar of ", MIN_EXPERTS_PER_PARAMETER,
      " experts per parameter of config.R (its bar: none, as it ran before 2026-12-25), ",
      "so its tab_blank_robustness may show a column on a subsample of the experts ",
      "that the bar leaves empty, or the reverse. Run 09 again.")) == 1 &&
      !any(str_detect(lines_19b, fixed("BELOW THE BAR"))) &&
      sum(str_detect(lines_19b, "^   (house_main_dummies|complete_cases) \\(")) == 2
  ))
}

if (!all(outcomes)) {
  cat("Planted values found in the first file:",
      paste(c(found_4, found_17), collapse = ", "), "\n")
  stop(sum(!outcomes), " of ", length(outcomes), " checks failed; the files: ",
       run$check_file, ", ", control$check_file)
}
cat("\nAll", length(outcomes), "checks passed\n")
