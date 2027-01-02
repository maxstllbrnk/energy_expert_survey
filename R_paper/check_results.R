################################################################################
# check_results.R — a text summary of a run of the paper's scripts, for someone
#                   without access to the secure drive
# Inputs : REPORT_DIR/sample_flow.rds, unread_values.rds, price_rule.rds;
#          CLEAN_DATA_DIR/reference_values.rds and answers.rds;
#          MODELS_DIR/<arm>/cells.rds and nesting.rds (section 7);
#          MODELS_DIR/<arm>/<fit>/results.rds,
#          code_state.rds, jackknife.rds, newton_check.rds, thin_check.rds,
#          band.rds (main_band) and jackknife/results.rds; for section 14c, in
#          arm fw, jackknife_moves.rds of each fit and thin_check_moves.rds and
#          model.rds of Model 2, data of the experts; RESULTS_DIR/house.rds,
#          spread.rds and explained.rds (07 to 09), the last two with the
#          values of 14.5 (the corrections from the sandwich's variance, a
#          check; Max, 2026-12-06). QUICK_RUN in config.R picks paper/quick/.
# Outputs: CHECK_FILE (check_results.txt in the folder of the run), the same as
#          the console
# Checks : no answer, no text and no respondent ID. Counts and shares print as
#          they are, however small (Max, 2026-12-04). A mean or a quartile over
#          fewer than MIN_N experts prints as "<10": the effects of 09 over the
#          experts of a profession, and, should 02 ever let one through, a
#          reference value or the arm's mean that fills a blank (project
#          profile, "Confidential data"); a median of section 14c over fewer
#          than MIN_N experts stops that section instead. Sections 14 and 14c
#          print numbers of each expert a check left out, unnamed: their moves
#          (Max, 2026-12-06, decisions of 3 December, 15.7 (b)), their
#          effective draws (Max, 2026-12-07, 21.4 (a)), and their moves with
#          their likelihood simulated again (Max, 2026-12-07, 22.3 (iv)), with
#          their share with the fit's draws and the change of its log (Claude's
#          additions, agreed by Max on 2026-12-07, decisions 24.2 (a)), an
#          exception of the profile (22.3 (i), 23.3 (a), 24.2 (c)); where such
#          an expert stands in a fit or the arm prints as a share of its
#          experts, with a band at either end that holds more experts than the
#          rows printed (22.3 (ii)); a check of
#          section 14 chooses its experts by their moves and shows them in that
#          order, and their shares of a variance can show that one of them has
#          a fit's largest move (Max, 2026-12-07, decisions 23.3).
#          R_paper/tests/test_check_results.R plants the masked cases, an extreme
#          answer and the ends of a fit and of the arm.
################################################################################
# To have a run checked by Claude: source this script and share
# check_results.txt. It reads only what the scripts 01 to 09 saved and changes
# nothing. A section that cannot be shown says why, and the others follow;
# warnings and messages go into the file too. Coefficients, standard errors,
# the standard deviations and correlations of the constants and the measures
# of questions 2 and 3 are printed as they are, as they rest on the whole
# estimation sample: an exception to the minimum cell (project profile, Max,
# 2026-11-14). The effects of the house in Model 1 are those of one expert at
# the reference values, as the model has no term of the expert, and print as
# they are too.
source(file.path("R_paper", "setup.R"))

# 1. Settings ------------------------------------------------------------------
# The pairs of fits of which one nests the other are FIT_NESTS
# (functions/model_exhibits.R), which 06 compares on the larger fit's
# likelihood (nesting.rds, section 7)
# The measures of 08 per option against the heat pump, in the order printed;
# mor_over_demand_200, the median odds ratio over the house's at 200 kWh/m² as
# a distance from 1, since 2026-12-14 (decisions of 3 December, 37.8 (b)), and
# mor_over_demand_70, the same for the step from 70 to 120 kWh/m², since
# 2026-12-28 (Max), and mor_over_demand_full, for the whole range from 70 to 200
# kWh/m², since 2027-01-02; a file of 08 from before has no row of them
SPREAD_MEASURES <- c("sd", "mor", "var_house", "icc", "share_house", "share_expert",
                     "share_noise", "or_demand_70", "or_demand_200",
                     "mor_over_demand_70", "mor_over_demand_200",
                     "mor_over_demand_full")
# The measures of 09, in the order printed; mor_same, the median odds ratio of two
# experts with the same characteristics, since 2026-12-28 (asked for by Max): a
# file of 09 from before has no row of it
EXPLAINED_MEASURES <- c("var_smaller", "var_larger", "var_shift", "share_residual",
                        "noise_part", "share_adjusted", "share_within", "mor_same")

#' A count as the file shows it: the number, however small (Max, 2026-12-04:
#' the minimum cell is there so that no answer can be assigned to an expert,
#' which a count does not do)
count_shown <- function(n) {
  if (is.na(n)) {
    return("could not be counted")
  }
  format(n, big.mark = ",")
}

#' A count of experts with its noun: "1 expert", "1,887 experts"
experts_shown <- function(n) {
  if (isTRUE(n == 1)) {
    return("1 expert")
  }
  paste(count_shown(n), "experts")
}

#' A coefficient as "estimate (z)"
estimate_with_z <- function(estimate, z, digits) {
  # formatC(format = "f"): the number with exactly `digits` decimals
  paste0(formatC(estimate, format = "f", digits = digits), " (",
         formatC(z, format = "f", digits = 1), ")")
}

#' A prediction with its standard error, "mean (se)". A mean over experts prints
#' as "<10" unless it rests on at least MIN_N experts: a mean of the model's
#' predictions over a few experts says much about each (Claude's recommendation
#' after the r-reviewer, agreed by Max on 2026-12-04, project profile). Without
#' a count (n_experts NULL or NA) it prints as "<10" too, so that the mask fails
#' closed (project profile). over_experts = FALSE: one expert at the reference
#' values (the effects of 07), not a mean over experts.
mean_with_se <- function(mean, se, n_experts, digits, over_experts = TRUE) {
  text <- paste0(formatC(mean, format = "f", digits = digits), " (",
                 formatC(se, format = "f", digits = digits), ")")
  text[is.na(mean)] <- "--"
  if (over_experts) {
    if (is.null(n_experts)) {
      n_experts <- NA
    }
    text[is.na(n_experts) | n_experts < MIN_N] <- paste0("<", MIN_N)
  }
  text
}

#' A number as text, to `digits` significant digits, in scientific notation
#' where it is small: setup.R turns that notation off (scipen), so a p of
#' 1e-100 would print with a hundred digits, and a column of a table with one
#' value of 1e-12 would give every row twelve decimals
#'
#' @param x numeric vector
#' @param digits significant digits
#' @return character vector, "NA" where x is missing
format_small <- function(x, digits) {
  # formatC(format = "g"): the shorter of fixed and scientific notation, padded
  # with spaces in front; trimws(): the text without the spaces at its ends
  trimws(formatC(x, format = "g", digits = digits))
}

#' An estimate with its interval, "estimate [low, high]", three significant
#' digits; "estimate [unbounded]" where a bound is infinite (a ratio of 09
#' whose denominator cannot be told from 0, 14.16.1 (b) and the rule agreed
#' with it)
estimate_with_interval <- function(estimate, low, high) {
  text <- paste0(format_small(estimate, 3), " [", format_small(low, 3), ", ",
                 format_small(high, 3), "]")
  unbounded <- is.infinite(low) | is.infinite(high)
  text[unbounded] <- paste0(format_small(estimate[unbounded], 3), " [unbounded]")
  text[is.na(low) | is.na(high)] <- format_small(estimate[is.na(low) | is.na(high)], 3)
  text
}

#' How far the mean of the Krinsky-Robb draws lies from the estimate, in Monte
#' Carlo standard errors of that mean: the standard deviation of the draws, as
#' 08 and 09 saved it, over the root of their number, as text. Near 0 where the
#' draws centre on the estimate (rule (a) of 2026-12-05). The standard
#' deviation is the saved one, never one read from the interval shown, which
#' the rule of 14.16.1 can make unbounded; "not saved" where the file has none
#' (08 or 09 before 5 December).
draws_off_centre <- function(estimate, draw_mean, draw_sd, n_draws) {
  off_centre <- round((draw_mean - estimate) / (draw_sd / sqrt(n_draws)), 1)
  if_else(is.na(off_centre), "not saved", as.character(off_centre))
}

#' The state of the code that record_code_state() recorded: "as committed",
#' "changed", or "unknown" where git could not be asked
code_state_text <- function(state) {
  if (isTRUE(state$git_clean)) {
    return("as committed")
  }
  if (isFALSE(state$git_clean)) {
    return("changed")
  }
  "unknown"
}

#' The state of the code that made a saved check: its commit and whether the
#' code was as committed; "code not recorded" where the check predates the field
check_state_text <- function(state) {
  if (is.null(state)) {
    return("code not recorded")
  }
  paste0("code at git ", state$git_commit, ", ", code_state_text(state))
}

#' Whether a check of 06 (newton_check.rds, thin_check.rds) is the one whose
#' maxima the fit's jackknife holds: of the same steps, and among the checks
#' that jackknife_with_maxima() took. A field that is missing reads as no.
check_in_jackknife <- function(check, jackknife, arm_name) {
  if (!is.null(jackknife) &&
      identical(check$jackknife_fingerprint, jackknife$fingerprint) &&
      isTRUE(check$fingerprint %in% jackknife$check_fingerprints)) {
    return("yes")
  }
  paste0("NO: the check and the jackknife are of different runs; run 06 ",
         arm_name, " again")
}

#' A field of results.rds, or NA if it is not there
value_or_na <- function(x) {
  if (is.null(x) || length(x) == 0) NA else x
}

#' The line of section 22 on the second start of the final run with importance
#' sampling (Max, 2026-12-08, decisions 28.3.2 (b)), from the second start that
#' replicate_draws() saved for arm THIN_CHECK$arm (NULL where it saved none):
#' where Model 2 ended from its start along the element of L that few experts
#' carry, and whether it returned to the reported maximum. It returned where it
#' converged with a log-likelihood within 0.001 of the reported one and every
#' coefficient within 0.01 jackknife standard errors (Claude's reading, open,
#' decisions 33); otherwise it ended above the reported log-likelihood, below
#' it, or at it but elsewhere, where the likelihood is about flat between the
#' two. A function, so that the test can give it every case
#' (R_paper/tests/test_final_check.R).
second_start_line <- function(second) {
  head <- "   The second start (decisions 28.3.2 (b)): "
  if (is.null(second)) {
    return(paste0(head, "not recorded"))
  }
  if (!is.na(second$error)) {
    return(paste0(head, "stopped with an error, which 11's log names"))
  }
  log_likelihood_gap <- second$log_likelihood - second$log_likelihood_reported
  verdict <- "it did not converge"
  if (second$converged) {
    if (abs(log_likelihood_gap) < 1e-3 && second$largest_gap < 0.01) {
      verdict <- "it returns to the reported maximum"
    } else if (log_likelihood_gap >= 1e-3) {
      verdict <- "ANOTHER MAXIMUM, ABOVE THE REPORTED ONE"
    } else if (log_likelihood_gap <= -1e-3) {
      verdict <- "another maximum, below the reported one"
    } else {
      verdict <- paste("it ends at the reported log-likelihood but away from the reported",
                       "maximum: the likelihood is about flat between the two")
    }
  }
  paste0(head, "Model 2 of arm ", THIN_CHECK$arm, " on the run's draws, from ",
         second$element, " moved ", SECOND_START_SE, " jackknife standard errors towards 0 (",
         format_small(second$estimate, 3), " to ", format_small(second$start_value, 3),
         "): it ends at ", format_small(second$maximum_value, 3), ", its log-likelihood ",
         formatC(log_likelihood_gap, format = "e", digits = 1),
         " from the reported, the largest gap of a coefficient ",
         format_small(second$largest_gap, 2), " jackknife standard errors (",
         second$largest_gap_coefficient, "); ", verdict)
}

#' A table in full, without row numbers
print_table <- function(x) {
  print(as.data.frame(x), row.names = FALSE, right = TRUE)
}

#' A note under a table, broken into lines
print_note <- function(...) {
  # strwrap(): breaks a long text into lines of at most `width`
  cat(strwrap(paste(...), width = 150, indent = 3, exdent = 3), sep = "\n")
}

# guarded() and section(), which keep the summary going when a part of it fails
# and bring warnings and messages into the file, are in
# R_paper/functions/text_summary.R.

# 2. The summary ---------------------------------------------------------------
# sink(split = TRUE): everything printed goes to the file and the console
# max.print: an R session may print 1,000 values only and cut a wide table there
old_options <- options(width = 250, max.print = 1e6)
sink(CHECK_FILE, split = TRUE)
tryCatch({
  # system(intern = TRUE): runs a command and returns what it prints
  git_commit <- tryCatch(
    system("git rev-parse --short HEAD", intern = TRUE),
    error = function(e) NA_character_
  )
  # basename(): the last part of a path
  cat("R_paper/check_results.R,", format(Sys.time(), "%Y-%m-%d %H:%M"),
      "| run:", basename(RUN_DIR), "| QUICK_RUN:", QUICK_RUN,
      "| synthetic data:", USE_SYNTHETIC_DATA,
      "| code now at git", git_commit, "| MIN_N:", MIN_N, "\n")
  cat("Counts and shares print as they are, however small (Max, 2026-12-04); a",
      "mean over fewer than", MIN_N, "experts prints as <", MIN_N, ".\n", sep = " ")

  cat("\n\n==================== the sample ====================\n")
  reference_values <- NULL
  guarded(failure = "The reference values could not be read:", code = {
    reference_values <- readRDS(file.path(CLEAN_DATA_DIR, "reference_values.rds"))
  })
  answers <- NULL
  guarded(failure = "The answers could not be read:", code = {
    answers <- readRDS(file.path(CLEAN_DATA_DIR, "answers.rds"))
  })
  # The code of who the complete cases of each arm are (02_define_sample.R,
  # since 2026-12-24), for the fits on them in section 7; missing before
  complete_hash <- NULL
  guarded(failure = "The flow of the sample could not be read:", code = {
    complete_hash <- readRDS(file.path(REPORT_DIR, "sample_flow.rds"))$complete_hash
  })
  # The aggregates of 07 to 09, each missing where its script has not run
  aggregates <- list()
  for (file_name in c("house", "spread", "explained")) {
    aggregate_file <- file.path(RESULTS_DIR, paste0(file_name, ".rds"))
    if (file.exists(aggregate_file)) {
      guarded(failure = paste0(file_name, ".rds could not be read:"), code = {
        aggregates[[file_name]] <- readRDS(aggregate_file)
      })
    }
  }

  section("1. From the started questionnaires to the sample (02_define_sample.R)", {
    sample_flow <- readRDS(file.path(REPORT_DIR, "sample_flow.rds"))
    cat("   Written", as.character(sample_flow$date), "\n")
    flow <- sample_flow$flow
    for (i in seq_len(nrow(flow))) {
      lost_text <- ""
      if (i > 1) {
        lost_text <- paste0(" | fewer than the line above by: ",
                            count_shown(flow$lost[i]))
      }
      cat("   ", flow$step[i], ": ", count_shown(flow$n[i]), lost_text,
          "\n", sep = "")
    }
    cat("   The sample by arm and profession:\n")
    by_arm <- sample_flow$by_arm
    for (i in seq_len(nrow(by_arm))) {
      cat("      ", as.character(by_arm$arm[i]), ", ",
          as.character(by_arm$expert_group[i]), ": ",
          count_shown(by_arm$experts[i]), "\n", sep = "")
    }
    cat("   Experts by the number of vignettes they answered:\n")
    answered <- sample_flow$answered
    for (i in seq_len(nrow(answered))) {
      cat("      ", as.character(answered$arm[i]), ", ", answered$n_answered[i],
          " answered: ", count_shown(answered$experts[i]), "\n", sep = "")
    }
    cat("   Experts whose state is that of their NUTS 3 code, not that of the ",
        "lookup of postcodes: ", count_shown(sample_flow$n_state_moved),
        "\n", sep = "")
    # The rule of 2026-12-18: a bound decided after a look at the data prints
    # how many answers it hits. Missing, not 0, where 02 ran before it.
    cat("   Answers to Q10a above ", formatC(HOUSEHOLDS_MAX, format = "d", big.mark = ","),
        " households, which count as not stated (Max, 2026-12-18), by arm and ",
        "profession:\n", sep = "")
    above_bound <- sample_flow$households_above_bound
    if (is.null(above_bound)) {
      cat("      not recorded: 02_define_sample.R ran before 2026-12-18\n")
    } else {
      for (i in seq_len(nrow(above_bound))) {
        cat("      ", as.character(above_bound$arm[i]), ", ",
            as.character(above_bound$expert_group[i]), ": ",
            count_shown(above_bound$answers[i]), "\n", sep = "")
      }
    }
    # The same rule for the bounds of the stated prices, a factor of 4 around
    # the median since 2026-12-24 (Max; 5 until then): the prices stated, those
    # outside the bounds, which count as not stated, and of them those that only
    # the narrower bounds hit
    cat("   Stated prices outside the cleaning's bounds, which count as not ",
        "stated, by fuel, arm and profession (newly: inside the bounds of a ",
        "factor of 5 that held until 2026-12-24):\n", sep = "")
    not_usable <- sample_flow$prices_not_usable
    if (is.null(not_usable)) {
      cat("      not recorded: 02_define_sample.R ran before 2026-12-24\n")
    } else {
      for (i in seq_len(nrow(not_usable))) {
        cat("      ", not_usable$fuel[i], ", ", as.character(not_usable$arm[i]), ", ",
            as.character(not_usable$expert_group[i]), ": stated ",
            count_shown(not_usable$stated[i]), ", not usable ",
            count_shown(not_usable$not_usable[i]), ", newly ",
            count_shown(not_usable$newly_not_usable[i]), "\n", sep = "")
      }
    }
    # The sample of the fits on the complete cases (house_complete and
    # main_complete, section 19b)
    cat("   Experts without a blank in any question behind a term of Model 2 (the ",
        "complete cases, a robustness check of how a blank is filled; Max, ",
        "2026-12-24), by arm and profession:\n", sep = "")
    complete_cases <- sample_flow$complete_cases
    if (is.null(complete_cases)) {
      cat("      not recorded: 02_define_sample.R ran before 2026-12-24\n")
    } else {
      for (i in seq_len(nrow(complete_cases))) {
        cat("      ", as.character(complete_cases$arm[i]), ", ",
            as.character(complete_cases$expert_group[i]), ": ",
            count_shown(complete_cases$complete[i]), " of ",
            count_shown(complete_cases$experts[i]), "\n", sep = "")
      }
    }
  })

  section(paste0("2. What the raw stage could not read as a label, a number or a ",
                 "date (01_clean_data.R)"), {
    unread_file <- file.path(REPORT_DIR, "unread_values.rds")
    if (!file.exists(unread_file)) {
      cat("   No unread_values.rds: the raw stage has not run with R_paper (a ",
          "synthetic run has none)\n", sep = "")
    } else {
      unread_values <- readRDS(unread_file)
      cat("   A label: a code that the syntax file does not list. Expected: ",
          "LimeSurvey's code for \"other\" in Q6 (firm_radius) and Q22 ",
          "(dem_education), and a soft-launch \"weiß nicht\" in Q7's ranks 1 ",
          "to 5 (cust_rank1 to cust_rank5)\n", sep = "")
      cat("   Variables converted: ", nrow(unread_values), "; with a value that ",
          "could not be read: ", sum(unread_values$unread > 0), "\n", sep = "")
      with_unread <- unread_values %>%
        filter(unread > 0)
      for (i in seq_len(nrow(with_unread))) {
        cat("      ", with_unread$variable[i], " (", with_unread$kind[i], "): ",
            count_shown(with_unread$unread[i]), " of ",
            count_shown(with_unread$answered[i]), " answered\n", sep = "")
      }
    }
  })

  section(paste0("3. The rule of 95%: answered, in % of the completers of each ",
                 "arm and of the arm's experts in the sample; the households ",
                 "advised (Q10a, routed, in Model 2 by argument since ",
                 "2026-12-14) in % of the energy advisers and chimney sweeps ",
                 "whom Q2 routed to it"), {
    # The shares as they are (Max, 2026-12-04; until then NA below MIN_N)
    availability <- reference_values$availability %>%
      mutate(pct_of_completers = round(100 * share_answered, 1),
             pct_in_sample = round(100 * share_answered_in_sample, 1)) %>%
      select(candidate, question, variable, blank, rule, arm, completers,
             pct_of_completers, in_sample, pct_in_sample, passes)
    print_table(availability)
  })

  section(paste0("4. The reference values over the sample: where the models are ",
                 "centred and what fills a blank"), {
    cat("   Written ", as.character(reference_values$date), "; experts: ",
        reference_values$n_experts, " (",
        paste(names(reference_values$n_experts_by_arm),
              reference_values$n_experts_by_arm, collapse = ", "), ")\n", sep = "")
    # A mean or a quartile over fewer than MIN_N answers prints as "<10";
    # 02_define_sample.R stops before one would, so this is the second guard
    masked <- paste0("<", MIN_N)
    cat("   Stated prices, cent per kWh:\n")
    prices <- reference_values$prices %>%
      mutate(mean = as.character(round(mean, 2)), q25 = as.character(round(q25, 2)),
             q75 = as.character(round(q75, 2)))
    prices$mean[prices$n < MIN_N] <- masked
    prices$q25[prices$n < MIN_N] <- masked
    prices$q75[prices$n < MIN_N] <- masked
    print_table(prices)
    continuous <- tibble(variable = "hdd", n = reference_values$hdd$n,
                         mean = reference_values$hdd$mean,
                         q25 = reference_values$hdd$q25,
                         q75 = reference_values$hdd$q75)
    for (variable in names(reference_values$covariates)) {
      covariate <- reference_values$covariates[[variable]]
      continuous <- bind_rows(continuous, tibble(
        variable = variable, n = covariate$n, mean = covariate$mean,
        q25 = covariate$q25, q75 = covariate$q75
      ))
    }
    continuous <- continuous %>%
      mutate(mean = as.character(signif(mean, 4)), q25 = as.character(signif(q25, 4)),
             q75 = as.character(signif(q75, 4)))
    continuous$mean[continuous$n < MIN_N] <- masked
    continuous$q25[continuous$n < MIN_N] <- masked
    continuous$q75[continuous$n < MIN_N] <- masked
    cat("   Degree days and the continuous characteristics:\n")
    print_table(continuous)
    # A fill that is a mean prints as "<10" where it rests on fewer than MIN_N
    # answers of the arm's experts in the sample (the availability table counts
    # them), or where they cannot be counted; a share prints as it is
    cat("   What fills a blank, by arm (a mean, a share, or a share per level):\n")
    availability <- reference_values$availability
    for (arm_name in names(reference_values$arm_values)) {
      fill <- reference_values$arm_values[[arm_name]]
      for (variable_name in names(fill)) {
        # The mean of the log price that fills a blank price (since
        # 2026-12-24) is counted on the stated prices, price_<fuel>_kwh
        counted_variable <- variable_name
        if (variable_name %in% paste0("log_price_", ARM_FUELS[[arm_name]])) {
          counted_variable <- paste0(sub("^log_", "", variable_name), "_kwh")
        }
        of_variable <- availability$arm == arm_name &
          availability$variable == counted_variable
        answers_behind <- round(availability$in_sample[of_variable] *
                                  availability$share_answered_in_sample[of_variable])
        is_mean <- !any(availability$blank[of_variable] %in%
                          c("the group's share", "the group's shares",
                            "the group's share of each change"))
        # A share per level carries the level's name; a mean or a share, none
        fill_values <- signif(fill[[variable_name]], 3)
        fill_text <- paste(fill_values, collapse = "; ")
        if (!is.null(names(fill_values))) {
          fill_text <- paste(names(fill_values), fill_values, collapse = "; ")
        }
        if (is_mean && !isTRUE(answers_behind >= MIN_N)) {
          fill_text <- masked
        }
        cat("      ", arm_name, ", ", variable_name, ": ", fill_text, "\n", sep = "")
      }
    }
  })

  section(paste0("5. The aggregates of 07 to 09 (RESULTS_DIR): when written, the ",
                 "state of the code, and whether they are of this sample"), {
    if (length(aggregates) == 0) {
      cat("   None: 07 to 09 have not run\n")
    }
    for (file_name in names(aggregates)) {
      state <- aggregates[[file_name]]$code_state
      changed_text <- ""
      if (isFALSE(state$git_clean)) {
        changed_text <- paste0(" (", paste(trimws(state$git_changed_files),
                                           collapse = ", "), ")")
      }
      cat("   ", file_name, ".rds: written ", format(state$recorded, "%Y-%m-%d %H:%M"),
          ", code at git ", state$git_commit, ", ", code_state_text(state),
          changed_text, "; of the sample of the reference values: ",
          identical(aggregates[[file_name]]$sample_hash, reference_values$sample_hash),
          "\n", sep = "")
    }
    print_note("Whether they are of the fits now on the drive: per arm, in section 12.")
  })

  # 3. One summary per arm -----------------------------------------------------
  for (arm_name in ARMS) {
    est_dir <- file.path(MODELS_DIR, arm_name)
    cat("\n\n==================== arm", arm_name, "====================\n")
    guarded(failure = "This arm could not be summarised:", code = {

      cells <- NULL
      cells_file <- file.path(est_dir, "cells.rds")
      if (file.exists(cells_file)) {
        cells <- readRDS(cells_file)
      }

      section(paste0("6. The experts behind each value of a characteristic x ",
                     "option, and behind each side of a 0/1 term with one ",
                     "coefficient for all options (06_estimate_models.R, before ",
                     "the estimation)"), {
        if (is.null(cells)) {
          cat("   No cells.rds: 06_estimate_models.R has not run for this arm\n")
        } else {
          # Thin: fewer than MIN_N experts with the value chose the option, so
          # that coefficient rests on few experts. A 0/1 term with one
          # coefficient for all options has two rows, its value 1: the experts
          # with the term at 1 who ever chose an option where it is 1 ("its
          # options"), and one where it is 0 ("the other options"). An empty
          # cell stops the run. A value of a characteristic is the answer, or
          # for the heating at home the group of the models; in brackets the
          # term that is 1 at that value, or "the base" where none is, so that
          # a recoding cannot change unseen which side a cell is (2026-12-06,
          # when the main customers' base became the private households).
          thin_cells <- cells %>%
            filter(experts_choosing < MIN_N)
          cat("   Cells: ", nrow(cells), "; with fewer than ", MIN_N,
              " experts choosing: ", nrow(thin_cells), "; with one: ",
              sum(cells$experts_choosing == 1), "; empty: ",
              sum(cells$experts_choosing == 0), "\n", sep = "")
          for (i in seq_len(nrow(thin_cells))) {
            side <- ""
            if (is.na(thin_cells$term[i])) {
              side <- " (the base)"
            } else if (thin_cells$term[i] != thin_cells$characteristic[i]) {
              side <- paste0(" (", thin_cells$term[i], " = 1)")
            }
            cat("      ", thin_cells$characteristic[i], " = ", thin_cells$value[i],
                side, " x ", thin_cells$option[i], ": ",
                count_shown(thin_cells$experts_choosing[i]), " of ",
                count_shown(thin_cells$experts[i]), " experts with the value\n",
                sep = "")
          }
        }
      })

      # The fits, smallest first, so that a fit comes after those it nests. Each
      # is read on its own, so that one file that cannot be read (a run may be
      # writing it) does not take the other fits with it.
      results <- list()
      # list.dirs(): the folders inside a folder
      for (model_folder in list.dirs(est_dir, recursive = FALSE)) {
        results_file <- file.path(model_folder, "results.rds")
        if (file.exists(results_file)) {
          guarded(failure = paste0("The results of ", basename(model_folder),
                                   " could not be read:"), code = {
            results[[basename(model_folder)]] <- readRDS(results_file)
          })
        }
      }
      if (length(results) == 0) {
        stop("no fit of this arm has results")
      }
      n_parameters <- integer(0)
      for (model_name in names(results)) {
        n_parameters[model_name] <- results[[model_name]]$fit$n_parameters
      }
      # order(): the positions that sort the values
      results <- results[order(n_parameters, names(results))]
      model_names <- names(results)

      section("7. The fits: formula, fit and convergence", {
        for (model_name in model_names) {
          r <- results[[model_name]]
          cat(strwrap(paste0(model_name, " (", r$label, "), reference option ",
                             r$reference, ": ", r$formula),
                      width = 150, indent = 3, exdent = 7), sep = "\n")
        }
        # gain_over_start: the log-likelihood gained over the fit it started
        # from, which it nests, so it is >= 0. trace_ratio: tr(H^-1 B) per
        # parameter, near 1 in a well-specified model. same_experts: the fit
        # was estimated on the experts who are in sample.rds now. It says who
        # they are, not what they answered: after a change to the cleaning,
        # 06_estimate_models.R estimates again the fits whose data changed.
        # For a fit on the complete cases (COMPLETE_CASE_FITS), who are part of
        # the arm's experts: on the complete cases of sample.rds now.
        # code_state: whether the files of R_paper/ were as committed when the
        # fit was made (code_state.rds beside it): "as committed", "changed"
        # (the files are listed below the table), "unknown" where git could not
        # be asked, "not recorded" for a fit made before the record existed or
        # whose results were computed again without it.
        fit_table <- tibble()
        changed_files <- character(0)
        root_gradient <- character(0)
        for (model_name in model_names) {
          r <- results[[model_name]]
          state_file <- file.path(est_dir, model_name, "code_state.rds")
          code_state <- "not recorded"
          if (file.exists(state_file)) {
            state <- readRDS(state_file)
            code_state <- code_state_text(state)
            if (isFALSE(state$git_clean)) {
              # trimws(): the text without the spaces at its ends
              changed_files[model_name] <- paste(trimws(state$git_changed_files),
                                                 collapse = ", ")
            }
          }
          diagnostics <- r$diagnostics
          log_lik_start <- as.numeric(
            value_or_na(diagnostics$log_likelihood_start)
          )
          minutes <- as.numeric(value_or_na(diagnostics$minutes_estimation))
          same_experts <- "unknown"
          if (!is.null(reference_values)) {
            same_experts <- as.character(identical(
              r$sample_hash, reference_values$sample_hash[[arm_name]]
            ))
          }
          if (model_name %in% COMPLETE_CASE_FITS) {
            same_experts <- "unknown"
            if (!is.null(complete_hash)) {
              same_experts <- as.character(identical(r$sample_hash,
                                                     complete_hash[[arm_name]]))
            }
          }
          fit_table <- bind_rows(fit_table, tibble(
            fit = model_name,
            experts = r$fit$n_experts,
            answers = r$fit$n_choices,
            same_experts = same_experts,
            parameters = r$fit$n_parameters,
            draws = r$fit$n_draws_per_expert,
            kr_draws = r$n_draws_kr,
            log_lik = round(r$fit$log_likelihood, 1),
            start_from = as.character(value_or_na(diagnostics$start_from)),
            gain_over_start = round(r$fit$log_likelihood - log_lik_start, 1),
            mcfadden_r2 = round(r$fit$mcfadden_r2, 3),
            bic = round(r$fit$bic, 1),
            trace_ratio = round(r$fit$trace_hinv_b / r$fit$n_parameters, 2),
            code = diagnostics$code,
            iterations = diagnostics$iterations,
            scaled_gradient = format_small(diagnostics$scaled_gradient, 2),
            smallest_eigen = format_small(diagnostics$smallest_eigenvalue, 2),
            condition = format_small(diagnostics$condition_number, 2),
            minutes = round(minutes),
            date = as.character(r$date),
            git = as.character(value_or_na(r$git_commit)),
            code_state = code_state
          ))
          root_gradient[model_name] <- format_small(sqrt(diagnostics$scaled_gradient), 2)
        }
        print_table(fit_table)
        for (model_name in names(changed_files)) {
          cat("   ", model_name, ", files not as committed: ",
              changed_files[[model_name]], "\n", sep = "")
        }
        # Each fit against the fits it nests (FIT_NESTS), on its own simulated
        # likelihood at the nested fit's maximum (nesting.rds of 06,
        # nested_fit_gains(); Max, 2026-12-09, decisions 34.3 (i)), and its own
        # log-likelihood against the nested fit's own, which with importance
        # sampling come from draws placed by different proposals but for the
        # pairs that differ by year x demand (29.6 (b) (iii)). The verdict
        # reads the gain on one likelihood only, and says how far below 0.
        # A partial run may have no pair with both fits' results.
        nesting <- nested_fit_gains(est_dir, results)
        if (nrow(nesting$pairs) == 0) {
          cat("   No pair of a fit and a fit it nests has results in this arm, so no table ",
              "of the fits against the fits they nest\n", sep = "")
        } else {
          cat("   The larger fit against each fit it nests, on its own simulated likelihood ",
              "(nesting.rds of 06): gain, its log-likelihood at its maximum less that at the ",
              "smaller fit's maximum with the added coefficients at 0, below 0 if the larger ",
              "fit is not at its maximum; draws, \"same\" where both fits have the same draws ",
              "and weights, \"own proposals\" where each places its draws by its own ",
              "proposals; gain_across, its log-likelihood less the smaller fit's own, which ",
              "with own proposals also holds the difference of two simulations:\n", sep = "")
          if (nesting$source == "plain draws") {
            cat("   No nesting.rds (a run of 06 before 9 December): on plain draws, where ",
                "every fit has the same draws, from the fits' own log-likelihoods\n", sep = "")
          }
          if (nesting$source %in% c("missing", "of other fits")) {
            cat("   nesting.rds is ", nesting$source, ", so no gain on one likelihood and no ",
                "verdict: run 06_estimate_models.R ", arm_name, " again\n", sep = "")
          }
          print_table(nesting$pairs %>%
                        mutate(gain = round(gain, 2),
                               gain_across = round(gain_across, 2)) %>%
                        select(smaller, larger, added_parameters, draws, gain, gain_across,
                               note))
        }
        # sqrt(g' H^-1 g) bounds how far the estimate can lie from the true
        # maximum in any one coefficient, in model-based standard errors
        # (Cauchy-Schwarz): |(H^-1 g)_k| <= sqrt((H^-1)_kk) sqrt(g' H^-1 g)
        print_note("The square root of the scaled gradient is the most the",
                   "estimate can lie from the maximum of its likelihood in any",
                   "one coefficient, in model-based standard errors: ",
                   paste0(names(root_gradient), " ", root_gradient,
                          collapse = ", "))
        # The final run with importance sampling (decisions 27.5.1 (b), 31 and
        # 32): per fit, the fit whose plain maximum its proposals were built
        # at, the last diagonal element of L there in jackknife standard errors
        # and whether the proposals took the mirror, the experts whose modes
        # have a gradient above IMPORTANCE_MODE_TOLERANCE, the median of the
        # experts' Newton steps, and the experts' effective draws at the
        # maximum: their median and 10th percentile, and how many rest on
        # fewer than 100 and 500, as section 22 summarises them for the
        # replicates. From model.rds (refine_draws()), as the results of
        # post_estimation(), an unchanged copy, do not carry them; a fit
        # without proposals says so.
        if (IMPORTANCE_FINAL) {
          importance_table <- tibble()
          for (model_name in model_names) {
            model_file <- file.path(est_dir, model_name, "model.rds")
            info <- NULL
            if (file.exists(model_file)) {
              info <- readRDS(model_file)$fit_info$importance
            }
            if (is.null(info)) {
              importance_table <- bind_rows(importance_table,
                                            tibble(fit = model_name, built_at = "no proposals"))
              next
            }
            # A median or a 10th percentile over the experts needs MIN_N of
            # them (project profile, "Confidential data"; r-reviewer,
            # 2026-12-08), as in section 22b
            if (results[[model_name]]$fit$n_experts < MIN_N) {
              stop("fit ", model_name, ": a median or a 10th percentile of the effective ",
                   "draws would rest on fewer than ", MIN_N, " experts")
            }
            importance_table <- bind_rows(importance_table, tibble(
              fit = model_name,
              built_at = info$built_at,
              last_ratio = format_small(info$last_ratio, 2),
              mirror = info$mirror_last,
              modes_off = info$modes_off,
              newton_steps = info$median_newton_steps,
              effective_median = round(info$effective[["median"]]),
              effective_p10 = round(info$effective[["p10"]]),
              below_100 = info$effective[["below_100"]],
              below_500 = info$effective[["below_500"]]
            ))
          }
          cat("   Importance sampling on ", N_DRAWS_FINAL, " draws per expert, the proposals ",
              "built at the maxima on ", N_DRAWS_PLAIN, " plain draws:\n", sep = "")
          print_table(importance_table)
        }
      })

      section("8. Recommendations in the estimation sample: answers and % of the answers", {
        # From the smallest fit on all experts of the arm: the fits on the
        # complete cases (COMPLETE_CASE_FITS) count part of them
        fit_of_all <- setdiff(model_names, COMPLETE_CASE_FITS)[1]
        if (is.na(fit_of_all)) {
          stop("no fit on all experts of this arm has results")
        }
        shares_table <- tibble(option = results[[fit_of_all]]$outcomes)
        counts <- results[[fit_of_all]]$choice_counts
        shares_table$answers <- as.numeric(counts[shares_table$option])
        shares_table$pct <- round(100 * shares_table$answers / sum(counts), 1)
        print_table(shares_table)
      })

      # The coefficients, each with its term and option (NA: one coefficient
      # for all options), as coefficient_parts() reads them. Each fit on its
      # own, as above. The robustness fits (ROBUSTNESS_FITS) are printed next
      # to the fit they are compared with, in sections 14b and 14d only.
      coefficients <- tibble()
      for (model_name in setdiff(model_names, ROBUSTNESS_FITS)) {
        guarded(failure = paste0("The coefficients of ", model_name,
                                 " could not be read:"), code = {
          r <- results[[model_name]]
          terms <- coefficient_parts(r)$terms
          coefficients <- bind_rows(coefficients, terms %>%
            left_join(r$coefficient_table, by = "parameter",
                      relationship = "one-to-one") %>%
            mutate(model = model_name))
        })
      }

      section("9. Coefficients common to all options: estimate (z, sandwich)", {
        common <- coefficients %>%
          filter(is.na(technology)) %>%
          mutate(value = estimate_with_z(estimate, z, 3)) %>%
          select(column, model, value) %>%
          pivot_wider(names_from = model, values_from = value,
                      values_fill = ".")
        if (nrow(common) == 0) {
          cat("   none\n")
        } else {
          print_table(common)
        }
      })

      section(paste0("10. Coefficients per option, against the reference ",
                     "option: estimate (z, sandwich)"), {
        for (model_name in unique(coefficients$model)) {
          cat("  ", model_name, "\n")
          print_table(coefficients %>%
                        filter(model == model_name, !is.na(technology)) %>%
                        mutate(value = estimate_with_z(estimate, z, 2)) %>%
                        select(column, technology, value) %>%
                        pivot_wider(names_from = technology, values_from = value,
                                    values_fill = "."))
        }
      })

      section(paste0("11. Random constants: standard deviations [95% ",
                     "Krinsky-Robb interval, sandwich], and correlations"), {
        sds <- tibble()
        correlation_notes <- character(0)
        for (model_name in model_names) {
          constants <- results[[model_name]]$constant_table
          # sub(): replaces the first match of a pattern, here the prefix
          sds <- bind_rows(sds, constants %>%
            filter(type == "sd") %>%
            transmute(constant = sub("^sd\\.", "", parameter),
                      model = model_name,
                      value = paste0(round(estimate, 2), " [",
                                     round(ci_low_kr, 2), ", ",
                                     round(ci_high_kr, 2), "]")))
          correlations <- constants %>%
            filter(type == "cor")
          high <- correlations %>%
            filter(abs(estimate) > 0.9)
          high_text <- "none"
          if (nrow(high) > 0) {
            high_text <- paste0(sub("^cor\\.", "", high$parameter), " ",
                                round(high$estimate, 2), " [",
                                round(high$ci_low_kr, 2), ", ",
                                round(high$ci_high_kr, 2), "]",
                                collapse = "; ")
          }
          correlation_notes <- c(correlation_notes, paste0(
            model_name, ": ", nrow(correlations), " correlations, from ",
            round(min(correlations$estimate), 2), " to ",
            round(max(correlations$estimate), 2),
            "; above 0.9 in absolute value: ", high_text
          ))
        }
        print_table(sds %>%
                      pivot_wider(names_from = model, values_from = value,
                                  values_fill = "."))
        cat(strwrap(correlation_notes, width = 150, indent = 3, exdent = 7),
            sep = "\n")
      })

      # The jackknife of each fit, and the experts behind each coefficient
      # (functions/jackknife.R); each fit on its own, as above
      mixers <- NULL
      if (!is.null(answers)) {
        mixers <- option_mixers(answers %>%
                                  filter(arm == arm_name))
      }
      jackknives <- list()
      support <- list()
      for (model_name in model_names) {
        jackknife_file <- file.path(est_dir, model_name, "jackknife.rds")
        if (file.exists(jackknife_file)) {
          guarded(failure = paste0("The jackknife of ", model_name,
                                   " could not be read:"), code = {
            jackknives[[model_name]] <- readRDS(jackknife_file)
          })
        }
        # The robustness fits are left out: cells.rds counts the cells on the
        # data and the terms of Models 1 and 2, and theirs differ (other
        # prices in main_band, more terms in main_dummies, fewer experts on the
        # complete cases; r-reviewer, 2026-12-06, for main_band; section 13
        # says so). Section 14d counts the thin cells of main_dummies and
        # main_complete, which 06 saves beside them.
        if (!is.null(cells) && !is.null(mixers) && !model_name %in% ROBUSTNESS_FITS) {
          guarded(failure = paste0("The experts behind the coefficients of ",
                                   model_name, " could not be counted:"), code = {
            support[[model_name]] <- coefficient_cells(results[[model_name]], cells,
                                                       mixers)
          })
        }
      }

      section(paste0("12. The standard errors: model-based (the inverse Hessian), ",
                     "the cluster-robust sandwich and the jackknife over experts ",
                     "(CV3, one Newton step per expert)"), {
        if (length(jackknives) == 0) {
          stop("no fit of this arm has a jackknife: run 06_estimate_models.R")
        }
        summary_table <- tibble()
        for (model_name in names(jackknives)) {
          jackknife <- jackknives[[model_name]]
          se <- jackknife$se
          summary_table <- bind_rows(summary_table, tibble(
            fit = model_name,
            of_these_results = identical(
              jackknife$fingerprint,
              jackknife_fingerprint(results[[model_name]], jackknife$h)
            ),
            experts = jackknife$n_experts,
            minutes = jackknife$minutes,
            replaced = value_or_na(jackknife$replaced),
            not_converged = value_or_na(jackknife$not_converged),
            not_pos_definite = jackknife$not_positive_definite,
            hessian_difference = formatC(jackknife$hessian_difference, format = "e",
                                         digits = 1),
            cv3_cv3j = round(jackknife$largest_mean_move, 3),
            median_sw_model = round(median(se$se_sandwich / se$se_model), 3),
            median_jk_sw = round(median(se$se_jackknife / se$se_sandwich), 3),
            largest_jk_sw = round(max(se$se_jackknife / se$se_sandwich), 2),
            fewest_effective = round(min(se$effective_experts), 1)
          ))
        }
        print_table(summary_table)
        print_note(
          "of_these_results: the jackknife is of the fit's results now.",
          "replaced: the experts whose true maxima, computed by the checks of",
          "section 14, replace their one steps in the jackknife that 07 to 09 draw",
          "from and that this section shows (se_jackknife; se_steps: the steps",
          "alone; 17.6 (ii) (b)); not_converged: maxima that did not converge, whose",
          "experts keep their steps; NA: a jackknife before 6 December.",
          "not_pos_definite: experts for whom H - H_g is not positive definite",
          "(their move from the generalised inverse). hessian_difference: how far",
          "the experts' parts of the Hessian are from the saved Hessian",
          "(relative; 06 stops above 1e-6). cv3_cv3j: the largest mean move over",
          "the coefficients, in jackknife standard errors: how far CV3 and CV3J",
          "can differ. The medians and the largest ratio: over the coefficients.",
          "fewest_effective: of all coefficients, the fewest experts that",
          "effectively carry one, (sum of the moves^2)^2 / sum of the moves^4."
        )
        # Whether 07 to 09 ran on these fits: their aggregates record each
        # fit's copy with the jackknife's variance
        for (file_name in names(aggregates)) {
          recorded <- aggregates[[file_name]]$fingerprints[[arm_name]]
          current <- c()
          for (fit_name in names(recorded)) {
            current[fit_name] <- !is.null(jackknives[[fit_name]]) &&
              identical(recorded[[fit_name]],
                        copy_fingerprint(results[[fit_name]], jackknives[[fit_name]]))
          }
          cat("   ", file_name, ".rds is of these fits: ",
              paste0(names(current), " ", current, collapse = ", "), "\n", sep = "")
        }
        # Per fit, the coefficients whose standard errors differ most: the six
        # largest ratios of the sandwich's to the model-based (decisions of 3
        # December, section 9) and the six largest of the jackknife's to the
        # sandwich's. head(): the first rows.
        for (model_name in names(jackknives)) {
          ratios <- jackknives[[model_name]]$se
          # A jackknife before 6 December has no standard errors of the steps
          # alone: they read as missing (project profile)
          if (!"se_steps" %in% names(ratios)) {
            ratios$se_steps <- NA_real_
          }
          ratios <- ratios %>%
            mutate(sw_model = se_sandwich / se_model,
                   jk_model = se_jackknife / se_model,
                   jk_sw = se_jackknife / se_sandwich)
          if (!is.null(support[[model_name]])) {
            ratios <- ratios %>%
              left_join(support[[model_name]] %>%
                          select(parameter, fewest, alone),
                        by = "parameter", relationship = "one-to-one")
          }
          largest_sandwich <- ratios %>%
            arrange(desc(sw_model)) %>%
            head(6)
          largest_jackknife <- ratios %>%
            arrange(desc(jk_sw)) %>%
            head(6)
          shown <- bind_rows(largest_sandwich, largest_jackknife) %>%
            distinct(parameter, .keep_all = TRUE) %>%
            mutate(estimate = format_small(estimate, 3),
                   se_model = format_small(se_model, 3),
                   se_sandwich = format_small(se_sandwich, 3),
                   se_jackknife = format_small(se_jackknife, 3),
                   se_steps = format_small(se_steps, 3),
                   sw_model = round(sw_model, 2), jk_model = round(jk_model, 2),
                   jk_sw = round(jk_sw, 2),
                   effective_experts = round(effective_experts, 1)) %>%
            select(-se_centred)
          cat("   ", model_name, ": the six largest ratios sandwich / model-based ",
              "and the six largest jackknife / sandwich\n", sep = "")
          print_table(shown)
        }
      })

      section(paste0("13. Who carries the coefficients: per option, the experts who ",
                     "never chose it, chose it in some but not all of their answered ",
                     "vignettes (the mixers, on whom its variance rests) and in all; ",
                     "per fit, the coefficients on fewer than ", MIN_N, " experts"), {
        if (is.null(mixers)) {
          stop("the answers could not be read")
        }
        n_experts_arm <- n_distinct(answers$resp_uid[answers$arm == arm_name])
        print_table(mixers %>%
                      mutate(never = n_experts_arm - experts_choosing,
                             in_all = experts_choosing - mixers) %>%
                      select(option, never, mixers, in_all))
        for (model_name in names(support)) {
          of_fit <- support[[model_name]]
          thin <- of_fit %>%
            filter(fewest < MIN_N) %>%
            arrange(fewest, parameter)
          cat("   ", model_name, ": ", nrow(of_fit), " coefficients; on fewer than ",
              MIN_N, " experts: ", nrow(thin), "; held up by one expert alone: ",
              sum(of_fit$alone), "\n", sep = "")
          if (nrow(thin) > 0) {
            print_table(thin)
          }
        }
        print_note(
          "fewest: the smallest count among the cells the coefficient compares",
          "(section 6: the experts with a value who ever chose the option, or the",
          "heat pump; the two sides of a 0/1 term with one coefficient), December's",
          "count (the experts with the term in the option's rows, and those of them",
          "who chose it), and for an element of L the mixers of its options. cells:",
          "how many cells of section 6 the coefficient compares: 4 for a value of a",
          "characteristic with a few values (the value and the base, each at the",
          "option and at the heat pump), 2 for a 0/1 term with one coefficient for",
          "all options, 0 where December's count or the mixers are all there is.",
          "alone: fewest is 1, so the coefficient has no estimate without that",
          "expert; the tables show no jackknife standard error for it, and the",
          "jackknife's Wald test leaves out the direction the cell leaves without",
          "an estimate. main_band is not counted here, nor are main_dummies,",
          "house_complete and main_complete: cells.rds counts the cells on the data",
          "and the terms of Models 1 and 2 (section 14d for the last three)."
        )
      })

      section(paste0("14. The true maxima without a few experts, against their one ",
                     "steps: in arm nofw, Models 1 and 2, the experts of the cells of ",
                     "fewer than ", MIN_N, " experts behind a coefficient, the three ",
                     "with the largest moves and 20 drawn at random (decisions of 3 ",
                     "December, 14.2, 15.3 (c)); in arm fw, Model 2, the experts who ",
                     "carry half of the jackknife variance of an element of L that few ",
                     "experts carry, and their stated prices (15.7, 17.6 (i)); per fit, ",
                     "how much the standard errors change with these maxima in place ",
                     "of the steps, as 07 to 09 now draw from (17.6 (ii) (b))"), {
        newton_shown <- FALSE
        for (model_name in NEWTON_CHECK$fits) {
          check_file <- file.path(est_dir, model_name, "newton_check.rds")
          if (!file.exists(check_file)) {
            next
          }
          newton_shown <- TRUE
          check <- readRDS(check_file)
          if (!"largest_parameter" %in% names(check$checks)) {
            cat("   ", model_name, ": the check predates 15.3 (c) of 6 December: run 06 ",
                arm_name, " again\n", sep = "")
            next
          }
          # table(): how many experts of each kind
          kinds <- table(factor(check$checks$kind,
                                levels = c("thin cell", "largest move", "drawn at random")))
          # The maxima whose columns of L were turned back to the estimate's
          # signs (Max, 2026-12-08, Q7 (a)); a check saved before reads as not
          # recorded, never as 0 (project profile)
          turned_text <- "not recorded (the check predates 8 December)"
          if ("columns_turned" %in% names(check$checks)) {
            turned_text <- as.character(sum(check$checks$columns_turned > 0))
          }
          cat("   ", model_name, ", computed ", as.character(check$date), " in ",
              formatC(check$minutes, format = "f", digits = 1), " minutes, ",
              check_state_text(check$code_state), ": ",
              experts_shown(kinds[["thin cell"]]), " of the thin cells, ",
              kinds[["largest move"]], " with the ",
              "largest moves, ", kinds[["drawn at random"]], " drawn at random, of ",
              count_shown(check$n_experts), "; not converged: ",
              sum(!check$checks$converged), "; with a column of L turned back: ",
              turned_text, "\n", sep = "")
          # Whether these are the maxima in the jackknife of 07 to 09: a run of
          # 06 that stopped between the check and the jackknife leaves them
          # apart (r-reviewer, 2026-12-06)
          cat("   These maxima are those in the jackknife of 07 to 09: ",
              check_in_jackknife(check, jackknives[[model_name]], arm_name), "\n",
              sep = "")
          # formatC(format = "e"): the number in scientific notation
          print_table(check$checks %>%
                        mutate(scaled_gradient = formatC(scaled_gradient, format = "e",
                                                         digits = 1),
                               largest_difference = formatC(largest_difference,
                                                            format = "f", digits = 3),
                               log_likelihood_gain = formatC(log_likelihood_gain,
                                                             format = "e", digits = 2)) %>%
                        select(kind, rank, converged, iterations, scaled_gradient,
                               largest_difference, largest_parameter,
                               log_likelihood_gain))
          # The experts drawn at random show whether the step errs outside the
          # thin cells too (15.3 (c)). Each expert's gap prints in the rows
          # above, so the summary prints no largest gap, a maximum of single
          # experts' values, and a median only over at least MIN_N experts,
          # "<10" otherwise (project profile, "Confidential data"; r-reviewer,
          # 2026-12-07)
          by_kind <- check$checks %>%
            group_by(kind) %>%
            summarise(experts = n(),
                      median = median(largest_difference),
                      above_0.1 = sum(largest_difference > 0.1))
          cat("   The gap between a step and its true move, in jackknife standard ",
              "errors of the steps, by kind:\n", sep = "")
          print_table(by_kind %>%
                        mutate(median = if_else(experts >= MIN_N,
                                                formatC(median, format = "f", digits = 3),
                                                paste0("<", MIN_N))))
          cat("   The true maximum lies at most ", format_small(check$centre_shift, 2),
              " jackknife standard errors from the estimate in any coefficient\n",
              sep = "")
        }
        if (newton_shown) {
          print_note(
            "largest_difference: per expert, the largest gap between the one step",
            "and the true move (from the true maximum without the expert to the true",
            "maximum with all), over the coefficients, in jackknife standard errors",
            "of the steps; largest_parameter: the coefficient of that gap.",
            "log_likelihood_gain: how much higher the maximum without the expert lies",
            "than the step. By kind: the median gap over at least", MIN_N, "experts, and",
            paste0("\"<", MIN_N, "\""), "over fewer; above_0.1: how many gaps lie above",
            "0.1. A thin cell: fewer than", MIN_N, "experts behind a",
            "coefficient (section 13), whose experts are all left out one at a time,",
            "but an expert who alone fills a cell. The experts drawn at random show",
            "whether the step errs outside the thin cells too; if it does widely, the",
            "next step would be the true jackknife for every expert of the arm (15.3).",
            "With a column of L turned back: the maxima that landed on the mirrored L,",
            "as the likelihood is about the same when every element of a column of L",
            "changes sign; since 8 December such a column is turned back to the",
            "estimate's signs before the move is taken (Q7 (a))."
          )
        } else if (arm_name == NEWTON_CHECK$arm) {
          cat("   No check of the step: run 06 ", arm_name, " again\n", sep = "")
        } else {
          cat("   No check of the Newton step for the experts of the thin cells: it runs ",
              "in arm ", NEWTON_CHECK$arm, " only (15.3 (c))\n", sep = "")
        }

        # The element of L that few experts carry (15.7 (b), 17.6 (i)), in arm
        # fw's Model 2
        thin_file <- file.path(est_dir, THIN_CHECK$fit, "thin_check.rds")
        if (!file.exists(thin_file)) {
          if (arm_name == THIN_CHECK$arm) {
            cat("   No check of the element of L that few experts carry: run 06 ",
                arm_name, " again (15.7)\n", sep = "")
          } else {
            cat("   No check of an element of L that few experts carry: it runs in arm ",
                THIN_CHECK$arm, " only (15.7)\n", sep = "")
          }
        } else {
          thin <- readRDS(thin_file)
          if (is.null(thin$together)) {
            cat("   The check of the element of L that few experts carry predates 17.6 ",
                "(i) of 6 December: run 06 ", arm_name, " again\n", sep = "")
          } else {
            # The cleaning's rule of the prices, for the factor its note names
            price_settings <- readRDS(file.path(REPORT_DIR, "price_rule.rds"))$settings
            cat("\n   ", thin$name, ", computed ", as.character(thin$date), " in ",
                formatC(thin$minutes, format = "f", digits = 1), " minutes, ",
                check_state_text(thin$code_state), ": ", thin$element,
                ", the element of L in the row of ", thin$row_option, " and the column of ",
                thin$column_option, ", estimate ", format_small(thin$estimate, 3), "\n",
                sep = "")
            cat("   These maxima are those in the jackknife of 07 to 09: ",
                check_in_jackknife(thin, jackknives[[THIN_CHECK$fit]], arm_name), "\n",
                sep = "")
            cat("   Effectively carried, (sum of the moves^2)^2 / sum of the moves^4, of ",
                count_shown(thin$n_experts), " experts: the element by ",
                format_small(thin$effective_element[["steps"]], 3), " with the steps and ",
                format_small(thin$effective_element[["maxima"]], 3), " with the maxima; ",
                "the variance of the taste for ", thin$row_option, " by ",
                format_small(thin$effective_variance[["steps"]], 3), " and ",
                format_small(thin$effective_variance[["maxima"]], 3),
                " (the notes of 09 quote the numbers with the maxima, 17.6 (iii))\n",
                sep = "")
            cat("   Left out one at a time: ", experts_shown(thin$n_chosen), ", carrying ",
                formatC(100 * thin$carried_steps, format = "f", digits = 1),
                "% of its jackknife variance with their steps and ",
                formatC(100 * thin$carried_maxima, format = "f", digits = 1),
                "% with their maxima (as many as carry ",
                formatC(100 * thin$share, format = "f", digits = 0), "%, at most ",
                count_shown(thin$max_experts), ")\n", sep = "")
            print_table(thin$checks %>%
                          mutate(share_of_variance_pct = formatC(100 * share_of_variance,
                                                                 format = "f", digits = 2),
                                 scaled_gradient = formatC(scaled_gradient, format = "e",
                                                           digits = 1),
                                 element_step = format_small(element_step, 3),
                                 element_maximum = format_small(element_maximum, 3),
                                 variance_step = format_small(variance_step, 3),
                                 variance_maximum = format_small(variance_maximum, 3),
                                 log_likelihood_gain = formatC(log_likelihood_gain,
                                                               format = "e", digits = 2)) %>%
                          select(rank, share_of_variance_pct, converged, iterations,
                                 scaled_gradient, element_step, element_maximum,
                                 variance_step, variance_maximum, log_likelihood_gain))
            together <- thin$together
            cat("   Without all those left out, at once (converged: ", together$converged,
                ", scaled gradient ", formatC(together$scaled_gradient, format = "e",
                                              digits = 1),
                "): the element moves by ", format_small(together$element_move, 3),
                " standard errors (the sum of their moves one at a time: ",
                format_small(together$element_sum_steps, 3), " with the steps, ",
                format_small(together$element_sum_maxima, 3), " with the maxima); ",
                "the variance by ", format_small(together$variance_move, 3), " (",
                format_small(together$variance_sum_steps, 3), ", ",
                format_small(together$variance_sum_maxima, 3), ")\n", sep = "")
            # The maxima whose columns of L were turned back to the estimate's
            # signs (Max, 2026-12-08, Q7 (a)); a check saved before reads as
            # not recorded, never as 0 (project profile)
            if ("columns_turned" %in% names(thin$checks) &&
                "columns_turned" %in% names(together)) {
              cat("   Maxima with a column of L turned back to the estimate's signs: ",
                  sum(thin$checks$columns_turned > 0), " of the ", nrow(thin$checks),
                  " one at a time; without all at once: ",
                  if_else(together$columns_turned > 0, "turned", "not turned"), "\n",
                  sep = "")
            } else {
              cat("   Maxima with a column of L turned back to the estimate's signs: not ",
                  "recorded (the check predates 8 December)\n", sep = "")
            }
            ses <- tibble(
              quantity = c("the element",
                           paste0("the variance of the taste for ", thin$row_option,
                                  " against the heat pump")),
              estimate = format_small(c(thin$estimate, thin$variance_estimate), 3),
              se_steps = format_small(c(thin$se_element[["steps"]],
                                        thin$se_variance[["steps"]]), 3),
              se_maxima = format_small(c(thin$se_element[["maxima"]],
                                         thin$se_variance[["maxima"]]), 3),
              change_pct = formatC(100 * (c(thin$se_element[["maxima"]] / thin$se_element[["steps"]],
                                            thin$se_variance[["maxima"]] / thin$se_variance[["steps"]]) - 1),
                                   format = "f", digits = 1)
            )
            cat("   The jackknife's standard errors with the steps and with these experts' ",
                "maxima in place of their steps:\n", sep = "")
            print_table(ses)
            cat("   The prices of ",
                paste(tolower(FUEL_LABELS[thin$fuels]), collapse = " and "),
                " that those left out stated (", experts_shown(thin$n_chosen),
                "), and the arm (", experts_shown(thin$n_experts), "):\n", sep = "")
            print_table(thin$counts %>%
                          mutate(fuel = FUEL_LABELS[fuel],
                                 arm_pct = formatC(100 * arm_share, format = "f", digits = 1)) %>%
                          select(fuel, kind, left_out = chosen, arm, arm_pct))
            print_note(
              "The experts whose one-step moves carry the largest shares of the",
              "element's jackknife variance are left out one at a time, and the",
              "likelihood without each is maximised (Max, 2026-12-06, 15.7 (b)); once",
              "more without all those left out, at once (17.6 (i)): if together they move the",
              "element much more than the sum of their moves one at a time, the element",
              "rests on them together. share_of_variance_pct: the expert's share of",
              "that variance, with the steps. element_step, element_maximum: the",
              "expert's move of the element with the one step and with the true maximum",
              "without the expert, measured from the true maximum with all, in the",
              "element's jackknife standard errors with the steps; variance_step,",
              "variance_maximum: the same for the variance of the taste for the row's",
              "option against the heat pump, the sum of the squares of its row of L, in",
              "its own standard errors. log_likelihood_gain: how much higher the",
              "maximum lies than the step. The experts are chosen by their steps, so",
              "the check cannot find an expert whose step understates the true move.",
              "The likelihood is about the same when every element of a column of L",
              "changes sign, so a maximum may land on the mirrored L; since 8 December",
              "such a column is turned back to the estimate's signs before the move is",
              "taken, and counted above (Q7 (a)). In a check saved before, an element",
              "that moves to about minus its estimate while the variance barely moves",
              "may be the mirrored L, not a change of the tastes.",
              "The prices: left blank; not usable by the cleaning's rule of the",
              "prices",
              paste0("(more than a factor of ", format_small(price_settings$valid_factor, 3),
                     " above or below the median), which the models"),
              "treat as blank; usable but",
              paste0("outside the band of a factor of ", format_small(thin$band, 3)),
              "around the cleaning's median (main_band, section 14b); an expected",
              "change left blank. Counts only: no price is printed. They describe",
              "these few experts and cannot show that their prices are the cause",
              "(17.6); the direct test is main_band."
            )
          }
        }

        # Per fit, how much the standard errors change with the true maxima in
        # place of the steps (jackknife_with_maxima(); the verdict of 14.16.2
        # (c), over every expert replaced in the fit; 17.6 (ii) (b))
        for (model_name in names(jackknives)) {
          jackknife <- jackknives[[model_name]]
          change <- jackknife$change
          if (is.null(change)) {
            next
          }
          verdict <- "within 10%"
          if (change$largest_se_change > 0.1) {
            verdict <- paste("ABOVE 10%: Max sees the numbers before anything that rests",
                             "on these standard errors is quoted")
          }
          cat("\n   ", model_name, ": the true maxima of ", experts_shown(jackknife$replaced),
              " replace their steps in the jackknife of 07 to 09 (",
              value_or_na(jackknife$not_converged), " not converged keep theirs); the ",
              "standard errors of the coefficients without the elements of L change by ",
              "at most ", round(100 * change$largest_change_coefficients, 1), "%, those ",
              "of the standard deviations and correlations of the tastes by at most ",
              round(100 * change$largest_change_tastes, 1), "%: ", verdict,
              " (14.9; 14.16.2 (c); 17.6 (ii) (b))\n", sep = "")
          cat("   Apart from the verdict, the elements of L: at most ",
              round(100 * change$largest_change_L, 1), "%\n", sep = "")
          changes <- bind_rows(
            tibble(kind = if_else(unname(change$is_L), "element of L", "coefficient"),
                   parameter = names(change$se_ratio),
                   change_pct = round(100 * (unname(change$se_ratio) - 1), 1)),
            tibble(kind = "taste",
                   parameter = names(change$taste_se_ratio),
                   change_pct = round(100 * (unname(change$taste_se_ratio) - 1), 1))
          )
          # The five largest changes of each kind
          largest <- tibble()
          for (kind_name in c("coefficient", "taste", "element of L")) {
            largest <- bind_rows(largest, changes %>%
                                   filter(kind == kind_name) %>%
                                   arrange(desc(abs(change_pct))) %>%
                                   head(5))
          }
          if (!is.null(support[[model_name]])) {
            largest <- largest %>%
              left_join(support[[model_name]] %>%
                          select(parameter, fewest),
                        by = "parameter", relationship = "one-to-one")
          }
          print_table(largest)
        }
        print_note(
          "The verdict (14.16.2 (c)) is taken on the coefficients other than the",
          "elements of L and on the tastes: sd.<option>, the standard deviation of the",
          "taste for the option against the heat pump; pair_sd.<option>:<option>, of",
          "the taste for one option against the other; cor.<option>:<option>, the",
          "correlation of the two tastes; their standard errors over Krinsky-Robb",
          "draws from both covariance matrices, from the same normal draws. The",
          "elements of L stand apart: the likelihood is the same when a whole column",
          "of L changes sign, so near a diagonal element of 0 the two signs of its",
          "column give about the same likelihood; it is not quadratic there and one",
          "step cannot follow it. fewest as in section 13; for an element of L, the mixers",
          "of its options."
        )
      })

      section(paste0("14b. Model 2 with the band of the stated prices (main_band; ",
                     "decisions of 3 December, 17.6 (iv)): a stated price outside ",
                     "half to twice the cleaning's median counted as not stated, a ",
                     "robustness check; its coefficients next to Model 2's, estimate ",
                     "(z, jackknife)"), {
        # main_band is a robustness check: where its fit or its jackknife
        # stopped with an error, 06 went on without it and band.rds says so
        # (r-reviewer, 2026-12-06). Its table is shown only where band.rds, the
        # results and the jackknives of main_band and main are of one run of 06.
        band_file <- file.path(est_dir, "main_band", "band.rds")
        band <- NULL
        if (file.exists(band_file)) {
          band <- readRDS(band_file)
        }
        problem <- NA_character_
        if (is.null(band)) {
          problem <- "no band.rds"
        } else if (is.null(band$error)) {
          problem <- "band.rds predates its record of errors"
        } else if (!is.na(band$error)) {
          problem <- paste0("its fit stopped with an error, and 06 went on without ",
                            "it: ", band$error)
        } else if (!is.na(band$jackknife_error)) {
          problem <- paste0("its jackknife stopped with an error, and 06 went on ",
                            "without it: ", band$jackknife_error)
        } else if (is.null(results$main_band) || is.null(results$main) ||
                   is.null(jackknives$main_band) || is.null(jackknives$main)) {
          problem <- "no results or no jackknife of main_band or main"
        } else if (!identical(band$fingerprint, results$main_band$fingerprint) ||
                   !identical(band$fingerprint_main, results$main$fingerprint) ||
                   !identical(jackknives$main_band$fingerprint,
                              jackknife_fingerprint(results$main_band,
                                                    jackknives$main_band$h)) ||
                   !identical(jackknives$main$fingerprint,
                              jackknife_fingerprint(results$main, jackknives$main$h))) {
          problem <- paste("band.rds, the results and the jackknives of main_band",
                           "and main are not all of one run of 06")
        }
        if (!is.na(problem)) {
          cat("   main_band is not shown: ", problem, ". Run 06 ", arm_name,
              " again for it.\n", sep = "")
        } else {
          cat("   The stated prices that the band of a factor of ",
              format_small(band$factor, 3), " counts as not stated, of ",
              count_shown(band$n_experts), " experts:\n", sep = "")
          print_table(band$counts %>%
                        mutate(fuel = FUEL_LABELS[fuel]) %>%
                        select(fuel, stated, below, above))
          cat("   Log-likelihoods (on other data, so not comparable as a test): main ",
              round(results$main$fit$log_likelihood, 1), ", main_band ",
              round(results$main_band$fit$log_likelihood, 1), "\n", sep = "")
          side_by_side <- jackknives$main$se %>%
            select(parameter, estimate_main = estimate, se_main = se_jackknife) %>%
            left_join(jackknives$main_band$se %>%
                        select(parameter, estimate_band = estimate, se_band = se_jackknife),
                      by = "parameter", relationship = "one-to-one") %>%
            mutate(main = estimate_with_z(estimate_main, estimate_main / se_main, 3),
                   main_band = estimate_with_z(estimate_band, estimate_band / se_band, 3),
                   # the change in Model 2's jackknife standard errors
                   change_in_se = formatC((estimate_band - estimate_main) / se_main,
                                          format = "f", digits = 2))
          print_table(side_by_side %>%
                        select(parameter, main, main_band, change_in_se))
          print_note(
            "change_in_se: main_band's estimate less Model 2's, in Model 2's jackknife",
            "standard errors. The main model keeps the prices as stated (Max,",
            "2026-12-04); the band is the robustness check of the list, fitted whatever",
            "the counts of section 14 show (17.6 (iv))."
          )
        }
      })

      section(paste0("14c. The element of L that few experts carry, from four sides ",
                     "(Max, 2026-12-07, decisions of 3 December, 21.4 (a) and 22.3 (iv)): ",
                     "its move without each expert the check of section 14 left out, in ",
                     "each fit; what the experts with the largest moves in Model 2 chose; ",
                     "how many of the simulation's draws carry the likelihood of those left ",
                     "out; and how their moves change with their likelihood simulated again"), {
        thin_file <- file.path(est_dir, THIN_CHECK$fit, "thin_check.rds")
        if (arm_name != THIN_CHECK$arm) {
          cat("   It runs in arm ", THIN_CHECK$arm, " only, with the check of the element ",
              "in section 14 (15.7)\n", sep = "")
        } else if (!file.exists(thin_file)) {
          cat("   No check of the element of L that few experts carry: run 06 ", arm_name,
              " again (15.7)\n", sep = "")
        } else if (is.null(answers)) {
          stop("the answers could not be read")
        } else {
          # functions/jackknife.R. It reads model.rds of the check's fit and the
          # moves beside the fits, which hold data of the experts, and returns
          # aggregates, but for the moves and effective draws of the experts the
          # check left out, unnamed; about a minute in a full run. Without the
          # fits on the complete cases (COMPLETE_CASE_FITS), which stand on part
          # of the arm's experts, so an expert the check left out need not be
          # among theirs.
          diagnostic <- thin_element_diagnostic(est_dir,
                                                setdiff(model_names, COMPLETE_CASE_FITS),
                                                readRDS(thin_file),
                                                answers %>%
                                                  filter(arm == arm_name))
          cat("   1. Without each expert the check of section 14 left out, the element ",
              diagnostic$element, " moves in each fit by (move, in that fit's jackknife ",
              "standard errors, those the tables use):\n", sep = "")
          print_table(diagnostic$fits %>%
                        mutate(estimate = format_small(estimate, 3),
                               se_jackknife = format_small(se_jackknife, 3),
                               effective_experts = format_small(effective_experts, 3),
                               move = format_small(move, 3),
                               share_pct = formatC(100 * share, format = "f", digits = 1)) %>%
                        select(fit, expert, estimate, se_jackknife, effective_experts, move,
                               share_pct, pct_larger))
          if (length(diagnostic$skipped) > 0) {
            cat("   Not shown: ", paste(diagnostic$skipped, collapse = "; "), "\n", sep = "")
          }
          cat("   2. What the ", diagnostic$n_top, " experts with the largest moves of the ",
              "element in ", THIN_CHECK$fit, " chose in their answered vignettes (top), and ",
              "the arm (", experts_shown(diagnostic$n_experts), "); counts of experts:\n",
              sep = "")
          print_table(diagnostic$patterns)
          cat("   Of the ", diagnostic$n_top, ", ", diagnostic$raise_top, " raise the element: ",
              "it falls without each of them\n", sep = "")
          cat("   3. How many of the ", count_shown(diagnostic$n_draws), " draws carry ",
              "each expert's likelihood, at the estimate of ", THIN_CHECK$fit, " (the ",
              "log-likelihood from the draws one at a time: ",
              formatC(diagnostic$log_likelihood[["draws"]], format = "f", digits = 1),
              "; of the fit: ",
              formatC(diagnostic$log_likelihood[["fit"]], format = "f", digits = 1),
              "):\n", sep = "")
          # The rows of one expert left out are no mean, as the moves of section 14
          # are not (Max, 2026-12-07, 21.4 (a) and 22.3 (i)); a median rests on at
          # least MIN_N experts, or thin_element_diagnostic() stops; it gives
          # pct_larger and arm_pct_fewer as text, a band at either end
          # (22.3 (ii))
          print_table(diagnostic$draws %>%
                        mutate(effective_draws = formatC(effective_draws, format = "f",
                                                         digits = 1),
                               draws_half = formatC(draws_half, format = "f", digits = 1),
                               experts = format(experts, big.mark = ",")))
          print_note(
            "1. move: the estimate without the expert less the estimate with all, in the",
            "fit's jackknife standard errors, those the tables use (in", THIN_CHECK$fit,
            "the true maximum where section 14 computed one that converged, elsewhere",
            "one Newton step); below 0, the element falls without the expert, who raises",
            "it. share_pct: the expert's share of the element's jackknife variance, the",
            "square of the move over the sum of the squares. pct_larger: the share of",
            "the fit's experts whose move is larger in size, in %, with a band at either",
            "end that holds more experts than the rows printed, so that this column does",
            "not show which expert has the fit's largest or smallest move. The check of",
            "section 14 chose its experts by their moves in", THIN_CHECK$fit, "and a",
            "share of the variance can show that one of them has a fit's largest move,",
            "as one above a half does (an exception of the project profile).",
            "effective_experts: (sum of the moves^2)^2 / sum of the moves^4. expert: the",
            "place in the order of the check of section 14. The experts are chosen by",
            "their moves in", THIN_CHECK$fit, "so their moves in the other fits are",
            "smaller in part by that choice: read where their weight grows also from",
            "effective_experts and pct_larger. 2.",
            "Counts of experts by what they chose; counts do not single out an expert,",
            "where a share of the variance by what was chosen would show the choices of",
            "an expert who carries much of it. 3. effective_draws: Kish's effective",
            "number of draws, 1 / the sum of the squared weights of the draws in the",
            "expert's simulated likelihood (each draw's probability of the expert's",
            "answers over the sum over the draws); draws_half: the fewest draws whose",
            "weights add up to half; arm_pct_fewer: the share of the arm's experts with",
            "fewer effective draws, in %, with a band at either end of the arm that",
            "holds more experts than the rows printed, so that the rows cannot show the",
            "arm's smallest or largest value. The draws are those",
            "of the estimation; a median or a percentile rests on at least", MIN_N,
            "experts, or the section stops. The effective draws are a proxy of the",
            "simulation error, not a measure of it: with a handful, the error of an",
            "expert's likelihood and score is large, and so may be the error of their",
            "move. The maxima of section 14 use the same draws; the final run, every",
            "fit on 5,000 draws (decisions 26), shows it against the drafts on 1,000",
            "in section 21 of its check file.",
            "A small number is also what any expert with",
            "a large pull shows, so it cannot tell an artefact of the draws from an",
            "expert whose answers are unusual (decisions 22.2); part 4 measures the",
            "part that comes from the expert's own draws."
          )
          cat("   4. The likelihood of each expert left out, simulated again on ",
              count_shown(diagnostic$n_new_draws), " draws of their own, the other experts ",
              "keeping the fit's ", count_shown(diagnostic$n_draws), " (moves in the ",
              "jackknife standard errors of ", THIN_CHECK$fit, ", those the tables use; ",
              "share in %):\n", sep = "")
          # Numbers of each expert the check of section 14 left out, unnamed, as
          # parts 1 and 3 print them (Max, 2026-12-07, decisions 22.3 (i), (iv)
          # and 23.3 (a))
          print_table(diagnostic$redraws %>%
                        mutate(move_fit = format_small(move_fit, 3),
                               move_new = format_small(move_new, 3),
                               first_half = format_small(first_half, 3),
                               second_half = format_small(second_half, 3),
                               share_fit = formatC(100 * share_fit, format = "f", digits = 1)) %>%
                        select(expert, quantity, move_fit, move_new, first_half, second_half,
                               share_fit))
          change_lines <- diagnostic$redraws %>%
            filter(quantity == "element")
          for (k in seq_len(nrow(change_lines))) {
            cat("   Expert ", change_lines$expert[k], ": the log-likelihood at the estimate ",
                "with the new draws less that with the fit's: ",
                format_small(change_lines$log_likelihood_change[k], 3), "\n", sep = "")
          }
          print_note(
            "4. quantity: the element, and the variance of the taste for the",
            diagnostic$row_option, "against the heat pump, the sum of the squares of",
            "its row of L. move_fit: the move without the expert as in part 1, with",
            "the draws of the estimation. move_new: the same with the expert's",
            "likelihood simulated again on", count_shown(diagnostic$n_new_draws),
            "draws of their own, the points of the estimation's Halton sequences that",
            "follow those of its last expert. The estimate without the expert does not",
            "involve that likelihood, so only the estimate with all experts moves: by",
            "one Newton step, the inverse of the information of all experts times the",
            "expert's score with the new draws less that with the fit's.",
            "first_half, second_half: move_new from each half of the new draws alone,",
            "two consecutive stretches of the same Halton sequences, not independent",
            "draws: where they agree with move_new, the new draws have settled, which",
            "does not say how large the simulation error is. share_fit: the expert's",
            "share of the jackknife variance with the fit's draws. None is given with",
            "the new draws, which change the other experts' moves too, the more the",
            "larger an expert's part of the information; part 4 does not compute that",
            "(24.2 (d)). How to read it: a move_new",
            "close to move_fit says that the expert's own draws do not make the",
            "expert's weight; one far from it says that they do, and the final run",
            "on 5,000 draws (decisions 26) decides (section 21 of its check file).",
            "The other experts keep the fit's",
            "draws, so",
            "part 4 cannot show what their draws do. A",
            "log-likelihood with the new draws below that with the fit's says that the",
            "fit's draws overstated the probability of the expert's answers, one",
            "above it that they understated it. The step",
            "is compared with full refits on the synthetic data in",
            "R_paper/tests/test_model_measures.R, section 16."
          )
        }
      })

      section(paste0("14d. The robustness fits of how a blank answer is treated (Max, ",
                     "2026-12-24): main_dummies, Model 2 with a dummy per fuel for a ",
                     "blank price and for a blank expected change, the coding until ",
                     "then; house_complete and main_complete, Models 1 and 2 on the ",
                     "experts without a blank, with their experts per parameter ",
                     "against the bar for a fit on a subsample of the experts; each ",
                     "next to the fit it is compared with, estimate (z, jackknife)"), {
        # As main_band, these are robustness checks: where a fit or its
        # jackknife stopped with an error, 06 went on without it and
        # robustness.rds beside the fit says so. A fit is shown only where that
        # file, its results and its jackknife, and those of the fit it is
        # compared with, are of one run of 06.
        compared_with <- c(main_dummies = "main", house_complete = "house",
                           main_complete = "main")
        for (fit_name in names(compared_with)) {
          base_name <- compared_with[[fit_name]]
          info_name <- ROBUSTNESS_INFO_FILE[[fit_name]]
          info_file <- file.path(est_dir, fit_name, info_name)
          info <- NULL
          if (file.exists(info_file)) {
            info <- readRDS(info_file)
          }
          fingerprint_base <- info[[paste0("fingerprint_", base_name)]]
          problem <- NA_character_
          if (is.null(info)) {
            problem <- paste("no", info_name)
          } else if (!is.na(info$error)) {
            problem <- paste0("its fit stopped with an error, and 06 went on without ",
                              "it: ", info$error)
          } else if (!is.na(info$jackknife_error)) {
            problem <- paste0("its jackknife stopped with an error, and 06 went on ",
                              "without it: ", info$jackknife_error)
          } else if (is.null(results[[fit_name]]) || is.null(results[[base_name]]) ||
                     is.null(jackknives[[fit_name]]) || is.null(jackknives[[base_name]])) {
            problem <- paste("no results or no jackknife of", fit_name, "or", base_name)
          } else if (!identical(info$fingerprint, results[[fit_name]]$fingerprint) ||
                     !identical(fingerprint_base, results[[base_name]]$fingerprint) ||
                     !identical(jackknives[[fit_name]]$fingerprint,
                                jackknife_fingerprint(results[[fit_name]],
                                                      jackknives[[fit_name]]$h)) ||
                     !identical(jackknives[[base_name]]$fingerprint,
                                jackknife_fingerprint(results[[base_name]],
                                                      jackknives[[base_name]]$h))) {
            problem <- paste0(info_name, ", the results and the jackknives of ", fit_name,
                              " and ", base_name, " are not all of one run of 06")
          }
          if (!is.na(problem)) {
            cat("   ", fit_name, " is not shown: ", problem, ". Run 06 ", arm_name,
                " again for it.\n", sep = "")
            next
          }
          same_data <- results[[fit_name]]$fit$n_experts == results[[base_name]]$fit$n_experts
          cat("\n   ", fit_name, " (", results[[fit_name]]$label, "): ",
              count_shown(results[[fit_name]]$fit$n_experts), " experts, ",
              results[[fit_name]]$fit$n_parameters, " parameters, log-likelihood ",
              round(results[[fit_name]]$fit$log_likelihood, 1), "; ", base_name, ": ",
              count_shown(results[[base_name]]$fit$n_experts), " experts, ",
              results[[base_name]]$fit$n_parameters, " parameters, log-likelihood ",
              round(results[[base_name]]$fit$log_likelihood, 1),
              if_else(same_data, " (the same answers)",
                      " (other experts, so the two are not comparable)"), "\n", sep = "")
          # A fit on a subsample of the experts: where its experts per
          # parameter stand against the bar of config.R
          # (MIN_EXPERTS_PER_PARAMETER). Whether tab_blank_robustness shows
          # its comparison, which the thinner of the comparison's two fits
          # decides, is 09's verdict, printed in section 19b; this line does
          # not say, as it does not read 09. Its numbers print here either way.
          if (!same_data) {
            per_parameter <- results[[fit_name]]$fit$n_experts /
              results[[fit_name]]$fit$n_parameters
            cat("   Experts per parameter: ",
                formatC(per_parameter, format = "f", digits = 2),
                if_else(per_parameter < MIN_EXPERTS_PER_PARAMETER,
                        " | BELOW the bar of ", " | at or above the bar of "),
                MIN_EXPERTS_PER_PARAMETER, " for a fit on a subsample of the experts ",
                "(whether tab_blank_robustness shows its comparison: section 19b)\n",
                sep = "")
          }
          # The cells of the fit, which 06 counts before it estimates and saves
          # beside it where they are not the models'
          if (!is.null(info$cells)) {
            cat("   Its cells (as section 6): ", nrow(info$cells), "; with fewer than ",
                MIN_N, " experts choosing: ", sum(info$cells$experts_choosing < MIN_N),
                "; with one: ", sum(info$cells$experts_choosing == 1), "\n", sep = "")
          }
          # Side by side: every coefficient of either fit but the elements of
          # L. A coefficient that only one of the two has prints as "." in the
          # other's column, and has no change. The elements of L are left out:
          # the likelihood does not identify the sign of a column of L, so two
          # fits that do not start from one another (those on the complete
          # cases against Models 1 and 2) can differ in a column by its sign
          # alone. Section 19b compares the variances of the tastes.
          terms_fit <- coefficient_parts(results[[fit_name]])$terms
          side_by_side <- jackknives[[fit_name]]$se %>%
            select(parameter, estimate_fit = estimate, se_fit = se_jackknife) %>%
            full_join(jackknives[[base_name]]$se %>%
                        select(parameter, estimate_base = estimate, se_base = se_jackknife),
                      by = "parameter", relationship = "one-to-one") %>%
            filter(!startsWith(parameter, "chol.")) %>%
            left_join(terms_fit %>%
                        select(parameter, technology),
                      by = "parameter", relationship = "one-to-one") %>%
            mutate(fit = if_else(is.na(estimate_fit), ".",
                                 estimate_with_z(estimate_fit, estimate_fit / se_fit, 3)),
                   base = if_else(is.na(estimate_base), ".",
                                  estimate_with_z(estimate_base, estimate_base / se_base, 3)),
                   change = (estimate_fit - estimate_base) / se_base,
                   # the change in the standard errors of the fit compared with
                   change_in_se = if_else(is.na(change), ".",
                                          formatC(change, format = "f", digits = 2)),
                   se_ratio = if_else(is.na(se_fit / se_base), ".",
                                      formatC(se_fit / se_base, format = "f", digits = 2)))
          common <- side_by_side %>%
            filter(parameter %in% terms_fit$parameter[is.na(terms_fit$technology)])
          if (nrow(common) > 0) {
            cat("   The coefficients common to all options:\n")
            print_table(common %>%
                          select(parameter, fit, base, change_in_se, se_ratio))
          }
          cat("   The ten coefficients that change most, of ",
              sum(!is.na(side_by_side$change)), " that both fits have (median of the ",
              "absolute change: ",
              formatC(median(abs(side_by_side$change), na.rm = TRUE), format = "f", digits = 2),
              "; median of se_ratio: ",
              formatC(median(side_by_side$se_fit / side_by_side$se_base, na.rm = TRUE),
                      format = "f", digits = 2), "):\n", sep = "")
          print_table(side_by_side %>%
                        filter(!is.na(change)) %>%
                        arrange(desc(abs(change))) %>%
                        head(10) %>%
                        select(parameter, fit, base, change_in_se, se_ratio))
        }
        print_note(
          "fit, base: the robustness fit and the fit it is compared with (main or",
          "house). change_in_se: the robustness fit's estimate less the other's, in",
          "the other's jackknife standard errors; se_ratio: the robustness fit's",
          "jackknife standard error over the other's. The tables and the medians",
          "are over the coefficients without the elements of L, as the likelihood",
          "does not identify the sign of a column of L. Model 2 sets every blank to",
          "the group's mean or share, without dummies, since 2026-12-24 (Max).",
          "Experts per parameter: of a fit on the experts without a blank, against",
          "MIN_EXPERTS_PER_PARAMETER of config.R (2026-12-25, Max); a comparison on",
          "these experts is shown where the thinner of its two fits, main_complete,",
          "reaches the bar, as 09 judged it (section 19b). What the",
          "characteristics explain under each treatment, the variances of the",
          "tastes among it: section 19b."
        )
      })

      section(paste0("15. The protocol's Wald tests (07 and 09), with the jackknife's ",
                     "variance and with the sandwich's; p after Holm within each ",
                     "family"), {
        tests <- tibble()
        if (!is.null(aggregates$house)) {
          tests <- bind_rows(tests, aggregates$house$tests)
        }
        if (!is.null(aggregates$explained)) {
          tests <- bind_rows(tests, aggregates$explained$tests %>%
                               mutate(fit = "main"))
        }
        if (nrow(tests) == 0) {
          stop("07 and 09 have not run")
        }
        jackknife_tests <- tests %>%
          filter(arm == arm_name, variance == "jackknife") %>%
          select(fit, family, block, df, left_out, w_jk = statistic, p_jk = p_holm)
        sandwich_tests <- tests %>%
          filter(arm == arm_name, variance == "sandwich") %>%
          select(fit, family, block, df_sw = df, w_sw = statistic, p_sw = p_holm)
        both <- jackknife_tests %>%
          left_join(sandwich_tests, by = c("fit", "family", "block"),
                    relationship = "one-to-one") %>%
          mutate(differ_at_5pct = (p_jk < 0.05) != (p_sw < 0.05),
                 w_jk = round(w_jk, 2), w_sw = round(w_sw, 2),
                 p_jk = format_small(p_jk, 3), p_sw = format_small(p_sw, 3))
        print_table(both)
        print_note(
          "left_out: the directions that one expert alone holds up, which the",
          "jackknife's test leaves out (df counts fewer); the sandwich's test keeps",
          "every coefficient. differ_at_5pct: one variance rejects at 5% after",
          "Holm and the other does not."
        )
      })

      section(paste0("16. The effects of the house (07): Model 1, at the reference ",
                     "vignette, for an expert drawn at random from the arm; in ",
                     "percentage points (standard error, jackknife), the first row ",
                     "the probability in %"), {
        house_effects <- aggregates$house$effects[[arm_name]]
        if (is.null(house_effects)) {
          stop("07 has not run")
        }
        baseline <- house_effects$baseline %>%
          filter(profile == ALL_EXPERTS)
        effects <- house_effects$table %>%
          filter(profile == ALL_EXPERTS)
        options_of_arm <- baseline$outcome
        rows <- tibble(row = "probability at the reference vignette")
        for (option in options_of_arm) {
          of_option <- baseline %>%
            filter(outcome == option)
          rows[[option]] <- mean_with_se(100 * of_option$probability,
                                         100 * of_option$se, NA, 1,
                                         over_experts = FALSE)
        }
        for (effect_name in unique(effects$effect)) {
          row <- tibble(row = effect_name)
          for (option in options_of_arm) {
            of_option <- effects %>%
              filter(effect == effect_name, outcome == option)
            row[[option]] <- mean_with_se(100 * of_option$ame, 100 * of_option$se,
                                          NA, 1, over_experts = FALSE)
          }
          rows <- bind_rows(rows, row)
        }
        print_table(rows)
      })

      section(paste0("17. The effects of the characteristics (09): Model 2, over the ",
                     "experts of the arm, each at the reference vignette with their ",
                     "own characteristics; in percentage points (standard error, ",
                     "jackknife); a mean over fewer than ", MIN_N, " experts prints ",
                     "as <", MIN_N), {
        copy_file <- file.path(est_dir, "main", "jackknife", "results.rds")
        if (!file.exists(copy_file) || is.null(jackknives$main)) {
          stop("09 has not computed the effects")
        }
        copy_results <- readRDS(copy_file)
        ames <- copy_results$ames$characteristics
        if (is.null(ames)) {
          stop("09 has not computed the effects")
        }
        cat("   Of the current Model 2 and its jackknife: ",
            identical(copy_results$fingerprint,
                      copy_fingerprint(results$main, jackknives$main)), "\n", sep = "")
        options_of_arm <- unique(ames$baseline$outcome)
        cat("   The probability at the reference vignette, in %, per profession:\n")
        rows <- tibble()
        for (profile_name in unique(ames$baseline$profile)) {
          of_profile <- ames$baseline %>%
            filter(profile == profile_name)
          row <- tibble(profile = profile_name, experts = of_profile$n_experts[1])
          for (option in options_of_arm) {
            of_option <- of_profile %>%
              filter(outcome == option)
            row[[option]] <- mean_with_se(100 * of_option$probability,
                                          100 * of_option$se, of_option$n_experts, 1)
          }
          rows <- bind_rows(rows, row)
        }
        print_table(rows)
        cat("   Each effect over all experts of the arm (experts: those it averages",
            "over, without those whose answer to the question it sets is blank):\n")
        effects <- ames$table %>%
          filter(profile == ALL_EXPERTS)
        rows <- tibble()
        for (effect_name in unique(effects$effect)) {
          of_effect <- effects %>%
            filter(effect == effect_name)
          row <- tibble(effect = effect_name, experts = of_effect$n_experts[1])
          for (option in options_of_arm) {
            of_option <- of_effect %>%
              filter(outcome == option)
            row[[option]] <- mean_with_se(100 * of_option$ame, 100 * of_option$se,
                                          of_option$n_experts, 1)
          }
          rows <- bind_rows(rows, row)
        }
        print_table(rows)
      })

      section(paste0("18. The spread of the tastes (08): Model 1, per option against ",
                     "the heat pump, with the median odds ratio over the odds ratio ",
                     "of the house at 200 and at 70 against 120 kWh/m² and at 200 ",
                     "against 70 (mor_over_demand_200, mor_over_demand_70, ",
                     "mor_over_demand_full; the house's odds ",
                     "ratio as it is or inverted, whichever is at least 1), the ",
                     "share of each option with the median ",
                     "taste, over the houses of the design and at the reference ",
                     "house, and the percentiles of each option's probability at ",
                     "the reference house over simulated experts (since ",
                     "2026-12-14), estimate [95% interval over the Krinsky-Robb ",
                     "draws of the jackknife]"), {
        if (is.null(aggregates$spread)) {
          stop("08 has not run")
        }
        measures <- aggregates$spread$measures %>%
          filter(arm == arm_name)
        # A file of 08 before 5 December has no standard deviation of the
        # draws: it reads as missing (project profile)
        if (!"draw_sd" %in% names(measures)) {
          measures$draw_sd <- NA_real_
        }
        n_draws <- aggregates$spread$n_draws_kr
        for (model_name in unique(measures$model)) {
          of_model <- measures %>%
            filter(model == model_name, technology_2 == REFERENCE_OPTION,
                   measure %in% SPREAD_MEASURES) %>%
            mutate(measure = factor(measure, levels = SPREAD_MEASURES),
                   value = estimate_with_interval(estimate, ci_low, ci_high)) %>%
            arrange(measure)
          cat("   ", model_name, ":\n", sep = "")
          print_table(of_model %>%
                        select(measure, technology_1, value) %>%
                        pivot_wider(names_from = technology_1, values_from = value))
          # The draws of the house's variance centre on the estimate (14.6)
          house_variance <- of_model %>%
            filter(measure == "var_house")
          cat("   var_house, the mean of the draws less the estimate, in Monte ",
              "Carlo standard errors: ",
              paste0(house_variance$technology_1, " ",
                     draws_off_centre(house_variance$estimate, house_variance$draw_mean,
                                      house_variance$draw_sd, n_draws),
                     collapse = ", "), "\n", sep = "")
          # The check of 14.5 (Max, 2026-12-06): the house's variance with its
          # correction computed from the sandwich's variance, at the estimate.
          # A file of 08 from before 14.5 has none: it reads as missing, never
          # as 0 (project profile)
          sandwich_house <- aggregates$spread$sandwich_check
          if (is.null(sandwich_house) || nrow(sandwich_house) == 0) {
            cat("   With the sandwich's variance in the correction (14.5): not ",
                "computed, as 08 ran before the check was built\n", sep = "")
          } else {
            cat("   The house's variance and standard deviation at the estimate, ",
                "the correction from the jackknife's variance (as the tables) and ",
                "from the sandwich's (a check, 14.5):\n", sep = "")
            print_table(sandwich_house %>%
                          filter(arm == arm_name, model == model_name) %>%
                          mutate(var_jackknife = format_small(var_house_jackknife, 3),
                                 var_sandwich = format_small(var_house_sandwich, 3),
                                 sd_jackknife = format_small(sqrt(pmax(var_house_jackknife, 0)), 3),
                                 sd_sandwich = format_small(sqrt(pmax(var_house_sandwich, 0)), 3)) %>%
                          select(technology_1, var_jackknife, var_sandwich, sd_jackknife,
                                 sd_sandwich))
          }
        }
        cat("   Model 1, every pair of options:\n")
        pairs <- measures %>%
          filter(model == "house",
                 measure %in% c("pair_sd", "correlation", "variance_error_share")) %>%
          mutate(value = estimate_with_interval(estimate, ci_low, ci_high)) %>%
          select(technology_1, technology_2, measure, value) %>%
          pivot_wider(names_from = measure, values_from = value, values_fill = ".")
        print_table(pairs)
        # The shares of the options (Max, 2026-12-07): a file of 08 from before
        # them has none, which reads as missing (project profile)
        shares <- measures %>%
          filter(model == "house",
                 measure %in% c("share_average", "share_median", "share_difference"))
        if (nrow(shares) == 0) {
          cat("   Model 1, the share of each option with the median taste: not ",
              "computed, as 08 ran before it was built\n", sep = "")
        } else {
          cat("   Model 1, the share of each option over the 128 houses, averaged ",
              "over the tastes, with every taste at its median, and the difference ",
              "(tab_median_taste):\n", sep = "")
          print_table(shares %>%
                        mutate(measure = factor(measure, levels = c("share_average",
                                                                    "share_median",
                                                                    "share_difference")),
                               value = estimate_with_interval(estimate, ci_low, ci_high)) %>%
                        arrange(measure) %>%
                        select(technology_1, measure, value) %>%
                        pivot_wider(names_from = measure, values_from = value))
        }
        # The same at the reference house (Max, 2026-12-09): a file of 08 from
        # before them has none, which reads as missing (project profile)
        reference_levels <- c("share_average_reference", "share_median_reference",
                              "share_difference_reference")
        shares_reference <- measures %>%
          filter(model == "house", measure %in% reference_levels)
        if (nrow(shares_reference) == 0) {
          cat("   Model 1, the share of each option at the reference house: not ",
              "computed, as 08 ran before it was built\n", sep = "")
        } else {
          cat("   Model 1, the share of each option at the reference house, averaged ",
              "over the tastes, with every taste at its median, and the difference ",
              "(tab_median_taste):\n", sep = "")
          print_table(shares_reference %>%
                        mutate(measure = factor(measure, levels = reference_levels),
                               value = estimate_with_interval(estimate, ci_low, ci_high)) %>%
                        arrange(measure) %>%
                        select(technology_1, measure, value) %>%
                        pivot_wider(names_from = measure, values_from = value))
        }
        # The probabilities of simulated experts at the reference house (Max,
        # 2026-12-14): a file of 08 from before them has none, which reads as
        # missing (project profile)
        # prob_iqr_reference since 2026-12-28: a file from before has no column
        probability_levels <- c("prob_range_reference", "prob_iqr_reference",
                                "prob_p10_reference", "prob_p25_reference",
                                "prob_p50_reference", "prob_p75_reference",
                                "prob_p90_reference")
        probabilities <- measures %>%
          filter(model == "house", measure %in% probability_levels)
        if (nrow(probabilities) == 0) {
          cat("   Model 1, the percentiles of each option's probability at the ",
              "reference house: not computed, as 08 ran before they were built\n",
              sep = "")
        } else {
          cat("   Model 1, each option's probability at the reference house over ",
              "simulated experts: the widths from the 10th to the 90th and from ",
              "the 25th to the 75th percentile, in points, and the percentiles, ",
              "as shares ",
              "(tab_probability_spread, fig_probability_spread):\n", sep = "")
          print_table(probabilities %>%
                        mutate(measure = factor(measure, levels = probability_levels),
                               value = estimate_with_interval(estimate, ci_low, ci_high)) %>%
                        arrange(measure) %>%
                        select(technology_1, measure, value) %>%
                        pivot_wider(names_from = measure, values_from = value))
        }
        print_note(
          "var_house: the variance of the house's part of the log-odds over the",
          "128 houses less the noise of the coefficients, once at the estimate and",
          "twice in a draw, so that the draws centre on it. The noise is tr(S V),",
          "S the covariance of the houses' terms and V the variance of the house's",
          "coefficients: the jackknife's in the tables, the sandwich's in the check",
          "of 14.5, where a larger V means a larger noise and a smaller variance; a",
          "standard deviation of a negative variance prints as 0.",
          "variance_error_share: the part of each pair's variance that the",
          "estimation error of L adds, to first order, reported and not taken off",
          "(2026-12-02).",
          "share_average, share_median: the share of each option over the 128",
          "houses with equal weight, averaged over the tastes the model estimates",
          "(the same Halton draws of the tastes in every draw) and with every taste at its",
          "median, 0; share_difference the second less the first; as shares, not",
          "in percent (Max, 2026-12-07).",
          "share_average_reference, share_median_reference,",
          "share_difference_reference: the same at the reference house alone, every",
          "attribute at its reference level (Max, 2026-12-09).",
          "prob_p10_reference to prob_p90_reference: the percentiles of each",
          "option's probability at the reference house over the Halton draws of the",
          "tastes, each draw a simulated expert; prob_range_reference the 90th less",
          "the 10th and prob_iqr_reference the 75th less the 25th, in percentage",
          "points; the experts' mean is share_average_reference.",
          "The 50th is the median expert's probability, not share_median_reference",
          "(Max, 2026-12-14)."
        )
      })

      section(paste0("19. What the characteristics explain (09): per option against ",
                     "the heat pump, estimate [95% interval over the joint draws of ",
                     "both models from the jackknife; for (a), its noise part and (a) ",
                     "less it the interval that the coverage check chose, the ",
                     "percentile or the bias-corrected one, by the coverage among ",
                     "the bounded simulated estimates (15.4 (b), 17.3 (b))]; a ratio's ",
                     "interval only where what it divides by lies more than 1.96 ",
                     "standard errors of its draws above 0, otherwise [unbounded] ",
                     "(14.16.1 (b); for (a) 14.17); the rows the tables mark c and d ",
                     "(17.4 (b), 17.5 (b)); the coverage check; Model 2's box of the ",
                     "experts at their characteristics, as estimated, without ",
                     "intervals"), {
        explained <- aggregates$explained
        if (is.null(explained)) {
          stop("09 has not run")
        }
        of_arm <- explained$explained %>%
          filter(arm == arm_name, technology_2 == REFERENCE_OPTION)
        # A file of 09 before 5 December has no standard deviation of the
        # draws, and one before 6 December no share of the draws below the
        # estimate: they read as missing (project profile)
        if (!"draw_sd" %in% names(of_arm)) {
          of_arm$draw_sd <- NA_real_
        }
        if (!"below" %in% names(of_arm)) {
          of_arm$below <- NA_real_
        }
        n_draws <- explained$n_draws_kr
        # Which interval (a) and its two rows show, chosen by the coverage check
        # over both arms (Max, 2026-12-06, decisions of 3 December, 15.4 (b) and
        # 17.3 (b)), and the rows the tables mark (17.4 (b), 17.5 (b)).
        # formatC(format = "f"): the notation fixed in code (project profile,
        # 2026-12-06); "--" where no estimate was bounded
        percent_text <- function(x) {
          text <- formatC(100 * x, format = "f", digits = 1)
          text[is.na(x)] <- "--"
          text
        }
        if (is.null(explained$share_interval)) {
          cat("   (a), its noise part and (a) less it: percentile intervals; 09 ran",
              "before the coverage check of 6 December\n")
        } else if (is.null(explained$judged)) {
          cat("   (a), its noise part and (a) less it: 09 ran before the criterion of",
              "17.3 (b) and the marks of 17.4 (b) and 17.5 (b): run 09 again\n")
        } else {
          judged <- explained$judged
          cat("   (a), its noise part and (a) less it show the ",
              if_else(explained$share_interval == "bc", "bias-corrected (BC)",
                      "percentile"),
              " interval, in both arms: the method whose coverage lies nearer 95% on ",
              "average among the simulated estimates where its interval is bounded, ",
              "over the rows of the technologies against the heat pump (no ",
              "recommendation apart) whose interval the tables show, in both arms and ",
              "every comparison (17.3 (b)): ",
              formatC(judged[["rows"]], format = "d"), " rows and ",
              formatC(judged[["estimates"]], format = "d"), " bounded estimates; ",
              format_small(100 * explained$coverage_distance[["percentile"]], 3),
              " points from 95% for the percentile interval and ",
              format_small(100 * explained$coverage_distance[["bc"]], 3), " for BC. ",
              "Rows shown but bounded in no simulated estimate, so not judged: ",
              formatC(judged[["unjudged_rows"]], format = "d"), "\n", sep = "")
          # Only rows whose interval is shown, as 09 marks them
          marked <- explained$explained %>%
            filter(arm == arm_name, measure %in% SHARE_MEASURES, is.finite(ci_low),
                   low_coverage | one_sided) %>%
            mutate(mark = paste0(if_else(low_coverage, "c", ""),
                                 if_else(one_sided, "d", "")),
                   coverage = percent_text(coverage),
                   below = formatC(below, format = "f", digits = 3))
          cat("   Rows of this arm that the tables mark: ", nrow(marked), "\n", sep = "")
          if (nrow(marked) > 0) {
            print_table(marked %>%
                          select(comparison, measure, technology_1, technology_2, mark,
                                 coverage, below))
          }
          print_note(
            "c: in the coverage check, the chosen interval covered less than",
            paste0(100 * LOW_COVERAGE, "%"), "of the simulated estimates where it is",
            "bounded, or none was bounded (coverage \"--\") (17.4 (b)). d: fewer than",
            "2.5% of the draws lie on one side of the estimate (below: their share",
            "below it), so that the interval does not contain it (17.5 (b)). Only rows",
            "whose interval is shown are marked."
          )
        }
        for (comparison_name in unique(of_arm$comparison)) {
          of_comparison <- of_arm %>%
            filter(comparison == comparison_name) %>%
            mutate(measure = factor(measure, levels = EXPLAINED_MEASURES),
                   value = estimate_with_interval(estimate, ci_low, ci_high),
                   off_centre = draws_off_centre(estimate, draw_mean, draw_sd,
                                                 n_draws)) %>%
            arrange(measure)
          cat("   ", comparison_name, ", coefficients screened: ",
              length(explained$screened[[paste(arm_name, comparison_name)]]),
              "; the joint jackknife reproduces each model's own to ",
              format_small(explained$joint_difference[[paste(arm_name, comparison_name)]], 2),
              ":\n", sep = "")
          print_table(of_comparison %>%
                        select(measure, technology_1, value) %>%
                        pivot_wider(names_from = technology_1, values_from = value))
          if (comparison_name == "house_main" && "mor_same" %in% of_comparison$measure) {
            print_note(
              "mor_same: the median odds ratio of two experts with the same values of",
              "the larger model's added terms, from var_larger plus the noise of",
              "noise_part: the smaller model's mor (section 18; house_without_yd's in",
              "without_yd) to the power of the square root of 1 less share_adjusted, so",
              "above that mor where share_adjusted is negative. Its interval is the",
              "percentile interval, its coverage not checked; the lower end lies above",
              "1 whatever the truth."
            )
          }
          off_centre <- of_comparison %>%
            filter(measure %in% c("var_shift", "share_residual", "mor_same"))
          cat("   The mean of the draws less the estimate, in Monte Carlo standard ",
              "errors (var_shift should centre; share_residual and mor_same need ",
              "not, 14.6): ",
              paste0(off_centre$measure, " ", off_centre$technology_1, " ",
                     off_centre$off_centre, collapse = "; "), "\n", sep = "")
          # The share of the draws below the estimate, from which BC moves
          # (15.4): one half if the draws are only skewed, more if they lie below
          below <- of_comparison %>%
            filter(measure %in% SHARE_MEASURES)
          cat("   The share of the draws below the estimate (one half: BC is the ",
              "percentile interval): ",
              paste0(below$measure, " ", below$technology_1, " ",
                     format_small(below$below, 3), collapse = "; "), "\n", sep = "")
          # The check of 14.5 (Max, 2026-12-06): the noise from the larger
          # model's sandwich, at the estimate. A file of 09 from before 14.5
          # has none: it reads as missing, never as 0 (project profile)
          sandwich_shift <- explained$sandwich_check
          if (is.null(sandwich_shift) || nrow(sandwich_shift) == 0) {
            cat("   With the sandwich's variance in the noise (14.5): not computed, ",
                "as 09 ran before the check was built\n", sep = "")
          } else {
            cat("   At the estimate, the noise from the jackknife's variance (_j, as ",
                "the tables) and from the larger model's sandwich (_s, a check, ",
                "14.5):\n", sep = "")
            print_table(sandwich_shift %>%
                          filter(arm == arm_name, comparison == comparison_name,
                                 technology_2 == REFERENCE_OPTION) %>%
                          mutate(noise_part_j = format_small(noise_part_jackknife, 3),
                                 noise_part_s = format_small(noise_part_sandwich, 3),
                                 share_adjusted_j = format_small(share_adjusted_jackknife, 3),
                                 share_adjusted_s = format_small(share_adjusted_sandwich, 3),
                                 var_shift_j = format_small(var_shift_jackknife, 3),
                                 var_shift_s = format_small(var_shift_sandwich, 3)) %>%
                          select(technology_1, noise_part_j, noise_part_s, share_adjusted_j,
                                 share_adjusted_s, var_shift_j, var_shift_s))
            # The note once, under the first table it explains
            if (comparison_name == unique(of_arm$comparison)[1]) {
              print_note(
                "The check of 14.5: share (a) is the row share_residual, 1 less the",
                "ratio of the larger model's variance of the taste to the smaller",
                "model's (Model 1's; house_without_yd's in the comparison without_yd).",
                "noise_part is tr(S V) over the smaller model's variance, S the",
                "covariance over the experts of the added terms and V the variance of",
                "their coefficients; share_adjusted is (a) less it; var_shift is the",
                "variance of the predicted shift less tr(S V). A larger V gives a",
                "larger noise, so a smaller share_adjusted and var_shift; (a) itself",
                "does not depend on V."
              )
            }
          }
        }
        # The coverage check, per comparison and option against the heat pump:
        # the share of the simulated estimates whose interval covers, and whose
        # interval is bounded, and the mean share of their draws below them
        if (!is.null(explained$coverage) && nrow(explained$coverage) > 0) {
          coverage_of_arm <- explained$coverage %>%
            filter(arm == arm_name, technology_2 == REFERENCE_OPTION)
          # A file of 09 before the second criterion has no coverage among the
          # bounded estimates: it reads as missing (project profile)
          for (column in c("bounded_covered_percentile", "bounded_covered_bc",
                           "one_sided")) {
            if (!column %in% names(coverage_of_arm)) {
              coverage_of_arm[[column]] <- NA_real_
            }
          }
          n_estimates <- unique(coverage_of_arm$n_estimates)
          cat("   The coverage check, on ", formatC(n_estimates, format = "d"),
              " simulated estimates per comparison, in % (Monte Carlo standard ",
              "error of a coverage of 95%: ",
              format_small(100 * sqrt(0.95 * 0.05 / n_estimates), 2), " points). ",
              "pct_bdd, bc_bdd: covered among the estimates where the interval is ",
              "bounded, by which 09 chooses and marks (17.3 (b), 17.4 (b)); bounded: the ",
              "share bounded; percentile, bc: covered, an unbounded interval counted as ",
              "covering (decides nothing since 17.3 (b)); one_sided: bounded, with fewer ",
              "than 2.5% of the draws on one side of the estimate; below: the mean share ",
              "of the draws below their estimate:\n", sep = "")
          print_table(coverage_of_arm %>%
                        mutate(percentile = percent_text(covered_percentile),
                               bc = percent_text(covered_bc),
                               bounded = percent_text(bounded),
                               pct_bdd = percent_text(bounded_covered_percentile),
                               bc_bdd = percent_text(bounded_covered_bc),
                               one_sided = percent_text(one_sided),
                               below = formatC(below, format = "f", digits = 3)) %>%
                        select(comparison, measure, technology_1, pct_bdd, bc_bdd,
                               bounded, percentile, bc, one_sided, below))
        }
        # The rows without the screened coefficients only where the screen left
        # some out; otherwise they repeat the rows of all coefficients
        screened_coefficients <- explained$screened[[paste(arm_name, "house_main")]]
        show_screened_rows <- length(screened_coefficients) > 0
        cat("   Model 2 against Model 1, each block's share of the variance of the",
            "predicted shift (the shares add to 1):\n")
        print_table(explained$parts %>%
                      filter(arm == arm_name, comparison == "house_main",
                             kind == "block", !screened | show_screened_rows) %>%
                      mutate(value = estimate_with_interval(estimate, ci_low, ci_high),
                             series = if_else(screened, "screened", "all")) %>%
                      select(series, name, technology, value) %>%
                      pivot_wider(names_from = technology, values_from = value))
        # Within the block of the prices and expectations, its two
        # characteristics, which add to the block's share (Max, 2026-12-06,
        # decisions of 3 December, 15.5 (b))
        prices_characteristics <- names(CHARACTERISTIC_BLOCKS)[CHARACTERISTIC_BLOCKS ==
                                                                 "Prices"]
        cat("   Within the block Prices (the exhibits' \"Prices and expectations\"),",
            "each characteristic's share; the two add to the block's:\n")
        print_table(explained$parts %>%
                      filter(arm == arm_name, comparison == "house_main",
                             kind == "characteristic", name %in% prices_characteristics,
                             !screened | show_screened_rows) %>%
                      mutate(value = estimate_with_interval(estimate, ci_low, ci_high),
                             series = if_else(screened, "screened", "all")) %>%
                      select(series, name, technology, value) %>%
                      pivot_wider(names_from = technology, values_from = value))
        cat("   Screened in Model 2 (a 0/1 term with a jackknife standard error",
            "above", SCREEN_SE, "or an estimate above", SCREEN_ESTIMATE, "in absolute",
            "value):", if (show_screened_rows) paste(screened_coefficients, collapse = ", ")
            else "none", "\n")
        # The four diagnostics of "no recommendation" (decisions of 3 December,
        # 3.8): who chose it, the rise of its variance against the prices' share
        # of the predicted shift, the interval of (a), and how close the fits are
        # to a maximum
        if (NONE_OPTION %in% of_arm$technology_1) {
          none_rows <- of_arm %>%
            filter(comparison == "house_main", technology_1 == NONE_OPTION)
          var_smaller <- none_rows$estimate[none_rows$measure == "var_smaller"]
          var_larger <- none_rows$estimate[none_rows$measure == "var_larger"]
          var_shift <- none_rows$estimate[none_rows$measure == "var_shift"]
          prices_part <- explained$parts %>%
            filter(arm == arm_name, comparison == "house_main", kind == "block",
                   technology == NONE_OPTION, name == "Prices", !screened)
          share_a <- none_rows %>%
            filter(measure == "share_residual")
          none_mixers <- mixers %>%
            filter(option == NONE_OPTION)
          cat("   No recommendation (3.8): experts who chose it in some but not all ",
              "of their vignettes: ", none_mixers$mixers, " | in all: ",
              none_mixers$experts_choosing - none_mixers$mixers,
              " | its variance in Model 1 ", format_small(var_smaller, 3), ", in Model 2 ",
              format_small(var_larger, 3), " (rise ", format_small(var_larger - var_smaller, 3),
              ") | the variance of the predicted shift ", format_small(var_shift, 3),
              ", the prices' share of it ", format_small(prices_part$estimate, 3),
              " | (a) ", estimate_with_interval(share_a$estimate, share_a$ci_low,
                                                share_a$ci_high),
              " | the square roots of the scaled gradients of house and main: ",
              "section 7\n", sep = "")
        }
        # Model 2's experts at their characteristics (Max, 2026-12-15), from the
        # shifts as estimated, without intervals, the box with the residual
        # taste at its median (Max, 2026-12-23): a file of 09 from before 15
        # December has none, which reads as missing (project profile); one from
        # 15 December to the morning of 23 December has no box at the median
        # (median_range_reference), and from 15 to 22 December held the
        # corrected shifts, so this section does not print it. The percentiles
        # are over the experts of the arm, at least 10 of them beyond each
        # (expert_spread_measures() stops otherwise).
        expert_rows <- tibble()
        if (!is.null(explained$expert_spread)) {
          expert_rows <- explained$expert_spread %>%
            filter(arm == arm_name)
        }
        if (nrow(expert_rows) == 0) {
          cat("   Model 2, the experts at their characteristics: not computed, as 09 ",
              "ran before it was built\n", sep = "")
        } else if (!"median_range_reference" %in% expert_rows$measure) {
          cat("   Model 2, the experts at their characteristics: computed before the ",
              "box with the residual taste at its median (23 December): run 09 ",
              "again\n", sep = "")
        } else {
          if (!is.null(aggregates$spread)) {
            expert_rows <- bind_rows(expert_rows, aggregates$spread$measures %>%
                                       filter(arm == arm_name, model == "house"))
          }
          expert_rows <- expert_rows %>%
            filter(technology_2 == REFERENCE_OPTION) %>%
            mutate(key = paste(model, measure),
                   value = format_small(estimate, 3))
          # The columns of one table: their names, and the model and measure of each
          print_expert_rows <- function(columns) {
            print_table(expert_rows %>%
                          filter(key %in% columns) %>%
                          mutate(column = factor(names(columns)[match(key, columns)],
                                                 levels = names(columns))) %>%
                          arrange(column) %>%
                          select(technology_1, column, value) %>%
                          pivot_wider(names_from = column, values_from = value))
          }
          cat("   Model 2, the ", explained$n_experts_spread[[arm_name]], " experts of ",
              "the arm at their characteristics, the residual taste at its median: ",
              "the width of each option's probability at the reference house from the ",
              "10th to the 90th percentile of the experts, in points, as estimated ",
              "(tab_spread_characteristics, fig_spread_characteristics); averaged: ",
              "each expert averaged over the residual taste:\n", sep = "")
          print_expert_rows(c(
            model_1 = "house prob_range_reference",
            pooled = "main pooled_range_reference",
            characteristics = "main median_range_reference",
            without_prices = "facts median_range_reference",
            averaged = "main prob_range_reference"
          ))
          cat("   The percentiles of the box at the median, as shares:\n")
          print_expert_rows(c(
            p10 = "main median_p10_reference", p25 = "main median_p25_reference",
            p50 = "main median_p50_reference", p75 = "main median_p75_reference",
            p90 = "main median_p90_reference"
          ))
          cat("   Model 2, each option's share over the 128 houses, averaged over the ",
              "residual taste and with it at its median (tab_residual_taste):\n", sep = "")
          print_expert_rows(c(
            average = "main share_average", median = "main share_median",
            difference = "main share_difference",
            model_1_median = "house share_median"
          ))
          cat("   The same at the reference house:\n")
          print_expert_rows(c(
            average = "main share_average_reference",
            median = "main share_median_reference",
            difference = "main share_difference_reference",
            model_1_median = "house share_median_reference"
          ))
          # How much of the variance of each option's predicted shift over the
          # experts is the noise of the coefficients, tr(S V), from the measures
          # of the comparisons above: noise_part times Model 1's variance, over
          # the variance of the shift before the noise is taken off (var_shift
          # plus it). The more of it, the more of the box is noise.
          noise_rows <- of_arm %>%
            filter(comparison %in% c("house_main", "house_facts"),
                   measure %in% c("var_smaller", "var_shift", "noise_part")) %>%
            select(comparison, technology_1, measure, estimate) %>%
            pivot_wider(names_from = measure, values_from = estimate) %>%
            mutate(noise = noise_part * var_smaller,
                   shift_variance = var_shift + noise,
                   noise_share = noise / shift_variance)
          cat("   The variance of the predicted shift over the experts, as estimated, ",
              "its noise tr(S V) and the noise's share of it:\n", sep = "")
          print_table(noise_rows %>%
                        mutate(fit = if_else(comparison == "house_main", "main", "facts"),
                               shift_variance = format_small(shift_variance, 3),
                               noise = format_small(noise, 3),
                               # formatC(format = "f"): two decimals
                               noise_share = formatC(noise_share, format = "f",
                                                     digits = 2)) %>%
                        select(fit, technology_1, shift_variance, noise, noise_share))
          # Where one expert alone holds a coefficient up, the jackknife has no
          # variance in that direction (r-reviewer, 2026-12-15), so the noise
          # share leaves that coefficient's noise out: a warning, only where the
          # arm has such a coefficient (r-reviewer, 2026-12-23)
          n_alone <- sum(explained$support[[arm_name]]$alone)
          if (n_alone > 0) {
            cat("   WARNING: ", n_alone, " of Model 2's coefficients held up by one ",
                "expert alone (section 13): the jackknife has no variance there, so ",
                "the noise share above leaves their noise out\n", sep = "")
          }
          print_note(
            "characteristics: what the figure shows, each expert at their",
            "characteristics with the estimated coefficients, the residual taste at",
            "its median (Max, 2026-12-23); averaged: over the residual taste, the box",
            "from 15 to 23 December. Neither width is a share of what the",
            "characteristics explain: against that share, at the median a rare",
            "option's box comes out narrow, averaged wide (report, section 8.4).",
            "The noise of the coefficients is in the box: on average it makes the",
            "box wider than the truth where the characteristics explain little, and",
            "can narrow a box that is wide in truth (tests/test_expert_spread.R);",
            "the box has no interval and tests nothing (Max, 2026-12-23).",
            "noise_share is a share of the variance of the shift in",
            "log-odds: within an option, the larger it is, the more of the box is",
            "noise; across options it says less, as how much a width in points",
            "widens also depends on where the option's probability lies. Above 1,",
            "the shift's variance less its noise is below 0: the shift is all noise.",
            "pooled: the residual taste drawn for each expert, Model 2's whole",
            "spread, which should be close to model_1. without_prices: as",
            "characteristics, at the median, from the fit without the stated",
            "prices and the expected changes (facts), which were asked after the",
            "vignettes. The",
            "residual taste: what the characteristics do not explain. Whether the",
            "characteristics matter: the tests of section 15."
          )
        }
      })

      section(paste0("19b. What the characteristics explain under other treatments ",
                     "of a blank answer (09, from the robustness fits of 06; Max, ",
                     "2026-12-24): Model 2, every blank at the group's mean or share ",
                     "(house_main); with a dummy per fuel for a blank price and a ",
                     "blank expected change, the coding until then ",
                     "(house_main_dummies); and Models 1 and 2 on the experts ",
                     "without a blank (complete_cases); estimate [95% interval, the ",
                     "method of section 19]"), {
        explained <- aggregates$explained
        if (is.null(explained)) {
          stop("09 has not run")
        }
        robustness <- explained$robustness
        if (is.null(robustness)) {
          cat("   Not computed: 09 ran before 2026-12-24\n")
        } else {
          # A comparison that 09 left out, with its reason (a robustness fit
          # cannot stop a run)
          for (comparison_name in robustness$comparisons$comparison) {
            problem <- robustness$problems[paste(arm_name, comparison_name)]
            if (!is.na(problem)) {
              cat("   ", comparison_name, " is not shown: ", problem, "\n", sep = "")
            }
          }
          # The bar on the experts per parameter of a fit on a subsample of
          # the experts (MIN_EXPERTS_PER_PARAMETER in config.R), by which 09
          # judged whether tab_blank_robustness shows a comparison. A file of
          # 09 from before 2026-12-25 has no such verdict.
          bar_of_09 <- robustness$min_experts_per_parameter
          if (is.null(bar_of_09) || bar_of_09 != MIN_EXPERTS_PER_PARAMETER) {
            bar_found <- "none, as it ran before 2026-12-25"
            if (!is.null(bar_of_09)) {
              bar_found <- bar_of_09
            }
            cat("   09 did not judge the comparisons by the bar of ",
                MIN_EXPERTS_PER_PARAMETER, " experts per parameter of config.R (its ",
                "bar: ", bar_found, "), so its tab_blank_robustness may show a column ",
                "on a subsample of the experts that the bar leaves empty, or the ",
                "reverse. Run 09 again.\n", sep = "")
          }
          # Whether each comparison is of the fits now on the drive, and whether
          # the table shows it
          fits_of_arm <- tibble()
          if (nrow(robustness$fits) > 0) {
            fits_of_arm <- robustness$fits %>%
              filter(arm == arm_name)
          }
          for (i in seq_len(nrow(fits_of_arm))) {
            of_comparison <- robustness$comparisons %>%
              filter(comparison == fits_of_arm$comparison[i])
            below_bar <- ""
            if (!is.null(bar_of_09) && !fits_of_arm$shown[i]) {
              below_bar <- paste0(
                " | BELOW THE BAR of ", bar_of_09, " experts per parameter (",
                of_comparison$larger, ": ", fits_of_arm$parameters_larger[i],
                " parameters, ",
                formatC(fits_of_arm$experts[i] / fits_of_arm$parameters_larger[i],
                        format = "f", digits = 2),
                " experts per parameter): tab_blank_robustness leaves its column empty"
              )
            }
            cat("   ", fits_of_arm$comparison[i], " (", of_comparison$smaller, " against ",
                of_comparison$larger, "): ", count_shown(fits_of_arm$experts[i]),
                " experts; of the fits now on the drive: ",
                identical(fits_of_arm$fingerprint_smaller[i],
                          results[[of_comparison$smaller]]$fingerprint) &&
                  identical(fits_of_arm$fingerprint_larger[i],
                            results[[of_comparison$larger]]$fingerprint), below_bar,
                "\n", sep = "")
          }
          shown_measures <- c("var_smaller", "var_larger", "share_residual", "noise_part",
                              "share_adjusted", "share_within")
          rows <- bind_rows(
            explained$explained %>%
              filter(comparison == "house_main"),
            robustness$explained
          ) %>%
            filter(arm == arm_name, technology_2 == REFERENCE_OPTION,
                   measure %in% shown_measures) %>%
            mutate(measure = factor(measure, levels = shown_measures),
                   value = estimate_with_interval(estimate, ci_low, ci_high)) %>%
            arrange(measure)
          for (option in unique(rows$technology_1)) {
            cat("   ", option, ":\n", sep = "")
            print_table(rows %>%
                          filter(technology_1 == option) %>%
                          select(measure, comparison, value) %>%
                          pivot_wider(names_from = comparison, values_from = value,
                                      values_fill = "."))
          }
          # The Wald tests of the characteristics, with the jackknife's variance
          # and Holm within each family, as section 15 for Model 2. The
          # unadjusted p stands first: Holm's families differ across the
          # columns, as the fit with the dummies has two more tests in the
          # family of the prices and expectations, so across columns only the
          # unadjusted p compares like with like (r-reviewer, 2026-12-24)
          tests <- explained$tests %>%
            filter(variance == "jackknife") %>%
            mutate(comparison = "house_main")
          if (nrow(robustness$tests) > 0) {
            tests <- bind_rows(tests, robustness$tests)
          }
          cat("   The Wald tests of the larger fit of each comparison (jackknife; p, and ",
              "in parentheses p after Holm within each family). The fit with the dummies ",
              "has two more tests in its family of the prices and expectations, so ",
              "compare the unadjusted p across columns:\n", sep = "")
          print_table(tests %>%
                        filter(arm == arm_name) %>%
                        mutate(value = paste0(round(statistic, 2), " on ", df, " df, p ",
                                              format_small(p, 3), " (Holm ",
                                              format_small(p_holm, 3), ")")) %>%
                        select(family, block, comparison, value) %>%
                        pivot_wider(names_from = comparison, values_from = value,
                                    values_fill = "."))
          # Each block's share of the variance of the predicted shift
          parts <- explained$parts %>%
            filter(comparison == "house_main")
          if (nrow(robustness$parts) > 0) {
            parts <- bind_rows(parts, robustness$parts)
          }
          cat("   Each block's share of the variance of the predicted shift (all ",
              "coefficients):\n", sep = "")
          print_table(parts %>%
                        filter(arm == arm_name, kind == "block", !screened) %>%
                        mutate(value = estimate_with_interval(estimate, ci_low, ci_high)) %>%
                        select(comparison, name, technology, value) %>%
                        pivot_wider(names_from = technology, values_from = value))
          print_note(
            "share_adjusted: the share explained net of noise, which",
            "tab_blank_robustness shows. In house_main an expert with a blank enters",
            "that characteristic at the group's mean or share, so only the experts",
            "who answered it move its predicted shift; with a dummy the experts with",
            "a blank price or expected change have a shift of their own; on the",
            "complete cases nobody is filled, but the experts are other and fewer, so",
            "both variances are theirs. The rows of the robustness fits take the",
            "interval method that Model 2's coverage check chose, without a check of",
            "their own."
          )
        }
      })
    })
  }

  # 4. The pooled test of year x demand ------------------------------------------
  section(paste0("20. The pooled test of year x demand on the paper's sample (09): ",
                 "reported, it decides nothing (README, 2026-12-03)"), {
    explained <- aggregates$explained
    if (is.null(explained)) {
      stop("09 has not run")
    }
    print_table(explained$year_demand %>%
                  mutate(lr = round(lr, 2), p_classical = format_small(p_classical, 3),
                         p_robust = format_small(p_robust, 3),
                         critical_value = round(critical_value, 2),
                         mean_weight = round(mean_weight, 3),
                         noise_sd = round(noise_sd, 2)))
    for (arm_name in names(explained$arm_tests)) {
      arm_test <- explained$arm_tests[[arm_name]]
      cat("   ", arm_name, ": LR ", round(arm_test$lr, 2), " on ", arm_test$df,
          " df, noise SD ", round(arm_test$noise_sd, 2), ", ", arm_test$validity,
          "\n", sep = "")
    }
    print_note(
      "The robust test against the weighted sum of chi-squared(1) with every",
      "arm's weights from the sandwich (README, 2026-12-04); near_critical_value:",
      "the LR lies within two noise SDs of the critical value."
    )
  })

  # 5. The final run against the drafts --------------------------------------------
  # Only in the final run on N_DRAWS_FINAL draws (config.R). What counts as
  # stable was fixed before the run (Max, 2026-12-07, decisions of 3 December,
  # 26): the standard deviations and correlations of the tastes (08) and share
  # (a) (09) move by less than 0.1 jackknife standard errors from the drafts on
  # N_DRAWS_MODEL draws, whose results the run left in PAPER_DIR/results. The
  # standard error is that of the final run, the standard deviation of its
  # Krinsky-Robb draws with the jackknife's variance (draw_sd), as the paper
  # reports the final run (Claude's reading, agreed by Max on 2026-12-07,
  # decisions 26.8 (b)); the drafts' is printed beside it. Since 8 December a
  # run's verdict is that of section 22 (decisions 27.5.2); this comparison
  # stays for the appendix, with the element of L and Model 2's variances
  # beside it (26.8 (a) (ii)).
  # In the final run with importance sampling, what it is compared with is the
  # run on the plain draws it started from (START_RUN_DIR, config.R), in the
  # same way (Claude's reading, open, decisions 33); the tables name it
  # "plain" where they name the drafts otherwise.
  start_name <- "drafts"
  start_text <- "the drafts"
  start_title <- paste0("21. The final run on ", N_DRAWS_FINAL, " draws against the drafts on ",
                        N_DRAWS_MODEL, " (decisions 26)")
  if (IMPORTANCE_FINAL) {
    start_name <- "plain"
    start_text <- paste0("the run on ", N_DRAWS_PLAIN, " plain draws")
    start_title <- paste0("21. The final run with importance sampling on ", N_DRAWS_FINAL,
                          " draws against the run on ", N_DRAWS_PLAIN, " plain draws it ",
                          "started from (decisions 26, 31 and 32)")
  }
  if (!is.na(N_DRAWS_FINAL)) {
    section(paste0(start_title, ": the moves of the tastes' standard ",
                   "deviations and correlations and of share (a), in jackknife standard ",
                   "errors of the final run"), {
      drafts <- list()
      for (file_name in c("spread", "explained")) {
        drafts_file <- file.path(START_RUN_DIR, "results", paste0(file_name, ".rds"))
        if (!file.exists(drafts_file)) {
          stop(start_text, " has no ", file_name, ".rds in ", dirname(drafts_file))
        }
        drafts[[file_name]] <- readRDS(drafts_file)
      }
      if (is.null(aggregates$spread) || is.null(aggregates$explained)) {
        stop("08 or 09 has not run in the final run")
      }
      # Whether the drafts' 08 and 09 are of the fits this run started from
      # (the rule of 2026-12-01; r-reviewer, 2026-12-07): each records the copy
      # of every fit it read (copy_fingerprint()), which must be that of the
      # drafts' results and jackknife, and those results must be the ones
      # mlogit's fits of this run (models/<arm>/mlogit/) gave. Where one is
      # not, the comparison is left out. In the final run with importance
      # sampling, the same with the run on the plain draws and its fits in
      # models/<arm>/plain/ (START_FITS_FOLDER).
      not_same <- c()
      for (arm_name in ARMS) {
        for (file_name in names(drafts)) {
          recorded <- drafts[[file_name]]$fingerprints[[arm_name]]
          for (fit_name in names(recorded)) {
            drafts_dir <- file.path(START_MODELS_DIR, arm_name, fit_name)
            mlogit_file <- file.path(MODELS_DIR, arm_name, START_FITS_FOLDER, fit_name,
                                     "results.rds")
            same <- FALSE
            if (file.exists(file.path(drafts_dir, "results.rds")) &&
                file.exists(file.path(drafts_dir, "jackknife.rds")) &&
                file.exists(mlogit_file)) {
              drafts_results <- readRDS(file.path(drafts_dir, "results.rds"))
              drafts_jackknife <- readRDS(file.path(drafts_dir, "jackknife.rds"))
              same <- identical(recorded[[fit_name]],
                                copy_fingerprint(drafts_results, drafts_jackknife)) &&
                identical(readRDS(mlogit_file)$fingerprint, drafts_results$fingerprint)
            }
            if (!same) {
              not_same <- c(not_same, paste(arm_name, file_name, fit_name))
            }
          }
        }
      }
      if (length(not_same) > 0) {
        stop("the aggregates of ", start_text, " are not of the fits this run started from: ",
             paste(not_same, collapse = ", "))
      }
      if (IMPORTANCE_FINAL) {
        cat("   The 08 and 09 of ", start_text, " are of the fits on the plain draws that ",
            "this run started from (their recorded fingerprints), in both arms\n", sep = "")
      } else {
        cat("   The drafts' 08 and 09 are of the fits on ", N_DRAWS_MODEL, " draws that ",
            "this run started from (their recorded fingerprints), in both arms\n", sep = "")
      }
      # One row per number compared, the same way from each run: the standard
      # deviations and correlations of Model 1 and of Model 1 without year x
      # demand (08), and share (a) of each comparison per option against the
      # heat pump (09)
      final_rows <- bind_rows(
        aggregates$spread$measures %>%
          filter(measure %in% c("sd", "correlation")) %>%
          transmute(arm, fit = model, measure, technology_1, technology_2,
                    estimate, se = draw_sd),
        aggregates$explained$explained %>%
          filter(measure == "share_residual", technology_2 == REFERENCE_OPTION) %>%
          transmute(arm, fit = comparison, measure = "share (a)", technology_1,
                    technology_2, estimate, se = draw_sd)
      )
      draft_rows <- bind_rows(
        drafts$spread$measures %>%
          filter(measure %in% c("sd", "correlation")) %>%
          transmute(arm, fit = model, measure, technology_1, technology_2,
                    estimate, se = draw_sd),
        drafts$explained$explained %>%
          filter(measure == "share_residual", technology_2 == REFERENCE_OPTION) %>%
          transmute(arm, fit = comparison, measure = "share (a)", technology_1,
                    technology_2, estimate, se = draw_sd)
      )
      compared <- final_rows %>%
        inner_join(draft_rows,
                   by = c("arm", "fit", "measure", "technology_1", "technology_2"),
                   suffix = c("_final", "_drafts")) %>%
        mutate(move_se = (estimate_final - estimate_drafts) / se_final,
               stable = abs(move_se) < 0.1)
      cat("   ", str_to_sentence(start_text), ": ", file.path(START_RUN_DIR, "results"),
          ", 08 written ",
          format(file.mtime(file.path(START_RUN_DIR, "results", "spread.rds")),
                 "%Y-%m-%d %H:%M"),
          ", 09 written ",
          format(file.mtime(file.path(START_RUN_DIR, "results", "explained.rds")),
                 "%Y-%m-%d %H:%M"),
          ". Rows compared: ", nrow(compared), " (", nrow(final_rows), " in the final run, ",
          nrow(draft_rows), " in ", start_text, ")\n", sep = "")
      for (arm_name in ARMS) {
        cat("   ", arm_name, ":\n", sep = "")
        compared_arm <- compared %>%
          filter(arm == arm_name) %>%
          transmute(fit, measure, technology_1, technology_2,
                    drafts = format_small(estimate_drafts, 3),
                    final = format_small(estimate_final, 3),
                    move_se = formatC(move_se, format = "f", digits = 2),
                    se_drafts = format_small(se_drafts, 3),
                    se_final = format_small(se_final, 3),
                    bar = if_else(stable, "", "*"))
        # The columns of the run compared with take its name ("drafts" or
        # "plain"), each named exactly (r-reviewer, 2026-12-08)
        names(compared_arm)[names(compared_arm) == "drafts"] <- start_name
        names(compared_arm)[names(compared_arm) == "se_drafts"] <- paste0("se_", start_name)
        print_table(compared_arm)
      }
      not_stable <- compared %>%
        filter(!stable)
      cat("   Stable (|move_se| below 0.1): ", sum(compared$stable), " of ", nrow(compared),
          " rows", sep = "")
      if (nrow(not_stable) > 0) {
        largest <- not_stable %>%
          arrange(desc(abs(move_se))) %>%
          slice(1)
        cat("; the largest move: ", largest$arm, ", ", largest$fit, ", ", largest$measure,
            " ", largest$technology_1, " / ", largest$technology_2, ", ",
            formatC(largest$move_se, format = "f", digits = 2), " standard errors", sep = "")
      }
      cat("\n")
      # Outside the verdict (Max, 2026-12-07, decisions 26.8 (a) (ii)), each in
      # the final run's jackknife standard errors (26.8 (b)): the element of L
      # of THIN_CHECK, for which the final run was made, from each run's fit
      # and jackknife; and Model 2's variance of each taste against the heat
      # pump, var_larger of the comparison of Models 1 and 2 (house_main) in
      # 09, of which decisions 26.2 named that of the gas or oil heating in arm
      # fw as the trigger of more draws
      element_runs <- list()
      for (run_name in c("final", "drafts")) {
        fit_dir <- file.path(if (run_name == "final") MODELS_DIR else START_MODELS_DIR,
                             THIN_CHECK$arm, THIN_CHECK$fit)
        element_results <- readRDS(file.path(fit_dir, "results.rds"))
        element_se <- readRDS(file.path(fit_dir, "jackknife.rds"))$se
        element_runs[[run_name]] <- list(
          estimate = element_results$coefficients[THIN_CHECK$element],
          se = element_se$se_jackknife[element_se$parameter == THIN_CHECK$element]
        )
        if (length(element_runs[[run_name]]$estimate) != 1 ||
            is.na(element_runs[[run_name]]$estimate) ||
            length(element_runs[[run_name]]$se) != 1) {
          stop("the ", run_name, " run's fit ", THIN_CHECK$fit, " of arm ", THIN_CHECK$arm,
               " has not the element of L ", THIN_CHECK$element, " once")
        }
      }
      element_move <- (element_runs$final$estimate - element_runs$drafts$estimate) /
        element_runs$final$se
      cat("   Outside the verdict (decisions 26.8 (a) (ii)), in the final run's jackknife ",
          "standard errors:\n", sep = "")
      cat("   The element of L of Model 2 in arm ", THIN_CHECK$arm, " in the row of the gas or ",
          "oil heating and the column of district heating: ",
          format_small(element_runs$drafts$estimate, 3), " in ", start_text, ", ",
          format_small(element_runs$final$estimate, 3), " in the final run; it moves by ",
          formatC(element_move, format = "f", digits = 2), " standard errors (se_final ",
          format_small(element_runs$final$se, 3), ", se_", start_name, " ",
          format_small(element_runs$drafts$se, 3), ")\n", sep = "")
      variance_rows <- list()
      for (run_name in c("final", "drafts")) {
        explained_run <- if (run_name == "final") aggregates$explained else drafts$explained
        variance_rows[[run_name]] <- explained_run$explained %>%
          filter(comparison == "house_main", measure == "var_larger",
                 technology_2 == REFERENCE_OPTION) %>%
          transmute(arm, technology_1, estimate, se = draw_sd)
      }
      variances <- variance_rows$final %>%
        inner_join(variance_rows$drafts, by = c("arm", "technology_1"),
                   suffix = c("_final", "_drafts")) %>%
        mutate(move_se = (estimate_final - estimate_drafts) / se_final,
               stable = abs(move_se) < 0.1)
      trigger <- variances %>%
        filter(arm == THIN_CHECK$arm, technology_1 == "Gas- oder Ölheizung")
      if (nrow(variances) == 0 || nrow(variances) != nrow(variance_rows$final) ||
          nrow(variances) != nrow(variance_rows$drafts) || nrow(trigger) != 1) {
        stop("09 has not the same rows of Model 2's variances in the two runs, or not one ",
             "of the gas or oil heating in arm ", THIN_CHECK$arm)
      }
      cat("   Model 2's variance of each taste against the heat pump (var_larger of 09):\n")
      variances_shown <- variances %>%
        transmute(arm, option = technology_1,
                  drafts = format_small(estimate_drafts, 3),
                  final = format_small(estimate_final, 3),
                  move_se = formatC(move_se, format = "f", digits = 2),
                  se_drafts = format_small(se_drafts, 3),
                  se_final = format_small(se_final, 3),
                  bar = if_else(stable, "", "*"))
      names(variances_shown)[names(variances_shown) == "drafts"] <- start_name
      names(variances_shown)[names(variances_shown) == "se_drafts"] <- paste0("se_", start_name)
      print_table(variances_shown)
      cat("   The trigger of decisions 26.2, the variance of the taste for the gas or oil ",
          "heating in arm ", THIN_CHECK$arm, ", moves by ",
          formatC(trigger$move_se, format = "f", digits = 2), " standard errors",
          if (abs(trigger$move_se) < 0.1) ", within the bar" else ", above the bar of 0.1",
          "\n", sep = "")
      print_note(
        "fit: Models 1 (house) and 1 without year x demand (house_without_yd) for the",
        "standard deviations and correlations of the tastes (08); for share (a), the",
        "comparison of 09 (house_main: Models 1 and 2; house_facts: Model 1 and the",
        "fit without the stated prices and the expected changes; without_yd: Models",
        "1 and 2 without year x demand). move_se: the final run less",
        "the drafts, over se_final, the standard deviation of the final run's",
        "Krinsky-Robb draws with the jackknife's variance (draw_sd of 08 and 09);",
        "se_drafts is the drafts' for comparison. * marks a row that moves by 0.1",
        "standard errors or more, the bar fixed before the run of 7 December (Max,",
        "2026-12-07, decisions 26). The element of L and Model 2's variances are",
        "printed outside the verdict (26.8 (a) (ii)); the element's standard errors",
        "are those of each run's jackknife (se_jackknife, with the true maxima). This",
        "bar compares a run with one on fewer draws, so it measures mostly the error",
        "of the run on fewer draws: since 8 December a run's verdict is that of section",
        "22, the replicates of the run itself on shifted draws (Max, 2026-12-08,",
        "decisions 27.5.2)."
      )
    })
  }

  # 6. The draws' error, from the replicates on shifted draws ---------------------
  # The check of the draws, fixed on 8 December before anything ran on it (Max,
  # 2026-12-08, decisions of 3 December, 27.5.2): each fit behind the rows of
  # section 21 estimated again on sets of randomly shifted draws of the same
  # number and kind (11_replicate_draws.R). A row is stable where the standard
  # deviation of its estimates, the reported one and the replicates', is below
  # REPLICATE_BAR of its jackknife standard error (draw_sd of 08 and 09, as in
  # section 21), and the run where every row of both arms is and every
  # replicate converged. Outside the verdict: the element of L of THIN_CHECK
  # and Model 2's variances (decisions 26.8 (a) (ii)), and per fit the standard
  # deviation of every coefficient in its jackknife standard errors. In every
  # run where 11 ran, the drafts' too.
  section(paste0("22. The draws' error (11_replicate_draws.R; decisions 27.5.2): the fits ",
                 "behind the rows of section 21 estimated again on shifted draws; per row, ",
                 "the standard deviation of its estimates, the reported one and the ",
                 "replicates', in jackknife standard errors"), {
    if (is.null(aggregates$spread) || is.null(aggregates$explained)) {
      stop("08 or 09 has not run in this run")
    }
    # The rows of section 21 in this run with their jackknife standard errors,
    # and Model 2's variance of each taste, var_larger of the comparison of
    # Models 1 and 2 in 09
    rows_08_09 <- bind_rows(
      aggregates$spread$measures %>%
        filter(measure %in% c("sd", "correlation")) %>%
        transmute(arm, fit = model, measure, technology_1, technology_2, estimate,
                  se = draw_sd),
      aggregates$explained$explained %>%
        filter(measure == "share_residual", technology_2 == REFERENCE_OPTION) %>%
        transmute(arm, fit = comparison, measure = "share (a)", technology_1,
                  technology_2, estimate, se = draw_sd),
      aggregates$explained$explained %>%
        filter(comparison == "house_main", measure == "var_larger",
               technology_2 == REFERENCE_OPTION) %>%
        transmute(arm, fit = "main", measure = "variance", technology_1, technology_2,
                  estimate, se = draw_sd)
    )
    keys <- c("arm", "fit", "measure", "technology_1", "technology_2")
    rows <- tibble()
    element_row <- tibble()
    coefficient_rows <- tibble()
    maxima_rows <- tibble()
    arms_measured <- c()
    for (arm_name in ARMS) {
      replicates_file <- file.path(MODELS_DIR, arm_name, "replicates.rds")
      if (!file.exists(replicates_file)) {
        cat("   Arm ", arm_name, ": no replicates.rds, as 11_replicate_draws.R has not run ",
            "in this run\n", sep = "")
        next
      }
      replicates <- readRDS(replicates_file)
      # The final run with importance sampling repeats the whole procedure of
      # 06 on each set (decisions 29.6 (a) (ii)); replicates of another
      # procedure are not its check, nor these of a run on the plain draws
      # (replicates$final_importance; a file written before it existed reads
      # as a run on the plain draws, as its fits carry no proposals)
      if (!identical(isTRUE(replicates$final_importance), IMPORTANCE_FINAL)) {
        cat("   Arm ", arm_name, ": left out, as its replicates.rds is of another procedure ",
            "than this run's: run 11 again\n", sep = "")
        next
      }
      # (a) Of the fits on the drive, which 08 and 09 read: the fingerprint of
      # each fit's results that the replicates record, and each fit's copy
      # that 08 and 09 record (copy_fingerprint()), as in section 14. Where
      # one is not, the arm is left out.
      results_arm <- list()
      jackknives_arm <- list()
      not_same <- c()
      for (fit_name in replicates$fits) {
        fit_dir <- file.path(MODELS_DIR, arm_name, fit_name)
        results_arm[[fit_name]] <- readRDS(file.path(fit_dir, "results.rds"))
        jackknives_arm[[fit_name]] <- readRDS(file.path(fit_dir, "jackknife.rds"))
        if (!identical(replicates$fingerprints[[fit_name]],
                       results_arm[[fit_name]]$fingerprint)) {
          not_same <- c(not_same, paste("the replicates of", fit_name))
        }
      }
      for (file_name in c("spread", "explained")) {
        recorded <- aggregates[[file_name]]$fingerprints[[arm_name]]
        # A file that records no fit of the arm cannot be checked, and counts
        # as not of these fits (project profile: it fails closed)
        if (length(recorded) == 0) {
          not_same <- c(not_same, paste0(file_name, ".rds, which records no fit"))
        }
        for (fit_name in names(recorded)) {
          if (!fit_name %in% replicates$fits ||
              !identical(recorded[[fit_name]],
                         copy_fingerprint(results_arm[[fit_name]],
                                          jackknives_arm[[fit_name]]))) {
            not_same <- c(not_same, paste0(file_name, ".rds's ", fit_name))
          }
        }
      }
      if (length(not_same) > 0) {
        cat("   Arm ", arm_name, ": left out, as these are not of the fits on the drive: ",
            paste(not_same, collapse = ", "), "\n", sep = "")
        next
      }
      code_text <- "code not recorded"
      if (!is.null(replicates$code_state)) {
        code_text <- paste0("code at git ", replicates$code_state$git_commit,
                            if (isTRUE(replicates$code_state$git_clean)) ", as committed"
                            else ", not all as committed")
      }
      # The most memory R used in an R session of 11 (replicate_draws()); a
      # file written before it was recorded says so
      memory_text <- "memory not recorded"
      if (!is.null(replicates$peak_gb_sessions)) {
        memory_text <- paste0("at most ",
                              format_small(max(replicates$peak_gb_main,
                                               replicates$peak_gb_sessions), 2),
                              " GB of memory in an R session")
      }
      # In the final run with importance sampling, the draws per expert of the
      # replicates' plain maxima too (decisions 32.4); a file written before
      # they were recorded says so
      plain_text <- ""
      if (IMPORTANCE_FINAL) {
        plain_text <- paste0(" with importance sampling, each repeating 06's procedure from ",
                             "the plain maxima of its draws, ",
                             if (is.null(replicates$n_draws_plain)) "their draws not recorded"
                             else paste(count_shown(replicates$n_draws_plain),
                                        "plain draws per expert, shifted alike"))
      }
      cat("   Arm ", arm_name, ": replicates.rds written ",
          format(replicates$date, "%Y-%m-%d %H:%M"), ", ", replicates$n_replicates,
          " replicates on ", count_shown(replicates$n_draws), " draws per expert", plain_text,
          " in ", formatC(replicates$minutes, format = "f", digits = 0), " minutes, ",
          memory_text, " (", code_text, "), of the fits on the drive, which 08 and 09 ",
          "read\n", sep = "")

      # (b) The rows are 08's and 09's, and at the reported maximum (replicate
      # 0) their values are 08's and 09's estimates. anti_join(): the rows of
      # the first table without a match in the second.
      measured <- replicates$measures %>%
        mutate(arm = arm_name)
      at_reported <- measured %>%
        filter(replicate == 0)
      in_08_09 <- rows_08_09 %>%
        filter(arm == arm_name)
      if (nrow(anti_join(in_08_09, at_reported, by = keys)) > 0 ||
          nrow(anti_join(at_reported, in_08_09, by = keys)) > 0) {
        stop("arm ", arm_name, ": the replicates' rows are not those of 08 and 09")
      }
      reported_gap <- at_reported %>%
        inner_join(in_08_09, by = keys) %>%
        mutate(gap = abs(value - estimate) / pmax(abs(estimate), 1))
      if (max(reported_gap$gap) > 1e-8) {
        stop("arm ", arm_name, ": at the reported maximum, the replicates' measures are not ",
             "08's and 09's (largest relative gap ", format_small(max(reported_gap$gap), 2), ")")
      }

      # (c) Per row, in the order of 08 and 09, the standard deviation of its
      # estimates; a replicate that did not converge has no estimate, and the
      # row says how many it has
      per_row <- measured %>%
        group_by(arm, fit, measure, technology_1, technology_2) %>%
        summarise(estimates = sum(!is.na(value)), sd_replicates = sd(value, na.rm = TRUE),
                  .groups = "drop")
      rows <- bind_rows(rows, in_08_09 %>%
                          inner_join(per_row, by = keys) %>%
                          mutate(expected = replicates$n_replicates + 1,
                                 n_draws = replicates$n_draws,
                                 ratio = sd_replicates / se,
                                 below = ratio < REPLICATE_BAR))

      # (d) Per fit: how its maxima went, and every coefficient's standard
      # deviation over its estimates, in its jackknife standard error. The
      # last diagonal element of L by its absolute value, as the likelihood
      # does not change with its sign (the rule of decisions 29.7)
      for (fit_name in replicates$fits) {
        fit_maxima <- replicates$maxima %>%
          filter(fit == fit_name) %>%
          arrange(replicate)
        theta_rows <- replicates$thetas[[fit_name]][c(TRUE, fit_maxima$converged), ,
                                                    drop = FALSE]
        last_random <- tail(results_arm[[fit_name]]$random$name, 1)
        last_diagonal <- paste0("chol.", last_random, ":", last_random)
        if (last_diagonal %in% colnames(theta_rows)) {
          theta_rows[, last_diagonal] <- abs(theta_rows[, last_diagonal])
        }
        # apply(m, 2, sd): the standard deviation of each column, over the
        # estimates
        sd_coefficients <- apply(theta_rows, 2, sd)
        se_fit <- jackknives_arm[[fit_name]]$se
        coefficient_ratio <- sd_coefficients /
          se_fit$se_jackknife[match(names(sd_coefficients), se_fit$parameter)]
        coefficient_rows <- bind_rows(coefficient_rows, tibble(
          arm = arm_name, fit = fit_name, coefficients = length(coefficient_ratio),
          median_ratio = median(coefficient_ratio),
          largest_ratio = max(coefficient_ratio),
          largest_coefficient = names(coefficient_ratio)[which.max(coefficient_ratio)]
        ))
        converged_values <- fit_maxima %>%
          filter(converged)
        maxima_rows <- bind_rows(maxima_rows, tibble(
          arm = arm_name, fit = fit_name,
          converged = paste(nrow(converged_values), "of", nrow(fit_maxima)),
          restarts = sum(converged_values$restarts),
          gradients = median(converged_values$iterations),
          largest_scaled_gradient = if (nrow(converged_values) > 0)
            max(converged_values$scaled_gradient) else NA_real_,
          minutes = sum(fit_maxima$minutes),
          log_likelihood = results_arm[[fit_name]]$fit$log_likelihood,
          sd_log_likelihood = sd(c(results_arm[[fit_name]]$fit$log_likelihood,
                                   converged_values$log_likelihood)),
          errors = sum(!is.na(fit_maxima$error))
        ))
        # The element of L of THIN_CHECK, outside the verdict
        if (arm_name == THIN_CHECK$arm && fit_name == THIN_CHECK$fit &&
            THIN_CHECK$element %in% colnames(theta_rows)) {
          element_row <- tibble(
            estimate = theta_rows[1, THIN_CHECK$element],
            estimates = nrow(theta_rows),
            sd_replicates = sd(theta_rows[, THIN_CHECK$element]),
            se = se_fit$se_jackknife[se_fit$parameter == THIN_CHECK$element]
          )
        }
      }
      arms_measured <- c(arms_measured, arm_name)
    }

    # (e) The rows of the verdict, per arm, and the verdict. Where no arm has
    # replicates of the fits on the drive (11 has not run in this run, or its
    # replicates are of other fits), there is no verdict, which is no error.
    rows_in_verdict <- NA_integer_
    if (length(arms_measured) == 0) {
      cat("   No verdict (decisions 27.5.2): no arm has replicates of the fits on the drive\n")
    } else {
      verdict_rows <- rows %>%
        filter(measure != "variance")
      rows_in_verdict <- nrow(verdict_rows)
      for (arm_name in arms_measured) {
        cat("   ", arm_name, ":\n", sep = "")
        print_table(verdict_rows %>%
                      filter(arm == arm_name) %>%
                      transmute(fit, measure, technology_1, technology_2,
                                estimate = format_small(estimate, 3), estimates,
                                sd_replicates = format_small(sd_replicates, 2),
                                se = format_small(se, 3), ratio = format_small(ratio, 2),
                                bar = if_else(below, "", "*")))
      }
      below <- verdict_rows$below
      complete <- length(arms_measured) == length(ARMS) &&
        all(verdict_rows$estimates == verdict_rows$expected)
      verdict <- "NOT STABLE"
      if (!complete) {
        verdict <- paste("NOT TAKEN: an arm without replicates of the fits on the drive, or a",
                         "replicate that did not converge")
      } else if (all(below)) {
        verdict <- "STABLE"
      }
      cat("   The verdict (decisions 27.5.2): ", sum(below), " of ", nrow(verdict_rows),
          " rows below ", REPLICATE_BAR, " in ",
          paste("arm", arms_measured, collapse = " and "), "; ", verdict, "\n", sep = "")
      largest <- verdict_rows %>%
        arrange(desc(ratio)) %>%
        slice(1)
      draws_factor <- (largest$ratio / REPLICATE_BAR)^2
      cat("   The largest: ", largest$arm, ", ", largest$fit, ", ", largest$measure, " ",
          largest$technology_1, " / ", largest$technology_2, ", ",
          format_small(largest$ratio, 2), " standard errors", sep = "")
      # signif(): rounded to two significant digits; format(scientific =
      # FALSE): without scientific notation, which a number above 100 would
      # otherwise take. The factor takes the standard deviation to fall with
      # the square root of the draws; with randomised Halton draws it can fall
      # faster, and the largest of many rows is pushed up by its noise, so the
      # factor errs on the side of more draws.
      if (draws_factor > 1) {
        cat("; below ", REPLICATE_BAR, " with about ",
            format(signif(draws_factor, 2), big.mark = ",", scientific = FALSE),
            " times the draws, about ",
            format(signif(draws_factor * largest$n_draws, 2), big.mark = ",",
                   scientific = FALSE),
            " per expert, if the standard deviation falls with the square root of the ",
            "draws (with these draws it usually falls faster, so this errs on the side of ",
            "more draws)", sep = "")
      }
      cat("\n")

      # (f) Outside the verdict
      cat("   Outside the verdict (decisions 26.8 (a) (ii)), in jackknife standard errors:\n")
      if (nrow(element_row) == 1) {
        cat("   The element of L of Model 2 in arm ", THIN_CHECK$arm, " in the row of the gas ",
            "or oil heating and the column of district heating: ",
            format_small(element_row$estimate, 3), "; standard deviation over its ",
            element_row$estimates, " estimates ", format_small(element_row$sd_replicates, 2),
            ", se ", format_small(element_row$se, 3), ", ratio ",
            format_small(element_row$sd_replicates / element_row$se, 2), "\n", sep = "")
      } else {
        cat("   The element of L of Model 2 in arm ", THIN_CHECK$arm, ": not measured, as ",
            "that arm has no replicates of the fits on the drive, or its Model 2 not the ",
            "element\n", sep = "")
      }
      cat("   Model 2's variance of each taste against the heat pump:\n")
      print_table(rows %>%
                    filter(measure == "variance") %>%
                    transmute(arm, option = technology_1,
                              estimate = format_small(estimate, 3), estimates,
                              sd_replicates = format_small(sd_replicates, 2),
                              se = format_small(se, 3), ratio = format_small(ratio, 2),
                              bar = if_else(below, "", "*")))
      cat("   Per fit, every coefficient's standard deviation over its estimates, in its ",
          "jackknife standard error:\n", sep = "")
      print_table(coefficient_rows %>%
                    transmute(arm, fit, coefficients,
                              median_ratio = format_small(median_ratio, 2),
                              largest_ratio = format_small(largest_ratio, 2),
                              largest_coefficient))
      if (IMPORTANCE_FINAL) {
        cat("   The maxima with importance sampling on the shifted draws, each from its ",
            "maximum on the plain draws of the set, or from the maximum of the fit it nests ",
            "where higher, as 06 starts them:\n", sep = "")
      } else {
        cat("   The maxima on the shifted draws, each from the reported maximum:\n")
      }
      print_table(maxima_rows %>%
                    transmute(arm, fit, converged, restarts, gradients,
                              largest_scaled_gradient = formatC(largest_scaled_gradient,
                                                                format = "e", digits = 1),
                              minutes = formatC(minutes, format = "f", digits = 1),
                              log_likelihood = formatC(log_likelihood, format = "f",
                                                       digits = 2),
                              sd_log_likelihood = format_small(sd_log_likelihood, 2),
                              errors))
      # The final run with importance sampling: the maxima on the plain draws
      # of each set, from which the proposals and the starts come; the
      # proposals of each fit; the experts' effective draws at its maxima; and
      # the second start (decisions 28.3.2 (b)), beside the verdict
      if (IMPORTANCE_FINAL) {
        final_plain <- tibble()
        final_proposals <- tibble()
        final_effective <- tibble()
        second_line <- paste0("   The second start (decisions 28.3.2 (b)): not run, as arm ",
                              THIN_CHECK$arm, " has no replicates of the fits on the drive")
        for (arm_name in arms_measured) {
          replicates <- readRDS(file.path(MODELS_DIR, arm_name, "replicates.rds"))
          for (fit_name in replicates$fits) {
            plain_fit <- replicates$plain_maxima %>%
              filter(fit == fit_name)
            plain_converged <- plain_fit %>%
              filter(converged)
            final_plain <- bind_rows(final_plain, tibble(
              arm = arm_name, fit = fit_name,
              converged = paste(nrow(plain_converged), "of", nrow(plain_fit)),
              restarts = sum(plain_converged$restarts),
              gradients = median(plain_converged$iterations),
              minutes = sum(plain_fit$minutes),
              errors = sum(!is.na(plain_fit$error))
            ))
            proposals_fit <- replicates$proposals %>%
              filter(fit == fit_name)
            final_proposals <- bind_rows(final_proposals, tibble(
              arm = arm_name, fit = fit_name,
              built_at = paste(unique(proposals_fit$built_at), collapse = ", "),
              sets = nrow(proposals_fit),
              mirror = sum(proposals_fit$mirror),
              median_last_ratio = median(proposals_fit$last_ratio),
              largest_modes_off = if (nrow(proposals_fit) > 0)
                max(proposals_fit$modes_off) else NA_real_
            ))
            effective_fit <- replicates$effective %>%
              filter(fit == fit_name)
            # A median or a 10th percentile over the experts needs MIN_N of
            # them (project profile, "Confidential data"; r-reviewer,
            # 2026-12-08), as in section 22b
            if (any(effective_fit$experts < MIN_N)) {
              stop("arm ", arm_name, ", fit ", fit_name, ": a median or a 10th percentile of ",
                   "the effective draws would rest on fewer than ", MIN_N, " experts")
            }
            reported_effective <- effective_fit %>%
              filter(replicate == -1)
            replicate_effective <- effective_fit %>%
              filter(replicate >= 1)
            final_effective <- bind_rows(final_effective, tibble(
              arm = arm_name, fit = fit_name,
              reported_median = reported_effective$median,
              reported_p10 = reported_effective$p10,
              reported_below_100 = reported_effective$below_100,
              replicates_median = median(replicate_effective$median),
              replicates_lowest_p10 = if (nrow(replicate_effective) > 0)
                min(replicate_effective$p10) else NA_real_,
              replicates_most_below_100 = if (nrow(replicate_effective) > 0)
                max(replicate_effective$below_100) else NA_real_
            ))
          }
          if (arm_name == THIN_CHECK$arm) {
            second_line <- second_start_line(replicates$second_start)
          }
        }
        cat("   The maxima on the plain draws of each set, each from the run's maximum on ",
            "the plain draws:\n", sep = "")
        print_table(final_plain %>%
                      transmute(arm, fit, converged, restarts, gradients,
                                minutes = formatC(minutes, format = "f", digits = 1), errors))
        cat("   The proposals of each set: built at the plain maximum of the fit named, the ",
            "sets with the mirror, the median distance of the last diagonal element of L ",
            "from 0 in jackknife standard errors, and the most experts whose mode was not ",
            "found well in a set:\n", sep = "")
        print_table(final_proposals %>%
                      transmute(arm, fit, built_at, sets, mirror,
                                median_last_ratio = format_small(median_last_ratio, 2),
                                largest_modes_off))
        cat("   The experts' effective draws, at the reported maximum and over the ",
            "replicates' maxima (median of their medians, the lowest 10th percentile, the ",
            "most experts below 100 draws):\n", sep = "")
        print_table(final_effective %>%
                      transmute(arm, fit,
                                reported_median = formatC(reported_median, format = "f",
                                                          digits = 0),
                                reported_p10 = formatC(reported_p10, format = "f", digits = 0),
                                reported_below_100,
                                replicates_median = formatC(replicates_median, format = "f",
                                                            digits = 0),
                                replicates_lowest_p10 = formatC(replicates_lowest_p10,
                                                                format = "f", digits = 0),
                                replicates_most_below_100))
        cat(second_line, "\n", sep = "")
      }
    }
    # The chances of the note, for N_REPLICATES + 1 estimates per row: the
    # square of a row's standard deviation times N_REPLICATES over the square
    # of its true value is chi-squared with N_REPLICATES degrees of freedom.
    # pchisq(): its distribution function; formatC(format = "fg"): two
    # significant digits, without scientific notation.
    chance_above <- function(true_ratio) {
      pchisq(N_REPLICATES * (REPLICATE_BAR / true_ratio)^2, N_REPLICATES, lower.tail = FALSE)
    }
    percent_text <- function(p) {
      paste0(formatC(100 * p, format = "fg", digits = 2), "%")
    }
    # With all rows of the verdict at a true 0.05, the chance that the
    # verdict still fails, if the rows were independent
    all_rows_text <- ""
    if (!is.na(rows_in_verdict)) {
      all_rows_text <- paste0(
        "So with all ", rows_in_verdict, " rows at a true 0.05, the verdict still fails ",
        "with a chance of about ",
        percent_text(1 - (1 - chance_above(0.05))^rows_in_verdict),
        ", if the rows were independent."
      )
    }
    procedure_text <- paste(
      "shifted at random, one shift per prime and set (randomised quasi-Monte Carlo;",
      "Train 2009, section 9.3.4), the same shifts for every fit of an arm, each from the",
      "reported maximum to a scaled gradient below 1e-6."
    )
    if (IMPORTANCE_FINAL) {
      procedure_text <- paste(
        "shifted at random, one shift per prime and set (randomised quasi-Monte Carlo;",
        "Train 2009, section 9.3.4), the same shifts for every fit of an arm. Each",
        "replicate repeats 06's procedure of the final run with importance sampling on",
        "its draws (Max, 2026-12-08, decisions 29.6 (a) (ii)): each fit's maximum on",
        "the plain draws of the set, from the run's plain maximum; the proposals at that",
        "maximum of the fit whose proposals the reported fit carries (the fits without",
        "year x demand those of the same model with it), the mirror decided by that",
        "fit's jackknife on the plain draws; and the fit with importance sampling from",
        "its plain maximum, or from the maximum of the fit it nests where that is",
        "higher, each to a scaled gradient below 1e-6. The plain maxima start from the",
        "run's plain maximum, where 06 starts them from mlogit's or the nested fit's,",
        "which changes where BFGS ends only if the likelihood has two maxima; the",
        "second start, beside the verdict, looks for one along the element of L that",
        "few experts carry (decisions 28.3.2 (b)): it returns where it ends with a",
        "log-likelihood within 0.001 of the reported one and every coefficient within",
        "0.01 jackknife standard errors (Claude's reading, open, decisions 33)."
      )
    }
    print_note(
      "Each fit of 11_replicate_draws.R, the five behind section 21, estimated again on",
      "sets of draws of the same number and kind: the Halton sequences of the estimation",
      procedure_text,
      "estimates: the reported",
      "estimate and the replicates' that converged; sd_replicates: their standard",
      "deviation; se: the row's jackknife standard error (draw_sd of 08 and 09, as in",
      "section 21); ratio: sd_replicates over se. * marks a row at or above the bar of",
      paste0(REPLICATE_BAR, ","), "which the check fixed on 8 December before it ran (Max,",
      "2026-12-08, decisions 27.5.2): a run is stable where every row of both arms is",
      "below it and every replicate converged. A row whose true ratio is below the bar",
      "adds less than 1% to the variance of its number. sd_replicates measures the part",
      "of the simulation error that differs from one set of draws to the next, not the",
      "bias of the simulated log-likelihood that every set of the same number shares.",
      paste0("With ", N_REPLICATES + 1, " estimates, a ratio is known to within about ",
             formatC(100 / sqrt(2 * N_REPLICATES), format = "fg", digits = 2),
             "% of itself, so a"),
      "row near the bar can fall on either side, and the verdict errs towards NOT",
      "STABLE: a row whose true ratio is 0.07 shows 0.1 or more with a chance of about",
      paste0(percent_text(chance_above(0.07)), ", one at 0.05 with about ",
             percent_text(chance_above(0.05)), ", while a row at 0.13 passes with a chance of"),
      paste0("about ", percent_text(1 - chance_above(0.13)), " (a chi-squared with ",
             N_REPLICATES, " degrees of freedom)."),
      all_rows_text,
      "The last diagonal element of L enters the coefficients' ratios by its absolute",
      "value, as the likelihood does not change with its sign (decisions 29.7).",
      "Outside the verdict: the element of L of arm fw's Model 2 that links the tastes",
      "for the gas or oil heating and for district heating (se: se_jackknife of its",
      "fit) and Model 2's variances (var_larger of 09); per fit, the median and the",
      "largest ratio over its coefficients (se: se_jackknife of the fit), and the",
      "coefficient of the largest. The maxima: how many converged, the restarts of",
      "BFGS, the median gradients per maximum, the largest scaled gradient, the minutes",
      "of all maxima, the reported log-likelihood, and the standard deviation of the",
      "log-likelihoods at the maxima, the reported one included; errors: maxima that",
      "stopped with an error, which 11's log names."
    )
  })

  # 7. The pilot of importance sampling -------------------------------------------
  # (Max, 2026-12-08, decisions 29): 11 with EES_IMPORTANCE_PILOT = 1 repeats on
  # each set of draws what the final run would do once: the experts' proposals
  # built at the plain maximum of that set, and the fit estimated with
  # importance sampling on the same draws from there; set 0 is the estimation's
  # draws, from the reported maximum, and set r the draws of replicate r of
  # section 22, from its maximum. The verdict is that of section 22 (decisions
  # 27.5.2) on the estimates of the sets: the rule the final run would be
  # judged by, applied to the procedure it would use, fixed before the pilot
  # ran (decisions 29). Beside each row, the ratio of section 22 on the plain
  # draws, and how far set 0, the estimate the final run would report, lies
  # from the reported one. Outside the verdict as in section 22, with the
  # experts' effective draws and the proposals.
  # The pilot runs on the fits on the plain draws; in the final run with
  # importance sampling, section 22 is the check of its draws
  if (IMPORTANCE_FINAL) {
    section("22b. The pilot of importance sampling (decisions 29)", {
      cat("   Not in the final run with importance sampling: the pilot ran on the run on ",
          "the plain draws (its check file), and section 22 checks this run's draws\n",
          sep = "")
    })
  } else {
    section(paste0("22b. The pilot of importance sampling (11_replicate_draws.R with ",
                   "EES_IMPORTANCE_PILOT = 1; decisions 29): the fits behind the rows of ",
                   "section 21 with importance sampling on the estimation's draws (set 0) and ",
                   "on the shifted draws of section 22, each set from its plain maximum; per ",
                   "row, the standard deviation over the sets, in jackknife standard errors"), {
      if (is.null(aggregates$spread) || is.null(aggregates$explained)) {
        stop("08 or 09 has not run in this run")
      }
      rows_08_09 <- bind_rows(
        aggregates$spread$measures %>%
          filter(measure %in% c("sd", "correlation")) %>%
          transmute(arm, fit = model, measure, technology_1, technology_2, estimate,
                    se = draw_sd),
        aggregates$explained$explained %>%
          filter(measure == "share_residual", technology_2 == REFERENCE_OPTION) %>%
          transmute(arm, fit = comparison, measure = "share (a)", technology_1,
                    technology_2, estimate, se = draw_sd),
        aggregates$explained$explained %>%
          filter(comparison == "house_main", measure == "var_larger",
                 technology_2 == REFERENCE_OPTION) %>%
          transmute(arm, fit = "main", measure = "variance", technology_1, technology_2,
                    estimate, se = draw_sd)
      )
      keys <- c("arm", "fit", "measure", "technology_1", "technology_2")
      rows <- tibble()
      element_row <- tibble()
      coefficient_rows <- tibble()
      maxima_rows <- tibble()
      effective_rows <- tibble()
      proposal_rows <- tibble()
      arms_measured <- c()
      for (arm_name in ARMS) {
        pilot_file <- file.path(MODELS_DIR, arm_name, "replicates_importance.rds")
        if (!file.exists(pilot_file)) {
          cat("   Arm ", arm_name, ": no replicates_importance.rds, as the pilot has not run ",
              "in this run\n", sep = "")
          next
        }
        pilot <- readRDS(pilot_file)
        # Of this version of the pilot's procedure (PILOT_VERSION of
        # functions/replicate_draws.R), so that the replicates of an earlier
        # procedure are never read as this one's (the review of 8 December)
        if (!identical(pilot$pilot_version, PILOT_VERSION)) {
          cat("   Arm ", arm_name, ": left out, as its replicates_importance.rds is of another ",
              "version of the pilot's procedure: run 11 with EES_IMPORTANCE_PILOT = 1 again\n",
              sep = "")
          next
        }
        plain_file <- file.path(MODELS_DIR, arm_name, "replicates.rds")
        plain <- NULL
        if (file.exists(plain_file)) {
          plain <- readRDS(plain_file)
        }
        # (a) Of the fits on the drive, which 08 and 09 read, as in section 22,
        # and started from the replicates on the plain draws of section 22
        results_arm <- list()
        jackknives_arm <- list()
        not_same <- c()
        for (fit_name in pilot$fits) {
          fit_dir <- file.path(MODELS_DIR, arm_name, fit_name)
          results_arm[[fit_name]] <- readRDS(file.path(fit_dir, "results.rds"))
          jackknives_arm[[fit_name]] <- readRDS(file.path(fit_dir, "jackknife.rds"))
          if (!identical(pilot$fingerprints[[fit_name]], results_arm[[fit_name]]$fingerprint)) {
            not_same <- c(not_same, paste("the pilot's", fit_name))
          }
        }
        if (is.null(plain) || !identical(pilot$plain_fingerprint, plain$fingerprint)) {
          not_same <- c(not_same, "the replicates on the plain draws it started from")
        }
        for (file_name in c("spread", "explained")) {
          recorded <- aggregates[[file_name]]$fingerprints[[arm_name]]
          if (length(recorded) == 0) {
            not_same <- c(not_same, paste0(file_name, ".rds, which records no fit"))
          }
          for (fit_name in names(recorded)) {
            if (!fit_name %in% pilot$fits ||
                !identical(recorded[[fit_name]],
                           copy_fingerprint(results_arm[[fit_name]],
                                            jackknives_arm[[fit_name]]))) {
              not_same <- c(not_same, paste0(file_name, ".rds's ", fit_name))
            }
          }
        }
        if (length(not_same) > 0) {
          cat("   Arm ", arm_name, ": left out, as these are not of the fits on the drive: ",
              paste(not_same, collapse = ", "), "\n", sep = "")
          next
        }
        code_text <- "code not recorded"
        if (!is.null(pilot$code_state)) {
          code_text <- paste0("code at git ", pilot$code_state$git_commit,
                              if (isTRUE(pilot$code_state$git_clean)) ", as committed"
                              else ", not all as committed")
        }
        cat("   Arm ", arm_name, ": replicates_importance.rds written ",
            format(pilot$date, "%Y-%m-%d %H:%M"), ", set 0 and ", pilot$n_replicates,
            " sets of section 22 on ", count_shown(pilot$n_draws), " draws per expert in ",
            formatC(pilot$minutes, format = "f", digits = 0), " minutes, at most ",
            format_small(max(pilot$peak_gb_main, pilot$peak_gb_sessions), 2),
            " GB of memory in an R session (", code_text, "), of the fits on the drive and ",
            "the replicates of section 22\n", sep = "")

        # (b) The rows are 08's and 09's, and at the reported maximum the pilot's
        # values are 08's and 09's estimates
        at_reported <- pilot$measures_start %>%
          mutate(arm = arm_name)
        in_08_09 <- rows_08_09 %>%
          filter(arm == arm_name)
        if (nrow(anti_join(in_08_09, at_reported, by = keys)) > 0 ||
            nrow(anti_join(at_reported, in_08_09, by = keys)) > 0) {
          stop("arm ", arm_name, ": the pilot's rows are not those of 08 and 09")
        }
        reported_gap <- at_reported %>%
          inner_join(in_08_09, by = keys) %>%
          mutate(gap = abs(value - estimate) / pmax(abs(estimate), 1))
        if (max(reported_gap$gap) > 1e-8) {
          stop("arm ", arm_name, ": at the reported maximum, the pilot's measures are not ",
               "08's and 09's (largest relative gap ", format_small(max(reported_gap$gap), 2), ")")
        }

        # (c) Per row: set 0's value, the standard deviation over the sets, and
        # that over the plain estimates of section 22 on the same draws
        per_row <- pilot$measures %>%
          mutate(arm = arm_name) %>%
          group_by(arm, fit, measure, technology_1, technology_2) %>%
          summarise(set_0 = value[replicate == 0], estimates = sum(!is.na(value)),
                    sd_sets = sd(value, na.rm = TRUE), .groups = "drop")
        per_row_plain <- plain$measures %>%
          mutate(arm = arm_name) %>%
          group_by(arm, fit, measure, technology_1, technology_2) %>%
          summarise(sd_plain = sd(value, na.rm = TRUE), .groups = "drop")
        rows <- bind_rows(rows, in_08_09 %>%
                            inner_join(per_row, by = keys) %>%
                            left_join(per_row_plain, by = keys) %>%
                            mutate(expected = pilot$n_replicates + 1,
                                   n_draws = pilot$n_draws,
                                   move = (set_0 - estimate) / se,
                                   ratio = sd_sets / se,
                                   ratio_plain = sd_plain / se,
                                   below = ratio < REPLICATE_BAR))

        # (d) Per fit: the maxima, the experts' effective draws, the proposals,
        # and every coefficient's standard deviation over the sets. Row s + 1 of
        # a fit's thetas is set s.
        for (fit_name in pilot$fits) {
          fit_maxima <- pilot$maxima %>%
            filter(fit == fit_name) %>%
            arrange(replicate)
          converged_values <- fit_maxima %>%
            filter(converged)
          maxima_rows <- bind_rows(maxima_rows, tibble(
            arm = arm_name, fit = fit_name,
            converged = paste(nrow(converged_values), "of", nrow(fit_maxima)),
            restarts = sum(converged_values$restarts),
            gradients = median(converged_values$iterations),
            largest_scaled_gradient = if (nrow(converged_values) > 0)
              max(converged_values$scaled_gradient) else NA_real_,
            minutes = sum(fit_maxima$minutes),
            median_gain = median(converged_values$log_likelihood -
                                   converged_values$log_likelihood_start),
            errors = sum(!is.na(fit_maxima$error))
          ))
          fit_effective <- pilot$effective %>%
            filter(fit == fit_name)
          at_plain <- fit_effective %>%
            filter(replicate == -1)
          at_sets <- fit_effective %>%
            filter(replicate >= 0)
          # A median or a 10th percentile over the experts needs MIN_N of them
          # (project profile, "Confidential data")
          if (any(fit_effective$experts < MIN_N)) {
            stop("arm ", arm_name, ", fit ", fit_name, ": a median or a 10th percentile of the ",
                 "effective draws would rest on fewer than ", MIN_N, " experts")
          }
          effective_rows <- bind_rows(effective_rows, tibble(
            arm = arm_name, fit = fit_name, experts = at_plain$experts,
            plain_median = at_plain$median, plain_p10 = at_plain$p10,
            plain_below_100 = at_plain$below_100,
            sets = nrow(at_sets),
            lowest_median = if (nrow(at_sets) > 0) min(at_sets$median) else NA_real_,
            lowest_p10 = if (nrow(at_sets) > 0) min(at_sets$p10) else NA_real_,
            most_below_100 = if (nrow(at_sets) > 0) max(at_sets$below_100) else NA_real_
          ))
          fit_proposals <- pilot$proposals %>%
            filter(fit == fit_name)
          # Counts and medians over the experts, no expert's own value (project
          # profile, "Confidential data"; the review of 8 December)
          proposal_rows <- bind_rows(proposal_rows, tibble(
            arm = arm_name, fit = fit_name,
            mirrored = paste(sum(fit_proposals$mirror), "of", nrow(fit_proposals)),
            last_ratio_lowest = min(fit_proposals$last_ratio),
            last_ratio_highest = max(fit_proposals$last_ratio),
            modes_off = max(fit_proposals$modes_off),
            median_newton_steps = max(fit_proposals$median_newton_steps)
          ))
          theta_rows <- pilot$thetas[[fit_name]][fit_maxima$converged, , drop = FALSE]
          # The last diagonal element of L by its absolute value: the likelihood
          # does not identify its sign, which can differ between the sets where
          # the proposals took the mirror (functions/importance_sampling.R)
          last_element <- unique(fit_proposals$last_element)
          if (length(last_element) == 1 && !is.na(last_element) &&
              last_element %in% colnames(theta_rows)) {
            theta_rows[, last_element] <- abs(theta_rows[, last_element])
          }
          se_fit <- jackknives_arm[[fit_name]]$se
          if (nrow(theta_rows) >= 2) {
            sd_coefficients <- apply(theta_rows, 2, sd)
            coefficient_ratio <- sd_coefficients /
              se_fit$se_jackknife[match(names(sd_coefficients), se_fit$parameter)]
            coefficient_rows <- bind_rows(coefficient_rows, tibble(
              arm = arm_name, fit = fit_name, coefficients = length(coefficient_ratio),
              median_ratio = median(coefficient_ratio),
              largest_ratio = max(coefficient_ratio),
              largest_coefficient = names(coefficient_ratio)[which.max(coefficient_ratio)]
            ))
          }
          if (arm_name == THIN_CHECK$arm && fit_name == THIN_CHECK$fit &&
              THIN_CHECK$element %in% colnames(theta_rows) && nrow(theta_rows) >= 2) {
            se_element <- se_fit$se_jackknife[se_fit$parameter == THIN_CHECK$element]
            element_row <- tibble(
              reported = results_arm[[fit_name]]$coefficients[[THIN_CHECK$element]],
              set_0 = pilot$thetas[[fit_name]][1, THIN_CHECK$element],
              estimates = nrow(theta_rows),
              sd_sets = sd(theta_rows[, THIN_CHECK$element]),
              se = se_element
            )
          }
        }
        arms_measured <- c(arms_measured, arm_name)
      }

      # (e) The rows of the verdict, per arm, and the verdict, as in section 22
      if (length(arms_measured) == 0) {
        cat("   No verdict (decisions 29): no arm has a pilot of the fits on the drive\n")
      } else {
        verdict_rows <- rows %>%
          filter(measure != "variance")
        for (arm_name in arms_measured) {
          cat("   ", arm_name, ":\n", sep = "")
          print_table(verdict_rows %>%
                        filter(arm == arm_name) %>%
                        transmute(fit, measure, technology_1, technology_2,
                                  estimate = format_small(estimate, 3),
                                  set_0 = format_small(set_0, 3), move = format_small(move, 2),
                                  estimates, sd_sets = format_small(sd_sets, 2),
                                  se = format_small(se, 3), ratio = format_small(ratio, 2),
                                  ratio_plain = format_small(ratio_plain, 2),
                                  bar = if_else(below, "", "*")))
        }
        below <- verdict_rows$below
        complete <- length(arms_measured) == length(ARMS) &&
          all(verdict_rows$estimates == verdict_rows$expected)
        verdict <- "NOT STABLE"
        if (!complete) {
          verdict <- paste("NOT TAKEN: an arm without a pilot of the fits on the drive, or a",
                           "set whose maximum did not converge")
        } else if (all(below)) {
          verdict <- "STABLE"
        }
        cat("   The verdict of the pilot (decisions 29, by the rule of 27.5.2): ", sum(below),
            " of ", nrow(verdict_rows), " rows below ", REPLICATE_BAR, " in ",
            paste("arm", arms_measured, collapse = " and "), "; ", verdict, "\n", sep = "")
        largest <- verdict_rows %>%
          arrange(desc(ratio)) %>%
          slice(1)
        draws_factor <- (largest$ratio / REPLICATE_BAR)^2
        cat("   The largest: ", largest$arm, ", ", largest$fit, ", ", largest$measure, " ",
            largest$technology_1, " / ", largest$technology_2, ", ",
            format_small(largest$ratio, 2), " standard errors", sep = "")
        if (draws_factor > 1) {
          cat("; below ", REPLICATE_BAR, " with about ",
              format(signif(draws_factor, 2), big.mark = ",", scientific = FALSE),
              " times the draws, about ",
              format(signif(draws_factor * largest$n_draws, 2), big.mark = ",",
                     scientific = FALSE),
              " per expert, if the standard deviation falls with the square root of the ",
              "draws", sep = "")
        }
        cat("\n")
        cat("   Over the rows of the verdict, the median ratio with importance sampling ",
            format_small(median(verdict_rows$ratio), 2), ", on the plain draws ",
            format_small(median(verdict_rows$ratio_plain), 2), "; set 0 lies at most ",
            format_small(max(abs(verdict_rows$move)), 2), " standard errors from the reported ",
            "estimate\n", sep = "")

        # (f) Outside the verdict
        cat("   Outside the verdict, in jackknife standard errors:\n")
        if (nrow(element_row) == 1) {
          cat("   The element of L of Model 2 in arm ", THIN_CHECK$arm, " in the row of the gas ",
              "or oil heating and the column of district heating: reported ",
              format_small(element_row$reported, 3), ", set 0 ",
              format_small(element_row$set_0, 3), "; standard deviation over its ",
              element_row$estimates, " estimates ", format_small(element_row$sd_sets, 2),
              ", se ", format_small(element_row$se, 3), ", ratio ",
              format_small(element_row$sd_sets / element_row$se, 2), "\n", sep = "")
        } else {
          cat("   The element of L of Model 2 in arm ", THIN_CHECK$arm, ": not measured, as ",
              "that arm has no pilot of the fits on the drive, or its Model 2 not the ",
              "element\n", sep = "")
        }
        cat("   Model 2's variance of each taste against the heat pump:\n")
        print_table(rows %>%
                      filter(measure == "variance") %>%
                      transmute(arm, option = technology_1,
                                estimate = format_small(estimate, 3),
                                set_0 = format_small(set_0, 3), move = format_small(move, 2),
                                estimates, sd_sets = format_small(sd_sets, 2),
                                se = format_small(se, 3), ratio = format_small(ratio, 2),
                                ratio_plain = format_small(ratio_plain, 2),
                                bar = if_else(below, "", "*")))
        cat("   Per fit, every coefficient's standard deviation over the sets, in its ",
            "jackknife standard error:\n", sep = "")
        print_table(coefficient_rows %>%
                      transmute(arm, fit, coefficients,
                                median_ratio = format_small(median_ratio, 2),
                                largest_ratio = format_small(largest_ratio, 2),
                                largest_coefficient))
        cat("   The experts' effective draws: at the reported maximum on the plain draws, and ",
            "the lowest over the sets at their maxima with importance sampling:\n", sep = "")
        print_table(effective_rows %>%
                      transmute(arm, fit, experts,
                                plain_median = formatC(plain_median, format = "f", digits = 0),
                                plain_p10 = formatC(plain_p10, format = "f", digits = 0),
                                plain_below_100, sets,
                                lowest_median = formatC(lowest_median, format = "f", digits = 0),
                                lowest_p10 = formatC(lowest_p10, format = "f", digits = 0),
                                most_below_100))
        cat("   The proposals, per fit over the sets:\n")
        print_table(proposal_rows %>%
                      transmute(arm, fit, mirrored,
                                last_ratio_lowest = format_small(last_ratio_lowest, 2),
                                last_ratio_highest = format_small(last_ratio_highest, 2),
                                modes_off, median_newton_steps))
        cat("   The maxima with importance sampling, each set from its plain maximum:\n")
        print_table(maxima_rows %>%
                      transmute(arm, fit, converged, restarts, gradients,
                                largest_scaled_gradient = formatC(largest_scaled_gradient,
                                                                  format = "e", digits = 1),
                                minutes = formatC(minutes, format = "f", digits = 1),
                                median_gain = format_small(median_gain, 2), errors))
      }
      print_note(
        "The pilot of importance sampling (Max, 2026-12-08, decisions 29): each fit of",
        "section 22 estimated with importance sampling (functions/importance_sampling.R)",
        "on the estimation's draws (set 0) and on the shifted draws of each replicate of",
        "section 22, each set from its maximum on the plain draws (set 0 from the reported",
        "maximum), with each expert's draws moved to a normal around the mode of the",
        "expert's posterior at that start and a tenth kept from the model's own",
        "distribution, to a scaled gradient below 1e-6. So each set repeats what the final",
        "run would do once. estimate: 08's and 09's, on the plain draws; set_0: the pilot's",
        "estimate on the estimation's draws, the one the final run would report; move:",
        "set_0 less estimate; estimates: the sets that converged; sd_sets: the standard",
        "deviation over them; se: the row's jackknife standard error (draw_sd of 08 and",
        "09, as in sections 21 and 22); ratio: sd_sets over se; ratio_plain: the ratio of",
        "section 22, over the plain estimates on the same draws. The verdict is that of",
        paste0("section 22 (decisions 27.5.2): every row below ", REPLICATE_BAR, " in both arms"),
        "and every set converged. With five estimates the verdict errs towards NOT STABLE",
        "as in section 22: a row whose true ratio is 0.07 shows 0.1 or more with a chance",
        "of about 9%, one at 0.05 with about 0.3%; so with all 77 rows at a true 0.05 the",
        "verdict still fails with a chance of about one in five, if the rows were",
        "independent (1 - 0.997^77). sd_sets measures the part of the simulation error",
        "that differs between sets of draws, not the bias that every set shares. Outside",
        "the verdict as in section 22, the coefficients with the last diagonal element of",
        "L by its absolute value, as the likelihood does not identify its sign; effective",
        "draws: per expert, (sum of w P)^2 / sum of (w P)^2 over the draws, P the",
        "probability of the expert's answers at a draw and w its weight, the median and",
        "the 10th percentile over the experts and how many rest on fewer than 100, at the",
        "reported maximum on the plain draws and the lowest over the sets; mirrored: the",
        "sets whose proposals took the mirror, where the last diagonal element of L lay",
        paste0("within ", IMPORTANCE_MIRROR_RATIO, " jackknife standard errors of 0 at the"),
        "start (last_ratio: its distance from 0 in them, lowest and highest over the",
        paste0("sets); modes_off: the experts whose gradient at the mode is above ",
               IMPORTANCE_MODE_TOLERANCE, ","),
        "the most over the sets (0: every mode found); median_newton_steps: the median of",
        "the experts' Newton steps, the largest over the sets; median_gain: the rise of",
        "the log-likelihood from the start, the median over the sets."
      )
    })
  }
}, finally = {
  sink()
  options(old_options)
})
message("Written to ", CHECK_FILE)
