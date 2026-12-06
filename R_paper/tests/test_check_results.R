################################################################################
# test_check_results.R — does R_paper/check_results.R keep out of
#                        check_results.txt what may not leave the secure drive?
# Inputs : a synthetic run of the paper up to its check file:
#          R_paper/tests/simulate_data.R, 01, 02, 06 in both arms, 07, 08, 09
# Outputs: one line per check in the log; two copies of the files that the
#          check script reads, with the planted cases, and the check file
#          written on each, in <synthetic folder>/test_check_results_<n>/.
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
#          script saved where it is that script's count; a thin cell planted
#          at the base of the main customers prints as the base in section 6;
#          a cell planted with
#          one expert in arm nofw is counted in section 6 and holds up one
#          coefficient alone in section 13 (the tests of section 15 are those
#          09 saved before the plant; test_alone_cell.R runs 09 on such a
#          cell). The verdict of the Newton check without the elements of L
#          and with the tastes, its line for L and its five largest changes of
#          each kind are those 06 saved, and each check's state of the code
#          prints, or "code not recorded" (section 14); in arm fw, the check of
#          the element of L that few experts carry (15.7 (b)) prints the
#          experts of the arm counted here, those left out, their maxima and
#          the counts of their prices as 06 saved them, the counts of the arm
#          counted here, a planted move of 1.23456e-12 and gain of 1e-100 in
#          scientific notation, and a planted state of the code. In each arm one interval
#          of share (a) is planted unbounded: "[unbounded]" prints in section
#          19 as often as 09 saved such an interval, an infinite bound never
#          as a number, and how far the planted row's draws lie from its
#          estimate as the number its saved mean and standard deviation give.
#          Section 19 prints the coverage check of (a) on the count of
#          simulated estimates that 09 saved, names the interval 09 chose, and
#          has a row of it per comparison, ratio and option; 09 saved (a) and
#          its two rows with that interval and every other measure with the
#          percentiles (15.4 (b)); its choice follows its criterion, recomputed
#          here from the saved coverage, and so does the second criterion,
#          among the bounded estimates, whose rows print as 09 saved them; in
#          each arm a bounded row planted one-sided is counted, and the
#          unbounded one planted one-sided too is not.
#          In each arm one p of section 15 is planted at 1e-100: it prints as
#          1e-100, not with a hundred digits, as setup.R turns scientific
#          notation off. The aggregates of 07 to 09
#          are of the fits on the drive (sections 12 and 17). On a second
#          copy, the same groups have MIN_N experts and their values print:
#          the searches of the first copy would have found them.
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
PLANTED_SECTION_17 <- c("77.7 (3.3)", "65.4 (1.1)")
# An effect without a count of its experts, which must print masked in both
# copies, as the mask fails closed (project profile)
PLANTED_NO_COUNT <- "54.3 (2.2)"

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
#' @return list: printed (the lines of the check file), check_file, copy_dir,
#'   answers (the copy's), n_options (of arm nofw), planted_19 (the rows of
#'   share (a) made unbounded, one per arm)
check_file_with_plants <- function(copy_dir, planted_n) {
  # 1. The copy: every file at the same place below the copy's folder as below
  # the synthetic folder. No model.rds and no scores.rds: the check script
  # reads neither.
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
                                          "thin_check.rds")),
                  file.path(fit_folder, "jackknife", "results.rds"))
    }
  }
  needed <- c(file.path(REPORT_DIR, "price_rule.rds"),
              file.path(CLEAN_DATA_DIR, c("reference_values.rds", "answers.rds")),
              file.path(RESULTS_DIR, c("house.rds", "spread.rds", "explained.rds")),
              file.path(MODELS_DIR, "nofw", "cells.rds"),
              file.path(MODELS_DIR, "nofw", "main", "jackknife", "results.rds"),
              file.path(MODELS_DIR, THIN_CHECK$arm, THIN_CHECK$fit, "thin_check.rds"))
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
  # arm nofw over planted_n answers of the arm's experts in the sample
  reference_file <- copies[[file.path(CLEAN_DATA_DIR, "reference_values.rds")]]
  reference_values <- readRDS(reference_file)
  gas_row <- reference_values$prices$fuel == "gas"
  age_nofw <- reference_values$availability$variable == "age" &
    reference_values$availability$arm == "nofw"
  stopifnot(sum(gas_row) == 1, "age" %in% names(reference_values$covariates),
            sum(age_nofw) == 1, "age" %in% names(reference_values$arm_values$nofw))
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
    # And one bounded row of the noise part whose BC kept the percentile
    # interval, as fewer than 2.5% of its draws lie on one side, which the
    # synthetic data never have: the count of such rows must not be stuck at 0.
    # The row just made unbounded is marked too, as 09 saved it before
    # 2026-12-06: it prints "[unbounded]" and must not be counted.
    one_sided_row <- which(explained_copy$explained$arm == arm_name &
                             explained_copy$explained$comparison == "house_facts" &
                             explained_copy$explained$measure == "noise_part" &
                             is.finite(explained_copy$explained$ci_low))[1]
    stopifnot(!is.na(one_sided_row))
    explained_copy$explained$one_sided[one_sided_row] <- TRUE
    explained_copy$explained$one_sided[row] <- TRUE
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
  saveRDS(explained_copy, explained_file)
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
  saveRDS(thin_copy, thin_file)

  # 7. The check script on the copy. It takes its folders from config.R, which
  # reads EES_SYNTHETIC_DIR when the script sources R_paper/setup.R; setup.R
  # again afterwards gives back the folders of the synthetic run. Sys.setenv():
  # sets an environment variable for this R session.
  Sys.setenv(EES_SYNTHETIC_DIR = copy_dir)
  source(file.path("R_paper", "check_results.R"), encoding = "UTF-8",
         local = new.env())
  check_file <- CHECK_FILE
  Sys.setenv(EES_SYNTHETIC_DIR = synthetic_dir)
  source(file.path("R_paper", "setup.R"))
  stopifnot(startsWith(check_file, copy_dir))

  list(printed = readLines(check_file, encoding = "UTF-8"), check_file = check_file,
       copy_dir = copy_dir, answers = answers, n_options = length(sweeps),
       planted_19 = planted_19)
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
printed_1 <- section_text(printed, "1")
outcomes <- c(outcomes, check(
  "1: the flow, the sample by arm and profession and by answered vignettes",
  length(printed_1) == length(expected_1) && setequal(printed_1, expected_1) &&
    flow$n[nrow(flow)] == n_distinct(answers$resp_uid)
))

# Section 3: the arm's experts in the sample, counted here; the completers of
# the arm as the reference values hold them
rows_3 <- matched_rows(section_text(printed, "3"), paste0(
  "^ *\\S+ +\\S+ +(\\S+) +.+? +(TRUE|FALSE|NA) +(fw|nofw) +([0-9]+) +\\S+ +",
  "([0-9]+) +\\S+ +(TRUE|FALSE|NA)$"))
availability <- reference_values$availability
row_of <- match(paste(rows_3[, 2], rows_3[, 4]),
                paste(availability$variable, availability$arm))
outcomes <- c(outcomes, check(
  paste0("3: completers and experts in the sample in all ", nrow(rows_3), " rows"),
  nrow(rows_3) >= 10 && !anyNA(row_of) &&
    all(as.numeric(rows_3[, 5]) == availability$completers[row_of]) &&
    all(as.numeric(rows_3[, 6]) == experts_of_arm[rows_3[, 4]])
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

  # Section 6: the counts of the cells, as 06 saved them in cells.rds
  cells_arm <- readRDS(in_copy(file.path(est_dir, "cells.rds")))
  thin_cells <- cells_arm %>%
    filter(experts_choosing < MIN_N)
  expected_6 <- paste0("   Cells: ", nrow(cells_arm), "; with fewer than ", MIN_N,
                       " experts choosing: ", nrow(thin_cells), "; with one: ",
                       sum(cells_arm$experts_choosing == 1), "; empty: ",
                       sum(cells_arm$experts_choosing == 0))
  # Each thin cell names the term that is 1 at its value, or the base, but a
  # 0/1 term with one coefficient, whose term is its name
  for (i in seq_len(nrow(thin_cells))) {
    side <- ""
    if (is.na(thin_cells$term[i])) {
      side <- " (the base)"
    } else if (thin_cells$term[i] != thin_cells$characteristic[i]) {
      side <- paste0(" (", thin_cells$term[i], ")")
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
  outcomes <- c(outcomes, check(
    paste0("7, ", arm_name, ": experts, answers and coefficients of each of the ",
           length(fits), " fits"),
    nrow(rows_7) == length(fits) &&
      all(as.numeric(rows_7[, 3]) == experts_of_arm[[arm_name]]) &&
      all(as.numeric(rows_7[, 4]) == answers_of_arm[[arm_name]]) &&
      all(as.numeric(rows_7[, 6]) == parameters[rows_7[, 2]])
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
  rows_12 <- matched_rows(section_text(printed, "12", arm_name),
                          "^ *(\\S+) +(TRUE|FALSE) +([0-9]+) +\\S+ +([0-9]+) ")
  not_positive <- c()
  for (fit_name in rows_12[, 2]) {
    not_positive[fit_name] <- readRDS(in_copy(file.path(
      est_dir, fit_name, "jackknife.rds")))$not_positive_definite
  }
  outcomes <- c(outcomes, check(
    paste0("12, ", arm_name, ": the experts of each jackknife and those whose H - H_g ",
           "is not positive definite"),
    nrow(rows_12) == length(fits) &&
      all(as.numeric(rows_12[, 4]) == experts_of_arm[[arm_name]]) &&
      all(as.numeric(rows_12[, 5]) == not_positive[rows_12[, 2]])
  ))

  # Section 13: per fit, its coefficients, those on fewer than MIN_N experts and
  # those held up by one expert alone (coefficient_cells(), which
  # test_model_measures.R checks by hand); in nofw, the planted cell holds up
  # the one coefficient of HVAC installers x no recommendation in each fit
  # with the profession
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
    nrow(rows_13) == length(fits) &&
      all(as.numeric(rows_13[, 3]) == expected_13$coefficients) &&
      all(as.numeric(rows_13[, 4]) == expected_13$thin) &&
      all(as.numeric(rows_13[, 5]) == expected_13$alone) &&
      all(expected_13$alone == expected_13$planted)
  ))

  # Section 14, arm nofw: the rank and the iterations of each maximum, as 06
  # saved them; the verdict's two numbers and the elements of L apart (14.16.2
  # (c)); the five largest changes of each kind, from the ratios 06 saved
  if (arm_name == "nofw") {
    section_14 <- section_text(printed, "14", arm_name)
    fit_lines <- which(str_detect(section_14, "^   [a-z_]+, computed "))
    same_14 <- length(fit_lines) == 2
    verdict_14 <- length(fit_lines) == 2
    largest_14 <- length(fit_lines) == 2
    state_14 <- length(fit_lines) == 2
    for (k in seq_along(fit_lines)) {
      fit_name <- str_match(section_14[fit_lines[k]], "^   ([a-z_]+), computed ")[, 2]
      end <- c(fit_lines[-1], length(section_14) + 1)[k]
      lines_of_fit <- section_14[fit_lines[k]:(end - 1)]
      rows_14 <- matched_rows(lines_of_fit,
                              "^ *(largest move|drawn at random) +([0-9]+) +\\S+ +([0-9]+) ")
      saved_check <- readRDS(in_copy(file.path(est_dir, fit_name, "newton_check.rds")))
      saved <- saved_check$checks
      same_14 <- same_14 && nrow(rows_14) == nrow(saved) &&
        all(as.numeric(rows_14[, 3]) == saved$rank) &&
        all(as.numeric(rows_14[, 4]) == saved$iterations)
      # The state of the code that made the check, or "code not recorded" where
      # the check predates the field (rules of 4 December 2026)
      state_14 <- state_14 &&
        endsWith(section_14[fit_lines[k]],
                 paste0(", ", state_words(saved_check$code_state), ":"))
      verdict <- matched_rows(lines_of_fit, paste0(
        "without the elements of L change by at most ([0-9.]+)%, those of the ",
        "standard deviations and correlations of the tastes by at most ([0-9.]+)%"))
      L_line <- matched_rows(lines_of_fit,
                             "^   Apart from the verdict, the elements of L: at most ([0-9.]+)%$")
      verdict_14 <- verdict_14 && nrow(verdict) == 1 && nrow(L_line) == 1 &&
        as.numeric(verdict[1, 2]) == round(100 * saved_check$largest_change_coefficients, 1) &&
        as.numeric(verdict[1, 3]) == round(100 * saved_check$largest_change_tastes, 1) &&
        as.numeric(L_line[1, 2]) == round(100 * saved_check$largest_change_L, 1) &&
        isTRUE(all.equal(saved_check$largest_se_change,
                         max(saved_check$largest_change_coefficients,
                             saved_check$largest_change_tastes)))
      # The five largest of each kind, counted here from the saved ratios
      ratios <- bind_rows(
        tibble(kind = if_else(unname(saved_check$is_L), "element of L", "coefficient"),
               parameter = names(saved_check$se_ratio),
               change_pct = round(100 * (unname(saved_check$se_ratio) - 1), 1)),
        tibble(kind = "taste", parameter = names(saved_check$taste_se_ratio),
               change_pct = round(100 * (unname(saved_check$taste_se_ratio) - 1), 1))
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
      "14, nofw: the rank and the iterations of the five maxima of house and main",
      same_14
    ))
    outcomes <- c(outcomes, check(
      "14, nofw: the state of the code of each check, or that it was not recorded",
      state_14
    ))
    outcomes <- c(outcomes, check(
      "14, nofw: the verdict without L, with the tastes, and L apart, as 06 saved them",
      verdict_14
    ))
    outcomes <- c(outcomes, check(
      "14, nofw: the five largest changes of each kind, counted from the saved ratios",
      largest_14
    ))
  }

  # Section 14, the check of the element of L that few experts carry (15.7
  # (b)): in its arm, the experts of the arm, counted here; the experts left
  # out, their ranks and iterations and the counts of their prices, as 06 saved
  # them; the counts of the prices in the arm, counted here from the sample and
  # the cleaning's medians; the planted move and gain in scientific notation.
  # In the other arm, the line that says where it runs.
  section_14 <- section_text(printed, "14", arm_name)
  if (arm_name == THIN_CHECK$arm) {
    thin <- readRDS(in_copy(file.path(est_dir, THIN_CHECK$fit, "thin_check.rds")))
    head_line <- matched_rows(section_14, paste0(
      "^   ", THIN_CHECK$fit, ", computed .+ effectively carried by \\S+ of ([0-9,]+) ",
      "experts \\(section 12\\)$"))
    # The state of the code, planted in the copy (abc1234, as committed)
    state_line <- matched_rows(section_14, paste0(
      "^   ", THIN_CHECK$fit, ", computed \\S+ in [0-9.]+ minutes, (.+?): chol\\."))
    left_line <- matched_rows(section_14, paste0(
      "^   Left out one at a time: ([0-9,]+) experts, who carry [0-9.]+% of its ",
      "jackknife variance with their steps and [0-9.]+% with their maxima \\(as many ",
      "as carry ([0-9]+)%, at most ([0-9,]+)\\)$"))
    # The fuels by their labels, as the check file names them
    prices_line <- matched_rows(section_14, paste0(
      "^   What the experts left out stated for the prices of ",
      paste(tolower(FUEL_LABELS[thin$fuels]), collapse = " and "),
      " \\(([0-9,]+) experts\\), and the arm \\(([0-9,]+) experts\\):$"))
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
    outcomes <- c(outcomes, check(
      paste0("14, ", arm_name, ": the experts of the arm, counted here, and those left ",
             "out and the most, as 06 saved them"),
      nrow(head_line) == 1 && nrow(left_line) == 1 && nrow(prices_line) == 1 &&
        as.numeric(str_remove_all(head_line[1, 2], ",")) == experts_of_arm[[arm_name]] &&
        nrow(sample_arm) == experts_of_arm[[arm_name]] &&
        as.numeric(left_line[1, 2]) == thin$n_chosen &&
        as.numeric(left_line[1, 3]) == 100 * thin$share &&
        as.numeric(left_line[1, 4]) == thin$max_experts &&
        as.numeric(prices_line[1, 2]) == thin$n_chosen &&
        as.numeric(str_remove_all(prices_line[1, 3], ",")) == experts_of_arm[[arm_name]]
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
             "print in scientific notation; the check of five experts runs in nofw only"),
      length(texts_found(paste(section_14, collapse = "\n"),
                         c(" 1.23e-12 ", " 1.00e-100"))) == 2 &&
        any(section_14 == "   No check of the step for five experts: it runs in arm nofw only")
    ))
    outcomes <- c(outcomes, check(
      paste0("14, ", arm_name, ": the state of the code of the check, as planted (",
             state_words(thin$code_state), ")"),
      nrow(state_line) == 1 && state_line[1, 2] == state_words(thin$code_state) &&
        state_words(thin$code_state) == "code at git abc1234, as committed"
    ))
  } else {
    outcomes <- c(outcomes, check(
      paste0("14, ", arm_name, ": the check of the element of L that few experts carry ",
             "runs in arm ", THIN_CHECK$arm, " only"),
      any(section_14 == paste0("   No check of an element of L that few experts carry: ",
                               "it runs in arm ", THIN_CHECK$arm, " only (15.7)"))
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
  header_19 <- which(startsWith(section_19, "   house_main, screened: "))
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
  coverage_rows <- matched_rows(section_19, paste0(
    "^ *(", paste(unique(explained_saved$coverage$comparison), collapse = "|"),
    ") +(", paste(SHARE_MEASURES, collapse = "|"), ") "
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
      str_detect(interval_line, fixed(paste0("show ", chosen_words, ":"))) &&
      nrow(coverage_of_arm) > 0 && nrow(coverage_rows) == nrow(coverage_of_arm)
  ))
  # The rows of the second criterion, bounded in at least half of the estimates
  # and judged, as 09 saved them; the rows whose BC kept the percentile
  # interval, counted here in the copy: the planted bounded one counts, the
  # planted unbounded one, which prints "[unbounded]", does not
  bounded_line <- section_19[startsWith(section_19,
                                        "   Among the bounded estimates only, over the ")]
  one_sided_line <- section_19[startsWith(section_19, paste0(
    "   Rows of (a) and its two rows in this arm with a bounded interval, where fewer ",
    "than 2.5%"))]
  bounded_counts <- str_match(bounded_line, "over the ([0-9]+) of ([0-9]+) rows bounded")
  one_sided_count <- str_match(one_sided_line, "percentile interval: ([0-9]+)")
  is_one_sided <- explained_saved$explained$arm == arm_name &
    explained_saved$explained$measure %in% SHARE_MEASURES &
    explained_saved$explained$one_sided %in% TRUE
  expected_one_sided <- sum(is_one_sided & is.finite(explained_saved$explained$ci_low))
  unbounded_one_sided <- sum(is_one_sided & !is.finite(explained_saved$explained$ci_low))
  outcomes <- c(outcomes, check(
    paste0("19, ", arm_name, ": the rows of the second criterion as 09 saved them, and ",
           "the bounded one-sided rows counted here (", expected_one_sided,
           "), not the unbounded (", unbounded_one_sided, ")"),
    length(bounded_line) == 1 && length(one_sided_line) == 1 && expected_one_sided >= 1 &&
      unbounded_one_sided >= 1 &&
      as.numeric(bounded_counts[1, 2]) == explained_saved$bounded_rows[["bounded"]] &&
      as.numeric(bounded_counts[1, 3]) == explained_saved$bounded_rows[["judged"]] &&
      as.numeric(one_sided_count[1, 2]) == expected_one_sided
  ))
}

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
# The choice follows its criterion: the mean distances of the coverages from
# 95%, recomputed here from the coverage that 09 saved, are those it saved, and
# the interval it chose is the nearer one; the second criterion, among the
# bounded estimates over the rows bounded in at least half, recomputed the same
# way, which decides nothing
judged_run <- explained_run$coverage %>%
  filter(technology_2 == REFERENCE_OPTION, technology_1 != NONE_OPTION)
distance_here <- c(percentile = mean(abs(judged_run$covered_percentile - 0.95)),
                   bc = mean(abs(judged_run$covered_bc - 0.95)))
bounded_run <- judged_run %>%
  filter(bounded >= 0.5)
bounded_here <- c(percentile = NA_real_, bc = NA_real_)
if (nrow(bounded_run) > 0) {
  bounded_here <- c(percentile = mean(abs(bounded_run$bounded_covered_percentile - 0.95)),
                    bc = mean(abs(bounded_run$bounded_covered_bc - 0.95)))
}
choice_here <- "percentile"
if (distance_here[["bc"]] < distance_here[["percentile"]]) {
  choice_here <- "bc"
}
outcomes <- c(outcomes, check(
  paste0("19: the choice follows its criterion, recomputed from the saved coverage (",
         choice_here, "); the second criterion too (", nrow(bounded_run), " of ",
         nrow(judged_run), " rows)"),
  isTRUE(all.equal(explained_run$coverage_distance, distance_here)) &&
    identical(explained_run$share_interval, choice_here) &&
    isTRUE(all.equal(explained_run$bounded_distance, bounded_here)) &&
    identical(as.numeric(explained_run$bounded_rows),
              as.numeric(c(nrow(judged_run), nrow(bounded_run))))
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

# 3. The control: groups of MIN_N experts print --------------------------------
# The same plants over MIN_N experts are shown, so the searches above find a
# planted value wherever the file prints it
control <- check_file_with_plants(file.path(synthetic_dir, "test_check_results_10"),
                                  MIN_N)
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

if (!all(outcomes)) {
  cat("Planted values found in the first file:",
      paste(c(found_4, found_17), collapse = ", "), "\n")
  stop(sum(!outcomes), " of ", length(outcomes), " checks failed; the files: ",
       run$check_file, ", ", control$check_file)
}
cat("\nAll", length(outcomes), "checks passed\n")
