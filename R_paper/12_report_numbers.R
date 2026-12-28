################################################################################
# 12_report_numbers.R — the numbers and tables of the data in the report on the
#                       empirical strategy (docs/econometrics/), and the report
#                       compiled with them
# Inputs : RESULTS_DIR/pair_choosers.rds (03), house.rds (07), spread.rds
#          (08), explained.rds (09); MODELS_DIR/<arm>/cells.rds,
#          replicates.rds (11), band.rds of main_band, <fit>/results.rds and
#          jackknife.rds of each fit, thin_check.rds of Model 2 in arm fw (the
#          taste that rests on few experts), model.rds of Model 2 (the experts'
#          effective draws that 06 recorded), plain/<fit>/results.rds (the
#          fits on the plain draws the run started from); in
#          REPORT_PLAIN_RUN_DIR (config.R), the run on the plain draws:
#          results/spread.rds and explained.rds, models/<arm>/replicates.rds
#          (its check of the draws) and <fit>/results.rds and jackknife.rds; in
#          REPORT_PILOT_RUN_DIR, the run on the plain draws of 8 December
#          (models without the households advised): results/spread.rds and
#          explained.rds, models/<arm>/replicates_importance.rds (the pilot of
#          importance sampling); CLEAN_DATA_DIR/sample.rds,
#          answers.rds and reference_values.rds; REPORT_DIR/sample_flow.rds
#          (02: the stated prices outside the bounds, the experts without a
#          blank); EXHIBITS_DIR/tables/
#          tab_pair_choosers.tex, tab_explained_fw.tex, tab_explained_nofw.tex
#          and tab_blank_robustness.tex;
#          the report's source in
#          R_paper/docs/econometrics/; library/energy-experts.bib
# Outputs: REPORT_BUILD_DIR (<RUN_DIR>/report/): report_numbers.tex, one
#          \setrn{Name}{value} per number, the report's and a few that only
#          the paper quotes (paper/paper.tex reads this file);
#          exhibits/tab_se_comparison.tex and
#          copies of tab_pair_choosers.tex, tab_explained_fw.tex,
#          tab_explained_nofw.tex and tab_blank_robustness.tex; exhibits.csv,
#          the state of the code that wrote each table; a copy of the report's
#          source and of the bibliography; empirical_strategy.pdf (the full
#          report) and empirical_strategy_short.pdf (the main text), with their
#          logs. In a session on synthetic data only, report_numbers.tex and
#          exhibits/ also in R_paper/docs/econometrics/synthetic/, which the
#          tracked build reads; never on the real data. The outputs of an
#          earlier run go first, so that a stop leaves none that looks current.
# Checks : runs only in the final run with importance sampling, which the
#          report quotes; the aggregates of 03 and 07 to 09 are of the sample of
#          the reference values and of the fits on the drive, each recording
#          the fits it read; the replicates of 11 and of the pilot are of the
#          fits they check, and the pilot of the replicates beside it; a median
#          or a 10th percentile of the experts' effective draws rests on at
#          least MIN_N experts, or the script stops; pdflatex's and BibTeX's
#          exit status, and a summary of the full build's "Report warning"
#          lines. A value that does not fit the sentence of the report that
#          quotes it is listed in the log, and ends the script with an error
#          once the report is compiled.
################################################################################
# Max, 2026-12-08, review of the report, Q2: every number of the data in the
# report is a macro, \rn{Name}, and every table of the data an exhibit, both
# written here, so that no number is typed by hand and the tracked files hold
# no estimate of the survey's data. The script estimates nothing: it reads what
# 03 and 06 to 11 saved. Its numbers are counts, shares of the answers,
# estimates of the models and summaries of the checks; the one median and
# 10th percentile over experts (the effective draws) needs MIN_N experts.
# Run from the project root after the check file, in the final run with
# importance sampling, with the variables of that run set in the same window:
#   $env:EES_FINAL_DRAWS = "15000"; $env:EES_IMPORTANCE = "1"
#   $env:EES_PLAIN_DRAWS = "5000"; Rscript R_paper/12_report_numbers.R

source(file.path("R_paper", "setup.R"))
SCRIPT_NAME <- "12_report_numbers.R"
if (!IMPORTANCE_FINAL) {
  stop("12_report_numbers.R quotes the final run with importance sampling: set ",
       "EES_FINAL_DRAWS and EES_IMPORTANCE = 1 as for that run")
}
# The five fits behind Models 1 and 2, as in 07 and 09
FITS <- c("house", "main", "facts", "house_without_yd", "main_without_yd")
REPORT_SOURCE_DIR <- file.path("R_paper", "docs", "econometrics")
REPORT_FILE <- "empirical_strategy"
# The tables of the data that the report shows (\reportexhibit), by the script
# that writes them
# tab_explained one table per arm since the short notes (Max, 2026-12-09, Q4
# (a) of the plan of the exhibits)
# tab_blank_robustness: question 3 under the other two treatments of a blank
# answer (Max, 2026-12-24)
COPIED_EXHIBITS <- c("tab_pair_choosers", "tab_explained_fw", "tab_explained_nofw",
                     "tab_blank_robustness")
NEW_EXHIBIT <- "tab_se_comparison"
# The measures of 08 and 09 that the tables show with an interval (08: tab_spread,
# tab_pairs, tab_correlations, tab_variance_shares, tab_median_taste of Model 1,
# and the standard deviations and median odds ratios of Model 1 without year x
# demand in tab_year_demand_measures; 09: below, in section 6)
SHOWN_SPREAD_MEASURES <- c("sd", "mor", "var_house", "or_demand_70", "or_demand_200",
                           "pair_sd", "pair_mor", "correlation", "share_house",
                           "share_expert", "share_noise", "icc", "share_median",
                           "share_average", "share_difference", "share_median_reference",
                           "share_average_reference", "share_difference_reference",
                           "mor_over_demand_70", "mor_over_demand_200")
SHARE_MEASURES <- c("share_residual", "noise_part", "share_adjusted")
# The state of the code, taken before this script changes any file: on
# synthetic data it deletes and writes the tracked copies in synthetic/, which
# would otherwise make every run read as "changed"
code_state <- record_code_state()
# Nothing of an earlier run of this script that looks current: where it stops,
# the build holds no numbers, tables or reports, nor, on synthetic data, the
# tracked build. unlink(): deletes files, and says nothing if one is gone.
unlink(file.path(REPORT_BUILD_DIR, c("report_numbers.tex", "exhibits.csv",
                                     paste0(REPORT_FILE, c(".pdf", "_short.pdf")))))
unlink(file.path(REPORT_BUILD_DIR, "exhibits"), recursive = TRUE)
if (USE_SYNTHETIC_DATA) {
  unlink(file.path(REPORT_SOURCE_DIR, "synthetic", "report_numbers.tex"))
  unlink(file.path(REPORT_SOURCE_DIR, "synthetic", "exhibits"), recursive = TRUE)
}

# 1. What the script needs -----------------------------------------------------

#' A small positive number as the report writes it, to two significant digits:
#' "$3.1 \times 10^{-7}$"
#'
#' @param x a number above 0
#' @return LaTeX text
times_ten_text <- function(x) {
  # formatC(format = "e", digits = 1): "3.1e-07"; strsplit(): its two parts
  parts <- strsplit(formatC(x, format = "e", digits = 1), "e")[[1]]
  paste0("$", parts[1], " \\times 10^{", as.integer(parts[2]), "}$")
}

#' A p-value inside the report's $...$: "0.041", or "< 0.001"
#'
#' @param p numeric vector
#' @return text
p_in_math <- function(p) {
  if_else(p < 0.001, "< 0.001", formatC(p, format = "f", digits = 3))
}

#' An option as the report's text names it: lower case, "the" before a heating
#'
#' @param option the model's name of the option, e.g. "Pelletheizung"
#' @return plain text, e.g. "the pellet heating", "district heating"
option_in_text <- function(option) {
  label <- str_to_lower(OUTCOME_LABELS[[option]])
  if (option %in% c("Fernwärme", "Keine Empfehlung")) {
    return(label)
  }
  paste("the", label)
}

# The comparisons of share (a) as the text names them, the fit facts by the
# words of the tables (Max, 2026-12-10)
comparison_words <- c(house_main = "Model~2 against Model~1",
                      house_facts = "all but prices and expectations against Model~1",
                      without_yd = "Model~2 against Model~1, both without year $\\times$ demand")

#' A number that the check of the draws judges, as the text names it
#'
#' @param row one row of draws_check()$rows: arm, fit, measure, technology_1,
#'            technology_2
#' @return LaTeX text, e.g. "share (a) of no recommendation in the no-DH group,
#'   Model~2 against Model~1"
number_in_text <- function(row) {
  fit_words <- c(house = "Model~1", house_without_yd = "Model~1 without year $\\times$ demand")
  if (row$measure == "share (a)") {
    if (!row$fit %in% names(comparison_words)) {
      stop("No words for the comparison ", row$fit)
    }
    # The group in the paper's words (Max, 2026-12-20: "The report should
    # follow the paper"). Until 2026-12-20: "share (a) of no recommendation in
    # arm nofw, Model~2 against Model~1"
    return(paste0("share (a) of ", latex_text(option_in_text(row$technology_1)), " in the ",
                  ARM_TEXT[[row$arm]], ", ", comparison_words[[row$fit]]))
  }
  if (!row$fit %in% names(fit_words) || !row$measure %in% c("sd", "correlation")) {
    stop("No words for the measure ", row$measure, " of the fit ", row$fit)
  }
  if (row$measure == "sd") {
    what <- paste0("the standard deviation of the taste for ",
                   latex_text(option_in_text(row$technology_1)))
  } else {
    what <- paste0("the correlation of the tastes for ",
                   latex_text(option_in_text(row$technology_1)), " and ",
                   latex_text(option_in_text(row$technology_2)))
  }
  # Until 2026-12-20: "the standard deviation of the taste for ... in arm fw,
  # Model~1"
  paste0(what, " in the ", ARM_TEXT[[row$arm]], ", ", fit_words[[row$fit]])
}

#' Where one estimate lies among n, in words: "the lowest", "the third
#' highest", "the middle one"
#'
#' @param rank its rank from the lowest, 1 to n
#' @param n    the number of estimates
#' @return text
position_text <- function(rank, n) {
  ordinals <- c("", "second ", "third ", "fourth ", "fifth ", "sixth ", "seventh ", "eighth ",
                "ninth ")
  if (2 * rank - 1 == n) {
    return("the middle one")
  }
  if (rank <= n / 2) {
    return(paste0("the ", ordinals[rank], "lowest"))
  }
  paste0("the ", ordinals[n - rank + 1], "highest")
}

#' The check of the draws of a run, with the verdict of section 22 of
#' check_results.R (decisions of 3 December, 27.5.2), or of section 22b for
#' the pilot: per number that the check judges (the standard deviations and
#' correlations of the tastes in Models 1 and 1 without year x demand, and
#' share (a) of each comparison against the heat pump), the standard deviation
#' of its estimates (the reported one and the replicates', or the pilot's
#' sets) over its jackknife standard error (draw_sd of 08 and 09). A number is
#' below the bar where that ratio is below REPLICATE_BAR; the run is stable
#' where every number of both arms is and every maximum converged. The
#' replicates must be of the fits on the drive, which 08 and 09 read, as the
#' check file asks too; the check file's other checks of the replicates (their
#' values at the reported maximum) are not repeated here.
#'
#' @param run_dir the folder of the run
#' @param kind    "final" (the final run with importance sampling, whose
#'                replicates repeat its procedure), "plain" (a run on the plain
#'                draws) or "pilot" (the pilot of importance sampling, on the
#'                fits of a run on the plain draws)
#' @return list: rows (one per number judged: arm, fit, measure, technology_1,
#'   technology_2, estimates, expected, ratio, below), n_replicates, n_draws,
#'   complete (every maximum converged), stable, effective (the experts'
#'   effective draws of each fit at its reported maximum, as 11 saved them),
#'   values (every estimate of every number, replicate 0 the reported one, as
#'   11 saved them, with the arm), n_draws_plain (the plain draws of a final
#'   run, NA otherwise), commit (the commit of the code that wrote the
#'   replicates, NA where the arms differ or none is recorded) and as_committed
#'   (whether the code was as committed then, in both arms)
draws_check <- function(run_dir, kind) {
  file_name <- if (kind == "pilot") "replicates_importance.rds" else "replicates.rds"
  aggregates_run <- list()
  for (aggregate_name in c("spread", "explained")) {
    aggregate_file <- file.path(run_dir, "results", paste0(aggregate_name, ".rds"))
    if (!file.exists(aggregate_file)) {
      stop("No ", aggregate_name, ".rds of the run in ", run_dir)
    }
    aggregates_run[[aggregate_name]] <- readRDS(aggregate_file)
  }
  # The numbers the check judges, with their jackknife standard errors
  judged <- bind_rows(
    aggregates_run$spread$measures %>%
      filter(measure %in% c("sd", "correlation")) %>%
      transmute(arm, fit = model, measure, technology_1, technology_2, se = draw_sd),
    aggregates_run$explained$explained %>%
      filter(measure == "share_residual", technology_2 == REFERENCE_OPTION) %>%
      transmute(arm, fit = comparison, measure = "share (a)", technology_1, technology_2,
                se = draw_sd)
  )
  keys <- c("arm", "fit", "measure", "technology_1", "technology_2")
  rows <- tibble()
  effective <- tibble(arm = character(), fit = character(), replicate = numeric(),
                      median = numeric(), p10 = numeric(), experts = numeric())
  values <- tibble()
  n_replicates <- c()
  n_draws <- c()
  n_draws_plain <- c()
  commits <- c()
  as_committed <- c()
  for (arm_code in ARMS) {
    replicates_file <- file.path(run_dir, "models", arm_code, file_name)
    if (!file.exists(replicates_file)) {
      stop("No ", file_name, " in arm ", arm_code, " of ", run_dir, ": run ",
           "11_replicate_draws.R there first")
    }
    replicates <- readRDS(replicates_file)
    # Of the procedure of the run: the final run's replicates repeat its
    # procedure with importance sampling, a run on the plain draws has none,
    # and the pilot is of the current version (as sections 22 and 22b)
    of_kind <- switch(kind,
                      final = isTRUE(replicates$final_importance),
                      plain = !isTRUE(replicates$final_importance),
                      pilot = identical(replicates$pilot_version, PILOT_VERSION))
    if (!of_kind) {
      stop(replicates_file, " is not of the procedure of a ", kind, " run: run 11 there again")
    }
    # The pilot started from the replicates on the plain draws whose verdict the
    # report quotes beside it (section 22b)
    if (kind == "pilot") {
      plain_replicates <- readRDS(file.path(run_dir, "models", arm_code, "replicates.rds"))
      if (!identical(replicates$plain_fingerprint, plain_replicates$fingerprint)) {
        stop(replicates_file, " did not start from the replicates on the plain draws beside ",
             "it: run the pilot again")
      }
    }
    # Of the fits on the drive, which 08 and 09 read
    loaded <- list()
    for (fit_name in replicates$fits) {
      fit_dir <- file.path(run_dir, "models", arm_code, fit_name)
      loaded[[fit_name]] <- list(results = readRDS(file.path(fit_dir, "results.rds")),
                                 jackknife = readRDS(file.path(fit_dir, "jackknife.rds")))
      if (!identical(replicates$fingerprints[[fit_name]], loaded[[fit_name]]$results$fingerprint)) {
        stop(replicates_file, " is not of the fit ", fit_name, " on the drive: run 11 again")
      }
    }
    # Each fit that 08 and 09 record must be one of these fits; a file that
    # records no fit of the arm cannot be checked, and stops (it fails closed,
    # as section 22 of the check file)
    for (aggregate_name in names(aggregates_run)) {
      recorded <- aggregates_run[[aggregate_name]]$fingerprints[[arm_code]]
      if (length(recorded) == 0) {
        stop(aggregate_name, ".rds of ", run_dir, " records no fit of arm ", arm_code)
      }
      for (fit_name in names(recorded)) {
        if (!fit_name %in% replicates$fits ||
            !identical(recorded[[fit_name]], copy_fingerprint(loaded[[fit_name]]$results,
                                                              loaded[[fit_name]]$jackknife))) {
          stop(aggregate_name, ".rds of ", run_dir, " is not of the fit ", fit_name,
               " of arm ", arm_code, " that ", file_name, " checks")
        }
      }
    }
    per_number <- replicates$measures %>%
      mutate(arm = arm_code) %>%
      group_by(arm, fit, measure, technology_1, technology_2) %>%
      summarise(estimates = sum(!is.na(value)), sd_estimates = sd(value, na.rm = TRUE),
                .groups = "drop")
    judged_arm <- judged %>%
      filter(arm == arm_code)
    rows_arm <- judged_arm %>%
      inner_join(per_number, by = keys, relationship = "one-to-one")
    if (nrow(rows_arm) != nrow(judged_arm)) {
      stop(replicates_file, " has not every number of 08 and 09 that the check judges")
    }
    rows <- bind_rows(rows, rows_arm %>%
                        mutate(expected = replicates$n_replicates + 1,
                               ratio = sd_estimates / se,
                               below = ratio < REPLICATE_BAR))
    # A file of 11 written before it recorded the effective draws has none
    if (!is.null(replicates$effective) && nrow(replicates$effective) > 0) {
      effective <- bind_rows(effective, replicates$effective %>%
                               filter(replicate == -1) %>%
                               mutate(arm = arm_code))
    }
    values <- bind_rows(values, replicates$measures %>%
                          mutate(arm = arm_code))
    n_replicates[arm_code] <- replicates$n_replicates
    n_draws[arm_code] <- replicates$n_draws
    # The plain draws are recorded only by a final run's replicates
    n_draws_plain[arm_code] <- NA_real_
    if (!is.null(replicates$n_draws_plain)) {
      n_draws_plain[arm_code] <- replicates$n_draws_plain
    }
    # The state of the code that wrote the replicates (record_code_state())
    commits[arm_code] <- NA_character_
    as_committed[arm_code] <- FALSE
    if (!is.null(replicates$code_state)) {
      commits[arm_code] <- replicates$code_state$git_commit
      as_committed[arm_code] <- isTRUE(replicates$code_state$git_clean)
    }
  }
  if (length(unique(n_replicates)) != 1 || length(unique(n_draws)) != 1) {
    stop("The arms of ", run_dir, " differ in their replicates or draws (", file_name, ")")
  }
  commit <- NA_character_
  if (length(unique(commits)) == 1) {
    commit <- unname(commits[1])
  }
  complete <- all(rows$estimates == rows$expected)
  list(rows = rows, n_replicates = unname(n_replicates[1]), n_draws = unname(n_draws[1]),
       complete = complete, stable = complete && all(rows$below), effective = effective,
       values = values, n_draws_plain = unname(n_draws_plain[1]), commit = commit,
       as_committed = all(as_committed))
}

#' Compiles the report: pdflatex, BibTeX, and pdflatex twice, in the folder of
#' the build, with relative paths, so that the path may have spaces in it. As
#' compile_deck() of 10_build_deck.R: setwd() is the one way to run it there,
#' and on.exit() sets the old folder back however the function ends, also after
#' an error (style.md has no setwd(); the exception of 10 in the project
#' profile, carried over to 12 by Max on 2026-12-09, decisions 34.3 (d)).
#'
#' @param build_dir         the folder of the build
#' @param job_name          the name of the PDF without its extension
#' @param definitions       TeX before \input{empirical_strategy}, e.g.
#'                          "\\def\\realbuild{}"
#' @param with_bibliography whether to run BibTeX (the .bib is in the folder)
#' @return "compiled", or what went wrong
compile_report <- function(build_dir, job_name, definitions, with_bibliography) {
  old_directory <- setwd(build_dir)
  on.exit(setwd(old_directory))
  # Nothing of an earlier build of this job: no old PDF that looks current
  # after a failure. unlink(): deletes files, and says nothing if one is gone.
  unlink(paste0(job_name, c(".pdf", ".log", ".aux", ".bbl", ".blg", ".toc", ".out")))
  if (file.exists(paste0(job_name, ".pdf"))) {
    return("the old report could not be deleted: close it in the PDF viewer")
  }
  # Sys.which(): the path of a program, empty if it is not on the PATH
  if (Sys.which("pdflatex") == "" || (with_bibliography && Sys.which("bibtex") == "")) {
    return("pdflatex or bibtex is missing")
  }
  # The TeX input in double quotes, as one argument of the command line
  tex_input <- paste0("\"", definitions, "\\input{", REPORT_FILE, "}\"")
  programs <- c("pdflatex", "pdflatex", "pdflatex")
  if (with_bibliography) {
    programs <- c("pdflatex", "bibtex", "pdflatex", "pdflatex")
  }
  for (program in programs) {
    arguments <- c("-interaction=nonstopmode", paste0("-jobname=", job_name), tex_input)
    if (program == "bibtex") {
      arguments <- job_name
    }
    # stdout and stderr = TRUE: the program's messages come back to R.
    # suppressWarnings(): R warns when a program ends with an error, which
    # the status says. attr(): the exit status, which R attaches only if it is
    # not 0.
    console <- suppressWarnings(system2(program, arguments, stdout = TRUE, stderr = TRUE))
    status <- attr(console, "status")
    if (is.null(status)) {
      status <- 0
    }
    # BibTeX ends with 1 after a warning (an entry without a field), with 2
    # after an error
    if ((program == "pdflatex" && status != 0) || (program == "bibtex" && status > 1)) {
      return(paste0(program, " failed (status ", status, "); see ", job_name,
                    if (program == "bibtex") ".blg" else ".log", ". Its last messages:\n",
                    paste(tail(console, 10), collapse = "\n")))
    }
  }
  if (!file.exists(paste0(job_name, ".pdf"))) {
    return(paste0("no ", job_name, ".pdf"))
  }
  "compiled"
}

# 2. The data and the aggregates ------------------------------------------------
sample <- readRDS(file.path(CLEAN_DATA_DIR, "sample.rds"))
answers <- readRDS(file.path(CLEAN_DATA_DIR, "answers.rds"))
reference_values <- readRDS(file.path(CLEAN_DATA_DIR, "reference_values.rds"))
check_unique(answers, c("resp_uid", "vig_num"))
aggregates <- list()
for (aggregate_name in c("pair_choosers", "house", "spread", "explained")) {
  aggregate_file <- file.path(RESULTS_DIR, paste0(aggregate_name, ".rds"))
  if (!file.exists(aggregate_file)) {
    stop("No ", aggregate_file, ": run the script that writes it first (03 or 07 to 09)")
  }
  aggregates[[aggregate_name]] <- readRDS(aggregate_file)
  if (!identical(aggregates[[aggregate_name]]$sample_hash, reference_values$sample_hash)) {
    stop(aggregate_name, ".rds is not of the sample of the reference values: run its ",
         "script again")
  }
}
house <- aggregates$house
spread <- aggregates$spread
explained <- aggregates$explained
# The five fits of each arm, and the cells behind their coefficients. 07 to 09
# record the copy of each fit they read (copy_fingerprint()), which must be
# that of the fit on the drive.
fits <- list()
cells <- list()
mixers <- list()
for (arm_code in ARMS) {
  cells[[arm_code]] <- readRDS(file.path(MODELS_DIR, arm_code, "cells.rds"))
  mixers[[arm_code]] <- option_mixers(answers %>%
                                        filter(arm == arm_code))
  for (fit_name in FITS) {
    fit_dir <- file.path(MODELS_DIR, arm_code, fit_name)
    fit <- list(results = readRDS(file.path(fit_dir, "results.rds")),
                jackknife = readRDS(file.path(fit_dir, "jackknife.rds")))
    if (!identical(fit$results$sample_hash, reference_values$sample_hash[[arm_code]])) {
      stop("The fit ", fit_name, " of arm ", arm_code, " is not of the sample")
    }
    fits[[arm_code]][[fit_name]] <- fit
  }
  # Each aggregate records every fit it read (08 Models 1, with and without
  # year x demand; 07 and 09 all five), which must be the fit on the drive. A
  # fit it should record and does not cannot be checked, and stops (it fails
  # closed, as section 22 of the check file).
  for (aggregate_name in c("house", "spread", "explained")) {
    recorded <- aggregates[[aggregate_name]]$fingerprints[[arm_code]]
    fits_read <- FITS
    if (aggregate_name == "spread") {
      fits_read <- c("house", "house_without_yd")
    }
    if (!all(fits_read %in% names(recorded)) || !all(names(recorded) %in% FITS)) {
      stop(aggregate_name, ".rds of arm ", arm_code, " records the fits ",
           paste(names(recorded), collapse = ", "), ", not those it reads: run its script again")
    }
    for (fit_name in names(recorded)) {
      fit <- fits[[arm_code]][[fit_name]]
      if (!identical(recorded[[fit_name]], copy_fingerprint(fit$results, fit$jackknife))) {
        stop(aggregate_name, ".rds is not of the fit ", fit_name, " of arm ", arm_code,
             " on the drive: run its script again")
      }
    }
  }
}
numbers <- character(0)
# What does not fit the sentence of the report that quotes it, for the log
text_problems <- character(0)

# 3. The sample and the answers (03) ---------------------------------------------
pair_choosers <- aggregates$pair_choosers
for (arm_code in ARMS) {
  arm_suffix <- str_to_title(arm_code)
  counts_arm <- pair_choosers$arms %>%
    filter(arm == arm_code)
  if (counts_arm$experts != fits[[arm_code]]$house$results$fit$n_experts ||
      counts_arm$answers != fits[[arm_code]]$house$results$fit$n_choices) {
    stop("The counts of 03 in arm ", arm_code, " are not those of the models")
  }
  numbers[paste0("NExperts", arm_suffix)] <- fmt_int(counts_arm$experts)
  numbers[paste0("NAnswers", arm_suffix)] <- fmt_int(counts_arm$answers)
  # Without the per cent sign, which the text adds
  numbers[paste0("ShareHeatPump", arm_suffix)] <-
    fmt_num(100 * counts_arm$heat_pump_answers / counts_arm$answers, 1)
  # The pair that the fewest experts named both; where several are as few,
  # the first in the order of the labels, and the others in the log
  pairs_arm <- pair_choosers$pairs %>%
    filter(arm == arm_code)
  fewest <- pairs_arm %>%
    filter(both == min(pairs_arm$both))
  numbers[paste0("PairFewestLabel", arm_suffix)] <-
    latex_text(paste(option_in_text(fewest$option_1[1]), "and",
                     option_in_text(fewest$option_2[1])))
  numbers[paste0("PairFewestBoth", arm_suffix)] <- fmt_int(fewest$both[1])
  if (nrow(fewest) > 1) {
    text_problems <- c(text_problems, paste0(
      "PairFewestLabel", arm_suffix, ": ", nrow(fewest), " pairs are named both by as few ",
      "experts; the text names the first"
    ))
  }
}

# 4. The estimation: draws, effective draws, convergence (06, 07) -----------------
# The draws per expert of the run's fits, and of the fits on the plain draws
# it started from (models/<arm>/plain/), which must be those of the run on the
# plain draws that the report quotes
draws_final <- c()
draws_plain <- c()
not_quoted_run <- c()
for (arm_code in ARMS) {
  for (fit_name in FITS) {
    draws_final <- c(draws_final, fits[[arm_code]][[fit_name]]$results$fit$n_draws_per_expert)
    plain_results <- readRDS(file.path(MODELS_DIR, arm_code, START_FITS_FOLDER, fit_name,
                                       "results.rds"))
    draws_plain <- c(draws_plain, plain_results$fit$n_draws_per_expert)
    quoted_file <- file.path(REPORT_PLAIN_RUN_DIR, "models", arm_code, fit_name, "results.rds")
    if (!file.exists(quoted_file) ||
        !identical(readRDS(quoted_file)$fingerprint, plain_results$fingerprint)) {
      not_quoted_run <- c(not_quoted_run, paste(arm_code, fit_name))
    }
  }
}
if (length(unique(draws_final)) != 1 || length(unique(draws_plain)) != 1) {
  stop("The fits differ in their draws per expert")
}
numbers["NDrawsFinal"] <- fmt_int(draws_final[1])
numbers["NDrawsPlain"] <- fmt_int(draws_plain[1])
if (length(not_quoted_run) > 0) {
  text_problems <- c(text_problems, paste0(
    "The run on the plain draws that the report quotes (", REPORT_PLAIN_RUN_DIR, ") is not ",
    "the one this run started from, for: ", paste(not_quoted_run, collapse = ", ")
  ))
}
# The largest scaled gradient of the five fits of both arms, as tab_fit shows
# them (07)
if (nrow(house$fit_table) != length(FITS) * length(ARMS)) {
  stop("house.rds has not the fit of every fit of both arms")
}
numbers["ScaledGradientMax"] <- times_ten_text(max(house$fit_table$scaled_gradient))

# Each expert's effective draws at Model 2's estimate: in the run, as 06
# recorded them with the proposals (model.rds, as section 7 of the check file
# reads them); in the run on the plain draws, as 11 or its pilot recorded them
# at the reported maximum. A median or a 10th percentile over the experts
# needs MIN_N of them (project profile, "Confidential data").
for (arm_code in ARMS) {
  importance <- readRDS(file.path(MODELS_DIR, arm_code, "main", "model.rds"))$fit_info$importance
  if (is.null(importance)) {
    stop("Model 2 of arm ", arm_code, " has no proposals of importance sampling: run 06 again")
  }
  if (fits[[arm_code]]$main$results$fit$n_experts < MIN_N) {
    stop("A median of the effective draws would rest on fewer than ", MIN_N, " experts")
  }
  arm_suffix <- str_to_title(arm_code)
  numbers[paste0("EffDrawsMedian", arm_suffix)] <- fmt_int(importance$effective[["median"]])
  if (arm_code == "fw") {
    numbers["EffDrawsTenthFw"] <- fmt_int(importance$effective[["p10"]])
  }
}

# 5. The check of the draws (11, check file sections 22 and 22b) -----------------
check_final <- draws_check(RUN_DIR, "final")
check_plain <- draws_check(REPORT_PLAIN_RUN_DIR, "plain")
check_pilot <- draws_check(REPORT_PILOT_RUN_DIR, "pilot")
if (nrow(check_plain$rows) != nrow(check_final$rows) ||
    nrow(check_pilot$rows) != nrow(check_final$rows)) {
  text_problems <- c(text_problems, paste0(
    "ReplicateRows: the text gives one number of rows for the run (",
    nrow(check_final$rows), "), the run on the plain draws (", nrow(check_plain$rows),
    ") and the pilot (", nrow(check_pilot$rows), ")"
  ))
}
numbers["ReplicateRows"] <- fmt_int(nrow(check_final$rows))
numbers["NReplicates"] <- fmt_int(check_final$n_replicates)
numbers["ReplicateVerdict"] <- if_else(check_final$stable, "stable", "not stable")
numbers["ReplicateWorst"] <- fmt_num(max(check_final$rows$ratio), 2)
numbers["ReplicateBelow"] <- fmt_int(sum(check_final$rows$below))
numbers["ReplicateBelowPlain"] <- fmt_int(sum(check_plain$rows$below))
numbers["ReplicateWorstPlain"] <- fmt_num(max(check_plain$rows$ratio), 2)
numbers["PilotAbove"] <- fmt_int(sum(!check_pilot$rows$below))
numbers["PilotWorst"] <- fmt_num(max(check_pilot$rows$ratio), 2)
# The plain draws the rule of the check asks for (decisions 27.5.2): the draws
# times (the largest ratio / the bar)^2, to two significant digits, as
# section 22 of the check file gives them. signif(): to that many digits.
plain_needed <- check_plain$n_draws * (max(check_plain$rows$ratio) / REPLICATE_BAR)^2
numbers["PlainDrawsNeeded"] <- fmt_int(signif(plain_needed, 2))
if (!check_final$complete) {
  text_problems <- c(text_problems, paste(
    "ReplicateVerdict: a replicate of the run did not converge, so the check gives no",
    "verdict, which the text cannot say"
  ))
}
if (check_plain$stable || check_pilot$stable) {
  text_problems <- c(text_problems, paste(
    "The text says that the run on the plain draws and the pilot were not stable, and",
    "one of them is"
  ))
}
# The numbers above the bar; the reported values stay, and the text says where
# each lies among the estimates of the check (Max, 2026-12-14, 37.7 (a))
above <- check_final$rows %>%
  filter(!below)
# The draws the rule of the check asks for: the run's draws times (the largest
# ratio / the bar)^2, to two significant digits
draws_needed <- check_final$n_draws * (max(check_final$rows$ratio) / REPLICATE_BAR)^2
numbers["ReplicateDrawsNeeded"] <- fmt_int(signif(draws_needed, 2))
# What follows from the check, for which the report has one text per case
# (\rncase in section 4 of the report): 1, the run is stable; 2, it is not, and
# the rule asks for at most 20,000 draws, so the run is repeated on them (Max,
# 2026-12-08, decisions 29.4, and 2026-12-17); 3, it asks for more, so Max
# decides on the run (decisions 29.4 (b)), and no decision on it is listed
# below; 4, the same, and Max kept the run as the paper's.
DRAWS_LIMIT <- 20000
replicate_case <- 1
if (!check_final$stable && draws_needed <= DRAWS_LIMIT) {
  replicate_case <- 2
}
if (!check_final$stable && draws_needed > DRAWS_LIMIT) {
  replicate_case <- 3
}
# Max's decisions to keep a run of the third case as the paper's, each for one
# run: its draws with importance sampling, its plain draws, and the commit of
# the code that wrote its replicates in both arms, as committed. A decision
# never carries over to another run (Max, 2026-12-17: the decision of 10
# December did not carry over). 11 loads its replicates where their
# fingerprint is unchanged, keeping the commit they were written at, and
# writes new ones, at the commit of the day, where any input changed; the key
# assumes that nobody estimates the run again at the old commit with other
# inputs.
# Max, 2026-12-20, on Claude's recommendation: the run on 15,000 draws,
# importance_15000_from_5000, is the paper's ("keep the 15,000 run"), as the
# numbers above the bar had spread more across the sets of draws than in the
# run on 12,000 draws, so more draws gave no sign of bringing them below it
# (README, "Changes to the protocol").
# Max, 2026-12-28, on Claude's recommendation: the run on 15,000 draws after
# the changes of 24 December, paper_261224/importance_15000_from_5000, is the
# paper's ("keep the 15,000 run"), as the numbers above the bar were the nine
# of 20 December, Model 1's six of them the same numbers, and the rule asked
# for far more draws than the limit of 20,000, which would need more memory
# for one R session of 11 in arm fw than Max's computer has free (README,
# "Changes to the protocol").
KEPT_RUNS <- tribble(
  ~n_draws, ~n_draws_plain, ~replicates_commit, ~decided,
  15000,    5000,           "8160e25",          "20 December 2026",
  15000,    5000,           "ccced9d",          "28 December 2026"
)
kept_run <- KEPT_RUNS %>%
  filter(n_draws == check_final$n_draws, n_draws_plain == check_final$n_draws_plain,
         replicates_commit == check_final$commit)
numbers["ReplicateKeptDate"] <- "--"
if (replicate_case == 3 && nrow(kept_run) == 1 && check_final$as_committed) {
  replicate_case <- 4
  numbers["ReplicateKeptDate"] <- kept_run$decided
}
numbers["ReplicateCase"] <- as.character(replicate_case)
# The text of the third case says that a decision is needed; on the real data
# that ends the script with an error, which names what the key found. The
# synthetic run takes few draws, so there the third case is only said.
if (replicate_case == 3 && !USE_SYNTHETIC_DATA) {
  text_problems <- c(text_problems, paste0(
    "ReplicateDrawsNeeded: the rule asks for ", fmt_int(signif(draws_needed, 2)),
    " draws, above the limit of 20,000, and KEPT_RUNS has no decision of Max on this run, ",
    "which has ", fmt_int(check_final$n_draws), " draws, ",
    fmt_int(check_final$n_draws_plain), " plain draws, and replicates written at commit ",
    check_final$commit, " (NA where the arms differ or none is recorded), ",
    if_else(check_final$as_committed, "as committed", "not as committed in both arms"),
    ": the text needs one"
  ))
}
# A ratio r says that the error of the draws has about r^2 times the variance
# that the jackknife measures: the largest such share among the numbers above
# the bar
numbers["ReplicateAboveVariance"] <- "--"
if (nrow(above) > 0) {
  numbers["ReplicateAboveVariance"] <- fmt_pct(max(above$ratio)^2)
}
# Each number above the bar, and share (a) of the same option and arm in the
# other comparisons: its ratio, and where the reported estimate (replicate 0)
# lies among its estimates, with its distance from their median in its
# jackknife standard errors (decisions 37.6 and 37.7 (a))
above_shares <- above %>%
  filter(measure == "share (a)") %>%
  distinct(arm, technology_1)
# semi_join(): the rows of the first table that have a match in the second
described <- bind_rows(above,
                       check_final$rows %>%
                         filter(measure == "share (a)", below) %>%
                         semi_join(above_shares, by = c("arm", "technology_1")))
# In the order of the arms, the options as the tables order them
# (OUTCOME_LABELS) and the fits, so that the comparisons of one option stand
# together; test_report_numbers.R orders its rows the same way
fit_order <- c("house", "house_without_yd", "house_main", "without_yd", "house_facts")
described <- described %>%
  arrange(match(arm, ARMS), match(technology_1, names(OUTCOME_LABELS)),
          match(technology_2, names(OUTCOME_LABELS)), match(fit, fit_order))
position_texts <- character(0)
for (k in seq_len(nrow(described))) {
  row <- described[k, ]
  estimates <- check_final$values %>%
    filter(arm == row$arm, fit == row$fit, measure == row$measure,
           technology_1 == row$technology_1, technology_2 == row$technology_2,
           !is.na(value))
  reported <- estimates$value[estimates$replicate == 0]
  if (length(reported) != 1 || nrow(estimates) != row$expected) {
    stop("The check of the draws has not every estimate of ", number_in_text(row))
  }
  rank <- sum(estimates$value < reported) + 1
  distance <- (reported - median(estimates$value)) / row$se
  # The median of all the estimates, the reported one included
  distance_text <- paste(fmt_num(abs(distance), 2), "standard errors",
                         if_else(distance < 0, "below", "above"), "the median of all",
                         fmt_int(nrow(estimates)))
  if (fmt_num(abs(distance), 2) == "0.00") {
    distance_text <- paste("at the median of all", fmt_int(nrow(estimates)))
  }
  position_texts <- c(position_texts, paste0(
    number_in_text(row), ": ratio ", fmt_num(row$ratio, 2), ", the reported estimate ",
    position_text(rank, nrow(estimates)), ", ", distance_text
  ))
}
numbers["ReplicatePositions"] <- if_else(length(position_texts) == 0, "none",
                                         paste(position_texts, collapse = "; "))
numbers["ReplicateEstimates"] <- fmt_int(check_final$n_replicates + 1)
# The text: "known only to within about a quarter of itself", 1 / sqrt(2 x
# replicates)
if (abs(1 / sqrt(2 * check_final$n_replicates) - 0.25) > 0.03) {
  text_problems <- c(text_problems, paste0(
    "NReplicates: with ", check_final$n_replicates, " replicates a ratio is known to within ",
    "about ", round(100 / sqrt(2 * check_final$n_replicates)), "% of itself, not a quarter"
  ))
}
# The text gives the 5,000 draws of the run on the plain draws and of the
# pilot on the real data; the synthetic runs take few draws, so there it is
# only said
plain_draws_text <- paste0(
  "The text says the run on the plain draws and the pilot took 5,000 draws; they took ",
  fmt_int(check_plain$n_draws), " and ", fmt_int(check_pilot$n_draws)
)
if ((check_plain$n_draws != 5000 || check_pilot$n_draws != 5000) && !USE_SYNTHETIC_DATA) {
  text_problems <- c(text_problems, plain_draws_text)
}
# Model 2 of arm fw in the run on the plain draws: each expert's effective
# draws at the reported maximum, as 11 recorded them, or else its pilot, whose
# replicate -1 is the same: the reported maximum on the run's own plain draws,
# without proposals (section 22b of the check file calls it "plain")
plain_effective <- check_plain$effective %>%
  filter(arm == "fw", fit == "main")
if (nrow(plain_effective) != 1) {
  plain_effective <- check_pilot$effective %>%
    filter(arm == "fw", fit == "main")
}
if (nrow(plain_effective) != 1) {
  stop("Neither the check of the draws of ", REPORT_PLAIN_RUN_DIR, " nor the pilot of ",
       REPORT_PILOT_RUN_DIR, " recorded ",
       "the effective draws of Model 2 in arm fw")
}
if (plain_effective$experts < MIN_N) {
  stop("A median of the effective draws would rest on fewer than ", MIN_N, " experts")
}
numbers["EffDrawsPlainMedianFw"] <- fmt_int(plain_effective$median)
numbers["EffDrawsPlainTenthFw"] <- fmt_int(plain_effective$p10)

# 6. Standard errors and intervals (06, 08, 09) -----------------------------------
# (a) The jackknife's standard error against the sandwich's, by fit and kind of
# coefficient: tab_se_comparison
kind_labels <- c(attributes = "Attributes",
                 characteristics = "Characteristics",
                 constants = "Constants",
                 cholesky = "Elements of L")
comparison <- tibble()
for (arm_code in ARMS) {
  characteristic_columns <- c(unlist(CHARACTERISTIC_TERMS), unlist(generic_terms(arm_code)))
  for (fit_name in FITS) {
    results <- fits[[arm_code]][[fit_name]]$results
    se <- fits[[arm_code]][[fit_name]]$jackknife$se
    parts <- coefficient_parts(results)
    # match(): the row of each coefficient among the terms
    column <- parts$terms$column[match(se$parameter, parts$terms$parameter)]
    kind <- rep(NA_character_, nrow(se))
    kind[column %in% c(ATTRIBUTE_TERMS, YEAR_X_DEMAND)] <- "attributes"
    kind[column %in% characteristic_columns] <- "characteristics"
    kind[column %in% "(Intercept)"] <- "constants"
    kind[se$parameter %in% parts$cholesky$parameter] <- "cholesky"
    if (anyNA(kind)) {
      stop("Coefficients of no kind in ", fit_name, " of arm ", arm_code, ": ",
           paste(se$parameter[is.na(kind)], collapse = ", "))
    }
    support <- coefficient_cells(results, cells[[arm_code]], mixers[[arm_code]])
    fewest <- support$fewest[match(se$parameter, support$parameter)]
    if (anyNA(fewest)) {
      stop("No count of the experts behind every coefficient of ", fit_name)
    }
    comparison <- bind_rows(comparison, tibble(
      arm = arm_code, fit = fit_name, parameter = se$parameter, kind = kind,
      ratio = se$se_jackknife / se$se_sandwich, few = fewest < MIN_N,
      alone = support$alone[match(se$parameter, support$parameter)],
      effective_experts = se$effective_experts
    ))
  }
}
by_kind <- comparison %>%
  group_by(fit, kind, arm) %>%
  summarise(coefficients = n(), median_ratio = median(ratio), largest_ratio = max(ratio),
            few = sum(few), fewest_effective = min(effective_experts), .groups = "drop")
se_cells <- tibble()
se_panels <- c()
for (fit_name in FITS) {
  kinds_of_fit <- intersect(names(kind_labels), by_kind$kind[by_kind$fit == fit_name])
  for (kind_name in kinds_of_fit) {
    row <- tibble(label = kind_labels[[kind_name]])
    for (arm_code in ARMS) {
      values <- by_kind %>%
        filter(fit == fit_name, kind == kind_name, arm == arm_code)
      cells_arm <- c("--", "", "", "", "")
      if (nrow(values) == 1) {
        cells_arm <- c(fmt_int(values$coefficients), fmt_num(values$median_ratio, 2),
                       fmt_num(values$largest_ratio, 2), fmt_int(values$few),
                       fmt_num(values$fewest_effective, 1))
      }
      column_names <- paste(arm_code, c("n", "median", "largest", "few", "effective"))
      for (k in seq_along(column_names)) {
        row[[column_names[k]]] <- cells_arm[k]
      }
    }
    se_cells <- bind_rows(se_cells, row)
  }
  se_panels[latex_text(FIT_LABELS_SHORT[[fit_name]])] <- length(kinds_of_fit)
}
arm_header <- rep(5, length(ARMS))
names(arm_header) <- multiline_header(ARM_LABELS[ARMS], width = 30)
dir.create(file.path(REPORT_BUILD_DIR, "exhibits"), recursive = TRUE, showWarnings = FALSE)
table_custom(
  se_cells, file.path(REPORT_BUILD_DIR, "exhibits", paste0(NEW_EXHIBIT, ".tex")),
  # The effective number of experts in LaTeX, in the notation of the report,
  # as latex_text() writes neither a sum nor a superscript. Until 2026-12-20:
  # "Per fit and arm, the coefficients by kind."
  notes = paste(
    latex_text(paste(
      paper_sample_note(sample), fits_sentence(FITS, draws_final[1]),
      "Per fit and group, the coefficients by kind. Attributes: those of the house,",
      "with year × demand. Characteristics: those of the expert and the firm, the",
      "degree days, the stated prices and the expected changes. Constants: those of",
      "the options. Elements of L: of the Cholesky factor of the covariance of the",
      "tastes. n: the coefficients. Median and max.: of the ratio of the",
      "jackknife's standard error over experts (CV3) to the cluster-robust",
      "sandwich's, over the coefficients. Below 10: the coefficients that rest on",
      "fewer than 10 experts, the mark a of the tables (their cells, December's",
      "count, and for an element of L the experts who named its options in some but",
      "not all of their vignettes)."
    )),
    "Fewest $G^{\\mathrm{eff}}$: the smallest effective number of experts of a",
    "coefficient, $G^{\\mathrm{eff}} = (\\sum_g m_g^2)^2 / \\sum_g m_g^4$ over the",
    "experts' moves $m_g$.",
    latex_text(paste(
      "The jackknife takes the true maximum without an",
      "expert where a check of 06_estimate_models.R computed one that converged,",
      "and the one-step move otherwise. Every coefficient counts, also one that a",
      "table shows without a jackknife standard error, as one expert alone fills",
      "its cell."
    ))
  ),
  col_names = c("", rep(c(multiline_header(c("n", "Median", "Max.", "Below 10"), width = 6),
                          "\\makecell{Fewest\\\\$G^{\\mathrm{eff}}$}"),
                        length(ARMS))),
  header = c(" " = 1, arm_header),
  panels = se_panels
)
for (arm_code in ARMS) {
  arm_suffix <- str_to_title(arm_code)
  main_comparison <- comparison %>%
    filter(arm == arm_code, fit == "main")
  numbers[paste0("SeRatioMedianMain", arm_suffix)] <- fmt_num(median(main_comparison$ratio), 2)
  numbers[paste0("SeRatioLargestMain", arm_suffix)] <- fmt_num(max(main_comparison$ratio), 2)
  # The effective number of experts behind the coefficient with the largest
  # ratio, next to its median over the coefficients of Model 2, so that the
  # text gives the numbers behind its reading rather than a claim (r-reviewer of
  # the report, 2026-12-09)
  largest_row <- main_comparison[which.max(main_comparison$ratio), ]
  numbers[paste0("SeRatioLargestGeffMain", arm_suffix)] <- fmt_num(largest_row$effective_experts, 1)
  numbers[paste0("GeffMedianMain", arm_suffix)] <- fmt_num(median(main_comparison$effective_experts), 1)
  # The fewest experts in effect behind a jackknife variance in Models 1 and 2,
  # and the coefficients of Model 2 below 10 in effect: where they are few, the
  # normal reference of the tests and intervals is optimistic (the limits of the
  # report; section 12 of the check file prints them per coefficient). Over the
  # coefficients other than the elements of L, leaving out those that one
  # expert alone fills, which the tables show without a jackknife standard
  # error and whose effective number is about 1 by construction (r-reviewer,
  # 2026-12-14)
  questions_comparison <- comparison %>%
    filter(arm == arm_code, fit %in% c("house", "main"), kind != "cholesky", !alone)
  main_read <- questions_comparison %>%
    filter(fit == "main")
  numbers[paste0("GeffFewest", arm_suffix)] <-
    fmt_num(min(questions_comparison$effective_experts), 1)
  numbers[paste0("GeffBelowTenMain", arm_suffix)] <-
    fmt_int(sum(main_read$effective_experts < 10))
  # The 10% verdict of section 14 of the check file: the largest change of a
  # standard error that the paper reports when the true maxima replace the
  # steps, over the fits of the arm that hold such maxima (Claude's reading,
  # agreed by Max on 2026-12-09, decisions 34.3 (f))
  changes <- c()
  for (fit_name in FITS) {
    change <- fits[[arm_code]][[fit_name]]$jackknife$change
    if (!is.null(change)) {
      changes <- c(changes, change$largest_se_change)
    }
  }
  if (length(changes) == 0) {
    numbers[paste0("NewtonVerdict", arm_suffix)] <- "not computed"
    text_problems <- c(text_problems, paste0(
      "NewtonVerdict", arm_suffix, ": no fit of the arm holds true maxima in its jackknife"
    ))
  } else {
    numbers[paste0("NewtonVerdict", arm_suffix)] <- paste0(fmt_num(100 * max(changes), 1), "\\%")
  }
}

# (b) The cells and sides that one expert alone fills, both arms: the cells of
# 06 only, those of the rule that removes a direction from the Wald test
# (Claude's reading, agreed by Max on 2026-12-09, decisions 34.3 (f))
alone_cells <- 0
for (arm_code in ARMS) {
  alone_cells <- alone_cells + sum(cells[[arm_code]]$experts_choosing == 1)
}
numbers["AloneCells"] <- fmt_int(alone_cells)
if (alone_cells == 1) {
  text_problems <- c(text_problems, "AloneCells: 1, which the text writes as \"1 cells hold\"")
}

# (c) The numbers that the tables of 09 show with an interval, and those of them
# whose interval is unbounded: each measure once, also where two tables show
# it; 08's, for the log. 09: tab_explained_<arm> (share (a), its noise part and (a) less it of both
# comparisons against the heat pump), tab_explained_pairs (share (a), (a) less
# its noise part and (b') of Models 1 and 2 for every pair),
# tab_year_demand_measures ((a) less its noise part with and without year x
# demand) and tab_explained_parts_<arm> (the parts of each characteristic).
# The standard deviation and the median odds ratio of a pair with the heat
# pump are those of the option against it, so they count once
shown_08 <- spread$measures %>%
  filter((model == "house" & measure %in% SHOWN_SPREAD_MEASURES) |
           (model == "house_without_yd" & measure %in% c("sd", "mor") &
              technology_2 == REFERENCE_OPTION)) %>%
  filter(!(measure %in% c("pair_sd", "pair_mor") &
             (technology_1 == REFERENCE_OPTION | technology_2 == REFERENCE_OPTION))) %>%
  select(ci_low, ci_high)
shown_09 <- explained$explained %>%
  filter((comparison %in% c("house_main", "house_facts") & measure %in% SHARE_MEASURES &
            technology_2 == REFERENCE_OPTION) |
           (comparison == "house_main" &
              measure %in% c("share_residual", "share_adjusted", "share_within")) |
           (comparison == "without_yd" & measure == "share_adjusted" &
              technology_2 == REFERENCE_OPTION))
shown_parts <- explained$parts %>%
  filter(comparison == "house_main", kind == "characteristic")
# The rule of the unbounded interval applies to the ratios of 09 only (the
# ratios of 08 stay bounded), so the count and its denominator are those of 09;
# 08's rows are counted for the log only (Claude, 2026-12-09, after the review;
# agreed by Max on 2026-12-09, decisions 34.3 (f))
shown_intervals <- bind_rows(shown_09 %>%
                               select(ci_low, ci_high) %>%
                               mutate(source = "09, the shares"),
                             shown_parts %>%
                               select(ci_low, ci_high) %>%
                               mutate(source = "09, the parts")) %>%
  filter(!is.na(ci_low), !is.na(ci_high)) %>%
  mutate(unbounded = is.infinite(ci_low) | is.infinite(ci_high))
numbers["UnboundedRows"] <- paste(fmt_int(sum(shown_intervals$unbounded)), "of",
                                  fmt_int(nrow(shown_intervals)))
# For the log: where the unbounded rows are, 08's included
unbounded_by_source <- shown_intervals %>%
  bind_rows(shown_08 %>%
              filter(!is.na(ci_low), !is.na(ci_high)) %>%
              mutate(source = "08",
                     unbounded = is.infinite(ci_low) | is.infinite(ci_high))) %>%
  group_by(source) %>%
  summarise(unbounded = sum(unbounded), shown = n(), .groups = "drop")

# 7. Question 1: the tests of the attributes (07) and year x demand (09) ---------
for (arm_code in ARMS) {
  arm_suffix <- str_to_title(arm_code)
  for (fit_name in c("house", "main")) {
    tests_fit <- house$tests %>%
      filter(arm == arm_code, fit == fit_name, variance == "jackknife")
    if (nrow(tests_fit) != 9) {
      text_problems <- c(text_problems, paste0(
        "HouseTests: the text says nine tests of the attributes; ", fit_name, " of arm ",
        arm_code, " has ", nrow(tests_fit)
      ))
    }
    macro <- if_else(fit_name == "house", "HouseTestsReject", "HouseTestsRejectMain")
    numbers[paste0(macro, arm_suffix)] <- fmt_int(sum(tests_fit$p_holm < 0.05))
  }
}
# The tests whose p-value after Holm lies near 5%, in either model: between
# 2.5% and 10% (Claude's reading, agreed by Max on 2026-12-09, decisions 34.3 (f)).
# pivot_wider(): one column of p-values per fit, house and main
both_models <- house$tests %>%
  filter(variance == "jackknife") %>%
  select(arm, block, fit, p_holm) %>%
  pivot_wider(names_from = fit, values_from = p_holm)
borderline <- both_models %>%
  filter((house >= 0.025 & house <= 0.10) | (main >= 0.025 & main <= 0.10))
borderline_texts <- character(0)
for (k in seq_len(nrow(borderline))) {
  label <- TERM_LABELS$label[TERM_LABELS$term == borderline$block[k]]
  if (length(label) != 1) {
    stop("No label of the term ", borderline$block[k])
  }
  # The label in the sentence: its first letter in lower case
  label <- paste0(str_to_lower(substr(label, 1, 1)), substring(label, 2))
  first <- if_else(borderline$house[k] < 0.001, "$p < 0.001$",
                   paste0("$p = ", p_in_math(borderline$house[k]), "$"))
  # Until 2026-12-20: "... in arm nofw ($p = ...$ in Model~1, ...)"
  borderline_texts <- c(borderline_texts, paste0(
    latex_text(label), " in the ", ARM_TEXT[[borderline$arm[k]]], " (", first,
    " in Model~1, $", p_in_math(borderline$main[k]), "$ in Model~2)"
  ))
}
numbers["HouseTestsBorderline"] <- if_else(length(borderline_texts) == 0, "none",
                                           paste(borderline_texts, collapse = "; "))

year_demand <- explained$year_demand
pooled <- year_demand %>%
  filter(row == "pooled")
numbers["YdLrFw"] <- fmt_num(year_demand$lr[year_demand$row == "fw"], 2)
numbers["YdLrNofw"] <- fmt_num(year_demand$lr[year_demand$row == "nofw"], 2)
numbers["YdLrPooled"] <- fmt_num(pooled$lr, 2)
numbers["YdCritical"] <- fmt_num(pooled$critical_value, 2)
numbers["YdPRobust"] <- p_text(pooled$p_robust)
numbers["YdPClassical"] <- p_text(pooled$p_classical)
numbers["YdNoise"] <- fmt_num(pooled$noise_sd, 2)
numbers["YdValid"] <- if_else(pooled$all_valid, "yes", "no")

# 8. Question 2: the spread of the tastes in Model 1 (08) ------------------------
house_measures <- spread$measures %>%
  filter(model == "house")
against_heat_pump <- house_measures %>%
  filter(technology_2 == REFERENCE_OPTION, technology_1 != REFERENCE_OPTION)
for (arm_code in ARMS) {
  arm_suffix <- str_to_title(arm_code)
  mor <- against_heat_pump %>%
    filter(arm == arm_code, measure == "mor")
  numbers[paste0("MorLowest", arm_suffix)] <- fmt_num(min(mor$estimate), 2)
  numbers[paste0("MorHighest", arm_suffix)] <- fmt_num(max(mor$estimate), 2)
  error_share <- against_heat_pump %>%
    filter(arm == arm_code, measure == "variance_error_share")
  numbers[paste0("VarianceErrorShareMax", arm_suffix)] <- fmt_num(max(error_share$estimate), 2)
  # The heat pump's share over the houses of the design (tab_median_taste)
  heat_pump <- house_measures %>%
    filter(arm == arm_code, technology_1 == REFERENCE_OPTION,
           technology_2 == REFERENCE_OPTION)
  numbers[paste0("MedianTasteHeatPump", arm_suffix)] <-
    fmt_pct(heat_pump$estimate[heat_pump$measure == "share_median"])
  numbers[paste0("AverageTasteHeatPump", arm_suffix)] <-
    fmt_pct(heat_pump$estimate[heat_pump$measure == "share_average"])
  # The same at the reference house (Max, 2026-12-09); 08 from before it has
  # none, and the text needs them
  if (!all(c("share_median_reference", "share_average_reference") %in% heat_pump$measure)) {
    stop("spread.rds has no shares at the reference house: run 08_heterogeneity.R again")
  }
  numbers[paste0("MedianTasteHeatPumpReference", arm_suffix)] <-
    fmt_pct(heat_pump$estimate[heat_pump$measure == "share_median_reference"])
  numbers[paste0("AverageTasteHeatPumpReference", arm_suffix)] <-
    fmt_pct(heat_pump$estimate[heat_pump$measure == "share_average_reference"])
}
house_variance <- against_heat_pump %>%
  filter(measure == "var_house")
numbers["HouseVarianceNegative"] <- paste(fmt_int(sum(house_variance$estimate < 0)), "of",
                                          fmt_int(nrow(house_variance)))

# 9. Question 3: what the characteristics explain (09) ---------------------------
# Model 2's experts at their characteristics (Max, 2026-12-15): the heat pump's
# width from the 10th to the 90th percentile at the reference house, next to
# Model 1's, with the residual taste at its median (the box since 2026-12-23)
# and averaged over it, and its share over the houses with the residual taste
# at its median and averaged over it (tab_spread_characteristics,
# tab_residual_taste); from the shifts as estimated since 2026-12-23 (Max). A
# file of 09 from 15 December to the morning of 23 December has no box at the
# median, and from 15 to 22 December held the corrected shifts.
if (is.null(explained$expert_spread)) {
  stop("explained.rds has no experts of Model 2 at their characteristics: run ",
       "09_explained.R again")
}
if (!"median_range_reference" %in% explained$expert_spread$measure) {
  stop("explained.rds has no box of Model 2 with the residual taste at its median ",
       "(23 December): run 09_explained.R again")
}
for (arm_code in ARMS) {
  arm_suffix <- str_to_title(arm_code)
  of_model_1 <- house_measures %>%
    filter(arm == arm_code, technology_1 == REFERENCE_OPTION,
           technology_2 == REFERENCE_OPTION)
  of_model_2 <- explained$expert_spread %>%
    filter(arm == arm_code, model == "main", technology_1 == REFERENCE_OPTION,
           technology_2 == REFERENCE_OPTION)
  if (!"prob_range_reference" %in% of_model_1$measure) {
    stop("spread.rds has no percentiles of the probabilities: run 08_heterogeneity.R again")
  }
  numbers[paste0("WidthAllHeatPump", arm_suffix)] <-
    fmt_num(of_model_1$estimate[of_model_1$measure == "prob_range_reference"], 1)
  numbers[paste0("WidthCharacteristicsHeatPump", arm_suffix)] <-
    fmt_num(of_model_2$estimate[of_model_2$measure == "median_range_reference"], 1)
  numbers[paste0("WidthAveragedHeatPump", arm_suffix)] <-
    fmt_num(of_model_2$estimate[of_model_2$measure == "prob_range_reference"], 1)
  numbers[paste0("ResidualTasteHeatPump", arm_suffix)] <-
    fmt_pct(of_model_2$estimate[of_model_2$measure == "share_median"])
  numbers[paste0("ResidualAverageHeatPump", arm_suffix)] <-
    fmt_pct(of_model_2$estimate[of_model_2$measure == "share_average"])
}
for (arm_code in ARMS) {
  arm_suffix <- str_to_title(arm_code)
  # (a) less its noise part of Models 2 and 1, over the options against the
  # heat pump, each of which tab_explained_<arm> shows
  adjusted <- explained$explained %>%
    filter(arm == arm_code, comparison == "house_main", measure == "share_adjusted",
           technology_2 == REFERENCE_OPTION)
  numbers[paste0("ShareALowest", arm_suffix)] <- fmt_pct(min(adjusted$estimate))
  numbers[paste0("ShareAHighest", arm_suffix)] <- fmt_pct(max(adjusted$estimate))
  # The coefficients that the screen sets to 0, Model 2 against Model 1
  screened_key <- paste(arm_code, "house_main")
  if (!screened_key %in% names(explained$screened)) {
    stop("explained.rds has no screen of Model 2 against Model 1 in arm ", arm_code)
  }
  # in words, so that the sentence reads "it sets no coefficient to 0" for none
  n_screened <- length(explained$screened[[screened_key]])
  if (n_screened == 0) {
    screened_words <- "no coefficient"
  } else if (n_screened == 1) {
    screened_words <- "1 coefficient"
  } else {
    screened_words <- paste(fmt_int(n_screened), "coefficients")
  }
  numbers[paste0("Screened", arm_suffix)] <- screened_words
  # The protocol's tests of the characteristics, with the jackknife's variance
  tests_arm <- explained$tests %>%
    filter(arm == arm_code, variance == "jackknife")
  for (family_name in c("The characteristics", "Prices and expectations")) {
    tests_family <- tests_arm %>%
      filter(family == family_name)
    macro <- if_else(family_name == "The characteristics", "CharTestsReject",
                     "PriceTestsReject")
    numbers[paste0(macro, arm_suffix)] <- paste(fmt_int(sum(tests_family$p_holm < 0.05)),
                                                "of", fmt_int(nrow(tests_family)))
  }
}
# The tests of the characteristics whose p-value after Holm lies near 5%, as for
# the attributes between 2.5% and 10%, with the jackknife's variance: the text
# names them as borderline (the band is Claude's reading, agreed by Max on
# 2026-12-09, decisions 34.3 (f)). The test of the heating at home in arm nofw,
# which the recoding of 6 December moved across 5% on the drafts, the text
# names with its p-value wherever it lies (decisions 20.3.2 (a)), below.
char_borderline <- explained$tests %>%
  filter(variance == "jackknife", p_holm >= 0.025, p_holm <= 0.10)
char_borderline_texts <- character(0)
for (k in seq_len(nrow(char_borderline))) {
  label <- CHARACTERISTIC_LABELS[char_borderline$block[k]]
  if (length(label) != 1 || is.na(label)) {
    stop("No label of the block ", char_borderline$block[k])
  }
  # The label in the sentence: its first letter in lower case
  label <- paste0(str_to_lower(substr(label, 1, 1)), substring(label, 2))
  # Until 2026-12-20: "... in arm nofw ($p = ...$)"
  char_borderline_texts <- c(char_borderline_texts, paste0(
    latex_text(label), " in the ", ARM_TEXT[[char_borderline$arm[k]]], " ($p = ",
    p_in_math(char_borderline$p_holm[k]), "$)"
  ))
}
numbers["CharTestsBorderline"] <- if_else(length(char_borderline_texts) == 0, "none",
                                          paste(char_borderline_texts, collapse = "; "))
# The heating at home in arm nofw (Max, 2026-12-07, decisions 20.3.2 (a): the
# text names the test that the recoding moved across 5%, with its p-value). In
# the final run of 10 December it lay below the band, so the text says where it
# lies rather than calling it borderline (Claude's recommendation, agreed by
# Max on 2026-12-14, decisions 37.8 (a)).
heating_test <- explained$tests %>%
  filter(variance == "jackknife", arm == "nofw", block == "heating_at_home")
if (nrow(heating_test) != 1) {
  stop("explained.rds has not one test of the heating at home in arm nofw")
}
numbers["HeatingHomeNofwP"] <- if_else(heating_test$p_holm < 0.001, "$p < 0.001$",
                                       paste0("$p = ", p_in_math(heating_test$p_holm), "$"))
numbers["HeatingHomeNofwBand"] <- case_when(
  heating_test$p_holm < 0.025 ~ "below the band of the borderline tests",
  heating_test$p_holm <= 0.10 ~ "within that band, so it is borderline",
  TRUE ~ "above that band"
)
numbers["ShareIntervalMethod"] <- if_else(explained$share_interval == "bc",
                                          "the bias-corrected interval (BC)",
                                          "the percentile interval")
# The rows marked c or d among those the tables show (section 6 (c))
numbers["ShareRowsMarked"] <- fmt_int(sum(shown_09$low_coverage %in% TRUE |
                                            shown_09$one_sided %in% TRUE))
if (numbers[["ShareRowsMarked"]] == "1") {
  text_problems <- c(text_problems,
                     "ShareRowsMarked: 1, which the text writes as \"1 rows are marked\"")
}
# The sentences that leave the notes of 09 with the short notes, for the report
# to state with the run's numbers (Max, 2026-12-09, Q3 (a) of
# ToDos/exhibits_plan_261209.md): how the coverage check chose the interval of
# (a), each marked row with its coverage, and the taste that rests on few
# experts. (i) The coverage of each method over the rows the check judged,
# rebuilt as 09 builds them: the rows of the options other than no
# recommendation against the heat pump whose share is shown with an interval
# (bounded at the estimate, as percentile_low keeps the percentile interval
# before the choice), bounded in at least one simulated estimate. 09 saved
# their number, which the rebuilt rows must match.
coverage_keys <- c("arm", "comparison", "measure", "technology_1", "technology_2")
shown_share_keys <- explained$explained %>%
  filter(measure %in% SHARE_MEASURES, is.finite(percentile_low)) %>%
  select(all_of(coverage_keys))
judged <- explained$coverage %>%
  filter(technology_2 == REFERENCE_OPTION, technology_1 != NONE_OPTION) %>%
  inner_join(shown_share_keys, by = coverage_keys, relationship = "one-to-one") %>%
  filter(!is.na(bounded_covered_bc))
if (nrow(judged) != explained$judged[["rows"]]) {
  stop("The rows of the coverage check rebuilt here (", nrow(judged), ") are not the ",
       explained$judged[["rows"]], " that 09 judged: 09 and 12 select them differently")
}
numbers["CoverageRows"] <- fmt_int(nrow(judged))
numbers["CoverageEstimates"] <- fmt_int(explained$judged[["estimates"]])
numbers["CoverageUnjudged"] <- fmt_int(explained$judged[["unjudged_rows"]])
if (nrow(judged) == 0) {
  text_problems <- c(text_problems, paste(
    "CoverageRows: the coverage check judged no row, so the sentence on the",
    "coverage of each method has no numbers"
  ))
  for (name in c("CoverageBcLow", "CoverageBcHigh", "CoveragePercentileLow",
                 "CoveragePercentileHigh", "CoverageDistanceBc",
                 "CoverageDistancePercentile")) {
    numbers[name] <- "--"
  }
} else {
  numbers["CoverageBcLow"] <- fmt_pct(min(judged$bounded_covered_bc))
  numbers["CoverageBcHigh"] <- fmt_pct(max(judged$bounded_covered_bc))
  numbers["CoveragePercentileLow"] <- fmt_pct(min(judged$bounded_covered_percentile))
  numbers["CoveragePercentileHigh"] <- fmt_pct(max(judged$bounded_covered_percentile))
  # The mean distance from 95%, in percentage points, by which 09 chose
  numbers["CoverageDistanceBc"] <- fmt_num(100 * explained$coverage_distance[["bc"]], 2)
  numbers["CoverageDistancePercentile"] <-
    fmt_num(100 * explained$coverage_distance[["percentile"]], 2)
}
# (ii) Each row the tables show marked c (the chosen interval covered less than
# LOW_COVERAGE of its bounded simulated estimates, or none is bounded) with its
# coverage, or d (fewer than 2.5% of the draws on one side of the estimate); as
# 09's notes listed the rows marked c until the short notes; the comparisons
# in comparison_words (section 1)
measure_words <- c(share_residual = "(a)", noise_part = "the noise share",
                   share_adjusted = "(a) less noise")
marked <- shown_09 %>%
  filter(low_coverage %in% TRUE | one_sided %in% TRUE)
marked_texts <- character(0)
for (k in seq_len(nrow(marked))) {
  row <- marked[k, ]
  if (!row$comparison %in% names(comparison_words) ||
      !row$measure %in% names(measure_words)) {
    stop("No words for the marked row of comparison ", row$comparison, " and measure ",
         row$measure)
  }
  marks <- character(0)
  if (row$low_coverage %in% TRUE) {
    # The word of 09's notes since 2026-12-14: "c: coverage below 90% or
    # unmeasured"
    coverage_text <- "coverage unmeasured"
    if (!is.na(row$coverage)) {
      coverage_text <- paste("coverage", fmt_pct(row$coverage))
    }
    marks <- c(marks, paste0("c, ", coverage_text))
  }
  if (row$one_sided %in% TRUE) {
    marks <- c(marks, "d")
  }
  # Until 2026-12-20: "... against the heat pump in arm fw, Model~2 against
  # Model~1, ..."
  marked_texts <- c(marked_texts, paste0(
    latex_text(option_in_text(row$technology_1)), " against ",
    latex_text(option_in_text(row$technology_2)), " in the ", ARM_TEXT[[row$arm]], ", ",
    comparison_words[[row$comparison]], ", ", measure_words[[row$measure]],
    " (", paste(marks, collapse = "; "), ")"
  ))
}
numbers["ShareRowsMarkedList"] <- if_else(length(marked_texts) == 0, "none",
                                          paste(marked_texts, collapse = "; "))
# (iii) The taste for the gas or oil heating in arm fw's Model 2 rests in effect
# on few experts, and how far it moves without those who carry the element of L
# (Max, 2026-12-06 and 07, decisions 17.6 (iii), 20.3.1 (c), 21.4 (d)): the
# sentence 09's notes carried, from the same function, which stops where the
# check of 06 is not the one the jackknife holds. Its test is section 14 of
# test_model_measures.R. Plain text, so escaped here.
numbers["ThinTasteSentence"] <- latex_text(thin_taste_sentence(
  fits[[THIN_CHECK$arm]][[THIN_CHECK$fit]]$jackknife
))
# The same numbers one by one, for section 4 of the paper, which quotes them in
# a sentence of its own (Max, 2026-12-24): the experts of the fit, those the
# check left out and their share of the element's jackknife variance, the two
# effective numbers, and each move signed, as a verb and as a size. The report
# quotes only the sentence, so its test excuses these names exactly. Without a
# converged maximum the moves are "--", which no sentence of the paper fits.
thin_parts <- thin_taste_sentence(fits[[THIN_CHECK$arm]][[THIN_CHECK$fit]]$jackknife,
                                  parts = TRUE)
numbers[names(thin_parts)] <- thin_parts
if (thin_parts[["ThinVarianceMove"]] == "--") {
  text_problems <- c(text_problems, paste(
    "The maximum without the experts the check of the taste left out did not converge:",
    "the paper's moves (ThinVarianceMove and the like) are \"--\""
  ))
}

# 10. The band of the stated prices (06, main_band) ------------------------------
for (arm_code in ARMS) {
  arm_suffix <- str_to_title(arm_code)
  numbers[paste0("LogPriceMain", arm_suffix)] <-
    fmt_num(fits[[arm_code]]$main$results$coefficients[["log_price"]], 2)
  # main_band is a robustness check that 06 goes on without where it fails
  # (band.rds says so); its numbers are given only where band.rds and its
  # results are of the same run of 06, and of Model 2 on the drive
  band_file <- file.path(MODELS_DIR, arm_code, "main_band", "band.rds")
  band_results_file <- file.path(MODELS_DIR, arm_code, "main_band", "results.rds")
  band_problem <- NA_character_
  if (!file.exists(band_file) || !file.exists(band_results_file)) {
    band_problem <- "no band.rds or no results of main_band"
  } else {
    band <- readRDS(band_file)
    band_results <- readRDS(band_results_file)
    if (is.null(band$error) || !is.na(band$error)) {
      band_problem <- paste("its fit stopped with an error:", band$error)
    } else if (!identical(band$fingerprint, band_results$fingerprint) ||
               !identical(band$fingerprint_main, fits[[arm_code]]$main$results$fingerprint)) {
      band_problem <- "band.rds, its results and Model 2 are not of one run of 06"
    }
  }
  if (is.na(band_problem)) {
    numbers[paste0("LogPriceBand", arm_suffix)] <-
      fmt_num(band_results$coefficients[["log_price"]], 2)
    numbers[paste0("BandBlanks", arm_suffix)] <- fmt_int(sum(band$counts$below +
                                                               band$counts$above))
    # How far the band moves the coefficient, in Model 2's jackknife standard
    # errors, so that the text gives the size of the change rather than
    # calling it similar or not
    se_main <- fits[[arm_code]]$main$jackknife$se
    se_log_price <- se_main$se_jackknife[se_main$parameter == "log_price"]
    if (length(se_log_price) != 1 || is.na(se_log_price)) {
      stop("Model 2 of arm ", arm_code, " has no jackknife standard error of the log price")
    }
    numbers[paste0("LogPriceBandShift", arm_suffix)] <- fmt_num(
      (band_results$coefficients[["log_price"]] -
         fits[[arm_code]]$main$results$coefficients[["log_price"]]) / se_log_price, 1
    )
  } else {
    numbers[paste0("LogPriceBand", arm_suffix)] <- "not available"
    numbers[paste0("BandBlanks", arm_suffix)] <- "not available"
    numbers[paste0("LogPriceBandShift", arm_suffix)] <- "not available"
    text_problems <- c(text_problems, paste0("main_band of arm ", arm_code, ": ", band_problem))
  }
}

# 10b. How a blank is treated (02, 06, 09) ----------------------------------------
# Max, 2026-12-24 (README, "Changes to the protocol"): Model 2 sets every blank
# to the group's mean or share, and a stated price counts as not usable more
# than a factor of 4 from its carrier's median. The counts of the text, from
# what 02 counted on the sample (sample_flow.rds): the stated prices of each
# arm's carriers that the bounds count as not usable, of them those newly so
# since the bounds are a factor of 4 and not 5, and the experts without a blank
# in any question behind a term of Model 2, on whom the fits on the complete
# cases stand. tab_blank_robustness of 09 (copied above) shows what the
# characteristics explain under the three treatments; where 09 left one out,
# its cells are "--", and the run ends with an error that names the reason.
# Where the fits on the complete cases have fewer experts per parameter than
# MIN_EXPERTS_PER_PARAMETER (config.R), the table leaves their column empty,
# which is no error: the text gives the bar, each group's experts per parameter
# and the groups whose column is shown.
sample_flow <- readRDS(file.path(REPORT_DIR, "sample_flow.rds"))
if (is.null(sample_flow$prices_not_usable) || is.null(sample_flow$complete_cases) ||
    is.null(explained$robustness)) {
  stop("sample_flow.rds has no counts of the prices outside the bounds or of the complete ",
       "cases, or explained.rds no measures under the other treatments of a blank: run 02 ",
       "and 09 of the code since 2026-12-24 first")
}
# The bar that 09 judged the fits on a subsample of the experts by, which it
# saves. A file of 09 from before 2026-12-25 has none, and its table shows such
# a column unjudged; one judged by another bar is of another state of config.R.
bar_of_09 <- explained$robustness$min_experts_per_parameter
bar_found <- "none"
if (!is.null(bar_of_09)) {
  bar_found <- as.character(bar_of_09)
}
if (is.null(bar_of_09) || bar_of_09 != MIN_EXPERTS_PER_PARAMETER) {
  stop("explained.rds does not judge the fits on a subsample of the experts by the bar of ",
       MIN_EXPERTS_PER_PARAMETER, " experts per parameter (its bar: ", bar_found,
       "): run 09 of the code since 2026-12-25 again")
}
numbers["MinExpertsPerParameter"] <- as.character(MIN_EXPERTS_PER_PARAMETER)
# Per arm, whether tab_blank_robustness shows the column of the complete cases,
# and the experts per parameter of Model 2 on all experts of the arm, the
# smaller of which the text sets the bar against
complete_shown <- c()
main_per_parameter <- c()
prices_stated <- 0
prices_not_usable <- 0
prices_newly_not_usable <- 0
for (arm_code in ARMS) {
  arm_suffix <- str_to_title(arm_code)
  # The carriers whose prices enter the arm's models
  prices_arm <- sample_flow$prices_not_usable %>%
    filter(arm == arm_code, fuel %in% ARM_FUELS[[arm_code]])
  if (!setequal(prices_arm$fuel, ARM_FUELS[[arm_code]])) {
    stop("sample_flow.rds does not count the stated prices of every carrier of arm ", arm_code)
  }
  prices_stated <- prices_stated + sum(prices_arm$stated)
  prices_not_usable <- prices_not_usable + sum(prices_arm$not_usable)
  prices_newly_not_usable <- prices_newly_not_usable + sum(prices_arm$newly_not_usable)
  complete_arm <- sample_flow$complete_cases %>%
    filter(arm == arm_code)
  if (sum(complete_arm$experts) != fits[[arm_code]]$main$results$fit$n_experts) {
    stop("The complete cases of 02 in arm ", arm_code, " are not counted on the experts of ",
         "Model 2: run 02 again")
  }
  numbers[paste0("CompleteCases", arm_suffix)] <- fmt_int(sum(complete_arm$complete))
  # The experts per parameter of Model 2 on the complete cases, which has
  # Model 2's formula (06), so its number of parameters. It is the thinner of
  # the two fits on the complete cases, so it decides whether the table shows
  # their column.
  parameters_main <- fits[[arm_code]]$main$results$fit$n_parameters
  per_parameter <- sum(complete_arm$complete) / parameters_main
  # Two decimals, so that a number near the bar does not print on its other side
  numbers[paste0("CompleteCasesPerParameter", arm_suffix)] <- fmt_num(per_parameter, 2)
  complete_shown[arm_code] <- FALSE
  main_per_parameter[arm_code] <- fits[[arm_code]]$main$results$fit$n_experts /
    parameters_main
  # 09's fits on the complete cases, where it has them, stand on these experts
  for (k in seq_len(nrow(explained$robustness$comparisons))) {
    comparison_name <- explained$robustness$comparisons$comparison[k]
    problem <- explained$robustness$problems[paste(arm_code, comparison_name)]
    if (!is.na(problem)) {
      text_problems <- c(text_problems, paste0(
        "tab_blank_robustness has no numbers of ", comparison_name, " in arm ", arm_code,
        ": ", problem
      ))
      next
    }
    fit_row <- explained$robustness$fits %>%
      filter(arm == arm_code, comparison == comparison_name)
    if (nrow(fit_row) != 1) {
      stop("explained.rds has neither the fits nor a reason for ", comparison_name,
           " in arm ", arm_code, ": run 09 again")
    }
    expected_experts <- sum(complete_arm$experts)
    if (!explained$robustness$comparisons$same_sample[k]) {
      expected_experts <- sum(complete_arm$complete)
    }
    if (fit_row$experts != expected_experts) {
      stop("The fits of ", comparison_name, " in arm ", arm_code, " stand on ",
           fit_row$experts, " experts, not on the ", expected_experts, " that 02 counted")
    }
    # 09's verdict on the fits on the complete cases, against the bar by hand
    if (!explained$robustness$comparisons$same_sample[k]) {
      if (fit_row$parameters_larger != parameters_main ||
          fit_row$shown != (per_parameter >= MIN_EXPERTS_PER_PARAMETER)) {
        stop("Whether tab_blank_robustness shows ", comparison_name, " in arm ", arm_code,
             " does not follow from ", expected_experts, " experts, ", parameters_main,
             " parameters and the bar of ", MIN_EXPERTS_PER_PARAMETER, ": run 09 again")
      }
      complete_shown[arm_code] <- fit_row$shown
    }
  }
}
# The groups whose column of the complete cases the table shows, in words
complete_shown_text <- "neither group"
if (all(complete_shown)) {
  complete_shown_text <- "both groups"
} else if (complete_shown[["fw"]]) {
  complete_shown_text <- "the DH-available group only"
} else if (complete_shown[["nofw"]]) {
  complete_shown_text <- "the no-DH group only"
}
numbers["CompleteShownGroups"] <- complete_shown_text
# The text says that the bar lies below the experts per parameter of Model 2
# on all experts of either group
numbers["MainPerParameterMin"] <- fmt_num(min(main_per_parameter), 2)
if (min(main_per_parameter) <= MIN_EXPERTS_PER_PARAMETER) {
  text_problems <- c(text_problems, paste0(
    "Model 2 has ", fmt_num(min(main_per_parameter), 2), " experts per parameter in one ",
    "group, not more than the bar of ", MIN_EXPERTS_PER_PARAMETER,
    " for a fit on a subsample"
  ))
}
numbers["PricesStated"] <- fmt_int(prices_stated)
numbers["PricesNotUsable"] <- fmt_int(prices_not_usable)
numbers["PricesNewlyNotUsable"] <- fmt_int(prices_newly_not_usable)

# 11. Write the numbers and the exhibits, and compile the report -----------------
if (!all(grepl("^[A-Za-z]+$", names(numbers))) || anyDuplicated(names(numbers)) > 0 ||
    any(numbers == "")) {
  stop("Every number needs a name of letters only, once, and a value")
}
# The state of the code, per result (project profile): of this script, for
# the numbers and tab_se_comparison; of each table copied from 03 and 09 as
# the run's exhibits.csv records it, as it may come from another run of its
# script. All in report/exhibits.csv, and in the head of report_numbers.tex.
# code_state: taken at the start of the script.
code_text <- "unknown"
if (isTRUE(code_state$git_clean)) {
  code_text <- "as committed"
} else if (isFALSE(code_state$git_clean)) {
  code_text <- "changed"
}
report_exhibits <- tibble(id = NEW_EXHIBIT, script = SCRIPT_NAME,
                          written = format(code_state$recorded, "%Y-%m-%d %H:%M"),
                          commit = coalesce(code_state$git_commit, "unknown"), code = code_text)
registry <- read_csv(file.path(EXHIBITS_DIR, "exhibits.csv"), show_col_types = FALSE,
                     col_types = cols(.default = col_character()))
for (exhibit_id in COPIED_EXHIBITS) {
  exhibit_file <- file.path(EXHIBITS_DIR, exhibit_path(exhibit_id, "table"))
  registry_row <- registry %>%
    filter(id == exhibit_id)
  if (!file.exists(exhibit_file) || nrow(registry_row) != 1) {
    stop("No ", exhibit_file, ", or no row of it in exhibits.csv: run the script that ",
         "writes it first")
  }
  stopifnot(file.copy(exhibit_file, file.path(REPORT_BUILD_DIR, "exhibits"), overwrite = TRUE))
  report_exhibits <- bind_rows(report_exhibits, registry_row %>%
                                 transmute(id, script, written,
                                           commit = coalesce(commit, "unknown"), code))
}
write_csv(report_exhibits, file.path(REPORT_BUILD_DIR, "exhibits.csv"))
number_lines <- c(
  paste0("% The numbers of the data in the report on the empirical strategy, run ",
         basename(RUN_DIR), ", written by R_paper/", SCRIPT_NAME, " on ",
         format(code_state$recorded, "%Y-%m-%d %H:%M"), ", commit ",
         coalesce(code_state$git_commit, "unknown"), ", code ", code_text,
         if (USE_SYNTHETIC_DATA) ", SYNTHETIC DATA" else ""),
  paste0("% Table ", report_exhibits$id, ": written ", report_exhibits$written, " by ",
         report_exhibits$script, ", commit ", report_exhibits$commit, ", code ",
         report_exhibits$code),
  paste0("\\setrn{", names(numbers), "}{", numbers, "}")
)
# enc2utf8() and useBytes: the text goes out in UTF-8, as pdflatex reads it
writeLines(enc2utf8(number_lines), file.path(REPORT_BUILD_DIR, "report_numbers.tex"),
           useBytes = TRUE)
exhibit_files <- file.path(REPORT_BUILD_DIR, "exhibits",
                           paste0(c(NEW_EXHIBIT, COPIED_EXHIBITS), ".tex"))
# In a session on synthetic data, the same files for the tracked build, which
# reads them from synthetic/; never on the real data, as tracked files hold no
# estimate of the survey's data (project profile)
if (USE_SYNTHETIC_DATA) {
  synthetic_dir <- file.path(REPORT_SOURCE_DIR, "synthetic")
  dir.create(file.path(synthetic_dir, "exhibits"), recursive = TRUE, showWarnings = FALSE)
  stopifnot(file.copy(file.path(REPORT_BUILD_DIR, "report_numbers.tex"), synthetic_dir,
                      overwrite = TRUE),
            file.copy(exhibit_files, file.path(synthetic_dir, "exhibits"), overwrite = TRUE))
}

# The report's source, copied anew, with the bibliography if it is there
unlink(file.path(REPORT_BUILD_DIR, "sections"), recursive = TRUE)
dir.create(file.path(REPORT_BUILD_DIR, "sections"), showWarnings = FALSE)
# list.files(pattern = ): the files whose names match
section_files <- list.files(file.path(REPORT_SOURCE_DIR, "sections"), pattern = "\\.tex$",
                            full.names = TRUE)
stopifnot(length(section_files) > 0,
          file.copy(file.path(REPORT_SOURCE_DIR, c(paste0(REPORT_FILE, ".tex"), "econpaper.sty",
                                                   "econpaper.bst")),
                    REPORT_BUILD_DIR, overwrite = TRUE),
          file.copy(section_files, file.path(REPORT_BUILD_DIR, "sections"), overwrite = TRUE))
bibliography_file <- file.path("library", "energy-experts.bib")
with_bibliography <- file.exists(bibliography_file)
if (with_bibliography) {
  stopifnot(file.copy(bibliography_file, REPORT_BUILD_DIR, overwrite = TRUE))
} else {
  message("No ", bibliography_file, ": the report compiles without its bibliography, and ",
          "every citation shows as undefined")
}
definitions <- "\\def\\realbuild{}\\def\\bibpath{energy-experts}"
# The full report first: the short one reads the labels of the appendices
# from the .aux files that the full one writes
full_status <- compile_report(REPORT_BUILD_DIR, REPORT_FILE, definitions, with_bibliography)
short_status <- "not compiled, as the full report was not"
if (full_status == "compiled") {
  short_status <- compile_report(REPORT_BUILD_DIR, paste0(REPORT_FILE, "_short"),
                                 paste0(definitions, "\\def\\shortreport{}"), with_bibliography)
}

# 12. The log --------------------------------------------------------------------
cat("\nThe numbers of the report (", length(numbers), "), in ",
    file.path(REPORT_BUILD_DIR, "report_numbers.tex"), ":\n", sep = "")
for (name in names(numbers)) {
  cat(sprintf("  %-28s %s\n", name, numbers[[name]]))
}
cat("\nUnboundedRows, by table:", paste0(" ", unbounded_by_source$source, " ",
                                          unbounded_by_source$unbounded, " of ",
                                          unbounded_by_source$shown, collapse = ";"), "\n")
cat("\nThe tables, and the state of the code that wrote each:\n")
print(as.data.frame(report_exhibits), row.names = FALSE)
cat("\nValues that do not fit the sentence of the report that quotes them: ",
    if (length(text_problems) == 0) "none" else "", "\n", sep = "")
for (problem in text_problems) {
  cat("  - ", problem, "\n", sep = "")
}
if (USE_SYNTHETIC_DATA) {
  cat("On the synthetic data, not taken as one: ", plain_draws_text, "\n", sep = "")
}
cat("\nThe full report: ", full_status, "\nThe short report: ", short_status, "\n", sep = "")
full_log_file <- file.path(REPORT_BUILD_DIR, paste0(REPORT_FILE, ".log"))
if (file.exists(full_log_file)) {
  full_log <- readLines(full_log_file, warn = FALSE)
  # A warning of the report (\rn, \reportexhibit, \missingcite) starts a line
  # of the log; one that fills the line of 79 characters goes on in the next.
  # useBytes and type = "bytes": the log can hold bytes that are not UTF-8.
  report_warnings <- character(0)
  for (k in which(grepl("^Report warning", full_log, useBytes = TRUE))) {
    text <- full_log[k]
    if (nchar(text, type = "bytes") >= 79 && k < length(full_log)) {
      text <- paste0(text, full_log[k + 1])
    }
    report_warnings <- c(report_warnings, text)
  }
  report_warnings <- unique(report_warnings)
  cat("\n\"Report warning\" lines of the full report: ", length(report_warnings), "\n", sep = "")
  for (kind_text in c("the number", "the exhibit", "the reference")) {
    of_kind <- report_warnings[grepl(paste("^Report warning:", kind_text), report_warnings,
                                     useBytes = TRUE)]
    cat("  ", kind_text, ": ", length(of_kind), "\n", sep = "")
    for (text in of_kind) {
      cat("    ", sub("^Report warning: ", "", text, useBytes = TRUE), "\n", sep = "")
    }
  }
  cat("Overfull lines (\\hbox) in the full report: ",
      sum(grepl("^Overfull \\\\hbox", full_log, useBytes = TRUE)), "\n", sep = "")
}
if (full_status != "compiled" || short_status != "compiled") {
  stop("The report was not compiled: ", full_status, "; the short report: ", short_status)
}
# A value that does not fit its sentence ends the script with an error once the
# report is compiled, so that run_all.R names this log rather than "all done"
if (length(text_problems) > 0) {
  stop(length(text_problems), " value(s) do not fit the sentence of the report that quotes ",
       "them (listed above); the report in ", REPORT_BUILD_DIR, " is compiled with them")
}
message(SCRIPT_NAME, ": the report in ", REPORT_BUILD_DIR)
