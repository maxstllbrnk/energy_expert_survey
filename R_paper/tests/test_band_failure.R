################################################################################
# test_band_failure.R — does 06 go on without a robustness fit (main_band,
#                       main_dummies, house_complete, main_complete) when its
#                       fit, its cells or its jackknife stop, and do 09 and the
#                       check file say so?
# Inputs : a synthetic run of the paper up to its check file:
#          R_paper/tests/simulate_data.R, 01, 02, 06 in both arms, 07, 08, 09
# Outputs: one line per check in the log; a copy of the run's folder, two
#          copies of 06 with an error planted, their logs, and the check file
#          written on the copy, in <synthetic folder>/test_band_failure/. Stops
#          at the end if a check failed.
# Checks : the robustness fits (ROBUSTNESS_FITS) are checks of the band of the
#          prices and of how a blank is treated. 07 and 08 do not read them and
#          09 reads them only for the table of the treatments of a blank, so an
#          error in one must not cost the night's other results (r-reviewer,
#          2026-12-06, for main_band; the same rule for the three fits of
#          2026-12-24). On the copy, in arm nofw, one expert alone has no price
#          of heat pump electricity and never recommends the heat pump or the
#          hybrid heating, so that one side of main_dummies' dummy for a blank
#          price of electricity is empty. 06 in arm nofw:
#          - with an error planted in the fit of every robustness fit: 06 ends
#            without an error and says of each that it went on without it;
#            band.rds and each robustness.rds hold the error; Model 2's
#            jackknife is of its results and holds the maxima of its check;
#            the arm is done;
#          - then with an error planted in their jackknives: 06 ends without an
#            error; main_dummies stops before its estimation at the empty side
#            of its dummy, which its robustness.rds names with its cells, while
#            cells.rds of the models has no empty cell; the three others are
#            estimated, their files hold the jackknife's error and not the
#            fit's, and their jackknives and moves of the earlier run are gone.
#          09 on the copy then runs, leaves out both comparisons of arm nofw
#          with their reasons, keeps those of arm fw, and its table shows "--"
#          for arm nofw with the note that says so. The check file on the copy
#          prints, in sections 14b and 14d of arm nofw, the line of each fit,
#          in arm fw their tables, and in section 19b the comparisons left out;
#          no section fails. And the check file's line for an error of
#          main_band's fit, from a band.rds of the first run kept for it.
################################################################################
# Run from the project root, in a session with CLAUDECODE=1, after a synthetic
# run of the scripts 01 to 09 (about fifteen minutes):
#   Rscript R_paper/tests/test_band_failure.R
source(file.path("R_paper", "setup.R"))
if (!USE_SYNTHETIC_DATA) {
  stop("R_paper/tests/test_band_failure.R runs on synthetic data only")
}
synthetic_dir <- SECURE_DIR
copy_dir <- file.path(synthetic_dir, "test_band_failure")
planted_error <- "planted error of R_paper/tests/test_band_failure.R"

#' One line of the log, and whether the check passed
check <- function(label, passed) {
  passed <- isTRUE(passed)
  cat(sprintf("%-92s %s\n", label, if (passed) "PASS" else "FAIL"))
  passed
}

#' The same path below the copy's folder as below the synthetic folder
in_copy <- function(path) {
  stopifnot(startsWith(path, paste0(synthetic_dir, "/")))
  # substring(): the text from a position on, here the path below the folder
  file.path(copy_dir, substring(path, nchar(synthetic_dir) + 2))
}

#' 06 with one line of it replaced, run in arm nofw on the copy, in an R
#' session of its own, as Max runs it
#'
#' @param old  the line of 06 to replace, which must be there once
#' @param new  the lines in its place
#' @param name the name of the copy of 06 and of its log
#' @return list: status (the exit status of Rscript), log (its lines)
run_06_with <- function(old, new, name) {
  lines_06 <- readLines(file.path("R_paper", "06_estimate_models.R"), encoding = "UTF-8")
  at <- which(lines_06 == old)
  if (length(at) != 1) {
    stop("06_estimate_models.R has changed the line ", old, ": adapt ",
         "R_paper/tests/test_band_failure.R")
  }
  script_file <- file.path(copy_dir, paste0(name, ".R"))
  log_file <- file.path(copy_dir, paste0(name, ".log"))
  writeLines(c(lines_06[seq_len(at - 1)], new, lines_06[-seq_len(at)]), script_file,
             useBytes = TRUE)
  # The R session takes its folders from config.R, which reads
  # EES_SYNTHETIC_DIR: set for it, and set back afterwards. system2(): runs a
  # program, here Rscript, with the output into a file, and returns its exit
  # status.
  Sys.setenv(EES_SYNTHETIC_DIR = copy_dir)
  status <- system2(file.path(R.home("bin"), "Rscript"), c(shQuote(script_file), "nofw"),
                    stdout = log_file, stderr = log_file)
  Sys.setenv(EES_SYNTHETIC_DIR = synthetic_dir)
  # The log wraps a long message over several lines: joined with single spaces,
  # so that a message is found whole. gsub(): replaces every match of a pattern.
  log <- readLines(log_file, encoding = "UTF-8")
  list(status = status, log = log,
       text = gsub(" +", " ", paste(trimws(log), collapse = " ")))
}

outcomes <- logical(0)

# 1. The copy ------------------------------------------------------------------
est_dir <- file.path(MODELS_DIR, "nofw")
info_files <- file.path(est_dir, ROBUSTNESS_FITS, ROBUSTNESS_INFO_FILE[ROBUSTNESS_FITS])
names(info_files) <- ROBUSTNESS_FITS
needed <- c(file.path(est_dir, "main", "jackknife.rds"),
            file.path(est_dir, ROBUSTNESS_FITS, "model.rds"),
            file.path(est_dir, ROBUSTNESS_FITS, "jackknife.rds"), info_files,
            file.path(RESULTS_DIR, "explained.rds"))
if (!all(file.exists(needed))) {
  stop("Run the scripts 01 to 09 on the synthetic data first; missing: ",
       paste(needed[!file.exists(needed)], collapse = ", "))
}
unlink(copy_dir, recursive = TRUE)
dir.create(copy_dir, recursive = TRUE)
# file.copy(recursive = TRUE): copies a folder with everything in it
invisible(file.copy(PAPER_DIR, copy_dir, recursive = TRUE))
jackknife_files <- list()
for (fit_name in ROBUSTNESS_FITS) {
  jackknife_files[[fit_name]] <- in_copy(file.path(
    est_dir, fit_name, c("jackknife.rds", "jackknife_moves.rds")
  ))
  stopifnot(all(file.exists(jackknife_files[[fit_name]])))
}

# The plant, in the copy's sample and answers: every expert of arm nofw states
# a price of heat pump electricity but one, who never recommends the heat pump
# or the hybrid heating, the two options that this price enters. So nobody with
# main_dummies' dummy for a blank price of electricity at 1 ever chose an
# option where it is 1: the dummy has no finite estimate, 06 finds the empty
# side before it estimates, and main_dummies alone is not estimated. Models 1
# and 2 have no such dummy (Max, 2026-12-24) and are estimated. Until then the
# models held the dummy and 06 stopped the whole run at this plant
# (R_paper/tests/test_pipeline.R, section 10, of then).
copy_data_dir <- in_copy(CLEAN_DATA_DIR)
planted_sample <- readRDS(file.path(copy_data_dir, "sample.rds"))
planted_answers <- readRDS(file.path(copy_data_dir, "answers.rds"))
nofw_six_uids <- sort(as.character(
  planted_sample$resp_uid[planted_sample$arm == "nofw" &
                            planted_sample$n_answered == N_VIGNETTES]
))
blank_uid <- nofw_six_uids[1]
in_nofw <- planted_sample$arm == "nofw"
stated_prices <- planted_sample$price_hpelec_kwh[in_nofw &
                                                   !is.na(planted_sample$price_hpelec_kwh)]
planted_sample$price_hpelec_kwh[in_nofw & is.na(planted_sample$price_hpelec_kwh)] <-
  median(stated_prices)
planted_sample$price_hpelec_kwh[planted_sample$resp_uid == blank_uid] <- NA
of_blank <- planted_answers$resp_uid == blank_uid
planted_answers$vig_rec[of_blank] <- "Gasheizung"
planted_answers$option[of_blank] <- "Gas- oder Ölheizung"
saveRDS(planted_sample, file.path(copy_data_dir, "sample.rds"))
saveRDS(planted_answers, file.path(copy_data_dir, "answers.rds"))
outcomes <- c(outcomes, check(
  paste0("Planted: one expert of arm nofw alone without a price of electricity, who ",
         "recommends only the gas heating (", sum(of_blank), " answers)"),
  sum(is.na(planted_sample$price_hpelec_kwh[in_nofw])) == 1 && sum(of_blank) > 0
))
empty_side <- "hpelec_price_na = 1 x its options"

# 2. An error in the fit of every robustness fit -------------------------------
# The planted line stops each of them at the start of its estimation; the fits
# of the models are estimated again, as the plant changed their data
cat("\n06 in arm nofw with an error planted in the fits of the robustness fits:\n")
fit_run <- run_06_with(
  "  fit_error <- tryCatch({",
  c("  fit_error <- tryCatch({",
    paste0("    stop(\"", planted_error, "\")")),
  "06_error_in_fit"
)
info_after_fit <- list()
said_so <- logical(0)
holds_error <- logical(0)
for (fit_name in ROBUSTNESS_FITS) {
  info_after_fit[[fit_name]] <- readRDS(in_copy(info_files[[fit_name]]))
  said_so[fit_name] <- str_detect(fit_run$text, fixed(paste0(
    fit_name, " stopped with an error, and the run goes on without it (",
    ROBUSTNESS_INFO_FILE[[fit_name]], " says so): ", planted_error
  )))
  holds_error[fit_name] <- identical(info_after_fit[[fit_name]]$error, planted_error) &&
    is.na(info_after_fit[[fit_name]]$jackknife_error) &&
    is.na(info_after_fit[[fit_name]]$fingerprint)
}
outcomes <- c(outcomes, check(
  "06 ends without an error, says of each fit that it went on without it, and the arm is done",
  fit_run$status == 0 && all(said_so) &&
    any(str_detect(fit_run$log, fixed("Arm nofw is done")))
))
outcomes <- c(outcomes, check(
  "Each file beside a fit holds the error of the fit, no error of the jackknife; band.rds the counts",
  all(holds_error) &&
    nrow(info_after_fit$main_band$counts) == length(ARM_FUELS$nofw)
))
# Model 2's jackknife as 06 left it: of its results, with the maxima of its
# check of the Newton step
results_main <- readRDS(in_copy(file.path(est_dir, "main", "results.rds")))
jackknife_main <- readRDS(in_copy(file.path(est_dir, "main", "jackknife.rds")))
newton_main <- readRDS(in_copy(file.path(est_dir, "main", "newton_check.rds")))
outcomes <- c(outcomes, check(
  "Model 2's jackknife is of its results and holds the maxima of its check",
  identical(jackknife_main$fingerprint,
            jackknife_fingerprint(results_main, jackknife_main$h)) &&
    identical(newton_main$jackknife_fingerprint, jackknife_main$fingerprint) &&
    newton_main$fingerprint %in% jackknife_main$check_fingerprints &&
    jackknife_main$replaced > 0
))
# Kept for the check file's line on an error of the fit (section 6)
band_of_fit_error <- info_after_fit$main_band

# 3. An error in their jackknives, and the empty side of main_dummies ------------
# The fits of the models load, as nothing of them changed. main_dummies stops
# at its cells, before its estimation; the three others are estimated, and
# their jackknives stop at the planted line.
cat("\n06 in arm nofw with an error planted in the jackknives of the robustness fits:\n")
jackknife_run <- run_06_with(
  "    jackknife_error <- tryCatch({",
  c("    jackknife_error <- tryCatch({",
    paste0("      stop(\"", planted_error, "\")")),
  "06_error_in_jackknife"
)
info_after_jackknife <- list()
for (fit_name in ROBUSTNESS_FITS) {
  info_after_jackknife[[fit_name]] <- readRDS(in_copy(info_files[[fit_name]]))
}
estimated_fits <- setdiff(ROBUSTNESS_FITS, "main_dummies")
said_so <- logical(0)
holds_error <- logical(0)
jackknife_gone <- logical(0)
for (fit_name in estimated_fits) {
  info <- info_after_jackknife[[fit_name]]
  results_of_fit <- readRDS(in_copy(file.path(est_dir, fit_name, "results.rds")))
  said_so[fit_name] <- str_detect(jackknife_run$text, fixed(paste0(
    "The jackknife of ", fit_name, " stopped with an error, and the run goes on ",
    "without it (", ROBUSTNESS_INFO_FILE[[fit_name]], " says so): ", planted_error
  )))
  holds_error[fit_name] <- is.na(info$error) &&
    identical(info$jackknife_error, planted_error) &&
    identical(info$fingerprint, results_of_fit$fingerprint) &&
    identical(info$fingerprint_main, results_main$fingerprint)
  jackknife_gone[fit_name] <- !any(file.exists(jackknife_files[[fit_name]]))
}
outcomes <- c(outcomes, check(
  "06 ends without an error and says of three fits that it went on without their jackknife",
  jackknife_run$status == 0 && all(said_so) &&
    any(str_detect(jackknife_run$log, fixed("Arm nofw is done")))
))
outcomes <- c(outcomes, check(
  "Their files hold the error of the jackknife, not that of the fit, and the fits' results",
  all(holds_error)
))
outcomes <- c(outcomes, check(
  "Their jackknives and moves of the earlier run are gone",
  all(jackknife_gone)
))
# main_dummies: the empty side of its dummy, named in the log and in its file,
# with its cells; the cells of the models have no empty cell and no such dummy
dummies_info <- info_after_jackknife$main_dummies
cells_models <- readRDS(in_copy(file.path(est_dir, "cells.rds")))
outcomes <- c(outcomes, check(
  "main_dummies is not estimated: the log and robustness.rds name the empty side of its dummy",
  str_detect(jackknife_run$text, fixed("main_dummies stopped with an error, and the run goes on")) &&
    str_detect(jackknife_run$text, fixed(empty_side)) &&
    str_detect(dummies_info$error, fixed(empty_side)) &&
    is.na(dummies_info$fingerprint)
))
outcomes <- c(outcomes, check(
  "robustness.rds holds main_dummies' cells with that one empty; cells.rds of the models has none",
  sum(dummies_info$cells$experts_choosing == 0) == 1 &&
    any(dummies_info$cells$characteristic == "hpelec_price_na") &&
    sum(cells_models$experts_choosing == 0) == 0 &&
    !any(str_detect(cells_models$characteristic, "_na$"))
))

# 4. 09 on the copy ------------------------------------------------------------
# No robustness fit of arm nofw has results and a jackknife now, so 09 leaves
# out both comparisons of that arm, with their reasons, and goes on; arm fw's
# are of the run as copied. The other scripts' results on the copy are of the
# first run of the models there, so 07 and 08 run first.
cat("\n07 to 09 on the copy:\n")
script_status <- integer(0)
Sys.setenv(EES_SYNTHETIC_DIR = copy_dir)
for (script in c("07_house_effects.R", "08_heterogeneity.R", "09_explained.R")) {
  script_log <- file.path(copy_dir, sub("\\.R$", ".log", script))
  script_status[script] <- system2(file.path(R.home("bin"), "Rscript"),
                                   shQuote(file.path("R_paper", script)),
                                   stdout = script_log, stderr = script_log)
}
Sys.setenv(EES_SYNTHETIC_DIR = synthetic_dir)
outcomes <- c(outcomes, check(
  "07, 08 and 09 end without an error on the copy",
  all(script_status == 0)
))
explained_copy <- readRDS(in_copy(file.path(RESULTS_DIR, "explained.rds")))
robustness <- explained_copy$robustness
comparisons <- robustness$comparisons$comparison
outcomes <- c(outcomes, check(
  "09 leaves out both comparisons of arm nofw, with a reason each, and keeps those of arm fw",
  setequal(names(robustness$problems), paste("nofw", comparisons)) &&
    all(nchar(robustness$problems) > 0) &&
    setequal(robustness$fits$comparison[robustness$fits$arm == "fw"], comparisons) &&
    !any(robustness$explained$arm == "nofw") &&
    setequal(unique(robustness$explained$comparison), comparisons)
))
table_lines <- readLines(in_copy(file.path(EXHIBITS_DIR,
                                           exhibit_path("tab_blank_robustness", "table"))),
                         encoding = "UTF-8")
outcomes <- c(outcomes, check(
  "tab_blank_robustness is written, with \"--\" for arm nofw and the note that says so",
  any(str_detect(table_lines, fixed("--: not estimated."))) &&
    any(str_detect(table_lines, "& *-- *& *-- *\\\\\\\\"))
))

# 5. The check file on the copy ------------------------------------------------
# It takes its folders from config.R, which reads EES_SYNTHETIC_DIR when it
# sources R_paper/setup.R; setup.R again afterwards gives back the folders of
# the synthetic run. Sys.setenv(): sets an environment variable for this R
# session.
#' The check file on the copy, and its lines
check_file_lines <- function() {
  Sys.setenv(EES_SYNTHETIC_DIR = copy_dir)
  source(file.path("R_paper", "check_results.R"), encoding = "UTF-8", local = new.env())
  check_file <- CHECK_FILE
  Sys.setenv(EES_SYNTHETIC_DIR = synthetic_dir)
  source(file.path("R_paper", "setup.R"))
  stopifnot(startsWith(check_file, copy_dir))
  readLines(check_file, encoding = "UTF-8")
}
#' The lines of a section of an arm
section_lines <- function(printed, section_name, arm_name) {
  from <- which(str_detect(printed, paste0("^=+ arm ", arm_name, " =+$")))
  headings <- which(str_detect(printed, paste0("^-- ", section_name, "\\. ")))
  heading <- headings[headings > from][1]
  ends <- which(str_detect(printed, "^-- |^=+ "))
  end <- ends[ends > heading][1]
  printed[seq(heading + 1, end - 1)]
}
went_wrong <- "could not be (shown|counted|summarised):|could not be read: [^0-9]"

cat("\nThe check file, the jackknives stopped in arm nofw:\n")
printed <- check_file_lines()
outcomes <- c(outcomes, check(
  "14b, nofw: the line that says that main_band's jackknife stopped, and no table",
  sum(section_lines(printed, "14b", "nofw") == paste0(
    "   main_band is not shown: its jackknife stopped with an error, and 06 went on ",
    "without it: ", planted_error, ". Run 06 nofw again for it.")) == 1 &&
    !any(str_detect(section_lines(printed, "14b", "nofw"),
                    fixed("The stated prices that the band")))
))
outcomes <- c(outcomes, check(
  "14b, fw: the table of main_band next to Model 2",
  any(str_detect(section_lines(printed, "14b", "fw"), fixed("The stated prices that the band")))
))
lines_14d <- section_lines(printed, "14d", "nofw")
jackknife_lines <- logical(0)
for (fit_name in c("house_complete", "main_complete")) {
  jackknife_lines[fit_name] <- sum(lines_14d == paste0(
    "   ", fit_name, " is not shown: its jackknife stopped with an error, and 06 went ",
    "on without it: ", planted_error, ". Run 06 nofw again for it.")) == 1
}
outcomes <- c(outcomes, check(
  "14d, nofw: the lines of the two fits whose jackknife stopped, of main_dummies' empty side",
  all(jackknife_lines) &&
    sum(str_detect(lines_14d, fixed("main_dummies is not shown: its fit stopped with an error")) &
          str_detect(lines_14d, fixed(empty_side))) == 1 &&
    !any(str_detect(lines_14d, fixed("The ten coefficients that change most")))
))
outcomes <- c(outcomes, check(
  "14d, fw: the three fits next to the fits they are compared with",
  sum(str_detect(section_lines(printed, "14d", "fw"),
                 fixed("The ten coefficients that change most"))) == 3
))
lines_19b <- section_lines(printed, "19b", "nofw")
outcomes <- c(outcomes, check(
  "19b, nofw: both comparisons named as not shown; fw: both of the fits on the drive",
  sum(str_detect(lines_19b, " is not shown: ")) == length(comparisons) &&
    sum(str_detect(section_lines(printed, "19b", "fw"),
                   fixed("of the fits now on the drive: TRUE"))) == length(comparisons)
))
outcomes <- c(outcomes, check(
  "no section of the check file fails",
  !any(str_detect(printed, went_wrong))
))

# 6. The check file's line on an error of the fit ------------------------------
cat("\nThe check file, main_band's fit stopped in arm nofw:\n")
saveRDS(band_of_fit_error, in_copy(info_files[["main_band"]]))
printed <- check_file_lines()
outcomes <- c(outcomes, check(
  "14b, nofw: the line that says that main_band's fit stopped, and no table",
  sum(section_lines(printed, "14b", "nofw") == paste0(
    "   main_band is not shown: its fit stopped with an error, and 06 went on ",
    "without it: ", planted_error, ". Run 06 nofw again for it.")) == 1 &&
    !any(str_detect(section_lines(printed, "14b", "nofw"),
                    fixed("The stated prices that the band")))
))
outcomes <- c(outcomes, check(
  "no section of the check file fails",
  !any(str_detect(printed, went_wrong))
))

# 7. The verdict ---------------------------------------------------------------
if (!all(outcomes)) {
  stop(sum(!outcomes), " of ", length(outcomes),
       " checks of R_paper/tests/test_band_failure.R failed")
}
cat("\nAll", length(outcomes), "checks passed\n")
