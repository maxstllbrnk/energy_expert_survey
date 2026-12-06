################################################################################
# test_band_failure.R — does 06 go on without main_band when its fit or its
#                       jackknife stops with an error, and does the check file
#                       say so?
# Inputs : a synthetic run of the paper up to its check file:
#          R_paper/tests/simulate_data.R, 01, 02, 06 in both arms, 07, 08, 09
# Outputs: one line per check in the log; a copy of the run's paper/ folder, two
#          copies of 06 with an error planted, their logs, and the check file
#          written on the copy, in <synthetic folder>/test_band_failure/. Stops
#          at the end if a check failed.
# Checks : main_band is the robustness check of the band, which no later script
#          reads, so an error in it must not cost the night's other results
#          (r-reviewer, 2026-12-06). On the copy, 06 in arm nofw:
#          - with an error planted in main_band's fit: 06 ends without an
#            error and says that it went on without main_band; band.rds holds
#            the error; Model 2's jackknife is of its results and holds the
#            maxima of its check; the arm is done;
#          - then with an error planted in main_band's jackknife, its fit
#            loaded: 06 ends without an error and says so; band.rds holds the
#            jackknife's error and not the fit's; main_band's jackknife and its
#            moves of the earlier run are gone.
#          The check file on the copy then prints, in section 14b of arm nofw,
#          the line that says that main_band's jackknife stopped, and in arm fw
#          its table; no section fails. And the check file's line for the
#          error of the fit, from a band.rds of the first run kept for it.
################################################################################
# Run from the project root, in a session with CLAUDECODE=1, after a synthetic
# run of the scripts 01 to 09 (about four minutes):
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
  list(status = status, log = readLines(log_file, encoding = "UTF-8"))
}

outcomes <- logical(0)

# 1. The copy ------------------------------------------------------------------
est_dir <- file.path(MODELS_DIR, "nofw")
needed <- file.path(est_dir, c("main/jackknife.rds", "main_band/model.rds",
                               "main_band/band.rds", "main_band/jackknife.rds"))
if (!all(file.exists(needed))) {
  stop("Run the scripts 01 to 09 on the synthetic data first; missing: ",
       paste(needed[!file.exists(needed)], collapse = ", "))
}
unlink(copy_dir, recursive = TRUE)
dir.create(copy_dir, recursive = TRUE)
# file.copy(recursive = TRUE): copies a folder with everything in it
invisible(file.copy(PAPER_DIR, copy_dir, recursive = TRUE))
band_file <- in_copy(file.path(est_dir, "main_band", "band.rds"))
band_jackknife_files <- in_copy(file.path(est_dir, "main_band",
                                          c("jackknife.rds", "jackknife_moves.rds")))
stopifnot(all(file.exists(band_jackknife_files)))

# 2. An error in main_band's fit -----------------------------------------------
cat("\n06 in arm nofw with an error planted in main_band's fit:\n")
fit_run <- run_06_with(
  "    band_error <- tryCatch({",
  c("    band_error <- tryCatch({",
    paste0("      stop(\"", planted_error, "\")")),
  "06_error_in_fit"
)
band_after_fit <- readRDS(band_file)
outcomes <- c(outcomes, check(
  "06 ends without an error, says that it went on without main_band, and the arm is done",
  fit_run$status == 0 &&
    any(str_detect(fit_run$log, fixed(paste0(
      "main_band stopped with an error, and the run goes on without it (band.rds ",
      "says so): ", planted_error)))) &&
    any(str_detect(fit_run$log, fixed("Arm nofw is done")))
))
outcomes <- c(outcomes, check(
  "band.rds holds the error of the fit, no error of the jackknife, and the counts",
  identical(band_after_fit$error, planted_error) &&
    is.na(band_after_fit$jackknife_error) && is.na(band_after_fit$fingerprint) &&
    nrow(band_after_fit$counts) == length(ARM_FUELS$nofw)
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
# Kept for the check file's line on an error of the fit (section 5)
band_of_fit_error <- band_after_fit

# 3. An error in main_band's jackknife -----------------------------------------
# main_band's fit loads, as nothing of it changed
cat("\n06 in arm nofw with an error planted in main_band's jackknife:\n")
jackknife_run <- run_06_with(
  "    jackknife_error <- tryCatch({",
  c("    jackknife_error <- tryCatch({",
    paste0("      stop(\"", planted_error, "\")")),
  "06_error_in_jackknife"
)
band_after_jackknife <- readRDS(band_file)
results_band <- readRDS(in_copy(file.path(est_dir, "main_band", "results.rds")))
outcomes <- c(outcomes, check(
  "06 ends without an error, says that it went on without main_band's jackknife",
  jackknife_run$status == 0 &&
    any(str_detect(jackknife_run$log, fixed(paste0(
      "The jackknife of main_band stopped with an error, and the run goes on ",
      "without it (band.rds says so): ", planted_error)))) &&
    any(str_detect(jackknife_run$log, fixed("Arm nofw is done")))
))
outcomes <- c(outcomes, check(
  "band.rds holds the error of the jackknife, not that of the fit, and main_band's results",
  is.na(band_after_jackknife$error) &&
    identical(band_after_jackknife$jackknife_error, planted_error) &&
    identical(band_after_jackknife$fingerprint, results_band$fingerprint) &&
    identical(band_after_jackknife$fingerprint_main, results_main$fingerprint)
))
outcomes <- c(outcomes, check(
  "main_band's jackknife and its moves of the earlier run are gone",
  !any(file.exists(band_jackknife_files))
))

# 4. The check file on the copy ------------------------------------------------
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
#' The lines of section 14b of an arm
section_14b <- function(printed, arm_name) {
  from <- which(str_detect(printed, paste0("^=+ arm ", arm_name, " =+$")))
  headings <- which(str_detect(printed, "^-- 14b\\. "))
  heading <- headings[headings > from][1]
  ends <- which(str_detect(printed, "^-- |^=+ "))
  end <- ends[ends > heading][1]
  printed[seq(heading + 1, end - 1)]
}
went_wrong <- "could not be (shown|counted|summarised):|could not be read: [^0-9]"

cat("\nThe check file, main_band's jackknife stopped in arm nofw:\n")
printed <- check_file_lines()
outcomes <- c(outcomes, check(
  "14b, nofw: the line that says that main_band's jackknife stopped, and no table",
  sum(section_14b(printed, "nofw") == paste0(
    "   main_band is not shown: its jackknife stopped with an error, and 06 went on ",
    "without it: ", planted_error, ". Run 06 nofw again for it.")) == 1 &&
    !any(str_detect(section_14b(printed, "nofw"), fixed("The stated prices that the band")))
))
outcomes <- c(outcomes, check(
  "14b, fw: the table of main_band next to Model 2",
  any(str_detect(section_14b(printed, "fw"), fixed("The stated prices that the band")))
))
outcomes <- c(outcomes, check(
  "no section of the check file fails",
  !any(str_detect(printed, went_wrong))
))

# 5. The check file's line on an error of the fit ------------------------------
cat("\nThe check file, main_band's fit stopped in arm nofw:\n")
saveRDS(band_of_fit_error, band_file)
printed <- check_file_lines()
outcomes <- c(outcomes, check(
  "14b, nofw: the line that says that main_band's fit stopped, and no table",
  sum(section_14b(printed, "nofw") == paste0(
    "   main_band is not shown: its fit stopped with an error, and 06 went on ",
    "without it: ", planted_error, ". Run 06 nofw again for it.")) == 1 &&
    !any(str_detect(section_14b(printed, "nofw"), fixed("The stated prices that the band")))
))
outcomes <- c(outcomes, check(
  "no section of the check file fails",
  !any(str_detect(printed, went_wrong))
))

# 6. The verdict ---------------------------------------------------------------
if (!all(outcomes)) {
  stop(sum(!outcomes), " of ", length(outcomes),
       " checks of R_paper/tests/test_band_failure.R failed")
}
cat("\nAll", length(outcomes), "checks passed\n")
