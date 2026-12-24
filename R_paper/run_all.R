################################################################################
# run_all.R — runs the scripts of the paper in their order, from a given one on
# Inputs : what each script reads (README.md, "The scripts, in their order")
# Outputs: what each script writes; in LOGS_DIR one log per script with
#          everything it printed, its warnings and messages included
#          (<script>.log, and <script>_<arm>.log per arm for 06), and
#          run_all.log, what the window shows, added run after run
# Checks : stops at the first script that fails and names its log; 06 runs
#          in both arms before it stops. Where 11, the check of the draws,
#          fails, the check file is still written, and the run stops after it,
#          naming 11's log. 12, the report with the run's numbers, runs last,
#          only in the final run with importance sampling; where it fails, the
#          run stops at its end, naming 12's log. The test of the notes' length
#          (tests/test_note_length.R) runs after 10 in every run, on the run's
#          own exhibits; where it fails, the run stops at its end, naming its
#          log.
################################################################################
# Run from the project root, in PowerShell:
#   $env:Path = "C:\Program Files\R\R-4.6.2\bin;" + $env:Path; $env:RENV_CONFIG_SANDBOX_ENABLED = "FALSE"
#   Rscript R_paper/run_all.R        # everything, from the cleaning on
#   Rscript R_paper/run_all.R 02     # from 02_define_sample.R on
#   Rscript R_paper/run_all.R 09     # 09, 10, the test of the notes, 11 and the check file
#   Rscript R_paper/run_all.R 11     # the check of the draws and the check file
#   Rscript R_paper/run_all.R 12     # the report with the run's numbers alone
# The argument is the start of a script's name: "02", "09", "check".
# The folder paper/ below is PAPER_FOLDER of config.R: paper_261224/ since the
# changes of 24 December 2026, so that the runs before them stay in
# paper_updated/ and paper/ as they are (README.md, "The runs after the changes
# of 24 December 2026").
# The final run on 5,000 draws (README, "The final run on 5,000 draws";
# config.R, section 1) sets EES_FINAL_DRAWS in the same window first and
# writes everything from 03 on to paper/draws_5000/:
#   $env:EES_FINAL_DRAWS = "5000"; Rscript R_paper/run_all.R 03
# The pilot of importance sampling (decisions 29) on the fits on 5,000 draws,
# after their check of the draws, runs 11 in its mode and the check file:
#   $env:EES_FINAL_DRAWS = "5000"; $env:EES_IMPORTANCE_PILOT = "1"
#   $env:EES_N_WORKERS = "3"; Rscript R_paper/run_all.R 11
# The final run with importance sampling on 12,000 draws (README, "The final
# run with importance sampling"; decisions 31, 32 and 33), from the run on
# 5,000 plain draws, writes everything from 03 on to paper/importance_12000_from_5000/;
# without EES_N_WORKERS, 06 and 11 take the R sessions of SESSIONS_IMPORTANCE
# (section 1), for memory, and the run takes about a day and a half:
#   $env:EES_FINAL_DRAWS = "12000"; $env:EES_IMPORTANCE = "1"
#   $env:EES_PLAIN_DRAWS = "5000"; Rscript R_paper/run_all.R 03
#
# Each script runs in an R session of its own, as Rscript would run it by hand,
# so that no script depends on what an earlier one left in memory. 06 runs in
# both arms side by side, each on 4 R sessions, as in the night of refits (Max,
# 2026-12-06, decisions of 3 December, 19.6), and the scripts after it wait for
# both arms; in the final run with importance sampling, one arm after the
# other, arm fw on 3 R sessions and arm nofw on 4 (section 1). 11, the check
# of the draws, runs the arms one after the other, for memory. Every other
# script takes 4 R sessions too, the number of Max's runs; EES_N_WORKERS, set
# before the run, changes it for all. The window prints
# when each script starts, what it takes on the real data, and the minutes it
# took. While the run goes on, no file of R_paper/ is edited: each script, and
# every function file it sources, is read only when that script starts, which
# can be hours into the run.
#
# 11 is read by no script but the check file and 12. Where it fails, the run
# goes on to the check file, which says which arm has no replicates, and to
# 12, and stops after them, naming 11's log: an error in a check that no
# result rests on stops none of them (as for main_band, decisions of 3
# December, 19.5). 12 (12_report_numbers.R) fills the report on the empirical
# strategy with the numbers and tables of the final run with importance
# sampling and compiles it; no script reads it, so it runs after the check
# file, and in no other run, as the report describes that run. Where it fails,
# the run stops at its end, naming 12's log.
#
# The test of the notes' length (tests/test_note_length.R) runs after 10 in
# every run, as a note's conditional sentences fire only where the run's
# values call for them, so a note can pass on the synthetic data and be too
# long on the real (the rule of 37.8 (c) of the decisions of 3 December, agreed
# by Max on 2026-12-14). It prints the exhibits' names and their words, no
# number of the data. Where it fails, the run goes on and stops at its end.

source(file.path("R_paper", "setup.R"))

# 1. The scripts in their order, and what each takes on the real data -----------
# On Max's computer with 4 R sessions per script. Only the 5 hours of 09's
# effects were measured, in his run of 6 December 2026 (decisions of 3
# December, 20.1); the other times are rough. run_all.log keeps the minutes
# each script took, so the next full run gives them all. 06 in the final run:
# mlogit's fits on 1,000 draws load from the drafts, and each fit's maximum on
# 5,000 draws, its Hessian, its jackknife and the checks take about 3.4 times
# as long per evaluation as on 1,000 draws (decisions of 3 December, 26.4),
# scaled from the minutes of the drafts' run: a rough estimate.
expected_06 <- paste("minutes where every fit loads; hours where fits",
                     "are estimated again, arm fw the longer")
if (!is.na(N_DRAWS_FINAL)) {
  expected_06 <- paste("about 5 hours in arm fw, arm nofw beside it, where the fits",
                       "are taken to", N_DRAWS_FINAL, "draws; minutes where every fit loads")
}
# 11, the check of the draws (decisions of 3 December, 27.5.2): five fits on
# four sets of shifted draws per arm, each from its reported maximum, one set
# per R session, arm fw first, then arm nofw. On the real data on 5,000 draws
# (8 December): 50 minutes in arm fw and 16 in arm nofw, at most 2.2 GB in an
# R session (check file of 8 December, 14:52, section 22); on 1,000 draws,
# scaled from those by the draws.
expected_11 <- paste("about 10 minutes in arm fw on", N_DRAWS_MODEL, "draws, then arm nofw;",
                     "seconds where the replicates load")
if (!is.na(N_DRAWS_FINAL)) {
  expected_11 <- paste("about 50 minutes in arm fw on", N_DRAWS_FINAL, "draws, then about 15",
                       "in arm nofw; seconds where the replicates load")
}
# The pilot of importance sampling (decisions 29): five sets per arm, set 0 and
# the four of the check of the draws, so two rounds of R sessions with 3 or 4
# of them, where the check of the draws takes one; on the synthetic data a
# maximum with importance sampling took no more steps than one on the plain
# draws, so about twice the check of the draws, not yet measured on the real
# data. Each R session holds the moved draws and their weights beside the
# plain ones: on 5,000 draws about 0.8 GB more than a session of the check of
# the draws in arm fw (measured on the synthetic arm fw at 5,000 draws, scaled
# by the experts), so 3 sessions (R_paper/README.md, "The pilot of importance
# sampling")
if (IMPORTANCE_PILOT) {
  expected_11 <- paste("the pilot of importance sampling: about 2 hours in arm fw, then about",
                       "35 minutes in arm nofw, its log silent while the sets run; seconds",
                       "where it loads")
}
# The final run with importance sampling on 12,000 draws (decisions 33.4). Its
# R sessions are set for memory (the rule of 28.4), from
# R_paper/tests/measure_final_memory.R: the synthetic data at 12,000 draws,
# scaled to the real arms (8 December). In arm fw an R session of 06's
# Hessian, jackknife and checks takes at most about 2.4 GB, one of its fresh
# draws about 3.4, 06's main session about 3.5 at its peak, when it moves the
# draws, and about 1.3 while the others run; a session of 11 about 2.1; arm
# nofw, with a third of the experts, less. So 06 runs the arms one after the
# other, arm fw on 3 R sessions (about 9 GB at most) and arm nofw on 4, and 11
# on 4 (about 9 GB), within the 13 GB or so that Max's computer has free
# (decisions of 3 December, 26.5). EES_N_WORKERS, set before the run, takes
# the place of these numbers. The times are rough: the run on 5,000 plain
# draws (10 to 11 hours from 03 to the check file, 09 about 5 of them) and
# the pilot (133 and 24 minutes on 3 R sessions), scaled by the draws, 2.4
# times as many, a little more for the weights, and by the R sessions; not
# measured.
SESSIONS_IMPORTANCE <- list(sessions_06 = c(fw = "3", nofw = "4"), side_by_side_06 = FALSE,
                            sessions_11 = "4")
if (IMPORTANCE_FINAL) {
  expected_06 <- paste("about 13 to 16 hours in arm fw on 3 R sessions, then about 4 in arm",
                       "nofw on 4, where the fits are estimated with importance sampling;",
                       "minutes where every fit loads")
  expected_11 <- paste("about 7 to 9 hours in arm fw on 4 R sessions, 8 replicates and the",
                       "second start, then about 1.5 in arm nofw; seconds where the",
                       "replicates load")
}
steps <- tribble(
  ~script,              ~both_arms, ~expected,
  "01_clean_data",      FALSE,      "minutes",
  "02_define_sample",   FALSE,      "minutes",
  "03_describe_sample", FALSE,      "some minutes",
  "04_validate_survey", FALSE,      "some minutes, most of them for its permutations",
  "05_model_free",      FALSE,      "some minutes, most of them for its bootstrap",
  "06_estimate_models", TRUE,       expected_06,
  "07_house_effects",   FALSE,      "minutes",
  "08_heterogeneity",   FALSE,      "minutes",
  "09_explained",       FALSE,      paste("about 30 minutes where its effects load; about 5 hours",
                                          "where Model 2 or its jackknife changed, as its",
                                          "effects are then computed again (its log is silent",
                                          "for hours after \"now the effects\")"),
  "10_build_deck",      FALSE,      "about a minute",
  "test_note_length",   FALSE,      "seconds",
  "11_replicate_draws", FALSE,      expected_11,
  "check_results",      FALSE,      "about three minutes",
  "12_report_numbers",  FALSE,      "about two minutes, most of them for LaTeX"
)
# The scripts that no result of the paper rests on: where one fails, the run
# goes on and stops at its end, naming its log
LATE_SCRIPTS <- c("test_note_length", "11_replicate_draws", "12_report_numbers")

# 2. Where to start ---------------------------------------------------------------
# commandArgs(trailingOnly = TRUE): what follows the script's name on the
# command line
arguments <- commandArgs(trailingOnly = TRUE)
first <- 1
if (length(arguments) > 0) {
  # startsWith(): whether each name starts with the text given
  first <- which(startsWith(steps$script, arguments[1]))
  if (length(first) != 1) {
    stop("\"", arguments[1], "\" is the start of ", length(first), " scripts' names; give ",
         "the start of one of: ", paste(steps$script, collapse = ", "))
  }
}
steps <- steps[first:nrow(steps), ]

# 3. Running a script ---------------------------------------------------------------
# Rscript of the R that runs this script; R.home("bin"): its folder
rscript <- file.path(R.home("bin"), "Rscript")
# R sessions per script: EES_N_WORKERS where it is set before the run, for every
# script; otherwise 4, or the cores if fewer. In the final run with importance
# sampling, where EES_N_WORKERS is not set, 06 and 11 take the numbers of
# SESSIONS_IMPORTANCE (section 1), so that both arms fit in the free memory
# (the rule of 28.4).
workers_given <- Sys.getenv("EES_N_WORKERS") != ""
if (!workers_given) {
  Sys.setenv(EES_N_WORKERS = as.character(min(4, parallel::detectCores())))
}
sessions_06 <- c(fw = Sys.getenv("EES_N_WORKERS"), nofw = Sys.getenv("EES_N_WORKERS"))
sessions_11 <- Sys.getenv("EES_N_WORKERS")
if (IMPORTANCE_FINAL && !workers_given) {
  sessions_06 <- SESSIONS_IMPORTANCE$sessions_06
  sessions_11 <- SESSIONS_IMPORTANCE$sessions_11
}
# Two R sessions that start at the same moment, as the two arms of 06 do, can
# wait on each other at renv's lock without end unless renv's sandbox is off
# (README, "How to run"); the scripts inherit the setting
if (Sys.getenv("RENV_CONFIG_SANDBOX_ENABLED") == "") {
  Sys.setenv(RENV_CONFIG_SANDBOX_ENABLED = "FALSE")
}
dir.create(LOGS_DIR, recursive = TRUE, showWarnings = FALSE)

#' Runs one script of R_paper/ in a new R session, from the project root, with
#' everything it prints in its log
#'
#' @param script    the script's name without ".R"; a test (test_*) is in
#'                  R_paper/tests/
#' @param arguments what follows it on the command line ("fw" for 06)
#' @param log_file  the log
#' @return the exit status: 0 where the script ran to its end
run_script <- function(script, arguments, log_file) {
  folder <- "R_paper"
  if (startsWith(script, "test_")) {
    folder <- file.path("R_paper", "tests")
  }
  # system2(): runs a program and waits for it; with stdout and stderr the same
  # file, both go into it
  system2(rscript, c(file.path(folder, paste0(script, ".R")), arguments),
          stdout = log_file, stderr = log_file)
}

#' A script in one arm (06), with the arm's R sessions; for the R sessions that
#' run the arms side by side, or one after the other in this session. The
#' script inherits EES_N_WORKERS from the session that starts it.
#'
#' @param arm      "fw" or "nofw"
#' @param script   the script's name without ".R"
#' @param sessions by arm, the R sessions of the script (EES_N_WORKERS)
#' @return the exit status
run_arm <- function(arm, script, sessions) {
  workers_before <- Sys.getenv("EES_N_WORKERS")
  Sys.setenv(EES_N_WORKERS = sessions[[arm]])
  status <- run_script(script, arm, file.path(LOGS_DIR, paste0(script, "_", arm, ".log")))
  Sys.setenv(EES_N_WORKERS = workers_before)
  status
}

# 4. The run ----------------------------------------------------------------------
# sink(split = TRUE): what this script prints goes to the window and, added at
# the end of the file, to run_all.log; setup.R has printed where the data and
# the output are
sink(file.path(LOGS_DIR, "run_all.log"), append = TRUE, split = TRUE)
sessions_text <- Sys.getenv("EES_N_WORKERS")
if (IMPORTANCE_FINAL && !workers_given) {
  sessions_text <- paste0(sessions_text, "; 06 ", paste("in arm", ARMS, "on", sessions_06[ARMS],
                                                        collapse = " and "),
                          if (SESSIONS_IMPORTANCE$side_by_side_06) ", side by side"
                          else ", one arm after the other",
                          "; 11 on ", sessions_11)
}
cat("\n", format(Sys.time(), "%Y-%m-%d %H:%M"), " run_all.R from ", steps$script[1],
    "\nLogs: ", LOGS_DIR, "\nR sessions per script: ", sessions_text, "\n\n", sep = "")
start_all <- Sys.time()
late_failures <- character(0)
for (k in seq_len(nrow(steps))) {
  script <- steps$script[k]
  # The report describes the final run with importance sampling, so 12 runs
  # only there
  if (script == "12_report_numbers" && !IMPORTANCE_FINAL) {
    cat(format(Sys.time(), "%H:%M"), " ", script, " skipped: it runs only in the final run ",
        "with importance sampling (EES_IMPORTANCE = 1)\n", sep = "")
    next
  }
  cat(format(Sys.time(), "%H:%M"), " ", script, " (on the real data: ", steps$expected[k],
      ")\n", sep = "")
  start_step <- Sys.time()
  failure <- ""
  if (steps$both_arms[k]) {
    # The two arms side by side, each in an R session that starts the script
    # and waits for it; parLapply() returns once both are done. In the final
    # run with importance sampling, where both arms side by side would not fit
    # in the memory, one after the other, arm fw first, and both run even if
    # the first fails, as side by side.
    if (!IMPORTANCE_FINAL || workers_given || SESSIONS_IMPORTANCE$side_by_side_06) {
      cluster <- parallel::makeCluster(length(ARMS), rscript_args = "--vanilla")
      parallel::clusterExport(cluster, c("rscript", "run_script", "LOGS_DIR"))
      status <- unlist(parallel::parLapply(cluster, ARMS, run_arm, script = script,
                                           sessions = sessions_06))
      parallel::stopCluster(cluster)
    } else {
      status <- c()
      for (arm in ARMS) {
        status[arm] <- run_arm(arm, script, sessions_06)
      }
    }
    failed <- ARMS[status != 0]
    if (length(failed) > 0) {
      failure <- paste0(script, " failed in ", paste("arm", failed, collapse = " and "), ": see ",
                        paste(file.path(LOGS_DIR, paste0(script, "_", failed, ".log")),
                              collapse = " and "))
    }
  } else {
    # The pilot of importance sampling writes logs of its own, so that the logs
    # of the check of the draws on the plain draws, with the peak memory of
    # each R session, stay (the review of 8 December)
    log_name <- script
    if (IMPORTANCE_PILOT && script %in% c("11_replicate_draws", "check_results")) {
      log_name <- paste0(script, "_importance")
    }
    log_file <- file.path(LOGS_DIR, paste0(log_name, ".log"))
    # 11 with its own R sessions, which the final run with importance sampling
    # sets for memory; the variable is set back after it
    workers_before <- Sys.getenv("EES_N_WORKERS")
    if (script == "11_replicate_draws") {
      Sys.setenv(EES_N_WORKERS = sessions_11)
    }
    status <- run_script(script, character(0), log_file)
    Sys.setenv(EES_N_WORKERS = workers_before)
    if (status != 0) {
      failure <- paste0(script, " failed: see ", log_file)
    }
  }
  # The failure is printed first, so that run_all.log keeps it too. Where the
  # test of the notes, 11 or 12 failed, the run goes on, and stops at its end
  # (the header).
  if (failure != "") {
    cat(format(Sys.time(), "%H:%M"), " ", failure, "\n", sep = "")
    if (!script %in% LATE_SCRIPTS) {
      stop(failure)
    }
    late_failures <- c(late_failures, failure)
    if (k < nrow(steps)) {
      cat("      the run goes on, and stops at its end\n")
    }
    next
  }
  # difftime(): the time between two moments, in the units asked
  cat("      done in ", round(as.numeric(difftime(Sys.time(), start_step, units = "mins")), 1),
      " minutes\n", sep = "")
}
minutes_all <- as.numeric(difftime(Sys.time(), start_all, units = "mins"))
took <- paste(round(minutes_all), "minutes")
if (minutes_all >= 60) {
  took <- paste(round(minutes_all / 60, 1), "hours")
}
if (length(late_failures) > 0) {
  cat(format(Sys.time(), "%H:%M"), " the run stops at its end, as ",
      paste(late_failures, collapse = "; and "), "\n", sep = "")
  stop(paste(late_failures, collapse = "; "))
}
cat(format(Sys.time(), "%H:%M"), " all done, in ", took, "\n", sep = "")
sink()
