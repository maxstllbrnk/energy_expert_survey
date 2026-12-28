################################################################################
# test_report_numbers.R — 12_report_numbers.R: every number and table that the
#                         report quotes is written, the report compiles with
#                         them, a few numbers agree with a count by hand, and
#                         no median over fewer than 10 experts is written
# Inputs : a synthetic final run with importance sampling, from 03 through 11
#          and its check file, and the run on the plain draws it started from
#          with its check of the draws (REPORT_PLAIN_RUN_DIR) and its pilot
#          (REPORT_PILOT_RUN_DIR, the same folder on the synthetic data);
#          the report's source in R_paper/docs/econometrics/
# Outputs: one line per check in the log; in the synthetic folder, the logs of
#          12 (test_report_numbers*.log) and a copy of the files 12 reads, with
#          planted cases (test_report_numbers_plant/); through 12, the report of
#          the run (REPORT_BUILD_DIR) and R_paper/docs/econometrics/synthetic/.
#          Stops at the end if a check failed.
# Checks : (1) On a copy, fewer than MIN_N experts planted behind a median of
#          the effective draws, (a) of the run's Model 2 in arm fw (its
#          results) and (b) of the run on the plain draws (its pilot's record):
#          12 stops, says why, and leaves no report_numbers.tex nor the report
#          of the earlier run that the copy holds. (c) Two cells that one
#          expert alone fills, a negative variance of the house, a failed
#          main_band, a comparison of the treatments of a blank that 09 left
#          out, two more rows of tab_explained_<arm> marked c and d,
#          beside those the run marks itself, and Model 2 of arm fw with twice
#          as many parameters as experts planted: 12
#          counts the first two, writes "not available" for the band, names
#          the comparison left out with its reason, lists
#          the marked rows, the one c with its coverage, says that Model 2 is
#          not above the bar on the experts per parameter, compiles the report
#          and ends with an error, as three values do not fit their sentences.
#          (d), run before (c): a spread.rds of 08
#          without the shares at the reference house: 12 stops before it
#          writes a number, and says why; and so for (d2), an explained.rds of
#          09 without Model 2's box at the median of the residual taste, as from
#          15 December to the morning of 23 December; and for (d3), an
#          explained.rds of 09 without the bar on the experts per parameter of
#          a fit on a subsample of the experts, as before 2026-12-25, or with
#          another bar than config.R's, or with a verdict on the comparison on
#          the experts without a blank that does not follow from the counts.
#          (e), run before (c): the replicates
#          planted as those of each run on 15,000 draws that Max kept, on 20
#          and on 28 December 2026, with one number planted so far above the
#          bar that the check asks for more than 20,000 draws and every other
#          number at a ratio of 0: 12 quotes his decision on that run and ends
#          without an error; with another commit in one arm (for the run of 28
#          December, that of the run of 20 December), the code of one arm not
#          as committed, other draws or other plain draws, it finds no
#          decision; nor with the number planted just above the bar (case 2)
#          or at 0 (case 1, stable).
#          (2) 12 on the run ends without an error; both reports compiled, both
#          PDFs written by this run; the full report's log has no "Report
#          warning" of a number or an exhibit, nor has the short report's; every
#          \rn{} and \rncase{} of the report's sections (comments left out) is
#          defined in report_numbers.tex, and every number defined there is quoted; every
#          \reportexhibit has its file; no value is empty or NA; the copies in
#          R_paper/docs/econometrics/synthetic/ are those of the run;
#          exhibits.csv records each table's script, time, commit and state of
#          the code, and the numbers' head that of 12.
#          (3) Numbers recomputed by hand from the data and the saved results:
#          the experts and answers of each arm, the share of answers naming the
#          heat pump, the pair of options that the fewest experts named both, the
#          tests of the attributes that reject after Holm (Holm's correction
#          computed here from the raw p-values), the rows of the check of the
#          draws that lie below the bar, the draws its rule asks for, and where
#          the reported estimate of each number above the bar lies among the
#          estimates of the check (Max, 2026-12-10 and 14), on the run and on
#          the plants (e2), (e5) and (e6), so that each case of the check is
#          counted by hand whatever the run's own check gives; the rows of the
#          coverage check of (a) with 09's own criterion and each method's
#          range; the sentence on the taste of arm fw that the check of 06
#          looks at, without "few"; the test of the heating at home in arm nofw
#          and its band; the fewest experts in effect behind a jackknife
#          variance; the band's change of the log price in standard errors;
#          and the experts without a blank and the stated prices outside the
#          bounds, counted here from the sample.
################################################################################
# Run from the project root, in a session with CLAUDECODE=1 and the variables
# of the synthetic final run with importance sampling, after its check file
# (about eight minutes):
#   Rscript R_paper/tests/test_report_numbers.R

source(file.path("R_paper", "setup.R"))
if (!USE_SYNTHETIC_DATA) {
  stop("R_paper/tests/test_report_numbers.R runs on synthetic data only")
}
if (!IMPORTANCE_FINAL) {
  stop("Set EES_FINAL_DRAWS and EES_IMPORTANCE = 1 as in the synthetic final run with ",
       "importance sampling: the test runs 12 on it")
}
synthetic_dir <- SECURE_DIR
rscript <- file.path(R.home("bin"), "Rscript")
report_source_dir <- file.path("R_paper", "docs", "econometrics")
failures <- character(0)
check <- function(label, passed) {
  passed <- isTRUE(passed)
  cat(if (passed) "PASS" else "FAIL", "|", label, "\n")
  if (!passed) {
    failures <<- c(failures, label)
  }
}

#' Runs 12 in an R session of its own, with the synthetic folder given, and
#' returns its exit status and what it printed
#'
#' @param secure_dir the synthetic folder 12 reads and writes (EES_SYNTHETIC_DIR)
#' @param log_file   the file of what 12 printed
#' @return list(status, log): the exit status and the lines of the log
run_12 <- function(secure_dir, log_file) {
  synthetic_before <- Sys.getenv("EES_SYNTHETIC_DIR")
  Sys.setenv(EES_SYNTHETIC_DIR = secure_dir)
  # system2(): runs a program and waits for it; with stdout and stderr the same
  # file, both go into it
  status <- system2(rscript, file.path("R_paper", "12_report_numbers.R"),
                    stdout = log_file, stderr = log_file)
  Sys.setenv(EES_SYNTHETIC_DIR = synthetic_before)
  list(status = status, log = readLines(log_file, warn = FALSE, encoding = "UTF-8"))
}

#' The numbers of a report_numbers.tex, by name
#'
#' @param file the file
#' @return named character vector
read_numbers <- function(file) {
  lines <- readLines(file, warn = FALSE, encoding = "UTF-8")
  lines <- lines[startsWith(lines, "\\setrn{")]
  # str_match(): the parts in parentheses of the pattern, one column each
  parts <- str_match(lines, "^\\\\setrn\\{([A-Za-z]+)\\}\\{(.*)\\}$")
  values <- parts[, 3]
  names(values) <- parts[, 2]
  values
}

# 1. A median over fewer than MIN_N experts is not written -----------------------
# The copy holds what 12 reads: the data, the run and the run on the plain
# draws (paths relative to the synthetic folder, as config.R makes them)
plant_dir <- file.path(synthetic_dir, "test_report_numbers_plant")
unlink(plant_dir, recursive = TRUE)
in_plant <- function(path) {
  file.path(plant_dir, substring(path, nchar(synthetic_dir) + 2))
}
for (folder in unique(c(CLEAN_DATA_DIR, REPORT_DIR, RUN_DIR, REPORT_PLAIN_RUN_DIR,
                        REPORT_PILOT_RUN_DIR))) {
  dir.create(dirname(in_plant(folder)), recursive = TRUE, showWarnings = FALSE)
  stopifnot(file.copy(folder, dirname(in_plant(folder)), recursive = TRUE))
}
# The copy holds the report of the run, which 12 must delete before it stops
plant_numbers_file <- in_plant(file.path(REPORT_BUILD_DIR, "report_numbers.tex"))
plant_pdf_file <- in_plant(file.path(REPORT_BUILD_DIR, "empirical_strategy.pdf"))
stopifnot(file.exists(plant_numbers_file), file.exists(plant_pdf_file))

# (a) The run's Model 2 in arm fw on 9 experts
results_file <- file.path(MODELS_DIR, "fw", "main", "results.rds")
planted <- readRDS(results_file)
planted$fit$n_experts <- MIN_N - 1
saveRDS(planted, in_plant(results_file))
plant_a <- run_12(plant_dir, file.path(synthetic_dir, "test_report_numbers_plant_a.log"))
check(paste("(1a) the run's Model 2 on 9 experts: 12 stops, and leaves no number or report",
            "of the earlier run"),
      plant_a$status != 0 && !file.exists(plant_numbers_file) && !file.exists(plant_pdf_file))
check("(1a) ... and says why",
      any(grepl("A median of the effective draws would rest on fewer than 10 experts",
                plant_a$log, fixed = TRUE)))
stopifnot(file.copy(results_file, in_plant(results_file), overwrite = TRUE))

# (b) The run on the plain draws: its record of Model 2 in arm fw at the
# reported maximum on 9 experts. 12 reads the check of the plain draws where
# it recorded the effective draws (11 does since 4141d5b, 2026-12-08, so a
# plain run made since, as that of paper_updated/), and else its pilot's (the
# run on 5,000 plain draws in paper/ was made before); the plant goes into the
# record 12 reads, and the test says which
pilot_file <- file.path(REPORT_PILOT_RUN_DIR, "models", "fw", "replicates_importance.rds")
plain_file <- file.path(REPORT_PLAIN_RUN_DIR, "models", "fw", "replicates.rds")
plain_effective <- readRDS(plain_file)$effective
plain_records <- !is.null(plain_effective) &&
  sum(plain_effective$fit == "main" & plain_effective$replicate == -1) == 1
read_file <- pilot_file
if (plain_records) {
  read_file <- plain_file
}
cat("\n(1b) 12 reads the effective draws of the plain draws from",
    if (plain_records) "the check of the plain draws" else "the pilot", "\n")
planted <- readRDS(read_file)
at_reported <- planted$effective$fit == "main" & planted$effective$replicate == -1
planted$effective$experts[at_reported] <- MIN_N - 1
saveRDS(planted, in_plant(read_file))
plant_b <- run_12(plant_dir, file.path(synthetic_dir, "test_report_numbers_plant_b.log"))
check("(1b) the plain run's Model 2 on 9 experts: 12 stops before it writes a number",
      plant_b$status != 0 && !file.exists(plant_numbers_file) && sum(at_reported) == 1)
check("(1b) ... and says why",
      any(grepl("A median of the effective draws would rest on fewer than 10 experts",
                plant_b$log, fixed = TRUE)))
stopifnot(file.copy(read_file, in_plant(read_file), overwrite = TRUE))

# (d) A spread.rds of 08 from before the shares at the reference house (Max,
# 2026-12-09), as 08 of a run on the earlier code writes it: 12 stops before
# it writes a number, and says why
spread_file <- file.path(RESULTS_DIR, "spread.rds")
planted <- readRDS(spread_file)
planted$measures <- planted$measures %>%
  filter(!str_ends(measure, "_reference"))
saveRDS(planted, in_plant(spread_file))
plant_d <- run_12(plant_dir, file.path(synthetic_dir, "test_report_numbers_plant_d.log"))
check("(1d) an 08 from before the shares at the reference house: 12 stops before it writes a number",
      plant_d$status != 0 && !file.exists(plant_numbers_file))
check("(1d) ... and says why",
      any(grepl("spread.rds has no shares at the reference house", plant_d$log, fixed = TRUE)))
stopifnot(file.copy(spread_file, in_plant(spread_file), overwrite = TRUE))

# (d2) An explained.rds of 09 from 15 December to the morning of 23 December,
# without Model 2's box with the residual taste at its median (Max,
# 2026-12-23; from 15 to 22 December it also held the correction of the
# predicted shift): 12 stops before it writes a number, and says why
explained_file <- file.path(RESULTS_DIR, "explained.rds")
planted <- readRDS(explained_file)
stopifnot(any(str_starts(planted$expert_spread$measure, "median_")))
planted$expert_spread <- planted$expert_spread %>%
  filter(!str_starts(measure, "median_"))
saveRDS(planted, in_plant(explained_file))
plant_d2 <- run_12(plant_dir, file.path(synthetic_dir, "test_report_numbers_plant_d2.log"))
check("(1d2) a 09 without the box at the median: 12 stops before it writes a number",
      plant_d2$status != 0 && !file.exists(plant_numbers_file))
check("(1d2) ... and says why",
      any(grepl("no box of Model 2 with the residual taste at its median", plant_d2$log,
                fixed = TRUE)))
stopifnot(file.copy(explained_file, in_plant(explained_file), overwrite = TRUE))

# (d3) An explained.rds of 09 from before 2026-12-25, which does not judge the
# fits on the experts without a blank by the bar on the experts per parameter
# (MIN_EXPERTS_PER_PARAMETER in config.R), so that its table shows their column
# unjudged; and one judged by another bar: 12 stops before it writes a number,
# and says why, with the bar it found
planted <- readRDS(explained_file)
stopifnot(identical(planted$robustness$min_experts_per_parameter, MIN_EXPERTS_PER_PARAMETER))
planted$robustness$min_experts_per_parameter <- NULL
saveRDS(planted, in_plant(explained_file))
plant_d3 <- run_12(plant_dir, file.path(synthetic_dir, "test_report_numbers_plant_d3.log"))
check("(1d3) a 09 without the bar on the experts per parameter: 12 stops before it writes a number",
      plant_d3$status != 0 && !file.exists(plant_numbers_file))
check("(1d3) ... and says why",
      any(grepl("experts per parameter (its bar: none): run 09 of the code since 2026-12-25 again",
                plant_d3$log, fixed = TRUE)))
planted$robustness$min_experts_per_parameter <- MIN_EXPERTS_PER_PARAMETER + 1
saveRDS(planted, in_plant(explained_file))
plant_d3 <- run_12(plant_dir, file.path(synthetic_dir, "test_report_numbers_plant_d3b.log"))
check("(1d3) a 09 that judged by another bar: 12 stops before it writes a number, and names the bar",
      plant_d3$status != 0 && !file.exists(plant_numbers_file) &&
        any(grepl(paste0("(its bar: ", MIN_EXPERTS_PER_PARAMETER + 1, ")"), plant_d3$log,
                  fixed = TRUE)))
# And one whose verdict on the comparison on the experts without a blank in arm
# fw does not follow from the counts: 12 stops, as it checks the verdict by hand
planted$robustness$min_experts_per_parameter <- MIN_EXPERTS_PER_PARAMETER
flipped <- planted$robustness$fits$arm == "fw" &
  planted$robustness$fits$comparison == "complete_cases"
stopifnot(sum(flipped) == 1)
planted$robustness$fits$shown[flipped] <- !planted$robustness$fits$shown[flipped]
saveRDS(planted, in_plant(explained_file))
plant_d3 <- run_12(plant_dir, file.path(synthetic_dir, "test_report_numbers_plant_d3c.log"))
check("(1d3) a 09 whose verdict does not follow from the counts: 12 stops before it writes a number",
      plant_d3$status != 0 && !file.exists(plant_numbers_file) &&
        any(grepl("Whether tab_blank_robustness shows complete_cases in arm fw does not follow",
                  plant_d3$log, fixed = TRUE)))
stopifnot(file.copy(explained_file, in_plant(explained_file), overwrite = TRUE))

# (e) Max's decision to keep a run whose check asks for more than 20,000
# draws holds for that run alone (KEPT_RUNS in 12): the replicates of both arms
# planted as those of a run he kept, on 20 December 2026 (15,000 draws, 5,000
# plain, the commit 8160e25, as committed) and on 28 December 2026 (the same
# draws, the commit ccced9d). The plants do not rest on how the run's own
# check came out (the synthetic run of 24 December 2026 was stable, those
# before it were not): every replicate of every number is set to its reported
# estimate, and the replicates of one number, share (a) of an option of arm
# fw, Model 2 against Model 1, are spread around it at a planted ratio. At a
# ratio of 0.3 the rule asks for 135,000 draws: (e1) and (e7) 12 finds the
# decision on that run, case 4, quotes its date and ends without an error.
# Each part of each key changed on its own finds no decision, case 3 and "--"
# (on the real data 12 would end with an error): (e2) and (e8) another commit
# in arm nofw, for the run of 28 December that of the run of 20 December, so
# that two decisions do not make one; (e3) and (e9) the code not as committed
# in arm nofw; (e4) and (e10) other plain draws; (e11) and (e12) other draws,
# 12,000, at which the rule asks for 108,000. With the key of the run of 20
# December, (e5) a ratio of 0.11, at which the rule asks for 18,150 draws, is
# case 2, and (e6) a ratio of 0 is case 1, the stable run; neither quotes his
# decision, which is on a run above the limit. Section 3 compares the numbers
# of (e2), (e5) and (e6) with a count by hand.
# The number whose replicates the plants spread, with its jackknife standard
# error (draw_sd of 09), which the check of the draws divides by
planted_number <- readRDS(file.path(RESULTS_DIR, "explained.rds"))$explained %>%
  filter(arm == "fw", comparison == "house_main", measure == "share_residual",
         technology_2 == REFERENCE_OPTION)
planted_number <- planted_number[1, ]
stopifnot(is.finite(planted_number$draw_sd), planted_number$draw_sd > 0)
#' The copy's replicates of both arms as those of a run of the draws given,
#' with every number at a ratio of 0 but the planted one
#'
#' @param commit_fw   the commit of the code that wrote arm fw's
#' @param commit_nofw the commit of the code that wrote arm nofw's
#' @param clean_nofw  whether arm nofw's code was as committed
#' @param draws       the draws of both arms
#' @param plain       the plain draws of both arms
#' @param ratio       the ratio of the planted number: the standard deviation of
#'                    its estimates over its jackknife standard error
#' @return the replicates as planted, by arm
plant_kept_run <- function(commit_fw, commit_nofw, clean_nofw, draws, plain, ratio) {
  commits <- c(fw = commit_fw, nofw = commit_nofw)
  clean <- c(fw = TRUE, nofw = clean_nofw)
  planted_arms <- list()
  for (arm_code in ARMS) {
    replicates_file <- file.path(MODELS_DIR, arm_code, "replicates.rds")
    planted <- readRDS(replicates_file)
    planted$n_draws <- draws
    planted$n_draws_plain <- plain
    planted$code_state$git_commit <- commits[[arm_code]]
    planted$code_state$git_clean <- clean[[arm_code]]
    # Every replicate at the reported estimate of its number (replicate 0), so
    # that its ratio is 0; a replicate without an estimate stays without one
    reported <- planted$measures %>%
      filter(replicate == 0) %>%
      select(fit, measure, technology_1, technology_2, reported = value)
    planted$measures <- planted$measures %>%
      left_join(reported, by = c("fit", "measure", "technology_1", "technology_2"),
                relationship = "many-to-one") %>%
      mutate(value = if_else(is.na(value), value, reported)) %>%
      select(-reported)
    # The planted number, in arm fw: two replicates below the reported estimate
    # and the others above it, so that it is the third lowest; scaled so that
    # the standard deviation of all its estimates, the reported one included,
    # is the ratio times its standard error
    if (arm_code == "fw") {
      of_number <- planted$measures$fit == "house_main" &
        planted$measures$measure == "share (a)" &
        planted$measures$technology_1 == planted_number$technology_1 &
        planted$measures$technology_2 == REFERENCE_OPTION &
        planted$measures$replicate > 0
      stopifnot(sum(of_number) >= 3, !anyNA(planted$measures$value[of_number]))
      steps <- seq_len(sum(of_number)) - 2.5
      planted$measures$value[of_number] <- planted$measures$value[of_number] +
        steps * ratio * planted_number$draw_sd / sd(c(0, steps))
    }
    saveRDS(planted, in_plant(replicates_file))
    planted_arms[[arm_code]] <- planted
  }
  planted_arms
}
kept_plants <- tribble(
  ~plant, ~commit_fw, ~commit_nofw, ~clean_nofw, ~draws, ~plain, ~ratio, ~case, ~date,
  "e1",   "8160e25",  "8160e25",    TRUE,        15000,  5000,   0.3,    "4",   "20 December 2026",
  "e2",   "8160e25",  "1234567",    TRUE,        15000,  5000,   0.3,    "3",   "--",
  "e3",   "8160e25",  "8160e25",    FALSE,       15000,  5000,   0.3,    "3",   "--",
  "e4",   "8160e25",  "8160e25",    TRUE,        15000,  4000,   0.3,    "3",   "--",
  "e5",   "8160e25",  "8160e25",    TRUE,        15000,  5000,   0.11,   "2",   "--",
  "e6",   "8160e25",  "8160e25",    TRUE,        15000,  5000,   0,      "1",   "--",
  "e7",   "ccced9d",  "ccced9d",    TRUE,        15000,  5000,   0.3,    "4",   "28 December 2026",
  "e8",   "ccced9d",  "8160e25",    TRUE,        15000,  5000,   0.3,    "3",   "--",
  "e9",   "ccced9d",  "ccced9d",    FALSE,       15000,  5000,   0.3,    "3",   "--",
  "e10",  "ccced9d",  "ccced9d",    TRUE,        15000,  4000,   0.3,    "3",   "--",
  "e11",  "8160e25",  "8160e25",    TRUE,        12000,  5000,   0.3,    "3",   "--",
  "e12",  "ccced9d",  "ccced9d",    TRUE,        12000,  5000,   0.3,    "3",   "--"
)
kept_labels <- c(e1 = "the run Max kept on 20 December 2026: case 4, his decision, no error",
                 e2 = "another commit in arm nofw: case 3 and no decision",
                 e3 = "the code of arm nofw not as committed: case 3 and no decision",
                 e4 = "other plain draws: case 3 and no decision",
                 e5 = paste("the run Max kept, its check asking for at most 20,000 draws:",
                            "case 2 and no decision"),
                 e6 = "the run Max kept, its check stable: case 1 and no decision",
                 e7 = "the run Max kept on 28 December 2026: case 4, his decision, no error",
                 e8 = paste("the run of 28 December with arm nofw's commit that of the run of",
                            "20 December: case 3 and no decision"),
                 e9 = paste("the run of 28 December with the code of arm nofw not as committed:",
                            "case 3 and no decision"),
                 e10 = "the run of 28 December with other plain draws: case 3 and no decision",
                 e11 = "the run of 20 December with other draws: case 3 and no decision",
                 e12 = "the run of 28 December with other draws: case 3 and no decision")
# The numbers 12 wrote on each plant and the replicates it read, for section 3
kept_numbers <- list()
kept_replicates <- list()
for (k in seq_len(nrow(kept_plants))) {
  plant_name <- kept_plants$plant[k]
  kept_replicates[[plant_name]] <- plant_kept_run(kept_plants$commit_fw[k],
                                                  kept_plants$commit_nofw[k],
                                                  kept_plants$clean_nofw[k],
                                                  kept_plants$draws[k], kept_plants$plain[k],
                                                  kept_plants$ratio[k])
  plant_e <- run_12(plant_dir, file.path(synthetic_dir, paste0("test_report_numbers_plant_",
                                                               plant_name, ".log")))
  numbers_e <- c()
  if (file.exists(plant_numbers_file)) {
    numbers_e <- read_numbers(plant_numbers_file)
  }
  kept_numbers[[plant_name]] <- numbers_e
  check(paste0("(1", plant_name, ") ", kept_labels[[plant_name]]),
        plant_e$status == 0 &&
          identical(unname(numbers_e[c("ReplicateCase", "ReplicateKeptDate")]),
                    c(kept_plants$case[k], kept_plants$date[k])))
}
for (arm_code in ARMS) {
  replicates_file <- file.path(MODELS_DIR, arm_code, "replicates.rds")
  stopifnot(file.copy(replicates_file, in_plant(replicates_file), overwrite = TRUE))
}

# (c) Counts that are 0 on the synthetic data, and a value that does not fit
# its sentence: two cells of arm fw that one expert alone fills, a negative
# variance of the house in Model 1, main_band of arm nofw failed, and the
# comparison on the complete cases of arm nofw left out by 09 (Max, 2026-12-24).
# 12 must count them, write "not available", name the comparison left out,
# compile the report, and end with an error.
cells_file <- file.path(MODELS_DIR, "fw", "cells.rds")
planted <- readRDS(cells_file)
planted$experts_choosing[1:2] <- 1
saveRDS(planted, in_plant(cells_file))
spread_file <- file.path(RESULTS_DIR, "spread.rds")
planted <- readRDS(spread_file)
negative <- which(planted$measures$model == "house" & planted$measures$measure == "var_house" &
                    planted$measures$technology_2 == REFERENCE_OPTION)[1]
planted$measures$estimate[negative] <- -0.01
saveRDS(planted, in_plant(spread_file))
band_file <- file.path(MODELS_DIR, "nofw", "main_band", "band.rds")
planted <- readRDS(band_file)
planted$error <- "an error planted by the test"
saveRDS(planted, in_plant(band_file))
# Two more rows of tab_explained_<arm> marked: one c, with a coverage of 87.3%,
# one d (the list of the marked rows, which left 09's notes with the short
# notes, Max, 2026-12-09). The run may mark rows of its own (run B of 14
# December marks seven c), so the plant takes two rows it does not mark, and
# the counts below are those of the run plus the two. A row with both marks is
# written "(c, coverage x; d)" (the synthetic run of 24 December 2026 has nine),
# so the entries of the list are counted by the parenthesis that closes each,
# and the run's own c with 87.3% with or without a d.
explained_file <- file.path(RESULTS_DIR, "explained.rds")
planted <- readRDS(explained_file)
#' The rows that the tables of 09 show with an interval and that are marked c
#' or d, as 12 counts them (section 6 (c) of 12)
#'
#' @param explained explained.rds
#' @return the marked rows of explained$explained
marked_rows <- function(explained) {
  explained$explained %>%
    filter((comparison %in% c("house_main", "house_facts") &
              measure %in% c("share_residual", "noise_part", "share_adjusted") &
              technology_2 == REFERENCE_OPTION) |
             (comparison == "house_main" &
                measure %in% c("share_residual", "share_adjusted", "share_within")) |
             (comparison == "without_yd" & measure == "share_adjusted" &
                technology_2 == REFERENCE_OPTION)) %>%
    filter(low_coverage %in% TRUE | one_sided %in% TRUE)
}
marked_before <- marked_rows(planted)
shown_rows <- which(planted$explained$comparison == "house_main" &
                      planted$explained$measure == "share_adjusted" &
                      planted$explained$technology_2 == REFERENCE_OPTION &
                      is.finite(planted$explained$ci_low) &
                      !(planted$explained$low_coverage %in% TRUE) &
                      !(planted$explained$one_sided %in% TRUE))
stopifnot(length(shown_rows) >= 2)
planted$explained$low_coverage[shown_rows[1]] <- TRUE
planted$explained$coverage[shown_rows[1]] <- 0.873
planted$explained$one_sided[shown_rows[2]] <- TRUE
# The comparison on the complete cases of arm nofw, as 09 leaves one out: no
# row of its fits, and its reason
stopifnot(sum(planted$robustness$fits$arm == "nofw" &
                planted$robustness$fits$comparison == "complete_cases") == 1,
          length(planted$robustness$problems) == 0)
planted$robustness$fits <- planted$robustness$fits %>%
  filter(!(arm == "nofw" & comparison == "complete_cases"))
planted$robustness$problems["nofw complete_cases"] <- "a reason planted by the test"
# Model 2 of arm fw with twice as many parameters as experts, so that its
# experts per parameter, 0.50, lie below the bar for a fit on a subsample: the
# text's reason for the bar no longer holds. Model 2 on the experts without a
# blank has the same parameters (09 saves them as those of the larger fit),
# and its column is then below the bar too
main_fw <- readRDS(results_file)
parameters_planted <- 2 * main_fw$fit$n_experts
stopifnot(main_fw$fit$n_experts / main_fw$fit$n_parameters > MIN_EXPERTS_PER_PARAMETER,
          0.5 <= MIN_EXPERTS_PER_PARAMETER)
main_fw$fit$n_parameters <- parameters_planted
saveRDS(main_fw, in_plant(results_file))
complete_fw <- planted$robustness$fits$arm == "fw" &
  planted$robustness$fits$comparison == "complete_cases"
stopifnot(sum(complete_fw) == 1)
planted$robustness$fits$parameters_larger[complete_fw] <- parameters_planted
planted$robustness$fits$shown[complete_fw] <-
  planted$robustness$fits$experts[complete_fw] / parameters_planted >=
  MIN_EXPERTS_PER_PARAMETER
saveRDS(planted, in_plant(explained_file))
marked_after <- marked_rows(planted)
plant_c <- run_12(plant_dir, file.path(synthetic_dir, "test_report_numbers_plant_c.log"))
numbers_c <- c()
if (file.exists(plant_numbers_file)) {
  numbers_c <- read_numbers(plant_numbers_file)
}
check("(1c) two cells that one expert alone fills: AloneCells is 2",
      identical(unname(numbers_c["AloneCells"]), "2"))
check("(1c) one negative variance of the house: HouseVarianceNegative is 1 of 9",
      identical(unname(numbers_c["HouseVarianceNegative"]), "1 of 9"))
check("(1c) main_band failed in arm nofw: its numbers are not available",
      identical(unname(numbers_c[c("LogPriceBandNofw", "BandBlanksNofw")]),
                c("not available", "not available")))
marked_list <- unname(numbers_c["ShareRowsMarkedList"])
# The run's own marks with 87.3% and d, so that the plant's are counted apart
own_coverage <- sum(marked_before$low_coverage %in% TRUE &
                      fmt_pct(marked_before$coverage) == "87.3\\%")
own_one_sided <- sum(marked_before$one_sided %in% TRUE)
own_less_noise <- sum(marked_before$measure == "share_adjusted")
check(paste0("(1c) two rows marked beside the run's ", nrow(marked_before), ": ShareRowsMarked ",
             "counts them, and the list names one more c with its coverage and one more d"),
      nrow(marked_after) == nrow(marked_before) + 2 &&
        identical(unname(numbers_c["ShareRowsMarked"]), fmt_int(nrow(marked_after))) &&
        !is.na(marked_list) &&
        length(strsplit(marked_list, "); ", fixed = TRUE)[[1]]) == nrow(marked_after) &&
        str_count(marked_list, fixed("(c, coverage 87.3\\%")) == own_coverage + 1 &&
        # a d alone, "(d)", or after a c, "; d)"
        str_count(marked_list, fixed("(d)")) + str_count(marked_list, fixed("; d)")) ==
          own_one_sided + 1 &&
        str_count(marked_list, fixed("(a) less noise")) == own_less_noise + 2)
check("(1c) the comparison on the complete cases left out in arm nofw: 12 names it and its reason",
      any(grepl(paste("tab_blank_robustness has no numbers of complete_cases in arm nofw:",
                      "a reason planted by the test"), plant_c$log, fixed = TRUE)))
check("(1c) Model 2 of arm fw planted at 0.50 experts per parameter: 12 says it is not above the bar",
      identical(unname(numbers_c["MainPerParameterMin"]), "0.50") &&
        any(grepl(paste0("Model 2 has 0.50 experts per parameter in one group, not more than ",
                         "the bar of ", MIN_EXPERTS_PER_PARAMETER), plant_c$log, fixed = TRUE)))
check("(1c) ... and 12 compiles the report, then ends with an error that says why",
      plant_c$status != 0 && file.exists(plant_pdf_file) &&
        any(grepl("3 value(s) do not fit the sentence of the report", plant_c$log, fixed = TRUE)))
unlink(plant_dir, recursive = TRUE)

# 2. 12 on the run, and the report it compiles ----------------------------------
start_time <- Sys.time()
run <- run_12(synthetic_dir, file.path(synthetic_dir, "test_report_numbers.log"))
check("(2) 12 ends without an error", run$status == 0)
check("(2) both reports compiled",
      any(run$log == "The full report: compiled") && any(run$log == "The short report: compiled"))
pdf_files <- file.path(REPORT_BUILD_DIR, c("empirical_strategy.pdf",
                                           "empirical_strategy_short.pdf"))
check("(2) both PDFs written by this run",
      all(file.exists(pdf_files)) && all(file.mtime(pdf_files) >= start_time))
for (job in c("empirical_strategy", "empirical_strategy_short")) {
  log_lines <- readLines(file.path(REPORT_BUILD_DIR, paste0(job, ".log")), warn = FALSE)
  # grepl(useBytes = TRUE): pdflatex's log need not be valid UTF-8
  missing <- grepl("Report warning: the (number|exhibit)", log_lines, useBytes = TRUE)
  check(paste0("(2) ", job, ".log: no number or exhibit missing"),
        length(log_lines) > 0 && !any(missing))
}

numbers <- read_numbers(file.path(REPORT_BUILD_DIR, "report_numbers.tex"))
# Every \rn{} of the sections, comments left out: a % not after a backslash
# starts one
section_files <- list.files(file.path(report_source_dir, "sections"), pattern = "\\.tex$",
                            full.names = TRUE)
quoted <- character(0)
exhibit_ids <- character(0)
for (section_file in section_files) {
  lines <- readLines(section_file, warn = FALSE, encoding = "UTF-8")
  lines <- sub("(^|[^\\\\])%.*$", "\\1", lines)
  quoted <- c(quoted, str_match_all(paste(lines, collapse = "\n"),
                                    "\\\\rn(?:case)?\\{([A-Za-z]+)\\}")[[1]][, 2])
  # The id, the second argument of \reportexhibit, may follow a line break
  exhibit_ids <- c(exhibit_ids, str_match_all(paste(lines, collapse = " "),
                                              "\\\\reportexhibit\\{[^}]*\\}\\s*\\{([^}]*)\\}")[[1]][, 2])
}
quoted <- unique(quoted)
check(paste0("(2) every number the sections quote is defined (", length(quoted), ")"),
      length(quoted) > 0 && all(quoted %in% names(numbers)))
if (!all(quoted %in% names(numbers))) {
  cat("     not defined:", setdiff(quoted, names(numbers)), "\n")
}
# The numbers that only the paper quotes, by exact name (Max, 2026-12-24): the
# parts of ThinTasteSentence for section 4. paper/ is outside git, so the test
# does not read it; check (3) ties these numbers to the sentence.
PAPER_ONLY_NUMBERS <- c("ThinExperts", "ThinLeftOut", "ThinCarriedShare",
                        "ThinEffectiveVariance", "ThinEffectiveElement",
                        "ThinVarianceMove", "ThinVarianceVerb", "ThinVarianceMoveSize",
                        "ThinElementMove", "ThinElementVerb", "ThinElementMoveSize")
check(paste0("(2) every number defined is quoted (", length(numbers), "), or is one of the ",
             length(PAPER_ONLY_NUMBERS), " that only the paper quotes, each defined"),
      all(names(numbers) %in% c(quoted, PAPER_ONLY_NUMBERS)) &&
        all(PAPER_ONLY_NUMBERS %in% names(numbers)))
if (!all(names(numbers) %in% c(quoted, PAPER_ONLY_NUMBERS))) {
  cat("     not quoted:", setdiff(names(numbers), c(quoted, PAPER_ONLY_NUMBERS)), "\n")
}
check("(2) no number is empty, NA or not computed",
      !any(numbers == "" | grepl("NA|not computed|not available", numbers)))
exhibit_ids <- unique(exhibit_ids)
check(paste0("(2) every \\reportexhibit has its file (", paste(exhibit_ids, collapse = ", "), ")"),
      length(exhibit_ids) > 0 &&
        all(file.exists(file.path(REPORT_BUILD_DIR, "exhibits", paste0(exhibit_ids, ".tex")))))
# tools::md5sum(): a checksum of each file's content
synthetic_files <- c("report_numbers.tex", file.path("exhibits", paste0(exhibit_ids, ".tex")))
same <- tools::md5sum(file.path(report_source_dir, "synthetic", synthetic_files)) ==
  tools::md5sum(file.path(REPORT_BUILD_DIR, synthetic_files))
check("(2) the copies in docs/econometrics/synthetic/ are the run's", all(same %in% TRUE))
# The state of the code of each table, and of 12 in the head of the numbers
report_exhibits <- read_csv(file.path(REPORT_BUILD_DIR, "exhibits.csv"), show_col_types = FALSE,
                            col_types = cols(.default = col_character()))
number_head <- readLines(file.path(REPORT_BUILD_DIR, "report_numbers.tex"), n = 1)
check("(2) exhibits.csv: each table with its script, time, commit and state of the code",
      setequal(report_exhibits$id, exhibit_ids) &&
        !anyNA(report_exhibits[c("script", "written", "commit", "code")]) &&
        str_detect(number_head, "commit [0-9a-f]+, code (as committed|changed|unknown)"))

# 3. Numbers by hand ------------------------------------------------------------
answers <- readRDS(file.path(CLEAN_DATA_DIR, "answers.rds"))
sample_data <- readRDS(file.path(CLEAN_DATA_DIR, "sample.rds"))
for (arm_code in ARMS) {
  arm_suffix <- str_to_title(arm_code)
  answers_arm <- answers %>%
    filter(arm == arm_code)
  check(paste0("(3) NExperts", arm_suffix, ": the sample's experts of the arm"),
        numbers[[paste0("NExperts", arm_suffix)]] == fmt_int(sum(sample_data$arm == arm_code)))
  check(paste0("(3) NAnswers", arm_suffix, ": the answers of the arm"),
        numbers[[paste0("NAnswers", arm_suffix)]] == fmt_int(nrow(answers_arm)))
  check(paste0("(3) ShareHeatPump", arm_suffix, ": the share of answers naming the heat pump"),
        numbers[[paste0("ShareHeatPump", arm_suffix)]] ==
          formatC(100 * mean(answers_arm$option == REFERENCE_OPTION), format = "f", digits = 1))
  # Each pair of options other than the heat pump: the experts who named both
  options_arm <- setdiff(sort(unique(answers_arm$option)), REFERENCE_OPTION)
  both_counts <- c()
  for (i in seq_along(options_arm)) {
    for (j in seq_along(options_arm)) {
      if (j <= i) {
        next
      }
      named_first <- unique(answers_arm$resp_uid[answers_arm$option == options_arm[i]])
      named_second <- unique(answers_arm$resp_uid[answers_arm$option == options_arm[j]])
      both_counts[paste(options_arm[i], options_arm[j], sep = " | ")] <-
        length(intersect(named_first, named_second))
    }
  }
  fewest <- names(both_counts)[both_counts == min(both_counts)]
  fewest_options <- strsplit(fewest[1], " | ", fixed = TRUE)[[1]]
  label <- numbers[[paste0("PairFewestLabel", arm_suffix)]]
  check(paste0("(3) PairFewestBoth", arm_suffix, " and its label: the fewest who named both"),
        numbers[[paste0("PairFewestBoth", arm_suffix)]] == fmt_int(min(both_counts)) &&
          length(fewest) == 1 &&
          all(str_detect(label, fixed(str_to_lower(OUTCOME_LABELS[fewest_options])))))
  # The tests of the attributes, jackknife's variance: Holm's correction over
  # the raw p-values of each fit and arm, computed here
  house <- readRDS(file.path(RESULTS_DIR, "house.rds"))
  for (fit_name in c("house", "main")) {
    tests_fit <- house$tests %>%
      filter(arm == arm_code, fit == fit_name, variance == "jackknife")
    # p.adjust(method = "holm"): Holm's step-down correction
    rejected <- sum(p.adjust(tests_fit$p, method = "holm") < 0.05)
    macro <- paste0(if_else(fit_name == "house", "HouseTestsReject", "HouseTestsRejectMain"),
                    arm_suffix)
    check(paste0("(3) ", macro, ": rejections at 5% after Holm, from the raw p-values"),
          nrow(tests_fit) == 9 && numbers[[macro]] == fmt_int(rejected))
  }
}

# The check of the draws of the run (section 22 of the check file): the rows
# below the bar, from the replicates and the standard errors of 08 and 09
spread <- readRDS(file.path(RESULTS_DIR, "spread.rds"))
explained <- readRDS(file.path(RESULTS_DIR, "explained.rds"))
judged <- bind_rows(
  spread$measures %>%
    filter(measure %in% c("sd", "correlation")) %>%
    transmute(arm, fit = model, measure, technology_1, technology_2, se = draw_sd),
  explained$explained %>%
    filter(measure == "share_residual", technology_2 == REFERENCE_OPTION) %>%
    transmute(arm, fit = comparison, measure = "share (a)", technology_1, technology_2,
              se = draw_sd)
)
place_words <- function(rank, n) {
  ordinals <- c("", "second ", "third ", "fourth ", "fifth ", "sixth ", "seventh ", "eighth ")
  if (2 * rank - 1 == n) {
    return("the middle one")
  }
  if (rank <= n / 2) {
    return(paste0("the ", ordinals[rank], "lowest"))
  }
  paste0("the ", ordinals[n - rank + 1], "highest")
}

#' The numbers of the check of the draws that 12 wrote, against a count by hand
#'
#' @param numbers        the numbers 12 wrote (read_numbers())
#' @param replicates     the replicates 12 read, by arm (replicates.rds)
#' @param judged         the numbers the check judges, with their jackknife
#'                       standard errors (above)
#' @param label          what 12 ran on, for the lines of the checks
#' @param rows_described how many numbers the positions must describe; NA
#'                       where the run decides
check_replicate_numbers <- function(numbers, replicates, judged, label, rows_described) {
  written <- c("ReplicateRows", "ReplicateBelow", "ReplicateWorst", "ReplicateDrawsNeeded",
               "ReplicateAboveVariance", "ReplicateCase", "ReplicatePositions",
               "ReplicateEstimates")
  if (!all(written %in% names(numbers))) {
    check(paste0("(3) ", label, ": 12 wrote the numbers of the check of the draws"), FALSE)
    return(invisible(NULL))
  }
  ratios <- c()
  # Per row: its ratio, and the reported estimate's rank among its estimates and
  # its distance from their median, in its standard errors (decisions 37.6)
  by_row <- tibble()
  for (arm_code in ARMS) {
    replicates_arm <- replicates[[arm_code]]
    judged_arm <- judged %>%
      filter(arm == arm_code)
    for (k in seq_len(nrow(judged_arm))) {
      of_row <- replicates_arm$measures$fit == judged_arm$fit[k] &
        replicates_arm$measures$measure == judged_arm$measure[k] &
        replicates_arm$measures$technology_1 == judged_arm$technology_1[k] &
        replicates_arm$measures$technology_2 == judged_arm$technology_2[k] &
        !is.na(replicates_arm$measures$value)
      values <- replicates_arm$measures$value[of_row]
      reported <- replicates_arm$measures$value[of_row & replicates_arm$measures$replicate == 0]
      ratios <- c(ratios, sd(values) / judged_arm$se[k])
      by_row <- bind_rows(by_row, tibble(
        arm = arm_code, fit = judged_arm$fit[k], measure = judged_arm$measure[k],
        technology_1 = judged_arm$technology_1[k], technology_2 = judged_arm$technology_2[k],
        ratio = sd(values) / judged_arm$se[k],
        rank = sum(values < reported) + 1, n = length(values),
        distance = (reported - median(values)) / judged_arm$se[k]
      ))
    }
    n_draws_final <- replicates_arm$n_draws
  }
  check(paste0("(3) ", label, ": ReplicateRows and ReplicateBelow, the rows of the check of ",
               "the draws below the bar"),
        numbers[["ReplicateRows"]] == fmt_int(length(ratios)) &&
          numbers[["ReplicateBelow"]] == fmt_int(sum(ratios < REPLICATE_BAR)) &&
          numbers[["ReplicateWorst"]] == fmt_num(max(ratios), 2))
  # The draws the rule of the check asks for, and the share of the variance that
  # the draws add to the numbers above the bar, "--" where none is above it
  above_variance <- "--"
  if (any(ratios >= REPLICATE_BAR)) {
    above_variance <- fmt_pct(max(ratios)^2)
  }
  check(paste0("(3) ", label, ": ReplicateDrawsNeeded and ReplicateAboveVariance, the rule ",
               "of the check, by hand"),
        numbers[["ReplicateDrawsNeeded"]] ==
          fmt_int(signif(n_draws_final * (max(ratios) / REPLICATE_BAR)^2, 2)) &&
          numbers[["ReplicateAboveVariance"]] == above_variance)
  # The text of the case: 1 stable, 2 not stable and at most 20,000 draws asked
  # for, 3 more
  needed_by_hand <- n_draws_final * (max(ratios) / REPLICATE_BAR)^2
  case_by_hand <- if (all(ratios < REPLICATE_BAR)) 1 else if (needed_by_hand <= 20000) 2 else 3
  check(paste0("(3) ", label, ": ReplicateCase, the case by hand, ", case_by_hand, " (",
               fmt_int(signif(needed_by_hand, 2)), " draws asked for)"),
        numbers[["ReplicateCase"]] == as.character(case_by_hand))
  # The rows the positions describe: those above the bar, and share (a) of the
  # same option and arm in the other comparisons, in the order of 12 (the arms,
  # the options as the tables order them, the fits). Entry k must name row k's
  # option and arm and end with its ratio, the reported estimate's place among
  # all the estimates and its distance from their median, written out here.
  # Where no number is above the bar, 12 writes "none".
  above_options <- by_row %>%
    filter(ratio >= REPLICATE_BAR, measure == "share (a)") %>%
    distinct(arm, technology_1)
  fit_order <- c("house", "house_without_yd", "house_main", "without_yd", "house_facts")
  described <- by_row %>%
    filter(ratio >= REPLICATE_BAR |
             (measure == "share (a)" &
                paste(arm, technology_1) %in% paste(above_options$arm, above_options$technology_1))) %>%
    arrange(match(arm, ARMS), match(technology_1, names(OUTCOME_LABELS)),
            match(technology_2, names(OUTCOME_LABELS)), match(fit, fit_order))
  entries <- character(0)
  if (numbers[["ReplicatePositions"]] != "none") {
    entries <- strsplit(numbers[["ReplicatePositions"]], "; ", fixed = TRUE)[[1]]
  }
  entry_fits <- logical(0)
  for (k in seq_len(nrow(described))) {
    n_all <- fmt_int(described$n[k])
    distance_words <- paste(fmt_num(abs(described$distance[k]), 2), "standard errors",
                            if_else(described$distance[k] < 0, "below", "above"),
                            "the median of all", n_all)
    if (fmt_num(abs(described$distance[k]), 2) == "0.00") {
      distance_words <- paste("at the median of all", n_all)
    }
    ending <- paste0(": ratio ", fmt_num(described$ratio[k], 2), ", the reported estimate ",
                     place_words(described$rank[k], described$n[k]), ", ", distance_words)
    # The option named last before the group: the second of a correlation
    first_option <- str_to_lower(OUTCOME_LABELS[[described$technology_1[k]]])
    last_option <- first_option
    if (described$measure[k] == "correlation") {
      last_option <- str_to_lower(OUTCOME_LABELS[[described$technology_2[k]]])
    }
    # The group in the paper's words since 2026-12-20; until then
    # "<last option> in arm <arm code>"
    entry_fits[k] <- k <= length(entries) && endsWith(entries[k], ending) &&
      str_detect(entries[k], fixed(first_option)) &&
      str_detect(entries[k], fixed(paste0(last_option, " in the ",
                                          ARM_TEXT[[described$arm[k]]])))
  }
  check(paste0("(3) ", label, ": ReplicatePositions, ", nrow(described), " rows (\"none\" ",
               "without a number above the bar), entry by entry, each with its option, arm, ",
               "ratio, place among the estimates and distance from their median"),
        (is.na(rows_described) || nrow(described) == rows_described) &&
          length(entries) == nrow(described) && all(entry_fits) &&
          length(unique(by_row$n)) == 1 &&
          numbers[["ReplicateEstimates"]] == fmt_int(by_row$n[1]))
  invisible(NULL)
}

# On the run itself, where the run decides which case it is, and on three
# plants of (1e), which do not rest on that: (e2) one number far above the bar,
# case 3, (e5) one just above it, case 2, and (e6) every number at 0, case 1.
# In (e2) and (e5) the positions describe the planted number and share (a) of
# its option in the other comparisons.
replicates_run <- list()
for (arm_code in ARMS) {
  replicates_run[[arm_code]] <- readRDS(file.path(MODELS_DIR, arm_code, "replicates.rds"))
}
check_replicate_numbers(numbers, replicates_run, judged, "the run", NA)
planted_shares <- sum(judged$arm == "fw" & judged$measure == "share (a)" &
                        judged$technology_1 == planted_number$technology_1)
stopifnot(planted_shares >= 2)
check_replicate_numbers(kept_numbers$e2, kept_replicates$e2, judged,
                        "plant (e2), one number far above the bar", planted_shares)
check_replicate_numbers(kept_numbers$e5, kept_replicates$e5, judged,
                        "plant (e5), one number just above the bar", planted_shares)
check_replicate_numbers(kept_numbers$e6, kept_replicates$e6, judged,
                        "plant (e6), every number at 0", 0)

# The sentences that left the notes of 09 with the short notes (Max,
# 2026-12-09). The coverage of the intervals of (a): the rows 09 judged,
# selected here with a semi-join, must give 09's own criterion, the mean
# distance of each method's coverage from 95%, and the range of each method
shown_share <- explained$explained %>%
  filter(measure %in% c("share_residual", "noise_part", "share_adjusted"),
         is.finite(percentile_low))
# semi_join(): the rows of the first table that have a match in the second
rows_judged <- explained$coverage %>%
  semi_join(shown_share, by = c("arm", "comparison", "measure", "technology_1",
                                "technology_2")) %>%
  filter(technology_2 == REFERENCE_OPTION, technology_1 != NONE_OPTION,
         !is.na(bounded_covered_bc))
check("(3) CoverageRows and each method's coverage: the rows 09 judged, by its own criterion",
      nrow(rows_judged) == explained$judged[["rows"]] && nrow(rows_judged) > 0 &&
        isTRUE(all.equal(mean(abs(rows_judged$bounded_covered_bc - 0.95)),
                         explained$coverage_distance[["bc"]])) &&
        isTRUE(all.equal(mean(abs(rows_judged$bounded_covered_percentile - 0.95)),
                         explained$coverage_distance[["percentile"]])) &&
        numbers[["CoverageRows"]] == fmt_int(nrow(rows_judged)) &&
        numbers[["CoverageBcLow"]] == fmt_pct(min(rows_judged$bounded_covered_bc)) &&
        numbers[["CoverageBcHigh"]] == fmt_pct(max(rows_judged$bounded_covered_bc)) &&
        numbers[["CoveragePercentileLow"]] ==
          fmt_pct(min(rows_judged$bounded_covered_percentile)) &&
        numbers[["CoveragePercentileHigh"]] ==
          fmt_pct(max(rows_judged$bounded_covered_percentile)))
# The taste that rests on few experts: the sentence of thin_taste_sentence()
# for the jackknife on the drive, whose wording section 14 of
# test_model_measures.R tests
thin_jackknife <- readRDS(file.path(MODELS_DIR, THIN_CHECK$arm, THIN_CHECK$fit,
                                    "jackknife.rds"))
check("(3) ThinTasteSentence: the sentence of thin_taste_sentence() on the run, without \"few\"",
      numbers[["ThinTasteSentence"]] == latex_text(thin_taste_sentence(thin_jackknife)) &&
        !grepl("few experts", numbers[["ThinTasteSentence"]], fixed = TRUE))
# Its numbers one by one, for the paper (Max, 2026-12-24): computed here from
# the check of 06, and each printed in the sentence as the paper gets it
thin_saved <- readRDS(file.path(MODELS_DIR, THIN_CHECK$arm, THIN_CHECK$fit,
                                "thin_check.rds"))
thin_variance_move <- thin_saved$together$variance_move *
  thin_saved$se_variance[["steps"]] / thin_saved$se_variance[["maxima"]]
thin_element_move <- thin_saved$together$element_move *
  thin_saved$se_element[["steps"]] / thin_saved$se_element[["maxima"]]
thin_verb <- function(move) c("falls", "moves", "rises")[sign(round(move, 2)) + 2]
thin_sentence <- numbers[["ThinTasteSentence"]]
thin_moves_right <- if (isTRUE(thin_saved$together$converged)) {
  numbers[["ThinVarianceMove"]] == fmt_num(thin_variance_move, 2) &&
    numbers[["ThinVarianceMoveSize"]] == fmt_num(abs(thin_variance_move), 2) &&
    numbers[["ThinVarianceVerb"]] == thin_verb(thin_variance_move) &&
    numbers[["ThinElementMove"]] == fmt_num(thin_element_move, 2) &&
    numbers[["ThinElementMoveSize"]] == fmt_num(abs(thin_element_move), 2) &&
    numbers[["ThinElementVerb"]] == thin_verb(thin_element_move) &&
    grepl(paste0("the variance ", numbers[["ThinVarianceVerb"]], " by ",
                 numbers[["ThinVarianceMoveSize"]]), thin_sentence, fixed = TRUE) &&
    grepl(paste0("by ", numbers[["ThinElementMoveSize"]], " of their jackknife"),
          thin_sentence, fixed = TRUE)
} else {
  all(numbers[c("ThinVarianceMove", "ThinVarianceVerb", "ThinVarianceMoveSize",
                "ThinElementMove", "ThinElementVerb", "ThinElementMoveSize")] == "--")
}
check(paste0("(3) the paper's numbers of that sentence, by hand from the check of 06 and ",
             "as the sentence prints them (", numbers[["ThinEffectiveVariance"]], " and ",
             numbers[["ThinEffectiveElement"]], " of ", numbers[["ThinExperts"]],
             " experts; ", numbers[["ThinLeftOut"]], " left out; the variance ",
             numbers[["ThinVarianceVerb"]], " by ", numbers[["ThinVarianceMoveSize"]], ")"),
      numbers[["ThinExperts"]] == fmt_int(thin_saved$n_experts) &&
        numbers[["ThinLeftOut"]] == fmt_int(thin_saved$n_chosen) &&
        numbers[["ThinCarriedShare"]] ==
          formatC(100 * thin_saved$carried_maxima, format = "f", digits = 0) &&
        numbers[["ThinEffectiveVariance"]] ==
          fmt_num(thin_saved$effective_variance[["maxima"]], 1) &&
        numbers[["ThinEffectiveElement"]] ==
          fmt_num(thin_saved$effective_element[["maxima"]], 1) &&
        grepl(paste0("rests in effect on ", numbers[["ThinEffectiveVariance"]], " of the ",
                     numbers[["ThinExperts"]], " experts"), thin_sentence, fixed = TRUE) &&
        grepl(paste0(" on ", numbers[["ThinEffectiveElement"]], " (the effective"),
              thin_sentence, fixed = TRUE) &&
        grepl(paste0(numbers[["ThinCarriedShare"]], "\\% of the element"), thin_sentence,
              fixed = TRUE) &&
        thin_moves_right)

# The test of the heating at home in arm nofw (decisions 20.3.2 (a)): Holm's
# correction over the raw p-values of its family, computed here, and the band
# it lies in
family_nofw <- explained$tests %>%
  filter(arm == "nofw", variance == "jackknife", family == "The characteristics")
p_heating <- p.adjust(family_nofw$p, method = "holm")[family_nofw$block == "heating_at_home"]
check("(3) HeatingHomeNofwP and its band: Holm's correction from the raw p-values",
      length(p_heating) == 1 &&
        numbers[["HeatingHomeNofwP"]] ==
          if_else(p_heating < 0.001, "$p < 0.001$",
                  paste0("$p = ", formatC(p_heating, format = "f", digits = 3), "$")) &&
        startsWith(numbers[["HeatingHomeNofwBand"]],
                   if_else(p_heating < 0.025, "below the band",
                           if_else(p_heating <= 0.10, "within that band", "above that band"))))

# The fewest experts in effect behind a jackknife variance (the limits of the
# report), over the coefficients other than the elements of L ("chol.") and
# those one expert alone fills, and how far the band moves the log price, from
# the saved fits
for (arm_code in ARMS) {
  arm_suffix <- str_to_title(arm_code)
  cells_arm <- readRDS(file.path(MODELS_DIR, arm_code, "cells.rds"))
  mixers_arm <- option_mixers(answers %>%
                                filter(arm == arm_code))
  effective_read <- list()
  for (fit_name in c("house", "main")) {
    jackknife_fit <- readRDS(file.path(MODELS_DIR, arm_code, fit_name, "jackknife.rds"))
    support_fit <- coefficient_cells(readRDS(file.path(MODELS_DIR, arm_code, fit_name,
                                                       "results.rds")),
                                     cells_arm, mixers_arm)
    alone_parameters <- support_fit$parameter[support_fit$alone]
    read_rows <- !startsWith(jackknife_fit$se$parameter, "chol.") &
      !(jackknife_fit$se$parameter %in% alone_parameters)
    effective_read[[fit_name]] <- jackknife_fit$se$effective_experts[read_rows]
  }
  check(paste0("(3) GeffFewest", arm_suffix, " and GeffBelowTenMain", arm_suffix,
               ": from the jackknives of Models 1 and 2, without the elements of L and ",
               "the coefficients one expert alone fills"),
        numbers[[paste0("GeffFewest", arm_suffix)]] ==
          fmt_num(min(unlist(effective_read)), 1) &&
          numbers[[paste0("GeffBelowTenMain", arm_suffix)]] ==
            fmt_int(sum(effective_read$main < 10)))
  jackknife_main <- readRDS(file.path(MODELS_DIR, arm_code, "main", "jackknife.rds"))
  coefficient_main <- readRDS(file.path(MODELS_DIR, arm_code, "main",
                                        "results.rds"))$coefficients[["log_price"]]
  coefficient_band <- readRDS(file.path(MODELS_DIR, arm_code, "main_band",
                                        "results.rds"))$coefficients[["log_price"]]
  se_log_price <- jackknife_main$se$se_jackknife[jackknife_main$se$parameter == "log_price"]
  check(paste0("(3) LogPriceBandShift", arm_suffix,
               ": the band's change of the log price in Model 2's jackknife standard errors"),
        numbers[[paste0("LogPriceBandShift", arm_suffix)]] ==
          fmt_num((coefficient_band - coefficient_main) / se_log_price, 1))
}

# How a blank is treated (Max, 2026-12-24), counted here from the sample: the
# experts without a blank in any question behind a term of Model 2, and the
# stated prices of each arm's carriers that the cleaning's bounds count as not
# usable, of them those newly so since the bounds are a factor of 4
by_hand <- c(stated = 0, not_usable = 0, newly = 0)
# The bar on the experts per parameter of a fit on a subsample of the experts
# (MIN_EXPERTS_PER_PARAMETER in config.R): per arm, the experts per parameter
# of Model 2 on the experts without a blank, counted here from the sample and
# from Model 2's coefficients, as that fit has Model 2's formula; whether the
# table shows the column, by hand; and the experts per parameter of Model 2 on
# all experts of the arm
complete_shown_here <- c()
main_per_parameter_here <- c()
for (arm_code in ARMS) {
  arm_suffix <- str_to_title(arm_code)
  sample_arm <- sample_data %>%
    filter(arm == arm_code)
  check(paste0("(3) CompleteCases", arm_suffix, ": the experts of the arm without a blank"),
        numbers[[paste0("CompleteCases", arm_suffix)]] ==
          fmt_int(sum(is_complete_case(sample_arm, arm_code))))
  parameters_main <- length(readRDS(file.path(MODELS_DIR, arm_code, "main",
                                              "results.rds"))$coefficients)
  per_parameter_here <- sum(is_complete_case(sample_arm, arm_code)) / parameters_main
  complete_shown_here[arm_code] <- per_parameter_here >= MIN_EXPERTS_PER_PARAMETER
  main_per_parameter_here[arm_code] <- nrow(sample_arm) / parameters_main
  check(paste0("(3) CompleteCasesPerParameter", arm_suffix, ": those experts over the ",
               parameters_main, " parameters of Model 2 (",
               numbers[[paste0("CompleteCasesPerParameter", arm_suffix)]], ")"),
        numbers[[paste0("CompleteCasesPerParameter", arm_suffix)]] ==
          fmt_num(per_parameter_here, 2))
  for (fuel in ARM_FUELS[[arm_code]]) {
    treatment <- sample_arm[[paste0("price_", fuel, "_treatment")]]
    by_hand[["stated"]] <- by_hand[["stated"]] + sum(treatment != "blank")
    by_hand[["not_usable"]] <- by_hand[["not_usable"]] + sum(treatment == "not usable")
    by_hand[["newly"]] <- by_hand[["newly"]] +
      sum(sample_arm[[paste0("price_", fuel, "_newly_unusable")]])
  }
}
# The groups whose column of the complete cases the table shows, in the words
# of the text, by hand; the bar; and the fewest experts per parameter of Model
# 2 on all experts of a group, which the text says lies above the bar
shown_groups_here <- "neither group"
if (all(complete_shown_here)) {
  shown_groups_here <- "both groups"
} else if (complete_shown_here[["fw"]]) {
  shown_groups_here <- "the DH-available group only"
} else if (complete_shown_here[["nofw"]]) {
  shown_groups_here <- "the no-DH group only"
}
check(paste0("(3) MinExpertsPerParameter and CompleteShownGroups: the bar of config.R, and ",
             "the groups at or above it by hand (", shown_groups_here, ")"),
      numbers[["MinExpertsPerParameter"]] == as.character(MIN_EXPERTS_PER_PARAMETER) &&
        numbers[["CompleteShownGroups"]] == shown_groups_here)
check(paste0("(3) MainPerParameterMin: the fewest experts per parameter of Model 2 on all ",
             "experts of a group, above the bar (", numbers[["MainPerParameterMin"]], ")"),
      numbers[["MainPerParameterMin"]] == fmt_num(min(main_per_parameter_here), 2) &&
        min(main_per_parameter_here) > MIN_EXPERTS_PER_PARAMETER)
check("(3) PricesStated, PricesNotUsable and PricesNewlyNotUsable: from the sample's prices",
      numbers[["PricesStated"]] == fmt_int(by_hand[["stated"]]) &&
        numbers[["PricesNotUsable"]] == fmt_int(by_hand[["not_usable"]]) &&
        numbers[["PricesNewlyNotUsable"]] == fmt_int(by_hand[["newly"]]) &&
        by_hand[["newly"]] > 0 && by_hand[["newly"]] <= by_hand[["not_usable"]])

# 4. Verdict ----------------------------------------------------------------------
if (length(failures) > 0) {
  stop(length(failures), " check(s) failed:\n", paste(failures, collapse = "\n"))
}
cat("All checks passed\n")
