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
#          main_band and two more rows of tab_explained_<arm> marked c and d
#          planted, beside those the run marks itself: 12
#          counts the first two, writes "not available" for the band, lists
#          the marked rows, the one c with its coverage, compiles the report
#          and ends with an error, as a value does not fit its sentence. (d), run before (c): a spread.rds of 08
#          without the shares at the reference house: 12 stops before it
#          writes a number, and says why; and so for (d2), an explained.rds of
#          09 without Model 2's box at the median of the residual taste, as from
#          15 December to the morning of 23 December.
#          (e), run before (c): the replicates
#          planted as those of the run on 15,000 draws that Max kept on 20
#          December 2026, whose check asks for more than 20,000 draws: 12
#          quotes his decision and ends without an error; with another commit
#          in one arm, the code of one arm not as committed, or other plain
#          draws, it finds no decision.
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
#          estimates of the check (Max, 2026-12-10 and 14); the rows of the
#          coverage check of (a) with 09's own criterion and each method's
#          range; the sentence on the taste of arm fw that the check of 06
#          looks at, without "few"; the test of the heating at home in arm nofw
#          and its band; the fewest experts in effect behind a jackknife
#          variance; and the band's change of the log price in standard errors.
################################################################################
# Run from the project root, in a session with CLAUDECODE=1 and the variables
# of the synthetic final run with importance sampling, after its check file
# (about five minutes):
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
for (folder in unique(c(CLEAN_DATA_DIR, RUN_DIR, REPORT_PLAIN_RUN_DIR,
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

# (e) Max's decision to keep a run whose check asks for more than 20,000
# draws holds for that run alone (KEPT_RUNS in 12): the replicates of both arms
# planted as those of the run he kept on 20 December 2026 (15,000 draws, 5,000
# plain, the commit 8160e25, as committed), on which the synthetic ratios ask
# for far more than 20,000 draws. (e1) 12 finds the decision, case 4, quotes
# its date and ends without an error. Each part of the key changed on its own
# finds no decision, case 3 and "--" (on the real data 12 would end with an
# error): (e2) another commit in arm nofw, (e3) the code not as committed in
# arm nofw, (e4) other plain draws.
#' The copy's replicates of both arms as those of a run of 15,000 draws
#'
#' @param commit_nofw the commit of the code that wrote arm nofw's (arm fw's
#'                    is 8160e25)
#' @param clean_nofw  whether arm nofw's code was as committed
#' @param plain       the plain draws of both arms
plant_kept_run <- function(commit_nofw, clean_nofw, plain) {
  commits <- c(fw = "8160e25", nofw = commit_nofw)
  clean <- c(fw = TRUE, nofw = clean_nofw)
  for (arm_code in ARMS) {
    replicates_file <- file.path(MODELS_DIR, arm_code, "replicates.rds")
    planted <- readRDS(replicates_file)
    planted$n_draws <- 15000
    planted$n_draws_plain <- plain
    planted$code_state$git_commit <- commits[[arm_code]]
    planted$code_state$git_clean <- clean[[arm_code]]
    saveRDS(planted, in_plant(replicates_file))
  }
}
kept_plants <- tribble(
  ~plant, ~commit_nofw, ~clean_nofw, ~plain, ~case, ~date,
  "e1",   "8160e25",    TRUE,        5000,   "4",   "20 December 2026",
  "e2",   "1234567",    TRUE,        5000,   "3",   "--",
  "e3",   "8160e25",    FALSE,       5000,   "3",   "--",
  "e4",   "8160e25",    TRUE,        4000,   "3",   "--"
)
kept_labels <- c(e1 = "the run Max kept: case 4, his decision of 20 December 2026, no error",
                 e2 = "another commit in arm nofw: case 3 and no decision",
                 e3 = "the code of arm nofw not as committed: case 3 and no decision",
                 e4 = "other plain draws: case 3 and no decision")
for (k in seq_len(nrow(kept_plants))) {
  plant_kept_run(kept_plants$commit_nofw[k], kept_plants$clean_nofw[k], kept_plants$plain[k])
  plant_e <- run_12(plant_dir, file.path(synthetic_dir, paste0("test_report_numbers_plant_",
                                                               kept_plants$plant[k], ".log")))
  numbers_e <- c()
  if (file.exists(plant_numbers_file)) {
    numbers_e <- read_numbers(plant_numbers_file)
  }
  check(paste0("(1", kept_plants$plant[k], ") ", kept_labels[[kept_plants$plant[k]]]),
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
# variance of the house in Model 1, and main_band of arm nofw failed. 12 must
# count them, write "not available", compile the report, and end with an error.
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
# the counts below are those of the run plus the two.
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
        length(strsplit(marked_list, "; ", fixed = TRUE)[[1]]) == nrow(marked_after) &&
        str_count(marked_list, fixed("(c, coverage 87.3\\%)")) == own_coverage + 1 &&
        # a d alone, "(d)", or after a c, "; d)"
        str_count(marked_list, fixed("(d)")) + str_count(marked_list, fixed("; d)")) ==
          own_one_sided + 1 &&
        str_count(marked_list, fixed("(a) less noise")) == own_less_noise + 2)
check("(1c) ... and 12 compiles the report, then ends with an error that says why",
      plant_c$status != 0 && file.exists(plant_pdf_file) &&
        any(grepl("1 value(s) do not fit the sentence of the report", plant_c$log, fixed = TRUE)))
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
ratios <- c()
# Per row: its ratio, and the reported estimate's rank among its estimates and
# its distance from their median, in its standard errors (decisions 37.6)
by_row <- tibble()
for (arm_code in ARMS) {
  replicates <- readRDS(file.path(MODELS_DIR, arm_code, "replicates.rds"))
  judged_arm <- judged %>%
    filter(arm == arm_code)
  for (k in seq_len(nrow(judged_arm))) {
    of_row <- replicates$measures$fit == judged_arm$fit[k] &
      replicates$measures$measure == judged_arm$measure[k] &
      replicates$measures$technology_1 == judged_arm$technology_1[k] &
      replicates$measures$technology_2 == judged_arm$technology_2[k] &
      !is.na(replicates$measures$value)
    values <- replicates$measures$value[of_row]
    reported <- replicates$measures$value[of_row & replicates$measures$replicate == 0]
    ratios <- c(ratios, sd(values) / judged_arm$se[k])
    by_row <- bind_rows(by_row, tibble(
      arm = arm_code, fit = judged_arm$fit[k], measure = judged_arm$measure[k],
      technology_1 = judged_arm$technology_1[k], technology_2 = judged_arm$technology_2[k],
      ratio = sd(values) / judged_arm$se[k],
      rank = sum(values < reported) + 1, n = length(values),
      distance = (reported - median(values)) / judged_arm$se[k]
    ))
  }
  n_draws_final <- replicates$n_draws
}
check("(3) ReplicateRows and ReplicateBelow: the rows of the check of the draws below the bar",
      numbers[["ReplicateRows"]] == fmt_int(length(ratios)) &&
        numbers[["ReplicateBelow"]] == fmt_int(sum(ratios < REPLICATE_BAR)) &&
        numbers[["ReplicateWorst"]] == fmt_num(max(ratios), 2))
# The draws the rule of the check asks for, and the share of the variance that
# the draws add to the numbers above the bar
check("(3) ReplicateDrawsNeeded and ReplicateAboveVariance: the rule of the check, by hand",
      numbers[["ReplicateDrawsNeeded"]] ==
        fmt_int(signif(n_draws_final * (max(ratios) / REPLICATE_BAR)^2, 2)) &&
        numbers[["ReplicateAboveVariance"]] ==
          fmt_pct(max(ratios[ratios >= REPLICATE_BAR])^2))
# The text of the case: 1 stable, 2 not stable and at most 20,000 draws asked
# for, 3 more
needed_by_hand <- n_draws_final * (max(ratios) / REPLICATE_BAR)^2
case_by_hand <- if (all(ratios < REPLICATE_BAR)) 1 else if (needed_by_hand <= 20000) 2 else 3
check(paste0("(3) ReplicateCase: the case by hand, ", case_by_hand, " (",
             fmt_int(signif(needed_by_hand, 2)), " draws asked for)"),
      numbers[["ReplicateCase"]] == as.character(case_by_hand))
# The rows the positions describe: those above the bar, and share (a) of the
# same option and arm in the other comparisons, in the order of 12 (the arms,
# the options as the tables order them, the fits). Entry k must name row k's
# option and arm and end with its ratio, the reported estimate's place among
# all the estimates and its distance from their median, written out here.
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
entries <- strsplit(numbers[["ReplicatePositions"]], "; ", fixed = TRUE)[[1]]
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
check(paste0("(3) ReplicatePositions: ", nrow(described), " rows, entry by entry, each with ",
             "its option, arm, ratio, place among the estimates and distance from their median"),
      nrow(described) > 0 && length(entries) == nrow(described) && all(entry_fits) &&
        length(unique(described$n)) == 1 &&
        numbers[["ReplicateEstimates"]] == fmt_int(described$n[1]))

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

# 4. Verdict ----------------------------------------------------------------------
if (length(failures) > 0) {
  stop(length(failures), " check(s) failed:\n", paste(failures, collapse = "\n"))
}
cat("All checks passed\n")
