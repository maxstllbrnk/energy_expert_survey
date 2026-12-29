################################################################################
# test_alone_cell.R — do the exhibits of 09 treat a cell that one expert alone
#                     fills as decided (decisions of 3 December, 14.4 (b))?
# Inputs : a synthetic run of the paper up to 09_explained.R: 01, 02, 05, 06 in
#          both arms, 08 and 09
# Outputs: one line per check in the log; a copy of the run's paper/ folder with
#          the planted cell, and the exhibits that 09 writes on it, in
#          <synthetic folder>/test_alone_cell/. Stops at the end if a check
#          failed.
# Checks : on the copy, one HVAC installer alone ever chose "no recommendation"
#          in arm nofw (cells.rds), so that the coefficient of that value and
#          option has no estimate without that expert, and the jackknife has a
#          move of 0 and no variance in that direction (jackknife.rds and
#          jackknife_moves.rds; the rule of 2026-12-15). 09 then shows, in arm
#          nofw: that coefficient marked b and without a jackknife standard
#          error (tab_main_coefficients_nofw); the test of the profession with
#          one degree of freedom fewer, marked b (tab_characteristics_tests);
#          the effects of being an HVAC installer, held fixed and as they are,
#          marked b and without a standard error, with the note's sentence on b
#          (tab_profession_effects, tab_characteristics_effects_nofw), and the
#          note of their figure on the hollow point (fig_profession_effects). The
#          effects of the chimney sweeps, every other effect and arm fw keep
#          their standard errors. Each change is a number of the text too, with
#          its standard error, "--" for that expert's (2026-12-29). The box of
#          Model 2's experts at their characteristics is still computed, and the
#          same as in the run, as it does not read the covariance matrix. In the
#          run itself, without the plant, no effect is marked. And the fits that
#          09 loads from the copy point to the copy, where it saves the effects
#          (load_fit()).
################################################################################
# Run from the project root, in a session with CLAUDECODE=1, after a synthetic
# run of the scripts 01 to 09 (about three minutes):
#   Rscript R_paper/tests/test_alone_cell.R
source(file.path("R_paper", "setup.R"))
if (!USE_SYNTHETIC_DATA) {
  stop("R_paper/tests/test_alone_cell.R runs on synthetic data only")
}
synthetic_dir <- SECURE_DIR
copy_dir <- file.path(synthetic_dir, "test_alone_cell")
effect_labels <- setNames(EFFECT_LABELS$label, EFFECT_LABELS$effect)
term_labels <- setNames(TERM_LABELS$label, TERM_LABELS$term)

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

#' The lines of a table that 09 wrote into `exhibits_dir`
table_lines <- function(exhibits_dir, id) {
  readLines(file.path(exhibits_dir, exhibit_path(id, "table")), encoding = "UTF-8")
}

#' The cells of a row of a LaTeX table: the parts between " & ", without the
#' "\\" that ends the row and without the "\vphantom{1} " that kableExtra puts
#' into one cell of a row that repeats another, which prints nothing
row_cells <- function(line) {
  # sub(): replaces the first match, here the two backslashes at the end
  line <- sub("\\\\\\\\$", "", line)
  # str_remove_all(): removes every match
  line <- str_remove_all(line, "\\\\vphantom\\{[0-9]+\\} ?")
  # str_split(): the parts between the separators
  str_split(line, fixed(" & "))[[1]]
}

#' The first row after line `from` whose label holds `label`, and the row of
#' standard errors below it: list(label, estimates, ses), NULL if none
table_row <- function(lines, label, from = 0) {
  rows <- which(str_detect(lines, fixed(label)))
  row <- rows[rows > from][1]
  if (is.na(row)) {
    return(NULL)
  }
  estimates <- row_cells(lines[row])
  ses <- row_cells(lines[row + 1])
  list(label = estimates[1], estimates = estimates[-1], ses = ses[-1])
}

#' Whether a row is marked b and shows "(--)" in place of every standard error
is_blanked <- function(row) {
  shown <- row$ses[row$ses != ""]
  !is.null(row) && endsWith(row$label, MARK_ALONE) && length(shown) >= 2 &&
    all(shown == "(--)")
}

#' Whether a row is not marked and shows a number as every standard error
keeps_ses <- function(row) {
  shown <- row$ses[row$ses != ""]
  !is.null(row) && !str_detect(row$label, fixed(MARK_ALONE)) && length(shown) >= 2 &&
    all(str_detect(shown, "^\\([0-9]"))
}

outcomes <- logical(0)

# 1. The copy, with one expert alone in a cell ---------------------------------
needed <- c(file.path(MODELS_DIR, "nofw", "cells.rds"),
            file.path(MODELS_DIR, "nofw", "main", "jackknife_moves.rds"),
            file.path(RESULTS_DIR, c("spread.rds", "model_free.rds", "explained.rds")))
if (!all(file.exists(needed))) {
  stop("Run the scripts 01 to 09 on the synthetic data first; missing: ",
       paste(needed[!file.exists(needed)], collapse = ", "))
}
unlink(copy_dir, recursive = TRUE)
dir.create(copy_dir, recursive = TRUE)
# file.copy(recursive = TRUE): copies a folder with everything in it
file.copy(PAPER_DIR, copy_dir, recursive = TRUE)
cells_file <- in_copy(file.path(MODELS_DIR, "nofw", "cells.rds"))
cells <- readRDS(cells_file)
alone_row <- which(cells$characteristic == "profession" &
                     cells$value == "HVAC installers" &
                     cells$option == "Keine Empfehlung")
stopifnot(length(alone_row) == 1, all(cells$experts_choosing >= 2))
cells$experts_choosing[alone_row] <- 1
saveRDS(cells, cells_file)
# The coefficient has no variance in the jackknife either, as in a real cell of
# one expert, where the step without that expert has a move of 0 in the
# direction without an estimate (jackknife_experts(); the rule of 2026-12-15).
# A fingerprint of their own, so that 09 computes the effects from this matrix
# and does not load those of the run.
held_up <- "is_hvac:Keine Empfehlung"
moves_file <- in_copy(file.path(MODELS_DIR, "nofw", "main", "jackknife_moves.rds"))
moves <- readRDS(moves_file)
moves$moves[, held_up] <- 0
moves$maxima_fingerprint <- "planted: one expert alone"
saveRDS(moves, moves_file)
jackknife_file <- in_copy(file.path(MODELS_DIR, "nofw", "main", "jackknife.rds"))
jackknife <- readRDS(jackknife_file)
jackknife$vcov[held_up, ] <- 0
jackknife$vcov[, held_up] <- 0
jackknife$se$se_jackknife[jackknife$se$parameter == held_up] <- 0
jackknife$maxima_fingerprint <- "planted: one expert alone"
saveRDS(jackknife, jackknife_file)

# 2. 09 on the copy ------------------------------------------------------------
# 09 takes its folders from config.R, which reads EES_SYNTHETIC_DIR when the
# script sources R_paper/setup.R; setup.R again afterwards gives back the
# folders of the synthetic run. Sys.setenv(): sets an environment variable for
# this R session.
Sys.setenv(EES_SYNTHETIC_DIR = copy_dir)
run_09 <- new.env()
source(file.path("R_paper", "09_explained.R"), encoding = "UTF-8", local = run_09)
copy_exhibits_dir <- EXHIBITS_DIR
Sys.setenv(EES_SYNTHETIC_DIR = synthetic_dir)
source(file.path("R_paper", "setup.R"))
stopifnot(startsWith(copy_exhibits_dir, copy_dir))

# 3. What 09 shows with the planted cell ---------------------------------------
cat("\nThe exhibits of 09 with one HVAC installer alone choosing no recommendation",
    "in arm nofw:\n")
# The fits as 09 loaded them point to the copy, where it saves the effects, not
# to the folder the copy was made from (load_fit())
outcomes <- c(outcomes, check(
  "09 on the copy reads and writes the fits of the copy, not those of the run",
  startsWith(run_09$fits$nofw$main$results$folder, copy_dir) &&
    startsWith(run_09$fits$nofw$main$copy$folder, copy_dir) &&
    startsWith(run_09$fits$fw$main$copy$folder, copy_dir)
))
# The coefficient: marked b, "--" in place of its jackknife standard error, and
# the other options of the same row as they were
lines <- table_lines(copy_exhibits_dir, "tab_main_coefficients_nofw")
header <- row_cells(lines[str_detect(lines, "^ & ")][1])
none_column <- which(header == OUTCOME_LABELS_SHORT[["Keine Empfehlung"]]) - 1
hvac_row <- table_row(lines, latex_text(term_labels[["is_hvac"]]))
others <- setdiff(seq_along(hvac_row$estimates), none_column)
outcomes <- c(outcomes, check(
  "tab_main_coefficients_nofw: HVAC x no recommendation marked b, no jackknife SE",
  length(none_column) == 1 &&
    endsWith(hvac_row$estimates[none_column], MARK_ALONE) &&
    startsWith(hvac_row$ses[none_column], "(--;") &&
    !any(str_detect(hvac_row$estimates[others], fixed(MARK_ALONE))) &&
    all(str_detect(hvac_row$ses[others], "^\\([0-9]"))
))

# The test of the profession: one direction fewer in arm nofw, marked b
lines <- table_lines(copy_exhibits_dir, "tab_characteristics_tests")
profession_row <- row_cells(lines[str_detect(lines, fixed("Profession ("))][1])
# The options of each arm besides the heat pump: two coefficients of the
# profession for each
n_options <- c()
for (arm_name in ARMS) {
  results <- readRDS(file.path(MODELS_DIR, arm_name, "main", "results.rds"))
  n_options[arm_name] <- length(results$outcomes) - 1
}
outcomes <- c(outcomes, check(
  paste0("tab_characteristics_tests: the profession on ", 2 * n_options[["nofw"]] - 1,
         " df, marked b, in nofw; on ", 2 * n_options[["fw"]], " in fw"),
  length(profession_row) == 9 &&
    profession_row[6] == paste0(2 * n_options[["nofw"]] - 1, MARK_ALONE) &&
    profession_row[2] == as.character(2 * n_options[["fw"]])
))

# The effects of the profession: those of the HVAC installers in arm nofw
# without a standard error, the others with
lines <- table_lines(copy_exhibits_dir, "tab_profession_effects")
nofw_panel <- which(str_detect(lines, fixed(ARM_LABELS[["nofw"]])))[1]
fw_panel <- which(str_detect(lines, fixed(ARM_LABELS[["fw"]])))[1]
fixed_labels <- paste0(effect_labels[c("profession_hvac", "profession_sweep")],
                       ", all else held fixed")
raw_labels <- c("HVAC installers less energy advisers, as they are",
                "Chimney sweeps less energy advisers, as they are")
outcomes <- c(outcomes, check(
  "tab_profession_effects: the HVAC installers of nofw, held fixed and as they are, marked b",
  !is.na(nofw_panel) &&
    is_blanked(table_row(lines, fixed_labels[1], nofw_panel)) &&
    is_blanked(table_row(lines, raw_labels[1], nofw_panel))
))
outcomes <- c(outcomes, check(
  "tab_profession_effects: the chimney sweeps of nofw and all of fw keep their SEs",
  !is.na(fw_panel) && fw_panel < nofw_panel &&
    keeps_ses(table_row(lines, fixed_labels[2], nofw_panel)) &&
    keeps_ses(table_row(lines, raw_labels[2], nofw_panel)) &&
    keeps_ses(table_row(lines, fixed_labels[1], fw_panel)) &&
    keeps_ses(table_row(lines, fixed_labels[2], fw_panel)) &&
    keeps_ses(table_row(lines, raw_labels[1], fw_panel)) &&
    keeps_ses(table_row(lines, raw_labels[2], fw_panel))
))
outcomes <- c(outcomes, check(
  "tab_profession_effects: the note explains b",
  any(str_detect(lines, fixed("b: one expert alone in a cell, so no standard error.")))
))
# The figure of the same effects (Max, 2026-12-09, 2.3 of the plan): the note
# explains the hollow point without an interval; the figures of the other
# characteristics, which hold no such effect, do not
figure_rows <- run_09$exhibits %>%
  filter(str_starts(id, "fig_profession_effects") | str_starts(id, "fig_characteristics_"))
is_profession <- str_starts(figure_rows$id, "fig_profession_effects")
outcomes <- c(outcomes, check(
  "fig_profession_effects: the note explains the hollow point; the other figures do not",
  any(is_profession) && any(!is_profession) &&
    all(str_detect(figure_rows$note[is_profession], fixed("Hollow: no interval (b)."))) &&
    !any(str_detect(figure_rows$note[!is_profession], fixed("Hollow: no interval (b).")))
))

# Every characteristic: one row without its standard errors in arm nofw, none
# in arm fw
lines <- table_lines(copy_exhibits_dir, "tab_characteristics_effects_nofw")
body <- lines[!str_detect(lines, fixed("\\item"))]
outcomes <- c(outcomes, check(
  "tab_characteristics_effects_nofw: the HVAC installers marked b, no other row",
  is_blanked(table_row(lines, latex_text(effect_labels[["profession_hvac"]]))) &&
    sum(str_detect(body, fixed(MARK_ALONE))) == 1 &&
    sum(str_detect(body, fixed("(--)"))) == 1 &&
    any(str_detect(lines, fixed("b: one expert alone in a cell, so no standard error.")))
))
lines <- table_lines(copy_exhibits_dir, "tab_characteristics_effects_fw")
outcomes <- c(outcomes, check(
  "tab_characteristics_effects_fw: nothing marked b, every SE shown",
  !any(str_detect(lines, fixed(MARK_ALONE))) && !any(str_detect(lines, fixed("(--)")))
))

# The numbers of the text (Max, 2026-12-29): each change of the two tables with
# its standard error, "--" for that of the HVAC installers in arm nofw. Every
# cell of the tables against its number; then, by names written out here, nine
# of the numbers that section 5.3 of the paper quotes against the saved effects
cells_right <- c()
for (arm_name in ARMS) {
  lines <- table_lines(copy_exhibits_dir, paste0("tab_characteristics_effects_", arm_name))
  options_of_arm <- c(REFERENCE_OPTION, run_09$technologies[[arm_name]])
  for (effect_name in run_09$effects[[arm_name]]$of_characteristic$effect) {
    # The table indents its rows, which tells them from the names of the blocks
    row <- table_row(lines, paste0("\\hspace{1em}", latex_text(effect_labels[[effect_name]])))
    change_name <- gsub("_", " ", effect_name, fixed = TRUE)
    change_name <- gsub("50", "fifty", change_name, fixed = TRUE)
    change_name <- gsub("100", "hundred", change_name, fixed = TRUE)
    for (k in seq_along(options_of_arm)) {
      name <- paste0("difference", gsub(" ", "", str_to_title(change_name), fixed = TRUE),
                     OUTCOME_MACRO_NAMES[[options_of_arm[k]]], str_to_title(arm_name))
      cells_right <- c(cells_right,
                       run_09$numbers[[name]] == row$estimates[k] &&
                         paste0("(", run_09$numbers[[paste0(name, "Se")]], ")") == row$ses[k])
    }
  }
}
n_numbers <- sum(startsWith(names(run_09$numbers), "difference"))
outcomes <- c(outcomes, check(
  paste0("the numbers of the text: each of the ", length(cells_right),
         " changes of the tables, with its SE"),
  all(cells_right) && n_numbers == 2 * length(cells_right) &&
    run_09$numbers[["differenceProfessionHvacNoneNofwSe"]] == "--" &&
    run_09$numbers[["differenceProfessionHvacNoneFwSe"]] != "--"
))
numbers_of_text <- tribble(
  ~name,                                         ~arm,   ~effect,                     ~option,
  "differenceProfessionSweepHeatPumpFw",         "fw",   "profession_sweep",          "Wärmepumpe",
  "differenceProfessionHvacGasOilNofw",          "nofw", "profession_hvac",           "Gas- oder Ölheizung",
  "differenceExpectsLargeRiseHpelecHeatPumpFw",  "fw",   "expects_large_rise_hpelec", "Wärmepumpe",
  "differenceHddPelletNofw",                     "nofw", "hdd",                       "Pelletheizung",
  "differenceHpCourseHeatPumpNofw",              "nofw", "hp_course",                 "Wärmepumpe",
  "differenceHeatPumpAtHomeHybridNofw",          "nofw", "heat_pump_at_home",         "Hybridheizung",
  "differenceEducationUniversityHybridFw",       "fw",   "education_university",      "Hybridheizung",
  "differenceOwnerDistrictFw",                   "fw",   "owner",                     "Fernwärme",
  "differenceLogHouseholdsDistrictFw",           "fw",   "log_households",            "Fernwärme"
)
names_right <- c()
for (k in seq_len(nrow(numbers_of_text))) {
  saved <- run_09$effects[[numbers_of_text$arm[k]]]$table %>%
    filter(profile == ALL_EXPERTS, effect == numbers_of_text$effect[k],
           outcome == numbers_of_text$option[k])
  names_right <- c(names_right, nrow(saved) == 1 &&
                     run_09$numbers[[numbers_of_text$name[k]]] == fmt_num(100 * saved$ame, 1))
}
outcomes <- c(outcomes, check(
  paste0(length(names_right), " of the numbers of section 5.3 by their names"),
  all(names_right)
))

# The box of Model 2's experts at their characteristics: since 2026-12-23 at the
# estimate only, without the covariance matrix (Max), so the lone expert's
# plant changes none of its numbers
run_spread <- readRDS(file.path(RESULTS_DIR, "explained.rds"))$expert_spread
# one-to-one: one row per arm, fit, measure and option in both
spread_pairs <- run_spread %>%
  inner_join(run_09$expert_spread,
             by = c("arm", "model", "measure", "technology_1", "technology_2"),
             suffix = c("_run", "_copy"), relationship = "one-to-one")
outcomes <- c(outcomes, check(
  "Model 2's box: computed, and the same as in the run",
  nrow(spread_pairs) == nrow(run_spread) && nrow(spread_pairs) > 0 &&
    !anyNA(spread_pairs$estimate_copy) &&
    max(abs(spread_pairs$estimate_copy - spread_pairs$estimate_run)) < 1e-12
))

# 4. The control: the run itself, without the plant -----------------------------
cat("\nThe exhibits of the run itself, where no cell holds one expert:\n")
control_lines <- c(table_lines(EXHIBITS_DIR, "tab_profession_effects"),
                   table_lines(EXHIBITS_DIR, "tab_characteristics_effects_nofw"),
                   table_lines(EXHIBITS_DIR, "tab_characteristics_effects_fw"))
outcomes <- c(outcomes, check(
  "no effect is marked b or shown without its standard error",
  !any(str_detect(control_lines, fixed(MARK_ALONE))) &&
    !any(str_detect(control_lines, fixed("(--)")))
))

if (!all(outcomes)) {
  stop(sum(!outcomes), " of ", length(outcomes), " checks failed; the exhibits: ",
       copy_exhibits_dir)
}
cat("\nAll", length(outcomes), "checks passed\n")
