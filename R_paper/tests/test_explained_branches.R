################################################################################
# test_explained_branches.R — does 09 take the branches that the synthetic data
#                             never reach?
# Inputs : a synthetic run of the paper up to 09_explained.R: 01, 02, 05, 06 in
#          both arms, 08 and 09
# Outputs: one line per check in the log; a copy of the run's paper/ folder, and
#          what sections 1 to 11 of 09 write on it, in
#          <synthetic folder>/test_explained_branches/. Stops at the end if a
#          check failed.
# Checks : two branches of 09 run here on a copy, sections 1 to 11, with plants:
#          - the figure of the parts (15.5 (b)). The synthetic characteristics
#            predict nothing, so every part is unbounded and 09 draws no
#            figure. Bounded intervals are planted, just before the figure, for
#            the parts of four options of arm fw and two of arm nofw, in the
#            series with every coefficient only. 09 then draws the figure and
#            registers it; the figure shows the planted options alone, each with
#            both series and every block, the series without the screened
#            coefficients unbounded; and the note names the options left out,
#            in the order of the tables, with their arms, and says where their
#            parts are.
#          - the marks of the intervals of (a), its noise part and (a) less it
#            (Max, 2026-12-06, decisions of 3 December, 17.4 (b) and 17.5 (b)):
#            d, fewer than 2.5% of the draws on one side of the estimate, which
#            the synthetic data never have; c, a coverage below 90% in the
#            coverage check, which they have in a few rows of arm nofw. With BC
#            shown, the marks of the run are cleared and eight bounded rows
#            planted, just before the tables, four marked d and four marked c
#            with a coverage of 85.3%: of each, two that only tab_explained
#            shows, one pair that only tab_explained_pairs shows, and one that
#            all three tables show. Each table marks the rows it shows, 3, 2
#            and 1 of each kind, its note lists its c rows with their coverage
#            and explains d, and BC is kept where the draws lie on one side
#            (17.5 (b)); the numbers of the text carry each row's marks as
#            letters, "none" where it has none, and the coverage of a c row.
#            One more shown row is planted bounded in none of its simulated
#            estimates, just before the coverage check chooses: it is not
#            judged and is counted, marked c, "not measured" in the note of
#            tab_explained, the only table that shows it, and "--" as its
#            coverage in the numbers (Claude's reading, open; r-reviewer,
#            2026-12-06).
################################################################################
# Run from the project root, in a session with CLAUDECODE=1, after a synthetic
# run of the scripts 01 to 09 (about two minutes):
#   Rscript R_paper/tests/test_explained_branches.R
source(file.path("R_paper", "setup.R"))
if (!USE_SYNTHETIC_DATA) {
  stop("R_paper/tests/test_explained_branches.R runs on synthetic data only")
}
synthetic_dir <- SECURE_DIR
copy_dir <- file.path(synthetic_dir, "test_explained_branches")

#' One line of the log, and whether the check passed
check <- function(label, passed) {
  passed <- isTRUE(passed)
  cat(sprintf("%-92s %s\n", label, if (passed) "PASS" else "FAIL"))
  passed
}

outcomes <- logical(0)

# 1. The copy ------------------------------------------------------------------
needed <- file.path(RESULTS_DIR, c("spread.rds", "model_free.rds", "explained.rds"))
if (!all(file.exists(needed))) {
  stop("Run the scripts 01 to 09 on the synthetic data first; missing: ",
       paste(needed[!file.exists(needed)], collapse = ", "))
}
unlink(copy_dir, recursive = TRUE)
dir.create(copy_dir, recursive = TRUE)
# file.copy(recursive = TRUE): copies a folder with everything in it
invisible(file.copy(PAPER_DIR, copy_dir, recursive = TRUE))

# 2. The rows planted one-sided ------------------------------------------------
# From the run's measures, which 09 computes again on the copy: the intervals
# do not depend on the number of simulated estimates of the coverage check.
# Each planted row is bounded and a share of 09's tables:
# - only tab_explained: the noise part (fw) and (a) (nofw) of the facts against
#   Model 1, an option against the heat pump;
# - only tab_explained_pairs: (a) of Model 2 against Model 1 for a pair without
#   the heat pump (fw);
# - all three tables: (a) less its noise of Model 2 against Model 1, an option
#   against the heat pump (nofw).
measures_run <- readRDS(file.path(RESULTS_DIR, "explained.rds"))$explained
first_bounded <- function(arm_name, comparison_name, measure_name, against_reference) {
  rows <- measures_run %>%
    filter(arm == arm_name, comparison == comparison_name, measure == measure_name,
           (technology_2 == REFERENCE_OPTION) == against_reference,
           technology_1 != REFERENCE_OPTION,
           technology_1 != NONE_OPTION, technology_2 != NONE_OPTION,
           is.finite(ci_low))
  if (nrow(rows) == 0) {
    stop("No bounded row of ", measure_name, " in ", comparison_name, ", arm ", arm_name)
  }
  rows[1, ] %>%
    select(arm, comparison, measure, technology_1, technology_2)
}
planted_one_sided <- bind_rows(
  first_bounded("fw", "house_facts", "noise_part", TRUE),
  first_bounded("nofw", "house_facts", "share_residual", TRUE),
  first_bounded("fw", "house_main", "share_residual", FALSE),
  first_bounded("nofw", "house_main", "share_adjusted", TRUE)
)
planted_low <- bind_rows(
  first_bounded("nofw", "house_facts", "noise_part", TRUE),
  first_bounded("fw", "house_facts", "share_adjusted", TRUE),
  first_bounded("nofw", "house_main", "share_residual", FALSE),
  first_bounded("fw", "house_main", "share_adjusted", TRUE)
)
expected_counts <- c(tab_explained = 3, tab_explained_pairs = 2,
                     tab_year_demand_measures = 1)
# And a row bounded in none of its simulated estimates, which cannot be judged
# and is marked c, "not measured": (a) less its noise of the facts against
# Model 1, an option against the heat pump (nofw), which only tab_explained
# shows
planted_unmeasured <- first_bounded("nofw", "house_facts", "share_adjusted", TRUE)
stopifnot(nrow(semi_join(planted_unmeasured, bind_rows(planted_one_sided, planted_low),
                         by = names(planted_unmeasured))) == 0)
unmeasured_counts <- c(tab_explained = 1, tab_explained_pairs = 0,
                       tab_year_demand_measures = 0)

# 3. Sections 1 to 11 of 09, with the plants -----------------------------------
# The lines of 09 up to its section 12, the effects, with four insertions:
# after setup.R, 20 simulated estimates for the coverage check in place of
# N_COVERAGE_ESTIMATES, which only saves time; before the coverage check
# chooses, the row bounded in none of its estimates; before section 4, BC shown and
# the rows planted one-sided (with 20 estimates the check may pick either
# interval, and the count prints only where BC is shown); before section 6,
# the planted intervals of the parts. The test stops if 09's headings are not
# found once each.
lines_09 <- readLines(file.path("R_paper", "09_explained.R"), encoding = "UTF-8")
setup_line <- which(lines_09 == 'source(file.path("R_paper", "setup.R"))')
judged_line <- which(lines_09 == "judged <- coverage %>%")
section_4 <- grep("^# 4\\. What the tables share", lines_09)
section_6 <- grep("^# 6\\. Which blocks carry the prediction", lines_09)
section_12 <- grep("^# 12\\. The effects of the characteristics over the experts", lines_09)
if (length(setup_line) != 1 || length(judged_line) != 1 || length(section_4) != 1 ||
    length(section_6) != 1 || length(section_12) != 1) {
  stop("09_explained.R has changed its headings: adapt ",
       "R_paper/tests/test_explained_branches.R")
}
plant_one_sided <- c(
  "# Planted by R_paper/tests/test_explained_branches.R: BC shown, the marks",
  "# of the run cleared, and the planted rows marked d and c",
  "share_interval <- \"bc\"",
  "explained <- explained %>%",
  "  mutate(ci_low = if_else(measure %in% SHARE_MEASURES, bc_low, percentile_low),",
  "         ci_high = if_else(measure %in% SHARE_MEASURES, bc_high, percentile_high)) %>%",
  "  left_join(planted_one_sided %>% mutate(plant_d = TRUE),",
  "            by = c(\"arm\", \"comparison\", \"measure\", \"technology_1\", \"technology_2\"),",
  "            relationship = \"one-to-one\") %>%",
  "  left_join(planted_low %>% mutate(plant_c = TRUE),",
  "            by = c(\"arm\", \"comparison\", \"measure\", \"technology_1\", \"technology_2\"),",
  "            relationship = \"one-to-one\") %>%",
  "  mutate(one_sided = coalesce(plant_d, FALSE),",
  "         low_coverage = coalesce(plant_c, FALSE) | (low_coverage & is.na(coverage)),",
  "         coverage = if_else(coalesce(plant_c, FALSE), 0.853, coverage)) %>%",
  "  select(-plant_c, -plant_d)"
)
plant_unmeasured <- c(
  "# Planted by R_paper/tests/test_explained_branches.R: one shown row bounded",
  "# in none of its simulated estimates",
  "coverage <- coverage %>%",
  "  left_join(planted_unmeasured %>% mutate(plant_u = TRUE), by = coverage_keys,",
  "            relationship = \"one-to-one\") %>%",
  "  mutate(plant_u = coalesce(plant_u, FALSE),",
  "         bounded = if_else(plant_u, 0, bounded),",
  "         bounded_covered_bc = if_else(plant_u, NA_real_, bounded_covered_bc),",
  "         bounded_covered_percentile = if_else(plant_u, NA_real_,",
  "                                              bounded_covered_percentile)) %>%",
  "  select(-plant_u)"
)
plant_parts <- c(
  "# Planted by R_paper/tests/test_explained_branches.R: bounded intervals for",
  "# the parts of the planted options, in the series with every coefficient",
  "parts <- parts %>%",
  "  left_join(planted_options %>% mutate(plant = TRUE), by = c(\"arm\", \"technology\"),",
  "            relationship = \"many-to-one\") %>%",
  "  mutate(plant = coalesce(plant, FALSE) & comparison == \"house_main\" &",
  "           kind == \"block\" & !screened,",
  "         ci_low = if_else(plant, estimate - 0.1, ci_low),",
  "         ci_high = if_else(plant, estimate + 0.1, ci_high)) %>%",
  "  select(-plant)"
)
sliced <- c(lines_09[1:setup_line], "N_COVERAGE_ESTIMATES <- 20",
            lines_09[(setup_line + 1):(judged_line - 1)], plant_unmeasured,
            lines_09[judged_line:(section_4 - 1)], plant_one_sided,
            lines_09[section_4:(section_6 - 1)], plant_parts,
            lines_09[section_6:(section_12 - 1)])
sliced_file <- file.path(copy_dir, "09_sections_1_to_11.R")
writeLines(sliced, sliced_file, useBytes = TRUE)

# Four options of arm fw and two of arm nofw: pellet heating is left out in
# nofw only, no recommendation in both arms
planted_options <- tibble(
  arm = c("fw", "fw", "fw", "fw", "nofw", "nofw"),
  technology = c("Fernwärme", "Gas- oder Ölheizung", "Hybridheizung", "Pelletheizung",
                 "Gas- oder Ölheizung", "Hybridheizung")
)
# The script takes its folders from config.R, which reads EES_SYNTHETIC_DIR when
# it sources R_paper/setup.R; setup.R again afterwards gives back the folders of
# the synthetic run. Sys.setenv(): sets an environment variable for this R
# session. Section 11 ends with the registration of the exhibits, as 09 does
# before its effects.
Sys.setenv(EES_SYNTHETIC_DIR = copy_dir)
run_09 <- new.env()
run_09$planted_options <- planted_options
run_09$planted_one_sided <- planted_one_sided
run_09$planted_low <- planted_low
run_09$planted_unmeasured <- planted_unmeasured
source(sliced_file, encoding = "UTF-8", local = run_09)
copy_exhibits_dir <- EXHIBITS_DIR
figure_file <- file.path(EXHIBITS_DIR, exhibit_path("fig_explained_blocks", "figure"))
table_files <- c()
for (id in names(expected_counts)) {
  table_files[[id]] <- file.path(EXHIBITS_DIR, exhibit_path(id, "table"))
}
registry <- read_csv(file.path(EXHIBITS_DIR, "exhibits.csv"), show_col_types = FALSE,
                     col_types = cols(.default = col_character()))
Sys.setenv(EES_SYNTHETIC_DIR = synthetic_dir)
source(file.path("R_paper", "setup.R"))
stopifnot(startsWith(copy_exhibits_dir, copy_dir))

# 4. The figure of the parts ---------------------------------------------------
cat("\nThe figure of the parts, with bounded parts planted:\n")
figure_row <- registry %>%
  filter(id == "fig_explained_blocks")
outcomes <- c(outcomes, check(
  "09 draws fig_explained_blocks and registers it",
  file.exists(figure_file) && file.size(figure_file) > 0 && nrow(figure_row) == 1 &&
    figure_row$type == "figure" && figure_row$script == "09_explained.R"
))
block_parts <- run_09$block_parts
shown_options <- block_parts %>%
  distinct(arm, technology)
outcomes <- c(outcomes, check(
  "the figure shows the planted options alone, each with both series and every block",
  nrow(shown_options) == nrow(planted_options) &&
    nrow(semi_join(shown_options, planted_options, by = c("arm", "technology"))) ==
      nrow(planted_options) &&
    nrow(block_parts) == nrow(planted_options) * 2 * length(BLOCK_ORDER) &&
    setequal(as.character(block_parts$name), BLOCK_ORDER)
))
outcomes <- c(outcomes, check(
  "with every coefficient bounded; without the screened ones unbounded, dashed",
  all(block_parts$interval[!block_parts$screened] == "bounded") &&
    all(block_parts$interval[block_parts$screened] == "unbounded")
))
# The note: the options left out in the order of the tables (OUTCOME_LABELS),
# pellet heating with the arm without district heating, no recommendation in
# both arms
in_order <- names(OUTCOME_LABELS)[names(OUTCOME_LABELS) %in% c("Pelletheizung", NONE_OPTION)]
descriptions <- c(
  "Pelletheizung" = paste(tolower(label_of("Pelletheizung", OUTCOME_LABELS, "outcome")),
                          tolower(label_of("nofw", ARM_LABELS, "arm"))),
  paste(tolower(label_of(NONE_OPTION, OUTCOME_LABELS, "outcome")), "in both arms")
)
names(descriptions)[2] <- NONE_OPTION
expected_sentence <- paste0("Not shown: ", paste(descriptions[in_order], collapse = "; "),
                            ". Every interval of the parts of an option left out is ",
                            "unbounded")
note <- run_09$exhibits$note[run_09$exhibits$id == "fig_explained_blocks"]
outcomes <- c(outcomes, check(
  "the note names the options left out, in the order of the tables, with their arms",
  length(note) == 1 && grepl(expected_sentence, note, fixed = TRUE)
))
outcomes <- c(outcomes, check(
  "and says that their parts by characteristic are in their column of the table",
  grepl("its column in the table of the parts of its arm shows its parts by characteristic",
        note, fixed = TRUE)
))
cat("    the note's sentence:", str_extract(note, "Not shown: [^.]+\\."), "\n")

# 5. The marks c and d, per table ----------------------------------------------
# Each table read from its file, without LaTeX's backslashes and with its lines
# joined. str_count(fixed()): how often a text holds another as it is.
cat("\nThe rows planted with the marks c and d, in each table:\n")
keys <- c("arm", "comparison", "measure", "technology_1", "technology_2")
outcomes <- c(outcomes, check(
  paste0("the planted rows are bounded rows of the copy's measures, the only ones marked (",
         nrow(planted_one_sided), " d, ", nrow(planted_low), " c and 1 c not measured)"),
  nrow(semi_join(run_09$explained %>% filter(is.finite(ci_low), one_sided),
                 planted_one_sided, by = keys)) == nrow(planted_one_sided) &&
    nrow(semi_join(run_09$explained %>% filter(is.finite(ci_low), low_coverage),
                   planted_low, by = keys)) == nrow(planted_low) &&
    nrow(semi_join(run_09$explained %>%
                     filter(is.finite(ci_low), low_coverage, is.na(coverage)),
                   planted_unmeasured, by = keys)) == 1 &&
    sum(run_09$explained$one_sided) == nrow(planted_one_sided) &&
    sum(run_09$explained$low_coverage) == nrow(planted_low) + 1
))
outcomes <- c(outcomes, check(
  "the row bounded in none of its estimates is not judged, and is counted",
  run_09$unjudged_rows == 1 &&
    nrow(semi_join(run_09$judged, planted_unmeasured, by = keys)) == 0
))
found_marks <- tibble()
for (id in names(expected_counts)) {
  text <- str_squish(paste(readLines(table_files[[id]], encoding = "UTF-8"), collapse = " "))
  text <- gsub("\\", "", text, fixed = TRUE)
  found_marks <- bind_rows(found_marks, tibble(
    id = id,
    d_marks = str_count(text, fixed(MARK_ONE_SIDED)),
    c_marks = str_count(text, fixed(MARK_LOW_COVERAGE)),
    c_rows_in_note = str_count(text, fixed(": 85.3%")),
    not_measured_in_note = str_count(text, fixed(
      ": not measured, as none of its simulated estimates is bounded")),
    d_sentence = str_detect(text, fixed(paste(
      "d: fewer than 2.5% of the draws lie on one side of the estimate, so the",
      "interval does not contain it"))),
    c_sentence = str_detect(text, fixed(paste(
      "c: in that check the interval covered less than 90% of the estimates where",
      "it is bounded")))
  ))
}
outcomes <- c(outcomes, check(
  paste0("each table marks the rows it shows, d and c: ",
         paste(names(expected_counts), expected_counts, sep = " ", collapse = ", ")),
  identical(found_marks$id, names(expected_counts)) &&
    all(found_marks$d_marks == expected_counts) &&
    all(found_marks$c_marks == expected_counts + unmeasured_counts)
))
outcomes <- c(outcomes, check(
  "each note lists its c rows with their coverage or \"not measured\", and explains c and d",
  all(found_marks$c_rows_in_note == expected_counts) &&
    all(found_marks$not_measured_in_note == unmeasured_counts) &&
    all(found_marks$d_sentence) && all(found_marks$c_sentence)
))
# BC is kept where the draws lie on one side (17.5 (b)): the planted rows show
# BC, which lies away from the percentile interval where the draws are skewed
planted_shown <- run_09$explained %>%
  semi_join(planted_one_sided, by = keys)
outcomes <- c(outcomes, check(
  "the rows marked d show BC, not the percentile interval (17.5 (b))",
  nrow(planted_shown) == nrow(planted_one_sided) &&
    identical(planted_shown$ci_low, planted_shown$bc_low) &&
    identical(planted_shown$ci_high, planted_shown$bc_high)
))
print(as.data.frame(found_marks), row.names = FALSE)
# The numbers of the text: each row of (a) less its noise against the heat pump
# carries its marks as letters, "none" where it has none, and its coverage, so
# that the text never quotes a marked interval without saying so; the planted
# rows among them (two c in arm fw, one d in arm nofw, and the row not
# measured, c with "--" as its coverage)
marks_rows <- run_09$explained %>%
  filter(measure == "share_adjusted", technology_2 == REFERENCE_OPTION,
         comparison %in% c("house_main", "house_facts")) %>%
  mutate(name = paste0("explainedAdjusted",
                       if_else(comparison == "house_main", "All", "Facts"),
                       OUTCOME_MACRO_NAMES[technology_1], str_to_title(arm)),
         expected = paste0(if_else(low_coverage, "c", ""), if_else(one_sided, "d", "")),
         expected = if_else(expected == "", "none", expected),
         written = unname(run_09$numbers[paste0(name, "Marks")]),
         coverage_written = unname(run_09$numbers[paste0(name, "Coverage")]))
outcomes <- c(outcomes, check(
  paste0("the numbers of the text carry each row's marks, \"none\" without (",
         nrow(marks_rows), " rows; ", sum(marks_rows$expected != "none"), " marked)"),
  nrow(marks_rows) > 0 && all(!is.na(marks_rows$written)) &&
    identical(marks_rows$written, marks_rows$expected) &&
    sum(marks_rows$expected == "c") == 3 && sum(marks_rows$expected == "d") == 1 &&
    sum(marks_rows$coverage_written[marks_rows$expected == "c"] == fmt_pct(0.853)) == 2 &&
    sum(marks_rows$coverage_written[marks_rows$expected == "c"] == "--") == 1 &&
    nrow(semi_join(marks_rows %>% filter(coverage_written == "--", expected == "c"),
                   planted_unmeasured, by = keys)) == 1
))

# 6. The verdict ---------------------------------------------------------------
if (!all(outcomes)) {
  stop(sum(!outcomes), " of ", length(outcomes),
       " checks of R_paper/tests/test_explained_branches.R failed")
}
cat("\nAll", length(outcomes), "checks passed\n")
