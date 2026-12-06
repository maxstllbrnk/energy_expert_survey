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
#          - the rows whose BC keeps the percentile interval, as fewer than
#            2.5% of their draws lie on one side of the estimate (Claude's
#            proposal to 15.4 (b), open),
#            which the synthetic data never have. With BC shown, four bounded
#            rows are planted one-sided, just before the tables: two that only
#            tab_explained shows, one pair that only tab_explained_pairs shows,
#            and one that all three tables show. The note of each table counts
#            the rows it shows: 3, 2 and 1 (r-reviewer of 2026-12-06).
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
expected_counts <- c(tab_explained = 3, tab_explained_pairs = 2,
                     tab_year_demand_measures = 1)

# 3. Sections 1 to 11 of 09, with the plants -----------------------------------
# The lines of 09 up to its section 12, the effects, with three insertions:
# after setup.R, 20 simulated estimates for the coverage check in place of
# N_COVERAGE_ESTIMATES, which only saves time; before section 4, BC shown and
# the rows planted one-sided (with 20 estimates the check may pick either
# interval, and the count prints only where BC is shown); before section 6,
# the planted intervals of the parts. The test stops if 09's headings are not
# found once each.
lines_09 <- readLines(file.path("R_paper", "09_explained.R"), encoding = "UTF-8")
setup_line <- which(lines_09 == 'source(file.path("R_paper", "setup.R"))')
section_4 <- grep("^# 4\\. What the tables share", lines_09)
section_6 <- grep("^# 6\\. Which blocks carry the prediction", lines_09)
section_12 <- grep("^# 12\\. The effects of the characteristics over the experts", lines_09)
if (length(setup_line) != 1 || length(section_4) != 1 || length(section_6) != 1 ||
    length(section_12) != 1) {
  stop("09_explained.R has changed its headings: adapt ",
       "R_paper/tests/test_explained_branches.R")
}
plant_one_sided <- c(
  "# Planted by R_paper/tests/test_explained_branches.R: BC shown, and the",
  "# planted rows marked one-sided",
  "share_interval <- \"bc\"",
  "explained <- explained %>%",
  "  left_join(planted_one_sided %>% mutate(plant = TRUE),",
  "            by = c(\"arm\", \"comparison\", \"measure\", \"technology_1\", \"technology_2\"),",
  "            relationship = \"one-to-one\") %>%",
  "  mutate(one_sided = if_else(coalesce(plant, FALSE), TRUE, one_sided)) %>%",
  "  select(-plant)"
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
            lines_09[(setup_line + 1):(section_4 - 1)], plant_one_sided,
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

# 5. The rows whose BC kept the percentile interval, per table -----------------
# Each table's note, read from its file, without LaTeX's backslashes and with
# its lines joined
cat("\nThe rows planted one-sided, counted in the note of each table:\n")
counts_found <- c()
for (id in names(expected_counts)) {
  text <- str_squish(paste(readLines(table_files[[id]], encoding = "UTF-8"), collapse = " "))
  text <- gsub("\\", "", text, fixed = TRUE)
  found <- str_match(text, "In ([0-9]+) of them fewer than 2\\.5% of the draws lie on one side")
  counts_found[[id]] <- if (is.na(found[1, 2])) NA else as.numeric(found[1, 2])
}
outcomes <- c(outcomes, check(
  paste0("the planted rows are bounded rows of the copy's measures (",
         nrow(planted_one_sided), ")"),
  nrow(semi_join(run_09$explained %>% filter(is.finite(ci_low), one_sided %in% TRUE),
                 planted_one_sided,
                 by = c("arm", "comparison", "measure", "technology_1", "technology_2"))) ==
    nrow(planted_one_sided)
))
outcomes <- c(outcomes, check(
  paste0("each note counts the rows its table shows: ",
         paste(names(expected_counts), expected_counts, sep = " ", collapse = ", ")),
  identical(names(counts_found), names(expected_counts)) &&
    !anyNA(unlist(counts_found)) &&
    all(unlist(counts_found) == expected_counts)
))
cat("    found:", paste(names(counts_found), unlist(counts_found), sep = " ", collapse = ", "),
    "\n")

# 6. The verdict ---------------------------------------------------------------
if (!all(outcomes)) {
  stop(sum(!outcomes), " of ", length(outcomes),
       " checks of R_paper/tests/test_explained_branches.R failed")
}
cat("\nAll", length(outcomes), "checks passed\n")
