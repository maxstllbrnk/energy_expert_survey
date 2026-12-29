################################################################################
# test_explained_branches.R — does 09 take the branches that the synthetic data
#                             never reach?
# Inputs : a synthetic run of the paper up to 09_explained.R: 01, 02, 05, 06 in
#          both arms, 08 and 09
# Outputs: one line per check in the log; a copy of the run's paper/ folder, and
#          what sections 1 to 12 of 09 write on it, in
#          <synthetic folder>/test_explained_branches/. Stops at the end if a
#          check failed.
# Checks : two branches of 09 run here on a copy, sections 1 to 12, with plants:
#          - the figure of the parts (15.5 (b)). The synthetic characteristics
#            predict nothing, so every part is unbounded and 09 draws no
#            figure. Bounded intervals are planted, just before the figure, for
#            the parts of four options of arm fw and two of arm nofw: for
#            district and hybrid heating in arm fw in the series with every
#            coefficient only, for the others in both series, so that the screen
#            moves these two alone (Max, 2026-12-29). 09 then draws the figure of
#            the blocks and that of the characteristics within them (since
#            2026-12-28) and registers both; each shows the planted options
#            alone, with every row, the two with both series, the one without
#            the screened coefficients unbounded, the others with one; the
#            characteristics' parts add up to their block's; the notes say in
#            one sentence each that options are left out (since 2026-12-10) and
#            what a hollow point is, within NOTE_MAX_WORDS words; the numbers of
#            the text are the parts; and the columns left out stay in the tables
#            of the parts of their arms. No recommendation, planted bounded in both arms, is in
#            neither figure (Max, 2026-12-28).
#          - the marks of the intervals of (a), its noise part and (a) less it
#            (Max, 2026-12-06, decisions of 3 December, 17.4 (b) and 17.5 (b)):
#            d, fewer than 2.5% of the draws on one side of the estimate, which
#            the synthetic data never have; c, a coverage below 90% in the
#            coverage check, which they have in a few rows of arm nofw. With BC
#            shown, the marks of the run are cleared and eight bounded rows
#            planted, just before the tables, four marked d and four marked c
#            with a coverage of 85.3%: of each, two that only the table of
#            their arm (tab_explained_<arm>) shows, one pair that only
#            tab_explained_pairs shows, and one that three tables show. Each
#            table marks the rows it shows, its note explains c and d in a
#            clause each (short since 2026-12-09, Max, ToDos/
#            exhibits_plan_261209.md, Q3 (a): the coverage of each row is in
#            the numbers and in section 19 of the check file), and BC is kept
#            where the draws lie on one side (17.5 (b)); the numbers of the
#            text carry each row's marks as letters, "none" where it has none,
#            and the coverage of a c row. One more shown row is planted bounded
#            in none of its simulated estimates, just before the coverage check
#            chooses: it is not judged and is counted, marked c, "or
#            unmeasured" in the note of tab_explained_nofw (until 2026-12-14
#            ", or not measured"), the only table that shows it, and "--" as
#            its coverage in the numbers (Claude's reading, agreed by Max on
#            2026-12-07, 19.3 (b); r-reviewer, 2026-12-06). With the marks
#            planted, each table's note holds at most NOTE_MAX_WORDS words,
#            counted by note_words() of functions/exhibits.R (r-reviewer,
#            2026-12-14). tab_blank_robustness (2026-12-24) shows one planted
#            row of each mark too, and its note is counted with its sentence
#            for a robustness fit that is missing and with the one for a column
#            left empty. That column (2026-12-25): the comparison on the
#            experts without a blank is shown only where each of its two fits
#            has at least MIN_EXPERTS_PER_PARAMETER experts per parameter
#            (config.R), judged here by hand; below the bar the table keeps the
#            number of experts and leaves the rest of the column empty, the
#            numbers of the text are "--", and the note gives the bar. On the
#            copy the bar is planted exactly at the experts per parameter of
#            Model 2 on the experts without a blank in arm fw, so that a fit at
#            the bar must be shown, and the comparison of arm nofw lies below
#            it: the run reaches both verdicts.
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
# - only the table of its arm, tab_explained_<arm>: the noise part (fw) and (a)
#   (nofw) of the facts against Model 1, an option against the heat pump;
# - only tab_explained_pairs: (a) of Model 2 against Model 1 for a pair without
#   the heat pump (fw);
# - three tables, tab_explained_<arm>, tab_explained_pairs and
#   tab_year_demand_measures: (a) less its noise of Model 2 against Model 1, an
#   option against the heat pump (nofw).
# The rows marked c fall in the same tables, with the arms swapped.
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
# The rows each table shows, marked d (planted_one_sided) and c (planted_low)
# tab_blank_robustness (since 2026-12-24) shows (a) less its noise of Model 2
# against Model 1 for the options against the heat pump, so one row of each
expected_d <- c(tab_explained_fw = 1, tab_explained_nofw = 2, tab_explained_pairs = 2,
                tab_year_demand_measures = 1, tab_blank_robustness = 1)
expected_c <- c(tab_explained_fw = 2, tab_explained_nofw = 1, tab_explained_pairs = 2,
                tab_year_demand_measures = 1, tab_blank_robustness = 1)
# And a row bounded in none of its simulated estimates, which cannot be judged
# and is marked c, "not measured": (a) less its noise of the facts against
# Model 1, an option against the heat pump (nofw), which only
# tab_explained_nofw shows
planted_unmeasured <- first_bounded("nofw", "house_facts", "share_adjusted", TRUE)
stopifnot(nrow(semi_join(planted_unmeasured, bind_rows(planted_one_sided, planted_low),
                         by = names(planted_unmeasured))) == 0)
unmeasured_counts <- c(tab_explained_fw = 0, tab_explained_nofw = 1,
                       tab_explained_pairs = 0, tab_year_demand_measures = 0,
                       tab_blank_robustness = 0)

# The bar on the experts per parameter of a fit on a subsample of the experts,
# planted exactly at that of Model 2 on the experts without a blank in arm fw,
# the thinner of the comparison's two fits: "at least" the bar, which every
# text says, must show it. The same integers give the same number in 09, so the
# comparison is exact. In arm nofw that comparison must lie below the bar
experts_per_parameter <- function(arm_code, fit_name) {
  results <- readRDS(file.path(MODELS_DIR, arm_code, fit_name, "results.rds"))
  results$fit$n_experts / results$fit$n_parameters
}
bar_planted <- experts_per_parameter("fw", "main_complete")
stopifnot(experts_per_parameter("fw", "house_complete") > bar_planted,
          experts_per_parameter("nofw", "main_complete") < bar_planted)

# 3. Sections 1 to 12 of 09, with the plants -----------------------------------
# The lines of 09 up to its section 13, the effects, with four insertions:
# after setup.R, 20 simulated estimates for the coverage check in place of
# N_COVERAGE_ESTIMATES, which only saves time, and the planted bar; before the
# coverage check
# chooses, the row bounded in none of its estimates; before section 4, BC shown and
# the rows planted one-sided (with 20 estimates the check may pick either
# interval, and the count prints only where BC is shown); before section 7,
# the planted intervals of the parts. The test stops if 09's headings are not
# found once each.
lines_09 <- readLines(file.path("R_paper", "09_explained.R"), encoding = "UTF-8")
setup_line <- which(lines_09 == 'source(file.path("R_paper", "setup.R"))')
judged_line <- which(lines_09 == "judged <- coverage %>%")
section_4 <- grep("^# 4\\. What the tables share", lines_09)
section_7 <- grep("^# 7\\. Which blocks carry the prediction", lines_09)
section_13 <- grep("^# 13\\. The effects of the characteristics over the experts", lines_09)
if (length(setup_line) != 1 || length(judged_line) != 1 || length(section_4) != 1 ||
    length(section_7) != 1 || length(section_13) != 1) {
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
  "# the parts of the planted options; where the screen is to move an option, in",
  "# the series with every coefficient only, elsewhere in both series, whose",
  "# estimates are set equal",
  "parts <- parts %>%",
  "  left_join(planted_options %>% mutate(plant = TRUE), by = c(\"arm\", \"technology\"),",
  "            relationship = \"many-to-one\") %>%",
  "  mutate(plant = coalesce(plant, FALSE) & comparison == \"house_main\") %>%",
  "  group_by(arm, comparison, technology, kind, name) %>%",
  "  mutate(estimate = if_else(plant & !screen_moves, estimate[!screened], estimate)) %>%",
  "  ungroup() %>%",
  "  mutate(plant = plant & (!screened | !screen_moves),",
  "         ci_low = if_else(plant, estimate - 0.1, ci_low),",
  "         ci_high = if_else(plant, estimate + 0.1, ci_high)) %>%",
  "  select(-plant, -screen_moves)"
)
sliced <- c(lines_09[1:setup_line], "N_COVERAGE_ESTIMATES <- 20",
            "MIN_EXPERTS_PER_PARAMETER <- bar_planted",
            lines_09[(setup_line + 1):(judged_line - 1)], plant_unmeasured,
            lines_09[judged_line:(section_4 - 1)], plant_one_sided,
            lines_09[section_4:(section_7 - 1)], plant_parts,
            lines_09[section_7:(section_13 - 1)])
sliced_file <- file.path(copy_dir, "09_sections_1_to_12.R")
writeLines(sliced, sliced_file, useBytes = TRUE)

# The options with bounded parts: every one of arm fw, and in arm nofw every one
# but pellet heating, which is left out there. The figures show them all but no
# recommendation, which they never show. screen_moves: the options whose second
# series, without the barely identified coefficients, differs from the first. In
# arm nofw it is no recommendation alone, which the figures leave out, so that arm
# must show one series (Max, 2026-12-29)
planted_options <- tibble(
  arm = c("fw", "fw", "fw", "fw", "fw", "nofw", "nofw", "nofw"),
  technology = c("Fernwärme", "Gas- oder Ölheizung", "Hybridheizung", "Pelletheizung",
                 NONE_OPTION, "Gas- oder Ölheizung", "Hybridheizung", NONE_OPTION),
  screen_moves = c(TRUE, FALSE, TRUE, FALSE, TRUE, FALSE, FALSE, TRUE)
)
figure_options <- planted_options %>%
  filter(technology != NONE_OPTION)
# The script takes its folders from config.R, which reads EES_SYNTHETIC_DIR when
# it sources R_paper/setup.R; setup.R again afterwards gives back the folders of
# the synthetic run. Sys.setenv(): sets an environment variable for this R
# session. Section 12 ends with the registration of the exhibits, as 09 does
# before its effects.
Sys.setenv(EES_SYNTHETIC_DIR = copy_dir)
run_09 <- new.env()
run_09$planted_options <- planted_options
run_09$planted_one_sided <- planted_one_sided
run_09$planted_low <- planted_low
run_09$planted_unmeasured <- planted_unmeasured
run_09$bar_planted <- bar_planted
source(sliced_file, encoding = "UTF-8", local = run_09)
copy_exhibits_dir <- EXHIBITS_DIR
figure_ids <- c("fig_explained_blocks", "fig_explained_characteristics")
figure_files <- file.path(EXHIBITS_DIR, exhibit_path(figure_ids, "figure"))
table_files <- c()
for (id in c(names(expected_d), paste0("tab_explained_parts_", ARMS))) {
  table_files[[id]] <- file.path(EXHIBITS_DIR, exhibit_path(id, "table"))
}
registry <- read_csv(file.path(EXHIBITS_DIR, "exhibits.csv"), show_col_types = FALSE,
                     col_types = cols(.default = col_character()))
Sys.setenv(EES_SYNTHETIC_DIR = synthetic_dir)
source(file.path("R_paper", "setup.R"))
stopifnot(startsWith(copy_exhibits_dir, copy_dir))

# 4. The figure of the parts ---------------------------------------------------
cat("\nThe figures of the parts, with bounded parts planted:\n")
figure_rows <- registry %>%
  filter(id %in% figure_ids)
outcomes <- c(outcomes, check(
  "09 draws the figure of the blocks and that of the characteristics and registers both",
  all(file.exists(figure_files)) && all(file.size(figure_files) > 0) &&
    nrow(figure_rows) == 2 && all(figure_rows$type == "figure") &&
    all(figure_rows$script == "09_explained.R")
))
# The characteristics of the blocks that hold more than one
characteristics_expected <- names(CHARACTERISTIC_BLOCKS)[
  CHARACTERISTIC_BLOCKS %in% c("Prices", "Person", "Firm") &
    names(CHARACTERISTIC_BLOCKS) %in% names(CHARACTERISTIC_LABELS)]
rows_expected <- list(BLOCK_ORDER, characteristics_expected)
drawn_rows <- list(run_09$block_parts, run_09$characteristic_parts)
for (k in seq_along(figure_ids)) {
  rows <- drawn_rows[[k]]
  shown_options <- rows %>%
    distinct(arm, technology)
  # Both series where the screen moves the option, one elsewhere
  series_expected <- if_else(figure_options$screen_moves, 2, 1)
  second_series <- rows %>%
    filter(screened) %>%
    distinct(arm, technology)
  outcomes <- c(outcomes, check(
    paste0(figure_ids[k], ": the planted options but no recommendation, each with ",
           "every row (", length(rows_expected[[k]]), ")"),
    nrow(shown_options) == nrow(figure_options) &&
      nrow(semi_join(shown_options, figure_options, by = c("arm", "technology"))) ==
        nrow(figure_options) &&
      nrow(rows) == sum(series_expected) * length(rows_expected[[k]]) &&
      setequal(as.character(rows$name), rows_expected[[k]]) && !anyNA(rows$row)
  ))
  outcomes <- c(outcomes, check(
    "  the second series, hollow and dashed, only for the options that the screen moves",
    setequal(paste(second_series$arm, second_series$technology),
             paste(figure_options$arm, figure_options$technology)[
               figure_options$screen_moves]) &&
      all((rows$fill_key == "none") == rows$screened) &&
      all((rows$interval == "unbounded") == rows$screened)
  ))
  # The note: one sentence, whichever options are left out (since 2026-12-10, so
  # that the note stays within NOTE_MAX_WORDS words); here pellet heating in the
  # arm without district heating, beside no recommendation in both arms. This is
  # the one run in which the figures have such an option left out and others
  # shown, so their words are counted here too, by note_words()
  # (functions/exhibits.R), as tests/test_note_length.R counts them
  note <- run_09$exhibits$note[run_09$exhibits$id == figure_ids[k]]
  note_word_count <- note_words(note)
  outcomes <- c(outcomes, check(
    "  the note: options left out, what is hollow, in at most NOTE_MAX_WORDS words",
    length(note) == 1 &&
      grepl(paste("Left out: the option no recommendation, and any option of a group",
                  "unbounded throughout."), note, fixed = TRUE) &&
      grepl("Hollow: without the barely identified coefficients.", note, fixed = TRUE) &&
      note_word_count <= NOTE_MAX_WORDS
  ))
  cat("    the note, at most ", note_word_count, " words: ", note, "\n", sep = "")
}
# The parts of a block's characteristics add up to the block's part, for every
# option and arm, so that the second figure splits the first; the largest gap
part_rows <- run_09$parts %>%
  filter(comparison == "house_main", !screened)
block_gaps <- part_rows %>%
  filter(kind == "characteristic") %>%
  mutate(block = unname(CHARACTERISTIC_BLOCKS[name])) %>%
  group_by(arm, technology, block) %>%
  summarise(sum_of_parts = sum(estimate), .groups = "drop") %>%
  left_join(part_rows %>%
              filter(kind == "block") %>%
              select(arm, technology, block = name, estimate),
            by = c("arm", "technology", "block"), relationship = "one-to-one") %>%
  mutate(gap = abs(sum_of_parts - estimate))
outcomes <- c(outcomes, check(
  paste0("the parts of a block's characteristics add up to the block's (",
         nrow(block_gaps), " blocks)"),
  nrow(block_gaps) == length(unlist(run_09$technologies)) * length(BLOCK_ORDER) &&
    all(block_gaps$gap < 1e-8 * pmax(1, abs(block_gaps$estimate)))
))
# The numbers of the text: one of each kind by its name, and one per part with
# its interval
numbers_09 <- run_09$numbers
part_of <- function(arm_name, option, part_name) {
  part_rows %>%
    filter(arm == arm_name, technology == option, name == part_name)
}
training_part <- part_of("fw", "Pelletheizung", "years_since_training")
prices_part <- part_of("nofw", "Hybridheizung", "Prices")
part_numbers <- grep("^(block|characteristic)Part", names(numbers_09), value = TRUE)
outcomes <- c(outcomes, check(
  "the numbers of the text: each part with its interval, under its name",
  length(part_numbers) == 2 * nrow(part_rows) &&
    numbers_09[["characteristicPartYearsSinceTrainingPelletFw"]] ==
      fmt_pct(training_part$estimate) &&
    numbers_09[["characteristicPartYearsSinceTrainingPelletFwInterval"]] ==
      interval_text(100 * training_part$ci_low, 100 * training_part$ci_high, 1) &&
    numbers_09[["blockPartPricesHybridNofw"]] == fmt_pct(prices_part$estimate)
))
# The shares behind the noise-adjusted one, each with the marks of its interval,
# and the largest over the options, with whose it is
adjusted_rows <- run_09$explained %>%
  filter(comparison == "house_main", measure == "share_adjusted",
         technology_2 == REFERENCE_OPTION)
unadjusted_row <- run_09$explained %>%
  filter(arm == "nofw", comparison == "house_main", measure == "share_residual",
         technology_1 == NONE_OPTION, technology_2 == REFERENCE_OPTION)
largest_row <- adjusted_rows %>%
  filter(estimate == max(estimate))
largest_upper <- "unbounded"
if (all(is.finite(adjusted_rows$ci_high))) {
  largest_upper <- fmt_pct(max(adjusted_rows$ci_high))
}
outcomes <- c(outcomes, check(
  "  the unadjusted share, and the largest noise-adjusted one with its upper bound",
  numbers_09[["explainedUnadjustedAllNoneNofw"]] ==
    fmt_pct(unadjusted_row$estimate) &&
    numbers_09[["explainedAdjustedAllLargest"]] == fmt_pct(largest_row$estimate) &&
    numbers_09[["explainedAdjustedAllLargestOf"]] ==
      paste0(OUTCOME_LABELS[[largest_row$technology_1]], ", ",
             ARM_LABELS[[largest_row$arm]]) &&
    numbers_09[["explainedAdjustedAllLargestUpper"]] == largest_upper
))
# Every share of an option and arm has its marks beside its interval, as 09
# saved them
share_names <- c(share_residual = "explainedUnadjustedAll",
                 noise_part = "explainedNoiseShareAll",
                 share_adjusted = "explainedAdjustedAll")
marks_right <- c()
for (measure_name in names(share_names)) {
  rows <- run_09$explained %>%
    filter(comparison == "house_main", measure == measure_name,
           technology_2 == REFERENCE_OPTION)
  for (k in seq_len(nrow(rows))) {
    expected <- paste0(if_else(isTRUE(rows$low_coverage[k]), "c", ""),
                       if_else(isTRUE(rows$one_sided[k]), "d", ""))
    expected <- if_else(expected == "", "none", expected)
    name <- paste0(share_names[[measure_name]],
                   OUTCOME_MACRO_NAMES[[rows$technology_1[k]]],
                   str_to_title(rows$arm[k]), "Marks")
    marks_right <- c(marks_right, numbers_09[[name]] == expected)
  }
}
outcomes <- c(outcomes, check(
  paste0("  the marks of each of the ", length(marks_right), " shares, as saved"),
  length(marks_right) == 3 * nrow(adjusted_rows) && all(marks_right)
))
# The median odds ratio at the same characteristics (Max, 2026-12-28): a number
# and its interval per option and arm, as 09 saved them
same_rows <- run_09$explained %>%
  filter(comparison == "house_main", measure == "mor_same",
         technology_2 == REFERENCE_OPTION)
same_right <- c()
for (k in seq_len(nrow(same_rows))) {
  name <- paste0("explainedMorSame", OUTCOME_MACRO_NAMES[[same_rows$technology_1[k]]],
                 str_to_title(same_rows$arm[k]))
  same_right <- c(same_right,
                  numbers_09[[name]] == fmt_num(same_rows$estimate[k], 2) &&
                    numbers_09[[paste0(name, "Interval")]] ==
                      interval_text(same_rows$ci_low[k], same_rows$ci_high[k], 2))
}
outcomes <- c(outcomes, check(
  paste0("  the median odds ratio at the same characteristics, each of ",
         length(same_right), " with its interval"),
  length(same_right) == nrow(adjusted_rows) && all(same_right) &&
    sum(startsWith(names(numbers_09), "explainedMorSame")) == 2 * nrow(adjusted_rows)
))
# The ticks of the figures with every option they show, over ranges from narrow to
# far beyond 0 to 100%: at most four, 0 among them, as the labels of more run
# into each other (r-reviewer, 2026-12-28: the figure above has four options,
# and its range is the plant's). The two series are the same, so there is one
ranges <- list(c(-0.2, 0.8), c(-0.4, 1.5), c(0, 0.6), c(-2, 3), c(-30, 25))
all_parts <- run_09$parts %>%
  filter(comparison == "house_main", kind == "block")
ticks_right <- c()
for (ends in ranges) {
  wide <- all_parts %>%
    mutate(estimate = mean(ends), ci_low = ends[1], ci_high = ends[2])
  figure_all <- figure_parts(wide, "block")
  drawn_all <- parts_figure(figure_all$shown, BLOCK_LABELS[BLOCK_ORDER])
  # ggplot_build(): the plot with its scales worked out; the ticks of the first
  # panel, NA where one lies outside the axis
  ticks <- ggplot_build(drawn_all$plot)$layout$panel_params[[1]]$x$breaks
  ticks <- ticks[!is.na(ticks)]
  ticks_right <- c(ticks_right, length(ticks) >= 2 && length(ticks) <= 4 && 0 %in% ticks &&
                     n_distinct(drawn_all$rows$technology) == 4 &&
                     !any(drawn_all$rows$screened))
}
outcomes <- c(outcomes, check(
  paste0("with every option and one series, two to four ticks (", length(ranges),
         " ranges)"),
  all(ticks_right)
))
# Their columns stay in the tables of the parts of their arms (15.5 (b)): the
# short label of each in the header row, where every column follows " & "
parts_text <- c()
for (arm_code in ARMS) {
  parts_text[[arm_code]] <- paste(
    readLines(table_files[[paste0("tab_explained_parts_", arm_code)]], encoding = "UTF-8"),
    collapse = " "
  )
}
column_of <- function(option) {
  paste0("& ", latex_text(label_of(option, OUTCOME_LABELS_SHORT, "outcome")))
}
outcomes <- c(outcomes, check(
  "the options left out keep their columns in the tables of the parts of their arms",
  grepl(column_of("Pelletheizung"), parts_text[["nofw"]], fixed = TRUE) &&
    grepl(column_of(NONE_OPTION), parts_text[["fw"]], fixed = TRUE) &&
    grepl(column_of(NONE_OPTION), parts_text[["nofw"]], fixed = TRUE)
))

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
for (id in names(expected_d)) {
  text <- str_squish(paste(readLines(table_files[[id]], encoding = "UTF-8"), collapse = " "))
  text <- gsub("\\", "", text, fixed = TRUE)
  found_marks <- bind_rows(found_marks, tibble(
    id = id,
    d_marks = str_count(text, fixed(MARK_ONE_SIDED)),
    c_marks = str_count(text, fixed(MARK_LOW_COVERAGE)),
    d_sentence = str_detect(text, fixed("d: draws all on one side.")),
    c_sentence = str_detect(text, fixed(paste0("c: coverage below ", 100 * LOW_COVERAGE,
                                               "%"))),
    not_measured_in_note = str_detect(text, fixed(paste0("coverage below ",
                                                         100 * LOW_COVERAGE,
                                                         "% or unmeasured."))),
    # The note with every planted mark on, its longest form in this run, counted
    # as tests/test_note_length.R counts it (r-reviewer, 2026-12-14)
    words = note_words(table_note(table_files[[id]]))
  ))
}
# The note of tab_blank_robustness gains "--: not estimated." where a robustness
# fit is missing, which this run need not reach: its two words are added where
# the sentence is off, so that the longest form is counted (r-reviewer,
# 2026-12-24)
robustness_note <- table_note(table_files[["tab_blank_robustness"]])
is_robustness <- found_marks$id == "tab_blank_robustness"
if (!str_detect(robustness_note, fixed("not estimated."))) {
  found_marks$words[is_robustness] <- found_marks$words[is_robustness] +
    note_words("--: not estimated.")
}
# And "Empty column: ..." where a comparison lies below the bar on the experts
# per parameter (2026-12-25), which the synthetic run reaches; its words are
# added should a run not reach it
empty_sentence <- paste0("Empty column: fewer than ", bar_planted,
                         " experts per parameter.")
if (!str_detect(robustness_note, fixed(empty_sentence))) {
  found_marks$words[is_robustness] <- found_marks$words[is_robustness] +
    note_words(empty_sentence)
}
outcomes <- c(outcomes, check(
  paste0("each table marks the rows it shows: d ", paste(expected_d, collapse = ", "),
         ", c ", paste(expected_c + unmeasured_counts, collapse = ", "), " (",
         paste(names(expected_d), collapse = ", "), ")"),
  identical(found_marks$id, names(expected_d)) &&
    all(found_marks$d_marks == expected_d) &&
    all(found_marks$c_marks == expected_c + unmeasured_counts)
))
outcomes <- c(outcomes, check(
  "each note explains c and d, \"or unmeasured\" only where it shows that row",
  all(found_marks$d_sentence) && all(found_marks$c_sentence) &&
    all(found_marks$not_measured_in_note == (unmeasured_counts > 0))
))
outcomes <- c(outcomes, check(
  paste0("with the marks planted, each table's note holds at most ", NOTE_MAX_WORDS,
         " words (", paste0(found_marks$id, " ", found_marks$words, collapse = ", "), ")"),
  all(found_marks$words <= NOTE_MAX_WORDS)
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

# 5b. The column of the experts without a blank against the bar ---------------
# 09's verdict by hand: the comparison of fits on a subsample of the experts is
# shown where the thinner of its two fits, the one with the more parameters,
# has at least the bar of experts per parameter (planted here); the other
# comparison is of every expert and is always shown. pmax(): the larger of two
# values, row by row.
cat("\nThe comparison on the experts without a blank against the bar of ",
    bar_planted, " experts per parameter, planted at arm fw's:\n", sep = "")
bar_rows <- run_09$robustness_fits %>%
  left_join(run_09$ROBUSTNESS_COMPARISONS %>%
              select(comparison, same_sample),
            by = "comparison", relationship = "many-to-one") %>%
  mutate(per_parameter = experts / pmax(parameters_smaller, parameters_larger),
         expected = same_sample | per_parameter >= bar_planted)
print(as.data.frame(bar_rows %>%
                      select(arm, comparison, experts, parameters_smaller,
                             parameters_larger, per_parameter, shown)),
      row.names = FALSE)
on_subsample <- bar_rows %>%
  filter(!same_sample)
outcomes <- c(outcomes, check(
  paste0("09 shows a comparison on a subsample of the experts only at the bar, by hand; ",
         "the run reaches both verdicts (shown: ",
         paste(on_subsample$arm[on_subsample$shown], collapse = ", "), "; not: ",
         paste(on_subsample$arm[!on_subsample$shown], collapse = ", "), ")"),
  length(run_09$robustness_problems) == 0 &&
    nrow(bar_rows) == length(ARMS) * nrow(run_09$ROBUSTNESS_COMPARISONS) &&
    identical(bar_rows$shown, bar_rows$expected) &&
    any(on_subsample$shown) && !all(on_subsample$shown)
))
outcomes <- c(outcomes, check(
  "the comparison of arm fw, exactly at the bar, is shown: \"at least\" the bar",
  identical(run_09$MIN_EXPERTS_PER_PARAMETER, bar_planted) &&
    sum(on_subsample$arm == "fw" & on_subsample$per_parameter == bar_planted &
          on_subsample$shown) == 1
))
# The numbers of the text: the bar; per arm the experts and the experts per
# parameter of the comparison, shown or not; per option its share, "--" with
# "--" as its interval where the column is not shown
numbers_right <- run_09$numbers[["robustnessMinExpertsPerParameter"]] ==
  as.character(bar_planted)
for (i in seq_len(nrow(on_subsample))) {
  arm_suffix <- str_to_title(on_subsample$arm[i])
  numbers_right <- numbers_right &&
    run_09$numbers[[paste0("robustnessExpertsComplete", arm_suffix)]] ==
      fmt_int(on_subsample$experts[i]) &&
    run_09$numbers[[paste0("robustnessPerParameterComplete", arm_suffix)]] ==
      fmt_num(on_subsample$experts[i] / on_subsample$parameters_larger[i], 2)
  for (option in run_09$technologies[[on_subsample$arm[i]]]) {
    name <- paste0("explainedAdjustedComplete", OUTCOME_MACRO_NAMES[[option]], arm_suffix)
    is_blank <- run_09$numbers[[name]] == "--" &&
      run_09$numbers[[paste0(name, "Interval")]] == "--"
    numbers_right <- numbers_right && is_blank == !on_subsample$shown[i]
  }
}
outcomes <- c(outcomes, check(
  paste0("the numbers of the text: the bar, each arm's experts and experts per parameter, ",
         "and \"--\" for every share of a column that is not shown"),
  numbers_right
))
# The table: its note gives the bar where a column is empty, and the rows of
# the options of an arm below the bar end with an empty cell, the estimate's
# and the interval's (the comparison on the experts without a blank is the last
# column, and no fit is missing, so no other cell of that column is empty)
robustness_lines <- readLines(table_files[["tab_blank_robustness"]], encoding = "UTF-8")
empty_last_cells <- sum(str_detect(robustness_lines, "&\\s*\\\\\\\\\\s*$"))
options_not_shown <- 0
for (arm_name in on_subsample$arm[!on_subsample$shown]) {
  options_not_shown <- options_not_shown + length(run_09$technologies[[arm_name]])
}
outcomes <- c(outcomes, check(
  paste0("tab_blank_robustness: the note gives the bar, and the ", 2 * options_not_shown,
         " cells of the options of the arm below it are empty"),
  str_detect(robustness_note, fixed(empty_sentence)) == any(!on_subsample$shown) &&
    run_09$ROBUSTNESS_COMPARISONS$comparison[nrow(run_09$ROBUSTNESS_COMPARISONS)] ==
      "complete_cases" &&
    empty_last_cells == 2 * options_not_shown
))

# 6. The verdict ---------------------------------------------------------------
if (!all(outcomes)) {
  stop(sum(!outcomes), " of ", length(outcomes),
       " checks of R_paper/tests/test_explained_branches.R failed")
}
cat("\nAll", length(outcomes), "checks passed\n")
