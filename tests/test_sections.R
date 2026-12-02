################################################################################
# test_sections.R — the sections of the questions and the vignettes (Blocks D to
#                   P) on the synthetic data: on the full sample and on sub-samples
# Inputs : experts.rds, vignettes.rds of a synthetic run (tests/simulate_data.R,
#          R/run_cleaning.R)
# Outputs: in OUTPUT_DIR/test_sections/, removed at the start of a run
# Checks : every exhibit file exists and has its row in the list, and the other way
#          round; no German answer and no unescaped percent sign in a table; small
#          cells are shown; a few numbers against a second computation; the
#          probabilities of agreement against a computation by hand; the check of
#          the draw catches a vignette shown twice
################################################################################
# From the project root, in a session with CLAUDECODE=1:
#   Rscript tests/test_sections.R

source(file.path("R", "setup.R"))
if (!USE_SYNTHETIC_DATA) {
  stop("tests/test_sections.R is for synthetic data")
}
experts_all <- readRDS(file.path(CLEAN_DATA_DIR, "experts.rds"))
vignettes_all <- readRDS(file.path(CLEAN_DATA_DIR, "vignettes.rds"))
test_dir <- file.path(OUTPUT_DIR, "test_sections")
unlink(test_dir, recursive = TRUE)

# 1. Helpers -------------------------------------------------------------------
n_failed <- 0
report <- function(what, is_ok, detail = "") {
  cat(sprintf("%-68s %s %s\n", what, if (is_ok) "PASS" else "*** FAIL ***", detail))
  if (!is_ok) {
    # <<-: changes n_failed outside this function
    n_failed <<- n_failed + 1
  }
}

#' The folders of a run, created
make_dirs <- function(name) {
  output_dir <- file.path(test_dir, name)
  dirs <- list(output_dir = output_dir,
               tables = file.path(output_dir, "tables"),
               figures = file.path(output_dir, "figures"),
               maps = file.path(output_dir, "maps"))
  for (folder in dirs) {
    dir.create(folder, recursive = TRUE, showWarnings = FALSE)
  }
  dirs
}

#' Runs all sections on one sample into a folder of its own
run_sections <- function(experts, vignettes, name) {
  dirs <- make_dirs(name)
  exhibits <- bind_rows(
    section_experts_firms(experts, dirs),
    section_market(experts, dirs),
    section_prices_beliefs(experts, dirs),
    section_barriers_criteria(experts, dirs),
    section_preferences(experts, dirs),
    section_heating_context(experts, dirs),
    section_vignettes(experts, vignettes, dirs),
    section_draw(experts, vignettes, dirs),
    section_agreement(experts, vignettes, dirs),
    section_slopes(experts, vignettes, dirs),
    section_validation(experts, vignettes, dirs),
    section_staircases(experts, dirs),
    section_arms_course(experts, dirs)
  )
  list(exhibits = exhibits, output_dir = dirs$output_dir)
}

#' What every run must satisfy: the list and the folders agree, tables are clean
check_run <- function(run, name) {
  exhibits <- run$exhibits
  on_disk <- list.files(run$output_dir, recursive = TRUE)
  report(paste0(name, ": every exhibit of the list exists"),
         all(exhibits$file %in% on_disk),
         paste(setdiff(exhibits$file, on_disk), collapse = ", "))
  report(paste0(name, ": every file is in the list"),
         all(on_disk %in% exhibits$file),
         paste(setdiff(on_disk, exhibits$file), collapse = ", "))
  report(paste0(name, ": no file twice in the list"),
         !any(duplicated(exhibits$file)))
  # "slides": a shorter version of a table for a slide (exhibit_row(), 2026-12-02)
  report(paste0(name, ": every row names a block, a caption and a placement"),
         all(exhibits$block != "" & exhibits$caption != "" &
               exhibits$placement %in% c("main", "appendix", "slides")))

  # The file name follows the convention
  prefix <- c(table = "tables/tab_", figure = "figures/fig_", map = "maps/map_")
  ending <- c(table = ".tex", figure = ".pdf", map = ".pdf")
  expected <- paste0(prefix[exhibits$type], exhibits$id, "_",
                     group_slug(exhibits$group), ending[exhibits$type])
  report(paste0(name, ": file names follow the convention"),
         all(expected == exhibits$file),
         paste(exhibits$file[expected != exhibits$file], collapse = ", "))

  table_files <- file.path(run$output_dir,
                           exhibits$file[exhibits$type == "table"])
  n_percent <- 0
  german_found <- character(0)
  for (table_file in table_files) {
    lines <- readLines(table_file, encoding = "UTF-8")
    n_percent <- n_percent + sum(grepl("(^|[^\\\\])%", lines))
    for (word in GERMAN_ANSWERS) {
      if (any(grepl(word, lines, fixed = TRUE))) {
        german_found <- c(german_found, paste0(basename(table_file), ": ", word))
      }
    }
  }
  report(paste0(name, ": percent signs escaped in all tables"), n_percent == 0)
  report(paste0(name, ": no German answer in a table"), length(german_found) == 0,
         paste(german_found, collapse = "; "))
}

# Every German answer of labels.R that is not also an English word or a name
GERMAN_ANSWERS <- setdiff(
  c(names(REVENUE_LABELS), names(RADIUS_LABELS), names(DISTRICT_HEATING_LABELS),
    names(EDUCATION_LABELS), names(CUSTOMER_LABELS), names(TECHNOLOGY_LABELS),
    names(OWN_HEATING_LABELS), names(EXPECTATION_LABELS), names(COST_LABELS),
    names(CRITERION_LABELS), "Nicht Gewählt", "Sonstige", DESIGN_LEVELS$level),
  c("1970", "2000", "120", "70", "200")
)

#' The table of a run as lines of cells: list of character vectors, by row label
table_row <- function(run, file, row_label) {
  lines <- readLines(file.path(run$output_dir, "tables", file), encoding = "UTF-8")
  line <- lines[grepl(row_label, lines, fixed = TRUE)][1]
  line <- sub("\\\\\\\\$", "", line)
  trimws(strsplit(line, "&", fixed = TRUE)[[1]])
}
number_of <- function(cell) {
  as.numeric(gsub("[^0-9.-]", "", cell))
}

# 2. The design the labels rely on ---------------------------------------------
# These checks stand here, and not in the section, as the design is a fixed file
words_of_demand <- c("120" = "teilsaniert", "70" = "vollständig saniert",
                     "200" = "nicht saniert")
is_matching <- logical(length(words_of_demand))
for (k in seq_along(words_of_demand)) {
  demand <- names(words_of_demand)[k]
  renovation <- vignettes_all$att_renovation[vignettes_all$att_heat_demand == demand]
  is_matching[k] <- length(renovation) > 0 &&
    all(grepl(words_of_demand[k], renovation, fixed = TRUE))
}
report("heat demand and renovation are the same split", all(is_matching))
report("no house built in 2000 that was never renovated",
       !any(vignettes_all$att_build_year == "2000" &
              vignettes_all$att_heat_demand == "200"))
report("no house built in 2000 with oil heating",
       !any(vignettes_all$att_build_year == "2000" &
              vignettes_all$att_current_heating == "Ölheizung"))

# 3. The full sample -----------------------------------------------------------
full_run <- run_sections(experts_all, vignettes_all, "full")
check_run(full_run, "full sample")
full <- full_run$exhibits
cat("\nExhibits of the full sample:\n")
print(count(full, block, type))
print(count(full, placement))

# The text of the figures and maps, if pdftotext is there. Sys.which(): the path of
# a program, "" if it is not installed; nzchar(): is the text not empty?
if (nzchar(Sys.which("pdftotext"))) {
  german_in_figures <- character(0)
  figure_files <- file.path(full_run$output_dir, full$file[full$type != "table"])
  for (figure_file in figure_files) {
    # system2(stdout = TRUE): the output of the command as lines of text;
    # shQuote(): quotes a path, which can hold spaces
    figure_text <- system2("pdftotext",
                           c("-enc", "UTF-8", shQuote(figure_file), "-"),
                           stdout = TRUE)
    figure_text <- paste(figure_text, collapse = " ")
    for (word in GERMAN_ANSWERS) {
      if (grepl(word, figure_text, fixed = TRUE)) {
        german_in_figures <- c(german_in_figures,
                               paste0(basename(figure_file), ": ", word))
      }
    }
  }
  report("full sample: no German answer in a figure or map",
         length(german_in_figures) == 0, paste(german_in_figures, collapse = "; "))
}

expected_ids <- c(
  "experts", "experts_groups", "experts_state", "market", "technology_shares",
  "technology_shares_groups", "prices", "prices_groups", "price_distribution",
  "price_expectations", "price_tests", "carbon_price", "price_state_gas",
  "price_state_hpelec", "barriers_renewable", "barriers_district_heating",
  "barriers_conventional", "barriers", "customer_criteria", "customer_weights",
  "preferences", "preference_distribution", "own_heating", "heating_context",
  "heating_context_groups", "district_heating_state", "degree_days", "design",
  "balance", "recommendations", "recommendations_groups",
  "recommendations_couple_age", "recommendations_income",
  "recommendations_current_heating", "recommendations_replacement_timing",
  "recommendations_build_year", "recommendations_heat_demand",
  "recommendations_heat_distribution", "arms", "within_expert",
  "within_expert_groups", "position", "investment_cost"
)
# The measures of the answers without a model (Session B, 2026-11-28)
new_ids <- c(
  "vignette_draw", "draw_balance", "agreement", "effect_sizes",
  "effect_sizes_groups", "variance_split", "agreement_groups", "house_part_fw",
  "house_part_nofw", "expert_part_fw", "expert_part_nofw", "region_part",
  "experts_per_region", "answer_counts", "answer_counts_fw", "answer_counts_nofw",
  "vignette_ranking", "slopes", "slope_coefficients_fw", "slope_coefficients_nofw",
  "validation", "validation_technologies", "validation_bafa", "staircases",
  "staircase_age",
  "arm_state", "arm_terms", "course",
  # The heat pump's share among the own recommendations and installations by
  # state, and the ranking of the vignettes per arm for a slide (Max, 2026-12-02)
  "heat_pump_recommended_state", "heat_pump_installed_state",
  "vignette_ranking_fw", "vignette_ranking_nofw"
)
expected_ids <- c(expected_ids, new_ids)
report("all exhibits of the brief are there", all(expected_ids %in% full$id),
       paste(setdiff(expected_ids, full$id), collapse = ", "))

# Four versions, unless the brief says all experts only
one_version <- c(
  "experts_groups", "experts_state", "technology_shares_groups", "prices_groups",
  "price_tests", "price_state_gas", "price_state_hpelec", "heating_context_groups",
  "district_heating_state", "degree_days", "design", "balance",
  "recommendations_groups", "arms", "within_expert_groups", "position",
  setdiff(new_ids, "staircases")
)
versions <- full %>%
  distinct(id, group) %>%
  count(id)
report("four versions, except those for all experts only",
       all(versions$n[versions$id %in% one_version] == 1) &&
         all(versions$n[!(versions$id %in% one_version)] == 4))

# Placement: a group version is never in the main part, the comparison is
is_group_version <- full$group != ALL_EXPERTS
report("group versions are in the appendix",
       all(full$placement[is_group_version] == "appendix"))
main_ids <- c("experts", "experts_groups", "technology_shares",
              "technology_shares_groups", "prices", "prices_groups",
              "price_expectations", "barriers_renewable", "customer_criteria",
              "own_heating", "heating_context", "heating_context_groups",
              "district_heating_state", "design", "recommendations",
              "recommendations_groups", "arms", "within_expert",
              "within_expert_groups", "agreement", "effect_sizes", "slopes",
              "validation", "validation_bafa")
placed_main <- full %>%
  filter(placement == "main") %>%
  distinct(id) %>%
  pull(id)
# setequal(): the same elements, in any order
report("the main part is what the brief says", setequal(placed_main, main_ids),
       paste(c(setdiff(placed_main, main_ids), setdiff(main_ids, placed_main)),
             collapse = ", "))

# 4. A few numbers against a second computation --------------------------------
cells <- table_row(full_run, "tab_prices_all.tex", "Gas")
mean_gas_price <- mean(experts_all$price_gas_kwh, na.rm = TRUE)
report("mean gas price", abs(number_of(cells[3]) - mean_gas_price) < 0.051)
report("N of the gas price",
       number_of(cells[2]) == sum(!is.na(experts_all$price_gas_kwh)))

cells <- table_row(full_run, "tab_experts_all.tex", "Year training was completed")
report("a year has no thousands separator in its statistics",
       !grepl(",", cells[3], fixed = TRUE) && !grepl(",", cells[6], fixed = TRUE))

answered_q19a <- experts_all$barr_ren_funds[!is.na(experts_all$barr_ren_funds)]
cells <- table_row(full_run, "tab_barriers_all.tex", "Customers lack the funds")
report("share of a barrier",
       abs(number_of(cells[2]) - 100 * mean(answered_q19a == "Ja")) < 0.051)

answered <- vignettes_all %>%
  filter(!is.na(vig_rec), !is.na(vig_arm))
cells <- table_row(full_run, "tab_recommendations_all.tex", "Heat pump")
n_hp_fw <- sum(answered$vig_rec == "Wärmepumpe" & answered$vig_arm == "fw")
report("heat pumps recommended in the arm with district heating",
       number_of(cells[2]) == n_hp_fw)

six_answered <- answered %>%
  group_by(resp_uid) %>%
  summarise(n_answered = n(), n_technologies = n_distinct(vig_rec)) %>%
  filter(n_answered == N_VIGNETTES)
cells <- table_row(full_run, "tab_within_expert_all.tex",
                   "Technologies recommended")
report("experts with six vignettes, and their technologies",
       number_of(cells[2]) == nrow(six_answered) &&
         abs(number_of(cells[3]) - mean(six_answered$n_technologies)) < 0.0051)

# The weights of Q28 sum to 100 within a table, up to rounding
weight_means <- numeric(0)
for (criterion_label in CRITERION_LABELS) {
  cells <- table_row(full_run, "tab_customer_weights_all.tex", criterion_label)
  weight_means <- c(weight_means, number_of(cells[3]))
}
report("the mean weights of Q28 sum to 100", abs(sum(weight_means) - 100) < 0.5,
       paste("sum", sum(weight_means)))

# The G-test against the same statistic from a second formula. chisq.test(): R's own
# Pearson test, with the expected counts
test_answers <- experts_all %>%
  filter(!is.na(expert_group), !is.na(pexp_gas))
counts <- table(droplevels(test_answers$expert_group),
                droplevels(test_answers$pexp_gas))
cells <- table_row(full_run, "tab_price_tests_all.tex", "Gas")
pearson_test <- suppressWarnings(chisq.test(counts))
observed <- as.vector(counts)
expected <- as.vector(pearson_test$expected)
has_count <- observed > 0
g_by_hand <- 2 * sum(observed[has_count] *
                       log(observed[has_count] / expected[has_count]))
report("G statistic of gas", abs(number_of(cells[3]) - g_by_hand) < 0.051)
cramers_v <- sqrt(unname(pearson_test$statistic) /
                    (sum(counts) * (min(dim(counts)) - 1)))
report("Cramér's V of gas", abs(number_of(cells[5]) - cramers_v) < 0.00051)

# The balance of the design against chisq.test(), in the title of the panel
balance_data <- answered %>%
  filter(!is.na(expert_group)) %>%
  mutate(cell = paste(vig_arm, expert_group))
balance_test <- suppressWarnings(
  chisq.test(table(balance_data$att_couple_age, balance_data$cell))
)
cells <- table_row(full_run, "tab_balance_all.tex", "Age of the couple")
p_in_table <- number_of(sub(".*p = ([0-9.]+).*", "\\1", cells[1]))
report("p-value of the balance of an attribute",
       abs(p_in_table - unname(balance_test$p.value)) < 0.00051,
       paste("table", p_in_table, "chisq.test", round(balance_test$p.value, 3)))

# 4b. The measures of the answers without a model -------------------------------
# The probabilities of agreement by hand (heterogeneity note 8.4). Four experts and
# three vignettes of the arm with district heating:
#   A: vignette 1 heat pump, 2 heat pump, 3 gas;  B: 1 heat pump, 2 pellets;
#   C: 1 gas, 3 gas;  D: 2 heat pump, 3 gas.
# Two experts, the same house: vignette 1 has 1 agreeing pair of 3, vignette 2 1
# of 3, vignette 3 3 of 3: (1/3 + 1/3 + 1) / 3 = 5/9; of the heat pump alone
# (1/3 + 1/3 + 0) / 3 = 2/9. The same expert, two houses: A 1 pair of 3, B 0 of
# 1, C 1 of 1, D 0 of 1: (1/3 + 0 + 1 + 0) / 4 = 1/3. Chance: of the 30 pairs of
# answers of different experts, 5 agree on the heat pump and 5 on gas, 10/30 =
# 1/3. Chance at two different houses, the benchmark of the same expert, counts
# each expert once, every answer weighted by one over the expert's answers (A
# 1/3, the others 1/2): the pairs of A with B, C or D, 4 each at two different
# houses of weight 1/6, hold 1 agreeing pair each; B-C, B-D and C-D, 3 each of
# weight 1/4, hold 0, 1 and 1. (3/6 + 2/4) / (12/6 + 9/4) = 4/17. Fleiss' kappa:
# (5/9 - 1/3) / (1 - 1/3) = 1/3.
design_attributes <- unique(DESIGN_LEVELS$attribute)
design_rows <- vignettes_all %>%
  filter(vignette_id %in% 1:3) %>%
  select(vignette_id, starts_with("att_")) %>%
  distinct()
hand_answers <- tribble(
  ~resp_uid, ~vignette_id, ~vig_rec,
  "A",       1,            "Wärmepumpe",
  "A",       2,            "Wärmepumpe",
  "A",       3,            "Gasheizung",
  "B",       1,            "Wärmepumpe",
  "B",       2,            "Pelletheizung",
  "C",       1,            "Gasheizung",
  "C",       3,            "Gasheizung",
  "D",       2,            "Wärmepumpe",
  "D",       3,            "Gasheizung"
) %>%
  mutate(vignette_id = as.integer(vignette_id),
         vig_arm = factor("fw", levels = c("nofw", "fw")),
         vig_rec = factor(vig_rec, levels = names(TECHNOLOGY_LABELS))) %>%
  left_join(design_rows, by = "vignette_id", relationship = "many-to-one")
hand <- prepare_answers(tibble(resp_uid = c("A", "B", "C", "D")), hand_answers,
                        "fw", regressions = FALSE)
hand_core <- agreement_core(hand, rep(1, 4))
hand_measures <- answer_measures(hand, rep(1, 4))
report("agreement by hand: two experts, the same house",
       abs(sum(hand_core$house) - 5 / 9) < 1e-12, sum(hand_core$house))
report("agreement by hand: the heat pump at the same house",
       abs(hand_core$house[["Heat pump"]] - 2 / 9) < 1e-12)
report("agreement by hand: the same expert, two houses",
       abs(sum(hand_core$expert) - 1 / 3) < 1e-12, sum(hand_core$expert))
report("agreement by hand: chance",
       abs(sum(hand_core$chance) - 1 / 3) < 1e-12, sum(hand_core$chance))
report("agreement by hand: chance at two different houses, each expert once",
       abs(sum(hand_core$chance_houses) - 4 / 17) < 1e-12, sum(hand_core$chance_houses))
report("agreement by hand: Fleiss' kappa",
       abs(hand_measures[["agreement.kappa_house"]] - 1 / 3) < 1e-12)
# A bootstrap replicate that draws A twice and D never: the two copies of A never
# form a pair. Vignette 1: A, A, B on the heat pump and C on gas, 2 agreeing pairs
# of 5; vignette 2: A, A and B, 0 of 2; vignette 3: A, A and C, 2 of 2:
# (2/5 + 0 + 1) / 3 = 7/15. The same expert: (2 x 1/3 + 0 + 1) / 4 = 5/12.
weighted_core <- agreement_core(hand, c(2, 1, 1, 0))
report("agreement with weights: the copies of an expert do not pair",
       abs(sum(weighted_core$house) - 7 / 15) < 1e-12, sum(weighted_core$house))
report("agreement with weights: the same expert, two houses",
       abs(sum(weighted_core$expert) - 5 / 12) < 1e-12)
# The table writes the estimate of the section
hand_dirs <- make_dirs("agreement_by_hand")
hand_run <- list(
  exhibits = section_agreement(tibble(resp_uid = c("A", "B", "C", "D")),
                               hand_answers, hand_dirs),
  output_dir = hand_dirs$output_dir
)
cells <- table_row(hand_run, "tab_agreement_all.tex", "Two experts, the same house")
report("agreement by hand: the table", cells[2] == fmt_pct(5 / 9), cells[2])

# The region's part (note 8.6) against a sum over every pair of answers: each
# answer as its deviation from the arm's share among the experts in a district
# with two experts or more; per district, the mean product of the pairs of two of
# its experts at two different houses; their average with each expert counted
# once, less the mean product of any two of these experts at two different
# houses. Forty experts of the arm with district heating: one without a
# district, one alone in a district, and the others in four districts of unequal
# size, under the weights of a bootstrap replicate: two experts drawn twice, who
# never pair with their copies, and two not drawn, one of whom leaves the other
# expert of a two-expert district alone.
region_ids <- vignettes_all %>%
  filter(vig_arm == "fw", !is.na(vig_rec)) %>%
  distinct(resp_uid) %>%
  slice(1:40) %>%
  pull(resp_uid)
region_experts <- tibble(
  resp_uid = region_ids,
  nuts3 = c(NA, "DE110", rep("DE111", 19), rep("DE112", 10), rep("DE113", 6),
            rep("DE114", 2), "DE115"),
  bundesland = "Baden-Württemberg"
)
region_answers <- vignettes_all %>%
  filter(resp_uid %in% region_ids, vig_arm == "fw", !is.na(vig_rec))
region_prepared <- prepare_answers(region_experts, region_answers, "fw",
                                   regressions = FALSE)
# setNames(): the weights named by the experts
weight_of <- setNames(rep(1, 40), region_ids)
weight_of[region_ids[c(5, 25)]] <- 2
weight_of[region_ids[c(3, 38)]] <- 0
region_weights <- unname(weight_of[region_prepared$expert_ids])
region_measures <- answer_measures(region_prepared, region_weights)
# One row and column per answer: its expert, house and district; only the
# experts drawn in a district with two of them drawn
answer_expert <- region_prepared$answer_expert
answer_vignette <- region_prepared$answer_vignette
expert_district <- region_prepared$region$district
drawn_per_district <- tabulate(expert_district[region_weights > 0 & expert_district > 0])
used_districts <- which(drawn_per_district >= 2)
expert_weight <- region_weights * (expert_district %in% used_districts)
answer_district <- expert_district[answer_expert]
answer_weight <- expert_weight[answer_expert]
shares <- colSums(region_prepared$Y * answer_weight) / sum(answer_weight)
deviations <- region_prepared$Y - matrix(shares, nrow = nrow(region_prepared$Y),
                                         ncol = length(shares), byrow = TRUE)
# outer(): every answer against every answer
pair_weight <- outer(answer_weight, answer_weight) *
  outer(answer_expert, answer_expert, "!=") *
  outer(answer_vignette, answer_vignette, "!=")
expected_var_b <- numeric(length(shares))
for (k in seq_along(shares)) {
  products <- outer(deviations[, k], deviations[, k]) * pair_weight
  weighted_means <- 0
  for (d in used_districts) {
    in_d <- outer(answer_district == d, answer_district == d, "&")
    weighted_means <- weighted_means + sum(expert_weight[expert_district == d]) *
      sum(products[in_d]) / sum(pair_weight[in_d])
  }
  expected_var_b[k] <- weighted_means / sum(expert_weight) -
    sum(products) / sum(pair_weight)
}
got_var_b <- region_measures[paste0("var_b_district.", region_prepared$outcomes)]
# signif(): the largest difference, to two digits
report("region's part: against a sum over every pair of answers",
       length(used_districts) == 3 && all(abs(got_var_b - expected_var_b) < 1e-12),
       paste(signif(max(abs(got_var_b - expected_var_b)), 2)))

# The case that set the old estimator off (Session A, 2026-11-30): one district
# of 300 experts who recommend a heat pump with 80% and pellets otherwise, and
# 150 districts of 2 experts at 50%, every expert six different vignettes of the
# design. With each expert counted once, half and half, the regions' means vary
# by 0.25 x 0.3^2 = 0.0225 for each of the two outcomes, 0.045 in all. The
# uncentred pairs of the regions pooled, as until 2026-11-30, weight the large
# district by the square of its experts: 0.8^2 + 0.2^2 = 0.68 within the regions
# against 0.5 between them, about 0.18.
design_all <- vignettes_all %>%
  select(vignette_id, starts_with("att_")) %>%
  distinct()
big_small_experts <- tibble(
  resp_uid = paste0("R", 1:600),
  nuts3 = c(rep("BIG", 300), paste0("S", rep(1:150, each = 2))),
  p_heat_pump = c(rep(0.8, 300), rep(0.5, 300))
)
set.seed(20261130)
big_small_answers <- tibble()
for (k in seq_len(nrow(big_small_experts))) {
  is_heat_pump <- runif(N_VIGNETTES) < big_small_experts$p_heat_pump[k]
  big_small_answers <- bind_rows(big_small_answers, tibble(
    resp_uid = big_small_experts$resp_uid[k],
    vignette_id = sample(design_all$vignette_id, N_VIGNETTES),
    vig_rec = if_else(is_heat_pump, "Wärmepumpe", "Pelletheizung")
  ))
}
big_small_answers <- big_small_answers %>%
  mutate(vig_arm = factor("fw", levels = c("nofw", "fw")),
         vig_rec = factor(vig_rec, levels = names(TECHNOLOGY_LABELS))) %>%
  left_join(design_all, by = "vignette_id", relationship = "many-to-one")
big_small <- prepare_answers(big_small_experts, big_small_answers, "fw",
                             regressions = FALSE)
big_small_measures <- answer_measures(big_small, rep(1, 600))
big_small_var_b <- sum(big_small_measures[paste0("var_b_district.",
                                                 big_small$outcomes)])
# The old estimator, for the record: the agreeing pairs within the regions at two
# different houses, pooled, against those of two regions
big_small_core <- agreement_core(big_small, rep(1, 600))
big_small_region <- big_small$region$district
big_small_cell <- big_small$cell$district
big_small_answer <- rep(1, length(big_small$answer_expert))
old_same_pairs <- sum(rowsum(big_small$n_answers, big_small_region)^2 -
                        rowsum(big_small$n_answers^2, big_small_region)) -
  sum(rowsum(big_small_answer, big_small_cell)^2 -
        rowsum(big_small_answer, big_small_cell))
old_same_agree <- sum(rowsum(big_small$M, big_small_region)^2 -
                        rowsum(big_small$M^2, big_small_region)) -
  sum(rowsum(big_small$Y, big_small_cell)^2 - rowsum(big_small$Y, big_small_cell))
old_other_pairs <- big_small_core$all_pairs - big_small_core$same_house_pairs -
  old_same_pairs
old_other_agree <- sum(big_small_core$all_agree) -
  sum(big_small_core$same_house_agree) - old_same_agree
old_var_b <- old_same_agree / old_same_pairs - old_other_agree / old_other_pairs
report("region's part: the case sets the pooled uncentred pairs off",
       old_var_b > 0.1, round(old_var_b, 3))
report("region's part: regions of unequal size give their variance",
       abs(big_small_var_b - 0.045) < 0.012, round(big_small_var_b, 4))

# A share of a variance too close to 0 is "--" (Max, 2026-11-30): with a
# threshold no variance meets, every share of the house part, the expert part
# and the regions is "--"; with the default, the expert part shows a share (the
# synthetic house effects are too small to)
share_min_se <- SHARE_MIN_SE
SHARE_MIN_SE <- 1e9
strict_dirs <- make_dirs("share_threshold")
strict_run <- list(exhibits = section_agreement(experts_all, vignettes_all,
                                                strict_dirs),
                   output_dir = strict_dirs$output_dir)
SHARE_MIN_SE <- share_min_se
for (strict_table in c("tab_house_part_fw_all.tex", "tab_expert_part_fw_all.tex",
                       "tab_region_part_all.tex")) {
  row_label <- c(tab_house_part_fw_all.tex = "Main effects of all attributes",
                 tab_expert_part_fw_all.tex = "All research terms",
                 tab_region_part_all.tex = "All recommendations")[[strict_table]]
  # The row must be found: all() of nothing is TRUE
  cells <- table_row(strict_run, strict_table, row_label)
  report(paste("a share of a variance too close to 0 is --:", strict_table),
         length(cells) > 1 && all(cells[-1] == "--"),
         paste(cells[-1], collapse = " "))
}
cells <- table_row(full_run, "tab_expert_part_fw_all.tex", "All research terms")
report("the default threshold shows a share of the expert part",
       any(grepl("[0-9]", cells[-1])), paste(cells[-1], collapse = " "))

# The check of the draw catches a vignette shown twice: an expert of the arm
# with district heating who answered all six gets the vignette of position 1
# again at position 2, with its attributes. The counter of the table must show
# it, and the measures of that arm, which rest on six different houses, stop.
stressed <- vignettes_all
six_in_fw <- stressed %>%
  filter(vig_arm == "fw", !is.na(vig_rec)) %>%
  count(resp_uid) %>%
  filter(n == N_VIGNETTES)
twice_uid <- six_in_fw$resp_uid[1]
first_row <- which(stressed$resp_uid == twice_uid & stressed$vig_num == 1)
second_row <- which(stressed$resp_uid == twice_uid & stressed$vig_num == 2)
for (column in c("vignette_id", names(stressed)[str_detect(names(stressed), "^att_")])) {
  stressed[[column]][second_row] <- stressed[[column]][first_row]
}
# ... and an expert of the arm without district heating who answered all six
# leaves the second unanswered: a skipped vignette before answered ones
six_in_nofw <- stressed %>%
  filter(vig_arm == "nofw", !is.na(vig_rec)) %>%
  count(resp_uid) %>%
  filter(n == N_VIGNETTES)
gap_row <- which(stressed$resp_uid == six_in_nofw$resp_uid[1] & stressed$vig_num == 2)
stressed$vig_rec[gap_row] <- NA
stressed_dirs <- make_dirs("stressed_draw")
stressed_run <- list(exhibits = section_draw(experts_all, stressed, stressed_dirs),
                     output_dir = stressed_dirs$output_dir)
check_run(stressed_run, "vignette twice")
cells <- table_row(stressed_run, "tab_vignette_draw_all.tex",
                   "Experts with a vignette drawn twice")
report("the check of the draw catches a vignette drawn twice",
       cells[2] == "1" && cells[3] == "0", paste(cells[2:3], collapse = ", "))
cells <- table_row(stressed_run, "tab_vignette_draw_all.tex",
                   "Experts with a vignette answered twice")
report("the check of the draw catches a vignette answered twice",
       cells[2] == "1" && cells[3] == "0", paste(cells[2:3], collapse = ", "))
cells <- table_row(stressed_run, "tab_vignette_draw_all.tex",
                   "Experts with an unanswered vignette before an answered one")
report("the check of the draw catches a skipped vignette",
       cells[2] == "0" && cells[3] == "1", paste(cells[2:3], collapse = ", "))
cells <- table_row(full_run, "tab_vignette_draw_all.tex",
                   "Experts with a vignette drawn twice")
report("the synthetic draw has no vignette twice",
       cells[2] == "0" && cells[3] == "0")
report("the measures of an arm with a vignette twice stop, the other arm's run",
       is.null(suppressMessages(prepare_answers(experts_all, stressed, "fw",
                                                regressions = FALSE))) &&
         !is.null(prepare_answers(experts_all, stressed, "nofw",
                                  regressions = FALSE)))

# The counters of the new tables are not stuck at 0 (project profile)
cells <- table_row(full_run, "tab_vignette_draw_all.tex", "Experts who stopped at one")
report("experts who stopped at a vignette are counted", number_of(cells[2]) > 0,
       cells[2])
cells <- table_row(full_run, "tab_slopes_all.tex", "Left out: the only answer")
report("answers left out of the slope models are counted",
       number_of(cells[2]) > 0, cells[2])

# The research terms as the cleaning codes them (step 06): a level without a
# coding stops; a blank takes the arm's value of the cleaning and is counted; a
# candidate that fails the rule of 95% stays out. With every candidate passing,
# so that the checks do not depend on what passes in the synthetic data.
reference_values <- readRDS(file.path(CLEAN_DATA_DIR, "reference_values.rds"))
all_pass <- reference_values
all_pass$availability$passes <- TRUE
odd_experts <- experts_all %>%
  filter(is_complete) %>%
  slice(1:20)
odd_experts$service_area[1] <- "Up to 30 km"
odd_message <- tryCatch(research_terms(odd_experts, "fw", all_pass),
                        error = conditionMessage)
report("research terms: a level without a coding stops",
       is.character(odd_message) && str_detect(odd_message, "service_area"))
fw_completers <- experts_all %>%
  filter(is_complete, arm == "fw")
fw_terms <- research_terms(fw_completers, "fw")
fw_terms_all <- research_terms(fw_completers, "fw", all_pass)
blank_age <- is.na(fw_completers$age)
report("research terms: a blank of age is counted and takes the arm's value",
       sum(blank_age) > 0 &&
         fw_terms_all$n_blank$n_blank[fw_terms_all$n_blank$term == "age"] ==
         sum(blank_age) &&
         all(abs(fw_terms_all$values$age[blank_age] - all_pass$arm_values$fw$age) < 1e-12),
       paste(sum(blank_age), "blanks"))
owner_out <- all_pass
owner_out$availability$passes[owner_out$availability$candidate == "owner"] <- FALSE
report("research terms: a candidate that fails the rule of 95% stays out",
       "is_owner" %in% names(fw_terms_all$values) &&
         !("is_owner" %in% names(research_terms(fw_completers, "fw", owner_out)$values)))
# The service area in two dummies against up to 20 km, a blank at the arm's
# shares; Q17's two falls are one, a blank has its dummy and is blank in the raw
# values of every column of the term
coded_experts <- fw_completers %>%
  slice(1:5)
coded_experts$service_area <- c("Up to 20 km", "Up to 50 km",
                                "Up to 100 km or nationwide", NA, NA)
coded_experts$pexp_gas <- factor(
  c("mehr als 10% niedriger", "bis zu 10 % niedriger", "ungefähr gleich",
    "mehr als 10% höher", NA),
  levels = names(EXPECTATION_LABELS)
)
coded <- research_terms(coded_experts, "fw", all_pass)
report("research terms: the service area in two dummies, a blank at the arm's share",
       identical(coded$raw$area_100km, c(0, 0, 1, NA, NA)) &&
         identical(coded$raw$area_50km, c(0, 1, 0, NA, NA)) &&
         all(abs(coded$values$area_50km[4:5] -
                   all_pass$arm_values$fw$service_area[["Up to 50 km"]]) < 1e-12))
report("research terms: Q17's two falls are one, a blank has its dummy",
       identical(coded$raw$fall_gas, c(1, 1, 0, 0, NA)) &&
         identical(coded$raw$large_rise_gas, c(0, 0, 0, 1, NA)) &&
         identical(coded$values$fall_gas, c(1, 1, 0, 0, 0)) &&
         identical(coded$values$expectation_na_gas, c(0, 0, 0, 0, 1)))
# A question the expert never reached is blank in the raw values, which the
# descriptions use, while the values keep the models' coding of a blank: experts
# who stopped before Q15, so before Q17, Q24 and Q20 too
price_position <- QUESTIONNAIRE$position[QUESTIONNAIRE$item == "time_price"]
stopped_early <- experts_all %>%
  filter(!is_complete, !is.na(arm), last_question_position < price_position)
stopped_terms <- research_terms(stopped_early, "fw", all_pass)
coded_columns <- c("hp_course", "own_heat_pump", "own_other_heating", "price_na_gas",
                   "expectation_na_gas")
not_reached_blank <- TRUE
for (column in coded_columns) {
  not_reached_blank <- not_reached_blank && all(is.na(stopped_terms$raw[[column]])) &&
    !anyNA(stopped_terms$values[[column]])
}
report("research terms: a question not reached is blank in the raw values only",
       nrow(stopped_early) > 0 && not_reached_blank &&
         identical(fw_terms_all$raw$hp_course, fw_terms_all$values$hp_course),
       paste(nrow(stopped_early), "experts"))
# Each column follows its own question: experts who submitted Q17 and stopped
# before Q24 keep their price and expectation dummies in the raw values, while
# the course and the heating at home are blank
q17_position <- QUESTIONNAIRE$position[QUESTIONNAIRE$item == "time_pexp"]
q24_position <- QUESTIONNAIRE$position[QUESTIONNAIRE$item == "time_cpd"]
stopped_between <- experts_all %>%
  filter(!is_complete, !is.na(arm), last_question_position >= q17_position,
         last_question_position < q24_position, is.na(cpd_hp), is.na(own_heating))
between_terms <- research_terms(stopped_between, "fw", all_pass)
report("research terms: each column blank only before its own question",
       nrow(stopped_between) > 0 && !anyNA(between_terms$raw$price_na_gas) &&
         !anyNA(between_terms$raw$expectation_na_gas) &&
         all(is.na(between_terms$raw$hp_course)) &&
         all(is.na(between_terms$raw$own_heat_pump)),
       paste(nrow(stopped_between), "experts"))
# The district heating price enters only where it is an option: in the balance
# test of both arms it is a regressor, 0 in the arm without it
nofw_terms <- research_terms(experts_all %>% filter(is_complete, arm == "nofw"),
                             "nofw")
report("research terms: no district heating price without the option",
       !any(c("log_price_dh", "price_na_dh") %in% names(nofw_terms$values)) &&
         all(c("log_price_dh", "price_na_dh") %in% names(fw_terms$values)))
# A second count of its regressors: the terms of both arms, 0 where an arm has
# none, those that vary, and the arm; completers only (Max, 2026-11-30)
cells <- table_row(full_run, "tab_draw_balance_all.tex", "Age of the couple")
balance_answers <- vignettes_all %>%
  filter(!is.na(vig_rec), !is.na(vig_arm), !is.na(expert_group),
         resp_uid %in% experts_all$resp_uid[experts_all$is_complete])
balance_terms <- tibble()
for (arm_code in c("fw", "nofw")) {
  arm_experts <- experts_all %>%
    filter(resp_uid %in% balance_answers$resp_uid[balance_answers$vig_arm == arm_code])
  balance_terms <- bind_rows(balance_terms, research_terms(arm_experts, arm_code)$values)
}
n_varying <- 0
for (column in setdiff(names(balance_terms), "resp_uid")) {
  n_varying <- n_varying + (n_distinct(coalesce(balance_terms[[column]], 0)) > 1)
}
report("balance test: the terms of both arms, district heating's too, and the arm",
       number_of(str_remove(cells[4], ",.*$")) == n_varying + 1 &&
         anyNA(balance_terms$log_price_dh), cells[4])
# The expert part (block L) takes the completers with a group and two answers or
# more (Max, 2026-11-30)
fw_prepared <- prepare_answers(experts_all, vignettes_all, "fw")
expected_in_sample <- vignettes_all %>%
  filter(!is.na(vig_rec), vig_arm == "fw") %>%
  count(resp_uid) %>%
  filter(n >= 2) %>%
  inner_join(experts_all %>% select(resp_uid, is_complete, expert_group),
             by = "resp_uid", relationship = "one-to-one") %>%
  filter(is_complete, !is.na(expert_group))
report("expert part: completers only",
       sum(fw_prepared$expert$in_sample) == nrow(expected_in_sample) &&
         nrow(expected_in_sample) < sum(fw_prepared$n_answers >= 2),
       paste(sum(fw_prepared$expert$in_sample), "experts"))
# The break-offs who answered a vignette are left out of the balance test
answered_with_group <- vignettes_all %>%
  filter(!is.na(vig_rec), !is.na(vig_arm), !is.na(expert_group))
cells <- table_row(full_run, "tab_draw_balance_all.tex", "Experts")
report("balance test: completers only",
       number_of(cells[2]) == n_distinct(balance_answers$resp_uid) &&
         n_distinct(balance_answers$resp_uid) < n_distinct(answered_with_group$resp_uid),
       cells[2])

# BAFA's funded heat pumps per building of the district, which the cleaning
# writes: their table in the full run, none in a sample without the column
report("BAFA: its table from the cleaning's column",
       BAFA_COLUMN %in% names(experts_all) && "validation_bafa" %in% full$id)
no_bafa_dirs <- make_dirs("no_bafa")
no_bafa_run <- list(
  exhibits = section_validation(experts_all %>% select(-all_of(BAFA_COLUMN)),
                                vignettes_all, no_bafa_dirs),
  output_dir = no_bafa_dirs$output_dir
)
check_run(no_bafa_run, "no BAFA")
report("BAFA: no table without the column",
       !("validation_bafa" %in% no_bafa_run$exhibits$id) &&
         "validation" %in% no_bafa_run$exhibits$id)

# 5. What the synthetic data do not have ---------------------------------------
# Q28 with fewer than three criteria and with a skipped rank. Of 12 experts, 6 name
# investment cost first and quick installation second, 5 only investment cost, and
# 1 only investment cost, on the second rank. Investment cost: (6 x 2/3 + 6) / 12.
criteria <- names(CRITERION_LABELS)
investment_cost <- criteria[CRITERION_LABELS == "Investment cost"]
quick_installation <- criteria[CRITERION_LABELS == "Quick installation"]
few_criteria <- tibble(
  resp_uid = paste0("expert", 1:12),
  expert_group = factor("Energy advisers", levels = EXPERT_GROUPS),
  crit_rank1 = factor(c(rep(investment_cost, 11), NA), levels = criteria),
  crit_rank2 = factor(c(rep(quick_installation, 6), rep(NA, 5), investment_cost),
                      levels = criteria),
  crit_rank3 = factor(NA, levels = criteria)
)
dirs_criteria <- make_dirs("few_criteria")
run_criteria <- list(
  exhibits = section_barriers_criteria(few_criteria, dirs_criteria),
  output_dir = dirs_criteria$output_dir
)
check_run(run_criteria, "few criteria")
cells <- table_row(run_criteria, "tab_customer_weights_all.tex",
                   "Investment cost")
report("Q28: the weight of a criterion with fewer ranks",
       abs(number_of(cells[3]) - 100 * (6 * 2 / 3 + 6) / 12) < 0.051, cells[3])
cells <- table_row(run_criteria, "tab_customer_weights_all.tex",
                   "Quick installation")
report("Q28: the weight of the other criterion",
       abs(number_of(cells[3]) - 100 * (6 / 3) / 12) < 0.051, cells[3])

# Q11c: free text in different spellings, an answer that names no manufacturer,
# names of fewer than MIN_FREE_TEXT_MENTIONS mentions, which are not printed, as a
# single answer could be a firm's own name (Max, 2026-11-24), and more names with
# enough mentions than N_BRANDS_SHOWN, so that the cut puts one into Other. A
# manufacturer is in capitals if more of its answers write it so than with
# capital first letters, and with capital first letters otherwise, never in an
# answer's own spelling (2026-11-23): Vaillant 15 of 138 (6 against 3 in
# capitals), BWT 11 (7 in capitals, none Bwt), Wolf 10 (9 in small letters and
# one WoLf, which is not printed), and eight made-up names of 10 mentions each.
# Of the nine names with 10 the first eight in alphabetical order make the ten
# with Vaillant and BWT, so Zeta, the last, goes into Other. Buderus (9) and Helio
# (1) have too few mentions. "keine" is in capitals (KEINE 7), which the list of
# answers without a manufacturer catches in any case. Other: 12 + 9 + 1 + 10 of
# 138.
stopifnot(N_BRANDS_SHOWN == 10, MIN_FREE_TEXT_MENTIONS == 10)
made_up_brands <- c("Acme", "Bolt", "Calor", "Delta", "Ember", "Flux", "Gamma",
                    "Zeta")
brand_answers <- tibble(
  resp_uid = paste0("expert", 1:142),
  expert_group = factor("HVAC installers", levels = EXPERT_GROUPS),
  brand_top1 = c(rep("vaillant ", 6), rep("Vaillant", 6), rep("VAILLANT", 3),
                 rep("BWT", 7), rep(" bwt", 4), rep("wolf", 9), "WoLf",
                 rep("KEINE", 7), rep("keine", 5), rep("Buderus", 9), "Helio",
                 rep(made_up_brands, each = 10), rep(NA, 4))
)
dirs_brands <- make_dirs("brands")
run_brands <- list(exhibits = section_market(brand_answers, dirs_brands),
                   output_dir = dirs_brands$output_dir)
check_run(run_brands, "brands")
cells <- table_row(run_brands, "tab_market_all.tex", "Vaillant")
report("Q11c: spellings of one manufacturer come together",
       number_of(cells[2]) == 138 &&
         abs(number_of(cells[3]) - 100 * 15 / 138) < 0.051, cells[3])
cells <- table_row(run_brands, "tab_market_all.tex", "BWT")
report("Q11c: a manufacturer in capitals stays in capitals",
       abs(number_of(cells[3]) - 100 * 11 / 138) < 0.051, cells[3])
cells <- table_row(run_brands, "tab_market_all.tex", "Wolf")
report("Q11c: otherwise capital first letters, not an answer's own spelling",
       abs(number_of(cells[3]) - 100 * 10 / 138) < 0.051, cells[3])
cells <- table_row(run_brands, "tab_market_all.tex", "Gamma")
report("Q11c: a tie at the cut goes in alphabetical order",
       abs(number_of(cells[3]) - 100 * 10 / 138) < 0.051, cells[3])
cells <- table_row(run_brands, "tab_market_all.tex", "Other")
report("Q11c: no manufacturer, too few mentions and past the ten go into Other",
       abs(number_of(cells[3]) - 100 * 32 / 138) < 0.051, cells[3])
lines <- readLines(file.path(run_brands$output_dir, "tables", "tab_market_all.tex"),
                   encoding = "UTF-8")
report("Q11c: none of them is named, nor a spelling that lost",
       !any(grepl("KEINE", lines, fixed = TRUE)) &&
         !any(grepl("Keine", lines, fixed = TRUE)) &&
         !any(grepl("Buderus", lines, fixed = TRUE)) &&
         !any(grepl("Helio", lines, fixed = TRUE)) &&
         !any(grepl("Zeta", lines, fixed = TRUE)) &&
         !any(grepl("VAILLANT", lines, fixed = TRUE)) &&
         !any(grepl("Bwt", lines, fixed = TRUE)) &&
         !any(grepl("WoLf", lines, fixed = TRUE)))

# A histogram draws every bin, however few answers are in it (Max, 2026-11-24):
# panel A has one bin of 20 answers, panel B 12 answers, each in a bin of its own
histogram_values <- tibble(
  panel = factor(c(rep("A", 20), rep("B", 12))),
  value = c(rep(7, 20), seq(1, 60, length.out = 12))
)
histogram_plot <- plot_binned_histogram(histogram_values, 5, "Value", n_columns = 1)
# ggplot_build(): what the figure will draw; data[[1]]: the bars, one row per bin
histogram_built <- ggplot_build(histogram_plot)
histogram_bars <- histogram_built$data[[1]]
report("histogram: both panels, and a bin of one answer is drawn",
       nrow(histogram_built$layout$layout) == 2 && nrow(histogram_bars) == 13,
       paste(nrow(histogram_bars), "bars"))
report("histogram: no figure without values",
       is.null(plot_binned_histogram(histogram_values %>% filter(panel == "C"), 5,
                                     "Value", n_columns = 1)))

# 6. Sub-samples ---------------------------------------------------------------
# Completers of one arm, as in the estimation scripts
for (arm_code in c("fw", "nofw")) {
  sample_experts <- experts_all %>%
    filter(is_complete, arm == arm_code)
  sample_vignettes <- vignettes_all %>%
    filter(resp_uid %in% sample_experts$resp_uid)
  arm_run <- run_sections(sample_experts, sample_vignettes,
                          paste0("completers_", arm_code))
  check_run(arm_run, paste("completers", arm_code))
  report(paste("completers", arm_code, ": no table of the arms, a single arm"),
         !("arms" %in% arm_run$exhibits$id))
  report(paste("completers", arm_code, ": recommendations are there"),
         "recommendations" %in% arm_run$exhibits$id)
}

# Without some columns. Only the section they belong to, as figures take time.
no_shares <- experts_all %>%
  select(-starts_with("mix25_"))
dirs_no_shares <- make_dirs("no_mix25")
run_no_shares <- list(exhibits = section_market(no_shares, dirs_no_shares),
                      output_dir = dirs_no_shares$output_dir)
check_run(run_no_shares, "no mix25")
lines <- readLines(file.path(run_no_shares$output_dir, "tables",
                             "tab_technology_shares_all.tex"), encoding = "UTF-8")
report("no mix25: the panel of Q11b is gone",
       !any(grepl("Q11b", lines[!grepl("Notes", lines)], fixed = TRUE)))

no_answers <- experts_all %>%
  select(-starts_with("price_"), -starts_with("pexp_"), -starts_with("barr_"),
         -starts_with("crit_"), -starts_with("cust_"), -starts_with("adv_"),
         -starts_with("mix25_"), -starts_with("co2_"), -starts_with("cpd_"),
         -starts_with("svc_"), -starts_with("tp_"), -starts_with("risk_"),
         -brand_top1, -hdd, -own_heating, -firm_dh_in_area, -bundesland)
run_no_answers <- run_sections(no_answers, vignettes_all, "only_some_columns")
check_run(run_no_answers, "only some columns")
report("only some columns: the blocks without columns write nothing",
       !any(c("prices", "barriers", "customer_criteria", "preferences",
              "own_heating") %in% run_no_answers$exhibits$id))

no_cost <- vignettes_all %>%
  select(-vig_cost)
exhibits_no_cost <- section_vignettes(experts_all, no_cost, make_dirs("no_cost"))
report("no cost question: its figure is gone",
       !("investment_cost" %in% exhibits_no_cost$id))

# Small samples: nothing is hidden (Max, 2026-11-24), every group with an expert
# has its exhibits, and nothing may break
set.seed(20261109)
for (n_experts in c(5, 12, 40)) {
  # slice_sample(): n rows at random
  small_experts <- experts_all %>%
    filter(is_complete) %>%
    slice_sample(n = n_experts)
  small_vignettes <- vignettes_all %>%
    filter(resp_uid %in% small_experts$resp_uid)
  small_run <- run_sections(small_experts, small_vignettes,
                            paste0("small_", n_experts))
  check_run(small_run, paste("sample of", n_experts))
  group_sizes <- small_experts %>%
    filter(!is.na(expert_group)) %>%
    count(expert_group)
  groups_present <- as.character(group_sizes$expert_group)
  report(paste("sample of", n_experts, ": every group with an expert has exhibits"),
         all(groups_present %in% small_run$exhibits$group),
         paste(setdiff(groups_present, small_run$exhibits$group), collapse = ", "))
}
# One group only: no comparison of the groups, no test
one_group <- experts_all %>%
  filter(expert_group == "Chimney sweeps")
run_one_group <- run_sections(
  one_group, vignettes_all %>% filter(resp_uid %in% one_group$resp_uid), "one_group"
)
check_run(run_one_group, "one group")
report("one group: no comparison of the groups and no test",
       !any(c("experts_groups", "price_tests") %in% run_one_group$exhibits$id))

# 7. The result ----------------------------------------------------------------
cat("\n", if (n_failed == 0) "ALL CHECKS PASSED" else paste(n_failed, "CHECKS FAILED"),
    "\n",
    sep = "")
if (!interactive()) {
  quit(status = if (n_failed == 0) 0 else 1)
}
