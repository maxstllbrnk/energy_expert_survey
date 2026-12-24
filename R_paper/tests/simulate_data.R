################################################################################
# simulate_data.R — synthetic data, so that code can be tested without the real
#                   data (project profile: Claude Code may not touch them)
# Inputs : design matrix and postcode lookups (PUBLIC_DATA_DIR, non-sensitive)
# Outputs: in SECURE_DIR of a synthetic run (config.R), in the folders of the
#          secure drive:
#            CLEAN_DATA_DIR/survey_main.rds, vignettes_long.rds   as written by
#              R_paper/cleaning/05_main.R: the real column names and answer levels,
#              with invented values
#            FRAME_FILE   a sampling frame with invented e-mail addresses
#            truth.rds    the parameters behind the recommendations
#            BAFA_DIR     BAFA's funded systems, one row per proof of use,
#                         invented
#            CENSUS_FILE  the census's buildings by Kreis, invented
# Checks : none; this is test code
################################################################################
# From the project root, in a session with CLAUDECODE=1:
#   Rscript R_paper/tests/simulate_data.R
#   Rscript R_paper/01_clean_data.R                 # writes experts.rds, vignettes.rds
# N_EXPERTS sets the size. Nothing here is real: values are drawn at random, with
# the structure of the survey: routing, break-offs, repeat attempts, one expert in
# both arms, answers stored as text without their code, answers in the wrong unit,
# typos in years, shares that do not sum to 100, invalid postcodes, a soft-launch
# answer that the raw stage could not label.

source(file.path("R_paper", "setup.R"))
if (!USE_SYNTHETIC_DATA) {
  stop("R_paper/tests/simulate_data.R would overwrite the cleaned data of a real run")
}
set.seed(20261109)
N_EXPERTS <- as.integer(Sys.getenv("EES_N_EXPERTS", unset = "1500"))
dir.create(dirname(FRAME_FILE), recursive = TRUE, showWarnings = FALSE)

# 1. Helpers -------------------------------------------------------------------
draw_factor <- function(n, levels, probabilities = NULL) {
  factor(sample(levels, n, replace = TRUE, prob = probabilities), levels = levels)
}
blank_unless <- function(values, condition) {
  values[!condition] <- NA
  values
}
position_of <- function(item) {
  QUESTIONNAIRE$position[QUESTIONNAIRE$item == item]
}
TICK_LEVELS <- c("Ja", "Nicht Gewählt")

# 2. Persons: group, region, how far they got ----------------------------------
# The real waves of the dispatch log, a public file, so that the join of the response
# rates by wave runs as on the real data
WAVES <- load_versand() %>%
  select(wave, target_group, versandrunde, is_softlaunch)

plz_lookup <- read_csv(PLZ_LOOKUP_FILE, show_col_types = FALSE,
                       col_types = cols(plz = col_character(), bl_code = col_character()))
state_levels <- plz_lookup %>%
  distinct(bl_code, bundesland) %>%
  arrange(bl_code) %>%
  pull(bundesland)
plz_nuts3 <- read_delim(PLZ_NUTS3_FILE, delim = ";", show_col_types = FALSE,
                        col_types = cols(.default = col_character())) %>%
  transmute(plz = str_remove_all(CODE, "'"), nuts3 = str_remove_all(NUTS3, "'"))
# Only regions with degree days in HDD_YEAR: a gap would stop the cleaning, as it
# should on the real data
hdd_values <- read.csv(HDD_FILE) %>%
  filter(indic_nrg == "HDD", TIME_PERIOD == HDD_YEAR)
hdd_regions <- hdd_values$geo
geographic_plz <- plz_nuts3 %>%
  filter(nuts3 %in% hdd_regions, plz %in% plz_lookup$plz)
po_box_plz <- setdiff(plz_lookup$plz, plz_nuts3$plz)

persons <- tibble(
  person_number = seq_len(N_EXPERTS),
  wave = sample(WAVES$wave, N_EXPERTS, replace = TRUE),
  meta_token = paste0("tok", person_number),
  true_group = sample(EXPERT_GROUPS, N_EXPERTS, replace = TRUE, prob = c(.68, .17, .15)),
  # a completed questionnaire, or where the expert stopped: many stop at Q6a, when
  # the vignettes begin, and at the cost question, when the prices begin
  is_complete = runif(N_EXPERTS) < 0.65
) %>%
  left_join(WAVES, by = "wave")
persons$meta_token[sample(N_EXPERTS, 15)] <- NA

last_position_incomplete <- sample(
  c(0, 4, 8, 15, sample(1:46, 200, replace = TRUE)), N_EXPERTS, replace = TRUE,
  prob = c(.05, .05, .2, .1, rep(.6 / 200, 200))
)
persons$last_position <- if_else(persons$is_complete, nrow(QUESTIONNAIRE),
                                 as.integer(last_position_incomplete))

# Experts with a further, unfinished attempt under the same token
repeat_persons <- persons %>%
  filter(!is.na(meta_token)) %>%
  slice_sample(prop = 0.06) %>%
  mutate(is_complete = FALSE,
         last_position = as.integer(sample(0:12, n(), replace = TRUE)))
attempts <- bind_rows(persons, repeat_persons) %>%
  mutate(meta_id = row_number(),
         resp_uid = paste0(wave, "_", meta_id)) %>%
  arrange(resp_uid)
n <- nrow(attempts)

# Whether the expert submitted a page, by its position in the questionnaire
reached <- function(item) {
  attempts$last_position >= position_of(item)
}

# 3. The firm ------------------------------------------------------------------
main <- attempts %>%
  select(resp_uid, wave, meta_id, target_group, versandrunde, is_softlaunch,
         meta_token, is_complete, last_position, true_group, person_number)

# Postcodes: most geographic, a few P.O.-box postcodes, a few fragments
postcode_kind <- sample(c("geographic", "po_box", "fragment"), n, replace = TRUE,
                        prob = c(.93, .05, .02))
geographic_rows <- sample(nrow(geographic_plz), n, replace = TRUE)
plz <- geographic_plz$plz[geographic_rows]
plz[postcode_kind == "po_box"] <- sample(po_box_plz, sum(postcode_kind == "po_box"), replace = TRUE)
main$firm_zip <- as.numeric(plz)
main$firm_zip[postcode_kind == "fragment"] <- sample(1:99, sum(postcode_kind == "fragment"), replace = TRUE)
main$firm_zip <- blank_unless(main$firm_zip, reached("time_firm_zip"))
main <- main %>%
  mutate(
    plz_valid = if_else(is.na(firm_zip), NA, firm_zip >= 1001),
    plz = if_else(coalesce(plz_valid, FALSE), sprintf("%05d", as.integer(firm_zip)), NA_character_),
    plz_in_nuts_list = if_else(is.na(plz), NA, plz %in% plz_nuts3$plz),
    nuts3 = plz_nuts3$nuts3[match(plz, plz_nuts3$plz)],
    bundesland = factor(plz_lookup$bundesland[match(plz, plz_lookup$plz)], levels = state_levels),
    bundesland_source = if_else(is.na(plz), "no_postcode", "plz")
  )
# For a few postcodes the lookup of the states and Eurostat's list of the
# districts disagree. In fixed rows, without a random draw, the state of the
# lookup is the next state in the list, not that of the NUTS 3 code, so that
# 02_define_sample.R, which reads the state of the sample off the NUTS 3 code, has
# cases to act on (2026-12-03).
is_other_state <- seq_len(n) %% 89 == 3 & !is.na(main$nuts3) & !is.na(main$bundesland)
state_number <- as.integer(main$bundesland[is_other_state])
main$bundesland[is_other_state] <- state_levels[state_number %% length(state_levels) + 1]

main$resp_is_owner <- blank_unless(draw_factor(n, c("Ja", "Nein"), c(.8, .2)), reached("time_resp_is_owner"))
# Blanks among those who reached a question, also completers, for the research
# terms of the run of December 2026, whose blanks are set to the arm's mean (selection
# note 2.3): in fixed rows, without a random draw, so that every other answer keeps
# its draws (2026-11-28). The same for Q3, Q6, Q7, Q18 and Q22 below.
is_blank_research <- seq_len(n) %% 61 == 5
main$resp_is_owner[is_blank_research] <- NA
main$resp_role <- blank_unless(rep("Mitarbeiter", n), reached("time_resp_role") & coalesce(main$resp_is_owner == "Nein", FALSE))

# Q2, several ticks possible. A few experts submit the page without any tick, a few
# fill in only "Sonstige". One adviser in five works in an engineering office that
# does not tick energy advice, and so is not asked Q8 and Q10 (logic file,
# 2026-11-15): every fifth row, without a random draw, so that every other answer
# keeps the draws it had before. %%: the remainder of a division.
is_engineering_office <- seq_len(n) %% 5 == 0
main <- main %>%
  mutate(
    firm_cat_hvac = factor(if_else(true_group == "HVAC installers", "Ja", "Nicht Gewählt"), levels = TICK_LEVELS),
    firm_cat_chimney = factor(if_else(true_group == "Chimney sweeps", "Ja", "Nicht Gewählt"), levels = TICK_LEVELS),
    # energy advice is ticked by the advisers outside engineering offices and by
    # some of the trades too
    firm_cat_energyadvice = factor(if_else((true_group == "Energy advisers" & !is_engineering_office) |
                                             (true_group != "Energy advisers" & runif(n) < .15),
                                           "Ja", "Nicht Gewählt"), levels = TICK_LEVELS),
    firm_cat_engineering = factor(if_else((true_group == "Energy advisers" & is_engineering_office) | runif(n) < .12,
                                          "Ja", "Nicht Gewählt"), levels = TICK_LEVELS),
    firm_cat_other = NA_character_
  )
no_tick <- runif(n) < .01
only_other <- runif(n) < .02 & !no_tick & main$true_group == "Energy advisers"
for (column in c("firm_cat_hvac", "firm_cat_chimney", "firm_cat_energyadvice", "firm_cat_engineering")) {
  main[[column]][no_tick | only_other] <- "Nicht Gewählt"
}
main$firm_cat_other[only_other] <- "Sonstige Beratung"
is_at_q2 <- reached("time_firm_cat")
for (column in c("firm_cat_hvac", "firm_cat_chimney", "firm_cat_energyadvice", "firm_cat_engineering", "firm_cat_other")) {
  main[[column]] <- blank_unless(main[[column]], is_at_q2)
}
answered_shk <- coalesce(main$firm_cat_hvac == "Ja", FALSE)
# Q8 and Q10a: firms with energy advice or chimney sweeping, not engineering offices
# (logic file, 2026-11-15)
answered_advice <- coalesce(main$firm_cat_energyadvice == "Ja" | main$firm_cat_chimney == "Ja", FALSE)

main$firm_employees <- blank_unless(round(exp(rnorm(n, 1.2, 1.1))), reached("time_firm_employees"))
main$firm_employees[sample(n, 3)] <- 250000
main$firm_employees[seq_len(n) %% 61 == 6] <- NA
# An impossible answer, in fixed rows: a negative number of employees, which the
# outlier rule removes also where the model's term keeps the largest answers
# (2026-12-03)
main$firm_employees[seq_len(n) %% 173 == 9 & !is.na(main$firm_employees)] <- -2
main$firm_revenue <- blank_unless(draw_factor(n, names(REVENUE_LABELS)), reached("time_firm_revenue"))
# Q4 left blank in fixed rows, also by completers: Model 2 holds the revenue
# since 2026-12-24 (Max), and its blank takes the group's mean
main$firm_revenue[seq_len(n) %% 19 == 7] <- NA
radius_levels <- c("bis 20 km", "bis 50 km", "bis 100 km", "bundesweit")
main$firm_radius <- blank_unless(draw_factor(n, radius_levels, c(.2, .4, .3, .1)), reached("time_firm_radius"))
main$firm_radius_other <- NA_character_
# Q6 in fixed rows: a blank, "gar nicht" in the free text (03_recode.R reads it as
# "Bietet keine an") and other free text ("Sonstiges"); the last two count as blanks
# in the research term (selection note 2.2)
is_radius_none <- seq_len(n) %% 101 == 7 & !is.na(main$firm_radius)
is_radius_other <- seq_len(n) %% 101 == 8 & !is.na(main$firm_radius)
main$firm_radius[seq_len(n) %% 101 == 9] <- NA
main$firm_radius[is_radius_none | is_radius_other] <- NA
main$firm_radius_other[is_radius_none] <- "gar nicht"
main$firm_radius_other[is_radius_other] <- "regional unterschiedlich"
main$firm_radius_recoded <- factor(as.character(main$firm_radius), levels = names(RADIUS_LABELS))
main$firm_radius_recoded[is_radius_none] <- "Bietet keine an"
main$firm_radius_recoded[is_radius_other] <- "Sonstiges"
main$firm_radius_recode_source <- case_when(
  is_radius_none ~ "mapped",
  is_radius_other ~ "other_unmapped",
  is.na(main$firm_radius) ~ "no_answer",
  TRUE ~ "original"
)
main$firm_dh_in_area <- blank_unless(
  draw_factor(n, names(DISTRICT_HEATING_LABELS), c(.6, .15, .2, .05)),
  reached("time_firm_dh_in_area")
)

# 4. Energy prices and expectations --------------------------------------------
# True prices in cent per kWh. Answers: blank, in euro, per litre or per kg, or
# unusable, in the shares the real questionnaire makes plausible.
true_price <- tibble(
  gas = rnorm(n, 12, 2), hpelec = rnorm(n, 28, 4), dh = rnorm(n, 14, 3),
  oil = rnorm(n, 11, 2), pellet = rnorm(n, 8, 1.5)
)
for (fuel in names(FUEL_LABELS)) {
  price <- pmax(true_price[[fuel]], 1)
  kind <- sample(c("ok", "blank", "euro", "unit", "garbage"), n, replace = TRUE,
                 prob = c(.78, .15, .03, .03, .01))
  answer <- price
  answer[kind == "euro"] <- price[kind == "euro"] / 100
  if (fuel == "oil") answer[kind == "unit"] <- price[kind == "unit"] * 10
  if (fuel == "pellet") answer[kind == "unit"] <- price[kind == "unit"] * 5
  answer[kind == "garbage"] <- price[kind == "garbage"] * 20
  answer[kind == "blank"] <- NA
  main[[paste0("price_", fuel)]] <- blank_unless(round(answer, 3), reached("time_price"))
  main[[paste0("pexp_", fuel)]] <- blank_unless(
    draw_factor(n, names(EXPECTATION_LABELS), c(.03, .07, .2, .3, .4)),
    reached("time_pexp") & runif(n) > .05
  )
}
# Gas prices in fixed rows at 4.5 and at 3.5 times the 12 cents around which
# the gas prices are drawn: the first is not usable since the bounds of the
# cleaning are a factor of 4 around the median and was usable under the factor
# of 5 before (Max, 2026-12-24; price_gas_newly_unusable), the second stays
# usable. R_paper/tests/test_pipeline.R checks both.
is_gas_price_newly_out <- seq_len(n) %% 97 == 11 & !is.na(main$price_gas)
is_gas_price_just_in <- seq_len(n) %% 97 == 12 & !is.na(main$price_gas)
main$price_gas[is_gas_price_newly_out] <- 54
main$price_gas[is_gas_price_just_in] <- 42
main$co2_heard <- blank_unless(draw_factor(n, c("Ja", "Nein"), c(.85, .15)), reached("time_co2_heard"))
main$co2_heard[seq_len(n) %% 61 == 10] <- NA
is_at_co2_estimate <- reached("time_co2_est") & coalesce(main$co2_heard == "Ja", FALSE)
main$co2_est_low <- blank_unless(round(rnorm(n, 45, 15)), is_at_co2_estimate)
main$co2_est_high <- blank_unless(round(main$co2_est_low + abs(rnorm(n, 15, 10))), is_at_co2_estimate)

# 5. Installed mix, services, shares -------------------------------------------
draw_shares <- function(n_rows, n_columns, condition) {
  raw <- matrix(rexp(n_rows * n_columns), n_rows, n_columns)
  shares <- round(100 * raw / rowSums(raw))
  # the rounding error goes to the first column; some experts do not sum to 100
  shares[, 1] <- shares[, 1] + 100 - rowSums(shares)
  shares[, 1] <- pmax(shares[, 1], 0)
  off <- runif(n_rows) < .05
  shares[off, 2] <- pmin(shares[off, 2] + 10, 100)
  # a technology with no share is left blank
  shares[shares == 0] <- NA
  shares[!condition, ] <- NA
  shares
}
share_suffixes <- names(SHARE_TECHNOLOGY_LABELS)
mix_shares <- draw_shares(n, 7, reached("time_mix25") & answered_shk)
advice_shares <- draw_shares(n, 7, reached("time_adv_share") & answered_advice)
for (k in seq_along(share_suffixes)) {
  main[[paste0("mix25_", share_suffixes[k])]] <- mix_shares[, k]
  main[[paste0("adv_share_", share_suffixes[k])]] <- advice_shares[, k]
}
main$brand_top1 <- blank_unless(
  sample(c("Hersteller A", "Hersteller B", "Hersteller C", "Sonstige"), n, replace = TRUE),
  reached("time_brand_top1") & answered_shk
)
for (service in names(SERVICE_LABELS)) {
  main[[service]] <- blank_unless(draw_factor(n, TICK_LEVELS, c(.5, .5)), reached("time_svc") & answered_advice)
}
main$adv_households <- blank_unless(round(exp(rnorm(n, 3.5, 1.1))), reached("time_adv_households") & answered_advice)
# Q10a: some advised no household, some leave it blank, in fixed rows without a
# random draw (as the engineering offices above). Two answers far out, for the
# outlier rule of step 06, among those who answered.
main$adv_households[seq_len(n) %% 7 == 1 & !is.na(main$adv_households)] <- 0
main$adv_households[seq_len(n) %% 20 == 2] <- NA
outlier_rows <- sample(n, 2)
outlier_rows <- outlier_rows[!is.na(main$adv_households[outlier_rows])]
# a draw on an expert without an answer moves to the first expert with at least
# one household, so that two answers always lie far out
answered_rows <- setdiff(which(main$adv_households >= 1), outlier_rows)
outlier_rows <- c(outlier_rows, answered_rows)[1:2]
main$adv_households[outlier_rows] <- 900000
# One answer exactly at HOUSEHOLDS_MAX, which counts as stated, where the two
# above count as not stated (Max, 2026-12-18); in a fixed row, without a draw
bound_row <- setdiff(answered_rows, outlier_rows)[1]
main$adv_households[bound_row] <- HOUSEHOLDS_MAX
# Q10b only with at least one household in Q10a (logic file, 2026-11-15)
asked_q10b <- answered_advice & coalesce(main$adv_households >= 1, FALSE)
for (suffix in share_suffixes) {
  main[[paste0("adv_share_", suffix)]][!asked_q10b] <- NA
}

# 6. Staircases ----------------------------------------------------------------
# Every expert walks down one branch, up to the last page they submitted. The time
# column of a node is time_<prefix>_<node>, as in the real data.
tp_nodes <- c("1", "2a", "2b", "3aa", "3ab", "3ba", "3bb", "4aaa", "4aab", "4aba", "4abb", "4baa", "4bab", "4bba", "4bbb",
              "5aaaa", "5aaab", "5aaba", "5aabb", "5abaa", "5abab", "5baaa", "5baab", "5baba", "5babb", "5bbaa", "5bbab", "5bbba", "5bbbb")
risk_nodes <- c("1", "2a", "2b", "3aa", "3ab", "3ba", "3bb", "4aaa", "4aab", "4aba", "4abb", "4baa", "4bab", "4bba", "4bbb",
                "5aaaa", "5aaab", "5aaba", "5aabb", "5abaa", "5abab", "5abba", "5abbb", "5baaa", "5baab", "5baba", "5babb", "5bbaa", "5bbab", "5bbba", "5bbbb")
simulate_staircase <- function(main, prefix, nodes, option_a, option_b) {
  answers <- matrix(NA_character_, n, length(nodes), dimnames = list(NULL, nodes))
  for (i in seq_len(n)) {
    path <- ""
    for (level in 1:5) {
      item <- paste0("time_", prefix, "_", level)
      if (attempts$last_position[i] < position_of(item)) break
      node <- if (level == 1) "1" else paste0(level, tolower(path))
      # this branch has no question at this level
      if (!(node %in% nodes)) break
      letter <- sample(c("A", "B"), 1)
      answers[i, node] <- letter
      path <- paste0(path, letter)
    }
  }
  for (node in nodes) {
    column <- paste0(prefix, "_", node)
    labels <- if_else(answers[, node] == "A", option_a, option_b)
    main[[column]] <- factor(labels, levels = c(option_a, option_b))
    main[[paste0("time_", column)]] <- if_else(!is.na(answers[, node]), rexp(n, 1 / 12) + 3, NA_real_)
  }
  main
}
main <- simulate_staircase(main, "tp", tp_nodes, "100 Euro heute", "Euro in 12 Monaten")
main <- simulate_staircase(main, "risk", risk_nodes,
                           "Verlosung mit einer 50-prozentigen Chance auf 300 Euro und einer 50-prozentigen Chance auf 0 Euro",
                           "Sichere Zahlung")

# 7. Barriers, rankings, the person --------------------------------------------
barrier_items <- list(ren = "time_barr_ren", dh = "time_barr_dh", conv = "time_barr_conv")
for (topic in names(barrier_items)) {
  for (option in names(BARRIER_LABELS)) {
    main[[paste0("barr_", topic, "_", option)]] <- blank_unless(
      draw_factor(n, TICK_LEVELS, c(.3, .7)), reached(barrier_items[[topic]])
    )
  }
}
# Q19a submitted without any tick, not even "I see no barriers", in fixed rows: a
# blank in the count of barriers of the reference model (2026-11-28)
is_no_tick_q19 <- seq_len(n) %% 43 == 11 & reached(barrier_items$ren)
for (option in names(BARRIER_LABELS)) {
  main[[paste0("barr_ren_", option)]][is_no_tick_q19] <- "Nicht Gewählt"
}
for (rank_number in 1:6) {
  main[[paste0("cust_rank", rank_number)]] <- factor(NA, levels = names(CUSTOMER_LABELS))
}
for (rank_number in 1:8) {
  main[[paste0("crit_rank", rank_number)]] <- factor(NA, levels = names(CRITERION_LABELS))
}
for (i in which(reached("time_cust_rank"))) {
  ranked <- sample(names(CUSTOMER_LABELS), 2)
  main$cust_rank1[i] <- ranked[1]
  main$cust_rank2[i] <- ranked[2]
}
for (i in which(reached("time_crit_rank"))) {
  ranked <- sample(names(CRITERION_LABELS), 3)
  main$crit_rank1[i] <- ranked[1]
  main$crit_rank2[i] <- ranked[2]
  main$crit_rank3[i] <- ranked[3]
}
# Q7 left blank, in fixed rows, by 2%: it passes the rule of 95% in both arms, as
# every candidate of the rule does on the real data, so that the synthetic run
# has the main model of the paper (CANDIDATES_THAT_PASS in
# R_paper/02_define_sample.R, which stops at another verdict). The copy of R/
# blanks one in eight more in the arm without district heating, so that Q7 fails
# there; R_paper/tests/test_pipeline.R makes that case on a copy of the data and
# shows the stop. Q28 left blank by 2%. (2026-11-28, 2026-12-03)
is_blank_q7 <- seq_len(n) %% 50 == 9
main$cust_rank1[is_blank_q7] <- NA
main$cust_rank2[is_blank_q7] <- NA
is_blank_q28 <- seq_len(n) %% 47 == 12
for (rank_number in 1:3) {
  main[[paste0("crit_rank", rank_number)]][is_blank_q28] <- NA
}
# Q7 of the soft-launch wave 334335 had six ranks and the option "weiß nicht"
# (R_paper/cleaning/01_codebook.R). Ranks 1 to 5 take their labels from the
# reference wave 161853, which has no such option, so the raw stage makes the
# answer NA there and counts it among the unread labels (02_read_stack.R). An
# expert who ranked it first so has a blank rank 1 and an answer in rank 2: most
# likely the one unread label of cust_rank1 on the real data (2026-12-04). One
# completer of that wave with a token, a district and a profession, so that the
# case is in the sample: the first such row, without a random draw.
is_weiss_nicht_candidate <- as.character(main$wave) == "334335" &
  main$is_complete & !is.na(main$meta_token) & !is.na(main$nuts3) &
  !is.na(main$cust_rank1) & !is.na(main$cust_rank2) &
  (main$firm_cat_hvac %in% "Ja" | main$firm_cat_chimney %in% "Ja" |
     main$firm_cat_energyadvice %in% "Ja")
weiss_nicht_row <- which(is_weiss_nicht_candidate)[1]
stopifnot(!is.na(weiss_nicht_row))
main$cust_rank1[weiss_nicht_row] <- NA

birth_year <- round(rnorm(n, 1970, 11))
birth_year[sample(n, 8)] <- sample(c(65, 72, -1957, 197, 19700), 8, replace = TRUE)
main$dem_birthyear <- blank_unless(birth_year, reached("time_dem_birthyear") & runif(n) > .02)
# Training completed some 15 to 35 years after birth; for four persons before the
# age of 15, which the cleaning sets to missing (Max, 2026-11-14)
training_year <- pmin(birth_year + round(rnorm(n, 24, 4)), 2026)
too_young <- sample(n, 4)
training_year[too_young] <- birth_year[too_young] + 10
training_year[sample(n, 6)] <- sample(c(95, 88, 1, 20255), 6, replace = TRUE)
main$dem_training_year <- blank_unless(training_year, reached("time_dem_training_year") & runif(n) > .02)
main$dem_education <- blank_unless(
  draw_factor(n, c("Kein Abschluss", names(EDUCATION_LABELS)[1:3]), c(.01, .3, .3, .39)),
  reached("time_dem_education")
)
main$dem_education_other <- NA_character_
# Q22 in fixed rows: a blank, and free text that 03_recode.R cannot map
# ("Sonstiges"), which counts as a blank in the research term (Max, 2026-11-28)
is_education_other <- seq_len(n) %% 59 == 13 & !is.na(main$dem_education)
main$dem_education[seq_len(n) %% 113 == 14] <- NA
main$dem_education[is_education_other] <- NA
main$dem_education_other[is_education_other] <- "Abitur"
main$dem_education_recoded <- factor(as.character(main$dem_education), levels = names(EDUCATION_LABELS))
main$dem_education_recoded[is_education_other] <- "Sonstiges"
main$dem_education_recode_source <- case_when(
  is_education_other ~ "other_unmapped",
  is.na(main$dem_education) ~ "no_answer",
  TRUE ~ "original"
)
for (topic in names(TRAINING_LABELS)) {
  main[[topic]] <- blank_unless(draw_factor(n, c("Ja", "Nein"), c(.4, .6)), reached("time_cpd"))
}
# Q24 left blank in fixed rows: no course is ticked or denied, so the course on
# heat pumps is a blank, which the models fill with the group's share (Max,
# 2026-12-24; until then it counted as no course)
is_cpd_blank <- seq_len(n) %% 17 == 5
for (topic in names(TRAINING_LABELS)) {
  main[[topic]][is_cpd_blank] <- NA
}
main$cpd_other_text <- blank_unless(rep("Sonstige Fortbildung", n), reached("time_cpd_other_text") & coalesce(main$cpd_other == "Ja", FALSE))
main$dem_own_heating <- blank_unless(
  draw_factor(n, names(OWN_HEATING_LABELS)[1:7], c(.3, .05, .1, .35, .08, .07, .05)),
  reached("time_dem_own_heating") & runif(n) > .03
)
main$fb_comment <- NA_character_

# 8. Times and meta data -------------------------------------------------------
routes <- list(
  time_resp_role = !is.na(main$resp_role),
  time_mix25 = answered_shk, time_brand_top1 = answered_shk,
  time_svc = answered_advice, time_adv_households = answered_advice,
  time_adv_share = asked_q10b,
  time_co2_est = coalesce(main$co2_heard == "Ja", FALSE),
  time_cpd_other_text = !is.na(main$cpd_other_text)
)
page_items <- QUESTIONNAIRE$item[str_detect(QUESTIONNAIRE$item, "^time_") &
                                   !str_detect(QUESTIONNAIRE$item, "^time_(tp|risk)_")]
for (item in page_items) {
  seen <- reached(item)
  if (item %in% names(routes)) seen <- seen & routes[[item]]
  main[[item]] <- if_else(seen, rexp(n, 1 / 15) + 2, NA_real_)
}
main$time_interview <- if_else(main$last_position > 0, main$last_position * rexp(n, 1 / 25) + 60, NA_real_)
main$meta_lastpage <- as.integer(main$last_position + sample(0:2, n, replace = TRUE))
main$meta_startdate <- as.POSIXct("2026-07-01 08:00:00", tz = "UTC") + runif(n, 0, 40 * 86400)
main$meta_submitdate <- as.POSIXct(if_else(main$is_complete, main$meta_startdate + 1800, as.POSIXct(NA)))
main$meta_datestamp <- main$meta_startdate + 1800
main$meta_startlanguage <- "de"
main$meta_seed <- sample(1e8, n)

# 9. The vignettes -------------------------------------------------------------
# The design of the real experiment: 128 combinations, of which each questionnaire
# showed six different ones, drawn uniformly without replacement (Max, 2026-11-28).
# Until then the simulator drew every row on its own, so that an expert could see
# a vignette twice
design <- read_excel(VIGNETTE_FILE) %>%
  mutate(across(everything(), as.character)) %>%
  rename(att_image = bild, att_couple_age = ehepaar_alter, att_income = einkommen,
         att_current_heating = bestehende_heizung, att_replacement_timing = ersatzzeitpunkt,
         att_build_year = baujahr, att_heat_demand = waermebedarf_kwh_m2,
         att_heat_distribution = heizsystem, att_renovation = sanierungsstand_waermebedarf) %>%
  mutate(vignette_id = as.integer(vignette_id))

routed_arm <- case_when(
  as.integer(main$firm_dh_in_area) %in% 1:2 ~ "fw",
  as.integer(main$firm_dh_in_area) %in% 3:4 ~ "nofw",
  TRUE ~ NA_character_
)
vignettes <- main %>%
  transmute(resp_uid, wave, meta_id, target_group, versandrunde, is_softlaunch,
            last_position, true_group, person_number, arm_routed = routed_arm) %>%
  cross_join(tibble(vig_num = 1:6)) %>%
  group_by(resp_uid) %>%
  mutate(vignette_id = sample(design$vignette_id, n(), replace = FALSE)) %>%
  ungroup() %>%
  left_join(design, by = "vignette_id", relationship = "many-to-one")

# The recommendations come from a mixed logit with known parameters: correlated
# random constants, the attributes, the group, the region, the heating at home, the
# price of each technology and the expected rise.
OUTCOMES <- names(TECHNOLOGY_LABELS)
TECHNOLOGIES <- setdiff(OUTCOMES, "Wärmepumpe")
true_constants <- c("Pelletheizung" = -0.8, "Hybridheizung" = -0.3, "Gasheizung" = -1.0,
                    "Ölheizung" = -2.2, "Fernwärme" = -0.4, "Keine Empfehlung" = -1.6)
true_regressors <- c("age_60", "income_low", "heating_oil", "urgent", "built_2000",
                     "demand_70", "demand_200", "floor_heating",
                     "is_hvac", "is_sweep", "hdd_c", "heat_pump_home")
true_beta <- matrix(rnorm(length(true_regressors) * length(TECHNOLOGIES), 0, 0.3),
                    nrow = length(true_regressors),
                    dimnames = list(true_regressors, TECHNOLOGIES))
true_L <- matrix(0, 6, 6, dimnames = list(TECHNOLOGIES, TECHNOLOGIES))
true_L[lower.tri(true_L, diag = TRUE)] <- rnorm(21, 0, 0.3)
diag(true_L) <- abs(diag(true_L)) + 0.7
true_price_coefficient <- -0.10
true_rise_coefficient <- -0.20

constants_by_person <- t(true_constants + true_L %*% matrix(rnorm(6 * N_EXPERTS), 6, N_EXPERTS))
colnames(constants_by_person) <- TECHNOLOGIES
# The degree days and the heating at home that the data report for this attempt,
# so that an estimation can recover their coefficients. In thousands around their
# mean, 0 if missing, as in the estimation scripts: a different mean there moves
# only the constants.
hdd_of_row <- hdd_values$OBS_VALUE[match(main$nuts3, hdd_values$geo)]
hdd_c_of_row <- coalesce((hdd_of_row - mean(hdd_of_row, na.rm = TRUE)) / 1000, 0)
heat_pump_of_row <- as.numeric(as.character(main$dem_own_heating) %in% "Wärmepumpe")
rows <- match(vignettes$resp_uid, main$resp_uid)

v <- vignettes %>%
  mutate(age_60 = as.numeric(att_couple_age == "Mitte 60"),
         income_low = as.numeric(att_income == "unter 40.000 € brutto im Jahr"),
         heating_oil = as.numeric(att_current_heating == "Ölheizung"),
         urgent = as.numeric(att_replacement_timing == "ist defekt und muss kurzfristig ersetzt werden"),
         built_2000 = as.numeric(att_build_year == "2000"),
         demand_70 = as.numeric(att_heat_demand == "70"),
         demand_200 = as.numeric(att_heat_demand == "200"),
         floor_heating = as.numeric(att_heat_distribution == "eine Fußbodenheizung"),
         is_hvac = as.numeric(true_group == "HVAC installers"),
         is_sweep = as.numeric(true_group == "Chimney sweeps"),
         hdd_c = hdd_c_of_row[rows],
         heat_pump_home = heat_pump_of_row[rows] - 0.3)
X <- as.matrix(v[, true_regressors])
utility <- matrix(0, nrow(v), length(OUTCOMES), dimnames = list(NULL, OUTCOMES))
for (technology in TECHNOLOGIES) {
  utility[, technology] <- constants_by_person[v$person_number, technology] +
    as.vector(X %*% true_beta[, technology])
}
# The price of each technology, centred at the true means
price_terms <- tibble(
  "Wärmepumpe" = (true_price$hpelec - 28) / 3,
  "Gasheizung" = true_price$gas - 12,
  "Ölheizung" = true_price$oil - 11,
  "Pelletheizung" = true_price$pellet - 8,
  "Fernwärme" = true_price$dh - 14,
  "Hybridheizung" = 0.5 * (true_price$gas - 12) + 0.5 * (true_price$hpelec - 28) / 3
)
PEXP_RISE_LEVELS <- c("bis zu 10 % höher", "mehr als 10% höher")
rise_terms <- tibble(
  "Wärmepumpe" = as.numeric(main$pexp_hpelec %in% PEXP_RISE_LEVELS),
  "Gasheizung" = as.numeric(main$pexp_gas %in% PEXP_RISE_LEVELS),
  "Ölheizung" = as.numeric(main$pexp_oil %in% PEXP_RISE_LEVELS),
  "Pelletheizung" = as.numeric(main$pexp_pellet %in% PEXP_RISE_LEVELS),
  "Fernwärme" = as.numeric(main$pexp_dh %in% PEXP_RISE_LEVELS),
  "Hybridheizung" = 0.5 * as.numeric(main$pexp_gas %in% PEXP_RISE_LEVELS) + 0.5 * as.numeric(main$pexp_hpelec %in% PEXP_RISE_LEVELS)
)
for (technology in names(price_terms)) {
  utility[, technology] <- utility[, technology] +
    true_price_coefficient * price_terms[[technology]][rows] +
    true_rise_coefficient * rise_terms[[technology]][rows]
}
utility <- utility - log(-log(matrix(runif(length(utility)), nrow(utility), ncol(utility))))
# No district heating in the arm without it
utility[which(v$arm_routed != "fw" | is.na(v$arm_routed)), "Fernwärme"] <- -Inf
recommendation <- OUTCOMES[max.col(utility, ties.method = "first")]

vignette_positions <- position_of("vignette_1") + v$vig_num - 1
is_answered <- v$last_position >= vignette_positions & !is.na(v$arm_routed)
vignettes_long <- v %>%
  mutate(vig_rec = factor(if_else(is_answered, recommendation, NA_character_), levels = OUTCOMES),
         vig_rec_other = if_else(vig_rec == "Keine Empfehlung", "Freitext", NA_character_),
         vig_time = if_else(is_answered, rexp(n(), 1 / 30) + 5, NA_real_),
         vig_group_time = vig_time,
         vig_arm = arm_routed,
         arm_source = case_when(
           is.na(arm_routed) ~ "unknown",
           last_position >= position_of("vignette_1") ~ "answered",
           TRUE ~ "routed from Q6a"
         ),
         arm_conflict = FALSE)
# An answered vignette without a response time, in fixed rows: the model without
# the fastest and the slowest 5% keeps such an expert, and counts them (2026-11-28)
is_without_time <- seq_len(nrow(vignettes_long)) %% 401 == 17 &
  !is.na(vignettes_long$vig_rec)
vignettes_long$vig_time[is_without_time] <- NA
vignettes_long$vig_group_time[is_without_time] <- NA

# The cost question follows the last vignette
vignettes_long <- vignettes_long %>%
  mutate(has_cost = vig_num == 6 & last_position >= position_of("vignette_cost") & !is.na(vig_rec),
         vig_cost = factor(if_else(has_cost, sample(names(COST_LABELS), n(), replace = TRUE), NA_character_),
                           levels = names(COST_LABELS)),
         vig_cost_source = case_when(
           !has_cost ~ NA_character_,
           vig_arm == "nofw" ~ "nofw",
           vig_rec == "Fernwärme" ~ "fw_dhrec",
           TRUE ~ "fw"
         ),
         vig_cost_time = if_else(has_cost, rexp(n(), 1 / 15) + 2, NA_real_),
         vig_group_cost_time = vig_cost_time,
         vig_arm = factor(vig_arm, levels = c("nofw", "fw"))) %>%
  select(resp_uid, wave, meta_id, target_group, versandrunde, is_softlaunch,
         vig_num, vig_arm, arm_source, arm_conflict, vignette_id,
         vig_rec, vig_rec_other, vig_time, vig_group_time,
         vig_cost, vig_cost_source, vig_cost_time, vig_group_cost_time,
         starts_with("att_")) %>%
  arrange(resp_uid, vig_num, vig_arm)

# One expert answered in both arms, and did not complete. As on the real data
# (the comments of 06_experts_vignettes.R, section 3), it is the only attempt of
# its person: the expert stays a person, without an arm and without a row in
# vignettes.rds, and with the answers of both arms in vignettes_long. Until
# 2026-12-03 the first such questionnaire was taken, whoever it belonged to; it
# was a further attempt of a person whose other attempt stayed, so the case never
# reached experts.rds.
attempts_per_person <- attempts %>%
  count(person_number, name = "n_attempts")
single_attempts <- attempts %>%
  left_join(attempts_per_person, by = "person_number", relationship = "many-to-one") %>%
  filter(n_attempts == 1)
answered_counts <- vignettes_long %>%
  filter(!is.na(vig_rec), resp_uid %in% single_attempts$resp_uid) %>%
  count(resp_uid) %>%
  filter(n >= 2, n < 6)
conflict_uid <- answered_counts$resp_uid[1]
stopifnot(!is.na(conflict_uid))
conflict_rows <- vignettes_long %>%
  filter(resp_uid == conflict_uid, !is.na(vig_rec))
other_arm <- if_else(conflict_rows$vig_arm[1] == "fw", "nofw", "fw")
vignettes_long <- bind_rows(
  vignettes_long %>% filter(resp_uid != conflict_uid),
  conflict_rows %>% mutate(arm_conflict = TRUE),
  conflict_rows %>% mutate(arm_conflict = TRUE, vig_arm = factor(other_arm, levels = c("nofw", "fw")))
) %>%
  arrange(resp_uid, vig_num, vig_arm)

# One expert's only answer is a "Keine Empfehlung" that LimeSurvey stored as text
# without its code (2026-12-03). The raw stage counts the coded answers, so it
# counts none for this expert: reached_vignettes is FALSE in survey_main, and the
# arm is the one routed from Q6a. 06_experts_vignettes.R counts the rows again,
# finds one answer, and reached_vignettes turns TRUE. The only attempt of its
# person, with one answered vignette, without a random draw.
one_answer <- vignettes_long %>%
  filter(!is.na(vig_rec), !arm_conflict, resp_uid %in% single_attempts$resp_uid) %>%
  count(resp_uid) %>%
  filter(n == 1)
only_text_uid <- one_answer$resp_uid[1]
stopifnot(!is.na(only_text_uid))
is_only_answer <- vignettes_long$resp_uid == only_text_uid & !is.na(vignettes_long$vig_rec)
vignettes_long$vig_rec[is_only_answer] <- "Keine Empfehlung"
vignettes_long$vig_rec_other[is_only_answer] <- "Freitext"

# 10. survey_main, as R_paper/cleaning/05_main.R writes it ----------------------
answered_per_expert <- vignettes_long %>%
  filter(!is.na(vig_rec)) %>%
  group_by(resp_uid) %>%
  summarise(n_vignettes_answered = n(), observed_arm = first(as.character(vig_arm)))
# In a handful of rows LimeSurvey stored the text of "Keine Empfehlung" without
# its code, and the raw stage counts the answered vignettes from the codes. So
# for these experts n_vignettes_answered is one too low here, as on the real
# data, and 06_experts_vignettes.R counts again (2026-12-03). Every tenth expert
# with such an answer, without a random draw, and the expert planted above, whose
# only answer it is. An expert without a coded answer has no observed arm in the
# raw stage.
experts_with_text <- vignettes_long %>%
  filter(vig_rec %in% "Keine Empfehlung", !arm_conflict) %>%
  distinct(resp_uid)
text_without_code <- experts_with_text$resp_uid[seq_len(nrow(experts_with_text)) %% 10 == 1]
text_without_code <- unique(c(text_without_code, only_text_uid))
survey_main <- main %>%
  left_join(answered_per_expert, by = "resp_uid", relationship = "one-to-one") %>%
  mutate(n_vignettes_answered = coalesce(n_vignettes_answered, 0L) -
           if_else(resp_uid %in% text_without_code, 1L, 0L),
         reached_vignettes = n_vignettes_answered > 0,
         arm_conflict = resp_uid == conflict_uid,
         vig_arm = if_else(arm_conflict | n_vignettes_answered == 0L,
                           NA_character_, observed_arm),
         is_complete = !is.na(meta_submitdate)) %>%
  select(-last_position, -true_group, -person_number, -observed_arm) %>%
  select(resp_uid, wave, meta_id, target_group, versandrunde, is_softlaunch,
         is_complete, reached_vignettes, n_vignettes_answered, vig_arm, arm_conflict,
         everything()) %>%
  arrange(resp_uid)
# The two planted experts are there: one in both arms, and one without a coded
# answer
stopifnot(sum(survey_main$arm_conflict) == 1,
          survey_main$n_vignettes_answered[survey_main$resp_uid == only_text_uid] == 0)
# An expert without a coded answer has no observed arm in the raw stage, so
# 04_vignettes.R takes the arm routed from Q6a: the planted expert, and any
# expert of the every tenth whose only answer was such a text
without_coded_answer <- survey_main$resp_uid[survey_main$n_vignettes_answered == 0 &
                                               survey_main$resp_uid %in% text_without_code]
vignettes_long$arm_source[vignettes_long$resp_uid %in% without_coded_answer] <-
  "routed from Q6a"
saveRDS(survey_main, file.path(CLEAN_DATA_DIR, "survey_main.rds"))
saveRDS(vignettes_long, file.path(CLEAN_DATA_DIR, "vignettes_long.rds"))

# 11. The sampling frame and the truth -----------------------------------------
n_frame <- as.integer(N_EXPERTS * 12)
frame_types <- sample(c("DENA", "Schornsteinfeger", "SHK"), n_frame, replace = TRUE, prob = c(.3, .1, .6))
frame_hosts <- sample(c("example.org", "t-online.de"), n_frame, replace = TRUE, prob = c(.9, .1))
frame <- tibble(
  id = seq_len(n_frame),
  Email = paste0("person", id, "@", frame_hosts),
  type = frame_types,
  PLZ = sample(plz_lookup$plz, n_frame, replace = TRUE)
)
# A few contacts appear twice, a few without a usable postcode
frame <- bind_rows(frame, frame %>% slice_sample(prop = 0.02) %>% mutate(id = id + n_frame))
frame$PLZ[sample(nrow(frame), 50)] <- NA
saveRDS(as.data.frame(frame), FRAME_FILE)

saveRDS(list(constants = true_constants, beta = true_beta, L = true_L,
             price = true_price_coefficient, expects_rise = true_rise_coefficient,
             note = "Prices centred at gas 12, electricity 28 (over COP 3), district heating 14, oil 11, pellets 8; hybrid half gas, half heat pump."),
        file.path(SECURE_DIR, "truth.rds"))

# 12. BAFA's funded heating systems --------------------------------------------
# One file per technology, as in BAFA's export (Max's made-up files of
# 2026-11-29): one sheet, one row per proof of use, the columns the cleaning
# reads and a few more; the postcode a number in the heat pump and the solar file
# and text in the biomass file. As .xlsx, as R cannot write BAFA's .xlsb
# (config.R). Drawn last, so that no answer above changes. Rows that set off each
# rule of step 06, section 14:
#   - postcodes 0xxxx, whose leading 0 a number drops, and in the biomass file
#     some as text of four digits;
#   - rows without a postcode, or with one that is none (999, 999999,
#     "unbekannt");
#   - sites at the postcode of a P.O. box, and at postcodes in no list, and a
#     state that is not the postcode's in a few rows;
#   - in the biomass file, the date of application as text, partly German, partly
#     unreadable;
#   - rows without a date of commissioning or of application, and rows in
#     operation in 2020 or 2024 (applications of 2023 that went into operation
#     before the export), for the years of the report;
#   - rows whose applicant has another postcode than the site;
#   - rows with several systems (ANZAHL_ANLAGEN_VN, not in the solar file);
#   - every 20th geographic postcode without any row, so that experts get 0.
bafa_plz <- sort(unique(geographic_plz$plz))
bafa_plz <- bafa_plz[seq_along(bafa_plz) %% 20 != 0]
# Postcodes from 01001 to 99998 that neither list knows
unknown_plz <- setdiff(sprintf("%05d", 1001:99998), c(plz_lookup$plz, plz_nuts3$plz))
rows_per_postcode <- c(heat_pumps = 6, biomass = 2, solar_thermal = 1)
dir.create(BAFA_DIR, recursive = TRUE, showWarnings = FALSE)
for (technology in names(BAFA_FILES)) {
  n_of_postcode <- rpois(length(bafa_plz), rows_per_postcode[[technology]])
  site_plz <- rep(bafa_plz, times = n_of_postcode)
  n_rows <- length(site_plz)
  row_in_file <- seq_len(n_rows)
  # Applied for in 2021 to 2023 ("Daten bis 2023") and in operation 10 to 400
  # days later, so that the years in operation run into 2024; the export has only
  # what was in operation by 2024-07-05 (the filter below). A few rows in
  # operation in 2020, which cannot be under the BEG EM.
  applied <- as.Date("2021-01-01") + sample(0:1094, n_rows, replace = TRUE)
  in_operation <- applied + sample(10:400, n_rows, replace = TRUE)
  in_operation[row_in_file %% 211 == 0] <- as.Date("2020-11-15")
  in_operation[row_in_file %% 97 == 0] <- NA
  applied[row_in_file %% 101 == 0] <- NA
  applicant_plz <- site_plz
  is_elsewhere <- row_in_file %% 7 == 0
  applicant_plz[is_elsewhere] <- sample(bafa_plz, sum(is_elsewhere), replace = TRUE)
  # BAFA's state is that of the site, and the next state in every 163rd row; then
  # the site becomes a P.O. box in every 151st row, and a postcode in no list in
  # every 157th
  state <- plz_lookup$bundesland[match(site_plz, plz_lookup$plz)]
  is_wrong_state <- row_in_file %% 163 == 0
  state[is_wrong_state] <- state_levels[match(state[is_wrong_state], state_levels) %% 16 + 1]
  is_po_box <- row_in_file %% 151 == 0
  site_plz[is_po_box] <- sample(po_box_plz, sum(is_po_box), replace = TRUE)
  is_unknown <- row_in_file %% 157 == 0
  site_plz[is_unknown] <- sample(unknown_plz, sum(is_unknown), replace = TRUE)
  rows <- tibble(
    ANTRAGSDATUM = applied,
    ANTRAGSBERECHTIGUNG = "Privatperson",
    STATUS = sample(c("3", "A3"), n_rows, replace = TRUE, prob = c(.7, .3)),
    INBETRIEBNAHMEDATUM = in_operation,
    GEBAEUDEART = "WOHNGEBAEUDE"
  )
  if (technology != "solar_thermal") {
    rows$ANZAHL_ANLAGEN_VN <- if_else(row_in_file %% 31 == 0, 2 + row_in_file %% 2, 1)
  }
  if (technology == "biomass") {
    # The date of application as text, as in BAFA's real biomass file
    # (2026-11-29): as a date cell reads (2022-01-05), every 5th as a German date,
    # every 199th as a word
    rows$ANTRAGSDATUM <- format(applied, "%Y-%m-%d")
    is_german <- row_in_file %% 5 == 0 & !is.na(applied)
    rows$ANTRAGSDATUM[is_german] <- format(applied[is_german], "%d.%m.%Y")
    rows$ANTRAGSDATUM[row_in_file %% 199 == 0] <- "unbekannt"
    rows$STANDORT_PLZ <- site_plz
    is_four_digits <- str_detect(site_plz, "^0") & row_in_file %% 3 == 0
    rows$STANDORT_PLZ[is_four_digits] <- str_remove(site_plz[is_four_digits], "^0")
    rows$STANDORT_PLZ[row_in_file %% 113 == 0] <- "unbekannt"
    rows$ANTRAGSTELLER_PLZ <- applicant_plz
  } else {
    rows$STANDORT_PLZ <- as.numeric(site_plz)
    rows$STANDORT_PLZ[row_in_file %% 113 == 0] <- 999999
    rows$STANDORT_PLZ[row_in_file %% 127 == 0] <- 999
    rows$ANTRAGSTELLER_PLZ <- as.numeric(applicant_plz)
  }
  rows$STANDORT_PLZ[row_in_file %% 89 == 0] <- NA
  rows$BUNDESLAND_NAME <- state
  rows <- rows %>%
    filter(is.na(INBETRIEBNAHMEDATUM) | INBETRIEBNAHMEDATUM < as.Date("2024-07-05"))
  sheets <- list()
  sheets[[BAFA_SHEETS[[technology]]]] <- rows
  write_xlsx(sheets, file.path(BAFA_DIR, BAFA_FILES[[technology]]))
}

# 13. The census of 2022 -------------------------------------------------------
# The sheet CSV-Gebäude of the census's regional table, as the cleaning reads it:
# the official key (_RS) as text, the regional level, the buildings with living
# space and the residential buildings, invented. The Kreise are the BKG's (KREIS_SHP) without Hanau, which the
# census of 2022 counts in the Main-Kinzig-Kreis; around them the country, a
# state and two municipalities, one with a suppressed cell (".").
kreis_keys <- st_read(KREIS_SHP, quiet = TRUE) %>%
  st_drop_geometry() %>%
  filter(ARS != "06415") %>%
  pull(ARS)
# The cleaning reads the residential buildings (GEBAEUDEART_SYS_11), fewer than
# all buildings with living space (GEBAEUDEART_SYS_1), so a test can tell which
# one it read
residential <- round(runif(length(kreis_keys), 20000, 150000))
census_kreise <- tibble(
  Berichtszeitpunkt = "20220515",
  `_RS` = kreis_keys,
  Name = paste("Kreis", kreis_keys),
  Regionalebene = "Stadtkreis/kreisfreie Stadt/Landkreis",
  GEBAEUDEART_SYS_1 = as.character(residential + round(runif(length(kreis_keys), 100, 2000))),
  GEBAEUDEART_SYS_11 = as.character(residential)
)
census_other <- tibble(
  Berichtszeitpunkt = "20220515",
  `_RS` = c("00", "01", "010010000000", "010020000000"),
  Name = c("Deutschland", "Schleswig-Holstein", "Gemeinde A", "Gemeinde B"),
  Regionalebene = c("Bund", "Land", "Gemeinde", "Gemeinde"),
  GEBAEUDEART_SYS_1 = c("19957268", "866852", "17984", "."),
  GEBAEUDEART_SYS_11 = c("19488974", "847102", "17706", ".")
)
dir.create(dirname(CENSUS_FILE), recursive = TRUE, showWarnings = FALSE)
write_xlsx(list(`CSV-Gebäude` = bind_rows(census_other[1:2, ], census_kreise,
                                          census_other[3:4, ])),
           CENSUS_FILE)

message("Synthetic data in ", SECURE_DIR, ": ", nrow(survey_main), " questionnaires, ",
        sum(!is.na(vignettes_long$vig_rec)), " recommendations")
