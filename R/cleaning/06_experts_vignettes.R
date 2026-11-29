################################################################################
# 06_experts_vignettes.R — the cleaned data sets every analysis starts from
# Inputs : survey_main.rds, vignettes_long.rds (CLEAN_DATA_DIR; 05_main.R, or
#          tests/simulate_data.R in a synthetic run); degree days (HDD_FILE);
#          BAFA's funded heating systems (BAFA_DIR and BAFA_FILES, secure); the
#          census of 2022 (CENSUS_FILE, secure); the BKG's districts (KREIS_SHP)
# Outputs: CLEAN_DATA_DIR/experts.rds    one row per person, key resp_uid
#          CLEAN_DATA_DIR/vignettes.rds  one row per person x vignette, key
#                                        resp_uid x vig_num
#          CLEAN_DATA_DIR/reference_values.rds  means, shares and quartiles, the
#                                        common reference of the estimation
#                                        scripts
#          objects for 07_report.R: attempts, attempts_report, availability,
#          bafa_dates, bafa_districts, bafa_persons, bafa_rows, bafa_states,
#          bafa_status, bafa_years,
#          expert_arms, in_reference, outlier_counts, preference_report,
#          share_questions, share_sums
# Checks : unique keys; row counts around every join; known answers of Q17, Q20
#          and the questions of sections 13 and 14; degree days for every region
#          of an expert; BAFA's files, their columns and dates; the minimum cell
#          of the reference values
################################################################################
# Every data decision of the project is made here, once, for every analysis:
#   1. one row per person (Max, 2026-11-09)
#   2. the expert group (project team, September 2026; NA if none can be
#      assigned, Max, 2026-11-09)
#   3. the arm of the vignette experiment
#   4. the last question answered
#   5. the energy prices per kWh (Max, 2026-10-19, 2026-10-20 and 2026-11-09)
#   6. the expected price rises (Max, 2026-10-27)
#   7. the heating at home, and its four groups (Max, 2026-11-01, 2026-11-09 and
#      2026-11-14)
#   8. the heating degree days (Max, 2026-10-27)
#   9. the time and risk preference scores
#  10. the outlier rule, a training completed before the age of 15, age and the
#      years since training (Max, 2026-10-28, 2026-11-09 and 2026-11-14)
#  11. the shares of the technologies, and the heat pump's share of the expert's
#      group (Max, 2026-10-29, 2026-11-09 and 2026-11-14)
#  12. courses on heat pumps (Max, 2026-11-14)
#  13. the research terms of the main model: owner, employees, service area, main
#      customers, the carbon price, education (Max, 2026-11-28)
#  14. the terms of the reference models: barriers, criteria (2026-11-28), BAFA
#      (Max, 2026-11-29)
#  15. which candidates are available, and the values that fill a blank (Max,
#      2026-11-28)
# What depends on a sample or a model stays in the estimation scripts: centring,
# the dummies for missing answers, filling a blank with the value of section 15,
# how the prices enter, z-scores.

# 0. Settings ------------------------------------------------------------------

# Reported prices (Q15): what households among the expert's clients paid per kWh
# of each fuel in January and February 2026, in cent. A blank means none of the
# clients uses the fuel, or "do not know". Answers in another unit are converted,
# in this order:
#   (1) below PRICE_EURO_BELOW: euro instead of cent, times 100. Heating oil up
#       to OIL_EURO_UP_TO too: it cost about 1 euro per litre in January 2026, so
#       such an answer is euro per litre (Max, 2026-11-09)
#   (2) oil within OIL_PER_LITRE (after (1)): cent per litre, divided by 10 (1 l
#       of heating oil is about 10 kWh, as the question says)
#   (3) pellets within PELLETS_PER_KG (after (1)): cent per kg, divided by 5 (1 kg
#       of pellets is about 5 kWh, as the question says)
#   (4) more than PRICE_VALID_FACTOR times above or below the median answer for
#       the fuel: cannot be read as a price per kWh, counts as not reported
# The bounds are wide on purpose: the survey measures beliefs (factor 5, Max,
# 2026-11-09). Band of (3): pellets cost about 400 euro per tonne, 40 cent per
# kg; it starts at 20, above plausible answers per kWh (median about 8 cent).
PRICE_FUELS <- c("gas", "hpelec", "dh", "oil", "pellet")
PRICE_EURO_BELOW <- 1
OIL_EURO_UP_TO <- 1.4
OIL_PER_LITRE <- c(40, 140)
PELLETS_PER_KG <- c(20, 70)
PRICE_VALID_FACTOR <- 5

# Expected prices (Q17): the price of each fuel in five years against the start
# of 2026. The answers exactly as in the data (note "10%" against "10 %"). An
# expert expects a rise with either answer "höher". The question asks about the
# price, not the price after inflation.
PEXP_ANSWERS <- c("mehr als 10% niedriger", "bis zu 10 % niedriger",
                  "ungefähr gleich", "bis zu 10 % höher", "mehr als 10% höher")
PEXP_RISE <- c("bis zu 10 % höher", "mehr als 10% höher")

# Heating at home (Q20)
OWN_HEATING_ANSWERS <- c("Wärmepumpe", "Pelletheizung", "Fernwärme", "Gasheizung",
                         "Ölheizung", "Hybridheizung", "Sonstiges")
# ... and its four groups (Max, 2026-11-14). Conventional heating is the reference
# of the models; "Sonstiges", a blank and an expert who never saw Q20 form a group
# of their own.
OWN_HEATING_GROUPS <- c(
  "Wärmepumpe" = "Heat pump",
  "Pelletheizung" = "Other renewable", "Fernwärme" = "Other renewable",
  "Hybridheizung" = "Other renewable",
  "Gasheizung" = "Conventional", "Ölheizung" = "Conventional",
  "Sonstiges" = "Other or not stated", "Keine Angabe" = "Other or not stated"
)

# A training completed before this age cannot be read (Max, 2026-11-14)
TRAINING_MIN_AGE <- 15

# The outlier rule, over everyone who answered, so that an answer is kept or
# removed in every table alike (Max, 2026-10-28 and 2026-11-09), in this order:
# (a) an answer outside VALID_RANGE is impossible and goes: the years as the sheet
# data_quality of the report flags them, and a negative count or carbon price;
# (b) a carbon price range whose lower end lies above its upper end loses both
# ends; (c) the variables of TRIMMED_VARIABLES have no upper bound, so they also
# lose the answers below and above TRIM_QUANTILES (config.R, as the notes of the
# tables quote them) of what is left. The years are not trimmed: that would remove
# the genuinely oldest and youngest experts.
VALID_RANGE <- list(
  dem_birthyear = c(1920, 2010),
  dem_training_year = c(1930, 2026),
  firm_employees = c(0, Inf),
  adv_households = c(0, Inf),
  co2_est_low = c(0, Inf),
  co2_est_high = c(0, Inf)
)
OUTLIER_VARIABLES <- names(VALID_RANGE)
TRIMMED_VARIABLES <- c("firm_employees", "adv_households", "co2_est_low",
                       "co2_est_high")

# The technologies of Q10b and Q11b (adv_share_<suffix>, mix25_<suffix>)
SHARE_SUFFIXES <- c("hp", "pellet", "dh", "gas", "oil", "hybrid", "other")

# The research terms of the main model, coded in section 13 (selection note 2.2;
# Max, 2026-11-28). Q6 in distance bands: "bundesweit" joins "bis 100 km", as the
# soft launch did not offer it; "Bietet keine an" and "Sonstiges" are not named
# here, so they count as blanks.
SERVICE_AREA_BANDS <- c(
  "bis 20 km" = "Up to 20 km",
  "bis 50 km" = "Up to 50 km",
  "bis 100 km" = "Up to 100 km or nationwide",
  "bundesweit" = "Up to 100 km or nationwide"
)
# Q22 in two groups, one dummy (Max, 2026-11-29): a university degree against
# vocational training, which takes no degree, an apprenticeship and a master
# craftsman or technician. From 2026-11-28 to 29 three groups, with an
# apprenticeship or no degree apart, but on the real data that group held about
# 1% of the completers in arm fw and 2% in nofw, too few to carry a coefficient
# per technology. "Sonstiges", free text that 03_recode.R could not map, is not
# named here, so it counts as a blank.
EDUCATION_GROUPS <- c(
  "Kein Abschluss" = "Vocational training",
  "Abgeschlossene Lehre oder vergleichbarer Abschluss an einer Berufsschule" =
    "Vocational training",
  "Meister, Techniker oder vergleichbarer Abschluss" = "Vocational training",
  "Hochschulabschluss (Bachelor, Master, Diplom, Magister, Staatsexamen, Promotion)" =
    "University degree"
)

# The terms of the reference models, coded in section 14 (selection note 4.5).
# Q28's criterion ranked first in three kinds, as the note names them: a cost, a
# technical one, or future-proof. Which criterion is which kind is Claude's
# proposal of 2026-11-28, open: durability and a quick installation count as
# technical, subsidies as a cost.
CRITERION_KINDS <- c(
  "Langfristige Gesamtkosten für den Haushalt" = "Cost",
  "Höhe der Investitionskosten" = "Cost",
  "Fördermöglichkeiten" = "Cost",
  "Ausreichende Heizleistung bei sehr kalten Temperaturen" = "Technical",
  "Technische Umsetzbarkeit im Gebäude" = "Technical",
  "Langlebigkeit der Anlage" = "Technical",
  "Zeitnahe Umsetzbarkeit" = "Technical",
  "Zukunftssicherheit" = "Future-proof"
)
# Q19a to c, one count of barriers each
BARRIER_COUNTS <- c(ren = "barriers_renewable", dh = "barriers_dh",
                    conv = "barriers_conventional")

# Availability (selection note 2.1; Max, 2026-11-28): a candidate enters the main
# model if at least this share of the completers in each arm answered it
AVAILABILITY_SHARE <- 0.95
# Every candidate of the selection note's list (2.2) that was asked of every
# expert, with the column that is NA where it was left blank, and what the models
# do with a blank. `rule`: the share of 95% decides whether it enters the main
# model. The others are in or out by the note's argument: the profession is in the
# sample of every model; a blank price and a blank in Q17 have a dummy, the heating
# at home "not stated" is a group and a blank course counts as no (rules that
# existed, which stay); revenue is out, a second measure of size; the time and
# risk preferences, the barriers, the criteria and BAFA enter reference models
# only. Their shares are reported all the same.
CANDIDATES <- tribble(
  ~candidate,              ~question, ~variable,                ~blank,                ~rule,
  "profession",            "Q2",      "expert_group",           "not in the sample",   FALSE,
  "owner",                 "Q0a",     "is_owner",               "the arm's share",     TRUE,
  "employees",             "Q3",      "log_employees",          "the arm's mean",      TRUE,
  "revenue",               "Q4",      "firm_revenue",           "not a term",          FALSE,
  "service_area",          "Q6",      "service_area",           "the arm's shares",    TRUE,
  "main_customers",        "Q7",      "private_main_customer",  "the arm's share",     TRUE,
  "price_gas",             "Q15",     "price_gas_kwh",          "a dummy",             FALSE,
  "price_hpelec",          "Q15",     "price_hpelec_kwh",       "a dummy",             FALSE,
  "price_dh",              "Q15",     "price_dh_kwh",           "a dummy",             FALSE,
  "price_oil",             "Q15",     "price_oil_kwh",          "a dummy",             FALSE,
  "price_pellet",          "Q15",     "price_pellet_kwh",       "a dummy",             FALSE,
  "expectation_gas",       "Q17",     "pexp_gas",               "a dummy",             FALSE,
  "expectation_hpelec",    "Q17",     "pexp_hpelec",            "a dummy",             FALSE,
  "expectation_dh",        "Q17",     "pexp_dh",                "a dummy",             FALSE,
  "expectation_oil",       "Q17",     "pexp_oil",               "a dummy",             FALSE,
  "expectation_pellet",    "Q17",     "pexp_pellet",            "a dummy",             FALSE,
  "carbon_price_heard",    "Q18",     "heard_carbon_price",     "the arm's share",     TRUE,
  "time_preference",       "Time",    "tp_score",               "the arm's mean",      FALSE,
  "risk_preference",       "Risk",    "risk_score",             "the arm's mean",      FALSE,
  "barriers",              "Q19a",    "barriers_renewable",     "the arm's mean",      FALSE,
  "barriers",              "Q19b",    "barriers_dh",            "the arm's mean",      FALSE,
  "barriers",              "Q19c",    "barriers_conventional",  "the arm's mean",      FALSE,
  "criteria",              "Q28",     "main_criterion",         "the arm's shares",    FALSE,
  "heating_at_home",       "Q20",     "dem_own_heating",        "a group of its own",  FALSE,
  "age",                   "Q21",     "age",                    "the arm's mean",      TRUE,
  "education",             "Q22",     "education_group",        "the arm's shares",    TRUE,
  "years_since_training",  "Q23",     "years_since_training",   "the arm's mean",      TRUE,
  "hp_course",             "Q24",     "cpd_hp",                 "counts as no",        FALSE,
  "bafa",                  "BAFA",    "bafa_log_heat_pumps",    "the arm's mean",      FALSE
)
# The levels of the categorical terms, whose blank takes the arm's share of each
CATEGORY_LEVELS <- list(
  service_area = unique(SERVICE_AREA_BANDS),
  education_group = unique(EDUCATION_GROUPS),
  main_criterion = unique(CRITERION_KINDS)
)

# 1. One row per person --------------------------------------------------------
# survey_main has one row per started questionnaire. A person who starts twice
# has two rows with one token (always inside one wave). The furthest attempt
# stays: completed before not completed, then the highest page; between attempts
# equal on both, the one started first (Max, 2026-11-09), and between attempts
# equal on that too, the first by resp_uid (the sheet attempts counts the ties).
# So a person who broke off and came back counts as a completer, not also as a
# break-off. A questionnaire without a token is a person of its own. A token is
# per survey, so one person invited in two waves stays two people here: only a
# token list could tell.
survey_main <- readRDS(file.path(CLEAN_DATA_DIR, "survey_main.rds"))
vignettes_long <- readRDS(file.path(CLEAN_DATA_DIR, "vignettes_long.rds"))
n_attempts_all <- nrow(survey_main)

# coalesce(): the first value that is not NA
attempts <- survey_main %>%
  mutate(person = coalesce(meta_token, resp_uid)) %>%
  group_by(wave, person) %>%
  mutate(n_attempts = n()) %>%
  ungroup()
# desc(): from the largest down
experts <- attempts %>%
  arrange(desc(is_complete), desc(meta_lastpage), meta_startdate) %>%
  distinct(wave, person, .keep_all = TRUE) %>%
  arrange(resp_uid)
check_unique(experts, "resp_uid")

attempts_report <- tibble(
  step = c("Started questionnaires (rows of survey_main)",
           "Persons (one row per invitation)",
           "Further attempts left out",
           "Persons who completed",
           "Completed questionnaires",
           "Repeat completions of one invitation",
           "Persons who never completed"),
  n = c(n_attempts_all, nrow(experts), n_attempts_all - nrow(experts),
        sum(experts$is_complete), sum(survey_main$is_complete),
        sum(survey_main$is_complete) - sum(experts$is_complete),
        sum(!experts$is_complete))
)
print(attempts_report)

# 2. The expert group ----------------------------------------------------------
# Q2 allows several ticks, so one expert can fall into several categories. Every
# expert gets exactly one group, by this priority:
#   1. HVAC installers  ticked "Sanitär-, Heizungs-, Klimatechnik"
#   2. Chimney sweeps   ticked "Schornsteinfeger", but not HVAC
#   3. Energy advisers  ticked "Energieberatungsbüro" or "Architektur- /
#      Bauingenieurbüro / sonstiges Ingenieurbüro", or filled in "Sonstige" but
#      neither trade
# NA: Q2 not answered, or the page submitted without any category. The trades
# take priority over energy advice. To change the rule, reorder the case_when().
experts <- experts %>%
  mutate(
    expert_group = case_when(
      is.na(firm_cat_hvac) ~ NA_character_,
      firm_cat_hvac == "Ja" ~ "HVAC installers",
      firm_cat_chimney == "Ja" ~ "Chimney sweeps",
      firm_cat_energyadvice == "Ja" ~ "Energy advisers",
      firm_cat_engineering == "Ja" ~ "Energy advisers",
      !is.na(firm_cat_other) ~ "Energy advisers",
      TRUE ~ NA_character_
    ),
    expert_group_note = case_when(
      !is.na(expert_group) ~ "assigned",
      is.na(firm_cat_hvac) ~ "Q2 not answered",
      TRUE ~ "no category ticked"
    ),
    expert_group = factor(expert_group, levels = EXPERT_GROUPS)
  )
group_assignment <- experts %>%
  count(expert_group, expert_group_note, is_complete, .drop = FALSE)
print(group_assignment)

# The experts over whom the medians, means and quartiles below are taken: the
# completed questionnaires of the three groups in both arms. They are the same
# for both arms, so that every estimation script can share one reference expert.
in_reference <- experts$is_complete & !is.na(experts$expert_group)

# 3. The arm of the vignette experiment ----------------------------------------
# As in vignettes_long: observed from the answers or, for an expert who answered
# no vignette, routed from Q6a. An expert who answered in both arms (arm_conflict,
# one expert, who did not complete) has no arm, and their vignettes are left out
# in section 12, so that an expert and a vignette number identify a row.
expert_arms <- vignettes_long %>%
  filter(!arm_conflict, !is.na(vig_arm)) %>%
  distinct(resp_uid, vig_arm)
check_unique(expert_arms, "resp_uid")
n_experts <- nrow(experts)
experts <- experts %>%
  left_join(expert_arms %>% transmute(resp_uid, arm = as.character(vig_arm)),
            by = "resp_uid", relationship = "one-to-one") %>%
  mutate(arm = factor(arm, levels = c("fw", "nofw")))
stopifnot(nrow(experts) == n_experts)

# 4. The last question answered ------------------------------------------------
# LimeSurvey's page counter cannot be read as a question: pages hidden by routing
# still count, so one page number stands for different questions for different
# experts. A question has a time exactly when the expert submitted its page.
last_questions <- question_times(experts, vignettes_long %>%
                                   filter(resp_uid %in% experts$resp_uid)) %>%
  arrange(resp_uid, desc(position)) %>%
  distinct(resp_uid, .keep_all = TRUE) %>%
  transmute(resp_uid, last_question_position = position,
            last_question = label, last_section = as.character(section))
experts <- experts %>%
  left_join(last_questions, by = "resp_uid", relationship = "one-to-one") %>%
  mutate(last_question_position = coalesce(last_question_position, 0L),
         last_question = coalesce(last_question, "No question answered"))
stopifnot(nrow(experts) == n_experts)

# 5. Energy prices per kWh (Q15) -----------------------------------------------
# price_<fuel>_kwh: cent per kWh, NA if blank or not usable.
# price_<fuel>_treatment: what happened to the answer.
reference_prices <- tibble()
for (fuel in PRICE_FUELS) {
  reported <- experts[[paste0("price_", fuel)]]
  treatment <- if_else(is.na(reported), "blank", "as reported")

  # (1) euro instead of cent; for oil, euro per litre up to OIL_EURO_UP_TO
  is_euro <- !is.na(reported) & reported < PRICE_EURO_BELOW
  if (fuel == "oil") {
    is_euro <- !is.na(reported) & reported <= OIL_EURO_UP_TO
  }
  price <- if_else(is_euro, reported * 100, reported)
  treatment[is_euro] <- "euro"

  # (2) oil per litre, (3) pellets per kg
  is_per_unit <- rep(FALSE, length(price))
  if (fuel == "oil") {
    is_per_unit <- !is.na(price) &
      price >= OIL_PER_LITRE[1] & price <= OIL_PER_LITRE[2]
    price <- if_else(is_per_unit, price / 10, price)
  }
  if (fuel == "pellet") {
    is_per_unit <- !is.na(price) &
      price >= PELLETS_PER_KG[1] & price <= PELLETS_PER_KG[2]
    price <- if_else(is_per_unit, price / 5, price)
  }
  treatment[is_per_unit & !is_euro] <- "per litre or kg"
  treatment[is_per_unit & is_euro] <- "euro and per litre or kg"

  # (4) far from the median answer: not a price per kWh
  price_median <- median(price[in_reference], na.rm = TRUE)
  lower <- price_median / PRICE_VALID_FACTOR
  upper <- price_median * PRICE_VALID_FACTOR
  is_unusable <- !is.na(price) & (price < lower | price > upper)
  price[is_unusable] <- NA
  treatment[is_unusable] <- "not usable"

  experts[[paste0("price_", fuel, "_kwh")]] <- price
  experts[[paste0("price_", fuel, "_treatment")]] <- treatment

  n_usable <- sum(!is.na(price[in_reference]))
  if (n_usable < MIN_N) {
    stop("Only ", n_usable, " usable prices of ", fuel, ": fewer than ", MIN_N,
         " answers behind its mean and quartiles")
  }
  quartiles <- quantile(price[in_reference], c(0.25, 0.75), na.rm = TRUE,
                        names = FALSE)
  reference_prices <- bind_rows(reference_prices, tibble(
    fuel = fuel, n = n_usable, median = price_median, lower = lower,
    upper = upper, mean = mean(price[in_reference], na.rm = TRUE),
    q25 = quartiles[1], q75 = quartiles[2]
  ))
}
print(reference_prices)

# 6. Expected price rises (Q17) ------------------------------------------------
# pexp_<fuel>_rise: 1 if the expert expects the price to rise, 0 if not, NA if
# blank
reference_expectations <- tibble()
for (fuel in PRICE_FUELS) {
  answer <- as.character(experts[[paste0("pexp_", fuel)]])
  # setdiff(): the values of the first that are not in the second
  unknown_answers <- setdiff(unique(answer[!is.na(answer)]), PEXP_ANSWERS)
  if (length(unknown_answers) > 0) {
    stop("pexp_", fuel, " has answers that are not in PEXP_ANSWERS: ",
         paste(unknown_answers, collapse = ", "))
  }
  rise <- if_else(is.na(answer), NA_real_, if_else(answer %in% PEXP_RISE, 1, 0))
  experts[[paste0("pexp_", fuel, "_rise")]] <- rise
  n_answered <- sum(!is.na(rise[in_reference]))
  if (n_answered < MIN_N) {
    stop("Only ", n_answered, " answers of pexp_", fuel, ": fewer than ", MIN_N,
         " answers behind the share expecting a rise")
  }
  reference_expectations <- bind_rows(reference_expectations, tibble(
    fuel = fuel, answered = n_answered,
    share_rise = mean(rise[in_reference], na.rm = TRUE)
  ))
}
print(reference_expectations)

# 7. The heating at home (Q20) -------------------------------------------------
# own_heating: the answer as text, "Keine Angabe" if left blank, NA for an expert
# who stopped before Q20 and never saw it (Max, 2026-11-09). heat_pump_at_home: 1
# if a heat pump heats the expert's home, else 0, NA where own_heating is;
# "Sonstiges" and no answer count as no heat pump. Completers saw Q20, so the
# reference values and the estimation samples hold no NA.
own_heating_answer <- as.character(experts$dem_own_heating)
unknown_answers <- setdiff(unique(own_heating_answer[!is.na(own_heating_answer)]),
                           OWN_HEATING_ANSWERS)
if (length(unknown_answers) > 0) {
  stop("dem_own_heating has answers that are not in OWN_HEATING_ANSWERS: ",
       paste(unknown_answers, collapse = ", "))
}
# Reached Q20: completed, got as far as Q20, or answered it, also if a wave should
# lack its response time
q20_position <- QUESTIONNAIRE$position[QUESTIONNAIRE$item == "time_dem_own_heating"]
reached_q20 <- experts$is_complete |
  experts$last_question_position >= q20_position | !is.na(own_heating_answer)
experts <- experts %>%
  mutate(own_heating = if_else(reached_q20,
                               coalesce(own_heating_answer, "Keine Angabe"),
                               NA_character_),
         heat_pump_at_home = if_else(own_heating == "Wärmepumpe", 1, 0))
reference_own_heating <- numeric(0)
for (answer_level in c(OWN_HEATING_ANSWERS, "Keine Angabe")) {
  reference_own_heating[answer_level] <-
    mean(experts$own_heating[in_reference] == answer_level)
}
# own_heating_group: the four groups of OWN_HEATING_GROUPS (Max, 2026-11-14). An
# expert who never saw Q20 (own_heating NA) counts as not stated. unname(): the
# groups without the answers as names.
experts <- experts %>%
  mutate(own_heating_group = coalesce(unname(OWN_HEATING_GROUPS[own_heating]),
                                      "Other or not stated"))
reference_own_heating_group <- numeric(0)
for (group_level in unique(OWN_HEATING_GROUPS)) {
  reference_own_heating_group[group_level] <-
    mean(experts$own_heating_group[in_reference] == group_level)
}

# 8. Heating degree days -------------------------------------------------------
# Of the NUTS3 region of the expert's postcode in HDD_YEAR, from Eurostat. NA for
# an expert without nuts3 (no valid postcode, or a P.O.-box or large-customer
# postcode). A region of an expert without degree days would be a gap in the
# Eurostat data and stops the script.
hdd_regions <- read.csv(HDD_FILE) %>%
  filter(indic_nrg == "HDD", TIME_PERIOD == HDD_YEAR) %>%
  transmute(nuts3 = geo, hdd = OBS_VALUE)
experts <- experts %>%
  left_join(hdd_regions, by = "nuts3", relationship = "many-to-one")
stopifnot(nrow(experts) == n_experts)
n_region_without_hdd <- sum(!is.na(experts$nuts3) & is.na(experts$hdd))
if (n_region_without_hdd > 0) {
  stop(n_region_without_hdd, " experts have a nuts3 without degree days in ",
       HDD_YEAR)
}
n_with_hdd <- sum(!is.na(experts$hdd[in_reference]))
if (n_with_hdd < MIN_N) {
  stop("Only ", n_with_hdd, " experts with degree days: fewer than ", MIN_N,
       " answers behind their mean and quartiles")
}
hdd_quartiles <- quantile(experts$hdd[in_reference], c(0.25, 0.75), na.rm = TRUE,
                          names = FALSE)
reference_hdd <- list(year = HDD_YEAR, n = n_with_hdd,
                      mean = mean(experts$hdd[in_reference], na.rm = TRUE),
                      q25 = hdd_quartiles[1], q75 = hdd_quartiles[2])

# 9. Time and risk preferences -------------------------------------------------
preferences <- add_preference_scores(experts)
experts <- preferences$data
preference_report <- preferences$report
print(preference_report)

# 10. The outlier rule, age and duration ---------------------------------------
# <variable>_clean is the answer, NA if it fails the rule of section 0
# (a) Impossible answers
outlier_counts <- tibble()
possible <- list()
for (variable in OUTLIER_VARIABLES) {
  values <- experts[[variable]]
  valid_range <- VALID_RANGE[[variable]]
  is_impossible <- !is.na(values) &
    (values < valid_range[1] | values > valid_range[2])
  values[is_impossible] <- NA
  possible[[variable]] <- values
  outlier_counts <- bind_rows(outlier_counts, tibble(
    variable = variable, answered = sum(!is.na(experts[[variable]])),
    impossible = sum(is_impossible), reversed = 0L, trimmed = NA_integer_,
    used = NA_integer_
  ))
}
# (b) A carbon price range whose lower end lies above its upper end cannot be
# read: both ends go, before the tails, so that they play no part in them
is_reversed <- coalesce(possible$co2_est_low > possible$co2_est_high, FALSE)
possible$co2_est_low[is_reversed] <- NA
possible$co2_est_high[is_reversed] <- NA
is_carbon_price <- outlier_counts$variable %in% c("co2_est_low", "co2_est_high")
outlier_counts$reversed[is_carbon_price] <- sum(is_reversed)
# (c) The tails, of the variables without an upper bound
for (k in seq_along(OUTLIER_VARIABLES)) {
  variable <- OUTLIER_VARIABLES[k]
  values <- possible[[variable]]
  if (variable %in% TRIMMED_VARIABLES) {
    limits <- quantile(values, TRIM_QUANTILES, names = FALSE, na.rm = TRUE)
    values[!is.na(values) & (values < limits[1] | values > limits[2])] <- NA
  }
  experts[[paste0(variable, "_clean")]] <- values
  outlier_counts$trimmed[k] <- sum(!is.na(possible[[variable]])) - sum(!is.na(values))
  outlier_counts$used[k] <- sum(!is.na(values))
}
# (d) A training completed before the age of TRAINING_MIN_AGE cannot be read: the
# year of training goes (Max, 2026-11-14). After (a) to (c), so between valid years
# only; without a valid year of birth the year of training stays.
age_at_training <- experts$dem_training_year_clean - experts$dem_birthyear_clean
is_too_young <- coalesce(age_at_training < TRAINING_MIN_AGE, FALSE)
experts$dem_training_year_clean[is_too_young] <- NA
is_training_row <- outlier_counts$variable == "dem_training_year"
outlier_counts$too_young <- 0L
outlier_counts$too_young[is_training_row] <- sum(is_too_young)
outlier_counts$used[is_training_row] <- sum(!is.na(experts$dem_training_year_clean))
print(outlier_counts)

experts <- experts %>%
  mutate(age = SURVEY_YEAR - dem_birthyear_clean,
         years_since_training = SURVEY_YEAR - dem_training_year_clean,
         interview_minutes = time_interview / 60)

# 11. The shares of the technologies (Q10b, Q11b) -------------------------------
# <variable>_filled: for an expert who gave shares in the question (a total above
# 0), the share, 0 where the technology was left blank; NA for the others. Used
# as reported, also where they do not sum to 100, which is counted. An expert with
# a share outside 0 to 100 misread the question: all their shares of it count as
# not given, which is counted too (Max, 2026-11-09).
share_sums <- tibble()
share_questions <- list(
  "Q10b (recommendations)" = paste0("adv_share_", SHARE_SUFFIXES),
  "Q11b (installations)" = paste0("mix25_", SHARE_SUFFIXES)
)
for (question in names(share_questions)) {
  share_variables <- share_questions[[question]]
  # rowSums(): the sum of each row, here the shares outside 0 to 100
  is_outside <- rowSums(experts[share_variables] < 0 |
                          experts[share_variables] > 100, na.rm = TRUE) > 0
  total <- rowSums(experts[share_variables], na.rm = TRUE)
  gave_shares <- total > 0 & !is_outside
  for (variable in share_variables) {
    experts[[paste0(variable, "_filled")]] <- if_else(
      gave_shares, coalesce(as.numeric(experts[[variable]]), 0), NA_real_
    )
  }
  share_sums <- bind_rows(share_sums, tibble(
    question = question, answered = sum(gave_shares),
    outside_0_100 = sum(is_outside),
    not_100 = sum(gave_shares & abs(total - 100) > 1e-6)
  ))
}
print(share_sums)

# The heat pump's share of the expert's own systems of the past year (Max,
# 2026-11-14): of those installed in 2025 for the HVAC installers (Q11b), of the
# recommendations of the last year for the energy advisers and chimney sweeps
# (Q10b). NA for the other group, and where the question was not answered. %in%:
# FALSE also for an expert without a group.
experts <- experts %>%
  mutate(
    hp_share_installed = if_else(expert_group %in% "HVAC installers",
                                 mix25_hp_filled, NA_real_),
    hp_share_recommended = if_else(
      expert_group %in% c("Energy advisers", "Chimney sweeps"),
      adv_share_hp_filled, NA_real_
    )
  )

# 12. Courses on heat pumps (Q24) ----------------------------------------------
# hp_course: 1 if the expert completed a course on heat pumps, or as an electrician
# for heat pumps, in the last three years (proposed by Claude, agreed by Max,
# 2026-11-14); a blank counts as no (Max, 2026-11-14), also for an expert who never
# saw Q24
experts <- experts %>%
  mutate(hp_course = if_else(cpd_hp %in% "Ja" | cpd_hp_electrician %in% "Ja", 1, 0))

# 13. The research terms of the main model (selection note 2.2) ----------------
# The characteristics of the expert and the firm that the run of December 2026
# adds to the main model, each coded once here, by argument (Max, 2026-11-28; the
# settings in section 0). NA where the question was left blank or its answer
# counts as none: the estimation scripts set such a blank to the arm's mean or
# share (section 15).
#   is_owner               Q0a: 1 if owner or managing director, 0 if not
#   log_employees          Q3: log(1 + employees). From firm_employees_clean, so
#                          that an answer the outlier rule removed (section 10:
#                          below 0, or in its 0.5% tails) is a blank, set to the
#                          arm's mean (Claude's proposal, 2026-11-28, open: the
#                          note says only "log of 1 + employees")
#   service_area           Q6 in distance bands (SERVICE_AREA_BANDS)
#   private_main_customer  Q7: 1 if private households are ranked first, 0 if
#                          another group is; the soft launch's "weiß nicht" is
#                          NA since 02_read_stack.R
#   heard_carbon_price     Q18: 1 if the expert has heard of the carbon price on
#                          heating fuels, 0 if not
#   education_group        Q22 in two groups (EDUCATION_GROUPS)
# A level that the codings do not know would count as a blank, so it stops.
known_answers <- list(
  resp_is_owner = c("Ja", "Nein"),
  firm_radius_recoded = names(RADIUS_LABELS),
  cust_rank1 = names(CUSTOMER_LABELS),
  co2_heard = c("Ja", "Nein"),
  dem_education_recoded = names(EDUCATION_LABELS)
)
for (variable in names(known_answers)) {
  answers <- as.character(experts[[variable]])
  unknown_answers <- setdiff(unique(answers[!is.na(answers)]),
                             known_answers[[variable]])
  if (length(unknown_answers) > 0) {
    stop(variable, " has answers that its coding does not know: ",
         paste(unknown_answers, collapse = ", "))
  }
}
experts <- experts %>%
  mutate(
    is_owner = case_when(resp_is_owner == "Ja" ~ 1,
                         resp_is_owner == "Nein" ~ 0,
                         TRUE ~ NA_real_),
    log_employees = log(1 + firm_employees_clean),
    service_area = unname(SERVICE_AREA_BANDS[as.character(firm_radius_recoded)]),
    private_main_customer = case_when(cust_rank1 == "Privathaushalte" ~ 1,
                                      !is.na(cust_rank1) ~ 0,
                                      TRUE ~ NA_real_),
    heard_carbon_price = case_when(co2_heard == "Ja" ~ 1,
                                   co2_heard == "Nein" ~ 0,
                                   TRUE ~ NA_real_),
    education_group = unname(EDUCATION_GROUPS[as.character(dem_education_recoded)])
  )

# 14. The terms of the reference models (selection note 4.5) -------------------
# Each reference model is the final main model plus one group of terms that the
# main model leaves out (Max, 2026-11-28). The time and risk preferences are
# tp_score and risk_score (section 9). The other codings are Claude's proposals
# of 2026-11-28, open:
#   barriers_<kind>      Q19a to c: the number of barriers ticked, every option
#                        but "I see no barriers", which alone counts 0; NA if the
#                        page was submitted without any tick, as the expert may
#                        have skipped it (section_barriers_criteria.R counts
#                        them), or not reached
#   main_criterion       Q28: the kind of the criterion ranked first
#                        (CRITERION_KINDS); NA if blank
#   bafa_heat_pumps      BAFA's funded heat pumps at the expert's postcode (below),
#   bafa_log_heat_pumps  and log(1 + that number), the term of the reference model
for (topic in names(BARRIER_COUNTS)) {
  option_columns <- paste0("barr_", topic, "_", names(BARRIER_LABELS))
  answers <- character(0)
  for (column in option_columns) {
    answers <- c(answers, as.character(experts[[column]]))
  }
  unknown_answers <- setdiff(unique(answers[!is.na(answers)]), c("Ja", "Nicht Gewählt"))
  if (length(unknown_answers) > 0) {
    stop("Answers other than Ja and Nicht Gewählt in barr_", topic, "_: ",
         paste(unknown_answers, collapse = ", "))
  }
  barrier_columns <- paste0("barr_", topic, "_",
                            setdiff(names(BARRIER_LABELS), "none"))
  # rowSums(): the ticks of each expert
  n_ticks <- rowSums(experts[option_columns] == "Ja", na.rm = TRUE)
  n_barriers <- rowSums(experts[barrier_columns] == "Ja", na.rm = TRUE)
  experts[[BARRIER_COUNTS[[topic]]]] <- if_else(n_ticks > 0, n_barriers, NA_real_)
}
criteria <- as.character(experts$crit_rank1)
unknown_answers <- setdiff(unique(criteria[!is.na(criteria)]), names(CRITERION_KINDS))
if (length(unknown_answers) > 0) {
  stop("crit_rank1 has answers that CRITERION_KINDS does not know: ",
       paste(unknown_answers, collapse = ", "))
}
experts$main_criterion <- unname(CRITERION_KINDS[criteria])

# BAFA's funded heating systems (config.R): one row per proof of use, a building
# whose heat pump, biomass or solar thermal system BAFA funded on an application
# of 2021 to 2023 and that was installed and documented by the export of July
# 2024. Counted by technology at the expert's postcode (Max, 2026-11-29): every
# row, whatever the year it went into operation, which runs into 2024; one per
# row, also where ANZAHL_ANLAGEN_VN counts several systems (one building, one
# decision, as in the vignettes: Claude's reason); at its site (STANDORT_PLZ), not
# at the applicant's address. A system whose proof of use came after the export is
# missing.
# An expert gets a count only at a geographic postcode (in Eurostat's list,
# plz_in_nuts_list), and 0 there without a row, as BAFA funded no such system
# there. Another postcode (a P.O. box, a large customer) and no postcode give NA,
# also where BAFA's file has rows at it, which can only be wrong postcodes, as no
# building stands there (Claude's proposals, 2026-11-29, open). The estimation
# scripts set NA to the arm's mean (section 15), as for the degree days.
# How well BAFA's postcodes match, for the report (Max, 2026-11-29): of the rows
# counted, those at a geographic postcode of 2025 (Eurostat's list, as for the
# experts), at one that only the lookup of states knows (a P.O. box or a large
# customer, where no building stands), and at one that neither knows (changed
# since 2021 to 2023, or wrong); the rows whose state in BAFA's file is not the
# state of their postcode (a wrong postcode or a wrong state; a postcode in two
# states is left out); and the geographic postcodes without any row.
bafa_inputs <- c(file.path(BAFA_DIR, BAFA_FILES), PLZ_NUTS3_FILE, PLZ_LOOKUP_FILE,
                 CENSUS_FILE, KREIS_SHP)
if (!all(file.exists(bafa_inputs))) {
  stop("These inputs are missing: ",
       paste(bafa_inputs[!file.exists(bafa_inputs)], collapse = ", "),
       "\nFix BAFA_DIR, BAFA_FILES, PLZ_NUTS3_FILE, PLZ_LOOKUP_FILE, CENSUS_FILE ",
       "or KREIS_SHP in config.R.")
}
# The two lists of postcodes, read as 03_recode.R reads them for the experts: a
# deliberate copy of its few lines, so a change to one goes to the other too
geographic_plz <- read_delim(PLZ_NUTS3_FILE, delim = ";",
                             col_types = cols(.default = col_character())) %>%
  transmute(plz = str_remove_all(CODE, "'"), nuts3 = str_remove_all(NUTS3, "'"))
check_unique(geographic_plz, "plz")
plz_lookup <- read_csv(PLZ_LOOKUP_FILE, col_types = cols(
  plz = col_character(), bl_code = col_character(), bundesland = col_character(),
  n_states = col_integer(), share = col_double(), n_places = col_integer()
))
bafa_counts <- tibble(plz = character(0))
bafa_rows <- tibble()
bafa_status <- tibble()
bafa_years <- tibble()
bafa_states <- tibble()
bafa_dates <- tibble(technology = character(0), column = character(0),
                     form = character(0), rows = integer(0))
for (technology in names(BAFA_FILES)) {
  # openxlsx2::wb_load(): the workbook of an .xlsb or .xlsx file, with the data of
  # the named sheet only; it stops if there is no such sheet.
  # wb_get_sheet_names(): every sheet of the workbook. Another sheet would hold
  # rows that are not read, as where an export runs past Excel's 1,048,576 rows,
  # so it stops the cleaning.
  workbook <- openxlsx2::wb_load(file.path(BAFA_DIR, BAFA_FILES[[technology]]),
                                 sheet = BAFA_SHEETS[[technology]])
  sheets <- openxlsx2::wb_get_sheet_names(workbook)
  if (length(sheets) != 1) {
    stop(BAFA_FILES[[technology]], " has the sheets ", paste(sheets, collapse = ", "),
         ", of which only ", BAFA_SHEETS[[technology]], " would be read")
  }
  # wb_to_df(): the sheet as a data frame, a column of dates as Date
  rows <- openxlsx2::wb_to_df(workbook, sheet = BAFA_SHEETS[[technology]])
  missing_columns <- setdiff(c("STATUS", "ANTRAGSDATUM", "INBETRIEBNAHMEDATUM",
                               "STANDORT_PLZ", "BUNDESLAND_NAME"), names(rows))
  if (length(missing_columns) > 0) {
    stop(BAFA_FILES[[technology]], " lacks the columns ",
         paste(missing_columns, collapse = ", "))
  }
  # A date column comes as Date. Where some of its cells are text, openxlsx2 reads
  # the whole column as text: a date cell as 2022-01-05, a text cell as written.
  # Both that form and a German date (05.01.2022) are read, from the first ten
  # characters; anything else counts as no date, as the dates only sort the rows
  # into years for the report. bafa_dates shows the forms that could not be read,
  # a digit as 9 and a letter as a, so that no value itself is shown (Claude's
  # proposal, 2026-11-29, open).
  for (column in c("ANTRAGSDATUM", "INBETRIEBNAHMEDATUM")) {
    values <- rows[[column]]
    if (is.character(values)) {
      first_ten <- substr(trimws(values), 1, 10)
      dates <- coalesce(as.Date(first_ten, format = "%Y-%m-%d"),
                        as.Date(first_ten, format = "%d.%m.%Y"))
      is_unread <- !is.na(values) & trimws(values) != "" & is.na(dates)
      message(column, " of ", BAFA_FILES[[technology]], " is text: ",
              sum(!is.na(dates)), " values read as dates, ", sum(is_unread), " not")
      forms <- str_replace_all(str_replace_all(values[is_unread], "[0-9]", "9"),
                               "[[:alpha:]]", "a")
      dates_of_technology <- tibble(form = forms) %>%
        count(form, name = "rows") %>%
        mutate(technology = technology, column = column) %>%
        select(technology, column, form, rows)
      bafa_dates <- bind_rows(bafa_dates, dates_of_technology)
      rows[[column]] <- dates
    } else if (!inherits(values, "Date")) {
      stop(column, " of ", BAFA_FILES[[technology]], " is read as ",
           class(values)[1], ", neither as dates nor as text")
    }
  }
  # The postcode is a number in some files, which drops the leading 0 (1067 for
  # 01067), and text in others, which can have lost it too. So both are read as
  # the number they show, and a postcode is a whole number from 01001 to 99998, as
  # for the experts (03_recode.R). Anything else is no postcode.
  plz_number <- suppressWarnings(as.numeric(rows$STANDORT_PLZ))
  is_postcode <- coalesce(plz_number >= 1001 & plz_number <= 99998 &
                            plz_number == floor(plz_number), FALSE)
  site_plz <- rep(NA_character_, nrow(rows))
  site_plz[is_postcode] <- sprintf("%05d", as.integer(plz_number[is_postcode]))
  # format(): the year of a date, as text
  year_in_operation <- as.integer(format(rows$INBETRIEBNAHMEDATUM, "%Y"))
  year_applied <- as.integer(format(rows$ANTRAGSDATUM, "%Y"))
  is_counted <- !is.na(site_plz)
  # Rows with several systems, for the report; solar thermal has no such column
  n_several_systems <- NA_integer_
  if ("ANZAHL_ANLAGEN_VN" %in% names(rows)) {
    n_several_systems <- sum(is_counted & rows$ANZAHL_ANLAGEN_VN > 1, na.rm = TRUE)
  }
  # How the postcodes match (above)
  is_geographic_plz <- site_plz %in% geographic_plz$plz
  in_lookup <- site_plz %in% plz_lookup$plz
  in_lookup_row <- match(site_plz, plz_lookup$plz)
  state_of_plz <- plz_lookup$bundesland[in_lookup_row]
  in_one_state <- plz_lookup$n_states[in_lookup_row] %in% 1
  is_other_state <- is_counted & in_one_state & !is.na(rows$BUNDESLAND_NAME) &
    rows$BUNDESLAND_NAME != state_of_plz
  bafa_rows <- bind_rows(bafa_rows, tibble(
    technology = technology,
    rows = nrow(rows),
    without_postcode = sum(!is_counted),
    counted = sum(is_counted),
    counted_with_several_systems = n_several_systems,
    postcodes = n_distinct(site_plz[is_counted]),
    at_geographic_postcode = sum(is_counted & is_geographic_plz),
    at_po_box_or_large_customer = sum(is_counted & in_lookup & !is_geographic_plz),
    at_postcode_in_no_list = sum(is_counted & !in_lookup & !is_geographic_plz),
    state_differs = sum(is_other_state),
    geographic_postcodes_without_row = sum(!(geographic_plz$plz %in% site_plz))
  ))
  # The pairs of states behind state_differs: a whole state there would be a
  # spelling, scattered rows wrong postcodes
  states_of_technology <- tibble(bafa_state = rows$BUNDESLAND_NAME[is_other_state],
                                 postcode_state = state_of_plz[is_other_state]) %>%
    count(bafa_state, postcode_state, name = "rows") %>%
    mutate(technology = technology) %>%
    select(technology, bafa_state, postcode_state, rows)
  bafa_states <- bind_rows(bafa_states, states_of_technology)
  # STATUS's codes are not documented yet, so the report shows them
  status_of_technology <- tibble(status = as.character(rows$STATUS),
                                 is_counted = is_counted) %>%
    group_by(status) %>%
    summarise(rows = n(), counted = sum(is_counted)) %>%
    ungroup() %>%
    mutate(technology = technology) %>%
    select(technology, status, rows, counted)
  bafa_status <- bind_rows(bafa_status, status_of_technology)
  # Every row by the year of its application and by the year it went into
  # operation, with a postcode or without, one row per year (Max, 2026-11-29). A
  # blank year counts the rows without that date, so that each column sums to the
  # rows. The applications end in 2023, the years in operation run into 2024,
  # which the export of July 2024 has only in part.
  applied_by_year <- tibble(year = year_applied) %>%
    count(year, name = "applied")
  in_operation_by_year <- tibble(year = year_in_operation) %>%
    count(year, name = "in_operation")
  # full_join() matches the two blank years too, as both count rows without a date
  years_of_technology <- applied_by_year %>%
    full_join(in_operation_by_year, by = "year", relationship = "one-to-one") %>%
    mutate(technology = technology,
           applied = coalesce(applied, 0L),
           in_operation = coalesce(in_operation, 0L)) %>%
    arrange(year) %>%
    select(technology, year, applied, in_operation)
  bafa_years <- bind_rows(bafa_years, years_of_technology)
  counts_of_technology <- tibble(plz = site_plz[is_counted]) %>%
    count(plz, name = paste0("bafa_", technology))
  # full_join(): every postcode of either table
  bafa_counts <- bafa_counts %>%
    full_join(counts_of_technology, by = "plz", relationship = "one-to-one")
}
check_unique(bafa_counts, "plz")
bafa_columns <- paste0("bafa_", names(BAFA_FILES))
# A postcode with rows of one technology and none of another has 0 of that one
for (column in bafa_columns) {
  bafa_counts[[column]] <- coalesce(bafa_counts[[column]], 0L)
}
experts <- experts %>%
  left_join(bafa_counts, by = "plz", relationship = "many-to-one")
stopifnot(nrow(experts) == n_experts)
is_geographic <- coalesce(experts$plz_in_nuts_list, FALSE)
for (column in bafa_columns) {
  experts[[column]] <- if_else(is_geographic, coalesce(experts[[column]], 0L),
                               NA_integer_)
}
experts$bafa_log_heat_pumps <- log(1 + experts$bafa_heat_pumps)

# The heat pumps BAFA funded per building of the expert's district (Max,
# 2026-11-29), next to the counts at the postcode. The district is the NUTS3
# region, the Kreis, as for the degree days: BAFA's rows at a geographic postcode
# go to its region by Eurostat's list, as the experts' postcodes do. The census of
# 2022 gives the residential buildings of each Kreis by its official key
# (ARS), and the BKG's list of districts (VG2500, KREIS_SHP) gives each key its
# NUTS3 region. That list is of 2026 and has Hanau apart, a kreisfreie Stadt
# since 2026-01-01, which the census and NUTS 2024 still count in the
# Main-Kinzig-Kreis (DE719): the census has no row for Hanau, so DE719 keeps the
# buildings of the whole Kreis. The buildings are the residential buildings
# (Wohngebäude, GEBAEUDEART_SYS_11; Max, 2026-11-29; until then the same day all
# buildings with living space), of May 2022; the heat pumps are of the
# applications of 2021 to 2023. Only the heat pumps, as asked.
# st_read(), st_drop_geometry(): the table of a shapefile without its shapes
kreis_nuts <- st_read(KREIS_SHP, quiet = TRUE) %>%
  st_drop_geometry() %>%
  distinct(ARS, NUTS)
check_unique(kreis_nuts, "ARS")
census_kreise <- read_excel(CENSUS_FILE, sheet = "CSV-Gebäude", col_types = "text") %>%
  filter(Regionalebene == "Stadtkreis/kreisfreie Stadt/Landkreis") %>%
  transmute(ars = `_RS`, buildings = GEBAEUDEART_SYS_11)
# A suppressed cell is a "." in the census; a Kreis without its number stops
if (!all(str_detect(census_kreise$buildings, "^[0-9]+$"))) {
  stop("The census has no number of buildings for the Kreise ",
       paste(census_kreise$ars[!str_detect(census_kreise$buildings, "^[0-9]+$")],
             collapse = ", "))
}
census_kreise$buildings <- as.numeric(census_kreise$buildings)
check_unique(census_kreise, "ars")
census_kreise <- census_kreise %>%
  left_join(kreis_nuts, by = c("ars" = "ARS"), relationship = "one-to-one")
if (any(is.na(census_kreise$NUTS))) {
  stop("Kreise of the census that the BKG's list lacks: ",
       paste(census_kreise$ars[is.na(census_kreise$NUTS)], collapse = ", "))
}
district_buildings <- census_kreise %>%
  group_by(nuts3 = NUTS) %>%
  summarise(census_district_buildings = sum(buildings)) %>%
  ungroup()
district_heat_pumps <- bafa_counts %>%
  inner_join(geographic_plz, by = "plz", relationship = "one-to-one") %>%
  group_by(nuts3) %>%
  summarise(bafa_district_heat_pumps = sum(bafa_heat_pumps)) %>%
  ungroup()
districts <- district_buildings %>%
  left_join(district_heat_pumps, by = "nuts3", relationship = "one-to-one") %>%
  mutate(bafa_district_heat_pumps = coalesce(bafa_district_heat_pumps, 0L),
         bafa_district_heat_pumps_per_building = bafa_district_heat_pumps /
           census_district_buildings)
regions_without_buildings <- setdiff(geographic_plz$nuts3, districts$nuts3)
if (length(regions_without_buildings) > 0) {
  stop("NUTS3 regions of Eurostat's list without the census's buildings: ",
       paste(regions_without_buildings, collapse = ", "))
}
experts <- experts %>%
  left_join(districts, by = "nuts3", relationship = "many-to-one")
stopifnot(nrow(experts) == n_experts,
          identical(is.na(experts$bafa_district_heat_pumps_per_building),
                    is.na(experts$nuts3)))
bafa_districts <- tibble(
  item = c("Kreise of the census", "NUTS3 regions with the census's buildings",
           "Heat pumps placed in a NUTS3 region",
           "Heat pumps per building, Germany",
           "Heat pumps per building across the regions: 25th percentile",
           "Heat pumps per building across the regions: median",
           "Heat pumps per building across the regions: 75th percentile",
           "Persons with a district's rate", "Completers with a district's rate"),
  value = c(nrow(census_kreise), nrow(districts),
            sum(districts$bafa_district_heat_pumps),
            sum(districts$bafa_district_heat_pumps) /
              sum(districts$census_district_buildings),
            quantile(districts$bafa_district_heat_pumps_per_building,
                     c(0.25, 0.5, 0.75), names = FALSE),
            sum(!is.na(experts$bafa_district_heat_pumps_per_building)),
            sum(experts$is_complete &
                  !is.na(experts$bafa_district_heat_pumps_per_building)))
)
bafa_persons <- tibble(item = c("Persons", "With a valid postcode",
                                "With a geographic postcode",
                                "At a postcode with a counted row",
                                "At a geographic postcode without any row (0 of all three)",
                                "At a postcode that is not geographic, with rows (NA)",
                                "No funded heat pump at the postcode (0)",
                                "Without a count (NA)"))
in_subset <- list(persons = rep(TRUE, nrow(experts)), completed = experts$is_complete)
for (subset in names(in_subset)) {
  keep <- in_subset[[subset]]
  bafa_persons[[subset]] <- c(sum(keep), sum(keep & !is.na(experts$plz)),
                              sum(keep & is_geographic),
                              sum(keep & experts$plz %in% bafa_counts$plz),
                              sum(keep & is_geographic &
                                    !(experts$plz %in% bafa_counts$plz)),
                              sum(keep & !is_geographic &
                                    experts$plz %in% bafa_counts$plz),
                              sum(keep & experts$bafa_heat_pumps %in% 0),
                              sum(keep & is.na(experts$bafa_heat_pumps)))
}
print(bafa_rows, width = Inf)
print(bafa_years, n = Inf)
print(bafa_status, n = Inf)
print(bafa_dates, n = Inf)
print(bafa_persons)
print(bafa_districts)

# 15. Availability, and the values that fill a blank --------------------------
# A candidate enters the main model if it was asked of every expert, not routed,
# and answered by at least AVAILABILITY_SHARE of the completers in each arm. This
# is judged here, once, on all completers of each arm, not on a sample that
# already requires the variable, and the estimation scripts read `passes`, so
# that no script chooses (selection note 2.1 and 2.2; Max, 2026-11-28). Only the
# candidates with `rule` read it; for the others it is reported.
availability <- tibble()
for (k in seq_len(nrow(CANDIDATES))) {
  values <- experts[[CANDIDATES$variable[k]]]
  for (arm_name in levels(experts$arm)) {
    is_completer <- experts$is_complete & experts$arm %in% arm_name
    in_arm_sample <- in_reference & experts$arm %in% arm_name
    availability <- bind_rows(availability, tibble(
      candidate = CANDIDATES$candidate[k],
      question = CANDIDATES$question[k],
      variable = CANDIDATES$variable[k],
      blank = CANDIDATES$blank[k],
      rule = CANDIDATES$rule[k],
      arm = arm_name,
      completers = sum(is_completer),
      answered = sum(is_completer & !is.na(values)),
      blanks_in_sample = sum(in_arm_sample & is.na(values))
    ))
  }
}
# A candidate with several columns (the barriers) passes if each does, in each arm
availability <- availability %>%
  mutate(share_answered = answered / completers,
         passes_in_arm = share_answered >= AVAILABILITY_SHARE) %>%
  group_by(candidate) %>%
  mutate(passes = all(passes_in_arm)) %>%
  ungroup()
print(availability %>%
        filter(rule) %>%
        select(candidate, arm, completers, answered, share_answered, passes),
      n = Inf)

# A blank in a research term is set to its arm's mean, a 0/1 term to its share,
# and each dummy of a categorical term to the share of its level, so that the
# main model keeps every completer with a profession (selection note 2.3;
# Claude's proposal, agreed by Max, 2026-11-28). The terms of the reference
# models get the same. Over the arm's completers with a group, which is the
# estimation sample of the arm. The estimation scripts fill the blanks in
# make_regressors(), as they centre the degree days; blanks_in_sample above says
# how many values each fills.
FILLED_BLANKS <- c("the arm's mean", "the arm's share", "the arm's shares")
filled_variables <- CANDIDATES$variable[CANDIDATES$blank %in% FILLED_BLANKS]
arm_values <- list()
for (arm_name in levels(experts$arm)) {
  in_arm_sample <- in_reference & experts$arm %in% arm_name
  arm_values[[arm_name]] <- list()
  for (variable in filled_variables) {
    values <- experts[[variable]][in_arm_sample]
    values <- values[!is.na(values)]
    if (length(values) < MIN_N) {
      stop("Only ", length(values), " answers of ", variable, " in arm ", arm_name,
           ": fewer than ", MIN_N, " behind the value that fills its blanks")
    }
    if (variable %in% names(CATEGORY_LEVELS)) {
      shares <- numeric(0)
      for (level in CATEGORY_LEVELS[[variable]]) {
        shares[level] <- mean(values == level)
      }
      arm_values[[arm_name]][[variable]] <- shares
    } else {
      arm_values[[arm_name]][[variable]] <- mean(values)
    }
  }
}

# 16. The vignettes ------------------------------------------------------------
# The vignettes of the attempts that stayed, without the expert who answered in
# both arms. Every expert keeps six rows, also one who broke off before the
# vignettes (the design is known either way); vig_rec is NA where the vignette
# was not answered.
vignettes <- vignettes_long %>%
  filter(resp_uid %in% experts$resp_uid, !arm_conflict) %>%
  left_join(experts %>% select(resp_uid, expert_group, is_complete),
            by = "resp_uid", relationship = "many-to-one") %>%
  arrange(resp_uid, vig_num)
check_unique(vignettes, c("resp_uid", "vig_num"))

# 17. Write --------------------------------------------------------------------
# The reference values: aggregates of the completed questionnaires of the three
# groups in both arms. The estimation scripts centre at them and take their
# changes from them, so that both arms share one reference expert (Max,
# 2026-11-09). The expert's covariates of the models (Max, 2026-11-14): the mean and
# quartiles of each over the reference experts who answered, the heat pump's shares
# within the groups that answered each question. Since 2026-11-28 also the
# continuous terms of section 13 and 14, and, by arm, the availability and the
# values that fill a blank (section 15).
covariate_variables <- c("age", "years_since_training", "hp_share_installed",
                         "hp_share_recommended", "log_employees", "tp_score",
                         "risk_score", unname(BARRIER_COUNTS), "bafa_log_heat_pumps")
reference_covariates <- list()
for (variable in covariate_variables) {
  values <- experts[[variable]][in_reference]
  n_answered <- sum(!is.na(values))
  if (n_answered < MIN_N) {
    stop("Only ", n_answered, " answers of ", variable, ": fewer than ", MIN_N,
         " behind its mean and quartiles")
  }
  quartiles <- quantile(values, c(0.25, 0.75), na.rm = TRUE, names = FALSE)
  reference_covariates[[variable]] <- list(
    n = n_answered, mean = mean(values, na.rm = TRUE),
    q25 = quartiles[1], q75 = quartiles[2]
  )
}
reference_values <- list(
  prices = reference_prices,
  expectations = reference_expectations,
  own_heating = reference_own_heating,
  own_heating_group = reference_own_heating_group,
  hp_course = mean(experts$hp_course[in_reference]),
  covariates = reference_covariates,
  hdd = reference_hdd,
  availability = availability,
  availability_share = AVAILABILITY_SHARE,
  arm_values = arm_values,
  n_experts = sum(in_reference),
  date = Sys.Date()
)

saveRDS(experts, file.path(CLEAN_DATA_DIR, "experts.rds"))
saveRDS(vignettes, file.path(CLEAN_DATA_DIR, "vignettes.rds"))
saveRDS(reference_values, file.path(CLEAN_DATA_DIR, "reference_values.rds"))
message("experts: ", nrow(experts), " rows x ", ncol(experts),
        " columns | vignettes: ", nrow(vignettes), " rows x ", ncol(vignettes),
        " columns")
