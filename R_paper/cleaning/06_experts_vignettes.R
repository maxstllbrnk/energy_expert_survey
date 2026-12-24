################################################################################
# 06_experts_vignettes.R — the cleaned data sets every analysis starts from
# Inputs : survey_main.rds, vignettes_long.rds (CLEAN_DATA_DIR; 05_main.R, or
#          R_paper/tests/simulate_data.R in a synthetic run); degree days
#          (HDD_FILE); BAFA's funded heating systems (BAFA_DIR and BAFA_FILES,
#          secure); the census of 2022 (CENSUS_FILE, secure); the BKG's districts
#          (KREIS_SHP)
# Outputs: CLEAN_DATA_DIR/experts.rds    one row per person, key resp_uid
#          CLEAN_DATA_DIR/vignettes.rds  one row per person x vignette, key
#                                        resp_uid x vig_num
#          REPORT_DIR/price_rule.rds     the rule of the prices, with the median
#                                        and the bounds of each fuel
#          Not saved yet: the counts of what each rule did (attempts,
#          attempts_report, bafa_dates, bafa_districts, bafa_persons, bafa_rows,
#          bafa_states, bafa_status, bafa_years, expert_arms, outlier_counts,
#          preference_report, share_questions, share_sums). They are printed to
#          the log, and the cleaning report of the paper, which is still to
#          come, will save them.
# Checks : unique keys; row counts around every join; known answers of Q17, Q20
#          and the questions of sections 13 and 14; degree days for every region
#          of an expert; BAFA's files, their columns and dates
################################################################################
# Copied from R/cleaning/06_experts_vignettes.R on 2026-12-03, with every rule as
# it was, and four changes (plan of the paper; Max, 2026-12-03):
#   - nothing here depends on the sample of the paper any more: the means and
#     quartiles the models are centred at, the values that fill a blank and the
#     rule of 95% are computed in R_paper/02_define_sample.R, over the sample;
#   - the term of the employees, log(1 + employees), is built from the answer as
#     given, without the cut of its tails (section 13);
#   - the answered vignettes of an expert are counted from the rows as they are
#     (section 16);
#   - one rule keeps the completers with a profession of both arms as its
#     reference, as before: a reported price counts as not usable if it lies far
#     from their median (section 5). It decides which answers are usable, so it
#     must not move with the sample.
# Every data decision of the project is made here, once, for every analysis:
#   1. one row per person (Max, 2026-11-09)
#   2. the expert group (project team, September 2026; NA if none can be
#      assigned, Max, 2026-11-09)
#   3. the arm of the vignette experiment
#   4. the last question answered
#   5. the energy prices per kWh (Max, 2026-10-19, 2026-10-20, 2026-11-09 and
#      2026-12-24)
#   6. the expected price rises (Max, 2026-10-27)
#   7. the heating at home, and its four groups (Max, 2026-11-01, 2026-11-09,
#      2026-11-14 and 2026-12-24)
#   8. the heating degree days (Max, 2026-10-27)
#   9. the time and risk preference scores
#  10. the outlier rule, a training completed before the age of 15, age and the
#      years since training (Max, 2026-10-28, 2026-11-09 and 2026-11-14)
#  11. the shares of the technologies, and the heat pump's share of the expert's
#      group (Max, 2026-10-29, 2026-11-09 and 2026-11-14)
#  12. courses on heat pumps (Max, 2026-11-14 and 2026-12-24)
#  13. the research terms of the main model: owner, employees, service area, main
#      customers, the carbon price, education (Max, 2026-11-28)
#  14. the terms of the reference models: barriers, criteria (2026-11-28), BAFA
#      (Max, 2026-11-29)
# What depends on the sample or on a model is not here: which experts are in the
# sample, the rule of 95% and the values that fill a blank
# (R_paper/02_define_sample.R); centring, the dummies for missing answers and how
# the prices enter (R_paper/functions/regressors.R).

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
# The bounds are wide on purpose, as the survey measures beliefs: a factor of 4
# (Max, 2026-12-24, after the paper's results; README, "Changes to the
# protocol"; a factor of 5 until then, Max, 2026-11-09). Band of (3): pellets
# cost about 400 euro per tonne, 40 cent per kg; it starts at 20, above
# plausible answers per kWh (median about 8 cent).
PRICE_FUELS <- c("gas", "hpelec", "dh", "oil", "pellet")
PRICE_EURO_BELOW <- 1
OIL_EURO_UP_TO <- 1.4
OIL_PER_LITRE <- c(40, 140)
PELLETS_PER_KG <- c(20, 70)
PRICE_VALID_FACTOR <- 4
# The factor until 2026-12-24, only to mark the answers that the narrower bounds
# newly hit (price_<fuel>_newly_unusable), which 02_define_sample.R counts by
# arm and profession for the check file: a bound decided after a look at the
# data prints how many answers it hits (project profile, rule of 2026-12-18)
PRICE_FORMER_FACTOR <- 5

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
# ... and its four groups (Max, 2026-11-14). "Sonstiges" is a group of its own,
# which the models count with the conventional heating, their reference (Max,
# 2026-12-06; OWN_HEATING_MODEL_GROUP in R_paper/functions/regressors.R). A
# blank and an expert who never saw Q20 have no group (NA), as a blank in any
# other answer (Max, 2026-12-24; README, "Changes to the protocol"); until then
# they were in one group with "Sonstiges", "Other or not stated".
OWN_HEATING_GROUPS <- c(
  "Wärmepumpe" = "Heat pump",
  "Pelletheizung" = "Other renewable", "Fernwärme" = "Other renewable",
  "Hybridheizung" = "Other renewable",
  "Gasheizung" = "Conventional", "Ölheizung" = "Conventional",
  "Sonstiges" = "Other"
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

# 1. One row per person --------------------------------------------------------
# survey_main has one row per started questionnaire. A person who starts twice
# has two rows with one token (always inside one mailing, which the code calls a
# wave). The furthest attempt stays: completed before not completed, then the
# highest page; between attempts equal on both, the one started first (Max,
# 2026-11-09), and between attempts equal on that too, the first by resp_uid (the
# sheet attempts counts the ties). So a person who broke off and came back counts
# as a completer, not also as a break-off. A questionnaire without a token is a
# person of its own. Every expert has their own token (Max, 2026-12-03): the
# twelve mailings are one survey.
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

# The experts over whom the median of the price rule is taken (section 5): the
# completed questionnaires of the three groups in both arms, as since November.
# The sample of the paper, a part of them, is defined in
# R_paper/02_define_sample.R, with everything that is computed over it.
in_reference <- experts$is_complete & !is.na(experts$expert_group)

# 3. The arm of the vignette experiment ----------------------------------------
# As in vignettes_long: observed from the answers or, for an expert who answered
# no vignette, routed from Q6a. An expert who answered in both arms (arm_conflict,
# one expert, who did not complete) has no arm, and their vignettes are left out
# in section 15, so that an expert and a vignette number identify a row.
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
# price_<fuel>_newly_unusable: TRUE for an answer that is not usable within
# PRICE_VALID_FACTOR of the median and was usable within PRICE_FORMER_FACTOR.
# price_rule: the median and the bounds of rule (4), for the cleaning report.
price_rule <- tibble()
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

  # (4) far from the median answer: not a price per kWh. The median is taken
  # over the completers with a profession (in_reference), and it needs MIN_N
  # answers, as the report shows it.
  n_behind_median <- sum(!is.na(price[in_reference]))
  if (n_behind_median < MIN_N) {
    stop("Only ", n_behind_median, " prices of ", fuel, ": fewer than ", MIN_N,
         " answers behind the median of the price rule")
  }
  price_median <- median(price[in_reference], na.rm = TRUE)
  lower <- price_median / PRICE_VALID_FACTOR
  upper <- price_median * PRICE_VALID_FACTOR
  is_unusable <- !is.na(price) & (price < lower | price > upper)
  is_newly_unusable <- is_unusable &
    price >= price_median / PRICE_FORMER_FACTOR &
    price <= price_median * PRICE_FORMER_FACTOR
  price[is_unusable] <- NA
  treatment[is_unusable] <- "not usable"

  experts[[paste0("price_", fuel, "_kwh")]] <- price
  experts[[paste0("price_", fuel, "_treatment")]] <- treatment
  experts[[paste0("price_", fuel, "_newly_unusable")]] <- is_newly_unusable
  price_rule <- bind_rows(price_rule, tibble(
    fuel = fuel, n = n_behind_median, median = price_median, lower = lower,
    upper = upper
  ))
}
print(price_rule)

# 6. Expected price rises (Q17) ------------------------------------------------
# pexp_<fuel>_rise: 1 if the expert expects the price to rise, 0 if not, NA if
# blank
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
}

# 7. The heating at home (Q20) -------------------------------------------------
# own_heating: the answer as text, "Keine Angabe" if left blank, NA for an expert
# who stopped before Q20 and never saw it (Max, 2026-11-09). heat_pump_at_home: 1
# if a heat pump heats the expert's home, else 0, NA where own_heating is;
# "Sonstiges" and no answer count as no heat pump. Completers saw Q20, so the
# sample of the paper holds no NA.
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
# own_heating_group: the four groups of OWN_HEATING_GROUPS (Max, 2026-11-14), NA
# for a blank ("Keine Angabe", which the groups do not name) and for an expert
# who never saw Q20 (Max, 2026-12-24). unname(): the groups without the answers
# as names.
experts <- experts %>%
  mutate(own_heating_group = unname(OWN_HEATING_GROUPS[own_heating]))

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
# firm_employees_valid: the employees after (a) alone, so with the answers that
# (c) cuts from the tails. The term of the models is built from it (section 13;
# Max, 2026-12-03).
experts$firm_employees_valid <- possible$firm_employees
# adv_households_valid: the households advised in the last year (Q10a) after (a),
# without the cut of the tails (Max, 2026-12-14), but an answer above
# HOUSEHOLDS_MAX (config.R) counts as not stated (Max, 2026-12-18, after a look
# at the largest answers, which lay far beyond the rest; a fixed bound rather
# than the cut of the tails, which goes by share and could remove chimney
# sweeps, who advise more households than the energy advisers; decided after
# the results of the run on 12,000 draws, README, "Changes to the protocol").
# The term of Model 2 is built from it (section 13), and 04 weights the map of
# the heat pump's share of the recommendations by it. The cut of the tails
# stays in adv_households_clean.
experts$adv_households_valid <- possible$adv_households
above_households_max <- coalesce(experts$adv_households_valid > HOUSEHOLDS_MAX, FALSE)
experts$adv_households_valid[above_households_max] <- NA
message("adv_households_valid: ", sum(above_households_max), " answers above ",
        HOUSEHOLDS_MAX, " households count as not stated")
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
# 2026-11-14), 0 if the expert answered either of the two and named neither. NA
# where both are blank, also for an expert who never saw Q24: a blank is a
# blank, as in every other answer, and the models set it to the group's share
# (Max, 2026-12-24; README, "Changes to the protocol"). Until then a blank
# counted as no course (Max, 2026-11-14).
# Each course of Q24 is answered "Ja" or "Nein". The step stops at another
# label: the "Nicht Gewählt" of a tick box would make every expert who saw Q24
# an expert without a course, and none a blank (r-reviewer, 2026-12-24).
for (variable in c("cpd_hp", "cpd_hp_electrician")) {
  answers <- as.character(experts[[variable]])
  unknown_answers <- setdiff(unique(answers[!is.na(answers)]), c("Ja", "Nein"))
  if (length(unknown_answers) > 0) {
    stop(variable, " has answers other than Ja and Nein: ",
         paste(unknown_answers, collapse = ", "))
  }
}
experts <- experts %>%
  mutate(hp_course = if_else(cpd_hp %in% "Ja" | cpd_hp_electrician %in% "Ja", 1, 0),
         hp_course = if_else(is.na(cpd_hp) & is.na(cpd_hp_electrician),
                             NA_real_, hp_course))

# 13. The research terms of the main model (selection note 2.2) ----------------
# The characteristics of the expert and the firm that the run of December 2026
# adds to the main model, each coded once here, by argument (Max, 2026-11-28; the
# settings in section 0). NA where the question was left blank or its answer
# counts as none: the models set such a blank to the arm's mean or share
# (R_paper/02_define_sample.R).
#   is_owner               Q0a: 1 if owner or managing director, 0 if not
#   log_employees          Q3: log(1 + employees), from the answer as given
#                          (firm_employees_valid): only an impossible answer,
#                          below 0, is a blank. No cut of the tails (Max,
#                          2026-12-03): until then the term was built from
#                          firm_employees_clean, so that the largest firms, in
#                          the top 0.5%, were blanks and entered the models as
#                          average firms; the log tames the tail. The cut stays
#                          in firm_employees_clean. Max looked at the largest
#                          answers on 2026-12-04 and found them plausible, so
#                          there is no limit.
#   log_revenue            Q4: the log of the middle of the revenue class, in
#                          euros (REVENUE_MIDPOINTS in config.R; the open class
#                          above 3 million euros counts as 4.5 million); NA for
#                          a blank. A term of Model 2 since 2026-12-24 (Max;
#                          README, "Changes to the protocol"); until then the
#                          revenue was in no model, as a second measure of size
#   service_area           Q6 in distance bands (SERVICE_AREA_BANDS)
#   private_main_customer  Q7: 1 if private households are ranked first, 0 if
#                          another group is; the soft launch's "weiß nicht" is
#                          NA since 02_read_stack.R
#   heard_carbon_price     Q18: 1 if the expert has heard of the carbon price on
#                          heating fuels, 0 if not
#   education_group        Q22 in two groups (EDUCATION_GROUPS)
#   log_households         Q10a: log(1 + households advised in the last year),
#                          from adv_households_valid (an answer above
#                          HOUSEHOLDS_MAX a blank, Max, 2026-12-18), of the
#                          energy advisers and chimney sweeps whom Q2 routed to
#                          Q10a; NA for the HVAC installers, also those who
#                          ticked energy advice and were asked, as their profession
#                          puts them with the installers; NA for the advisers
#                          whom Q2 did not route to it; NA for a blank (Max,
#                          2026-12-14)
#   households_not_asked   1 for an energy adviser whom Q2 did not route to Q10a
#                          (an office that ticked only engineering, or only
#                          "other"), 0 for an energy adviser who was routed to
#                          it; NA for the other professions, so that the effect
#                          of the dummy averages over the energy advisers (Max,
#                          2026-12-14; the models' term is 0 there,
#                          functions/regressors.R)
# Q2 routed Q10a to the firms that ticked energy advice or chimney sweeping (the
# logic file; docs/data_contract.md). An answer from anyone else would mean that
# the routing differs, and the dummy would be wrong, so it stops.
routed_to_q10a <- experts$firm_cat_energyadvice %in% "Ja" |
  experts$firm_cat_chimney %in% "Ja"
n_unrouted_answers <- sum(!routed_to_q10a & !is.na(experts$adv_households))
if (n_unrouted_answers > 0) {
  stop(n_unrouted_answers, " experts answered Q10a although Q2 did not route ",
       "them to it: the coding of households_not_asked assumes the routing")
}
# A level that the codings do not know would count as a blank, so it stops.
known_answers <- list(
  resp_is_owner = c("Ja", "Nein"),
  firm_revenue = names(REVENUE_MIDPOINTS),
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
    log_employees = log(1 + firm_employees_valid),
    log_revenue = log(unname(REVENUE_MIDPOINTS[as.character(firm_revenue)])),
    service_area = unname(SERVICE_AREA_BANDS[as.character(firm_radius_recoded)]),
    private_main_customer = case_when(cust_rank1 == "Privathaushalte" ~ 1,
                                      !is.na(cust_rank1) ~ 0,
                                      TRUE ~ NA_real_),
    heard_carbon_price = case_when(co2_heard == "Ja" ~ 1,
                                   co2_heard == "Nein" ~ 0,
                                   TRUE ~ NA_real_),
    education_group = unname(EDUCATION_GROUPS[as.character(dem_education_recoded)]),
    log_households = if_else(
      expert_group %in% c("Energy advisers", "Chimney sweeps") & routed_to_q10a,
      log(1 + adv_households_valid), NA_real_
    ),
    households_not_asked = case_when(
      expert_group %in% "Energy advisers" & !routed_to_q10a ~ 1,
      expert_group %in% "Energy advisers" ~ 0,
      TRUE ~ NA_real_
    )
  )
message("log_households: ", sum(!is.na(experts$log_households)), " answers, ",
        sum(!is.na(experts$log_households) & is.na(experts$adv_households_clean)),
        " of them in the tails that adv_households_clean cuts; ",
        sum(experts$households_not_asked, na.rm = TRUE),
        " energy advisers not asked Q10a")
# What leaving out the cut does: the answers on employees that the cut of the
# tails removes and that the term of the models now holds
message("log_employees: ", sum(!is.na(experts$log_employees)), " answers, ",
        sum(!is.na(experts$log_employees) & is.na(experts$firm_employees_clean)),
        " of them in the tails that firm_employees_clean cuts")

# 14. The terms of the reference models (selection note 4.5) -------------------
# The terms that the reference models of December 2026 added to the main model,
# one group each (Max, 2026-11-28). No model of the paper holds them: the
# barriers and the criteria are described by profession, and BAFA's heat pumps
# are for the maps. The time and risk preferences are tp_score and risk_score
# (section 9). The other codings are Claude's proposals of 2026-11-28, open:
#   barriers_<kind>      Q19a to c: the number of barriers ticked, every option
#                        but "I see no barriers", which alone counts 0; NA if the
#                        page was submitted without any tick, as the expert may
#                        have skipped it, or not reached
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
# scripts of the paper do not use the counts; they are for the maps.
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

# 15. The vignettes ------------------------------------------------------------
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

# 16. The answered vignettes of each expert ------------------------------------
# n_vignettes_answered comes from 03_recode.R, which counts the coded answers of
# a questionnaire. In a handful of rows LimeSurvey stored the text of "Keine
# Empfehlung" without its code; 04_vignettes.R reads such a row as "Keine
# Empfehlung", after the count, so the count was one too low for each such row
# (audit of the cleaning, 2026-12-03). Counted here again, from the rows as they
# are: every row of the attempt that stayed, in both arms for the one expert who
# answered in both, as before. reached_vignettes follows the count.
answered_vignettes <- vignettes_long %>%
  filter(resp_uid %in% experts$resp_uid) %>%
  group_by(resp_uid) %>%
  summarise(n_answered_rows = sum(!is.na(vig_rec))) %>%
  ungroup()
experts <- experts %>%
  left_join(answered_vignettes, by = "resp_uid", relationship = "one-to-one")
stopifnot(nrow(experts) == n_experts, !anyNA(experts$n_answered_rows))
n_fewer_rows <- sum(experts$n_answered_rows < experts$n_vignettes_answered)
if (n_fewer_rows > 0) {
  stop("For ", n_fewer_rows, " experts the rows of vignettes_long hold fewer ",
       "answers than the coded answers that 03_recode.R counted")
}
message("n_vignettes_answered: counted again for ",
        sum(experts$n_answered_rows > experts$n_vignettes_answered),
        " experts, whose count from the coded answers was too low")
experts <- experts %>%
  mutate(n_vignettes_answered = n_answered_rows,
         reached_vignettes = n_vignettes_answered > 0) %>%
  select(-n_answered_rows)

# 17. Write --------------------------------------------------------------------
saveRDS(experts, file.path(CLEAN_DATA_DIR, "experts.rds"))
saveRDS(vignettes, file.path(CLEAN_DATA_DIR, "vignettes.rds"))
# The rule of the prices (section 5), its settings with the median and the bounds
# of each fuel, for the table of the appendix on the cleaning of the prices
# (R_paper/04_validate_survey.R), so that the table's note cannot differ from
# the rule that was applied
saveRDS(list(rule = price_rule,
             settings = list(euro_below = PRICE_EURO_BELOW,
                             oil_euro_up_to = OIL_EURO_UP_TO,
                             oil_per_litre = OIL_PER_LITRE,
                             pellets_per_kg = PELLETS_PER_KG,
                             valid_factor = PRICE_VALID_FACTOR,
                             former_factor = PRICE_FORMER_FACTOR)),
        file.path(REPORT_DIR, "price_rule.rds"))
message("experts: ", nrow(experts), " rows x ", ncol(experts),
        " columns | vignettes: ", nrow(vignettes), " rows x ", ncol(vignettes),
        " columns")
