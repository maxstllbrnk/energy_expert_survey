################################################################################
# district_heating.R — the mixed logits of the recommendations, for the experts
#                      with the district-heating option (arm fw), with the gas
#                      and the oil heating apart (seven outcomes): the registered
#                      choice set
# Inputs : experts.rds, vignettes.rds, reference_values.rds (CLEAN_DATA_DIR); the
#          pooled test of pass 1 (OUTPUT_DIR/pooled_tests/)
# Outputs: OUTPUT_DIR/district_heating/: run_info.rds, summary_statistics/; per
#          model, a folder with results.rds, results.xlsx, model.rds and
#          scores.rds; comparison_pass_2/. model.rds and scores.rds hold data of
#          the experts, so they stay on the secure drive.
# Checks : one row per expert x vignette; known levels and recommendations; that
#          the pooled test was made on the models of the grouped script of the arm
################################################################################
# Since 2026-11-16 the main run of arm fw is district_heating_grouped.R, with the
# gas and the oil heating as one outcome; this script, which keeps them apart, the
# choice set that was registered, is kept (Max). In the run of December 2026 it
# belongs to pass 2 only (selection note, section 5; Max, 2026-11-28): R1 and the
# main model of the final specification, with year × demand if the pooled test
# of pass 1 adopts it (R/run_pooled_tests.R), so it stops without that test. Its
# headline numbers, the spread of the random constants and the share the
# characteristics explain, stand next to the grouped ones (selection note 4.6).
# Everything else of the run is in district_heating_grouped.R, whose sections 4 to
# 6 this script repeats with the oil heating's own price and expectation, so that
# a change there is carried over here (project profile). The models of the full
# run, (4) to (4pe)_8 and m4pe_s, stay in this folder and are not estimated again
# (Max, 2026-11-26); their code is at commit bd9f790 of the git history.

source(file.path("R", "setup.R"))

# 1. Settings ------------------------------------------------------------------
est_dir <- file.path(OUTPUT_DIR, "district_heating")
# What the sample is, in the notes of its tables and on its deck: change it with
# the filters below
sample_label <- paste("Experts who completed, with the district-heating option,",
                      "and a group")
reference <- "Wärmepumpe"
# Alphabetical: this order sets the order of the random constants, so their
# Halton primes and the elements of L. Written out, as sort() depends on the
# language of the computer.
alternatives <- c("Fernwärme", "Gasheizung", "Hybridheizung",
                  "Keine Empfehlung", "Ölheizung", "Pelletheizung", "Wärmepumpe")

# 2. Data and sample -----------------------------------------------------------
experts_all <- readRDS(file.path(CLEAN_DATA_DIR, "experts.rds"))
vignettes_all <- readRDS(file.path(CLEAN_DATA_DIR, "vignettes.rds"))
reference_values <- readRDS(file.path(CLEAN_DATA_DIR, "reference_values.rds"))

# The sample, one condition per line, as in district_heating_grouped.R: every
# completer of the arm with a group (selection note 2.3; Max, 2026-11-28), as a
# blank in a research term is set to the arm's mean in make_regressors()
# (section 4). Until the run of December 2026 it also required age and the year
# training was completed (Max, 2026-11-14). What the wider sample can now hit: the
# stops of fit_mixed_logit() see more experts, and the effects of age and of the
# years since training average over the experts who gave them (exclude_na of
# compute_ames()).
experts <- experts_all %>%
  filter(is_complete,
         arm == "fw",
         !is.na(expert_group))
# The answers of Q17 as text, so that a change can set any of them
for (fuel in c("gas", "hpelec", "dh", "oil", "pellet")) {
  experts[[paste0("pexp_", fuel)]] <- as.character(experts[[paste0("pexp_", fuel)]])
}

vignettes <- vignettes_all %>%
  filter(resp_uid %in% experts$resp_uid)

# What this run is, for the output script (R/run_output.R): the label of the
# sample, its arm and whether the gas and the oil heating are one outcome
# (2026-11-16). A folder without it is left out of the exhibits.
dir.create(est_dir, recursive = TRUE, showWarnings = FALSE)
saveRDS(list(sample_label = sample_label, arm = "fw", variant = "separate"),
        file.path(est_dir, "run_info.rds"))

# 3. Summary statistics of this sample -----------------------------------------
run_summary_statistics(experts, vignettes,
                       file.path(est_dir, "summary_statistics"), sample_label)

# 4. The regressors ------------------------------------------------------------
# The prices (Max, 2026-11-17): each technology's own price, in logs, with one
# coefficient for all technologies; no recommendation has 0, as the option without
# a price. With one coefficient the model compares the ratios already: the heat
# pump against the gas heating moves with b x log(electricity price / gas price),
# and a factor that scales all of an expert's prices (with or without VAT or the
# base fee, an old tariff) cancels between the technologies with a price. From
# 2026-11-15 to 2026-11-17 each row held its log price over the gas price,
# which priced no recommendation as if it used gas; before, its own price in cent
# per kWh. The heat pump's price per kWh of heat is the electricity price divided
# by its COP: in logs the COP is a constant, which the constants of the
# technologies take up (and those of floor_heating, if it differed by heat
# distribution), so the models need none. The hybrid heating has no price of its
# own: it runs on the heat pump and uses gas only as a backup, so the electricity
# price and its expected rise enter its row as they enter the heat pump's (Max,
# 2026-11-12).

# Where the answers are centred, the same in both estimation scripts, so that
# they share one reference expert. setNames(): the values, with these names. The
# expert's continuous covariates: 0 at their means; the 0/1 terms are not
# centred (section 4).
prices <- reference_values$prices
price_mean <- setNames(prices$mean, prices$fuel)
price_q25 <- setNames(prices$q25, prices$fuel)
price_q75 <- setNames(prices$q75, prices$fuel)
hdd_mean <- reference_values$hdd$mean
heating_group_share <- reference_values$own_heating_group
covariates <- reference_values$covariates
# The values that fill a blank in a research term or a term of the reference
# models in this arm: the arm's mean, or the arm's share of each level (step 06,
# section 15; selection note 2.3)
fill <- reference_values$arm_values$fw
has_bafa <- reference_values$has_bafa
# Q17 in four categories, the two falls together, against "ungefähr gleich", not
# centred (Max, 2026-11-14). The answers exactly as in the data (note "10%" against
# "10 %").
expectation_category <- c(
  "mehr als 10% niedriger" = "fall", "bis zu 10 % niedriger" = "fall",
  "ungefähr gleich" = "no change",
  "bis zu 10 % höher" = "small rise", "mehr als 10% höher" = "large rise"
)
# The attributes of the design, with one coefficient per technology each
attribute_terms <- c("age_60", "income_low", "heating_oil", "replacement_urgent",
                     "built_2000", "demand_70", "demand_200", "floor_heating")

#' From one row per state, with the source variables, to the regressors in one
#' row per state x alternative. A state is a decision here and a reference state
#' or a change in compute_ames(), so that every variable is coded once. The same
#' as in district_heating_grouped.R, with the gas and the oil heating apart.
make_regressors <- function(states) {
  # A level outside the design, an unknown group or an unknown answer would count
  # as the reference
  for (attribute in unique(DESIGN_LEVELS$attribute)) {
    known_levels <- DESIGN_LEVELS$level[DESIGN_LEVELS$attribute == attribute]
    unknown_levels <- setdiff(states[[attribute]], known_levels)
    if (length(unknown_levels) > 0) {
      stop(attribute, " has unknown levels: ",
           paste(unknown_levels, collapse = ", "))
    }
  }
  stopifnot(all(states$expert_group %in% EXPERT_GROUPS))
  stopifnot(all(states$own_heating_group %in% names(heating_group_share)))
  for (variable in c("service_area", "education_group", "main_criterion")) {
    values <- states[[variable]]
    unknown_levels <- setdiff(values[!is.na(values)], names(fill[[variable]]))
    if (length(unknown_levels) > 0) {
      stop(variable, " has unknown levels: ", paste(unknown_levels, collapse = ", "))
    }
  }
  for (fuel in c("gas", "hpelec", "dh", "oil", "pellet")) {
    answers <- as.character(states[[paste0("pexp_", fuel)]])
    unknown_answers <- setdiff(answers[!is.na(answers)], names(expectation_category))
    if (length(unknown_answers) > 0) {
      stop("pexp_", fuel, " has unknown answers: ",
           paste(unknown_answers, collapse = ", "))
    }
  }

  # (a) With one coefficient per technology: the attributes against their
  # reference levels, and a house built in 2000 at 70 kWh, the one combination of
  # year and demand the design has (Max, 2026-11-14); the group; the degree days
  # in 1,000, 0 at the mean and for an expert without nuts3, without a dummy (Max,
  # 2026-10-27); a heat pump at home (Max, 2026-11-01) and, proposed by Claude in
  # the plan and agreed by Max (2026-11-14), the other heating at home against
  # conventional heating; a course on heat pumps (hp_course as it is). The heating
  # at home and the course are 0 or 1, not centred, so that the constants are those
  # of an expert with conventional heating at home and no course, like the
  # reference expert of section 6 (Claude's proposal, agreed by Max, 2026-11-16).
  # Where a term is centred changes only the constants, not the other
  # coefficients, the probabilities or any effect.
  states <- states %>%
    mutate(
      age_60 = if_else(att_couple_age == "Mitte 60", 1, 0),
      income_low = if_else(att_income == "unter 40.000 € brutto im Jahr", 1, 0),
      heating_oil = if_else(att_current_heating == "Ölheizung", 1, 0),
      replacement_urgent = if_else(
        att_replacement_timing == "ist defekt und muss kurzfristig ersetzt werden",
        1, 0
      ),
      built_2000 = if_else(att_build_year == "2000", 1, 0),
      demand_70 = if_else(att_heat_demand == "70", 1, 0),
      demand_200 = if_else(att_heat_demand == "200", 1, 0),
      floor_heating = if_else(
        att_heat_distribution == "eine Fußbodenheizung", 1, 0
      ),
      built_2000_x_demand_70 = built_2000 * demand_70,
      is_adviser = if_else(expert_group == "Energy advisers", 1, 0),
      is_hvac = if_else(expert_group == "HVAC installers", 1, 0),
      is_sweep = if_else(expert_group == "Chimney sweeps", 1, 0),
      hdd_c = if_else(is.na(hdd), 0, (hdd - hdd_mean) / 1000),
      own_heat_pump = if_else(own_heating_group == "Heat pump", 1, 0),
      own_renewable = if_else(own_heating_group == "Other renewable", 1, 0),
      own_other_heating = if_else(own_heating_group == "Other or not stated", 1, 0)
    )

  # (b) The research terms of the main model (selection note 2.2; Max,
  # 2026-11-28), coded in step 06 (sections 10 and 13). A blank is set to the
  # arm's mean, a 0/1 term to the arm's share, each dummy of a category to the
  # arm's share of its level (fill), so that every completer with a group stays,
  # as the degree days are set to their mean (Claude's proposal, agreed by Max,
  # 2026-11-28). The continuous ones then 0 at the mean of both arms, as before:
  # the years since training and age in tens of years, employees in logs. The
  # dummies of a category against its first level: the service area up to 20 km,
  # education an apprenticeship or no degree. coalesce(): the first value that is
  # not NA, here the answer, else the fill.
  states <- states %>%
    mutate(
      years_since_training_c = (coalesce(years_since_training,
                                         fill$years_since_training) -
                                  covariates$years_since_training$mean) / 10,
      expert_age_c = (coalesce(age, fill$age) - covariates$age$mean) / 10,
      education_master = coalesce(
        if_else(education_group == "Master craftsman or technician", 1, 0),
        fill$education_group[["Master craftsman or technician"]]
      ),
      education_university = coalesce(
        if_else(education_group == "University degree", 1, 0),
        fill$education_group[["University degree"]]
      ),
      is_owner = coalesce(is_owner, fill$is_owner),
      log_employees_c = coalesce(log_employees, fill$log_employees) -
        covariates$log_employees$mean,
      area_50km = coalesce(if_else(service_area == "Up to 50 km", 1, 0),
                           fill$service_area[["Up to 50 km"]]),
      area_100km = coalesce(
        if_else(service_area == "Up to 100 km or nationwide", 1, 0),
        fill$service_area[["Up to 100 km or nationwide"]]
      ),
      private_main_customer = coalesce(private_main_customer,
                                       fill$private_main_customer),
      heard_carbon_price = coalesce(heard_carbon_price, fill$heard_carbon_price)
    )

  # (c) The terms of the reference models (selection note 4.5), filled and
  # centred the same way: the staircase scores of patience and risk tolerance;
  # the barriers ticked for each kind of heating; the customers' main criterion,
  # technical or future-proof against a cost; BAFA's heat pumps at the postcode,
  # in logs, if their data are there. No model of this script uses them; they are
  # here so that the regressors stay those of district_heating_grouped.R.
  states <- states %>%
    mutate(
      tp_score_c = coalesce(tp_score, fill$tp_score) - covariates$tp_score$mean,
      risk_score_c = coalesce(risk_score, fill$risk_score) -
        covariates$risk_score$mean,
      barriers_renewable_c = coalesce(barriers_renewable, fill$barriers_renewable) -
        covariates$barriers_renewable$mean,
      barriers_dh_c = coalesce(barriers_dh, fill$barriers_dh) -
        covariates$barriers_dh$mean,
      barriers_conventional_c = coalesce(barriers_conventional,
                                         fill$barriers_conventional) -
        covariates$barriers_conventional$mean,
      criterion_technical = coalesce(if_else(main_criterion == "Technical", 1, 0),
                                     fill$main_criterion[["Technical"]]),
      criterion_future_proof = coalesce(
        if_else(main_criterion == "Future-proof", 1, 0),
        fill$main_criterion[["Future-proof"]]
      )
    )
  states$bafa_log_heat_pumps_c <- NA_real_
  if (has_bafa) {
    states$bafa_log_heat_pumps_c <- coalesce(states$bafa_log_heat_pumps,
                                             fill$bafa_log_heat_pumps) -
      covariates$bafa_log_heat_pumps$mean
  }

  # (d) The slope model (selection note 4.4): every attribute of the design x the
  # profession, against the energy advisers
  for (term in attribute_terms) {
    states[[paste0(term, "_x_hvac")]] <- states[[term]] * states$is_hvac
    states[[paste0(term, "_x_sweep")]] <- states[[term]] * states$is_sweep
  }

  # (e) Each fuel's price, and its expected change in four categories against no
  # change, not centred (Max, 2026-11-14). A blank price counts as the fuel's mean,
  # also in (f), and a blank in Q17 as no change, each with a dummy,
  # which is the difference to an expert at the mean price, or to one who expects
  # no change. unname(): the categories without the answers as names.
  for (fuel in c("gas", "hpelec", "dh", "oil", "pellet")) {
    price <- states[[paste0("price_", fuel, "_kwh")]]
    category <- unname(
      expectation_category[as.character(states[[paste0("pexp_", fuel)]])]
    )
    states[[paste0("price_", fuel, "_na")]] <- if_else(is.na(price), 1, 0)
    states[[paste0("price_", fuel, "_filled")]] <-
      if_else(is.na(price), price_mean[[fuel]], price)
    states[[paste0("pexp_", fuel, "_na")]] <- if_else(is.na(category), 1, 0)
    states[[paste0("rise_", fuel)]] <-
      if_else(category %in% c("small rise", "large rise"), 1, 0)
    states[[paste0("large_rise_", fuel)]] <- if_else(category %in% "large rise", 1, 0)
    states[[paste0("fall_", fuel)]] <- if_else(category %in% "fall", 1, 0)
  }

  # (f) Each fuel's price in logs, 0 at its mean
  for (fuel in c("gas", "hpelec", "dh", "oil", "pellet")) {
    states[[paste0("log_price_", fuel)]] <-
      log(states[[paste0("price_", fuel, "_filled")]]) - log(price_mean[[fuel]])
  }

  # (g) One row per alternative. cross_join(): every state with every
  # alternative. With one coefficient for all technologies: what differs between
  # the alternatives, 0 in the rows of the others. Each technology's rows hold the
  # log price of its fuel and that fuel's dummies; no recommendation has no price
  # and 0. One blank dummy per fuel, also in the hybrid's rows: with separate
  # hybrid dummies, (4pe)'s Hessian was not positive definite in the arm fw (Max,
  # 2026-11-12).
  uses_electricity <- c("Wärmepumpe", "Hybridheizung")
  states %>%
    cross_join(tibble(
      alternative = factor(alternatives, levels = alternatives)
    )) %>%
    mutate(
      log_price = case_when(
        alternative == "Gasheizung" ~ log_price_gas,
        alternative == "Ölheizung" ~ log_price_oil,
        alternative == "Pelletheizung" ~ log_price_pellet,
        alternative %in% uses_electricity ~ log_price_hpelec,
        alternative == "Fernwärme" ~ log_price_dh,
        TRUE ~ 0
      ),
      gas_price_na = if_else(alternative == "Gasheizung", price_gas_na, 0),
      oil_price_na = if_else(alternative == "Ölheizung", price_oil_na, 0),
      pellet_price_na = if_else(alternative == "Pelletheizung", price_pellet_na, 0),
      hpelec_price_na = if_else(alternative %in% uses_electricity,
                                price_hpelec_na, 0),
      dh_price_na = if_else(alternative == "Fernwärme", price_dh_na, 0),
      expects_rise = case_when(
        alternative == "Gasheizung" ~ rise_gas,
        alternative == "Ölheizung" ~ rise_oil,
        alternative == "Pelletheizung" ~ rise_pellet,
        alternative %in% uses_electricity ~ rise_hpelec,
        alternative == "Fernwärme" ~ rise_dh,
        TRUE ~ 0
      ),
      expects_rise_large = case_when(
        alternative == "Gasheizung" ~ large_rise_gas,
        alternative == "Ölheizung" ~ large_rise_oil,
        alternative == "Pelletheizung" ~ large_rise_pellet,
        alternative %in% uses_electricity ~ large_rise_hpelec,
        alternative == "Fernwärme" ~ large_rise_dh,
        TRUE ~ 0
      ),
      expects_fall = case_when(
        alternative == "Gasheizung" ~ fall_gas,
        alternative == "Ölheizung" ~ fall_oil,
        alternative == "Pelletheizung" ~ fall_pellet,
        alternative %in% uses_electricity ~ fall_hpelec,
        alternative == "Fernwärme" ~ fall_dh,
        TRUE ~ 0
      ),
      gas_rise_na = if_else(alternative == "Gasheizung", pexp_gas_na, 0),
      oil_rise_na = if_else(alternative == "Ölheizung", pexp_oil_na, 0),
      pellet_rise_na = if_else(alternative == "Pelletheizung", pexp_pellet_na, 0),
      hpelec_rise_na = if_else(alternative %in% uses_electricity,
                               pexp_hpelec_na, 0),
      dh_rise_na = if_else(alternative == "Fernwärme", pexp_dh_na, 0)
    )
}

# 5. The data in mlogit's format -----------------------------------------------
# A vignette without a recommendation carries no choice; its expert stays with
# the other vignettes. Rows sorted by expert, then vignette, and alternatives
# alphabetical: this order sets the Halton draws of each expert. starts_with():
# the columns whose names begin so.
decisions <- vignettes %>%
  filter(!is.na(vig_rec)) %>%
  select(resp_uid, vig_num, vig_rec, starts_with("att_")) %>%
  left_join(experts, by = "resp_uid", relationship = "many-to-one") %>%
  arrange(resp_uid, vig_num) %>%
  mutate(chid = row_number())
check_unique(decisions, c("resp_uid", "vig_num"))
stopifnot(all(decisions$vig_rec %in% alternatives))

choice_long <- make_regressors(decisions) %>%
  mutate(chosen = as.character(vig_rec) == as.character(alternative)) %>%
  arrange(chid, alternative)
# dfidx(): the data indexed by decision (chid, nested in the expert, which
# panel = TRUE uses) and alternative
choice_data <- dfidx(choice_long,
                     idx = list(c("chid", "resp_uid"), "alternative"),
                     choice = "chosen", shape = "long")

# 6. The effects: the reference state and the changes --------------------------
# In the source variables of make_regressors(), as in district_heating_grouped.R,
# with the oil heating's price and expectation. The reference vignette and an
# expert with the mean prices and degree days, who expects no price to change and
# heats with gas or oil at home, the reference categories (Max, 2026-10-30,
# 2026-11-01 and 2026-11-14), with the mean years since training and age and no
# course on heat pumps (Claude's proposal, 2026-11-14, open), and, for the terms
# of the run of December 2026, the means of the continuous ones and the first
# level of the others: not the owner, the service area up to 20 km, private
# households not the main customers, not heard of the carbon price, an
# apprenticeship, a cost the customers' main criterion (Claude's proposal,
# 2026-11-28, open). Each change switches on one answer.
at_neutral <- list(
  att_couple_age = "Mitte 40",
  att_income = "65.000 € brutto im Jahr",
  att_current_heating = "Gasheizung",
  att_replacement_timing = "muss in den nächsten Jahren ersetzt werden",
  att_build_year = "1970",
  att_heat_demand = "120",
  att_heat_distribution = "Heizkörper",
  price_gas_kwh = price_mean[["gas"]],
  price_hpelec_kwh = price_mean[["hpelec"]],
  price_dh_kwh = price_mean[["dh"]],
  price_oil_kwh = price_mean[["oil"]],
  price_pellet_kwh = price_mean[["pellet"]],
  pexp_gas = "ungefähr gleich",
  pexp_hpelec = "ungefähr gleich",
  pexp_dh = "ungefähr gleich",
  pexp_oil = "ungefähr gleich",
  pexp_pellet = "ungefähr gleich",
  hdd = hdd_mean,
  own_heating_group = "Conventional",
  years_since_training = covariates$years_since_training$mean,
  age = covariates$age$mean,
  hp_course = 0,
  is_owner = 0,
  log_employees = covariates$log_employees$mean,
  service_area = "Up to 20 km",
  private_main_customer = 0,
  heard_carbon_price = 0,
  education_group = "Apprenticeship or no degree",
  tp_score = covariates$tp_score$mean,
  risk_score = covariates$risk_score$mean,
  barriers_renewable = covariates$barriers_renewable$mean,
  barriers_dh = covariates$barriers_dh$mean,
  barriers_conventional = covariates$barriers_conventional$mean,
  main_criterion = "Cost",
  bafa_log_heat_pumps = NA_real_
)
if (has_bafa) {
  at_neutral$bafa_log_heat_pumps <- covariates$bafa_log_heat_pumps$mean
}

# Each change sets `to` and, if it does not start from `at`, `from`
attribute_changes <- list(
  age_60 = list(to = list(att_couple_age = "Mitte 60")),
  income_low = list(to = list(att_income = "unter 40.000 € brutto im Jahr")),
  heating_oil = list(to = list(att_current_heating = "Ölheizung")),
  replacement_urgent = list(to = list(
    att_replacement_timing = "ist defekt und muss kurzfristig ersetzt werden"
  )),
  built_2000 = list(to = list(att_build_year = "2000")),
  demand_70 = list(to = list(att_heat_demand = "70")),
  demand_200 = list(to = list(att_heat_demand = "200")),
  floor_heating = list(to = list(
    att_heat_distribution = "eine Fußbodenheizung"
  )),
  # Year and demand together, against the sum of built_2000 and demand_70: the
  # interaction of year and demand shows here (the plan's step 1, agreed by Max,
  # 2026-11-14). Every model has the change, as it moves terms they all have
  # (Claude's proposal, 2026-11-14, open).
  built_2000_demand_70 = list(
    from = list(att_build_year = "1970", att_heat_demand = "120"),
    to = list(att_build_year = "2000", att_heat_demand = "70")
  )
)
# Prices from the 25th to the 75th percentile (Max, 2026-10-29), so that the
# terms compare on one scale. A fuel's price moves every technology priced by it:
# electricity the heat pump and the hybrid, gas the gas heating (Max, 2026-11-17;
# from 2026-11-15 to 2026-11-17 the gas price moved every other technology).
price_changes <- list(
  price_gas = list(from = list(price_gas_kwh = price_q25[["gas"]]),
                   to = list(price_gas_kwh = price_q75[["gas"]])),
  price_hpelec = list(from = list(price_hpelec_kwh = price_q25[["hpelec"]]),
                      to = list(price_hpelec_kwh = price_q75[["hpelec"]])),
  price_dh = list(from = list(price_dh_kwh = price_q25[["dh"]]),
                  to = list(price_dh_kwh = price_q75[["dh"]])),
  price_oil = list(from = list(price_oil_kwh = price_q25[["oil"]]),
                   to = list(price_oil_kwh = price_q75[["oil"]])),
  price_pellet = list(from = list(price_pellet_kwh = price_q25[["pellet"]]),
                      to = list(price_pellet_kwh = price_q75[["pellet"]])),
  # Not reporting a price against reporting the mean, which moves only the dummy,
  # as a blank counts as the mean. Read as "price not known", not as an effect of
  # the price: it goes with how familiar an expert is with the technology (Claude's
  # proposal, agreed by Max, 2026-11-15). `from` is given, so that over observed
  # experts it is the same for every expert, whatever they answered
  # (docs/results_contract.md); at the reference expert it is `at` anyway.
  price_na_gas = list(from = list(price_gas_kwh = price_mean[["gas"]]),
                      to = list(price_gas_kwh = NA_real_)),
  price_na_hpelec = list(from = list(price_hpelec_kwh = price_mean[["hpelec"]]),
                         to = list(price_hpelec_kwh = NA_real_)),
  price_na_dh = list(from = list(price_dh_kwh = price_mean[["dh"]]),
                     to = list(price_dh_kwh = NA_real_)),
  price_na_oil = list(from = list(price_oil_kwh = price_mean[["oil"]]),
                      to = list(price_oil_kwh = NA_real_)),
  price_na_pellet = list(from = list(price_pellet_kwh = price_mean[["pellet"]]),
                         to = list(price_pellet_kwh = NA_real_))
)
# Each fuel's expected change in Q17, from "ungefähr gleich" to a rise of up to 10%
# (expects_rise_<fuel>), of more than 10%, to a fall or to a blank (the plan's step
# 2, agreed by Max, 2026-11-14), with `from` for the same reason as above. A fall
# moves none of the terms of a model with two levels of the expected change, so it
# has a list of its own (fall_changes); every model of this run has the four
# categories. setNames(): a list with the variable's name.
expectation_changes <- list()
fall_changes <- list()
for (fuel in c("gas", "hpelec", "dh", "oil", "pellet")) {
  variable <- paste0("pexp_", fuel)
  no_change <- setNames(list("ungefähr gleich"), variable)
  expectation_changes[[paste0("expects_rise_", fuel)]] <- list(
    from = no_change, to = setNames(list("bis zu 10 % höher"), variable)
  )
  expectation_changes[[paste0("expects_large_rise_", fuel)]] <- list(
    from = no_change, to = setNames(list("mehr als 10% höher"), variable)
  )
  expectation_changes[[paste0("rise_na_", fuel)]] <- list(
    from = no_change, to = setNames(list(NA_character_), variable)
  )
  fall_changes[[paste0("expects_fall_", fuel)]] <- list(
    from = no_change, to = setNames(list("bis zu 10 % niedriger"), variable)
  )
}
expert_changes <- list(
  heat_pump_at_home = list(from = list(own_heating_group = "Conventional"),
                           to = list(own_heating_group = "Heat pump")),
  hdd = list(from = list(hdd = reference_values$hdd$q25),
             to = list(hdd = reference_values$hdd$q75))
)
# The heating at home against conventional heating, and a course on heat pumps
# (Max, 2026-11-14)
heating_changes <- list(
  renewable_at_home = list(from = list(own_heating_group = "Conventional"),
                           to = list(own_heating_group = "Other renewable")),
  other_at_home = list(from = list(own_heating_group = "Conventional"),
                       to = list(own_heating_group = "Other or not stated"))
)
course_changes <- list(
  hp_course = list(from = list(hp_course = 0), to = list(hp_course = 1))
)
# The changes of the research terms, by candidate of the selection note (2.2), so
# that a candidate left out by the rule of 95% (section 7) takes its changes
# along: the continuous ones from their 25th to their 75th percentile, the 0/1
# terms from 0 to 1, a category from its first level to each other (proposed by
# Claude in the plan, agreed by Max, 2026-11-14; for the terms of 2026-11-28,
# Claude's proposal, open). The reference models are fitted in the grouped
# scripts only (selection note, section 5), so their changes are not here.
research_changes <- list(
  age = list(
    expert_age = list(from = list(age = covariates$age$q25),
                      to = list(age = covariates$age$q75))
  ),
  years_since_training = list(
    years_since_training = list(
      from = list(years_since_training = covariates$years_since_training$q25),
      to = list(years_since_training = covariates$years_since_training$q75)
    )
  ),
  education = list(
    education_master = list(
      from = list(education_group = "Apprenticeship or no degree"),
      to = list(education_group = "Master craftsman or technician")
    ),
    education_university = list(
      from = list(education_group = "Apprenticeship or no degree"),
      to = list(education_group = "University degree")
    )
  ),
  owner = list(
    owner = list(from = list(is_owner = 0), to = list(is_owner = 1))
  ),
  employees = list(
    log_employees = list(from = list(log_employees = covariates$log_employees$q25),
                         to = list(log_employees = covariates$log_employees$q75))
  ),
  service_area = list(
    area_50km = list(from = list(service_area = "Up to 20 km"),
                     to = list(service_area = "Up to 50 km")),
    area_100km = list(from = list(service_area = "Up to 20 km"),
                      to = list(service_area = "Up to 100 km or nationwide"))
  ),
  main_customers = list(
    private_main_customer = list(from = list(private_main_customer = 0),
                                 to = list(private_main_customer = 1))
  ),
  carbon_price_heard = list(
    heard_carbon_price = list(from = list(heard_carbon_price = 0),
                              to = list(heard_carbon_price = 1))
  )
)

# The households of the effects over the observed experts: of the four of
# district_heating_grouped.R only the reference vignette, as the three others
# carry only the changes of the expert's terms (Claude's proposal, agreed by Max,
# 2026-11-16), and R1, the one model of this script whose sets go beyond the main
# set, has none
at_reference <- at_neutral[grepl("^att_", names(at_neutral))]
households <- list(reference = at_reference)

# Over every answer, each attribute change starts at the reference level, so that
# each answer adds the change from that level to the one named, whatever level it
# showed: the usual AME over the sample. With `to` alone, the answers already at
# the named level would be left out. An answer that a change takes outside the
# design is left out too: for built_2000 the 1970 houses with oil heating or at
# 200 kWh, for heating_oil and demand_200 the houses built in 2000.
attribute_changes_answers <- list()
for (effect in names(attribute_changes)) {
  variable <- names(attribute_changes[[effect]]$to)
  attribute_changes_answers[[effect]] <- list(
    from = at_neutral[variable],
    to = attribute_changes[[effect]]$to
  )
}

# The populations: the experts of the estimation sample, each with their own
# source variables of make_regressors(), and the answers they gave. A new variable
# of the expert goes into expert_variables. all_of(): the columns with these names.
expert_variables <- c("expert_group", "hdd", "own_heating_group",
                      "years_since_training", "age", "hp_course",
                      "is_owner", "log_employees", "service_area",
                      "private_main_customer", "heard_carbon_price",
                      "education_group", "tp_score", "risk_score",
                      "barriers_renewable", "barriers_dh", "barriers_conventional",
                      "main_criterion", "bafa_log_heat_pumps",
                      "price_gas_kwh", "price_hpelec_kwh", "price_dh_kwh",
                      "price_oil_kwh", "price_pellet_kwh",
                      "pexp_gas", "pexp_hpelec", "pexp_dh", "pexp_oil", "pexp_pellet")
population_experts <- experts %>%
  filter(resp_uid %in% decisions$resp_uid) %>%
  select(resp_uid, all_of(expert_variables))
population_answers <- decisions %>%
  select(resp_uid, vig_num, all_of(expert_variables), starts_with("att_"))
# All experts pooled, and by group
profiles_observed <- list("All experts" = list())
for (group in EXPERT_GROUPS) {
  profiles_observed[[group]] <- list(expert_group = group)
}

# 7. The models ----------------------------------------------------------------
# (a) The terms, as in district_heating_grouped.R, with the oil heating's own
# blank dummies. The research terms enter if the cleaning found them available in
# each arm (step 06, section 15; selection note 2.2).
terms_prices <- c("log_price", "gas_price_na", "oil_price_na", "pellet_price_na",
                  "hpelec_price_na", "dh_price_na")
terms_expectations <- c("expects_rise", "expects_rise_large", "expects_fall",
                        "gas_rise_na", "oil_rise_na", "pellet_rise_na",
                        "hpelec_rise_na", "dh_rise_na")
terms_heating_at_home <- c("own_heat_pump", "own_renewable", "own_other_heating")
research_terms_of_candidate <- list(
  age = "expert_age_c",
  years_since_training = "years_since_training_c",
  education = c("education_master", "education_university"),
  owner = "is_owner",
  employees = "log_employees_c",
  service_area = c("area_50km", "area_100km"),
  main_customers = "private_main_customer",
  carbon_price_heard = "heard_carbon_price"
)
rule_candidates <- reference_values$availability %>%
  filter(rule)
stopifnot(setequal(names(research_terms_of_candidate), rule_candidates$candidate))
candidates_in <- rule_candidates %>%
  filter(passes) %>%
  distinct(candidate) %>%
  pull(candidate)
research_in <- intersect(names(research_terms_of_candidate), candidates_in)
research_out <- setdiff(names(research_terms_of_candidate), candidates_in)
message("Research terms of the main model: ", paste(research_in, collapse = ", "),
        "; left out by the rule of 95% in each arm: ",
        if_else(length(research_out) == 0, "none",
                paste(research_out, collapse = ", ")))
terms_research <- character(0)
for (candidate in research_in) {
  terms_research <- c(terms_research, research_terms_of_candidate[[candidate]])
}
year_x_demand <- "built_2000_x_demand_70"
specific_r1 <- c("1", attribute_terms)
generic_r2 <- c(terms_prices, terms_expectations)
specific_r2 <- c("1", "is_hvac", "is_sweep", attribute_terms, "hdd_c",
                 terms_heating_at_home, "hp_course", terms_research)

# (b) The verdict of the pooled test of pass 1 (R/run_pooled_tests.R), made on the
# models that district_heating_grouped.R holds now, decides the final
# specification
pooled_file <- file.path(OUTPUT_DIR, "pooled_tests",
                         "pooled_tests_comparison_pass_1.rds")
if (!file.exists(pooled_file)) {
  stop("This script needs the pooled test of pass 1: run pass 1 of both grouped ",
       "scripts, then R/run_pooled_tests.R")
}
pooled <- readRDS(pooled_file)
test_year_x_demand <- pooled$tests %>%
  filter(smaller == "r2", larger == "r2_yd")
stopifnot(nrow(test_year_x_demand) == 1)
fingerprints_fw <- pooled$fingerprints %>%
  filter(arm == "fw")
for (model_name in c("r2", "r2_yd")) {
  results_grouped <- readRDS(file.path(OUTPUT_DIR, "district_heating_grouped",
                                       model_name, "results.rds"))
  used <- fingerprints_fw$fingerprint[fingerprints_fw$model == model_name]
  if (!identical(used, results_grouped$fingerprint)) {
    stop("The pooled test was made on other estimates of ", model_name, " of ",
         "district_heating_grouped.R than its folder holds: run ",
         "R/run_pooled_tests.R again")
  }
}
adopt_year_x_demand <- test_year_x_demand$rejects
message("The pooled test of year × demand: ", test_year_x_demand$verdict)

# (c) R1 and the main model of the final specification, the main model starting
# from R1, which it nests
final_r1 <- "r1"
final_r2 <- "r2"
specific_final_r1 <- specific_r1
specific_final_r2 <- specific_r2
label_r1 <- "R1: the attributes and the random constants"
label_r2 <- "The main model: R1 and the characteristics of the expert"
if (adopt_year_x_demand) {
  final_r1 <- "r1_yd"
  final_r2 <- "r2_yd"
  specific_final_r1 <- c(specific_r1, year_x_demand)
  specific_final_r2 <- c(specific_r2, year_x_demand)
  label_r1 <- "R1 and a house built in 2000 at 70 kWh"
  label_r2 <- "The main model and a house built in 2000 at 70 kWh"
}
m_final_r1 <- fit_mixed_logit(final_r1,
                              mixed_logit_formula(character(0), specific_final_r1),
                              choice_data, reference, est_dir)
results_final_r1 <- post_estimation(m_final_r1, est_dir, label = label_r1)
m_final_r2 <- fit_mixed_logit(final_r2,
                              mixed_logit_formula(generic_r2, specific_final_r2),
                              choice_data, reference, est_dir,
                              start_from = m_final_r1)
results_final_r2 <- post_estimation(m_final_r2, est_dir, label = label_r2)

# 8. The effects ---------------------------------------------------------------
# R1 every set that applies, the main model the main set (selection note, section
# 5; Max, 2026-11-28): the sets as in district_heating_grouped.R. R1 has no term
# of the expert, so the households do not apply to it, and its three reference
# experts are the same expert.
changes_research <- list()
for (candidate in research_in) {
  changes_research <- c(changes_research, research_changes[[candidate]])
}
changes_r2 <- c(attribute_changes, price_changes, expectation_changes,
                fall_changes, expert_changes, heating_changes, course_changes,
                changes_research)
results_final_r1 <- compute_ames(
  results_final_r1, make_regressors, name = MAIN_AMES,
  at = households$reference, changes = attribute_changes,
  profiles = profiles_observed, population = population_experts
)
results_final_r1 <- compute_ames(
  results_final_r1, make_regressors, name = "answers", at = list(),
  changes = attribute_changes_answers,
  profiles = profiles_observed, population = population_answers,
  n_draws = N_DRAWS_PREDICTION_OTHER, keep_draws = FALSE
)
results_final_r1 <- compute_ames(
  results_final_r1, make_regressors, name = "neutral", at = at_neutral,
  changes = attribute_changes, profiles = EXPERT_GROUPS, keep_draws = FALSE
)
results_final_r2 <- compute_ames(
  results_final_r2, make_regressors, name = MAIN_AMES,
  at = households$reference, changes = changes_r2,
  profiles = profiles_observed, population = population_experts
)

# 9. How the models compare ----------------------------------------------------
# No test and no cross-validation here (selection note, section 5): the validity
# of both models, and the Wald tests of the research blocks in the main model, as
# in district_heating_grouped.R (README, "How models are compared"). An empty list
# checks a model's validity and tests nothing.
blocks_characteristics <- list(
  profession = c("is_hvac", "is_sweep"),
  heating_at_home = terms_heating_at_home,
  hp_course = "hp_course"
)
for (candidate in research_in) {
  blocks_characteristics[[candidate]] <- research_terms_of_candidate[[candidate]]
}
blocks_attributes <- list()
for (term in attribute_terms) {
  blocks_attributes[[term]] <- term
}
if (adopt_year_x_demand) {
  blocks_attributes$year_x_demand <- year_x_demand
}
blocks <- list()
blocks[[final_r1]] <- list()
blocks[[final_r2]] <- list(
  "R2: the characteristics" = blocks_characteristics,
  "R2: prices and expectations" = list(prices = terms_prices,
                                       expectations = terms_expectations),
  "The household's attributes" = blocks_attributes
)
comparison <- compare_models(
  est_dir,
  tests = tibble(question = character(0), smaller = character(0),
                 larger = character(0)),
  blocks = blocks,
  rule = "none",
  folder = "comparison_pass_2",
  n_workers = min(4, N_WORKERS)
)
