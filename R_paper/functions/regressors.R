################################################################################
# regressors.R — the options, the terms and the regressors of the paper's
#                models. Every variable of the house and of the expert is coded
#                here, once: for the estimation, for the effects and for the
#                analyses without a model.
# Inputs : none
# Outputs: none
# Checks : known levels of every source variable; degree days for every expert
################################################################################
# The estimation script builds its make_regressors() from the three functions of
# section 3, in this order:
#   code_attributes()        the house of a vignette
#   code_characteristics()   the expert
#   expand_options()         one row per option, with the prices in the rows of
#                            the options they belong to
# To add a variable: one line in code_attributes() or code_characteristics(), its
# source variable in characteristic_sources() if it is the expert's, and its term
# in section 2. A characteristic of the expert also gets its block
# (CHARACTERISTIC_BLOCKS), its kind (DISCRETE_CHARACTERISTICS or
# CONTINUOUS_CHARACTERISTICS) and its row of CHARACTERISTIC_CODINGS; section 2
# stops if one of them is missing.

# 1. The options ---------------------------------------------------------------
# The option whose utility is normalised to 0
REFERENCE_OPTION <- "Wärmepumpe"
# The options of the models (Max, 2026-11-14 and 2026-11-16): the gas and the oil
# heating as one, as oil is recommended too rarely for a coefficient of its own on
# every term. The pellet and the hybrid heating stay apart. Grouped here from
# vig_rec, which stays as it is in the cleaned data: the grouping is a choice of
# the model, not of the cleaning. Written out, so that an answer missing here
# stops 02_define_sample.R.
OPTION_OF_RECOMMENDATION <- c(
  "Fernwärme" = "Fernwärme",
  "Gasheizung" = "Gas- oder Ölheizung",
  "Ölheizung" = "Gas- oder Ölheizung",
  "Hybridheizung" = "Hybridheizung",
  "Keine Empfehlung" = "Keine Empfehlung",
  "Pelletheizung" = "Pelletheizung",
  "Wärmepumpe" = "Wärmepumpe"
)
# The options of each arm, alphabetical: this order sets the order of the random
# constants, so their Halton primes and the elements of L. Written out, as sort()
# depends on the language of the computer. District heating is an option of arm
# fw only.
ARM_OPTIONS <- list(
  fw = c("Fernwärme", "Gas- oder Ölheizung", "Hybridheizung", "Keine Empfehlung",
         "Pelletheizung", "Wärmepumpe"),
  nofw = c("Gas- oder Ölheizung", "Hybridheizung", "Keine Empfehlung",
           "Pelletheizung", "Wärmepumpe")
)
# The fuel that prices each option. The hybrid heating runs on the heat pump and
# uses gas only as a backup, so it is priced by electricity, as the heat pump
# (Max, 2026-11-12). The gas or oil heating is priced by gas alone, as oil makes
# up a small part of it (Max, 2026-11-14). No recommendation has no price.
FUEL_OF_OPTION <- c(
  "Gas- oder Ölheizung" = "gas",
  "Pelletheizung" = "pellet",
  "Wärmepumpe" = "hpelec",
  "Hybridheizung" = "hpelec",
  "Fernwärme" = "dh"
)
# The fuels whose prices enter the models of each arm. The oil price and Q17 for
# oil enter no model.
ARM_FUELS <- list(fw = c("gas", "pellet", "hpelec", "dh"),
                  nofw = c("gas", "pellet", "hpelec"))

# 2. The terms -----------------------------------------------------------------
# The attributes of the design, with one coefficient per option each, and a house
# built in 2000 at 70 kWh, the one combination of year and demand the design has
# (adopted by the pooled test of 30 November 2026; README, "How models are
# compared")
ATTRIBUTE_TERMS <- c("age_60", "income_low", "heating_oil", "replacement_urgent",
                     "built_2000", "demand_70", "demand_200", "floor_heating")
YEAR_X_DEMAND <- "built_2000_x_demand_70"

# The characteristics of the expert and the firm in the main model, each with the
# terms it adds, one coefficient per option each: every characteristic that was
# asked of every expert, not routed, and answered by at least 95% of the
# completers in each arm, fixed by availability and argument, not by tests (Max,
# 2026-11-28; README). Heating degree days are a control. The stated prices and
# the expected changes have one coefficient for all options (generic_terms()).
# The households advised in the last year (Q10a) were routed, and are in by
# argument since 14 December 2026 (Max; README, "Changes to the protocol"):
# log(1 + households) of the energy advisers and chimney sweeps who were asked,
# and a dummy for the energy advisers whom Q2 did not route to Q10a. The HVAC
# installers' term is the arm's value, so their profession's coefficients absorb
# it, and the coefficients of the households rest on the advisers and sweeps.
# A blank in any characteristic takes the group's mean or share, and no term
# marks it (Max, 2026-12-24; README, "Changes to the protocol"): an expert who
# left a question blank is at the group's mean of its terms, so that only
# stated answers count as explaining why experts differ. Until then a blank
# price and a blank expected change had a dummy per carrier, a blank course
# counted as none and a heating at home not stated as the base; the fit
# `main_dummies` of 06 keeps the dummies, as a robustness check.
CHARACTERISTIC_TERMS <- list(
  profession = c("is_hvac", "is_sweep"),
  hdd = "hdd_c",
  age = "expert_age_c",
  years_since_training = "years_since_training_c",
  education = "education_university",
  hp_course = "hp_course_taken",
  heating_at_home = c("own_heat_pump", "own_renewable"),
  owner = "owner_or_manager",
  employees = "log_employees_c",
  revenue = "log_revenue_c",
  households = "log_households_c",
  households_not_asked = "adviser_not_asked",
  service_area = c("area_50km", "area_100km"),
  main_customers = "other_main_customer"
)
# Having heard of the carbon price (Q18) passes the rule of 95% and was a term of
# December's main model, but is in no model of the paper (Max, 2026-12-04; README,
# "How models are compared"): well over 95% of the experts have heard of it, so
# its coefficients would rest on the few who have not. The level the expert
# states (Q18b) cannot take its place, as it was asked only of those who have
# heard of it.
# The five blocks of the characteristics, in the order of the paper (Max,
# 2026-12-03). The fit `facts` is the main model without the block of the prices:
# the stated prices and the expected changes.
# blank_prices, blank_expectations: the dummies for a blank of the robustness fit
# `main_dummies` only (generic_terms(blank_dummies = TRUE)).
CHARACTERISTIC_BLOCKS <- c(
  profession = "Profession",
  prices = "Prices",
  expectations = "Prices",
  blank_prices = "Prices",
  blank_expectations = "Prices",
  hdd = "Heating degree days",
  age = "Person",
  years_since_training = "Person",
  education = "Person",
  hp_course = "Person",
  heating_at_home = "Person",
  owner = "Firm",
  employees = "Firm",
  revenue = "Firm",
  households = "Firm",
  households_not_asked = "Firm",
  service_area = "Firm",
  main_customers = "Firm"
)
BLOCK_ORDER <- c("Profession", "Prices", "Heating degree days", "Person", "Firm")
# What the models do with each characteristic, in words, for the table of the
# appendix that 04_validate_survey.R writes (tab_model_terms; Max, 2026-12-22):
# one row per characteristic of CHARACTERISTIC_TERMS and per block of
# generic_terms(), in the order of the blocks. Part of the coding: a change in
# code_characteristics() or generic_terms() changes its row in the same commit
# (project profile, rule of 2026-12-07), and section 2 stops if a
# characteristic has no row, or if its row does not name each of its terms.
# `question`: NA where the term is not an answer. `terms`: one entry per term of
# CHARACTERISTIC_TERMS, separated by "; ". `base`: what a 0/1 term is compared
# with, with the answers it holds, "" for a continuous term; `blank`: what fills
# a blank, "" where there is none; "the group" is the DH-available or the no-DH
# group, as the table's header says.
CHARACTERISTIC_CODINGS <- tribble(
  ~characteristic,        ~question, ~label,                          ~terms,                                                         ~base,                                        ~blank,
  "profession",           "Q2",      "Profession",                    "HVAC installer; chimney sweep",                                "energy adviser",                             "not in the sample",
  "prices",               "Q15",     "Stated price per carrier", "log of the price per kWh, 0 at the sample mean",          "",                                           "the group's mean of the log price, also for a price more than 4 times above or below the median",
  "expectations",         "Q17",     "Expected price change per carrier", "a rise of any size; on top of it, a rise of more than 10%; a fall of any size", "about the same", "the group's share of each change",
  "hdd",                  NA,        "Heating degree days of the district", "in 1,000, 0 at the sample mean",                        "",                                           "none: every expert has a district",
  "age",                  "Q21",     "Age",                           "in tens of years, 0 at the sample mean",                       "",                                           "the group's mean",
  "years_since_training", "Q23",     "Years since training",          "in tens of years, 0 at the sample mean",                       "",                                           "the group's mean",
  "education",            "Q22",     "Education",                     "a university degree",                                          "no university degree: an apprenticeship, master craftsman, technician or none", "the group's share, also for an answer under ``other''",
  "hp_course",            "Q24",     "Course on heat pumps",          "a course on heat pumps, or as an electrician for them, in the last three years", "neither course", "the group's share, where neither of the two is answered",
  "heating_at_home",      "Q20",     "Heating at home",               "a heat pump; another renewable heating: pellets, district or hybrid heating", "gas, oil or another heating (``other'')", "the group's shares, where the heating is not stated",
  "owner",                "Q0a",     "Owner or managing director",    "owner or managing director",                                   "neither",                                    "the group's share",
  "employees",            "Q3",      "Employees",                     "log(1 + employees), 0 at the sample mean",                     "",                                           "the group's mean",
  "revenue",              "Q4",      "Revenue of the last fiscal year", "log of the middle of the revenue class, in euros (above €3 million: €4.5 million), 0 at the sample mean", "",          "the group's mean",
  "households",           "Q10a",    "Households advised in the last year", "log(1 + households) of the advisers and sweeps, 0 at the mean of those who answered", "", "the group's mean of those who answered, also above 5,000, for every HVAC installer and the advisers not asked",
  "households_not_asked", "Q2",      "Adviser not asked Q10a", "an energy adviser whose firm ticked neither energy advice nor chimney sweeping", "every other expert",           "",
  "service_area",         "Q6",      "Service area",                  "up to 50 km; up to 100 km or nationwide",                      "up to 20 km",                                "the group's shares, also for ``offers none'' or ``other''",
  "main_customers",       "Q7",      "Main customers",                "a category other than private households ranked first",       "private households",                         "the group's share"
)
# The characteristics that take a few values, each with the variable whose
# answered values 06_estimate_models.R counts the experts by, before any
# estimation, as code_characteristics() returns it: the answer, or for the
# heating at home the groups of the models, or for the advisers not asked Q10a
# the model's term, 0 for every other expert, so that its base cell is the
# model's base (its source column is a blank outside the energy advisers, for
# the effects of 09; r-reviewer, 2026-12-14); and the continuous ones, which
# have no such count
DISCRETE_CHARACTERISTICS <- c(
  profession = "expert_group",
  education = "education_group",
  hp_course = "hp_course",
  heating_at_home = "own_heating_model",
  owner = "is_owner",
  households_not_asked = "adviser_not_asked",
  service_area = "service_area",
  main_customers = "private_main_customer"
)
CONTINUOUS_CHARACTERISTICS <- c("hdd", "age", "years_since_training", "employees",
                                "revenue", "households")
# A characteristic without a block would drop out of the fit `facts`, one
# without a kind out of the count, and one without a row of
# CHARACTERISTIC_CODINGS out of the table of the appendix, all without a
# message. setdiff(): the elements of the first that are not in the second.
characteristics_without_block <- setdiff(names(CHARACTERISTIC_TERMS),
                                         names(CHARACTERISTIC_BLOCKS))
characteristics_without_kind <- setdiff(
  names(CHARACTERISTIC_TERMS),
  c(names(DISCRETE_CHARACTERISTICS), CONTINUOUS_CHARACTERISTICS)
)
characteristics_without_coding <- setdiff(
  c(names(CHARACTERISTIC_TERMS), "prices", "expectations"),
  CHARACTERISTIC_CODINGS$characteristic
)
if (length(characteristics_without_block) > 0 ||
    length(characteristics_without_kind) > 0 ||
    length(characteristics_without_coding) > 0) {
  stop("Characteristics of CHARACTERISTIC_TERMS without a block, a kind or a ",
       "row of CHARACTERISTIC_CODINGS (R_paper/functions/regressors.R, ",
       "section 2): ",
       paste(c(characteristics_without_block, characteristics_without_kind,
               characteristics_without_coding), collapse = ", "))
}
# A row of a characteristic that is no term, a characteristic with two rows, or
# a row that names more or fewer terms than the characteristic has, would
# describe a model that does not exist. strsplit(): the pieces of each string;
# lengths(): the number of elements of each piece of a list.
codings_without_term <- setdiff(
  CHARACTERISTIC_CODINGS$characteristic,
  c(names(CHARACTERISTIC_TERMS), "prices", "expectations")
)
codings_of_terms <- CHARACTERISTIC_CODINGS[
  CHARACTERISTIC_CODINGS$characteristic %in% names(CHARACTERISTIC_TERMS), ]
terms_named <- lengths(strsplit(codings_of_terms$terms, "; ", fixed = TRUE))
terms_in_model <- lengths(CHARACTERISTIC_TERMS[codings_of_terms$characteristic])
codings_wrong_count <- codings_of_terms$characteristic[terms_named != terms_in_model]
if (length(codings_without_term) > 0 ||
    anyDuplicated(CHARACTERISTIC_CODINGS$characteristic) > 0 ||
    length(codings_wrong_count) > 0) {
  stop("CHARACTERISTIC_CODINGS has a row of no term, two rows of one ",
       "characteristic, or a row whose terms, separated by \"; \", are not one ",
       "per term of CHARACTERISTIC_TERMS (R_paper/functions/regressors.R, ",
       "section 2): ",
       paste(c(codings_without_term,
               CHARACTERISTIC_CODINGS$characteristic[
                 duplicated(CHARACTERISTIC_CODINGS$characteristic)],
               codings_wrong_count),
             collapse = ", "))
}

# Q17 in four categories, the two falls together, against "ungefähr gleich" (Max,
# 2026-11-14). The answers exactly as in the data (note "10%" against "10 %").
EXPECTATION_CATEGORY <- c(
  "mehr als 10% niedriger" = "fall", "bis zu 10 % niedriger" = "fall",
  "ungefähr gleich" = "no change",
  "bis zu 10 % höher" = "small rise", "mehr als 10% höher" = "large rise"
)
# The groups of the heating at home (R_paper/cleaning/06_experts_vignettes.R),
# the reference first, the service areas and the two groups of education
OWN_HEATING_LEVELS <- c("Conventional", "Heat pump", "Other renewable", "Other")
# The heating at home as the models group it (Max, 2026-12-06; README, "Changes
# to the protocol"): "Other" joins the conventional heating in the reference
# group, as a coefficient of its own rested on a few experts in arm nofw. The
# cleaned data keep the four groups, which the description of the sample shows.
# A heating not stated is a blank and has no group (Max, 2026-12-24); until
# then it was in the reference group with "other".
OWN_HEATING_MODEL_GROUP <- c(
  "Conventional" = "Conventional or other",
  "Heat pump" = "Heat pump",
  "Other renewable" = "Other renewable",
  "Other" = "Conventional or other"
)
SERVICE_AREA_LEVELS <- c("Up to 20 km", "Up to 50 km", "Up to 100 km or nationwide")
EDUCATION_LEVELS <- c("Vocational training", "University degree")

#' The terms with one coefficient for all options, in one arm: the log price of
#' each option's fuel and the expected change of that fuel's price in three
#' dummies. A blank in either takes the group's mean or share and has no term
#' (Max, 2026-12-24).
#'
#' @param arm_name      "fw" or "nofw"
#' @param blank_dummies TRUE: also a dummy per fuel for a blank price and one
#'   for a blank expected change, the terms of the models until 2026-12-24, which
#'   the robustness fit `main_dummies` of 06 keeps
#' @return list: prices, expectations, and with blank_dummies blank_prices and
#'   blank_expectations
generic_terms <- function(arm_name, blank_dummies = FALSE) {
  fuels <- ARM_FUELS[[arm_name]]
  terms <- list(
    prices = "log_price",
    expectations = c("expects_rise", "expects_rise_large", "expects_fall")
  )
  if (blank_dummies) {
    terms$blank_prices <- paste0(fuels, "_price_na")
    terms$blank_expectations <- paste0(fuels, "_rise_na")
  }
  terms
}

#' The variables of the expert that code_characteristics() reads, in one arm: what
#' a population of experts has to carry for the effects
#'
#' @param arm_name "fw" or "nofw"
#' @return the names of the columns
characteristic_sources <- function(arm_name) {
  fuels <- ARM_FUELS[[arm_name]]
  c("expert_group", "hdd", "own_heating_group", "years_since_training", "age",
    "hp_course", "is_owner", "log_employees", "log_revenue", "log_households",
    "households_not_asked", "service_area", "private_main_customer",
    "education_group",
    paste0("price_", fuels, "_kwh"), paste0("pexp_", fuels))
}

# 3. The regressors ------------------------------------------------------------

#' The house of a vignette: each attribute against its reference level
#'
#' @param states one row per state, with the attributes att_* as in the data. A
#'   state is an answer in the estimation and a reference state or a change in
#'   compute_ames().
#' @return `states` with one 0/1 column per term of ATTRIBUTE_TERMS, and
#'   built_2000_x_demand_70
code_attributes <- function(states) {
  # A level outside the design would count as the reference level
  for (attribute in unique(DESIGN_LEVELS$attribute)) {
    known_levels <- DESIGN_LEVELS$level[DESIGN_LEVELS$attribute == attribute]
    unknown_levels <- setdiff(states[[attribute]], known_levels)
    if (length(unknown_levels) > 0) {
      stop(attribute, " has unknown levels: ",
           paste(unknown_levels, collapse = ", "))
    }
  }
  states %>%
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
      built_2000_x_demand_70 = built_2000 * demand_70
    )
}

#' The expert: every characteristic as the models use it
#'
#' Where a term is centred changes only the constants, not the other
#' coefficients, the probabilities or any effect.
#'   The profession          two dummies against the energy advisers
#'   Heating degree days     in 1,000, 0 at the mean of the sample (Max,
#'                           2026-10-27). Every expert of the sample has a
#'                           district, so none is blank.
#'   The heating at home     two dummies, a heat pump and another renewable
#'                           heating, against a conventional or another heating
#'                           (OWN_HEATING_MODEL_GROUP; Max, 2026-12-06); a
#'                           course on heat pumps; both 0 or 1, not centred, so
#'                           that the constants are those of an expert in the
#'                           reference group and without a course (Max,
#'                           2026-11-14 and 2026-11-16). A blank in either takes
#'                           the arm's share (Max, 2026-12-24)
#'   Age, years since        0 at the mean of the sample, in tens of years; the
#'   training, employees     employees as log(1 + employees), 0 at its mean
#'   Revenue                 Q4, asked in classes: the log of the middle of the
#'                           class (the cleaning's log_revenue), 0 at the mean
#'                           of the sample; a blank takes the arm's mean (Max,
#'                           2026-12-24)
#'   Households advised      log(1 + households advised in the last year, Q10a),
#'                           0 at the mean of the advisers and sweeps of the
#'                           sample who answered; the HVAC installers, the
#'                           advisers not asked and a blank take the arm's mean
#'                           of those who answered, the advisers not asked with
#'                           the dummy adviser_not_asked, 0 for the other
#'                           professions (Max, 2026-12-14)
#'   Degree, owner, service  0 or 1; the service area against "up to 20 km";
#'   area, main customers    the main customers 1 if another group than the
#'                           private households is ranked first, against the
#'                           private households (Max, 2026-12-06)
#'   A blank in any term     set to the mean of the arm's experts who answered, a
#'                           0/1 term to their share, each dummy of a category
#'                           to the share of its level, so that no
#'                           characteristic cuts the sample (Claude's proposal,
#'                           agreed by Max, 2026-11-28) and an expert who left a
#'                           question blank is at the arm's mean of its terms
#'                           and adds nothing to what they explain (Max,
#'                           2026-12-24)
#'   Each fuel's price       in logs, 0 at the log of the sample's mean price; a
#'                           blank, a price the cleaning cannot use among them,
#'                           takes the arm's mean of the log price (Max,
#'                           2026-12-24; until then the sample mean, with the
#'                           dummy price_<fuel>_na; Max, 2026-11-15 and
#'                           2026-11-17)
#'   Each fuel's expected    Q17 in three dummies against "about the same"; a
#'   change                  blank takes the arm's share of each dummy (Max,
#'                           2026-12-24; until then it counted as no change,
#'                           with the dummy pexp_<fuel>_na; Max, 2026-11-14)
#'   price_<fuel>_na,        1 for a blank, 0 else: no term of the models, but of
#'   pexp_<fuel>_na          the robustness fit `main_dummies` of 06, which adds
#'                           them to Model 2 (generic_terms(blank_dummies = TRUE))
#'
#' @param states one row per state, with the columns of
#'   characteristic_sources()
#' @param reference_values the list of 02_define_sample.R: where the continuous
#'   terms are centred (prices, hdd, covariates) and what fills a blank
#'   (arm_values)
#' @param arm_name "fw" or "nofw": whose fuels, and whose values fill a blank
#' @param band     NULL, or for the fit main_band of 06 (a robustness check;
#'   Max, 2026-12-06, decisions of 3 December, 17.6 (iv)) list(factor, median,
#'   log_price_fill): a stated price below median[[fuel]] / factor or above
#'   median[[fuel]] x factor counts as not stated; median, the cleaning's median
#'   of each fuel (price_rule.rds); log_price_fill, per fuel the mean of the log
#'   price of the arm's experts whose price lies inside the band, which fills
#'   every blank in place of the arm's value
#' @return `states` with one column per term of the expert, and per fuel the
#'   columns that expand_options() puts into the rows of the fuel's options. The
#'   columns of `states` stay as they are: each term is a column of its own
#'   (r-reviewer, agreed by Max, 2026-12-04), so that a count of blanks on the
#'   coded data still sees the blanks.
code_characteristics <- function(states, reference_values, arm_name, band = NULL) {
  fuels <- ARM_FUELS[[arm_name]]
  fill <- reference_values$arm_values[[arm_name]]
  covariates <- reference_values$covariates
  # setNames(): the values, with these names
  price_mean <- setNames(reference_values$prices$mean, reference_values$prices$fuel)
  hdd_mean <- reference_values$hdd$mean

  # 1. An unknown group, level or answer would count as the reference; a blank in
  # the degree days would count as nothing
  stopifnot(all(states$expert_group %in% EXPERT_GROUPS))
  known_levels <- list(service_area = SERVICE_AREA_LEVELS,
                       education_group = EDUCATION_LEVELS,
                       own_heating_group = OWN_HEATING_LEVELS,
                       hp_course = c(0, 1))
  for (variable in names(known_levels)) {
    values <- states[[variable]]
    unknown_levels <- setdiff(values[!is.na(values)], known_levels[[variable]])
    if (length(unknown_levels) > 0) {
      stop(variable, " has unknown levels: ", paste(unknown_levels, collapse = ", "))
    }
  }
  for (fuel in fuels) {
    answers <- as.character(states[[paste0("pexp_", fuel)]])
    unknown_answers <- setdiff(answers[!is.na(answers)], names(EXPECTATION_CATEGORY))
    if (length(unknown_answers) > 0) {
      stop("pexp_", fuel, " has unknown answers: ",
           paste(unknown_answers, collapse = ", "))
    }
  }
  if (anyNA(states$hdd)) {
    stop(sum(is.na(states$hdd)), " states without heating degree days: every ",
         "expert of the sample has a district")
  }

  # 2. The profession and the degree days
  states <- states %>%
    mutate(
      is_adviser = if_else(expert_group == "Energy advisers", 1, 0),
      is_hvac = if_else(expert_group == "HVAC installers", 1, 0),
      is_sweep = if_else(expert_group == "Chimney sweeps", 1, 0),
      hdd_c = (hdd - hdd_mean) / 1000
    )

  # 3. The characteristics with a blank that is filled. coalesce(): the first
  # value that is not NA, here the answer, else the arm's value. The heating at
  # home in the groups of the models (own_heating_model), NA where not stated.
  states <- states %>%
    mutate(
      own_heating_model = unname(OWN_HEATING_MODEL_GROUP[own_heating_group]),
      own_heat_pump = coalesce(if_else(own_heating_group == "Heat pump", 1, 0),
                               fill$own_heating_group[["Heat pump"]]),
      own_renewable = coalesce(
        if_else(own_heating_group == "Other renewable", 1, 0),
        fill$own_heating_group[["Other renewable"]]
      ),
      hp_course_taken = coalesce(hp_course, fill$hp_course),
      years_since_training_c = (coalesce(years_since_training,
                                         fill$years_since_training) -
                                  covariates$years_since_training$mean) / 10,
      expert_age_c = (coalesce(age, fill$age) - covariates$age$mean) / 10,
      education_university = coalesce(
        if_else(education_group == "University degree", 1, 0),
        fill$education_group[["University degree"]]
      ),
      owner_or_manager = coalesce(is_owner, fill$is_owner),
      log_employees_c = coalesce(log_employees, fill$log_employees) -
        covariates$log_employees$mean,
      log_revenue_c = coalesce(log_revenue, fill$log_revenue) -
        covariates$log_revenue$mean,
      log_households_c = coalesce(log_households, fill$log_households) -
        covariates$log_households$mean,
      adviser_not_asked = coalesce(households_not_asked, 0),
      area_50km = coalesce(if_else(service_area == "Up to 50 km", 1, 0),
                           fill$service_area[["Up to 50 km"]]),
      area_100km = coalesce(
        if_else(service_area == "Up to 100 km or nationwide", 1, 0),
        fill$service_area[["Up to 100 km or nationwide"]]
      ),
      other_main_customer = 1 - coalesce(private_main_customer,
                                         fill$private_main_customer)
    )

  # 4. Each fuel's price and its expected change. A blank price takes the arm's
  # mean of the log price, a blank expected change the arm's share of each of
  # its three dummies (reference_values$arm_values; Max, 2026-12-24). unname():
  # the categories without the answers as names.
  for (fuel in fuels) {
    price <- states[[paste0("price_", fuel, "_kwh")]]
    log_price_fill <- fill[[paste0("log_price_", fuel)]]
    # The band: a price outside it counts as not stated (if_else() keeps a blank
    # blank), and every blank takes the mean of the log prices inside the band
    if (!is.null(band)) {
      price <- if_else(price < band$median[[fuel]] / band$factor |
                         price > band$median[[fuel]] * band$factor, NA_real_, price)
      log_price_fill <- band$log_price_fill[[fuel]]
    }
    category <- unname(
      EXPECTATION_CATEGORY[as.character(states[[paste0("pexp_", fuel)]])]
    )
    share <- fill[[paste0("pexp_", fuel)]]
    states[[paste0("price_", fuel, "_na")]] <- if_else(is.na(price), 1, 0)
    states[[paste0("log_price_", fuel)]] <- coalesce(log(price), log_price_fill) -
      log(price_mean[[fuel]])
    states[[paste0("pexp_", fuel, "_na")]] <- if_else(is.na(category), 1, 0)
    states[[paste0("rise_", fuel)]] <- if_else(
      is.na(category), share[["rise"]],
      if_else(category %in% c("small rise", "large rise"), 1, 0)
    )
    states[[paste0("large_rise_", fuel)]] <- if_else(
      is.na(category), share[["large_rise"]],
      if_else(category %in% "large rise", 1, 0)
    )
    states[[paste0("fall_", fuel)]] <- if_else(
      is.na(category), share[["fall"]], if_else(category %in% "fall", 1, 0)
    )
  }
  states
}

#' The experts who answered every question behind a term of Model 2, in one arm:
#' the sample of the fits on the complete cases (house_complete and
#' main_complete of 06), a robustness check of how a blank is filled (Max,
#' 2026-12-24). The profession and the degree days are never blank in the
#' sample. The households advised count only for the experts who were asked
#' Q10a, the chimney sweeps and the energy advisers whom Q2 routed to it; a
#' price the cleaning cannot use and a number of households above
#' HOUSEHOLDS_MAX are blanks here as in the models.
#'
#' @param experts  one row per expert of the arm, with the columns of
#'   characteristic_sources()
#' @param arm_name "fw" or "nofw", for the fuels of the arm
#' @return a logical vector, one element per row of `experts`
is_complete_case <- function(experts, arm_name) {
  fuels <- ARM_FUELS[[arm_name]]
  asked_everyone <- c("own_heating_group", "years_since_training", "age",
                      "hp_course", "is_owner", "log_employees", "log_revenue",
                      "service_area", "private_main_customer", "education_group",
                      paste0("price_", fuels, "_kwh"), paste0("pexp_", fuels))
  is_complete <- rep(TRUE, nrow(experts))
  for (variable in asked_everyone) {
    is_complete <- is_complete & !is.na(experts[[variable]])
  }
  asked_households <- experts$expert_group == "Chimney sweeps" |
    experts$households_not_asked %in% 0
  is_complete & (!asked_households | !is.na(experts$log_households))
}

#' One row per state and option, and the terms that differ between the options
#'
#' The prices (Max, 2026-11-17): each option's own price, in logs, with one
#' coefficient for all options; no recommendation has 0, as the option without a
#' price. With one coefficient the model compares the ratios: the heat pump
#' against the gas or oil heating moves with b x log(electricity price / gas
#' price), and a factor that scales all of an expert's prices cancels between the
#' options with a price. The heat pump's price per kWh of heat is the electricity
#' price divided by its COP: in logs the COP is a constant, which the constants
#' of the options take up, so the models need none. The expected change and the
#' two dummies for a blank enter the same rows as the price.
#'
#' @param states one row per state, as code_characteristics() returns it
#' @param arm_name "fw" or "nofw"
#' @return one row per state x option, in the column `alternative` (a factor in
#'   the order of ARM_OPTIONS), with log_price, expects_rise, expects_rise_large,
#'   expects_fall and, per fuel, <fuel>_price_na and <fuel>_rise_na
expand_options <- function(states, arm_name) {
  options_of_arm <- ARM_OPTIONS[[arm_name]]
  # cross_join(): every state with every option
  rows <- states %>%
    cross_join(tibble(alternative = factor(options_of_arm, levels = options_of_arm)))
  rows$log_price <- 0
  rows$expects_rise <- 0
  rows$expects_rise_large <- 0
  rows$expects_fall <- 0
  for (fuel in ARM_FUELS[[arm_name]]) {
    options_of_fuel <- names(FUEL_OF_OPTION)[FUEL_OF_OPTION == fuel]
    uses_fuel <- rows$alternative %in% options_of_fuel
    rows$log_price[uses_fuel] <- rows[[paste0("log_price_", fuel)]][uses_fuel]
    rows$expects_rise[uses_fuel] <- rows[[paste0("rise_", fuel)]][uses_fuel]
    rows$expects_rise_large[uses_fuel] <-
      rows[[paste0("large_rise_", fuel)]][uses_fuel]
    rows$expects_fall[uses_fuel] <- rows[[paste0("fall_", fuel)]][uses_fuel]
    rows[[paste0(fuel, "_price_na")]] <-
      if_else(uses_fuel, rows[[paste0("price_", fuel, "_na")]], 0)
    rows[[paste0(fuel, "_rise_na")]] <-
      if_else(uses_fuel, rows[[paste0("pexp_", fuel, "_na")]], 0)
  }
  rows
}
