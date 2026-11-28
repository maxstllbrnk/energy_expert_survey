################################################################################
# district_heating_grouped.R — the mixed logits of the recommendations of the
#                      experts with the district-heating option (arm fw), with
#                      the gas and the oil heating as one outcome, priced by gas
#                      (six outcomes): the main run of arm fw
# Inputs : experts.rds, vignettes.rds, reference_values.rds (CLEAN_DATA_DIR); in
#          pass 2 the pooled test of pass 1 (OUTPUT_DIR/pooled_tests/)
# Outputs: OUTPUT_DIR/district_heating_grouped/: run_info.rds,
#          summary_statistics/; per model, a folder with results.rds,
#          results.xlsx, model.rds and scores.rds; comparison_pass_<k>/.
#          model.rds and scores.rds hold data of the experts, so they stay on
#          the secure drive.
# Checks : one row per expert x vignette; known levels; every recommendation
#          has its outcome; in pass 2, that the pooled test was made on the
#          models this folder holds
################################################################################
# The run of December 2026 (selection note, section 5; Max, 2026-11-28), in two
# passes, set in section 1:
#   pass 1  R1 (r1), R1 + year × demand (r1_yd), the main model (r2) and the
#           main model + year × demand (r2_yd), all cross-validated, and
#           compare_models() with the one test. Run it in both arms at once,
#           each R session with about half the cores (EES_N_WORKERS, config.R),
#           then R/run_pooled_tests.R: the test pooled over the arms decides
#           whether year × demand enters (README, "How models are compared").
#   pass 2  on the final main model, with year × demand if the test adopts it:
#           the slope model (r2_slopes), the reference models with BAFA's heat
#           pumps (r2_bafa, once their data are there), the time and risk
#           preferences (r2_preferences) and the barriers and criteria
#           (r2_views), and the final main model without the fastest and the
#           slowest 5% (r2_trimmed); and the sets of effects that r1_yd and
#           r2_yd still lack if the test adopts the term.
#           Then R/run_pooled_tests.R again, for the slope model's test.
# Pass 2 loads the models of pass 1, which fit_mixed_logit() does when nothing
# changed. The models of the full run of 17 to 23 November, (4) to (4pe)_8,
# m4pe_s and (6pe), stay in this folder and are not estimated again (Max,
# 2026-11-26); they stand on another sample, which required age and the year of
# training, and their code is at commit bd9f790 of the git history.
# Since 2026-11-16 this script is the main run of arm fw; district_heating.R,
# with the gas and the oil heating apart, is kept (Max) and fits R1 and the final
# main model in pass 2. Its models have other outcomes, so compare_models()
# cannot compare them with these: the two scripts compare only descriptively,
# through the effects on the outcomes they share.
# To add a variable: one line in make_regressors() and its column among the terms
# of section 7. make_regressors() then needs its source variable in every state:
# at_neutral needs its reference value, and a variable of the expert goes into
# expert_variables (section 6), which both populations of the effects carry. Its
# effect: a change in one of the lists of section 6, and that list among the
# changes of every model that has the term (section 8).

source(file.path("R", "setup.R"))

# 1. Settings ------------------------------------------------------------------
# The pass of the run, 1 or 2 (above), so that each can be started on its own
# (Max, 2026-11-28). Change it only while no run reads this script (project
# profile).
run_pass <- 1
est_dir <- file.path(OUTPUT_DIR, "district_heating_grouped")
# What the sample is, in the notes of its tables and on its deck: change it with
# the filters below. The same as in district_heating.R, as the sample is the same.
sample_label <- paste("Experts who completed, with the district-heating option,",
                      "and a group")
reference <- "Wärmepumpe"
# The outcomes of the models (Max, 2026-11-14): the gas and the oil heating as one,
# as oil is recommended too rarely for a coefficient of its own on every term (a
# term without variation among the oil recommendations stops fit_mixed_logit(), and
# oil's random constant was large and imprecise). The pellet and the hybrid heating
# stay apart: in (4pe) they react to the vignette's current oil heating in
# opposite directions, and they are priced differently. Grouped here from vig_rec,
# which stays as it is in vignettes.rds, as the grouping is a choice of the model,
# not of the cleaning. Written out, so that an answer missing here stops the
# script (section 5). The name of the grouped outcome: Claude's proposal, agreed by
# Max, 2026-11-16.
outcome_of_recommendation <- c(
  "Fernwärme" = "Fernwärme",
  "Gasheizung" = "Gas- oder Ölheizung",
  "Ölheizung" = "Gas- oder Ölheizung",
  "Hybridheizung" = "Hybridheizung",
  "Keine Empfehlung" = "Keine Empfehlung",
  "Pelletheizung" = "Pelletheizung",
  "Wärmepumpe" = "Wärmepumpe"
)
# Alphabetical: this order sets the order of the random constants, so their
# Halton primes and the elements of L. Written out, as sort() depends on the
# language of the computer. The grouped outcome takes the place of the gas
# heating, so the outcomes of district_heating.R keep their primes, except the
# pellet heating.
alternatives <- c("Fernwärme", "Gas- oder Ölheizung", "Hybridheizung",
                  "Keine Empfehlung", "Pelletheizung", "Wärmepumpe")
if (!run_pass %in% c(1, 2)) {
  stop("run_pass must be 1 or 2")
}

# 2. Data and sample -----------------------------------------------------------
experts_all <- readRDS(file.path(CLEAN_DATA_DIR, "experts.rds"))
vignettes_all <- readRDS(file.path(CLEAN_DATA_DIR, "vignettes.rds"))
reference_values <- readRDS(file.path(CLEAN_DATA_DIR, "reference_values.rds"))

# The sample, one condition per line; to change it, add or delete a line. Every
# completer of the arm with a group (selection note 2.3; Max, 2026-11-28): a blank
# in a research term is set to the arm's mean in make_regressors() (section 4), so
# that R1 and the main model share one sample and no term cuts it. Until the run
# of December 2026 the sample also required age and the year training was
# completed (Max, 2026-11-14), which left out 77 of 1,929 experts here in the full
# run. What the wider sample can now hit: the stops of fit_mixed_logit() see more
# experts, and the effects of age and of the years since training average over the
# experts who gave them (exclude_na of compute_ames()). The summary statistics of
# section 3 cover every expert of the sample. The size of the sample is in the
# results of every model.
experts <- experts_all %>%
  filter(is_complete,
         arm == "fw",
         !is.na(expert_group))
# The answers of Q17 as text, so that a change can set any of them. Without oil, as
# no outcome is priced by oil.
for (fuel in c("gas", "hpelec", "dh", "pellet")) {
  experts[[paste0("pexp_", fuel)]] <- as.character(experts[[paste0("pexp_", fuel)]])
}

vignettes <- vignettes_all %>%
  filter(resp_uid %in% experts$resp_uid)

# The sample of the registered robustness check (selection note 4.7; Max,
# 2026-11-28): without the experts in the fastest and the slowest 5% of the time
# on their vignettes (vig_time, the sum over those they answered), within this
# arm. An expert without the time of one of them cannot be ranked and stays. The
# limits are not printed, as they are values of single experts.
vignette_times <- vignettes %>%
  filter(!is.na(vig_rec)) %>%
  group_by(resp_uid) %>%
  summarise(vignette_seconds = sum(vig_time)) %>%
  ungroup()
time_limits <- quantile(vignette_times$vignette_seconds, c(0.05, 0.95),
                        na.rm = TRUE, names = FALSE)
too_fast_or_slow <- vignette_times %>%
  filter(!is.na(vignette_seconds),
         vignette_seconds < time_limits[1] | vignette_seconds > time_limits[2])
experts_trimmed <- experts %>%
  filter(!resp_uid %in% too_fast_or_slow$resp_uid)
message("Sample: ", nrow(experts), " experts; without the fastest and the slowest ",
        "5%: ", nrow(experts_trimmed), " (", nrow(too_fast_or_slow), " left out, ",
        sum(is.na(vignette_times$vignette_seconds)), " kept without a time)")

# What this run is, for the output script (R/run_output.R): the label of the
# sample, its arm and whether the gas and the oil heating are one outcome
# (2026-11-16). A folder without it is left out of the exhibits.
dir.create(est_dir, recursive = TRUE, showWarnings = FALSE)
saveRDS(list(sample_label = sample_label, arm = "fw", variant = "grouped"),
        file.path(est_dir, "run_info.rds"))

# 3. Summary statistics of this sample -----------------------------------------
run_summary_statistics(experts, vignettes,
                       file.path(est_dir, "summary_statistics"), sample_label)

# 4. The regressors ------------------------------------------------------------
# The prices (Max, 2026-11-17): each technology's own price, in logs, with one
# coefficient for all technologies; no recommendation has 0, as the option without
# a price. With one coefficient the model compares the ratios already: the heat
# pump against the gas or oil heating moves with b x log(electricity price / gas
# price), and a factor that scales all of an expert's prices (with or without VAT
# or the base fee, an old tariff) cancels between the technologies with a price.
# From 2026-11-15 to 2026-11-17 each row held its log price over the gas price,
# which priced no recommendation as if it used gas. The heat pump's price per kWh
# of heat is the electricity price divided by its COP: in logs the COP is a
# constant, which the constants of the technologies take up (and those of
# floor_heating, if it differed by heat distribution), so the models need none.
# The hybrid heating has no price of its own: it runs on the heat pump and uses
# gas only as a backup, so the electricity price and its expected rise enter its
# row as they enter the heat pump's (Max, 2026-11-12). The gas or oil heating is
# priced by gas alone, as oil makes up a small part of it (Max, 2026-11-14). Its
# expected change and its blank dummies are those of gas too, as the hybrid takes
# the heat pump's (Claude's proposal, agreed by Max, 2026-11-16). The oil price
# and Q17 for oil enter no model here.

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
#' or a change in compute_ames(), so that every variable is coded once.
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
  for (fuel in c("gas", "hpelec", "dh", "pellet")) {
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
  # in logs, if their data are there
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
  for (fuel in c("gas", "hpelec", "dh", "pellet")) {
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
  for (fuel in c("gas", "hpelec", "dh", "pellet")) {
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
  uses_gas <- c("Gas- oder Ölheizung")
  states %>%
    cross_join(tibble(
      alternative = factor(alternatives, levels = alternatives)
    )) %>%
    mutate(
      log_price = case_when(
        alternative %in% uses_gas ~ log_price_gas,
        alternative == "Pelletheizung" ~ log_price_pellet,
        alternative %in% uses_electricity ~ log_price_hpelec,
        alternative == "Fernwärme" ~ log_price_dh,
        TRUE ~ 0
      ),
      gas_price_na = if_else(alternative %in% uses_gas, price_gas_na, 0),
      pellet_price_na = if_else(alternative == "Pelletheizung", price_pellet_na, 0),
      hpelec_price_na = if_else(alternative %in% uses_electricity,
                                price_hpelec_na, 0),
      dh_price_na = if_else(alternative == "Fernwärme", price_dh_na, 0),
      expects_rise = case_when(
        alternative %in% uses_gas ~ rise_gas,
        alternative == "Pelletheizung" ~ rise_pellet,
        alternative %in% uses_electricity ~ rise_hpelec,
        alternative == "Fernwärme" ~ rise_dh,
        TRUE ~ 0
      ),
      expects_rise_large = case_when(
        alternative %in% uses_gas ~ large_rise_gas,
        alternative == "Pelletheizung" ~ large_rise_pellet,
        alternative %in% uses_electricity ~ large_rise_hpelec,
        alternative == "Fernwärme" ~ large_rise_dh,
        TRUE ~ 0
      ),
      expects_fall = case_when(
        alternative %in% uses_gas ~ fall_gas,
        alternative == "Pelletheizung" ~ fall_pellet,
        alternative %in% uses_electricity ~ fall_hpelec,
        alternative == "Fernwärme" ~ fall_dh,
        TRUE ~ 0
      ),
      gas_rise_na = if_else(alternative %in% uses_gas, pexp_gas_na, 0),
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
# the columns whose names begin so. `outcome`: the recommendation, grouped as in
# section 1; NA for an answer the grouping does not name, which the check stops.
decisions <- vignettes %>%
  filter(!is.na(vig_rec)) %>%
  select(resp_uid, vig_num, vig_rec, starts_with("att_")) %>%
  left_join(experts, by = "resp_uid", relationship = "many-to-one") %>%
  arrange(resp_uid, vig_num) %>%
  mutate(chid = row_number(),
         outcome = unname(outcome_of_recommendation[as.character(vig_rec)]))
check_unique(decisions, c("resp_uid", "vig_num"))
stopifnot(all(decisions$outcome %in% alternatives))

choice_long <- make_regressors(decisions) %>%
  mutate(chosen = outcome == as.character(alternative)) %>%
  arrange(chid, alternative)
# dfidx(): the data indexed by decision (chid, nested in the expert, which
# panel = TRUE uses) and alternative
choice_data <- dfidx(choice_long,
                     idx = list(c("chid", "resp_uid"), "alternative"),
                     choice = "chosen", shape = "long")
# The same rows without the fastest and the slowest 5% (section 2), for the
# registered robustness check. chid needs to be unique, not consecutive.
choice_data_trimmed <- dfidx(choice_long %>%
                               filter(resp_uid %in% experts_trimmed$resp_uid),
                             idx = list(c("chid", "resp_uid"), "alternative"),
                             choice = "chosen", shape = "long")

# 6. The effects: the reference state and the changes --------------------------
# In the source variables of make_regressors(). The reference vignette and an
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
  price_pellet_kwh = price_mean[["pellet"]],
  pexp_gas = "ungefähr gleich",
  pexp_hpelec = "ungefähr gleich",
  pexp_dh = "ungefähr gleich",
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
# electricity the heat pump and the hybrid, gas the gas or oil heating (Max,
# 2026-11-17; from 2026-11-15 to 2026-11-17 the gas price moved every other
# technology). No oil price.
price_changes <- list(
  price_gas = list(from = list(price_gas_kwh = price_q25[["gas"]]),
                   to = list(price_gas_kwh = price_q75[["gas"]])),
  price_hpelec = list(from = list(price_hpelec_kwh = price_q25[["hpelec"]]),
                      to = list(price_hpelec_kwh = price_q75[["hpelec"]])),
  price_dh = list(from = list(price_dh_kwh = price_q25[["dh"]]),
                  to = list(price_dh_kwh = price_q75[["dh"]])),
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
for (fuel in c("gas", "hpelec", "dh", "pellet")) {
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
# Claude's proposal, open)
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
# The changes of the terms of the reference models, in the same way (Claude's
# proposal, 2026-11-28, open)
reference_changes <- list(
  preferences = list(
    tp_score = list(from = list(tp_score = covariates$tp_score$q25),
                    to = list(tp_score = covariates$tp_score$q75)),
    risk_score = list(from = list(risk_score = covariates$risk_score$q25),
                      to = list(risk_score = covariates$risk_score$q75))
  ),
  views = list(
    barriers_renewable = list(
      from = list(barriers_renewable = covariates$barriers_renewable$q25),
      to = list(barriers_renewable = covariates$barriers_renewable$q75)
    ),
    barriers_dh = list(
      from = list(barriers_dh = covariates$barriers_dh$q25),
      to = list(barriers_dh = covariates$barriers_dh$q75)
    ),
    barriers_conventional = list(
      from = list(barriers_conventional = covariates$barriers_conventional$q25),
      to = list(barriers_conventional = covariates$barriers_conventional$q75)
    ),
    criterion_technical = list(from = list(main_criterion = "Cost"),
                               to = list(main_criterion = "Technical")),
    criterion_future_proof = list(from = list(main_criterion = "Cost"),
                                  to = list(main_criterion = "Future-proof"))
  )
)
if (has_bafa) {
  reference_changes$bafa <- list(
    bafa_heat_pumps = list(
      from = list(bafa_log_heat_pumps = covariates$bafa_log_heat_pumps$q25),
      to = list(bafa_log_heat_pumps = covariates$bafa_log_heat_pumps$q75)
    )
  )
}

# The households of the effects over the observed experts: the reference vignette
# and three others (Max, 2026-11-12). The three others carry only the changes of
# the expert's terms, not those of the attributes (Claude's proposal, agreed by
# Max, 2026-11-16): an effect at a household differs from the main set only
# through the probabilities it starts from. For the expert's terms, that is what
# the households show; for the attributes, the main set and the answers show it
# already. A change to the level a household already has, or one that leaves
# the design (no house built in 2000 is unrenovated or has oil heating), is left
# out and blank (Max, 2026-11-14); at the reference household there is none.
# Every change of section 6 sets the same variables in `from` and `to`, so none
# stops on that.
at_reference <- at_neutral[grepl("^att_", names(at_neutral))]
at_inefficient <- at_reference
at_inefficient$att_current_heating <- "Ölheizung"
at_inefficient$att_heat_demand <- "200"
at_efficient <- at_reference
at_efficient$att_build_year <- "2000"
at_efficient$att_heat_demand <- "70"
at_efficient$att_heat_distribution <- "eine Fußbodenheizung"
at_old_poor <- at_reference
at_old_poor$att_couple_age <- "Mitte 60"
at_old_poor$att_income <- "unter 40.000 € brutto im Jahr"
households <- list(reference = at_reference, inefficient = at_inefficient,
                   efficient = at_efficient, old_poor = at_old_poor)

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
# source variables of make_regressors(), and the answers they gave; and the
# experts of the sample without the fastest and the slowest 5%. A new variable
# of the expert goes into expert_variables. all_of(): the columns with these names.
expert_variables <- c("expert_group", "hdd", "own_heating_group",
                      "years_since_training", "age", "hp_course",
                      "is_owner", "log_employees", "service_area",
                      "private_main_customer", "heard_carbon_price",
                      "education_group", "tp_score", "risk_score",
                      "barriers_renewable", "barriers_dh", "barriers_conventional",
                      "main_criterion", "bafa_log_heat_pumps",
                      "price_gas_kwh", "price_hpelec_kwh", "price_dh_kwh",
                      "price_pellet_kwh",
                      "pexp_gas", "pexp_hpelec", "pexp_dh", "pexp_pellet")
population_experts <- experts %>%
  filter(resp_uid %in% decisions$resp_uid) %>%
  select(resp_uid, all_of(expert_variables))
population_answers <- decisions %>%
  select(resp_uid, vig_num, all_of(expert_variables), starts_with("att_"))
population_experts_trimmed <- population_experts %>%
  filter(resp_uid %in% experts_trimmed$resp_uid)
# All experts pooled, and by group
profiles_observed <- list("All experts" = list())
for (group in EXPERT_GROUPS) {
  profiles_observed[[group]] <- list(expert_group = group)
}

# 7. The models ----------------------------------------------------------------
# Each: the terms with one coefficient for all technologies (generic) and those
# with one per technology (specific), the estimation and the standard errors
# clustered by expert; the effects follow in section 8. If nothing changed, each
# step loads what it saved.

# (a) The terms. The research terms of the main model are every characteristic
# of the expert or the firm that was asked of every expert, not routed, and
# answered by at least 95% of the completers in each arm, fixed by availability
# and argument, not by tests (selection note 2.1 and 2.2; Max, 2026-11-28): the
# profession, the heating at home in four groups and a course on heat pumps,
# whose blanks have rules of their own, the prices and the expected changes
# (generic), and the candidates below, which enter if the cleaning found them
# available (step 06, section 15), so that no script chooses. Heating degree days
# are a control.
terms_prices <- c("log_price", "gas_price_na", "pellet_price_na",
                  "hpelec_price_na", "dh_price_na")
terms_expectations <- c("expects_rise", "expects_rise_large", "expects_fall",
                        "gas_rise_na", "pellet_rise_na", "hpelec_rise_na",
                        "dh_rise_na")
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
# R1, the registered model of how much the experts differ: the attributes and the
# random constants, no characteristic of the expert, not even the profession
# (selection note, section 1)
specific_r1 <- c("1", attribute_terms)
# The main model, the registered R2: R1 and the research terms, with heating
# degree days as a control
generic_r2 <- c(terms_prices, terms_expectations)
specific_r2 <- c("1", "is_hvac", "is_sweep", attribute_terms, "hdd_c",
                 terms_heating_at_home, "hp_course", terms_research)
formula_r1 <- mixed_logit_formula(character(0), specific_r1)
formula_r1_yd <- mixed_logit_formula(character(0), c(specific_r1, year_x_demand))
formula_r2 <- mixed_logit_formula(generic_r2, specific_r2)
formula_r2_yd <- mixed_logit_formula(generic_r2, c(specific_r2, year_x_demand))

# (b) The models of pass 1, in both passes: pass 2 loads them. R1 and the main
# model share the sample, the draws and the attributes, so that the share of R1's
# variance that the characteristics explain compares like with like (selection
# note, section 5). Each larger model starts from the one it nests, so that it
# cannot end below it. A dummy that is the same for every expert of the sample
# has no coefficient, which make_regressors() cannot know: fit_mixed_logit() then
# stops and names it, and the formula needs a decision before it runs.
m_r1 <- fit_mixed_logit("r1", formula_r1, choice_data, reference, est_dir)
results_r1 <- post_estimation(
  m_r1, est_dir, label = "R1: the attributes and the random constants"
)
m_r1_yd <- fit_mixed_logit("r1_yd", formula_r1_yd, choice_data, reference,
                           est_dir, start_from = m_r1)
results_r1_yd <- post_estimation(
  m_r1_yd, est_dir, label = "R1 and a house built in 2000 at 70 kWh"
)
m_r2 <- fit_mixed_logit("r2", formula_r2, choice_data, reference, est_dir,
                        start_from = m_r1)
results_r2 <- post_estimation(
  m_r2, est_dir,
  label = "The main model: R1 and the characteristics of the expert"
)
m_r2_yd <- fit_mixed_logit("r2_yd", formula_r2_yd, choice_data, reference,
                           est_dir, start_from = m_r2)
results_r2_yd <- post_estimation(
  m_r2_yd, est_dir,
  label = "The main model and a house built in 2000 at 70 kWh"
)

# (c) Pass 2: the verdict of the pooled test of pass 1 (R/run_pooled_tests.R),
# made on the models this folder holds now, decides the final main model
adopt_year_x_demand <- NA
if (run_pass == 2) {
  pooled_file <- file.path(OUTPUT_DIR, "pooled_tests",
                           "pooled_tests_comparison_pass_1.rds")
  if (!file.exists(pooled_file)) {
    stop("Pass 2 needs the pooled test of pass 1: run pass 1 of both grouped ",
         "scripts, then R/run_pooled_tests.R")
  }
  pooled <- readRDS(pooled_file)
  test_year_x_demand <- pooled$tests %>%
    filter(smaller == "r2", larger == "r2_yd")
  stopifnot(nrow(test_year_x_demand) == 1)
  fingerprints_fw <- pooled$fingerprints %>%
    filter(arm == "fw")
  results_of_pass_1 <- list(r2 = results_r2, r2_yd = results_r2_yd)
  for (model_name in names(results_of_pass_1)) {
    used <- fingerprints_fw$fingerprint[fingerprints_fw$model == model_name]
    if (!identical(used, results_of_pass_1[[model_name]]$fingerprint)) {
      stop("The pooled test was made on other estimates of ", model_name,
           " than this folder holds: run R/run_pooled_tests.R again")
    }
  }
  adopt_year_x_demand <- test_year_x_demand$rejects
  message("The pooled test of year × demand: ", test_year_x_demand$verdict,
          ". The final main model is ", if_else(adopt_year_x_demand, "r2_yd", "r2"))
  final_r2 <- "r2"
  m_final <- m_r2
  specific_final <- specific_r2
  if (adopt_year_x_demand) {
    final_r2 <- "r2_yd"
    m_final <- m_r2_yd
    specific_final <- c(specific_r2, year_x_demand)
  }

  # The slope model (selection note 4.4): do the professions react differently
  # to the same house? First, as it has the most parameters.
  terms_slopes <- c(paste0(attribute_terms, "_x_hvac"),
                    paste0(attribute_terms, "_x_sweep"))
  m_r2_slopes <- fit_mixed_logit(
    "r2_slopes", mixed_logit_formula(generic_r2, c(specific_final, terms_slopes)),
    choice_data, reference, est_dir, start_from = m_final
  )
  results_r2_slopes <- post_estimation(
    m_r2_slopes, est_dir, label = "The final main model and attribute × profession"
  )

  # The reference models (selection note 4.5): the final main model and one
  # group of terms it leaves out. The main model stays as it is, whatever they
  # show. Without BAFA's data (due on 29 or 30 November) r2_bafa is left out, so
  # that the others run: once the data are in BAFA_FILE (config.R), run
  # R/run_cleaning.R and this pass again, which loads the other models, as their
  # terms do not change.
  terms_bafa <- "bafa_log_heat_pumps_c"
  terms_preferences <- c("tp_score_c", "risk_score_c")
  terms_views <- c("barriers_renewable_c", "barriers_dh_c",
                   "barriers_conventional_c", "criterion_technical",
                   "criterion_future_proof")
  if (has_bafa) {
    m_r2_bafa <- fit_mixed_logit(
      "r2_bafa", mixed_logit_formula(generic_r2, c(specific_final, terms_bafa)),
      choice_data, reference, est_dir, start_from = m_final
    )
    results_r2_bafa <- post_estimation(
      m_r2_bafa, est_dir, label = "The final main model and BAFA's heat pumps"
    )
  } else {
    message("No BAFA data yet (BAFA_FILE in config.R): r2_bafa is left out of ",
            "this run")
  }
  m_r2_preferences <- fit_mixed_logit(
    "r2_preferences",
    mixed_logit_formula(generic_r2, c(specific_final, terms_preferences)),
    choice_data, reference, est_dir, start_from = m_final
  )
  results_r2_preferences <- post_estimation(
    m_r2_preferences, est_dir,
    label = "The final main model and the time and risk preferences"
  )
  m_r2_views <- fit_mixed_logit(
    "r2_views", mixed_logit_formula(generic_r2, c(specific_final, terms_views)),
    choice_data, reference, est_dir, start_from = m_final
  )
  results_r2_views <- post_estimation(
    m_r2_views, est_dir,
    label = "The final main model and the barriers and the customers' criteria"
  )

  # The registered robustness check (selection note 4.7): the final main model
  # without the fastest and the slowest 5%. Another sample, so it starts from the
  # final main model's estimates without the check that start_from makes.
  m_r2_trimmed <- fit_mixed_logit(
    "r2_trimmed", mixed_logit_formula(generic_r2, specific_final),
    choice_data_trimmed, reference, est_dir, start_values_from = m_final
  )
  results_r2_trimmed <- post_estimation(
    m_r2_trimmed, est_dir,
    label = "The final main model without the fastest and the slowest 5%"
  )
}

# 8. The effects of every model ------------------------------------------------
# The sets (selection note, section 5; Max, 2026-11-28), over the experts of the
# sample, by group and pooled:
#   observed_reference    the main set (MAIN_AMES in config.R): every expert at the
#                         reference vignette, with the draws of config.R, and its
#                         Krinsky-Robb draws saved
#   observed_<household>  the three other households, with the changes of the
#                         expert's terms only
#   answers               every answer the experts gave, the attribute changes only
#   neutral               one reference expert per group, to compare with earlier
#                         results
#   observed_states       the probabilities by federal state, for the maps of the
#                         main model only (Claude's proposal, agreed by Max,
#                         2026-11-16)
# R1, the main model and a model the test adopts get every set that applies; R1
# has no term of the expert, so the households do not apply to it, and its three
# reference experts are the same expert. The models of the test and those of pass
# 2 get the main set only; until 2026-11-28 every model got every set (Max,
# 2026-11-14). The households and the answers with N_DRAWS_PREDICTION_OTHER
# prediction draws; neutral keeps the draws of config.R, as it takes about a
# minute. Each model has the changes of its own terms. A set over the experts takes
# some hours in a full run. What a set means, and how to vary it:
# docs/results_contract.md.
sets_r1 <- c(MAIN_AMES, "answers", "neutral")
sets_r2 <- c(MAIN_AMES, "observed_inefficient", "observed_efficient",
             "observed_old_poor", "answers", "neutral")
household_of_set <- c(observed_inefficient = "inefficient",
                      observed_efficient = "efficient",
                      observed_old_poor = "old_poor")
changes_research <- list()
for (candidate in research_in) {
  changes_research <- c(changes_research, research_changes[[candidate]])
}
changes_r1 <- attribute_changes
changes_r2 <- c(attribute_changes, price_changes, expectation_changes,
                fall_changes, expert_changes, heating_changes, course_changes,
                changes_research)
if (run_pass == 1) {
  results_of_model <- list(r1 = results_r1, r1_yd = results_r1_yd,
                           r2 = results_r2, r2_yd = results_r2_yd)
  sets_of_model <- list(r1 = sets_r1, r1_yd = MAIN_AMES, r2 = sets_r2,
                        r2_yd = MAIN_AMES)
  changes_of_model <- list(r1 = changes_r1, r1_yd = changes_r1, r2 = changes_r2,
                           r2_yd = changes_r2)
  main_model <- "r2"
} else {
  results_of_model <- list(r2_slopes = results_r2_slopes,
                           r2_preferences = results_r2_preferences,
                           r2_views = results_r2_views,
                           r2_trimmed = results_r2_trimmed)
  sets_of_model <- list(r2_slopes = MAIN_AMES, r2_preferences = MAIN_AMES,
                        r2_views = MAIN_AMES, r2_trimmed = MAIN_AMES)
  changes_of_model <- list(
    r2_slopes = changes_r2,
    r2_preferences = c(changes_r2, reference_changes$preferences),
    r2_views = c(changes_r2, reference_changes$views),
    r2_trimmed = changes_r2
  )
  if (has_bafa) {
    results_of_model$r2_bafa <- results_r2_bafa
    sets_of_model$r2_bafa <- MAIN_AMES
    changes_of_model$r2_bafa <- c(changes_r2, reference_changes$bafa)
  }
  main_model <- NA_character_
  # The models the test adopts get the sets they still lack, and the main model
  # its probabilities by state
  if (adopt_year_x_demand) {
    results_of_model$r1_yd <- results_r1_yd
    results_of_model$r2_yd <- results_r2_yd
    sets_of_model$r1_yd <- sets_r1
    sets_of_model$r2_yd <- sets_r2
    changes_of_model$r1_yd <- changes_r1
    changes_of_model$r2_yd <- changes_r2
    main_model <- "r2_yd"
  }
}
for (model_name in names(results_of_model)) {
  results <- results_of_model[[model_name]]
  changes <- changes_of_model[[model_name]]
  changes_expert <- changes[!names(changes) %in% names(attribute_changes)]
  population <- population_experts
  if (model_name == "r2_trimmed") {
    population <- population_experts_trimmed
  }
  for (set_name in sets_of_model[[model_name]]) {
    if (set_name == MAIN_AMES) {
      results <- compute_ames(
        results, make_regressors, name = MAIN_AMES,
        at = households$reference, changes = changes,
        profiles = profiles_observed, population = population
      )
    } else if (set_name %in% names(household_of_set)) {
      results <- compute_ames(
        results, make_regressors, name = set_name,
        at = households[[household_of_set[[set_name]]]], changes = changes_expert,
        profiles = profiles_observed, population = population,
        n_draws = N_DRAWS_PREDICTION_OTHER, keep_draws = FALSE
      )
    } else if (set_name == "answers") {
      results <- compute_ames(
        results, make_regressors, name = "answers", at = list(),
        changes = attribute_changes_answers,
        profiles = profiles_observed, population = population_answers,
        n_draws = N_DRAWS_PREDICTION_OTHER, keep_draws = FALSE
      )
    } else if (set_name == "neutral") {
      results <- compute_ames(
        results, make_regressors, name = "neutral", at = at_neutral,
        changes = changes, profiles = EXPERT_GROUPS, keep_draws = FALSE
      )
    }
  }
  results_of_model[[model_name]] <- results
}

# The main model by federal state, for the maps of the output script: every
# expert of the sample at the reference household, one profile per state that
# has experts (a profile that selects nobody stops compute_ames()), the
# probabilities only (Claude's proposal, agreed by Max, 2026-11-16). An expert
# without a state is in no profile. r2 in pass 1, and r2_yd in pass 2 if the test
# adopts it; make_regressors() keeps the state as it is, as it is no source
# variable.
if (!is.na(main_model)) {
  population_states <- population_experts %>%
    left_join(experts %>% select(resp_uid, bundesland), by = "resp_uid",
              relationship = "one-to-one")
  profiles_states <- list()
  for (state in names(STATE_LABELS)) {
    if (state %in% population_states$bundesland) {
      profiles_states[[state]] <- list(bundesland = state)
    }
  }
  results_of_model[[main_model]] <- compute_ames(
    results_of_model[[main_model]], make_regressors, name = "observed_states",
    at = households$reference, changes = list(), profiles = profiles_states,
    population = population_states, n_draws = N_DRAWS_PREDICTION_OTHER,
    keep_draws = FALSE
  )
}

# 9. How the models compare ----------------------------------------------------
# The protocol of 2026-11-28 (Max; README, "How models are compared"): nothing
# that one arm shows decides, so compare_models() reports (rule = "none"), and the
# test of each pass is pooled over the arms by R/run_pooled_tests.R. Pass 1: the
# one test, whether year × demand enters, and cross-validation of the four models,
# reported, not deciding; a quick run (config.R) leaves it out. The Wald tests of
# the research blocks in the main model with and without the term, as either can
# be the final one, with Holm within each research question (selection note
# 4.3): the characteristics for R2, each a block; the prices and the
# expectations; the household's attributes, each a block. Degree days, a
# control, have no test. Pass 2: the slope model against the final main model,
# a result, not a choice (4.4), and the Wald test of each block that a reference
# model adds (4.5). The AME step reads the main set for the three groups
# (2026-11-14). The sheets go to comparison_pass_<k>/, so that the comparison of
# the full run in model_comparison/ stays as it was read.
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
blocks_r2 <- list(
  "R2: the characteristics" = blocks_characteristics,
  "R2: prices and expectations" = list(prices = terms_prices,
                                       expectations = terms_expectations),
  "The household's attributes" = blocks_attributes
)
blocks_r2_yd <- blocks_r2
blocks_r2_yd[["The household's attributes"]]$year_x_demand <- year_x_demand
if (run_pass == 1) {
  cv_models <- c("r1", "r1_yd", "r2", "r2_yd")
  if (QUICK_RUN) {
    cv_models <- NULL
  }
  comparison <- compare_models(
    est_dir,
    tests = tribble(
      ~question,                                                     ~smaller, ~larger,
      "Does year × demand enter? (the one test, pooled over the arms)", "r2", "r2_yd"
    ),
    blocks = list(r2 = blocks_r2, r2_yd = blocks_r2_yd),
    ame_name = MAIN_AMES,
    ame_profiles = EXPERT_GROUPS,
    cv_models = cv_models,
    rule = "none",
    folder = "comparison_pass_1",
    n_workers = min(4, N_WORKERS)
  )
  message("Pass 1 of arm fw is done. Once pass 1 of ",
          "no_district_heating_grouped.R is done too, run R/run_pooled_tests.R")
} else {
  # r2_trimmed, on its own sample, with an empty list: its validity, no test
  blocks_pass_2 <- list(
    r2_preferences = list("Reference: time and risk preferences" = list(
      time_preference = "tp_score_c", risk_preference = "risk_score_c"
    )),
    r2_views = list("Reference: barriers and criteria" = list(
      barriers = c("barriers_renewable_c", "barriers_dh_c",
                   "barriers_conventional_c"),
      criteria = c("criterion_technical", "criterion_future_proof")
    )),
    r2_trimmed = list()
  )
  if (has_bafa) {
    blocks_pass_2$r2_bafa <- list("Reference: BAFA" = list(bafa = terms_bafa))
  }
  comparison <- compare_models(
    est_dir,
    tests = tribble(
      ~question,                                                         ~smaller, ~larger,
      "Do the professions react differently to the same house? (pooled)", final_r2, "r2_slopes"
    ),
    blocks = blocks_pass_2,
    ame_name = MAIN_AMES,
    ame_profiles = EXPERT_GROUPS,
    cv_models = NULL,
    rule = "none",
    folder = "comparison_pass_2",
    n_workers = min(4, N_WORKERS)
  )
  message("Pass 2 of arm fw is done. Once pass 2 of ",
          "no_district_heating_grouped.R is done too, run R/run_pooled_tests.R ",
          "for the pooled test of the slope model")
}
