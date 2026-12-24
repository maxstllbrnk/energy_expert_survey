################################################################################
# 02_define_sample.R — the sample of the paper, defined once, and everything
#                      that is computed over it
# Inputs : experts.rds, vignettes.rds, survey_main.rds (CLEAN_DATA_DIR;
#          01_clean_data.R)
# Outputs: CLEAN_DATA_DIR/sample.rds            one row per expert of the sample,
#                                               key resp_uid
#          CLEAN_DATA_DIR/answers.rds           one row per expert of the sample
#                                               x answered vignette, key
#                                               resp_uid x vig_num
#          CLEAN_DATA_DIR/reference_values.rds  where the models are centred,
#                                               what fills a blank, the rule of
#                                               95% (aggregates)
#          REPORT_DIR/sample_flow.rds           from the started questionnaires
#                                               to the sample, and counts by arm
#                                               and profession of what a bound
#                                               hits and of the complete cases
#                                               (aggregates)
# Checks : unique keys; row counts around every join; every answer has an option
#          of its arm; MIN_N answers behind every reference value; the rule of
#          95% gives the verdicts of the list
################################################################################
# The sample (Max, 2026-12-02 and 2026-12-03): the experts who completed the
# questionnaire, have a profession (HVAC installer, chimney sweep or energy
# adviser) and a district, the NUTS 3 region of their postcode, and who have an
# arm of the experiment and at least one answered vignette. Every script that
# describes or models the experts reads sample.rds and answers.rds, and nothing
# else. The exhibits on how experts got into the sample (response, break-offs)
# read experts.rds and say so.

source(file.path("R_paper", "setup.R"))

# 1. Settings ------------------------------------------------------------------
# The rule of availability (README, "How models are compared"; Max, 2026-11-28):
# a characteristic enters the main model if it was asked of every expert, not
# routed, and answered by at least this share of the completers in each arm. The
# rule is judged on all completers of each arm, not on the sample of the paper,
# as the public protocol says.
AVAILABILITY_SHARE <- 0.95
# Every candidate that was asked of every expert, with the column that is NA
# where it was left blank, and what the models do with a blank. `rule`: the share
# of 95% decides whether it enters the main model. The others are in or out by
# argument: the profession is in the sample; the stated prices, the expected
# changes, the heating at home and the course on heat pumps are in, and a blank
# in any of them is filled as a blank in every other term, with the group's
# mean or share, without a dummy (Max, 2026-12-24; README, "Changes to the
# protocol"; until then a blank price and a blank in Q17 had a dummy, the
# heating at home "not stated" was in the reference group of the models, and a
# blank course counted as no); the revenue (Q4) is in Model 2 by argument since
# 24 December 2026, as the log of the middle of its class (Max; README,
# "Changes to the protocol"; until then out, as a second measure of size), and
# its blank takes the group's mean; the time and risk
# preferences, the barriers, the criteria and BAFA are in no model of the paper.
# Their shares are reported all the same. Having heard of the carbon price passes
# the rule but is in no model of the paper (Max, 2026-12-04;
# functions/regressors.R), so nothing fills its blank. The households advised
# (Q10a) were routed, so the rule does not judge them: they are in Model 2 by
# argument since 14 December 2026 (Max; README, "Changes to the protocol"), and
# their shares are of the energy advisers and chimney sweeps whom Q2 routed to
# Q10a (section 7). Their blank (an answer above HOUSEHOLDS_MAX counts as one,
# Max, 2026-12-18), and the term of the HVAC installers and of the advisers not
# asked, take the mean of the arm's advisers and sweeps who answered; the
# advisers not asked have a dummy (functions/regressors.R).
CANDIDATES <- tribble(
  ~candidate,              ~question, ~variable,                ~blank,                ~rule,
  "profession",            "Q2",      "expert_group",           "not in the sample",   FALSE,
  "owner",                 "Q0a",     "is_owner",               "the group's share",   TRUE,
  "employees",             "Q3",      "log_employees",          "the group's mean",    TRUE,
  "households",            "Q10a",    "log_households",         "the group's mean of those who answered", FALSE,
  "revenue",               "Q4",      "log_revenue",            "the group's mean",    FALSE,
  "service_area",          "Q6",      "service_area",           "the group's shares",  TRUE,
  "main_customers",        "Q7",      "private_main_customer",  "the group's share",   TRUE,
  "price_gas",             "Q15",     "price_gas_kwh",          "the group's mean of the log price", FALSE,
  "price_hpelec",          "Q15",     "price_hpelec_kwh",       "the group's mean of the log price", FALSE,
  "price_dh",              "Q15",     "price_dh_kwh",           "the group's mean of the log price", FALSE,
  "price_oil",             "Q15",     "price_oil_kwh",          "not a term",          FALSE,
  "price_pellet",          "Q15",     "price_pellet_kwh",       "the group's mean of the log price", FALSE,
  "expectation_gas",       "Q17",     "pexp_gas",               "the group's share of each change", FALSE,
  "expectation_hpelec",    "Q17",     "pexp_hpelec",            "the group's share of each change", FALSE,
  "expectation_dh",        "Q17",     "pexp_dh",                "the group's share of each change", FALSE,
  "expectation_oil",       "Q17",     "pexp_oil",               "not a term",          FALSE,
  "expectation_pellet",    "Q17",     "pexp_pellet",            "the group's share of each change", FALSE,
  "carbon_price_heard",    "Q18",     "heard_carbon_price",     "in no model",         TRUE,
  "time_preference",       "Time",    "tp_score",               "not a term",          FALSE,
  "risk_preference",       "Risk",    "risk_score",             "not a term",          FALSE,
  "barriers",              "Q19a",    "barriers_renewable",     "not a term",          FALSE,
  "barriers",              "Q19b",    "barriers_dh",            "not a term",          FALSE,
  "barriers",              "Q19c",    "barriers_conventional",  "not a term",          FALSE,
  "criteria",              "Q28",     "main_criterion",         "not a term",          FALSE,
  "heating_at_home",       "Q20",     "own_heating_group",      "the group's shares",  FALSE,
  "age",                   "Q21",     "age",                    "the group's mean",    TRUE,
  "education",             "Q22",     "education_group",        "the group's share",   TRUE,
  "years_since_training",  "Q23",     "years_since_training",   "the group's mean",    TRUE,
  "hp_course",             "Q24",     "hp_course",              "the group's share",   FALSE,
  "bafa",                  "BAFA",    "bafa_log_heat_pumps",    "not a term",          FALSE
)
# The list of 28 to 30 November 2026: every candidate of the rule passed it, on
# the cleaned data of then. The list is written here, and section 7 stops if the
# rule gives another verdict now, so that no run changes the model by itself.
CANDIDATES_THAT_PASS <- c("owner", "employees", "service_area", "main_customers",
                          "carbon_price_heard", "age", "education",
                          "years_since_training")
# The levels of the categorical terms, whose blank takes the arm's share of each
CATEGORY_LEVELS <- list(service_area = SERVICE_AREA_LEVELS,
                        education_group = EDUCATION_LEVELS,
                        own_heating_group = OWN_HEATING_LEVELS)
# The continuous characteristics of the models, centred at their means, with the
# quartiles that define a change from the 25th to the 75th percentile
CENTRED_VARIABLES <- c("age", "years_since_training", "log_employees",
                       "log_revenue", "log_households")

# 2. Data ----------------------------------------------------------------------
experts <- readRDS(file.path(CLEAN_DATA_DIR, "experts.rds"))
vignettes <- readRDS(file.path(CLEAN_DATA_DIR, "vignettes.rds"))
n_started <- nrow(readRDS(file.path(CLEAN_DATA_DIR, "survey_main.rds")))
check_unique(experts, "resp_uid")
check_unique(vignettes, c("resp_uid", "vig_num"))
n_persons <- nrow(experts)

# 3. The sample ----------------------------------------------------------------
# The answered vignettes of each expert, from the rows that the models read.
# coalesce(): the first value that is not NA, here 0 for an expert without a row
# in vignettes.rds.
answered <- vignettes %>%
  group_by(resp_uid) %>%
  summarise(n_answered = sum(!is.na(vig_rec))) %>%
  ungroup()
experts <- experts %>%
  left_join(answered, by = "resp_uid", relationship = "one-to-one") %>%
  mutate(n_answered = coalesce(n_answered, 0L))
stopifnot(nrow(experts) == n_persons)

# One condition per line, each on top of the one before: the order of the sample
# flow. The arm and the answered vignette (Claude's proposal, agreed by Max,
# 2026-12-03): a completer without either would count as an expert of the sample
# without contributing an answer. The questionnaire required both, so nobody
# should be lost at the last two steps.
has_completed <- experts$is_complete
has_profession <- has_completed & !is.na(experts$expert_group)
has_district <- has_profession & !is.na(experts$nuts3)
has_arm <- has_district & !is.na(experts$arm)
has_answer <- has_arm & experts$n_answered > 0
experts$in_sample <- has_answer

# lag(): the value of the row before
sample_flow <- tibble(
  step = c("Questionnaires started", "Persons (one attempt per person)",
           "Completed", "With a profession", "With a district (NUTS 3)",
           "With an arm of the experiment",
           "With an answered vignette: the sample"),
  n = c(n_started, n_persons, sum(has_completed), sum(has_profession),
        sum(has_district), sum(has_arm), sum(has_answer))
) %>%
  mutate(lost = lag(n) - n)
print(sample_flow)

experts_sample <- experts %>%
  filter(in_sample) %>%
  select(-in_sample) %>%
  arrange(resp_uid)
check_unique(experts_sample, "resp_uid")
sample_by_arm <- experts_sample %>%
  count(arm, expert_group, name = "experts")
print(sample_by_arm)
answered_counts <- experts_sample %>%
  count(arm, n_answered, name = "experts")
print(answered_counts)
# The answers to Q10a above HOUSEHOLDS_MAX, which count as not stated (Max,
# 2026-12-18), by arm and profession, 0 where none, for the check file: a bound
# decided after a look at the data prints how many answers it hits (the rule of
# 2026-12-18)
above_bound_counts <- experts_sample %>%
  filter(coalesce(as.numeric(adv_households) > HOUSEHOLDS_MAX, FALSE)) %>%
  count(arm, expert_group, name = "answers")
households_above_bound <- sample_by_arm %>%
  select(arm, expert_group) %>%
  left_join(above_bound_counts, by = c("arm", "expert_group")) %>%
  mutate(answers = coalesce(answers, 0L))
print(households_above_bound)
# The stated prices that the bounds of the cleaning count as not usable, per
# fuel of the models, by arm and profession, and of them those that the bounds
# newly hit since they are a factor of 4 around the median, not 5 (Max,
# 2026-12-24; the rule of 2026-12-18, as above), for the check file
prices_not_usable <- tibble()
for (fuel in unique(FUEL_OF_OPTION)) {
  treatment <- experts_sample[[paste0("price_", fuel, "_treatment")]]
  newly_unusable <- experts_sample[[paste0("price_", fuel, "_newly_unusable")]]
  counts_of_fuel <- experts_sample %>%
    select(arm, expert_group) %>%
    mutate(is_stated = treatment != "blank",
           is_not_usable = treatment == "not usable",
           is_newly = newly_unusable) %>%
    group_by(arm, expert_group) %>%
    summarise(stated = sum(is_stated), not_usable = sum(is_not_usable),
              newly_not_usable = sum(is_newly)) %>%
    ungroup() %>%
    mutate(fuel = fuel)
  prices_not_usable <- bind_rows(prices_not_usable, counts_of_fuel)
}
print(prices_not_usable, n = Inf)
# The experts who answered every question behind a term of Model 2
# (is_complete_case() in functions/regressors.R), by arm and profession: the
# sample of the fits on the complete cases, a robustness check of how a blank
# is filled (Max, 2026-12-24), for the check file. complete_hash: a short code
# of who they are in each arm, as sample_hash below is of the arm's sample, so
# that the check file can say whether those fits stand on the complete cases of
# this sample. hash(): a short code that changes whenever its object does.
complete_cases <- tibble()
complete_hash <- character(0)
for (arm_name in ARMS) {
  experts_of_arm <- experts_sample %>%
    filter(arm == arm_name)
  experts_of_arm$is_complete_case <- is_complete_case(experts_of_arm, arm_name)
  complete_cases <- bind_rows(
    complete_cases,
    experts_of_arm %>%
      group_by(arm, expert_group) %>%
      summarise(experts = n(), complete = sum(is_complete_case)) %>%
      ungroup()
  )
  complete_ids <- as.character(experts_of_arm$resp_uid[experts_of_arm$is_complete_case])
  complete_hash[arm_name] <- rlang::hash(sort(complete_ids, method = "radix"))
}
print(complete_cases)

# 4. The federal state of the sample, read off the NUTS 3 code -----------------
# The cleaning takes the state from a lookup of postcodes (GeoNames, BKG) and
# the district from Eurostat's list, and for a few postcodes the two disagree.
# Every expert of the sample has a district, so the state of the sample is the
# one the NUTS 3 code names, and state and district cannot disagree (Claude's
# proposal, agreed by Max, 2026-12-03). The state of the lookup stays in
# bundesland_lookup; experts.rds keeps it as bundesland, for the response rates,
# where the contacts of the sampling frame get their state from the same lookup.
# setNames(): the values, with these names. str_sub(x, 1, 3): the first three
# characters, which name the state in a NUTS 3 code.
state_of_nuts1 <- setNames(names(BUNDESLAND_NUTS1), BUNDESLAND_NUTS1)
state_from_nuts <- unname(state_of_nuts1[str_sub(experts_sample$nuts3, 1, 3)])
if (anyNA(state_from_nuts)) {
  stop(sum(is.na(state_from_nuts)), " experts of the sample have a NUTS 3 code ",
       "of no federal state in BUNDESLAND_NUTS1")
}
stopifnot(all(state_from_nuts %in% levels(experts_sample$bundesland)))
n_state_moved <- sum(is.na(experts_sample$bundesland) |
                       as.character(experts_sample$bundesland) != state_from_nuts)
experts_sample <- experts_sample %>%
  mutate(bundesland_lookup = bundesland,
         bundesland = factor(state_from_nuts, levels = levels(bundesland)))
message("The state of ", n_state_moved, " experts of the sample is that of ",
        "their NUTS 3 code, not that of the lookup of postcodes")

# 5. The answers ---------------------------------------------------------------
# One row per expert of the sample and answered vignette, with the option of the
# models: the recommendation, with the gas and the oil heating as one
# (OPTION_OF_RECOMMENDATION in functions/regressors.R). Without the free text of
# "Keine Empfehlung", which is not read for now (Max, 2026-12-03).
# starts_with(): the columns whose names begin so.
answers <- vignettes %>%
  filter(resp_uid %in% experts_sample$resp_uid, !is.na(vig_rec)) %>%
  select(resp_uid, vig_num, vignette_id, vig_rec, vig_time, starts_with("att_")) %>%
  left_join(experts_sample %>% select(resp_uid, arm, expert_group),
            by = "resp_uid", relationship = "many-to-one") %>%
  mutate(arm = as.character(arm),
         option = unname(OPTION_OF_RECOMMENDATION[as.character(vig_rec)])) %>%
  arrange(resp_uid, vig_num)
check_unique(answers, c("resp_uid", "vig_num"))
stopifnot(nrow(answers) == sum(experts_sample$n_answered),
          !anyNA(answers$arm))
if (anyNA(answers$option)) {
  stop(sum(is.na(answers$option)), " answers have a recommendation that ",
       "OPTION_OF_RECOMMENDATION does not name")
}
for (arm_name in ARMS) {
  options_in_arm <- answers$option[answers$arm == arm_name]
  n_outside <- sum(!options_in_arm %in% ARM_OPTIONS[[arm_name]])
  if (n_outside > 0) {
    stop(n_outside, " answers of arm ", arm_name, " name an option that the arm ",
         "does not have")
  }
}

# 6. The reference values ------------------------------------------------------
# Over the sample, both arms together, so that the two arms share one reference:
# the means at which the continuous terms are 0, and the quartiles of a change
# from the 25th to the 75th percentile. Each rests on MIN_N answers or more
# (project profile), or the script stops.
#' n, mean and quartiles of the answers that are not blank
reference_of <- function(values, what) {
  values <- values[!is.na(values)]
  if (length(values) < MIN_N) {
    stop("Only ", length(values), " answers of ", what, " in the sample: fewer ",
         "than ", MIN_N, " behind its mean and quartiles")
  }
  quartiles <- quantile(values, c(0.25, 0.75), names = FALSE)
  list(n = length(values), mean = mean(values), q25 = quartiles[1],
       q75 = quartiles[2])
}

# (a) Each fuel's price, of the fuels that price an option
reference_prices <- tibble()
for (fuel in unique(FUEL_OF_OPTION)) {
  reference <- reference_of(experts_sample[[paste0("price_", fuel, "_kwh")]],
                            paste("the price of", fuel))
  reference_prices <- bind_rows(reference_prices, tibble(
    fuel = fuel, n = reference$n, mean = reference$mean, q25 = reference$q25,
    q75 = reference$q75
  ))
}
# (b) Heating degree days: every expert of the sample has them, as each has a
# district, so the rule "a blank is set to the mean" has no case left
stopifnot(!anyNA(experts_sample$hdd))
reference_hdd <- reference_of(experts_sample$hdd, "heating degree days")
reference_hdd$year <- HDD_YEAR
# (c) The continuous characteristics
reference_covariates <- list()
for (variable in CENTRED_VARIABLES) {
  reference_covariates[[variable]] <- reference_of(experts_sample[[variable]],
                                                   variable)
}
# The revenue has six values, the middles of its classes. Its effect is a
# change from the sample's 25th to its 75th percentile, which must be two of
# these values: if one class held both, the effect would be 0 whatever the
# coefficient, and where a percentile falls exactly on the border between two
# classes, quantile() returns a value between their middles, which is no class.
# == and %in% are exact here: quantile() returns one of the answers themselves
# unless it interpolates between two different ones, and the answers are the
# cleaning's log(REVENUE_MIDPOINTS).
revenue_quartiles <- c(reference_covariates$log_revenue$q25,
                       reference_covariates$log_revenue$q75)
if (revenue_quartiles[1] == revenue_quartiles[2]) {
  stop("The 25th and the 75th percentile of the revenue are the same class, so ",
       "the effect of a change between them is 0: the researchers decide which ",
       "change the effect of the revenue shows")
}
if (!all(revenue_quartiles %in% log(unname(REVENUE_MIDPOINTS)))) {
  stop("The 25th or the 75th percentile of the revenue falls between two ",
       "classes, so the effect of a change between them compares no two ",
       "classes: the researchers decide which change the effect of the revenue ",
       "shows")
}

# (d) What fills a blank: the mean of the arm's experts in the sample who
# answered, the share for a 0/1 term, the share of each level for a category
# (Claude's proposal, agreed by Max, 2026-11-28). By arm, as each arm has its own
# model. Only for the candidates whose blank a model fills. For the households
# advised, whom only the advisers and sweeps answered, the mean is theirs.
filled_variables <- CANDIDATES$variable[
  CANDIDATES$blank %in% c("the group's mean", "the group's share", "the group's shares",
                          "the group's mean of those who answered")
]
arm_values <- list()
for (arm_name in ARMS) {
  in_arm <- experts_sample$arm == arm_name
  arm_values[[arm_name]] <- list()
  for (variable in filled_variables) {
    values <- experts_sample[[variable]][in_arm]
    values <- values[!is.na(values)]
    if (length(values) < MIN_N) {
      stop("Only ", length(values), " answers of ", variable, " in arm ", arm_name,
           ": fewer than ", MIN_N, " behind the value that fills its blanks")
    }
    if (variable %in% names(CATEGORY_LEVELS)) {
      unknown_levels <- setdiff(values, CATEGORY_LEVELS[[variable]])
      if (length(unknown_levels) > 0) {
        stop(variable, " has levels that CATEGORY_LEVELS does not name: ",
             paste(unknown_levels, collapse = ", "))
      }
      shares <- numeric(0)
      for (level in CATEGORY_LEVELS[[variable]]) {
        shares[level] <- mean(values == level)
      }
      arm_values[[arm_name]][[variable]] <- shares
    } else {
      arm_values[[arm_name]][[variable]] <- mean(values)
    }
  }
  # The stated prices and the expected changes of the arm's fuels (Max,
  # 2026-12-24; README, "Changes to the protocol"): a blank price takes the
  # mean of the log price of the arm's experts who stated one, as the models
  # take the price in logs, and a blank expected change the share of each of the
  # three dummies of the models (EXPECTATION_CATEGORY in functions/regressors.R:
  # a rise of any size, a rise of more than 10%, a fall), so that an expert who
  # left one blank is at the arm's mean of each term.
  for (fuel in ARM_FUELS[[arm_name]]) {
    prices_stated <- experts_sample[[paste0("price_", fuel, "_kwh")]][in_arm]
    prices_stated <- prices_stated[!is.na(prices_stated)]
    category <- unname(EXPECTATION_CATEGORY[
      as.character(experts_sample[[paste0("pexp_", fuel)]][in_arm])
    ])
    category <- category[!is.na(category)]
    if (length(prices_stated) < MIN_N || length(category) < MIN_N) {
      stop("Fewer than ", MIN_N, " stated prices or expected changes of ", fuel,
           " in arm ", arm_name, " behind the value that fills their blanks")
    }
    arm_values[[arm_name]][[paste0("log_price_", fuel)]] <- mean(log(prices_stated))
    arm_values[[arm_name]][[paste0("pexp_", fuel)]] <- c(
      rise = mean(category %in% c("small rise", "large rise")),
      large_rise = mean(category == "large rise"),
      fall = mean(category == "fall")
    )
  }
}

# 7. The rule of 95% -----------------------------------------------------------
# Computed again on all completers of each arm, as the protocol judges it, and
# next to it the share answered in the sample of the paper, which a table of the
# appendix shows. A candidate with several columns passes if each does, in each
# arm. The households advised (Q10a) count among the experts who were asked:
# the energy advisers and chimney sweeps whom Q2 routed to Q10a.
asked_q10a <- experts$expert_group %in% "Chimney sweeps" |
  experts$households_not_asked %in% 0
availability <- tibble()
for (k in seq_len(nrow(CANDIDATES))) {
  values <- experts[[CANDIDATES$variable[k]]]
  is_asked <- rep(TRUE, nrow(experts))
  if (CANDIDATES$candidate[k] == "households") {
    is_asked <- asked_q10a
  }
  for (arm_name in ARMS) {
    is_completer <- experts$is_complete & experts$arm %in% arm_name & is_asked
    in_arm_sample <- experts$in_sample & experts$arm %in% arm_name & is_asked
    availability <- bind_rows(availability, tibble(
      candidate = CANDIDATES$candidate[k],
      question = CANDIDATES$question[k],
      variable = CANDIDATES$variable[k],
      blank = CANDIDATES$blank[k],
      rule = CANDIDATES$rule[k],
      arm = arm_name,
      completers = sum(is_completer),
      answered = sum(is_completer & !is.na(values)),
      in_sample = sum(in_arm_sample),
      answered_in_sample = sum(in_arm_sample & !is.na(values))
    ))
  }
}
availability <- availability %>%
  mutate(share_answered = answered / completers,
         share_answered_in_sample = answered_in_sample / in_sample,
         passes_in_arm = share_answered >= AVAILABILITY_SHARE) %>%
  group_by(candidate) %>%
  mutate(passes = all(passes_in_arm)) %>%
  ungroup()
print(availability %>%
        filter(rule) %>%
        select(candidate, arm, completers, share_answered,
               share_answered_in_sample, passes),
      n = Inf)

# The verdicts are those of the list, or the script stops: the models take their
# characteristics from the list (CHARACTERISTIC_TERMS in functions/regressors.R),
# and the list was fixed with the protocol
candidates_passing <- availability %>%
  filter(rule, passes) %>%
  distinct(candidate) %>%
  pull(candidate)
# setequal(): whether two vectors hold the same elements, in any order
if (!setequal(candidates_passing, CANDIDATES_THAT_PASS)) {
  # union(): the elements of either
  stop("The rule of 95% gives another verdict than the list of 28 November 2026 ",
       "for: ",
       paste(setdiff(union(candidates_passing, CANDIDATES_THAT_PASS),
                     intersect(candidates_passing, CANDIDATES_THAT_PASS)),
             collapse = ", "),
       ". The cleaned data changed: decide with Max before any model is ",
       "estimated")
}
# Not a stop: a characteristic of the list that fewer than 95% of an arm's
# experts in the sample of the paper answered
below_in_sample <- availability %>%
  filter(rule, share_answered_in_sample < AVAILABILITY_SHARE)
if (nrow(below_in_sample) > 0) {
  message("NOTE: answered by fewer than 95% of an arm's experts in the sample: ",
          paste(unique(below_in_sample$candidate), collapse = ", "))
}

# 8. Write ---------------------------------------------------------------------
# sample_hash: a short code of who is in each arm's sample, as post_estimation()
# computes it for a model, so that a later script can check that a model stands
# on this sample without storing who they are. hash(): a short code that changes
# whenever its object does. method = "radix": the same order on every computer.
sample_hash <- character(0)
n_experts_by_arm <- integer(0)
for (arm_name in ARMS) {
  experts_of_arm <- as.character(experts_sample$resp_uid[experts_sample$arm == arm_name])
  sample_hash[arm_name] <- rlang::hash(sort(experts_of_arm, method = "radix"))
  n_experts_by_arm[arm_name] <- length(experts_of_arm)
}
reference_values <- list(
  prices = reference_prices,
  hdd = reference_hdd,
  covariates = reference_covariates,
  arm_values = arm_values,
  availability = availability,
  availability_share = AVAILABILITY_SHARE,
  n_experts = nrow(experts_sample),
  n_experts_by_arm = n_experts_by_arm,
  sample_hash = sample_hash,
  date = Sys.Date()
)
saveRDS(experts_sample, file.path(CLEAN_DATA_DIR, "sample.rds"))
saveRDS(answers, file.path(CLEAN_DATA_DIR, "answers.rds"))
saveRDS(reference_values, file.path(CLEAN_DATA_DIR, "reference_values.rds"))
saveRDS(list(flow = sample_flow, by_arm = sample_by_arm,
             answered = answered_counts, n_state_moved = n_state_moved,
             households_above_bound = households_above_bound,
             prices_not_usable = prices_not_usable,
             complete_cases = complete_cases, complete_hash = complete_hash,
             date = Sys.Date()),
        file.path(REPORT_DIR, "sample_flow.rds"))
message("The sample: ", nrow(experts_sample), " experts (",
        paste(names(n_experts_by_arm), n_experts_by_arm, collapse = ", "), "), ",
        nrow(answers), " answers. Next: R_paper/06_estimate_models.R, once per arm")
