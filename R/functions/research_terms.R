################################################################################
# research_terms.R — the expert's characteristics of the main model, coded from
#                    experts.rds for the measures of the answers without a model
# Inputs : experts (docs/data_contract.md)
# Outputs: none
# Checks : every answer of a coded question has a coding; the columns exist
################################################################################
# The research terms of the main model (selection note 2.2, Max, 2026-11-28):
# every characteristic of the expert or the firm asked of every expert, with the
# codings of the note, and the heating degree days as a control. The balance test
# of the draw (section_draw.R), the expert part by characteristic
# (section_agreement.R) and the comparisons of the arms and of the course
# (section_arms_course.R) use them.
#
# Coded here from the answers, as the cleaning of the run of December (Session A)
# was not merged when this was written. At the merge with restructure the
# section reads the research terms and their availability per arm from the
# cleaning instead, so that one coding serves the models and the summary
# statistics (Claude's proposal, agreed by Max, 2026-11-29). Until then:
#   - every candidate of note 2.2 marked "in" or "in, if available" is here, also
#     one that fails the rule of 95% in an arm;
#   - Q22 keeps the five levels of dem_education_recoded, as its categories are
#     not fixed yet;
#   - the prices and expectations are those of the grouped scripts: gas, heat-pump
#     electricity, pellets and, with the option only, district heating.
# Blanks: a blank in a term is set to the mean of the experts passed, a dummy to
# its share, so that every expert stays (selection note 2.3). The rules for a
# blank that existed stay: a blank price or expectation has a dummy of its own,
# the heating at home has its group "Other or not stated", a blank course counts
# as no.

# The fuels whose prices and expectations enter, by arm, as in the grouped scripts
RESEARCH_FUELS <- list(fw = c("gas", "hpelec", "pellet", "dh"),
                       nofw = c("gas", "hpelec", "pellet"))

#' The research terms of the experts of one arm, one column per regressor
#'
#' @param experts one row per expert of one arm, as in experts.rds
#' @param arm_code "fw" or "nofw": which fuels enter
#' @return list: values (tibble: resp_uid and one numeric column per regressor,
#'   no NA), raw (the same before blanks were set, NA where blank), columns
#'   (tibble: column, term, label, kind "num" or "dummy"; one row per
#'   regressor), and n_blank (tibble: term, n_blank, the experts whose blank was
#'   set to the mean or share). NULL if the sample lacks one of the columns, as
#'   the sections skip what the data do not have.
research_terms <- function(experts, arm_code) {
  needed <- c("resp_uid", "expert_group", "age", "years_since_training",
              "dem_education_recoded", "hp_course", "own_heating_group",
              "resp_is_owner", "firm_employees_clean", "firm_radius_recoded",
              "cust_rank1", "co2_heard", "hdd",
              paste0("price_", RESEARCH_FUELS[[arm_code]], "_kwh"),
              paste0("pexp_", RESEARCH_FUELS[[arm_code]]))
  if (!has_columns(experts, needed)) {
    return(NULL)
  }

  # 1. Answers that a coding has to know ---------------------------------------
  known <- list(
    resp_is_owner = c("Ja", "Nein"),
    co2_heard = c("Ja", "Nein"),
    dem_education_recoded = names(EDUCATION_LABELS),
    firm_radius_recoded = names(RADIUS_LABELS),
    cust_rank1 = names(CUSTOMER_LABELS),
    own_heating_group = c("Heat pump", "Other renewable", "Conventional",
                          "Other or not stated")
  )
  for (fuel in RESEARCH_FUELS[[arm_code]]) {
    known[[paste0("pexp_", fuel)]] <- names(EXPECTATION_LABELS)
  }
  for (column in names(known)) {
    answers <- as.character(experts[[column]])
    unknown_answers <- setdiff(answers[!is.na(answers)], known[[column]])
    if (length(unknown_answers) > 0) {
      stop(column, " has answers without a coding in research_terms(): ",
           paste(unknown_answers, collapse = ", "))
    }
  }

  # 2. One column per regressor, NA where blank --------------------------------
  values <- tibble(resp_uid = experts$resp_uid)
  columns <- tibble(column = character(0), term = character(0),
                    label = character(0))
  # The profession, against the energy advisers, the reference group of the
  # models; blank for an expert without a group, whom the models leave out
  group <- as.character(experts$expert_group)
  values$is_hvac <- if_else(is.na(group), NA_real_,
                            if_else(group == "HVAC installers", 1, 0))
  values$is_sweep <- if_else(is.na(group), NA_real_,
                             if_else(group == "Chimney sweeps", 1, 0))
  columns <- bind_rows(columns, tibble(
    column = c("is_hvac", "is_sweep"), term = "profession",
    label = c("HVAC installer", "Chimney sweep")
  ))
  values$age <- experts$age
  values$years_since_training <- experts$years_since_training
  columns <- bind_rows(columns, tibble(
    column = c("age", "years_since_training"),
    term = c("age", "years_since_training"),
    label = c("Age (years)", "Years since training")
  ))
  # Q22: each level against the first, an apprenticeship
  education <- as.character(experts$dem_education_recoded)
  education_levels <- names(EDUCATION_LABELS)[-1]
  for (k in seq_along(education_levels)) {
    column <- paste0("education_", k)
    values[[column]] <- if_else(is.na(education), NA_real_,
                                if_else(education == education_levels[k], 1, 0))
    columns <- bind_rows(columns, tibble(
      column = column, term = "education",
      label = paste("Degree:", EDUCATION_LABELS[[education_levels[k]]])
    ))
  }
  values$hp_course <- experts$hp_course
  # The heating at home, against conventional heating, as in the models
  heating <- as.character(experts$own_heating_group)
  values$own_heat_pump <- if_else(heating == "Heat pump", 1, 0)
  values$own_renewable <- if_else(heating == "Other renewable", 1, 0)
  values$own_other_heating <- if_else(heating == "Other or not stated", 1, 0)
  columns <- bind_rows(columns, tibble(
    column = c("hp_course", "own_heat_pump", "own_renewable",
               "own_other_heating"),
    term = c("hp_course", "own_heating", "own_heating", "own_heating"),
    label = c("Course on heat pumps", "Heat pump at home",
              "Other renewable heating at home",
              "Other or no heating stated at home")
  ))

  # Q15 and Q17 for each fuel: the log price, 0 for a blank, with a dummy for the
  # blank; the expected change in four categories against no change, the two
  # falls together, with a dummy for a blank (selection note 2.2)
  for (fuel in RESEARCH_FUELS[[arm_code]]) {
    price <- experts[[paste0("price_", fuel, "_kwh")]]
    log_price <- log(price)
    mean_log_price <- mean(log_price, na.rm = TRUE)
    if (is.nan(mean_log_price)) {
      mean_log_price <- 0
    }
    values[[paste0("log_price_", fuel)]] <-
      if_else(is.na(log_price), mean_log_price, log_price)
    values[[paste0("price_na_", fuel)]] <- if_else(is.na(price), 1, 0)
    answer <- as.character(experts[[paste0("pexp_", fuel)]])
    is_fall <- answer %in% c("mehr als 10% niedriger", "bis zu 10 % niedriger")
    values[[paste0("fall_", fuel)]] <- if_else(is_fall, 1, 0)
    values[[paste0("small_rise_", fuel)]] <-
      if_else(answer %in% "bis zu 10 % höher", 1, 0)
    values[[paste0("large_rise_", fuel)]] <-
      if_else(answer %in% "mehr als 10% höher", 1, 0)
    values[[paste0("expectation_na_", fuel)]] <- if_else(is.na(answer), 1, 0)
    columns <- bind_rows(columns, tibble(
      column = paste0(c("log_price_", "price_na_", "fall_", "small_rise_",
                        "large_rise_", "expectation_na_"), fuel),
      term = c("prices", "prices", "expectations", "expectations",
               "expectations", "expectations"),
      label = paste0(FUEL_LABELS[[fuel]], ": ",
                     c("log price", "price not reported", "expects a fall",
                       "expects a rise up to 10%", "expects a rise above 10%",
                       "expectation not reported"))
    ))
  }

  # Q0a, Q3, Q6, Q7, Q18 (selection note 2.2). Q6: "nationwide" joins "up to 100
  # km"; "offers none" and "other" count as blanks.
  owner <- as.character(experts$resp_is_owner)
  values$owner <- if_else(is.na(owner), NA_real_, if_else(owner == "Ja", 1, 0))
  values$log_employees <- log(1 + experts$firm_employees_clean)
  radius <- as.character(experts$firm_radius_recoded)
  radius[radius %in% c("Bietet keine an", "Sonstiges")] <- NA
  values$radius_50 <- if_else(is.na(radius), NA_real_,
                              if_else(radius == "bis 50 km", 1, 0))
  values$radius_100 <- if_else(is.na(radius), NA_real_,
                               if_else(radius %in% c("bis 100 km", "bundesweit"),
                                       1, 0))
  customers <- as.character(experts$cust_rank1)
  values$private_first <- if_else(is.na(customers), NA_real_,
                                  if_else(customers == "Privathaushalte", 1, 0))
  carbon <- as.character(experts$co2_heard)
  values$carbon_known <- if_else(is.na(carbon), NA_real_,
                                 if_else(carbon == "Ja", 1, 0))
  values$hdd <- experts$hdd
  columns <- bind_rows(columns, tibble(
    column = c("owner", "log_employees", "radius_50", "radius_100",
               "private_first", "carbon_known", "hdd"),
    term = c("owner", "employees", "service_area", "service_area",
             "private_households", "carbon_price", "hdd"),
    label = c("Owner or managing director", "Employees, log of 1 + employees",
              "Service area up to 50 km", "Service area up to 100 km or more",
              "Private households the main customers",
              "Has heard of the carbon price", "Heating degree days")
  ))

  # The numbers among the columns; the rest are 0/1
  number_columns <- c("age", "years_since_training", "log_employees", "hdd",
                      paste0("log_price_", RESEARCH_FUELS[[arm_code]]))
  columns$kind <- if_else(columns$column %in% number_columns, "num", "dummy")

  # 3. Blanks to the mean or the share ------------------------------------------
  # One count per term: an expert with a blank in several columns of a term (the
  # dummies of Q22) counts once. A blank price or expectation is coded already,
  # by its dummy: the raw values keep it as a blank, in every column of the term,
  # so that a description counts only who answered.
  raw <- values
  for (fuel in RESEARCH_FUELS[[arm_code]]) {
    is_blank_price <- raw[[paste0("price_na_", fuel)]] == 1
    raw[[paste0("log_price_", fuel)]][is_blank_price] <- NA
    is_blank_expectation <- raw[[paste0("expectation_na_", fuel)]] == 1
    for (category in c("fall_", "small_rise_", "large_rise_")) {
      raw[[paste0(category, fuel)]][is_blank_expectation] <- NA
    }
  }
  is_blank <- matrix(FALSE, nrow(values), n_distinct(columns$term),
                     dimnames = list(NULL, unique(columns$term)))
  for (k in seq_len(nrow(columns))) {
    column_values <- values[[columns$column[k]]]
    is_missing <- is.na(column_values)
    is_blank[, columns$term[k]] <- is_blank[, columns$term[k]] | is_missing
    if (any(is_missing)) {
      fill_value <- mean(column_values, na.rm = TRUE)
      # Nobody answered: the column carries nothing, as every expert has 0
      if (is.nan(fill_value)) {
        fill_value <- 0
      }
      values[[columns$column[k]]][is_missing] <- fill_value
    }
  }
  n_blank <- tibble(term = colnames(is_blank), n_blank = colSums(is_blank))
  list(values = values, raw = raw, columns = columns, n_blank = n_blank)
}
