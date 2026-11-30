################################################################################
# research_terms.R — the expert's characteristics of the main model, as the
#                    measures of the answers without a model use them
# Inputs : experts (docs/data_contract.md); CLEAN_DATA_DIR/reference_values.rds:
#          availability and arm_values (step 06, section 15)
# Outputs: none
# Checks : every level of a coded question has a coding
################################################################################
# The research terms of the main model (selection note 2.2, Max, 2026-11-28), as
# the estimation scripts build them in make_regressors(): the profession, the
# heating at home, a course on heat pumps, the prices and the expected changes,
# heating degree days as a control, and the candidates of the rule of 95%, which
# enter only if the cleaning found them answered by 95% of the completers in
# every arm (reference_values$availability). The cleaning codes the candidates
# (step 06, Session A): is_owner, log_employees, service_area,
# private_main_customer, heard_carbon_price, education_group. A blank is set to
# the arm's value of the cleaning (reference_values$arm_values: the mean, or the
# share of a level, over the arm's completers with a group), as in the models,
# so that one coding serves the models and the summary statistics (Claude's
# proposal, agreed by Max, 2026-11-29). The rules for a blank that existed stay:
# the heating at home has its group "Other or not stated", a blank course counts
# as no, and a blank price or expectation has a dummy of its own.
#
# Here, unlike in the models, each fuel's price and expectation is a
# characteristic of the expert of its own (the log price and its blank dummy;
# the expected change in four categories, the two falls together, and a blank
# dummy), as the measures regress the share of each technology on the expert's
# characteristics; the models give the technology's own price one coefficient.
# The balance test of the draw (section_draw.R), the expert part
# (section_agreement.R) and the comparisons of the arms and of the course
# (section_arms_course.R) use them.

# The fuels whose prices and expectations enter, by arm, as in the grouped scripts
RESEARCH_FUELS <- list(fw = c("gas", "hpelec", "pellet", "dh"),
                       nofw = c("gas", "hpelec", "pellet"))

#' The research terms of the experts of one arm, one column per regressor
#'
#' @param experts          one row per expert of one arm, as in experts.rds
#' @param arm_code         "fw" or "nofw": which fuels enter, and the arm's values
#'                         that fill a blank
#' @param reference_values the cleaning's reference values, with availability and
#'                         arm_values
#' @return list: values (tibble: resp_uid and one numeric column per regressor,
#'   no NA), raw (the same before blanks were filled, NA where blank), columns
#'   (tibble: column, term, label, kind "num" or "dummy"; one row per
#'   regressor), and n_blank (tibble: term, n_blank, the experts whose blank was
#'   filled). NULL if the sample lacks one of the columns, as the sections skip
#'   what the data do not have.
research_terms <- function(experts, arm_code,
                           reference_values = readRDS(file.path(
                             CLEAN_DATA_DIR, "reference_values.rds"
                           ))) {
  fuels <- RESEARCH_FUELS[[arm_code]]
  needed <- c("resp_uid", "expert_group", "age", "years_since_training",
              "education_group", "hp_course", "own_heating_group", "is_owner",
              "log_employees", "service_area", "private_main_customer",
              "heard_carbon_price", "hdd", paste0("price_", fuels, "_kwh"),
              paste0("pexp_", fuels))
  if (!has_columns(experts, needed)) {
    return(NULL)
  }
  fill <- reference_values$arm_values[[arm_code]]
  # The candidates of the rule that pass in every arm, as the estimation scripts
  # read them
  passing <- reference_values$availability %>%
    filter(rule, passes) %>%
    distinct(candidate) %>%
    pull(candidate)

  # 1. Levels that a coding has to know ----------------------------------------
  known <- list(
    service_area = names(fill$service_area),
    education_group = names(fill$education_group),
    own_heating_group = c("Heat pump", "Other renewable", "Conventional",
                          "Other or not stated")
  )
  for (fuel in fuels) {
    known[[paste0("pexp_", fuel)]] <- names(EXPECTATION_LABELS)
  }
  for (column in names(known)) {
    answers <- as.character(experts[[column]])
    unknown_answers <- setdiff(answers[!is.na(answers)], known[[column]])
    if (length(unknown_answers) > 0) {
      stop(column, " has levels without a coding in research_terms(): ",
           paste(unknown_answers, collapse = ", "))
    }
  }

  # 2. One column per regressor, NA where blank, with what fills it ------------
  values <- tibble(resp_uid = experts$resp_uid)
  columns <- tibble(column = character(0), term = character(0),
                    label = character(0), fill = numeric(0))
  # The profession, against the energy advisers, the reference group of the
  # models; blank for an expert without a group, whom the models leave out, and
  # filled with the share of the experts passed
  group <- as.character(experts$expert_group)
  values$is_hvac <- if_else(is.na(group), NA_real_,
                            if_else(group == "HVAC installers", 1, 0))
  values$is_sweep <- if_else(is.na(group), NA_real_,
                             if_else(group == "Chimney sweeps", 1, 0))
  columns <- bind_rows(columns, tibble(
    column = c("is_hvac", "is_sweep"), term = "profession",
    label = c("HVAC installer", "Chimney sweep"),
    fill = c(mean(values$is_hvac, na.rm = TRUE), mean(values$is_sweep, na.rm = TRUE))
  ))
  # The candidates of the rule, coded in step 06, filled with the arm's values
  if ("age" %in% passing) {
    values$age <- experts$age
    columns <- bind_rows(columns, tibble(column = "age", term = "age",
                                         label = "Age (years)", fill = fill$age))
  }
  if ("years_since_training" %in% passing) {
    values$years_since_training <- experts$years_since_training
    columns <- bind_rows(columns, tibble(
      column = "years_since_training", term = "years_since_training",
      label = "Years since training", fill = fill$years_since_training
    ))
  }
  if ("education" %in% passing) {
    # Q22 in two groups (Max, 2026-11-29): a university degree against
    # vocational training
    education <- as.character(experts$education_group)
    values$education_university <- if_else(is.na(education), NA_real_,
                                           if_else(education == "University degree",
                                                   1, 0))
    columns <- bind_rows(columns, tibble(
      column = "education_university", term = "education",
      label = "University degree", fill = fill$education_group[["University degree"]]
    ))
  }
  # Always in, with their own rules for a blank: the course and the heating at
  # home, against conventional heating
  heating <- as.character(experts$own_heating_group)
  values$hp_course <- experts$hp_course
  values$own_heat_pump <- if_else(heating == "Heat pump", 1, 0)
  values$own_renewable <- if_else(heating == "Other renewable", 1, 0)
  values$own_other_heating <- if_else(heating == "Other or not stated", 1, 0)
  columns <- bind_rows(columns, tibble(
    column = c("hp_course", "own_heat_pump", "own_renewable", "own_other_heating"),
    term = c("hp_course", "own_heating", "own_heating", "own_heating"),
    label = c("Course on heat pumps", "Heat pump at home",
              "Other renewable heating at home",
              "Other or no heating stated at home"),
    fill = NA_real_
  ))

  # Q15 and Q17 for each fuel: the log price, a blank at the fuel's mean as in
  # the models, with a dummy for the blank; the expected change in four
  # categories against no change, the two falls together, with a dummy for a
  # blank (selection note 2.2)
  # setNames(): the mean prices, named by their fuels
  price_mean <- setNames(reference_values$prices$mean, reference_values$prices$fuel)
  for (fuel in fuels) {
    price <- experts[[paste0("price_", fuel, "_kwh")]]
    values[[paste0("log_price_", fuel)]] <- log(price)
    values[[paste0("price_na_", fuel)]] <- if_else(is.na(price), 1, 0)
    answer <- as.character(experts[[paste0("pexp_", fuel)]])
    is_blank_answer <- is.na(answer)
    values[[paste0("fall_", fuel)]] <- if_else(
      is_blank_answer, NA_real_,
      if_else(answer %in% c("mehr als 10% niedriger", "bis zu 10 % niedriger"), 1, 0)
    )
    values[[paste0("small_rise_", fuel)]] <- if_else(
      is_blank_answer, NA_real_, if_else(answer == "bis zu 10 % höher", 1, 0)
    )
    values[[paste0("large_rise_", fuel)]] <- if_else(
      is_blank_answer, NA_real_, if_else(answer == "mehr als 10% höher", 1, 0)
    )
    values[[paste0("expectation_na_", fuel)]] <- if_else(is_blank_answer, 1, 0)
    columns <- bind_rows(columns, tibble(
      column = paste0(c("log_price_", "price_na_", "fall_", "small_rise_",
                        "large_rise_", "expectation_na_"), fuel),
      term = c("prices", "prices", "expectations", "expectations",
               "expectations", "expectations"),
      label = paste0(FUEL_LABELS[[fuel]], ": ",
                     c("log price", "price not reported", "expects a fall",
                       "expects a rise up to 10%", "expects a rise above 10%",
                       "expectation not reported")),
      # A blank's own dummy says it; its categories are then 0, no change
      fill = c(log(price_mean[[fuel]]), NA_real_, 0, 0, 0, NA_real_)
    ))
  }

  # The other candidates of the rule: Q0a, Q3, Q6 in distance bands against up
  # to 20 km, Q7, Q18
  if ("owner" %in% passing) {
    values$is_owner <- experts$is_owner
    columns <- bind_rows(columns, tibble(
      column = "is_owner", term = "owner", label = "Owner or managing director",
      fill = fill$is_owner
    ))
  }
  if ("employees" %in% passing) {
    values$log_employees <- experts$log_employees
    columns <- bind_rows(columns, tibble(
      column = "log_employees", term = "employees",
      label = "Employees, log of 1 + employees", fill = fill$log_employees
    ))
  }
  if ("service_area" %in% passing) {
    area <- as.character(experts$service_area)
    values$area_50km <- if_else(is.na(area), NA_real_,
                                if_else(area == "Up to 50 km", 1, 0))
    values$area_100km <- if_else(is.na(area), NA_real_,
                                 if_else(area == "Up to 100 km or nationwide", 1, 0))
    columns <- bind_rows(columns, tibble(
      column = c("area_50km", "area_100km"), term = "service_area",
      label = c("Service area up to 50 km", "Service area up to 100 km or nationwide"),
      fill = c(fill$service_area[["Up to 50 km"]],
               fill$service_area[["Up to 100 km or nationwide"]])
    ))
  }
  if ("main_customers" %in% passing) {
    values$private_main_customer <- experts$private_main_customer
    columns <- bind_rows(columns, tibble(
      column = "private_main_customer", term = "main_customers",
      label = "Private households the main customers",
      fill = fill$private_main_customer
    ))
  }
  if ("carbon_price_heard" %in% passing) {
    values$heard_carbon_price <- experts$heard_carbon_price
    columns <- bind_rows(columns, tibble(
      column = "heard_carbon_price", term = "carbon_price_heard",
      label = "Has heard of the carbon price", fill = fill$heard_carbon_price
    ))
  }
  # The degree days: a blank at the mean of both arms, as in the models
  values$hdd <- experts$hdd
  columns <- bind_rows(columns, tibble(
    column = "hdd", term = "hdd", label = "Heating degree days",
    fill = reference_values$hdd$mean
  ))

  # The numbers among the columns; the rest are 0/1
  number_columns <- c("age", "years_since_training", "log_employees", "hdd",
                      paste0("log_price_", fuels))
  columns$kind <- if_else(columns$column %in% number_columns, "num", "dummy")

  # 3. The blanks filled --------------------------------------------------------
  # One count per term: an expert with a blank in several columns of a term
  # counts once. Not counted: the prices and expectations, whose blank has its
  # own dummy. The raw values keep every blank, so that a description counts
  # only who answered.
  raw <- values
  # A question the expert never reached is blank in the raw values, which the
  # descriptions use, also where the models code a blank themselves (the course,
  # the heating at home, the dummies of a blank price or expectation): the
  # descriptions count only who reached the question (Max, 2026-11-30), while the
  # values keep the coding of the cleaning (a blank course counts as no, also
  # for an expert who never saw Q24; Max, 2026-11-14). Reached: completed,
  # submitted the question's page, or answered it, as in the cleaning for Q20.
  if (has_columns(experts, c("is_complete", "last_question_position"))) {
    question_of <- c(hp_course = "time_cpd", own_heat_pump = "time_dem_own_heating",
                     own_renewable = "time_dem_own_heating",
                     own_other_heating = "time_dem_own_heating")
    for (fuel in fuels) {
      question_of[paste0(c("log_price_", "price_na_"), fuel)] <- "time_price"
      question_of[paste0(c("fall_", "small_rise_", "large_rise_", "expectation_na_"),
                         fuel)] <- "time_pexp"
    }
    # The answer columns of each question, where the sample has them
    answer_columns <- list(
      time_cpd = c("cpd_hp", "cpd_hp_electrician"),
      time_dem_own_heating = "own_heating",
      time_price = paste0("price_", fuels, "_kwh"),
      time_pexp = paste0("pexp_", fuels)
    )
    for (column in names(question_of)) {
      item <- question_of[[column]]
      position <- QUESTIONNAIRE$position[QUESTIONNAIRE$item == item]
      # coalesce(): not reached where a value is NA
      reached <- coalesce(experts$is_complete, FALSE) |
        coalesce(experts$last_question_position >= position, FALSE)
      for (answer_column in intersect(answer_columns[[item]], names(experts))) {
        reached <- reached | !is.na(experts[[answer_column]])
      }
      raw[[column]][!reached] <- NA
    }
  }
  is_blank <- matrix(FALSE, nrow(values), n_distinct(columns$term),
                     dimnames = list(NULL, unique(columns$term)))
  for (k in seq_len(nrow(columns))) {
    is_missing <- is.na(values[[columns$column[k]]])
    if (!any(is_missing)) {
      next
    }
    if (!(columns$term[k] %in% c("prices", "expectations"))) {
      is_blank[, columns$term[k]] <- is_blank[, columns$term[k]] | is_missing
    }
    fill_value <- columns$fill[k]
    # A term no expert passed answered, or a profession nobody has: it carries
    # nothing, as every expert has the same value
    if (is.na(fill_value)) {
      fill_value <- 0
    }
    values[[columns$column[k]]][is_missing] <- fill_value
  }
  n_blank <- tibble(term = colnames(is_blank), n_blank = colSums(is_blank))
  list(values = values, raw = raw, columns = columns %>% select(-fill),
       n_blank = n_blank)
}
