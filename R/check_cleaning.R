################################################################################
# check_cleaning.R — the counts that the audit of the cleaning asks of the real
#                    data, before the paper's sample is fixed
# Inputs : CLEAN_DATA_DIR/survey_main.rds, experts.rds, vignettes.rds
# Outputs: OUTPUT_DIR/check_cleaning.txt, the same as the console
# Checks : counts only: no answer, no text and no respondent ID is printed. A
#          count behind which fewer than MIN_N experts stand prints as "<10". A
#          count of 0 prints as "none" where it is a 0 among MIN_N experts or
#          more, and as "<10" among fewer (section 1)
################################################################################
# The file may be shared with Claude, next to check_results.txt; a count of 0
# may print as "none", and the two counts at the edge of an answer's range stay
# (0 employees, a distance above 100 km) (Max, 2026-12-03). The two counts per
# fuel of the usable prices far from their median (section 4) are Claude's
# proposal of 2026-12-03, open: a "none" there says that no usable price of the
# sample lies beyond twice, or below half, the median.
#
# What it is for: the audit of the cleaning of 3 December 2026 asks counts of
# the real data that the code cannot give. This script makes those that need
# only the cleaned data, and counts the cells behind the coefficients of the
# expert's characteristics (section 10). It reads the cleaned data as they are
# and changes nothing. A count that should be 0 says so. A section that cannot
# be shown says why, and the others follow; warnings and messages go into the
# file too. tests/test_check_cleaning.R plants a known number of cases for every
# count.
# Not read here: the raw exports. Whether every value of them was read is a
# count that the raw stage of the cleaning has to make itself.
source(file.path("R", "setup.R"))
# BUNDESLAND_NUTS1: the first three characters of the NUTS 3 codes of each state
source(file.path("R", "cleaning", "00_functions.R"), encoding = "UTF-8")

# 1. Settings ------------------------------------------------------------------
check_file <- file.path(OUTPUT_DIR, "check_cleaning.txt")

# The fuels of Q15, as PRICE_FUELS in R/cleaning/06_experts_vignettes.R
fuels <- c("gas", "hpelec", "dh", "oil", "pellet")
# A usable price counts as far from the others if it lies below the median of
# the fuel's usable prices divided by this factor, or above the median times it
# (the factor and the two counts it drives: Claude's proposal, 2026-12-03,
# open). The cleaning accepts a factor of 5 (PRICE_VALID_FACTOR)
PRICE_FAR_FACTOR <- 2
# A reported price that the cleaning could not use and that looks like another
# unit (Claude's bands, wide on purpose): gas in cent per m3 (about 100, as
# 1 m3 is about 10 kWh), district heating in euro per MWh (about 150), pellets
# in euro per tonne (about 400)
OTHER_UNIT_BANDS <- list(gas = c(60, 200), dh = c(100, 400),
                         pellet = c(200, 700))
OTHER_UNIT_NAMES <- c(gas = "cent per m3", dh = "euro per MWh",
                      pellet = "euro per tonne")

# Words that name one of the six technologies in the free text of "Keine
# Empfehlung" (Claude's list, written without having seen a text). Lower case,
# as the texts are compared in lower case. "\\b": the start or the end of a
# word, so that "Holzvergaser" is not read as gas.
TECHNOLOGY_WORDS <- c(
  "Wärmepumpe" = "w(ä|ae)rme[ -]?pumpe|\\bwp\\b",
  "Pelletheizung" = "pellet",
  "Hybridheizung" = "hybrid",
  "Gasheizung" = "\\bgas|erdgas|biogas|fl(ü|ue)ssiggas",
  "Ölheizung" = "\\b(ö|oe)l|heiz(ö|oe)l|erd(ö|oe)l",
  "Fernwärme" = "fernw(ä|ae)rme|\\bfw\\b"
)
# Words of a degree or a vocational qualification in the free text of Q22
EDUCATION_WORDS <- paste0(
  "dipl|\\bing\\b|ingenieur|bachelor|master|studium|hochschul|universit|",
  "\\bfh\\b|\\bdr\\b|promotion|meister|techniker|geselle|ausbildung|lehre"
)

# The characteristics of the main model that get a coefficient per option, each
# with the values it takes in experts.rds. Written out, so that no value of the
# data is printed as a label.
CHARACTERISTIC_VALUES <- list(
  expert_group = c("HVAC installers", "Chimney sweeps", "Energy advisers"),
  education_group = c("Vocational training", "University degree"),
  hp_course = c("0", "1"),
  own_heating_group = c("Conventional", "Heat pump", "Other renewable",
                        "Other or not stated"),
  is_owner = c("0", "1"),
  service_area = c("Up to 20 km", "Up to 50 km", "Up to 100 km or nationwide"),
  private_main_customer = c("0", "1"),
  heard_carbon_price = c("0", "1")
)
# The options as the main models group them (outcome_of_recommendation and
# alternatives of R/estimation/*_grouped.R): the seven recommendations of
# TECHNOLOGY_LABELS (R/functions/labels.R), with the gas and the oil heating as
# one. District heating is an option of arm fw only; a recommendation of it in
# arm nofw, which the design rules out and the estimation scripts stop on, would
# be in no cell.
OPTION_OF_RECOMMENDATION <- names(TECHNOLOGY_LABELS)
names(OPTION_OF_RECOMMENDATION) <- names(TECHNOLOGY_LABELS)
OPTION_OF_RECOMMENDATION[c("Gasheizung", "Ölheizung")] <- "Gas- oder Ölheizung"
ARM_OPTIONS <- list(
  fw = c("Wärmepumpe", "Pelletheizung", "Hybridheizung", "Gas- oder Ölheizung",
         "Fernwärme", "Keine Empfehlung"),
  nofw = c("Wärmepumpe", "Pelletheizung", "Hybridheizung",
           "Gas- oder Ölheizung", "Keine Empfehlung")
)

#' A count as it may leave the secure drive: "none" for a 0 among MIN_N experts
#' or more, "<10" if fewer than MIN_N experts are behind it, else the number.
#'
#' @param n The count.
#' @param of The experts of the group that is counted in: the sample, or the
#'   count of the line above for a line "of them". A count of 0 prints as
#'   "none" only if this group has MIN_N experts or more (Max, 2026-12-03):
#'   among fewer, "none" would say something of each of them.
#' @param n_experts The experts behind the count: the count itself for a count
#'   of experts, the experts behind them for vignettes or questionnaires.
count_shown <- function(n, of, n_experts = n) {
  if (is.na(n) || is.na(of) || is.na(n_experts)) {
    return("could not be counted")
  }
  if (n == 0 && of >= MIN_N) {
    return("none")
  }
  if (n_experts < MIN_N) {
    return(paste0("<", MIN_N))
  }
  format(n, big.mark = ",")
}

#' One line of the summary: what was counted, and the count as count_shown()
#' prints it
count_line <- function(label, n, of, n_experts = n) {
  # str_pad(): fills a text with spaces up to a width; it counts characters, so
  # that a label with an umlaut lines up too
  cat("   ", str_pad(label, width = 80, side = "right"), " ",
      count_shown(n, of, n_experts), "\n", sep = "")
}

# 2. The summary ---------------------------------------------------------------
# sink(split = TRUE): everything printed goes to the file and the console.
# section(), in R/functions/text_summary.R, keeps the summary going when a
# section fails and brings warnings and messages into the file.
old_options <- options(width = 200)
sink(check_file, split = TRUE)
tryCatch({
  # system(intern = TRUE): runs a command and returns what it prints
  git_commit <- tryCatch(
    system("git rev-parse --short HEAD", intern = TRUE),
    error = function(e) NA_character_
  )
  # basename(): the last part of a path
  cat("check_cleaning.R,", format(Sys.time(), "%Y-%m-%d %H:%M"),
      "| output:", basename(OUTPUT_DIR), "| code now at git", git_commit,
      "| MIN_N:", MIN_N, "\n")
  cat("How to read a count: \"none\" is 0 among", MIN_N, "experts or more;",
      "\"<10\" is 1 to 9 experts, or\nvignettes or questionnaires of 1 to 9",
      "experts, or 0 among fewer than", MIN_N, "experts.\n")
  cat("\"The sample\": completed, with a profession and a district (NUTS 3).\n")

  section("0. The data and the sample", {
    experts_file <- file.path(CLEAN_DATA_DIR, "experts.rds")
    survey_main <- readRDS(file.path(CLEAN_DATA_DIR, "survey_main.rds"))
    experts <- readRDS(experts_file)
    vignettes <- readRDS(file.path(CLEAN_DATA_DIR, "vignettes.rds"))
    # file.mtime(): when a file was last written
    cat("   experts.rds was written",
        format(file.mtime(experts_file), "%Y-%m-%d %H:%M"), "\n")

    # Per expert: the vignettes answered, the rows and the different houses
    # n_distinct(na.rm = TRUE): the number of different values, NA not counted
    vignette_counts <- vignettes %>%
      group_by(resp_uid) %>%
      summarise(n_answered = sum(!is.na(vig_rec)),
                n_rows = n(),
                n_houses = n_distinct(vignette_id, na.rm = TRUE),
                .groups = "drop")
    # The sample of the paper (Max, 2026-12-02): a completed questionnaire, a
    # profession, and a district from the postcode, which is the NUTS 3 code
    # (Max, 2026-12-03)
    n_persons <- nrow(experts)
    experts <- experts %>%
      left_join(vignette_counts, by = "resp_uid",
                relationship = "one-to-one") %>%
      mutate(n_answered = coalesce(n_answered, 0L),
             in_sample = is_complete & !is.na(expert_group) & !is.na(nuts3))
    stopifnot(nrow(experts) == n_persons)
    in_sample <- experts$in_sample
    n_in_sample <- sum(in_sample)

    count_line("Started questionnaires (survey_main)", nrow(survey_main),
               of = n_persons)
    count_line("Persons (experts)", n_persons, of = n_persons)
    count_line("Completed", sum(experts$is_complete), of = n_persons)
    count_line("Completed, with a profession",
               sum(experts$is_complete & !is.na(experts$expert_group)),
               of = n_persons)
    count_line("The sample", n_in_sample, of = n_persons)
    count_line("  in arm fw", sum(in_sample & experts$arm %in% "fw"),
               of = n_in_sample)
    count_line("  in arm nofw", sum(in_sample & experts$arm %in% "nofw"),
               of = n_in_sample)
  })

  section("1. The arm and the answered vignettes", {
    # The arm that Q6a routes to, as R/cleaning/04_vignettes.R reads it: the
    # first two options lead to the arm with district heating
    option_q6a <- as.integer(survey_main$firm_dh_in_area)
    routed <- case_when(option_q6a %in% 1:2 ~ "fw",
                        option_q6a %in% 3:4 ~ "nofw",
                        TRUE ~ NA_character_)
    answered_arm <- survey_main$vig_arm
    # A person is a token within a wave (step 06), so that a count of
    # questionnaires is hidden by the persons behind it
    person_key <- paste(survey_main$wave,
                        coalesce(survey_main$meta_token, survey_main$resp_uid))
    other_arm <- !is.na(answered_arm) & !is.na(routed) & answered_arm != routed
    no_routing <- !is.na(answered_arm) & is.na(routed)
    in_both <- survey_main$arm_conflict %in% TRUE
    count_line(
      "Questionnaires answered in another arm than Q6a routes to (should be 0)",
      sum(other_arm), of = n_persons,
      n_experts = n_distinct(person_key[other_arm])
    )
    count_line(
      "Questionnaires with answered vignettes and no answer to Q6a (should be 0)",
      sum(no_routing), of = n_persons,
      n_experts = n_distinct(person_key[no_routing])
    )
    count_line("Questionnaires answered in both arms", sum(in_both),
               of = n_persons, n_experts = n_distinct(person_key[in_both]))
    # The options of a closed question, not answers; a text column would have
    # no levels and print nothing
    cat("   The options of Q6a in the order the routing reads them",
        "(1 and 2: fw; 3 and 4: nofw):\n")
    options_q6a <- levels(survey_main$firm_dh_in_area)
    for (k in seq_along(options_q6a)) {
      cat("     ", k, ". ", options_q6a[k], "\n", sep = "")
    }

    count_line("Experts of the sample without an arm (should be 0)",
               sum(in_sample & is.na(experts$arm)), of = n_in_sample)
    count_line(
      "Experts of the sample without an answered vignette (should be 0)",
      sum(in_sample & experts$n_answered == 0), of = n_in_sample
    )
    count_line("Experts of the sample with one to five answered vignettes",
               sum(in_sample & experts$n_answered %in% 1:5), of = n_in_sample)
    # Step 03 counts the answered vignettes before step 04 reads a text without
    # a coded answer as "Keine Empfehlung", so its count can be too low
    miscounted <- !is.na(experts$arm) &
      experts$n_vignettes_answered != experts$n_answered
    count_line(
      "Experts with an arm whose n_vignettes_answered is not their answered rows",
      sum(miscounted), of = sum(!is.na(experts$arm))
    )
    count_line("  of them in the sample", sum(in_sample & miscounted),
               of = sum(miscounted))
    count_line(
      "Experts of the sample without six rows of vignettes (should be 0)",
      sum(in_sample & !experts$n_rows %in% N_VIGNETTES), of = n_in_sample
    )
    count_line(
      "Experts of the sample without six different houses (should be 0)",
      sum(in_sample & !experts$n_houses %in% N_VIGNETTES), of = n_in_sample
    )
  })

  section("2. The profession (Q2)", {
    # Step 06 reads one item of Q2, the HVAC item (firm_cat_hvac), to tell
    # whether Q2 was answered: empty, and the profession is "not answered",
    # whatever the other items hold
    other_item <- !is.na(experts$firm_cat_chimney) |
      !is.na(experts$firm_cat_energyadvice) |
      !is.na(experts$firm_cat_engineering) |
      !is.na(experts$firm_cat_other)
    hvac_item_empty <- is.na(experts$firm_cat_hvac) & other_item
    count_line(
      "Experts with an empty HVAC item of Q2, another item filled (should be 0)",
      sum(hvac_item_empty), of = n_persons
    )
    count_line("  of them completed",
               sum(hvac_item_empty & experts$is_complete),
               of = sum(hvac_item_empty))
    # An energy adviser by the text under "Sonstige" alone
    by_text_alone <- experts$expert_group %in% "Energy advisers" &
      !experts$firm_cat_energyadvice %in% "Ja" &
      !experts$firm_cat_engineering %in% "Ja"
    count_line(
      "Experts of the sample who are energy advisers by the text of Q2 alone",
      sum(in_sample & by_text_alone), of = n_in_sample
    )
  })

  section("3. Employees (Q3): what the cut of the tails removes", {
    # An answer of 0 or more that has no cleaned value was cut at a tail (an
    # answer below 0 is impossible and goes before the tails are cut). No count
    # by the size of the firm: a count of the answers from some size on would
    # bracket the largest answer.
    employees <- experts$firm_employees
    is_possible <- !is.na(employees) & employees >= 0
    is_cut <- is_possible & is.na(experts$firm_employees_clean)
    # Which tail a cut answer is in: below or above the median of the answers
    middle <- median(employees[is_possible])
    answered_q3 <- in_sample & !is.na(employees)
    cut_low <- in_sample & is_cut & employees < middle
    count_line("Experts of the sample who answered Q3", sum(answered_q3),
               of = n_in_sample)
    count_line("  cut at the lower tail (should be 0)", sum(cut_low),
               of = sum(answered_q3))
    count_line("    of them with 0 employees", sum(cut_low & employees == 0),
               of = sum(cut_low))
    count_line(
      "  cut at the upper tail: a blank in log(1 + employees), so the arm's mean",
      sum(in_sample & is_cut & employees > middle), of = sum(answered_q3)
    )
    count_line("Experts of the sample with 0 employees",
               sum(in_sample & is_possible & employees == 0), of = n_in_sample)
  })

  section("4. Prices (Q15): answers the cleaning could not use, or far off", {
    # price_<fuel> is the answer as typed, so the bands of another unit are on
    # the answer as typed too. price_<fuel>_kwh is the price in cent per kWh
    # after the conversions of the cleaning, NA if blank or not usable.
    for (fuel in fuels) {
      reported <- experts[[paste0("price_", fuel)]]
      gave_price <- in_sample & !is.na(reported)
      not_usable <- in_sample &
        experts[[paste0("price_", fuel, "_treatment")]] %in% "not usable"
      count_line(paste0(fuel, ": experts of the sample who gave a price"),
                 sum(gave_price), of = n_in_sample)
      count_line(paste0(fuel, ":   of them not usable, so the price counts",
                        " as not known"),
                 sum(not_usable), of = sum(gave_price))
      if (fuel %in% names(OTHER_UNIT_BANDS)) {
        band <- OTHER_UNIT_BANDS[[fuel]]
        count_line(paste0(fuel, ":     of them from ", band[1], " to ", band[2],
                          ", so perhaps ", OTHER_UNIT_NAMES[[fuel]]),
                   sum(not_usable & reported >= band[1] & reported <= band[2]),
                   of = sum(not_usable))
      }
      # How many of the usable prices lie far from the others: the log price of
      # the models takes them as they are. The median itself is not printed.
      price <- experts[[paste0("price_", fuel, "_kwh")]]
      usable <- in_sample & !is.na(price)
      price_middle <- median(price[usable])
      count_line(paste0(fuel, ":   usable, and below half the median of the",
                        " usable prices"),
                 sum(usable & price < price_middle / PRICE_FAR_FACTOR),
                 of = sum(usable))
      count_line(paste0(fuel, ":   usable, and above twice the median of the",
                        " usable prices"),
                 sum(usable & price > price_middle * PRICE_FAR_FACTOR),
                 of = sum(usable))
    }
  })

  section("5. 'Keine Empfehlung': the texts behind it", {
    sample_answers <- vignettes %>%
      filter(resp_uid %in% experts$resp_uid[in_sample], !is.na(vig_rec))
    no_recommendation <- sample_answers %>%
      filter(vig_rec == "Keine Empfehlung")
    experts_behind <- no_recommendation$resp_uid
    n_answering <- n_distinct(sample_answers$resp_uid)
    count_line("Answered vignettes of the sample", nrow(sample_answers),
               of = n_in_sample, n_experts = n_answering)
    count_line("  of them 'Keine Empfehlung'", nrow(no_recommendation),
               of = n_answering, n_experts = n_distinct(experts_behind))
    count_line("  experts with at least one 'Keine Empfehlung'",
               n_distinct(experts_behind), of = n_answering)

    # Which of the six technologies each text names. The words are counted, not
    # what the text says of them: "keine Wärmepumpe" names the heat pump.
    # str_to_lower(): the text in lower case
    # str_detect(): TRUE where the text matches the pattern
    text <- str_to_lower(no_recommendation$vig_rec_other)
    named <- list()
    for (technology in names(TECHNOLOGY_WORDS)) {
      named[[technology]] <-
        coalesce(str_detect(text, TECHNOLOGY_WORDS[[technology]]), FALSE)
    }
    # A hybrid heating is described by its parts ("Gas-Hybrid mit Wärmepumpe"),
    # so a text with "hybrid" names the hybrid heating and nothing else
    n_named <- rep(0L, nrow(no_recommendation))
    for (technology in names(TECHNOLOGY_WORDS)) {
      if (technology != "Hybridheizung") {
        named[[technology]] <- named[[technology]] & !named[["Hybridheizung"]]
      }
      n_named <- n_named + named[[technology]]
    }
    n_with_text <- n_distinct(experts_behind[!is.na(text)])
    names_one <- n_named == 1
    count_line("  'Keine Empfehlung' with a text", sum(!is.na(text)),
               of = n_distinct(experts_behind), n_experts = n_with_text)
    cat("   A text with \"hybrid\" counts as the hybrid heating alone,",
        "whatever else it names:\n")
    count_line("  with a text that names two or more of the six technologies",
               sum(n_named >= 2), of = n_with_text,
               n_experts = n_distinct(experts_behind[n_named >= 2]))
    count_line("  with a text that names exactly one of them",
               sum(names_one), of = n_with_text,
               n_experts = n_distinct(experts_behind[names_one]))
    for (technology in names(TECHNOLOGY_WORDS)) {
      only_this <- names_one & named[[technology]]
      count_line(paste0("    ", technology), sum(only_this),
                 of = n_distinct(experts_behind[names_one]),
                 n_experts = n_distinct(experts_behind[only_this]))
    }
    # What the list of words does not find, so that its blind spots show
    names_none <- !is.na(text) & n_named == 0
    count_line("  with a text that names none of them", sum(names_none),
               of = n_with_text,
               n_experts = n_distinct(experts_behind[names_none]))
  })

  section("6. Experts who started more than once", {
    # The attempts that step 06 left out, each with the arm of the attempt that
    # stayed. A person is a token within a wave. Both counts of the answered
    # vignettes can be too low: n_vignettes_answered of an attempt is the count
    # of step 03 (section 1), and an attempt answered in both arms has no arm.
    left_out <- survey_main %>%
      filter(!resp_uid %in% experts$resp_uid) %>%
      transmute(wave, person = coalesce(meta_token, resp_uid),
                answered_left_out = n_vignettes_answered,
                arm_left_out = vig_arm) %>%
      inner_join(experts %>%
                   transmute(wave, person, arm_kept = as.character(arm)),
                 by = c("wave", "person"), relationship = "many-to-one")
    stopifnot(nrow(left_out) == nrow(survey_main) - nrow(experts))
    earlier_look <- left_out %>%
      group_by(wave, person) %>%
      summarise(
        answered_before = any(answered_left_out > 0),
        answered_other_arm = any(!is.na(arm_left_out) & !is.na(arm_kept) &
                                   arm_left_out != arm_kept),
        .groups = "drop"
      )
    experts <- experts %>%
      left_join(earlier_look, by = c("wave", "person"),
                relationship = "one-to-one") %>%
      mutate(answered_before = coalesce(answered_before, FALSE),
             answered_other_arm = coalesce(answered_other_arm, FALSE))
    stopifnot(nrow(experts) == n_persons)
    # n_attempts is the number of attempts of a person (step 06), so an expert
    # with an attempt left out is among those who started more than once
    started_again <- in_sample & experts$n_attempts > 1
    count_line("Experts of the sample who started more than once",
               sum(started_again), of = n_in_sample)
    count_line(
      "Experts of the sample with an answered vignette in an attempt left out",
      sum(in_sample & experts$answered_before), of = sum(started_again)
    )
    count_line("  of them in the other arm",
               sum(in_sample & experts$answered_other_arm),
               of = sum(in_sample & experts$answered_before))
  })

  section("7. The federal state and the district", {
    # str_sub(): the characters of a text from one position to another
    # unname(): the values without their names
    state_of_district <- str_sub(experts$nuts3, 1, 3)
    state <- unname(BUNDESLAND_NUTS1[as.character(experts$bundesland)])
    count_line("Experts of the sample without a federal state",
               sum(in_sample & is.na(state)), of = n_in_sample)
    count_line(
      "Experts of the sample whose state is not the state of their district",
      sum(in_sample & !is.na(state) & state_of_district != state),
      of = n_in_sample
    )
    count_line(
      "Experts of the sample with a state from the postcode's first three digits",
      sum(in_sample & experts$bundesland_source %in% "plz_prefix"),
      of = n_in_sample
    )
    count_line(
      "Experts of the sample with a postcode on the border between two states",
      sum(in_sample & experts$bundesland_source %in% "plz_border"),
      of = n_in_sample
    )
  })

  section("8. Free text of the service area (Q6) and the degree (Q22)", {
    # The text as recode_radius() of R/cleaning/03_recode.R compares it
    # str_squish(): the text without spaces at its ends or repeated inside
    radius_text <- str_squish(str_to_lower(experts$firm_radius_other))
    # recode_radius() reads "nicht mehr" as "no longer offers" before it reads
    # a distance, so "nicht mehr als 30 km" becomes "offers no service". A text
    # with "nicht mehr" and a number in front of "km" or after "als" is such a
    # distance; "nicht mehr seit 2020" is not.
    says_no_more <- coalesce(str_detect(radius_text, "nicht mehr"), FALSE)
    names_distance <- coalesce(
      str_detect(radius_text, "[0-9]+\\s*km|nicht mehr als\\s*[0-9]"), FALSE
    )
    no_service <- experts$firm_radius_recoded %in% "Bietet keine an"
    distance_as_none <- no_service & says_no_more & names_distance
    count_line(
      "Experts of the sample whose text of Q6 is read as 'offers no service'",
      sum(in_sample & no_service), of = n_in_sample
    )
    count_line(
      "  of them with 'nicht mehr' and a distance: perhaps a distance, not 'none'",
      sum(in_sample & distance_as_none), of = sum(in_sample & no_service)
    )
    count_line(
      "Experts, in the sample or not, with 'nicht mehr' and a distance",
      sum(distance_as_none), of = sum(no_service)
    )

    # A text that no rule maps is "Sonstiges", a blank service area. Among them
    # the distances above 100 km, which the scale has no band for.
    unmapped <- experts$firm_radius_recode_source %in% "other_unmapped" &
      !is.na(radius_text)
    above_100_km <- rep(FALSE, nrow(experts))
    for (i in which(unmapped)) {
      # The distances as recode_radius() reads them: each number in front of
      # "km"; else a text that is a number or a range alone
      # str_extract_all(): every match of the pattern
      # str_split_1(): the parts of one text between the matches of a pattern
      distances <- as.numeric(
        str_extract_all(radius_text[i], "[0-9]+(?=\\s*km)")[[1]]
      )
      if (length(distances) == 0 &&
          str_detect(radius_text[i], "^[0-9]+([.,-][0-9]+)?$")) {
        distances <- as.numeric(str_split_1(radius_text[i], "[-,]"))
      }
      distances <- distances[is.finite(distances) & distances > 0]
      above_100_km[i] <- length(distances) > 0 && max(distances) > 100
    }
    count_line(
      "Experts of the sample whose text of Q6 no rule maps: a blank service area",
      sum(in_sample & unmapped), of = n_in_sample
    )
    count_line("  of them with a distance above 100 km",
               sum(in_sample & above_100_km), of = sum(in_sample & unmapped))
    count_line(
      "Experts of the sample without a service area in the bands of the model",
      sum(in_sample & is.na(experts$service_area)), of = n_in_sample
    )

    education_text <- str_to_lower(experts$dem_education_other)
    education_unmapped <- in_sample &
      experts$dem_education_recode_source %in% "other_unmapped"
    names_qualification <-
      coalesce(str_detect(education_text, EDUCATION_WORDS), FALSE)
    count_line(
      "Experts of the sample whose text of Q22 no rule maps: a blank degree",
      sum(education_unmapped), of = n_in_sample
    )
    count_line(
      "  of them with a word of a degree or a vocational qualification",
      sum(education_unmapped & names_qualification),
      of = sum(education_unmapped)
    )
  })

  section("9. The soft launch, and break-offs who answered vignettes", {
    from_soft_launch <- in_sample & experts$is_softlaunch %in% TRUE
    count_line("Experts of the sample from the soft launch",
               sum(from_soft_launch), of = n_in_sample)
    count_line("  in arm fw", sum(from_soft_launch & experts$arm %in% "fw"),
               of = sum(from_soft_launch))
    count_line("  in arm nofw", sum(from_soft_launch & experts$arm %in% "nofw"),
               of = sum(from_soft_launch))
    # Out of the sample only because the questionnaire was not completed
    break_off <- !experts$is_complete & !is.na(experts$expert_group) &
      !is.na(experts$nuts3)
    answered_some <- break_off & experts$n_answered > 0
    count_line(
      "Break-offs with a profession and a district who answered a vignette",
      sum(answered_some), of = sum(break_off)
    )
    count_line("  of them all six",
               sum(break_off & experts$n_answered == N_VIGNETTES),
               of = sum(answered_some))
  })

  section("10. The characteristics with a coefficient per option, by option", {
    # A value of a characteristic that no expert of an arm combines with an
    # option leaves a coefficient of the main model without a finite estimate,
    # and a handful of experts leave it barely identified. Counted on the
    # answered values: the models set a blank to the arm's share, and a term
    # with a third value passes the stop of fit_mixed_logit(). A cell is the
    # experts of the sample in an arm with a value who chose an option at least
    # once. Only the paper's sample is counted, and no second sample next to it,
    # as two samples that differ by a few experts would show those experts by
    # subtraction.
    cat("   Counted on the sample of the paper, which requires a",
        "district. The models of\n   December 2026 took every completer of an",
        "arm with a profession, so each of their cells\n   holds at least the",
        "experts counted here. Not looked up: whether a characteristic",
        "passes\n   the rule of 95% and so is in the main model. One",
        "characteristic at a time: a combination\n   of two can be thin where",
        "no cell is.\n")
    chosen <- vignettes %>%
      filter(resp_uid %in% experts$resp_uid[in_sample], !is.na(vig_rec)) %>%
      mutate(option = unname(OPTION_OF_RECOMMENDATION[as.character(vig_rec)]))
    not_listed <- is.na(chosen$option)
    count_line(
      "Vignettes of the sample with a recommendation not listed (should be 0)",
      sum(not_listed), of = n_in_sample,
      n_experts = n_distinct(chosen$resp_uid[not_listed])
    )
    chosen_once <- chosen %>%
      distinct(resp_uid, option)

    has_unknown_value <- rep(FALSE, nrow(experts))
    for (variable in names(CHARACTERISTIC_VALUES)) {
      values <- as.character(experts[[variable]])
      has_unknown_value <- has_unknown_value |
        (!is.na(values) & !values %in% CHARACTERISTIC_VALUES[[variable]])
    }
    count_line("Experts of the sample with a value not listed (should be 0)",
               sum(in_sample & has_unknown_value), of = n_in_sample)

    cat("   Only the values with a cell of fewer than", MIN_N, "experts are",
        "shown, each with all its options:\n")
    n_cells <- 0
    n_thin <- 0
    for (arm_name in names(ARM_OPTIONS)) {
      in_arm <- in_sample & experts$arm %in% arm_name
      for (variable in names(CHARACTERISTIC_VALUES)) {
        values <- as.character(experts[[variable]])
        for (value in CHARACTERISTIC_VALUES[[variable]]) {
          with_value <- in_arm & values %in% value
          cells <- integer(0)
          for (option in ARM_OPTIONS[[arm_name]]) {
            cells[option] <- sum(
              chosen_once$option %in% option &
                chosen_once$resp_uid %in% experts$resp_uid[with_value]
            )
          }
          n_cells <- n_cells + length(cells)
          n_thin <- n_thin + sum(cells < MIN_N)
          if (any(cells < MIN_N)) {
            row_name <- paste0(arm_name, " | ", variable, " = ", value, " | ")
            count_line(paste0(row_name, "experts with this value"),
                       sum(with_value), of = sum(in_arm))
            for (option in ARM_OPTIONS[[arm_name]]) {
              count_line(paste0(row_name, option), cells[[option]],
                         of = sum(with_value))
            }
          }
        }
      }
    }
    cat("   ", n_cells, " cells (arm x value x option), ", n_thin,
        " of them with fewer than ", MIN_N, " experts.\n", sep = "")
  })

  cat("\nNot in this file: whether every value of the raw exports was read",
      "(submit dates,\nnumbers, answer codes). The raw stage has to count that",
      "itself.\n")
}, finally = {
  sink()
  options(old_options)
})
message("Written to ", check_file)
