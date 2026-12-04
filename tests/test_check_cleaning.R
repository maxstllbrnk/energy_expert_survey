################################################################################
# test_check_cleaning.R — does R/check_cleaning.R count what it says?
# Inputs : survey_main.rds, experts.rds, vignettes.rds of a synthetic run
#          (tests/simulate_data.R, then R/run_cleaning.R)
# Outputs: a table in the log, one row per count; files only in a temporary
#          folder of the synthetic run. Exit status 1 if a count differs.
# Checks : every count of the summary against the number of cases planted for
#          it, and that the summary prints no count the test does not expect;
#          that a count prints as it is, however small (Max, 2026-12-04); that
#          no planted text or value, no planted extreme answer and no
#          respondent ID is in the file
################################################################################
# Run from the project root, in a session with CLAUDECODE=1:
#   Rscript tests/simulate_data.R
#   Rscript R/run_cleaning.R
#   Rscript tests/test_check_cleaning.R
#
# The test writes a copy of the cleaned data and runs the check script on it.
# The copy is no possible result of the cleaning: each column that a count
# reads is first set to a harmless value for everyone, then a known number of
# cases is planted, so that the right count follows from this file alone.
# Blocks of experts of the sample, taken in the order of their rows, keep the
# cases apart. Most cases are planted for 10 experts or more; those planted for
# fewer show that such a count prints as it is. Until 2026-12-04 the file hid a
# count behind fewer than 10 experts, and a second copy with every count at 0
# showed which group each 0 was counted in; with every count shown, that copy
# has nothing left to show.
source(file.path("R", "setup.R"))
source(file.path("R", "cleaning", "00_functions.R"), encoding = "UTF-8")
if (!USE_SYNTHETIC_DATA) {
  stop("tests/test_check_cleaning.R runs on synthetic data only")
}

# 1. The cleaned data of the synthetic run -------------------------------------
stressed_main <- readRDS(file.path(CLEAN_DATA_DIR, "survey_main.rds"))
stressed_experts <- readRDS(file.path(CLEAN_DATA_DIR, "experts.rds"))
stressed_vignettes <- readRDS(file.path(CLEAN_DATA_DIR, "vignettes.rds"))

planted_sample <- stressed_experts$is_complete &
  !is.na(stressed_experts$expert_group) & !is.na(stressed_experts$nuts3)
sample_rows <- which(planted_sample)
n_sample <- length(sample_rows)
# Experts outside the sample, for the counts over everyone
other_completers <- which(stressed_experts$is_complete & !planted_sample &
                            !is.na(stressed_experts$arm))
break_offs <- which(!stressed_experts$is_complete &
                      !is.na(stressed_experts$expert_group) &
                      !is.na(stressed_experts$nuts3))
stopifnot(n_sample >= 500, length(other_completers) >= 35,
          length(break_offs) >= 30)
# The last experts of each arm in the sample, for the cases that need an arm
# (section 3.10). They lie behind the blocks of sections 3.1 to 3.9, which end
# at row 411 of the sample.
fw_tail <- tail(which(planted_sample & stressed_experts$arm %in% "fw"), 36)
nofw_tail <- tail(which(planted_sample & stressed_experts$arm %in% "nofw"), 32)
stopifnot(length(fw_tail) == 36, length(nofw_tail) == 32,
          min(c(fw_tail, nofw_tail)) > sample_rows[411])
# The rows of the vignettes of an expert, by the row of the expert
vignette_expert_row <- match(stressed_vignettes$resp_uid,
                             stressed_experts$resp_uid)
stopifnot(!anyNA(vignette_expert_row))
# What the planted counts take for granted: every expert of the sample has an
# arm, and six rows of vignettes with six different houses
rows_of_sample <- stressed_vignettes %>%
  filter(resp_uid %in% stressed_experts$resp_uid[planted_sample]) %>%
  group_by(resp_uid) %>%
  summarise(n_rows = n(),
            n_houses = n_distinct(vignette_id, na.rm = TRUE),
            .groups = "drop")
stopifnot(!anyNA(stressed_experts$arm[planted_sample]),
          nrow(rows_of_sample) == n_sample,
          all(rows_of_sample$n_rows == 6), all(rows_of_sample$n_houses == 6))

# 2. Harmless values for everyone ----------------------------------------------
# No "Keine Empfehlung" and no text. A completer with an arm answered all six
# vignettes, a break-off none.
is_other <- stressed_vignettes$vig_rec %in% "Keine Empfehlung"
stressed_vignettes$vig_rec[is_other] <- "Wärmepumpe"
stressed_vignettes$vig_rec_other <- NA_character_
answers_all <- stressed_experts$is_complete & !is.na(stressed_experts$arm)
not_answered <- is.na(stressed_vignettes$vig_rec)
stressed_vignettes$vig_rec[not_answered & answers_all[vignette_expert_row]] <-
  "Wärmepumpe"
stressed_experts$n_vignettes_answered[answers_all] <- 6L
of_break_off <- !stressed_experts$is_complete[vignette_expert_row]
stressed_vignettes$vig_rec[of_break_off] <- NA
stressed_experts$n_vignettes_answered[!stressed_experts$is_complete] <- 0L

# One value of each characteristic of section 10 of the script, so that every
# other value has no expert until one is planted
has_group <- !is.na(stressed_experts$expert_group)
stressed_experts$expert_group[has_group] <- "HVAC installers"
stressed_experts$education_group <- "Vocational training"
stressed_experts$hp_course <- 0
stressed_experts$own_heating_group <- "Conventional"
stressed_experts$is_owner <- 1
stressed_experts$service_area <- "Up to 50 km"
stressed_experts$private_main_customer <- 1
stressed_experts$heard_carbon_price <- 1

stressed_experts$firm_employees <- 5
stressed_experts$firm_employees_clean <- 5
for (fuel in c("gas", "hpelec", "dh", "oil", "pellet")) {
  stressed_experts[[paste0("price_", fuel)]] <- 10
  stressed_experts[[paste0("price_", fuel, "_kwh")]] <- 10
  stressed_experts[[paste0("price_", fuel, "_treatment")]] <- "as reported"
}
stressed_experts$n_attempts <- 1L
# The state of the district, read off the NUTS 3 code
state_names <- names(BUNDESLAND_NUTS1)[
  match(str_sub(stressed_experts$nuts3, 1, 3), BUNDESLAND_NUTS1)
]
stopifnot(!anyNA(state_names[planted_sample]),
          all(state_names %in% c(levels(stressed_experts$bundesland), NA)))
stressed_experts$bundesland <- factor(
  state_names, levels = levels(stressed_experts$bundesland)
)
stressed_experts$bundesland_source <- "plz"
stressed_experts$firm_radius_other <- NA_character_
stressed_experts$firm_radius_recoded <- factor(
  rep("bis 50 km", nrow(stressed_experts)),
  levels = levels(stressed_experts$firm_radius_recoded)
)
stressed_experts$firm_radius_recode_source <- "original"
stressed_experts$dem_education_other <- NA_character_
stressed_experts$dem_education_recode_source <- "original"
stressed_experts$is_softlaunch <- FALSE

# The attempts that were left out answered no vignette; nobody answered in both
# arms
is_left_out <- !stressed_main$resp_uid %in% stressed_experts$resp_uid
stressed_main$n_vignettes_answered[is_left_out] <- 0L
stressed_main$vig_arm[is_left_out] <- NA
stressed_main$arm_conflict <- FALSE

# 3. The planted cases ---------------------------------------------------------
# 3.1 The arm and the answered vignettes
no_arm <- sample_rows[1:11]
stressed_experts$arm[no_arm] <- NA

no_answer <- sample_rows[12:21]
stressed_vignettes$vig_rec[vignette_expert_row %in% no_answer] <- NA
stressed_experts$n_vignettes_answered[no_answer] <- 0L

five_answers <- sample_rows[22:35]
stressed_vignettes$vig_rec[vignette_expert_row %in% five_answers &
                             stressed_vignettes$vig_num == 6] <- NA
stressed_experts$n_vignettes_answered[five_answers] <- 5L

# n_vignettes_answered below the answered rows: 10 in the sample, 13 outside
miscounted <- c(sample_rows[36:45], other_completers[1:13])
stressed_experts$n_vignettes_answered[miscounted] <- 5L

five_rows <- sample_rows[46:55]
stressed_vignettes <- stressed_vignettes[
  !(vignette_expert_row %in% five_rows & stressed_vignettes$vig_num == 6),
]
stressed_experts$n_vignettes_answered[five_rows] <- 5L
vignette_expert_row <- match(stressed_vignettes$resp_uid,
                             stressed_experts$resp_uid)

same_house_twice <- sample_rows[56:70]
for (row in same_house_twice) {
  of_expert <- vignette_expert_row == row
  stressed_vignettes$vignette_id[of_expert & stressed_vignettes$vig_num == 2] <-
    stressed_vignettes$vignette_id[of_expert & stressed_vignettes$vig_num == 1]
}

# In survey_main, among the attempts that stayed (one per person): 12 answered
# in the other arm than Q6a routes to, 11 without an answer to Q6a
stayed_with_arm <- which(!is_left_out & !is.na(stressed_main$vig_arm) &
                           !is.na(stressed_main$firm_dh_in_area))
stopifnot(length(stayed_with_arm) >= 23)
other_arm <- stayed_with_arm[1:12]
stressed_main$vig_arm[other_arm] <-
  if_else(stressed_main$vig_arm[other_arm] == "fw", "nofw", "fw")
stressed_main$firm_dh_in_area[stayed_with_arm[13:23]] <- NA

# 3.2 "Keine Empfehlung", each text with the vignettes it is planted in. Two
# spellings where the script lists more than one; a hybrid heating described by
# its parts; a text that names two technologies, and one that names none. The
# gas heating is named in the 12 answers of 3 experts.
planted_texts <- tribble(
  ~from, ~to, ~vignettes, ~text,
  71,    76,  1,          "Erst dämmen, dann eine Wärmepumpe",
  77,    82,  1,          "Wärme-Pumpe, wenn die Heizkörper passen",
  83,    85,  4,          "Die Gasheizung behalten",
  86,    95,  1,          "WP oder Pellets",
  96,    100, 1,          "Öl-Brennwert",
  101,   105, 1,          "Erdöl wie bisher",
  106,   110, 1,          "Anschluss an die Fernwaerme",
  111,   116, 1,          "FW, sobald verfügbar",
  117,   126, 1,          "Holzvergaser",
  127,   136, 1,          NA,
  137,   146, 1,          "Gas-Hybrid mit WP",
  147,   156, 1,          "Pelletkessel"
)
for (k in seq_len(nrow(planted_texts))) {
  of_block <- vignette_expert_row %in%
    sample_rows[planted_texts$from[k]:planted_texts$to[k]] &
    stressed_vignettes$vig_num <= planted_texts$vignettes[k]
  stressed_vignettes$vig_rec[of_block] <- "Keine Empfehlung"
  stressed_vignettes$vig_rec_other[of_block] <- planted_texts$text[k]
}

# 3.3 The profession. The advisers by the text alone are all in arm fw and
# recommend the heat pump six times, for section 10 of the script.
by_text_alone <- sample_rows[157:167]
stressed_experts$expert_group[by_text_alone] <- "Energy advisers"
for (item in c("firm_cat_hvac", "firm_cat_chimney", "firm_cat_energyadvice",
               "firm_cat_engineering")) {
  stressed_experts[[item]][by_text_alone] <- "Nicht Gewählt"
}
stressed_experts$firm_cat_other[by_text_alone] <- "Beratung"
stressed_experts$arm[by_text_alone] <- "fw"
stressed_vignettes$vig_rec[vignette_expert_row %in% by_text_alone] <- "Wärmepumpe"
# An empty HVAC item of Q2 with another item filled: 10 completers, 7 break-offs
hvac_item_empty <- c(other_completers[14:23], break_offs[21:27])
stressed_experts$firm_cat_hvac[hvac_item_empty] <- NA
stressed_experts$firm_cat_chimney[hvac_item_empty] <- "Ja"

# 3.4 Employees: the answer, and NA where the outlier rule removed it
planted_employees <- tribble(
  ~from, ~to, ~answer, ~clean,
  168,   179, 0,       NA,
  180,   181, 1,       NA,
  182,   197, 300,     NA,
  198,   202, 0,       0
)
for (k in seq_len(nrow(planted_employees))) {
  of_block <- sample_rows[planted_employees$from[k]:planted_employees$to[k]]
  stressed_experts$firm_employees[of_block] <- planted_employees$answer[k]
  stressed_experts$firm_employees_clean[of_block] <- planted_employees$clean[k]
}
# The largest answer of all, which the file must never show (Max, 2026-12-04: a
# test of a file that leaves the secure drive plants an extreme value). It is
# cut at the upper tail like the other 300s of its block, so no count changes,
# and no count of the synthetic data reaches it.
largest_employees <- 98765
stressed_experts$firm_employees[sample_rows[182]] <- largest_employees

# 3.5 Prices that are not usable, in and outside the band of another unit
planted_prices <- tribble(
  ~from, ~to, ~fuel,    ~price,
  203,   212, "gas",    100,
  213,   214, "gas",    500,
  215,   224, "dh",     150,
  225,   232, "dh",     1000,
  233,   242, "pellet", 400,
  243,   246, "hpelec", 900,
  247,   256, "oil",    900
)
for (k in seq_len(nrow(planted_prices))) {
  of_block <- sample_rows[planted_prices$from[k]:planted_prices$to[k]]
  fuel <- planted_prices$fuel[k]
  stressed_experts[[paste0("price_", fuel)]][of_block] <- planted_prices$price[k]
  stressed_experts[[paste0("price_", fuel, "_kwh")]][of_block] <- NA
  stressed_experts[[paste0("price_", fuel, "_treatment")]][of_block] <-
    "not usable"
}
# The largest price of all, as typed, which the file must never show either: not
# usable and outside the band of another unit, like the 1000s of its block
largest_price <- 87654.3
stressed_experts$price_dh[sample_rows[225]] <- largest_price
# Usable prices far from the others, whose median is the 10 of section 2: below
# half of it, above twice it, and 3 experts above twice it
planted_far <- tribble(
  ~from, ~to, ~fuel,    ~price,
  386,   396, "hpelec", 4,
  397,   408, "dh",     25,
  409,   411, "gas",    30
)
for (k in seq_len(nrow(planted_far))) {
  of_block <- sample_rows[planted_far$from[k]:planted_far$to[k]]
  fuel <- planted_far$fuel[k]
  stressed_experts[[paste0("price_", fuel)]][of_block] <- planted_far$price[k]
  stressed_experts[[paste0("price_", fuel, "_kwh")]][of_block] <-
    planted_far$price[k]
}

# 3.6 More than one attempt. After 3.3, which sets the arm of some experts.
# For each row of survey_main, the row of its person in the experts; then one
# attempt left out per person, of the persons of the sample who have an arm
person_row <- match(
  paste(stressed_main$wave,
        coalesce(stressed_main$meta_token, stressed_main$resp_uid)),
  paste(stressed_experts$wave, stressed_experts$person)
)
stopifnot(!anyNA(person_row))
left_out_rows <- which(is_left_out)
left_out_rows <- left_out_rows[!duplicated(person_row[left_out_rows])]
of_sample_person <- left_out_rows[
  person_row[left_out_rows] %in% sample_rows &
    !is.na(stressed_experts$arm[person_row[left_out_rows]])
]
stopifnot(length(of_sample_person) >= 17)
# 13 of these persons started more than once by n_attempts. 12 of the 13
# answered a vignette in the attempt left out, 11 of them in the other arm, to
# which their answer to Q6a in that attempt routes (its options 1 and 3)
stressed_experts$n_attempts[person_row[of_sample_person[1:13]]] <- 2L
answered_before <- of_sample_person[1:12]
stressed_main$n_vignettes_answered[answered_before] <- 3L
in_other_arm <- answered_before[1:11]
arm_left_out <- if_else(
  stressed_experts$arm[person_row[in_other_arm]] == "fw", "nofw", "fw"
)
stressed_main$vig_arm[in_other_arm] <- arm_left_out
stressed_main$firm_dh_in_area[in_other_arm] <-
  levels(stressed_main$firm_dh_in_area)[if_else(arm_left_out == "fw", 1, 3)]
# Answered in both arms: 10 questionnaires of 5 persons, both attempts of each
both_arms <- of_sample_person[13:17]
stressed_main$arm_conflict[both_arms] <- TRUE
stayed_attempt <- match(stressed_experts$resp_uid[person_row[both_arms]],
                        stressed_main$resp_uid)
stopifnot(!anyNA(stayed_attempt))
stressed_main$arm_conflict[stayed_attempt] <- TRUE

# 3.7 The federal state and the district
other_state <- sample_rows[270:281]
stressed_experts$bundesland[other_state] <- if_else(
  stressed_experts$bundesland[other_state] == "Bayern", "Hessen", "Bayern"
)
stressed_experts$bundesland[sample_rows[282:291]] <- NA
stressed_experts$bundesland_source[sample_rows[292:301]] <- "plz_prefix"
stressed_experts$bundesland_source[sample_rows[302:311]] <- "plz_border"

# 3.8 Free text of Q6 and Q22. Q6: a distance read as no service, also with two
# spaces; "nicht mehr" with a year, which is no distance; distances above 100 km
# as a number in front of "km", as a number alone and as a range. The last row:
# 2 experts outside the sample with a distance read as no service.
planted_radius <- tribble(
  ~from, ~to, ~text,                      ~recoded,          ~source,
  312,   322, "nicht mehr als 30 km",     "Bietet keine an", "mapped",
  323,   324, "gar nicht",                "Bietet keine an", "mapped",
  325,   334, "ca. 150 km",               "Sonstiges",       "other_unmapped",
  335,   335, "200",                      "Sonstiges",       "other_unmapped",
  336,   336, "100-200",                  "Sonstiges",       "other_unmapped",
  337,   337, "nach Absprache",           "Sonstiges",       "other_unmapped",
  338,   339, "gar nicht mehr seit 2020", "Bietet keine an", "mapped",
  340,   340, "nicht  mehr als 40 km",    "Bietet keine an", "mapped",
  NA,    NA,  "Nicht mehr als 50km",      "Bietet keine an", "mapped"
)
for (k in seq_len(nrow(planted_radius))) {
  of_block <- other_completers[24:25]
  if (!is.na(planted_radius$from[k])) {
    of_block <- sample_rows[planted_radius$from[k]:planted_radius$to[k]]
  }
  stressed_experts$firm_radius_other[of_block] <- planted_radius$text[k]
  stressed_experts$firm_radius_recoded[of_block] <- planted_radius$recoded[k]
  stressed_experts$firm_radius_recode_source[of_block] <- planted_radius$source[k]
  stressed_experts$service_area[of_block] <- NA
}
planted_education <- tribble(
  ~from, ~to, ~text,
  341,   350, "Dipl.-Ing. (FH)",
  351,   352, "Meisterbrief",
  353,   354, "Abitur"
)
for (k in seq_len(nrow(planted_education))) {
  of_block <- sample_rows[planted_education$from[k]:planted_education$to[k]]
  stressed_experts$dem_education_other[of_block] <- planted_education$text[k]
  stressed_experts$dem_education_recode_source[of_block] <- "other_unmapped"
}

# 3.9 A value and a recommendation that the script does not list; and blanks.
# Outside the sample, 10 completers with an arm hold a value that nobody of the
# sample holds, and recommend what the script does not list: section 10 of the
# script counts the sample only, so neither may show.
planted_values <- c("Solar thermal", "Brennstoffzelle")
stressed_experts$own_heating_group[sample_rows[355:365]] <- planted_values[1]
outside_the_sample <- other_completers[26:35]
stressed_experts$hp_course[outside_the_sample] <- 1
# levels(x) <- : the levels of a factor, here with one more
levels(stressed_vignettes$vig_rec) <- c(levels(stressed_vignettes$vig_rec),
                                        planted_values[2])
stressed_vignettes$vig_rec[
  vignette_expert_row %in% c(sample_rows[366:375], outside_the_sample) &
    stressed_vignettes$vig_num == 1
] <- planted_values[2]
# No answer on the employees and no price of gas
left_blank <- sample_rows[376:385]
stressed_experts$firm_employees[left_blank] <- NA
stressed_experts$firm_employees_clean[left_blank] <- NA
stressed_experts$price_gas[left_blank] <- NA
stressed_experts$price_gas_kwh[left_blank] <- NA
stressed_experts$price_gas_treatment[left_blank] <- "blank"

# 3.10 The cells of section 10 of the script, and the soft launch: the last
# experts of each arm, each block with its six answers by the number of the
# vignette. The fillers recommend every option of their arm once, so that the
# values of section 2 have 10 experts in every cell.
experts_of_block <- list(
  not_heard_fw = fw_tail[1:10],
  not_owner_fw = fw_tail[11:14],
  fillers_fw = fw_tail[15:24],
  not_heard_nofw = nofw_tail[1:12],
  fillers_nofw = nofw_tail[13:22]
)
answers_of_block <- list(
  not_heard_fw = c("Gasheizung", "Gasheizung", "Gasheizung", "Ölheizung",
                   "Ölheizung", "Ölheizung"),
  not_owner_fw = rep("Fernwärme", 6),
  fillers_fw = c("Wärmepumpe", "Pelletheizung", "Hybridheizung", "Gasheizung",
                 "Fernwärme", "Keine Empfehlung"),
  not_heard_nofw = rep("Pelletheizung", 6),
  fillers_nofw = c("Wärmepumpe", "Pelletheizung", "Hybridheizung", "Gasheizung",
                   "Ölheizung", "Keine Empfehlung")
)
for (block in names(experts_of_block)) {
  of_block <- vignette_expert_row %in% experts_of_block[[block]]
  stressed_vignettes$vig_rec[of_block] <-
    answers_of_block[[block]][stressed_vignettes$vig_num[of_block]]
}
not_heard <- c(experts_of_block$not_heard_fw, experts_of_block$not_heard_nofw)
stressed_experts$heard_carbon_price[not_heard] <- 0
stressed_experts$is_owner[experts_of_block$not_owner_fw] <- 0
# The soft launch: 12 experts of arm fw and 10 of arm nofw
stressed_experts$is_softlaunch[c(fw_tail[25:36], nofw_tail[23:32])] <- TRUE

# 3.11 Break-offs: 12 answered all six vignettes, 5 answered two
answered_six <- break_offs[1:12]
answered_two <- break_offs[13:17]
stressed_vignettes$vig_rec[vignette_expert_row %in% answered_six] <- "Wärmepumpe"
stressed_vignettes$vig_rec[vignette_expert_row %in% answered_two &
                             stressed_vignettes$vig_num <= 2] <- "Wärmepumpe"
stressed_experts$n_vignettes_answered[answered_six] <- 6L
stressed_experts$n_vignettes_answered[answered_two] <- 2L

# 4. What the file has to say --------------------------------------------------
# Written down before the script runs, from the planted cases alone.
# 4.1 Sections 0 to 9, and the two counts at the start of section 10
n_arm_fw <- sum(planted_sample & stressed_experts$arm %in% "fw")
n_arm_nofw <- sum(planted_sample & stressed_experts$arm %in% "nofw")
n_with_profession <- sum(stressed_experts$is_complete &
                           !is.na(stressed_experts$expert_group))
as_count <- function(n) {
  format(n, big.mark = ",")
}
all_sample <- as_count(n_sample)
expected_counts <- tribble(
  ~section, ~label, ~expected,
  "0.", "Started questionnaires (survey_main)", as_count(nrow(stressed_main)),
  "0.", "Persons (experts)", as_count(nrow(stressed_experts)),
  "0.", "Completed", as_count(sum(stressed_experts$is_complete)),
  "0.", "Completed, with a profession", as_count(n_with_profession),
  "0.", "The sample", all_sample,
  "0.", "  in arm fw", as_count(n_arm_fw),
  "0.", "  in arm nofw", as_count(n_arm_nofw),
  "1.", "Questionnaires answered in another arm than Q6a routes to (should be 0)", "12",
  "1.", "Questionnaires with answered vignettes and no answer to Q6a (should be 0)", "11",
  "1.", "Questionnaires answered in both arms", "10",
  "1.", "Experts of the sample without an arm (should be 0)", "11",
  "1.", "Experts of the sample without an answered vignette (should be 0)", "10",
  "1.", "Experts of the sample with one to five answered vignettes", "24",
  "1.", "Experts with an arm whose n_vignettes_answered is not their answered rows", "23",
  "1.", "  of them in the sample", "10",
  "1.", "Experts of the sample without six rows of vignettes (should be 0)", "10",
  "1.", "Experts of the sample without six different houses (should be 0)", "25",
  "2.", "Experts with an empty HVAC item of Q2, another item filled (should be 0)", "17",
  "2.", "  of them completed", "10",
  "2.", "Experts of the sample who are energy advisers by the text of Q2 alone", "11",
  "3.", "Experts of the sample who answered Q3", as_count(n_sample - 10),
  "3.", "  cut at the lower tail (should be 0)", "14",
  "3.", "    of them with 0 employees", "12",
  "3.", "  cut at the upper tail: a blank in log(1 + employees), so the arm's mean", "16",
  "3.", "Experts of the sample with 0 employees", "17",
  "4.", "gas: experts of the sample who gave a price", as_count(n_sample - 10),
  "4.", "gas:   of them not usable, so the price counts as not known", "12",
  "4.", "gas:     of them from 60 to 200, so perhaps cent per m3", "10",
  "4.", "gas:   usable, and below half the median of the usable prices", "0",
  "4.", "gas:   usable, and above twice the median of the usable prices", "3",
  "4.", "hpelec: experts of the sample who gave a price", all_sample,
  "4.", "hpelec:   of them not usable, so the price counts as not known", "4",
  "4.", "hpelec:   usable, and below half the median of the usable prices", "11",
  "4.", "hpelec:   usable, and above twice the median of the usable prices", "0",
  "4.", "dh: experts of the sample who gave a price", all_sample,
  "4.", "dh:   of them not usable, so the price counts as not known", "18",
  "4.", "dh:     of them from 100 to 400, so perhaps euro per MWh", "10",
  "4.", "dh:   usable, and below half the median of the usable prices", "0",
  "4.", "dh:   usable, and above twice the median of the usable prices", "12",
  "4.", "oil: experts of the sample who gave a price", all_sample,
  "4.", "oil:   of them not usable, so the price counts as not known", "10",
  "4.", "oil:   usable, and below half the median of the usable prices", "0",
  "4.", "oil:   usable, and above twice the median of the usable prices", "0",
  "4.", "pellet: experts of the sample who gave a price", all_sample,
  "4.", "pellet:   of them not usable, so the price counts as not known", "10",
  "4.", "pellet:     of them from 200 to 700, so perhaps euro per tonne", "10",
  "4.", "pellet:   usable, and below half the median of the usable prices", "0",
  "4.", "pellet:   usable, and above twice the median of the usable prices", "0",
  "5.", "Answered vignettes of the sample", as_count(6 * n_sample - 60 - 14 - 10),
  "5.", "  of them 'Keine Empfehlung'", "115",
  "5.", "  experts with at least one 'Keine Empfehlung'", "106",
  "5.", "  'Keine Empfehlung' with a text", "85",
  "5.", "  with a text that names two or more of the six technologies", "10",
  "5.", "  with a text that names exactly one of them", "65",
  "5.", "    Wärmepumpe", "12",
  "5.", "    Pelletheizung", "10",
  "5.", "    Hybridheizung", "10",
  "5.", "    Gasheizung", "12",
  "5.", "    Ölheizung", "10",
  "5.", "    Fernwärme", "11",
  "5.", "  with a text that names none of them", "10",
  "6.", "Experts of the sample who started more than once", "13",
  "6.", "Experts of the sample with an answered vignette in an attempt left out", "12",
  "6.", "  of them in the other arm", "11",
  "7.", "Experts of the sample without a federal state", "10",
  "7.", "Experts of the sample whose state is not the state of their district", "12",
  "7.", "Experts of the sample with a state from the postcode's first three digits", "10",
  "7.", "Experts of the sample with a postcode on the border between two states", "10",
  "8.", "Experts of the sample whose text of Q6 is read as 'offers no service'", "16",
  "8.", "  of them with 'nicht mehr' and a distance: perhaps a distance, not 'none'", "12",
  "8.", "Experts, in the sample or not, with 'nicht mehr' and a distance", "14",
  "8.", "Experts of the sample whose text of Q6 no rule maps: a blank service area", "13",
  "8.", "  of them with a distance above 100 km", "12",
  "8.", "Experts of the sample without a service area in the bands of the model", "29",
  "8.", "Experts of the sample whose text of Q22 no rule maps: a blank degree", "14",
  "8.", "  of them with a word of a degree or a vocational qualification", "12",
  "9.", "Experts of the sample from the soft launch", "22",
  "9.", "  in arm fw", "12",
  "9.", "  in arm nofw", "10",
  "9.", "Break-offs with a profession and a district who answered a vignette", "17",
  "9.", "  of them all six", "12",
  "10.", "Vignettes of the sample with a recommendation not listed (should be 0)", "10",
  "10.", "Experts of the sample with a value not listed (should be 0)", "11"
)

# 4.2 The cells of section 10. The values that section 2 gave to nobody: each is
# shown in both arms, with no expert in any cell unless one is planted.
other_values <- tribble(
  ~variable,               ~value,
  "expert_group",          "Chimney sweeps",
  "expert_group",          "Energy advisers",
  "education_group",       "University degree",
  "hp_course",             "1",
  "own_heating_group",     "Heat pump",
  "own_heating_group",     "Other renewable",
  "own_heating_group",     "Other or not stated",
  "is_owner",              "0",
  "service_area",          "Up to 20 km",
  "service_area",          "Up to 100 km or nationwide",
  "private_main_customer", "0",
  "heard_carbon_price",    "0"
)
options_nofw <- c("Wärmepumpe", "Pelletheizung", "Hybridheizung",
                  "Gas- oder Ölheizung", "Keine Empfehlung")
cell_lines <- bind_rows(
  tibble(arm = "fw",
         line = c("experts with this value", options_nofw, "Fernwärme")),
  tibble(arm = "nofw", line = c("experts with this value", options_nofw))
)
# A value that nobody of an arm holds: 0 experts with it, and 0 in every cell.
# The planted values, line by line where they differ from that: 11 advisers of
# arm fw who recommend the heat pump alone; 4 experts of arm fw who are not
# owners and recommend district heating alone; 10 experts of arm fw and 12 of
# arm nofw who have not heard of the carbon price and recommend the gas and the
# oil heating, or pellets, alone.
planted_cells <- tribble(
  ~arm,   ~variable,            ~value,            ~line,                     ~expected,
  "fw",   "expert_group",       "Energy advisers", "experts with this value", "11",
  "fw",   "expert_group",       "Energy advisers", "Wärmepumpe",              "11",
  "fw",   "is_owner",           "0",               "experts with this value", "4",
  "fw",   "is_owner",           "0",               "Fernwärme",               "4",
  "fw",   "heard_carbon_price", "0",               "experts with this value", "10",
  "fw",   "heard_carbon_price", "0",               "Gas- oder Ölheizung",     "10",
  "nofw", "heard_carbon_price", "0",               "experts with this value", "12",
  "nofw", "heard_carbon_price", "0",               "Pelletheizung",           "12"
)
# cross_join(): every row of the first table with every row of the second
expected_cells <- other_values %>%
  cross_join(cell_lines) %>%
  left_join(planted_cells, by = c("arm", "variable", "value", "line"),
            relationship = "one-to-one") %>%
  mutate(section = "10.",
         label = paste0(arm, " | ", variable, " = ", value, " | ", line),
         is_planted = !is.na(expected),
         expected = coalesce(expected, "0"))
# Every planted line is a line of the grid
stopifnot(sum(expected_cells$is_planted) == nrow(planted_cells))
# The cells: 20 values with 6 options in arm fw and 5 in arm nofw. Thin: every
# cell of the values above, without the three cells planted with 10 experts or
# more.
is_cell <- expected_cells$line != "experts with this value"
n_thin_planted <- sum(is_cell & as.numeric(expected_cells$expected) < MIN_N)
stopifnot(n_thin_planted == nrow(other_values) * (6 + 5) - 3)
cells_sentence <- paste0("   ", 20 * 6 + 20 * 5,
                         " cells (arm x value x option), ", n_thin_planted,
                         " of them with fewer than ", MIN_N, " experts.")

expected <- bind_rows(expected_counts,
                      expected_cells %>% select(section, label, expected))

# 5. The check script on the copy ----------------------------------------------
# The script reads its folders from config.R, so the copy is a synthetic run of
# its own, and the script is pointed to it for the time it runs. From then on,
# SECURE_DIR, CLEAN_DATA_DIR and OUTPUT_DIR are those of the copy, and the
# script's objects are in this session: nothing below reads the synthetic run
# again, or computes an expected value.
synthetic_dir <- SECURE_DIR
stressed_dir <- file.path(synthetic_dir, "check_cleaning_stressed")
stressed_clean_dir <- file.path(stressed_dir, basename(CLEAN_DATA_DIR))
dir.create(stressed_clean_dir, recursive = TRUE, showWarnings = FALSE)
saveRDS(stressed_main, file.path(stressed_clean_dir, "survey_main.rds"))
saveRDS(stressed_experts, file.path(stressed_clean_dir, "experts.rds"))
saveRDS(stressed_vignettes, file.path(stressed_clean_dir, "vignettes.rds"))
# The respondent IDs, kept under a name that the script does not use
planted_ids <- stressed_experts$resp_uid

# Sys.setenv(): sets an environment variable for this R session
Sys.setenv(EES_SYNTHETIC_DIR = stressed_dir)
source(file.path("R", "check_cleaning.R"), encoding = "UTF-8")
stopifnot(dirname(check_file) == file.path(stressed_dir, "output"))
printed <- readLines(check_file, encoding = "UTF-8")
Sys.setenv(EES_SYNTHETIC_DIR = synthetic_dir)

# 6. The counts of the file, by section and label ------------------------------
# A line of a count: three spaces, the label, spaces, and the count at its end.
count_pattern <- "^   (.*?) +([0-9][0-9,]*|could not be counted)$"

#' The counts of a summary: one row per line of a count, with its section
counts_of_file <- function(lines) {
  counts <- tibble()
  current_section <- NA_character_
  for (line in lines) {
    # str_match(): the parts of a text that the brackets of a pattern catch
    if (str_detect(line, "^-- ")) {
      current_section <- str_match(line, "^-- ([0-9]+\\.)")[, 2]
    }
    parts <- str_match(line, count_pattern)
    if (!is.na(parts[1, 1]) && !is.na(current_section)) {
      counts <- bind_rows(counts, tibble(section = current_section,
                                         label = parts[1, 2],
                                         printed = parts[1, 3]))
    }
  }
  counts
}
found <- counts_of_file(printed)

comparison <- expected %>%
  left_join(found, by = c("section", "label"), relationship = "one-to-one") %>%
  mutate(equal = !is.na(printed) & printed == expected)
# anti_join(): the rows of the first table without a match in the second
not_expected <- found %>%
  anti_join(expected, by = c("section", "label"))
# The label last and the lines wide, so that a row stays on one line
options(width = 200)
comparison_shown <- comparison %>%
  select(section, expected, printed, equal, label)
print(as.data.frame(comparison_shown), row.names = FALSE, right = FALSE)

# No planted text or value, and no respondent ID, is in the file. A text without
# a letter ("200", "100-200") cannot be told from a count or a band and is not
# looked for.
file_text <- paste(printed, collapse = "\n")
leaked_texts <- character(0)
for (text in c(planted_texts$text, planted_radius$text, planted_education$text,
               "Beratung", planted_values)) {
  # fixed(): the text as it is, not as a pattern
  if (!is.na(text) && str_detect(text, "[A-Za-z]") &&
      str_detect(file_text, fixed(text))) {
    leaked_texts <- c(leaked_texts, text)
  }
}
leaked_ids <- 0
for (id in planted_ids) {
  leaked_ids <- leaked_ids + str_detect(file_text, fixed(id))
}
# Nor the two extreme answers, with or without a separator of thousands; the
# price by its whole part, with which any number of decimals begins
extreme_forms <- c(as.character(largest_employees),
                   format(largest_employees, big.mark = ","),
                   as.character(floor(largest_price)),
                   format(floor(largest_price), big.mark = ","))
leaked_extremes <- character(0)
for (form in extreme_forms) {
  if (str_detect(file_text, fixed(form))) {
    leaked_extremes <- c(leaked_extremes, form)
  }
}
went_wrong <- "could not be shown|could not be counted|Warning:"

failures <- character(0)
if (!all(comparison$equal)) {
  failures <- c(failures, "a count differs from the planted cases")
}
if (nrow(not_expected) > 0) {
  failures <- c(failures, "the file holds a count that the test does not expect")
}
if (!cells_sentence %in% printed) {
  failures <- c(failures, "the number of cells or of thin cells differs")
}
if (length(leaked_texts) > 0) {
  failures <- c(failures, "a planted text or value is in the file")
}
if (leaked_ids > 0) {
  failures <- c(failures, "a respondent ID is in the file")
}
if (length(leaked_extremes) > 0) {
  failures <- c(failures, "a planted extreme answer is in the file")
}
if (any(str_detect(printed, went_wrong))) {
  failures <- c(failures, paste("a section failed, a count could not be made,",
                                "or a warning was printed"))
}
if (length(failures) > 0) {
  if (nrow(not_expected) > 0) {
    cat("Counts of the file that the test does not expect:\n")
    print(as.data.frame(not_expected), row.names = FALSE, right = FALSE)
  }
  cat("FAILED:", paste(failures, collapse = "; "), "\n")
  quit(status = 1)
}
cat("\nAll", nrow(expected), "counts as planted, and none unexpected;",
    sum(as.numeric(str_remove_all(comparison$printed, ",")) < MIN_N),
    "of them below", MIN_N, "and printed as they are\n")
