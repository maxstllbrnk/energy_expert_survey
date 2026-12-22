################################################################################
# test_pipeline.R — do the cleaning and the sample of the paper do what they say,
#                   on the cases planted in the synthetic data?
# Inputs : the cleaned data and the sample of a synthetic run
#          (R_paper/tests/simulate_data.R, R_paper/01_clean_data.R,
#          R_paper/02_define_sample.R)
# Outputs: one line per check in the log; files in
#          <synthetic folder>/test_pipeline/, and what 03, 04, 05 and 10 write in
#          the synthetic folder. Stops at the end if a check failed.
# Checks : the answered vignettes are counted from the final rows, also for the
#          expert who answered in both arms and for one whose only answer has a
#          text and no code; the model's term of the employees keeps the largest
#          answers and drops an impossible one; an answer to Q10a above
#          HOUSEHOLDS_MAX is a blank, one at it is kept; the state of the sample is that
#          of the NUTS 3 code; the sample is what its five conditions say, and
#          the last two act on a copy with an expert without an arm and one
#          without an answer; count_unread() counts the values that were not
#          read; the soft launch's "weiß nicht" at rank 1 of Q7 is a blank of
#          the main customers, which the models fill with the arm's share;
#          the coding keeps every column of the sample and puts the heating at
#          home "other or not stated" in the reference group; the band of
#          main_band turns a stated price just outside half or twice the
#          median into a blank, keeps one at the edges, does so for every
#          fuel's prices outside the band, and changes nothing else;
#          02_define_sample.R stops when the rule of 95% gives another verdict;
#          06_estimate_models.R stops at an empty cell of a characteristic,
#          counted in the groups of the models, and at an empty side of a 0/1
#          term with one coefficient for all options;
#          the rule of the prices that 04_validate_survey.R reads is the one the
#          cleaning applied; the scripts 03, 04, 05 and 10 run, each lists
#          exactly its exhibits and numbers, every listed exhibit has a file of
#          this run and records the state of the code, the deck shows them all,
#          the employees and the households advised are in the descriptive tables
#          as answered, with their median, the sample's side of tab_completers
#          equals tab_experts and the sample, and the expert part of 05 counts the
#          filled blanks of sample.rds; on
#          a copy with a vignette drawn twice and one skipped, the counters of
#          tab_draw show them and 05_model_free.R stops, the two tests of the
#          pairs reject the same six houses of one heat demand given to 60
#          experts of arm fw, only the test of levels shared more often rejects
#          six different houses of one heat demand given to each of 12 experts
#          of arm nofw, and a term of the balance test on all characteristics
#          that one expert alone has is left out and named, and the map weighted
#          by revenue leaves out a blank revenue; on a copy in which
#          one expert alone has a term asked before the vignettes,
#          04_validate_survey.R stops and names it, and only the test of levels
#          shared less often rejects six houses that split every attribute
#          evenly, given to each of 30 experts of arm nofw
################################################################################
# Run from the project root, in a session with CLAUDECODE=1 (the test runs 03,
# 04, 05 and 10_build_deck.R itself):
#   Rscript R_paper/tests/simulate_data.R
#   Rscript R_paper/01_clean_data.R
#   Rscript R_paper/02_define_sample.R
#   Rscript R_paper/tests/test_pipeline.R

source(file.path("R_paper", "setup.R"))
source(file.path("R_paper", "cleaning", "00_functions.R"), encoding = "UTF-8")
if (!USE_SYNTHETIC_DATA) {
  stop("R_paper/tests/test_pipeline.R runs on synthetic data only")
}
synthetic_dir <- SECURE_DIR
data_dir <- CLEAN_DATA_DIR

#' One line of the log, and whether the check passed
check <- function(label, passed) {
  passed <- isTRUE(passed)
  cat(sprintf("%-88s %s\n", label, if (passed) "PASS" else "FAIL"))
  passed
}
outcomes <- logical(0)

# 1. The data of the synthetic run ---------------------------------------------
test_main <- readRDS(file.path(data_dir, "survey_main.rds"))
test_long <- readRDS(file.path(data_dir, "vignettes_long.rds"))
test_experts <- readRDS(file.path(data_dir, "experts.rds"))
test_vignettes <- readRDS(file.path(data_dir, "vignettes.rds"))
test_sample <- readRDS(file.path(data_dir, "sample.rds"))
test_answers <- readRDS(file.path(data_dir, "answers.rds"))
test_reference <- readRDS(file.path(data_dir, "reference_values.rds"))
test_flow <- readRDS(file.path(REPORT_DIR, "sample_flow.rds"))

# 2. The answered vignettes, counted from the final rows -----------------------
# The simulator lowers the count of the raw stage by one for some experts with a
# "Keine Empfehlung", as on the real data, where the answer had a text and no
# code. experts.rds has the count of the rows.
# One expert answered in both arms and stays a person, as on the real data. The
# cleaning leaves their rows out of vignettes.rds and counts their answers from
# vignettes_long, in both arms (06_experts_vignettes.R, sections 15 and 16). So
# the rows of this one expert are taken from vignettes_long here: an exception
# by the flag of vignettes_long, for exactly that expert.
both_arms_uid <- unique(test_long$resp_uid[test_long$arm_conflict])
is_both_arms <- test_experts$resp_uid %in% both_arms_uid
outcomes <- c(outcomes, check(
  "Planted: one expert answered in both arms and stays a person, without an arm",
  length(both_arms_uid) == 1 && sum(is_both_arms) == 1 &&
    all(is.na(test_experts$arm[is_both_arms])) &&
    !any(test_vignettes$resp_uid %in% both_arms_uid)
))
rows_answered <- bind_rows(
  test_vignettes %>% select(resp_uid, vig_rec),
  test_long %>% filter(arm_conflict) %>% select(resp_uid, vig_rec)
) %>%
  group_by(resp_uid) %>%
  summarise(n_rows = sum(!is.na(vig_rec))) %>%
  ungroup()
counts <- test_experts %>%
  select(resp_uid, n_vignettes_answered, reached_vignettes) %>%
  left_join(rows_answered, by = "resp_uid", relationship = "one-to-one") %>%
  left_join(test_main %>% select(resp_uid, n_raw = n_vignettes_answered,
                                 reached_raw = reached_vignettes),
            by = "resp_uid", relationship = "one-to-one")
n_recounted <- sum(counts$n_raw < counts$n_rows)
outcomes <- c(outcomes, check(
  paste0("Planted: the raw stage's count is too low for some experts (", n_recounted,
         ")"),
  n_recounted > 0
))
# An expert whose only answers have a text and no code: the raw stage counts
# none, so they had not reached the vignettes there
turns_reached <- counts$n_raw == 0 & counts$n_rows > 0
outcomes <- c(outcomes, check(
  paste0("Planted: experts without a coded answer (", sum(turns_reached),
         "): reached_vignettes turns TRUE"),
  sum(turns_reached) > 0 && !any(counts$reached_raw[turns_reached]) &&
    all(counts$reached_vignettes[turns_reached])
))
outcomes <- c(outcomes, check(
  "n_vignettes_answered is the number of answered rows, for every expert",
  !anyNA(counts$n_rows) && all(counts$n_vignettes_answered == counts$n_rows)
))
outcomes <- c(outcomes, check(
  "reached_vignettes follows the count",
  all(counts$reached_vignettes == (counts$n_rows > 0))
))

# 3. The employees of the model's term -----------------------------------------
# firm_employees_valid: the answer as given, without the impossible ones;
# log_employees is built from it, so it keeps the answers in the tails that
# firm_employees_clean cuts
is_negative <- !is.na(test_experts$firm_employees) & test_experts$firm_employees < 0
in_tails <- !is.na(test_experts$firm_employees_valid) &
  is.na(test_experts$firm_employees_clean)
outcomes <- c(outcomes, check(
  paste0("Planted: a negative number of employees (", sum(is_negative),
         "), and answers in the tails (", sum(in_tails), ")"),
  sum(is_negative) > 0 && sum(in_tails) > 0
))
outcomes <- c(outcomes, check(
  "A negative number of employees is a blank in firm_employees_valid and the term",
  all(is.na(test_experts$firm_employees_valid[is_negative])) &&
    all(is.na(test_experts$log_employees[is_negative]))
))
is_possible <- !is.na(test_experts$firm_employees) & !is_negative
outcomes <- c(outcomes, check(
  "Every other answer is in firm_employees_valid as given",
  identical(test_experts$firm_employees_valid[is_possible],
            test_experts$firm_employees[is_possible]) &&
    all(is.na(test_experts$firm_employees_valid[!is_possible]))
))
outcomes <- c(outcomes, check(
  "log_employees is log(1 + employees), also in the tails that the cut removes",
  isTRUE(all.equal(test_experts$log_employees,
                   log(1 + test_experts$firm_employees_valid))) &&
    !anyNA(test_experts$log_employees[in_tails])
))

# 3b. The households advised (Q10a) in Model 2 --------------------------------
# (Max, 2026-12-14.) Q2 routed Q10a to the firms that ticked energy advice or
# chimney sweeping. The model's term is log(1 + households) of the advisers and
# sweeps who were asked, without the cut of the tails; an installer takes the
# arm's mean, which the profession's constants absorb, even where the installer
# ticked energy advice too and answered; an energy adviser whom Q2 did not route
# to Q10a (an engineering office, or "other" only) gets the dummy
# households_not_asked. The simulator plants each case (tests/simulate_data.R,
# section 5).
is_installer <- test_experts$expert_group %in% "HVAC installers"
is_adviser <- test_experts$expert_group %in% "Energy advisers"
is_sweep <- test_experts$expert_group %in% "Chimney sweeps"
is_routed <- test_experts$firm_cat_energyadvice %in% "Ja" |
  test_experts$firm_cat_chimney %in% "Ja"
installer_answered <- is_installer & !is.na(test_experts$adv_households)
adviser_unrouted <- is_adviser & !is_routed
households_tails <- !is.na(test_experts$adv_households_valid) &
  is.na(test_experts$adv_households_clean)
asked_blank <- (is_adviser | is_sweep) & is_routed &
  test_experts$is_complete & is.na(test_experts$adv_households)
# An answer above HOUSEHOLDS_MAX counts as not stated, one at it as stated (Max,
# 2026-12-18); the simulator plants two far above it and one at it
households_answered <- as.numeric(test_experts$adv_households)
above_bound <- coalesce(households_answered > HOUSEHOLDS_MAX, FALSE)
at_bound <- coalesce(households_answered == HOUSEHOLDS_MAX, FALSE)
outcomes <- c(outcomes, check(
  paste0("Planted: installers who answered Q10a (", sum(installer_answered),
         "), advisers not routed (", sum(adviser_unrouted), "), tails (",
         sum(households_tails), "), blanks of the asked (", sum(asked_blank),
         "), answers above the bound (", sum(above_bound), ") and at it (",
         sum(at_bound), ")"),
  sum(installer_answered) > 0 && sum(adviser_unrouted) > 0 &&
    sum(households_tails) > 0 && sum(asked_blank) > 0 &&
    sum(above_bound) > 0 && sum(at_bound) > 0
))
has_households_answer <- !is.na(test_experts$adv_households)
kept_answer <- has_households_answer & !above_bound
outcomes <- c(outcomes, check(
  paste0("adv_households_valid is every answer to Q10a up to ", HOUSEHOLDS_MAX,
         " as given, the tails included, and a blank above it"),
  isTRUE(all.equal(test_experts$adv_households_valid[kept_answer],
                   households_answered[kept_answer],
                   check.attributes = FALSE)) &&
    all(is.na(test_experts$adv_households_valid[!kept_answer])) &&
    all(test_experts$adv_households_valid[at_bound] == HOUSEHOLDS_MAX)
))
outcomes <- c(outcomes, check(
  "log_households is a blank for every installer, those who answered Q10a included",
  all(is.na(test_experts$log_households[is_installer]))
))
is_asked_answer <- (is_adviser | is_sweep) & is_routed
outcomes <- c(outcomes, check(
  "log_households is log(1 + households) for the advisers and sweeps asked, tails too",
  isTRUE(all.equal(test_experts$log_households[is_asked_answer],
                   log(1 + test_experts$adv_households_valid[is_asked_answer]))) &&
    !anyNA(test_experts$log_households[is_asked_answer & households_tails])
))
above_asked <- is_asked_answer & above_bound
outcomes <- c(outcomes, check(
  paste0("log_households is a blank for the advisers and sweeps asked who answered",
         " above ", HOUSEHOLDS_MAX, " (", sum(above_asked), "), filled like any blank"),
  sum(above_asked) > 0 && all(is.na(test_experts$log_households[above_asked]))
))
outcomes <- c(outcomes, check(
  "households_not_asked: 1 for the advisers not routed, 0 for the others, else a blank",
  all(test_experts$households_not_asked[adviser_unrouted] == 1) &&
    all(test_experts$households_not_asked[is_adviser & is_routed] == 0) &&
    all(is.na(test_experts$households_not_asked[!is_adviser]))
))
# The coding of the models, in each arm: the blank of an installer, of an adviser
# not asked and of an expert asked who left it blank takes the mean of the arm's
# experts in the sample who answered; the term is centred at the mean over both
# arms; the models' dummy is 0 for everyone but the advisers not asked.
households_coded <- logical(0)
for (arm_code in ARMS) {
  arm_sample <- test_sample[as.character(test_sample$arm) == arm_code, ]
  arm_coded <- code_characteristics(arm_sample, test_reference, arm_code)
  arm_mean <- mean(arm_sample$log_households, na.rm = TRUE)
  centre <- test_reference$covariates$log_households$mean
  is_blank <- is.na(arm_sample$log_households)
  households_coded[arm_code] <-
    isTRUE(all.equal(test_reference$arm_values[[arm_code]]$log_households, arm_mean)) &&
    isTRUE(all.equal(arm_coded$log_households_c[is_blank], rep(arm_mean - centre, sum(is_blank)))) &&
    isTRUE(all.equal(arm_coded$log_households_c[!is_blank],
                     arm_sample$log_households[!is_blank] - centre)) &&
    all(arm_coded$adviser_not_asked == coalesce(arm_sample$households_not_asked, 0)) &&
    any(arm_coded$adviser_not_asked == 1) &&
    any(is_blank & arm_sample$expert_group %in% "HVAC installers") &&
    any(is_blank & (arm_sample$expert_group %in% "Chimney sweeps" |
                      arm_sample$households_not_asked %in% 0))
}
outcomes <- c(outcomes, check(
  "The models fill each blank of the households with the arm's mean, in both arms",
  all(households_coded)
))
outcomes <- c(outcomes, check(
  "The households are centred at the mean of the sample's experts who answered",
  isTRUE(all.equal(test_reference$covariates$log_households$mean,
                   mean(test_sample$log_households, na.rm = TRUE)))
))
# The stop of step 06 where an expert answered Q10a whom Q2 did not route to it:
# a copy of the raw stage's data in which one adviser not routed answers. Step 06
# stops at section 13, before it reads BAFA's files and the census, so the copy
# needs only the two files of the raw stage. setup.R reads the folders of the
# copy, as 01_clean_data.R would, and is read again afterwards, as the next
# sections read the folders of the synthetic run.
stressed_dir <- file.path(synthetic_dir, "test_pipeline", "households_routing")
stressed_data_dir <- file.path(stressed_dir, PAPER_FOLDER, "data")
unlink(stressed_dir, recursive = TRUE)
dir.create(stressed_data_dir, recursive = TRUE)
unrouted_uid <- test_experts$resp_uid[adviser_unrouted & test_experts$is_complete][1]
stressed_main <- test_main
stressed_main$adv_households[stressed_main$resp_uid == unrouted_uid] <- 30
saveRDS(stressed_main, file.path(stressed_data_dir, "survey_main.rds"))
saveRDS(test_long, file.path(stressed_data_dir, "vignettes_long.rds"))
Sys.setenv(EES_SYNTHETIC_DIR = stressed_dir)
stop_message <- tryCatch({
  source(file.path("R_paper", "setup.R"))
  cleaning_env <- new.env()
  source(file.path("R_paper", "cleaning", "00_preferences.R"), encoding = "UTF-8",
         local = cleaning_env)
  source(file.path("R_paper", "cleaning", "06_experts_vignettes.R"), encoding = "UTF-8",
         local = cleaning_env)
  "no stop"
}, error = function(e) conditionMessage(e))
Sys.setenv(EES_SYNTHETIC_DIR = synthetic_dir)
source(file.path("R_paper", "setup.R"))
outcomes <- c(outcomes, check(
  "Step 06 stops where an expert answered Q10a whom Q2 did not route to it",
  sum(stressed_main$resp_uid == unrouted_uid) >= 1 &&
    grepl("did not route", stop_message, fixed = TRUE) &&
    !file.exists(file.path(stressed_data_dir, "experts.rds"))
))

# 4. The sample ----------------------------------------------------------------
answered_of_sample <- test_vignettes %>%
  filter(!is.na(vig_rec)) %>%
  count(resp_uid, name = "n_rows")
expected_sample <- test_experts %>%
  filter(is_complete, !is.na(expert_group), !is.na(nuts3), !is.na(arm),
         resp_uid %in% answered_of_sample$resp_uid)
outcomes <- c(outcomes, check(
  "sample.rds: the completers with a profession, a district, an arm and an answer",
  setequal(test_sample$resp_uid, expected_sample$resp_uid) &&
    nrow(test_sample) == nrow(expected_sample)
))
outcomes <- c(outcomes, check(
  "The last line of the sample flow is the size of the sample",
  test_flow$flow$n[nrow(test_flow$flow)] == nrow(test_sample) &&
    test_reference$n_experts == nrow(test_sample)
))
expected_answers <- test_vignettes %>%
  filter(resp_uid %in% test_sample$resp_uid, !is.na(vig_rec))
outcomes <- c(outcomes, check(
  "answers.rds: every answered vignette of the sample, and no other row",
  nrow(test_answers) == nrow(expected_answers) &&
    setequal(paste(test_answers$resp_uid, test_answers$vig_num),
             paste(expected_answers$resp_uid, expected_answers$vig_num))
))
is_gas_or_oil <- test_answers$vig_rec %in% c("Gasheizung", "Ölheizung")
outcomes <- c(outcomes, check(
  "answers.rds: the gas and the oil heating are one option, the others their own",
  all(test_answers$option[is_gas_or_oil] == "Gas- oder Ölheizung") &&
    all(test_answers$option[!is_gas_or_oil] ==
          as.character(test_answers$vig_rec[!is_gas_or_oil]))
))
hash_matches <- logical(0)
for (arm_name in ARMS) {
  experts_of_arm <- as.character(test_sample$resp_uid[test_sample$arm == arm_name])
  hash_matches[arm_name] <- identical(
    rlang::hash(sort(experts_of_arm, method = "radix")),
    test_reference$sample_hash[[arm_name]]
  )
}
outcomes <- c(outcomes, check(
  "reference_values.rds carries the short code of each arm's experts",
  all(hash_matches)
))

# 5. The state of the sample, read off the NUTS 3 code -------------------------
# The simulator gives some experts another state in the lookup of postcodes than
# their NUTS 3 code names
state_of_code <- names(BUNDESLAND_NUTS1)[
  match(str_sub(test_sample$nuts3, 1, 3), BUNDESLAND_NUTS1)
]
moved <- is.na(test_sample$bundesland_lookup) |
  as.character(test_sample$bundesland_lookup) != state_of_code
outcomes <- c(outcomes, check(
  paste0("Planted: experts whose two lookups disagree (", sum(moved), ")"),
  sum(moved) > 0
))
outcomes <- c(outcomes, check(
  "The state of every expert of the sample is that of the NUTS 3 code",
  identical(as.character(test_sample$bundesland), state_of_code)
))
outcomes <- c(outcomes, check(
  "The sample flow counts the experts whose state moved",
  test_flow$n_state_moved == sum(moved)
))
kept_in_experts <- test_experts %>%
  filter(resp_uid %in% test_sample$resp_uid[moved]) %>%
  arrange(resp_uid)
outcomes <- c(outcomes, check(
  "experts.rds keeps the state of the lookup, for the response rates",
  identical(as.character(kept_in_experts$bundesland),
            as.character(test_sample$bundesland_lookup[moved]))
))

# 6. count_unread(): the values the raw stage could not read -------------------
# The raw stage does not run on synthetic data, so its count is tested on columns
# made up here: a text that is no number, a blank, a text of spaces, a factor,
# and codes of which the labels know two ("-oth-" and "A9" get no label)
as_typed <- tibble(
  a_number = c("12", "abc", "", NA, " 7 ", "   "),
  a_factor = factor(c("1", "x", NA, "2", "y", "3")),
  a_date = c("2026-01-01", "soon", NA, "", "2026-03-01", "2026-13-01"),
  a_label = c("A1", "-oth-", "", NA, "A2", "A9")
)
as_read <- tibble(
  a_number = c(12, NA, NA, NA, 7, NA),
  a_factor = c(1, NA, NA, 2, NA, 3),
  a_date = as.Date(c("2026-01-01", NA, NA, NA, "2026-03-01", NA)),
  a_label = factor(as_typed$a_label, levels = c("A1", "A2"), labels = c("yes", "no"))
)
unread <- bind_rows(
  count_unread(as_typed, as_read, c("a_number", "a_factor"), "number"),
  count_unread(as_typed, as_read, "a_date", "date"),
  count_unread(as_typed, as_read, "a_label", "label")
)
outcomes <- c(outcomes, check(
  "count_unread(): answered 3, 5, 4 and 4; not read 1, 2, 2 and 2",
  identical(unread$variable, c("a_number", "a_factor", "a_date", "a_label")) &&
    identical(as.numeric(unread$answered), c(3, 5, 4, 4)) &&
    identical(as.numeric(unread$unread), c(1, 2, 2, 2)) &&
    identical(unread$kind, c("number", "number", "date", "label"))
))

# 7. The soft launch's "weiß nicht" at rank 1 of Q7 ----------------------------
# Q7 of the soft-launch wave 334335 had the option "weiß nicht", which the labels
# of ranks 1 to 5 do not know: the raw stage makes it NA there and counts it among
# the unread labels (02_read_stack.R), as section 6 shows on codes without a
# label, since the raw stage does not run on synthetic data. The simulator plants
# the case as the raw stage writes it: one completer of that wave with a blank
# rank 1 and an answer in rank 2 (most likely the one unread label of cust_rank1
# on the real data, 2026-12-04). The cleaning reads it as a blank of
# private_main_customer, not as "another group first" from rank 2, and the models
# fill that blank with the arm's share, as any other blank of Q7: their term,
# another group than the private households first (Max, 2026-12-06), is 1 less
# that share.
is_weiss_nicht <- is.na(test_main$cust_rank1) & !is.na(test_main$cust_rank2)
weiss_nicht_uid <- test_main$resp_uid[is_weiss_nicht]
outcomes <- c(outcomes, check(
  "Planted: a completer of wave 334335 of the sample, rank 1 of Q7 blank, rank 2 answered",
  length(weiss_nicht_uid) == 1 &&
    all(as.character(test_main$wave[is_weiss_nicht]) == "334335") &&
    all(test_main$is_complete[is_weiss_nicht]) &&
    all(weiss_nicht_uid %in% test_sample$resp_uid)
))
weiss_nicht_expert <- test_experts %>%
  filter(resp_uid %in% weiss_nicht_uid)
outcomes <- c(outcomes, check(
  "experts.rds: private_main_customer is a blank there, not read from rank 2",
  nrow(weiss_nicht_expert) == 1 && is.na(weiss_nicht_expert$private_main_customer)
))
weiss_nicht_sample <- test_sample %>%
  filter(resp_uid %in% weiss_nicht_uid)
weiss_nicht_arm <- as.character(weiss_nicht_sample$arm)
weiss_nicht_coded <- code_characteristics(weiss_nicht_sample, test_reference,
                                          weiss_nicht_arm)
outcomes <- c(outcomes, check(
  "The models fill that blank with the arm's share (code_characteristics())",
  nrow(weiss_nicht_coded) == 1 &&
    isTRUE(all.equal(
      weiss_nicht_coded$other_main_customer,
      1 - test_reference$arm_values[[weiss_nicht_arm]]$private_main_customer
    ))
))
# The coding adds its terms as columns of their own and leaves every column of
# the sample as it is (r-reviewer, agreed by Max, 2026-12-04), the answers of
# the owner and of the main customers included, so that their blanks stay
# blanks; and the models count "other or not stated" with the conventional
# heating at home, their reference (Max, 2026-12-06)
columns_kept <- logical(0)
heating_grouped <- logical(0)
for (arm_code in ARMS) {
  arm_sample <- test_sample[as.character(test_sample$arm) == arm_code, ]
  arm_coded <- code_characteristics(arm_sample, test_reference, arm_code)
  columns_kept[arm_code] <- identical(arm_coded[names(arm_sample)], arm_sample)
  is_other <- arm_coded$own_heating_group == "Other or not stated"
  is_conventional <- arm_coded$own_heating_group == "Conventional"
  heating_grouped[arm_code] <- sum(is_other) > 0 &&
    all(arm_coded$own_heat_pump[is_other | is_conventional] == 0) &&
    all(arm_coded$own_renewable[is_other | is_conventional] == 0) &&
    length(unique(arm_coded$own_heating_model[is_other | is_conventional])) == 1 &&
    !"own_other_heating" %in% names(arm_coded)
}
outcomes <- c(outcomes, check(
  "code_characteristics() keeps every column of the sample as it is, in both arms",
  all(columns_kept)
))
outcomes <- c(outcomes, check(
  "The heating at home 'other or not stated' is in the reference group of the models",
  all(heating_grouped)
))
# The band of main_band (Max, 2026-12-06, decisions of 3 December, 17.6 (iv)):
# a stated price below half or above twice the cleaning's median of its fuel
# counts as not stated. On a copy of arm fw, four experts with a stated gas
# price get a price just below half, just above twice, exactly half and
# exactly twice the median: the first two become blanks, with the dummy and the
# fill of a blank price, the two at the edges stay stated, and every other
# column, the answer column of the price included, is as without the band.
# The run's own file, kept for the copies of section 10, as each run of 06
# there sources setup.R again with the copy's folders
run_price_rule_file <- file.path(REPORT_DIR, "price_rule.rds")
price_rule <- readRDS(run_price_rule_file)$rule
test_band <- list(factor = PRICE_BAND,
                  median = setNames(price_rule$median, price_rule$fuel))
band_sample <- test_sample[as.character(test_sample$arm) == "fw", ]
gas_median <- test_band$median[["gas"]]
planted_rows <- which(!is.na(band_sample$price_gas_kwh))[1:4]
band_sample$price_gas_kwh[planted_rows] <- c(0.99 * gas_median / PRICE_BAND,
                                             1.01 * gas_median * PRICE_BAND,
                                             gas_median / PRICE_BAND,
                                             gas_median * PRICE_BAND)
coded_without_band <- code_characteristics(band_sample, test_reference, "fw")
coded_with_band <- code_characteristics(band_sample, test_reference, "fw", band = test_band)
# Each fuel's prices outside the band, counted here (the synthetic data hold
# some of other fuels too); for gas, exactly the two planted
fuel_columns <- c(paste0("price_", ARM_FUELS[["fw"]], "_na"),
                  paste0("log_price_", ARM_FUELS[["fw"]]))
other_columns <- setdiff(names(coded_without_band), fuel_columns)
band_by_fuel <- logical(0)
outside_count <- c()
for (fuel in ARM_FUELS[["fw"]]) {
  price <- band_sample[[paste0("price_", fuel, "_kwh")]]
  is_outside <- !is.na(price) & (price < test_band$median[[fuel]] / PRICE_BAND |
                                   price > test_band$median[[fuel]] * PRICE_BAND)
  na_column <- paste0("price_", fuel, "_na")
  log_column <- paste0("log_price_", fuel)
  outside_count[fuel] <- sum(is_outside)
  band_by_fuel[fuel] <- all(coded_with_band[[na_column]][is_outside] == 1) &&
    all(coded_with_band[[log_column]][is_outside] == 0) &&
    all(coded_without_band[[na_column]][is_outside] == 0) &&
    identical(coded_with_band[[na_column]][!is_outside],
              coded_without_band[[na_column]][!is_outside]) &&
    identical(coded_with_band[[log_column]][!is_outside],
              coded_without_band[[log_column]][!is_outside])
  if (fuel == "gas") {
    band_by_fuel[fuel] <- band_by_fuel[fuel] &&
      identical(which(is_outside), planted_rows[1:2])
  }
}
outcomes <- c(outcomes, check(
  paste0("The band: a gas price just outside half or twice the median counts as not ",
         "stated, one at the edges stays, and so for every fuel; nothing else changes (",
         paste(names(outside_count), outside_count, sep = " ", collapse = ", "), ")"),
  all(band_by_fuel) && all(coded_with_band$price_gas_na[planted_rows[3:4]] == 0) &&
    identical(coded_with_band[other_columns], coded_without_band[other_columns])
))

# 8. The stop of the rule of 95% -----------------------------------------------
# A copy of the cleaned data in which one in eight completers of the arm without
# district heating left Q7 blank: Q7 then fails the rule in that arm, which is
# another verdict than the list of the protocol, and 02_define_sample.R stops.
# Sys.setenv(): sets an environment variable for this R session; config.R reads
# the folder of the synthetic data from it. local = new.env(): the objects of
# the script stay out of this test.
stressed_dir <- file.path(synthetic_dir, "test_pipeline", "rule_of_95")
stressed_data_dir <- file.path(stressed_dir, PAPER_FOLDER, "data")
unlink(stressed_dir, recursive = TRUE)
dir.create(stressed_data_dir, recursive = TRUE)
saveRDS(test_main, file.path(stressed_data_dir, "survey_main.rds"))
saveRDS(test_vignettes, file.path(stressed_data_dir, "vignettes.rds"))
stressed_experts <- test_experts
completers_nofw <- which(stressed_experts$is_complete & stressed_experts$arm %in% "nofw")
stressed_experts$private_main_customer[
  completers_nofw[seq_along(completers_nofw) %% 8 == 3]
] <- NA
saveRDS(stressed_experts, file.path(stressed_data_dir, "experts.rds"))
Sys.setenv(EES_SYNTHETIC_DIR = stressed_dir)
stop_message <- tryCatch({
  source(file.path("R_paper", "02_define_sample.R"), encoding = "UTF-8",
         local = new.env())
  "no stop"
}, error = function(e) conditionMessage(e))
Sys.setenv(EES_SYNTHETIC_DIR = synthetic_dir)
outcomes <- c(outcomes, check(
  "02_define_sample.R stops when Q7 fails the rule of 95%, and names it",
  grepl("another verdict", stop_message, fixed = TRUE) &&
    grepl("main_customers", stop_message, fixed = TRUE)
))
outcomes <- c(outcomes, check(
  "It stops before it writes a sample",
  !file.exists(file.path(stressed_data_dir, "sample.rds"))
))

# 9. The last two conditions of the sample -------------------------------------
# The questionnaire required an arm and the answers, so the two conditions lose
# hardly anybody, and a condition that never acts cannot be seen to work. A copy
# of the cleaned data in which one expert of the sample has no arm and another
# has no answered vignette: 02_define_sample.R loses one more at each of the two
# steps, and neither expert is in sample.rds.
stressed_dir <- file.path(synthetic_dir, "test_pipeline", "sample_conditions")
stressed_data_dir <- file.path(stressed_dir, PAPER_FOLDER, "data")
unlink(stressed_dir, recursive = TRUE)
dir.create(stressed_data_dir, recursive = TRUE)
saveRDS(test_main, file.path(stressed_data_dir, "survey_main.rds"))
sample_fw <- test_sample$resp_uid[test_sample$arm == "fw"]
without_arm_uid <- sample_fw[1]
without_answer_uid <- sample_fw[2]
stressed_experts <- test_experts
stressed_experts$arm[stressed_experts$resp_uid == without_arm_uid] <- NA
saveRDS(stressed_experts, file.path(stressed_data_dir, "experts.rds"))
stressed_vignettes <- test_vignettes
stressed_vignettes$vig_rec[stressed_vignettes$resp_uid == without_answer_uid] <- NA
saveRDS(stressed_vignettes, file.path(stressed_data_dir, "vignettes.rds"))
Sys.setenv(EES_SYNTHETIC_DIR = stressed_dir)
stop_message <- tryCatch({
  source(file.path("R_paper", "02_define_sample.R"), encoding = "UTF-8",
         local = new.env())
  "no stop"
}, error = function(e) conditionMessage(e))
Sys.setenv(EES_SYNTHETIC_DIR = synthetic_dir)
stressed_flow_file <- file.path(stressed_dir, PAPER_FOLDER, "cleaning", "sample_flow.rds")
stressed_sample_file <- file.path(stressed_data_dir, "sample.rds")
outcomes <- c(outcomes, check(
  "02_define_sample.R runs on a copy with an expert without an arm, one without an answer",
  stop_message == "no stop" && file.exists(stressed_flow_file) &&
    file.exists(stressed_sample_file)
))
if (file.exists(stressed_flow_file) && file.exists(stressed_sample_file)) {
  # The losses of each step, by its name, on the plain data and on the copy
  plain_lost <- setNames(test_flow$flow$lost, test_flow$flow$step)
  stressed_flow <- readRDS(stressed_flow_file)$flow
  stressed_lost <- setNames(stressed_flow$lost, stressed_flow$step)
  stressed_sample <- readRDS(stressed_sample_file)
  arm_step <- "With an arm of the experiment"
  answer_step <- "With an answered vignette: the sample"
  outcomes <- c(outcomes, check(
    "The sample flow loses one more at the arm, and one more at the answered vignette",
    stressed_lost[[arm_step]] == plain_lost[[arm_step]] + 1 &&
      stressed_lost[[answer_step]] == plain_lost[[answer_step]] + 1
  ))
  outcomes <- c(outcomes, check(
    "Neither expert is in sample.rds, and every other expert of the sample is",
    setequal(stressed_sample$resp_uid,
             setdiff(test_sample$resp_uid, c(without_arm_uid, without_answer_uid))) &&
      nrow(stressed_sample) == nrow(test_sample) - 2
  ))
}

# 10. The stop at an empty cell ------------------------------------------------
# A copy of the sample in which no expert of arm nofw with another renewable
# heating at home ever recommends the pellet heating: 06_estimate_models.R
# counts the cell before it estimates, stops and names it. In the same copy, no
# expert of arm nofw with the heating at home "other or not stated" ever gives
# no recommendation: as the models count them with the conventional heating
# (Max, 2026-12-06), that is no empty cell, and the run names only the first.
stressed_dir <- file.path(synthetic_dir, "test_pipeline", "empty_cell")
stressed_data_dir <- file.path(stressed_dir, PAPER_FOLDER, "data")
unlink(stressed_dir, recursive = TRUE)
dir.create(stressed_data_dir, recursive = TRUE)
saveRDS(test_sample, file.path(stressed_data_dir, "sample.rds"))
saveRDS(test_reference, file.path(stressed_data_dir, "reference_values.rds"))
# 06 reads the cleaning's median of each price, for main_band (17.6 (iv)),
# before it counts the cells
dir.create(file.path(stressed_dir, PAPER_FOLDER, "cleaning"), recursive = TRUE)
stopifnot(file.copy(run_price_rule_file,
                    file.path(stressed_dir, PAPER_FOLDER, "cleaning", "price_rule.rds")))
with_renewable <-test_sample$resp_uid[test_sample$arm == "nofw" &
                                         test_sample$own_heating_group ==
                                           "Other renewable"]
stressed_answers <- test_answers
emptied <- stressed_answers$resp_uid %in% with_renewable &
  stressed_answers$option == "Pelletheizung"
stressed_answers$option[emptied] <- "Wärmepumpe"
with_other <- test_sample$resp_uid[test_sample$arm == "nofw" &
                                     test_sample$own_heating_group ==
                                       "Other or not stated"]
emptied_other <- stressed_answers$resp_uid %in% with_other &
  stressed_answers$option == "Keine Empfehlung"
stressed_answers$option[emptied_other] <- "Wärmepumpe"
saveRDS(stressed_answers, file.path(stressed_data_dir, "answers.rds"))
outcomes <- c(outcomes, check(
  paste0("Planted: experts with another renewable heating (", length(with_renewable),
         "), their pellet recommendations taken away (", sum(emptied), ")"),
  length(with_renewable) > 0 && sum(emptied) > 0
))
outcomes <- c(outcomes, check(
  paste0("Planted: experts with the heating at home 'other or not stated' (",
         length(with_other), "), their answers of no recommendation taken away (",
         sum(emptied_other), ")"),
  length(with_other) > 0 && sum(emptied_other) > 0
))
Sys.setenv(EES_SYNTHETIC_DIR = stressed_dir, EES_ARM = "nofw")
stop_message <- tryCatch({
  source(file.path("R_paper", "06_estimate_models.R"), encoding = "UTF-8",
         local = new.env())
  "no stop"
}, error = function(e) conditionMessage(e))
Sys.setenv(EES_SYNTHETIC_DIR = synthetic_dir)
# Sys.unsetenv(): removes an environment variable
Sys.unsetenv("EES_ARM")
outcomes <- c(outcomes, check(
  "06_estimate_models.R stops at the empty cell, and names it",
  grepl("heating_at_home = Other renewable x Pelletheizung", stop_message,
        fixed = TRUE)
))
stressed_cells <- readRDS(file.path(stressed_dir, PAPER_FOLDER, "models", "nofw",
                                    "cells.rds"))
outcomes <- c(outcomes, check(
  "cells.rds of that run has exactly one empty cell",
  sum(stressed_cells$experts_choosing == 0) == 1
))
heating_cells <- stressed_cells %>%
  filter(characteristic == "heating_at_home") %>%
  distinct(value, term)
outcomes <- c(outcomes, check(
  "cells.rds counts the heating at home in the three groups of the models, one base",
  setequal(heating_cells$value, unique(OWN_HEATING_MODEL_GROUP)) &&
    nrow(heating_cells) == 3 &&
    identical(heating_cells$value[is.na(heating_cells$term)],
              OWN_HEATING_MODEL_GROUP[["Other or not stated"]])
))
outcomes <- c(outcomes, check(
  "It stops before any model is estimated",
  length(list.dirs(file.path(stressed_dir, PAPER_FOLDER, "models", "nofw"),
                   recursive = FALSE)) == 0
))
# A second copy, for a 0/1 term with one coefficient for all options: every
# expert of arm nofw states a price of heat pump electricity but one, who never
# recommends the heat pump or the hybrid heating, the two options that this
# price enters. fit_mixed_logit() cannot see this, as the dummy enters two
# options; 06_estimate_models.R counts the two sides of the term before it
# estimates, stops and names the empty side.
generic_dir <- file.path(synthetic_dir, "test_pipeline", "empty_generic_cell")
generic_data_dir <- file.path(generic_dir, PAPER_FOLDER, "data")
unlink(generic_dir, recursive = TRUE)
dir.create(generic_data_dir, recursive = TRUE)
saveRDS(test_reference, file.path(generic_data_dir, "reference_values.rds"))
dir.create(file.path(generic_dir, PAPER_FOLDER, "cleaning"), recursive = TRUE)
stopifnot(file.copy(run_price_rule_file,
                    file.path(generic_dir, PAPER_FOLDER, "cleaning", "price_rule.rds")))
nofw_six_uids <- sort(as.character(
  test_sample$resp_uid[test_sample$arm == "nofw" & test_sample$n_answered == N_VIGNETTES]
))
blank_uid <- nofw_six_uids[1]
generic_sample <- test_sample
in_nofw <- generic_sample$arm == "nofw"
stated_prices <- generic_sample$price_hpelec_kwh[in_nofw &
                                                   !is.na(generic_sample$price_hpelec_kwh)]
generic_sample$price_hpelec_kwh[in_nofw & is.na(generic_sample$price_hpelec_kwh)] <-
  median(stated_prices)
generic_sample$price_hpelec_kwh[generic_sample$resp_uid == blank_uid] <- NA
saveRDS(generic_sample, file.path(generic_data_dir, "sample.rds"))
generic_answers <- test_answers
of_blank <- generic_answers$resp_uid == blank_uid
generic_answers$vig_rec[of_blank] <- "Gasheizung"
generic_answers$option[of_blank] <- "Gas- oder Ölheizung"
saveRDS(generic_answers, file.path(generic_data_dir, "answers.rds"))
outcomes <- c(outcomes, check(
  paste0("Planted: one expert of arm nofw alone without a price of electricity, ",
         "who recommends only the gas heating (", sum(of_blank), " answers)"),
  sum(is.na(generic_sample$price_hpelec_kwh[in_nofw])) == 1 && sum(of_blank) > 0
))
Sys.setenv(EES_SYNTHETIC_DIR = generic_dir, EES_ARM = "nofw")
generic_message <- tryCatch({
  source(file.path("R_paper", "06_estimate_models.R"), encoding = "UTF-8",
         local = new.env())
  "no stop"
}, error = function(e) conditionMessage(e))
Sys.setenv(EES_SYNTHETIC_DIR = synthetic_dir)
Sys.unsetenv("EES_ARM")
outcomes <- c(outcomes, check(
  "06_estimate_models.R stops at the empty side of a term with one coefficient, and names it",
  grepl("hpelec_price_na = 1 x its options", generic_message, fixed = TRUE)
))
generic_cells <- readRDS(file.path(generic_dir, PAPER_FOLDER, "models", "nofw", "cells.rds"))
outcomes <- c(outcomes, check(
  "cells.rds of that run has exactly one empty cell, and no model was estimated",
  sum(generic_cells$experts_choosing == 0) == 1 &&
    length(list.dirs(file.path(generic_dir, PAPER_FOLDER, "models", "nofw"),
                     recursive = FALSE)) == 0
))

# 11. The exhibits and the deck ------------------------------------------------
# The paths of this session again, as the three stressed runs changed them
source(file.path("R_paper", "setup.R"))
# The rule of the prices, which 01_clean_data.R saves for 04_validate_survey.R,
# is the rule that the cleaning applied: one row per fuel, its median between
# its two bounds, and every price the cleaning kept within them
price_rule <- readRDS(file.path(REPORT_DIR, "price_rule.rds"))$rule
kept_within <- logical(0)
for (k in seq_len(nrow(price_rule))) {
  kept <- test_experts[[paste0("price_", price_rule$fuel[k], "_kwh")]]
  kept <- kept[!is.na(kept)]
  kept_within[k] <- length(kept) > 0 && all(kept >= price_rule$lower[k] &
                                             kept <= price_rule$upper[k])
}
outcomes <- c(outcomes, check(
  "price_rule.rds: five fuels, each median between its bounds, every kept price within",
  nrow(price_rule) == 5 && anyDuplicated(price_rule$fuel) == 0 &&
    all(price_rule$lower < price_rule$median & price_rule$median < price_rule$upper) &&
    all(kept_within)
))

# The scripts of the exhibits and the deck on the plain synthetic data, each in
# an environment of its own. Sys.time(): when they started, so that a file of an
# earlier run cannot pass for one of this run.
started <- Sys.time()
script_errors <- character(0)
for (script in c("03_describe_sample.R", "04_validate_survey.R", "05_model_free.R",
                 "10_build_deck.R")) {
  script_errors[script] <- tryCatch({
    source(file.path("R_paper", script), encoding = "UTF-8", local = new.env())
    ""
  }, error = function(e) conditionMessage(e))
}
outcomes <- c(outcomes, check(
  "03, 04, 05 and 10_build_deck.R run without a stop",
  all(script_errors == "")
))
if (any(script_errors != "")) {
  print(script_errors[script_errors != ""])
}
# Each script lists exactly its exhibits, so that one that drops out of the list
# fails here; a new exhibit joins its list
expected_exhibits <- list(
  "03_describe_sample.R" = c(
    "tab_design", "tab_sample_flow", "tab_experts", "tab_arms", "map_experts",
    "fig_recommendations", "fig_recommendations_attributes", "tab_within_expert",
    "tab_pair_choosers", "tab_practice", "fig_practice", "tab_practice_vignettes",
    # Max, 2026-12-20: tab_response merged into tab_sample_flow, and a table of how
    # the group follows from Q6a
    "tab_arm_assignment", "tab_experts_prices", "tab_arms_prices"
  ),
  "04_validate_survey.R" = c(
    "tab_response_mailings", "map_response", "fig_survival", "tab_completers",
    "tab_completers_vignettes", "tab_duration", "fig_vignette_time", "tab_draw",
    "fig_draw", "tab_draw_balance", "fig_position", "tab_availability",
    "tab_cleaning_professions", "tab_cleaning_prices", "map_heat_pump",
    "fig_price_expectations", "fig_barriers", "fig_customer_criteria",
    # Max, 2026-12-14
    "fig_first_vignette", "map_heat_pump_weighted", "map_expectation_fall",
    "map_expectation_no_change", "map_expectation_small_rise",
    "map_expectation_large_rise",
    # Max, 2026-12-16
    "map_heat_pump_revenue",
    # Max, 2026-12-22
    "tab_model_terms"
  ),
  "05_model_free.R" = c(
    # Tables only since 2026-12-10 (Max: no figure of an estimate without a model)
    "tab_agreement", "tab_answer_variance", "tab_region_part", "tab_house_part",
    "tab_explained_parts_answers", "tab_house_ranking"
  )
)
registry <- read_csv(file.path(EXHIBITS_DIR, "exhibits.csv"), show_col_types = FALSE,
                     col_types = cols(.default = col_character()))
for (script in names(expected_exhibits)) {
  listed <- registry$id[registry$script == script]
  outcomes <- c(outcomes, check(
    paste0(script, " lists its ", length(expected_exhibits[[script]]),
           " exhibits and no other"),
    length(listed) == length(expected_exhibits[[script]]) &&
      setequal(listed, expected_exhibits[[script]])
  ))
}
# file.mtime(): when a file was last written
of_block <- registry$script %in% names(expected_exhibits)
exhibit_files <- file.path(EXHIBITS_DIR, registry$file)
outcomes <- c(outcomes, check(
  paste0("Every exhibit of the list has its file (", nrow(registry),
         "), and those of 03 to 05 are of this run"),
  nrow(registry) > 0 && all(file.exists(exhibit_files)) &&
    all(file.mtime(exhibit_files[of_block]) >= started)
))
# Each exhibit of 03 to 05 records the state of the code that wrote it: in this
# repository a commit, and whether the files of R_paper/ were as committed
outcomes <- c(outcomes, check(
  "The exhibits of 03 to 05 record when they were written, the commit and the code",
  all(c("written", "commit", "code") %in% names(registry)) &&
    all(!is.na(registry$written[of_block])) &&
    all(grepl("^[0-9a-f]{7,}$", registry$commit[of_block])) &&
    all(registry$code[of_block] %in% c("as committed", "changed"))
))
# The employees and the households advised in the descriptive tables are the
# numbers as answered, not the models' logs, the largest answers included (for
# the households up to HOUSEHOLDS_MAX, Max, 2026-12-18), with the median in a row
# of its own (Max, 2026-12-16). Computed here from the logs
# of the models, so that both columns must describe the same experts. Since
# 2026-12-20 (Max, paper/exhibit_changes.md B6) a number's SD stands in
# parentheses beside its mean, a median has none, and tab_arms has no normalised
# difference: its cells are the label, the two groups and Blank.
#' The cells of the row of a table that starts with `label`
table_row <- function(id, label) {
  lines <- readLines(file.path(EXHIBITS_DIR, "tables", paste0(id, ".tex")),
                     encoding = "UTF-8")
  row <- lines[startsWith(lines, paste0("\\hspace{1em}", label, " &"))]
  stopifnot(length(row) == 1)
  cells <- strsplit(sub("\\\\\\\\$", "", row), " & ", fixed = TRUE)[[1]]
  trimws(cells)
}
actual_numbers <- tibble(
  variable = c("log_employees", "log_households"),
  label = c("Employees (Q3)", "Of those asked"),
  median_label = c("Employees, median", "Median, of those asked")
)
#' A mean with its SD in parentheses, as the tables show it, without decimals
#' for these counts
mean_sd_text <- function(values) {
  paste0(fmt_num(mean(values, na.rm = TRUE), 0), " (",
         fmt_num(sd(values, na.rm = TRUE), 0), ")")
}
rows_as_expected <- logical(0)
for (k in seq_len(nrow(actual_numbers))) {
  values <- exp(test_sample[[actual_numbers$variable[k]]]) - 1
  in_fw <- as.character(test_sample$arm) == "fw"
  mean_cells <- table_row("tab_experts", actual_numbers$label[k])
  median_cells <- table_row("tab_experts", actual_numbers$median_label[k])
  arm_cells <- table_row("tab_arms", actual_numbers$label[k])
  arm_median_cells <- table_row("tab_arms", actual_numbers$median_label[k])
  rows_as_expected <- c(
    rows_as_expected,
    mean_cells[2] == mean_sd_text(values),
    median_cells[2] == fmt_num(median(values, na.rm = TRUE), 0),
    # All, three professions and Blank
    length(mean_cells) == 6,
    arm_cells[2] == mean_sd_text(values[in_fw]),
    arm_median_cells[3] == fmt_num(median(values[!in_fw], na.rm = TRUE), 0),
    # The two groups and Blank, no normalised difference
    length(arm_cells) == 4
  )
}
# The sample's side of tab_completers since 2026-12-21 (Max); until then the
# completers', test_experts$is_complete
in_test_sample <- test_experts$resp_uid %in% test_sample$resp_uid
completer_values <- exp(test_experts$log_employees[in_test_sample]) - 1
completer_cells <- table_row("tab_completers", "Employees (Q3)")
completer_median <- table_row("tab_completers", "Employees, median")
rows_as_expected <- c(
  rows_as_expected,
  completer_cells[3] == mean_sd_text(completer_values),
  completer_median[3] == fmt_num(median(completer_values, na.rm = TRUE), 0)
)
outcomes <- c(outcomes, check(
  "tab_experts, tab_arms and tab_completers: employees and households as answered",
  length(rows_as_expected) == 14 && all(rows_as_expected)
))
if (!all(rows_as_expected)) {
  print(which(!rows_as_expected))
}
# Since 2026-12-21 (Max) the sample stands against the break-offs in
# tab_completers, and the text takes the sample's numbers from 03: so every row
# that tab_completers shares with tab_experts shows the same number on the
# sample's side as tab_experts for all experts (the rule of 2026-12-14 on a
# measure that equals a number another script saves).
#' The rows of a table, each its cells with the label first, without the indent
table_rows <- function(id) {
  lines <- readLines(file.path(EXHIBITS_DIR, "tables", paste0(id, ".tex")),
                     encoding = "UTF-8")
  lines <- lines[startsWith(lines, "\\hspace{1em}")]
  lines <- sub("^\\\\hspace\\{1em\\}", "", lines)
  lines <- sub("\\\\\\\\$", "", lines)
  rows <- strsplit(lines, " & ", fixed = TRUE)
  for (k in seq_along(rows)) {
    rows[[k]] <- trimws(rows[[k]])
  }
  rows
}
completer_table <- table_rows("tab_completers")
expert_table <- table_rows("tab_experts")
expert_labels <- character(0)
for (row in expert_table) {
  expert_labels <- c(expert_labels, row[1])
}
shared_rows <- 0
shared_equal <- 0
for (row in completer_table) {
  in_experts <- which(expert_labels == row[1])
  if (length(in_experts) == 1) {
    shared_rows <- shared_rows + 1
    expert_cell <- expert_table[[in_experts]][2]
    # The size row "Experts" holds the sample's number in its N column
    completer_cell <- row[3]
    if (row[1] == "Experts") {
      completer_cell <- row[2]
    }
    if (completer_cell == expert_cell) {
      shared_equal <- shared_equal + 1
    } else {
      cat("  differs:", row[1], "|", completer_cell, "|", expert_cell, "\n")
    }
  }
}
# Exactly the 16 rows the two tables share on the synthetic run of 2026-12-21,
# so that a renamed or doubled label cannot drop a row unseen (r-reviewer)
outcomes <- c(outcomes, check(
  sprintf("tab_completers: the sample's side equals tab_experts' all experts (%d rows)",
          shared_rows),
  shared_rows == 16 && shared_equal == shared_rows
))
# The professions, which tab_experts has as columns: the sample's shares, as
# 03 writes them in shareExperts<profession>, with one decimal
profession_equal <- logical(0)
for (g in EXPERT_GROUPS) {
  profession_cells <- table_row("tab_completers", g)
  profession_equal <- c(profession_equal, profession_cells[3] ==
                          fmt_pct(mean(as.character(test_sample$expert_group) == g), 1))
}
outcomes <- c(outcomes, check(
  "tab_completers: the sample's shares of the professions are those of the sample",
  length(profession_equal) == 3 && all(profession_equal)
))
# The numbers of the text: each script writes exactly its own, none empty.
# The numbers of section 3 of the paper since 2026-12-20 (Max,
# paper/exhibit_changes.md C), built here by their rules: by profession (Adv,
# Hvac, Sweep), with All, by group (Fw, Nofw), by answer and by position;
# district heating only in the DH-available group.
profession_keys <- c("Adv", "Hvac", "Sweep")
answer_keys <- c("HeatPump", "District", "Pellet", "Hybrid", "Gas", "Oil",
                 "NoRecommendation")
position_keys <- c("First", "Second", "Third", "Fourth", "Fifth", "Sixth")
recommendation_numbers <- character(0)
position_numbers <- character(0)
for (arm_key in c("Fw", "Nofw")) {
  arm_answers <- c(answer_keys, "Renewable")
  if (arm_key == "Nofw") {
    arm_answers <- setdiff(arm_answers, "District")
  }
  recommendation_numbers <- c(recommendation_numbers, paste0(
    "shareRec", rep(arm_answers, each = 4), c("All", profession_keys), arm_key
  ))
  position_numbers <- c(position_numbers, paste0(
    "share", rep(setdiff(arm_answers, "Renewable"), each = 6), "Pos", position_keys,
    arm_key
  ))
}
expected_numbers <- list(
  "03_describe_sample.R" = c(
    "nInvited", "nStarted", "nPersons", "nCompleted", "nExperts", "nExpertsFw",
    "nExpertsNofw", "nAnswers", "nAnswersFw", "nAnswersNofw", "shareOneTechnology",
    "meanTechnologies", "responseRateCompleted", "responseRateStarted",
    "gapDesignLargest", "shareTonline", "shareExpertsFw", "shareDistrictAvailable",
    "shareDistrictPlanned",
    paste0(rep(c("nInvited", "shareInvited", "nExperts", "shareExperts",
                 "gapArms"), each = 3), profession_keys),
    paste0(rep(c("medianEmployees", "shareUniversity", "shareHeatPumpHome",
                 "shareAreaWide", "shareRevenueLow", "shareDistrictGroup",
                 "shareOwner", "sharePrivateFirst", "shareCourse", "shareRiseGas",
                 "shareRisePellet", "shareRiseElectricity", "shareRiseDistrict"),
               each = 4), c("All", profession_keys)),
    paste0("medianHouseholds", c("All", "Adv", "Sweep")),
    recommendation_numbers
  ),
  # Since 2026-12-21 the break-offs' side only; the sample's is 03's (Max)
  "04_validate_survey.R" = c(
    paste0("shareBreakoff", profession_keys),
    paste0(c("shareDistrictGroup", "shareRevenueLow", "medianEmployees"), "Breakoff"),
    "gapBreakoffDistrict",
    paste0("shareFirstHeatPumpBreakoff", c("Fw", "Nofw")),
    paste0(rep(c("trendHeatPump", "trendHeatPumpP"), each = 2), c("Fw", "Nofw")),
    paste0("secondsPos", rep(position_keys, each = 4), c("All", profession_keys)),
    position_numbers
  ),
  "05_model_free.R" = paste0(
    rep(c("heatPumpNeverObserved", "heatPumpNeverExpected", "heatPumpAlwaysObserved",
          "heatPumpAlwaysExpected", "heatPumpCountVarianceRatio", "expertsSixAnswers"),
        each = 2),
    c("Fw", "Nofw")
  )
)
numbers <- read_csv(file.path(EXHIBITS_DIR, "numbers.csv"), show_col_types = FALSE,
                    col_types = cols(.default = col_character()))
numbers_as_expected <- logical(0)
for (script in names(expected_numbers)) {
  written <- numbers$name[numbers$script == script]
  numbers_as_expected[script] <- length(written) == length(expected_numbers[[script]]) &&
    setequal(written, expected_numbers[[script]])
}
# A number of the text of 03 to 05 is never "--", fmt_num()'s and fmt_pct()'s
# empty cell; 09 writes "--" for a coverage it did not measure
of_these_scripts <- numbers$script %in% names(expected_numbers)
outcomes <- c(outcomes, check(
  "numbers.csv: 03, 04 and 05 write their numbers and no other, none empty or NA",
  all(numbers_as_expected) && !any(is.na(numbers$value)) &&
    !any(numbers$value %in% c("", "NA", "NaN", "Inf", "-Inf")) &&
    !any(numbers$value[of_these_scripts] %in% c("--", "--\\%"))
))
# The blanks that the expert part of 05 counts as filled with the arm's value
# (model_free.rds, for the note of tab_explained_parts_answers) are those of
# sample.rds among the arm's experts with two answers or more; the owner's and
# the main customers' are not 0, as a count on a column that the coding had
# filled would give
model_free <- readRDS(file.path(RESULTS_DIR, "model_free.rds"))
filled_columns <- c(age = "age", years_since_training = "years_since_training",
                    education = "education_group", owner = "is_owner",
                    employees = "log_employees", service_area = "service_area",
                    main_customers = "private_main_customer")
blanks_as_expected <- logical(0)
for (arm_code in ARMS) {
  two_or_more <- test_answers %>%
    filter(arm == arm_code) %>%
    count(resp_uid) %>%
    filter(n >= 2)
  arm_states <- test_sample[match(two_or_more$resp_uid, test_sample$resp_uid), ]
  expected_blanks <- integer(0)
  for (term in names(filled_columns)) {
    expected_blanks[term] <- sum(is.na(arm_states[[filled_columns[[term]]]]))
  }
  saved_blanks <- model_free$arms[[arm_code]]$n_blank
  blanks_as_expected[arm_code] <-
    identical(names(saved_blanks), names(expected_blanks)) &&
    all(saved_blanks == expected_blanks) &&
    expected_blanks[["owner"]] > 0 && expected_blanks[["main_customers"]] > 0
}
outcomes <- c(outcomes, check(
  "model_free.rds: the filled blanks of sample.rds, the owner's and main customers' too",
  all(blanks_as_expected)
))
# The deck: compiled in this run, a slide for every exhibit of the list, none
# listed without a file
deck_pdf <- file.path(DECK_DIR, "paper_exhibits.pdf")
deck_lines <- readLines(file.path(DECK_DIR, "paper_exhibits.tex"), encoding = "UTF-8")
exhibit_slides <- sum(grepl("^\\\\input\\{|^\\\\includegraphics", deck_lines))
outcomes <- c(outcomes, check(
  paste0("The deck compiled in this run, ", exhibit_slides, " exhibits on slides, ",
         "none listed without a file"),
  file.exists(deck_pdf) && file.mtime(deck_pdf) >= started &&
    exhibit_slides == nrow(registry) &&
    any(deck_lines == "Every exhibit in the list has its file and its reading guide.")
))

# 12. The checks of the draw and of the balance test, on two copies ------------
# The synthetic data draw without replacement and skip no vignette, so the
# counters of tab_draw would be 0 whatever they count. A copy in which one
# expert of arm fw got the first vignette again as the second, and another left
# the second vignette blank and answered the rest: 04_validate_survey.R counts
# each once in arm fw and none in arm nofw, and 05_model_free.R stops, as an
# expert who answered a house twice would pair with themselves. Run last, as the
# scripts set the paths of the copy in this session.
stressed_dir <- file.path(synthetic_dir, "test_pipeline", "draw")
stressed_data_dir <- file.path(stressed_dir, PAPER_FOLDER, "data")
# What 04 reads besides the data: the rule of the prices and the sampling frame,
# in the folders that config.R gives them
stressed_frame_dir <- file.path(stressed_dir, basename(dirname(FRAME_FILE)))
unlink(stressed_dir, recursive = TRUE)
dir.create(stressed_data_dir, recursive = TRUE)
dir.create(file.path(stressed_dir, PAPER_FOLDER, "cleaning"), recursive = TRUE)
dir.create(stressed_frame_dir, recursive = TRUE)
stopifnot(
  file.copy(FRAME_FILE, file.path(stressed_frame_dir, basename(FRAME_FILE))),
  file.copy(file.path(REPORT_DIR, "price_rule.rds"),
            file.path(stressed_dir, PAPER_FOLDER, "cleaning", "price_rule.rds"))
)
for (file_name in c("experts.rds", "reference_values.rds")) {
  stopifnot(file.copy(file.path(data_dir, file_name),
                      file.path(stressed_data_dir, file_name)))
}
six_answers <- test_sample %>%
  filter(as.character(arm) == "fw", n_answered == N_VIGNETTES) %>%
  arrange(resp_uid)
repeated_uid <- six_answers$resp_uid[1]
skipped_uid <- six_answers$resp_uid[2]
design_columns <- c("vignette_id", grep("^att_", names(test_vignettes), value = TRUE))
stressed_vignettes <- test_vignettes
first_row <- which(stressed_vignettes$resp_uid == repeated_uid &
                     stressed_vignettes$vig_num == 1)
second_row <- which(stressed_vignettes$resp_uid == repeated_uid &
                      stressed_vignettes$vig_num == 2)
stressed_vignettes[second_row, design_columns] <-
  stressed_vignettes[first_row, design_columns]
skipped_row <- which(stressed_vignettes$resp_uid == skipped_uid &
                       stressed_vignettes$vig_num == 2)
stressed_vignettes$vig_rec[skipped_row] <- NA
answer_columns <- intersect(design_columns, names(test_answers))
stressed_answers <- test_answers
first_answer <- which(stressed_answers$resp_uid == repeated_uid &
                        stressed_answers$vig_num == 1)
second_answer <- which(stressed_answers$resp_uid == repeated_uid &
                         stressed_answers$vig_num == 2)
stressed_answers[second_answer, answer_columns] <-
  stressed_answers[first_answer, answer_columns]
# A departure from the uniform draw that the two tests of the pairs must reject
# (project profile, 2026-12-04): 60 other experts of arm fw with six answers get
# the same six houses of the design, all with a heat demand of 120, as a draw
# that got stuck would give them. So these houses come together far more often
# than a uniform draw implies, and share the heat demand. Their answers stay as
# they were. (Six different houses for each of the 60 spread the pairs too
# thinly for the test over all pairs.)
alike_uids <- six_answers$resp_uid[3 + seq_len(60)]
vignette_design <- test_vignettes %>%
  filter(!is.na(vignette_id)) %>%
  select(all_of(design_columns)) %>%
  distinct()
alike_pool <- vignette_design$vignette_id[vignette_design$att_heat_demand == "120"]
set.seed(20261208)
chosen <- vignette_design[match(sample(alike_pool, N_VIGNETTES),
                                vignette_design$vignette_id), ]
for (uid in alike_uids) {
  for (k in seq_len(N_VIGNETTES)) {
    vignette_row <- which(stressed_vignettes$resp_uid == uid &
                            stressed_vignettes$vig_num == k)
    stressed_vignettes[vignette_row, design_columns] <- chosen[k, design_columns]
    answer_row <- which(stressed_answers$resp_uid == uid & stressed_answers$vig_num == k)
    stressed_answers[answer_row, answer_columns] <- chosen[k, answer_columns]
  }
}
# A departure that only the test of levels shared more often must reject, in
# arm nofw (project profile, 2026-12-05: the departure planted for a new test of
# the draw is one the existing tests do not reject): 12 experts with six answers
# get six different houses each, drawn at random for each expert among those
# with a heat demand of 120. Their pairs of houses spread over the 1,128 pairs
# of that demand, too thinly for the test over all pairs, but every one of them
# shares the heat demand, which a uniform draw gives about a third of the pairs.
nofw_alike_uids <- sort(as.character(
  test_sample$resp_uid[as.character(test_sample$arm) == "nofw" &
                         test_sample$n_answered == N_VIGNETTES]
))[seq_len(12)]
set.seed(20261212)
for (uid in nofw_alike_uids) {
  houses <- vignette_design[match(sample(alike_pool, N_VIGNETTES),
                                  vignette_design$vignette_id), ]
  for (k in seq_len(N_VIGNETTES)) {
    vignette_row <- which(stressed_vignettes$resp_uid == uid &
                            stressed_vignettes$vig_num == k)
    stressed_vignettes[vignette_row, design_columns] <- houses[k, design_columns]
    answer_row <- which(stressed_answers$resp_uid == uid & stressed_answers$vig_num == k)
    stressed_answers[answer_row, answer_columns] <- houses[k, answer_columns]
  }
}
saveRDS(stressed_vignettes, file.path(stressed_data_dir, "vignettes.rds"))
stressed_answers <- stressed_answers %>%
  filter(!(resp_uid == skipped_uid & vig_num == 2))
saveRDS(stressed_answers, file.path(stressed_data_dir, "answers.rds"))
stressed_sample <- test_sample
stressed_sample$n_answered[stressed_sample$resp_uid == skipped_uid] <- N_VIGNETTES - 1
# A term of the balance test on all characteristics that one expert alone has,
# which 04 leaves out and names in the note: one more expert of arm fw expects
# the price of district heating to fall; every other expert who did expects no
# change
fall_answers <- names(EXPECTATION_CATEGORY)[EXPECTATION_CATEGORY == "fall"]
lone_fall_uid <- six_answers$resp_uid[64]
stressed_sample$pexp_dh[stressed_sample$pexp_dh %in% fall_answers] <- "ungefähr gleich"
stressed_sample$pexp_dh[stressed_sample$resp_uid == lone_fall_uid] <- fall_answers[1]
# Every seventh expert left the revenue (Q4) blank, as many did on the real data:
# map_heat_pump_revenue shows only those who gave shares and a revenue
stressed_sample$firm_revenue[seq_len(nrow(stressed_sample)) %% 7 == 0] <- NA
saveRDS(stressed_sample, file.path(stressed_data_dir, "sample.rds"))
alike_rows <- stressed_vignettes %>%
  filter(resp_uid %in% alike_uids)
nofw_alike_rows <- stressed_vignettes %>%
  filter(resp_uid %in% nofw_alike_uids)
outcomes <- c(outcomes, check(
  paste("Planted in arm fw: an expert with the first vignette again, one with the",
        "second blank, 60 with the same six houses of one heat demand, one alone",
        "expecting a fall; in arm nofw: 12 with six different houses of one heat demand"),
  length(c(first_row, second_row, skipped_row, first_answer, second_answer)) == 5 &&
    nrow(stressed_answers) == nrow(test_answers) - 1 &&
    !anyNA(alike_uids) && nrow(alike_rows) == 60 * N_VIGNETTES &&
    all(alike_rows$att_heat_demand == "120") &&
    n_distinct(alike_rows$resp_uid, alike_rows$vignette_id) == 60 * N_VIGNETTES &&
    n_distinct(alike_rows$vignette_id) == N_VIGNETTES &&
    sum(stressed_sample$pexp_dh %in% fall_answers) == 1 &&
    !anyNA(lone_fall_uid) &&
    !(lone_fall_uid %in% c(repeated_uid, skipped_uid, alike_uids)) &&
    !anyNA(nofw_alike_uids) && nrow(nofw_alike_rows) == 12 * N_VIGNETTES &&
    all(nofw_alike_rows$att_heat_demand == "120") &&
    n_distinct(nofw_alike_rows$resp_uid, nofw_alike_rows$vignette_id) == 12 * N_VIGNETTES
))
# A second copy, for the balance test of 04 and for the test of levels shared
# less often (below). For the balance test: every expert of the sample with a
# service area of up to 20 km, but one expert of arm fw up to 100 km or
# nationwide, who is then alone in the term area_100km (area_50km no longer
# varies and drops out), a term asked before the vignettes. 04 stops before the
# test and names that term.
lone_dir <- file.path(synthetic_dir, "test_pipeline", "lone_term")
lone_data_dir <- file.path(lone_dir, PAPER_FOLDER, "data")
lone_frame_dir <- file.path(lone_dir, basename(dirname(FRAME_FILE)))
unlink(lone_dir, recursive = TRUE)
dir.create(lone_data_dir, recursive = TRUE)
dir.create(file.path(lone_dir, PAPER_FOLDER, "cleaning"), recursive = TRUE)
dir.create(lone_frame_dir, recursive = TRUE)
stopifnot(
  file.copy(FRAME_FILE, file.path(lone_frame_dir, basename(FRAME_FILE))),
  file.copy(file.path(REPORT_DIR, "price_rule.rds"),
            file.path(lone_dir, PAPER_FOLDER, "cleaning", "price_rule.rds"))
)
for (file_name in c("experts.rds", "reference_values.rds")) {
  stopifnot(file.copy(file.path(data_dir, file_name),
                      file.path(lone_data_dir, file_name)))
}
lone_uid <- six_answers$resp_uid[3]
lone_sample <- test_sample
lone_sample$service_area <- "Up to 20 km"
lone_sample$service_area[lone_sample$resp_uid == lone_uid] <- "Up to 100 km or nationwide"
saveRDS(lone_sample, file.path(lone_data_dir, "sample.rds"))
# The same copy carries a departure that only the test of levels shared less
# often must reject (project profile, 2026-12-05: the departure planted for a
# new test of the draw is one the existing tests do not reject), as 04 writes
# tab_draw before it stops at the lone term. 30 experts of arm nofw with six
# answers get six houses each that split every attribute as evenly as six
# houses can: three and three, and the heat demand two, two and two, as a
# design in balanced blocks would give them. Each expert's six are drawn at
# random among such sets, so their pairs spread over the design. An even set
# takes three houses built in 2000, all with gas heating, and three built in
# 1970 with oil heating, as the design has no house built in 2000 with oil
# heating or a heat demand of 200.
unlike_uids <- sort(as.character(
  test_sample$resp_uid[as.character(test_sample$arm) == "nofw" &
                         test_sample$n_answered == N_VIGNETTES]
))[seq_len(30)]
built_2000_rows <- which(vignette_design$att_build_year == "2000")
oil_rows <- which(vignette_design$att_build_year == "1970" &
                    vignette_design$att_current_heating == "Ölheizung")
lone_vignettes <- test_vignettes
lone_answers <- test_answers
set.seed(20261214)
for (uid in unlike_uids) {
  # About one try in a thousand gives an even set; the cap stops the test, rather
  # than let it run on, if a change of the design leaves none
  is_even <- FALSE
  tries <- 0
  while (!is_even) {
    tries <- tries + 1
    if (tries > 100000) {
      stop("No six houses of the design split every attribute evenly")
    }
    houses <- vignette_design[c(sample(built_2000_rows, 3), sample(oil_rows, 3)), ]
    is_even <- TRUE
    for (attribute in unique(DESIGN_LEVELS$attribute)) {
      attribute_levels <- DESIGN_LEVELS$level[DESIGN_LEVELS$attribute == attribute]
      counts <- table(factor(houses[[attribute]], levels = attribute_levels))
      if (any(counts != N_VIGNETTES / length(attribute_levels))) {
        is_even <- FALSE
        break
      }
    }
  }
  # In a random order, so that no attribute goes with the position
  houses <- houses[sample(N_VIGNETTES), ]
  for (k in seq_len(N_VIGNETTES)) {
    vignette_row <- which(lone_vignettes$resp_uid == uid & lone_vignettes$vig_num == k)
    lone_vignettes[vignette_row, design_columns] <- houses[k, design_columns]
    answer_row <- which(lone_answers$resp_uid == uid & lone_answers$vig_num == k)
    lone_answers[answer_row, answer_columns] <- houses[k, answer_columns]
  }
}
saveRDS(lone_vignettes, file.path(lone_data_dir, "vignettes.rds"))
saveRDS(lone_answers, file.path(lone_data_dir, "answers.rds"))
unlike_rows <- lone_vignettes %>%
  filter(resp_uid %in% unlike_uids)
unlike_demand <- unlike_rows %>%
  count(resp_uid, att_heat_demand)
outcomes <- c(outcomes, check(
  "Planted in arm nofw of the copy with the lone term: 30 with six houses that split evenly",
  !anyNA(unlike_uids) && nrow(unlike_rows) == 30 * N_VIGNETTES &&
    n_distinct(unlike_rows$resp_uid, unlike_rows$vignette_id) == 30 * N_VIGNETTES &&
    nrow(unlike_demand) == 30 * 3 && all(unlike_demand$n == 2) &&
    sum(unlike_rows$att_build_year == "2000") == 30 * 3
))
Sys.setenv(EES_SYNTHETIC_DIR = stressed_dir)
draw_messages <- character(0)
for (script in c("04_validate_survey.R", "05_model_free.R")) {
  draw_messages[script] <- tryCatch({
    source(file.path("R_paper", script), encoding = "UTF-8", local = new.env())
    "no stop"
  }, error = function(e) conditionMessage(e))
}
Sys.setenv(EES_SYNTHETIC_DIR = lone_dir)
lone_message <- tryCatch({
  source(file.path("R_paper", "04_validate_survey.R"), encoding = "UTF-8",
         local = new.env())
  "no stop"
}, error = function(e) conditionMessage(e))
Sys.setenv(EES_SYNTHETIC_DIR = synthetic_dir)
#' The cells of a row of a table, by its label: the text between the &s, without
#' the \\ at the end of the row; NA if the label is not on exactly one line.
#' strsplit(): the text cut at each " & "; trimws(): without the spaces at the
#' ends.
table_row_cells <- function(lines, label) {
  line <- lines[grepl(paste0(label, " &"), lines, fixed = TRUE)]
  if (length(line) != 1) {
    return(NA_character_)
  }
  cells <- strsplit(sub("\\\\\\\\$", "", line), " & ", fixed = TRUE)[[1]]
  trimws(cells[-1])
}
stressed_draw_file <- file.path(stressed_dir, PAPER_FOLDER, "exhibits", "tables",
                                "tab_draw.tex")
draw_lines <- character(0)
if (file.exists(stressed_draw_file)) {
  draw_lines <- readLines(stressed_draw_file, encoding = "UTF-8")
}
counters <- c("Experts with a vignette drawn twice",
              "Experts with a vignette answered twice",
              "Experts with an unanswered vignette before an answered one")
counters_as_planted <- logical(0)
for (counter in counters) {
  # The columns of tab_draw: arm fw, then arm nofw
  counters_as_planted[counter] <- identical(table_row_cells(draw_lines, counter),
                                            c("1", "0"))
}
outcomes <- c(outcomes, check(
  "04 runs on the copy, and tab_draw counts each planted expert once in fw, none in nofw",
  draw_messages[["04_validate_survey.R"]] == "no stop" && all(counters_as_planted)
))
if (draw_messages[["04_validate_survey.R"]] != "no stop") {
  print(draw_messages[["04_validate_survey.R"]])
}
# map_heat_pump_revenue on the copy: its note counts the experts who gave shares
# and a revenue, and gives the largest change of a state if the open class of
# revenue counted as 3 or 10 million euro instead of 4.5. Both computed here, the
# classes by their place in REVENUE_LABELS (Max, 2026-12-16).
class_number <- match(as.character(stressed_sample$firm_revenue), names(REVENUE_LABELS))
revenue_text <- character(0)
fewer_with_revenue <- logical(0)
largest_change <- 0
for (column in c("adv_share_hp_filled", "mix25_hp_filled")) {
  gave_both <- stressed_sample %>%
    mutate(share = stressed_sample[[column]], class = class_number) %>%
    filter(!is.na(share), !is.na(class), !is.na(bundesland))
  state_shares <- list()
  for (top in c(4.5, 3, 10)) {
    class_weights <- c(0.05, 0.175, 0.375, 0.75, 2, top)
    state_shares[[as.character(top)]] <- gave_both %>%
      group_by(bundesland) %>%
      summarise(share = weighted.mean(share, class_weights[class])) %>%
      pull(share)
  }
  largest_change <- max(largest_change,
                        abs(state_shares[["3"]] - state_shares[["4.5"]]),
                        abs(state_shares[["10"]] - state_shares[["4.5"]]))
  revenue_text[column] <- fmt_int(nrow(gave_both))
  fewer_with_revenue[column] <- nrow(gave_both) < sum(!is.na(stressed_sample[[column]]))
}
stressed_exhibits_file <- file.path(stressed_dir, PAPER_FOLDER, "exhibits", "exhibits.csv")
revenue_note <- ""
if (file.exists(stressed_exhibits_file)) {
  stressed_registry <- read_csv(stressed_exhibits_file, show_col_types = FALSE,
                                col_types = cols(.default = col_character()))
  revenue_note <- stressed_registry$note[stressed_registry$id == "map_heat_pump_revenue"]
}
# fixed = TRUE: the text as it is, not as a pattern
outcomes <- c(outcomes, check(
  "On the copy, map_heat_pump_revenue leaves out a blank revenue, its weights as by hand",
  length(revenue_note) == 1 && all(fewer_with_revenue) && largest_change > 0 &&
    grepl(paste0("revenue: ", revenue_text[1], " (Q10b) and ", revenue_text[2], " (Q11b)"),
          revenue_note, fixed = TRUE) &&
    grepl(paste0("change of a state is ", fmt_num(largest_change, 1), " points"),
          revenue_note, fixed = TRUE)
))
cat("    ", revenue_note, "\n")
# The 60 experts with the same six houses of one heat demand: in arm fw both
# tests of the pairs give the smallest p their draws allow, as no uniform draw
# comes near, and the heat demand is shared more often than expected (in 04,
# p_text() writes a p as fmt_num() with three decimals)
smallest_p <- 1 / (1 + AGREEMENT_REPLICATES)
smallest_p_text <- if (smallest_p < 0.001) "$<$0.001" else fmt_num(smallest_p, 3)
more_label <- "Levels shared no more often than a uniform draw implies, p"
less_label <- "Levels shared no less often than a uniform draw implies, p"
pairs_p <- table_row_cells(draw_lines, "Pairs drawn together equally often, p")
more_p <- table_row_cells(draw_lines, more_label)
less_p <- table_row_cells(draw_lines, less_label)
heat_demand_ratio <- table_row_cells(
  draw_lines, "Same heat demand (renovation), observed over expected"
)
outcomes <- c(outcomes, check(
  "On the copy, both tests of the pairs reject the planted departure in fw",
  identical(pairs_p[1], smallest_p_text) && identical(more_p[1], smallest_p_text) &&
    isTRUE(as.numeric(heat_demand_ratio[1]) > 1)
))
cat("    fw: pairs p", pairs_p[1], "| shared more often p", more_p[1],
    "| same heat demand, observed over expected", heat_demand_ratio[1], "\n")
# The 12 experts of arm nofw with six different houses of one heat demand: the
# test of levels shared more often gives the smallest p its draws allow, the
# test over all pairs and that of levels shared less often do not reject at 5%
# (a p written as "$<$0.001" reads as NA, and fails; suppressWarnings(): without
# the warning that as.numeric() gives then)
outcomes <- c(outcomes, check(
  "On the copy, only the test of levels shared more often rejects the departure planted in nofw",
  identical(more_p[2], smallest_p_text) &&
    isTRUE(suppressWarnings(as.numeric(pairs_p[2])) > 0.05) &&
    isTRUE(suppressWarnings(as.numeric(less_p[2])) > 0.05) &&
    isTRUE(as.numeric(heat_demand_ratio[2]) > 1)
))
cat("    nofw: pairs p", pairs_p[2], "| shared more often p", more_p[2],
    "| shared less often p", less_p[2],
    "| same heat demand, observed over expected", heat_demand_ratio[2], "\n")
# The 30 experts of arm nofw in the copy with the lone term, whose six houses
# split every attribute evenly: the test of levels shared less often gives the
# smallest p its draws allow, the test over all pairs and that of levels shared
# more often do not reject at 5%
lone_draw_file <- file.path(lone_dir, PAPER_FOLDER, "exhibits", "tables", "tab_draw.tex")
lone_draw_lines <- character(0)
if (file.exists(lone_draw_file)) {
  lone_draw_lines <- readLines(lone_draw_file, encoding = "UTF-8")
}
lone_pairs_p <- table_row_cells(lone_draw_lines, "Pairs drawn together equally often, p")
lone_more_p <- table_row_cells(lone_draw_lines, more_label)
lone_less_p <- table_row_cells(lone_draw_lines, less_label)
outcomes <- c(outcomes, check(
  "On the copy with the lone term, only the test of levels shared less often rejects in nofw",
  identical(lone_less_p[2], smallest_p_text) &&
    isTRUE(suppressWarnings(as.numeric(lone_pairs_p[2])) > 0.05) &&
    isTRUE(suppressWarnings(as.numeric(lone_more_p[2])) > 0.05)
))
cat("    nofw: pairs p", lone_pairs_p[2], "| shared more often p", lone_more_p[2],
    "| shared less often p", lone_less_p[2], "\n")
# The same rows on the data without a plant, from the run of 04 in section 11,
# so that the log shows how far each plant in arm nofw moves the tests it must
# not set off (r-reviewer, 2026-12-05)
base_draw_file <- file.path(synthetic_dir, PAPER_FOLDER, "exhibits",
                            exhibit_path("tab_draw", "table"))
base_draw_lines <- character(0)
if (file.exists(base_draw_file)) {
  base_draw_lines <- readLines(base_draw_file, encoding = "UTF-8")
}
cat("    nofw without a plant: pairs p",
    table_row_cells(base_draw_lines, "Pairs drawn together equally often, p")[2],
    "| shared more often p", table_row_cells(base_draw_lines, more_label)[2],
    "| shared less often p", table_row_cells(base_draw_lines, less_label)[2], "\n")
# The expert alone in expecting district heating to get cheaper: the term is
# named in the note of the balance test, and the test on all characteristics
# has one term fewer than in the run on the synthetic data
#' The text of a table, its lines joined; "" if it does not exist
table_text <- function(path) {
  if (!file.exists(path)) {
    return("")
  }
  paste(readLines(path, encoding = "UTF-8"), collapse = " ")
}
#' The number of terms of the test on all characteristics, from its header
all_terms_count <- function(text) {
  as.integer(sub(".*All characteristics \\(([0-9]+) terms\\).*", "\\1", text))
}
balance_path <- exhibit_path("tab_draw_balance", "table")
balance_copy <- table_text(file.path(stressed_dir, PAPER_FOLDER, "exhibits", balance_path))
# Not EXHIBITS_DIR, which now names the last copy's folder, as each script the
# test sources runs setup.R again
balance_base <- table_text(file.path(synthetic_dir, PAPER_FOLDER, "exhibits", balance_path))
outcomes <- c(outcomes, check(
  "On the copy, 04 leaves the term one expert alone has out of the test on all characteristics",
  grepl(paste("Left out of all characteristics (one expert has or lacks it):",
              "District heating: a fall expected."), balance_copy, fixed = TRUE) &&
    identical(all_terms_count(balance_copy), all_terms_count(balance_base) - 1L)
))
cat("    terms of the test on all characteristics: copy", all_terms_count(balance_copy),
    "| synthetic run", all_terms_count(balance_base), "\n")
outcomes <- c(outcomes, check(
  "05_model_free.R stops at the expert who answered a vignette twice",
  grepl("^1 experts of arm fw answered a vignette twice", draw_messages[["05_model_free.R"]])
))
outcomes <- c(outcomes, check(
  "04 stops at the term asked before the vignettes that one expert alone has, and names it",
  grepl(paste0("^Only one expert has, or lacks, a term of the balance test asked ",
               "before the vignettes: area_100km$"), lone_message)
))
if (!grepl("area_100km$", lone_message)) {
  print(lone_message)
}

# 13. The verdict --------------------------------------------------------------
cat("\n", sum(outcomes), " of ", length(outcomes), " checks passed\n", sep = "")
if (!all(outcomes)) {
  stop(sum(!outcomes), " checks of R_paper/tests/test_pipeline.R failed")
}
