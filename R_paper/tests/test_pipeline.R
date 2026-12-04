################################################################################
# test_pipeline.R — do the cleaning and the sample of the paper do what they say,
#                   on the cases planted in the synthetic data?
# Inputs : the cleaned data and the sample of a synthetic run
#          (R_paper/tests/simulate_data.R, R_paper/01_clean_data.R,
#          R_paper/02_define_sample.R)
# Outputs: one line per check in the log; files only in
#          <synthetic folder>/test_pipeline/. Stops at the end if a check failed.
# Checks : the answered vignettes are counted from the final rows, also for the
#          expert who answered in both arms and for one whose only answer has a
#          text and no code; the model's term of the employees keeps the largest
#          answers and drops an impossible one; the state of the sample is that
#          of the NUTS 3 code; the sample is what its five conditions say, and
#          the last two act on a copy with an expert without an arm and one
#          without an answer; count_unread() counts the values that were not
#          read; the soft launch's "weiß nicht" at rank 1 of Q7 is a blank of
#          the main customers, which the models fill with the arm's share;
#          02_define_sample.R stops when the rule of 95% gives another verdict;
#          06_estimate_models.R stops at an empty cell
################################################################################
# Run from the project root, in a session with CLAUDECODE=1:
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
# fill that blank with the arm's share, as any other blank of Q7.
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
      weiss_nicht_coded$private_main_customer,
      test_reference$arm_values[[weiss_nicht_arm]]$private_main_customer
    ))
))

# 8. The stop of the rule of 95% -----------------------------------------------
# A copy of the cleaned data in which one in eight completers of the arm without
# district heating left Q7 blank: Q7 then fails the rule in that arm, which is
# another verdict than the list of the protocol, and 02_define_sample.R stops.
# Sys.setenv(): sets an environment variable for this R session; config.R reads
# the folder of the synthetic data from it. local = new.env(): the objects of
# the script stay out of this test.
stressed_dir <- file.path(synthetic_dir, "test_pipeline", "rule_of_95")
stressed_data_dir <- file.path(stressed_dir, "paper", "data")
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
stressed_data_dir <- file.path(stressed_dir, "paper", "data")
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
stressed_flow_file <- file.path(stressed_dir, "paper", "cleaning", "sample_flow.rds")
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
# counts the cell before it estimates, stops and names it.
stressed_dir <- file.path(synthetic_dir, "test_pipeline", "empty_cell")
stressed_data_dir <- file.path(stressed_dir, "paper", "data")
unlink(stressed_dir, recursive = TRUE)
dir.create(stressed_data_dir, recursive = TRUE)
saveRDS(test_sample, file.path(stressed_data_dir, "sample.rds"))
saveRDS(test_reference, file.path(stressed_data_dir, "reference_values.rds"))
with_renewable <- test_sample$resp_uid[test_sample$arm == "nofw" &
                                         test_sample$own_heating_group ==
                                           "Other renewable"]
stressed_answers <- test_answers
emptied <- stressed_answers$resp_uid %in% with_renewable &
  stressed_answers$option == "Pelletheizung"
stressed_answers$option[emptied] <- "Wärmepumpe"
saveRDS(stressed_answers, file.path(stressed_data_dir, "answers.rds"))
outcomes <- c(outcomes, check(
  paste0("Planted: experts with another renewable heating (", length(with_renewable),
         "), their pellet recommendations taken away (", sum(emptied), ")"),
  length(with_renewable) > 0 && sum(emptied) > 0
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
stressed_cells <- readRDS(file.path(stressed_dir, "paper", "models", "nofw",
                                    "cells.rds"))
outcomes <- c(outcomes, check(
  "cells.rds of that run has exactly one empty cell",
  sum(stressed_cells$experts_choosing == 0) == 1
))
outcomes <- c(outcomes, check(
  "It stops before any model is estimated",
  length(list.dirs(file.path(stressed_dir, "paper", "models", "nofw"),
                   recursive = FALSE)) == 0
))

# 11. The verdict --------------------------------------------------------------
# The paths of this session again, as the three stressed runs changed them
source(file.path("R_paper", "setup.R"))
cat("\n", sum(outcomes), " of ", length(outcomes), " checks passed\n", sep = "")
if (!all(outcomes)) {
  stop(sum(!outcomes), " checks of R_paper/tests/test_pipeline.R failed")
}
