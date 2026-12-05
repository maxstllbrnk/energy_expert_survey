################################################################################
# 06_estimate_models.R — the mixed logits of the paper, for one arm of the
#                        experiment per run
# Inputs : sample.rds, answers.rds, reference_values.rds (CLEAN_DATA_DIR;
#          02_define_sample.R)
# Outputs: MODELS_DIR/<arm>/cells.rds and cells.csv: the experts behind each
#          value of a characteristic x option, and behind each side of a 0/1
#          term with one coefficient for all options (counts);
#          MODELS_DIR/<arm>/<model>/: model.rds and scores.rds, which hold data
#          of the experts, and results.rds and results.xlsx (aggregates), and
#          code_state.rds: the commit of the code that made the fit, and whether
#          the files of R_paper/ were as committed
# Checks : one row per expert x answered vignette; the answers are those of the
#          sample that the reference values were computed on; no empty cell of a
#          characteristic x option or of a 0/1 term with one coefficient; the
#          stops of fit_mixed_logit() (no missing value, every option chosen,
#          independent terms, convergence) and of post_estimation() (a positive
#          definite Hessian)
################################################################################
# One arm per run, so that both arms can run at once, each with about half the
# cores of the computer. In a terminal (PowerShell), from the project folder:
#   $env:EES_N_WORKERS = "4"; Rscript R_paper/06_estimate_models.R fw
#   $env:EES_N_WORKERS = "4"; Rscript R_paper/06_estimate_models.R nofw
# In RStudio: Sys.setenv(EES_ARM = "fw") in the console, then "Source".
#
# The two models of the paper (Max, 2026-12-02), the same in both arms; district
# heating's option and price are in arm fw only:
#   house   the attributes of the house and the random constants, and no
#           characteristic of the expert: questions 1 and 2
#   main    `house` and every characteristic of the expert and the firm
#           (CHARACTERISTIC_TERMS and generic_terms() in functions/regressors.R):
#           question 3
# Three fits stand behind them and are no models of the paper:
#   house_without_yd, main_without_yd
#           the two without the term for a house built in 2000 at 70 kWh. The
#           term was adopted by the pooled test of 30 November 2026 on the sample
#           of then; the test on the sample of the paper is reported and decides
#           nothing (Max, 2026-12-03; README, "How models are compared").
#   facts   `main` without the block "Prices" of CHARACTERISTIC_BLOCKS: the
#           stated prices and the expected changes (Max, 2026-12-03)
# Every model has one random constant per option, normal and correlated, and the
# heat pump as the option whose utility is 0. The effects, the measures of
# heterogeneity and every exhibit are made by the scripts 07 to 09 from what this
# script saves.
#
# To add a variable: code it in functions/regressors.R, and name its term there
# (ATTRIBUTE_TERMS, or CHARACTERISTIC_TERMS with its block and its kind). This
# script takes its formulas and the count of section 3 from those lists.

source(file.path("R_paper", "setup.R"))

# 1. Settings ------------------------------------------------------------------
# The arm: the first argument on the command line, or the environment variable
# EES_ARM. commandArgs(trailingOnly = TRUE): what follows the script's name on
# the command line. Not a line to edit here, as both arms read this script at
# the same time (project profile).
arguments <- commandArgs(trailingOnly = TRUE)
arm_name <- Sys.getenv("EES_ARM")
if (length(arguments) > 0) {
  arm_name <- arguments[1]
}
if (!arm_name %in% ARMS) {
  stop("Name the arm, fw or nofw: Rscript R_paper/06_estimate_models.R fw, or ",
       "Sys.setenv(EES_ARM = \"fw\") before sourcing")
}
est_dir <- file.path(MODELS_DIR, arm_name)
dir.create(est_dir, recursive = TRUE, showWarnings = FALSE)

# The fits of this run, in this order. A fit that exists and has not changed is
# loaded, so a run can be repeated or continued. For a first night without
# `facts`, delete it here before either arm is started.
fits <- c("house_without_yd", "house", "main_without_yd", "main", "facts")
# Each fit starts from the estimates of the fit it nests, the added coefficients
# at 0, so that it cannot end below it: without that, two models of October 2026
# ended below the model they nest although mlogit reported convergence
# (fit_mixed_logit()). So the test of the term for a house built in 2000 at
# 70 kWh compares two maxima of which the larger is at least the smaller.
fit_plan <- tribble(
  ~name,              ~start_from,        ~label,
  "house_without_yd", NA,                 "The house, without a house built in 2000 at 70 kWh",
  "house",            "house_without_yd", "Model 1: the house",
  "main_without_yd",  "house_without_yd", "The house and the expert, without a house built in 2000 at 70 kWh",
  "main",             "main_without_yd",  "Model 2: the house and the expert",
  "facts",            "house",            "The house and the expert, without the prices"
)
unknown_fits <- setdiff(fits, fit_plan$name)
if (length(unknown_fits) > 0) {
  stop("No such fit: ", paste(unknown_fits, collapse = ", "))
}

# 2. Data ----------------------------------------------------------------------
experts_sample <- readRDS(file.path(CLEAN_DATA_DIR, "sample.rds"))
answers <- readRDS(file.path(CLEAN_DATA_DIR, "answers.rds"))
reference_values <- readRDS(file.path(CLEAN_DATA_DIR, "reference_values.rds"))

# The experts of the arm, with the variables that code_characteristics() reads,
# and their answers. all_of(): the columns with these names.
experts_arm <- experts_sample %>%
  filter(arm == arm_name) %>%
  select(resp_uid, all_of(characteristic_sources(arm_name)))
check_unique(experts_arm, "resp_uid")
answers_arm <- answers %>%
  filter(arm == arm_name)
options_of_arm <- ARM_OPTIONS[[arm_name]]

# The answers are those of the sample that the reference values were computed
# on, the two files being written by one run of 02_define_sample.R: the same
# short code of who is in the arm (hash(), as post_estimation() computes it for
# a model).
experts_answering <- sort(unique(as.character(answers_arm$resp_uid)),
                          method = "radix")
if (!setequal(experts_answering, as.character(experts_arm$resp_uid)) ||
    !identical(rlang::hash(experts_answering),
               reference_values$sample_hash[[arm_name]])) {
  stop("sample.rds, answers.rds and reference_values.rds do not hold the same ",
       "experts of arm ", arm_name, ": run R_paper/02_define_sample.R again")
}
message("Arm ", arm_name, ": ", nrow(experts_arm), " experts, ", nrow(answers_arm),
        " answers")

# 3. The experts behind each value of a characteristic x option ----------------
# A characteristic with a coefficient per option needs, at each of its values,
# experts who chose each option, the heat pump included: where nobody with a
# value ever chose an option, the likelihood rises without end as that
# coefficient falls, and the estimation would stop late or return a number that
# means nothing. fit_mixed_logit() checks this for a term that takes two values;
# it cannot see it for a dummy whose blanks are filled with a share, which takes
# three, or for the base value of a characteristic with three values or more. So
# the cells are counted here, from the answered values, before any estimation
# (Claude's proposal, agreed by Max, 2026-12-03).
# The rule agreed with the count: at an empty cell that one coefficient is fixed
# at 0, and the run stops if the cell is at a base value or if more than one
# characteristic is hit. Fixing a coefficient is not built, as the estimation
# core estimates every coefficient of its formula. Until it is, the run stops at
# every empty cell and names it (Claude's proposal, agreed by Max, 2026-12-04).
# Not counted: the continuous characteristics. The 0/1 terms with one
# coefficient for all options are counted in section 5, and the run stops after
# both counts.
discrete_sources <- DISCRETE_CHARACTERISTICS[names(DISCRETE_CHARACTERISTICS) %in%
                                               names(CHARACTERISTIC_TERMS)]
cells <- tibble()
for (characteristic in names(discrete_sources)) {
  values <- as.character(experts_arm[[discrete_sources[[characteristic]]]])
  for (value in unique(values[!is.na(values)])) {
    experts_with_value <- experts_arm$resp_uid[values %in% value]
    for (option_name in options_of_arm) {
      chose_option <- answers_arm$option == option_name &
        answers_arm$resp_uid %in% experts_with_value
      cells <- bind_rows(cells, tibble(
        arm = arm_name,
        characteristic = characteristic,
        value = value,
        option = option_name,
        experts = length(experts_with_value),
        experts_choosing = n_distinct(answers_arm$resp_uid[chose_option])
      ))
    }
  }
}

# 4. The data in mlogit's format -----------------------------------------------
#' From one row per state, with the source variables, to the regressors in one
#' row per state x option. A state is an answer here and a reference state or a
#' change in compute_ames(), so that every variable is coded once
#' (functions/regressors.R).
make_regressors <- function(states) {
  states <- code_attributes(states)
  states <- code_characteristics(states, reference_values, arm_name)
  expand_options(states, arm_name)
}

# Rows sorted by expert, then vignette, and the options in the order of
# ARM_OPTIONS: this order sets the Halton draws of each expert. chid: the number
# of the decision. starts_with(): the columns whose names begin so.
decisions <- answers_arm %>%
  select(resp_uid, vig_num, option, starts_with("att_")) %>%
  left_join(experts_arm, by = "resp_uid", relationship = "many-to-one") %>%
  arrange(resp_uid, vig_num) %>%
  mutate(chid = row_number())
check_unique(decisions, c("resp_uid", "vig_num"))
stopifnot(nrow(decisions) == nrow(answers_arm),
          all(decisions$option %in% options_of_arm))

choice_long <- make_regressors(decisions) %>%
  mutate(chosen = option == as.character(alternative)) %>%
  arrange(chid, alternative)
stopifnot(nrow(choice_long) == nrow(decisions) * length(options_of_arm),
          sum(choice_long$chosen) == nrow(decisions))
# dfidx(): the data indexed by decision (chid, nested in the expert, which
# panel = TRUE uses) and option
choice_data <- dfidx(choice_long,
                     idx = list(c("chid", "resp_uid"), "alternative"),
                     choice = "chosen", shape = "long")

# 5. The experts behind each side of a 0/1 term with one coefficient -----------
# Each fuel's dummies for a blank price and a blank expected change, and the
# three dummies of the expected change, have one coefficient for all options and
# enter the rows of the options whose fuel they describe (expand_options() in
# functions/regressors.R). Such a term has no finite estimate where, in the
# decisions in which it differs between the options, nobody ever chose an option
# where it is 1, or nobody ever chose one where it is 0. So two cells per term,
# counted from the rows of the decisions: the experts with the term at 1 for an
# option, and of them those who ever chose an option where it is 1 ("its
# options") and where it is 0 ("the other options"). fit_mixed_logit() checks
# only the first side, and only for a term in one option's rows; it cannot see
# the dummies of electricity, which prices two options, or the dummies of the
# expected change, which the fuels share (r-reviewer, 2026-12-05; Max,
# 2026-12-05). A term that no expert has at 1 is left to fit_mixed_logit(),
# which stops and names it. The same rule as for the characteristics: the run
# stops at every empty cell, before any estimation.
generic_dummies <- setdiff(unlist(generic_terms(arm_name), use.names = FALSE),
                           "log_price")
for (term in generic_dummies) {
  # all_of(): the column named in `term`; the decisions in which it differs
  # between the options
  term_rows <- choice_long %>%
    select(chid, resp_uid, chosen, value = all_of(term)) %>%
    group_by(chid) %>%
    filter(n_distinct(value) > 1) %>%
    ungroup()
  experts_with_term <- n_distinct(term_rows$resp_uid)
  if (experts_with_term == 0) {
    next
  }
  for (side in c(1, 0)) {
    chose_side <- term_rows$chosen & term_rows$value == side
    cells <- bind_rows(cells, tibble(
      arm = arm_name,
      characteristic = term,
      value = "1",
      option = if_else(side == 1, "its options", "the other options"),
      experts = experts_with_term,
      experts_choosing = n_distinct(term_rows$resp_uid[chose_side])
    ))
  }
}
saveRDS(cells, file.path(est_dir, "cells.rds"))
write_csv(cells, file.path(est_dir, "cells.csv"))
empty_cells <- cells %>%
  filter(experts_choosing == 0)
message("Cells of a characteristic x option and of a 0/1 term with one ",
        "coefficient: ", nrow(cells), ", the smallest with ",
        min(cells$experts_choosing), " experts (", file.path(est_dir, "cells.csv"),
        ")")
# The message names the cell, as this log stays on the secure drive. What is
# shared is check_results.txt, which shows the same cells.
if (nrow(empty_cells) > 0) {
  stop("Nobody with this value ever chose this option, so its coefficient has no ",
       "finite estimate: ",
       paste0(empty_cells$characteristic, " = ", empty_cells$value, " x ",
              empty_cells$option, collapse = "; "),
       ". Decide with Max what to do before any model is estimated. To share ",
       "the state of this run, source R_paper/check_results.R and share its file, ",
       "not this message")
}

# 6. The formulas --------------------------------------------------------------
# With one coefficient per option (after the |): the constants, the attributes
# of the house and the characteristics of the expert and the firm. With one
# coefficient for all options (before the |): the stated prices and the expected
# changes. unlist(): the elements of a list as one vector.
terms_house <- c("1", ATTRIBUTE_TERMS)
terms_expert <- unlist(CHARACTERISTIC_TERMS, use.names = FALSE)
terms_prices <- unlist(generic_terms(arm_name), use.names = FALSE)
# `facts`: the characteristics outside the block "Prices"
is_fact <- CHARACTERISTIC_BLOCKS[names(CHARACTERISTIC_TERMS)] != "Prices"
terms_facts <- unlist(CHARACTERISTIC_TERMS[is_fact], use.names = FALSE)
formulas <- list(
  house_without_yd = mixed_logit_formula(character(0), terms_house),
  house = mixed_logit_formula(character(0), c(terms_house, YEAR_X_DEMAND)),
  main_without_yd = mixed_logit_formula(terms_prices, c(terms_house, terms_expert)),
  main = mixed_logit_formula(terms_prices,
                             c(terms_house, YEAR_X_DEMAND, terms_expert)),
  facts = mixed_logit_formula(character(0),
                              c(terms_house, YEAR_X_DEMAND, terms_facts))
)

# 7. The estimation ------------------------------------------------------------
# Each fit: the estimation by simulated maximum likelihood (fit_mixed_logit()),
# then the standard errors clustered by expert, the Krinsky-Robb draws, the
# standard deviations and correlations of the constants, the fit and the
# diagnostics (post_estimation()). Each is saved as soon as it is done.
# Beside each fit, the state of the code that made it (r-reviewer, agreed by
# Max, 2026-12-04): a fit records its commit, which does not say which code ran
# if a file was changed and not committed. Asked of R_paper/ and renv.lock, with
# the files git does not track, as setup.R sources every file in functions/.
# A run loads the fits that have not changed, so the state is kept in each
# fit's folder (code_state.rds): written where this run estimated the fit and
# computed its results; removed where it computed only the results of a fit
# estimated before, so that the file shows "not recorded"; kept where it loaded
# both. record_code_state() (functions/exhibits.R) asks git, as for the list of
# exhibits.
run_started <- Sys.time()
code_state <- record_code_state()
if (!isTRUE(code_state$git_clean)) {
  message("The files of R_paper/ or renv.lock are not all as committed, or ",
          "git could not be asked: each fit estimated now records it")
}

models <- list()
fit_table <- tibble()
for (fit_name in fits) {
  plan <- fit_plan %>%
    filter(name == fit_name)
  start_model <- NULL
  if (!is.na(plan$start_from)) {
    start_model <- models[[plan$start_from]]
    if (is.null(start_model)) {
      stop("The fit ", fit_name, " starts from ", plan$start_from,
           ", which has to come before it in `fits`")
    }
  }
  model <- fit_mixed_logit(fit_name, formulas[[fit_name]], choice_data,
                           REFERENCE_OPTION, est_dir, start_from = start_model)
  results <- post_estimation(model, est_dir, label = plan$label)
  models[[fit_name]] <- model
  # The state of the code beside the fit, as above. file.mtime(): when a file
  # was last written; a file that this run wrote is not older than the run.
  model_dir <- file.path(est_dir, fit_name)
  state_file <- file.path(model_dir, "code_state.rds")
  estimated_now <- isTRUE(
    file.mtime(file.path(model_dir, "model.rds")) >= run_started
  )
  results_now <- isTRUE(
    file.mtime(file.path(model_dir, "results.rds")) >= run_started
  )
  if (estimated_now && results_now) {
    saveRDS(code_state, state_file)
  } else if (results_now && file.exists(state_file)) {
    file.remove(state_file)
  }
  fit_table <- bind_rows(fit_table, tibble(
    fit = fit_name,
    experts = results$fit$n_experts,
    answers = results$fit$n_choices,
    parameters = results$fit$n_parameters,
    log_likelihood = round(results$fit$log_likelihood, 2),
    code = results$diagnostics$code,
    minutes = results$diagnostics$minutes_estimation
  ))
}
# as.data.frame(): printed with every digit of the log-likelihood
print(as.data.frame(fit_table), row.names = FALSE)
message("Arm ", arm_name, " is done: ", est_dir,
        "\nNext, once both arms are done: R_paper/check_results.R")
