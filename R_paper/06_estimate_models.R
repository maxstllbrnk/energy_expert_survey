################################################################################
# 06_estimate_models.R — the mixed logits of the paper, for one arm of the
#                        experiment per run
# Inputs : sample.rds, answers.rds, reference_values.rds (CLEAN_DATA_DIR;
#          02_define_sample.R); REPORT_DIR/price_rule.rds (01_clean_data.R),
#          the cleaning's median of each fuel, for main_band and, in arm fw,
#          the check of 15.7
# Outputs: MODELS_DIR/<arm>/cells.rds and cells.csv: the experts behind each
#          value of a characteristic x option, and behind each side of a 0/1
#          term with one coefficient for all options (counts);
#          MODELS_DIR/<arm>/<model>/: model.rds and scores.rds, which hold data
#          of the experts, and results.rds and results.xlsx (aggregates), and
#          code_state.rds: the commit of the code that made the fit, and whether
#          the files of R_paper/ were as committed; jackknife.rds (aggregates)
#          and jackknife_moves.rds (each expert's move, data of the experts);
#          in arm nofw, newton_check.rds for `house` and `main`, and in arm fw
#          thin_check.rds for `main` (aggregates), each with the true moves of
#          the experts it left out (newton_check_moves.rds,
#          thin_check_moves.rds; data of the experts), which replace their
#          steps in jackknife.rds and jackknife_moves.rds (the steps kept
#          beside them); MODELS_DIR/<arm>/main_band/band.rds: how many stated
#          prices the band counts as not stated (counts), and the error where
#          main_band's fit or jackknife stopped, as the run goes on without
#          it; MODELS_DIR/<arm>/<main_dummies, house_complete, main_complete>/
#          robustness.rds: the same for the other robustness fits, with their
#          cells (counts);
#          MODELS_DIR/<arm>/likelihood_noise.rds: the log-likelihoods of
#          main_without_yd and main on 12 sets of fresh draws (aggregates);
#          MODELS_DIR/<arm>/nesting.rds: each fit's log-likelihood at the
#          maximum of each fit it nests, on its own simulated likelihood
#          (aggregates; step (f) of section 7);
#          in the final run (N_DRAWS_FINAL, config.R), MODELS_DIR/<arm>/mlogit/
#          <model>/: mlogit's fit on N_DRAWS_MODEL draws with its results and
#          scores, copied from the drafts' models/ where missing, while
#          MODELS_DIR/<arm>/<model>/ holds the fit on N_DRAWS_FINAL draws
#          (refine_draws()) and everything computed from it; in the final run
#          with importance sampling (IMPORTANCE_FINAL), MODELS_DIR/<arm>/plain/
#          <model>/: the fit on N_DRAWS_PLAIN plain draws with its results,
#          scores and jackknife, copied from the run on the plain draws where
#          missing, while MODELS_DIR/<arm>/<model>/ holds the fit with
#          importance sampling on N_DRAWS_FINAL draws and everything computed
#          from it
# Checks : one row per expert x answered vignette; the answers are those of the
#          sample that the reference values were computed on; no empty cell of a
#          characteristic x option or of a 0/1 term with one coefficient; the
#          stops of fit_mixed_logit() (no missing value, every option chosen,
#          independent terms, convergence) and of post_estimation() (a positive
#          definite Hessian); the experts' parts of the Hessian add up to the
#          Hessian of post_estimation(); the experts found behind a coefficient
#          on fewer than MIN_N experts are as many as its count
#          (thin_coefficient_experts()); main_band has the same decisions and
#          answers as main; no empty cell behind a robustness fit, or that fit
#          is not estimated; in the final run, the stops of refine_draws() (a
#          maximum on the new draws, no lower than its start, after at most
#          two restarts; a nested fit on the same draws, with importance
#          sampling where it carries the same proposals); in the final run with
#          importance sampling, a run on the plain draws to start from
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
# Four robustness fits come after them (ROBUSTNESS_FITS in
# functions/model_exhibits.R). 07 and 08 do not read them, and none can stop the
# run: where one stops with an error, the run goes on without it (step (d) of
# section 7).
#   main_band
#           `main`, a stated price outside half to twice the cleaning's median
#           of its fuel counted as not stated (PRICE_BAND in config.R): the
#           robustness check of the band, fitted next to Model 2, whose
#           coefficients check_results.R prints next to Model 2's; the main
#           model keeps the prices as stated (Max, 2026-12-04 and 2026-12-06,
#           decisions of 3 December, 17.6 (iv))
#   main_dummies
#           `main` and, per fuel, a dummy for a blank price and one for a blank
#           expected change (generic_terms(blank_dummies = TRUE)): how the
#           blanks were coded until 2026-12-24. With the dummy, what fills the
#           blank changes only the dummy's coefficient, so this is the earlier
#           coding of these blanks.
#   house_complete, main_complete
#           `house` and `main` on the experts who answered every question
#           behind a term of Model 2 (is_complete_case() in
#           functions/regressors.R), so that no blank is filled
#           Both are the checks of how Model 2 treats a blank, which takes the
#           arm's mean or share without a dummy (Max, 2026-12-24; README,
#           "Changes to the protocol"); 09 compares what the characteristics
#           explain under the three.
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
fits <- c("house_without_yd", "house", "main_without_yd", "main", "facts",
          "main_band", "main_dummies", "house_complete", "main_complete")
# Each fit starts from the estimates of the fit it nests, the added coefficients
# at 0, so that it cannot end below it: without that, two models of October 2026
# ended below the model they nest although mlogit reported convergence
# (fit_mixed_logit()). So the test of the term for a house built in 2000 at
# 70 kWh compares two maxima of which the larger is at least the smaller.
# main_band has Model 2's coefficients on other data: it starts from Model 2's
# estimates (values_from), without the check that the start gives the
# likelihood of the fit it starts from, which holds only on the same data
# (start_values_from of fit_mixed_logit()). So does house_complete, from Model
# 1's. main_dummies nests Model 2 on the same data, and main_complete nests
# house_complete.
# data: the decisions the fit is estimated on (section 4): "all", every
# decision of the arm; "band", the same with the band on the stated prices;
# "complete", the decisions of the experts without a blank.
# In the final run with importance sampling (IMPORTANCE_FINAL), each fit's
# draws are placed by the proposals built at the maximum on the plain draws of
# the fit in proposals_from: its own, except that Models 1 and 2 without year x
# demand take those of the same model with it, so that the test of year x
# demand compares two likelihoods on the same draws and weights (Max,
# 2026-12-08, decisions 29.6 (b) (iii)).
fit_plan <- tribble(
  ~name,              ~start_from,        ~values_from, ~proposals_from,  ~data,      ~label,
  "house_without_yd", NA,                 NA,           "house",          "all",      "The house, without a house built in 2000 at 70 kWh",
  "house",            "house_without_yd", NA,           "house",          "all",      "Model 1: the house",
  "main_without_yd",  "house_without_yd", NA,           "main",           "all",      "The house and the expert, without a house built in 2000 at 70 kWh",
  "main",             "main_without_yd",  NA,           "main",           "all",      "Model 2: the house and the expert",
  "facts",            "house",            NA,           "facts",          "all",      "The house and the expert, without the prices",
  "main_band",        NA,                 "main",       "main_band",      "band",     "Model 2, a stated price outside half to twice the median not stated",
  "main_dummies",     "main",             NA,           "main_dummies",   "all",      "Model 2 with a dummy for each blank price and blank expected change",
  "house_complete",   NA,                 "house",      "house_complete", "complete", "Model 1, the experts without a blank",
  "main_complete",    "house_complete",   NA,           "main_complete",  "complete", "Model 2, the experts without a blank"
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
# The cleaning's median of each fuel's price (01_clean_data.R), for the band of
# main_band and the check of 15.7
price_rule <- readRDS(file.path(REPORT_DIR, "price_rule.rds"))$rule
band <- list(factor = PRICE_BAND,
             median = setNames(price_rule$median, price_rule$fuel))
# What fills a blank price under the band: the mean of the log price of the
# arm's experts whose stated price lies inside it, as Model 2's blank takes the
# mean of all stated prices of the arm (reference_values$arm_values)
band$log_price_fill <- numeric(0)
# What keeps a robustness fit from being estimated, found before the
# estimation (here and in section 5), NA for nothing: the fit then stops with
# this message as its error, and the run goes on without it
robustness_stops <- setNames(rep(NA_character_, length(ROBUSTNESS_FITS)),
                             ROBUSTNESS_FITS)
for (fuel in ARM_FUELS[[arm_name]]) {
  price <- experts_arm[[paste0("price_", fuel, "_kwh")]]
  is_inside <- !is.na(price) & price >= band$median[[fuel]] / band$factor &
    price <= band$median[[fuel]] * band$factor
  if (sum(is_inside) < MIN_N) {
    robustness_stops["main_band"] <- paste0(
      "fewer than ", MIN_N, " stated prices of ", fuel, " inside the band, ",
      "behind the value that fills a blank"
    )
  }
  band$log_price_fill[fuel] <- mean(log(price[is_inside]))
}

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
# coefficient for all options are counted with them (step 2 of count_cells()),
# and the run stops after both counts (section 5).
# Each cell also names the term that is 1 at its value, as the models code it
# (code_characteristics()), and NA at the base value, so that the jackknife
# knows which coefficients compare which cells (coefficient_cells() in
# functions/jackknife.R). experts_alone: the experts who alone fill a cell; the
# check of the Newton step leaves them out, as the likelihood without them has
# no maximum. cell_members: the experts of each cell with fewer than MIN_N
# experts choosing, whose true maxima the check of the Newton step computes
# (15.3 (c)). Both stay in this session.
# The values are those of the coded experts, which keep every answer as it is
# and add the groups of the models: the heating at home is counted in the three
# groups of the models, "other" with the reference (Max, 2026-12-06), so that
# its base value is one cell. An expert with a blank is in no cell of that
# characteristic, as its terms are then at the arm's share (Max, 2026-12-24).
# One function, as the count is taken three times: for the models, on every
# expert of the arm (section 5, where an empty cell stops the run); for
# main_dummies, with the dummies for a blank; and for the fits on the complete
# cases, on the experts without a blank. At an empty cell of the last two, only
# that fit is not estimated.
discrete_sources <- DISCRETE_CHARACTERISTICS[names(DISCRETE_CHARACTERISTICS) %in%
                                               names(CHARACTERISTIC_TERMS)]

#' The experts behind each coefficient that a few experts could carry
#'
#' @param experts_coded   one row per expert, as code_characteristics() returns
#'   it
#' @param answers_counted the answers of these experts: resp_uid, option
#' @param choice_rows     their decisions in one row per decision x option
#'   (make_regressors()): chid, resp_uid, chosen, the terms in
#'   `generic_dummies` and each fuel's <fuel>_rise_na
#' @param generic_dummies the 0/1 terms with one coefficient for all options
#' @return list: cells, one row per value of a characteristic x option and per
#'   side of a term of `generic_dummies`; experts_alone, the experts who alone
#'   fill a cell; cell_members, the experts of each cell of fewer than MIN_N
#'   experts choosing
count_cells <- function(experts_coded, answers_counted, choice_rows, generic_dummies) {
  cells <- tibble()
  experts_alone <- character(0)
  cell_members <- list()

  # 1. Each value of a characteristic x option
  for (characteristic in names(discrete_sources)) {
    values <- as.character(experts_coded[[discrete_sources[[characteristic]]]])
    for (value in unique(values[!is.na(values)])) {
      has_value <- values %in% value
      experts_with_value <- experts_coded$resp_uid[has_value]
      # The term that every expert with this value has at 1; none at the base
      terms_at_1 <- c()
      for (term in CHARACTERISTIC_TERMS[[characteristic]]) {
        if (all(experts_coded[[term]][has_value] == 1)) {
          terms_at_1 <- c(terms_at_1, term)
        }
      }
      if (length(terms_at_1) > 1) {
        stop("The value ", value, " of ", characteristic, " sets several terms to 1")
      }
      term_of_value <- NA_character_
      if (length(terms_at_1) == 1) {
        term_of_value <- terms_at_1
      }
      for (option_name in options_of_arm) {
        chose_option <- answers_counted$option == option_name &
          answers_counted$resp_uid %in% experts_with_value
        choosing <- unique(answers_counted$resp_uid[chose_option])
        if (length(choosing) == 1) {
          experts_alone <- c(experts_alone, as.character(choosing))
        }
        if (length(choosing) < MIN_N) {
          cell_members[[paste(characteristic, value, option_name, sep = "|")]] <-
            as.character(choosing)
        }
        cells <- bind_rows(cells, tibble(
          arm = arm_name,
          characteristic = characteristic,
          value = value,
          term = term_of_value,
          option = option_name,
          experts = length(experts_with_value),
          experts_choosing = length(choosing)
        ))
      }
    }
  }

  # 2. Each side of a 0/1 term with one coefficient for all options: the three
  # dummies of the expected change, and for main_dummies each fuel's dummies
  # for a blank price and a blank expected change. They enter the rows of the
  # options whose fuel they describe (expand_options() in
  # functions/regressors.R). Such a term has no finite estimate where, in the
  # decisions in which it differs between the options, nobody ever chose an
  # option where it is 1, or nobody ever chose one where it is 0. So two cells
  # per term, counted from the rows of the decisions: the experts with the term
  # at 1 for an option, and of them those who ever chose an option where it is
  # 1 ("its options") and where it is 0 ("the other options").
  # fit_mixed_logit() checks only the first side, and only for a term in one
  # option's rows; it cannot see the dummies of electricity, which prices two
  # options, or the dummies of the expected change, which the fuels share
  # (r-reviewer, 2026-12-05; Max, 2026-12-05). A term that no expert has at 1
  # is left to fit_mixed_logit(), which stops and names it.
  # Since 2026-12-24 a blank expected change takes the arm's share in the three
  # dummies of the expected change: such a row is on neither side and is left
  # out of the count, which is of the experts who answered. The rows are told by
  # the answer, not by the value, as a share can be exactly 0 or 1 (r-reviewer,
  # 2026-12-24): <fuel>_rise_na is 1 in the rows of a fuel's options where its
  # expected change is a blank (expand_options()).
  is_blank_expectation <- rep(FALSE, nrow(choice_rows))
  for (fuel in ARM_FUELS[[arm_name]]) {
    is_blank_expectation <- is_blank_expectation |
      choice_rows[[paste0(fuel, "_rise_na")]] == 1
  }
  expectation_dummies <- generic_terms(arm_name)$expectations
  for (term in generic_dummies) {
    # all_of(): the column named in `term`
    term_rows <- choice_rows %>%
      select(chid, resp_uid, chosen, value = all_of(term))
    if (term %in% expectation_dummies) {
      term_rows <- term_rows[!is_blank_expectation, ]
    }
    if (!all(term_rows$value %in% c(0, 1))) {
      stop("The term ", term, " is not 0 or 1 in every row with an answer")
    }
    # The decisions in which the term differs between the options
    term_rows <- term_rows %>%
      group_by(chid) %>%
      filter(n_distinct(value) > 1) %>%
      ungroup()
    experts_with_term <- n_distinct(term_rows$resp_uid)
    if (experts_with_term == 0) {
      next
    }
    for (side in c(1, 0)) {
      chose_side <- term_rows$chosen & term_rows$value == side
      choosing <- unique(term_rows$resp_uid[chose_side])
      side_name <- if_else(side == 1, "its options", "the other options")
      if (length(choosing) == 1) {
        experts_alone <- c(experts_alone, as.character(choosing))
      }
      if (length(choosing) < MIN_N) {
        cell_members[[paste(term, "1", side_name, sep = "|")]] <- as.character(choosing)
      }
      cells <- bind_rows(cells, tibble(
        arm = arm_name,
        characteristic = term,
        value = "1",
        term = term,
        option = side_name,
        experts = experts_with_term,
        experts_choosing = length(choosing)
      ))
    }
  }
  list(cells = cells, experts_alone = experts_alone, cell_members = cell_members)
}

# 4. The data in mlogit's format -----------------------------------------------
#' From one row per state, with the source variables, to the regressors in one
#' row per state x option. A state is an answer here and a reference state or a
#' change in compute_ames(), so that every variable is coded once
#' (functions/regressors.R).
make_regressors <- function(states, band = NULL) {
  states <- code_attributes(states)
  states <- code_characteristics(states, reference_values, arm_name, band = band)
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

# The same decisions for main_band, a stated price outside the band counted as
# not stated (17.6 (iv)). The cells of section 5 are counted on Model 2's data
# only: the band only turns stated prices into blanks, and no cell counts the
# stated prices, so its cells are Model 2's. How many prices the band counts as
# not stated, per fuel, below and above it, over the experts of the arm (saved
# with the fit, section 7).
choice_long_band <- make_regressors(decisions, band = band) %>%
  mutate(chosen = option == as.character(alternative)) %>%
  arrange(chid, alternative)
stopifnot(nrow(choice_long_band) == nrow(choice_long),
          identical(choice_long_band$chosen, choice_long$chosen))
choice_data_band <- dfidx(choice_long_band,
                          idx = list(c("chid", "resp_uid"), "alternative"),
                          choice = "chosen", shape = "long")
band_counts <- tibble()
for (fuel in ARM_FUELS[[arm_name]]) {
  price <- experts_arm[[paste0("price_", fuel, "_kwh")]]
  band_counts <- bind_rows(band_counts, tibble(
    fuel = fuel,
    median = band$median[[fuel]],
    stated = sum(!is.na(price)),
    below = sum(price < band$median[[fuel]] / band$factor, na.rm = TRUE),
    above = sum(price > band$median[[fuel]] * band$factor, na.rm = TRUE)
  ))
}

# The decisions of the experts without a blank, for house_complete and
# main_complete (Max, 2026-12-24): the experts who answered every question
# behind a term of Model 2 (is_complete_case() in functions/regressors.R),
# their decisions numbered anew, the regressors coded as for every expert of
# the arm, so that the terms are centred where Model 2's are. These are data of
# robustness fits only, so an error here (no expert without a blank, say) keeps
# the two fits from being estimated and does not stop the run
# (robustness_stops, section 2). tryCatch(): runs the lines between the braces,
# and on an error returns what `error =` gives, here the error's message; the
# lines assign as they would outside it.
experts_complete <- experts_arm$resp_uid[is_complete_case(experts_arm, arm_name)]
choice_long_complete <- NULL
choice_data_complete <- NULL
complete_error <- tryCatch({
  decisions_complete <- decisions %>%
    filter(resp_uid %in% experts_complete) %>%
    mutate(chid = row_number())
  choice_long_complete <- make_regressors(decisions_complete) %>%
    mutate(chosen = option == as.character(alternative)) %>%
    arrange(chid, alternative)
  stopifnot(nrow(choice_long_complete) ==
              nrow(decisions_complete) * length(options_of_arm),
            sum(choice_long_complete$chosen) == nrow(decisions_complete),
            n_distinct(choice_long_complete$resp_uid) == length(experts_complete))
  choice_data_complete <- dfidx(choice_long_complete,
                                idx = list(c("chid", "resp_uid"), "alternative"),
                                choice = "chosen", shape = "long")
  message("The experts without a blank: ", length(experts_complete), " of ",
          nrow(experts_arm), ", with ", nrow(decisions_complete), " answers")
  NA_character_
}, error = function(e) conditionMessage(e))
robustness_stops[c("house_complete", "main_complete")] <- complete_error
# The data of each fit (fit_plan$data)
data_of_fits <- list(all = choice_data, band = choice_data_band,
                     complete = choice_data_complete)
experts_of_fits <- c(all = nrow(experts_arm), band = nrow(experts_arm),
                     complete = length(experts_complete))

# 5. The experts behind each coefficient, counted ------------------------------
# For the models: every expert of the arm, with the three dummies of the
# expected change as the 0/1 terms with one coefficient for all options
# (count_cells(), section 3). The same rule for both kinds of cell: the run
# stops at every empty cell, before any estimation.
generic_dummies <- setdiff(unlist(generic_terms(arm_name), use.names = FALSE),
                           "log_price")
coded_experts <- code_characteristics(experts_arm, reference_values, arm_name)
counted <- count_cells(coded_experts, answers_arm, choice_long, generic_dummies)
cells <- counted$cells
experts_alone <- counted$experts_alone
cell_members <- counted$cell_members
# Every characteristic has one base value, with no term at 1
base_values <- cells %>%
  filter(characteristic %in% names(discrete_sources)) %>%
  distinct(characteristic, value, term) %>%
  group_by(characteristic) %>%
  summarise(n_base = sum(is.na(term)))
if (any(base_values$n_base != 1)) {
  stop("A characteristic without exactly one base value: ",
       paste(base_values$characteristic[base_values$n_base != 1], collapse = ", "))
}

# For the robustness fits with other terms or other experts than the models:
# main_dummies, with each fuel's dummies for a blank price and a blank expected
# change counted too; house_complete and main_complete, on the experts without
# a blank. Their cells are saved beside each fit (section 7), not in cells.rds,
# which holds the cells of the models. An empty cell, or anything else that
# stops the count, keeps that fit from being estimated, and the run goes on
# (robustness_stops, section 2); house_complete has no term of the expert, so
# no cell can stop it. tryCatch(): runs the lines between the braces, and on an
# error returns what `error =` gives, here the error's message.
dummies_with_blanks <- setdiff(
  unlist(generic_terms(arm_name, blank_dummies = TRUE), use.names = FALSE),
  "log_price"
)
cells_of_robustness <- list()
for (fit_name in c("main_dummies", "main_complete")) {
  # The decisions of the experts without a blank could not be built
  if (!is.na(robustness_stops[fit_name])) {
    next
  }
  count_error <- tryCatch({
    if (fit_name == "main_dummies") {
      counted <- count_cells(coded_experts, answers_arm, choice_long,
                             dummies_with_blanks)
    } else {
      counted <- count_cells(
        coded_experts %>% filter(resp_uid %in% experts_complete),
        answers_arm %>% filter(resp_uid %in% experts_complete),
        choice_long_complete, generic_dummies
      )
    }
    cells_of_robustness[[fit_name]] <- counted$cells
    empty <- counted$cells %>%
      filter(experts_choosing == 0)
    if (nrow(empty) > 0) {
      stop("nobody with this value ever chose this option, so its coefficient ",
           "has no finite estimate: ",
           paste0(empty$characteristic, " = ", empty$value, " x ", empty$option,
                  collapse = "; "))
    }
    NA_character_
  }, error = function(e) conditionMessage(e))
  robustness_stops[fit_name] <- count_error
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
# The robustness fits: Model 2's formula on other data (main_band,
# main_complete), Model 1's (house_complete), and Model 2's with each fuel's
# dummies for a blank price and a blank expected change (main_dummies)
formulas$main_band <- formulas$main
formulas$main_dummies <- mixed_logit_formula(
  unlist(generic_terms(arm_name, blank_dummies = TRUE), use.names = FALSE),
  c(terms_house, YEAR_X_DEMAND, terms_expert)
)
formulas$house_complete <- formulas$house
formulas$main_complete <- formulas$main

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

# The final run (N_DRAWS_FINAL in config.R; Max, 2026-12-07, decisions of 3
# December, 26.5 (a)): mlogit estimates each fit on N_DRAWS_MODEL draws, as in
# the drafts, in models/<arm>/mlogit/, each from mlogit's fit it nests, and
# post_estimation() there gives the Hessian at that maximum. refine_draws()
# (functions/refine_draws.R) then moves the maximum to that on N_DRAWS_FINAL
# draws, from the better of mlogit's maximum and the nested fit's maximum on
# the new draws, and every later step takes the fits on the new draws. The
# drafts' fits and their results are copied into mlogit/ first, where it lacks
# them, so that they load where nothing changed: their fingerprints decide, a
# fit that changed is estimated again in mlogit/, and the drafts' folder is
# only read. In the drafts' run, mlogit's fits are the fits.
final_run <- !is.na(N_DRAWS_FINAL)
mlogit_dir <- est_dir
plain_dir <- est_dir
# The final run with importance sampling (IMPORTANCE_FINAL; Max, 2026-12-08,
# decisions 29.6 and 31) starts from the final run on the plain draws, whose
# fits it copies, as that run copies the drafts': mlogit's fits into
# models/<arm>/mlogit/, and the fits on N_DRAWS_PLAIN plain draws, with their
# results and jackknives, into models/<arm>/plain/ (plain_dir). They load where
# nothing changed; a fit that changed is estimated again there, and the run on
# the plain draws is only read. Every fit it reports is then estimated with
# importance sampling on N_DRAWS_FINAL draws (step (c) below), which may be
# more than the plain maxima's, as they only place the draws (decisions 32.4).
copy_plan <- tibble()
if (final_run) {
  mlogit_dir <- file.path(est_dir, "mlogit")
  mlogit_source <- file.path(DRAFTS_MODELS_DIR, arm_name)
  if (IMPORTANCE_FINAL) {
    mlogit_source <- file.path(START_MODELS_DIR, arm_name, "mlogit")
  }
  copy_plan <- bind_rows(copy_plan, tibble(
    from = mlogit_source, to = mlogit_dir,
    files = list(c("model.rds", "results.rds", "scores.rds", "code_state.rds"))
  ))
}
if (IMPORTANCE_FINAL) {
  plain_dir <- file.path(est_dir, START_FITS_FOLDER)
  if (!dir.exists(file.path(START_MODELS_DIR, arm_name))) {
    stop("The final run with importance sampling starts from the final run on ",
         N_DRAWS_PLAIN, " plain draws (EES_PLAIN_DRAWS), and there is none in ",
         file.path(START_MODELS_DIR, arm_name), ": run it first, without EES_IMPORTANCE")
  }
  copy_plan <- bind_rows(copy_plan, tibble(
    from = file.path(START_MODELS_DIR, arm_name), to = plain_dir,
    files = list(c("model.rds", "results.rds", "scores.rds", "code_state.rds",
                   "jackknife.rds", "jackknife_moves.rds"))
  ))
}
for (k in seq_len(nrow(copy_plan))) {
  for (fit_name in fits) {
    for (file_name in copy_plan$files[[k]]) {
      from <- file.path(copy_plan$from[k], fit_name, file_name)
      to <- file.path(copy_plan$to[k], fit_name, file_name)
      if (file.exists(from) && !file.exists(to)) {
        dir.create(dirname(to), recursive = TRUE, showWarnings = FALSE)
        # file.copy(): FALSE where the copy failed; the fit is then estimated
        # again, which costs time, not the result. copy.date = TRUE: the copy
        # keeps the date of its source, so that step (e) does not take a copied
        # fit for one this run estimated and give it this run's state of the
        # code (r-reviewer, 2026-12-08)
        if (!file.copy(from, to, copy.date = TRUE)) {
          message("Could not copy ", from, ": ", fit_name, " is estimated again")
        }
      }
    }
  }
}

# (a) The fits on the plain draws: mlogit's, and in the final runs each moved
# to its maximum on N_DRAWS_PLAIN draws (refine_draws()), in plain_dir. In the
# drafts' run and the final run on the plain draws these are the fits; in the
# final run with importance sampling they are the starts of step (c). Each
# starts from the fit it nests (fit_plan), mlogit from mlogit's fit, on the
# same draws, as fit_mixed_logit() checks the log-likelihood at the start on
# its own draws; refine_draws() also tries the nested fit's maximum on the new
# draws (nested_model). The robustness fits come after all of them (step (d)).
fits_main <- setdiff(fits, ROBUSTNESS_FITS)
models_mlogit <- list()
models_plain <- list()
results_plain <- list()
for (fit_name in fits_main) {
  plan <- fit_plan %>%
    filter(name == fit_name)
  start_model <- NULL
  nested_model <- NULL
  if (!is.na(plan$start_from)) {
    start_model <- models_mlogit[[plan$start_from]]
    nested_model <- models_plain[[plan$start_from]]
    if (is.null(start_model)) {
      stop("The fit ", fit_name, " starts from ", plan$start_from,
           ", which has to come before it in `fits`")
    }
  }
  model <- fit_mixed_logit(fit_name, formulas[[fit_name]], choice_data,
                           REFERENCE_OPTION, mlogit_dir, start_from = start_model)
  models_mlogit[[fit_name]] <- model
  if (final_run) {
    results_mlogit <- post_estimation(model, mlogit_dir, label = plan$label)
    model <- refine_draws(model, results_mlogit, plain_dir, N_DRAWS_PLAIN,
                          nested = nested_model)
  }
  models_plain[[fit_name]] <- model
  results_plain[[fit_name]] <- post_estimation(model, plain_dir, label = plan$label)
}
models <- models_plain
results_of_fit <- results_plain

# (b) The proposals of importance sampling, in the final run with it: each
# expert's proposal at the maximum on the plain draws of the fit in
# proposals_from (importance_proposals(), functions/importance_sampling.R),
# with the mirror decided by that fit's jackknife standard errors on the
# plain draws, as the pilot decided it (decisions 29). The jackknife loads
# where it was copied with its fit (with the true maxima of the run on the
# plain draws); a fit on the plain draws estimated again here gets the
# jackknife of its steps. The proposals read the data of the likelihood, not
# its draws, so they are built on one draw per expert (call$R), which saves
# the memory of the draws.
proposals_of <- list()
build_proposals <- function(source_fit) {
  jackknife_plain <- jackknife_experts(models_plain[[source_fit]], results_plain[[source_fit]])
  model_small <- models_plain[[source_fit]]
  model_small$call$R <- 1
  proposals <- importance_proposals(coef(model_small), prepare_likelihood(model_small),
                                    se = sqrt(diag(jackknife_plain$vcov)))
  proposals$built_at <- source_fit
  message("Proposals of ", source_fit, ": the last diagonal element of L ",
          round(proposals$last_ratio, 2), " jackknife standard errors from 0, ",
          if (proposals$mirror_last) "with" else "without", " the mirror; ",
          sum(proposals$gradient_at_mode > IMPORTANCE_MODE_TOLERANCE),
          " experts' modes not found well")
  proposals
}

# (c) The fits with importance sampling, in the final run with it: each from
# its maximum on the plain draws, or from the maximum of the fit it nests with
# importance sampling where that is higher on this fit's likelihood
# (refine_draws() with proposals), in est_dir. These are the fits the run
# reports, and every later step takes them (Max, 2026-12-08, decisions 31).
if (IMPORTANCE_FINAL) {
  models <- list()
  results_of_fit <- list()
  for (fit_name in fits_main) {
    plan <- fit_plan %>%
      filter(name == fit_name)
    if (is.null(proposals_of[[plan$proposals_from]])) {
      proposals_of[[plan$proposals_from]] <- build_proposals(plan$proposals_from)
    }
    nested_model <- NULL
    if (!is.na(plan$start_from)) {
      nested_model <- models[[plan$start_from]]
    }
    models[[fit_name]] <- refine_draws(models_plain[[fit_name]], results_plain[[fit_name]],
                                       est_dir, N_DRAWS_FINAL, nested = nested_model,
                                       proposals = proposals_of[[plan$proposals_from]])
    results_of_fit[[fit_name]] <- post_estimation(models[[fit_name]], est_dir,
                                                  label = plan$label)
  }
}

# (d) The robustness fits (ROBUSTNESS_FITS), which 07 and 08 do not read:
# where a fit or its results stop with an error, the error is reported and
# saved beside the fit (ROBUSTNESS_INFO_FILE: band.rds for main_band,
# robustness.rds for the others), and the run goes on without it, so that it
# cannot cost the night's other results (r-reviewer, 2026-12-06). A fit that
# section 2 or 5 found not to be estimable (robustness_stops) stops with that
# message, and so does a fit whose start has stopped.
# Each starts as fit_plan says: main_band and house_complete from the
# estimates of Models 2 and 1 on other data (values_from), so that in the
# final runs their maxima on the new draws start from mlogit's only, as they
# nest no fit; main_dummies from Model 2 and main_complete from
# house_complete, which they nest on the same data (start_from), as the fits
# of step (a). In the final run with importance sampling, a fit on the plain
# draws and its fit with importance sampling are both inside, each fit with
# proposals of its own. tryCatch(): runs the lines between the braces, and on
# an error returns what `error =` gives, the error's message; the lines assign
# as they would outside it.
for (fit_name in intersect(fits, ROBUSTNESS_FITS)) {
  plan <- fit_plan %>%
    filter(name == fit_name)
  fit_error <- tryCatch({
    if (!is.na(robustness_stops[[fit_name]])) {
      stop(robustness_stops[[fit_name]])
    }
    start_model <- NULL
    values_model <- NULL
    nested_plain <- NULL
    nested_importance <- NULL
    if (!is.na(plan$start_from)) {
      start_model <- models_mlogit[[plan$start_from]]
      nested_plain <- models_plain[[plan$start_from]]
      nested_importance <- models[[plan$start_from]]
      if (is.null(start_model) || is.null(nested_importance)) {
        stop("it starts from ", plan$start_from, ", which this run does not hold")
      }
    }
    if (!is.na(plan$values_from)) {
      values_model <- models_mlogit[[plan$values_from]]
      if (is.null(values_model)) {
        stop("it starts from the estimates of ", plan$values_from,
             ", which this run does not hold")
      }
    }
    model <- fit_mixed_logit(fit_name, formulas[[fit_name]],
                             data_of_fits[[plan$data]], REFERENCE_OPTION, mlogit_dir,
                             start_from = start_model,
                             start_values_from = values_model)
    models_mlogit[[fit_name]] <- model
    if (final_run) {
      results_mlogit <- post_estimation(model, mlogit_dir, label = plan$label)
      model <- refine_draws(model, results_mlogit, plain_dir, N_DRAWS_PLAIN,
                            nested = nested_plain)
    }
    models_plain[[fit_name]] <- model
    results_plain[[fit_name]] <- post_estimation(model, plain_dir, label = plan$label)
    models[[fit_name]] <- models_plain[[fit_name]]
    results_of_fit[[fit_name]] <- results_plain[[fit_name]]
    if (IMPORTANCE_FINAL) {
      proposals_of[[fit_name]] <- build_proposals(fit_name)
      models[[fit_name]] <- refine_draws(models_plain[[fit_name]],
                                         results_plain[[fit_name]],
                                         est_dir, N_DRAWS_FINAL,
                                         nested = nested_importance,
                                         proposals = proposals_of[[fit_name]])
      results_of_fit[[fit_name]] <- post_estimation(models[[fit_name]], est_dir,
                                                    label = plan$label)
    }
    NA_character_
  }, error = function(e) conditionMessage(e))
  # Beside the fit: the error if there was one, the experts it is estimated
  # on, its cells where they are not the models' (section 5; counts), and the
  # fingerprints of the results it is shown next to, so that check_results.R
  # and 09 can tell a file of an earlier run (section 8 adds the error of the
  # jackknife, if any). For main_band also how many prices the band counts as
  # not stated (counts).
  fit_info <- list(fit = fit_name, n_experts = experts_of_fits[[plan$data]],
                   error = fit_error, jackknife_error = NA_character_,
                   cells = cells_of_robustness[[fit_name]],
                   fingerprint_house = results_of_fit$house$fingerprint,
                   fingerprint_main = results_of_fit$main$fingerprint,
                   fingerprint = NA_character_)
  if (fit_name == "main_band") {
    fit_info$factor <- band$factor
    fit_info$counts <- band_counts
  }
  info_file <- file.path(est_dir, fit_name, ROBUSTNESS_INFO_FILE[[fit_name]])
  dir.create(file.path(est_dir, fit_name), recursive = TRUE, showWarnings = FALSE)
  if (is.na(fit_error)) {
    fit_info$fingerprint <- results_of_fit[[fit_name]]$fingerprint
  } else {
    message(fit_name, " stopped with an error, and the run goes on without it (",
            ROBUSTNESS_INFO_FILE[[fit_name]], " says so): ", fit_error)
    fits <- setdiff(fits, fit_name)
    models_mlogit[[fit_name]] <- NULL
    models_plain[[fit_name]] <- NULL
    models[[fit_name]] <- NULL
    results_of_fit[[fit_name]] <- NULL
  }
  saveRDS(fit_info, info_file)
}

# (e) Beside each fit the run reports, the state of the code that made it, as
# above, and a table of the fits
fit_table <- tibble()
for (fit_name in fits) {
  model_dir <- file.path(est_dir, fit_name)
  results <- results_of_fit[[fit_name]]
  # The state of the code beside the fit, as above. file.mtime(): when a file
  # was last written; a file that this run wrote is not older than the run.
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
# In the final run, mlogit's fits served only as starts, and in the final run
# with importance sampling the fits on the plain draws too. Beside each that
# this run estimated in mlogit/ (or plain/), the state of the code, as beside
# the fits above (a fit copied from the drafts, or from the run on the plain
# draws, brings its own); then they are let go, as the R sessions of the
# jackknife and of the fresh draws below need the memory (r-reviewer,
# 2026-12-07)
if (final_run) {
  start_folders <- list(list(dir = mlogit_dir, fits = names(models_mlogit)))
  if (IMPORTANCE_FINAL) {
    start_folders[[2]] <- list(dir = plain_dir, fits = names(models_plain))
  }
  for (folder in start_folders) {
    for (fit_name in folder$fits) {
      start_model_file <- file.path(folder$dir, fit_name, "model.rds")
      if (isTRUE(file.mtime(start_model_file) >= run_started)) {
        saveRDS(code_state, file.path(folder$dir, fit_name, "code_state.rds"))
      }
    }
  }
}
rm(models_mlogit, models_plain, results_plain)
invisible(gc())

# (f) Each fit against the fits it nests (FIT_NESTS, functions/model_exhibits.R),
# on its own simulated likelihood: its log-likelihood at the maximum of the fit
# it nests, the coefficients it adds at 0, which its maximum cannot lie below
# (Max, 2026-12-09, decisions 34.3 (i)). On plain draws every fit has the same
# draws, and that is the nested fit's own log-likelihood. With importance
# sampling each fit places its draws by its own proposals, but for the fits
# without year x demand, which carry those of the same model with it (29.6 (b)
# (iii)); so a fit's own log-likelihood against the nested fit's own compares
# two simulated likelihoods, and could fall below it by the simulation alone.
# Saved in nesting.rds with the fingerprints of both fits' results, which 07's
# tab_fit and section 7 of check_results.R read (nested_fit_gains()). Loaded
# where no fit of it has changed; one evaluation of the likelihood per pair,
# with one fit's draws in memory at a time.
nesting_file <- file.path(est_dir, "nesting.rds")
nesting_pairs <- tibble()
for (larger in names(FIT_NESTS)) {
  for (smaller in FIT_NESTS[[larger]]) {
    if (larger %in% fits_main && smaller %in% fits_main) {
      nesting_pairs <- bind_rows(nesting_pairs, tibble(smaller = smaller, larger = larger))
    }
  }
}
# The fingerprints of the results and of the fits, the latter covering the
# draws and the proposals of each likelihood (refine_draws())
fit_fingerprints <- list()
for (fit_name in unique(c(nesting_pairs$smaller, nesting_pairs$larger))) {
  fit_fingerprints[[fit_name]] <- c(results_of_fit[[fit_name]]$fingerprint,
                                    models[[fit_name]]$fit_info$fingerprint)
}
nesting_fingerprint <- rlang::hash(list(nesting_pairs, fit_fingerprints,
                                        "on the larger fit's simulated likelihood"))
if (!file.exists(nesting_file) ||
    !identical(readRDS(nesting_file)$fingerprint, nesting_fingerprint)) {
  nesting <- tibble()
  for (larger in unique(nesting_pairs$larger)) {
    prepared <- prepare_likelihood(models[[larger]])
    theta_larger <- coef(models[[larger]])
    for (smaller in nesting_pairs$smaller[nesting_pairs$larger == larger]) {
      theta_smaller <- coef(models[[smaller]])
      not_in_larger <- setdiff(names(theta_smaller), names(theta_larger))
      if (length(not_in_larger) > 0) {
        stop("Model ", larger, " does not nest ", smaller, ", which also has: ",
             paste(not_in_larger, collapse = ", "))
      }
      theta_at_smaller <- setNames(numeric(length(theta_larger)), names(theta_larger))
      theta_at_smaller[names(theta_smaller)] <- theta_smaller
      log_likelihood_at_smaller <- simulated_likelihood(theta_at_smaller, prepared,
                                                        want_scores = FALSE)$log_likelihood
      log_likelihood_larger <- results_of_fit[[larger]]$fit$log_likelihood
      log_likelihood_smaller <- results_of_fit[[smaller]]$fit$log_likelihood
      nesting <- bind_rows(nesting, tibble(
        smaller = smaller,
        larger = larger,
        # identical(): both on plain draws, without proposals, or both with
        # the same ones
        same_draws = identical(models[[smaller]]$importance, models[[larger]]$importance),
        log_likelihood_smaller = log_likelihood_smaller,
        log_likelihood_larger = log_likelihood_larger,
        log_likelihood_smaller_on_larger = log_likelihood_at_smaller,
        gain = log_likelihood_larger - log_likelihood_at_smaller,
        gain_across = log_likelihood_larger - log_likelihood_smaller,
        fingerprint_smaller = results_of_fit[[smaller]]$fingerprint,
        fingerprint_larger = results_of_fit[[larger]]$fingerprint
      ))
    }
    rm(prepared)
    invisible(gc())
  }
  saveRDS(list(pairs = nesting, fingerprint = nesting_fingerprint), nesting_file)
}
nesting <- readRDS(nesting_file)$pairs
message("Each fit against the fits it nests, on its own likelihood (gain) and against ",
        "their own log-likelihoods (gain_across):")
print(as.data.frame(nesting %>%
                      select(smaller, larger, same_draws, gain, gain_across)),
      row.names = FALSE)

# 8. The jackknife, its checks, and the noise of the test of year x demand ----
# (a) The jackknife over experts (CV3) of every fit, next to the sandwich (Max,
# 2026-12-04; README, "Changes to the protocol"): each expert's move by one
# Newton step from the estimate, from that expert's part of the Hessian, so that
# no model is estimated again (functions/jackknife.R). A fit whose results have
# not changed loads its jackknife.
# (b) Its checks, which maximise the likelihood without a few experts, the
# other experts' draws kept, side by side on N_WORKERS R sessions. Never
# without an expert who alone fills a count behind a coefficient (a cell of
# 06, December's count, the mixers of an option), as the likelihood without
# that expert has no maximum (14.4).
#   - In arm nofw, Models 1 and 2 (NEWTON_CHECK in config.R; decisions of 3
#     December, 14.2, and 15.3 (c), agreed by Max on 2026-12-06): every expert
#     in a cell of fewer than MIN_N experts behind a coefficient
#     (thin_coefficient_experts()), the three with the largest moves, and 20
#     drawn at random from the others.
#   - In arm fw's Model 2, the element of L that few experts carry (THIN_CHECK
#     in config.R; 15.7 (b) and 17.6 (i)): without each of the experts who
#     carry half of its jackknife variance, at most eight, and without all of
#     them together; and counts of their stated prices of the two fuels
#     against the band around the cleaning's median.
# (c) The true maxima replace those experts' steps in the jackknife that 07 to
# 09 draw from, where they converged (jackknife_with_maxima(); Max, 2026-12-06,
# 17.6 (ii) (b); README, "Changes to the protocol", 2026-12-06). Every fit
# passes through it, so that each jackknife.rds says which maxima it holds.
jackknife_table <- tibble()
for (fit_name in fits) {
  if (fit_name %in% ROBUSTNESS_FITS) {
    # As for its fit (section 7): an error in the jackknife of a robustness fit
    # is reported and saved beside it (band.rds or robustness.rds), its
    # jackknife of an earlier run removed, and the run goes on. No check of (b)
    # applies to a robustness fit.
    jackknife_error <- tryCatch({
      jackknife <- jackknife_experts(models[[fit_name]], results_of_fit[[fit_name]])
      jackknife <- jackknife_with_maxima(results_of_fit[[fit_name]], jackknife)
      NA_character_
    }, error = function(e) conditionMessage(e))
    if (!is.na(jackknife_error)) {
      info_file <- file.path(est_dir, fit_name, ROBUSTNESS_INFO_FILE[[fit_name]])
      fit_info <- readRDS(info_file)
      fit_info$jackknife_error <- jackknife_error
      saveRDS(fit_info, info_file)
      for (stale in c("jackknife.rds", "jackknife_moves.rds")) {
        stale_file <- file.path(est_dir, fit_name, stale)
        if (file.exists(stale_file)) {
          file.remove(stale_file)
        }
      }
      message("The jackknife of ", fit_name, " stopped with an error, and the run ",
              "goes on without it (", ROBUSTNESS_INFO_FILE[[fit_name]],
              " says so): ", jackknife_error)
      next
    }
  } else {
    jackknife <- jackknife_experts(models[[fit_name]], results_of_fit[[fit_name]])
    checks <- list()
    # The experts who alone fill a count behind a coefficient are never left
    # out (14.4): those of 06's cells (experts_alone), and those of December's
    # counts and of the mixers of an option, which thin_coefficient_experts()
    # finds (r-reviewer, 2026-12-06)
    thin <- NULL
    exclude <- unique(experts_alone)
    if ((arm_name == NEWTON_CHECK$arm && fit_name %in% NEWTON_CHECK$fits) ||
        (arm_name == THIN_CHECK$arm && fit_name == THIN_CHECK$fit)) {
      thin <- thin_coefficient_experts(results_of_fit[[fit_name]], cells, cell_members,
                                       choice_long, answers_arm)
      exclude <- unique(c(experts_alone, thin$alone))
    }
    if (arm_name == NEWTON_CHECK$arm && fit_name %in% NEWTON_CHECK$fits) {
      message("Model ", fit_name, ": ", length(thin$experts), " experts in the cells ",
              "of fewer than ", MIN_N, " experts behind ",
              n_distinct(thin$counts$parameter), " coefficients")
      checks$newton <- newton_check(models[[fit_name]], results_of_fit[[fit_name]],
                                    jackknife, exclude = exclude,
                                    thin_experts = thin$experts,
                                    n_largest = NEWTON_CHECK$n_largest,
                                    n_random = NEWTON_CHECK$n_random)
    }
    if (arm_name == THIN_CHECK$arm && fit_name == THIN_CHECK$fit) {
      checks$thin <- thin_element_check(models[[fit_name]], results_of_fit[[fit_name]],
                                        jackknife, THIN_CHECK$element,
                                        experts_sample %>% filter(arm == arm_name),
                                        price_rule, exclude = exclude,
                                        share = THIN_CHECK$share,
                                        max_experts = THIN_CHECK$max_experts,
                                        band = THIN_CHECK$band)
    }
    jackknife <- jackknife_with_maxima(results_of_fit[[fit_name]], jackknife, checks)
  }
  largest_change <- NA_real_
  if (!is.null(jackknife$change)) {
    largest_change <- round(100 * jackknife$change$largest_se_change, 1)
  }
  jackknife_table <- bind_rows(jackknife_table, tibble(
    fit = fit_name,
    minutes = jackknife$minutes,
    not_positive_definite = jackknife$not_positive_definite,
    # the median ratio of the jackknife's to the sandwich's standard error
    median_ratio = round(median(jackknife$se$se_jackknife / jackknife$se$se_sandwich), 3),
    # the experts whose true maxima replace their steps, and the largest
    # change of a standard error, in % (the verdict of 14.16.2 (c))
    maxima = jackknife$replaced,
    largest_change_pct = largest_change
  ))
}
print(as.data.frame(jackknife_table), row.names = FALSE)

# (d) The noise of the likelihood ratio of year x demand, main_without_yd
# against main, on 12 sets of fresh draws, for the pooled test on the paper's
# sample, which is reported and decides nothing (README, 2026-12-03). Loaded if
# neither fit has changed.
if (all(c("main_without_yd", "main") %in% fits)) {
  noise_file <- file.path(est_dir, "likelihood_noise.rds")
  noise_fits <- c("main_without_yd", "main")
  noise_fingerprint <- rlang::hash(list(
    results_of_fit$main_without_yd$fingerprint, results_of_fit$main$fingerprint,
    "12 sets of shifted Halton draws"
  ))
  if (!file.exists(noise_file) ||
      !identical(readRDS(noise_file)$fingerprint, noise_fingerprint)) {
    # In the final run, each R session held the fit's draws, the Halton
    # sequences and one set of shifted draws: about 2.5 GB in arm fw on 5,000
    # draws (scaled from a scratch measurement on the synthetic data, not
    # kept). So two sessions there, a few minutes longer (r-reviewer,
    # 2026-12-07); the values do not depend on the number of sessions. Since
    # 8 December the sessions get neither the fit's draws nor the sequences:
    # each makes a set's draws itself and, with importance sampling, lets them
    # go once they are moved to the proposals (fresh_log_likelihood(), which
    # gives the memory measured).
    noise_workers <- N_WORKERS
    if (final_run) {
      noise_workers <- min(2, N_WORKERS)
    }
    values <- likelihood_noise(models[noise_fits], results_of_fit[noise_fits],
                               n_workers = noise_workers)
    lr_fresh <- 2 * (values[, "main"] - values[, "main_without_yd"])
    saveRDS(list(log_likelihoods = values, lr = lr_fresh, sd = sd(lr_fresh),
                 fingerprint = noise_fingerprint),
            noise_file)
  }
  message("The likelihood ratio of year x demand on fresh draws: SD ",
          round(readRDS(noise_file)$sd, 2))
}
message("Arm ", arm_name, " is done: ", est_dir,
        "\nNext, once both arms are done: R_paper/07_house_effects.R, ",
        "08_heterogeneity.R, 09_explained.R, then R_paper/check_results.R")
