################################################################################
# test_paper_equivalence.R — the scripts of the paper (R_paper/) against the
#                            scripts of the run of December 2026 (R/): the same
#                            cleaned data and the same regressors, apart from
#                            the changes decided on 3, 6, 14 and 24 December
#                            2026
# Inputs : the cleaned data of both: CLEAN_DATA_DIR (R/run_cleaning.R) and
#          SECURE_DIR/<PAPER_FOLDER>/data (R_paper/01_clean_data.R; PAPER_FOLDER
#          of R_paper/config.R, paper_261224/ since 2026-12-24), with its
#          reference values for the households advised (B);
#          R/estimation/*_grouped.R and R_paper/06_estimate_models.R, of which
#          only the settings, the formulas, make_regressors() and the long data
#          are evaluated, so nothing is estimated; for (D), the results of
#          December's models r1_yd and r2_yd
#          (OUTPUT_DIR/<folder>/<model>/results.rds: their estimates and
#          log-likelihood, aggregates). No saved model is read (project profile:
#          a test reads models on synthetic data only).
# Outputs: one line per check in the log: PASS or FAIL, names of columns, and
#          counts of experts, however small, as a count assigns no answer to an
#          expert (Max, 2026-12-04). No answer and no respondent ID, so the log
#          may be shared. Stops at the end if a check failed.
# Checks : (A) survey_main, vignettes_long and vignettes are the same in both;
#          experts differs only in the columns that were changed, named
#          exactly, and there only as intended, and has ten new columns, named
#          exactly. (B) On the data and the sample of December,
#          make_regressors() of R_paper/06_estimate_models.R gives the columns
#          that make_regressors() of each grouped script gives, once it is
#          given December's fill of a blank price and a blank expected change
#          (the sample's mean price and "about the same"; what fills a blank
#          since 24 December 2026 is tested in R_paper/tests/test_pipeline.R);
#          the formulas hold the same terms, apart from "heard of the carbon
#          price", the three terms changed on 6 December 2026, the two terms of
#          the households advised added on 14 December 2026, and the dummies
#          for a blank and the course's term, changed on 24 December 2026, and
#          the revenue's term, added that day (below), and `facts` is `main`
#          without the prices. (C) mlogit gets
#          the same design matrix, index and choices, apart from the columns of
#          those terms, each by its exact name. (D) At December's estimates,
#          the new regressors give December's log-likelihood, so December's
#          models stand on these data and this coding; the columns of the terms
#          the paper changed or left out are December's there. (E) The function
#          files that R_paper/ copies without a change are the same as in
#          R/functions/.
################################################################################
# On the real data, after R_paper/01_clean_data.R: source this script, from the
# project root. It changes nothing. (D) evaluates the likelihood of December's
# four models once each, with the draws of the full run, which takes some
# minutes.
# On synthetic data (CLAUDECODE=1), so that both cleanings read the same raw
# stage:
#   Rscript R_paper/tests/simulate_data.R
#   Rscript R_paper/01_clean_data.R
#   copy survey_main.rds and vignettes_long.rds from SECURE_DIR/paper_261224/data to
#   CLEAN_DATA_DIR, then Rscript R/run_cleaning.R
#   Rscript tests/test_paper_equivalence.R
# This test goes when the scripts of December do.

source(file.path("R", "setup.R"))
# The coding functions of the paper, next to the functions of R/: the file
# defines only names that R/ does not use
source(file.path("R_paper", "functions", "regressors.R"), encoding = "UTF-8")
# The folder of the paper's runs, PAPER_FOLDER of R_paper/config.R (paper_261224
# since 2026-12-24), read from that file without running the rest of it, which
# would set the folders of R/ anew: parse() gives the expressions of a file
# without running them, eval() runs the one assignment to PAPER_FOLDER
paper_config <- new.env()
for (expression in as.list(parse(file.path("R_paper", "config.R"), encoding = "UTF-8",
                                 keep.source = FALSE))) {
  if (is.call(expression) && identical(expression[[1]], as.name("<-")) &&
      identical(expression[[2]], as.name("PAPER_FOLDER"))) {
    eval(expression, paper_config)
  }
}
paper_data_dir <- file.path(SECURE_DIR, paper_config$PAPER_FOLDER, "data")

#' One line of the log, and whether the check passed
check <- function(label, passed) {
  passed <- isTRUE(passed)
  cat(sprintf("%-92s %s\n", label, if (passed) "PASS" else "FAIL"))
  passed
}
#' A count of experts as the log shows it, however small (Max, 2026-12-04)
shown <- function(n) {
  format(n, big.mark = ",")
}
outcomes <- logical(0)

# A. The cleaned data ----------------------------------------------------------
cat("\nA. The cleaned data\n")
#' The columns that two versions of a data set share and that are not the same,
#' value for value. Column by column, as a data set read from a file can carry
#' attributes of the reading that differ although every value is the same.
columns_that_differ <- function(old_data, new_data) {
  differing <- character(0)
  for (column in intersect(names(old_data), names(new_data))) {
    if (!identical(old_data[[column]], new_data[[column]])) {
      differing <- c(differing, column)
    }
  }
  differing
}
for (file_name in c("survey_main.rds", "vignettes_long.rds", "vignettes.rds")) {
  old_data <- readRDS(file.path(CLEAN_DATA_DIR, file_name))
  new_data <- readRDS(file.path(paper_data_dir, file_name))
  differing <- columns_that_differ(old_data, new_data)
  if (length(differing) > 0) {
    cat("   Columns of", file_name, "that differ:", differing, "\n")
  }
  outcomes <- c(outcomes, check(
    paste(file_name, "has the same columns, rows and values in both"),
    identical(names(old_data), names(new_data)) &&
      nrow(old_data) == nrow(new_data) && length(differing) == 0
  ))
}
old_experts <- readRDS(file.path(CLEAN_DATA_DIR, "experts.rds"))
new_experts <- readRDS(file.path(paper_data_dir, "experts.rds"))
new_vignettes <- readRDS(file.path(paper_data_dir, "vignettes.rds"))
new_vignettes_long <- readRDS(file.path(paper_data_dir, "vignettes_long.rds"))
outcomes <- c(outcomes, check(
  "experts.rds: the same persons in the same order",
  identical(old_experts$resp_uid, new_experts$resp_uid)
))
# The new columns, by their exact names: the employees as answered (3
# December), the households advised as answered up to HOUSEHOLDS_MAX (14 and 18
# December), the two columns of their term in Model 2 (14 December), the log
# of the middle of the revenue class (24 December) and, per energy carrier,
# whether the narrower bounds of the stated prices newly remove the answer (24
# December; the carriers of PRICE_FUELS in the paper's cleaning)
price_fuels <- c("gas", "hpelec", "dh", "oil", "pellet")
new_expert_columns <- c("firm_employees_valid", "adv_households_valid", "log_households",
                        "households_not_asked", "log_revenue",
                        paste0("price_", price_fuels, "_newly_unusable"))
outcomes <- c(outcomes, check(
  paste0("experts.rds: the new columns are ", paste(new_expert_columns, collapse = ", "),
         ", and none is gone"),
  setequal(setdiff(names(new_experts), names(old_experts)), new_expert_columns) &&
    length(setdiff(names(old_experts), names(new_experts))) == 0
))
changed_columns <- columns_that_differ(old_experts, new_experts)
cat("   Columns of experts.rds that differ:",
    if (length(changed_columns) == 0) "none" else changed_columns, "\n")
# The columns that were changed, by their exact names: (1) and (2) below (3
# December); (3) the stated prices and what happened to them, the course on
# heat pumps and the heating at home (24 December)
intended_columns <- c("n_vignettes_answered", "reached_vignettes", "log_employees",
                      paste0("price_", price_fuels, "_kwh"),
                      paste0("price_", price_fuels, "_treatment"),
                      "hp_course", "own_heating_group")
outcomes <- c(outcomes, check(
  "experts.rds: no column differs but those that were changed, named exactly",
  all(changed_columns %in% intended_columns)
))

# (1) The answered vignettes: the new count is that of the final rows, and never
# below the old one. An expert who answered in both arms and stays a person has
# no row in vignettes.rds; the cleaning counts their answers from vignettes_long,
# in both arms, as before (06_experts_vignettes.R, sections 15 and 16). So their
# rows are taken from vignettes_long here: an exception for exactly the experts
# with the flag arm_conflict there.
both_arms_uid <- unique(new_vignettes_long$resp_uid[new_vignettes_long$arm_conflict])
cat("   Experts who answered in both arms and stay a person, counted from",
    "vignettes_long:", shown(sum(new_experts$resp_uid %in% both_arms_uid)), "\n")
outcomes <- c(outcomes, check(
  "An expert who answered in both arms has no row in vignettes.rds",
  !any(new_vignettes$resp_uid %in% both_arms_uid)
))
rows_answered <- bind_rows(
  new_vignettes %>% select(resp_uid, vig_rec),
  new_vignettes_long %>% filter(arm_conflict) %>% select(resp_uid, vig_rec)
) %>%
  group_by(resp_uid) %>%
  summarise(n_rows = sum(!is.na(vig_rec))) %>%
  ungroup()
n_rows <- rows_answered$n_rows[match(new_experts$resp_uid, rows_answered$resp_uid)]
is_recounted <- new_experts$n_vignettes_answered != old_experts$n_vignettes_answered
cat("   Experts whose answered vignettes were counted again:",
    shown(sum(is_recounted)), "\n")
outcomes <- c(outcomes, check(
  "n_vignettes_answered: the answered rows of every expert, never below the old count",
  !anyNA(n_rows) && all(new_experts$n_vignettes_answered == n_rows) &&
    all(new_experts$n_vignettes_answered >= old_experts$n_vignettes_answered)
))
outcomes <- c(outcomes, check(
  "reached_vignettes follows the new count, for every expert",
  all(new_experts$reached_vignettes == (new_experts$n_vignettes_answered > 0))
))
outcomes <- c(outcomes, check(
  "reached_vignettes differs only where the count does",
  all(new_experts$reached_vignettes == old_experts$reached_vignettes | is_recounted)
))

# (2) The employees: the old term wherever it had a value; a new value only for
# an answer in the tails that the cut removes
has_new_value <- is.na(old_experts$log_employees) & !is.na(new_experts$log_employees)
cat("   Experts whose term of the employees is new, in the tails that the cut",
    "removes:", shown(sum(has_new_value)), "\n")
outcomes <- c(outcomes, check(
  "log_employees: the old value wherever there was one",
  identical(new_experts$log_employees[!has_new_value],
            old_experts$log_employees[!has_new_value])
))
outcomes <- c(outcomes, check(
  "log_employees: new only where firm_employees_clean is cut, and log(1 + the answer)",
  all(is.na(new_experts$firm_employees_clean[has_new_value])) &&
    isTRUE(all.equal(new_experts$log_employees[has_new_value],
                     log(1 + new_experts$firm_employees[has_new_value])))
))

# (3) The changes of 24 December 2026 (Max; README, "Changes to the protocol").
# The stated prices: a price of December is gone only where the narrower bounds
# newly remove it, and there it reads "not usable"; every other price, and what
# happened to it, is December's
prices_as_intended <- TRUE
for (fuel in price_fuels) {
  old_price <- old_experts[[paste0("price_", fuel, "_kwh")]]
  new_price <- new_experts[[paste0("price_", fuel, "_kwh")]]
  old_treatment <- old_experts[[paste0("price_", fuel, "_treatment")]]
  new_treatment <- new_experts[[paste0("price_", fuel, "_treatment")]]
  is_newly_unusable <- new_experts[[paste0("price_", fuel, "_newly_unusable")]]
  cat("   Prices of", fuel, "that the narrower bounds newly remove:",
      shown(sum(is_newly_unusable)), "\n")
  prices_as_intended <- prices_as_intended && !anyNA(is_newly_unusable) &&
    all(is.na(new_price[is_newly_unusable])) &&
    !anyNA(old_price[is_newly_unusable]) &&
    all(new_treatment[is_newly_unusable] == "not usable") &&
    identical(new_price[!is_newly_unusable], old_price[!is_newly_unusable]) &&
    identical(new_treatment[!is_newly_unusable], old_treatment[!is_newly_unusable])
}
outcomes <- c(outcomes, check(
  "The stated prices: gone only where the narrower bounds newly remove them",
  prices_as_intended
))
# The course on heat pumps: December's value wherever a course of Q24 is
# answered; a blank, which December counted as no course, where neither is
is_blank_course <- is.na(new_experts$cpd_hp) & is.na(new_experts$cpd_hp_electrician)
cat("   Experts whose course on heat pumps is a blank, no course in December:",
    shown(sum(is_blank_course)), "\n")
outcomes <- c(outcomes, check(
  "hp_course: a blank where neither course of Q24 is answered, December's value elsewhere",
  all(is.na(new_experts$hp_course[is_blank_course])) &&
    all(old_experts$hp_course[is_blank_course] == 0) &&
    identical(new_experts$hp_course[!is_blank_course],
              old_experts$hp_course[!is_blank_course])
))
# The heating at home: December's group "Other or not stated" is "Other" for the
# answer "Sonstiges" and a blank for an expert who did not state a heating or
# never saw Q20; every other group is December's
old_heating_group <- as.character(old_experts$own_heating_group)
new_heating_group <- as.character(new_experts$own_heating_group)
was_other <- old_heating_group %in% "Other or not stated"
is_other_answer <- new_experts$own_heating %in% "Sonstiges"
cat("   Experts whose heating at home is a blank, \"Other or not stated\" in December:",
    shown(sum(was_other & !is_other_answer)), "\n")
outcomes <- c(outcomes, check(
  "own_heating_group: \"Other\" for the answer other, a blank where not stated, else December's",
  identical(new_heating_group[!was_other], old_heating_group[!was_other]) &&
    all(new_heating_group[was_other & is_other_answer] == "Other") &&
    all(is.na(new_heating_group[was_other & !is_other_answer])) &&
    all(new_experts$own_heating[was_other] %in% c("Sonstiges", "Keine Angabe", NA))
))

# B to D. The regressors and the models, per arm -------------------------------
#' The objects of a script without what would estimate: its assignments to the
#' names in `wanted`, in its order, and its top-level for loops that mention a
#' name of `loops_of` (as tests/test_estimation_equivalence.R does)
script_objects <- function(script, wanted, loops_of, objects) {
  # parse(): the expressions of a script, without running them. eval(): runs
  # one of them, here in the environment `objects`.
  for (expression in as.list(parse(script, encoding = "UTF-8", keep.source = FALSE))) {
    is_wanted_assignment <- is.call(expression) &&
      identical(expression[[1]], as.name("<-")) && is.name(expression[[2]]) &&
      as.character(expression[[2]]) %in% wanted
    # all.names(): every name in an expression
    is_wanted_loop <- is.call(expression) &&
      identical(expression[[1]], as.name("for")) &&
      any(loops_of %in% all.names(expression))
    if (is_wanted_assignment || is_wanted_loop) {
      eval(expression, objects)
    }
  }
  objects
}
#' What mlogit makes of a formula and the long data: its design matrix, index
#' and choices, without estimating
mlogit_inputs <- function(formula, long) {
  data <- dfidx(long, idx = list(c("chid", "resp_uid"), "alternative"),
                choice = "chosen", shape = "long")
  frame <- mlogit(formula, data = data, reflevel = REFERENCE_OPTION,
                  estimate = FALSE)
  list(X = model.matrix(frame), index = as.data.frame(idx(frame)),
       chosen = as.logical(frame[[1]]))
}
old_wanted <- c(
  "outcome_of_recommendation", "alternatives", "reference", "experts_all",
  "vignettes_all", "reference_values", "experts", "vignettes", "prices",
  "price_mean", "price_q25", "price_q75", "hdd_mean", "heating_group_share",
  "covariates", "fill", "expectation_category", "attribute_terms",
  "make_regressors", "decisions", "choice_long", "terms_prices",
  "terms_expectations", "terms_heating_at_home", "research_terms_of_candidate",
  "rule_candidates", "candidates_in", "research_in", "research_out",
  "terms_research", "year_x_demand", "specific_r1", "generic_r2", "specific_r2",
  "formula_r1", "formula_r1_yd", "formula_r2", "formula_r2_yd"
)
old_scripts <- c(fw = "district_heating_grouped", nofw = "no_district_heating_grouped")
# The one term of December's main model that the paper leaves out (Max,
# 2026-12-04; README, "How models are compared")
carbon_price_terms <- "heard_carbon_price"
# The terms of December's main model that the paper changed (Max, 2026-12-06;
# README, "Changes to the protocol"), by their exact names: the heating at home
# "other or not stated" is in the reference group, so its term is gone; the
# owner's term is a column of its own, as the coding no longer fills the answer
# in place, with December's values; the main customers' term is 1 if another
# group than the private households is ranked first, 1 less December's.
dropped_terms <- c(carbon_price_terms, "own_other_heating")
# Since 24 December 2026 the course on heat pumps has a column of its own too,
# as a blank there takes the arm's share (Max; README, "Changes to the
# protocol"); December's data hold no blank in it, so its values are December's.
renamed_terms <- c(is_owner = "owner_or_manager", hp_course = "hp_course_taken")
flipped_terms <- c(private_main_customer = "other_main_customer")
# The terms of the households advised, which the paper added to Model 2 on 14
# December 2026, and the revenue's term, added on 24 December 2026 (Max; README,
# "Changes to the protocol"), by their exact names: December's models have no
# column of them
added_terms <- c("log_households_c", "adviser_not_asked", "log_revenue_c")
# The dummies for a blank price and a blank expected change, one of each per
# energy carrier of the arm, left the paper's Model 2 on 24 December 2026 (Max;
# README, "Changes to the protocol"); by their exact names, per arm. The paper's
# long data still hold their columns, for the robustness fit main_dummies, so
# (B) compares their values and (D) evaluates December's formula with them.
blank_dummies <- list()
for (arm_name in names(ARM_FUELS)) {
  blank_dummies[[arm_name]] <- c(paste0(ARM_FUELS[[arm_name]], "_price_na"),
                                 paste0(ARM_FUELS[[arm_name]], "_rise_na"))
}
paper_reference <- readRDS(file.path(paper_data_dir, "reference_values.rds"))
# The fits of the paper, each next to the model of December that it continues.
# has_characteristics: the fits with the characteristics of the expert, which
# leave out having heard of the carbon price. with_likelihood: (D) is for the two
# models of the paper.
pairs <- tribble(
  ~old_formula,    ~new_fit,           ~has_characteristics, ~with_likelihood,
  "formula_r1_yd", "house",            FALSE,                TRUE,
  "formula_r2_yd", "main",             TRUE,                 TRUE,
  "formula_r1",    "house_without_yd", FALSE,                FALSE,
  "formula_r2",    "main_without_yd",  TRUE,                 FALSE
)

for (arm_name in names(old_scripts)) {
  cat("\nB to D. Arm", arm_name, "\n")
  # The old script: the sample and the data of December, its regressors and its
  # formulas
  old <- script_objects(
    file.path("R", "estimation", paste0(old_scripts[[arm_name]], ".R")),
    wanted = old_wanted, loops_of = c("experts", "terms_research"),
    objects = new.env(parent = globalenv())
  )
  # The new script: its make_regressors(), its long data and its formulas, on
  # the decisions and the reference values of December. The old code sets a
  # blank in the degree days to their mean; the new code has none in its sample
  # and stops at one. `option` is the new name of the old `outcome`. December's
  # data have no households advised and no log of the revenue: their columns
  # come from the paper's cleaned data, and their mean and fill from the paper's
  # reference values, so that the coding of the new terms can run; (B) and (C) excuse the new terms
  # by name, and (D) evaluates December's formulas, which do not hold them.
  # December's fill of a blank (README, "Changes to the protocol", 2026-12-24): a
  # blank price sat at the sample's mean price, where its term is 0, and a blank
  # expected change at "about the same", each beside its dummy. The paper's
  # coding takes what fills a blank from the reference values, so with
  # December's fill it must give December's columns; what fills a blank in the
  # paper's runs is tested in R_paper/tests/test_pipeline.R. December's data
  # hold no blank in the course on heat pumps or the heating at home (a blank
  # counted as no course, and sat in the group "Other or not stated"), which a
  # check below confirms, so their fill is NA here and never used. December's
  # group "Other or not stated" is the paper's "Other" there: in the models the
  # reference group, in December's and in the paper's coding.
  new <- new.env(parent = globalenv())
  new$arm_name <- arm_name
  new$reference_values <- old$reference_values
  new$reference_values$covariates$log_households <-
    paper_reference$covariates$log_households
  new$reference_values$arm_values[[arm_name]]$log_households <-
    paper_reference$arm_values[[arm_name]]$log_households
  new$reference_values$covariates$log_revenue <-
    paper_reference$covariates$log_revenue
  new$reference_values$arm_values[[arm_name]]$log_revenue <-
    paper_reference$arm_values[[arm_name]]$log_revenue
  december_prices <- old$reference_values$prices
  for (fuel in ARM_FUELS[[arm_name]]) {
    new$reference_values$arm_values[[arm_name]][[paste0("log_price_", fuel)]] <-
      log(december_prices$mean[december_prices$fuel == fuel])
    new$reference_values$arm_values[[arm_name]][[paste0("pexp_", fuel)]] <-
      c(rise = 0, large_rise = 0, fall = 0)
  }
  new$reference_values$arm_values[[arm_name]]$hp_course <- NA_real_
  new$reference_values$arm_values[[arm_name]]$own_heating_group <-
    c("Heat pump" = NA_real_, "Other renewable" = NA_real_)
  new$decisions <- old$decisions %>%
    mutate(hdd = coalesce(hdd, old$hdd_mean),
           option = outcome,
           own_heating_group = as.character(own_heating_group),
           own_heating_group = if_else(own_heating_group %in% "Other or not stated",
                                       "Other", own_heating_group)) %>%
    left_join(new_experts %>%
                select(resp_uid, log_households, households_not_asked, log_revenue),
              by = "resp_uid", relationship = "many-to-one")
  outcomes <- c(outcomes, check(
    "December's data hold no blank in the course on heat pumps or the heating at home",
    !anyNA(new$decisions$hp_course) && !anyNA(new$decisions$own_heating_group)
  ))
  new <- script_objects(
    file.path("R_paper", "06_estimate_models.R"),
    wanted = c("make_regressors", "choice_long", "terms_house", "terms_expert",
               "terms_prices", "is_fact", "terms_facts", "formulas"),
    loops_of = character(0), objects = new
  )

  # (B) The regressors of the new script next to those of the old one
  new_long <- new$choice_long
  old_long <- old$choice_long
  # The old script of arm nofw has no line for district heating, which is no
  # option there; the paper's one list has it, and 02_define_sample.R stops at
  # an answer outside the options of its arm
  old_mapping <- old$outcome_of_recommendation
  outcomes <- c(outcomes, check(
    "The options, their order, and the option of every recommendation",
    identical(old$alternatives, ARM_OPTIONS[[arm_name]]) &&
      identical(old$reference, REFERENCE_OPTION) &&
      identical(old_mapping, OPTION_OF_RECOMMENDATION[names(old_mapping)])
  ))
  outcomes <- c(outcomes, check(
    "The rows: decision, expert, option and choice",
    identical(old_long$chid, new_long$chid) &&
      identical(old_long$resp_uid, new_long$resp_uid) &&
      identical(old_long$alternative, new_long$alternative) &&
      identical(old_long$chosen, new_long$chosen)
  ))
  # A term that the paper renamed is compared with its new column; a flipped
  # term's new column with 1 less the old, as the new script computes it, so
  # that the two are the same to the last digit
  old_terms <- setdiff(all.vars(old$formula_r2_yd), c("chosen", dropped_terms))
  differing_terms <- character(0)
  for (term in old_terms) {
    old_values <- as.numeric(old_long[[term]])
    new_values <- as.numeric(new_long[[term]])
    if (term %in% names(renamed_terms)) {
      new_values <- as.numeric(new_long[[renamed_terms[[term]]]])
    }
    if (term %in% names(flipped_terms)) {
      old_values <- 1 - old_values
      new_values <- as.numeric(new_long[[flipped_terms[[term]]]])
    }
    if (!identical(old_values, new_values)) {
      differing_terms <- c(differing_terms, term)
    }
  }
  cat("   Terms of December's main model that the paper keeps:", length(old_terms),
      "| that differ:",
      if (length(differing_terms) == 0) "none" else differing_terms, "\n")
  outcomes <- c(outcomes, check(
    "Every term of December's main model that the paper keeps has the same values",
    length(differing_terms) == 0
  ))
  new_house_terms <- all.vars(new$formulas$house)
  new_main_terms <- all.vars(new$formulas$main)
  new_facts_terms <- all.vars(new$formulas$facts)
  outcomes <- c(outcomes, check(
    "The formula of `house` holds the terms of December's r1_yd",
    setequal(new_house_terms, all.vars(old$formula_r1_yd))
  ))
  changed_terms <- c(names(renamed_terms), names(flipped_terms))
  outcomes <- c(outcomes, check(
    paste0("The formula of `main` holds the terms of December's r2_yd, but those ",
           "left out or renamed, each by name, and the ", length(added_terms), " added"),
    setequal(setdiff(all.vars(old$formula_r2_yd), new_main_terms),
             c(dropped_terms, blank_dummies[[arm_name]], changed_terms)) &&
      setequal(setdiff(new_main_terms, all.vars(old$formula_r2_yd)),
               c(renamed_terms, flipped_terms, added_terms))
  ))
  # `facts`: the main model without the terms of the prices, which are the terms
  # with one coefficient for all options
  terms_of_prices <- unlist(generic_terms(arm_name), use.names = FALSE)
  outcomes <- c(outcomes, check(
    "The formula of `facts` is that of `main` without the prices and the expected changes",
    setequal(setdiff(new_main_terms, new_facts_terms), terms_of_prices) &&
      length(setdiff(new_facts_terms, new_main_terms)) == 0
  ))

  for (k in seq_len(nrow(pairs))) {
    # (C) What mlogit gets: the design matrix by the names of its columns, which
    # say whether a term has one coefficient or one per option
    old_formula <- old[[pairs$old_formula[k]]]
    fit_name <- pairs$new_fit[k]
    old_inputs <- mlogit_inputs(old_formula, old_long)
    new_inputs <- mlogit_inputs(new$formulas[[fit_name]], new_long)
    old_columns <- colnames(old_inputs$X)
    new_columns <- colnames(new_inputs$X)
    # The columns of the terms the paper left out or changed, by their exact
    # names, one per option but the heat pump, and only in a fit with the
    # characteristics: December's that the new design matrix leaves out, and
    # December's that it has under a new name (named: December's; value: the
    # new), with the same values or, flipped, the option's constant less them.
    # The dummies for a blank have one coefficient for all options, so their
    # columns carry the term's name alone.
    excused_columns <- character(0)
    renamed_columns <- character(0)
    flipped_columns <- character(0)
    option_of_flipped <- character(0)
    added_columns <- character(0)
    if (pairs$has_characteristics[k]) {
      excused_columns <- blank_dummies[[arm_name]]
      for (option_name in setdiff(ARM_OPTIONS[[arm_name]], REFERENCE_OPTION)) {
        excused_columns <- c(excused_columns, paste0(dropped_terms, ":", option_name))
        added_columns <- c(added_columns, paste0(added_terms, ":", option_name))
        renamed_columns[paste0(names(renamed_terms), ":", option_name)] <-
          paste0(renamed_terms, ":", option_name)
        flipped_columns[paste0(names(flipped_terms), ":", option_name)] <-
          paste0(flipped_terms, ":", option_name)
        option_of_flipped[paste0(names(flipped_terms), ":", option_name)] <- option_name
      }
    }
    shared_columns <- setdiff(old_columns, c(excused_columns, names(renamed_columns),
                                             names(flipped_columns)))
    outcomes <- c(outcomes, check(
      paste0("mlogit's design matrix of `", fit_name, "`: the columns of December's (",
             length(shared_columns), "), ", length(renamed_columns) + length(flipped_columns),
             " renamed, ", length(added_columns), " added, and no other"),
      setequal(new_columns, c(shared_columns, renamed_columns, flipped_columns,
                              added_columns)) &&
        all(c(excused_columns, names(renamed_columns), names(flipped_columns)) %in%
              old_columns)
    ))
    # The flipped columns: the option's constant, 1 in its rows, less December's
    flipped_as_intended <- TRUE
    for (old_column in names(flipped_columns)) {
      constant <- old_inputs$X[, paste0("(Intercept):", option_of_flipped[[old_column]])]
      flipped_as_intended <- flipped_as_intended &&
        identical(unname(constant - old_inputs$X[, old_column]),
                  unname(new_inputs$X[, flipped_columns[[old_column]]]))
    }
    outcomes <- c(outcomes, check(
      paste0("mlogit's design matrix of `", fit_name, "`: the same values, index and ",
             "choices, the renamed columns as intended"),
      identical(unname(old_inputs$X[, shared_columns]),
                unname(new_inputs$X[, shared_columns])) &&
        identical(unname(old_inputs$X[, names(renamed_columns), drop = FALSE]),
                  unname(new_inputs$X[, unname(renamed_columns), drop = FALSE])) &&
        flipped_as_intended &&
        identical(old_inputs$index, new_inputs$index) &&
        identical(old_inputs$chosen, new_inputs$chosen)
    ))

    # (D) December's fit, if its results are there: with the regressors that the
    # new script makes and December's draws, the log-likelihood at December's
    # estimates is December's log-likelihood. So the model of December stands on
    # these data, this coding and this likelihood. From results.rds, which holds
    # aggregates; no saved model is read. One evaluation of mlogit's likelihood,
    # without iterating (iterlim = 0), as fit_mixed_logit() does at its starting
    # values. do.call(): as there, so that mlogit() finds its arguments.
    if (pairs$with_likelihood[k]) {
      model_name <- sub("formula_", "", pairs$old_formula[k])
      results_file <- file.path(OUTPUT_DIR, old_scripts[[arm_name]], model_name,
                                "results.rds")
      if (!file.exists(results_file)) {
        cat("   No results of December's", model_name, "in", basename(OUTPUT_DIR),
            ": (D) left out\n")
      } else {
        december <- readRDS(results_file)
        # December's main model holds the terms that the paper leaves out or
        # changed: those columns are December's, by their exact names, in a fit
        # with the characteristics ((B) and (C) compare them with the new ones).
        # The rows are the same, in the same order (B), so every other term is
        # the new script's, the dummies for a blank among them, with December's
        # fill of a blank (above).
        likelihood_long <- new_long
        if (pairs$has_characteristics[k]) {
          for (term in c(dropped_terms, changed_terms)) {
            likelihood_long[[term]] <- old_long[[term]]
          }
          cat("  ", paste(c(dropped_terms, changed_terms), collapse = ", "),
              "in (D): December's columns\n")
        }
        new_data <- dfidx(likelihood_long,
                          idx = list(c("chid", "resp_uid"), "alternative"),
                          choice = "chosen", shape = "long")
        at_december <- do.call("mlogit", list(
          formula = old_formula,
          data = quote(new_data),
          reflevel = REFERENCE_OPTION,
          rpar = setNames(rep("n", nrow(december$random)), december$random$name),
          panel = TRUE,
          R = december$fit$n_draws_per_expert,
          halton = NA,
          correlation = TRUE,
          start = december$coefficients,
          iterlim = 0,
          print.level = 0
        ))
        difference <- abs(as.numeric(logLik(at_december)) -
                            december$fit$log_likelihood)
        # signif(): rounded to this many digits that are not 0
        cat("   Log-likelihood at December's estimates, difference from December's:",
            signif(difference, 1), "\n")
        outcomes <- c(outcomes, check(
          paste0("December's ", model_name, ": its log-likelihood at its estimates, ",
                 "from the new regressors"),
          identical(names(coef(at_december)), names(december$coefficients)) &&
            isTRUE(difference < 1e-6)
        ))
      }
    }
  }
}

# E. The copied functions ------------------------------------------------------
# While R/ and R_paper/ stand side by side, each function file that R_paper/
# copies without a change is the same as its original in R/functions/, so that a
# fix in one reaches the other (r-reviewer, agreed by Max, 2026-12-04).
# readLines() reads a line the same whatever its ending (git can write Windows'
# line endings into the files it checks out), so the text is compared. The list
# comes from the two folders, so that a file copied later is compared without
# anyone adding it; the files that R_paper/ changed on purpose are named here
# exactly, and the check fails if one of them is no longer in both folders.
# simulated_likelihood.R adds up the draws in chunks since 2026-12-07 (decisions
# of 3 December, 26.5), weights them for importance sampling since 2026-12-08
# (decisions 27.5.1 (b)), and since 2026-12-08 makes mlogit's Halton draws
# itself, the same numbers in less memory (decisions 33);
# R_paper/tests/test_likelihood_chunks.R compares it with mlogit.
# list.files(pattern): the files of a folder whose names match the pattern.
cat("\nE. The function files that R_paper/ copies without a change\n")
CHANGED_ON_PURPOSE <- c("exhibits.R", "frame.R", "labels.R", "simulated_likelihood.R")
original_files <- list.files(file.path("R", "functions"), pattern = "\\.R$")
paper_files <- list.files(file.path("R_paper", "functions"), pattern = "\\.R$")
files_in_both <- intersect(original_files, paper_files)
outcomes <- c(outcomes, check(
  "The files that R_paper/ changed on purpose are still in both folders",
  all(CHANGED_ON_PURPOSE %in% files_in_both)
))
COPIED_FUNCTION_FILES <- setdiff(files_in_both, CHANGED_ON_PURPOSE)
differing_files <- character(0)
for (file_name in COPIED_FUNCTION_FILES) {
  original <- readLines(file.path("R", "functions", file_name), encoding = "UTF-8")
  copy <- readLines(file.path("R_paper", "functions", file_name),
                    encoding = "UTF-8")
  if (!identical(original, copy)) {
    differing_files <- c(differing_files, file_name)
  }
}
cat("   Files compared:", length(COPIED_FUNCTION_FILES), "| that differ:",
    if (length(differing_files) == 0) "none" else differing_files, "\n")
cat("   ", paste(COPIED_FUNCTION_FILES, collapse = ", "), "\n")
outcomes <- c(outcomes, check(
  "Every copied function file is the same as its original in R/functions/",
  length(differing_files) == 0
))

cat("\n", sum(outcomes), " of ", length(outcomes), " checks passed\n", sep = "")
if (!all(outcomes)) {
  stop(sum(!outcomes), " checks of tests/test_paper_equivalence.R failed")
}
