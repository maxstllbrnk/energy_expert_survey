################################################################################
# model_exhibits.R — what the scripts of the models (07 to 09) and
#                    check_results.R share: a fit with its jackknife, the
#                    sentences of their notes, the names of their numbers
# Inputs : MODELS_DIR/<arm>/<fit>/results.rds and jackknife.rds
#          (06_estimate_models.R)
# Outputs: none
# Checks : a fit is of the sample of the reference values, and its jackknife
#          is of its results
################################################################################

# What each fit is, for the notes (06_estimate_models.R, fit_plan)
FIT_DESCRIPTIONS <- c(
  house = paste(
    "Model 1: the attributes of the house, with one coefficient per option",
    "each, and a random constant per option, normal and correlated, the heat",
    "pump the option whose utility is 0"
  ),
  main = paste(
    "Model 2: Model 1 and every characteristic of the expert and the firm",
    "that was asked of every expert and answered by at least 95%"
  ),
  facts = paste(
    "Model 2 without the stated prices and the expected price changes"
  ),
  house_without_yd = paste(
    "Model 1 without the term for a house built in 2000 at 70 kWh/m²"
  ),
  main_without_yd = paste(
    "Model 2 without the term for a house built in 2000 at 70 kWh/m²"
  )
)

# Each fit in the rows of a table
FIT_LABELS_SHORT <- c(
  house = "Model 1",
  main = "Model 2",
  facts = "Model 2 without the prices",
  house_without_yd = "Model 1 without year × demand",
  main_without_yd = "Model 2 without year × demand"
)
# The fits each fit nests, for the check that it ends at least as high, on its
# own simulated likelihood at the maximum of the fit it nests (nesting.rds of
# 06_estimate_models.R, nested_fit_gains())
FIT_NESTS <- list(
  house = "house_without_yd",
  main = c("house", "facts", "main_without_yd"),
  facts = "house",
  house_without_yd = character(0),
  main_without_yd = "house_without_yd"
)

#' Each fit against the fits it nests (FIT_NESTS): the gain of the larger fit's
#' log-likelihood at its maximum over its log-likelihood at the smaller fit's
#' maximum, the coefficients it adds at 0, both on the larger fit's own
#' simulated likelihood, so that a maximum cannot lie below 0 (06 computes it
#' into nesting.rds; Max, 2026-12-09, decisions 34.3 (i)). With importance
#' sampling each fit places its draws by its own proposals, but for the fits
#' without year x demand, which carry those of the same model with it (29.6 (b)
#' (iii)); so the larger fit's log-likelihood less the smaller fit's own,
#' gain_across, compares two simulated likelihoods and can fall below 0 by the
#' simulation alone. Without nesting.rds (a run of 06 before 9 December), on
#' plain draws, where every fit has the same draws, the two gains are one, from
#' the fits' own log-likelihoods; with importance sampling there is then no
#' gain on one likelihood. Where nesting.rds is of other fits, there is no gain
#' on one likelihood in either kind of run.
#'
#' @param arm_dir MODELS_DIR/<arm>
#' @param results named list of the arm's results (results.rds), by fit
#' @return list: pairs, a tibble with smaller, larger, added_parameters, draws
#'   ("same": both fits have the same draws and weights; "own proposals"),
#'   gain, gain_across, below (the gain below 0 by more than 1e-6, the
#'   rounding of the sums of the likelihood) and note (the verdict with how far
#'   below, as the check file prints it), and no row in a partial run where no
#'   pair has both fits' results; source, "06" (nesting.rds of these results),
#'   "plain draws" (no nesting.rds, on plain draws), or, without a gain on one
#'   likelihood, "missing" (no nesting.rds, with importance sampling) or "of
#'   other fits" (nesting.rds of other results, in either kind of run)
nested_fit_gains <- function(arm_dir, results) {
  # 1. The pairs of fits with results, and the gain across their own
  # log-likelihoods; the columns are there with no pair too (a partial run)
  pairs <- tibble(smaller = character(), larger = character(),
                  added_parameters = numeric(), draws = character(),
                  gain = numeric(), gain_across = numeric())
  for (larger in names(FIT_NESTS)) {
    for (smaller in FIT_NESTS[[larger]]) {
      if (is.null(results[[larger]]) || is.null(results[[smaller]])) {
        next
      }
      pairs <- bind_rows(pairs, tibble(
        smaller = smaller,
        larger = larger,
        added_parameters = results[[larger]]$fit$n_parameters -
          results[[smaller]]$fit$n_parameters,
        draws = NA_character_,
        gain = NA_real_,
        gain_across = results[[larger]]$fit$log_likelihood -
          results[[smaller]]$fit$log_likelihood
      ))
    }
  }

  # 2. The gain on the larger fit's likelihood, from nesting.rds where each
  # pair is there with the fingerprints of both fits' results
  nesting_file <- file.path(arm_dir, "nesting.rds")
  source_text <- "plain draws"
  if (file.exists(nesting_file)) {
    saved <- readRDS(nesting_file)$pairs
    source_text <- "06"
    for (k in seq_len(nrow(pairs))) {
      row <- which(saved$smaller == pairs$smaller[k] & saved$larger == pairs$larger[k])
      if (length(row) != 1 ||
          !identical(saved$fingerprint_smaller[row], results[[pairs$smaller[k]]]$fingerprint) ||
          !identical(saved$fingerprint_larger[row], results[[pairs$larger[k]]]$fingerprint)) {
        source_text <- "of other fits"
        break
      }
      pairs$gain[k] <- saved$gain[row]
      pairs$draws[k] <- if (isTRUE(saved$same_draws[row])) "same" else "own proposals"
    }
  } else if (IMPORTANCE_FINAL) {
    source_text <- "missing"
  }
  if (source_text == "plain draws") {
    pairs$gain <- pairs$gain_across
    pairs$draws <- rep("same", nrow(pairs))
  }
  if (source_text %in% c("missing", "of other fits")) {
    pairs$gain <- rep(NA_real_, nrow(pairs))
    pairs$draws <- rep(NA_character_, nrow(pairs))
  }
  pairs$below <- pairs$gain < -1e-6
  # formatC(format = "g"): how far below, in the notation fixed here, so that
  # a gain just below 0 does not print as 0 beside the verdict (the rule of
  # 9e2a20d)
  pairs$note <- if_else(pairs$below %in% TRUE,
                        paste0("BELOW THE FIT IT NESTS, by ",
                               formatC(-pairs$gain, format = "g", digits = 2)),
                        "")
  list(pairs = pairs, source = source_text)
}

# The option "no recommendation", whose variance section 19 of check_results.R
# looks into (decisions of 3 December, 3.8), and so does its test
NONE_OPTION <- "Keine Empfehlung"

# The options in the names of the numbers of the text (register_numbers(),
# which takes letters only)
OUTCOME_MACRO_NAMES <- c(
  "Wärmepumpe" = "HeatPump",
  "Pelletheizung" = "Pellet",
  "Hybridheizung" = "Hybrid",
  "Gas- oder Ölheizung" = "GasOil",
  "Gasheizung" = "Gas",
  "Ölheizung" = "Oil",
  "Fernwärme" = "District",
  "Keine Empfehlung" = "None"
)

#' One fit of one arm with its jackknife, and the copy of its results with the
#' jackknife's variance and draws (jackknife_results()), which every exhibit of
#' the models takes (decisions of 3 December, 14.5)
#'
#' @param arm_code         "fw" or "nofw"
#' @param fit_name         the fit, e.g. "house"
#' @param reference_values reference_values.rds (02_define_sample.R)
#' @return list: results (the fit's own, with the sandwich), jackknife
#'   (jackknife.rds), copy (with the jackknife's variance)
load_fit <- function(arm_code, fit_name, reference_values) {
  fit_dir <- file.path(MODELS_DIR, arm_code, fit_name)
  results_file <- file.path(fit_dir, "results.rds")
  jackknife_file <- file.path(fit_dir, "jackknife.rds")
  if (!file.exists(results_file) || !file.exists(jackknife_file)) {
    stop("The fit ", fit_name, " of arm ", arm_code, " has no results or no ",
         "jackknife: run 06_estimate_models.R ", arm_code, " first (", fit_dir, ")")
  }
  results <- readRDS(results_file)
  # Where the fit is now, as post_estimation() sets it when it loads a fit: the
  # saved path is where it was estimated, and the effects that 07 and 09 save
  # go into the folder below it
  results$folder <- fit_dir
  if (!identical(results$sample_hash, reference_values$sample_hash[[arm_code]])) {
    stop("The fit ", fit_name, " of arm ", arm_code, " is not of the sample of ",
         "the reference values: run 06_estimate_models.R ", arm_code, " again")
  }
  jackknife <- readRDS(jackknife_file)
  if (!identical(jackknife$fingerprint, jackknife_fingerprint(results, jackknife$h))) {
    stop("The jackknife of the fit ", fit_name, " of arm ", arm_code, " is of ",
         "other results: run 06_estimate_models.R ", arm_code, " again")
  }
  # The true maxima of 06's checks in place of their steps
  # (jackknife_with_maxima(); 17.6 (ii) (b)): a jackknife without them, saved
  # before 6 December or by a run of 06 that stopped before them, is not read
  if (is.null(jackknife$maxima_fingerprint) || is.na(jackknife$maxima_fingerprint)) {
    stop("The jackknife of the fit ", fit_name, " of arm ", arm_code, " has not ",
         "taken the true maxima of 06's checks: run 06_estimate_models.R ",
         arm_code, " again")
  }
  list(results = results, jackknife = jackknife,
       copy = jackknife_results(results, jackknife))
}

#' The sentence of a note that says which fits a table shows and how they were
#' estimated
#'
#' @param fit_names the fits, e.g. c("house", "main")
#' @param n_draws   the Halton draws per expert of the estimation
#' @return plain text
fits_sentence <- function(fit_names, n_draws) {
  descriptions <- label_of(fit_names, FIT_DESCRIPTIONS, "fit")
  paste0(paste(descriptions, collapse = ". "), ". Each estimated per arm by ",
         "simulated maximum likelihood, with ", fmt_int(n_draws), " Halton draws ",
         "per expert.")
}

#' The sentence of a note on intervals from the jackknife's Krinsky-Robb draws
#'
#' @param n_draws the Krinsky-Robb draws
#' @return plain text
draws_sentence <- function(n_draws) {
  paste0("In brackets, 95% intervals: the 2.5th and 97.5th percentiles over ",
         fmt_int(n_draws), " Krinsky-Robb draws of the coefficients from the ",
         "covariance matrix of the jackknife over experts (CV3), each expert left ",
         "out once.")
}

#' An interval as the text of a table cell, "[low, high]"; "unbounded" where a
#' bound is infinite (Fieller's interval of 03 and 05, and a ratio of 09 whose
#' denominator cannot be told from 0); empty where a bound is missing
#'
#' @param low, high the bounds
#' @param digits    decimals
interval_text <- function(low, high, digits) {
  text <- paste0("[", fmt_num(low, digits), ", ", fmt_num(high, digits), "]")
  text[is.infinite(low) | is.infinite(high)] <- "unbounded"
  text[is.na(low) | is.na(high)] <- ""
  text
}

# The interval of a ratio in the notes of 09: for (b') and the parts of the
# shift, Max, 2026-12-05, decisions of 3 December, 14.16.1 (b); for share (a),
# its noise part and (a) less it, Claude's reading of the rule agreed with it,
# agreed by Max on 2026-12-05 (14.17)
RATIO_INTERVAL_SENTENCE <- paste(
  "The interval of a ratio is shown only where what it divides by lies more",
  "than 1.96 standard errors of its draws above 0; otherwise it is unbounded,",
  "as Fieller's interval would be."
)
# The arms side by side, in the notes of 08 and 09 (Max, 2026-12-05, decisions
# of 3 December, 14.16.4)
ARMS_NOT_RANDOM_SENTENCE <- paste(
  "The arms were not drawn at random: an expert saw the district-heating option",
  "if district heating exists in their service area (Q6a), so a difference",
  "between the arms mixes the options offered with who the experts are."
)
# What the block of the prices and expectations holds, in the notes of 09 (Max,
# 2026-12-06, decisions of 3 December, 15.5 (b))
PRICES_BLOCK_SENTENCE <- paste(
  "The block of the prices and expectations holds the price the expert states",
  "for each energy carrier, the expected change of that price, and a dummy for",
  "a blank of either."
)

#' The sentence of a note of 09 on the options priced by the same energy carrier
#' as the heat pump (FUEL_OF_OPTION, regressors.R): the stated prices and the
#' expected changes move such an option and the heat pump alike, so their part
#' of the predicted shift is 0 by construction (decisions of 3 December, 15.5)
#'
#' @param technologies the options of the exhibit, without the heat pump
#' @return plain text; "" if none of them shares the heat pump's carrier
same_carrier_sentence <- function(technologies) {
  reference_fuel <- FUEL_OF_OPTION[[REFERENCE_OPTION]]
  same_carrier <- intersect(names(FUEL_OF_OPTION)[FUEL_OF_OPTION == reference_fuel],
                            technologies)
  if (length(same_carrier) == 0) {
    return("")
  }
  paste0(
    "The ", paste(tolower(label_of(same_carrier, OUTCOME_LABELS, "outcome")),
                  collapse = " and the "),
    " is priced by the same energy carrier as the heat pump, so the stated",
    " prices and the expected changes move both alike and cannot shift the",
    " taste for it against the heat pump: their part is 0."
  )
}

#' The parts of the predicted shift by block that the figure of 09 shows, Model
#' 2 against Model 1. An option of an arm whose parts all have unbounded
#' intervals, with every coefficient and without the screened ones, is left
#' out: its points have no interval and can lie far outside 0 to 100%. Its rows
#' stay in the table of the parts (Max, 2026-12-06, decisions of 3 December,
#' 15.5 (b)).
#'
#' @param parts the parts of explained_measures(), with the column arm
#' @return list: shown (the rows the figure plots), left_out (tibble: arm,
#'   technology), sentence (for the note: what is left out and why; "" if
#'   nothing)
figure_parts <- function(parts) {
  blocks <- parts %>%
    filter(comparison == "house_main", kind == "block") %>%
    mutate(bounded = is.finite(ci_low) & is.finite(ci_high))
  # An option stays in an arm if any of its parts there has a bounded interval
  per_option <- blocks %>%
    group_by(arm, technology) %>%
    summarise(any_bounded = any(bounded), .groups = "drop")
  left_out <- per_option %>%
    filter(!any_bounded) %>%
    select(arm, technology)
  # anti_join(): the rows of the blocks whose arm and option are not left out
  shown <- blocks %>%
    anti_join(left_out, by = c("arm", "technology")) %>%
    select(-bounded)

  # The options left out in the order of the tables (OUTCOME_LABELS), each with
  # its arm, or "in both arms"
  sentence <- ""
  if (nrow(left_out) > 0) {
    descriptions <- c()
    options_left_out <- names(OUTCOME_LABELS)[names(OUTCOME_LABELS) %in%
                                                left_out$technology]
    for (option in options_left_out) {
      arms_of_option <- left_out$arm[left_out$technology == option]
      where <- "in both arms"
      if (length(arms_of_option) < length(ARMS)) {
        where <- tolower(label_of(arms_of_option, ARM_LABELS, "arm"))
      }
      descriptions <- c(descriptions, paste(
        tolower(label_of(option, OUTCOME_LABELS, "outcome")), where
      ))
    }
    sentence <- paste0(
      "Not shown: ", paste(descriptions, collapse = "; "), ". Every interval ",
      "of the parts of an option left out is unbounded, as the variance of its ",
      "predicted shift does not lie more than 1.96 standard errors of its draws ",
      "above 0; its column in the table of the parts of its arm shows its parts ",
      "by characteristic, which add up to those of the blocks."
    )
  }
  list(shown = shown, left_out = left_out, sentence = sentence)
}

#' The options of a model in the order of the tables (OUTCOME_LABELS), without
#' the heat pump
#'
#' @param results the results of the model
technologies_of <- function(results) {
  ordered <- names(OUTCOME_LABELS)[names(OUTCOME_LABELS) %in% results$outcomes]
  setdiff(ordered, results$reference)
}

# The marks of a coefficient in the tables of the models (decisions of 3
# December, 14.4, Claude's recommendation, agreed by Max on 2026-12-06; and
# 14.9, Claude's reading)
MARK_FEW_EXPERTS <- "$^{a}$"
MARK_ALONE <- "$^{b}$"
# The marks of an interval of share (a), its noise part and (a) less it in the
# tables of 09 (Max, 2026-12-06, decisions of 3 December, 17.4 (b) and 17.5
# (b)): c, it covered less than LOW_COVERAGE in the coverage check among the
# estimates where it is bounded; d, fewer than 2.5% of its draws lie on one
# side of the estimate. 09's notes say what each means for the rows they show.
MARK_LOW_COVERAGE <- "$^{c}$"
MARK_ONE_SIDED <- "$^{d}$"

#' The sentence on Model 2's taste for the gas or oil heating in arm fw, in the
#' notes of 09's tables until the short notes of 9 December and in the report
#' since (Max, 2026-12-06, decisions of 3 December, 17.6 (iii)): on how many
#' experts its variance rests in effect, with their number (until the final run
#' of 10 December it said "few experts"), from
#' the check of 06 (thin_check.rds, thin_element_check()), with the true
#' maxima in place of the steps, as in the jackknife the tables draw from. Since
#' 2026-12-07 (Max, 20.3.1 (c)) it says how far the variance and the element
#' move without the experts who carry the largest shares of the element's
#' jackknife variance, in place of the claim that the intervals are less
#' certain than their level says, and in which direction, "falls" or "rises"
#' (Max, 2026-12-07, 21.4 (d)).
#'
#' @param jackknife the jackknife of that fit, as 09 loads it (load_fit())
#' @param thin_file the saved check; a test may give a copy
#' @return plain text; stops if the check is missing, older than its numbers,
#'   or not the check whose maxima the jackknife holds (r-reviewer, 2026-12-06)
thin_taste_sentence <- function(jackknife,
                                thin_file = file.path(MODELS_DIR, THIN_CHECK$arm,
                                                      THIN_CHECK$fit, "thin_check.rds")) {
  if (!file.exists(thin_file)) {
    stop("No check of the element of L that few experts carry: run ",
         "06_estimate_models.R ", THIN_CHECK$arm, " (", thin_file, ")")
  }
  thin <- readRDS(thin_file)
  if (is.null(thin$effective_variance)) {
    stop("thin_check.rds has no effective numbers of 6 December: run ",
         "06_estimate_models.R ", THIN_CHECK$arm, " again")
  }
  # A check written by a run of 06 that stopped before the jackknife took its
  # maxima, or a jackknife of an earlier check, would quote numbers that the
  # tables do not draw from. A field that is missing fails, as it would differ.
  if (!identical(thin$jackknife_fingerprint, jackknife$fingerprint) ||
      !isTRUE(thin$fingerprint %in% jackknife$check_fingerprints)) {
    stop("thin_check.rds is not the check whose maxima the jackknife of ",
         THIN_CHECK$fit, " holds: run 06_estimate_models.R ", THIN_CHECK$arm, " again")
  }
  # Without the experts the check left out: the maximum without all of them
  # together, and their share of the element's jackknife variance. Every
  # number of the sentence is in the jackknife the tables use, with the true
  # maxima in place of the steps: the check saves the moves in the standard
  # errors with the steps, as section 14 of the check file prints them, so
  # they are rescaled here (r-reviewer, 2026-12-07). A maximum that did not
  # converge is no maximum, so the sentence then says so. Plain text: 09
  # passes its notes through latex_text(), which escapes the %.
  variance_move <- thin$together$variance_move *
    thin$se_variance[["steps"]] / thin$se_variance[["maxima"]]
  element_move <- thin$together$element_move *
    thin$se_element[["steps"]] / thin$se_element[["maxima"]]
  who <- paste0("the ", fmt_int(thin$n_chosen), " experts who carry ")
  if (thin$n_chosen == 1) {
    who <- "the one expert who carries "
  }
  carried <- paste0(who, formatC(100 * thin$carried_maxima, format = "f", digits = 0),
                    "% of the element's jackknife variance")
  # The direction of each move, "falls" or "rises" (Max, 2026-12-07, decisions
  # 21.4 (d)), so that a maximum on the mirrored L, where the element moves to
  # about minus its estimate while the variance barely moves, would show. The
  # verb of the element is repeated only where the two move apart. The verb
  # follows the move as printed, to two decimals, so that "0.00" reads "moves".
  variance_word <- "moves"
  if (round(variance_move, 2) < 0) {
    variance_word <- "falls"
  } else if (round(variance_move, 2) > 0) {
    variance_word <- "rises"
  }
  element_word <- "moves"
  if (round(element_move, 2) < 0) {
    element_word <- "falls"
  } else if (round(element_move, 2) > 0) {
    element_word <- "rises"
  }
  element_part <- paste0(" and the element ", element_word, " by ")
  if (element_word == variance_word) {
    element_part <- " and the element by "
  }
  if (isTRUE(thin$together$converged)) {
    without <- paste0(
      "Without ", carried, ", the variance ", variance_word, " by ",
      fmt_num(abs(variance_move), 2), element_part,
      fmt_num(abs(element_move), 2), " of their jackknife standard errors."
    )
  } else {
    without <- paste0("The maximum of the likelihood without ", carried,
                      " did not converge.")
  }
  # The effective numbers without a word on whether they are few, as that
  # depends on the run (the rule of 19.5 of the decisions; Claude's reading
  # after the final run of 10 December, open)
  paste0(
    "In the arm ", str_to_lower(ARM_LABELS[[THIN_CHECK$arm]]),
    ", the jackknife variance of Model 2's variance of the taste for the ",
    str_to_lower(OUTCOME_LABELS[[thin$row_option]]), " against the heat pump ",
    "rests in effect on ", fmt_num(thin$effective_variance[["maxima"]], 1), " of the ",
    fmt_int(thin$n_experts), " experts, and that of the element of L in its row and the ",
    "column of ", str_to_lower(OUTCOME_LABELS[[thin$column_option]]), " on ",
    fmt_num(thin$effective_element[["maxima"]], 1), " (the effective number of ",
    "experts, (sum of the squared moves)² over the sum of the moves to the fourth ",
    "power). ", without
  )
}
MARKS_NOTE <- paste(
  "a: the coefficient rests on fewer than 10 experts, in a cell that it",
  "compares (the experts with a value who chose the option, or the heat pump)",
  "or in the count of December (the experts with the term in the option's rows,",
  "and those of them who chose it). b: one expert alone fills such a cell, so",
  "the coefficient has no estimate without that expert and no jackknife",
  "standard error (--)."
)

#' The reference vignette: every attribute at its reference level
#' (DESIGN_LEVELS), in the source variables of make_regressors()
#'
#' @return named list, one value per attribute
reference_vignette <- function() {
  reference_levels <- DESIGN_LEVELS %>%
    filter(is_reference)
  # as.list(setNames()): a list with one element per attribute
  as.list(setNames(reference_levels$level, reference_levels$attribute))
}
# The reference vignette in the notes, as reference_vignette() sets it
REFERENCE_VIGNETTE_SENTENCE <- paste(
  "The reference vignette: a couple in their mid-40s with €65,000 gross a year,",
  "a gas heating due in the next few years, built in 1970, 120 kWh/m²,",
  "radiators."
)

#' An expert at the reference values: an energy adviser at the means of the
#' prices, the degree days and the continuous characteristics, who expects no
#' price to change and is at the base level of every other characteristic (a
#' conventional heating at home, private households the main customers), as
#' December's at_neutral, but for the main customers, there another group
#' (2026-12-06). For the effects of Model 1, which has no term of the
#' expert, so that these values change nothing but let the regressors be built.
#'
#' @param reference_values reference_values.rds
#' @param arm_name         "fw" or "nofw", for the fuels of the arm
#' @return named list, one value per source variable of the expert
reference_expert <- function(reference_values, arm_name) {
  expert <- list(
    expert_group = "Energy advisers",
    hdd = reference_values$hdd$mean,
    own_heating_group = "Conventional",
    years_since_training = reference_values$covariates$years_since_training$mean,
    age = reference_values$covariates$age$mean,
    hp_course = 0,
    is_owner = 0,
    log_employees = reference_values$covariates$log_employees$mean,
    service_area = "Up to 20 km",
    private_main_customer = 1,
    education_group = "Vocational training"
  )
  for (fuel in ARM_FUELS[[arm_name]]) {
    prices <- reference_values$prices
    expert[[paste0("price_", fuel, "_kwh")]] <- prices$mean[prices$fuel == fuel]
    expert[[paste0("pexp_", fuel)]] <- "ungefähr gleich"
  }
  if (!setequal(names(expert), characteristic_sources(arm_name))) {
    stop("reference_expert() does not set the source variables of ",
         "characteristic_sources(): add the new one")
  }
  expert
}

#' The changes of the effects, in the source variables of make_regressors(), as
#' December's estimation scripts defined them (R/estimation/*_grouped.R, section
#' 6): each attribute from its reference level, and year and demand together;
#' the profession from an energy adviser to each other profession, every other
#' characteristic held fixed (decisions of 3 December, plan 4.4); each fuel's
#' price from its 25th to its 75th percentile, a blank price against the mean
#' ("price not known"), each fuel's expected change from "about the same"; the
#' other continuous characteristics from their 25th to their 75th percentile;
#' the 0/1 characteristics from 0 to 1, a category from its base level to each
#' other; the main customers from the private households to another group
#' (Max, 2026-12-06). The heating at home from a conventional heating, which
#' the models group with "other or not stated" (OWN_HEATING_MODEL_GROUP), so
#' that the change is the same from either. With `from` wherever the effect is
#' over the experts of the sample, so that it is the same change for every
#' expert.
#'
#' @param arm_name         "fw" or "nofw", for the fuels of the arm
#' @param reference_values reference_values.rds
#' @return list: attributes, characteristics (each a list of changes for
#'   compute_ames()), and of_characteristic (tibble: effect, characteristic, the
#'   name in CHARACTERISTIC_TERMS or "prices", "expectations")
effect_changes <- function(arm_name, reference_values) {
  attributes <- list(
    age_60 = list(to = list(att_couple_age = "Mitte 60")),
    income_low = list(to = list(att_income = "unter 40.000 € brutto im Jahr")),
    heating_oil = list(to = list(att_current_heating = "Ölheizung")),
    replacement_urgent = list(to = list(
      att_replacement_timing = "ist defekt und muss kurzfristig ersetzt werden"
    )),
    built_2000 = list(to = list(att_build_year = "2000")),
    demand_70 = list(to = list(att_heat_demand = "70")),
    demand_200 = list(to = list(att_heat_demand = "200")),
    floor_heating = list(to = list(att_heat_distribution = "eine Fußbodenheizung")),
    # Year and demand together: the term for a house built in 2000 at 70 kWh
    # shows here, against the sum of built_2000 and demand_70
    built_2000_demand_70 = list(
      from = list(att_build_year = "1970", att_heat_demand = "120"),
      to = list(att_build_year = "2000", att_heat_demand = "70")
    )
  )

  fuels <- ARM_FUELS[[arm_name]]
  prices <- reference_values$prices
  covariates <- reference_values$covariates
  characteristics <- list(
    profession_hvac = list(from = list(expert_group = "Energy advisers"),
                           to = list(expert_group = "HVAC installers")),
    profession_sweep = list(from = list(expert_group = "Energy advisers"),
                            to = list(expert_group = "Chimney sweeps"))
  )
  of_characteristic <- tibble(effect = c("profession_hvac", "profession_sweep"),
                              characteristic = "profession")
  # setNames(list(value), variable): a list with the variable's name
  for (fuel in fuels) {
    variable <- paste0("price_", fuel, "_kwh")
    is_fuel <- prices$fuel == fuel
    characteristics[[paste0("price_", fuel)]] <- list(
      from = setNames(list(prices$q25[is_fuel]), variable),
      to = setNames(list(prices$q75[is_fuel]), variable)
    )
    characteristics[[paste0("price_na_", fuel)]] <- list(
      from = setNames(list(prices$mean[is_fuel]), variable),
      to = setNames(list(NA_real_), variable)
    )
    of_characteristic <- bind_rows(of_characteristic, tibble(
      effect = paste0(c("price_", "price_na_"), fuel), characteristic = "prices"
    ))
  }
  for (fuel in fuels) {
    variable <- paste0("pexp_", fuel)
    no_change <- setNames(list("ungefähr gleich"), variable)
    characteristics[[paste0("expects_rise_", fuel)]] <- list(
      from = no_change, to = setNames(list("bis zu 10 % höher"), variable)
    )
    characteristics[[paste0("expects_large_rise_", fuel)]] <- list(
      from = no_change, to = setNames(list("mehr als 10% höher"), variable)
    )
    characteristics[[paste0("expects_fall_", fuel)]] <- list(
      from = no_change, to = setNames(list("bis zu 10 % niedriger"), variable)
    )
    characteristics[[paste0("rise_na_", fuel)]] <- list(
      from = no_change, to = setNames(list(NA_character_), variable)
    )
    of_characteristic <- bind_rows(of_characteristic, tibble(
      effect = paste0(c("expects_rise_", "expects_large_rise_", "expects_fall_",
                        "rise_na_"), fuel),
      characteristic = "expectations"
    ))
  }
  more <- list(
    hdd = list(from = list(hdd = reference_values$hdd$q25),
               to = list(hdd = reference_values$hdd$q75)),
    expert_age = list(from = list(age = covariates$age$q25),
                      to = list(age = covariates$age$q75)),
    years_since_training = list(
      from = list(years_since_training = covariates$years_since_training$q25),
      to = list(years_since_training = covariates$years_since_training$q75)
    ),
    education_university = list(from = list(education_group = "Vocational training"),
                                to = list(education_group = "University degree")),
    hp_course = list(from = list(hp_course = 0), to = list(hp_course = 1)),
    heat_pump_at_home = list(from = list(own_heating_group = "Conventional"),
                             to = list(own_heating_group = "Heat pump")),
    renewable_at_home = list(from = list(own_heating_group = "Conventional"),
                             to = list(own_heating_group = "Other renewable")),
    owner = list(from = list(is_owner = 0), to = list(is_owner = 1)),
    log_employees = list(from = list(log_employees = covariates$log_employees$q25),
                         to = list(log_employees = covariates$log_employees$q75)),
    area_50km = list(from = list(service_area = "Up to 20 km"),
                     to = list(service_area = "Up to 50 km")),
    area_100km = list(from = list(service_area = "Up to 20 km"),
                      to = list(service_area = "Up to 100 km or nationwide")),
    other_main_customer = list(from = list(private_main_customer = 1),
                               to = list(private_main_customer = 0))
  )
  characteristics <- c(characteristics, more)
  of_characteristic <- bind_rows(of_characteristic, tibble(
    effect = names(more),
    characteristic = c("hdd", "age", "years_since_training", "education",
                       "hp_course", "heating_at_home", "heating_at_home",
                       "owner", "employees", "service_area", "service_area",
                       "main_customers")
  ))
  # Every characteristic of the main model has its effect
  missing_characteristics <- setdiff(c(names(CHARACTERISTIC_TERMS), "prices",
                                       "expectations"),
                                     of_characteristic$characteristic)
  if (length(missing_characteristics) > 0) {
    stop("effect_changes() has no change for ",
         paste(missing_characteristics, collapse = ", "))
  }
  list(attributes = attributes, characteristics = characteristics,
       of_characteristic = of_characteristic)
}

#' The cells of a table of coefficients: one panel per fit, one row per term and
#' one column per option; below each estimate, in parentheses, its standard
#' errors of the jackknife and of the sandwich, and the marks (MARKS_NOTE)
#'
#' @param fits         named list, one element per panel, its name the panel's
#'                     label: list(results (the fit's own, with the sandwich),
#'                     jackknife, support (coefficient_cells()))
#' @param terms        named character vector: term -> its label, in the order of
#'                     the rows
#' @param technologies the options of the columns, in their order
#' @return list: cells (label and one column per option, LaTeX), panels (the
#'   rows of each panel, for table_custom())
coefficient_table_cells <- function(fits, terms, technologies) {
  cells <- tibble()
  panels <- c()
  for (panel in names(fits)) {
    results <- fits[[panel]]$results
    se <- fits[[panel]]$jackknife$se
    support <- fits[[panel]]$support
    n_rows <- 0
    for (term in names(terms)) {
      row_estimate <- tibble(label = latex_text(terms[[term]]))
      row_se <- tibble(label = "")
      for (technology in technologies) {
        parameter <- paste0(term, ":", technology)
        estimate_text <- ""
        se_text <- ""
        if (parameter %in% names(results$coefficients)) {
          k <- match(parameter, se$parameter)
          s <- match(parameter, support$parameter)
          mark <- ""
          se_jackknife <- fmt_num(se$se_jackknife[k], 3)
          if (support$alone[s]) {
            mark <- MARK_ALONE
            se_jackknife <- "--"
          } else if (support$fewest[s] < MIN_N) {
            mark <- MARK_FEW_EXPERTS
          }
          estimate_text <- paste0(fmt_num(se$estimate[k], 3), mark)
          se_text <- paste0("(", se_jackknife, "; ", fmt_num(se$se_sandwich[k], 3), ")")
        }
        row_estimate[[technology]] <- estimate_text
        row_se[[technology]] <- se_text
      }
      cells <- bind_rows(cells, row_estimate, row_se)
      n_rows <- n_rows + 2
    }
    panels[latex_text(panel)] <- n_rows
  }
  list(cells = cells, panels = panels)
}
