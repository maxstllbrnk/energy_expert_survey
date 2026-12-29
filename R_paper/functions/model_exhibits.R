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
  # Until 2026-12-10 "Model 2 without the prices"; it also drops the expected
  # changes, and the tables of 09 call it "All but prices and expectations"
  facts = "Model 2 without prices and expectations",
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
# The robustness fits of 06_estimate_models.R, which 07 and 08 do not read and
# which cannot stop a run: where one stops with an error, 06 goes on without it
# and its file of ROBUSTNESS_INFO_FILE, in the fit's folder, says so.
#   main_band        Model 2, a stated price outside PRICE_BAND times its
#                    carrier's median counted as not stated (Max, 2026-12-06)
#   main_dummies     Model 2 and, per carrier, a dummy for a blank price and one
#                    for a blank expected change: how the blanks were coded
#                    until 2026-12-24 (Max, 2026-12-24)
#   house_complete,  Models 1 and 2 on the experts who answered every question
#   main_complete    behind a term of Model 2 (is_complete_case(); Max,
#                    2026-12-24)
ROBUSTNESS_FITS <- c("main_band", "main_dummies", "house_complete", "main_complete")
ROBUSTNESS_INFO_FILE <- c(main_band = "band.rds", main_dummies = "robustness.rds",
                          house_complete = "robustness.rds",
                          main_complete = "robustness.rds")
# Those of them that stand on part of the arm's experts, the complete cases
COMPLETE_CASE_FITS <- c("house_complete", "main_complete")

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
#' @param sample_hash      the code of the experts the fit has to rest on: that
#'   of the arm's sample unless another is given, as for the robustness fits on
#'   the complete cases (house_complete, main_complete), which rest on the
#'   complete cases that 02_define_sample.R saved (complete_hash in
#'   sample_flow.rds)
#' @return list: results (the fit's own, with the sandwich), jackknife
#'   (jackknife.rds), copy (with the jackknife's variance)
load_fit <- function(arm_code, fit_name, reference_values,
                     sample_hash = reference_values$sample_hash[[arm_code]]) {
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
  if (!identical(results$sample_hash, sample_hash)) {
    stop("The fit ", fit_name, " of arm ", arm_code, " is not of the experts that ",
         "02_define_sample.R saved for it: run 06_estimate_models.R ", arm_code,
         " again")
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
  paste0(paste(descriptions, collapse = ". "), ". Each estimated per group by ",
         "simulated maximum likelihood, with ", fmt_int(n_draws), " Halton draws ",
         "per expert.")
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

# The sentences Max agreed for the notes, in their short forms since 2026-12-09
# (ToDos/exhibits_plan_261209.md, Q3 (a), table 3.4: a note at most
# NOTE_MAX_WORDS words); the full sentences are on the deck's reading slides
# (docs/exhibit_guide.csv) and in the report.
# The interval of a ratio in the notes of 09: for (b') and the parts of the
# shift, Max, 2026-12-05, decisions of 3 December, 14.16.1 (b); for share (a),
# its noise part and (a) less it, Claude's reading of the rule agreed with it,
# agreed by Max on 2026-12-05 (14.17). Shown only where what the ratio divides
# by lies more than 1.96 standard errors of its draws above 0, otherwise
# unbounded, as Fieller's interval would be. Until 2026-12-09: "Unbounded:
# what the ratio divides by cannot be told from 0." (shortened for Q3 (a))
RATIO_INTERVAL_SENTENCE <- "Unbounded: its denominator cannot be told from 0."
# The arms side by side, in the notes of 08 and 09 (Max, 2026-12-05, decisions
# of 3 December, 14.16.4): an expert saw the district-heating option if
# district heating exists in their service area (Q6a), so a difference between
# the arms mixes the options offered with who the experts are
# "The arms were not drawn at random (Q6a)." until 2026-12-20, when the arms
# became the DH-available and the no-DH group in every exhibit (Max)
ARMS_NOT_RANDOM_SENTENCE <- "The groups were not drawn at random (Q6a)."
# What the block of the prices and expectations holds, in the notes of 09 (Max,
# 2026-12-06, decisions of 3 December, 15.5 (b)); in its short form since
# 2026-12-09 (Q3 (a)), until then "Prices and expectations: the stated prices,
# their expected changes, and dummies for blanks."; without the dummies since
# 2026-12-24, when a blank became the group's mean or share (Max)
PRICES_BLOCK_SENTENCE <- paste(
  "Prices and expectations: stated prices and expected changes."
)

#' The sentence of a note of 09 on the options priced by the same energy carrier
#' as the heat pump (FUEL_OF_OPTION, regressors.R): the stated prices and the
#' expected changes move such an option and the heat pump alike, so their part
#' of the predicted shift is 0 by construction (decisions of 3 December, 15.5).
#' Shorter since 2026-12-09 (Q3 (a)), with the short name of the option, as
#' the exhibits that carry it (fig_explained_blocks,
#' fig_explained_characteristics, tab_explained_parts_*) label their columns
#' with the short names; until then "The hybrid heating is priced like the heat
#' pump, so its part of the prices is 0."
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
    paste(label_of(same_carrier, OUTCOME_LABELS_SHORT, "outcome"), collapse = " and "),
    ": priced like the heat pump, so 0 in the prices."
  )
}

#' The parts of the predicted shift that a figure of 09 shows, by block or by
#' characteristic, Model 2 against Model 1. An option of an arm whose parts all
#' have unbounded intervals, in every series shown, is left out: its points have
#' no interval and can lie far outside 0 to 100%. Its rows stay in the table of
#' the parts (Max, 2026-12-06, decisions of 3 December, 15.5 (b)). No
#' recommendation is left out in both arms, whatever its intervals (Max,
#' 2026-12-28): the variance its parts are shares of can be close to its noise,
#' and its intervals can be wide enough to set the axis that every option shares. Its
#' parts stay in the tables too, and its share explained in fig_explained.
#'
#' The series without the barely identified coefficients is shown for an option
#' of an arm only where it differs from the one with every coefficient (Max,
#' 2026-12-29: "change script 09 so the hollow triangles are dropped"): where the
#' screen sets no coefficient to 0 that enters the option's shift, its points
#' would only repeat the others. On 2026-12-28 this was judged per arm, by which
#' any coefficient set to 0, also one of an option the figures leave out, draws
#' the second series for every option of its arm; until then every arm showed both.
#' How it is judged is Claude's reading, open: by the values, a gap below 0.0001
#' percentage points counting as none, on the blocks and the characteristics
#' together, and for every option of both arms.
#'
#' @param parts the parts of explained_measures(), with the column arm
#' @param kind_shown "block" (fig_explained_blocks) or "characteristic"
#'   (fig_explained_characteristics, since 2026-12-28)
#' @return list: shown (the rows the figure plots), left_out (tibble: arm,
#'   technology, those left out for their unbounded parts), sentence (for the
#'   note: which options are left out)
figure_parts <- function(parts, kind_shown = "block") {
  of_models <- parts %>%
    filter(comparison == "house_main", technology != NONE_OPTION)

  # The options of each arm where the screen moves a part or an end of its
  # interval, judged on the blocks and the characteristics together, so that both
  # figures show the same series. Two values are the same if they lie within
  # 0.0001 percentage points, or are the same infinite end
  same_value <- function(a, b) {
    a == b | abs(a - b) < 1e-6
  }
  every_coefficient <- of_models %>%
    filter(!screened) %>%
    select(arm, technology, kind, name, estimate_all = estimate, low_all = ci_low,
           high_all = ci_high)
  screen_moves <- of_models %>%
    filter(screened) %>%
    left_join(every_coefficient, by = c("arm", "technology", "kind", "name"),
              relationship = "one-to-one") %>%
    mutate(same = same_value(estimate, estimate_all) & same_value(ci_low, low_all) &
             same_value(ci_high, high_all))
  if (anyNA(screen_moves$same)) {
    stop("A part without the barely identified coefficients has no part with every ",
         "coefficient beside it, or a value is missing")
  }
  screen_moves <- screen_moves %>%
    group_by(arm, technology) %>%
    summarise(any_moved = !all(same), .groups = "drop")

  rows <- of_models %>%
    filter(kind == kind_shown) %>%
    left_join(screen_moves, by = c("arm", "technology"),
              relationship = "many-to-one") %>%
    filter(!screened | any_moved) %>%
    select(-any_moved) %>%
    mutate(bounded = is.finite(ci_low) & is.finite(ci_high))
  # An option stays in an arm if any of its parts there has a bounded interval
  per_option <- rows %>%
    group_by(arm, technology) %>%
    summarise(any_bounded = any(bounded), .groups = "drop")
  left_out <- per_option %>%
    filter(!any_bounded) %>%
    select(arm, technology)
  # anti_join(): the rows whose arm and option are not left out
  shown <- rows %>%
    anti_join(left_out, by = c("arm", "technology")) %>%
    select(-bounded)

  # Every interval of the parts of an option left out is unbounded, as the
  # variance of its predicted shift does not lie more than 1.96 standard
  # errors of its draws above 0; its column in the table of the parts of its
  # arm shows its parts by characteristic, which add up to those of the
  # blocks. One sentence since 2026-12-10, whichever options are left out, so
  # that the note stays within NOTE_MAX_WORDS words (Max, 2026-12-09, Q3 (a));
  # the figure's empty panels and missing columns show which. Until then the
  # sentence named each option left out with its arm ("Not shown, every part
  # unbounded: pellet heating in both arms; ..."), up to about 35 words, which
  # took the note past 60 where several options were left out.
  # "the option": without it, "Left out: no recommendation" can read as nothing
  sentence <- "Left out: the option no recommendation."
  if (nrow(left_out) > 0) {
    sentence <- paste("Left out: the option no recommendation, and any option of a",
                      "group unbounded throughout.")
  }
  list(shown = shown, left_out = left_out, sentence = sentence)
}

#' The figure of the parts of figure_parts(): a column of panels per option, a
#' row per block or characteristic, the arms in their two colours, as in
#' fig_explained. Until 2026-12-28 each option had an axis of its own, whose
#' labels ran into each other, and each arm a row of panels, with the two series
#' of the screen in the colours. Max, 2026-12-28: "Fix the percent axis". How it
#' is fixed is Claude's proposal, open: one axis for every panel, in percent
#' without the sign at each tick, as the parts of an option add up to 100 and
#' are compared across the options; at most four ticks; the arms in one panel;
#' hollow points for the series without the barely identified coefficients. An
#' unbounded interval, from -Inf to Inf, runs dashed across the whole panel.
#'
#' @param shown      the rows of figure_parts()
#' @param row_labels the rows from top to bottom: names as in the column name of
#'                   shown, values the labels
#' @param row_blocks NULL, or the block of each row as the figure names it, in
#'                   the order of row_labels: the rows then stand in one row of
#'                   panels per block, with its name on the right
#' @return list: rows (the data of the plot), plot
parts_figure <- function(shown, row_labels, row_blocks = NULL) {
  if (!setequal(shown$name, names(row_labels))) {
    stop("The figure of the parts needs a label for each of its rows and a row ",
         "for each label: ", paste(unique(shown$name), collapse = ", "))
  }
  options <- names(OUTCOME_LABELS_SHORT)[names(OUTCOME_LABELS_SHORT) %in% shown$technology]
  arm_levels <- unname(ARM_LABELS[ARMS])
  rows <- shown %>%
    mutate(estimate = 100 * estimate,
           ci_low = 100 * ci_low,
           ci_high = 100 * ci_high,
           row = factor(unname(row_labels[name]), levels = rev(unname(row_labels))),
           outcome = factor(unname(OUTCOME_LABELS_SHORT[technology]),
                            levels = unname(OUTCOME_LABELS_SHORT[options])),
           arm_label = factor(unname(ARM_LABELS[arm]), levels = arm_levels),
           fill_key = if_else(screened, "none", as.character(arm_label)),
           # The marks of a row side by side: the first arm above, and in each
           # arm the series with every coefficient above the one without the
           # screened ones
           mark = factor(paste(arm_label, screened),
                         levels = paste(rep(arm_levels, each = 2), c(FALSE, TRUE))),
           interval = if_else(is.finite(ci_low) & is.finite(ci_high), "bounded",
                              "unbounded"))
  if (!is.null(row_blocks)) {
    names(row_blocks) <- names(row_labels)
    rows <- rows %>%
      mutate(block_label = factor(unname(row_blocks[name]), levels = unique(row_blocks)))
  }
  # The ticks: the multiples of the smallest round step of which at most four lie
  # within the range, however wide it is; more labels run into each other. Four
  # fit since the figures show at most four options, without no recommendation;
  # with five options, in the morning of 2026-12-28, only three did
  ends <- range(0, rows$estimate, rows$ci_low, rows$ci_high, finite = TRUE)
  for (step in c(10, 20, 25, 50, 100, 200, 250, 500, 1000, 2500, 5000, 10000)) {
    ticks <- seq(ceiling(ends[1] / step) * step, floor(ends[2] / step) * step, by = step)
    if (length(ticks) <= 4) {
      break
    }
  }
  beside <- position_dodge(width = 0.65, orientation = "y", reverse = TRUE)
  plot <- ggplot(rows, aes(x = estimate, y = row, group = mark)) +
    geom_vline(xintercept = 0, colour = COLOUR_INK, linewidth = 0.3) +
    geom_linerange(aes(xmin = ci_low, xmax = ci_high, colour = arm_label,
                       linetype = interval), position = beside, linewidth = 0.45) +
    geom_point(aes(shape = arm_label, fill = fill_key), position = beside,
               colour = COLOUR_INK, size = 1.3, stroke = 0.3) +
    scale_colour_manual(values = ARM_COLOURS[arm_levels], limits = arm_levels) +
    scale_shape_manual(values = SERIES_SHAPES[1:2], limits = arm_levels) +
    scale_fill_manual(values = c(ARM_COLOURS[arm_levels], none = "white"), guide = "none") +
    scale_linetype_manual(values = c(bounded = "solid", unbounded = "22"), guide = "none") +
    scale_x_continuous(breaks = ticks) +
    # override.aes: the symbols of the legend filled in the arm's colour
    guides(shape = guide_legend(override.aes = list(fill = unname(ARM_COLOURS[arm_levels])))) +
    labs(x = "Share of the variance of the predicted taste deviations (%)",
         y = NULL, colour = NULL, shape = NULL) +
    theme(panel.grid.major.y = element_blank(),
          panel.spacing.x = unit(6, "pt"),
          strip.text = element_text(size = figure_font_size - 1.5),
          axis.text = element_text(size = figure_font_size - 2),
          legend.key.size = unit(8, "pt"))
  if (is.null(row_blocks)) {
    plot <- plot + facet_grid(. ~ outcome)
  } else {
    # scales, space = "free_y": each block has its own rows, all of one height;
    # label_wrap_gen(): a block's name on two lines where it is long, as the
    # panels of a block with two rows are low
    plot <- plot +
      facet_grid(block_label ~ outcome, scales = "free_y", space = "free_y",
                 labeller = labeller(block_label = label_wrap_gen(width = 12))) +
      theme(panel.spacing.y = unit(6, "pt"),
            strip.text.y = element_text(size = figure_font_size - 2.5))
  }
  list(rows = rows, plot = plot)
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
#' (Max, 2026-12-07, 21.4 (d)). Since 2026-12-24 (Max, for section 4 of the
#' paper) it also gives each number of the sentence on its own, for the
#' macros of 12, from the same values, so that the paper's numbers and the
#' report's sentence cannot disagree.
#'
#' @param jackknife the jackknife of that fit, as 09 loads it (load_fit())
#' @param thin_file the saved check; a test may give a copy
#' @param parts FALSE for the sentence; TRUE for its numbers, a named
#'   character vector in LaTeX (the names are those of 12's macros)
#' @return plain text, or the numbers; stops if the check is missing, older
#'   than its numbers, or not the check whose maxima the jackknife holds
#'   (r-reviewer, 2026-12-06)
thin_taste_sentence <- function(jackknife,
                                thin_file = file.path(MODELS_DIR, THIN_CHECK$arm,
                                                      THIN_CHECK$fit, "thin_check.rds"),
                                parts = FALSE) {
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
  # The numbers on their own (Max, 2026-12-24). Each move keeps its sign (the
  # maximum without the experts left out less the estimate, in the jackknife
  # standard errors with the maxima), next to its verb and its size for a
  # sentence that names the direction in words, so that a rerun that reverses
  # it cannot leave the paper with the wrong direction unseen (the rule of
  # 2026-12-21). Without a converged maximum there are no moves: "--".
  if (parts) {
    moves <- c(ThinVarianceMove = fmt_num(variance_move, 2),
               ThinVarianceVerb = variance_word,
               ThinVarianceMoveSize = fmt_num(abs(variance_move), 2),
               ThinElementMove = fmt_num(element_move, 2),
               ThinElementVerb = element_word,
               ThinElementMoveSize = fmt_num(abs(element_move), 2))
    if (!isTRUE(thin$together$converged)) {
      moves[] <- "--"
    }
    return(c(
      ThinExperts = fmt_int(thin$n_experts),
      ThinLeftOut = fmt_int(thin$n_chosen),
      ThinCarriedShare = formatC(100 * thin$carried_maxima, format = "f", digits = 0),
      ThinEffectiveVariance = fmt_num(thin$effective_variance[["maxima"]], 1),
      ThinEffectiveElement = fmt_num(thin$effective_element[["maxima"]], 1),
      moves
    ))
  }
  # The effective numbers without a word on whether they are few, as that
  # depends on the run (the rule of 19.5 of the decisions, and the rule agreed
  # by Max on 2026-12-14, decisions 37.8: fixed text states no property of an
  # estimate that depends on the run)
  paste0(
    "In the ", ARM_TEXT[[THIN_CHECK$arm]],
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
# The marks in a note, short since 2026-12-09 (Q3 (a)); in full, as the notes
# gave them until then (14.4), on the deck's slide of what the notes leave out
MARKS_NOTE <- paste(
  "a: under 10 experts in a cell. b: one expert alone in a cell; no jackknife",
  "standard error (--)."
)
MARKS_IN_FULL <- paste(
  "a: the coefficient rests on fewer than 10 experts, in a cell that it",
  "compares (the experts with a value who chose the option, or the heat pump)",
  "or in the count of December (the experts with the term in the option's",
  "rows, and those of them who chose it). b: one expert alone fills such a",
  "cell, so the coefficient has no estimate without that expert and no",
  "jackknife standard error (--); in the tables of the effects, b marks a",
  "change that moves such a coefficient."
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
    log_revenue = reference_values$covariates$log_revenue$mean,
    log_households = reference_values$covariates$log_households$mean,
    households_not_asked = 0,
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
#' price from its 25th to its 75th percentile, each fuel's expected change from
#' "about the same"; the other continuous characteristics from their 25th to
#' their 75th percentile; the 0/1 characteristics from 0 to 1, a category from
#' its base level to each other; the main customers from the private households
#' to another group (Max, 2026-12-06). The heating at home from a conventional
#' heating, which the models group with "other" (OWN_HEATING_MODEL_GROUP), so
#' that the change is the same from either. With `from` wherever the effect is
#' over the experts of the sample, so that it is the same change for every
#' expert. No change to a blank since 2026-12-24 (Max): a blank takes the
#' group's mean or share and has no term, so "price not known" and "no answer"
#' on the expected change are effects of no model of the paper (until then
#' price_na_<fuel> and rise_na_<fuel>).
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
    of_characteristic <- bind_rows(of_characteristic, tibble(
      effect = paste0("price_", fuel), characteristic = "prices"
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
    of_characteristic <- bind_rows(of_characteristic, tibble(
      effect = paste0(c("expects_rise_", "expects_large_rise_", "expects_fall_"),
                      fuel),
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
    # The revenue is asked in classes, so its quartiles are the middles of two
    # classes; 02_define_sample.R stops where they are not
    log_revenue = list(from = list(log_revenue = covariates$log_revenue$q25),
                       to = list(log_revenue = covariates$log_revenue$q75)),
    # Over the energy advisers and chimney sweeps who answered Q10a, as the
    # term is blank for the others (Max, 2026-12-14)
    log_households = list(
      from = list(log_households = covariates$log_households$q25),
      to = list(log_households = covariates$log_households$q75)
    ),
    # Over the energy advisers, as the source is blank for the other professions
    adviser_not_asked = list(from = list(households_not_asked = 0),
                             to = list(households_not_asked = 1)),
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
                       "owner", "employees", "revenue", "households",
                       "households_not_asked",
                       "service_area", "service_area", "main_customers")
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

# The figures of the changes in probability (Max, 2026-12-09,
# ToDos/exhibits_plan_261209.md, section 2): the effects of 07 and 09 as figures
# in the main part, their tables in the backup. The first row of each panel, as
# the first row of the tables
BASELINE_ROW <- "Reference vignette, % (SE)"

#' The figures of a set of changes in probability (07, 09), in the design of
#' December's talk decks: a panel per option, a row per change, the two arms in
#' their colours and symbols, each point with its 95% interval. Each panel opens
#' with the probability of the option at the reference vignette in each arm,
#' with its standard error, as the first row of the tables does (Max,
#' 2026-12-09: so that a reader sees what the baseline probability of each
#' recommendation is). As many figures as the rows need, each saved, with its
#' row of the list of exhibits.
#'
#' @param points    tibble, one row per arm x option x change: arm ("fw" or
#'                  "nofw"), option (a key of OUTCOME_LABELS), change (its label,
#'                  plain text; the rows keep the order of their first
#'                  appearance), estimate, ci_low and ci_high, in percentage
#'                  points; ci_low and ci_high NA where the change has no
#'                  standard error (mark b), drawn as a hollow point without an
#'                  interval
#' @param baselines tibble, one row per arm x option: arm, option, probability
#'                  and se, in percent
#' @param id        the exhibit's id; a second figure adds "_2", and so on
#' @param part, caption, placement, note as in exhibit_row()
#' @return the exhibit_row()s of the figures written
effect_figures <- function(points, baselines, id, part, caption, placement, note) {
  # 1. Labels, levels and the parts. The options in the order of the tables
  # (OUTCOME_LABELS), the arms in that of ARMS, the changes in the order given.
  options <- names(OUTCOME_LABELS)[names(OUTCOME_LABELS) %in% points$option]
  option_levels <- label_of(options, OUTCOME_LABELS, "outcome")
  arm_levels <- label_of(ARMS, ARM_LABELS, "arm")
  change_levels <- unique(points$change)
  # A change without a standard error keeps its point and has a line of length 0
  points <- points %>%
    mutate(alone = is.na(ci_low) | is.na(ci_high),
           ci_low = if_else(alone, estimate, ci_low),
           ci_high = if_else(alone, estimate, ci_high),
           option_label = factor(label_of(option, OUTCOME_LABELS, "outcome"),
                                 levels = option_levels),
           arm_label = factor(label_of(arm, ARM_LABELS, "arm"), levels = arm_levels),
           fill_key = if_else(alone, "none", as.character(arm_label)))
  baselines <- baselines %>%
    filter(option %in% options) %>%
    mutate(option_label = factor(label_of(option, OUTCOME_LABELS, "outcome"),
                                 levels = option_levels),
           arm_label = factor(label_of(arm, ARM_LABELS, "arm"), levels = arm_levels),
           text = paste0(fmt_num(probability, 1), " (", fmt_num(se, 1), ")"))
  if (anyNA(points$estimate) || anyNA(baselines$probability)) {
    stop(id, ": a change or a probability at the reference vignette is blank")
  }
  # The rows a panel holds at the tall size, two arms side by side: December's
  # height of a row (R/model_output/estimate_exhibits.R) in the room of each row
  # of panels, less the row of the reference vignette; the changes then spread
  # evenly over the parts, so that no part is left with a row or two
  n_panel_rows <- ceiling(length(options) / 3)
  room <- (figure_sizes$tall[["height"]] - 0.75) / n_panel_rows
  rows_per_figure <- floor(room / 0.17) - 1
  n_parts <- ceiling(length(change_levels) / rows_per_figure)
  rows_per_part <- ceiling(length(change_levels) / n_parts)
  # The axis: the same in every panel and part, and the same distance on either
  # side of 0, so that a rise and a fall of one size look alike and the two
  # probabilities at the reference vignette fit on either side of 0
  limit <- 1.08 * max(abs(c(points$ci_low, points$ci_high)))
  fill_values <- c(ARM_COLOURS[arm_levels], none = "white")
  # Side by side within a row, the first arm at the top
  beside <- position_dodge(width = 0.6, orientation = "y", reverse = TRUE)

  # 2. One figure per part
  exhibits <- tibble()
  for (part_index in seq_len(n_parts)) {
    first <- (part_index - 1) * rows_per_part + 1
    last <- min(part_index * rows_per_part, length(change_levels))
    part_changes <- change_levels[first:last]
    row_levels <- c(BASELINE_ROW, part_changes)
    part_points <- points %>%
      filter(change %in% part_changes) %>%
      mutate(row = factor(change, levels = row_levels))
    # The probabilities at the reference vignette: the first arm left of 0, the
    # second right of it
    part_text <- baselines %>%
      mutate(row = factor(BASELINE_ROW, levels = row_levels),
             x = if_else(arm == ARMS[1], -0.04 * limit, 0.04 * limit),
             hjust = if_else(arm == ARMS[1], 1, 0))
    n_changes <- length(part_changes)
    # limits = rev: the first row at the top, so that the changes sit at the
    # positions 1 to n_changes; annotate("segment"): the line at 0 across them
    # only, and a thin line under the row of the reference vignette.
    # label_wrap_gen(): long labels on several lines.
    plot <- ggplot(part_points, aes(x = estimate, y = row)) +
      annotate("segment", x = 0, xend = 0, y = 0.5, yend = n_changes + 0.5,
               colour = COLOUR_INK, linewidth = 0.3) +
      geom_hline(yintercept = n_changes + 0.5, colour = COLOUR_GRID, linewidth = 0.4) +
      geom_linerange(aes(xmin = ci_low, xmax = ci_high, colour = arm_label,
                         group = arm_label),
                     position = beside, linewidth = 0.45) +
      geom_point(aes(shape = arm_label, fill = fill_key, group = arm_label),
                 position = beside, colour = COLOUR_INK, size = 1.4, stroke = 0.3) +
      geom_text(data = part_text,
                aes(x = x, y = row, label = text, colour = arm_label, hjust = hjust),
                size = (figure_font_size - 2.5) / .pt, show.legend = FALSE) +
      scale_colour_manual(values = ARM_COLOURS[arm_levels], limits = arm_levels) +
      scale_shape_manual(values = c(21, 24), limits = arm_levels) +
      scale_fill_manual(values = fill_values, guide = "none") +
      scale_y_discrete(limits = rev(row_levels), labels = label_wrap_gen(width = 30)) +
      scale_x_continuous(limits = c(-limit, limit)) +
      facet_wrap(~option_label, ncol = 3) +
      # override.aes: the symbols of the legend filled in the arm's colour
      guides(shape = guide_legend(override.aes = list(fill = unname(ARM_COLOURS[arm_levels])))) +
      labs(x = "Change in probability (percentage points)", y = NULL,
           colour = NULL, shape = NULL) +
      theme(panel.grid.major.y = element_blank(),
            strip.text = element_text(size = figure_font_size - 1),
            axis.text.y = element_text(size = figure_font_size - 2),
            axis.text.x = element_text(size = figure_font_size - 2),
            legend.key.size = unit(8, "pt"))
    part_id <- id
    part_caption <- caption
    if (n_parts > 1) {
      part_id <- if (part_index == 1) id else paste0(id, "_", part_index)
      part_caption <- paste0(caption, " (", part_index, " of ", n_parts, ")")
    }
    save_figure(plot, file.path(EXHIBITS_DIR, exhibit_path(part_id, "figure")),
                size = "tall")
    exhibits <- bind_rows(exhibits, exhibit_row(part, part_id, "figure", part_caption,
                                                placement, note = note))
  }
  exhibits
}
