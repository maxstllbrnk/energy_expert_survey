################################################################################
# section_heterogeneity.R — the exhibits of the measures of R1 and R2: how much
#                           the experts differ, and how much of it the terms of
#                           a larger model predict
# Inputs : <output_dir>/<run>/heterogeneity/heterogeneity.rds, aggregates only
#          (R/run_heterogeneity.R)
# Outputs: in dirs$tables and dirs$figures, per model: tab_spread_<model>,
#          tab_variance_parts_<model>, tab_pairs_<model>,
#          tab_pairs_odds_<model>, fig_pairs_map_<model>; per comparison, named
#          by its larger model: tab_explained_<larger>,
#          tab_explained_pairs_<larger>, tab_shapley_<larger>,
#          tab_superiority_<larger>
# Checks : every outcome, characteristic and term has a label (label_of())
################################################################################

#' A ratio of odds: one decimal below 10, else none, with a thin space between
#' thousands, so that an interval "[a, b]" stays readable
fmt_ratio <- function(x) {
  # formatC(format = "f"): the number with exactly `digits` decimals
  out <- formatC(x, format = "f", digits = 0, big.mark = "\\,")
  is_small <- !is.na(x) & x < 10
  out[is_small] <- formatC(x[is_small], format = "f", digits = 1)
  out[is.na(x)] <- "--"
  out
}

#' A ratio of odds that can lie below 1, such as the demand OR: two decimals
#' below 1, else as fmt_ratio()
fmt_signed_ratio <- function(x) {
  out <- fmt_ratio(x)
  is_below <- !is.na(x) & x < 1
  out[is_below] <- formatC(x[is_below], format = "f", digits = 2)
  out
}

#' A 95% interval as "[low, high]", each bound formatted by `formatter`. The {}
#' keeps LaTeX from reading "[" at the start of a cell as an option.
interval_text <- function(low, high, formatter) {
  paste0("{}[", formatter(low), ", ", formatter(high), "]")
}

#' A table of character cells, its first column the row labels, as table_custom()
#' takes it
#'
#' @param cells matrix of character cells, one row per line of the table
cells_table <- function(cells) {
  colnames(cells) <- paste0("column_", seq_len(ncol(cells)))
  # as_tibble(): the matrix as a table, one column per column
  as_tibble(cells)
}

#' The exhibits of the measures of R1 and R2 of one run
#'
#' @param collected   collect_results()
#' @param run_name    the run, an estimation folder
#' @param main_model  the main model; it and the smaller model it is compared
#'                    with are the headline exhibits of a main run
#' @param is_main_run TRUE for the main run of an arm
#' @param output_dir  the output folder, OUTPUT_DIR
#' @param dirs        the folders of the run's exhibits: tables, figures
#' @return list: exhibits (exhibit_row()s of the files written), problems
section_heterogeneity <- function(collected, run_name, main_model, is_main_run,
                                  output_dir, dirs) {
  # 1. The measures of this run ------------------------------------------------
  block <- "F. How much the experts differ (R1, R2)"
  measures_file <- file.path(output_dir, run_name, "heterogeneity",
                             "heterogeneity.rds")
  if (!file.exists(measures_file)) {
    return(list(exhibits = tibble(), problems = paste(
      "No measures of R1 and R2: run R/run_heterogeneity.R after the",
      "estimation scripts."
    )))
  }
  measures <- readRDS(measures_file)
  # The measures must stand on the estimates the run holds now. A file from
  # before the fingerprints were saved, or from other estimates, is not shown: it
  # fails closed (project profile)
  run_models <- collected$models %>%
    filter(run == run_name)
  saved <- measures$comparisons
  is_current <- has_columns(saved, c("fingerprint_smaller", "fingerprint_larger"))
  if (is_current) {
    current_smaller <- run_models$fingerprint[match(saved$smaller, run_models$model)]
    current_larger <- run_models$fingerprint[match(saved$larger, run_models$model)]
    is_current <- all(!is.na(current_smaller) & !is.na(current_larger) &
                        saved$fingerprint_smaller == current_smaller &
                        saved$fingerprint_larger == current_larger)
  }
  if (!isTRUE(is_current)) {
    return(list(exhibits = tibble(), problems = paste(
      "The measures of R1 and R2 stand on other estimates than this run holds:",
      "run R/run_heterogeneity.R again."
    )))
  }
  # The main model in words, every other model by its code, which the notes
  # explain with MODEL_LABELS (results_contract.md, Conventions)
  model_words <- function(model_name) {
    if (model_name == main_model) "the main model" else paste("model", model_name)
  }
  model_title <- function(model_name) {
    if (model_name == main_model) "The main model" else paste("Model", model_name)
  }
  sd_header <- function(model_name) {
    if (model_name == main_model) "SD, main model" else paste("SD,", model_name)
  }
  run_row <- collected$runs[collected$runs$run == run_name, ]
  spread <- measures$spread
  explained <- measures$explained
  # The reference and the technologies, in the order of the outcomes
  per_technology <- spread %>%
    filter(measure == "sd")
  reference <- per_technology$technology_2[1]
  technologies <- unique(per_technology$technology_1)
  outcomes <- c(reference, technologies)
  outcome_labels <- latex_text(label_of(outcomes, OUTCOME_LABELS, "outcome"))
  # The columns of a table with one column per outcome: the outcomes in a word,
  # so that a slide holds the table
  outcome_columns <- latex_text(label_of(outcomes, OUTCOME_LABELS_SHORT, "outcome"))
  # What the short names stand for, for the outcomes of this run
  columns_note <- short_columns_note(outcomes)
  reference_label <- str_to_lower(OUTCOME_LABELS[[reference]])
  # The headline models of a main run: the main model and the model it is
  # compared with (R1)
  headline_models <- c(main_model, measures$comparisons$smaller[
    measures$comparisons$larger == main_model
  ])
  sample_note <- paste0("Sample: ", run_row$sample_label, ".")
  leaning_note <- paste0(
    "Each expert's leaning toward a technology rather than the ",
    reference_label, " is a random constant of the mixed logit, in log-odds. "
  )
  percent <- function(x) fmt_num(100 * x, 1)
  two_digits <- function(x) fmt_num(x, 2)
  exhibits <- tibble()

  # 2. Each model: the spread, per technology and per pair ----------------------
  for (model_name in unique(spread$model)) {
    model_rows <- spread %>%
      filter(model == model_name)
    # Measures saved before 2026-12-02 hold the house MOR with the per-pair
    # correction of 2026-12-01, not as estimated: without mor_house_bias it
    # shows "--", as a missing demand OR does, until R/run_heterogeneity.R runs
    # again (fails closed)
    if (!any(model_rows$measure == "mor_house_bias")) {
      model_rows <- model_rows %>%
        filter(measure != "mor_house")
    }
    placement <-if (is_main_run && model_name %in% headline_models) "main" else "appendix"
    model_note <- paste0(model_title(model_name), ": ", MODEL_LABELS[[model_name]],
                         ".")
    n_draws <- collected$models$n_draws_kr[
      collected$models$run == run_name & collected$models$model == model_name
    ]
    draws_note <- paste0("95% intervals below the estimates: percentiles of ",
                         fmt_int(n_draws[1]), " Krinsky-Robb draws.")
    # One value per technology against the reference, in the order of the
    # technologies
    value_of <- function(measure_name, column) {
      model_rows[[column]][match(paste(measure_name, technologies),
                                 paste(model_rows$measure, model_rows$technology_1))]
    }
    # One value of a pair of outcomes
    pair_value <- function(measure_name, column, outcome_1, outcome_2) {
      model_rows[[column]][model_rows$measure == measure_name &
                             model_rows$technology_1 == outcome_1 &
                             model_rows$technology_2 %in% outcome_2]
    }

    # (a) The spread of each technology against the reference: the SD, its
    # readings as odds, the house's yardsticks (all of the design's houses, and
    # one feature, the heat demand; Max, 2026-12-02) and the ICC. Two lines per
    # technology: the estimates, then their intervals. Measures saved before the
    # demand OR, or before the house MOR as estimated, show "--" for it until
    # R/run_heterogeneity.R runs again.
    readings <- list(
      sd = two_digits, p90_p10 = fmt_ratio, mor = fmt_ratio,
      mor_house = fmt_ratio, or_demand = fmt_signed_ratio, icc = two_digits
    )
    cells <- matrix("", 2 * length(technologies), 1 + length(readings))
    for (j in seq_along(technologies)) {
      cells[2 * j - 1, 1] <- outcome_labels[j + 1]
    }
    for (r in seq_along(readings)) {
      formatter <- readings[[r]]
      cells[seq(1, by = 2, length.out = length(technologies)), r + 1] <-
        formatter(value_of(names(readings)[r], "estimate"))
      cells[seq(2, by = 2, length.out = length(technologies)), r + 1] <-
        interval_text(value_of(names(readings)[r], "ci_low"),
                      value_of(names(readings)[r], "ci_high"), formatter)
    }
    notes <- latex_text(paste0(
      sample_note, " ", leaning_note, "SD: its standard deviation across ",
      "experts. P90/P10: the ratio of the odds of the expert at the 90th ",
      "percentile of the leaning to those of the expert at the 10th, at the same ",
      "house, exp(2.56 SD). MOR: the median of that ratio over pairs of experts ",
      "drawn at random, exp(0.95 SD); P90/P10 and the MOR read the same SD. ",
      "House MOR: the median ratio of one expert's odds at two houses of the ",
      "design. The MOR and the house MOR are as estimated, both somewhat too ",
      "large by the estimation error of the coefficients. Demand OR: one ",
      "expert's odds at a house built in 1970 with 200 kWh/m² (not renovated) over ",
      "those at the same house with 70 kWh/m² (fully renovated), exp(b_200 - ",
      "b_70); above 1, the technology gains against the ",
      reference_label, " in the house that is not renovated; to compare it with ",
      "the MOR, take it or its inverse, whichever is above 1. ICC: the part of the latent variance at ",
      "one house that lies between experts, SD² / (SD² + pi²/3). ", draws_note,
      " ", model_note
    ))
    file_name <- paste0("tab_spread_", model_name, ".tex")
    table_custom(cells_table(cells), file.path(dirs$tables, file_name), notes,
                 col_names = c("", "SD", "P90/P10", "MOR", "House MOR",
                               "Demand OR", "ICC"))
    exhibits <- bind_rows(exhibits, exhibit_row(
      block, "spread", ALL_EXPERTS, "table", file.path("tables", file_name),
      paste0("How much the experts differ, ", model_words(model_name)), placement
    ))

    # (b) The shares of the house, the expert and the noise, in percent
    parts <- c("share_house", "share_expert", "share_noise")
    cells <- matrix("", 2 * length(technologies), 1 + length(parts))
    for (j in seq_along(technologies)) {
      cells[2 * j - 1, 1] <- outcome_labels[j + 1]
    }
    for (r in seq_along(parts)) {
      cells[seq(1, by = 2, length.out = length(technologies)), r + 1] <-
        percent(value_of(parts[r], "estimate"))
      cells[seq(2, by = 2, length.out = length(technologies)), r + 1] <-
        interval_text(value_of(parts[r], "ci_low"), value_of(parts[r], "ci_high"),
                      percent)
    }
    notes <- latex_text(paste0(
      sample_note, " The latent variance of the leaning toward each technology ",
      "rather than the ", reference_label, ", across houses and experts, split ",
      "into the house (the variance of x'beta over the houses of the design, ",
      "less the noise of the coefficients), the expert (SD²) and the noise of a ",
      "single answer (pi²/3), in percent (McKelvey and Zavoina 1975). ",
      draws_note, " ", model_note
    ))
    file_name <- paste0("tab_variance_parts_", model_name, ".tex")
    table_custom(cells_table(cells), file.path(dirs$tables, file_name), notes,
                 col_names = c("", "House", "Expert", "Noise"))
    exhibits <- bind_rows(exhibits, exhibit_row(
      block, "variance_parts", ALL_EXPERTS, "table", file.path("tables", file_name),
      paste0("House, expert and noise, ", model_words(model_name)), placement
    ))

    # (c) Every pair of outcomes, the row's against the column's, as a lower
    # triangle: the SD of the difference of the two leanings with its interval;
    # and the MOR with P90/P10 in parentheses
    n_rows <- length(outcomes) - 1
    sd_cells <- matrix("", 2 * n_rows, length(outcomes))
    odds_cells <- matrix("", 2 * n_rows, length(outcomes))
    for (a in seq_along(outcomes)[-1]) {
      sd_cells[2 * (a - 1) - 1, 1] <- outcome_labels[a]
      odds_cells[2 * (a - 1) - 1, 1] <- outcome_labels[a]
      for (b in seq_len(a - 1)) {
        sd_cells[2 * (a - 1) - 1, b + 1] <-
          two_digits(pair_value("pair_sd", "estimate", outcomes[a], outcomes[b]))
        sd_cells[2 * (a - 1), b + 1] <- interval_text(
          pair_value("pair_sd", "ci_low", outcomes[a], outcomes[b]),
          pair_value("pair_sd", "ci_high", outcomes[a], outcomes[b]), two_digits
        )
        odds_cells[2 * (a - 1) - 1, b + 1] <-
          fmt_ratio(pair_value("pair_mor", "estimate", outcomes[a], outcomes[b]))
        odds_cells[2 * (a - 1), b + 1] <- paste0("(", fmt_ratio(pair_value(
          "pair_p90_p10", "estimate", outcomes[a], outcomes[b]
        )), ")")
      }
    }
    column_names <- c("", outcome_columns[-length(outcome_columns)])
    notes <- latex_text(paste0(
      sample_note, " ", leaning_note, "Each cell: the standard deviation of the ",
      "difference between an expert's leanings toward the row's and the column's ",
      "outcome, sqrt(SD_j² + SD_k² - 2 Cov_jk), which uses the covariances and ",
      "does not depend on the reference; the column of the ", reference_label,
      " holds the SDs of the leanings. ", draws_note, " ", columns_note, " ",
      model_note
    ))
    file_name <- paste0("tab_pairs_", model_name, ".tex")
    table_custom(cells_table(sd_cells), file.path(dirs$tables, file_name), notes,
                 col_names = column_names)
    exhibits <- bind_rows(exhibits, exhibit_row(
      block, "pairs", ALL_EXPERTS, "table", file.path("tables", file_name),
      paste0("How much the experts differ, every pair of outcomes, ",
             model_words(model_name)),
      placement
    ))
    notes <- latex_text(paste0(
      sample_note, " For every pair of outcomes, the standard deviation of the ",
      "difference of the two leanings read as odds: the MOR, the median ratio of ",
      "two random experts' odds of the row's outcome against the column's, and in ",
      "parentheses P90/P10, the ratio of the odds of the experts at the 90th and ",
      "the 10th percentile. Their intervals follow from those of the SDs. ",
      columns_note, " ", model_note
    ))
    file_name <- paste0("tab_pairs_odds_", model_name, ".tex")
    table_custom(cells_table(odds_cells), file.path(dirs$tables, file_name), notes,
                 col_names = column_names)
    exhibits <- bind_rows(exhibits, exhibit_row(
      block, "pairs_odds", ALL_EXPERTS, "table", file.path("tables", file_name),
      paste0("MOR and P90/P10 of every pair of outcomes, ", model_words(model_name)),
      placement
    ))

    # (d) A map of the outcomes: points whose distances are the SDs of the pairs,
    # as near as two dimensions allow. cmdscale(): classical multidimensional
    # scaling. The axes have no meaning of their own.
    distances <- matrix(0, length(outcomes), length(outcomes))
    for (a in seq_along(outcomes)[-1]) {
      for (b in seq_len(a - 1)) {
        distance <- pair_value("pair_sd", "estimate", outcomes[a], outcomes[b])
        distances[a, b] <- distance
        distances[b, a] <- distance
      }
    }
    scaling <- cmdscale(distances, k = 2, eig = TRUE)
    fit_two <- sum(scaling$eig[1:2]) / sum(scaling$eig[scaling$eig > 0])
    points <- tibble(x = scaling$points[, 1], y = scaling$points[, 2],
                     label = label_of(outcomes, OUTCOME_LABELS, "outcome"))
    # .pt: the size of a point in ggplot2's units of text size
    plot <- ggplot(points, aes(x = x, y = y)) +
      geom_point(colour = COLOUR_BAR, size = 2) +
      geom_text(aes(label = label), vjust = -0.9, size = figure_font_size / .pt) +
      coord_equal(clip = "off") +
      # expansion(mult): room around the points, as a share of their range
      scale_x_continuous(expand = expansion(mult = 0.25)) +
      scale_y_continuous(expand = expansion(mult = 0.3)) +
      labs(x = "Dimension 1", y = "Dimension 2") +
      theme_paper()
    file_name <- paste0("fig_pairs_map_", model_name, ".pdf")
    save_figure(plot, file.path(dirs$figures, file_name), size = "full")
    exhibits <- bind_rows(exhibits, exhibit_row(
      block, "pairs_map", ALL_EXPERTS, "figure", file.path("figures", file_name),
      paste0("A map of the outcomes by how much the experts differ, ",
             model_words(model_name)),
      placement,
      note = paste0(
        "The distance between two outcomes approximates the standard deviation of ",
        "the difference between an expert's leanings toward them (",
        model_words(model_name),
        "): outcomes close together are those experts disagree little about. Two ",
        "dimensions hold ", fmt_num(100 * fit_two, 0), "% of the variation of the ",
        "distances; the axes have no meaning of their own."
      )
    ))
  }

  # 3. Each comparison: what the larger model's terms explain ------------------
  characteristic_labels <- c(RESEARCH_TERM_LABELS, REFERENCE_TERM_LABELS)
  # The profession's dummies are the group columns, which TERM_LABELS leaves out
  term_labels <- c(
    setNames(TERM_LABELS$label, TERM_LABELS$term),
    setNames(paste(names(GROUP_COLUMNS), "(against energy advisers)"),
             GROUP_COLUMNS)
  )
  for (k in seq_len(nrow(measures$comparisons))) {
    smaller <- measures$comparisons$smaller[k]
    larger <- measures$comparisons$larger[k]
    comparison_name <- measures$comparisons$comparison[k]
    placement <- if (is_main_run && larger %in% headline_models) "main" else "appendix"
    comparison_note <- paste0(
      model_title(smaller), ": ", MODEL_LABELS[[smaller]], "; ",
      model_words(larger), ": ", MODEL_LABELS[[larger]],
      ". 95% intervals below the estimates: percentiles ",
      "of ", fmt_int(measures$comparisons$n_draws_joint[k]), " draws from the ",
      "joint sandwich of the two models, over each expert's scores of both."
    )
    rows <- explained %>%
      filter(comparison == comparison_name)
    # One value of a contrast: a pair of outcomes, or a sum over pairs with NA
    contrast_value <- function(measure_name, column, outcome_1, outcome_2) {
      if (is.na(outcome_2)) {
        is_row <- rows$measure == measure_name & rows$technology_1 == outcome_1
      } else {
        is_row <- rows$measure == measure_name & rows$technology_1 == outcome_1 &
          rows$technology_2 %in% outcome_2
      }
      rows[[column]][is_row]
    }
    sd_of <- function(model_name, column) {
      spread[[column]][match(paste(model_name, "sd", technologies),
                             paste(spread$model, spread$measure,
                                   spread$technology_1))]
    }

    # (a) The shares per technology against the reference, then summed over the
    # pairs of technologies, the headline, and over every pair, "no
    # recommendation" included (Max, 2026-12-01). Two lines per contrast: the
    # estimates, then their intervals.
    contrasts_1 <- c(technologies, "All pairs of technologies", "All pairs")
    contrasts_2 <- c(rep(reference, length(technologies)), NA_character_,
                     NA_character_)
    shares <- c("share_residual", "share_direct", "share_within")
    cells <- matrix("", 2 * length(contrasts_1), 3 + length(shares))
    cells[seq(1, by = 2, length.out = length(contrasts_1)), 1] <-
      c(outcome_labels[-1], "Pairs of technologies", "+ no recommendation")
    in_technologies <- seq(1, by = 2, length.out = length(technologies))
    cells[in_technologies, 2] <- two_digits(sd_of(smaller, "estimate"))
    cells[in_technologies + 1, 2] <- interval_text(
      sd_of(smaller, "ci_low"), sd_of(smaller, "ci_high"), two_digits
    )
    cells[in_technologies, 3] <- two_digits(sd_of(larger, "estimate"))
    cells[in_technologies + 1, 3] <- interval_text(
      sd_of(larger, "ci_low"), sd_of(larger, "ci_high"), two_digits
    )
    for (s in seq_along(shares)) {
      for (m in seq_along(contrasts_1)) {
        cells[2 * m - 1, s + 3] <- percent(contrast_value(
          shares[s], "estimate", contrasts_1[m], contrasts_2[m]
        ))
        cells[2 * m, s + 3] <- interval_text(
          contrast_value(shares[s], "ci_low", contrasts_1[m], contrasts_2[m]),
          contrast_value(shares[s], "ci_high", contrasts_1[m], contrasts_2[m]),
          percent
        )
      }
    }
    notes <- latex_text(paste0(
      sample_note, " ", leaning_note, "SD: the standard deviation of the ",
      "leaning in each model; in the larger, what its terms leave. Share (a): ",
      "1 - SD_larger² / SD_smaller². Share (b): the variance over the experts of ",
      "the shift the larger model's terms give the leaning, less the noise of ",
      "their coefficients, divided by SD_smaller². Share (b'): that variance ",
      "divided by itself plus SD_larger², from the larger model alone. A gap ",
      "between (a) and (b) says that the larger model's form does not fit. Pairs ",
      "of technologies, the headline: the same with the variances of the ",
      "differences of the leanings, summed over every pair of technologies, which ",
      "does not depend on the reference; + no recommendation: summed over every ",
      "pair of outcomes, though no recommendation is no technology and also holds ",
      "free text that could not be coded. ",
      "Shares in percent.", association_note("The expert"), " ", comparison_note
    ))
    file_name <- paste0("tab_explained_", larger, ".tex")
    table_custom(cells_table(cells), file.path(dirs$tables, file_name), notes,
                 col_names = c("", latex_text(sd_header(smaller)),
                               latex_text(sd_header(larger)),
                               "Share (a)", "Share (b)", "Share (b')"))
    exhibits <- bind_rows(exhibits, exhibit_row(
      block, "explained", ALL_EXPERTS, "table", file.path("tables", file_name),
      paste0("What the terms of ", model_words(larger), " explain of the spread of ",
             model_words(smaller)),
      placement
    ))

    # (b) Per pair: share (a), and share (b) in parentheses, as a lower triangle
    pair_cells <- matrix("", length(outcomes) - 1, length(outcomes))
    for (a in seq_along(outcomes)[-1]) {
      pair_cells[a - 1, 1] <- outcome_labels[a]
      for (b in seq_len(a - 1)) {
        pair_cells[a - 1, b + 1] <- paste0(
          percent(contrast_value("share_residual", "estimate", outcomes[a],
                                 outcomes[b])),
          " (", percent(contrast_value("share_direct", "estimate", outcomes[a],
                                       outcomes[b])), ")"
        )
      }
    }
    notes <- latex_text(paste0(
      sample_note, " For every pair of outcomes, the share of the variance of the ",
      "difference between an expert's leanings toward the row's and the column's ",
      "outcome that the terms of ", model_words(larger),
      " explain: share (a), 1 - the larger ",
      "model's variance over the smaller's, and in parentheses share (b), the ",
      "variance of the shift the terms give, less its noise, over the smaller ",
      "model's variance. In percent. The intervals are in heterogeneity.xlsx. ",
      columns_note, " ", comparison_note
    ))
    file_name <- paste0("tab_explained_pairs_", larger, ".tex")
    table_custom(cells_table(pair_cells), file.path(dirs$tables, file_name), notes,
                 col_names = c("", outcome_columns[-length(outcome_columns)]))
    exhibits <- bind_rows(exhibits, exhibit_row(
      block, "explained_pairs", ALL_EXPERTS, "table", file.path("tables", file_name),
      paste0("What the terms of ", model_words(larger),
             " explain, every pair of outcomes"),
      "appendix"
    ))

    # (c) Each characteristic's Shapley part of share (b), in percent of the
    # smaller model's variance, per technology, in the order of the labels
    parts <- measures$characteristics %>%
      filter(comparison == comparison_name, measure == "shapley_share")
    missing_labels <- setdiff(unique(parts$characteristic),
                              names(characteristic_labels))
    if (length(missing_labels) > 0) {
      stop("No label for the characteristics ", paste(missing_labels, collapse = ", "),
           " (add it in R/functions/labels.R)")
    }
    characteristic_order <- intersect(names(characteristic_labels),
                                      unique(parts$characteristic))
    shapley_cells <- matrix("", length(characteristic_order) + 1,
                            1 + length(technologies))
    for (r in seq_along(characteristic_order)) {
      # The label without its question, e.g. " (Q21)", so that a slide holds it
      shapley_cells[r, 1] <- latex_text(sub(
        " \\([^)]*\\)$", "", characteristic_labels[[characteristic_order[r]]]
      ))
      for (j in seq_along(technologies)) {
        shapley_cells[r, j + 1] <- percent(parts$estimate[
          parts$characteristic == characteristic_order[r] &
            parts$technology == technologies[j]
        ])
      }
    }
    last <- length(characteristic_order) + 1
    shapley_cells[last, 1] <- "All of them: share (b)"
    for (j in seq_along(technologies)) {
      shapley_cells[last, j + 1] <- percent(contrast_value(
        "share_direct", "estimate", technologies[j], reference
      ))
    }
    notes <- latex_text(paste0(
      sample_note, " Each characteristic's part of the variance of the leaning ",
      "toward the column's technology rather than the ", reference_label, " in ",
      smaller, ", in percent: the covariance of the shift from its own terms with ",
      "the shift from all of the terms of ", model_words(larger),
      " (the Shapley value, Fields ",
      "2003), less its part of the noise of the coefficients. A covariance between ",
      "two characteristics is split equally between them, so the parts add up to ",
      "share (b); a part can be negative. The intervals are in ",
      "heterogeneity.xlsx.", association_note("The expert"), " ",
      columns_note, " ", comparison_note
    ))
    file_name <- paste0("tab_shapley_", larger, ".tex")
    table_custom(cells_table(shapley_cells), file.path(dirs$tables, file_name),
                 notes, col_names = c("", outcome_columns[-1]))
    exhibits <- bind_rows(exhibits, exhibit_row(
      block, "shapley", ALL_EXPERTS, "table", file.path("tables", file_name),
      paste0("Each characteristic's part of the spread of ", model_words(smaller)),
      placement
    ))

    # (d) The probability of superiority of each term, per technology
    superiority <- measures$superiority %>%
      filter(comparison == comparison_name)
    term_order <- unique(superiority$column)
    term_texts <- label_of(term_order, term_labels, "term")
    term_texts <- if_else(endsWith(term_order, "_c"),
                          paste0(term_texts, " (IQR)"),
                          term_texts)
    superiority_cells <- matrix("", length(term_order), 1 + length(technologies))
    for (r in seq_along(term_order)) {
      superiority_cells[r, 1] <- latex_text(term_texts[r])
      for (j in seq_along(technologies)) {
        value <- superiority$estimate[superiority$column == term_order[r] &
                                        superiority$technology == technologies[j]]
        if (length(value) == 1) {
          superiority_cells[r, j + 1] <- two_digits(value)
        }
      }
    }
    notes <- latex_text(paste0(
      sample_note, " The probability of superiority: the chance that, of two ",
      "experts alike in every other term, the one with the row's term (or, for a ",
      "term marked IQR, at its 75th percentile against the 25th) leans more ",
      "toward the column's ",
      "technology rather than the ", reference_label, ", Phi(gamma u / (sqrt(2) ",
      "SD)), with gamma the term's coefficient and SD what the terms of ",
      model_words(larger),
      " leave (McGraw and Wong 1992). 0.5: the term tells nothing about which of ",
      "the two leans more. The intervals are in heterogeneity.xlsx. ",
      columns_note, association_note("The expert"), " ", model_title(larger), ": ",
      MODEL_LABELS[[larger]], "."
    ))
    file_name <- paste0("tab_superiority_", larger, ".tex")
    table_custom(cells_table(superiority_cells), file.path(dirs$tables, file_name),
                 notes, col_names = c("", outcome_columns[-1]))
    exhibits <- bind_rows(exhibits, exhibit_row(
      block, "superiority", ALL_EXPERTS, "table", file.path("tables", file_name),
      paste0("How well each term of ", model_words(larger), " sorts the experts"),
      "appendix"
    ))
  }

  list(exhibits = exhibits, problems = character(0))
}
