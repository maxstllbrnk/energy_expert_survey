################################################################################
# section_agreement.R — Block L: how much a recommendation depends on the house
#                       and on the expert, in the answers themselves, without a
#                       model (heterogeneity note, sections 8 and 9.1)
# Inputs : experts, vignettes (docs/data_contract.md); prepare_answers(),
#          answer_measures() and the bootstrap (R/functions/answer_measures.R)
# Outputs: tables/tab_agreement_all.tex, tab_effect_sizes_all.tex,
#          tab_effect_sizes_groups_all.tex, tab_variance_split_all.tex,
#          tab_agreement_groups_all.tex, tab_house_part_<arm>_all.tex,
#          tab_expert_part_<arm>_all.tex, tab_region_part_all.tex,
#          tab_answer_counts_all.tex, tab_vignette_ranking_all.tex,
#          tab_vignette_ranking_<arm>_all.tex (one arm, for a slide);
#          figures/fig_effect_sizes_all.pdf, fig_experts_per_region_all.pdf,
#          fig_answer_counts_<arm>_all.pdf, fig_vignette_ranking_all.pdf
# Checks : those of prepare_answers(): an arm with an expert who answered a
#          vignette twice writes nothing, and says so. No minimum cell (Max,
#          2026-11-24)
################################################################################
# The method, the estimators and the bootstrap: R/functions/answer_measures.R.

#' Block L of the summary statistics: agreement between experts, the parts of the
#' variance of the answers, the region and the person, the answers per expert
#' and the vignettes ranked by their share of heat pumps
#'
#' @param experts   one row per expert of the sample, as in experts.rds
#' @param vignettes one row per expert x vignette of the sample, as in vignettes.rds
#' @param dirs      the folders of the summary statistics: tables, figures, maps
#' @return the list of exhibits of this block
section_agreement <- function(experts, vignettes, dirs) {
  block <- "L. Agreement between experts"
  exhibits <- tibble()
  if (!has_columns(vignettes, c("resp_uid", "vignette_id", "vig_rec", "vig_arm",
                                unique(DESIGN_LEVELS$attribute))) ||
      !has_columns(experts, "resp_uid")) {
    return(exhibits)
  }

  # 1. The measures and their bootstrap, per arm -------------------------------
  results <- list()
  for (arm_code in names(ARM_LABELS)) {
    prepared <- prepare_answers(experts, vignettes, arm_code)
    if (is.null(prepared)) {
      next
    }
    n_experts <- length(prepared$expert_ids)
    estimate <- answer_measures(prepared, rep(1, n_experts))
    weights <- bootstrap_weights(n_experts)
    replicates <- matrix(NA_real_, nrow(weights), length(estimate),
                         dimnames = list(NULL, names(estimate)))
    for (r in seq_len(nrow(weights))) {
      replicates[r, ] <- answer_measures(prepared, weights[r, ])
    }
    standard_error <- replicate_standard_errors(replicates)
    estimate[is.nan(estimate)] <- NA
    results[[arm_code]] <- list(prepared = prepared, estimate = estimate,
                                se = standard_error)
  }
  if (length(results) == 0) {
    return(exhibits)
  }
  arms_here <- names(results)
  interval_note <- paste(
    "Below each estimate its 95% interval: plus or minus 1.96 standard errors of",
    "a bootstrap over experts with the vignettes held fixed,",
    AGREEMENT_REPLICATES, "replicates."
  )
  sd_interval_note <- paste(interval_note, "For a standard deviation, the root",
                            "of the interval of the variance.")
  sample_note <- paste(
    "Answered vignettes, per arm (the arm follows from Q6a, so the arms differ in",
    "the experts as well as in the choice). The outcomes of the main run: the gas",
    "and the oil heating as one."
  )

  # The cells of one measure in one arm: the estimate and its interval. kind:
  # "pct" a probability or share in percent; "sd" the root of a variance, in
  # percentage points; "num" a number with three decimals. Empty where the arm
  # does not have the measure (district heating without the option).
  # denominator: for a share of a variance of effects, the name of that
  # variance; "--" where it is less than SHARE_MIN_SE of its standard errors
  # above 0, or has no standard error (it fails closed)
  measure_cells <- function(arm_code, name, kind, denominator = NA_character_) {
    if (!(name %in% names(results[[arm_code]]$estimate))) {
      return(c("", ""))
    }
    if (!is.na(denominator)) {
      # unname(x[name]): NA where the arm has no such measure
      variance <- unname(results[[arm_code]]$estimate[denominator])
      variance_se <- unname(results[[arm_code]]$se[denominator])
      if (is.na(variance) || is.na(variance_se) ||
          variance < SHARE_MIN_SE * variance_se) {
        return(c("--", ""))
      }
    }
    estimate <- results[[arm_code]]$estimate[[name]]
    se <- results[[arm_code]]$se[[name]]
    low <- estimate - INTERVAL_Z * se
    high <- estimate + INTERVAL_Z * se
    if (is.na(estimate)) {
      return(c("--", ""))
    }
    if (kind == "sd") {
      # A negative estimate of a variance: no spread that the data can detect
      text <- if (estimate >= 0) fmt_num(100 * sqrt(estimate), 1) else "--"
      interval <- paste0("[", fmt_num(100 * sqrt(max(low, 0)), 1), ", ",
                         fmt_num(100 * sqrt(max(high, 0)), 1), "]")
    } else if (kind == "pct") {
      text <- fmt_pct(estimate)
      interval <- paste0("[", fmt_num(100 * low, 1), ", ", fmt_num(100 * high, 1),
                         "]")
    } else {
      text <- fmt_num(estimate, 3)
      interval <- paste0("[", fmt_num(low, 3), ", ", fmt_num(high, 3), "]")
    }
    if (is.na(se)) {
      interval <- ""
    }
    c(text, interval)
  }

  # A table of measures: one row per key with a cell per column and arm, the
  # intervals on the line below, or in a column next to each estimate.
  # entries: row (the key, in the order of the table), label, column, name, kind,
  # and for a share of a variance of effects denominator (see measure_cells())
  measure_table <- function(entries, arms, interval_column = FALSE) {
    if (!("denominator" %in% names(entries))) {
      entries$denominator <- NA_character_
    }
    columns <- unique(entries$column)
    cells <- tibble()
    for (row_k in unique(entries$row)) {
      label_k <- entries$label[entries$row == row_k][1]
      row_estimate <- tibble(label = latex_text(label_k))
      row_interval <- tibble(label = "")
      for (arm_code in arms) {
        for (column_k in columns) {
          entry <- entries %>%
            filter(row == row_k, column == column_k)
          values <- c("", "")
          if (nrow(entry) == 1) {
            values <- measure_cells(arm_code, entry$name, entry$kind,
                                    entry$denominator)
          }
          row_estimate[[paste(arm_code, column_k)]] <- values[1]
          if (interval_column) {
            row_estimate[[paste(arm_code, column_k, "interval")]] <- values[2]
          } else {
            row_interval[[paste(arm_code, column_k)]] <- values[2]
          }
        }
      }
      if (interval_column) {
        cells <- bind_rows(cells, row_estimate)
      } else {
        cells <- bind_rows(cells, row_estimate, row_interval)
      }
    }
    cells
  }

  # The outcomes of the arms here, in the order of the main run
  outcomes_here <- character(0)
  for (arm_code in arms_here) {
    outcomes_here <- union(outcomes_here, results[[arm_code]]$prepared$outcomes)
  }
  outcomes_here <- intersect(unname(OUTCOME_LABELS), outcomes_here)

  # 2. The three probabilities of agreement (main) -----------------------------
  entries <- tribble(
    ~label,                                             ~name,                     ~kind,
    "Two experts, the same house",                      "agreement.house",         "pct",
    "The same expert, two different houses",            "agreement.expert",        "pct",
    "Chance: two experts, houses drawn independently",  "agreement.chance",        "pct",
    "Chance: two experts, two different houses",        "agreement.chance_houses", "pct",
    "The house (Fleiss' kappa)",                        "agreement.kappa_house",   "num",
    "The expert",                                       "agreement.kappa_expert",  "num",
    "Two experts, the same house",                      "registered.house",        "pct",
    "The same expert, two different houses",            "registered.expert",       "pct",
    "Chance: two experts, houses drawn independently",  "registered.chance",       "pct",
    "The house (Fleiss' kappa)",                        "registered.kappa_house",  "num"
  ) %>%
    mutate(row = name, column = "estimate")
  cells <- measure_table(entries, arms_here, interval_column = TRUE)
  sample_rows <- tibble(label = c("Experts", "Answered vignettes",
                                  "Vignettes with two answers or more"))
  for (arm_code in arms_here) {
    prepared <- results[[arm_code]]$prepared
    n_per_vignette <- tabulate(prepared$answer_vignette, length(prepared$vignette_ids))
    sample_rows[[paste(arm_code, "estimate")]] <- c(
      fmt_int(length(prepared$expert_ids)), fmt_int(sum(prepared$n_answers)),
      fmt_int(sum(n_per_vignette >= 2))
    )
    sample_rows[[paste(arm_code, "estimate", "interval")]] <- ""
  }
  agreement_header <- rep(2, length(arms_here))
  names(agreement_header) <- multiline_header(ARM_LABELS[arms_here], width = 30)
  file_name <- paste0("tab_agreement_", group_slug(ALL_EXPERTS), ".tex")
  table_custom(
    bind_rows(cells, sample_rows), file.path(dirs$tables, file_name),
    notes = latex_text(paste(
      sample_note, "Agreement: the probability that two answers name the same",
      "technology, from pairs of answers of different experts only. Two experts,",
      "the same house: the share of agreeing pairs at each vignette, averaged over",
      "the vignettes. The same expert: the share of agreeing pairs among each",
      "expert's answers, averaged over the experts with two answers or more; no",
      "expert saw a house twice. Chance: pairs of answers of different experts;",
      "its second line, the benchmark of the same expert, only those at two",
      "different houses, as each expert's vignettes are drawn without",
      "replacement, and of the experts with two answers or more, each counted",
      "once, as in the same expert's line. The excess over chance is the",
      "variance of the house effects",
      "and of the expert effects, summed over the technologies. Share of the",
      "variance: of the sum over the technologies of p(1 - p); the house's share",
      "is Fleiss' kappa. As registered: with the seven answers. 95% interval:",
      "plus or minus 1.96 standard errors of a bootstrap over experts with the",
      "vignettes held fixed,", AGREEMENT_REPLICATES, "replicates."
    )),
    col_names = c("", rep(c("Estimate", "95\\% interval"), length(arms_here))),
    header = c(" " = 1, agreement_header),
    panels = c("Agreement of two answers" = 4,
               "Share of the variance of the answers" = 2,
               "Gas and oil heating apart, as registered" = 4,
               "Sample" = 3)
  )
  exhibits <- bind_rows(exhibits, exhibit_row(
    block, "agreement", ALL_EXPERTS, "table", file.path("tables", file_name),
    "How often do two answers agree?", "main"
  ))

  # 3. The spread of the house and the expert effects (main) -------------------
  entries <- tibble()
  for (outcome_label in outcomes_here) {
    entries <- bind_rows(entries, tibble(
      row = outcome_label, label = outcome_label,
      column = c("share", "house", "expert"),
      name = paste0(c("p.", "var_h.", "var_a."), outcome_label),
      kind = c("pct", "sd", "sd")
    ))
  }
  cells <- measure_table(entries, arms_here)
  effect_header <- rep(3, length(arms_here))
  names(effect_header) <- multiline_header(ARM_LABELS[arms_here], width = 40)
  file_name <- paste0("tab_effect_sizes_", group_slug(ALL_EXPERTS), ".tex")
  table_custom(
    cells, file.path(dirs$tables, file_name),
    notes = latex_text(paste(
      sample_note, "Share: of the answers. The house effect of a vignette: its",
      "probability of the technology over the experts, less the share; the",
      "expert effect: the expert's probability over the houses of the design, less",
      "the share. SD: their standard deviations, in percentage points, from the",
      "probabilities of agreement of the table before: the root of the excess of",
      "the agreement of two experts at the same house over chance, and of the",
      "same expert at two houses. -- : the estimated variance is negative, so no",
      "spread the data can detect.", sd_interval_note
    )),
    col_names = c("", rep(c("Share", "\\makecell{House\\\\SD (pp)}",
                            "\\makecell{Expert\\\\SD (pp)}"), length(arms_here))),
    header = c(" " = 1, effect_header)
  )
  exhibits <- bind_rows(exhibits, exhibit_row(
    block, "effect_sizes", ALL_EXPERTS, "table", file.path("tables", file_name),
    "How much do the house and the expert move a recommendation?", "main"
  ))

  points <- tibble()
  for (arm_code in arms_here) {
    for (outcome_label in results[[arm_code]]$prepared$outcomes) {
      for (part in names(EFFECT_PART_COLOURS)) {
        name <- paste0(if_else(part == "The house", "var_h.", "var_a."), outcome_label)
        variance <- results[[arm_code]]$estimate[[name]]
        se <- results[[arm_code]]$se[[name]]
        # No point where the estimated variance is negative, a spread the data
        # cannot detect, as the table's "--"; its interval stays
        sd <- NA_real_
        if (!is.na(variance) && variance >= 0) {
          sd <- 100 * sqrt(variance)
        }
        points <- bind_rows(points, tibble(
          arm = ARM_LABELS[[arm_code]], outcome = outcome_label, part = part,
          sd = sd,
          low = 100 * sqrt(max(variance - INTERVAL_Z * se, 0)),
          high = 100 * sqrt(max(variance + INTERVAL_Z * se, 0))
        ))
      }
    }
  }
  points <- points %>%
    filter(!is.na(high)) %>%
    mutate(arm = factor(arm, levels = ARM_LABELS),
           outcome = factor(outcome, levels = outcomes_here),
           part = factor(part, levels = names(EFFECT_PART_COLOURS)))
  if (nrow(points) > 0) {
    # orientation = "y": side by side along the vertical axis
    beside <- position_dodge(width = 0.6, orientation = "y", reverse = TRUE)
    plot <- ggplot(points, aes(x = sd, y = outcome, colour = part)) +
      geom_linerange(aes(xmin = low, xmax = high), position = beside,
                     linewidth = 0.5, na.rm = TRUE) +
      geom_point(position = beside, size = 1.4, na.rm = TRUE) +
      facet_wrap(~arm) +
      scale_colour_manual(values = EFFECT_PART_COLOURS) +
      scale_y_discrete(limits = rev) +
      scale_x_continuous(limits = c(0, NA), expand = expansion(mult = c(0, 0.05))) +
      labs(x = "Standard deviation (percentage points)", y = NULL) +
      theme(panel.grid.major.y = element_blank()) +
      SMALL_PANEL_TITLES
    file_name <- paste0("fig_effect_sizes_", group_slug(ALL_EXPERTS), ".pdf")
    save_figure(plot, file.path(dirs$figures, file_name))
    exhibits <- bind_rows(exhibits, exhibit_row(
      block, "effect_sizes", ALL_EXPERTS, "figure", file.path("figures", file_name),
      "How much do the house and the expert move a recommendation?", "main",
      note = paste(
        "Standard deviations of the house effects and of the expert effects, in",
        "percentage points of the probability of each technology, from the",
        "agreement of pairs of answers (see the table). Lines: 95% intervals of a",
        "bootstrap over experts. No point: the estimated variance is negative. Gas",
        "and oil heating as one; district heating only in the arm with the option."
      )
    ))
  }

  # 4. The same by group (appendix) --------------------------------------------
  entries <- tibble()
  for (outcome_label in outcomes_here) {
    for (g in EXPERT_GROUPS) {
      entries <- bind_rows(entries, tibble(
        row = outcome_label, label = outcome_label,
        column = paste(GROUP_LABELS_SHORT[[g]], c("house", "expert")),
        name = paste0(c("group_var_h.", "group_var_a."), g, ".", outcome_label),
        kind = "sd"
      ))
    }
  }
  cells <- measure_table(entries, arms_here)
  group_header <- rep(2 * length(EXPERT_GROUPS), length(arms_here))
  names(group_header) <- multiline_header(ARM_LABELS[arms_here], width = 60)
  file_name <- paste0("tab_effect_sizes_groups_", group_slug(ALL_EXPERTS), ".tex")
  table_custom(
    cells, file.path(dirs$tables, file_name),
    notes = latex_text(paste(
      sample_note, "As the table of the spread of the house and the expert",
      "effects, within each group: pairs of two experts of the group only. House:",
      "the SD of the house effects for the group's experts; expert: of the expert",
      "effects within the group, in percentage points. Advisers: energy advisers;",
      "HVAC: HVAC installers; sweeps: chimney sweeps. -- : the estimated variance",
      "is negative.", interval_note
    )),
    col_names = c("", rep(paste0("\\makecell{", rep(GROUP_LABELS_SHORT[EXPERT_GROUPS], each = 2),
                                 "\\\\", c("house", "expert"), "}"),
                          length(arms_here))),
    header = c(" " = 1, group_header)
  )
  exhibits <- bind_rows(exhibits, exhibit_row(
    block, "effect_sizes_groups", ALL_EXPERTS, "table",
    file.path("tables", file_name),
    "The spread of the house and the expert effects, within each group",
    "appendix"
  ))

  # 5. The split of the variance of the answers (appendix) ---------------------
  entries <- tibble()
  for (outcome_label in c(outcomes_here, "All recommendations")) {
    if (outcome_label == "All recommendations") {
      names_k <- paste0("agreement.", c("variance", "kappa_house", "kappa_expert",
                                        "kappa_rest"))
    } else {
      names_k <- paste0(c("var_y.", "share_h.", "share_a.", "share_e."),
                        outcome_label)
    }
    entries <- bind_rows(entries, tibble(
      row = outcome_label, label = outcome_label,
      column = c("variance", "house", "expert", "rest"),
      name = names_k, kind = c("num", "pct", "pct", "pct")
    ))
  }
  cells <- measure_table(entries, arms_here)
  split_header <- rep(4, length(arms_here))
  names(split_header) <- multiline_header(ARM_LABELS[arms_here], width = 40)
  file_name <- paste0("tab_variance_split_", group_slug(ALL_EXPERTS), ".tex")
  table_custom(
    cells, file.path(dirs$tables, file_name),
    notes = latex_text(paste(
      sample_note, "Variance: of the answers for each technology, p(1 - p), and",
      "its sum over the technologies. House, expert and rest: shares of it. The",
      "house: the variance of the house effects; the expert: of the expert",
      "effects; the rest: how far an expert's reaction to a particular house",
      "departs from the average expert's, and chance, an upper bound on the",
      "slope heterogeneity (note 8.2). All recommendations: pooled over the",
      "technologies, the house's share is Fleiss' kappa.", interval_note
    )),
    col_names = c("", rep(c("Variance", "House", "Expert", "Rest"), length(arms_here))),
    header = c(" " = 1, split_header)
  )
  exhibits <- bind_rows(exhibits, exhibit_row(
    block, "variance_split", ALL_EXPERTS, "table", file.path("tables", file_name),
    "The split of the variance of the answers", "appendix"
  ))

  # 6. Agreement within and between groups (appendix) --------------------------
  entries <- tibble()
  for (g in EXPERT_GROUPS) {
    entries <- bind_rows(entries, tibble(
      row = paste("house", g), label = g, column = c("agree", "chance", "above"),
      name = paste0("group.", g, c(".house", ".chance", ".above_house")),
      kind = "pct"
    ))
  }
  group_pairs <- combn(EXPERT_GROUPS, 2)
  for (k in seq_len(ncol(group_pairs))) {
    pair_name <- paste(group_pairs[1, k], "&", group_pairs[2, k])
    entries <- bind_rows(entries, tibble(
      row = paste("pair", pair_name),
      label = paste(GROUP_LABELS_SHORT[[group_pairs[1, k]]], "and",
                    GROUP_LABELS_SHORT[[group_pairs[2, k]]]),
      column = c("agree", "chance", "above"),
      name = paste0("pair.", pair_name, c(".house", ".chance", ".above_house")),
      kind = "pct"
    ))
  }
  for (g in EXPERT_GROUPS) {
    entries <- bind_rows(entries, tibble(
      row = paste("expert", g), label = g, column = c("agree", "chance", "above"),
      name = paste0("group.", g, c(".expert", ".chance_houses", ".above_expert")),
      kind = "pct"
    ))
  }
  cells <- measure_table(entries, arms_here)
  pairs_header <- rep(3, length(arms_here))
  names(pairs_header) <- multiline_header(ARM_LABELS[arms_here], width = 40)
  file_name <- paste0("tab_agreement_groups_", group_slug(ALL_EXPERTS), ".tex")
  table_custom(
    cells, file.path(dirs$tables, file_name),
    notes = latex_text(paste(
      sample_note, "Agreement of two answers, summed over the technologies, as in",
      "the table of agreement, within a group and between two. Two experts of",
      "one group, or one of each of two groups, at the same house; chance: two",
      "such experts at houses drawn independently. Above chance: how alike the",
      "experts react to the houses; between two groups it is the covariance of",
      "the two groups' house effects. The same expert at two different houses:",
      "chance counts pairs of two experts of the group at two different houses.",
      "Advisers: energy advisers; HVAC: HVAC installers; sweeps: chimney sweeps.",
      interval_note
    )),
    col_names = c("", rep(c("Agreement", "Chance", "\\makecell{Above\\\\chance}"),
                          length(arms_here))),
    header = c(" " = 1, pairs_header),
    panels = c("Two experts of one group, the same house" = 6,
               "Two experts of two groups, the same house" = 6,
               "The same expert, two different houses" = 6)
  )
  exhibits <- bind_rows(exhibits, exhibit_row(
    block, "agreement_groups", ALL_EXPERTS, "table", file.path("tables", file_name),
    "Do experts of one group agree more than experts of two?", "appendix"
  ))

  # 7. The house part by attribute and the expert part by characteristic -------
  for (arm_code in arms_here) {
    prepared <- results[[arm_code]]$prepared
    arm_outcomes <- prepared$outcomes
    # denominator: the variance each column's shares divide by
    parts <- list(
      house = list(object = prepared$house, id = "house_part",
                   caption = "What about the house matters?",
                   total = "Main effects of all attributes",
                   rest = "Interactions and curvature", denominator = "var_h.",
                   effects = "house effects"),
      expert = list(object = prepared$expert, id = "expert_part",
                    caption = "What about the expert matters?",
                    total = "All research terms",
                    rest = "Not explained by the research terms",
                    denominator = "expert_part_var_a.", effects = "expert effects")
    )
    for (part_name in names(parts)) {
      part <- parts[[part_name]]
      if (is.null(part$object)) {
        next
      }
      entries <- tibble()
      for (outcome_label in arm_outcomes) {
        prefix <- paste0(part$id, ".", outcome_label, ".")
        row_labels <- c(part$total, part$object$labels, part$rest)
        entries <- bind_rows(entries, tibble(
          row = row_labels, label = row_labels,
          column = outcome_label,
          name = paste0(prefix, c("all", part$object$labels, "rest")),
          kind = "pct", denominator = paste0(part$denominator, outcome_label)
        ))
      }
      cells <- measure_table(entries, arm_code)
      n_rows <- length(part$object$labels)
      if (part_name == "house") {
        part_note <- paste(
          "The vignettes' shares of each technology regressed on the attributes'",
          "main effects, with equal weights. All attributes: the variance of the",
          "fitted values over the vignettes, less its noise (the trace of the",
          "dummies' covariance times the coefficients' variance clustered by",
          "expert), as a share of the variance of the house effects. Each",
          "attribute: its Shapley value, the covariance of its part with the fitted",
          "values, less its noise; the attributes are correlated by the design, as",
          "no house built in 2000 has oil heating or was never renovated, so the",
          "Shapley values add up to the total and can be negative. The rest:",
          "interactions of the attributes and the curvature of probabilities near 0",
          "and 1. Where the house effects of a technology vary little, the shares",
          "of their small variance are imprecise, and their intervals wide."
        )
      } else {
        n_blank <- part$object$n_blank %>%
          filter(n_blank > 0)
        blank_text <- "No research term had a blank."
        if (nrow(n_blank) > 0) {
          blank_text <- paste0(
            "Blanks set to the arm's value of the cleaning, as in the models (the ",
            "mean, or the share of a level, over the arm's completers with a ",
            "group): ",
            paste0(RESEARCH_TERM_LABELS[n_blank$term], " ",
                   fmt_int(n_blank$n_blank), collapse = "; "), "."
          )
        }
        part_note <- paste(
          "The share of each technology among an expert's answers regressed on the",
          "research terms of the main model (selection note 2.2), one row per",
          "completer with a group and two answers or more, as a break-off's later",
          "questions are all blank. As the six houses are",
          "drawn at random, the fitted values describe how the expert effect varies",
          "with the terms. All research terms: their variance over the experts,",
          "less its noise, as a share of the variance of the expert effects of the",
          "same experts. Each term: its Shapley value; terms are correlated, so the",
          "values add up to the total and can be negative. Associations, not",
          "causes: all terms but the profession, Q0a, Q3, Q6 and the degree days",
          "(of the postcode, Q0) were asked after the vignettes. The terms as the",
          "cleaning codes them for the models, those of the rule of 95% only where",
          "they pass it in both arms; each fuel's price and expected change are",
          "terms of their own here.", blank_text
        )
      }
      outcome_header <- c(1, length(arm_outcomes))
      names(outcome_header) <- c(" ", multiline_header(ARM_LABELS[[arm_code]], width = 60))
      file_name <- paste0("tab_", part$id, "_", arm_code, "_",
                          group_slug(ALL_EXPERTS), ".tex")
      table_custom(
        cells, file.path(dirs$tables, file_name),
        notes = latex_text(paste(
          "Answered vignettes of the arm.", part_note,
          "In percent of the variance. -- : the variance of the", part$effects,
          "of the technology is within", SHARE_MIN_SE, "bootstrap standard errors",
          "of 0, or below, too close to 0 for its parts to be told.", interval_note
        )),
        col_names = c("", multiline_header(arm_outcomes, width = 12)),
        header = outcome_header,
        panels = c("Explained" = 2, "Shapley values" = 2 * n_rows, "Rest" = 2)
      )
      # str_to_lower(): the name of the arm in small letters, inside the caption
      exhibits <- bind_rows(exhibits, exhibit_row(
        block, paste0(part$id, "_", arm_code), ALL_EXPERTS, "table",
        file.path("tables", file_name),
        paste0(part$caption, " (", str_to_lower(ARM_LABELS[[arm_code]]), ")"),
        "appendix"
      ))
    }
  }

  # 8. Region and person (appendix) --------------------------------------------
  has_regions <- FALSE
  for (arm_code in arms_here) {
    if (any(results[[arm_code]]$prepared$region$district > 0)) {
      has_regions <- TRUE
    }
  }
  if (has_regions) {
    entries <- tibble()
    for (outcome_label in c(outcomes_here, "All recommendations")) {
      names_k <- paste0(c("share_b_district.", "share_b_state."), outcome_label)
      denominators_k <- paste0(c("region_var_a_district.", "region_var_a_state."),
                               outcome_label)
      if (outcome_label == "All recommendations") {
        names_k <- c("pooled_b_district", "pooled_b_state")
        denominators_k <- c("region_var_a_pooled_district",
                            "region_var_a_pooled_state")
      }
      entries <- bind_rows(entries, tibble(
        row = outcome_label, label = outcome_label,
        column = c("district", "state"), name = names_k, kind = "pct",
        denominator = denominators_k
      ))
    }
    cells <- measure_table(entries, arms_here)
    sample_rows <- tibble(label = c("Experts with a district",
                                    "Experts in a district with two or more",
                                    "Districts with an expert",
                                    "Districts with two experts or more",
                                    "Experts per district, mean"))
    for (arm_code in arms_here) {
      for (level in c("district", "state")) {
        region <- results[[arm_code]]$prepared$region[[level]]
        experts_per_region <- tabulate(region[region > 0])
        experts_per_region <- experts_per_region[experts_per_region > 0]
        sample_rows[[paste(arm_code, level)]] <- c(
          fmt_int(sum(region > 0)),
          fmt_int(sum(experts_per_region[experts_per_region >= 2])),
          fmt_int(length(experts_per_region)),
          fmt_int(sum(experts_per_region >= 2)),
          fmt_num(mean(experts_per_region), 1)
        )
      }
    }
    region_header <- rep(2, length(arms_here))
    names(region_header) <- multiline_header(ARM_LABELS[arms_here], width = 30)
    file_name <- paste0("tab_region_part_", group_slug(ALL_EXPERTS), ".tex")
    table_custom(
      bind_rows(cells, sample_rows), file.path(dirs$tables, file_name),
      notes = latex_text(paste(
        sample_note, "The region's part of the expert effect: the variance of the",
        "region's mean expert effect over the experts, in percent of the variance",
        "of the expert effects of the same experts. Two different experts of one",
        "region at two different houses share only the region. Each answer as its",
        "deviation from the arm's share: the mean product of such pairs in each",
        "region, averaged over the regions with each expert counted once, less",
        "that of any two experts at two different houses. Experts in a region with",
        "two experts or more only, as a region of one has no pair. District: the",
        "NUTS 3 region of the firm's postcode; state: the federal state, as a",
        "check. The district is where",
        "the firm sits, not where its customers live; with few experts per",
        "district the estimate is noisy; what experts of a region share, such as",
        "a training centre or the mix of groups, counts as place. -- : the",
        "variance of the expert effects is within", SHARE_MIN_SE, "bootstrap",
        "standard errors of 0, or below. In the sample panel the columns are",
        "the district and the state.", interval_note
      )),
      col_names = c("", rep(c("District", "State"), length(arms_here))),
      header = c(" " = 1, region_header),
      panels = c("Region's part of the expert effect" = 2 * (length(outcomes_here) + 1),
                 "Sample" = 5)
    )
    exhibits <- bind_rows(exhibits, exhibit_row(
      block, "region_part", ALL_EXPERTS, "table", file.path("tables", file_name),
      "Does it matter where the expert works?", "appendix"
    ))

    # How many experts each district has: what the estimate rests on
    bars <- tibble()
    for (arm_code in arms_here) {
      region <- results[[arm_code]]$prepared$region$district
      experts_per_region <- tabulate(region[region > 0])
      experts_per_region <- experts_per_region[experts_per_region > 0]
      bin <- pmin(experts_per_region, 10)
      for (k in 1:10) {
        bars <- bind_rows(bars, tibble(
          arm = ARM_LABELS[[arm_code]], bin = k, n_districts = sum(bin == k)
        ))
      }
    }
    bars <- bars %>%
      mutate(arm = factor(arm, levels = ARM_LABELS))
    plot <- ggplot(bars, aes(x = bin, y = n_districts)) +
      geom_col(fill = COLOUR_BAR, width = 0.8) +
      facet_wrap(~arm) +
      scale_x_continuous(breaks = 1:10, labels = c(1:9, "10+")) +
      scale_y_continuous(expand = expansion(mult = c(0, 0.08))) +
      labs(x = "Experts in the district", y = "Districts") +
      theme(panel.grid.major.x = element_blank()) +
      SMALL_PANEL_TITLES
    file_name <- paste0("fig_experts_per_region_", group_slug(ALL_EXPERTS), ".pdf")
    save_figure(plot, file.path(dirs$figures, file_name))
    exhibits <- bind_rows(exhibits, exhibit_row(
      block, "experts_per_region", ALL_EXPERTS, "figure",
      file.path("figures", file_name), "How many experts each district has",
      "appendix",
      note = paste(
        "Districts (NUTS 3 regions of the firm's postcode) by the number of",
        "experts with an answered vignette in the arm: what the split into",
        "region and person rests on."
      )
    ))
  }

  # 9. Recommendations per expert, against no differences (note 9.1) -----------
  # Over the experts who answered all six vignettes: how many name the
  # technology 0 to 6 times. Without differences between experts each answer
  # would be an independent draw with its vignette's probability, here the
  # vignette's share among the other experts' answers: the count of an expert is
  # then a sum of six independent draws, whose distribution follows exactly, a
  # step per vignette. Its excess variance is 30 Var(a) (note 9.1).
  count_rows <- tibble()
  for (arm_code in arms_here) {
    prepared <- results[[arm_code]]$prepared
    is_six <- prepared$n_answers == N_VIGNETTES
    if (sum(is_six) == 0) {
      next
    }
    n_vignettes <- length(prepared$vignette_ids)
    answers_per_vignette <- tabulate(prepared$answer_vignette, n_vignettes)
    counts_per_vignette <- rowsum(prepared$Y, prepared$answer_vignette)
    # The answers of the experts with six, in the order of the experts
    answer_rows <- which(is_six[prepared$answer_expert])
    answer_rows <- answer_rows[order(prepared$answer_expert[answer_rows])]
    vignette_of_answer <- prepared$answer_vignette[answer_rows]
    count_bars <- tibble()
    for (j in seq_along(prepared$outcomes)) {
      own <- prepared$Y[answer_rows, j]
      probability <- (counts_per_vignette[vignette_of_answer, j] - own) /
        (answers_per_vignette[vignette_of_answer] - 1)
      # A vignette that only this expert answered: the share of the arm
      probability[!is.finite(probability)] <- mean(prepared$Y[, j])
      # One row per expert, one column per vignette
      probability <- matrix(probability, ncol = N_VIGNETTES, byrow = TRUE)
      distribution <- matrix(0, nrow(probability), N_VIGNETTES + 1)
      distribution[, 1] <- 1
      for (t in seq_len(N_VIGNETTES)) {
        step <- distribution * (1 - probability[, t])
        step[, -1] <- step[, -1] + distribution[, -(N_VIGNETTES + 1)] * probability[, t]
        distribution <- step
      }
      expected <- colMeans(distribution)
      counts <- prepared$M[is_six, j]
      observed <- tabulate(counts + 1, N_VIGNETTES + 1) / sum(is_six)
      values <- 0:N_VIGNETTES
      variance_observed <- mean((counts - mean(counts))^2)
      variance_expected <- sum(values^2 * expected) - sum(values * expected)^2
      count_bars <- bind_rows(count_bars, tibble(
        outcome = prepared$outcomes[j], count = rep(values, 2),
        series = rep(names(COUNT_SERIES_COLOURS), each = length(values)),
        share = c(observed, expected)
      ))
      count_rows <- bind_rows(count_rows, tibble(
        arm = arm_code, outcome = prepared$outcomes[j], n_experts = sum(is_six),
        none_observed = observed[1], none_expected = expected[1],
        all_observed = observed[N_VIGNETTES + 1],
        all_expected = expected[N_VIGNETTES + 1],
        ratio = variance_observed / variance_expected
      ))
    }
    count_bars <- count_bars %>%
      mutate(outcome = factor(outcome, levels = prepared$outcomes),
             series = factor(series, levels = names(COUNT_SERIES_COLOURS)))
    plot <- ggplot(count_bars, aes(x = count, y = share, fill = series)) +
      geom_col(position = position_dodge(width = 0.8), width = 0.75) +
      facet_wrap(~outcome, ncol = 3) +
      scale_fill_manual(values = COUNT_SERIES_COLOURS) +
      scale_x_continuous(breaks = 0:N_VIGNETTES) +
      scale_y_continuous(labels = label_percent(accuracy = 1),
                         expand = expansion(mult = c(0, 0.08))) +
      labs(x = "Vignettes with the technology, of six", y = "Share of the experts") +
      theme(panel.grid.major.x = element_blank())
    file_name <- paste0("fig_answer_counts_", arm_code, "_",
                        group_slug(ALL_EXPERTS), ".pdf")
    save_figure(plot, file.path(dirs$figures, file_name), size = "tall")
    exhibits <- bind_rows(exhibits, exhibit_row(
      block, paste0("answer_counts_", arm_code), ALL_EXPERTS, "figure",
      file.path("figures", file_name),
      paste0("Recommendations per expert (", str_to_lower(ARM_LABELS[[arm_code]]),
             ")"),
      "appendix",
      note = paste0(
        "The ", fmt_int(sum(is_six)), " experts who answered all six vignettes: ",
        "how many name each technology 0 to 6 times. Without differences between ",
        "experts: each answer an independent draw with the vignette's share among ",
        "the other experts' answers, the exact distribution over each expert's own ",
        "vignettes. Mass at 0 and at 6 beyond it shows experts who never or always ",
        "recommend the technology."
      )
    ))
  }
  if (nrow(count_rows) > 0) {
    arms_counted <- intersect(arms_here, count_rows$arm)
    cells <- tibble(label = latex_text(intersect(outcomes_here, count_rows$outcome)))
    count_columns <- c("none_observed", "none_expected", "all_observed",
                       "all_expected", "ratio")
    for (arm_code in arms_counted) {
      in_arm <- count_rows %>%
        filter(arm == arm_code)
      rows_k <- match(cells$label, latex_text(in_arm$outcome))
      cells[[paste(arm_code, "none_observed")]] <- fmt_pct(in_arm$none_observed[rows_k])
      cells[[paste(arm_code, "none_expected")]] <- fmt_pct(in_arm$none_expected[rows_k])
      cells[[paste(arm_code, "all_observed")]] <- fmt_pct(in_arm$all_observed[rows_k])
      cells[[paste(arm_code, "all_expected")]] <- fmt_pct(in_arm$all_expected[rows_k])
      cells[[paste(arm_code, "ratio")]] <- fmt_num(in_arm$ratio[rows_k], 2)
      # The technology is no option in the arm
      for (column in paste(arm_code, count_columns)) {
        cells[[column]][is.na(rows_k)] <- ""
      }
    }
    sample_row <- tibble(label = "Experts with six answers")
    for (arm_code in arms_counted) {
      in_arm <- count_rows %>%
        filter(arm == arm_code)
      sample_row[[paste(arm_code, "none_observed")]] <- fmt_int(in_arm$n_experts[1])
      for (column in setdiff(count_columns, "none_observed")) {
        sample_row[[paste(arm_code, column)]] <- ""
      }
    }
    count_header <- rep(5, length(arms_counted))
    names(count_header) <- multiline_header(ARM_LABELS[arms_counted], width = 50)
    file_name <- paste0("tab_answer_counts_", group_slug(ALL_EXPERTS), ".tex")
    table_custom(
      bind_rows(cells, sample_row), file.path(dirs$tables, file_name),
      notes = latex_text(paste(
        "Experts who answered all six vignettes. Never and always: the share of",
        "the experts who name the technology in none or in all six vignettes,",
        "observed, and expected without differences between experts, each answer",
        "an independent draw with the vignette's share among the other experts'",
        "answers. Ratio: the variance of the counts over its value without",
        "differences, the extra-binomial variation (note 9.1); 1 means no",
        "differences between experts. Gas and oil heating as one."
      )),
      col_names = c("", rep(c("\\makecell{Never,\\\\observed}",
                              "\\makecell{Never,\\\\expected}",
                              "\\makecell{Always,\\\\observed}",
                              "\\makecell{Always,\\\\expected}", "Ratio"),
                            length(arms_counted))),
      header = c(" " = 1, count_header),
      panels = c("Recommendation" = nrow(cells), "Sample" = 1)
    )
    exhibits <- bind_rows(exhibits, exhibit_row(
      block, "answer_counts", ALL_EXPERTS, "table", file.path("tables", file_name),
      "Do experts never or always recommend a technology?", "appendix"
    ))
  }

  # 10. The vignettes ranked by their share of heat pumps (meeting, to-do 5) ---
  heat_pump <- OUTCOME_LABELS[["Wärmepumpe"]]
  ranked <- tibble()
  for (arm_code in arms_here) {
    prepared <- results[[arm_code]]$prepared
    n_vignettes <- length(prepared$vignette_ids)
    answers_per_vignette <- tabulate(prepared$answer_vignette, n_vignettes)
    heat_pumps <- rowsum(prepared$Y[, heat_pump], prepared$answer_vignette)[, 1]
    levels_k <- prepared$vignette_levels
    in_arm <- tibble(
      arm = ARM_LABELS[[arm_code]], vignette_id = prepared$vignette_ids,
      n = answers_per_vignette, share = heat_pumps / answers_per_vignette,
      demand = paste(label_of(levels_k$att_heat_demand, LEVEL_SHORT_LABELS,
                              "heat demand"), "kWh/m²"),
      heating = label_of(levels_k$att_current_heating, LEVEL_SHORT_LABELS,
                         "current heating")
    )
    for (attribute_name in unique(DESIGN_LEVELS$attribute)) {
      in_arm[[attribute_name]] <- label_of(levels_k[[attribute_name]],
                                           LEVEL_SHORT_LABELS, attribute_name)
    }
    in_arm <- in_arm %>%
      arrange(desc(share), vignette_id) %>%
      mutate(rank = row_number(),
             low = pmax(share - INTERVAL_Z * sqrt(share * (1 - share) / n), 0),
             high = pmin(share + INTERVAL_Z * sqrt(share * (1 - share) / n), 1))
    ranked <- bind_rows(ranked, in_arm)
  }
  ranked <- ranked %>%
    mutate(arm = factor(arm, levels = ARM_LABELS),
           demand = factor(demand, levels = names(DEMAND_COLOURS)))
  plot <- ggplot(ranked, aes(x = rank, y = share, colour = demand, shape = heating)) +
    geom_linerange(aes(ymin = low, ymax = high), linewidth = 0.2, alpha = 0.35,
                   show.legend = FALSE) +
    geom_point(size = 1) +
    facet_wrap(~arm) +
    scale_colour_manual(values = DEMAND_COLOURS, name = "Heat demand") +
    scale_shape_manual(values = c("Gas" = 16, "Oil" = 17), name = "Heating") +
    scale_y_continuous(labels = label_percent(accuracy = 1), limits = c(0, 1)) +
    labs(x = "Vignettes, ranked by their share of heat pumps",
         y = "Heat pump share") +
    guides(colour = guide_legend(nrow = 1), shape = guide_legend(nrow = 1)) +
    theme(legend.title = element_text(size = figure_font_size - 2),
          legend.text = element_text(size = figure_font_size - 2)) +
    SMALL_PANEL_TITLES
  file_name <- paste0("fig_vignette_ranking_", group_slug(ALL_EXPERTS), ".pdf")
  save_figure(plot, file.path(dirs$figures, file_name))
  exhibits <- bind_rows(exhibits, exhibit_row(
    block, "vignette_ranking", ALL_EXPERTS, "figure", file.path("figures", file_name),
    "The vignettes ranked by their share of heat pump recommendations", "appendix",
    note = paste(
      "Each point a vignette of the design, its share of heat pump recommendations",
      "among its answers in the arm, with a 95% interval (binomial, normal",
      "approximation). Colour: the heat demand; shape: the current heating. The",
      "rank is within the arm; district heating, an answer only in the arm with",
      "the option, lowers the heat pump's share there."
    )
  ))

  # The ten highest and lowest of each arm; all vignettes where there are 20 or
  # fewer. One table of both arms, and one per arm for a slide, as both arms
  # together are taller than a slide (Max, 2026-12-02)
  ranking_notes <- latex_text(paste(
    "The vignettes of the design with the highest and the lowest share of heat",
    "pump recommendations among their answers, per arm. Rank: within the arm.",
    "Couple: in their 40s or 60s; income: gross a year; heating: the current",
    "one; replacement: due in the next few years, or broken; demand: kWh/m²;",
    "N: answers."
  ))
  ranking_columns <- c("Rank", "Couple", "Income", "Heating", "Replacement",
                       "Built", "Demand", "Distribution", "Share", "N")
  table_rows <- tibble()
  panel_sizes <- integer(0)
  for (arm_code in arms_here) {
    in_arm <- ranked %>%
      filter(arm == ARM_LABELS[[arm_code]])
    if (nrow(in_arm) > 20) {
      parts <- list(highest = in_arm %>% filter(rank <= 10),
                    lowest = in_arm %>% filter(rank > nrow(in_arm) - 10))
    } else {
      parts <- list(all = in_arm)
    }
    arm_rows <- tibble()
    arm_panels <- integer(0)
    for (part_name in names(parts)) {
      part <- parts[[part_name]]
      arm_rows <- bind_rows(arm_rows, tibble(
        rank = fmt_int(part$rank),
        age = part$att_couple_age, income = latex_text(part$att_income),
        heating = part$att_current_heating, timing = part$att_replacement_timing,
        year = part$att_build_year, demand = part$att_heat_demand,
        distribution = part$att_heat_distribution,
        share = fmt_pct(part$share), n = fmt_int(part$n)
      ))
      panel_name <- paste0(ARM_LABELS[[arm_code]], ": ", c(
        highest = "the ten highest", lowest = "the ten lowest", all = "all vignettes"
      )[[part_name]])
      arm_panels[latex_text(panel_name)] <- nrow(part)
    }
    file_name <- paste0("tab_vignette_ranking_", arm_code, "_",
                        group_slug(ALL_EXPERTS), ".tex")
    table_custom(arm_rows, file.path(dirs$tables, file_name),
                 notes = ranking_notes, col_names = ranking_columns,
                 panels = arm_panels)
    exhibits <- bind_rows(exhibits, exhibit_row(
      block, paste0("vignette_ranking_", arm_code), ALL_EXPERTS, "table",
      file.path("tables", file_name),
      paste0("The vignettes ranked by their share of heat pump recommendations, ",
             str_to_lower(ARM_LABELS[[arm_code]])),
      "slides"
    ))
    table_rows <- bind_rows(table_rows, arm_rows)
    panel_sizes <- c(panel_sizes, arm_panels)
  }
  file_name <- paste0("tab_vignette_ranking_", group_slug(ALL_EXPERTS), ".tex")
  table_custom(
    table_rows, file.path(dirs$tables, file_name),
    notes = ranking_notes, col_names = ranking_columns, panels = panel_sizes
  )
  exhibits <- bind_rows(exhibits, exhibit_row(
    block, "vignette_ranking", ALL_EXPERTS, "table", file.path("tables", file_name),
    "The vignettes ranked by their share of heat pump recommendations", "appendix"
  ))
  exhibits
}
