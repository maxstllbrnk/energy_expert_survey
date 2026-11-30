################################################################################
# section_draw.R — Block K: the checks of the draw of the vignettes, the first
#                  assumption of the measures of the answers and of the models
#                  (A1 of the heterogeneity note)
# Inputs : experts, vignettes (docs/data_contract.md); research_terms(),
#          attribute_dummies() and joint_test() (R/functions/)
# Outputs: tables/tab_vignette_draw_all.tex, tab_draw_balance_all.tex;
#          figures/fig_vignette_draw_all.pdf
# Checks : this block is the check. No minimum cell (Max, 2026-11-24)
################################################################################
# Each questionnaire showed six different vignettes, drawn uniformly without
# replacement from the 128 of the design (Max, 2026-11-28). The checks of the
# draw (heterogeneity note, section 0): how often each vignette was drawn and
# answered, that no expert saw one twice, and a balance test of the attributes
# on the research terms, the profession and the arm. Two more: whether an
# expert left a vignette unanswered and answered a later one, which the measures
# of the answers do not expect (Claude's proposal, agreed by Max, 2026-11-30);
# and A1 among those who answered (note, section 2), whether a house predicts
# that an expert stops at it (Claude's proposal, agreed by Max, 2026-11-29).
#
# The test of equal counts. Pearson's chi-squared of the counts over the
# vignettes of the design against an equal count. An expert's vignettes are not
# independent draws, as they differ: the counts O_v have variance s and
# covariances -s/(V - 1), with s = sum_i p_i (1 - p_i), p_i = T_i / V, T_i the
# vignettes of expert i and V those of the design. So the statistic is c times a
# chi-squared with V - 1 degrees of freedom, c = s / E V / (V - 1), E the
# expected count: 122/127 with six vignettes each (Claude's derivation, agreed
# by Max, 2026-11-30; r-reviewer's simulation of 2026-11-28 rejected 5.3% of
# the time at 5%).

#' Block K of the summary statistics: the draw of the vignettes
#'
#' @param experts   one row per expert of the sample, as in experts.rds
#' @param vignettes one row per expert x vignette of the sample, as in vignettes.rds
#' @param dirs      the folders of the summary statistics: tables, figures, maps
#' @return the list of exhibits of this block
section_draw <- function(experts, vignettes, dirs) {
  block <- "K. The vignette draw"
  exhibits <- tibble()
  design_attributes <- unique(DESIGN_LEVELS$attribute)
  if (!has_columns(vignettes, c("resp_uid", "vignette_id", "vig_num", "vig_arm",
                                "vig_rec", design_attributes))) {
    return(exhibits)
  }
  # Every expert with an arm has six vignettes, drawn whether or not the expert
  # got to them (docs/data_contract.md)
  drawn <- vignettes %>%
    filter(!is.na(vig_arm))
  if (nrow(drawn) == 0) {
    return(exhibits)
  }
  arms_here <- intersect(names(ARM_LABELS), as.character(unique(drawn$vig_arm)))
  # The size of the design: the combinations of the levels inside it.
  # expand.grid(): every combination of the levels, one column per attribute
  combinations <- expand.grid(split(DESIGN_LEVELS$level, DESIGN_LEVELS$attribute),
                              stringsAsFactors = FALSE)
  n_design <- sum(is_in_design(combinations))
  # The page of each vignette in the questionnaire, for where an expert left
  vignette_positions <- QUESTIONNAIRE$position[
    match(paste0("vignette_", seq_len(N_VIGNETTES)), QUESTIONNAIRE$item)
  ]

  # 1. How often each vignette was drawn and answered ---------------------------
  # The counts of one arm, the experts with a vignette twice, and the test of
  # equal counts
  count_check <- function(rows) {
    per_expert <- rows %>%
      group_by(resp_uid) %>%
      summarise(n_rows = n(), n_different = n_distinct(vignette_id)) %>%
      ungroup()
    per_vignette <- rows %>%
      count(vignette_id)
    # A vignette of the design that nobody drew counts 0
    counts <- c(per_vignette$n, rep(0, max(n_design - nrow(per_vignette), 0)))
    expected <- nrow(rows) / n_design
    share <- per_expert$n_rows / n_design
    statistic <- sum((counts - expected)^2 / expected)
    scale <- sum(share * (1 - share)) / sum(share) * n_design / (n_design - 1)
    # pchisq(): the probability of a larger statistic under the chi-squared
    p_value <- pchisq(statistic / scale, n_design - 1, lower.tail = FALSE)
    list(n_experts = nrow(per_expert), n_rows = nrow(rows),
         n_all_different = sum(per_expert$n_different == per_expert$n_rows),
         n_twice = sum(per_expert$n_different < per_expert$n_rows),
         expected = expected, sd = sqrt(mean((counts - expected)^2)),
         p = p_value, per_vignette = per_vignette)
  }
  p_text <- function(p_value) {
    if_else(is.na(p_value), "--",
            if_else(p_value < 0.001, "$<$0.001", fmt_num(p_value, 3)))
  }

  cells <- tibble(label = c(
    "Experts", "Vignettes drawn", "Experts whose six vignettes differ",
    "Experts with a vignette drawn twice", "Draws per vignette, expected",
    "Draws per vignette, SD", "Equal draws, p",
    "Experts", "Vignettes answered", "Experts with a vignette answered twice",
    "Experts with an unanswered vignette before an answered one",
    "Answers per vignette, expected", "Answers per vignette, SD",
    "Equal answers, p",
    "Experts who got to the vignettes", "Experts who stopped at one",
    "Test of the attributes, F", "Test of the attributes, p"
  ))
  points <- tibble()
  for (arm_code in arms_here) {
    drawn_arm <- drawn %>%
      filter(vig_arm == arm_code)
    answered_arm <- drawn_arm %>%
      filter(!is.na(vig_rec))
    drawn_check <- count_check(drawn_arm)
    column <- c(
      fmt_int(drawn_check$n_experts), fmt_int(drawn_check$n_rows),
      fmt_int(drawn_check$n_all_different), fmt_int(drawn_check$n_twice),
      fmt_num(drawn_check$expected, 1), fmt_num(drawn_check$sd, 1),
      p_text(drawn_check$p)
    )
    points <- bind_rows(points, drawn_check$per_vignette %>%
                          mutate(arm = ARM_LABELS[[arm_code]], series = "Drawn",
                                 expected = drawn_check$expected))
    # An unanswered vignette before an answered one: the expert skipped a
    # vignette and went on, which the measures of the answers do not expect
    gaps <- drawn_arm %>%
      group_by(resp_uid) %>%
      summarise(has_gap = any(is.na(vig_rec) &
                                vig_num < max(c(0, vig_num[!is.na(vig_rec)])))) %>%
      ungroup()
    if (nrow(answered_arm) > 0) {
      answered_check <- count_check(answered_arm)
      column <- c(column,
                  fmt_int(answered_check$n_experts), fmt_int(answered_check$n_rows),
                  fmt_int(answered_check$n_twice), fmt_int(sum(gaps$has_gap)),
                  fmt_num(answered_check$expected, 1),
                  fmt_num(answered_check$sd, 1), p_text(answered_check$p))
      points <- bind_rows(points, answered_check$per_vignette %>%
                            mutate(arm = ARM_LABELS[[arm_code]], series = "Answered",
                                   expected = answered_check$expected))
    } else {
      column <- c(column, "0", "0", "--", "--", "--", "--", "--")
    }

    # 2. Does a house predict that the expert stops at it? ---------------------
    # Where an expert left: the page after the last question they answered, as
    # in block B. One row per expert and vignette the expert got to, the stop
    # an expert who did not complete and left on that vignette's page; an
    # expert who answered Q6a and nothing after left on the first vignette's
    # page. The stop on the attributes of that vignette, with the positions as
    # fixed effects, clustered by expert: by A1, no attribute should predict it.
    # The F test with G - 1 degrees of freedom.
    stop_cells <- c("--", "--", "--", "--")
    if (has_columns(experts, c("resp_uid", "is_complete", "last_question_position"))) {
      at_risk <- drawn_arm %>%
        select(resp_uid, vig_num, all_of(design_attributes)) %>%
        left_join(experts %>%
                    select(resp_uid, is_complete, last_question_position),
                  by = "resp_uid", relationship = "many-to-one") %>%
        mutate(page_before = vignette_positions[vig_num] - 1) %>%
        filter(is_complete | last_question_position >= page_before) %>%
        mutate(stop = if_else(!is_complete & last_question_position == page_before,
                              1, 0))
      stop_cells[1:2] <- c(fmt_int(n_distinct(at_risk$resp_uid)),
                           fmt_int(sum(at_risk$stop)))
      if (sum(at_risk$stop) > 0 && n_distinct(at_risk$resp_uid) > 2) {
        dummies <- attribute_dummies(at_risk)
        at_risk <- bind_cols(at_risk, as_tibble(dummies$values))
        # as.formula(): the text of the formula as a formula
        stop_formula <- as.formula(paste(
          "stop ~", paste(dummies$dummy_levels$column, collapse = " + "), "| vig_num"
        ))
        model <- fixest::feols(stop_formula, data = at_risk, cluster = ~resp_uid,
                               ssc = fixest::ssc(K.adj = FALSE))
        test <- joint_test(model, dummies$dummy_levels$column)
        stop_cells[3] <- paste0(fmt_num(test$f, 2), " (", test$df1, ", ",
                                test$df2, ")")
        stop_cells[4] <- p_text(test$p)
      }
    }
    cells[[arm_code]] <- c(column, stop_cells)
  }
  file_name <- paste0("tab_vignette_draw_", group_slug(ALL_EXPERTS), ".tex")
  table_custom(
    cells, file.path(dirs$tables, file_name),
    notes = latex_text(paste(
      "Drawn: the six vignettes of every expert with an arm, also of those who",
      "stopped before them; answered: those with a recommendation. Each",
      "questionnaire should show six different vignettes, drawn uniformly",
      "without replacement from the", n_design, "of the design: no expert",
      "with a vignette twice, and an equal count per vignette, up to chance.",
      "Equal draws: Pearson's chi-squared test of the counts per vignette",
      "against an equal count, scaled for the draw without replacement, under",
      "which an expert's vignettes are not independent draws. SD: of the counts",
      "over the vignettes. An unanswered vignette before an answered one: a",
      "skipped vignette, which the measures of the answers do not expect.",
      "Stopping at a house: as in block B, an expert left on the page after the",
      "last question answered; one row per expert and vignette the expert got",
      "to, whether the expert stopped there, on the attributes of that vignette",
      "and its position, clustered by expert, F test of all attributes with",
      "G - 1 degrees of freedom: if experts stop because of what they see, the",
      "answered vignettes are not a random draw among those who answer. -- : no",
      "expert stopped at a vignette, or the sample has no time of the stop."
    )),
    col_names = c("", multiline_header(ARM_LABELS[arms_here], width = 24)),
    panels = c("Drawn" = 7, "Answered" = 7, "Stopping at a house" = 4)
  )
  exhibits <- bind_rows(exhibits, exhibit_row(
    block, "vignette_draw", ALL_EXPERTS, "table", file.path("tables", file_name),
    "Was each vignette drawn equally often, and none twice?", "appendix"
  ))

  points <- points %>%
    mutate(arm = factor(arm, levels = ARM_LABELS),
           series = factor(series, levels = c("Drawn", "Answered")))
  expected_lines <- points %>%
    distinct(arm, series, expected)
  plot <- ggplot(points, aes(x = vignette_id, y = n, colour = series)) +
    geom_hline(data = expected_lines,
               aes(yintercept = expected, colour = series), linewidth = 0.4,
               linetype = "22") +
    geom_point(size = 0.8) +
    facet_wrap(~arm) +
    scale_colour_manual(values = c("Drawn" = COLOUR_INK, "Answered" = COLOUR_BAR)) +
    scale_y_continuous(limits = c(0, NA), expand = expansion(mult = c(0, 0.08))) +
    labs(x = "Vignette of the design", y = "Experts") +
    SMALL_PANEL_TITLES
  file_name <- paste0("fig_vignette_draw_", group_slug(ALL_EXPERTS), ".pdf")
  save_figure(plot, file.path(dirs$figures, file_name))
  exhibits <- bind_rows(exhibits, exhibit_row(
    block, "vignette_draw", ALL_EXPERTS, "figure", file.path("figures", file_name),
    "How often each vignette was drawn and answered", "appendix",
    note = paste(
      "Each point a vignette of the design: the experts of the arm who drew it, of",
      "every expert with an arm, and who answered it. Dashed: the count if every",
      "vignette were drawn, or answered, equally often."
    )
  ))

  # 3. The balance of the attributes on the expert -----------------------------
  # The answered vignettes of the completers with a group: each dummy of an
  # attribute on the research terms (with the profession) and the arm, clustered
  # by expert, F test of all of them with G - 1 degrees of freedom. The research
  # terms of each arm, blanks set to the arm's mean (research_terms()); a term
  # that only one arm has (the district heating price) is 0 in the other.
  # Completers only (Max, 2026-11-30): a break-off has every question after the
  # vignettes blank, and the models' coding of a blank (a price or an
  # expectation not reported, no course, the heating at home not stated) would
  # flag that the expert stopped, after the vignettes were drawn. Without
  # is_complete (a sample built by hand), every expert counts.
  answered <- drawn %>%
    filter(!is.na(vig_rec), !is.na(expert_group))
  if ("is_complete" %in% names(experts)) {
    # coalesce(): not complete where is_complete is NA
    completers <- experts$resp_uid[coalesce(experts$is_complete, FALSE)]
    answered <- answered %>%
      filter(resp_uid %in% completers)
  }
  terms <- tibble()
  for (arm_code in arms_here) {
    arm_experts <- experts %>%
      filter(resp_uid %in% answered$resp_uid[answered$vig_arm == arm_code])
    arm_terms <- research_terms(arm_experts, arm_code)
    if (is.null(arm_terms)) {
      terms <- NULL
      break
    }
    terms <- bind_rows(terms, arm_terms$values)
  }
  if (!is.null(terms) && nrow(answered) > 0) {
    term_columns <- setdiff(names(terms), "resp_uid")
    # coalesce(): 0 where the other arm has no such term
    for (column in term_columns) {
      terms[[column]] <- coalesce(terms[[column]], 0)
    }
    # all_of(): the columns named in the vector
    balance_data <- answered %>%
      select(resp_uid, vig_arm, all_of(design_attributes)) %>%
      left_join(terms, by = "resp_uid", relationship = "many-to-one") %>%
      mutate(is_fw = if_else(vig_arm == "fw", 1, 0))
    regressors <- term_columns
    if (length(arms_here) > 1) {
      regressors <- c(regressors, "is_fw")
    }
    # A regressor that does not vary cannot enter
    is_varying <- logical(length(regressors))
    for (k in seq_along(regressors)) {
      is_varying[k] <- n_distinct(balance_data[[regressors[k]]]) > 1
    }
    regressors <- regressors[is_varying]
    dummies <- attribute_dummies(balance_data)
    balance_cells <- tibble()
    if (length(regressors) > 0 &&
        n_distinct(balance_data$resp_uid) > length(regressors) + 1) {
      # reformulate(): the formula level ~ the regressors
      balance_formula <- reformulate(regressors, response = "level")
      dummy_levels <- dummies$dummy_levels
      for (k in seq_len(nrow(dummy_levels))) {
        balance_data$level <- dummies$values[, dummy_levels$column[k]]
        model <- fixest::feols(balance_formula, data = balance_data,
                               cluster = ~resp_uid, ssc = fixest::ssc(K.adj = FALSE))
        test <- joint_test(model, regressors)
        balance_cells <- bind_rows(balance_cells, tibble(
          label = latex_text(paste0(dummy_levels$attribute_label[k], ": ",
                                    dummy_levels$level_label[k])),
          share = fmt_pct(mean(balance_data$level)),
          f = fmt_num(test$f, 2), df = paste0(test$df1, ", ", test$df2),
          p = p_text(test$p)
        ))
      }
      balance_cells <- bind_rows(balance_cells, tibble(
        label = c("Answered vignettes", "Experts"),
        share = c(fmt_int(nrow(balance_data)),
                  fmt_int(n_distinct(balance_data$resp_uid))),
        f = "", df = "", p = ""
      ))
      # What the note says depends on the arms of the sample: an estimation
      # folder has one. str_to_lower(): its name in small letters, in a sentence
      if (length(arms_here) > 1) {
        arm_text <- paste(
          "both arms together. Each level of an attribute, as a 0/1 variable,",
          "regressed on the research terms of the main model (selection note 2.2,",
          "with the profession) and the arm, clustered by expert. The research",
          "terms of each arm, blanks set to the arm's mean or share; the price and",
          "the expectation of district heating are 0 in the arm without the",
          "option."
        )
      } else {
        arm_text <- paste0(
          "of the arm ", str_to_lower(ARM_LABELS[[arms_here]]), ". Each level of ",
          "an attribute, as a 0/1 variable, regressed on the research terms of ",
          "the main model (selection note 2.2, with the profession), clustered by ",
          "expert. Blanks set to the mean or share."
        )
      }
      file_name <- paste0("tab_draw_balance_", group_slug(ALL_EXPERTS), ".tex")
      table_custom(
        balance_cells, file.path(dirs$tables, file_name),
        notes = latex_text(paste(
          "Answered vignettes of the completers with a group,", arm_text,
          "F: the",
          "test that none of them predicts the level, with G - 1 degrees of",
          "freedom of the denominator; balanced, as the draw makes it, means a",
          "large p. Share: of the answered vignettes with the level. The p-values",
          "are not adjusted for testing", nrow(dummy_levels), "levels."
        )),
        col_names = c("Level", "Share", "F", "df", "p"),
        panels = c("Level of the attribute" = nrow(dummy_levels), "Sample" = 2)
      )
      exhibits <- bind_rows(exhibits, exhibit_row(
        block, "draw_balance", ALL_EXPERTS, "table", file.path("tables", file_name),
        "Are the attributes unrelated to who the expert is?", "appendix"
      ))
    }
  }
  exhibits
}
