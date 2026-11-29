################################################################################
# section_staircases.R — Block O: how well the time and risk staircases measured
#                        (selection note 4.5), before Max decides whether the
#                        preferences enter the main model
# Inputs : experts (docs/data_contract.md): the scores and the times of the
#          staircases of R/cleaning/00_preferences.R
# Outputs: tables/tab_staircases_<group>.tex, tab_staircase_age_all.tex;
#          figures/fig_staircase_age_all.pdf
# Checks : unknown answers (summary_exhibits()). No minimum cell (Max,
#          2026-11-24)
################################################################################
# The completers, the base of the reference model of the preferences. Per
# staircase: how many made a choice and went through the whole staircase, how
# many ended at an extreme (always the same choice: the floor or the ceiling of
# the measure), how fast the decisions were made, and whether the scores vary
# with age as in population surveys (Dohmen et al. 2011; Falk et al. 2018), the
# registered secondary analysis "risk and patience by age".

#' Block O of the summary statistics: the check of the staircases
#'
#' @param experts one row per expert of the sample, as in experts.rds
#' @param dirs    the folders of the summary statistics: tables, figures, maps
#' @return the list of exhibits of this block
section_staircases <- function(experts, dirs) {
  block <- "O. The staircases"
  exhibits <- tibble()
  staircases <- names(STAIRCASE_LABELS)
  needed <- c("is_complete", paste0(rep(staircases, each = 4),
                                    c("_score", "_cell", "_levels", "_complete")))
  if (!has_columns(experts, needed)) {
    return(exhibits)
  }
  completers <- experts %>%
    filter(is_complete)
  if (nrow(completers) == 0) {
    return(exhibits)
  }

  # 1. Completion, the ends and the times (all experts and each group) -----------
  # The extremes: the lowest cell, the same choice every time towards the
  # impatient or the safe end, and the highest, towards the patient or the risky
  # end; among those who went through the whole staircase
  ends <- tribble(
    ~staircase, ~low,                            ~high,
    "tp",       "Always took the money today",   "Always waited",
    "risk",     "Always took the sure payment",  "Always took the lottery"
  )
  rows <- tibble()
  for (s in staircases) {
    levels_s <- completers[[paste0(s, "_levels")]]
    cell_s <- completers[[paste0(s, "_cell")]]
    is_whole <- completers[[paste0(s, "_complete")]]
    completers[[paste0(s, "_started")]] <- if_else(levels_s > 0, 1, 0)
    completers[[paste0(s, "_whole")]] <- if_else(levels_s > 0, 1 * is_whole, NA_real_)
    completers[[paste0(s, "_low_end")]] <- if_else(is_whole, 1 * (cell_s == 0), NA_real_)
    completers[[paste0(s, "_high_end")]] <- if_else(is_whole,
                                                   1 * (cell_s == 2^levels_s - 1),
                                                   NA_real_)
    completers[[paste0(s, "_depth")]] <- if_else(levels_s > 0, levels_s, NA_integer_)
    # The seconds of each decision: the time of the node the expert answered at
    # that level (the cleaning walks the branches; a stray answer off the branch
    # would add its time, which the cleaning report counts). The time columns of
    # the data, one per node: time_tp_3ab is level 3. str_subset(): the names
    # that match; str_remove(): the name without the prefix; str_sub(): its
    # first character, the level.
    time_columns <- str_subset(names(completers), paste0("^time_", s, "_[1-5]"))
    level_of_column <- as.integer(str_sub(str_remove(time_columns,
                                                     paste0("^time_", s, "_")), 1, 1))
    for (k in 1:5) {
      columns_k <- time_columns[level_of_column == k]
      seconds <- rowSums(as.matrix(completers[, columns_k, drop = FALSE]),
                         na.rm = TRUE)
      answered_k <- rowSums(!is.na(as.matrix(completers[, columns_k, drop = FALSE])))
      completers[[paste0(s, "_seconds_", k)]] <- if_else(answered_k > 0, seconds,
                                                         NA_real_)
    }
    seconds_all <- rowSums(as.matrix(completers[, time_columns, drop = FALSE]),
                           na.rm = TRUE)
    completers[[paste0(s, "_seconds_all")]] <- if_else(levels_s > 0, seconds_all,
                                                       NA_real_)
    end_labels <- ends %>%
      filter(staircase == s)
    rows <- bind_rows(rows, tibble(
      panel = STAIRCASE_LABELS[[s]],
      variable = paste0(s, c("_started", "_whole", "_low_end", "_high_end",
                             "_depth", paste0("_seconds_", 1:5), "_seconds_all")),
      kind = c("dummy", "dummy", "dummy", "dummy", rep("num", 7)),
      level = NA_character_,
      label = c("Made at least one choice", "Went through the whole staircase",
                end_labels$low, end_labels$high, "Choices made",
                paste("Seconds, decision", 1:5), "Seconds, all decisions"),
      digits = c(1, 1, 1, 1, 2, rep(1, 6))
    ))
  }
  staircase_notes <- paste(
    "Completed questionnaires. The staircases of the Global Preference Survey",
    "(Falk et al. 2018): up to five binary choices, each setting the terms of the",
    "next. Time: 100 euro today or more in 12 months; risk: a lottery with a 50%",
    "chance of 300 euro or a sure payment. Made at least one choice: of all",
    "completers. Whole staircase: as deep as the expert's branch goes, among",
    "those who made a choice; the always-rows among those, the same choice every",
    "time, the lowest or the highest cell of the score, where the staircase",
    "cannot tell the experts apart any more. Seconds: the time on the page of",
    "each decision, not trimmed, so the mean moves with a page left open and the",
    "quartiles do not."
  )
  exhibits <- bind_rows(exhibits, summary_exhibits(
    completers, rows, "staircases", "How well did the staircases measure?",
    staircase_notes, block, "appendix", dirs
  ))

  # 2. The scores by age (all experts) -------------------------------------------
  # Bands of age (Claude's proposal, agreed by Max, 2026-11-29), and the slope
  # of the score per ten
  # years, robust to heteroskedasticity (each expert a cluster of one)
  if (!("age" %in% names(completers)) || all(is.na(completers$age))) {
    return(exhibits)
  }
  completers <- completers %>%
    mutate(age_band = case_when(
      age < 40 ~ AGE_BAND_LABELS[1],
      age < 50 ~ AGE_BAND_LABELS[2],
      age < 60 ~ AGE_BAND_LABELS[3],
      !is.na(age) ~ AGE_BAND_LABELS[4]
    ),
    age_10 = age / 10)
  versions <- c(ALL_EXPERTS, EXPERT_GROUPS)
  age_cells <- tibble()
  age_points <- tibble()
  for (s in staircases) {
    for (version in versions) {
      if (version == ALL_EXPERTS) {
        in_version <- completers
      } else {
        in_version <- completers %>%
          filter(expert_group == version)
      }
      in_version$score <- in_version[[paste0(s, "_score")]]
      in_version <- in_version %>%
        filter(!is.na(age), !is.na(score))
      row_cells <- tibble(label = latex_text(version), n = fmt_int(nrow(in_version)))
      for (band in AGE_BAND_LABELS) {
        scores <- in_version$score[in_version$age_band == band]
        row_cells[[band]] <- if_else(length(scores) > 0, fmt_num(mean(scores), 2), "--")
        if (length(scores) > 0) {
          age_points <- bind_rows(age_points, tibble(
            staircase = STAIRCASE_LABELS[[s]], version = version, band = band,
            mean = mean(scores), n = length(scores),
            se = if_else(length(scores) > 1, sd(scores) / sqrt(length(scores)),
                         NA_real_)
          ))
        }
      }
      row_cells$slope <- "--"
      row_cells$p <- "--"
      if (nrow(in_version) > 2 && n_distinct(in_version$age) > 1) {
        model <- fixest::feols(score ~ age_10, data = in_version,
                               cluster = ~resp_uid, ssc = fixest::ssc(K.adj = FALSE))
        coefficients <- fixest::coeftable(model)
        p_value <- coefficients["age_10", 4]
        row_cells$slope <- paste0(fmt_num(coefficients["age_10", 1], 3), " (",
                                  fmt_num(coefficients["age_10", 2], 3), ")")
        row_cells$p <- if_else(p_value < 0.001, "$<$0.001", fmt_num(p_value, 3))
      }
      age_cells <- bind_rows(age_cells, row_cells)
    }
  }
  if (nrow(age_points) == 0) {
    return(exhibits)
  }
  panel_sizes <- rep(length(versions), length(staircases))
  names(panel_sizes) <- latex_text(unname(STAIRCASE_LABELS[staircases]))
  file_name <- paste0("tab_staircase_age_", group_slug(ALL_EXPERTS), ".tex")
  table_custom(
    age_cells, file.path(dirs$tables, file_name),
    notes = latex_text(paste(
      "Completed questionnaires with a score and an age. The mean score (0 the",
      "least, 1 the most patient or willing to take risks) by age, and the slope",
      "of the score per ten years of age, its standard error in parentheses,",
      "robust to heteroskedasticity. In population surveys the willingness to",
      "take risks falls with age (Dohmen et al. 2011); a score that does not vary",
      "with age as there is a reason to doubt what the staircase measured."
    )),
    col_names = c("", "N", AGE_BAND_LABELS, "Slope per 10 years", "p"),
    header = c(" " = 2, "Mean score by age" = length(AGE_BAND_LABELS), " " = 2),
    panels = panel_sizes
  )
  exhibits <- bind_rows(exhibits, exhibit_row(
    block, "staircase_age", ALL_EXPERTS, "table", file.path("tables", file_name),
    "Do patience and risk tolerance vary with age?", "appendix"
  ))

  age_points <- age_points %>%
    mutate(staircase = factor(staircase, levels = STAIRCASE_LABELS),
           version = factor(version, levels = versions),
           band = factor(band, levels = AGE_BAND_LABELS),
           low = mean - INTERVAL_Z * se, high = mean + INTERVAL_Z * se)
  beside <- position_dodge(width = 0.5)
  plot <- ggplot(age_points, aes(x = band, y = mean, colour = version,
                                 linetype = version, group = version)) +
    geom_linerange(aes(ymin = low, ymax = high), position = beside,
                   linewidth = 0.4, linetype = "solid", na.rm = TRUE) +
    geom_line(position = beside, linewidth = 0.5) +
    geom_point(position = beside, size = 1.2) +
    facet_wrap(~staircase) +
    scale_colour_manual(values = GROUP_COLOURS[versions]) +
    scale_linetype_manual(values = GROUP_LINETYPES[versions]) +
    labs(x = "Age", y = "Mean score") +
    theme(panel.grid.major.x = element_blank(),
          legend.key.width = unit(18, "pt")) +
    SMALL_PANEL_TITLES
  file_name <- paste0("fig_staircase_age_", group_slug(ALL_EXPERTS), ".pdf")
  save_figure(plot, file.path(dirs$figures, file_name))
  exhibits <- bind_rows(exhibits, exhibit_row(
    block, "staircase_age", ALL_EXPERTS, "figure", file.path("figures", file_name),
    "Do patience and risk tolerance vary with age?", "appendix",
    note = paste(
      "Completed questionnaires with a score and an age: the mean score of each",
      "staircase by age, with 95% intervals of the mean. 0 the least, 1 the most",
      "patient or willing to take risks."
    )
  ))
  exhibits
}
