################################################################################
# section_arms_course.R — Block P: where the experts of each arm are and how else
#                         the arms differ, and who took a course on heat pumps
#                         (meeting of 2026-11-25, to-dos 6 and 1)
# Inputs : experts (docs/data_contract.md); research_terms()
# Outputs: maps/map_arm_state_all.pdf; tables/tab_arm_terms_all.tex,
#          tab_course_all.tex
# Checks : those of research_terms(). No minimum cell (Max, 2026-11-24)
################################################################################
# The arm is routed by Q6a, not randomised (project profile): the map and the
# table describe who is in which arm. The research terms as they were answered,
# blanks left out (research_terms(), raw), so that N says how many answered; the
# prices and expectations of all four fuels of the grouped scripts, district
# heating included.

#' Block P of the summary statistics: the arms and the course on heat pumps
#'
#' @param experts one row per expert of the sample, as in experts.rds
#' @param dirs    the folders of the summary statistics: tables, figures, maps
#' @return the list of exhibits of this block
section_arms_course <- function(experts, dirs) {
  block <- "P. The arms and the course on heat pumps"
  exhibits <- tibble()
  if (!has_columns(experts, c("resp_uid", "arm"))) {
    return(exhibits)
  }

  # The rows of a table of the research terms: one panel per term, in the order
  # of RESEARCH_TERM_LABELS (the columns of a fuel's price and expectation come
  # together in research_terms())
  term_rows <- function(columns, leave_out = character(0)) {
    columns %>%
      filter(!(column %in% leave_out)) %>%
      arrange(match(term, names(RESEARCH_TERM_LABELS))) %>%
      transmute(panel = unname(RESEARCH_TERM_LABELS[term]), variable = column,
                kind = kind, level = NA_character_, label = label,
                digits = if_else(kind == "num", 2, 1))
  }

  # 1. Where the experts of each arm are (both arms only) ------------------------
  with_arm <- experts %>%
    filter(!is.na(arm))
  if (n_distinct(with_arm$arm) > 1 && "bundesland" %in% names(with_arm)) {
    state_values <- state_means(with_arm, if_else(with_arm$arm == "fw", 1, 0),
                                digits = 0, percent = TRUE)
    if (nrow(state_values) > 0) {
      plot <- plot_state_map(state_values, "Arm with\nthe option",
                             legend_labels = label_percent(accuracy = 1))
      file_name <- paste0("map_arm_state_", group_slug(ALL_EXPERTS), ".pdf")
      save_figure(plot, file.path(dirs$maps, file_name), size = "map")
      exhibits <- bind_rows(exhibits, exhibit_row(
        block, "arm_state", ALL_EXPERTS, "map", file.path("maps", file_name),
        "Where are the experts with the district-heating option?", "appendix",
        note = paste(
          "The share of the experts with an arm, by the state of the firm's",
          "postcode, in the arm with the district-heating option: those who",
          "answered in Q6a that district heating is available or planned in their",
          "service area, also those who stopped before the vignettes. Routed by",
          "Q6a, not randomised. Grey and \"–\": no expert with an arm from the",
          "state."
        )
      ))
    }

    # 2. How else the arms differ ----------------------------------------------
    terms <- research_terms(with_arm, "fw")
    if (!is.null(terms)) {
      arm_headers <- multiline_header(ARM_LABELS, width = 24)
      names(arm_headers) <- names(ARM_LABELS)
      arm_data <- terms$raw %>%
        mutate(arm_label = factor(label_of(as.character(with_arm$arm), arm_headers,
                                           "arm"), levels = arm_headers))
      file_name <- paste0("tab_arm_terms_", group_slug(ALL_EXPERTS), ".tex")
      summary_table(
        arm_data, term_rows(terms$columns), file.path(dirs$tables, file_name),
        notes = paste(
          "Experts by arm, also those who stopped before the vignettes; N: those",
          "who answered. The research terms of the main model (selection note",
          "2.2) as answered, blanks left out, which the main model sets to the",
          "arm's mean; where the models code a blank themselves, as they do among",
          "those who reached the question: a blank course counts as none, the",
          "heating at home not stated is a group of its own, and a blank price or",
          "expectation is not reported. Log prices of the kWh in cent, of those",
          "who reported one. The arm follows from Q6a and is not randomised.",
          cell_note()
        ),
        by = "arm_label", stats = c("n", "mean", "sd")
      )
      exhibits <- bind_rows(exhibits, exhibit_row(
        block, "arm_terms", ALL_EXPERTS, "table", file.path("tables", file_name),
        "How do the experts of the two arms differ?", "appendix"
      ))
    }
  }

  # 3. Who took a course on heat pumps (to-do 1) -----------------------------------
  # Among the experts who answered Q24: a blank counts as no course in the
  # models, but here only those who answered tell who took one
  course_columns <- c("cpd_hp", "cpd_hp_electrician")
  if (has_columns(experts, c(course_columns, "hp_course"))) {
    answered_q24 <- experts %>%
      filter(!is.na(cpd_hp) | !is.na(cpd_hp_electrician))
    terms <- research_terms(answered_q24, "fw")
    if (!is.null(terms) && n_distinct(answered_q24$hp_course) > 1) {
      course_labels <- c("1" = "With a course", "0" = "Without a course")
      course_data <- terms$raw %>%
        mutate(course_label = factor(course_labels[as.character(answered_q24$hp_course)],
                                     levels = course_labels),
               is_fw = if_else(is.na(answered_q24$arm), NA_real_,
                               if_else(answered_q24$arm == "fw", 1, 0)))
      rows <- bind_rows(
        term_rows(terms$columns, leave_out = "hp_course"),
        tibble(panel = "The arm", variable = "is_fw", kind = "dummy",
               level = NA_character_, label = ARM_LABELS[["fw"]], digits = 1)
      )
      file_name <- paste0("tab_course_", group_slug(ALL_EXPERTS), ".tex")
      summary_table(
        course_data, rows, file.path(dirs$tables, file_name),
        notes = paste(
          "Experts who answered Q24, by whether they completed a course on heat",
          "pumps, or as an electrician for heat pumps, in the last three years;",
          "N: those who answered the question of the row. The research terms of",
          "the main model as answered, blanks left out.", cell_note()
        ),
        by = "course_label", stats = c("n", "mean", "sd")
      )
      exhibits <- bind_rows(exhibits, exhibit_row(
        block, "course", ALL_EXPERTS, "table", file.path("tables", file_name),
        "Who took a course on heat pumps?", "appendix"
      ))
    }
  }
  exhibits
}
