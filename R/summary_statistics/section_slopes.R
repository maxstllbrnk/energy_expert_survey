################################################################################
# section_slopes.R — Block M: do the groups react differently to the same house?
#                    The linear probability model with attribute x group
#                    interactions (heterogeneity note, section 10, item 1)
# Inputs : vignettes (docs/data_contract.md); attribute_dummies() and
#          joint_test() (R/functions/answer_measures.R)
# Outputs: tables/tab_slopes_all.tex, tab_slope_coefficients_<arm>_all.tex
# Checks : the table counts the answers each model uses (nobs()) and those left
#          out with an expert of a single answer. No minimum cell (Max,
#          2026-11-24)
################################################################################
# For each outcome of the main run and each arm: y = 1 if the expert recommends
# the outcome, on every attribute x group interaction (the HVAC installers and
# the chimney sweeps against the energy advisers), with a fixed effect per
# expert and per vignette, which take up every expert's level and the
# attributes' main effects; clustered by expert (fixest). The joint test of the
# interactions: the cluster-robust F with G - 1 degrees of freedom (note, section
# 10). It asks whether an attribute moves the probability by the same points in
# every group; the slope model of pass 2 asks the same of the log-odds, which
# can differ where the groups' baseline probabilities differ (note 8.6).

#' Block M of the summary statistics: slope heterogeneity by group
#'
#' @param experts   one row per expert of the sample, as in experts.rds (unused:
#'                  the group is in the vignettes; kept so that every section
#'                  that reads vignettes is called alike)
#' @param vignettes one row per expert x vignette of the sample, as in vignettes.rds
#' @param dirs      the folders of the summary statistics: tables, figures, maps
#' @return the list of exhibits of this block
section_slopes <- function(experts, vignettes, dirs) {
  block <- "M. Slope heterogeneity"
  exhibits <- tibble()
  design_attributes <- unique(DESIGN_LEVELS$attribute)
  if (!has_columns(vignettes, c("resp_uid", "vignette_id", "vig_rec", "vig_arm",
                                "expert_group", design_attributes))) {
    return(exhibits)
  }

  # 1. The regressors ------------------------------------------------------------
  answered <- vignettes %>%
    filter(!is.na(vig_rec), !is.na(vig_arm), !is.na(expert_group)) %>%
    mutate(answer = as.character(vig_rec),
           outcome = if_else(answer %in% c("Gasheizung", "Ölheizung"), GAS_OR_OIL,
                             answer))
  dummies <- attribute_dummies(answered)
  dummy_levels <- dummies$dummy_levels
  answered <- bind_cols(answered, as_tibble(dummies$values))
  # Each level of an attribute times each group but the energy advisers, the
  # reference group of the models
  interactions <- tibble()
  for (g in EXPERT_GROUPS[-1]) {
    for (k in seq_len(nrow(dummy_levels))) {
      column <- paste0(dummy_levels$column[k], "_x_", group_slug(g))
      answered[[column]] <- answered[[dummy_levels$column[k]]] *
        (answered$expert_group == g)
      interactions <- bind_rows(interactions, tibble(
        column = column, group = g,
        label = paste0(GROUP_LABELS_SHORT[[g]], " × ",
                       dummy_levels$attribute_label[k], ": ",
                       dummy_levels$level_label[k])
      ))
    }
  }

  # 2. One model per outcome and arm ---------------------------------------------
  tests <- tibble()
  models <- list()
  for (arm_code in names(ARM_LABELS)) {
    in_arm <- answered %>%
      filter(vig_arm == arm_code)
    # An interaction needs the group in the arm, and the comparison a second group
    if (n_distinct(in_arm$expert_group) < 2) {
      next
    }
    columns <- interactions$column[interactions$group %in% in_arm$expert_group]
    is_varying <- logical(length(columns))
    for (k in seq_along(columns)) {
      is_varying[k] <- n_distinct(in_arm[[columns[k]]]) > 1
    }
    columns <- columns[is_varying]
    if (length(columns) == 0 || n_distinct(in_arm$resp_uid) <= length(columns) + 1) {
      next
    }
    # as.formula(): the text of the formula as a formula
    slope_formula <- as.formula(paste(
      "y ~", paste(columns, collapse = " + "), "| resp_uid + vignette_id"
    ))
    outcomes <- names(OUTCOME_LABELS)[names(OUTCOME_LABELS) %in% in_arm$outcome]
    for (outcome_name in outcomes) {
      in_arm$y <- 1 * (in_arm$outcome == outcome_name)
      # fixest leaves out the only answer of an expert or a vignette, a fixed
      # effect of one observation that carries no variation; the table counts
      # them, so fixest's note on them is off (notes = FALSE). obs(): the rows
      # of the data the model used.
      model <- fixest::feols(slope_formula, data = in_arm, cluster = ~resp_uid,
                             ssc = fixest::ssc(K.adj = FALSE), notes = FALSE)
      test <- joint_test(model, columns)
      tests <- bind_rows(tests, tibble(
        arm = arm_code, outcome = OUTCOME_LABELS[[outcome_name]], f = test$f,
        df1 = test$df1, df2 = test$df2, p = test$p, n = nobs(model),
        n_experts = n_distinct(in_arm$resp_uid[fixest::obs(model)]),
        n_left_out = nrow(in_arm) - nobs(model)
      ))
      models[[arm_code]][[OUTCOME_LABELS[[outcome_name]]]] <- model
    }
  }
  if (nrow(tests) == 0) {
    return(exhibits)
  }

  # 3. The joint tests (main) ------------------------------------------------------
  arms_here <- intersect(names(ARM_LABELS), tests$arm)
  outcomes_here <- intersect(unname(OUTCOME_LABELS), tests$outcome)
  cells <- tibble(label = latex_text(outcomes_here))
  sample_cells <- tibble(label = c("Answered vignettes", "Experts",
                                   "Left out: the only answer of an expert or vignette"))
  for (arm_code in arms_here) {
    in_arm <- tests %>%
      filter(arm == arm_code)
    rows_k <- match(outcomes_here, in_arm$outcome)
    p_values <- in_arm$p[rows_k]
    cells[[paste(arm_code, "f")]] <- fmt_num(in_arm$f[rows_k], 2)
    cells[[paste(arm_code, "df")]] <- paste0(in_arm$df1[rows_k], ", ",
                                             in_arm$df2[rows_k])
    cells[[paste(arm_code, "p")]] <- if_else(p_values < 0.001, "$<$0.001",
                                             fmt_num(p_values, 3))
    # District heating is no option without it
    cells[[paste(arm_code, "f")]][is.na(rows_k)] <- ""
    cells[[paste(arm_code, "df")]][is.na(rows_k)] <- ""
    cells[[paste(arm_code, "p")]][is.na(rows_k)] <- ""
    sample_cells[[paste(arm_code, "f")]] <- c(fmt_int(in_arm$n[1]),
                                              fmt_int(in_arm$n_experts[1]),
                                              fmt_int(in_arm$n_left_out[1]))
    sample_cells[[paste(arm_code, "df")]] <- ""
    sample_cells[[paste(arm_code, "p")]] <- ""
  }
  test_header <- rep(3, length(arms_here))
  names(test_header) <- multiline_header(ARM_LABELS[arms_here], width = 30)
  file_name <- paste0("tab_slopes_", group_slug(ALL_EXPERTS), ".tex")
  table_custom(
    bind_rows(cells, sample_cells), file.path(dirs$tables, file_name),
    notes = latex_text(paste(
      "Answered vignettes of the experts with a group. For each recommendation",
      "(1 if recommended, else 0) and arm, a linear probability model on every",
      "level of the attributes times the HVAC installers and times the chimney",
      "sweeps, against the energy advisers, with a fixed effect per expert and",
      "per vignette, which take up each expert's level and the attributes' main",
      "effects. F: the test that every interaction is 0, that the attributes move",
      "the probability by the same points in every group; clustered by expert,",
      "with G - 1 degrees of freedom of the denominator (df: of the numerator and",
      "the denominator). The p-values are not adjusted for testing several",
      "recommendations. The only answer of an expert or of a vignette has no",
      "variation within its fixed effect and is left out (fixest). Gas and oil",
      "heating as one."
    )),
    col_names = c("", rep(c("F", "df", "p"), length(arms_here))),
    header = c(" " = 1, test_header),
    panels = c("Recommendation" = length(outcomes_here), "Sample" = 3)
  )
  exhibits <- bind_rows(exhibits, exhibit_row(
    block, "slopes", ALL_EXPERTS, "table", file.path("tables", file_name),
    "Do the groups react differently to the same house?", "main"
  ))

  # 4. The coefficients (appendix) -------------------------------------------------
  coefficient_labels <- latex_text(interactions$label)
  names(coefficient_labels) <- interactions$column
  # str_to_lower(): the name of the arm in small letters, inside a sentence
  for (arm_code in arms_here) {
    file_name <- paste0("tab_slope_coefficients_", arm_code, "_",
                        group_slug(ALL_EXPERTS), ".tex")
    arm_models <- models[[arm_code]]
    names(arm_models) <- multiline_header(names(arm_models), width = 12)
    table_regression(
      arm_models, file.path(dirs$tables, file_name),
      coef_labels = coefficient_labels[names(coefficient_labels) %in%
                                         names(coef(models[[arm_code]][[1]]))],
      notes = latex_text(paste(
        "Answered vignettes of the experts with a group in the arm",
        str_to_lower(ARM_LABELS[[arm_code]]), "(the arm follows from Q6a). Linear",
        "probability models, one per recommendation (1 if recommended, else 0):",
        "the interactions of each level of the attributes with the HVAC",
        "installers and the chimney sweeps, against the energy advisers, with",
        "fixed effects per expert and per vignette. Standard errors clustered by",
        "expert, in parentheses. HVAC: HVAC installers; sweeps: chimney sweeps.",
        "Gas and oil heating as one."
      )),
      gof_labels = c(nobs = "Observations", r2.within = "Within R$^2$"),
      fe_labels = c(resp_uid = "Expert", vignette_id = "Vignette")
    )
    exhibits <- bind_rows(exhibits, exhibit_row(
      block, paste0("slope_coefficients_", arm_code), ALL_EXPERTS, "table",
      file.path("tables", file_name),
      paste0("The interactions of the attributes with the group (",
             str_to_lower(ARM_LABELS[[arm_code]]), ")"),
      "appendix"
    ))
  }
  exhibits
}
