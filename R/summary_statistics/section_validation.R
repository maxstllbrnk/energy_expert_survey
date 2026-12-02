################################################################################
# section_validation.R — Block N: do the differences in the vignettes show in
#                        what the experts do? (heterogeneity note 9.3, without
#                        the model; meeting of 2026-11-25, to-do 2)
# Inputs : experts, vignettes (docs/data_contract.md); prepare_answers(),
#          agreement_core() and the bootstrap (R/functions/answer_measures.R)
# Outputs: tables/tab_validation_all.tex (the heat pump),
#          tab_validation_technologies_all.tex (the others),
#          tab_validation_bafa_all.tex (once the data have BAFA_COLUMN);
#          figures/fig_validation_all.pdf
# Checks : none beyond those of prepare_answers(). No minimum cell (Max,
#          2026-11-24)
################################################################################
# The experts who answered all six vignettes, against the shares of the
# technologies among their own systems of the past year: the recommendations of
# the energy advisers and chimney sweeps (Q10b) and the installations of the
# HVAC installers in 2025 (Q11b), each question for its groups, as
# hp_share_recommended and hp_share_installed are coded. Every technology with a
# counterpart in the question, not only the heat pump (meeting notes, 2026-11-25).
#
# An expert's share among six answers measures the expert's leaning with noise:
# the house drawn and the answer's chance. Its reliability is the variance of the
# expert effects over that of the experts' shares, both over the same experts,
# Var(a) from the agreement of the expert's own answers (note 8.3). The slope of
# the own share on the vignette share is attenuated by the reliability, and the
# correlation by its root (errors in a regressor; Spearman's correction): the
# corrected values divide by them. A correction assumes that the noise is
# unrelated to what the expert does; the own share has noise of its own, which
# the correction of the correlation leaves, so that it is a lower bound.
# Associations: the shares were answered after the vignettes.
#
# BAFA's funded heat pumps, which the cleaning writes (step 06, Session A): the
# heat pumps per residential building of the expert's district (NUTS 3), which
# fits the split into region and person and does not grow with the size of a
# postcode (Max, 2026-11-29). The reference model r2_bafa uses the log count at
# the postcode instead.
BAFA_COLUMN <- "bafa_district_heat_pumps_per_building"

#' Block N of the summary statistics: the vignettes against behaviour
#'
#' @param experts   one row per expert of the sample, as in experts.rds
#' @param vignettes one row per expert x vignette of the sample, as in vignettes.rds
#' @param dirs      the folders of the summary statistics: tables, figures, maps
#' @return the list of exhibits of this block
section_validation <- function(experts, vignettes, dirs) {
  block <- "N. The vignettes against behaviour"
  exhibits <- tibble()
  if (!has_columns(vignettes, c("resp_uid", "vignette_id", "vig_rec", "vig_arm",
                                unique(DESIGN_LEVELS$attribute))) ||
      !has_columns(experts, c("resp_uid", "expert_group"))) {
    return(exhibits)
  }
  questions <- tribble(
    ~question, ~prefix,      ~label,
    "Q10b",    "adv_share_", "Recommended last year (Q10b)",
    "Q11b",    "mix25_",     "Installed in 2025 (Q11b)"
  )
  question_groups <- list(Q10b = c("Energy advisers", "Chimney sweeps"),
                          Q11b = "HVAC installers")
  # The technologies of the vignettes and their shares in Q10b and Q11b: the gas
  # or oil heating is the sum of the two
  counterparts <- list("Heat pump" = "hp", "Pellet heating" = "pellet",
                       "Hybrid heating" = "hybrid",
                       "Gas or oil heating" = c("gas", "oil"),
                       "District heating" = "dh")

  # 1. The measures of one arm and question --------------------------------------
  # For experts weighted as in agreement_core(): per technology, the slope of the
  # own share on the vignette share (both in percentage points), the
  # reliability, the corrected slope, the correlation and the corrected one
  validation_measures <- function(prepared, own, weights) {
    core <- agreement_core(prepared, weights)
    vignette_share <- 100 * prepared$M / prepared$n_answers
    total <- sum(weights)
    out <- list()
    for (outcome_label in colnames(own)) {
      x <- vignette_share[, outcome_label]
      y <- own[, outcome_label]
      x_centred <- x - sum(weights * x) / total
      y_centred <- y - sum(weights * y) / total
      variance_x <- sum(weights * x_centred^2) / total
      variance_y <- sum(weights * y_centred^2) / total
      covariance <- sum(weights * x_centred * y_centred) / total
      slope <- covariance / variance_x
      correlation <- covariance / sqrt(variance_x * variance_y)
      # Var(a) in shares, the vignette share in percentage points
      reliability <- 10000 * core$var_a[[outcome_label]] / variance_x
      # A reliability of 0 or less: no expert effect the data can detect
      if (is.na(reliability) || reliability <= 0) {
        reliability <- NA_real_
      }
      out[[outcome_label]] <- c(
        own = sum(weights * y) / total, vignette = sum(weights * x) / total,
        slope = slope, reliability = reliability,
        corrected_slope = slope / reliability, correlation = correlation,
        corrected_correlation = correlation / sqrt(reliability)
      )
    }
    unlist(out)
  }

  results <- tibble()
  figure_points <- tibble()
  for (arm_code in names(ARM_LABELS)) {
    prepared <- prepare_answers(experts, vignettes, arm_code, regressions = FALSE)
    if (is.null(prepared)) {
      next
    }
    is_six <- prepared$n_answers == N_VIGNETTES
    expert_rows <- match(prepared$expert_ids, experts$resp_uid)
    for (q in seq_len(nrow(questions))) {
      hp_column <- paste0(questions$prefix[q], "hp_filled")
      if (!(hp_column %in% names(experts))) {
        next
      }
      # The own shares, in percent, of the technologies of the arm
      outcomes_q <- intersect(names(counterparts), prepared$outcomes)
      own <- matrix(NA_real_, length(prepared$expert_ids), length(outcomes_q),
                    dimnames = list(NULL, outcomes_q))
      for (outcome_label in outcomes_q) {
        share_columns <- paste0(questions$prefix[q], counterparts[[outcome_label]],
                                "_filled")
        if (!has_columns(experts, share_columns)) {
          next
        }
        own[, outcome_label] <- rowSums(as.matrix(
          experts[expert_rows, share_columns, drop = FALSE]
        ))
      }
      own <- own[, colSums(!is.na(own)) > 0, drop = FALSE]
      in_question <- is_six &
        prepared$group %in% question_groups[[questions$question[q]]] &
        !is.na(experts[[hp_column]][expert_rows])
      if (sum(in_question) < 3 || ncol(own) == 0) {
        next
      }
      own[!in_question, ] <- 0
      weights <- 1 * in_question
      estimate <- validation_measures(prepared, own, weights)
      # The bootstrap over these experts, as in block L
      draws <- bootstrap_weights(length(weights), rows = which(in_question))
      replicates <- matrix(NA_real_, nrow(draws), length(estimate),
                           dimnames = list(NULL, names(estimate)))
      for (r in seq_len(nrow(draws))) {
        replicates[r, ] <- validation_measures(prepared, own, draws[r, ])
      }
      standard_error <- replicate_standard_errors(replicates)
      for (outcome_label in colnames(own)) {
        prefix <- paste0(outcome_label, ".")
        results <- bind_rows(results, tibble(
          arm = arm_code, question = questions$label[q], outcome = outcome_label,
          n = sum(in_question), own = estimate[[paste0(prefix, "own")]],
          vignette = estimate[[paste0(prefix, "vignette")]],
          slope = estimate[[paste0(prefix, "slope")]],
          slope_se = standard_error[[paste0(prefix, "slope")]],
          reliability = estimate[[paste0(prefix, "reliability")]],
          corrected_slope = estimate[[paste0(prefix, "corrected_slope")]],
          corrected_slope_se = standard_error[[paste0(prefix, "corrected_slope")]],
          correlation = estimate[[paste0(prefix, "correlation")]],
          corrected_correlation = estimate[[paste0(prefix, "corrected_correlation")]],
          corrected_correlation_se =
            standard_error[[paste0(prefix, "corrected_correlation")]]
        ))
      }
      # The figure: the mean own share of heat pumps by the heat pumps among the
      # expert's six answers
      if ("Heat pump" %in% colnames(own)) {
        by_count <- tibble(count = prepared$M[in_question, "Heat pump"],
                           own = own[in_question, "Heat pump"]) %>%
          group_by(count) %>%
          summarise(n = n(), mean = mean(own), sd = sd(own)) %>%
          ungroup()
        figure_points <- bind_rows(figure_points, by_count %>%
                                     mutate(arm = ARM_LABELS[[arm_code]],
                                            question = questions$label[q]))
      }
    }
  }
  if (nrow(results) == 0) {
    return(exhibits)
  }

  # 2. The table (main) ----------------------------------------------------------
  # No interval without an estimate, nor without a standard error
  interval_text <- function(estimate, se, digits) {
    if_else(is.na(se) | is.na(estimate), "",
            paste0("[", fmt_num(estimate - INTERVAL_Z * se, digits), ", ",
                   fmt_num(estimate + INTERVAL_Z * se, digits), "]"))
  }
  # The heat pump in the main part; the other technologies in the appendix
  parts <- list(
    validation = list(outcomes = "Heat pump", placement = "main",
                      caption = paste("Do the vignettes predict the heat pumps the",
                                      "experts recommend and install?")),
    validation_technologies = list(
      outcomes = setdiff(names(counterparts), "Heat pump"), placement = "appendix",
      caption = "Do the vignettes predict the other technologies?"
    )
  )
  for (part_id in names(parts)) {
    part <- parts[[part_id]]
    cells <- tibble()
    panel_sizes <- integer(0)
    for (arm_code in intersect(names(ARM_LABELS), results$arm)) {
      for (question_label in questions$label) {
        in_panel <- results %>%
          filter(arm == arm_code, question == question_label,
                 outcome %in% part$outcomes)
        if (nrow(in_panel) == 0) {
          next
        }
        for (k in seq_len(nrow(in_panel))) {
          cells <- bind_rows(cells, tibble(
            label = c(latex_text(in_panel$outcome[k]), ""),
            n = c(fmt_int(in_panel$n[k]), ""),
            own = c(fmt_num(in_panel$own[k], 1), ""),
            vignette = c(fmt_num(in_panel$vignette[k], 1), ""),
            slope = c(fmt_num(in_panel$slope[k], 2),
                      interval_text(in_panel$slope[k], in_panel$slope_se[k], 2)),
            reliability = c(fmt_num(in_panel$reliability[k], 2), ""),
            corrected_slope = c(fmt_num(in_panel$corrected_slope[k], 2),
                                interval_text(in_panel$corrected_slope[k],
                                              in_panel$corrected_slope_se[k], 2)),
            correlation = c(fmt_num(in_panel$correlation[k], 2), ""),
            corrected_correlation = c(
              fmt_num(in_panel$corrected_correlation[k], 2),
              interval_text(in_panel$corrected_correlation[k],
                            in_panel$corrected_correlation_se[k], 2)
            )
          ))
        }
        panel_sizes[latex_text(paste0(ARM_LABELS[[arm_code]], ": ",
                                      question_label))] <- 2 * nrow(in_panel)
      }
    }
    if (nrow(cells) == 0) {
      next
    }
    file_name <- paste0("tab_", part_id, "_", group_slug(ALL_EXPERTS), ".tex")
    table_custom(
      cells, file.path(dirs$tables, file_name),
      notes = latex_text(paste(
        "Experts who answered all six vignettes and gave the shares of their own",
        "systems of the past year: the energy advisers and chimney sweeps of their",
        "recommendations (Q10b), the HVAC installers of their installations in",
        "2025 (Q11b); the gas or oil heating sums the two. Own and vignettes: the",
        "mean share of the technology, in percent, among the own systems and",
        "among the six answers. Slope: of the own share on the vignette share,",
        "both in percentage points. Reliability: of the vignette share as a",
        "measure of the expert's leaning, the variance of the expert effects (from",
        "the agreement of the expert's own answers) over that of the vignette",
        "shares. Corrected: the slope over the reliability, the correlation over",
        "its root; the correction of the correlation leaves the noise of the own",
        "share, so it is a lower bound. -- : no reliability, as the estimated",
        "variance of the expert effects is not positive. Below the estimates the",
        "95% interval of a bootstrap over these experts,", AGREEMENT_REPLICATES,
        "replicates. Associations: the shares were asked after the vignettes."
      )),
      col_names = c("", "N", "Own", "Vignettes", "Slope",
                    "\\makecell{Relia-\\\\bility}", "\\makecell{Corrected\\\\slope}",
                    "\\makecell{Corre-\\\\lation}",
                    "\\makecell{Corrected\\\\correlation}"),
      panels = panel_sizes
    )
    exhibits <- bind_rows(exhibits, exhibit_row(
      block, part_id, ALL_EXPERTS, "table", file.path("tables", file_name),
      part$caption, part$placement
    ))
  }

  # 3. The figure (main) ---------------------------------------------------------
  if (nrow(figure_points) > 0) {
    figure_points <- figure_points %>%
      mutate(arm = factor(arm, levels = ARM_LABELS),
             question = factor(question, levels = names(OWN_SHARE_COLOURS)),
             low = mean - INTERVAL_Z * sd / sqrt(n),
             high = mean + INTERVAL_Z * sd / sqrt(n))
    beside <- position_dodge(width = 0.4)
    plot <- ggplot(figure_points, aes(x = count, y = mean, colour = question)) +
      geom_linerange(aes(ymin = low, ymax = high), position = beside,
                     linewidth = 0.4, na.rm = TRUE) +
      geom_line(position = beside, linewidth = 0.4) +
      geom_point(position = beside, size = 1.3) +
      facet_wrap(~arm) +
      scale_colour_manual(values = OWN_SHARE_COLOURS) +
      scale_x_continuous(breaks = 0:N_VIGNETTES) +
      labs(x = "Heat pumps among the expert's six answers",
           y = "Own heat pump share (%)") +
      SMALL_PANEL_TITLES
    file_name <- paste0("fig_validation_", group_slug(ALL_EXPERTS), ".pdf")
    save_figure(plot, file.path(dirs$figures, file_name))
    exhibits <- bind_rows(exhibits, exhibit_row(
      block, "validation", ALL_EXPERTS, "figure", file.path("figures", file_name),
      parts$validation$caption, "main",
      note = paste(
        "Experts who answered all six vignettes: the mean share of heat pumps",
        "among their own recommendations of the last year (Q10b, energy advisers",
        "and chimney sweeps) or installations in 2025 (Q11b, HVAC installers), by",
        "how many of the six vignettes they answered with a heat pump; lines: 95%",
        "intervals of the mean, none for a single expert. Associations: the",
        "shares were asked after the vignettes."
      )
    ))
  }

  # 4. BAFA's funded heat pumps -----------------------------------------------------
  # The expert's share of heat pumps among the six answers against BAFA's heat
  # pumps per residential building of the expert's district: the correlation,
  # and corrected for the reliability of the vignette share; and the same over
  # the districts, the districts' shares of heat pump answers against their rate,
  # weighted by the experts of a district, uncorrected (note 9.3).
  if (BAFA_COLUMN %in% names(experts)) {
    bafa_cells <- tibble()
    for (arm_code in names(ARM_LABELS)) {
      prepared <- prepare_answers(experts, vignettes, arm_code, regressions = FALSE)
      if (is.null(prepared)) {
        next
      }
      expert_rows <- match(prepared$expert_ids, experts$resp_uid)
      bafa <- experts[[BAFA_COLUMN]][expert_rows]
      in_sample <- prepared$n_answers == N_VIGNETTES & !is.na(bafa)
      if (sum(in_sample) < 3) {
        next
      }
      own <- matrix(bafa, ncol = 1, dimnames = list(NULL, "Heat pump"))
      own[!in_sample, ] <- 0
      estimate <- validation_measures(prepared, own, 1 * in_sample)
      district <- prepared$region$district
      by_district <- tibble(
        district = district[in_sample],
        share = prepared$M[in_sample, "Heat pump"] / N_VIGNETTES,
        bafa = bafa[in_sample]
      ) %>%
        filter(district > 0) %>%
        group_by(district) %>%
        summarise(n = n(), share = mean(share), bafa = mean(bafa)) %>%
        ungroup()
      # cov.wt(): the covariance matrix with weights, cor = TRUE its correlations
      district_correlation <- NA_real_
      if (nrow(by_district) > 2) {
        district_correlation <- cov.wt(as.matrix(by_district[, c("share", "bafa")]),
                                       wt = by_district$n, cor = TRUE)$cor[1, 2]
      }
      bafa_cells <- bind_rows(bafa_cells, tibble(
        label = latex_text(ARM_LABELS[[arm_code]]),
        n = fmt_int(sum(in_sample)),
        correlation = fmt_num(estimate[["Heat pump.correlation"]], 2),
        reliability = fmt_num(estimate[["Heat pump.reliability"]], 2),
        corrected = fmt_num(estimate[["Heat pump.corrected_correlation"]], 2),
        districts = fmt_int(nrow(by_district)),
        district_correlation = fmt_num(district_correlation, 2)
      ))
    }
    if (nrow(bafa_cells) > 0) {
      file_name <- paste0("tab_validation_bafa_", group_slug(ALL_EXPERTS), ".tex")
      table_custom(
        bafa_cells, file.path(dirs$tables, file_name),
        notes = latex_text(paste(
          "Experts who answered all six vignettes, with a district (NUTS 3) of the",
          "firm's postcode. BAFA: the heat pumps BAFA funded in the district",
          "(BEG EM, applications of 2021 to 2023) per residential building of the",
          "census of 2022. Correlation: of the expert's share of heat pumps among",
          "the six answers with the district's rate; corrected: over the root of",
          "the reliability of the vignette share (see the table of the vignettes",
          "against behaviour). Districts: those of these experts; their",
          "correlation: of the district's share of heat pump answers with its",
          "rate, weighted by the experts, not corrected for the noise of a",
          "district's share. Associations: the funded heat pumps are partly the",
          "experts' own doing."
        )),
        col_names = c("Arm", "Experts", "Correlation", "Reliability", "Corrected",
                      "Districts", "\\makecell{Correlation\\\\of districts}")
      )
      exhibits <- bind_rows(exhibits, exhibit_row(
        block, "validation_bafa", ALL_EXPERTS, "table",
        file.path("tables", file_name),
        "Do the vignettes predict the heat pumps funded in the expert's district?",
        "main"
      ))
    }
  }
  exhibits
}
