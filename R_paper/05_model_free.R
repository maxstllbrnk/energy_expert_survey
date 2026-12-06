################################################################################
# 05_model_free.R — the analysis of the answers without the mixed logit: the
#                   agreement of pairs of answers and the variance components of
#                   a two-way linear probability model (question 2), the parts
#                   that the attributes (question 1) and the characteristics
#                   (question 3) explain, the answers per expert, and the 128
#                   houses ranked by their heat pump share
# Inputs : CLEAN_DATA_DIR/sample.rds, answers.rds, reference_values.rds
# Outputs: EXHIBITS_DIR/tables/tab_agreement.tex, tab_answer_variance.tex,
#          tab_region_part.tex, tab_house_part.tex, tab_house_ranking.tex,
#          tab_explained_parts_answers.tex; figures/fig_answer_counts.pdf,
#          fig_answer_counts_options.pdf, fig_house_ranking.pdf; numbers.tex;
#          the list of exhibits; RESULTS_DIR/model_free.rds (the estimates and
#          their bootstrap standard errors, aggregates only, which
#          09_explained.R reads)
# Checks : those of prepare_answers() (functions/model_free.R). No minimum cell
#          (Max, 2026-11-24 and 2026-12-04, project profile)
################################################################################
# The analysis without a model is the backup of questions 2 and 3, in the
# appendix (Max, 2026-12-03, decision 8.12); the answers per expert for the heat
# pump are a candidate for the main text. The estimators and the bootstrap are in
# functions/model_free.R. Ported from section_agreement.R of the summary
# statistics (block L), on the paper's one sample, with the two corrections of the
# review of the measures (ToDos/paper_measures_review.md, section 5): the
# baseline of the house variance over pairs of houses with equal weights, and no
# rule that hides a share.

source(file.path("R_paper", "setup.R"))
SCRIPT_NAME <- "05_model_free.R"

# 1. Data ----------------------------------------------------------------------
sample <- readRDS(file.path(CLEAN_DATA_DIR, "sample.rds"))
answers <- readRDS(file.path(CLEAN_DATA_DIR, "answers.rds"))
reference_values <- readRDS(file.path(CLEAN_DATA_DIR, "reference_values.rds"))
check_unique(sample, "resp_uid")
check_unique(answers, c("resp_uid", "vig_num"))
stopifnot(all(answers$resp_uid %in% sample$resp_uid))
sample_sentence <- paper_sample_note(sample)
sample_note <- paste(
  sample_sentence,
  "Their answered vignettes, per arm; the arm follows from Q6a, so the arms",
  "differ in the experts as well as in the options. The options of the models:",
  "the gas and the oil heating as one."
)

# 2. The measures and their bootstrap, per arm ---------------------------------
results <- list()
for (arm_code in ARMS) {
  prepared <- prepare_answers(sample, answers, arm_code, reference_values)
  if (is.null(prepared)) {
    stop("Fewer than two experts answered in arm ", arm_code)
  }
  results[[arm_code]] <- bootstrap_measures(prepared)
  message("Arm ", arm_code, ": ", length(prepared$expert_ids), " experts, ",
          AGREEMENT_REPLICATES, " bootstrap replicates")
}
# The options of either arm, in the order of the models' output
all_options <- names(OUTCOME_LABELS)[names(OUTCOME_LABELS) %in%
                                       unlist(ARM_OPTIONS)]
all_outcomes <- unname(OUTCOME_LABELS[all_options])

# What 09_explained.R needs: aggregates only, no row of an expert; with the
# state of the code that computed them (record_code_state(), functions/exhibits.R)
saved <- list(sample_hash = reference_values$sample_hash,
              replicates = AGREEMENT_REPLICATES, code_state = record_code_state(),
              arms = list())
for (arm_code in ARMS) {
  prepared <- results[[arm_code]]$prepared
  estimate <- results[[arm_code]]$estimate
  replicates <- results[[arm_code]]$replicates
  # The shares of the expert effects that all characteristics and the profession
  # alone explain, with Fieller's interval (section 6), which 09_explained.R sets
  # next to the models' shares: the replicates stay here. Infinite bounds: the
  # interval is unbounded.
  share_intervals <- tibble()
  for (option in prepared$options) {
    outcome_label <- OUTCOME_LABELS[[option]]
    for (set_name in c("all", "profession")) {
      numerator <- paste0("expert_explained.", outcome_label, ".", set_name)
      denominator <- paste0("expert_explained.", outcome_label, ".variance")
      bounds <- fieller_interval(estimate[[numerator]], estimate[[denominator]],
                                 replicates[, numerator], replicates[, denominator])
      share_intervals <- bind_rows(share_intervals, tibble(
        option = option, set = set_name,
        estimate = estimate[[paste0("expert_part.", outcome_label, ".", set_name)]],
        ci_low = bounds[1], ci_high = bounds[2]
      ))
    }
  }
  saved$arms[[arm_code]] <- list(
    estimate = estimate, se = results[[arm_code]]$se,
    options = prepared$options, outcomes = prepared$outcomes,
    n_experts = length(prepared$expert_ids), n_answers = sum(prepared$n_answers),
    n_expert_part = sum(prepared$n_answers >= 2),
    n_blank = prepared$expert$n_blank, n_alone = prepared$expert$n_alone,
    share_intervals = share_intervals
  )
}
saveRDS(saved, file.path(RESULTS_DIR, "model_free.rds"))

interval_note <- paste(
  "Next to or below each estimate its 95% interval: plus or minus 1.96 standard",
  "errors of a bootstrap over experts with the vignettes held fixed,",
  AGREEMENT_REPLICATES, "replicates; for a standard deviation, the root of the",
  "interval of the variance."
)
wide_note <- paste(
  "Except for the variance of the expert effects these intervals err on the",
  "wide side, as each replicate adds the noise of an average of squares a",
  "second time."
)
# The shares of the variance of the house or the expert effects, which can be
# near 0, have Fieller's interval (fieller_interval() in functions/model_free.R;
# Claude's recommendation after the r-reviewer, agreed by Max, 2026-12-04). Both
# parts compute their noise correction anew in each replicate (house_noise(),
# expert_noise(); Claude's proposal after Max's request of 2026-12-05, agreed by
# Max the same day).
# In tests/test_coverage.R (400 simulated data sets per share at the size of the
# smaller arm, 2026-12-05; run again on 2026-12-06 with the heating at home in
# the three groups of the models), Fieller's interval covered the true share
# that the attributes explain in 99.5% and 99.2% (two sizes of the house
# effects), that all characteristics explain in 98.0% to 99.8%, and that the
# profession alone explains in 94.5% to 99.8%, about 95% where it explains part
# of the effects.
# So the notes give these numbers, and say that the house part's intervals and
# those of all characteristics err on the wide side (for the expert part: Max,
# 2026-12-05, "Yes please say so").
share_interval_note <- paste(
  "A share of the variance of the house or the expert effects has Fieller's",
  "interval instead: the shares that a test at 5% does not reject, from the",
  "bootstrap variances of the share's numerator and denominator and their",
  "covariance; unbounded where the variance it divides by cannot be told from 0."
)
parts_interval_note <- c(
  house = paste(
    "Each replicate takes the noise of the coefficients out anew. These",
    "intervals, Fieller's included, err on the wide side, as each replicate",
    "adds the noise of an average of squares a second time: in simulated data",
    "at the size of the smaller arm, Fieller's interval of the share that all",
    "attributes explain contained the true share in 99% of the data sets."
  ),
  expert = paste(
    "Each replicate takes the noise of the coefficients out anew. In simulated",
    "data at the size of the smaller arm, Fieller's interval of the share that",
    "all characteristics explain contained the true share in 98% to 100% of the",
    "data sets, so it errs on the wide side; that of the profession alone in",
    "94% to 100%."
  )
)

#' The two cells of one measure in one arm: the estimate and its interval, or two
#' empty cells where the arm does not have the measure (district heating without
#' the option). kind: "pct" a probability or a share, in percent; "share" a share
#' of the variance of the house or the expert effects, in percent, with Fieller's
#' interval from the measures named numerator and denominator; "sd" the root of a
#' variance, in percentage points; "num" a number with three decimals.
measure_cells <- function(arm_code, name, kind, numerator = NA, denominator = NA) {
  if (!(name %in% names(results[[arm_code]]$estimate))) {
    return(c("", ""))
  }
  estimate <- results[[arm_code]]$estimate[[name]]
  se <- results[[arm_code]]$se[[name]]
  if (is.na(estimate)) {
    return(c("--", ""))
  }
  low <- estimate - INTERVAL_Z * se
  high <- estimate + INTERVAL_Z * se
  if (kind == "sd") {
    # A negative estimate of a variance: no spread that the data can detect
    text <- if (estimate >= 0) fmt_num(100 * sqrt(estimate), 1) else "--"
    interval <- paste0("[", fmt_num(100 * sqrt(max(low, 0)), 1), ", ",
                       fmt_num(100 * sqrt(max(high, 0)), 1), "]")
  } else if (kind == "share") {
    text <- fmt_pct(estimate)
    replicates <- results[[arm_code]]$replicates
    bounds <- fieller_interval(results[[arm_code]]$estimate[[numerator]],
                               results[[arm_code]]$estimate[[denominator]],
                               replicates[, numerator], replicates[, denominator])
    interval <- paste0("[", fmt_num(100 * bounds[1], 1), ", ",
                       fmt_num(100 * bounds[2], 1), "]")
    if (anyNA(bounds)) {
      interval <- ""
    } else if (is.infinite(bounds[1])) {
      interval <- "unbounded"
    }
  } else if (kind == "pct") {
    text <- fmt_pct(estimate)
    interval <- paste0("[", fmt_num(100 * low, 1), ", ", fmt_num(100 * high, 1), "]")
  } else {
    text <- fmt_num(estimate, 3)
    interval <- paste0("[", fmt_num(low, 3), ", ", fmt_num(high, 3), "]")
  }
  if (is.na(se)) {
    interval <- ""
  }
  c(text, interval)
}

#' A table of measures: one row per key, with a cell per column and arm, the
#' intervals on the line below or in a column next to each estimate. entries:
#' row (the key, in the order of the table), label, column, name, kind, and for a
#' share the names of its numerator and denominator (NA otherwise).
measure_table <- function(entries, arms, interval_column = FALSE) {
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
                                  entry$numerator, entry$denominator)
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

exhibits <- tibble()
numbers <- character(0)

# 3. Agreement of two answers and the spread of the effects --------------------
# The rows in the order of the panels: the agreement, the house effects of each
# option, the expert effects of each option, the seven answers as registered
entries <- bind_rows(
  tribble(
    ~label,                                     ~name,                       ~kind,
    "Two experts, the same house",              "agreement.house",           "pct",
    "The same expert, two different houses",    "agreement.expert",          "pct",
    "Baseline: two experts, two houses",        "agreement.baseline",        "pct",
    "Baseline of the same expert",              "agreement.baseline_expert", "pct"
  ),
  tibble(label = all_outcomes, name = paste0("var_h.", all_outcomes), kind = "sd"),
  tibble(label = all_outcomes, name = paste0("var_a.", all_outcomes), kind = "sd"),
  tribble(
    ~label,                                     ~name,                     ~kind,
    "Two experts, the same house",              "registered.house",        "pct",
    "The same expert, two different houses",    "registered.expert",       "pct",
    "Baseline: two experts, two houses",        "registered.baseline",     "pct",
    "The house's share of the variance (Fleiss' kappa)", "registered.kappa_house", "num",
    "The expert's share of the variance",       "registered.kappa_expert", "num"
  )
) %>%
  mutate(row = row_number(), column = "estimate", numerator = NA_character_,
         denominator = NA_character_)
cells <- measure_table(entries, ARMS, interval_column = TRUE)
sample_rows <- tibble(label = c("Experts", "Answered vignettes",
                                "Vignettes with two answers or more"))
for (arm_code in ARMS) {
  prepared <- results[[arm_code]]$prepared
  # tabulate(): how often each vignette occurs among the answers
  n_per_vignette <- tabulate(prepared$answer_vignette, length(prepared$vignette_ids))
  sample_rows[[paste(arm_code, "estimate")]] <- c(
    fmt_int(length(prepared$expert_ids)), fmt_int(sum(prepared$n_answers)),
    fmt_int(sum(n_per_vignette >= 2))
  )
  sample_rows[[paste(arm_code, "estimate", "interval")]] <- ""
}
arm_header <- rep(2, length(ARMS))
names(arm_header) <- multiline_header(ARM_LABELS[ARMS], width = 30)
id <- "tab_agreement"
table_custom(
  bind_rows(cells, sample_rows), file.path(EXHIBITS_DIR, exhibit_path(id, "table")),
  notes = latex_text(paste(
    sample_note, "Agreement: the probability that two answers name the same",
    "option, from pairs of answers of different experts only. Two experts, the",
    "same house: the share of agreeing pairs at each vignette, averaged over the",
    "vignettes. The same expert: the share of agreeing pairs among each expert's",
    "answers, averaged over the experts with two answers or more; no expert saw a",
    "house twice. Baseline: two experts at two houses, every pair of houses with",
    "equal weight, the same house included; the agreement at one house less the",
    "baseline is the variance of the house effects. The baseline of the same",
    "expert: two experts at two different houses, as each expert's vignettes are",
    "drawn without replacement, each expert counted once, as in the row of the",
    "same expert; the agreement of the same expert less it is the variance of the",
    "expert effects. These are the variance components of a two-way linear",
    "probability model, estimated by the method of moments. The house effect of a",
    "vignette: its probability of the option over the experts, less the share of",
    "the option; the expert effect: the expert's probability over the houses of",
    "the design, less the share. Their standard deviations in percentage points;",
    "-- : the estimated variance is negative, so no spread the data can detect.",
    "As registered: with the seven answers, the gas and the oil heating apart.",
    interval_note, wide_note
  )),
  col_names = c("", rep(c("Estimate", "95\\% interval"), length(ARMS))),
  header = c(" " = 1, arm_header),
  panels = c("Agreement of two answers" = 4,
             "Standard deviation of the house effects (percentage points)" =
               length(all_outcomes),
             "Standard deviation of the expert effects (percentage points)" =
               length(all_outcomes),
             "Gas and oil heating apart, as registered" = 5,
             "Sample" = 3)
)
exhibits <- bind_rows(exhibits, exhibit_row(
  "heterogeneity", id, "table",
  "How often do two answers agree, and how much do the house and the expert move them?",
  "appendix"
))

# 4. The split of the variance of the answers ----------------------------------
entries <- tibble()
for (outcome_label in c(all_outcomes, "All options")) {
  if (outcome_label == "All options") {
    names_k <- paste0("agreement.", c("variance", "kappa_house", "kappa_expert",
                                      "kappa_rest"))
  } else {
    names_k <- paste0(c("var_y.", "share_h.", "share_a.", "share_e."), outcome_label)
  }
  entries <- bind_rows(entries, tibble(
    row = outcome_label, label = outcome_label,
    column = c("variance", "house", "expert", "rest"),
    name = names_k, kind = c("num", "pct", "pct", "pct"),
    numerator = NA_character_, denominator = NA_character_
  ))
}
cells <- measure_table(entries, ARMS)
split_header <- rep(4, length(ARMS))
names(split_header) <- multiline_header(ARM_LABELS[ARMS], width = 40)
id <- "tab_answer_variance"
table_custom(
  cells, file.path(EXHIBITS_DIR, exhibit_path(id, "table")),
  notes = latex_text(paste(
    sample_note, "Variance: of the answers for each option over the houses of",
    "the design, each house with equal weight, p(1 - p), and its sum over the",
    "options. House, expert and rest: their shares of it, the variance components",
    "of a two-way linear probability model with expert and house effects,",
    "estimated by the method of moments from the agreement of pairs of answers",
    "(see the table of the agreement). The rest holds the noise of a single",
    "answer together with every stable reaction of an expert to a particular",
    "house, which this design cannot tell apart, as no expert saw a house twice.",
    "All options: pooled over the options; the house's share is Fleiss' kappa.",
    "Shares of variance on the scale of probabilities differ with how common an",
    "option is, so they cannot be compared across options or arms, nor with the",
    "shares of the mixed logit.", interval_note, wide_note
  )),
  col_names = c("", rep(c("Variance", "House", "Expert", "Rest"), length(ARMS))),
  header = c(" " = 1, split_header)
)
exhibits <- bind_rows(exhibits, exhibit_row(
  "heterogeneity", id, "table", "The split of the variance of the answers",
  "appendix"
))

# 5. Region and person ---------------------------------------------------------
# Each share: the variance of the region's part over the variance of the expert
# effects of the same experts, with Fieller's interval
entries <- tibble()
for (outcome_label in c(all_outcomes, "All options")) {
  names_k <- paste0(c("share_b_district.", "share_b_state."), outcome_label)
  numerators_k <- paste0(c("var_b_district.", "var_b_state."), outcome_label)
  denominators_k <- paste0(c("var_a_district.", "var_a_state."), outcome_label)
  if (outcome_label == "All options") {
    names_k <- c("pooled_b_district", "pooled_b_state")
    numerators_k <- c("pooled_var_b_district", "pooled_var_b_state")
    denominators_k <- c("pooled_var_a_district", "pooled_var_a_state")
  }
  entries <- bind_rows(entries, tibble(
    row = outcome_label, label = outcome_label,
    column = c("district", "state"), name = names_k, kind = "share",
    numerator = numerators_k, denominator = denominators_k
  ))
}
cells <- measure_table(entries, ARMS)
sample_rows <- tibble(label = c("Experts in a region with two experts or more",
                                "Regions with an expert",
                                "Regions with two experts or more",
                                "Experts per region, mean"))
for (arm_code in ARMS) {
  for (level in c("district", "state")) {
    region <- results[[arm_code]]$prepared$region[[level]]
    experts_per_region <- tabulate(region)
    experts_per_region <- experts_per_region[experts_per_region > 0]
    sample_rows[[paste(arm_code, level)]] <- c(
      fmt_int(sum(experts_per_region[experts_per_region >= 2])),
      fmt_int(length(experts_per_region)),
      fmt_int(sum(experts_per_region >= 2)),
      fmt_num(mean(experts_per_region), 1)
    )
  }
}
region_header <- rep(2, length(ARMS))
names(region_header) <- multiline_header(ARM_LABELS[ARMS], width = 30)
id <- "tab_region_part"
table_custom(
  bind_rows(cells, sample_rows), file.path(EXHIBITS_DIR, exhibit_path(id, "table")),
  notes = latex_text(paste(
    sample_note, "The region's part of the expert effect: the variance of the",
    "region's mean expert effect over the experts, in percent of the variance of",
    "the expert effects of the same experts. Two different experts of one region",
    "at two different houses share only the region. Each answer as its deviation",
    "from the arm's share: the mean product of such pairs in each region,",
    "averaged over the regions with each expert counted once, less that of any",
    "two experts at two different houses. Experts in a region with two experts or",
    "more only, as a region of one has no pair. District: the NUTS 3 region of",
    "the firm's postcode; state: the federal state, as a check. The district is",
    "where the firm sits, not where its customers live; with few experts per",
    "district the estimate is noisy, above all in the arm without the option,",
    "which has fewer experts; what experts of a region share, such as a training",
    "centre or the mix of professions, counts as place.", interval_note,
    wide_note, share_interval_note
  )),
  col_names = c("", rep(c("District", "State"), length(ARMS))),
  header = c(" " = 1, region_header),
  panels = c("Region's part of the expert effect" = 2 * (length(all_outcomes) + 1),
             "Sample" = 4)
)
exhibits <- bind_rows(exhibits, exhibit_row(
  "heterogeneity", id, "table", "Does it matter where the expert works?", "appendix"
))

# 6. What about the house, and what about the expert, explains the answers -----
# One table each, one column per option; per arm two panels, one below the
# other: the standard deviations, of the effects and of the part explained, and
# the shares of the variance. The shares divide by the variance of the effects,
# which can be near 0, so they have Fieller's interval; the standard deviations
# show the scale (Claude's recommendation after the r-reviewer, agreed by Max,
# 2026-12-04).
parts <- list(
  house = list(id = "tab_house_part", part = "house",
               caption = "How much of the differences between the houses do the attributes explain?",
               total = c(all = "Main effects of all attributes"),
               rest = "Interactions and curvature",
               spread = c(variance = "House effects",
                          all = "Explained by the main effects")),
  expert = list(id = "tab_explained_parts_answers", part = "characteristics",
                caption = "How much of the differences between the experts do their characteristics explain, without a model?",
                total = c(all = "All characteristics", profession = "The profession alone"),
                rest = "Not explained by the characteristics",
                spread = c(variance = "Expert effects",
                           all = "Explained by all characteristics",
                           profession = "Explained by the profession alone"))
)
column_keys <- all_options
for (part_name in names(parts)) {
  part <- parts[[part_name]]
  table_rows <- tibble()
  panel_sizes <- integer(0)
  for (arm_code in ARMS) {
    object <- results[[arm_code]]$prepared[[part_name]]
    if (is.null(object)) {
      stop("No ", part_name, " part in arm ", arm_code, ": too few vignettes or ",
           "experts for its regression")
    }
    # The shares, and the same in units of a variance: their numerators, and
    # the variance of the effects they divide by ("variance")
    prefix <- paste0(part_name, "_part.")
    explained_prefix <- paste0(part_name, "_explained.")
    row_names <- c(names(part$total), object$labels, "rest")
    row_labels <- c(unname(part$total), object$labels, part$rest)
    spread_entries <- tibble()
    share_entries <- tibble()
    for (k in seq_along(column_keys)) {
      outcome_label <- OUTCOME_LABELS[[column_keys[k]]]
      spread_entries <- bind_rows(spread_entries, tibble(
        row = unname(part$spread), label = unname(part$spread),
        column = column_keys[k],
        name = paste0(explained_prefix, outcome_label, ".", names(part$spread)),
        kind = "sd", numerator = NA_character_, denominator = NA_character_
      ))
      share_entries <- bind_rows(share_entries, tibble(
        row = row_labels, label = row_labels, column = column_keys[k],
        name = paste0(prefix, outcome_label, ".", row_names), kind = "share",
        numerator = paste0(explained_prefix, outcome_label, ".", row_names),
        denominator = paste0(explained_prefix, outcome_label, ".variance")
      ))
    }
    for (panel in c("spread", "shares")) {
      entries <- if (panel == "spread") spread_entries else share_entries
      cells <- measure_table(entries, arm_code)
      names(cells) <- c("label", column_keys)
      table_rows <- bind_rows(table_rows, cells)
      panel_name <- paste0(ARM_LABELS[[arm_code]], ": ",
                           if_else(panel == "spread",
                                   "standard deviation (percentage points)",
                                   "share of the variance (%)"))
      panel_sizes[latex_text(panel_name)] <- nrow(cells)
    }
  }
  if (part_name == "house") {
    part_note <- paste(
      "The vignettes' shares of each option regressed on the attributes' main",
      "effects, with equal weights. Main effects of all attributes: the variance",
      "of the fitted values over the vignettes, less its noise (the trace of the",
      "dummies' covariance times the coefficients' variance clustered by expert),",
      "as a share of the variance of the house effects. Each attribute: its",
      "Shapley value, the covariance of its part with the fitted values, less its",
      "noise; the attributes are correlated by the design, as no house built in",
      "2000 has oil heating or was never renovated, so the Shapley values add up",
      "to the total and can be negative. The rest: interactions of the attributes",
      "and the curvature of probabilities near 0 and 1. Standard deviations: of",
      "the house effects, and of the part the main effects explain, the root of",
      "the explained variance less its noise. Where the house effects of an",
      "option vary little, the shares of their small variance are imprecise, and",
      "their intervals wide or unbounded."
    )
  } else {
    blank_counts <- character(0)
    for (arm_code in ARMS) {
      n_blank <- results[[arm_code]]$prepared$expert$n_blank
      n_blank <- n_blank[n_blank > 0]
      if (length(n_blank) > 0) {
        blank_counts <- c(blank_counts, paste0(
          ARM_LABELS[[arm_code]], ": ",
          paste0(CHARACTERISTIC_LABELS[names(n_blank)], " ", fmt_int(n_blank),
                 collapse = "; ")
        ))
      }
    }
    blank_text <- "No characteristic had a blank that was filled."
    if (length(blank_counts) > 0) {
      blank_text <- paste0("Blanks set to the arm's mean or share, as in the ",
                           "models: ", paste(blank_counts, collapse = ". "), ".")
    }
    # The experts alone in a level of a characteristic, whose variance in the
    # noise correction is the mean of the others' (prepare_answers())
    alone_counts <- character(0)
    for (arm_code in ARMS) {
      alone_counts <- c(alone_counts, paste0(
        ARM_LABELS[[arm_code]], " ",
        fmt_int(results[[arm_code]]$prepared$expert$n_alone)
      ))
    }
    part_note <- paste(
      "The share of each option among an expert's answers regressed on the",
      "characteristics of the main model as the models code them, one row per",
      "expert with two answers or more. As the houses are drawn at random, the",
      "fitted values describe how the expert effect varies with the",
      "characteristics. All characteristics: the variance of the fitted values",
      "over the experts, less its noise, as a share of the variance of the expert",
      "effects of the same experts; the profession alone: the same from the",
      "profession only. This is the adjusted share explained divided by the",
      "reliability of an expert's share of their answers. The noise: the trace",
      "of the characteristics' covariance times the coefficients' leave-one-out",
      "variance (Kline, Saggio and Sølvsten 2020), each expert's variance from",
      "the expert's residual of the fit without them; an expert alone in a level",
      "of a characteristic, who has no such fit, takes the mean of the others'",
      paste0("(", paste(alone_counts, collapse = ", "), ")."),
      "Each characteristic: its Shapley value; the characteristics are",
      "correlated, so the values add up to the total and can be negative. Each",
      "energy carrier's stated price and expected change are characteristics of",
      "their own here, where the models give an option's own price one",
      "coefficient. Standard deviations: of the expert effects, and of the part",
      "the characteristics explain, the root of the explained variance less its",
      "noise. Associations, not causes: every question but the profession, Q0a,",
      "Q3, Q6 and the degree days (of the district) was asked after the",
      "vignettes. Shares on the scale of probabilities are not the shares of the",
      "mixed logit.", blank_text
    )
  }
  table_custom(
    table_rows, file.path(EXHIBITS_DIR, exhibit_path(part$id, "table")),
    notes = latex_text(paste(
      sample_note, part_note, "-- : the variance less its noise is negative.",
      "An empty column: no option in the arm.", short_columns_note(column_keys),
      interval_note, share_interval_note, parts_interval_note[[part_name]]
    )),
    col_names = c("", label_of(column_keys, OUTCOME_LABELS_SHORT, "option")),
    panels = panel_sizes
  )
  exhibits <- bind_rows(exhibits, exhibit_row(
    part$part, part$id, "table", part$caption, "appendix"
  ))
}

# 7. Recommendations per expert, against no differences between experts --------
# Over the experts who answered all six vignettes: how many name the option 0 to
# 6 times, observed and without differences between experts
# (count_distributions() in functions/model_free.R)
count_bars <- tibble()
for (arm_code in ARMS) {
  distributions <- count_distributions(results[[arm_code]]$prepared)
  # Two rows per count: the observed share, and the one without differences
  count_bars <- bind_rows(
    count_bars,
    distributions %>%
      mutate(arm = arm_code, series = names(COUNT_SERIES_COLOURS)[1],
             share = observed),
    distributions %>%
      mutate(arm = arm_code, series = names(COUNT_SERIES_COLOURS)[2],
             share = expected)
  )
  heat_pump_counts <- distributions %>%
    filter(option == REFERENCE_OPTION)
  values <- heat_pump_counts$count
  observed <- heat_pump_counts$observed
  expected <- heat_pump_counts$expected
  variance_observed <- sum(values^2 * observed) - sum(values * observed)^2
  variance_expected <- sum(values^2 * expected) - sum(values * expected)^2
  # str_to_title(): the first letter upper case, "fw" as "Fw", for the name of
  # the macro
  arm_name <- str_to_title(arm_code)
  numbers[paste0("heatPumpNeverObserved", arm_name)] <- fmt_pct(observed[1])
  numbers[paste0("heatPumpNeverExpected", arm_name)] <- fmt_pct(expected[1])
  numbers[paste0("heatPumpAlwaysObserved", arm_name)] <-
    fmt_pct(observed[N_VIGNETTES + 1])
  numbers[paste0("heatPumpAlwaysExpected", arm_name)] <-
    fmt_pct(expected[N_VIGNETTES + 1])
  numbers[paste0("heatPumpCountVarianceRatio", arm_name)] <-
    fmt_num(variance_observed / variance_expected, 2)
  numbers[paste0("expertsSixAnswers", arm_name)] <- fmt_int(heat_pump_counts$n_experts[1])
}
count_bars <- count_bars %>%
  select(arm, option, outcome, n_experts, count, series, share)
count_note <- paste(
  sample_sentence, "The experts who answered all six vignettes, per arm: how many",
  "name the option 0 to 6 times. Without differences between experts: each",
  "answer an independent draw with the vignette's share among the other",
  "experts' answers, the exact distribution over each expert's own vignettes.",
  "Mass at 0 and at 6 beyond it shows experts who never or always recommend",
  "the option."
)
plot_counts <- function(bars) {
  ggplot(bars, aes(x = count, y = share, fill = series)) +
    geom_col(position = position_dodge(width = 0.8), width = 0.75) +
    scale_fill_manual(values = COUNT_SERIES_COLOURS) +
    scale_x_continuous(breaks = 0:N_VIGNETTES) +
    scale_y_continuous(labels = label_percent(accuracy = 1),
                       expand = expansion(mult = c(0, 0.08))) +
    labs(x = "Vignettes with the option, of six", y = "Share of the experts") +
    theme(panel.grid.major.x = element_blank())
}
heat_pump_bars <- count_bars %>%
  filter(option == REFERENCE_OPTION) %>%
  mutate(arm = factor(ARM_LABELS[arm], levels = ARM_LABELS),
         series = factor(series, levels = names(COUNT_SERIES_COLOURS)))
plot <- plot_counts(heat_pump_bars) +
  facet_wrap(~arm) +
  SMALL_PANEL_TITLES
id <- "fig_answer_counts"
save_figure(plot, file.path(EXHIBITS_DIR, exhibit_path(id, "figure")))
exhibits <- bind_rows(exhibits, exhibit_row(
  "heterogeneity", id, "figure",
  "In how many of their six answers do experts recommend the heat pump?", "main",
  note = count_note
))
# The other options: the arm with the option in the left column, the other in
# the right (facet_wrap(dir = "v") fills the columns first)
option_bars <- count_bars %>%
  filter(option != REFERENCE_OPTION) %>%
  mutate(arm_order = match(arm, ARMS),
         option_order = match(option, all_options)) %>%
  arrange(arm_order, option_order) %>%
  mutate(panel = paste0(outcome, "\n", ARM_LABELS[arm]),
         panel = factor(panel, levels = unique(panel)),
         series = factor(series, levels = names(COUNT_SERIES_COLOURS)))
plot <- plot_counts(option_bars) +
  facet_wrap(~panel, ncol = 2, dir = "v") +
  SMALL_PANEL_TITLES
id <- "fig_answer_counts_options"
save_figure(plot, file.path(EXHIBITS_DIR, exhibit_path(id, "figure")), size = "tall")
exhibits <- bind_rows(exhibits, exhibit_row(
  "heterogeneity", id, "figure",
  "In how many of their six answers do experts recommend each other option?",
  "appendix", note = count_note
))

# 8. The houses ranked by their share of heat pumps ----------------------------
heat_pump <- OUTCOME_LABELS[[REFERENCE_OPTION]]
ranked <- tibble()
for (arm_code in ARMS) {
  prepared <- results[[arm_code]]$prepared
  n_vignettes <- length(prepared$vignette_ids)
  answers_per_vignette <- tabulate(prepared$answer_vignette, n_vignettes)
  # rowsum(): the sum of the heat pump answers per vignette, one row each
  heat_pumps <- rowsum(prepared$Y[, heat_pump], prepared$answer_vignette)[, 1]
  levels_k <- prepared$vignette_levels
  in_arm <- tibble(
    arm = arm_code, vignette_id = prepared$vignette_ids,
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
plot_data <- ranked %>%
  mutate(arm = factor(ARM_LABELS[arm], levels = ARM_LABELS),
         demand = factor(demand, levels = names(DEMAND_COLOURS)))
plot <- ggplot(plot_data, aes(x = rank, y = share, colour = demand, shape = heating)) +
  geom_linerange(aes(ymin = low, ymax = high), linewidth = 0.2, alpha = 0.35,
                 show.legend = FALSE) +
  geom_point(size = 1) +
  facet_wrap(~arm) +
  scale_colour_manual(values = DEMAND_COLOURS, name = "Heat demand") +
  scale_shape_manual(values = c("Gas" = 16, "Oil" = 17), name = "Heating") +
  scale_y_continuous(labels = label_percent(accuracy = 1), limits = c(0, 1)) +
  labs(x = "Vignettes, ranked by their share of heat pumps", y = "Heat pump share") +
  guides(colour = guide_legend(nrow = 1), shape = guide_legend(nrow = 1)) +
  theme(legend.title = element_text(size = figure_font_size - 2),
        legend.text = element_text(size = figure_font_size - 2)) +
  SMALL_PANEL_TITLES
id <- "fig_house_ranking"
save_figure(plot, file.path(EXHIBITS_DIR, exhibit_path(id, "figure")))
exhibits <- bind_rows(exhibits, exhibit_row(
  "house", id, "figure",
  "The vignettes ranked by their share of heat pump recommendations", "appendix",
  note = paste(
    sample_sentence, "Each point a vignette of the design, its share of heat pump",
    "recommendations among its answers in the arm, with a 95% interval",
    "(binomial, normal approximation). Colour: the heat demand; shape: the",
    "current heating. The rank is within the arm; district heating, an option",
    "only in the arm with it, lowers the heat pump's share there."
  )
))

# The ten highest and the ten lowest of each arm
table_rows <- tibble()
panel_sizes <- integer(0)
for (arm_code in ARMS) {
  in_arm <- ranked %>%
    filter(arm == arm_code)
  ends <- list(highest = in_arm %>% filter(rank <= 10),
               lowest = in_arm %>% filter(rank > nrow(in_arm) - 10))
  for (end_name in names(ends)) {
    rows_k <- ends[[end_name]]
    table_rows <- bind_rows(table_rows, tibble(
      rank = fmt_int(rows_k$rank), age = rows_k$att_couple_age,
      income = latex_text(rows_k$att_income), heating = rows_k$att_current_heating,
      timing = rows_k$att_replacement_timing, year = rows_k$att_build_year,
      demand = rows_k$att_heat_demand, distribution = rows_k$att_heat_distribution,
      share = fmt_pct(rows_k$share), n = fmt_int(rows_k$n)
    ))
    panel_name <- paste0(ARM_LABELS[[arm_code]], ": the ten ",
                         if_else(end_name == "highest", "highest", "lowest"))
    panel_sizes[latex_text(panel_name)] <- nrow(rows_k)
  }
}
id <- "tab_house_ranking"
table_custom(
  table_rows, file.path(EXHIBITS_DIR, exhibit_path(id, "table")),
  notes = latex_text(paste(
    sample_sentence, "The vignettes of the design with the highest and the lowest",
    "share of heat pump recommendations among their answers, per arm. Rank:",
    "within the arm. Couple: in their 40s or 60s; income: gross a year; heating:",
    "the current one; replacement: due in the next few years, or broken; demand:",
    "kWh/m²; N: answers."
  )),
  col_names = c("Rank", "Couple", "Income", "Heating", "Replacement", "Built",
                "Demand", "Distribution", "Share", "N"),
  panels = panel_sizes
)
exhibits <- bind_rows(exhibits, exhibit_row(
  "house", id, "table",
  "The vignettes with the highest and the lowest share of heat pump recommendations",
  "appendix"
))

# 9. The list of exhibits and the numbers --------------------------------------
register_exhibits(exhibits, SCRIPT_NAME)
register_numbers(numbers, SCRIPT_NAME)
