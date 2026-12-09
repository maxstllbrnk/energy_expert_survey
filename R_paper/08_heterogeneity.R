################################################################################
# 08_heterogeneity.R — question 2: how much the experts differ, from Model 1
#                      (`house`): the spread of their tastes against that of the
#                      houses, every pair of options, the correlations of the
#                      tastes, the split of the latent variance, and the share
#                      of each option if every expert had the median taste
# Inputs : MODELS_DIR/<arm>/house/ and house_without_yd/: results.rds and
#          jackknife.rds (06_estimate_models.R); CLEAN_DATA_DIR/sample.rds and
#          reference_values.rds
# Outputs: EXHIBITS_DIR/tables/tab_spread.tex, tab_pairs.tex,
#          tab_correlations.tex, tab_variance_shares.tex, tab_median_taste.tex;
#          figures/fig_spread_yardstick.pdf; numbers.tex; the list of exhibits;
#          RESULTS_DIR/spread.rds (the measures of both fits in both arms,
#          and the check of 14.5, aggregates, which 09_explained.R and
#          check_results.R read)
# Checks : the fits are of the sample of the reference values, and each
#          jackknife is of its fit's results (load_fit()). No minimum cell (Max,
#          2026-11-24 and 2026-12-04, project profile)
################################################################################
# The measures are those of December as the paper keeps them
# (functions/model_measures.R, spread_measures(); decisions of 3 December, 8.4
# and 3.10): the standard deviation of each taste against the heat pump and its
# median odds ratio (MOR), next to the standard deviation of the house's part
# over the 128 houses of the design and the odds ratios of single changes of
# the house, the yardstick of 3.10; the pairs of options and the correlations;
# the shares of the house, the expert and the noise in the latent variance.
# Gone (8.4): P90/P10, the house MOR, the probability of superiority.
# New (Max, 2026-12-07): the share of each option over the 128 houses if every
# expert had the median taste, next to the share averaged over the tastes; the
# definition is Claude's proposal, open (decisions of 3 December, 26.6). Max,
# 2026-12-09: the same at the reference house alone, in the same table.
# Inference: percentiles over the Krinsky-Robb draws from the jackknife's
# covariance matrix (decisions of 3 December, 14.5; Claude's recommendation,
# agreed by Max on 2026-12-06). The variance of the house's part loses the
# noise of the coefficients once at the estimate and twice in a draw (Claude's
# proposal, agreed by Max on 2026-12-01; as rule (a) reads for these draws,
# 14.6, agreed on 2026-12-06). A negative corrected variance of the house prints as a
# standard deviation of 0 with a mark, its interval the root of the
# percentiles of the variance, a negative bound shown as 0 (review of 3
# December, 3.4; Max, "yes that makes more sense"). The house's variance with
# its correction computed from the sandwich's variance is a check, at the
# estimate, which check_results.txt prints (Max, 2026-12-06, decisions of 3
# December, 14.5).
# The measures of house_without_yd are computed here for 09_explained.R, whose
# tab_year_demand shows the spread with and without the term for a house built
# in 2000 at 70 kWh/m².

source(file.path("R_paper", "setup.R"))
SCRIPT_NAME <- "08_heterogeneity.R"
SPREAD_FITS <- c("house", "house_without_yd")

# 1. Data ----------------------------------------------------------------------
sample <- readRDS(file.path(CLEAN_DATA_DIR, "sample.rds"))
reference_values <- readRDS(file.path(CLEAN_DATA_DIR, "reference_values.rds"))
check_unique(sample, "resp_uid")
sample_sentence <- paper_sample_note(sample)

# 2. The measures of each fit in each arm --------------------------------------
houses <- design_houses()
measures <- tibble()
sandwich_check <- tibble()
fingerprints <- list()
technologies <- list()
n_draws_model <- c()
n_draws_kr <- c()
for (arm_code in ARMS) {
  fingerprints[[arm_code]] <- list()
  for (fit_name in SPREAD_FITS) {
    fit <- load_fit(arm_code, fit_name, reference_values)
    spread <- spread_measures(fit$copy, houses, fit_name,
                              vcov_check = fit$results$vcov)
    measures <- bind_rows(measures, spread$measures %>%
                            mutate(arm = arm_code))
    sandwich_check <- bind_rows(sandwich_check, spread$sandwich_check %>%
                                  mutate(arm = arm_code))
    fingerprints[[arm_code]][[fit_name]] <- fit$copy$fingerprint
    n_draws_model <- c(n_draws_model, fit$results$fit$n_draws_per_expert)
    n_draws_kr <- c(n_draws_kr, fit$copy$n_draws_kr)
    if (fit_name == "house") {
      technologies[[arm_code]] <- technologies_of(fit$results)
    }
    message("Arm ", arm_code, ", ", fit_name, ": ", nrow(spread$measures),
            " measures, ", fit$copy$n_draws_kr, " draws")
  }
}
# The notes quote one number of draws for all fits
if (length(unique(n_draws_model)) != 1 || length(unique(n_draws_kr)) != 1) {
  stop("The fits differ in their number of draws, which the notes quote once")
}
model_sentence <- fits_sentence("house", n_draws_model[1])
interval_sentence <- draws_sentence(n_draws_kr[1])

# Aggregates only, with the fingerprints of the results they were computed
# from (project profile) and the state of the code (record_code_state())
saveRDS(list(sample_hash = reference_values$sample_hash,
             code_state = record_code_state(),
             fingerprints = fingerprints,
             n_draws_kr = n_draws_kr[1],
             measures = measures,
             sandwich_check = sandwich_check),
        file.path(RESULTS_DIR, "spread.rds"))

#' The two cells of one measure of Model 1 in one arm: the estimate and its
#' interval, or two empty cells where the arm does not have it (district
#' heating in arm nofw). kind: "sd" a standard deviation in log-odds; "ratio"
#' an odds ratio; "house_sd" the root of the house's corrected variance (the
#' rule above); "pct" a share, in percent; "points" a difference of two shares,
#' in percentage points; "cor" a correlation.
spread_cells <- function(arm_code, measure_name, option_1, option_2, kind) {
  # The measures hold a pair in the order of the model's options, the tables in
  # that of OUTCOME_LABELS; a measure of a pair does not depend on its order, so
  # either order is the pair (until 2026-12-06 only the first was looked up, and
  # the pairs held in the other order were left blank)
  row <- measures %>%
    filter(arm == arm_code, model == "house", measure == measure_name,
           (technology_1 == option_1 & technology_2 == option_2) |
             (technology_1 == option_2 & technology_2 == option_1))
  if (nrow(row) == 0) {
    return(c("", ""))
  }
  if (nrow(row) > 1) {
    stop("The measure ", measure_name, " holds the pair ", option_1, ", ", option_2,
         " twice in arm ", arm_code)
  }
  if (kind == "house_sd") {
    text <- fmt_num(sqrt(max(row$estimate, 0)), 2)
    if (row$estimate < 0) {
      text <- paste0(text, "$^\\dagger$")
    }
    return(c(text, interval_text(sqrt(max(row$ci_low, 0)), sqrt(max(row$ci_high, 0)), 2)))
  }
  if (kind == "pct") {
    return(c(fmt_pct(row$estimate), interval_text(100 * row$ci_low, 100 * row$ci_high, 1)))
  }
  if (kind == "points") {
    return(c(fmt_num(100 * row$estimate, 1),
             interval_text(100 * row$ci_low, 100 * row$ci_high, 1)))
  }
  c(fmt_num(row$estimate, 2), interval_text(row$ci_low, row$ci_high, 2))
}

exhibits <- tibble()
numbers <- character(0)
all_technologies <- names(OUTCOME_LABELS)[names(OUTCOME_LABELS) %in%
                                            unlist(technologies)]

# 3. The spread of the tastes against that of the houses -----------------------
# One panel per arm, as the options differ; the interval below each estimate
# macro: the measure in the names of the numbers of the text
spread_columns <- tribble(
  ~column,      ~measure,        ~kind,      ~macro,
  "sd",         "sd",            "sd",       "Sd",
  "mor",        "mor",           "ratio",    "Mor",
  "house_sd",   "var_house",     "house_sd", "HouseSd",
  "demand_70",  "or_demand_70",  "ratio",    "DemandSeventy",
  "demand_200", "or_demand_200", "ratio",    "DemandTwoHundred"
)
cells <- tibble()
panels <- c()
for (arm_code in ARMS) {
  for (technology in technologies[[arm_code]]) {
    row_estimate <- tibble(label = latex_text(OUTCOME_LABELS[[technology]]))
    row_interval <- tibble(label = "")
    for (k in seq_len(nrow(spread_columns))) {
      values <- spread_cells(arm_code, spread_columns$measure[k], technology,
                             REFERENCE_OPTION, spread_columns$kind[k])
      row_estimate[[spread_columns$column[k]]] <- values[1]
      row_interval[[spread_columns$column[k]]] <- values[2]
    }
    cells <- bind_rows(cells, row_estimate, row_interval)
  }
  panels[latex_text(ARM_LABELS[[arm_code]])] <- 2 * length(technologies[[arm_code]])
}
house_sentence <- paste(
  "The reference house: a couple in their mid-40s with €65,000 gross a year, a",
  "gas heating due in the next few years, built in 1970, 120 kWh/m², radiators."
)
yardstick_sentence <- paste(
  "The houses are those of the design, each with equal weight, not the",
  "building stock. A standard deviation of the tastes is in units of the arm's",
  "own noise, so its level cannot be compared across arms; set against the",
  "houses' standard deviation it can."
)
id <- "tab_spread"
table_custom(
  cells, file.path(EXHIBITS_DIR, exhibit_path(id, "table")),
  notes = latex_text(paste(
    sample_sentence, model_sentence, "Per option, against the heat pump. SD of",
    "the taste: the standard deviation over the experts of their random",
    "constant, the taste for the option against the heat pump, in log-odds.",
    "Median odds ratio: exp(√2 × 0.674 × SD); of two experts drawn at random,",
    "at the same house, the one who favours the option more has odds of naming",
    "it rather than the heat pump this many times the other's, in the median",
    "pair (Larsen and Merlo 2005); at least 1 by construction. SD over the",
    "houses: the standard deviation of the house's part of the log-odds over",
    "the 128 houses of the design, less the noise of the estimated coefficients",
    "(Kline, Saggio and Sølvsten 2020); †: the corrected variance is below 0,",
    "shown as 0. Heat demand: one expert's odds of naming the option rather than",
    "the heat pump at 70 or 200 kWh/m² over those at 120 kWh/m², at the",
    "reference house; unlike the median odds ratio it has a direction, so the",
    "two compare as distances from 1.", house_sentence, yardstick_sentence,
    interval_sentence, "In a draw, the house's variance loses the noise of the",
    "coefficients twice, as the draw adds it once more."
  )),
  col_names = c("", "SD of the taste", "Median odds ratio", "SD over the houses",
                "70 kWh/m²", "200 kWh/m²") %>%
    multiline_header(width = 12),
  header = c(" " = 1, "The experts" = 2, "The houses" = 1,
             "Heat demand against 120 kWh/m²: odds ratio" = 2),
  panels = panels
)
exhibits <- bind_rows(exhibits, exhibit_row(
  "heterogeneity", id, "table",
  "How much do the experts differ, against how much the houses do?", "main"
))

# The numbers of the text: per arm and option
for (arm_code in ARMS) {
  arm_macro <- str_to_title(arm_code)
  for (technology in technologies[[arm_code]]) {
    option_macro <- OUTCOME_MACRO_NAMES[[technology]]
    for (k in seq_len(nrow(spread_columns))) {
      values <- spread_cells(arm_code, spread_columns$measure[k], technology,
                             REFERENCE_OPTION, spread_columns$kind[k])
      name <- paste0("spread", spread_columns$macro[k], option_macro, arm_macro)
      numbers[name] <- values[1]
      numbers[paste0(name, "Interval")] <- values[2]
    }
  }
}

# 4. The yardstick: every change of the house against the MOR ------------------
term_labels <- setNames(TERM_LABELS$label, TERM_LABELS$term)
# The short names of the options, as five columns of panels must fit a slide
outcome_levels <- unname(OUTCOME_LABELS_SHORT[all_technologies])
arm_levels <- unname(ARM_LABELS[ARMS])
odds_ratio_measures <- paste0("or_", ATTRIBUTE_TERMS)
yardstick <- measures %>%
  filter(model == "house", measure %in% odds_ratio_measures,
         technology_2 == REFERENCE_OPTION) %>%
  mutate(term = ATTRIBUTE_TERMS[match(measure, odds_ratio_measures)]) %>%
  mutate(term_label = factor(label_of(term, term_labels, "term"),
                             levels = rev(label_of(ATTRIBUTE_TERMS, term_labels, "term"))),
         outcome = factor(label_of(technology_1, OUTCOME_LABELS_SHORT, "outcome"),
                          levels = outcome_levels),
         arm_label = factor(label_of(arm, ARM_LABELS, "arm"), levels = arm_levels))
bands <- measures %>%
  filter(model == "house", measure == "mor", technology_2 == REFERENCE_OPTION) %>%
  mutate(outcome = factor(label_of(technology_1, OUTCOME_LABELS_SHORT, "outcome"),
                          levels = outcome_levels),
         arm_label = factor(label_of(arm, ARM_LABELS, "arm"), levels = arm_levels))
# geom_rect(): the band from 1/MOR to MOR in each panel; geom_linerange(): the
# interval as a line. scales = "free_x": each column of panels its own range.
plot <- ggplot(yardstick, aes(x = estimate, y = term_label)) +
  geom_rect(data = bands, aes(xmin = 1 / estimate, xmax = estimate),
            ymin = -Inf, ymax = Inf, inherit.aes = FALSE,
            fill = COLOUR_BAR_LIGHT, alpha = 0.7) +
  geom_vline(xintercept = 1, colour = COLOUR_INK, linewidth = 0.3) +
  geom_linerange(aes(xmin = ci_low, xmax = ci_high), colour = COLOUR_INK,
                 linewidth = 0.4) +
  geom_point(colour = COLOUR_BAR, size = 1.1) +
  scale_x_log10(breaks = c(0.01, 0.03, 0.1, 0.3, 1, 3, 10, 30, 100),
                labels = c("0.01", "0.03", "0.1", "0.3", "1", "3", "10", "30", "100")) +
  facet_grid(arm_label ~ outcome, scales = "free_x",
             labeller = labeller(arm_label = label_wrap_gen(width = 18),
                                 outcome = label_wrap_gen(width = 12))) +
  labs(x = "Odds ratio against the reference house (log scale)", y = NULL) +
  theme(strip.text.x = element_text(size = figure_font_size - 1.5),
        strip.text.y = element_text(size = figure_font_size - 2, angle = 0,
                                    hjust = 0),
        axis.text.y = element_text(size = figure_font_size - 2),
        axis.text.x = element_text(size = figure_font_size - 2.5),
        panel.grid.major.y = element_blank(),
        panel.spacing.x = unit(8, "pt"))
id <- "fig_spread_yardstick"
save_figure(plot, file.path(EXHIBITS_DIR, exhibit_path(id, "figure")), size = "tall")
exhibits <- bind_rows(exhibits, exhibit_row(
  "heterogeneity", id, "figure",
  "Which changes of the house move the odds as much as two experts differ?",
  "main",
  note = paste(
    sample_sentence, model_sentence, "Points: one expert's odds of naming the",
    "option rather than the heat pump after one change of the reference house,",
    "over those at the reference house, with their 95% interval.",
    house_sentence, "Band: from 1 over the median odds ratio to the median",
    "odds ratio of the experts, the ratio of the odds of two experts drawn at",
    "random at the same house, in the median pair (its interval in the table of",
    "the spread). A change of the house whose point lies outside the band moves",
    "the odds by more than the median pair of experts differs.",
    yardstick_sentence, interval_sentence,
    sub("In the columns", "In the panels", short_columns_note(all_technologies))
  )
))

# 5. Every pair of options -----------------------------------------------------
pairs <- outcome_pairs(c(REFERENCE_OPTION, all_technologies))
pair_columns <- tribble(
  ~column, ~measure,   ~kind,
  "sd",    "pair_sd",  "sd",
  "mor",   "pair_mor", "ratio"
)
cells <- tibble()
for (m in seq_len(nrow(pairs))) {
  row_estimate <- tibble(label = latex_text(paste(
    OUTCOME_LABELS[[pairs$technology_1[m]]], "and",
    str_to_lower(OUTCOME_LABELS[[pairs$technology_2[m]]])
  )))
  row_interval <- tibble(label = "")
  for (arm_code in ARMS) {
    for (k in seq_len(nrow(pair_columns))) {
      values <- spread_cells(arm_code, pair_columns$measure[k],
                             pairs$technology_1[m], pairs$technology_2[m],
                             pair_columns$kind[k])
      column <- paste(arm_code, pair_columns$column[k])
      row_estimate[[column]] <- values[1]
      row_interval[[column]] <- values[2]
    }
  }
  cells <- bind_rows(cells, row_estimate, row_interval)
}
arm_header <- rep(2, length(ARMS))
names(arm_header) <- multiline_header(ARM_LABELS[ARMS], width = 30)
id <- "tab_pairs"
table_custom(
  cells, file.path(EXHIBITS_DIR, exhibit_path(id, "table")),
  notes = latex_text(paste(
    sample_sentence, model_sentence, "Per pair of options: SD, the standard",
    "deviation over the experts of their taste for the first option against the",
    "second, from the variance of the difference of the two random constants,",
    "which does not depend on which option is the reference; median odds ratio,",
    "exp(√2 × 0.674 × SD), as in the table of the spread. The pairs with the",
    "heat pump repeat that table.", interval_sentence, ARMS_NOT_RANDOM_SENTENCE
  )),
  col_names = c("", rep(c("SD", "Median odds ratio"), length(ARMS))),
  header = c(" " = 1, arm_header)
)
exhibits <- bind_rows(exhibits, exhibit_row(
  "heterogeneity", id, "table",
  "How much do the experts differ between any two options?", "appendix"
))

# 6. The correlations of the tastes --------------------------------------------
# The pairs without the heat pump, whose taste is 0
pairs_without_reference <- pairs %>%
  filter(technology_2 != REFERENCE_OPTION)
cells <- tibble()
for (m in seq_len(nrow(pairs_without_reference))) {
  technology_1 <- pairs_without_reference$technology_1[m]
  technology_2 <- pairs_without_reference$technology_2[m]
  row_estimate <- tibble(label = latex_text(paste(
    OUTCOME_LABELS[[technology_1]], "and", str_to_lower(OUTCOME_LABELS[[technology_2]])
  )))
  row_interval <- tibble(label = "")
  for (arm_code in ARMS) {
    values <- spread_cells(arm_code, "correlation", technology_1, technology_2, "cor")
    row_estimate[[arm_code]] <- values[1]
    row_interval[[arm_code]] <- values[2]
  }
  cells <- bind_rows(cells, row_estimate, row_interval)
}
id <- "tab_correlations"
table_custom(
  cells, file.path(EXHIBITS_DIR, exhibit_path(id, "table")),
  notes = latex_text(paste(
    sample_sentence, model_sentence, "The correlation over the experts of their",
    "tastes for two options, each against the heat pump: positive where the",
    "experts who favour one option over the heat pump also favour the other.",
    "Unlike the pairs, the correlations depend on the heat pump being the",
    "reference.", interval_sentence, ARMS_NOT_RANDOM_SENTENCE
  )),
  col_names = c("", multiline_header(ARM_LABELS[ARMS], width = 22))
)
exhibits <- bind_rows(exhibits, exhibit_row(
  "heterogeneity", id, "table", "Which tastes go together?", "appendix"
))

# 7. The split of the latent variance ------------------------------------------
share_columns <- tribble(
  ~column,   ~measure,       ~kind,
  "house",   "share_house",  "pct",
  "expert",  "share_expert", "pct",
  "noise",   "share_noise",  "pct",
  "icc",     "icc",          "pct"
)
cells <- tibble()
panels <- c()
for (arm_code in ARMS) {
  for (technology in technologies[[arm_code]]) {
    row_estimate <- tibble(label = latex_text(OUTCOME_LABELS[[technology]]))
    row_interval <- tibble(label = "")
    for (k in seq_len(nrow(share_columns))) {
      values <- spread_cells(arm_code, share_columns$measure[k], technology,
                             REFERENCE_OPTION, share_columns$kind[k])
      row_estimate[[share_columns$column[k]]] <- values[1]
      row_interval[[share_columns$column[k]]] <- values[2]
    }
    # The mark of a negative corrected variance of the house, as in the table
    # of the spread
    house_variance <- measures %>%
      filter(arm == arm_code, model == "house", measure == "var_house",
             technology_1 == technology)
    if (house_variance$estimate < 0) {
      row_estimate$house <- paste0(row_estimate$house, "$^\\dagger$")
    }
    cells <- bind_rows(cells, row_estimate, row_interval)
  }
  panels[latex_text(ARM_LABELS[[arm_code]])] <- 2 * length(technologies[[arm_code]])
}
id <- "tab_variance_shares"
table_custom(
  cells, file.path(EXHIBITS_DIR, exhibit_path(id, "table")),
  notes = latex_text(paste(
    sample_sentence, model_sentence, "Per option, against the heat pump: the",
    "variance of the latent log-odds over the houses of the design and the",
    "experts, split into the house's part (its variance over the 128 houses,",
    "less the noise of the estimated coefficients, as in the table of the",
    "spread; †: below 0), the expert's (the variance of the random constant)",
    "and the noise of one answer, π²/3 in a logit (McKelvey and Zavoina 1975).",
    "The noise also holds every stable reaction of an expert to a particular",
    "house, which six different houses per expert cannot tell apart, and its",
    "size rests on the logit's normalisation, so the split is an accounting of",
    "the model, not a finding of its own. Intraclass correlation: the expert's",
    "variance over the expert's and the noise's, the correlation of two latent",
    "answers of one expert at the same house.", interval_sentence
  )),
  col_names = c("", "House", "Expert", "Noise", "Intraclass correlation") %>%
    multiline_header(width = 12),
  header = c(" " = 1, "Share of the latent variance" = 3, " " = 1),
  panels = panels
)
exhibits <- bind_rows(exhibits, exhibit_row(
  "heterogeneity", id, "table",
  "The split of the latent variance: the house, the expert and the noise",
  "appendix"
))

# 8. The shares of the options with the median taste ---------------------------
# Max, 2026-12-07: the heat pump's share if every expert had the median taste,
# with its caveats; the definition, Model 1 over the houses of the design, is
# Claude's proposal, open (decisions of 3 December, 26.6). Max, 2026-12-09: the
# same at the reference house, next to it (comment on the econometrics report)
taste_columns <- tribble(
  ~column,                ~measure,                     ~kind,    ~macro,
  "average",              "share_average",              "pct",    "ShareAverage",
  "median",               "share_median",               "pct",    "ShareMedian",
  "difference",           "share_difference",           "points", "ShareDifference",
  "average_reference",    "share_average_reference",    "pct",    "ShareAverageReference",
  "median_reference",     "share_median_reference",     "pct",    "ShareMedianReference",
  "difference_reference", "share_difference_reference", "points", "ShareDifferenceReference"
)
cells <- tibble()
panels <- c()
for (arm_code in ARMS) {
  options_of_arm <- c(REFERENCE_OPTION, technologies[[arm_code]])
  for (option in options_of_arm) {
    row_estimate <- tibble(label = latex_text(OUTCOME_LABELS[[option]]))
    row_interval <- tibble(label = "")
    for (k in seq_len(nrow(taste_columns))) {
      values <- spread_cells(arm_code, taste_columns$measure[k], option,
                             REFERENCE_OPTION, taste_columns$kind[k])
      row_estimate[[taste_columns$column[k]]] <- values[1]
      row_interval[[taste_columns$column[k]]] <- values[2]
    }
    cells <- bind_rows(cells, row_estimate, row_interval)
  }
  panels[latex_text(ARM_LABELS[[arm_code]])] <- 2 * length(options_of_arm)
}
id <- "tab_median_taste"
table_custom(
  cells, file.path(EXHIBITS_DIR, exhibit_path(id, "table")),
  notes = latex_text(paste(
    sample_sentence, model_sentence, "Per option: its share of the",
    "recommendations as Model 1 predicts it, over the 128 houses of the design,",
    "each with equal weight, and at the reference house alone.",
    house_sentence, "Averaged over the tastes: over the distribution of",
    "the experts' tastes that the model estimates, normal with the estimated",
    "covariance matrix, over", fmt_int(N_DRAWS_PREDICTION), "Halton draws of the",
    "tastes, the same in every draw of the coefficients. With the median taste: every expert",
    "has the median of each taste, which is its mean, as the tastes are normal.",
    "Each answer keeps the noise of the logit, so that experts with the same",
    "taste still differ at the same house. Difference: the share with the median",
    "taste less the share averaged over the tastes, in percentage points. A",
    "thought experiment of the model, not a forecast: the median is that of the",
    "normal distribution the model assumes; the taste holds everything about an",
    "expert that moves the advice, the characteristics included; and the houses",
    "are those of the design, not the building stock. The reference house is",
    "one of them, and its shares can lie far from those over the houses, so a",
    "difference between the two blocks mixes how widely the tastes spread with",
    "which house is chosen. At the reference house the share averaged over the",
    "tastes is the probability at the reference vignette of the table of the",
    "effects of the house.", interval_sentence,
    ARMS_NOT_RANDOM_SENTENCE
  )),
  col_names = c("", rep(c("Averaged over the tastes", "With the median taste",
                          "Difference (points)"), 2)) %>%
    multiline_header(width = 12),
  header = c(" " = 1, "Over the 128 houses of the design" = 3,
             "At the reference house" = 3),
  panels = panels
)
exhibits <- bind_rows(exhibits, exhibit_row(
  "heterogeneity", id, "table",
  "Which share would each option have if every expert had the median taste?",
  "main"
))
for (arm_code in ARMS) {
  arm_macro <- str_to_title(arm_code)
  for (option in c(REFERENCE_OPTION, technologies[[arm_code]])) {
    option_macro <- OUTCOME_MACRO_NAMES[[option]]
    for (k in seq_len(nrow(taste_columns))) {
      values <- spread_cells(arm_code, taste_columns$measure[k], option,
                             REFERENCE_OPTION, taste_columns$kind[k])
      name <- paste0("spread", taste_columns$macro[k], option_macro, arm_macro)
      numbers[name] <- values[1]
      numbers[paste0(name, "Interval")] <- values[2]
    }
  }
}

# 9. The list of exhibits and the numbers --------------------------------------
register_exhibits(exhibits, SCRIPT_NAME)
register_numbers(numbers, SCRIPT_NAME)
message(SCRIPT_NAME, ": done; the measures in ", file.path(RESULTS_DIR, "spread.rds"))
