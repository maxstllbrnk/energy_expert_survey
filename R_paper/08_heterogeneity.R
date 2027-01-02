################################################################################
# 08_heterogeneity.R — question 2: how much the experts differ, from Model 1
#                      (`house`): how the probabilities of simulated experts
#                      spread at the reference house, the spread of the tastes
#                      against that of the houses, in log-odds and on the
#                      scale of the odds, the
#                      share of each option if every expert had the median
#                      taste, every pair of options, the correlations of the
#                      tastes, and the split of the latent variance
# Inputs : MODELS_DIR/<arm>/house/ and house_without_yd/: results.rds and
#          jackknife.rds (06_estimate_models.R); CLEAN_DATA_DIR/sample.rds and
#          reference_values.rds
# Outputs: EXHIBITS_DIR/figures/fig_probability_spread.pdf, fig_spread.pdf,
#          fig_mor_heat_demand.pdf, fig_median_taste.pdf, fig_correlations.pdf,
#          fig_variance_shares.pdf;
#          tables/tab_probability_spread.tex, tab_spread.tex,
#          tab_median_taste.tex, tab_pairs.tex,
#          tab_correlations.tex, tab_variance_shares.tex; numbers.tex; the list
#          of exhibits; RESULTS_DIR/spread.rds (the measures of both fits in
#          both arms, and the check of 14.5, aggregates, which 09_explained.R,
#          12_report_numbers.R and check_results.R read)
# Checks : the fits are of the sample of the reference values, and each
#          jackknife is of its fit's results (load_fit()). No minimum cell
#          (Max, 2026-11-24 and 2026-12-04, project profile)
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
# Max, 2026-12-09 (ToDos/exhibits_plan_261209.md, Q1 (b), Q3 (a), Q4 (a)): the
# figures go in the main part and every table in the backup; a note holds at
# most NOTE_MAX_WORDS words. What the notes said until then is in the comments
# of each section, on the deck's reading slides (docs/exhibit_guide.csv) and in
# the econometrics report. Max, 2026-12-10, after his look at the deck of the
# run on 5,000 draws: fig_one_house, new on 2026-12-09 (each option's
# probability at the reference house over the tastes, against over the houses
# at the median taste), went again, as it did not read; fig_mor_heat_demand,
# the median odds ratio against the odds ratio of the house at 200 kWh/m², both
# on the scale of the odds, took the place of fig_spread_yardstick (every
# change of the house against a band from 1/MOR to the MOR). Max, 2026-12-14
# (decisions of 3 December, 37.8 (b), Claude's recommendation): tab_spread
# gives the figure's comparison an interval of its own, the median odds ratio
# over the house's at 200 kWh/m² taken as its distance from 1. Max, 2026-12-28
# (Claude's recommendation): the figure shows the step from 70 to 120 kWh/m²
# too, and the numbers of the text hold that step's odds ratio as the figure
# shows it. Max, later that day, after his idea for the paper's section 5.2: a
# second row of panels shows the median odds ratio over each step, with its
# interval, and tab_spread both comparisons (section 5); the numbers of the text
# hold the interquartile range of each option's probability, and how many times
# as wide the hybrid heating's 10th to 90th percentile is as the gas or oil
# heating's (section 3).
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
# The deck and the report quote one number of draws for all fits, and
# spread.rds saves one number of Krinsky-Robb draws, which check_results.R reads
if (length(unique(n_draws_model)) != 1 || length(unique(n_draws_kr)) != 1) {
  stop("The fits differ in their number of draws, which the deck and the report ",
       "quote once")
}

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
# The labels of the figures: the options in the order of the tables, the heat
# pump first where it has a row, and the arms in the order of ARMS
option_levels <- label_of(c(REFERENCE_OPTION, all_technologies), OUTCOME_LABELS, "outcome")
technology_levels <- label_of(all_technologies, OUTCOME_LABELS, "outcome")
arm_levels <- unname(ARM_LABELS[ARMS])
# Side by side within a row, the first arm or series at the top, as in the
# figures of the effects (effect_figures())
beside <- position_dodge(width = 0.6, orientation = "y", reverse = TRUE)
# The size of the text of the figures, and of the text in a figure (in mm, as
# geom_text() takes it: .pt is ggplot2's number of points per mm)
figure_theme <- theme(panel.grid.major.y = element_blank(),
                      strip.text = element_text(size = figure_font_size - 1),
                      axis.text = element_text(size = figure_font_size - 2),
                      legend.key.size = unit(8, "pt"))
text_size <- (figure_font_size - 2) / .pt

# 3. How the experts' probabilities spread at the reference house --------------
# fig_probability_spread (main, the first figure of question 2) and
# tab_probability_spread (backup); Max, 2026-12-14, after his supervisor's idea:
# draw experts' tastes from the estimated distribution and compute each one's
# probabilities at the reference vignette. Each of the N_DRAWS_PREDICTION
# Halton draws of the tastes is one simulated expert; the box of an option
# spans the 25th to the 75th percentile of its probability over these
# experts, the line inside it is the median expert's, the whiskers reach the
# 10th and the 90th percentile, and the dot is the mean, the share averaged
# over the tastes of tab_median_taste. The median expert's probability is not
# the share with the median taste: there every taste is 0 at once. The boxes
# are at the estimate, with the width from the 10th to the 90th percentile, in
# percentage points, beside each box, without its interval: the figure
# illustrates, as 09's box of Model 2 beside it does (Max, 2026-12-23). The
# uncertainty of the estimate is in the table, every percentile and the width
# with its interval, from the Krinsky-Robb draws of the jackknife's covariance
# matrix, the tastes' draws the same in each (spread_measures(); D4 (a), agreed
# by Max on 2026-12-14).
probability_measures <- c("prob_p10_reference", "prob_p25_reference",
                          "prob_p50_reference", "prob_p75_reference",
                          "prob_p90_reference", "share_average_reference",
                          "prob_range_reference")
probability_points <- measures %>%
  filter(model == "house", technology_2 == REFERENCE_OPTION,
         measure %in% probability_measures) %>%
  select(arm, technology_1, measure, estimate)
probability_boxes <- probability_points %>%
  filter(measure != "prob_range_reference") %>%
  pivot_wider(names_from = measure, values_from = estimate) %>%
  left_join(probability_points %>%
              filter(measure == "prob_range_reference") %>%
              select(arm, technology_1, range = estimate),
            by = c("arm", "technology_1"), relationship = "one-to-one") %>%
  mutate(option_label = factor(label_of(technology_1, OUTCOME_LABELS, "outcome"),
                               levels = option_levels),
         arm_label = factor(label_of(arm, ARM_LABELS, "arm"), levels = arm_levels),
         range_text = fmt_num(range, 0))
# The percentiles of one option and arm in their order, as a box needs them; a
# box whose percentiles were out of order would be drawn wrong without a message
is_ordered <- with(probability_boxes,
                   prob_p10_reference <= prob_p25_reference &
                     prob_p25_reference <= prob_p50_reference &
                     prob_p50_reference <= prob_p75_reference &
                     prob_p75_reference <= prob_p90_reference)
if (!all(is_ordered)) {
  stop("The percentiles of the probabilities are out of order for ",
       sum(!is_ordered), " options")
}
# In percent, as the axis shows them; the width already is in points
for (column in c("prob_p10_reference", "prob_p25_reference", "prob_p50_reference",
                 "prob_p75_reference", "prob_p90_reference",
                 "share_average_reference")) {
  probability_boxes[[column]] <- 100 * probability_boxes[[column]]
}
# geom_crossbar(): the box from the 25th to the 75th percentile with a line at
# the median; geom_linerange(): the whiskers; the text right of each whisker
plot <- ggplot(probability_boxes, aes(y = option_label, group = arm_label)) +
  geom_linerange(aes(xmin = prob_p10_reference, xmax = prob_p90_reference,
                     colour = arm_label),
                 position = beside, linewidth = 0.4) +
  geom_crossbar(aes(x = prob_p50_reference, xmin = prob_p25_reference,
                    xmax = prob_p75_reference, colour = arm_label, fill = arm_label),
                position = beside, width = 0.5, linewidth = 0.35, alpha = 0.35,
                orientation = "y") +
  geom_point(aes(x = share_average_reference, shape = arm_label), position = beside,
             colour = COLOUR_INK, fill = "white", size = 1.2, stroke = 0.35) +
  geom_text(aes(x = prob_p90_reference, label = range_text), position = beside,
            hjust = -0.12, size = text_size, colour = COLOUR_INK) +
  scale_colour_manual(values = ARM_COLOURS[arm_levels], limits = arm_levels) +
  scale_fill_manual(values = ARM_COLOURS[arm_levels], limits = arm_levels) +
  scale_shape_manual(values = SERIES_SHAPES[1:2], limits = arm_levels) +
  scale_y_discrete(limits = rev(option_levels)) +
  # Room right of 100 for the widths
  scale_x_continuous(limits = c(0, 112), breaks = seq(0, 100, 20),
                     expand = expansion(mult = c(0, 0))) +
  labs(x = "Probability of the recommendation at the reference house (%)", y = NULL,
       colour = NULL, fill = NULL, shape = NULL) +
  figure_theme
id <- "fig_probability_spread"
save_figure(plot, file.path(EXHIBITS_DIR, exhibit_path(id, "figure")), size = "full")
exhibits <- bind_rows(exhibits, exhibit_row(
  "heterogeneity", id, "figure",
  "How differently would experts advise on the same house?", "main",
  note = paste(
    note_start(sample, "Model 1"), "Each option's probability at the reference",
    "house over experts drawn from the estimated distribution of tastes: box, 25th",
    "to 75th percentile; line, the median expert; whiskers, 10th to 90th; dot, the",
    "mean. Beside: 10th to 90th in points.",
    ARMS_NOT_RANDOM_SENTENCE
  )
))

# The table: every percentile with its 95% interval, the width in points
probability_columns <- tribble(
  ~column,   ~measure,                  ~kind,    ~macro,
  "range",   "prob_range_reference",    "range",  "ProbRange",
  "p10",     "prob_p10_reference",      "pct",    "ProbTen",
  "p25",     "prob_p25_reference",      "pct",    "ProbTwentyFive",
  "p50",     "prob_p50_reference",      "pct",    "ProbMedian",
  "p75",     "prob_p75_reference",      "pct",    "ProbSeventyFive",
  "p90",     "prob_p90_reference",      "pct",    "ProbNinety",
  "mean",    "share_average_reference", "pct",    "ProbMean"
)
#' The two cells of a width in percentage points, which spread_cells() does not
#' know: the estimate and its interval, one decimal. measure_name:
#' prob_range_reference, the 10th to the 90th percentile, or
#' prob_iqr_reference, the 25th to the 75th
range_cells <- function(arm_code, option, measure_name) {
  row <- measures %>%
    filter(arm == arm_code, model == "house", measure == measure_name,
           technology_1 == option, technology_2 == REFERENCE_OPTION)
  if (nrow(row) != 1) {
    stop(measure_name, " of ", option, " in arm ", arm_code, ": ", nrow(row), " rows")
  }
  c(fmt_num(row$estimate, 1), interval_text(row$ci_low, row$ci_high, 1))
}
cells <- tibble()
panels <- c()
for (arm_code in ARMS) {
  options_of_arm <- c(REFERENCE_OPTION, technologies[[arm_code]])
  for (option in options_of_arm) {
    row_estimate <- tibble(label = latex_text(OUTCOME_LABELS[[option]]))
    row_interval <- tibble(label = "")
    for (k in seq_len(nrow(probability_columns))) {
      if (probability_columns$kind[k] == "range") {
        values <- range_cells(arm_code, option, probability_columns$measure[k])
      } else {
        values <- spread_cells(arm_code, probability_columns$measure[k], option,
                               REFERENCE_OPTION, probability_columns$kind[k])
      }
      row_estimate[[probability_columns$column[k]]] <- values[1]
      row_interval[[probability_columns$column[k]]] <- values[2]
    }
    cells <- bind_rows(cells, row_estimate, row_interval)
  }
  panels[latex_text(ARM_LABELS[[arm_code]])] <- 2 * length(options_of_arm)
}
id <- "tab_probability_spread"
table_custom(
  cells, file.path(EXHIBITS_DIR, exhibit_path(id, "table")),
  notes = latex_text(paste(
    note_start(sample, "Model 1"), "Each option's probability at the reference",
    "house over experts drawn from the estimated distribution of tastes: its",
    "percentiles and mean. The median expert is not the share with the median",
    "taste. Width: 10th to 90th percentile, in points. 95% intervals in brackets",
    "(jackknife).", ARMS_NOT_RANDOM_SENTENCE
  )),
  col_names = c("", "Width, 10th to 90th (points)", "10th", "25th",
                "50th: the median expert", "75th", "90th", "Mean") %>%
    multiline_header(width = 12),
  header = c(" " = 2, "Percentile of the probability" = 5, " " = 1),
  panels = panels
)
exhibits <- bind_rows(exhibits, exhibit_row(
  "heterogeneity", id, "table",
  "How the experts' probabilities spread at the reference house", "appendix"
))
for (arm_code in ARMS) {
  arm_macro <- str_to_title(arm_code)
  for (option in c(REFERENCE_OPTION, technologies[[arm_code]])) {
    option_macro <- OUTCOME_MACRO_NAMES[[option]]
    for (k in seq_len(nrow(probability_columns))) {
      if (probability_columns$kind[k] == "range") {
        values <- range_cells(arm_code, option, probability_columns$measure[k])
      } else {
        values <- spread_cells(arm_code, probability_columns$measure[k], option,
                               REFERENCE_OPTION, probability_columns$kind[k])
      }
      name <- paste0("spread", probability_columns$macro[k], option_macro, arm_macro)
      numbers[name] <- values[1]
      numbers[paste0(name, "Interval")] <- values[2]
    }
    # The interquartile range, the length of the figure's box, for the text
    # (Max, 2026-12-28); the table shows its two ends
    values <- range_cells(arm_code, option, "prob_iqr_reference")
    name <- paste0("spreadProbIqr", option_macro, arm_macro)
    numbers[name] <- values[1]
    numbers[paste0(name, "Interval")] <- values[2]
  }
  # How many times as wide the 10th to 90th percentile of the hybrid heating is
  # as that of the gas or oil heating, from the unrounded widths, for the text
  # (Max, 2026-12-28)
  width_of <- function(option) {
    probability_boxes$range[probability_boxes$arm == arm_code &
                              probability_boxes$technology_1 == option]
  }
  numbers[paste0("spreadProbRangeHybridOverGasOil", arm_macro)] <-
    fmt_num(width_of("Hybridheizung") / width_of("Gas- oder Ölheizung"), 1)
}

# 4. The spread of the tastes against that of the houses -----------------------
# fig_spread (main) and tab_spread (backup). What the note of the table said
# until 2026-12-09: SD of the taste: the standard deviation over the experts of
# their random constant, the taste for the option against the heat pump, in
# log-odds. Median odds ratio: exp(√2 × 0.674 × SD); of two experts drawn at
# random, at the same house, the one who favours the option more has odds of
# naming it rather than the heat pump this many times the other's, in the
# median pair (Larsen and Merlo 2005); at least 1 by construction. SD over the
# houses: the standard deviation of the house's part of the log-odds over the
# 128 houses of the design, less the noise of the estimated coefficients
# (Kline, Saggio and Sølvsten 2020); †: the corrected variance is below 0,
# shown as 0. Heat demand: one expert's odds of naming the option rather than
# the heat pump at 70 or 200 kWh/m² over those at 120 kWh/m², at the reference
# house; unlike the median odds ratio it has a direction, so the two compare as
# distances from 1. The houses are those of the design, each with equal weight,
# not the building stock. A standard deviation of the tastes is in units of the
# arm's own noise, so its level cannot be compared across arms; set against
# the houses' standard deviation it can. In a draw, the house's variance loses
# the noise of the coefficients twice, as the draw adds it once more.
# The figure: per arm, the experts' standard deviation and the houses' as two
# series, the houses' hollow where the corrected variance is below 0.
spread_series <- c(sd = "The experts' tastes", var_house = "The 128 houses")
spread_points <- measures %>%
  filter(model == "house", technology_2 == REFERENCE_OPTION,
         measure %in% names(spread_series)) %>%
  mutate(below_zero = measure == "var_house" & estimate < 0,
         # The houses: the root of the corrected variance, a value below 0
         # shown as 0, as in the table
         estimate = if_else(measure == "var_house", sqrt(pmax(estimate, 0)), estimate),
         ci_low = if_else(measure == "var_house", sqrt(pmax(ci_low, 0)), ci_low),
         ci_high = if_else(measure == "var_house", sqrt(pmax(ci_high, 0)), ci_high),
         option_label = factor(label_of(technology_1, OUTCOME_LABELS, "outcome"),
                               levels = technology_levels),
         arm_label = factor(label_of(arm, ARM_LABELS, "arm"), levels = arm_levels),
         series = factor(unname(spread_series[measure]), levels = unname(spread_series)),
         fill_key = if_else(below_zero, "none", as.character(series)))
series_colours <- c(COLOUR_BAR, COLOUR_INK)
names(series_colours) <- spread_series
plot <- ggplot(spread_points, aes(x = estimate, y = option_label, colour = series)) +
  geom_linerange(aes(xmin = ci_low, xmax = ci_high, group = series), position = beside,
                 linewidth = 0.45) +
  geom_point(aes(shape = series, fill = fill_key, group = series), position = beside,
             size = 1.4, stroke = 0.4) +
  scale_colour_manual(values = series_colours) +
  scale_shape_manual(values = SERIES_SHAPES[1:2]) +
  scale_fill_manual(values = c(series_colours, none = "white"), guide = "none") +
  scale_y_discrete(limits = rev(technology_levels)) +
  # expansion(): no room left of 0, a little right of the largest value
  scale_x_continuous(limits = c(0, NA), expand = expansion(mult = c(0, 0.04))) +
  facet_wrap(~arm_label, ncol = length(ARMS)) +
  # override.aes: the symbols of the legend filled in their colour
  guides(shape = guide_legend(override.aes = list(fill = unname(series_colours)))) +
  labs(x = "Standard deviation, log-odds against the heat pump", y = NULL,
       colour = NULL, shape = NULL) +
  figure_theme
id <- "fig_spread"
save_figure(plot, file.path(EXHIBITS_DIR, exhibit_path(id, "figure")), size = "full")
hollow_sentence <- ""
if (any(spread_points$below_zero)) {
  hollow_sentence <- "Hollow: below 0 after the correction, shown as 0."
}
exhibits <- bind_rows(exhibits, exhibit_row(
  "heterogeneity", id, "figure",
  "How much do the experts differ, against how much the houses do?", "main",
  note = paste(
    note_start(sample, "Model 1"), "Per option against the heat pump, in log-odds:",
    "the SD of the experts' tastes, and of the house's part over the 128 houses,",
    "net of noise. 95% intervals (jackknife).", hollow_sentence,
    "Levels compare across groups only against the houses."
  )
))

# The table: one panel per arm, as the options differ; the interval below each
# estimate. macro: the measure in the names of the numbers of the text
# The last two columns, the median odds ratio over the house's at 70 and at 200
# kWh/m² against 120, each taken as its distance from 1, are the numbers of the
# lower panels of fig_mor_heat_demand: the comparison with each step, with an
# interval of its own (200 kWh/m²: Max, 2026-12-14, decisions of 3 December, 37.8
# (b), Claude's recommendation; 70 kWh/m²: 2026-12-28, with the lower panels;
# spread_measures())
spread_columns <- tribble(
  ~column,       ~measure,              ~kind,      ~macro,
  "sd",          "sd",                  "sd",       "Sd",
  "mor",         "mor",                 "ratio",    "Mor",
  "house_sd",    "var_house",           "house_sd", "HouseSd",
  "demand_70",   "or_demand_70",        "ratio",    "DemandSeventy",
  "demand_200",  "or_demand_200",       "ratio",    "DemandTwoHundred",
  "mor_over_70",  "mor_over_demand_70",  "ratio",   "MorOverDemandSeventy",
  "mor_over_200", "mor_over_demand_200", "ratio",   "MorOverDemandTwoHundred"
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
# The header above the columns, broken into lines: in one line, the heat
# demand's made its two columns too wide, and its "²" went to LaTeX as it is
# (until 2026-12-28)
spread_header <- c(1, 2, 1, 2, 2)
names(spread_header) <- c(" ", "The experts", "The houses", multiline_header(c(
  "Heat demand against 120 kWh/m²: odds ratio",
  "Median odds ratio over the odds ratio at"
), width = 24))
id <- "tab_spread"
# The note until 2026-12-14, when the comparison's column took the room of 60
# words: "Per option against the heat pump, in log-odds. Median odds ratio:
# exp(√2 × 0.674 × SD). SD over the houses: net of noise; †: below 0, shown as
# 0. Heat demand: odds ratio against 120 kWh/m², at the reference house. 95%
# intervals in brackets (jackknife). Levels compare across arms only against
# the houses." The formula of the median odds ratio is on the deck's slide of
# the table (the reading guide) and in the report.
table_custom(
  cells, file.path(EXHIBITS_DIR, exhibit_path(id, "table")),
  notes = latex_text(paste(
    note_start(sample, "Model 1"), "SDs in log-odds against the heat pump.",
    "SD over the houses: net of noise; †: below 0, shown as 0. Heat demand: odds",
    "ratios at the reference house; the last two columns invert those below 1. 95%",
    "intervals (jackknife). Levels compare across groups only against the houses."
  )),
  col_names = c("", "SD of the taste", "Median odds ratio", "SD over the houses",
                "70 kWh/m²", "200 kWh/m²", "70 kWh/m²", "200 kWh/m²") %>%
    # 14: "200 kWh/m²", 13 characters in LaTeX, on one line
    multiline_header(width = 14),
  header = spread_header,
  panels = panels
)
exhibits <- bind_rows(exhibits, exhibit_row(
  "heterogeneity", id, "table",
  "The spread of the tastes and of the houses, with the heat demand", "appendix"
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

# 5. The median odds ratio against the steps of the heat demand ----------------
# fig_mor_heat_demand (main; Max, 2026-12-10, after his look at the deck of the
# run on 5,000 draws: "comparing the MOR with the attribute 200kWh house since
# both are on the odds scale"). Per option against the heat pump, three odds
# ratios: the experts' median odds ratio (MOR, as in tab_spread), of two experts
# drawn at random at the same house, the one who favours the option more over
# the other; and the odds ratios of two changes of the house, as one expert sees
# them: the reference house at 200 kWh/m² in place of 120 kWh/m² (or_demand_200,
# as in tab_spread), and at 120 kWh/m² in place of 70 kWh/m² (the inverse of
# or_demand_70 in tab_spread, and so of its interval). The second step since
# 2026-12-28 (Max, on Claude's recommendation), as which of the two is the larger
# differs between the options. Both steps in every row, rather than the largest
# change of the house per row, so that a mark means the same in every row and
# none is picked for its size. The MOR is at least 1 by construction; the house's
# ratios have a direction, below 1 where the higher heat demand moves the expert
# towards the heat pump. The
# numbers are odds ratios, not their logs; only the axis is logarithmic, so that
# a ratio of 1/2 lies as far from 1 as one of 2 and the two compare as distances
# from 1 ("logarithmic axis" since 2026-12-10, as "log scale" read as though the
# numbers were logs: Claude's proposal after Max's question, agreed by Max on
# 2026-12-10).
# Below them, a second row of panels (Max, 2026-12-28, his idea for the paper's
# section 5.2, on Claude's recommendation): the MOR over the odds ratio of each
# step, the latter inverted where it is below 1 (mor_over_demand_200 and
# mor_over_demand_70 of spread_measures(), the last two columns of tab_spread),
# each with its interval from the same draws, and a line at 1. The intervals of
# the upper panels do not answer this: two of them can overlap although the
# ratios differ, and a step below 1 lies on the other side of 1, so that its
# interval can lie apart from the MOR's at the same distance from 1. Above 1, two
# experts at the same house differ more than the step moves one expert's odds.
# Until 2026-12-10 this section drew
# fig_spread_yardstick: every change of the reference house as a point, against
# a band from 1 over the MOR to the MOR, in a panel per option and arm.
# The short names of the options, for the correlations below
outcome_levels <- unname(OUTCOME_LABELS_SHORT[all_technologies])
mor_series <- c(mor = "Two experts at the same house: median odds ratio",
                or_demand_200 = "One expert, the house at 200 against 120 kWh/m²",
                or_demand_70 = "One expert, the house at 120 against 70 kWh/m²")
mor_points <- measures %>%
  filter(model == "house", technology_2 == REFERENCE_OPTION,
         measure %in% names(mor_series)) %>%
  # The ratio of 70 against 120 kWh/m² turned round, into that of 120 against 70:
  # the lower end of its interval is the inverse of the upper one
  mutate(turned = measure == "or_demand_70",
         ratio = if_else(turned, 1 / estimate, estimate),
         ratio_low = if_else(turned, 1 / ci_high, ci_low),
         ratio_high = if_else(turned, 1 / ci_low, ci_high),
         option_label = factor(label_of(technology_1, OUTCOME_LABELS, "outcome"),
                               levels = technology_levels),
         arm_label = factor(label_of(arm, ARM_LABELS, "arm"), levels = arm_levels),
         series = factor(unname(mor_series[measure]), levels = unname(mor_series)))
# The lower panels: the median odds ratio over each step's odds ratio
gap_series <- c(mor_over_demand_200 = "Over the step from 120 to 200 kWh/m²",
                mor_over_demand_70 = "Over the step from 70 to 120 kWh/m²")
gap_points <- measures %>%
  filter(model == "house", technology_2 == REFERENCE_OPTION,
         measure %in% names(gap_series)) %>%
  mutate(option_label = factor(label_of(technology_1, OUTCOME_LABELS, "outcome"),
                               levels = technology_levels),
         arm_label = factor(label_of(arm, ARM_LABELS, "arm"), levels = arm_levels),
         series = factor(unname(gap_series[measure]), levels = unname(gap_series)))
# Every option of an arm has its three marks above and its two below, or a
# comparison is missing unseen
marks_per_option <- bind_rows(mor_points, gap_points) %>%
  count(arm, technology_1)
n_marks <- length(mor_series) + length(gap_series)
if (nrow(marks_per_option) != sum(lengths(technologies)) ||
    any(marks_per_option$n != n_marks)) {
  stop("fig_mor_heat_demand: an option lacks one of its ", n_marks, " marks")
}
# The experts in blue; the two steps of the house in one grey, the second hollow
mor_colours <- c(COLOUR_BAR, COLOUR_INK, COLOUR_INK)
names(mor_colours) <- mor_series
mor_fills <- c(COLOUR_BAR, COLOUR_INK, "white")
names(mor_fills) <- mor_series
# A step has the same shape, grey and fill in the lower panels
gap_fills <- c(COLOUR_INK, "white")
names(gap_fills) <- gap_series
# The ticks of the axis at 1, 2 and 5 times each power of 10, the same either
# side of 1 (0.5 and 2, 0.2 and 5); ggplot2 shows those within the figure's range
odds_breaks <- c(0.01, 0.02, 0.05, 0.1, 0.2, 0.5, 1, 2, 5, 10, 20, 50, 100)
odds_labels <- c("0.01", "0.02", "0.05", "0.1", "0.2", "0.5", "1", "2", "5", "10",
                 "20", "50", "100")
# Colour, shape and fill all by the series, so that the legend is one
upper <- ggplot(mor_points, aes(x = ratio, y = option_label, colour = series)) +
  geom_vline(xintercept = 1, colour = COLOUR_INK, linewidth = 0.3) +
  geom_linerange(aes(xmin = ratio_low, xmax = ratio_high, group = series),
                 position = beside, linewidth = 0.45) +
  geom_point(aes(shape = series, fill = series, group = series), position = beside,
             size = 1.4, stroke = 0.4) +
  scale_colour_manual(values = mor_colours) +
  scale_shape_manual(values = SERIES_SHAPES[1:3]) +
  scale_fill_manual(values = mor_fills) +
  scale_y_discrete(limits = rev(technology_levels)) +
  scale_x_log10(breaks = odds_breaks, labels = odds_labels) +
  facet_wrap(~arm_label, ncol = length(ARMS)) +
  labs(x = "Odds ratio, option against the heat pump (logarithmic axis)", y = NULL,
       colour = NULL, shape = NULL, fill = NULL) +
  figure_theme +
  # The legend's entries one below the other, as each is long
  theme(legend.direction = "vertical")
lower <- ggplot(gap_points, aes(x = estimate, y = option_label)) +
  geom_vline(xintercept = 1, colour = COLOUR_INK, linewidth = 0.3) +
  geom_linerange(aes(xmin = ci_low, xmax = ci_high, group = series),
                 position = beside, linewidth = 0.45, colour = COLOUR_INK) +
  geom_point(aes(shape = series, fill = series, group = series), position = beside,
             size = 1.4, stroke = 0.4, colour = COLOUR_INK) +
  scale_shape_manual(values = SERIES_SHAPES[2:3]) +
  scale_fill_manual(values = gap_fills) +
  scale_y_discrete(limits = rev(technology_levels)) +
  scale_x_log10(breaks = odds_breaks, labels = odds_labels) +
  facet_wrap(~arm_label, ncol = length(ARMS)) +
  labs(x = "Median odds ratio over the odds ratio of the heat demand (logarithmic axis)",
       y = NULL, shape = NULL, fill = NULL) +
  figure_theme
# patchwork: one plot above the other, their panels aligned; the heights in the
# ratio of the marks per option, three above and two below
plot <- upper / lower +
  plot_layout(heights = c(length(mor_series), length(gap_series)))
id <- "fig_mor_heat_demand"
save_figure(plot, file.path(EXHIBITS_DIR, exhibit_path(id, "figure")), size = "tall")
exhibits <- bind_rows(exhibits, exhibit_row(
  "heterogeneity", id, "figure",
  "Do two experts at one house differ more than one house at two heat demands?",
  "main",
  note = paste(
    note_start(sample, "Model 1"), "Odds against the heat pump. Above: the median odds",
    "ratio of two experts at one house; one expert's odds ratios for two heat demand",
    "steps at the reference house. Below: the median odds ratio over each step's (a",
    "step below 1 inverted); above 1, experts differ more. 95% intervals (jackknife)."
  )
))

# The number of the text for the step from 70 to 120 kWh/m² (Max, 2026-12-28, on
# Claude's recommendation), which no table shows in this direction:
#   spreadDemandFromSeventy<Option><Group>     its odds ratio, 120 against 70
#                                              kWh/m², as the figure's hollow
#                                              mark; spreadDemandSeventy, of
#                                              tab_spread, is its inverse, 70
#                                              against 120
# with its interval (...Interval). The comparisons with the median odds ratio,
# spreadMorOverDemandSeventy and spreadMorOverDemandTwoHundred, are those of
# tab_spread (section 4). Since 2027-01-02, for the introduction and section 5.2,
# which set the full renovation against the differences between experts, also in
# no table or figure:
#   spreadMorOverDemandFull<Option><Group>     the median odds ratio over the odds
#                                              ratio of 200 against 70 kWh/m²
#                                              (mor_over_demand_full of
#                                              spread_measures()) at the
#                                              reference house, built in 1970;
#                                              where its interval lies below 1,
#                                              the renovation moves one expert's
#                                              odds more
step_from_70 <- mor_points %>%
  filter(turned)
for (i in seq_len(nrow(step_from_70))) {
  macro_end <- paste0(OUTCOME_MACRO_NAMES[[step_from_70$technology_1[i]]],
                      str_to_title(step_from_70$arm[i]))
  name <- paste0("spreadDemandFromSeventy", macro_end)
  numbers[name] <- fmt_num(step_from_70$ratio[i], 2)
  numbers[paste0(name, "Interval")] <- interval_text(step_from_70$ratio_low[i],
                                                     step_from_70$ratio_high[i], 2)
}
full_range <- measures %>%
  filter(model == "house", technology_2 == REFERENCE_OPTION,
         measure == "mor_over_demand_full")
if (nrow(full_range) != sum(lengths(technologies))) {
  stop("An option lacks its median odds ratio over the whole range of the heat demand")
}
for (i in seq_len(nrow(full_range))) {
  name <- paste0("spreadMorOverDemandFull",
                 OUTCOME_MACRO_NAMES[[full_range$technology_1[i]]],
                 str_to_title(full_range$arm[i]))
  numbers[name] <- fmt_num(full_range$estimate[i], 2)
  numbers[paste0(name, "Interval")] <- interval_text(full_range$ci_low[i],
                                                     full_range$ci_high[i], 2)
}

# 6. The shares of the options with the median taste ---------------------------
# Max, 2026-12-07: the heat pump's share if every expert had the median taste,
# with its caveats; the definition, Model 1 over the houses of the design, is
# Claude's proposal, open (decisions of 3 December, 26.6). Max, 2026-12-09: the
# same at the reference house, next to it (comment on the econometrics report).
# fig_median_taste (main) and tab_median_taste (backup). What the note of the
# table said until 2026-12-09: per option, its share of the recommendations as
# Model 1 predicts it, over the 128 houses of the design, each with equal
# weight, and at the reference house alone. Averaged over the tastes: over the
# distribution of the experts' tastes that the model estimates, normal with the
# estimated covariance matrix, over N_DRAWS_PREDICTION Halton draws of the
# tastes, the same in every draw of the coefficients. With the median taste:
# every expert has the median of each taste, which is its mean, as the tastes
# are normal. Each answer keeps the noise of the logit, so that experts with the
# same taste still differ at the same house. Difference: the share with the
# median taste less the share averaged over the tastes, in percentage points. A
# thought experiment of the model, not a forecast: the median is that of the
# normal distribution the model assumes; the taste holds everything about an
# expert that moves the advice, the characteristics included; and the houses
# are those of the design, not the building stock. The reference house is one
# of them, and its shares can lie far from those over the houses, so a
# difference between the two blocks mixes how widely the tastes spread with
# which house is chosen. At the reference house the share averaged over the
# tastes is the probability at the reference vignette of the table of the
# effects of the house.
# The figure: per option and arm, the share averaged over the tastes (hollow)
# and the share with the median taste (filled), joined by a line, each with its
# 95% interval as a light band behind it
median_measures <- tribble(
  ~measure,                  ~where,      ~taste,
  "share_average",           "houses",    "average",
  "share_median",            "houses",    "median",
  "share_average_reference", "reference", "average",
  "share_median_reference",  "reference", "median"
)
where_labels <- c(houses = "Over the 128 houses", reference = "At the reference house")
median_points <- measures %>%
  filter(model == "house", technology_2 == REFERENCE_OPTION,
         measure %in% median_measures$measure) %>%
  left_join(median_measures, by = "measure", relationship = "many-to-one") %>%
  mutate(estimate = 100 * estimate,
         ci_low = 100 * ci_low,
         ci_high = 100 * ci_high,
         option_label = factor(label_of(technology_1, OUTCOME_LABELS, "outcome"),
                               levels = option_levels),
         arm_label = factor(label_of(arm, ARM_LABELS, "arm"), levels = arm_levels),
         where_label = factor(unname(where_labels[where]), levels = unname(where_labels)),
         fill_key = if_else(taste == "average", "none", as.character(arm_label)))
# The line from one share to the other: one row per arm, option and block
median_lines <- median_points %>%
  select(arm_label, option_label, where_label, taste, estimate) %>%
  pivot_wider(names_from = taste, values_from = estimate)
plot <- ggplot(median_points, aes(y = option_label, group = arm_label)) +
  geom_linerange(aes(xmin = ci_low, xmax = ci_high, colour = arm_label),
                 position = beside, linewidth = 2.4, alpha = 0.25, show.legend = FALSE) +
  geom_linerange(data = median_lines,
                 aes(xmin = pmin(average, median), xmax = pmax(average, median),
                     colour = arm_label),
                 position = beside, linewidth = 0.6) +
  geom_point(aes(x = estimate, shape = arm_label, fill = fill_key), position = beside,
             colour = COLOUR_INK, size = 1.4, stroke = 0.35) +
  scale_colour_manual(values = ARM_COLOURS[arm_levels], limits = arm_levels) +
  scale_shape_manual(values = SERIES_SHAPES[1:2], limits = arm_levels) +
  scale_fill_manual(values = c(ARM_COLOURS[arm_levels], none = "white"), guide = "none") +
  scale_y_discrete(limits = rev(option_levels)) +
  scale_x_continuous(limits = c(0, NA), expand = expansion(mult = c(0, 0.04))) +
  facet_wrap(~where_label, ncol = 2) +
  guides(shape = guide_legend(override.aes = list(fill = unname(ARM_COLOURS[arm_levels])))) +
  labs(x = "Share of the recommendations (%)", y = NULL, colour = NULL, shape = NULL) +
  figure_theme
id <- "fig_median_taste"
save_figure(plot, file.path(EXHIBITS_DIR, exhibit_path(id, "figure")), size = "full")
exhibits <- bind_rows(exhibits, exhibit_row(
  "heterogeneity", id, "figure",
  "Which share would each option have if every expert had the median taste?",
  "main",
  note = paste(
    note_start(sample, "Model 1"), "Each option's share, over the 128 houses and",
    "at the reference house: hollow, averaged over the experts' tastes; filled,",
    "every taste at its median. Bands: 95% intervals (jackknife). A thought",
    "experiment of the model, not a forecast.", ARMS_NOT_RANDOM_SENTENCE
  )
))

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
    note_start(sample, "Model 1"), "Each option's share: over the 128 houses and",
    "at the reference house, averaged over the experts' tastes and with every",
    "taste at its median. 95% intervals in brackets (jackknife). A thought",
    "experiment of the model, not a forecast.", ARMS_NOT_RANDOM_SENTENCE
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
  "The shares of the options with the median taste", "appendix"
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

# 7. Every pair of options -----------------------------------------------------
# What the note said until 2026-12-09: per pair of options, SD, the standard
# deviation over the experts of their taste for the first option against the
# second, from the variance of the difference of the two random constants,
# which does not depend on which option is the reference; median odds ratio,
# exp(√2 × 0.674 × SD), as in the table of the spread. The pairs with the heat
# pump repeat that table.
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
    note_start(sample, "Model 1"), "Per pair of options, the taste for the first",
    "against the second: SD in log-odds, and its median odds ratio,",
    "exp(√2 × 0.674 × SD). The pairs with the heat pump repeat the table of the",
    "spread. 95% intervals in brackets (jackknife).", ARMS_NOT_RANDOM_SENTENCE
  )),
  col_names = c("", rep(c("SD", "Median odds ratio"), length(ARMS))),
  header = c(" " = 1, arm_header)
)
exhibits <- bind_rows(exhibits, exhibit_row(
  "heterogeneity", id, "table",
  "How much do the experts differ between any two options?", "appendix"
))

# 8. The correlations of the tastes --------------------------------------------
# fig_correlations and tab_correlations (both in the backup). What the note
# said until 2026-12-09: the correlation over the experts of their tastes for
# two options, each against the heat pump: positive where the experts who
# favour one option over the heat pump also favour the other. Unlike the pairs,
# the correlations depend on the heat pump being the reference.
# The figure: per arm, the lower triangle of the options other than the heat
# pump, the option earlier in the order of the tables in the columns; the
# numbers in the tiles, their intervals in the table. The text is white on the
# darker tiles.
correlation_tiles <- measures %>%
  filter(model == "house", measure == "correlation") %>%
  mutate(position_1 = match(technology_1, all_technologies),
         position_2 = match(technology_2, all_technologies),
         column_option = if_else(position_1 < position_2, technology_1, technology_2),
         row_option = if_else(position_1 < position_2, technology_2, technology_1),
         column_label = factor(label_of(column_option, OUTCOME_LABELS_SHORT, "outcome"),
                               levels = outcome_levels),
         row_label = factor(label_of(row_option, OUTCOME_LABELS_SHORT, "outcome"),
                            levels = rev(outcome_levels)),
         arm_label = factor(label_of(arm, ARM_LABELS, "arm"), levels = arm_levels),
         # formatC(): two decimals; sub(): a minus sign in place of the hyphen
         text = sub("^-", "−", formatC(estimate, format = "f", digits = 2)),
         text_shade = if_else(abs(estimate) > 0.6, "dark", "light"))
# geom_tile(): one square per pair; scale_fill_gradient2(): from blue at -1
# through white at 0 to red at 1; scales = "free": each arm only its options
plot <- ggplot(correlation_tiles, aes(x = column_label, y = row_label)) +
  geom_tile(aes(fill = estimate), colour = "white", linewidth = 0.6) +
  geom_text(aes(label = text, colour = text_shade), size = text_size) +
  scale_fill_gradient2(low = DIVERGING_LOW, mid = "white", high = DIVERGING_HIGH,
                       midpoint = 0, limits = c(-1, 1), name = "Correlation") +
  scale_colour_manual(values = c(dark = "white", light = COLOUR_INK), guide = "none") +
  facet_wrap(~arm_label, ncol = length(ARMS), scales = "free") +
  labs(x = NULL, y = NULL) +
  theme(panel.grid = element_blank(),
        axis.line = element_blank(),
        axis.ticks = element_blank(),
        axis.text = element_text(size = figure_font_size - 2),
        strip.text = element_text(size = figure_font_size - 1),
        legend.position = "right",
        legend.title = element_text(size = figure_font_size - 1),
        legend.key.height = unit(14, "pt"),
        legend.key.width = unit(6, "pt"))
id <- "fig_correlations"
save_figure(plot, file.path(EXHIBITS_DIR, exhibit_path(id, "figure")), size = "full")
correlation_sentence <- paste(
  "The correlation over the experts of their tastes for two options, each",
  "against the heat pump: positive where the experts who favour one over the",
  "heat pump also favour the other."
)
exhibits <- bind_rows(exhibits, exhibit_row(
  "heterogeneity", id, "figure", "Which tastes go together?", "appendix",
  note = paste(
    note_start(sample, "Model 1"), correlation_sentence, "Intervals in the table.",
    short_columns_note(all_technologies), ARMS_NOT_RANDOM_SENTENCE
  )
))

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
    note_start(sample, "Model 1"), correlation_sentence,
    "95% intervals in brackets (jackknife).", ARMS_NOT_RANDOM_SENTENCE
  )),
  col_names = c("", multiline_header(ARM_LABELS[ARMS], width = 22))
)
exhibits <- bind_rows(exhibits, exhibit_row(
  "heterogeneity", id, "table", "The correlations of the tastes, with intervals",
  "appendix"
))

# 9. The split of the latent variance ------------------------------------------
# fig_variance_shares and tab_variance_shares (both in the backup). What the
# note of the table said until 2026-12-09: per option, against the heat pump:
# the variance of the latent log-odds over the houses of the design and the
# experts, split into the house's part (its variance over the 128 houses, less
# the noise of the estimated coefficients, as in the table of the spread; †:
# below 0), the expert's (the variance of the random constant) and the noise of
# one answer, π²/3 in a logit (McKelvey and Zavoina 1975). The noise also holds
# every stable reaction of an expert to a particular house, which six different
# houses per expert cannot tell apart, and its size rests on the logit's
# normalisation, so the split is an accounting of the model, not a finding of
# its own. Intraclass correlation: the expert's variance over the expert's and
# the noise's, the correlation of two latent answers of one expert at the same
# house.
# The figure: per arm, a bar per option, the house's part first. A house's
# corrected variance below 0 is shown as 0 and marked †, the other two parts
# then as shares of their sum, so that the bar ends at 100%; the table shows
# the shares as estimated. The share in each part where it is at least 8%.
variance_parts <- c(share_house = "The house", share_expert = "The expert",
                    share_noise = "The noise")
variance_bars <- measures %>%
  filter(model == "house", technology_2 == REFERENCE_OPTION,
         measure %in% names(variance_parts)) %>%
  select(arm, technology_1, measure, estimate) %>%
  pivot_wider(names_from = measure, values_from = estimate) %>%
  mutate(below_zero = share_house < 0,
         rest = if_else(below_zero, share_expert + share_noise, 1),
         share_house = pmax(share_house, 0),
         share_expert = share_expert / rest,
         share_noise = share_noise / rest)
daggers <- variance_bars %>%
  filter(below_zero) %>%
  mutate(option_label = factor(label_of(technology_1, OUTCOME_LABELS, "outcome"),
                               levels = technology_levels),
         arm_label = factor(label_of(arm, ARM_LABELS, "arm"), levels = arm_levels))
variance_bars <- variance_bars %>%
  # pivot_longer(): one row per part
  pivot_longer(cols = all_of(names(variance_parts)), names_to = "measure",
               values_to = "share") %>%
  mutate(percent = 100 * share,
         option_label = factor(label_of(technology_1, OUTCOME_LABELS, "outcome"),
                               levels = technology_levels),
         arm_label = factor(label_of(arm, ARM_LABELS, "arm"), levels = arm_levels),
         part = factor(unname(variance_parts[measure]), levels = unname(variance_parts)),
         text = if_else(percent >= 8, formatC(percent, format = "f", digits = 0), ""))
# geom_col(): the bars, the parts stacked along x; position_stack(reverse =
# TRUE): the first part, the house, at 0; vjust = 0.5: the text in the middle
# of its part
plot <- ggplot(variance_bars, aes(x = percent, y = option_label)) +
  geom_col(aes(fill = part), width = 0.7, position = position_stack(reverse = TRUE)) +
  geom_text(aes(label = text, colour = part, group = part), size = text_size,
            position = position_stack(vjust = 0.5, reverse = TRUE), show.legend = FALSE) +
  # The mark of a house's part below 0, white at the start of the bar
  geom_text(data = daggers, aes(x = 0, y = option_label), label = "†",
            hjust = -0.6, colour = "white", size = text_size) +
  scale_fill_manual(values = VARIANCE_PART_COLOURS) +
  scale_colour_manual(values = c("The house" = "white", "The expert" = "white",
                                 "The noise" = COLOUR_INK)) +
  scale_y_discrete(limits = rev(technology_levels)) +
  # oob_keep: a part that ends a rounding error above 100 is drawn, where the
  # default of the limits dropped it, so that the noise of some bars was blank
  # (Max, 2026-12-10)
  scale_x_continuous(limits = c(0, 100), oob = oob_keep,
                     expand = expansion(mult = c(0.02, 0.01))) +
  facet_wrap(~arm_label, ncol = length(ARMS)) +
  labs(x = "Share of the latent variance (%)", y = NULL, fill = NULL) +
  figure_theme +
  # Space between the panels, so that the 100 of the first and the 0 of the
  # second do not run into each other
  theme(panel.spacing.x = unit(14, "pt"))
id <- "fig_variance_shares"
save_figure(plot, file.path(EXHIBITS_DIR, exhibit_path(id, "figure")), size = "full")
dagger_sentence <- ""
if (nrow(daggers) > 0) {
  dagger_sentence <- "†: the house's part below 0, shown as 0, the other two scaled to 100%."
}
exhibits <- bind_rows(exhibits, exhibit_row(
  "heterogeneity", id, "figure",
  "The split of the latent variance: the house, the expert and the noise",
  "appendix",
  note = paste(
    note_start(sample, "Model 1"), "Per option against the heat pump: the shares",
    "of the house (net of noise), the expert and the logit's noise, π²/3, in the",
    "latent variance. An accounting of the model, not a finding of its own.",
    dagger_sentence, "Intervals in the table."
  )
))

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
    note_start(sample, "Model 1"), "Per option against the heat pump: the shares",
    "of the house (net of noise; †: below 0), the expert and the logit's noise,",
    "π²/3, in the latent variance. Intraclass correlation: the expert's variance",
    "over the expert's and the noise's. 95% intervals in brackets (jackknife). An",
    "accounting of the model."
  )),
  col_names = c("", "House", "Expert", "Noise", "Intraclass correlation") %>%
    multiline_header(width = 12),
  header = c(" " = 1, "Share of the latent variance" = 3, " " = 1),
  panels = panels
)
exhibits <- bind_rows(exhibits, exhibit_row(
  "heterogeneity", id, "table",
  "The split of the latent variance, with intervals", "appendix"
))

# 10. The list of exhibits and the numbers --------------------------------------
register_exhibits(exhibits, SCRIPT_NAME)
register_numbers(numbers, SCRIPT_NAME)
message(SCRIPT_NAME, ": done; the measures in ", file.path(RESULTS_DIR, "spread.rds"))
