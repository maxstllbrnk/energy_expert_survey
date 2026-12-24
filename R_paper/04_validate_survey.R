################################################################################
# 04_validate_survey.R — the appendix on the survey: the mailings and the
#                        response, where those who started left, the sample
#                        against break-offs, durations, the checks of the draw of
#                        the vignettes, the position of a vignette, the
#                        availability of the characteristics, the cleaning of the
#                        professions and the prices, the heat pump by state, the
#                        expected prices (also by state), the barriers and the
#                        customers' criteria
# Inputs : CLEAN_DATA_DIR/experts.rds, vignettes.rds, sample.rds, answers.rds,
#          reference_values.rds; REPORT_DIR/price_rule.rds; the sampling frame
#          (load_frame()) and the dispatch log (load_versand())
# Outputs: EXHIBITS_DIR/tables/tab_response_mailings.tex, tab_completers.tex,
#          tab_completers_vignettes.tex, tab_duration.tex, tab_draw.tex,
#          tab_draw_balance.tex, tab_availability.tex, tab_model_terms.tex,
#          tab_cleaning_professions.tex, tab_cleaning_prices.tex;
#          figures/fig_first_vignette.pdf, fig_survival.pdf,
#          fig_vignette_time.pdf, fig_draw.pdf, fig_position.pdf,
#          fig_price_expectations.pdf, fig_barriers.pdf,
#          fig_customer_criteria.pdf; maps/map_response.pdf, map_heat_pump.pdf,
#          map_heat_pump_weighted.pdf, map_heat_pump_revenue.pdf,
#          map_expectation_fall.pdf, map_expectation_no_change.pdf,
#          map_expectation_small_rise.pdf, map_expectation_large_rise.pdf; the
#          list of exhibits;
#          numbers.tex (the numbers of the text from these exhibits)
# Checks : an answer that no row of a table knows stops; the professions add up
#          to the persons; a 0/1 term of the balance test that only one expert
#          has, or lacks, stops if it was asked before the vignettes, and is left
#          out of the test on all characteristics and named in its note
#          otherwise; the F of the balance test computed by hand, on
#          which its permutations rest, equals fixest's. No minimum cell (Max,
#          2026-11-24 and 2026-12-04, project profile)
################################################################################
# Every exhibit goes to the appendix. Those on how experts got into the sample
# (the response, where they left, the sample against break-offs, the draw of the
# vignettes and who stopped at a house) read everyone who started (experts.rds,
# vignettes.rds) and say so in their notes, but the sample's side of the
# comparison with the break-offs, which reads sample.rds and answers.rds (since
# 2026-12-21); the others describe the sample of the paper (sample.rds,
# answers.rds). Both arms and the three professions stand side
# by side in one exhibit (plan of the paper, section 5.1). Ported from the
# sections of the summary statistics (R/summary_statistics/), 2026-12-04; the
# barriers and the customers' criteria by profession, as figures (Max,
# 2026-12-03). The twelve mailings are what the code calls waves (Max,
# 2026-12-03). The arms are the "DH-available group" and the "no-DH group" in
# every exhibit (Max, 2026-12-20).
# Max, 2026-12-09 (ToDos/exhibits_plan_261209.md, Q3 (a)): a note holds at most
# NOTE_MAX_WORDS words. A note that was cut keeps its old text in a comment beside
# it, or points to the comments of its section, which say the same; the
# definitions are also on the deck's reading slides (docs/exhibit_guide.csv) and
# in the econometrics report.

source(file.path("R_paper", "setup.R"))
SCRIPT_NAME <- "04_validate_survey.R"

# 1. Data ----------------------------------------------------------------------
experts <- readRDS(file.path(CLEAN_DATA_DIR, "experts.rds"))
vignettes <- readRDS(file.path(CLEAN_DATA_DIR, "vignettes.rds"))
sample <- readRDS(file.path(CLEAN_DATA_DIR, "sample.rds"))
answers <- readRDS(file.path(CLEAN_DATA_DIR, "answers.rds"))
reference_values <- readRDS(file.path(CLEAN_DATA_DIR, "reference_values.rds"))
price_rule_file <- file.path(REPORT_DIR, "price_rule.rds")
if (!file.exists(price_rule_file)) {
  stop("No rule of the prices: run R_paper/01_clean_data.R again (", price_rule_file,
       ")")
}
price_rule <- readRDS(price_rule_file)
frame <- load_frame()
dispatch <- load_versand()
check_unique(experts, "resp_uid")
check_unique(vignettes, c("resp_uid", "vig_num"))
check_unique(sample, "resp_uid")
check_unique(answers, c("resp_uid", "vig_num"))
stopifnot(all(sample$resp_uid %in% experts$resp_uid),
          all(answers$resp_uid %in% sample$resp_uid))

experts <- experts %>%
  mutate(profession = as.character(expert_group),
         arm = as.character(arm))
sample <- sample %>%
  mutate(profession = as.character(expert_group),
         arm = as.character(arm))
answered <- answers %>%
  mutate(arm_label = factor(ARM_LABELS[arm], levels = ARM_LABELS),
         profession = as.character(expert_group),
         technology = label_of(vig_rec, TECHNOLOGY_LABELS, "recommendation"))
started_sentence <- paste0(
  "Everyone who started: ", fmt_int(nrow(experts)), " persons, ",
  fmt_int(sum(experts$is_complete)), " completed."
)
groups <- c(ALL_EXPERTS, EXPERT_GROUPS)
design_attributes <- unique(DESIGN_LEVELS$attribute)
# The segments of stacked bars in the order of the colours, which keeps
# neighbours apart. intersect(): what is in both, in the order of the first.
technology_order <- intersect(names(TECHNOLOGY_COLOURS), TECHNOLOGY_LABELS)
label_size <- (figure_font_size - 2) / .pt
exhibits <- tibble()
# The numbers of the text that come from the exhibits of this script (Max,
# 2026-12-20, paper/exhibit_changes.md C)
numbers <- character(0)

#' The F test that every coefficient of `columns` is 0, with fixest's variance
#' (clustered by expert) and G - 1 degrees of freedom of the denominator. As
#' joint_test() of R/functions/answer_measures.R.
#'
#' @param model   a fixest model
#' @param columns the coefficients to test; those the model dropped are left out
#' @return list: f, df1, df2, p
joint_test <- function(model, columns) {
  tested <- intersect(columns, names(coef(model)))
  theta <- coef(model)[tested]
  V <- vcov(model)[tested, tested, drop = FALSE]
  # solve(): the inverse of the covariance of the coefficients
  wald <- as.numeric(t(theta) %*% solve(V) %*% theta)
  # degrees_freedom(, "t"): fixest's degrees of freedom of the t test, G - 1
  # with standard errors clustered in one dimension
  df2 <- fixest::degrees_freedom(model, "t")
  f <- wald / length(tested)
  # pf(): the probability of a larger value of the F distribution
  list(f = f, df1 = length(tested), df2 = df2,
       p = pf(f, length(tested), df2, lower.tail = FALSE))
}

# 2. The mailings --------------------------------------------------------------
# Twelve mailings, the first two the soft launch, each to one target group
# (persons or firms), so that its rates need no answer to Q2. Rates per
# invitation of the dispatch log, as the frame does not say who was invited in
# which mailing.
dispatch <- dispatch %>%
  select(wave, first_sent, invitations, n_partly_sent)
mailing_counts <- experts %>%
  group_by(wave, target_group, is_softlaunch) %>%
  summarise(started = n(), completed = sum(is_complete)) %>%
  ungroup() %>%
  left_join(dispatch, by = "wave", relationship = "many-to-one") %>%
  arrange(desc(is_softlaunch), first_sent, wave) %>%
  mutate(mailing = row_number())
# A mailing has one target group
check_unique(mailing_counts, "wave")
n_mailings_without_log <- sum(is.na(mailing_counts$invitations))
if (n_mailings_without_log > 0) {
  message(n_mailings_without_log, " of ", nrow(mailing_counts),
          " mailings are not in the dispatch log")
}
# format(): the date as text. The rates first, while the counts are numbers.
mailing_cells <- mailing_counts %>%
  mutate(rate_started = started / invitations,
         rate_completed = completed / invitations) %>%
  transmute(mailing = as.character(mailing),
            target_group = label_of(target_group, TARGET_GROUP_LABELS, "target group"),
            first_sent = if_else(is.na(first_sent), "--", format(first_sent, "%Y-%m-%d")),
            invitations = fmt_int(invitations),
            started = fmt_int(started),
            completed = fmt_int(completed),
            rate_started = fmt_pct(rate_started),
            rate_completed = fmt_pct(rate_completed))
target_totals <- mailing_counts %>%
  group_by(target_group) %>%
  summarise(invitations = sum(invitations),
            started = sum(started),
            completed = sum(completed)) %>%
  ungroup()
# All mailings from the log itself: a mailing without anyone who started counts
# among the invitations
total_cells <- bind_rows(
  target_totals %>%
    transmute(mailing = label_of(target_group, TARGET_GROUP_LABELS, "target group"),
              invitations, started, completed),
  tibble(mailing = "All mailings", invitations = sum(dispatch$invitations),
         started = nrow(experts), completed = sum(experts$is_complete))
) %>%
  mutate(rate_started = started / invitations,
         rate_completed = completed / invitations) %>%
  transmute(mailing, target_group = "", first_sent = "",
            invitations = fmt_int(invitations),
            started = fmt_int(started),
            completed = fmt_int(completed),
            rate_started = fmt_pct(rate_started),
            rate_completed = fmt_pct(rate_completed))
# The rows of the frame, minus those without an address, minus those that repeat
# an address, are the persons on the lists, so the panel adds up
check_cells <- tibble(
  mailing = c("Invitations in the dispatch log", "Rows of the sampling frame",
              "Rows without an e-mail address (left out)",
              "Rows that repeat the address of another row (counted once)",
              "Persons on the lists (one row per e-mail address)",
              "Addresses on more than one list (counted on the first)"),
  target_group = "", first_sent = "",
  invitations = fmt_int(c(sum(dispatch$invitations), attr(frame, "n_raw"),
                          attr(frame, "n_no_address"),
                          attr(frame, "n_duplicate_contacts"), nrow(frame),
                          attr(frame, "n_type_conflicts"))),
  started = "", completed = "", rate_started = "", rate_completed = ""
)
n_soft_launch <- sum(mailing_counts$is_softlaunch)
mailing_panels <- c(n_soft_launch, nrow(mailing_counts) - n_soft_launch,
                    nrow(total_cells), nrow(check_cells))
names(mailing_panels) <- c("Soft launch", "Main mailings",
                           "By target group, and all mailings",
                           "Cross-check against the dispatch log")
mailing_panels <- mailing_panels[mailing_panels > 0]
id <- "tab_response_mailings"
table_custom(
  bind_rows(mailing_cells, total_cells, check_cells) %>%
    mutate(mailing = latex_text(mailing)),
  file.path(EXHIBITS_DIR, exhibit_path(id, "table")),
  # Until 2026-12-09 the note said: "Mailings in the order they were first sent.
  # Started and completed: persons. Rates per invitation of the dispatch log, as
  # the frame does not say who was invited in which mailing, so they do not
  # compare with the rates per person of the table of the response. A mailing has
  # one target group, so its rate needs no answer to Q2. -- means a mailing that
  # is not in the log. The cross-check compares the log with the frame: a large
  # gap would mean that the frame is not what was mailed. [n] batches of the log
  # are marked as only partly sent, so its count is an upper bound. Reminders went
  # out on different days and not always to t-online addresses, so the rates of
  # the mailings differ for that reason too."
  notes = latex_text(paste(
    started_sentence, "Started, completed: persons. Rates: per invitation of the",
    "dispatch log, not per person; one target group per mailing. --: not in the",
    "log.", sum(dispatch$n_partly_sent), "batches marked as partly sent: the log's",
    "count is an upper bound. Reminders: different days, not always to t-online."
  )),
  col_names = c("Mailing", "Target group", "First sent", "Invitations", "Started",
                "Completed", "\\makecell{Started\\\\per invitation}",
                "\\makecell{Completed\\\\per invitation}"),
  align = c("l", "l", "l", "r", "r", "r", "r", "r"),
  panels = mailing_panels
)
exhibits <- bind_rows(exhibits, exhibit_row(
  "data", id, "table", "Invitations, started and completed by mailing", "appendix"
))

# 3. The response by federal state ---------------------------------------------
# Completed per invited person, by the state of the postcode on the list and of
# the answer to Q0. A person without a usable postcode carries no state, on
# either side of the fraction.
invited_by_state <- frame %>%
  filter(!is.na(bundesland)) %>%
  count(state = as.character(bundesland), name = "invited")
completed_by_state <- experts %>%
  filter(is_complete, !is.na(bundesland)) %>%
  count(state = as.character(bundesland), name = "completed")
# Stops on a state without a label, which would drop out of the map.
# invisible(): the check only, without printing the labels.
invisible(label_of(c(invited_by_state$state, completed_by_state$state), STATE_LABELS,
                   "federal state"))
# coalesce(): the first value that is not NA, here 0 for a state without anyone
response_by_state <- tibble(state = names(STATE_LABELS)) %>%
  left_join(invited_by_state, by = "state", relationship = "one-to-one") %>%
  left_join(completed_by_state, by = "state", relationship = "one-to-one") %>%
  mutate(invited = coalesce(invited, 0L),
         completed = coalesce(completed, 0L),
         value = if_else(invited > 0, completed / invited, NA_real_),
         # no label where nobody was invited: the map shows "–" there
         label = if_else(is.na(value), NA_character_, paste0(fmt_num(100 * value, 1), "%")))
plot <- plot_state_map(response_by_state, "Completed\nper invited",
                       legend_labels = label_percent(accuracy = 0.1))
id <- "map_response"
save_figure(plot, file.path(EXHIBITS_DIR, exhibit_path(id, "map")), size = "map")
response_note <- paste0(
  "Completed questionnaires per invited person, by the federal state of the ",
  "postcode: ", fmt_int(sum(response_by_state$completed)), " of ",
  fmt_int(sum(response_by_state$invited)), " invited with a usable postcode; ",
  fmt_int(sum(is.na(frame$bundesland))), " invited and ",
  fmt_int(sum(experts$is_complete & is.na(experts$bundesland))),
  " who completed have none."
)
if (any(is.na(response_by_state$value))) {
  response_note <- paste(response_note, "Grey and ``–'': nobody invited.")
}
exhibits <- bind_rows(exhibits, exhibit_row(
  "data", id, "map", "Where did the invited respond?", "appendix",
  note = response_note
))

# 4. Where those who started left ----------------------------------------------
# A person left on the page after the last question they answered
# (last_question_position, the last question whose page has a response time,
# step 06); a completer counts for every question, whichever page came last for
# them. A profession comes from Q2, so its line starts there.
section_starts <- QUESTIONNAIRE %>%
  group_by(section) %>%
  summarise(position = min(position)) %>%
  pull(position)
q2_position <- QUESTIONNAIRE$position[QUESTIONNAIRE$item == "time_firm_cat"]
survival <- tibble()
for (line in groups) {
  line_experts <- experts
  positions <- c(0, QUESTIONNAIRE$position)
  if (line != ALL_EXPERTS) {
    line_experts <- experts %>%
      filter(profession %in% line)
    positions <- positions[positions >= q2_position]
  }
  furthest <- if_else(line_experts$is_complete, nrow(QUESTIONNAIRE),
                      as.integer(line_experts$last_question_position))
  for (position in positions) {
    survival <- bind_rows(survival, tibble(
      line = line, position = position, share = mean(furthest >= position)
    ))
  }
}
survival <- survival %>%
  mutate(line = factor(line, levels = groups))
# The short name of a question on the axis: its number; V, T and R with the
# number of a vignette or a decision. str_detect(): whether the pattern occurs;
# word(): a word of the text; str_sub(): the last character.
question_codes <- case_when(
  str_detect(QUESTIONNAIRE$label, "^Q[0-9]") ~ word(QUESTIONNAIRE$label, 1),
  str_detect(QUESTIONNAIRE$label, "^Vignette") ~ paste0("V", word(QUESTIONNAIRE$label, 2)),
  str_detect(QUESTIONNAIRE$label, "^Cost") ~ "Cost",
  str_detect(QUESTIONNAIRE$label, "^Time") ~ paste0("T", str_sub(QUESTIONNAIRE$label, -1)),
  str_detect(QUESTIONNAIRE$label, "^Risk") ~ paste0("R", str_sub(QUESTIONNAIRE$label, -1)),
  QUESTIONNAIRE$label == "Feedback" ~ "FB"
)
plot <- ggplot(survival, aes(x = position, y = share, colour = line, linetype = line)) +
  # Where a section of the questionnaire starts
  geom_vline(xintercept = section_starts - 0.5, colour = COLOUR_GRID, linewidth = 0.3) +
  geom_step(linewidth = 0.5) +
  scale_colour_manual(values = GROUP_COLOURS[groups]) +
  scale_linetype_manual(values = GROUP_LINETYPES[groups]) +
  scale_x_continuous(breaks = c(0, QUESTIONNAIRE$position),
                     labels = c("Start", question_codes),
                     expand = expansion(add = 0.6)) +
  scale_y_continuous(labels = label_percent(accuracy = 1), limits = c(0, 1)) +
  labs(x = NULL, y = "Share of those who started", colour = NULL, linetype = NULL) +
  theme(axis.text.x = element_text(angle = 90, vjust = 0.5, hjust = 1,
                                   size = figure_font_size - 3),
        panel.grid.major.x = element_blank())
id <- "fig_survival"
save_figure(plot, file.path(EXHIBITS_DIR, exhibit_path(id, "figure")))
exhibits <- bind_rows(exhibits, exhibit_row(
  "data", id, "figure", "Where did those who started leave the questionnaire?",
  "appendix",
  # Until 2026-12-09 the note said: "Still in the survey: the last question
  # answered lies at this question or later, also if routing hid it. The last
  # question answered: the last whose page has a response time, which LimeSurvey
  # records when a page is submitted. A profession comes from Q2, so its line
  # starts there. Questions as in the questionnaire: V the vignettes, T and R the
  # decisions on time and risk, FB the feedback; grey lines separate its sections."
  note = paste(
    started_sentence, "Still in the survey: the last answered question, the last",
    "page with a response time, at this question or later, routed or not. Lines of",
    "a profession start at Q2. V: vignettes; T, R: decisions on time and risk; FB:",
    "feedback; grey lines: sections."
  )
))

# 5. The sample against break-offs ---------------------------------------------
# On what was asked before the vignettes (plan of the paper, section 8.5), among
# those who reached each question: its position at most the last question they
# answered. Break-offs never submitted the questionnaire.
# Max, 2026-12-21: the experts of the sample stand against the break-offs, here,
# in the table of the answered vignettes and in the figure of the first
# vignette, as the paper compares the break-offs with the sample. Until then the
# completers did, so a completer outside the sample (without a profession, a
# district or an answered vignette) is now in neither column. The sample side of
# the vignettes is the sample's answers (answers.rds), as in fig_position. The
# raw numbers only, without the normalised difference of the two groups (Max,
# 2026-12-14): the break-offs ended at different questions, so each row
# compares those who reached it, and a difference across rows mixes who stayed
# with what they answered.
# Max, 2026-12-20 (paper/exhibit_changes.md A3, A4, A7, A8, A10, B6): the rows
# of tab_experts that were asked up to the vignettes, with its labels and in its
# order, and the invitation; the assigned profession only, as the answers to Q2
# are in tab_cleaning_professions; the DH-available group only, not the answers
# to Q6a (tab_arm_assignment of 03 shows how one follows from the other); the
# service area in Q6's four bands, "offers none" and "other" left out as in
# tab_experts; a number's SD beside its mean. Until then the table also held
# each category ticked in Q2, the answers to Q6a, the arm in two rows and the
# six answers of Q6, with Mean and SD in columns of their own.
stopifnot(all(as.character(experts$firm_radius_recoded) %in% c(names(RADIUS_LABELS), NA)))
q6_bands <- c("bis 20 km", "bis 50 km", "bis 100 km", "bundesweit")
experts <- experts %>%
  mutate(service_area_q6 = if_else(as.character(firm_radius_recoded) %in% q6_bands,
                                   as.character(firm_radius_recoded), NA_character_),
         in_dh_group = if_else(is.na(arm), NA_real_, as.numeric(arm == "fw")))
completer_rows <- bind_rows(
  tibble(panel = "Profession (Q2)", item = "time_firm_cat", variable = "profession",
         kind = "level", level = EXPERT_GROUPS, label = EXPERT_GROUPS, digits = 1),
  tibble(panel = "The firm", item = "time_resp_is_owner", variable = "resp_is_owner",
         kind = "level", level = "Ja", label = "Owner or managing director (Q0a)",
         digits = 1),
  # The number as answered, its tails uncut, and the median, as in tab_experts
  # (Max, 2026-12-16: the actual number, not log(1 + employees))
  tibble(panel = "The firm", item = "time_firm_employees",
         variable = "firm_employees_valid", kind = c("num", "median"),
         level = NA_character_, label = c("Employees (Q3)", "Employees, median"),
         digits = 0),
  tibble(panel = "The firm", item = "time_firm_dh_in_area", variable = "in_dh_group",
         kind = "dummy", level = NA_character_, label = "DH-available group (Q6a)",
         digits = 1),
  tibble(panel = "Revenue, last fiscal year (Q4)", item = "time_firm_revenue",
         variable = "firm_revenue", kind = "level", level = names(REVENUE_LABELS),
         label = unname(REVENUE_LABELS), digits = 1),
  tibble(panel = "Service area (Q6)", item = "time_firm_radius",
         variable = "service_area_q6", kind = "level", level = q6_bands,
         label = unname(RADIUS_LABELS[q6_bands]), digits = 1),
  tibble(panel = "The district", item = "time_firm_zip", variable = "hdd", kind = "num",
         level = NA_character_, label = paste0("Heating degree days, ", HDD_YEAR),
         digits = 0),
  tibble(panel = "The invitation", item = NA_character_, variable = "is_softlaunch",
         kind = "dummy", level = NA_character_, label = "Invited in the soft launch",
         digits = 1),
  tibble(panel = "The invitation", item = NA_character_, variable = "target_group",
         kind = "level", level = names(TARGET_GROUP_LABELS),
         label = paste0("Target group of the mailing: ", TARGET_GROUP_LABELS),
         digits = 1)
)
# An answer without a row would drop out of the shares of its question. A tick
# box has one row, for "Ja".
for (variable_name in unique(completer_rows$variable[completer_rows$kind == "level"])) {
  levels_of_rows <- completer_rows$level[completer_rows$variable == variable_name]
  known <- levels_of_rows
  if (identical(levels_of_rows, "Ja")) {
    known <- c("Ja", "Nein", "Nicht Gewählt")
  }
  given <- unique(as.character(experts[[variable_name]]))
  unknown_answers <- setdiff(given[!is.na(given)], known)
  if (length(unknown_answers) > 0) {
    stop("No row of the table of completers for the answers of ", variable_name,
         ": ", paste(unknown_answers, collapse = ", "))
  }
}
in_sample <- experts$resp_uid %in% sample$resp_uid
stopifnot(all(experts$is_complete[in_sample]))
# The completers outside the sample, in neither column: the notes say how many
# (r-reviewer, 2026-12-21)
n_outside <- sum(experts$is_complete & !in_sample)
outside_text <- paste0("the other ", fmt_int(n_outside), " completers are in neither")
completer_cells <- tibble()
# The mean, share or median of each row on each side, for the numbers of the text
completer_centre <- list(sample = numeric(0), breakoffs = numeric(0))
for (k in seq_len(nrow(completer_rows))) {
  values <- experts[[completer_rows$variable[k]]]
  if (completer_rows$kind[k] == "level") {
    # NA stays NA: the share is among those who answered
    values <- as.numeric(as.character(values) == completer_rows$level[k])
  } else {
    values <- as.numeric(values)
  }
  position <- 0
  if (!is.na(completer_rows$item[k])) {
    position <- QUESTIONNAIRE$position[QUESTIONNAIRE$item == completer_rows$item[k]]
  }
  # Reached: completed, got as far as the question, or answered it, also if a
  # page should lack its response time (as step 06 does for Q20)
  has_reached <- experts$is_complete | experts$last_question_position >= position |
    !is.na(values)
  values[!has_reached] <- NA
  # Until 2026-12-21: values[experts$is_complete & !is.na(values)], the completers
  sample_values <- values[in_sample & !is.na(values)]
  breakoff_values <- values[!experts$is_complete & !is.na(values)]
  is_number <- completer_rows$kind[k] == "num"
  row_cells <- tibble(label = latex_text(completer_rows$label[k]))
  side_values <- list(sample = sample_values, breakoffs = breakoff_values)
  for (side in names(side_values)) {
    x <- side_values[[side]]
    row_cells[[paste0(side, "_n")]] <- fmt_int(length(x))
    centre <- NA_real_
    cell <- "--"
    if (length(x) > 0 && completer_rows$kind[k] == "median") {
      centre <- median(x)
      cell <- fmt_num(centre, completer_rows$digits[k])
    } else if (length(x) > 0 && is_number) {
      centre <- mean(x)
      cell <- fmt_num(centre, completer_rows$digits[k])
      if (length(x) > 1) {
        cell <- paste0(cell, " (", fmt_num(sd(x), completer_rows$digits[k]), ")")
      }
    } else if (length(x) > 0) {
      centre <- mean(x)
      cell <- fmt_pct(centre, completer_rows$digits[k])
    }
    row_cells[[paste0(side, "_mean")]] <- cell
    completer_centre[[side]][k] <- centre
  }
  completer_cells <- bind_rows(completer_cells, row_cells)
}
# Until 2026-12-21 the last row was "Persons", the completers against the
# break-offs, in a panel "Sample"; "Size" now, as "Sample" heads a column
completer_cells <- bind_rows(completer_cells, tibble(
  label = "Experts", sample_n = fmt_int(sum(in_sample)),
  sample_mean = "", breakoffs_n = fmt_int(sum(!experts$is_complete)),
  breakoffs_mean = ""
))
# rle(): the runs of equal panels, in their order, as the sizes of the panels
panel_runs <- rle(completer_rows$panel)
completer_panels <- c(setNames(panel_runs$lengths, latex_text(panel_runs$values)),
                      "Size" = 1)
id <- "tab_completers"
table_custom(
  completer_cells, file.path(EXHIBITS_DIR, exhibit_path(id, "table")),
  # Until 2026-12-09 the note said: "What was asked before the vignettes, and the
  # invitation. Completers submitted the questionnaire; break-offs never did. Only
  # those who reached a question count, by the last question they answered; N:
  # those of them who answered it. Mean, or the share among those who answered; SD
  # for a number. Normalised difference: completers minus break-offs, over the
  # root of the mean of the two variances, for a share p(1 - p); above 0.25 in
  # absolute value is a large difference (Imbens and Wooldridge 2009). -- means no
  # answers in a group, or in the last column a single answer in a group or no
  # variation. In the soft launch Q6 had no answer "nationwide"." Until
  # 2026-12-14 it said: "[started_sentence] Asked before the vignettes, and the
  # invitation. Completers submitted; break-offs never did. Only those who
  # reached a question count; N: those who answered it. Normalised difference:
  # completers minus break-offs, over the root of the mean variance; above 0.25
  # in absolute value is large. --: no answers, one answer or no variation."
  # Until 2026-12-20 it said: "[started_sentence] Asked before the vignettes, and
  # the invitation. Completers submitted; break-offs never did. Only those who
  # reached a question count; N: those who answered it. The break-offs stopped at
  # different questions, so each row compares only those who reached it. --: no
  # answers."
  # Until 2026-12-21 it said: "[started_sentence] Asked before the vignettes, and
  # the invitation; rows as in the table of the experts. Completers submitted;
  # break-offs never did. Only those who reached a question count; N: those who
  # answered it (Q6: not offers none or other). Mean (SD), median or share. --:
  # no answers."
  notes = latex_text(paste(
    # Until the review of 2026-12-20: "... N: those who answered it, so each row
    # compares only those who reached it. ..." Q6's "offers none" and "other"
    # are not counted as answers, as in tab_experts (r-reviewer)
    # Since 2026-12-21 also who is in neither column, and without "Mean (SD),
    # median or share.", which the header and the row labels say, for the length
    started_sentence, "Sample: the experts of the paper;", outside_text,
    "column; break-offs never submitted. Asked before the vignettes, and the",
    "invitation; rows as in the table of the experts. Break-offs count where they",
    "reached a question; N: those who answered it (Q6: not offers none or other).",
    "--: no answers."
  )),
  col_names = c("", "N", "Mean (SD)", "N", "Mean (SD)"),
  # Until 2026-12-21: "Completers"
  header = c(" " = 1, "Sample" = 2, "Break-offs" = 2),
  panels = completer_panels
)
exhibits <- bind_rows(exhibits, exhibit_row(
  "data", id, "table",
  # Until 2026-12-21: "Do those who completed differ from those who broke off,
  # before the vignettes?"
  "Does the sample differ from those who broke off, before the vignettes?",
  "appendix"
))
# The numbers of the text on the break-offs (Max, 2026-12-20,
# paper/exhibit_changes.md C, paragraph 4): the break-offs' shares of the
# professions, of the DH-available group and of a revenue below €100,000, and
# their median employees; and the gap in the DH-available group, in points, with
# its sign (the sample less the break-offs, below). Since 2026-12-21 the sample's side is
# 03's (shareExperts<profession>, shareDistrictGroupAll, shareRevenueLowAll,
# medianEmployeesAll), as the sample column equals 03's numbers:
# R_paper/tests/test_pipeline.R checks the rows it shares with tab_experts
# against that table, and the professions, which tab_experts has as columns,
# against the sample; until then 04 wrote the completers' side as
# share<Completers>..., which no text used.
#' The mean, share or median of the row of this variable (and level or kind)
completer_stat <- function(side, variable, level = NA, kind = NA) {
  is_row <- completer_rows$variable == variable
  if (!is.na(level)) {
    is_row <- is_row & completer_rows$level %in% level
  }
  if (!is.na(kind)) {
    is_row <- is_row & completer_rows$kind == kind
  }
  stopifnot(sum(is_row) == 1)
  completer_centre[[side]][is_row]
}
# With one decimal since 2026-12-21, as 03's shareExperts<profession> and
# shareInvited<profession>, so that the text compares like with like (r-reviewer)
for (g in EXPERT_GROUPS) {
  numbers[paste0("shareBreakoff", NUMBER_KEYS_PROFESSION[[g]])] <-
    fmt_pct(completer_stat("breakoffs", "profession", level = g), 1)
}
numbers["shareDistrictGroupBreakoff"] <-
  fmt_pct(completer_stat("breakoffs", "in_dh_group"), 0)
# One decimal, as 03's shareRevenueLow<key> since 2026-12-21 (until then none)
numbers["shareRevenueLowBreakoff"] <- fmt_pct(
  completer_stat("breakoffs", "firm_revenue", level = names(REVENUE_LABELS)[1]), 1
)
numbers["medianEmployeesBreakoff"] <-
  fmt_num(completer_stat("breakoffs", "firm_employees_valid", kind = "median"), 0)
# With its sign (r-reviewer, 2026-12-20), in the direction of the sentence that
# quotes it, ¶4 of the paper ("lower" among the break-offs): the sample less the
# break-offs (Max, 2026-12-21). Until the morning of 2026-12-21 the break-offs
# less the sample, before that less the completers.
numbers["gapBreakoffDistrict"] <- fmt_num(
  100 * (completer_stat("sample", "in_dh_group") -
           completer_stat("breakoffs", "in_dh_group")), 1
)

# The recommendations in the vignettes that each group answered, by group of
# experts (DH-available or no-DH). No test, as the answers of one expert are not
# independent.
started_answers <- vignettes %>%
  filter(!is.na(vig_rec), !is.na(vig_arm))
invisible(label_of(started_answers$vig_rec, TECHNOLOGY_LABELS, "recommendation"))
technologies <- names(TECHNOLOGY_LABELS)
# The sample's side is its answers, as in fig_recommendations and fig_position;
# the break-offs' side their answered vignettes (Max, 2026-12-21; until then the
# completers' answered vignettes, filtered by is_complete)
completion_columns <- tribble(
  ~arm_code, ~is_sample, ~column,
  "fw",      TRUE,       "fw_sample",
  "fw",      FALSE,      "fw_breakoffs",
  "nofw",    TRUE,       "nofw_sample",
  "nofw",    FALSE,      "nofw_breakoffs"
)
recommendation_cells <- tibble(label = latex_text(unname(TECHNOLOGY_LABELS)))
experts_row <- tibble(label = "Experts")
vignettes_row <- tibble(label = "Answered vignettes")
for (k in seq_len(nrow(completion_columns))) {
  if (completion_columns$is_sample[k]) {
    column_rows <- answered %>%
      filter(arm == completion_columns$arm_code[k])
  } else {
    column_rows <- started_answers %>%
      filter(vig_arm == completion_columns$arm_code[k], !is_complete)
  }
  column_cells <- rep("--", length(technologies))
  if (nrow(column_rows) > 0) {
    for (j in seq_along(technologies)) {
      column_cells[j] <- fmt_pct(mean(column_rows$vig_rec == technologies[j]))
    }
  }
  # District heating is no answer in the arm without it
  if (completion_columns$arm_code[k] == "nofw") {
    column_cells[technologies == "Fernwärme"] <- ""
  }
  column_name <- completion_columns$column[k]
  recommendation_cells[[column_name]] <- column_cells
  experts_row[[column_name]] <- fmt_int(n_distinct(column_rows$resp_uid))
  vignettes_row[[column_name]] <- fmt_int(nrow(column_rows))
}
arm_header <- c(1, 2, 2)
names(arm_header) <- c(" ", multiline_header(ARM_LABELS[ARMS], width = 30))
id <- "tab_completers_vignettes"
table_custom(
  bind_rows(recommendation_cells, experts_row, vignettes_row),
  file.path(EXHIBITS_DIR, exhibit_path(id, "table")),
  notes = latex_text(paste(
    started_sentence, "Shares of the recommendations in their answered vignettes.",
    # Until 2026-12-21 without the sentence on the sample
    "Sample: the experts of the paper;", outside_text, "column. Break-offs",
    "never submitted, so they",
    "answered fewer vignettes, the early positions only. No test: one expert's",
    # Until 2026-12-20: "... Arm: by Q6a, not randomised. ..."
    "answers are not independent. Group: by Q6a, not randomized. --: no answered",
    "vignette."
  )),
  # Until 2026-12-21: "Completers" for "Sample", and the panel "Sample" for "Size"
  col_names = c("", "Sample", "Break-offs", "Sample", "Break-offs"),
  header = arm_header,
  panels = c("Recommendation" = length(technologies), "Size" = 2)
)
exhibits <- bind_rows(exhibits, exhibit_row(
  "data", id, "table",
  # Until 2026-12-21: "Did those who broke off answer the vignettes they saw
  # differently?"
  "Did those who broke off answer the vignettes they saw differently from the sample?",
  "appendix"
))

# The first vignette alone, the first an expert saw, so that the two groups are
# compared at the same position: as the figure of the recommendations, with no
# intervals and no test (Max, 2026-12-14). An expert who left the first
# vignette blank is not in it.
# The houses were drawn at random, and an expert who started again saw the same
# vignettes, so no check of the first house is needed (Max, 2026-12-14).
# Max, 2026-12-21: the sample's bar is the sample's answers, as in fig_position,
# so its heat pump share is shareHeatPumpPosFirst<group>; until then the bar was
# all completers ("Completers", by is_complete)
side_labels <- c("Sample", "Break-offs")
first_sample <- answered %>%
  filter(vig_num == 1) %>%
  transmute(resp_uid, arm_code = arm, side = "Sample", vig_rec)
first_breakoffs <- started_answers %>%
  filter(vig_num == 1, !is_complete) %>%
  transmute(resp_uid, arm_code = as.character(vig_arm), side = "Break-offs", vig_rec)
first_answers <- bind_rows(first_sample, first_breakoffs) %>%
  transmute(resp_uid,
            panel = factor(ARM_LABELS[arm_code], levels = ARM_LABELS),
            bar = factor(side, levels = side_labels),
            segment = factor(label_of(vig_rec, TECHNOLOGY_LABELS, "recommendation"),
                             levels = technology_order))
plot <- plot_stacked_shares(stack_answers(first_answers), TECHNOLOGY_COLOURS,
                            "Share of the answers to the first vignette")
id <- "fig_first_vignette"
save_figure(plot, file.path(EXHIBITS_DIR, exhibit_path(id, "figure")))
exhibits <- bind_rows(exhibits, exhibit_row(
  "data", id, "figure",
  # Until 2026-12-21: "Did those who broke off answer the first vignette
  # differently?"
  "Did those who broke off answer the first vignette differently from the sample?",
  "appendix",
  note = paste(
    # Until 2026-12-20: "... per arm; ... District heating is no option in the
    # arm without it." Until 2026-12-21: "[started_sentence] Their answers to the
    # first vignette, per group; n: experts. Break-offs never submitted the
    # questionnaire. ..."
    started_sentence, "Answers to the first vignette, per group; n: experts.",
    "Sample: the experts of the paper;", outside_text, "bar. Break-offs never",
    "submitted the questionnaire. No test, and no intervals. District heating is",
    "no option in the no-DH group."
  )
))
# The heat pump's share of the first vignette among the break-offs, per group
# (Max, 2026-12-20, paper/exhibit_changes.md C, paragraph 13). The sample's is
# shareHeatPumpPosFirst<group> of section 8, from the same answers; until
# 2026-12-21 this wrote shareFirstHeatPumpComplete<group> for the completers.
for (group_code in ARMS) {
  first_of_side <- first_breakoffs %>%
    filter(arm_code == group_code)
  numbers[paste0("shareFirstHeatPumpBreakoff", NUMBER_KEYS_ARM[[group_code]])] <-
    fmt_pct(mean(first_of_side$vig_rec == "Wärmepumpe"), 0)
}

# 6. How long the questionnaire took -------------------------------------------
# The sample of the paper, all of whom completed. A section: the sum of the
# times of its questions (question_times()), among the experts who answered at
# least one of them.
section_names <- levels(QUESTIONNAIRE$section)
sample_vignettes <- vignettes %>%
  filter(resp_uid %in% sample$resp_uid)
section_minutes <- question_times(sample, sample_vignettes) %>%
  group_by(resp_uid, section = paste0("section_", as.integer(section))) %>%
  summarise(minutes = sum(seconds) / 60) %>%
  ungroup() %>%
  pivot_wider(names_from = section, values_from = minutes)
duration_data <- sample %>%
  select(resp_uid, interview_minutes) %>%
  left_join(section_minutes, by = "resp_uid", relationship = "one-to-one")
stopifnot(nrow(duration_data) == nrow(sample))
duration_rows <- tibble(
  panel = c("Whole questionnaire", rep("By section", length(section_names))),
  variable = c("interview_minutes", paste0("section_", seq_along(section_names))),
  kind = "num", level = NA_character_,
  label = c("Total time (LimeSurvey)", section_names), digits = 1
)
id <- "tab_duration"
is_written <- summary_table(
  duration_data, duration_rows, file.path(EXHIBITS_DIR, exhibit_path(id, "table")),
  notes = paste(
    note_start(sample), "Minutes, not trimmed: a questionnaire left open moves the",
    "mean and SD, not the quartiles. Section: the sum of its questions' times, among",
    "the experts who answered one; some sections were for some firms only.",
    cell_note()
  )
)
stopifnot(is_written)
exhibits <- bind_rows(exhibits, exhibit_row(
  "data", id, "table", "How long did the questionnaire take? (minutes)", "appendix"
))

# The median time on a vignette by its position, over the answered vignettes of
# the sample
position_times <- tibble()
for (line in groups) {
  line_answers <- answered %>%
    filter(!is.na(vig_time))
  if (line != ALL_EXPERTS) {
    line_answers <- line_answers %>%
      filter(profession == line)
  }
  for (position in seq_len(N_VIGNETTES)) {
    seconds <- line_answers$vig_time[line_answers$vig_num == position]
    if (length(seconds) > 0) {
      position_times <- bind_rows(position_times, tibble(
        line = line, position = position, seconds = median(seconds)
      ))
    }
  }
}
position_times <- position_times %>%
  mutate(line = factor(line, levels = groups))
plot <- ggplot(position_times, aes(x = position, y = seconds, colour = line,
                                   linetype = line)) +
  geom_line(linewidth = 0.5) +
  geom_point(size = 1.5) +
  scale_colour_manual(values = GROUP_COLOURS[groups]) +
  scale_linetype_manual(values = GROUP_LINETYPES[groups]) +
  scale_x_continuous(breaks = seq_len(N_VIGNETTES),
                     labels = paste("Vignette", seq_len(N_VIGNETTES))) +
  scale_y_continuous(limits = c(0, NA), expand = expansion(mult = c(0, 0.08))) +
  labs(x = NULL, y = "Median time (seconds)", colour = NULL, linetype = NULL) +
  theme(panel.grid.major.x = element_blank())
id <- "fig_vignette_time"
save_figure(plot, file.path(EXHIBITS_DIR, exhibit_path(id, "figure")))
exhibits <- bind_rows(exhibits, exhibit_row(
  "data", id, "figure", "How long did the experts take for a vignette?", "appendix",
  note = paste(
    note_start(sample), "The median seconds on the question of a vignette, by its",
    "position in the questionnaire, over their answered vignettes. Not trimmed."
  )
))
# The median seconds at each position, for all experts and per profession, as
# numbers of the text (Max, 2026-12-20, paper/exhibit_changes.md C, row
# "position"): secondsPos<position><line>, the position in words, as the name of
# a number holds no digits
stopifnot(length(NUMBER_KEYS_POSITION) == N_VIGNETTES)
line_keys <- c(All = "All", NUMBER_KEYS_PROFESSION[EXPERT_GROUPS])
names(line_keys)[1] <- ALL_EXPERTS
for (k in seq_len(nrow(position_times))) {
  numbers[paste0("secondsPos", NUMBER_KEYS_POSITION[position_times$position[k]],
                 line_keys[[as.character(position_times$line[k])]])] <-
    fmt_num(position_times$seconds[k], 0)
}

# 7. The draw of the vignettes -------------------------------------------------
# Each questionnaire showed six different vignettes, drawn uniformly without
# replacement from those of the design (Max, 2026-11-28). Among everyone with an
# arm, whose six vignettes were drawn whether or not they got to them: how often
# each vignette was drawn and answered, whether anyone saw one twice, and
# whether an expert stops at a house (R/summary_statistics/section_draw.R).
#
# The test of equal counts: Pearson's chi-squared of the counts over the
# vignettes of the design against an equal count. An expert's vignettes are not
# independent draws, as they differ: the counts O_v have variance s and
# covariances -s/(V - 1), with s = sum_i p_i (1 - p_i), p_i = T_i / V, T_i the
# vignettes of expert i and V those of the design. So the statistic is c times a
# chi-squared with V - 1 degrees of freedom, c = s / E V / (V - 1), E the
# expected count (Claude's derivation, agreed by Max, 2026-11-30).
drawn <- vignettes %>%
  filter(!is.na(vig_arm))
# The size of the design: the combinations of the levels inside it.
# expand.grid(): every combination of the levels, one column per attribute
combinations <- expand.grid(split(DESIGN_LEVELS$level, DESIGN_LEVELS$attribute),
                            stringsAsFactors = FALSE)
n_design <- sum(is_in_design(combinations))
# The page of each vignette in the questionnaire, for where an expert left
vignette_positions <- QUESTIONNAIRE$position[
  match(paste0("vignette_", seq_len(N_VIGNETTES)), QUESTIONNAIRE$item)
]

#' The counts of one arm, the experts with a vignette twice, and the test of
#' equal counts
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

# Do two vignettes come together in one questionnaire as often as a uniform draw
# implies? The agreement of the same expert, from which the measures without a
# model take the variance of the expert effects, compares pairs of houses that
# the draw should pair at random (review of the measures, 5.5). Three tests on
# the same draws: Pearson's statistic over the pairs of vignettes of the design;
# and, per attribute, how often two vignettes of one expert share its level,
# joined over the attributes once for the levels shared more often and once for
# those shared less often than a uniform draw implies. Each against its
# distribution in draws of the same numbers of different vignettes per expert,
# uniformly without replacement, as about one draw per pair is too few for the
# chi-squared (Claude's recommendations after the r-reviewer, agreed by Max,
# 2026-12-04). The shared levels are tested in each direction on its own. More
# often: an expert whose houses are alike would agree with themselves more for
# that reason alone, which would inflate the variance of the expert effects
# (r-reviewer, 2026-12-05; Max, 2026-12-05). Less often: houses unlike would
# shrink that variance, so that the share of it that the characteristics
# explain would come out too large (Claude's recommendation, agreed by Max,
# 2026-12-05). The seed is set right before the draws (project profile).
PAIR_DRAWS <- AGREEMENT_REPLICATES
PAIR_SEED <- 20261206
# The vignettes of the design, numbered 1 to n_design as the draws number them,
# and the code of each one's level of each attribute (its row among the levels)
design <- combinations[is_in_design(combinations), ]
design_codes <- list()
for (attribute in design_attributes) {
  design_codes[[attribute]] <- match(design[[attribute]],
                                     DESIGN_LEVELS$level[DESIGN_LEVELS$attribute == attribute])
}
# The chance that two different vignettes of the design share an attribute's
# level: the pairs within its levels over all pairs
share_chance <- numeric(0)
for (attribute in design_attributes) {
  per_level <- tabulate(design_codes[[attribute]])
  share_chance[attribute] <- sum(per_level * (per_level - 1)) / (n_design * (n_design - 1))
}

#' How often two vignettes of one expert share the level of each attribute: the
#' pairs over all experts, one number per attribute
#'
#' @param codes_by_size list, one entry per number of different vignettes, each a
#'   list with one matrix per attribute: the codes of the levels, one row per
#'   expert and one column per vignette
shared_levels <- function(codes_by_size) {
  shared <- numeric(length(design_attributes))
  names(shared) <- design_attributes
  for (codes in codes_by_size) {
    # combn(): the positions of every pair of columns, one pair per column
    positions <- combn(ncol(codes[[1]]), 2)
    for (attribute in design_attributes) {
      first <- codes[[attribute]][, positions[1, ], drop = FALSE]
      second <- codes[[attribute]][, positions[2, ], drop = FALSE]
      shared[[attribute]] <- shared[[attribute]] + sum(first == second)
    }
  }
  shared
}

#' Pearson's statistic of the pairs drawn together: the sum over all pairs of
#' the design of (count - expected)^2 / expected, which is the sum of the
#' squared counts over the expected count less the number of pairs drawn, as a
#' pair never drawn adds its expected count
#'
#' @param draws_by_size list of matrices, one per number of different vignettes
#'   drawn, one row per expert and one column per vignette, the vignettes
#'   numbered 1 to n_design
pair_statistic <- function(draws_by_size) {
  cells <- integer(0)
  for (draws in draws_by_size) {
    # combn(): the positions of every pair of columns, one pair per column
    positions <- combn(ncol(draws), 2)
    first <- draws[, positions[1, ], drop = FALSE]
    second <- draws[, positions[2, ], drop = FALSE]
    cells <- c(cells, (pmin(first, second) - 1) * n_design + pmax(first, second))
  }
  counts <- tabulate(cells, n_design^2)
  expected <- length(cells) / (n_design * (n_design - 1) / 2)
  sum(counts^2) / expected - length(cells)
}

#' The tests of the pairs: the expected count of a pair, and the share of draws
#' under the uniform draw whose statistic is at least the observed one (plus
#' one, over the draws plus one); per attribute, the pairs of vignettes of one
#' expert that share its level over their expected number; and the same share of
#' draws for the sum over the attributes of the squared excesses over the
#' expected numbers, each over its standard deviation in the draws, a shortfall
#' counting 0, and for the same sum of the squared shortfalls, an excess
#' counting 0
pair_check <- function(rows) {
  # A vignette has the same attributes wherever it was drawn, so that distinct()
  # keeps one row per expert and vignette
  different <- rows %>%
    select(resp_uid, vignette_id, all_of(design_attributes)) %>%
    distinct() %>%
    arrange(resp_uid, vignette_id)
  stopifnot(anyDuplicated(different[, c("resp_uid", "vignette_id")]) == 0)
  different$number <- match(different$vignette_id, sort(unique(different$vignette_id)))
  sizes <- different %>%
    count(resp_uid)
  draws_by_size <- list()
  codes_by_size <- list()
  for (size in sort(unique(sizes$n[sizes$n >= 2]))) {
    of_size <- different %>%
      filter(resp_uid %in% sizes$resp_uid[sizes$n == size])
    # One row per expert, in the order of the experts
    draws_by_size[[as.character(size)]] <- matrix(of_size$number, ncol = size,
                                                  byrow = TRUE)
    codes <- list()
    for (attribute in design_attributes) {
      level_code <- match(of_size[[attribute]],
                          DESIGN_LEVELS$level[DESIGN_LEVELS$attribute == attribute])
      stopifnot(!anyNA(level_code))
      codes[[attribute]] <- matrix(level_code, ncol = size, byrow = TRUE)
    }
    codes_by_size[[as.character(size)]] <- codes
  }
  observed <- pair_statistic(draws_by_size)
  observed_shared <- shared_levels(codes_by_size)
  n_pairs <- sum(choose(sizes$n, 2))
  expected_shared <- n_pairs * share_chance
  set.seed(PAIR_SEED)
  simulated <- numeric(PAIR_DRAWS)
  simulated_shared <- matrix(NA_real_, PAIR_DRAWS, length(design_attributes),
                             dimnames = list(NULL, design_attributes))
  for (b in seq_len(PAIR_DRAWS)) {
    draws_b <- list()
    codes_b <- list()
    for (size_name in names(draws_by_size)) {
      draws <- draws_by_size[[size_name]]
      for (i in seq_len(nrow(draws))) {
        # sample.int(): ncol(draws) different vignettes of the design
        draws[i, ] <- sample.int(n_design, ncol(draws))
      }
      draws_b[[size_name]] <- draws
      codes <- list()
      for (attribute in design_attributes) {
        codes[[attribute]] <- matrix(design_codes[[attribute]][draws], nrow = nrow(draws))
      }
      codes_b[[size_name]] <- codes
    }
    simulated[b] <- pair_statistic(draws_b)
    simulated_shared[b, ] <- shared_levels(codes_b)
  }
  # Each attribute's excess over its expected number over its standard
  # deviation in the draws, a shortfall set to 0 (pmax(): the larger of the two),
  # squared and summed over the attributes; and the same with the shortfalls, an
  # excess set to 0 (pmin(): the smaller of the two). apply(..., 2, sd): the
  # standard deviation of each column; matrix(byrow = TRUE): the expected
  # numbers and the standard deviations in every row.
  spread <- apply(simulated_shared, 2, sd)
  deviation <- (observed_shared - expected_shared) / spread
  expected_rows <- matrix(expected_shared, PAIR_DRAWS, length(spread), byrow = TRUE)
  spread_rows <- matrix(spread, PAIR_DRAWS, length(spread), byrow = TRUE)
  deviation_simulated <- (simulated_shared - expected_rows) / spread_rows
  more <- sum(pmax(deviation, 0)^2)
  more_simulated <- rowSums(pmax(deviation_simulated, 0)^2)
  less <- sum(pmin(deviation, 0)^2)
  less_simulated <- rowSums(pmin(deviation_simulated, 0)^2)
  list(expected = n_pairs / (n_design * (n_design - 1) / 2),
       p = (1 + sum(simulated >= observed)) / (1 + PAIR_DRAWS),
       shared_ratio = observed_shared / expected_shared,
       shared_more_p = (1 + sum(more_simulated >= more)) / (1 + PAIR_DRAWS),
       shared_less_p = (1 + sum(less_simulated >= less)) / (1 + PAIR_DRAWS))
}

attribute_labels <- DESIGN_LEVELS$attribute_label[match(design_attributes,
                                                        DESIGN_LEVELS$attribute)]
shared_rows <- c(paste0("Same ", tolower(attribute_labels), ", observed over expected"),
                 "Levels shared no more often than a uniform draw implies, p",
                 "Levels shared no less often than a uniform draw implies, p")
draw_cells <- tibble(label = c(
  "Experts", "Vignettes drawn", "Experts whose six vignettes differ",
  "Experts with a vignette drawn twice", "Draws per vignette, expected",
  "Draws per vignette, SD", "Equal draws, p",
  "Draws of a pair together, expected", "Pairs drawn together equally often, p",
  shared_rows,
  "Experts", "Vignettes answered", "Experts with a vignette answered twice",
  "Experts with an unanswered vignette before an answered one",
  "Answers per vignette, expected", "Answers per vignette, SD", "Equal answers, p",
  "Experts who got to the vignettes", "Experts who stopped at one",
  "Test of the attributes, F (df)", "Test of the attributes, p"
))
draw_points <- tibble()
for (arm_code in ARMS) {
  drawn_arm <- drawn %>%
    filter(vig_arm == arm_code)
  answered_arm <- drawn_arm %>%
    filter(!is.na(vig_rec))
  drawn_check <- count_check(drawn_arm)
  answered_check <- count_check(answered_arm)
  drawn_pairs <- pair_check(drawn_arm)
  # An unanswered vignette before an answered one: the expert skipped a vignette
  # and went on, which the measures of the answers do not expect
  gaps <- drawn_arm %>%
    group_by(resp_uid) %>%
    summarise(has_gap = any(is.na(vig_rec) &
                              vig_num < max(c(0, vig_num[!is.na(vig_rec)])))) %>%
    ungroup()
  column <- c(
    fmt_int(drawn_check$n_experts), fmt_int(drawn_check$n_rows),
    fmt_int(drawn_check$n_all_different), fmt_int(drawn_check$n_twice),
    fmt_num(drawn_check$expected, 1), fmt_num(drawn_check$sd, 1),
    p_text(drawn_check$p), fmt_num(drawn_pairs$expected, 2), p_text(drawn_pairs$p),
    fmt_num(drawn_pairs$shared_ratio, 2), p_text(drawn_pairs$shared_more_p),
    p_text(drawn_pairs$shared_less_p),
    fmt_int(answered_check$n_experts), fmt_int(answered_check$n_rows),
    fmt_int(answered_check$n_twice), fmt_int(sum(gaps$has_gap)),
    fmt_num(answered_check$expected, 1), fmt_num(answered_check$sd, 1),
    p_text(answered_check$p)
  )
  draw_points <- bind_rows(
    draw_points,
    drawn_check$per_vignette %>%
      mutate(arm = ARM_LABELS[[arm_code]], series = "Drawn",
             expected = drawn_check$expected),
    answered_check$per_vignette %>%
      mutate(arm = ARM_LABELS[[arm_code]], series = "Answered",
             expected = answered_check$expected)
  )

  # Does a house predict that the expert stops at it? Where an expert left: the
  # page after the last question answered. One row per expert and vignette the
  # expert got to; the stop: an expert who did not complete and left on that
  # vignette's page (an expert who answered Q6a and nothing after left on the
  # first vignette's page). The stop on the attributes of that vignette, with the
  # positions as fixed effects, clustered by expert: no attribute should predict
  # it, or the answered vignettes are no random draw among those who answer.
  at_risk <- drawn_arm %>%
    select(resp_uid, vig_num, all_of(design_attributes)) %>%
    left_join(experts %>% select(resp_uid, is_complete, last_question_position),
              by = "resp_uid", relationship = "many-to-one") %>%
    mutate(page_before = vignette_positions[vig_num] - 1) %>%
    filter(is_complete | last_question_position >= page_before) %>%
    mutate(stop = if_else(!is_complete & last_question_position == page_before, 1, 0))
  stop_cells <- c(fmt_int(n_distinct(at_risk$resp_uid)), fmt_int(sum(at_risk$stop)),
                  "--", "--")
  if (sum(at_risk$stop) > 0) {
    dummies <- attribute_dummies(at_risk)
    at_risk <- bind_cols(at_risk, as_tibble(dummies$values))
    # as.formula(): the text of the formula as a formula
    stop_formula <- as.formula(paste(
      "stop ~", paste(dummies$dummy_levels$column, collapse = " + "), "| vig_num"
    ))
    model <- fixest::feols(stop_formula, data = at_risk, cluster = ~resp_uid,
                           ssc = fixest::ssc(K.adj = FALSE))
    test <- joint_test(model, dummies$dummy_levels$column)
    stop_cells[3] <- paste0(fmt_num(test$f, 2), " (", test$df1, ", ", test$df2, ")")
    stop_cells[4] <- p_text(test$p)
  }
  draw_cells[[arm_code]] <- c(column, stop_cells)
}
id <- "tab_draw"
table_custom(
  draw_cells %>%
    mutate(label = latex_text(label)),
  file.path(EXHIBITS_DIR, exhibit_path(id, "table")),
  # Until 2026-12-09 the note defined every row and test at length; the comments
  # of this section say the same. The test of levels shared less often has little
  # power: six houses share the level of an attribute with two levels in at least
  # 6 of their 15 pairs (three houses of each level), against 15 times its
  # share_chance (above) under a uniform draw, nearly half of them where both
  # levels are equally common, as those of the income, so it sees a departure only
  # in many experts.
  notes = latex_text(paste(
    "Everyone with a group. Drawn: all six, reached or not; answered: with a",
    "recommendation. Equal draws: scaled chi-squared; pairs and shared levels: p",
    "from", fmt_int(PAIR_DRAWS), "uniform draws; little power against levels shared",
    "less often. P-values not corrected for multiple tests, as the table checks the",
    "survey. Stopping on the attributes: F test, clustered by expert; --: nobody",
    "stopped."
  )),
  col_names = c("", multiline_header(ARM_LABELS[ARMS], width = 24)),
  panels = c("Drawn" = 9 + length(shared_rows), "Answered" = 7,
             "Stopping at a house" = 4)
)
exhibits <- bind_rows(exhibits, exhibit_row(
  "data", id, "table",
  "Was each vignette drawn equally often and none twice, and do experts stop at particular houses?",
  "appendix"
))

draw_points <- draw_points %>%
  mutate(arm = factor(arm, levels = ARM_LABELS),
         series = factor(series, levels = c("Drawn", "Answered")))
expected_lines <- draw_points %>%
  distinct(arm, series, expected)
plot <- ggplot(draw_points, aes(x = vignette_id, y = n, colour = series)) +
  geom_hline(data = expected_lines, aes(yintercept = expected, colour = series),
             linewidth = 0.4, linetype = "22") +
  geom_point(size = 0.8) +
  facet_wrap(~arm) +
  scale_colour_manual(values = c("Drawn" = COLOUR_INK, "Answered" = COLOUR_BAR)) +
  scale_y_continuous(limits = c(0, NA), expand = expansion(mult = c(0, 0.08))) +
  labs(x = "Vignette of the design", y = "Experts", colour = NULL) +
  SMALL_PANEL_TITLES
id <- "fig_draw"
save_figure(plot, file.path(EXHIBITS_DIR, exhibit_path(id, "figure")))
exhibits <- bind_rows(exhibits, exhibit_row(
  "data", id, "figure", "How often was each vignette drawn and answered?",
  "appendix",
  note = paste(
    "Everyone with a group. Each point a vignette of the design: the experts of",
    "the group who drew it, and who answered it. Dashed: the count if every",
    "vignette were drawn, or answered, equally often."
  )
))

# The balance of the attributes on the expert: in the answered vignettes of the
# sample, each level of an attribute on the characteristics of the main model,
# coded as the models code them (code_characteristics(), a blank set to the
# arm's value), and the arm, clustered by expert. Each fuel's price and expected
# change enter as in the expert part of the measures without a model
# (characteristic_columns()); the district heating's are 0 in the arm without the
# option. The sample holds completers only, as a break-off's blanks after the
# vignettes would flag that the expert stopped (Max, 2026-11-30).
balance_data <- tibble()
for (arm_code in ARMS) {
  arm_sample <- sample %>%
    filter(arm == arm_code)
  # unname(): select() would rename the columns by the names of the vector
  term_columns_arm <- unname(unlist(characteristic_columns(arm_code)))
  coded <- code_characteristics(arm_sample, reference_values, arm_code)
  # all_of(): the columns named in the vector
  arm_terms <- coded %>%
    select(resp_uid, all_of(term_columns_arm))
  balance_data <- bind_rows(balance_data, answers %>%
                              filter(arm == arm_code) %>%
                              select(resp_uid, arm, all_of(design_attributes)) %>%
                              left_join(arm_terms, by = "resp_uid",
                                        relationship = "many-to-one"))
}
term_columns <- union(unname(unlist(characteristic_columns("fw"))),
                      unname(unlist(characteristic_columns("nofw"))))
# A term that is missing would become a column of zeros below and drop out of
# the test without a message
stopifnot(all(term_columns %in% names(balance_data)))
# coalesce(): 0 where the other arm has no such term
for (column in term_columns) {
  balance_data[[column]] <- coalesce(balance_data[[column]], 0)
}
balance_data$is_fw <- if_else(balance_data$arm == "fw", 1, 0)
regressors <- c(term_columns, "is_fw")
# A regressor that does not vary cannot enter
is_varying <- logical(length(regressors))
for (k in seq_along(regressors)) {
  is_varying[k] <- n_distinct(balance_data[[regressors[k]]]) > 1
}
regressors <- regressors[is_varying]

# Two tests per level. First the terms asked before the vignettes, which no
# vignette can have shaped: the profession, Q0a, Q3, Q6, the degree days of the
# district and the arm. This is the test of the draw (Claude's recommendation
# after the r-reviewer, agreed by Max, 2026-12-04). Since 2026-12-14 also the
# dummy for the energy advisers whom Q2 did not route to Q10a, as Q2 decides it
# (Claude's recommendation, agreed by Max, 2026-12-14). Since 2026-12-24 also
# the revenue (Q4), asked before the vignettes like Q3, now that Model 2 holds
# its term (Claude's reading, agreed by Max, 2026-12-24). Then every
# characteristic,
# most of them asked after the vignettes, where a level that predicts an answer
# may show a vignette that shaped a later answer (anchoring) rather than a draw
# that failed. The F distribution with G - 1 degrees of freedom rejects too
# often with many terms clustered by expert (review of the measures, 5.3), so
# each p is that of permutations: the experts' characteristics shuffled across
# the experts, each expert's vignettes held; Holm over the levels of each test
# (Claude's recommendation after the r-reviewer, agreed by Max, 2026-12-04). As
# the permutations do not keep a link between an expert's number of answers and
# the characteristics, the test is valid as the experts grow in number, not
# exactly (the r-reviewer). The seed is set right before the permutations
# (project profile).
before_terms <- c(CHARACTERISTIC_TERMS$profession, CHARACTERISTIC_TERMS$owner,
                  CHARACTERISTIC_TERMS$employees, CHARACTERISTIC_TERMS$revenue,
                  CHARACTERISTIC_TERMS$service_area,
                  CHARACTERISTIC_TERMS$households_not_asked,
                  CHARACTERISTIC_TERMS$hdd, "is_fw")
test_terms <- list(before = intersect(before_terms, regressors), all = regressors)
BALANCE_PERMUTATIONS <- AGREEMENT_REPLICATES
BALANCE_SEED <- 20261207

#' The F statistics of the balance test for every level at once, from one row
#' per expert: the regressors x, the same in each of the expert's answers; the
#' expert's answers n; and how many of them have each level, one column per
#' level. The same F as joint_test() on fixest's regression of the answers,
#' clustered by expert with G/(G - 1), which the script checks on the data.
balance_f <- function(x, n, counts) {
  X <- cbind(1, x)
  # crossprod(X * n, X): X' diag(n) X, the sums over the answers
  inverse <- solve(crossprod(X * n, X))
  n_experts <- nrow(X)
  f <- numeric(ncol(counts))
  for (k in seq_len(ncol(counts))) {
    beta <- inverse %*% crossprod(X, counts[, k])
    # Each expert's residuals summed over the expert's answers: times x, the
    # expert's part of the score
    residual_sum <- as.vector(counts[, k] - n * (X %*% beta))
    meat <- crossprod(X * residual_sum)
    V <- n_experts / (n_experts - 1) * inverse %*% meat %*% inverse
    slopes <- beta[-1]
    # solve(V, slopes): the inverse of V times the slopes
    f[k] <- sum(slopes * solve(V[-1, -1, drop = FALSE], slopes)) / length(slopes)
  }
  f
}

# One row per expert: the answers, and per level how many of them have it.
# rowsum(): the sums by expert, one row each, in the order of the sorted ids.
dummies <- attribute_dummies(balance_data)
dummy_levels <- dummies$dummy_levels
expert_ids <- sort(unique(balance_data$resp_uid))
first_row <- match(expert_ids, balance_data$resp_uid)
answer_count <- tabulate(match(balance_data$resp_uid, expert_ids), length(expert_ids))
level_counts <- rowsum(dummies$values, balance_data$resp_uid)
stopifnot(identical(rownames(level_counts), as.character(expert_ids)))
# A 0/1 term that only one expert has, or only one lacks, makes the F of every
# level meaningless: that expert's answers are fitted exactly (nearly, where
# blanks hold the arm's share), so the clustered variance learns nothing about
# the term, and a permutation hands the term to another expert who is again
# alone (the r-reviewer, 2026-12-04). A 0/1 term is one whose values all lie
# between 0 and 1, as a blank holds the arm's share. Among the terms asked before
# the vignettes such a term stops the script, as it would change the test of the
# draw. In the test on all characteristics it is left out and named in the note
# (Claude's recommendation, agreed by Max, 2026-12-04): there it can be a fuel's
# dummy for a rise or a fall (until 2026-12-24 also for a blank, which has no
# dummy since). The models give these one coefficient for all options, the rises
# and falls pooled over the fuels, and since 2026-12-05 06_estimate_models.R
# counts the cells of those terms and stops at an empty one.
lone_terms <- character(0)
for (term in regressors) {
  values <- balance_data[[term]][first_row]
  is_dummy <- all(values >= 0 & values <= 1)
  if (is_dummy && (sum(values == 1) == 1 || sum(values == 0) == 1)) {
    lone_terms <- c(lone_terms, term)
  }
}
lone_before <- intersect(lone_terms, test_terms$before)
if (length(lone_before) > 0) {
  stop("Only one expert has, or lacks, a term of the balance test asked before ",
       "the vignettes: ", paste(lone_before, collapse = ", "))
}
test_terms$all <- setdiff(test_terms$all, lone_terms)
# The name of each 0/1 term for the note: a fuel's by the fuel and the answer,
# every other by its label in the tables of coefficients (TERM_LABELS)
term_names <- TERM_LABELS$label
names(term_names) <- TERM_LABELS$term
for (fuel in names(FUEL_LABELS)) {
  fuel_columns <- c(paste0("rise_", fuel), paste0("large_rise_", fuel),
                    paste0("fall_", fuel))
  term_names[fuel_columns] <- paste0(
    FUEL_LABELS[[fuel]],
    c(": a rise expected", ": a rise of more than 10% expected", ": a fall expected")
  )
}
lone_note <- ""
if (length(lone_terms) > 0) {
  # coalesce(): the column's name where a term has no label
  lone_names <- coalesce(unname(term_names[lone_terms]), lone_terms)
  lone_note <- paste0("Left out of all characteristics (one expert has or lacks it): ",
                      paste(lone_names, collapse = "; "), ".")
}
f_observed <- list()
expert_terms <- list()
for (test_name in names(test_terms)) {
  # fixest's F of each level, and the terms it keeps: those that are no
  # combination of the others, which depend on the regressors, not the level.
  # reformulate(): the formula level ~ the terms.
  test_formula <- reformulate(test_terms[[test_name]], response = "level")
  f_fixest <- numeric(nrow(dummy_levels))
  for (k in seq_len(nrow(dummy_levels))) {
    balance_data$level <- dummies$values[, dummy_levels$column[k]]
    model <- fixest::feols(test_formula, data = balance_data, cluster = ~resp_uid,
                           ssc = fixest::ssc(K.adj = FALSE))
    f_fixest[k] <- joint_test(model, test_terms[[test_name]])$f
  }
  kept <- intersect(test_terms[[test_name]], names(coef(model)))
  expert_terms[[test_name]] <- as.matrix(balance_data[first_row, kept])
  f_observed[[test_name]] <- balance_f(expert_terms[[test_name]], answer_count,
                                       level_counts)
  # The permutations rest on balance_f(), so it must give fixest's F
  stopifnot(isTRUE(all.equal(f_observed[[test_name]], f_fixest, tolerance = 1e-6)))
}
# One shuffle of the experts serves both tests and every level
exceed <- list()
for (test_name in names(test_terms)) {
  exceed[[test_name]] <- numeric(nrow(dummy_levels))
}
set.seed(BALANCE_SEED)
for (b in seq_len(BALANCE_PERMUTATIONS)) {
  # sample.int(): the experts in a random order
  shuffled <- sample.int(length(expert_ids))
  for (test_name in names(test_terms)) {
    f_b <- balance_f(expert_terms[[test_name]][shuffled, , drop = FALSE],
                     answer_count, level_counts)
    exceed[[test_name]] <- exceed[[test_name]] + (f_b >= f_observed[[test_name]])
  }
}
balance_cells <- tibble(
  label = latex_text(paste0(dummy_levels$attribute_label, ": ",
                            dummy_levels$level_label)),
  share = fmt_pct(colMeans(dummies$values))
)
for (test_name in names(test_terms)) {
  p_permutation <- (1 + exceed[[test_name]]) / (1 + BALANCE_PERMUTATIONS)
  # p.adjust(): Holm's adjustment over the levels
  p_holm <- p.adjust(p_permutation, method = "holm")
  balance_cells[[paste0(test_name, "_f")]] <- fmt_num(f_observed[[test_name]], 2)
  balance_cells[[paste0(test_name, "_p")]] <- p_text(p_permutation)
  balance_cells[[paste0(test_name, "_holm")]] <- p_text(p_holm)
}
sample_cells <- balance_cells[1:2, ]
sample_cells[, ] <- ""
sample_cells$label <- c("Answered vignettes", "Experts")
sample_cells$share <- c(fmt_int(nrow(balance_data)), fmt_int(length(expert_ids)))
balance_cells <- bind_rows(balance_cells, sample_cells)
test_header <- c(" " = 2, 3, 3)
names(test_header)[2:3] <- c(
  paste0("Asked before the vignettes (", ncol(expert_terms$before), " terms)"),
  paste0("All characteristics (", ncol(expert_terms$all), " terms)")
)
id <- "tab_draw_balance"
table_custom(
  balance_cells, file.path(EXHIBITS_DIR, exhibit_path(id, "table")),
  # Until 2026-12-09 the note defined the test at length; the comments above
  # before_terms and lone_terms say the same.
  notes = latex_text(paste(
    note_start(sample), "Both groups. Each level, as 0/1, on the header's terms,",
    "clustered by expert; those asked before the vignettes test the draw. F: Wald",
    "per term; p:", fmt_int(BALANCE_PERMUTATIONS), "permutations, Holm over levels.",
    lone_note
  )),
  col_names = c("Level", "Share", "F", "p", "Holm", "F", "p", "Holm"),
  header = test_header,
  panels = c("Level of the attribute" = nrow(dummy_levels), "Sample" = 2)
)
exhibits <- bind_rows(exhibits, exhibit_row(
  "data", id, "table", "Are the attributes of the vignettes unrelated to who the expert is?",
  "appendix"
))

# 8. The recommendations by the position of the vignette -----------------------
position_labels <- paste("Vignette", seq_len(N_VIGNETTES))
position_answers <- answered %>%
  transmute(resp_uid, panel = arm_label,
            bar = factor(position_labels[vig_num], levels = position_labels),
            segment = factor(technology, levels = technology_order))
plot <- plot_stacked_shares(stack_answers(position_answers), TECHNOLOGY_COLOURS,
                            "Share of the answered vignettes")
id <- "fig_position"
save_figure(plot, file.path(EXHIBITS_DIR, exhibit_path(id, "figure")))
# Whether the heat pump's share changes with the position beyond noise (Max,
# 2026-12-20, paper/exhibit_changes.md B8, "a trend test"): per group, a linear
# probability model of recommending the heat pump on the position (1 to 6),
# within each expert (expert fixed effects), with standard errors clustered by
# expert, as each expert answers up to six vignettes. The slope in points per
# position and its p-value go into the note and the numbers of the text. A
# linear trend tests a steady change; it says nothing about where along the six
# positions a change happens.
# Expert fixed effects: Claude's recommendation after the r-reviewer of
# 2026-12-20, which Max took the same day ("I would go with your
# recommendation"). The slope then compares each expert's own answers across
# positions, so it cannot pick up a change in which experts answer a position
# (experts who skipped a vignette). Where every expert answered all six, it
# equals the pooled slope. Until 2026-12-20 the model was pooled:
# feols(heat_pump ~ vig_num, cluster = ~resp_uid).
trend_text <- character(0)
for (arm_code in ARMS) {
  arm_answers <- answered %>%
    filter(arm == arm_code) %>%
    mutate(heat_pump = as.numeric(vig_rec == "Wärmepumpe"))
  # | resp_uid: one fixed effect per expert (fixest's syntax). fixef.rm =
  # "none": fixest (0.13 on) drops by default the experts with one answered
  # vignette, who add nothing to the slope within experts; kept, every row is
  # in the model and the check below stays exact (r-reviewer, 2026-12-20)
  trend_model <- fixest::feols(heat_pump ~ vig_num | resp_uid, data = arm_answers,
                               cluster = ~resp_uid, fixef.rm = "none")
  stopifnot(nobs(trend_model) == nrow(arm_answers))
  # coeftable(): the coefficients with their clustered standard errors and p
  trend <- fixest::coeftable(trend_model)["vig_num", ]
  arm_key <- NUMBER_KEYS_ARM[[arm_code]]
  numbers[paste0("trendHeatPump", arm_key)] <- fmt_num(100 * trend[["Estimate"]], 1)
  numbers[paste0("trendHeatPumpP", arm_key)] <- p_text(trend[["Pr(>|t|)"]])
  # In plain text, as the note goes through latex_text(). format.pval(): the
  # p-value with 3 digits, or "<0.001" below 0.001 (no branch of our own, which
  # the synthetic data would never reach; r-reviewer, 2026-12-20)
  p_plain <- format.pval(trend[["Pr(>|t|)"]], digits = 3, eps = 0.001)
  trend_text[arm_code] <- paste0(formatC(100 * trend[["Estimate"]], format = "f",
                                         digits = 1),
                                 " points (p-value ", p_plain, ") in the ",
                                 ARM_TEXT[[arm_code]])
}
exhibits <- bind_rows(exhibits, exhibit_row(
  "data", id, "figure", "Do the recommendations change with the position of the vignette?",
  "appendix",
  # Until 2026-12-20: "Their answered vignettes by position, per arm; n:
  # vignettes. The experts answer the six vignettes in this order, each drawn
  # anew, so a change with the position would show fatigue or learning."
  # Until the evening of 2026-12-20: "... (a linear probability model,
  # clustered by expert): ..."
  note = paste0(
    note_start(sample), " Answered vignettes by position, per group; n: vignettes.",
    " Each of the six was drawn anew. Linear trend of the heat pump's share per",
    " position (a linear probability model with expert fixed effects, clustered",
    " by expert): ",
    trend_text[["fw"]], ", ", trend_text[["nofw"]], "."
  )
))
# Every answer's share at every position, per group, as numbers of the text
# (Max, 2026-12-20, paper/exhibit_changes.md C, row "position"):
# share<answer>Pos<position><group>, the position in words; district heating
# only in the DH-available group, where it was an option
stopifnot(all(answered$vig_rec %in% names(NUMBER_KEYS_ANSWER)))
for (arm_code in ARMS) {
  for (position in seq_len(N_VIGNETTES)) {
    at_position <- answered %>%
      filter(arm == arm_code, vig_num == position)
    for (answer in names(NUMBER_KEYS_ANSWER)) {
      if (answer == "Fernwärme" && arm_code == "nofw") {
        next
      }
      numbers[paste0("share", NUMBER_KEYS_ANSWER[[answer]], "Pos",
                     NUMBER_KEYS_POSITION[position], NUMBER_KEYS_ARM[[arm_code]])] <-
        fmt_pct(mean(at_position$vig_rec == answer), 0)
    }
  }
}

# 9. The availability of the characteristics -----------------------------------
# The rule of 95% (02_define_sample.R): a characteristic enters the main model if
# it was asked of every expert, not routed, and answered by at least 95% of the
# completers in each arm. Next to it the share answered in the sample. The
# households advised (Q10a), routed, are in Model 2 by argument (Max,
# 2026-12-14): their shares are among the energy advisers and chimney sweeps
# whom Q2 routed to Q10a (02_define_sample.R, section 7).
availability <- reference_values$availability
invisible(label_of(availability$candidate, AVAILABILITY_LABELS,
                  "candidate of the rule of 95%"))
candidates <- availability %>%
  distinct(candidate, question, variable, blank, rule, passes)
availability_cells <- tibble(
  label = latex_text(paste0(AVAILABILITY_LABELS[candidates$candidate], " (",
                            candidates$question, ")"))
)
for (arm_code in ARMS) {
  in_arm <- availability %>%
    filter(arm == arm_code)
  # match(): the rows of the arm in the order of the candidates
  rows_of_arm <- match(paste(candidates$candidate, candidates$variable),
                       paste(in_arm$candidate, in_arm$variable))
  availability_cells[[paste(arm_code, "completers")]] <-
    fmt_pct(in_arm$share_answered[rows_of_arm])
  availability_cells[[paste(arm_code, "sample")]] <-
    fmt_pct(in_arm$share_answered_in_sample[rows_of_arm])
}
availability_cells$verdict <- if_else(candidates$rule,
                                      if_else(candidates$passes, "passes", "fails"),
                                      "")
availability_cells$blank <- latex_text(candidates$blank)
availability_header <- c(1, 2, 2, 2)
names(availability_header) <- c(" ", multiline_header(ARM_LABELS[ARMS], width = 30), " ")
id <- "tab_availability"
table_custom(
  availability_cells, file.path(EXHIBITS_DIR, exhibit_path(id, "table")),
  # Until 2026-12-09 the note said: "Every characteristic that was asked of every
  # expert. Completers: the share who answered among all completers of the arm, on
  # which the rule of 95% judges whether a characteristic that was not routed
  # enters the main model (README, "How models are compared"); sample: the share
  # among the experts of the paper. Rule: the verdict, for the characteristics the
  # rule decides; the others are in or out by argument. A blank in the models:
  # what the models do with it. Having heard of the carbon price passes the rule
  # but is in no model of the paper, as its coefficients would rest on the few who
  # have not heard of it (README, "Changes to the protocol")." Until 2026-12-14
  # it began: "[note_start] Characteristics asked of every expert. Completers:"
  # The row of Q10a says among whom it is taken (AVAILABILITY_LABELS), as the
  # note has no room for it (60 words, tests/test_note_length.R)
  notes = latex_text(paste0(
    note_start(sample), " Characteristics asked of every expert, and Q10a. Completers: share ",
    "answered among the group's completers, judged by the rule of ",
    fmt_num(100 * reference_values$availability_share, 0), "%; sample: among the ",
    "paper's experts. Rule: its verdict; others are in or out by argument. Heard of ",
    "the carbon price passes but is in no model, as few have not."
  )),
  col_names = c("", "Completers", "Sample", "Completers", "Sample", "Rule",
                "A blank in the models"),
  align = c("l", "r", "r", "r", "r", "l", "l"),
  header = availability_header
)
exhibits <- bind_rows(exhibits, exhibit_row(
  "data", id, "table", "Which characteristics did the experts answer?", "appendix"
))

# The terms of Model 2 in words (Max, 2026-12-22): what the models make of each
# characteristic, from CHARACTERISTIC_CODINGS of functions/regressors.R, which
# keeps the words next to the code. One panel per block, in the order of the
# blocks; the rows of a block keep their order there.
codings <- CHARACTERISTIC_CODINGS %>%
  mutate(block = unname(CHARACTERISTIC_BLOCKS[characteristic]),
         block_rank = match(block, BLOCK_ORDER))
# is.unsorted(): TRUE if the values are not in increasing order
if (anyNA(codings$block_rank) || is.unsorted(codings$block_rank)) {
  stop("CHARACTERISTIC_CODINGS must list the characteristics block by block, ",
       "in the order of BLOCK_ORDER (functions/regressors.R)")
}
# The row of the prices names the factor of the cleaning's bounds in words. It
# must be the factor the cleaning applied (price_rule.rds), as the words are
# kept beside the code and not computed from it (project profile, rule of
# 2026-12-22). grepl(fixed = TRUE): whether the text contains the words.
factor_words <- paste("more than", price_rule$settings$valid_factor, "times")
if (!grepl(factor_words, codings$blank[codings$characteristic == "prices"],
           fixed = TRUE)) {
  stop("CHARACTERISTIC_CODINGS (functions/regressors.R): the row of the prices ",
       "does not say \"", factor_words, "\", the factor of the cleaning's bounds")
}
# The columns wrap their text (p{} below), left-aligned: each cell starts with
# \raggedright, as kableExtra cannot count the columns of an alignment
# >{\raggedright}p{}, and \arraybackslash keeps the \\ that ends a row working
ragged <- "\\raggedright\\arraybackslash "
codings_cells <- tibble(
  label = paste0(ragged, latex_text(if_else(
    is.na(codings$question), codings$label,
    paste0(codings$label, " (", codings$question, ")")
  ))),
  terms = paste0(ragged, latex_text(codings$terms)),
  base = paste0(ragged, latex_text(codings$base)),
  blank = paste0(ragged, latex_text(codings$blank))
)
# The rows of each block; table(): the count of each level
rows_per_block <- table(factor(codings$block, levels = BLOCK_ORDER))
codings_panels <- as.integer(rows_per_block)
names(codings_panels) <- BLOCK_LABELS[BLOCK_ORDER]
id <- "tab_model_terms"
table_custom(
  codings_cells, file.path(EXHIBITS_DIR, exhibit_path(id, "table")),
  notes = latex_text(paste(
    note_start(sample), "The expert's terms in Model 2 (Model 1 has none), each",
    "with one coefficient per option against the heat pump; the stated prices and",
    "expected changes have one for all options, each in the rows of the options",
    "that use its energy carrier. Base: what a 0/1 term is compared with."
  )),
  col_names = c("Characteristic", "Terms in Model 2", "Base",
                "A blank (group: DH-available or no-DH)"),
  # The widths add up, with the space between the columns, to a little less
  # than the width of the paper's text (15.9 cm)
  align = c("p{3.3cm}", "p{4.3cm}", "p{2.8cm}", "p{3.5cm}"),
  panels = codings_panels
)
exhibits <- bind_rows(exhibits, exhibit_row(
  "data", id, "table", "How does Model 2 code each characteristic?", "appendix"
))

# 10. The cleaning of the professions ------------------------------------------
# From the answer to Q2 (R_paper/cleaning/06_experts_vignettes.R, section 2):
# several categories may be ticked; the trades take priority over energy advice,
# and a text under "other" alone makes an energy adviser.
ticked <- tibble(
  hvac = experts$firm_cat_hvac %in% "Ja",
  chimney = experts$firm_cat_chimney %in% "Ja",
  energyadvice = experts$firm_cat_energyadvice %in% "Ja",
  engineering = experts$firm_cat_engineering %in% "Ja",
  other_text = !is.na(experts$firm_cat_other)
)
n_ticked <- rowSums(ticked)
is_trade <- ticked$hvac | ticked$chimney
is_advice <- ticked$energyadvice | ticked$engineering
profession_rows <- list(
  "Sanitary, heating, air conditioning" = ticked$hvac,
  "Chimney sweep" = ticked$chimney,
  "Energy advice office" = ticked$energyadvice,
  "Architecture or engineering office" = ticked$engineering,
  "Other, with a text" = ticked$other_text,
  "One category" = n_ticked == 1,
  "Several categories" = n_ticked > 1,
  "\\quad HVAC and chimney sweep" = ticked$hvac & ticked$chimney,
  "\\quad A trade and energy advice or engineering" = is_trade & is_advice,
  "HVAC installers" = experts$profession %in% "HVAC installers",
  "Chimney sweeps" = experts$profession %in% "Chimney sweeps",
  "Energy advisers" = experts$profession %in% "Energy advisers",
  "\\quad by a text under ``other'' alone" =
    experts$profession %in% "Energy advisers" & !is_advice,
  "No category ticked" = experts$expert_group_note %in% "no category ticked",
  "Q2 not answered" = experts$expert_group_note %in% "Q2 not answered"
)
# Every person has a profession, or ticked nothing, or did not answer Q2
n_assigned <- sum(!is.na(experts$profession))
stopifnot(n_assigned + sum(profession_rows[["No category ticked"]]) +
            sum(profession_rows[["Q2 not answered"]]) == nrow(experts),
          all(!is.na(sample$profession)))
in_sample <- experts$resp_uid %in% sample$resp_uid
profession_cells <- tibble()
for (row_name in names(profession_rows)) {
  is_row <- profession_rows[[row_name]]
  profession_cells <- bind_rows(profession_cells, tibble(
    label = row_name, persons = fmt_int(sum(is_row)),
    completed = fmt_int(sum(is_row & experts$is_complete)),
    sample = fmt_int(sum(is_row & in_sample))
  ))
}
profession_cells <- bind_rows(profession_cells, tibble(
  label = "All", persons = fmt_int(nrow(experts)),
  completed = fmt_int(sum(experts$is_complete)), sample = fmt_int(nrow(sample))
))
id <- "tab_cleaning_professions"
table_custom(
  profession_cells, file.path(EXHIBITS_DIR, exhibit_path(id, "table")),
  # Until 2026-12-09 the note said: "Q2 asks for the categories of the firm and
  # allows several ticks; "other" with a text counts as a category. Each person
  # gets one profession, by this priority: HVAC installers if they ticked
  # "sanitary, heating, air conditioning"; then chimney sweeps if they ticked
  # "chimney sweep"; then energy advisers if they ticked "energy advice office" or
  # "architecture or engineering office", or wrote a text under "other" (project
  # team, September 2026). A person who did not answer Q2, or submitted it without
  # a category, has none and is not in the sample. Sample: the experts of the
  # paper."
  notes = latex_text(paste(
    started_sentence, "Q2 allows several ticks. One profession each: HVAC",
    "installers if ``sanitary, heating, air conditioning''; else chimney sweeps if",
    "``chimney sweep''; else energy advisers if ``energy advice office'',",
    "``architecture or engineering office'' or a text under ``other''. None: Q2",
    "unanswered or empty. Sample: the paper's experts."
  )),
  col_names = c("", "Persons", "Completed", "Sample"),
  panels = c("Categories ticked in Q2" = 5, "How many" = 4,
             "The profession" = 6, "Total" = 1)
)
exhibits <- bind_rows(exhibits, exhibit_row(
  "data", id, "table", "How is the profession assigned?", "appendix"
))

# 11. The cleaning of the prices -----------------------------------------------
# What happened to each stated price (price_<fuel>_treatment), among the experts
# of the sample, and the rule of the cleaning with the median and the bounds of
# each fuel (REPORT_DIR/price_rule.rds)
fuels <- names(FUEL_LABELS)
known_treatments <- c("blank", "as reported", "euro", "per litre or kg",
                      "euro and per litre or kg", "not usable")
price_columns <- list()
for (fuel in fuels) {
  treatment <- sample[[paste0("price_", fuel, "_treatment")]]
  unknown_treatments <- setdiff(unique(treatment), known_treatments)
  if (length(unknown_treatments) > 0) {
    stop("price_", fuel, "_treatment has unknown values: ",
         paste(unknown_treatments, collapse = ", "))
  }
  usable <- sample[[paste0("price_", fuel, "_kwh")]]
  rule_of_fuel <- price_rule$rule[price_rule$rule$fuel == fuel, ]
  stopifnot(nrow(rule_of_fuel) == 1)
  is_per_unit_fuel <- fuel %in% c("oil", "pellet")
  per_unit <- if_else(is_per_unit_fuel, fmt_int(sum(treatment == "per litre or kg")), "")
  both <- if_else(is_per_unit_fuel,
                  fmt_int(sum(treatment == "euro and per litre or kg")), "")
  price_columns[[fuel]] <- c(
    fmt_int(sum(treatment == "blank")), fmt_int(sum(treatment != "blank")),
    fmt_int(sum(treatment == "as reported")), fmt_int(sum(treatment == "euro")),
    per_unit, both, fmt_int(sum(treatment == "not usable")),
    fmt_int(sum(!is.na(usable))), fmt_num(mean(usable, na.rm = TRUE), 1),
    fmt_num(rule_of_fuel$median, 1),
    paste0(fmt_num(rule_of_fuel$lower, 1), "--", fmt_num(rule_of_fuel$upper, 1))
  )
}
# The bounds of the rule, not the smallest and largest price stated
settings <- price_rule$settings
price_cells <- tibble(label = c(
  "Left blank", "Answered", "\\quad used as stated", "\\quad read as euro",
  "\\quad read per litre or kg", "\\quad both of the above", "\\quad not usable",
  "Usable", "Mean of the usable prices",
  "Median of the completers with a profession",
  paste0("Bounds of the rule (median $\\div$ and $\\times$ ", settings$valid_factor, ")")
))
for (fuel in fuels) {
  price_cells[[fuel]] <- price_columns[[fuel]]
}
id <- "tab_cleaning_prices"
table_custom(
  price_cells, file.path(EXHIBITS_DIR, exhibit_path(id, "table")),
  # Until 2026-12-09 the note said: "Q15 asks for the price per kWh that
  # households among the expert's customers paid for the energy carrier in January
  # and February 2026, in cent, with the rules of thumb that 1 litre of heating oil
  # is about 10 kWh and 1 kg of pellets about 5 kWh. The rules of the cleaning, in
  # this order: below [euro_below] read as euro, times 100, and for heating oil up
  # to [oil_euro_up_to] (euro per litre); oil from [oil_per_litre] read as cent per
  # litre, divided by 10; pellets from [pellets_per_kg] read as cent per kg,
  # divided by 5; more than [valid_factor] times above or below the median: not
  # usable, counts as not stated. The median is that of all completers with a
  # profession, after the conversions; the models take the log of the usable price
  # as the price the expert states for the energy carrier. Prices in cent per kWh."
  notes = latex_text(paste0(
    note_start(sample), " Q15: price per kWh paid by the expert's customers, January ",
    "and February 2026, in cent. Below ", settings$euro_below, ": read as euro (oil ",
    "up to ", settings$oil_euro_up_to, "); oil ", settings$oil_per_litre[1], " to ",
    settings$oil_per_litre[2], ": cent per litre, divided by 10; pellets ",
    settings$pellets_per_kg[1], " to ", settings$pellets_per_kg[2], ": cent per kg, ",
    "divided by 5; outside the bounds: not usable."
  )),
  col_names = c("", multiline_header(FUEL_LABELS[fuels], width = 12)),
  panels = c("The experts' answers" = 9, "The rule" = 2)
)
exhibits <- bind_rows(exhibits, exhibit_row(
  "data", id, "table", "How were the stated prices cleaned?", "appendix"
))

# 12. The heat pump by federal state -------------------------------------------
# Four maps of the sample by the state of the expert's postcode: the heat pump's
# share among the answered vignettes; its mean share among the firm's
# recommendations of the last year (Q10b) and its installations in 2025 (Q11b),
# over the experts who gave shares, each firm once; and the share of Q10b
# weighted by the households the firm advised in that year (Q10a), as in
# map_heat_pump_weighted below (Max, 2026-12-19, paper/exhibit_changes.md B1).
# Until 2026-12-20 the fourth map showed the heat pumps funded by BAFA up to
# 2023 per 1,000 buildings of the expert's district, the mean over the experts
# (Max, 2026-12-03); BAFA is out of the paper (Max, 2026-12-19).
answered_states <- answered %>%
  left_join(sample %>% select(resp_uid, bundesland), by = "resp_uid",
            relationship = "many-to-one")
vignette_states <- state_means(answered_states,
                               as.numeric(answered_states$vig_rec == "Wärmepumpe"),
                               digits = 0, percent = TRUE)
recommended_states <- state_means(sample, sample$adv_share_hp_filled / 100,
                                  digits = 0, percent = TRUE)
installed_states <- state_means(sample, sample$mix25_hp_filled / 100, digits = 0,
                                percent = TRUE)
# The weight as in map_heat_pump_weighted: none for an answer above
# HOUSEHOLDS_MAX, which counts as not stated (Max, 2026-12-18)
households_states <- state_means(sample, sample$adv_share_hp_filled / 100, digits = 0,
                                 percent = TRUE, weights = sample$adv_households_valid)
map_titles <- theme(plot.title = element_text(size = figure_font_size - 1))
map_vignettes <- plot_state_map(vignette_states, "Share",
                                legend_labels = label_percent(accuracy = 1)) +
  labs(title = "Recommended in the vignettes") +
  map_titles
map_recommended <- plot_state_map(recommended_states, "Share",
                                  legend_labels = label_percent(accuracy = 1)) +
  labs(title = "Recommended last year (Q10b)") +
  map_titles
map_installed <- plot_state_map(installed_states, "Share",
                                legend_labels = label_percent(accuracy = 1)) +
  labs(title = "Installed in 2025 (Q11b)") +
  map_titles
map_households <- plot_state_map(households_states, "Share",
                                 legend_labels = label_percent(accuracy = 1)) +
  labs(title = "Recommended last year, by households (Q10a)") +
  map_titles
# patchwork: two maps side by side, twice
plot <- (map_vignettes | map_recommended) / (map_installed | map_households)
id <- "map_heat_pump"
save_figure(plot, file.path(EXHIBITS_DIR, exhibit_path(id, "map")), size = "tall")
exhibits <- bind_rows(exhibits, exhibit_row(
  "data", id, "map", "Where do the experts recommend and install heat pumps?",
  "appendix",
  # Until 2026-12-20: "... Heat pump shares, the vignettes' and the firm's own
  # (Q10b, Q11b: experts who gave shares, each firm once); BAFA: funded heat
  # pumps per 1,000 buildings of the expert's district (census 2022), mean over
  # experts. Grey and "–": no expert."
  note = paste(
    note_start(sample), "By the state of the firm's postcode. Heat pump shares, the",
    "vignettes' and the firm's own (Q10b, Q11b: experts who gave shares, each firm",
    "once); last map: Q10b weighted by the households the firm advised (Q10a, at",
    paste0("most ", formatC(HOUSEHOLDS_MAX, format = "d", big.mark = ","), ")."),
    "Each map has its own colour scale. Grey and ``–'': no expert."
  )
))

# The heat pump's share of the firm's recommendations of the last year (Q10b),
# each firm once, beside the same shares weighted by the households the firm
# advised in that year (Q10a, as answered, without the cut of the tails), so
# that the right map is the share among the households advised (Max,
# 2026-12-14). On one colour scale. Every expert who gave shares answered Q10a
# with at least one household, as Q10b was routed so; an answer that the
# cleaning found impossible, or one above HOUSEHOLDS_MAX, which counts as not
# stated (Max, 2026-12-18), has no weight. Both maps then rest on the experts
# with a weight, so that they differ in the weights alone, as the maps weighted
# by revenue do (Claude's reading, 2026-12-18, open). The questionnaire did not
# ask for the number of installations, so the installations are weighted by the
# firm's revenue only, in the next exhibit.
recommended_share <- sample$adv_share_hp_filled / 100
households_weight <- sample$adv_households_valid
has_weight <- !is.na(households_weight)
each_firm_states <- state_means(sample[has_weight, ], recommended_share[has_weight],
                                digits = 0, percent = TRUE)
weighted_states <- state_means(sample, recommended_share, digits = 0,
                               percent = TRUE, weights = households_weight)
weighted_limits <- range(c(each_firm_states$value, weighted_states$value))
map_each_firm <- plot_state_map(each_firm_states, "Share",
                                legend_labels = label_percent(accuracy = 1),
                                limits = weighted_limits) +
  labs(title = "Each firm once") +
  map_titles
map_by_households <- plot_state_map(weighted_states, "Share",
                                    legend_labels = label_percent(accuracy = 1),
                                    limits = weighted_limits) +
  labs(title = "Weighted by households advised (Q10a)") +
  map_titles
# patchwork: the two maps side by side, with one legend at the right, as in
# map_heat_pump (the theme of the figures would put it below the maps and
# squeeze them, so that labels at the edge were cut). &: the theme for every
# part of the figure, the collected legend included.
plot <- (map_each_firm | map_by_households) +
  plot_layout(guides = "collect") &
  theme(legend.position = "right")
id <- "map_heat_pump_weighted"
save_figure(plot, file.path(EXHIBITS_DIR, exhibit_path(id, "map")), size = "map_pair")
exhibits <- bind_rows(exhibits, exhibit_row(
  "data", id, "map",
  "Where do the experts recommend heat pumps, counting each household advised?",
  "appendix",
  note = paste(
    note_start(sample), "By the state of the firm's postcode. The heat pump's",
    "share of the firm's recommendations last year (Q10b), among the experts who",
    "gave shares and at most", formatC(HOUSEHOLDS_MAX, format = "d", big.mark = ","),
    "households (Q10a): left each firm once, right weighted by the households it",
    "advised. One colour scale. Grey and ``–'': no expert."
  )
))

# The same two shares of the firms, each firm once beside weighted by the firm's
# revenue of the last fiscal year (Q4; Max, 2026-12-16): the recommendations of
# the last year (Q10b) above, the installations in 2025 (Q11b) below. Both maps of
# a row rest on the same experts, those who gave shares and a revenue, so that
# they differ in the weights alone; each row has its own colour scale.
# Q4 asks for a class, so that the weight is the middle of the class. The top
# class has no upper end: it counts as 1.5 times its lower end. The note gives the
# largest change of a state if it counted as its lower end or as 10 million
# instead (Claude's proposal, agreed by Max, 2026-12-16). The middles are
# REVENUE_MIDPOINTS of config.R, which Model 2's term of the revenue takes too
# (Max, 2026-12-24).
# Q4 asks for the revenue of all the firm's business, not of heating alone.
open_class <- "über 3 Millionen €"
revenue_weights <- REVENUE_MIDPOINTS
open_class_alternatives <- c(3000000, 10000000)
if (!identical(names(revenue_weights), names(REVENUE_LABELS))) {
  stop("The weights do not list the revenue classes of Q4 (REVENUE_LABELS)")
}
firm_revenue <- as.character(sample$firm_revenue)
unknown_classes <- setdiff(firm_revenue[!is.na(firm_revenue)], names(revenue_weights))
if (length(unknown_classes) > 0) {
  stop("Revenue classes without a weight: ", paste(unknown_classes, collapse = ", "))
}
# NA where the expert gave no revenue
revenue_weight <- unname(revenue_weights[firm_revenue])
revenue_questions <- tribble(
  ~column,                ~title,
  "adv_share_hp_filled",  "Recommended (Q10b)",
  "mix25_hp_filled",      "Installed in 2025 (Q11b)"
)
revenue_rows <- list()
n_with_revenue <- integer(nrow(revenue_questions))
largest_change <- 0
for (q in seq_len(nrow(revenue_questions))) {
  share <- sample[[revenue_questions$column[q]]] / 100
  share[is.na(revenue_weight)] <- NA
  n_with_revenue[q] <- sum(!is.na(share))
  once_states <- state_means(sample, share, digits = 0, percent = TRUE)
  revenue_states <- state_means(sample, share, digits = 0, percent = TRUE,
                                weights = revenue_weight)
  for (alternative in open_class_alternatives) {
    other_weight <- revenue_weight
    other_weight[which(firm_revenue == open_class)] <- alternative
    other_states <- state_means(sample, share, digits = 0, percent = TRUE,
                                weights = other_weight)
    # The same experts, and so the same states in the same order
    stopifnot(identical(other_states$state, revenue_states$state))
    largest_change <- max(largest_change,
                          abs(other_states$value - revenue_states$value))
  }
  row_limits <- range(c(once_states$value, revenue_states$value))
  map_once <- plot_state_map(once_states, "Share",
                             legend_labels = label_percent(accuracy = 1),
                             limits = row_limits) +
    labs(title = revenue_questions$title[q], subtitle = "Each firm once") +
    map_titles
  map_revenue <- plot_state_map(revenue_states, "Share",
                                legend_labels = label_percent(accuracy = 1),
                                limits = row_limits) +
    labs(title = revenue_questions$title[q], subtitle = "Weighted by revenue (Q4)") +
    map_titles
  # patchwork: the two maps side by side, with one legend at the right
  revenue_rows[[q]] <- (map_once | map_revenue) +
    plot_layout(guides = "collect") &
    theme(legend.position = "right",
          plot.subtitle = element_text(size = figure_font_size - 1))
}
plot <- revenue_rows[[1]] / revenue_rows[[2]]
id <- "map_heat_pump_revenue"
save_figure(plot, file.path(EXHIBITS_DIR, exhibit_path(id, "map")), size = "tall")
exhibits <- bind_rows(exhibits, exhibit_row(
  "data", id, "map",
  "Where do the experts recommend and install heat pumps, weighted by the firm's revenue?",
  "appendix",
  note = paste0(
    "By the state of the firm's postcode, experts of the sample who gave shares and ",
    "revenue: ", fmt_int(n_with_revenue[1]), " (Q10b) and ", fmt_int(n_with_revenue[2]),
    " (Q11b). Weight: the middle of the revenue class; above €3 million, €4.5 ",
    "million (with €3 or €10 million, the largest change of a state is ",
    fmt_num(100 * largest_change, 1), " points). One colour scale per row. Grey and ",
    "``–'': no expert."
  )
))

# 12b. The expected price changes by federal state -----------------------------
# One figure per category of Q17 as the models take it, the two falls together:
# four maps each, one per energy carrier of the models (not oil). Each state:
# the share of the sample's experts who answered for the carrier and chose the
# category, both arms together; on one colour scale per figure (Max,
# 2026-12-14).
expectation_maps <- tribble(
  ~category,     ~id_suffix,     ~title,
  "fall",        "fall",         "Where do the experts expect prices to fall?",
  "no change",   "no_change",    "Where do the experts expect prices to stay about the same?",
  "small rise",  "small_rise",   "Where do the experts expect prices to rise by up to 10%?",
  "large rise",  "large_rise",   "Where do the experts expect prices to rise by more than 10%?"
)
expectation_category_labels <- c(
  "fall" = "fall (by up to 10% or by more)", "no change" = "stay about the same",
  "small rise" = "rise by up to 10%", "large rise" = "rise by more than 10%"
)
map_fuels <- c("gas", "hpelec", "dh", "pellet")
for (m in seq_len(nrow(expectation_maps))) {
  category_name <- expectation_maps$category[m]
  fuel_states <- list()
  for (fuel in map_fuels) {
    answer <- as.character(sample[[paste0("pexp_", fuel)]])
    category <- unname(EXPECTATION_CATEGORY[answer])
    # NA where the expert left the carrier blank, so that the share is among
    # those who answered for it
    chose_category <- if_else(is.na(category), NA_real_,
                              as.numeric(category == category_name))
    fuel_states[[fuel]] <- state_means(sample, chose_category, digits = 0,
                                       percent = TRUE)
  }
  # bind_rows(): the values of the four maps, for their common scale
  category_limits <- range(bind_rows(fuel_states)$value)
  fuel_maps <- list()
  for (fuel in map_fuels) {
    fuel_maps[[fuel]] <- plot_state_map(fuel_states[[fuel]], "Share",
                                        legend_labels = label_percent(accuracy = 1),
                                        limits = category_limits) +
      labs(title = FUEL_LABELS[[fuel]]) +
      map_titles
  }
  # patchwork: two maps side by side, twice, with one legend at the right, as
  # for map_heat_pump_weighted
  plot <- ((fuel_maps$gas | fuel_maps$hpelec) / (fuel_maps$dh | fuel_maps$pellet)) +
    plot_layout(guides = "collect") &
    theme(legend.position = "right")
  id <- paste0("map_expectation_", expectation_maps$id_suffix[m])
  save_figure(plot, file.path(EXHIBITS_DIR, exhibit_path(id, "map")), size = "tall")
  exhibits <- bind_rows(exhibits, exhibit_row(
    "data", id, "map", expectation_maps$title[m], "appendix",
    note = paste(
      note_start(sample), "By the state of the firm's postcode, both groups. Share of",
      "the experts who answered Q17 for the carrier and expect its price to",
      expectation_category_labels[[category_name]], "in five years. One colour",
      "scale. Asked after the vignettes. Grey and ``–'': no expert."
    )
  ))
}

# 13. The expected prices ------------------------------------------------------
# Q17 by energy carrier, a panel for all experts and one per profession. One row
# per expert and energy carrier answered: a blank drops out for that carrier only.
expectation_answers <- tibble()
for (fuel in fuels) {
  # Read before tibble(), in which `fuel` would be its new column
  answer <- as.character(sample[[paste0("pexp_", fuel)]])
  expectation_answers <- bind_rows(expectation_answers, tibble(
    resp_uid = sample$resp_uid, profession = sample$profession, fuel = fuel,
    answer = answer
  ))
}
expectation_answers <- expectation_answers %>%
  filter(!is.na(answer)) %>%
  mutate(bar = factor(FUEL_LABELS[fuel], levels = FUEL_LABELS),
         segment = factor(label_of(answer, EXPECTATION_LABELS, "answer of Q17"),
                          levels = EXPECTATION_LABELS))
expectation_bars <- bind_rows(
  expectation_answers %>%
    mutate(panel = ALL_EXPERTS),
  expectation_answers %>%
    mutate(panel = profession)
) %>%
  mutate(panel = factor(panel, levels = groups))
plot <- plot_stacked_shares(stack_answers(expectation_bars), EXPECTATION_COLOURS,
                            "Share of the experts who answered", panel_rows = 2)
id <- "fig_price_expectations"
save_figure(plot, file.path(EXHIBITS_DIR, exhibit_path(id, "figure")), size = "tall")
exhibits <- bind_rows(exhibits, exhibit_row(
  "data", id, "figure", "Which price changes do the experts expect?", "appendix",
  note = paste(
    note_start(sample), "Q17: the price in five years against the start of 2026,",
    "among the experts who answered for the carrier (blank if not available",
    "locally); n: experts. The models take each technology's own carrier (not oil).",
    "Asked after the vignettes."
  )
))

# 14. The barriers -------------------------------------------------------------
# Q19a to Q19c by profession: the share ticking each option, among those who
# answered the question. The options in the order of their share among all
# experts in Q19a; "Other" and "I see no barriers" last.
barrier_shares <- tibble()
for (q in seq_len(nrow(BARRIER_QUESTIONS))) {
  for (option in names(BARRIER_LABELS)) {
    column <- paste0(BARRIER_QUESTIONS$prefix[q], option)
    answer <- as.character(sample[[column]])
    unknown_answers <- setdiff(answer[!is.na(answer)], c("Ja", "Nicht Gewählt"))
    if (length(unknown_answers) > 0) {
      stop("Answers other than Ja and Nicht Gewählt in ", column, ": ",
           paste(unknown_answers, collapse = ", "))
    }
    for (group in groups) {
      in_group <- rep(TRUE, nrow(sample))
      if (group != ALL_EXPERTS) {
        in_group <- sample$profession == group
      }
      group_answer <- answer[in_group & !is.na(answer)]
      barrier_shares <- bind_rows(barrier_shares, tibble(
        question = BARRIER_QUESTIONS$question[q], option = option, group = group,
        n = length(group_answer), share = mean(group_answer == "Ja")
      ))
    }
  }
}
# desc(): from the largest share
option_order <- barrier_shares %>%
  filter(question == "Q19a", group == ALL_EXPERTS, !(option %in% c("other", "none"))) %>%
  arrange(desc(share)) %>%
  pull(option)
option_order <- c(option_order, "other", "none")
question_titles <- paste0(BARRIER_HEADERS[BARRIER_QUESTIONS$question], " (",
                          BARRIER_QUESTIONS$question, ")")
names(question_titles) <- BARRIER_QUESTIONS$question
barrier_points <- barrier_shares %>%
  filter(group != ALL_EXPERTS) %>%
  mutate(item = factor(BARRIER_LABELS[option], levels = rev(BARRIER_LABELS[option_order])),
         panel = factor(question_titles[question], levels = question_titles),
         group = factor(group, levels = EXPERT_GROUPS))
# label_wrap_gen(), label_wrap(): titles and labels over several lines, so that
# the three panels keep their width
plot <- ggplot(barrier_points, aes(x = share, y = item, colour = group, shape = group)) +
  geom_point(size = 1.4, na.rm = TRUE) +
  facet_wrap(~panel, labeller = label_wrap_gen(width = 18)) +
  scale_colour_manual(values = GROUP_COLOURS[EXPERT_GROUPS]) +
  scale_y_discrete(labels = label_wrap(26)) +
  scale_x_continuous(labels = label_percent(accuracy = 1), limits = c(0, NA),
                     breaks = seq(0, 1, 0.25), expand = expansion(mult = c(0, 0.05))) +
  labs(x = "Share of the experts who answered", y = NULL, colour = NULL, shape = NULL) +
  theme(panel.grid.major.y = element_line(colour = COLOUR_GRID, linewidth = 0.2),
        axis.text.y = element_text(size = figure_font_size - 2),
        panel.spacing.x = unit(10, "pt")) +
  SMALL_PANEL_TITLES
id <- "fig_barriers"
save_figure(plot, file.path(EXHIBITS_DIR, exhibit_path(id, "figure")), size = "tall")
n_answered_barriers <- barrier_shares %>%
  filter(group == ALL_EXPERTS, option == "none")
exhibits <- bind_rows(exhibits, exhibit_row(
  "data", id, "figure",
  "Which barriers do the experts see for each kind of heating?", "appendix",
  note = paste0(
    note_start(sample), " Q19a to Q19c: which barriers do you see for the demand for ",
    "renewable heating (heat pumps included), district heating and conventional ",
    "heating in existing buildings among your customers? Several answers. Share of ",
    "each profession's experts who answered (all: ",
    paste(fmt_int(n_answered_barriers$n), collapse = ", "), "). Asked after the vignettes."
  )
))

# 15. What matters to the customers --------------------------------------------
# Q28: the three criteria that matter most to the customers. The ranking of each
# expert in weights that sum to 1: of k criteria named, the one on place r among
# them gets (k + 1 - r) / (k (k + 1) / 2), so 3/6, 2/6 and 1/6 for three, and an
# expert who named fewer counts as much (R/summary_statistics/
# section_barriers_criteria.R; Max, 2026-12-03). The mean weight of each
# criterion, in percent, over the experts of each profession who named one.
criterion_ranks <- c("crit_rank1", "crit_rank2", "crit_rank3")
criteria_named <- sample %>%
  select(resp_uid, profession, all_of(criterion_ranks)) %>%
  pivot_longer(all_of(criterion_ranks), names_to = "rank_column",
               values_to = "criterion", values_drop_na = TRUE) %>%
  mutate(rank_number = match(rank_column, criterion_ranks),
         criterion = label_of(criterion, CRITERION_LABELS, "criterion")) %>%
  group_by(resp_uid) %>%
  # min_rank(): the place among those named, so that a skipped rank leaves no gap
  mutate(n_named = n(),
         place = min_rank(rank_number),
         weight = (n_named + 1 - place) / (n_named * (n_named + 1) / 2)) %>%
  ungroup()
naming_experts <- criteria_named %>%
  distinct(resp_uid, profession)
criterion_weights <- tibble()
for (group in groups) {
  group_experts <- naming_experts
  if (group != ALL_EXPERTS) {
    group_experts <- naming_experts %>%
      filter(profession == group)
  }
  for (criterion_label in CRITERION_LABELS) {
    named_here <- criteria_named %>%
      filter(criterion == criterion_label, resp_uid %in% group_experts$resp_uid)
    criterion_weights <- bind_rows(criterion_weights, tibble(
      group = group, criterion = criterion_label, n = nrow(group_experts),
      weight = 100 * sum(named_here$weight) / nrow(group_experts)
    ))
  }
}
criterion_order <- criterion_weights %>%
  filter(group == ALL_EXPERTS) %>%
  arrange(desc(weight)) %>%
  pull(criterion)
criterion_points <- criterion_weights %>%
  filter(group != ALL_EXPERTS) %>%
  mutate(criterion = factor(criterion, levels = rev(criterion_order)),
         group = factor(group, levels = EXPERT_GROUPS))
plot <- ggplot(criterion_points, aes(x = weight, y = criterion, colour = group,
                                     shape = group)) +
  geom_point(size = 1.6) +
  scale_colour_manual(values = GROUP_COLOURS[EXPERT_GROUPS]) +
  scale_x_continuous(limits = c(0, NA), expand = expansion(mult = c(0, 0.05))) +
  labs(x = "Mean weight of the criterion (%)", y = NULL, colour = NULL, shape = NULL) +
  theme(panel.grid.major.y = element_line(colour = COLOUR_GRID, linewidth = 0.2))
id <- "fig_customer_criteria"
save_figure(plot, file.path(EXHIBITS_DIR, exhibit_path(id, "figure")))
n_naming <- criterion_weights %>%
  filter(criterion == CRITERION_LABELS[1])
exhibits <- bind_rows(exhibits, exhibit_row(
  "data", id, "figure", "What matters most to the experts' customers?", "appendix",
  # Until 2026-12-09 the note gave the weights as a formula: of k criteria named,
  # the one on place r among them gets (k + 1 - r) / (k (k + 1) / 2) (section 15).
  note = paste0(
    note_start(sample), " Q28: the three criteria that matter most to your ",
    "customers. Weights sum to 100 per expert: 3/6, 2/6, 1/6 for three named, by ",
    "rank; not named: 0. Mean over each profession's experts who named one (",
    paste(paste0(GROUP_LABELS_SHORT[EXPERT_GROUPS], " ",
                 fmt_int(n_naming$n[match(EXPERT_GROUPS, n_naming$group)])),
          collapse = ", "),
    "). Asked after the vignettes."
  )
))

# 16. The list of exhibits and the numbers -------------------------------------
register_exhibits(exhibits, SCRIPT_NAME)
register_numbers(numbers, SCRIPT_NAME)
