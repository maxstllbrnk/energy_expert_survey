################################################################################
# 03_describe_sample.R — the descriptives of the main text: the vignettes, the
#                        way from the invitation to the sample and the response
#                        rates, who the experts are and where, the two groups,
#                        the recommendations, the answers within an expert and
#                        the experts' own practice
# Inputs : CLEAN_DATA_DIR/sample.rds, answers.rds, reference_values.rds (for
#          the hash of the sample), experts.rds, vignettes.rds,
#          survey_main.rds; REPORT_DIR/sample_flow.rds; the sampling frame
#          (load_frame())
# Outputs: EXHIBITS_DIR/tables/tab_design.tex, tab_sample_flow.tex,
#          tab_experts.tex, tab_experts_prices.tex, tab_arms.tex,
#          tab_arms_prices.tex, tab_arm_assignment.tex,
#          tab_within_expert.tex, tab_pair_choosers.tex, tab_practice.tex,
#          tab_practice_vignettes.tex; figures/fig_recommendations.pdf,
#          fig_recommendations_attributes.pdf, fig_practice.pdf;
#          maps/map_experts.pdf; numbers.tex; the list of exhibits;
#          RESULTS_DIR/pair_choosers.rds (the counts of tab_pair_choosers, for
#          12_report_numbers.R)
# Checks : the sample flow ends at the sample of 02_define_sample.R and repeats
#          its counts; the four kinds of expert of a pair of options add up to
#          the arm. No minimum cell (Max, 2026-11-24 and
#          2026-12-04, project profile)
################################################################################
# Every exhibit describes the sample of the paper (sample.rds, answers.rds),
# except the sample flow and the response rates, which say how experts got into
# it and read everyone who started (experts.rds). Both arms and the three
# professions stand side by side in one exhibit (plan of the paper, section 5.1;
# summary statistics overview, section 3). Ported from the sections of the
# summary statistics (R/summary_statistics/), 2026-12-04.
# Max, 2026-12-09 (ToDos/exhibits_plan_261209.md, Q3 (a), Q4 (a)): a note holds at
# most NOTE_MAX_WORDS words, and the tables of the three questions go to the
# backup (here tab_within_expert); the data part keeps its tables in the main
# part. A note that was cut keeps its old text in a comment beside it; the
# definitions it held are on the deck's reading slides (docs/exhibit_guide.csv)
# and in the econometrics report.

source(file.path("R_paper", "setup.R"))
SCRIPT_NAME <- "03_describe_sample.R"

# 1. Data ----------------------------------------------------------------------
sample <- readRDS(file.path(CLEAN_DATA_DIR, "sample.rds"))
answers <- readRDS(file.path(CLEAN_DATA_DIR, "answers.rds"))
reference_values <- readRDS(file.path(CLEAN_DATA_DIR, "reference_values.rds"))
experts <- readRDS(file.path(CLEAN_DATA_DIR, "experts.rds"))
vignettes <- readRDS(file.path(CLEAN_DATA_DIR, "vignettes.rds"))
n_started <- nrow(readRDS(file.path(CLEAN_DATA_DIR, "survey_main.rds")))
flow_of_sample <- readRDS(file.path(REPORT_DIR, "sample_flow.rds"))
frame <- load_frame()
check_unique(sample, "resp_uid")
check_unique(experts, "resp_uid")
check_unique(answers, c("resp_uid", "vig_num"))
stopifnot(all(answers$resp_uid %in% sample$resp_uid))

design_attributes <- unique(DESIGN_LEVELS$attribute)
# The arms and the professions, in their order, as factors of labels
answered <- answers %>%
  mutate(arm_label = factor(ARM_LABELS[arm], levels = ARM_LABELS),
         profession = factor(as.character(expert_group), levels = EXPERT_GROUPS),
         technology = label_of(vig_rec, TECHNOLOGY_LABELS, "recommendation"))
sample <- sample %>%
  mutate(arm = as.character(arm),
         profession = factor(as.character(expert_group), levels = EXPERT_GROUPS))
# The segments of stacked bars in the order of the colours, which keeps
# neighbours apart. intersect(): what is in both, in the order of the first.
technology_order <- intersect(names(TECHNOLOGY_COLOURS), TECHNOLOGY_LABELS)
exhibits <- tibble()
numbers <- character(0)

# 2. The vignettes -------------------------------------------------------------
# Next to each level's share of the answered vignettes, its share of the
# vignettes of the design, which a uniform draw gives in expectation (Max,
# 2026-12-20, paper/exhibit_changes.md B4: the text compares the two).
# expand.grid(): every combination of the levels, one column per attribute
combinations <- expand.grid(split(DESIGN_LEVELS$level, DESIGN_LEVELS$attribute),
                            stringsAsFactors = FALSE)
design_vignettes <- combinations[is_in_design(combinations), ]
stopifnot(nrow(design_vignettes) == 128)
design_cells <- tibble()
attribute_sizes <- integer(0)
for (attribute_name in design_attributes) {
  attribute_levels <- DESIGN_LEVELS %>%
    filter(attribute == attribute_name)
  level_labels <- attribute_levels$level_label
  names(level_labels) <- attribute_levels$level
  # Stops if the data have a level that the design does not list
  label_of(answered[[attribute_name]], level_labels, attribute_name)
  if (anyNA(answered[[attribute_name]])) {
    stop("Answered vignettes without a level of ", attribute_name)
  }
  for (k in seq_len(nrow(attribute_levels))) {
    in_level <- answered[[attribute_name]] == attribute_levels$level[k]
    in_design <- design_vignettes[[attribute_name]] == attribute_levels$level[k]
    design_cells <- bind_rows(design_cells, tibble(
      level = latex_text(attribute_levels$level_label[k]),
      reference = if_else(attribute_levels$is_reference[k], "Yes", ""),
      n = fmt_int(sum(in_level)),
      share = fmt_pct(mean(in_level)),
      design = fmt_pct(mean(in_design))
    ))
  }
  attribute_sizes <- c(attribute_sizes, nrow(attribute_levels))
}
# match(): the first row of each attribute, for its label
names(attribute_sizes) <- latex_text(
  DESIGN_LEVELS$attribute_label[match(design_attributes, DESIGN_LEVELS$attribute)]
)
design_cells <- bind_rows(design_cells, tibble(
  level = c("Answered vignettes", "Experts"), reference = "",
  n = c(fmt_int(nrow(answered)), fmt_int(n_distinct(answered$resp_uid))),
  share = "", design = ""
))
id <- "tab_design"
table_custom(
  design_cells, file.path(EXHIBITS_DIR, exhibit_path(id, "table")),
  # Until 2026-12-09 the note said: "Each expert recommends a heating technology
  # for six vignettes, each a couple and their house, drawn without replacement
  # from the 128 of the design. Reference: the level of the reference vignette of
  # the models. The heat demand is the same split as the renovation status; a
  # picture illustrates the other attributes. The design does not cross all
  # attributes: no house built in 2000 is heated with oil or was never renovated
  # (200 kWh/m²). Vignettes: the answered vignettes at each level." Until
  # 2026-12-20 it said: "[note_start] Six vignettes per expert, drawn without
  # replacement from the 128 of the design. Reference: the level of the models'
  # reference vignette. Heat demand: the same split as the renovation status. No
  # house built in 2000 is heated with oil or was never renovated (200 kWh/m²).
  # Vignettes: answered, per level."
  notes = latex_text(paste(
    note_start(sample), "Six vignettes per expert, drawn without replacement from",
    "the 128 of the design. Reference: the models' reference vignette. Heat demand:",
    "the same split as renovation. No house built in 2000 is heated with oil or",
    "unrenovated (200 kWh/m²). Vignettes, share: answered; design: the level's",
    "share of the 128."
  )),
  col_names = c("Level", "Reference", "Vignettes", "Share", "Design"),
  panels = c(attribute_sizes, "Sample" = 2)
)
# The largest gap between a level's share of the answered vignettes and of the
# design, in points (the text says how close the draw came to the design)
design_gaps <- numeric(0)
for (attribute_name in design_attributes) {
  attribute_levels <- DESIGN_LEVELS$level[DESIGN_LEVELS$attribute == attribute_name]
  for (level_value in attribute_levels) {
    design_gaps <- c(design_gaps, abs(
      mean(answered[[attribute_name]] == level_value) -
        mean(design_vignettes[[attribute_name]] == level_value)
    ))
  }
}
numbers["gapDesignLargest"] <- fmt_num(100 * max(design_gaps), 1)
exhibits <- bind_rows(exhibits, exhibit_row(
  "data", id, "table", "The attributes of the vignettes", "main"
))

# 3. From the invitation to the sample -----------------------------------------
# One table from the invitation to the sample of the models, by profession: the
# invited by mailing list and their shares, the persons who started and each
# step of 02_define_sample.R on top of the one before, the sample's shares, and
# the response rates. Until 2026-12-20 two tables, tab_sample_flow (with a
# column per arm) and tab_response (the rates and shares by profession); merged,
# without the arms, so that every number of the text on who responded is in one
# table (Max, 2026-12-20, paper/exhibit_changes.md A1 and A2). The arms have a
# table of their own (tab_arm_assignment, section 4).
answered_per_person <- vignettes %>%
  group_by(resp_uid) %>%
  summarise(n_answered = sum(!is.na(vig_rec))) %>%
  ungroup()
# coalesce(): the first value that is not NA, here 0 for a person without a
# vignette
persons <- experts %>%
  left_join(answered_per_person, by = "resp_uid", relationship = "one-to-one") %>%
  mutate(n_answered = coalesce(n_answered, 0L),
         profession = as.character(expert_group),
         arm = as.character(arm))
stopifnot(nrow(persons) == nrow(experts))
steps <- list(
  "Persons who started (one attempt per person)" = rep(TRUE, nrow(persons)),
  "Completed" = persons$is_complete
)
steps[["With a profession"]] <- steps[["Completed"]] & !is.na(persons$profession)
steps[["With a district (NUTS 3)"]] <- steps[["With a profession"]] &
  !is.na(persons$nuts3)
steps[["With a group (Q6a)"]] <- steps[["With a district (NUTS 3)"]] &
  !is.na(persons$arm)
steps[["With an answered vignette: the sample"]] <-
  steps[["With a group (Q6a)"]] & persons$n_answered > 0
# The sample of 02_define_sample.R, step by step
stopifnot(sum(steps[[length(steps)]]) == nrow(sample),
          all(persons$resp_uid[steps[[length(steps)]]] %in% sample$resp_uid))
flow_counts <- integer(0)
for (step_name in names(steps)) {
  flow_counts[step_name] <- sum(steps[[step_name]])
}
stopifnot(all(unname(flow_counts) == tail(flow_of_sample$flow$n, length(steps))))
# The invited of a profession are those of its mailing list; from the persons
# who started on, the profession is the answer to Q2. Every address of the
# frame is on one list, so the lists add up to the invited.
invited_by_list <- integer(0)
for (g in EXPERT_GROUPS) {
  invited_by_list[g] <- sum(frame$expert_group == g)
}
stopifnot(sum(invited_by_list) == nrow(frame))

flow_cells <- tibble(
  step = c("Invited (persons on the mailing lists)", "Share of the invited",
           "Questionnaires started", names(steps), "Share of the sample",
           "Started per invited", "Completed per invited"),
  all = c(fmt_int(nrow(frame)), "", fmt_int(n_started), fmt_int(flow_counts), "",
          fmt_pct(nrow(persons) / nrow(frame)),
          fmt_pct(sum(persons$is_complete) / nrow(frame)))
)
for (g in EXPERT_GROUPS) {
  of_profession <- persons$profession %in% g
  counts <- integer(0)
  for (step_name in names(steps)) {
    counts[step_name] <- sum(steps[[step_name]] & of_profession)
  }
  flow_cells[[g]] <- c(
    fmt_int(invited_by_list[[g]]), fmt_pct(invited_by_list[[g]] / nrow(frame)), "",
    fmt_int(counts), fmt_pct(sum(sample$profession == g) / nrow(sample)),
    fmt_pct(sum(of_profession) / invited_by_list[[g]]),
    fmt_pct(sum(of_profession & persons$is_complete) / invited_by_list[[g]])
  )
  numbers[paste0("nInvited", NUMBER_KEYS_PROFESSION[[g]])] <-
    fmt_int(invited_by_list[[g]])
  numbers[paste0("shareInvited", NUMBER_KEYS_PROFESSION[[g]])] <-
    fmt_pct(invited_by_list[[g]] / nrow(frame))
  numbers[paste0("nExperts", NUMBER_KEYS_PROFESSION[[g]])] <-
    fmt_int(sum(sample$profession == g))
  numbers[paste0("shareExperts", NUMBER_KEYS_PROFESSION[[g]])] <-
    fmt_pct(sum(sample$profession == g) / nrow(sample))
}
flow_cells$step <- latex_text(flow_cells$step)
id <- "tab_sample_flow"
table_custom(
  flow_cells, file.path(EXHIBITS_DIR, exhibit_path(id, "table")),
  # Until 2026-12-09 the note said: "From the invitation to the sample of the
  # models. Invited: an e-mail address of the lists once. Questionnaires started:
  # every attempt; from the next row on, one attempt per person. Profession: by
  # the mailing list among the invited, by the answer to Q2 from the persons on; a
  # person who ticks several categories gets one profession, HVAC before chimney
  # sweeps before energy advice, and a person who left before Q2 or ticked nothing
  # has none, so the columns of the professions do not add up to all experts
  # before the row of the profession. Arm: from the answer on district heating in
  # the area (Q6a), asked before the vignettes and not randomised, so nobody is
  # invited into an arm, and a person who left before Q6a has none. District: the
  # NUTS 3 region of the firm's postcode (Q0). By group, the denominator is the
  # mailing list and the numerator the answer to Q2: there are no token lists, so
  # a response cannot be matched to its list." Until 2026-12-20 it said: "From the
  # invitation to the sample of the models. Invited: each address on the lists
  # once. Started: every attempt; below it, one per person. Profession: by the
  # mailing list among the invited, by Q2 from there on; several ticked: HVAC,
  # then chimney sweeps, then energy advice. Arm: by Q6a, not randomised.
  # District: NUTS 3 of the firm's postcode." The note of tab_response, merged
  # into this table, said: "Persons: each address once, one attempt each; rates
  # per invited person. By profession a rate mixes response and classification:
  # the list in the denominator, Q2 in the numerator, as there are no token
  # lists. Share: of the professions among the invited and the completed. [x]% of
  # the invited had a t-online address, which Telekom may have blocked."
  # A person who ticked several categories of Q2 counts as HVAC before chimney
  # sweeps before energy advice (tab_cleaning_professions of 04)
  notes = latex_text(paste(
    "Invited: each address once, on its first list. Started: every attempt; below,",
    "one per person, by profession from Q2 (HVAC before sweeps before advice). By",
    "profession, rates mix response with classification, as no token links an",
    "answer to its list. District: NUTS 3 of the firm's postcode.",
    paste0(fmt_num(100 * mean(frame$is_tonline), 1), "%"),
    "of the invited had a t-online address, possibly blocked by Telekom."
  )),
  col_names = c("", "All", multiline_header(GROUP_LABELS_SHORT[EXPERT_GROUPS], 10)),
  header = c(" " = 2, "Profession" = length(EXPERT_GROUPS)),
  panels = c("The mailing lists" = 2, "From the start to the sample" = 1 + length(steps),
             "Shares and response" = 3)
)
exhibits <- bind_rows(exhibits, exhibit_row(
  "data", id, "table", "Who responded? From the invitation to the sample", "main"
))
numbers["nInvited"] <- fmt_int(nrow(frame))
numbers["nStarted"] <- fmt_int(n_started)
numbers["nPersons"] <- fmt_int(nrow(persons))
numbers["nCompleted"] <- fmt_int(sum(persons$is_complete))
numbers["nExperts"] <- fmt_int(nrow(sample))
numbers["nExpertsFw"] <- fmt_int(sum(sample$arm == "fw"))
numbers["nExpertsNofw"] <- fmt_int(sum(sample$arm == "nofw"))
numbers["nAnswers"] <- fmt_int(nrow(answers))
numbers["nAnswersFw"] <- fmt_int(sum(answers$arm == "fw"))
numbers["nAnswersNofw"] <- fmt_int(sum(answers$arm == "nofw"))
numbers["responseRateCompleted"] <- fmt_pct(sum(persons$is_complete) / nrow(frame))
numbers["responseRateStarted"] <- fmt_pct(nrow(persons) / nrow(frame))
numbers["shareExpertsFw"] <- fmt_pct(mean(sample$arm == "fw"))
numbers["shareTonline"] <- fmt_pct(mean(frame$is_tonline))

# 4. Who the experts are, and how the groups differ ----------------------------
# Every characteristic of the main model as the model uses it, before a blank is
# filled, but the stated prices in cents, and the employees and the households
# advised as the numbers answered, where the models take logs (Max, 2026-12-16:
# log(1 + x) hides how large the number is). The tails of both are uncut, as in
# the models, so a few large firms can make up most of the mean and the SD: a row
# of its own gives the median (Claude's proposal, agreed by Max, 2026-12-16). A
# number of households above HOUSEHOLDS_MAX counts as a blank, as in the models
# (Max, 2026-12-18).
# Max, 2026-12-20 (paper/exhibit_changes.md A3 to A9, B6): the three tables of
# the characteristics (by profession, by group, and the sample against
# break-offs in 04; until 2026-12-21 the completers against break-offs) show
# the same rows in the same order with the same labels,
# as far as each holds them; the revenue classes of Q4 as answered (Model 2
# takes the log of the middle of the class since 2026-12-24); the
# share in the DH-available group by profession; the service area in Q6's four
# bands, where the models join the last two (SERVICE_AREA_BANDS of the
# cleaning), with "offers none" and "other" blank, as in the models; each
# carrier's expected price in Q17's categories as the models take them, the two
# falls together; and, so that the tables fit the width of a page, a number's SD
# in parentheses beside its mean, and the share blank in one column for all
# experts. Until then each group had columns Mean, SD and Blank, the expected
# prices showed only the share expecting a rise, and tab_arms gave the
# normalised difference of the groups.
# kind: "num" a mean with its SD; "median" the median; "dummy" the share of
# ones; "level" the share of an answer; "expectation" the share of a category of
# Q17 (EXPECTATION_CATEGORY). A share is among those who answered; "Blank" is
# the share of the experts who left the question blank.
# among: the experts a row describes, where it is not all of them. The
# households advised (Q10a), routed, among the experts who were asked: the
# chimney sweeps and the energy advisers whom Q2 routed to it; the energy
# advisers not asked, among the energy advisers (Max, 2026-12-14). Both are
# "--" for the HVAC installers, whose term the models set to the arm's mean.
q6_bands <- c("bis 20 km", "bis 50 km", "bis 100 km", "bundesweit")
expectation_levels <- c("fall", "no change", "small rise", "large rise")
expectation_labels <- c("Lower", "About the same", "Up to 10% higher",
                        "More than 10% higher")
stopifnot(all(q6_bands %in% names(RADIUS_LABELS)),
          setequal(expectation_levels, EXPECTATION_CATEGORY))
sample <- sample %>%
  mutate(service_area_q6 = if_else(as.character(firm_radius_recoded) %in% q6_bands,
                                   as.character(firm_radius_recoded), NA_character_),
         in_dh_group = as.numeric(arm == "fw"))
characteristic_rows <- bind_rows(
  tribble(
    ~panel,        ~variable,              ~kind,   ~level,              ~label,                         ~digits,
    "The expert",  "age",                  "num",   NA,                  "Age (years, Q21)",             1,
    "The expert",  "years_since_training", "num",   NA,                  "Years since training (Q23)",   1,
    "The expert",  "education_group",      "level", "University degree", "University degree (Q22)",      1,
    "The expert",  "hp_course",            "dummy", NA,                  "Course on heat pumps (Q24)",   1
  ),
  # Since 2026-12-24 "not stated" is a blank, in the column Blank, and the
  # shares are among those who stated a heating; until then it was a level with
  # "other" ("Other or not stated"). The same for a course on heat pumps, where
  # an expert who answered neither of its two items of Q24 is a blank and
  # counted as "no course" until then (Max, 2026-12-24)
  tibble(panel = "Heating at home (Q20)", variable = "own_heating_group",
         kind = "level", level = OWN_HEATING_LEVELS,
         label = c("Conventional", "Heat pump", "Other renewable", "Other"),
         digits = 1),
  tribble(
    ~panel,      ~variable,               ~kind,    ~level, ~label,                             ~digits,
    "The firm",  "is_owner",              "dummy",  NA,     "Owner or managing director (Q0a)", 1,
    "The firm",  "firm_employees_valid",  "num",    NA,     "Employees (Q3)",                   0,
    "The firm",  "firm_employees_valid",  "median", NA,     "Employees, median",                0,
    "The firm",  "private_main_customer", "dummy",  NA,     "Private households first (Q7)",    1,
    "The firm",  "in_dh_group",           "dummy",  NA,     "DH-available group (Q6a)",         1
  ),
  tribble(
    ~panel,                                 ~variable,              ~kind,    ~level, ~label,                       ~digits,
    "Households advised last year (Q10a)",  "adv_households_valid", "num",    NA,     "Of those asked",             0,
    "Households advised last year (Q10a)",  "adv_households_valid", "median", NA,     "Median, of those asked",     0,
    "Households advised last year (Q10a)",  "households_not_asked", "dummy",  NA,     "Energy advisers not asked",  1
  ),
  tibble(panel = "Revenue, last fiscal year (Q4)", variable = "firm_revenue",
         kind = "level", level = names(REVENUE_LABELS),
         label = unname(REVENUE_LABELS), digits = 1),
  tibble(panel = "Service area (Q6)", variable = "service_area_q6", kind = "level",
         level = q6_bands, label = unname(RADIUS_LABELS[q6_bands]), digits = 1),
  tibble(panel = "Stated price, cents per kWh (Q15)",
         variable = paste0("price_", ARM_FUELS$fw, "_kwh"), kind = "num",
         level = NA, label = unname(FUEL_LABELS[ARM_FUELS$fw]), digits = 1)
)
for (fuel in ARM_FUELS$fw) {
  characteristic_rows <- bind_rows(characteristic_rows, tibble(
    panel = paste0(FUEL_LABELS[[fuel]], ": price in five years (Q17)"),
    variable = paste0("pexp_", fuel), kind = "expectation",
    level = expectation_levels, label = expectation_labels, digits = 1
  ))
}
characteristic_rows <- bind_rows(characteristic_rows, tibble(
  panel = "The district", variable = "hdd", kind = "num", level = NA,
  label = paste0("Heating degree days, ", HDD_YEAR), digits = 0
)) %>%
  mutate(among = case_when(
    variable == "adv_households_valid" ~ "asked Q10a",
    variable == "households_not_asked" ~ "energy advisers",
    TRUE ~ NA_character_
  ),
  # The stated prices and the expected prices go to tables of their own, so
  # that each table fits a portrait page (Max, 2026-12-20, B6: page-width
  # tables; with them in one table, it was about a fifth too tall)
  part = if_else(startsWith(variable, "price_") | startsWith(variable, "pexp_"),
                 "prices", "experts"))
profession_rows <- tibble(panel = "Profession (Q2)", variable = "expert_group",
                          kind = "level", level = EXPERT_GROUPS,
                          label = EXPERT_GROUPS, digits = 1, among = NA_character_,
                          part = "experts")

#' The statistics of each row of a table of the experts, for one group of
#' experts: n (answered), mean (a share for the rows of shares, the median for the
#' rows of a median), sd (NA for a share or a median), blank (the share who left
#' it blank), each among the experts of the row's `among`; NA where the group has
#' none of them
describe_experts <- function(data, rows) {
  stats <- tibble()
  is_asked_q10a <- data$expert_group %in% "Chimney sweeps" |
    data$households_not_asked %in% 0
  for (k in seq_len(nrow(rows))) {
    values <- data[[rows$variable[k]]]
    if (rows$among[k] %in% "asked Q10a") {
      values <- values[is_asked_q10a]
    } else if (rows$among[k] %in% "energy advisers") {
      values <- values[data$expert_group %in% "Energy advisers"]
    }
    if (rows$kind[k] == "level") {
      # NA stays NA: the share is among those who answered
      values <- as.numeric(as.character(values) == rows$level[k])
    } else if (rows$kind[k] == "expectation") {
      category <- unname(EXPECTATION_CATEGORY[as.character(values)])
      values <- if_else(is.na(category), NA_real_,
                        as.numeric(category == rows$level[k]))
    } else {
      values <- as.numeric(values)
    }
    n_answered <- sum(!is.na(values))
    n_described <- length(values)
    centre <- NA_real_
    if (n_answered > 0 && rows$kind[k] == "median") {
      centre <- median(values, na.rm = TRUE)
    } else if (n_answered > 0) {
      centre <- mean(values, na.rm = TRUE)
    }
    stats <- bind_rows(stats, tibble(
      n = n_answered,
      mean = centre,
      sd = if_else(rows$kind[k] == "num" & n_answered > 1, sd(values, na.rm = TRUE),
                   NA_real_),
      blank = if_else(n_described > 0, 1 - n_answered / n_described, NA_real_)
    ))
  }
  stats
}

#' Each number with the digits of its row: fmt_num() takes one number of digits
#' for all values, as formatC() does
number_text <- function(x, digits) {
  out <- character(length(x))
  for (k in seq_along(x)) {
    out[k] <- fmt_num(x[k], digits[k])
  }
  out
}

#' The cell of each row: a mean with its SD in parentheses, a median, or a
#' share; "--" where nobody answered
stat_text <- function(stats, rows) {
  out <- if_else(rows$kind %in% c("num", "median"), number_text(stats$mean, rows$digits),
                 fmt_pct(stats$mean))
  has_sd <- rows$kind == "num" & !is.na(stats$sd)
  out[has_sd] <- paste0(out[has_sd], " (",
                        number_text(stats$sd[has_sd], rows$digits[has_sd]), ")")
  out
}

# EXPECTATION_CATEGORY knows every answer of Q17 (02_define_sample.R stops
# otherwise), so a category is never read from an unknown answer
groups <- c(ALL_EXPERTS, EXPERT_GROUPS)
expert_cells <- tibble(label = latex_text(characteristic_rows$label))
expert_stats <- list()
for (group in groups) {
  in_group <- sample
  if (group != ALL_EXPERTS) {
    in_group <- sample %>%
      filter(profession == group)
  }
  stats <- describe_experts(in_group, characteristic_rows)
  expert_stats[[group]] <- stats
  expert_cells[[group]] <- stat_text(stats, characteristic_rows)
}
expert_cells$blank <- fmt_pct(expert_stats[[ALL_EXPERTS]]$blank)
sample_row <- tibble(label = "Experts")
for (group in groups) {
  n_group <- if_else(group == ALL_EXPERTS, nrow(sample),
                     sum(sample$profession == group))
  sample_row[[group]] <- fmt_int(n_group)
}
sample_row$blank <- ""
# Until 2026-12-09 the note said: "Every characteristic of the expert and the
# firm in the main model, before a blank is filled. Mean, or the share among
# those who answered; SD for a number; Blank: the share of the experts who left
# the question blank, which the models fill with the arm's mean or share, or code
# as a dummy (a price, an expected change); a blank course counts as none, and a
# blank heating at home is in the group 'other or not stated', which the models
# count with a gas or oil heating. The price the expert states for each energy
# carrier, in cents per kWh; the models take its log. Expects a rise: the price in
# five years, against the start of 2026, higher by up to 10% or by more (Q17).
# Every question but the profession, Q0a, Q3, Q6 and the degree days (of the
# district of the postcode) was asked after the vignettes."
# Until 2026-12-14 the note said: "Model 2's characteristics before blanks are
# filled: mean or share of those who answered, SD for a number, and the share
# blank. Prices in cents per kWh. Expects a rise: in five years (Q17). All but
# the profession, Q0a, Q3, Q6 and the degree days were asked after the
# vignettes."
# Until 2026-12-18 it said: "Model 2's characteristics before blanks are filled:
# mean, share or median of those who answered, SD for a number, and the share
# blank. Prices in cents per kWh. Expects a rise: in five years (Q17). All but the
# profession, Q0a, Q3, Q6 and the degree days were asked after the vignettes."
# Until 2026-12-20 it said: "Model 2's characteristics before blanks are filled:
# mean, share or median, SD for a number, share blank. Households advised: an
# answer above 5,000 is blank. Prices: cents per kWh. Expects a rise: in five
# years (Q17). All but the profession, Q0a, Q3, Q6 and the degree days were
# asked after the vignettes."
# The rows of the households say among whom they are taken, as the note has no
# room for it (60 words, tests/test_note_length.R)
characteristic_notes <- c(
  # Until the review of 2026-12-20: "Before blanks are filled: mean (SD), median
  # or share of those who answered; Blank: share of all experts who left it
  # blank. Households advised: above 5,000 is blank. Q4 is in no model; the
  # models join the last two bands of Q6. Q0a, Q2 to Q6a and the degree days
  # preceded the vignettes." The rows of Q10a take Blank among those asked, and
  # Q6's "offers none" and "other" count as blank (r-reviewer). Until
  # 2026-12-24 it said "Q4: in no model."; since then Model 2 holds the log of
  # the middle of the revenue class (Max), and three words went elsewhere to
  # keep the note within 60.
  experts = paste(
    "Of those who answered: mean (SD), median or share; Blank: share left blank",
    "(Q10a: those asked). Households advised above",
    formatC(HOUSEHOLDS_MAX, format = "d", big.mark = ","), "are blank. Q6: offers",
    "none or other is blank; models join its last two bands. Q4: models take its",
    "class's middle, in logs. Q0a to Q6a and the degree days preceded the",
    "vignettes."
  ),
  prices = paste(
    "Of those who answered: mean (SD) or share; Blank: share of all experts who",
    "left it blank. Prices: cents per kWh, as stated",
    "(Q15). Price in five years (Q17): its answers as the models group them, the",
    "two falls together. Asked after the vignettes."
  )
)
# The ids and titles of the two parts
characteristic_tables <- tribble(
  ~part,     ~id,                  ~arm_id,            ~title,
  ~arm_title,
  "experts", "tab_experts",        "tab_arms",         "Who are the experts?",
  "How do the experts of the DH-available and the no-DH group differ?",
  "prices",  "tab_experts_prices", "tab_arms_prices",
  "Which energy prices do the experts state and expect?",
  "How do the stated and expected prices of the two groups differ?"
)
for (k in seq_len(nrow(characteristic_tables))) {
  in_part <- characteristic_rows$part == characteristic_tables$part[k]
  # rle(): the runs of equal panels, in their order, as the sizes of the panels;
  # setNames(): the sizes, with the panels as names
  panel_runs <- rle(characteristic_rows$panel[in_part])
  id <- characteristic_tables$id[k]
  table_custom(
    bind_rows(expert_cells[in_part, ], sample_row),
    file.path(EXHIBITS_DIR, exhibit_path(id, "table")),
    notes = latex_text(paste(note_start(sample),
                             characteristic_notes[[characteristic_tables$part[k]]])),
    col_names = c("", "All", GROUP_LABELS_SHORT[EXPERT_GROUPS], "Blank"),
    panels = c(setNames(panel_runs$lengths, latex_text(panel_runs$values)),
               "Sample" = 1)
  )
  exhibits <- bind_rows(exhibits, exhibit_row(
    "data", id, "table", characteristic_tables$title[k], "main"
  ))
}
# The numbers of the text on the professions (Max, 2026-12-20)
#' The statistic of the row with this variable (and level or kind) in a group
row_stat <- function(stats, variable, level = NA, kind = NA) {
  is_row <- characteristic_rows$variable == variable
  if (!is.na(level)) {
    is_row <- is_row & characteristic_rows$level %in% level
  }
  if (!is.na(kind)) {
    is_row <- is_row & characteristic_rows$kind == kind
  }
  stopifnot(sum(is_row) == 1)
  stats$mean[is_row]
}
fuel_keys <- c(gas = "Gas", pellet = "Pellet", hpelec = "Electricity", dh = "District")
stopifnot(setequal(names(fuel_keys), ARM_FUELS$fw))
for (group in groups) {
  key <- "All"
  if (group != ALL_EXPERTS) {
    key <- NUMBER_KEYS_PROFESSION[[group]]
  }
  stats <- expert_stats[[group]]
  numbers[paste0("medianEmployees", key)] <-
    fmt_num(row_stat(stats, "firm_employees_valid", kind = "median"), 0)
  numbers[paste0("shareUniversity", key)] <-
    fmt_pct(row_stat(stats, "education_group", level = "University degree"), 0)
  numbers[paste0("shareHeatPumpHome", key)] <-
    fmt_pct(row_stat(stats, "own_heating_group", level = "Heat pump"), 0)
  numbers[paste0("shareAreaWide", key)] <-
    fmt_pct(row_stat(stats, "service_area_q6", level = "bis 100 km") +
              row_stat(stats, "service_area_q6", level = "bundesweit"), 0)
  # One decimal, as ¶4 of the paper quotes it (Max, 2026-12-21; until then none)
  numbers[paste0("shareRevenueLow", key)] <-
    fmt_pct(row_stat(stats, "firm_revenue", level = names(REVENUE_LABELS)[1]), 1)
  numbers[paste0("shareDistrictGroup", key)] <- fmt_pct(row_stat(stats, "in_dh_group"), 0)
  numbers[paste0("shareOwner", key)] <- fmt_pct(row_stat(stats, "is_owner"), 0)
  numbers[paste0("sharePrivateFirst", key)] <-
    fmt_pct(row_stat(stats, "private_main_customer"), 0)
  numbers[paste0("shareCourse", key)] <- fmt_pct(row_stat(stats, "hp_course"), 0)
  for (fuel in names(fuel_keys)) {
    variable <- paste0("pexp_", fuel)
    numbers[paste0("shareRise", fuel_keys[[fuel]], key)] <- fmt_pct(
      row_stat(stats, variable, level = "small rise") +
        row_stat(stats, variable, level = "large rise"), 0
    )
  }
  # The households advised were asked of the energy advisers and chimney sweeps
  if (group != "HVAC installers") {
    numbers[paste0("medianHouseholds", key)] <-
      fmt_num(row_stat(stats, "adv_households_valid", kind = "median"), 0)
  }
}

# The groups side by side, with the profession first (Max, 2026-12-20: no
# normalised difference, A6). Until then a column gave the normalised difference
# of the means, over the root of the mean of the two variances (Imbens and
# Wooldridge 2009), for a share p(1 - p). The row of the DH-available group is
# left out, as it is the group.
arm_rows <- bind_rows(profession_rows, characteristic_rows) %>%
  filter(variable != "in_dh_group")
arm_cells <- tibble(label = latex_text(arm_rows$label))
arm_stats <- list()
for (arm_code in ARMS) {
  in_arm <- sample %>%
    filter(arm == arm_code)
  arm_stats[[arm_code]] <- describe_experts(in_arm, arm_rows)
  arm_cells[[arm_code]] <- stat_text(arm_stats[[arm_code]], arm_rows)
}
arm_cells$blank <- fmt_pct(describe_experts(sample, arm_rows)$blank)
arm_sample_row <- tibble(label = "Experts")
for (arm_code in ARMS) {
  arm_sample_row[[arm_code]] <- fmt_int(sum(sample$arm == arm_code))
}
arm_sample_row$blank <- ""
# Until 2026-12-09 the note of tab_arms said: "The arm follows from the answer
# on district heating in the area (Q6a): district heating available or planned
# leads to the arm with the option. It is not randomised, so a difference
# between the arms mixes the options with the kind of expert. Normalised
# difference: the difference of the means over the root of the mean of the two
# variances; above 0.25 in absolute value is a large difference (Imbens and
# Wooldridge 2009); -- : no variance in either arm." and the note of
# tab_experts. Until 2026-12-20 it said: "Arm: district heating available or
# planned in the area (Q6a), not randomised. Normalised difference: of the
# means, over the root of the mean variance; above 0.25 in absolute value is
# large (Imbens and Wooldridge 2009); --: no variance. Rows as in the table of
# the experts."
arm_notes <- c(
  experts = paste("Rows, cells and Blank as in the table of the experts, with the",
                  "profession first and without the row of the group."),
  prices = paste("Rows, cells and Blank as in the table of the experts' stated and",
                 "expected prices.")
)
for (k in seq_len(nrow(characteristic_tables))) {
  in_part <- arm_rows$part == characteristic_tables$part[k]
  panel_runs <- rle(arm_rows$panel[in_part])
  id <- characteristic_tables$arm_id[k]
  table_custom(
    bind_rows(arm_cells[in_part, ], arm_sample_row),
    file.path(EXHIBITS_DIR, exhibit_path(id, "table")),
    notes = latex_text(paste(
      note_start(sample), "Group: district heating available or planned in the",
      "service area (Q6a), not randomized.",
      arm_notes[[characteristic_tables$part[k]]]
    )),
    col_names = c("", multiline_header(ARM_LABELS[ARMS], width = 6), "Blank"),
    panels = c(setNames(panel_runs$lengths, latex_text(panel_runs$values)),
               "Sample" = 1)
  )
  exhibits <- bind_rows(exhibits, exhibit_row(
    "data", id, "table", characteristic_tables$arm_title[k], "main"
  ))
}
# The gaps between the groups in the shares of the professions, in points, with
# their sign, so that a rerun that reverses a gap cannot leave a sentence with
# the wrong direction unseen (r-reviewer, 2026-12-20). Each in the direction of
# the sentence that quotes it (Max, 2026-12-21), so that it prints positive
# now: in ¶10 of the paper the no-DH group has a higher share of chimney sweeps
# (no-DH less DH-available) and a lower share of energy advisers (DH-available
# less no-DH). The HVAC installers, whom no sentence quotes, keep no-DH less
# DH-available. Until 2026-12-21 every gap was no-DH less DH-available.
gap_first_group <- c(Adv = "fw", Hvac = "nofw", Sweep = "nofw")
for (g in EXPERT_GROUPS) {
  is_row <- arm_rows$variable == "expert_group" & arm_rows$level %in% g
  profession_key <- NUMBER_KEYS_PROFESSION[[g]]
  first_group <- gap_first_group[[profession_key]]
  second_group <- setdiff(ARMS, first_group)
  numbers[paste0("gapArms", profession_key)] <- fmt_num(
    100 * (arm_stats[[first_group]]$mean[is_row] -
             arm_stats[[second_group]]$mean[is_row]), 1
  )
}

# How the group follows from Q6a (Max, 2026-12-20, A6): the answers of the
# sample, by profession, with the group each leads to. Everyone in the sample
# answered Q6a, as the group requires it.
# The sample takes the group from the vignettes the expert saw (vig_arm), not
# from Q6a, so an expert of the sample could lack an answer to Q6a: such
# experts get a row of their own, which appears only if there are any
q6a_answer <- coalesce(as.character(sample$firm_dh_in_area), "Not answered")
q6a_labels <- DISTRICT_HEATING_LABELS
if (any(q6a_answer == "Not answered")) {
  q6a_labels <- c(q6a_labels, "Not answered" = "Not answered")
}
q6a_levels <- names(q6a_labels)
stopifnot(all(q6a_answer %in% q6a_levels))
# The group column shows the groups the experts with each answer are in: one
# group per answer if the routing worked as planned
q6a_group <- character(0)
for (q6a_level in q6a_levels) {
  arms_found <- intersect(ARMS, sample$arm[q6a_answer == q6a_level])
  q6a_group[q6a_level] <- paste(ARM_LABELS[arms_found], collapse = " and ")
}
assignment_cells <- tibble(label = latex_text(unname(q6a_labels)),
                           group = unname(q6a_group))
for (group in groups) {
  in_group <- sample
  if (group != ALL_EXPERTS) {
    in_group <- sample %>%
      filter(profession == group)
  }
  group_answers <- coalesce(as.character(in_group$firm_dh_in_area), "Not answered")
  shares <- numeric(0)
  for (q6a_level in q6a_levels) {
    shares[q6a_level] <- mean(group_answers == q6a_level)
  }
  assignment_cells[[group]] <- fmt_pct(shares)
}
assignment_sample_row <- tibble(label = "Experts", group = "")
for (group in groups) {
  assignment_sample_row[[group]] <- fmt_int(
    if_else(group == ALL_EXPERTS, nrow(sample), sum(sample$profession == group))
  )
}
id <- "tab_arm_assignment"
table_custom(
  bind_rows(assignment_cells, assignment_sample_row),
  file.path(EXHIBITS_DIR, exhibit_path(id, "table")),
  notes = latex_text(paste(
    note_start(sample), "Q6a, asked before the vignettes: district heating in the",
    "firm's service area. Shares of the experts. Group: the group of the experts",
    "with that answer; the DH-available group saw district heating among the options",
    "of every vignette. The groups were not drawn at random."
  )),
  col_names = c("Answer to Q6a", "Group", "All", GROUP_LABELS_SHORT[EXPERT_GROUPS]),
  align = c("l", "l", "r", "r", "r", "r"),
  panels = c("Share of the experts" = length(q6a_levels), "Sample" = 1)
)
exhibits <- bind_rows(exhibits, exhibit_row(
  "data", id, "table", "How does the answer to Q6a set the group?", "appendix"
))
numbers["shareDistrictAvailable"] <- fmt_pct(mean(q6a_answer == q6a_levels[1]))
numbers["shareDistrictPlanned"] <- fmt_pct(mean(q6a_answer == q6a_levels[2]))

# 5. Where the experts are -----------------------------------------------------
# The federal state of the NUTS 3 code of the postcode (02_define_sample.R)
experts_per_state <- sample %>%
  count(state = as.character(bundesland), name = "value") %>%
  mutate(label = fmt_int(value))
share_fw <- state_means(sample, as.numeric(sample$arm == "fw"), digits = 0,
                        percent = TRUE)
map_left <- plot_state_map(experts_per_state, "Experts")
# The legend named the group "With the\noption" until 2026-12-20 (Max: the
# DH-available group, paper/exhibit_changes.md B5)
map_right <- plot_state_map(share_fw, "DH-available\ngroup",
                            legend_labels = label_percent(accuracy = 1))
# patchwork: the two maps side by side
plot <- map_left | map_right
id <- "map_experts"
save_figure(plot, file.path(EXHIBITS_DIR, exhibit_path(id, "map")), size = "map_pair")
exhibits <- bind_rows(exhibits, exhibit_row(
  "data", id, "map", "Where are the experts from?", "main",
  note = paste(
    # Until 2026-12-20: "right: the share with the district-heating option (Q6a)"
    note_start(sample), "By the federal state of the firm's postcode. Left: the",
    "experts; right: the share in the DH-available group (Q6a). Grey and",
    "\"–\": no expert."
  )
))

# 6. The recommendations -------------------------------------------------------
# A bar for all experts and one per profession, a panel per group of experts
recommendation_answers <- bind_rows(
  answered %>%
    transmute(resp_uid, panel = arm_label, bar = ALL_EXPERTS, segment = technology),
  answered %>%
    transmute(resp_uid, panel = arm_label, bar = as.character(profession),
              segment = technology)
) %>%
  mutate(bar = factor(bar, levels = c(ALL_EXPERTS, EXPERT_GROUPS)),
         segment = factor(segment, levels = technology_order))
bars <- stack_answers(recommendation_answers)
plot <- plot_stacked_shares(bars, TECHNOLOGY_COLOURS, "Share of the answered vignettes")
id <- "fig_recommendations"
save_figure(plot, file.path(EXHIBITS_DIR, exhibit_path(id, "figure")))
exhibits <- bind_rows(exhibits, exhibit_row(
  "data", id, "figure", "Which technology do the experts recommend?", "main",
  note = paste(
    # Until 2026-12-20: "Their answered vignettes, per arm and profession; n:
    # vignettes. District heating is no option in the arm without it. ..."
    note_start(sample), "Their answered vignettes, per group and profession; n:",
    "vignettes. District heating is no option in the no-DH group. No",
    "recommendation: the seventh option, chosen with a text."
  )
))
# The shares of the figure as numbers of the text (Max, 2026-12-20,
# paper/exhibit_changes.md C): shareRec<answer><bar><group>, the bar All or a
# profession; Renewable: the heat pump, the hybrid and the pellet heating and
# district heating together, as in the text. District heating only in the
# DH-available group, where it was an option.
renewable_answers <- c("Wärmepumpe", "Hybridheizung", "Pelletheizung", "Fernwärme")
stopifnot(all(renewable_answers %in% names(NUMBER_KEYS_ANSWER)),
          all(answered$vig_rec %in% names(NUMBER_KEYS_ANSWER)))
bar_keys <- c(NUMBER_KEYS_PROFESSION[EXPERT_GROUPS], All = "All")
names(bar_keys)[length(bar_keys)] <- ALL_EXPERTS
for (arm_code in ARMS) {
  for (bar_name in names(bar_keys)) {
    in_bar <- answered %>%
      filter(arm == arm_code)
    if (bar_name != ALL_EXPERTS) {
      in_bar <- in_bar %>%
        filter(profession == bar_name)
    }
    suffix <- paste0(bar_keys[[bar_name]], NUMBER_KEYS_ARM[[arm_code]])
    for (answer in names(NUMBER_KEYS_ANSWER)) {
      if (answer == "Fernwärme" && arm_code == "nofw") {
        next
      }
      numbers[paste0("shareRec", NUMBER_KEYS_ANSWER[[answer]], suffix)] <-
        fmt_pct(mean(in_bar$vig_rec == answer), 0)
    }
    numbers[paste0("shareRecRenewable", suffix)] <-
      fmt_pct(mean(in_bar$vig_rec %in% renewable_answers), 0)
  }
}

# The share of each recommendation at each level of each attribute: the raw
# answer to question 1. One bar per level, the attributes in rows of panels.
attribute_answers <- tibble()
for (attribute_name in design_attributes) {
  attribute_levels <- DESIGN_LEVELS %>%
    filter(attribute == attribute_name)
  level_labels <- attribute_levels$level_label
  names(level_labels) <- attribute_levels$level
  attribute_answers <- bind_rows(attribute_answers, tibble(
    resp_uid = answered$resp_uid, panel = answered$arm_label,
    attribute = attribute_levels$attribute_label[1],
    bar = label_of(answered[[attribute_name]], level_labels, attribute_name),
    segment = answered$technology
  ))
}
attribute_bars <- attribute_answers %>%
  group_by(panel, attribute, bar) %>%
  mutate(n_bar = n()) %>%
  group_by(panel, attribute, bar, segment, n_bar) %>%
  summarise(n = n()) %>%
  ungroup() %>%
  mutate(share = n / n_bar,
         attribute = factor(attribute, levels = unique(DESIGN_LEVELS$attribute_label)),
         bar = factor(bar, levels = rev(DESIGN_LEVELS$level_label)),
         segment = factor(segment, levels = technology_order))
# position_stack(reverse = TRUE): the first technology at the left. space =
# "free_y": each row of panels as tall as its levels need. switch = "y": the
# attributes to the left.
plot <- ggplot(attribute_bars, aes(x = share, y = bar, fill = segment)) +
  geom_col(width = 0.75, colour = "white", linewidth = 0.2,
           position = position_stack(reverse = TRUE)) +
  facet_grid(attribute ~ panel, scales = "free_y", space = "free_y", switch = "y",
             labeller = labeller(attribute = label_wrap_gen(width = 14),
                                 panel = label_wrap_gen(width = 24))) +
  scale_fill_manual(values = TECHNOLOGY_COLOURS, breaks = technology_order) +
  scale_x_continuous(labels = label_percent(accuracy = 1), breaks = c(0, 0.5, 1),
                     expand = expansion(mult = c(0, 0.02))) +
  guides(fill = guide_legend(nrow = 1)) +
  labs(x = "Share of the answered vignettes", y = NULL, fill = NULL) +
  theme(panel.grid.major.y = element_blank(),
        strip.placement = "outside",
        strip.text.y.left = element_text(angle = 0, hjust = 1,
                                         size = figure_font_size - 2),
        strip.text.x = element_text(size = figure_font_size - 1.5),
        axis.text.y = element_text(size = figure_font_size - 2),
        legend.location = "plot",
        legend.text = element_text(size = figure_font_size - 2.5),
        legend.key.size = unit(6, "pt"),
        panel.spacing.y = unit(2, "pt"),
        # So that "100%" of the left panel and "0%" of the right one stay apart
        panel.spacing.x = unit(20, "pt"))
id <- "fig_recommendations_attributes"
save_figure(plot, file.path(EXHIBITS_DIR, exhibit_path(id, "figure")), size = "tall")
exhibits <- bind_rows(exhibits, exhibit_row(
  "house", id, "figure",
  "How do the recommendations change with each attribute of the house?", "main",
  note = paste(
    note_start(sample), "The answered vignettes at each level of each attribute,",
    "per group; raw shares. No house built in 2000 is heated with oil or was never",
    "renovated, so a share by one of these attributes also shows the others; the",
    "models separate them."
  )
))

# 7. The answers within an expert ----------------------------------------------
# Over the experts who answered all six vignettes: how many different
# technologies they recommend, of the seven answers
by_expert <- answered %>%
  group_by(resp_uid, arm, profession) %>%
  summarise(n_answered = n(),
            n_technologies = n_distinct(technology)) %>%
  ungroup() %>%
  filter(n_answered == N_VIGNETTES)
within_cells <- tibble()
panel_sizes <- integer(0)
for (arm_code in ARMS) {
  arm_cells <- tibble(label = c("Technologies recommended, mean",
                                "One technology throughout", "Two technologies",
                                "Three technologies", "Four or more",
                                "Experts with six answers"))
  for (group in groups) {
    in_group <- by_expert %>%
      filter(arm == arm_code)
    if (group != ALL_EXPERTS) {
      in_group <- in_group %>%
        filter(profession == group)
    }
    count <- in_group$n_technologies
    arm_cells[[group]] <- c(fmt_num(mean(count), 2), fmt_pct(mean(count == 1)),
                            fmt_pct(mean(count == 2)), fmt_pct(mean(count == 3)),
                            fmt_pct(mean(count >= 4)), fmt_int(length(count)))
  }
  within_cells <- bind_rows(within_cells, arm_cells)
  panel_sizes[latex_text(ARM_LABELS[[arm_code]])] <- nrow(arm_cells)
}
id <- "tab_within_expert"
table_custom(
  within_cells, file.path(EXHIBITS_DIR, exhibit_path(id, "table")),
  # Until 2026-12-09 the note said: "Those who answered all six vignettes, per
  # arm. Technologies recommended: how many different ones among the six answers,
  # of the seven answers (the gas and the oil heating apart, no recommendation one
  # of them); the shares of the experts with one, two, three, four or more. An
  # expert with one technology throughout may hold a strong view or may not have
  # read the vignettes."
  notes = latex_text(paste(
    note_start(sample), "Experts who answered all six vignettes, per group: the share",
    "with one, two, three, or four or more different technologies among their",
    "answers, of seven (gas and oil apart, no recommendation one of them). One",
    "throughout: a strong view, or vignettes not read."
  )),
  col_names = c("", "All experts", GROUP_LABELS_SHORT[EXPERT_GROUPS]),
  panels = panel_sizes
)
exhibits <- bind_rows(exhibits, exhibit_row(
  "heterogeneity", id, "table",
  "How many different technologies does an expert recommend?", "appendix"
))
numbers["shareOneTechnology"] <- fmt_pct(mean(by_expert$n_technologies == 1))
numbers["meanTechnologies"] <- fmt_num(mean(by_expert$n_technologies), 2)

# The experts who named each option, and each pair of options (the report on
# the empirical strategy, "What the Data Make Hard"): per arm, the experts who
# named each option other than the heat pump at least once; and per pair of
# such options, those who named both (each at least once), only one of the two
# and that one twice or more, only one of the two and that one once, and
# neither. The options are the models' (the gas and the oil heating as one),
# the counts are of distinct experts. The correlation of two tastes rests on
# the experts who named both and, less, on those who named one of them
# repeatedly. 12_report_numbers.R reads the counts from pair_choosers.rds.
stopifnot(!anyNA(answered$option))
choice_cells <- tibble()
choice_panels <- c()
option_counts <- tibble()
pair_counts <- tibble()
arm_counts <- tibble()
for (arm_code in ARMS) {
  answers_arm <- answered %>%
    filter(arm == arm_code)
  # The options other than the heat pump, in the order of the labels
  options_arm <- intersect(names(OUTCOME_LABELS),
                           setdiff(ARM_OPTIONS[[arm_code]], REFERENCE_OPTION))
  # How often each expert of the arm named each option, 0 where never: one row
  # per expert, one column per option
  named <- answers_arm %>%
    distinct(resp_uid)
  for (option_name in options_arm) {
    times_named <- answers_arm %>%
      filter(option == option_name) %>%
      count(resp_uid, name = "n_named")
    joined <- named %>%
      select(resp_uid) %>%
      left_join(times_named, by = "resp_uid", relationship = "one-to-one")
    named[[option_name]] <- coalesce(joined$n_named, 0L)
  }
  n_experts_arm <- nrow(named)
  arm_counts <- bind_rows(arm_counts, tibble(
    arm = arm_code, experts = n_experts_arm, answers = nrow(answers_arm),
    heat_pump_answers = sum(answers_arm$option == REFERENCE_OPTION)
  ))
  option_rows <- tibble()
  for (option_name in options_arm) {
    times <- named[[option_name]]
    option_counts <- bind_rows(option_counts, tibble(
      arm = arm_code, option = option_name, named = sum(times > 0), never = sum(times == 0)
    ))
    option_rows <- bind_rows(option_rows, tibble(
      label = latex_text(OUTCOME_LABELS[[option_name]]),
      named_or_both = fmt_int(sum(times > 0)), one_repeated = "", one_once = "",
      neither = fmt_int(sum(times == 0))
    ))
  }
  pair_rows <- tibble()
  for (k in seq_len(length(options_arm) - 1)) {
    for (l in (k + 1):length(options_arm)) {
      times_1 <- named[[options_arm[k]]]
      times_2 <- named[[options_arm[l]]]
      # Exactly one of the two named; where so, times_1 + times_2 is how often
      only_one <- (times_1 > 0) != (times_2 > 0)
      counts <- c(both = sum(times_1 > 0 & times_2 > 0),
                  one_repeated = sum(only_one & times_1 + times_2 >= 2),
                  one_once = sum(only_one & times_1 + times_2 == 1),
                  neither = sum(times_1 == 0 & times_2 == 0))
      # The four kinds of expert make up the arm
      stopifnot(sum(counts) == n_experts_arm)
      pair_counts <- bind_rows(pair_counts, tibble(
        arm = arm_code, option_1 = options_arm[k], option_2 = options_arm[l],
        both = counts[["both"]], one_repeated = counts[["one_repeated"]],
        one_once = counts[["one_once"]], neither = counts[["neither"]]
      ))
      pair_rows <- bind_rows(pair_rows, tibble(
        label = latex_text(paste(OUTCOME_LABELS[[options_arm[k]]], "and",
                                 str_to_lower(OUTCOME_LABELS[[options_arm[l]]]))),
        named_or_both = fmt_int(counts[["both"]]),
        one_repeated = fmt_int(counts[["one_repeated"]]),
        one_once = fmt_int(counts[["one_once"]]),
        neither = fmt_int(counts[["neither"]])
      ))
    }
  }
  choice_cells <- bind_rows(choice_cells, option_rows, pair_rows)
  arm_title <- paste0(ARM_LABELS[[arm_code]], ", ", fmt_int(n_experts_arm), " experts")
  choice_panels[latex_text(paste0(arm_title, ": each option"))] <- nrow(option_rows)
  choice_panels[latex_text(paste0(arm_title, ": each pair of options"))] <- nrow(pair_rows)
}
id <- "tab_pair_choosers"
table_custom(
  choice_cells, file.path(EXHIBITS_DIR, exhibit_path(id, "table")),
  # Until 2026-12-09 the note said: "Distinct experts, per arm, among their
  # answered vignettes; the options of the models, the gas and the oil heating as
  # one, the heat pump left out. Each option: the experts who named it at least
  # once, and those who never named it. Each pair of options: the experts who
  # named both, each at least once; who named only one of the two, and that one
  # twice or more; who named only one of the two, and that one once; and who named
  # neither. The four add up to the arm's experts. The coefficients of an option
  # rest on the experts who named it, and the correlation of two tastes on those
  # who named both and, less, on those who named one of them repeatedly."
  notes = latex_text(paste(
    note_start(sample), "Distinct experts per group; options of the models, the heat",
    "pump left out. Per option: named at least once, or never. Per pair: named both;",
    "only one, twice or more; only one, once; neither; the four add up to the group.",
    "An option's coefficients rest on those who named it."
  )),
  col_names = c("", multiline_header(c("Named it, or both", "Only one, twice or more",
                                       "Only one, once", "Never, or neither"),
                                     width = 12)),
  panels = choice_panels
)
exhibits <- bind_rows(exhibits, exhibit_row(
  "heterogeneity", id, "table",
  "How many experts named each option, and each pair of options?", "appendix"
))
saveRDS(list(sample_hash = reference_values$sample_hash, code_state = record_code_state(),
             arms = arm_counts, options = option_counts, pairs = pair_counts),
        file.path(RESULTS_DIR, "pair_choosers.rds"))

# 8. The experts' own practice -------------------------------------------------
# Q10b: the shares of the technologies among the firm's recommendations of the
# last year, asked of firms with energy advice or chimney sweeping that advised a
# household (Q10a); Q11b: among the firm's installations in 2025, asked of HVAC
# firms. Each for its professions, as hp_share_recommended and
# hp_share_installed are coded by the cleaning.
practice_questions <- tribble(
  ~question, ~prefix,      ~label,
  "Q10b",    "adv_share_", "Recommended last year (Q10b)",
  "Q11b",    "mix25_",     "Installed in 2025 (Q11b)"
)
# The professions asked each question
practice_professions <- list(Q10b = c("Energy advisers", "Chimney sweeps"),
                             Q11b = "HVAC installers")
practice_columns <- tribble(
  ~profession,        ~question,
  "Energy advisers",  "Q10b",
  "Chimney sweeps",   "Q10b",
  "HVAC installers",  "Q11b"
)
share_suffixes <- names(SHARE_TECHNOLOGY_LABELS)
practice_cells <- tibble(label = c(unname(SHARE_TECHNOLOGY_LABELS),
                                   "Experts who gave shares",
                                   "Experts of the profession"))
for (k in seq_len(nrow(practice_columns))) {
  prefix <- practice_questions$prefix[practice_questions$question ==
                                        practice_columns$question[k]]
  of_profession <- sample %>%
    filter(profession == practice_columns$profession[k])
  # An expert who gave shares has the heat pump's share, 0 where left blank
  heat_pump_share <- of_profession[[paste0(prefix, "hp_filled")]]
  gave_shares <- of_profession[!is.na(heat_pump_share), ]
  share_matrix <- as.matrix(gave_shares[, paste0(prefix, share_suffixes, "_filled")])
  practice_cells[[practice_columns$profession[k]]] <- c(
    fmt_num(colMeans(share_matrix), 1), fmt_int(nrow(gave_shares)),
    fmt_int(nrow(of_profession))
  )
}
practice_panels <- c(length(share_suffixes), 2)
names(practice_panels) <- latex_text(c(
  "Share among the recommendations or installations (%)", "Sample"
))
id <- "tab_practice"
table_custom(
  practice_cells, file.path(EXHIBITS_DIR, exhibit_path(id, "table")),
  # Until 2026-12-09 the note said: "The mean share of each technology, in
  # percent, among the firm's recommendations of heating systems in the last year
  # (Q10b), asked of firms with energy advice or chimney sweeping that advised at
  # least one household (Q10a), and among the heating systems the firm installed in
  # 2025 (Q11b), asked of HVAC firms. Both questions are routed, so not every
  # expert of a profession was asked: the last two rows give the experts behind
  # each column and of the profession. A blank counts as 0 for an expert who gave
  # other shares; as reported, also where the shares do not sum to 100. Each firm
  # counts once, not weighted by its size. Asked after the vignettes."
  notes = latex_text(paste(
    note_start(sample), "Mean share of each technology, in percent: of the firm's",
    "recommendations in the last year (Q10b; energy advice or chimney sweeping), of",
    "its installations in 2025 (Q11b; HVAC). Routed: not every expert of a",
    "profession was asked. A blank among given shares is 0. Each firm counts once.",
    "Asked after the vignettes."
  )),
  col_names = c("", multiline_header(c("Energy advisers (Q10b)",
                                       "Chimney sweeps (Q10b)",
                                       "HVAC installers (Q11b)"), 16)),
  panels = practice_panels
)
exhibits <- bind_rows(exhibits, exhibit_row(
  "data", id, "table",
  "Which technologies do the experts recommend and install in their own work?", "main"
))

# Do the vignettes predict what the experts do? An expert's share of a
# technology among six answers measures the expert's taste with noise: the house
# drawn and the answer's chance. Its reliability is the variance of the expert
# effects over that of the experts' shares, both over the same experts, the
# first from the agreement of the expert's own answers (functions/model_free.R).
# The slope of the own share on the vignette share is attenuated by the
# reliability, the correlation by its root (errors in a regressor; Spearman's
# correction), so the corrected values divide by them. The correction of the
# correlation leaves the noise of the own share, so in expectation it is a lower
# bound; but the reliability is estimated from the same answers, so the
# corrected correlation can exceed 1, which the table marks with a dagger. As
# the reliability can be near 0, the corrected values have Fieller's interval,
# and the corrected correlation's is unbounded wherever the corrected slope's is
# (practice_validation() in functions/model_free.R). The dagger, Fieller's
# interval and the rule for the correlation: Claude's recommendations after the
# r-reviewer, agreed by Max, 2026-12-04.
# The technologies of the vignettes and their shares in Q10b and Q11b: the gas
# or oil heating is the sum of the two
counterparts <- list("Heat pump" = "hp", "Pellet heating" = "pellet",
                     "Hybrid heating" = "hybrid", "Gas or oil heating" = c("gas", "oil"),
                     "District heating" = "dh")

validation <- tibble()
figure_points <- tibble()
for (arm_code in ARMS) {
  prepared <- prepare_answers(sample, answers, arm_code, regressions = FALSE)
  is_six <- prepared$n_answers == N_VIGNETTES
  expert_rows <- match(prepared$expert_ids, sample$resp_uid)
  for (q in seq_len(nrow(practice_questions))) {
    hp_column <- paste0(practice_questions$prefix[q], "hp_filled")
    # The own shares, in percent, of the technologies of the arm
    outcomes_q <- intersect(names(counterparts), prepared$outcomes)
    own <- matrix(NA_real_, length(prepared$expert_ids), length(outcomes_q),
                  dimnames = list(NULL, outcomes_q))
    for (outcome_label in outcomes_q) {
      share_columns <- paste0(practice_questions$prefix[q],
                              counterparts[[outcome_label]], "_filled")
      own[, outcome_label] <- rowSums(as.matrix(
        sample[expert_rows, share_columns, drop = FALSE]
      ))
    }
    in_question <- is_six &
      prepared$group %in% practice_professions[[practice_questions$question[q]]] &
      !is.na(sample[[hp_column]][expert_rows])
    if (sum(in_question) < 3) {
      stop("Fewer than three experts of arm ", arm_code, " answered ",
           practice_questions$question[q], " and all six vignettes")
    }
    # The measures, their bootstrap and Fieller's intervals
    # (practice_validation() in functions/model_free.R)
    validation <- bind_rows(validation, practice_validation(prepared, own, in_question) %>%
                              mutate(arm = arm_code, question = practice_questions$label[q]))
    # The figure: the mean own share of heat pumps by the heat pumps among the
    # expert's six answers
    by_count <- tibble(count = prepared$M[in_question, "Heat pump"],
                       own = own[in_question, "Heat pump"]) %>%
      group_by(count) %>%
      summarise(n = n(), mean = mean(own), sd = sd(own)) %>%
      ungroup()
    figure_points <- bind_rows(figure_points, by_count %>%
                                 mutate(arm = ARM_LABELS[[arm_code]],
                                        question = practice_questions$label[q]))
  }
}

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
       y = "Own heat pump share (%)", colour = NULL) +
  SMALL_PANEL_TITLES
id <- "fig_practice"
save_figure(plot, file.path(EXHIBITS_DIR, exhibit_path(id, "figure")))
exhibits <- bind_rows(exhibits, exhibit_row(
  "data", id, "figure",
  "Do the experts who recommend heat pumps in the vignettes recommend and install more of them?",
  "main",
  note = paste(
    note_start(sample), "Experts with all six vignettes and their own shares: the",
    "mean heat pump share of their recommendations (Q10b) or installations (Q11b),",
    "by how many vignettes they answered with a heat pump; 95% intervals: ±1.96",
    "standard errors of the mean, none for one expert. The shares were asked after",
    "the vignettes."
  )
))

# The table: the heat pump first, then the other technologies, per arm and
# question. No interval without an estimate, nor without a standard error.
interval_text <- function(estimate, se, digits) {
  if_else(is.na(se) | is.na(estimate), "",
          paste0("[", fmt_num(estimate - INTERVAL_Z * se, digits), ", ",
                 fmt_num(estimate + INTERVAL_Z * se, digits), "]"))
}
# Fieller's interval of a corrected value: none where it is not defined,
# "unbounded" where the reliability cannot be told from 0
bounds_text <- function(low, high, digits) {
  text <- paste0("[", fmt_num(low, digits), ", ", fmt_num(high, digits), "]")
  text[is.infinite(low)] <- "unbounded"
  text[is.na(low)] <- ""
  text
}
# A corrected correlation above 1 in absolute value, which the noise of the
# estimated reliability allows, is marked (agreed by Max, 2026-12-04)
correlation_text <- function(correlation) {
  paste0(fmt_num(correlation, 2),
         if_else(!is.na(correlation) & abs(correlation) > 1, "$^\\dagger$", ""))
}
validation_cells <- tibble()
panel_sizes <- integer(0)
for (arm_code in ARMS) {
  for (question_label in practice_questions$label) {
    in_panel <- validation %>%
      filter(arm == arm_code, question == question_label) %>%
      mutate(outcome_order = match(outcome, names(counterparts))) %>%
      arrange(outcome_order)
    for (k in seq_len(nrow(in_panel))) {
      validation_cells <- bind_rows(validation_cells, tibble(
        label = c(latex_text(in_panel$outcome[k]), ""),
        n = c(fmt_int(in_panel$n[k]), ""),
        own = c(fmt_num(in_panel$own[k], 1), ""),
        vignette = c(fmt_num(in_panel$vignette[k], 1), ""),
        slope = c(fmt_num(in_panel$slope[k], 2),
                  interval_text(in_panel$slope[k], in_panel$slope_se[k], 2)),
        reliability = c(fmt_num(in_panel$reliability[k], 2), ""),
        corrected_slope = c(fmt_num(in_panel$corrected_slope[k], 2),
                            bounds_text(in_panel$corrected_slope_low[k],
                                        in_panel$corrected_slope_high[k], 2)),
        correlation = c(fmt_num(in_panel$correlation[k], 2), ""),
        corrected_correlation = c(
          correlation_text(in_panel$corrected_correlation[k]),
          bounds_text(in_panel$corrected_correlation_low[k],
                      in_panel$corrected_correlation_high[k], 2)
        )
      ))
    }
    panel_sizes[latex_text(paste0(ARM_LABELS[[arm_code]], ": ", question_label))] <-
      2 * nrow(in_panel)
  }
}
id <- "tab_practice_vignettes"
table_custom(
  validation_cells, file.path(EXHIBITS_DIR, exhibit_path(id, "table")),
  # Until 2026-12-09 the note said: "Those who answered all six vignettes and
  # gave the shares of their own systems: the energy advisers and chimney sweeps
  # of their recommendations of the last year (Q10b), the HVAC installers of their
  # installations in 2025 (Q11b); the gas or oil heating sums the two. Own and
  # vignettes: the mean share of the technology, in percent, among the own systems
  # and among the six answers. Slope: of the own share on the vignette share, both
  # in percentage points. Reliability: of the vignette share as a measure of the
  # expert's taste, the variance of the expert effects (from the agreement of the
  # expert's own answers) over that of the vignette shares. Corrected: the slope
  # over the reliability, the correlation over its root; the correction of the
  # correlation leaves the noise of the own share, so in expectation it is a lower
  # bound, but the noise of the estimated reliability can take it above 1 in
  # absolute value (†). -- : no reliability, as the estimated variance of the
  # expert effects is not positive. Below the estimates the 95% interval of a
  # bootstrap over these experts, AGREEMENT_REPLICATES replicates: for the slope
  # plus or minus 1.96 standard errors; for the corrected values, which divide by
  # the reliability, Fieller's interval, the values that a test at 5% does not
  # reject, from the bootstrap variances of the slope and the reliability (or of
  # the correlation and the root of the reliability, 0 where the reliability is
  # not positive) and their covariance; unbounded where the reliability cannot be
  # told from 0, and for the corrected correlation wherever it is for the
  # corrected slope, as the root of a small reliability would narrow it.
  # Associations: the shares were asked after the vignettes, which may have
  # shaped them, and only of the experts that Q10a and the profession route to
  # them."
  notes = latex_text(paste(
    note_start(sample), "Experts with six vignettes and own shares (Q10b or Q11b).",
    "Own, vignettes: mean shares in percent. Slope: own share on vignette share.",
    "Reliability: of the vignette share. Corrected: slope over reliability,",
    "correlation over its root; †: above 1 in absolute value; --: no reliability.",
    "95% intervals: bootstrap; Fieller's for the corrected values."
  )),
  col_names = c("", "N", "Own", "Vignettes", "Slope",
                "\\makecell{Relia-\\\\bility}", "\\makecell{Corrected\\\\slope}",
                "\\makecell{Corre-\\\\lation}",
                "\\makecell{Corrected\\\\correlation}"),
  panels = panel_sizes
)
exhibits <- bind_rows(exhibits, exhibit_row(
  "data", id, "table",
  "Do the vignettes predict the technologies the experts recommend and install?",
  "appendix"
))

# 9. The list of exhibits and the numbers --------------------------------------
# The response rates by profession, until 2026-12-20 the table tab_response of a
# section 9 here, are rows of tab_sample_flow (section 3) since then
register_exhibits(exhibits, SCRIPT_NAME)
register_numbers(numbers, SCRIPT_NAME)
