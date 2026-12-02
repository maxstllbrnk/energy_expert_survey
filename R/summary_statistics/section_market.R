################################################################################
# section_market.R — Block E: what the firms offer, whom they serve, and which
#                    technologies they recommend and install
# Inputs : experts (docs/data_contract.md)
# Outputs: tables/tab_market_<group>.tex, tab_technology_shares_<group>.tex,
#          tab_technology_shares_groups_all.tex;
#          figures/fig_technology_shares_<group>.pdf;
#          maps/map_heat_pump_recommended_state_all.pdf (Q10b),
#          map_heat_pump_installed_state_all.pdf (Q11b)
# Checks : unknown answers (R/functions/exhibits.R). No minimum cell (Max,
#          2026-11-24), but a name from free text needs MIN_FREE_TEXT_MENTIONS
################################################################################
# Q11c is free text. At most this many manufacturers are shown by name, each with
# at least MIN_FREE_TEXT_MENTIONS mentions in the version (config.R).
N_BRANDS_SHOWN <- 10
# Free text that names no manufacturer, in any case; it counts as "Other". This
# list cannot be complete: another German word with MIN_FREE_TEXT_MENTIONS
# mentions among the N_BRANDS_SHOWN most mentioned would reach the table, so read
# the panel of Q11c of each real run, and add the word here.
NOT_A_BRAND <- c("Sonstige", "Sonstiges", "Other", "Andere", "Keine", "Keiner",
                 "Keine Angabe", "Keine Ahnung", "K.a.", "K. A.", "Ka", "Weiß Nicht",
                 "Weiss Nicht", "Weiß Ich Nicht", "Weiss Ich Nicht", "Nicht Bekannt",
                 "Unbekannt", "Diverse", "Verschiedene", "Unterschiedlich",
                 "Mehrere", "Viele", "Alle", "-", "?")

#' The market: services, households, customers, manufacturers (appendix), and the
#' technologies among the recommendations and installations (main)
#'
#' @param experts one row per expert of the sample, as in experts.rds
#' @param dirs    the folders of the summary statistics: tables, figures, maps
#' @return the list of exhibits of this block
section_market <- function(experts, dirs) {
  block <- "E. The market"
  exhibits <- tibble()

  # 1. Services, households, customers, manufacturers --------------------------
  market_rows <- bind_rows(
    tibble(panel = "Services offered, several ticks possible (Q8)",
           variable = names(SERVICE_LABELS), kind = "level", level = "Ja",
           label = unname(SERVICE_LABELS), digits = 1),
    tibble(panel = "Households", variable = "adv_households_clean", kind = "num",
           level = NA_character_, label = "Households advised, last year (Q10a)",
           digits = 1),
    tibble(panel = "Most important customer group (Q7)", variable = "cust_rank1",
           kind = "level", level = names(CUSTOMER_LABELS),
           label = unname(CUSTOMER_LABELS), digits = 1),
    tibble(panel = "Second most important customer group (Q7)",
           variable = "cust_rank2", kind = "level",
           level = names(CUSTOMER_LABELS), label = unname(CUSTOMER_LABELS),
           digits = 1)
  )
  check_listed_answers(market_rows, experts)
  market_notes <- paste(
    "Shares among the experts who answered. Q8 and Q10a: firms with energy",
    "advice or chimney sweeping. Households advised on replacing the",
    "heating, without negative answers and without the",
    paste0(100 * TRIM_QUANTILES[1], "% lowest and highest answers of all experts."),
    "Q7: the customer groups for energy services; in one soft-launch wave a ranking",
    "of six places with the answer \"don't know\", which counts as not answered, so",
    "the question is not like for like across the waves; all waves are pooled. Q11c:",
    "HVAC firms, which manufacturer they sell most of the technology they",
    "install most; free text, harmonized in case and spacing only: a",
    "manufacturer is in capitals if more answers write it so than with capital",
    "first letters, and with capital first letters otherwise.",
    "The", N_BRANDS_SHOWN, "manufacturers with the most mentions, ties in",
    "alphabetical order, each named by at least", MIN_FREE_TEXT_MENTIONS,
    "experts. Other:",
    "the rest, and answers that name no manufacturer, which stay in N.",
    cell_note()
  )

  # One spelling per manufacturer, the same in every version (2026-11-23): answers
  # that differ only in case and spacing are one manufacturer, written in capitals
  # if more of its answers write it so than with capital first letters (BWT,
  # where capital first letters alone gave Bwt), and with capital first letters
  # otherwise. Only these two forms, so that no answer's own spelling is printed,
  # and none from a list in the code, which would be free text from the data
  # (project profile).
  brand_spelling <- tibble(key = character(0), shown = character(0))
  if ("brand_top1" %in% names(experts)) {
    # str_squish(): no spaces at the ends, one space within; str_to_lower(),
    # str_to_upper(), str_to_title(): in small letters, in capitals, with capital
    # first letters
    brand_spelling <- tibble(spelling = str_squish(experts$brand_top1)) %>%
      filter(!is.na(spelling)) %>%
      mutate(key = str_to_lower(spelling)) %>%
      group_by(key) %>%
      summarise(in_capitals = sum(spelling == str_to_upper(key)),
                in_title_case = sum(spelling == str_to_title(key))) %>%
      ungroup() %>%
      mutate(shown = if_else(in_capitals > in_title_case, str_to_upper(key),
                             str_to_title(key))) %>%
      select(key, shown)
  }

  for (group in c(ALL_EXPERTS, EXPERT_GROUPS)) {
    group_experts <- subset_group(experts, group)

    # The manufacturers of this version, the most mentioned ones by name. A name
    # is an answer in the expert's own words, so it needs MIN_FREE_TEXT_MENTIONS
    # mentions (Max, 2026-11-24), although the counts and shares have no minimum
    # cell: one mention could be a firm's own name or a person.
    brand_rows <- tibble()
    if ("brand_top1" %in% names(group_experts)) {
      # match(): the row of brand_spelling with each answer's key
      key <- str_to_lower(str_squish(group_experts$brand_top1))
      brand <- brand_spelling$shown[match(key, brand_spelling$key)]
      brands_shown <- tibble(brand = brand, key = key) %>%
        filter(!is.na(brand), !(key %in% str_to_lower(NOT_A_BRAND))) %>%
        count(brand) %>%
        filter(n >= MIN_FREE_TEXT_MENTIONS) %>%
        arrange(desc(n), brand) %>%
        filter(row_number() <= N_BRANDS_SHOWN) %>%
        pull(brand)
      group_experts$brand_shown <- case_when(
        is.na(brand) ~ NA_character_,
        brand %in% brands_shown ~ brand,
        TRUE ~ "Other"
      )
      brand_rows <- tibble(panel = "Manufacturer sold most (Q11c)",
                           variable = "brand_shown", kind = "level",
                           level = c(brands_shown, "Other"),
                           label = c(brands_shown, "Other"), digits = 1)
    }

    version_rows <- bind_rows(market_rows, brand_rows)
    n_answers <- answers_per_row(version_rows, group_experts)
    if (max(n_answers) == 0) {
      next
    }
    file_name <- paste0("tab_market_", group_slug(group), ".tex")
    summary_table(group_experts, version_rows[n_answers > 0, ],
                  file.path(dirs$tables, file_name), market_notes)
    exhibits <- bind_rows(exhibits, exhibit_row(
      block, "market", group, "table", file.path("tables", file_name),
      "Services, households, customers and manufacturers", "appendix"
    ))
  }

  # 2. The technologies, table -------------------------------------------------
  shares_notes <- paste(
    "Q10b: share of each technology among the firm's recommendations of heating",
    "systems in the last year, asked of firms with energy advice or chimney",
    "sweeping that advised at least one household (Q10a). Q11b: share among the",
    "heating systems the firm installed",
    "in 2025, asked of HVAC firms. In percent. A blank counts as 0 for an expert",
    "who gave other shares. As reported, also where the shares do not sum to 100.",
    "Each firm counts once: the mean is not weighted by the number of",
    "recommendations or installations."
  )
  suffixes <- names(SHARE_TECHNOLOGY_LABELS)
  share_rows <- bind_rows(
    tibble(panel = "Share among the recommendations, last year (Q10b)",
           variable = paste0("adv_share_", suffixes, "_filled"),
           kind = "num", level = NA_character_,
           label = unname(SHARE_TECHNOLOGY_LABELS), digits = 1),
    tibble(panel = "Share among the installations, 2025 (Q11b)",
           variable = paste0("mix25_", suffixes, "_filled"),
           kind = "num", level = NA_character_,
           label = unname(SHARE_TECHNOLOGY_LABELS), digits = 1)
  )
  exhibits <- bind_rows(exhibits, summary_exhibits(
    experts, share_rows, "technology_shares",
    "Technologies among the recommendations and installations", shares_notes,
    block, "main", dirs
  ))

  # 3. The technologies, stacked bars ------------------------------------------
  questions <- tribble(
    ~prefix,      ~bar,
    "adv_share_", "Recommendations, last year (Q10b)",
    "mix25_",     "Installations, 2025 (Q11b)"
  )
  # The segments in the order of the colours, which keeps neighbours apart.
  # intersect(): what is in both vectors, in the order of the first
  technology_order <- intersect(names(TECHNOLOGY_COLOURS), SHARE_TECHNOLOGY_LABELS)
  for (group in c(ALL_EXPERTS, EXPERT_GROUPS)) {
    group_experts <- subset_group(experts, group)
    bars <- tibble()
    for (q in seq_len(nrow(questions))) {
      for (suffix in suffixes) {
        column <- paste0(questions$prefix[q], suffix, "_filled")
        if (!(column %in% names(group_experts))) {
          next
        }
        values <- group_experts[[column]]
        bars <- bind_rows(bars, tibble(
          panel = "", bar = questions$bar[q],
          segment = SHARE_TECHNOLOGY_LABELS[[suffix]],
          share = mean(values, na.rm = TRUE) / 100,
          n_bar = sum(!is.na(values))
        ))
      }
    }
    if (nrow(bars) == 0) {
      next
    }
    # A bar nobody answered has no mean share
    bars <- bars %>%
      filter(n_bar > 0) %>%
      mutate(bar = factor(bar, levels = questions$bar),
             segment = factor(segment, levels = technology_order))
    if (nrow(bars) == 0) {
      next
    }
    plot <- plot_stacked_shares(bars, TECHNOLOGY_COLOURS, "Mean share")
    file_name <- paste0("fig_technology_shares_", group_slug(group), ".pdf")
    save_figure(plot, file.path(dirs$figures, file_name))
    exhibits <- bind_rows(exhibits, exhibit_row(
      block, "technology_shares", group, "figure",
      file.path("figures", file_name),
      "Technologies among the recommendations and installations",
      if_else(group == ALL_EXPERTS, "main", "appendix"),
      note = paste(
        "Mean share among the firm's recommendations in the last year (Q10b, firms",
        "with energy advice or chimney sweeping that advised at least one household)",
        "and installations in",
        "2025 (Q11b, HVAC firms). Each firm counts once. n: experts who gave",
        "shares."
      )
    ))
  }

  # 4. The heat pump's share by state ------------------------------------------
  # Next to the map of the heat pump recommendations in the vignettes by state
  # (block D): the mean share of heat pumps among the firm's recommendations of
  # the last year (Q10b) and among its installations in 2025 (Q11b), by the state
  # of the expert's postcode, over the experts who gave shares, each firm once
  # (Max, 2026-12-02). Every state with an answer has its value, however few
  # experts are behind it (Max, 2026-11-24).
  state_maps <- tribble(
    ~prefix,      ~slug,         ~caption,                                                                          ~what,
    "adv_share_", "recommended", "Share of heat pumps among the recommendations of the last year (Q10b), by state", "among the heating systems the firm recommended in the last year (Q10b, firms with energy advice or chimney sweeping that advised at least one household)",
    "mix25_",     "installed",   "Share of heat pumps among the installations of 2025 (Q11b), by state",            "among the heating systems the firm installed in 2025 (Q11b, HVAC firms)"
  )
  if ("bundesland" %in% names(experts)) {
    for (q in seq_len(nrow(state_maps))) {
      column <- paste0(state_maps$prefix[q], "hp_filled")
      if (!(column %in% names(experts))) {
        next
      }
      gave_share <- experts[!is.na(experts$bundesland) & !is.na(experts[[column]]), ]
      # No map without an expert who gave a share
      if (nrow(gave_share) == 0) {
        next
      }
      state_values <- state_means(gave_share, gave_share[[column]] / 100,
                                  digits = 0, percent = TRUE)
      plot <- plot_state_map(state_values, "Heat pump\nshare",
                             legend_labels = label_percent(accuracy = 1))
      file_name <- paste0("map_heat_pump_", state_maps$slug[q], "_state_",
                          group_slug(ALL_EXPERTS), ".pdf")
      save_figure(plot, file.path(dirs$maps, file_name), size = "map")
      exhibits <- bind_rows(exhibits, exhibit_row(
        block, paste0("heat_pump_", state_maps$slug[q], "_state"), ALL_EXPERTS,
        "map", file.path("maps", file_name), state_maps$caption[q], "appendix",
        note = paste(
          "The mean share of heat pumps", state_maps$what[q], "in percent, by",
          "the state of the expert's postcode, over the experts who gave shares;",
          "each firm counts once, not weighted by its size. Grey and \"–\": no",
          "expert of the state gave shares."
        )
      ))
    }
  }
  exhibits
}
