################################################################################
# labels.R — every English label and colour of the tables and figures, in one
#            place. The data keep the German answers of the questionnaire; these
#            vectors translate them. The order of a vector is its order in every
#            table and figure.
# Inputs : none
# Outputs: none
# Checks : none
################################################################################
# Plain text: latex_text() turns a label into LaTeX. American English.

# 1. Experts -------------------------------------------------------------------
# The groups, the reference group of the models first. "All experts" is the
# version of an exhibit over all experts, also those without a group.
EXPERT_GROUPS <- c("Energy advisers", "HVAC installers", "Chimney sweeps")
ALL_EXPERTS <- "All experts"
# The groups where a table has a column per arm x group
GROUP_LABELS_SHORT <- c(
  "Energy advisers" = "Advisers",
  "HVAC installers" = "HVAC",
  "Chimney sweeps" = "Sweeps"
)
# The registers the lists of the sampling frame were drawn from
FRAME_TYPE_LABELS <- c(
  "DENA" = "Energy advisers",
  "SHK" = "HVAC installers",
  "Schornsteinfeger" = "Chimney sweeps"
)
# The target group of a wave in the dispatch log
TARGET_GROUP_LABELS <- c(
  "Personen" = "Persons",
  "Firmen" = "Firms"
)
# The federal states in official key order, as in the data and on the map
STATE_LABELS <- c(
  "Schleswig-Holstein" = "Schleswig-Holstein",
  "Hamburg" = "Hamburg",
  "Niedersachsen" = "Lower Saxony",
  "Bremen" = "Bremen",
  "Nordrhein-Westfalen" = "North Rhine-Westphalia",
  "Hessen" = "Hesse",
  "Rheinland-Pfalz" = "Rhineland-Palatinate",
  "Baden-Württemberg" = "Baden-Württemberg",
  "Bayern" = "Bavaria",
  "Saarland" = "Saarland",
  "Berlin" = "Berlin",
  "Brandenburg" = "Brandenburg",
  "Mecklenburg-Vorpommern" = "Mecklenburg-Western Pomerania",
  "Sachsen" = "Saxony",
  "Sachsen-Anhalt" = "Saxony-Anhalt",
  "Thüringen" = "Thuringia"
)
# Federal state -> its NUTS1 code, the first three characters of every NUTS3
# code in that state (Eurostat, NUTS 2024). Names as in the BKG state table and
# in the data. 02_define_sample.R reads the state of an expert of the sample off
# the NUTS 3 code with it, and the raw stage of the cleaning compares the two
# lookups with it (moved here from R_paper/cleaning/00_functions.R, 2026-12-03).
BUNDESLAND_NUTS1 <- c(
  "Schleswig-Holstein" = "DEF", "Hamburg" = "DE6", "Niedersachsen" = "DE9",
  "Bremen" = "DE5", "Nordrhein-Westfalen" = "DEA", "Hessen" = "DE7",
  "Rheinland-Pfalz" = "DEB", "Baden-Württemberg" = "DE1", "Bayern" = "DE2",
  "Saarland" = "DEC", "Berlin" = "DE3", "Brandenburg" = "DE4",
  "Mecklenburg-Vorpommern" = "DE8", "Sachsen" = "DED",
  "Sachsen-Anhalt" = "DEE", "Thüringen" = "DEG"
)
# The variables of the outlier rule and the staircases, in the cleaning report
OUTLIER_LABELS <- c(
  dem_birthyear = "Year of birth",
  dem_training_year = "Year training was completed",
  firm_employees = "Employees",
  adv_households = "Households advised, last year",
  co2_est_low = "Carbon price, lower estimate (euro per tonne)",
  co2_est_high = "Carbon price, upper estimate (euro per tonne)"
)
STAIRCASE_LABELS <- c(
  tp = "Time preference (patience)",
  risk = "Risk preference (risk tolerance)"
)

# The two arms of the vignettes, set by the answer to Q6a, in the paper's terms
# (Max, 2026-12-16, profile of the writing): the DH-available and the no-DH
# group. Until 2026-12-20 "With the district-heating option" and "Without the
# district-heating option". ARM_LABELS heads a panel, a column or a legend;
# ARM_TEXT stands inside a sentence.
ARM_LABELS <- c(
  fw = "DH-available group",
  nofw = "No-DH group"
)
ARM_TEXT <- c(
  fw = "DH-available group",
  nofw = "no-DH group"
)
# The parts of the names of the numbers of the text (numbers.tex), which hold
# letters only: the arms as 05 names them, the professions, the positions of a
# vignette and the answers (Max, 2026-12-20: as many numbers of the text as
# possible from code)
NUMBER_KEYS_ARM <- c(fw = "Fw", nofw = "Nofw")
NUMBER_KEYS_PROFESSION <- c("Energy advisers" = "Adv", "HVAC installers" = "Hvac",
                            "Chimney sweeps" = "Sweep")
NUMBER_KEYS_POSITION <- c("First", "Second", "Third", "Fourth", "Fifth", "Sixth")
NUMBER_KEYS_ANSWER <- c(
  "Wärmepumpe" = "HeatPump",
  "Fernwärme" = "District",
  "Pelletheizung" = "Pellet",
  "Hybridheizung" = "Hybrid",
  "Gasheizung" = "Gas",
  "Ölheizung" = "Oil",
  "Keine Empfehlung" = "NoRecommendation"
)
# The options that the text calls renewable, for their shares among the answers
# (03) and their probability at the reference vignette (07)
RENEWABLE_OPTIONS <- c("Wärmepumpe", "Hybridheizung", "Pelletheizung", "Fernwärme")

REVENUE_LABELS <- c(
  "unter 100.000 €" = "Below €100,000",
  "100.000 € bis unter 250.000 €" = "€100,000 to €250,000",
  "250.000 € bis unter 500.000 €" = "€250,000 to €500,000",
  "500.000 € bis unter 1 Million €" = "€500,000 to €1 million",
  "1 Million € bis unter 3 Millionen €" = "€1 million to €3 million",
  "über 3 Millionen €" = "Above €3 million"
)
# Q6, recoded from its free text (firm_radius_recoded)
RADIUS_LABELS <- c(
  "bis 20 km" = "Up to 20 km",
  "bis 50 km" = "Up to 50 km",
  "bis 100 km" = "Up to 100 km",
  "bundesweit" = "Nationwide",
  "Bietet keine an" = "Offers none",
  "Sonstiges" = "Other"
)
DISTRICT_HEATING_LABELS <- c(
  "Ja, eine Fernwärmeversorgung ist vorhanden." = "Available",
  "Nein, eine Fernwärmeversorgung ist nicht vorhanden. Eine Versorgung ist jedoch in den nächsten Jahren geplant." = "Not available, planned",
  "Nein, eine Fernwärmeversorgung ist nicht vorhanden und diese wird in den nächsten Jahren auch nicht geplant." = "Not available, not planned",
  "Weiß nicht" = "Don't know"
)
# Q22, recoded from its free text (dem_education_recoded)
EDUCATION_LABELS <- c(
  "Abgeschlossene Lehre oder vergleichbarer Abschluss an einer Berufsschule" = "Apprenticeship",
  "Meister, Techniker oder vergleichbarer Abschluss" = "Master craftsman or technician",
  "Hochschulabschluss (Bachelor, Master, Diplom, Magister, Staatsexamen, Promotion)" = "University degree",
  "Kein Abschluss" = "No degree",
  "Sonstiges" = "Other"
)
# Q2, several ticks possible
FIRM_CATEGORY_LABELS <- c(
  firm_cat_energyadvice = "Energy advice office",
  firm_cat_engineering = "Architecture or engineering office",
  firm_cat_hvac = "Sanitary, heating, air conditioning",
  firm_cat_chimney = "Chimney sweep"
)
# Q8, several ticks possible
SERVICE_LABELS <- c(
  svc_advice_resid = "Energy advice, residential buildings",
  svc_advice_nonresid = "Energy advice, non-residential buildings",
  svc_expert_report = "Expert reports, e.g. for subsidies",
  svc_energy_cert = "Energy performance certificates",
  svc_funding_advice = "Advice on subsidy programs",
  svc_other = "Other"
)
# Q24, one yes or no per topic
TRAINING_LABELS <- c(
  cpd_hp = "Heat pumps",
  cpd_hp_electrician = "Electrician for heat pumps",
  cpd_renovplan = "Renovation roadmap",
  cpd_energyadvice = "Energy advice",
  cpd_begfunding = "BEG subsidy programs",
  cpd_other = "Other"
)
# Q7, ranks of the customer groups
CUSTOMER_LABELS <- c(
  "Privathaushalte" = "Private households",
  "Immobilienwirtschaft" = "Real estate industry",
  "Öffentliche Hand" = "Public sector",
  "Industrie" = "Industry",
  "Sonstiges Gewerbe (GHD)" = "Other commerce and services"
)

# 2. Technologies, fuels and prices --------------------------------------------
# The recommendations, as in the data
TECHNOLOGY_LABELS <- c(
  "Wärmepumpe" = "Heat pump",
  "Pelletheizung" = "Pellet heating",
  "Hybridheizung" = "Hybrid heating",
  "Gasheizung" = "Gas heating",
  "Ölheizung" = "Oil heating",
  "Fernwärme" = "District heating",
  "Keine Empfehlung" = "No recommendation"
)
# The outcomes of the models, in the order of the columns of results.xlsx: the
# recommendations, and the gas and the oil heating as one outcome of the
# *_grouped.R estimation scripts (Max, 2026-11-14; its name and, for now, no colour
# of its own: Claude's proposal, agreed by Max, 2026-11-16). Apart from
# TECHNOLOGY_LABELS, as the tables of the recommendations give each of those a row.
OUTCOME_LABELS <- c(
  TECHNOLOGY_LABELS[c("Wärmepumpe", "Pelletheizung", "Hybridheizung")],
  "Gas- oder Ölheizung" = "Gas or oil heating",
  TECHNOLOGY_LABELS[c("Gasheizung", "Ölheizung", "Fernwärme", "Keine Empfehlung")]
)
# The technologies of the heating at home (Q20)
OWN_HEATING_LABELS <- c(
  "Wärmepumpe" = "Heat pump",
  "Pelletheizung" = "Pellet heating",
  "Fernwärme" = "District heating",
  "Gasheizung" = "Gas heating",
  "Ölheizung" = "Oil heating",
  "Hybridheizung" = "Hybrid heating",
  "Sonstiges" = "Other",
  "Keine Angabe" = "No answer"
)
# The shares of Q10b and Q11b (adv_share_<suffix>, mix25_<suffix>)
SHARE_TECHNOLOGY_LABELS <- c(
  hp = "Heat pump",
  pellet = "Pellet heating",
  dh = "District heating",
  gas = "Gas heating",
  oil = "Oil heating",
  hybrid = "Hybrid heating",
  other = "Other"
)
# The fuels of Q15 and Q17 (price_<fuel>, pexp_<fuel>)
FUEL_LABELS <- c(
  gas = "Gas",
  hpelec = "Heat-pump electricity",
  dh = "District heating",
  oil = "Heating oil",
  pellet = "Pellets"
)
EXPECTATION_LABELS <- c(
  "mehr als 10% niedriger" = "More than 10% lower",
  "bis zu 10 % niedriger" = "Up to 10% lower",
  "ungefähr gleich" = "About the same",
  "bis zu 10 % höher" = "Up to 10% higher",
  "mehr als 10% höher" = "More than 10% higher"
)
# The cost question of the last vignette
COST_LABELS <- c(
  "unter 10.000€" = "Below €10,000",
  "10.000€ - 19.999€" = "€10,000 to €19,999",
  "20.000€ - 29.999€" = "€20,000 to €29,999",
  "30.000€ - 39.999€" = "€30,000 to €39,999",
  "40.000€ - 49.999€" = "€40,000 to €49,999",
  "über 50.000€" = "€50,000 and above"
)

# 3. Barriers and criteria -----------------------------------------------------
# The options of Q19a to Q19c (barr_<question>_<option>), the same in all three
BARRIER_LABELS <- c(
  none = "I see no barriers",
  funds = "Customers lack the funds",
  labor = "Shortage of skilled workers in own firm",
  progcomplex = "Subsidy programs unknown or too complex",
  quality = "Insufficient product quality",
  skepticism = "Customers skeptical of the technology",
  regchange = "Frequent changes to the legal framework",
  opcost = "Uncertain operating costs",
  capex = "High investment costs",
  infra = "Missing infrastructure (e.g. district heating, gas grid)",
  other = "Other"
)
BARRIER_QUESTIONS <- tribble(
  ~question, ~prefix,      ~file,               ~caption,
  "Q19a",    "barr_ren_",  "renewable",         "Barriers to the demand for renewable heating",
  "Q19b",    "barr_dh_",   "district_heating",  "Barriers to the demand for district heating",
  "Q19c",    "barr_conv_", "conventional",      "Barriers to the demand for conventional heating"
)
# The heads of the columns of the barriers table: the captions of BARRIER_QUESTIONS
# are too long for them
BARRIER_HEADERS <- c(
  Q19a = "Renewable heating",
  Q19b = "District heating",
  Q19c = "Conventional heating"
)
# Q28
CRITERION_LABELS <- c(
  "Ausreichende Heizleistung bei sehr kalten Temperaturen" = "Enough heat in very cold weather",
  "Langfristige Gesamtkosten für den Haushalt" = "Long-run total cost for the household",
  "Höhe der Investitionskosten" = "Investment cost",
  "Technische Umsetzbarkeit im Gebäude" = "Technical feasibility in the building",
  "Fördermöglichkeiten" = "Available subsidies",
  "Zukunftssicherheit" = "Future-proof",
  "Langlebigkeit der Anlage" = "Durability of the system",
  "Zeitnahe Umsetzbarkeit" = "Quick installation"
)

# 4. The vignette attributes ---------------------------------------------------
# The levels exactly as in the data. att_heat_demand is the same split as
# att_renovation; att_image only illustrates the others.
DESIGN_LEVELS <- tribble(
  ~attribute,               ~attribute_label,           ~level,                                           ~level_label,                     ~is_reference,
  "att_couple_age",         "Age of the couple",        "Mitte 40",                                       "Mid-40s",                        TRUE,
  "att_couple_age",         "Age of the couple",        "Mitte 60",                                       "Mid-60s",                        FALSE,
  "att_income",             "Household income",         "65.000 € brutto im Jahr",                        "€65,000 gross a year",           TRUE,
  "att_income",             "Household income",         "unter 40.000 € brutto im Jahr",                  "Below €40,000 gross a year",     FALSE,
  "att_current_heating",    "Current heating",          "Gasheizung",                                     "Gas",                            TRUE,
  "att_current_heating",    "Current heating",          "Ölheizung",                                      "Oil",                            FALSE,
  "att_replacement_timing", "Replacement",              "muss in den nächsten Jahren ersetzt werden",     "Due in the next few years",      TRUE,
  "att_replacement_timing", "Replacement",              "ist defekt und muss kurzfristig ersetzt werden", "Broken, due at short notice",    FALSE,
  "att_build_year",         "Year of construction",     "1970",                                           "1970",                           TRUE,
  "att_build_year",         "Year of construction",     "2000",                                           "2000",                           FALSE,
  "att_heat_demand",        "Heat demand (renovation)", "120",                                            "120 kWh/m² (partly renovated)",  TRUE,
  "att_heat_demand",        "Heat demand (renovation)", "70",                                             "70 kWh/m² (fully renovated)",    FALSE,
  "att_heat_demand",        "Heat demand (renovation)", "200",                                            "200 kWh/m² (not renovated)",     FALSE,
  "att_heat_distribution",  "Heat distribution",        "Heizkörper",                                     "Radiators",                      TRUE,
  "att_heat_distribution",  "Heat distribution",        "eine Fußbodenheizung",                           "Underfloor heating",             FALSE
)

# The design leaves out two kinds of house: none built in 2000 is unrenovated
# (200 kWh/m²) or has oil heating, so its 128 vignettes are the 192 combinations of
# the levels above without these 64. compute_ames() leaves a unit out of an effect
# whose change takes it outside the design (Max, 2026-11-14).

#' TRUE for each state inside the design of the vignettes
#'
#' @param states table with att_build_year, att_current_heating and att_heat_demand
#' @return logical, one value per row
is_in_design <- function(states) {
  !(states$att_build_year == "2000" &
      (states$att_current_heating == "Ölheizung" | states$att_heat_demand == "200"))
}

# 5. Colours -------------------------------------------------------------------
# The original palette of the project (commit ced89b0)
COLOUR_BAR <- "#2a78d6"         # every single-colour bar and histogram
COLOUR_BAR_LIGHT <- "#b7d3f6"   # the de-emphasised bars next to it
COLOUR_INK <- "#52514e"         # text and lines in a figure
COLOUR_GRID <- "#e1e0d9"
COLOUR_NOT_SHOWN <- "#f2f1ee"   # a region without answers on a map

TECHNOLOGY_COLOURS <- c(
  "Heat pump" = "#2a78d6",
  "District heating" = "#eb6834",
  "Pellet heating" = "#1baf7a",
  "Hybrid heating" = "#eda100",
  "Gas heating" = "#e87ba4",
  "Oil heating" = "#008300",
  "No recommendation" = "#898781",
  "Other" = "#c3c2b7",
  "No answer" = "#e1e0d9"
)
GROUP_COLOURS <- c(
  "Energy advisers" = "#2a78d6",
  "HVAC installers" = "#eb6834",
  "Chimney sweeps" = "#1baf7a",
  "All experts" = "#52514e"
)
# With four lines a figure must also work in greyscale
GROUP_LINETYPES <- c(
  "All experts" = "solid",
  "Energy advisers" = "longdash",
  "HVAC installers" = "dotdash",
  "Chimney sweeps" = "dotted"
)
# Named by the labels of the arms, which the figures map them to
ARM_COLOURS <- c("#2a78d6", "#eb6834")
names(ARM_COLOURS) <- ARM_LABELS[c("nofw", "fw")]
EXPECTATION_COLOURS <- c(
  "More than 10% lower" = "#256abf",
  "Up to 10% lower" = "#86b6ef",
  "About the same" = "#c3c2b7",
  "Up to 10% higher" = "#f0a09f",
  "More than 10% higher" = "#e34948"
)
COST_COLOURS <- c(
  "Below €10,000" = "#86b6ef",
  "€10,000 to €19,999" = "#5598e7",
  "€20,000 to €29,999" = "#2a78d6",
  "€30,000 to €39,999" = "#1c5cab",
  "€40,000 to €49,999" = "#104281",
  "€50,000 and above" = "#0d366b"
)
RANK_COLOURS <- c("Rank 1" = "#184f95", "Rank 2" = "#3987e5", "Rank 3" = "#86b6ef")
# Maps: a count or a rate from light to dark blue; the break-off rate, a different
# quantity, in a warm ramp
MAP_LOW <- "#cde2fb"
MAP_HIGH <- "#0d366b"
MAP_BREAKOFF_LOW <- "#fde3d5"
MAP_BREAKOFF_HIGH <- "#8c2d0a"
# The split of the latent variance (fig_variance_shares, 08), from the palette
VARIANCE_PART_COLOURS <- c(
  "The house" = "#1baf7a",
  "The expert" = "#2a78d6",
  "The noise" = "#c3c2b7"
)
# A number either side of 0, white at 0: a correlation (fig_correlations, 08);
# the two ends of EXPECTATION_COLOURS
DIVERGING_LOW <- "#256abf"
DIVERGING_HIGH <- "#e34948"

# 6. The exhibits of the models ------------------------------------------------
# Read by the output script (R/run_output.R). A term, effect, set or model
# without a label here stops it, with a list of everything missing, so that no
# raw name reaches a table or figure.

# The outcomes in colour: the technologies, and the gas or oil heating of the
# *_grouped.R scripts in the gas heating's colour, as the two never appear in
# the same run (Claude's proposal, agreed by Max, 2026-11-16). Apart from
# TECHNOLOGY_COLOURS, which the summary statistics read.
OUTCOME_COLOURS <- c(
  TECHNOLOGY_COLOURS[c("Heat pump", "District heating", "Pellet heating",
                       "Hybrid heating", "Gas heating", "Oil heating",
                       "No recommendation")],
  "Gas or oil heating" = "#e87ba4"
)
# Filled symbols, so that the groups differ in more than colour
GROUP_SHAPES <- c(
  "All experts" = 23,
  "Energy advisers" = 21,
  "HVAC installers" = 24,
  "Chimney sweeps" = 22
)
# The symbols of other series (models, households, arms), in this order
SERIES_SHAPES <- c(21, 24, 22, 23, 25)
# The 0/1 columns that give each group its constants: a shift on top of the
# constant, or the group's own constant in a model with constants by group
GROUP_COLUMNS <- c(
  "Energy advisers" = "is_adviser",
  "HVAC installers" = "is_hvac",
  "Chimney sweeps" = "is_sweep"
)
# The estimation scripts with the gas and the oil heating as one outcome and
# apart (run_info.rds of each estimation folder)
VARIANT_LABELS <- c(
  grouped = "Gas and oil heating as one outcome",
  separate = "Gas and oil heating apart"
)

# What each model adds to the one before it in the estimation scripts. The
# tables number the models (1), (2), ... and give these as their headers (Claude's
# proposal, agreed by Max, 2026-11-16); the texts are Claude's draft, open for
# Max's edits.
MODEL_LABELS <- c(
  m4 = "Attributes and group",
  m4p = "+ prices",
  m4pe = "+ expert characteristics",
  m6pe = "Constants by group",
  m4pe_1 = "+ year × demand",
  m4pe_2 = "+ expected change in four categories",
  m4pe_3 = "+ heating at home",
  m4pe_4 = "+ years since training",
  m4pe_5 = "+ age",
  m4pe_6 = "+ course on heat pumps",
  m4pe_7 = "+ heat pump share",
  m4pe_8 = "+ chimney sweeps' share slope",
  # The main model (Max, 2026-11-23), after (4pe) in the tables: steps 1, 2, 6
  # and 7 at once
  m4pe_s = "+ year × demand, expected change, course, share"
)

# What the codes of the models mean, for the notes of the tables that name every
# model of a run by its code (Claude's proposal, agreed by Max, 2026-11-23)
MODEL_CODES_NOTE <- paste(
  "Models: (4) has the household's attributes and the expert's group, with",
  "random constants; p adds the prices, e the expert's characteristics; (6pe)",
  "is (4pe) with constants by group; (4pe_k) is (4pe) after step k of the",
  "expert's covariates, each step adding to the one before; (4pe_s), the main",
  "model, is (4pe) with steps 1, 2, 6 and 7."
)

# The regressors of make_regressors() that have coefficients, as the columns of
# the coefficient tables name them. panel: where a row goes; "Prices and
# expectations" holds the terms with one coefficient for all technologies. The
# constants and the group columns are not listed: the tables show each group's
# own constant instead.
TERM_LABELS <- tribble(
  ~term,                          ~label,                                         ~panel,
  "age_60",                       "Couple in their mid-60s",                      "The household",
  "income_low",                   "Income below €40,000",                         "The household",
  "heating_oil",                  "Oil heating",                                  "The household",
  "replacement_urgent",           "Broken, urgent replacement",                   "The household",
  "built_2000",                   "Built in 2000",                                "The household",
  "demand_70",                    "70 kWh/m² (fully renovated)",                  "The household",
  "demand_200",                   "200 kWh/m² (not renovated)",                   "The household",
  "floor_heating",                "Underfloor heating",                           "The household",
  "built_2000_x_demand_70",       "Built in 2000 × 70 kWh/m²",                    "The household",
  "hdd_c",                        "Heating degree days (per 1,000)",              "The expert",
  "own_heat_pump",                "Heat pump at home",                            "The expert",
  "own_renewable",                "Other renewable heating at home",              "The expert",
  "years_since_training_c",       "Years since training (per 10)",                "The expert",
  "expert_age_c",                 "Age (per 10 years)",                           "The expert",
  "hp_course_taken",              "Course on heat pumps",                         "The expert",
  "hp_share_installed_c",        "Heat pump share installed (per 10 pp)",        "The expert",
  "hp_share_recommended_c",       "Heat pump share recommended (per 10 pp)",      "The expert",
  "hp_share_na",                  "Heat pump share not asked or not given",       "The expert",
  "hp_share_recommended_sweep_c", "Share recommended × chimney sweep (per 10 pp)", "The expert",
  "log_price",                    "Log price of the technology's fuel",           "Prices and expectations",
  "gas_price_na",                 "Gas price not reported",                       "Prices and expectations",
  "oil_price_na",                 "Heating oil price not reported",               "Prices and expectations",
  "pellet_price_na",              "Pellet price not reported",                    "Prices and expectations",
  "hpelec_price_na",              "Heat-pump electricity price not reported",     "Prices and expectations",
  "dh_price_na",                  "District heating price not reported",          "Prices and expectations",
  "expects_rise",                 "Expects its price to rise",                    "Prices and expectations",
  "expects_rise_large",           "Expects a rise of more than 10%",              "Prices and expectations",
  "expects_fall",                 "Expects its price to fall",                    "Prices and expectations",
  "gas_rise_na",                  "Gas price expectation not reported",           "Prices and expectations",
  "oil_rise_na",                  "Heating oil price expectation not reported",   "Prices and expectations",
  "pellet_rise_na",               "Pellet price expectation not reported",        "Prices and expectations",
  "hpelec_rise_na",               "Electricity price expectation not reported",   "Prices and expectations",
  "dh_rise_na",                   "District heating price expectation not reported", "Prices and expectations"
)

# The changes of compute_ames(), in the order of the tables and figures. block:
# one panel or figure each, in the order of EFFECT_BLOCKS, named by the short
# name its files carry (paths on the secure drive must stay below Windows' 260
# characters). unit: of the values a continuous change moves between, which the
# notes quote. No effect of a blank since 2026-12-24 (Max): a blank price or
# expected change has no term in the paper's models (until then the block
# "Price not known" and a row "no answer" per fuel).
EFFECT_BLOCKS <- c(household = "The household", prices = "Prices",
                   expectations = "Expected price change", expert = "The expert")
EFFECT_LABELS <- tribble(
  ~effect,                     ~label,                                  ~block,                  ~unit,
  "age_60",                    "Couple in their mid-60s",               "The household",         "",
  "income_low",                "Income below €40,000",                  "The household",         "",
  "heating_oil",               "Oil heating",                           "The household",         "",
  "replacement_urgent",        "Broken, urgent replacement",            "The household",         "",
  "built_2000",                "Built in 2000",                         "The household",         "",
  "demand_70",                 "70 kWh/m² (fully renovated)",           "The household",         "",
  "demand_200",                "200 kWh/m² (not renovated)",            "The household",         "",
  "floor_heating",             "Underfloor heating",                    "The household",         "",
  "built_2000_demand_70",      "Built in 2000 at 70 kWh/m²",            "The household",         "",
  "price_gas",                 "Gas price",                             "Prices",                "ct/kWh",
  "price_hpelec",              "Heat-pump electricity price",           "Prices",                "ct/kWh",
  "price_dh",                  "District heating price",                "Prices",                "ct/kWh",
  "price_oil",                 "Heating oil price",                     "Prices",                "ct/kWh",
  "price_pellet",              "Pellet price",                          "Prices",                "ct/kWh",
  "expects_rise_gas",          "Gas: rise up to 10%",                   "Expected price change", "",
  "expects_large_rise_gas",    "Gas: rise above 10%",                   "Expected price change", "",
  "expects_fall_gas",          "Gas: fall",                             "Expected price change", "",
  "expects_rise_hpelec",       "Electricity: rise up to 10%",           "Expected price change", "",
  "expects_large_rise_hpelec", "Electricity: rise above 10%",           "Expected price change", "",
  "expects_fall_hpelec",       "Electricity: fall",                     "Expected price change", "",
  "expects_rise_dh",           "District heating: rise up to 10%",      "Expected price change", "",
  "expects_large_rise_dh",     "District heating: rise above 10%",      "Expected price change", "",
  "expects_fall_dh",           "District heating: fall",                "Expected price change", "",
  "expects_rise_oil",          "Heating oil: rise up to 10%",           "Expected price change", "",
  "expects_large_rise_oil",    "Heating oil: rise above 10%",           "Expected price change", "",
  "expects_fall_oil",          "Heating oil: fall",                     "Expected price change", "",
  "expects_rise_pellet",       "Pellets: rise up to 10%",               "Expected price change", "",
  "expects_large_rise_pellet", "Pellets: rise above 10%",               "Expected price change", "",
  "expects_fall_pellet",       "Pellets: fall",                         "Expected price change", "",
  "heat_pump_at_home",         "Heat pump at home",                     "The expert",            "",
  "hdd",                       "Heating degree days",                   "The expert",            "degree days",
  "renewable_at_home",         "Other renewable heating at home",       "The expert",            "",
  "years_since_training",      "Years since training",                  "The expert",            "years",
  "expert_age",                "Age",                                   "The expert",            "years",
  "hp_course",                 "Course on heat pumps",                  "The expert",            "",
  "hp_share_installed",        "Heat pump share installed",             "The expert",            "%",
  "hp_share_recommended",      "Heat pump share recommended",           "The expert",            "%",
  "hp_share_na",               "Heat pump share not asked or not given", "The expert",           ""
)

# The sets of effects of the estimation scripts (section 8). short: in legends.
SET_LABELS <- tribble(
  ~set,                   ~label,                                                ~short,
  "observed_reference",   "The observed experts at the reference household",     "Reference household",
  "observed_inefficient", "The observed experts at the inefficient household",   "Oil, 200 kWh/m²",
  "observed_efficient",   "The observed experts at the efficient household",     "2000, 70 kWh/m²",
  "observed_old_poor",    "The observed experts at the older low-income household", "Mid-60s, low income",
  "answers",              "The observed experts over the vignettes they answered", "Their own vignettes",
  "neutral",              "One reference expert per group",                      "Reference expert",
  "observed_states",      "The observed experts of each state at the reference household", "By state"
)

# 7. The run of December 2026 --------------------------------------------------
# The models of the run, the research terms of the main model, the terms of the
# slope model and of the reference models, and their effects (selection note,
# sections 2 and 5; Max, 2026-11-28). In a block of their own, as other work adds
# labels too. The texts are Claude's drafts of 2026-11-28, open for Max's edits.
MODEL_LABELS <- c(
  MODEL_LABELS,
  r1 = "R1: attributes and random constants",
  r1_yd = "R1 + year × demand",
  r2 = "Main model: + the expert's characteristics",
  r2_yd = "Main model + year × demand",
  r2_slopes = "Main model + attribute × profession",
  r2_trimmed = "Main model without the fastest and slowest 5%",
  r2_bafa = "Main model + heat pumps funded by BAFA",
  r2_preferences = "Main model + time and risk preferences",
  r2_views = "Main model + barriers and criteria"
)
MODEL_CODES_NOTE <- paste(
  MODEL_CODES_NOTE,
  "In the run of December 2026, r1 is the registered R1, the attributes and the",
  "random constants; r2, the main model, adds every characteristic of the expert",
  "that was asked of all and answered by at least 95%; _yd adds year × demand;",
  "r2_slopes adds attribute × profession, r2_trimmed leaves out the fastest and",
  "the slowest 5%, and r2_bafa, r2_preferences and r2_views add the heat pumps",
  "BAFA funded at the expert's postcode on applications of 2021 to 2023, the",
  "time and risk preferences, and the barriers and criteria to the final main",
  "model."
)
TERM_LABELS <- bind_rows(TERM_LABELS, tribble(
  ~term,                     ~label,                                          ~panel,
  "owner_or_manager",        "Owner or managing director",                    "The expert",
  "log_employees_c",         "Employees (log of 1 + employees)",              "The expert",
  "log_revenue_c",           "Revenue (log of the middle of its class)",      "The expert",
  "log_households_c",        "Households advised (log of 1 + households)",    "The expert",
  "adviser_not_asked",       "Energy adviser not asked the households advised", "The expert",
  "area_50km",               "Service area up to 50 km",                      "The expert",
  "area_100km",              "Service area up to 100 km or nationwide",       "The expert",
  "other_main_customer",     "Main customers other than private households",  "The expert",
  "heard_carbon_price",      "Has heard of the carbon price",                 "The expert",
  "education_university",    "University degree",                             "The expert",
  "tp_score_c",              "Patience (staircase score)",                    "The expert",
  "risk_score_c",            "Risk tolerance (staircase score)",              "The expert",
  "barriers_renewable_c",    "Barriers to renewable heating ticked",          "The expert",
  "barriers_dh_c",           "Barriers to district heating ticked",           "The expert",
  "barriers_conventional_c", "Barriers to conventional heating ticked",       "The expert",
  "criterion_technical",     "Customers' main criterion technical",           "The expert",
  "criterion_future_proof",  "Customers' main criterion future-proof",        "The expert",
  "bafa_log_heat_pumps_c",   "Heat pumps funded by BAFA at the postcode (log of 1 + number)", "The expert"
))
# The slope model: each attribute of the design × the profession, against the
# energy advisers, in the panel of the household. The attributes as in the
# estimation scripts (attribute_terms).
SLOPE_ATTRIBUTES <- c("age_60", "income_low", "heating_oil", "replacement_urgent",
                      "built_2000", "demand_70", "demand_200", "floor_heating")
SLOPE_LABELS <- TERM_LABELS$label[match(SLOPE_ATTRIBUTES, TERM_LABELS$term)]
TERM_LABELS <- bind_rows(TERM_LABELS, tibble(
  term = c(paste0(SLOPE_ATTRIBUTES, "_x_hvac"), paste0(SLOPE_ATTRIBUTES, "_x_sweep")),
  label = c(paste(SLOPE_LABELS, "× HVAC installers"),
            paste(SLOPE_LABELS, "× chimney sweeps")),
  panel = "The household"
))
# The constant and the profession of the paper's models, whose tables show the
# profession as two terms against the energy advisers (Claude's draft,
# 2026-12-05)
TERM_LABELS <- bind_rows(TERM_LABELS, tribble(
  ~term,          ~label,                                       ~panel,
  "(Intercept)",  "Constant",                                   "The expert",
  "is_hvac",      "HVAC installer (against energy adviser)",    "The expert",
  "is_sweep",     "Chimney sweep (against energy adviser)",     "The expert"
))
EFFECT_LABELS <- bind_rows(EFFECT_LABELS, tribble(
  ~effect,                  ~label,                                     ~block,        ~unit,
  "owner",                  "Owner or managing director",               "The expert",  "",
  "log_employees",          "Employees",                                "The expert",  "log of 1 + employees",
  "log_revenue",            "Revenue",                                  "The expert",  "log of euros, the middle of its class",
  "log_households",         "Households advised",                       "The expert",  "log of 1 + households",
  "adviser_not_asked",      "Energy adviser not asked the households advised", "The expert", "",
  "area_50km",              "Service area up to 50 km",                 "The expert",  "",
  "area_100km",             "Service area up to 100 km or nationwide",  "The expert",  "",
  "other_main_customer",    "Main customers other than private households", "The expert", "",
  "heard_carbon_price",     "Has heard of the carbon price",            "The expert",  "",
  "education_university",   "University degree",                        "The expert",  "",
  "tp_score",               "Patience",                                 "The expert",  "score",
  "risk_score",             "Risk tolerance",                           "The expert",  "score",
  "barriers_renewable",     "Barriers to renewable heating",            "The expert",  "barriers",
  "barriers_dh",            "Barriers to district heating",             "The expert",  "barriers",
  "barriers_conventional",  "Barriers to conventional heating",         "The expert",  "barriers",
  "criterion_technical",    "Customers' main criterion technical",      "The expert",  "",
  "criterion_future_proof", "Customers' main criterion future-proof",   "The expert",  "",
  "bafa_heat_pumps",        "Heat pumps funded by BAFA at the postcode", "The expert", "log of 1 + funded heat pumps"
))
# The profession as a change, every other characteristic of the expert held
# fixed (the paper's tab_characteristics_effects; Claude's draft, 2026-12-05)
EFFECT_LABELS <- bind_rows(EFFECT_LABELS, tribble(
  ~effect,             ~label,                                        ~block,        ~unit,
  "profession_hvac",   "HVAC installer rather than energy adviser",   "The expert",  "",
  "profession_sweep",  "Chimney sweep rather than energy adviser",    "The expert",  ""
))

# 8. The measures of the answers without a model -------------------------------
# Session B of 2026-11-28: the blocks K to P of the summary statistics (the draw,
# agreement between experts, slopes, the vignettes against behaviour, the
# staircases, the arms and the course). The texts are Claude's draft, open for
# Max's edits.

# The levels of the design in a word or two, for the table of the vignettes
# ranked by their share of heat pumps
LEVEL_SHORT_LABELS <- c(
  "Mitte 40" = "40s",
  "Mitte 60" = "60s",
  "65.000 € brutto im Jahr" = "€65,000",
  "unter 40.000 € brutto im Jahr" = "Below €40,000",
  "Gasheizung" = "Gas",
  "Ölheizung" = "Oil",
  "muss in den nächsten Jahren ersetzt werden" = "Due",
  "ist defekt und muss kurzfristig ersetzt werden" = "Broken",
  "1970" = "1970",
  "2000" = "2000",
  "120" = "120",
  "70" = "70",
  "200" = "200",
  "Heizkörper" = "Radiators",
  "eine Fußbodenheizung" = "Underfloor"
)
# The terms of research_terms(), one panel or row each, in this order
RESEARCH_TERM_LABELS <- c(
  profession = "Profession (Q2)",
  age = "Age (Q21)",
  years_since_training = "Years since training (Q23)",
  education = "Highest degree (Q22)",
  hp_course = "Course on heat pumps (Q24)",
  own_heating = "Heating at home (Q20)",
  prices = "Energy prices (Q15)",
  expectations = "Expected price changes (Q17)",
  owner = "Owner or managing director (Q0a)",
  employees = "Employees (Q3)",
  service_area = "Service area (Q6)",
  main_customers = "Private households the main customers (Q7)",
  carbon_price_heard = "Has heard of the carbon price (Q18)",
  hdd = "Heating degree days of the region"
)
# The characteristics of the paper's main model (CHARACTERISTIC_TERMS in
# regressors.R), with the stated prices and the expected changes, in the order of
# the five blocks of the paper (Max, 2026-12-03): one row each in the exhibits of
# the analysis without a model and of the experts. The price is "the price the
# expert states for the energy carrier" (Max, 2026-12-04).
CHARACTERISTIC_LABELS <- c(
  profession = "Profession (Q2)",
  prices = "Stated price of each energy carrier (Q15)",
  expectations = "Expected price change of each energy carrier (Q17)",
  hdd = "Heating degree days of the district",
  age = "Age (Q21)",
  years_since_training = "Years since training (Q23)",
  education = "University degree (Q22)",
  hp_course = "Course on heat pumps (Q24)",
  heating_at_home = "Heating at home (Q20)",
  owner = "Owner or managing director (Q0a)",
  employees = "Employees (Q3)",
  revenue = "Revenue (Q4)",
  households = "Households advised (Q10a)",
  households_not_asked = "Energy adviser not asked Q10a",
  service_area = "Service area (Q6)",
  main_customers = "Main customers (Q7)"
)
# The same without the questions, and short enough for the rows of a figure with
# a column per option (fig_explained_characteristics; Max, 2026-12-28)
CHARACTERISTIC_LABELS_SHORT <- c(
  profession = "Profession",
  prices = "Stated prices",
  expectations = "Expected price changes",
  hdd = "Heating degree days",
  age = "Age",
  years_since_training = "Years since training",
  education = "University degree",
  hp_course = "Course on heat pumps",
  heating_at_home = "Heating at home",
  owner = "Owner or manager",
  employees = "Employees",
  revenue = "Revenue",
  households = "Households advised",
  households_not_asked = "Households: not asked",
  service_area = "Service area",
  main_customers = "Main customers"
)
# The five blocks of the characteristics (BLOCK_ORDER in regressors.R) as the
# exhibits name them. The block "Prices" holds the stated price of each energy
# carrier and the expected change of that price (and, only in the robustness
# fit main_dummies, a dummy for a blank of either; until 2026-12-24 Model 2 held
# these dummies too), so the exhibits call it "Prices and expectations"; the
# code keeps the short name, which defines the fit `facts` and names the numbers
# of the text (Max, 2026-12-06, decisions of 3 December, 15.5 (b))
BLOCK_LABELS <- c(
  "Profession" = "Profession",
  "Prices" = "Prices and expectations",
  "Heating degree days" = "Heating degree days",
  "Person" = "Person",
  "Firm" = "Firm"
)
# The candidates of the rule of 95% (R_paper/02_define_sample.R, CANDIDATES), for
# the table of the availability of the characteristics; the question follows in
# the table
AVAILABILITY_LABELS <- c(
  profession = "Profession",
  owner = "Owner or managing director",
  employees = "Employees",
  households = "Households advised, of the advisers and sweeps asked; above 5,000 blank",
  revenue = "Revenue",
  service_area = "Service area",
  main_customers = "Private households the main customers",
  price_gas = "Stated price: gas",
  price_hpelec = "Stated price: heat-pump electricity",
  price_dh = "Stated price: district heating",
  price_oil = "Stated price: heating oil",
  price_pellet = "Stated price: pellets",
  expectation_gas = "Expected price change: gas",
  expectation_hpelec = "Expected price change: heat-pump electricity",
  expectation_dh = "Expected price change: district heating",
  expectation_oil = "Expected price change: heating oil",
  expectation_pellet = "Expected price change: pellets",
  carbon_price_heard = "Heard of the carbon price",
  time_preference = "Patience (staircase)",
  risk_preference = "Risk tolerance (staircase)",
  barriers = "Barriers",
  criteria = "What matters most to the customers",
  heating_at_home = "Heating at home",
  age = "Age",
  education = "Education",
  years_since_training = "Years since training",
  hp_course = "Course on heat pumps",
  bafa = "Heat pumps funded by BAFA at the postcode"
)
# The terms the reference models add (selection note, 4.5), for the measures of
# R/run_heterogeneity.R, which name each characteristic as RESEARCH_TERM_LABELS
# does. Apart from RESEARCH_TERM_LABELS, whose order sets the rows of the
# measures of the answers.
REFERENCE_TERM_LABELS <- c(
  bafa = "Heat pumps funded by BAFA at the postcode",
  preferences = "Time and risk preferences",
  views = "Barriers (Q19) and customers' criteria (Q28)"
)
# The outcomes in a word, for the columns of a table with one column per outcome
# that a slide must hold (the measures of R/run_heterogeneity.R); its rows keep
# OUTCOME_LABELS
OUTCOME_LABELS_SHORT <- c(
  "Wärmepumpe" = "Heat pump",
  "Pelletheizung" = "Pellet",
  "Hybridheizung" = "Hybrid",
  "Gas- oder Ölheizung" = "Gas/oil",
  "Gasheizung" = "Gas",
  "Ölheizung" = "Oil",
  "Fernwärme" = "District",
  "Keine Empfehlung" = "None"
)
# What a short name stands for, where a reader could not guess it from the word,
# for the note of an exhibit with these columns or panels (short_columns_note()).
# Since 2026-12-09 only "None": Gas/oil, Gas, Oil and District read as what
# they are, and the notes are short (Max, ToDos/exhibits_plan_261209.md, Q3 (a))
OUTCOME_SHORT_MEANINGS <- c(
  "Keine Empfehlung" = "no recommendation"
)
# The bands of age of the check of the staircases (Claude's proposal, agreed by
# Max, 2026-11-29)
AGE_BAND_LABELS <- c("Under 40", "40 to 49", "50 to 59", "60 and older")

# Colours: the two parts of a recommendation, the observed counts against the
# benchmark, the two questions on the expert's own systems, the heat demand of a
# house
EFFECT_PART_COLOURS <- c("The house" = "#eb6834", "The expert" = "#2a78d6")
COUNT_SERIES_COLOURS <- c("Observed" = "#2a78d6",
                          "Without differences between experts" = "#c3c2b7")
OWN_SHARE_COLOURS <- c("Recommended last year (Q10b)" = "#2a78d6",
                       "Installed in 2025 (Q11b)" = "#eb6834")
DEMAND_COLOURS <- c("70 kWh/m²" = "#86b6ef", "120 kWh/m²" = "#2a78d6",
                    "200 kWh/m²" = "#0d366b")
