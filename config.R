################################################################################
# config.R — the two roots, every path derived from them, and the constants of
#            the survey
# Inputs : config.local.R (git-ignored): SECURE_DIR and DROPBOX_DIR of this
#          machine
# Outputs: creates the cleaned-data and output folders if they are missing
# Checks : the roots are set, the secure folder and the public inputs exist
################################################################################
# The project lives in three places:
#   SECURE   SECURE_DIR, one folder on the secure drive. Personal data: the raw
#            exports, the cleaned data, the sampling frame and all output, as
#            the fitted models contain the data. Claude Code has no access.
#            SECURE_DIR/
#              260909_raw_energy_expert_survey_data/      raw LimeSurvey exports
#                limesurvey-syntax/                       and the syntax files
#              260909_cleaned_energy_expert_survey_data/  R/run_cleaning.R
#              260915_scraped_data/                       the sampling frame
#              BAFA/                                      BAFA's funded heating
#                                                         systems
#              census/                                    the census of 2022
#              output/                                    all output
#              output_quick/                              a quick run's output
#   DROPBOX  DROPBOX_DIR. Non-sensitive inputs only (public_data_dropbox/):
#            design matrix, batch overview, geodata, degree days.
#   PROJECT  this folder: code only, shared through GitHub. Nothing is written
#            here.

# 1. The roots -----------------------------------------------------------------
# The only two settings that differ between machines. Set both in config.local.R
# in the project root, with forward slashes (R reads "\" in a string as an
# escape character):
#   SECURE_DIR <- "I:/.../energy_experts_survey/wave_1_2026"
#   DROPBOX_DIR <- "C:/Users/<you>/Dropbox/Heating Transition/analysis_survey"
SECURE_DIR <- NA
DROPBOX_DIR <- NA
if (file.exists("config.local.R")) {
  source("config.local.R")
}

# A first run on the real data to see that everything runs: few draws, no
# cross-validation, the output in output_quick/ so that it is never taken for the
# real one. A run with FALSE estimates every model again.
QUICK_RUN <- FALSE
# A quick run next to a full run, without editing this file while the full run
# still has scripts to start: start that R session with the environment variable
# EES_QUICK_RUN=1. Sys.getenv(): the value of an environment variable, "" if unset.
if (Sys.getenv("EES_QUICK_RUN") == "1") {
  QUICK_RUN <- TRUE
}

# 2. Secure paths --------------------------------------------------------------
# A session of Claude Code (CLAUDECODE=1) may not touch the real data (project
# profile). It reads and writes synthetic data in a temporary folder instead, set
# by EES_SYNTHETIC_DIR, which tests/simulate_data.R fills with the same folders
# as the secure drive. A run on the real data never takes this branch.
USE_SYNTHETIC_DATA <- Sys.getenv("CLAUDECODE") == "1"
if (USE_SYNTHETIC_DATA) {
  SECURE_DIR <- Sys.getenv("EES_SYNTHETIC_DIR",
                           unset = file.path(Sys.getenv("TEMP"), "ees", "synthetic"))
}
if (is.na(SECURE_DIR) || is.na(DROPBOX_DIR)) {
  stop("Set SECURE_DIR and DROPBOX_DIR in config.local.R (see config.R, section 1).")
}
# A mistyped root would otherwise create the folders below in the wrong place and
# write personal data there
if (!USE_SYNTHETIC_DATA && !dir.exists(SECURE_DIR)) {
  stop("SECURE_DIR does not exist: ", SECURE_DIR,
       "\nFix it in config.local.R, or connect the secure drive.")
}
RAW_DIR <- file.path(SECURE_DIR, "260909_raw_energy_expert_survey_data")
SYNTAX_DIR <- file.path(RAW_DIR, "limesurvey-syntax")
CLEAN_DATA_DIR <- file.path(SECURE_DIR, "260909_cleaned_energy_expert_survey_data")
# The sampling frame: every expert and firm that was contacted, with e-mail,
# postcode and the list they were drawn from. The denominator of the response
# rates.
FRAME_FILE <- file.path(SECURE_DIR, "260915_scraped_data",
                        "260513_allexperts_unique_PLZ.rds")
# BAFA's funded heating systems of the BEG EM (Bundesförderung für effiziente
# Gebäude, Einzelmaßnahmen), for the reference model "main + BAFA" (selection note,
# 4.5): one file per technology, one sheet, one row per proof of use
# (Verwendungsnachweis), BAFA's export of 2024-07-05 with the funding up to 2023. On
# the secure drive in the folder BAFA (Max, 2026-11-29). TODO: the licence.
# openxlsx2 reads their binary format, .xlsb, which readxl cannot (Max,
# 2026-11-29). A synthetic run has .xlsx files instead, as R cannot write .xlsb.
BAFA_DIR <- file.path(SECURE_DIR, "BAFA")
BAFA_FILES <- c(
  heat_pumps = "2024-07-05  BEGEM_Wärmepumpe_Daten_bis_2023.xlsb",
  biomass = "2024-07-05  BEGEM_Biomasse_Daten_bis_2023.xlsb",
  solar_thermal = "2024-07-05  BEGEM_Solar_Daten_bis_2023.xlsb"
)
# The one sheet of each file
BAFA_SHEETS <- c(heat_pumps = "Wärmepumpe VN", biomass = "Biomasse VN",
                 solar_thermal = "Solar VN")
# The census of 2022 (Zensus 2022, Gebäude- und Wohnungszählung, 15 May 2022),
# for BAFA's heat pumps per building of the expert's district (Max, 2026-11-29):
# the published regional table of buildings and dwellings, read from its sheet
# CSV-Gebäude. On the secure drive in the folder census. TODO: the licence.
CENSUS_FILE <- file.path(SECURE_DIR, "census", "Regionaltabelle_Gebaeude_Wohnungen.xlsx")
if (USE_SYNTHETIC_DATA) {
  BAFA_FILES <- sub("[.]xlsb$", ".xlsx", BAFA_FILES)
}

# All output, one folder per estimation script (R/estimation/), plus the cleaning
# and the summary statistics of the full sample
OUTPUT_DIR <- file.path(SECURE_DIR, if (QUICK_RUN) "output_quick" else "output")
REPORT_DIR <- file.path(OUTPUT_DIR, "cleaning")
CODEBOOK_FILE <- file.path(REPORT_DIR, "codebook.csv")

# 3. Public inputs (read only) -------------------------------------------------
PUBLIC_DATA_DIR <- file.path(DROPBOX_DIR, "public_data_dropbox")
VERSAND_FILE <- file.path(PUBLIC_DATA_DIR, "LimeSurvey_Versanduebersicht_010726.xlsx")
VIGNETTE_FILE <- file.path(PUBLIC_DATA_DIR, "vignetten_kombinationen.xlsx")
# Eurostat: postcode to NUTS3 (GISCO; postcodes 2025, NUTS 2024), and heating
# and cooling degree days by NUTS3 region (nrg_chddr2_a)
PLZ_NUTS3_FILE <- file.path(PUBLIC_DATA_DIR, "pc2025_DE_NUTS-2024_v1.0.csv")
HDD_FILE <- file.path(PUBLIC_DATA_DIR, "hdd_cdd_nuts3.csv")
# Built once by R/geodata/build_plz_bundesland.R
GEODATA_DIR <- file.path(PUBLIC_DATA_DIR, "geodata")
PLZ_LOOKUP_FILE <- file.path(GEODATA_DIR, "plz_bundesland.csv")
BKG_DIR <- file.path(GEODATA_DIR, "bkg_vg2500")
BUNDESLAND_SHP <- file.path(BKG_DIR, "vg2500", "VG2500_LAN.shp")
KREIS_SHP <- file.path(BKG_DIR, "vg2500", "VG2500_KRS.shp")

# 4. Constants of the survey ---------------------------------------------------
REFERENCE_WAVE <- "161853"   # supplies the question wording for the codebook
N_VIGNETTES <- 6             # vignettes shown per expert
N_ATTRIBUTES <- 9            # design attributes per vignette
SURVEY_YEAR <- 2026          # age is SURVEY_YEAR minus the year of birth
HDD_YEAR <- 2025             # the year of the heating degree days

# The outlier rule of R/cleaning/06_experts_vignettes.R trims each answer at these
# quantiles. Here because the notes of the tables quote them.
TRIM_QUANTILES <- c(0.005, 0.995)
# How unanimous the surrounding postcodes have to be before the first three digits
# stand in for a postcode the lookup does not have. Used for the respondents
# (R/cleaning/03_recode.R) and the contacts (load_frame()), so that one postcode
# lands in one state on both sides of a response rate.
PLZ_PREFIX_MIN_PURITY <- 0.9

# The minimum cell (project profile): the files that come to Claude,
# check_results.txt and check_cleaning.txt, print every count and share as it
# is, however small (Max, 2026-12-04; until then a number there rested on at
# least 10 experts). A mean or a quantile there rests on at least 10 answers:
# in check_results.txt a probability or an effect averaged over fewer than 10
# observed experts prints as "<10", and the cleaning stops if a reference value
# would rest on fewer. MIN_N also marks a thin cell in check_cleaning.txt. Every other output shows every cell
# (Max, 2026-11-24): the summary statistics, the exhibits of the models, the
# cleaning report, the log of compute_ames(), the fit of compare_models() and
# results.xlsx. Until then they kept it too, and a response rate needed 30
# contacted persons (MIN_CONTACTS, gone).
MIN_N <- 10
# A name taken from free text (Q11c, the manufacturer) is shown only if at least
# this many experts wrote it, in every exhibit (Max, 2026-11-24; the number, 10 as
# until that day, is Claude's proposal, open)
MIN_FREE_TEXT_MENTIONS <- 10

# 5. Draws and workers ---------------------------------------------------------
# Halton draws per expert in the estimation; prediction draws for probabilities
# and AMEs (5,000 Halton draws are at least as accurate as the 100,000
# pseudo-random draws used before, benchmark of 2026-11-09); Krinsky-Robb draws,
# so that each 2.5% tail rests on 125 draws. Fewer in a synthetic run, which only
# tests the code, and in a quick run. N_WORKERS: the R sessions for the Hessian
# and the Krinsky-Robb loop; lower it if something else runs on this computer.
# N_DRAWS_PREDICTION_OTHER: the prediction draws of the sets of effects other than
# the main one (Max, 2026-11-14). Against 20,000 draws, at standard deviations of
# the constants as large as the models', 1,000 draws move an effect by at most
# 0.16 percentage points and 5,000 by 0.05 (synthetic (4pe), 2026-11-14).
if (USE_SYNTHETIC_DATA || QUICK_RUN) {
  N_DRAWS_MODEL <- 100
  N_DRAWS_PREDICTION <- 1000
  N_DRAWS_PREDICTION_OTHER <- 1000
  N_DRAWS_KR <- 200
} else {
  N_DRAWS_MODEL <- 1000
  N_DRAWS_PREDICTION <- 5000
  N_DRAWS_PREDICTION_OTHER <- 1000
  N_DRAWS_KR <- 5000
}
# The main set of effects, which leads every results workbook and which
# compare_models() reads: every expert of the sample at the reference vignette
# (Max, 2026-11-14)
MAIN_AMES <- "observed_reference"
N_WORKERS <- parallel::detectCores()
if (USE_SYNTHETIC_DATA) {
  N_WORKERS <- 2
}
# Both arms at once, each with about half the cores, without editing this file
# while a run reads it: start each R session with the environment variable
# EES_N_WORKERS, e.g. $env:EES_N_WORKERS = "4" in PowerShell before Rscript (Max,
# 2026-11-28). It overrides the lines above, also in a synthetic run.
# strtoi(): the text as a whole number, NA if it is none.
if (Sys.getenv("EES_N_WORKERS") != "") {
  N_WORKERS <- strtoi(Sys.getenv("EES_N_WORKERS"), base = 10L)
  if (is.na(N_WORKERS) || N_WORKERS < 1 || N_WORKERS > parallel::detectCores()) {
    stop("EES_N_WORKERS must be a whole number from 1 to ", parallel::detectCores(),
         ", the cores of this computer: ", Sys.getenv("EES_N_WORKERS"))
  }
}
# The primes of the Halton draws, one per random constant, in mlogit's order. They
# start again at 2 for each group of constants.
HALTON_PRIMES <- c(2, 3, 5, 7, 11, 13, 17, 19, 23, 29, 31, 37)

# 6. Create and check ----------------------------------------------------------
dir.create(REPORT_DIR, showWarnings = FALSE, recursive = TRUE)
dir.create(CLEAN_DATA_DIR, showWarnings = FALSE, recursive = TRUE)
required_inputs <- c(VERSAND_FILE, VIGNETTE_FILE, HDD_FILE)
missing_inputs <- required_inputs[!file.exists(required_inputs)]
if (length(missing_inputs) > 0) {
  stop("These inputs do not exist: ", paste(missing_inputs, collapse = ", "),
       "\nFix the roots at the top of config.R, or in config.local.R.")
}
message("Data: ", if (USE_SYNTHETIC_DATA) "SYNTHETIC, " else "", CLEAN_DATA_DIR,
        "\nOutput: ", OUTPUT_DIR,
        if (QUICK_RUN) "\nQUICK RUN: few draws, no cross-validation" else "")
