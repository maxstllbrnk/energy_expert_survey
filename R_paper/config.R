################################################################################
# config.R — the two roots, every path derived from them, and the constants of
#            the survey, for the scripts of the paper (R_paper/)
# Inputs : config.local.R in the project root (git-ignored): SECURE_DIR and
#          DROPBOX_DIR of this machine
# Outputs: creates the folders of the paper's output if they are missing
# Checks : the roots are set, the secure folder and the public inputs exist
################################################################################
# R_paper/ holds every script that produces something for the paper, and nothing
# else. It sources no file outside itself and reads nothing that the scripts in
# R/ wrote. It relies on four things in the project root: renv.lock (the package
# versions), .Rprofile (which activates renv), config.local.R (the roots of this
# machine) and the working directory (every script runs from the project root).
#
# The project lives in three places:
#   SECURE   SECURE_DIR, one folder on the secure drive. Personal data: the raw
#            exports, the sampling frame and everything the paper's scripts
#            write, as the cleaned data and the fitted models contain the data.
#            Claude Code has no access.
#            SECURE_DIR/
#              260909_raw_energy_expert_survey_data/      raw LimeSurvey exports
#                limesurvey-syntax/                       and the syntax files
#              260915_scraped_data/                       the sampling frame
#              BAFA/                                      BAFA's funded heating
#                                                         systems
#              census/                                    the census of 2022
#              paper/                                     everything R_paper
#                                                         writes (section 3)
#   DROPBOX  DROPBOX_DIR. Non-sensitive inputs only (public_data_dropbox/):
#            design matrix, dispatch log, geodata, degree days.
#   PROJECT  this repository: code only, shared through GitHub. Nothing is
#            written here.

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

# A first run on the real data to see that everything runs: few draws, and the
# models and everything computed from them in paper/quick/, so that it is never
# taken for the real run. The cleaned data are the same in both.
QUICK_RUN <- FALSE
# A quick run without editing this file while another run still has scripts to
# start: start that R session with the environment variable EES_QUICK_RUN=1.
# Sys.getenv(): the value of an environment variable, "" if unset.
if (Sys.getenv("EES_QUICK_RUN") == "1") {
  QUICK_RUN <- TRUE
}

# The final run (Max, 2026-12-07, decisions of 3 December, 26 and 26.5 (a)):
# every fit on N_DRAWS_FINAL Halton draws per expert instead of N_DRAWS_MODEL.
# mlogit cannot hold that many draws in memory, so it estimates on
# N_DRAWS_MODEL draws as in the drafts, and refine_draws() moves each maximum to
# the maximum on N_DRAWS_FINAL draws, which every later step takes. The run
# writes to paper/draws_<N>/ (section 3), so that the drafts' run in paper/
# stays for the comparison (decisions 26). Set only by the environment variable
# EES_FINAL_DRAWS, e.g. $env:EES_FINAL_DRAWS = "5000" in PowerShell before
# Rscript, so that no file is edited for it. NA: the drafts' run.
N_DRAWS_FINAL <- NA
if (Sys.getenv("EES_FINAL_DRAWS") != "") {
  # strtoi(): the text as a whole number in base 10, NA where it is none
  N_DRAWS_FINAL <- strtoi(Sys.getenv("EES_FINAL_DRAWS"), base = 10L)
  if (is.na(N_DRAWS_FINAL)) {
    stop("EES_FINAL_DRAWS must be a whole number: ", Sys.getenv("EES_FINAL_DRAWS"))
  }
  if (QUICK_RUN) {
    stop("A quick run and the final run's draws (EES_FINAL_DRAWS) do not go together")
  }
}
# The final run with importance sampling (Max, 2026-12-08, decisions of 3
# December, 27.5.1 (b), 29.4, 29.6 and 31): every fit on N_DRAWS_FINAL draws
# per expert, each expert's draws placed by the expert's proposal
# (functions/importance_sampling.R), built at the fit's maximum on the plain
# draws. It starts from the run on N_DRAWS_PLAIN plain draws,
# paper/draws_<N_DRAWS_PLAIN>/, whose fits it copies and never writes to, and
# writes everything from 03 on to paper/importance_<N_DRAWS_FINAL>/, or
# paper/importance_<N_DRAWS_FINAL>_from_<N_DRAWS_PLAIN>/ where the two differ
# (section 3), so that the run on the plain draws stays for the slides of 14 December
# and the appendix. Set only by environment variables, in PowerShell before
# Rscript: $env:EES_IMPORTANCE = "1" together with EES_FINAL_DRAWS, and
# EES_PLAIN_DRAWS for the draws of the run on the plain draws, N_DRAWS_FINAL if
# unset (decisions 32.4: whether the plain maxima take the raised draws too,
# open). In the final run on the plain draws, N_DRAWS_PLAIN is N_DRAWS_FINAL.
IMPORTANCE_FINAL <- Sys.getenv("EES_IMPORTANCE") == "1"
if (IMPORTANCE_FINAL && is.na(N_DRAWS_FINAL)) {
  stop("The final run with importance sampling (EES_IMPORTANCE) needs EES_FINAL_DRAWS, its ",
       "draws per expert")
}
N_DRAWS_PLAIN <- N_DRAWS_FINAL
if (Sys.getenv("EES_PLAIN_DRAWS") != "") {
  if (!IMPORTANCE_FINAL) {
    stop("EES_PLAIN_DRAWS gives the run on the plain draws that the final run with importance ",
         "sampling starts from, and goes only with EES_IMPORTANCE = 1")
  }
  N_DRAWS_PLAIN <- strtoi(Sys.getenv("EES_PLAIN_DRAWS"), base = 10L)
  if (is.na(N_DRAWS_PLAIN)) {
    stop("EES_PLAIN_DRAWS must be a whole number: ", Sys.getenv("EES_PLAIN_DRAWS"))
  }
}

# 2. Secure inputs (read only) -------------------------------------------------
# A session of Claude Code (CLAUDECODE=1) may not touch the real data (project
# profile). It reads and writes synthetic data in a temporary folder instead, set
# by EES_SYNTHETIC_DIR, which R_paper/tests/simulate_data.R fills with the same
# folders as the secure drive. A run on the real data never takes this branch.
USE_SYNTHETIC_DATA <- Sys.getenv("CLAUDECODE") == "1"
if (USE_SYNTHETIC_DATA) {
  SECURE_DIR <- Sys.getenv("EES_SYNTHETIC_DIR",
                           unset = file.path(Sys.getenv("TEMP"), "ees", "paper"))
}
if (is.na(SECURE_DIR) || is.na(DROPBOX_DIR)) {
  stop("Set SECURE_DIR and DROPBOX_DIR in config.local.R (see R_paper/config.R, ",
       "section 1).")
}
# A mistyped root would otherwise create the folders below in the wrong place and
# write personal data there
if (!USE_SYNTHETIC_DATA && !dir.exists(SECURE_DIR)) {
  stop("SECURE_DIR does not exist: ", SECURE_DIR,
       "\nFix it in config.local.R, or connect the secure drive.")
}
RAW_DIR <- file.path(SECURE_DIR, "260909_raw_energy_expert_survey_data")
SYNTAX_DIR <- file.path(RAW_DIR, "limesurvey-syntax")
# The sampling frame: every expert and firm that was contacted, with e-mail,
# postcode and the list they were drawn from. The denominator of the response
# rates.
FRAME_FILE <- file.path(SECURE_DIR, "260915_scraped_data",
                        "260513_allexperts_unique_PLZ.rds")
# BAFA's funded heating systems of the BEG EM (Bundesförderung für effiziente
# Gebäude, Einzelmaßnahmen): one file per technology, one sheet, one row per
# proof of use (Verwendungsnachweis), BAFA's export of 2024-07-05 with the
# funding up to 2023 (Max, 2026-11-29). TODO: the licence. openxlsx2 reads their
# binary format, .xlsb, which readxl cannot. A synthetic run has .xlsx files
# instead, as R cannot write .xlsb.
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
# CSV-Gebäude. TODO: the licence.
CENSUS_FILE <- file.path(SECURE_DIR, "census", "Regionaltabelle_Gebaeude_Wohnungen.xlsx")
if (USE_SYNTHETIC_DATA) {
  BAFA_FILES <- sub("[.]xlsb$", ".xlsx", BAFA_FILES)
}

# 3. Everything the paper's scripts write --------------------------------------
# The folder of the paper's runs on the secure drive: paper_261224 since the
# changes of 24 December (how a blank is treated, the bounds of the stated
# prices, the revenue; README, "Changes to the protocol"), which change the
# cleaned data and
# Model 2, so everything from the cleaning on is run again. A folder of its own,
# so that the runs of 14 to 23 December stay in paper_updated/ as they are, the
# run that the draft of the paper compiles from among them (Max, 2026-12-24, on
# Claude's proposal; with "paper_updated" here the new runs would overwrite
# them).
# The runs until 14 December stay in paper/ (Max, 2026-12-14). No script writes
# to either any more; 12_report_numbers.R reads the pilot of importance
# sampling from paper/ (REPORT_PILOT_RUN_DIR, below). Who reads this folder:
# R_paper/README.md, "The runs after the changes of 24 December 2026". Below,
# paper/ stands for this folder.
PAPER_FOLDER <- "paper_261224"
# SECURE_DIR/paper/
#   data/        survey_main.rds (one row per started questionnaire) and
#                vignettes_long.rds (its vignettes); experts.rds (one row per
#                person) and vignettes.rds (one row per person x vignette);
#                sample.rds (one row per expert of the paper's sample),
#                answers.rds (one row per expert x answered vignette) and
#                reference_values.rds                             personal data
#   cleaning/    the codebook and what the cleaning counted
#   models/      <arm>/cells.rds and cells.csv (the experts behind each cell),
#                likelihood_noise.rds (the likelihood ratio of year x demand on
#                fresh draws); <arm>/<model>/model.rds, scores.rds,
#                jackknife_moves.rds (each expert's move), and the true moves
#                of the checks, newton_check_moves.rds and
#                thin_check_moves.rds                          personal data
#                results.rds, results.xlsx, code_state.rds, jackknife.rds,
#                newton_check.rds (arm nofw, house and main), thin_check.rds
#                (arm fw, main), band.rds (main_band), robustness.rds
#                (main_dummies, house_complete, main_complete), and jackknife/
#                with results.rds and .xlsx: the effects of 07 and 09, drawn
#                with the jackknife's variance (house and main)  aggregates
#   results/     the saved numbers of the scripts 05 and 07 to 09: model_free,
#                house, spread and explained.rds (aggregates)
#   exhibits/    tables/, figures/, maps/, numbers.tex, exhibits.csv: what goes
#                into the slides and the paper
#   deck/        the deck of every exhibit
#   report/      the report on the empirical strategy with the run's numbers
#                and tables of the data (12_report_numbers.R)  aggregates
#   logs/        one log per script, written by run_all.R: what the scripts
#                print, estimates and small counts included   stays on the drive
#   check_results.txt   the summary that may leave the secure drive
# A quick run keeps data/ and cleaning/ and writes everything else to
# paper/quick/. The final run on N_DRAWS_FINAL draws (section 1) keeps data/
# and cleaning/ and writes everything else to paper/draws_<N>/, with mlogit's
# fits on N_DRAWS_MODEL draws in its models/<arm>/mlogit/. 06 copies the
# drafts' fits there first, from DRAFTS_MODELS_DIR, which it only reads, so
# that mlogit's fits and their results load where nothing changed (their
# fingerprints decide).
PAPER_DIR <- file.path(SECURE_DIR, PAPER_FOLDER)
CLEAN_DATA_DIR <- file.path(PAPER_DIR, "data")
REPORT_DIR <- file.path(PAPER_DIR, "cleaning")
CODEBOOK_FILE <- file.path(REPORT_DIR, "codebook.csv")
DRAFTS_MODELS_DIR <- file.path(PAPER_DIR, "models")
RUN_DIR <- PAPER_DIR
if (QUICK_RUN) {
  RUN_DIR <- file.path(PAPER_DIR, "quick")
}
if (!is.na(N_DRAWS_FINAL)) {
  RUN_DIR <- file.path(PAPER_DIR, paste0("draws_", N_DRAWS_FINAL))
}
# The run whose fits a run starts from, which section 21 of the check file
# compares it with: the drafts for the final run on the plain draws, whose
# mlogit's fits 06 copies into models/<arm>/mlogit/; the final run on the
# plain draws for the final run with importance sampling, whose fits 06
# copies into models/<arm>/plain/ (START_FITS_FOLDER), and its mlogit's fits
# into models/<arm>/mlogit/. Both only read.
START_RUN_DIR <- PAPER_DIR
START_FITS_FOLDER <- "mlogit"
PLAIN_RUN_DIR <- NA
if (IMPORTANCE_FINAL) {
  PLAIN_RUN_DIR <- file.path(PAPER_DIR, paste0("draws_", N_DRAWS_PLAIN))
  START_RUN_DIR <- PLAIN_RUN_DIR
  START_FITS_FOLDER <- "plain"
  # The folder names the plain draws too where they differ from the final
  # ones, as 06 copies the plain fits only where the folder lacks them: two
  # runs that start from different plain draws (decisions 32.4 (a) and (b))
  # never share a folder (r-reviewer, 2026-12-08)
  RUN_DIR <- file.path(PAPER_DIR, paste0("importance_", N_DRAWS_FINAL))
  if (N_DRAWS_PLAIN != N_DRAWS_FINAL) {
    RUN_DIR <- file.path(PAPER_DIR, paste0("importance_", N_DRAWS_FINAL, "_from_",
                                           N_DRAWS_PLAIN))
  }
}
START_MODELS_DIR <- file.path(START_RUN_DIR, "models")
MODELS_DIR <- file.path(RUN_DIR, "models")
RESULTS_DIR <- file.path(RUN_DIR, "results")
EXHIBITS_DIR <- file.path(RUN_DIR, "exhibits")
DECK_DIR <- file.path(RUN_DIR, "deck")
LOGS_DIR <- file.path(RUN_DIR, "logs")
CHECK_FILE <- file.path(RUN_DIR, "check_results.txt")
# The report on the empirical strategy with the numbers of the run
# (12_report_numbers.R): compiled in REPORT_BUILD_DIR, from its copy of the
# report's source. The report quotes the check of the draws of the run on the
# plain draws that the final run started from, REPORT_PLAIN_RUN_DIR: on the
# real data draws_5000/ of the run's folder, on the synthetic data draws_500/.
# Named here, as the folder of a run with importance sampling does not name it
# where EES_PLAIN_DRAWS is unset. The pilot of importance sampling, which
# settled the final run's draws (decisions 32.3), is not run again (Max,
# 2026-12-14): on the real data the report quotes it from the run of 8
# December in the old folder paper/, read only, on the models before the
# households advised entered Model 2, REPORT_PILOT_RUN_DIR; on the synthetic
# data from draws_500/, where the synthetic pilot runs. Read by
# 12_report_numbers.R and tests/test_report_numbers.R only.
REPORT_BUILD_DIR <- file.path(RUN_DIR, "report")
REPORT_PLAIN_RUN_DIR <- file.path(PAPER_DIR, "draws_5000")
REPORT_PILOT_RUN_DIR <- file.path(SECURE_DIR, "paper", "draws_5000")
if (USE_SYNTHETIC_DATA) {
  REPORT_PLAIN_RUN_DIR <- file.path(PAPER_DIR, "draws_500")
  REPORT_PILOT_RUN_DIR <- REPORT_PLAIN_RUN_DIR
}

# 4. Public inputs (read only) -------------------------------------------------
PUBLIC_DATA_DIR <- file.path(DROPBOX_DIR, "public_data_dropbox")
VERSAND_FILE <- file.path(PUBLIC_DATA_DIR, "LimeSurvey_Versanduebersicht_010726.xlsx")
VIGNETTE_FILE <- file.path(PUBLIC_DATA_DIR, "vignetten_kombinationen.xlsx")
# Eurostat: postcode to NUTS3 (GISCO; postcodes 2025, NUTS 2024), and heating
# and cooling degree days by NUTS3 region (nrg_chddr2_a)
PLZ_NUTS3_FILE <- file.path(PUBLIC_DATA_DIR, "pc2025_DE_NUTS-2024_v1.0.csv")
HDD_FILE <- file.path(PUBLIC_DATA_DIR, "hdd_cdd_nuts3.csv")
# The lookup of postcodes and federal states, built once from the BKG's
# boundaries and GeoNames (R/geodata/build_plz_bundesland.R, outside R_paper, as
# it is not run again)
GEODATA_DIR <- file.path(PUBLIC_DATA_DIR, "geodata")
PLZ_LOOKUP_FILE <- file.path(GEODATA_DIR, "plz_bundesland.csv")
BKG_DIR <- file.path(GEODATA_DIR, "bkg_vg2500")
BUNDESLAND_SHP <- file.path(BKG_DIR, "vg2500", "VG2500_LAN.shp")
KREIS_SHP <- file.path(BKG_DIR, "vg2500", "VG2500_KRS.shp")

# 5. Constants of the survey ---------------------------------------------------
REFERENCE_WAVE <- "161853"   # supplies the question wording for the codebook
N_VIGNETTES <- 6             # vignettes shown per expert
N_ATTRIBUTES <- 9            # design attributes per vignette
SURVEY_YEAR <- 2026          # age is SURVEY_YEAR minus the year of birth
HDD_YEAR <- 2025             # the year of the heating degree days
# The two arms of the vignette experiment: with (fw) and without (nofw) the
# district-heating option, by the answer to Q6a
ARMS <- c("fw", "nofw")

# The outlier rule of R_paper/cleaning/06_experts_vignettes.R trims each answer
# at these quantiles, for the tables of means. Here because their notes quote
# them.
TRIM_QUANTILES <- c(0.005, 0.995)
# The households advised in the last year (Q10a): an answer above this many
# counts as not stated, in Model 2, the tables and the map weighted by them
# (Max, 2026-12-18). Here because their notes quote it.
HOUSEHOLDS_MAX <- 5000
# The revenue of the last fiscal year (Q4) was asked in classes. Each class
# counts with its middle, in euros; the open class above 3 million euros with
# 4.5 million, 1.5 times its lower end (Claude's proposal, agreed by Max,
# 2026-12-16, for the maps weighted by revenue). Model 2's term of the revenue
# is the log of this value (Max, 2026-12-24; README, "Changes to the protocol":
# one term, as the classes are ordered; the open class as in the maps is
# Claude's reading, agreed by Max, 2026-12-24). Read by
# R_paper/cleaning/06_experts_vignettes.R,
# which codes log_revenue, by 02_define_sample.R, which checks the revenue's
# quartiles against these values, and by 04_validate_survey.R, which weights
# its maps. The value of the open class is also written out in words: in the
# row of the revenue in CHARACTERISTIC_CODINGS (functions/regressors.R), in the
# note of map_heat_pump_revenue (04), in docs/exhibit_guide.csv, in the
# report's appendix A.1 and in both READMEs; tests/test_pipeline.R holds the
# six values by hand and fails when one changes here.
REVENUE_MIDPOINTS <- c(
  "unter 100.000 €" = 50000,
  "100.000 € bis unter 250.000 €" = 175000,
  "250.000 € bis unter 500.000 €" = 375000,
  "500.000 € bis unter 1 Million €" = 750000,
  "1 Million € bis unter 3 Millionen €" = 2000000,
  "über 3 Millionen €" = 4500000
)
# How unanimous the surrounding postcodes have to be before the first three digits
# stand in for a postcode the lookup does not have. Used for the respondents
# (R_paper/cleaning/03_recode.R) and the contacts (load_frame()), so that one
# postcode lands in one state on both sides of a response rate.
PLZ_PREFIX_MIN_PURITY <- 0.9

# The minimum cell (project profile): check_results.txt, which comes to Claude,
# prints its counts and shares as they are, however small (Max, 2026-12-04); a
# mean or a quantile there rests on at least 10 answers, as 02_define_sample.R
# stops if a reference value or the value that fills a blank would rest on
# fewer. MIN_N also marks a thin cell in check_results.txt. Every exhibit shows
# every cell (Max, 2026-11-24; for the exhibits of R_paper/ and its deck, the
# profile's exception of 2026-12-04).
MIN_N <- 10
# A name taken from free text is shown only if at least this many experts wrote
# it, in every exhibit (Max, 2026-11-24; the number is Claude's proposal, agreed
# by Max on 2026-12-14)
MIN_FREE_TEXT_MENTIONS <- 10

# 6. Draws and workers ---------------------------------------------------------
# Halton draws per expert in the estimation; prediction draws for probabilities
# and effects; Krinsky-Robb draws, so that each 2.5% tail rests on 125 draws.
# Fewer in a synthetic run, which only tests the code, and in a quick run.
# N_WORKERS: the R sessions for the Hessian and the Krinsky-Robb loop.
# N_DRAWS_EXPERT: the draws of the residual tastes, the same for every expert,
# over which Model 2 averages each expert's probabilities at the reference
# house (expert_spread_measures(); Max, 2026-12-15). N_DRAWS_EXPERT_POOLED:
# draws of its own for each expert, where the experts are pooled or averaged
# over the 128 houses (the numbers are Claude's choice).
if (USE_SYNTHETIC_DATA || QUICK_RUN) {
  N_DRAWS_MODEL <- 100
  N_DRAWS_PREDICTION <- 1000
  N_DRAWS_KR <- 200
  N_DRAWS_EXPERT <- 200
  N_DRAWS_EXPERT_POOLED <- 2
} else {
  N_DRAWS_MODEL <- 1000
  N_DRAWS_PREDICTION <- 5000
  N_DRAWS_KR <- 5000
  N_DRAWS_EXPERT <- 1000
  N_DRAWS_EXPERT_POOLED <- 4
}
# The final run's draws (section 1) start from mlogit's maximum on
# N_DRAWS_MODEL draws, so they must be more
if (!is.na(N_DRAWS_FINAL) && N_DRAWS_FINAL <= N_DRAWS_MODEL) {
  stop("EES_FINAL_DRAWS must be more than the ", N_DRAWS_MODEL,
       " draws mlogit estimates on: ", N_DRAWS_FINAL)
}
# The plain maxima only place the draws of importance sampling, so they take
# no more draws than it, and more than mlogit's
if (IMPORTANCE_FINAL && (N_DRAWS_PLAIN <= N_DRAWS_MODEL || N_DRAWS_PLAIN > N_DRAWS_FINAL)) {
  stop("EES_PLAIN_DRAWS must be more than the ", N_DRAWS_MODEL, " draws mlogit estimates on ",
       "and at most EES_FINAL_DRAWS: ", N_DRAWS_PLAIN)
}
# The draws of the direct test of the draws, part 4 of section 14c of the check
# file (Max, 2026-12-07, decisions of 3 December, 22.3 (iv)): the likelihood of
# each expert the check of the thin element left out, simulated again on draws
# of its own; in every run, as one expert's likelihood takes a moment. An even
# number, as each half gives the change on its own too. 20,000 is 20 times the
# drafts' 1,000 draws per expert and 4 times the 5,000 of the run on the plain
# draws, but only 1.7 times the 12,000 of the final run with importance
# sampling, whose halves have fewer draws than the fit (r-reviewer,
# 2026-12-08; whether to scale it with the fit's draws is open, decisions 33)
N_DRAWS_REDRAW <- 20000
# The check of the draws (Max, 2026-12-08, decisions of 3 December, 27.5.2),
# fixed before anything ran on it: each fit behind the measures of section 21
# of the check file estimated again on N_REPLICATES sets of randomly shifted
# draws (11_replicate_draws.R). A measure is stable where the standard
# deviation of its N_REPLICATES + 1 estimates, the reported one and the
# replicates', is below REPLICATE_BAR of its jackknife standard error, and the
# run where every measure is (check_results.R, section 22). With five
# estimates, a standard deviation is known to within about a third of itself
# (decisions 27.5.2); with the nine of the final run with importance sampling,
# to within about a quarter.
N_REPLICATES <- 4
REPLICATE_BAR <- 0.1
# The final run with importance sampling takes 8 replicates, each repeating
# the whole procedure (Max, 2026-12-08, decisions 28.3.1 (b) and 29.6 (a)
# (ii)); the measurement on the fits on 5,000 plain draws keeps 4
if (IMPORTANCE_FINAL) {
  N_REPLICATES <- 8
}
# The pilot of importance sampling (Max, 2026-12-08, decisions of 3 December,
# 27.5.1 (b); decisions 29): 11 takes each fit on the plain draws and repeats
# on each set of draws what the final run would do once, the experts'
# proposals built at the plain maximum of that set and the fit estimated with
# importance sampling on the same draws from there: on the estimation's draws
# (set 0, from the reported maximum) and on the N_REPLICATES sets of the
# replicates on the plain draws (from their maxima, which replicates.rds
# holds). check_results.R gives its verdict as for the replicates (section
# 22b). Set only by the environment variable EES_IMPORTANCE_PILOT,
# $env:EES_IMPORTANCE_PILOT = "1" in PowerShell before Rscript; then 11 runs
# the pilot and nothing else. Five sets take two rounds of R sessions with 3
# or 4 of them, so the pilot runs on 3 (EES_N_WORKERS = "3", run_all.R's
# header): as long, with less memory.
IMPORTANCE_PILOT <- Sys.getenv("EES_IMPORTANCE_PILOT") == "1"
if (IMPORTANCE_PILOT && IMPORTANCE_FINAL) {
  stop("The pilot (EES_IMPORTANCE_PILOT) runs on the fits on the plain draws, not in the final ",
       "run with importance sampling (EES_IMPORTANCE)")
}
# The coverage check of the intervals of share (a), its noise part and (a) less
# it in 09 (Max, 2026-12-06, decisions of 3 December, 15.4 (b)): the simulated
# estimates per arm and comparison, each with as many draws as N_DRAWS_KR. With
# 3,000, a coverage of 94% lies about 2.5 Monte Carlo standard errors
# (sqrt(0.95 x 0.05 / 3,000) = 0.4 points) from 95%; with 400, about 1.
N_COVERAGE_ESTIMATES <- 3000
# The band of the stated prices (the robustness list; Max, 2026-12-06, decisions
# of 3 December, 17.6 (iv)): a usable price below the cleaning's median over
# this factor, or above the median times it, counts as not stated in the fit
# main_band of 06, which is fitted next to Model 2 as a robustness check, and
# in the counts of the check of 15.7
PRICE_BAND <- 2
# The fewest experts per parameter of a robustness fit on a subsample of the
# experts (house_complete and main_complete of 06, on the experts without a
# blank) whose column tab_blank_robustness shows. Below it the column stays
# empty and its note says so, and sections 14d and 19b of the check file flag
# the fit, whose numbers they still print. The rule: the r-reviewer's of
# 2026-12-24, agreed by Max that day. The number: Max, 2026-12-25, on
# Claude's recommendation ("I agree with your recommendation, go with the bar
# of 4"), set once section 1 of his check file gave the experts without a
# blank and before any fit on them was seen. It
# lies below the experts per parameter of Model 2 on all experts of either
# group, so that it asks no more of a robustness fit than of Model 2 itself.
# Read by 09_explained.R, check_results.R and
# 12_report_numbers.R. On the synthetic data, whose groups are about a third
# as large, the bar is 1, so that a synthetic run reaches both branches, a
# column shown and a column left empty; no synthetic run reads the 4.
MIN_EXPERTS_PER_PARAMETER <- 4
if (USE_SYNTHETIC_DATA) {
  MIN_EXPERTS_PER_PARAMETER <- 1
}
# The check of a coefficient that few experts carry (Max, 2026-12-06, decisions
# of 3 December, 15.7 (b) and 17.6 (i)), in 06: in arm fw's Model 2, the element
# of L in the row of the gas or oil heating and the column of district heating;
# the true maxima without each of the experts who carry half of its jackknife
# variance, at most eight, side by side, and one without all of them together;
# and their stated prices of gas and district heating against the band
# (thin_element_check())
THIN_CHECK <- list(arm = "fw", fit = "main",
                   element = "chol.(Intercept):Fernwärme:(Intercept):Gas- oder Ölheizung",
                   share = 0.5, max_experts = 8, band = PRICE_BAND)
# The check of the Newton step in arm nofw, Models 1 and 2 (decisions of 3
# December, 14.2, and 15.3 (c), agreed by Max on 2026-12-06): the true maxima
# without each expert in a cell of fewer than MIN_N experts behind a
# coefficient, without the experts with the three largest moves, and without
# 20 experts drawn at random from the others, side by side (newton_check())
NEWTON_CHECK <- list(arm = "nofw", fits = c("house", "main"), n_largest = 3,
                     n_random = 20)
# The one set of effects of the paper: every expert of the sample at the
# reference vignette (Max, 2026-11-14 and 2026-12-02)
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
# The primes of the Halton draws, one per random constant, in mlogit's order
HALTON_PRIMES <- c(2, 3, 5, 7, 11, 13, 17, 19, 23, 29, 31, 37)

# 7. Create and check ----------------------------------------------------------
for (folder in c(CLEAN_DATA_DIR, REPORT_DIR, MODELS_DIR, RESULTS_DIR,
                 file.path(EXHIBITS_DIR, c("tables", "figures", "maps")),
                 DECK_DIR, LOGS_DIR)) {
  dir.create(folder, showWarnings = FALSE, recursive = TRUE)
}
required_inputs <- c(VERSAND_FILE, VIGNETTE_FILE, HDD_FILE)
missing_inputs <- required_inputs[!file.exists(required_inputs)]
if (length(missing_inputs) > 0) {
  stop("These inputs do not exist: ", paste(missing_inputs, collapse = ", "),
       "\nFix the roots in config.local.R.")
}
message("Data: ", if (USE_SYNTHETIC_DATA) "SYNTHETIC, " else "", CLEAN_DATA_DIR,
        "\nOutput: ", RUN_DIR,
        if (QUICK_RUN) "\nQUICK RUN: few draws" else "",
        if (!is.na(N_DRAWS_FINAL)) paste0("\nFINAL RUN: every fit on ", N_DRAWS_FINAL,
                                          " draws per expert, from mlogit's on ",
                                          N_DRAWS_MODEL) else "",
        if (IMPORTANCE_FINAL) paste0(", WITH IMPORTANCE SAMPLING, from the fits on ",
                                     N_DRAWS_PLAIN, " plain draws in ", PLAIN_RUN_DIR) else "")
