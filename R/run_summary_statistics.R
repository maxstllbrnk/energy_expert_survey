################################################################################
# run_summary_statistics.R — the summary statistics of the full sample and of the
#                            main sample: all tables, figures and maps, and the
#                            deck that shows them
# Inputs : CLEAN_DATA_DIR/experts.rds, vignettes.rds; FRAME_FILE (all secure)
# Outputs: OUTPUT_DIR/full_sample/summary_statistics/ and
#          OUTPUT_DIR/main_sample/summary_statistics/: tables/, figures/, maps/,
#          exhibits.csv, summary_statistics.pdf and .tex
# Checks : the main sample is the union of the samples of the estimation
#          scripts, one row per expert; the rest in the sections
################################################################################
# Run R/run_cleaning.R first. In RStudio: open energy_expert_survey.Rproj, open this
# file, click "Source". In a terminal, from the project folder:
#   Rscript R/run_summary_statistics.R
# Three samples have summary statistics:
#   full sample  everyone who started the questionnaire, with the response rates,
#                the sample flow and the cleaning (this script)
#   main sample  the experts of the models: every completer with an arm and a
#                profession, both arms pooled, which the paper and the slides
#                describe (this script; Max, 2026-12-01)
#   each arm     the sample of one estimation script, in its folder (the scripts)

source(file.path("R", "setup.R"))

experts <- readRDS(file.path(CLEAN_DATA_DIR, "experts.rds"))
vignettes <- readRDS(file.path(CLEAN_DATA_DIR, "vignettes.rds"))
frame <- load_frame()

# 1. The full sample -----------------------------------------------------------
run_summary_statistics(
  experts, vignettes,
  file.path(OUTPUT_DIR, "full_sample", "summary_statistics"),
  "everyone who started the questionnaire",
  frame = frame
)

# 2. The main sample: the experts of the models, both arms pooled --------------
# The same conditions as the samples of the estimation scripts (section 2 of
# each), with both arms: every completer with an arm and a profession. The arm
# follows from Q6a, so every completer has one; the line keeps an expert
# without one out, as no model has them. To change the sample of the models,
# change it here and in the estimation scripts alike.
experts_main <- experts %>%
  filter(is_complete,
         arm %in% c("fw", "nofw"),
         !is.na(expert_group))
vignettes_main <- vignettes %>%
  filter(resp_uid %in% experts_main$resp_uid)
stopifnot(!anyDuplicated(experts_main$resp_uid))
message("Main sample: ", nrow(experts_main), " experts (arm fw ",
        sum(experts_main$arm == "fw"), ", arm nofw ",
        sum(experts_main$arm == "nofw"), ")")
run_summary_statistics(
  experts_main, vignettes_main,
  file.path(OUTPUT_DIR, "main_sample", "summary_statistics"),
  "experts who completed the questionnaire, with a profession, both arms"
)
