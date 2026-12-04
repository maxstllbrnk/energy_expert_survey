################################################################################
# 01_clean_data.R — from the raw exports to the cleaned data, one row per person
# Inputs : raw exports and syntax files (RAW_DIR, secure); batch overview, design
#          matrix, postcode lookups and degree days (PUBLIC_DATA_DIR); BAFA's
#          funded heating systems and the census (secure)
# Outputs: CLEAN_DATA_DIR/survey_main.*, vignettes_long.* (one row per started
#          questionnaire, nothing decided yet); experts.rds, vignettes.rds (one
#          row per person, every data decision made); REPORT_DIR/codebook.*,
#          unread_values.rds and .csv (what the raw stage could not read as a
#          label, a number or a date)
# Checks : see the steps in R_paper/cleaning/. Nothing here depends on the
#          sample of the paper, which 02_define_sample.R defines.
################################################################################
# In RStudio: open energy_expert_survey.Rproj, open this file, click "Source".
# In a terminal, from the project folder: Rscript R_paper/01_clean_data.R
# On a new computer, first install the recorded package versions: renv::restore().
# Raw data are only ever read, and nothing is written into the project folder.
#
# A synthetic run (Claude Code, see config.R) has no raw exports: it starts at step
# 06 from what R_paper/tests/simulate_data.R wrote.

source(file.path("R_paper", "setup.R"))
source(file.path("R_paper", "cleaning", "00_functions.R"), encoding = "UTF-8")
source(file.path("R_paper", "cleaning", "00_preferences.R"), encoding = "UTF-8")

# 1. The raw stage: read, stack, recode ----------------------------------------
# Steps 01 to 05 as they were in R/cleaning/, with one addition: steps 02 and 03
# count the values they could not read as a label, a number or a date
# (unread_values). Two kinds of label are expected: the "-oth-" of Q6 and Q22,
# LimeSurvey's code for "other", which 03_recode.R reads from the free text; and
# a soft-launch "weiß nicht" in Q7's ranks 1 to 5, which take their labels from
# the reference wave 161853, where that option did not exist, so it is NA as the
# soft-launch harmonisation of 02_read_stack.R intends. That is most likely the
# one unread label of cust_rank1 on the real data (2026-12-04).
if (!USE_SYNTHETIC_DATA) {
  versand <- load_versand()                                    # functions/frame.R
  source(file.path("R_paper", "cleaning", "01_codebook.R"), encoding = "UTF-8")
  source(file.path("R_paper", "cleaning", "02_read_stack.R"), encoding = "UTF-8")
  source(file.path("R_paper", "cleaning", "03_recode.R"), encoding = "UTF-8")
  source(file.path("R_paper", "cleaning", "04_vignettes.R"), encoding = "UTF-8")
  source(file.path("R_paper", "cleaning", "05_main.R"), encoding = "UTF-8")

  # What the raw stage could not read, per variable. Counts of what a cleaning
  # step did (project profile); a variable name is no answer.
  saveRDS(unread_values, file.path(REPORT_DIR, "unread_values.rds"))
  write_csv(unread_values, file.path(REPORT_DIR, "unread_values.csv"))
  message("The raw stage could not read ", sum(unread_values$unread), " of ",
          sum(unread_values$answered), " values as a label, a number or a date, in ",
          sum(unread_values$unread > 0), " of ", nrow(unread_values),
          " variables (", file.path(REPORT_DIR, "unread_values.csv"), ")")
  if (any(unread_values$unread > 0)) {
    print(unread_values %>% filter(unread > 0), n = Inf)
  }
}

# 2. The data decisions: one row per person ------------------------------------
source(file.path("R_paper", "cleaning", "06_experts_vignettes.R"), encoding = "UTF-8")

message("\nDone. Next: R_paper/02_define_sample.R")
