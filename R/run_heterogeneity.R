################################################################################
# run_heterogeneity.R — how much the experts differ (R1), and how much of it
#                       their characteristics predict (R2): the measures of the
#                       heterogeneity note from the saved models of every
#                       estimation folder
# Inputs : OUTPUT_DIR/<estimation folder>/<model>/results.rds, scores.rds and
#          model.rds of the models compared
# Outputs: OUTPUT_DIR/<estimation folder>/heterogeneity/heterogeneity.rds and
#          heterogeneity.xlsx, aggregates only; R/run_output.R makes the
#          exhibits from them
# Checks : in heterogeneity_measures() (R/functions/heterogeneity_measures.R)
################################################################################
# Run after the estimation scripts, then R/run_output.R. After pass 1 it compares
# R1 and the main model of the grouped scripts; after pass 2 also the reference
# models and the ungrouped scripts. A comparison whose models a folder does not
# have yet is left out, and the message says so; a folder whose models have not
# changed is loaded, not computed again. It reads model.rds and scores.rds, which
# hold data of the experts: run it where the estimation runs.

source(file.path("R", "setup.R"))

# 1. Settings ------------------------------------------------------------------
# The folders: the main run of each arm and the run with the gas and the oil
# heating apart (selection note, 4.6)
runs <- c("district_heating_grouped", "no_district_heating_grouped",
          "district_heating", "no_district_heating")
# The comparisons: a smaller model and a larger one that adds terms of the expert
# on the same sample. R1 and the main model with year × demand if the pooled
# test of pass 1 adopts it: final_models() reads the verdict from the test's
# file, so that no verdict is written into the code.
#   R2: what the characteristics predict of R1's spread
#   the reference models (selection note, 4.5): what of the main model's rest
#   lines up with BAFA's heat pumps, the time and risk preferences, or the
#   barriers and the customers' criteria
final <- final_models()
comparisons <- tribble(
  ~smaller,       ~larger,
  final[["r1"]],  final[["r2"]],
  final[["r2"]],  "r2_bafa",
  final[["r2"]],  "r2_preferences",
  final[["r2"]],  "r2_views"
)
# Each characteristic's columns, one Shapley part each: CHARACTERISTIC_COLUMNS
# (R/functions/heterogeneity_measures.R), next to the code that uses them. A
# new term of the expert in an estimation script needs its line there.

# 2. Each folder ---------------------------------------------------------------
for (run_name in runs) {
  est_dir <- file.path(OUTPUT_DIR, run_name)
  if (!dir.exists(est_dir)) {
    message(run_name, ": no such folder in ", OUTPUT_DIR, ", left out")
    next
  }
  heterogeneity_measures(est_dir, comparisons, CHARACTERISTIC_COLUMNS)
}
