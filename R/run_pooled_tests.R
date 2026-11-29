################################################################################
# run_pooled_tests.R — the tests of the run of December 2026, pooled over the
#                      two arms
# Inputs : OUTPUT_DIR/<grouped estimation folder>/comparison_pass_<k>/
#          model_comparison.rds of both arms, and the results.rds of the models
#          they compared
# Outputs: OUTPUT_DIR/pooled_tests/pooled_tests_comparison_pass_<k>.rds and
#          .xlsx, aggregates only
# Checks : each arm's comparison was made on the estimates its folder holds now
################################################################################
# Run it once pass 1 of both grouped estimation scripts is done: it prints
# whether year × demand enters the main model of both arms, the one choice left
# (selection note, section 3; README, "How models are compared"), and saves the
# verdict that pass 2 and the ungrouped scripts read. Run it again once pass 2 of
# both is done, for the pooled test of the slope model (selection note 4.4), a
# result, not a choice. Every pass whose comparisons both arms have is pooled, so
# pass 1 is pooled again then, with the same verdict if nothing changed.

source(file.path("R", "setup.R"))

# 1. Settings ------------------------------------------------------------------
arm_dirs <- c(fw = file.path(OUTPUT_DIR, "district_heating_grouped"),
              nofw = file.path(OUTPUT_DIR, "no_district_heating_grouped"))

# 2. Each pass that both arms have ---------------------------------------------
pooled_passes <- list()
for (pass_folder in c("comparison_pass_1", "comparison_pass_2")) {
  comparison_files <- file.path(arm_dirs, pass_folder, "model_comparison.rds")
  if (!all(file.exists(comparison_files))) {
    message("Not every arm has ", pass_folder, " yet: not pooled")
    next
  }
  pooled_passes[[pass_folder]] <- pool_tests(arm_dirs, pass_folder)
}
if (length(pooled_passes) == 0) {
  stop("No pass of both grouped estimation scripts is done yet")
}
