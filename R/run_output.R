################################################################################
# run_output.R — the exhibits of the models for the paper: tables, figures and
#                maps of every model, the models of a run compared, and the runs
#                compared, each folder with a deck to check them
# Inputs : OUTPUT_DIR/<estimation folder>/: run_info.rds, <model>/results.rds,
#          model_comparison/, heterogeneity/heterogeneity.rds (aggregates only;
#          no model.rds is read); OUTPUT_DIR/pooled_tests/, for the final models
# Outputs: OUTPUT_DIR/exhibits/<estimation folder>/ and exhibits/across_runs/:
#          tables/, figures/, maps/, exhibits.csv, exhibits.pdf;
#          exhibits/numbers.tex, exhibits/log.txt
# Checks : every term, effect, set, model and outcome has a label; the models of
#          a comparison share their sample; effects side by side only where they
#          are defined alike. No minimum cell: every cell is shown, however few
#          experts are behind it (Max, 2026-11-24)
################################################################################
# Run after the estimation scripts. It finds every estimation folder, model, set
# of effects, profile and outcome itself, so a new model needs no change here:
# it gets its own exhibits, and enters a comparison once its name is in
# models_compared. A new term or effect needs its label in R/functions/labels.R;
# the script stops and lists every one missing. What is not shown, and why, is on
# the last page of each deck. docs/results_contract.md, "The output script".

source(file.path("R", "setup.R"))

# 1. Settings ------------------------------------------------------------------
# The main run of each arm (Max, 2026-11-16), and the runs with the gas and the
# oil heating apart, compared with them
main_runs <- c(fw = "district_heating_grouped", nofw = "no_district_heating_grouped")
separate_runs <- c(fw = "district_heating", nofw = "no_district_heating")
# The main specification of the run of December 2026: the registered R2, with
# year × demand if the pooled test of pass 1 adopts it (selection note, 3.1;
# README, "How models are compared"), and R1 to match. final_models() reads the
# verdict from the test's file, as pass 2 of the estimation scripts does, so
# that no verdict is written into the code. Until the run of December 2026 the
# main model was m4pe_s, (4pe) with steps 1, 2, 6 and 7 of the expert's
# covariates (Max, 2026-11-23), and (4pe) before that (Max, 2026-10-29). R1
# gets every exhibit too, as the measures of R1 rest on it (Claude's proposal,
# agreed by Max, 2026-12-01).
final <- final_models()
main_model <- final[["r2"]]
full_models <- c(main_model, final[["r1"]])
# The comparisons within a run, each a table of models and their effects side by
# side; a model that a run does not have is left out there. The first is also
# the table of the arms side by side. The run of December 2026 (Claude's
# proposal, agreed by Max, 2026-12-01): R1 and the main model; the four models of the one
# test of pass 1; the main model and its reference models (selection note, 4.5);
# the main model and the slope model (4.4). The model without the fastest and
# the slowest 5% stands on another sample, so it joins no comparison. The models
# of the full run of November stay as they were compared then: the
# specifications build up to m4pe_s, and (6pe) stands next to (4pe), whose
# constants it splits by group (Claude's proposal, 2026-11-23, open).
models_compared <- list(
  main = c(final[["r1"]], main_model),
  year_x_demand = c("r1", "r1_yd", "r2", "r2_yd"),
  reference_models = c(main_model, "r2_bafa", "r2_preferences", "r2_views"),
  slopes = c(main_model, "r2_slopes"),
  specifications = c("m4", "m4p", "m4pe", "m4pe_s"),
  covariances = c("m4pe", "m6pe"),
  steps = c("m4pe", paste0("m4pe_", 1:8))
)
# The numbers the text quotes, as LaTeX macros in exhibits/numbers.tex: \macro
# prints the number. quantity: "ame", "se", "ci_low", "ci_high" (percentage
# points) or "probability" (percent, with effect NA). Letters only in a macro.
text_numbers <- tribble(
  ~macro,                ~arm,   ~model,     ~set,                 ~profile,      ~effect,              ~outcome,     ~quantity,
  "hpBaselineFw",        "fw",   main_model, "observed_reference", "All experts", NA,                   "Wärmepumpe", "probability",
  "hpBaselineNofw",      "nofw", main_model, "observed_reference", "All experts", NA,                   "Wärmepumpe", "probability",
  "hpUrgentFw",          "fw",   main_model, "observed_reference", "All experts", "replacement_urgent", "Wärmepumpe", "ame",
  "hpUrgentNofw",        "nofw", main_model, "observed_reference", "All experts", "replacement_urgent", "Wärmepumpe", "ame"
)

# The folders left out of the exhibits, and why (Claude's proposal, 2026-12-01,
# open). district_heating holds, next to the models of the run of December, the
# models of the first runs of the new pipeline (9 to 16 November 2026), whose
# terms and sets the code no longer labels. Until 2026-12-01 the folder had no
# run_info.rds and was left out for that; the run of December wrote one. Left
# out until those models are moved out of the folder. What the exhibits lose
# with it: every exhibit of the ungrouped fw script, its models of December (the
# final R1 and main model) included; the comparison across runs of the gas and
# the oil heating as one outcome or apart in arm fw (separate_runs["fw"]); and
# the macros nExpertsFwSeparate, nChoicesFwSeparate, nDrawsModelFwSeparate and
# nDrawsKrFwSeparate of numbers.tex, which a text using them shows as missing
runs_left_out <- c("district_heating")

# 2. The exhibits --------------------------------------------------------------
run_output(main_runs, separate_runs, main_model, models_compared, full_models,
           text_numbers, runs_left_out = runs_left_out)
