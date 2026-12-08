################################################################################
# 11_replicate_draws.R — the fits behind the measures of the tastes, estimated
#                        again on randomly shifted draws: how far the draws
#                        move each measure
# Inputs : MODELS_DIR/<arm>/<fit>/model.rds and results.rds of the fits of
#          REPLICATE_FITS (06_estimate_models.R)
# Outputs: MODELS_DIR/<arm>/replicates.rds per arm (aggregates;
#          replicate_draws() in functions/replicate_draws.R); with
#          EES_IMPORTANCE_PILOT=1, replicates_importance.rds instead (the
#          pilot of importance sampling)
# Checks : those of replicate_draws(): the fits were estimated on mlogit's
#          Halton draws and have the same experts, draws and random constants;
#          each model gives its results' log-likelihood; a replicate's maximum
#          lies no lower than its start
################################################################################
# The check of the draws, fixed on 8 December before anything ran on it (Max,
# 2026-12-08, decisions of 3 December, 27.5.2): each fit behind the measures of
# section 21 of the check file is estimated again on N_REPLICATES sets of
# shifted draws of the same number and kind, and check_results.R (section 22)
# divides each measure's standard deviation over the reported estimate and the
# replicates' by its jackknife standard error. The run counts as stable where
# every row stays below REPLICATE_BAR and every replicate converged. First run
# on the fits on 5,000 draws of 8 December (27.5.3).
#
# After 10, so that an error here cannot stop the scripts the results rest on;
# no script but the check file reads what it writes. Without an argument it
# runs both arms, one after the other, each on N_WORKERS R sessions, at most
# one per replicate: both arms side by side would need too much memory on
# 5,000 draws (the review of 8 December). Each session's peak memory goes into
# the log. By hand, from the project folder in PowerShell, after 06:
#   $env:EES_N_WORKERS = "4"; Rscript R_paper/11_replicate_draws.R
# or one arm, Rscript R_paper/11_replicate_draws.R fw; for the fits on 5,000
# draws, $env:EES_FINAL_DRAWS = "5000" first. In RStudio: "Source" for both
# arms, or Sys.setenv(EES_ARM = "fw") in the console first for one. It loads
# the replicates where the fits have not changed.
#
# The pilot of importance sampling (Max, 2026-12-08, decisions of 3 December,
# 27.5.1 (b) and 27.5.4; decisions 29): with $env:EES_IMPORTANCE_PILOT = "1",
# 11 runs the pilot instead, on the fits on the plain draws: each fit's
# experts' proposals at the plain maximum of each set of draws, and the fit
# with importance sampling on the same draws from there: the estimation's
# draws (set 0, from the reported maximum) and the sets of the replicates on
# the plain draws (from their maxima), so it runs after them
# (functions/importance_sampling.R, functions/replicate_draws.R). It writes
# replicates_importance.rds and leaves replicates.rds as it is; the check
# file gives its verdict in section 22b.

source(file.path("R_paper", "setup.R"))

# 1. The arms -------------------------------------------------------------------
# The first argument on the command line, or the environment variable EES_ARM,
# names one arm; without either, both. commandArgs(trailingOnly = TRUE): what
# follows the script's name on the command line.
arguments <- commandArgs(trailingOnly = TRUE)
arms_to_run <- ARMS
if (Sys.getenv("EES_ARM") != "") {
  arms_to_run <- Sys.getenv("EES_ARM")
}
if (length(arguments) > 0) {
  arms_to_run <- arguments[1]
}
if (!all(arms_to_run %in% ARMS)) {
  stop("Name the arm, fw or nofw, or none for both: Rscript R_paper/11_replicate_draws.R fw")
}

# 2. The replicates of each arm, one after the other, and what they show ---------
# How each maximum got there, and each measure's standard deviation over the
# reported estimate and the replicates' (sd() leaves out a replicate that did
# not converge only with na.rm = TRUE; check_results.R takes no verdict then).
# The verdict, in jackknife standard errors, is the check file's (section 22).
# width: the tables print without breaking their rows.
options(width = 200)
if (IMPORTANCE_PILOT) {
  message("The pilot of importance sampling (EES_IMPORTANCE_PILOT = 1): set 0 and the ",
          "replicates on the plain draws, per arm")
}
for (arm_name in arms_to_run) {
  if (IMPORTANCE_PILOT) {
    replicates <- replicate_draws(arm_name, importance = TRUE)
  } else {
    replicates <- replicate_draws(arm_name)
  }
  cat("\nArm ", arm_name, ": ", replicates$n_replicates, " replicates",
      if (IMPORTANCE_PILOT) " and set 0, with importance sampling," else "",
      " on ", replicates$n_draws,
      " draws per expert, written ", format(replicates$date, "%Y-%m-%d %H:%M"), " in ",
      round(replicates$minutes, 1), " minutes; the most memory R used: ",
      round(replicates$peak_gb_main, 2), " GB in the session of 11, per replicate's session ",
      paste(round(replicates$peak_gb_sessions, 2), collapse = ", "), " GB\n", sep = "")
  print(as.data.frame(replicates$maxima %>%
                        mutate(scaled_gradient = formatC(scaled_gradient, format = "e",
                                                         digits = 1),
                               minutes = round(minutes, 1))),
        row.names = FALSE)
  # The experts' effective draws at each maximum (replicate -1: the reported
  # maximum on the plain draws), and for the pilot how well the modes were
  # found. Replicates on the plain draws saved before 8 December, 15:00 do not
  # record the effective draws, and load, as their fingerprint is unchanged
  # (the review of 8 December).
  if (is.null(replicates$effective)) {
    cat("The experts' effective draws: not recorded in this file, written before they were\n")
  } else {
    print(as.data.frame(replicates$effective %>%
                          mutate(median = round(median), p10 = round(p10))),
          row.names = FALSE)
  }
  if (IMPORTANCE_PILOT) {
    print(as.data.frame(replicates$proposals), row.names = FALSE)
  }
  # Each measure at replicate 0 (the reported maximum; for the pilot set 0's)
  # and its standard deviation over the sets; for the pilot also the value at
  # the reported maximum on the plain draws
  spread_of_measures <- replicates$measures %>%
    group_by(fit, measure, technology_1, technology_2) %>%
    summarise(reported = value[replicate == 0],
              sd_replicates = sd(value, na.rm = TRUE),
              replicates_missing = sum(is.na(value)),
              .groups = "drop")
  if (IMPORTANCE_PILOT) {
    spread_of_measures <- spread_of_measures %>%
      rename(set_0 = reported) %>%
      left_join(replicates$measures_start %>%
                  select(fit, measure, technology_1, technology_2, plain = value),
                by = c("fit", "measure", "technology_1", "technology_2"))
  }
  print(as.data.frame(spread_of_measures), row.names = FALSE)
  message("Arm ", arm_name, " is done: ",
          file.path(MODELS_DIR, arm_name, if (IMPORTANCE_PILOT) "replicates_importance.rds"
                    else "replicates.rds"))
}
message("The verdict: R_paper/check_results.R, section 22",
        if (IMPORTANCE_PILOT) "b, the pilot" else "")
