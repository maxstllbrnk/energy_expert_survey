################################################################################
# measure_final_memory.R — the most memory an R session of the final run with
#                          importance sampling uses, and the time of one
#                          evaluation of the likelihood, measured on the
#                          synthetic data at the final run's draws and scaled
#                          to the real arms (the rules of 26.8 and 28.4)
# Inputs : the synthetic final run with importance sampling (its fits in
#          MODELS_DIR, the fits on the plain draws in plain/ beside them)
# Outputs: a table in the log: per arm and kind of R session, the most memory
#          R used in it on the synthetic data and scaled to the real arm (for
#          06's main session also what it holds while the other sessions
#          run), and the seconds of one evaluation of Model 2's likelihood with
#          its scores; no files
# Checks : none; a measurement. Scaled by the experts: what an R session holds
#          above what it holds at its start (the data of the decisions, the
#          draws, the arrays of a chunk of draws) grows with the experts of
#          the arm at the same draws per expert, and so does the time of an
#          evaluation. gc() counts the memory of R's objects; the operating
#          system holds somewhat more per session.
################################################################################
# Run from the project root, in a session with CLAUDECODE=1 and the variables
# of the synthetic final run with importance sampling, after its 06 (15 to 50
# minutes, the longer where other R sessions run beside it, which changes the
# seconds of an evaluation but not the memory; the draws per expert to
# measure, for importance sampling and for the plain maxima of the check of
# the draws, default 12,000 and 5,000):
#   $env:EES_MEASURE_DRAWS = "12000"; $env:EES_MEASURE_PLAIN = "5000"
#   Rscript R_paper/tests/measure_final_memory.R

source(file.path("R_paper", "setup.R"))
if (!USE_SYNTHETIC_DATA) {
  stop("R_paper/tests/measure_final_memory.R runs on synthetic data only")
}
if (!IMPORTANCE_FINAL) {
  stop("Set the variables of the synthetic final run with importance sampling: the ",
       "measurement reads its fits")
}
measure_draws <- strtoi(Sys.getenv("EES_MEASURE_DRAWS", unset = "12000"), base = 10L)
measure_plain <- strtoi(Sys.getenv("EES_MEASURE_PLAIN", unset = "5000"), base = 10L)
# The experts of the paper's sample in each arm (descriptive counts, as the
# check file prints them)
REAL_EXPERTS <- c(fw = 1887, nofw = 602)

#' The memory R uses now, and the most it used since gc(reset = TRUE), in GB:
#' gc()'s second and sixth columns, in MB, summed over Ncells and Vcells
used_gb <- function() {
  sum(gc()[, 2]) / 1024
}
peak_gb <- function() {
  sum(gc()[, 6]) / 1024
}

cluster <- parallel::makeCluster(1, rscript_args = "--vanilla")
parallel::clusterCall(cluster, .libPaths, .libPaths())
parallel::clusterExport(cluster, c("simulated_likelihood", "importance_draws",
                                   "fresh_log_likelihood", "maximum_without_expert",
                                   "replicate_maximum", "replicate_maxima", "halton_points",
                                   "importance_proposals", "IMPORTANCE_SHARE_PRIOR",
                                   "IMPORTANCE_MIRROR_RATIO", "IMPORTANCE_MODE_TOLERANCE"))
# What a session of the cluster holds at its start
start_worker <- parallel::clusterCall(cluster, function() sum(gc()[, 2]) / 1024)[[1]]
rm(list = intersect(ls(), c("model", "prepared")))
invisible(gc())
start_main <- used_gb()

rows <- tibble()
for (arm_name in ARMS) {
  est_dir <- file.path(MODELS_DIR, arm_name)
  cat("\nArm ", arm_name, ", ", format(measure_draws, big.mark = ","), " draws per expert:\n",
      sep = "")

  # 1. The main session of 06 and 11: Model 2's likelihood on the draws moved
  # to its proposals, and one evaluation with its scores, as refine_draws(),
  # post_estimation() and replicate_draws() do in turn, one fit at a time
  invisible(gc(reset = TRUE))
  model <- readRDS(file.path(est_dir, "main", "model.rds"))
  results <- readRDS(file.path(est_dir, "main", "results.rds"))
  if (is.null(model$importance)) {
    stop("Arm ", arm_name, ": Model 2 carries no proposals: not a run with importance sampling")
  }
  theta <- results$coefficients
  model$call$R <- measure_draws
  prepared <- prepare_likelihood(model)
  start_time <- Sys.time()
  at_theta <- simulated_likelihood(theta, prepared)
  seconds <- as.numeric(difftime(Sys.time(), start_time, units = "secs"))
  n_experts <- prepared$n_experts
  rows <- bind_rows(rows, tibble(arm = arm_name, session = "06 and 11, the main session",
                                 experts = n_experts, start = start_main, peak = peak_gb()))
  # What it holds while the other sessions compute the Hessian of a fit and its
  # jackknife: the fit with its prepared likelihood, the draws moved; its peak
  # above comes when the draws are moved, before those sessions start
  rm(at_theta)
  rows <- bind_rows(rows, tibble(arm = arm_name,
                                 session = "06, the main session while the others run",
                                 experts = n_experts, start = start_main, peak = used_gb()))

  # 2. A session of the Hessian, the jackknife or a check of 06: the fit's
  # prepared likelihood, sent from the main session, and one evaluation with
  # its scores. clusterCall(): calls a function in the session, with the
  # arguments after it, which arrive before it runs.
  peak_worker <- parallel::clusterCall(cluster, function(prepared, theta) {
    invisible(gc(reset = TRUE))
    at_theta <- simulated_likelihood(theta, prepared)
    sum(gc()[, 6]) / 1024
  }, prepared, theta)[[1]]
  rows <- bind_rows(rows, tibble(arm = arm_name,
                                 session = "06, the Hessian, the jackknife and the checks",
                                 experts = n_experts, start = start_worker, peak = peak_worker))

  # 3. A session of the fresh draws of the test of year x demand
  # (likelihood_noise()): the likelihood without its draws, sent from the main
  # session, and one set of draws, which the session makes and moves to the
  # proposals
  primes <- HALTON_PRIMES[seq_len(prepared$K_r)]
  prepared_light <- prepared
  prepared_light$Z <- NULL
  prepared_light$weights <- NULL
  rm(prepared)
  invisible(gc())
  shifts <- matrix(0.5, 1, length(primes), dimnames = list(NULL, primes))
  peak_noise <- parallel::clusterCall(cluster, function(theta, prepared, primes, shifts) {
    invisible(gc(reset = TRUE))
    value <- fresh_log_likelihood(1, theta, prepared, primes, shifts)
    sum(gc()[, 6]) / 1024
  }, theta, prepared_light, primes, shifts)[[1]]
  rows <- bind_rows(rows, tibble(arm = arm_name,
                                 session = "06, the fresh draws of the test of year x demand",
                                 experts = n_experts, start = start_worker, peak = peak_noise))
  rm(prepared_light)
  invisible(gc())

  # 4. A session of 11 (replicate_maxima()): the five fits without their
  # draws, the plain draws of a replicate, then its draws moved to the
  # proposals, as replicate_draws() sends them; one iteration of BFGS per run,
  # which is enough for the memory
  fits <- REPLICATE_FITS
  prepared_fits <- list()
  factors <- list()
  final <- list(plain_starts = list(), plain_factors = list(), se_plain = list(),
                proposals_from = c(), nested = c(), n_draws_plain = measure_plain)
  for (fit_name in fits) {
    model_fit <- readRDS(file.path(est_dir, fit_name, "model.rds"))
    results_fit <- readRDS(file.path(est_dir, fit_name, "results.rds"))
    results_plain <- readRDS(file.path(est_dir, START_FITS_FOLDER, fit_name, "results.rds"))
    final$proposals_from[fit_name] <- model_fit$fit_info$importance$built_at
    final$nested[fit_name] <- model_fit$fit_info$nested
    theta_plain <- results_plain$coefficients
    final$plain_starts[[fit_name]] <- theta_plain
    plain_hessian <- solve(results_plain$inverse_hessian[names(theta_plain), names(theta_plain)])
    final$plain_factors[[fit_name]] <- chol((plain_hessian + t(plain_hessian)) / 2)
    # One draw per expert: the data of the likelihood without its draws, which
    # the session makes itself
    model_fit$call$R <- 1
    prepared_fit <- prepare_likelihood(model_fit)
    prepared_fit$Z <- NULL
    prepared_fit$weights <- NULL
    prepared_fit$importance <- NULL
    prepared_fit$n_draws <- measure_draws
    prepared_fits[[fit_name]] <- prepared_fit
    theta_fit <- results_fit$coefficients
    hessian <- solve(results_fit$inverse_hessian[names(theta_fit), names(theta_fit)])
    factors[[fit_name]] <- chol((hessian + t(hessian)) / 2)
  }
  for (source_fit in unique(final$proposals_from)) {
    jackknife_plain <- readRDS(file.path(est_dir, START_FITS_FOLDER, source_fit, "jackknife.rds"))
    final$se_plain[[source_fit]] <- sqrt(diag(jackknife_plain$vcov))
  }
  replicate_shift <- matrix(0.5, 1, length(primes), dimnames = list(NULL, primes))
  # Not named `session`, which the tibble below names a column: inside tibble()
  # a later column would read that column, not this result
  replicate_run <- parallel::clusterCall(cluster, replicate_maxima, 1, replicate_shift, primes,
                                         measure_draws, n_experts, prepared_fits, NULL, factors,
                                         NULL, final, 1)[[1]]
  peak_replicate <- replicate_run$peak_gb
  rows <- bind_rows(rows, tibble(arm = arm_name, session = "11, a replicate",
                                 experts = n_experts, start = start_worker,
                                 peak = peak_replicate))
  cat("   One evaluation of Model 2's likelihood with its scores: ", round(seconds, 1),
      " seconds on the synthetic arm (", n_experts, " experts), about ",
      round(seconds * REAL_EXPERTS[[arm_name]] / n_experts), " on the real one\n", sep = "")
  # Each arm's rows as measured, so that an error in the next arm keeps them
  print(as.data.frame(rows %>% filter(arm == arm_name) %>%
                        mutate(start = round(start, 2), peak = round(peak, 2))),
        row.names = FALSE)
  rm(model, results, prepared_fits, factors, final, replicate_run)
  invisible(gc())
}

# 5. Scaled to the real arms --------------------------------------------------------
table <- rows %>%
  mutate(real_experts = REAL_EXPERTS[arm],
         real_peak = start + (peak - start) * real_experts / experts) %>%
  transmute(arm, session, experts, synthetic_gb = round(peak, 2), real_experts,
            real_gb = round(real_peak, 2))
cat("\nThe most memory R used in each kind of R session, in GB, at ",
    format(measure_draws, big.mark = ","), " draws per expert with importance sampling (",
    format(measure_plain, big.mark = ","), " for the plain maxima of 11):\n", sep = "")
print(as.data.frame(table), row.names = FALSE)
parallel::stopCluster(cluster)
