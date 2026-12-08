################################################################################
# replicate_draws.R — the fits behind the measures of the tastes, estimated
#                     again on randomly shifted draws: how far the draws move
#                     each measure
# Inputs : the fits of one arm in MODELS_DIR/<arm>/<fit>/ (model.rds,
#          results.rds), as 06_estimate_models.R saved them
# Outputs: MODELS_DIR/<arm>/replicates.rds (aggregates): the shifts, each fit's
#          maximum on each set of shifted draws with how it got there, and the
#          measures of sections 21 and 22 of the check file at the reported
#          maximum and at each replicate's
# Checks : the fits have the same experts, draws and random constants; each
#          model gives its results' log-likelihood on its own draws; a
#          replicate's maximum lies no lower than its start
#          (R_paper/tests/test_replicate_draws.R: without a shift the draws are
#          the estimation's and the maximum is the reported one; the measures
#          at the reported maximum are 08's and 09's)
################################################################################
# Why (Max, 2026-12-08, decisions of 3 December, 27.5.2 and 27.5.3): the
# simulated likelihood, and so its maximum, depends on the draws. The final run
# on 5,000 draws moved several measures of the tastes by more than 0.1
# jackknife standard errors from the drafts on 1,000 (decisions 27.1), but a
# comparison with a run on fewer draws measures mostly that run's error. Here
# the run that is reported is measured: each fit is estimated again on
# N_REPLICATES other sets of draws of the same number and kind, and the
# standard deviation of a measure over the reported estimate and the
# replicates' is the part of its simulation error that differs from one set of
# draws to the next. The part that every set of the same number shares, the
# bias of the simulated log-likelihood, it does not see (the econometrics
# report, section 4.7). The check file divides the standard deviation by the
# measure's jackknife standard error (section 22). The run counts as stable
# where every row of section 21 stays below REPLICATE_BAR, 0.1, and every
# replicate converged: a row whose true ratio is below 0.1 adds less than 1%
# to the variance of its number. Each ratio is estimated from five values, so
# the verdict errs towards NOT STABLE where many rows lie near the bar (its
# chances: the report, section 4.7). The check was fixed on 8 December, before
# anything ran on it.
#
# The draws: the Halton sequences of the estimation, one prime per random
# constant, shifted at random, (u + shift) mod 1, one shift per prime and
# replicate (randomised quasi-Monte Carlo; Train 2009, section 9.3.4), as the
# fresh draws of likelihood_noise() are made. Without a shift they are the
# estimation's draws. The same shifts for every fit of the arm, so that share
# (a), which compares two fits, takes both from the same draws, as the reported
# share (a) does. With importance sampling, both fits take the same shifted
# points, each moved to its own proposals, so their errors are less alike than
# on the plain draws; the pilot measures share (a) as the final run would have
# it.
#
# The maxima: from the reported maximum, by BFGS in the coordinates of its
# Hessian (maximum_without_expert() with no expert left out, as the checks of
# the jackknife find their maxima), converged where the scaled gradient
# g' H^{-1} g is below 1e-6; if not, BFGS starts again from where it stopped,
# at most twice, as in refine_draws(). The replicates run side by side on R
# sessions, one replicate per session with every fit of the arm, so that each
# session makes its draws once. A replicate's maximum that did not converge,
# or stopped with an error, is saved as such, and the check file takes no
# verdict where one is missing.
#
# Memory: each session holds the draws of its replicate and the data of the
# five fits, and records the most memory R used in it (gc()), as does the
# session that runs this function; 11 prints both and the check file the
# largest. 11 runs the arms one after the other, as both side by side would
# need too much memory on 5,000 draws (the review of 8 December).
#
# Importance sampling (decisions 27.5.1 (b); functions/importance_sampling.R).
# A fit that carries proposals (model$importance) is replicated on the shifted
# draws moved to its proposals, with their weights, as prepare_likelihood()
# moves the estimation's draws. The pilot (importance = TRUE; Max,
# 2026-12-08, decisions 29) takes the fits on the plain draws instead, and
# repeats on each set of draws what the final run would do once: it builds
# the proposals at the maximum on the plain draws of that set, and estimates
# the fit with importance sampling on the same draws from there. Set 0 is the
# estimation's draws, from the reported maximum: the estimate the final run
# would report. Set r is replicate r of the plain draws (replicates.rds, which
# must be of the fits on the drive), from that replicate's maximum. So each
# set repeats the whole procedure, the plain maximum it starts from included,
# and the spread over the sets compares with the spread over the plain
# estimates on the same draws. A set whose plain maximum did not converge has
# no start, and its maximum is missing. It writes replicates_importance.rds,
# beside the replicates of the plain draws, which it leaves as they are.

# The rows of the check: the fits whose standard deviations and correlations of
# the tastes 08 reports (SPREAD_FITS of 08_heterogeneity.R) and the comparisons
# of 09 whose share (a) section 21 shows (COMPARISONS of 09_explained.R).
# Model 2's variance of each taste is computed too, for the lines outside the
# verdict (decisions 26.8 (a) (ii)). The check file stops where these rows are
# not 08's and 09's.
REPLICATE_SPREAD_FITS <- c("house", "house_without_yd")
REPLICATE_COMPARISONS <- tribble(
  ~comparison,   ~small,             ~large,
  "house_main",  "house",            "main",
  "house_facts", "house",            "facts",
  "without_yd",  "house_without_yd", "main_without_yd"
)
REPLICATE_FITS <- c("house_without_yd", "house", "main_without_yd", "main", "facts")
# The seed of the shifts, set right before them (project profile)
REPLICATE_SEED <- 20261208
# The version of the pilot's procedure, saved with its replicates; the check
# file reads a pilot only of this version, so that replicates of an earlier
# procedure are never read as this one's (the review of 8 December)
PILOT_VERSION <- paste("2026-12-08: set 0 from the reported maximum, set r from the maximum",
                       "of replicate r on the plain draws; the proposals at each set's",
                       "start; the mirror within IMPORTANCE_MIRROR_RATIO jackknife",
                       "standard errors")

#' Each fit of one arm estimated again on randomly shifted draws, and the
#' measures of the check at the reported maximum and at each replicate's. Loads
#' the saved replicates if the fits have not changed.
#'
#' @param arm_name     "fw" or "nofw"
#' @param n_replicates sets of shifted draws (N_REPLICATES); the pilot takes
#'                     those of the replicates on the plain draws
#' @param n_workers    R sessions; at most one per replicate
#' @param importance   TRUE: the pilot of importance sampling, on fits on the
#'                     plain draws (above)
#' @param force        TRUE: compute even if the fits have not changed
#' @return list, saved as MODELS_DIR/<arm>/replicates.rds (the pilot:
#'   replicates_importance.rds): arm, fits, fingerprints (each fit's
#'   results$fingerprint), n_draws, n_replicates, seed, shifts (replicates x
#'   primes; the pilot: sets 0 to n_replicates, set 0 without a shift), thetas
#'   (by fit: the reported maximum in row 1, then each replicate's; the pilot:
#'   each set's maximum, set 0 in row 1), starts (by fit, the reported
#'   maximum), maxima (one row per fit x replicate: converged, restarts,
#'   iterations, scaled_gradient, log_likelihood_start, log_likelihood,
#'   minutes, error; the pilot: per set, 0 to n_replicates), measures (one row
#'   per measure x replicate, 0 the reported maximum; the pilot: 0 set 0's
#'   maximum), measures_start (the pilot: the measures at the reported
#'   maximum), effective (one row per fit x replicate: the experts' effective
#'   number of draws at that maximum, their median and 10th percentile, and
#'   how many experts rest on fewer than 100 and 500; replicate -1 at the
#'   reported maximum on the estimation's plain draws), importance (TRUE for
#'   the pilot), proposals (the pilot, by fit and set: the last diagonal
#'   element of L at the start in standard errors, whether it took the mirror,
#'   how many experts' modes have a gradient above IMPORTANCE_MODE_TOLERANCE,
#'   and the median of the experts' Newton steps), plain_fingerprint (the
#'   pilot: the fingerprint of the replicates on the plain draws it started
#'   from), pilot_version (the pilot: PILOT_VERSION), peak_gb_main (the most memory R used in
#'   this session, in GB), peak_gb_sessions (the same in each replicate's
#'   session), fingerprint, code_state, date, minutes
replicate_draws <- function(arm_name, n_replicates = N_REPLICATES,
                            n_workers = N_WORKERS, importance = FALSE, force = FALSE) {
  start_time <- Sys.time()
  est_dir <- file.path(MODELS_DIR, arm_name)
  replicates_file <- file.path(est_dir, "replicates.rds")
  if (importance) {
    replicates_file <- file.path(est_dir, "replicates_importance.rds")
  }
  fits <- REPLICATE_FITS

  # 1. The fits, and whether anything changed ----------------------------------
  results <- list()
  for (fit_name in fits) {
    results_file <- file.path(est_dir, fit_name, "results.rds")
    if (!file.exists(results_file)) {
      stop("No fit ", fit_name, " in arm ", arm_name, " (", results_file, "): run ",
           "06_estimate_models.R ", arm_name, " first")
    }
    results[[fit_name]] <- readRDS(results_file)
  }
  fingerprints <- c()
  draws_per_expert <- c()
  for (fit_name in fits) {
    fingerprints[fit_name] <- results[[fit_name]]$fingerprint
    draws_per_expert[fit_name] <- results[[fit_name]]$fit$n_draws_per_expert
  }
  # The pilot starts each set from the maximum of the replicate on the plain
  # draws of that set, so it needs the replicates of the fits on the drive,
  # and takes their number and shifts. It decides the mirror of each fit's
  # proposals by the jackknife's standard errors (importance_proposals()).
  # The fingerprint covers both.
  jackknife_vcov <- list()
  plain <- NULL
  if (importance) {
    for (fit_name in fits) {
      jackknife_file <- file.path(est_dir, fit_name, "jackknife.rds")
      if (!file.exists(jackknife_file)) {
        stop("No jackknife of fit ", fit_name, " in arm ", arm_name, " (", jackknife_file,
             "): run 06_estimate_models.R ", arm_name, " first")
      }
      jackknife_vcov[[fit_name]] <- readRDS(jackknife_file)$vcov
    }
    plain_file <- file.path(est_dir, "replicates.rds")
    if (!file.exists(plain_file)) {
      stop("Arm ", arm_name, ": the pilot starts from the replicates on the plain draws, and ",
           "there are none (", plain_file, "): run 11_replicate_draws.R without ",
           "EES_IMPORTANCE_PILOT first")
    }
    plain <- readRDS(plain_file)
    if (!identical(plain$fingerprints[fits], fingerprints[fits]) || isTRUE(plain$importance)) {
      stop("Arm ", arm_name, ": the replicates on the plain draws (", plain_file, ") are not ",
           "of the fits on the drive: run 11_replicate_draws.R without EES_IMPORTANCE_PILOT ",
           "again first")
    }
    n_replicates <- plain$n_replicates
  }
  # With the rows of the check, the primes and the method, so that a change of
  # any of them computes anew (project profile). The parts of the pilot are
  # added only for the pilot, so that the replicates of the fits on the plain
  # draws keep their fingerprint. A fit with importance sampling has results
  # of its own, so their fingerprints change with it.
  fingerprint_parts <- list(
    fingerprints, draws_per_expert, n_replicates, REPLICATE_SEED, HALTON_PRIMES,
    REPLICATE_SPREAD_FITS, REPLICATE_COMPARISONS,
    "mlogit's Halton draws, its primes and drop 100, shifted mod 1",
    paste("maximum_without_expert() from the reported maximum: BFGS, 500 iterations,",
          "reltol 1e-14, scaled gradient 1e-6, two restarts"),
    paste("measures of Sigma = L L': sd, correlation; share (a) = 1 - Sigma_jj of the",
          "larger fit / of the smaller; Sigma_jj of main"),
    "the peak memory of each R session saved"
  )
  if (importance) {
    fingerprint_parts <- c(fingerprint_parts, list(
      importance, PILOT_VERSION, IMPORTANCE_SHARE_PRIOR, IMPORTANCE_MIRROR_RATIO,
      IMPORTANCE_MODE_TOLERANCE, jackknife_vcov,
      paste("importance sampling: each expert's proposal at the fit's start, the mode of",
            "the posterior in z by Newton's method and its curvature; the first draws",
            "moved, the last share kept; weights phi / mixture"),
      paste("the mirror: half of the moved draws mirrored in the last coordinate where",
            "the last diagonal element of L is near 0 in the jackknife's standard errors"),
      plain$fingerprint,
      paste("the pilot: set 0 the estimation's draws from the reported maximum, set r",
            "replicate r of the plain draws from its maximum; the proposals at each start"),
      "the experts' effective draws at each maximum, summarised",
      paste("the proposals summarised: the experts whose gradient at the mode is above",
            "the tolerance, and the median of their Newton steps")
    ))
  }
  fingerprint <- rlang::hash(fingerprint_parts)
  if (!force && file.exists(replicates_file)) {
    saved <- readRDS(replicates_file)
    if (identical(saved$fingerprint, fingerprint)) {
      message("Arm ", arm_name, ": nothing changed, the replicates loaded from ",
              replicates_file)
      return(saved)
    }
  }

  # 2. Each fit's likelihood, without its draws, and its Hessian ----------------
  # prepare_likelihood() makes the fit's own draws, on which the model must give
  # the log-likelihood of its results: model.rds and results.rds belong
  # together (in the final run, the model holds the draws of N_DRAWS_FINAL).
  # Then the draws are let go, as each R session makes the shifted ones. The
  # Hessian at the reported maximum, from post_estimation(), gives the
  # coordinates of BFGS. chol(): the upper triangular R with R'R = H.
  # gc(reset = TRUE): from here, R counts the most memory it uses (step 7).
  # At the reported maximum, the experts' effective number of draws, summarised
  # (simulated_likelihood()): median, 10th percentile, and how many experts
  # rest on fewer than 100 and 500 draws. For the pilot, the jackknife's
  # standard errors of each fit, with which each session decides the mirror
  # of the proposals it builds at its start.
  invisible(gc(reset = TRUE))
  prepared <- list()
  starts <- list()
  factors <- list()
  effective <- tibble()
  se_by_fit <- NULL
  if (importance) {
    se_by_fit <- list()
    for (fit_name in fits) {
      se_by_fit[[fit_name]] <- sqrt(diag(jackknife_vcov[[fit_name]]))
    }
  }
  for (fit_name in fits) {
    model <- readRDS(file.path(est_dir, fit_name, "model.rds"))
    # The replicates shift mlogit's Halton draws with its own primes and drop
    # (halton = NA in the fit's call). A fit on other draws (halton = NULL:
    # pseudo-random draws; a list: primes of its own, as for constants by
    # group) would be compared with draws that are not its own shifted.
    if (!identical(eval(model$call$halton), NA)) {
      stop("Arm ", arm_name, ", fit ", fit_name, ": not estimated on mlogit's Halton draws ",
           "with its own primes, which the replicates shift")
    }
    if (importance && !is.null(model$importance)) {
      stop("Arm ", arm_name, ", fit ", fit_name, ": the pilot of importance sampling is for ",
           "fits on the plain draws, and this one carries proposals already")
    }
    prepared_fit <- prepare_likelihood(model)
    theta_hat <- results[[fit_name]]$coefficients
    at_reported <- simulated_likelihood(theta_hat, prepared_fit, want_scores = FALSE)
    log_likelihood <- at_reported$log_likelihood
    if (abs(log_likelihood - results[[fit_name]]$fit$log_likelihood) > 1e-6) {
      stop("Arm ", arm_name, ", fit ", fit_name, ": the model gives the log-likelihood ",
           round(log_likelihood, 4), " at its estimate, its results ",
           round(results[[fit_name]]$fit$log_likelihood, 4), ": model.rds and ",
           "results.rds are not of the same fit")
    }
    draws_each <- at_reported$effective_draws
    effective <- bind_rows(effective, tibble(
      fit = fit_name, replicate = -1, median = median(draws_each),
      p10 = unname(quantile(draws_each, 0.1)), below_100 = sum(draws_each < 100),
      below_500 = sum(draws_each < 500), experts = length(draws_each)
    ))
    prepared_fit$Z <- NULL
    prepared_fit$weights <- NULL
    prepared[[fit_name]] <- prepared_fit
    starts[[fit_name]] <- theta_hat
    hessian <- solve(results[[fit_name]]$inverse_hessian[names(theta_hat), names(theta_hat)])
    factors[[fit_name]] <- chol((hessian + t(hessian)) / 2)
    rm(model, prepared_fit)
    invisible(gc())
  }
  # The draws are made by position, expert by expert, so the fits must have the
  # same experts in the same order, as many draws per expert and the same
  # random constants, or share (a) would not take both fits from the same draws
  first <- prepared[[fits[1]]]
  for (fit_name in fits[-1]) {
    if (!identical(prepared[[fit_name]]$experts, first$experts) ||
        prepared[[fit_name]]$n_draws != first$n_draws ||
        prepared[[fit_name]]$K_r != first$K_r) {
      stop("Arm ", arm_name, ": the fits ", fits[1], " and ", fit_name, " differ in their ",
           "experts, their draws per expert or their random constants")
    }
  }
  n_draws <- first$n_draws
  n_experts <- first$n_experts
  primes <- HALTON_PRIMES[seq_len(first$K_r)]

  # 3. The shifts: one per replicate and prime, the same for every fit ---------
  # The pilot takes those of the replicates on the plain draws, and adds set
  # 0, the estimation's draws without a shift, in row 1
  set.seed(REPLICATE_SEED)
  shifts <- matrix(runif(n_replicates * length(primes)), n_replicates, length(primes),
                   dimnames = list(NULL, primes))
  if (importance) {
    if (!identical(plain$shifts, shifts)) {
      stop("Arm ", arm_name, ": the replicates on the plain draws have other shifts than ",
           "REPLICATE_SEED and the primes give")
    }
    shifts <- rbind(0, plain$shifts)
  }
  n_sets <- nrow(shifts)
  # The number of each set as the saved tables give it: the replicates 1 to
  # n_replicates, and for the pilot set 0 before them
  set_numbers <- seq_len(n_sets)
  if (importance) {
    set_numbers <- seq_len(n_sets) - 1
  }
  # Where each set starts, by fit: the reported maximum; for the pilot, set r
  # from the maximum of replicate r on the plain draws, where it converged
  # (row r + 1 of its thetas), and no start where it did not
  starts_by_set <- list()
  for (s in seq_len(n_sets)) {
    starts_by_set[[s]] <- starts
    if (importance && set_numbers[s] > 0) {
      for (fit_name in fits) {
        plain_converged <- plain$maxima$converged[plain$maxima$fit == fit_name &
                                                    plain$maxima$replicate == set_numbers[s]]
        if (isTRUE(plain_converged)) {
          starts_by_set[[s]][[fit_name]] <- plain$thetas[[fit_name]][set_numbers[s] + 1, ]
        } else {
          starts_by_set[[s]][fit_name] <- list(NULL)
        }
      }
    }
  }

  # 4. The maxima on the shifted draws, side by side ---------------------------
  # The R sessions start with --vanilla, without renv: .libPaths() gives them
  # the library of this session, from which they read mlogit's Halton
  # sequences. clusterCall(): calls a function once in each session. on.exit()
  # stops the sessions, also after an error.
  message("Arm ", arm_name, ": ", length(fits), " fits on ", n_sets, " sets of ",
          n_draws, " draws per expert",
          if (importance) ", with importance sampling (the pilot; set 0 unshifted)" else
            " shifted",
          ", on ", min(n_workers, n_sets), " R session(s)")
  cluster <- parallel::makeCluster(min(n_workers, n_sets), rscript_args = "--vanilla")
  on.exit(parallel::stopCluster(cluster))
  parallel::clusterCall(cluster, .libPaths, .libPaths())
  parallel::clusterExport(cluster, c("simulated_likelihood", "maximum_without_expert",
                                     "importance_proposals", "importance_draws",
                                     "IMPORTANCE_SHARE_PRIOR", "IMPORTANCE_MIRROR_RATIO",
                                     "IMPORTANCE_MODE_TOLERANCE"))
  # parLapply(): lapply on the sessions; they get the arguments after the
  # function
  replicate_results <- parallel::parLapply(
    cluster, seq_len(n_sets), replicate_maxima,
    shifts = shifts, primes = primes, n_draws = n_draws, n_experts = n_experts,
    prepared = prepared, starts_by_set = starts_by_set, factors = factors,
    se_by_fit = se_by_fit
  )

  # 5. The maxima, by fit, and each session's memory ----------------------------
  # Row 1 of a fit's thetas is the reported maximum, row r + 1 replicate r; for
  # the pilot, row s + 1 is set s, set 0 in row 1. So set or replicate r is in
  # row r + 1 either way.
  thetas <- list()
  maxima <- tibble()
  proposals <- tibble()
  for (fit_name in fits) {
    theta_names <- names(starts[[fit_name]])
    if (importance) {
      theta_rows <- matrix(NA_real_, n_sets, length(theta_names),
                           dimnames = list(paste("set", set_numbers), theta_names))
    } else {
      theta_rows <- matrix(NA_real_, n_sets + 1, length(theta_names),
                           dimnames = list(c("reported", paste("replicate", set_numbers)),
                                           theta_names))
      theta_rows[1, ] <- starts[[fit_name]]
    }
    for (s in seq_len(n_sets)) {
      maximum <- replicate_results[[s]]$maxima[[fit_name]]
      if (!is.null(maximum$theta)) {
        theta_rows[set_numbers[s] + 1, ] <- maximum$theta[theta_names]
      }
      maxima <- bind_rows(maxima, tibble(
        fit = fit_name,
        replicate = set_numbers[s],
        converged = maximum$converged,
        restarts = maximum$restarts,
        iterations = maximum$iterations,
        scaled_gradient = maximum$scaled_gradient,
        log_likelihood_start = maximum$log_likelihood_start,
        log_likelihood = maximum$log_likelihood,
        minutes = maximum$minutes,
        error = maximum$error
      ))
      if (!is.null(maximum$effective)) {
        effective <- bind_rows(effective, tibble(
          fit = fit_name, replicate = set_numbers[s], median = maximum$effective[["median"]],
          p10 = maximum$effective[["p10"]], below_100 = maximum$effective[["below_100"]],
          below_500 = maximum$effective[["below_500"]], experts = n_experts
        ))
      }
      if (!is.null(maximum$proposals)) {
        proposals <- bind_rows(proposals, tibble(
          fit = fit_name, replicate = set_numbers[s],
          last_element = maximum$proposals$last_element,
          last_ratio = maximum$proposals$last_ratio,
          mirror = maximum$proposals$mirror_last,
          modes_off = maximum$proposals$modes_off,
          median_newton_steps = maximum$proposals$median_newton_steps
        ))
      }
    }
    thetas[[fit_name]] <- theta_rows
  }
  peak_gb_sessions <- c()
  for (s in seq_len(n_sets)) {
    peak_gb_sessions[s] <- replicate_results[[s]]$peak_gb
  }
  below_start <- maxima %>%
    filter(converged, log_likelihood < log_likelihood_start - 1e-8)
  if (nrow(below_start) > 0) {
    stop("Arm ", arm_name, ": a replicate's maximum lies below its start: ",
         paste(below_start$fit, "replicate", below_start$replicate, collapse = ", "))
  }

  # 6. The measures at the reported maximum (replicate 0) and at each
  # replicate's ------------------------------------------------------------------
  # As 08 and 09 compute them (spread_measures(), explained_measures()), from
  # the covariance matrix of the tastes, Sigma = L L' (constants_covariance()):
  #   sd           sqrt(Sigma_jj), of each taste against the heat pump
  #   correlation  Sigma_jk / sqrt(Sigma_jj Sigma_kk), of each pair of tastes
  #   share (a)    1 - Sigma_jj of the larger fit / Sigma_jj of the smaller
  #   variance     Sigma_jj of Model 2, outside the verdict
  # A replicate that did not converge gives NA. For the pilot, replicate -1 is
  # the reported maximum on the plain draws, saved apart as measures_start,
  # and 0 is set 0's maximum with importance sampling.
  rows_to_measure <- 0:n_replicates
  if (importance) {
    rows_to_measure <- -1:n_replicates
  }
  outcomes <- results$main$outcomes
  reference <- results$main$reference
  technologies <- setdiff(outcomes, reference)
  pairs <- outcome_pairs(outcomes)
  for (fit_name in fits) {
    if (!identical(results[[fit_name]]$outcomes, outcomes)) {
      stop("Arm ", arm_name, ": the fits ", fit_name, " and main have different options")
    }
  }
  measures <- tibble()
  for (replicate in rows_to_measure) {
    Sigma <- list()
    for (fit_name in fits) {
      at_start <- replicate == -1 || (replicate == 0 && !importance)
      converged <- at_start ||
        isTRUE(maxima$converged[maxima$fit == fit_name & maxima$replicate == replicate])
      if (at_start) {
        Sigma[[fit_name]] <- constants_covariance(starts[[fit_name]], results[[fit_name]])
      } else if (converged) {
        Sigma[[fit_name]] <- constants_covariance(thetas[[fit_name]][replicate + 1, ],
                                                  results[[fit_name]])
      } else {
        Sigma[[fit_name]] <- matrix(NA_real_, length(outcomes), length(outcomes),
                                    dimnames = list(outcomes, outcomes))
      }
    }
    for (fit_name in REPLICATE_SPREAD_FITS) {
      S <- Sigma[[fit_name]]
      measures <- bind_rows(measures, tibble(
        fit = fit_name, measure = "sd", technology_1 = technologies,
        technology_2 = reference, replicate = replicate,
        value = unname(sqrt(diag(S)[technologies]))
      ))
      for (m in seq_len(nrow(pairs))) {
        a <- pairs$a[m]
        b <- pairs$b[m]
        if (outcomes[b] != reference) {
          measures <- bind_rows(measures, tibble(
            fit = fit_name, measure = "correlation", technology_1 = outcomes[a],
            technology_2 = outcomes[b], replicate = replicate,
            value = S[a, b] / sqrt(S[a, a] * S[b, b])
          ))
        }
      }
    }
    for (k in seq_len(nrow(REPLICATE_COMPARISONS))) {
      small <- diag(Sigma[[REPLICATE_COMPARISONS$small[k]]])[technologies]
      large <- diag(Sigma[[REPLICATE_COMPARISONS$large[k]]])[technologies]
      measures <- bind_rows(measures, tibble(
        fit = REPLICATE_COMPARISONS$comparison[k], measure = "share (a)",
        technology_1 = technologies, technology_2 = reference, replicate = replicate,
        value = unname(1 - large / small)
      ))
    }
    measures <- bind_rows(measures, tibble(
      fit = "main", measure = "variance", technology_1 = technologies,
      technology_2 = reference, replicate = replicate,
      value = unname(diag(Sigma$main)[technologies])
    ))
  }

  # 7. Saved --------------------------------------------------------------------
  # gc(): R's memory; its sixth column, the most used since the reset, in MB,
  # summed over its two kinds of memory (Ncells and Vcells)
  peak_gb_main <- sum(gc()[, 6]) / 1024
  minutes <- as.numeric(difftime(Sys.time(), start_time, units = "mins"))
  measures_start <- measures %>%
    filter(replicate == -1)
  measures <- measures %>%
    filter(replicate >= 0)
  replicates <- list(
    arm = arm_name, fits = fits, fingerprints = fingerprints, n_draws = n_draws,
    n_replicates = n_replicates, seed = REPLICATE_SEED, shifts = shifts,
    thetas = thetas, starts = starts, maxima = maxima, measures = measures,
    measures_start = measures_start, effective = effective, importance = importance,
    proposals = proposals, plain_fingerprint = plain$fingerprint,
    pilot_version = if (importance) PILOT_VERSION else NULL,
    peak_gb_main = peak_gb_main, peak_gb_sessions = peak_gb_sessions,
    fingerprint = fingerprint, code_state = record_code_state(),
    date = Sys.time(), minutes = minutes
  )
  saveRDS(replicates, replicates_file)
  message("Arm ", arm_name, ": ", basename(replicates_file), " written (", round(minutes, 1),
          " minutes; ", sum(maxima$converged), " of ", nrow(maxima), " maxima converged; ",
          "the most memory R used: ", round(peak_gb_main, 2), " GB in this session, ",
          round(max(peak_gb_sessions), 2), " GB in a replicate's session)")
  replicates
}

#' One replicate of every fit of an arm, on an R session of its own: the draws
#' shifted by one row of shifts, and each fit's maximum on them from its
#' start. Outside replicate_draws(), so that the sessions get only its
#' arguments, not the models.
#'
#' @param replicate which replicate: a row of shifts
#' @param shifts    replicates x primes, the columns named by prime
#' @param primes    the prime of each random constant, in mlogit's order
#' @param n_draws   draws per expert
#' @param n_experts experts
#' @param prepared  by fit: prepare_likelihood() without its draws (Z) and
#'                  weights; with importance sampling, with the fit's
#'                  proposals (importance)
#' @param starts_by_set by replicate, by fit: where the maximum starts (the
#'                  reported maximum; for the pilot, the plain draws' maximum
#'                  of that set), NULL for no start
#' @param factors   by fit: the Cholesky factor of the Hessian at the reported
#'                  maximum
#' @param se_by_fit NULL; for the pilot, by fit, the jackknife's standard
#'                  errors: each fit's proposals are built at its start, with
#'                  the mirror decided by them (importance_proposals())
#' @param max_iterations the iterations of one run of BFGS (a test sets 1, to
#'                  make it start again)
#' @return list(maxima, peak_gb): maxima by fit, list(theta, converged,
#'   restarts, iterations, scaled_gradient, log_likelihood_start,
#'   log_likelihood, effective (the experts' effective draws at the maximum:
#'   median, p10, below_100, below_500), proposals (the pilot: last_element,
#'   last_ratio, mirror_last, modes_off (the experts whose gradient at the mode
#'   is above IMPORTANCE_MODE_TOLERANCE), median_newton_steps), minutes,
#'   error), theta, effective and proposals NULL and error its message where
#'   the maximum had no start or stopped with an error; peak_gb, the most
#'   memory R used in the session, in GB
replicate_maxima <- function(replicate, shifts, primes, n_draws, n_experts,
                             prepared, starts_by_set, factors, se_by_fit = NULL,
                             max_iterations = 500) {
  # gc(reset = TRUE): from here, R counts the most memory it uses (step 3)
  invisible(gc(reset = TRUE))

  # 1. The shifted draws: for each random constant, experts x draws, the draws
  # of one expert consecutive in the sequence, as prepare_likelihood() takes
  # them from mlogit:::make.random.nb(). halton(): the sequence of a prime, as
  # mlogit makes it, without its first 100 elements; qnorm(): from uniform to
  # standard normal. One prime at a time, so that one sequence is in memory.
  # halton() builds the first p^k numbers of the sequence of the prime p, for
  # the smallest k that reaches the numbers it keeps, so up to p times as many:
  # for the prime 7 in arm fw on 5,000 draws, 7^9, about 40 million, to keep
  # 1,887 x 5,000 + 100, about 9.4 million. gc() gives that memory back
  # before the maxima start.
  Z <- vector("list", length(primes))
  for (k in seq_along(primes)) {
    u <- mlogit:::halton(primes[k], n_draws * n_experts, 100)
    u <- (u + shifts[replicate, as.character(primes[k])]) %% 1
    Z[[k]] <- t(matrix(qnorm(u), nrow = n_draws, ncol = n_experts))
    rm(u)
  }
  invisible(gc())

  # 2. Each fit's maximum on them, from its start. For the pilot, the fit's
  # proposals are built at its start first. A fit with proposals takes the
  # draws moved to them, with their weights (importance_draws()), as
  # prepare_likelihood() moves the estimation's. tryCatch(): an error in one
  # fit, or a missing start, is returned as its message, and the other fits
  # go on.
  maxima <- list()
  for (fit_name in names(prepared)) {
    start_time <- Sys.time()
    prepared_fit <- prepared[[fit_name]]
    maxima[[fit_name]] <- tryCatch({
      theta <- starts_by_set[[replicate]][[fit_name]]
      if (is.null(theta)) {
        stop("no start: the maximum on the plain draws of this set did not converge")
      }
      proposal_summary <- NULL
      if (!is.null(se_by_fit)) {
        prepared_fit$importance <- importance_proposals(theta, prepared_fit,
                                                        se = se_by_fit[[fit_name]])
        proposal_summary <- list(
          last_element = prepared_fit$importance$last_element,
          last_ratio = prepared_fit$importance$last_ratio,
          mirror_last = prepared_fit$importance$mirror_last,
          modes_off = sum(prepared_fit$importance$gradient_at_mode >
                            IMPORTANCE_MODE_TOLERANCE),
          median_newton_steps = median(prepared_fit$importance$newton_steps)
        )
      }
      if (is.null(prepared_fit$importance)) {
        prepared_fit$Z <- Z
      } else {
        moved <- importance_draws(Z, prepared_fit$importance)
        prepared_fit$Z <- moved$Z
        prepared_fit$weights <- moved$weights
        rm(moved)
      }
      log_likelihood_start <- simulated_likelihood(theta, prepared_fit,
                                                   want_scores = FALSE)$log_likelihood
      iterations <- 0
      for (attempt in 1:3) {
        maximum <- maximum_without_expert(integer(0), theta, prepared_fit,
                                          factors[[fit_name]], max_iterations)
        theta <- maximum$theta
        iterations <- iterations + maximum$iterations
        if (maximum$converged) {
          break
        }
      }
      # The experts' effective number of draws at the maximum, summarised
      at_maximum <- simulated_likelihood(theta, prepared_fit, want_scores = FALSE)
      draws_each <- at_maximum$effective_draws
      list(theta = theta, converged = maximum$converged, restarts = attempt - 1,
           iterations = iterations, scaled_gradient = maximum$scaled_gradient,
           log_likelihood_start = log_likelihood_start,
           log_likelihood = at_maximum$log_likelihood,
           effective = c(median = median(draws_each),
                         p10 = unname(quantile(draws_each, 0.1)),
                         below_100 = sum(draws_each < 100),
                         below_500 = sum(draws_each < 500)),
           proposals = proposal_summary,
           minutes = as.numeric(difftime(Sys.time(), start_time, units = "mins")),
           error = NA_character_)
    }, error = function(e) {
      list(theta = NULL, converged = FALSE, restarts = NA_integer_,
           iterations = NA_real_, scaled_gradient = NA_real_,
           log_likelihood_start = NA_real_, log_likelihood = NA_real_,
           effective = NULL, proposals = NULL,
           minutes = as.numeric(difftime(Sys.time(), start_time, units = "mins")),
           error = conditionMessage(e))
    })
    # The moved draws of this fit are let go before the next fit's
    rm(prepared_fit)
    invisible(gc())
  }

  # 3. The most memory R used in this session, in GB: gc()'s sixth column, the
  # most used since the reset, in MB, summed over Ncells and Vcells
  list(maxima = maxima, peak_gb = sum(gc()[, 6]) / 1024)
}
