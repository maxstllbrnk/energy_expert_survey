################################################################################
# replicate_draws.R — the fits behind the measures of the tastes, estimated
#                     again on randomly shifted draws: how far the draws move
#                     each measure
# Inputs : the fits of one arm in MODELS_DIR/<arm>/<fit>/ (model.rds,
#          results.rds), as 06_estimate_models.R saved them; in the final run
#          with importance sampling also the fits on the plain draws it started
#          from (MODELS_DIR/<arm>/plain/<fit>/: results.rds, jackknife.rds)
# Outputs: MODELS_DIR/<arm>/replicates.rds (aggregates): the shifts, each fit's
#          maximum on each set of shifted draws with how it got there, and the
#          measures of sections 21 and 22 of the check file at the reported
#          maximum and at each replicate's
# Checks : the fits have the same experts, draws and random constants; each
#          model gives its results' log-likelihood on its own draws; a
#          replicate's maximum lies no lower than its start; in the final run
#          with importance sampling, each fit carries proposals and started from
#          the fit on the plain draws beside it, and a nested fit with the same
#          proposals gives its own log-likelihood at its maximum
#          (R_paper/tests/test_replicate_draws.R: without a shift the draws are
#          the estimation's and the maximum is the reported one; the measures
#          at the reported maximum are 08's and 09's;
#          R_paper/tests/test_final_check.R: the final run's procedure without
#          a shift gives the reported fits)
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
# report, section 4.6, "The Check of the Draws"). The check file divides the
# standard deviation by the measure's jackknife standard error (section 22). The run counts as stable
# where every row of section 21 stays below REPLICATE_BAR, 0.1, and every
# replicate converged: a row whose true ratio is below 0.1 adds less than 1%
# to the variance of its number. Each ratio is estimated from N_REPLICATES + 1
# values, so the verdict errs towards NOT STABLE where many rows lie near the
# bar (its chances: the report, section 4.6, and the note of section 22). The
# check was fixed on 8 December, before anything ran on it.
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
# at most twice, as in refine_draws() (replicate_maximum()). The replicates run
# side by side on R sessions, one replicate per session with every fit of the
# arm, so that each session makes its draws once. A replicate's maximum that
# did not converge, or stopped with an error, is saved as such, and the check
# file takes no verdict where one is missing.
#
# Memory: each session holds the draws of its replicate and the data of the
# five fits, and records the most memory R used in it (gc()), as does the
# session that runs this function; 11 prints both and the check file the
# largest. 11 runs the arms one after the other, as both side by side would
# need too much memory on 5,000 draws (the review of 8 December).
#
# Importance sampling (decisions 27.5.1 (b); functions/importance_sampling.R).
# The pilot (importance = TRUE; Max, 2026-12-08, decisions 29) takes the fits
# on the plain draws, and repeats on each set of draws what the final run
# would do once: it builds the proposals at the maximum on the plain draws of
# that set, and estimates the fit with importance sampling on the same draws
# from there. Set 0 is the estimation's draws, from the reported maximum: the
# estimate the final run would report. Set r is replicate r of the plain
# draws (replicates.rds, which must be of the fits on the drive), from that
# replicate's maximum. So each set repeats the whole procedure, the plain
# maximum it starts from included, and the spread over the sets compares with
# the spread over the plain estimates on the same draws. A set whose plain
# maximum did not converge has no start, and its maximum is missing. It writes
# replicates_importance.rds, beside the replicates of the plain draws, which it
# leaves as they are.
#
# The final run with importance sampling (final_importance; Max, 2026-12-08,
# decisions 28.3.1 (b), 28.3.2 (b) and 29.6 (a) (ii)): its fits carry
# proposals, and each of its N_REPLICATES (8) replicates repeats on its draws
# the whole procedure of 06, as the pilot's sets do: (1) each fit's maximum on
# the plain draws of the set, as many per expert as the run's plain maxima
# (N_DRAWS_PLAIN), from the fit's maximum on the run's plain draws
# (models/<arm>/plain/, where 06 keeps it); (2) the proposals at that maximum
# of the fit whose proposals the reported fit carries (the fits without year x
# demand take those of the same model with it, 29.6 (b) (iii)), with the
# mirror decided by that fit's jackknife standard errors on the plain draws,
# as 06 decides it; (3) the fit with importance sampling on the set's draws,
# as many per expert as the reported fits (N_DRAWS_FINAL), from its plain
# maximum or, where higher, from the maximum of the fit it nests, as
# refine_draws() starts it. Both sets of draws of a replicate take its shift;
# where the plain maxima take fewer draws, their points are not the first of
# those of importance sampling, as each expert's draws follow the last
# expert's in the sequence. What differs from 06: the plain maximum
# of a set starts from the run's plain maximum, as the replicates on the plain
# draws do, where 06 starts it from mlogit's maximum on 1,000 draws or the
# nested fit's (a start that changes the time, not where BFGS ends, unless the
# likelihood has two maxima); BFGS takes the coordinates of the Hessian at
# the reported maximum, which changes only its steps; BFGS runs through
# maximum_without_expert() (replicate_maximum()), with at most 500 iterations a
# run and a relative tolerance of 1e-14, where refine_draws() in 06 takes 200
# and 1e-12, both from where they stopped at most twice more and both judged
# converged at the same scaled gradient of 1e-6, so that a converged maximum
# is the same maximum either way; and where the maximum of the fit it nests did
# not converge in a replicate, the replicate starts the fit from its plain
# maximum alone, where 06 stops (a maximum that did not converge counts
# against the verdict anyway; r-reviewer, 2026-12-08, the rule of 29.7).
# Replicate 0 is the reported fit. Beside the verdict, not part of it
# (28.3.2 (b)): one more
# maximum of Model 2 in arm fw on the run's own draws, started SECOND_START_SE
# jackknife standard errors from the reported estimate along the element of L
# that few experts carry (THIN_CHECK), towards 0, which shows whether it
# returns to the reported maximum.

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
# The second start of the final run (Max, 2026-12-08, decisions 28.3.2 (b)):
# how many jackknife standard errors from the reported estimate, towards 0,
# along the element of L of THIN_CHECK. That it goes towards 0 is Claude's
# reading, open (decisions 33).
SECOND_START_SE <- 2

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
#' @param final_importance TRUE: the check of the final run with importance
#'                     sampling, whose fits carry proposals (above)
#' @param shifts       NULL: n_replicates rows of random shifts from
#'                     REPLICATE_SEED; or a matrix, replicates x primes, the
#'                     columns named by prime, whose rows are the replicates (a
#'                     test passes shifts of 0, which give the estimation's
#'                     draws: R_paper/tests/test_final_check.R); not for the
#'                     pilot, which takes those of the replicates on the plain
#'                     draws
#' @param force        TRUE: compute even if the fits have not changed
#' @return list, saved as MODELS_DIR/<arm>/replicates.rds (the pilot:
#'   replicates_importance.rds): arm, fits, fingerprints (each fit's
#'   results$fingerprint), n_draws, n_replicates, seed, shifts (replicates x
#'   primes; the pilot: sets 0 to n_replicates, set 0 without a shift), thetas
#'   (by fit: the reported maximum in row 1, then each replicate's; the pilot:
#'   each set's maximum, set 0 in row 1), starts (by fit, the reported
#'   maximum), maxima (one row per fit x replicate: converged, restarts,
#'   iterations, scaled_gradient, log_likelihood_start, log_likelihood,
#'   start_from, minutes, error; the pilot: per set, 0 to n_replicates),
#'   measures (one row per measure x replicate, 0 the reported maximum; the
#'   pilot: 0 set 0's maximum), measures_start (the pilot: the measures at the
#'   reported maximum), effective (one row per fit x replicate: the experts'
#'   effective number of draws at that maximum, their median and 10th
#'   percentile, and how many experts rest on fewer than 100 and 500;
#'   replicate -1 at the reported maximum on the estimation's draws),
#'   importance (TRUE for the pilot), final_importance (TRUE for the final run
#'   with importance sampling), proposals (the pilot and the final run, by fit
#'   and set: where they were built (built_at, the final run), the last
#'   diagonal element of L at the start in standard errors, whether it took
#'   the mirror, how many experts' modes have a gradient above
#'   IMPORTANCE_MODE_TOLERANCE, and the median of the experts' Newton steps),
#'   plain_maxima (the final run: per fit and replicate, its maximum on the
#'   plain draws, as maxima), plain_fingerprints (the final run: each fit's on
#'   the plain draws), second_start (the final run, arm THIN_CHECK$arm: the
#'   maximum of the second start, NULL elsewhere), plain_fingerprint (the
#'   pilot: the fingerprint of the replicates on the plain draws it started
#'   from), pilot_version (the pilot: PILOT_VERSION), peak_gb_main (the most
#'   memory R used in this session, in GB), peak_gb_sessions (the same in each
#'   replicate's session), fingerprint, code_state, date, minutes
replicate_draws <- function(arm_name, n_replicates = N_REPLICATES,
                            n_workers = N_WORKERS, importance = FALSE,
                            final_importance = IMPORTANCE_FINAL, shifts = NULL,
                            force = FALSE) {
  start_time <- Sys.time()
  if (importance && final_importance) {
    stop("The pilot runs on the fits on the plain draws, not in the final run with ",
         "importance sampling")
  }
  if (importance && !is.null(shifts)) {
    stop("The pilot takes the shifts of the replicates on the plain draws")
  }
  if (!is.null(shifts)) {
    n_replicates <- nrow(shifts)
  }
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
  # The final run with importance sampling repeats 06 on each set, so it needs
  # each fit on the plain draws that 06 started from (models/<arm>/plain/), its
  # results and its jackknife, whose standard errors decide the mirror of the
  # proposals built at it; and, for the second start in arm THIN_CHECK$arm,
  # the jackknife of the reported Model 2. A fit on the plain draws whose
  # proposals no fit carries may have no jackknife there (06 computes it only
  # for the fits whose proposals it builds), and step 2 asks only for those it
  # needs. The fingerprint covers all of them.
  # The plain maxima of each set take as many draws per expert as the fits on
  # the plain draws, which may be fewer than the fits with importance sampling
  # (decisions 32.4): they only place the draws.
  plain_dir <- file.path(est_dir, START_FITS_FOLDER)
  results_plain <- list()
  plain_jackknives <- list()
  plain_fingerprints <- c()
  n_draws_plain <- NA_integer_
  second_jackknife <- NULL
  if (final_importance) {
    for (fit_name in fits) {
      plain_results_file <- file.path(plain_dir, fit_name, "results.rds")
      if (!file.exists(plain_results_file)) {
        stop("Arm ", arm_name, ": no fit ", fit_name, " on the plain draws (",
             plain_results_file, "), which the final run with importance sampling starts ",
             "from: run 06_estimate_models.R ", arm_name, " with EES_IMPORTANCE first")
      }
      results_plain[[fit_name]] <- readRDS(plain_results_file)
      plain_fingerprints[fit_name] <- results_plain[[fit_name]]$fingerprint
      plain_jackknife_file <- file.path(plain_dir, fit_name, "jackknife.rds")
      if (file.exists(plain_jackknife_file)) {
        plain_jackknives[[fit_name]] <- readRDS(plain_jackknife_file)
      }
    }
    plain_draws_by_fit <- c()
    for (fit_name in fits) {
      plain_draws_by_fit[fit_name] <- results_plain[[fit_name]]$fit$n_draws_per_expert
    }
    n_draws_plain <- unique(unname(plain_draws_by_fit))
    if (length(n_draws_plain) != 1) {
      stop("Arm ", arm_name, ": the fits on the plain draws in ", plain_dir, " differ in their ",
           "draws per expert")
    }
    if (arm_name == THIN_CHECK$arm) {
      second_file <- file.path(est_dir, THIN_CHECK$fit, "jackknife.rds")
      if (!file.exists(second_file)) {
        stop("Arm ", arm_name, ": no jackknife of ", THIN_CHECK$fit, " (", second_file,
             "), whose standard error places the second start: run 06 first")
      }
      second_jackknife <- readRDS(second_file)
    }
  }
  # With the rows of the check, the primes and the method, so that a change of
  # any of them computes anew (project profile). The parts of the pilot and of
  # the final run are added only for them, so that the replicates of the fits
  # on the plain draws keep their fingerprint. A fit with importance sampling
  # has results of its own, so their fingerprints change with it.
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
  if (final_importance) {
    plain_vcov_fingerprints <- list()
    for (fit_name in names(plain_jackknives)) {
      plain_vcov_fingerprints[[fit_name]] <- rlang::hash(plain_jackknives[[fit_name]]$vcov)
    }
    fingerprint_parts <- c(fingerprint_parts, list(
      final_importance, plain_fingerprints, plain_vcov_fingerprints, n_draws_plain,
      IMPORTANCE_SHARE_PRIOR, IMPORTANCE_MIRROR_RATIO, IMPORTANCE_MODE_TOLERANCE,
      paste("the final run with importance sampling: per replicate, each fit's maximum",
            "on the plain draws, as many per expert as the fits on the plain draws and",
            "shifted as the draws of importance sampling, from the run's plain maximum;",
            "the proposals at the maximum of the fit the reported fit took them from,",
            "the mirror by its jackknife on the plain draws; the fit with importance",
            "sampling from its plain maximum or the nested fit's, where higher;",
            "replicate 0 the reported"),
      "the experts' effective draws at each maximum, summarised",
      if (is.null(second_jackknife)) NULL else
        list(THIN_CHECK$element, THIN_CHECK$fit, SECOND_START_SE,
             second_jackknife$fingerprint, second_jackknife$maxima_fingerprint,
             "the second start: towards 0 along the element, BFGS with two restarts")
    ))
  }
  # Shifts given by a test, only then, so that the replicates of the shifts
  # from REPLICATE_SEED keep their fingerprint
  if (!is.null(shifts)) {
    fingerprint_parts <- c(fingerprint_parts, list(shifts))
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
  # together (in the final run, the model holds the draws of N_DRAWS_FINAL; with
  # importance sampling, the proposals that move them). Then the draws are let
  # go, as each R session makes the shifted ones. The Hessian at the reported
  # maximum, from post_estimation(), gives the coordinates of BFGS. chol(): the
  # upper triangular R with R'R = H. gc(reset = TRUE): from here, R counts the
  # most memory it uses (step 7). At the reported maximum, the experts'
  # effective number of draws, summarised (simulated_likelihood()): median,
  # 10th percentile, and how many experts rest on fewer than 100 and 500 draws.
  # For the pilot, the jackknife's standard errors of each fit, with which each
  # session decides the mirror of the proposals it builds at its start. For the
  # final run with importance sampling, what each session needs to repeat 06
  # (final): each fit's maximum on the plain draws and the Hessian there, the
  # fit whose proposals it carries and the fit it nests (both as 06 recorded
  # them in the reported fit), and the standard errors that decide the mirror.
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
  final <- NULL
  if (final_importance) {
    final <- list(plain_starts = list(), plain_factors = list(), se_plain = list(),
                  proposals_from = c(), nested = c(), n_draws_plain = n_draws_plain)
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
    # A fit with proposals is checked only by repeating the whole procedure on
    # each set (decisions 29.6 (a) (ii)), and a fit without them only on the
    # plain draws
    if (!importance && final_importance != !is.null(model$importance)) {
      stop("Arm ", arm_name, ", fit ", fit_name, ": ",
           if (final_importance) "the final run with importance sampling has a fit without proposals"
           else paste("the fit carries proposals of importance sampling, which only the check",
                      "of the final run with importance sampling (EES_IMPORTANCE = 1) repeats"))
    }
    if (final_importance) {
      # As 06 recorded them in the fit (refine_draws()): where its proposals
      # were built, the fit it nests, and the fit on the plain draws it started
      # from, which must be the one beside it (models/<arm>/plain/). A field a
      # fit does not hold reads as missing, and stops (project profile).
      source_fit <- model$fit_info$importance$built_at
      nested_fit <- model$fit_info$nested
      plain_coefficients <- model$fit_info$importance$plain_coefficients
      if (is.null(source_fit) || is.null(nested_fit) || is.null(plain_coefficients)) {
        stop("Arm ", arm_name, ", fit ", fit_name, ": the fit does not record where its ",
             "proposals were built, the fit it nests or its start on the plain draws: run ",
             "06_estimate_models.R ", arm_name, " again")
      }
      if (!source_fit %in% fits || !(is.na(nested_fit) || nested_fit %in% fits)) {
        stop("Arm ", arm_name, ", fit ", fit_name, ": its proposals (", source_fit,
             ") or the fit it nests (", nested_fit, ") are not among the fits of the check")
      }
      theta_plain <- results_plain[[fit_name]]$coefficients
      if (!identical(names(plain_coefficients), names(theta_plain)) ||
          max(abs(plain_coefficients - theta_plain)) > 0) {
        stop("Arm ", arm_name, ", fit ", fit_name, ": the fit on the plain draws in ",
             plain_dir, " is not the one the fit with importance sampling started from: ",
             "run 06_estimate_models.R ", arm_name, " again")
      }
      final$proposals_from[fit_name] <- source_fit
      final$nested[fit_name] <- nested_fit
      final$plain_starts[[fit_name]] <- theta_plain
      plain_hessian <- solve(results_plain[[fit_name]]$inverse_hessian[names(theta_plain),
                                                                       names(theta_plain)])
      final$plain_factors[[fit_name]] <- chol((plain_hessian + t(plain_hessian)) / 2)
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
    # The sessions make their own draws and, in the final run, their own
    # proposals, so they get neither the fit's draws nor its proposals
    prepared_fit$Z <- NULL
    prepared_fit$weights <- NULL
    if (final_importance) {
      prepared_fit$importance <- NULL
    }
    prepared[[fit_name]] <- prepared_fit
    starts[[fit_name]] <- theta_hat
    hessian <- solve(results[[fit_name]]$inverse_hessian[names(theta_hat), names(theta_hat)])
    factors[[fit_name]] <- chol((hessian + t(hessian)) / 2)
    rm(model, prepared_fit)
    invisible(gc())
  }
  if (final_importance) {
    # The standard errors that decide the mirror, of each fit whose proposals
    # a fit carries, from its jackknife on the plain draws, which must be of
    # the fit on the plain draws beside it (jackknife_fingerprint())
    for (source_fit in unique(final$proposals_from)) {
      jackknife_plain <- plain_jackknives[[source_fit]]
      if (is.null(jackknife_plain) ||
          !identical(jackknife_plain$fingerprint,
                     jackknife_fingerprint(results_plain[[source_fit]], jackknife_plain$h))) {
        stop("Arm ", arm_name, ": no jackknife of the fit ", source_fit, " on the plain draws ",
             "in ", plain_dir, ", or one of another fit, whose standard errors decide the ",
             "mirror: run 06_estimate_models.R ", arm_name, " again")
      }
      final$se_plain[[source_fit]] <- sqrt(diag(jackknife_plain$vcov))
    }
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
  # 0, the estimation's draws without a shift, in row 1. Shifts given by a
  # test must have a column for each prime.
  if (is.null(shifts)) {
    set.seed(REPLICATE_SEED)
    shifts <- matrix(runif(n_replicates * length(primes)), n_replicates, length(primes),
                     dimnames = list(NULL, primes))
  } else if (!identical(colnames(shifts), as.character(primes))) {
    stop("The shifts given must have one column per prime, named by it: ",
         paste(primes, collapse = ", "))
  }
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
  # (row r + 1 of its thetas), and no start where it did not; the final run
  # starts each set from its own plain maxima, which the sessions find (final)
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
          if (importance) ", with importance sampling (the pilot; set 0 unshifted)"
          else if (final_importance) paste0(" shifted, each repeating the plain maxima (on ",
                                            n_draws_plain, " draws per expert, shifted alike), ",
                                            "the proposals and the maxima with importance ",
                                            "sampling")
          else " shifted",
          ", on ", min(n_workers, n_sets), " R session(s)")
  cluster <- parallel::makeCluster(min(n_workers, n_sets), rscript_args = "--vanilla")
  on.exit(parallel::stopCluster(cluster))
  parallel::clusterCall(cluster, .libPaths, .libPaths())
  parallel::clusterExport(cluster, c("simulated_likelihood", "maximum_without_expert",
                                     "replicate_maximum", "halton_points",
                                     "importance_proposals", "importance_draws",
                                     "IMPORTANCE_SHARE_PRIOR", "IMPORTANCE_MIRROR_RATIO",
                                     "IMPORTANCE_MODE_TOLERANCE"))
  # parLapply(): lapply on the sessions; they get the arguments after the
  # function
  replicate_results <- parallel::parLapply(
    cluster, seq_len(n_sets), replicate_maxima,
    shifts = shifts, primes = primes, n_draws = n_draws, n_experts = n_experts,
    prepared = prepared, starts_by_set = starts_by_set, factors = factors,
    se_by_fit = se_by_fit, final = final
  )

  # 5. The maxima, by fit, and each session's memory ----------------------------
  # Row 1 of a fit's thetas is the reported maximum, row r + 1 replicate r; for
  # the pilot, row s + 1 is set s, set 0 in row 1. So set or replicate r is in
  # row r + 1 either way.
  thetas <- list()
  maxima <- tibble()
  plain_maxima <- tibble()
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
        start_from = maximum$start_from,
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
          built_at = maximum$proposals$built_at,
          last_element = maximum$proposals$last_element,
          last_ratio = maximum$proposals$last_ratio,
          mirror = maximum$proposals$mirror_last,
          modes_off = maximum$proposals$modes_off,
          median_newton_steps = maximum$proposals$median_newton_steps
        ))
      }
      if (final_importance) {
        plain_maximum <- replicate_results[[s]]$plain_maxima[[fit_name]]
        plain_maxima <- bind_rows(plain_maxima, tibble(
          fit = fit_name,
          replicate = set_numbers[s],
          converged = plain_maximum$converged,
          restarts = plain_maximum$restarts,
          iterations = plain_maximum$iterations,
          scaled_gradient = plain_maximum$scaled_gradient,
          log_likelihood_start = plain_maximum$log_likelihood_start,
          log_likelihood = plain_maximum$log_likelihood,
          minutes = plain_maximum$minutes,
          error = plain_maximum$error
        ))
      }
    }
    thetas[[fit_name]] <- theta_rows
  }
  peak_gb_sessions <- c()
  for (s in seq_len(n_sets)) {
    peak_gb_sessions[s] <- replicate_results[[s]]$peak_gb
  }
  below_start <- bind_rows(maxima, plain_maxima) %>%
    filter(converged, log_likelihood < log_likelihood_start - 1e-8)
  if (nrow(below_start) > 0) {
    stop("Arm ", arm_name, ": a replicate's maximum lies below its start: ",
         paste(below_start$fit, "replicate", below_start$replicate, collapse = ", "))
  }
  parallel::stopCluster(cluster)
  on.exit()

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
  # and 0 is set 0's maximum with importance sampling. Sigma does not depend on
  # the sign of a column of L, so a maximum whose last diagonal element of L
  # has the other sign gives the same measures.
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

  # 7. The second start, in the final run (decisions 28.3.2 (b)) -----------------
  # Model 2 of arm THIN_CHECK$arm on the run's own draws, with its proposals,
  # started SECOND_START_SE jackknife standard errors (those of the tables,
  # with the true maxima) from the reported estimate along the element of L
  # that few experts carry, towards 0, the other coefficients at the reported
  # estimate; then BFGS as for the replicates. Whether it returns: the gap of
  # its log-likelihood and of every coefficient from the reported maximum, in
  # jackknife standard errors, the last diagonal element of L by its absolute
  # value, as the likelihood does not identify its sign (rule of 29.7). Here,
  # after the replicates, in this session; an error is saved, not raised, as
  # the line is no part of the verdict.
  second_start <- NULL
  if (final_importance && arm_name == THIN_CHECK$arm) {
    second_time <- Sys.time()
    second_start <- tryCatch({
      model <- readRDS(file.path(est_dir, THIN_CHECK$fit, "model.rds"))
      prepared_second <- prepare_likelihood(model)
      rm(model)
      theta_hat <- starts[[THIN_CHECK$fit]]
      se_second <- second_jackknife$se$se_jackknife[match(names(theta_hat),
                                                          second_jackknife$se$parameter)]
      names(se_second) <- names(theta_hat)
      element <- THIN_CHECK$element
      if (!element %in% names(theta_hat) || anyNA(se_second)) {
        stop("the fit ", THIN_CHECK$fit, " has not the element ", element, ", or its ",
             "jackknife not every coefficient")
      }
      # sign(): -1, 0 or 1; towards 0, and past it where the element lies
      # closer to 0 than the distance (at 0 exactly, upwards)
      direction <- -sign(theta_hat[[element]])
      if (direction == 0) {
        direction <- 1
      }
      theta_start <- theta_hat
      theta_start[[element]] <- theta_hat[[element]] + direction * SECOND_START_SE * se_second[[element]]
      maximum <- replicate_maximum(theta_start, prepared_second, factors[[THIN_CHECK$fit]])
      last_element <- prepared_second$cholesky_names[
        prepared_second$cholesky_i == prepared_second$K_r &
          prepared_second$cholesky_j == prepared_second$K_r]
      gap <- abs(maximum$theta - theta_hat) / se_second
      if (length(last_element) == 1) {
        gap[[last_element]] <- abs(abs(maximum$theta[[last_element]]) -
                                     abs(theta_hat[[last_element]])) / se_second[[last_element]]
      }
      rm(prepared_second)
      invisible(gc())
      list(element = element, estimate = theta_hat[[element]], se = se_second[[element]],
           start_value = theta_start[[element]], maximum_value = maximum$theta[[element]],
           converged = maximum$converged, restarts = maximum$restarts,
           iterations = maximum$iterations, scaled_gradient = maximum$scaled_gradient,
           log_likelihood_reported = results[[THIN_CHECK$fit]]$fit$log_likelihood,
           log_likelihood_start = maximum$log_likelihood_start,
           log_likelihood = maximum$log_likelihood,
           largest_gap = max(gap), largest_gap_coefficient = names(gap)[which.max(gap)],
           minutes = as.numeric(difftime(Sys.time(), second_time, units = "mins")),
           error = NA_character_)
    }, error = function(e) {
      list(element = THIN_CHECK$element, converged = FALSE,
           minutes = as.numeric(difftime(Sys.time(), second_time, units = "mins")),
           error = conditionMessage(e))
    })
    message("Arm ", arm_name, ": the second start of ", THIN_CHECK$fit, " ",
            if (is.na(second_start$error)) {
              paste0("ended ", round(second_start$log_likelihood -
                                       second_start$log_likelihood_reported, 4),
                     " from the reported log-likelihood, the largest gap of a coefficient ",
                     round(second_start$largest_gap, 3), " jackknife standard errors")
            } else {
              paste0("stopped with an error: ", second_start$error)
            })
  }

  # 8. Saved --------------------------------------------------------------------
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
    final_importance = final_importance, proposals = proposals,
    plain_maxima = if (final_importance) plain_maxima else NULL,
    plain_fingerprints = if (final_importance) plain_fingerprints else NULL,
    n_draws_plain = if (final_importance) n_draws_plain else NULL,
    second_start = second_start,
    plain_fingerprint = plain$fingerprint,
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

#' The maximum of a likelihood from a start: BFGS in the coordinates of a
#' Hessian's Cholesky factor (maximum_without_expert() with no expert left
#' out), again from where it stopped at most twice, as in refine_draws(); and
#' at the end the log-likelihood and the experts' effective draws, summarised.
#' For replicate_maxima() on the R sessions and for the second start.
#'
#' @param theta          the start, named as coef(model)
#' @param prepared       prepare_likelihood() of the model, with its draws
#' @param factor         the upper triangular R with R'R = H
#' @param max_iterations the iterations of one run of BFGS
#' @return list: theta, converged, restarts, iterations, scaled_gradient,
#'   log_likelihood_start, log_likelihood, effective (median, p10, below_100,
#'   below_500)
replicate_maximum <- function(theta, prepared, factor, max_iterations = 500) {
  log_likelihood_start <- simulated_likelihood(theta, prepared,
                                               want_scores = FALSE)$log_likelihood
  iterations <- 0
  for (attempt in 1:3) {
    maximum <- maximum_without_expert(integer(0), theta, prepared, factor, max_iterations)
    theta <- maximum$theta
    iterations <- iterations + maximum$iterations
    if (maximum$converged) {
      break
    }
  }
  at_maximum <- simulated_likelihood(theta, prepared, want_scores = FALSE)
  draws_each <- at_maximum$effective_draws
  list(theta = theta, converged = maximum$converged, restarts = attempt - 1,
       iterations = iterations, scaled_gradient = maximum$scaled_gradient,
       log_likelihood_start = log_likelihood_start,
       log_likelihood = at_maximum$log_likelihood,
       effective = c(median = median(draws_each),
                     p10 = unname(quantile(draws_each, 0.1)),
                     below_100 = sum(draws_each < 100),
                     below_500 = sum(draws_each < 500)))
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
#' @param prepared  by fit, in the order of REPLICATE_FITS: prepare_likelihood()
#'                  without its draws (Z) and weights; in the final run with
#'                  importance sampling, without its proposals too
#' @param starts_by_set by replicate, by fit: where the maximum starts (the
#'                  reported maximum; for the pilot, the plain draws' maximum
#'                  of that set), NULL for no start; not read in the final run
#' @param factors   by fit: the Cholesky factor of the Hessian at the reported
#'                  maximum
#' @param se_by_fit NULL; for the pilot, by fit, the jackknife's standard
#'                  errors: each fit's proposals are built at its start, with
#'                  the mirror decided by them (importance_proposals())
#' @param final     NULL; for the final run with importance sampling, a list:
#'                  plain_starts and plain_factors (by fit, the maximum on the
#'                  run's plain draws and the Cholesky factor of the Hessian
#'                  there), proposals_from and nested (named by fit: where the
#'                  reported fit's proposals were built, and the fit it nests,
#'                  NA for none), se_plain (by fit whose proposals a fit
#'                  carries: its jackknife's standard errors on the plain
#'                  draws), n_draws_plain (the draws per expert of the plain
#'                  maxima, at most n_draws)
#' @param max_iterations the iterations of one run of BFGS (a test sets 1, to
#'                  make it start again)
#' @return list(maxima, plain_maxima, peak_gb): maxima by fit, list(theta,
#'   converged, restarts, iterations, scaled_gradient, log_likelihood_start,
#'   log_likelihood, effective (the experts' effective draws at the maximum:
#'   median, p10, below_100, below_500), proposals (the pilot and the final
#'   run: built_at, last_element, last_ratio, mirror_last, modes_off (the
#'   experts whose gradient at the mode is above IMPORTANCE_MODE_TOLERANCE),
#'   median_newton_steps), start_from, minutes, error), theta, effective and
#'   proposals NULL and error its message where the maximum had no start or
#'   stopped with an error; plain_maxima (the final run), by fit, the same for
#'   its maximum on the plain draws of the set, NULL otherwise; peak_gb, the
#'   most memory R used in the session, in GB
replicate_maxima <- function(replicate, shifts, primes, n_draws, n_experts,
                             prepared, starts_by_set, factors, se_by_fit = NULL,
                             final = NULL, max_iterations = 500) {
  # gc(reset = TRUE): from here, R counts the most memory it uses (step 4)
  invisible(gc(reset = TRUE))

  # 1. The shifted draws: for each random constant, experts x draws, the draws
  # of one expert consecutive in the sequence, as prepare_likelihood() takes
  # them (mlogit_draws()). halton_points(): the points of a prime's sequence
  # that mlogit:::halton() gives, without its first 100, the same numbers in
  # less memory (functions/simulated_likelihood.R); qnorm(): from uniform to
  # standard normal. One prime at a time. gc() gives the memory back before
  # the maxima start. A function, as the final run with importance sampling
  # makes the draws twice, for the plain maxima and for importance sampling,
  # when they take different numbers of draws (decisions 32.4); both with the
  # shift of this replicate.
  shifted_draws <- function(draws_per_expert) {
    Z <- vector("list", length(primes))
    for (k in seq_along(primes)) {
      u <- halton_points(primes[k], draws_per_expert * n_experts, 100)
      u <- (u + shifts[replicate, as.character(primes[k])]) %% 1
      Z[[k]] <- t(matrix(qnorm(u), nrow = draws_per_expert, ncol = n_experts))
      rm(u)
    }
    invisible(gc())
    Z
  }
  # What a maximum that had no start or stopped with an error returns
  failed <- function(message_text, start_time) {
    list(theta = NULL, converged = FALSE, restarts = NA_integer_,
         iterations = NA_real_, scaled_gradient = NA_real_,
         log_likelihood_start = NA_real_, log_likelihood = NA_real_,
         effective = NULL, proposals = NULL, start_from = NA_character_,
         minutes = as.numeric(difftime(Sys.time(), start_time, units = "mins")),
         error = message_text)
  }

  # 2. The final run with importance sampling: first each fit's maximum on the
  # plain draws of this set, from its maximum on the run's plain draws, as 06
  # finds the plain maxima before the proposals. They take as many draws per
  # expert as the run's plain maxima (final$n_draws_plain), and the likelihood
  # counts its draws from prepared$n_draws. tryCatch(): an error in one fit is
  # returned as its message, and the other fits go on.
  plain_maxima <- NULL
  Z <- NULL
  if (!is.null(final)) {
    Z_plain <- shifted_draws(final$n_draws_plain)
    plain_maxima <- list()
    for (fit_name in names(prepared)) {
      start_time <- Sys.time()
      prepared_fit <- prepared[[fit_name]]
      prepared_fit$Z <- Z_plain
      prepared_fit$n_draws <- final$n_draws_plain
      plain_maxima[[fit_name]] <- tryCatch({
        maximum <- replicate_maximum(final$plain_starts[[fit_name]], prepared_fit,
                                     final$plain_factors[[fit_name]], max_iterations)
        c(maximum, list(proposals = NULL, start_from = "the maximum on the run's plain draws",
                        minutes = as.numeric(difftime(Sys.time(), start_time, units = "mins")),
                        error = NA_character_))
      }, error = function(e) failed(conditionMessage(e), start_time))
      rm(prepared_fit)
    }
    if (final$n_draws_plain == n_draws) {
      Z <- Z_plain
    }
    rm(Z_plain)
    invisible(gc())
  }
  # The draws of the maxima of step 3, as many per expert as the fits'. In the
  # final run, where every fit carries proposals, they are made when a fit
  # needs them moved (step 3)
  if (is.null(Z) && is.null(final)) {
    Z <- shifted_draws(n_draws)
  }

  # 3. Each fit's maximum on them, from its start. For the pilot, the fit's
  # proposals are built at its start first. In the final run, the proposals
  # are built at the plain maximum of this set of the fit whose proposals the
  # reported fit carries, once for each such fit, and the fit starts from its
  # plain maximum of this set or, where higher on its likelihood, from the
  # maximum of the fit it nests, the added coefficients at 0 (as
  # refine_draws() starts it); where both carry the same proposals, that start
  # must give the nested fit's log-likelihood. A fit with proposals takes the
  # draws moved to them, with their weights (importance_draws()), as
  # prepare_likelihood() moves the estimation's; the moved draws are kept for
  # the next fit with the same proposals. In the final run the plain draws are
  # let go once moved and made again for the next proposals, the same numbers:
  # kept beside the moved ones, they took about 0.9 GB more per R session in
  # arm fw on 12,000 draws, and making them takes about 17 seconds there
  # (scaled from the synthetic data, R_paper/tests/measure_final_memory.R, and
  # a timing on the size of the real arm, not kept). tryCatch(): an error in
  # one fit, or a missing start, is returned as its message, and the other
  # fits go on.
  maxima <- list()
  proposals_of <- list()
  moved <- NULL
  moved_for <- NA_character_
  for (fit_name in names(prepared)) {
    start_time <- Sys.time()
    prepared_fit <- prepared[[fit_name]]
    maxima[[fit_name]] <- tryCatch({
      start_from <- "the reported maximum"
      proposals_key <- fit_name
      if (is.null(final)) {
        theta <- starts_by_set[[replicate]][[fit_name]]
        if (is.null(theta)) {
          stop("no start: the maximum on the plain draws of this set did not converge")
        }
        if (!is.null(se_by_fit)) {
          prepared_fit$importance <- importance_proposals(theta, prepared_fit,
                                                          se = se_by_fit[[fit_name]])
          prepared_fit$importance$built_at <- fit_name
          start_from <- "the set's start (the pilot)"
        }
      } else {
        source_fit <- final$proposals_from[[fit_name]]
        for (needed in unique(c(fit_name, source_fit))) {
          if (!isTRUE(plain_maxima[[needed]]$converged)) {
            stop("no start: the maximum of ", needed, " on the plain draws of this set did ",
                 "not converge")
          }
        }
        if (is.null(proposals_of[[source_fit]])) {
          proposals_of[[source_fit]] <- importance_proposals(plain_maxima[[source_fit]]$theta,
                                                             prepared[[source_fit]],
                                                             se = final$se_plain[[source_fit]])
          proposals_of[[source_fit]]$built_at <- source_fit
        }
        prepared_fit$importance <- proposals_of[[source_fit]]
        proposals_key <- source_fit
        theta <- plain_maxima[[fit_name]]$theta
        start_from <- "its maximum on the plain draws of the set"
      }
      proposal_summary <- NULL
      if (is.null(Z) && !identical(moved_for, proposals_key)) {
        Z <- shifted_draws(n_draws)
      }
      if (is.null(prepared_fit$importance)) {
        prepared_fit$Z <- Z
      } else {
        proposal_summary <- list(
          built_at = prepared_fit$importance$built_at,
          last_element = prepared_fit$importance$last_element,
          last_ratio = prepared_fit$importance$last_ratio,
          mirror_last = prepared_fit$importance$mirror_last,
          modes_off = sum(prepared_fit$importance$gradient_at_mode >
                            IMPORTANCE_MODE_TOLERANCE),
          median_newton_steps = median(prepared_fit$importance$newton_steps)
        )
        # The pilot builds new proposals for every fit, so it never takes the
        # moved draws of the fit before
        if (!is.null(final) && identical(moved_for, proposals_key)) {
          prepared_fit$Z <- moved$Z
          prepared_fit$weights <- moved$weights
        } else {
          moved <- NULL
          invisible(gc())
          moved <- importance_draws(Z, prepared_fit$importance)
          moved_for <- if (is.null(final)) NA_character_ else proposals_key
          if (!is.null(final)) {
            Z <- NULL
            invisible(gc())
          }
          prepared_fit$Z <- moved$Z
          prepared_fit$weights <- moved$weights
        }
      }
      if (!is.null(final) && !is.na(final$nested[[fit_name]])) {
        nested_name <- final$nested[[fit_name]]
        nested_maximum <- maxima[[nested_name]]
        if (isTRUE(nested_maximum$converged)) {
          not_in_fit <- setdiff(names(nested_maximum$theta), names(theta))
          if (length(not_in_fit) > 0) {
            stop(fit_name, " does not nest ", nested_name, ", which also has: ",
                 paste(not_in_fit, collapse = ", "))
          }
          theta_nested <- setNames(numeric(length(theta)), names(theta))
          theta_nested[names(nested_maximum$theta)] <- nested_maximum$theta
          log_likelihood_nested <- simulated_likelihood(theta_nested, prepared_fit,
                                                        want_scores = FALSE)$log_likelihood
          if (identical(final$proposals_from[[nested_name]], proposals_key) &&
              abs(log_likelihood_nested - nested_maximum$log_likelihood) > 1e-6) {
            stop("at the maximum of ", nested_name, ", whose proposals it shares, the ",
                 "log-likelihood differs from that of ", nested_name)
          }
          log_likelihood_plain <- simulated_likelihood(theta, prepared_fit,
                                                       want_scores = FALSE)$log_likelihood
          if (log_likelihood_nested > log_likelihood_plain) {
            theta <- theta_nested
            start_from <- paste0("the maximum of ", nested_name, " on the set")
          }
        }
      }
      maximum <- replicate_maximum(theta, prepared_fit, factors[[fit_name]], max_iterations)
      c(maximum, list(proposals = proposal_summary, start_from = start_from,
                      minutes = as.numeric(difftime(Sys.time(), start_time, units = "mins")),
                      error = NA_character_))
    }, error = function(e) failed(conditionMessage(e), start_time))
    # The draws of this fit are let go before the next fit's; the moved draws
    # stay where the next fit carries the same proposals
    rm(prepared_fit)
    invisible(gc())
  }
  rm(moved)

  # 4. The most memory R used in this session, in GB: gc()'s sixth column, the
  # most used since the reset, in MB, summed over Ncells and Vcells
  list(maxima = maxima, plain_maxima = plain_maxima, peak_gb = sum(gc()[, 6]) / 1024)
}
