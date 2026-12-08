################################################################################
# refine_draws.R — the maximum of a fit's simulated likelihood on more draws
#                  than mlogit can hold in memory, found from mlogit's maximum
# Inputs : a fitted model (fit_mixed_logit()) and its results
#          (post_estimation()), and the fit it nests, already on the new draws
# Outputs: <est_dir>/<name>/model.rds, the model at its maximum on the new
#          draws. It contains the data, so it stays on the secure drive.
# Checks : the start gives the log-likelihood of the fit it nests on the same
#          draws; the maximum lies at least as high as both starts; the scaled
#          gradient is below 1e-6 (R_paper/tests/test_refine_draws.R compares
#          the maximum with mlogit's on the same draws)
################################################################################
# Why (Max, 2026-12-07, decisions of 3 December, 26 and 26.5 (a)): the final run
# estimates every fit on 5,000 Halton draws per expert instead of 1,000. mlogit
# holds every draw of every decision in memory at once, about 21 GB in arm fw at
# 5,000 draws (scaled from a scratch measurement on the synthetic data, not
# kept; decisions 26.5), more than the computer has free. So mlogit finds the maximum on
# N_DRAWS_MODEL draws, as in the drafts, and this function moves it to the
# maximum on N_DRAWS_FINAL draws with simulated_likelihood(), which adds up the
# draws in chunks of 500. It is mlogit's likelihood: the same formula, data
# and Halton draws, as mlogit:::make.random.nb() makes them for R =
# N_DRAWS_FINAL (prepare_likelihood()). So the result is the maximum that mlogit
# would find on those draws, up to the tolerance.
#
# How: BFGS (optim()) in coordinates z with theta = start + R^{-1} z, R the
# Cholesky factor of the Hessian at mlogit's maximum (from post_estimation(), on
# mlogit's draws), as maximum_without_expert() does for the jackknife's checks.
# The likelihood is nearly round in z, so BFGS, which starts from the identity,
# takes a Newton step first and then needs few steps. Converged if the scaled
# gradient g' H^{-1} g is below 1e-6 at the end, mlogit's own criterion. BFGS
# stops where a step gains less than 1e-12 of the log-likelihood in relative
# terms; if the scaled gradient is still above 1e-6 there, it starts again from
# where it stopped, at most twice, as fit_mixed_logit() does with mlogit.
#
# Two starts: mlogit's maximum on its own draws, and, where the fit nests
# another (start_from of 06), that fit's maximum on the new draws with the
# added coefficients at 0. BFGS starts from the one with the higher
# log-likelihood on the new draws, so that a fit cannot end below the fit it
# nests, which the test of the term for a house built in 2000 at 70 kWh needs
# (as fit_mixed_logit() ensures on mlogit's draws).
#
# With importance sampling (proposals; the final run with importance sampling,
# Max, 2026-12-08, decisions 29.6 and 31): the same steps take the fit at its
# maximum on the plain draws in place of mlogit's fit, and the model on the
# new draws carries the proposals (model$importance), so that
# prepare_likelihood() moves each expert's draws to the expert's proposal and
# weights them (functions/importance_sampling.R). The proposals enter the
# fingerprint. The nested fit's maximum must give its own log-likelihood only
# where it carries the same proposals, as the fits without year x demand carry
# those of the same model with it (29.6 (b) (iii)): then both likelihoods
# share the draws and weights, and the larger fit cannot end below the smaller.
# A nested fit with proposals of its own is simulated on other draws, so its
# maximum is only tried as a start.

#' The maximum of a fit's simulated likelihood on n_draws Halton draws per
#' expert, from mlogit's maximum on fewer draws. Loads the saved model if
#' nothing changed.
#'
#' The model returned is mlogit's object with the new maximum in place:
#' coefficients, the log-likelihood, the draws of its call (call$R, which
#' prepare_likelihood() reads, so every later step takes the new draws), the
#' status of the estimation (est.stat: code 1, the iterations of BFGS) and
#' fit_info. mlogit's values at its own maximum that no longer hold are removed
#' (gradient, hessian, value, fitted.values, probabilities, linpred, indpar,
#' residuals, omega), and the means and standard deviations of rpar are set to
#' NA, as only its names are read (prepare_likelihood()). So summary() and
#' vcov() of mlogit do not work on it: the standard errors are those of
#' post_estimation().
#'
#' @param model    the fitted model on N_DRAWS_MODEL draws (fit_mixed_logit());
#'                 with proposals, the fit at its maximum on the plain n_draws
#'                 (this function's result without proposals)
#' @param results  its results (post_estimation()), for the Hessian
#' @param est_dir  the folder of the fits on the new draws
#' @param n_draws  Halton draws per expert (N_DRAWS_FINAL)
#' @param nested   NULL, or the fit this one nests, already on the new draws
#'                 (this function's result for it)
#' @param proposals NULL: the plain draws; importance_proposals(): the draws
#'                 moved to them and weighted (importance sampling)
#' @param max_iterations the iterations of one run of BFGS (a test sets few, to
#'                 make it start again)
#' @param force    TRUE: compute even if nothing changed
#' @return the model at its maximum on the new draws, with $name and $fit_info
#'   (fit_info$nested: the name of the fit it nests, NA for none;
#'   fit_info$refined: the draws, log-likelihood and minutes of mlogit's fit,
#'   with proposals those of the fit on the plain draws it started from, the
#'   start, the iterations and restarts of BFGS, the scaled gradient and the
#'   gain of the log-likelihood over the start; with proposals also
#'   fit_info$importance: where the proposals were built, the coefficients of
#'   the fit on the plain draws it started from, the mirror, the experts whose
#'   modes were not found well, and the experts' effective draws at the
#'   maximum, summarised) and, with proposals, $importance
refine_draws <- function(model, results, est_dir, n_draws, nested = NULL,
                         proposals = NULL, max_iterations = 200, force = FALSE) {
  name <- model$name
  model_dir <- file.path(est_dir, name)
  dir.create(model_dir, recursive = TRUE, showWarnings = FALSE)
  model_file <- file.path(model_dir, "model.rds")

  # 1. Nothing changed? -------------------------------------------------------
  # The fingerprint of mlogit's fit covers its data, formula, draws and start;
  # with its estimates, the new draws, the nested fit's maximum and the method
  nested_coefficients <- NULL
  if (!is.null(nested)) {
    nested_coefficients <- coef(nested)
  }
  # The proposals and how they enter only with importance sampling, so that the
  # fits on the plain draws keep their fingerprints and load
  fingerprint_parts <- list(
    model$fit_info$fingerprint, coef(model), n_draws, nested_coefficients,
    "BFGS in the coordinates of the Hessian, reltol 1e-12, scaled gradient 1e-6"
  )
  if (!is.null(proposals)) {
    fingerprint_parts <- c(fingerprint_parts, list(
      proposals,
      paste("importance sampling: the draws moved to the proposals and weighted; the",
            "nested fit's maximum checked only where it carries the same proposals")
    ))
  }
  fingerprint <- rlang::hash(fingerprint_parts)
  with_what <- ""
  if (!is.null(proposals)) {
    with_what <- " with importance sampling"
  }
  if (!force && file.exists(model_file)) {
    saved_model <- readRDS(model_file)
    if (identical(saved_model$fit_info$fingerprint, fingerprint)) {
      message("Model ", name, ": nothing changed, the maximum on ", n_draws,
              " draws", with_what, " loaded from ", model_file)
      return(saved_model)
    }
  }
  message("\n==== Model ", name, ": the maximum on ", n_draws, " draws", with_what, " ====")
  start_time <- Sys.time()

  # 2. The likelihood on the new draws ----------------------------------------
  # prepare_likelihood() reads the draws per expert from the model's call, and
  # the proposals from the model
  refined <- model
  refined$call$R <- n_draws
  refined$importance <- proposals
  prepared <- prepare_likelihood(refined)
  theta_mlogit <- coef(model)

  # 3. The starts ---------------------------------------------------------------
  # mlogit's maximum on its own draws (with proposals, the maximum on the plain
  # draws), and the nested fit's maximum on the new draws with the added
  # coefficients at 0, which there gives the nested fit's log-likelihood (same
  # experts, same draws, and the same proposals if any), or the data or draws
  # differ
  theta_start <- theta_mlogit
  start_from <- paste0("the maximum on ", model$fit_info$n_draws, " draws (mlogit)")
  if (!is.null(proposals)) {
    start_from <- paste0("the maximum on ", model$fit_info$n_draws, " plain draws")
  }
  log_likelihood_start <- simulated_likelihood(theta_start, prepared,
                                               want_scores = FALSE)$log_likelihood
  log_likelihood_mlogit_start <- log_likelihood_start
  if (!is.null(nested)) {
    not_in_model <- setdiff(names(nested_coefficients), names(theta_mlogit))
    if (length(not_in_model) > 0) {
      stop("Model ", name, " does not nest ", nested$name, ", which also has: ",
           paste(not_in_model, collapse = ", "))
    }
    theta_nested <- setNames(numeric(length(theta_mlogit)), names(theta_mlogit))
    theta_nested[names(nested_coefficients)] <- nested_coefficients
    log_likelihood_nested <- simulated_likelihood(theta_nested, prepared,
                                                  want_scores = FALSE)$log_likelihood
    same_draws <- identical(nested$importance, proposals)
    if (same_draws && abs(log_likelihood_nested - as.numeric(logLik(nested))) > 1e-6) {
      stop("Model ", name, ": at the maximum of ", nested$name, " on ", n_draws,
           " draws, its log-likelihood differs from that of ", nested$name,
           " (", round(log_likelihood_nested, 4), " against ",
           round(as.numeric(logLik(nested)), 4), "): other data or draws")
    }
    if (log_likelihood_nested > log_likelihood_start) {
      theta_start <- theta_nested
      start_from <- paste0(nested$name, ", on ", n_draws, " draws")
      log_likelihood_start <- log_likelihood_nested
    }
  }
  message("Log-likelihood on ", n_draws, " draws", with_what, " at ",
          if (is.null(proposals)) "mlogit's maximum: " else "the maximum on the plain draws: ",
          round(log_likelihood_mlogit_start, 3),
          if (!is.null(nested)) paste0(" | at that of ", nested$name, ": ",
                                       round(log_likelihood_nested, 3)) else "",
          " | start: ", start_from)

  # 4. BFGS in the coordinates of the Hessian ---------------------------------
  # chol(): the upper triangular R with R'R = H. backsolve(R, z): R^{-1} z;
  # forwardsolve(t(R), g): R'^{-1} g, the gradient in z. The Hessian is that of
  # mlogit's maximum on its draws (with proposals, of the maximum on the plain
  # draws), inverse_hessian of post_estimation().
  hessian <- solve(results$inverse_hessian[names(theta_start), names(theta_start)])
  hessian <- (hessian + t(hessian)) / 2
  R <- chol(hessian)
  objective <- function(z) {
    theta <- theta_start + backsolve(R, z)
    -simulated_likelihood(theta, prepared, want_scores = FALSE)$log_likelihood
  }
  gradient <- function(z) {
    theta <- theta_start + backsolve(R, z)
    -forwardsolve(t(R), colSums(simulated_likelihood(theta, prepared)$scores))
  }
  z <- rep(0, length(theta_start))
  iterations <- 0
  for (attempt in 1:3) {
    # optim(method = "BFGS"): base R's quasi-Newton minimiser, here of minus the
    # log-likelihood on the new draws. fit$convergence: 0 where it stopped as
    # no step gained more than reltol, 1 where it ran out of iterations.
    fit <- optim(z, objective, gradient, method = "BFGS",
                 control = list(maxit = max_iterations, reltol = 1e-12))
    z <- fit$par
    iterations <- iterations + unname(fit$counts["gradient"])
    scaled_gradient <- sum(gradient(z)^2)
    message("BFGS: code ", fit$convergence, ", ", unname(fit$counts["gradient"]),
            " gradients, log-likelihood ", round(-fit$value, 4),
            ", scaled gradient ", formatC(scaled_gradient, format = "e", digits = 2))
    if (fit$convergence == 0 && scaled_gradient < 1e-6) {
      break
    }
  }
  restarts <- attempt - 1
  if (!(fit$convergence == 0 && scaled_gradient < 1e-6)) {
    stop("Model ", name, ": no maximum on ", n_draws, " draws after ", restarts,
         " restarts (BFGS code ", fit$convergence, ", scaled gradient ",
         formatC(scaled_gradient, format = "e", digits = 2), ")")
  }
  theta_hat <- theta_start + backsolve(R, z)
  log_likelihood <- -fit$value
  if (log_likelihood < log_likelihood_start - 1e-8) {
    stop("Model ", name, ": the maximum on ", n_draws, " draws lies below its start")
  }

  # 5. The model at the new maximum -------------------------------------------
  # coefficients keeps its attributes (which are fixed, which are elements of
  # L); logLik() reads the element "model" of logLik
  refined$coefficients[names(theta_hat)] <- theta_hat
  refined$logLik["model"] <- log_likelihood
  for (field in c("gradient", "hessian", "value", "fitted.values", "probabilities",
                  "linpred", "indpar", "residuals", "omega")) {
    refined[[field]] <- NULL
  }
  for (k in seq_along(refined$rpar)) {
    refined$rpar[[k]]$mean <- NA_real_
    refined$rpar[[k]]$sigma <- NA_real_
  }
  minutes <- as.numeric(difftime(Sys.time(), start_time, units = "mins"))
  refined$est.stat$code <- 1
  refined$est.stat$nb.iter <- iterations
  refined$est.stat$eps <- scaled_gradient
  refined$est.stat$method <- paste0("bfgs (optim), simulated_likelihood() in chunks",
                                    if (is.null(proposals)) "" else ", importance sampling")
  refined$est.stat$elaps.time <- NULL
  refined$fit_info$fingerprint <- fingerprint
  refined$fit_info$start_from <- start_from
  # The fit it nests, whose maximum was tried as a start (NA: none), which the
  # check of the draws of the final run with importance sampling repeats
  # (replicate_draws())
  refined$fit_info$nested <- NA_character_
  if (!is.null(nested)) {
    refined$fit_info$nested <- nested$name
  }
  refined$fit_info$log_likelihood_start <- log_likelihood_start
  refined$fit_info$n_draws <- n_draws
  refined$fit_info$minutes <- round(minutes, 1)
  refined$fit_info$refined <- list(
    n_draws_mlogit = model$fit_info$n_draws,
    log_likelihood_mlogit = as.numeric(logLik(model)),
    log_likelihood_mlogit_on_new_draws = log_likelihood_mlogit_start,
    minutes_mlogit = model$fit_info$minutes,
    iterations = iterations,
    restarts = restarts,
    scaled_gradient = scaled_gradient,
    log_likelihood_gain = log_likelihood - log_likelihood_start
  )
  # With importance sampling: where the proposals were built and how, the
  # coefficients of the fit on the plain draws it started from (which the
  # check of the draws compares with that fit's results), and the experts'
  # effective number of draws at the maximum (simulated_likelihood()),
  # summarised as the check of the draws summarises it (replicate_draws())
  if (!is.null(proposals)) {
    draws_each <- simulated_likelihood(theta_hat, prepared,
                                       want_scores = FALSE)$effective_draws
    refined$fit_info$importance <- list(
      built_at = proposals$built_at,
      plain_coefficients = theta_mlogit,
      last_element = proposals$last_element,
      last_ratio = proposals$last_ratio,
      mirror_last = proposals$mirror_last,
      modes_off = sum(proposals$gradient_at_mode > IMPORTANCE_MODE_TOLERANCE),
      median_newton_steps = median(proposals$newton_steps),
      effective = c(median = median(draws_each), p10 = unname(quantile(draws_each, 0.1)),
                    below_100 = sum(draws_each < 100), below_500 = sum(draws_each < 500))
    )
  }
  if (abs(as.numeric(logLik(refined)) - log_likelihood) > 1e-10 ||
      !identical(names(coef(refined)), names(theta_hat)) ||
      max(abs(coef(refined) - theta_hat)) > 0) {
    stop("Model ", name, ": the new maximum did not reach the model's coef() ",
         "and logLik()")
  }
  saveRDS(refined, model_file)
  message("Model ", name, ": log-likelihood on ", n_draws, " draws", with_what, " ",
          round(log_likelihood, 3), " (", round(log_likelihood - log_likelihood_start, 3),
          " above the start) | ", iterations, " gradients, ", restarts,
          " restarts | minutes ", round(minutes, 1))
  refined
}
