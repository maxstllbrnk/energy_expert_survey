################################################################################
# jackknife.R — the jackknife over experts (CV3) by one Newton step per expert,
#               its check against the maxima without a few experts, the copy of
#               a model's results with the jackknife's variance, the cells
#               behind each coefficient, and the look at the element of L that
#               few experts carry for the check file (section 14c)
# Inputs : a fitted model (model.rds) and its results (post_estimation()); the
#          cells of 06_estimate_models.R (cells.rds)
# Outputs: <est_dir>/<name>/jackknife.rds, aggregates: the jackknife's
#          covariance matrix and its diagnostics, with the steps and with the
#          true maxima in place of the steps where 06 computed them;
#          jackknife_moves.rds, each expert's move, which stays next to
#          model.rds; newton_check.rds and thin_check.rds, aggregates, and
#          newton_check_moves.rds and thin_check_moves.rds, the true moves of
#          the experts they left out, which stay next to model.rds
# Checks : the experts' parts of the Hessian add up to the Hessian of
#          post_estimation(); the likelihood is that of the saved results; the
#          experts found behind a thin coefficient are as many as counted
################################################################################
# Why (project README, "Changes to the protocol", 2026-12-04): the main model has
# about 120 parameters on about 600 experts in arm nofw, and some coefficients
# rest on a few experts. There the cluster-robust sandwich can understate the
# variance, as each expert's score is measured at an estimate that the expert
# helped to fit (MacKinnon, Nielsen and Webb 2023). The jackknife over experts
# (CV3) measures instead how far the estimates move when one expert is left out:
#
#   V_CV3 = (G - 1) / G * sum_g (theta_(g) - theta_hat) (theta_(g) - theta_hat)'
#
# theta_(g), the estimate without expert g, is not estimated again. One Newton
# step from theta_hat on the log-likelihood without g gives it: that
# log-likelihood has the gradient -s_g at theta_hat (s_g, g's score; the full
# gradient is 0 at the maximum) and the negative Hessian H - H_g, so
#
#   theta_(g) - theta_hat = -(H - H_g)^{-1} s_g
#
# H_g, g's part of the negative Hessian H, comes from central differences of
# g's scores, column by column, as post_estimation() computes H from the sum of
# the scores. The parts must add up to the H of post_estimation(), which checks
# that the data, the draws and the step are the same. The draws of the other
# experts stay as they are, so a move is the effect of leaving g out, not of
# other draws. CV3 is centred at theta_hat, as the README's "(CV3)" says; centred
# at the mean of the moves (CV3J) it is a little smaller, and its standard errors
# are kept as a diagnostic. A function of its own, so that post_estimation()
# stays an unchanged copy of December's (decisions of 3 December, 14.3; Claude's
# recommendation, agreed by Max on 2026-12-06).
#
# Where one expert alone fills a cell that a coefficient compares (14.4), the
# estimate without that expert does not exist, which one step cannot show:
# coefficient_cells() names these coefficients, and the scripts 07 to 09 report
# no jackknife standard error for them; the Wald test of their block drops the
# one direction that the cell leaves without an estimate (alone_directions())
# and tests the contrasts across it (14.4 (b) and 14.10, point 1, with the
# independent check of 2026-12-05; Claude's recommendation, agreed by Max on
# 2026-12-06). In the draws of every other quantity they
# are drawn with their one-step variance, which is then no variance in the
# proper sense; that expert's one-step move also enters the jackknife of every
# other coefficient.
#
# Where 06 computes the true maximum without an expert (the checks of the step:
# newton_check() in arm nofw, thin_element_check() in arm fw), that expert's
# exact move replaces the step in the jackknife that 07 to 09 draw from, as an
# exact move is better than its approximation (Max, 2026-12-06, decisions of 3
# December, 17.6 (ii) (b); README, "Changes to the protocol", 2026-12-06):
# jackknife_with_maxima(). jackknife.rds and jackknife_moves.rds keep the
# steps beside it (vcov_steps, se_steps, moves_steps), from which the checks
# choose their experts and start, so that a later run finds the same experts.

# The seed of the Krinsky-Robb draws from the jackknife's variance, set right
# before them (project profile). Every model draws from it, so the draws of two
# models or arms are never paired; the joint draws of 09 have their own.
JACKKNIFE_SEED <- 20261205

#' The fingerprint of the jackknife of a model's results: made from theirs, the
#' step and the method, so that a change of any of them computes it anew, and a
#' script can tell whether a saved jackknife belongs to the results (load_fit())
jackknife_fingerprint <- function(results, h) {
  rlang::hash(list(results$fingerprint, h,
                   paste("CV3, one Newton step, the generalised inverse where",
                         "H - H_g is not positive definite")))
}

#' The fingerprint of the copy of a model's results with the jackknife's
#' variance (jackknife_results()), which 07 to 09 record with their aggregates,
#' so that check_results.R can tell whether they are of the current fits. With
#' the fingerprint of the true maxima that replace steps (jackknife_with_maxima()),
#' so that a change of them computes the effects anew.
copy_fingerprint <- function(results, jackknife) {
  rlang::hash(list(results$fingerprint, jackknife$fingerprint,
                   jackknife$maxima_fingerprint, JACKKNIFE_SEED))
}

#' The jackknife over experts of one fitted model. Loads the saved jackknife if
#' the results have not changed.
#'
#' @param model     the fitted model, from fit_mixed_logit()
#' @param results   its results, from post_estimation()
#' @param h         the step of the central differences, as in post_estimation()
#' @param n_workers R sessions for the parts of the Hessian
#' @param force     TRUE: compute even if the results have not changed
#' @return list (saved as jackknife.rds): name, vcov (V_CV3), vcov_steps (the
#'   same from the steps alone), se (one row per coefficient: parameter,
#'   estimate, se_model, se_sandwich, se_steps, se_jackknife, se_centred,
#'   effective_experts), n_experts, not_positive_definite, hessian_difference,
#'   largest_mean_move, replaced (how many experts' true maxima replace their
#'   steps: 0 here, jackknife_with_maxima()), maxima_fingerprint (NA here), h,
#'   fingerprint (of the steps), date, minutes. A jackknife saved before the
#'   steps were kept beside it (2026-12-06) is computed again; a saved one is
#'   returned as jackknife_with_maxima() left it.
jackknife_experts <- function(model, results, h = 1e-4, n_workers = N_WORKERS,
                              force = FALSE) {
  name <- results$name
  jackknife_file <- file.path(results$folder, "jackknife.rds")
  moves_file <- file.path(results$folder, "jackknife_moves.rds")
  theta_hat <- results$coefficients
  fingerprint <- jackknife_fingerprint(results, h)
  if (!force && file.exists(jackknife_file) && file.exists(moves_file)) {
    saved <- readRDS(jackknife_file)
    saved_moves <- readRDS(moves_file)
    if (identical(saved$fingerprint, fingerprint) &&
        identical(saved_moves$fingerprint, fingerprint) &&
        !is.null(saved$vcov_steps) && !is.null(saved_moves$moves_steps)) {
      message("Model ", name, ": jackknife loaded, nothing changed")
      return(saved)
    }
  }
  start_time <- Sys.time()
  K <- length(theta_hat)

  # 1. The likelihood of the estimation, as post_estimation() evaluates it -----
  prepared <- prepare_likelihood(model)
  at_estimates <- simulated_likelihood(theta_hat, prepared)
  if (abs(at_estimates$log_likelihood - results$fit$log_likelihood) > 1e-6) {
    stop("Model ", name, ": the likelihood differs from that of the saved ",
         "results, so the model and its results do not belong together")
  }
  scores <- at_estimates$scores
  G <- nrow(scores)

  # 2. Each expert's part of the Hessian, one column per coefficient -----------
  # Column k: each expert's scores with coefficient k a step h up and down. The
  # session returns experts x coefficients: row g holds column k of H_g. As in
  # post_estimation(), on n_workers R sessions started with --vanilla, and
  # on.exit() stops them, also after an error.
  message("Model ", name, ": the jackknife, ", 2 * K, " evaluations on ",
          n_workers, " R sessions")
  parts_column <- function(k) {
    # replace(x, k, h): x with its k-th element set to h
    step <- replace(numeric(length(theta_hat)), k, h)
    names(step) <- names(theta_hat)
    up <- simulated_likelihood(theta_hat + step, prepared)$scores
    down <- simulated_likelihood(theta_hat - step, prepared)$scores
    -(up - down) / (2 * h)
  }
  cluster <- parallel::makeCluster(n_workers, rscript_args = "--vanilla")
  on.exit(parallel::stopCluster(cluster))
  parallel::clusterExport(cluster, "simulated_likelihood")
  columns <- parallel::parLapply(cluster, seq_len(K), parts_column)

  # 3. The parts add up to the Hessian of post_estimation() --------------------
  H <- matrix(0, K, K, dimnames = list(names(theta_hat), names(theta_hat)))
  for (k in seq_len(K)) {
    H[, k] <- colSums(columns[[k]])
  }
  H <- (H + t(H)) / 2
  H_saved <- solve(results$inverse_hessian)
  hessian_difference <- max(abs(H - H_saved)) / max(abs(H_saved))
  if (hessian_difference > 1e-6) {
    stop("Model ", name, ": the experts' parts of the Hessian do not add up to ",
         "the Hessian of post_estimation() (relative difference ",
         signif(hessian_difference, 3), "): other data, draws or step")
  }

  # 4. Each expert's move: one Newton step on the likelihood without them ------
  # chol(): the Cholesky factor, which exists only for a positive definite
  # matrix; tryCatch() returns NULL where it fails. Where H - H_g is not positive
  # definite, the likelihood without g curves upward or not at all in some
  # direction at the estimate, and the step is still computed but counted. It
  # is singular where g alone holds a coefficient up (a value of a
  # characteristic that only g has): MASS::ginv(), the generalised inverse,
  # then gives the step with a move of 0 in the direction without an estimate,
  # where solve() would stop (14.4).
  moves <- matrix(NA_real_, G, K, dimnames = list(NULL, names(theta_hat)))
  not_positive_definite <- 0
  H_g <- matrix(0, K, K)
  for (g in seq_len(G)) {
    for (k in seq_len(K)) {
      H_g[, k] <- columns[[k]][g, ]
    }
    without_g <- H - (H_g + t(H_g)) / 2
    cholesky <- tryCatch(chol(without_g), error = function(e) NULL)
    if (is.null(cholesky)) {
      not_positive_definite <- not_positive_definite + 1
      moves[g, ] <- -as.numeric(MASS::ginv(without_g) %*% scores[g, ])
    } else {
      # backsolve(), forwardsolve(): solve with the triangular factor and its
      # transpose, i.e. (H - H_g)^{-1} s_g
      moves[g, ] <- -backsolve(cholesky, forwardsolve(t(cholesky), scores[g, ]))
    }
  }
  rm(columns)

  # 5. The jackknife's covariance matrix and its diagnostics -------------------
  # crossprod(m): t(m) %*% m, the sum over the experts of the outer products
  V <- (G - 1) / G * crossprod(moves)
  dimnames(V) <- list(names(theta_hat), names(theta_hat))
  # colMeans(): the mean of each column; sweep(m, 2, v): m with v subtracted
  # from each row, column by column
  mean_move <- colMeans(moves)
  moves_centred <- sweep(moves, 2, mean_move)
  V_centred <- (G - 1) / G * crossprod(moves_centred)
  se_jackknife <- sqrt(diag(V))
  # How many experts effectively carry each coefficient (review of 3 December,
  # 6.6): the number of experts when all move it alike, toward 1 when a few do
  effective_experts <- colSums(moves^2)^2 / colSums(moves^4)
  se <- tibble(
    parameter = names(theta_hat),
    estimate = unname(theta_hat),
    se_model = sqrt(diag(results$inverse_hessian))[names(theta_hat)],
    se_sandwich = results$coefficient_table$se[match(names(theta_hat),
                                                     results$coefficient_table$parameter)],
    se_steps = unname(se_jackknife),
    se_jackknife = unname(se_jackknife),
    se_centred = sqrt(diag(V_centred)),
    effective_experts = unname(effective_experts)
  )
  minutes <- as.numeric(difftime(Sys.time(), start_time, units = "mins"))
  # No true maximum replaces a step yet: jackknife_with_maxima() does that,
  # after the checks of 06, from moves_steps, and sets maxima_fingerprint,
  # without which load_fit() stops
  maxima_fingerprint <- NA_character_
  jackknife <- list(
    name = name,
    vcov = V,
    vcov_steps = V,
    se = se,
    n_experts = G,
    not_positive_definite = not_positive_definite,
    hessian_difference = hessian_difference,
    # the mean move in units of the jackknife's standard error, the largest
    # over the coefficients: how far CV3 and CV3J can differ
    largest_mean_move = max(abs(mean_move) / se_jackknife),
    replaced = 0,
    maxima_fingerprint = maxima_fingerprint,
    h = h,
    fingerprint = fingerprint,
    date = Sys.Date(),
    minutes = round(minutes, 1)
  )

  # 6. Save. Each expert's move is data of the experts and stays next to
  # model.rds, like the scores; jackknife.rds holds aggregates only.
  saveRDS(list(experts = prepared$experts, moves = moves, moves_steps = moves,
               fingerprint = fingerprint, maxima_fingerprint = maxima_fingerprint),
          moves_file)
  saveRDS(jackknife, jackknife_file)
  message("Model ", name, ": jackknife written (", round(minutes, 1), " minutes; ",
          not_positive_definite, " experts without a positive definite H - H_g)")
  jackknife
}

#' The maximum of the likelihood without one expert, or without several
#' together, the other experts' draws kept: BFGS (optim()) from a start, in
#' coordinates z with theta = start + R^{-1} z, R the Cholesky factor of H, so
#' that the likelihood is nearly round in z and BFGS, which starts from the
#' identity, needs few steps. Converged if the scaled gradient g' H^{-1} g is
#' below 1e-6 at the end. For newton_check() and thin_element_check(), which
#' run it on R sessions side by side, so it calls no function of the project
#' but simulated_likelihood().
#'
#' @param g        the expert's row in the scores of the likelihood; several
#'                 rows: the maximum without all of them
#' @param start    where BFGS starts: the estimate plus the expert's one step
#'                 (several: the sum of their steps)
#' @param prepared prepare_likelihood() of the model
#' @param R        the Cholesky factor of the Hessian of the full likelihood
#' @param max_iterations the iterations of BFGS (a test of the replicates of
#'                 replicate_draws() sets 1, to make it start again)
#' @return list: theta (the maximum), converged, iterations (the evaluations of
#'   the gradient), scaled_gradient, log_likelihood_gain (how much higher the
#'   maximum lies than the start)
maximum_without_expert <- function(g, start, prepared, R, max_iterations = 500) {
  # minus the log-likelihood without g, and its gradient in z
  objective <- function(z) {
    theta <- start + backsolve(R, z)
    value <- simulated_likelihood(theta, prepared, want_scores = FALSE)
    -(value$log_likelihood - sum(value$log_likelihood_expert[g]))
  }
  gradient <- function(z) {
    theta <- start + backsolve(R, z)
    value <- simulated_likelihood(theta, prepared)
    -forwardsolve(t(R), colSums(value$scores) -
                    colSums(value$scores[g, , drop = FALSE]))
  }
  # optim(method = "BFGS"): base R's quasi-Newton minimiser, here of minus the
  # log-likelihood without g
  fit <- optim(rep(0, length(start)), objective, gradient, method = "BFGS",
               control = list(maxit = max_iterations, reltol = 1e-14))
  scaled_gradient <- sum(gradient(fit$par)^2)
  list(theta = start + backsolve(R, fit$par),
       converged = fit$convergence == 0 && scaled_gradient < 1e-6,
       iterations = unname(fit$counts["gradient"]),
       scaled_gradient = scaled_gradient,
       log_likelihood_gain = objective(rep(0, length(start))) - fit$value)
}

#' A maximum with each column of L given the sign of the estimate's column,
#' before its move is taken (Max, 2026-12-08, Q7 (a) of the review of the
#' report; the jackknife's counterpart of the rule of decisions 29.7). Turning
#' the sign of a whole column of L leaves Omega = L L', and so the likelihood,
#' about the same (up to the draws), so a maximum without an expert may land on
#' the mirrored L. Its move would then be about twice the column's estimate,
#' though the tastes have not changed, and would inflate the jackknife's
#' variance of that column's elements. A column is turned where its inner
#' product with the estimate's column is negative, which is where turning
#' brings it nearer. In practice only the last column can turn, the last
#' diagonal element alone, as the other columns lie far from their mirrors.
#'
#' @param theta     named vector: the coefficients of a maximum
#' @param reference named vector: the coefficients it is turned towards (the
#'                  estimate)
#' @param prepared  prepare_likelihood() of the model: which coefficients are
#'                  the elements of L, and in which column
#' @return list: theta (with its columns turned where needed), columns_turned
#'   (how many columns were turned), turned (which: their positions in L, as
#'   prepared$cholesky_j counts them; turning them again gives the maximum)
align_l_columns <- function(theta, reference, prepared) {
  turned <- integer(0)
  for (j in unique(prepared$cholesky_j)) {
    column <- prepared$cholesky_names[prepared$cholesky_j == j]
    if (sum(theta[column] * reference[column]) < 0) {
      theta[column] <- -theta[column]
      turned <- c(turned, j)
    }
  }
  list(theta = theta, columns_turned = length(turned), turned = turned)
}

#' The check of the Newton step (decisions of 3 December, 14.2, and 15.3 (c),
#' agreed by Max on 2026-12-06): the maximum of the likelihood without an
#' expert, the other experts' draws kept, against the one step, for
#'   - every expert in a cell of fewer than MIN_N experts behind a coefficient
#'     (thin_coefficient_experts()), where one step errs most (14.11);
#'   - the experts with the n_largest largest moves, in units of the jackknife
#'     standard errors of the steps;
#'   - n_random experts drawn at random from the others, which show whether
#'     the step errs also outside the thin cells, each with the coefficient of
#'     its largest error.
#' The maxima run side by side on R sessions (maximum_without_expert()), each
#' from the expert's step. Their true moves replace the steps in the jackknife
#' that 07 to 09 draw from, where the maximum converged
#' (jackknife_with_maxima(), which also judges how much the standard errors
#' change, 14.16.2 (c)). Loads the saved check if nothing changed.
#'
#' @param model        the fitted model
#' @param results      its results
#' @param jackknife    jackknife_experts() of the model
#' @param exclude      resp_uid of the experts who alone fill a count behind a
#'                     coefficient (a cell of 06, December's count, the mixers
#'                     of an option), whose maximum without them does not
#'                     exist (14.4)
#' @param thin_experts resp_uid of the experts in the thin cells
#'                     (thin_coefficient_experts())
#' @param n_largest    how many of the experts with the largest moves
#' @param n_random     how many experts drawn at random among the others
#' @param n_workers    R sessions
#' @param force        TRUE: compute even if nothing changed
#' @return list (saved as newton_check.rds): name, checks (one row per expert
#'   checked, without who it is: kind ("thin cell", "largest move" or "drawn
#'   at random"), rank, converged, iterations, scaled_gradient, columns_turned
#'   (how many columns of L of the maximum were turned back to the estimate's
#'   signs, align_l_columns()), largest_difference (the largest gap between the
#'   step and the true move
#'   over the coefficients, in jackknife standard errors of the steps),
#'   largest_parameter (the coefficient of that gap), log_likelihood_gain (how
#'   much higher the maximum lies than the step)), centre_shift (how far the
#'   true maximum lies from the estimate, the largest over the coefficients in
#'   jackknife standard errors), n_experts, moves_file (the file of the true
#'   moves beside model.rds: experts, true_moves, converged, turned (per
#'   expert, the columns of L turned), fingerprint),
#'   fingerprint, jackknife_fingerprint (of the jackknife whose steps it
#'   compares), date, minutes, code_state (record_code_state())
newton_check <- function(model, results, jackknife, exclude = character(0),
                         thin_experts = character(0), n_largest = 3, n_random = 20,
                         n_workers = N_WORKERS, force = FALSE) {
  name <- results$name
  check_file <- file.path(results$folder, "newton_check.rds")
  true_moves_file <- file.path(results$folder, "newton_check_moves.rds")
  start_time <- Sys.time()
  # The last elements name the method and what is saved, so that a change of
  # either computes anew (project profile)
  fingerprint <- rlang::hash(list(jackknife$fingerprint, sort(exclude, method = "radix"),
                                  sort(thin_experts, method = "radix"), n_largest,
                                  n_random,
                                  "BFGS from the step, side by side, moves from the true maximum",
                                  "the experts of the thin cells; the true moves saved",
                                  "the jackknife's fingerprint saved",
                                  "the columns of L of a maximum turned to the estimate's signs"))
  if (!force && file.exists(check_file) && file.exists(true_moves_file)) {
    saved <- readRDS(check_file)
    if (identical(saved$fingerprint, fingerprint) &&
        identical(readRDS(true_moves_file)$fingerprint, fingerprint)) {
      message("Model ", name, ": check of the Newton step loaded, nothing changed")
      return(saved)
    }
  }
  moves_file <- readRDS(file.path(results$folder, "jackknife_moves.rds"))
  if (!identical(moves_file$fingerprint, jackknife$fingerprint)) {
    stop("Model ", name, ": the saved moves are not those of the jackknife")
  }
  moves <- moves_file$moves_steps
  experts <- moves_file$experts
  unknown <- setdiff(thin_experts, experts)
  if (length(unknown) > 0) {
    stop("Model ", name, ": ", length(unknown), " experts of the thin cells are not ",
         "among the experts of the fit")
  }
  theta_hat <- results$coefficients
  se_steps <- jackknife$se$se_steps

  # 1. The experts: those of the thin cells, then the largest moves among the
  # others, in units of the standard errors, then some at random from the rest
  # (the seed right here, project profile). apply(m, 1, max): the largest value
  # of each row. The experts alone in a count cannot be left out.
  candidates <- which(!experts %in% exclude)
  chosen_thin <- candidates[experts[candidates] %in% thin_experts]
  others <- setdiff(candidates, chosen_thin)
  largest_move <- apply(abs(sweep(moves, 2, se_steps, "/")), 1, max)
  by_size <- others[order(largest_move[others], decreasing = TRUE)]
  chosen_largest <- by_size[seq_len(min(n_largest, length(by_size)))]
  others <- setdiff(others, chosen_largest)
  set.seed(JACKKNIFE_SEED)
  chosen_random <- others[sample.int(length(others), min(n_random, length(others)))]
  chosen <- c(chosen_thin, chosen_largest, chosen_random)
  kinds <- c(rep("thin cell", length(chosen_thin)),
             rep("largest move", length(chosen_largest)),
             rep("drawn at random", length(chosen_random)))
  if (length(chosen) == 0) {
    stop("Model ", name, ": no expert to check the step on")
  }

  # 2. The maximum without each of them, side by side --------------------------
  # The estimate is a maximum only up to its gradient: the true maximum lies
  # about centre = H^{-1} g away, g the sum of the scores, and the maxima
  # without an expert lie around it, as the steps do. So a maximum's move is
  # measured from the true maximum, theta_max - theta_hat - centre: at a scaled
  # gradient g' H^{-1} g of 0.1, the validity gate of the tests, centre can
  # reach sqrt(0.1) = 0.32 model-based standard errors (Cauchy-Schwarz). The R
  # sessions start with --vanilla, and on.exit() stops them, also after an
  # error.
  prepared <- prepare_likelihood(model)
  R <- chol(solve(results$inverse_hessian))
  gradient_at_estimate <- colSums(simulated_likelihood(theta_hat, prepared)$scores)
  centre <- as.numeric(results$inverse_hessian %*% gradient_at_estimate)
  starts <- list()
  for (position in seq_along(chosen)) {
    starts[[position]] <- theta_hat + moves[chosen[position], ]
  }
  one_maximum <- function(position) {
    maximum_without_expert(chosen[position], starts[[position]], prepared, R)
  }
  message("Model ", name, ": check of the Newton step, the maxima without ",
          length(chosen_thin), " expert(s) of the thin cells, ", length(chosen_largest),
          " with the largest moves and ", length(chosen_random), " drawn at random, on ",
          min(n_workers, length(chosen)), " R session(s)")
  cluster <- parallel::makeCluster(min(n_workers, length(chosen)),
                                   rscript_args = "--vanilla")
  on.exit(parallel::stopCluster(cluster))
  parallel::clusterExport(cluster, c("simulated_likelihood", "maximum_without_expert"))
  maxima <- parallel::parLapply(cluster, seq_along(chosen), one_maximum)

  # 3. Each expert's true move against the step --------------------------------
  # A maximum on the mirrored L is turned back first (align_l_columns(); Max,
  # 2026-12-08, Q7 (a)), and counted. which.max(): the position of the
  # largest value
  true_moves <- matrix(NA_real_, length(chosen), length(theta_hat),
                       dimnames = list(NULL, names(theta_hat)))
  turned <- list()
  checks <- tibble()
  for (position in seq_along(chosen)) {
    g <- chosen[position]
    maximum <- maxima[[position]]
    aligned <- align_l_columns(maximum$theta, theta_hat, prepared)
    turned[[position]] <- aligned$turned
    true_moves[position, ] <- aligned$theta - theta_hat - centre
    difference <- abs(true_moves[position, ] - moves[g, ]) / se_steps
    checks <- bind_rows(checks, tibble(
      kind = kinds[position],
      rank = position,
      converged = maximum$converged,
      iterations = maximum$iterations,
      scaled_gradient = maximum$scaled_gradient,
      columns_turned = aligned$columns_turned,
      largest_difference = max(difference),
      largest_parameter = names(theta_hat)[which.max(difference)],
      log_likelihood_gain = maximum$log_likelihood_gain
    ))
  }

  # 4. Save. The true moves are data of the experts and stay next to model.rds,
  # like the steps, with the columns of L turned per expert (turning them
  # again gives the maximum); newton_check.rds holds aggregates only.
  saveRDS(list(experts = experts[chosen], true_moves = true_moves,
               converged = checks$converged, turned = turned, fingerprint = fingerprint),
          true_moves_file)
  minutes <- as.numeric(difftime(Sys.time(), start_time, units = "mins"))
  check <- list(
    name = name,
    checks = checks,
    centre_shift = max(abs(centre) / se_steps),
    n_experts = length(experts),
    moves_file = basename(true_moves_file),
    fingerprint = fingerprint,
    # The jackknife whose steps the check compares, so that a reader can tell
    # whether the check belongs to the jackknife it reads (r-reviewer,
    # 2026-12-06)
    jackknife_fingerprint = jackknife$fingerprint,
    date = Sys.Date(),
    minutes = round(minutes, 1),
    # The state of the code that made the check, as a later run loads it
    # (project profile, rules of 4 December 2026; record_code_state() in
    # functions/exhibits.R)
    code_state = record_code_state()
  )
  saveRDS(check, check_file)
  message("Model ", name, ": check of the Newton step, ", nrow(checks), " experts (",
          sum(!checks$converged), " not converged, ", sum(checks$columns_turned > 0),
          " with a column of L turned back); the largest gap between a step ",
          "and its true move: ", round(max(checks$largest_difference), 3),
          " jackknife standard errors (", round(minutes, 1), " minutes)")
  check
}

#' The check of a coefficient that few experts carry (Max, 2026-12-06,
#' decisions of 3 December, 15.7 (b) and 17.6 (i)). The experts whose one-step
#' moves carry the largest shares of the coefficient's jackknife variance, as
#' many as carry `share` of it, at most `max_experts`: for each, the maximum of
#' the likelihood without them (maximum_without_expert(), on R sessions side
#' by side) against the step, for the coefficient and for the variance of the
#' taste for its row's option against the heat pump; one more maximum without
#' all of them together, which shows whether the coefficient rests on them
#' together more than one at a time shows; the jackknife's standard errors of
#' both with the maxima in place of these experts' steps, where the maxima
#' converged, as in jackknife_with_maxima() (every summary "with the maxima"
#' below; an expert's own row shows the true move either way; r-reviewer,
#' 2026-12-07); how many experts
#' effectively carry each; and, among these experts and in the arm, counts of
#' the prices they stated for the fuels of the coefficient's two options and
#' of the expected changes they left blank. Aggregates only: no expert is
#' named and no price is kept. The true moves, one at a time, replace these
#' experts' steps in the jackknife that 07 to 09 draw from, where the maximum
#' converged (jackknife_with_maxima(); 17.6 (ii) (b)); the maximum without all
#' of them is no move of the jackknife and is only reported. Loads the saved
#' check if nothing changed. The experts are chosen by their steps, so the
#' check cannot find an expert whose step understates the true move. An
#' element of L is identified up to the sign of its column (the likelihood is
#' about the same when every element of a column changes sign), so a maximum
#' may land on the mirrored L; its columns are turned back to the estimate's
#' signs before its move is taken (align_l_columns(); Max, 2026-12-08, Q7
#' (a)), the maximum without all of them too, and the check counts them.
#'
#' @param model       the fitted model
#' @param results     its results
#' @param jackknife   jackknife_experts() of the model
#' @param element     the coefficient, an element of L: "chol.<column>:<row>"
#' @param sample_arm  the experts of the arm in the sample (sample.rds), with
#'                    price_<fuel>_kwh, price_<fuel>_treatment and pexp_<fuel>
#' @param price_rule  the rule of the prices of the cleaning (the element `rule`
#'                    of price_rule.rds): the median of each fuel
#' @param exclude     resp_uid of the experts who alone fill a count behind a
#'                    coefficient, as in newton_check()
#' @param share       the share of the variance that the chosen experts carry
#' @param max_experts at most this many experts
#' @param band        a price counts as outside the band below the median over
#'                    this factor or above the median times it (PRICE_BAND)
#' @param n_workers   R sessions
#' @param force       TRUE: compute even if nothing changed
#' @return list (saved as thin_check.rds): element, row_option, column_option,
#'   fuels, n_experts, effective_element and effective_variance (how many
#'   experts effectively carry the jackknife variance of the element and of
#'   the row's variance, (sum of the moves^2)^2 / sum of the moves^4, with the
#'   steps and with the maxima), n_chosen, share, max_experts, band,
#'   carried_steps and carried_maxima (the share of the element's jackknife
#'   variance that the chosen experts carry, with their steps and with their
#'   maxima), checks (one row per chosen expert, without who it is: rank,
#'   share_of_variance, converged, iterations, scaled_gradient, columns_turned
#'   (as in newton_check()), element_step
#'   and element_maximum, the expert's move of the element, variance_step and
#'   variance_maximum, the move of the variance of the row's taste, each in
#'   its jackknife standard errors with the steps, log_likelihood_gain),
#'   together (the maximum without all of them: converged, iterations,
#'   scaled_gradient, columns_turned, element_move and variance_move in the
#'   same units, and
#'   element_sum_steps, element_sum_maxima, variance_sum_steps and
#'   variance_sum_maxima, the sums of their moves one at a time),
#'   se_element and se_variance (the jackknife's standard errors with the
#'   steps and with the maxima), estimate, variance_estimate, counts (fuel,
#'   kind, chosen, arm, arm_share), moves_file (the file of the true moves
#'   beside model.rds), fingerprint, jackknife_fingerprint (of the jackknife
#'   whose steps it compares), date, minutes, code_state
thin_element_check <- function(model, results, jackknife, element, sample_arm,
                               price_rule, exclude = character(0), share = 0.5,
                               max_experts = 8, band = PRICE_BAND, n_workers = N_WORKERS,
                               force = FALSE) {
  name <- results$name
  check_file <- file.path(results$folder, "thin_check.rds")
  true_moves_file <- file.path(results$folder, "thin_check_moves.rds")
  theta_hat <- results$coefficients
  start_time <- Sys.time()

  # 1. The element: its row and column of L, its two options and their fuels --
  random_names <- results$random$name
  row <- NA
  column <- NA
  for (i in seq_along(random_names)) {
    for (j in seq_len(i)) {
      if (paste0("chol.", random_names[j], ":", random_names[i]) == element) {
        row <- i
        column <- j
      }
    }
  }
  if (is.na(row) || !element %in% names(theta_hat)) {
    stop("Model ", name, ": ", element, " is no element of L of the model")
  }
  # The elements of the row of L: the variance of the row's taste against the
  # heat pump is the sum of their squares
  row_elements <- paste0("chol.", random_names[seq_len(row)], ":", random_names[row])
  row_elements <- row_elements[row_elements %in% names(theta_hat)]
  row_option <- results$random$technology[row]
  column_option <- results$random$technology[column]
  # The fuels of the two options; no recommendation has none (FUEL_OF_OPTION)
  priced_options <- intersect(c(row_option, column_option), names(FUEL_OF_OPTION))
  fuels <- unique(unname(FUEL_OF_OPTION[priced_options]))
  price_columns <- c(paste0("price_", fuels, "_kwh"), paste0("price_", fuels, "_treatment"),
                     paste0("pexp_", fuels))
  missing_columns <- setdiff(price_columns, names(sample_arm))
  if (length(missing_columns) > 0) {
    stop("Model ", name, ": the prices of the options of ", element,
         " are not in the sample: ", paste(missing_columns, collapse = ", "))
  }
  medians <- price_rule$median[match(fuels, price_rule$fuel)]
  if (anyNA(medians)) {
    stop("Model ", name, ": the rule of the prices has no median of ",
         paste(fuels[is.na(medians)], collapse = ", "))
  }

  # The last elements name the method and what is saved, so that a change of
  # either computes anew (project profile)
  fingerprint <- rlang::hash(list(
    jackknife$fingerprint, element, sort(exclude, method = "radix"), share,
    max_experts, band, sample_arm[, c("resp_uid", price_columns)], medians,
    "BFGS from the step, side by side; moves from the true maximum; counts of prices",
    "the moves of the variance in its standard errors; effective experts",
    "the maximum without all of them together; the true moves saved",
    "the jackknife's fingerprint saved",
    "only a converged maximum replaces the step in the summaries with the maxima",
    "the columns of L of a maximum turned to the estimate's signs"
  ))
  if (!force && file.exists(check_file) && file.exists(true_moves_file)) {
    saved <- readRDS(check_file)
    if (identical(saved$fingerprint, fingerprint) &&
        identical(readRDS(true_moves_file)$fingerprint, fingerprint)) {
      message("Model ", name, ": check of ", element, " loaded, nothing changed")
      return(saved)
    }
  }
  moves_file <- readRDS(file.path(results$folder, "jackknife_moves.rds"))
  if (!identical(moves_file$fingerprint, jackknife$fingerprint)) {
    stop("Model ", name, ": the saved moves are not those of the jackknife")
  }
  moves <- moves_file$moves_steps
  experts <- moves_file$experts
  G <- length(experts)
  # The counts of the arm are over the experts of the fit
  if (!setequal(experts, sample_arm$resp_uid) || anyDuplicated(sample_arm$resp_uid) > 0) {
    stop("Model ", name, ": the experts of the fit are not those of the sample of the arm")
  }

  # 2. The experts who carry half of the element's jackknife variance ----------
  # An expert's share: the square of their move over the sum of the squares,
  # as the jackknife's variance is (G - 1) / G times that sum. The experts alone
  # in a count cannot be left out.
  element_moves <- moves[, element]
  shares <- element_moves^2 / sum(element_moves^2)
  candidates <- which(!experts %in% exclude)
  by_share <- candidates[order(shares[candidates], decreasing = TRUE)]
  n_needed <- which(cumsum(shares[by_share]) >= share)[1]
  if (is.na(n_needed)) {
    n_needed <- length(by_share)
  }
  n_chosen <- min(max_experts, n_needed)
  if (n_chosen == 0) {
    stop("Model ", name, ": no expert to leave out for ", element)
  }
  chosen <- by_share[seq_len(n_chosen)]

  # 3. The maximum without each of them, and without all of them, side by side -
  # As in newton_check(): a maximum's move is measured from the true maximum
  # with all experts, theta_hat + centre, centre = H^{-1} g. The last task is
  # the maximum without all of them, from the sum of their steps. The R
  # sessions start with --vanilla, and on.exit() stops them, also after an
  # error.
  prepared <- prepare_likelihood(model)
  R <- chol(solve(results$inverse_hessian))
  gradient_at_estimate <- colSums(simulated_likelihood(theta_hat, prepared)$scores)
  centre <- as.numeric(results$inverse_hessian %*% gradient_at_estimate)
  left_out <- list()
  starts <- list()
  for (position in seq_along(chosen)) {
    left_out[[position]] <- chosen[position]
    starts[[position]] <- theta_hat + moves[chosen[position], ]
  }
  left_out[[n_chosen + 1]] <- chosen
  starts[[n_chosen + 1]] <- theta_hat + colSums(moves[chosen, , drop = FALSE])
  one_maximum <- function(position) {
    maximum_without_expert(left_out[[position]], starts[[position]], prepared, R)
  }
  message("Model ", name, ": the maxima without each of the ", n_chosen, " expert(s) ",
          "who carry ", round(100 * sum(shares[chosen]), 1), "% of the jackknife ",
          "variance of ", element, ", and without all of them, on ",
          min(n_workers, n_chosen + 1), " R session(s)")
  cluster <- parallel::makeCluster(min(n_workers, n_chosen + 1), rscript_args = "--vanilla")
  on.exit(parallel::stopCluster(cluster))
  parallel::clusterExport(cluster, c("simulated_likelihood", "maximum_without_expert"))
  maxima <- parallel::parLapply(cluster, seq_along(left_out), one_maximum)

  # 4. Each expert's move of the element and of the row's variance --------------
  # The variance of the row's taste at theta_hat plus each move; the moves of
  # the variance are those of a function of the coefficients, so its jackknife
  # standard error is computed from them as that of a coefficient. Each move is
  # shown in the jackknife standard errors with the steps, of the element and
  # of the variance.
  se_element_steps <- jackknife$se$se_steps[jackknife$se$parameter == element]
  variance_estimate <- sum(theta_hat[row_elements]^2)
  variance_at <- function(move) {
    sum((theta_hat[row_elements] + move[row_elements])^2) - variance_estimate
  }
  # sweep(m, 2, v, "+"): adds v to each row of m
  variance_moves <- rowSums(sweep(moves[, row_elements, drop = FALSE], 2,
                                  theta_hat[row_elements], "+")^2) - variance_estimate
  se_variance_steps <- sqrt((G - 1) / G * sum(variance_moves^2))
  element_moves_maxima <- element_moves
  variance_moves_maxima <- variance_moves
  true_moves <- matrix(NA_real_, n_chosen, length(theta_hat),
                       dimnames = list(NULL, names(theta_hat)))
  turned <- list()
  checks <- tibble()
  for (position in seq_along(chosen)) {
    g <- chosen[position]
    maximum <- maxima[[position]]
    # A maximum on the mirrored L is turned back first (align_l_columns(); Max,
    # 2026-12-08, Q7 (a)), and counted
    aligned <- align_l_columns(maximum$theta, theta_hat, prepared)
    turned[[position]] <- aligned$turned
    true_moves[position, ] <- aligned$theta - theta_hat - centre
    element_maximum <- unname(true_moves[position, element])
    variance_maximum <- variance_at(true_moves[position, ])
    # As in jackknife_with_maxima(): only a converged maximum replaces the
    # step in the summaries with the maxima (Max, 2026-12-07, 19.3 (a)); the
    # row of the expert shows the true move either way
    if (maximum$converged) {
      element_moves_maxima[g] <- element_maximum
      variance_moves_maxima[g] <- variance_maximum
    }
    checks <- bind_rows(checks, tibble(
      rank = position,
      share_of_variance = shares[g],
      converged = maximum$converged,
      iterations = maximum$iterations,
      scaled_gradient = maximum$scaled_gradient,
      columns_turned = aligned$columns_turned,
      element_step = element_moves[g] / se_element_steps,
      element_maximum = element_maximum / se_element_steps,
      variance_step = variance_moves[g] / se_variance_steps,
      variance_maximum = variance_maximum / se_variance_steps,
      log_likelihood_gain = maximum$log_likelihood_gain
    ))
  }
  # Without all of them together, against the sums of their moves one at a time
  maximum_all <- maxima[[n_chosen + 1]]
  aligned_all <- align_l_columns(maximum_all$theta, theta_hat, prepared)
  move_all <- aligned_all$theta - theta_hat - centre
  together <- tibble(
    converged = maximum_all$converged,
    iterations = maximum_all$iterations,
    scaled_gradient = maximum_all$scaled_gradient,
    columns_turned = aligned_all$columns_turned,
    element_move = move_all[[element]] / se_element_steps,
    element_sum_steps = sum(element_moves[chosen]) / se_element_steps,
    element_sum_maxima = sum(element_moves_maxima[chosen]) / se_element_steps,
    variance_move = variance_at(move_all) / se_variance_steps,
    variance_sum_steps = sum(variance_moves[chosen]) / se_variance_steps,
    variance_sum_maxima = sum(variance_moves_maxima[chosen]) / se_variance_steps
  )

  # 5. The standard errors with the maxima in place of the steps, and how many
  # experts effectively carry each, (sum of the moves^2)^2 / sum of the moves^4,
  # as in jackknife_experts()
  se_element_maxima <- sqrt((G - 1) / G * sum(element_moves_maxima^2))
  se_variance_maxima <- sqrt((G - 1) / G * sum(variance_moves_maxima^2))
  effective <- function(m) {
    sum(m^2)^2 / sum(m^4)
  }

  # 6. What the chosen experts stated for the prices of the two fuels ----------
  # Counts only: a price blank, not usable by the cleaning's rule, or usable
  # but outside the band around the cleaning's median; an expected change left
  # blank or not one of the five answers (EXPECTATION_CATEGORY), which the
  # models code as blank. Among the chosen experts, and in the arm.
  is_chosen <- sample_arm$resp_uid %in% experts[chosen]
  counts <- tibble()
  for (k in seq_along(fuels)) {
    fuel <- fuels[k]
    price <- sample_arm[[paste0("price_", fuel, "_kwh")]]
    treatment <- sample_arm[[paste0("price_", fuel, "_treatment")]]
    category <- unname(
      EXPECTATION_CATEGORY[as.character(sample_arm[[paste0("pexp_", fuel)]])]
    )
    is_outside <- !is.na(price) & (price < medians[k] / band | price > medians[k] * band)
    kinds <- list("price blank" = treatment == "blank",
                  "price not usable" = treatment == "not usable",
                  "price outside the band" = is_outside,
                  "expected change blank" = is.na(category))
    for (kind_name in names(kinds)) {
      counts <- bind_rows(counts, tibble(
        fuel = fuel,
        kind = kind_name,
        chosen = sum(kinds[[kind_name]] & is_chosen),
        arm = sum(kinds[[kind_name]]),
        arm_share = mean(kinds[[kind_name]])
      ))
    }
  }

  # 7. Save. The true moves, one at a time, are data of the experts and stay
  # next to model.rds, with the columns of L turned per expert and without all
  # at once (turning them again gives the maximum); thin_check.rds holds
  # aggregates only.
  saveRDS(list(experts = experts[chosen], true_moves = true_moves,
               converged = checks$converged, turned = turned,
               turned_all = aligned_all$turned, fingerprint = fingerprint),
          true_moves_file)
  minutes <- as.numeric(difftime(Sys.time(), start_time, units = "mins"))
  check <- list(
    name = name,
    element = element,
    row_option = row_option,
    column_option = column_option,
    fuels = fuels,
    n_experts = G,
    effective_element = c(steps = effective(element_moves),
                          maxima = effective(element_moves_maxima)),
    effective_variance = c(steps = effective(variance_moves),
                           maxima = effective(variance_moves_maxima)),
    n_chosen = n_chosen,
    share = share,
    max_experts = max_experts,
    band = band,
    carried_steps = sum(element_moves[chosen]^2) / sum(element_moves^2),
    carried_maxima = sum(element_moves_maxima[chosen]^2) / sum(element_moves_maxima^2),
    checks = checks,
    together = together,
    se_element = c(steps = se_element_steps, maxima = se_element_maxima),
    se_variance = c(steps = se_variance_steps, maxima = se_variance_maxima),
    estimate = unname(theta_hat[element]),
    variance_estimate = variance_estimate,
    counts = counts,
    moves_file = basename(true_moves_file),
    fingerprint = fingerprint,
    # As in newton_check(): the jackknife whose steps the check compares
    jackknife_fingerprint = jackknife$fingerprint,
    date = Sys.Date(),
    minutes = round(minutes, 1),
    # The state of the code that made the check, as a later run loads it
    # (project profile, rules of 4 December 2026)
    code_state = record_code_state()
  )
  saveRDS(check, check_file)
  message("Model ", name, ": check of ", element, ", ", n_chosen, " expert(s), ",
          sum(checks$columns_turned > 0) + (together$columns_turned > 0),
          " maxima with a column of L turned back; its ",
          "jackknife standard error with their maxima over that with their steps: ",
          round(se_element_maxima / se_element_steps, 3), " (", round(minutes, 1),
          " minutes)")
  check
}

#' Where some experts stand among all experts of a fit or an arm, as text for
#' a file that comes to Claude (Max, 2026-12-07, decisions 22.3 (ii)): per
#' printed row, the share of all experts on one side of that expert, in %, to
#' one decimal; at either end a band, "<b" or ">(100 - b)", wide enough to
#' hold more experts than the rows printed, so that the printed values cannot
#' order the band and show the largest or smallest value (r-reviewer,
#' 2026-12-07).
#'
#' @param count     per printed row, how many experts lie on one side of it
#'                  (a larger move, fewer effective draws)
#' @param n_experts how many experts there are in all
#' @return text, one entry per printed row
share_within_ends <- function(count, n_experts) {
  # b % of the experts are at least the rows printed and two more: the lower
  # band then holds at least two experts more than the rows printed, the
  # upper one at least one more
  band <- max(1, ceiling(100 * (length(count) + 2) / n_experts))
  if (2 * band >= 100) {
    stop("Too few experts (", n_experts, ") to show where ", length(count),
         " of them stand")
  }
  pct <- 100 * count / n_experts
  text <- formatC(pct, format = "f", digits = 1)
  text[pct < band] <- paste0("<", band)
  text[pct > 100 - band] <- paste0(">", 100 - band)
  text
}

#' The element of L that few experts carry, seen from four sides (Max,
#' 2026-12-07, decisions of 3 December, 21.4 (a) and 22.3 (iv)), for section
#' 14c of the check file. Moves, counts and effective numbers of draws; no
#' expert is named.
#'   1. The move of the element without each expert whom thin_element_check()
#'      left out, in each fit of the arm that has the element, in that fit's
#'      jackknife standard errors: those the tables use, with the true maxima
#'      in place of the steps where 06 computed them. With each fit's
#'      effective experts and the share of the fit's experts whose move is
#'      larger, it shows at which fit the experts' weight grows; as the experts
#'      are chosen by their moves in the check's fit, their moves elsewhere are
#'      smaller in part by that choice.
#'   2. Among the n_top experts with the largest moves of the element in the
#'      check's fit, and in the arm: how often they chose the option of the
#'      element's row, whether they ever chose that of its column, and whether
#'      they never chose the heat pump. It shows the kind of experts the
#'      element rests on without singling one out: a share of its variance by
#'      choice pattern would show the choices of an expert who carries much of
#'      it.
#'   3. How many of the draws of the simulation carry each expert's likelihood
#'      at the estimate of the check's fit: Kish's effective number of draws,
#'      1 / sum_r w_r^2, w_r the weight of draw r, the probability of the
#'      expert's answers at that draw over its sum over the draws (as in
#'      simulated_likelihood.R; with importance sampling, the draw's weight of
#'      importance sampling times that probability, over its sum), and the
#'      fewest draws whose weights add up to
#'      half. A proxy, not a measure, of the simulation error: with a handful,
#'      the error of the expert's likelihood and score is large, and so may be
#'      the error of their move; the run on 5,000 plain draws (decisions 26)
#'      showed it against the drafts on 1,000, and section 22 of the check
#'      file measures the error of the draws directly (decisions 27.5.2). It
#'      cannot tell
#'      an artefact of the draws from an expert whose answers
#'      are unusual, as any expert with a large pull rests on few draws
#'      (decisions 22.2). The likelihood is evaluated one draw at a time by
#'      simulated_likelihood(), December's but for its chunks of draws, on the draws of
#'      the estimation: the log of their mean must give the fit's
#'      log-likelihood, or it stops.
#'   4. The direct test of the draws (Max, 2026-12-07, decisions 22.3 (iv)):
#'      the likelihood of each expert left out, simulated again on n_new draws
#'      of their own, and how far that changes the move of the element and of
#'      the variance of the taste of its row against the heat pump in the
#'      check's fit. The estimate without the expert does not involve that
#'      expert's likelihood, so only the estimate with all experts moves, by
#'      one Newton step with the information of all experts. Where part 3 can
#'      say only that few draws carry an expert's likelihood, part 4 shows
#'      whether the expert's own draws change the expert's move, as an
#'      artefact of those draws would; the other experts keep the fit's draws.
#'      Each half of the new draws gives the change on its own: two
#'      consecutive stretches of the same Halton sequences, so their agreement
#'      shows that the new draws have settled, not how large the simulation
#'      error is. With importance sampling, the new draws are moved to the
#'      expert's proposal and weighted, each half on its own, as the
#'      estimation's draws are.
#' It reads the moves beside model.rds (jackknife_moves.rds,
#' thin_check_moves.rds) and model.rds of the check's fit, which hold data of
#' the experts. It returns aggregates, but for the numbers of the experts the
#' check left out (Max, 2026-12-06, 15.7 (b), and 2026-12-07, 21.4 (a), 22.3
#' (i) and (iv), and 23.3 (a)), whose place in the fit or the arm, a share of
#' its experts, prints a band at either end (share_within_ends(); 22.3 (ii)).
#' It stops where a median would rest on fewer than MIN_N experts, and where
#' the check is not the one whose maxima the jackknife holds. About a minute
#' in a full run, most of it in part 3; it saves nothing.
#'
#' @param est_dir     the folder of the arm's fits (MODELS_DIR/<arm>)
#' @param fit_names   the fits of the arm, in the order to show
#' @param thin        thin_element_check() of the arm, as saved (thin_check.rds)
#' @param answers_arm the answers of the arm (answers.rds): resp_uid, option
#' @param n_top       how many experts with the largest moves parts 2 and 3 take
#' @param n_new       how many draws part 4 simulates each expert's likelihood
#'                    on, an even number (N_DRAWS_REDRAW in config.R)
#' @return list: element, row_option, column_option, n_experts, n_top, fits
#'   (part 1, one row per fit and expert left out: fit, expert (the expert's
#'   place in the order of the check), estimate, se_jackknife and
#'   effective_experts (of the element in that fit), move (in the fit's
#'   jackknife standard errors), share (of the element's jackknife variance),
#'   pct_larger (the share of the fit's experts whose move is larger in size,
#'   in %, as text from share_within_ends(), a band at the ends)), skipped (the fits not
#'   shown, with the reason), patterns (part 2: answer, top, arm), raise_top
#'   (how many of the n_top raise the element: it falls without each of them),
#'   draws (part 3: group, experts, statistic ("expert", "median" or "10th
#'   percentile"), effective_draws, draws_half, arm_pct_fewer (for an expert
#'   left out, the share of the arm's experts with fewer effective draws, in
#'   %, as text from share_within_ends(), a band at the ends; "" in the other
#'   rows)), n_draws, log_likelihood (from the draws one at a time, and the
#'   fit's), redraws (part 4, two rows per expert left out, quantity "element"
#'   and "variance" (of the taste of the element's row against the heat pump):
#'   expert, quantity, move_fit and move_new (the move with the fit's draws, as
#'   part 1 shows it, and with the expert's likelihood simulated again, in the
#'   check's fit's jackknife standard errors), first_half and second_half
#'   (move_new from each half of the new draws alone), share_fit (the expert's
#'   share of the jackknife variance with the fit's draws),
#'   log_likelihood_change (the expert's log-likelihood at the estimate with
#'   the new draws less with the fit's)), n_new_draws
thin_element_diagnostic <- function(est_dir, fit_names, thin, answers_arm, n_top = 20,
                                    n_new = N_DRAWS_REDRAW) {
  element <- thin$element
  if (n_new %% 2 != 0) {
    stop("n_new must be an even number, as part 4 splits the draws in two halves")
  }
  check_folder <- file.path(est_dir, thin$name)

  # 1. The experts the check left out, in the order of its ranks ---------------
  saved <- readRDS(file.path(check_folder, thin$moves_file))
  if (!identical(saved$fingerprint, thin$fingerprint)) {
    stop("thin_check_moves.rds is not of the check in thin_check.rds: run 06 again")
  }
  left_out <- saved$experts

  # 2. Part 1: their move of the element in each fit ----------------------------
  # A fit is shown only where its moves are the final ones of its jackknife,
  # with the true maxima in place where 06 computed them (jackknife_with_maxima())
  fits <- tibble()
  skipped <- character(0)
  moves_of_check <- NULL
  for (fit_name in fit_names) {
    jackknife_file <- file.path(est_dir, fit_name, "jackknife.rds")
    moves_path <- file.path(est_dir, fit_name, "jackknife_moves.rds")
    if (!file.exists(jackknife_file) || !file.exists(moves_path)) {
      skipped <- c(skipped, paste0(fit_name, ": no jackknife"))
      next
    }
    jackknife <- readRDS(jackknife_file)
    moves_file <- readRDS(moves_path)
    if (!identical(moves_file$fingerprint, jackknife$fingerprint) ||
        !identical(moves_file$maxima_fingerprint, jackknife$maxima_fingerprint)) {
      skipped <- c(skipped, paste0(fit_name, ": its moves are not those of its jackknife"))
      next
    }
    if (!element %in% colnames(moves_file$moves)) {
      skipped <- c(skipped, paste0(fit_name, ": the fit has no ", element))
      next
    }
    m <- moves_file$moves[, element]
    G <- length(m)
    se_element <- sqrt((G - 1) / G * sum(m^2))
    rows <- match(left_out, moves_file$experts)
    if (anyNA(rows)) {
      stop("An expert the check left out is not among the experts of ", fit_name)
    }
    # Where each expert stands in the fit: how many of the fit's experts move
    # the element more, whatever the sign, printed as a share with a band at
    # either end, as a rank would show the fit's largest move (Max, 2026-12-07,
    # decisions 22.3 (ii))
    larger <- integer(length(rows))
    for (k in seq_along(rows)) {
      larger[k] <- sum(abs(m) > abs(m[rows[k]]))
    }
    pct_larger <- share_within_ends(larger, G)
    fits <- bind_rows(fits, tibble(
      fit = fit_name,
      expert = seq_along(left_out),
      estimate = jackknife$se$estimate[jackknife$se$parameter == element],
      se_jackknife = se_element,
      effective_experts = sum(m^2)^2 / sum(m^4),
      move = unname(m[rows]) / se_element,
      share = unname(m[rows])^2 / sum(m^2),
      pct_larger = pct_larger
    ))
    if (fit_name == thin$name) {
      # The check must be the one whose maxima this jackknife holds, as for the
      # note of 09 (thin_taste_sentence()): a run of 06 that rebuilt the
      # jackknife but stopped before the check would leave experts chosen on
      # other steps (r-reviewer, 2026-12-07)
      if (!identical(thin$jackknife_fingerprint, jackknife$fingerprint) ||
          !isTRUE(thin$fingerprint %in% jackknife$check_fingerprints)) {
        stop("thin_check.rds is not the check whose maxima the jackknife of ", thin$name,
             " holds: run 06 again")
      }
      moves_of_check <- moves_file
    }
  }
  if (is.null(moves_of_check)) {
    stop("The fit of the check, ", thin$name, ", has no final moves: run 06 again")
  }

  # 3. Part 2: what the experts with the largest moves in the check's fit chose -
  m <- moves_of_check$moves[, element]
  experts <- moves_of_check$experts
  n_top <- min(n_top, length(experts))
  # Part 3 prints medians over the n_top and over the arm: a median over fewer
  # than MIN_N experts may not leave the secure drive (project profile,
  # "Confidential data"), so it stops rather than print one
  if (n_top < MIN_N) {
    stop("A median of section 14c would rest on ", n_top, " experts, fewer than ", MIN_N)
  }
  top <- order(abs(m), decreasing = TRUE)[seq_len(n_top)]
  if (!setequal(experts, answers_arm$resp_uid)) {
    stop("The experts of the answers are not those of ", thin$name)
  }
  per_expert <- answers_arm %>%
    group_by(resp_uid) %>%
    summarise(row_chosen = sum(option == thin$row_option),
              column_chosen = sum(option == thin$column_option),
              reference_chosen = sum(option == REFERENCE_OPTION),
              .groups = "drop")
  is_top <- per_expert$resp_uid %in% experts[top]
  conditions <- list(
    per_expert$row_chosen == 0,
    per_expert$row_chosen == 1,
    per_expert$row_chosen == 2,
    per_expert$row_chosen >= 3,
    per_expert$column_chosen >= 1,
    per_expert$reference_chosen == 0
  )
  answer_names <- c(paste0("chose ", thin$row_option, " never"),
                    paste0("chose ", thin$row_option, " once"),
                    paste0("chose ", thin$row_option, " twice"),
                    paste0("chose ", thin$row_option, " three times or more"),
                    paste0("chose ", thin$column_option, " at least once"),
                    paste0("never chose ", REFERENCE_OPTION))
  patterns <- tibble()
  for (k in seq_along(conditions)) {
    patterns <- bind_rows(patterns, tibble(
      answer = answer_names[k],
      top = sum(conditions[[k]] & is_top),
      arm = sum(conditions[[k]])
    ))
  }
  # A move below 0: the element falls without the expert, who raises it
  raise_top <- sum(m[top] < 0)

  # 4. Part 3: the draws that carry each expert's likelihood --------------------
  # At the estimate of the check's fit, one draw at a time: a copy of the
  # prepared likelihood with a single draw gives, for every expert, the log of
  # the probability of their answers at that draw
  # With importance sampling (a fit with proposals, model$importance), each
  # draw is one moved to the expert's proposal and carries its weight
  # (functions/importance_sampling.R): the copy with a single draw takes that
  # draw's weight with it, so that each column holds the log of the weight
  # times the probability of the answers, and the weights below are those of
  # simulated_likelihood(), the weight times the probability over its sum.
  # Part 4 moves the new draws to the expert's proposal in the same way. Both
  # follow the rule of the review of importance sampling (decisions 29.7).
  model <- readRDS(file.path(check_folder, "model.rds"))
  results <- readRDS(file.path(check_folder, "results.rds"))
  prepared <- prepare_likelihood(model)
  # How the estimation drew its Halton draws, which part 4 continues
  halton <- eval(model$call$halton)
  rm(model)
  theta_hat <- results$coefficients
  n_draws <- prepared$n_draws
  log_probability <- matrix(NA_real_, prepared$n_experts, n_draws)
  one_draw <- prepared
  one_draw$n_draws <- 1
  for (r in seq_len(n_draws)) {
    for (k in seq_len(prepared$K_r)) {
      one_draw$Z[[k]] <- prepared$Z[[k]][, r, drop = FALSE]
    }
    if (!is.null(prepared$weights)) {
      one_draw$weights <- prepared$weights[, r, drop = FALSE]
    }
    log_probability[, r] <- simulated_likelihood(theta_hat, one_draw,
                                                 want_scores = FALSE)$log_likelihood_expert
  }
  # The log of each expert's mean over the draws, from their largest draw on,
  # so that exp() does not round small probabilities to 0
  largest <- apply(log_probability, 1, max)
  scaled <- exp(log_probability - largest)
  log_likelihood_each <- largest + log(rowMeans(scaled))
  log_likelihood_draws <- sum(log_likelihood_each)
  if (abs(log_likelihood_draws - results$fit$log_likelihood) > 1e-6) {
    stop("The draws one at a time do not give the log-likelihood of ", thin$name,
         " (", round(log_likelihood_draws, 4), " against ",
         round(results$fit$log_likelihood, 4), "): other draws or data")
  }
  weights <- scaled / rowSums(scaled)
  effective_draws <- 1 / rowSums(weights^2)
  draws_half <- integer(nrow(weights))
  for (n in seq_len(nrow(weights))) {
    sorted <- sort(weights[n, ], decreasing = TRUE)
    draws_half[n] <- which(cumsum(sorted) >= 0.5)[1]
  }
  rows_left <- match(left_out, prepared$experts)
  rows_top <- match(experts[top], prepared$experts)
  if (anyNA(rows_left) || anyNA(rows_top)) {
    stop("An expert of the check is not among the experts of model.rds")
  }
  # The share of the arm with fewer effective draws, as text: at either end of
  # the arm it would show the arm's smallest or largest value, a minimum or
  # maximum of individual values (project profile), so it prints a band there
  # (r-reviewer, 2026-12-07; Max, 2026-12-07, decisions 22.3 (ii))
  fewer <- integer(length(rows_left))
  for (k in seq_along(rows_left)) {
    fewer[k] <- sum(effective_draws < effective_draws[rows_left[k]])
  }
  arm_pct_fewer <- share_within_ends(fewer, length(effective_draws))
  draws <- bind_rows(
    tibble(group = paste0("left out by the check, expert ", seq_along(left_out)),
           experts = 1, statistic = "expert",
           effective_draws = effective_draws[rows_left],
           draws_half = draws_half[rows_left],
           arm_pct_fewer = arm_pct_fewer),
    tibble(group = paste0("the ", n_top, " with the largest moves"),
           experts = n_top, statistic = "median",
           effective_draws = median(effective_draws[rows_top]),
           draws_half = median(draws_half[rows_top]),
           arm_pct_fewer = ""),
    tibble(group = "the arm", experts = length(effective_draws),
           statistic = c("median", "10th percentile"),
           effective_draws = c(median(effective_draws),
                               unname(quantile(effective_draws, 0.1))),
           draws_half = c(median(draws_half), unname(quantile(draws_half, 0.1))),
           arm_pct_fewer = "")
  )

  # 5. Part 4: the likelihood of each expert left out, simulated again ---------
  # (Max, 2026-12-07, decisions 22.3 (iv)). The estimate without expert g does
  # not involve g's likelihood: only the estimate with all experts depends on
  # how that likelihood is simulated. Simulated again on draws of g's own, the
  # log-likelihood of all experts gains at the estimate the gradient
  # s_g' - s_g, g's score with the new draws less that with the fit's, and one
  # Newton step moves the estimate by delta = H^{-1} (s_g' - s_g), with H the
  # information of all experts (results$inverse_hessian is H^{-1}); so g's
  # move, the estimate without g less the estimate with all, changes by
  # -delta. All experts' information, not H - H_g as in the jackknife's step:
  # for a mean, whose term of g moves by c, the estimate with all moves by
  # c / n exactly, where (H - H_g)^{-1} would give c / (n - 1). The other
  # experts keep the fit's draws. Their moves change too: without another
  # expert h, the estimate moves by about (H - H_h)^{-1} (s_g' - s_g), not by
  # delta, so h's move changes by about (H - H_h)^{-1} H_h delta, which is not
  # computed. So no share of the variance is given with the new draws (Max,
  # 2026-12-07, decisions of 3 December, 24.2 (d)).
  # tests/test_model_measures.R, section 16, compares the step for g's own
  # move with full refits on the synthetic data.
  #
  # The new draws are the points of the estimation's Halton sequences that
  # follow those of the last expert: of the same kind as the fit's, and none
  # of them a draw of the fit. mlogit_draws() makes the draws as
  # prepare_likelihood() does (those of mlogit:::make.random.nb()); with skip,
  # it passes over the estimation's n_fit points of each sequence and makes
  # only the n_new after them (the test computes them by hand).
  n_fit <- prepared$n_experts * n_draws
  z_new <- mlogit_draws(n_new, prepared$K_r, halton, skip = n_fit)

  # A copy of the prepared likelihood with one expert alone, on draws z of
  # their own (draws x random coefficients), each with its weight w (one per
  # draw; NULL without importance sampling). The rows of X_long are ordered
  # decision by decision, each with its alternatives (prepare_likelihood()).
  one_expert <- function(row_expert, z, w = NULL) {
    decisions <- which(prepared$expert_idx == row_expert)
    J <- prepared$n_alternatives
    # outer(a, b, "+"): every a[i] + b[j], here the rows of each decision
    rows <- as.vector(outer(seq_len(J), (decisions - 1) * J, "+"))
    copy <- prepared
    copy$X_long <- prepared$X_long[rows, , drop = FALSE]
    copy$x_chosen <- prepared$x_chosen[decisions, , drop = FALSE]
    copy$chosen <- prepared$chosen[decisions]
    copy$expert_idx <- rep(1L, length(decisions))
    copy$experts <- prepared$experts[row_expert]
    copy$n_decisions <- length(decisions)
    copy$n_experts <- 1L
    copy$n_draws <- nrow(z)
    copy$random_value <- prepared$random_value[row_expert, , drop = FALSE]
    for (k in seq_len(prepared$K_r)) {
      copy$Z[[k]] <- matrix(z[, k], nrow = 1)
    }
    copy$weights <- NULL
    if (!is.null(w)) {
      copy$weights <- matrix(w, nrow = 1)
    }
    copy
  }
  # With importance sampling, the new draws of an expert moved to the expert's
  # proposal and weighted, as prepare_likelihood() moves the estimation's
  # (importance_draws(), with the proposal's row of that expert). Each half is
  # moved on its own, so that each holds the shares of the mixture that its
  # weights assume (the first draws around the mode, the last from the model's
  # own distribution); the new draws together are both halves, whose shares
  # are those of each. Without importance sampling, the draws as they are.
  place_new_draws <- function(row_expert, draw_rows) {
    z <- z_new[draw_rows, , drop = FALSE]
    if (is.null(prepared$importance)) {
      return(list(z = z, w = NULL))
    }
    z_list <- list()
    for (k in seq_len(prepared$K_r)) {
      z_list[[k]] <- matrix(z[, k], nrow = 1)
    }
    moved <- importance_draws(z_list, prepared$importance, rows = row_expert)
    for (k in seq_len(prepared$K_r)) {
      z[, k] <- moved$Z[[k]][1, ]
    }
    list(z = z, w = as.vector(moved$weights))
  }

  # The moves of the check's fit as part 1 shows them, with the maxima, and
  # those of the variance of the taste of the element's row against the heat
  # pump, the sum of the squares of its row of L, as thin_element_check()
  # computes them; each in its jackknife standard error from these moves
  final_moves <- moves_of_check$moves
  n_check <- nrow(final_moves)
  random_names <- results$random$name
  row_of_l <- match(thin$row_option, results$random$technology)
  row_elements <- paste0("chol.", random_names[seq_len(row_of_l)], ":",
                         random_names[row_of_l])
  row_elements <- row_elements[row_elements %in% names(theta_hat)]
  variance_estimate <- sum(theta_hat[row_elements]^2)
  # sweep(m, 2, v, "+"): adds v to each row of m
  variance_moves <- rowSums(sweep(final_moves[, row_elements, drop = FALSE], 2,
                                  theta_hat[row_elements], "+")^2) - variance_estimate
  all_moves <- list(element = final_moves[, element], variance = variance_moves)
  information_inverse <- results$inverse_hessian[names(theta_hat), names(theta_hat)]
  redraws <- tibble()
  for (position in seq_along(left_out)) {
    row_expert <- rows_left[position]
    row_moves <- match(left_out[position], moves_of_check$experts)
    fit_draws <- matrix(0, n_draws, prepared$K_r)
    for (k in seq_len(prepared$K_r)) {
      fit_draws[, k] <- prepared$Z[[k]][row_expert, ]
    }
    fit_weights <- NULL
    if (!is.null(prepared$weights)) {
      fit_weights <- prepared$weights[row_expert, ]
    }
    at_fit <- simulated_likelihood(theta_hat, one_expert(row_expert, fit_draws, fit_weights))
    # The copy must give the expert's log-likelihood of part 3
    if (abs(at_fit$log_likelihood - log_likelihood_each[row_expert]) > 1e-8) {
      stop("The copy of one expert does not give that expert's likelihood of part 3")
    }
    move <- final_moves[row_moves, ]
    # The new draws: each half placed on its own, and both together
    first_half <- place_new_draws(row_expert, seq_len(n_new / 2))
    second_half <- place_new_draws(row_expert, n_new / 2 + seq_len(n_new / 2))
    draw_sets <- list(
      new = list(z = rbind(first_half$z, second_half$z), w = c(first_half$w, second_half$w)),
      first_half = first_half,
      second_half = second_half
    )
    # Per set of new draws, the move of the element and of the variance
    move_of <- list()
    for (set_name in names(draw_sets)) {
      at_new <- simulated_likelihood(theta_hat, one_expert(row_expert, draw_sets[[set_name]]$z,
                                                           draw_sets[[set_name]]$w))
      if (set_name == "new") {
        log_likelihood_change <- at_new$log_likelihood - at_fit$log_likelihood
      }
      delta <- as.vector(information_inverse %*% (at_new$scores[1, ] - at_fit$scores[1, ]))
      names(delta) <- names(theta_hat)
      move_of[[set_name]] <- c(
        element = move[[element]] - delta[[element]],
        variance = sum((theta_hat[row_elements] + move[row_elements])^2) -
          sum((theta_hat[row_elements] + delta[row_elements])^2)
      )
    }
    for (quantity in names(all_moves)) {
      m_all <- all_moves[[quantity]]
      se_quantity <- sqrt((n_check - 1) / n_check * sum(m_all^2))
      m_fit <- m_all[[row_moves]]
      m_new <- move_of$new[[quantity]]
      redraws <- bind_rows(redraws, tibble(
        expert = position,
        quantity = quantity,
        move_fit = m_fit / se_quantity,
        move_new = m_new / se_quantity,
        first_half = move_of$first_half[[quantity]] / se_quantity,
        second_half = move_of$second_half[[quantity]] / se_quantity,
        share_fit = m_fit^2 / sum(m_all^2),
        log_likelihood_change = log_likelihood_change
      ))
    }
  }

  list(
    element = element,
    row_option = thin$row_option,
    column_option = thin$column_option,
    n_experts = length(experts),
    n_top = n_top,
    fits = fits,
    skipped = skipped,
    patterns = patterns,
    raise_top = raise_top,
    draws = draws,
    n_draws = n_draws,
    log_likelihood = c(draws = log_likelihood_draws, fit = results$fit$log_likelihood),
    redraws = redraws,
    n_new_draws = n_new
  )
}

#' How much the standard errors of the standard deviations and correlations of
#' the tastes change from one covariance matrix of the coefficients to another,
#' for the check of the Newton step, which judges L by them (Max, 2026-12-05,
#' decisions 14.16.2 (c)). From Krinsky-Robb draws, as the paper's intervals
#' are, and from the same standard normal draws z for both matrices, so that the
#' ratio shows the change of the matrix and not new draws: theta_hat + z V^(1/2),
#' V^(1/2) the symmetric square root Q diag(sqrt(lambda)) Q', which changes
#' little where the matrix changes little.
#'
#' @param results  the results of the model
#' @param V_steps  the jackknife's covariance matrix, from the steps
#' @param V_maxima the same with some steps replaced by the true maxima
#' @return named vector, the standard error from V_maxima over that from
#'   V_steps: per option the standard deviation of its taste against the heat
#'   pump ("sd.<option>"), per pair of other options the standard deviation of
#'   the taste for one against the other ("pair_sd.<option>:<option>") and the
#'   correlation of their tastes ("cor.<option>:<option>")
taste_se_ratio <- function(results, V_steps, V_maxima) {
  theta_hat <- results$coefficients
  K <- length(theta_hat)
  technologies <- results$random$technology
  random_names <- results$random$name
  pairs <- tibble()
  for (i in seq_along(technologies)) {
    for (j in seq_len(i - 1)) {
      pairs <- bind_rows(pairs, tibble(i = i, j = j))
    }
  }
  names_of_tastes <- c(
    paste0("sd.", random_names),
    paste0("pair_sd.", random_names[pairs$j], ":", random_names[pairs$i]),
    paste0("cor.", random_names[pairs$j], ":", random_names[pairs$i])
  )
  # The standard deviations and correlations at one value of the coefficients;
  # cbind(rows, columns): the cells at these positions
  tastes_at <- function(theta) {
    Sigma <- constants_covariance(theta, results)[technologies, technologies,
                                                  drop = FALSE]
    sds <- sqrt(diag(Sigma))
    pair_variance <- Sigma[cbind(pairs$i, pairs$i)] + Sigma[cbind(pairs$j, pairs$j)] -
      2 * Sigma[cbind(pairs$i, pairs$j)]
    c(sds, sqrt(pmax(pair_variance, 0)),
      Sigma[cbind(pairs$i, pairs$j)] / (sds[pairs$i] * sds[pairs$j]))
  }
  # The seed right here (project profile)
  set.seed(JACKKNIFE_SEED)
  n_draws <- results$n_draws_kr
  z <- matrix(rnorm(n_draws * K), n_draws, K)
  standard_errors <- list()
  covariances <- list(steps = V_steps, maxima = V_maxima)
  for (version in names(covariances)) {
    # eigen(symmetric = TRUE): the eigenvalues and eigenvectors of the matrix;
    # a value below 0 by rounding counts as 0
    decomposition <- eigen(covariances[[version]][names(theta_hat), names(theta_hat)],
                           symmetric = TRUE)
    root <- decomposition$vectors %*%
      diag(sqrt(pmax(decomposition$values, 0)), nrow = K) %*%
      t(decomposition$vectors)
    # sweep(m, 2, v, "+"): adds to each column of m its element of v
    draws <- sweep(z %*% root, 2, theta_hat, "+")
    colnames(draws) <- names(theta_hat)
    values <- matrix(NA_real_, n_draws, length(names_of_tastes))
    for (s in seq_len(n_draws)) {
      values[s, ] <- tastes_at(draws[s, ])
    }
    # apply(m, 2, sd): the standard deviation of each column, over the draws
    standard_errors[[version]] <- apply(values, 2, sd)
  }
  setNames(standard_errors$maxima / standard_errors$steps, names_of_tastes)
}

#' The jackknife that 07 to 09 draw from: the steps, with the true move in
#' place of the step for every expert whose maximum a check of 06 computed and
#' found converged (Max, 2026-12-06, decisions of 3 December, 17.6 (ii) (b);
#' README, "Changes to the protocol", 2026-12-06), as an exact move is better
#' than its approximation; a maximum that did not converge keeps the step.
#' Writes jackknife.rds and jackknife_moves.rds again, the steps kept beside
#' it, so that every script that reads them takes this jackknife.
#'
#' It also judges how much the standard errors change with the maxima in place
#' of the steps (the verdict of 14.16.2 (c), Max, 2026-12-05; taken here since
#' 2026-12-06, over all the experts replaced in the fit): on the coefficients
#' other than the elements of L, and on the standard deviations and
#' correlations of the tastes, which stand for L. The elements of L stand
#' apart: the likelihood is the same when a whole column of L changes sign, so
#' near a diagonal element of 0 the two signs of its column give about the
#' same likelihood; it is not quadratic there and one step cannot follow it
#' (a true maximum that lands on the mirror comes here turned back to the
#' estimate's signs, as the checks save it, align_l_columns()), while a
#' standard deviation,
#' the root of a sum of squares of a row of L, hardly moves with such an
#' element. Above 10%, Max sees the numbers before anything that rests on the
#' changed standard errors is quoted (14.9; 17.6 (ii) (b)).
#'
#' @param results   the results of the model
#' @param jackknife jackknife_experts() of the model
#' @param checks    the checks of 06 for this fit (newton_check(),
#'                  thin_element_check()), each with its moves_file and
#'                  fingerprint; an empty list: the steps alone
#' @return the jackknife, with vcov, se$se_jackknife, se$se_centred,
#'   se$effective_experts and largest_mean_move from the final moves (vcov_steps
#'   and se$se_steps stay those of the steps); replaced (the experts whose
#'   maxima replace their steps), not_converged (the maxima that did not
#'   converge, whose experts keep their steps), change (NULL where no step is
#'   replaced; otherwise list: largest_change_coefficients,
#'   largest_change_tastes, largest_se_change (the verdict's: the larger of the
#'   two), largest_change_L, se_ratio (per coefficient, the final standard
#'   error over that of the steps), taste_se_ratio (taste_se_ratio()), is_L),
#'   maxima_fingerprint (of the steps and of the checks' true moves),
#'   check_fingerprints (the fingerprints of the checks whose maxima it holds,
#'   so that a reader can tell whether a check's file is the one in the
#'   jackknife)
jackknife_with_maxima <- function(results, jackknife, checks = list()) {
  name <- results$name
  moves_path <- file.path(results$folder, "jackknife_moves.rds")
  moves_file <- readRDS(moves_path)
  if (!identical(moves_file$fingerprint, jackknife$fingerprint)) {
    stop("Model ", name, ": the saved moves are not those of the jackknife")
  }
  experts <- moves_file$experts
  moves <- moves_file$moves_steps
  G <- length(experts)
  theta_hat <- results$coefficients

  # 1. The true moves of the checks, where the maximum converged ---------------
  replaced_rows <- c()
  not_converged <- 0
  check_fingerprints <- character(0)
  for (check in checks) {
    saved <- readRDS(file.path(results$folder, check$moves_file))
    if (!identical(saved$fingerprint, check$fingerprint)) {
      stop("Model ", name, ": ", check$moves_file, " is not of the check")
    }
    rows <- match(saved$experts, experts)
    if (anyNA(rows)) {
      stop("Model ", name, ": an expert of ", check$moves_file, " is not of the fit")
    }
    use <- saved$converged
    if (any(rows[use] %in% replaced_rows)) {
      stop("Model ", name, ": an expert's maximum comes from two checks")
    }
    moves[rows[use], ] <- saved$true_moves[use, colnames(moves), drop = FALSE]
    replaced_rows <- c(replaced_rows, rows[use])
    not_converged <- not_converged + sum(!use)
    check_fingerprints <- c(check_fingerprints, check$fingerprint)
  }

  # 2. The jackknife from the final moves, as in jackknife_experts() ----------
  V <- (G - 1) / G * crossprod(moves)
  dimnames(V) <- list(names(theta_hat), names(theta_hat))
  mean_move <- colMeans(moves)
  V_centred <- (G - 1) / G * crossprod(sweep(moves, 2, mean_move))
  se_final <- sqrt(diag(V))
  jackknife$vcov <- V
  jackknife$se$se_jackknife <- unname(se_final)
  jackknife$se$se_centred <- sqrt(diag(V_centred))
  jackknife$se$effective_experts <- unname(colSums(moves^2)^2 / colSums(moves^4))
  jackknife$largest_mean_move <- max(abs(mean_move) / se_final)
  jackknife$replaced <- length(replaced_rows)
  jackknife$not_converged <- not_converged

  # 3. How much the standard errors change: the verdict of 14.16.2 (c) --------
  change <- NULL
  if (length(replaced_rows) > 0) {
    se_ratio <- se_final / jackknife$se$se_steps
    names(se_ratio) <- names(theta_hat)
    is_L <- names(theta_hat) %in% l_elements(results)
    taste_ratio <- taste_se_ratio(results, jackknife$vcov_steps, V)
    change <- list(
      largest_change_coefficients = max(abs(se_ratio[!is_L] - 1)),
      largest_change_tastes = max(abs(taste_ratio - 1)),
      largest_change_L = max(abs(se_ratio[is_L] - 1)),
      se_ratio = se_ratio,
      taste_se_ratio = taste_ratio,
      is_L = setNames(is_L, names(theta_hat))
    )
    change$largest_se_change <- max(change$largest_change_coefficients,
                                    change$largest_change_tastes)
  }
  jackknife$change <- change
  jackknife$check_fingerprints <- check_fingerprints
  # The last element names the method, so that a change of it computes the
  # effects of 07 to 09 anew (copy_fingerprint())
  jackknife$maxima_fingerprint <- rlang::hash(list(jackknife$fingerprint,
                                                   check_fingerprints,
                                                   "true moves where converged"))

  # 4. Save: every script that reads the jackknife takes the final one ---------
  saveRDS(list(experts = experts, moves = moves, moves_steps = moves_file$moves_steps,
               fingerprint = jackknife$fingerprint,
               maxima_fingerprint = jackknife$maxima_fingerprint),
          moves_path)
  saveRDS(jackknife, file.path(results$folder, "jackknife.rds"))
  if (length(replaced_rows) > 0) {
    message("Model ", name, ": the true maxima of ", length(replaced_rows), " experts ",
            "replace their steps (", not_converged, " not converged keep theirs); ",
            "the standard errors change by at most ",
            round(100 * change$largest_change_coefficients, 1), "% (coefficients ",
            "without L), ", round(100 * change$largest_change_tastes, 1), "% (the ",
            "tastes), ", round(100 * change$largest_change_L, 1), "% (L, apart)")
  }
  jackknife
}

#' The experts behind the coefficients that rest on fewer than min_n experts
#' (decisions of 3 December, 15.3 (c), agreed by Max on 2026-12-06), whose true
#' maxima newton_check() computes: for every count below min_n among those that
#' coefficient_cells() takes the smallest of, the experts it counts.
#'   a cell of 06 (a value x    the experts with the value who ever chose the
#'   option, or a side of a     option (members, which 06 keeps for its cells
#'   0/1 term)                  below min_n)
#'   December's count           the experts with the term in the option's rows,
#'                              or those of them who chose the option there
#'                              (count_term_support()), from the decisions
#'   an element of L            the mixers of its options (option_mixers())
#' The experts found must be as many as counted, or it stops. An expert who
#' alone fills a count cannot be left out, as the likelihood without that
#' expert has no maximum (14.4): newton_check() and thin_element_check() are
#' given them to exclude (alone; r-reviewer, 2026-12-06).
#'
#' @param results     the results of the model
#' @param cells       cells.rds of the arm
#' @param members     named list: for each cell of 06 with fewer than min_n
#'                    experts choosing, "<characteristic>|<value>|<option>" ->
#'                    the resp_uid of those experts
#' @param choice_long the decisions, one row per decision x option, with
#'                    resp_uid, alternative, chosen and the columns of the
#'                    formula (06_estimate_models.R)
#' @param answers_arm the answers of the arm (answers.rds): resp_uid, option
#' @param min_n       the threshold
#' @return list: experts (resp_uid, each once), alone (resp_uid of the experts
#'   of a count of exactly 1, each once), counts (tibble: parameter, count,
#'   experts: each count below min_n and how many experts it counts)
thin_coefficient_experts <- function(results, cells, members, choice_long, answers_arm,
                                     min_n = MIN_N) {
  parts <- coefficient_parts(results)
  terms <- parts$terms
  support <- results$term_support
  discrete <- intersect(names(DISCRETE_CHARACTERISTICS), names(CHARACTERISTIC_TERMS))
  alternative <- as.character(choice_long$alternative)
  expert_of_row <- as.character(choice_long$resp_uid)
  counts <- tibble(parameter = character(0), count = character(0), experts = integer(0))
  experts <- character(0)
  alone <- character(0)
  for (k in seq_len(nrow(terms))) {
    parameter <- terms$parameter[k]
    column <- terms$column[k]
    technology <- terms$technology[k]
    # (a) December's count, from the rows of the decisions, as
    # count_term_support() counts it from the model's data
    support_row <- support[support$parameter == parameter, ]
    if (nrow(support_row) == 1 &&
        min(support_row$experts_with_term, support_row$experts_choosing) < min_n) {
      values <- rep(1, nrow(choice_long))
      if (column != "(Intercept)") {
        values <- as.numeric(choice_long[[column]])
      }
      has_term <- !is.na(values) & values != 0
      if (!is.na(technology)) {
        has_term <- has_term & alternative == technology
      }
      with_term <- unique(expert_of_row[has_term])
      choosing <- unique(expert_of_row[has_term & choice_long$chosen])
      if (length(with_term) != support_row$experts_with_term ||
          length(choosing) != support_row$experts_choosing) {
        stop("The experts behind ", parameter, " are not as many as December's ",
             "count of the model says")
      }
      who <- choosing
      count_name <- "chose its option where the term is not 0"
      if (support_row$experts_with_term < min_n) {
        who <- with_term
        count_name <- "the term in its option's rows"
      }
      counts <- bind_rows(counts, tibble(parameter = parameter, count = count_name,
                                         experts = length(who)))
      experts <- c(experts, who)
      if (length(who) == 1) {
        alone <- c(alone, who)
      }
    }
    # (b) The cells of 06 that the coefficient compares, as coefficient_cells()
    compared <- cells[0, ]
    if (column %in% cells$characteristic) {
      compared <- cells[cells$characteristic == column, ]
    } else {
      for (characteristic in discrete) {
        if (column %in% CHARACTERISTIC_TERMS[[characteristic]]) {
          at_option <- cells$option %in% c(technology, REFERENCE_OPTION)
          in_characteristic <- cells$characteristic == characteristic
          of_value <- in_characteristic & cells$term %in% column & at_option
          of_base <- in_characteristic & is.na(cells$term) & at_option
          compared <- cells[of_value | of_base, ]
        }
      }
    }
    thin_cells <- compared[compared$experts_choosing < min_n, ]
    for (r in seq_len(nrow(thin_cells))) {
      key <- paste(thin_cells$characteristic[r], thin_cells$value[r],
                   thin_cells$option[r], sep = "|")
      who <- members[[key]]
      if (length(who) != thin_cells$experts_choosing[r]) {
        stop("The experts of the cell ", key, " are not as many as counted")
      }
      counts <- bind_rows(counts, tibble(parameter = parameter,
                                         count = paste("the cell", key),
                                         experts = length(who)))
      experts <- c(experts, who)
      if (length(who) == 1) {
        alone <- c(alone, who)
      }
    }
  }
  # (c) The elements of L: the mixers of each of their options
  answers_of_expert <- answers_arm %>%
    count(resp_uid, name = "n_answers")
  for (k in seq_len(nrow(parts$cholesky))) {
    options_of_element <- unique(results$random$technology[c(parts$cholesky$i[k],
                                                             parts$cholesky$j[k])])
    for (option_name in options_of_element) {
      choices <- answers_arm %>%
        filter(option == option_name) %>%
        count(resp_uid, name = "n_chosen") %>%
        left_join(answers_of_expert, by = "resp_uid", relationship = "one-to-one")
      mixers <- as.character(choices$resp_uid[choices$n_chosen < choices$n_answers])
      if (length(mixers) < min_n) {
        counts <- bind_rows(counts, tibble(parameter = parts$cholesky$parameter[k],
                                           count = paste("the mixers of", option_name),
                                           experts = length(mixers)))
        experts <- c(experts, mixers)
        if (length(mixers) == 1) {
          alone <- c(alone, mixers)
        }
      }
    }
  }
  list(experts = unique(as.character(experts)), alone = unique(as.character(alone)),
       counts = counts)
}

#' A copy of a model's results with the jackknife's variance: its covariance
#' matrix, standard errors, Krinsky-Robb draws and the standard deviations and
#' correlations of the constants from these draws, in a folder of its own, so
#' that compute_ames() and the measures draw from the jackknife (decisions of 3
#' December, 8 and 14.5) and the fit's own results.rds stays as it is
#'
#' @param results   the results of the model (post_estimation())
#' @param jackknife jackknife_experts() of the model
#' @return the results, with vcov, coefficient_table, theta_draws, constant_table
#'   and label from the jackknife; variance = "jackknife"; folder
#'   <model>/jackknife; a fingerprint of their own; ames from the folder's
#'   results.rds, if it holds effects of these draws
jackknife_results <- function(results, jackknife) {
  if (!identical(jackknife$se$parameter, names(results$coefficients))) {
    stop("Model ", results$name, ": the jackknife is not of these coefficients")
  }
  copy <- results
  copy$variance <- "jackknife"
  copy$label <- paste0(results$label, ", jackknife over experts (CV3)")
  copy$folder <- file.path(results$folder, "jackknife")
  dir.create(copy$folder, showWarnings = FALSE)
  copy$vcov <- jackknife$vcov
  copy$fingerprint <- copy_fingerprint(results, jackknife)
  z_critical <- qnorm(0.975)
  copy$coefficient_table <- tibble(
    parameter = names(results$coefficients),
    estimate = unname(results$coefficients),
    se = jackknife$se$se_jackknife
  ) %>%
    mutate(z = estimate / se,
           p = 2 * pnorm(-abs(z)),
           ci_low = estimate - z_critical * se,
           ci_high = estimate + z_critical * se)
  # The seed right here (project profile)
  set.seed(JACKKNIFE_SEED)
  copy$theta_draws <- MASS::mvrnorm(results$n_draws_kr, mu = results$coefficients,
                                    Sigma = jackknife$vcov)
  colnames(copy$theta_draws) <- names(results$coefficients)

  # The standard deviations and correlations of the constants, from these draws,
  # as post_estimation() computes them from its own
  outcomes_random <- results$random$technology
  sd_names <- paste0("sd.", results$random$name)
  pairs <- tibble()
  for (i in seq_along(outcomes_random)) {
    for (j in seq_len(i - 1)) {
      pairs <- bind_rows(pairs, tibble(i = i, j = j))
    }
  }
  cor_names <- paste0("cor.", results$random$name[pairs$j], ":",
                      results$random$name[pairs$i])
  constants_at <- function(theta) {
    Sigma <- constants_covariance(theta, results)[outcomes_random, outcomes_random,
                                                  drop = FALSE]
    sds <- sqrt(diag(Sigma))
    correlations <- Sigma[cbind(pairs$i, pairs$j)] / (sds[pairs$i] * sds[pairs$j])
    c(sds, correlations)
  }
  draws_constants <- matrix(NA_real_, nrow(copy$theta_draws),
                            length(sd_names) + nrow(pairs))
  for (s in seq_len(nrow(copy$theta_draws))) {
    draws_constants[s, ] <- constants_at(copy$theta_draws[s, ])
  }
  copy$constant_table <- tibble(
    parameter = c(sd_names, cor_names),
    type = c(rep("sd", length(sd_names)), rep("cor", nrow(pairs))),
    estimate = constants_at(results$coefficients),
    # apply(draws, 2, f): f applied to each column, i.e. over the draws
    se = apply(draws_constants, 2, sd),
    ci_low_kr = apply(draws_constants, 2, quantile, probs = 0.025),
    ci_high_kr = apply(draws_constants, 2, quantile, probs = 0.975)
  )

  # Effects computed before from these draws stay (compute_ames() reads them
  # from the folder's results.rds itself; here, so that a script that only
  # reads them finds them)
  copy$ames <- list()
  copy_file <- file.path(copy$folder, "results.rds")
  if (file.exists(copy_file)) {
    saved <- readRDS(copy_file)
    if (identical(saved$fingerprint, copy$fingerprint)) {
      copy$ames <- saved$ames
    }
  }
  copy
}

#' The experts behind the variance of each option's taste: those who chose the
#' option in some but not all of their answered vignettes, the "mixers". The
#' variance rests on them: with no mixer it has no finite estimate, and with
#' few it is large and unstable, however many experts chose the option in every
#' vignette (independent check of the decisions of 3 December, 14.4, on
#' simulated data, 2026-12-05).
#'
#' @param answers_arm the answers of one arm (answers.rds): resp_uid, option
#' @return tibble: option, experts_choosing (who ever chose it), mixers
option_mixers <- function(answers_arm) {
  answers_of_expert <- answers_arm %>%
    count(resp_uid, name = "n_answers")
  rows <- tibble()
  for (option_name in sort(unique(answers_arm$option))) {
    choices <- answers_arm %>%
      filter(option == option_name) %>%
      count(resp_uid, name = "n_chosen") %>%
      left_join(answers_of_expert, by = "resp_uid", relationship = "one-to-one")
    rows <- bind_rows(rows, tibble(
      option = option_name,
      experts_choosing = nrow(choices),
      mixers = sum(choices$n_chosen < choices$n_answers)
    ))
  }
  rows
}

#' The cells behind each coefficient: the fewest experts on whom it rests
#'
#' A coefficient of a characteristic with a few values (DISCRETE_CHARACTERISTICS)
#' compares the experts with its value and those with the base value, at its
#' option and at the heat pump: four cells of 06_estimate_models.R, counted from
#' the answered values (a blank filled with a share is in none, so the count
#' errs on the side of fewer). A 0/1 term with one coefficient for all options
#' compares the options where it is 1 with those where it is 0: its two cells.
#' Every such coefficient also has December's count (term_support of
#' post_estimation()): the experts with the term in its option's rows, and those
#' of them who chose the option. An element of L rests on the mixers of its two
#' options (option_mixers()), the fewer of the two. A coefficient rests on fewer
#' than MIN_N experts if the smallest of these is below MIN_N (decisions of 3
#' December, 14.9), and it has no estimate without one expert if the smallest
#' is 1 (14.4).
#'
#' @param results the results of the model
#' @param cells   cells.rds of the arm (06_estimate_models.R), with the column
#'                term: the term that is 1 at the cell's value, NA at the base
#' @param mixers  option_mixers() of the arm
#' @return tibble: parameter, fewest (the smallest count), cells (how many cells
#'   of 06 it compares), alone (fewest is 1 or less)
coefficient_cells <- function(results, cells, mixers) {
  if (!"term" %in% names(cells)) {
    stop("cells.rds has no column term: run 06_estimate_models.R again")
  }
  parts <- coefficient_parts(results)
  terms <- parts$terms
  support <- results$term_support
  discrete <- intersect(names(DISCRETE_CHARACTERISTICS), names(CHARACTERISTIC_TERMS))
  rows <- tibble()
  for (k in seq_len(nrow(terms))) {
    parameter <- terms$parameter[k]
    column <- terms$column[k]
    technology <- terms$technology[k]
    counts <- c()
    # (a) December's count of the coefficient
    support_row <- support[support$parameter == parameter, ]
    if (nrow(support_row) == 1) {
      counts <- c(counts, support_row$experts_with_term, support_row$experts_choosing)
    }
    # (b) The cells of 06: a 0/1 term with one coefficient, or a characteristic
    # with a few values
    compared <- cells[0, ]
    if (column %in% cells$characteristic) {
      compared <- cells[cells$characteristic == column, ]
    } else {
      for (characteristic in discrete) {
        if (column %in% CHARACTERISTIC_TERMS[[characteristic]]) {
          at_option <- cells$option %in% c(technology, REFERENCE_OPTION)
          in_characteristic <- cells$characteristic == characteristic
          of_value <- in_characteristic & cells$term %in% column & at_option
          of_base <- in_characteristic & is.na(cells$term) & at_option
          compared <- cells[of_value | of_base, ]
        }
      }
    }
    counts <- c(counts, compared$experts_choosing)
    if (length(counts) == 0) {
      stop("No count of the experts behind the coefficient ", parameter)
    }
    rows <- bind_rows(rows, tibble(parameter = parameter, fewest = min(counts),
                                   cells = nrow(compared)))
  }
  # (c) The elements of L: the mixers of the element's options
  for (k in seq_len(nrow(parts$cholesky))) {
    options_of_element <- unique(results$random$technology[c(parts$cholesky$i[k],
                                                             parts$cholesky$j[k])])
    counts <- mixers$mixers[mixers$option %in% options_of_element]
    if (length(counts) != length(options_of_element)) {
      stop("No count of the mixers of ", paste(options_of_element, collapse = ", "))
    }
    rows <- bind_rows(rows, tibble(parameter = parts$cholesky$parameter[k],
                                   fewest = min(counts), cells = 0L))
  }
  rows %>%
    mutate(alone = fewest <= 1)
}

#' The directions in which the coefficients have no estimate without one expert:
#' one per cell of 06 that one expert alone fills (decisions of 3 December, 14.4,
#' with the independent check of 2026-12-05). Such a cell makes one direction
#' non-estimable, which several coefficients share; the differences across it
#' stay estimable, so a test drops that direction, not every coefficient on it
#' (wald_tests()).
#'   value x option       that one coefficient
#'   value x heat pump    the value's coefficients of every option together, as
#'                        the value's utility of the heat pump moves them all
#'   base x option        every value's coefficient of that option together, as
#'                        the base's utility of the option moves them all
#'   base x heat pump     all of the characteristic's coefficients together
#'   a 0/1 term with one  that coefficient
#'   coefficient
#'
#' @param results the results of the model
#' @param cells   cells.rds of the arm
#' @return list of named numeric vectors over the coefficients, 1 on the
#'   direction's coefficients and 0 elsewhere; an empty list if no cell has one
#'   expert
alone_directions <- function(results, cells) {
  parameters <- names(results$coefficients)
  technologies <- setdiff(results$outcomes, results$reference)
  directions <- list()
  alone_cells <- cells[cells$experts_choosing == 1, ]
  for (r in seq_len(nrow(alone_cells))) {
    characteristic <- alone_cells$characteristic[r]
    members <- alone_cells$term[r]
    if (characteristic %in% names(CHARACTERISTIC_TERMS)) {
      value_terms <- alone_cells$term[r]
      if (is.na(value_terms)) {
        value_terms <- CHARACTERISTIC_TERMS[[characteristic]]
      }
      options_of_cell <- alone_cells$option[r]
      if (options_of_cell == results$reference) {
        options_of_cell <- technologies
      }
      members <- c()
      for (term in value_terms) {
        members <- c(members, paste0(term, ":", options_of_cell))
      }
    }
    members <- intersect(members, parameters)
    if (length(members) == 0) {
      next
    }
    direction <- setNames(numeric(length(parameters)), parameters)
    direction[members] <- 1
    directions[[length(directions) + 1]] <- direction
  }
  directions
}
