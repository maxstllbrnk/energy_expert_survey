################################################################################
# test_importance_sampling.R — does importance sampling estimate the same
#                              likelihood as the plain draws, with much less
#                              simulation error?
# Inputs : the synthetic fits of arm nofw in MODELS_DIR: house (Model 1) and
#          main (Model 2, whose last diagonal element of L lies near 0, so that
#          its proposals take the mirror)
# Outputs: one line per check in the log; no files. Stops at the end if a check
#          failed.
# Checks : (1) with every draw from the model's own distribution, the
#          likelihood and the scores are the plain ones exactly;
#          (2) the draws and the weights: the first draws moved to the mode,
#          with the mirror the second half of them mirrored in the last
#          coordinate, the last kept as they were; each weight the model's
#          density over the mixture's, computed here directly from the
#          normal densities for every draw of a few experts, with and without
#          the mirror; positive and at most 1 / share_prior; the same in
#          chunks of any size;
#          (3) the modes: the posterior's gradient there is about 0, and the
#          mode of two experts found by optim() on the likelihood of
#          simulated_likelihood() agrees;
#          (4) the scores are the derivatives of the log-likelihood with the
#          weights;
#          (5) at the reported estimate, on 500 draws, each expert's
#          log-likelihood lies much nearer that on 20,000 plain draws than the
#          plain one on 500 does, and rests on many more effective draws;
#          (6) the maximum with importance sampling on 500 draws lies nearer
#          the plain maximum on 20,000 draws than the plain maximum on 500
#          does;
#          (7) replicate_maxima() as the pilot runs it, without a shift and
#          with the proposals built in the session at the reported maximum,
#          starts at the log-likelihood that prepare_likelihood() gives with
#          those proposals, and converges;
#          (8) the mirror is taken where the last diagonal element of L lies
#          within IMPORTANCE_MIRROR_RATIO standard errors of 0, and not beyond.
################################################################################
# Run from the project root, in a session with CLAUDECODE=1, after the
# synthetic run on 500 draws (EES_FINAL_DRAWS = "500"; about five minutes):
#   Rscript R_paper/tests/test_importance_sampling.R

source(file.path("R_paper", "setup.R"))
if (!USE_SYNTHETIC_DATA) {
  stop("R_paper/tests/test_importance_sampling.R runs on synthetic data only")
}
failures <- character(0)
check <- function(label, passed) {
  passed <- isTRUE(passed)
  cat(if (passed) "PASS" else "FAIL", "|", label, "\n")
  if (!passed) {
    failures <<- c(failures, label)
  }
}

# The saved fits of arm nofw: the model, its results and its jackknife
read_fit_files <- function(fit_name) {
  fit_dir <- file.path(MODELS_DIR, "nofw", fit_name)
  list(model = readRDS(file.path(fit_dir, "model.rds")),
       results = readRDS(file.path(fit_dir, "results.rds")),
       jackknife = readRDS(file.path(fit_dir, "jackknife.rds")))
}

# The weights of expert n's draws, computed directly: the model's density,
# phi(z), over the mixture's, with the normal densities written out (V = C C')
# z: draws x random coefficients, the expert's draws as the likelihood takes
# them
direct_weights <- function(z, proposals, n, n_first, n_normal) {
  n_draws <- nrow(z)
  K_r <- ncol(z)
  C <- matrix(proposals$chol[, , n], K_r, K_r)
  V <- C %*% t(C)
  V_inverse <- solve(V)
  m <- proposals$mode[n, ]
  log_normal <- function(x) {
    centred <- sweep(x, 2, m)
    -K_r / 2 * log(2 * pi) - 0.5 * log(det(V)) -
      0.5 * rowSums((centred %*% V_inverse) * centred)
  }
  log_phi <- -K_r / 2 * log(2 * pi) - 0.5 * rowSums(z^2)
  mixture <- n_first / n_draws * exp(log_normal(z)) +
    (n_draws - n_normal) / n_draws * exp(log_phi)
  if (n_normal > n_first) {
    z_mirror <- z
    z_mirror[, K_r] <- -z[, K_r]
    mixture <- mixture + (n_normal - n_first) / n_draws * exp(log_normal(z_mirror))
  }
  exp(log_phi) / mixture
}

# The draws of expert n as a matrix, draws x random coefficients
expert_draws <- function(Z, n) {
  z <- matrix(0, ncol(Z[[1]]), length(Z))
  for (k in seq_along(Z)) {
    z[, k] <- Z[[k]][n, ]
  }
  z
}

# 1. Every draw from the model's own distribution: the plain likelihood ----------
house <- read_fit_files("house")
theta_house <- house$results$coefficients
prepared_plain <- prepare_likelihood(house$model)
n_draws <- prepared_plain$n_draws
plain <- simulated_likelihood(theta_house, prepared_plain)
proposals <- importance_proposals(theta_house, prepared_plain)
all_prior <- proposals
all_prior$share_prior <- 1
model_prior <- house$model
model_prior$importance <- all_prior
prior_only <- simulated_likelihood(theta_house, prepare_likelihood(model_prior))
check(paste0("with every draw from the model's own distribution, the likelihood and the ",
             "scores are the plain ones (largest gap ",
             signif(max(abs(prior_only$log_likelihood_expert - plain$log_likelihood_expert),
                        abs(prior_only$scores - plain$scores)), 2), ")"),
      max(abs(prior_only$log_likelihood_expert - plain$log_likelihood_expert)) < 1e-10 &&
        max(abs(prior_only$scores - plain$scores)) < 1e-10)

# 2. The draws and the weights --------------------------------------------------
model_is <- house$model
model_is$importance <- proposals
prepared_is <- prepare_likelihood(model_is)
weights <- prepared_is$weights
n_normal <- round((1 - IMPORTANCE_SHARE_PRIOR) * n_draws)
check(paste0("the weights are positive and at most 1 / share_prior (from ",
             signif(min(weights), 2), " to ", signif(max(weights), 3), ")"),
      all(weights > 0) && max(weights) <= 1 / IMPORTANCE_SHARE_PRIOR + 1e-12)
# The experts with the largest and the smallest spread of their proposal, and
# one in between
spread_each <- proposals$log_det
some_experts <- c(which.max(spread_each), which.min(spread_each),
                  order(spread_each)[round(length(spread_each) / 2)])
largest_gap <- 0
placement_gap <- 0
for (n in some_experts) {
  z <- expert_draws(prepared_is$Z, n)
  e <- expert_draws(prepared_plain$Z, n)
  direct <- direct_weights(z, proposals, n, n_normal, n_normal)
  largest_gap <- max(largest_gap, max(abs(direct - weights[n, ]) / direct))
  # the first n_normal draws are m + C e, the others e
  C <- matrix(proposals$chol[, , n], prepared_is$K_r, prepared_is$K_r)
  moved_expected <- sweep(e[1:n_normal, , drop = FALSE] %*% t(C), 2, proposals$mode[n, ], "+")
  placement_gap <- max(placement_gap, max(abs(z[1:n_normal, ] - moved_expected)),
                       max(abs(z[-(1:n_normal), ] - e[-(1:n_normal), ])))
}
check(paste0("without the mirror, the first ", n_normal, " draws are moved to the mode and ",
             "the others kept (largest gap ", signif(placement_gap, 2), "), and each weight ",
             "is the model's density over the mixture's, computed directly for ",
             length(some_experts), " experts (largest relative gap ", signif(largest_gap, 2),
             ")"),
      placement_gap < 1e-12 && largest_gap < 1e-8)
in_chunks <- importance_draws(prepared_plain$Z, proposals, chunk_size = 37)
in_one <- importance_draws(prepared_plain$Z, proposals, chunk_size = n_draws)
same_draws <- TRUE
for (k in seq_along(in_chunks$Z)) {
  same_draws <- same_draws && identical(in_chunks$Z[[k]], in_one$Z[[k]]) &&
    identical(in_chunks$Z[[k]], prepared_is$Z[[k]])
}
check("in chunks of 37 draws, of 500 and in one, the same draws and weights",
      same_draws && identical(in_chunks$weights, in_one$weights) &&
        identical(in_chunks$weights, weights))

# The mirror, on Model 2, whose last diagonal element of L lies near 0
main <- read_fit_files("main")
theta_main <- main$results$coefficients
se_main <- sqrt(diag(main$jackknife$vcov))
prepared_main <- prepare_likelihood(main$model)
proposals_main <- importance_proposals(theta_main, prepared_main, se = se_main)
model_main_is <- main$model
model_main_is$importance <- proposals_main
prepared_main_is <- prepare_likelihood(model_main_is)
n_first <- ceiling(n_normal / 2)
K_main <- prepared_main$K_r
largest_gap <- 0
placement_gap <- 0
for (n in c(1, round(prepared_main$n_experts / 2), prepared_main$n_experts)) {
  z <- expert_draws(prepared_main_is$Z, n)
  e <- expert_draws(prepared_main$Z, n)
  direct <- direct_weights(z, proposals_main, n, n_first, n_normal)
  largest_gap <- max(largest_gap, max(abs(direct - prepared_main_is$weights[n, ]) / direct))
  C <- matrix(proposals_main$chol[, , n], K_main, K_main)
  moved_expected <- sweep(e[1:n_normal, , drop = FALSE] %*% t(C), 2, proposals_main$mode[n, ],
                          "+")
  mirrored <- (n_first + 1):n_normal
  moved_expected[mirrored, K_main] <- -moved_expected[mirrored, K_main]
  placement_gap <- max(placement_gap, max(abs(z[1:n_normal, ] - moved_expected)),
                       max(abs(z[-(1:n_normal), ] - e[-(1:n_normal), ])))
}
check(paste0("with the mirror (Model 2, its last diagonal element ",
             signif(proposals_main$last_ratio, 2), " standard errors from 0), draws ",
             n_first + 1, " to ", n_normal, " are mirrored in the last coordinate (largest ",
             "gap ", signif(placement_gap, 2), "), and the weights take all three parts ",
             "(largest relative gap ", signif(largest_gap, 2), ")"),
      isTRUE(proposals_main$mirror_last) && placement_gap < 1e-12 && largest_gap < 1e-8 &&
        all(prepared_main_is$weights > 0) &&
        max(prepared_main_is$weights) <= 1 / IMPORTANCE_SHARE_PRIOR + 1e-12)

# 3. The modes ------------------------------------------------------------------
check(paste0("each expert's posterior is flat at its mode (largest gradient ",
             signif(proposals$largest_gradient, 2), ", at most ",
             max(proposals$newton_steps), " Newton steps)"),
      proposals$largest_gradient < 1e-5)
# Two experts' modes by optim(), on the likelihood of simulated_likelihood()
# at one draw z, the same z for every expert: log p(y_n | z) - z'z / 2
one_draw <- prepared_plain
one_draw$n_draws <- 1
one_draw$weights <- NULL
log_posterior_at <- function(z, n) {
  for (k in seq_along(z)) {
    one_draw$Z[[k]] <- matrix(z[k], one_draw$n_experts, 1)
  }
  value <- simulated_likelihood(theta_house, one_draw, want_scores = FALSE)
  value$log_likelihood_expert[n] - sum(z^2) / 2
}
mode_gap <- 0
for (n in some_experts[1:2]) {
  found <- optim(rep(0, prepared_plain$K_r), function(z) -log_posterior_at(z, n),
                 method = "BFGS", control = list(reltol = 1e-14, maxit = 1000))
  mode_gap <- max(mode_gap, max(abs(found$par - proposals$mode[n, ])))
}
check(paste0("two experts' modes found by optim() on simulated_likelihood() agree (largest ",
             "gap ", signif(mode_gap, 2), ")"),
      mode_gap < 1e-4)
rm(one_draw)

# 4. The scores with the weights -----------------------------------------------
with_is <- simulated_likelihood(theta_house, prepared_is)
h <- 1e-5
numerical <- numeric(length(theta_house))
for (i in seq_along(theta_house)) {
  up <- theta_house
  up[i] <- up[i] + h
  down <- theta_house
  down[i] <- down[i] - h
  numerical[i] <- (simulated_likelihood(up, prepared_is, want_scores = FALSE)$log_likelihood -
                     simulated_likelihood(down, prepared_is,
                                          want_scores = FALSE)$log_likelihood) / (2 * h)
}
gradient_gap <- max(abs(numerical - colSums(with_is$scores)))
check(paste0("the scores are the derivatives of the log-likelihood with the weights ",
             "(largest gap ", signif(gradient_gap, 2), ")"),
      gradient_gap < 1e-6)

# 5. At the estimate: nearer the likelihood on 20,000 plain draws ---------------
model_many <- house$model
model_many$call$R <- 20000
prepared_many <- prepare_likelihood(model_many)
many <- simulated_likelihood(theta_house, prepared_many, want_scores = FALSE)
error_plain <- plain$log_likelihood_expert - many$log_likelihood_expert
error_is <- with_is$log_likelihood_expert - many$log_likelihood_expert
rmse_plain <- sqrt(mean(error_plain^2))
rmse_is <- sqrt(mean(error_is^2))
check(paste0("each expert's log-likelihood on ", n_draws, " draws, against 20,000 plain ",
             "draws: root mean squared error ", signif(rmse_is, 2), " with importance ",
             "sampling, ", signif(rmse_plain, 2), " plain, less than a third"),
      rmse_is < rmse_plain / 3)
check(paste0("the experts' effective draws: median ", round(median(with_is$effective_draws)),
             " with importance sampling, ", round(median(plain$effective_draws)),
             " plain, at least twice as many"),
      median(with_is$effective_draws) > 2 * median(plain$effective_draws))

# 6. The maxima: nearer the plain maximum on 20,000 draws ------------------------
# Each by BFGS in the coordinates of the Hessian at the reported maximum, as the
# replicates find theirs (maximum_without_expert())
hessian <- solve(house$results$inverse_hessian[names(theta_house), names(theta_house)])
factor_house <- chol((hessian + t(hessian)) / 2)
maximum_many <- maximum_without_expert(integer(0), theta_house, prepared_many, factor_house)
rm(prepared_many)
invisible(gc())
maximum_is <- maximum_without_expert(integer(0), theta_house, prepared_is, factor_house)
se_house <- sqrt(diag(house$jackknife$vcov))[names(theta_house)]
distance_plain <- sum(((theta_house - maximum_many$theta) / se_house)^2)
distance_is <- sum(((maximum_is$theta - maximum_many$theta) / se_house)^2)
check(paste0("the maximum on ", n_draws, " draws against the plain maximum on 20,000, the ",
             "sum of squared gaps in jackknife standard errors: ", signif(distance_is, 2),
             " with importance sampling, ", signif(distance_plain, 2), " plain, less than ",
             "half (both maxima converged)"),
      maximum_many$converged && maximum_is$converged && distance_is < distance_plain / 2)

# 7. replicate_maxima() as the pilot runs it, without a shift --------------------
prepared_light <- prepared_plain
prepared_light$Z <- NULL
primes <- HALTON_PRIMES[seq_len(prepared_plain$K_r)]
no_shift <- matrix(0, 1, length(primes), dimnames = list(NULL, primes))
session <- replicate_maxima(1, no_shift, primes, n_draws, prepared_plain$n_experts,
                            list(house = prepared_light), list(list(house = theta_house)),
                            list(house = factor_house),
                            se_by_fit = list(house = sqrt(diag(house$jackknife$vcov))))
in_session <- session$maxima$house
check(paste0("replicate_maxima() as the pilot runs it starts at the log-likelihood of ",
             "prepare_likelihood() with the same proposals (gap ",
             signif(abs(in_session$log_likelihood_start - with_is$log_likelihood), 2),
             "), takes no mirror for Model 1 (",
             signif(in_session$proposals$last_ratio, 2), " standard errors from 0), and ",
             "converges to the maximum found here (largest gap ",
             signif(max(abs(in_session$theta - maximum_is$theta) / se_house), 2),
             " standard errors)"),
      abs(in_session$log_likelihood_start - with_is$log_likelihood) < 1e-8 &&
        isFALSE(in_session$proposals$mirror_last) && in_session$converged &&
        max(abs(in_session$theta - maximum_is$theta) / se_house) < 0.01)

# 8. When the mirror is taken ------------------------------------------------------
last_name <- proposals_main$last_element
far_se <- se_main
far_se[last_name] <- abs(theta_main[last_name]) / (IMPORTANCE_MIRROR_RATIO + 0.5)
near_se <- se_main
near_se[last_name] <- abs(theta_main[last_name]) / (IMPORTANCE_MIRROR_RATIO - 0.5)
far <- importance_proposals(theta_main, prepared_main, se = far_se)
near <- importance_proposals(theta_main, prepared_main, se = near_se)
none <- importance_proposals(theta_main, prepared_main)
forced <- importance_proposals(theta_house, prepared_plain, mirror_last = TRUE)
check(paste0("the mirror is taken within ", IMPORTANCE_MIRROR_RATIO, " standard errors of 0 ",
             "and not beyond, not without standard errors, and when forced; the element is ",
             "the last diagonal one (", last_name, ")"),
      isTRUE(near$mirror_last) && isFALSE(far$mirror_last) && isFALSE(none$mirror_last) &&
        isTRUE(forced$mirror_last) &&
        identical(last_name, prepared_main$cholesky_names[prepared_main$cholesky_i ==
                                                            prepared_main$K_r &
                                                            prepared_main$cholesky_j ==
                                                            prepared_main$K_r]))

# The result --------------------------------------------------------------------
if (length(failures) > 0) {
  stop(length(failures), " check(s) failed:\n", paste(failures, collapse = "\n"))
}
cat("All checks passed\n")
