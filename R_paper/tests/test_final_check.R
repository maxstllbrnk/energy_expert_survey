################################################################################
# test_final_check.R — the final run with importance sampling: its check of the
#                      draws repeats 06's procedure, the fresh draws of the test
#                      of year x demand and parts 3 and 4 of section 14c carry
#                      the weights, and sections 7 and 22 of the check file
#                      print what the run found
# Inputs : a synthetic final run with importance sampling, from 06 through 11,
#          as R_paper/README.md says (EES_FINAL_DRAWS, EES_IMPORTANCE = 1,
#          EES_PLAIN_DRAWS)
# Outputs: one line per check in the log; in the synthetic folder, a copy of
#          arm nofw's fits with the replicate of check (1)
#          (test_final_check_replicate/), and two copies of the run's files,
#          one with planted cases, with the check file written on each
#          (test_final_check_a/ and _b/). Stops at the end if a check failed.
# Checks : (1) replicate_draws() as the final run with importance sampling runs
#          it, on arm nofw, with one replicate without a shift: its draws are
#          the run's own, so it must repeat what 06 did. Each fit's maximum on
#          the plain draws starts and stays at the fit on the plain draws that
#          06 started from (log-likelihood within 1e-5); the proposals are 06's
#          (where they were built, the last diagonal element of L in standard
#          errors, the mirror, the modes off, the median Newton steps); each
#          maximum with importance sampling is the reported one (log-likelihood
#          within 1e-5, every coefficient within 0.01 jackknife standard
#          errors, the last diagonal element of L by its absolute value), from
#          the start 06 took, with the experts' effective draws 06 recorded;
#          the draws per expert of both kinds are recorded. (1b) The fits 06
#          copied into plain/ and mlogit/ keep the date and the state of the
#          code of their source.
#          (2) likelihood_noise() with shifts of 0 gives each fit of the test of
#          year x demand its log-likelihood, the fresh draws moved to the
#          proposals the two fits share, and weighted.
#          (3) thin_element_diagnostic(), parts 3 and 4, on arm fw's Model 2
#          with importance sampling, against a computation by hand: the Halton
#          draws written out as radical inverses, each expert's draws placed
#          around the expert's proposal and weighted from the normal densities
#          (also against those of prepare_likelihood()), the probabilities and
#          scores of each draw from the utilities. The effective draws and the
#          log-likelihood; for the experts the check left out, their
#          likelihood simulated again, each half of the new draws placed on its
#          own: the moves, the shares and the change of the log-likelihood.
#          (4) The check file: (a) as the run's files stand, every section
#          shown; section 7's table of importance sampling per arm, from the
#          fits; section 22's head line of each arm with both kinds of draws,
#          its tables of the plain maxima, the proposals and the effective
#          draws, a verdict, and the second start's line as
#          second_start_line() gives it; (b) on a copy, arm nofw's replicates
#          of a run on the plain draws, left out with the reason and the
#          verdict not taken, arm fw's without the plain draws recorded, its
#          second start planted as not converged, and restarts, an error and
#          modes off planted, which must print; (d) on a copy, fewer than
#          MIN_N experts planted behind the effective draws of a fit of arm
#          fw: sections 7 and 22 stop and print no median; (c) second_start_line()
#          on every other case: none recorded, an error, a maximum above the
#          reported one, one below, one at the reported log-likelihood
#          elsewhere, and one that returns, each with its verdict and numbers.
################################################################################
# Run from the project root, in a session with CLAUDECODE=1 and the variables
# of the synthetic final run with importance sampling, after it (about 15
# minutes):
#   Rscript R_paper/tests/test_final_check.R

source(file.path("R_paper", "setup.R"))
if (!USE_SYNTHETIC_DATA) {
  stop("R_paper/tests/test_final_check.R runs on synthetic data only")
}
if (!IMPORTANCE_FINAL) {
  stop("Set EES_FINAL_DRAWS, EES_IMPORTANCE = 1 and EES_PLAIN_DRAWS as in the synthetic ",
       "final run with importance sampling: the test reads its files")
}
for (arm_name in ARMS) {
  replicates_file <- file.path(MODELS_DIR, arm_name, "replicates.rds")
  if (!file.exists(replicates_file) || !isTRUE(readRDS(replicates_file)$final_importance)) {
    stop("Arm ", arm_name, ": no replicates of the final run with importance sampling (",
         replicates_file, "): run R_paper/run_all.R 03 with its variables first")
  }
}
synthetic_dir <- SECURE_DIR
# The tables computed here are printed at the check file's width, which it
# sets only while it writes
options(width = 250)
failures <- character(0)
check <- function(label, passed) {
  passed <- isTRUE(passed)
  cat(if (passed) "PASS" else "FAIL", "|", label, "\n")
  if (!passed) {
    failures <<- c(failures, label)
  }
}

#' The file names below a copy, as config.R would make them
in_copy <- function(copy_dir, path) {
  file.path(copy_dir, substring(path, nchar(synthetic_dir) + 2))
}

#' The name of the last diagonal element of L of a fit, whose sign the
#' likelihood does not identify
last_diagonal_of <- function(results) {
  last_random <- tail(results$random$name, 1)
  paste0("chol.", last_random, ":", last_random)
}

# 1. replicate_draws() without a shift repeats 06 ---------------------------------
# On a copy of arm nofw's fits, as replicate_draws() writes replicates.rds
# beside them. setup.R takes the copy's folder from EES_SYNTHETIC_DIR; the run's
# folder comes back afterwards, also after an error (finally).
copy_replicate <- file.path(synthetic_dir, "test_final_check_replicate")
unlink(copy_replicate, recursive = TRUE)
dir.create(in_copy(copy_replicate, MODELS_DIR), recursive = TRUE)
# file.copy(recursive = TRUE): the folder with everything in it
file.copy(file.path(MODELS_DIR, "nofw"), in_copy(copy_replicate, MODELS_DIR), recursive = TRUE)
reported <- list()
for (fit_name in REPLICATE_FITS) {
  fit_dir <- file.path(MODELS_DIR, "nofw", fit_name)
  reported[[fit_name]] <- list(
    results = readRDS(file.path(fit_dir, "results.rds")),
    results_plain = readRDS(file.path(MODELS_DIR, "nofw", START_FITS_FOLDER, fit_name,
                                      "results.rds")),
    se = readRDS(file.path(fit_dir, "jackknife.rds"))$se,
    fit_info = readRDS(file.path(fit_dir, "model.rds"))$fit_info
  )
}
primes_nofw <- HALTON_PRIMES[seq_len(nrow(reported$main$results$random))]
zero_nofw <- matrix(0, 1, length(primes_nofw), dimnames = list(NULL, primes_nofw))
cat("\n1. replicate_draws() without a shift, arm nofw:\n")
Sys.setenv(EES_SYNTHETIC_DIR = copy_replicate)
replicates_zero <- tryCatch({
  source(file.path("R_paper", "setup.R"))
  stopifnot(startsWith(MODELS_DIR, copy_replicate))
  replicate_draws("nofw", shifts = zero_nofw, n_workers = 1, force = TRUE)
}, finally = {
  Sys.setenv(EES_SYNTHETIC_DIR = synthetic_dir)
  source(file.path("R_paper", "setup.R"))
})
check(paste0("(1) the replicate is written in the copy, not beside the run's fits, with ",
             replicates_zero$n_draws, " draws per expert with importance sampling and ",
             replicates_zero$n_draws_plain, " for the plain maxima"),
      file.exists(file.path(in_copy(copy_replicate, MODELS_DIR), "nofw", "replicates.rds")) &&
        isTRUE(replicates_zero$final_importance) && replicates_zero$n_replicates == 1 &&
        replicates_zero$n_draws == N_DRAWS_FINAL &&
        identical(as.numeric(replicates_zero$n_draws_plain), as.numeric(N_DRAWS_PLAIN)) &&
        identical(unname(replicates_zero$shifts[1, ]), rep(0, length(primes_nofw))))
# Per fit: the plain maximum against the fit on the plain draws, the proposals
# against 06's, the maximum with importance sampling against the reported one,
# its start and its effective draws against 06's
plain_start_gap <- c()
plain_end_gap <- c()
plain_ok <- c()
proposals_same <- c()
ratio_gap <- c()
maximum_gap <- c()
coefficient_gap <- c()
maximum_ok <- c()
start_same <- c()
effective_same <- c()
for (fit_name in REPLICATE_FITS) {
  reported_fit <- reported[[fit_name]]
  info <- reported_fit$fit_info$importance
  log_likelihood_plain <- reported_fit$results_plain$fit$log_likelihood
  # Base R's subsetting, so that no column of the tables masks a name here
  plain_row <- replicates_zero$plain_maxima[replicates_zero$plain_maxima$fit == fit_name, ]
  plain_start_gap[fit_name] <- abs(plain_row$log_likelihood_start - log_likelihood_plain)
  plain_end_gap[fit_name] <- abs(plain_row$log_likelihood - log_likelihood_plain)
  plain_ok[fit_name] <- nrow(plain_row) == 1 && isTRUE(plain_row$converged) &&
    is.na(plain_row$error)
  proposal_row <- replicates_zero$proposals[replicates_zero$proposals$fit == fit_name, ]
  ratio_gap[fit_name] <- abs(proposal_row$last_ratio - info$last_ratio)
  proposals_same[fit_name] <- nrow(proposal_row) == 1 &&
    identical(proposal_row$built_at, info$built_at) &&
    identical(proposal_row$mirror, info$mirror_last) &&
    identical(as.numeric(proposal_row$modes_off), as.numeric(info$modes_off)) &&
    identical(as.numeric(proposal_row$median_newton_steps), as.numeric(info$median_newton_steps))
  maximum_row <- replicates_zero$maxima[replicates_zero$maxima$fit == fit_name, ]
  maximum_gap[fit_name] <- abs(maximum_row$log_likelihood -
                                 reported_fit$results$fit$log_likelihood)
  maximum_ok[fit_name] <- nrow(maximum_row) == 1 && isTRUE(maximum_row$converged) &&
    is.na(maximum_row$error)
  theta_reported <- reported_fit$results$coefficients
  theta_replicate <- replicates_zero$thetas[[fit_name]][2, names(theta_reported)]
  gap <- abs(theta_replicate - theta_reported)
  last_diagonal <- last_diagonal_of(reported_fit$results)
  gap[[last_diagonal]] <- abs(abs(theta_replicate[[last_diagonal]]) -
                                abs(theta_reported[[last_diagonal]]))
  se_fit <- reported_fit$se$se_jackknife[match(names(theta_reported),
                                               reported_fit$se$parameter)]
  coefficient_gap[fit_name] <- max(gap / se_fit)
  # refine_draws() records "the maximum on <n> plain draws" where it started
  # from the fit's plain maximum, and "<nested fit>, on <n> draws" where from
  # the nested fit's maximum
  expected_start <- "its maximum on the plain draws of the set"
  if (!startsWith(reported_fit$fit_info$start_from, "the maximum on")) {
    expected_start <- paste0("the maximum of ", reported_fit$fit_info$nested, " on the set")
  }
  start_same[fit_name] <- identical(maximum_row$start_from, expected_start)
  effective_row <- replicates_zero$effective[replicates_zero$effective$fit == fit_name &
                                               replicates_zero$effective$replicate == 1, ]
  effective_same[fit_name] <- nrow(effective_row) == 1 &&
    abs(effective_row$median - info$effective[["median"]]) < 1e-3 * info$effective[["median"]] &&
    abs(effective_row$p10 - info$effective[["p10"]]) < 1e-3 * info$effective[["p10"]] &&
    effective_row$below_100 == info$effective[["below_100"]] &&
    effective_row$below_500 == info$effective[["below_500"]]
}
check(paste0("(1) each fit's plain maximum starts at the fit on the plain draws 06 started ",
             "from (largest gap of the log-likelihood ", format(max(plain_start_gap), digits = 2),
             ") and stays there (", format(max(plain_end_gap), digits = 2), "), converged"),
      max(plain_start_gap) < 1e-6 && max(plain_end_gap) < 1e-5 && all(plain_ok))
check(paste0("(1) the proposals are 06's: where built, the mirror, the modes off, the median ",
             "Newton steps, and the last diagonal element of L in standard errors (largest gap ",
             format(max(ratio_gap), digits = 2), ")"),
      all(proposals_same) && max(ratio_gap) < 1e-3)
check(paste0("(1) each maximum with importance sampling is the reported one: log-likelihood ",
             "within ", format(max(maximum_gap), digits = 2), ", coefficients within ",
             format(max(coefficient_gap), digits = 2), " jackknife standard errors, converged"),
      max(maximum_gap) < 1e-5 && max(coefficient_gap) < 0.01 && all(maximum_ok))
check(paste0("(1) each maximum with importance sampling starts where 06 started it (",
             paste(names(start_same), replicates_zero$maxima$start_from[
               match(names(start_same), replicates_zero$maxima$fit)], sep = ": ",
               collapse = "; "), ")"),
      all(start_same))
check("(1) the experts' effective draws at each maximum are those 06 recorded",
      all(effective_same))

# (1b) The fits 06 copied rather than estimated keep the state of the code of
# their source (file.copy(copy.date = TRUE); r-reviewer, 2026-12-08): in
# models/<arm>/plain/ from the run on the plain draws, in models/<arm>/mlogit/
# from that run's mlogit/. A fit is taken as copied where its model.rds has
# the date of its source; at least one per folder and arm must be
copied <- 0
same_state <- TRUE
for (arm_name in ARMS) {
  folders <- list(c(file.path(MODELS_DIR, arm_name, START_FITS_FOLDER),
                    file.path(START_MODELS_DIR, arm_name)),
                  c(file.path(MODELS_DIR, arm_name, "mlogit"),
                    file.path(START_MODELS_DIR, arm_name, "mlogit")))
  for (folder in folders) {
    copied_here <- 0
    for (fit_dir in list.dirs(folder[1], recursive = FALSE)) {
      source_dir <- file.path(folder[2], basename(fit_dir))
      if (!file.exists(file.path(source_dir, "model.rds")) ||
          !file.exists(file.path(fit_dir, "model.rds"))) {
        next
      }
      date_gap <- abs(as.numeric(difftime(file.mtime(file.path(fit_dir, "model.rds")),
                                          file.mtime(file.path(source_dir, "model.rds")),
                                          units = "secs")))
      if (date_gap > 2) {
        next
      }
      copied_here <- copied_here + 1
      source_state <- file.path(source_dir, "code_state.rds")
      copy_state <- file.path(fit_dir, "code_state.rds")
      same_state <- same_state && file.exists(source_state) == file.exists(copy_state) &&
        (!file.exists(source_state) ||
           identical(readRDS(copy_state), readRDS(source_state)))
    }
    same_state <- same_state && copied_here > 0
    copied <- copied + copied_here
  }
}
check(paste0("(1b) the ", copied, " fits 06 copied into plain/ and mlogit/ keep the date and ",
             "the state of the code of their source"),
      same_state && copied > 0)

# 2. likelihood_noise() with shifts of 0 -------------------------------------------
# The two fits of the test of year x demand in arm nofw, which share the
# proposals of Model 2 (decisions 29.6 (b) (iii))
cat("\n2. likelihood_noise() with shifts of 0, arm nofw:\n")
noise_fits <- c("main_without_yd", "main")
noise_models <- list()
noise_results <- list()
for (fit_name in noise_fits) {
  noise_models[[fit_name]] <- readRDS(file.path(MODELS_DIR, "nofw", fit_name, "model.rds"))
  noise_results[[fit_name]] <- readRDS(file.path(MODELS_DIR, "nofw", fit_name, "results.rds"))
}
noise_values <- likelihood_noise(noise_models, noise_results, n_workers = 1,
                                 shifts = zero_nofw)
noise_gap <- c()
for (fit_name in noise_fits) {
  noise_gap[fit_name] <- abs(noise_values[1, fit_name] -
                               noise_results[[fit_name]]$fit$log_likelihood)
}
check(paste0("(2) with shifts of 0, the fresh draws moved to the proposals and weighted give ",
             "each fit its log-likelihood (largest gap ", format(max(noise_gap), digits = 2), ")"),
      max(noise_gap) < 1e-6 && !is.null(noise_models$main$importance) &&
        identical(noise_models$main_without_yd$importance, noise_models$main$importance))
rm(noise_models)

# 3. Parts 3 and 4 of section 14c by hand, arm fw's Model 2 ------------------------
cat("\n3. thin_element_diagnostic(), parts 3 and 4, by hand, arm fw:\n")
est_fw <- file.path(MODELS_DIR, "fw")
thin <- readRDS(file.path(est_fw, THIN_CHECK$fit, "thin_check.rds"))
answers <- readRDS(file.path(CLEAN_DATA_DIR, "answers.rds"))
diagnostic <- thin_element_diagnostic(est_fw, thin$name, thin,
                                      answers %>% filter(arm == "fw"))
model_fw <- readRDS(file.path(est_fw, thin$name, "model.rds"))
results_fw <- readRDS(file.path(est_fw, thin$name, "results.rds"))
prepared <- prepare_likelihood(model_fw)
importance <- model_fw$importance
halton_of_fit <- eval(model_fw$call$halton)
rm(model_fw)
theta <- results_fw$coefficients
element <- thin$element
R_fit <- prepared$n_draws
N <- prepared$n_experts
K <- prepared$K_r
J <- prepared$n_alternatives
left_out <- readRDS(file.path(est_fw, thin$name, thin$moves_file))$experts
moves_check <- readRDS(file.path(est_fw, thin$name, "jackknife_moves.rds"))
m_check <- moves_check$moves[, element]
top_experts <- moves_check$experts[order(abs(m_check), decreasing = TRUE)[seq_len(20)]]
rows_left <- match(left_out, prepared$experts)
rows_top <- match(top_experts, prepared$experts)

# The Halton draws written out: with halton = NA, mlogit gives random
# coefficient k the sequence of the k-th prime, drops its first 100 points and
# gives the expert in row n the next R, from point 100 + (n - 1) R on, counted
# from 0, through qnorm(). Point t of the sequence of a prime p is the radical
# inverse of t, its digits in base p mirrored at the point.
radical_inverse <- function(t, p) {
  value <- numeric(length(t))
  for (digit in seq_len(ceiling(log(max(t) + 1, base = p)) + 1)) {
    value <- value + (t %% p) / p^digit
    t <- t %/% p
  }
  value
}
halton_primes_written <- c(2, 3, 5, 7, 11, 13, 17, 19, 23, 29)
halton_by_hand <- function(first, count) {
  z <- matrix(0, count, K)
  for (k in seq_len(K)) {
    z[, k] <- qnorm(radical_inverse(first + seq_len(count) - 1, halton_primes_written[k]))
  }
  z
}

#' Draws e (draws x random coefficients) of the expert in row n placed around
#' the expert's proposal and weighted, written out: of the draws, the first
#' round((1 - share_prior) x draws) moved to m + C e, with the mirror the
#' second half of these mirrored in the last coordinate, the rest kept; each
#' weight 1 over the mixture's density over the model's, share_first N(z; m,
#' V) / phi(z) + share_mirror N(S z; m, V) / phi(z) + share_prior, with V = C
#' C' and S the mirror, from the normal densities: log N(x; m, V) / phi(x) =
#' -log det C - (x - m)' V^-1 (x - m) / 2 + x'x / 2
place_by_hand <- function(e, n) {
  n_e <- nrow(e)
  m <- importance$mode[n, ]
  C <- importance$chol[, , n]
  n_normal <- round((1 - importance$share_prior) * n_e)
  n_first <- n_normal
  if (isTRUE(importance$mirror_last)) {
    n_first <- ceiling(n_normal / 2)
  }
  z <- e
  if (n_normal > 0) {
    # sweep(x, 2, m, "+"): adds m to each row
    z[seq_len(n_normal), ] <- sweep(e[seq_len(n_normal), , drop = FALSE] %*% t(C), 2, m, "+")
    if (n_first < n_normal) {
      mirrored <- (n_first + 1):n_normal
      z[mirrored, K] <- -z[mirrored, K]
    }
  }
  log_ratio <- function(x) {
    # forwardsolve(C, b): u with C u = b, C lower triangular; t(x) - m takes m
    # from each column, one draw per column
    u <- forwardsolve(C, t(x) - m)
    -sum(log(diag(C))) - colSums(u^2) / 2 + rowSums(x^2) / 2
  }
  mixture <- (n_first / n_e) * exp(log_ratio(z)) + (n_e - n_normal) / n_e
  if (n_first < n_normal) {
    z_mirror <- z
    z_mirror[, K] <- -z[, K]
    mixture <- mixture + ((n_normal - n_first) / n_e) * exp(log_ratio(z_mirror))
  }
  list(z = z, w = 1 / mixture)
}

# Every expert's draws of the fit, written out and placed by hand, against those
# of prepare_likelihood()
raw_draws <- list()
for (k in seq_len(K)) {
  raw_draws[[k]] <- t(matrix(qnorm(radical_inverse(100 + seq_len(N * R_fit) - 1,
                                                   halton_primes_written[k])),
                             R_fit, N))
}
Z_hand <- list()
for (k in seq_len(K)) {
  Z_hand[[k]] <- matrix(0, N, R_fit)
}
W_hand <- matrix(0, N, R_fit)
for (n in seq_len(N)) {
  e <- matrix(0, R_fit, K)
  for (k in seq_len(K)) {
    e[, k] <- raw_draws[[k]][n, ]
  }
  placed <- place_by_hand(e, n)
  for (k in seq_len(K)) {
    Z_hand[[k]][n, ] <- placed$z[, k]
  }
  W_hand[n, ] <- placed$w
}
draw_gap <- 0
for (k in seq_len(K)) {
  draw_gap <- max(draw_gap, abs(Z_hand[[k]] - prepared$Z[[k]]))
}
weight_gap <- max(abs(W_hand - prepared$weights))
check(paste0("(3) the fit's draws placed by hand around each expert's proposal and weighted ",
             "are prepare_likelihood()'s (largest gaps ", format(draw_gap, digits = 2), " and ",
             format(weight_gap, digits = 2), "; the mirror ",
             if (isTRUE(importance$mirror_last)) "taken" else "not taken", ")"),
      is.na(halton_of_fit) && !is.null(importance) && draw_gap < 1e-10 && weight_gap < 1e-9)
rm(raw_draws)

# Part 3 by hand: the log of the probability of each expert's answers at each
# draw, the sum over their decisions of the utility of the option chosen less
# the log of the sum of exp() of the utilities; the utility the mean utility
# plus, for each random constant k of an option, the expert's value of it times
# (L z)_k at the draw. With the draw's weight, the log of the weight times the
# probability.
L <- matrix(0, K, K)
L[cbind(prepared$cholesky_i, prepared$cholesky_j)] <- theta[prepared$cholesky_names]
mean_utility <- as.vector(prepared$X_long %*% theta[prepared$beta_names])
log_p <- matrix(0, N, R_fit)
for (d in seq_len(prepared$n_decisions)) {
  n <- prepared$expert_idx[d]
  utility <- matrix(mean_utility[(d - 1) * J + seq_len(J)], J, R_fit)
  for (k in seq_len(K)) {
    constant <- rep(0, R_fit)
    for (j in seq_len(k)) {
      constant <- constant + L[k, j] * Z_hand[[j]][n, ]
    }
    option_k <- prepared$random_alternative[k]
    utility[option_k, ] <- utility[option_k, ] + prepared$random_value[n, k] * constant
  }
  log_p[n, ] <- log_p[n, ] + utility[prepared$chosen[d], ] - log(colSums(exp(utility)))
}
log_pw <- log_p + log(W_hand)
largest_here <- apply(log_pw, 1, max)
log_likelihood_each <- largest_here + log(rowMeans(exp(log_pw - largest_here)))
weights_here <- exp(log_pw - largest_here)
weights_here <- weights_here / rowSums(weights_here)
effective_here <- 1 / rowSums(weights_here^2)
half_here <- c()
for (n in seq_len(N)) {
  sorted <- sort(weights_here[n, ], decreasing = TRUE)
  half_here[n] <- min(which(cumsum(sorted) >= 0.5))
}
draws_3 <- diagnostic$draws
expert_rows <- draws_3$statistic == "expert"
arm_median <- draws_3$group == "the arm" & draws_3$statistic == "median"
arm_p10 <- draws_3$group == "the arm" & draws_3$statistic == "10th percentile"
top_median <- draws_3$statistic == "median" & draws_3$experts == 20
check(paste0("(3) part 3: the log-likelihood with the weights (", round(sum(log_likelihood_each), 3),
             "), the effective draws and the fewest draws that carry half the likelihood of the ",
             length(left_out), " experts left out, of the 20 and of the arm, as computed by hand"),
      abs(sum(log_likelihood_each) - results_fw$fit$log_likelihood) < 1e-6 &&
        abs(diagnostic$log_likelihood[["draws"]] - sum(log_likelihood_each)) < 1e-6 &&
        diagnostic$n_draws == R_fit && sum(expert_rows) == length(left_out) &&
        isTRUE(all.equal(draws_3$effective_draws[expert_rows], effective_here[rows_left],
                         tolerance = 1e-8)) &&
        identical(as.numeric(draws_3$draws_half[expert_rows]), as.numeric(half_here[rows_left])) &&
        isTRUE(all.equal(draws_3$effective_draws[top_median], median(effective_here[rows_top]),
                         tolerance = 1e-8)) &&
        isTRUE(all.equal(draws_3$effective_draws[arm_median], median(effective_here),
                         tolerance = 1e-8)) &&
        isTRUE(all.equal(draws_3$effective_draws[arm_p10],
                         unname(quantile(effective_here, 0.1)), tolerance = 1e-8)))

# Part 4 by hand: the new draws are the N_DRAWS_REDRAW points after those of
# the last expert, each half placed around the expert's proposal on its own.
# The log-likelihood of the expert in row n and its score at theta, on the
# draws z with the weights w: at each draw, the log of the probability of the
# expert's answers and its derivatives (for a coefficient of the mean utility,
# summed over the decisions, its value at the option chosen less its mean under
# the probabilities; for an element L[k, i], the expert's value of random
# constant k times draw i times 1 where the option of k was chosen less its
# probability); the score weights the draws by their weight times their
# probability, over the sum over the draws.
new_by_hand <- halton_by_hand(100 + N * R_fit, N_DRAWS_REDRAW)
expert_by_hand <- function(n, z, w) {
  n_z <- nrow(z)
  # (L z)_k at each draw: draws x random coefficients
  constants <- z %*% t(L)
  log_p_n <- rep(0, n_z)
  gradient <- matrix(0, length(theta), n_z,
                     dimnames = list(c(prepared$beta_names, prepared$cholesky_names), NULL))
  for (d in which(prepared$expert_idx == n)) {
    rows_d <- (d - 1) * J + seq_len(J)
    x_d <- prepared$X_long[rows_d, , drop = FALSE]
    utility <- matrix(mean_utility[rows_d], J, n_z)
    for (k in seq_len(K)) {
      option_k <- prepared$random_alternative[k]
      utility[option_k, ] <- utility[option_k, ] + prepared$random_value[n, k] * constants[, k]
    }
    probability <- exp(utility) / matrix(colSums(exp(utility)), J, n_z, byrow = TRUE)
    chosen_d <- prepared$chosen[d]
    log_p_n <- log_p_n + log(probability[chosen_d, ])
    gradient[prepared$beta_names, ] <- gradient[prepared$beta_names, ] +
      x_d[chosen_d, ] - t(x_d) %*% probability
    for (e_index in seq_along(prepared$cholesky_names)) {
      option_k <- prepared$random_alternative[prepared$cholesky_i[e_index]]
      gradient[prepared$cholesky_names[e_index], ] <-
        gradient[prepared$cholesky_names[e_index], ] +
        prepared$random_value[n, prepared$cholesky_i[e_index]] *
        z[, prepared$cholesky_j[e_index]] * ((chosen_d == option_k) - probability[option_k, ])
    }
  }
  log_pw_n <- log_p_n + log(w)
  largest_n <- max(log_pw_n)
  scaled_n <- exp(log_pw_n - largest_n)
  list(log_likelihood = largest_n + log(mean(scaled_n)),
       score = as.vector(gradient[names(theta), ] %*% (scaled_n / sum(scaled_n))))
}
# The moves of the check's fit with the maxima, of the element and of the
# variance of the taste of its row, the sum of the squares of the row's
# elements of L; each in its jackknife standard error from these moves. The new
# draws move the estimate with all experts by one Newton step with the
# information of all experts, and leave the estimate without the expert as it
# is.
i_of_row <- prepared$cholesky_i[prepared$cholesky_names == element]
row_elements <- prepared$cholesky_names[prepared$cholesky_i == i_of_row]
variance_of <- function(theta_at) {
  sum(theta_at[row_elements]^2)
}
final_moves <- moves_check$moves
G_check <- nrow(final_moves)
moves_by_quantity <- list(element = final_moves[, element], variance = rep(NA_real_, G_check))
for (g in seq_len(G_check)) {
  moves_by_quantity$variance[g] <- variance_of(theta + final_moves[g, ]) - variance_of(theta)
}
information_inverse <- results_fw$inverse_hessian[names(theta), names(theta)]
n_half <- N_DRAWS_REDRAW / 2
expected_4 <- tibble()
same_as_part_3 <- TRUE
for (position in seq_along(left_out)) {
  n <- rows_left[position]
  row_of_moves <- match(left_out[position], moves_check$experts)
  move_k <- final_moves[row_of_moves, ]
  fit_z <- matrix(0, R_fit, K)
  for (k in seq_len(K)) {
    fit_z[, k] <- Z_hand[[k]][n, ]
  }
  at_fit <- expert_by_hand(n, fit_z, W_hand[n, ])
  same_as_part_3 <- same_as_part_3 && abs(at_fit$log_likelihood - log_likelihood_each[n]) < 1e-8
  first_half <- place_by_hand(new_by_hand[seq_len(n_half), , drop = FALSE], n)
  second_half <- place_by_hand(new_by_hand[n_half + seq_len(n_half), , drop = FALSE], n)
  draw_sets <- list(
    new = list(z = rbind(first_half$z, second_half$z), w = c(first_half$w, second_half$w)),
    first_half = first_half,
    second_half = second_half
  )
  new_moves <- list()
  for (set_name in names(draw_sets)) {
    at_set <- expert_by_hand(n, draw_sets[[set_name]]$z, draw_sets[[set_name]]$w)
    if (set_name == "new") {
      change_by_hand <- at_set$log_likelihood - at_fit$log_likelihood
    }
    delta <- as.vector(information_inverse %*% (at_set$score - at_fit$score))
    names(delta) <- names(theta)
    new_moves[[set_name]] <- c(
      element = move_k[[element]] - delta[[element]],
      variance = variance_of(theta + move_k) - variance_of(theta + delta)
    )
  }
  for (quantity in c("element", "variance")) {
    m_all <- moves_by_quantity[[quantity]]
    se_quantity <- sqrt((G_check - 1) / G_check * sum(m_all^2))
    m_fit <- m_all[[row_of_moves]]
    expected_4 <- bind_rows(expected_4, tibble(
      expert = position, quantity = quantity,
      move_fit = m_fit / se_quantity,
      move_new = new_moves$new[[quantity]] / se_quantity,
      first_half = new_moves$first_half[[quantity]] / se_quantity,
      second_half = new_moves$second_half[[quantity]] / se_quantity,
      share_fit = m_fit^2 / sum(m_all^2),
      log_likelihood_change = change_by_hand
    ))
  }
}
returned_4 <- diagnostic$redraws %>%
  select(expert, quantity, move_fit, move_new, first_half, second_half, share_fit,
         log_likelihood_change)
gap_4 <- c()
for (column in setdiff(names(expected_4), c("expert", "quantity"))) {
  gap_4[column] <- max(abs(returned_4[[column]] - expected_4[[column]]))
}
check(paste0("(3) part 4: the moves, the shares and the change of the log-likelihood of the ",
             length(left_out), " experts left out, their likelihood simulated again on ",
             format(N_DRAWS_REDRAW, big.mark = ","), " new draws, each half placed around the ",
             "expert's proposal on its own, as computed by hand (largest gap ",
             format(max(gap_4), digits = 2), ")"),
      same_as_part_3 && diagnostic$n_new_draws == N_DRAWS_REDRAW &&
        nrow(returned_4) == nrow(expected_4) &&
        identical(returned_4$expert, expected_4$expert) &&
        identical(returned_4$quantity, expected_4$quantity) && max(gap_4) < 1e-6)
rm(prepared, Z_hand, W_hand, log_p, log_pw, weights_here, new_by_hand)
invisible(gc())

# 4. The check file -----------------------------------------------------------------
#' A copy of the run's files, paper/ of the synthetic folder, in copy_dir (as in
#' test_pilot_check.R)
copy_run <- function(copy_dir) {
  unlink(copy_dir, recursive = TRUE)
  dir.create(copy_dir, recursive = TRUE)
  file.copy(file.path(synthetic_dir, "paper"), copy_dir, recursive = TRUE)
  copy_dir
}

#' The check file run on a copy; the folders of the synthetic run come back
#' afterwards, as check_results.R sources setup.R with the copy's folder
#' (EES_SYNTHETIC_DIR). Returns the lines of the check file and the check
#' script's environment, for its helpers.
run_check_file <- function(copy_dir) {
  Sys.setenv(EES_SYNTHETIC_DIR = copy_dir)
  check_env <- new.env()
  tryCatch({
    source(file.path("R_paper", "check_results.R"), encoding = "UTF-8", local = check_env)
    check_file <- CHECK_FILE
  }, finally = {
    Sys.setenv(EES_SYNTHETIC_DIR = synthetic_dir)
    source(file.path("R_paper", "setup.R"))
  })
  stopifnot(startsWith(check_file, copy_dir))
  list(printed = readLines(check_file, encoding = "UTF-8"), env = check_env)
}

#' The lines of every section with the number given, from each heading to the
#' next heading, in the order of the file (a section per arm: fw, then nofw)
section_blocks <- function(printed, number) {
  headings <- which(str_detect(printed, paste0("^-- ", number, "\\. ")))
  ends <- which(str_detect(printed, "^-- |^=+ "))
  blocks <- list()
  for (heading in headings) {
    end <- ends[ends > heading][1]
    if (is.na(end)) {
      end <- length(printed) + 1
    }
    blocks[[length(blocks) + 1]] <- printed[seq(heading + 1, end - 1)]
  }
  blocks
}

#' Whether the lines of a printed table appear in `lines`, one after another
table_found <- function(lines, table_lines) {
  first <- which(lines == table_lines[1])
  for (position in first) {
    rows <- position + seq_along(table_lines) - 1
    if (max(rows) <= length(lines) && identical(lines[rows], table_lines)) {
      return(TRUE)
    }
  }
  FALSE
}

#' Section 7's table of importance sampling of one arm, as the check file must
#' print it, from the fits of a copy: the fits with results, by their number of
#' parameters and name, each with what model.rds records of its proposals
expected_section_7 <- function(copy_dir, arm_name, format_small, print_table) {
  est_dir <- in_copy(copy_dir, file.path(MODELS_DIR, arm_name))
  n_parameters <- c()
  for (model_folder in list.dirs(est_dir, recursive = FALSE)) {
    results_file <- file.path(model_folder, "results.rds")
    if (file.exists(results_file)) {
      n_parameters[basename(model_folder)] <- readRDS(results_file)$fit$n_parameters
    }
  }
  model_names <- names(n_parameters)[order(n_parameters, names(n_parameters))]
  importance_table <- tibble()
  for (model_name in model_names) {
    info <- readRDS(file.path(est_dir, model_name, "model.rds"))$fit_info$importance
    importance_table <- bind_rows(importance_table, tibble(
      fit = model_name, built_at = info$built_at,
      last_ratio = format_small(info$last_ratio, 2), mirror = info$mirror_last,
      modes_off = info$modes_off, newton_steps = info$median_newton_steps,
      effective_median = round(info$effective[["median"]]),
      effective_p10 = round(info$effective[["p10"]]),
      below_100 = info$effective[["below_100"]], below_500 = info$effective[["below_500"]]
    ))
  }
  capture.output(print_table(importance_table))
}

#' Section 22's tables of the final run with importance sampling, as the check
#' file must print them, from the replicates of the arms measured: the plain
#' maxima of each set, the proposals and the experts' effective draws
expected_section_22 <- function(copy_dir, arms_measured, format_small, print_table) {
  plain_rows <- tibble()
  proposal_rows <- tibble()
  effective_rows <- tibble()
  for (arm_name in arms_measured) {
    replicates <- readRDS(in_copy(copy_dir, file.path(MODELS_DIR, arm_name, "replicates.rds")))
    for (fit_name in replicates$fits) {
      plain_fit <- replicates$plain_maxima[replicates$plain_maxima$fit == fit_name, ]
      plain_converged <- plain_fit[plain_fit$converged, ]
      plain_rows <- bind_rows(plain_rows, tibble(
        arm = arm_name, fit = fit_name,
        converged = paste(nrow(plain_converged), "of", nrow(plain_fit)),
        restarts = sum(plain_converged$restarts), gradients = median(plain_converged$iterations),
        minutes = formatC(sum(plain_fit$minutes), format = "f", digits = 1),
        errors = sum(!is.na(plain_fit$error))))
      proposals_fit <- replicates$proposals[replicates$proposals$fit == fit_name, ]
      proposal_rows <- bind_rows(proposal_rows, tibble(
        arm = arm_name, fit = fit_name,
        built_at = paste(unique(proposals_fit$built_at), collapse = ", "),
        sets = nrow(proposals_fit), mirror = sum(proposals_fit$mirror),
        median_last_ratio = format_small(median(proposals_fit$last_ratio), 2),
        largest_modes_off = max(proposals_fit$modes_off)))
      effective_fit <- replicates$effective[replicates$effective$fit == fit_name, ]
      at_reported <- effective_fit[effective_fit$replicate == -1, ]
      at_replicates <- effective_fit[effective_fit$replicate >= 1, ]
      effective_rows <- bind_rows(effective_rows, tibble(
        arm = arm_name, fit = fit_name,
        reported_median = formatC(at_reported$median, format = "f", digits = 0),
        reported_p10 = formatC(at_reported$p10, format = "f", digits = 0),
        reported_below_100 = at_reported$below_100,
        replicates_median = formatC(median(at_replicates$median), format = "f", digits = 0),
        replicates_lowest_p10 = formatC(min(at_replicates$p10), format = "f", digits = 0),
        replicates_most_below_100 = max(at_replicates$below_100)))
    }
  }
  list(plain = capture.output(print_table(plain_rows)),
       proposals = capture.output(print_table(proposal_rows)),
       effective = capture.output(print_table(effective_rows)),
       plain_rows = plain_rows, proposal_rows = proposal_rows)
}

#' The part of an arm's head line in section 22 that says how many replicates
#' on how many draws of each kind
head_part <- function(n_replicates, plain_text) {
  paste0(", ", n_replicates, " replicates on ", format(N_DRAWS_FINAL, big.mark = ","),
         " draws per expert with importance sampling, each repeating 06's procedure from the ",
         "plain maxima of its draws, ", plain_text, " in ")
}

# (a) As the run's files stand ------------------------------------------------------
cat("\n4. The check file:\n")
copy_a <- copy_run(file.path(synthetic_dir, "test_final_check_a"))
run_a <- run_check_file(copy_a)
format_small <- run_a$env$format_small
print_table <- run_a$env$print_table
second_start_line <- run_a$env$second_start_line
failed_sections <- run_a$printed[str_detect(run_a$printed, "could not be shown")]
check(paste0("(4a) every section of the check file is shown",
             if (length(failed_sections) > 0) paste0(" (", paste(failed_sections, collapse = " | "),
                                                    ")") else ""),
      length(failed_sections) == 0)
blocks_7 <- section_blocks(run_a$printed, "7")
for (k in seq_along(ARMS)) {
  expected_7 <- expected_section_7(copy_a, ARMS[k], format_small, print_table)
  check(paste0("(4a) section 7, arm ", ARMS[k], ": the table of importance sampling as computed ",
               "here from the fits"),
        length(blocks_7) == length(ARMS) &&
          paste0("   Importance sampling on ", N_DRAWS_FINAL, " draws per expert, the proposals ",
                 "built at the maxima on ", N_DRAWS_PLAIN, " plain draws:") %in% blocks_7[[k]] &&
          table_found(blocks_7[[k]], expected_7))
}
section_a <- section_blocks(run_a$printed, "22")[[1]]
replicates_fw_a <- readRDS(in_copy(copy_a, file.path(MODELS_DIR, "fw", "replicates.rds")))
for (arm_name in ARMS) {
  head_line <- section_a[startsWith(section_a, paste0("   Arm ", arm_name,
                                                      ": replicates.rds written"))]
  check(paste0("(4a) section 22, arm ", arm_name, ": the head line counts the replicates and ",
               "both kinds of draws"),
        length(head_line) == 1 &&
          str_detect(head_line, fixed(head_part(N_REPLICATES, paste(
            format(N_DRAWS_PLAIN, big.mark = ","), "plain draws per expert, shifted alike")))))
}
expected_a <- expected_section_22(copy_a, ARMS, format_small, print_table)
check("(4a) section 22: the plain maxima of each set as computed here, all converged",
      table_found(section_a, expected_a$plain) &&
        all(expected_a$plain_rows$converged == paste(N_REPLICATES, "of", N_REPLICATES)))
check("(4a) section 22: the proposals of each set as computed here",
      table_found(section_a, expected_a$proposals))
check("(4a) section 22: the experts' effective draws as computed here",
      table_found(section_a, expected_a$effective))
check("(4a) section 22: a verdict, taken",
      sum(str_detect(section_a, paste0("^   The verdict \\(decisions 27\\.5\\.2\\): [0-9]+ of [0-9]+ ",
                                       "rows below 0\\.1 in arm fw and arm nofw; ",
                                       "(STABLE|NOT STABLE)$"))) == 1)
second_a <- second_start_line(replicates_fw_a$second_start)
check(paste0("(4a) section 22: the second start's line as second_start_line() gives it (",
             str_remove(second_a, "^.*; "), ")"),
      !is.null(replicates_fw_a$second_start) && is.na(replicates_fw_a$second_start$error) &&
        second_a %in% section_a)

# (b) Arm nofw's replicates of a run on the plain draws; arm fw's without the
# plain draws recorded, and its second start not converged -----------------------
copy_b <- copy_run(file.path(synthetic_dir, "test_final_check_b"))
replicates_file_b <- in_copy(copy_b, file.path(MODELS_DIR, "nofw", "replicates.rds"))
replicates_b <- readRDS(replicates_file_b)
replicates_b$final_importance <- FALSE
saveRDS(replicates_b, replicates_file_b)
replicates_file_b_fw <- in_copy(copy_b, file.path(MODELS_DIR, "fw", "replicates.rds"))
replicates_b_fw <- readRDS(replicates_file_b_fw)
replicates_b_fw$n_draws_plain <- NULL
replicates_b_fw$second_start$converged <- FALSE
# Counters the run leaves at 0, planted above it, so that a count stuck at 0
# fails (project profile; r-reviewer, 2026-12-08): restarts of BFGS and an
# error among the plain maxima, and experts whose modes were not found well
converged_rows <- which(replicates_b_fw$plain_maxima$converged)
stopifnot(length(converged_rows) >= 2)
replicates_b_fw$plain_maxima$restarts[converged_rows[1]] <- 2
replicates_b_fw$plain_maxima$converged[converged_rows[2]] <- FALSE
replicates_b_fw$plain_maxima$error[converged_rows[2]] <- "a planted error"
replicates_b_fw$proposals$modes_off[1] <- 3
saveRDS(replicates_b_fw, replicates_file_b_fw)
run_b <- run_check_file(copy_b)
section_b <- section_blocks(run_b$printed, "22")[[1]]
check("(4b) arm nofw's replicates of another procedure are left out, with the reason",
      paste0("   Arm nofw: left out, as its replicates.rds is of another procedure than this ",
             "run's: run 11 again") %in% section_b)
head_b <- section_b[startsWith(section_b, "   Arm fw: replicates.rds written")]
check("(4b) arm fw's head line says that the plain draws were not recorded",
      length(head_b) == 1 && str_detect(head_b, fixed(head_part(N_REPLICATES,
                                                                "their draws not recorded"))))
check("(4b) with one arm left out, the verdict is not taken",
      sum(str_detect(section_b, paste0("^   The verdict \\(decisions 27\\.5\\.2\\): [0-9]+ of ",
                                       "[0-9]+ rows below 0\\.1 in arm fw; NOT TAKEN"))) == 1)
second_b <- second_start_line(replicates_b_fw$second_start)
check("(4b) the second start that did not converge says so",
      endsWith(second_b, "; it did not converge") && second_b %in% section_b)
check("(4b) the tables of section 22 hold arm fw only",
      table_found(section_b, expected_section_22(copy_b, "fw", format_small,
                                                 print_table)$proposals) &&
        !any(str_detect(section_b, "^ *nofw +(house|main|facts)")))
expected_b <- expected_section_22(copy_b, "fw", format_small, print_table)
check(paste0("(4b) the planted restarts, error and modes off print in the tables of section ",
             "22 (restarts ", sum(expected_b$plain_rows$restarts), ", errors ",
             sum(expected_b$plain_rows$errors), ", modes off at most ",
             max(expected_b$proposal_rows$largest_modes_off), ")"),
      table_found(section_b, expected_b$plain) && table_found(section_b, expected_b$proposals) &&
        sum(expected_b$plain_rows$restarts) >= 2 && sum(expected_b$plain_rows$errors) == 1 &&
        max(expected_b$proposal_rows$largest_modes_off) >= 3)

# (d) Fewer than MIN_N experts behind the medians and 10th percentiles of the
# effective draws, planted in arm fw's first fit of the check: sections 7 and
# 22 must stop there and print none (project profile, "Confidential data";
# r-reviewer, 2026-12-08)
copy_d <- copy_run(file.path(synthetic_dir, "test_final_check_d"))
replicates_file_d <- in_copy(copy_d, file.path(MODELS_DIR, "fw", "replicates.rds"))
replicates_d <- readRDS(replicates_file_d)
few_fit <- replicates_d$fits[1]
replicates_d$effective$experts[replicates_d$effective$fit == few_fit] <- MIN_N - 1
saveRDS(replicates_d, replicates_file_d)
results_file_d <- in_copy(copy_d, file.path(MODELS_DIR, "fw", few_fit, "results.rds"))
results_d <- readRDS(results_file_d)
results_d$fit$n_experts <- MIN_N - 1
saveRDS(results_d, results_file_d)
run_d <- run_check_file(copy_d)
block_7_d <- section_blocks(run_d$printed, "7")[[1]]
section_d <- section_blocks(run_d$printed, "22")[[1]]
check(paste0("(4d) section 7, arm fw: with ", MIN_N - 1, " experts behind ", few_fit,
             "'s effective draws, the table stops and prints no median"),
      any(str_detect(block_7_d, fixed(paste0(
        "could not be shown: fit ", few_fit, ": a median or a 10th percentile of the ",
        "effective draws would rest on fewer than ", MIN_N, " experts")))) &&
        !any(str_detect(block_7_d, "^   Importance sampling on ")))
check(paste0("(4d) section 22: with ", MIN_N - 1, " experts behind ", few_fit,
             "'s effective draws in arm fw, it stops and prints no median"),
      any(str_detect(section_d, fixed(paste0(
        "could not be shown: arm fw, fit ", few_fit, ": a median or a 10th percentile of ",
        "the effective draws would rest on fewer than ", MIN_N, " experts")))) &&
        !any(str_detect(section_d, "reported_median")))

# (c) second_start_line() on every other case ---------------------------------------
second <- replicates_fw_a$second_start
planted <- function(log_likelihood_gap, largest_gap) {
  case <- second
  case$converged <- TRUE
  case$log_likelihood <- case$log_likelihood_reported + log_likelihood_gap
  case$largest_gap <- largest_gap
  case
}
head_c <- "   The second start (decisions 28.3.2 (b)): "
check("(4c) no second start recorded: \"not recorded\"",
      identical(second_start_line(NULL), paste0(head_c, "not recorded")))
check("(4c) a second start that stopped with an error says so, and nothing else",
      identical(second_start_line(list(element = THIN_CHECK$element, converged = FALSE,
                                       minutes = 1, error = "planted")),
                paste0(head_c, "stopped with an error, which 11's log names")))
line_above <- second_start_line(planted(0.0123, 0.456))
check("(4c) a maximum 0.0123 above the reported log-likelihood: ANOTHER MAXIMUM, ABOVE, with its numbers",
      endsWith(line_above, "; ANOTHER MAXIMUM, ABOVE THE REPORTED ONE") &&
        str_detect(line_above, fixed("its log-likelihood 1.2e-02 from the reported")) &&
        str_detect(line_above, fixed("the largest gap of a coefficient 0.46 jackknife standard errors")))
line_below <- second_start_line(planted(-0.0123, 0.456))
check("(4c) a maximum 0.0123 below: another maximum, below the reported one",
      endsWith(line_below, "; another maximum, below the reported one") &&
        str_detect(line_below, fixed("its log-likelihood -1.2e-02 from the reported")))
line_flat <- second_start_line(planted(1e-4, 0.05))
check("(4c) at the reported log-likelihood but 0.05 standard errors away: about flat",
      endsWith(line_flat, paste("; it ends at the reported log-likelihood but away from the",
                                "reported maximum: the likelihood is about flat between the two")))
line_returns <- second_start_line(planted(-1e-5, 0.001))
check("(4c) within 1e-3 of the log-likelihood and 0.01 standard errors: it returns",
      endsWith(line_returns, "; it returns to the reported maximum") &&
        str_detect(line_returns, fixed(paste0("Model 2 of arm ", THIN_CHECK$arm, " on the run's ",
                                              "draws, from ", THIN_CHECK$element, " moved ",
                                              SECOND_START_SE, " jackknife standard errors ",
                                              "towards 0"))))

# 5. Verdict ------------------------------------------------------------------------
if (length(failures) > 0) {
  stop(length(failures), " check(s) failed:\n", paste(failures, collapse = "\n"))
}
cat("All checks passed\n")
