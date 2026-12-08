################################################################################
# importance_sampling.R — each expert's draws placed where the expert's answers
#                         are likely, and weighted so that the simulated
#                         likelihood estimates the same likelihood
# Inputs : a prepared likelihood (prepare_likelihood()) and the coefficients of
#          the fixed start
# Outputs: none
# Checks : R_paper/tests/test_importance_sampling.R: with every draw from the
#          model's own distribution the likelihood is the plain one exactly; the
#          weights stay at or below 1 / IMPORTANCE_SHARE_PRIOR; the scores are
#          the derivatives of the log-likelihood; on few draws the likelihood
#          lies much nearer the plain one on very many draws than the plain one
#          on as few draws does
################################################################################
# Why (Max, 2026-12-08, decisions of 3 December, 27.5.1 (b)): an expert's
# likelihood is the average, over the expert's possible tastes, of the
# probability of their answers. The plain simulation draws the tastes from the
# whole distribution of the model, z ~ N(0, I) with the tastes L z. For an
# expert whose answers are likely only with an extreme taste, few of those
# draws land where the answers are likely, and the simulated likelihood rests
# on a handful of them (section 14c of the check file, part 3). Importance
# sampling draws each expert's tastes where that expert's answers are likely,
# and weights each draw by how much more often it was drawn than the model
# would draw it, as a survey weights a group it oversampled. So it estimates
# the same likelihood, without bias, with much less simulation error at the
# same number of draws (Train 2009, section 9.2.7; Geweke 1989).
#
# The proposal of expert n (in the coordinates z of the draws, where the model's
# distribution is N(0, I)):
#   - its centre, the mode of the expert's posterior at the fixed start theta_0:
#     the z that maximises  sum_t log p(y_nt | z) - z'z / 2,  the log of the
#     probability of the answers plus the log of the density of z. The function
#     is concave in z (a logit's log-probability is concave in the utilities,
#     which are linear in z, and -z'z / 2 is strictly concave), so the mode is
#     unique, and Newton's method finds it from z = 0;
#   - its spread, the inverse of the curvature there, V_n = A_n^{-1} with
#     A_n = I + B_n' (sum_t diag(p_t) - p_t p_t') B_n, B_n the matrix that maps z
#     to the deviations of the utilities (Laplace's approximation of the
#     posterior);
#   - a share IMPORTANCE_SHARE_PRIOR of the draws from the model's own
#     distribution N(0, I), so that no draw's weight exceeds
#     1 / IMPORTANCE_SHARE_PRIOR (a defensive mixture; Hesterberg 1995): the
#     posterior's tail in a direction where the answers stop mattering is that
#     of N(0, I), which a normal around the mode with a smaller spread would
#     cover too thinly.
# Of an expert's R draws, the first R - R_prior are moved to the normal around
# the mode, z = m_n + C_n e with C_n C_n' = V_n, and the last R_prior are kept as
# they are, z = e, e the draws of the estimation (mlogit's Halton draws, or the
# shifted or new ones of the checks). Each draw's weight is
#   w = phi(z) / ((1 - a) N(z; m_n, V_n) + a phi(z)),   a = R_prior / R,
# the density of the model over that of the mixture, for every draw whichever
# part it came from; with the parts' shares fixed at a and 1 - a, the weighted
# average of the probabilities is an unbiased estimate of the expert's
# likelihood (Veach and Guibas 1995; Owen and Zhou 2000). The first and the last
# draws of an expert are each a stretch of consecutive points of the Halton
# sequences, which keeps them evenly spread; every tenth point would not be,
# for the primes 2 and 5.
#
# The proposals are computed once, at the fixed start (each fit's maximum on
# the plain draws), and the draws and weights stay fixed while the likelihood
# is maximised: the weights do not depend on the coefficients, so the
# likelihood's formula and its scores are those of the plain simulation with
# the moved draws, each draw's probability times its weight
# (simulated_likelihood()). A start away from the maximum costs efficiency,
# not correctness. The proposals travel with the model (model$importance),
# which prepare_likelihood() reads, so the Hessian, the jackknife and its
# checks take them without a change.
#
# The mirror (mirror_last). The likelihood does not change when the last
# diagonal element of L changes its sign: the covariance of the tastes, L L',
# depends on it only through its square, as it is the only element of its
# column. Where that element lies near 0, compared with its standard error,
# the likelihood is flat in it, and its maximum can cross 0. Each expert's
# posterior in the last coordinate of z then turns into its mirror image,
# which proposals built on the other side cover only with the model's own
# share of the draws: the simulated likelihood there is noisy, and the
# maximum can follow the noise across. On the synthetic data, in Model 2 of
# arm nofw, whose last diagonal element lay about a third of a standard error
# from 0, a maximum crossed 0 and its experts' effective draws fell, and
# building the proposals again at each new maximum made it jump from side to
# side (a diagnostic of 2026-12-08, not kept). With the mirror, half of the
# draws around the mode go around its mirror image, the mode with the sign of
# its last coordinate changed (z = S (m_n + C_n e), S that change of sign), so
# that the proposals fit equally well on either side; the weights take both
# halves. Far from 0 the mirrored half is wasted, so the mirror is used only
# where the element lies within IMPORTANCE_MIRROR_RATIO standard errors of 0
# at the fixed start, the standard errors of the jackknife (decisions 29).

# The share of each expert's draws from the model's own distribution
# (decisions 27.5.1 (b))
IMPORTANCE_SHARE_PRIOR <- 0.1
# Within how many standard errors of 0 the last diagonal element of L takes
# the mirror (decisions 29)
IMPORTANCE_MIRROR_RATIO <- 2
# Above this largest element of the gradient at an expert's mode, the check
# file counts the mode as not found well; Newton's method stops far below it
# (step 2 of importance_proposals())
IMPORTANCE_MODE_TOLERANCE <- 1e-4

#' Each expert's proposal for importance sampling, at the coefficients theta
#'
#' @param theta       named vector, as coef(model): the fixed start
#' @param prepared    prepare_likelihood() of the model; its draws are not read
#' @param share_prior the share of each expert's draws from the model's own
#'                    distribution
#' @param se          named vector: the standard errors of the coefficients
#'                    (the jackknife's), which decide the mirror; NULL: no
#'                    mirror
#' @param mirror_last TRUE or FALSE: the mirror forced either way (a test);
#'                    NULL: decided by se (above)
#' @return list: experts (prepared$experts, in its order), theta, share_prior,
#'   last_element (the name of the last diagonal element of L; NA where it is
#'   not a coefficient), last_ratio (its distance from 0 at theta in standard
#'   errors; NA without se), mirror_last, mode (experts x random coefficients,
#'   the mode of each expert's posterior in z), chol (random coefficients x
#'   random coefficients x experts: the lower triangular C_n with C_n C_n' =
#'   V_n), log_det (per expert, the sum of the logs of the diagonal of C_n, half
#'   the log-determinant of V_n), newton_steps (per expert), gradient_at_mode
#'   (per expert, the largest element of the gradient at the mode),
#'   largest_gradient (its largest over the experts)
importance_proposals <- function(theta, prepared, share_prior = IMPORTANCE_SHARE_PRIOR,
                                 se = NULL, mirror_last = NULL) {
  n_experts <- prepared$n_experts
  K_r <- prepared$K_r
  J <- prepared$n_alternatives

  # 0. The mirror: the last diagonal element of L, its distance from 0 in
  # standard errors, and whether it is within IMPORTANCE_MIRROR_RATIO of them.
  # Where that element is not a coefficient (a model that fixes it), there is
  # nothing to mirror.
  last_element <- prepared$cholesky_names[prepared$cholesky_i == K_r &
                                            prepared$cholesky_j == K_r]
  if (length(last_element) != 1) {
    last_element <- NA_character_
  }
  last_ratio <- NA_real_
  if (!is.null(se) && !is.na(last_element)) {
    if (!(last_element %in% names(se))) {
      stop("importance_proposals(): no standard error of ", last_element)
    }
    last_ratio <- unname(abs(theta[last_element]) / se[last_element])
  }
  if (is.null(mirror_last)) {
    mirror_last <- !is.na(last_ratio) && last_ratio < IMPORTANCE_MIRROR_RATIO
  }
  if (mirror_last && is.na(last_element)) {
    stop("importance_proposals(): the mirror is asked for, but the last diagonal element ",
         "of L is not a coefficient")
  }

  # 1. The mean utilities at theta, decisions x alternatives, and L -----------
  # The rows of X_long run decision by decision, each with its alternatives
  # (prepare_likelihood(), step (a)), so byrow = TRUE puts decision d in row d
  mean_long <- as.vector(prepared$X_long %*% theta[prepared$beta_names])
  mean_utility <- matrix(mean_long, prepared$n_decisions, J, byrow = TRUE)
  L <- matrix(0, K_r, K_r)
  L[cbind(prepared$cholesky_i, prepared$cholesky_j)] <- theta[prepared$cholesky_names]

  # 2. Each expert's mode, by Newton's method from z = 0 ----------------------
  mode <- matrix(0, n_experts, K_r)
  chol_factor <- array(0, c(K_r, K_r, n_experts))
  log_det <- numeric(n_experts)
  newton_steps <- integer(n_experts)
  gradient_at_mode <- numeric(n_experts)
  # The log of the posterior at z, up to a constant, and the probabilities of
  # the alternatives (decisions x alternatives). U: the utilities, the mean
  # plus B z in every decision; sweep(m, 2, v, "+") adds v to each row of m.
  # The probabilities are taken from the largest utility of each decision on,
  # so that exp() does not overflow.
  log_posterior <- function(z, V, B, y) {
    U <- sweep(V, 2, as.vector(B %*% z), "+")
    largest <- apply(U, 1, max)
    exp_U <- exp(U - largest)
    total <- rowSums(exp_U)
    list(value = sum(U[cbind(seq_along(y), y)] - largest - log(total)) - sum(z^2) / 2,
         P = exp_U / total)
  }
  for (n in seq_len(n_experts)) {
    decisions <- which(prepared$expert_idx == n)
    V <- mean_utility[decisions, , drop = FALSE]
    y <- prepared$chosen[decisions]
    # B: alternatives x random coefficients, the deviation of each
    # alternative's utility per unit of z; a random constant k adds its value
    # for the expert times row k of L to the row of its alternative
    B <- matrix(0, J, K_r)
    for (k in seq_len(K_r)) {
      j <- prepared$random_alternative[k]
      B[j, ] <- B[j, ] + prepared$random_value[n, k] * L[k, ]
    }
    chosen_matrix <- matrix(0, length(y), J)
    chosen_matrix[cbind(seq_along(y), y)] <- 1
    z <- rep(0, K_r)
    current <- log_posterior(z, V, B, y)
    converged <- FALSE
    for (step in 1:100) {
      # The gradient B' sum_t (1(y_t) - p_t) - z, and the curvature
      # A = I + B' (sum_t diag(p_t) - p_t p_t') B, minus the Hessian
      gradient <- as.vector(t(B) %*% colSums(chosen_matrix - current$P)) - z
      information <- diag(colSums(current$P)) - t(current$P) %*% current$P
      A <- diag(K_r) + t(B) %*% information %*% B
      newton <- solve(A, gradient)
      # Converged where g' A^{-1} g, twice what a full Newton step would still
      # gain, is below 1e-12: the mode is then known to about 1e-6 in z, far
      # closer than a proposal needs (any centre gives an unbiased estimate)
      if (sum(gradient * newton) < 1e-12) {
        converged <- TRUE
        break
      }
      # Newton's step, halved until the posterior rises; the posterior is
      # concave, so a short enough step always does, unless rounding hides
      # the gain, which happens only at the mode
      improved <- FALSE
      for (halving in 0:30) {
        candidate <- z + newton / 2^halving
        trial <- log_posterior(candidate, V, B, y)
        if (trial$value > current$value) {
          improved <- TRUE
          break
        }
      }
      if (!improved) {
        converged <- TRUE
        break
      }
      z <- candidate
      current <- trial
    }
    if (!converged) {
      stop("importance_proposals(): no mode for expert ", n, " after 100 Newton steps ",
           "(largest gradient ", signif(max(abs(gradient)), 3), ")")
    }
    # chol2inv(chol(A)): the inverse of A from its Cholesky factor; t(chol(V)):
    # the lower triangular C with C C' = V
    V_n <- chol2inv(chol(A))
    C_n <- t(chol((V_n + t(V_n)) / 2))
    mode[n, ] <- z
    chol_factor[, , n] <- C_n
    log_det[n] <- sum(log(diag(C_n)))
    newton_steps[n] <- step - 1L
    gradient_at_mode[n] <- max(abs(gradient))
  }

  list(experts = prepared$experts, theta = theta, share_prior = share_prior,
       last_element = last_element, last_ratio = last_ratio, mirror_last = mirror_last,
       mode = mode, chol = chol_factor, log_det = log_det,
       newton_steps = newton_steps, gradient_at_mode = gradient_at_mode,
       largest_gradient = max(gradient_at_mode))
}

#' The draws of importance sampling and their weights, from standard normal
#' draws: of each expert's draws, the first moved to the expert's proposal,
#' z = m_n + C_n e, the last kept as they are, and every draw weighted by the
#' model's density over the mixture's
#'
#' @param Z          list, one matrix per random coefficient, experts x draws:
#'                   standard normal draws, an expert's in a row (step (d) of
#'                   prepare_likelihood(), or shifted or new ones)
#' @param importance importance_proposals()
#' @param rows       the rows of the proposals that Z's rows belong to; NULL:
#'                   all, in their order
#' @param chunk_size draws handled at a time, so that the memory the function
#'                   needs beyond Z stays small on many draws
#' @return list: Z (the draws, the first of each expert moved), weights
#'   (experts x draws)
importance_draws <- function(Z, importance, rows = NULL, chunk_size = 500) {
  if (is.null(rows)) {
    rows <- seq_len(nrow(importance$mode))
  }
  K_r <- length(Z)
  n_rows <- length(rows)
  n_draws <- ncol(Z[[1]])
  if (K_r != ncol(importance$mode) || nrow(Z[[1]]) != n_rows) {
    stop("importance_draws(): the draws are not of the proposals' experts and random ",
         "coefficients")
  }
  # The draws of each part, and the shares the weights use: the shares
  # actually drawn, so that the estimate is unbiased for any number of draws.
  # Of the n_normal draws around the mode, with the mirror the first half stay
  # around it and the second half go around its mirror image (above).
  n_normal <- round((1 - importance$share_prior) * n_draws)
  n_first <- n_normal
  if (isTRUE(importance$mirror_last)) {
    n_first <- ceiling(n_normal / 2)
  }
  share_first <- n_first / n_draws
  share_mirror <- (n_normal - n_first) / n_draws
  share_prior <- (n_draws - n_normal) / n_draws
  # With every draw from the model's own distribution, the draws are the plain
  # ones and every weight is 1
  if (n_normal == 0) {
    return(list(Z = Z, weights = matrix(1, n_rows, n_draws)))
  }
  mode <- importance$mode[rows, , drop = FALSE]
  C <- importance$chol[, , rows, drop = FALSE]
  log_det <- importance$log_det[rows]

  # d(x) = log N(x; m_n, V_n) - log phi(x) at draws x (a list, one matrix per
  # random coefficient, experts x draws): u = C_n^{-1} (x - m_n) by forward
  # substitution, so that (x - m_n)' V_n^{-1} (x - m_n) = u'u, and
  # d = -log_det - u'u / 2 + x'x / 2. C[k, l, ] holds one value per expert,
  # which R recycles down the rows of each column (draw).
  log_ratio <- function(x) {
    d <- matrix(-log_det, n_rows, ncol(x[[1]]))
    u <- vector("list", K_r)
    for (k in seq_len(K_r)) {
      value <- x[[k]] - mode[, k]
      for (l in seq_len(k - 1)) {
        value <- value - C[k, l, ] * u[[l]]
      }
      u[[k]] <- value / C[k, k, ]
      d <- d - u[[k]]^2 / 2 + x[[k]]^2 / 2
    }
    d
  }

  # Chunk by chunk of draws: each draw placed (z = m_n + C_n e around the mode,
  # its mirror image S z for the second half with the mirror, z = e for the
  # model's own share), and weighted by the model's density over the
  # mixture's, w = 1 / (share_first exp(d(z)) + share_mirror exp(d(S z)) +
  # share_prior), as phi(S z) = phi(z). So w is at most 1 / share_prior, and 0
  # where an exp() is infinite.
  weights <- matrix(1, n_rows, n_draws)
  chunk_starts <- seq(1, n_draws, by = chunk_size)
  for (chunk_start in chunk_starts) {
    draws <- chunk_start:min(chunk_start + chunk_size - 1, n_draws)
    z <- vector("list", K_r)
    for (k in seq_len(K_r)) {
      z[[k]] <- Z[[k]][, draws, drop = FALSE]
    }
    around_mode <- which(draws <= n_normal)
    if (length(around_mode) > 0) {
      e <- z
      for (k in seq_len(K_r)) {
        value <- matrix(mode[, k], n_rows, length(around_mode))
        for (l in seq_len(k)) {
          value <- value + C[k, l, ] * e[[l]][, around_mode, drop = FALSE]
        }
        z[[k]][, around_mode] <- value
      }
      mirrored <- which(draws > n_first & draws <= n_normal)
      if (length(mirrored) > 0) {
        z[[K_r]][, mirrored] <- -z[[K_r]][, mirrored]
      }
    }
    exp_terms <- share_first * exp(log_ratio(z))
    if (share_mirror > 0) {
      z_mirror <- z
      z_mirror[[K_r]] <- -z[[K_r]]
      exp_terms <- exp_terms + share_mirror * exp(log_ratio(z_mirror))
    }
    weights[, draws] <- 1 / (exp_terms + share_prior)
    for (k in seq_len(K_r)) {
      Z[[k]][, draws] <- z[[k]]
    }
  }
  list(Z = Z, weights = weights)
}
