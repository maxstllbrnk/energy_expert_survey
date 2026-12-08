################################################################################
# simulated_likelihood.R — mlogit's simulated log-likelihood and its scores, fast
# Inputs : a fitted mixed logit (mlogit), whose constants are the only random
#          coefficients
# Outputs: none
# Checks : R_paper/tests/test_likelihood_chunks.R compares it with mlogit, with
#          the draws in chunks; post_estimation() compares it with mlogit for
#          every model
################################################################################
# A changed copy of R/functions/simulated_likelihood.R since 2026-12-07: it adds
# up the draws in chunks, so that 5,000 draws fit in memory (decisions of
# 3 December, 26.5). Since 2026-12-08 it also takes importance sampling
# (decisions 27.5.1 (b); functions/importance_sampling.R): where the model
# carries proposals (model$importance), prepare_likelihood() moves each
# expert's draws to them and keeps each draw's weight, and
# simulated_likelihood() multiplies each draw's probability by its weight;
# and it returns each expert's effective number of draws. And since then it
# makes mlogit's Halton draws itself, the same numbers in less memory
# (mlogit_draws(), halton_points(); decisions 33). Everything else is as in
# December.
# The model (Train 2009, chapters 6 and 10). Expert n, technology j, vignette t:
#
#   U_njt = x_njt' beta + (L z_n)_j + e_njt
#
# x_njt' beta is the mean utility, the same for all draws. a_n = L z_n are the
# expert's deviations from the mean constants, with z_n ~ N(0, I), so that the
# constants have the covariance matrix L L'. The probability of expert n's choices,
# simulated over R Halton draws z_nr, the same draws as in the estimation:
#
#   P_n = 1/R sum_r prod_t p_nrt,   p_nrt = exp(V_nrjt) / sum_k exp(V_nrkt)
#
# Each row of the score of an expert is d log P_n / d theta. With the weight of draw
# r, w_nr = prod_t p_nrt / sum_s prod_t p_nst:
#   for a mean:    sum_t (x_n,chosen,t - sum_j Pbar_ntj x_njt), Pbar_ntj = sum_r w_nr p_nrjt
#   for L[k, m]:   sum_r w_nr z_nrm sum_t (1(y_nt = k) - p_nrkt)
#
# With importance sampling, draw r of expert n is z_nr, moved to the expert's
# proposal, with a weight v_nr fixed while the likelihood is maximised:
#   P_n = 1/R sum_r v_nr prod_t p_nrt
# and the same scores with w_nr = v_nr prod_t p_nrt / sum_s v_ns prod_t p_nst,
# as neither z_nr nor v_nr depends on the coefficients.
#
# Why not mlogit itself: one evaluation there re-reads the data, rebuilds the draws
# and loops over experts: 30.7 seconds against 9 at 1,500 experts, 1,000 draws and 113
# parameters (benchmark of 2026-11-09), and a Hessian takes 226 evaluations. Here
# every step is a matrix operation over experts and draws, and it returns what
# mlogit does not: the score and the log-likelihood per expert. It reproduces
# mlogit's log-likelihood exactly and its scores to 3e-14.

#' Everything the likelihood needs from a fitted model, once
#'
#' @param model   fitted mlogit model, with panel = TRUE and random constants
#' @param cluster name of the expert in idx(model)
#' @param z_all   optional other draws: one row per expert x draw, one column per
#'                random coefficient, the draws of one expert in consecutive rows
#'                (as mlogit:::make.random.nb() returns them); NULL: the draws of
#'                the estimation. Where the model carries proposals
#'                (model$importance), these draws are moved to them too.
#' @return list, the argument `prepared` of simulated_likelihood(); with
#'   importance sampling, Z holds the moved draws, weights (experts x draws)
#'   each draw's weight and importance the proposals (both NULL without)
prepare_likelihood <- function(model, cluster = "resp_uid", z_all = NULL) {
  index <- idx(model)
  decision <- match(index$chid, unique(index$chid))

  # The reference outcome comes first in mlogit's order of the coefficients
  alternatives <- levels(droplevels(index$alternative))
  reference <- setdiff(alternatives, names(model$coefficients))
  coefficient_names <- names(coef(model))
  outcomes_in_data <- as.character(index$alternative)

  # (a) One row per decision x alternative, in the order decision, alternative.
  # model.matrix(): one column per coefficient that is not an element of L
  X_long <- model.matrix(model)
  order_rows <- order(decision, match(outcomes_in_data, alternatives))
  X_long <- X_long[order_rows, , drop = FALSE]
  n_decisions <- max(decision)
  n_alternatives <- length(alternatives)
  if (nrow(X_long) != n_decisions * n_alternatives) {
    stop("Every decision must have the same alternatives")
  }
  is_chosen <- as.logical(model$model[[1]])[order_rows]
  # the position of the chosen alternative, per decision
  chosen <- ((which(is_chosen) - 1L) %% n_alternatives) + 1L

  # (b) The experts, in the order of their first decision: mlogit's order of the
  # draws. One expert per decision.
  expert_of_row <- as.character(index[[cluster]])[order_rows]
  expert_of_decision <- expert_of_row[seq(1, by = n_alternatives, length.out = n_decisions)]
  experts <- unique(expert_of_decision)
  expert_idx <- match(expert_of_decision, experts)

  # (c) The random coefficients, in mlogit's order: that of the columns of X
  beta_names <- colnames(X_long)
  random_names <- beta_names[beta_names %in% names(model$rpar)]
  K_r <- length(random_names)
  n_draws <- eval(model$call$R)

  # Each random constant: its alternative, and its value for each expert, 1 for
  # "(Intercept)" and the group dummy for a constant by group. The value is the
  # same in all decisions of an expert.
  random_alternative <- integer(K_r)
  random_value <- matrix(0, length(experts), K_r)
  for (k in seq_len(K_r)) {
    technology <- str_replace(random_names[k], "^.*:", "")
    random_alternative[k] <- match(technology, alternatives)
    rows <- seq(random_alternative[k], by = n_alternatives, length.out = n_decisions)
    values <- X_long[rows, random_names[k]]
    random_value[expert_idx, k] <- values
  }

  # (d) The draws: for each random coefficient, one matrix experts x draws.
  # mlogit_draws(): those of mlogit:::make.random.nb(), in less memory
  if (is.null(z_all)) {
    z_all <- mlogit_draws(n_draws * length(experts), K_r, eval(model$call$halton))
  }
  Z <- vector("list", K_r)
  for (k in seq_len(K_r)) {
    Z[[k]] <- t(matrix(z_all[, k], nrow = n_draws, ncol = length(experts)))
  }
  rm(z_all)
  # With importance sampling (decisions 27.5.1 (b)): each expert's draws moved
  # to the expert's proposal, and each draw's weight. The proposals must be of
  # these experts, in this order.
  weights <- NULL
  if (!is.null(model$importance)) {
    if (!identical(model$importance$experts, experts) ||
        ncol(model$importance$mode) != K_r) {
      stop("The model's proposals for importance sampling are not of its experts and ",
           "random constants")
    }
    moved <- importance_draws(Z, model$importance)
    Z <- moved$Z
    weights <- moved$weights
    rm(moved)
  }

  # (e) The elements of L in the coefficients: mlogit names L[i, j], i >= j,
  # "chol.<coefficient j>:<coefficient i>". Those fixed at 0 are not among them.
  cholesky_names <- character(0)
  cholesky_i <- integer(0)
  cholesky_j <- integer(0)
  for (i in seq_len(K_r)) {
    for (j in seq_len(i)) {
      name <- paste0("chol.", random_names[j], ":", random_names[i])
      if (name %in% coefficient_names) {
        cholesky_names <- c(cholesky_names, name)
        cholesky_i <- c(cholesky_i, i)
        cholesky_j <- c(cholesky_j, j)
      }
    }
  }
  if (!setequal(c(beta_names, cholesky_names), coefficient_names)) {
    stop("The coefficients are not the columns of the design matrix and the elements of L")
  }

  list(
    X_long = X_long,
    x_chosen = X_long[is_chosen, , drop = FALSE],
    chosen = chosen,
    expert_idx = expert_idx,
    experts = experts,
    n_decisions = n_decisions,
    n_alternatives = n_alternatives,
    n_experts = length(experts),
    n_draws = n_draws,
    K_r = K_r,
    Z = Z,
    weights = weights,
    importance = model$importance,
    random_alternative = random_alternative,
    random_value = random_value,
    beta_names = beta_names,
    cholesky_names = cholesky_names,
    cholesky_i = cholesky_i,
    cholesky_j = cholesky_j
  )
}

#' The draws that mlogit:::make.random.nb() makes, the same numbers, in less
#' memory. mlogit:::halton() builds the Halton sequence of a prime up to the
#' next power of the prime and keeps the points it needs. In arm fw on 12,000
#' draws per expert, 1,887 x 12,000 + 100 points of the prime 11 take its
#' sequence from 11^7, about 19.5 million, to 11^8, about 214 million: about
#' 3.5 GB of memory for a moment for that prime alone, in every R session that
#' makes the draws, against about 0.6 GB for halton_points() (decisions of 3
#' December, 32). halton_points() computes only the points it needs, the same
#' numbers bit for bit, and the matrix is made once, where make.random.nb()
#' adds one column at a time. R_paper/tests/test_likelihood_chunks.R, section
#' 5, compares the numbers with identical() and measures the memory.
#'
#' @param R      draws per random coefficient: experts x draws per expert
#' @param K_r    random coefficients
#' @param halton as the fit's call gives it: NA for mlogit's primes, each
#'               sequence without its first 100 points; list(prime = ), one
#'               prime per random coefficient, for primes of its own, as
#'               fit_mixed_logit() gives them for constants by group; NULL for
#'               pseudo-random draws, rnorm() as mlogit takes them. A list that
#'               also gives the points to drop stops make.random.nb() in R 4.6
#'               (its && on a list of two), so no fit carries one.
#' @param skip   the points of each sequence passed over before the R taken:
#'               mlogit_draws(R, K_r, halton, skip = n) gives the rows n + 1 to
#'               n + R of make.random.nb(n + R, K_r, halton)
#' @return matrix, R x K_r, one column per random coefficient
mlogit_draws <- function(R, K_r, halton, skip = 0) {
  # Pseudo-random draws: drawn as make.random.nb() draws them, all from the
  # start, as rnorm() cannot pass over draws without drawing them
  if (is.null(halton)) {
    all_draws <- matrix(rnorm((skip + R) * K_r), ncol = K_r, nrow = skip + R)
    return(all_draws[skip + seq_len(R), , drop = FALSE])
  }
  # The primes, as make.random.nb() reads them; HALTON_PRIMES (config.R) are
  # the first of mlogit's primes. Each sequence without its first 100 points.
  primes <- HALTON_PRIMES[seq_len(K_r)]
  if (!identical(halton, NA)) {
    if (!is.list(halton) || !identical(names(halton), "prime") ||
        length(halton$prime) != K_r) {
      stop("halton must be NA, NULL or list(prime = ), one prime per random coefficient")
    }
    primes <- halton$prime
  }
  if (anyNA(primes)) {
    stop("More random coefficients (", K_r, ") than HALTON_PRIMES has primes")
  }
  draws <- matrix(0, R, K_r)
  for (k in seq_len(K_r)) {
    draws[, k] <- qnorm(halton_points(primes[k], R, 100 + skip))
  }
  draws
}

#' The points of the Halton sequence of a prime that mlogit:::halton(prime,
#' length, drop) returns: those at the places drop to drop + length - 1,
#' counted from 0. The point at place i adds up the digits of i in base prime:
#' the last digit divided by the prime, the one before it by the prime
#' squared, and so on, in that order, as mlogit adds them; a digit 0 adds
#' nothing. The places come in blocks of prime^k, k chosen so that a block
#' holds at most 2^18 places: within a block, every place has the same first
#' digits, and the last k digits take every value. So the sums of the last k
#' digits are computed once, as a table, and each block adds its first digits
#' to the table, in the same order as mlogit: the same numbers bit for bit,
#' in a few seconds and little memory.
#'
#' @param prime  the prime
#' @param length how many points
#' @param drop   the places passed over first
#' @return vector of the points, each in [0, 1)
halton_points <- function(prime, length, drop) {
  # 1. The table: the points of the places 0 to prime^k - 1. %%: the
  # remainder, the last digit; %/%: the division without it, which drops that
  # digit. log(x, base): the power of base that gives x.
  k <- max(1, floor(log(2^18, base = prime)))
  block_size <- prime^k
  table <- numeric(block_size)
  place <- 0:(block_size - 1)
  for (power in seq_len(k)) {
    table <- table + (place %% prime) / prime^power
    place <- place %/% prime
  }

  # 2. Each block that holds wanted places: the table, and each first digit of
  # the block, from the last of them on, divided by the prime to the power of
  # its position. The block's number is its first digits. A place below 2^53
  # has at most 53 digits in base 2, so 64 positions always suffice.
  last_place <- drop + length - 1
  points <- numeric(length)
  for (block in (drop %/% block_size):(last_place %/% block_size)) {
    point <- table
    first_digits <- block
    for (power in (k + 1):64) {
      if (first_digits == 0) {
        break
      }
      digit <- first_digits %% prime
      if (digit > 0) {
        point <- point + digit / prime^power
      }
      first_digits <- first_digits %/% prime
    }
    # The block's places that are wanted, from and to, and where they go
    block_start <- block * block_size
    from <- max(drop, block_start)
    to <- min(last_place, block_start + block_size - 1)
    wanted <- (from - block_start + 1):(to - block_start + 1)
    points[(from - drop + 1):(to - drop + 1)] <- point[wanted]
  }
  points
}

#' The simulated log-likelihood at theta, and optionally the scores per expert
#'
#' @param theta       named vector, as coef(model)
#' @param prepared    prepare_likelihood()
#' @param want_scores FALSE: only the log-likelihood, about half the time
#' @param chunk_draws the draws taken at a time. The memory grows with the decisions
#'   times chunk_draws, not times all draws: with all 5,000 draws at once, one
#'   evaluation of arm fw would need about 6 GB in each R session (a scratch
#'   measurement of 2026-12-07 on the synthetic Model 2 of arm fw, scaled to the
#'   decisions of the real arm; not kept). R_paper/tests/test_likelihood_chunks.R
#'   measures the peak in chunks against one chunk on its own data. 500 since
#'   the night of the final run (2026-12-07): on the synthetic Model 2 of arm fw
#'   at 5,000 draws, one evaluation with scores peaked at 675 MB in chunks of
#'   1,000 and at 467 MB in chunks of 500, in the same time (a scratch
#'   measurement, not kept). A number here, not a setting of config.R, as the R
#'   sessions of parLapply() see only this function.
#' @return list: log_likelihood; log_likelihood_expert (one per expert, in the order
#'   prepared$experts); effective_draws (one per expert, Kish's effective
#'   number of draws, (sum_r P_nr)^2 / sum_r P_nr^2, each P_nr times its weight
#'   with importance sampling: how many of the draws carry the expert's
#'   likelihood); scores (experts x coefficients, the derivatives of the
#'   log-likelihood; mlogit's model$gradient is minus its rows)
simulated_likelihood <- function(theta, prepared, want_scores = TRUE,
                                 chunk_draws = 500) {
  n_decisions <- prepared$n_decisions
  n_alternatives <- prepared$n_alternatives
  n_experts <- prepared$n_experts
  n_draws <- prepared$n_draws
  K_r <- prepared$K_r
  expert_idx <- prepared$expert_idx
  chosen <- prepared$chosen

  # Mean utilities: decisions x alternatives, stored by alternative
  mean_long <- as.vector(prepared$X_long %*% theta[prepared$beta_names])
  L <- matrix(0, K_r, K_r)
  L[cbind(prepared$cholesky_i, prepared$cholesky_j)] <- theta[prepared$cholesky_names]

  # The sums over the draws, added up chunk by chunk (2026-12-07). The weight of
  # draw r is w_nr = P_nr / sum_s P_ns, with P_nr = prod_t p_nrt, so each sum is
  # taken with P_nr and divided by sum_s P_ns once all draws are in: the same
  # numbers as with all draws at once, up to rounding.
  sum_over_draws <- numeric(n_experts)                   # sum_r P_nr
  sum_of_squares <- numeric(n_experts)                   # sum_r P_nr^2
  p_bar_sum <- matrix(0, n_decisions, n_alternatives)    # sum_r P_nr p_nrjt
  scores_cholesky_sum <- matrix(0, n_experts, length(prepared$cholesky_names))
  for (chunk_start in seq(1, n_draws, by = chunk_draws)) {
    draws <- chunk_start:min(chunk_start + chunk_draws - 1, n_draws)
    n_chunk <- length(draws)
    Z <- vector("list", K_r)
    for (k in seq_len(K_r)) {
      Z[[k]] <- prepared$Z[[k]][, draws, drop = FALSE]
    }

    # (a) exp(utility) of each alternative: decisions x draws of the chunk.
    # exp(mean + deviation) = exp(mean) * exp(deviation), and the deviation is per
    # expert, so there are far fewer exp() to take.
    exp_utility <- vector("list", n_alternatives)
    denominator <- matrix(0, n_decisions, n_chunk)
    for (j in seq_len(n_alternatives)) {
      exp_mean <- exp(mean_long[seq(j, by = n_alternatives, length.out = n_decisions)])
      constants_of_j <- which(prepared$random_alternative == j)
      if (length(constants_of_j) == 0) {
        exp_utility[[j]] <- matrix(exp_mean, n_decisions, n_chunk)
      } else {
        deviation <- matrix(0, n_experts, n_chunk)
        for (k in constants_of_j) {
          for (m in seq_len(k)) {
            if (L[k, m] != 0) {
              deviation <- deviation + (L[k, m] * prepared$random_value[, k]) * Z[[m]]
            }
          }
        }
        exp_utility[[j]] <- exp_mean * exp(deviation)[expert_idx, , drop = FALSE]
      }
      denominator <- denominator + exp_utility[[j]]
    }

    # (b) P_n^r: experts x draws of the chunk. rowsum(): the sum of the rows of
    # each expert.
    log_probability <- matrix(0, n_decisions, n_chunk)
    for (j in seq_len(n_alternatives)) {
      rows <- which(chosen == j)
      log_probability[rows, ] <- log(exp_utility[[j]][rows, , drop = FALSE] /
                                       denominator[rows, , drop = FALSE])
    }
    expert_probability <- exp(rowsum(log_probability, expert_idx, reorder = FALSE))
    rm(log_probability)
    # Importance sampling: each draw's probability times its weight
    if (!is.null(prepared$weights)) {
      expert_probability <- expert_probability * prepared$weights[, draws, drop = FALSE]
    }
    sum_over_draws <- sum_over_draws + rowSums(expert_probability)
    sum_of_squares <- sum_of_squares + rowSums(expert_probability^2)

    # (c) The sums of the scores over the draws of the chunk, each draw with its
    # P_nr
    if (want_scores) {
      probability_of_decision <- expert_probability[expert_idx, , drop = FALSE]
      residual_by_expert <- vector("list", K_r)
      for (j in seq_len(n_alternatives)) {
        p_j <- exp_utility[[j]] / denominator
        exp_utility[[j]] <- NA
        p_bar_sum[, j] <- p_bar_sum[, j] + rowSums(p_j * probability_of_decision)
        constants_of_j <- which(prepared$random_alternative == j)
        if (length(constants_of_j) > 0) {
          # experts x draws: sum_t (1(y_t = j) - p_tj^r)
          residual_j <- rowsum((chosen == j) - p_j, expert_idx, reorder = FALSE)
          for (k in constants_of_j) {
            residual_by_expert[[k]] <- residual_j * prepared$random_value[, k]
          }
        }
      }
      for (m in seq_along(prepared$cholesky_names)) {
        i <- prepared$cholesky_i[m]
        j <- prepared$cholesky_j[m]
        scores_cholesky_sum[, m] <- scores_cholesky_sum[, m] +
          rowSums(residual_by_expert[[i]] * Z[[j]] * expert_probability)
      }
    }
  }
  log_likelihood_expert <- log(sum_over_draws / n_draws)
  effective_draws <- sum_over_draws^2 / sum_of_squares
  if (!want_scores) {
    return(list(log_likelihood = sum(log_likelihood_expert),
                log_likelihood_expert = as.vector(log_likelihood_expert),
                effective_draws = as.vector(effective_draws)))
  }

  # (d) The scores: each sum divided by sum_r P_nr, which makes the weights w_nr.
  # p_bar: Pbar_ntj, decisions x alternatives.
  p_bar <- p_bar_sum / sum_over_draws[expert_idx]
  scores_cholesky <- scores_cholesky_sum / sum_over_draws
  decision_of_row <- rep(seq_len(n_decisions), each = n_alternatives)
  x_expected <- rowsum(prepared$X_long * as.vector(t(p_bar)), decision_of_row,
                       reorder = FALSE)
  scores_beta <- rowsum(prepared$x_chosen - x_expected, expert_idx, reorder = FALSE)

  scores <- cbind(scores_beta, scores_cholesky)
  colnames(scores) <- c(prepared$beta_names, prepared$cholesky_names)
  list(log_likelihood = sum(log_likelihood_expert),
       log_likelihood_expert = as.vector(log_likelihood_expert),
       effective_draws = as.vector(effective_draws),
       scores = scores[, names(theta), drop = FALSE])
}
