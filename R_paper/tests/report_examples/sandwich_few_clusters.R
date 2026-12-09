# report_examples/sandwich_few_clusters.R: the numbers of the econometrics
# report, section 5: a logit coefficient that k of G clusters carry; the
# sandwich, the one-step and the exact jackknife against the true variance,
# and the coverage of their 95% intervals. Made-up numbers, base R; Rscript
# --vanilla, several minutes (1,000 data sets per k). Written for the review
# of 8 December 2026.

# Points 9 and 10: a logit coefficient carried by k of G clusters.
# Binary logit, G clusters of 6 answers, a house dummy x (varies within), and a
# cluster dummy d that only the first k clusters have. Target: the coefficient of d.
# Sandwich V_S = G/(G-1) H^-1 (sum s_g s_g') H^-1; jackknife from exact
# leave-one-cluster-out maxima and from one Newton step with H - H_g.
set.seed(3)
G <- 100; Tg <- 6
sim <- function(k, reps = 1000) {
  res <- matrix(NA, reps, 6)
  cl <- rep(1:G, each = Tg)
  d <- as.numeric(cl <= k)
  for (r in 1:reps) {
    x <- rbinom(G * Tg, 1, 0.5)
    X <- cbind(1, x, d)
    y <- rbinom(G * Tg, 1, plogis(-0.5 + 0.5 * x + 0.5 * d))
    fit <- suppressWarnings(glm.fit(X, y, family = binomial()))
    b <- fit$coefficients
    if (any(abs(b) > 10) || !fit$converged) next
    p <- plogis(drop(X %*% b))
    S <- rowsum(X * (y - p), cl)                      # G x 3 scores
    W <- p * (1 - p)
    Hg <- lapply(1:G, function(g) { i <- cl == g; crossprod(X[i, ] * W[i], X[i, ]) })
    H <- Reduce(`+`, Hg)
    Hi <- solve(H)
    VS <- G / (G - 1) * Hi %*% crossprod(S) %*% Hi
    m_step <- t(sapply(1:G, function(g) -solve(H - Hg[[g]], S[g, ])))
    m_exact <- t(sapply(1:G, function(g) {
      i <- cl != g
      suppressWarnings(glm.fit(X[i, ], y[i], family = binomial(), start = b))$coefficients - b
    }))
    VJs <- (G - 1) / G * crossprod(m_step)
    VJe <- (G - 1) / G * crossprod(m_exact)
    md <- m_exact[, 3]
    res[r, ] <- c(b[3], VS[3, 3], VJs[3, 3], VJe[3, 3], Hi[3, 3], sum(md^2)^2 / sum(md^4))
  }
  res <- res[complete.cases(res), ]
  v_true <- var(res[, 1])
  cover <- function(v) mean(abs(res[, 1] - 0.5) <= 1.96 * sqrt(v))
  data.frame(k = k, reps = nrow(res), true_var = v_true,
             VS_over_true = mean(res[, 2]) / v_true, theory_VS = G / (G - 1) * (1 - 1 / k),
             VJ_step_over_true = mean(res[, 3]) / v_true,
             VJ_exact_over_true = mean(res[, 4]) / v_true,
             theory_VJ = (G - 1) / G * k / (k - 1),
             VM_over_true = mean(res[, 5]) / v_true,
             cover_S = cover(res[, 2]), cover_J = cover(res[, 4]), cover_M = cover(res[, 5]),
             median_Geff = median(res[, 6]))
}
out <- do.call(rbind, lapply(c(3, 5, 10, 30), sim))
print(format(out, digits = 3), row.names = FALSE)
