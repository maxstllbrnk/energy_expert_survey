# report_examples/mancl_derouen_identity.R: the econometrics report, section 5:
# the one-step move of the jackknife, -(H - H_g)^{-1} s_g, equals minus the term
# of Mancl and DeRouen's (2001) bias-corrected sandwich for a clustered logit.
# Made-up data, base R; Rscript --vanilla, a second. Written on 8 December 2026.

# Made-up data, base R only.
set.seed(1)
G <- 40; n_g <- 6; p <- 3
cluster <- rep(seq_len(G), each = n_g)
X <- cbind(1, matrix(rnorm(G * n_g * (p - 1)), ncol = p - 1))
u <- rnorm(G)[cluster]
y <- rbinom(nrow(X), 1, plogis(X %*% c(-0.5, 1, -1) + u))
fit <- glm(y ~ X - 1, family = binomial)
prob <- fitted(fit); r <- y - prob; w <- prob * (1 - prob)
H <- crossprod(X, w * X)
gap <- 0
for (g in seq_len(G)) {
  rows <- cluster == g
  X_g <- X[rows, , drop = FALSE]
  s_g <- crossprod(X_g, r[rows])
  H_g <- crossprod(X_g, w[rows] * X_g)
  move <- -solve(H - H_g, s_g)
  P_gg <- (w[rows] * X_g) %*% solve(H, t(X_g))
  md <- solve(H, crossprod(X_g, solve(diag(n_g) - P_gg, r[rows])))
  gap <- max(gap, abs(move + md))
}
cat("largest gap between the move and minus the Mancl-DeRouen term:", gap, "\n")
