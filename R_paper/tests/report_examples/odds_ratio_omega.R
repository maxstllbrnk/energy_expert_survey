# report_examples/odds_ratio_omega.R: the numbers of the econometrics report,
# section 3, "What Identifies What": how the log odds ratio of two answers of
# one expert recovers Omega. Made-up numbers, base R; run with
# Rscript --vanilla R_paper/tests/report_examples/odds_ratio_omega.R
# (a few seconds). Written for the review of 8 December 2026.

# Point 1/2: does the log odds ratio of two answers of one expert recover Omega?
# Two options besides the heat pump (0): j = 1, k = 2; same utility in every vignette.
set.seed(1)
R <- 2e6
z <- matrix(rnorm(2 * R), R, 2)
run <- function(alpha, sd, rho, T = 6, G = 600) {
  L <- t(chol(matrix(c(sd[1]^2, rho * sd[1] * sd[2], rho * sd[1] * sd[2], sd[2]^2), 2)))
  eta <- z %*% t(L)
  e1 <- exp(alpha[1] + eta[, 1]); e2 <- exp(alpha[2] + eta[, 2])
  den <- 1 + e1 + e2
  p0 <- 1 / den; p1 <- e1 / den; p2 <- e2 / den
  P <- function(a, b) mean(a * b)
  or12 <- log(P(p1, p2) * P(p0, p0) / (P(p1, p0) * P(p0, p2)))
  or11 <- log(P(p1, p1) * P(p0, p0) / (P(p1, p0)^2))
  or22 <- log(P(p2, p2) * P(p0, p0) / (P(p2, p0)^2))
  # experts with T vignettes: ever name 1, ever 2, both, all heat pump
  ever1 <- 1 - mean((1 - p1)^T); ever2 <- 1 - mean((1 - p2)^T)
  never_both <- mean((1 - p1)^T) + mean((1 - p2)^T) - mean((1 - p1 - p2)^T)
  both <- 1 - never_both
  allhp <- mean(p0^T)
  # experts with two or more answers among {1, 2}
  q <- p1 + p2
  two_plus <- 1 - mean((1 - q)^T) - mean(T * q * (1 - q)^(T - 1))
  data.frame(alpha1 = alpha[1], alpha2 = alpha[2], sd = sd[1], rho = rho,
             Om11 = sd[1]^2, logOR11 = or11, Om12 = rho * sd[1] * sd[2], logOR12 = or12,
             rate1 = mean(p1), rate2 = mean(p2),
             n_ever1 = G * ever1, n_ever2 = G * ever2, n_both = G * both,
             n_two_plus = G * two_plus, n_allhp = G * allhp)
}
out <- rbind(
  run(c(-3, -3.5), c(0.5, 0.5), 0.5),
  run(c(-3, -3.5), c(1.5, 1.5), -0.5),
  run(c(-3, -3.5), c(1.5, 1.5), 0),
  run(c(-3, -3.5), c(1.5, 1.5), 0.5),
  run(c(-3, -3.5), c(1.5, 1.5), 0.9),
  run(c(-1.5, -1.5), c(1, 1), 0.5)
)
print(format(out, digits = 3), row.names = FALSE)
