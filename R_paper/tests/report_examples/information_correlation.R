# report_examples/information_correlation.R: the numbers of the econometrics
# report, section 3, "What the Data Make Hard": where the information on the
# correlation of two rare tastes lies, by the answers an expert gave. Made-up
# numbers, base R; Rscript --vanilla, about a minute. Written for the review of
# 8 December 2026.

# Point 2: where does the information on the correlation of two rare tastes live?
# Expert with T = 6 vignettes, options 0 (heat pump), 1, 2; same utility in every
# vignette. The expert's counts (n0, n1, n2) are a sufficient statistic here.
# Parameters: alpha1, alpha2, log sd1, log sd2, atanh(rho).
set.seed(2)
R <- 1e6
z <- matrix(rnorm(2 * R), R, 2)
T <- 6
cells <- expand.grid(n1 = 0:T, n2 = 0:T); cells <- cells[cells$n1 + cells$n2 <= T, ]
cells$n0 <- T - cells$n1 - cells$n2
coef_m <- factorial(T) / (factorial(cells$n0) * factorial(cells$n1) * factorial(cells$n2))
cell_probs <- function(par) {
  a <- par[1:2]; s <- exp(par[3:4]); r <- tanh(par[5])
  e1 <- exp(a[1] + s[1] * z[, 1])
  e2 <- exp(a[2] + s[2] * (r * z[, 1] + sqrt(1 - r^2) * z[, 2]))
  den <- 1 + e1 + e2
  lp0 <- -log(den); lp1 <- log(e1) - log(den); lp2 <- log(e2) - log(den)
  sapply(seq_len(nrow(cells)), function(i)
    coef_m[i] * mean(exp(cells$n0[i] * lp0 + cells$n1[i] * lp1 + cells$n2[i] * lp2)))
}
analyse <- function(par, label) {
  p <- cell_probs(par)
  h <- 1e-4
  D <- sapply(1:5, function(k) {
    e <- rep(0, 5); e[k] <- h
    (cell_probs(par + e) - cell_probs(par - e)) / (2 * h)
  })
  S <- D / p                       # score of each cell, per parameter
  I <- crossprod(S * sqrt(p))      # expected information per expert
  # efficient score of atanh(rho), net of the other four parameters
  s_eff <- S[, 5] - S[, 1:4] %*% solve(I[1:4, 1:4], I[1:4, 5])
  contrib <- p * s_eff^2
  type <- with(cells, ifelse(n1 == 0 & n2 == 0, "A all heat pump",
                 ifelse(n1 > 0 & n2 > 0, "D named both",
                 ifelse(n1 + n2 >= 2, "B/C one option, 2+ times", "B/C one option, once"))))
  tab <- aggregate(cbind(share_experts = p, share_info_rho = contrib / sum(contrib)) ~ type,
                   data = data.frame(type, p, contrib), FUN = sum)
  cat("\n", label, ": rho =", round(tanh(par[5]), 2), " partial info per expert on atanh(rho) =",
      signif(sum(contrib), 3), "; se of rho-hat at G = 600 about",
      signif((1 - tanh(par[5])^2) / sqrt(600 * sum(contrib)), 3), "\n")
  print(format(tab, digits = 3), row.names = FALSE)
}
analyse(c(-3, -3.5, log(1.5), log(1.5), atanh(0.5)), "rare (rates about 9% and 6%)")
analyse(c(-3, -3.5, log(1.5), log(1.5), atanh(0)), "rare, rho = 0")
analyse(c(-4, -4.5, log(1.5), log(1.5), atanh(0.5)), "rarer (rates about 4% and 2%)")
