# report_examples/expert_spread_example.R: the numbers of the econometrics
# report, section 8, "If the Experts Differed Only in Their Characteristics":
# the correction of the predicted shift for the noise of its coefficients, and
# why a probability is averaged over the residual taste. Made-up numbers, base R;
# run with
# Rscript --vanilla R_paper/tests/report_examples/expert_spread_example.R
# (a second). Written on 15 December 2026.

#' The probability of an option against the heat pump alone, averaged over a
#' residual taste with standard deviation sigma, at the log-odds x
averaged <- function(x, sigma) {
  integrate(function(z) plogis(x + sigma * z) * dnorm(z), -9, 9, rel.tol = 1e-10)$value
}

# 1. The correction: four experts with two 0/1 characteristics, uncorrelated, as
# in the example of the noise of section 7
z <- cbind(c(0, 1, 0, 1), c(0, 0, 1, 1))
psi <- c(1.2, 0.4)
variance_psi <- c(0.16, 0.04)
S <- crossprod(scale(z, scale = FALSE)) / 4
noise <- diag(S) * variance_psi
parts <- sweep(scale(z, scale = FALSE), 2, psi, "*")
variance_parts <- colMeans(parts^2)
factors <- sqrt(pmax(0, 1 - noise / variance_parts))
raw <- rowSums(parts)
corrected <- as.numeric(parts %*% factors)
cat("The noise of each part:", noise, "; its variance:", variance_parts,
    "; its factor:", round(factors, 3), "\n")
cat("The variance of the shift:", mean(raw^2), "; less its noise:",
    mean(raw^2) - sum(noise), "; after the first step:", mean(corrected^2), "\n")
cat("The deviations of the shift, as estimated:", round(raw, 2), "; corrected:",
    round(corrected, 2), "\n")
# With a residual taste of standard deviation 1 and a constant that puts the
# mean log-odds at 0
cat("The experts' probabilities in %, as estimated:",
    round(100 * sapply(raw, averaged, sigma = 1), 1), "; corrected:",
    round(100 * sapply(corrected, averaged, sigma = 1), 1), "\n")

# 2. A group of one coefficient whose truth is 0 keeps E[max(0, Z^2 - 1)] of its
# noise after the first step, Z standard normal: 2 dnorm(1)
cat("What the first step leaves of the noise where the truth is 0:",
    round(2 * dnorm(1), 3), "\n")

# 3. A rare option: log-odds of -3, a residual taste of standard deviation 2
cat("A rare option in %, at a residual taste of 0:", round(100 * plogis(-3), 1),
    "; averaged over it:", round(100 * averaged(-3, 2), 1), "\n")
