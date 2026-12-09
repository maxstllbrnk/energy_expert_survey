# report_examples/importance_sampling_example.R: the numbers of the econometrics
# report, section 4, "Importance Sampling": one expert, one option against the
# heat pump, whose answers are likely only with an extreme taste. How many of
# R = 1,000 draws carry the expert's simulated likelihood with plain draws and
# with importance sampling as R_paper/functions/importance_sampling.R builds it
# (a normal around the mode of the posterior with Laplace's spread, a tenth of
# the draws from the model's own distribution), and how far the simulated log
# probability scatters. Made-up numbers, base R; Rscript --vanilla, a few
# seconds. Written on 9 December 2026.
#
# The expert: the option has the constant -2 against the heat pump, the taste a
# standard deviation of 1.5 (eta = 1.5 z, z ~ N(0, 1)), no house effects, and
# the expert chose the option in 5 of 6 vignettes.

set.seed(20261209)
alpha <- -2
sigma <- 1.5
n_chose <- 5
n_vignettes <- 6
R <- 1000
share_prior <- 0.1

answers_probability <- function(z) {
  p <- plogis(alpha + sigma * z)
  p^n_chose * (1 - p)^(n_vignettes - n_chose)
}

# The expert's likelihood, by numerical integration
likelihood <- integrate(function(z) answers_probability(z) * dnorm(z), -Inf, Inf)$value

# The mode of the posterior and Laplace's spread there (Newton's method)
log_posterior <- function(z) log(answers_probability(z)) + dnorm(z, log = TRUE)
mode <- optimize(log_posterior, c(-10, 10), maximum = TRUE)$maximum
h <- 1e-4
curvature <- -(log_posterior(mode + h) - 2 * log_posterior(mode) + log_posterior(mode - h)) / h^2
spread <- 1 / sqrt(curvature)

# The share of the draws that carry the simulated probability, Kish's effective
# number over R, in expectation: (E[f w])^2 / E[(f w)^2] under the proposal
mixture_density <- function(z) {
  (1 - share_prior) * dnorm(z, mode, spread) + share_prior * dnorm(z)
}
weighted <- function(z) answers_probability(z) * dnorm(z) / mixture_density(z)
# E_q[f w] is the likelihood itself; E_q[(f w)^2] = integral of (f phi)^2 / q
first_moment <- likelihood
second_moment <- integrate(function(z) (answers_probability(z) * dnorm(z))^2 /
                             mixture_density(z), -12, 12)$value
plain_second <- integrate(function(z) answers_probability(z)^2 * dnorm(z), -Inf, Inf)$value
effective_plain <- R * likelihood^2 / plain_second
effective_importance <- R * first_moment^2 / second_moment

# The scatter of the simulated log probability over 2,000 sets of R random
# draws (random, not Halton, so that the sets are independent)
log_plain <- replicate(2000, log(mean(answers_probability(rnorm(R)))))
log_importance <- replicate(2000, {
  n_moved <- R - round(share_prior * R)
  z <- c(mode + spread * rnorm(n_moved), rnorm(R - n_moved))
  log(mean(weighted(z)))
})

cat("Likelihood of the answers:", signif(likelihood, 3),
    "; log:", round(log(likelihood), 3), "\n")
cat("Mode of the posterior in z:", round(mode, 2), "; Laplace's spread:", round(spread, 2),
    "; the taste there:", round(alpha + sigma * mode, 2), "\n")
cat("Share of plain draws with z above the mode less two spreads:",
    round(pnorm(mode - 2 * spread, lower.tail = FALSE), 4), "\n")
cat("Effective draws of", R, ": plain", round(effective_plain),
    "; importance sampling", round(effective_importance), "\n")
cat("Standard deviation of the simulated log probability: plain",
    round(sd(log_plain), 3), "; importance sampling", round(sd(log_importance), 3), "\n")
cat("Mean of the simulated log probability less the log likelihood: plain",
    round(mean(log_plain) - log(likelihood), 4), "; importance sampling",
    round(mean(log_importance) - log(likelihood), 4), "\n")
cat("Largest weight of a draw: at most", 1 / share_prior, "\n")
