# report_examples/expert_spread_example.R: the numbers of the econometrics
# report, section 8, "If the Experts Differed Only in Their Characteristics":
# where the box sits with the residual taste at its median and averaged over
# it, and how the widths of the boxes compare with the share explained.
# Made-up numbers, base R;
# run with
# Rscript --vanilla R_paper/tests/report_examples/expert_spread_example.R
# (a second). Written on 15 December 2026; the example of the correction of the
# predicted shift went with the correction on 23 December 2026 (Max), and the
# width with the residual taste at its median, the box since then, came the
# same day.

#' The probability of an option against the heat pump alone, averaged over a
#' residual taste with standard deviation sigma, at the log-odds x
averaged <- function(x, sigma) {
  integrate(function(z) plogis(x + sigma * z) * dnorm(z), -9, 9, rel.tol = 1e-10)$value
}

# 1. A rare option: log-odds of -3, a residual taste of standard deviation 2
cat("A rare option in %, at a residual taste of 0:", round(100 * plogis(-3), 1),
    "; averaged over it:", round(100 * averaged(-3, 2), 1), "\n")

# 2. The widths of the two boxes against the share explained (added on 21
# December 2026, after Max asked why Model 2's box is so much narrower). One
# option against the heat pump alone. Model 1: the experts' tastes are normal,
# with standard deviation sd_taste. Model 2: a normal shift from the
# characteristics takes the share s of that variance, the residual taste the
# rest. Each expert's probability is taken with the residual taste at its
# median, 0, as the box since 23 December 2026, and averaged over the residual
# taste, as the box from 15 to 23 December. The width is the 90th less the 10th
# percentile over the experts, in points. As the probability rises with the
# taste, its percentiles are the probabilities at the percentiles of the taste.
z90 <- qnorm(0.9)
options <- data.frame(option = c("an option named by about half", "a rare option"),
                      log_odds = c(0, -4),
                      sd_taste = c(2, 2))
for (k in seq_len(nrow(options))) {
  x <- options$log_odds[k]
  sd_taste <- options$sd_taste[k]
  width_model_1 <- 100 * (plogis(x + z90 * sd_taste) - plogis(x - z90 * sd_taste))
  cat("\n", options$option[k], ": named by", round(100 * averaged(x, sd_taste), 1),
      "% of the experts; Model 1's width", round(width_model_1, 1), "points\n")
  for (s in c(0.1, 0.2, 0.4)) {
    sd_shift <- sqrt(s) * sd_taste
    sd_residual <- sqrt(1 - s) * sd_taste
    width_median <- 100 * (plogis(x + z90 * sd_shift) - plogis(x - z90 * sd_shift))
    width_averaged <- 100 * (averaged(x + z90 * sd_shift, sd_residual) -
                               averaged(x - z90 * sd_shift, sd_residual))
    ratio_median <- width_median / width_model_1
    ratio_averaged <- width_averaged / width_model_1
    cat("  share explained", s, ": Model 2's width at the median",
        round(width_median, 1), "points, ratio", round(ratio_median, 2), ", its square",
        round(ratio_median^2, 2), "| averaged", round(width_averaged, 1), "points, ratio",
        round(ratio_averaged, 2), ", its square", round(ratio_averaged^2, 2), "\n")
  }
}
