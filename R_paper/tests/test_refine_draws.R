################################################################################
# test_refine_draws.R — does refine_draws() find the maximum that mlogit finds
#                       on the same draws, and does it keep a fit at least as
#                       high as the fit it nests?
# Inputs : simulated decisions, drawn here; temporary folders
# Outputs: one line per check in the log; no files kept. Stops at the end if a
#          check failed.
# Checks : the final run takes mlogit's maximum on N_DRAWS_MODEL draws to the
#          maximum on N_DRAWS_FINAL draws with refine_draws() (Max, 2026-12-07,
#          decisions of 3 December, 26.5 (a)). Here on 300 experts with six
#          decisions and five outcomes, from 30 draws to 90:
#          - against mlogit on the same 90 draws: the log-likelihood within
#            1e-4, at least as high, and the coefficients within 1% of a
#            standard error;
#          - post_estimation() accepts the model (its likelihood is logLik(),
#            the Hessian is positive definite, the scaled gradient below 1e-6),
#            and the model says it is on 90 draws;
#          - a second call loads the saved model;
#          - the fit ends at least as high as the fit it nests; with mlogit's
#            estimates spoiled it starts from the nested fit and ends at the
#            same maximum;
#          - a nested fit on other draws stops it;
#          - BFGS starts again where it ran out of iterations (the counter of
#            restarts, 2 when it never converges);
#          - with importance sampling (since 2026-12-08; decisions 29.6 and
#            31), from the maxima on the plain 90 draws to 120 draws, the small
#            fit sharing the large fit's proposals: both fits carry them and
#            later steps take the draws moved and weighted; post_estimation()
#            accepts the fit; at the small fit's maximum the large fit gives
#            the small fit's log-likelihood exactly, and ends at least as high;
#            fit_info records the fit it nests, where the proposals were
#            built, the start on the plain draws and the effective draws; a
#            second call loads the fit, and the same fit without proposals
#            does not; a nested fit on other draws stops it where it shares
#            the proposals, and not where it has proposals of its own.
################################################################################
# Run from the project root, in a session with CLAUDECODE=1 (about a minute):
#   Rscript R_paper/tests/test_refine_draws.R

source(file.path("R_paper", "setup.R"))
if (!USE_SYNTHETIC_DATA) {
  stop("R_paper/tests/test_refine_draws.R runs on synthetic data only")
}
failures <- character(0)
check <- function(label, passed) {
  cat(if (passed) "PASS" else "FAIL", "|", label, "\n")
  if (!passed) {
    failures <<- c(failures, label)
  }
}
# The error message of an expression, NA if it runs without one
error_of <- function(expression) {
  tryCatch({
    expression
    NA_character_
  }, error = function(e) conditionMessage(e))
}

# 1. Simulated decisions: 300 experts, 6 vignettes, 5 outcomes -------------------
# As in R_paper/tests/test_likelihood_chunks.R, with a second term of the
# vignette, x2, which the larger fit adds
set.seed(20261207)
n_experts <- 300
outcomes <- c("A", "B", "C", "D", "E")
reference <- "C"
experts <- tibble(resp_uid = sprintf("e%04d", seq_len(n_experts)))
taste_b <- rnorm(n_experts, 0, 1)
choice_long <- experts %>%
  cross_join(tibble(vig_num = 1:6)) %>%
  mutate(x1 = rbinom(n(), 1, 0.5), x2 = rnorm(n()), chid = row_number()) %>%
  cross_join(tibble(alternative = factor(outcomes, levels = outcomes))) %>%
  mutate(price = rnorm(n()),
         utility = 0.5 * x1 * (alternative == "A") + 0.4 * x2 * (alternative == "D") -
           0.3 * price + taste_b[match(resp_uid, experts$resp_uid)] * (alternative == "B") -
           log(-log(runif(n())))) %>%
  group_by(chid) %>%
  mutate(chosen = utility == max(utility)) %>%
  ungroup() %>%
  arrange(chid, alternative)
choice_data <- dfidx(choice_long, idx = list(c("chid", "resp_uid"), "alternative"),
                     choice = "chosen", shape = "long")
formula_small <- chosen ~ price | x1
formula_large <- chosen ~ price | x1 + x2
folder <- file.path(tempdir(), "test_refine_draws")
unlink(folder, recursive = TRUE)
dir_30 <- file.path(folder, "draws_30")
dir_90 <- file.path(folder, "draws_90")
dir_mlogit_90 <- file.path(folder, "mlogit_90")

# 2. mlogit on 30 draws, then the maxima on 90 draws ----------------------------
small_30 <- fit_mixed_logit("small", formula_small, choice_data, reference, dir_30,
                            n_draws = 30)
results_small_30 <- post_estimation(small_30, dir_30, label = "small")
small_90 <- refine_draws(small_30, results_small_30, dir_90, 90)
large_30 <- fit_mixed_logit("large", formula_large, choice_data, reference, dir_30,
                            start_from = small_30, n_draws = 30)
results_large_30 <- post_estimation(large_30, dir_30, label = "large")
large_90 <- refine_draws(large_30, results_large_30, dir_90, 90, nested = small_90)
results_large_90 <- post_estimation(large_90, dir_90, label = "large")

# 3. Against mlogit on the same 90 draws ------------------------------------------
# mlogit's own fit on 90 draws, from the estimates on 30
large_mlogit_90 <- fit_mixed_logit("large", formula_large, choice_data, reference,
                                   dir_mlogit_90, start_values_from = large_30,
                                   n_draws = 90)
gap_log_likelihood <- as.numeric(logLik(large_90)) - as.numeric(logLik(large_mlogit_90))
check(paste0("the log-likelihood on 90 draws is mlogit's: refine_draws() less mlogit ",
             formatC(gap_log_likelihood, format = "e", digits = 2)),
      abs(gap_log_likelihood) < 1e-4 && gap_log_likelihood > -1e-6)
se <- results_large_90$coefficient_table$se
names(se) <- results_large_90$coefficient_table$parameter
gap_in_se <- max(abs(coef(large_90) - coef(large_mlogit_90)[names(coef(large_90))]) /
                   se[names(coef(large_90))])
check(paste0("the coefficients are mlogit's on 90 draws: the largest gap is ",
             formatC(gap_in_se, format = "e", digits = 2), " standard errors"),
      gap_in_se < 0.01)
check("the maximum moved from that on 30 draws",
      max(abs(coef(large_90) - coef(large_30))) > 1e-4)

# 4. What later steps read ------------------------------------------------------------
prepared_90 <- prepare_likelihood(large_90)
at_maximum <- simulated_likelihood(coef(large_90), prepared_90, want_scores = FALSE)
check("prepare_likelihood() takes the 90 draws of the model's call",
      prepared_90$n_draws == 90 && large_90$call$R == 90)
check("logLik() is the likelihood on 90 draws at coef()",
      abs(at_maximum$log_likelihood - as.numeric(logLik(large_90))) < 1e-8)
check("post_estimation(): 90 draws per expert, a scaled gradient below 1e-6",
      results_large_90$fit$n_draws_per_expert == 90 &&
        results_large_90$diagnostics$scaled_gradient < 1e-6)
check("post_estimation(): code 1 and the start named",
      results_large_90$diagnostics$code == 1 &&
        !is.na(results_large_90$diagnostics$start_from))
check("mlogit's values at its own maximum are gone, the means of rpar are NA",
      is.null(large_90$gradient) && is.null(large_90$hessian) &&
        is.null(large_90$fitted.values) && is.na(large_90$rpar[[1]]$mean))
check("fit_info records mlogit's draws, no restart, the gain over the start",
      large_90$fit_info$refined$n_draws_mlogit == 30 &&
        large_90$fit_info$refined$restarts == 0 &&
        large_90$fit_info$refined$log_likelihood_gain >= 0)
check("the fit ends at least as high as the fit it nests, on the same draws",
      as.numeric(logLik(large_90)) >= as.numeric(logLik(small_90)) - 1e-8)

# 5. A second call loads the saved model --------------------------------------------
model_file <- file.path(dir_90, "large", "model.rds")
written <- file.mtime(model_file)
large_again <- refine_draws(large_30, results_large_30, dir_90, 90, nested = small_90)
check("a second call loads the saved model",
      identical(coef(large_again), coef(large_90)) &&
        identical(file.mtime(model_file), written))

# 6. The nested fit as the start ----------------------------------------------------------
# mlogit's estimates spoiled (x2's coefficients far off): its start lies below
# the nested fit's, which has them at 0, so BFGS starts from the nested fit and
# ends at the same maximum
spoiled <- large_30
spoiled_names <- grep("^x2:", names(spoiled$coefficients), value = TRUE)
if (length(spoiled_names) != 4) {
  stop("The test expects four coefficients of x2, one per option: ",
       paste(names(spoiled$coefficients), collapse = ", "))
}
spoiled$coefficients[spoiled_names] <- 3
large_from_nested <- refine_draws(spoiled, results_large_30, file.path(folder, "spoiled"),
                                  90, nested = small_90)
check(paste0("with mlogit's estimates spoiled, the start is the nested fit: ",
             large_from_nested$fit_info$start_from),
      large_from_nested$fit_info$start_from == "small, on 90 draws")
gap_from_nested <- max(abs(coef(large_from_nested) - coef(large_90)) /
                         se[names(coef(large_90))])
check(paste0("from the nested fit, the same maximum: the largest gap is ",
             formatC(gap_from_nested, format = "e", digits = 2), " standard errors"),
      gap_from_nested < 0.01)

# 7. A nested fit on other draws stops it --------------------------------------------
wrong_nested <- small_90
wrong_nested$logLik["model"] <- wrong_nested$logLik["model"] + 1
message_wrong <- error_of(refine_draws(large_30, results_large_30,
                                       file.path(folder, "wrong"), 90,
                                       nested = wrong_nested))
check(paste0("a nested fit on other draws stops it: ", message_wrong),
      !is.na(message_wrong) && grepl("other data or draws", message_wrong))

# 8. BFGS starts again where it ran out of iterations -------------------------------
# One iteration per run of BFGS from the spoiled estimates: it never converges,
# so it starts again twice and stops
message_restarts <- error_of(refine_draws(spoiled, results_large_30,
                                          file.path(folder, "restarts"), 90,
                                          max_iterations = 1))
check(paste0("BFGS starts again twice, then stops: ", message_restarts),
      !is.na(message_restarts) && grepl("after 2 restarts", message_restarts))

# 9. With importance sampling (Max, 2026-12-08, decisions 29.6 and 31) --------------
# As 06 runs the final run with importance sampling: the proposals built at the
# large fit's maximum on the plain 90 draws, on one draw per expert, and shared
# by the small fit, as the fits without year x demand share those of the same
# model with it (29.6 (b) (iii)); each fit taken from its maximum on the plain
# draws to its maximum with importance sampling on 120 draws, more than the
# plain maxima's, as the final run may take (decisions 32.4); the large fit
# with the small one as its nested fit
results_small_90 <- post_estimation(small_90, dir_90, label = "small")
large_90_one_draw <- large_90
large_90_one_draw$call$R <- 1
proposals_large <- importance_proposals(coef(large_90), prepare_likelihood(large_90_one_draw))
proposals_large$built_at <- "large"
dir_importance <- file.path(folder, "importance_120")
small_importance <- refine_draws(small_90, results_small_90, dir_importance, 120,
                                 proposals = proposals_large)
large_importance <- refine_draws(large_90, results_large_90, dir_importance, 120,
                                 nested = small_importance, proposals = proposals_large)
results_large_importance <- post_estimation(large_importance, dir_importance, label = "large")
prepared_importance <- prepare_likelihood(large_importance)
check("both fits carry the proposals, on 120 draws per expert, and later steps take the draws moved to them and weighted",
      identical(small_importance$importance, proposals_large) &&
        identical(large_importance$importance, proposals_large) &&
        prepared_importance$n_draws == 120 && !is.null(prepared_importance$weights) &&
        abs(simulated_likelihood(coef(large_importance), prepared_importance,
                                 want_scores = FALSE)$log_likelihood -
              as.numeric(logLik(large_importance))) < 1e-8)
check("post_estimation() accepts the fit with importance sampling: 120 draws, a scaled gradient below 1e-6",
      results_large_importance$fit$n_draws_per_expert == 120 &&
        results_large_importance$diagnostics$scaled_gradient < 1e-6)
# The small fit's maximum, x2's coefficients at 0, on the large fit's draws and
# weights: the same proposals, so the small fit's log-likelihood exactly
theta_nested <- coef(large_importance)
theta_nested[] <- 0
theta_nested[names(coef(small_importance))] <- coef(small_importance)
gap_nested <- simulated_likelihood(theta_nested, prepared_importance,
                                   want_scores = FALSE)$log_likelihood -
  as.numeric(logLik(small_importance))
check(paste0("with the same proposals, the large fit at the small fit's maximum gives the small fit's ",
             "log-likelihood (gap ", formatC(gap_nested, format = "e", digits = 1),
             "), and ends at least as high"),
      abs(gap_nested) < 1e-8 &&
        as.numeric(logLik(large_importance)) >= as.numeric(logLik(small_importance)) - 1e-8)
info <- large_importance$fit_info
check(paste0("fit_info records the fit it nests, where its proposals were built, the start on the ",
             "plain draws and the experts' effective draws (start: ", info$start_from, ")"),
      identical(info$nested, "small") && identical(small_importance$fit_info$nested, NA_character_) &&
        identical(info$importance$built_at, "large") &&
        identical(info$importance$plain_coefficients, coef(large_90)) &&
        info$start_from %in% c("the maximum on 90 plain draws", "small, on 120 draws") &&
        identical(small_importance$fit_info$start_from, "the maximum on 90 plain draws") &&
        identical(names(info$importance$effective), c("median", "p10", "below_100", "below_500")) &&
        info$importance$effective[["median"]] <= 120 &&
        info$importance$effective[["median"]] > info$importance$effective[["p10"]] - 1e-8)
# A second call loads the fit; one without the proposals, in a copy of the
# folder, does not, as the proposals enter the fingerprint
file_importance <- file.path(dir_importance, "large", "model.rds")
written_importance <- file.mtime(file_importance)
large_importance_again <- refine_draws(large_90, results_large_90, dir_importance, 120,
                                       nested = small_importance, proposals = proposals_large)
check("a second call with the same proposals loads the saved fit",
      identical(coef(large_importance_again), coef(large_importance)) &&
        identical(file.mtime(file_importance), written_importance))
dir_fingerprint <- file.path(folder, "fingerprint")
dir.create(file.path(dir_fingerprint, "large"), recursive = TRUE)
file.copy(file_importance, file.path(dir_fingerprint, "large", "model.rds"))
large_plain_120 <- refine_draws(large_90, results_large_90, dir_fingerprint, 120)
check("the same fit without the proposals does not load the fit with them, and carries none",
      is.null(large_plain_120$importance) &&
        !identical(large_plain_120$fit_info$fingerprint, large_importance$fit_info$fingerprint) &&
        abs(as.numeric(logLik(large_plain_120)) - as.numeric(logLik(large_importance))) > 1e-6)
# The nested fit's log-likelihood planted 1 off: with the same proposals the run
# stops, as the nested fit then is not on these draws; with proposals of its
# own (built at the small fit's maximum) it is on other draws by design, and
# its maximum is only tried as a start
wrong_importance <- small_importance
wrong_importance$logLik["model"] <- wrong_importance$logLik["model"] + 1
message_same <- error_of(refine_draws(large_90, results_large_90,
                                      file.path(folder, "wrong_same"), 120,
                                      nested = wrong_importance, proposals = proposals_large))
check(paste0("with the same proposals, a nested fit on other draws stops it: ", message_same),
      !is.na(message_same) && grepl("other data or draws", message_same))
small_90_one_draw <- small_90
small_90_one_draw$call$R <- 1
wrong_importance$importance <- importance_proposals(coef(small_90),
                                                    prepare_likelihood(small_90_one_draw))
message_other <- error_of(refine_draws(large_90, results_large_90,
                                       file.path(folder, "wrong_other"), 120,
                                       nested = wrong_importance, proposals = proposals_large))
check("with proposals of its own, the nested fit's maximum is only tried as a start",
      is.na(message_other))

# 10. Verdict -----------------------------------------------------------------------
unlink(folder, recursive = TRUE)
if (length(failures) > 0) {
  stop(length(failures), " check(s) failed:\n", paste(failures, collapse = "\n"))
}
cat("All checks passed\n")
