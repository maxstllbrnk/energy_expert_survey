################################################################################
# test_replicate_draws.R — the check of the draws: 11_replicate_draws.R and
#                          sections 21 and 22 of the check file
# Inputs : a synthetic final run up to the check file, with 11: the drafts
#          (R_paper/tests/simulate_data.R, 01, 02, 06 in both arms, 07 to 09),
#          then, with EES_FINAL_DRAWS set, 03 to 11 (06 and 11 in both arms)
# Outputs: one line per check in the log; four copies of the run's files with
#          planted cases, and the check file written on each, in
#          <synthetic folder>/test_replicate_draws_<a to d>/. Stops at the end
#          if a check failed.
# Checks : (1) replicate_maxima(), on arm nofw's Model 1: without a shift the
#          log-likelihood at the estimate is the fit's and the maximum stays at
#          the reported one; with one iteration per run of BFGS it starts
#          again twice (the counter of restarts); a fit whose data give no
#          likelihood stops with an error that is returned, and the other fit
#          goes on; the session's peak memory is recorded.
#          (2) replicates.rds of both arms: the shifts are those of the seed,
#          the fingerprints those of the fits on the drive, the peak memory of
#          every session recorded; every maximum converged and lies no lower
#          than its start; on its draws, built here another way (the argument
#          z_all of prepare_likelihood()), its log-likelihood is the saved one
#          and its gradient near 0; the replicates move every measure (no
#          standard deviation stuck at 0); every measure at every replicate is
#          the one computed here another way (pair_variances()), and at the
#          reported maximum it is 08's or 09's estimate.
#          (3) Section 22 on four copies: (a) rows planted at 0.15 and 0.05 of
#          their jackknife standard error, and one at a standard deviation of
#          1.23e-7, print as such, with and without *, the last in scientific
#          notation; every table, count and line, the verdict NOT STABLE, the
#          largest row and its factor of draws, as computed here; (b) one
#          replicate that did not converge: 4 estimates in the rows it enters,
#          "3 of 4", NOT TAKEN; (c) arm nofw's replicates of another fit and
#          arm fw's spread.rds of another fit: both arms left out with their
#          reasons, and no verdict; (d) every replicate near the reported
#          estimate: STABLE, and no factor of draws. Section 21, on copy (a):
#          the element of L and Model 2's variances of both runs, and the
#          trigger, as computed here.
#          (4) On two more copies, a fit whose call names no Halton draws
#          (halton = NULL, pseudo-random draws): (e) replicate_draws() stops
#          at it; (f) run_all.R from 11, where 11 then fails in arm fw: the
#          check file is still written, its section 22 says that arm fw has no
#          replicates, and the run stops after it, naming 11's log.
################################################################################
# Run from the project root, in a session with CLAUDECODE=1 and
# EES_FINAL_DRAWS set as in the synthetic final run (some minutes):
#   Rscript R_paper/tests/test_replicate_draws.R

source(file.path("R_paper", "setup.R"))
if (!USE_SYNTHETIC_DATA) {
  stop("R_paper/tests/test_replicate_draws.R runs on synthetic data only")
}
if (is.na(N_DRAWS_FINAL)) {
  stop("Set EES_FINAL_DRAWS as in the synthetic final run: sections 21 and 22 are ",
       "tested on its files")
}
synthetic_dir <- SECURE_DIR
# The tables computed here are printed at the check file's width, which it
# sets only while it writes
options(width = 250)
failures <- character(0)
check <- function(label, passed) {
  passed <- isTRUE(passed)
  cat(if (passed) "PASS" else "FAIL", "|", label, "\n")
  if (!passed) {
    failures <<- c(failures, label)
  }
}

# 1. replicate_maxima() on arm nofw's Model 1 --------------------------------------
fit_dir <- file.path(MODELS_DIR, "nofw", "house")
model <- readRDS(file.path(fit_dir, "model.rds"))
results <- readRDS(file.path(fit_dir, "results.rds"))
prepared <- prepare_likelihood(model)
theta_hat <- results$coefficients
se_model <- sqrt(diag(results$inverse_hessian))[names(theta_hat)]
hessian <- solve(results$inverse_hessian[names(theta_hat), names(theta_hat)])
factor_house <- chol((hessian + t(hessian)) / 2)
primes <- HALTON_PRIMES[seq_len(prepared$K_r)]
prepared_light <- prepared
prepared_light$Z <- NULL
no_shift <- matrix(0, 1, length(primes), dimnames = list(NULL, primes))
unshifted_session <- replicate_maxima(1, no_shift, primes, prepared$n_draws,
                                      prepared$n_experts, list(house = prepared_light),
                                      list(list(house = theta_hat)), list(house = factor_house))
unshifted <- unshifted_session$maxima$house
check(paste0("the session's peak memory is recorded (",
             signif(unshifted_session$peak_gb, 2), " GB)"),
      is.finite(unshifted_session$peak_gb) && unshifted_session$peak_gb > 0)
check(paste0("without a shift, the log-likelihood at the estimate is the fit's (gap ",
             signif(abs(unshifted$log_likelihood_start - results$fit$log_likelihood), 2), ")"),
      abs(unshifted$log_likelihood_start - results$fit$log_likelihood) < 1e-8)
check(paste0("without a shift, the maximum is the reported one (largest move ",
             signif(max(abs(unshifted$theta - theta_hat) / se_model), 2),
             " model standard errors)"),
      unshifted$converged && max(abs(unshifted$theta - theta_hat) / se_model) < 0.01)
# One iteration per run of BFGS, on draws shifted by a half: it starts again
# twice
half_shift <- matrix(0.5, 1, length(primes), dimnames = list(NULL, primes))
one_iteration <- replicate_maxima(1, half_shift, primes, prepared$n_draws,
                                  prepared$n_experts, list(house = prepared_light),
                                  list(list(house = theta_hat)), list(house = factor_house),
                                  max_iterations = 1)$maxima$house
check(paste0("with one iteration per run of BFGS it starts again twice (restarts ",
             one_iteration$restarts, ")"),
      identical(one_iteration$restarts, 2) && one_iteration$iterations >= 3)
# A fit whose data give no likelihood: its error is returned, the other fit
# goes on
broken <- prepared_light
broken$X_long[1, 1] <- NA
with_error <- replicate_maxima(1, half_shift, primes, prepared$n_draws, prepared$n_experts,
                               list(broken = broken, house = prepared_light),
                               list(list(broken = theta_hat, house = theta_hat)),
                               list(broken = factor_house, house = factor_house))$maxima
check(paste0("an error in one fit is returned as such (", with_error$broken$error,
             ") and the other fit converges"),
      !is.na(with_error$broken$error) && isFALSE(with_error$broken$converged) &&
        is.null(with_error$broken$theta) && isTRUE(with_error$house$converged))
rm(model, prepared, prepared_light, broken)

# 2. replicates.rds of both arms ----------------------------------------------------
spread <- readRDS(file.path(RESULTS_DIR, "spread.rds"))
explained <- readRDS(file.path(RESULTS_DIR, "explained.rds"))
for (arm_name in ARMS) {
  est_dir <- file.path(MODELS_DIR, arm_name)
  replicates <- readRDS(file.path(est_dir, "replicates.rds"))
  n_replicates <- replicates$n_replicates
  # (a) The shifts of the seed, and the fits on the drive
  set.seed(REPLICATE_SEED)
  shifts_expected <- matrix(runif(n_replicates * ncol(replicates$shifts)), n_replicates,
                            ncol(replicates$shifts))
  check(paste0(arm_name, ": the shifts are those of the seed"),
        identical(unname(replicates$shifts), shifts_expected))
  results_arm <- list()
  same_fits <- TRUE
  for (fit_name in replicates$fits) {
    results_arm[[fit_name]] <- readRDS(file.path(est_dir, fit_name, "results.rds"))
    same_fits <- same_fits &&
      identical(replicates$fingerprints[[fit_name]], results_arm[[fit_name]]$fingerprint)
  }
  check(paste0(arm_name, ": the replicates are of the fits on the drive"), same_fits)
  check(paste0(arm_name, ": the peak memory of every session is recorded (at most ",
               signif(max(replicates$peak_gb_main, replicates$peak_gb_sessions), 2), " GB)"),
        length(replicates$peak_gb_sessions) == n_replicates &&
          all(is.finite(c(replicates$peak_gb_main, replicates$peak_gb_sessions))) &&
          all(c(replicates$peak_gb_main, replicates$peak_gb_sessions) > 0))
  check(paste0(arm_name, ": every maximum converged, no lower than its start"),
        all(replicates$maxima$converged) &&
          all(replicates$maxima$log_likelihood >= replicates$maxima$log_likelihood_start - 1e-8))
  # (b) Each maximum on its draws, built here from z_all: one row per expert x
  # draw, one column per prime, (u + shift) mod 1 of mlogit's sequence, so that
  # prepare_likelihood() lays them out, not replicate_maxima()
  n_draws <- replicates$n_draws
  largest_ll_gap <- 0
  largest_scaled_gradient <- 0
  for (replicate in seq_len(n_replicates)) {
    z_all <- NULL
    for (fit_name in replicates$fits) {
      model <- readRDS(file.path(est_dir, fit_name, "model.rds"))
      if (is.null(z_all)) {
        n_experts <- length(unique(idx(model)$resp_uid))
        z_all <- matrix(NA_real_, n_draws * n_experts, ncol(replicates$shifts))
        for (k in seq_len(ncol(replicates$shifts))) {
          prime <- as.numeric(colnames(replicates$shifts)[k])
          z_all[, k] <- qnorm((mlogit:::halton(prime, n_draws * n_experts, 100) +
                                 replicates$shifts[replicate, k]) %% 1)
        }
      }
      prepared_here <- prepare_likelihood(model, z_all = z_all)
      theta_r <- replicates$thetas[[fit_name]][replicate + 1, ]
      at_maximum <- simulated_likelihood(theta_r, prepared_here)
      saved_ll <- replicates$maxima$log_likelihood[replicates$maxima$fit == fit_name &
                                                     replicates$maxima$replicate == replicate]
      gradient <- colSums(at_maximum$scores)[names(theta_r)]
      inverse <- results_arm[[fit_name]]$inverse_hessian[names(theta_r), names(theta_r)]
      largest_ll_gap <- max(largest_ll_gap, abs(at_maximum$log_likelihood - saved_ll))
      largest_scaled_gradient <- max(largest_scaled_gradient,
                                     as.numeric(t(gradient) %*% inverse %*% gradient))
    }
  }
  check(paste0(arm_name, ": on the draws built here, every replicate's log-likelihood is ",
               "the saved one (largest gap ", signif(largest_ll_gap, 2), ")"),
        largest_ll_gap < 1e-8)
  check(paste0(arm_name, ": there every replicate's gradient is near 0 (largest scaled ",
               "gradient ", signif(largest_scaled_gradient, 2), ")"),
        largest_scaled_gradient < 1e-5)
  # (c) Every measure at every replicate, from pair_variances(): Var(eta_a -
  # eta_b) as a sum over the columns of L, not from L L'. For a pair with the
  # heat pump it is the taste's variance; a correlation is
  # (V_a + V_b - V_ab) / (2 sqrt(V_a V_b)).
  outcomes <- results_arm$main$outcomes
  pairs <- outcome_pairs(outcomes)
  variance_of <- list()
  for (fit_name in replicates$fits) {
    elements <- l_elements(results_arm[[fit_name]])
    variance_of[[fit_name]] <- pair_variances(replicates$thetas[[fit_name]][, elements,
                                                                            drop = FALSE],
                                              results_arm[[fit_name]], pairs)
  }
  with_reference <- function(technology) {
    which(pairs$technology_1 == technology & pairs$technology_2 == REFERENCE_OPTION)
  }
  expected <- tibble()
  for (replicate in 0:n_replicates) {
    row <- replicate + 1
    for (fit_name in REPLICATE_SPREAD_FITS) {
      V <- variance_of[[fit_name]]
      for (technology in setdiff(outcomes, REFERENCE_OPTION)) {
        expected <- bind_rows(expected, tibble(
          fit = fit_name, measure = "sd", technology_1 = technology,
          technology_2 = REFERENCE_OPTION, replicate = replicate,
          value_here = sqrt(V[row, with_reference(technology)])))
      }
      for (m in seq_len(nrow(pairs))) {
        if (pairs$technology_2[m] != REFERENCE_OPTION) {
          v_a <- V[row, with_reference(pairs$technology_1[m])]
          v_b <- V[row, with_reference(pairs$technology_2[m])]
          expected <- bind_rows(expected, tibble(
            fit = fit_name, measure = "correlation", technology_1 = pairs$technology_1[m],
            technology_2 = pairs$technology_2[m], replicate = replicate,
            value_here = (v_a + v_b - V[row, m]) / (2 * sqrt(v_a * v_b))))
        }
      }
    }
    for (k in seq_len(nrow(REPLICATE_COMPARISONS))) {
      for (technology in setdiff(outcomes, REFERENCE_OPTION)) {
        position <- with_reference(technology)
        expected <- bind_rows(expected, tibble(
          fit = REPLICATE_COMPARISONS$comparison[k], measure = "share (a)",
          technology_1 = technology, technology_2 = REFERENCE_OPTION, replicate = replicate,
          value_here = 1 - variance_of[[REPLICATE_COMPARISONS$large[k]]][row, position] /
            variance_of[[REPLICATE_COMPARISONS$small[k]]][row, position]))
      }
    }
    for (technology in setdiff(outcomes, REFERENCE_OPTION)) {
      expected <- bind_rows(expected, tibble(
        fit = "main", measure = "variance", technology_1 = technology,
        technology_2 = REFERENCE_OPTION, replicate = replicate,
        value_here = variance_of$main[row, with_reference(technology)]))
    }
  }
  joined <- replicates$measures %>%
    full_join(expected, by = c("fit", "measure", "technology_1", "technology_2", "replicate"))
  check(paste0(arm_name, ": every measure at every replicate is the one computed here ",
               "(", nrow(joined), " values, largest gap ",
               signif(max(abs(joined$value - joined$value_here)), 2), ")"),
        nrow(joined) == nrow(replicates$measures) && nrow(joined) == nrow(expected) &&
          max(abs(joined$value - joined$value_here)) < 1e-10)
  # (d) The replicates move every measure, and at the reported maximum each
  # is 08's or 09's estimate
  spread_rows <- replicates$measures %>%
    group_by(fit, measure, technology_1, technology_2) %>%
    summarise(sd_replicates = sd(value), .groups = "drop")
  check(paste0(arm_name, ": the replicates move every measure (smallest standard ",
               "deviation ", signif(min(spread_rows$sd_replicates), 2), ")"),
        all(spread_rows$sd_replicates > 0))
  estimates_08_09 <- bind_rows(
    spread$measures %>%
      filter(arm == arm_name, measure %in% c("sd", "correlation")) %>%
      transmute(fit = model, measure, technology_1, technology_2, estimate),
    explained$explained %>%
      filter(arm == arm_name, measure == "share_residual",
             technology_2 == REFERENCE_OPTION) %>%
      transmute(fit = comparison, measure = "share (a)", technology_1, technology_2,
                estimate),
    explained$explained %>%
      filter(arm == arm_name, comparison == "house_main", measure == "var_larger",
             technology_2 == REFERENCE_OPTION) %>%
      transmute(fit = "main", measure = "variance", technology_1, technology_2, estimate)
  )
  at_reported <- replicates$measures %>%
    filter(replicate == 0) %>%
    full_join(estimates_08_09, by = c("fit", "measure", "technology_1", "technology_2"))
  check(paste0(arm_name, ": at the reported maximum every measure is 08's or 09's estimate (",
               nrow(at_reported), " rows, largest gap ",
               signif(max(abs(at_reported$value - at_reported$estimate)), 2), ")"),
        nrow(at_reported) == nrow(estimates_08_09) &&
          max(abs(at_reported$value - at_reported$estimate)) < 1e-10)
}

# 3. Sections 21 and 22 of the check file on copies -------------------------------
#' A copy of the run's files, paper/ of the synthetic folder, in copy_dir
copy_run <- function(copy_dir) {
  unlink(copy_dir, recursive = TRUE)
  dir.create(copy_dir, recursive = TRUE)
  # file.copy(recursive = TRUE): the folder with everything in it
  file.copy(file.path(synthetic_dir, PAPER_FOLDER), copy_dir, recursive = TRUE)
  copy_dir
}

#' The check file run on a copy; the folders of the synthetic run come back
#' afterwards, as check_results.R sources setup.R with the copy's folder
#' (EES_SYNTHETIC_DIR). Returns the lines of the check file and the check
#' script's environment, for its format_small() and print_table().
run_check_file <- function(copy_dir) {
  Sys.setenv(EES_SYNTHETIC_DIR = copy_dir)
  check_env <- new.env()
  source(file.path("R_paper", "check_results.R"), encoding = "UTF-8", local = check_env)
  check_file <- CHECK_FILE
  Sys.setenv(EES_SYNTHETIC_DIR = synthetic_dir)
  source(file.path("R_paper", "setup.R"))
  stopifnot(startsWith(check_file, copy_dir))
  list(printed = readLines(check_file, encoding = "UTF-8"), env = check_env)
}

#' The lines of a section of a check file, from its heading to the next
section_lines <- function(printed, number) {
  heading <- which(str_detect(printed, paste0("^-- ", number, "\\. ")))[1]
  ends <- which(str_detect(printed, "^-- |^=+ "))
  end <- ends[ends > heading][1]
  if (is.na(end)) {
    end <- length(printed) + 1
  }
  printed[seq(heading + 1, end - 1)]
}

#' Whether the lines of a printed table appear in `lines`, one after another
table_found <- function(lines, table_lines) {
  first <- which(lines == table_lines[1])
  for (position in first) {
    rows <- position + seq_along(table_lines) - 1
    if (max(rows) <= length(lines) && identical(lines[rows], table_lines)) {
      return(TRUE)
    }
  }
  FALSE
}

#' The file names below a copy, as config.R would make them
in_copy <- function(copy_dir, path) {
  file.path(copy_dir, substring(path, nchar(synthetic_dir) + 2))
}

#' Section 22's tables and lines, as the check file must print them, computed
#' here from the copy's files: the rows of the verdict per arm, the verdict,
#' the largest row, the element of L, Model 2's variances, the coefficients and
#' the maxima
#' Section 22 as computed here from a copy's files. absolute: the last diagonal
#' element of L enters the coefficient table by its absolute value, as section
#' 22 takes it, the likelihood not changing with its sign (the rule of
#' decisions 29.7); FALSE only to show that a planted sign flip moves the table
expected_section_22 <- function(copy_dir, format_small, print_table, absolute = TRUE) {
  spread_copy <- readRDS(in_copy(copy_dir, file.path(RESULTS_DIR, "spread.rds")))
  explained_copy <- readRDS(in_copy(copy_dir, file.path(RESULTS_DIR, "explained.rds")))
  rows <- tibble()
  coefficient_rows <- tibble()
  maxima_rows <- tibble()
  element <- NULL
  for (arm_name in ARMS) {
    est_dir <- in_copy(copy_dir, file.path(MODELS_DIR, arm_name))
    replicates <- readRDS(file.path(est_dir, "replicates.rds"))
    rows_arm <- bind_rows(
      spread_copy$measures %>%
        filter(arm == arm_name, measure %in% c("sd", "correlation")) %>%
        transmute(fit = model, measure, technology_1, technology_2, estimate, se = draw_sd),
      explained_copy$explained %>%
        filter(arm == arm_name, measure == "share_residual",
               technology_2 == REFERENCE_OPTION) %>%
        transmute(fit = comparison, measure = "share (a)", technology_1, technology_2,
                  estimate, se = draw_sd),
      explained_copy$explained %>%
        filter(arm == arm_name, comparison == "house_main", measure == "var_larger",
               technology_2 == REFERENCE_OPTION) %>%
        transmute(fit = "main", measure = "variance", technology_1, technology_2,
                  estimate, se = draw_sd)
    )
    per_row <- replicates$measures %>%
      group_by(fit, measure, technology_1, technology_2) %>%
      summarise(estimates = sum(!is.na(value)), sd_replicates = sd(value, na.rm = TRUE),
                .groups = "drop")
    rows <- bind_rows(rows, rows_arm %>%
                        inner_join(per_row,
                                   by = c("fit", "measure", "technology_1", "technology_2")) %>%
                        mutate(arm = arm_name, ratio = sd_replicates / se,
                               below = ratio < REPLICATE_BAR, n_draws = replicates$n_draws))
    for (fit_name in replicates$fits) {
      fit_maxima <- replicates$maxima %>%
        filter(fit == fit_name) %>%
        arrange(replicate)
      kept <- c(TRUE, fit_maxima$converged)
      theta_rows <- replicates$thetas[[fit_name]][kept, , drop = FALSE]
      fit_results <- readRDS(file.path(est_dir, fit_name, "results.rds"))
      last_random <- tail(fit_results$random$name, 1)
      last_diagonal <- paste0("chol.", last_random, ":", last_random)
      if (absolute && last_diagonal %in% colnames(theta_rows)) {
        theta_rows[, last_diagonal] <- abs(theta_rows[, last_diagonal])
      }
      se_fit <- readRDS(file.path(est_dir, fit_name, "jackknife.rds"))$se
      ratios <- c()
      for (parameter in colnames(theta_rows)) {
        ratios[parameter] <- sd(theta_rows[, parameter]) /
          se_fit$se_jackknife[se_fit$parameter == parameter]
      }
      coefficient_rows <- bind_rows(coefficient_rows, tibble(
        arm = arm_name, fit = fit_name, coefficients = length(ratios),
        median_ratio = format_small(median(ratios), 2),
        largest_ratio = format_small(max(ratios), 2),
        largest_coefficient = names(ratios)[which.max(ratios)]))
      converged_rows <- fit_maxima %>%
        filter(converged)
      maxima_rows <- bind_rows(maxima_rows, tibble(
        arm = arm_name, fit = fit_name,
        converged = paste(nrow(converged_rows), "of", nrow(fit_maxima)),
        restarts = sum(converged_rows$restarts),
        gradients = median(converged_rows$iterations),
        largest_scaled_gradient = formatC(max(converged_rows$scaled_gradient), format = "e",
                                          digits = 1),
        minutes = formatC(sum(fit_maxima$minutes), format = "f", digits = 1),
        log_likelihood = formatC(fit_results$fit$log_likelihood, format = "f", digits = 2),
        sd_log_likelihood = format_small(sd(c(fit_results$fit$log_likelihood,
                                              converged_rows$log_likelihood)), 2),
        errors = sum(!is.na(fit_maxima$error))))
      if (arm_name == THIN_CHECK$arm && fit_name == THIN_CHECK$fit) {
        values <- theta_rows[, THIN_CHECK$element]
        se_element <- se_fit$se_jackknife[se_fit$parameter == THIN_CHECK$element]
        element <- paste0(
          "   The element of L of Model 2 in arm ", THIN_CHECK$arm, " in the row of the gas ",
          "or oil heating and the column of district heating: ", format_small(values[1], 3),
          "; standard deviation over its ", length(values), " estimates ",
          format_small(sd(values), 2), ", se ", format_small(se_element, 3), ", ratio ",
          format_small(sd(values) / se_element, 2))
      }
    }
  }
  verdict_rows <- rows %>%
    filter(measure != "variance")
  tables <- list()
  for (arm_name in ARMS) {
    tables[[arm_name]] <- capture.output(print_table(
      verdict_rows %>%
        filter(arm == arm_name) %>%
        transmute(fit, measure, technology_1, technology_2,
                  estimate = format_small(estimate, 3), estimates,
                  sd_replicates = format_small(sd_replicates, 2), se = format_small(se, 3),
                  ratio = format_small(ratio, 2), bar = if_else(below, "", "*"))))
  }
  largest <- verdict_rows %>%
    arrange(desc(ratio)) %>%
    slice(1)
  list(
    verdict_rows = verdict_rows, tables = tables,
    below = sum(verdict_rows$below), n_rows = nrow(verdict_rows),
    largest = largest, factor = (largest$ratio / REPLICATE_BAR)^2,
    element = element,
    variances = capture.output(print_table(
      rows %>%
        filter(measure == "variance") %>%
        transmute(arm, option = technology_1, estimate = format_small(estimate, 3), estimates,
                  sd_replicates = format_small(sd_replicates, 2), se = format_small(se, 3),
                  ratio = format_small(ratio, 2), bar = if_else(below, "", "*")))),
    coefficients = capture.output(print_table(coefficient_rows)),
    maxima = capture.output(print_table(maxima_rows))
  )
}

#' Sets the replicates' values of one row of a copy so that the standard
#' deviation of its five estimates is target, the reported value kept:
#' reported + target x (1, -1, 1, -1) has the standard deviation target
plant_row <- function(replicates, fit_name, measure_name, technology, target) {
  rows <- which(replicates$measures$fit == fit_name &
                  replicates$measures$measure == measure_name &
                  replicates$measures$technology_1 == technology &
                  replicates$measures$technology_2 == REFERENCE_OPTION)
  stopifnot(length(rows) == replicates$n_replicates + 1)
  reported <- replicates$measures$value[rows][replicates$measures$replicate[rows] == 0]
  for (replicate in seq_len(replicates$n_replicates)) {
    row <- rows[replicates$measures$replicate[rows] == replicate]
    replicates$measures$value[row] <- reported + target * (-1)^(replicate + 1)
  }
  replicates
}

# (a) Rows planted at 0.15 and 0.05 of their jackknife standard error, and one
# at a standard deviation of 1.23e-7 ------------------------------------------------
copy_a <- copy_run(file.path(synthetic_dir, "test_replicate_draws_a"))
replicates_file_a <- in_copy(copy_a, file.path(MODELS_DIR, "fw", "replicates.rds"))
replicates_a <- readRDS(replicates_file_a)
spread_a <- readRDS(in_copy(copy_a, file.path(RESULTS_DIR, "spread.rds")))
technologies_fw <- sort(setdiff(unique(replicates_a$measures$technology_1), REFERENCE_OPTION))
se_of <- function(technology) {
  spread_a$measures$draw_sd[spread_a$measures$arm == "fw" & spread_a$measures$model == "house" &
                              spread_a$measures$measure == "sd" &
                              spread_a$measures$technology_1 == technology]
}
planted_high <- technologies_fw[1]
planted_low <- technologies_fw[2]
planted_small <- technologies_fw[3]
replicates_a <- plant_row(replicates_a, "house", "sd", planted_high, 0.15 * se_of(planted_high))
replicates_a <- plant_row(replicates_a, "house", "sd", planted_low, 0.05 * se_of(planted_low))
replicates_a <- plant_row(replicates_a, "house_main", "share (a)", planted_small, 1.23e-7)
# The sign of the last diagonal element of L flipped in the first replicate
# that converged, in the fit of arm fw where that element lies farthest from 0
# in its jackknife standard error: the likelihood does not change with its
# sign, so section 22 compares it by its absolute value (the rule of decisions
# 29.7), and the flip must not move the coefficient table
flip_distance <- c()
for (fit_name in replicates_a$fits) {
  fit_dir_a <- in_copy(copy_a, file.path(MODELS_DIR, "fw", fit_name))
  last_random <- tail(readRDS(file.path(fit_dir_a, "results.rds"))$random$name, 1)
  last_diagonal <- paste0("chol.", last_random, ":", last_random)
  se_fit <- readRDS(file.path(fit_dir_a, "jackknife.rds"))$se
  flip_distance[fit_name] <- abs(replicates_a$thetas[[fit_name]][1, last_diagonal]) /
    se_fit$se_jackknife[se_fit$parameter == last_diagonal]
}
flip_fit <- names(flip_distance)[which.max(flip_distance)]
if (max(flip_distance) < 3) {
  stop("No fit of arm fw has its last diagonal element of L 3 jackknife standard errors ",
       "from 0, so a flipped sign would not show: plant the flip another way")
}
flip_random <- tail(readRDS(in_copy(copy_a, file.path(MODELS_DIR, "fw", flip_fit,
                                                      "results.rds")))$random$name, 1)
flip_parameter <- paste0("chol.", flip_random, ":", flip_random)
flip_maxima <- replicates_a$maxima %>%
  filter(fit == flip_fit) %>%
  arrange(replicate)
# The thetas hold the reported estimate in row 1 and replicate r in row r + 1
flip_row <- 1 + which(flip_maxima$converged)[1]
replicates_a$thetas[[flip_fit]][flip_row, flip_parameter] <-
  -replicates_a$thetas[[flip_fit]][flip_row, flip_parameter]
saveRDS(replicates_a, replicates_file_a)
run_a <- run_check_file(copy_a)
format_small <- run_a$env$format_small
print_table <- run_a$env$print_table
section_a <- section_lines(run_a$printed, "22")
expected_a <- expected_section_22(copy_a, format_small, print_table)
cat("\nSection 22 on copy (a):\n")
for (arm_name in ARMS) {
  head_line <- paste0("   Arm ", arm_name, ": replicates.rds written")
  arm_head <- section_a[startsWith(section_a, head_line)]
  check(paste0("22 (a): the head line of arm ", arm_name, " counts its replicates and draws"),
        length(arm_head) == 1 &&
          str_detect(arm_head, fixed(paste0(", ", N_REPLICATES, " replicates on ",
                                            format(N_DRAWS_FINAL, big.mark = ","),
                                            " draws per expert"))))
  check(paste0("22 (a): the table of arm ", arm_name, " as computed here"),
        table_found(section_a, expected_a$tables[[arm_name]]))
}
# The planted rows, in the table of arm fw: the lines between "   fw:" and
# "   nofw:"
fw_block <- section_a[seq(which(section_a == "   fw:") + 1, which(section_a == "   nofw:") - 1)]
planted_line <- function(fit_name, measure_name, technology) {
  fw_block[str_detect(fw_block, paste0("^ *", fit_name, " ")) &
             str_detect(fw_block, fixed(paste0(" ", measure_name, " "))) &
             str_detect(fw_block, fixed(paste0(" ", technology, " ")))]
}
line_high <- planted_line("house", "sd", planted_high)
line_low <- planted_line("house", "sd", planted_low)
line_small <- planted_line("house_main", "share (a)", planted_small)
check("22 (a): the row planted at 0.15 prints its ratio and *",
      length(line_high) == 1 && str_detect(line_high, " 5 .* 0\\.15 +\\* *$"))
check("22 (a): the row planted at 0.05 prints its ratio and no *",
      length(line_low) == 1 && str_detect(line_low, " 5 .* 0\\.05 *$"))
check("22 (a): a standard deviation of 1.23e-7 prints in scientific notation",
      length(line_small) == 1 && str_detect(line_small, fixed(" 1.2e-07 ")))
verdict_a <- paste0("   The verdict (decisions 27.5.2): ", expected_a$below, " of ",
                    expected_a$n_rows, " rows below ", REPLICATE_BAR,
                    " in arm fw and arm nofw; NOT STABLE")
check(paste0("22 (a): the verdict, ", expected_a$below, " of ", expected_a$n_rows,
             " rows below the bar, NOT STABLE"),
      verdict_a %in% section_a)
largest_a <- paste0("   The largest: ", expected_a$largest$arm, ", ", expected_a$largest$fit,
                    ", ", expected_a$largest$measure, " ", expected_a$largest$technology_1,
                    " / ", expected_a$largest$technology_2, ", ",
                    format_small(expected_a$largest$ratio, 2), " standard errors; below ",
                    REPLICATE_BAR, " with about ",
                    format(signif(expected_a$factor, 2), big.mark = ",", scientific = FALSE),
                    " times the draws, about ",
                    format(signif(expected_a$factor * expected_a$largest$n_draws, 2),
                           big.mark = ",", scientific = FALSE),
                    " per expert, if the standard deviation falls with the square root of ",
                    "the draws (with these draws it usually falls faster, so this errs on ",
                    "the side of more draws)")
check("22 (a): the largest row and its factor of draws", largest_a %in% section_a)
check("22 (a): the element of L as computed here", expected_a$element %in% section_a)
check("22 (a): Model 2's variances as computed here",
      table_found(section_a, expected_a$variances))
check("22 (a): every coefficient's ratio per fit as computed here",
      table_found(section_a, expected_a$coefficients))
# The flip moves the table where the sign enters, so the check above shows
# that section 22 takes the absolute value
expected_a_signed <- expected_section_22(copy_a, format_small, print_table,
                                         absolute = FALSE)
check(paste0("22 (a): the sign flipped in a replicate of ", flip_fit, " (", flip_parameter,
             ", ", round(max(flip_distance), 1), " se from 0) moves the coefficient table ",
             "only where the sign enters, and section 22 takes the absolute value"),
      !identical(expected_a_signed$coefficients, expected_a$coefficients) &&
        !table_found(section_a, expected_a_signed$coefficients))
check("22 (a): the maxima as computed here", table_found(section_a, expected_a$maxima))

# Section 21 on the same copy: the element of L and Model 2's variances of both
# runs, in the final run's jackknife standard errors
section_21 <- section_lines(run_a$printed, "21")
element_runs <- list()
for (run_name in c("final", "drafts")) {
  models_dir <- if (run_name == "final") MODELS_DIR else DRAFTS_MODELS_DIR
  fit_dir_run <- in_copy(copy_a, file.path(models_dir, THIN_CHECK$arm, THIN_CHECK$fit))
  se_run <- readRDS(file.path(fit_dir_run, "jackknife.rds"))$se
  element_runs[[run_name]] <- c(
    estimate = unname(readRDS(file.path(fit_dir_run, "results.rds"))$coefficients[THIN_CHECK$element]),
    se = se_run$se_jackknife[se_run$parameter == THIN_CHECK$element])
}
element_21 <- paste0(
  "   The element of L of Model 2 in arm ", THIN_CHECK$arm, " in the row of the gas or oil ",
  "heating and the column of district heating: ",
  format_small(element_runs$drafts[["estimate"]], 3), " in the drafts, ",
  format_small(element_runs$final[["estimate"]], 3), " in the final run; it moves by ",
  formatC((element_runs$final[["estimate"]] - element_runs$drafts[["estimate"]]) /
            element_runs$final[["se"]], format = "f", digits = 2),
  " standard errors (se_final ", format_small(element_runs$final[["se"]], 3), ", se_drafts ",
  format_small(element_runs$drafts[["se"]], 3), ")")
check("21: the element of L of both runs as computed here", element_21 %in% section_21)
variances_runs <- list()
for (run_name in c("final", "drafts")) {
  results_dir <- if (run_name == "final") RESULTS_DIR else file.path(PAPER_DIR, "results")
  variances_runs[[run_name]] <- readRDS(in_copy(copy_a, file.path(results_dir,
                                                                  "explained.rds")))$explained %>%
    filter(comparison == "house_main", measure == "var_larger",
           technology_2 == REFERENCE_OPTION) %>%
    transmute(arm, technology_1, estimate, se = draw_sd)
}
variances_21 <- variances_runs$final %>%
  inner_join(variances_runs$drafts, by = c("arm", "technology_1"),
             suffix = c("_final", "_drafts")) %>%
  mutate(move_se = (estimate_final - estimate_drafts) / se_final,
         stable = abs(move_se) < 0.1)
check("21: Model 2's variances of both runs as computed here",
      table_found(section_21, capture.output(print_table(
        variances_21 %>%
          transmute(arm, option = technology_1, drafts = format_small(estimate_drafts, 3),
                    final = format_small(estimate_final, 3),
                    move_se = formatC(move_se, format = "f", digits = 2),
                    se_drafts = format_small(se_drafts, 3), se_final = format_small(se_final, 3),
                    bar = if_else(stable, "", "*"))))))
trigger_21 <- variances_21 %>%
  filter(arm == THIN_CHECK$arm, technology_1 == "Gas- oder Ölheizung")
check("21: the trigger's line as computed here",
      paste0("   The trigger of decisions 26.2, the variance of the taste for the gas or oil ",
             "heating in arm ", THIN_CHECK$arm, ", moves by ",
             formatC(trigger_21$move_se, format = "f", digits = 2), " standard errors",
             if (abs(trigger_21$move_se) < 0.1) ", within the bar" else ", above the bar of 0.1") %in%
        section_21)

# (b) One replicate that did not converge ------------------------------------------
# Model 1 of arm fw, replicate 2: no estimate there in its rows and in those of
# the comparisons that read it, as 11 saves it
copy_b <- copy_run(file.path(synthetic_dir, "test_replicate_draws_b"))
replicates_file_b <- in_copy(copy_b, file.path(MODELS_DIR, "fw", "replicates.rds"))
replicates_b <- readRDS(replicates_file_b)
not_converged <- replicates_b$maxima$fit == "house" & replicates_b$maxima$replicate == 2
replicates_b$maxima$converged[not_converged] <- FALSE
replicates_b$measures$value[replicates_b$measures$fit %in% c("house", "house_main",
                                                             "house_facts") &
                              replicates_b$measures$replicate == 2] <- NA
saveRDS(replicates_b, replicates_file_b)
run_b <- run_check_file(copy_b)
section_b <- section_lines(run_b$printed, "22")
expected_b <- expected_section_22(copy_b, format_small, print_table)
cat("\nSection 22 on copy (b):\n")
# The rows that read Model 1 of arm fw: its own, and two comparisons of 09
model_1_rows <- expected_b$verdict_rows %>%
  filter(arm == "fw", fit %in% c("house", "house_main", "house_facts"))
check("22 (b): the table of arm fw, 4 estimates in the rows of Model 1",
      table_found(section_b, expected_b$tables$fw) && nrow(model_1_rows) > 0 &&
        all(model_1_rows$estimates == 4))
check("22 (b): the maxima count 3 of 4 for Model 1 of arm fw",
      table_found(section_b, expected_b$maxima) &&
        any(str_detect(section_b, "^ *fw +house +3 of 4 ")))
check("22 (b): the verdict is not taken",
      any(startsWith(section_b, paste0("   The verdict (decisions 27.5.2): ", expected_b$below,
                                       " of ", expected_b$n_rows, " rows below ",
                                       REPLICATE_BAR, " in arm fw and arm nofw; NOT TAKEN"))))

# (c) Arm nofw's replicates of another fit, and arm fw's spread.rds of another
# copy of a fit: both arms left out, and no verdict ----------------------------
copy_c <- copy_run(file.path(synthetic_dir, "test_replicate_draws_c"))
replicates_file_c <- in_copy(copy_c, file.path(MODELS_DIR, "nofw", "replicates.rds"))
replicates_c <- readRDS(replicates_file_c)
replicates_c$fingerprints[["house"]] <- "another fit"
saveRDS(replicates_c, replicates_file_c)
spread_file_c <- in_copy(copy_c, file.path(RESULTS_DIR, "spread.rds"))
spread_c <- readRDS(spread_file_c)
spread_c$fingerprints$fw$house <- "another copy"
saveRDS(spread_c, spread_file_c)
run_c <- run_check_file(copy_c)
section_c <- section_lines(run_c$printed, "22")
cat("\nSection 22 on copy (c):\n")
check("22 (c): arm nofw is left out, its replicates of another fit",
      paste0("   Arm nofw: left out, as these are not of the fits on the drive: the ",
             "replicates of house") %in% section_c)
check("22 (c): arm fw is left out, its spread.rds of another fit",
      paste0("   Arm fw: left out, as these are not of the fits on the drive: spread.rds's ",
             "house") %in% section_c)
check("22 (c): no verdict, the section says why, and it does not fail",
      !any(str_detect(section_c, "The verdict")) &&
        paste0("   No verdict (decisions 27.5.2): no arm has replicates of the fits on the ",
               "drive") %in% section_c &&
        !any(str_detect(section_c, "could not be shown")))

# (d) Every replicate near the reported estimate: STABLE -----------------------
copy_d <- copy_run(file.path(synthetic_dir, "test_replicate_draws_d"))
for (arm_name in ARMS) {
  replicates_file_d <- in_copy(copy_d, file.path(MODELS_DIR, arm_name, "replicates.rds"))
  replicates_d <- readRDS(replicates_file_d)
  reported <- replicates_d$measures %>%
    filter(replicate == 0) %>%
    select(fit, measure, technology_1, technology_2, reported = value)
  replicates_d$measures <- replicates_d$measures %>%
    left_join(reported, by = c("fit", "measure", "technology_1", "technology_2")) %>%
    mutate(value = reported + 1e-3 * (value - reported)) %>%
    select(-reported)
  saveRDS(replicates_d, replicates_file_d)
}
run_d <- run_check_file(copy_d)
section_d <- section_lines(run_d$printed, "22")
expected_d <- expected_section_22(copy_d, format_small, print_table)
cat("\nSection 22 on copy (d):\n")
check(paste0("22 (d): every row below the bar, STABLE (", expected_d$below, " of ",
             expected_d$n_rows, ")"),
      expected_d$below == expected_d$n_rows &&
        paste0("   The verdict (decisions 27.5.2): ", expected_d$n_rows, " of ",
               expected_d$n_rows, " rows below ", REPLICATE_BAR, " in arm fw and arm nofw; ",
               "STABLE") %in% section_d)
check("22 (d): no factor of draws where every row is below the bar",
      any(startsWith(section_d, "   The largest: ")) &&
        !any(str_detect(section_d, "times the draws")))

# 4. A fit whose call names no Halton draws -------------------------------------
#' A copy whose first fit of the replicates in arm_name has halton = NULL in
#' its call, as a fit on pseudo-random draws would, and no replicates.rds in
#' that arm, so that 11 computes them anew rather than loading them
copy_without_halton <- function(copy_dir, arm_name) {
  copy_run(copy_dir)
  model_file <- in_copy(copy_dir, file.path(MODELS_DIR, arm_name, REPLICATE_FITS[1],
                                            "model.rds"))
  model_copy <- readRDS(model_file)
  model_copy$call$halton <- NULL
  saveRDS(model_copy, model_file)
  file.remove(in_copy(copy_dir, file.path(MODELS_DIR, arm_name, "replicates.rds")))
  copy_dir
}

# (e) replicate_draws() stops at it
copy_e <- copy_without_halton(file.path(synthetic_dir, "test_replicate_draws_e"), "nofw")
Sys.setenv(EES_SYNTHETIC_DIR = copy_e)
source(file.path("R_paper", "setup.R"))
error_e <- tryCatch({
  replicate_draws("nofw")
  "no error"
}, error = function(e) conditionMessage(e))
Sys.setenv(EES_SYNTHETIC_DIR = synthetic_dir)
source(file.path("R_paper", "setup.R"))
cat("\nA fit whose call names no Halton draws:\n")
check(paste0("(e) replicate_draws() stops at it (", error_e, ")"),
      str_detect(error_e, fixed(paste0("fit ", REPLICATE_FITS[1], ": not estimated on ",
                                       "mlogit's Halton draws"))))

# (f) run_all.R from 11, where 11 fails in arm fw: the check file is written,
# and the run stops after it, naming 11's log. system2(stdout = TRUE): the
# output's lines, with the exit status as the attribute "status" where it is
# not 0.
copy_f <- copy_without_halton(file.path(synthetic_dir, "test_replicate_draws_f"), "fw")
check_file_f <- in_copy(copy_f, CHECK_FILE)
logs_f <- in_copy(copy_f, LOGS_DIR)
unlink(check_file_f)
unlink(file.path(logs_f, "run_all.log"))
Sys.setenv(EES_SYNTHETIC_DIR = copy_f)
output_f <- suppressWarnings(system2(file.path(R.home("bin"), "Rscript"),
                                     c(file.path("R_paper", "run_all.R"), "11"),
                                     stdout = TRUE, stderr = TRUE))
Sys.setenv(EES_SYNTHETIC_DIR = synthetic_dir)
run_all_log <- readLines(file.path(logs_f, "run_all.log"), encoding = "UTF-8")
log_11 <- file.path(logs_f, "11_replicate_draws.log")
check("(f) run_all.R stops, with an exit status other than 0",
      !is.null(attr(output_f, "status")) && attr(output_f, "status") != 0)
# The wording of run_all.R since dcd3c39 (2026-12-09), where a failure of 11,
# of 12 or of the test of the notes stops the run only at its end
check("(f) its log names 11's failure and its log, and that the run goes on",
      any(str_detect(run_all_log, fixed(paste0("11_replicate_draws failed: see ", log_11)))) &&
        any(str_detect(run_all_log, fixed("the run goes on, and stops at its end"))))
check("(f) the check file ran to its end, and the run stopped after it, naming 11's log",
      any(str_detect(run_all_log, "check_results")) &&
        any(str_detect(run_all_log, "      done in ")) &&
        any(str_detect(run_all_log, fixed(paste0("the run stops at its end, ",
                                                 "as 11_replicate_draws failed: see ",
                                                 log_11)))) &&
        !any(str_detect(run_all_log, "all done")))
check("(f) 11's log holds its error",
      file.exists(log_11) &&
        any(str_detect(readLines(log_11, encoding = "UTF-8"),
                       fixed("not estimated on mlogit's Halton draws"))))
section_f <- character(0)
if (file.exists(check_file_f)) {
  section_f <- section_lines(readLines(check_file_f, encoding = "UTF-8"), "22")
}
check("(f) the check file is written, and its section 22 says that arm fw has no replicates",
      paste0("   Arm fw: no replicates.rds, as 11_replicate_draws.R has not run in this ",
             "run") %in% section_f &&
        !any(str_detect(section_f, "could not be shown")))

# 5. Verdict ----------------------------------------------------------------------
if (length(failures) > 0) {
  stop(length(failures), " check(s) failed:\n", paste(failures, collapse = "\n"))
}
cat("All checks passed\n")
