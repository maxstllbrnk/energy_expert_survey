################################################################################
# test_pilot_check.R — the pilot of importance sampling: section 22b of the
#                      check file, and the branches of replicate_maxima() that
#                      only the pilot reaches
# Inputs : a synthetic final run with 11 in both arms, then the pilot in both
#          arms (11 with EES_IMPORTANCE_PILOT = 1), as R_paper/README.md says
# Outputs: one line per check in the log; five copies of the run's files with
#          planted cases, and the check file written on each, in
#          <synthetic folder>/test_pilot_check_<a to e>/. Stops at the end if a
#          check failed.
# Checks : (1) replicate_maxima() as the pilot runs it, on arm nofw's Model 1:
#          a fit without a start (its maximum on the plain draws of the set
#          did not converge) returns the error "no start", without proposals
#          or effective draws, while the other fit converges with its
#          proposals; with the tolerance at the modes below 0, every expert's
#          mode counts as off (the counter modes_off).
#          (2) Section 22b on five copies: (a) rows planted at 0.15 and 0.05
#          of their jackknife standard error, and one at a standard deviation
#          of 1.23e-7; 3 experts below 100 effective draws in one set and 2
#          modes off in another; the last diagonal element of L of one fit
#          with its sign changed in two sets: every table, count and line as
#          computed here, the planted rows with and without *, the verdict NOT
#          STABLE, the largest row and its factor of draws, the coefficients
#          with that element by its absolute value, and no expert's own
#          gradient or Newton steps; (b) one set without a start: "4 of 5", 1
#          error, 4 estimates in the rows it enters, NOT TAKEN; (c) arm
#          nofw's pilot of another version of the procedure and arm fw's pilot
#          started from other replicates on the plain draws: both arms left
#          out with their reasons, and no verdict; (d) every set near set 0:
#          STABLE, and no factor of draws; (e) 7 experts behind the effective
#          draws of a fit: the section stops and prints none of its medians.
################################################################################
# Run from the project root, in a session with CLAUDECODE=1 and
# EES_FINAL_DRAWS set as in the synthetic final run, after the pilot (some
# minutes):
#   Rscript R_paper/tests/test_pilot_check.R

source(file.path("R_paper", "setup.R"))
if (!USE_SYNTHETIC_DATA) {
  stop("R_paper/tests/test_pilot_check.R runs on synthetic data only")
}
if (is.na(N_DRAWS_FINAL)) {
  stop("Set EES_FINAL_DRAWS as in the synthetic final run: section 22b is tested on its files")
}
for (arm_name in ARMS) {
  pilot_file <- file.path(MODELS_DIR, arm_name, "replicates_importance.rds")
  if (!file.exists(pilot_file) || !identical(readRDS(pilot_file)$pilot_version, PILOT_VERSION)) {
    stop("Arm ", arm_name, ": no pilot of this version (", pilot_file, "): run ",
         "R_paper/run_all.R 11 with EES_IMPORTANCE_PILOT = 1 first")
  }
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

# 1. replicate_maxima() as the pilot runs it --------------------------------------
# Arm nofw's Model 1, on the estimation's draws (no shift), from its reported
# maximum, with its proposals built in the session as the pilot builds them
fit_dir <- file.path(MODELS_DIR, "nofw", "house")
model <- readRDS(file.path(fit_dir, "model.rds"))
results_house <- readRDS(file.path(fit_dir, "results.rds"))
se_house <- sqrt(diag(readRDS(file.path(fit_dir, "jackknife.rds"))$vcov))
prepared <- prepare_likelihood(model)
rm(model)
theta_hat <- results_house$coefficients
hessian <- solve(results_house$inverse_hessian[names(theta_hat), names(theta_hat)])
factor_house <- chol((hessian + t(hessian)) / 2)
prepared$Z <- NULL
prepared$weights <- NULL
primes <- HALTON_PRIMES[seq_len(prepared$K_r)]
no_shift <- matrix(0, 1, length(primes), dimnames = list(NULL, primes))
# A fit whose start is NULL, as replicate_draws() gives a set whose maximum on
# the plain draws did not converge; list() keeps a NULL element
session <- replicate_maxima(1, no_shift, primes, prepared$n_draws, prepared$n_experts,
                            list(house = prepared, no_start = prepared),
                            list(list(house = theta_hat, no_start = NULL)),
                            list(house = factor_house, no_start = factor_house),
                            se_by_fit = list(house = se_house, no_start = se_house))
no_start <- session$maxima$no_start
check(paste0("(1) a fit without a start returns the error \"no start\", without a maximum, ",
             "proposals or effective draws (", no_start$error, ")"),
      identical(no_start$error,
                "no start: the maximum on the plain draws of this set did not converge") &&
        is.null(no_start$theta) && isFALSE(no_start$converged) &&
        is.null(no_start$proposals) && is.null(no_start$effective))
with_start <- session$maxima$house
check(paste0("(1) the other fit converges, with its proposals (", with_start$proposals$modes_off,
             " modes off, a median of ", with_start$proposals$median_newton_steps,
             " Newton steps) and its effective draws"),
      isTRUE(with_start$converged) && identical(with_start$proposals$modes_off, 0L) &&
        with_start$proposals$median_newton_steps > 0 &&
        length(with_start$effective) == 4)
# The counter of the modes, forced above 0: with the tolerance below 0, every
# expert's mode counts as off. replicate_maxima() reads the tolerance where
# setup.R defined it, here; finally sets it back, also after an error.
saved_tolerance <- IMPORTANCE_MODE_TOLERANCE
session_off <- tryCatch({
  IMPORTANCE_MODE_TOLERANCE <- -1
  replicate_maxima(1, no_shift, primes, prepared$n_draws, prepared$n_experts,
                   list(house = prepared), list(list(house = theta_hat)),
                   list(house = factor_house), se_by_fit = list(house = se_house),
                   max_iterations = 1)
}, finally = {
  IMPORTANCE_MODE_TOLERANCE <- saved_tolerance
})
check(paste0("(1) with the tolerance below 0, every expert's mode counts as off (",
             session_off$maxima$house$proposals$modes_off, " of ", prepared$n_experts, ")"),
      identical(session_off$maxima$house$proposals$modes_off, as.integer(prepared$n_experts)) &&
        identical(IMPORTANCE_MODE_TOLERANCE, saved_tolerance))
rm(prepared, session, session_off)

# 2. Section 22b of the check file on copies ---------------------------------------
#' A copy of the run's files, paper/ of the synthetic folder, in copy_dir
#' (as in test_replicate_draws.R)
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

#' Section 22b's tables and lines, as the check file must print them, computed
#' here from the copy's files: per arm the rows of the verdict; the verdict,
#' the largest row and the medians; the element of L, Model 2's variances, the
#' coefficients (the last diagonal element of L by its absolute value), the
#' effective draws, the proposals and the maxima
expected_section_22b <- function(copy_dir, format_small, print_table) {
  spread_copy <- readRDS(in_copy(copy_dir, file.path(RESULTS_DIR, "spread.rds")))
  explained_copy <- readRDS(in_copy(copy_dir, file.path(RESULTS_DIR, "explained.rds")))
  keys <- c("fit", "measure", "technology_1", "technology_2")
  rows <- tibble()
  coefficient_rows <- tibble()
  effective_rows <- tibble()
  proposal_rows <- tibble()
  maxima_rows <- tibble()
  signed_largest <- c()
  element <- NULL
  for (arm_name in ARMS) {
    est_dir <- in_copy(copy_dir, file.path(MODELS_DIR, arm_name))
    pilot <- readRDS(file.path(est_dir, "replicates_importance.rds"))
    plain <- readRDS(file.path(est_dir, "replicates.rds"))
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
    per_set <- pilot$measures %>%
      group_by(fit, measure, technology_1, technology_2) %>%
      summarise(set_0 = value[replicate == 0], estimates = sum(!is.na(value)),
                sd_sets = sd(value, na.rm = TRUE), .groups = "drop")
    per_plain <- plain$measures %>%
      group_by(fit, measure, technology_1, technology_2) %>%
      summarise(sd_plain = sd(value, na.rm = TRUE), .groups = "drop")
    rows <- bind_rows(rows, rows_arm %>%
                        inner_join(per_set, by = keys) %>%
                        left_join(per_plain, by = keys) %>%
                        mutate(arm = arm_name, move = (set_0 - estimate) / se,
                               ratio = sd_sets / se, ratio_plain = sd_plain / se,
                               below = ratio < REPLICATE_BAR, n_draws = pilot$n_draws))
    for (fit_name in pilot$fits) {
      fit_maxima <- pilot$maxima %>%
        filter(fit == fit_name) %>%
        arrange(replicate)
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
        median_gain = format_small(median(converged_rows$log_likelihood -
                                            converged_rows$log_likelihood_start), 2),
        errors = sum(!is.na(fit_maxima$error))))
      fit_effective <- pilot$effective %>%
        filter(fit == fit_name)
      at_plain <- fit_effective %>%
        filter(replicate == -1)
      at_sets <- fit_effective %>%
        filter(replicate >= 0)
      effective_rows <- bind_rows(effective_rows, tibble(
        arm = arm_name, fit = fit_name, experts = at_plain$experts,
        plain_median = formatC(at_plain$median, format = "f", digits = 0),
        plain_p10 = formatC(at_plain$p10, format = "f", digits = 0),
        plain_below_100 = at_plain$below_100, sets = nrow(at_sets),
        lowest_median = formatC(min(at_sets$median), format = "f", digits = 0),
        lowest_p10 = formatC(min(at_sets$p10), format = "f", digits = 0),
        most_below_100 = max(at_sets$below_100)))
      fit_proposals <- pilot$proposals %>%
        filter(fit == fit_name)
      proposal_rows <- bind_rows(proposal_rows, tibble(
        arm = arm_name, fit = fit_name,
        mirrored = paste(sum(fit_proposals$mirror), "of", nrow(fit_proposals)),
        last_ratio_lowest = format_small(min(fit_proposals$last_ratio), 2),
        last_ratio_highest = format_small(max(fit_proposals$last_ratio), 2),
        modes_off = max(fit_proposals$modes_off),
        median_newton_steps = max(fit_proposals$median_newton_steps)))
      # Every coefficient's standard deviation over the sets that converged,
      # in its jackknife standard error, one coefficient at a time; the last
      # diagonal element of L by its absolute value, and signed apart
      theta_rows <- pilot$thetas[[fit_name]][fit_maxima$converged, , drop = FALSE]
      last_element <- unique(fit_proposals$last_element)
      se_fit <- readRDS(file.path(est_dir, fit_name, "jackknife.rds"))$se
      ratios <- c()
      for (parameter in colnames(theta_rows)) {
        values <- theta_rows[, parameter]
        se_parameter <- se_fit$se_jackknife[se_fit$parameter == parameter]
        if (parameter == last_element) {
          signed_largest[paste(arm_name, fit_name)] <- sd(values) / se_parameter
          values <- abs(values)
        }
        ratios[parameter] <- sd(values) / se_parameter
      }
      coefficient_rows <- bind_rows(coefficient_rows, tibble(
        arm = arm_name, fit = fit_name, coefficients = length(ratios),
        median_ratio = format_small(median(ratios), 2),
        largest_ratio = format_small(max(ratios), 2),
        largest_coefficient = names(ratios)[which.max(ratios)]))
      if (arm_name == THIN_CHECK$arm && fit_name == THIN_CHECK$fit) {
        values <- theta_rows[, THIN_CHECK$element]
        se_element <- se_fit$se_jackknife[se_fit$parameter == THIN_CHECK$element]
        fit_results <- readRDS(file.path(est_dir, fit_name, "results.rds"))
        element <- paste0(
          "   The element of L of Model 2 in arm ", THIN_CHECK$arm, " in the row of the gas ",
          "or oil heating and the column of district heating: reported ",
          format_small(fit_results$coefficients[[THIN_CHECK$element]], 3), ", set 0 ",
          format_small(pilot$thetas[[fit_name]][1, THIN_CHECK$element], 3),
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
                  estimate = format_small(estimate, 3), set_0 = format_small(set_0, 3),
                  move = format_small(move, 2), estimates,
                  sd_sets = format_small(sd_sets, 2), se = format_small(se, 3),
                  ratio = format_small(ratio, 2), ratio_plain = format_small(ratio_plain, 2),
                  bar = if_else(below, "", "*"))))
  }
  largest <- verdict_rows %>%
    arrange(desc(ratio)) %>%
    slice(1)
  list(
    verdict_rows = verdict_rows, tables = tables,
    below = sum(verdict_rows$below), n_rows = nrow(verdict_rows),
    largest = largest, factor = (largest$ratio / REPLICATE_BAR)^2,
    medians = paste0("   Over the rows of the verdict, the median ratio with importance ",
                     "sampling ", format_small(median(verdict_rows$ratio), 2),
                     ", on the plain draws ", format_small(median(verdict_rows$ratio_plain), 2),
                     "; set 0 lies at most ", format_small(max(abs(verdict_rows$move)), 2),
                     " standard errors from the reported estimate"),
    element = element,
    variances = capture.output(print_table(
      rows %>%
        filter(measure == "variance") %>%
        transmute(arm, option = technology_1, estimate = format_small(estimate, 3),
                  set_0 = format_small(set_0, 3), move = format_small(move, 2), estimates,
                  sd_sets = format_small(sd_sets, 2), se = format_small(se, 3),
                  ratio = format_small(ratio, 2), ratio_plain = format_small(ratio_plain, 2),
                  bar = if_else(below, "", "*")))),
    coefficients = capture.output(print_table(coefficient_rows)),
    coefficient_rows = coefficient_rows, signed_largest = signed_largest,
    effective = capture.output(print_table(effective_rows)), effective_rows = effective_rows,
    proposals = capture.output(print_table(proposal_rows)), proposal_rows = proposal_rows,
    maxima = capture.output(print_table(maxima_rows)), maxima_rows = maxima_rows
  )
}

#' One row of a table computed here, by arm and fit
row_of <- function(table, arm_name, fit_name) {
  table[table$arm == arm_name & table$fit == fit_name, ]
}

#' Sets the sets' values of one row of a pilot so that the standard deviation
#' of its five estimates is target, set 0 kept: set 0 + target x (1, -1, 1,
#' -1) has the standard deviation target
plant_row <- function(pilot, fit_name, measure_name, technology, target) {
  rows <- which(pilot$measures$fit == fit_name & pilot$measures$measure == measure_name &
                  pilot$measures$technology_1 == technology &
                  pilot$measures$technology_2 == REFERENCE_OPTION)
  stopifnot(length(rows) == pilot$n_replicates + 1)
  set_0 <- pilot$measures$value[rows][pilot$measures$replicate[rows] == 0]
  for (set in seq_len(pilot$n_replicates)) {
    row <- rows[pilot$measures$replicate[rows] == set]
    pilot$measures$value[row] <- set_0 + target * (-1)^(set + 1)
  }
  pilot
}

# (a) Planted rows, counters and signs -----------------------------------------
copy_a <- copy_run(file.path(synthetic_dir, "test_pilot_check_a"))
pilot_file_a <- in_copy(copy_a, file.path(MODELS_DIR, "fw", "replicates_importance.rds"))
pilot_a <- readRDS(pilot_file_a)
spread_a <- readRDS(in_copy(copy_a, file.path(RESULTS_DIR, "spread.rds")))
technologies_fw <- sort(setdiff(unique(pilot_a$measures$technology_1), REFERENCE_OPTION))
se_of <- function(technology) {
  spread_a$measures$draw_sd[spread_a$measures$arm == "fw" & spread_a$measures$model == "house" &
                              spread_a$measures$measure == "sd" &
                              spread_a$measures$technology_1 == technology]
}
planted_high <- technologies_fw[1]
planted_low <- technologies_fw[2]
planted_small <- technologies_fw[3]
pilot_a <- plant_row(pilot_a, "house", "sd", planted_high, 0.15 * se_of(planted_high))
pilot_a <- plant_row(pilot_a, "house", "sd", planted_low, 0.05 * se_of(planted_low))
pilot_a <- plant_row(pilot_a, "house_main", "share (a)", planted_small, 1.23e-7)
# 3 experts below 100 effective draws in set 2 of Model 2, and 2 modes off in
# set 3 of Model 1
planted_effective <- pilot_a$effective$fit == "main" & pilot_a$effective$replicate == 2
pilot_a$effective$below_100[planted_effective] <- 3
planted_modes <- pilot_a$proposals$fit == "house" & pilot_a$proposals$replicate == 3
pilot_a$proposals$modes_off[planted_modes] <- 2L
# Model 1's last diagonal element of L with its sign changed in sets 1 and 3,
# as a maximum on the other side of 0 would have it
last_house <- unique(pilot_a$proposals$last_element[pilot_a$proposals$fit == "house"])
pilot_a$thetas$house[c(2, 4), last_house] <- -pilot_a$thetas$house[c(2, 4), last_house]
saveRDS(pilot_a, pilot_file_a)
run_a <- run_check_file(copy_a)
format_small <- run_a$env$format_small
print_table <- run_a$env$print_table
section_a <- section_lines(run_a$printed, "22b")
expected_a <- expected_section_22b(copy_a, format_small, print_table)
cat("\nSection 22b on copy (a):\n")
for (arm_name in ARMS) {
  head_line <- paste0("   Arm ", arm_name, ": replicates_importance.rds written")
  arm_head <- section_a[startsWith(section_a, head_line)]
  check(paste0("22b (a): the head line of arm ", arm_name, " counts its sets and draws"),
        length(arm_head) == 1 &&
          str_detect(arm_head, fixed(paste0(", set 0 and ", N_REPLICATES, " sets of section 22 on ",
                                            format(N_DRAWS_FINAL, big.mark = ","),
                                            " draws per expert"))))
  check(paste0("22b (a): the table of arm ", arm_name, " as computed here"),
        table_found(section_a, expected_a$tables[[arm_name]]))
}
fw_block <- section_a[seq(which(section_a == "   fw:") + 1, which(section_a == "   nofw:") - 1)]
planted_line <- function(fit_name, measure_name, technology) {
  fw_block[str_detect(fw_block, paste0("^ *", fit_name, " ")) &
             str_detect(fw_block, fixed(paste0(" ", measure_name, " "))) &
             str_detect(fw_block, fixed(paste0(" ", technology, " ")))]
}
line_high <- planted_line("house", "sd", planted_high)
line_low <- planted_line("house", "sd", planted_low)
line_small <- planted_line("house_main", "share (a)", planted_small)
check("22b (a): the row planted at 0.15 prints its ratio and *",
      length(line_high) == 1 && str_detect(line_high, " 0\\.15 +\\S+ +\\* *$"))
check("22b (a): the row planted at 0.05 prints its ratio and no *",
      length(line_low) == 1 && str_detect(line_low, " 0\\.05 +\\S+ *$"))
check("22b (a): a standard deviation of 1.23e-7 prints in scientific notation",
      length(line_small) == 1 && str_detect(line_small, fixed(" 1.2e-07 ")))
check(paste0("22b (a): the verdict, ", expected_a$below, " of ", expected_a$n_rows,
             " rows below the bar, NOT STABLE"),
      paste0("   The verdict of the pilot (decisions 29, by the rule of 27.5.2): ",
             expected_a$below, " of ", expected_a$n_rows, " rows below ", REPLICATE_BAR,
             " in arm fw and arm nofw; NOT STABLE") %in% section_a)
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
                    "the draws")
check("22b (a): the largest row and its factor of draws", largest_a %in% section_a)
check("22b (a): the medians of the ratios and set 0's largest move", expected_a$medians %in% section_a)
check("22b (a): the element of L as computed here",
      !is.null(expected_a$element) && expected_a$element %in% section_a)
check("22b (a): Model 2's variances as computed here",
      table_found(section_a, expected_a$variances))
check("22b (a): every coefficient's ratio per fit as computed here, the last diagonal element of L by its absolute value",
      table_found(section_a, expected_a$coefficients))
house_largest <- as.numeric(row_of(expected_a$coefficient_rows, "fw", "house")$largest_ratio)
check(paste0("22b (a): the sign changed in two sets of Model 1 does not show: its largest ",
             "ratio ", format_small(house_largest, 2), ", where the element signed would give ",
             format_small(expected_a$signed_largest[["fw house"]], 2)),
      expected_a$signed_largest[["fw house"]] > 1 && house_largest < 1)
check("22b (a): the effective draws as computed here, with the 3 experts below 100 planted",
      table_found(section_a, expected_a$effective) &&
        row_of(expected_a$effective_rows, "fw", "main")$most_below_100 >= 3)
check("22b (a): the proposals as computed here, with the 2 modes off planted",
      table_found(section_a, expected_a$proposals) &&
        row_of(expected_a$proposal_rows, "fw", "house")$modes_off == 2)
check("22b (a): the maxima as computed here", table_found(section_a, expected_a$maxima))
check("22b (a): no expert's own gradient or Newton steps print",
      !any(str_detect(section_a, "largest_gradient|most_newton_steps")) &&
        any(str_detect(section_a, "modes_off +median_newton_steps")))
check("22b (a): the section does not fail", !any(str_detect(section_a, "could not be shown")))

# (b) One set without a start ------------------------------------------------------
# Model 1 of arm fw, set 2, as replicate_draws() saves a set whose maximum on
# the plain draws did not converge: no maximum, no measures in the rows that
# read it, no effective draws and no proposals
copy_b <- copy_run(file.path(synthetic_dir, "test_pilot_check_b"))
pilot_file_b <- in_copy(copy_b, file.path(MODELS_DIR, "fw", "replicates_importance.rds"))
pilot_b <- readRDS(pilot_file_b)
no_start_b <- pilot_b$maxima$fit == "house" & pilot_b$maxima$replicate == 2
pilot_b$maxima$converged[no_start_b] <- FALSE
pilot_b$maxima$restarts[no_start_b] <- NA
pilot_b$maxima$iterations[no_start_b] <- NA
pilot_b$maxima$scaled_gradient[no_start_b] <- NA
pilot_b$maxima$log_likelihood_start[no_start_b] <- NA
pilot_b$maxima$log_likelihood[no_start_b] <- NA
pilot_b$maxima$error[no_start_b] <- paste("no start: the maximum on the plain draws of this",
                                          "set did not converge")
pilot_b$thetas$house[3, ] <- NA
pilot_b$measures$value[pilot_b$measures$fit %in% c("house", "house_main", "house_facts") &
                         pilot_b$measures$replicate == 2] <- NA
pilot_b$effective <- pilot_b$effective %>%
  filter(!(fit == "house" & replicate == 2))
pilot_b$proposals <- pilot_b$proposals %>%
  filter(!(fit == "house" & replicate == 2))
saveRDS(pilot_b, pilot_file_b)
run_b <- run_check_file(copy_b)
section_b <- section_lines(run_b$printed, "22b")
expected_b <- expected_section_22b(copy_b, format_small, print_table)
cat("\nSection 22b on copy (b):\n")
model_1_rows <- expected_b$verdict_rows %>%
  filter(arm == "fw", fit %in% c("house", "house_main", "house_facts"))
check("22b (b): the table of arm fw, 4 estimates in the rows of Model 1",
      table_found(section_b, expected_b$tables$fw) && nrow(model_1_rows) > 0 &&
        all(model_1_rows$estimates == 4))
check("22b (b): the maxima count 4 of 5 and 1 error for Model 1 of arm fw",
      table_found(section_b, expected_b$maxima) &&
        row_of(expected_b$maxima_rows, "fw", "house")$converged == "4 of 5" &&
        row_of(expected_b$maxima_rows, "fw", "house")$errors == 1)
check("22b (b): the effective draws and the proposals of Model 1 count 4 sets",
      table_found(section_b, expected_b$effective) &&
        table_found(section_b, expected_b$proposals) &&
        row_of(expected_b$effective_rows, "fw", "house")$sets == 4 &&
        str_detect(row_of(expected_b$proposal_rows, "fw", "house")$mirrored, " of 4$"))
check("22b (b): the verdict is not taken",
      any(startsWith(section_b, paste0("   The verdict of the pilot (decisions 29, by the rule ",
                                       "of 27.5.2): ", expected_b$below, " of ",
                                       expected_b$n_rows, " rows below ", REPLICATE_BAR,
                                       " in arm fw and arm nofw; NOT TAKEN"))))

# (c) Arm nofw's pilot of another version, and arm fw's pilot started from
# other replicates on the plain draws: both arms left out, and no verdict -------
copy_c <- copy_run(file.path(synthetic_dir, "test_pilot_check_c"))
pilot_file_c <- in_copy(copy_c, file.path(MODELS_DIR, "nofw", "replicates_importance.rds"))
pilot_c <- readRDS(pilot_file_c)
pilot_c$pilot_version <- "an earlier procedure"
saveRDS(pilot_c, pilot_file_c)
pilot_file_c_fw <- in_copy(copy_c, file.path(MODELS_DIR, "fw", "replicates_importance.rds"))
pilot_c_fw <- readRDS(pilot_file_c_fw)
pilot_c_fw$plain_fingerprint <- "other replicates"
saveRDS(pilot_c_fw, pilot_file_c_fw)
run_c <- run_check_file(copy_c)
section_c <- section_lines(run_c$printed, "22b")
cat("\nSection 22b on copy (c):\n")
check("22b (c): arm nofw is left out, its pilot of another version",
      paste0("   Arm nofw: left out, as its replicates_importance.rds is of another version of ",
             "the pilot's procedure: run 11 with EES_IMPORTANCE_PILOT = 1 again") %in% section_c)
check("22b (c): arm fw is left out, its pilot started from other replicates",
      paste0("   Arm fw: left out, as these are not of the fits on the drive: the replicates on ",
             "the plain draws it started from") %in% section_c)
# The verdict's own line, not the note, which says "The verdict is that of section 22"
check("22b (c): no verdict, the section says why, and it does not fail",
      !any(startsWith(section_c, "   The verdict of the pilot")) &&
        paste0("   No verdict (decisions 29): no arm has a pilot of the fits on the drive") %in%
        section_c && !any(str_detect(section_c, "could not be shown")))

# (d) Every set near set 0: STABLE ------------------------------------------------
copy_d <- copy_run(file.path(synthetic_dir, "test_pilot_check_d"))
for (arm_name in ARMS) {
  pilot_file_d <- in_copy(copy_d, file.path(MODELS_DIR, arm_name, "replicates_importance.rds"))
  pilot_d <- readRDS(pilot_file_d)
  set_0 <- pilot_d$measures %>%
    filter(replicate == 0) %>%
    select(fit, measure, technology_1, technology_2, set_0 = value)
  pilot_d$measures <- pilot_d$measures %>%
    left_join(set_0, by = c("fit", "measure", "technology_1", "technology_2")) %>%
    mutate(value = set_0 + 1e-3 * (value - set_0)) %>%
    select(-set_0)
  saveRDS(pilot_d, pilot_file_d)
}
run_d <- run_check_file(copy_d)
section_d <- section_lines(run_d$printed, "22b")
expected_d <- expected_section_22b(copy_d, format_small, print_table)
cat("\nSection 22b on copy (d):\n")
check(paste0("22b (d): every row below the bar, STABLE (", expected_d$below, " of ",
             expected_d$n_rows, ")"),
      expected_d$below == expected_d$n_rows &&
        paste0("   The verdict of the pilot (decisions 29, by the rule of 27.5.2): ",
               expected_d$n_rows, " of ", expected_d$n_rows, " rows below ", REPLICATE_BAR,
               " in arm fw and arm nofw; STABLE") %in% section_d)
check("22b (d): no factor of draws where every row is below the bar",
      any(startsWith(section_d, "   The largest: ")) &&
        !any(str_detect(section_d, "times the draws")))

# (e) 7 experts behind the effective draws of a fit: the section stops ----------
copy_e <- copy_run(file.path(synthetic_dir, "test_pilot_check_e"))
pilot_file_e <- in_copy(copy_e, file.path(MODELS_DIR, "fw", "replicates_importance.rds"))
pilot_e <- readRDS(pilot_file_e)
pilot_e$effective$experts[pilot_e$effective$fit == "house" & pilot_e$effective$replicate == -1] <- 7
saveRDS(pilot_e, pilot_file_e)
run_e <- run_check_file(copy_e)
section_e <- section_lines(run_e$printed, "22b")
cat("\nSection 22b on copy (e):\n")
check("22b (e): with 7 experts behind the effective draws of a fit, the section stops and says why",
      any(str_detect(section_e, fixed(paste0(
        "could not be shown: arm fw, fit house: a median or a 10th percentile of the effective ",
        "draws would rest on fewer than ", MIN_N, " experts")))))
check("22b (e): and prints none of the medians, nor a verdict",
      !any(str_detect(section_e, "plain_median")) &&
        !any(startsWith(section_e, "   The verdict of the pilot")))

# 3. Verdict ----------------------------------------------------------------------
if (length(failures) > 0) {
  stop(length(failures), " check(s) failed:\n", paste(failures, collapse = "\n"))
}
cat("All checks passed\n")
