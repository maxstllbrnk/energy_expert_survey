################################################################################
# check_results.R — a text summary of a run of the paper's scripts, for someone
#                   without access to the secure drive
# Inputs : REPORT_DIR/sample_flow.rds, unread_values.rds;
#          CLEAN_DATA_DIR/reference_values.rds; MODELS_DIR/<arm>/cells.rds and
#          MODELS_DIR/<arm>/<model>/results.rds and code_state.rds (QUICK_RUN in
#          config.R picks paper/quick/)
# Outputs: CHECK_FILE (check_results.txt in the folder of the run), the same as
#          the console
# Checks : aggregates only: no answer, no text and no respondent ID. Counts and
#          shares print as they are, however small (Max, 2026-12-04); the means
#          and quartiles of section 4 rest on at least MIN_N answers, as
#          02_define_sample.R stops before one would rest on fewer
################################################################################
# To have a run checked by Claude: source this script and share
# check_results.txt. It reads only what the scripts 01 to 06 saved and changes
# nothing. A section that cannot be shown says why, and the others follow;
# warnings and messages go into the file too. Coefficients and the standard
# deviations and correlations of the constants are printed as they are, as they
# rest on the whole estimation sample: an exception to the minimum cell (project
# profile, Max, 2026-11-14).
source(file.path("R_paper", "setup.R"))

# 1. Settings ------------------------------------------------------------------
# The pairs of fits of which the second nests the first: the larger one cannot
# have a lower log-likelihood at its maximum
NESTED_FITS <- tribble(
  ~smaller,           ~larger,
  "house_without_yd", "house",
  "house_without_yd", "main_without_yd",
  "main_without_yd",  "main",
  "house",            "facts",
  "facts",            "main",
  "house",            "main"
)

#' A count as the file shows it: the number, however small (Max, 2026-12-04:
#' the minimum cell is there so that no answer can be assigned to an expert,
#' which a count does not do)
count_shown <- function(n) {
  if (is.na(n)) {
    return("could not be counted")
  }
  format(n, big.mark = ",")
}

#' A coefficient as "estimate (z)"
estimate_with_z <- function(estimate, z, digits) {
  # formatC(format = "f"): the number with exactly `digits` decimals
  paste0(formatC(estimate, format = "f", digits = digits), " (",
         formatC(z, format = "f", digits = 1), ")")
}

#' A field of results.rds, or NA if it is not there
value_or_na <- function(x) {
  if (is.null(x) || length(x) == 0) NA else x
}

#' A table in full, without row numbers
print_table <- function(x) {
  print(as.data.frame(x), row.names = FALSE, right = TRUE)
}

# guarded() and section(), which keep the summary going when a part of it fails
# and bring warnings and messages into the file, are in
# R_paper/functions/text_summary.R.

# 2. The summary ---------------------------------------------------------------
# sink(split = TRUE): everything printed goes to the file and the console
# max.print: an R session may print 1,000 values only and cut a wide table there
old_options <- options(width = 250, max.print = 1e6)
sink(CHECK_FILE, split = TRUE)
tryCatch({
  # system(intern = TRUE): runs a command and returns what it prints
  git_commit <- tryCatch(
    system("git rev-parse --short HEAD", intern = TRUE),
    error = function(e) NA_character_
  )
  # basename(): the last part of a path
  cat("R_paper/check_results.R,", format(Sys.time(), "%Y-%m-%d %H:%M"),
      "| run:", basename(RUN_DIR), "| QUICK_RUN:", QUICK_RUN,
      "| synthetic data:", USE_SYNTHETIC_DATA,
      "| code now at git", git_commit, "| MIN_N:", MIN_N, "\n")
  cat("Counts and shares print as they are, however small (Max, 2026-12-04).\n")

  cat("\n\n==================== the sample ====================\n")
  reference_values <- NULL
  guarded(failure = "The reference values could not be read:", code = {
    reference_values <- readRDS(file.path(CLEAN_DATA_DIR, "reference_values.rds"))
  })

  section("1. From the started questionnaires to the sample (02_define_sample.R)", {
    sample_flow <- readRDS(file.path(REPORT_DIR, "sample_flow.rds"))
    cat("   Written", as.character(sample_flow$date), "\n")
    flow <- sample_flow$flow
    for (i in seq_len(nrow(flow))) {
      lost_text <- ""
      if (i > 1) {
        lost_text <- paste0(" | fewer than the line above by: ",
                            count_shown(flow$lost[i]))
      }
      cat("   ", flow$step[i], ": ", count_shown(flow$n[i]), lost_text,
          "\n", sep = "")
    }
    cat("   The sample by arm and profession:\n")
    by_arm <- sample_flow$by_arm
    for (i in seq_len(nrow(by_arm))) {
      cat("      ", as.character(by_arm$arm[i]), ", ",
          as.character(by_arm$expert_group[i]), ": ",
          count_shown(by_arm$experts[i]), "\n", sep = "")
    }
    cat("   Experts by the number of vignettes they answered:\n")
    answered <- sample_flow$answered
    for (i in seq_len(nrow(answered))) {
      cat("      ", as.character(answered$arm[i]), ", ", answered$n_answered[i],
          " answered: ", count_shown(answered$experts[i]), "\n", sep = "")
    }
    cat("   Experts whose state is that of their NUTS 3 code, not that of the ",
        "lookup of postcodes: ", count_shown(sample_flow$n_state_moved),
        "\n", sep = "")
  })

  section(paste0("2. What the raw stage could not read as a label, a number or a ",
                 "date (01_clean_data.R)"), {
    unread_file <- file.path(REPORT_DIR, "unread_values.rds")
    if (!file.exists(unread_file)) {
      cat("   No unread_values.rds: the raw stage has not run with R_paper (a ",
          "synthetic run has none)\n", sep = "")
    } else {
      unread_values <- readRDS(unread_file)
      cat("   A label: a code that the syntax file does not list. Expected: ",
          "LimeSurvey's code for \"other\" in Q6 (firm_radius) and Q22 ",
          "(dem_education), and a soft-launch \"weiß nicht\" in Q7's ranks 1 ",
          "to 5 (cust_rank1 to cust_rank5)\n", sep = "")
      cat("   Variables converted: ", nrow(unread_values), "; with a value that ",
          "could not be read: ", sum(unread_values$unread > 0), "\n", sep = "")
      with_unread <- unread_values %>%
        filter(unread > 0)
      for (i in seq_len(nrow(with_unread))) {
        cat("      ", with_unread$variable[i], " (", with_unread$kind[i], "): ",
            count_shown(with_unread$unread[i]), " of ",
            count_shown(with_unread$answered[i]), " answered\n", sep = "")
      }
    }
  })

  section(paste0("3. The rule of 95%: answered, in % of the completers of each ",
                 "arm and of the arm's experts in the sample"), {
    # The shares as they are (Max, 2026-12-04; until then NA below MIN_N)
    availability <- reference_values$availability %>%
      mutate(pct_of_completers = round(100 * share_answered, 1),
             pct_in_sample = round(100 * share_answered_in_sample, 1)) %>%
      select(candidate, question, variable, blank, rule, arm, completers,
             pct_of_completers, in_sample, pct_in_sample, passes)
    print_table(availability)
  })

  section(paste0("4. The reference values over the sample: where the models are ",
                 "centred and what fills a blank"), {
    cat("   Written ", as.character(reference_values$date), "; experts: ",
        reference_values$n_experts, " (",
        paste(names(reference_values$n_experts_by_arm),
              reference_values$n_experts_by_arm, collapse = ", "), ")\n", sep = "")
    cat("   Stated prices, cent per kWh:\n")
    print_table(reference_values$prices %>%
                  mutate(mean = round(mean, 2), q25 = round(q25, 2),
                         q75 = round(q75, 2)))
    continuous <- tibble(variable = "hdd", n = reference_values$hdd$n,
                         mean = reference_values$hdd$mean,
                         q25 = reference_values$hdd$q25,
                         q75 = reference_values$hdd$q75)
    for (variable in names(reference_values$covariates)) {
      covariate <- reference_values$covariates[[variable]]
      continuous <- bind_rows(continuous, tibble(
        variable = variable, n = covariate$n, mean = covariate$mean,
        q25 = covariate$q25, q75 = covariate$q75
      ))
    }
    cat("   Degree days and the continuous characteristics:\n")
    print_table(continuous %>%
                  mutate(mean = signif(mean, 4), q25 = signif(q25, 4),
                         q75 = signif(q75, 4)))
    cat("   What fills a blank, by arm (a mean, a share, or a share per level):\n")
    for (arm_name in names(reference_values$arm_values)) {
      fill <- reference_values$arm_values[[arm_name]]
      for (variable in names(fill)) {
        cat("      ", arm_name, ", ", variable, ": ",
            paste(names(fill[[variable]]), signif(fill[[variable]], 3),
                  collapse = "; "), "\n", sep = "")
      }
    }
  })

  # 3. One summary per arm -----------------------------------------------------
  for (arm_name in ARMS) {
    est_dir <- file.path(MODELS_DIR, arm_name)
    cat("\n\n==================== arm", arm_name, "====================\n")
    guarded(failure = "This arm could not be summarised:", code = {

      section(paste0("5. The experts behind each value of a characteristic x ",
                     "option, and behind each side of a 0/1 term with one ",
                     "coefficient for all options (06_estimate_models.R, before ",
                     "the estimation)"), {
        cells_file <- file.path(est_dir, "cells.rds")
        if (!file.exists(cells_file)) {
          cat("   No cells.rds: 06_estimate_models.R has not run for this arm\n")
        } else {
          cells <- readRDS(cells_file)
          # Thin: fewer than MIN_N experts with the value chose the option, so
          # that coefficient rests on few experts. A 0/1 term with one
          # coefficient for all options has two rows, its value 1: the experts
          # with the term at 1 who ever chose an option where it is 1 ("its
          # options"), and one where it is 0 ("the other options"). An empty
          # cell stops the run.
          thin_cells <- cells %>%
            filter(experts_choosing < MIN_N)
          cat("   Cells: ", nrow(cells), "; with fewer than ", MIN_N,
              " experts choosing: ", nrow(thin_cells), "; empty: ",
              sum(cells$experts_choosing == 0), "\n", sep = "")
          for (i in seq_len(nrow(thin_cells))) {
            cat("      ", thin_cells$characteristic[i], " = ", thin_cells$value[i],
                " x ", thin_cells$option[i], ": ",
                count_shown(thin_cells$experts_choosing[i]), " of ",
                count_shown(thin_cells$experts[i]), " experts with the value\n",
                sep = "")
          }
        }
      })

      # The fits, smallest first, so that a fit comes after those it nests. Each
      # is read on its own, so that one file that cannot be read (a run may be
      # writing it) does not take the other fits with it.
      results <- list()
      # list.dirs(): the folders inside a folder
      for (model_folder in list.dirs(est_dir, recursive = FALSE)) {
        results_file <- file.path(model_folder, "results.rds")
        if (file.exists(results_file)) {
          guarded(failure = paste0("The results of ", basename(model_folder),
                                   " could not be read:"), code = {
            results[[basename(model_folder)]] <- readRDS(results_file)
          })
        }
      }
      if (length(results) == 0) {
        stop("no fit of this arm has results")
      }
      n_parameters <- integer(0)
      for (model_name in names(results)) {
        n_parameters[model_name] <- results[[model_name]]$fit$n_parameters
      }
      # order(): the positions that sort the values
      results <- results[order(n_parameters, names(results))]
      model_names <- names(results)

      section("6. The fits: formula, fit and convergence", {
        for (model_name in model_names) {
          r <- results[[model_name]]
          # strwrap(): breaks a long text into lines of at most `width`
          cat(strwrap(paste0(model_name, " (", r$label, "), reference option ",
                             r$reference, ": ", r$formula),
                      width = 150, indent = 3, exdent = 7), sep = "\n")
        }
        # gain_over_start: the log-likelihood gained over the fit it started
        # from, which it nests, so it is >= 0. trace_ratio: tr(H^-1 B) per
        # parameter, near 1 in a well-specified model. same_experts: the fit
        # was estimated on the experts who are in sample.rds now. It says who
        # they are, not what they answered: after a change to the cleaning,
        # 06_estimate_models.R estimates again the fits whose data changed.
        # code_state: whether the files of R_paper/ were as committed when the
        # fit was made (code_state.rds beside it): "as committed", "changed"
        # (the files are listed below the table), "unknown" where git could not
        # be asked, "not recorded" for a fit made before the record existed or
        # whose results were computed again without it.
        fit_table <- tibble()
        changed_files <- character(0)
        for (model_name in model_names) {
          r <- results[[model_name]]
          state_file <- file.path(est_dir, model_name, "code_state.rds")
          code_state <- "not recorded"
          if (file.exists(state_file)) {
            state <- readRDS(state_file)
            code_state <- "unknown"
            if (isTRUE(state$git_clean)) {
              code_state <- "as committed"
            }
            if (isFALSE(state$git_clean)) {
              code_state <- "changed"
              # trimws(): the text without the spaces at its ends
              changed_files[model_name] <- paste(trimws(state$git_changed_files),
                                                 collapse = ", ")
            }
          }
          diagnostics <- r$diagnostics
          log_lik_start <- as.numeric(
            value_or_na(diagnostics$log_likelihood_start)
          )
          minutes <- as.numeric(value_or_na(diagnostics$minutes_estimation))
          same_experts <- "unknown"
          if (!is.null(reference_values)) {
            same_experts <- as.character(identical(
              r$sample_hash, reference_values$sample_hash[[arm_name]]
            ))
          }
          fit_table <- bind_rows(fit_table, tibble(
            fit = model_name,
            experts = r$fit$n_experts,
            answers = r$fit$n_choices,
            same_experts = same_experts,
            parameters = r$fit$n_parameters,
            draws = r$fit$n_draws_per_expert,
            kr_draws = r$n_draws_kr,
            log_lik = round(r$fit$log_likelihood, 1),
            start_from = as.character(value_or_na(diagnostics$start_from)),
            gain_over_start = round(r$fit$log_likelihood - log_lik_start, 1),
            mcfadden_r2 = round(r$fit$mcfadden_r2, 3),
            bic = round(r$fit$bic, 1),
            trace_ratio = round(r$fit$trace_hinv_b / r$fit$n_parameters, 2),
            code = diagnostics$code,
            iterations = diagnostics$iterations,
            scaled_gradient = signif(diagnostics$scaled_gradient, 2),
            smallest_eigen = signif(diagnostics$smallest_eigenvalue, 2),
            condition = signif(diagnostics$condition_number, 2),
            minutes = round(minutes),
            date = as.character(r$date),
            git = as.character(value_or_na(r$git_commit)),
            code_state = code_state
          ))
        }
        print_table(fit_table)
        for (model_name in names(changed_files)) {
          cat("   ", model_name, ", files not as committed: ",
              changed_files[[model_name]], "\n", sep = "")
        }
        cat("   The larger fit against the one it nests (gain: of the ",
            "log-likelihood; below 0, the larger fit is not at its maximum):\n",
            sep = "")
        nesting <- tibble()
        for (i in seq_len(nrow(NESTED_FITS))) {
          fit_smaller <- results[[NESTED_FITS$smaller[i]]]$fit
          fit_larger <- results[[NESTED_FITS$larger[i]]]$fit
          if (is.null(fit_smaller) || is.null(fit_larger)) {
            next
          }
          gain <- fit_larger$log_likelihood - fit_smaller$log_likelihood
          nesting <- bind_rows(nesting, tibble(
            smaller = NESTED_FITS$smaller[i],
            larger = NESTED_FITS$larger[i],
            added_parameters = fit_larger$n_parameters - fit_smaller$n_parameters,
            gain = round(gain, 2),
            note = if_else(gain < 0, "BELOW THE FIT IT NESTS", "")
          ))
        }
        print_table(nesting)
      })

      section("7. Recommendations in the estimation sample: answers and % of the answers", {
        shares_table <- tibble(option = results[[model_names[1]]]$outcomes)
        counts <- results[[model_names[1]]]$choice_counts
        shares_table$answers <- as.numeric(counts[shares_table$option])
        shares_table$pct <- round(100 * shares_table$answers / sum(counts), 1)
        print_table(shares_table)
      })

      # The coefficients, each with its term and option (NA: one coefficient
      # for all options), as coefficient_parts() reads them. Each fit on its
      # own, as above.
      coefficients <- tibble()
      for (model_name in model_names) {
        guarded(failure = paste0("The coefficients of ", model_name,
                                 " could not be read:"), code = {
          r <- results[[model_name]]
          terms <- coefficient_parts(r)$terms
          coefficients <- bind_rows(coefficients, terms %>%
            left_join(r$coefficient_table, by = "parameter",
                      relationship = "one-to-one") %>%
            mutate(model = model_name))
        })
      }

      section("8. Coefficients common to all options: estimate (z)", {
        common <- coefficients %>%
          filter(is.na(technology)) %>%
          mutate(value = estimate_with_z(estimate, z, 3)) %>%
          select(column, model, value) %>%
          pivot_wider(names_from = model, values_from = value,
                      values_fill = ".")
        if (nrow(common) == 0) {
          cat("   none\n")
        } else {
          print_table(common)
        }
      })

      section(paste0("9. Coefficients per option, against the reference ",
                     "option: estimate (z)"), {
        for (model_name in unique(coefficients$model)) {
          cat("  ", model_name, "\n")
          print_table(coefficients %>%
                        filter(model == model_name, !is.na(technology)) %>%
                        mutate(value = estimate_with_z(estimate, z, 2)) %>%
                        select(column, technology, value) %>%
                        pivot_wider(names_from = technology, values_from = value,
                                    values_fill = "."))
        }
      })

      section(paste0("10. Random constants: standard deviations [95% ",
                     "Krinsky-Robb interval], and correlations"), {
        sds <- tibble()
        correlation_notes <- character(0)
        for (model_name in model_names) {
          constants <- results[[model_name]]$constant_table
          # sub(): replaces the first match of a pattern, here the prefix
          sds <- bind_rows(sds, constants %>%
            filter(type == "sd") %>%
            transmute(constant = sub("^sd\\.", "", parameter),
                      model = model_name,
                      value = paste0(round(estimate, 2), " [",
                                     round(ci_low_kr, 2), ", ",
                                     round(ci_high_kr, 2), "]")))
          correlations <- constants %>%
            filter(type == "cor")
          high <- correlations %>%
            filter(abs(estimate) > 0.9)
          high_text <- "none"
          if (nrow(high) > 0) {
            high_text <- paste0(sub("^cor\\.", "", high$parameter), " ",
                                round(high$estimate, 2), " [",
                                round(high$ci_low_kr, 2), ", ",
                                round(high$ci_high_kr, 2), "]",
                                collapse = "; ")
          }
          correlation_notes <- c(correlation_notes, paste0(
            model_name, ": ", nrow(correlations), " correlations, from ",
            round(min(correlations$estimate), 2), " to ",
            round(max(correlations$estimate), 2),
            "; above 0.9 in absolute value: ", high_text
          ))
        }
        print_table(sds %>%
                      pivot_wider(names_from = model, values_from = value,
                                  values_fill = "."))
        cat(strwrap(correlation_notes, width = 150, indent = 3, exdent = 7),
            sep = "\n")
      })
    })
  }
}, finally = {
  sink()
  options(old_options)
})
message("Written to ", CHECK_FILE)
