################################################################################
# text_summary.R — what the text summaries share that are written to be read by
#                  someone without access to the secure drive
#                  (R/check_results.R, R/check_cleaning.R)
# Inputs : none
# Outputs: none
# Checks : none
################################################################################
# Both summaries print between sink(file, split = TRUE) and sink(), so that the
# file holds what the console shows. A part that fails says why, and the rest
# follows.

#' Runs `code`. An error prints `failure` and its message, and the summary goes
#' on; a warning or message is printed where it occurs, so that it reaches the
#' file (sink() catches printed output only).
guarded <- function(code, failure) {
  # withCallingHandlers(): hands each warning or message to the function named
  # for it while the code runs on; invokeRestart() keeps it from printing a
  # second time. tryCatch(): stops the code at an error and runs `error`.
  withCallingHandlers(
    tryCatch(code, error = function(e) {
      cat("  ", failure, conditionMessage(e), "\n")
    }),
    warning = function(w) {
      cat("   Warning:", conditionMessage(w), "\n")
      invokeRestart("muffleWarning")
    },
    message = function(m) {
      cat("   Message:", conditionMessage(m))
      invokeRestart("muffleMessage")
    }
  )
  invisible(NULL)
}

#' One numbered section of a summary
section <- function(title, code) {
  cat("\n--", title, "\n")
  guarded(code, "This section could not be shown:")
}
