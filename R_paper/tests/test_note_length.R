################################################################################
# test_note_length.R — is every note of a run at most NOTE_MAX_WORDS words?
# Inputs : EXHIBITS_DIR/exhibits.csv of a run and the tables it lists (03 to
#          09)
# Outputs: one line per check in the log, and per exhibit its words; stops at
#          the end if a check failed
# Checks : Max, 2026-12-09 (ToDos/exhibits_plan_261209.md, Q3 (a)): a note
#          holds what a reader needs to read the exhibit, at most
#          NOTE_MAX_WORDS words, about three lines of the paper; a longer note
#          needs his OK by name, and none has it. A table's note is the text of
#          its tablenotes, a figure's or a map's the column note of the list.
#          The words are counted as a reader sees them: LaTeX's commands,
#          braces and dollar signs are not words, and neither is the label
#          "Notes:"; a number is a word. The counter is tested first, on a note
#          in LaTeX and on a note one word too long.
################################################################################
# Run from the project root after a run of the scripts 03 to 09, as Max runs
# them or on synthetic data; it reads the notes and prints their lengths, no
# number of the data:
#   Rscript R_paper/tests/test_note_length.R
source(file.path("R_paper", "setup.R"))

#' One line of the log, and whether the check passed
check <- function(label, passed) {
  passed <- isTRUE(passed)
  cat(sprintf("%-92s %s\n", label, if (passed) "PASS" else "FAIL"))
  passed
}

#' The words of a note as a reader sees them: a LaTeX command (\item,
#' \textit, with a star or an optional argument in brackets), a superscript in
#' math ($^2$ of R² or kWh/m², $^{-1}$), the braces, the dollar signs, the
#' backslashes and the label "Notes:" are not words; every other piece between
#' spaces with a letter or a digit is
#'
#' @param text the note, plain text or LaTeX
#' @return the number of words
note_words <- function(text) {
  text <- gsub("\\$\\^\\{?[^$]*\\}?\\$", "", text)
  text <- gsub("\\\\[a-zA-Z]+\\*?(\\[[^]]*\\])?", " ", text)
  text <- gsub("[{}$\\\\]", " ", text)
  text <- gsub("Notes:", " ", text, fixed = TRUE)
  pieces <- strsplit(trimws(text), "\\s+")[[1]]
  sum(grepl("[A-Za-z0-9]", pieces))
}

#' The note of a table: the text between \begin{tablenotes} and
#' \end{tablenotes} of its file
#'
#' @param path the table's file
#' @return the text, or NA if the file has no notes
table_note <- function(path) {
  text <- paste(readLines(path, encoding = "UTF-8"), collapse = " ")
  start <- regexpr("\\begin{tablenotes}", text, fixed = TRUE)
  end <- regexpr("\\end{tablenotes}", text, fixed = TRUE)
  if (start < 0 || end < 0) {
    return(NA_character_)
  }
  # substr(): the text from the end of \begin{tablenotes} to the start of
  # \end{tablenotes}, with the option [flushleft] taken out
  body <- substr(text, start + nchar("\\begin{tablenotes}"), end - 1)
  sub("^\\[flushleft\\]", "", body)
}

outcomes <- c()

# 1. The counter ----------------------------------------------------------------
latex_note <- paste0(
  "\\footnotesize\\raggedright \\item \\textit{Notes:} Model 1; 878 experts, 652 ",
  "with the district-heating option. 95\\% intervals (jackknife); R$^2$ a mark, ",
  "-- and g'H$^{-1}$g."
)
outcomes <- c(outcomes, check(
  "the counter: a note in LaTeX counts as it reads (17 words)",
  note_words(latex_note) == 17
))
long_note <- paste(rep("word", NOTE_MAX_WORDS + 1), collapse = " ")
outcomes <- c(outcomes, check(
  paste0("the counter: a note of ", NOTE_MAX_WORDS + 1, " words is one word too long"),
  note_words(long_note) == NOTE_MAX_WORDS + 1 &&
    note_words(sub("^word ", "", long_note)) == NOTE_MAX_WORDS
))

# 2. Every note of the run ------------------------------------------------------
list_file <- file.path(EXHIBITS_DIR, "exhibits.csv")
if (!file.exists(list_file)) {
  stop("No list of exhibits: run the scripts 03 to 09 first (", list_file, ")")
}
exhibits <- read_csv(list_file, show_col_types = FALSE, col_types = cols(.default = "c"))
exhibits$note[is.na(exhibits$note)] <- ""
words <- c()
for (k in seq_len(nrow(exhibits))) {
  note <- exhibits$note[k]
  if (exhibits$type[k] == "table") {
    note <- table_note(file.path(EXHIBITS_DIR, exhibits$file[k]))
  }
  words[exhibits$id[k]] <- if (is.na(note)) NA else note_words(note)
}
for (k in seq_len(nrow(exhibits))) {
  cat(sprintf("    %-36s %-7s %-9s %s words\n", exhibits$id[k], exhibits$type[k],
              exhibits$placement[k], words[[exhibits$id[k]]]))
}
too_long <- names(words)[!is.na(words) & words > NOTE_MAX_WORDS]
without_note <- names(words)[is.na(words)]
outcomes <- c(outcomes, check(
  paste0("every table of the list has its notes (", nrow(exhibits), " exhibits)"),
  length(without_note) == 0
))
if (length(without_note) > 0) {
  cat("    without notes:", paste(without_note, collapse = ", "), "\n")
}
outcomes <- c(outcomes, check(
  paste0("every note at most ", NOTE_MAX_WORDS, " words"),
  length(too_long) == 0
))
if (length(too_long) > 0) {
  cat("    too long:", paste0(too_long, " (", words[too_long], ")", collapse = ", "), "\n")
}
cat(sprintf("    median %s words, the longest %s, %s in all\n",
            median(words, na.rm = TRUE), max(words, na.rm = TRUE),
            sum(words, na.rm = TRUE)))

if (!all(outcomes)) {
  stop(sum(!outcomes), " of ", length(outcomes), " checks failed")
}
cat("All", length(outcomes), "checks passed\n")
