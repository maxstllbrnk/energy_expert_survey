################################################################################
# 10_build_deck.R — the deck of every exhibit of the paper, one per slide, in the
#                   order of the paper, to flip through (not the talk)
# Inputs : EXHIBITS_DIR/exhibits.csv and the files it names (the scripts 03 to
#          09); R_paper/econslides.sty
# Outputs: DECK_DIR/paper_exhibits.tex, .pdf and .log, econslides.sty
# Checks : an exhibit whose file does not exist is listed under "Not shown";
#          the slide after the overview shows, per script, when it wrote its
#          exhibits, the commit and whether the code was as committed;
#          pdflatex's exit status
################################################################################
# The deck needs nothing but the exhibits folder, so it can be built again after
# any single script (plan of the paper, section 5.6). It shows the main text part
# by part, then the appendix in the same order, each part with a slide of its
# contents. Ported from build_presentation() in
# R/summary_statistics/presentation.R (2026-12-04).

source(file.path("R_paper", "setup.R"))

# 1. The exhibits in the order of the paper ------------------------------------
DECK_FILE <- "paper_exhibits"
registry_file <- file.path(EXHIBITS_DIR, "exhibits.csv")
if (!file.exists(registry_file)) {
  stop("No list of exhibits: run the scripts 03 to 09 first (", registry_file, ")")
}
# Everything as text, so that a column without any entry stays a column of text.
# coalesce(): the first value that is not NA, as a note read from the file is NA
# where a script wrote none.
exhibits <- read_csv(registry_file, show_col_types = FALSE,
                     col_types = cols(.default = col_character())) %>%
  mutate(note = coalesce(note, ""),
         order = as.integer(order),
         has_file = file.exists(file.path(EXHIBITS_DIR, file)),
         placement_order = match(placement, c("main", "appendix")),
         part_order = match(part, names(PAPER_PARTS))) %>%
  arrange(placement_order, part_order, script, order)
if (anyNA(exhibits$part_order) || anyNA(exhibits$placement_order)) {
  stop("exhibits.csv has a part or a placement that the deck does not know")
}
files_missing <- exhibits$file[!exhibits$has_file]
exhibits <- exhibits %>%
  filter(has_file)
# The deck reads the exhibits from their folder: the two folders are side by
# side in the folder of the run (config.R), so the path from the deck to an
# exhibit is ../exhibits/<file>
stopifnot(dirname(DECK_DIR) == dirname(EXHIBITS_DIR))
exhibit_folder <- file.path("..", basename(EXHIBITS_DIR))

# The sections of the deck: each part of the main text, then of the appendix
exhibits <- exhibits %>%
  mutate(section = paste0(if_else(placement == "main", "", "Appendix: "),
                          PAPER_PARTS[part]))
sections <- unique(exhibits$section)

# 2. The first slide and the overview ------------------------------------------
# The state of the code of the deck itself; that of each exhibit is in the list
# (register_exhibits()), and the slide after the overview shows it
deck_state <- record_code_state()
commit_line <- "Commit unknown"
if (!is.na(deck_state$git_commit)) {
  commit_line <- paste("Commit", deck_state$git_commit)
}
if (isFALSE(deck_state$git_clean)) {
  commit_line <- paste0(commit_line, ", with files of R_paper/ not as committed")
}
sample_line <- "The sample is not defined yet"
sample_file <- file.path(CLEAN_DATA_DIR, "sample.rds")
if (file.exists(sample_file)) {
  sample_line <- latex_text(paper_sample_note(readRDS(sample_file)))
}
run_line <- if_else(QUICK_RUN, "Quick run", "Run of the paper")
if (USE_SYNTHETIC_DATA) {
  run_line <- paste(run_line, "on synthetic data")
}
lines <- c(
  "% Written by R_paper/10_build_deck.R. Do not edit: a new run overwrites it.",
  "\\documentclass[10pt, aspectratio=169]{beamer}",
  "\\usepackage{econslides}",
  "% No page of its own for a section: each part has its slide of contents",
  "\\molochset{sectionpage=none}",
  "\\usepackage[export]{adjustbox}",
  "% Long captions: one line where possible, so that the exhibit keeps the height",
  "\\setbeamerfont{frametitle}{size=\\small}",
  "\\title{The exhibits of the paper}",
  paste0("\\subtitle{", latex_text(run_line), "}"),
  paste0("\\date{", format(Sys.Date(), "%Y-%m-%d"), "}"),
  paste0("\\author{", sample_line, "}"),
  paste0("\\institute{", latex_text(commit_line), "}"),
  "\\begin{document}",
  "\\maketitle",
  "\\begin{frame}{Overview}",
  "\\footnotesize",
  "\\begin{itemize}",
  "\\item \\hyperlink{code}{\\textcolor{oiblue}{The code behind the exhibits}}"
)
for (k in seq_along(sections)) {
  n_exhibits <- sum(exhibits$section == sections[k])
  lines <- c(lines, paste0(
    "\\item \\hyperlink{section", k, "}{\\textcolor{oiblue}{",
    latex_text(sections[k]), "}} (", n_exhibits,
    if_else(n_exhibits == 1, " exhibit)", " exhibits)")
  ))
}
lines <- c(lines, "\\item \\hyperlink{notshown}{\\textcolor{oiblue}{Not shown}}",
           "\\end{itemize}", "\\end{frame}")

# Which code wrote the exhibits: per script, when it wrote them, the commit and
# whether the files of R_paper/ were as committed (register_exhibits()). A list
# written before these columns existed has none: "not recorded". One row per
# script, as a script writes all its exhibits in one run; first(): the value of
# the first row.
for (column in c("written", "commit", "code")) {
  if (!(column %in% names(exhibits))) {
    exhibits[[column]] <- NA_character_
  }
}
# n_states first: summarise() reads a column it has already summarised as the
# summary
code_rows <- exhibits %>%
  group_by(script) %>%
  summarise(n_states = n_distinct(paste(written, commit, code)),
            n_exhibits = n(), written = first(written), commit = first(commit),
            code = first(code)) %>%
  ungroup() %>%
  arrange(script)
stopifnot(all(code_rows$n_states == 1))
lines <- c(lines, "\\begin{frame}[label=code]{The code behind the exhibits}",
           "\\footnotesize", "\\centering",
           "\\begin{tabular}{lrlll}", "\\toprule",
           "Script & Exhibits & Written & Commit & Code \\\\", "\\midrule")
for (i in seq_len(nrow(code_rows))) {
  cells <- c(code_rows$written[i], code_rows$commit[i], code_rows$code[i])
  cells[is.na(cells)] <- "not recorded"
  lines <- c(lines, paste0(
    "\\texttt{", latex_text(code_rows$script[i]), "} & ", code_rows$n_exhibits[i],
    " & ", paste(latex_text(cells), collapse = " & "), " \\\\"
  ))
}
code_note <- paste(
  "Code: as committed if the files of R_paper/ and renv.lock were as committed",
  "when the script wrote its exhibits; changed if not, and then the commit does",
  "not say which code ran; unknown where git could not be asked."
)
lines <- c(lines, "\\bottomrule", "\\end{tabular}",
           paste0("\\slidenote{", latex_text(code_note), "}"), "\\end{frame}")

# 3. Per part: its contents, then one slide per exhibit ------------------------
for (k in seq_along(sections)) {
  section_exhibits <- exhibits %>%
    filter(section == sections[k])
  lines <- c(lines, paste0("\\section{", latex_text(sections[k]), "}"),
             paste0("\\begin{frame}[label=section", k, "]{",
                    latex_text(sections[k]), "}"),
             "\\footnotesize",
             "\\begin{enumerate}")
  for (i in seq_len(nrow(section_exhibits))) {
    lines <- c(lines, paste0("\\item ", latex_text(section_exhibits$caption[i]),
                             " (\\texttt{", latex_text(section_exhibits$id[i]),
                             "})"))
  }
  lines <- c(lines, "\\end{enumerate}", "\\end{frame}")

  for (i in seq_len(nrow(section_exhibits))) {
    exhibit <- section_exhibits[i, ]
    frame_title <- latex_text(exhibit$caption)
    lines <- c(lines, paste0("\\begin{frame}{", frame_title, "}"))
    # A second line of the title (of 105 characters) takes about 6% of the
    # height of the frame
    title_height <- 0.06 * (ceiling(nchar(frame_title) / 105) - 1)
    exhibit_file <- file.path(exhibit_folder, exhibit$file)
    if (exhibit$type == "table") {
      # In this deck only: a table shrinks to the frame, however long it is, so
      # that one can check it; the paper takes it at its natural size
      max_height <- 0.82 - title_height
      lines <- c(
        lines,
        paste0("\\begin{adjustbox}{max width=\\textwidth, max totalheight=",
               sprintf("%.2f", max_height), "\\textheight, center}"),
        "\\footnotesize",
        paste0("\\input{", exhibit_file, "}"),
        "\\end{adjustbox}"
      )
    } else {
      # Natural size whenever it fits: only what is too tall for the frame
      # shrinks. A line of the note (of 120 characters) takes about 4.1% of the
      # height.
      note_height <- 0.041 * ceiling(nchar(exhibit$note) / 120)
      max_height <- 0.88 - title_height - note_height
      lines <- c(
        lines,
        "\\centering",
        paste0("\\includegraphics[max width=\\textwidth, max totalheight=",
               sprintf("%.3f", max_height), "\\textheight]{", exhibit_file, "}")
      )
      if (exhibit$note != "") {
        lines <- c(lines, paste0("\\slidenote{", latex_text(exhibit$note), "}"))
      }
    }
    lines <- c(lines, "\\end{frame}")
  }
}

# 4. What is listed but has no file --------------------------------------------
lines <- c(lines, "\\section{Not shown}",
           "\\begin{frame}[allowframebreaks, label=notshown]{Not shown}",
           "\\footnotesize")
if (length(files_missing) == 0) {
  lines <- c(lines, "Every exhibit in the list has its file.")
} else {
  lines <- c(lines, "\\begin{itemize}")
  for (file_missing in files_missing) {
    lines <- c(lines, paste0("\\item In the list of exhibits, but the file does ",
                             "not exist: ", latex_text(file_missing)))
  }
  lines <- c(lines, "\\end{itemize}")
}
lines <- c(lines, "\\end{frame}", "\\end{document}")

# 5. Write and compile ---------------------------------------------------------
tex_file <- file.path(DECK_DIR, paste0(DECK_FILE, ".tex"))
# enc2utf8() and useBytes: the text goes out in UTF-8, as pdflatex reads it,
# whatever the locale of the session
writeLines(enc2utf8(lines), tex_file, useBytes = TRUE)
stopifnot(file.copy(file.path("R_paper", "econslides.sty"), DECK_DIR, overwrite = TRUE))

#' Compiles the deck: pdflatex runs in the folder of the deck, with relative
#' paths, so that the path may have spaces in it. setwd() is the one way to run
#' it there; on.exit() sets the old folder back however the function ends, also
#' after an error (style.md has no setwd(); r-reviewer, 2026-12-04).
#'
#' @param deck_dir  the folder of the deck
#' @param deck_file the name of the deck without its extension
#' @return "compiled", or what went wrong
compile_deck <- function(deck_dir, deck_file) {
  old_directory <- setwd(deck_dir)
  on.exit(setwd(old_directory))
  auxiliary_files <- paste0(deck_file, c(".aux", ".nav", ".out", ".snm", ".toc",
                                         ".vrb"))
  # Nothing from an earlier run: no old deck that looks current after a
  # failure. unlink(): deletes files, and says nothing if a viewer holds one
  # open.
  unlink(c(paste0(deck_file, c(".pdf", ".log")), auxiliary_files))
  if (file.exists(paste0(deck_file, ".pdf"))) {
    return("the old deck could not be deleted: close it in the PDF viewer")
  }
  # Sys.which(): the path of a program, empty if it is not on the PATH
  if (Sys.which("pdflatex") == "") {
    return("pdflatex is missing")
  }
  # Two passes, for the links and the numbers of the frames. stdout and stderr
  # = TRUE: pdflatex writes its messages to R; RStudio needs that, as its R
  # session has no console (R/summary_statistics/presentation.R, 2026-11-25).
  # suppressWarnings(): R warns when a program ends with an error, which the
  # status says. attr(): the exit status, which R attaches only if it is not 0.
  for (pass in 1:2) {
    console <- suppressWarnings(system2(
      "pdflatex", c("-interaction=nonstopmode", paste0(deck_file, ".tex")),
      stdout = TRUE, stderr = TRUE
    ))
    status <- attr(console, "status")
    if (is.null(status)) {
      status <- 0
    }
  }
  unlink(auxiliary_files)
  if (status != 0 || !file.exists(paste0(deck_file, ".pdf"))) {
    return(paste0("pdflatex failed; see ", deck_file, ".log. Its last ",
                  "messages:\n", paste(tail(console, 10), collapse = "\n")))
  }
  "compiled"
}
deck_status <- compile_deck(DECK_DIR, DECK_FILE)
if (deck_status != "compiled") {
  stop("The deck was not compiled: ", deck_status, "\nIts source: ", tex_file)
}
message("Deck: ", file.path(DECK_DIR, paste0(DECK_FILE, ".pdf")), " (",
        nrow(exhibits), " exhibits; ", length(files_missing), " listed without a file)")
