################################################################################
# presentation.R — the deck of the summary statistics: every table, figure and map
#                  of a sample on a frame of its own, rebuilt whenever they change
# Inputs : the list of exhibits, or exhibits.csv in output_dir; the files it names;
#          econslides.sty next to this code
# Outputs: in output_dir: summary_statistics.tex, .pdf and .log, econslides.sty
# Checks : an exhibit whose file does not exist is listed under "Not shown"
################################################################################

# The blocks of the summary statistics, for the section "Not shown". A block counts
# as shown by its letter, so that a section can change the rest of its name.
DECK_BLOCKS <- tribble(
  ~letter, ~block,                     ~reason,
  "0",     "0. Data cleaning",         "Its tables need the cleaning report, and belong to the full sample.",
  "A",     "A. Recruitment",           "Response rates need the sampling frame, which belongs to the full sample.",
  "B",     "B. Survey metadata",       "The sample does not have the meta data of the survey.",
  "C",     "C. Selection",             "The comparison needs a completer and a break-off.",
  "D",     "D. Experts and firms",     "None of its variables is in the sample.",
  "E",     "E. The market",            "None of its variables is in the sample.",
  "F",     "F. Prices and beliefs",    "None of its variables is in the sample.",
  "G",     "G. Barriers and criteria", "None of its variables is in the sample.",
  "H",     "H. Preferences",           "None of its variables is in the sample.",
  "I",     "I. Heating context",       "None of its variables is in the sample.",
  "J",     "J. The vignettes",         "None of its variables is in the sample.",
  "K",     "K. The vignette draw",     "No expert of the sample has an arm.",
  "L",     "L. Agreement between experts", "No arm with two experts who answered, or an expert answered a vignette twice (block K).",
  "M",     "M. Slope heterogeneity",   "No arm with answered vignettes of two groups.",
  "N",     "N. The vignettes against behaviour", "No expert answered all six vignettes and gave the shares of Q10b or Q11b.",
  "O",     "O. The staircases",        "No completer, or the sample does not have the staircases.",
  "P",     "P. The arms and the course on heat pumps", "The sample does not have the arm, or the answers of Q24."
)
DECK_FILE <- "summary_statistics"

#' The deck of the summary statistics of one sample, written and compiled in its
#' folder. It always shows the current files: run_summary_statistics() rebuilds it
#' whenever they change, and it can run alone on an existing folder, as it needs only
#' exhibits.csv.
#'
#' If pdflatex is missing or fails, or a viewer holds the old deck open, this gives a
#' message and does not stop: the .tex stays, and the exhibits are not lost.
#'
#' @param exhibits     the list of exhibits, from the sections; NULL: read
#'                     exhibits.csv in output_dir
#' @param output_dir   the summary statistics folder, with tables/, figures/, maps/
#' @param sample_label what the sample is, plain text, for the first slide
#' @param experts      one row per expert of the sample; NULL: no count on the
#'                     first slide
#' @param vignettes    one row per expert x vignette of the sample; NULL: as above
#' @param title        the title of the first slide; the output script of the
#'                     models passes its own
#' @param deck_file    the name of the deck's files, without extension
#' @param deck_blocks  the blocks of the deck, as DECK_BLOCKS, for "Not shown"
#' @param author       the line under the subtitle; NULL: the size of the sample
#' @param not_shown    plain text, one line per item the caller left out, listed
#'                     under "Not shown"
#' @return the path of the .pdf if it was written, otherwise NA, invisibly
build_presentation <- function(exhibits = NULL, output_dir, sample_label,
                               experts = NULL, vignettes = NULL,
                               title = "Summary statistics", deck_file = DECK_FILE,
                               deck_blocks = DECK_BLOCKS, author = NULL,
                               not_shown = character(0)) {
  # 1. The exhibits in the order of the deck -----------------------------------
  if (is.null(exhibits)) {
    # Everything as text, so that a column without any entry stays a column of text
    exhibits <- read_csv(file.path(output_dir, "exhibits.csv"),
                         show_col_types = FALSE,
                         col_types = cols(.default = col_character()))
  }
  if (!has_columns(exhibits, "block")) {
    # No section wrote anything: no exhibit, but the columns the code below expects
    exhibits <- exhibit_row("", "", "", "", "", "", "")[0, ]
  }
  # A section per block in the order of the exhibits; in a block all experts first,
  # then the groups, each in the order of their exhibits. match(): the position in
  # the vector, so that arrange() follows it. coalesce(): the first value that is
  # not NA, as a column read from the file has NA where a section wrote no note
  exhibits <- exhibits %>%
    mutate(note = coalesce(note, ""),
           block_order = match(block, unique(block)),
           group_order = match(group, c(ALL_EXPERTS, EXPERT_GROUPS)),
           row_order = row_number(),
           has_file = file.exists(file.path(output_dir, file))) %>%
    arrange(block_order, group_order, row_order)
  files_missing <- exhibits$file[!exhibits$has_file]
  exhibits <- exhibits %>%
    filter(has_file)

  # 2. The first slide and the overview ----------------------------------------
  # system2(): runs a program. tryCatch(): an empty answer instead of a stop if git
  # is missing or this is no repository; the question is only which run the deck shows
  commit <- tryCatch(
    suppressWarnings(system2("git", c("rev-parse", "--short", "HEAD"),
                             stdout = TRUE, stderr = FALSE)),
    error = function(error_message) character(0)
  )
  if (length(commit) == 0) {
    commit <- "unknown"
  }
  sample_size <- "Number of experts and vignettes not given"
  # The size of the sample, however small (Max, 2026-11-24)
  if (!is.null(experts) && !is.null(vignettes)) {
    sample_size <- paste0(fmt_int(nrow(experts)), " experts, ",
                          fmt_int(nrow(vignettes)), " vignettes, of which ",
                          fmt_int(sum(!is.na(vignettes$vig_rec))), " answered")
  }
  if (!is.null(author)) {
    sample_size <- latex_text(author)
  }
  blocks <- unique(exhibits$block)
  lines <- c(
    "% Written by build_presentation() in R/summary_statistics/presentation.R.",
    "% Do not edit: a new run overwrites it.",
    "\\documentclass[10pt, aspectratio=169]{beamer}",
    "\\usepackage{econslides}",
    "\\usepackage[export]{adjustbox}",
    "% Long captions: one line where possible, so that the exhibit keeps the height",
    "\\setbeamerfont{frametitle}{size=\\small}",
    paste0("\\title{", latex_text(title), "}"),
    paste0("\\subtitle{", latex_text(sample_label), "}"),
    paste0("\\date{", format(Sys.Date(), "%Y-%m-%d"), "}"),
    paste0("\\author{", sample_size, "}"),
    paste0("\\institute{Commit ", latex_text(commit), "}"),
    "\\begin{document}",
    "\\maketitle",
    "\\begin{frame}{Overview}",
    "\\footnotesize",
    "\\begin{itemize}"
  )
  for (k in seq_along(blocks)) {
    n_exhibits <- sum(exhibits$block == blocks[k])
    lines <- c(lines, paste0(
      "\\item \\hyperlink{block", k, "}{\\textcolor{oiblue}{",
      latex_text(blocks[k]), "}} (", n_exhibits,
      if_else(n_exhibits == 1, " exhibit)", " exhibits)")
    ))
  }
  lines <- c(lines, "\\item \\hyperlink{notshown}{\\textcolor{oiblue}{Not shown}}",
             "\\end{itemize}", "\\end{frame}")

  # 3. One frame per exhibit ---------------------------------------------------
  for (k in seq_along(blocks)) {
    lines <- c(lines, paste0("\\section{", latex_text(blocks[k]), "}"))
    block_exhibits <- exhibits %>%
      filter(block == blocks[k])
    for (i in seq_len(nrow(block_exhibits))) {
      exhibit <- block_exhibits[i, ]
      # The first frame of a block is where the overview links to
      frame_label <- if_else(i == 1, paste0("[label=block", k, "]"), "")
      frame_title <- paste0(latex_text(exhibit$caption), " -- ",
                            latex_text(exhibit$group), " (", exhibit$placement, ")")
      lines <- c(lines,
                 paste0("\\begin{frame}", frame_label, "{", frame_title, "}"))
      # A second line of the title (of 105 characters) takes about 6% of the height
      # of the frame
      title_height <- 0.06 * (ceiling(nchar(frame_title) / 105) - 1)
      if (exhibit$type == "table") {
        # In this deck only: a table shrinks to the frame, however long it is, so
        # that one can check it; the paper takes it at its natural size
        max_height <- 0.82 - title_height
        lines <- c(
          lines,
          paste0("\\begin{adjustbox}{max width=\\textwidth, max totalheight=",
                 sprintf("%.2f", max_height), "\\textheight, center}"),
          "\\footnotesize",
          paste0("\\input{", exhibit$file, "}"),
          "\\end{adjustbox}"
        )
      } else {
        # Natural size whenever it fits: only what is too tall for the frame shrinks.
        # A line of the note (of 120 characters) takes about 4.1% of the height.
        note_height <- 0.041 * ceiling(nchar(exhibit$note) / 120)
        max_height <- 0.88 - title_height - note_height
        lines <- c(
          lines,
          "\\centering",
          paste0("\\includegraphics[max width=\\textwidth, max totalheight=",
                 sprintf("%.3f", max_height), "\\textheight]{", exhibit$file, "}")
        )
        if (exhibit$note != "") {
          lines <- c(lines, paste0("\\slidenote{", latex_text(exhibit$note), "}"))
        }
      }
      lines <- c(lines, "\\end{frame}")
    }
  }

  # 4. What the sample does not have -------------------------------------------
  # str_extract(): the part of the text that matches, here up to the first period
  blocks_missing <- deck_blocks %>%
    filter(!(letter %in% str_extract(blocks, "^[^.]+")))
  lines <- c(lines, "\\section{Not shown}",
             "\\begin{frame}[allowframebreaks, label=notshown]{Not shown}",
             "\\footnotesize")
  if (nrow(blocks_missing) == 0 && length(files_missing) == 0 &&
      length(not_shown) == 0) {
    lines <- c(lines, "Every block wrote exhibits for this sample.")
  } else {
    lines <- c(lines, "\\begin{itemize}")
    for (k in seq_len(nrow(blocks_missing))) {
      lines <- c(lines, paste0("\\item \\textbf{",
                               latex_text(blocks_missing$block[k]), "}: ",
                               latex_text(blocks_missing$reason[k])))
    }
    for (file_missing in files_missing) {
      lines <- c(lines, paste0("\\item In the list of exhibits, but the file does ",
                               "not exist: ", latex_text(file_missing)))
    }
    for (item in not_shown) {
      lines <- c(lines, paste0("\\item ", latex_text(item)))
    }
    lines <- c(lines, "\\end{itemize}")
  }
  lines <- c(lines, "\\end{frame}", "\\end{document}")

  # 5. Write and compile -------------------------------------------------------
  tex_file <- file.path(output_dir, paste0(deck_file, ".tex"))
  # enc2utf8() and useBytes: the text goes out as it is, in UTF-8 as pdflatex reads
  # it, whatever the locale of the session
  writeLines(enc2utf8(lines), tex_file, useBytes = TRUE)
  file.copy(file.path("R", "summary_statistics", "econslides.sty"), output_dir,
            overwrite = TRUE)

  # pdflatex runs in the folder of the deck, with relative paths, so that its path
  # may have spaces in it, and the deck does not depend on where the folder is.
  # on.exit(): back to the old folder when the function ends, also after an error
  old_directory <- setwd(output_dir)
  on.exit(setwd(old_directory))
  log_path <- file.path(output_dir, paste0(deck_file, ".log"))
  auxiliary_files <- paste0(deck_file, c(".aux", ".nav", ".out", ".snm", ".toc",
                                         ".vrb"))
  # Nothing from an earlier run: no old deck that looks current after a failure,
  # and no auxiliary files that could carry an error over. unlink(): deletes files,
  # and says nothing if a viewer holds one open
  unlink(c(paste0(deck_file, c(".pdf", ".log")), auxiliary_files))
  if (file.exists(paste0(deck_file, ".pdf"))) {
    message("The deck was not compiled, its old version could not be deleted: close ",
            file.path(output_dir, paste0(deck_file, ".pdf")),
            " in the PDF viewer and run again")
    return(invisible(NA_character_))
  }
  # Sys.which(): the path of a program, empty if it is not on the PATH
  if (Sys.which("pdflatex") == "") {
    message("The deck was not compiled, pdflatex is missing. Its source: ", tex_file)
    return(invisible(NA_character_))
  }
  # Two passes, for the links and the numbers of the frames. stdout and stderr =
  # TRUE: pdflatex writes its messages to R, which keeps them in console. RStudio
  # needs that: its R session has no console, so with FALSE pdflatex gets no valid
  # output and stops at its first line, before it writes its log (MiKTeX: "Bad
  # file descriptor"; every deck compiled from RStudio failed so, 2026-11-09 to
  # 2026-11-25). suppressWarnings(): R warns when a program ends with an error,
  # which the status below says. attr(): the exit status, which R attaches only if
  # it is not 0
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
    if (file.exists(paste0(deck_file, ".log"))) {
      message("The deck did not compile without errors. See the log: ", log_path,
              "\nIts source: ", tex_file)
    } else {
      # Without a log, only the messages of pdflatex say why. tail(): the last lines
      message("The deck was not compiled: pdflatex stopped before it wrote its log. ",
              "Its last messages:\n", paste(tail(console, 10), collapse = "\n"),
              "\nIts source: ", tex_file)
    }
    return(invisible(NA_character_))
  }
  pdf_path <- file.path(output_dir, paste0(deck_file, ".pdf"))
  message("Deck: ", pdf_path, " (", nrow(exhibits), " exhibits)")
  invisible(pdf_path)
}
