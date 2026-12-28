################################################################################
# 10_build_deck.R — the deck of every exhibit of the paper, one per slide, in the
#                   order of the paper, each after a slide on how to read it,
#                   to review the results (not the talk)
# Inputs : EXHIBITS_DIR/exhibits.csv and the files it names (the scripts 03 to
#          09); R_paper/docs/exhibit_guide.csv (the reading guide);
#          R_paper/econslides.sty
# Outputs: DECK_DIR/paper_exhibits.tex, .pdf and .log, econslides.sty
# Checks : an exhibit whose file does not exist is listed under "Not shown",
#          and so is one without a row in the reading guide;
#          the slide after the overview shows, per script, when it wrote its
#          exhibits, the commit and whether the code was as committed;
#          pdflatex's exit status
################################################################################
# The deck needs nothing but the exhibits folder, so it can be built again after
# any single script (plan of the paper, section 5.6). It shows the main text part
# by part, then the appendix in the same order, then what is only in the deck and
# not for the paper (Max, 2026-12-23), each part with a slide of its contents.
# Ported from build_presentation() in R/summary_statistics/presentation.R
# (2026-12-04).
# The reading guide (Max, 2026-12-07, decisions of 3 December, 24.4 (c):
# slides on which he can see all the results): each part opens with a slide on
# what it asks, which models and measures it uses and where the econometrics
# report (docs/econometrics/) explains them; each exhibit follows a slide on
# what it shows and how to read it. The texts are in
# R_paper/docs/exhibit_guide.csv, written by hand, one row per exhibit id and
# one per part ("part:<part>"); they describe the exhibits and hold no number
# of the data, so the deck shows the numbers only in the exhibits.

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
         placement_order = match(placement, PLACEMENTS),
         part_order = match(part, names(PAPER_PARTS))) %>%
  arrange(placement_order, part_order, script, order)
if (anyNA(exhibits$part_order) || anyNA(exhibits$placement_order)) {
  stop("exhibits.csv has a part or a placement that the deck does not know")
}
files_missing <- exhibits$file[!exhibits$has_file]
exhibits <- exhibits %>%
  filter(has_file)

# The reading guide, one row per exhibit id and one per part ("part:<part>")
guide_file <- file.path("R_paper", "docs", "exhibit_guide.csv")
if (!file.exists(guide_file)) {
  stop("No reading guide: ", guide_file)
}
guide <- read_csv(guide_file, show_col_types = FALSE,
                  col_types = cols(.default = col_character()))
# problems(): the rows read_csv() could not read as they are, such as a row
# with an unquoted comma in a text, whose last part it drops with only a
# warning (r-reviewer, 2026-12-07)
if (nrow(problems(guide)) > 0) {
  stop(guide_file, " has rows that cannot be read as they are, the first in line ",
       problems(guide)$row[1], ": put a text with a comma in double quotes")
}
if (!identical(names(guide), c("id", "what", "read", "report")) ||
    anyDuplicated(guide$id) > 0) {
  stop(guide_file, " must have the columns id, what, read and report, each id once")
}
# A row whose three texts are blank counts as no row
guide <- guide %>%
  mutate(what = coalesce(what, ""), read = coalesce(read, ""),
         report = coalesce(report, "")) %>%
  filter(what != "" | read != "" | report != "")
exhibits <- exhibits %>%
  left_join(guide %>%
              rename(guide_what = what, guide_read = read, guide_report = report),
            by = "id", relationship = "many-to-one")
# A figure of effects that effect_figures() spreads over several pages (07,
# 09) has the ids <id>, <id>_2, <id>_3: a later page without a row of its own
# takes the row of the first page and no slide of the guide, as it follows that
# page, so the guide needs no row for a number of pages that the data decide.
# str_remove(): the text without the part the pattern matches; "_[0-9]+$": an
# underscore and digits at the end
first_page_id <- str_remove(exhibits$id, "_[0-9]+$")
first_page <- match(first_page_id, exhibits$id)
exhibits$continued <- is.na(exhibits$guide_what) & first_page_id != exhibits$id &
  !is.na(first_page)
exhibits$guide_what[exhibits$continued] <- exhibits$guide_what[first_page[exhibits$continued]]
exhibits$guide_read[exhibits$continued] <- exhibits$guide_read[first_page[exhibits$continued]]
exhibits$guide_report[exhibits$continued] <- exhibits$guide_report[first_page[exhibits$continued]]
without_guide <- exhibits$id[is.na(exhibits$guide_what)]
# Rows of the guide for an exhibit this run did not list, such as a figure a
# script draws only where the data allow it
guide_unused <- setdiff(guide$id[!startsWith(guide$id, "part:")], exhibits$id)
# The parts: each part of the deck needs its row, and a row of a part the deck
# does not know is a typo
parts_without_guide <- setdiff(paste0("part:", unique(exhibits$part)), guide$id)
parts_unknown <- setdiff(guide$id[startsWith(guide$id, "part:")],
                         paste0("part:", names(PAPER_PARTS)))

#' The lines of a slide of the reading guide: three paragraphs, each with its
#' heading, the texts escaped for LaTeX (latex_text()). allowframebreaks: since
#' the notes became short (2026-12-09), the guide holds the definitions they
#' left, and a long text goes on to a second slide.
#'
#' @param title    the title of the slide, as LaTeX
#' @param headings the three headings
#' @param texts    the three texts; an empty one is left out
#' @return character vector, the lines of the frame
guide_frame <- function(title, headings, texts) {
  frame <- c(paste0("\\begin{frame}[allowframebreaks]{", title, "}"), "\\small")
  for (k in seq_along(texts)) {
    if (texts[k] != "") {
      frame <- c(frame, paste0("\\textbf{\\textcolor{oiblue}{", headings[k], "}} ",
                               latex_text(texts[k])), "", "\\medskip")
    }
  }
  c(frame, "\\end{frame}")
}
# The deck reads the exhibits from their folder: the two folders are side by
# side in the folder of the run (config.R), so the path from the deck to an
# exhibit is ../exhibits/<file>
stopifnot(dirname(DECK_DIR) == dirname(EXHIBITS_DIR))
exhibit_folder <- file.path("..", basename(EXHIBITS_DIR))

# The sections of the deck: each part of the main text, then of the appendix,
# then of what is not for the paper (Max, 2026-12-23)
section_prefixes <- c(main = "", appendix = "Appendix: ", deck = "Not for the paper: ")
exhibits <- exhibits %>%
  mutate(section = paste0(section_prefixes[placement], PAPER_PARTS[part]))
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
  "\\item \\hyperlink{reading}{\\textcolor{oiblue}{How to read this deck}}",
  "\\item \\hyperlink{shared}{\\textcolor{oiblue}{What the notes leave out}}",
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
lines <- c(
  lines,
  "\\begin{frame}[label=reading]{How to read this deck}",
  "\\small",
  "\\begin{itemize}",
  paste0("\\item Each part of the paper opens with a slide on what it asks, which ",
         "models and measures it uses, and which section of the econometrics ",
         "report explains them."),
  paste0("\\item Each exhibit follows a slide on what it shows and how to read it. ",
         "These slides describe the exhibit and hold no number of the data: the ",
         "numbers are in the exhibit itself, as the scripts wrote it."),
  paste0("\\item The econometrics report, \\texttt{R\\_paper/docs/econometrics/",
         "empirical\\_strategy.pdf} (compile \\texttt{empirical\\_strategy.tex} ",
         "beside it if the PDF is missing), explains the methods on made-up or ",
         "synthetic numbers."),
  paste0("\\item The main text comes first, part by part, then the appendix in the ",
         "same order, and last what is only in this deck, not for the paper."),
  paste0("\\item The notes of the exhibits are short; what they all share is on ",
         "the next slide."),
  "\\end{itemize}",
  "\\end{frame}"
)
# What the notes leave out, as every note repeated it (Max, 2026-12-09,
# ToDos/exhibits_plan_261209.md, Q3 (a), and 3.2 of that plan: said once, on
# the deck's slides and in the report): the sample, the five fits and how they
# were estimated, the draws of this run, the reference vignette, how the
# standard errors and intervals are made, the marks in full, and Max's two
# sentences of 5 December in full (decisions of 3 December, 14.16.3 and
# 14.16.4), whose short forms the notes keep. No number of the data but the
# sample's counts, as on the title page. The numbers of draws are the settings
# of this run (config.R), which the name of its folder holds; the slide on the
# code says whether every exhibit comes from that code.
models_text <- paste0(paste(label_of(names(FIT_DESCRIPTIONS), FIT_DESCRIPTIONS, "fit"),
                            collapse = ". "),
                      ". The options of the models, and of the analysis without a ",
                      "model, take the gas and the oil heating as one.")
estimation_text <- paste0("Each fit is estimated per group by simulated maximum likelihood, ",
                          "with ", fmt_int(N_DRAWS_MODEL), " Halton draws per expert.")
if (!is.na(N_DRAWS_FINAL)) {
  estimation_text <- paste0("Each fit is estimated per group by simulated maximum likelihood, ",
                            "with ", fmt_int(N_DRAWS_FINAL), " Halton draws per expert.")
}
if (IMPORTANCE_FINAL) {
  estimation_text <- paste0(
    "Each fit is estimated per group by simulated maximum likelihood, with ",
    fmt_int(N_DRAWS_FINAL), " draws per expert by importance sampling: ",
    fmt_num(100 * (1 - IMPORTANCE_SHARE_PRIOR), 0), "% of them around the expert's ",
    "most likely tastes at the fit's maximum on ", fmt_int(N_DRAWS_PLAIN),
    " Halton draws (for a fit without year × demand, at that of the same model ",
    "with it), ", fmt_num(100 * IMPORTANCE_SHARE_PRIOR, 0), "% from the model's own ",
    "distribution, each draw weighted by the model's density over that of the mixture."
  )
}
draws_text <- paste0(
  "The other draws of this run: ", fmt_int(N_DRAWS_PREDICTION), " Halton draws of the ",
  "tastes for the probabilities, effects and shares; ", fmt_int(N_DRAWS_KR),
  " Krinsky-Robb draws for their standard errors and intervals; ",
  fmt_int(AGREEMENT_REPLICATES), " bootstrap replicates over experts in the analysis ",
  "without a model, and as many permutations or uniform draws in the tests of the ",
  "draw of the vignettes; ", fmt_int(N_COVERAGE_ESTIMATES), " simulated estimates in ",
  "the coverage check of question 3; ", fmt_int(ROBUST_DRAWS), " draws for the ",
  "robust likelihood-ratio test."
)
intervals_text <- paste(
  "Standard errors and 95% intervals of the models: Krinsky-Robb draws of the",
  "coefficients from the covariance matrix of the jackknife over experts (CV3),",
  "each expert left out once; an interval runs from the 2.5th to the 97.5th",
  "percentile of the draws, unless the exhibit names another method. The",
  "sandwich, the second standard error of the tables of coefficients and of the",
  "tests, is the cluster-robust sandwich, clustered by expert."
)
# The intervals of the ratios of question 3 (09), in full as the notes gave
# them until 2026-12-09 (decisions of 3 December, 14.16.1 (b), 14.17, 15.4 (b),
# 17.3 (b), 17.4 (b), 17.5 (b), 19.3 (b)); the notes keep "(BC)" (since
# 2026-12-14, with the columns that keep the percentile interval, until then
# "BC for shares"), "c: coverage below 90%" and "d: draws all on one side"
ratio_text <- paste(
  "Intervals of the unadjusted share explained, the noise share and the",
  "noise-adjusted share explained (question 3): the",
  "percentile interval or Efron's bias-corrected one (BC), whose levels move",
  "with the share of the draws below the estimate, as the draws of these",
  "ratios can lie off the estimate (that share per row: section 19 of the",
  "check file); where half of them lie below it, BC is the",
  "percentile interval. One method for every row, the one whose coverage lies",
  "nearer 95% on average in a check that takes the estimates as the truth,",
  "draws simulated estimates of both models from the jackknife's variance,",
  "each with its own draws, and counts how often each interval covers, among",
  "the simulated estimates where it is bounded and over the rows against the",
  "heat pump whose intervals the tables show. The check sees the curvature of",
  "the ratios, not the simulation error of the fits, a distribution of the",
  "estimates that is not normal, or a variance that rests on a few experts.",
  "c: the interval covered less than 90% of the simulated estimates where it",
  "is bounded, or was bounded in none of them, so it is less reliable than",
  "its level says. d: fewer than 2.5% of the draws lie on one side of the",
  "estimate, so the interval does not contain it, a sign that a variance is",
  "near 0; no interval can be trusted there. The interval of a ratio is shown",
  "only where what it divides by lies more than 1.96 standard errors of its",
  "draws above 0; otherwise it is unbounded, as Fieller's interval would be."
)
model_free_text <- paste(
  "Intervals without a model: plus or minus 1.96 standard errors of a",
  "bootstrap over experts with the vignettes held fixed (for a standard",
  "deviation, the root of the interval of the variance); for the share of the",
  "variance of the house or the expert effects that the attributes, the",
  "characteristics or the region explain, and for a value corrected by a",
  "reliability, Fieller's interval, the values a test at 5% does not reject,",
  "unbounded where what it divides by cannot be told from 0."
)
arms_text <- paste(
  "The groups were not drawn at random: an expert saw the district-heating option",
  "if district heating exists in their service area (Q6a), so a difference",
  "between the groups mixes the options offered with who the experts are."
)
association_text <- paste(
  "The characteristics vary only between experts: each number compares experts",
  "who differ in it, all else held fixed, and is not an effect of the",
  "characteristic. The stated prices and the expected changes were asked after",
  "the vignettes."
)
lines <- c(
  lines,
  "\\begin{frame}[label=shared, allowframebreaks]{What the notes leave out}",
  "\\footnotesize",
  "\\begin{itemize}",
  paste0("\\item ", sample_line),
  paste0("\\item ", latex_text(models_text)),
  paste0("\\item ", latex_text(estimation_text), " ", latex_text(draws_text)),
  paste0("\\item ", latex_text(REFERENCE_VIGNETTE_SENTENCE)),
  paste0("\\item ", latex_text(intervals_text)),
  paste0("\\item ", latex_text(ratio_text)),
  paste0("\\item ", latex_text(model_free_text)),
  paste0("\\item Marks of the tables of the models: ", latex_text(MARKS_IN_FULL)),
  paste0("\\item ", latex_text(arms_text)),
  paste0("\\item ", latex_text(association_text)),
  "\\end{itemize}",
  "\\end{frame}"
)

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
# The slide on what a part asks comes once, the first time the part comes: in
# the main text, or in the appendix where the main text has no exhibit of it
parts_introduced <- c()
for (k in seq_along(sections)) {
  section_exhibits <- exhibits %>%
    filter(section == sections[k])
  lines <- c(lines, paste0("\\section{", latex_text(sections[k]), "}"),
             # allowframebreaks: a long list goes on to a second slide
             paste0("\\begin{frame}[allowframebreaks, label=section", k, "]{",
                    latex_text(sections[k]), "}"),
             "\\footnotesize",
             "\\begin{enumerate}")
  for (i in seq_len(nrow(section_exhibits))) {
    lines <- c(lines, paste0("\\item ", latex_text(section_exhibits$caption[i]),
                             " (\\texttt{", latex_text(section_exhibits$id[i]),
                             "})"))
  }
  lines <- c(lines, "\\end{enumerate}", "\\end{frame}")
  part_key <- section_exhibits$part[1]
  if (!(part_key %in% parts_introduced)) {
    part_guide <- guide %>%
      filter(id == paste0("part:", part_key))
    if (nrow(part_guide) == 1) {
      lines <- c(lines, guide_frame(
        paste0(latex_text(PAPER_PARTS[[part_key]]), ": what it asks"),
        c("What this part asks.", "Models and measures.", "In the report:"),
        c(part_guide$what, part_guide$read, part_guide$report)
      ))
    }
    parts_introduced <- c(parts_introduced, part_key)
  }

  for (i in seq_len(nrow(section_exhibits))) {
    exhibit <- section_exhibits[i, ]
    frame_title <- latex_text(exhibit$caption)
    # The slide of the reading guide before the exhibit; none before a later
    # page of a figure, which follows the first page's
    if (is.na(exhibit$guide_what)) {
      lines <- c(lines, paste0("\\begin{frame}{How to read: ", frame_title, "}"),
                 "\\small", "\\textit{No reading guide for this exhibit yet.}",
                 "\\end{frame}")
    } else if (!exhibit$continued) {
      lines <- c(lines, guide_frame(
        paste("How to read:", frame_title),
        c("What it shows.", "How to read it.", "In the report:"),
        c(exhibit$guide_what, exhibit$guide_read, exhibit$guide_report)
      ))
    }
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
      # A note that would leave the figure less than half of the frame goes on
      # a frame of its own after it, and the figure takes the whole frame. Until
      # 2026-12-09 the note always stayed below the figure: the long notes of
      # fig_spread_yardstick and fig_explained_blocks left the one a sliver and
      # the other a negative height, which LaTeX takes as a scale below 0, so
      # that the figure showed upside down, its axes and intervals mirrored
      # (the deck of 8 December).
      note_on_own_frame <- exhibit$note != "" && max_height < 0.5
      if (note_on_own_frame) {
        max_height <- 0.88 - title_height
      }
      lines <- c(
        lines,
        "\\centering",
        paste0("\\includegraphics[max width=\\textwidth, max totalheight=",
               sprintf("%.3f", max_height), "\\textheight]{", exhibit_file, "}")
      )
      if (exhibit$note != "" && !note_on_own_frame) {
        lines <- c(lines, paste0("\\slidenote{", latex_text(exhibit$note), "}"))
      }
      if (note_on_own_frame) {
        # allowframebreaks: a note too long for one frame goes on to the next
        lines <- c(lines, "\\end{frame}",
                   paste0("\\begin{frame}[allowframebreaks]{Notes: ", frame_title, "}"),
                   paste0("\\slidenote{", latex_text(exhibit$note), "}"))
      }
    }
    lines <- c(lines, "\\end{frame}")
  }
}

# 4. What is listed but has no file --------------------------------------------
lines <- c(lines, "\\section{Not shown}",
           "\\begin{frame}[allowframebreaks, label=notshown]{Not shown}",
           "\\footnotesize")
# Each kind of gap only where there is one: paste0() of a text and an empty
# vector returns the text alone, so the slide listed four empty kinds until
# 2026-12-09 and never said that nothing is missing
gaps <- character(0)
if (length(files_missing) > 0) {
  gaps <- c(gaps, paste0("In the list of exhibits, but the file does not exist: ",
                         files_missing))
}
if (length(without_guide) > 0) {
  gaps <- c(gaps, paste0("Shown, but without a reading guide: ", without_guide))
}
if (length(parts_without_guide) > 0) {
  gaps <- c(gaps, paste0("A part without a reading guide: ", parts_without_guide))
}
if (length(parts_unknown) > 0) {
  gaps <- c(gaps, paste0("In the reading guide, a part the deck does not know: ",
                         parts_unknown))
}
if (length(gaps) == 0) {
  lines <- c(lines, "Every exhibit in the list has its file and its reading guide.")
} else {
  lines <- c(lines, "\\begin{itemize}", paste0("\\item ", latex_text(gaps)),
             "\\end{itemize}")
}
if (length(guide_unused) > 0) {
  lines <- c(lines, "", "\\medskip",
             paste0("In the reading guide, but not written by this run: ",
                    latex_text(paste(guide_unused, collapse = ", ")), "."))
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
# A slide whose text is too long runs off its bottom without an error: pdflatex
# only notes it in the log as an overfull \vbox (r-reviewer, 2026-12-07)
deck_log <- readLines(file.path(DECK_DIR, paste0(DECK_FILE, ".log")), warn = FALSE)
n_overfull <- sum(startsWith(deck_log, "Overfull \\vbox"))
if (n_overfull > 0) {
  warning(n_overfull, " slides of the deck run off their bottom (Overfull \\vbox in ",
          file.path(DECK_DIR, paste0(DECK_FILE, ".log")), ")")
}
message("Deck: ", file.path(DECK_DIR, paste0(DECK_FILE, ".pdf")), " (",
        nrow(exhibits), " exhibits; ", length(files_missing), " listed without a file; ",
        length(without_guide), " without a reading guide; ", length(parts_without_guide),
        " parts without one; ", n_overfull, " slides that run off their bottom)")
