################################################################################
# exhibits.R — what the tables, figures and maps of the paper's scripts share:
#              the list of exhibits and the numbers of the text, the state maps,
#              the kinds of figure that several scripts draw
# Inputs : labels.R; tables.R and figures.R (core files of the economics-r skill)
# Outputs: EXHIBITS_DIR/exhibits.csv, numbers.csv, numbers.tex (through
#          register_exhibits() and register_numbers())
# Checks : unknown labels and answers stop. No minimum cell: every cell is shown,
#          however few answers are behind it (Max, 2026-11-24 and 2026-12-04,
#          project profile)
################################################################################
# Copied from R/functions/exhibits.R and changed for the paper (2026-12-04): one
# list of exhibits for every script of R_paper/, one file per exhibit, as both
# arms and the three professions stand side by side in one exhibit, so the
# versions per profession and the functions that wrote them are gone. A script
# writes each exhibit to file.path(EXHIBITS_DIR, exhibit_path(id, type)) and
# adds its exhibit_row().

# 1. Text ----------------------------------------------------------------------

#' Plain text as LaTeX: the reserved characters are escaped, and symbols that
#' pdflatex does not read as they are become LaTeX, so that one label serves the
#' tables, the figures and Excel. The order matters: the symbols write $ and ^.
#' Backslashes and braces are not expected in plain text.
latex_text <- function(text) {
  text <- gsub("&", "\\&", text, fixed = TRUE)
  text <- gsub("%", "\\%", text, fixed = TRUE)
  text <- gsub("_", "\\_", text, fixed = TRUE)
  text <- gsub("#", "\\#", text, fixed = TRUE)
  text <- gsub("$", "\\$", text, fixed = TRUE)
  text <- gsub("~", "\\textasciitilde{}", text, fixed = TRUE)
  text <- gsub("^", "\\textasciicircum{}", text, fixed = TRUE)
  text <- gsub("²", "$^2$", text, fixed = TRUE)
  text <- gsub("₂", "$_2$", text, fixed = TRUE)
  text <- gsub("×", "$\\times$", text, fixed = TRUE)
  text <- gsub("≥", "$\\geq$", text, fixed = TRUE)
  text <- gsub("≤", "$\\leq$", text, fixed = TRUE)
  text <- gsub("−", "$-$", text, fixed = TRUE)
  text <- gsub("χ", "$\\chi$", text, fixed = TRUE)
  text <- gsub("→", "$\\rightarrow$", text, fixed = TRUE)
  text <- gsub("†", "$^\\dagger$", text, fixed = TRUE)
  text <- gsub("ø", "{\\o}", text, fixed = TRUE)
  text <- gsub("√", "$\\surd$", text, fixed = TRUE)
  text <- gsub("π", "$\\pi$", text, fixed = TRUE)
  text <- gsub("⁻¹", "$^{-1}$", text, fixed = TRUE)
  gsub("€", "\\texteuro{}", text, fixed = TRUE)
}

#' The label of each value; stops if a value has none, so that no raw name or
#' German answer reaches a table or figure
#'
#' @param values character vector or factor
#' @param labels named character vector: value -> label
#' @param what   what the values are, for the error message
label_of <- function(values, labels, what) {
  values <- as.character(values)
  missing_values <- setdiff(unique(values[!is.na(values)]), names(labels))
  if (length(missing_values) > 0) {
    stop("No label for the ", what, ": ", paste(missing_values, collapse = ", "),
         " (add it in R_paper/functions/labels.R)")
  }
  unname(labels[values])
}

#' The sentence of a note that says what the short names of its columns or
#' panels stand for (OUTCOME_LABELS_SHORT), for the outcomes it has and whose
#' short name a reader could not guess (OUTCOME_SHORT_MEANINGS), e.g.
#' "District: district heating; None: no recommendation." (short since
#' 2026-12-09, Q3 (a))
#'
#' @param outcomes the keys of the outcomes in the columns or panels, in their
#'                 order, e.g. c("Wärmepumpe", "Fernwärme")
#' @return the sentence, or "" if none needs it
short_columns_note <- function(outcomes) {
  # label_of() first, so that an outcome without a short name stops here
  short_names <- label_of(outcomes, OUTCOME_LABELS_SHORT, "outcome")
  to_explain <- outcomes %in% names(OUTCOME_SHORT_MEANINGS)
  if (!any(to_explain)) {
    return("")
  }
  parts <- paste0(short_names[to_explain], ": ",
                  OUTCOME_SHORT_MEANINGS[outcomes[to_explain]])
  paste0(paste(parts, collapse = "; "), ".")
}

# 2. The list of exhibits and the numbers of the text --------------------------
# Every script that writes an exhibit adds one row per file to
# EXHIBITS_DIR/exhibits.csv, through register_exhibits(). 10_build_deck.R builds
# the deck from that file, so that the deck cannot miss an exhibit, and each
# exhibit has one script that writes it (plan of the paper, section 5.1). A
# number that the text quotes is a LaTeX macro in EXHIBITS_DIR/numbers.tex,
# written by the script that computes it (register_numbers()).

# The parts of the paper, in their order. The deck shows the main text part by
# part, then the appendix in the same order.
PAPER_PARTS <- c(
  data = "The data and the survey",
  house = "Question 1: how advice depends on the house",
  heterogeneity = "Question 2: how heterogeneous the advice is",
  characteristics = "Question 3: how much the characteristics explain"
)
# The folder of each type of exhibit in EXHIBITS_DIR
EXHIBIT_FOLDERS <- c(table = "tables", figure = "figures", map = "maps")
# Where an exhibit is meant to go, in this order: the paper's main text, its
# appendix, or only the deck's backup, not the paper (Max, 2026-12-23)
PLACEMENTS <- c("main", "appendix", "deck")

#' Where an exhibit's file goes, relative to EXHIBITS_DIR: the folder of its
#' type, and its id as the file name, e.g. "tables/tab_design.tex"
#'
#' @param id   the exhibit's name, e.g. "tab_design"
#' @param type "table", "figure" or "map"
exhibit_path <- function(id, type) {
  extension <- if (type == "table") ".tex" else ".pdf"
  file.path(EXHIBIT_FOLDERS[[type]], paste0(id, extension))
}

#' One row of the list of exhibits
#'
#' @param part      the part of the paper, a name of PAPER_PARTS, e.g. "data"
#' @param id        the exhibit's name, e.g. "tab_design"; an exhibit written
#'                  once per arm ends in _fw or _nofw (project profile)
#' @param type      "table", "figure" or "map"
#' @param caption   the caption, plain text
#' @param placement "main" or "appendix" of the paper, or "deck": only in the
#'                  deck's backup, not for the paper (Max, 2026-12-23)
#' @param note      figures and maps: the note below them, plain text (a table
#'                  has its note in its file)
#' @return tibble, one row
exhibit_row <- function(part, id, type, caption, placement, note = "") {
  if (!(part %in% names(PAPER_PARTS)) || !(type %in% names(EXHIBIT_FOLDERS)) ||
      !(placement %in% PLACEMENTS)) {
    stop("exhibit_row(): unknown part, type or placement for ", id)
  }
  tibble(part = part, id = id, type = type, file = exhibit_path(id, type),
         caption = caption, placement = placement, note = note)
}

#' The state of the code that runs: its commit, and whether the files of R_paper/
#' and renv.lock are as committed, with the files git does not track, as setup.R
#' sources every file in functions/ (r-reviewer, agreed by Max, 2026-12-04: a
#' record of the state of the code per result). system(intern = TRUE): runs a
#' command and returns what it prints; where the command fails, as outside a git
#' repository, its result carries the attribute "status", and git_clean stays NA
#' rather than reading as clean.
#'
#' @return list: recorded (the time), git_commit (NA if unknown), git_clean
#'         (TRUE, FALSE, or NA if git could not be asked), git_changed_files
record_code_state <- function() {
  git_commit <- suppressWarnings(tryCatch(
    system("git rev-parse --short HEAD", intern = TRUE, ignore.stderr = TRUE),
    error = function(e) NULL
  ))
  git_status <- suppressWarnings(tryCatch(
    system("git status --porcelain -- R_paper renv.lock", intern = TRUE,
           ignore.stderr = TRUE),
    error = function(e) NULL
  ))
  git_clean <- NA
  if (!is.null(git_status) && is.null(attr(git_status, "status"))) {
    git_clean <- length(git_status) == 0
  }
  list(
    recorded = Sys.time(),
    git_commit = if (length(git_commit) == 1) git_commit else NA_character_,
    git_clean = git_clean,
    git_changed_files = if (isFALSE(git_clean)) git_status else character(0)
  )
}

#' Puts the exhibits of one script into EXHIBITS_DIR/exhibits.csv: the rows that
#' the script wrote before are replaced, and their files that it did not write
#' again are deleted, so that no old file sits among the current ones. Each row
#' records when it was written and the state of the code (record_code_state()),
#' as the deck may show exhibits of different runs. Stops if a file is missing,
#' an id appears twice, or another script writes the same id.
#'
#' @param exhibits    the exhibit_row()s of the script, in the order of the paper
#' @param script_name the script's file name, e.g. "03_describe_sample.R"
#' @return the whole list, invisibly
register_exhibits <- function(exhibits, script_name) {
  registry_file <- file.path(EXHIBITS_DIR, "exhibits.csv")
  # The words of check_results.txt: "as committed", "changed", or "unknown"
  # where git could not be asked
  code_state <- record_code_state()
  code <- "unknown"
  if (isTRUE(code_state$git_clean)) {
    code <- "as committed"
  } else if (isFALSE(code_state$git_clean)) {
    code <- "changed"
  }
  exhibits <- exhibits %>%
    mutate(script = script_name,
           order = row_number(),
           written = format(code_state$recorded, "%Y-%m-%d %H:%M"),
           commit = code_state$git_commit,
           code = code)
  is_missing <- !file.exists(file.path(EXHIBITS_DIR, exhibits$file))
  if (any(is_missing)) {
    stop(script_name, " registers exhibits whose files do not exist: ",
         paste(exhibits$file[is_missing], collapse = ", "))
  }
  if (anyDuplicated(exhibits$id) > 0) {
    stop(script_name, " registers an id twice: ",
         paste(exhibits$id[duplicated(exhibits$id)], collapse = ", "))
  }

  # Everything as text, so that an empty column stays a column of text
  registry <- exhibits[0, ]
  if (file.exists(registry_file)) {
    registry <- read_csv(registry_file, show_col_types = FALSE,
                         col_types = cols(.default = col_character())) %>%
      mutate(note = coalesce(note, ""),
             order = as.integer(order))
  }
  # The script's own rows go; the files of those it did not write again too.
  # unlink(): deletes files, silently if one is gone already.
  is_own <- registry$script == script_name
  stale_files <- setdiff(registry$file[is_own], exhibits$file)
  unlink(file.path(EXHIBITS_DIR, stale_files))
  others <- registry[!is_own, ]
  clashes <- intersect(others$id, exhibits$id)
  if (length(clashes) > 0) {
    stop("Exhibits that another script writes too: ", paste(clashes, collapse = ", "))
  }
  # The order of the paper: the main text part by part, then the appendix, then
  # what is not for the paper; within a part the scripts in their order, each in
  # the order of its rows. match(): the position in the vector, so that
  # arrange() follows it.
  registry <- bind_rows(others, exhibits) %>%
    mutate(placement_order = match(placement, PLACEMENTS),
           part_order = match(part, names(PAPER_PARTS))) %>%
    arrange(placement_order, part_order, script, order) %>%
    select(-placement_order, -part_order)
  write_csv(registry, registry_file, na = "")
  message(script_name, ": ", nrow(exhibits), " exhibits in ", registry_file)
  invisible(registry)
}

#' Puts the numbers of one script into EXHIBITS_DIR/numbers.tex, as LaTeX
#' macros, so that no number in the text is typed by hand: the macros that the
#' script wrote before are replaced. numbers.csv beside it keeps which script
#' wrote which macro.
#'
#' @param values      named character vector, formatted, e.g.
#'                    c(nExperts = fmt_int(2489)); a name has letters only, as
#'                    LaTeX requires of a macro
#' @param script_name the script's file name, e.g. "03_describe_sample.R"
register_numbers <- function(values, script_name) {
  numbers_file <- file.path(EXHIBITS_DIR, "numbers.csv")
  if (!all(grepl("^[A-Za-z]+$", names(values))) || anyDuplicated(names(values)) > 0) {
    stop(script_name, ": the name of every number must be letters only, and once")
  }
  new_numbers <- tibble(name = names(values), value = unname(values),
                        script = script_name)
  numbers <- new_numbers[0, ]
  if (file.exists(numbers_file)) {
    numbers <- read_csv(numbers_file, show_col_types = FALSE,
                        col_types = cols(.default = col_character()))
  }
  numbers <- numbers[numbers$script != script_name, ]
  clashes <- intersect(numbers$name, new_numbers$name)
  if (length(clashes) > 0) {
    stop("Numbers that another script writes too: ", paste(clashes, collapse = ", "))
  }
  numbers <- bind_rows(numbers, new_numbers) %>%
    arrange(script, name)
  write_csv(numbers, numbers_file, na = "")
  # setNames(): the values, with these names
  write_macros(setNames(numbers$value, numbers$name),
               file.path(EXHIBITS_DIR, "numbers.tex"))
}

#' The first sentence of the note of every exhibit that describes the sample of
#' the paper (project profile: the notes start with the sample of the run)
#'
#' @param sample one row per expert of the sample (sample.rds)
#' @return plain text
paper_sample_note <- function(sample) {
  n_fw <- sum(sample$arm == "fw")
  n_nofw <- sum(sample$arm == "nofw")
  paste0("Sample: the ", fmt_int(nrow(sample)), " experts of the paper, who ",
         "completed the questionnaire and have a profession, a district, a group ",
         "and at least one answered vignette; ",
         fmt_int(n_fw), " of them in the ", ARM_TEXT[["fw"]], ", ",
         fmt_int(n_nofw), " in the ", ARM_TEXT[["nofw"]], ".")
}

#' The opening of a note (Max, 2026-12-09, ToDos/exhibits_plan_261209.md, Q3
#' (a): at most NOTE_MAX_WORDS words a note): the models, if any, and the
#' experts in numbers. Who the experts of the sample are, what the models hold,
#' how they were estimated and how the intervals are made is said once: on the
#' deck's title page (paper_sample_note()) and its reading slides
#' (docs/exhibit_guide.csv), and in the report.
#'
#' @param sample one row per expert of the sample (sample.rds)
#' @param models the models of the exhibit, e.g. "Model 1" or "Models 1 and 2";
#'               "" for an exhibit without a model
#' @param arm    "fw" or "nofw" for an exhibit of one arm; "" for both arms
#' @return plain text, e.g. "Model 1; 878 experts, 652 in the DH-available
#'   group." (until 2026-12-20 "652 with the district-heating option")
note_start <- function(sample, models = "", arm = "") {
  experts <- paste0(fmt_int(nrow(sample)), " experts, ",
                    fmt_int(sum(sample$arm == "fw")), " in the ", ARM_TEXT[["fw"]])
  if (arm != "") {
    experts <- paste(fmt_int(sum(sample$arm == arm)), "experts in the",
                     ARM_TEXT[[arm]])
  }
  if (models == "") {
    return(paste0(experts, "."))
  }
  paste0(models, "; ", experts, ".")
}
# The most words a note may hold (Max, 2026-12-09, Q3 (a)), about three lines of
# the paper; tests/test_note_length.R reads every note of a run against it
NOTE_MAX_WORDS <- 60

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

#' The scripts skip what the data do not have: whether all of these columns are
#' in the data
has_columns <- function(data, columns) {
  all(columns %in% names(data))
}

# 3. Summary tables ------------------------------------------------------------

#' Summary table of one sample, or of several groups side by side: N, mean, SD and
#' quartiles of numeric variables, N and the share of each answer of categorical
#' ones. A wrapper around table_summary() (tables.R). No minimum cell (Max,
#' 2026-11-24): a row shows "--" in every column only where nobody answered, and
#' "--" as its SD where one person did.
#'
#' @param data  one row per expert or vignette
#' @param rows  one row per line of the table:
#'   panel     panel of the table (rows of a panel adjacent)
#'   variable  the column of `data`
#'   kind      "num": a number; "year": a number without a thousands separator;
#'             "level": the share of answers equal to `level`; "dummy": a 0/1
#'             column, shown as the share of ones
#'   level     for "level": the answer, exactly as in the data; else NA
#'   label     the row label, plain text with units
#'   digits    decimals
#' @param file  path of the .tex file
#' @param notes table notes, plain text (latex_text() is applied)
#' @param by    optional grouping column: one block of columns per value. Rows with
#'              NA in it are left out
#' @param stats statistics to report, as in table_summary(); N first
#' @return TRUE if the table was written; FALSE if none of its variables is in
#'   the data, or no row has a value of `by`
summary_table <- function(data, rows, file, notes, by = NULL,
                          stats = c("n", "mean", "sd", "p25", "p50", "p75")) {
  rows <- rows %>%
    filter(variable %in% names(data))
  if (nrow(rows) == 0) {
    return(FALSE)
  }
  if (!is.null(by)) {
    data <- data[!is.na(data[[by]]), ]
    if (nrow(data) == 0) {
      return(FALSE)
    }
    # levels in their order: split() in table_summary() sorts a factor by them
    data[[by]] <- droplevels(as.factor(data[[by]]))
  }

  # One numeric column per row of the table
  table_data <- tibble(.rows = nrow(data))
  if (!is.null(by)) {
    table_data[[by]] <- data[[by]]
  }
  row_names <- paste0("row_", seq_len(nrow(rows)))
  for (k in seq_len(nrow(rows))) {
    values <- data[[rows$variable[k]]]
    if (rows$kind[k] == "level") {
      # NA stays NA: the share is among those who answered
      values <- as.numeric(as.character(values) == rows$level[k])
    } else {
      values <- as.numeric(values)
    }
    table_data[[row_names[k]]] <- values
  }

  vars <- tibble(
    var = row_names,
    label = latex_text(rows$label),
    digits = rows$digits,
    kind = if_else(rows$kind %in% c("num", "year"), "num", "pct")
  )
  if ("panel" %in% names(rows)) {
    vars$panel <- latex_text(rows$panel)
  }
  table_summary(table_data, vars, file, notes = latex_text(notes), by = by,
                stats = stats)

  # table_summary() writes a year like any number, 1,995: the statistics of these
  # rows lose the separator. The first cell of a row is its label, and every N keeps
  # the separator.
  year_labels <- vars$label[rows$kind == "year"]
  if (length(year_labels) > 0) {
    # readLines(), writeLines(): a text file as a vector of lines, and back
    lines <- readLines(file, encoding = "UTF-8")
    for (year_label in year_labels) {
      # grepl(fixed = TRUE): does the line contain this text?
      for (k in which(grepl(paste0(year_label, " &"), lines, fixed = TRUE))) {
        # strsplit(): the cells of the line; [[1]]: of this one line
        cells <- strsplit(lines[k], " & ", fixed = TRUE)[[1]]
        is_statistic <- seq_along(cells) > 1 &
          (seq_along(cells) - 2) %% length(stats) != 0
        cells[is_statistic] <- gsub(",", "", cells[is_statistic], fixed = TRUE)
        lines[k] <- paste(cells, collapse = " & ")
      }
    }
    writeLines(lines, file)
  }
  TRUE
}

#' The standard end of a table's notes. Until 2026-11-23 "--" also stood for a
#' cell of fewer than MIN_N answers.
cell_note <- function() {
  "-- means no answers; an SD needs two."
}

# The note of the versions by group of the exhibits on who stopped
GROUP_KNOWN_NOTE <- paste0(
  "The group comes from Q2: persons who left before it have no group, and within ",
  "a group nobody can stop before it."
)

# 4. Maps ----------------------------------------------------------------------

# The labels of the small states would cover their neighbours' labels: they move
# outside the map by these kilometres, with a line to the state. Brandenburg's
# label would cover Berlin: it moves within Brandenburg, without a line.
MAP_LABEL_NUDGES <- tribble(
  ~state,        ~dx_km, ~dy_km, ~with_line,
  "Berlin",      110,    70,     TRUE,
  "Hamburg",     -140,   60,     TRUE,
  "Bremen",      -150,   0,      TRUE,
  "Saarland",    -75,    -40,    TRUE,
  "Brandenburg", 80,     -60,    FALSE
)

#' Map of the federal states with one number per state, coloured and written on
#' the map. A state without a value (no expert there) is left grey with "–".
#'
#' @param state_values tibble: state (as in bundesland), value (numeric), label
#'                     (the text on the map, e.g. "12.3%")
#' @param legend_title title of the colour legend, plain text
#' @param low,high     ends of the colour ramp
#' @param legend_labels how the legend shows the values, e.g. label_percent()
#' @param limits       NULL, or the two ends of the colour scale, so that several
#'                     maps share one scale (Max, 2026-12-14)
#' @return ggplot; save it with save_figure(plot, file, size = "map")
plot_state_map <- function(state_values, legend_title, low = MAP_LOW, high = MAP_HIGH,
                           legend_labels = label_comma(), limits = NULL) {
  # GF 9: the land area of the states, one polygon each
  map_states <- st_read(BUNDESLAND_SHP, quiet = TRUE) %>%
    filter(GF == 9)
  unknown_states <- setdiff(state_values$state, map_states$GEN)
  if (length(unknown_states) > 0) {
    stop("States that are no polygon of the map: ",
         paste(unknown_states, collapse = ", "))
  }
  map_data <- map_states %>%
    left_join(state_values, by = c("GEN" = "state")) %>%
    mutate(label = if_else(is.na(value), "–", label))

  # Where the labels go: a point inside each state, in metres of the map's
  # projection (st_point_on_surface(), st_coordinates()), moved by MAP_LABEL_NUDGES
  state_points <- st_coordinates(st_point_on_surface(st_geometry(map_data)))
  map_labels <- tibble(state = map_data$GEN, label = map_data$label,
                       x = state_points[, "X"], y = state_points[, "Y"]) %>%
    left_join(MAP_LABEL_NUDGES, by = "state", relationship = "one-to-one") %>%
    mutate(is_nudged = !is.na(dx_km),
           label_x = if_else(is_nudged, x + 1000 * dx_km, x),
           label_y = if_else(is_nudged, y + 1000 * dy_km, y),
           # the line stops short of the label
           line_x = x + 0.75 * (label_x - x),
           line_y = y + 0.75 * (label_y - y))
  map_box <- st_bbox(map_data)
  map_xlim <- range(c(map_box[["xmin"]], map_box[["xmax"]], map_labels$label_x)) +
    c(-50000, 50000)
  map_ylim <- range(c(map_box[["ymin"]], map_box[["ymax"]], map_labels$label_y)) +
    c(-20000, 20000)

  ggplot() +
    geom_sf(data = map_data, aes(fill = value), colour = "white", linewidth = 0.3) +
    geom_segment(data = map_labels %>% filter(is_nudged, with_line),
                 aes(x = x, y = y, xend = line_x, yend = line_y),
                 colour = COLOUR_INK, linewidth = 0.25) +
    geom_label(data = map_labels, aes(x = label_x, y = label_y, label = label),
               size = (figure_font_size - 2) / .pt, colour = COLOUR_INK,
               fill = "white", alpha = 0.85, linewidth = 0,
               label.padding = unit(0.1, "lines")) +
    scale_fill_gradient(low = low, high = high, labels = legend_labels,
                        limits = limits, na.value = COLOUR_NOT_SHOWN,
                        name = legend_title) +
    # datum = NA: no graticule. The x and y of the labels and the limits are in the
    # map's projection, as coord_sf() expects of layers that are not sf.
    coord_sf(xlim = map_xlim, ylim = map_ylim, expand = FALSE, datum = NA) +
    labs(x = NULL, y = NULL) +
    theme(legend.position = "right",
          legend.title = element_text(size = figure_font_size - 1),
          panel.grid = element_blank(),
          axis.line = element_blank(),
          axis.ticks = element_blank(),
          axis.text = element_blank())
}

#' A number per federal state from the answers of the experts, ready for
#' plot_state_map(). Every state with an answer has a value, however few answered
#' (Max, 2026-11-24).
#'
#' @param data    one row per expert, with bundesland
#' @param values  numeric vector, one per row of data; the mean per state is taken
#' @param digits  decimals of the label
#' @param percent TRUE: the values are shares, shown as percent
#' @param weights NULL, or one weight per row of data: the weighted mean, sum of
#'                weight x value over sum of weight, over the rows with both a
#'                value and a weight above 0 (Max, 2026-12-14)
#' @return tibble: state, n, value, label
state_means <- function(data, values, digits = 1, percent = FALSE, weights = NULL) {
  if (is.null(weights)) {
    weights <- rep(1, nrow(data))
  }
  by_state <- tibble(state = as.character(data$bundesland), value = values,
                     weight = weights) %>%
    filter(!is.na(state), !is.na(value), !is.na(weight), weight > 0) %>%
    group_by(state) %>%
    summarise(n = n(), value = sum(weight * value) / sum(weight)) %>%
    ungroup()
  if (percent) {
    by_state$label <- paste0(formatC(100 * by_state$value, format = "f", digits = digits), "%")
  } else {
    by_state$label <- formatC(by_state$value, format = "f", digits = digits, big.mark = ",")
  }
  by_state
}

# 5. What the sections of the questions share ----------------------------------

#' The number of answers of each row of a table in this sample; 0 if its column
#' is not in the sample
#'
#' @param rows rows of a table, as in summary_table()
#' @param data one row per expert
#' @return integer vector, one number per row
answers_per_row <- function(rows, data) {
  n_answers <- integer(nrow(rows))
  for (k in seq_len(nrow(rows))) {
    if (rows$variable[k] %in% names(data)) {
      n_answers[k] <- sum(!is.na(data[[rows$variable[k]]]))
    }
  }
  n_answers
}

#' Stops if a table does not fit the answers: an answer of a question it shows
#' with several answers is not listed, so that the shares would not sum to 100;
#' or a listed answer is not an answer of the question (a factor knows its
#' answers), so that the share would be 0
#'
#' @param rows rows of a table, as in summary_table()
#' @param data one row per expert
check_listed_answers <- function(rows, data) {
  level_rows <- rows %>%
    filter(kind == "level", variable %in% names(data))
  for (variable_name in unique(level_rows$variable)) {
    values <- data[[variable_name]]
    answers <- unique(as.character(values[!is.na(values)]))
    listed <- level_rows$level[level_rows$variable == variable_name]
    # setdiff(): what is in the first vector and not in the second
    not_listed <- setdiff(answers, listed)
    if (length(listed) > 1 && length(not_listed) > 0) {
      stop(variable_name, " has answers that the table does not list: ",
           paste(not_listed, collapse = ", "))
    }
    if (is.factor(values) && !all(listed %in% levels(values))) {
      stop("The table lists answers that ", variable_name, " does not have: ",
           paste(setdiff(listed, levels(values)), collapse = ", "))
    }
  }
}

#' A p-value as the text of a table cell, in LaTeX: "<0.001" below 0.001, "--"
#' if there is none
#'
#' @param p_value numeric vector
p_text <- function(p_value) {
  text <- fmt_num(p_value, 3)
  text[!is.na(p_value) & p_value < 0.001] <- "$<$0.001"
  text
}

#' Text as the header of a table column over several lines: LaTeX, in \makecell
#'
#' @param text  plain text
#' @param width characters per line
multiline_header <- function(text, width = 12) {
  # str_wrap(): line breaks after at most `width` characters; each one becomes
  # the line break of a cell
  wrapped <- str_wrap(latex_text(text), width)
  paste0("\\makecell{", gsub("\n", "\\\\", wrapped, fixed = TRUE), "}")
}

#' The shares of the segments of stacked bars, from one row per answer. Every bar
#' is kept, however few experts are behind it (Max, 2026-11-24); n_experts counts
#' them, as six vignettes can come from one expert.
#'
#' @param answers tibble, one row per answer, no NA: resp_uid, panel (the panel of
#'                the figure, "" for one), bar, segment (factors in their order)
#' @return tibble: panel, bar, segment, n_bar, n_experts, n, share; no rows if
#'   there are no answers
stack_answers <- function(answers) {
  answers %>%
    group_by(panel, bar) %>%
    mutate(n_bar = n(),
           n_experts = n_distinct(resp_uid)) %>%
    group_by(panel, bar, segment, n_bar, n_experts) %>%
    summarise(n = n()) %>%
    ungroup() %>%
    mutate(share = n / n_bar)
}

# The titles of the panels of a figure one and a half points smaller than its
# text, so that the long names of the arms fit their panels, as in
# plot_stacked_shares(); added to a figure with +
SMALL_PANEL_TITLES <- theme(strip.text = element_text(size = figure_font_size - 1.5))

#' Stacked bars of shares, one bar per row of the figure: the first level of bar
#' at the top, the first level of segment at the left. The number of answers
#' stands to the right of each bar.
#'
#' @param bars        tibble: panel, bar, segment, share, n_bar (stack_answers())
#' @param colours     colours named by the levels of segment
#' @param x_title     title of the horizontal axis
#' @param legend_rows rows of the legend
#' @param panel_rows  rows of panels: 2 gives four panels room for their labels
#'                    (the households of the output script of the models)
#' @return ggplot
plot_stacked_shares <- function(bars, colours, x_title, legend_rows = 1,
                                panel_rows = 1) {
  n_panels <- n_distinct(bars$panel)
  # .pt: points per mm, as text in a plot has its size in mm
  label_size <- (figure_font_size - 2) / .pt
  # A percentage in a segment only where it fits
  smallest_labelled <- if (n_panels > 1) 0.13 else 0.06
  percent_text <- label_percent(accuracy = 1)
  comma_text <- label_comma()
  # White text on the dark segments. col2rgb(): the red, green and blue of a
  # colour, one column per colour
  channels <- col2rgb(colours[as.character(bars$segment)])
  brightness <- 0.299 * channels["red", ] + 0.587 * channels["green", ] +
    0.114 * channels["blue", ]
  # droplevels(): the legend shows only the segments of these bars
  bars <- bars %>%
    mutate(segment = droplevels(segment),
           segment_label = if_else(share >= smallest_labelled,
                                   percent_text(share), ""),
           label_colour = if_else(brightness < 150, "white", COLOUR_INK))
  totals <- bars %>%
    group_by(panel, bar) %>%
    summarise(total = sum(share),
              n_bar = first(n_bar)) %>%
    ungroup() %>%
    mutate(n_label = paste0("n = ", comma_text(n_bar)))

  # position_stack(reverse = TRUE): the first level at the left
  plot <- ggplot(bars, aes(x = share, y = bar)) +
    geom_col(aes(fill = segment), width = 0.7, colour = "white", linewidth = 0.2,
             position = position_stack(reverse = TRUE)) +
    geom_text(aes(label = segment_label, colour = label_colour, group = segment),
              size = label_size,
              position = position_stack(vjust = 0.5, reverse = TRUE)) +
    geom_text(data = totals, aes(x = total + 0.015, label = n_label), hjust = 0,
              size = label_size, colour = COLOUR_INK) +
    scale_fill_manual(values = colours, breaks = levels(bars$segment)) +
    # scale_colour_identity(): the colours in label_colour as they are
    scale_colour_identity() +
    # limits = rev: the first level of bar at the top
    scale_y_discrete(limits = rev) +
    scale_x_continuous(
      labels = percent_text,
      breaks = if (n_panels > 1) c(0, 0.5, 1) else seq(0, 1, 0.25),
      expand = expansion(mult = c(0, if (n_panels > 1) 0.34 else 0.15))
    ) +
    guides(fill = guide_legend(nrow = legend_rows, byrow = TRUE)) +
    labs(x = x_title, y = NULL) +
    # Seven technologies have to fit one row of the width of the figure, and the
    # long names of the arms a narrow panel. legend.location = "plot": the legend
    # is centered under the figure, not under the panels, which long labels push
    # to the right.
    theme(panel.grid.major.y = element_blank(),
          panel.spacing.x = unit(8, "pt"),
          strip.text = element_text(size = figure_font_size - 1.5, hjust = 0),
          strip.clip = "off",
          legend.location = "plot",
          legend.text = element_text(size = figure_font_size - 2,
                                     margin = margin(l = 2)),
          legend.key.size = unit(7, "pt"),
          legend.key.spacing.x = unit(3, "pt"))
  if (n_panels > 1) {
    plot <- plot + facet_wrap(~panel, nrow = panel_rows)
  }
  plot
}

#' Horizontal bars of shares with the percentage at their end: a bar per item, or
#' several per item side by side (series)
#'
#' @param bars        tibble: item (factor; its first level at the top), series
#'                    (factor, the colour of the bar), share (0 to 1; NA draws no
#'                    bar and keeps its place)
#' @param colours     colours named by the levels of series
#' @param x_title     title of the horizontal axis
#' @param show_legend whether to show the legend of the series
#' @return ggplot
plot_share_bars <- function(bars, colours, x_title, show_legend = FALSE) {
  percent_text <- label_percent(accuracy = 1)
  # orientation = "y": side by side along the vertical axis; reverse = TRUE: the
  # first series at the top
  beside <- position_dodge(width = 0.8, orientation = "y", reverse = TRUE)
  bars <- bars %>%
    mutate(share_label = percent_text(share))
  ggplot(bars, aes(x = share, y = item, fill = series)) +
    geom_col(width = 0.7, position = beside, na.rm = TRUE) +
    geom_text(aes(label = share_label, group = series), position = beside,
              hjust = -0.15, size = (figure_font_size - 2) / .pt,
              colour = COLOUR_INK, na.rm = TRUE) +
    scale_fill_manual(values = colours,
                      guide = if (show_legend) "legend" else "none") +
    scale_y_discrete(limits = rev) +
    scale_x_continuous(labels = percent_text, limits = c(0, NA),
                       expand = expansion(mult = c(0, 0.1))) +
    labs(x = x_title, y = NULL) +
    theme(panel.grid.major.y = element_blank(),
          legend.location = "plot",
          legend.key.size = unit(8, "pt"))
}

#' Histograms in panels, with the mean and the median of all answers of a panel.
#' Every bin is drawn, the tails too, however few answers are in it (Max,
#' 2026-11-24; until then a bin of fewer than MIN_N answers was left out).
#'
#' @param values    tibble: panel (factor), value (numeric, no NA)
#' @param binwidth  width of the bins, which start at 0
#' @param x_title   title of the horizontal axis
#' @param n_columns columns of panels
#' @return ggplot; NULL if there are no values
plot_binned_histogram <- function(values, binwidth, x_title, n_columns) {
  bins <- values %>%
    # floor(): the bin of a value, counted from 0
    mutate(bin_middle = (floor(value / binwidth) + 0.5) * binwidth) %>%
    count(panel, bin_middle)
  if (nrow(bins) == 0) {
    return(NULL)
  }
  comma_text <- label_comma()
  panel_stats <- values %>%
    filter(panel %in% bins$panel) %>%
    group_by(panel) %>%
    summarise(n_panel = n(),
              Mean = mean(value),
              Median = median(value)) %>%
    ungroup() %>%
    mutate(n_label = paste0("n = ", comma_text(n_panel)))
  lines <- panel_stats %>%
    select(panel, Mean, Median) %>%
    pivot_longer(c(Mean, Median), names_to = "statistic",
                 values_to = "line_at")

  # x = Inf, y = Inf: the top right corner of each panel
  ggplot() +
    geom_col(data = bins, aes(x = bin_middle, y = n), width = binwidth,
             fill = COLOUR_BAR, colour = "white", linewidth = 0.1) +
    geom_vline(data = lines, aes(xintercept = line_at, linetype = statistic),
               colour = COLOUR_INK, linewidth = 0.4) +
    geom_text(data = panel_stats, aes(x = Inf, y = Inf, label = n_label),
              hjust = 1.1, vjust = 1.4, size = (figure_font_size - 2) / .pt,
              colour = COLOUR_INK) +
    facet_wrap(~panel, ncol = n_columns) +
    scale_linetype_manual(values = c(Mean = "solid", Median = "22")) +
    scale_y_continuous(expand = expansion(mult = c(0, 0.2))) +
    labs(x = x_title, y = "Answers") +
    theme(legend.key.width = unit(18, "pt"))
}
