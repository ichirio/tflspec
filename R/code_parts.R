# ============================================================================
#  The code templates and the setup code as part SPEC files
#  (tflspec#1051 T1 step 2b)
# ----------------------------------------------------------------------------
#  The code templates and the setup code are part SPECs that hold R code as
#  it is (canon 12-05): `code_templates.yml` and `setup_code.yml` (the
#  core series' are inst/series/tflspec_v1/'s, canon 12-12), their rows as
#  records, read, written and checked by R/part_files.R.  They are given as
#  `standards$code_templates` / `standards$setup_code`, a path or the data
#  frame (.spec_part_file()).  A file is the whole part: a template it does not
#  give is none, as for the data frame (.rp_template()).  The code is
#  parsed, never run.
# ============================================================================

#' Read and write the code templates and the setup code part files
#'
#' The code templates and the setup code of a company's standard
#' ([tfl_builtin_standards()]'s `code_templates` and `setup_code`) are part
#' SPECs: one YAML file each, `code_templates.yml` and `setup_code.yml`,
#' with the SPEC's `spec_version` and the rows as records, a row's keys the
#' columns of the data frame.  The code is written as a literal block, its
#' lines and indentation as they are:
#'
#' ```yaml
#' spec_version: 3
#' code_templates:
#'   - name: table_process
#'     code: |-
#'       data <- normalize_ard(ard)
#'     note: a table's normalization when it has none
#' ```
#'
#' `setup_code.yml` holds one row a line of R (`setup_code:`, each row its
#' `code` and `note`); a blank line of the program is a row `code: ""`.
#'
#' The reader gives the data frame [tfl_builtin_standards()] has, and
#' checks the file: its `spec_version`, the keys a row takes (a closed
#' list), a template's `name` (given, once, one of `table_data`,
#' `table_process`, `figure_plot`), every row's `code` in
#' `setup_code.yml`, and the code itself, read and never run: no curly
#' quotes (R needs straight ones), and R that parses -- a template's code
#' with its tokens (`{OUTPUT_ID}`, `{ARD}`, `{ARD_PROGRAM}`, `{PROGRAM}`,
#' `{STUDY_ID}`) read as names, the setup code's lines together with
#' `{STUDY_ID}` read as a name.  The writer checks the same before it writes.
#'
#' A file is given where the program makers take the company's inputs,
#' `standards$code_templates` and `standards$setup_code` of
#' [tfl_report_program()] and [tfl_setup_program()], as its path in place of
#' the data frame.  The file is the whole part: a template it does not give
#' is none, as for a data frame without it.
#'
#' The core series `tflspec_v1` has both beside its `series.yml` (the
#' standards are the series', none is tflspec's):
#' `file.path(tfl_series_dir("tflspec_v1"), "code_templates.yml")`.
#'
#' @param file The part file (`code_templates.yml`, `setup_code.yml`).
#' @return `tfl_read_code_templates()`: a data frame, `name`, `code`, `note`;
#'   `tfl_read_setup_code()`: a data frame, `code` and `note`.  The writers:
#'   `file`, invisibly.
#' @seealso [tfl_read_ard_methods()], the ARD parts.
#' @examples
#' f <- tempfile(fileext = ".yml")
#' tfl_write_setup_code(data.frame(code = c("library(dplyr)", "", "options(warn = 1)"),
#'                                 note = c("the data steps", NA, NA)), f)
#' cat(readLines(f), sep = "\n")
#' tfl_read_setup_code(f)
#'
#' t <- tfl_read_code_templates(
#'   file.path(tfl_series_dir("tflspec_v1"), "code_templates.yml"))
#' t$name
#' @export
tfl_read_code_templates <- function(file) .spec_part_read(file, "code_templates")

#' @rdname tfl_read_code_templates
#' @param x The rows: a data frame of the part's columns (as
#'   [tfl_builtin_standards()] gives them).
#' @export
tfl_write_code_templates <- function(x, file) .spec_part_write(x, file, "code_templates")

#' @rdname tfl_read_code_templates
#' @export
tfl_read_setup_code <- function(file) .spec_part_read(file, "setup_code")

#' @rdname tfl_read_code_templates
#' @export
tfl_write_setup_code <- function(x, file) .spec_part_write(x, file, "setup_code")

# ---- check -------------------------------------------------------------------

# The tokens a template's code holds, filled for each report
# (.rp_fill_template()); read as names of the same letters when the code is
# parsed.  Any other {...} stays: it may be text in a string.
.template_tokens <- c("{OUTPUT_ID}", "{ARD}", "{ARD_PROGRAM}", "{PROGRAM}", "{STUDY_ID}")

# the code with its tokens as names
.template_tokens_as_names <- function(code, tokens = .template_tokens) {
  for (k in tokens) code <- gsub(k, gsub("[{}]", "", k), code, fixed = TRUE)
  code
}

# The rows (their numbers) whose code has curly quotes, which R does not read
.code_curly_rows <- function(code) {
  which(!is.na(code) & grepl("[\u201c\u201d\u2018\u2019]", code))
}

.code_curly_stop <- function(where, what) {
  .ard_stop(sprintf(paste0("%s: %s: `code` has curly quotes (\u201c \u201d \u2018 \u2019): ",
                           "R needs straight quotes (\" '). Retype them, or turn off ",
                           "Excel's AutoCorrect \"smart quotes\"."), where, what))
}

# the line of a parse error's message (`<text>:3:5: ...`), NA when none
.parse_error_line <- function(msg) {
  m <- regmatches(msg, regexpr("^<text>:[0-9]+", msg))
  if (length(m)) as.integer(sub("^<text>:", "", m)) else NA_integer_
}

# The code templates' names: those a report program writes (tfl_report_program())
.code_template_names <- c("table_data", "table_process", "figure_plot")

# a name a series' file may still hold and no program writes: read, never used
.code_template_unused <- "setup"

# code_templates: each name one tflspec's programs write, each code R
.code_templates_check <- function(d, where) {
  p <- .spec_part_files$code_templates
  known <- .code_template_names
  i <- which(!d$name %in% c(known, .code_template_unused))
  if (length(i)) {
    i <- i[1L]
    near <- .near_name(d$name[[i]], known)
    .ard_stop(sprintf("%s: row %d: `name` %s is not a code template%s: %s.", where, i, d$name[[i]],
                      if (is.na(near)) "" else sprintf(" (did you mean %s?)", near),
                      paste(known, collapse = ", ")))
  }
  bad <- .code_curly_rows(d$code)
  if (length(bad)) .code_curly_stop(where, .spec_part_row(p, d, bad[1L]))
  for (i in which(!is.na(d$code) & nzchar(trimws(d$code)))) {
    e <- tryCatch(parse(text = .template_tokens_as_names(d$code[[i]]), keep.source = FALSE),
                  error = function(e) e)
    if (inherits(e, "error")) {
      .ard_stop(sprintf("%s: %s: `code` does not read as R: %s", where, .spec_part_row(p, d, i),
                        sub("^<text>:", "line ", conditionMessage(e))))
    }
  }
  invisible(d)
}

# setup_code: the lines, read together ({STUDY_ID} a name), R
.setup_code_check <- function(d, where) {
  p <- .spec_part_files$setup_code
  code <- d$code
  code[is.na(code)] <- ""
  bad <- .code_curly_rows(code)
  if (length(bad)) .code_curly_stop(where, .spec_part_row(p, d, bad[1L]))
  txt <- .template_tokens_as_names(code, "{STUDY_ID}")
  e <- tryCatch(parse(text = txt, keep.source = FALSE), error = function(e) e)
  if (inherits(e, "error")) {
    msg <- conditionMessage(e)
    # (a row may hold more than one line: the error's line back to its row)
    line <- .parse_error_line(msg)
    ends <- cumsum(lengths(strsplit(paste0(txt, "\n"), "\n", fixed = TRUE)))
    row <- if (is.na(line)) NA_integer_ else which(ends >= line)[1L]
    .ard_stop(sprintf("%s: %s`code` does not read as R: %s", where,
                      if (is.na(row)) "" else sprintf("row %d: ", row),
                      sub("^<text>:[0-9]+:", "", sub("^<text>:[0-9]+:[0-9]+: ", "", msg))))
  }
  invisible(d)
}
