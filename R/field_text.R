# What the text of a field may be.  A person's spec holds, field by field,
# one of: a name (of a column, a data set, an analysis set), a function's
# name, a word of a closed set, free text (quoted wherever the program has
# it), or R (the `!r` of a report file; a cell that is R by its column).  A
# function a field names is LOOKED UP by its name, never evaluated, and a
# name goes into a program only as a name: text that is none of these is a
# stop with the file's place and what may stand there.

.fld_rx_name <- "^[A-Za-z.][A-Za-z0-9._]*$"
.fld_rx_fn <- "^(([A-Za-z][A-Za-z0-9.]*):::?)?[A-Za-z.][A-Za-z0-9._]*$"

# Is `x` the name of a function: `name` or `pkg::name` (one pattern, one place)
.fn_ref_ok <- function(x) {
  is.character(x) && length(x) == 1L && !is.na(x) && grepl(.fld_rx_fn, x)
}

# The function a name stands for, or NULL: looked up (`pkg::name` in the
# package's namespace, a bare name in base, stats or utils), never
# evaluated, and never found in the global environment
.fn_lookup <- function(x) {
  if (!.fn_ref_ok(x)) return(NULL)
  hit <- regmatches(x, regexec("^(.*?):::?(.*)$", x, perl = TRUE))[[1L]]
  got <- tryCatch({
    if (length(hit)) {
      if (!requireNamespace(hit[2L], quietly = TRUE)) return(NULL)
      get0(hit[3L], envir = asNamespace(hit[2L]), mode = "function", inherits = FALSE)
    } else {
      # (as the text evaluated would have found it: from tflspec's namespace
      # out through its imports, base and the search path, where a study's or a
      # company's functions are once loaded; then the study helpers.  Looked
      # up by the name, never evaluated)
      f <- get0(x, envir = asNamespace("tflspec"), mode = "function", inherits = TRUE)
      if (!is.function(f)) f <- .study_helper(x)
      f
    }
  }, error = function(e) NULL)
  if (is.function(got)) got else NULL
}

# The kind of each column of each sheet of an ARD definition
# (tfl_ard_spec_template()):
#   id      the name of a report, an analysis, a data row ...: letters, digits, . _ -
#   name    a column, a data set, an analysis set or an object: R's plain name
#   names   `name | name`
#   fn      a keyword of tfl_ard_methods(), `name` or `pkg::name`
#   r       R (a condition, a derived value, a call's arguments ...): what
#           a person writes as R; run only when the program runs
#   text    free text, put in a program only quoted or as a comment
#   words   words of the column's own set, read by the reader of the column
.ard_field_kinds <- list(
  study = c(key = "words", value = "text"),
  datasets = c(dataset = "name", level = "words", path = "text", derive = "r"),
  populations = c(population_id = "name", dataset = "name", where = "r", derive = "r", label = "text"),
  records = c(record_id = "id", dataset = "name", where = "r", label = "text", any_label = "text"),
  objects = c(output_id = "id", object_id = "name", code = "r", label = "text"),
  groups = c(group_id = "id", label = "text", level = "words", where = "r"),
  analysis_data = c(output_id = "id", data_id = "name", from = "name", population_id = "name",
                    subjects_in = "words", where = "r", add = "r", derive = "r", arrange = "r",
                    keep = "names", distinct = "names", code = "r", then = "r",
                    subjects_by = "names", join = "words", levels = "r", new_id = "id"),
  analyses = c(output_id = "id", analysis_id = "id", parent = "id", label = "text", method = "fn",
               data = "name", dataset = "name", records = "name", population_id = "name",
               where = "r", by = "names", overall = "words", strata = "names", groups = "names",
               variables = "names", optional = "words", statistics = "words", denominator = "words",
               formats = "words", args = "r", post = "r", code = "r", purpose = "text",
               reason = "text", type = "words", params = "r", derive = "r", levels = "r",
               missing_row = "words", missing_label = "text", analysis_per = "words",
               name = "id", from = "name", missing_under = "words"),
  conditions = c(output_id = "id", analysis_id = "id", row = "words"),
  ards = c(output_id = "id", analysis_id = "id", row = "words", by = "names"))

# The kinds of a sheet's columns.  A row of an open sheet (`ards`, `conditions`:
# .ard_open_sheets) takes any field of its analysis: the analysis's kinds, but
# for its own columns
.ard_row_kinds <- function(sheet) {
  own <- .ard_field_kinds[[sheet]]
  if (!sheet %in% .ard_open_sheets) return(own)
  c(own, .ard_field_kinds$analyses[setdiff(names(.ard_field_kinds$analyses), names(own))])
}
