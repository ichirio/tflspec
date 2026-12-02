#' How the generated programs name folders and packages
#'
#' Three options make the code tflspec writes fit a study's setup file (such
#' as tflplanner's `programs/study_setup.R`), which defines the study's
#' folders as variables and attaches the packages every program uses.
#'
#' * `tflspec.paths`: a named character vector, a variable for a folder,
#'   relative to the study folder -- `c(path_adam = "data/adam", path_ard =
#'   "output/ard")`.  A file under one of them is written through the
#'   variable: `readRDS(file.path(path_adam, "adsl.rds"))` instead of
#'   `readRDS("data/adam/adsl.rds")`.  The folder that holds it most
#'   closely is the one used.
#' * `tflspec.attached`: the packages the setup attaches with `library()`
#'   -- `c("cards", "dplyr")`.  Their functions are called without `pkg::`
#'   in the program, the code of the spec it carries included (only the
#'   code: a string or a comment keeps what it says), and an ARD program
#'   does not write `library(cards)` itself.  A package not listed keeps
#'   its prefix (`cardx::`).
#' * `tflspec.study_setup`: `TRUE` when the study's setup file sets the
#'   study-wide options and reads the study's input data -- today the
#'   rounding, `rtfreporter.rounding` and `cards.round_type`, the study's
#'   code lists by name (`study$codelists`) and its ADaM metadata
#'   (`study$adam_meta`), and the data catalog's datasets read when
#'   first used, in two environments: `study$adam_org` (as the file has
#'   them, with the `derive`) and `study$adam` (blanks as `NA`, and the
#'   levels of the code lists adam_meta maps to their variables unless
#'   study.yml's `settings: adam_levels` is `none`), and one object per dataset (`adsl`) that is its
#'   `study$adam`'s: the programs always read `study$adam`,
#'   written by [tfl_study_setup_code()] in the common section of
#'   `study_setup.R` ([tfl_setup_program()]).  Its ARD section
#'   ([tfl_ard_code()]) and page section ([tfl_report_setup_code()]) then
#'   do not write the rounding again; their other options stay.  The
#'   ARD, listing and figure programs do not read the files: a dataset's
#'   line becomes its steps on the object (`adsl <- adsl |> order_levels(...)`),
#'   and none when it has no step.  A report's
#'   `plan_digits(rounding = )` that is the study's is left out of its
#'   program either way.  tflspec's own runs of a program ([tfl_build_ard()]
#'   and the like) do not use the option: they read the files themselves,
#'   with the blanks as `NA` (`blank_as_na()`) and the levels of the code
#'   lists the study's ADaM metadata maps (`set_levels(SEX =
#'   adam_codes("CL.SEX"))`, after the program's own `study$adam_meta`), as
#'   `study$adam` has them.
#'
#' Unset or `FALSE` (the default), the code is as it has always been:
#' literal paths, `pkg::` on every call, the rounding in each setup; a
#' program reads each dataset itself, with `blank_as_na()` after its
#' `derive` (a blank text value is `NA`, as in `study$adam`) and, for a YAML
#' study under `settings: adam_levels: define_xml` (or `define_spec`), the levels of the code
#' lists its ADaM metadata maps to the dataset's variables (the program
#' writes the rows it uses as `study$adam_meta` first).  The functions that write code read them:
#' [tfl_ard_code()], [tfl_build_ard()], [tfl_table_code()],
#' [tfl_report_code()], [tfl_report_setup_code()], [tfl_listing_code()],
#' [tfl_read_data_code()], [tfl_fig_design_code()] and
#' [tfl_fig_setup_code()].
#'
#' @examples
#' sp <- tfl_ard_spec(list(
#'   study = data.frame(key = "id", value = "USUBJID"),
#'   datasets = data.frame(dataset = "ADSL", path = "data/adam/adsl.rds"),
#'   populations = data.frame(population_id = "SAF", dataset = "ADSL",
#'                            where = "SAFFL == \"Y\""),
#'   analyses = data.frame(output_id = "T1", analysis_id = "AGE",
#'                         method = "continuous", population_id = "SAF",
#'                         by = "TRT01A", variables = "AGE")))
#' if (requireNamespace("cards", quietly = TRUE)) {
#'   old <- options(tflspec.paths = c(path_adam = "data/adam"),
#'                  tflspec.attached = "cards")
#'   cat(tfl_ard_code(sp, part = "body"), sep = "\n")
#'   options(old)
#' }
#' @name tflspec_code_options
NULL

# A report's program in the study's program folder (settings: program_dir),
# as .path_code() writes it: a backslash is a slash, so the document
# tfl_report() makes and the one its code makes print the same {PROGRAM}
.program_in_dir <- function(dir, p) {
  if (is.null(p) || is.na(dir)) return(p)
  paste(sub("/+$", "", gsub("\\\\", "/", dir)), gsub("\\\\", "/", p), sep = "/")
}

# A path as the program writes it: through the variable of the folder that
# holds it (option tflspec.paths), else as it is
.path_code <- function(path) {
  # (one rule for the run's path check and the code: a backslash is a slash,
  # a leading ./ goes)
  if (!is.na(path)) path <- sub("^(\\./+)+", "", gsub("\\\\", "/", path))
  q <- encodeString(path, quote = "\"")
  pv <- getOption("tflspec.paths")
  if (!length(pv) || is.null(names(pv)) || is.na(path)) return(q)
  dirs <- sub("/+$", "", as.character(pv))
  hit <- which(nzchar(dirs) & (startsWith(path, paste0(dirs, "/")) | path == dirs))
  if (!length(hit)) return(q)
  k <- hit[which.max(nchar(dirs[hit]))]
  rest <- substring(path, nchar(dirs[k]) + 2L)
  if (!nzchar(rest)) return(names(pv)[k])
  sprintf("file.path(%s, %s)", names(pv)[k], encodeString(rest, quote = "\""))
}

# the packages the study's setup attaches (option tflspec.attached)
.attached <- function() {
  a <- getOption("tflspec.attached")
  if (is.null(a)) character() else as.character(a)
}

# The code without `pkg::` for the packages attached: the `pkg::` of each
# call in the parsed code (a string or a comment keeps its text).  The
# lines keep their elements (an element may hold several lines); code that
# does not parse is left as it is.
.drop_attached_ns <- function(code) {
  pk <- .attached()
  if (!length(pk) || !length(code)) return(code)
  parts <- lapply(code, function(e) {
    if (is.na(e)) return(NA_character_)
    l <- strsplit(e, "\n", fixed = TRUE)[[1L]]
    if (!length(l)) l <- ""
    if (endsWith(e, "\n")) l <- c(l, "")
    l
  })
  lines <- unlist(parts)
  if (anyNA(lines)) return(code)
  pd <- tryCatch(utils::getParseData(parse(text = lines, keep.source = TRUE)),
                 error = function(e) NULL)
  if (is.null(pd) || !nrow(pd)) return(code)
  pd <- pd[pd$terminal, , drop = FALSE]
  pd <- pd[order(pd$line1, pd$col1), , drop = FALSE]
  pkg <- which(pd$token == "SYMBOL_PACKAGE" & pd$text %in% pk)
  # `pkg::name` (not `pkg:::name`): the token after it is NS_GET
  pkg <- pkg[pkg < nrow(pd) & pd$token[pkg + 1L] == "NS_GET"]
  if (!length(pkg)) return(code)
  cut <- data.frame(line = pd$line1[pkg], from = pd$col1[pkg],
                    to = pd$col2[pkg + 1L])
  cut <- cut[order(cut$line, -cut$from), , drop = FALSE]
  for (i in seq_len(nrow(cut))) {
    s <- lines[cut$line[i]]
    lines[cut$line[i]] <- paste0(substr(s, 1L, cut$from[i] - 1L),
                                 substr(s, cut$to[i] + 1L, nchar(s)))
  }
  n <- lengths(parts)
  ends <- cumsum(n)
  starts <- ends - n + 1L
  out <- vapply(seq_along(parts), function(i)
    paste(lines[starts[i]:ends[i]], collapse = "\n"), "")
  attributes(out) <- attributes(code)
  out
}
