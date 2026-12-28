#' How the generated programs name folders and packages
#'
#' Three of the options the code makers read fit the code tflspec writes to a
#' study's setup file (such as tflplanner's `programs/study_setup.R`), which
#' defines the study's folders as variables and attaches the packages every
#' program uses; they are described below.  A code context sets or unsets all
#' the options marked "Context" in the table "All the options tflspec reads"
#' at the end of this page, which lists every option with its default.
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
#' [tfl_read_data_code()] and
#' [tfl_fig_setup_code()].
#'
#' @section All the options tflspec reads:
#' The table is the one list (`.tflspec_options` in the package source); a
#' test keeps it, the code and this page in step.  "Context" marks the options
#' the code makers set from their own arguments, and unset otherwise, while
#' they write a program (a program's text never depends on what a session
#' has set).  Nothing is read from an environment variable: the batch runner
#' sets `R_LIBS` for the child R it starts and puts it back.
#'
#' | Option | Context | Default | What it is |
#' |:--|:-:|:--|:--|
#' | `tflspec.paths` | yes | unset: literal paths | Variables for the study's folders, so a path is written through one. |
#' | `tflspec.attached` | yes | unset: `pkg::` on every call | Packages the study's setup attaches; their calls lose the `pkg::`. |
#' | `tflspec.study_setup` | yes | unset (FALSE): each program sets and reads its own | The study's setup file sets the rounding and reads the data. |
#' | `tflspec.series_dir` | yes | unset: no extra series folder | Folders searched for template series before the packages' and tflspec's own. |
#' | `tflspec.series_packages` |  | unset: no company package | Company packages whose `inst/series` is searched; a package adds itself in `.onLoad()`. |
#' | `tflspec.series_fns` | yes | unset: no series functions | The functions of a report's template series; set per report, read by `tfl_schema()`. |
#' | `tflspec.series_env` | yes | unset: no series functions | The environment that holds those functions while a report's code runs in a session; set per report. |
#' | `tflspec.fig_style` | yes | unset: the built-in figure style | The company's figure style (`tfl_read_fig_style()`). |
#' | `tflspec.ard_methods` | yes | unset: the built-in ARD methods | The company's ARD methods, on top of the built-in ones. |
#' | `tflspec.ard_statistics` | yes | unset: the built-in ARD statistics | The company's ARD statistics, on top of the built-in ones. |
#' | `tflspec.ard_args` | yes | unset: the built-in argument catalog | The company's hints for ARD function arguments. |
#' | `tflspec.ard_functions` |  | unset: the built-in function catalog | The company's rows of the ARD function catalog. |
#' | `tflspec.ard_passed_args` |  | unset: the built-in passed-argument catalog | The company's rows of the passed-argument catalog. |
#' | `tflspec.ard_model_args` |  | unset: the built-in model-argument catalog | The company's rows of the model-argument catalog. |
#' | `tflspec.ard_sources` |  | unset: no source files recorded | The setup files an ARD is built with (written by the study's setup, read by `save_ard()`). |
#' | `tflspec.ggplot2_version` | yes | unset: the installed ggplot2's major.minor | The ggplot2 version the figure code targets. |
#' | `tflspec.outputs_dir` | yes | unset: `spec/outputs` | The folder of the report files, relative to the study folder (the AI drafts). |
#' | `tflspec.fig_in_program` |  | unset (FALSE) | Internal: a figure's code is made as part of a program. |
#' | `rtfreporter.ard_pipe` | yes | `\|>` | The pipe the generated ARD code is written with (`%>%`, `\|>`, `rstudio`). |
#' | `rtfreporter.font_size_half_points` | yes | 18 | The font size a figure's page size is measured in. |
#' | `rtfreporter.font` |  | unset: rtfreporter's default font | The report font; the study's setup code sets it from the page sheet (`.page_options`). |
#' | `rtfreporter.font_lang` |  | unset | The language of each font slot; the study's setup code sets it from the page sheet. |
#' | `rtfreporter.rounding` |  | unset | The study's rounding; the study's setup code sets it. |
#' | `cards.round_type` |  | unset | The rounding of cards; the study's setup code sets it. |
#' | `tflplanner.run` |  | unset: a program always runs | Set by tflplanner for a run; the free-code section of a setup program runs once per run. |
#'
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
  lit <- q(path)
  pv <- .ctx("paths")
  if (!length(pv) || is.null(names(pv)) || is.na(path)) return(lit)
  dirs <- sub("/+$", "", as.character(pv))
  hit <- which(nzchar(dirs) & (startsWith(path, paste0(dirs, "/")) | path == dirs))
  if (!length(hit)) return(lit)
  k <- hit[which.max(nchar(dirs[hit]))]
  rest <- substring(path, nchar(dirs[k]) + 2L)
  if (!nzchar(rest)) return(names(pv)[k])
  sprintf("file.path(%s, %s)", names(pv)[k], q(rest))
}

# the packages the study's setup attaches (option tflspec.attached)
.attached <- function() {
  a <- .ctx("attached")
  if (is.null(a)) character() else as.character(a)
}

# The code with `pkg::` before each call of a package's function that nothing
# the program sources attaches (a template's or a report's own R may say
# `survfit2(...)`, which a figure program's setup attaches and an ARD program's
# does not).  A call is left as it is when R itself, an attached package, the
# study helpers, the code or the study's own files (`own`, their text) have a
# function of that name, or when no package of the dictionaries exports it
.qualify_ns <- function(code, own = character()) {
  # (a file of the study that cannot be read: what it defines is not known)
  if (!length(code) || is.null(own)) return(code)
  parts <- lapply(code, function(e) strsplit(paste0(e, "\n"), "\n", fixed = TRUE)[[1L]])
  lines <- unlist(parts)
  pd <- tryCatch(utils::getParseData(parse(text = lines, keep.source = TRUE)),
                 error = function(e) NULL)   # (code that does not parse: said by the checks)
  if (is.null(pd) || !nrow(pd)) return(code)
  pd <- pd[pd$terminal, , drop = FALSE]
  pd <- pd[order(pd$line1, pd$col1), , drop = FALSE]
  before <- c("", utils::head(pd$token, -1L))
  at <- which(pd$token == "SYMBOL_FUNCTION_CALL" & !before %in% c("NS_GET", "NS_GET_INT", "'$'", "'@'"))
  if (!length(at)) return(code)
  fns <- setdiff(pd$text[at], c(.study_helper_fns(), pd$text[pd$token %in% c("SYMBOL", "SYMBOL_FORMALS")]))
  there <- c(.ard_base_pkgs, "methods", "graphics", "grDevices", .ard_pkgs, .attached())
  has <- function(p, f) requireNamespace(p, quietly = TRUE) && f %in% getNamespaceExports(p)
  fns <- fns[!vapply(fns, function(f) exists(f, envir = baseenv(), inherits = FALSE) ||
                       any(vapply(there, has, NA, f = f)), NA)]
  if (length(fns) && length(own)) fns <- setdiff(fns, .names_assigned(own))
  pkg <- vapply(fns, .fn_package, "")
  at <- at[pd$text[at] %in% fns[!is.na(pkg)]]
  for (k in rev(at)) {
    l <- pd$line1[k]
    lines[l] <- paste0(substr(lines[l], 1L, pd$col1[k] - 1L), pkg[match(pd$text[k], fns)], "::",
                       substring(lines[l], pd$col1[k]))
  }
  n <- lengths(parts)
  ends <- cumsum(n)
  out <- vapply(seq_along(parts), function(i) paste(lines[(ends[i] - n[i] + 1L):ends[i]], collapse = "\n"), "")
  attributes(out) <- attributes(code)
  out
}

# The names R code (it parses) assigns at its top level
.names_assigned <- function(code) {
  unlist(lapply(as.list(parse(text = code, keep.source = FALSE)), function(e) {
    if (is.call(e) && length(e) == 3L && (identical(e[[1L]], as.name("<-")) || identical(e[[1L]], as.name("="))) &&
        (is.name(e[[2L]]) || is.character(e[[2L]]))) as.character(e[[2L]])
  }))
}

# The package of the function `fn` (where it is defined: Surv is survival's,
# though ggsurvfit exports it too): the figure's packages, then those of the
# function dictionaries; NA for none
.fn_package <- function(fn) {
  dict <- unique(c(sub("::.*$", "", .ard_catalog_csv("functions.csv")$call), sub("::.*$", "", .ard_catalog_csv("model_args.csv")$fn),
                   .fig_calls()$package))
  for (p in unique(c("ggplot2", "ggsurvfit", "patchwork", dict))) {
    if (!nzchar(p) || !requireNamespace(p, quietly = TRUE) || !fn %in% getNamespaceExports(p)) next
    from <- environmentName(topenv(environment(getExportedValue(p, fn)) %||% baseenv()))
    return(if (nzchar(from) && from != p && requireNamespace(from, quietly = TRUE) && fn %in% getNamespaceExports(from)) from else p)
  }
  NA_character_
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
