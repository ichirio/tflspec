# ---- a method named as an own function that nothing defines -----------------
#
# A method that is not a keyword of tfl_ard_methods() nor `pkg::function` is
# read as the study's own function (a note, SR1266) and its keys are not
# judged (SR1265).  So a mistyped catalogued function (`ard_tabulat`) reads
# as one too: tfl_check_spec() says, as an error of the report (the program
# stops on it), an own function that is defined nowhere the program could find
# it -- not in the study key `source`'s files, the report's series' R files,
# the study helpers, nor a package attached (or base R) -- with the nearest
# method or function name.

# The rows of a report (`id`, its output `o`) for the own functions its ARD
# read named (`conds`: the `tflspec_ard_own_methods` conditions .tfl_ard_spec()
# signals, each with its `methods` and the study key `source`'s files)
.check_own_fn_rows <- function(conds, o, id, study) {
  if (!length(conds)) return(.check_rows())
  m <- unique(unlist(lapply(conds, `[[`, "methods")))
  src <- unique(unlist(lapply(conds, `[[`, "source")))
  m <- m[!vapply(m, exists, NA, envir = globalenv(), mode = "function")]
  if (!length(m)) return(.check_rows())
  m <- setdiff(m, .own_fn_defined(o, study, src))
  if (!length(m)) return(.check_rows())
  km <- tfl_ard_methods()
  calls <- km$call[grepl("::", km$call, fixed = TRUE)]
  msg <- vapply(m, function(f) {
    near <- .near_name(f, unique(c(km$method, sub("^.*::", "", calls))))
    hint <- if (is.na(near)) "" else {
      q <- calls[sub("^.*::", "", calls) == near]
      sprintf(" Did you mean `%s`?", if (length(q)) q[1L] else near)
    }
    sprintf(paste0("method `%s`: read as your own function, but no function of this name is defined ",
                   "(not in the study key `source`'s files, the series' R files, the study helpers, ",
                   "nor an attached package): the ARD program will stop.%s"), f, hint)
  }, "")
  .check_rows(output_id = id, part = "ard", item = paste0("method: ", m), level = "error",
              message = unname(msg))
}

# The names of the functions a report's program can find besides attached
# packages: the study key `source`'s files (`src`, relative to the study
# folder), its template's series' functions, the study helpers
.own_fn_defined <- function(o, study, src) {
  dir <- .series_study_dir(study)
  files <- if (length(src) && length(dir)) file.path(dir, src) else character()
  files <- c(files, list.files(system.file("helpers", package = "tflspec"), "[.]R$",
                               full.names = TRUE))
  defs <- unlist(lapply(files[file.exists(files)], .top_fn_names))
  fns <- tryCatch(.series_fns_for(o, dir), error = function(e) NULL)
  unique(c(defs, sub("^.*::", "", names(fns)), attr(fns, "undefined")))
}

# The names a file of R assigns at its top level (`name <- ...`); none when
# it does not parse
.top_fn_names <- function(file) {
  ex <- tryCatch(parse(file, keep.source = FALSE), error = function(e) NULL)
  nm <- vapply(ex, function(e) {
    if (is.call(e) && as.character(e[[1L]])[1L] %in% c("<-", "=") && is.name(e[[2L]])) {
      as.character(e[[2L]])
    } else NA_character_
  }, "")
  nm[!is.na(nm)]
}
