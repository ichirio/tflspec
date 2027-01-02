# A series' code lists (PS-12; PM 12-07, K1-K6): series.yml's top-level
# `codelists:`, in spec/defaults.yml's form (a list by its variable's
# name, [{value: F, label: Female}, ...]) and read by its reader
# (.study_codelists_read()).  A study reads its copies of the series
# (spec/series/<series>/series.yml) under its own lists:
#
# - a name the study's defaults.yml has is the study's list, whole; the
#   series' list of that name is not read (no merge code by code),
# - a name only the series have is theirs, from every copy: two copies
#   with the same name and different lists is an error of tfl_check_spec()
#   and a warning when the study is read (the first copy's list is used);
#   the study settles it by writing the name in its defaults.yml,
# - each problem says where it is from: `source` "study" or
#   "series <name>".
#
# A series' print labels are its lists' labels (PARAMCD: CMAX -> C_{max}):
# one place, no separate labels key.

# The study's lists (`study_cl`, .study_codelists_read() of defaults.yml)
# with the names only its series copies have, from the copies under
# `spec` (the study's spec folder).  Its attribute "problems" has a
# `source` column.
.study_codelists_with_series <- function(study_cl, spec) {
  probs <- .cl_problems_source(attr(study_cl, "problems"), "study")
  out <- study_cl
  attr(out, "problems") <- NULL
  bare <- as.list(attr(study_cl, "unlabelled"))
  from <- stats::setNames(rep("study", length(study_cl)), names(study_cl))
  display <- attr(study_cl, "display")
  for (s in .study_series_copies(spec)) {
    y <- tryCatch(.series_read_yaml(.series_spec_file(file.path(spec, .study_file("series"), s))), error = function(e) NULL)
    cl <- y$codelists
    if (!length(cl)) next
    src <- paste("series", s)
    got <- tryCatch(.study_codelists_read(cl), error = function(e) {
      probs <<- rbind(probs, .cl_problem(NA_character_, NA_character_, "error",
        paste0("series ", s, ": series.yml `codelists:`: ", conditionMessage(e)), src))
      NULL
    })
    if (is.null(got)) next
    probs <- rbind(probs, .cl_problems_source(attr(got, "problems"), src))
    for (nm in names(got)) {
      if (nm %in% names(study_cl)) next
      if (nm %in% names(out)) {
        if (!identical(unclass(out[[nm]]), unclass(got[[nm]])) ||
            !identical(display[[nm]], attr(got, "display")[[nm]])) {
          msg <- sprintf(paste0(
            "code list %s: %s and %s each have it, with different codes, labels or display attributes; the study reads %s's. ",
            "Write the list the study uses in spec/defaults.yml `codelists:` (the study's list is used whole)."),
            nm, from[[nm]], src, from[[nm]])
          probs <- rbind(probs, .cl_problem(nm, NA_character_, "error", msg, src))
          warning(msg, call. = FALSE)
        }
        next
      }
      out[[nm]] <- got[[nm]]
      bare[[nm]] <- attr(got, "unlabelled")[[nm]]
      from[nm] <- src
      display[[nm]] <- attr(got, "display")[[nm]]
    }
  }
  if (length(display)) attr(out, "display") <- display
  if (length(bare)) attr(out, "unlabelled") <- bare
  if (NROW(probs)) attr(out, "problems") <- probs
  # (where each name is from: "study" or "series <name>"; the study's own,
  # .study_own_codelists(), are what its sheets and its own checks hold)
  if (any(from != "study")) attr(out, "from") <- from[names(out)]
  .lists_noting(out)
}

# The study's own lists of `cl` (its defaults.yml's): the merged lists
# without the names only its series have.  Lists with no "from" (a
# reader's own, sheets' lists) are all the study's.
.study_own_codelists <- function(cl) {
  from <- attr(cl, "from")
  if (is.null(from) || !length(cl)) return(cl)
  own <- names(cl)[from[names(cl)] %in% "study"]
  out <- cl[own]
  display <- attr(cl, "display")[own]
  if (length(display <- display[!vapply(display, is.null, NA)])) attr(out, "display") <- display
  attr(out, "problems") <- attr(cl, "problems")
  out
}

# the folders under <spec>/series that hold a series.yml (a study's copies)
.study_series_copies <- function(spec) {
  root <- file.path(spec, .study_file("series"))
  if (!dir.exists(root)) return(character())
  s <- sort(list.dirs(root, full.names = FALSE, recursive = FALSE))
  s[file.exists(.series_spec_file(file.path(root, s)))]
}

.cl_problem <- function(list, code, level, message, source) {
  data.frame(list = list, code = code, level = level, message = message, source = source,
             stringsAsFactors = FALSE)
}

# a reader's problems with their `source`; NULL for none
.cl_problems_source <- function(p, source) {
  if (!NROW(p)) return(NULL)
  p$source <- source
  p
}
