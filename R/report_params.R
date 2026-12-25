# ---- the arguments a report SPEC writes: full and minimal (spec 5-5-3) --------
#
# A template report may write every argument of its template (full) or only
# those it must or does set (minimal).  Both make the same table: an argument
# written at the template's default acts as one left out (SR1297).

#' Write all of a template's arguments in a report SPEC, or only those it sets
#'
#' Returns the report with its `template:` written in full (every argument of
#' the template, each with its value) or minimal (the required arguments, the
#' source datasets, and what the report changes).  Both forms make the same
#' output, and a report is read in either form.  Use it for a new report, and
#' to convert one from one form to the other; reading and writing a report
#' never convert it.
#'
#' In full, an argument's value is the report's, else the template's default (a
#' `!series` or `!study` default as the value it has now), else `~` (no
#' value).  The values are the report's from then on: a later change of the
#' template's, the series' or the study's default does not reach them.
#' Arguments that cannot be given together are written so that the report is
#' valid: one that takes the place of others (`instead_of:`, a `col_header`
#' that replaces `heading`) is written only when the report gives it, and the
#' others then not; one that needs another (`only_with:`, `by_heading` with
#' `by`) only when that one has a value.  A `!fixed` argument is not written.
#'
#' In minimal, a value equal to the template's default is taken out, but for
#' the source datasets (`from`, `subject_from`).  A required argument with no value is written
#' `~`, for the user to fill in.
#'
#' Only a report of a series' template is changed; another is returned as it is.
#'
#' @param output A `tfl_output` as read or made ([tfl_read_output()],
#'   [tfl_output()]), not resolved.
#' @param study The study spec ([tfl_read_study_spec()]), or a study folder; `NULL`
#'   for none (the template of the package's series).
#' @param params `"full"` (default) or `"minimal"`.
#' @param sample For a new report made in full: `TRUE` writes the template's
#'   sample values (`sample:`, typical values to edit for the study) for the
#'   arguments that have no other value.  Of arguments of which one is enough
#'   (`continuous`, `categorical`), none gets its sample when the report gives
#'   one of them.  `FALSE` (default) for a conversion: the output stays the same.
#' @return The report, a `tfl_output`.
#' @seealso [tfl_output()], [tfl_arg_defs()], [tfl_write_output()]
#' @examples
#' o <- tfl_output("T-1", "table", template = list(
#'   name = "tflspec_v1/t_summary", population = "SAF", by = "TRT01A", continuous = "AGE"))
#' names(o$template$args)
#' full <- tfl_report_params(o)
#' names(full$template$args)
#' names(tfl_report_params(full, params = "minimal")$template$args)
#' @export
tfl_report_params <- function(output, study = NULL, params = c("full", "minimal"), sample = FALSE) {
  who <- "tfl_report_params()"
  if (!inherits(output, "tfl_output")) stop(who, ": `output` is a tfl_output.", call. = FALSE)
  if (isTRUE(attr(output, "resolved"))) {
    stop(who, ": give the report as read (tfl_read_output(), not resolved).", call. = FALSE)
  }
  params <- match.arg(params)
  t <- output$template
  if (!.is_tpl_spec(t) || !.tpl_is_file_name(t$name)) return(output)
  d <- .tpl_defaults(t$name, study, who)
  given <- .tpl_given_maps(.tpl_args_placed(t)$args, d)
  changed <- .tpl_changed_of(given, d)
  args <- if (params == "full") .tpl_args_full(output, given, changed, d, sample) else
    .tpl_args_minimal(given, changed, d)
  # (a name the template does not have: kept, for the check to name it)
  args <- c(args, given[setdiff(names(given), d$defs$name)])
  output$template <- list(name = t$name)
  if (length(args)) output$template$args <- args
  output
}

# A series template's arguments for a report of `study`: `defs`
# (tfl_arg_defs()), `defaults` (by name, `!series` / `!study` resolved, `!fixed`
# left as marked), `sample`, `tpl` (the resolved definition) and what it was
# read with
.tpl_defaults <- function(name, study = NULL, who = "template") {
  name <- .tpl_name_in(name, who)
  st <- if (inherits(study, "tfl_study_spec")) .tr_study_of(study) else .tr_study(study, who)
  sd <- attr(st, "study_dir")
  def <- .tpl_def(name, sd)
  series <- .tr_series(name, attr(def, "file"), sd, who)
  tpl <- .series_resolve(def, series, st, name)
  list(name = name, defs = tfl_arg_defs(template = name, study_dir = sd), tpl = tpl,
       defaults = lapply(tpl$params, function(p) p[["default"]]),
       sample = lapply(tpl$params, function(p) p[["sample"]]),
       study = st, series = series, study_dir = sd)
}

# A map the report gives as a named vector (R's `c(mean = 3)`), as a file has it
.tpl_given_maps <- function(given, d) {
  for (p in intersect(names(given), d$defs$name[startsWith(d$defs$type, "map<")])) {
    v <- given[[p]]
    if (is.atomic(v) && !is.object(v) && !is.null(names(v))) given[[p]] <- as.list(v)
  }
  given
}

# The params whose default only says what the template makes by itself: it
# asks whether the report gives them (`given:`; `col_header`)
.tpl_asked_params <- function(x) {
  if (!is.list(x)) return(character())
  unique(c(as.character(unlist(x[["given"]])), unlist(lapply(unname(x), .tpl_asked_params))))
}

# The report's arguments as the resolver takes them: those with a value, their
# tags resolved, a map over the series' or the study's map (canon e023312)
.tpl_given_values <- function(given, d) {
  v <- given[!vapply(given, is.null, NA) & names(given) %in% d$defs$name]
  v <- .series_resolve(v, d$series, d$study, d$name, origin = "report")
  for (p in names(v)) v[p] <- list(.tpl_over_default(v[[p]], p, d))
  attributes(v) <- list(names = names(v))
  v
}

# The names of the report's arguments that are not the template's default
# written out.  A `!unset` is the report's own also where the template has no
# default: a later default, or a value the study gets, is not to reach it
.tpl_changed_of <- function(given, d) {
  value <- .tpl_given_values(given, d)
  same <- function(p) {
    !inherits(value[[p]], "tfl_unset") && .tr_same_value(value[[p]], d$defaults[[p]])
  }
  names(value)[!vapply(names(value), same, NA)]
}

# ... of a report's `template:` (`t`); a template that cannot be read, or one of
# no series: every argument it writes
.tpl_changed_args <- function(t, study = NULL) {
  given <- .tpl_args_placed(t)$args
  if (!.is_tpl_spec(t) || !.tpl_is_file_name(t$name)) return(names(given))
  tryCatch({
    d <- .tpl_defaults(t$name, study)
    # (a name the template does not have is the report's)
    c(.tpl_changed_of(.tpl_given_maps(given, d), d), setdiff(names(given), d$defs$name))
  }, error = function(e) names(given))
}

.tpl_over_default <- function(val, p, d) {
  i <- match(p, d$defs$name)
  def <- d$defaults[[p]]
  if (!d$defs$default_kind[[i]] %in% c("series", "study") || !startsWith(d$defs$type[[i]], "map<") ||
      !.tr_is_map(val)) return(val)
  if (identical(p, "formats")) def <- .fmtset_over(def, val)
  .tr_merge_map(def, val)
}

# ... in full, in the template's order
.tpl_args_full <- function(output, given, changed, d, sample = FALSE) {
  defs <- d$defs
  some <- function(v) !is.null(v) && !inherits(v, "tfl_unset") && length(v) > 0L
  # (the analysis set the report says beside its arguments: the template's
  # argument is not a second place for it)
  sp <- .tpl_set_param(d$name, d$study_dir)
  if (is.na(sp)) sp <- .tr_map_set_param(d$tpl, defs$name)
  beside <- !is.na(sp) && !is.na(.na_scalar(.tpl_set_beside(output)))
  # (the groups of arguments of which one is enough: a check's `args:`)
  groups <- Filter(function(g) length(g) > 1L, lapply(d$tpl$check, function(it) unlist(it[["args"]])))
  asked <- .tpl_asked_params(d$tpl[c("derive", "check", "data", "analysis", "content")])
  # (those in use: the report's -- one set to nothing takes no other's place,
  # but for one the template asks about --, and a default that takes others')
  own <- Filter(function(p) some(given[[p]]) || p %in% asked, changed)
  live <- defs$name[lengths(defs$instead_of) > 0L & !defs$name %in% c(changed, asked) &
                      vapply(d$defaults[defs$name], some, NA)]
  # (the sample values written: not the analysis set's when the report says it
  # beside its arguments, nor one of a group of which the report gives another)
  picked <- if (isTRUE(sample)) Filter(function(p) {
    mates <- setdiff(unlist(Filter(function(g) p %in% g, groups)), p)
    some(d$sample[[p]]) && !p %in% names(given) && !some(d$defaults[[p]]) &&
      !(beside && identical(p, sp)) && !any(mates %in% own)
  }, defs$name)
  has <- function(p) p %in% picked || some(if (p %in% changed) given[[p]] else d$defaults[[p]])
  out <- list()
  for (i in seq_len(nrow(defs))) {
    p <- defs$name[[i]]
    def <- d$defaults[[p]]
    if (p %in% changed) {
      out[p] <- list(.tpl_map_full(given[[p]], p, d))
      next
    }
    if (isTRUE(attr(def, "fixed"))) next
    if (p %in% unlist(defs$instead_of[defs$name %in% c(own, live)])) next
    if (length(defs$instead_of[[i]]) && some(def) && p %in% asked) next
    if (!all(vapply(defs$only_with[[i]], has, NA))) next
    v <- if (beside && identical(p, sp)) given[[p]] else def
    if (inherits(v, "tfl_unset")) v <- NULL
    # (a header that is the template's own default, with an automatic one behind it, is written `~`, "this
    # default": the header is then still the template's, and gives way to the automatic one when it no
    # longer fits, as it does in the report not written in full; one written out would be the report's)
    if (identical(p, "col_header") && !is.null(v) && "col_header_auto" %in% names(d$tpl$derive)) v <- NULL
    if (p %in% picked) v <- d$sample[[p]]
    if (!is.null(v)) attr(v, "fixed") <- attr(v, "origin") <- attr(v, "origins") <- NULL
    out[p] <- list(v)
  }
  out
}

# A map the report writes some names of, over the series' or the study's map:
# all of its names, so that it is whole in the report (the names it takes out
# stay `!unset`).  As the report has it when that would say something else.
.tpl_map_full <- function(raw, p, d) {
  whole <- .tpl_over_default(raw, p, d)
  if (identical(whole, raw) || !.tr_is_map(whole)) return(raw)
  attributes(whole) <- list(names = names(whole))
  for (k in names(raw)) if (inherits(raw[[k]], "tfl_unset")) whole[k] <- raw[k]
  if (.tr_same_value(.tpl_over_default(whole, p, d), .tpl_over_default(raw, p, d))) whole else raw
}

# ... minimal, in the report's order: what it changes, its source datasets and
# the required arguments (`~` where it gives none), these first
.tpl_args_minimal <- function(given, changed, d) {
  defs <- d$defs
  src <- vapply(defs$choices, identical, NA, "study_data")
  must <- defs$name[defs$required | (src & defs$name %in% names(given))]
  keep <- given[names(given) %in% c(changed, must)]
  lack <- .tpl_source_of(d)
  lack <- lack[!names(lack) %in% names(keep)[!vapply(keep, is.null, NA)]]
  keep <- .tpl_source_first(keep, lack)
  for (p in setdiff(must, names(keep))) keep[p] <- list(NULL)
  keep
}

# ---- an argument written at its default (SR1297) ----------------------------

# Are two values of an argument one value: as YAML says them (a list of texts
# and a vector, 4 and 4L; no value and `!unset`)
.tr_same_value <- function(a, b) identical(.tr_plain_value(a), .tr_plain_value(b))

.tr_plain_value <- function(x) {
  if (is.null(x) || inherits(x, "tfl_unset")) return(NULL)
  if (inherits(x, "tfl_r")) return(list("!r" = trimws(paste(as.character(x), collapse = "\n"))))
  if (is.language(x) || is.data.frame(x)) x <- .calls_out(x)
  if (is.object(x)) return(list(class = class(x), value = .tr_plain_value(unclass(x))))
  nm <- names(x)
  if (!length(x)) return(list())
  if (is.atomic(x)) {
    x <- as.vector(x)
    if (is.integer(x)) x <- as.double(x)
    if (is.null(nm)) return(x)
    x <- as.list(x)
  }
  if (!is.list(x)) return(x)
  x <- lapply(unname(x), .tr_plain_value)
  if (is.null(nm) && length(x) && all(lengths(x) == 1L) && all(vapply(x, is.atomic, NA))) {
    return(unlist(x))
  }
  if (is.null(nm)) x else stats::setNames(x, nm)
}

# The names of a report's map that are not the default map's, or say
# something else there
.tr_changed_names <- function(x, def) {
  if (is.null(names(x))) return(names(x))
  names(x)[!vapply(names(x), function(k) {
    .tpl_is_map(def) && k %in% names(def) && .tr_same_value(x[[k]], def[[k]])
  }, NA)]
}

# The rules two params' definitions say (SR1295, SR1296): a param and those
# it takes the place of (`instead_of:`) are not both changed; a param is not
# changed without those it needs (`only_with:`).  One set to nothing (`!unset`)
# is no value, but for one the template asks about (`asked`, `given:`)
.tr_param_pairs <- function(defs, env, changed, template, who, asked = character()) {
  changed <- Filter(function(p) !is.null(env[[p]]) || p %in% asked, changed)
  for (i in match(intersect(defs$name, changed), defs$name)) {
    p <- defs$name[[i]]
    two <- intersect(defs$instead_of[[i]], changed)
    if (length(two)) {
      stop(who, ": ", template, ": ", p, " takes the place of ", paste(defs$instead_of[[i]], collapse = ", "),
           ". Give ", p, " or ", paste(two, collapse = ", "), ", not both.", call. = FALSE)
    }
    lack <- Filter(function(q) !.tr_is_something(env[[q]]), defs$only_with[[i]])
    if (length(lack)) {
      stop(who, ": ", template, ": ", p, " needs ", paste(lack, collapse = ", "), ". Give ",
           paste(lack, collapse = ", "), " too, or leave ", p, " out.", call. = FALSE)
    }
  }
  invisible()
}
