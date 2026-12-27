# ============================================================================
#  tfl_check_spec(): a condition the report's own value replaces (SR1539)
# ============================================================================
#
#  Spec 1-10-17-7 (SR1539), rule K39.  A report that gives a value to a
#  condition argument of its template (`where`, `subject_where`, every
#  `input: condition`) replaces the template's default condition.  When the
#  value reads none of one of the variables the default condition reads, a
#  part of the default is no longer applied (`TRTEMFL == "Y"` of a template's
#  `where`, say): a `warning` shows it.  The replacing itself stays.

# A condition value (R text, a map, a list of conditions) as one R text; NULL
# when it is none
.dropped_cond_text <- function(v) {
  if (is.null(v) || inherits(v, c("tfl_unset", "tfl_study_ref", "tfl_series"))) return(NULL)
  if (inherits(v, "tfl_r") || is.character(v)) {
    x <- as.character(unclass(v))
    x <- x[!is.na(x) & nzchar(trimws(x))]
    return(if (length(x)) paste(x, collapse = " & ") else NULL)
  }
  if (is.list(v) && !is.null(names(v))) return(tryCatch(.where_to_r(v), error = function(e) NULL))
  if (is.list(v)) {
    x <- Filter(Negate(is.null), lapply(v, .dropped_cond_text))
    return(if (length(x)) paste(unlist(x), collapse = " & ") else NULL)
  }
  NULL
}

.check_where_dropped_rows <- function(study, ids, outs) {
  rows <- list(.check_rows())
  for (id in ids) {
    o <- outs[[id]]
    t <- o$template
    if (is.null(t) || !.is_tpl_spec(t) || !.tpl_is_file_name(t$name)) next
    d <- tryCatch(.tpl_defaults(t$name, study), error = function(e) NULL)
    if (is.null(d)) next
    given <- tryCatch(.tpl_args_placed(t)$args, error = function(e) list())
    for (p in intersect(names(given), d$defs$name[d$defs$input %in% "condition"])) {
      was <- .dropped_cond_text(d$defaults[[p]])
      now <- .dropped_cond_text(given[[p]])
      if (is.null(was) || is.null(now)) next
      wv <- .where_cols_vars(was)
      nv <- .where_cols_vars(now)
      if (!length(wv) || is.null(nv)) next
      lost <- setdiff(wv, nv)
      if (!length(lost)) next
      rows[[length(rows) + 1L]] <- .check_rows(
        output_id = id, part = "template", item = p, level = "warning", rule = "K39",
        message = sprintf(paste0("%s: `%s` replaces the template's own condition `%s`, and does not read %s: ",
                                 "that part of the default no longer applies. Write it into `%s` too if it should."),
                          id, p, was, paste0("`", lost, "`", collapse = ", "), p))
    }
  }
  do.call(rbind, rows)
}
