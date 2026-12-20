# A template argument and the ARD argument it must equal (spec 1-8-3-4,
# SR0988; KM's conf_level and conf.level, 5-11-13, SR0424).  A definition
# declares the link on the argument, `ard_arg: conf.level`: the analysis
# rows whose function has that argument (its own, or one it passes on,
# tfl_ard_args()) hold the template argument's value there -- written in
# the row's `args`, or the function's default when not written.  A row that
# holds another value is a warning: the report shows one level, its ARD is
# computed at another.  Driven by the declaration, not by a template's name.
#
# `def`, the template's definition (.tpl_def()); `o` and `study`, the
# report as read and the study spec.  Only a definition with a link
# resolves the report again (.tr_resolve(): its `args` attribute the
# arguments' values, its `ard$analyses` the rows as the program writes
# them; the check's fold drops those values).  Not judged: an
# argument with no value, a row written as code, a value that is a name
# or a call (the program's), a function that cannot be looked up.
.tpl_ard_arg_rows <- function(def, o, study, id, template) {
  params <- def$params %||% list()
  links <- Filter(function(p) is.list(p) && is.character(p$ard_arg) && length(p$ard_arg) == 1L,
                  params)
  if (!length(links)) return(.check_rows())
  res <- tryCatch(.tr_resolve(.output_to_list(o), study = .tr_study_of(study)), error = function(e) NULL)
  an <- if (is.list(res)) res$ard$analyses
  if (!is.list(an) || inherits(an, "tfl_r") || !length(an)) return(.check_rows())
  vals <- attr(res, "args") %||% list()
  keys <- tfl_ard_methods()
  rows <- list()
  for (pn in names(links)) {
    v <- vals[[pn]]
    if (is.null(v) || inherits(v, "tfl_unset") || !is.atomic(v) || length(v) != 1L) next
    arg <- links[[pn]]$ard_arg
    for (a in an) {
      if (!is.list(a) || !is.character(a$method) || !is.null(a$code)) next
      k <- .method_key(a$method, keys)
      call <- if (is.na(k)) a$method else keys$call[k]
      d <- tryCatch(tfl_ard_args(call), error = function(e) NULL)
      if (is.null(d) || !arg %in% d$arg) next
      given <- tryCatch(.args_list(as.character(a$args %||% NA_character_)), error = function(e) NULL)
      if (is.null(given)) next
      written <- arg %in% names(given)
      held <- if (written) {
        .literal_value(given[[arg]])
      } else {
        dflt <- d$default[d$arg == arg][1L]
        if (is.na(dflt)) NULL else tryCatch(.literal_value(str2lang(dflt)), error = function(e) NULL)
      }
      if (is.null(held) || length(held) != 1L) next
      same <- if (is.numeric(v) && is.numeric(held)) isTRUE(all.equal(v, held)) else identical(v, held)
      if (same) next
      rows[[length(rows) + 1L]] <- .check_rows(
        output_id = id, part = "ard", item = paste0(a$id %||% "", "$", arg), level = "warning",
        message = sprintf(paste0(
          "its template %s shows `%s` %s, and the analysis %s computes `%s` at %s (%s): ",
          "the report and its ARD differ. Write `%s = %s` in the analysis' args, or set `%s` to %s."),
          template, pn, format(v), a$id %||% "", arg, format(held),
          if (written) "written in its args" else paste0(sub("^.*::", "", call), "()'s default"),
          arg, format(v), pn, format(held)))
    }
  }
  do.call(rbind, c(list(.check_rows()), rows))
}
