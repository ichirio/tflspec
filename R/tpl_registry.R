# Template SPEC: a report kind's items from a few parameters.  One
# definition (an R function of declared parameters that builds report-SPEC
# items) gives both uses: (A) the object, tpl_<name>(), and (B) the items,
# tfl_template_expand(), saved into a report's YAML.  Prototype (10/18):
# the registry and `demog`; see _archive/template-preset-spec-design.

.tpl_registry <- new.env(parent = emptyenv())

.tpl_get <- function(name, fn) {
  t <- get0(name, envir = .tpl_registry, inherits = FALSE)
  if (is.null(t)) {
    .ard_stop(sprintf("%s: no template %s; the templates: %s.", fn, sQuote(name, FALSE),
                      paste(sort(ls(.tpl_registry)), collapse = ", ")))
  }
  t
}

# A named default and the names given: the default's order, the new names
# after it, a NULL dropping its name; as a character vector when the
# default is one
.tpl_merge_named <- function(default, given) {
  m <- utils::modifyList(as.list(default), as.list(given))
  if (is.character(default)) unlist(m) else m
}

# A parameter that is a map by name (type list, two fields, the first
# `name`, not several): its value field, else NULL.  `param_labels:
# {ALT: "..."}` (fields name and text), `categorical_levels: {RACE: [ASIAN,
# WHITE]}` (fields name and values).  One rule for every such parameter:
# the kit prints it as a mapping, and a list of {name, <field>} is read as
# the mapping (.tpl_name_text_map()).
.tpl_map_field <- function(p) {
  f <- p$fields
  if (identical(p$type, "list") && !isTRUE(p$multiple) && length(f) == 2L && identical(f[[1L]], "name")) {
    f[[2L]]
  }
}
.tpl_is_name_text <- function(p) !is.null(.tpl_map_field(p))

# A map's value written as a list of {name, <field>} (the type the kit
# prints), as the mapping: `[{name: ALT, text: "..."}]` is `{ALT: "..."}`.  A
# value that is not such a list (a mapping, a vector, NULL, a tfl_r) stays
# as it is; a list that cannot be read as a mapping stops, naming the
# parameter.
.tpl_name_text_map <- function(v, tname, pname, fn, field = "text") {
  if (!is.list(v) || inherits(v, "tfl_r") || !length(v) || !is.null(names(v))) return(v)
  eg <- if (identical(field, "text")) "{ALT: \"...\"}" else "{RACE: [ASIAN, WHITE]}"
  bad <- function(why) {
    .ard_stop(sprintf(paste0("%s: template %s, parameter %s: %s. Write the mapping, ",
                             "`%s: %s`."), fn, tname, sQuote(pname, FALSE), why, pname, eg))
  }
  ok <- vapply(v, function(e) is.list(e) && setequal(names(e), c("name", field)) &&
                 length(names(e)) == 2L, NA)
  if (!all(ok)) bad(sprintf("a list takes items of `name` and `%s` only", field))
  nm <- vapply(v, function(e) if (is.character(e$name) && length(e$name) == 1L) e$name else NA_character_, "")
  if (anyNA(nm) || !all(nzchar(nm))) bad("each `name` is a text")
  if (anyDuplicated(nm)) bad(sprintf("`name` %s is given twice", sQuote(nm[duplicated(nm)][1L], FALSE)))
  stats::setNames(lapply(v, `[[`, field), nm)
}

# The arguments as the body sees them: given (NULL too) > the template's default.
.tpl_args <- function(t, args, fn) {
  unknown <- setdiff(names(args), names(t$params))
  if (length(unknown)) {
    .ard_stop(sprintf("%s: template %s has no parameter %s.%s", fn, t$name,
                      paste(sQuote(unknown, FALSE), collapse = ", "),
                      if ("rounding" %in% unknown) paste0(" ", .rounding_set_once()) else ""))
  }
  # a parameter given, NULL too ("none"), else the template's default; a
  # map of headings given by name changes those names only (`RACE: ~`, a
  # NULL, drops one)
  out <- lapply(t$params, function(p) {
    if (!p$name %in% names(args)) return(p$default)
    v <- args[[p$name]]
    if (inherits(v, "tfl_unset")) return(v)
    if (.tpl_is_name_text(p)) v <- .tpl_name_text_map(v, t$name, p$name, fn, .tpl_map_field(p))
    if (isTRUE(p$merge) && length(p$default) && length(v) && !is.null(names(v))) {
      # (formats: a set the report names takes the place of the default's
      # keys it covers, R/format_sets.R)
      d <- if (identical(p$name, "formats")) .fmtset_over(p$default, v) else p$default
      v <- .tpl_merge_named(d, v)
    }
    v
  })
  if (is.list(out$formats) || (is.atomic(out$formats) && !is.null(names(out$formats)))) {
    out["formats"] <- list(.fmtset_std_prune(out$formats, names(args$formats),
                                             out[setdiff(names(out), "formats")]))
  }
  # `!unset` (a report's value or a template's default): the parameter is
  # left out -- the body reads it as NULL, and the call written omits it, so
  # the inner function's own default applies.  Recorded in `unset`.
  unset <- vapply(out, inherits, NA, "tfl_unset")
  stop_on <- unset & vapply(t$params[names(out)], function(p) identical(p$unset, "stop"), NA)
  if (any(stop_on)) {
    .ard_stop(sprintf(paste0("%s: template %s needs %s, so `!unset` cannot be used for it; ",
                             "give a value."), fn, t$name,
                      paste(sQuote(names(out)[stop_on], FALSE), collapse = ", ")))
  }
  if (any(unset)) out[unset] <- list(NULL)
  miss <- vapply(t$params, function(p) p$required && is.null(out[[p$name]]), NA)
  if (any(miss)) {
    .tpl_args_missing_stop(sprintf("%s: template %s needs %s.", fn, t$name,
                                   paste(sQuote(names(miss)[miss], FALSE), collapse = ", ")),
                           t$name, names(miss)[miss])
  }
  attr(out, "unset") <- names(unset)[unset]
  out
}

# Expand a registered template into a report's items (`ard`, `data`,
# `content`).  The registered templates are in attic/; this stays because
# the registry branches of the report readers still call it (they find no
# template now).
tfl_template_expand <- function(name, args = list(), codelists = NULL,
                                population = NULL) {
  fn <- "tfl_template_expand()"
  t <- .tpl_get(name, fn)
  a <- .tpl_args(t, args, fn)
  # (an unset parameter is not given: the inner function's default applies)
  out <- t$body(a, list(codelists = codelists, population = population,
                        given = setdiff(names(args), attr(a, "unset")),
                        unset = attr(a, "unset"),
                        template = list(name = t$name, label = t$label)))
  out$unset <- attr(a, "unset")
  # a figure's: how many of the data's last steps its call (tpl_<name>())
  # makes -- the statistics; the program writes the steps before them
  if (identical(t$kind, "figure")) {
    k <- out$call_steps
    if (!is.numeric(k) || length(k) != 1L || is.na(k) || k < 0 ||
        k > length(out$data$steps %||% list())) {
      .ard_stop(sprintf(paste0("%s: template %s's body returns `call_steps`, how many of its ",
                               "data's last steps its call makes."), fn, name))
    }
    out$call_steps <- as.integer(k)
  }
  # which subjects: the analysis set's ADSL narrowed, whatever the template
  if ("subset" %in% names(t$params)) out <- .tpl_subset(out, a$subset, population)
  # the code lists' labels: the ARD holds the codes
  if (identical(t$kind, "table")) out$content <- .tpl_labels_items(out$content, codelists)
  out$content <- lapply(out$content, function(it) {
    it$from <- paste0("template:", name)
    it
  })
  out
}

# The ids of the datasets a body defines (DATA-PART 1.5, R1): the object's
# name in the program, `<dataset, lower case>_<word>`, the word fixed by the
# body and never taken from a value (not the analysis set's id, not a
# PARAMCD): `adsl_sub` the report's subjects, `<dataset>_sub` its records,
# `<dataset>_den` a denominator, `<dataset>_<noun>` any other.  A `data_id`
# the report gives is the records' id, and the base of the others.
.tpl_subj_id <- function() "adsl_sub"

# Conditions together (`&`), each in brackets when it is an "or"; NULL
# when none
.tpl_and <- function(...) {
  x <- vapply(Filter(function(v) length(v) && !is.na(v[1L]) && nzchar(v[1L]), list(...)),
              function(v) as.character(v)[1L], "")
  if (length(x) < 2L) return(if (length(x)) x)
  x <- vapply(x, function(v) {
    e <- tryCatch(str2lang(v), error = function(err) NULL)
    if (is.call(e) && as.character(e[[1L]]) %in% c("|", "||")) sprintf("(%s)", v) else v
  }, "")
  paste(x, collapse = " & ")
}

# A template's items with the report's subjects (`subset`): the analysis
# set's ADSL data keeps them (its `where`), and a records data of the set
# takes its subjects from it (`subjects_in`: the three stages); a figure's
# semi join of the set's ADSL; a listing's records of the ADSL subjects it keeps (no
# analysis set: all of ADSL narrowed)
.tpl_subset <- function(out, subset, population = NULL) {
  s <- .tpl_and(subset)
  if (is.null(s)) return(out)
  ad <- out$ard$analysis_data
  if (length(ad)) {
    ids <- vapply(ad, function(e) e$id %||% "", "")
    res <- list()
    for (e in ad) {
      p <- e$population
      if (!is.null(p) && is.null(e$code)) {
        if (identical(toupper(e$from %||% ""), "ADSL")) {
          e$where <- tfl_r(.tpl_and(e$where, s))
        } else {
          sid <- .tpl_subj_id()
          if (!sid %in% ids) {
            res <- c(res, list(list(id = sid,
                                    from = "ADSL", population = p, where = tfl_r(s))))
            ids <- c(ids, sid)
          }
          e$population <- NULL
          e$subjects_in <- sid
        }
      }
      res <- c(res, list(e))
    }
    out$ard$analysis_data <- res
  }
  st <- out$data$steps
  if (is.list(st) && length(st) && !inherits(st, "tfl_r") &&
      all(vapply(st, is.list, NA))) {
    kinds <- vapply(st, function(x) x$step %||% "", "")
    j <- which(kinds == "join" & vapply(st, function(x) identical(x$how, "semi") &&
      identical(toupper(x$dataset %||% ""), "ADSL"), NA))
    if (length(j)) {
      st[[j[1L]]]$where <- .tpl_and(st[[j[1L]]]$where, s)
    } else {
      # (after the read: a figure whose data is its ARD has none)
      at <- match("read", kinds, nomatch = 0L)
      if (at > 0L) st <- append(st, list(list(step = "join", dataset = "ADSL", where = s,
                                              by = "USUBJID", how = "semi")), at)
    }
    out$data$steps <- st
  }
  # a listing has no analysis set: the records of ADSL's subjects the
  # subset keeps, a semi join after its own condition -- piped onto its
  # records row (its `then`, spec 9-3: a listing's records are its data
  # row); a records map of its own (not a table of records that reads an
  # analysis data of the ARD: its subjects are narrowed above), its rework
  e <- tryCatch(str2lang(s), error = function(err) NULL)
  w <- if (!is.null(e)) paste(vapply(.and_parts(e), .expr_text, ""), collapse = ", ") else s
  join <- paste0(
    "dplyr::inner_join(\n",
    "    adsl |> dplyr::filter(", w, ") |> dplyr::select(USUBJID),\n",
    "    by = \"USUBJID\",\n",
    "    relationship = \"many-to-one\"\n",
    "  )")
  ad <- out$ard$analysis_data
  rec <- if (identical(out$data$source, "dataset") && length(out$data[["data"]]) && length(ad)) {
    match(as.character(out$data[["data"]]), vapply(ad, function(e) e$id %||% "", ""))
  } else NA_integer_
  if (!is.na(rec) && is.null(ad[[rec]]$population) && is.null(ad[[rec]]$subjects_in)) {
    thn <- .na_scalar(unlist(ad[[rec]]$then))
    ad[[rec]]$then <- tfl_r(if (is.na(thn)) join else paste0(thn, " |>\n", join))
    out$ard$analysis_data <- ad
  } else if (identical(out$data$source, "dataset") && is.null(out$data[["data"]])) {
    out$data$steps <- c(out$data$steps, list(tfl_r(paste0(
      "# the subjects of the subset (ADSL)\ndata <- data |>\n  ", join))))
  }
  out
}

# Is a template `demog` or a variant made from it (stf_t02_demog, a company's)?
.tpl_is_demog <- function(name) {
  for (i in 1:20) {
    if (identical(name, "demog")) return(TRUE)
    t <- get0(name, envir = .tpl_registry, inherits = FALSE)
    if (is.null(t) || is.null(t$from)) return(FALSE)
    name <- sub("^[.]base[.]", "", t$from)
  }
  FALSE
}


# A code list as rows of value / label (a program's named or plain vector
# of codes too)
.tpl_cl_rows <- function(cl) {
  if (!is.character(cl)) return(cl)
  val <- names(cl) %||% unname(cl)
  lapply(seq_along(cl), function(i) list(value = val[[i]], label = unname(cl)[[i]]))
}
