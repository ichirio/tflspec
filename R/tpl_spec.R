# A report written as a template SPEC: its YAML file's
#
#   template:
#     name: demog
#     args: {continuous: AGE, ...}
#
# (or `analysis: {...}` -- what is computed -- and `content: {...}` -- how it is
# shown -- in place of the flat `args:`, or beside it)
#
# with `analysis:` / `data:` / `content:` holding only what the report adds or
# changes.  tfl_resolve_output() puts the template's items between the
# study's layers (defaults, patterns) and the report's own; the program is
# the template's call (A, tfl_content_code()) with the study's and the
# report's lines after it; tfl_template_to_spec() writes the items into
# the file instead (B).  (A figure designer's `template: km_simple`, a
# name, is something else: a template SPEC is a map with `name`.)

# The report's template SPEC, or NULL
.tpl_spec_of <- function(output) {
  t <- output$template
  if (!is.list(t) || is.null(t$name)) return(NULL)
  # (a figure design's preset, not a template SPEC: the design's own)
  if (.fig_preset_named(t)) return(NULL)
  if (!is.character(t$name) || length(t$name) != 1L || !nzchar(t$name)) {
    .ard_stop(sprintf("%s: `template: name:` is one template's name.", output$id))
  }
  list(name = t$name, args = .tpl_spec_args(t))
}

# A template SPEC's arguments as one list (`t`, a tfl_output's `template:`,
# .tpl_spec_in(): `args`, and any argument beside `name`)
.tpl_spec_args <- function(t) {
  # (the report's fields, not the template's arguments: canon 1.32)
  for (k in intersect(c("extends", "style"), names(t))) {
    .ard_stop(sprintf(paste0("template %s: `%s` is not an argument of a template: name the ",
                             "report's style as its template (`<series>/<style>`)."), t$name, k))
  }
  # (a registered template's analysis part is `analysis:`; a template
  # file's `ard`, above, is its own parameter of that name)
  if ("ard" %in% names(t) && !.tpl_is_file_name(t$name)) {
    .old_form_stop("template_ard", sprintf("template %s", t$name))
  }
  c(as.list(t[["args"]] %||% list()), t[setdiff(names(t), c("name", "args"))])
}

# The key a template SPEC writes each part of a template's registry entry
# (`parts`: `ard`, `content`) under: the analysis step's is `analysis:`
# (canon 11-15), the registry's name of it `ard`
.tpl_part_keys <- c(ard = "analysis", content = "content")

# Is a template's name a template file's (`<series>/<template>`), not a
# registered template's?
# A report's several templates (canon 12-08: `template: name:` a list of
# definitions of one series whose steps do not overlap, as several
# `extends:`) kept as one name, "<series>/<a>+<b>": every reader of a
# report's template name reads one; the file writes the list again
# (.tpl_name_out()).  `x` as read: one name, or a list or vector of names.
.tpl_name_in <- function(x, who = "template: name:") {
  if (is.list(x) && !is.object(x) && is.null(names(x)) && length(x) &&
      all(vapply(x, function(e) is.character(e) && length(e) == 1L, NA))) {
    x <- unlist(x, use.names = FALSE)
  }
  if (!is.character(x) || length(x) < 2L) return(x)
  if (anyNA(x) || !all(grepl("^[^/+]+/[A-Za-z][A-Za-z0-9_]*$", x)) || anyDuplicated(x)) {
    stop(sprintf(paste0("%s: `template: name:` lists the definitions the report folds on, each ",
                        "<series>/<definition> once ([<series>/<page style>, ",
                        "<series>/<look style>]), not %s."),
                 who, paste(x, collapse = ", ")), call. = FALSE)
  }
  s <- unique(sub("/.*$", "", x))
  if (length(s) != 1L) {
    stop(sprintf(paste0("%s: `template: name:` lists definitions of one series (a series is ",
                        "closed); it names %s."), who, paste(s, collapse = " and ")), call. = FALSE)
  }
  paste0(s, "/", paste(sub("^[^/]*/", "", x), collapse = "+"))
}

# The definitions a template name names: itself, or each of a report's
# several (.tpl_name_in()), "<series>/<definition>"
.tpl_name_parts <- function(name) {
  name <- .tpl_name_in(name)
  if (!is.character(name) || length(name) != 1L || is.na(name) || !grepl("+", name, fixed = TRUE)) {
    return(name)
  }
  paste0(sub("/.*$", "", name), "/", strsplit(sub("^[^/]*/", "", name), "+", fixed = TRUE)[[1L]])
}

# A template name as the report's file writes it: one name, or the list
.tpl_name_out <- function(name) {
  p <- .tpl_name_parts(name)
  if (length(p) > 1L) as.list(p) else name
}

.tpl_is_file_name <- function(name) {
  # (a report's several, as written: a list of names)
  if (is.list(name) || length(name) > 1L) name <- tryCatch(.tpl_name_in(name), error = function(e) NA)
  is.character(name) && length(name) == 1L && !is.na(name) && grepl("/", name, fixed = TRUE)
}

# A template's source datasets (SR1285, SR1286): its params that pick one of
# the study's datasets (`choices: study_data`; `from` in tflspec's series),
# by name, each its default as a report of `study` takes it (`!series` /
# `!study` worked out); one with no default, or a `!fixed` one, which a
# report cannot write, is left out.  `study`: a tfl_study_spec, a study
# folder or NULL (the series folders).  Empty for a template that has none
# or cannot be read (reading the report says so).
.tpl_source_defaults <- function(name, study = NULL) {
  if (!.tpl_is_file_name(name)) return(list())
  tryCatch(.tpl_source_of(.tpl_defaults(name, study)), error = function(e) list())
}

# ... of a template's defaults (`d`, .tpl_defaults())
.tpl_source_of <- function(d) {
  src <- d$defs$name[vapply(d$defs$choices, identical, NA, "study_data")]
  out <- lapply(d$defaults[src], function(v) {
    if (is.character(v) && !inherits(v, "tfl_unset") && !isTRUE(attr(v, "fixed"))) as.character(v)
  })
  out[lengths(out) == 1L]
}

# A report's `template:` (a tfl_output's, `list(name, args)`, or a file's,
# the arguments beside `name`) with its source datasets written: those it
# gives no value for (none, or `~`) at their defaults, first after `name`
# (a report file's order: its datasets, then the rest)
.tpl_source_in <- function(t, study = NULL) {
  if (!is.list(t) || is.null(t$name)) return(t)
  src <- .tpl_source_defaults(t$name, study)
  # (the arguments beside `name`, a file's form, else the list `args`)
  beside <- length(setdiff(names(t), c("name", "args"))) > 0L
  args <- if (beside) t[setdiff(names(t), "name")] else as.list(t[["args"]])
  src <- src[!names(src) %in% names(args)[!vapply(args, is.null, NA)]]
  if (!length(src)) return(t)
  args <- .tpl_source_first(args, src)
  if (beside) return(c(t["name"], args))
  t$args <- args
  t
}

# Arguments with the source datasets they lack (`src`): first, or beside the
# `from` they give
.tpl_source_first <- function(args, src) {
  args <- args[setdiff(names(args), names(src))]
  at <- match("from", names(args), nomatch = 0L)
  append(args, src, after = at)
}

# A template file's own parameter names (a key of a section's name that is
# one of them is that parameter, not the section): the study's copy first,
# else the series folders'; none when it cannot be read
.tpl_file_params <- function(name, study_dir = NULL) {
  y <- NULL
  if (!is.null(study_dir)) y <- tryCatch(.template_read(name, study_dir), error = function(e) NULL)
  if (is.null(y)) y <- tryCatch(.template_read(name), error = function(e) NULL)
  names(y$params)
}

# A report's template arguments (`t`, its `template:`, as a file writes it
# or as a tfl_output holds it, .tpl_spec_in()): `args`, the arguments as one
# list (directly under `template:` and under `args`); `where`, each one's
# place (`""`: directly under `template:`, the one form); `dup`, none.
# `own`, `name`, `study_dir`: kept for the callers.
.tpl_args_placed <- function(t, own = NULL, name = t$name, study_dir = NULL) {
  args <- c(as.list(t[["args"]] %||% list()), t[setdiff(names(t), c("name", "args"))])
  list(args = args, where = stats::setNames(rep("", length(args)), names(args)), dup = character())
}

# A report's `template:` (`t`, as a tfl_output holds it) with its argument
# `arg` set to `value` (NULL takes it away), in its one list `args`
.tpl_arg_put <- function(t, arg, value, study_dir = NULL) {
  a <- .tpl_args_placed(t)$args
  if (is.null(value)) a[[arg]] <- NULL else a[arg] <- list(value)
  out <- list(name = t$name)
  if (length(a)) out$args <- a
  out
}

# Is a `template: {name: }` a figure design's preset (tfl_fig_templates():
# box_by_visit, swimmer_full ...) rather than a template SPEC?  An agent
# writes the preset instructions-figure.md lists in the template SPEC's
# form; a template SPEC names a series template
.fig_preset_named <- function(t) {
  if (!is.list(t) || !is.character(t$name) || length(t$name) != 1L) return(FALSE)
  # (a series template, `<series>/<template>`, is no preset: the catalog
  # is not built for it)
  if (grepl("/", t$name, fixed = TRUE)) return(FALSE)
  t$name %in% tfl_fig_templates()$template
}

.tpl_study_read1 <- function(key, output = NULL, study = NULL, range = NULL) {
  root <- sub("[.].*$", "", key)
  path <- strsplit(sub("^[^.]*[.]", "", key), ".", fixed = TRUE)[[1L]]
  down <- function(x, path) {
    for (k in path) {
      if (!is.list(x) || !k %in% names(x)) return(NULL)
      x <- x[[k]]
    }
    x
  }
  switch(root,
    output = {
      # (the report's analysis set: the one reader's, .report_set() -- its
      # data's `population`, its subjects rows', `common:` last, A2-T)
      v <- if (identical(path, c("common", "population")) && is.list(output)) {
        .report_set(output)
      } else down(output, path)
      # (none when the report names none: NA is tfl_output()'s "not given")
      if (length(v) == 1L && !is.na(v)) v
    },
    settings = down(study$study$settings, path),
    figure_style = .tpl_fig_style_read(path, study),
    km = .tpl_km_style_value(path[1L]),
    {
      # (the range is merged already: an `!unset` in it took the value away;
      # no range given: the study's series' style_table cards, P5 --
      # never defaults.yml)
      items <- range %||% if (!is.null(study)) .tpl_ref_range(NULL, study)$content
      if (inherits(items, "tfl_r") || !length(items)) return(NULL)
      hit <- Filter(function(it) identical(it$fn, root) && !is.null(down(it$args, path)), items)
      if (length(hit)) down(hit[[length(hit)]]$args, path) else NULL
    })
}

# The package's own series: the one a study with no folder reads
# (.report_fold_series(); a study with a folder reads its one copied series,
# Q-A) and the series .style_def_page() and .style_def_names() read when
# given none
.style_series_default <- "tflspec_v1"

# The complete page of the style definition `name` of the series `series`
# (NULL: .style_series_default): its definition's chain read in the
# study's copy of the series when the study has the file (`study_dir`),
# else in the series folders (tfl_series_dir(), the package's own): the
# page its chain folds; NULL when the series has no style definition of
# that name (a layout is none: .tpl_is_style_def())
.style_def_page <- function(name, series = NULL, study_dir = NULL) {
  if (!is.character(name) || length(name) != 1L || is.na(name) || !grepl("^[A-Za-z][A-Za-z0-9_]*$", name)) {
    return(NULL)
  }
  series <- series %||% .style_series_default
  sd <- if (is.character(study_dir) && length(study_dir) == 1L && !is.na(study_dir) &&
            file.exists(.series_template_file(file.path(.study_series_root(study_dir), series),
                                               name))) study_dir
  tpl <- paste0(series, "/", name)
  f <- tryCatch(.template_file(tpl, sd), error = function(e) NULL)
  if (is.null(f)) return(NULL)
  def <- .tpl_def(tpl, sd)
  if (!identical(attr(def, "style"), name)) return(NULL)
  .page_set_read(list(page = def$page), sprintf("the style %s of series %s", name, series))
}

#' A template report written out as its items
#'
#' Writes out what a report's template (`template: {name, args}` in its
#' YAML file) makes, as the report's own items: the report that comes back
#' prints the same as the template report.  Its `template:` names only the
#' style, the one in its template's chain
#' (`<series>/page_standard+style_table`, `<series>/page_small`
#' ...).  The report then writes, as its own blocks,
#' everything where the template report differs from
#' that style alone: each card the style has not, or has with other
#' arguments (with its `id:`; a creator card, the arguments that differ,
#' an argument the style's has and the template report's has not as
#' `!unset`), a style's card of an `id:` the template report has not as
#' `- <fn>: !unset`; each page key and band line that differs, one the
#' style sets and the template report has not as `!unset`; its data and
#' analysis rows.  Each item the template made keeps the mark
#' `from = "template:<name>"`.  The report then has its own cards: later
#' changes of the template do not reach it.  The style is read in the
#' study's copy of the series (`tflplanner::tfl_copy_templates()`).
#'
#' @param output A `tfl_output` as read from its file ([tfl_read_output()]).
#' @param study Its study ([tfl_read_study_spec()]).
#' @return The `tfl_output`, unresolved: write it with [tfl_write_output()].  A report with no template comes back
#'   as it is.  A template that is not a series' (`<series>/<name>`) is an
#'   error.
#' @examples
#' d <- system.file("extdata", "spec-yaml", package = "tflspec")
#' s <- tfl_read_study_spec(d)
#' o <- tfl_output("T-9", "table",
#'                 template = list(name = "tflspec_v1/t_summary", population = "SAF",
#'                                 by = "TRT01A", continuous = "AGE"))
#' b <- tfl_template_to_spec(o, s)
#' b$template$name
#' vapply(b$content, function(it) it$fn, "")
#' @export
tfl_template_to_spec <- function(output, study) {
  if (!inherits(output, "tfl_output")) .ard_stop("tfl_template_to_spec(): `output` is a tfl_output.")
  if (!inherits(study, "tfl_study_spec")) .ard_stop("tfl_template_to_spec(): `study` is a tfl_study_spec.")
  ts <- .tpl_spec_of(output)
  if (is.null(ts)) return(output)
  # A, the template report: its rows as a report SPEC, its fold's cards and
  # page, and the style it folds on
  if (!.tpl_is_file_name(ts$name)) .report_not_series_stop(output, ts$name, "tfl_template_to_spec()")
  a <- .to_spec_series_tpl(output, study)
  # B: A's rows, and what A's fold has that the style's fold has not (one
  # rule for every template, canon 11-10 :394, 12-01 :530 (3))
  .to_spec_over_style(a$out, a$style, study)
}

# A report on a series template as a report SPEC: what tfl_template_resolve()
# makes of it, with the study's settings (its cards and page A's fold), and
# the style its template's chain folds on (`attr(, "style")` of the chain;
# a chain with no style: its kind's standard_<kind>)
.to_spec_series_tpl <- function(output, study) {
  # (a code list the report gives as a reference to the study's, `{list: ARMS}`
  # or `{list: ARMS, codes: [...]}`: its rows to the resolver, as the report's
  # fold gives them, so the ARD compares the groups the table has; the sheets
  # keep the reference itself)
  rows <- output
  rows$codelists <- .codelists_refs(output$codelists, study$codelists, output$id, "tfl_template_to_spec()")
  out <- .tr_resolve_of(rows, study)
  if (!is.null(output$codelists)) out$codelists <- output$codelists
  # a figure template's content function card (`- km_curves: {...}`): its
  # arguments as the call takes them (an `!unset` one the function reads as
  # NULL written NULL, .fig_content_key())
  key <- .fig_content_key(out)
  if (!is.null(key)) {
    if (inherits(out$content[[1L]], "tfl_item")) out$content[[1L]]$args <- key$args else
      out$content[[1L]][[key$name]] <- key$args
  }
  series <- sub("/.*$", "", output$template$name)
  style <- attr(.tpl_def(output$template$name, .report_fold_dir(study, series)), "style")
  if (is.na(style)) style <- .kind_style(out$kind)
  list(out = out, style = paste0(series, "/", style))
}

# B over its style (`style`, "<series>/<name>"): A's cards and page (`out`)
# as what differs from the style's fold, the style named.  A content of
# objects: each placed object of the report's kind, whose items the fold
# lays the style's cards under.
.to_spec_over_style <- function(out, style, study) {
  kind <- out$kind %||% "table"
  sb <- .series_style_below(study, style, kind, out$id)
  if (!inherits(out$content, "tfl_r")) {
    if (.content_cards(out$content, kind)) {
      placed <- .placed_objects(out)
      out$content <- lapply(out$content, function(card) {
        if (!.content_is_object(card) || !card$fn %in% placed ||
            !identical(.card_kind(card, kind), kind)) return(card)
        card$items <- .to_spec_cards(card$items, sb$content, out$id, style)
        card
      })
    } else {
      out$content <- .to_spec_cards(out$content, sb$content, out$id, style)
    }
  }
  out$page <- .to_spec_page(out$page, sb$page)
  out$template <- list(name = style)
  out
}

# Two values the same (a number read as an integer or a double alike)
.to_spec_same <- function(x, y) identical(x, y) || isTRUE(all.equal(x, y))

# Which card of the style's (`s`, cards as written) each card of A's (`a`)
# is, by R/tpl_chain.R's rules: a card of an `id:` the style's of that id,
# a creator the style's of that function, a card of no id one of the
# style's of its function and no id -- the same one first, then in order.
# A card of no id that none of those is, is the style's card of its
# function with an `id:` no card of A's names: a fold that merges by
# function (a registry template's, R/spec_study.R .merge_content()) keeps
# the card and not its id.  NA: none.
.to_spec_match <- function(a, s) {
  info <- function(cards) {
    fn <- vapply(cards, function(card) {
      f <- .tpl_card_fn(card)
      if (is.na(f)) "" else .schema_fn_name(f)
    }, "")
    list(fn = fn, id = .tpl_card_ids(cards), cr = fn %in% .tpl_creators())
  }
  ai <- info(a)
  si <- info(s)
  hit <- rep(NA_integer_, length(a))
  for (i in seq_along(a)) {
    if (!is.na(ai$id[i])) {
      hit[i] <- match(ai$id[i], si$id)
    } else if (ai$cr[i] && nzchar(ai$fn[i])) {
      hit[i] <- match(ai$fn[i], ifelse(si$cr, si$fn, NA_character_))
    }
  }
  free_s <- which(is.na(si$id) & !si$cr)
  free_a <- which(is.na(ai$id) & !ai$cr)
  for (f in unique(ai$fn[free_a])) {
    fa <- free_a[ai$fn[free_a] == f]
    fs <- free_s[si$fn[free_s] == f]
    for (i in fa) {
      same <- fs[vapply(fs, function(j) .to_spec_same(a[[i]], s[[j]]), NA)]
      if (length(same)) {
        hit[i] <- same[1L]
        fs <- setdiff(fs, same[1L])
      }
    }
    for (i in fa[is.na(hit[fa])]) {
      if (!length(fs)) break
      hit[i] <- fs[1L]
      fs <- fs[-1L]
    }
  }
  # (the style's cards of an id A names not: the card of A's function that
  # its fold kept without the id, in order)
  free_id <- which(!is.na(si$id) & !si$cr & !si$id %in% ai$id)
  for (i in free_a[is.na(hit[free_a])]) {
    j <- free_id[si$fn[free_id] == ai$fn[i] & !free_id %in% hit]
    if (length(j)) hit[i] <- j[1L]
  }
  hit
}

# A's cards (`items`) as what differs from the style's fold (`below`, its
# cards as items): a card the style's fold has not, or has with other
# arguments, written (with its `id:`); a creator or a card of no id that
# the style has otherwise, the arguments that differ (a creator's argument
# the style's has and A's has not, `!unset`); the style's card of an `id:`
# A has not, `- <fn>: !unset`.  What a card of no id cannot say (an
# argument taken away, a card A has not) stops, naming the card.
.to_spec_cards <- function(items, below, id, style) {
  a <- .items_to_list(items)
  s <- .items_to_list(below)
  hit <- .to_spec_match(a, s)
  cant <- function(fn, what) {
    stop(sprintf(paste0("tfl_template_to_spec(): %s: the style %s's card %s has no `id:`, and %s; ",
                        "give the card an `id:` in the style to write the report out."),
                 id, style, fn, what), call. = FALSE)
  }
  out <- list()
  for (i in seq_along(a)) {
    k <- hit[i]
    if (is.na(k)) {
      out <- c(out, list(items[[i]]))
      next
    }
    fn <- .tpl_card_fn(a[[i]])
    sid <- .tpl_card_ids(s[k])
    if (is.na(.tpl_card_ids(a[i])) && !is.na(sid)) {
      # (the style's card of an id, kept by A's fold without it: the same
      # arguments, nothing; else A's card whole under that id, which
      # replaces the style's)
      if (.to_spec_same(a[[i]][[fn]], s[[k]][[.tpl_card_fn(s[[k]])]])) next
      it <- items[[i]]
      it$id <- sid
      out <- c(out, list(it))
      next
    }
    if (.to_spec_same(a[[i]], s[[k]])) next
    if (!is.na(.tpl_card_ids(a[i]))) {
      out <- c(out, list(items[[i]]))
      next
    }
    av <- a[[i]][[fn]]
    sv <- s[[k]][[.tpl_card_fn(s[[k]])]]
    is_args <- function(x) is.list(x) && !is.object(x) && (!length(x) || !is.null(names(x)))
    creator <- .schema_fn_name(fn) %in% .tpl_creators()
    if (!is_args(av) || !is_args(sv)) {
      if (creator) {
        out <- c(out, list(items[[i]]))
        next
      }
      cant(fn, "the template report's card of that function differs from it")
    }
    gone <- setdiff(names(sv), names(av))
    if (length(gone) && !creator) {
      cant(fn, sprintf("the template report's card of that function has not its %s",
                       paste(gone, collapse = ", ")))
    }
    it <- items[[i]]
    diff <- names(av)[!vapply(names(av), function(n) .to_spec_same(av[[n]], sv[[n]]), NA)]
    it$args <- it$args[intersect(names(it$args), diff)]
    for (g in gone) it$args[g] <- list(tfl_unset())
    out <- c(out, list(it))
  }
  for (j in setdiff(seq_along(s), hit)) {
    sid <- .tpl_card_ids(s[j])
    fn <- .tpl_card_fn(s[[j]])
    if (is.na(sid)) cant(if (is.na(fn)) "(not one function)" else fn, "the template report's fold has not that card")
    u <- tfl_item(fn, list())
    u$unset <- TRUE
    u$id <- sid
    out <- c(out, list(u))
  }
  out
}

# A's page (`page`, folded) as what differs from the style's page (`below`):
# a setting's argument, a band's block, line or cell that differs, written;
# one the style has and A has not, `!unset` (canon 11-10 :394; 12-01 Q-E: a
# report's page may take away a style's line)
.to_spec_page <- function(page, below) {
  norm <- function(p) {
    p <- .drop_unset(.page_old_format_check(p %||% list()))
    if (!is.list(p) || !length(p)) return(list())
    for (b in intersect(names(p), .page_bands)) {
      v <- p[[b]]
      if (!is.list(v) || inherits(v, "tfl_unset")) next
      v <- .page_lines_norm(v)
      for (k in intersect(names(v), .page_blocks)) v[[k]] <- .page_lines_norm(v[[k]])
      p[[b]] <- v
    }
    p
  }
  .to_spec_map_diff(norm(page), norm(below))
}

.to_spec_map_diff <- function(a, s) {
  out <- list()
  for (k in union(names(a), names(s))) {
    av <- a[[k]]
    sv <- s[[k]]
    if (is.null(av)) {
      out[k] <- list(tfl_unset())
      next
    }
    if (!is.null(sv) && .to_spec_same(av, sv)) next
    if (.is_map(av) && .is_map(sv)) {
      d <- .to_spec_map_diff(av, sv)
      if (length(d)) out[k] <- list(d)
      next
    }
    out[k] <- list(av)
  }
  out
}

# A template's parameters a report gives: those marked hidden left out
.tpl_shown <- function(params) Filter(function(p) !isTRUE(p$hidden), params)
