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
# form; a name the registry has is the template SPEC's -- unless both have
# it (forest_hr, mean_se, mean_ci) and it is written without the `args`
# the template SPEC needs: that can only be the preset
.fig_preset_named <- function(t) {
  if (!is.list(t) || !is.character(t$name) || length(t$name) != 1L) return(FALSE)
  # (a series template, `<series>/<template>`, is no preset: the catalog
  # is not built for it)
  if (grepl("/", t$name, fixed = TRUE)) return(FALSE)
  if (!t$name %in% tfl_fig_templates()$template) return(FALSE)
  if (!exists(t$name, envir = .tpl_registry, inherits = FALSE)) return(TRUE)
  need <- Filter(function(p) isTRUE(p$required), get0(t$name, envir = .tpl_registry, inherits = FALSE)$params)
  # (its arguments as read, `args`, or as a file writes them, beside `name:`)
  given <- c(names(t$args), setdiff(names(t), c("name", "args")))
  length(need) > 0L && !any(names(need) %in% given)
}

# The study standard's value of a parameter that says where it is
# (tfl_param(study = <key>)): the one reader, for any key, with no table of
# keys.  `settings.<name>` is study.yml's `settings:`; `figure_style.<key>`
# (or `figure_style.<type>.<key>`) is defaults.yml's `figure_style:` over
# tflspec's built-in one; `output.<field>` is the report's own field;
# `km.<key>` is the company's figure style (until the Kaplan-Meier batch);
# any other first part is a verb: `<verb>.<argument>[.<name>]` is that
# argument of the verb's item in the reference's range (`range`: the report's
# layers' content merged, the style set's and the content step's files';
# none for a report whose content step lays nothing), else -- a template
# not yet migrated -- of the last item of the verb in spec/defaults.yml's
# `content:` (a part further down is a name in it).  The company's files are
# not read.  NULL when the study has none.
.tpl_study_read <- function(key, output = NULL, study = NULL, range = NULL) {
  .tpl_study_find(key, output, study, range)$value
}

# A reference may name several keys: they are read in order, the first the
# study has wins.  The key found (NA when none) and its value (NULL when none)
.tpl_study_find <- function(keys, output = NULL, study = NULL, range = NULL) {
  for (k in keys) {
    v <- .tpl_study_read1(k, output, study, range)
    if (!is.null(v)) return(list(key = k, value = v))
  }
  list(key = NA_character_, value = NULL)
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

# A template whose data stage is the report's (its data-stage parameters
# hidden): the report says it in its own
# `data:` steps -- they read the data, and a dataset of parameters (all but
# ADSL) is kept to one (a param step, or a filter on PARAMCD).  Without
# them the figure would be of every record: no report, so an error.
.tpl_data_said <- function(t, output, id) {
  hid <- Filter(function(p) isTRUE(p$hidden) && identical(p$step, "data"), t$params)
  if (!length(hid) || is.null(output)) return(invisible(TRUE))
  steps <- output$data$steps %||% list()
  kind <- vapply(steps, function(st) if (is.list(st)) as.character(st$step %||% "") else "", "")
  how <- "data: {steps: [{step: read, dataset: ADTTE}, {step: param, value: <PARAMCD>}]}"
  if (!"read" %in% kind) {
    .ard_stop(sprintf(paste0("%s: template %s: the report says its data in its own `data:` steps ",
                             "-- read, the analysis set, the parameter (%s)."), id, t$name, how))
  }
  # (a read of the report's analysis data: its dataset the one it is made
  # from, its parameter kept when a condition on its way says PARAMCD)
  ad <- output$ard$analysis_data %||% list()
  ad_said <- character()
  ad_root <- function(id) {
    seen <- character()
    repeat {
      e <- Filter(function(a) identical(a$id, id), ad)
      if (!length(e) || id %in% seen) return("")
      seen <- c(seen, id)
      if (grepl("PARAMCD", paste(as.character(e[[1L]]$where %||% ""), collapse = " "), fixed = TRUE)) {
        ad_said <<- c(ad_said, id)
      }
      from <- as.character(e[[1L]]$from %||% "")
      if (!from %in% vapply(ad, function(a) as.character(a$id %||% ""), "")) return(from)
      id <- from
    }
  }
  reads <- toupper(vapply(steps[kind == "read"], function(st) {
    dd <- .fig_read_data(st)
    if (!is.null(dd)) ad_root(dd) else as.character(st$dataset %||% "")
  }, ""))
  on_param <- "param" %in% kind || length(ad_said) > 0L ||
    any(vapply(steps[kind == "filter"], function(st)
      grepl("PARAMCD", paste(as.character(st$expr %||% ""), collapse = " "), fixed = TRUE), NA))
  if (any(reads != "ADSL") && !on_param) {
    .ard_stop(sprintf(paste0("%s: template %s: its `data:` steps read %s but keep no parameter: ",
                             "add {step: param, value: <PARAMCD>} (the parameter is what the ",
                             "report is of)."), id, t$name, paste(unique(reads[reads != "ADSL"]),
                                                                   collapse = ", ")))
  }
  invisible(TRUE)
}

# The template SPEC's arguments with the study's defaults: a parameter the
# SPEC does not give takes the study's value (tfl_param(study = )); one it
# gives over a different study value says so (a message).  Returns the
# arguments, the names the study gave, their keys and each parameter's
# route (.tpl_param_route()).  `range`: the reference's range
# (.tpl_study_read()).
.tpl_study_args <- function(t, args, id, output = NULL, study = NULL, range = NULL) {
  # (a parameter the template hides is not the report's: its look)
  hidden <- intersect(names(args), names(Filter(function(p) isTRUE(p$hidden), t$params)))
  stage <- hidden[vapply(hidden, function(k) identical(t$params[[k]]$step, "data"), NA)]
  if (length(stage)) {
    .ard_stop(sprintf(paste0("%s: template %s's %s: the data stage, the report's own `data:` ",
                             "steps (read, the analysis set's join, param, filter), not ",
                             "arguments under `template:`."),
                      id, t$name, paste(sQuote(stage, FALSE), collapse = ", ")))
  }
  if (length(hidden)) {
    .ard_stop(sprintf(paste0("%s: template %s takes %s from the study standard, not from ",
                             "the arguments written under `template:`; a figure setting (`plot:`: the title, axes, legend, theme, palette, ",
                             "base_size, and the Kaplan-Meier types' risk_title) is set there; ",
                             "the rest is the study's figure style."),
                      id, t$name, paste(sQuote(hidden, FALSE), collapse = ", ")))
  }
  .tpl_data_said(t, output, id)
  # the template's set parameter (A2-T): the report's set when the report
  # does not give it (its data map's, until `common` goes its `common:
  # population`); another set there stops (written twice)
  args <- .tpl_set_fill(args, .tpl_set_param_of(t, hidden = TRUE), output, id)
  # a template with a `style` parameter: the report's `style:` field is its value
  # when the SPEC does not give one
  if ("style" %in% names(t$params) && !"style" %in% names(args) && length(output$style) == 1L &&
      !is.na(output$style)) {
    args$style <- output$style
  }
  # (what the report gives: its arguments, its `style:` field)
  given <- args
  from_study <- character()
  found <- list()
  for (p in t$params) {
    if (is.null(p$study)) next
    hit <- .tpl_study_find(p$study, output, study, range)
    v <- hit$value
    if (is.null(v)) next
    if (!p$name %in% names(args)) {
      args[[p$name]] <- v
      from_study <- c(from_study, p$name)
      found[[p$name]] <- hit$key
    } else if (!identical(args[[p$name]], v)) {
      message(sprintf("%s: template %s's %s overrides the study standard (%s).",
                      id, t$name, p$name, hit$key))
    }
  }
  keys <- stats::setNames(vapply(from_study, function(k) found[[k]], ""), from_study)
  route <- vapply(t$params, function(p) {
    .tpl_param_route(p, if (p$name %in% names(given)) given[p$name], keys[p$name])
  }, "")
  list(args = args, study = from_study, keys = keys, route = stats::setNames(route, names(t$params)))
}

# A template whose set holds its `extends` (tfl_template(extends = )): one
# layer order, the study's layers under the template's items (canon 1.27,
# .tpl_layers_below()).  A template not yet migrated (`extends` NULL) keeps
# the old order until its batch.  A variant is not migrated.
.tpl_layered <- function(name) {
  t <- tryCatch(.tpl_get(name, ".tpl_layered()"), error = function(e) NULL)
  !is.null(t$extends)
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

# The style sets a registry template holds as its own (plan 21.7): by
# template, by name, each written as a set (`content:` and a complete
# `page:`).  stf_t02_demog's `stf_t02`: FDA STF IG v2.0, section 2.1.2,
# Table 2's look (not an FDA format), a landscape page with no running
# header or footer; its `style` parameter is fixed to it.
.tpl_own_style_yaml <- list(
  stf_t02_demog = c(stf_t02 = paste(
    "content:",
    "  - plan_style:",
    "      font: Arial",
    "      font_size_half_points: 16",
    "      header_bold: true",
    "      header_align: right",
    "      align: right",
    "      border_header: {fn: rtf_border, args: {top: true, bottom: true}}",
    "      border_last_row: {fn: rtf_border, args: {bottom: true}}",
    "      border_group: {fn: rtf_border, args: {bottom: true}}",
    "  - plan_cell_style: {cols: row_label, align: left}",
    "page:",
    "  rtf_page: {orientation: landscape}",
    sep = "\n")))

# A registry template's own set `name` as a layer, its page complete; NULL
# when no registry template holds one of that name.  The template's own
# first (`template`); else the set of that name a registry template holds,
# for any report -- a report SPEC tfl_template_to_spec() wrote from
# stf_t02_demog names it, and a report written as the template report
# resolves the same (the name is the registry template's, never a study's).
.tpl_own_style <- function(template, name) {
  if (!is.character(name) || length(name) != 1L || is.na(name)) return(NULL)
  if (!is.character(template) || length(template) != 1L || is.na(template) ||
      !name %in% names(.tpl_own_style_yaml[[template]])) {
    has <- names(Filter(function(s) name %in% names(s), .tpl_own_style_yaml))
    if (!length(has)) return(NULL)
    template <- has[[1L]]
  }
  y <- .tpl_own_style_yaml[[template]][name]
  if (is.null(y) || is.na(y)) return(NULL)
  y <- yaml::yaml.load(y[[1L]], handlers = .yaml_handlers())
  l <- .layer_from_list(list(content = y$content), paste0("style:", name))
  l$page <- .page_set_read(list(page = y$page), sprintf("template %s's set %s", template, name))
  l
}

# The template expanded for a report: its arguments with the study's
# defaults and the report's own code lists (`codelists`).  `lb`: what lies
# below the report (.registry_below()).  Its references read the folded
# cards of the report's style (`lb$range`, P5); a template with an
# `extends` in its set folds the study's stub over that range, one not yet
# migrated over the layer's content.
.tpl_expand_for <- function(output, study, lb, codelists, warn = TRUE) {
  ts <- .tpl_spec_of(output)
  t <- .tpl_get(ts$name, sprintf("%s: template:", output$id))
  if (warn) .tpl_plot_unused_warn(t, output)
  layered <- !is.null(t$extends)
  base <- if (layered) lb$range %||% list() else lb$acc$content
  sa <- .tpl_study_args(t, ts$args, output$id, output, study, range = lb$range)
  sa$args <- .tpl_plot_axis_args(t, sa$args, output$plot)
  x <- tfl_template_expand(ts$name, sa$args, codelists = codelists,
                           population = study$data$populations)
  .tpl_den_known(t, sa$args, x, output)
  if (!identical(t$kind, output$kind)) {
    .ard_stop(sprintf("%s: template %s makes a %s; the report is a %s.",
                      output$id, ts$name, t$kind, output$kind))
  }
  # a table's making card first (canon 12-01), when neither the template nor
  # the study's layers write one
  x$content <- .making_cards_first(x$content, below = base)
  x$content <- .tpl_stub_first(x$content, base)
  list(name = ts$name, args = sa$args, study = sa$study, study_keys = sa$keys, x = x,
       layered = layered, route = sa$route, t = t,
       strip = if (layered) .tpl_step_off(t, sa$args) else character())
}

# A `denominator` that is an analysis data's id: the template makes it, or
# the report's own `analysis:` does (step 1's analysis data)
.tpl_den_known <- function(t, args, x, output) {
  v <- args$denominator
  # (an `!unset` or a NULL: the analysis set's, nothing to check)
  if (!"denominator" %in% names(t$params) || inherits(v, "tfl_unset") || !is.character(v) || length(v) != 1L ||
      is.na(v)) return(invisible())
  v <- trimws(v)
  if (identical(v, "data") || !is.null(.den_numbers(v))) return(invisible())
  ids <- function(ad) vapply(ad %||% list(), function(e) as.character(e$id %||% ""), "")
  have <- unique(c(ids(x$ard$analysis_data), ids(output$ard$analysis_data)))
  # (another analysis set's subjects, named by its id as adsl_<id>: the
  # template makes them as the object adsl_den)
  pops <- unlist(lapply(c(x$ard$analysis_data, output$ard$analysis_data),
                        function(e) if (!is.null(e$population) && identical(e$id, "adsl_den"))
                          as.character(e$population)))
  if (!v %in% have && !v %in% paste0("adsl_", tolower(pops))) {
    .ard_stop(sprintf(paste0(
      "%s: template %s: denominator \"%s\" is not an analysis data of the report (%s).",
      " The template makes %s and, for another analysis set, adsl_<id> (the object adsl_den); the report's own come from its `analysis:`."),
      output$id, t$name, v, paste(have, collapse = ", "), .tpl_subj_id()))
  }
  invisible()
}

# A stub the study folds first (its plan_stub(before = TRUE)) takes the
# table's row keys away before anything reads them: a row group's
# `collapse` and a header cell's `cols` that name a key name the stub's
# column from then on (`row_label`).  The template, which does not know the
# study's stub, names the keys.
.tpl_stub_first <- function(items, base) {
  if (inherits(items, "tfl_r") || inherits(base, "tfl_r") || !length(items)) return(items)
  is_stub <- function(it) .card_has_role(as.character(it$fn %||% ""), "stub")
  study <- Filter(is_stub, base)
  if (!length(study) || !isTRUE(study[[length(study)]]$args$before)) return(items)
  own <- Filter(is_stub, items)
  own_args <- if (length(own)) own[[length(own)]]$args else list()
  study_args <- study[[length(study)]]$args
  stub <- c(own_args, study_args[setdiff(names(study_args), names(own_args))])
  name <- stub$name
  tp <- Filter(function(it) .card_is_head(as.character(it$fn %||% ""), "table"), items)
  if (!length(tp) || !is.character(name) || length(name) != 1L) return(items)
  rows <- tp[[1L]]$args$rows
  # (a key is named by its name, else by its column)
  keys <- as.character(unlist(rows))
  if (length(names(rows))) keys <- ifelse(nzchar(names(rows)), names(rows), keys)
  folded <- as.character(unlist(stub$vars))
  if (!length(folded)) folded <- keys
  swap <- function(x) {
    v <- as.character(unlist(x))
    if (!any(v %in% folded)) return(x)
    v <- unique(replace(v, v %in% folded, name))
    if (is.list(x)) as.list(v) else v
  }
  lapply(items, function(it) {
    fn <- as.character(it$fn %||% "")
    if (.card_has_role(fn, "row_groups") && length(it$args$collapse)) {
      it$args$collapse <- swap(it$args$collapse)
    } else if (.card_has_editor(fn, "header_lines") && is.list(it$args$header)) {
      it$args$header <- lapply(it$args$header, function(cell) {
        if (is.list(cell) && length(cell$cols)) cell$cols <- swap(cell$cols)
        cell
      })
    }
    it
  })
}

# The keys of the report's `plot:` that do nothing in a Kaplan-Meier type:
# its look (hidden, the study's figure style) that the figure's settings
# and the type's own reading of `plot:` do not take (.tpl_km_look_what)
.tpl_plot_unused <- function(t, plot) {
  if (!identical(t$layout, "km") || !length(plot)) return(character())
  look <- intersect(names(Filter(function(p) isTRUE(p$hidden), t$params)), .tpl_km_look)
  intersect(names(plot), setdiff(look, c(.fig_plot_fields()$field, .tpl_km_plot_routed)))
}

# What it says: the key, the template, and where the setting comes from
# instead when the study's figure style has it
.tpl_plot_unused_text <- function(t, key) {
  style <- sub("^km[.]", "", t$params[[key]]$study[1L] %||% "")
  what <- .tpl_km_look_what[key]
  if (is.na(what)) what <- sprintf("its `%s`", key)
  sprintf("plot: %s has no effect in template %s: %s %s.", key, t$name, what,
          if (nzchar(style)) sprintf("comes from the study's figure style (%s)", style)
          else "is the template's own")
}

# Said once a key, as a warning of class `tfl_plot_key_unused` (the draft
# check and tfl_check_spec() take it as a problem of the report).  The
# build goes on.
.tpl_plot_unused_warn <- function(t, output) {
  for (k in .tpl_plot_unused(t, output$plot)) {
    text <- .tpl_plot_unused_text(t, k)
    warning(structure(class = c("tfl_plot_key_unused", "warning", "condition"),
                      list(message = paste0(output$id, ": ", text), call = NULL, id = output$id,
                           key = k, template = t$name, text = text)))
  }
  invisible()
}

# A figure template that makes its x axis itself (its breaks and the times
# at risk: km's x_step, x_max) takes the report's `plot.x_by` /
# `plot.x_max` for them when its arguments do not say them: the template's
# axis would otherwise win over the report's settings
.tpl_plot_axis_args <- function(t, args, plot) {
  map <- c(x_step = "x_by", x_max = "x_max")
  for (a in intersect(names(map), names(t$params))) {
    v <- plot[[map[[a]]]]
    if (is.null(args[[a]]) && !is.null(v) && length(v) == 1L && !is.na(v) && !identical(v, "")) {
      args[[a]] <- as.numeric(v)
    }
  }
  # the risk table's heading (a report type hides risk_title as the study's
  # figure style): the report's `plot.risk_title` goes to the template as its
  # own `plot` setting, which the template reads
  v <- plot$risk_title
  if ("risk_title" %in% names(t$params) && is.null(args$plot$risk_title) &&
        is.character(v) && length(v) == 1L && !is.na(v) && nzchar(v)) {
    args$plot <- c(args$plot, list(risk_title = v))
  }
  args
}

# A template's code lists (`codelists` of its result) added to the report's:
# the report's list keeps its values, the template's gives the ones it lacks
.tpl_add_codelists <- function(cl, add) {
  for (v in names(add)) {
    have <- cl[[v]]
    if (is.null(have)) {
      cl[[v]] <- add[[v]]
      next
    }
    rows <- .tpl_cl_rows(have)
    vals <- vapply(rows, function(r) as.character(r$value), "")
    new <- Filter(function(r) !as.character(r$value) %in% vals, add[[v]])
    if (length(new)) cl[[v]] <- c(rows, new)
  }
  cl
}

# A report's analysis: over the template's: an analysis of the report's replaces
# the template's of the same id; a data row merges key by key into the
# template's row of its id (what the report does not write stays the
# template's); the others go after.  A row merged into the template's keeps
# its name (.tpl_own_name_stop(); `who`, the report's id, heads the stop)
.merge_ard <- function(tpl, own, who = "the report") {
  if (!length(tpl)) return(own)
  if (!length(own)) return(tpl)
  out <- tpl
  for (part in union(names(tpl), names(own))) {
    a <- tpl[[part]] %||% list()
    b <- own[[part]] %||% list()
    if (part %in% c("analysis_data", "analyses")) {
      .tpl_own_name_stop(a, b, if (identical(part, "analyses")) "analysis" else "data row", who)
    }
    ids <- vapply(a, function(e) e$id %||% NA_character_, "")
    for (e in b) {
      k <- match(e$id %||% NA_character_, ids)
      if (is.na(k)) {
        a <- c(a, list(e))
      } else if (identical(part, "analysis_data") && is.list(a[[k]]) && is.list(e)) {
        # (a data row: the keys the report writes, over the template's row;
        # `!unset` takes the key away, spec 1-10-17-1)
        for (key in names(e)) {
          a[[k]][[key]] <- if (.tpl_is_unset(e[[key]])) NULL else e[[key]]
        }
      } else {
        a[[k]] <- e
      }
    }
    out[[part]] <- a
  }
  out
}

#' A template report written out as its items
#'
#' The B use of a report's template SPEC (`template: {name, args}` in its
#' YAML file): the report as a report SPEC that prints the same as the
#' template report (A = B).  Its `template:` names the style the template
#' report folds on -- the style in its template's chain
#' (`<series>/page_standard+style_table`, `<series>/page_small`
#' ...), or the style a registry template takes (its `style` argument,
#' else its kind's page and look; a registry template's own fixed set, as
#' stf_t02_demog's, folds on no style of the series: its kind's page and
#' look).  The report then writes, as its own blocks in
#' positive form, everything where the template report's fold differs from
#' that style's fold: each card the style's fold has not, or has with other
#' arguments (with its `id:`; a creator card, the arguments that differ,
#' an argument the style's has and the template report's has not as
#' `!unset`), a style's card of an `id:` the template report has not as
#' `- <fn>: !unset`; each page key and band line that differs, one the
#' style sets and the template report has not as `!unset`; its data and
#' analysis rows.  Each item the template made keeps the mark
#' `from = "template:<name>"`.  The report is then a report SPEC of its own cards: later
#' changes of the template do not reach it.  The style is read in the
#' study's copy of the series (`tflplanner::tfl_copy_templates()`).
#'
#' @param output A `tfl_output` as read from its file ([tfl_read_output()]).
#' @param study Its study ([tfl_read_study_spec()]).
#' @return The `tfl_output`, unresolved: write it with [tfl_write_output()].  A report with no template SPEC comes back
#'   as it is.
#' @examples
#' d <- system.file("extdata", "spec-yaml", package = "tflspec")
#' s <- tfl_read_study_spec(d)
#' o <- tfl_output("T-9", "table",
#'                 template = list(name = "demog", args = list(by = "TRT01A", continuous = "AGE")))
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
  # page, and the style it folds on (a series template and a registry
  # template fold by their own machinery, R/tpl_report_fold.R)
  a <- if (.tpl_is_file_name(ts$name)) .to_spec_series_tpl(output, study) else
    .to_spec_registry_tpl(output, study)
  # B: A's rows, and what A's fold has that the style's fold has not (one
  # rule for every template, canon 11-10 :394, 12-01 :530 (3))
  .to_spec_over_style(a$out, a$style, study)
}

# A report on a series template as a report SPEC: what tfl_template_resolve()
# makes of it, with the study's settings (its cards and page A's fold), and
# the style its template's chain folds on (`attr(, "style")` of the chain;
# a chain with no style: its kind's standard_<kind>)
.to_spec_series_tpl <- function(output, study) {
  out <- tfl_template_resolve(.output_to_list(output), study = .tr_study_of(study))
  # a figure template's content: the report's `figure: {name, args}`
  if (!is.null(out$figure)) out$figure <- .fig_content_key(out)
  series <- sub("/.*$", "", output$template$name)
  style <- attr(.tpl_def(output$template$name, .report_fold_dir(study, series)), "style")
  if (is.na(style)) style <- .kind_style(out$kind)
  list(out = out, style = paste0(series, "/", style))
}

# A report on a registry template as a report SPEC: the template's rows merged
# with the report's own, A's fold's cards (before what every report's fold
# does after it, .report_fold()) and page, and the style it folds on (its
# own fixed set: its kind's standard_<kind>)
.to_spec_registry_tpl <- function(output, study) {
  lb <- .registry_below(output, study)
  # (a code list that refers to the study's, {list: SEX}: its rows for the
  # template; the report SPEC keeps the reference)
  rcl <- .codelists_refs(output$codelists, study$codelists, output$id, "tfl_template_to_spec()")
  e <- .tpl_expand_for(output, study, lb, .merge_map(lb$acc$codelists, rcl), warn = FALSE)
  fo <- output
  fo$codelists <- rcl
  af <- .report_fold_registry(fo, study)
  output$ard <- .merge_ard(e$x$ard, output$ard, output$id %||% "the report")
  own <- if (.tpl_composes(output$data, e$x)) .tpl_compose_data(output$data, e$x) else output$data
  output$data <- .merge_map(e$x$data %||% list(), own %||% list())
  output$content <- af$content
  if (isTRUE(e$layered) && !inherits(output$content, "tfl_r")) {
    # (`widths = "auto"` with no code list for the arms: the template report
    # takes them from its ARD as it runs; the report SPEC gets the widths
    # written, from the report's ARD built here -- none when it cannot be)
    # (the build reads the study's reports, this one through tfl_template_to_spec()
    # again: that inner call writes no widths)
    w <- e$args$widths %||% e$t$params$widths$default
    ard <- NULL
    if (identical(output$kind, "table") && identical(w, "auto") && !isTRUE(.tpl_to_spec_busy$on)) {
      .tpl_to_spec_busy$on <- TRUE
      ard <- tryCatch(suppressMessages(
        tfl_build_ard(study, dir = study$dir %||% ".", output_id = output$id, save = FALSE)),
        error = function(err) NULL, finally = .tpl_to_spec_busy$on <- FALSE)
    }
    if (is.data.frame(ard)) output$content <- .tpl_auto_widths(af, ard)
  }
  # a figure's design: its settings, the template's under the report's
  if (!is.null(af$plot)) output$plot <- af$plot
  if (!is.null(e$x$codelists)) {
    # (a reference stays one, unless the template's list adds codes to it)
    ref <- names(Filter(.cl_is_ref, output$codelists))
    add <- .tpl_add_codelists(rcl, e$x$codelists)
    keep <- ref[vapply(ref, function(v) identical(add[[v]], rcl[[v]]), NA)]
    for (v in setdiff(ref, keep)) {
      message("tfl_template_to_spec(): ", output$id, ": the template adds codes to ", v,
              ", a reference to the study's list ", output$codelists[[v]]$list,
              "; the report SPEC writes the list in place (the study's codes and the template's).")
    }
    add[keep] <- output$codelists[keep]
    output$codelists <- add
  }
  output$page <- af$page
  style <- if (isTRUE(lb$own)) .kind_style(output$kind) else lb$style_name
  list(out = output, style = paste0(.report_fold_series(study, output$id), "/", style))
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
    p <- .drop_unset(.page_style_norm(p %||% list()))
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

# (tfl_template_to_spec() building a report's ARD for its widths)
.tpl_to_spec_busy <- new.env(parent = emptyenv())

# A figure template (its call makes the data's last `call_steps` steps: the
# fit ...) and a report's own data steps (its data stage: the analysis set,
# the parameter, the records kept): the report's steps, then the
# template's call steps -- tfl_resolve_output() and tfl_template_to_spec()
# alike.  Without own steps, or for a table's template, the template's.
.tpl_composes <- function(data, x) {
  as.integer(x$call_steps %||% 0L) > 0L && length(data$steps) > 0L
}
.tpl_compose_data <- function(data, x, id = "", name = "") {
  n <- as.integer(x$call_steps)
  call <- utils::tail(x$data$steps %||% list(), n)
  # a step of the call's kind written by the report (a survfit before the
  # template's own): the template makes it, and would make it again on
  # the report's -- a clear stop here, not a failure of the build
  # (a step of the data stage -- a filter, a derive, R code -- is the
  # report's to write even when the call has one of the kind too)
  kind <- function(s) vapply(s, function(e) as.character(e$step %||% ""), "")
  stage <- c("", "read", "join", "param", "filter", "derive", "code", "flag", "select",
             "mutate", "arrange")
  dup <- setdiff(intersect(kind(data$steps), kind(call)), stage)
  if (length(dup)) {
    .ard_stop(sprintf(paste0(
      "%s uses template %s, which makes its own %s step%s (%s); `data.steps` writes %s too. ",
      "Keep the data stage (read, param, filter, derive; the analysis set is the data's ",
      "`population:`) and remove %s; ",
      "keep plot and layers."),
      id, name, paste(dup, collapse = " and "), if (length(dup) > 1L) "s" else "",
      paste(unique(kind(call)), collapse = ", "), paste(dup, collapse = ", "),
      paste(dup, collapse = ", ")))
  }
  # (the analysis set is the data's `population:`, the template's and the
  # report's one value: no step of it, A2)
  if (is.null(data[["population"]]) && !is.null(x$data[["population"]])) {
    data$population <- x$data[["population"]]
  }
  data$steps <- c(data$steps, call)
  data
}

# The A use's lines after the template's call: what the resolved items have
# that the template did not make -- a verb's whole item, or for a verb whose
# `...` is named its keys, by where they come from (`arg_from`).  `ok` is
# FALSE when the call cannot say it: the table's roles (table_plan()) or
# the normalization's arguments come from elsewhere.  `layered` (a template
# whose set has its `extends`): the study's parts go in the call's `study =`,
# merged under the template's items, so they do not say `before` again.
.tpl_rest <- function(items, name, tpl_items = list(), layered = FALSE) {
  tag <- paste0("template:", name)
  # an item the template made the same (its parameters took the study's
  # values: stub_name, blanks ...) is in the call, not after it
  same_as_tpl <- function(it) any(vapply(tpl_items, function(t) {
    identical(t$fn, it$fn) && identical(t$args, it$args)
  }, NA))
  rest <- list()
  ok <- TRUE
  for (it in items) {
    af <- it$arg_from %||% character()
    keys <- names(it$args) %||% character()
    not_tpl <- if (length(keys)) keys[af[keys] != tag] else character()
    if (.card_is_data_step(it$fn) || .card_is_head(it$fn, "table")) {
      if (length(not_tpl) || (.card_is_head(it$fn, "table") && !identical(it$from, tag))) ok <- FALSE
      next
    }
    if (.arg_keyed(it$fn, items) && length(keys)) {
      for (s in unique(af[not_tpl])) {
        take <- af == s
        # (rtfreporter's plan_stub() always sets `before`, FALSE by default: a
        # second call would put it back, so the call says it again)
        if (.card_has_role(it$fn, "stub") && (!layered || identical(s, "own"))) {
          take <- take | keys == "before"
        }
        rest <- c(rest, list(tfl_item(it$fn, it$args[keys[take]], from = s)))
      }
    } else if (!identical(it$from, tag) && !same_as_tpl(it)) {
      rest <- c(rest, list(it))
    }
  }
  list(items = rest, ok = ok)
}

# A package and its version, as a program records where a template is from
.tpl_pkg_version <- function(pkg) {
  v <- tryCatch(as.character(utils::packageVersion(pkg)), error = function(e) NULL)
  paste(c(pkg, v), collapse = " ")
}

# The template's call as a program writes it: `tflspec::tfl_tpl` (a table's
# or a listing's), `tflspec::tpl_<name>` (a figure's), a package's own
# template with its `pkg::`; one made in the session bare.  A study's
# program does not library(tflspec), so the package is named;
# .drop_attached_ns() takes the `pkg::` off for a package the study's setup
# attaches (option tflspec.attached).
.tpl_call_name <- function(t, generic, called = NULL) {
  fn <- if (generic) "tfl_tpl" else t$call %||% paste0("tpl_", called %||% t$name)
  if (grepl("::", fn, fixed = TRUE)) return(fn)
  pkg <- if (generic) "tflspec" else t$package %||% "tflspec"
  if (!nzchar(pkg) || identical(pkg, "(session)")) return(fn)
  # a package's name only when it exports the function: a template a study
  # or a test registers with its own `call` is not tflspec's (the program
  # finds it where the study's setup put it)
  has <- tryCatch(fn %in% getNamespaceExports(pkg), error = function(e) FALSE)
  if (has) paste0(pkg, "::", fn) else fn
}

# An argument's !r values, in a list too, written as the R they are
# (`n == 0 ~ "0"`), not as the text they are held in
.tpl_r_code <- function(x) {
  if (inherits(x, "tfl_r")) return(.spec_expr(as.character(unclass(x))))
  # an `!unset` (over a default of the template) as the call that says it
  if (inherits(x, "tfl_unset")) return(.spec_call("tflspec::tfl_unset"))
  # a call (a rule: rtf_border(top = TRUE)) as the call it is
  if (inherits(x, "tfl_call")) return(.schema_value_to_r(x, NULL, FALSE))
  if (is.list(x) && !is.object(x)) x[] <- lapply(x, .tpl_r_code)
  x
}

# The template's call as the program writes it, with the study's items
# (`study`, the resolved items not the template's nor the report's) as its
# last argument: `study = list(<verb> = list(<args>), ...)`, each part after
# a note of the layer it is from, its values as the SPEC holds them
.tpl_call_study_code <- function(call, study, lead) {
  if (!length(study)) return(.spec_call_code(call, 0L, lead))
  # (the call over lines, an argument a line, as .spec_code() writes a long one)
  p <- .spec_parts(call)
  el <- vapply(seq_along(p$items), function(i) {
    paste0("  ", if (nzchar(p$names[i])) paste0(.spec_name(p$names[i]), " = "),
           .spec_code(p$items[[i]], 2L))
  }, "")
  code <- paste0(p$open, "(\n", paste(el, collapse = ",\n"))
  ent <- vapply(study, function(it) {
    a <- .tpl_study_value(it$args %||% list())
    one <- .spec_code_line(a)
    v <- if (nchar(one) + nchar(it$fn) + 8L <= 80L) one else .spec_code(a, 4L)
    paste0("    ", .spec_name(it$fn), " = ", v)
  }, "")
  note <- vapply(study, function(it) paste0("    ", .tpl_from_note(it$from)), "")
  paste0(code, ",\n",
         "  # (the study's items, under the template's: the template's values win)\n",
         "  study = list(\n",
         paste(paste0(note, "\n", ent), collapse = ",\n"), "\n  )\n)")
}

# A value of the call's `study =` as the program writes it: as the SPEC
# holds it (the call merges it with the template's items), an `!r` as
# tfl_r("<code>"), an `!unset` as tfl_unset(), a call (a rule) as the call
.tpl_study_value <- function(x) {
  if (inherits(x, "tfl_r")) return(.spec_call("tflspec::tfl_r", as.character(unclass(x))))
  if (inherits(x, "tfl_unset")) return(.spec_call("tflspec::tfl_unset"))
  if (inherits(x, "tfl_call")) return(.schema_value_to_r(x, NULL, FALSE))
  if (is.list(x) && !is.object(x)) x[] <- lapply(x, .tpl_study_value)
  x
}

# where an item of a template report's program is from, as its note says
.tpl_from_note <- function(f) {
  if (identical(f, "own")) return("# (own)")
  if (identical(f, "defaults")) return("# (study default)")
  if (startsWith(f, "style:")) return(paste0("# (study style: ", sub("^style:", "", f), ")"))
  paste0("# (pattern ", sub("^pattern:", "", f), ")")
}

# A template report's program (the A use): the template's call, the
# arguments its SPEC gives and the study's defaults it took (not the ones
# left at the template's own default), the code lists it reads at the head;
# then the study's and the report's own lines, each marked
.content_tpl_code <- function(output, data = "ard", plan = "plan", pipe = NULL) {
  tp <- attr(output, "template")
  op <- .ard_pipe_op(pipe)
  t <- .tpl_get(tp$name, "tfl_content_code()")
  args <- tp$args[names(tp$args) %in% names(t$params)]
  # the template called: a table's or a listing's by tfl_tpl(<data>, "<name>",
  # ...); a variant of tflspec's by its name, a company's or a study's by
  # the template it is made from, its defaults written out (the program
  # does not library() the company's package)
  called <- tp$name
  if (!is.null(t$from) && !identical(t$package, "tflspec")) {
    args <- c(t$defaults[setdiff(names(t$defaults), names(args))], args)
    args <- args[intersect(names(t$params), names(args))]
    # (a variant of demog calls demog: its denominator and Missing row are demog's, not summary's)
    called <- if (.tpl_is_demog(t$from)) "demog" else t$root %||% t$from
  }
  generic <- identical(t$call, "tfl_tpl")
  # an !r value (a guard in `count_cell`'s list) as the R it is
  args <- .tpl_r_code(args)
  # the code lists the template reads: those its plan_levels() item names
  lv <- Filter(function(it) .card_has_editor(it$fn, "levels"), tp$items)
  vars <- setdiff(unlist(lapply(lv, function(it) names(it$args))), c("variable", ".drop_empty"))
  vars <- intersect(vars, names(output$codelists))
  # (each code in its order, named by its label when the list has labels:
  # the template's plan_labels() applies them)
  levels <- stats::setNames(lapply(vars, function(v)
    .tpl_cl_dict(output$codelists[[v]]) %||% .tpl_levels(v, output$codelists)[[v]]), vars)
  cl <- if (length(levels)) c("# the code lists: each code in its order (its label, when it has one)",
                              .codelists_lines(levels), "")
  call <- do.call(.spec_call, c(if (generic) list(.tpl_call_name(t, TRUE), .spec_sym(data), called)
                                else list(.tpl_call_name(t, FALSE, called), .spec_sym(data)), args,
                                if (length(levels)) list(codelists = stats::setNames(
                                  lapply(names(levels), function(v) .spec_sym(.cl_name(v))),
                                  names(levels)))))
  rest <- .levels_prune(tp$rest, output)
  # a template whose set has its `extends` (canon 1.28): the study's items
  # (its defaults, patterns and style set) in the call's `study =`, under the
  # template's; the report's own after the call
  study <- if (isTRUE(tp$layered) && generic) {
    Filter(function(it) !identical(it$from %||% "own", "own"), rest)
  }
  if (length(study)) rest <- Filter(function(it) identical(it$from %||% "own", "own"), rest)
  head <- c(sprintf("# template %s%s%s", tp$name,
                    if (!is.null(t$from)) sprintf(": a variant of %s (%s)", t$from,
                                                   .tpl_pkg_version(t$package)) else "",
                    if (length(tp$study)) paste0("; study defaults: ", paste(tp$study, collapse = ", "))
                    else ""),
            paste(plan, "<-", .tpl_call_study_code(call, study, nchar(plan) + 4L)))
  if (!length(rest)) return(.drop_attached_ns(c(cl, head)))
  steps <- .content_calls(rest)
  from <- vapply(rest, function(it) it$from %||% "own", "")
  lines <- vapply(steps, function(s) paste0("  ", .spec_call_code(.content_print(s))), "")
  note <- vapply(from, function(f) paste0("  ", .tpl_from_note(f)), "")
  body <- c(head[2L], unlist(lapply(seq_along(lines), function(i) c(note[i], lines[i]))))
  # the pipe: after every call but the last (a comment line takes none)
  is_call <- !startsWith(trimws(body), "#")
  last <- max(which(is_call))
  body[is_call & seq_along(body) < last] <- paste(body[is_call & seq_along(body) < last], op)
  .drop_attached_ns(c(cl, head[1L], unlist(strsplit(body, "\n", fixed = TRUE))))
}
