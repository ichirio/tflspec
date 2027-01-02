# ---- figure content functions: the ggplot a figure template draws ----------------
#
# A YAML template (tflspec_v1/templates/*.yml) draws its figure with a
# content card of one of these functions (f_km_fn: `- km_curves: {...}`,
# f_forest_hr: `- forest_hr: {...}`); the old key `figure:` stops.  The
# content is an R function of what the template's analysis step makes -- a model object (`type: model`) and the ARD -- and
# the appearance params; it returns a ggplot.
#
# The look reuses the figure style standard (tfl_fig_style()): the
# treatment palette, the theme's terms (pp_theme_lines()), the km censor
# mark, the common ADaM subgroup labels (.forest_sub_labels()).

# The registry, one table: a content card's function name -> its
# function, and what a report's program calls it with (tfl_content_code()
# writes that call).  A later figure adds its entry here.
#   fn      the exported function's name
#   model   the model object the function's first argument takes: its name in
#           the program and a function that gives the call that makes it, with
#           the template's arguments in {braces}; its `ct` is the KM fit's
#           interval, asked for only by who writes the call
#           (.km_conf_type_default(); survfit's own, log, is not written).
#           NULL: the function takes the ARD only
#   params  the template's arguments that go into the function's `params`
#   titles  those of them that are axis titles: the program writes them
#           wrapped at the `axis_title_width` it passes (.fig_wrap_title())
#   null    those of them whose NULL is a value the function reads (the
#           template's `!unset`): written `= NULL`, not left out (left out,
#           the function would take its default)
#   check   the rules on those params' values (NULL: none): a function of the
#           params that gives NULL, or what is wrong as text ("favours is two
#           labels ...; 3 given").  One place: the function itself and
#           tfl_template_resolve() (a series report's values) read it.
.fig_content_table <- function() {
  list(
    km_curves = list(
      fn = "km_curves",
      model = list(
        arg = "km_fit",
        call = function(ct = NULL) {
          paste0("ggsurvfit::survfit2(", .tte_surv("{time}", "{censor}"), " ~ {by}, ",
                 "data = adtte_sub",
                 if (!is.null(ct) && !identical(ct, "log")) sprintf(", conf.type = \"%s\"", ct),
                 ")")
        }),
      params = c("time_unit", "x_label", "y_label", "axis_title_width", "x_breaks", "y_breaks",
                 "x_min", "x_max", "y_min", "y_max", "legend_position", "legend_title", "legend_n",
                 "colours", "shapes", "linetypes", "ref_x", "ref_y"),
      titles = c("x_label", "y_label"),
      null = "axis_title_width"),
    forest_hr = list(
      fn = "forest_hr",
      model = NULL,
      params = c("compare", "compare_layout", "subgroup_labels", "overall_label", "heading", "favours",
                 "x_label", "x_breaks", "x_min", "x_max", "ref_x", "size_by_n", "bold_headings",
                 "n_text", "n_by_arm", "hr_header", "hr_cell", "min_events", "conf_level",
                 "axis_title_width"),
      titles = "x_label",
      null = "axis_title_width",
      check = .forest_hr_check),
    rate_plot = list(
      fn = "rate_plot",
      model = NULL,
      params = c("row_var", "row_ids", "row_labels", "ref_group", "compare", "sort_by", "max_rows", "heading",
                 "n_by_arm", "risk_diff_text", "risk_diff_cell", "risk_diff_header", "rate_label",
                 "risk_diff_label", "favours", "rate_max", "rate_breaks", "risk_diff_min",
                 "risk_diff_max", "risk_diff_breaks", "widths", "axis_title_width", "colours",
                 "shapes", "legend_position", "legend_title", "legend_n", "conf_level", "empty_text"),
      titles = c("rate_label", "risk_diff_label"),
      null = "axis_title_width",
      check = .rate_plot_check))
}

# forest_hr()'s rules on its params' values (.fig_content_table() `check`)
.forest_hr_check <- function(p) {
  n <- length(p$favours)
  if (!is.null(p$favours) && n != 2L) {
    return(sprintf("favours is two labels, left and right of 1; %d given.", n))
  }
  cl <- p$conf_level
  if (!is.null(cl) && (!is.numeric(cl) || length(cl) != 1L || is.na(cl) || cl <= 0 || cl >= 1)) {
    return("conf_level is a number between 0 and 1 (0.95: 95%).")
  }
  one <- function(v) is.numeric(v) && length(v) == 1L && !is.na(v)
  for (k in c("x_min", "x_max")) if (!is.null(p[[k]]) && !(one(p[[k]]) && p[[k]] > 0)) {
    return(sprintf("%s is a number above 0 (the hazard ratio axis is a log axis).", k))
  }
  lim <- .forest_hr_limits(p$x_min, p$x_max)
  if (!is.null(lim) && lim[[1L]] >= lim[[2L]]) {
    mirror <- function(v) if (is.null(v)) " (not given: the other end's mirror about 1)" else ""
    return(sprintf("x_min, %s%s, is not below x_max, %s%s.", format(lim[[1L]]), mirror(p$x_min),
                   format(lim[[2L]]), mirror(p$x_max)))
  }
  if (!is.null(p$min_events) && !(one(p$min_events) && p$min_events >= 1 && p$min_events == round(p$min_events))) {
    return("min_events is a whole number of events, 1 or more.")
  }
  if (!is.null(p$hr_cell)) {
    bad <- tryCatch({
      .forest_hr_cell_code(p$hr_cell)
      NULL
    }, error = conditionMessage)
    if (!is.null(bad)) return(bad)
  }
  NULL
}

# The hazard ratio axis's ends given: one of them, the other its mirror about
# 1 on the log axis (5: 0.2); neither, NULL (from the data)
.forest_hr_limits <- function(x_min, x_max) {
  if (is.null(x_min) && is.null(x_max)) return(NULL)
  c(x_min %||% (1 / x_max), x_max %||% (1 / x_min))
}

# The hazard ratio column's text, and the code that makes it from the rows'
# columns (a one-cell template, as an analysis's label_cell)
.forest_hr_cell_default <- "{estimate:.2f} ({conf.low:.2f}, {conf.high:.2f})"
.forest_hr_cell_code <- function(cell) {
  .cell_template_code(cell, c("estimate", "conf.low", "conf.high"), "the forest plot", "hr_cell")
}

# The names a figure content's model call reads ({by}, {time}, {censor})
.fig_model_args <- function(e) {
  if (is.null(e$model)) return(character())
  m <- regmatches(e$model$call(), gregexpr("[{][A-Za-z_.]+[}]", e$model$call()))[[1L]]
  unique(gsub("[{}]", "", m))
}

# A figure report's content function card (`- km_curves: {...}`,
# `- forest_hr: {...}`, its function a name of the table): list(at, name,
# args), `at` its place in the content; NULL for a report with none.  A
# content of such a card and others stops: the card is the figure.
.fig_content_card <- function(output) {
  content <- output$content
  if (!is.list(content) || is.object(content) || !is.null(names(content))) return(NULL)
  # (a card as written, `- km_curves: {...}`, or as read, a tfl_item)
  fn_of <- function(card) if (inherits(card, "tfl_item")) as.character(card$fn %||% NA)[1L] else .tpl_card_fn(card)
  fns <- vapply(content, fn_of, "")
  at <- which(fns %in% names(.fig_content_table()))
  if (!length(at)) return(NULL)
  if (length(content) > 1L) {
    stop(sprintf("%s: a figure drawn by %s() is that card alone in `content:` (the figure content is the call).",
                 output$id %||% "report", fns[at[1L]]), call. = FALSE)
  }
  card <- content[[at]]
  args <- if (inherits(card, "tfl_item")) card$args else card[[fns[at]]]
  if (is.null(args)) args <- list()
  if (!is.list(args) || (length(args) && is.null(names(args)))) {
    stop(sprintf("%s: the card %s takes its arguments as a map, `- %s: {<arg>: <value>}`.",
                 output$id %||% "report", fns[at], fns[at]), call. = FALSE)
  }
  list(at = at, name = fns[at], args = args)
}

# Whether a report has a content function's card (one that is not alone too)
.fig_has_content_card <- function(output) {
  !is.null(tryCatch(.fig_content_card(output), error = function(e) TRUE))
}

# A figure report's content key, list(name, args): the content function's
# name (a name of the table) and its arguments -- the model's ({by},
# {time}, {censor}) then the function's `params` -- as its card writes them
# (.fig_content_card()).  An argument the function reads as NULL (`null`)
# that a series template's `!unset` left out of the card is NULL here, from
# the report's resolved arguments (its `args` attribute).  NULL for a report
# with no such card.
.fig_content_key <- function(output) {
  card <- .fig_content_card(output)
  if (is.null(card)) return(NULL)
  e <- .fig_content_table()[[card$name]]
  args <- card$args
  bad <- setdiff(names(args), c(.fig_model_args(e), e$params))
  if (length(bad)) {
    stop(sprintf("%s: %s() takes no argument %s; it takes %s.", output$id %||% "report", card$name,
                 paste(bad, collapse = ", "), paste(c(.fig_model_args(e), e$params), collapse = ", ")),
         call. = FALSE)
  }
  given <- attr(output, "args")
  for (k in setdiff(intersect(e$null, names(given)), names(args))) {
    if (is.null(given[[k]])) args[k] <- list(NULL)
  }
  list(name = card$name, args = args)
}

# ---- helpers ------------------------------------------------------------------------

# The params over their defaults; a name the function does not take stops
.fig_fn_params <- function(params, defaults, fn) {
  params <- as.list(params %||% list())
  bad <- setdiff(names(params), names(defaults))
  if (length(params) && (is.null(names(params)) || any(!nzchar(names(params))))) {
    stop(sprintf("%s(): `params` is a named list.", fn), call. = FALSE)
  }
  if (length(bad)) {
    stop(sprintf("%s(): unknown params %s; it takes %s.", fn, paste(bad, collapse = ", "),
                 paste(names(defaults), collapse = ", ")), call. = FALSE)
  }
  for (k in names(params)) if (!is.null(params[[k]])) defaults[[k]] <- params[[k]]
  defaults
}

# km_curves()' time unit when its params give none (the series program
# measures the x title with it, .content_fig_series_code())
.km_time_unit_default <- "days"

# The width the axis titles wrap at: the params' `axis_title_width` (the
# defaults' when left out); NULL or `tfl_unset()` given there: no wrap
.fig_fn_width <- function(params, p) {
  if ("axis_title_width" %in% names(params) && is.null(params[["axis_title_width"]])) return(NULL)
  p$axis_title_width
}

.fig_fn_need <- function(pkgs, fn) {
  miss <- pkgs[!vapply(pkgs, requireNamespace, logical(1), quietly = TRUE)]
  if (length(miss)) {
    stop(sprintf("%s() needs the package(s) %s.", fn, paste(miss, collapse = ", ")), call. = FALSE)
  }
}

# A column of an ARD as character: a list column's first value, NA for NULL
.fig_fn_chr <- function(x) {
  if (!is.list(x)) return(as.character(x))
  vapply(x, function(v) if (length(v) && !is.null(v[[1L]])) as.character(v[[1L]]) else NA_character_, "")
}

.fig_fn_num <- function(x) {
  if (!is.list(x)) return(suppressWarnings(as.numeric(x)))
  vapply(x, function(v) {
    if (length(v) && !is.null(v[[1L]])) suppressWarnings(as.numeric(v[[1L]])) else NA_real_
  }, 0)
}

# An analysis's rows of the ARD (all rows when it has no analysis_id)
.fig_fn_rows <- function(ard, id) {
  ard <- as.data.frame(ard, stringsAsFactors = FALSE)
  if ("analysis_id" %in% names(ard)) ard <- ard[.fig_fn_chr(ard$analysis_id) %in% id, , drop = FALSE]
  ard
}

# The theme of the figure style standard (its terms as the generated code
# writes them), evaluated with ggplot2
.fig_fn_theme <- function(theme = "boxed", base_size = NULL) {
  terms <- lapply(pp_theme_lines(theme, base_size),
                  function(s) eval(str2lang(s), envir = asNamespace("ggplot2")))
  Reduce(`+`, terms[-1L], terms[[1L]])
}

# The legend's place: inside (top right), bottom, right, top, none; its
# title only when one is given
.fig_fn_legend <- function(legend, title = FALSE) {
  legend <- match.arg(legend, c("inside", "bottom", "right", "top", "none"))
  t <- if (isTRUE(title)) ggplot2::theme() else ggplot2::theme(legend.title = ggplot2::element_blank())
  switch(legend,
    inside = ggplot2::theme(legend.position = "inside",
                            legend.position.inside = c(0.98, 0.98),
                            legend.justification.inside = c(1, 1)) + t,
    bottom = ggplot2::theme(legend.position = "bottom") + t,
    right = ggplot2::theme(legend.position = "right") + t,
    top = ggplot2::theme(legend.position = "top") + t,
    none = ggplot2::theme(legend.position = "none"))
}

# ---- km_curves ----------------------------------------------------------------------

#' Kaplan-Meier curves: the figure content of f_km_fn
#'
#' The ggplot of the template `f_km_fn` (its content card `km_curves`): the
#' Kaplan-Meier curves of the template's model item `km_fit`, with censor
#' marks, each curve's legend entry with its N from the ARD's `BIGN`.
#' The colours, the censor mark and the theme are the figure style
#' standard's ([tfl_fig_style()]).
#'
#' @param km_fit The fit, `ggsurvfit::survfit2(survival::Surv(AVAL, CNSR == 0) ~
#'   <by>, data = adtte_sub)`: CNSR 0 is the event, any other value a censoring.
#' @param ard The ARD with the subjects per group: the rows of
#'   `analysis_id == "BIGN"` (all rows when the ARD has no `analysis_id`),
#'   stat `n`, from `cards::ard_tabulate(variables = <by>)`.  A level
#'   without such a row has no N in its legend.  `NULL`: no N.
#' @param params The appearance params, a named list; an unset one takes
#'   its default, and a name not listed here is an error:
#'   - `time_unit`: the unit the time is in, for the x axis's title (`"days"`);
#'     the data's step (`tte_time()`) has converted AVAL to it.
#'   - `x_label`: the x axis's title (`"Time ({time_unit})"`, the unit
#'     title-cased: `Time (Days)`); `{time_unit}` is filled.
#'   - `y_label`: the y axis's title (`"Survival Probability"`).
#'   - `axis_title_width`: the number of characters after which an axis
#'     title wraps onto a new line, at the spaces between words (`50`);
#'     `NULL`, `NA` or `tfl_unset()`: no wrap.
#'   - `x_breaks`, `y_breaks`: the breaks of the time axis and of the y axis
#'     (0 to 1); `NULL`: the time axis's by `time_unit` (every 3 months, 4 weeks,
#'     1 year or 7 days; a longer step when more than 12 would be drawn, a finer
#'     one on a very short axis, but not for days; for a unit other than days, weeks, months or
#'     years, ggplot2's own), and the figure style's step.
#'   - `x_min`, `x_max`, `y_min`, `y_max`: where the axes start and end (the
#'     time axis starts at 0, the y axis is 0 to 1); `NULL`: those.  Only what
#'     is shown: the estimates do not change.  An axis that starts after 0
#'     hides the start of the curves.
#'   - `legend_position`: `"inside"` (top right), `"bottom"`, `"right"`,
#'     `"top"` or `"none"`.
#'   - `legend_title`: the legend's title (`NULL`: none).
#'   - `legend_n`: `FALSE`: the legend's names without their N (`TRUE`).
#'   - `colours`, `shapes`, `linetypes`: each group's curve colour, censor
#'     mark shape and line type, named by the group (`NULL`: the palette, the
#'     figure style's mark, solid).  With `shapes` or `linetypes`, name every
#'     group: a group not named gets no censor mark, or no line.
#'   - `ref_x`, `ref_y`: the times and the y values of reference lines drawn in
#'     the figure style's reference line (`NULL`: none).
#' @param codelists The report's code lists, each a variable's labels named
#'   by their codes (`list(TRT01A = c(A = "Drug X", P = "Control"))`): the
#'   groups are shown by their labels (tfl_code_labels()).  `NULL`: the
#'   program's `cl_<variable>`, else the codes.
#' @return A ggplot.
#' @seealso [forest_hr()]
#' @examplesIf requireNamespace("ggsurvfit", quietly = TRUE) && requireNamespace("cards", quietly = TRUE)
#' adtte <- data.frame(AVAL = c(5, 8, 12, 20, 3, 9, 15, 30), CNSR = c(0, 1, 0, 0, 0, 0, 1, 1),
#'                     ARM = rep(c("A", "B"), each = 4))
#' fit <- ggsurvfit::survfit2(survival::Surv(AVAL, CNSR == 0) ~ ARM, data = adtte)
#' bign <- cards::ard_tabulate(adtte, variables = "ARM")
#' km_curves(fit, bign, list(time_unit = "months"))
#' @export
km_curves <- function(km_fit, ard = NULL, params = list(), codelists = NULL) {
  .fig_fn_need(c("ggsurvfit", "survival"), "km_curves")
  if (!inherits(km_fit, "survfit")) stop("km_curves(): `km_fit` is a survfit object (survfit2()).", call. = FALSE)
  p <- .fig_fn_params(params, list(time_unit = .km_time_unit_default, x_label = "Time ({time_unit})",
                                   y_label = "Survival Probability",
                                   axis_title_width = .fig_title_width_default, x_breaks = NULL,
                                   y_breaks = NULL, x_min = NULL, x_max = NULL, y_min = NULL,
                                   y_max = NULL, legend_position = "inside", legend_title = NULL,
                                   legend_n = TRUE, colours = NULL, shapes = NULL, linetypes = NULL,
                                   ref_x = NULL, ref_y = NULL),
                      "km_curves")
  w <- .fig_fn_width(params, p)
  o <- pp_default_options("km")
  opt <- function(k, d) { x <- o[[k]]; if (is.null(x) || identical(x, "")) d else x }
  # the curves: one a level of the by variable (strata "TRT01A=Drug X")
  lv <- if (is.null(km_fit$strata)) "All" else sub("^[^=]*=", "", names(km_fit$strata))
  pal <- stats::setNames(rep_len(unname(tfl_fig_palettes()[["treatment"]]), length(lv)), lv)
  by <- if (is.null(km_fit$strata)) NULL else sub("=.*$", "", names(km_fit$strata)[[1L]])
  # (a key is a group's value or its label: tfl_group_keys())
  penv <- parent.frame()
  given <- function(x, arg, rest = NULL) {
    x <- tfl_group_keys(unlist(x), factor(lv, unique(lv)), by, arg, codelists[[by %||% ""]], penv, rest = rest)
    if (length(x)) x[intersect(lv, names(x))]
  }
  col <- given(p$colours, "colours", rest = unname(pal))
  pal[names(col)] <- col
  # (each group's label in the report's code list, as the program has it)
  txt <- if (is.null(by)) lv else tfl_code_labels(by, codelists[[by]], parent.frame())(lv)
  lab <- stats::setNames(if (isFALSE(p$legend_n)) txt else .km_legend_labels(lv, ard, by, text = txt), lv)
  shape <- opt("censor_shape", "x")
  shape <- if (shape %in% names(pp_shape_names)) pp_shape_names[[shape]] else shape
  x_label <- gsub("{time_unit}", tools::toTitleCase(as.character(p$time_unit)), p$x_label, fixed = TRUE)
  x_label <- .fig_wrap_title(x_label, w)
  shp <- given(p$shapes, "shapes", rest = shape)
  lty <- given(p$linetypes, "linetypes")
  stroke <- as.numeric(opt("censor_stroke", 0.6))
  size <- as.numeric(opt("censor_size", 3))
  g <- ggsurvfit::ggsurvfit(km_fit, linewidth = as.numeric(opt("line_width", 0.3)),
                            linetype_aes = length(lty) > 0L)
  # the censor marks: the series' mark, or each group's own shape
  if (length(shp)) {
    cens <- ggsurvfit::tidy_survfit(km_fit)
    cens <- cens[cens$n.censor > 0, , drop = FALSE]
    cens$strata <- as.character(cens$strata)
    g <- g + ggplot2::geom_point(data = cens, inherit.aes = FALSE, size = size, stroke = stroke,
                                 ggplot2::aes(x = .data$time, y = .data$estimate, colour = .data$strata,
                                              shape = .data$strata)) +
      ggplot2::scale_shape_manual(values = shp, breaks = lv, labels = lab)
  } else {
    g <- g + ggsurvfit::add_censor_mark(shape = shape, size = size, stroke = stroke)
  }
  g <- g + ggplot2::scale_colour_manual(values = pal, breaks = lv, labels = lab)
  if (length(lty)) {
    g <- g + ggplot2::scale_linetype_manual(values = lty, breaks = lv, labels = lab)
  }
  # (no x_breaks: the ticks follow the time unit, time_breaks() (SR1392): the figure program's own
  # helper where it runs there, else the package's one -- by name, so that the program's copy of
  # this function does not carry the package's lookup)
  ticks <- get0("time_breaks", mode = "function") %||%
    utils::getFromNamespace(".fig_helpers_env", "tflspec")()$time_breaks
  ticks <- ticks(p$time_unit, max(km_fit$time, na.rm = TRUE), p$x_min, p$x_max)
  g <- g +
    ggplot2::scale_x_continuous(limits = c(0, NA), breaks = p$x_breaks %||% ticks,
                                expand = ggplot2::expansion(mult = c(0, 0.03))) +
    ggplot2::scale_y_continuous(limits = c(0, 1), breaks = p$y_breaks %||% seq(0, 1, as.numeric(opt("y_by", 0.2))),
                                expand = ggplot2::expansion(mult = c(0, 0.02)))
  ref <- list(colour = opt("ref_line_colour", "grey50"), linetype = opt("ref_linetype", "dashed"),
              linewidth = as.numeric(opt("ref_line_width", 0.5)))
  if (length(p$ref_x)) g <- g + do.call(ggplot2::geom_vline, c(list(xintercept = p$ref_x), ref))
  if (length(p$ref_y)) g <- g + do.call(ggplot2::geom_hline, c(list(yintercept = p$ref_y), ref))
  # only what is shown: the estimates do not change
  if (!is.null(p$x_min) || !is.null(p$x_max) || !is.null(p$y_min) || !is.null(p$y_max)) {
    g <- g + ggplot2::coord_cartesian(xlim = c(p$x_min %||% 0, p$x_max %||% NA),
                                      ylim = c(p$y_min %||% 0, p$y_max %||% 1))
  }
  # (the legend's title on each scale the figure has)
  ttl <- list(colour = p$legend_title)
  if (length(shp)) ttl$shape <- p$legend_title
  if (length(lty)) ttl$linetype <- p$legend_title
  g + do.call(ggplot2::labs, c(list(x = x_label, y = .fig_wrap_title(p$y_label, w)), ttl)) +
    .fig_fn_theme(opt("theme", "boxed"), as.numeric(opt("base_size", 10))) +
    .fig_fn_legend(p$legend_position, title = !is.null(p$legend_title))
}

# Each level's legend text: the level and its N from BIGN ("Drug X (N=20)")
# (the rows of the by variable, when the ARD names its variable)
.km_legend_labels <- function(lv, ard, by = NULL, id = "BIGN", text = lv) {
  if (is.null(ard) || !NROW(ard)) return(text)
  b <- .fig_fn_rows(ard, id)
  if (!all(c("variable_level", "stat_name", "stat") %in% names(b))) return(text)
  keep <- .fig_fn_chr(b$stat_name) == "n"
  if (!is.null(by) && "variable" %in% names(b)) keep <- keep & .fig_fn_chr(b$variable) == by
  b <- b[keep, , drop = FALSE]
  n <- stats::setNames(.fig_fn_num(b$stat), .fig_fn_chr(b$variable_level))
  n <- n[!duplicated(names(n))]
  ifelse(lv %in% names(n), sprintf("%s (N=%s)", text, format(n[lv], trim = TRUE, scientific = FALSE)), text)
}

# A variable's code list (its labels named by their codes): the one given,
# else the program's cl_<variable> (.cl_name()'s), else NULL
.fig_codelist <- function(var, codelist = NULL, env = parent.frame()) {
  if (is.null(codelist) && is.character(var) && length(var) == 1L && !is.na(var)) {
    codelist <- get0(paste0("cl_", gsub("[^a-z0-9]+", "_", tolower(var))), envir = env)
  }
  if (is.character(codelist) && !is.null(names(codelist))) codelist
}

#' A variable's labels in the report's code list, for a figure
#'
#' The text a figure shows for each value of a variable is its label in the
#' report's code list of that variable, the list the program's head defines
#' as `cl_<variable>` (`cl_trt01a <- c(A = "Drug X", P = "Control")`).  A
#' value the list does not have, and every value of a variable with no
#' list, is shown as it is.  The data, the models and the ARD keep the
#' codes (in the order of the list); the values a report gives
#' by group (colours, shapes, line types) are keyed by the code or by the label
#' (tfl_group_keys()): only the drawing shows the labels, as a table's
#' plan_labels() does.  The
#' series templates' figures give it to their scales' `labels`.
#'
#' @param var The variable's name.
#' @param codelist The code list, a character vector with each label named
#'   by its code (anything else counts as no list); `NULL`: the program's
#'   `cl_<variable>`, when it has one.
#' @param env Where the program's code lists are: the caller's.
#' @return A function of the values that gives their labels, for a ggplot2
#'   scale's `labels`.
#' @examples
#' tfl_code_labels("TRT01A", c(A = "Drug X", P = "Control"))(c("P", "A", "X"))
#' @export
tfl_code_labels <- function(var, codelist = NULL, env = parent.frame()) {
  codelist <- .fig_codelist(var, codelist, env)
  function(x) {
    x <- as.character(x)
    if (is.null(codelist)) return(x)
    lab <- unname(codelist)[match(x, names(codelist))]
    ifelse(is.na(lab), x, lab)
  }
}

#' The groups a figure's `colours`, `shapes` or `linetypes` name, by their values
#'
#' A figure's `colours`, `shapes` and `linetypes` give a value for each of the
#' groups; the key of a group is its value in the data or its label in the
#' report's code list (`cl_<variable>`), as the legend shows it.  This gives
#' the values keyed by the groups' values, for a ggplot2 manual scale.  Where a
#' text is one group's value and another's label, the value wins.  A key of a
#' group the code list has but this report's data has not is let through (a
#' study writes its colours once for all its reports).  A key that is neither
#' stops, naming the groups; so does a group named twice (by its value and by
#' its label).  A group with no key, beside one that has a key, looks as it does
#' when nothing is given (`rest`).
#' Values with no names at all are returned as they are (a ggplot2 manual
#' scale takes them in the order of the groups); of a partly named `x` only
#' the names there are translated and checked.
#'
#' @param x The values, each named by a key (a named vector or list); `NULL`
#'   for none.
#' @param groups The groups' values in the data (a vector, a factor's levels
#'   are its values).
#' @param var The group variable's name.
#' @param arg The argument's name, for the message.
#' @param codelist,env The groups' code list, as tfl_code_labels() takes it.
#' @param fill `TRUE` for a fill scale: a value's `fill`, else its `colour`.
#' @param rest What a group with no value of its own gets where another group
#'   has one, in the groups' order (repeated); `NULL`: what a scale draws with
#'   nothing given -- the figure style's treatment colours (by the group's name
#'   where the palette names them), a dot, a solid line.
#'
#' A code list's values may carry `colour`, `fill`, `shape` and `linetype`
#' (`{value: Placebo, colour: "#7F7F7F"}`); a figure's program holds them as
#' `cl_<variable>_colour` and so on, which are read here (from `env`).  A
#' group's value is then taken from `x`, else from the code list, else from
#' `rest`.
#' @return `x` with its names made the groups' values, one value for each group
#'   of the data; `x` as it is where its values have no names.
#' @examples
#' tfl_group_keys(c(`Drug X` = "red"), c("A", "B"), "TRT01A",
#'                codelist = c(A = "Drug X", B = "Control"))
#' @export
tfl_group_keys <- function(x = NULL, groups, var = NULL, arg = "colours", codelist = NULL, env = parent.frame(),
                           fill = FALSE, rest = NULL) {
  # the code list's own, cl_<variable>_colour ... (one variable's)
  own <- function(attr) {
    if (length(var) == 1L && !is.na(var)) get0(paste0("cl_", gsub("[^a-z0-9]+", "_", tolower(var)), "_", attr), envir = env)
  }
  listed <- own(switch(arg, shapes = "shape", linetypes = "linetype", "colour"))
  if (arg == "colours") {
    fills <- own("fill")
    # (a value with no fill is filled with its colour; a list that says a
    # fill alone leaves the lines their colours of the style)
    if (length(fills)) listed <- if (fill) c(fills, listed[setdiff(names(listed), names(fills))]) else listed %||% fills[0L]
  }
  lv <- .group_levels(groups)
  # each group's: the argument's, else the list's, else the style's (the
  # argument's values with no names go by the order, and are all there is).
  # ggplot2 draws no line and no point of a group its manual scale leaves out
  over <- function(x) {
    if (length(x) && is.null(names(x))) return(x)
    if (is.null(listed) && (!length(x) || !all(nzchar(names(x))) || all(lv %in% names(x)))) return(x)
    # (with no `rest`, what a scale draws with no list: the style's palette --
    # by name where it names its colours, grey50 a group it does not name --,
    # a dot, a solid line)
    base <- rest %||% switch(arg, shapes = 19, linetypes = "solid", {
      pal <- tfl_fig_palettes()[["treatment"]]
      if (is.null(names(pal))) pal else {
        at <- unname(pal)[match(lv, names(pal))]
        ifelse(is.na(at), "grey50", at)
      }
    })
    # (one kind of value for all groups: a number among names would be read as a
    # letter, or as a dash pattern.  A shape may be a character of the font, `|`;
    # a style's blank mark is none)
    num <- function(v) {
      if (arg == "linetypes") {
        n <- match(as.character(v), 0:6)
        return(ifelse(is.na(n), as.character(v), .cl_linetype_names[n]))
      }
      if (arg != "shapes") return(v)
      n <- .cl_shape_number(v)
      v <- as.character(v)
      font <- is.na(n) & grepl("^(3[2-9]|[4-9][0-9]|1[01][0-9]|12[0-7])$", v)
      n[font] <- as.numeric(v[font])
      sign <- is.na(n) & !is.na(v) & nchar(v) == 1L
      n[sign] <- vapply(v[sign], utf8ToInt, 0L)
      bad <- is.na(n) & !is.na(v)
      if (any(bad)) stop("`shapes`: \"", v[bad][1L], "\" is not a point shape (a number from 0 to 25, or a name).",
                         call. = FALSE)
      n
    }
    out <- stats::setNames(num(rep_len(unname(base), length(lv))), lv)
    for (v in list(listed, x)) {
      at <- intersect(lv, names(v))
      if (length(at)) out[at] <- num(unlist(v[at]))
    }
    out
  }
  if (!length(x)) return(over(x))
  key <- names(x)
  # (values without names go by the order of the groups, as ever; only the names
  # there are get translated and checked)
  if (is.null(key)) return(x)
  if (anyNA(key)) key[is.na(key)] <- ""
  named <- nzchar(key)
  if (!any(named)) return(x)
  cl <- .fig_codelist(var, codelist, env)
  lab <- if (length(cl)) ifelse(is.na(m <- unname(cl)[match(lv, names(cl))]), lv, m) else lv
  to <- vapply(key[named], function(k) {
    if (k %in% lv) return(k)
    if (k %in% lab) return(lv[match(k, lab)])
    if (length(cl) && k %in% names(cl)) return(k)
    if (length(cl) && k %in% unname(cl)) return(names(cl)[match(k, unname(cl))])
    NA_character_
  }, "")
  if (anyNA(to)) {
    shown <- ifelse(lab == lv, lv, paste0(lv, " (", lab, ")"))
    stop("`", arg, "` names ", paste0("\"", key[named][is.na(to)], "\"", collapse = ", "), ": the groups",
         if (length(var) == 1L && !is.na(var)) paste0(" of ", var), " are ", paste(shown, collapse = ", "), ".",
         call. = FALSE)
  }
  if (anyDuplicated(to)) {
    stop("`", arg, "` names the group ", paste0("\"", to[anyDuplicated(to)], "\""), " twice (by its value and by its label).",
         call. = FALSE)
  }
  names(x)[named] <- unname(to)
  over(x)
}

# A point shape as ggplot2's number: a number 0 to 25 or a name of ggplot2's
# (censor_shape's `x` too); NA for another
.cl_shape_numbers <- c(
  "square open" = 0, "circle open" = 1, "triangle open" = 2, "plus" = 3, "cross" = 4,
  "diamond open" = 5, "triangle down open" = 6, "square cross" = 7, "asterisk" = 8,
  "diamond plus" = 9, "circle plus" = 10, "star" = 11, "square plus" = 12, "circle cross" = 13,
  "square triangle" = 14, "triangle square" = 14, "square" = 15, "circle small" = 16,
  "triangle" = 17, "diamond" = 18, "circle" = 19, "bullet" = 20, "circle filled" = 21,
  "square filled" = 22, "diamond filled" = 23, "triangle filled" = 24, "triangle down filled" = 25)
.cl_shape_number <- function(v) {
  v <- as.character(v)
  out <- unname(.cl_shape_numbers[v])
  digits <- grepl("^([0-9]|1[0-9]|2[0-5])$", v)
  out[digits] <- as.numeric(v[digits])
  out[v == "x"] <- 4
  out
}

# The groups in the order ggplot2 draws them: a factor's levels (those no
# record has dropped), else the values as a discrete scale of ggplot2 itself
# orders them; numbers by value, as factor() does.  The missing are no group
.group_levels <- function(g) {
  if (is.numeric(g)) g <- factor(g)
  s <- ggplot2::scale_colour_discrete()
  s$train(g)
  lv <- as.character(s$get_limits())
  lv[!is.na(lv)]
}

#' Each group's name with its N, for a figure's legend
#'
#' The labels of a colour, fill or line type scale: each group with its
#' number of subjects from the report's ARD, `Drug X (N=20)`: the group's
#' label in the report's code list (tfl_code_labels()), its N by its code.
#' A group the analysis does not have keeps its label.  The series
#' templates' figures give it to their scales when `legend_n` is `true`.
#'
#' @param ard The report's ARD (a data frame with `analysis_id`).
#' @param by The group variable's name, as the ARD has it (`variable`).
#' @param id The analysis of the groups' numbers of subjects (its statistic
#'   `n`).
#' @param codelist,env The groups' code list, as tfl_code_labels() takes it.
#' @return A function of the groups' names that gives their labels, for a
#'   ggplot2 scale's `labels`.
#' @examples
#' if (requireNamespace("cards", quietly = TRUE)) {
#'   ard <- cards::ard_tabulate(data.frame(ARM = c("A", "A", "B")), variables = ARM)
#'   ard$analysis_id <- "BIGN"
#'   tfl_legend_n(ard, "ARM")(c("A", "B"))
#' }
#' @export
tfl_legend_n <- function(ard, by, id = "BIGN", codelist = NULL, env = parent.frame()) {
  if (!is.data.frame(ard) || !id %in% .fig_fn_chr(ard$analysis_id)) {
    stop("tfl_legend_n(): the ARD has no analysis ", id, " (the groups' numbers of subjects).", call. = FALSE)
  }
  lab <- tfl_code_labels(by, codelist, env)
  function(x) unname(.km_legend_labels(as.character(x), ard, by, id, text = lab(x)))
}

# ---- scatter points -----------------------------------------------------------------

#' The points of a scatter plot, a subject each
#'
#' The data of the template `f_scatter_ref`: the records (one a subject, or
#' one a subject in each panel when `facet` is given) checked and made ready
#' to draw.  It stops, naming the first subject, when a subject has more than
#' one record.  A record with no `x` or no `y` value (or one that is not a
#' number) is left out, and on a log
#' axis a record whose value is 0 or less; each is counted in a message that
#' gives the number of subjects (with `facet`, of subjects in a panel).  The group variable `by` is made a factor in
#' the order of the report's code list (`cl_<by>`), else the order it has in
#' the data.
#'
#' @param data The records, a data frame with the subject variable.
#' @param x,y The names of the variables on the x and the y axis.
#' @param by The name of the group variable; `NULL` for none.
#' @param facet The name of the panels' variable; `NULL` for none.
#' @param log_x,log_y Whether the axis is a log axis.
#' @param id The name of the subject variable.
#' @param env Where the program's code lists are: the caller's.
#' @return A data frame: the records that are drawn, with `x` and `y` numeric
#'   and, when `by` is given, `by` a factor.
#' @examples
#' d <- data.frame(USUBJID = c("S1", "S2", "S3"), ARM = c("A", "B", "A"),
#'                 BASE = c(1, 2, NA), AVAL = c(2, 3, 4))
#' tfl_scatter_points(d, "BASE", "AVAL", by = "ARM")
#' @export
tfl_scatter_points <- function(data, x, y, by = NULL, facet = NULL, log_x = FALSE, log_y = FALSE,
                               id = "USUBJID", env = parent.frame()) {
  keys <- c(id, facet)
  key <- do.call(paste, c(unname(as.list(data[keys])), sep = "\r"))
  dup <- duplicated(key)
  if (any(dup)) {
    bad <- unique(data[[id]][key %in% key[dup]])
    stop("Each subject must have one record", if (length(facet)) paste0(" in each ", facet),
         " to draw: ", length(bad), " subject", if (length(bad) > 1L) "s have" else " has",
         " more than one; the first is ", bad[1L], ". Write a `where` that leaves one record a ",
         "subject, or make one record a subject in the report's data step.", call. = FALSE)
  }
  num <- function(v) suppressWarnings(as.numeric(v))
  left_out <- function(n, why) {
    if (n > 0L) message(n, " subject", if (n > 1L) "s", " left out of the figure: ", why, ".")
  }
  xv <- num(data[[x]])
  yv <- num(data[[y]])
  na <- is.na(xv) | is.na(yv)
  left_out(length(unique(key[na])), paste0("no value of ", x, " or ", y))
  bad <- !na & ((log_x & xv <= 0) | (log_y & yv <= 0))
  left_out(length(unique(key[bad])),
           paste0("a value of 0 or less on a log axis (", paste(c(if (log_x) x, if (log_y) y), collapse = ", "), ")"))
  out <- data[!na & !bad, , drop = FALSE]
  out[[x]] <- xv[!na & !bad]
  out[[y]] <- yv[!na & !bad]
  if (length(by)) {
    g <- out[[by]]
    cl <- .fig_codelist(by, NULL, env)
    # (a factor the code list does not order, as the data's own, stays as it is)
    if (!is.factor(g) || length(cl)) {
      lv <- if (is.factor(g)) levels(droplevels(g)) else unique(as.character(g))
      g <- factor(as.character(g), levels = c(intersect(names(cl), lv), setdiff(lv, names(cl))))
    }
    out[[by]] <- g
  }
  out
}

# ---- forest_hr ----------------------------------------------------------------------

#' Hazard ratio by subgroup: the figure content of f_forest_hr
#'
#' The ggplot of the template `f_forest_hr` (its content card `forest_hr`): a
#' forest plot of the ARD's `HR` -- `cardx::ard_regression()` of a Cox
#' model, exponentiated, one per condition row (the rows tagged
#' `group1 = "subgroup"`, `group1_level = <subgroup>`, `group2 =
#' "subgroup_lvl"`, `group2_level = <level>`; the first, ALL/ALL, the
#' overall).  A row a condition, in the ARD's order: the hazard ratio of
#' the compared arm and its interval, a dashed line at 1; a heading row
#' above each subgroup's levels.  At the right: N (the model's subjects)
#' and the hazard ratio with its interval; an interval that cannot be estimated,
#' or whose upper end is 1000 or more (a model that did not converge), is `NE`,
#' and the log has a line with the row and the model's own numbers; a row with
#' fewer events than `min_events` is `NC`.  The point, the
#' interval's line, the line at 1 and the theme are the figure style
#' standard's ([tfl_fig_style()], its `forest` rows).
#'
#' @param ard The ARD: the rows of `analysis_id == "HR"` (all rows when
#'   the ARD has no `analysis_id`), stats `estimate`, `conf.low`,
#'   `conf.high`, `n_obs` (and `n_event` for `n_by_arm` and `min_events`).
#' @param params The appearance params, a named list; an unset one takes
#'   its default, and a name not listed here is an error:
#'   - `compare`: the arm or arms shown, each against the reference (`NULL`:
#'     every arm but the reference; an arm with no estimate has `NE` rows).
#'     The reference is the arm of the ARD's `reference_row`, else the first
#'     arm with no interval; naming it, or an arm the ARD has not, is an
#'     error.  An ARD of three
#'     groups or more holds a model of each pair, from the two groups' records.
#'   - `compare_layout`: how several comparisons are shown (one comparison: one figure,
#'     this does not apply): `"colours"` (the default) one panel, each comparison
#'     under the other in each row, in its own colour of the figure style's
#'     `treatment` palette and its own marker shape, a legend below that names
#'     the two groups compared, a line of text each; `"pages"` a figure for each
#'     comparison (a list of ggplots, a page each in the report), the same x
#'     axis; `"panels"` the comparisons' panels side by side, the row names
#'     once at the left, the same x axis.  Too many comparisons or rows for a
#'     page (colours: more than 26 lines high; panels: more than 3 comparisons)
#'     stop with a message that names `"pages"`.
#'   - `subgroup_labels`: the headings, named by the subgroup
#'     (`list(SEX = "Sex")`; `NULL`: the common ADaM variables' labels,
#'     else the subgroup's name).
#'   - `overall_label`: the overall row's name (`"All subjects"`).
#'   - `heading`: the heading of the rows' names (`NULL`: none).
#'   - `favours`: two labels under the axis, left and right of 1
#'     (`c("Favours Drug X", "Favours Control")`; `NULL`: none).
#'   - `x_label`: the x axis's title (`NULL`: `Hazard Ratio (95% CI)`, the
#'     level of `conf_level`).
#'   - `x_breaks`: the x axis's breaks (`NULL`: ggplot2's).
#'   - `x_min`, `x_max`: where the x axis starts and ends.  `NULL` for both: from the data, even about 1; for one: the other
#'     end's mirror about 1.  Only what is shown: an interval that goes
#'     beyond an end has an arrow there, and its text does not change.  An end
#'     of 0 or less, or a start that is not below the end, is an error.
#'   - `ref_x`: the hazard ratios where more vertical reference lines are drawn,
#'     besides the one at 1, as that one (`NULL`: none).
#'   - `size_by_n`: `TRUE`: a point's size by its N (`FALSE`).
#'   - `bold_headings`: `TRUE`: the headings bold (`FALSE`).
#'   - `n_text`: `FALSE`: no N column (`TRUE`).
#'   - `n_by_arm`: arms whose events / subjects are shown, a column each
#'     (`NULL`: none).
#'   - `hr_header`: the heading of the hazard ratio's column (`NULL`:
#'     `HR (95% CI)`, the level of `conf_level`).
#'   - `hr_cell`: the hazard ratio's text, of `estimate`, `conf.low` and
#'     `conf.high` (`"{estimate:.2f} ({conf.low:.2f}, {conf.high:.2f})"`).
#'   - `min_events`: the smallest number of events of the comparison arm and
#'     the reference together for which a row's hazard ratio is shown; a row
#'     with fewer is `NC`, with its N (`NULL`: every row that can be
#'     estimated).
#'   - `conf_level`: the level of the intervals the ARD holds, which the
#'     column's heading and the x axis's title say (`0.95`: 95% CI).
#'   - `axis_title_width`: the number of characters after which the x
#'     axis's title wraps onto a new line, at the spaces between words
#'     (`50`); `NULL`, `NA` or `tfl_unset()`: no wrap.
#' @param codelists The report's code lists, each a variable's labels named
#'   by their codes: each subgroup's levels are shown by their labels, in
#'   its list's order, and the `n_by_arm` columns by their arms' labels
#'   (tfl_code_labels()).  `NULL`: the program's `cl_<variable>`, else the codes.
#' @return A ggplot; for several comparisons with `compare_layout = "pages"` a list of
#'   ggplots, with `"panels"` the panels put together (patchwork).
#' @seealso [km_curves()]
#' @examplesIf requireNamespace("cardx", quietly = TRUE) && requireNamespace("survival", quietly = TRUE) && requireNamespace("broom.helpers", quietly = TRUE)
#' set.seed(1)
#' d <- data.frame(AVAL = rexp(60, 0.1), CNSR = rbinom(60, 1, 0.3),
#'                 ARM = rep(c("Control", "Drug X"), 30))
#' hr <- cardx::ard_regression(survival::coxph(survival::Surv(AVAL, CNSR == 0) ~ ARM, data = d),
#'                             exponentiate = TRUE)
#' forest_hr(hr, list(favours = c("Favours Drug X", "Favours Control")))
#' @importFrom rlang .data
#' @export
forest_hr <- function(ard, params = list(), codelists = NULL) {
  p <- .fig_fn_params(params, list(compare = NULL, compare_layout = "colours", subgroup_labels = NULL,
                                   overall_label = "All subjects", heading = NULL, favours = NULL, x_label = NULL, x_breaks = NULL,
                                   x_min = NULL, x_max = NULL, ref_x = NULL, size_by_n = FALSE, bold_headings = FALSE,
                                   n_text = TRUE, n_by_arm = NULL, hr_header = NULL,
                                   hr_cell = .forest_hr_cell_default, min_events = NULL,
                                   conf_level = 0.95, axis_title_width = .fig_title_width_default),
                      "forest_hr")
  w <- .fig_fn_width(params, p)
  m <- .forest_hr_check(p)
  if (!is.null(m)) stop("forest_hr(): ", m, call. = FALSE)
  est <- .forest_hr_rows(ard, p$compare, p$n_by_arm, p$hr_cell, p$min_events)
  # each subgroup's levels and the arms by their labels in the report's code
  # lists, a subgroup's levels in its list's order (the program's cl_<variable>)
  env <- parent.frame()
  est <- .forest_code_labels(est, codelists, env)
  by <- .forest_by(ard)
  arms <- if (length(p$n_by_arm)) tfl_code_labels(by, codelists[[by %||% ""]], env)(p$n_by_arm)
  ci <- sprintf("(%s%% CI)", .ci_pct(p$conf_level))
  hdr <- p$hr_header %||% paste("HR", ci)
  if (length(attr(est, "comparison")) > 1L) {
    return(.forest_hr_many(est, p, arms, hdr, ci, w, tfl_code_labels(by, codelists[[by %||% ""]], env),
                           # (a comparison's colour and shape: its group's, where the code list says)
                           function(cmps, arg, rest) tfl_group_keys(NULL, factor(cmps, unique(cmps)), by, arg, env = env, rest = rest)))
  }
  .forest_hr_one(est, p, arms, hdr, ci, w)
}

# The figure of one comparison; `lim` the x axis's limits when they are set
# by the other comparisons' figures too, `title` its heading, `left` FALSE:
# no row names at the left (the panels after the first)
.forest_hr_one <- function(est, p, arms, hdr, ci, w, lim_all = NULL, title = NULL, left = TRUE) {
  rows <- .forest_hr_layout(est, p$subgroup_labels, arms, hdr,
                            n_text = isTRUE(p$n_text), overall_label = p$overall_label)
  pts <- rows[!rows$head, , drop = FALSE]
  # the axis's labels, a heading row bold (plotmath: bquote() keeps the
  # text; a phantom keeps a level's indent)
  y_labels <- if (isTRUE(p$bold_headings)) {
    as.expression(Map(function(l, h) {
      if (h) bquote(bold(.(l))) else if (startsWith(l, " ")) bquote(phantom("MM") * .(trimws(l))) else l
    }, rows$label, rows$head))
  } else rows$label
  # the text columns' heading: a row above the top row
  top <- max(rows$y) + 1
  y_labels <- c(y_labels, p$heading %||% "")
  o <- pp_default_options("forest")
  opt <- function(k, d) { x <- o[[k]]; if (is.null(x) || identical(x, "")) d else x }
  base_size <- as.numeric(opt("base_size", 10))
  line_width <- as.numeric(opt("line_width", 0.5))
  g <- .fig_interval_layers(ggplot2::ggplot(pts, ggplot2::aes(x = .data$estimate, y = .data$y)),
                            pts, ref = 1, opt = opt, size_by_n = p$size_by_n, ref_more = p$ref_x)
  if (!is.null(p$favours)) g <- g + .fig_favours_layer(p$favours, 1, -0.3, base_size)
  # the x axis even about 1 (log): the favours' labels a half each; an end
  # given, the panel ends there (the other end its mirror), and an interval
  # that goes beyond has an arrow at that end
  m <- max(abs(log(c(pts$conf.low, pts$conf.high, p$x_breaks, 0.5, 2))), na.rm = TRUE) * 1.05
  given <- .forest_hr_limits(p$x_min, p$x_max)
  lim <- given %||% lim_all %||% exp(c(-m, m))
  ends <- .fig_interval_arrows(pts, lim, log = TRUE)
  if (nrow(ends)) g <- g + .fig_arrow_layer(ends, line_width)
  g +
    ggplot2::scale_x_log10(breaks = p$x_breaks %||% ggplot2::waiver(), limits = lim,
                           oob = function(x, ...) x,
                           expand = if (length(given)) ggplot2::expansion() else ggplot2::waiver()) +
    ggplot2::scale_y_continuous(breaks = c(rows$y, top), labels = y_labels,
                                limits = c(if (is.null(p$favours)) 0.5 else -0.9, top + 0.3),
                                expand = ggplot2::expansion(add = 0.1),
                                sec.axis = ggplot2::dup_axis(breaks = c(rows$y, top),
                                                             labels = c(rows$txt, attr(rows, "heading")),
                                                             name = NULL)) +
    ggplot2::labs(x = .fig_wrap_title(p$x_label %||% paste("Hazard Ratio", ci), w), y = NULL) +
    .fig_fn_theme(opt("theme", "boxed"), base_size) +
    .fig_result_text_theme() +
    ggplot2::theme(axis.ticks.y = ggplot2::element_blank(),
                   legend.position = "none") +
    (if (!is.null(title)) {
      list(ggplot2::labs(title = title),
           ggplot2::theme(plot.title = ggplot2::element_text(hjust = 0.5, face = "bold", size = base_size)))
    }) +
    (if (!left) ggplot2::theme(axis.text.y.left = ggplot2::element_blank()))
}

# The x axis's limits of all comparisons: even about 1 (log), as one figure
# has them
.forest_hr_lim_all <- function(est, p) {
  m <- max(abs(log(c(est$conf.low, est$conf.high, p$x_breaks, 0.5, 2))), na.rm = TRUE) * 1.05
  .forest_hr_limits(p$x_min, p$x_max) %||% exp(c(-m, m))
}

# Several comparisons (`est` has a column `comparison`), by p$compare_layout.  A comparison's
# name: its group and the reference's, by their labels (`lab`)
.forest_hr_many <- function(est, p, arms, hdr, ci, w, lab, listed) {
  lay <- match.arg(as.character(p$compare_layout), c("colours", "pages", "panels"))
  cmps <- attr(est, "comparison")
  ref <- attr(est, "reference")
  names_k <- paste(lab(cmps), "vs", if (length(ref)) lab(ref) else "reference")
  est_k <- lapply(cmps, function(k) {
    e <- est[est$comparison == k, setdiff(names(est), "comparison"), drop = FALSE]
    rownames(e) <- NULL
    e
  })
  lim <- .forest_hr_lim_all(est, p)
  if (lay != "colours") {
    if (lay == "panels" && length(cmps) > 3L) {
      stop(sprintf("forest_hr(): %d comparisons do not fit side by side on a page (3 at most); use compare_layout = \"pages\".",
                   length(cmps)), call. = FALSE)
    }
    one <- function(k) .forest_hr_one(est_k[[k]], p, arms, hdr, ci, w, lim_all = lim, title = names_k[[k]],
                                      left = lay == "pages" || k == 1L)
    plots <- lapply(seq_along(cmps), one)
    if (lay == "pages") return(plots)
    .fig_fn_need("patchwork", "forest_hr")
    return(patchwork::wrap_plots(plots, nrow = 1L))
  }
  # one panel: a row has a line for each comparison
  rows_of <- function(pad = NULL) lapply(est_k, function(e) {
    .forest_hr_layout(e, p$subgroup_labels, arms, hdr, n_text = isTRUE(p$n_text),
                      overall_label = p$overall_label, pad_to = pad)
  })
  first <- rows_of()
  wid <- do.call(pmax, lapply(first, function(r) attr(r, "widths")))
  lays <- rows_of(wid)
  r1 <- lays[[1L]]
  K <- length(cmps)
  h <- ifelse(r1$head, 1L, K)
  # (a row's lines 0.9 of a line apart, so that the digits of two lines stand
  # clear of each other (at 0.75 of a line they touched) and are still seen as
  # a pair, 1.3 lines from the next pair; a heading row has 0.75 of a line.
  # The figure's height in lines: a report's figure is rtfreporter's native
  # size, 5 in high, which leaves 3.8 in for the panel; at 0.147 in a line it
  # holds 26 of them)
  step <- 0.9
  e <- ifelse(r1$head, 0.75, step * (K - 1) + 1.3)
  height <- sum(e) - 0.25
  if (height > 26) {
    stop(sprintf("forest_hr(): %d comparisons of %d rows are %.0f lines high, more than a page holds (26); use compare_layout = \"pages\".",
                 K, nrow(r1), height), call. = FALSE)
  }
  y0 <- height - c(0, cumsum(e))[seq_along(e)]
  top <- height + 1
  ax <- do.call(rbind, lapply(seq_len(nrow(r1)), function(i) {
    j <- seq_len(h[[i]])
    data.frame(y = y0[[i]] - step * (j - 1L), ly = y0[[i]] - step * (h[[i]] - 1L) / 2,
               left = ifelse(j == 1L, r1$label[[i]], ""),
               first = j == 1L, head = r1$head[[i]],
               right = vapply(j, function(jj) if (r1$head[[i]]) "" else lays[[jj]]$txt[[i]], ""),
               stringsAsFactors = FALSE)
  }))
  pts <- do.call(rbind, lapply(seq_len(nrow(r1)), function(i) {
    if (r1$head[[i]]) return(NULL)
    do.call(rbind, lapply(seq_len(K), function(j) {
      x <- lays[[j]][i, c("estimate", "conf.low", "conf.high", "n_obs"), drop = FALSE]
      x$y <- y0[[i]] - step * (j - 1L)
      x$comparison <- factor(names_k[[j]], levels = names_k)
      x
    }))
  }))
  pts <- pts[is.finite(pts$estimate), , drop = FALSE]
  o <- pp_default_options("forest")
  opt <- function(k, d) { x <- o[[k]]; if (is.null(x) || identical(x, "")) d else x }
  base_size <- as.numeric(opt("base_size", 10))
  line_width <- as.numeric(opt("line_width", 0.5))
  marks <- c(15L, 16L, 17L, 18L, 8L, 3L)
  by_place <- unname(tfl_fig_palettes()[["treatment"]])
  pal <- stats::setNames(rep_len(unname(listed(cmps, "colours", by_place) %||% by_place), K), names_k)
  shapes <- stats::setNames(rep_len(unname(listed(cmps, "shapes", marks) %||% marks), K), names_k)
  y_labels <- if (isTRUE(p$bold_headings)) {
    as.expression(Map(function(l, hd) {
      if (hd) bquote(bold(.(l))) else if (startsWith(l, " ")) bquote(phantom("MM") * .(trimws(l))) else l
    }, ax$left, ax$head))
  } else ax$left
  # (the common drawing: a colour and a shape for each comparison, by `grp`)
  pts$grp <- pts$comparison
  g <- .fig_interval_layers(ggplot2::ggplot(pts, ggplot2::aes(x = .data$estimate, y = .data$y)),
                            pts, ref = 1, opt = opt, size_by_n = p$size_by_n, ref_more = p$ref_x, by_group = TRUE,
                            all_groups = !all(names_k %in% pts$grp))
  if (!is.null(p$favours)) g <- g + .fig_favours_layer(p$favours, 1, -0.3, base_size)
  given <- .forest_hr_limits(p$x_min, p$x_max)
  ends <- .fig_interval_arrows(pts, lim, log = TRUE)
  # (an arrow is black here, as the forest plot has always drawn it)
  ends$grp <- NULL
  if (nrow(ends)) g <- g + .fig_arrow_layer(ends, line_width)
  g +
    ggplot2::scale_colour_manual(values = pal, name = NULL, limits = names_k) +
    ggplot2::scale_shape_manual(values = shapes, name = NULL, limits = names_k) +
    ggplot2::scale_x_log10(breaks = p$x_breaks %||% ggplot2::waiver(), limits = lim,
                           oob = function(x, ...) x,
                           expand = if (length(given)) ggplot2::expansion() else ggplot2::waiver()) +
    ggplot2::scale_y_continuous(breaks = c(ax$ly[ax$first], top), labels = c(y_labels[ax$first], p$heading %||% ""),
                                limits = c(if (is.null(p$favours)) 0.5 else -0.9, top + 0.3),
                                expand = ggplot2::expansion(add = 0.1),
                                sec.axis = ggplot2::dup_axis(breaks = c(ax$y, top),
                                                             labels = c(ax$right, attr(r1, "heading")),
                                                             name = NULL)) +
    ggplot2::labs(x = .fig_wrap_title(p$x_label %||% paste("Hazard Ratio", ci), w), y = NULL) +
    .fig_fn_theme(opt("theme", "boxed"), base_size) +
    .fig_result_text_theme() +
    ggplot2::theme(axis.ticks.y = ggplot2::element_blank(),
                   legend.position = "bottom")
}

# A number as text with `digits` decimals, rounded by the study's rule
# (rtfreporter::round_num(), options(rtfreporter.rounding)): the study
# helper fmt_num()'s arithmetic, for code that runs inside tflspec
.fmt_num <- function(x, digits) {
  sprintf(paste0("%.", digits, "f"), rtfreporter::round_num(as.numeric(x), digits))
}

# The HR rows wide: a row a condition (ARD order), the comparison arm's
# estimate, interval, the model's N, and each n_by_arm arm's events/subjects;
# `txt` the hazard ratio's text (`cell`): NE for a row that cannot be
# estimated, NC for one whose two arms have fewer than `min_events` events
.forest_hr_rows <- function(ard, compare = NULL, n_by_arm = NULL, cell = .forest_hr_cell_default,
                            min_events = NULL) {
  a <- .fig_fn_rows(ard, "HR")
  need <- c("variable_level", "stat_name", "stat")
  if (!NROW(a) || !all(need %in% names(a))) {
    stop("forest_hr(): the ARD has no HR rows (variable_level, stat_name, stat).", call. = FALSE)
  }
  sub <- if ("group1_level" %in% names(a)) .fig_fn_chr(a$group1_level) else rep(NA_character_, nrow(a))
  lvl <- if ("group2_level" %in% names(a)) .fig_fn_chr(a$group2_level) else rep(NA_character_, nrow(a))
  sub[is.na(sub)] <- "ALL"
  lvl[is.na(lvl)] <- "ALL"
  cond <- paste(sub, lvl, sep = "\r")
  conds <- unique(cond)
  arm <- .fig_fn_chr(a$variable_level)
  sn <- .fig_fn_chr(a$stat_name)
  val <- .fig_fn_num(a$stat)
  get <- function(cnd, a_lv, s) {
    v <- val[cond == cnd & arm %in% a_lv & sn == s]
    if (length(v)) v[[1L]] else NA_real_
  }
  # the reference and the arms compared with it: all the others, one with no
  # estimate (no event) too, whose rows are NE (an ARD of three groups or more
  # holds each pair's model, the reference's rows once)
  ref <- .forest_hr_ref(a, arm, sn, val, compare)
  arms <- setdiff(ref$arms, ref$ref)
  if (is.null(compare)) {
    if (!length(arms) || !ref$known) stop("forest_hr(): the HR rows have no arm with an interval.", call. = FALSE)
    compare <- arms
  } else if (!all(compare %in% arms)) {
    bad <- setdiff(compare, ref$arms)
    if (!length(bad)) bad <- ref$ref
    stop(sprintf("forest_hr(): `compare` (%s) %s%s.", paste(bad, collapse = ", "),
                 # (records of the reference alone: the HR rows name no arm)
                 if (!length(ref$arms)) "is the reference arm or not an arm of the HR rows" else
                   if (identical(bad, ref$ref)) "is the reference arm" else "is not an arm of the HR rows",
                 if (length(arms)) paste("; one of", paste(arms, collapse = ", ")) else ""), call. = FALSE)
  }
  comparison <- compare
  refs <- ref$ref
  key <- data.frame(subgroup = sub[match(conds, cond)], level = lvl[match(conds, cond)], stringsAsFactors = FALSE)
  one <- function(cmp) {
    .forest_hr_rows_one(cmp, key, conds, cond, arm, sn, val, get, refs, n_by_arm, cell, min_events)
  }
  out <- if (length(comparison) == 1L) one(comparison) else {
    parts <- lapply(comparison, function(cmp) { r <- one(cmp); r$comparison <- cmp; r })
    do.call(rbind, parts)
  }
  attr(out, "comparison") <- comparison
  attr(out, "reference") <- if (length(refs)) refs[[1L]]
  out
}

# The arms of the HR rows and the reference among them: the level the ARD names
# (its statistic `reference_row`); in an ARD that names none, the first arm
# that has no interval in any row.  With other factors in the model, the arms are the
# levels of the variable `compare` is of, else of the first one
.forest_hr_ref <- function(a, arm, sn, val, compare = NULL) {
  v <- if ("variable" %in% names(a)) .fig_fn_chr(a$variable) else rep("", nrow(a))
  own <- !is.na(arm) & v %in% c(v[arm %in% compare], v[!is.na(arm)])[1L]
  arms <- unique(arm[own])
  # (TRUE, or its text)
  yes <- vapply(a$stat, function(x) length(x) > 0L && as.character(x[[1L]]) %in% "TRUE", NA)
  ref <- unique(arm[own & sn == "reference_row" & yes])
  if (!length(ref)) {
    has <- unique(arm[own & sn == "conf.low" & !is.na(val)])
    # (none has one: the first arm, `known` FALSE)
    ref <- setdiff(arms, has)
    return(list(arms = arms, ref = utils::head(ref, 1L), known = length(has) > 0L))
  }
  list(arms = arms, ref = ref[[1L]], known = TRUE)
}

# The log's line of a row whose estimate is not shown: the row, the two groups
# and the model's own numbers
.forest_hr_ne_line <- function(row, comparison, refs) {
  num <- function(x) if (is.na(x)) "NA" else format(signif(x, 4L), digits = 4L, trim = TRUE)
  sprintf("forest_hr(): %s, %s: shown as NE, the interval has no end below 1000; the model gave %s (%s, %s).",
          paste(unique(c(row$subgroup, row$level)), collapse = " "),
          paste(c(comparison, if (length(refs)) refs[[1L]]), collapse = " vs "),
          num(row$estimate), num(row$conf.low), num(row$conf.high))
}

# The rows of one comparison arm; its N is the pair's own: the arm's n_obs and
# the reference's together
.forest_hr_rows_one <- function(comparison, key, conds, cond, arm, sn, val, get, refs, n_by_arm, cell, min_events) {
  out <- data.frame(
    subgroup = key$subgroup, level = key$level,
    estimate = vapply(conds, get, 0, a_lv = comparison, s = "estimate", USE.NAMES = FALSE),
    conf.low = vapply(conds, get, 0, a_lv = comparison, s = "conf.low", USE.NAMES = FALSE),
    conf.high = vapply(conds, get, 0, a_lv = comparison, s = "conf.high", USE.NAMES = FALSE),
    # the model's subjects: its arms' n_obs together
    n_obs = vapply(conds, function(cnd) {
      v <- val[cond == cnd & !is.na(arm) & arm %in% c(comparison, refs) & sn == "n_obs"]
      # (a condition with no record: one n_obs of no arm, 0)
      if (!length(v)) v <- val[cond == cnd & sn == "n_obs"]
      if (length(v)) sum(v) else NA_real_
    }, 0, USE.NAMES = FALSE),
    stringsAsFactors = FALSE)
  for (i in seq_along(n_by_arm)) {
    ev <- vapply(conds, get, 0, a_lv = n_by_arm[[i]], s = "n_event", USE.NAMES = FALSE)
    n <- vapply(conds, get, 0, a_lv = n_by_arm[[i]], s = "n_obs", USE.NAMES = FALSE)
    out[[paste0("n_arm", i)]] <- ifelse(is.na(n), "", sprintf("%s/%s", ev, n))
  }
  ok <- is.finite(out$estimate) & is.finite(out$conf.low) & is.finite(out$conf.high) & out$conf.high < 1000
  txt <- eval(str2lang(.forest_hr_cell_code(cell)), c(as.list(out), list(fmt_num = .fmt_num)), baseenv())
  out$txt <- ifelse(ok, txt, "NE")
  if (!is.null(min_events)) {
    two <- c(comparison, refs)
    ev <- vapply(conds, function(cnd) {
      v <- val[cond == cnd & arm %in% two & sn == "n_event"]
      if (length(v)) sum(v) else NA_real_
    }, 0, USE.NAMES = FALSE)
    if (all(is.na(ev))) stop("forest_hr(): `min_events` needs the HR rows' n_event.", call. = FALSE)
    few <- !is.na(ev) & ev < min_events
    out$txt[few] <- "NC"
    ok <- ok & !few
  }
  # (an estimate there is, not shown: the log has it)
  for (i in which(!ok & out$txt == "NE" & !is.na(out$estimate))) {
    message(.forest_hr_ne_line(out[i, ], comparison, refs))
  }
  out[!ok, c("estimate", "conf.low", "conf.high")] <- NA_real_
  out
}

# The subgroups' levels (est$level, the codes) as their labels in the code
# list of their subgroup's variable, a subgroup's rows in the list's order
# (a level the list does not have after those it has)
.forest_code_labels <- function(est, codelists, env) {
  for (s in setdiff(unique(est$subgroup), "ALL")) {
    cl <- .fig_codelist(s, codelists[[s]], env)
    if (is.null(cl)) next
    i <- which(est$subgroup == s)
    est[i, ] <- est[i[order(match(est$level[i], names(cl)), seq_along(i))], , drop = FALSE]
    est$level[i] <- tfl_code_labels(s, cl)(est$level[i])
  }
  est
}

# The group variable of the HR rows (their `variable`), NULL when none
.forest_by <- function(ard) {
  v <- .fig_fn_chr(.fig_fn_rows(ard, "HR")$variable)
  v <- unique(v[!is.na(v)])
  if (length(v)) v[[1L]]
}

# The rows drawn: a heading above each subgroup's levels (the levels
# indented), the overall row `overall_label`; y from the top; `hr_header`
# the hazard ratio column's heading, `n_text` whether N is a column; `pad_to`
# the least widths of the text columns
.forest_hr_layout <- function(est, subgroup_labels = NULL, n_by_arm = NULL, hr_header = "HR (95% CI)",
                              n_text = TRUE, overall_label = "All subjects", pad_to = NULL) {
  all <- est$subgroup == "ALL"
  subs <- unique(est$subgroup[!all])
  lab <- .forest_sub_labels(subs, subgroup_labels)
  heading <- function(s) if (s %in% names(lab)) lab[[s]] else s
  arm_cols <- if (length(n_by_arm)) paste0("n_arm", seq_along(n_by_arm))
  pieces <- list()
  for (i in seq_len(nrow(est))) {
    r <- est[i, , drop = FALSE]
    is_all <- r$subgroup == "ALL"
    first <- !is_all && !any(est$subgroup[seq_len(i - 1L)] == r$subgroup)
    if (first) {
      h <- r
      h[, c("estimate", "conf.low", "conf.high", "n_obs")] <- NA
      h$label <- heading(r$subgroup)
      h$txt <- ""
      h$head <- TRUE
      pieces[[length(pieces) + 1L]] <- h
    }
    r$label <- if (is_all) overall_label else paste0("    ", r$level)
    r$head <- FALSE
    pieces[[length(pieces) + 1L]] <- r
  }
  rows <- do.call(rbind, pieces)
  rows$y <- .fig_row_y(nrow(rows))
  rownames(rows) <- NULL
  # the text columns at the right, each as wide as its widest (a mono font):
  # N, each n_by_arm arm's events/subjects, the hazard ratio (95% CI)
  cols <- c(if (n_text) list(N = ifelse(is.na(rows$n_obs), "", format(rows$n_obs, trim = TRUE))),
            stats::setNames(lapply(arm_cols, function(k) ifelse(rows$head, "", rows[[k]])),
                            if (length(n_by_arm)) paste(n_by_arm, "E/N") else character()),
            stats::setNames(list(rows$txt), hr_header))
  # (`pad_to`: the columns' widths of the other comparisons, so that all are
  # as wide as the widest)
  # (the digits line up: a whole part right-aligned, the decimals under each other)
  cols <- lapply(cols, .fig_digit_pad)
  txt <- .fig_text_columns(cols, pad_to)
  rows$txt <- txt$rows
  attr(rows, "heading") <- txt$heading
  attr(rows, "widths") <- txt$widths
  rows
}
