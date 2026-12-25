# Moved out of R/tpl_fig_code.R (attic; not built into the package).

# ---- figure templates: the call (tfl_tpl()) and a report's program ---------------
#
# A figure template is called as a table's is: tfl_tpl(<data>, "<name>", ...)
# on the data the program made (its data steps: the dataset read, the
# analysis set's subjects, the parameter), a ggplot back.  The arguments
# of the data steps (tfl_param(step = "data")) are the program's, not the
# call's.  (The figures' former functions, tpl_mean_se() ..., stay.)

# Parameters the data step takes (step "data"); the rest the call's
.tpl_fig_data_stage <- function(params, names = c("population", "subset", "data", "where")) {
  lapply(params, function(p) {
    if (p$name %in% names) p$step <- "data"
    p
  })
}

# The design the call draws, from the template's arguments: the layout's
# (its root's) function, by name
.tpl_fig_draws <- list(
  km = function(a, name = "km") .tpl_km_layout(a, name),
  mean_se = function(a) {
    .tpl_mean_design("se", a$group, a$value, a$visit_var, a$visit_order, a$param, a$data)
  },
  mean_ci = function(a) {
    .tpl_mean_design("ci", a$group, a$value, a$visit_var, a$visit_order, a$param, a$data)
  },
  waterfall = function(a) .tpl_wf_design(a$value, a$by_response, a$param, a$data, a$where),
  forest_hr = function(a) {
    f <- .tpl_forest_design(a$group, a$subgroups, a$comparison, .tpl_forest_look_args(a),
                            ref = a$ref)
    # (the text column beside it: tpl_forest_layout(), after the report's items)
    f$content <- Filter(function(it) !identical(it$fn, "text_column"), f$content)
    f
  })

# The arguments of a call: a column bare or as text (a parameter of type
# vars), any other value as it is
.tpl_fig_dots <- function(t, dots, fn) {
  if (length(dots) && (is.null(names(dots)) || any(!nzchar(names(dots))))) {
    .ard_stop(sprintf("%s: %s's parameters are given by name.", fn, t$name))
  }
  lapply(stats::setNames(nm = names(dots)), function(k) {
    p <- t$params[[k]]
    if (!is.null(p) && identical(p$type, "vars")) {
      if (isTRUE(p$multiple)) .tpl_cols(dots[[k]]) else .tpl_col(dots[[k]])
    } else rlang::eval_tidy(dots[[k]])
  })
}

# tfl_tpl()'s figure: the template's design drawn on `x`
.tpl_fig_call <- function(t, x, dots) {
  fn <- "tfl_tpl()"
  args <- .tpl_fig_dots(t, dots, fn)
  # `plot`: the figure's other settings (a template without the parameter
  # takes it too, as its former function did)
  plot <- NULL
  if (!"plot" %in% names(t$params)) {
    plot <- args$plot
    args$plot <- NULL
  }
  data_stage <- names(args)[vapply(names(args), function(k) {
    identical(t$params[[k]]$step, "data")
  }, NA)]
  if (length(data_stage)) {
    .ard_stop(sprintf(paste0("%s: %s's %s: the program's data step's (the data `x` is made ",
                             "with it), not the call's."),
                      fn, t$name, paste(sQuote(data_stage, FALSE), collapse = ", ")))
  }
  # (the data step's parameters: not needed by the call)
  for (k in names(t$params)) if (identical(t$params[[k]]$step, "data")) t$params[[k]]$required <- FALSE
  a <- .tpl_args(t, args, fn)
  root <- t$root %||% t$name
  draw <- .tpl_fig_draws[[root]]
  if (is.null(draw)) {
    .ard_stop(sprintf("%s: %s is a figure template of %s; tfl_tpl() draws tflspec's.", fn, t$name,
                      t$package %||% "tflspec"))
  }
  form <- .tpl_fig_forms[[root]] %||% list()
  # (the template's name: what its warnings say)
  f <- if ("name" %in% names(formals(draw))) draw(a, t$name) else draw(a)
  .tpl_fig_draw(t$name, f, x, plot, as = if (identical(form$input, "ard")) "ard" else "df")
}
