# A series template's figure: the program's code (moved out of tpl_fig_code.R,
# tflspec#1340 A1)

# The report's code lists that have labels, as the figure function's
# `codelists` argument's lines (`  codelists = list(`, a variable a line,
# `  )`); nothing when it has none
.fig_series_codelists <- function(output) {
  lv <- .codelist_levels(.codelists_rows(output$codelists, output$id), output$id)
  lv <- lv[!vapply(lv, function(cl) is.null(names(cl)), NA)]
  if (!length(lv)) return(NULL)
  nm <- function(v) ifelse(make.names(v) == v, v, q(v))
  one <- vapply(names(lv), function(v) {
    cl <- lv[[v]]
    paste0("    ", nm(v), " = c(", paste(nm(names(cl)), "=", q(unname(cl)), collapse = ", "), ")")
  }, "")
  c("  codelists = list(", paste0(one, c(rep(",", length(one) - 1L), "")), "  )")
}

# ---- a series template's figure: the content function's call ----------------------

# A figure report resolved from a series template (tfl_template_resolve():
# its `template` attribute is the template's name, `<series>/<template>`)
# whose template names its content in `figure:` (km_curves, forest_hr): the
# program calls that function (.fig_content_table(), tfl_figure_fn()) with
# the report's resolved arguments -- the model object when the function
# takes one (km_fit, made from the data the program's data part made), the
# ARD (`ard`) and the appearance `params` -- into `content`.  NULL when the
# report is not one.
.content_fig_series_code <- function(output, name = "content") {
  if (is.null(output$figure)) return(NULL)
  tp <- attr(output, "template")
  key <- tryCatch(.fig_content_key(output), error = function(e) .ard_stop(conditionMessage(e)))
  if (length(output$content)) {
    .ard_stop(sprintf("%s: a report with `figure:` has no `content:` (the figure content is the call).",
                      output$id))
  }
  fig <- key$name
  e <- .fig_content_table()[[fig]]
  args <- key$args
  # the model: its call with the template's arguments (a required one the
  # report did not give is the resolve's stop, not here)
  model <- NULL
  if (!is.null(e$model)) {
    call <- e$model$call
    for (k in names(args)) {
      v <- args[[k]]
      if (is.character(v) && length(v) == 1L) call <- gsub(paste0("{", k, "}"), v, call, fixed = TRUE)
    }
    left <- regmatches(call, gregexpr("[{][A-Za-z_.]+[}]", call))[[1L]]
    if (length(left)) {
      .ard_stop(sprintf("%s: figure %s needs %s in its `args`.", output$id %||% "report", fig,
                        paste(gsub("[{}]", "", unique(left)), collapse = ", ")))
    }
    model <- .fig_series_model_lines(e$model$arg, call)
  }
  # (a NULL is left out, but where the function reads it, `null`: the
  # template's `!unset`, written `= NULL`)
  given <- args[intersect(e$params, names(args))]
  given <- given[!vapply(given, is.null, NA) | names(given) %in% e$null]
  # the axis titles as they are drawn: wrapped at the width the call passes
  # (the function's default when it passes none), so the program shows them
  # as on the figure -- measured with the `{time_unit}` the function fills
  # (km_curves(): "Time ({time_unit})" is drawn "Time (Days)")
  w <- if ("axis_title_width" %in% names(given)) given[["axis_title_width"]] else
    if ("axis_title_width" %in% e$params) .fig_title_width_default
  fill <- if ("time_unit" %in% e$params) {
    c("{time_unit}" = tools::toTitleCase(as.character(given[["time_unit"]] %||% .km_time_unit_default)))
  }
  for (k in intersect(e$titles, names(given))) given[[k]] <- .fig_wrap_title(given[[k]], w, fill)
  params <- if (length(given)) {
    c("  params = list(",
      paste0("    ", names(given), " = ", vapply(given, .fig_arg_code, ""),
             c(rep(",", length(given) - 1L), "")),
      "  )")
  }
  # (fig_setup.R defines it: the program runs without tflspec, 6-2-7)
  fn <- e$fn
  # the report's code lists with labels: the groups and the levels drawn by
  # their labels (tfl_code_labels(); the data and the ARD keep the codes)
  cls <- .fig_series_codelists(output)
  # (each argument's lines, a comma after each argument but the last)
  blocks <- c(if (!is.null(e$model)) list(paste0("  ", e$model$arg, " = ", e$model$arg)),
              list("  ard = ard"), if (length(params)) list(params), if (length(cls)) list(cls))
  for (k in seq_len(length(blocks) - 1L)) {
    n <- length(blocks[[k]])
    blocks[[k]][n] <- paste0(blocks[[k]][n], ",")
  }
  call_args <- unlist(blocks)
  params <- NULL
  # (the figure style its template's style gives, where it differs from
  # tflspec's catalog: set for the call, then put back)
  fs <- attr(output, "figure_style", exact = TRUE)
  fs_on <- if (length(fs)) {
    c("# the figure style of the template's style (its figure_style:)",
      "fig_style_was <- options(tflspec.fig_style = list(",
      paste0(unlist(lapply(seq_along(fs), function(i) {
        x <- .fig_style_df_lines(fs[[i]])
        x[1L] <- paste0(names(fs)[i], " = ", x[1L])
        if (i < length(fs)) x[length(x)] <- paste0(x[length(x)], ",")
        paste0("  ", x)
      }))), "))")
  }
  code <- c(if (is.character(tp)) sprintf("# template %s: the figure content %s()", tp, e$fn)
            else sprintf("# the figure content %s()", e$fn),
            model, fs_on,
            sprintf("%s <- %s(", name, fn),
            call_args, params,
            ")",
            if (length(fs)) "options(fig_style_was)")
  .fig_code_out(code, character(), character(), character(), ard = TRUE)
}

# A figure style table as the code of its data frame, a line a column
.fig_style_df_lines <- function(d) {
  cols <- vapply(names(d), function(k) sprintf("  %s = c(%s),", k, paste(q(d[[k]]), collapse = ", ")), "")
  c("data.frame(", cols, "  stringsAsFactors = FALSE)")
}

# `km_fit <- ggsurvfit::survfit2(a, b)` as `km_fit <- f(` one argument a
# line `)`: the call's top-level arguments split
.fig_series_model_lines <- function(name, call) {
  ex <- str2lang(call)
  fn <- paste(deparse(ex[[1L]]), collapse = "")
  a <- as.list(ex)[-1L]
  txt <- vapply(seq_along(a), function(i) {
    v <- paste(deparse(a[[i]], width.cutoff = 500L), collapse = " ")
    if (nzchar(names(a)[i] %||% "")) paste(names(a)[i], "=", v) else v
  }, "")
  c(sprintf("%s <- %s(", name, fn),
    paste0("  ", txt, c(rep(",", length(txt) - 1L), "")),
    ")")
}
