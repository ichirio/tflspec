# The helpers a figure program sources: the style standard as data, and
# theme_tfl() / scale_colour_tfl() / tfl_marker() / tfl_save() / tfl_check()
# as plain ggplot2 code.  Programs written by hand -- or by an AI -- get the
# same look and the same checks as the generated ones, and depend on
# ggplot2 only, not on tflspec.

#' The helper script of a study's figure programs
#'
#' `tfl_fig_setup_code()` writes the figure style standard ([tfl_fig_style()]) as
#' data -- `tfl_settings`, `tfl_palettes`, `tfl_markers` -- followed by
#' helpers in plain ggplot2:
#'
#' * `theme_tfl(type)` -- the standard's theme, font sizes, lines and ticks;
#' * `scale_colour_tfl(palette)` / `scale_fill_tfl()` / `tfl_colours()` --
#'   the standard's palettes (an ordered one given more groups than it has
#'   colours repeats them, with a warning);
#' * `tfl_shapes(values)` / `tfl_linetypes(values)` -- the arms' shapes and
#'   line types of the standard (`treatment_shapes`, `treatment_linetypes`;
#'   `NULL` when it has none);
#' * `tfl_marker(name)` -- an event or symbol marker (`Death`, `censor` ...);
#' * `tfl_save(plot, file, type)` -- `ggsave()` at the standard's size;
#' * `tfl_km_risk(ard, fit, divisor = 1)` -- a KM figure's number at risk
#'   from the KM table's ARD (`cardx::ard_survival_survfit(times = )`),
#'   checked against the curve.  The ARD's times are in the analysis data's
#'   unit; `divisor` turns them into the axis's (1 when they already are,
#'   e.g. when the table's data was converted by `tte_time()`);
#' * `tfl_check(plot, levels = )` -- the checks of [tfl_check_fig()].
#'
#' The script also sets `options(tflspec.fig_style =)` to the same tables
#' (`colours` rebuilt from `tfl_palettes`), so that [km_curves()] and
#' [forest_hr()], which read the style from that option, draw with the
#' study's treatment colours like the rest of the program.  The script
#' defines these figure functions too (with `rate_plot()`).
#'
#' A figure program sources it (`source("programs/tfl/fig_setup.R")`) and
#' ends with `tfl_check(plot)`.  `tfl_check_fig()` runs the same checks from
#' R, against the style in use.
#'
#' @param style A figure style ([tfl_fig_style()]).
#' @param date The date stamped in the banner.
#' @param plot A ggplot (or a patchwork of them).
#' @param levels The values the legend must show, in this order.
#' @param quiet `TRUE` leaves out the summary message.
#' @return `tfl_fig_setup_code()`: the script, one element per line.
#'   `tfl_check_fig()`: invisibly, a list: `problems` (each also a warning
#'   starting "Figure check:"), `notes`, `fingerprint` (an md5 of the drawn
#'   data, to tell whether a figure changed between two runs).
#' @examples
#' path <- tempfile(fileext = ".R")
#' writeLines(tfl_fig_setup_code(), path, useBytes = TRUE)
#' # The script sets the style option, so keep the old value to put back
#' old <- options(tflspec.fig_style = getOption("tflspec.fig_style"))
#' fig <- new.env()
#' source(path, local = fig, encoding = "UTF-8")
#' ggplot2::ggplot(mtcars, ggplot2::aes(wt, mpg)) +
#'   ggplot2::geom_point() + fig$theme_tfl()
#' options(old)
#' unlink(path)
#' @export
tfl_fig_setup_code <- function(style = tfl_fig_style(), date = Sys.Date()) {
  tables <- .fig_style_code(.fs_fill(style))
  helpers <- readLines(system.file("fig", "fig_helpers.R", package = "tflspec"),
                       warn = FALSE, encoding = "UTF-8")
  .drop_attached_ns(c(
    "# ============================================================================",
    "#  The figure style standard and the helpers of the figure programs",
    "#  (theme_tfl, scale_colour_tfl, tfl_marker, tfl_save, tfl_check).",
    paste0("#  Generated  : tflspec ", .pkg_version("tflspec"), ", ",
           format(date, "%Y-%m-%d")),
    "# ============================================================================",
    "",
    tables$settings,
    "",
    tables$colours,
    "",
    tables$markers,
    "",
    "# km_curves() and forest_hr() read the style from this option: the same tables",
    "options(tflspec.fig_style = list(",
    "  settings = tfl_settings,",
    "  colours = data.frame(",
    "    palette = rep(names(tfl_palettes), lengths(tfl_palettes)),",
    "    value = unlist(lapply(tfl_palettes, function(p)",
    "      if (is.null(names(p))) rep(NA_character_, length(p)) else names(p)),",
    "      use.names = FALSE),",
    "    colour = unlist(tfl_palettes, use.names = FALSE),",
    "    stringsAsFactors = FALSE),",
    "  markers = tfl_markers))",
    "",
    .fig_unit_guard(),
    "",
    helpers,
    "",
    # (the figure functions a report's `figure:` calls, and what they use:
    # tflspec's own, written here; their style is the tables above, 6-2-7)
    .fn_defs_lines(c("km_curves", "forest_hr", "rate_plot", "tfl_km_summary", "ggplot_add.tfl_km_below", "widthDetails.tfl_kms_frame", "heightDetails.tfl_kms_frame",
                     "makeContent.tfl_kms_frame", "tfl_legend_n", "tfl_code_labels", "tfl_group_keys", "tfl_scatter_points", .fig_page_fns),
                   shims = list(tfl_fig_style = c(
      "function() list(",
      "  settings = tfl_settings,",
      "  colours = data.frame(",
      "    palette = rep(names(tfl_palettes), lengths(tfl_palettes)),",
      "    value = unlist(lapply(tfl_palettes, function(p)",
      "      if (is.null(names(p))) rep(NA_character_, length(p)) else names(p)),",
      "      use.names = FALSE),",
      "    colour = unlist(tfl_palettes, use.names = FALSE),",
      "    stringsAsFactors = FALSE),",
      "  markers = tfl_markers)")))))
}

# the pagination functions a generated figure program calls (R/fig_paginate.R)
.fig_page_fns <- c("fig_paginate", "fig_page_split", "fig_page_y", "fig_rtfplots", "fig_save_pages")

#' @rdname tfl_fig_setup_code
#' @export
tfl_check_fig <- function(plot, levels = NULL, quiet = FALSE) {
  e <- new.env(parent = globalenv())
  .fig_setup_eval(e)
  e$tfl_check(plot, levels = levels, quiet = quiet)
}

# A figure style's tables as the code of the objects the setup's helpers
# read: `settings` (tfl_settings), `colours` (tfl_palettes) and `markers`
# (tfl_markers), each the lines of one assignment; only those `style` has.
.fig_style_code <- function(style) {
  vec <- function(x) paste0("c(", paste(q(x), collapse = ", "), ")")
  df_code <- function(name, d) {
    d <- d[setdiff(names(d), "note")]
    cols <- vapply(names(d), function(k) sprintf("  %s = %s", k, vec(d[[k]])),
                   character(1))
    c(sprintf("%s <- data.frame(", name),
      paste0(cols, ","),
      "  stringsAsFactors = FALSE)")
  }
  pal_code <- function(pals) {
    x <- vapply(names(pals), function(n) {
      p <- pals[[n]]
      v <- if (is.null(names(p))) vec(p) else
        paste0("c(", paste(sprintf("%s = %s", q(names(p)), q(p)), collapse = ", "), ")")
      sprintf("  %s = %s", encodeString(n, quote = "`"), v)
    }, character(1))
    c("tfl_palettes <- list(", paste0(x, c(rep(",", length(x) - 1L), "")), ")")
  }
  out <- list()
  if (!is.null(style$settings)) out$settings <- df_code("tfl_settings", style$settings)
  if (!is.null(style$colours)) out$colours <- pal_code(.fs_palettes(style))
  if (!is.null(style$markers)) out$markers <- df_code("tfl_markers", style$markers)
  out
}

# A figure style's difference (R/tpl_chain.R .tpl_fig_style_diff()) as the
# lines of a program that follow its setup: a line a setting that changes
# (a row the setup's table has not is added), and a whole colours or markers
# table that differs.  The lines read as a person would write them.
.fig_style_set_code <- function(fs) {
  out <- character()
  s <- fs$settings
  if (is.data.frame(s) && nrow(s)) {
    known <- paste(s$type, s$key) %in% paste(.fig_style_builtin()$settings$type, .fig_style_builtin()$settings$key)
    out <- vapply(seq_len(nrow(s)), function(i) {
      ty <- if (is.na(s$type[i])) "is.na(tfl_settings$type)" else paste0("tfl_settings$type %in% ", q(s$type[i]))
      if (known[i]) {
        paste0("tfl_settings$value[tfl_settings$key %in% ", q(s$key[i]), " & ", ty, "] <- ", q(s$value[i]))
      } else {
        paste0("tfl_settings[nrow(tfl_settings) + 1L, c(\"type\", \"key\", \"value\")] <- list(",
               q(s$type[i]), ", ", q(s$key[i]), ", ", q(s$value[i]), ")")
      }
    }, "")
  }
  # (a colours or markers table that differs is written whole: a palette is
  # read by its name and a marker by its label, and a row of them the table
  # lacks is not filled in from tflspec's own, as a settings row is -- a
  # partial table would lose the other palettes and markers)
  rest <- fs[setdiff(names(fs), "settings")]
  c(out, if (length(rest)) unlist(.fig_style_code(rest), use.names = FALSE))
}

# The setup script run into `env` for tflspec's own use: the style option it
# sets is put back, so a call does not change the session's options.
.fig_setup_eval <- function(env, style = tfl_fig_style()) {
  old <- options(tflspec.fig_style = getOption("tflspec.fig_style"))
  on.exit(options(old), add = TRUE)
  eval(parse(text = tfl_fig_setup_code(style), encoding = "UTF-8"), envir = env)
  invisible(env)
}

# What a study's setup gives a figure report's code before it runs, evaluated
# into `env`: programs/study_helpers.R (tfl_helpers_code(): fmt_num(),
# order_levels(), tte_time() ...), then programs/tfl/fig_setup.R
# (tfl_fig_setup_code(): theme_tfl() ... and the days_per_* constants, each
# unless the session has it -- a study's own value, set in its setup, wins).
# A report's content code carries none of them: what
# runs it outside the study's program gives them here, the same lines.
.study_setup_eval <- function(env) {
  eval(parse(text = tfl_helpers_code(), encoding = "UTF-8"), envir = env)
  .fig_setup_eval(env)
}

# The figure helpers (inst/fig/fig_helpers.R) as an environment, once a session: the
# package's own figure functions use the same helper a figure program does
# (time_breaks(): one rule for the time axis's ticks, SR1392)
.fig_helpers_env <- function() {
  if (is.null(.helpers_memo$fig)) {
    env <- new.env(parent = globalenv())
    eval(parse(system.file("fig", "fig_helpers.R", package = "tflspec"), keep.source = FALSE,
               encoding = "UTF-8"), env)
    .helpers_memo$fig <- env
  }
  .helpers_memo$fig
}
