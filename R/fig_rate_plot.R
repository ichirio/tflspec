# ---- rate_plot: the figure content of f_rate_plot -------------------------------------
#
# spec 3-28.  A row a term: each group's percentage of subjects as a point in
# the left figure, the risk difference of two groups with its interval in the
# right one, the row labels at the left and text columns at the right.  The
# figure reads the ARD of the template (BIGN, the percentage rows, the
# difference rows) and counts nothing.

.rate_plot_cell_default <- "{estimate:.1f%} ({conf.low:.1f%}, {conf.high:.1f%})"

# rate_plot()'s rules on its params' values (.fig_content_table() `check`)
.rate_plot_check <- function(p) {
  p <- .rate_plot_norm(p)
  one <- function(v) is.numeric(v) && length(v) == 1L && !is.na(v)
  n <- length(p$favours)
  if (!is.null(p$favours) && n != 2L) {
    return(sprintf("favours is two labels, left and right of 0; %d given.", n))
  }
  cl <- p$conf_level
  if (!is.null(cl) && (!one(cl) || cl <= 0 || cl >= 1)) {
    return("conf_level is a number between 0 and 1 (0.95: 95%).")
  }
  if (length(p$ref_group) > 1L) {
    return(sprintf("ref_group is one group, the control group; %d given.", length(p$ref_group)))
  }
  if (length(p$ref_group) && p$ref_group %in% p$compare) {
    return(sprintf("compare has the control group, %s; the groups compared are the others.", p$ref_group))
  }
  if (anyDuplicated(p$compare)) return("compare names a group twice.")
  if (!is.null(p$sort_by) && !p$sort_by %in% c("risk_diff", "none")) {
    return("sort_by is risk_diff (the largest risk difference first) or none (the order given).")
  }
  w <- p$widths
  if (!is.null(w) && (!is.numeric(w) || length(w) != 3L || anyNA(w) || any(w <= 0))) {
    return("widths is three numbers above 0: the row labels, the left figure and the right figure.")
  }
  if (!is.null(p$rate_max) && !(one(p$rate_max) && p$rate_max > 0)) {
    return("rate_max is a number above 0 (a percentage).")
  }
  for (k in c("risk_diff_min", "risk_diff_max")) {
    if (!is.null(p[[k]]) && !one(p[[k]])) return(sprintf("%s is a number (percentage points).", k))
  }
  lo <- p$risk_diff_min
  hi <- p$risk_diff_max
  if (!is.null(lo) && !is.null(hi) && lo >= hi) {
    return(sprintf("risk_diff_min, %s, is not below risk_diff_max, %s.", format(lo), format(hi)))
  }
  if (!is.null(p$risk_diff_cell)) {
    bad <- tryCatch({
      .rate_plot_cell(p$risk_diff_cell, 0.1, 0.05, 0.15)
      NULL
    }, error = conditionMessage)
    if (!is.null(bad)) return(bad)
  }
  NULL
}

# The params a YAML list gives (a list of values) as vectors
.rate_plot_norm <- function(p) {
  chr <- function(x) if (is.null(x)) NULL else as.character(unlist(x))
  num <- function(x) if (is.null(x)) NULL else suppressWarnings(as.numeric(unlist(x)))
  for (k in c("favours", "n_by_arm", "row_ids", "ref_group", "compare")) p[k] <- list(chr(p[[k]]))
  for (k in c("widths", "rate_breaks", "risk_diff_breaks")) p[k] <- list(num(p[[k]]))
  p
}

# The risk difference's text: `cell`'s tokens {estimate}, {conf.low},
# {conf.high} with their decimals (.1f, and .1f% for a percentage of the
# proportion the ARD holds), by the study's rounding
.rate_plot_cell <- function(cell, estimate, conf_low, conf_high) {
  vals <- list(estimate = estimate, conf.low = conf_low, conf.high = conf_high)
  cell <- gsub("\\n", "\n", as.character(cell), fixed = TRUE)
  m <- gregexpr("[{][^{}]+[}]", cell)
  toks <- regmatches(cell, m)[[1L]]
  out <- rep(cell, length(estimate))
  for (t in unique(toks)) {
    inner <- substr(t, 2L, nchar(t) - 1L)
    at <- regexpr(":", inner, fixed = TRUE)
    nm <- if (at < 0L) inner else substr(inner, 1L, at - 1L)
    sp <- if (at < 0L) "" else substr(inner, at + 1L, nchar(inner))
    if (!nm %in% names(vals)) {
      stop(sprintf("risk_diff_cell: %s is not one of the columns; write {estimate}, {conf.low} or {conf.high} (a format as {estimate:.1f%%}).",
                   t), call. = FALSE)
    }
    d <- regmatches(sp, regexec("^[.]([0-9]{1,2})f(%?)$", sp))[[1L]]
    if (nzchar(sp) && !length(d)) {
      stop(sprintf("risk_diff_cell: {%s:%s} -- a format is .<decimals>f, or .<decimals>f%% for a percentage ({estimate:.1f%%}).",
                   nm, sp), call. = FALSE)
    }
    v <- vals[[nm]]
    txt <- if (!length(d)) format(v) else {
      if (nzchar(d[3L])) v <- v * 100
      .fmt_num(v, as.integer(d[2L]))
    }
    for (i in seq_along(out)) out[i] <- gsub(t, txt[i], out[i], fixed = TRUE)
  }
  out
}

#' Rates by group beside the risk difference: the figure content of f_rate_plot
#'
#' The ggplot of the template `f_rate_plot` (its content card `rate_plot`): a
#' row a term (a value of a variable, or a condition).  At the left the row's
#' name, then a figure with each group's percentage of subjects as a point,
#' then a figure with the risk difference of two groups as a point and its
#' confidence interval as a line, a dashed line at 0, and at the right text
#' columns (each group's n/N, the difference and its interval).  The rows
#' are those of the ARD (the percentage rows' `analysis_id` is `RATE`, or each
#' row's id, and the difference rows' `RD_RATE`, or `RD_<id>`); `BIGN` names
#' the groups.  The Total, when the ARD has it, is not drawn.  Nothing is
#' counted here: n, N, the percentages and the differences are the ARD's.
#' More rows than `max_rows` are split over pages, on the same axes (the value
#' is then a list of plots, a page each).
#' A page with fewer rows than `max_rows` (the last of several, or the only
#' one) has its figures only as high as its rows, a row as high as on a full
#' page, the room left empty below.
#'
#' @param ard The ARD of the template.
#' @param params The appearance params, a named list; an unset one takes its
#'   default (a name that is not one of these is an error):
#'   - `row_var`: the variable whose values are the rows (`NULL`: the rows
#'     are conditions, named by `row_ids`).
#'   - `row_ids`: the conditions' ids, in the order written.
#'   - `row_labels`: the rows' text, a named list by the value (`row_var`) or
#'     by the id.
#'   - `ref_group`: the control group of the differences (`NULL`: the group
#'     that is not compared, with the ARD's one comparison).
#'   - `compare`: the groups compared with it, each one's difference (the group
#'     minus the control group) in the right figure; several are drawn each
#'     in its group's colour and marker shape, a text column each (`NULL`: the
#'     comparisons the ARD has, a column `compare` of its difference rows).
#'   - `sort_by`: `"risk_diff"` (the largest difference first; a row with no
#'     estimable difference last) or `"none"` (the order given).
#'   - `max_rows`: the most rows a page holds (`16`).
#'   - `heading`: the heading of the row labels (`NULL`: none).
#'   - `n_by_arm`: the groups (their values) whose n/N is a text column
#'     (`NULL`: none).
#'   - `risk_diff_text`: the difference and its interval as a text column
#'     (`TRUE`); `FALSE`: no such column.
#'   - `risk_diff_cell`: that column's text, with `{estimate}`, `{conf.low}`
#'     and `{conf.high}`, each with a format after a colon: `.1f` is one
#'     decimal, with a percent sign after it as a percentage.  By default the
#'     difference and, in brackets, its interval, as percentages with one
#'     decimal.  The text is `NE` when the difference or a limit is missing.
#'   - `risk_diff_header`: that column's heading (`NULL`:
#'     `"Risk difference (%) (95% CI)"`); with several comparisons, or more
#'     than two groups, the heading over the columns, each headed by its two
#'     groups.
#'   - `rate_label`, `risk_diff_label`: the axes' titles
#'     (`"Percentage of subjects"`; `NULL`: `"Risk difference (%) (95% CI)"`).
#'   - `favours`: two labels under the right axis, left and right of 0.  A
#'     difference is the compared group minus the control group: right of 0 the
#'     compared group has more subjects, left of 0 fewer.  For adverse events
#'     the control group's name is the right one (`c("Favours Drug A",
#'     "Favours Placebo")`).
#'   - `rate_max`, `rate_breaks`, `risk_diff_min`, `risk_diff_max`,
#'     `risk_diff_breaks`: the axes (percentages).
#'   - `widths`: the widths of the row labels, the left and the right figure as
#'     a ratio (`NULL`: the row labels as wide as the longest name, the figures
#'     share the rest).
#'   - `axis_title_width`: the most characters on a line of an axis title
#'     (`50`); fewer when the figure is narrower.
#'   - `colours`, `shapes`: the groups' colours and marker shapes, each named
#'     by the group's value or label (`NULL`: the default ones).
#'   - `legend_position`: ggplot2's `legend.position` (`"bottom"`).
#'   - `legend_title`: the legend's title (`""`: none).
#'   - `legend_n`: `TRUE` adds each group's number of subjects (`BIGN`) to the
#'     legend (`FALSE`).
#'   - `conf_level`: the level the headings name (`0.95`); the intervals
#'     themselves are the ARD's.
#'   - `empty_text`: the text shown when the ARD has no rows to draw
#'     (`"No records were reported."`; `""`: nothing).
#' @param codelists The report's code lists, a list by variable name, each a
#'   character vector of labels named by their codes: the groups are shown by
#'   their labels, in the list's order.  `NULL`: the program's
#'   `cl_<variable>`, else the values.
#'
#' @return A patchwork of ggplots (the row labels, the two figures and, when
#'   there are text columns, a fourth part), or, for several pages, a list of
#'   them, a page each.  When there are no rows to draw, a ggplot with
#'   `empty_text`.
#' @seealso [forest_hr()]
#' @examples
#' if (requireNamespace("patchwork", quietly = TRUE)) {
#'   # two events in two groups of 50; the intervals are made up
#'   arm <- c("Drug X", "Control"); ae <- c("Nausea", "Rash")
#'   n <- c(12, 5, 8, 9); d <- (n[c(1, 3)] - n[c(2, 4)]) / 50
#'   ard <- data.frame(
#'     analysis_id = rep(c("BIGN", "RATE", "RD_RATE"), c(2, 8, 6)),
#'     group1 = "TRT01A",
#'     group1_level = c(NA, NA, rep(arm, 2, each = 2), rep(NA, 6)),
#'     variable = rep(c("TRT01A", "AEDECOD"), c(2, 14)),
#'     variable_level = c(arm, rep(ae, each = 4), rep(ae, each = 3)),
#'     stat_name = c("n", "n", rep(c("n", "p"), 4),
#'                   rep(c("estimate", "conf.low", "conf.high"), 2)),
#'     stat = c(50, 50, rbind(n, n / 50), rbind(d, d - 0.15, d + 0.15)))
#'   g <- rate_plot(ard, list(row_var = "AEDECOD", ref_group = "Control"))
#'   f <- tempfile(fileext = ".pdf")
#'   ggplot2::ggsave(f, g, width = 9.5, height = 4)
#'   unlink(f)
#' }
#' @importFrom rlang .data
#' @export
rate_plot <- function(ard, params = list(), codelists = NULL) {
  p <- .fig_fn_params(params, list(row_var = NULL, row_ids = NULL, row_labels = NULL,
                                   ref_group = NULL, compare = NULL, sort_by = "risk_diff", max_rows = 16,
                                   heading = NULL, n_by_arm = NULL, risk_diff_text = TRUE,
                                   risk_diff_cell = .rate_plot_cell_default, risk_diff_header = NULL,
                                   rate_label = "Percentage of subjects", risk_diff_label = NULL,
                                   favours = NULL, rate_max = NULL, rate_breaks = NULL,
                                   risk_diff_min = NULL, risk_diff_max = NULL, risk_diff_breaks = NULL,
                                   widths = NULL, axis_title_width = .fig_title_width_default,
                                   colours = NULL, shapes = NULL, legend_position = "bottom",
                                   legend_title = "", legend_n = FALSE, conf_level = 0.95,
                                   empty_text = "No records were reported."),
                      "rate_plot")
  .fig_fn_need(c("ggplot2", "patchwork"), "rate_plot")
  w <- .fig_fn_width(params, p)
  p <- .rate_plot_norm(p)
  m <- .rate_plot_check(p)
  if (!is.null(m)) stop("rate_plot(): ", m, call. = FALSE)
  max_rows <- .fig_page_max_rows(p$max_rows)
  env <- parent.frame()
  dat <- .rate_plot_data(ard, p)
  if (!nrow(dat$rows)) return(.rate_plot_empty(p$empty_text))
  by <- dat$by
  # the groups in the report's code list's order (a group the list lacks after them)
  cl <- .fig_codelist(by, codelists[[by]], env)
  dat$arms <- c(intersect(names(cl), dat$arms), setdiff(dat$arms, names(cl)))
  # (a key of colours and shapes is a group's value or its label: tfl_group_keys())
  arms <- factor(dat$arms, dat$arms)
  p$colours <- tfl_group_keys(p$colours, arms, by, "colours", codelists[[by]], env,
                              rest = unname(tfl_fig_palettes()[["treatment"]]))
  # (its names of shapes as numbers first: with a code list's shapes beside them, one kind)
  p$shapes <- unlist(lapply(p$shapes, pp_shape_code, default = 16))
  p$shapes <- tfl_group_keys(p$shapes, arms, by, "shapes", codelists[[by]], env, rest = .fig_marker_shapes)
  arm_text <- tfl_code_labels(by, codelists[[by]], env)
  arm_lab <- if (isTRUE(p$legend_n) && "BIGN" %in% .fig_fn_chr(as.data.frame(ard)$analysis_id)) {
    tfl_legend_n(as.data.frame(ard), by, codelist = codelists[[by]], env = env)
  } else arm_text
  rows <- dat$rows
  if (identical(p$sort_by, "risk_diff")) {
    est <- rows$estimate
    rows <- rows[order(is.na(est), -est, seq_len(nrow(rows))), , drop = FALSE]
  }
  rownames(rows) <- NULL
  ci <- sprintf("(%s%% CI)", .ci_pct(p$conf_level))
  o <- pp_default_options("forest")
  opt <- function(k, d) { x <- o[[k]]; if (is.null(x) || identical(x, "")) d else x }
  base_size <- as.numeric(opt("base_size", 10))
  text_pt <- base_size * 0.8
  # the text columns: each as wide as its widest cell over ALL the rows (a
  # page of few rows keeps the same widths)
  cols <- list()
  for (a in p$n_by_arm) {
    cols[[paste(arm_text(a), "n/N")]] <- sprintf("%s/%s", format(rows[[paste0("n_", a)]], trim = TRUE),
                                                 format(rows[[paste0("N_", a)]], trim = TRUE))
  }
  cmps <- dat$cmps
  K <- length(cmps)
  # (more than two groups present: the difference columns name their two groups,
  # under a heading; with two groups there is only one difference, no need)
  named <- K > 1L || length(dat$arms) > 2L
  if (isTRUE(p$risk_diff_text)) {
    for (k in seq_len(K)) {
      est <- rows[[paste0("rd_est", k)]]
      lo <- rows[[paste0("rd_lo", k)]]
      hi <- rows[[paste0("rd_hi", k)]]
      txt <- .rate_plot_cell(p$risk_diff_cell, est / 100, lo / 100, hi / 100)
      txt[is.na(est) | is.na(lo) | is.na(hi)] <- "NE"
      # (one comparison: the heading as always; several: each names its two groups)
      head <- if (!named) p$risk_diff_header %||% paste("Risk difference (%)", ci) else {
        paste0(arm_text(cmps[[k]]), " vs ", arm_text(dat$ref))
      }
      cols[[head]] <- txt
    }
  }
  tc <- NULL
  if (length(cols)) {
    gap <- 0.15
    cw <- vapply(names(cols), function(k) max(.fig_text_width_in(cols[[k]], text_pt),
                                              .fig_text_width_in(k, text_pt, "bold")), 0) * 1.05
    # (the digits of a column line up: its layout, from the cells of ALL the
    # rows; the column is as wide as the aligned cells need)
    dig <- lapply(cols, .fig_digit_layout, size = text_pt)
    cw <- pmax(cw, vapply(dig, function(l) (l$width %||% 0) * 1.05, 0))
    tc <- list(names = names(cols), width = cw, at = cumsum(c(0, cw + gap))[seq_along(cw)],
               total = sum(cw) + gap * (length(cw) - 1L) + 0.1, dig = unname(dig))
    # (several comparisons: a heading over the difference columns, what the numbers are)
    if (isTRUE(p$risk_diff_text) && named) {
      tc$span <- list(label = p$risk_diff_header %||% paste("Risk difference (%)", ci),
                      at = tc$at[length(p$n_by_arm) + 1L])
      # (its width counts: it can be wider than the columns under it)
      need <- .fig_text_width_in(tc$span$label, text_pt, "bold") * 1.05
      have <- tc$total - tc$span$at
      if (need > have) tc$total <- tc$total + (need - have)
    }
    for (i in seq_along(cols)) rows[[paste0("tx", i)]] <- cols[[i]]
  }
  name_in <- max(.fig_text_width_in(rows$label, text_pt), .fig_text_width_in(p$heading, text_pt, "bold")) * 1.05 + 0.1
  # the widths of the four parts: the names (as wide as the longest name,
  # unless `widths` says a ratio), the two figures, the text columns
  panels <- p$widths %||% c(NA, 1, 1)
  widths <- if (is.null(p$widths)) {
    grid::unit(c(name_in, 1, 1, tc$total %||% 0), c("in", "null", "null", "in"))
  } else {
    grid::unit(c(panels, tc$total %||% 0), c("null", "null", "null", "in"))
  }
  # the room a figure's title has, in characters: its panel's share of a
  # nominal width of the figure (the page's body), at most axis_title_width
  nominal <- .rate_plot_width_in - (tc$total %||% 0) - 0.5
  share <- if (is.null(p$widths)) rep((nominal - name_in) / 2, 2) else nominal * p$widths[2:3] / sum(p$widths)
  fit <- pmax(floor(share / (base_size * 0.85 * 0.55 / 72)), 8)
  w_left <- min(w %||% Inf, fit[1L])
  w_right <- min(w %||% Inf, fit[2L])
  # (what every page shares, from ALL the rows: the axes' ranges)
  shared <- function(all) {
    ends <- unlist(all[c(paste0("rd_lo", seq_len(K)), paste0("rd_hi", seq_len(K)))])
    m <- max(abs(c(ends, p$risk_diff_breaks, p$risk_diff_min, p$risk_diff_max, 0)), na.rm = TRUE) * 1.05
    top <- max(c(all$pct_max, p$rate_breaks), na.rm = TRUE)
    list(rd = c(p$risk_diff_min %||% -m, p$risk_diff_max %||% m),
         rate = c(0, p$rate_max %||% (top * 1.1)))
  }
  # (a single page of few rows is short too: its rows as high as on a full page)
  draw <- function(page, sh, slots) {
    .rate_plot_page(page, sh, slots %||% max_rows, p = p, arms = dat$arms, cmps = cmps, tc = tc, ci = ci,
                    w = c(w_left, w_right),
                    widths = widths, opt = opt, base_size = base_size, arm_lab = arm_lab,
                    panel_in = share[2L])
  }
  pages <- fig_paginate(rows, max_rows, draw, shared = shared)
  if (length(pages) == 1L) pages[[1L]] else pages
}

# the nominal width of a figure on the page, inches (the page's body: Letter
# landscape less the margins); titles wrap to what a panel of it can hold
.rate_plot_width_in <- 9.5

# The ARD's rows of the figure: list(by, arms, rows, long).  `rows` a row a
# term (the ARD's order) with the difference (`estimate`, `conf.low`,
# `conf.high`, in percentage points), `pct_<arm>`, `n_<arm>`, `N_<arm>`;
# `long` a row a term and group.  The groups are BIGN's; a group the ARD has
# no row for in a term has n 0 (and the group's N from BIGN).
.rate_plot_data <- function(ard, p) {
  a <- as.data.frame(ard, stringsAsFactors = FALSE)
  id <- .fig_fn_chr(a$analysis_id)
  bign <- a[id %in% "BIGN", , drop = FALSE]
  if (!NROW(bign)) stop("rate_plot(): the ARD has no BIGN rows (the groups' numbers of subjects).", call. = FALSE)
  by <- unique(stats::na.omit(.fig_fn_chr(bign$variable)))[[1L]]
  arms <- unique(stats::na.omit(.fig_fn_chr(bign$variable_level)))
  big <- stats::setNames(vapply(arms, function(x) {
    v <- .fig_fn_num(bign$stat)[.fig_fn_chr(bign$variable_level) %in% x & .fig_fn_chr(bign$stat_name) %in% "n"]
    if (length(v)) v[[1L]] else NA_real_
  }, 0), arms)
  # a group with no subject is not drawn: not in the legend, the axis nor the
  # difference columns (a list's value no record has, SR1527)
  arms <- arms[!(big %in% 0)]
  big <- big[arms]
  by_row <- !is.null(p$row_var)
  ids <- if (by_row) "RATE" else as.character(p$row_ids)
  rd_ids <- if (by_row) "RD_RATE" else paste0("RD_", ids)
  # a row's group: the `group<k>` that is the by variable
  arm_of <- function(r) {
    gk <- grep("^group[0-9]+$", names(r), value = TRUE)
    out <- rep(NA_character_, nrow(r))
    for (k in gk) {
      hit <- .fig_fn_chr(r[[k]]) %in% by
      out[hit] <- .fig_fn_chr(r[[paste0(k, "_level")]])[hit]
    }
    out
  }
  term_of <- function(r, ids_) if (by_row) .fig_fn_chr(r$variable_level) else sub("^RD_", "", .fig_fn_chr(r$analysis_id))
  r <- a[id %in% ids, , drop = FALSE]
  r$.term <- term_of(r)
  r$.arm <- arm_of(r)
  r$.stat <- .fig_fn_chr(r$stat_name)
  r$.val <- .fig_fn_num(r$stat)
  r <- r[!is.na(r$.term) & !is.na(r$.arm) & r$.arm %in% arms, , drop = FALSE]
  terms <- unique(r$.term)
  if (!by_row) terms <- intersect(ids, terms)
  get <- function(t, a_, s) {
    v <- r$.val[r$.term == t & r$.arm == a_ & r$.stat == s]
    if (length(v)) v[[1L]] else NA_real_
  }
  d <- a[id %in% rd_ids, , drop = FALSE]
  d$.term <- term_of(d)
  d$.stat <- .fig_fn_chr(d$stat_name)
  d$.val <- .fig_fn_num(d$stat)
  # the comparisons: the group each difference row is of (the column
  # `compare` of ard_risk_diff_each()); an ARD of one comparison without it:
  # the group that is not the control group
  d$.cmp <- if ("compare" %in% names(d)) .fig_fn_chr(d$compare) else rep(NA_character_, nrow(d))
  have <- unique(stats::na.omit(d$.cmp))
  ref <- p$ref_group
  if (!length(have)) {
    one_cmp <- if (length(p$compare)) p$compare[[1L]] else setdiff(arms, ref)[[1L]]
    have <- one_cmp
    d$.cmp <- rep(one_cmp, nrow(d))
  }
  # (the groups the ARD has a difference of, and that have subjects)
  cmps <- if (length(p$compare)) p$compare else intersect(have, arms)
  if (!all(cmps %in% arms)) {
    stop(sprintf("rate_plot(): the group compared, %s, is not a group of the ARD (%s).",
                 paste(setdiff(cmps, arms), collapse = ", "), paste(arms, collapse = ", ")), call. = FALSE)
  }
  if (!length(ref)) ref <- setdiff(arms, cmps)[1L]
  if (is.na(ref) || !ref %in% arms) {
    stop(sprintf("rate_plot(): the control group (ref_group) is not a group of the ARD (%s).",
                 paste(arms, collapse = ", ")), call. = FALSE)
  }
  rd <- function(t, s, k) {
    v <- d$.val[d$.term == t & d$.stat == s & d$.cmp %in% cmps[[k]]]
    if (length(v)) v[[1L]] * 100 else NA_real_
  }
  lab <- function(t) {
    l <- p$row_labels[[t]]
    if (is.null(l)) t else as.character(l)
  }
  rows <- data.frame(term = terms, label = vapply(terms, lab, ""), stringsAsFactors = FALSE)
  # a column of each comparison's estimate and interval (rd_est<k>, rd_lo<k>,
  # rd_hi<k>); `estimate`, `conf.low` and `conf.high` the first one's (the rows' order)
  for (k in seq_along(cmps)) {
    rows[[paste0("rd_est", k)]] <- vapply(terms, rd, 0, s = "estimate", k = k, USE.NAMES = FALSE)
    rows[[paste0("rd_lo", k)]] <- vapply(terms, rd, 0, s = "conf.low", k = k, USE.NAMES = FALSE)
    rows[[paste0("rd_hi", k)]] <- vapply(terms, rd, 0, s = "conf.high", k = k, USE.NAMES = FALSE)
  }
  rows$estimate <- rows$rd_est1
  rows$conf.low <- rows$rd_lo1
  rows$conf.high <- rows$rd_hi1
  for (x in arms) {
    n <- vapply(terms, get, 0, a_ = x, s = "n", USE.NAMES = FALSE)
    n[is.na(n)] <- 0
    bn <- vapply(terms, get, 0, a_ = x, s = "N", USE.NAMES = FALSE)
    bn[is.na(bn)] <- big[[x]]
    pc <- vapply(terms, get, 0, a_ = x, s = "p", USE.NAMES = FALSE)
    pc[is.na(pc)] <- 0
    rows[[paste0("n_", x)]] <- n
    rows[[paste0("N_", x)]] <- bn
    rows[[paste0("pct_", x)]] <- pc * 100
  }
  pcts <- as.matrix(rows[paste0("pct_", arms)])
  rows$pct_max <- if (nrow(rows)) apply(pcts, 1L, max) else numeric()
  long <- do.call(rbind, lapply(arms, function(x)
    data.frame(term = rows$term, arm = rep(x, nrow(rows)), pct = unname(rows[[paste0("pct_", x)]]),
               stringsAsFactors = FALSE)))
  if (is.null(long)) long <- data.frame(term = character(), arm = character(), pct = numeric())
  list(by = by, arms = arms, rows = rows, long = long, ref = ref, cmps = cmps)
}

# No row left: the sentence in place of the figure (nothing when empty)
.rate_plot_empty <- function(text) {
  g <- ggplot2::ggplot() + ggplot2::theme_void()
  if (!is.null(text) && nzchar(text)) {
    g <- g + ggplot2::annotate("text", x = 0, y = 0, label = text)
  }
  g
}

# One page: the row labels, the left figure (the groups' percentages), the
# right figure (the difference) and the text columns, side by side on the
# same row places
.rate_plot_page <- function(page, sh, slots, p, arms, cmps, tc, ci, w, widths, opt, base_size, arm_lab, panel_in = 4) {
  n <- nrow(page)
  # a last page with fewer rows than the others: its figures are only as high
  # as its rows (the row as high as on the other pages), the room left empty
  # below them, under the axis titles, favours texts and legend
  short <- !is.null(slots) && n < slots
  y <- fig_page_y(n, if (!short) slots)
  page$y <- as.numeric(y)
  # (a heading over the difference columns: a line more above the headings)
  extra <- if (!is.null(tc$span)) 1 else 0
  top <- max(c(n, if (!short) slots)) + 1 + extra
  htop <- top - extra
  ylim <- c(0.5, top + 0.3)
  ybrk <- c(page$y, top)
  text_size <- base_size * 0.8 / ggplot2::.pt
  theme_all <- .fig_fn_theme(opt("theme", "boxed"), base_size)
  yscale <- function(...) ggplot2::scale_y_continuous(breaks = ybrk, limits = ylim,
                                                      expand = ggplot2::expansion(add = 0.1), ...)
  bare <- ggplot2::theme(axis.text = ggplot2::element_blank(), axis.ticks = ggplot2::element_blank(),
                         axis.title = ggplot2::element_blank(), panel.border = ggplot2::element_blank(),
                         panel.grid = ggplot2::element_blank(), axis.line = ggplot2::element_blank())
  # one coordinate setting for both figures: a panel clipped at its edge draws
  # its frame half as thick as one that is not (the right figure is not, its
  # favours texts lie below it)
  coord <- ggplot2::coord_cartesian(clip = "off")
  at0 <- (0 - sh$rd[1L]) / diff(sh$rd)
  lines <- if (is.null(p$favours)) 0 else max(lengths(strsplit(
    unlist(.fig_favours_text(p$favours, at0, base_size, panel_in)), "\n", fixed = TRUE)))
  below <- if (lines == 0) 0 else 4 + 10 * lines
  xtitle <- ggplot2::theme(axis.title.x = ggplot2::element_text(
    size = base_size * 0.85, margin = ggplot2::margin(t = 4 + below)))
  # the row labels
  lab <- ggplot2::ggplot(page, ggplot2::aes(x = 0, y = .data$y, label = .data$label)) +
    ggplot2::geom_text(hjust = 0, size = text_size, colour = .fig_result_colour) +
    ggplot2::annotate("text", x = 0, y = htop, label = p$heading %||% "", hjust = 0,
                      size = text_size, fontface = "bold", colour = .fig_result_colour) +
    ggplot2::scale_x_continuous(limits = c(0, 1), expand = ggplot2::expansion(0)) +
    yscale() + ggplot2::labs(x = NULL, y = NULL) + theme_all + bare
  # the groups' percentages
  long <- do.call(rbind, lapply(arms, function(x)
    data.frame(arm = factor(rep(x, nrow(page)), levels = arms), pct = unname(page[[paste0("pct_", x)]]),
               y = unname(page$y))))
  cols <- if (length(p$colours)) unlist(p$colours)[arms] else stats::setNames(
    rep_len(unname(tfl_fig_palettes()[["treatment"]]), length(arms)), arms)
  K <- length(cmps)
  point <- as.numeric(opt("point_size", 2.5))
  # (several comparisons: smaller points, the marks of a row lie close)
  if (K > 1L) point <- min(point, 2)
  ttl <- if (nzchar(p$legend_title)) p$legend_title
  left <- ggplot2::ggplot(long, ggplot2::aes(x = .data$pct, y = .data$y, colour = .data$arm))
  # (a marker shape for each group, in both figures, as the colour is, so that
  # a comparison is told by its group; the report's `shapes` can set its own)
  shp <- .fig_group_style(arms, p$colours, p$shapes)$shapes
  left <- left + ggplot2::geom_point(ggplot2::aes(shape = .data$arm), size = point, na.rm = TRUE) +
    ggplot2::scale_shape_manual(values = shp, breaks = arms, labels = arm_lab, name = ttl) +
    ggplot2::scale_colour_manual(values = cols, breaks = arms, labels = arm_lab, name = ttl) +
    ggplot2::scale_x_continuous(limits = sh$rate, breaks = p$rate_breaks %||% ggplot2::waiver(),
                                oob = function(x, ...) x) +
    yscale(labels = NULL) + coord +
    ggplot2::labs(x = .fig_wrap_title(p$rate_label, w[1L]), y = NULL) +
    theme_all + xtitle +
    ggplot2::theme(axis.text.y = ggplot2::element_blank(), axis.ticks.y = ggplot2::element_blank())
  # the difference and its interval
  # (several comparisons: a row's intervals one under the other within the
  # row's place, the first on top; the caps as narrow as the room is)
  step <- if (K > 1L) 0.7 / K else 0
  rd <- do.call(rbind, lapply(seq_len(K), function(k) {
    r <- data.frame(estimate = page[[paste0("rd_est", k)]], conf.low = page[[paste0("rd_lo", k)]],
                    conf.high = page[[paste0("rd_hi", k)]], y = page$y + ((K + 1) / 2 - k) * step,
                    label = page$label)
    if (K > 1L) r$grp <- factor(cmps[[k]], levels = arms)
    r
  }))
  opt_rd <- if (K > 1L) function(k, d) {
    if (k == "errorbar_width") min(as.numeric(opt(k, d)), 0.6 * step)
    else if (k == "point_size") min(as.numeric(opt(k, d)), 2)
    else opt(k, d)
  } else opt
  right <- .fig_interval_layers(ggplot2::ggplot(rd, ggplot2::aes(x = .data$estimate, y = .data$y)),
                                rd, ref = 0, opt = opt_rd, by_group = K > 1L)
  if (K > 1L) {
    right <- right +
      ggplot2::scale_colour_manual(values = cols, limits = arms, guide = "none") +
      ggplot2::scale_shape_manual(values = shp, limits = arms, guide = "none")
  }
  ends <- .fig_interval_arrows(rd, sh$rd, log = FALSE)
  if (nrow(ends)) right <- right + .fig_arrow_layer(ends, as.numeric(opt("line_width", 0.5)))
  if (!is.null(p$favours)) {
    right <- right + .fig_favours_below(p$favours, at0, base_size, panel_in)
  }
  right <- right +
    ggplot2::scale_x_continuous(limits = sh$rd, breaks = p$risk_diff_breaks %||% ggplot2::waiver(),
                                oob = function(x, ...) x, expand = ggplot2::expansion(0)) +
    yscale(labels = NULL) + coord +
    ggplot2::labs(x = .fig_wrap_title(p$risk_diff_label %||% paste("Risk difference (%)", ci), w[2L]), y = NULL) +
    theme_all + xtitle +
    ggplot2::theme(axis.text.y = ggplot2::element_blank(), axis.ticks.y = ggplot2::element_blank())
  parts <- list(lab, left, right)
  # the text columns: a panel of their own, each at its place across it
  if (!is.null(tc)) {
    cells <- do.call(rbind, lapply(seq_along(tc$names), function(i)
      data.frame(x = unname(tc$at[i]), y = unname(page$y), label = unname(page[[paste0("tx", i)]]))))
    heads <- data.frame(x = tc$at, y = htop, label = tc$names)
    # (the cells' pieces: a whole part right-aligned and the rest left-aligned at
    # the column's own x, a cell of another shape as it is)
    pieces <- do.call(rbind, lapply(seq_along(tc$names), function(i) {
      d <- .fig_digit_cells(unname(page[[paste0("tx", i)]]), tc$dig[[i]])
      data.frame(x = tc$at[[i]] + d$x, y = unname(page$y)[d$cell], label = d$label, hjust = d$hjust)
    }))
    parts[[4L]] <- ggplot2::ggplot(cells, ggplot2::aes(x = .data$x, y = .data$y, label = .data$label)) +
      ggplot2::geom_text(data = cells[0L, ], hjust = 0, size = text_size, colour = .fig_result_colour) +  # (kept: the heads are the 2nd layer)
      ggplot2::geom_text(data = heads, hjust = 0, size = text_size, fontface = "bold", colour = .fig_result_colour) +
      ggplot2::geom_text(data = pieces[pieces$hjust == 1, ], hjust = 1, size = text_size, colour = .fig_result_colour) +
      ggplot2::geom_text(data = pieces[pieces$hjust == 0, ], hjust = 0, size = text_size, colour = .fig_result_colour) +
      (if (extra) ggplot2::annotate("text", x = tc$span$at, y = top, label = tc$span$label, hjust = 0,
                                    size = text_size, fontface = "bold", colour = .fig_result_colour)) +
      ggplot2::scale_x_continuous(limits = c(0, tc$total), expand = ggplot2::expansion(0)) +
      yscale() + ggplot2::labs(x = NULL, y = NULL) + theme_all + bare
  }
  g <- patchwork::wrap_plots(parts, nrow = 1L, widths = widths[seq_along(parts)], guides = "collect")
  if (short) {
    # (the panels' heights go as the y ranges: n + 0.8 rows, and the rest of the page's slots + 0.8)
    g <- patchwork::wrap_plots(g, patchwork::plot_spacer(), ncol = 1L, heights = c(n + 0.8 + extra, slots - n),
                               guides = "collect")
  }
  g & ggplot2::theme(legend.position = p$legend_position)
}
