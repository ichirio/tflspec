# ============================================================================
#  The KM figure's summary table: its numbers from the ARD (SR0162)
# ----------------------------------------------------------------------------
#  tfl_km_summary() is a layer of a KM figure (f_km's card `id: summary`,
#  spec 3-14-16): a small table inside the panel of each group's N, events
#  and median (CI), and under them the comparison -- the hazard ratio (CI)
#  of each group against the first, the log-rank p-value.  Every number is
#  read from the report's ARD (the analyses KM, EVENTS, COX and LOGRANK);
#  nothing is computed from the fit (canon 12-01: the figure's numbers and
#  the table's are the same).  No major package draws a table of an ARD's
#  numbers in a ggplot's panel (ggsurvfit's add_pvalue() computes from the
#  fit), hence this function (canon 12-02).  It is drawn with grid (a base
#  R package) as an annotation_custom() layer: the plot stays a ggplot.
# ============================================================================

# the statistics, in the order a table may show them; the per-group ones
# are its columns, the comparison ones its rows under the groups
.kms_group_stats <- c("n", "events", "median", "median_ci")
.kms_compare_stats <- c("hr", "hr_ci", "pvalue")
# A confidence level as a heading's percent: "95" at 0.95
.ci_pct <- function(conf_level) format(round(100 * conf_level, 2), trim = TRUE)

# (the headings of the two intervals follow the confidence level: 95% at 0.95)
.kms_labels_for <- function(conf_level = 0.95) {
  pct <- .ci_pct(conf_level)
  list(n = "N", events = "Events", median = "Median",
       median_ci = sprintf("Median (%s%% CI)", pct),
       hr = "HR", hr_ci = sprintf("HR (%s%% CI)", pct), pvalue = "p-value")
}
.kms_labels <- .kms_labels_for(0.95)
# (the decimals of each statistic that has some, SR0941)
.kms_digits <- list(median = 1L, median_ci = 1L, hr = 2L, hr_ci = 2L, pvalue = 4L)

#' The summary table of a KM figure, from the ARD
#'
#' A layer that puts a small table inside the panel of a Kaplan-Meier
#' figure: each group's number of subjects, events and median time to
#' event (with its confidence interval), and under them the hazard ratio
#' (with its confidence interval) of each group against the first one and
#' the log-rank p-value.  The numbers are read from the report's ARD, never
#' computed from the fit: the analyses `KM` (median, `cardx::ard_survival_survfit()`
#' with `probs = 0.5`), `EVENTS` (events `n` and subjects `N`,
#' `cards::ard_tabulate_value()` of the censoring variable's value 0), `COX`
#' (`cardx::ard_regression()` of a Cox model, exponentiated) and `LOGRANK`
#' (`cardx::ard_survival_survdiff()`), as the series template f_km makes
#' them.
#'
#' The median and its interval have 1 decimal, `NE` when not reached; the
#' hazard ratio and its interval 2; the p-value 4 (`<0.0001` below that);
#' `formats` gives others.
#' A hazard ratio or a p-value asked of a single group stops: there is
#' nothing to compare (take them out of the statistics).  The hazard ratios
#' are against the Cox model's reference (the ARD's `reference_row`), the
#' first group that has subjects (`N` above 0 in `EVENTS`) when the ARD does
#' not say it: a group of the ARD with none (a code list's level the data lack) has no
#' hazard ratio row -- the Cox model leaves it out -- and its row of the
#' groups shows `N` 0.
#'
#' @param ard The report's ARD (a data frame with `analysis_id`).
#' @param stats The statistics shown, in this order: any of `"n"`,
#'   `"events"`, `"median"`, `"median_ci"` (a column each, a row a group),
#'   `"hr"`, `"hr_ci"`, `"pvalue"` (rows under the groups; with
#'   `position = "below"` a column each, as the groups').
#' @param labels The heading of each statistic, by its name; one not given
#'   keeps its default (`N`, `Events`, `Median`, `Median (95% CI)`, `HR`,
#'   `HR (95% CI)`, `p-value`; the percent of the two intervals is
#'   `conf_level`'s).
#' @param conf_level The confidence level of the intervals the ARD holds
#'   (0.95), for the default headings of `median_ci` and `hr_ci`.
#' @param formats The decimals of each statistic, by its name (`median`,
#'   `median_ci`, `hr`, `hr_ci`, `pvalue`); one not given keeps its default.
#' @param position The corner of the panel the table takes: `"bottom_left"`
#'   (the first), `"bottom_right"`, `"top_left"` or `"top_right"`; or
#'   `"below"`, a part of its own under the figure and its numbers at risk
#'   (hides no curve; the comparisons are a column each, a row a group).
#' @param size The text size, in ggplot2's units (mm), as `geom_text()`'s.
#' @param ids The analysis ids of the four analyses, by role (`km`,
#'   `events`, `cox`, `logrank`).
#' @param group_labels The groups' text: a function of their codes
#'   (tfl_code_labels(), as the series template f_km gives it), or their
#'   labels named by their codes; `NULL`: the codes, as the ARD has them.
#' @return A ggplot2 layer (`annotation_custom()`), added with `+`.
#' @examples
#' if (requireNamespace("cards", quietly = TRUE)) {
#'   ard <- cards::bind_ard(
#'     cards::ard_tabulate_value(data.frame(ARM = c("A", "A", "B"), CNSR = c(0, 1, 0)),
#'                               by = ARM, variables = CNSR, value = list(CNSR = 0)))
#'   ard$analysis_id <- "EVENTS"
#'   layer <- tfl_km_summary(ard, stats = c("n", "events"))
#'   ggplot2::ggplot() + layer
#' }
#' @export
tfl_km_summary <- function(ard, stats = c("n", "events", "median_ci"), labels = NULL,
                           conf_level = 0.95, formats = NULL,
                           position = c("bottom_left", "bottom_right", "top_left", "top_right", "below"),
                           size = 3,
                           ids = c(km = "KM", events = "EVENTS", cox = "COX", logrank = "LOGRANK"),
                           group_labels = NULL) {
  position <- match.arg(position)
  stats <- as.character(unlist(stats))
  bad <- setdiff(stats, c(.kms_group_stats, .kms_compare_stats))
  if (length(bad)) {
    stop("tfl_km_summary(): `stats` takes n, events, median, median_ci, hr, hr_ci, pvalue (not ",
         paste(bad, collapse = ", "), ").", call. = FALSE)
  }
  if (!is.data.frame(ard) || !"analysis_id" %in% names(ard)) {
    stop("tfl_km_summary(): `ard` is the report's ARD, with its analysis_id column.", call. = FALSE)
  }
  ids <- utils::modifyList(as.list(c(km = "KM", events = "EVENTS", cox = "COX", logrank = "LOGRANK")),
                           as.list(ids))
  if (!is.numeric(conf_level) || length(conf_level) != 1L || is.na(conf_level) ||
        conf_level <= 0 || conf_level >= 1) {
    stop("tfl_km_summary(): `conf_level` is a number between 0 and 1.", call. = FALSE)
  }
  labs <- utils::modifyList(.kms_labels_for(conf_level), as.list(labels %||% list()))
  gl <- if (is.function(group_labels)) group_labels else tfl_code_labels(NULL, group_labels)
  rows <- .kms_rows(ard, stats, ids, labs, .kms_digits_for(formats), gl, wide = identical(position, "below"))
  if (identical(position, "below")) return(.kms_below(rows, size))
  layer_grob <- .kms_grob(rows, position, size)
  ggplot2::annotation_custom(layer_grob, xmin = -Inf, xmax = Inf, ymin = -Inf, ymax = Inf)
}

# The table under the figure (SR1445): `tfl_km_summary(position = "below")`
# is this object, added with `+` after the plot's other items (and its
# risk table): the plot is built as it stands and the table, a plot of its
# own, is stacked under it -- under the numbers at risk -- as a part whose
# height is its lines (absolute, by the font size); the rest is the
# figure's.  The program writes only `+ tfl_km_summary(...)`.
.kms_below <- function(rows, size) structure(list(rows = rows, size = size), class = "tfl_km_below")

#' @rawNamespace S3method(ggplot2::ggplot_add, tfl_km_below)
#' @noRd
ggplot_add.tfl_km_below <- function(object, plot, object_name) {
  gp <- grid::gpar(fontsize = object$size * ggplot2::.pt)
  rows <- object$rows
  compare <- vapply(rows, function(r) isTRUE(attr(r, "compare")), NA)
  # the groups' rows, the comparisons' values in columns of their own, lined up
  # under their headings; the heading is one line ("HR (95% CI) vs Placebo")
  # when the table fits the figure's width with it, else two lines
  p1 <- if (any(!compare)) .kms_frame_below(rows[!compare], gp)
  p2 <- if (any(compare)) .kms_frame(rows[compare], gp)
  line <- 1.25 * gp$fontsize
  # (the air above the first row, and the gap between the numbers at risk and the table)
  gap <- grid::unit(0.35 * line, "points")
  placed <- list()
  if (!is.null(p1)) {
    placed[[1L]] <- grid::gTree(children = grid::gList(p1), vp = grid::viewport(
      x = 0, y = grid::unit(1, "npc") - gap,
      width = grid::unit(1, "npc"), height = grid::grobHeight(p1), just = c("left", "top")))
  }
  if (!is.null(p2)) {
    above <- if (is.null(p1)) gap else gap + grid::grobHeight(p1)
    placed[[length(placed) + 1L]] <- grid::gTree(children = grid::gList(p2), vp = grid::viewport(
      x = grid::unit(0.5 * gp$fontsize, "points"), y = grid::unit(1, "npc") - above,
      width = grid::grobWidth(p2), height = grid::grobHeight(p2), just = c("left", "top")))
  }
  tab <- ggplot2::ggplot() +
    ggplot2::annotation_custom(grid::gTree(children = do.call(grid::gList, placed), name = "tfl_km_summary_table"),
                               xmin = -Inf, xmax = Inf, ymin = -Inf, ymax = Inf) +
    ggplot2::theme_void()
  fig <- if (inherits(plot, "ggsurvfit")) ggsurvfit::ggsurvfit_build(plot) else plot
  # The numbers at risk get a height of their own, by the number of groups,
  # so that their rows look the same with 2, 3 or 4 groups: a title and the
  # axis line (2 rows) and a row a group, each 0.65 of the table's row
  # (1.25 x font).  The 0.65 is measured, not derived: with the series'
  # text size (the table's and the numbers at risk's are the same, 3.5 mm)
  # the rows of ggsurvfit's risk table stand as close as its own default
  # (10 pt rows for 3.5 mm text); the font follows `size`, the table's.
  n_grp <- attr(rows, "n_groups") %||% (sum(!compare) - 1L)
  if (inherits(fig, "patchwork") && length(fig$patches$layout$heights) == 2L) {
    fig$patches$layout$heights <- grid::unit(c(1, 0.65 * line * (n_grp + 2L) + 4), c("null", "points"))
  }
  # the table's height: its parts' (the heading's lines count at the width the
  # figure is drawn at) and the gap above them, a little below
  tall <- gap + grid::unit(3, "points")
  if (!is.null(p1)) tall <- tall + grid::grobHeight(p1)
  if (!is.null(p2)) tall <- tall + grid::grobHeight(p2)
  patchwork::wrap_plots(fig, tab, ncol = 1, heights = grid::unit.c(grid::unit(1, "null"), tall))
}

# The groups' table under the panel: a text column of values (a decimal point
# in a cell) stands as a block, centred under its heading, with the digits,
# decimal points and closing brackets in line as in the tables
# (.fig_digit_layout()); the other columns are right-aligned and the first
# left.  It is a grob that decides when it is drawn: the comparisons' headings
# are one line ("HR (95% CI) vs Placebo") when that fits the width it is drawn
# in, else two ("HR (95% CI)" over "vs Placebo").
.kms_frame_below <- function(rows, gp) {
  one <- rows
  one[[1L]] <- sub("\nvs ", " vs ", rows[[1L]], fixed = TRUE)
  grid::gTree(rows = rows, one = one, font = gp, cl = "tfl_kms_frame")
}

# The layout of rows of text cells (points): `tw` the width of a text.  Per
# column its width, its centre or right edge and, for a column of values, the
# digits' layout; per row its height
.kms_below_layout <- function(rows, fs, tw) {
  nr <- length(rows)
  nc <- max(lengths(rows))
  cell <- function(i, j) if (j <= length(rows[[i]])) rows[[i]][[j]] else ""
  col <- lapply(seq_len(nc), function(j) vapply(seq_len(nr), function(i) cell(i, j), ""))
  widest <- function(x) max(0, vapply(strsplit(x, "\n", fixed = TRUE), function(l) max(0, vapply(l, tw, 0)), 0))
  num <- vapply(seq_len(nc), function(j) j > 1L && nr > 1L && any(grepl(".", col[[j]][-1L], fixed = TRUE)), NA)
  lay <- lapply(seq_len(nc), function(j) if (num[[j]]) {
    .fig_digit_layout(col[[j]][-1L], width_of = function(x) max(0, vapply(x, tw, 0)))
  })
  num <- num & !vapply(lay, is.null, NA)
  width <- vapply(seq_len(nc), function(j) {
    w <- widest(col[[j]])
    if (num[[j]]) w <- max(widest(col[[j]][1L]), lay[[j]]$width)
    w + 0.8 * fs
  }, 0)
  nl <- .kms_lines(rows)
  list(col = col, num = num, lay = lay, width = width, left = cumsum(c(0, width))[seq_len(nc)],
       nl = nl, height = 1.25 * fs * nl)
}

# the layout drawn at the width in hand: the one-line headings when they fit
.kms_below_pick <- function(x) {
  fs <- x$font$fontsize
  tw <- function(s) grid::convertWidth(grid::grobWidth(grid::textGrob(s, gp = x$font)), "points", valueOnly = TRUE)
  room <- grid::convertWidth(grid::unit(1, "npc"), "points", valueOnly = TRUE) - 0.5 * fs
  one <- .kms_below_layout(x$one, fs, tw)
  if (sum(one$width) <= room) return(c(one, list(rows = x$one)))
  c(.kms_below_layout(x$rows, fs, tw), list(rows = x$rows))
}

#' @rawNamespace S3method(grid::widthDetails, tfl_kms_frame)
#' @noRd
widthDetails.tfl_kms_frame <- function(x) grid::unit(sum(.kms_below_pick(x)$width), "points")

#' @rawNamespace S3method(grid::heightDetails, tfl_kms_frame)
#' @noRd
heightDetails.tfl_kms_frame <- function(x) grid::unit(sum(.kms_below_pick(x)$height), "points")

#' @rawNamespace S3method(grid::makeContent, tfl_kms_frame)
#' @noRd
makeContent.tfl_kms_frame <- function(x) {
  p <- .kms_below_pick(x)
  fs <- x$font$fontsize
  off <- 0.5 * fs   # (the table stands half a font from the left edge)
  pt <- function(v) grid::unit(v + off, "points")
  top <- sum(p$height)
  kids <- list()
  y0 <- 0
  for (i in seq_along(p$rows)) {
    y <- grid::unit(top - y0 - p$height[[i]] / 2, "points")
    y0 <- y0 + p$height[[i]]
    for (j in seq_along(p$col)) {
      txt <- p$col[[j]][[i]]
      if (!nzchar(txt) || is.na(txt)) next
      if (j == 1L) {
        kids[[length(kids) + 1L]] <- grid::textGrob(txt, x = pt(0.4 * fs), y = y, hjust = 0, gp = x$font)
      } else if (p$num[[j]]) {
        mid <- p$left[[j]] + p$width[[j]] / 2
        if (i == 1L) {
          kids[[length(kids) + 1L]] <- grid::textGrob(txt, x = pt(mid), y = y, hjust = 0.5, gp = x$font)
        } else {
          # (the value's pieces: the block centred under the heading)
          pc <- .fig_digit_cells(p$col[[j]][-1L], p$lay[[j]])
          pc <- pc[pc$cell == i - 1L, , drop = FALSE]
          if (nrow(pc)) kids[[length(kids) + 1L]] <- grid::textGrob(
            pc$label, x = pt(mid - p$lay[[j]]$width / 2 + pc$x), y = rep(y, nrow(pc)), hjust = pc$hjust, gp = x$font)
        }
      } else {
        kids[[length(kids) + 1L]] <- grid::textGrob(txt, x = pt(p$left[[j]] + p$width[[j]] - 0.4 * fs), y = y,
                                                    hjust = 1, gp = x$font)
      }
    }
  }
  grid::setChildren(x, do.call(grid::gList, kids))
}

# one column of the ARD as text (its list cells unlisted; NULL is NA)
.kms_chr <- function(x) {
  if (!is.list(x)) return(as.character(x))
  vapply(x, function(v) if (is.null(v) || !length(v)) NA_character_ else as.character(v[[1L]]), "")
}

# the rows of one analysis, NULL when the ARD has none
.kms_part <- function(ard, id, stats) {
  d <- ard[ard$analysis_id %in% id, , drop = FALSE]
  if (!nrow(d)) return(NULL)
  d
}

.kms_need <- function(d, id, what) {
  if (is.null(d)) {
    stop("tfl_km_summary(): the ARD has no analysis ", id, " (", what, ").", call. = FALSE)
  }
  d
}

# the value of a stat in the rows, as a number (NA when none)
.kms_num <- function(d, stat) {
  v <- suppressWarnings(as.numeric(.kms_chr(d$stat)[.kms_chr(d$stat_name) %in% stat]))
  if (length(v)) v[[1L]] else NA_real_
}

# the decimals of the statistics: `formats` over the defaults
.kms_digits_for <- function(formats) {
  formats <- as.list(formats %||% list())
  ok <- vapply(formats, function(d) is.numeric(d) && length(d) == 1L && !is.na(d) && d >= 0 && d == round(d), NA)
  if (length(formats) && (is.null(names(formats)) || !all(names(formats) %in% names(.kms_digits)) || !all(ok))) {
    stop("tfl_km_summary(): `formats` gives the decimals (0, 1, 2 ...) of ",
         paste(names(.kms_digits), collapse = ", "), " by name.", call. = FALSE)
  }
  utils::modifyList(.kms_digits, formats)
}

.kms_fmt <- function(x, digits) {
  if (is.na(x)) "NE" else .fmt_num(x, digits)
}
.kms_ci <- function(est, lo, hi, digits) {
  sprintf("%s (%s, %s)", .kms_fmt(est, digits), .kms_fmt(lo, digits), .kms_fmt(hi, digits))
}
.kms_p <- function(p, digits = 4) {
  least <- 10^-digits
  if (is.na(p)) "NE" else if (p < least) paste0("<", formatC(least, format = "f", digits = digits)) else
    .kms_fmt(p, digits)
}

# the Cox model's reference among the groups `full`: the ARD's
# reference_row, else the first one
.kms_ref <- function(cox, full) {
  is_ref <- .kms_chr(cox$stat_name) %in% "reference_row" & .kms_chr(cox$stat) %in% "TRUE"
  ref <- intersect(.kms_chr(cox$variable_level)[is_ref], full)
  if (length(ref)) ref[[1L]] else full[[1L]]
}

# the stop of a comparison asked of a single group (SR0940)
.kms_one_group_stop <- function(asked, groups) {
  stop("tfl_km_summary(): ", paste(asked, collapse = ", "), " compare the groups, and the data have ",
       length(groups), " group", if (length(groups) != 1L) "s", " (", paste(groups, collapse = ", "),
       "): take ", paste(asked, collapse = ", "), " out of summary_stats.", call. = FALSE)
}

# The table as rows of text: the header, a row a group, then the
# comparison rows (a list of character vectors, the first column the
# row's name)
.kms_rows <- function(ard, stats, ids, labs, digits = .kms_digits, group_labels = identity, wide = FALSE) {
  gstats <- intersect(stats, .kms_group_stats)
  cstats <- stats[stats %in% .kms_compare_stats]
  km <- .kms_part(ard, ids$km)
  ev <- .kms_part(ard, ids$events)
  if (any(c("median", "median_ci") %in% gstats)) .kms_need(km, ids$km, "the median")
  if (any(c("n", "events") %in% gstats)) .kms_need(ev, ids$events, "the subjects and events")
  # the groups, in the ARD's order (the by variable's levels); a fit of one
  # group has no strata: its KM rows have no group, and are that group's
  groups <- character()
  for (src in list(ev, km)) {
    if (is.null(src) || length(groups)) next
    glev <- .kms_chr(src$group1_level)
    groups <- unique(glev[!is.na(glev)])
  }
  if (!length(groups) && is.null(ev) && is.null(km)) {
    .kms_need(NULL, paste(ids$km, "or", ids$events), "the groups")
  }
  km_of <- function(g) {
    if (!is.null(km) && all(is.na(.kms_chr(km$group1_level)))) return(km)
    km[.kms_chr(km$group1_level) %in% g, , drop = FALSE]
  }
  # the groups with subjects: a level of the ARD with N 0 is not in the Cox
  # model (nor the log-rank test), so it is not the reference nor a row
  has_n <- vapply(groups, function(g) {
    n <- if (is.null(ev)) NA_real_ else .kms_num(ev[.kms_chr(ev$group1_level) %in% g, ], "N")
    is.na(n) || n > 0
  }, NA)
  full <- groups[has_n]
  asked <- intersect(cstats, .kms_compare_stats)
  if (length(asked) && length(full) < 2L) .kms_one_group_stop(asked, full)
  out <- list()
  if (length(gstats)) {
    out[[1L]] <- unname(c("", vapply(gstats, function(s) labs[[s]], "")))
    for (g in full) {
      cells <- vapply(gstats, function(s) {
        switch(s,
          n = .kms_fmt(.kms_num(ev[.kms_chr(ev$group1_level) %in% g, ], "N"), 0),
          events = .kms_fmt(.kms_num(ev[.kms_chr(ev$group1_level) %in% g, ], "n"), 0),
          median = .kms_fmt(.kms_num(km_of(g), "estimate"), digits$median),
          median_ci = {
            k <- km_of(g)
            .kms_ci(.kms_num(k, "estimate"), .kms_num(k, "conf.low"), .kms_num(k, "conf.high"),
                    digits$median_ci)
          })
      }, "")
      out[[length(out) + 1L]] <- unname(c(group_labels(g), cells))
    }
  }
  compare <- function(x) structure(x, compare = TRUE)
  # (a comparison of each group with the reference: a row of its own, or -- `wide`,
  # the table below the panel -- a column of the group's row: `cols`)
  cmp_rows <- list()
  cols <- list()
  add_group <- function(s, g, ref, txt) {
    # (the p-value's row names its pair only when the data have more than two groups)
    lab <- if (identical(s, "pvalue") && length(full) <= 2L) labs[[s]] else
      sprintf("%s, %s vs %s", labs[[s]], group_labels(g), group_labels(ref))
    cmp_rows[[length(cmp_rows) + 1L]] <<- structure(compare(c(lab, txt)), role = "group")
    key <- paste(s, ref)
    if (is.null(cols[[key]])) cols[[key]] <<- list(head = sprintf("%s\nvs %s", labs[[s]], group_labels(ref)), cells = character())
    cols[[key]]$cells[[g]] <<- txt
  }
  for (s in cstats) {
    if (s %in% c("hr", "hr_ci")) {
      cox <- .kms_need(.kms_part(ard, ids$cox), ids$cox, "the hazard ratio")
      lev <- .kms_chr(cox$variable_level)
      ref <- .kms_ref(cox, full)
      for (g in intersect(setdiff(full, ref), unique(lev))) {
        d <- cox[lev %in% g, , drop = FALSE]
        txt <- if (s == "hr") .kms_fmt(.kms_num(d, "estimate"), digits$hr) else
          .kms_ci(.kms_num(d, "estimate"), .kms_num(d, "conf.low"), .kms_num(d, "conf.high"),
                  digits$hr_ci)
        add_group(s, g, ref, txt)
      }
    } else {
      lr <- .kms_need(.kms_part(ard, ids$logrank), ids$logrank, "the log-rank p-value")
      err <- unlist(lr$error %||% list())
      if (length(err) && any(!is.na(err) & nzchar(err))) {
        stop("tfl_km_summary(): the log-rank test of the ARD stopped: ", err[!is.na(err)][1L],
             ".", call. = FALSE)
      }
      pl <- .kms_chr(lr$variable_level)
      if (any(!is.na(pl))) {
        # (with a reference group: one test of each group against it, SR0939)
        rf <- .kms_chr(lr$ref_level)[!is.na(pl)][1L]
        for (g in intersect(setdiff(full, rf), unique(pl[!is.na(pl)]))) {
          d <- lr[pl %in% g, , drop = FALSE]
          add_group(s, g, rf, .kms_p(.kms_num(d, "p.value"), digits$pvalue))
        }
      } else {
        # (one group compared with the reference, known from the hazard ratio's rows:
        # its test is that group's, the column's cell)
        cox <- .kms_part(ard, ids$cox)
        one <- if (!is.null(cox)) {
          cl <- .kms_chr(cox$variable_level)
          ref1 <- .kms_ref(cox, full)
          intersect(setdiff(full, ref1), unique(cl))
        }
        if (isTRUE(wide) && length(one) == 1L) {
          add_group(s, one, ref1, .kms_p(.kms_num(lr, "p.value"), digits$pvalue))
        } else {
          cmp_rows[[length(cmp_rows) + 1L]] <- compare(c(labs[[s]], .kms_p(.kms_num(lr, "p.value"), digits$pvalue)))
        }
      }
    }
  }
  if (isTRUE(wide) && length(gstats) && length(cols)) {
    # one row a group, a column a comparison; the reference's cells stay empty
    out[[1L]] <- unname(c(out[[1L]], vapply(cols, function(k) k$head, "")))
    for (i in seq_along(full)) {
      out[[i + 1L]] <- unname(c(out[[i + 1L]], vapply(cols, function(k) {
        if (full[[i]] %in% names(k$cells)) k$cells[[full[[i]]]] else ""
      }, "")))
    }
    cmp_rows <- Filter(function(r) !identical(attr(r, "role"), "group"), cmp_rows)
  }
  structure(c(out, cmp_rows), n_groups = length(full))
}

# the lines of each row of text cells (a heading may be two lines)
.kms_lines <- function(rows) {
  vapply(rows, function(r) max(1L, lengths(regmatches(r, gregexpr("\n", r, fixed = TRUE))) + 1L), 1L)
}

# Rows of text cells as a frame: the first column left, the others right;
# every row 1.25 times the font size high (a row as high as its own text
# let a descender touch the row below)
.kms_frame <- function(rows, gp) {
  fs <- gp$fontsize
  nr <- length(rows)
  nc <- max(lengths(rows))
  cell <- function(i, j) if (j <= length(rows[[i]])) rows[[i]][[j]] else ""
  w <- lapply(seq_len(nc), function(j) {
    do.call(grid::unit.pmax, lapply(seq_len(nr), function(i) {
      grid::grobWidth(grid::textGrob(cell(i, j), gp = gp))
    })) + grid::unit(0.8 * fs, "points")
  })
  fr <- grid::frameGrob(layout = grid::grid.layout(
    nr, nc, widths = do.call(grid::unit.c, w), heights = grid::unit(1.25 * fs * .kms_lines(rows), "points")))
  for (i in seq_len(nr)) {
    for (j in seq_len(nc)) {
      left <- j == 1L
      tg <- grid::textGrob(cell(i, j), x = grid::unit(if (left) 0.4 * fs else -0.4 * fs, "points") +
                             grid::unit(if (left) 0 else 1, "npc"),
                           hjust = if (left) 0 else 1, gp = gp)
      fr <- grid::placeGrob(fr, tg, row = i, col = j)
    }
  }
  fr
}

# The rows as a grob: the groups' rows, and under them the comparisons' in
# columns of their own (their long headings do not push the groups' columns
# out of the panel), on a white ground, at the corner of the panel
.kms_grob <- function(rows, position, size) {
  gp <- grid::gpar(fontsize = size * ggplot2::.pt)
  compare <- vapply(rows, function(r) isTRUE(attr(r, "compare")), NA)
  parts <- lapply(Filter(length, list(rows[!compare], rows[compare])), .kms_frame, gp = gp)
  w <- do.call(grid::unit.pmax, lapply(parts, grid::grobWidth))
  h <- lapply(parts, grid::grobHeight)
  placed <- lapply(seq_along(parts), function(i) {
    grid::gTree(children = grid::gList(parts[[i]]), vp = grid::viewport(
      x = 0, y = if (i == 1L) 1 else 0, width = grid::grobWidth(parts[[i]]), height = h[[i]],
      just = c("left", if (i == 1L) "top" else "bottom")))
  })
  right <- position %in% c("top_right", "bottom_right")
  top <- position %in% c("top_right", "top_left")
  vp <- grid::viewport(x = if (right) 0.98 else 0.02, y = if (top) 0.98 else 0.02,
                       width = w, height = Reduce(`+`, h),
                       just = c(if (right) "right" else "left", if (top) "top" else "bottom"))
  # (the corner viewport on an inner tree: annotation_custom() sets the
  # outer tree's vp to the whole panel, which would put the table, and its
  # white ground over the curves, in the panel's middle)
  table <- grid::gTree(children = do.call(grid::gList, c(
                         list(grid::rectGrob(gp = grid::gpar(fill = "white", col = NA))), placed)),
                       vp = vp, name = "tfl_km_summary_table")
  grid::gTree(children = grid::gList(table), name = "tfl_km_summary")
}

#' Stop when the data have fewer groups than an analysis needs
#'
#' A step of a data row's pipe (`then:`) before analyses that compare
#' groups -- a hazard ratio, a log-rank test: the data as they are when
#' the column `by` has at least `min` groups (its values found in the
#' data, missing ones aside), else a stop that says why the groups are
#' needed.  The series template f_km puts it on its records when its
#' summary asks for a comparison.
#'
#' @param data A data frame.
#' @param by The group column's name.
#' @param min The fewest groups the analyses need.
#' @param why What needs them, and what to do instead: the stop's last
#'   sentence.
#' @param one_other `TRUE`: the data are cut to `ref` and the one other group; with
#'   more than one other group a stop names them (the groups compared go in
#'   `compare`).  `FALSE`: the data are not cut.
#' @return `data`, unchanged (cut with `one_other`).
#' @examples
#' d <- data.frame(ARM = c("A", "B"), AVAL = 1:2)
#' identical(tfl_check_groups(d, "ARM"), d)
#' try(tfl_check_groups(d[1, ], "ARM", why = "Take hr out of summary_stats."))
#' @export
tfl_check_groups <- function(data, by, min = 2, why = NULL) {
  if (!is.data.frame(data)) stop("tfl_check_groups(): `data` is a data frame.", call. = FALSE)
  if (!is.character(by) || length(by) != 1L || !by %in% names(data)) {
    stop("tfl_check_groups(): `by` is the name of a column of `data`.", call. = FALSE)
  }
  g <- unique(as.character(data[[by]]))
  g <- g[!is.na(g)]
  if (length(g) < min) {
    stop(sprintf("tfl_check_groups(): the data have %d group%s of %s (%s); %d or more are needed.%s",
                 length(g), if (length(g) == 1L) "" else "s", by, paste(g, collapse = ", "), min,
                 if (length(why)) paste0(" ", why) else ""), call. = FALSE)
  }
  data
}

#' Stop when a reference group is not one of the data's groups
#'
#' A step of a data row's pipe (`then:`) before an analysis that compares
#' groups against a reference: the data as they are when `ref` is one of
#' the values of the column `by` (the missing ones aside), else a stop
#' whose first line says what to do -- give the reference group in `ref`
#' -- and names the groups the data have.  A `ref` that is left out and
#' one that no record has give the same stop (data with no record
#' are returned as they are: the data row's own stop says they are empty).  The series template
#' f_forest_hr puts it on its records; a template with a reference group
#' of its own can use it as well.
#'
#' @param data A data frame.
#' @param by The group column's name.
#' @param ref The reference group's value.
#' @param arg The name of the argument that gives the group, as the stop's
#'   text names it.
#' @param what What the group is, as the stop's text says it ("reference
#'   group", "comparison group").
#' @param compare The groups compared with `ref` (`NULL`: none given); each
#'   must be a group of the data and none the reference itself, else the stop
#'   names the groups.
#' @param one_other `TRUE`: the data are cut to `ref` and the one other group; with
#'   more than one other group a stop names them (the groups compared go in
#'   `compare`).  `FALSE`: the data are not cut.
#' @return `data`, unchanged (cut with `one_other`).
#' @examples
#' d <- data.frame(ARM = c("Drug X", "Control"), AVAL = 1:2)
#' identical(tfl_check_ref(d, "ARM", "Control"), d)
#' try(tfl_check_ref(d, "ARM", "Placebo"))
#' @export
tfl_check_ref <- function(data, by, ref, arg = "ref", what = "reference group", compare = NULL, one_other = FALSE) {
  if (!is.data.frame(data)) stop("tfl_check_ref(): `data` is a data frame.", call. = FALSE)
  if (!is.character(by) || length(by) != 1L || !by %in% names(data)) {
    stop("tfl_check_ref(): `by` is the name of a column of `data`.", call. = FALSE)
  }
  # (no record: the data row's empty-data stop says it)
  if (!nrow(data)) return(data)
  g <- unique(as.character(data[[by]]))
  g <- g[!is.na(g)]
  r <- if (length(ref) == 1L && !is.na(ref)) as.character(ref) else NA_character_
  if (is.na(r) || !nzchar(r) || !r %in% g) {
    stop(sprintf("Give the %s in `%s`: the groups of %s in the data are %s.",
                 what, arg, by, if (length(g)) paste(g, collapse = ", ") else "none"), call. = FALSE)
  }
  # (the groups compared with it: groups of the data, and not the reference itself)
  if (length(compare)) {
    cmp <- as.character(unlist(compare))
    miss <- cmp[!cmp %in% g]
    if (length(miss) || r %in% cmp) {
      stop(sprintf("Give the comparison groups in `compare`: %s. The groups of %s in the data are %s; the control group is %s.",
                   if (length(miss)) sprintf("%s %s not a group of the data", paste(miss, collapse = ", "), if (length(miss) == 1L) "is" else "are")
                   else sprintf("%s is the control group itself", r),
                   by, paste(g, collapse = ", "), r), call. = FALSE)
    }
  }
  if (isTRUE(one_other)) {
    # (the reference group and the one other group; with more, a stop that
    # names them -- the groups compared are written in `compare`)
    other <- setdiff(levels(droplevels(as.factor(data[[by]]))), r)
    if (length(other) > 1L) {
      stop(sprintf("Write the group compared with the control group in `compare`: the groups of %s in the data are %s.",
                   by, paste(c(r, other), collapse = ", ")), call. = FALSE)
    }
    return(data[data[[by]] %in% c(r, other), , drop = FALSE])
  }
  data
}

# The width, in inches, of the widest of the texts `x` set in `size` points
# (`face` "plain" or "bold"), measured on a null device: a column of names or
# numbers is as wide as its widest cell, whatever the rows of a page hold
# (the default measure of .fig_digit_layout(); the summary table passes its own)
.fig_text_width_in <- function(x, size = 8, face = "plain") {
  x <- as.character(x[!is.na(x)])
  if (!length(x)) return(0)
  grDevices::pdf(NULL)
  on.exit(grDevices::dev.off(), add = TRUE)
  gp <- grid::gpar(fontsize = size, fontface = face)
  max(vapply(x, function(s) grid::convertWidth(grid::grobWidth(grid::textGrob(s, gp = gp)), "in",
                                               valueOnly = TRUE), 0))
}
