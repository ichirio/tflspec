# The figure model: a figure as three parts, each a list of small, named
# pieces a GUI can list, add, remove and edit one by one.
#
#   data    one ordered list of steps from ADaM to what the layers draw:
#           read a dataset (`df`), join ADSL, keep a PARAMCD or the
#           records a flag marks, derive a variable, change a time's unit,
#           order a variable's values, rank rows (the analysis set is no
#           step: the report's data's `population:`); and the steps that
#           make an object of their own (`name`): a Kaplan-Meier fit
#           (survfit2), summary statistics by group and visit, a rate,
#           counts, another dataset's rows ..., any function's result,
#           and, for what has no step, the user's own code.  Consecutive
#           steps on one object are one pipe.  Each step may say the object
#           it reads (`in`) and the one it leaves (`out`; a named step's
#           `name`): see .fig_step_io().  An `ard` step is an analysis of the figure's
#           ARD (a row of the ARD definition, no line of the program).
#           (Before 0.0.24.9074 the named steps were a list of their own,
#           `stats`; such a design reads as one list.)
#   plot    the figure-wide settings: title, axes, colours, theme, legend,
#           size;
#   layers  what is drawn, in order: a KM curve, censor marks, lines,
#           points, error bars, bars, reference lines, text; panels below
#           (number at risk, n); any ggplot2 geom by name; or code.
#
# The script has two sections, `# ---- data ----` (the steps' pipes, the
# axis breaks, a panel's data) and `# ---- plot ----` (the palette, then
# one `+` chain into the figure; a panel is a chain of its own, put under
# it on the last line).
#
# tfl_fig_parts() describes every piece and its fields; a figure's content
# of cards writes its parts' code through them (R/fig_content.R).

# ---- the pieces ------------------------------------------------------------

# a field of a piece
.ff <- function(field, kind, label, default = NA, choices = NA, help = "",
                required = FALSE, of = NA) {
  data.frame(field = field, kind = kind, label = label,
             default = as.character(default),
             choices = if (length(choices) > 1L || !is.na(choices[1L]))
               paste(choices, collapse = " | ") else NA_character_,
             help = help, required = required, of = of,
             stringsAsFactors = FALSE)
}

.fig_units <- c(days = 1, weeks = 7, months = 30.4375, years = 365.25)
# a unit's divisor as the programs say it: a constant the study's setup
# (or, without one, the figure setup) defines -- days_per_month ...
.fig_unit_const <- c(weeks = "days_per_week", months = "days_per_month",
                     years = "days_per_year")
# its name in the programs (no data or ARD column shares a program
# constant's name: tflplanner's review says so)
.fig_unit_ref <- function(unit) .fig_unit_const[[unit]]

#' The days in a week, a month and a year
#'
#' The figure programs change a time's unit with named constants --
#' `days_per_week`, `days_per_month`, `days_per_year` -- not by numbers
#' written in each program, so a company sets them once (a study's
#' setup: tflplanner writes them from its company standards).  The study
#' helper `tte_time()` uses them to change AVAL from its unit, AVALU.  A
#' program changes another time in days by dividing it
#' (`TRTDURD / days_per_week`).  These are
#' the values used where none is set: the figure setup
#' ([tfl_fig_setup_code()]) and a figure script of its own define a
#' constant only when it is not defined yet.  The programs say the name as
#' it is: a data column must not be named like
#' one (tflplanner's review says so).
#'
#' @return A named numeric vector: `days_per_week` 7, `days_per_month`
#'   30.4375 (365.25 / 12), `days_per_year` 365.25.
#' @examples
#' tfl_time_unit_days()
#' @export
tfl_time_unit_days <- function() {
  stats::setNames(unname(.fig_units[names(.fig_unit_const)]), unname(.fig_unit_const))
}

# The lines that define the constants a script uses, each only when the
# study's setup has not (`if (!exists(...))`); all of them when `used` is NULL
.fig_unit_guard <- function(used = NULL) {
  d <- tfl_time_unit_days()
  if (!is.null(used)) d <- d[names(d) %in% used]
  if (!length(d)) return(character())
  c("# the days in a week, a month, a year (the study's setup may set them)",
    sprintf("if (!exists(%s)) %s <- %s", q(names(d)),
            names(d), as.character(unname(d))))
}

.fig_legends <- c("none", "right", "bottom", "top", "inside", "inside_tl",
                  "inside_br", "inside_bl")

# the label of a rate / count step's rows: its label_cell (a one-cell
# template, .cell_template_code()), by default on one line, and the columns
# it may name
.fig_label_cells <- list(rate = "{rate:.1f}% ({x}/{n})", count = "{pct:.0f}%")
.fig_label_cols <- list(rate = c("rate", "x", "n", "lcl", "ucl"), count = c("pct", "n"))
# its code (`v`: the step's field reader, .fv())
.fig_label_code <- function(v, step) {
  .cell_template_code(v("label_cell"), .fig_label_cols[[step]],
                      sprintf("the %s step (%s)", step, v("name")))
}

# every piece: its section, label, help and fields
# every piece: built once, then kept (see .fig_cached()); a field lookup
# asks for it many times a design
.fig_pieces <- function() .fig_cached("pieces", .fig_pieces_build)

.fig_pieces_build <- function() {
  pal <- names(tfl_fig_palettes())
  shapes <- names(pp_shape_names)
  lty <- c("solid", "dashed", "dotted", "dotdash", "longdash", "twodash")
  pcs <- c(list(
    # ---- data
    read = list(section = "data", label = "Read a dataset",
      help = "The dataset the figure starts from: `df`.",
      fields = rbind(.ff("dataset", "dataset", "Dataset", "ADSL", required = TRUE),
                     .ff("data", "text", "Analysis data",
                         help = paste("Or one of the report's analysis data (its data_id), made",
                                      "before the figure: read instead of the dataset")))),
    join = list(section = "data", label = "Join variables",
      help = paste("Variables of another dataset (e.g. ADSL's treatment, ADRS's best response),",
                   "one row a subject; or only the rows of its subjects (semi: a subgroup's, e.g.",
                   "AGE >= 65).  The analysis set is no join: the report's data's `population:`."),
      fields = rbind(
        .ff("dataset", "dataset", "Dataset", "ADSL", required = TRUE),
        .ff("where", "expr", "Its rows (R)", help = "e.g. PARAMCD == \"BOR\""),
        .ff("vars", "variables", "Variables", required = TRUE, of = "dataset",
            help = "NAME = VAR renames, e.g. BOR = AVALC."),
        .ff("by", "variable", "By", "USUBJID"),
        .ff("how", "choice", "How", "left", c("left", "semi"),
            help = "left: add the variables; semi: keep only the rows of its subjects (no variables)."))),
    param = list(section = "data", label = "Keep a parameter",
      help = "The rows of one (or more) PARAMCD.",
      fields = rbind(
        .ff("value", "param", "PARAMCD", required = TRUE),
        .ff("variable", "variable", "Variable", "PARAMCD"))),
    flag = list(section = "data", label = "Keep records whose flag is Y",
      help = paste("The records a record flag marks (ANL01FL, TRTEMFL ...).  The analysis set",
                   "(FAS, SAF ...) is no step: write it on the report's data (`population:`);",
                   "the report's program makes its subjects and joins the records to them."),
      fields = rbind(
        .ff("variable", "flag", "Flag", "SAFFL", required = TRUE),
        .ff("value", "text", "Value", "Y"))),
    filter = list(section = "data", label = "Keep rows (condition)",
      help = "Any condition, in R.",
      fields = rbind(.ff("expr", "expr", "Condition (R)", required = TRUE,
                         help = "e.g. AVISITN > 0 & !is.na(AVAL)"),
                     .ff("label", "text", "Why", help = "The comment above the filter in the program."),
                     .ff("warn", "text", "Warning when rows are left out",
                         help = "The program warns with it when the condition leaves rows out: {n} their count."))),
    derive = list(section = "data", label = "Derive a variable",
      help = "A new (or changed) variable, in R.",
      fields = rbind(
        .ff("variable", "text", "Variable", required = TRUE),
        .ff("expr", "expr", "Value (R)", required = TRUE, help = "e.g. AVAL / 7"))),
    time_unit = list(section = "data", label = "Change a time's unit",
      help = paste("A time shown in days, weeks, months or years.  AVAL is converted from its",
                   "unit, AVALU (DAYS, WEEKS, MONTHS, YEARS; days when the data has no AVALU) by",
                   "the study helper tte_time(); one unit in the data, or the program stops.",
                   "Another variable is a time in days."),
      fields = rbind(
        .ff("variable", "variable", "Time variable", "AVAL", required = TRUE),
        .ff("unit", "choice", "Unit", "months", names(.fig_units)))),
    levels = list(section = "data", label = "Order a variable's values",
      help = "The order of groups or visits on the axis and in the legend: by another variable (AVISIT by AVISITN), or listed.",
      fields = rbind(
        .ff("variable", "variable", "Variable", required = TRUE),
        .ff("order_by", "variable", "Order by", help = "e.g. AVISITN"),
        .ff("levels", "text", "Values, in order", help = "| between them"),
        .ff("labels", "text", "Their labels", help = "| between them"))),
    rank = list(section = "data", label = "Rank rows",
      help = "A row number after sorting, e.g. the bars of a waterfall.",
      fields = rbind(
        .ff("by", "variable", "Sort by", "AVAL", required = TRUE),
        .ff("descending", "logical", "Descending", "TRUE"),
        .ff("variable", "text", "New variable", "INDEX"))),
    code = list(section = "data", label = "R code",
      help = "What no step does: code that changes `df` or makes an object of its own (the datasets are there by their lower-case names).",
      fields = rbind(.ff("code", "code", "Code", required = TRUE),
                     .ff("label", "text", "What it does", help = "The comment above the code in the program."))),
    # ---- the steps that make an object of their own (`name`)
    survfit = list(section = "data", label = "Kaplan-Meier fit",
      help = "survfit2(Surv(time, censor == 0) ~ group).",
      fields = rbind(
        .ff("name", "text", "Name", "fit"),
        .ff("time", "variable", "Time", "AVAL", required = TRUE),
        .ff("censor", "variable", "Censor (0 = event)", "CNSR", required = TRUE),
        .ff("by", "variable", "Group", help = "Empty = one curve"),
        # (not given: the KM method's default of the study's ARD methods)
        .ff("conf_type", "choice", "Confidence interval", choices = c("log", "log-log", "plain"),
            help = paste("Not given: the Kaplan-Meier method's default of the ARD methods (log-log in the",
                         "sample standard, SAS PROC LIFETEST's default; survfit's own default is log)")),
        .ff("conf_level", "number", "Confidence level", 0.95))),
    summary = list(section = "data", label = "Summary statistics",
      help = "n, mean, SD, SE and an interval (lo, hi) of a value, by group and visit.",
      fields = rbind(
        .ff("name", "text", "Name", "sm"),
        .ff("value", "variable", "Value", "AVAL", required = TRUE),
        .ff("by", "variables", "By", required = TRUE),
        .ff("interval", "choice", "Interval (lo, hi)", "se", c("se", "sd", "ci")),
        .ff("positive", "logical", "Lower bound only above 0", "FALSE",
            help = "For a log axis: lo is left blank where it would be <= 0."))),
    summary_by = list(section = "data", label = "Summary by group",
      help = "n, mean, SD, SE and an interval of a value by group only (one row a group): a mean marker per box ...",
      fields = rbind(
        .ff("name", "text", "Name", "sg"),
        .ff("value", "variable", "Value", "AVAL", required = TRUE),
        .ff("by", "variables", "By", required = TRUE),
        .ff("interval", "choice", "Interval (lo, hi)", "se", c("se", "sd", "ci")))),
    rate = list(section = "data", label = "Rate with 95% CI",
      help = "Responders / n by group with the exact binomial interval: rate, lcl, ucl (%), and a label 'rate (x/n)'.",
      fields = rbind(
        .ff("name", "text", "Name", "rt"),
        .ff("category", "variable", "Category", "AVALC", required = TRUE),
        .ff("responders", "text", "Counted as response", "CR, PR", required = TRUE),
        .ff("by", "variables", "By", required = TRUE),
        .ff("label_cell", "text", "Label", .fig_label_cells$rate,
            help = paste0("The label's text: {rate}, {x}, {n}, {lcl} and {ucl}, each with a format ",
                          "if wanted ({rate:.1f}: one decimal, the study's rounding). ",
                          "A line break in it makes two lines.")))),
    count = list(section = "data", label = "Counts and percents",
      help = "n and % of each category within each group: n, pct, and a label 'pct%'.",
      fields = rbind(
        .ff("name", "text", "Name", "ct"),
        .ff("category", "variable", "Category", "AVALC", required = TRUE),
        .ff("by", "variables", "By", required = TRUE),
        .ff("levels", "text", "Categories, in order", help = "| between them; others follow"),
        .ff("label_cell", "text", "Label", .fig_label_cells$count,
            help = paste0("The label's text: {pct} and {n}, each with a format if wanted ",
                          "({pct:.0f}: no decimal, the study's rounding). ",
                          "A line break in it makes two lines.")))),
    subset = list(section = "data", label = "Another dataset (as an object)",
      help = "Rows of another dataset (or of `df`), by name, for layers that draw them: the assessments of a swimmer plot, the ongoing subjects ...",
      fields = rbind(
        .ff("name", "text", "Name", required = TRUE),
        .ff("dataset", "dataset", "Dataset", required = TRUE, help = "or df"),
        .ff("where", "expr", "Its rows (R)"),
        .ff("from_df", "variables", "Variables taken from df", help = "Joined by the key: the y position of its subject, a colour ..."),
        .ff("by", "variable", "Key", "USUBJID"))),
    ard_stats = list(section = "data", label = "Statistics from the ARD",
      help = "Statistics of the figure's ARD (its own, or a table's) as a data frame: a row per group, a column per statistic.",
      fields = rbind(
        .ff("name", "text", "Name", "st"),
        .ff("analysis_id", "analysis", "Analysis", required = TRUE),
        .ff("variable", "ard_variable", "Variable"),
        .ff("stats", "ard_stats", "Statistics", required = TRUE, help = "Several: n.risk, estimate"),
        .ff("by", "variables", "Groups kept", help = "Their columns, by name: TRT01A"))),
    `function` = list(section = "data", label = "Any function",
      help = "An object any function makes: survival::survfit, stats::quantile ... (its arguments in R).",
      fields = rbind(
        .ff("name", "text", "Name", "res"),
        .ff("fn", "text", "Function", required = TRUE, help = "pkg::fn, e.g. survival::survfit"),
        .ff("args", "named", "Arguments (R)",
            help = "formula = Surv(AVAL, CNSR == 0) ~ TRT01A | conf.type = \"log-log\""),
        .ff("data_arg", "text", "Data argument", "data",
            help = "The argument the object it reads goes to"))),
    ard = list(section = "data", label = "ARD analysis",
      help = "An analysis of the figure's ARD: a row of the study's ARD definition, made by the figure's ARD program (no line of the figure's program); ard_stats and ard_number read it.",
      fields = rbind(
        .ff("analysis_id", "text", "Analysis ID", required = TRUE),
        .ff("fn", "ard_function", "Function", required = TRUE, help = "e.g. cardx::ard_survival_survfit"),
        .ff("in", "analysis_data", "Analysis data", required = TRUE,
            help = "An analysis data of the ARD definition: the ARD is made from the definition alone"),
        .ff("args", "named", "Arguments (R)"))),
    # ---- layers
    km_curve = list(section = "layers", label = "KM curves", base = TRUE,
      help = "The Kaplan-Meier curves (ggsurvfit); the first layer.",
      fields = rbind(
        .ff("fit", "object", "Fit", "fit"),
        .ff("linewidth", "number", "Line width", 0.3),
        .ff("type", "choice", "Y axis", "survival", c("survival", "risk", "cumhaz"),
            help = "survival: S(t); risk: 1 - S(t), the cumulative incidence."))),
    km_ci = list(section = "layers", label = "KM confidence bands",
      help = "The curves' confidence intervals.",
      fields = rbind(.ff("alpha", "number", "Transparency", 0.2))),
    censor_mark = list(section = "layers", label = "Censor marks",
      help = "A mark where a subject is censored.",
      fields = rbind(
        .ff("shape", "choice", "Shape", "x", shapes),
        .ff("size", "number", "Size", 3),
        .ff("stroke", "number", "Stroke", 0.6))),
    ref_label = list(section = "layers", label = "Reference line labels",
      help = "Labels right of the panel at reference lines, e.g. 20% and -30%.",
      fields = rbind(
        .ff("y", "values", "At y", required = TRUE, help = "Several: 20, -30"),
        .ff("label", "text", "Label", "{y}", help = "{y} = the value, e.g. {y}%"),
        .ff("size", "number", "Size", 3.5))),
    risk_table = list(section = "layers", label = "Number at risk",
      panel = TRUE,
      help = "The number at risk below the curves, at the x axis's breaks.",
      fields = rbind(
        .ff("fit", "object", "Fit", "fit"),
        .ff("method", "choice", "Drawn as", "panel", c("panel", "add_risktable"),
            help = "panel: a plot of its own below the curves, the counts from the fit at the x axis's breaks; add_risktable: ggsurvfit's risk table."),
        .ff("title", "text", "Title", "Number of Patients at Risk"),
        .ff("size", "number", "Text size", 3),
        .ff("height", "number", "Height (share)", 0.167))),
    ard_number = list(section = "layers", label = "A number from the ARD",
      help = "One statistic of the figure's ARD printed on the plot: a median, a hazard ratio ... as the ARD has it.",
      fields = rbind(
        .ff("analysis_id", "analysis", "Analysis", required = TRUE),
        .ff("variable", "ard_variable", "Variable", required = TRUE),
        .ff("level", "text", "Level", help = "The variable's level, e.g. 0.5 for a KM's median"),
        .ff("stat", "ard_stat", "Statistic", "estimate", required = TRUE),
        .ff("group", "text", "Group", help = "TRT01A = Placebo (several: | between them)"),
        .ff("label", "text", "Label", "{value}",
            help = "{value} = the number; {conf.low}, {conf.high} ... other statistics of the same row, e.g. HR {estimate} (95% CI {conf.low}, {conf.high})"),
        .ff("digits", "number", "Decimals", help = "Empty: the text the ARD has (stat_fmt)"),
        .ff("x", "text", "x", "Inf"),
        .ff("y", "text", "y", "Inf"),
        .ff("hjust", "number", "Horizontal justification", 1.1),
        .ff("vjust", "number", "Vertical justification", 1.5),
        .ff("size", "number", "Size", 3))),
    n_table = list(section = "layers", label = "n by visit (panel)",
      panel = TRUE, help = "The n of each group at each x, below the plot.",
      fields = rbind(
        .ff("data", "object", "Data", "sm"),
        .ff("x", "variable", "X", required = TRUE, of = "data"),
        .ff("group", "variable", "Group", required = TRUE, of = "data"),
        .ff("label", "variable", "Value", "n", of = "data"),
        .ff("title", "text", "Title", "n"),
        .ff("height", "number", "Height (share)", 0.18))),
    text_column = list(section = "layers", label = "Text columns (panel at the right)",
      panel = TRUE,
      help = "Columns of text at the right of the plot, one row a y: a forest plot's N and estimate (95% CI).",
      fields = rbind(
        .ff("data", "object", "Data", "est"),
        .ff("y", "variable", "Y", "y", required = TRUE, of = "data"),
        .ff("columns", "text", "Columns", required = TRUE,
            help = "Heading = variable, | between columns: N = n_obs | Hazard ratio (95% CI) = txt"),
        .ff("size", "number", "Text size", 3),
        .ff("width", "number", "Width (share)", 0.4))),
    geom = list(section = "layers", label = "Any ggplot2 layer",
      help = "Any geom or stat by name, with its aesthetics and settings.",
      fields = rbind(
        .ff("geom", "text", "Function", "geom_point", required = TRUE,
            help = "e.g. geom_area, stat_ecdf, ggrepel::geom_text_repel"),
        .ff("data", "object", "Data", "df"),
        .ff("aes", "named", "Aesthetics", help = "x = AVAL | y = CHG | colour = TRT01A"),
        .ff("params", "named", "Settings (R)", help = "alpha = 0.3 | size = 2"))),
    layer_code = list(section = "layers", label = "R code",
      help = "Code that adds to the plot `p` (e.g. p <- p + annotate(...)).",
      fields = rbind(.ff("code", "code", "Code", required = TRUE),
                     .ff("label", "text", "What it does", help = "The comment above the code in the program."))),
    call = list(section = "layers", label = "Any function (call)",
      help = "p <- p + fn(data, aes(...), args...): any ggplot2 or extension function, checked against its own arguments.",
      fields = rbind(
        .ff("fn", "text", "Function", required = TRUE, help = "e.g. geom_label, add_quantile, or pkg::fn"),
        .ff("package", "text", "Package", help = "Defaults to the search order ggplot2 -> ggsurvfit -> patchwork."),
        .ff("data", "object", "Data", "df"),
        .ff("aes", "raw", "Aesthetics (map)", help = "x: AVAL | label: n -- values are expressions."),
        .ff("pos", "raw", "Positional arguments (sequence)"),
        .ff("args", "raw", "Named arguments (map)"),
        .ff("base", "logical", "First layer (p <- fn(...))", "FALSE"))),
    # ---- plot.add (a call, without `layer`/`base`; see `call` above)
    plot_add = list(section = "plot", label = "Add a call (figure-wide)",
      help = "p <- p + fn(...), after the figure's settings (scales, axes, labs, theme, legend) and before any panels: theme(), scale_*, coord_*, facet_*, guides, labs ...",
      fields = rbind(
        .ff("fn", "text", "Function", required = TRUE, help = "e.g. theme, facet_grid, scale_y_log10, or pkg::fn"),
        .ff("package", "text", "Package", help = "Defaults to the search order ggplot2 -> ggsurvfit -> patchwork."),
        .ff("data", "object", "Data"),
        .ff("aes", "raw", "Aesthetics (map)"),
        .ff("pos", "raw", "Positional arguments (sequence)"),
        .ff("args", "raw", "Named arguments (map)")))
  ), .fig_geom_pieces())
  .fig_io_fields(pcs)
}

# Each data step's objects: `in`, the one it reads, and `out`, the one it
# leaves -- both optional (.fig_step_io()); a named step's `out` is its
# `name`, a read's `in` its dataset
.fig_row_steps <- c("join", "param", "flag", "filter", "derive", "time_unit",
                    "levels", "rank")
.fig_io_fields <- function(pcs) {
  f_in <- .ff("in", "object", "In", help = "The object it reads; empty: the one above")
  f_out <- .ff("out", "text", "Out", help = "The object it leaves; empty: the one it reads")
  for (k in .fig_row_steps) pcs[[k]]$fields <- rbind(pcs[[k]]$fields, f_in, f_out)
  # (a code step runs in a scope of its own: `out` is the one object it keeps)
  pcs$code$fields <- rbind(pcs$code$fields, f_in,
    .ff("out", "text", "Out", help = paste0(
      "The one object the code keeps (it runs in a scope of its own); empty: the name ",
      "one assignment makes, else nothing")))
  for (k in c("survfit", "summary", "summary_by", "rate", "count", "function")) {
    pcs[[k]]$fields <- rbind(pcs[[k]]$fields,
      .ff("in", "object", "In", help = "The data it reads; empty: df (or the data a step put into an object of its own)"))
  }
  pcs$read$fields <- rbind(pcs$read$fields,
    .ff("out", "text", "Out", help = "The data frame it makes; empty: df, then df2, df3 ..."))
  pcs
}

# Every data step's object in and out, in order -- what the program's code
# and the checks follow.  Unset:
#   read      leaves df (the first), df2, df3 ... (the next ones)
#   join ...  (a step on rows) reads the object above it, leaves it changed
#   survfit ... (a named step) reads the data -- df, or the object a read or
#             a step's own `out` made last -- and leaves its `name`
#   code      reads the object above it; leaves `out` when said
#   ard       reads an analysis data, leaves nothing (the ARD's row)
# A design that says no `in` or `out` is read as before 0.0.24.9102 (but a
# second read makes df2 where it made df again).
.fig_step_io <- function(steps) {
  cur <- "df"
  dat <- "df"
  n_read <- 0L
  given <- function(s, f) {
    v <- s[[f]]
    if (is.null(v) || !length(v) || is.na(v[1L]) || !nzchar(trimws(v[1L]))) NULL else
      trimws(as.character(v[1L]))
  }
  io <- function(a, o) list(`in` = a %||% NA_character_, out = o %||% NA_character_)
  lapply(steps, function(s) {
    k <- s$step %||% ""
    i_in <- given(s, "in")
    i_out <- given(s, "out")
    if (identical(k, "read")) {
      n_read <<- n_read + 1L
      o <- i_out %||% if (n_read == 1L) "df" else paste0("df", n_read)
      cur <<- o
      dat <<- o
      io(NULL, o)
    } else if (k %in% .fig_row_steps) {
      a <- i_in %||% cur
      o <- i_out %||% a
      if (!is.null(i_in) || !is.null(i_out)) dat <<- o
      cur <<- o
      io(a, o)
    } else if (identical(k, "code")) {
      a <- i_in %||% cur
      if (!is.null(i_out)) cur <<- i_out
      io(a, i_out)
    } else if (k %in% c("survfit", "summary", "summary_by", "rate", "count", "function")) {
      o <- given(s, "name") %||% .fv(s, "name", k)
      cur <<- o
      io(i_in %||% dat, o)
    } else if (k %in% c("subset", "ard_stats")) {
      o <- given(s, "name") %||% .fv(s, "name", k)
      cur <<- o
      io(if (identical(k, "ard_stats")) "ard", o)
    } else if (identical(k, "ard")) {
      io(i_in, NULL)
    } else io(NULL, NULL)
  })
}

# the figure-wide settings
.fig_plot_fields <- function() .fig_cached("plot_fields", .fig_plot_fields_build)

.fig_plot_fields_build <- function() {
  rbind(
    .ff("title", "text", "Figure title"),
    .ff("x_label", "text", "X label"),
    .ff("y_label", "text", "Y label"),
    .ff("axis_title_width", "number", "Axis title width",
        help = "The number of characters after which an axis title wraps onto a new line; blank: the figure style's (50); !unset: no wrap."),
    .ff("x_min", "number", "X min"),
    .ff("x_max", "number", "X max"),
    .ff("x_by", "number", "X step"),
    .ff("x_text", "logical", "X axis text", "TRUE"),
    .ff("y_min", "number", "Y min"),
    .ff("y_max", "number", "Y max"),
    .ff("y_by", "number", "Y step"),
    .ff("x_log", "logical", "Log X axis", "FALSE"),
    .ff("y_log", "logical", "Log Y axis", "FALSE"),
    .ff("equal", "logical", "Equal X and Y scales", "FALSE",
        help = "The same range on both axes, e.g. baseline vs post-baseline; needs X and Y min / max."),
    .ff("facet_by", "variable", "One panel per", help = "A variable: one panel for each of its values."),
    .ff("colour_by", "variable", "Colours by", help = "The variable the palette's colours go to (groups, responses)."),
    .ff("palette", "choice", "Palette", "treatment", names(tfl_fig_palettes())),
    .ff("dodge", "number", "Dodge width", 0.3),
    .ff("theme", "choice", "Theme", "boxed", pp_themes),
    .ff("base_size", "number", "Base font size", 10),
    .ff("legend", "choice", "Legend", "bottom", .fig_legends),
    .ff("colours", "text", "Own colours",
        help = "This figure's colours for some values of the colour variable, over the palette's: CR = darkgreen, PD = #D62728 (in YAML, a mapping)."),
    .ff("legend_title", "text", "Legend title", help = "The legend's title; blank: none."),
    .ff("legend_labels", "expr", "Legend labels",
        help = "R: a character vector named by the colour variable's values, the legend's text for each (an arm with its median: the km template's legend_median makes one)."),
    # (its size is its report's: the report sheet's figure_width_in /
    # figure_height_in, blank the page's body -- tfl_fig_page_size())
    .ff("dpi", "number", "DPI", 300,
        help = "The resolution only: pixels = inches x dpi. Its size on the page is step 4's (its own size, fit to the page, or inches); the dpi does not change it."),
    .ff("add", "pieces", "Additional calls (plot.add)", of = "plot_add",
        help = "Any ggplot2/extension call, after the figure's settings and before any panels."))
}

#' The pieces of a figure design
#'
#' Every piece a figure is made of -- the data
#' steps (those with a `name` make an object of their own: a fit, summary
#' statistics ...), the figure-wide settings and the layers -- with its
#' fields.
#'
#' @return A data frame: `section` (`data`, `plot`, `layers`),
#'   `piece`, `piece_label`, `piece_help`, `field`, `kind` (`dataset`,
#'   `variable`, `variables`, `flag`, `param`, `object` (the data or a
#'   statistic by name), `choice`, `number`, `logical`, `text`, `expr` (R),
#'   `code`, `named` (`name = value | ...`), and of the figure's ARD:
#'   `analysis`, `ard_variable`, `ard_stat`, `ard_stats` (one or several
#'   statistics)), `label`, `default`,
#'   `choices` (`|` between them), `help`, `required`, `of`.
#' @noRd
tfl_fig_parts <- function() .fig_cached("parts", .fig_parts_build)

.fig_parts_build <- function() {
  p <- .fig_pieces()
  rows <- lapply(names(p), function(k) {
    f <- p[[k]]$fields
    cbind(section = p[[k]]$section, piece = k, piece_label = p[[k]]$label,
          piece_help = p[[k]]$help %||% "", f, stringsAsFactors = FALSE)
  })
  pl <- cbind(section = "plot", piece = "plot", piece_label = "Figure",
              piece_help = "The figure-wide settings.", .fig_plot_fields(),
              stringsAsFactors = FALSE)
  out <- do.call(rbind, c(rows, list(pl)))
  rownames(out) <- NULL
  out
}

# ---- the code ---------------------------------------------------------------

# a piece's field, else its default ("" / NA = not set)
.fv <- function(piece, field, kind) {
  v <- piece[[field]]
  if (!is.null(v) && length(v) && !(length(v) == 1L && (is.na(v) || identical(v, "")))) {
    return(v)
  }
  defs <- .fig_pieces()[[kind]]$fields
  d <- defs$default[defs$field == field]
  if (!length(d) || is.na(d)) NULL else d
}
.pv <- function(plot, field) {
  v <- plot[[field]]
  if (!is.null(v) && length(v) && !(length(v) == 1L && (is.na(v) || identical(v, "")))) {
    return(v)
  }
  f <- .fig_plot_fields()
  d <- f$default[f$field == field]
  if (!length(d) || is.na(d)) NULL else d
}
.lgl <- function(v) isTRUE(as.logical(v))
.split_vals <- function(v) {
  if (is.null(v)) return(character())
  v <- unlist(strsplit(as.character(v), "\\s*[|,]\\s*"))
  trimws(v[nzchar(trimws(v))])
}
# "a = 1 | b = x" or a named list -> c(a = "1", b = "x")
.named <- function(v) {
  if (is.null(v)) return(character())
  if (is.list(v) || !is.null(names(v))) {
    v <- unlist(v)
    return(stats::setNames(as.character(v), names(v)))
  }
  parts <- .split_vals(gsub(",", "\u0001", v))
  parts <- gsub("\u0001", ",", parts)
  parts <- parts[grepl("=", parts, fixed = TRUE)]
  stats::setNames(trimws(sub("^[^=]*=", "", parts)), trimws(sub("=.*$", "", parts)))
}
# the data part: the steps, in order, as pipes -- one an object: `df` from
# a read, or the object a named step makes (a fit, summary statistics ...),
# which the steps after it change; and the datasets it reads.  The
# figure's code lists go on `df`, last of its steps before the first
# named object (each listed column a factor in its list's order).
# `subjects`: the report's subjects (A2), list(object, dataset, id) of
# .fig_subjects_part(): a read of a dataset is the records of its subjects
# (joined to them, .fig_subjects_join()), a read of their own dataset the
# subjects themselves; NULL (a design on its own) reads the dataset as it is.
.fig_named_steps <- c("survfit", "summary", "summary_by", "rate", "count", "subset",
                      "ard_stats", "function")

.fig_steps_code <- function(steps, levels = NULL, order = FALSE, subjects = NULL) {
  out <- character()
  pipe <- character()
  reads <- character()
  adata <- character()
  libs <- character()
  # what each code step makes and does not keep (.fig_kept_check())
  lost <- list()
  cur <- "df"
  lv_todo <- length(levels) > 0L
  flush <- function() {
    if (length(pipe)) {
      out <<- c(out, paste0(cur, " <- ", paste(pipe, collapse = " |>\n  ")), "")
      pipe <<- character()
    }
  }
  put_levels <- function() {
    if (!lv_todo) return(invisible())
    if (!identical(cur, "df")) {
      flush()
      cur <<- "df"
    }
    pipe <<- c(if (!length(pipe)) "df" else pipe, .levels_call(levels))
    lv_todo <<- FALSE
  }
  # a step written as code of its own (not a pipe's line): the object it
  # starts from -- the pipe's so far written out first
  block_src <- function() {
    if (length(pipe) == 1L) {
      src <- pipe[[1L]]
      pipe <<- character()
      return(src)
    }
    flush()
    cur
  }
  io <- .fig_step_io(steps)
  # the design joins ADSL: a dataset read is ordered by ADSL's arms where it
  # has no number of its own
  adsl_joined <- any(vapply(steps, function(z) {
    identical(z$step, "join") && identical(toupper(.fv(z, "dataset", "join") %||% ""), .subject_data())
  }, NA))
  for (i in seq_along(steps)) {
    s <- steps[[i]]
    k <- s$step
    a <- io[[i]][["in"]]
    o <- io[[i]][["out"]]
    v <- function(f) .fv(s, f, k)
    # an object read that no step made before: a dataset (adtte, adsl ...)
    made <- c("df", "ard", vapply(io[seq_len(i - 1L)], `[[`, "", "out"))
    if (!is.na(a) && !a %in% made && !identical(k, "ard")) reads <- c(reads, toupper(a))
    add <- function(x) {
      # filter(a) |> filter(b) is filter(a, b)
      last <- if (length(pipe)) pipe[[length(pipe)]] else ""
      if (length(x) == 1L && startsWith(x, "filter(") && startsWith(last, "filter(") &&
          !grepl("\n", last, fixed = TRUE) && !grepl("\n", x, fixed = TRUE)) {
        pipe[[length(pipe)]] <<- paste0(substr(last, 1L, nchar(last) - 1L), ", ",
                                        substring(x, 8L))
        return(invisible())
      }
      pipe <<- c(if (!length(pipe)) cur else pipe, x)
    }
    if (k %in% .fig_named_steps) {
      # an object of its own: the code lists are on df before it
      put_levels()
      flush()
      r <- .fig_stats_code(list(s), src = if (is.na(a)) "df" else a)
      libs <- c(libs, r$libs)
      nm <- o
      txt <- r$code[[1L]]
      lhs <- paste0(nm, " <- ")
      cur <- nm
      pipe <- if (startsWith(txt, lhs)) substring(txt, nchar(lhs) + 1L) else txt
      next
    }
    # a step on rows of another object than the pipe's, or into another:
    # an assignment of its own (df_ev <- df |> filter(...))
    if (k %in% .fig_row_steps && (!identical(a, cur) || !identical(o, cur))) {
      flush()
      cur <- o
      pipe <- a
    }
    switch(k,
      read = {
        flush()
        cur <- o
        # one of the report's analysis data, made before (its data part,
        # tfl_ard_code(part = "data")), or a dataset
        dd <- .fig_read_data(s)
        if (!is.null(dd)) {
          adata <- c(adata, dd)
          pipe <- dd
        } else {
          ds <- toupper(v("dataset"))
          reads <- c(reads, ds)
          pipe <- if (!is.null(subjects) && identical(ds, toupper(subjects$dataset))) {
            # the report's subjects themselves (made, in order, by the data part)
            subjects$object
          } else {
            # the arms in their numeric order (TRT01P by TRT01PN), first of
            # the pipe -- before any filter or fit (the study's helper
            # order_levels(); the code lists, set later, win); then, in a
            # report with an analysis set, its subjects' records only
            c(pp_ds_name(ds), if (order) .order_levels_step(
              NULL, if (adsl_joined && ds != .subject_data()) pp_ds_name(.subject_data())),
              if (!is.null(subjects)) .fig_subjects_join(subjects))
          }
        }
      },
      join = {
        ds <- toupper(v("dataset"))
        reads <- c(reads, ds)
        vars <- .split_vals(v("vars"))
        by <- v("by")
        w <- v("where")
        # its conditions as filter()'s arguments (`SAFFL == "Y", PART == "Part 1"`)
        e <- if (!is.null(w)) tryCatch(str2lang(w), error = function(err) NULL)
        if (!is.null(e) && .and_parts_n(e) > 1L) {
          w <- paste(vapply(.and_parts(e), .expr_text, ""), collapse = ", ")
        }
        semi <- identical(v("how"), "semi")
        sel <- paste(c(by, if (!semi) vars), collapse = ", ")
        # ADSL's arms it brings in their numeric order
        ord <- order && !semi && ds == .subject_data() && any(grepl("^(TRT|ARM|ACTARM)", vars))
        add(paste0(if (semi) "semi_join" else "left_join", "(\n    ", pp_ds_name(ds),
                   if (ord) paste0(" |> ", .order_levels_step(NULL)),
                   if (!is.null(w)) paste0(" |> filter(", w, ")"),
                   " |> select(", sel, "),\n    by = ", q(by), "\n  )"))
      },
      param = {
        vals <- .split_vals(v("value"))
        add(if (length(vals) == 1L) sprintf("filter(%s == %s)", v("variable"), q(vals))
            else sprintf("filter(%s %%in%% %s)", v("variable"), vec_code(vals)))
      },
      flag = add(sprintf("filter(%s == %s)", v("variable"), q(v("value")))),
      filter = {
        lab <- v("label")
        if (is.null(v("warn"))) {
          add(paste0(if (!is.null(lab)) paste0(paste(.as_comment(lab), collapse = "\n  "), "\n  "), sprintf("filter(%s)", v("expr"))))
        } else {
          # the rows it leaves out counted, and said: code of its own
          src <- block_src()
          out <- c(out, .fig_filter_warn_code(src, cur, v("expr"), v("warn"), lab), "")
        }
      },
      derive = add(sprintf("mutate(%s = %s)", v("variable"), v("expr"))),
      time_unit = if (identical(v("variable"), "AVAL")) {
        # AVAL's unit is the data's (AVALU): the study helper tte_time()
        # checks it and converts (one unit in the data; no AVALU = days)
        add(sprintf("tte_time(%s)", q(v("unit"))))
      } else if (!identical(v("unit"), "days")) {
        # another variable: a time in days (TRTDURD, ADY ...)
        add(sprintf("# days -> %s\n  mutate(%s = %s / %s)", v("unit"), v("variable"),
                    v("variable"), .fig_unit_ref(v("unit"))))
      },
      levels = {
        var <- v("variable")
        lv <- .split_vals(v("levels"))
        lb <- .split_vals(v("labels"))
        ob <- v("order_by")
        add(if (length(lv)) {
          sprintf("mutate(%s = factor(%s, levels = %s%s))", var, var, vec_code(lv),
                  if (length(lb) == length(lv)) paste0(", labels = ", vec_code(lb)) else "")
        } else if (!is.null(ob)) {
          sprintf("mutate(%s = reorder(factor(%s), %s))", var, var, ob)
        } else sprintf("mutate(%s = factor(%s))", var, var))
      },
      rank = {
        by <- v("by")
        add(c(sprintf("arrange(%s)", if (.lgl(v("descending"))) sprintf("desc(%s)", by) else by),
              sprintf("mutate(%s = row_number())", v("variable"))))
      },
      code = {
        flush()
        # the user's code (.code_piece()): it keeps its `out`, else the one
        # name one expression assigns; what else it makes stays in it
        txt <- paste(as.character(s$code), collapse = "\n")
        keep <- if (!is.na(o)) o else .code_one_target(txt)
        made <- setdiff(.code_assigns(txt), keep)
        out <- c(out, if (!is.null(s$label)) .as_comment(s$label), .code_piece(txt, keep, "name"), "")
        if (length(made) && !anyNA(made)) {
          lost[[length(lost) + 1L]] <- list(names = made, at = length(out), part = sprintf("data[%d] code", i))
        }
        if (!is.na(o)) cur <- o
      },
      # an analysis of the ARD: its row of the ARD definition, not a line here
      ard = NULL,
      stop("Unknown data step: ", k, call. = FALSE))
  }
  put_levels()
  flush()
  list(code = out, reads = unique(reads), libs = unique(libs), data = unique(adata), lost = lost)
}

# A code step keeps one object (its `out`); what else it makes stays in its
# scope.  A line after it -- its data steps, `later` (the plot) -- that
# reads one of those stops the program's writing, saying which `out` to give.
.fig_kept_check <- function(d, later = character()) {
  code <- c(d$code, later)
  for (l in d$lost) {
    after <- code[seq_along(code) > l$at]
    read <- intersect(l$names, .code_reads(paste(after, collapse = "\n")))
    if (length(read)) {
      .ard_stop(sprintf(paste0("%s: its code makes `%s`, which a later line reads; a code step ",
                               "runs in a scope of its own and keeps only its `out`: say ",
                               "`out: %s` (another object: a code step of its own)."),
                        l$part, read[1L], read[1L]))
    }
  }
  invisible(TRUE)
}

# A filter step that warns with `warn` ({n}: the rows left out) when it
# leaves rows out
.fig_filter_warn_code <- function(src, dst, expr, warn, label = NULL) {
  parts <- strsplit(paste0(warn, "\u0001"), "{n}", fixed = TRUE)[[1L]]
  parts[length(parts)] <- sub("\u0001$", "", parts[length(parts)])
  # the text's pieces with the count between them
  msg <- c(rbind(q(parts), sprintf("n_before - nrow(%s)", dst)))
  msg <- msg[-length(msg)]
  msg <- paste(msg[msg != "\"\""], collapse = ", ")
  c(if (!is.null(label)) .as_comment(label),
    sprintf("n_before <- nrow(%s)", src),
    sprintf("%s <- %s |>", dst, src),
    sprintf("  filter(%s)", expr),
    sprintf("if (nrow(%s) < n_before) {", dst),
    sprintf("  warning(%s, call. = FALSE)", msg),
    "}")
}

# the analysis data a read step reads (`data`, a data_id), or NULL: it
# reads its dataset
.fig_read_data <- function(s) {
  d <- s[["data"]]
  if (is.character(d) && length(d) == 1L && !is.na(d) && nzchar(trimws(d))) trimws(d)
}

# ---- a report's subjects (A2: one population rule) -------------------------
# A figure of a report with an analysis set (its data's `population:`) reads the
# records of its subjects only, as the ARD programs' analysis data do: the
# subjects made once by the report's data part (.ard_data_part(): the object
# <dataset>_sub), every dataset the design reads joined to them.  No step
# keeps a population (a `flag` step is for a record flag, ANL01FL).

# The subjects of the analysis set `pop` of report `output_id`, as the data
# part of its program makes them, with its analysis data `data` (the ARD
# definition `x`): list(code = <the data part's lines>, subjects =
# list(object, dataset, id)).  NULL only when the report has no analysis
# set.  A set the study does not define, or whose subjects cannot be made,
# stops (no figure of every subject: the rule of the template's analysis
# set, .tpl_population_check(), and of the ARD programs).
.fig_subjects_part <- function(x, output_id, pop, data = character(), items = NULL, levels = NULL) {
  pop <- .na_scalar(pop)
  if (is.na(pop)) return(NULL)
  pops <- x$populations
  ids <- if (!is.null(pops)) as.character(pops$population_id) else character()
  if (!pop %in% ids) .fig_subjects_stop(.fig_subjects_unknown(output_id, pop, ids))
  k <- match(pop, pops$population_id)
  ds <- pops$dataset[k]
  # (its own objects after its data, when it has some: .ard_objects_part())
  made <- .ard_data_part(x, output_id, data = data, population_id = pop, items = items, levels = levels)
  obj <- unname(attr(made, "renamed")[paste0("pop_", .r_name(pop))])
  if (!length(obj) || is.na(obj)) {
    # (no object of its own: the analysis data that is the set itself --
    # .pop_as_adata() made the set under its name: the report's subjects
    # row, `{id: adsl_sub, from: ADSL, population: SAF}`, made here -- or,
    # a set with no condition, its dataset as it is: .pop_identity())
    ad <- .adata_of(.adata_sheet(x), output_id)
    na <- function(v) if (is.null(v)) rep(TRUE, nrow(ad)) else is.na(v)
    made_ids <- sub(" <- .*$", "", grep("^[A-Za-z.][A-Za-z0-9._]* <- ", unlist(made), value = TRUE))
    of_set <- ad$data_id %in% made_ids & toupper(ad$from) %in% toupper(ds) &
      ad$population_id %in% pop & na(ad$subjects_in) & na(ad$code)
    same <- ad$data_id[of_set & na(ad$where) & na(ad$join) & na(ad$levels)]
    # (one subjects row with more to it, `where: AGE >= 65`: the report's
    # subjects are those it keeps of the set)
    own <- ad$data_id[of_set]
    plain <- is.na(pops$where[k]) && is.na(pops$derive[k] %||% NA)
    obj <- if (length(same)) same[1L] else if (length(own) == 1L) own else if (plain) .r_name(ds) else NA_character_
  }
  if (is.na(obj)) {
    .fig_subjects_stop(sprintf(paste0("%s: the subjects of analysis set %s are not made by its ARD ",
                                      "definition (no object of them); the figure would draw every ",
                                      "subject."), output_id, pop))
  }
  list(code = .fig_subjects_lines(made), subjects = list(object = obj, dataset = ds,
                                                         id = .subject_key(x)))
}

# The data part's lines as a figure's subjects part: its lines only, no
# section heading (`# ---- data ----`, `# ---- code lists ... ----`): the
# program writer writes each section's heading once, the subjects inside
# the figure's own data section
.fig_subjects_lines <- function(code) {
  code <- as.character(unlist(code))
  code <- code[!grepl("^# ---- .* ----$", code)]
  # (no blank line first, none twice in a row)
  while (length(code) && !nzchar(code[1L])) code <- code[-1L]
  blank <- !nzchar(code)
  code[!(blank & c(FALSE, blank[-length(blank)]))]
}

# The message of a report's analysis set `pop` that is none of the study's
# (`ids`: data.yml `populations:`, as its ARD definition has them,
# character(0) when it defines none): the shared text (.pop_unknown_text())
.fig_subjects_unknown <- function(output_id, pop, ids) {
  sprintf("%s: the report's analysis set: %s; the figure would draw every subject.",
          output_id, .pop_unknown_text(pop, ids))
}

# ... and of a report's set whose subjects have no ARD definition to be
# made from (none, or one that cannot be made: `why`)
.fig_subjects_no_ard <- function(output_id, pop, why = NULL) {
  sprintf(paste0("%s: the report's analysis set %s: its subjects are made from the study's ARD ",
                 "definition, %s; the figure would draw every subject."),
          output_id, pop,
          if (is.null(why)) "and the study has none" else paste0("which cannot be made (", why, ")"))
}

# A figure's subjects that cannot be made stop with the message (class
# `tfl_fig_subjects`: a report program writes it as its stop() line,
# .rp_fig_subjects(); the AI's draw stops with it)
.fig_subjects_stop <- function(msg) {
  stop(structure(class = c("tfl_fig_subjects", "error", "condition"),
                 list(message = msg, call = NULL)))
}

# ... and of a report's set in a session's call given no study to make its
# subjects from (`fn`: the call)
.fig_subjects_no_study <- function(output_id, pop, fn) {
  sprintf(paste0("%s: the report's analysis set %s: its subjects are made from the study's ARD ",
                 "definition: give %s the study (`study =`); the figure would draw every subject."),
          output_id, pop, fn)
}

# A figure report's subjects wherever it is made -- its program, the AI's
# draw, tfl_content_code(), tfl_content_run(), tfl_run_output() (canon
# 11-15: every way a figure is made applies the report's set): the
# subjects part its program writes (.fig_subjects_part()), from the
# study's ARD definition (`sheets`: the study's, when the caller has them).
# NULL only when the report has no analysis set; a set whose subjects
# cannot be made -- none of the study's, no study, no ARD definition --
# stops (class `tfl_fig_subjects`).  `fn`: the call, for the message.
.fig_output_subjects <- function(output, study, fn, data = character(), sheets = NULL) {
  pop <- .report_set(output, if (is.list(study)) study$dir)
  if (is.na(pop)) return(NULL)
  id <- output$id
  if (is.null(study)) .fig_subjects_stop(.fig_subjects_no_study(id, pop, fn))
  if (is.character(study)) study <- tfl_read_study_spec(study)
  x <- tryCatch(.ard_spec_of_study(study, output_id = id, sheets = sheets)$spec,
                error = function(e) .fig_subjects_stop(.fig_subjects_no_ard(id, pop, conditionMessage(e))))
  if (is.null(x)) .fig_subjects_stop(.fig_subjects_no_ard(id, pop))
  .fig_subjects_part(x, id, pop, data = data)
}

# The datasets a figure report's read steps read (its analysis data, `data:`,
# not among them): those the subjects' join applies to
.fig_output_reads <- function(output) {
  steps <- output$data$steps %||% list()
  unique(toupper(unlist(lapply(steps, function(s) {
    if (is.list(s) && identical(s$step, "read") && is.null(.fig_read_data(s))) s$dataset
  }))))
}

# A figure report's subjects in a session (tfl_content_code(),
# tfl_content_run()): .fig_output_subjects(), for a figure that reads a
# dataset (as the program makes them: .rp_fig_subjects()); NULL for one
# that reads none (its ARD, its analysis data) and for a `figure:` key's
# (its data is its ARD definition's, the set in it)
.fig_session_subjects <- function(output, study, fn) {
  if (!is.null(output$figure) || !length(.fig_output_reads(output))) return(NULL)
  .fig_output_subjects(output, study, fn)
}

# The subjects made in a session's environment `env`: their code (the data
# part's, its own reads of the study's files) run in the study folder,
# with the study's helpers (set_levels(), order_levels())
.fig_subjects_eval <- function(sj, env, study, output_id) {
  eval(parse(text = tfl_helpers_code()), env)
  wd <- setwd(study$dir)
  on.exit(setwd(wd), add = TRUE)
  .eval_study_code(sj$code, env, study, ".", output_id = output_id)
  invisible(env)
}

# A figure's code with its subjects part first (`sj`: .fig_output_subjects()'s,
# or a stop() line with no subjects), the code's attributes kept
.fig_code_with_subjects <- function(code, sj) {
  if (is.null(sj)) return(code)
  at <- attributes(code)
  out <- c("# the report's subjects: its analysis set (its data's population)",
           as.character(unlist(sj$code)), "", as.character(code))
  at$names <- NULL
  attributes(out) <- at
  out
}

# The join that keeps a records dataset's rows of the report's subjects:
# the ARD programs' (.subjects_join(), no column taken), laid out as a step
# of the figure's pipe
.fig_subjects_join <- function(subjects) {
  # (dplyr is the figure's: attached by its setup, or its library() line)
  j <- gsub("dplyr::", "", .subjects_join(subjects$object, subjects$id), fixed = TRUE)
  gsub("\n", "\n  ", .lay(.step_cl(j[[length(j)]]), lead = 2L), fixed = TRUE)
}

.fig_stats_code <- function(steps, src = "df") {
  out <- character()
  libs <- character()
  for (s in steps) {
    k <- s$step
    v <- function(f) .fv(s, f, k)
    switch(k,
      survfit = {
        libs <- c(libs, "ggsurvfit")
        ct <- v("conf_type") %||% .km_conf_type_default() %||% "log"
        cl <- as.numeric(v("conf_level") %||% 0.95)
        out <- c(out, sprintf("%s <- survfit2(%s ~ %s, data = %s%s%s)",
                              v("name"), .tte_surv(v("time"), v("censor"), pkg = FALSE),
                              v("by") %||% "1", src,
                              if (!identical(ct, "log")) paste0(", conf.type = ", q(ct)) else "",
                              if (!isTRUE(all.equal(cl, 0.95))) paste0(", conf.int = ", format(cl)) else ""),
                 "")
      },
      summary = {
        by <- .split_vals(v("by"))
        val <- v("value")
        iv <- v("interval")
        lohi <- switch(iv,
          se = c("mean - se", "mean + se"),
          sd = c("mean - sd", "mean + sd"),
          ci = c("ifelse(n > 1, mean - qt(0.975, pmax(n - 1, 1)) * se, NA_real_)",
                 "ifelse(n > 1, mean + qt(0.975, pmax(n - 1, 1)) * se, NA_real_)"))
        out <- c(out, paste0(v("name"), " <- ", src, " |>\n",
          sprintf("  filter(!is.na(%s)) |>\n", val),
          sprintf("  group_by(%s) |>\n", paste(by, collapse = ", ")),
          sprintf("  summarise(n = n(), mean = mean(%s), sd = sd(%s), .groups = \"drop\") |>\n", val, val),
          sprintf("  mutate(se = sd / sqrt(n), lo = %s, hi = %s)", lohi[1], lohi[2]),
          if (.lgl(v("positive"))) " |>\n  mutate(lo = ifelse(lo > 0, lo, NA))   # log axis: no lower bar at or below 0"), "")
      },
      summary_by = {
        by <- .split_vals(v("by"))
        val <- v("value")
        lohi <- switch(v("interval"),
          se = c("mean - se", "mean + se"),
          sd = c("mean - sd", "mean + sd"),
          ci = c("ifelse(n > 1, mean - qt(0.975, pmax(n - 1, 1)) * se, NA_real_)",
                 "ifelse(n > 1, mean + qt(0.975, pmax(n - 1, 1)) * se, NA_real_)"))
        out <- c(out, paste0(v("name"), " <- ", src, " |>\n",
          sprintf("  filter(!is.na(%s)) |>\n", val),
          sprintf("  group_by(%s) |>\n", paste(by, collapse = ", ")),
          sprintf("  summarise(n = n(), mean = mean(%s), sd = sd(%s), .groups = \"drop\") |>\n", val, val),
          sprintf("  mutate(se = sd / sqrt(n), lo = %s, hi = %s)", lohi[1], lohi[2])), "")
      },
      rate = {
        by <- .split_vals(v("by"))
        resp <- .split_vals(v("responders"))
        out <- c(out, paste0(v("name"), " <- ", src, " |>\n",
          sprintf("  group_by(%s) |>\n", paste(by, collapse = ", ")),
          sprintf("  summarise(n = n(), x = sum(%s %%in%% %s), .groups = \"drop\") |>\n", v("category"), vec_code(resp)),
          "  mutate(\n",
          "    rate  = 100 * x / n,\n",
          "    lcl   = 100 * mapply(function(x, n) binom.test(x, n)$conf.int[1], x, n),\n",
          "    ucl   = 100 * mapply(function(x, n) binom.test(x, n)$conf.int[2], x, n),\n",
          "    label = ", .fig_label_code(v, "rate"), "\n",
          "  )"), "")
      },
      count = {
        by <- .split_vals(v("by"))
        cat <- v("category")
        lv <- .split_vals(v("levels"))
        out <- c(out, paste0(v("name"), " <- ", src, " |>\n",
          sprintf("  count(%s, %s) |>\n", paste(by, collapse = ", "), cat),
          sprintf("  group_by(%s) |>\n", paste(by, collapse = ", ")),
          "  mutate(pct = 100 * n / sum(n), label = ", .fig_label_code(v, "count"), ") |>\n",
          "  ungroup()",
          if (length(lv)) sprintf(" |>\n  mutate(%s = factor(%s, levels = unique(c(intersect(%s, %s), sort(%s)))))",
                                  cat, cat, vec_code(lv), cat, cat)), "")
      },
      ard_stats = {
        st <- .split_vals(v("stats"))
        by <- .split_vals(v("by"))
        # laid out as the ARD programs' calls: an argument a line past 80
        call <- .cl("ard_stats", c(
          list("ard", .vec_or_q(.split_vals(v("analysis_id")))[[1L]]),
          if (!is.null(v("variable"))) list(variable = q(v("variable"))),
          list(stats = .vec_or_q(st)),
          if (length(by)) list(by = .vec_or_q(by))))
        to <- paste0(v("name"), " <- ")
        out <- c(out, paste0(to, .lay(call, lead = nchar(to))), "")
      },
      subset = {
        ds <- v("dataset")
        src <- if (toupper(ds) == "DF") "df" else pp_ds_name(toupper(ds))
        from <- .split_vals(v("from_df"))
        w <- v("where")
        out <- c(out, paste0(v("name"), " <- ", src,
          if (!is.null(w)) sprintf(" |>\n  filter(%s)", w),
          if (length(from)) sprintf(" |>\n  inner_join(df |> select(%s), by = %s)",
                                    paste(c(v("by"), from), collapse = ", "), q(v("by")))), "")
      },
      # any function: its arguments as written (R), the object it reads
      # given to its data argument
      `function` = {
        a <- .named(v("args"))
        parts <- c(if (length(a)) paste(names(a), "=", a), paste(v("data_arg"), "=", src))
        out <- c(out, sprintf("%s <- %s(%s)", v("name"), v("fn"), paste(parts, collapse = ", ")), "")
      },
      stop("Unknown statistics step: ", k, call. = FALSE))
  }
  list(code = out, libs = libs)
}

# one value as code: a vector of several (c(...)) or one, each quoted
.vec_or_q <- function(x) if (length(x) == 1L) q(x) else vec_code(x)

# a number (Inf, -Inf, 0.5) as it is, else quoted
.num_or_q <- function(x) {
  x <- as.character(x)
  if (!is.na(suppressWarnings(as.numeric(x)))) x else q(x)
}

# An ard_number's group: `TRT01A = Placebo | SEX = F` (or a YAML map) as
# a named list
.ard_group <- function(g) {
  if (is.null(g)) return(list())
  if (is.list(g)) return(lapply(g, as.character))
  parts <- trimws(strsplit(paste(g, collapse = "|"), "|", fixed = TRUE)[[1L]])
  parts <- parts[nzchar(parts)]
  nm <- trimws(sub("=.*$", "", parts))
  val <- trimws(sub("^[^=]*=", "", parts))
  stats::setNames(as.list(val), nm)
}

# An ard_number's label: `{value}` is its statistic, `{<stat_name>}`
# another statistic of the same address (`HR {estimate} (95% CI
# {conf.low}, {conf.high})`), each through ard_value() of the study
# helpers; no placeholder: the number alone
.ard_label_parts <- function(l) {
  lab <- .fv(l, "label", "ard_number") %||% "{value}"
  m <- gregexpr("[{][A-Za-z.][A-Za-z0-9._]*[}]", lab)
  keys <- regmatches(lab, m)[[1L]]
  stats <- substr(keys, 2L, nchar(keys) - 1L)
  stats[stats == "value"] <- .fv(l, "stat", "ard_number")
  list(texts = regmatches(lab, m, invert = TRUE)[[1L]], stats = stats)
}

.ard_label_code <- function(l) {
  v <- function(f) .fv(l, f, "ard_number")
  g <- .ard_group(l$group)
  call_of <- function(stat) sprintf("ard_value(%s)", paste(c(
    "ard", q(v("analysis_id")), q(v("variable")), q(stat),
    if (length(g)) paste(names(g), "=", vapply(g, q, "")),
    if (!is.null(v("level"))) paste("level =", .num_or_q(v("level"))),
    if (!is.null(v("digits"))) paste("digits =", v("digits"))), collapse = ", "))
  lp <- .ard_label_parts(l)
  if (!length(lp$stats)) return(call_of(v("stat")))
  calls <- vapply(lp$stats, call_of, "", USE.NAMES = FALSE)
  tx <- lp$texts
  # a piece: the text before a number, and the number; the text after
  # the last on its own
  pieces <- c(vapply(seq_along(calls), function(j)
    paste(c(if (nzchar(tx[[j]])) q(tx[[j]]), calls[[j]]), collapse = ", "), ""),
    if (nzchar(tx[[length(tx)]])) q(tx[[length(tx)]]))
  if (length(calls) == 1L) {
    return(if (length(pieces) == 1L && !nzchar(tx[[1L]])) calls else
      sprintf("paste0(%s)", paste(pieces, collapse = ", ")))
  }
  # several numbers: one a line
  paste0("paste0(\n    ", paste(pieces, collapse = ",\n    "), "\n  )")
}

.fig_layer_code <- function(l, i, plot) {
  k <- l$layer
  v <- function(f) .fv(l, f, k)
  dodge <- if (.lgl(v("dodge"))) "position = pd"
  num <- function(f) v(f)
  term <- function(fn, ...) {
    a <- c(...)
    a <- a[!vapply(a, is.null, logical(1)) & nzchar(a)]
    sprintf("%s(%s)", fn, paste(a, collapse = ", "))
  }
  kv <- function(name, val) if (!is.null(val)) paste(name, "=", val)
  lbl <- function(title) paste0("# ---- layer ", i, ": ", title, " ----")
  switch(k,
    km_curve = list(base = sprintf("p <- ggsurvfit(%s, %slinewidth = %s%s%s)", v("fit"),
                                   if (!identical(v("type") %||% "survival", "survival"))
                                     sprintf("type = %s, ", q(v("type"))) else "",
                                   num("linewidth"),
                                   if (is.null(plot$colour_by)) ", colour = pal[[1]]" else "",
                                   if (isTRUE(l$.linetype_by)) ", linetype_aes = TRUE" else "")),
    km_ci = list(code = c(lbl("KM confidence bands"),
      sprintf("p <- p + add_confidence_interval(alpha = %s%s)", num("alpha"),
              if (is.null(plot$colour_by)) ", fill = pal[[1]]" else ""))),
    censor_mark = list(code = c(lbl("censor marks"),
      sprintf("p <- p + add_censor_mark(shape = %s, size = %s, stroke = %s%s)",
              pp_shape_code(v("shape"), "x"), num("size"), num("stroke"),
              if (is.null(plot$colour_by)) ", colour = pal[[1]]" else ""))),
    ref_label = {
      ys <- .split_vals(v("y"))
      yc <- if (length(ys) == 1L) ys else sprintf("c(%s)", paste(ys, collapse = ", "))
      parts <- strsplit(v("label"), "{y}", fixed = TRUE)[[1L]]
      if (endsWith(v("label"), "{y}")) parts <- c(parts, "")
      lab <- if (length(parts) > 1L) {
        sprintf("paste0(%s)", paste(q(parts), collapse = sprintf(", %s, ", yc)))
      } else q(v("label"))
      facet <- !is.null(.pv(plot, "facet_by"))
      res <- list(code = c(lbl("reference line labels"),
        # (with panels (facet_by), a layer of its own data: annotate()'s
        # vectors no longer fit the rows it repeats in every panel; the label
        # is inside each panel, at the left, just above its line)
        if (!facet) {
          sprintf("p <- p + annotate(\"text\", x = Inf, y = %s, label = %s, hjust = -0.3, size = %s)",
                  yc, lab, num("size"))
        } else {
          sprintf(paste0("p <- p + geom_text(data = data.frame(y = %s, label = %s), ",
                         "aes(x = -Inf, y = y, label = label), hjust = -0.1, vjust = -0.5, size = %s, ",
                         "inherit.aes = FALSE)"),
                  yc, lab, num("size"))
        }))
      if (!facet) {
        # room right of the panel, after the theme (which would reset it)
        res$after <- "p <- p + theme(plot.margin = margin(5.5, 50, 5.5, 5.5))   # room for the labels"
        res$clip_off <- TRUE
      }
      res
    },
    risk_table = {
      fit <- v("fit")
      by <- plot$colour_by
      if (identical(v("method"), "add_risktable")) {
        # ggsurvfit's own risk table, on the chain, at the x axis's breaks
        return(list(risktable = TRUE, code = c(lbl("number at risk (add_risktable)"),
          sprintf("p <- p + add_risktable(times = x_breaks, risktable_stats = \"n.risk\", size = %s)",
                  num("size")))))
      }
      # a plot of its own below the curves: the counts from the fit at the
      # x axis's breaks (data), drawn on the same x scale (plot)
      list(panel = list(name = "p_risk", height = as.numeric(v("height"))), libs = "patchwork",
        data = c("# the number at risk at the x axis's breaks, from the fit",
          sprintf("sr <- summary(%s, times = x_breaks, extend = TRUE)", fit),
          paste0("risk <- data.frame(\n",
                 "  time   = sr$time,\n",
                 if (is.null(by)) "  strata = \"All\",\n"
                 else "  strata = sub(\"^[^=]*=\", \"\", as.character(sr$strata)),\n",
                 "  n_risk = sr$n.risk\n) |>\n",
                 if (is.null(by)) "  mutate(strata = factor(strata))"
                 else sprintf("  mutate(strata = factor(strata, levels = rev(levels(factor(df$%s)))))", by)),
          ""),
        chain = .fig_chain("p_risk", list(
            "ggplot(risk, aes(x = time, y = strata, label = n_risk, colour = strata))",
            sprintf("geom_text(size = %s)", num("size")),
            'scale_colour_manual(values = pal, guide = "none")',
            "scale_x_continuous(breaks = x_breaks, expand = expansion(mult = c(0.02, 0.02)))",
            'coord_cartesian(xlim = range(x_breaks), clip = "off")',
            sprintf("labs(title = %s, x = NULL, y = NULL)", q(v("title"))),
            sprintf("theme_void(base_size = %s)", .pv(plot, "base_size")),
            paste0("theme(\n",
                   "  plot.title          = element_text(hjust = 0, size = rel(0.9)),\n",
                   "  plot.title.position = \"plot\",\n",
                   "  axis.text.y         = element_text(hjust = 1, margin = margin(r = 5))\n)"))))
    },
    # its text in the data part, under a name the plot uses (a reviewer
    # traces the numbers a figure prints there, and prints them)
    ard_number = list(
      pre = paste(sprintf(".ARDLABEL%d.", i), "<-",
                  .lay_fill(.expr_cl(str2lang(.ard_label_code(l))),
                            lead = 14L)),
      code = c(lbl("a number from the ARD"),
      sprintf("p <- p + annotate(
  \"text\", x = %s, y = %s, hjust = %s, vjust = %s, size = %s,
  label = %s
)",
              .num_or_q(v("x")), .num_or_q(v("y")), num("hjust"), num("vjust"), num("size"),
              sprintf(".ARDLABEL%d.", i)))),
    n_table = list(panel = list(name = paste0("p_n", i), height = as.numeric(v("height"))), libs = "patchwork",
      chain = .fig_chain(paste0("p_n", i), list(
          sprintf("ggplot(%s, aes(x = %s, y = factor(%s, levels = rev(names(pal))), label = %s, colour = %s))",
                  v("data"), v("x"), v("group"), v("label"), v("group")),
          "geom_text(size = 3)",
          'scale_colour_manual(values = pal, guide = "none")',
          sprintf("labs(title = %s, x = NULL, y = NULL)", q(v("title"))),
          sprintf("theme_void(base_size = %s)", .pv(plot, "base_size")),
          "theme(axis.text.y = element_text(hjust = 1, margin = margin(r = 5)), plot.title = element_text(size = rel(0.9)))"))),
    text_column = {
      cols <- .text_columns(v("columns"))
      nc <- length(cols)
      list(panel = list(name = paste0("p_txt", i), width = as.numeric(v("width")), side = "right"),
           libs = "patchwork",
           chain = .fig_chain(paste0("p_txt", i), c(
             list(sprintf("ggplot(%s, aes(y = %s))", v("data"), v("y"))),
             lapply(seq_len(nc), function(j)
               sprintf("geom_text(aes(x = %d, label = %s), size = %s)", j - 1L, cols[[j]], num("size"))),
             list(
               sprintf("scale_x_continuous(limits = c(-0.4, %s), breaks = c(%s), labels = c(%s), position = \"top\")",
                       format(nc - 1 + 0.6), paste(seq_len(nc) - 1L, collapse = ", "),
                       paste(q(names(cols)), collapse = ", ")),
               sprintf("scale_y_continuous(breaks = %s$%s, expand = expansion(add = 0.6))", v("data"), v("y")),
               sprintf("theme_void(base_size = %s)", .pv(plot, "base_size")),
               "theme(axis.text.x.top = element_text(face = \"bold\"))"))))
    },
    geom = {
      a <- .named(v("aes"))
      pr <- .named(v("params"))
      list(code = c(lbl(v("geom")), paste0("p <- p + ", term(v("geom"),
        kv("data", v("data")),
        if (length(a)) sprintf("aes(%s)", paste(names(a), "=", a, collapse = ", ")),
        if (length(pr)) paste(names(pr), "=", pr, collapse = ", ")))),
        libs = if (grepl("::", v("geom"), fixed = TRUE)) character() else NULL)
    },
    layer_code = list(code = c(lbl(l$label %||% "R code"), .fig_own_layer_code(l$code))),
    call = {
      res <- .fig_call_code(l, target = "p", plus = !isTRUE(l$base))
      out <- list(libs = res$libs)
      if (length(res$pkgs)) out$package <- res$pkgs
      if (isTRUE(l$base)) out$base <- res$line else out$code <- c(lbl(paste0("call: ", l$fn)), res$line)
      out
    },
    {
      g <- .fig_pieces()[[k]]$geom
      if (is.null(g)) stop("Unknown layer: ", k, call. = FALSE)
      .fig_geom_code(l, k, g, lbl(.fig_pieces()[[k]]$label))
    })
}

# A chain of ggplot terms: `target <- first +` then each term on its line;
# `append`: `target <- target +` then the terms
.fig_chain <- function(target, terms, append = FALSE) {
  terms <- unlist(terms[!vapply(terms, is.null, logical(1))])
  if (!length(terms)) return(character())
  # a term on one line too long for 80 (with its indent and " +"): laid out
  # an argument a line, as the programs' other calls are
  terms <- vapply(terms, function(t) {
    if (grepl("\n", t, fixed = TRUE) || nchar(t) <= 75L) return(t)
    cl <- .step_cl(t)
    # (measured from the term's own start: the chain indents its lines)
    if (inherits(cl, "tfl_cl")) .lay_fill(cl, lead = 0L, width = 76L) else t
  }, "", USE.NAMES = FALSE)
  ind <- function(t) paste(indent(t), collapse = "\n")
  if (append) {
    return(paste0(target, " <- ", target, " +\n",
                  paste(vapply(terms, ind, ""), collapse = " +\n")))
  }
  first <- strsplit(terms[[1L]], "\n", fixed = TRUE)[[1L]]
  head <- paste(c(paste0(target, " <- ", first[1L]),
                  if (length(first) > 1L) indent(first[-1L])), collapse = "\n")
  if (length(terms) == 1L) return(head)
  paste0(head, " +\n", paste(vapply(terms[-1L], ind, ""), collapse = " +\n"))
}

# A layer's or call's code lines (`p <- p + term`, a `# ---- layer` title)
# as terms of the chain; a trailing comment goes on its own line above
.fig_terms <- function(code) {
  code <- code[!grepl("^# ---- ", code)]
  lapply(code, function(x) {
    x <- sub("^p <- p \\+ ", "", x)
    m <- regmatches(x, regexpr("   # [^\n]*$", x))
    if (length(m)) x <- paste0(trimws(m), "\n", sub("   # [^\n]*$", "", x))
    x
  })
}

# A report's own layer code (`layer_code`) as the program writes it: a
# statement on `p` -- one expression as it is, else in a scope of its own
# that leaves `p` (.code_piece())
.fig_own_layer_code <- function(code) {
  .code_piece(paste(as.character(code), collapse = "\n"), "p", "name")
}

# a script's lines, one an element, no two blank lines in a row
.code_lines <- function(code) {
  code <- unlist(strsplit(paste(code, collapse = "\n"), "\n", fixed = TRUE))
  code[!(code == "" & c(FALSE, utils::head(code, -1L) == ""))]
}

#' The name of a figure's data in its program
#'
#' A figure's data steps make one data frame that its items draw from.  In
#' the program it is named `<dataset>_sub` (`adtte_sub`, `adsl_sub`), as
#' the ARD programs name the analysis data made in the data step.  Code of
#' its own (a `code` step, a `layer_code` item) says `df` and is written
#' with the name too.  Steps that read no dataset (or an analysis data by
#' its name) keep `df`, and so do steps whose code has the name already.
#'
#' @param design A list whose `data` is the figure's data steps.
#' @return The name, or `NULL` when the program calls it `df`.
#' @keywords internal
#' @noRd
tfl_fig_data_name <- function(design) {
  st <- design$data %||% list()
  hit <- Filter(function(x) identical(x$step, "read"), st)
  # a read by the name of an analysis data (`data`) has no dataset: `df` stays
  if (length(hit) && !is.null(hit[[1L]][["data"]])) return(NULL)
  ds <- if (length(hit)) .fv(hit[[1L]], "dataset", "read")
  if (is.null(ds)) return(NULL)
  make.names(gsub("[^a-z0-9]+", "_", tolower(paste(ds, "sub", sep = "_"))))
}

# The plot part's names: a palette no term uses goes (with its comment);
# the panels are named for what they are -- p_text, p_n (one of a kind; two:
# p_text_1, p_text_2), not after their layer's position (p_txt4).
.fig_tidy_names <- function(code) {
  lines <- unlist(strsplit(paste(code, collapse = "\n"), "\n", fixed = TRUE))
  def <- grep("^pal <- ", lines)
  uses <- grepl("(^|[^A-Za-z0-9._])pal([^A-Za-z0-9._]|$)", lines)
  if (length(def) == 1L && sum(uses) == 1L) {
    drop <- def
    if (def > 1L && grepl("^# the .* palette", lines[def - 1L])) drop <- c(def - 1L, def)
    lines <- lines[-drop]
  }
  for (pre in c("p_txt", "p_n")) {
    nm <- unique(regmatches(lines, regexpr(paste0(pre, "[0-9]+"), lines)))
    nm <- nm[nzchar(nm)]
    if (!length(nm)) next
    to <- if (pre == "p_txt") "p_text" else "p_n"
    new <- if (length(nm) == 1L) to else paste0(to, "_", seq_along(nm))
    for (j in seq_along(nm)) {
      lines <- gsub(paste0("(^|[^A-Za-z0-9._])", nm[j], "($|[^A-Za-z0-9._])"),
                    paste0("\\1", new[j], "\\2"), lines)
    }
  }
  lines
}

# `df` renamed `to` in the code: the name itself wherever the code uses it
# (df, df$X, data = df), not an argument called df nor text that says it
.fig_rename_df <- function(code, to) {
  if (is.null(to)) return(code)
  txt <- paste(code, collapse = "\n")
  pd <- tryCatch(utils::getParseData(parse(text = txt, keep.source = TRUE)),
                 error = function(e) NULL)
  if (is.null(pd)) return(code)
  # a name the code has already: keep df
  if (to %in% pd$text[pd$token %in% c("SYMBOL", "SYMBOL_FUNCTION_CALL")]) return(code)
  hit <- pd[pd$token == "SYMBOL" & pd$text == "df", c("line1", "col1", "col2")]
  if (!nrow(hit)) return(code)
  lines <- strsplit(txt, "\n", fixed = TRUE)[[1L]]
  hit <- hit[order(hit$line1, -hit$col1), ]
  for (i in seq_len(nrow(hit))) {
    l <- hit$line1[i]
    lines[l] <- paste0(substr(lines[l], 1L, hit$col1[i] - 1L), to,
                       substring(lines[l], hit$col2[i] + 1L))
  }
  lines
}

# the script, with what it needs as attributes
.fig_code_out <- function(code, reads, libs, needs, ard = FALSE, data = NULL) {
  code <- .drop_attached_ns(.code_lines(code))
  # (a script made with the setup starts at its first section)
  while (length(code) && identical(code[[1L]], "")) code <- code[-1L]
  structure(code, class = "tfl_code", reads = unique(reads),
            libs = unique(libs), needs = unique(needs), ard = isTRUE(ard),
            data = unique(data))
}

# ---- templates --------------------------------------------------------------

.fig_templates <- function() {
  t <- function(template, kind, label, parts = TRUE) data.frame(
    template = template, kind = kind, label = label, parts = parts, stringsAsFactors = FALSE)
  cat <- tfl_fig_catalog()
  tp <- rbind(
    t("km_risk_table", "km", "KM curves + number at risk"),
    t("km_simple", "km", "KM curves"),
    t("km_ci", "km", "KM curves + confidence bands + number at risk"),
    t("km_single_arm", "km", "One KM curve + number at risk"),
    t("waterfall_response", "waterfall", "Waterfall, bars by best response"),
    t("waterfall_plain", "waterfall", "Waterfall"),
    t("swimmer_bar", "swimmer", "Swimmer: bars + ongoing arrows"),
    t("swimmer_response", "swimmer", "Swimmer: bars by best response + ongoing arrows"),
    t("swimmer_assessment", "swimmer", "Swimmer: bars by best response + response at each assessment"),
    t("swimmer_full", "swimmer", "Swimmer: bars, assessments, event markers, ongoing arrows"),
    t("individual_spider", "individual", "Spider: % change in tumour size per subject, by best response"),
    t("bar_rate_ci", "bar", "Response rate by group with 95% CI"),
    t("bar_stacked", "bar", "100% stacked bars of a category by group"),
    t("bar_dodged", "bar", "Percent per category, groups side by side"),
    t("mean_se", "mean", "Mean +/- SE by visit"),
    t("mean_sd", "mean", "Mean +/- SD by visit"),
    t("mean_ci", "mean", "Mean (95% CI) by visit"),
    t("mean_se_n", "mean", "Mean +/- SE by visit + n"),
    t("individual_spaghetti", "individual", "Spaghetti: one line per subject + group means"),
    t("box_by_visit", "box", "Box plots by visit and group + mean marker"),
    t("box_by_group", "box", "Box plot per group at one visit + points + mean marker"),
    t("box_change", "box", "Box plots of change from baseline by visit + zero line"),
    t("scatter_shift", "scatter", "Baseline vs post-baseline at one visit + identity line"),
    t("scatter_xy", "scatter", "Two variables with a linear fit per group"),
    t("pk_mean", "pk", "PK: mean +/- SD concentration by nominal time"),
    t("pk_mean_log", "pk", "PK: mean +/- SD concentration, log axis"),
    t("pk_individual", "pk", "PK: individual profiles, log axis, one panel per group"),
    t("forest_hr", "forest", "Forest: hazard ratio by subgroup, from the figure's own ARD"))
  # each template's clinical category and the data it reads, from the
  # catalog row of its type and style (one axis for both)
  style <- substring(tp$template, nchar(tp$kind) + 2L)
  at <- match(paste(tp$kind, style), paste(cat$type, cat$style))
  tp$category <- cat$category[at]
  tp$data <- cat$data[at]
  tp
}

# The figure designer's templates (presets) by name: `template`, `kind`,
# `label`, `parts`, `category`, `data`.  The designer is gone; a report
# that names one is an old form (.fig_preset_named())
tfl_fig_templates <- function() .fig_templates()

# A text_column's columns: "N = n_obs | Hazard ratio (95% CI) = txt" as a
# character vector of variables named by their headings
.text_columns <- function(x) {
  parts <- trimws(strsplit(x %||% "", "|", fixed = TRUE)[[1L]])
  parts <- parts[nzchar(parts)]
  if (!length(parts)) stop("text_column: `columns` is required (Heading = variable | ...).", call. = FALSE)
  at <- regexpr("=[^=]*$", parts)
  heading <- ifelse(at > 0, trimws(substr(parts, 1L, at - 1L)), parts)
  var <- ifelse(at > 0, trimws(substring(parts, at + 1L)), parts)
  stats::setNames(var, heading)
}

# The common ADaM subgroup variables' labels: a forest's headings read them
# unless the report gives its own (`subgroup_labels`)
.forest_labels <- c(SEX = "Sex", AGEGR1 = "Age group", AGEGR2 = "Age group", RACE = "Race",
                    ETHNIC = "Ethnicity", REGION1 = "Region", COUNTRY = "Country", ECOGBL = "ECOG")

# The subgroups' labels, a named character vector of those that differ from
# the variable's name: the given (a named vector or list) over the common ones
.forest_sub_labels <- function(subgroups, given = NULL) {
  lab <- .forest_labels[intersect(names(.forest_labels), subgroups)]
  given <- unlist(given)
  if (length(given)) {
    if (is.null(names(given)) || !all(nzchar(names(given)))) {
      stop("`subgroup_labels` is named by the subgroup variable: c(SEX = \"Sex\").", call. = FALSE)
    }
    lab[intersect(names(given), subgroups)] <- as.character(given[intersect(names(given), subgroups)])
  }
  lab[!is.na(lab) & lab != names(lab)]
}

# ---- a figure script's theme and legend terms, and its print method ----

# Theme terms of a preset (shared with the engine).
pp_theme_lines <- function(theme = "boxed", base_size = NULL, opt = NULL) {
  # sizes and line widths come from the figure style standard (tfl_fig_style()),
  # or from `opt(key)` -- a plot's own options -- when the caller has them
  if (is.null(opt)) {
    d <- pp_default_options()
    opt <- function(k) d[[k]]
  }
  o <- opt
  bs <- base_size %||% o("base_size")
  text_sizes <- paste0(
    "  axis.title        = element_text(size = ", o("axis_title_size"), "),
",
    "  axis.text         = element_text(size = ", o("axis_text_size"), "),
",
    "  legend.text       = element_text(size = ", o("legend_text_size"), "),
",
    "  legend.key.size   = unit(", o("legend_key_size"), ", \"lines\"),
")
  switch(theme,
    boxed = c(
      sprintf("theme_minimal(base_size = %s)", bs),
      paste0("theme(
", text_sizes,
             "  panel.border      = element_rect(colour = \"black\", fill = NA, linewidth = ", o("panel_border_width"), "),
",
             "  panel.grid        = element_blank(),
",
             "  axis.ticks        = element_line(linewidth = ", o("tick_width"), "),
",
             "  axis.ticks.length = unit(", o("tick_length"), ", \"mm\")
)")
    ),
    L_axis = c(
      sprintf("theme_minimal(base_size = %s)", bs),
      paste0("theme(
", text_sizes,
             "  panel.grid = element_blank(),
",
             "  axis.line  = element_line(colour = \"black\", linewidth = ", o("axis_line_width"), "),
",
             "  axis.ticks = element_line(linewidth = ", o("axis_line_width"), ")
)")
    ),
    minimal = sprintf("theme_minimal(base_size = %s)", bs),
    classic = sprintf("theme_classic(base_size = %s)", bs),
    stop("Unknown theme: ", theme, call. = FALSE)
  )
}

#' Code object of a figure script
#' @param x A `tfl_code` object: the code of a figure script, a character
#'   vector.  Its elements are printed with a blank line between them.
#' @param ... Unused.
#' @return `x`, invisibly (the script is printed).
#' @export
print.tfl_code <- function(x, ...) {
  cat(x, sep = "\n\n")
  invisible(x)
}

pp_prep_adam <- function(adam) if (is.null(adam)) NULL else tfl_read_adam(adam)
