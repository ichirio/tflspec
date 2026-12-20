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
# A template (tfl_fig_template()) fills the parts at once for a kind of
# figure (KM with the number at risk, mean over time, waterfall ...), after
# which each piece is edited on its own.  tfl_fig_parts() describes every
# piece and its fields; tfl_fig_design_code() writes the script.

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
#' setup: tflplanner writes them from its company standards): AVAL from
#' its unit, AVALU, by the study helper `tte_time()` (which reads them),
#' another time in days (`TRTDURD / days_per_week`).  These are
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
        .ff("conf_type", "choice", "Confidence interval", .km_conf_type_default() %||% "log",
            c("log", "log-log", "plain"),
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

#' The objects a figure's data steps read and make
#'
#' Each data step of a design, in order, with the object it reads (`in`)
#' and the one it leaves (`out`): `df` after a read (`df2`, `df3` ... after
#' the next ones), the object of a named step (a KM fit, summary statistics,
#' any function's result), or what the step's own `in` and `out` say.  A
#' GUI offers the objects made before a step as its `in`, and those of the
#' whole design to the layers.
#'
#' @param design A `tfl_fig_design`.
#' @return A data frame, one row a step: `step`, `in`, `out` (`NA`: none).
#' @examples
#' d <- tfl_fig_design(data = list(
#'   list(step = "read", dataset = "ADTTE"),
#'   list(step = "filter", expr = "AVAL > 0", out = "df_ev"),
#'   list(step = "survfit", `in` = "df_ev")))
#' tfl_fig_objects(d)
#' @export
tfl_fig_objects <- function(design) {
  io <- .fig_step_io(design$data)
  data.frame(step = vapply(design$data, function(s) s$step %||% "", ""),
             `in` = vapply(io, `[[`, "", "in"),
             out = vapply(io, `[[`, "", "out"),
             check.names = FALSE, stringsAsFactors = FALSE)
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
        help = "The resolution only: pixels = inches x dpi. Its size on the page is step 3's (its own size, fit to the page, or inches); the dpi does not change it."),
    .ff("add", "pieces", "Additional calls (plot.add)", of = "plot_add",
        help = "Any ggplot2/extension call, after the figure's settings and before any panels."))
}

#' The pieces of a figure design
#'
#' Every piece a figure design ([tfl_fig_design()]) is made of -- the data
#' steps (those with a `name` make an object of their own: a fit, summary
#' statistics ...), the figure-wide settings and the layers -- with its
#' fields: what a GUI lists, adds and edits one by one.
#'
#' @return A data frame: `section` (`data`, `plot`, `layers`),
#'   `piece`, `piece_label`, `piece_help`, `field`, `kind` (`dataset`,
#'   `variable`, `variables`, `flag`, `param`, `object` (the data or a
#'   statistic by name), `choice`, `number`, `logical`, `text`, `expr` (R),
#'   `code`, `named` (`name = value | ...`), and of the figure's ARD:
#'   `analysis`, `ard_variable`, `ard_stat`, `ard_stats` (one or several
#'   statistics)), `label`, `default`,
#'   `choices` (`|` between them), `help`, `required`, `of`.
#' @export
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

# ---- the design -------------------------------------------------------------

#' A figure design
#'
#' A figure as three parts (see [tfl_fig_parts()] for every piece):
#'
#' * `data`: one ordered list of steps, each a list with `step` and its
#'   fields.  `read` starts `df`; `join`, `param`, `flag`, `filter`,
#'   `derive`, `time_unit`, `levels`, `rank` change the object above them;
#'   `survfit`, `summary`, `summary_by`, `rate`, `count`, `subset` make an
#'   object of their own, by its `name` (a fit, summary statistics ...),
#'   which the steps after them change; `code` is the user's own code.
#'   Consecutive steps on one object are one pipe in the script;
#' * `plot`: the figure-wide settings (title, axes, colours, theme, legend,
#'   size), plus `add`: a list of `call`s (below) written after the
#'   figure's settings and before any panels -- for `theme()`, `scale_*`,
#'   `coord_*`, `facet_*`, `labs`, `guides` and the like;
#' * `layers`: what is drawn, in order -- each a list with `layer`
#'   (`km_curve`, `km_ci`, `censor_mark`, `risk_table`, `n_table`,
#'   `ref_label`; any layer of the geom catalog -- `line`, `point`,
#'   `errorbar`, `col`, `text`, `hline`, `ribbon`, `boxplot` ... see
#'   [tfl_fig_add_layer()]; `geom` (any function by name), `call` (any
#'   function, by `fn`, `package`, `data`, `aes`, `pos`, `args` -- checked
#'   against its own arguments; see [tfl_r()] for raw R in `aes`/`args`),
#'   `layer_code`) and its fields.
#'
#' [tfl_fig_template()] makes one for a kind of figure; it is kept as one
#' YAML file per figure (`tfl_write_fig_design()` / `tfl_read_fig_design()`)
#' and `tfl_fig_design_code()` writes its script.
#'
#' ```yaml
#' template: km_risk_table
#' data:
#' - {step: read, dataset: ADTTE}
#' - {step: param, value: OS}
#' - {step: flag, variable: FASFL}
#' - {step: time_unit, variable: AVAL, unit: months}
#' - {step: survfit, name: fit, time: AVAL, censor: CNSR, by: TRT01A}
#' plot: {x_label: Time (Months), y_label: Survival Probability, colour_by: TRT01A,
#'   legend: inside, x_min: 0, y_min: 0, y_max: 1, y_by: 0.2}
#' layers:
#' - {layer: km_curve}
#' - {layer: censor_mark, shape: x}
#' - {layer: hline, yintercept: 0.5, linetype: twodash}
#' - {layer: risk_table}
#' ```
#'
#' A composed figure (two figures, each with its own data):
#'
#' ```yaml
#' plot: {width: 10, height: 4.5}
#' plots:
#'   km:   {data: [...], plot: {...}, layers: [...]}
#'   box:  {data: [...], plot: {...}, layers: [...]}
#' compose:
#'   layout: km | box
#'   add:
#'   - {fn: plot_layout, args: {widths: [3, 2]}}
#'   - {fn: plot_annotation, args: {tag_levels: A}}
#'   - {op: "&", fn: theme, args: {legend.position: bottom}}
#' ```
#'
#' @param data,layers Lists of pieces (each a named list).
#' @param stats A design of before 0.0.24.9074 kept its named steps (a
#'   fit, summary statistics ...) apart: they are put after `data`, as one
#'   list (and its `data_code` / `stats_code` steps are `code`).
#' @param plot A named list of the figure-wide settings.
#' @param template The template it was made from (a note).
#' @param plots A composed figure: a named list of figure designs (each
#'   with its own `data`, `plot`, `layers`), put together by patchwork as
#'   `compose` says. The design's own `plot` then holds only its `dpi`
#'   (its size is its report's), and it has no `data` or `layers` of its
#'   own.
#' @param compose With `plots`: `layout`, an expression of the plots' names
#'   with `|` (side by side), `/` (stacked), `+`, `-` and brackets (default:
#'   all side by side); `add`, a list of calls written after it, each with
#'   `op` `"+"` (the default) or `"&"` (every figure) -- `plot_layout`,
#'   `plot_annotation`, `theme` ... A figure with panels below it (the
#'   number at risk, n) or with ggsurvfit's `add_risktable` is kept as one
#'   figure (`wrap_elements()`).
#' @param ggplot2_version The ggplot2 the script is written for, `"3.5"` or
#'   `"4.0"` (see [tfl_fig_compat()]); `NULL`: the design's
#'   `ggplot2_version`, else the option `tflspec.ggplot2_version`, else the
#'   installed ggplot2's. Set (anywhere but the installed version), the
#'   script's header says `# Written for ggplot2 X`.
#' @param design A `tfl_fig_design`.
#' @param path A `.yml` file.
#' @param plot_id The figure's ID: the PNG's name.
#' @return `tfl_fig_design()` and `tfl_read_fig_design()`: a
#'   `tfl_fig_design`; `tfl_write_fig_design()`: `path`, invisibly;
#'   `tfl_fig_design_code()`: the script (a `tfl_code`).
#' @export
tfl_fig_design <- function(data = list(), stats = list(), plot = list(),
                           layers = list(), template = NULL, ggplot2_version = NULL,
                           plots = NULL, compose = NULL) {
  clean <- function(x) lapply(x, function(p) as.list(p)[!vapply(p, is.null, logical(1))])
  # one list: the named steps of an older design after its data steps,
  # and its data_code / stats_code steps as `code`
  steps <- lapply(c(clean(data), clean(stats)), function(p) {
    if (identical(p$step, "data_code") || identical(p$step, "stats_code")) p$step <- "code"
    p
  })
  structure(list(template = template, data = steps,
                 plot = as.list(plot)[!vapply(plot, is.null, logical(1))],
                 layers = clean(layers),
                 ggplot2_version = if (!is.null(ggplot2_version)) .fig_norm_version(ggplot2_version),
                 plots = if (length(plots)) lapply(plots, .fig_as_design),
                 compose = if (length(compose)) as.list(compose)),
            class = "tfl_fig_design")
}

#' @export
print.tfl_fig_design <- function(x, ...) {
  cat(yaml::as.yaml(.fig_design_list(x)))
  invisible(x)
}

.fig_design_list <- function(design) {
  x <- unclass(design)
  # (a figure of items keeps its `content`: tfl_sheets_from_yaml()'s design list)
  x <- x[intersect(c("template", "ggplot2_version", "data", "plot", "layers",
                     "plots", "compose", "content"), names(x))]
  if (length(x$plots)) x$plots <- lapply(x$plots, .fig_design_list)
  x[!vapply(x, function(v) is.null(v) || !length(v), logical(1))]
}

#' @rdname tfl_fig_design
#' @export
tfl_write_fig_design <- function(design, path) {
  x <- .fig_design_list(design)
  # (a figure's items, and a plot's `!unset` -- axis_title_width: no wrap:
  # their `!r` and `!unset` written as tags)
  txt <- if (length(x$content) || .fig_has_unset(x)) {
    yaml::as.yaml(x, indent.mapping.sequence = TRUE, handlers = .yaml_out_handlers())
  } else {
    yaml::as.yaml(x)
  }
  writeLines(enc2utf8(txt), path, useBytes = TRUE)
  invisible(path)
}

#' @rdname tfl_fig_design
#' @export
tfl_read_fig_design <- function(path) {
  x <- .yaml_read(path, handlers = list(r = tfl_r, unset = function(x) tfl_unset()))
  # (a design file is read in the study it is in, when it is in one)
  .fig_design_from_list(x, .study_dir_of_file(path))
}

# Whether a design list holds an `!unset` anywhere (its plot's, a panel's)
.fig_has_unset <- function(x) {
  if (inherits(x, "tfl_unset")) return(TRUE)
  is.list(x) && !inherits(x, c("tfl_r", "tfl_call", "tfl_item")) &&
    any(vapply(x, .fig_has_unset, NA))
}

.fig_design_from_list <- function(x, study_dir = NULL) {
  # a design of type / style / args (tflspec 0.0.12): one whole-figure layer
  if (!is.null(x$type)) {
    return(tfl_fig_design(layers = list(list(
      layer = "figure", type = x$type, style = x$style, args = x$args %||% list()))))
  }
  # (a template SPEC map that is its kind's style, `<series>/style_figure`,
  # is no design template: the design is its own, .fig_design_of_output())
  if (is.list(x$template) && .tpl_is_style_name(x$template$name, study_dir)) x$template <- NULL
  # its size (before 0.0.24.9102 the design's): its report's now
  if (!is.null(x$plot)) x$plot[c("width", "height", "units")] <- NULL
  tfl_fig_design(x$data %||% list(), x$stats %||% list(), x$plot %||% list(),
                 x$layers %||% list(), x$template, x$ggplot2_version,
                 x$plots, x$compose)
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
# The width a figure's axis titles wrap at: its `axis_title_width`, else the
# figure style standard's (.fs_title_width()); NULL (no wrap) when the
# figure says `!unset`
.fig_title_width <- function(plot) {
  if (inherits(plot[["axis_title_width"]], "tfl_unset")) return(NULL)
  .pv(plot, "axis_title_width") %||% .fs_title_width()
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
          add(paste0(if (!is.null(lab)) paste0("# ", lab, "\n  "), sprintf("filter(%s)", v("expr"))))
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
        out <- c(out, if (!is.null(s$label)) paste("#", s$label), .code_piece(txt, keep, "name"), "")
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
  c(if (!is.null(label)) paste("#", label),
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
    same <- ad$data_id[ad$data_id %in% made_ids & toupper(ad$from) %in% toupper(ds) &
                         ad$population_id %in% pop & na(ad$subjects_in) & na(ad$where) &
                         na(ad$code) & na(ad$join) & na(ad$levels)]
    plain <- is.na(pops$where[k]) && is.na(pops$derive[k] %||% NA)
    obj <- if (length(same)) same[1L] else if (plain) .r_name(ds) else NA_character_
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
  steps <- c(output$data$steps %||% list(),
             unlist(lapply(output$plots %||% list(), function(p) p$data), recursive = FALSE))
  unique(toupper(unlist(lapply(steps, function(s) {
    if (is.list(s) && identical(s$step, "read") && is.null(.fig_read_data(s))) s$dataset
  }))))
}

# A figure report's subjects in a session (tfl_content_code(),
# tfl_content_run()): .fig_output_subjects(), for a figure that reads a
# dataset (as the program makes them: .rp_fig_design_plot()); NULL for one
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
        ct <- v("conf_type")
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

# the statistics an ard_number prints (its own, and those its label names)
.ard_label_stats <- function(l) {
  unique(c(.fv(l, "stat", "ard_number"), .ard_label_parts(l)$stats))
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

.fig_layer_code <- function(l, i, plot, ggplot2_version = NULL) {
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
      res <- .fig_call_code(l, target = "p", plus = !isTRUE(l$base), ggplot2_version = ggplot2_version)
      out <- list(libs = res$libs, guard = res$guard, features = res$features)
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

.fig_axis_code <- function(plot, has_risk, fit, clip = FALSE) {
  n <- function(f) { x <- .pv(plot, f); if (is.null(x)) NULL else as.numeric(x) }
  x_min <- n("x_min"); x_max <- n("x_max"); x_by <- n("x_by")
  y_min <- n("y_min"); y_max <- n("y_max"); y_by <- n("y_by")
  pre <- character()
  terms <- list()
  x_breaks <- FALSE
  if (!is.null(x_max) && !is.null(x_by)) {
    pre <- sprintf("x_breaks <- seq(%s, %s, by = %s)", x_min %||% 0, x_max, x_by)
    x_breaks <- TRUE
  } else if (has_risk) {
    pre <- if (!is.null(x_by)) {
      # (to the first break at or after the last time: the curves reach the axis' end)
      sprintf("x_breaks <- seq(%s, %s + ceiling((max(%s$time) - %s) / %s - 1e-8) * %s, by = %s)",
              x_min %||% 0, x_min %||% 0, fit, x_min %||% 0, x_by, x_by, x_by)
    } else sprintf("x_breaks <- pretty(c(%s, %s))", x_min %||% 0,
                   if (!is.null(x_max)) x_max else sprintf("max(%s$time)", fit))
    x_breaks <- TRUE
  }
  if (x_breaks) {
    terms <- c(terms, "scale_x_continuous(breaks = x_breaks, expand = expansion(mult = c(0.02, 0.02)))")
  } else if (!is.null(x_by)) {
    terms <- c(terms, sprintf("scale_x_continuous(breaks = scales::breaks_width(%s))", x_by))
  }
  if (!is.null(y_by) && !is.null(y_min) && !is.null(y_max)) {
    terms <- c(terms, sprintf("scale_y_continuous(breaks = seq(%s, %s, by = %s))", y_min, y_max, y_by))
  } else if (!is.null(y_by)) {
    terms <- c(terms, sprintf("scale_y_continuous(breaks = scales::breaks_width(%s))", y_by))
  }
  xl <- if (x_breaks) "range(x_breaks)" else if (!is.null(x_min) && !is.null(x_max)) sprintf("c(%s, %s)", x_min, x_max)
  yl <- if (!is.null(y_min) && !is.null(y_max)) sprintf("c(%s, %s)", y_min, y_max)
  if (.lgl(.pv(plot, "x_log"))) terms <- c(terms, "scale_x_log10()")
  if (.lgl(.pv(plot, "y_log"))) terms <- c(terms, "scale_y_log10()")
  if (.lgl(.pv(plot, "equal")) && !is.null(xl)) {
    terms <- c(terms, sprintf("coord_equal(xlim = %s, ylim = %s)", xl, yl %||% xl))
  } else if (!is.null(xl) || !is.null(yl) || clip) {
    terms <- c(terms, sprintf("coord_cartesian(%s)", paste(c(
      if (!is.null(xl)) paste("xlim =", xl), if (!is.null(yl)) paste("ylim =", yl),
      if (clip) "clip = \"off\""), collapse = ", ")))
  }
  fb <- .pv(plot, "facet_by")
  if (!is.null(fb)) terms <- c(terms, sprintf("facet_wrap(vars(%s))", fb))
  list(pre = pre, terms = terms)
}

# The arms' shapes and line types of the figure style standard
# (treatment_shapes, treatment_linetypes): used when the standard has them
# and the figure colours by the arms (the treatment palette)
.fig_arm_marks <- function(plot) {
  on <- function(key) {
    v <- .fs_get(key)
    !is.null(plot$colour_by) && identical(.pv(plot, "palette"), "treatment") &&
      length(v) == 1L && !is.na(v) && nzchar(trimws(v))
  }
  c(shape = on("treatment_shapes"), linetype = on("treatment_linetypes"))
}

# The layers that colour by the arms map them to line types (a line, the KM
# curves) and shapes (a point) too, unless they say their own
.fig_arm_layers <- function(layers, by, arm) {
  pieces <- .fig_pieces()
  lapply(layers, function(l) {
    k <- l$layer %||% ""
    if (identical(k, "km_curve")) {
      if (arm[["linetype"]]) l$.linetype_by <- TRUE
      return(l)
    }
    g <- pieces[[k]]$geom
    if (is.null(g) || !identical(l$colour, by)) return(l)
    if (arm[["linetype"]] && "linetype" %in% g$aes && is.null(l$linetype)) l$linetype <- by
    if (arm[["shape"]] && "shape" %in% g$param) l$.shape_by <- by
    l
  })
}

# `setup`: the program sources the study's figure setup
# (tfl_fig_setup_code()), whose tfl_colours() gives the palette (and
# tfl_shapes() / tfl_linetypes() the arms' shapes and line types, `arm`)
.fig_palette_code <- function(plot, setup = FALSE, arm = c(shape = FALSE, linetype = FALSE)) {
  out <- .fig_palette_base(plot, setup, arm)
  own <- .fig_own_colours(plot)
  if (is.null(own) || is.null(plot$colour_by)) return(out)
  # the figure's own colours over the palette's (one assignment: the
  # figure's content items read `pal` as its expression)
  i <- max(grep("^pal <- ", out))
  out[i] <- sprintf("pal <- replace(%s, %s, %s)", sub("^pal <- ", "", out[i]),
                    vec_code(names(own)), vec_code(unname(own)))
  out
}

# A figure's own colours (`plot.colours`): a mapping value -> colour, a
# named vector, or a text "CR = darkgreen, PD = #D62728"; NULL when none
.fig_own_colours <- function(plot) {
  x <- plot$colours
  if (is.null(x) || !length(x) || (length(x) == 1L && (is.na(x) || identical(x, "")))) return(NULL)
  if (is.list(x)) x <- unlist(x)
  if (is.null(names(x))) {
    # split at the commas between pairs, not those inside a call's brackets
    # (X = rgb(1,0,0))
    parts <- trimws(strsplit(paste(x, collapse = ","), ",(?![^()]*\\))", perl = TRUE)[[1L]])
    kv <- strsplit(parts[nzchar(parts)], "=", fixed = TRUE)
    if (!all(lengths(kv) == 2L)) {
      stop("plot.colours: value = colour pairs, e.g. CR = darkgreen, PD = #D62728.", call. = FALSE)
    }
    x <- stats::setNames(trimws(vapply(kv, `[[`, "", 2L)), trimws(vapply(kv, `[[`, "", 1L)))
  }
  call_like <- grepl("(", x, fixed = TRUE)
  if (any(call_like)) {
    stop(sprintf(paste0("plot.colours: %s is a call, not a colour R reads: ",
                        "give a colour name or a hex code (#D62728)."),
                 paste0("`", x[call_like][1L], "`")), call. = FALSE)
  }
  stats::setNames(as.character(x), names(x))
}

.fig_palette_base <- function(plot, setup = FALSE, arm = c(shape = FALSE, linetype = FALSE)) {
  pname <- .pv(plot, "palette")
  pal <- tfl_fig_palettes()[[pname]]
  if (is.null(pal)) stop("Unknown palette: ", pname, call. = FALSE)
  by <- plot$colour_by
  if (!is.null(names(pal))) {
    return(c(sprintf("# the %s palette: a colour for each value", pname),
             if (setup) sprintf("pal <- tfl_colours(%s)", q(pname))
             else sprintf("pal <- %s", vec_code(pal))))
  }
  if (is.null(by)) {
    return(if (setup) sprintf("pal <- c(All = tfl_colours(%s)[[1]])", q(pname))
           else sprintf("pal <- c(All = %s)", q(pal[[1]])))
  }
  # its values in their order: a column made a factor by the code lists
  # keeps theirs (factor() drops the levels no record has)
  lv <- sprintf("levels(factor(df$%s))", by)
  marks <- function(key, obj, fn) {
    if (!arm[[sub("treatment_", "", sub("s$", "", key))]]) return(NULL)
    v <- trimws(strsplit(.fs_get(key), ",", fixed = TRUE)[[1L]])
    if (setup) return(sprintf("%s <- %s(%s)", obj, fn, lv))
    code <- if (key == "treatment_shapes") sprintf("c(%s)", paste(v, collapse = ", ")) else vec_code(v)
    sprintf("%s <- setNames(rep_len(%s, length(lv)), lv)", obj, code)
  }
  c(sprintf("# the %s palette, a colour for each %s", pname, by),
    if (setup) sprintf("pal <- tfl_colours(%s, %s)", q(pname), lv) else c(
      sprintf("lv <- %s", lv),
      sprintf("pal <- setNames(rep_len(%s, length(lv)), lv)", vec_code(unname(pal)))),
    marks("treatment_linetypes", "lty", "tfl_linetypes"),
    marks("treatment_shapes", "shp", "tfl_shapes"))
}

# The figure's theme: with the study's setup, its theme_tfl() -- a change
# of the company standard reaches the figure -- when that is the same theme
# (boxed or L_axis, the standard's base size); else the theme's terms
.fig_theme_code <- function(plot, setup = FALSE) {
  th <- .pv(plot, "theme")
  bs <- .pv(plot, "base_size")
  if (setup && th %in% c("boxed", "L_axis") &&
      (is.null(bs) || identical(as.numeric(bs), as.numeric(pp_default_options()$base_size)))) {
    return(sprintf("theme_tfl(theme = %s)", q(th)))
  }
  pp_theme_lines(th, bs)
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

# The figure's chain into `name`: the first layer, the layers, then the
# items after them.  The user's own layer code (`layer_code`) is a
# statement on `p`: around it the chain is `p`, and `name <- p` closes it.
.fig_chain_lines <- function(name, first, items) {
  stmt <- vapply(items, function(it) !is.null(it$stmt), logical(1))
  tgt <- if (any(stmt)) "p" else name
  out <- character()
  acc <- list(first)
  started <- FALSE
  emit <- function() {
    if (length(acc)) {
      out <<- c(out, .fig_chain(tgt, acc, append = started))
      acc <<- list()
      started <<- TRUE
    }
  }
  for (it in items) {
    if (!is.null(it$stmt)) {
      emit()
      out <- c(out, paste("#", it$label %||% "the layer's own code"), it$stmt)
    } else {
      acc <- c(acc, it$term)
    }
  }
  emit()
  if (any(stmt)) out <- c(out, sprintf("%s <- p", name))
  out
}

# One figure's code, in parts: what to library(), the guard, the data
# section (the steps, the axis breaks, a panel's data), the plot section
# (the palette, the chain into `name`, the panels under it); `patch`: the
# figure is itself a patchwork (panels below it); `risktable`: a
# ggsurvfit with add_risktable (a patchwork once built).  The design's
# attribute `subjects` (a report program's, .fig_subjects_part()): its
# reads are the records of the report's subjects.
.fig_design_body <- function(design, gg, setup = FALSE, name = "fig",
                             levels = NULL, codelists_head = TRUE,
                             order = TRUE) {
  plot <- design$plot
  d <- .fig_steps_code(design$data, levels, order = order, subjects = attr(design, "subjects"))
  head <- if (length(levels) && codelists_head) .codelists_head(levels)
  layers <- design$layers
  # the arms' shapes and line types, when the standard has them
  arm <- .fig_arm_marks(plot)
  if (any(arm)) layers <- .fig_arm_layers(layers, plot$colour_by, arm)
  kinds <- vapply(layers, function(l) l$layer %||% "", "")
  fit_of <- function() {
    r <- layers[kinds == "risk_table"]
    if (length(r)) .fv(r[[1L]], "fit", "risk_table") else "fit"
  }
  lc <- lapply(seq_along(layers), function(i) .fig_layer_code(layers[[i]], i, plot, gg$version))
  # the ARD numbers' texts: ard_label_1, ard_label_2 ... in the plot's order
  k <- 0L
  for (i in seq_along(lc)) {
    if (is.null(lc[[i]]$pre)) next
    k <- k + 1L
    mark <- sprintf(".ARDLABEL%d.", i)
    lc[[i]]$pre <- gsub(mark, paste0("ard_label_", k), lc[[i]]$pre, fixed = TRUE)
    lc[[i]]$code <- gsub(mark, paste0("ard_label_", k), lc[[i]]$code, fixed = TRUE)
  }
  ard_pre <- unlist(lapply(lc, `[[`, "pre"))
  clip <- any(vapply(lc, function(x) isTRUE(x$clip_off), logical(1)))
  ax <- .fig_axis_code(plot, any(kinds == "risk_table"), fit_of(), clip)
  # the chain starts from the layer that is the plot itself (ggsurvfit(), a
  # call with base: true) wherever it is -- a report's own layer_code may
  # come before a template's layers
  at <- which(vapply(lc, function(x) !is.null(x$base), NA))[1L]
  first <- if (!is.na(at)) sub("^p <- ", "", lc[[at]]$base) else "ggplot()"
  panels <- Filter(Negate(is.null), lapply(lc, `[[`, "panel"))
  add_res <- .fig_plot_add_code(plot$add %||% list(), gg$version)
  guard_v <- c(unlist(lapply(lc, `[[`, "guard")), add_res$guard)
  features <- c(unlist(lapply(lc, `[[`, "features")), add_res$features)
  guard <- .fig_guard_code(guard_v, features)
  libs <- unique(c("dplyr", "ggplot2", d$libs, unlist(lapply(lc, `[[`, "libs")), add_res$libs))
  # a catalog layer of another package is called as pkg::fn; it must be there
  needs <- setdiff(unique(c(unlist(lapply(lc, `[[`, "package")), add_res$pkgs)), "ggplot2")
  if (any(kinds %in% c("km_curve", "km_ci", "censor_mark"))) libs <- unique(c(libs, "ggsurvfit"))
  uses_pd <- any(vapply(layers, function(l) .lgl(l$dodge), logical(1)))
  # (an axis title written empty is no title: NULL, not the variable's
  # name; one longer than the figure's axis_title_width is written wrapped,
  # .fig_wrap_title())
  tw <- .fig_title_width(plot)
  lab <- function(f) {
    if (f != "title" && identical(plot[[f]], "")) return("NULL")
    x <- .pv(plot, f)
    if (!is.null(x) && f != "title") x <- .fig_wrap_title(x, tw)
    if (!is.null(x)) q(x)
  }
  labs_args <- c(if (!is.null(lab("x_label"))) paste("x =", lab("x_label")),
                 if (!is.null(lab("y_label"))) paste("y =", lab("y_label")),
                 if (!is.null(lab("title"))) paste("title =", lab("title")))
  # the palette's scales, for the aesthetics a layer maps
  pieces <- .fig_pieces()
  maps <- function(aes) any(vapply(layers, function(l) {
    g <- pieces[[l$layer %||% ""]]$geom
    if (!is.null(g)) return(aes %in% g$aes && !is.null(l[[aes]]))
    if (identical(l$layer, "geom")) return(aes %in% names(.named(l$aes)))
    identical(l$layer, "n_table") && aes == "colour"
  }, logical(1)))
  # the arms' marks a layer uses: their scales and objects (lty, shp)
  arm <- c(shape = arm[["shape"]] && any(vapply(layers, function(l) !is.null(l$.shape_by), NA)),
           linetype = arm[["linetype"]] && (maps("linetype") || any(kinds == "km_curve")))
  # the legend's text for each value, when the plot says it (legend_labels:
  # R, a vector named by the values): every scale of the values, so that
  # the legends stay one
  ll <- .pv(plot, "legend_labels")
  # (a code list with labels on the colour variable: the data holds the
  # codes, the legend shows the labels -- those of the breaks)
  cb <- plot$colour_by
  cl_lab <- if (is.character(cb) && length(cb) == 1L && !is.null(names(levels[[cb]])))
    .cl_name(cb)
  leg_lab <- function(obj) {
    if (!is.null(ll)) return(sprintf(", labels = %s", as.character(ll)))
    if (!is.null(cl_lab)) sprintf(", labels = %s[names(%s)]", cl_lab, obj) else ""
  }
  scales <- if (!is.null(plot$colour_by)) list(
    if (maps("colour") || any(kinds == "km_curve"))
      sprintf("scale_colour_manual(values = pal, breaks = names(pal)%s)", leg_lab("pal")),
    if (maps("fill") || any(kinds == "km_ci"))
      sprintf("scale_fill_manual(values = pal, breaks = names(pal), na.value = \"grey80\"%s)", leg_lab("pal")),
    if (arm[["linetype"]]) sprintf("scale_linetype_manual(values = lty, breaks = names(lty)%s)", leg_lab("lty")),
    if (arm[["shape"]]) sprintf("scale_shape_manual(values = shp, breaks = names(shp)%s)", leg_lab("shp")))
  finish <- c(scales, ax$terms,
    if (length(labs_args)) sprintf("labs(%s)", paste(labs_args, collapse = ", ")),
    as.list(.fig_theme_code(plot, setup)),
    # keys long enough to show the arms' line types
    if (arm[["linetype"]]) 'theme(legend.key.width = unit(2.5, "lines"))',
    if (!.lgl(.pv(plot, "x_text"))) "theme(axis.text.x = element_blank(), axis.ticks.x = element_blank())",
    # the legend's title: blank unless the figure says it
    if (!is.null(.pv(plot, "legend_title"))) {
      sprintf("labs(%s)", paste(sprintf("%s = %s", c("colour", "fill", "shape", "linetype"),
                                        q(.pv(plot, "legend_title"))), collapse = ", "))
    },
    as.list(pp_q_legend(.pv(plot, "legend"), title_blank = is.null(.pv(plot, "legend_title")))))
  # the chain: the layers, the figure's settings, what goes after them,
  # the plot.add calls, then the user's layer code (statements, in their
  # order: the last word over the settings)
  items <- list()
  own <- list()
  for (i in seq_along(lc)) {
    x <- lc[[i]]
    if (!is.null(x$panel) || is.null(x$code)) next
    if (identical(kinds[i], "layer_code")) {
      own <- c(own, list(list(stmt = .fig_own_layer_code(layers[[i]]$code), label = layers[[i]]$label)))
    } else {
      items <- c(items, lapply(.fig_terms(x$code), function(t) list(term = t)))
    }
  }
  tail_terms <- c(finish, .fig_terms(unlist(lapply(lc, `[[`, "after"))),
                  .fig_terms(add_res$lines))
  items <- c(items, lapply(tail_terms, function(t) list(term = t)), own)
  chain <- .fig_chain_lines(name, first, items)
  panel_data <- unlist(lapply(lc, function(x) if (!is.null(x$panel)) x$data))
  panel_code <- unlist(lapply(lc, function(x) if (!is.null(x$panel)) x$chain))
  assemble <- if (length(panels)) {
    side <- vapply(panels, function(p) p$side %||% "below", "")
    below <- panels[side == "below"]
    right <- panels[side == "right"]
    if (length(below) && length(right)) {
      stop("A figure has its panels below it or at its right, not both.", call. = FALSE)
    }
    if (length(right)) {
      w <- vapply(right, `[[`, numeric(1), "width")
      sprintf("%s <- %s + plot_layout(widths = %s)", name,
              paste(c(name, vapply(right, `[[`, "", "name")), collapse = " + "),
              vec_code(round(c(1 - sum(w), w), 3)))
    } else {
      h <- vapply(below, `[[`, numeric(1), "height")
      sprintf("%s <- %s + plot_layout(heights = %s)", name,
              paste(c(name, vapply(below, `[[`, "", "name")), collapse = " / "),
              vec_code(round(c(1 - sum(h), h), 3)))
    }
  }
  n <- function(f) .pv(plot, f)
  fnames <- vapply(layers, function(l) if (identical(l$layer, "call")) .fig_bare_fn_name(l$fn) else "", "")
  res <- list(
    libs = libs, needs = needs, guard = guard, guard_v = guard_v, features = features,
    reads = d$reads, data = d$data,
    step1 = c(
      if (!setup) c(sprintf("# Input data frames: %s", paste(c(pp_ds_name(d$reads), d$data), collapse = ", ")),
                    if (.fig_uses_ard(design)) "# Input ARD: ard (read with ard_value() / ard_stats(), tfl_helpers_code())",
                    ""),
      head,
      d$code,
      if (length(ard_pre)) c("# the numbers it prints, from the ARD", ard_pre, ""),
      ax$pre,
      if (length(ax$pre)) "",
      panel_data,
      ""),
    step2 = c(
      .fig_palette_code(plot, setup, arm),
      if (uses_pd) sprintf("pd <- position_dodge(width = %s)", n("dodge")),
      "",
      chain,
      if (length(panel_code)) c("", panel_code),
      if (length(assemble)) c("", assemble)),
    patch = length(panels) > 0L,
    risktable = any(fnames == "add_risktable") ||
      any(vapply(lc, function(x) isTRUE(x$risktable), logical(1))))
  # (what a code step does not keep, read after it: stopped)
  .fig_kept_check(d, c(ard_pre, ax$pre, panel_data, res$step2))
  res
}

# a script's lines, one an element, no two blank lines in a row
.code_lines <- function(code) {
  code <- unlist(strsplit(paste(code, collapse = "\n"), "\n", fixed = TRUE))
  code[!(code == "" & c(FALSE, utils::head(code, -1L) == ""))]
}

# saving the PNG, at the size given (inches) and the design's dpi
.fig_save_code <- function(plot, plot_id, name = "fig", width_in = 7.5, height_in = 4.5) {
  n <- function(f) .pv(plot, f)
  c(section("saving the figure"),
    sprintf("fig_path   <- file.path(\"output\", %s)", q(paste0(.file_safe(plot_id), ".png"))),
    sprintf("fig_width  <- %s", width_in),
    sprintf("fig_height <- %s", height_in),
    sprintf("fig_dpi    <- %s", n("dpi")),
    sprintf("fig_units  <- %s", q("in")),
    "",
    "dir.create(dirname(fig_path), showWarnings = FALSE, recursive = TRUE)",
    "ggsave(",
    "  filename = fig_path,",
    sprintf("  plot     = %s,", name),
    "  width    = fig_width,",
    "  height   = fig_height,",
    "  dpi      = fig_dpi,",
    "  units    = fig_units",
    ")")
}

#' @rdname tfl_fig_design
#' @param setup `TRUE`: the code runs after the study's figure setup
#'   ([tfl_fig_setup_code()]), so the palette is its `tfl_colours()`; the
#'   setup attaches the packages, so the code has no header and no
#'   `library()` (what it needs is in its attributes: below).
#' @param save `FALSE` leaves out saving the PNG: the code makes the
#'   figure only (a report program writes it into its RTF, at its size on
#'   the page: [tfl_fig_page_size()]).
#' @param width_in,height_in The saved PNG's size in inches (`save`): a
#'   report's figure is its page's ([tfl_fig_page_size()]).
#' @param name The name the figure is given.
#' @param codelists The reports' code lists (a table definition's
#'   `codelists` sheet, or a data frame with `output_id`, `variable`,
#'   `value`, `label`, `order`): the rows of `plot_id` are put on the
#'   figure's data, last of its data steps -- each listed column a factor
#'   in its list's order, its codes (`cl_<variable>` and `set_levels()`, see
#'   [tfl_helpers_code()]); a list with labels also gives the legend of the
#'   colour variable its labels (`labels = cl_<variable>` in the scales).  The arms
#'   are first put in their numeric order by `order_levels()` (`TRT01P` by
#'   `TRT01PN`; a study helper, see [tfl_helpers_code()]), first step of each
#'   dataset read, as the tables' data steps do -- with or without `setup`
#'   and code lists; a code list wins.
#'
#' The script has two sections: `# ---- data ----` (the steps' pipes, one
#' an object; the axis breaks; a panel's data) and `# ---- plot ----` (the
#' palette, then one `+` chain into `name`; a panel below it is a chain of
#' its own, put under it on the last line).  Its attributes say what it
#' needs: `reads` (the datasets, upper case), `libs` (the packages to
#' attach), `needs` (the packages called as `pkg::fn`) and `ard` (`TRUE`:
#' it reads an ARD as `ard`, through an `ard_stats` step or an
#' `ard_number` layer, with the study helpers' `ard_value()` /
#' `ard_stats()`; the program puts the ARD there).
#' @export
tfl_fig_design_code <- function(design, plot_id = "fig", ggplot2_version = NULL,
                                setup = FALSE, save = TRUE, name = "fig",
                                codelists = NULL, width_in = 7.5, height_in = 4.5) {
  design <- if (inherits(design, "tfl_fig_design")) design else .fig_design_from_list(design)
  gg <- .fig_target_version(ggplot2_version, design)
  # the report's code lists (its rows of the codelists sheet): on the
  # figure's data, last of its data steps
  lv <- .codelist_levels(codelists, plot_id)
  # the arms in their numeric order (order_levels()), first of each read:
  # the tables' rule, in every program a design writes
  order <- TRUE
  if (length(design$plots)) {
    return(.fig_compose_code(design, plot_id, gg, setup = setup,
                             save = save, name = name, levels = lv,
                             width_in = width_in, height_in = height_in,
                             order = order))
  }
  b <- .fig_design_body(design, gg, setup = setup, name = name, levels = lv,
                        order = order)
  b$needs <- .fig_script_needs(c(b$step1, b$step2), b$needs, b$libs, setup)
  code <- c(
    # a script of its own says what it is and attaches its packages; with
    # the study's setup, the program around it does both
    if (!setup) c(
      sprintf("# %s: %s", plot_id, design$template %||% "figure design"),
      sprintf("# Generated by tflspec %s from the figure's design.",
              utils::packageVersion("tflspec")),
      if (gg$explicit) sprintf("# Written for ggplot2 %s", gg$version),
      "",
      paste0("library(", b$libs, ")"),
      if (length(b$needs)) sprintf("# also needs: %s (called as pkg::fn)", paste(b$needs, collapse = ", "))),
    if (setup && gg$explicit) sprintf("# Written for ggplot2 %s", gg$version),
    if (length(b$guard)) c("", b$guard),
    .fig_script_head(c(b$step1, b$step2), setup),
    "",
    section("data"),
    b$step1,
    section("plot"),
    b$step2,
    if (save) c("", name, "", .fig_save_code(design$plot, plot_id, name, width_in, height_in)))
  code <- .fig_rename_df(code, tfl_fig_data_name(design))
  code <- .fig_tidy_names(code)
  .fig_code_out(code, b$reads, b$libs, b$needs, ard = .fig_uses_ard(design),
                data = b$data)
}

#' The name of a figure's data in its program
#'
#' A designed figure's data steps make one data frame that its layers draw
#' from.  In the program it is named `<dataset>_sub` (`adtte_sub`, `adsl_sub`),
#' as the ARD programs name the analysis data made in the data step.  Code
#' of the design's own (a `code` step, a `layer_code` layer) says `df` and is
#' written with the name too.  A design that reads no dataset (or an analysis
#' data by its name) keeps `df`, and so does one whose code has the name
#' already.
#'
#' @param design A [tfl_fig_design()].
#' @return The name, or `NULL` when the program calls it `df`.
#' @examples
#' tfl_fig_data_name(tfl_fig_template("km_simple", data = "ADTTE", param = "TTDE",
#'                                    pop = "SAFFL", group = "TRT01A"))
#' @keywords internal
#' @export
tfl_fig_data_name <- function(design) {
  design <- if (inherits(design, "tfl_fig_design")) design else .fig_design_from_list(design)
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

#' Whether a figure's design reads an ARD
#'
#' A design reads the figure's ARD (`ard` in its program) when it has an
#' `ard_stats` step or an `ard_number` layer -- a composed figure, when one
#' of its figures does: what the script's `attr(, "ard")` says
#' ([tfl_fig_design_code()]), without writing the script.
#'
#' @param design A `tfl_fig_design`.
#' @return `TRUE` or `FALSE`.
#' @examples
#' tfl_fig_uses_ard(tfl_fig_template("km_risk_table", group = "TRT01P"))
#' @keywords internal
#' @export
tfl_fig_uses_ard <- function(design) .fig_uses_ard(design)

# whether a design reads an ARD (`ard`): an ard_stats step, an ard_number
# layer (a composed figure: one of its figures)
.fig_uses_ard <- function(design) {
  if (length(design$plots)) return(any(vapply(design$plots, .fig_uses_ard, NA)))
  steps <- unlist(lapply(design$data, `[[`, "step"))
  layers <- unlist(lapply(design$layers, `[[`, "layer"))
  any(c(steps, layers) %in% c("ard_stats", "ard_number", "ard"))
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

# ---- the checks -------------------------------------------------------------

# An ARD piece's address against the ARD: its analyses, variable,
# statistics, level and groups there; `one`: exactly one row (an
# ard_number prints one).  The problems, each list(field, problem).
.fig_check_ard <- function(ard, analysis_id, variable = NULL, stat = NULL,
                           group = list(), level = NULL, one = FALSE) {
  chr <- function(x) {
    if (!is.list(x)) return(as.character(x))
    vapply(x, function(v) if (length(v)) as.character(v[[1L]]) else NA_character_, "")
  }
  out <- list()
  bad <- function(f, x) out[[length(out) + 1L]] <<- list(f, x)
  if (!length(analysis_id)) return(out)
  miss <- setdiff(analysis_id, ard$analysis_id)
  if (length(miss)) {
    bad("analysis_id", paste0("no analysis ", paste(miss, collapse = ", "), " in the ARD"))
    return(out)
  }
  k <- ard$analysis_id %in% analysis_id
  if (!is.null(variable)) {
    if (!any(k & ard$variable %in% variable)) {
      bad("variable", paste0("no variable ", variable, " in ", paste(analysis_id, collapse = ", "),
                             " (it has ", paste(unique(ard$variable[k]), collapse = ", "), ")"))
      return(out)
    }
    k <- k & ard$variable %in% variable
  }
  if (length(stat)) {
    miss <- setdiff(stat, ard$stat_name[k])
    if (length(miss)) {
      bad(if (one) "stat" else "stats",
          paste0("no statistic ", paste(miss, collapse = ", "), " in ",
                 paste(c(analysis_id, variable), collapse = " / "), " (it has ",
                 paste(unique(ard$stat_name[k]), collapse = ", "), ")"))
      return(out)
    }
    k <- k & ard$stat_name %in% stat
  }
  if (!is.null(level)) {
    lv <- chr(ard$variable_level)
    if (!any(k & lv %in% as.character(level))) {
      bad("level", paste0("no level ", level, " of ", variable, " in the ARD"))
      return(out)
    }
    k <- k & lv %in% as.character(level)
  }
  gcols <- grep("^group[0-9]+$", names(ard), value = TRUE)
  for (g in names(group)) {
    hit <- rep(FALSE, nrow(ard))
    for (col in gcols) {
      hit <- hit | (chr(ard[[col]]) %in% g &
                      chr(ard[[paste0(col, "_level")]]) %in% as.character(group[[g]]))
    }
    if (!any(k & hit)) {
      bad("group", paste0("no ", g, " = ", group[[g]], " in ",
                          paste(analysis_id, collapse = ", "), " of the ARD"))
      return(out)
    }
    k <- k & hit
  }
  # (one row a statistic: the label may name several of the address)
  n <- if (length(stat)) max(tabulate(match(ard$stat_name[k], stat), length(stat))) else sum(k)
  if (one && n > 1L) {
    bad("group", sprintf("%d rows of the ARD match; name the group (and level) of one", n))
  }
  out
}

#' @rdname tfl_fig_design
#' @param adam The data ([tfl_read_adam()]): the variables and PARAMCDs the
#'   design names are looked for in it.
#' @return `tfl_check_fig_design()`: a data frame of the problems
#'   (`part`, `field`, `problem`; `part` is e.g. `data[2] join`); no rows
#'   when there are none. With the target ggplot2 (`ggplot2_version`), a
#'   function or argument of a `call` the target does not have, or drops,
#'   is one; what it only deprecates is advice ([tfl_fig_advice()]).
#' @param ard The ARD the figure reads (its own rows, or the table's it
#'   names; a cards ARD with `analysis_id`): the `ard_stats` steps' and
#'   `ard_number` layers' analyses, variables, levels, statistics and
#'   groups are looked for in it, and an `ard_number` must name one row.
#'   `NULL`: not checked.
#' @export
tfl_check_fig_design <- function(design, adam = NULL, ggplot2_version = NULL,
                                 ard = NULL) {
  out <- data.frame(part = character(), field = character(), problem = character(),
                    stringsAsFactors = FALSE)
  add <- function(p, f, x) out[nrow(out) + 1L, ] <<- list(p, f, x)
  gg <- tryCatch(.fig_target_version(ggplot2_version, design), error = function(e) {
    add("design", "ggplot2_version", conditionMessage(e))
    list(version = .fig_installed_gg())
  })
  compat_errors <- function(spec, part) {
    e <- .fig_compat_walk(spec, gg$version, part)$errors
    for (r in seq_len(nrow(e))) add(e$part[r], e$field[r], e$problem[r])
  }
  adam <- if (!is.null(adam)) pp_prep_adam(adam)
  if (length(design$plots)) return(rbind(out, .fig_check_compose(design, adam, gg)))
  pieces <- .fig_pieces()
  ds <- function(nm) if (!is.null(adam) && !is.null(nm)) adam[[toupper(nm)]]
  cols <- NULL          # the columns of df, as far as known
  objects <- list()     # stats objects: their columns (NULL = unknown)
  check_fields <- function(p, part, kind) {
    f <- pieces[[kind]]$fields
    for (i in seq_len(nrow(f))) {
      v <- p[[f$field[i]]]
      set <- !is.null(v) && length(v) && !all(is.na(v)) && !identical(v, "")
      semi_vars <- kind == "join" && f$field[i] == "vars" && identical(p$how, "semi")
      if (f$required[i] && !set && is.na(f$default[i]) && !semi_vars) {
        add(part, f$field[i], "is required")
      }
      if (!set) next
      if (f$kind[i] == "choice" && !is.na(f$choices[i]) && kind != "figure") {
        ch <- strsplit(f$choices[i], " | ", fixed = TRUE)[[1L]]
        if (!all(as.character(v) %in% ch)) add(part, f$field[i], paste0("'", v, "' is not one of ", paste(ch, collapse = ", ")))
      }
      if (f$kind[i] == "number" && suppressWarnings(anyNA(as.numeric(v)))) add(part, f$field[i], "is not a number")
    }
    unknown <- setdiff(names(p), c(f$field, "step", "layer"))
    for (u in unknown) add(part, u, paste0("is not a field of ", kind))
  }
  need_var <- function(part, field, vars, where = cols, what = "df") {
    if (is.null(where)) return()
    miss <- setdiff(vars, where)
    if (length(miss)) add(part, field, paste0("no variable ", paste(miss, collapse = ", "), " in ", what))
  }
  # a rate / count step's label_cell: the stop its program would make
  check_label <- function(part, v, k) {
    tryCatch(.fig_label_code(v, k),
             error = function(e) add(part, "label_cell", conditionMessage(e)))
  }
  # the steps, in order, each on the objects .fig_step_io() says: a step
  # on rows changes the object it reads (or makes another), a named step
  # makes one (its columns as far as known)
  io <- .fig_step_io(design$data)
  cols_of <- function(nm) {
    if (nm %in% names(objects)) return(objects[[nm]])
    if (!is.null(adam) && toupper(nm) %in% names(adam)) return(names(adam[[toupper(nm)]]))
    NULL
  }
  # an object read must be made before -- or be a dataset (adsl ...)
  known <- function(nm) {
    nm %in% c(names(objects), "ard") || "?" %in% names(objects) ||
      (if (!is.null(adam)) toupper(nm) %in% names(adam) else grepl("^ad[a-z0-9_]*$", nm))
  }
  for (i in seq_along(design$data)) {
    s <- design$data[[i]]
    k <- s$step %||% ""
    part <- sprintf("data[%d] %s", i, k)
    if (!k %in% names(pieces) || pieces[[k]]$section != "data") {
      add(part, "step", "unknown data step")
      next
    }
    check_fields(s, part, k)
    v <- function(f) .fv(s, f, k)
    a <- io[[i]][["in"]]
    o <- io[[i]][["out"]]
    if (!is.na(a) && !identical(k, "ard") && !known(a)) {
      add(part, "in", paste0("no object named ", a, " before this step"))
    }
    cols <- if (is.na(a)) NULL else cols_of(a)
    if (k %in% .fig_named_steps) {
      # (another dataset's rows: df's columns, for its variables taken from df)
      df_cols <- if (identical(k, "subset")) cols_of("df") else cols
      new_cols <- switch(k,
        survfit = {
          need_var(part, "time", c(v("time"), v("censor"), v("by")), df_cols)
          character()
        },
        summary = , summary_by = {
          by <- .split_vals(v("by"))
          need_var(part, "by", c(v("value"), by), df_cols)
          c(by, "n", "mean", "sd", "se", "lo", "hi")
        },
        rate = {
          by <- .split_vals(v("by"))
          need_var(part, "by", c(v("category"), by), df_cols)
          check_label(part, v, k)
          c(by, "n", "x", "rate", "lcl", "ucl", "label")
        },
        count = {
          by <- .split_vals(v("by"))
          need_var(part, "by", c(v("category"), by), df_cols)
          check_label(part, v, k)
          c(by, v("category"), "n", "pct", "label")
        },
        ard_stats = {
          if (!is.null(ard)) {
            for (r in .fig_check_ard(ard, .split_vals(v("analysis_id")), v("variable"),
                                     .split_vals(v("stats")))) add(part, r[[1L]], r[[2L]])
          }
          NULL
        },
        subset = {
          ds <- v("dataset")
          d <- if (toupper(ds) == "DF") df_cols else if (!is.null(adam)) names(adam[[toupper(ds)]])
          if (!is.null(adam) && toupper(ds) != "DF" && is.null(adam[[toupper(ds)]])) {
            add(part, "dataset", paste0("no dataset ", ds))
          }
          from <- .split_vals(v("from_df"))
          need_var(part, "from_df", from, cols_of("df"))
          if (is.null(d)) NULL else union(d, from)
        },
        `function` = NULL)
      objects[o] <- list(new_cols)
      next
    }
    switch(k,
      read = {
        # (an analysis data: made by the report's data part, its columns
        # not known here)
        d <- if (is.null(.fig_read_data(s))) ds(v("dataset"))
        if (!is.null(adam) && is.null(d) && is.null(.fig_read_data(s))) {
          add(part, "dataset", paste0("no dataset ", v("dataset")))
        }
        cols <- if (!is.null(d)) names(d)
      },
      join = {
        d <- ds(v("dataset"))
        if (!is.null(adam) && is.null(d)) add(part, "dataset", paste0("no dataset ", v("dataset")))
        vars <- .split_vals(v("vars"))
        src <- sub("^.*=\\s*", "", vars)
        new <- sub("\\s*=.*$", "", vars)
        if (!is.null(d)) need_var(part, "vars", c(src, v("by")), names(d), toupper(v("dataset")))
        if (!is.null(cols)) cols <- union(cols, new)
      },
      param = {
        need_var(part, "variable", v("variable"))
        if (!is.null(cols) && !is.null(adam) && !is.null(s$value)) {
          d <- ds(Filter(function(x) identical(x$step, "read"), design$data)[[1L]]$dataset %||% "")
          if (!is.null(d) && v("variable") %in% names(d)) {
            miss <- setdiff(.split_vals(s$value), unique(d[[v("variable")]]))
            if (length(miss)) add(part, "value", paste0("no ", v("variable"), " ", paste(miss, collapse = ", ")))
          }
        }
      },
      flag = need_var(part, "variable", v("variable")),
      time_unit = need_var(part, "variable", v("variable")),
      levels = need_var(part, "variable", c(v("variable"), v("order_by"))),
      rank = {
        need_var(part, "by", v("by"))
        if (!is.null(cols)) cols <- union(cols, v("variable"))
      },
      derive = if (!is.null(cols)) cols <- union(cols, v("variable")),
      # the user's code: what it makes is not known
      code = {
        cols <- NULL
        objects["?"] <- list(NULL)
      },
      # an ARD analysis: checked against the ARD definition by the GUI
      ard = NULL)
    if (!is.na(o)) objects[o] <- list(cols)   # NULL (unknown columns) keeps the name
  }
  cols <- objects[["df"]]
  f <- .fig_plot_fields()
  # (a template reads some `plot:` keys itself: the Kaplan-Meier types, the risk
  # table's title)
  routed <- .fig_plot_routed(design)
  for (nm in names(design$plot)) {
    r <- f[f$field == nm, , drop = FALSE]
    if (!nrow(r) && nm %in% routed) next
    if (!nrow(r)) { add("plot", nm, "is not a figure setting"); next }
    v <- design$plot[[nm]]
    # (`!unset`: the setting's processing is not done -- no value to check)
    if (inherits(v, "tfl_unset")) next
    if (r$kind == "choice" && !is.na(r$choices) &&
        !as.character(v) %in% strsplit(r$choices, " | ", fixed = TRUE)[[1L]]) {
      add("plot", nm, paste0("'", v, "' is not one of ", r$choices))
    }
    if (r$kind == "number" && suppressWarnings(anyNA(as.numeric(v)))) {
      add("plot", nm, "is not a number")
    } else if (nm == "axis_title_width") {
      # (the stop its program would make: a positive whole number)
      tryCatch(.fig_wrap_title("x", v), error = function(e) add("plot", nm, conditionMessage(e)))
    }
  }
  if (!is.null(design$plot$colour_by)) need_var("plot", "colour_by", design$plot$colour_by)
  kinds <- vapply(design$layers, function(l) l$layer %||% "", "")
  for (i in seq_along(design$layers)) {
    l <- design$layers[[i]]
    k <- kinds[i]
    part <- sprintf("layers[%d] %s", i, k)
    if (!k %in% names(pieces) || pieces[[k]]$section != "layers") {
      add(part, "layer", "unknown layer")
      next
    }
    check_fields(l, part, k)
    if (isTRUE(pieces[[k]]$base) && i != 1L) add(part, "layer", "must be the first layer")
    if (k %in% c("km_ci", "censor_mark") && !"km_curve" %in% kinds) add(part, "layer", "needs the KM curves layer")
    if (k == "ard_number" && !is.null(ard)) {
      for (r in .fig_check_ard(ard, .fv(l, "analysis_id", k), .fv(l, "variable", k),
                               .ard_label_stats(l), .ard_group(l$group), .fv(l, "level", k),
                               one = TRUE)) add(part, r[[1L]], r[[2L]])
    }
    fl <- pieces[[k]]$fields
    obj <- NULL
    if ("data" %in% fl$field) {
      obj <- .fv(l, "data", k)
      if (!obj %in% names(objects) && !"?" %in% names(objects)) {
        add(part, "data", paste0("no data or statistics named ", obj))
      }
    }
    if ("fit" %in% fl$field) {
      fit <- .fv(l, "fit", k)
      if (!fit %in% names(objects) && !"?" %in% names(objects)) add(part, "fit", paste0("no fit named ", fit))
    }
    if (!is.null(obj) && obj %in% names(objects)) {
      for (vf in fl$field[fl$kind == "variable"]) {
        x <- .fv(l, vf, k)
        if (!is.null(x)) need_var(part, vf, x, objects[[obj]], obj)
      }
    }
    if (k == "call") {
      extra <- .fig_check_call(l, part)
      for (r in seq_len(nrow(extra))) add(extra$part[r], extra$field[r], extra$problem[r])
      compat_errors(l, part)
      # ggsurvfit's add_* go on a ggsurvfit(): the KM curves layer
      fnb <- .fig_bare_fn_name(l$fn %||% "")
      pkg <- .fig_resolve_fn(l$fn %||% "", l$package)$pkg %||% .fig_find_pkg(fnb)
      if (identical(pkg, "ggsurvfit") && startsWith(fnb, "add_") && !"km_curve" %in% kinds) {
        add(part, "fn", paste0(fnb, "() needs the KM curves layer (km_curve)"))
      }
      if (identical(fnb, "add_risktable")) {
        if ("risk_table" %in% kinds) {
          add(part, "fn", "the number at risk twice: add_risktable() and the risk_table layer; keep one")
        } else if (any(kinds == "n_table")) {
          add(part, "fn", "add_risktable() cannot be stacked with other panels (n_table); use the risk_table layer")
        }
      }
      if (grepl(.fig_plotwide_re, .fig_bare_fn_name(l$fn %||% ""))) {
        add(part, "fn", paste0("'", .fig_bare_fn_name(l$fn), "' is a figure-wide function; use plot.add instead of layers"))
      }
      if (!is.null(l$aes) && !is.null(obj) && obj %in% names(objects) && !is.null(objects[[obj]])) {
        for (nm in names(l$aes)) {
          val <- l$aes[[nm]]
          if (is.character(val) && length(val) == 1L && !.is_r(val)) need_var(part, paste0("aes$", nm), val, objects[[obj]], obj)
        }
      }
    }
  }
  add_list <- design$plot$add %||% list()
  for (i in seq_along(add_list)) {
    a <- add_list[[i]]
    part <- sprintf("plot.add[%d]", i)
    extra <- .fig_check_call(a, part)
    for (r in seq_len(nrow(extra))) add(extra$part[r], extra$field[r], extra$problem[r])
    compat_errors(a, part)
    fnname <- .fig_bare_fn_name(a$fn %||% "")
    if (grepl("^facet_", fnname) && !is.null(design$plot$facet_by)) {
      add(part, "fn", "overrides plot$facet_by (a facet_* is also in plot.add)")
    }
    if (grepl("^scale_colou?r_", fnname) && !is.null(design$plot$colour_by)) {
      add(part, "fn", "overrides plot$colour_by (a scale_colour_*/scale_color_* is also in plot.add)")
    }
    if (grepl("^coord_", fnname) &&
        any(vapply(design$plot[c("x_min", "x_max", "y_min", "y_max")], Negate(is.null), logical(1)))) {
      add(part, "fn", "overrides plot$x_min/x_max/y_min/y_max (a coord_* is also in plot.add)")
    }
    if (grepl("^scale_x_", fnname) && .lgl(design$plot$x_log %||% FALSE)) {
      add(part, "fn", "overrides plot$x_log (a scale_x_* is also in plot.add)")
    }
  }
  out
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

#' Figure templates
#'
#' A template fills a figure design's four parts at once -- its data steps,
#' statistics, settings and layers -- for a kind of figure; each piece is
#' then edited on its own ([tfl_fig_design()]).  Sizes, line widths and
#' colours come from the figure style standard ([tfl_fig_style()]).
#'
#' @param template One of `tfl_fig_templates()$template`.
#' @param data,param,group The dataset, its PARAMCD and the group variable
#'   (joined from ADSL when `join_adsl`).  `group` has no default: a
#'   template that splits the arms stops without it, naming itself and
#'   the argument (`km_single_arm`, `individual_spider`, the waterfalls and
#'   the swimmers draw no arms).
#' @param pop The analysis set, by its id or its flag: no step of the
#'   design keeps it.  A figure's subjects are its report's analysis set
#'   (its data's `population:`): its program makes them and joins every dataset
#'   the design reads to them.  `forest_hr` names its own analysis data's
#'   set by it ([tfl_fig_forest_analyses()]).
#' @param time,censor,time_unit KM: the time, the censor variable (0 = the
#'   event), the unit the time is in for the analysis and the axis: AVAL is
#'   converted from its AVALU by `tte_time()`.  PK: `time` is the nominal time.
#' @param value,visit,visit_label The value and the visit (number and
#'   label): mean, box, spaghetti, scatter.
#' @param x,y Scatter: the two variables.
#' @param at_visit Box by group, shift: the visit kept (its label; empty =
#'   the last).
#' @param response_data,response Best response: its dataset and PARAMCD.
#' @param category,responders Bar: the category variable, and the values
#'   counted as response.
#' @param id,duration Swimmer: the subject and the bar's length (days).
#' @param join_adsl Join `group` from ADSL (`TRUE` for the longitudinal
#'   kinds; KM, waterfall and swimmer read it from their own dataset).
#' @param title The figure's title.
#' @param subgroups For `forest_hr`: the subgroup variables (of the
#'   population's data), one string with `,` between them; each has its
#'   analysis in the figure's own ARD and its rows on the plot under a
#'   heading row.  `""`: all subjects only.
#' @param comparison For `forest_hr`: the one arm to show, compared with the
#'   reference; `NULL`: every other arm.  It is not the reference (a message
#'   at run time says so).
#' @param ref For `forest_hr`: the reference arm, put first in the figure's
#'   own ARD (a relevel in the data step); `NULL`: the group's first level.
#' @param form `"design"` (default): the figure designer's design
#'   ([tfl_fig_design()]).  `"items"`: the figure report's `data:` and
#'   `content:` of function calls ([tfl_fig_content_from_design()]): a
#'   list of `template`, `args` (the arguments the template was given),
#'   `data`, `content` (each item `from = "template:<name>"`) and, for a
#'   template that makes its own ARD (`forest_hr`), `analyses`.
#' @param ... Not used.
#' @return `tfl_fig_templates()`: a data frame (`template`, `kind`,
#'   `label`, `parts`, `category`, `data`): `category` is the clinical
#'   category of [tfl_fig_catalog()] (Efficacy: time to event, Safety,
#'   PK / PD ...), `data` the datasets the template reads, as the catalog
#'   writes them (`"ADTR + ADRS"`: both; `"ADLB / ADVS + ADSL"`: ADLB or
#'   ADVS, and ADSL) -- for a GUI's headings, and to say which templates a
#'   study's data can draw; `tfl_fig_template()`: a `tfl_fig_design`.
#' @export
tfl_fig_templates <- function() .fig_templates()

# A kind's figure size and theme, from the figure style standard
# (pp_default_options()): the dpi, the base font size, the theme
.fig_kind_size <- function(kind) {
  o <- pp_default_options(kind)
  opt <- function(k, d) { x <- o[[k]]; if (is.null(x) || identical(x, "")) d else x }
  list(dpi = as.numeric(opt("dpi", 300)), base_size = as.numeric(opt("base_size", 10)),
       theme = opt("theme", "boxed"))
}

# A template's argument it cannot do without (a figure's `group`, PRINCIPLES
# 1.14): none given stops, naming the template, the argument and what it is
.fig_tpl_required <- function(x, template, arg, what) {
  v <- as.character(unlist(x))
  if (!length(v) || all(is.na(v) | !nzchar(trimws(v)))) {
    .ard_stop(sprintf("%s: `%s` is required (%s).", template, arg, what))
  }
  x
}

#' @rdname tfl_fig_templates
#' @export
tfl_fig_template <- function(template, data = NULL, param = NULL, pop = NULL,
                             group = NULL, time = NULL, censor = "CNSR",
                             time_unit = "months", value = NULL,
                             visit = "AVISITN", visit_label = "AVISIT",
                             x = NULL, y = NULL, at_visit = NULL,
                             response_data = "ADRS", response = "BOR",
                             category = "AVALC", responders = "CR, PR",
                             id = "USUBJID", duration = "TRTDURD",
                             join_adsl = NULL, title = NULL,
                             subgroups = "SEX, AGEGR1", comparison = NULL, ref = NULL,
                             form = c("design", "items"), ...) {
  form <- match.arg(form)
  if (identical(form, "items")) {
    # the design, then its content of function calls, marked as the
    # template's (the builder shows the mark, and puts it back)
    cl <- match.call()
    cl$form <- NULL
    cl[[1L]] <- tfl_fig_template
    d <- eval(cl, parent.frame())
    x <- tfl_fig_content_from_design(d)
    mark <- paste0("template:", template)
    args <- lapply(as.list(cl)[-c(1L, 2L)], eval, envir = parent.frame())
    out <- list(template = template, args = args, data = x$data,
                content = .fig_mark_from(x$content, mark))
    if (!is.null(attr(d, "analyses"))) out$analyses <- attr(d, "analyses")
    return(out)
  }
  tp <- .fig_templates()
  if (!template %in% tp$template) {
    stop("Unknown template '", template, "': one of ",
         paste(tp$template, collapse = ", "), call. = FALSE)
  }
  kind <- tp$kind[tp$template == template]
  o <- pp_default_options(kind)
  opt <- function(k, d) { x <- o[[k]]; if (is.null(x) || identical(x, "")) d else x }
  # (its size is its report's: tfl_fig_page_size())
  size <- .fig_kind_size(kind)
  # a figure's group has no default (PRINCIPLES 1.14): the template does not
  # guess the arms -- one rule for every kind that draws by a group
  need_group <- function() .fig_tpl_required(group, template, "group",
                                             "the variable that splits the arms")
  read <- function(ds) list(step = "read", dataset = ds)
  keep_param <- function(p) list(step = "param", value = p)
  join_step <- function(vars, ds = .subject_data()) if (length(vars)) list(step = "join", dataset = ds, vars = paste(vars, collapse = ", "))
  bor_join <- function() list(step = "join", dataset = response_data,
                              where = sprintf("PARAMCD == %s", q(response)), vars = "BOR = AVALC")
  bor_levels <- function() list(step = "levels", variable = "BOR", levels = "CR | PR | SD | PD | NE")
  drop <- function(x) x[!vapply(x, is.null, logical(1))]
  plot_of <- function(...) drop(c(list(title = title), list(...), size))
  switch(kind,
    km = {
      single <- template == "km_single_arm"
      data <- data %||% "ADTTE"; param <- param %||% "OS"
      time <- time %||% "AVAL"
      group <- if (single) NULL else need_group()
      tfl_fig_design(
        template = template,
        data = drop(list(read(data), if (isTRUE(join_adsl)) join_step(group),
                         keep_param(param),
                         list(step = "time_unit", variable = time, unit = time_unit))),
        stats = list(list(step = "survfit", name = "fit", time = time, censor = censor, by = group)),
        plot = plot_of(x_label = sprintf("Time (%s)", tools::toTitleCase(time_unit)),
                       y_label = "Survival Probability", colour_by = group, palette = "treatment",
                       legend = if (single) "none" else "inside",
                       x_min = 0, y_min = 0, y_max = 1, y_by = as.numeric(opt("y_by", 0.2))),
        layers = drop(list(
          list(layer = "km_curve", linewidth = as.numeric(opt("line_width", 0.3))),
          if (template == "km_ci") list(layer = "km_ci"),
          list(layer = "censor_mark", shape = opt("censor_shape", "x"),
               size = as.numeric(opt("censor_size", 3)), stroke = as.numeric(opt("censor_stroke", 0.6))),
          if (template != "km_simple") list(layer = "hline", yintercept = 0.5,
               linetype = opt("median_linetype", "dashed"), colour = opt("median_colour", "grey50"),
               linewidth = as.numeric(opt("median_line_width", 0.3))),
          if (template != "km_simple") list(layer = "risk_table",
               title = opt("risk_title", "Number of Patients at Risk"),
               size = as.numeric(opt("text_size", 3)), height = as.numeric(opt("risk_height", 0.167))))))
    },
    forest = {
      # the estimates are statistics: the figure's own ARD (cards / cardx),
      # read with ard_stats(); the analyses it needs come with the design
      data <- data %||% "ADTTE"; param <- param %||% "OS"; pop <- pop %||% "FASFL"
      group <- need_group(); time <- time %||% "AVAL"
      sub <- .split_vals(subgroups)
      # the layers read `est` (the ARD), not df; the subgroups are joined
      # in the ARD's own analysis data
      join <- join_adsl %||% FALSE
      if (!is.null(ref) && identical(ref, comparison)) {
        .ard_stop("forest_hr: `comparison` is the reference arm (`ref`); the reference has no hazard ratio to show.")
      }
      an <- tfl_fig_forest_analyses(data = data, param = param, pop = pop, group = group,
                                    subgroups = sub, time = time, censor = censor, ref = ref)
      d <- tfl_fig_design(
        template = template,
        data = drop(list(read(data), if (join) join_step(group),
                         keep_param(param))),
        stats = list(
          list(step = "ard_stats", name = "est",
               analysis_id = paste(an$analyses$analysis_id, collapse = ", "),
               variable = group, stats = "n_obs, estimate, conf.low, conf.high",
               by = if (length(sub)) paste(sub, collapse = ", ")),
          list(step = "code",
               label = "the rows to draw: the comparison arm, a heading row per subgroup", out = "est",
               code = .forest_est_code(group, sub, comparison))),
        plot = plot_of(x_label = "Hazard Ratio (95% CI)", legend = "none", x_log = TRUE,
                       add = list(
                         list(fn = "scale_y_continuous",
                              args = list(breaks = tfl_r("est$y"), labels = tfl_r("est$label"),
                                          expand = tfl_r("expansion(add = 0.6)"))),
                         # no title on the subgroup axis (a NULL kept as R: it survives YAML)
                         list(fn = "labs", args = list(y = tfl_r("NULL"))),
                         # left-aligned, so a subgroup's levels show indented
                         list(fn = "theme", args = list(axis.text.y = list(fn = "element_text", args = list(hjust = 0)))))),
        layers = list(
          list(layer = "vline", xintercept = 1, linetype = "dashed", colour = "grey50"),
          list(layer = "errorbar_h", data = "est", y = "y", xmin = "conf.low", xmax = "conf.high",
               width = 0.25),
          list(layer = "point", data = "est", x = "estimate", y = "y", shape = "solid_square",
               size = 2.5, na.rm = TRUE),
          list(layer = "text_column", data = "est", y = "y",
               columns = "N = n | Hazard ratio (95% CI) = txt", width = 0.4)))
      attr(d, "analyses") <- an
      d
    },
    waterfall = {
      data <- data %||% "ADTR"; param <- param %||% "BPCHG"
      value <- value %||% "AVAL"
      resp <- template == "waterfall_response"
      tfl_fig_design(
        template = template,
        data = drop(list(read(data), keep_param(param),
                         if (resp) bor_join(),
                         list(step = "filter", expr = sprintf("!is.na(%s)", value)),
                         list(step = "rank", by = value, descending = TRUE, variable = "INDEX"),
                         if (resp) bor_levels())),
        plot = plot_of(x_label = "Patients", y_label = "Best % Change in Sum of Target Lesion Diameters",
                       colour_by = if (resp) "BOR", palette = if (resp) "response" else "treatment",
                       legend = if (resp) "inside" else "none", x_text = FALSE,
                       y_min = -100, y_max = 100, y_by = 20),
        layers = list(
          list(layer = "col", data = "df", x = "INDEX", y = value, fill = if (resp) "BOR"),
          list(layer = "hline", yintercept = 0, linetype = "solid", colour = "black", linewidth = 0.5),
          list(layer = "hline", yintercept = "20, -30", linetype = "dashed", colour = "grey", linewidth = 0.5),
          list(layer = "ref_label", y = "20, -30", label = "{y}%")))
    },
    swimmer = {
      data <- data %||% .subject_data()
      resp <- template != "swimmer_bar"
      assess <- template %in% c("swimmer_assessment", "swimmer_full")
      full <- template == "swimmer_full"
      div <- .fig_units[[time_unit]]
      tfl_fig_design(
        template = template,
        data = drop(list(read(data),
                         if (resp) bor_join(),
                         list(step = "filter", expr = sprintf("!is.na(%s)", duration)),
                         if (div != 1) list(step = "time_unit", variable = duration, unit = time_unit),
                         list(step = "derive", variable = "X0", expr = "0"),
                         list(step = "derive", variable = "Y_ID", expr = sprintf("reorder(%s, %s)", id, duration)),
                         list(step = "derive", variable = "X_ARROW", expr = sprintf("%s + max(%s) * 0.03", duration, duration)),
                         if (resp) bor_levels())),
        stats = drop(list(
          list(step = "subset", name = "ongoing", dataset = "df", where = 'EOSSTT == "ONGOING"'),
          if (assess) list(step = "subset", name = "assess", dataset = response_data,
                           where = sprintf("PARAMCD == %s & !is.na(ADY)", q("OVR")), from_df = "Y_ID"),
          # (a step after `assess` changes assess: in its pipe)
          if (assess && div != 1) list(step = "derive", variable = "ADY", expr = sprintf("ADY / %s", .fig_unit_ref(time_unit))))),
        plot = plot_of(x_label = sprintf("Time (%s)", tools::toTitleCase(time_unit)), y_label = "Subject",
                       colour_by = if (resp) "BOR", palette = if (resp) "response_light" else "treatment",
                       legend = if (resp) "right" else "none", x_min = 0),
        layers = drop(list(
          list(layer = "segment", data = "df", x = "X0", y = "Y_ID", xend = duration, yend = "Y_ID",
               colour = if (resp) "BOR", linewidth = as.numeric(opt("bar_width", 4))),
          list(layer = "segment", data = "ongoing", x = duration, y = "Y_ID", xend = "X_ARROW", yend = "Y_ID",
               linewidth = 0.6, arrow = "arrow(length = unit(2, 'mm'), type = 'closed')"),
          if (assess) list(layer = "point", data = "assess", x = "ADY", y = "Y_ID", colour = "AVALC",
                           shape = "solid_square", size = as.numeric(opt("marker_size", 2))),
          if (full) list(layer = "point", data = "df", x = "DTHADY", y = "Y_ID", shape = "solid_triangle", size = 2.5, na.rm = TRUE))))
    },
    individual = {
      spider <- template == "individual_spider"
      data <- data %||% if (spider) "ADTR" else "ADLB"
      param <- param %||% if (spider) "SDIAM" else "ALT"
      value <- value %||% if (spider) "PCHG" else "AVAL"
      x <- x %||% if (spider) "ADY" else visit_label
      group <- if (spider) NULL else need_group()
      join <- join_adsl %||% !spider
      div <- if (spider) .fig_units[[time_unit]] else 1
      tfl_fig_design(
        template = template,
        data = drop(list(read(data), keep_param(param), if (join) join_step(group),
                         if (spider) bor_join(),
                         list(step = "filter", expr = sprintf("!is.na(%s) & !is.na(%s)", value, x)),
                         if (spider && div != 1) list(step = "time_unit", variable = x, unit = time_unit),
                         if (!spider) list(step = "levels", variable = visit_label, order_by = visit),
                         if (spider) bor_levels())),
        stats = if (!spider) list(list(step = "summary", name = "sm", value = value,
                                       by = paste(c(group, visit, visit_label), collapse = ", "))),
        plot = plot_of(x_label = if (spider) sprintf("Time (%s)", tools::toTitleCase(time_unit)) else "Visit",
                       y_label = if (spider) "Change from baseline in sum of diameters (%)" else value,
                       colour_by = if (spider) "BOR" else group,
                       palette = if (spider) "response" else "treatment", legend = "right"),
        layers = drop(list(
          if (spider) list(layer = "hline", yintercept = 0, linetype = "solid", colour = "grey40"),
          if (spider) list(layer = "hline", yintercept = "20, -30", linetype = "dashed", colour = "grey60"),
          list(layer = "line", data = "df", x = x, y = value, colour = if (spider) "BOR" else group,
               group = id, alpha = if (spider) 0.8 else 0.35),
          if (spider) list(layer = "point", data = "df", x = x, y = value, colour = "BOR", size = 1),
          if (!spider) list(layer = "line", data = "sm", x = visit_label, y = "mean", colour = group, linewidth = 1.2))))
    },
    bar = {
      data <- data %||% "ADRS"; param <- param %||% "BOR"; group <- need_group()
      join <- join_adsl %||% TRUE
      style <- sub("^bar_", "", template)
      tfl_fig_design(
        template = template,
        data = drop(list(read(data), keep_param(param), if (join) join_step(group))),
        stats = list(switch(style,
          rate_ci = list(step = "rate", name = "rt", category = category, responders = responders, by = group),
          list(step = "count", name = "ct", category = category, by = group,
               levels = if (style == "stacked") "CR | PR | SD | PD | NE"))),
        plot = plot_of(x_label = if (style == "dodged") param else "",
                       y_label = switch(style, rate_ci = sprintf("Response rate (%%) with 95%% CI [%s]", gsub(", ", "+", responders)),
                                        "Subjects (%)"),
                       colour_by = if (style == "stacked") category else group,
                       palette = if (style == "stacked") "response" else "treatment",
                       legend = switch(style, rate_ci = "none", "right"),
                       y_min = 0, y_max = if (style == "rate_ci") 110 else NULL),
        layers = switch(style,
          rate_ci = list(
            list(layer = "col", data = "rt", x = group, y = "rate", fill = group, width = 0.6),
            list(layer = "errorbar", data = "rt", x = group, ymin = "lcl", ymax = "ucl", width = 0.15),
            list(layer = "text", data = "rt", x = group, y = "ucl", label = "label", vjust = -0.3, size = 3)),
          stacked = list(
            list(layer = "col", data = "ct", x = group, y = "pct", fill = category, width = 0.6, colour = "white"),
            list(layer = "text", data = "ct", x = group, y = "pct", label = "label", size = 3,
                 position = "position_stack(vjust = 0.5)")),
          dodged = list(
            list(layer = "col", data = "ct", x = category, y = "pct", fill = group, width = 0.7,
                 position = "position_dodge(width = 0.75)"),
            list(layer = "text", data = "ct", x = category, y = "pct", label = "label", size = 2.8,
                 vjust = -0.3, position = "position_dodge(width = 0.75)"))))
    },
    mean = {
      data <- data %||% "ADLB"; param <- param %||% "ALT"; group <- need_group()
      value <- value %||% "AVAL"
      join <- join_adsl %||% TRUE
      iv <- switch(template, mean_sd = "sd", mean_ci = "ci", "se")
      ylab <- paste0(switch(iv, se = "Mean (+/- SE)", sd = "Mean (+/- SD)", ci = "Mean (95% CI)"),
                     " ", if (value == "AVAL") "" else paste0(value, " of "), param)
      tfl_fig_design(
        template = template,
        data = drop(list(read(data), keep_param(param), if (join) join_step(group),
                         list(step = "filter", expr = sprintf("!is.na(%s) & !is.na(%s)", value, visit)),
                         list(step = "levels", variable = visit_label, order_by = visit))),
        stats = list(list(step = "summary", name = "sm", value = value,
                          by = paste(c(group, visit, visit_label), collapse = ", "), interval = iv)),
        plot = plot_of(x_label = "Visit", y_label = ylab, colour_by = group, palette = "treatment",
                       legend = "bottom", dodge = 0.3),
        layers = drop(list(
          if (value %in% c("CHG", "PCHG")) list(layer = "hline", yintercept = 0, linetype = "solid", colour = "grey60"),
          list(layer = "line", data = "sm", x = visit_label, y = "mean", colour = group, dodge = TRUE),
          list(layer = "point", data = "sm", x = visit_label, y = "mean", colour = group, dodge = TRUE),
          list(layer = "errorbar", data = "sm", x = visit_label, colour = group, dodge = TRUE),
          if (template == "mean_se_n") list(layer = "n_table", data = "sm", x = visit_label, group = group))))
    },
    box = {
      data <- data %||% "ADLB"; param <- param %||% "ALT"; group <- need_group()
      style <- sub("^box_", "", template)
      value <- value %||% if (style == "change") "CHG" else "AVAL"
      join <- join_adsl %||% TRUE
      one <- style == "by_group"
      tfl_fig_design(
        template = template,
        data = drop(list(read(data), keep_param(param), if (join) join_step(group),
                         list(step = "filter", expr = sprintf("!is.na(%s)", value)),
                         if (style == "change") list(step = "filter", expr = sprintf("%s > 0", visit)),
                         if (one) list(step = "filter", expr = if (!is.null(at_visit)) sprintf("%s == %s", visit_label, q(at_visit))
                                                            else sprintf("%s == max(%s)", visit, visit)),
                         if (!one) list(step = "levels", variable = visit_label, order_by = visit))),
        stats = list(list(step = "summary_by", name = "sg", value = value,
                          by = paste(c(group, if (!one) c(visit, visit_label)), collapse = ", "))),
        plot = plot_of(x_label = if (one) "" else "Visit",
                       y_label = if (value == "AVAL") param else paste(value, "of", param),
                       colour_by = group, palette = "treatment", legend = if (one) "none" else "bottom",
                       dodge = 0.8),
        layers = drop(list(
          if (style == "change") list(layer = "hline", yintercept = 0, linetype = "solid", colour = "grey60"),
          if (one) list(layer = "boxplot", data = "df", x = group, y = value, fill = group, width = 0.5,
                        alpha = 0.6, outlier.shape = "open_circle")
          else list(layer = "boxplot", data = "df", x = visit_label, y = value, fill = group, width = 0.7,
                    dodge = TRUE),
          if (one) list(layer = "jitter", data = "df", x = group, y = value, width = 0.12, alpha = 0.6),
          list(layer = "point", data = "sg", x = if (one) group else visit_label, y = "mean",
               group = if (!one) group, shape = "plus", size = if (one) 3 else 2, dodge = !one))))
    },
    scatter = {
      data <- data %||% "ADLB"; param <- param %||% "ALT"; group <- need_group()
      shift <- template == "scatter_shift"
      x <- x %||% "BASE"; y <- y %||% if (shift) "AVAL" else "CHG"
      join <- join_adsl %||% TRUE
      tfl_fig_design(
        template = template,
        data = drop(list(read(data), keep_param(param), if (join) join_step(group),
                         list(step = "filter", expr = sprintf("%s > 0 & !is.na(%s) & !is.na(%s)", visit, x, y)),
                         list(step = "filter", expr = if (!is.null(at_visit)) sprintf("%s == %s", visit_label, q(at_visit))
                                                      else sprintf("%s == max(%s)", visit, visit)))),
        plot = plot_of(x_label = if (shift) paste("Baseline", param) else paste(x, "of", param),
                       y_label = if (shift) paste("Post-baseline", param) else paste(y, "of", param),
                       colour_by = group, palette = "treatment", legend = "inside_tl"),
        layers = drop(list(
          if (shift) list(layer = "abline", intercept = 0, slope = 1, linetype = "dashed", colour = "grey50"),
          if (!shift && y %in% c("CHG", "PCHG")) list(layer = "hline", yintercept = 0, linetype = "solid", colour = "grey60"),
          list(layer = "point", data = "df", x = x, y = y, colour = group, size = 1.8, alpha = 0.8),
          if (!shift) list(layer = "smooth", data = "df", x = x, y = y, colour = group, method = "lm", se = FALSE))))
    },
    pk = {
      data <- data %||% "ADPC"; group <- need_group()
      value <- value %||% "AVAL"; time <- time %||% "NFRLT"
      join <- join_adsl %||% TRUE
      style <- sub("^pk_", "", template)
      log_y <- style != "mean"
      tfl_fig_design(
        template = template,
        data = drop(list(read(data), if (!is.null(param)) keep_param(param), if (join) join_step(group),
                         list(step = "filter", expr = sprintf("!is.na(%s)", value)),
                         if (log_y) list(step = "filter", expr = sprintf("%s > 0", value)))),
        stats = if (style != "individual") list(list(step = "summary", name = "sm", value = value,
                                                     by = paste(c(group, time), collapse = ", "),
                                                     interval = "sd", positive = log_y)),
        plot = plot_of(x_label = "Nominal time (h)", y_label = if (style == "individual") "Concentration" else "Mean (SD) concentration",
                       colour_by = group, palette = "treatment", legend = if (style == "individual") "none" else "inside",
                       y_log = log_y, facet_by = if (style == "individual") group),
        layers = if (style == "individual") list(
          list(layer = "line", data = "df", x = time, y = value, colour = group, group = id, alpha = 0.5),
          list(layer = "point", data = "df", x = time, y = value, colour = group, size = 0.8, alpha = 0.5))
        else list(
          list(layer = "line", data = "sm", x = time, y = "mean", colour = group),
          list(layer = "point", data = "sm", x = time, y = "mean", colour = group, size = 1.8),
          list(layer = "errorbar", data = "sm", x = time, colour = group, width = 0.3)))
    })
}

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

# the reference arm first: a relevel of the arm (the first level is the reference)
.forest_ref_derive <- function(group, ref) {
  sprintf("%s = factor(%s, levels = c(%s, setdiff(levels(factor(%s)), %s)))",
          group, group, q(ref), group, q(ref))
}

# a name as R writes it in c(): backticked when it is not a syntax name
.forest_name <- function(x) ifelse(make.names(x) == x, x, paste0("`", x, "`"))

# The code step of a forest plot: the rows to draw (the comparison arm, not
# the reference), their label, text and y; a subgroup whose model did not
# converge has no point (NE).  It keeps `est` only (a code step keeps its
# `out`): the bold headings' labels are a step of their own,
# .forest_labels_code()
.forest_est_code <- function(group, subgroups, comparison = NULL, n_by_arm = NULL,
                             subgroup_labels = NULL) {
  # the headings' text: a subgroup's label (the given, else the common ADaM
  # variables'), the variable's name when it has none
  lab <- .forest_sub_labels(subgroups, subgroup_labels)
  sub <- if (length(subgroups)) c(
    "    subgroup = case_when(",
    paste0(sprintf("      !is.na(%s) ~ %s", subgroups, q(subgroups)), ","),
    "      TRUE ~ \"All subjects\"",
    "    ),") else "    subgroup = \"All subjects\","
  lvl <- if (length(subgroups)) sprintf("coalesce(%s, \"All subjects\")",
                                        paste(subgroups, collapse = ", ")) else "\"All subjects\""
  # no arm chosen: every other arm, and each row says which
  if (is.null(comparison)) lvl <- sprintf("paste(%s, %s, sep = \": \")", lvl, group)
  paste(c(
    # the arm to show is an arm the model compared with the reference (the
    # reference has an estimate but no interval)
    if (!is.null(comparison)) c(
      sprintf("if (!%s %%in%% est[[%s]][!is.na(est$conf.low)]) {", q(comparison), q(group)),
      sprintf("  stop(\"forest_hr: `comparison` (%s) is the reference arm or not an arm of the data\",",
              comparison),
      "       call. = FALSE)",
      "}"),
    "est <- est |>",
    if (length(n_by_arm)) c(
      "  # each arm's events / subjects (its own row of the model), a column an arm",
      if (length(subgroups)) sprintf("  group_by(%s) |>", paste(subgroups, collapse = ", ")),
      "  mutate(",
      paste0(sprintf("    n_arm%d = sprintf(\"%%s/%%s\", first(n_event[%s == %s]), first(n_obs[%s == %s]))",
                     seq_along(n_by_arm), group, vapply(n_by_arm, q, ""), group,
                     vapply(n_by_arm, q, "")),
             c(rep(",", length(n_by_arm) - 1L), "")),
      "  ) |>",
      if (length(subgroups)) "  ungroup() |>"),
    "  # the reference arm has no interval; a subgroup whose model did not",
    "  # converge (no events in an arm) has no point: NE",
    "  filter(!is.na(conf.low)) |>",
    if (!is.null(comparison)) sprintf("  filter(%s == %s) |>", group, q(comparison)),
    "  mutate(",
    sub,
    sprintf("    level = %s,", lvl),
    "    ok = is.finite(estimate) & is.finite(conf.low) & is.finite(conf.high) &",
    "      conf.high < 1000,",
    "    txt = ifelse(ok, paste0(fmt_num(estimate, 2), \" (\", fmt_num(conf.low, 2),",
    "                            \", \", fmt_num(conf.high, 2), \")\"), \"NE\"),",
    "    across(c(estimate, conf.low, conf.high), ~ ifelse(ok, .x, NA))",
    "  )",
    if (length(subgroups)) c(
      "# a heading row above each subgroup's levels, the levels indented",
      if (length(lab)) c(
        "# (the headings read the subgroups' labels, a variable's name when it has none)",
        sprintf("sg_label <- c(%s)", paste(sprintf("%s = %s", vapply(names(lab), .forest_name, ""),
                                                   q(lab)), collapse = ", "))),
      "heads <- est |>",
      "  filter(subgroup != \"All subjects\") |>",
      "  distinct(subgroup) |>",
      if (length(lab)) "  mutate(level = coalesce(unname(sg_label[subgroup]), subgroup), head = TRUE)"
      else "  mutate(level = subgroup, head = TRUE)",
      "est <- est |>",
      "  mutate(head = FALSE) |>",
      "  bind_rows(heads) |>",
      "  arrange(factor(subgroup, levels = unique(est$subgroup)), desc(head)) |>",
      "  mutate(",
      "    label = ifelse(head | subgroup == \"All subjects\", level, paste0(\"    \", level)),",
      "    n = ifelse(head, \"\", as.character(n_obs)),",
      if (length(n_by_arm)) "    across(starts_with(\"n_arm\"), ~ ifelse(head, \"\", .x)),",
      "    txt = ifelse(head, \"\", txt),",
      "    y = rev(row_number())",
      "  )")
    else c(
      "est <- est |>",
      "  mutate(label = level, n = as.character(n_obs), y = rev(row_number()))")),
    collapse = "\n")
}

#' The analyses of a forest plot: the figure's own ARD
#'
#' A forest plot prints numbers -- the hazard ratio, its interval, N -- so
#' they are statistics of an ARD, computed by cards / cardx and traceable
#' in ARS, not fitted inside the figure program.  This gives the rows of
#' an ARD definition the plot needs: one analysis data (the parameter's
#' records of the population, the subgroup variables added from the
#' population's data) and one `custom` analysis per estimate -- a Cox
#' model of all subjects (`cardx::ard_regression()`), and one within each
#' subgroup variable (`cards::ard_strata()`).  `tfl_fig_template("forest_hr", group = )`
#' returns them as the design's attribute `analyses`; a study manager
#' writes them to the figure's ARD definition.
#'
#' @param data The time-to-event dataset (`ADTTE`).
#' @param param Its parameter (`PARAMCD`).
#' @param pop The population (analysis set), by its id or its flag
#'   (`FASFL`).  The analysis data is named `<data>_<population>_<param>`
#'   (`adtte_fas_os`), the population without its flag's `FL`: the rule
#'   tflplanner names a data by.
#' @param group The treatment variable; its first level is the reference.
#' @param ref The reference arm, put first by a relevel in the analysis
#'   data's `derive`; `NULL`: the first level (none derived).
#' @param subgroups The subgroup variables (of the population's data), a
#'   character vector or one string with `,` between them.
#' @param time,censor The time and the censoring variable (CNSR: 0 = the event,
#'   any other value a censoring).
#' @param id The analysis id of the overall estimate; a subgroup's is
#'   `<id>_<variable>`.
#' @return A list of two data frames, `analysis_data` and `analyses`, with
#'   the columns of those sheets they fill (no `output_id`).
#' @examples
#' tfl_fig_forest_analyses("ADTTE", "OS", "FASFL", "TRT01P", c("SEX", "AGEGR1"))$analyses
#' @export
tfl_fig_forest_analyses <- function(data = "ADTTE", param = "OS", pop = "FASFL",
                                    group = "TRT01P", subgroups = c("SEX", "AGEGR1"),
                                    time = "AVAL", censor = "CNSR", id = "HR",
                                    ref = NULL) {
  subgroups <- .split_vals(paste(subgroups, collapse = ", "))
  data_id <- gsub("[^a-z0-9_.]", "_", tolower(paste(data, sub("FL$", "", pop), param, sep = "_")))
  # the event as the KM figures write it: CNSR == 0
  model <- sprintf("survival::coxph(%s ~ %s, data = %%s)", .tte_surv(time, censor), group)
  # all subjects: the model under a name, then its ARD; within a subgroup,
  # the same inside ard_strata()
  # (the subjects the model leaves out without a word -- no arm, no time or
  # censoring flag -- are said, with their count)
  no_arm <- sprintf("is.na(data$%s)", group)
  said <- function(cond, id, text) paste0(
    "n_", id, " <- sum(", cond, ")\n",
    "if (n_", id, " > 0) {\n",
    "  warning(\"forest_hr: \", n_", id, ", \" subjects with ", text,
    " were left out of the Cox model\", call. = FALSE)\n",
    "}\n")
  all <- paste0(
    said(no_arm, "no_arm", sprintf("an empty or missing %s", group)),
    said(sprintf("!%s & (is.na(data$%s) | is.na(data$%s))", no_arm, time, censor),
         "no_time", sprintf("a missing %s or %s", time, censor)),
    "cox <- ", sprintf(model, "data"), "\n",
    "cardx::ard_regression(cox, exponentiate = TRUE)")
  reg <- function(d, in_ = "") paste0(
    "cardx::ard_regression(\n", in_, "  ", sprintf(model, d), ",\n", in_,
    "  exponentiate = TRUE\n", in_, ")")
  adata <- data.frame(
    data_id = data_id,
    from = toupper(data), population_id = pop, where = sprintf("PARAMCD == %s", q(param)),
    add = if (length(subgroups)) paste(subgroups, collapse = " | ") else NA_character_,
    stringsAsFactors = FALSE)
  if (!is.null(ref)) adata$derive <- .forest_ref_derive(group, ref)
  one <- function(aid, label, code) data.frame(
    analysis_id = aid, label = label, method = "custom", data = data_id, code = code,
    stringsAsFactors = FALSE)
  an <- rbind(
    one(id, "Hazard ratio, all subjects", all),
    do.call(rbind, lapply(subgroups, function(s) one(
      paste(id, s, sep = "_"), paste("Hazard ratio by", s),
      # (a blank or missing subgroup value is no subgroup)
      paste0("cards::ard_strata(\n  dplyr::filter(data, !is.na(", s, ")),\n  .strata = ", s,
             ",\n  .f = ~ ", reg(".x", "  "), "\n)")))))
  rownames(an) <- NULL
  list(analysis_data = adata, analyses = an)
}

# a content's items (a named plot's too) marked as coming from `from`
.fig_mark_from <- function(content, from) {
  if (inherits(content, "tfl_r")) return(content)
  lapply(content, function(it) {
    it$from <- from
    if (inherits(it, "tfl_plot")) it$items <- .fig_mark_from(it$items, from)
    it
  })
}

# The `plot:` keys of a figure design that its template reads itself, not
# figure settings: by the layer the key went to (.tpl_plot_routed)
.fig_plot_routed <- function(design) {
  ls <- Filter(is.list, design$layers %||% list())
  layout <- names(Filter(function(has) any(vapply(ls, has, NA)), .tpl_plot_routed_layer))
  as.character(unlist(.tpl_plot_routed[intersect(layout, names(.tpl_plot_routed))], use.names = FALSE))
}

# ---- a figure script's theme and legend terms, and its print method ----

pp_q_legends <- c("none", "right", "bottom", "top", "inside", "inside_tl", "inside_br", "inside_bl")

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

# The legend's justification at each inside position
pp_inside_just <- list(
  inside_tr = c(1, 1), inside_tl = c(0, 1), inside_br = c(1, 0), inside_bl = c(0, 0)
)

pp_q_legend <- function(legend, title_blank = TRUE) {
  if (!legend %in% pp_q_legends) {
    stop("`legend` must be one of: ", paste(pp_q_legends, collapse = ", "), call. = FALSE)
  }
  out <- if (legend == "none") {
    'theme(legend.position = "none")'
  } else if (grepl("^inside", legend)) {
    pos <- if (legend == "inside") "inside_tr" else legend
    j <- pp_inside_just[[pos]]
    sprintf(paste0("theme(\n",
                   "  legend.position        = \"inside\",\n",
                   "  legend.position.inside = %s,\n",
                   "  legend.justification   = %s,\n",
                   "  legend.background      = element_rect(colour = \"black\", fill = \"white\", linewidth = 0.3)",
                   # the legend's title in the same theme()
                   if (title_blank) ",\n  legend.title           = element_blank()",
                   "\n)"),
            vec_code(abs(j - 0.02)), vec_code(j))
  } else if (title_blank) {
    sprintf('theme(legend.position = "%s", legend.title = element_blank())', legend)
  } else {
    sprintf('theme(legend.position = "%s")', legend)
  }
  out
}

#' Code object of a figure script
#' @param x A `tfl_code` object.
#' @param ... Unused.
#' @return `x`, invisibly (the script is printed).
#' @export
print.tfl_code <- function(x, ...) {
  cat(x, sep = "\n\n")
  invisible(x)
}

pp_prep_adam <- function(adam) if (is.null(adam)) NULL else tfl_read_adam(adam)
