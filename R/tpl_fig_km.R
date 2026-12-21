# ---- km: the Kaplan-Meier layout ------------------------------------------------
# (registered at the end of tpl_registry.R, with the other figure templates)
#
# One layout, `km`: the curves, the censor marks, the confidence interval
# (bands, or bars at the axis's times), the number at risk, the median's
# line and the log-rank p-value -- each an argument.  A report writes its own
# form arguments (y_type, median_line, risk_table, ci, pvalue, censor_marks,
# legend ...) and its own data stage (`data:` steps; the time's unit is the
# call's step).  A report's own layers go after the call with `+`.  FDA STF
# Figures 1, 4 and 13 are report definitions on km (inst/extdata/report-definitions/).

# The arguments the call takes that are the figure's settings (`plot:`)
# by the same name: a report's own `plot:` value of one is written as the
# argument in its program
.tpl_km_plot_args <- c("title", "x_label", "y_label", "axis_title_width", "legend", "theme",
                       "base_size", "palette")

# The look: the figure style standard's (tfl_param(study = "km.<key>")),
# not a report type's arguments.  A report's `plot:` sets the figure
# settings among them: theme, palette and base_size (the plot's arguments,
# .tpl_km_plot_args) and risk_title (the risk table's title); the others
# are the study's figure style, or the report's own `+` layers.
.tpl_km_look <- c("censor_shape", "censor_size", "censor_stroke", "median_linetype",
                  "median_colour", "median_linewidth", "risk_title", "risk_height", "risk_size",
                  "linewidth", "palette", "theme", "base_size", "ci_alpha")

# What a report's `plot:` does not reach of the look: the look less the
# figure's own settings (.fig_plot_fields(): theme, palette, base_size) and
# the keys the types read from `plot:` (risk_title, .tpl_km_plot_routed).
# tfl_resolve_output() warns of them (.tpl_plot_unused()); the second is
# what each one is, for the warning's text.  Both are derived from the
# look, so a key added to it is in the warning until a test says what it is.
.tpl_km_look_what <- c(
  censor_shape = "its censor marks' shape", censor_size = "its censor marks' size",
  censor_stroke = "its censor marks' stroke", median_linetype = "its median line's linetype",
  median_colour = "its median line's colour", median_linewidth = "its median line's width",
  risk_height = "its risk table's height", risk_size = "its risk table's text size",
  linewidth = "its curves' line width", ci_alpha = "its confidence band's transparency")
