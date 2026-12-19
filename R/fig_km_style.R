# ---- Kaplan-Meier: the figure style readers and the `plot:` keys read by layout -------
# (moved out of tpl_fig_km.R, tflspec#1340 A1: the study references and the
# figure design check use them)

# The figure style standard's keys a parameter takes its study value from
# (tfl_param(study = "km.<key>")); TRUE: a number
.tpl_km_style_keys <- c(censor_shape = FALSE, censor_size = TRUE, censor_stroke = TRUE,
                        median_linetype = FALSE, median_colour = FALSE,
                        median_line_width = TRUE, risk_title = FALSE, risk_height = TRUE,
                        text_size = TRUE, line_width = TRUE, y_by = TRUE, base_size = TRUE,
                        theme = FALSE)

# The company's figure style (options(tflspec.fig_style =)): a km key's
# value when it is not tflspec's own (NULL: the template's default, the
# same).  Read for a `km.<key>` reference until the Kaplan-Meier batch moves
# these to the study's own copy (`figure_style.km.<key>`, .tpl_fig_style_read()).
.tpl_km_style_value <- function(key) {
  if (!key %in% names(.tpl_km_style_keys)) return(NULL)
  v <- .fs_get(key, "km")
  if (is.na(v) || identical(v, .fs_get(key, "km", .fig_style_builtin()))) return(NULL)
  if (.tpl_km_style_keys[[key]]) as.numeric(v) else v
}

# The keys the types read from `plot:` (risk_title): not figure settings
.tpl_km_plot_routed <- "risk_title"
# The keys a figure template reads from the report's `plot:`, by layout.  The
# figure design a template makes (tfl_sheets_from_spec(): what tflplanner
# opens) has no template any more, only the layer the key went to, so the
# design check (.fig_plot_routed()) takes a key by the template's layout or,
# without the template, by that layer (`km`: the risk table, drawn by risk_table
# or ggsurvfit's add_risktable).
.tpl_plot_routed <- list(km = .tpl_km_plot_routed)
.tpl_plot_routed_layer <- list(km = function(l) {
  identical(l$layer, "risk_table") ||
    (identical(l$layer, "call") && identical(l$fn, "add_risktable"))
})
