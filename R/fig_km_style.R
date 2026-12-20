# ---- Kaplan-Meier: the `plot:` keys read by layout -------
# (moved out of tpl_fig_km.R, tflspec#1340 A1: the study references and the
# figure design check use them)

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
