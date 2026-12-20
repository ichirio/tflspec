# A figure draft that tflplanner would refuse is an error at the draft check
# (tfl_check_spec()) too: the design tflplanner opens is the sheets' one (the
# template expanded, no template left), and a `plot:` key a template reads
# itself (the risk table's title) must pass its check, an unknown key not.

fig_routed_report <- function(plot = NULL, args = km_survival_args(by = "TRT01A"), id = "F-9-routed") {
  o <- tfl_set_report_set(tfl_output(id, "figure", label = "KM",
                  data = list(steps = list(list(step = "read", dataset = "ADTTE"),
                                           list(step = "param", value = "PFS"))),
                  template = c(list(name = "km"), args)), "SAF")
  if (length(plot)) o$plot <- plot
  o
}

# the design as tflplanner is given it: the sheets' one
fig_routed_planner_design <- function(o, d) {
  st <- tfl_read_study_spec(d)
  tfl_sheets_from_spec(st, stats::setNames(list(o), o$id), templates = "expand")$figures[[o$id]]
}

test_that("an unknown plot key is an error in the design check", {
  # a figure of the designer's own (no template)
  g <- spec_output("figure", "F-9-own", label = "own", content = list())
  g$plot <- list(bogus = 1)
  g$data <- list(steps = list(list(step = "read", dataset = "ADTTE")))
  expect_identical(tfl_check_fig_design(tflspec:::.fig_design_of_output(g))$problem,
                   "is not a figure setting")
  # risk_title with no template and no risk table to read it is no setting either
  g$plot <- list(risk_title = "x")
  expect_identical(tfl_check_fig_design(tflspec:::.fig_design_of_output(g))$field, "risk_title")
})
