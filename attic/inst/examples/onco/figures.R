# The onco example's figures, cut from make_specs.R and run_all.R (attic:
# the plot list and the quick figures are not in the package).

# ---- from make_specs.R
# ---- plot list -------------------------------------------------------------------
# One row a figure (the older sheet-based figure spec): its type and style,
# the parameter, the group, the population flag and its own arguments.
# tfl_fig_list_template() adds the sheets of styles and arguments, and
# reads the groups' values and colours from the data.  The KM plots draw
# AVAL in months: ADTTE is in months (AVALU), time_unit says the unit the
# figure uses and tte_time() converts to it.
source("prepare_data.R")     # the data, as the programs will read them
q <- function(x) paste0("'", x, "'")
plots <- df(
  plot_id = c("F-14-2-1", "F-14-2-2", "F-14-2-3", "F-14-2-4", "F-14-2-5", "F-14-2-6"),
  type    = c("km", "km", "forest", "waterfall", "swimmer", "individual"),
  style   = c("risk_table", "risk_table", "hr", "response", "full", "spider"),
  title   = c("Kaplan-Meier Plot of Progression-Free Survival",
              "Kaplan-Meier Plot of Overall Survival",
              "Progression-Free Survival: Hazard Ratio by Subgroup",
              "Best Percent Change from Baseline in Sum of Diameters",
              "Time on Treatment and Response, Confirmed Responders",
              "Percent Change from Baseline in Sum of Diameters over Time"),
  param   = c("PFS", "OS", "PFS", "BPCHG", NA, "SUMDIAM"),
  group   = c("TRT01P", "TRT01P", "ARMCMP", NA, NA, NA),
  pop     = c("ITTFL", "ITTFL", "ITTFL", "EFFFL", "RSPFL", "EFFFL"),
  legend  = NA,
  args    = c('time_unit = "months", x_by = 3',
              'time_unit = "months", x_by = 3',
              'subgroups = c("AGEGR1", "SEX", "ECOGBL", "REGION1")',
              'y_label = "Best change from baseline in sum of diameters (%)"',
              'events = c(Death = "DTHADY"), ongoing = c(EOTSTT = "ONGOING"), x_by = 3',
              'value = "PCHG"'))
names(adam) <- toupper(names(adam))
tfl_fig_list_template(adam, "spec/plot_list.xlsx", rows = plots)

# ---- from run_all.R
# 2c. one program per figure: they read the data as the other programs do,
#     and save the figure in output/
options(tflspec.data_expr = 'readRDS("data/adam/{ds}.rds")',
        tflspec.fig_path  = 'file.path("output", "{plot_id}.png")')
names(adam) <- toupper(names(adam))     # the groups' values and colours
tfl_fig_list_code(file.path("spec", "plot_list.xlsx"), adam = adam, dir = "programs")

