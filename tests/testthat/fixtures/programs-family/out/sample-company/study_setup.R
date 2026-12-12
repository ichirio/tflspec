# ============================================================================
#  Program    : programs/study_setup.R
#  What every ARD and report program of the study starts with (fig_setup.R
#  sources it too).  tflplanner writes it on every save: do not edit it.
#  The company's code is in company_setup.R and yours in study_user.R:
#  this file runs them, the company's first and yours last.
#  Its sections: common (every program), ARD (the ARD programs), page
#  (the report programs).  An ARD records the md5 of the common and ARD
#  sections, a report the whole file's.
#  Generated  : <masked>
# ============================================================================

# This file runs once per program run: a program sets the option
# tflplanner.run when it starts (and clears it at its end), and this
# file sourced again in that run (a figure report: its program, then
# fig_setup.R) is skipped, so the company's code and yours run once and
# what yours sets stays.  Sourced without a program's run (by hand, the
# Plot Designer, a preview), it runs each time.  To run it again by hand:
# rm(.tfl_free_ran)
.tfl_free <- c(company = "programs/company_setup.R", user = "programs/study_user.R")
.tfl_free_key <- paste(getwd(), getOption("tflplanner.run", NA))
.tfl_free_run <- is.null(getOption("tflplanner.run")) ||
  !identical(get0(".tfl_free_ran", envir = environment(), inherits = FALSE),
             .tfl_free_key)
if (.tfl_free_run) {

# ==== common: what every program uses =======================================

# ---- the company's code (company_setup.R)
if (file.exists(.tfl_free[["company"]])) source(.tfl_free[["company"]], local = environment())

# ---- the study: its folders, relative to the study folder (the programs
#      run from it), and what it is (study.yml)
# the data root: an official run copies the programs into its batch folder
# and reads the data where run_paths.R says (the study's data folders);
# anywhere else it is the study folder.  company_setup.R runs before these
# lines: company code cannot use path_adam, path_sdtm or path_other.
.tfl_data_root <- if (file.exists("run_paths.R")) { source("run_paths.R"); .tfl_data_root } else "."
path_adam         <- file.path(.tfl_data_root, "data/adam")
path_sdtm         <- file.path(.tfl_data_root, "data/sdtm")
path_other        <- file.path(.tfl_data_root, "data/other")
path_spec         <- "spec"
path_programs_ard <- "programs/ard"
path_programs_tfl <- "programs/tfl"
path_ard          <- "output/ard"
path_tfl          <- "output/tfl"
path_ard_import   <- "input/ard"
path_toc_import   <- "input/toc"
path_runs         <- "runs"
path_logs_preview <- "logs/preview"
path_docs         <- "docs"

study_id          <- "SAMPLE-01"
study_title       <- "Sample study (tflspec's oncology sample data)"
study_short_title <- NA_character_
study_compound    <- NA_character_
study_phase       <- NA_character_
study_description <- NA_character_

# ADaM levels: define_xml

# the study's rounding (every ARD and report program)
options(rtfreporter.rounding = "sas", cards.round_type = "round-half-up")

study <- list(adam_org = new.env(), adam = new.env())

# the study's code lists, by name (spec/defaults.yml codelists:, then its series')
study$codelists <- list(
  SEX = c(F = "Female", M = "Male"),
  AGEGR1 = c(`<65` = "<65 years", `>=65` = ">=65 years"),
  RACE = c(
    WHITE = "White",
    `BLACK OR AFRICAN AMERICAN` = "Black or African American",
    ASIAN = "Asian",
    `AMERICAN INDIAN OR ALASKA NATIVE` = "American Indian or Alaska Native",
    `NATIVE HAWAIIAN OR OTHER PACIFIC ISLANDER` = "Native Hawaiian or Other Pacific Islander",
    OTHER = "Other"
  ),
  ETHNIC = c(
    `HISPANIC OR LATINO` = "Hispanic or Latino",
    `NOT HISPANIC OR LATINO` = "Not Hispanic or Latino",
    `NOT REPORTED` = "Not Reported",
    UNKNOWN = "Unknown"
  )
)

# the study's ADaM metadata: each variable's code list, and the code lists
# (spec/defaults.yml adam_meta:)
study$adam_meta <- list(
  variables = tibble::tribble(
    ~dataset, ~variable, ~codelist,
    "ADSL",   "SEX",     "CL.SEX",
    "ADSL",   "AGEGR1",  "CL.AGEGR1",
    "ADSL",   "RACE",    "CL.RACE"
  ),
  codelists = tibble::tribble(
    ~codelist,   ~name,                ~value,                                      ~decode,  ~order,
    "CL.SEX",    "Sex",                "F",                                         "Female", 1L,
    "CL.SEX",    "Sex",                "M",                                         "Male",   2L,
    "CL.AGEGR1", "Pooled Age Group 1", "<65",                                       NA,       1L,
    "CL.AGEGR1", "Pooled Age Group 1", ">=65",                                      NA,       2L,
    "CL.RACE",   "Race",               "WHITE",                                     NA,       1L,
    "CL.RACE",   "Race",               "BLACK OR AFRICAN AMERICAN",                 NA,       2L,
    "CL.RACE",   "Race",               "ASIAN",                                     NA,       3L,
    "CL.RACE",   "Race",               "AMERICAN INDIAN OR ALASKA NATIVE",          NA,       4L,
    "CL.RACE",   "Race",               "NATIVE HAWAIIAN OR OTHER PACIFIC ISLANDER", NA,       5L,
    "CL.RACE",   "Race",               "OTHER",                                     NA,       6L
  )
)

# the study's input data, read when first used: study$adam_org (the ADaM as read,
# with the catalog's derive), study$adam (blanks as NA, then the levels of the code
# lists adam_meta maps to its variables; adam_levels: define_xml)
delayedAssign(
  "adsl",
  readRDS(file.path(path_adam, "adsl.rds")),
  assign.env = study$adam_org
)
delayedAssign(
  "adae",
  readRDS(file.path(path_adam, "adae.rds")),
  assign.env = study$adam_org
)
delayedAssign(
  "advs",
  readRDS(file.path(path_adam, "advs.rds")),
  assign.env = study$adam_org
)
delayedAssign(
  "adtte",
  readRDS(file.path(path_adam, "adtte.rds")),
  assign.env = study$adam_org
)
delayedAssign(
  "adsl",
  study$adam_org$adsl |>
    blank_as_na() |>
    set_levels(
      SEX = adam_codes("CL.SEX"),
      AGEGR1 = adam_codes("CL.AGEGR1"),
      RACE = adam_codes("CL.RACE")
    ),
  assign.env = study$adam
)
delayedAssign("adae", blank_as_na(study$adam_org$adae), assign.env = study$adam)
delayedAssign("advs", blank_as_na(study$adam_org$advs), assign.env = study$adam)
delayedAssign(
  "adtte",
  blank_as_na(study$adam_org$adtte),
  assign.env = study$adam
)

# (the objects the ARD, listing and figure programs read: study$adam's)
delayedAssign("adsl", study$adam$adsl)
delayedAssign("adae", study$adam$adae)
delayedAssign("advs", study$adam$advs)
delayedAssign("adtte", study$adam$adtte)

# the functions the programs call (tflplanner writes them); where this file
# runs (a program: the global environment; a preview: its own)
source("programs/study_helpers.R", local = environment())

# ---- the study's setup code (the study's Setup code)
# Setup code: runs first in every ARD and report program of this study.
# What every program needs: the packages, and the options the study shares.
library(cards)
library(dplyr)
library(rtfreporter)

# Warnings are printed as they happen, so the run's log shows where
options(warn = 1)

# ---- the series' own functions (the reports' templates call them by name)
# tflspec_v1 (package tflspecv1): the study's copy of its R/
for (.tfl_f in sort(list.files(file.path(path_spec, "series", "tflspec_v1", "R"), "[.][Rr]$", full.names = TRUE))) {
  source(.tfl_f, local = environment())
}

# ==== ARD: what the ARD programs use ========================================

# the study's own analysis functions (study key `source`)
source(file.path(path_programs_ard, "functions/ard_cv_geomean.R"))

# statistics cards does not compute itself (company standards)
tfl_stats <- list(
  se = function(x) sd(x) / sqrt(length(x)),
  mean_lcl = function(x) {
    mean(x) - qt(0.975, length(x) - 1) * sd(x) / sqrt(length(x))
  },
  mean_ucl = function(x) {
    mean(x) + qt(0.975, length(x) - 1) * sd(x) / sqrt(length(x))
  }
)

# each statistic's format (company standards), as cards' fmt_fun takes
# it: an integer is that many decimals, label_round(1, scale = 100) a
# proportion as a percent
fmt_default <- list(
  N = 0L,
  mean = 1L,
  sd = 2L,
  median = 1L,
  p25 = 1L,
  p75 = 1L,
  min = 0L,
  max = 0L,
  se = 2L,
  var = 2L,
  cv = 1L,
  range = 0L,
  iqr = 1L,
  sum = 0L,
  p5 = 1L,
  p10 = 1L,
  p90 = 1L,
  p95 = 1L,
  mean_lcl = 1L,
  mean_ucl = 1L,
  geo_mean = 2L,
  geo_sd = 2L,
  geo_cv = 1L,
  geo_lcl = 2L,
  geo_ucl = 2L,
  log_mean = 3L,
  log_sd = 3L,
  n = 0L,
  p = label_round(1, scale = 100),
  n_cum = 0L,
  p_cum = label_round(1, scale = 100),
  N_obs = 0L,
  N_miss = 0L,
  N_nonmiss = 0L,
  p_miss = label_round(1, scale = 100),
  p_nonmiss = label_round(1, scale = 100),
  estimate = 2L,
  conf.low = 2L,
  conf.high = 2L,
  std.error = 3L,
  estimate1 = 2L,
  estimate2 = 2L,
  statistic = 2L,
  parameter = 1L,
  p.value = fmt_pvalue,
  conf.level = 2L,
  n.risk = 0L,
  n.event = 0L
)

# the files each ARD is built with, recorded with it (save_ard(): of
# this file its common and ARD sections, setup_md5(); tflplanner compares)
options(tflspec.ard_sources = c(
  company = "programs/company_setup.R",
  setup = "programs/study_setup.R",
  user = "programs/study_user.R"))

# ==== page: what the report programs use ====================================

options(
  rtfreporter.font = "Courier New",
  rtfreporter.font_size_half_points = 18
)
options(
  rtfreporter.tokens = list(
    STUDY_ID = "SAMPLE-01",
    STUDY_TITLE = "Sample study (tflspec's oncology sample data)",
    STUDY_COMPOUND = "Drug X",
    STUDY_PHASE = "2",
    STUDY_DESCRIPTION = "The sample study of tflplanner: tflspec's simulated oncology study XYZ-ONC-01 (Drug X vs Control); one study ARD and tables, a listing and a figure made from it."
  )
)
header_small_a4 <- rtf_header(
  list(
    c(l = "Sample Pharma (tflplanner sample)", r = "DRAFT"),
    c(
      l = "Protocol: SAMPLE-01 (tflspec's oncology sample data)",
      r = "Page {PAGE} of {TOTAL_PAGES}"
    ),
    c(c = ""),
    c(c = "{OUTPUT_LABEL}"),
    c(c = "{OUTPUT_TITLE}"),
    c(c = "({OUTPUT_POPULATION})")
  ),
  drop_empty_rows = TRUE
)
footer_small_a4 <- rtf_footer(
  list(
    c(l = "Source: tflspec's oncology sample study XYZ-ONC-01 (simulated ADaM data; not real patients)."),
    c(l = "{PROGRAM}       Generated on: {DATETIME}")
  )
)
header_small_letter <- rtf_header(
  list(
    c(l = "Sample Pharma (tflplanner sample)", r = "DRAFT"),
    c(
      l = "Protocol: SAMPLE-01 (tflspec's oncology sample data)",
      r = "Page {PAGE} of {TOTAL_PAGES}"
    ),
    c(c = ""),
    c(c = "{OUTPUT_LABEL}"),
    c(c = "{OUTPUT_TITLE}"),
    c(c = "({OUTPUT_POPULATION})")
  ),
  drop_empty_rows = TRUE
)
footer_small_letter <- rtf_footer(
  list(
    c(l = "Source: tflspec's oncology sample study XYZ-ONC-01 (simulated ADaM data; not real patients)."),
    c(l = "{PROGRAM}       Generated on: {DATETIME}")
  )
)
header_standard_a4 <- rtf_header(
  list(
    c(l = "Sample Pharma (tflplanner sample)", r = "DRAFT"),
    c(
      l = "Protocol: SAMPLE-01 (tflspec's oncology sample data)",
      r = "Page {PAGE} of {TOTAL_PAGES}"
    ),
    c(c = ""),
    c(c = "{OUTPUT_LABEL}"),
    c(c = "{OUTPUT_TITLE}"),
    c(c = "({OUTPUT_POPULATION})")
  ),
  drop_empty_rows = TRUE
)
footer_standard_a4 <- rtf_footer(
  list(
    c(l = "Source: tflspec's oncology sample study XYZ-ONC-01 (simulated ADaM data; not real patients)."),
    c(l = "{PROGRAM}       Generated on: {DATETIME}")
  )
)
header_standard_letter <- rtf_header(
  list(
    c(l = "Sample Pharma (tflplanner sample)", r = "DRAFT"),
    c(
      l = "Protocol: SAMPLE-01 (tflspec's oncology sample data)",
      r = "Page {PAGE} of {TOTAL_PAGES}"
    ),
    c(c = ""),
    c(c = "{OUTPUT_LABEL}"),
    c(c = "{OUTPUT_TITLE}"),
    c(c = "({OUTPUT_POPULATION})")
  ),
  drop_empty_rows = TRUE
)
footer_standard_letter <- rtf_footer(
  list(
    c(l = "Source: tflspec's oncology sample study XYZ-ONC-01 (simulated ADaM data; not real patients)."),
    c(l = "{PROGRAM}       Generated on: {DATETIME}")
  )
)

# what was made, with which study setup, and -- a figure printing an
# ARD's numbers -- from which definition of that ARD (tflplanner reads it);
# `empty`: TRUE when the report has no rows (the official run notes it)
record_report <- function(output_id, ard = "", empty = NA) {
  sf <- "output/tfl/report_status.csv"
  setup <- paste0(paste(unname(tools::md5sum(Filter(file.exists, c("programs/company_setup.R", "programs/study_setup.R", "programs/study_user.R",
      sort(list.files(file.path(path_spec, "series", "tflspec_v1", "R"), "[.][Rr]$", full.names = TRUE)))))),
                 collapse = "+"), "|")
  row <- data.frame(output_id = output_id,
                    built = format(Sys.time(), "%Y-%m-%d %H:%M:%S"),
                    setup = setup,
                    ard = ard,
                    empty = if (isTRUE(empty)) "TRUE" else if (isFALSE(empty)) "FALSE" else "",
                    stringsAsFactors = FALSE)
  dir.create(dirname(sf), recursive = TRUE, showWarnings = FALSE)
  st <- if (file.exists(sf)) utils::read.csv(sf, colClasses = "character")
  if (!is.null(st) && nrow(st)) {
    for (k in setdiff(names(row), names(st))) st[[k]] <- ""
    row <- rbind(st[st$output_id != output_id, names(row), drop = FALSE], row)
  }
  utils::write.csv(row, sf, row.names = FALSE)
  invisible(output_id)
}

# ---- a report of your own code: its `content` as rtfreporter takes it
# (a ggplot becomes a figure; what is not a ggplot, an rtfplot, a table_plan,
# a data frame or rtftable pages, or a list of them, stops, saying which item)
report_content <- function(x, id = NULL) {
  ok <- function(p) is.data.frame(p) ||
    inherits(p, c("rtftable", "rtfplot", "ggplot", "table_plan"))
  fig <- function(p) if (inherits(p, "ggplot")) rtfplot(p) else p
  one <- ok(x)
  items <- if (one) list(x) else if (is.list(x)) x else list(x)
  for (i in seq_along(items)) if (!ok(items[[i]])) {
    msg <- sprintf("%s`content`%s is %s: make it a ggplot, an rtfplot, a table_plan, a data frame or rtftable pages (or a list of them).",
                   if (length(id)) paste0(id, ": ") else "",
                   if (one || !is.list(x)) "" else sprintf(" (item %d)", i),
                   class(items[[i]])[1L])
    stop(structure(class = c("tfl_content_contract", "error", "condition"),
                   list(message = msg, call = NULL)))
  }
  if (one) fig(x) else lapply(items, fig)
}

# ---- a data step of your own code: it left a data frame
report_data <- function(x, what = "data") {
  if (!is.data.frame(x)) {
    stop(sprintf("The data step's code leaves `%s` as %s: make it a data frame.",
                 what, class(x)[1L]), call. = FALSE)
  }
  x
}

# ---- your code (study_user.R)
if (file.exists(.tfl_free[["user"]])) source(.tfl_free[["user"]], local = environment())
.tfl_free_ran <- .tfl_free_key
}
