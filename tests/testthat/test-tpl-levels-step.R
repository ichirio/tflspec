# orr's `by_levels` are the arms' code list of the template (the data step
# puts the arms in that order), which the report's own list for the column
# wins over.  ae_max_grade orders its grades on the table through the plan
# (cards' hierarchical ARD sorts them alphabetically).  shift's `levels` stay
# a plan_levels(): a code list would stop the program on a value it lacks.

lvs_study <- function(root, data = c("adsl", "adlb")) {
  d <- file.path(root, "study")
  dir.create(file.path(d, "adam"), recursive = TRUE)
  for (x in data) {
    haven::write_xpt(tflspec:::.ai_chr(getExportedValue("tflspec", x)),
                     file.path(d, "adam", paste0(x, ".xpt")))
  }
  .test_study_init(d, adam = "adam", study_id = "LV-1")
  copy_series_templates(d, series = "tflspec_v1")
  d
}

lvs_report <- function(d, name, args, population = "SAF", codelists = list()) {
  f <- file.path(d, "spec", "outputs", "T-LV.yml")
  tfl_write_output(tfl_set_report_set(tfl_output("T-LV", "table",
                              codelists = codelists, template = c(list(name = name), args)), population), f)
  st <- tfl_read_study_spec(d)
  ard <- suppressMessages(tfl_build_ard(st, output_id = "T-LV", dir = d, save = FALSE))
  list(st = st, ard = ard, ro = tfl_resolve_output(tfl_read_output(f), st),
       code = tfl_ard_code(st, output_id = "T-LV"))
}

# the first value of a list cell
lvs_chr <- function(z) as.character(unlist(z))[1L]

# the levels of a variable in the order the ARD has them
lvs_seen <- function(ard, var) {
  v <- ard[ard$variable == var & ard$stat_name == "n", ]
  unique(vapply(v$variable_level, lvs_chr, ""))
}

lvs_table <- function(r) {
  t <- as.data.frame(suppressMessages(rtfreporter::plan_apply(
    suppressMessages(tfl_content_run(r$ro, r$ard)), "table")))
  t[] <- lapply(t, function(v) if (is.factor(v)) as.character(v) else v)
  t
}

lvs_skip <- function() {
  skip_on_cran()
  skip_if_not_installed("haven")
  skip_if_not_installed("cards")
  skip_if_not_installed("dplyr")
  skip_if_not_installed("rtfreporter")
}

test_that("ae_max_grade: the maximum by grade_levels, the grades shown in that order", {
  lvs_skip()
  # the list's last grade is the highest: here SEVERE is the lowest
  lv <- c("SEVERE", "MODERATE", "MILD")
  r <- lvs_report(lvs_study(withr::local_tempdir(), c("adsl", "adae")), "ae_max_grade",
                  list(population = "SAF", grade_levels = lv))
  t <- lvs_table(r)
  # (the labels of the Any TEAE block's rows: the overall row, then the grades)
  lab <- t$label[t$group1 == "Any TEAE"]
  expect_identical(lab[!is.na(lab)], lv)
  # the highest record of a subject is the one latest in the list
  ae <- tflspec::adae[tflspec::adae$SAFFL == "Y" & tflspec::adae$TRTEMFL == "Y", ]
  top <- tapply(match(ae$AESEV, lv), ae$USUBJID, max)
  v <- r$ard[r$ard$variable == "AESEV" & r$ard$stat_name == "n", ]
  on_all <- vapply(v$group2_level, function(z) identical(lvs_chr(z), "Any TEAE"), NA)
  got <- vapply(lv, function(g) {
    k <- on_all & vapply(v$variable_level, function(z) identical(lvs_chr(z), g), NA)
    sum(unlist(v$stat[k]))
  }, 0)
  expect_identical(unname(as.integer(got)), as.integer(table(factor(lv[top], levels = lv))))
})
