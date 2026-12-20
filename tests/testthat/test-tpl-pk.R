# pk_conc: PK concentrations by subject with their summary below (#565),
# from a study's data and ARD (the template-study rule)

pk_study <- function(root) {
  d <- file.path(root, "study")
  dir.create(file.path(d, "adam"), recursive = TRUE)
  sl <- tflspec::adsl
  pc <- pk_adpc(sl)
  for (x in list(list("adsl", sl), list("adpc", pc))) {
    haven::write_xpt(tflspec:::.ai_chr(x[[2L]]), file.path(d, "adam", paste0(x[[1L]], ".xpt")))
  }
  .test_study_init(d, adam = "adam", study_id = "PK-1")
  copy_series_templates(d, series = "tflspec_v1")
  list(dir = d, adpc = pc)
}

pk_report <- function(d, args) {
  f <- file.path(d, "spec", "outputs", "T-PK.yml")
  tfl_write_output(tfl_set_report_set(tfl_output("T-PK", "table",
                              template = c(list(name = "pk_conc"), args)), "SAF"), f)
  st <- tfl_read_study_spec(d)
  ro <- tfl_resolve_output(tfl_read_output(f), st)
  objs <- tflspec:::.parts_objects(ro, st, dir = d)
  list(ro = ro, objs = objs, plan = suppressMessages(tfl_content_run(ro, objs)))
}

test_that("pk_conc on a study: each subject's values, BLQ, and the summary's N and mean", {
  skip_on_cran()
  skip_if_not_installed("haven")
  skip_if_not_installed("cards")
  skip_if_not_installed("rtfreporter")
  skip_if_not(exists(tflspec:::.spec_part$fn, envir = asNamespace("rtfreporter")),
              "rtfreporter without the parts verb")
  s <- pk_study(withr::local_tempdir())
  r <- pk_report(s$dir, list(population = "SAF", blq = "BLQFL == \"Y\""))
  t <- as.data.frame(suppressMessages(rtfreporter::plan_apply(r$plan, "table")))
  t[] <- lapply(t, function(v) if (is.factor(v)) as.character(v) else v)
  vals <- intersect(pk_times, names(t))
  # the time points in ATPTN's order, not the records' or by name
  expect_identical(vals, pk_times)
  pc <- s$adpc
  one <- pc[pc$USUBJID == pc$USUBJID[1L], ]
  lab <- sprintf("%s/%s/%s", one$USUBJID[1L], one$AGE[1L], one$SEX[1L])
  row <- t[t$row_label == lab, , drop = FALSE]
  expect_identical(nrow(row), 1L)
  # a value to 3 significant digits; Pre-Dose (BLQ) printed BLQ
  v1 <- one$AVAL[one$ATPT == "1 hr"]
  expect_identical(row[["1 hr"]], formatC(signif(v1, 3), digits = 3, format = "fg", flag = "#"))
  expect_identical(row[["Pre-Dose"]], "BLQ")
  # the summary under the subjects: N and the mean of the non-missing values
  # (the statistics' labels indented)
  lbl <- trimws(gsub(" ", " ", t$row_label, fixed = TRUE))
  expect_true("Summary Statistics" %in% lbl)
  arm <- one$TRT01A[1L]
  grp <- t$TRT01A == arm
  at <- pc[pc$TRT01A == arm & pc$ATPT == "2 hr" & !is.na(pc$AVAL), "AVAL"]
  n_row <- which(grp & lbl == "N")
  m_row <- which(grp & lbl == "Mean")
  expect_length(n_row, 1L)
  expect_identical(t[n_row, "2 hr"], as.character(length(at)))
  expect_identical(t[m_row, "2 hr"], formatC(signif(mean(at), 4), digits = 4, format = "fg", flag = "#"))
  # a time point where some samples are BLQ (missing): N counts the others
  at24 <- pc[pc$TRT01A == arm & pc$ATPT == "24 hr" & !is.na(pc$AVAL), "AVAL"]
  expect_identical(t[n_row, "24 hr"], as.character(length(at24)))
})

test_that("a pk_conc report's widths are the style's: its plan_columns is in the resolved report", {
  skip_on_cran()
  skip_if_not_installed("haven")
  skip_if_not_installed("cards")
  skip_if_not_installed("rtfreporter")
  skip_if_not(exists(tflspec:::.spec_part$fn, envir = asNamespace("rtfreporter")),
              "rtfreporter without the parts verb")
  s <- pk_study(withr::local_tempdir())
  r <- pk_report(s$dir, list(population = "SAF", blq = "BLQFL == \"Y\"", split_at = "4 hr"))
  # style_table's plan_columns (40 / 18, canon 12-06) is in the resolved
  # report, so a report writes none of its own (the style's fixed widths win
  # over "auto")
  pc <- Filter(function(it) identical(it$fn, "plan_columns"), r$ro$content)
  expect_length(pc, 1L)
  expect_equal(pc[[1L]]$args$widths, list(row_label = 40, .values = 18))
})
