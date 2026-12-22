# A report renames a template's data row with `new_id:` (spec 1-10-17-3, SR1361;
# tflspec#1383 item E): in place, the other keys of the entry apply, what still
# reads the old id is a check error naming the new one

drn_study <- function(adae = NULL) {
  d <- file.path(withr::local_tempdir(.local_envir = parent.frame()), "study")
  dir.create(file.path(d, "adam"), recursive = TRUE)
  haven::write_xpt(tflspec:::.ai_chr(tflspec::adsl), file.path(d, "adam", "adsl.xpt"))
  if (!is.null(adae)) haven::write_xpt(tflspec:::.ai_chr(adae), file.path(d, "adam", "adae.xpt"))
  .test_study_init(d, adam = "adam", study_id = "DRN-1")
  file.copy(test_path("fixtures", "ai-init", "series"), file.path(d, "spec"), recursive = TRUE)
  dir.create(file.path(d, "spec", "outputs"), showWarnings = FALSE)
  d
}

drn_write <- function(d, id, data, tpl = "tflspec_v1/t_hierarchy") {
  writeLines(c(paste("id:", id), "kind: table", "label: Rename", "template:", paste("  name:", tpl),
               "  population: SAF", "  by: TRT01A", "  from: ADAE", "  hierarchy: [AEBODSYS, AEDECOD]",
               "data:", data),
             file.path(d, "spec", "outputs", paste0(id, ".yml")))
}

drn_resolve <- function(d, id) {
  tfl_template_resolve(tfl_read_output(file.path(d, "spec", "outputs", paste0(id, ".yml"))),
                       study = d)
}

drn_ids <- function(r) vapply(r$ard$analysis_data, function(e) e$id, "")

test_that("new_id renames the template's row in place; the entry's other keys apply", {
  skip_if_not_installed("haven")
  d <- drn_study()
  drn_write(d, "T-1", "  - {id: adsl_sub, new_id: my_adsl, where: !r AGE >= 65}")
  r <- drn_resolve(d, "T-1")
  expect_identical(drn_ids(r), c("my_adsl", "rec_sub"))
  row <- r$ard$analysis_data[[1L]]
  expect_match(as.character(row$where), "AGE >= 65", fixed = TRUE)
  expect_identical(as.character(row$population), "SAF")  # the template's {population} still fills
  expect_false("new_id" %in% names(row))
  expect_identical(attr(r, "renamed"), c(adsl_sub = "my_adsl"))
  # no new_id: the same rows as before, nothing recorded
  drn_write(d, "T-0", "  - {id: adsl_sub, where: !r AGE >= 65}")
  r0 <- drn_resolve(d, "T-0")
  expect_identical(drn_ids(r0), c("adsl_sub", "rec_sub"))
  expect_null(attr(r0, "renamed"))
})

test_that("new_id: a new_id of the row's own id changes nothing", {
  skip_if_not_installed("haven")
  d <- drn_study()
  drn_write(d, "T-1", "  - {id: adsl_sub, new_id: adsl_sub}")
  expect_identical(drn_ids(drn_resolve(d, "T-1")), c("adsl_sub", "rec_sub"))
})

test_that("new_id errors: another row's id, a row not the template's, not an id", {
  skip_if_not_installed("haven")
  d <- drn_study()
  drn_write(d, "T-1", "  - {id: adsl_sub, new_id: rec_sub}")
  expect_error(drn_resolve(d, "T-1"), "`new_id: rec_sub` (of `adsl_sub`) is the id of another data row", fixed = TRUE)
  drn_write(d, "T-2", c("  - {id: adsl_sub, new_id: b}", "  - {id: b, from: ADSL}"))
  expect_error(drn_resolve(d, "T-2"), "is the id of another data row", fixed = TRUE)
  drn_write(d, "T-3", "  - {id: my_own, new_id: other}")
  expect_error(drn_resolve(d, "T-3"), "`new_id: other` is on `id: my_own`, which is no row of the template", fixed = TRUE)
  drn_write(d, "T-4", "  - {id: adsl_sub, new_id: 'My Id'}")
  expect_error(drn_resolve(d, "T-4"), "`new_id: My Id` is not an id", fixed = TRUE)
})

test_that("rows over a rename: the old id is a check error naming the new one, all at once", {
  skip_if_not_installed("haven")
  d <- drn_study()
  drn_write(d, "T-1", "  - {id: adsl_sub, new_id: my_adsl}")
  p <- tfl_check_spec(d, adam = FALSE)
  e <- p[p$level == "error" & p$part == "template" & p$output_id == "T-1", , drop = FALSE]
  expect_true("tflspec_v1/t_hierarchy: data: rec_sub: subjects_in" %in% e$item)
  expect_true(any(grepl("`subjects_in: adsl_sub` names no data row.*the row was renamed to `my_adsl`", e$message)))
  # (the template's other readers of the old id are listed in the same run)
  expect_gt(nrow(e), 1L)
  # the renamed row's readers written anew: no error
  drn_write(d, "T-2", c("  - {id: adsl_sub, new_id: my_adsl}", "  - {id: rec_sub, subjects_in: my_adsl}"))
  p <- tfl_check_spec(d, adam = FALSE)
  e2 <- p[p$level == "error" & p$part == "template" & p$output_id == "T-2", , drop = FALSE]
  expect_false("tflspec_v1/t_hierarchy: data: rec_sub: subjects_in" %in% e2$item)
})

test_that("a records row with no subjects_in follows the renamed subjects row; code naming the old id is an error", {
  rows <- list(list(id = "adsl_sub", from = "ADSL"), list(id = "rec_sub", from = "ADAE"),
               list(id = "rec2", from = "ADAE", subjects_in = "none"), list(id = "sub2", from = "ADSL"),
               list(id = "rec3", from = "rec_sub"))
  rows[[1L]]$id <- "my_adsl"
  out <- tflspec:::.data_rows_subjects_follow(rows, c(my_adsl = "adsl_sub"))
  expect_identical(out[[2L]]$subjects_in, "my_adsl")
  expect_identical(out[[3L]]$subjects_in, "none")
  expect_null(out[[4L]]$subjects_in)   # a subject-level row
  expect_null(out[[5L]]$subjects_in)   # made from a row above
  # (another rename, or none: the rows as they are)
  expect_identical(tflspec:::.data_rows_subjects_follow(rows, c(x = "other")), rows)
  e <- structure(list(ard = list(analysis_data = list(
    list(id = "my_adsl", from = "ADSL"),
    list(id = "rec_sub", from = "ADAE", where = tfl_r("USUBJID %in% adsl_sub$USUBJID"))),
    analyses = list(list(id = "n", method = "categorical", data = "my_adsl", denominator = "adsl_sub")))),
    renamed = c(adsl_sub = "my_adsl"))
  r <- tflspec:::.tpl_dangling_rows(e, "T", "tpl")
  expect_setequal(r$item, c("tpl: data: rec_sub: R", "tpl: analysis: n: denominator"))
  expect_true(all(grepl("renamed to `my_adsl`", r$message, fixed = TRUE)))
})

# The data rows of a report's ARD program, run: the rows a report's `rec_sub`
# and subjects row have.  The study's ADAE has 20 records of 5 subjects the
# analysis set (SAF) leaves out; the template's rec_sub writes no subjects_in
# (the blank default: the subjects of the analysis set); no `add`, which the
# program would refuse without the subjects row
drn_counts <- function(d, id, data) {
  writeLines(c(paste("id:", id), "kind: table", "label: Counts", "template:", "  name: tflspec_v1/t_hierarchy",
               "  population: SAF", "  from: ADAE", "  by: TRT01A", "  hierarchy: [AEBODSYS, AEDECOD]",
               sprintf("  col_header_n_data: %s", data[[1L]]), "data:", data[[2L]]),
             file.path(d, "spec", "outputs", paste0(id, ".yml")))
  sh <- suppressMessages(tfl_sheets_from_yaml(d, templates = "expand"))
  code <- tfl_ard_code(tfl_ard_spec(sh$ard), output_id = id, save = FALSE, part = "body")
  at <- c(grep("^# ---- data ----", code), grep("^# ---- analyses ----", code))
  env <- new.env(parent = asNamespace("dplyr"))
  env$adae <- haven::read_xpt(file.path(d, "adam", "adae.xpt"))
  env$adsl <- haven::read_xpt(file.path(d, "adam", "adsl.xpt"))
  env$blank_as_na <- function(x) x
  for (e in parse(text = code[(at[1L] + 1L):(at[2L] - 1L)])) eval(e, env)
  c(subjects = nrow(env[[if (identical(data[[1L]], "adsl_sub")) "adsl_sub" else "my_adsl"]]), records = nrow(env$rec_sub))
}

test_that("a blank subjects_in keeps the same subjects after the rename: the same counts, and not without the follow step", {
  skip_if_not_installed("haven")
  adsl <- tflspec::adsl
  ae <- tflspec::adae
  out <- adsl$USUBJID[adsl$SAFFL != "Y"][1:5]
  ae$USUBJID[1:20] <- rep(out, 4)
  d <- drn_study(ae)
  tf <- file.path(d, "spec", "series", "tflspec_v1", "templates", "t_hierarchy.yml")
  x <- readLines(tf)
  writeLines(x[!grepl("^    (subjects_in: adsl_sub|add: \\[\"[{]by[}]\"\\])$", x)], tf)
  saf <- sum(ae$USUBJID %in% adsl$USUBJID[adsl$SAFFL == "Y"])
  expect_lt(saf, nrow(ae))
  # (no rename: the default keeps the analysis set's records)
  base <- drn_counts(d, "T-0", list("adsl_sub", "  - {id: adsl_sub, where: !r AGE >= 0}"))
  expect_identical(unname(base[["records"]]), saf)
  # (renamed: the same subjects, the same records)
  ren <- drn_counts(d, "T-1", list("my_adsl", "  - {id: adsl_sub, new_id: my_adsl, where: !r AGE >= 0}"))
  expect_identical(ren[["subjects"]], base[["subjects"]])
  expect_identical(ren[["records"]], base[["records"]])
  # (the follow step off: every record, the counts differ: the test can fail)
  testthat::local_mocked_bindings(.data_rows_subjects_follow = function(rows, renamed) rows, .package = "tflspec")
  off <- drn_counts(d, "T-2", list("my_adsl", "  - {id: adsl_sub, new_id: my_adsl, where: !r AGE >= 0}"))
  expect_identical(unname(off[["records"]]), nrow(ae))
  expect_gt(off[["records"]], ren[["records"]])
})

test_that("new_id is a key of a data row in a file and a sheet, as the user wrote it", {
  skip_if_not_installed("haven")
  d <- drn_study()
  drn_write(d, "T-1", "  - {id: adsl_sub, new_id: my_adsl, where: !r AGE >= 65}")
  o <- tfl_read_output(file.path(d, "spec", "outputs", "T-1.yml"))
  ad <- o$ard$analysis_data[[1L]]
  expect_identical(ad$new_id, "my_adsl")
  expect_identical(ad$id, "adsl_sub")
  expect_true("new_id" %in% tflspec:::.ard_spec_sheets$analysis_data)
  expect_true("new_id" %in% tflspec:::.yaml_known_keys$data)
  dd <- tfl_arg_defs(fn = "data")
  expect_true("new_id" %in% dd$name)
  expect_true(nzchar(dd$label_ja[dd$name == "new_id"]) && nzchar(dd$help_ja[dd$name == "new_id"]))
})

test_that(".tpl_reads_name reads the names of parsed R, not strings, comments or texts", {
  f <- tflspec:::.tpl_reads_name
  expect_true(f(tfl_r("survfit2(Surv(t, c) ~ g, data = adtte_sub)"), "adtte_sub"))
  expect_false(f(tfl_r("paste('adtte_sub', x) # adtte_sub"), "adtte_sub"))
  expect_true(f(list(a = list(b = tfl_r("nrow(adtte_sub)"))), "adtte_sub"))
  expect_true(f("adtte_sub", "adtte_sub"))
  expect_false(f("rows of adtte_sub", "adtte_sub"))
  expect_true(f(tfl_r("f(adtte_sub$"), "adtte_sub"))   # R that does not parse: by its words
  expect_false(f(NULL, "adtte_sub"))
})

test_that("a rename is an error where R code, an analysis item or a card still reads the old id (km, hybrid, listing)", {
  skip_if_not_installed("haven")
  d <- drn_study()
  one <- function(nm, old, new) {
    id <- paste0("X-", nm)
    writeLines(c(paste("id:", id), "label: Rename", ep_reports[[nm]], "data:",
                 sprintf("  - {id: %s, new_id: %s}", old, new)),
               file.path(d, "spec", "outputs", paste0(id, ".yml")))
  }
  one("sample_km_fn", "adtte_sub", "my_rows")
  one("sample_km_hybrid", "adtte_sub", "my_rows")
  one("t_listing_summary", "rec_sub", "my_recs")
  p <- tfl_check_spec(d, adam = FALSE)
  e <- p[p$level == "error" & p$part == "template", , drop = FALSE]
  for (nm in c("sample_km_fn", "sample_km_hybrid")) {
    m <- e$message[e$output_id == paste0("X-", nm)]
    expect_true(any(grepl("`adtte_sub` is read here.*renamed to `my_rows`", m)), info = nm)
    expect_true(any(grepl("(analysis|content): .*: R$", e$item[e$output_id == paste0("X-", nm)])), info = nm)
  }
  e3 <- e[e$output_id == "X-t_listing_summary", , drop = FALSE]
  expect_true(any(grepl("content: rework", e3$item, fixed = TRUE)))
  expect_true(any(grepl("renamed to `my_recs`", e3$message, fixed = TRUE)))
})
