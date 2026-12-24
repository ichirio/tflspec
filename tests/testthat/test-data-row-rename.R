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

test_that("the template's references follow the rename; one the report wrote with the old id is a check error naming the new one", {
  skip_if_not_installed("haven")
  d <- drn_study()
  drn_write(d, "T-1", "  - {id: adsl_sub, new_id: my_adsl}")
  r <- drn_resolve(d, "T-1")
  by_id <- function(r) stats::setNames(r$ard$analysis_data, drn_ids(r))
  expect_identical(by_id(r)$rec_sub$subjects_in, "my_adsl")
  # (the header N's default, the analysis items' data: the template's too)
  expect_true(all(c("my_adsl", "rec_sub") %in% vapply(r$ard$analyses, function(a) a$data %||% "", "")))
  p <- tfl_check_spec(d, adam = FALSE)
  expect_false(any(p$level == "error" & p$part == "template" & p$output_id == "T-1" & grepl("renamed", p$message)))
  # the report writes the old id: an error, the row and the new id named
  drn_write(d, "T-2", c("  - {id: adsl_sub, new_id: my_adsl}", "  - {id: rec_sub, subjects_in: adsl_sub}"))
  p <- tfl_check_spec(d, adam = FALSE)
  e <- p[p$level == "error" & p$part == "template" & p$output_id == "T-2", , drop = FALSE]
  expect_identical(e$item, "tflspec_v1/t_hierarchy: data: rec_sub: subjects_in")
  expect_match(e$message, "`subjects_in: adsl_sub` names no data row.*the row was renamed to `my_adsl`")
  # the report writes the renamed row's readers anew: no error
  drn_write(d, "T-3", c("  - {id: adsl_sub, new_id: my_adsl}", "  - {id: rec_sub, subjects_in: my_adsl}"))
  p <- tfl_check_spec(d, adam = FALSE)
  expect_false(any(p$level == "error" & p$part == "template" & p$output_id == "T-3" & grepl("renamed", p$message)))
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
  writeLines(x[!grepl("^    (subjects_in: adsl_sub|add: \\[\"[{]by[}]\"(, \"[{]page_by[}]\")?\\])$", x)], tf)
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

# the same report, resolved with and without the rename, as text: the new id
# put back as the old one, nothing else differs
drn_same <- function(d, nm, old, new) {
  id <- paste0("X-", nm)
  one <- function(data) {
    writeLines(c(paste("id:", id), "label: Rename", ep_reports[[nm]], if (length(data)) c("data:", data)),
               file.path(d, "spec", "outputs", paste0(id, ".yml")))
    r <- drn_resolve(d, id)
    attr(r, "renamed") <- NULL
    paste(utils::capture.output(dput(unclass(r))), collapse = "\n")
  }
  base <- one(NULL)
  ren <- one(sprintf("  - {id: %s, new_id: %s}", old, new))
  list(base = base, ren = gsub(new, old, ren, fixed = TRUE))
}

test_that("a renamed row in t_dm_baseline, f_box, sample_km_fn, sample_km_hybrid, t_listing_summary and t_pk_conc: the same report as before, the template's R code too", {
  skip_if_not_installed("haven")
  d <- drn_study()
  cases <- list(t_dm_baseline = "adsl_sub", f_box = "rec_sub", sample_km_fn = "adtte_sub",
                sample_km_hybrid = "adtte_sub", t_listing_summary = "rec_sub", t_pk_conc = "pc_sub")
  for (nm in names(cases)) {
    x <- drn_same(d, nm, cases[[nm]], "my_obj")
    expect_identical(x$ren, x$base, info = nm)
    expect_false(grepl("my_obj", x$base, fixed = TRUE), info = nm)
  }
  # (the renamed id is in the resolved report, and the old one nowhere)
  writeLines(c("id: X-f", "label: R", ep_reports$sample_km_fn, "data:", "  - {id: adtte_sub, new_id: my_rows}"),
             file.path(d, "spec", "outputs", "X-f.yml"))
  r <- drn_resolve(d, "X-f")
  expect_identical(attr(r, "renamed"), c(adtte_sub = "my_rows"))
  attr(r, "renamed") <- NULL
  txt <- paste(utils::capture.output(dput(unclass(r))), collapse = "\n")
  expect_match(txt, "data = my_rows", fixed = TRUE)
  expect_false(grepl("adtte_sub", txt, fixed = TRUE))
})

test_that("a template with several data rows that read each other: every reader follows", {
  skip_if_not_installed("haven")
  d <- drn_study()
  km <- c("kind: figure", "template:", "  name: tflspec_v1/f_km", "  population: ITT", "  by: [TRT01A]",
          "  param: OS", "  summary_stats: [pvalue]")
  writeLines(c("id: X-km", "label: R", km, "data:", "  - {id: adtte_sub, new_id: my_tte}"),
             file.path(d, "spec", "outputs", "X-km.yml"))
  r <- drn_resolve(d, "X-km")
  rows <- stats::setNames(r$ard$analysis_data, drn_ids(r))
  expect_identical(names(rows), c("adsl_sub", "my_tte", "adtte_cmp"))
  expect_identical(rows$adtte_cmp$from, "my_tte")
  expect_identical(rows$my_tte$subjects_in, "adsl_sub")
  expect_false(any(vapply(r$ard$analyses, function(a) identical(a$data, "adtte_sub"), NA)))
  # (a reader of the renamed row that the report writes with the old id: the error)
  writeLines(c("id: X-km2", "label: R", km, "data:", "  - {id: adtte_sub, new_id: my_tte}",
               "  - {id: adtte_cmp, from: adtte_sub}"), file.path(d, "spec", "outputs", "X-km2.yml"))
  p <- tfl_check_spec(d, adam = FALSE)
  e <- p[p$level == "error" & p$output_id == "X-km2" & grepl("renamed", p$message), , drop = FALSE]
  expect_match(e$message, "`from: adtte_sub` names no data row.*renamed to `my_tte`")
})

test_that("the R code of the template: only the object's name is replaced, in its place", {
  f <- function(x) tflspec:::.r_symbols_renamed(x, c(rec_sub = "my_recs"))
  code <- paste("# rec_sub is read below, not renamed (\u65e5\u672c\u8a9e)",
                "x <- dplyr::filter(rec_sub, rec_sub2 > 0, label = \"rec_sub\")",
                "y <- other$rec_sub; z <- obj@rec_sub; rec_sub(1); f(rec_sub = 2)", sep = "\n")
  expect_identical(f(code), paste("# rec_sub is read below, not renamed (\u65e5\u672c\u8a9e)",
                "x <- dplyr::filter(my_recs, rec_sub2 > 0, label = \"rec_sub\")",
                "y <- other$rec_sub; z <- obj@rec_sub; rec_sub(1); f(rec_sub = 2)", sep = "\n"))
  # (layout kept; code that does not parse stays)
  expect_identical(f("g(  rec_sub  ,\n   1)"), "g(  my_recs  ,\n   1)")
  expect_identical(f("g(rec_sub"), "g(rec_sub")
  # (a tab before the name: the parser's columns are not the characters')
  expect_identical(f("g(a,\trec_sub,\n\trec_sub)"), "g(a,\tmy_recs,\n\tmy_recs)")
  expect_identical(f("no names here"), "no names here")
  # (a `!r` value keeps its class)
  expect_s3_class(tflspec:::.tpl_follow_rename(tfl_r("nrow(rec_sub)"), c(rec_sub = "my_recs")), "tfl_r")
  # (a report's own code is not read: only what the template wrote is passed in)
  x <- tflspec:::.tpl_follow_rename(list(list(id = "rec_sub", data = "rec_sub", label = "rec_sub")), c(rec_sub = "my_recs"))
  expect_identical(x[[1L]][c("id", "data", "label")], list(id = "rec_sub", data = "my_recs", label = "rec_sub"))
})

# a template's report as the short file has it, or with every argument written
# out (tfl_report_params(), what the app writes), one data row renamed
drn_made <- function(d, nm, rename = NULL, full = FALSE) {
  id <- paste0("X-", nm)
  f <- file.path(d, "spec", "outputs", paste0(id, ".yml"))
  writeLines(c(paste("id:", id), "label: Rename", ep_reports[[nm]]), f)
  if (full) tfl_write_output(tfl_report_params(tfl_read_output(f), study = d), f)
  if (!is.null(rename)) cat(c("data:", sprintf("  - {id: %s, new_id: %s}", names(rename), rename)), file = f, sep = "\n", append = TRUE)
  r <- tfl_template_resolve(tfl_read_output(f), study = d)
  attr(r, "origins") <- attr(r, "renamed") <- NULL
  # (whether the header's cells were the report's or the template's is no part of the report made: a
  # report template's own header default is written out by the full form, the layout's is not)
  ch <- attr(r, "col_header")
  if (!is.null(ch)) { ch$source <- NULL; attr(r, "col_header") <- ch }
  r
}

test_that("SR1361 SR1297 every argument written out, one data row renamed: the report the short one makes, for every template of the series", {
  skip_if_not_installed("haven")
  d <- drn_study()
  n <- 0L
  # (the series' own templates: each has a report in ep_reports, which
  # test-every-param-yaml.R holds to the series; the page and style ones
  # have no report and no data row)
  shipped <- sub("[.]yml$", "", list.files(system.file("series", "tflspec_v1", "templates", package = "tflspec"), "[.]yml$"))
  expect_true(all(names(ep_reports) %in% shipped))
  for (nm in names(ep_reports)) {
    for (old in drn_ids(drn_made(d, nm))) {
      ren <- stats::setNames("zz_row", old)
      short <- drn_made(d, nm, ren)
      expect_identical(drn_made(d, nm, ren, full = TRUE), short, info = paste(nm, old))
      # (the rename reached the template's own references: the old id is gone)
      expect_false(grepl(old, paste(utils::capture.output(dput(unclass(short))), collapse = "\n"), fixed = TRUE),
                   info = paste(nm, old))
      n <- n + 1L
    }
  }
  expect_gt(n, 15L)
})

test_that("SR1361 a reference the report wrote with the old id, not as the template's default, is an error naming the new id", {
  skip_if_not_installed("haven")
  d <- drn_study()
  writeLines(c("id: X-1", "label: Rename", ep_reports$t_dm_baseline, "  col_header_n_data: !r adsl_sub",
               "data:", "  - {id: adsl_sub, new_id: my_adsl}"),
             file.path(d, "spec", "outputs", "X-1.yml"))
  p <- tfl_check_spec(d, adam = FALSE)
  e <- p[p$level == "error" & p$output_id == "X-1", , drop = FALSE]
  expect_true(nrow(e) > 0L)
  expect_true(any(grepl("adsl_sub", e$message, fixed = TRUE) & grepl("my_adsl", e$message, fixed = TRUE)), info = paste(e$message, collapse = " | "))
  expect_false(any(grepl("another report's", e$message, fixed = TRUE)))
})
