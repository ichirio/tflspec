# SR1539: a report that gives a value to a template's condition argument
# (`where`, `subject_where`, every `input: condition`) and does not read a
# variable the template's own default condition reads gets a warning that
# shows the default no longer applied.  The replacing itself stays.
# Fictional data only: the package's sample ADSL and ADLB.

wdr_study <- function(d) {
  tplfig_study(d, c("adsl", "adlb"), "WDR-1")
  d
}

wdr_report <- function(d, where = NULL, id = "T-1") {
  writeLines(c("spec_version: 3", paste("id:", id), "kind: table", "label: Shift", "template:",
               "  name: tflspec_v1/t_lab_shift_grade", "  param: [ALT]", "  direction: high",
               if (length(where)) paste0("  where: ", where)),
             file.path(d, "spec", "outputs", paste0(id, ".yml")))
  invisible(d)
}

wdr_rows <- function(d) {
  old <- setwd(d)
  on.exit(setwd(old), add = TRUE)
  r <- suppressMessages(suppressWarnings(tfl_check_spec(d, adam = FALSE)))
  r[grepl("replaces the template's own condition", r$message, fixed = TRUE), , drop = FALSE]
}

test_that("SR1539 a value that replaces the default condition and drops one of its variables is a warning, as R and as a map", {
  skip_on_cran()
  for (w in c("!r AVISIT == \"Week 4\"", "{AVISIT: Week 4}", "!r 'ONTRTFL == \"Y\"'", "{ONTRTFL: Y}")) {
    d <- wdr_study(withr::local_tempdir())
    wdr_report(d, where = w)
    r <- wdr_rows(d)
    expect_identical(nrow(r), 1L, info = w)
    expect_identical(r$level, "warning", info = w)
    expect_match(r$message, "ONTRTFL == \"Y\" & !ABLFL %in% \"Y\"", fixed = TRUE, info = w)
  }
})

test_that("SR1539 a value that reads every variable of the default, or none given, is no finding", {
  skip_on_cran()
  for (w in list(NULL, "!r 'ONTRTFL == \"Y\" & !ABLFL %in% \"Y\" & AVISIT == \"Week 4\"'",
                 "!r 'ABLFL != \"Y\" & ONTRTFL == \"Y\"'")) {
    d <- wdr_study(withr::local_tempdir())
    wdr_report(d, where = w)
    expect_identical(nrow(wdr_rows(d)), 0L, info = paste(w, collapse = ""))
  }
})

test_that("SR1539 the message names the lost variables, and the replacing stays (the report's value is the one resolved)", {
  skip_on_cran()
  d <- wdr_study(withr::local_tempdir())
  wdr_report(d, where = "!r AVISIT == \"Week 4\"")
  r <- wdr_rows(d)
  expect_match(r$message, "`ONTRTFL`, `ABLFL`", fixed = TRUE)
  o <- tfl_read_output(file.path(d, "spec", "outputs", "T-1.yml"))
  expect_identical(as.character(unclass(tflspec:::.tpl_args_placed(o$template)$args$where)), "AVISIT == \"Week 4\"")
})

# every shipped template with a default condition (found here, so a new
# template is covered): the (template, argument, default) triples
wdr_defaults <- function(d) {
  st <- tfl_read_study_spec(d)
  tpls <- sub("[.]yml$", "", list.files(file.path(tfl_series_dir("tflspec_v1"), "templates"), "[.]yml$"))
  out <- list()
  for (t in tpls) {
    dd <- tryCatch(suppressMessages(.tpl_defaults(paste0("tflspec_v1/", t), st)), error = function(e) NULL)
    if (is.null(dd)) next
    for (p in dd$defs$name[dd$defs$input %in% "condition"]) {
      txt <- .dropped_cond_text(dd$defaults[[p]])
      v <- if (!is.null(txt)) .where_cols_vars(txt)
      if (length(v)) out[[length(out) + 1L]] <- list(template = t, param = p, default = txt, vars = v)
    }
  }
  out
}

wdr_one <- function(d, template, param, value, id = "T-1") {
  writeLines(c("spec_version: 3", paste("id:", id), "kind: table", "label: X", "template:",
               paste0("  name: tflspec_v1/", template), paste0("  ", param, ": ", value)),
             file.path(d, "spec", "outputs", paste0(id, ".yml")))
  wdr_rows(d)
}

test_that("SR1539 the AE templates: a where that drops TRTEMFL is a warning (the case the row was made for)", {
  skip_on_cran()
  d <- wdr_study(withr::local_tempdir())
  r <- wdr_one(d, "t_ae_sev_soc_pt", "where", "!r 'AESER == \"Y\"'")
  expect_identical(nrow(r), 1L)
  expect_match(r$message, "TRTEMFL == \"Y\"", fixed = TRUE)
  expect_match(r$message, "`TRTEMFL`", fixed = TRUE)
})

test_that("SR1539 every shipped template with a default condition: a value that drops one of its variables is a warning, as R and as a map", {
  skip_on_cran()
  d <- wdr_study(withr::local_tempdir())
  all <- wdr_defaults(d)
  have <- vapply(all, function(a) paste(a$template, a$param), "")
  # (the six known now: the AE tables and the grade shift; a new one is found by itself)
  expect_true(all(c("t_ae_sev_soc_pt where", "t_ae_soc_pt where", "t_ae_ser_soc_pt where", "t_ae_disc_soc_pt where",
                    "t_ae_related_soc_pt where", "t_lab_shift_grade where") %in% have))
  for (a in all) {
    # a value on a variable the default does not read: every variable of the default is dropped
    other <- "ZZZVAR"
    for (w in c(sprintf("!r '%s == \"Y\"'", other), sprintf("{%s: Y}", other))) {
      r <- wdr_one(d, a$template, a$param, w)
      expect_identical(nrow(r), 1L, info = paste(a$template, a$param, w))
      expect_identical(r$level, "warning", info = paste(a$template, a$param, w))
      expect_match(r$message, a$default, fixed = TRUE, info = paste(a$template, a$param, w))
    }
    # a value that reads all of them: none
    keep <- sprintf("!r '%s'", paste(sprintf("%s == \"Y\"", a$vars), collapse = " & "))
    expect_identical(nrow(wdr_one(d, a$template, a$param, keep)), 0L, info = paste(a$template, a$param, "all read"))
  }
})
