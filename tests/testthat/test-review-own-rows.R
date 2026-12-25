# T02 and T04 on a template's own rows (SR1510) and the `makes` column of the
# ARD methods (SR1511)

rv_t <- function(sh, rules = c("T02", "T04")) {
  tfl_review_spec(sh$table, sh$ard, sh$listing, rules = rules)
}

rv_write_report <- function(d, id, txt) {
  writeLines(c(paste0("id: ", id), paste0("label: ", id), txt),
             file.path(d, "spec", "outputs", paste0(id, ".yml")))
}

test_that("SR1511: makes names the variables a call makes itself", {
  m <- tfl_ard_methods()
  expect_true("makes" %in% names(m))
  expect_equal(.makes_parse(m$makes[m$method == "km"]), c(probs = "prob", times = "time"))
  expect_equal(.makes_parse(m$makes[m$method == "km_diff"]), c(times = "time"))
  expect_equal(.makes_parse(""), character())
  expect_null(.makes_parse("probs"))
  expect_null(.makes_parse("probs=prob | "))
  expect_null(.makes_parse("probs=pr ob"))
})

test_that("SR1511: a wrong form of makes in a methods file says so; an older file without it reads", {
  m <- tfl_ard_methods()
  f <- tempfile(fileext = ".yml")
  bad <- m[m$method %in% c("km", "continuous"), ]
  bad$makes[bad$method == "km"] <- "probs-prob"
  expect_error(tfl_write_ard_methods(bad, f), "makes")
  old <- m[m$method %in% c("km", "continuous"), setdiff(names(m), "makes")]
  tfl_write_ard_methods(old, f)
  expect_false("makes" %in% names(tfl_read_ard_methods(f)) && any(nzchar(tfl_read_ard_methods(f)$makes)))
})

test_that("SR1511: the review counts a km analysis' prob and time as analysed", {
  sh <- list(
    tables = data.frame(output_id = "T1", cols = "TRT01A", rows = "variable", stringsAsFactors = FALSE),
    variables = data.frame(output_id = "T1", variable = c("prob", "time", "other"),
                           label = c("Q", "R", "O"), stringsAsFactors = FALSE))
  ard <- list(analyses = data.frame(
    output_id = "T1", id = c("KM", "RATE"), method = "km", data = "adtte",
    variables = "TRT01A", args = c("y = \"survival::Surv(AVAL, CNSR == 0)\", probs = 0.5",
                                   "y = \"survival::Surv(AVAL, CNSR == 0)\", times = c(6, 12)"),
    stringsAsFactors = FALSE),
    data = data.frame(output_id = "T1", id = "adtte", from = "ADTTE", stringsAsFactors = FALSE))
  r <- tfl_review_spec(sh, ard, rules = "T02")
  expect_false(any(grepl("prob|time", r$message)))
  expect_true(any(grepl("other", r$message)))
})

test_that("SR1510: the review of every shipped table template at its defaults has no T02 or T04 row", {
  d <- ep_study(tempfile())
  sh <- suppressWarnings(tfl_sheets_from_yaml(d, templates = "expand"))
  expect_true(all(c("output_id", "template") %in% names(sh$table[["_templates"]])))
  r <- rv_t(sh)
  expect_equal(nrow(r), 0L, info = paste(r$output_id, r$rule, r$message, collapse = "\n"))
  # (the table beside the sheets is no unknown sheet: no S01 of the spec)
  all <- tfl_review_spec(sh$table, sh$ard, sh$listing)
  expect_false(any(all$rule == "S01" & grepl("_templates", all$message, fixed = TRUE)))
})

test_that("SR1510: t_survival with each block on and off has no T02 or T04 row", {
  d <- ep_study(tempfile())
  for (stats in c("[events, censored, median, rate, hr]", "[median]", "[quartiles, range]",
                  "[events, rate, pvalue]", "[hr, pvalue, range]")) {
    rv_write_report(d, "X-t_survival", c("kind: table", "template:", "  name: tflspec_v1/t_survival",
                                         "  population: ITT", "  param: PFS", "  by: TRT01A",
                                         paste0("  stats: ", stats)))
    sh <- suppressWarnings(tfl_sheets_from_yaml(d, templates = "expand"))
    r <- rv_t(sh)
    r <- r[r$output_id %in% "X-t_survival", ]
    expect_equal(nrow(r), 0L, info = paste(stats, paste(r$message, collapse = "; ")))
  }
})

test_that("SR1510: a name the report's own value adds is still warned of; the template's own is not", {
  d <- ep_study(tempfile())
  sh <- suppressWarnings(tfl_sheets_from_yaml(d, templates = "expand"))
  # a report that gives a variables row and a cells row of a name its template
  # does not write (a wrong name in its own labels or cells)
  v <- sh$table$variables
  v[nrow(v) + 1L, ] <- NA
  v$output_id[nrow(v)] <- "X-t_survival"
  v$variable[nrow(v)] <- "BOGUSVAR"
  v$label[nrow(v)] <- "Bogus"
  sh$table$variables <- v
  cl <- sh$table$cells
  cl[nrow(cl) + 1L, ] <- NA
  cl$output_id[nrow(cl)] <- "X-t_survival"
  cl$variable[nrow(cl)] <- "BOGUSVAR"
  cl$template[nrow(cl)] <- "{n}"
  sh$table$cells <- cl
  r <- rv_t(sh)
  expect_setequal(r$rule[r$output_id %in% "X-t_survival"], c("T02", "T04"))
  expect_true(all(grepl("BOGUSVAR", r$message[r$output_id %in% "X-t_survival"])))
  expect_equal(nrow(r), 2L)
  # and without the table of templates, every row is judged as before
  sh$table[["_templates"]] <- NULL
  r2 <- rv_t(sh)
  expect_true(any(grepl("RANGE", r2$message[r2$output_id %in% "X-t_survival"])))
  # a spec object carries the table as its attribute
  sp <- tfl_table_spec(sh$table)
  attr(sp, "templates") <- data.frame(output_id = "X-t_survival", template = "tflspec_v1/t_survival",
                                      stringsAsFactors = FALSE)
  r3 <- tfl_review_spec(sp, sh$ard, sh$listing, rules = c("T02", "T04"))
  expect_false(any(grepl("RANGE", r3$message)))
  expect_true(any(grepl("BOGUSVAR", r3$message)))
})

test_that("SR1510: the table of templates beside the sheets is no unknown sheet for the table spec", {
  d <- ep_study(tempfile())
  sh <- suppressWarnings(tfl_sheets_from_yaml(d, templates = "expand"))
  expect_true("_templates" %in% names(sh$table))
  expect_s3_class(tfl_table_spec(sh$table), "tfl_table_spec")
  expect_equal(nrow(.table_spec_problems(sh$table)$problems %||% data.frame()), 0L)
})
