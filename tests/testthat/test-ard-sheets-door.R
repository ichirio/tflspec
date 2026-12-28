# A records row with no `subjects_in` keeps the subjects of the report's adsl_sub (SR0237)
# on every way in: the sheets of an ARD as a plain list (the planner's) get the same
# default tfl_ard_spec() sets, behind the one door, .as_spec().  Fictional data only.

asd_study <- function(rows, env = parent.frame()) {
  d <- withr::local_tempdir(.local_envir = env)
  dir.create(file.path(d, "adam"))
  adam <- tfl_example_adam()
  for (x in c("ADSL", "ADTTE")) haven::write_xpt(.ai_chr(adam[[x]]), file.path(d, "adam", paste0(tolower(x), ".xpt")))
  invisible(.test_study_init(d, adam = "adam", study_id = "DOOR"))
  copy_series_templates(d, series = "tflspec_v1")
  dir.create(file.path(d, "spec", "outputs"), showWarnings = FALSE, recursive = TRUE)
  writeLines(c("id: F-1", "kind: figure", "label: Own figure",
               "template: {name: [tflspec_v1/page_standard, tflspec_v1/style_figure]}", "data:", rows,
               "content: !r |-", "  content <- ggplot2::ggplot(adtte_sub, ggplot2::aes(AVAL))"),
             file.path(d, "spec", "outputs", "F-1.yml"))
  d
}

# the study's ARD as the study route has it (shaped), and as a plain list of the sheets
# the planner's way has it (nothing set: its `subjects_in` as the sheets carry it)
asd_codes <- function(d, none = NULL) {
  st <- tfl_read_study_spec(d)
  u <- unclass(.ard_spec_of_study(st)$spec)
  i <- u$analysis_data$data_id == "adtte_sub"
  u$analysis_data$subjects_in[i] <- if (is.null(none)) NA_character_ else "none"
  code <- function(x) paste(tfl_ard_code(x, output_id = "F-1", part = "data"), collapse = "\n")
  list(shaped = code(st), plain = code(u))
}

test_that("SR0237 a plain list of the ARD sheets gets the subjects default: a records row keeps the set's subjects", {
  skip_on_cran()
  skip_if_not_installed("haven")
  d <- asd_study(c("  - {id: adsl_sub, from: ADSL, population: SAF}", "  - {id: adtte_sub, from: ADTTE}"))
  k <- asd_codes(d)
  expect_match(k$plain, "adtte_sub <- inner_join(", fixed = TRUE)
  expect_identical(k$plain, k$shaped)
  # (the set with a condition; a row with a population of its own is no default's)
  d <- asd_study(c("  - {id: adsl_sub, from: ADSL, population: SAF, where: !r AGE >= 65}", "  - {id: adtte_sub, from: ADTTE}"))
  k <- asd_codes(d)
  expect_identical(k$plain, k$shaped)
  expect_match(k$plain, "AGE >= 65", fixed = TRUE)
})

test_that("SR0237 `subjects_in: none`, as the sheets carry it, stays every subject", {
  skip_on_cran()
  skip_if_not_installed("haven")
  d <- asd_study(c("  - {id: adsl_sub, from: ADSL, population: SAF}", "  - {id: adtte_sub, from: ADTTE, subjects_in: none}"))
  k <- asd_codes(d, none = TRUE)
  expect_match(k$plain, "adtte_sub <- adtte", fixed = TRUE)
  expect_false(grepl("inner_join", k$plain, fixed = TRUE))
  expect_identical(k$plain, k$shaped)
})

test_that("SR0237 tfl_check_spec() notes a records row kept to the subjects, and says how to have every subject", {
  skip_on_cran()
  skip_if_not_installed("haven")
  d <- asd_study(c("  - {id: adsl_sub, from: ADSL, population: SAF}", "  - {id: adtte_sub, from: ADTTE}"))
  r <- tfl_check_spec(d, adam = FALSE)
  n <- r[grepl("kept to the subjects", r$message, fixed = TRUE), , drop = FALSE]
  expect_identical(n$level, "note")
  expect_identical(n$item, "data$adtte_sub")
  expect_match(n$message, "`adtte_sub` (ADTTE)", fixed = TRUE)
  expect_match(n$message, "adsl_sub", fixed = TRUE)
  expect_match(n$message, "`subjects_in: none` to give every subject", fixed = TRUE)
  # (gone when the key is written, either way)
  for (v in c("adsl_sub", "none")) {
    d <- asd_study(c("  - {id: adsl_sub, from: ADSL, population: SAF}", sprintf("  - {id: adtte_sub, from: ADTTE, subjects_in: %s}", v)))
    expect_false(any(grepl("kept to the subjects", tfl_check_spec(d, adam = FALSE)$message, fixed = TRUE)))
  }
})

test_that("SR0237 the note goes by the row: a table's too, and a row beside a template's rows, not the template's own", {
  skip_on_cran()
  skip_if_not_installed("haven")
  d <- asd_study(c("  - {id: adsl_sub, from: ADSL, population: SAF}", "  - {id: adtte_sub, from: ADTTE}"))
  f <- file.path(d, "spec", "outputs", "F-1.yml")
  writeLines(sub("style_figure", "style_table", sub("kind: figure", "kind: table", readLines(f))), f)
  r <- tfl_check_spec(d, adam = FALSE)
  expect_true(any(grepl("kept to the subjects", r$message, fixed = TRUE)))
  # (a row the person adds beside a template's rows: it, not the template's own rows)
  row <- function(id, from, ...) list(id = id, from = from, ...)
  o <- list(kind = "figure", data = list(row("adtte_sub", "ADTTE")))
  ro <- list(kind = "figure", data = list(row("adsl_sub", "ADSL", population = "SAF"), row("adae_t", "ADAE"), row("adtte_sub", "ADTTE")))
  n <- .check_subjects_note_rows(o, "F-1", ro)
  expect_identical(n$item, "data$adtte_sub")
})

test_that("SR0237 the fingerprint reads the shaped sheet: a blank beside adsl_sub is adsl_sub, `none` is another", {
  skip_on_cran()
  skip_if_not_installed("haven")
  d <- asd_study(c("  - {id: adsl_sub, from: ADSL, population: SAF}", "  - {id: adtte_sub, from: ADTTE}"))
  u <- unclass(.ard_spec_of_study(tfl_read_study_spec(d))$spec)
  attr(u, "tflspec_subjects_in") <- NULL
  # (an analysis reads adtte_sub: only the data an analysis reads is in the fingerprint)
  a <- u$analyses[NA_integer_[0L], , drop = FALSE]
  a[1L, ] <- NA_character_
  a$output_id <- "F-1"; a$analysis_id <- "A1"; a$method <- "summary"; a$data <- "adtte_sub"; a$variables <- "AVAL"
  u$analyses <- a
  hash <- function(v) {
    x <- u
    x$analysis_data$subjects_in[x$analysis_data$data_id == "adtte_sub"] <- v
    tfl_ard_spec_hash(structure(x, class = "tfl_ard_spec"), "F-1")
  }
  expect_identical(hash(NA_character_), hash("adsl_sub"))
  expect_false(identical(hash(NA_character_), hash("none")))
  expect_false(identical(hash("adsl_sub"), hash("none")))
})

test_that("shaping again gives what shaping once gave, on the inner form too; `none`, blank and a named row give their subjects by every way", {
  skip_on_cran()
  skip_if_not_installed("haven")
  one <- function(row) {
    d <- asd_study(c("  - {id: adsl_sub, from: ADSL, population: SAF}", row))
    o <- file.path(d, "spec", "outputs", "F-1.yml")
    writeLines(c(readLines(o), "analysis:", "  - {id: A1, data: adtte_sub, method: summary, variables: AVAL}"), o)
    st <- tfl_read_study_spec(d)
    inner <- .ard_spec_of_study(st, output_id = "F-1")$spec
    # (the inner form through the door once more is itself)
    expect_identical(unclass(.ard_spec_shaped(inner)), unclass(inner))
    # (and the sheets as written come back as written)
    w <- tfl_ard_spec(unclass(inner))
    expect_identical(tfl_ard_spec(w), w)
    ways <- list(
      code = paste(tfl_ard_code(st, output_id = "F-1", part = "data"), collapse = "\n"),
      code_inner = paste(tfl_ard_code(unclass(inner), output_id = "F-1", part = "data"), collapse = "\n"),
      program = paste(tfl_ard_program(st, "F-1", date = as.Date("2026-01-01")), collapse = "\n"),
      program_inner = paste(tfl_ard_program(unclass(inner), "F-1", date = as.Date("2026-01-01")), collapse = "\n"))
    # (the fingerprint is one from the study and from its inner form; the report program the same as the ARD program's subjects)
    expect_identical(tfl_ard_spec_hash(st, "F-1"), tfl_ard_spec_hash(unclass(inner), "F-1", dir = d))
    lapply(ways, function(x) grepl("inner_join(", x, fixed = TRUE))
  }
  # blank: the default, the set's subjects; none: every subject; a named row: that row's subjects
  expect_true(all(unlist(one("  - {id: adtte_sub, from: ADTTE}"))))
  expect_false(any(unlist(one("  - {id: adtte_sub, from: ADTTE, subjects_in: none}"))))
  expect_true(all(unlist(one("  - {id: adtte_sub, from: ADTTE, subjects_in: adsl_sub}"))))
})

test_that("a changed file of the study's folder is not answered by the kept inner form", {
  skip_on_cran()
  skip_if_not_installed("haven")
  d <- asd_study(c("  - {id: adsl_sub, from: ADSL, population: SAF}", "  - {id: adtte_sub, from: ADTTE}"))
  st <- tfl_read_study_spec(d)
  runs <- function() .ard_inner_memo$runs %||% 0L
  .ard_inner(st, "F-1")
  n <- runs()
  .ard_inner(st, "F-1")
  expect_identical(runs(), n)
  # (the same study object, a file under spec/ changed: made again)
  f <- file.path(d, "spec", "series", "tflspec_v1", "ard_methods.yml")
  writeLines(c(readLines(f), "# changed"), f)
  .ard_inner(st, "F-1")
  expect_identical(runs(), n + 1L)
})

test_that("a report edited and not saved is what the ARD code is made from; its file stays as it was", {
  skip_on_cran()
  skip_if_not_installed("haven")
  d <- asd_study(c("  - {id: adsl_sub, from: ADSL, population: SAF}", "  - {id: adtte_sub, from: ADTTE}"))
  st <- tfl_read_study_spec(d)
  outs <- tfl_read_outputs(d)
  file_before <- readLines(file.path(d, "spec", "outputs", "F-1.yml"))
  outs[["F-1"]]$data[[1L]]$where <- "SEX == 'F'"
  code <- paste(tfl_ard_code(list(study = st, outputs = outs), output_id = "F-1", part = "data"), collapse = "\n")
  expect_match(code, "SEX == \"F\"|SEX == 'F'")
  # (the study's files are untouched, and the file's own reading has no such condition)
  expect_identical(readLines(file.path(d, "spec", "outputs", "F-1.yml")), file_before)
  code0 <- paste(tfl_ard_code(st, output_id = "F-1", part = "data"), collapse = "\n")
  expect_false(grepl("SEX ==", code0, fixed = TRUE))
})

test_that("the files key of the inner form leaves the reports' files out, and keeps the others", {
  skip_on_cran()
  skip_if_not_installed("haven")
  d <- asd_study(c("  - {id: adsl_sub, from: ADSL, population: SAF}", "  - {id: adtte_sub, from: ADTTE}"))
  k0 <- .ard_inner_files_key(d)
  expect_false(any(startsWith(k0$files, paste0(normalizePath(.outputs_dir(d), "/"), "/"))))
  # (a report's file edited: the key is the same; the report is in the memo key as an object)
  f <- file.path(d, "spec", "outputs", "F-1.yml")
  writeLines(c(readLines(f), "# edited"), f)
  expect_identical(.ard_inner_files_key(d), k0)
  # (a file of the series copy edited: not the same)
  g <- file.path(d, "spec", "series", "tflspec_v1", "ard_methods.yml")
  writeLines(c(readLines(g), "# edited"), g)
  expect_false(identical(.ard_inner_files_key(d)$md5, k0$md5))
})

test_that("two asks for the same inner form give the same warnings twice", {
  skip_on_cran()
  skip_if_not_installed("haven")
  d <- asd_study(c("  - {id: adsl_sub, from: ADSL, population: SAF}", "  - {id: adtte_sub, from: ADTTE}"))
  s <- tfl_read_study_spec(d)
  # (a warning the making gives: a stand-in for any of the check's)
  local_mocked_bindings(.ard_spec_of_study = function(...) {
    warning("a finding of the making", call. = FALSE)
    list(sheets = list())
  })
  .ard_inner_memo$kept <- list()
  w1 <- character(); w2 <- character()
  withCallingHandlers(.ard_inner(s), warning = function(w) { w1 <<- c(w1, conditionMessage(w)); invokeRestart("muffleWarning") })
  withCallingHandlers(.ard_inner(s), warning = function(w) { w2 <<- c(w2, conditionMessage(w)); invokeRestart("muffleWarning") })
  expect_identical(w1, "a finding of the making")
  expect_identical(w2, w1)
  .ard_inner_memo$kept <- list()
})

test_that("SR0237 the study handed over as objects: a records row keeps the set's subjects by every door", {
  skip_on_cran()
  skip_if_not_installed("haven")
  d <- asd_study(c("  - {id: adsl_sub, from: ADSL, population: SAF, where: !r SEX == 'F'}", "  - {id: adtte_sub, from: ADTTE}"))
  f <- file.path(d, "spec", "outputs", "F-1.yml")
  writeLines(c(readLines(f), "analysis:", "  - {id: A1, data: adtte_sub, method: summary, variables: AVAL}"), f)
  st <- tfl_read_study_spec(d)
  outs <- tfl_read_outputs(d)
  obj <- list(study = st, outputs = outs)
  # (the sheets as they stand, no default put in: what a view of the objects holds)
  u <- unclass(.ard_spec_of_study(st)$spec)
  u$analysis_data$subjects_in[u$analysis_data$data_id == "adtte_sub"] <- NA_character_
  figure <- function(ard) .rp_fig_subjects(list(report = list(id = "F-1", output = list(data = list(population = "SAF"))),
                                                shared = list(ard = ard)), data = "adtte_sub")$code
  doors <- list(
    ard_code = tfl_ard_code(obj, output_id = "F-1", part = "data"),
    ard_program = tfl_ard_program(obj, "F-1", date = as.Date("2026-01-01")),
    report_program = tfl_report_program(list(id = "F-1", type = "figure", program = "F-1.R", output = outs[["F-1"]], datasets = c("ADSL", "ADTTE"), adata = list(ids = "adtte_sub"),
                                             steps = list(data = NA_character_,
                                                          content = "content <- ggplot2::ggplot(adtte_sub, ggplot2::aes(AVAL))")),
                                        st, shared = list(ard = obj), date = as.Date("2026-01-01")),
    figure_objects = figure(obj),
    figure_sheets = figure(u))
  kept <- vapply(doors, function(x) any(grepl("inner_join(", x, fixed = TRUE)), NA)
  expect_identical(names(kept)[!kept], character())
  expect_identical(tfl_ard_spec_hash(obj, "F-1", dir = d), tfl_ard_spec_hash(st, "F-1"))
  # (the count: the records of the set's subjects, not of everybody -- the
  # figure's lines, run on the data)
  adam <- tfl_example_adam()
  e <- new.env()
  eval(parse(text = tfl_helpers_code()), e)
  e$adsl <- adam$ADSL
  e$adtte <- adam$ADTTE
  e$study <- list(adam = list(adsl = adam$ADSL, adtte = adam$ADTTE))
  suppressPackageStartupMessages(library(dplyr))
  withr::local_dir(d)
  eval(parse(text = doors$figure_sheets), e)
  of_set <- sum(adam$ADTTE$USUBJID %in% adam$ADSL$USUBJID[adam$ADSL$SAFFL %in% "Y" & adam$ADSL$SEX %in% "F"])
  expect_lt(of_set, nrow(adam$ADTTE))
  expect_identical(nrow(e$adtte_sub), of_set)
})
