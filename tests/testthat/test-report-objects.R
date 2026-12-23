# A report's own objects (spec SR1202-1204): its `type: value` and
# `type: model` items, made by the report's program after its data rows and
# before its content, the same in a session; the ARD program makes the ones
# its ARD reads from the same definition; a figure none of whose items makes
# an ARD has no part in the study ARD.  Fictional data only.

ro_study <- function() {
  skip_if_not_installed("haven")
  skip_if_not_installed("cards")
  d <- tempfile("report-objects-")
  dir.create(file.path(d, "adam"), recursive = TRUE)
  adsl <- tflspec:::.ai_chr(tflspec::adsl)[seq_len(40L), ]
  haven::write_xpt(adsl, file.path(d, "adam", "adsl.xpt"))
  invisible(.test_study_init(d, adam = "adam", study_id = "OBJ"))
  copy_series_templates(d, series = "tflspec_v1")
  dir.create(file.path(d, "spec", "outputs"), recursive = TRUE, showWarnings = FALSE)
  d
}

# a figure: a data row, a model, a value made from it, a card that draws it
ro_yaml <- function(id = "F-1", population = "    population: SAF", more = character()) c(
  paste0("id: ", id), "kind: figure", "label: Ages",
  "template: {name: [tflspec_v1/page_standard, tflspec_v1/style_figure]}",
  "data:", "  - id: adsl_sub", "    from: ADSL", population, "    where: AGE > 40",
  "analysis:",
  "  - id: AGE_FIT", "    type: model", "    data: adsl_sub",
  "    code: !r stats::lm(AGE ~ SEX, data = data)",
  "  - id: ages", "    type: value", "    data: adsl_sub",
  "    code: !r data.frame(SEX = data$SEX, AGE = data$AGE, fit = stats::fitted(age_fit))",
  more,
  "content:", "  - ggplot: {data: !r ages}",
  "  - geom_point: {mapping: {x: SEX, y: AGE}}",
  "  - geom_point: {mapping: {x: SEX, y: fit}, shape: 4}")

ro_write <- function(d, y, id = "F-1") writeLines(y, file.path(d, "spec", "outputs", paste0(id, ".yml")))

ro_read <- function(d, id = "F-1") {
  st <- tfl_read_study_spec(d)
  o <- tfl_read_output(file.path(d, "spec", "outputs", paste0(id, ".yml")))
  list(st = st, o = o, ro = tfl_resolve_output(o, st))
}

ro_program <- function(d, id = "F-1") {
  x <- ro_read(d, id)
  r <- list(id = id, type = "figure", program = paste0(id, ".R"), file = paste0(id, ".rtf"),
            adata = list(ids = "adsl_sub", reads = character()), ard_source = list(kind = "own", id = id),
            output = x$o, spec_output = x$o)
  tfl_report_program(r, study = x$st, shared = list(ard = tflspec:::.ard_spec_of_study(x$st)$spec),
                     date = as.Date("2026-01-01"), generator = "tflspec 0.0.0")
}

ro_line <- function(code, rx) grep(rx, unlist(strsplit(code, "\n", fixed = TRUE)))[1L]

ro_item <- c("  - id: SEX", "    method: categorical", "    data: adsl_sub", "    variables: [SEX]")

test_that("SR1202: the report's program makes its values and models after its data, before its content", {
  skip_on_cran()
  d <- ro_study()
  on.exit(unlink(d, recursive = TRUE), add = TRUE)
  ro_write(d, ro_yaml())
  code <- ro_program(d)
  at <- c(ro_line(code, "^adsl_sub <- "), ro_line(code, "^age_fit <- "), ro_line(code, "^ages <- "),
          ro_line(code, "^content <- "))
  expect_false(anyNA(at))
  expect_false(is.unsorted(at, strictly = TRUE))
  # no analysis set: the data row and the objects all the same
  ro_write(d, ro_yaml(population = character()))
  code <- ro_program(d)
  at <- c(ro_line(code, "^adsl_sub <- "), ro_line(code, "^age_fit <- "), ro_line(code, "^ages <- "))
  expect_false(anyNA(at))
})

test_that("SR1202: a session draws the same objects (the build, the content run, the report's own code)", {
  skip_on_cran()
  skip_if_not_installed("ggplot2")
  d <- ro_study()
  on.exit(unlink(d, recursive = TRUE), add = TRUE)
  ro_write(d, ro_yaml())
  x <- ro_read(d)
  sub <- tflspec::adsl[seq_len(40L), ]
  sub <- sub[sub$SAFFL == "Y" & sub$AGE > 40, ]
  fit <- unname(stats::fitted(stats::lm(AGE ~ SEX, data = sub)))
  owd <- setwd(d)
  on.exit(setwd(owd), add = TRUE)
  p <- tflspec:::.output_build_content(x$o, x$st)
  expect_length(p$layers, 2L)
  expect_equal(p$data$AGE, sub$AGE, ignore_attr = TRUE)
  expect_equal(p$data$fit, fit, tolerance = 1e-10, ignore_attr = TRUE)
  # a data given by its name is taken as given, and the objects read it
  few <- data.frame(SEX = rep(c("F", "M"), 3L), AGE = c(41, 50, 43, 52, 45, 54))
  p <- tfl_content_run(x$ro, list(adsl_sub = few), study = x$st)
  expect_equal(p$data$fit, rep(c(43, 52), 3L), tolerance = 1e-10)
  # an object given by its name too
  p <- tfl_content_run(x$ro, list(adsl_sub = few, ages = data.frame(SEX = "F", AGE = 1, fit = 2)), study = x$st)
  expect_identical(p$data$fit, 2)
  # the report's own code reads them
  data <- tflspec:::.own_content_data(x$ro, x$st, d)
  expect_s3_class(data$age_fit, "lm")
  expect_equal(data$ages$fit, fit, tolerance = 1e-10, ignore_attr = TRUE)
})

test_that("SR1203: what the ARD reads is made in the ARD program from the same definition", {
  skip_on_cran()
  d <- ro_study()
  on.exit(unlink(d, recursive = TRUE), add = TRUE)
  reads <- c("  - id: FITS", "    method: custom", "    code: !r cards::ard_continuous(ages, variables = \"fit\")")
  ro_write(d, ro_yaml(more = reads))
  line <- function(code, rx) {
    l <- unlist(strsplit(code, "\n", fixed = TRUE))
    l[grep(rx, l)[1L]]
  }
  st <- tfl_read_study_spec(d)
  ard <- tfl_ard_code(st, "F-1", save = FALSE)
  for (rx in c("^age_fit <- ", "^ages <- ")) {
    expect_false(is.na(line(ard, rx)))
    expect_identical(line(ard, rx), line(ro_program(d), rx))
  }
  # what no item of the ARD reads is the figure's alone: not in the ARD program
  ro_write(d, ro_yaml(more = ro_item))
  ard <- tfl_ard_code(tfl_read_study_spec(d), "F-1", save = FALSE)
  expect_false(any(grepl("age_fit|ages", ard)))
  # an item made from one that makes an ARD is a step of the ARD, not an
  # object of the report
  ro_write(d, ro_yaml(more = c(ro_item, "  - id: N_SEX", "    type: value",
                               "    code: !r nrow(.ard_sex)")))
  expect_false(is.na(ro_line(tfl_ard_code(tfl_read_study_spec(d), "F-1", save = FALSE), "^n_sex <- ")))
  expect_true(is.na(ro_line(ro_program(d), "^n_sex <- ")))
})

test_that("SR1204: a figure with no item that makes an ARD: built, and nothing joins the study ARD", {
  skip_on_cran()
  d <- ro_study()
  on.exit(unlink(d, recursive = TRUE), add = TRUE)
  ro_write(d, ro_yaml())
  ro_write(d, ro_yaml("F-2", more = ro_item), "F-2")
  st <- tfl_read_study_spec(d)
  # its own part: a line that says so; its program reads no ARD
  expect_match(paste(tfl_ard_code(st, "F-1", part = "body"), collapse = "\n"), "no analysis that makes an ARD")
  expect_true(is.na(ro_line(ro_program(d), "read_ard")))
  expect_null(suppressMessages(tfl_build_ard(st, dir = d, output_id = "F-1", save = FALSE)))
  # the study's: the other report's rows only, no file of it
  ard <- suppressMessages(tfl_build_ard(st, dir = d))
  expect_identical(unique(ard$output_id), "F-2")
  files <- list.files(file.path(d, "output", "ard", "report"))
  expect_identical(unique(tools::file_path_sans_ext(files)), "F-2")
  # a table with no ARD item still stops: its ARD is what it prints
  ro_write(d, c("id: T-1", "kind: table", "label: T",
                "template: {name: tflspec_v1/page_standard}", "data:", "  - {id: adsl_sub, from: ADSL}",
                "analysis:", "  - {id: FIT, type: model, data: adsl_sub, method: stats::lm, args: AGE ~ SEX}",
                "content:", "  - table_plan: {rows: [SEX]}"), "T-1")
  expect_error(tfl_ard_code(tfl_read_study_spec(d), "T-1"), class = "tflspec_no_report_ard")
})

# the values of F-1's items: in the ARD program, in the report's program and in
# a session.  Each program's data part is run; `names`: what to compare
ro_three <- function(d, names) {
  x <- ro_read(d)
  run <- function(code) {
    env <- new.env(parent = globalenv())
    eval(parse(text = tfl_helpers_code()), env)
    owd <- setwd(d)
    on.exit(setwd(owd), add = TRUE)
    tflspec:::.eval_study_code(code, env, x$st, ".", output_id = "F-1")
    mget(names, envir = env)
  }
  old <- tflspec:::.ctx_set(list(plain_ns = TRUE, study_setup = FALSE))
  on.exit(tflspec:::.ctx_set(old), add = TRUE)
  ard <- tfl_ard_code(x$st, "F-1", save = FALSE)
  data <- tfl_ard_code(x$st, "F-1", part = "data")
  owd <- setwd(d)
  on.exit(setwd(owd), add = TRUE)
  env <- new.env(parent = globalenv())
  given <- tflspec:::.contents_fig_data(x$ro, x$st, ".")
  for (n in names(given)) assign(n, given[[n]], envir = env)
  tflspec:::.fig_rows_eval(x$ro, given, x$st, env)
  list(ard = run(ard), program = run(data), session = mget(names, envir = env), rows = given)
}

# an item that makes an ARD and reads the values `nms`
ro_reads <- function(nms) c(
  "  - id: SEX", "    method: custom", "    data: adsl_sub",
  sprintf("    code: !r \"{list(%s); cards::ard_categorical(data, variables = 'SEX')}\"", paste(nms, collapse = ", ")))

ro_value <- function(id, code, ...) c(paste0("  - id: ", id), "    type: value", ..., paste0("    code: !r ", code))

test_that("SR1203: a value of a subset, of records, of a joined column: one result in both programs and a session", {
  skip_on_cran()
  d <- ro_study()
  on.exit(unlink(d, recursive = TRUE), add = TRUE)
  ro_write(d, ro_yaml(more = c(
    ro_value("older", "nrow(data)", "    data: adsl_sub", "    where: AGE > 65"),
    ro_value("of_pop", "nrow(population)", "    data: adsl_sub"),
    ro_value("of_set", "nrow(data)", "    dataset: ADSL", "    population: SAF"),
    ro_value("last_n", "nrow(adsl_sub)", "    data: adsl_sub"), ro_reads(c("older", "of_pop", "of_set", "last_n")))))
  r <- ro_three(d, c("older", "of_pop", "of_set", "last_n"))
  saf <- tflspec::adsl[seq_len(40L), ]
  saf <- saf[saf$SAFFL == "Y", ]
  want <- list(older = sum(saf$AGE > 65), of_pop = nrow(saf), of_set = nrow(saf), last_n = sum(saf$AGE > 40))
  expect_equal(r$session, want)
  expect_equal(r$program, want)
  expect_equal(r$ard, want)
})

test_that("SR1203: a value reads the report's named value, and its data with the report's code list", {
  skip_on_cran()
  d <- ro_study()
  on.exit(unlink(d, recursive = TRUE), add = TRUE)
  y <- ro_yaml(more = c(ro_value("over", "sum(data$AGE > cutoff)", "    data: adsl_sub"),
                        ro_value("sexes", "levels(data$SEX)", "    data: adsl_sub"), ro_reads(c("over", "sexes"))))
  y <- sub("^analysis:$", "codelists: {SEX: [M, F]}\nanalysis:\n  objects:\n  - {id: cutoff, code: !r 65}\n  analyses:", y)
  ro_write(d, y)
  r <- ro_three(d, c("over", "sexes"))
  expect_identical(r$session$sexes, c("M", "F"))
  expect_equal(r$program, r$session)
  expect_equal(r$ard, r$session)
  # the report's program has the list and the value too
  code <- ro_program(d)
  expect_false(is.na(ro_line(code, "^cutoff <- 65")))
})

test_that("SR1202: a figure with no data row: its objects are made in a session too", {
  skip_on_cran()
  d <- ro_study()
  on.exit(unlink(d, recursive = TRUE), add = TRUE)
  ro_write(d, c(
    "id: F-1", "kind: figure", "label: Ages",
    "template: {name: [tflspec_v1/page_standard, tflspec_v1/style_figure]}",
    "analysis:", ro_value("ages", "data.frame(AGE = data$AGE)", "    dataset: ADSL", "    population: SAF"),
    "content:", "  - ggplot: {data: !r ages}", "  - geom_histogram: {mapping: {x: AGE}, bins: 5}"))
  x <- ro_read(d)
  p <- tfl_content_run(x$ro, list(), study = x$st)
  expect_equal(nrow(p$data), sum(tflspec::adsl$SAFFL[seq_len(40L)] == "Y"))
})

test_that("SR1202: an item that reads a column of an ARD's name is the report's own", {
  a <- data.frame(output_id = "F", analysis_id = c("CNT", "v1", "v2"), type = c(NA, "value", "value"),
                  name = c("counts", NA, NA), code = c(NA, "sum(data$counts)", "sum(counts$stat)"))
  expect_identical(tflspec:::.ard_object_items(a), 2L)
})

test_that("a figure's data is read as the study given says it, not as its files on disk (SR1202)", {
  skip_on_cran()
  d <- ro_study()
  on.exit(unlink(d, recursive = TRUE), add = TRUE)
  yml <- file.path(d, "spec", "data.yml")
  now <- readLines(yml)
  # the study as a session holds it; the files on disk are behind: their path
  # has no file, then (below) their analysis set is another
  st <- tfl_read_study_spec(d)
  expect_true(any(grepl("adsl.xpt", now, fixed = TRUE)))
  writeLines(gsub("adsl.xpt", "adsl.rds", now, fixed = TRUE), yml)
  f <- tempfile(fileext = ".yml")
  writeLines(ro_yaml(), f)
  ro <- tfl_resolve_output(tfl_read_output(f), st)
  adsl <- as.data.frame(haven::read_xpt(file.path(d, "adam", "adsl.xpt")))
  want <- adsl$AGE[adsl$SAFFL == "Y" & adsl$AGE > 40]
  # a report with no file yet
  expect_equal(tfl_content_run(ro, list(), study = st)$data$AGE, want, ignore_attr = TRUE)
  # and one that has its file
  ro_write(d, ro_yaml())
  expect_equal(tfl_content_run(ro, list(), study = st)$data$AGE, want, ignore_attr = TRUE)
  # an analysis set changed and not saved: the figure's subjects are the new set's
  younger <- sub("(SAFFL == [\"']Y[\"'])", "\\1 & AGE < 75", now)
  expect_false(identical(younger, now))
  writeLines(younger, yml)
  st <- tfl_read_study_spec(d)
  writeLines(now, yml)
  p <- tfl_content_run(ro, list(), study = st)
  expect_equal(p$data$AGE, adsl$AGE[adsl$SAFFL == "Y" & adsl$AGE > 40 & adsl$AGE < 75], ignore_attr = TRUE)
  expect_lt(nrow(p$data), length(want))
})
