# A data row's `join:` and `levels:` (spec 1-10-13 to 1-10-16-2, 2-3-12):
# the program, its run, its errors and the round trip of the file.
# Fictional data only.

dr_study <- function(rows, codelists = character()) {
  skip_if_not_installed("haven")
  skip_if_not_installed("cards")
  d <- tempfile("data-rows-")
  dir.create(file.path(d, "adam"), recursive = TRUE)
  adsl <- data.frame(USUBJID = c("1", "2", "3", "4"), SAFFL = "Y", SEX = c("F", "M", "F", "M"),
                     GRP = c("low", "high", "", "mid"), GRPN = c(1, 3, NA, 2))
  adlb <- data.frame(USUBJID = rep(c("1", "2", "3"), each = 2L), PARAMCD = rep(c("ALT", "AST"), 3L),
                     AVAL = c(10, 20, 11, 21, 12, 22))
  haven::write_xpt(adsl, file.path(d, "adam", "adsl.xpt"))
  haven::write_xpt(adlb, file.path(d, "adam", "adlb.xpt"))
  invisible(.test_study_init(d, adam = "adam", study_id = "ROWS"))
  copy_series_templates(d, series = "tflspec_v1")
  dir.create(file.path(d, "spec", "outputs"), recursive = TRUE, showWarnings = FALSE)
  writeLines(c("id: F-1", "kind: figure", "label: Rows",
               "template: {name: [tflspec_v1/page_standard, tflspec_v1/style_figure]}",
               codelists, "data:", rows,
               "analysis:", "  - {id: SEX, method: categorical, data: adsl_sub, variables: [SEX]}",
               "content:", "  - ggplot: {data: !r adsl_sub}", "  - geom_bar: {mapping: {x: SEX}}"),
             file.path(d, "spec", "outputs", "F-1.yml"))
  d
}

dr_read <- function(d) {
  st <- tfl_read_study_spec(d)
  list(st = st, ro = tfl_resolve_output(tfl_read_outputs(d)[["F-1"]], st))
}

dr_code <- function(d) gsub("\\s+", " ", paste(tfl_ard_code(tfl_read_study_spec(d), "F-1", part = "data"), collapse = "\n"))
dr_data <- function(d) {
  x <- dr_read(d)
  tflspec:::.own_content_data(x$ro, x$st, d)$adsl_sub
}

alt <- c("  - {id: alt, from: ADLB, where: PARAMCD == \"ALT\"}")
sub <- function(...) c("  - id: adsl_sub", "    from: ADSL", "    population: SAF", ...)

test_that("SR1195: join: adds another data row's variables by the subject, after where, before derive", {
  skip_on_cran()
  d <- dr_study(c(alt, sub("    join: {data: alt, vars: {ALT: AVAL}}", "    derive: {HIGH: !r ALT > 10}")))
  on.exit(unlink(d, recursive = TRUE), add = TRUE)
  code <- dr_code(d)
  expect_match(code, "left_join( select(alt, USUBJID, ALT = AVAL), by = \"USUBJID\", relationship = \"many-to-one\" )",
               fixed = TRUE)
  expect_match(code, "filter.*left_join.*HIGH = ALT > 10")
  got <- dr_data(d)
  expect_equal(as.numeric(got$ALT), c(10, 11, 12, NA))
  expect_equal(as.logical(got$HIGH), c(FALSE, TRUE, TRUE, NA))
  # the file again: the map as it was written
  o <- tfl_read_outputs(d)[["F-1"]]
  f <- file.path(d, "again.yml")
  tfl_write_output(o, f)
  expect_equal(yaml::read_yaml(f, handlers = list(r = identity))$data[[2L]]$join, list(data = "alt", vars = list(ALT = "AVAL")))
})

test_that("SR1196 SR1197: a key twice in the joined data, a name the row has: errors that name them", {
  skip_on_cran()
  d <- dr_study(c("  - {id: lab, from: ADLB}", sub("    join: {data: lab, vars: {ALT: AVAL}}")))
  on.exit(unlink(d, recursive = TRUE), add = TRUE)
  expect_error(suppressMessages(dr_data(d)), "adsl_sub: join: lab has more than one row of a USUBJID")
  # with the key that tells the rows apart, nothing is said (its own rows)
  d2 <- dr_study(c(alt, sub("    join: {data: alt, vars: {SEX: AVAL}}")))
  on.exit(unlink(d2, recursive = TRUE), add = TRUE)
  expect_error(suppressMessages(dr_data(d2)), "adsl_sub: join: SEX is already in it")
})

test_that("SR1199 SR1200 SR1201 SR1207: levels: the values in order, no code list on it, another value stops", {
  skip_on_cran()
  d <- dr_study(sub("    levels: {SEX: [M, F], GRP: {order_by: GRPN}}"))
  # (the study's own list of SEX: F, M, U)
  cl <- c("adam_meta:", "  variables:", "    - {dataset: ADSL, variable: SEX, codelist: CL.SEX}", "  codelists:",
          "    - {codelist: CL.SEX, value: F, order: 1}", "    - {codelist: CL.SEX, value: M, order: 2}",
          "    - {codelist: CL.SEX, value: U, order: 3}")
  study_list <- function(d) {
    st <- yaml::read_yaml(file.path(d, "study.yml"))
    st$settings$adam_levels <- "define_xml"
    write_study_yml(d, st)
    cat(cl, sep = "\n", file = file.path(d, "spec", "defaults.yml"), append = TRUE)
  }
  study_list(d)
  on.exit(unlink(d, recursive = TRUE), add = TRUE)
  code <- dr_code(d)
  expect_match(code, "set_levels(SEX = c(\"M\", \"F\"))", fixed = TRUE)
  got <- dr_data(d)
  expect_identical(levels(got$SEX), c("M", "F"))
  expect_identical(levels(got$GRP), c("low", "mid", "high"))
  expect_identical(sum(is.na(got$GRP)), 1L)
  f <- file.path(d, "again.yml")
  tfl_write_output(tfl_read_outputs(d)[["F-1"]], f)
  expect_equal(yaml::read_yaml(f)$data[[1L]]$levels, list(SEX = c("M", "F"), GRP = list(order_by = "GRPN")))
  # a row without it: the study's list as before
  d2 <- dr_study(sub())
  study_list(d2)
  on.exit(unlink(d2, recursive = TRUE), add = TRUE)
  expect_identical(levels(dr_data(d2)$SEX), c("F", "M", "U"))
  # a value not among the levels
  d3 <- dr_study(sub("    levels: {SEX: [F]}"))
  on.exit(unlink(d3, recursive = TRUE), add = TRUE)
  expect_error(suppressMessages(dr_data(d3)), "SEX.*\"M\"")
})

test_that("SR1253: levels: and codelists: of one variable in a report: an error that names it", {
  skip_on_cran()
  d <- dr_study(sub("    levels: {SEX: [M, F]}"),
                c("codelists:", "  SEX: [{value: F, label: Female}, {value: M, label: Male}]"))
  on.exit(unlink(d, recursive = TRUE), add = TRUE)
  expect_error(dr_read(d), "F-1: SEX has both `levels:` .*Keep one")
})

test_that("SR1195 SR1199: the review knows the columns a join adds, and names a levels: variable there is not", {
  skip_on_cran()
  rv <- function(...) {
    d <- dr_study(c(alt, sub(...)))
    on.exit(unlink(d, recursive = TRUE), add = TRUE)
    st <- tfl_read_study_spec(d)
    facts <- tfl_data_facts(list(ADSL = data.frame(USUBJID = "1", SAFFL = "Y", SEX = "F", GRP = "a", GRPN = 1),
                                 ADLB = data.frame(USUBJID = "1", PARAMCD = "ALT", AVAL = 1)))
    r <- as.data.frame(tfl_review_spec(ard = tflspec:::.ard_spec_of_study(st)$spec, facts = facts))
    r[r$rule %in% c("A01", "A02"), , drop = FALSE]
  }
  expect_identical(nrow(rv("    join: {data: alt, vars: {ALT: AVAL}}", "    arrange: [ALT]", "    keep: [ALT, SEX]")), 0L)
  expect_match(paste(rv("    levels: {SXE: [M, F]}")$message, collapse = " "), "SXE")
})

test_that("SR1199: keep: keeps the columns levels: reads", {
  skip_on_cran()
  d <- dr_study(sub("    where: GRP != \"\"", "    keep: [SEX]", "    levels: {GRP: {order_by: GRPN}}"))
  on.exit(unlink(d, recursive = TRUE), add = TRUE)
  expect_identical(levels(dr_data(d)$GRP), c("low", "mid", "high"))
})

test_that("a data row renamed: the join that reads it follows", {
  skip_on_cran()
  d <- dr_study(c(alt, sub("    join: {data: alt, vars: {ALT: AVAL}, by: [USUBJID]}")))
  on.exit(unlink(d, recursive = TRUE), add = TRUE)
  o <- tfl_output_rename(tfl_read_outputs(d)[["F-1"]], "alt", "alt_rows")
  cells <- unlist(lapply(tflspec:::.output_data_rows(o), function(r) r$join))
  expect_match(cells, "join(alt_rows, ALT = AVAL", fixed = TRUE)
})

test_that("join: and levels: as maps in a report made in R reach the sheets", {
  r <- tflspec:::.output_data_rows(list(kind = "table", ard = list(analysis_data = list(
    list(id = "adsl_sub", from = "ADSL", levels = list(SEX = c("M", "F")),
         join = list(data = "alt", vars = list(ALT = "AVAL")))))))
  expect_identical(r[[1L]]$levels, "SEX = c(\"M\", \"F\")")
  expect_identical(r[[1L]]$join, "join(alt, ALT = AVAL)")
})
