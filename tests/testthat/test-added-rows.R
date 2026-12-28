# A report's own data rows: `method: subjects`, a denominator and the headings'
# N count subjects whatever the rows of their data (records stay over records);
# a row is made after those it reads, whatever the order as written; an event
# may read any data row of the report.  The package's sample data (fictional),
# each number beside plain R's.

ar_study <- function(env = parent.frame()) {
  d <- withr::local_tempdir(.local_envir = env)
  dir.create(file.path(d, "adam"))
  adsl <- .ai_chr(tflspec::adsl)
  # (subjects with events outside the safety set)
  adsl$SAFFL[which(adsl$SAFFL == "Y")[seq(1L, by = 9L, length.out = 10L)]] <- "N"
  ae <- .ai_chr(tflspec::adae)
  haven::write_xpt(adsl, file.path(d, "adam", "adsl.xpt"))
  haven::write_xpt(ae, file.path(d, "adam", "adae.xpt"))
  haven::write_xpt(.ai_chr(tflspec::adtte), file.path(d, "adam", "adtte.xpt"))
  .test_study_init(d, adam = "adam", study_id = "ADD-1")
  copy_series_templates(d, series = "tflspec_v1")
  list(dir = d, saf = adsl[adsl$SAFFL == "Y", ], ae = ae)
}

ar_write <- function(s, id, lines, kind = "table") {
  writeLines(c(paste("id:", id), paste("kind:", kind), "label: Fictional", lines),
             file.path(s$dir, "spec", "outputs", paste0(id, ".yml")))
}
ar_ard <- function(s, id, lines) {
  ar_write(s, id, lines)
  as.data.frame(suppressWarnings(suppressMessages(
    tfl_build_ard(tfl_read_study_spec(s$dir), dir = s$dir, output_id = id, save = FALSE))))
}
# a statistic of an analysis by group ("" the Total)
ar_stat <- function(a, id, stat) {
  k <- a$analysis_id == id & a$stat_name == stat
  g <- if (id == "BIGN") a$variable_level else a$group1_level
  g <- vapply(g[k], function(x) if (is.null(x) || is.na(x)) "" else as.character(x), "")
  stats::setNames(as.numeric(unlist(a$stat[k])), g)
}
# the subjects of `d`, each once, by arm (`total`: and all)
ar_subjects <- function(d, total = FALSE) {
  n <- tapply(d$USUBJID, d$TRT01A, function(x) length(unique(x)))
  c(stats::setNames(as.numeric(n), names(n)), if (total) stats::setNames(length(unique(d$USUBJID)), ""))
}
ar_same <- function(x, y) expect_equal(x[order(names(x))], y[order(names(y))])

ar_table <- function(data, analysis) c(
  "template: {name: [tflspec_v1/page_standard, tflspec_v1/style_table]}",
  "data:", "  - {id: adsl_sub, from: ADSL, population: SAF}", paste0("  - ", data),
  "analysis:", "  - {id: BIGN, method: categorical, data: adsl_sub, variables: TRT01A}", paste0("  - ", analysis),
  "content:", "  - table_plan: {cols: TRT01A, rows: {group: variable}}")

test_that("a count of subjects has distinct subjects on both sides, whatever its rows", {
  skip_on_cran()
  s <- ar_study()
  ae <- s$ae
  sev <- ae[ae$AESEV %in% "SEVERE" & ae$USUBJID %in% s$saf$USUBJID, ]
  inn <- ae[ae$USUBJID %in% s$saf$USUBJID, ]
  # (own R: the denominator's subjects are the ones counted among; the Total once each)
  code <- "{id: worst, from: ADAE, code: !r 'adae[adae$USUBJID %in% adsl_sub$USUBJID & adae$AESEV == \"SEVERE\", ]'}"
  a <- ar_ard(s, "T-1", ar_table(code, "{id: A, method: subjects, data: worst, by: TRT01A, variables: S, denominator: adsl_sub, overall: true}"))
  expect_gt(nrow(sev), length(unique(sev$USUBJID)))
  ar_same(ar_stat(a, "A", "n"), ar_subjects(sev, total = TRUE))
  ar_same(ar_stat(a, "A", "N"), ar_subjects(s$saf, total = TRUE))
  # (no subjects, set or denominator said: its own subjects, on both sides)
  a <- ar_ard(s, "T-2", ar_table("{id: ae_x, from: ADAE, subjects_in: none}",
                                 "{id: A, method: subjects, data: ae_x, by: TRT01A, variables: S, overall: true}"))
  ar_same(ar_stat(a, "A", "n"), ar_subjects(ae, total = TRUE))
  ar_same(ar_stat(a, "A", "N"), ar_subjects(ae, total = TRUE))
  # (a denominator of records, under subjects: with and without `method: subjects`)
  rows <- c("{id: ae_x, from: ADAE}", "{id: sev, from: ADAE, where: !r 'AESEV == \"SEVERE\"'}",
            "{id: one, from: sev, distinct: [USUBJID]}")
  a <- ar_ard(s, "T-3", ar_table(rows, c(
    "{id: A, method: subjects, data: sev, by: TRT01A, variables: S, denominator: ae_x, overall: true}",
    "{id: B, method: categorical, data: one, by: TRT01A, variables: AESEV, denominator: ae_x}")))
  ar_same(ar_stat(a, "A", "n"), ar_subjects(sev, total = TRUE))
  for (id in c("A", "B")) ar_same(ar_stat(a, id, "N"), ar_subjects(inn, total = id == "A"))
  # (both of several records a subject, no subjects' row)
  a <- ar_ard(s, "T-4", ar_table(c("{id: ae_x, from: ADAE, subjects_in: none}", "{id: sev, from: ae_x, where: !r 'AESEV == \"SEVERE\"'}"),
                                 "{id: A, method: subjects, data: sev, by: TRT01A, variables: S, denominator: ae_x}"))
  ar_same(ar_stat(a, "A", "n"), ar_subjects(ae[ae$AESEV %in% "SEVERE", ]))
  ar_same(ar_stat(a, "A", "N"), ar_subjects(ae))
})

test_that("records stay over records; over a row of subjects the check says so", {
  skip_on_cran()
  s <- ar_study()
  inn <- s$ae[s$ae$USUBJID %in% s$saf$USUBJID, ]
  sum_of <- function(v) vapply(split(unname(v), names(v)), sum, 1)
  records <- sum_of(stats::setNames(rep(1, nrow(inn)), inn$TRT01A))
  item <- "{id: A, method: categorical, data: ae_x, by: TRT01A, variables: AESEV, denominator: %s}"
  a <- ar_ard(s, "T-1", ar_table("{id: ae_x, from: ADAE}", sprintf(item, "ae_x")))
  n <- ar_stat(a, "A", "n")
  ar_same(sum_of(n), records)
  ar_same(ar_stat(a, "A", "N")[!duplicated(names(ar_stat(a, "A", "N")))], records)
  a <- ar_ard(s, "T-2", ar_table("{id: ae_x, from: ADAE}", sprintf(item, "adsl_sub")))
  expect_identical(ar_stat(a, "A", "n"), n)
  chk <- function(id) {
    m <- suppressMessages(tfl_check_spec(s$dir, adam = TRUE))
    m$message[m$output_id %in% id & grepl("n counts records", m$message)]
  }
  expect_match(chk("T-2"), "Its denominator, adsl_sub, has one row a subject", fixed = TRUE)
  expect_no_match(chk("T-1"), "Its denominator", fixed = TRUE)
})

test_that("t_event: the headings' N and an event read any data row of the report", {
  skip_on_cran()
  s <- ar_study()
  rep_of <- function(row) c(
    "template:", "  name: tflspec_v1/t_event", "  population: SAF", "  from: ADAE", "  by: TRT01A", "  total: true",
    "  col_header_n_data: ae_x", "  events:", "    - {id: ANY, label: Any event}",
    paste0("    - {id: SER, label: Serious, data: ", row, "}"),
    "data:", "  - {id: ae_x, from: ADAE}",
    "  - {id: ser, from: ADAE, code: !r 'adae[adae$AESER == \"Y\", ]'}")
  a <- ar_ard(s, "T-1", rep_of("ser"))
  inn <- s$ae[s$ae$USUBJID %in% s$saf$USUBJID, ]
  ar_same(ar_stat(a, "BIGN", "n"), ar_subjects(inn))
  ar_same(ar_stat(a, "ANY", "N"), ar_subjects(inn, total = TRUE))
  ar_same(ar_stat(a, "SER", "n"), ar_subjects(inn[inn$AESER == "Y", ], total = TRUE))
  ar_write(s, "T-1", rep_of("serious"))
  expect_error(tfl_resolve_output(tfl_read_output(file.path(s$dir, "spec", "outputs", "T-1.yml")), tfl_read_study_spec(s$dir)),
               "t_event's events (row SER): data is one of the report's data rows (adsl_sub, rec_sub, ae_x, ser); the report gives \"serious\"", fixed = TRUE)
})

test_that("a data row is made after those it reads, the order as written otherwise; a circle stops", {
  rows <- function(id, from = "ADAE", subjects_in = NA, join = NA, code = NA) {
    data.frame(output_id = "T-1", data_id = id, from = from, subjects_in = subjects_in, join = join, code = code)
  }
  ids <- function(...) .adata_sheet(list(analysis_data = rbind(...)))$data_id
  expect_identical(ids(rows("b"), rows("a"), rows("c", "a")), c("b", "a", "c"))
  expect_identical(ids(rows("c", "a"), rows("b"), rows("a")), c("b", "a", "c"))
  expect_identical(ids(rows("c", subjects_in = "s"), rows("s", "ADSL")), c("s", "c"))
  expect_identical(ids(rows("c", join = "join(os, OS = AVAL)"), rows("os", "ADTTE")), c("os", "c"))
  expect_identical(ids(rows("c", code = "adae[adae$USUBJID %in% k$USUBJID, ]"), rows("k")), c("k", "c"))
  # (a name its code makes itself is not the row of that name)
  expect_identical(ids(rows("c", code = "{ k <- adae; k }"), rows("k")), c("c", "k"))
  expect_identical(.adata_order(.adata_sheet(list(analysis_data = rbind(
    rows("x", "a"), rows("a", "b"), rows("b", "a")))))$circle, list(`T-1` = c("a", "b", "a")))
})

test_that("a template's row joins a row the report adds", {
  skip_on_cran()
  s <- ar_study()
  ar_write(s, "L-1", kind = "listing", c(
    "template:", "  name: tflspec_v1/l_records", "  population: SAF", "  from: ADAE", "  sort: [USUBJID, AESEQ]",
    "  columns:", "    - {vars: USUBJID, label: Subject, width: 30}", "    - {vars: OS, label: OS, width: 8}",
    "data:", "  - {id: os_x, from: ADTTE, where: !r 'PARAMCD == \"OS\"'}",
    "  - {id: lst_sub, join: {data: os_x, vars: {OS: AVAL}}}"))
  o <- tfl_resolve_output(tfl_read_output(file.path(s$dir, "spec", "outputs", "L-1.yml")), tfl_read_study_spec(s$dir))
  expect_identical(vapply(o$ard$analysis_data, `[[`, "", "id"), c("adsl_sub", "os_x", "lst_sub"))
  expect_identical(o$data$data, "lst_sub")
  m <- suppressMessages(tfl_check_spec(s$dir, build = TRUE))
  expect_identical(m$message[m$level %in% "error"], character())
})
