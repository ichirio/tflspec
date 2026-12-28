# SR0945-SR0960 (spec 3-23): tflspec_v1/t_event, the subjects meeting
# each condition (a row): an AE overview and an analysis-sets table from its
# own arguments only.  The package's sample data (fictional) only.

evt_skip <- function() {
  skip_on_cran()
  skip_if_not_installed("haven")
  skip_if_not_installed("cards")
  skip_if_not_installed("rtfreporter")
}

# A study of the sample data (ADSL, ADAE), every group or only `arms`
evt_study <- function(d, arms = NULL) {
  dir.create(file.path(d, "adam"), recursive = TRUE)
  for (x in c("adsl", "adae")) {
    v <- getExportedValue("tflspec", x)
    if (!is.null(arms)) v <- v[v$TRT01A %in% arms, , drop = FALSE]
    haven::write_xpt(tflspec:::.ai_chr(v), file.path(d, "adam", paste0(x, ".xpt")))
  }
  suppressMessages(.test_study_init(d, adam = "adam", study_id = "EVT-1"))
  copy_series_templates(d, series = "tflspec_v1")
  dir.create(file.path(d, "spec", "outputs"), showWarnings = FALSE)
  d
}

# The report written to the study; its ARD (a data frame) and RTF
evt_run <- function(d, id, tpl, rtf = TRUE, top = NULL) {
  f <- file.path(d, "spec", "outputs", paste0(id, ".yml"))
  writeLines(c(paste0("id: ", id), "kind: table", "label: Subjects by condition",
               "template:", "  name: tflspec_v1/t_event", tpl, top), f)
  st <- tfl_read_study_spec(d)
  ard <- suppressWarnings(suppressMessages(tfl_build_ard(st, dir = d, output_id = id, save = FALSE)))
  list(ard = as.data.frame(ard),
       rtf = if (rtf) suppressWarnings(suppressMessages(tfl_run_output(id, dir = d))))
}

# the AE overview's rows (ADaM IG names; AEREL as the sample data has it)
evt_ae <- c("  from: ADAE",
            "  where: !r TRTEMFL == \"Y\"",
            "  by: [TRT01A]",
            "  events:",
            "    - {id: ANY, label: Any TEAE}",
            "    - {id: REL, label: Any treatment-related TEAE, where: !r AEREL == \"RELATED\"}",
            "    - {id: SER, label: Any serious TEAE, where: !r AESER == \"Y\"}",
            "    - {id: DISC, label: Any TEAE leading to discontinuation, where: !r AEACN == \"DRUG WITHDRAWN\"}",
            "    - {id: DTH, label: Any TEAE leading to death, where: !r AESDTH == \"Y\"}",
            "    - {id: GR3, label: Any TEAE of grade 3 or higher, where: !r 'ATOXGR %in% c(\"3\", \"4\", \"5\")'}",
            "    - {id: NONE, label: No such event, where: !r AEOUT == \"NO SUCH\"}")

# n of each row and group in an ARD
evt_n <- function(a) {
  flat <- function(v) vapply(v, function(x) paste(unlist(x), collapse = ""), "")
  k <- a$analysis_id != "BIGN" & a$stat_name == "n"
  grp <- if ("group1_level" %in% names(a)) flat(a$group1_level[k]) else rep("", sum(k))
  stats::setNames(as.integer(unlist(a$stat[k])), paste(a$analysis_id[k], grp, sep = "@"))
}

# the key in plain R: the safety set's subjects with a TEAE meeting `keep`
evt_key <- function(arms, keep) {
  saf <- tflspec::adsl[tflspec::adsl$SAFFL == "Y" & tflspec::adsl$TRT01A %in% arms, ]
  ae <- tflspec::adae[tflspec::adae$TRTEMFL %in% "Y" & tflspec::adae$USUBJID %in% saf$USUBJID, ]
  ae <- ae[keep(ae), , drop = FALSE]
  arm <- saf$TRT01A[match(ae$USUBJID, saf$USUBJID)]
  vapply(arms, function(g) length(unique(ae$USUBJID[arm == g])), 1L)
}

evt_keys <- list(
  ANY = function(a) rep(TRUE, nrow(a)),
  REL = function(a) a$AEREL %in% "RELATED",
  SER = function(a) a$AESER %in% "Y",
  DISC = function(a) a$AEACN %in% "DRUG WITHDRAWN",
  DTH = function(a) a$AESDTH %in% "Y",
  GR3 = function(a) a$ATOXGR %in% c("3", "4", "5"),
  NONE = function(a) rep(FALSE, nrow(a)))

for (arms in list(c("Drug X", "Control"), "Drug X")) {
  test_that(sprintf("SR0945, SR0949-SR0952: an AE overview from its own arguments, %d group(s)", length(arms)), {
    evt_skip()
    d <- evt_study(withr::local_tempdir(), if (length(arms) == 1L) arms)
    r <- evt_run(d, "E-1", evt_ae)
    ids <- c("ANY", "REL", "SER", "DISC", "DTH", "GR3", "NONE")
    # one analysis a row, its id the row's (SR0952), the 0 row kept (SR0950)
    expect_identical(unique(r$ard$analysis_id), c("BIGN", ids, "ANY_RECORD"))
    n <- evt_n(r$ard)
    for (id in ids) {
      want <- evt_key(arms, evt_keys[[id]])
      got <- n[paste(id, names(want), sep = "@")]
      expect_identical(unname(got), unname(want), info = id)
    }
    # the denominator: each group's safety set (SR0949)
    big <- r$ard[r$ard$analysis_id == "ANY" & r$ard$stat_name == "N", ]
    saf <- tflspec::adsl[tflspec::adsl$SAFFL == "Y" & tflspec::adsl$TRT01A %in% arms, ]
    expect_setequal(as.integer(unlist(big$stat)), as.integer(table(as.character(saf$TRT01A))))
    # the labels are the table's, not the ARD's (SR0953); rows in the order written (SR0951)
    expect_false(any(grepl("Any TEAE", unlist(r$ard$variable), fixed = TRUE)))
    txt <- paste(readLines(r$rtf, warn = FALSE), collapse = "\n")
    at <- vapply(c("Any TEAE", "Any treatment-related TEAE", "Any serious TEAE",
                   "Any TEAE leading to discontinuation", "Any TEAE leading to death",
                   "Any TEAE of grade 3 or higher", "No such event"),
                 function(l) regexpr(l, txt, fixed = TRUE)[1L], 1L)
    expect_true(all(at > 0L))
    expect_false(is.unsorted(at))
  })
}

test_that("SR0948, SR0954: an analysis-sets table from its own arguments: rows on ADSL, no from, every subject", {
  evt_skip()
  d <- evt_study(withr::local_tempdir())
  r <- evt_run(d, "E-2", c(
    "  population: !unset",
    "  by: [TRT01A]",
    "  events:",
    "    - {id: SAF, label: Safety analysis set, where: !r SAFFL == \"Y\", data: adsl_sub}",
    "    - {id: ITT, label: Intent-to-treat analysis set, where: !r ITTFL == \"Y\", data: adsl_sub}",
    "    - {id: DTH, label: Died, where: !r DTHFL == \"Y\", data: adsl_sub}"))
  expect_identical(unique(r$ard$analysis_id), c("BIGN", "SAF", "ITT", "DTH"))
  n <- evt_n(r$ard)
  sl <- tflspec::adsl
  fl <- c(SAF = "SAFFL", ITT = "ITTFL", DTH = "DTHFL")
  for (id in names(fl)) {
    want <- vapply(c("Drug X", "Control"), function(g) sum(sl[[fl[[id]]]] %in% "Y" & sl$TRT01A %in% g), 1L)
    expect_identical(unname(n[paste(id, names(want), sep = "@")]), unname(want), info = id)
  }
  expect_true(file.exists(r$rtf))
  expect_match(paste(readLines(r$rtf, warn = FALSE), collapse = "\n"), "Intent-to-treat analysis set", fixed = TRUE)
})

test_that("SR0957: total adds the Total column, all the groups' subjects", {
  evt_skip()
  d <- evt_study(withr::local_tempdir())
  r <- evt_run(d, "E-3", c(evt_ae[1:3], "  total: true", "  total_label: All", evt_ae[4:6]))
  k <- r$ard$analysis_id == "ANY" & r$ard$stat_name == "n" & !"group1" %in% names(r$ard) |
    r$ard$analysis_id == "ANY" & r$ard$stat_name == "n" & is.na(r$ard$group1)
  expect_identical(as.integer(unlist(r$ard$stat[k])),
                   sum(evt_key(c("Drug X", "Control"), evt_keys$ANY)))
  expect_match(paste(readLines(r$rtf, warn = FALSE), collapse = "\n"), "All", fixed = TRUE)
})

test_that("SR0955, SR0956: events and by are required; from is needed only when a row reads the records", {
  rep <- function(tpl) list(id = "X", kind = "table",
                            template = c(list(name = "tflspec_v1/t_event"), tpl))
  ev <- list(list(id = "SAF", label = "Safety", where = tfl_r("SAFFL == \"Y\""), data = "adsl_sub"))
  a <- tfl_arg_defs(template = "tflspec_v1/t_event")
  expect_true(all(a$required[a$name %in% c("events", "by")]))
  dflt <- stats::setNames(a$default, a$name)
  for (p in c("events", "from", "where")) expect_null(dflt[[p]], info = p)
  expect_error(tfl_template_resolve(rep(list(events = ev))), "needs by")
  expect_error(tfl_template_resolve(rep(list(by = "TRT01A"))), "events")
  # rows on the subjects only: no records row
  r <- tfl_template_resolve(rep(list(by = "TRT01A", events = ev)))
  expect_identical(vapply(r$ard$analysis_data, `[[`, "", "id"), "adsl_sub")
  # a row on the records without from: from is a missing argument (SR0956)
  e <- tryCatch(tfl_template_resolve(rep(list(by = "TRT01A", events = list(list(id = "ANY", label = "Any"))))),
                error = identity)
  expect_s3_class(e, "tflspec_template_args_missing")
  expect_identical(e$args, "from")
  # population defaults to the series' safety set (SR0954)
  expect_identical(unname(unlist(dflt$population)), "population_safety")
})

# the template resolved from a report of its own arguments (no study)
evt_resolve <- function(...) {
  tfl_template_resolve(list(id = "X", kind = "table",
                            template = c(list(name = "tflspec_v1/t_event"), list(...))))
}
evt_rows <- function(...) list(...)

test_that("SR0948: a row's data is one of the report's data rows; the error names the template, events, the row and the values (every rows column of enum[...])", {
  for (bad in c("ADSL", "adae")) {
    ev <- evt_rows(list(id = "SAF", label = "Safety", where = tfl_r("SAFFL == \"Y\""), data = bad))
    e <- tryCatch(evt_resolve(by = "TRT01A", from = "ADAE", events = ev), error = conditionMessage)
    expect_match(e, "t_event's events", fixed = TRUE, info = bad)
    expect_match(e, "row SAF", fixed = TRUE, info = bad)
    expect_match(e, "adsl_sub, rec_sub", fixed = TRUE, info = bad)
    expect_match(e, bad, fixed = TRUE, info = bad)
  }
  # the right values, and an empty one (rec_sub), pass
  ok <- evt_rows(list(id = "A", label = "a", data = "adsl_sub", where = tfl_r("SAFFL == \"Y\"")),
                 list(id = "B", label = "b", data = "rec_sub"), list(id = "C", label = "c"))
  expect_no_error(evt_resolve(by = "TRT01A", from = "ADAE", events = ok))
})

test_that("SR0945: an events row has an id; it is not the template's own analysis id (BIGN)", {
  ev <- evt_rows(list(id = "ANY", label = "Any"), list(label = "No id"))
  e <- tryCatch(evt_resolve(by = "TRT01A", from = "ADAE", events = ev), error = conditionMessage)
  expect_match(e, "events (row 2)", fixed = TRUE)
  expect_match(e, "id is needed", fixed = TRUE)
  for (id in "BIGN") {
    ev <- evt_rows(list(id = id, label = "Clash"))
    e <- tryCatch(evt_resolve(by = "TRT01A", from = "ADAE", events = ev), error = conditionMessage)
    expect_match(e, "analysis id of the template", fixed = TRUE, info = id)
    expect_match(e, "(row 1)", fixed = TRUE, info = id)
  }
})

test_that("SR0946, SR0947: the subjects are the analysis set and subject_where; the records are theirs, where narrows them", {
  evt_skip()
  d <- evt_study(withr::local_tempdir())
  sl <- tflspec::adsl
  ae <- tflspec::adae
  keep <- sl$SAFFL %in% "Y" & sl$AGE >= 50
  # records: ANY and SER on the kept subjects' TEAEs
  r <- evt_run(d, "E-4", c(evt_ae[1:3], "  subject_where: !r AGE >= 50",
                           "  events:",
                           "    - {id: ANY, label: Any TEAE}",
                           "    - {id: SER, label: Serious, where: !r AESER == \"Y\"}",
                           "    - {id: AGED, label: Aged 50 or more, where: !r AGE >= 50, data: adsl_sub}"), rtf = FALSE)
  n <- evt_n(r$ard)
  grp <- c("Drug X", "Control")
  want <- function(f) vapply(grp, function(g) {
    u <- sl$USUBJID[keep & sl$TRT01A %in% g]
    length(unique(ae$USUBJID[ae$TRTEMFL %in% "Y" & ae$USUBJID %in% u & f(ae)]))
  }, 1L)
  expect_identical(unname(n[paste("ANY", grp, sep = "@")]), unname(want(function(a) rep(TRUE, nrow(a)))))
  expect_identical(unname(n[paste("SER", grp, sep = "@")]), unname(want(function(a) a$AESER %in% "Y")))
  # a row on the subjects: the kept subjects, the same base as BIGN (SR0948, F5)
  expect_identical(unname(n[paste("AGED", grp, sep = "@")]),
                   unname(vapply(grp, function(g) sum(keep & sl$TRT01A %in% g), 1L)))
  bign <- r$ard[r$ard$analysis_id == "BIGN" & r$ard$stat_name == "n", ]
  expect_setequal(as.integer(unlist(bign$stat)), as.integer(vapply(grp, function(g) sum(keep & sl$TRT01A %in% g), 1L)))
})

test_that("SR1166, SR0948: all rows on adsl_sub, a population and subject_where given: BIGN and each row's N agree, the groups match", {
  evt_skip()
  d <- evt_study(withr::local_tempdir())
  sl <- tflspec::adsl
  r <- evt_run(d, "E-5", c(
    "  population: SAF",
    "  subject_where: !r AGE >= 50",
    "  by: [TRT01A]",
    "  events:",
    "    - {id: M, label: Male, where: !r SEX == \"M\", data: adsl_sub}",
    "    - {id: F, label: Female, where: !r SEX == \"F\", data: adsl_sub}",
    "    - {id: ALL, label: All, data: adsl_sub}"), rtf = FALSE)
  grp <- c("Drug X", "Control")
  keep <- sl$SAFFL %in% "Y" & sl$AGE >= 50
  want <- vapply(grp, function(g) sum(keep & sl$TRT01A %in% g), 1L)
  n <- evt_n(r$ard)
  bign <- r$ard[r$ard$analysis_id == "BIGN" & r$ard$stat_name == "n", ]
  bn <- stats::setNames(as.integer(unlist(bign$stat)),
                        vapply(bign$variable_level, function(x) paste(unlist(x), collapse = ""), ""))
  expect_identical(bn[grp], want)
  # the all-subjects row's N is BIGN, group by group; the groups are the same
  expect_identical(unname(n[paste("ALL", grp, sep = "@")]), unname(want))
  expect_setequal(sub("^ALL@", "", grep("^ALL@", names(n), value = TRUE)), names(bn))
  # the two sexes together are the kept subjects
  expect_identical(unname(n[paste("M", grp, sep = "@")] + n[paste("F", grp, sep = "@")]), unname(want))
})

test_that("SR1166: events given as a data.frame are checked as a list of rows is (a bad data value stops)", {
  ev <- data.frame(id = c("A", "B"), label = c("a", "b"), data = c("adsl_sub", "ADSL"),
                   stringsAsFactors = FALSE)
  e <- tryCatch(evt_resolve(by = "TRT01A", from = "ADAE", events = ev), error = conditionMessage)
  expect_match(e, "t_event's events", fixed = TRUE)
  expect_match(e, "row B", fixed = TRUE)
  expect_match(e, "adsl_sub, rec_sub", fixed = TRUE)
  ev$data[2L] <- "rec_sub"
  expect_no_error(evt_resolve(by = "TRT01A", from = "ADAE", events = ev))
})

test_that("SR1166: events as a data.frame with factor columns are read as text; an id twice stops naming it; EVT is a usable id (only BIGN is reserved, SR0952)", {
  ev <- data.frame(id = c("A", "EVT"), label = c("a", "b"), data = c("adsl_sub", "rec_sub"),
                   stringsAsFactors = TRUE)
  expect_no_error(evt_resolve(by = "TRT01A", from = "ADAE", events = ev))
  ev2 <- evt_rows(list(id = "A", label = "a"), list(id = "B", label = "b"), list(id = "A", label = "c"))
  e <- tryCatch(evt_resolve(by = "TRT01A", from = "ADAE", events = ev2), error = conditionMessage)
  expect_match(e, "\"A\" is in two rows", fixed = TRUE)
  expect_match(e, "row 3", fixed = TRUE)
  e <- tryCatch(evt_resolve(by = "TRT01A", from = "ADAE", events = evt_rows(list(id = "BIGN", label = "x"))),
                error = conditionMessage)
  expect_match(e, "analysis id of the template", fixed = TRUE)
})

test_that("SR1166: an enum column's bad value stops on another template too (sample_dm_rows, type)", {
  rows <- list(list(analysis_id = "AGE", variable = "AGE", type = "continuous"),
               list(analysis_id = "SEX", variable = "SEX", type = "numeric"))
  e <- tryCatch(tfl_template_resolve(list(id = "X", kind = "table", template = list(
    name = "tflspec_v1/sample_dm_rows", by = list("TRT01A"), dm_rows = rows))),
    error = conditionMessage)
  expect_match(e, "sample_dm_rows's dm_rows", fixed = TRUE)
  expect_match(e, "row SEX", fixed = TRUE)
  expect_match(e, "continuous, categorical", fixed = TRUE)
  expect_match(e, "numeric", fixed = TRUE)
})

test_that("SR1168: a subjects analysis on a population-derived data with no subjects_in keeps the set as its base (p = deaths / the set's N, not 100%)", {
  evt_skip()
  d <- evt_study(withr::local_tempdir())
  sl <- tflspec::adsl
  o <- tfl_set_report_set(spec_output("table", "T-D", label = "Deaths",
    ard = list(analysis_data = list(list(id = "adsl_dth", from = "ADSL", population = "SAF",
                                         where = "DTHFL == \"Y\"")),
               analyses = list(list(id = "DTH", method = "subjects", data = "adsl_dth",
                                    by = "TRT01A", variables = "DTH"))),
    content = list(tfl_item("table_plan", list(cols = "TRT01A")))), "SAF")
  tfl_write_output(o, file.path(d, "spec", "outputs", "T-D.yml"))
  st <- tfl_read_study_spec(d)
  a <- as.data.frame(suppressWarnings(suppressMessages(
    tfl_build_ard(st, dir = d, output_id = "T-D", save = FALSE))))
  grp <- c("Drug X", "Control")
  g <- vapply(a$group1_level, function(x) paste(unlist(x), collapse = ""), "")
  val <- function(nm) stats::setNames(as.numeric(unlist(a$stat[a$stat_name == nm])), g[a$stat_name == nm])
  dead <- vapply(grp, function(x) sum(sl$SAFFL %in% "Y" & sl$DTHFL %in% "Y" & sl$TRT01A %in% x), 1L)
  big <- vapply(grp, function(x) sum(sl$SAFFL %in% "Y" & sl$TRT01A %in% x), 1L)
  expect_equal(unname(val("n")[grp]), unname(dead))
  expect_equal(unname(val("p")[grp]), unname(dead / big))
  expect_true(all(val("p")[grp] < 1))
})

test_that("SR0948: a table of rec_sub rows and adsl_sub rows together", {
  evt_skip()
  d <- evt_study(withr::local_tempdir())
  r <- evt_run(d, "E-6", c(evt_ae[1:3],
                           "  events:",
                           "    - {id: SAF, label: Safety set, where: !r SAFFL == \"Y\", data: adsl_sub}",
                           "    - {id: SER, label: Serious, where: !r AESER == \"Y\"}"))
  expect_identical(unique(r$ard$analysis_id), c("BIGN", "SAF", "SER", "ANY_RECORD"))
  n <- evt_n(r$ard)
  grp <- c("Drug X", "Control")
  sl <- tflspec::adsl
  expect_identical(unname(n[paste("SAF", grp, sep = "@")]),
                   unname(vapply(grp, function(g) sum(sl$SAFFL %in% "Y" & sl$TRT01A %in% g), 1L)))
  expect_identical(unname(n[paste("SER", grp, sep = "@")]), unname(evt_key(grp, evt_keys$SER)))
  expect_true(file.exists(r$rtf))
})

test_that("SR0949: the percentage's denominator is col_header_n_data's data (a non-default one), adsl_sub N by default", {
  evt_skip()
  d <- evt_study(withr::local_tempdir())
  sl <- tflspec::adsl
  grp <- c("Drug X", "Control")
  p_of <- function(r, id) {
    k <- r$analysis_id == id & r$stat_name == "p"
    stats::setNames(as.numeric(unlist(r$stat[k])),
                    vapply(r$group1_level[k], function(x) paste(unlist(x), collapse = ""), ""))
  }
  # default: adsl_sub (the safety set)
  r <- evt_run(d, "E-7", c(evt_ae[1:3], "  events:", "    - {id: ANY, label: Any TEAE}"), rtf = FALSE)
  nn <- evt_key(grp, evt_keys$ANY)
  big <- vapply(grp, function(g) sum(sl$SAFFL %in% "Y" & sl$TRT01A %in% g), 1L)
  expect_equal(unname(p_of(r$ard, "ANY")[grp]), unname(nn / big))
  # a data row of the report's own: its subjects are the denominator
  r2 <- evt_run(d, "E-8", c(evt_ae[1:3], "  col_header_n_data: adsl_ph", "  events:",
                            "    - {id: ANY, label: Any TEAE}"),
                rtf = FALSE,
                top = c("data:", "  - {id: adsl_ph, from: ADSL, population: SAF, where: !r AGE < 65}"))
  ph <- vapply(grp, function(g) sum(sl$SAFFL %in% "Y" & sl$AGE < 65 & sl$TRT01A %in% g), 1L)
  big2 <- r2$ard[r2$ard$analysis_id == "BIGN" & r2$ard$stat_name == "n", ]
  expect_setequal(as.integer(unlist(big2$stat)), as.integer(ph))
  expect_false(isTRUE(all.equal(unname(p_of(r2$ard, "ANY")[grp]), unname(p_of(r$ard, "ANY")[grp]))))
})

test_that("SR0951: the rows are in the order written, not the ARD's", {
  evt_skip()
  d <- evt_study(withr::local_tempdir())
  r <- evt_run(d, "E-9", c(evt_ae[1:3], "  events:",
                           "    - {id: ZZ, label: Zed row}",
                           "    - {id: AA, label: Alpha row, where: !r AESER == \"Y\"}",
                           "    - {id: MM, label: Mid row, where: !r AESDTH == \"Y\"}"))
  ids <- c("ZZ", "AA", "MM")
  expect_false(identical(ids, sort(ids)))
  txt <- paste(readLines(r$rtf, warn = FALSE), collapse = "\n")
  at <- vapply(c("Zed row", "Alpha row", "Mid row"), function(l) regexpr(l, txt, fixed = TRUE)[1L], 1L)
  expect_true(all(at > 0L))
  expect_false(is.unsorted(at))
  # (the ARD's own order is not the table's)
  expect_false(identical(order(match(unique(r$ard$analysis_id), c("BIGN", sort(ids)))), seq_along(unique(r$ard$analysis_id))) &&
                 identical(unique(r$ard$analysis_id)[-1L], ids))
})

test_that("SR0957: Total is the last column, n and p; total: false has none", {
  evt_skip()
  d <- evt_study(withr::local_tempdir())
  tot <- function(a, st) {
    k <- a$analysis_id == "ANY" & a$stat_name == st & (!"group1" %in% names(a) | is.na(a$group1))
    as.numeric(unlist(a$stat[k]))
  }
  r <- evt_run(d, "E-10", c(evt_ae[1:3], "  total: true", "  total_label: All persons", evt_ae[4:5]))
  sl <- tflspec::adsl
  nall <- sum(sl$SAFFL %in% "Y")
  expect_equal(tot(r$ard, "n"), sum(evt_key(c("Drug X", "Control"), evt_keys$ANY)))
  expect_equal(tot(r$ard, "p"), sum(evt_key(c("Drug X", "Control"), evt_keys$ANY)) / nall)
  txt <- paste(readLines(r$rtf, warn = FALSE), collapse = "\n")
  at <- vapply(c("Drug X", "Control", "All persons"), function(l) regexpr(l, txt, fixed = TRUE)[1L], 1L)
  expect_true(all(at > 0L))
  expect_equal(unname(which.max(at)), 3L)
  r0 <- evt_run(d, "E-11", c(evt_ae[1:3], "  total: false", "  total_label: All persons", evt_ae[4:5]))
  expect_false(grepl("All persons", paste(readLines(r0$rtf, warn = FALSE), collapse = "\n"), fixed = TRUE))
  expect_length(tot(r0$ard, "n"), 0L)
})

test_that("SR0958: the rows are flat (the template puts no indent; the report adds plan_cell_style cards after)", {
  r <- evt_resolve(by = "TRT01A", from = "ADAE", events = evt_rows(list(id = "ANY", label = "Any")))
  cards <- vapply(r$content, function(cd) names(cd)[1L], "")
  expect_false(any(grepl("indent|cell_style", cards)))
  expect_false(any(grepl("indent", unlist(r$content), fixed = TRUE)))
})

test_that("SR0959: max_rows pages the rows; col_header makes the column headings", {
  evt_skip()
  d <- evt_study(withr::local_tempdir())
  r <- evt_run(d, "E-12", c(evt_ae[1:3], "  max_rows: 3", "  col_header:",
                            "    - {line: '1', cols: row_label, text: Condition rows}",
                            "    - {line: '1', cols: .values, span: each, text: \"{col} / N={n}\"}", evt_ae[4:10]))
  txt <- paste(readLines(r$rtf, warn = FALSE), collapse = "\n")
  expect_match(txt, "Condition rows", fixed = TRUE)
  expect_match(txt, "Drug X / N=", fixed = TRUE)
  # 7 rows, 3 a page: 3 pages (page breaks between)
  expect_gte(lengths(regmatches(txt, gregexpr("\\\\sect(?![a-z])", txt, perl = TRUE))), 2L)
})

test_that("SR0960: no record counts or severity breakdowns in this version; a risk difference only for a ref_group (SR1484)", {
  evt_skip()
  d <- evt_study(withr::local_tempdir())
  r <- evt_run(d, "E-13", evt_ae, rtf = FALSE)
  expect_true(all(r$ard$stat_name %in% c("n", "N", "p")))
  a <- tfl_arg_defs(template = "tflspec_v1/t_event")
  expect_false(any(grepl("severity|grade|records|n_events", a$name)))
  expect_setequal(grep("risk|diff", a$name, value = TRUE), c("risk_diff_method", "risk_diff_cell"))
})

# ---- the number of events (SR1309, SR1318) and the indent (SR1310) ----------

# the events of an ARD: row id, the by values (by variable name -> level) and
# the count, for the rows of the statistic `events`
evt_events <- function(a, by, stats = "events") {
  a <- as.data.frame(a)
  a <- a[a$stat_name %in% stats & !a$analysis_id %in% c("BIGN", "ANY_RECORD"), , drop = FALSE]
  one <- function(x) vapply(x, function(v) if (length(v)) as.character(v[[1L]]) else NA_character_, "")
  lv <- function(key) {
    out <- rep("Total", nrow(a))
    for (g in grep("^group[0-9]+$", names(a), value = TRUE)) {
      on <- a[[g]] %in% key
      out[on] <- one(a[[paste0(g, "_level")]][on])
    }
    out
  }
  out <- data.frame(id = as.character(a$analysis_id), stat = as.character(a$stat_name), stringsAsFactors = FALSE)
  for (b in by) out[[b]] <- lv(b)
  out$events <- vapply(a$stat, function(s) as.numeric(s[[1L]]), 0)
  out
}

# the plain R key: the safety set's TEAE records, with the subject's by values,
# those meeting `keep`
evt_plain_events <- function(by, keep = NULL) {
  saf <- tflspec::adsl[tflspec::adsl$SAFFL == "Y", ]
  ae <- tflspec::adae[tflspec::adae$TRTEMFL %in% "Y" & tflspec::adae$USUBJID %in% saf$USUBJID, ]
  for (b in by) ae[[b]] <- saf[[b]][match(ae$USUBJID, saf$USUBJID)]
  if (!is.null(keep)) ae <- ae[keep(ae), , drop = FALSE]
  ae
}

evt_ev_rows <- c(evt_ae[5:11], "    - {id: SUBJ, label: Subjects who died, where: !r DTHFL == \"Y\", data: adsl_sub}")

test_that("SR1309, SR1318: event_count is the records of each row, as plain R counts them; a row of the subjects has no events (no statistic)", {
  evt_skip()
  d <- evt_study(withr::local_tempdir())
  for (by in list("TRT01A", c("TRT01A", "SEX"))) {
    id <- paste0("E-ev", length(by))
    r <- evt_run(d, id, c("  from: ADAE", "  where: !r TRTEMFL == \"Y\"",
                          paste0("  by: [", paste(by, collapse = ", "), "]"), "  total: true",
                          "  event_count: true", "  events:", evt_ev_rows))
    ev <- evt_events(r$ard, by)
      # (a row of the subjects has no events of its own: no `events` row)
    expect_false("SUBJ" %in% ev$id)
    expect_setequal(unique(ev$id), c("ANY", "REL", "SER", "DISC", "DTH", "GR3", "NONE"))
    for (i in seq_len(nrow(ev))) {
      ae <- evt_plain_events(by, evt_keys[[ev$id[i]]])
      for (b in by) if (!identical(ev[[b]][i], "Total")) ae <- ae[ae[[b]] %in% ev[[b]][i], , drop = FALSE]
      if (any(ev[i, by] == "Total")) ae <- ae[Reduce(`&`, lapply(by, function(b) !is.na(ae[[b]]) & nzchar(as.character(ae[[b]])))), , drop = FALSE]
      expect_identical(ev$events[i], as.numeric(nrow(ae)), label = paste(id, ev$id[i], paste(unlist(ev[i, by]), collapse = "/")))
    }
    # a row nobody has: 0 events, and its subjects 0 (the row is kept)
    expect_true(all(ev$events[ev$id == "NONE"] == 0))
    # the subjects are as without event_count (the n rows of the same report)
    off <- evt_run(d, paste0(id, "N"), c("  from: ADAE", "  where: !r TRTEMFL == \"Y\"",
                                          paste0("  by: [", paste(by, collapse = ", "), "]"), "  total: true",
                                          "  events:", evt_ev_rows), rtf = FALSE)
    subj <- function(a) evt_events(a, by, c("n", "N", "p"))
    expect_identical(subj(r$ard), subj(off$ard), label = id)
  }
})

test_that("SR1309: the same numbers as t_hierarchy's any row for the same records", {
  evt_skip()
  d <- evt_study(withr::local_tempdir())
  e <- evt_run(d, "E-evh", c("  from: ADAE", "  where: !r TRTEMFL == \"Y\"", "  by: [TRT01A]", "  total: true",
                             "  event_count: true", "  events:", "    - {id: ANY, label: Any TEAE}"), rtf = FALSE)
  writeLines(c("id: H-evh", "kind: table", "label: Records by hierarchy", "template:", "  name: tflspec_v1/t_hierarchy",
               "  population: SAF", "  from: ADAE", "  by: [TRT01A]", "  hierarchy: [AEBODSYS, AEDECOD]", "  total: true",
               "  event_count: true", "data:", "  - id: rec_sub", "    where: !r TRTEMFL == \"Y\""),
             file.path(d, "spec", "outputs", "H-evh.yml"))
  st <- tfl_read_study_spec(d)
  h <- suppressWarnings(suppressMessages(tfl_build_ard(st, dir = d, output_id = "H-evh", save = FALSE)))
  h <- as.data.frame(h)
  h <- h[h$stat_name %in% "events" & h$variable %in% "..ard_hierarchical_overall..", , drop = FALSE]
  one <- function(x) vapply(x, function(v) if (length(v)) as.character(v[[1L]]) else "Total", "")
  # (the Total's rows have no by group in t_hierarchy's ARD: the first group is the measure)
  hv <- stats::setNames(vapply(h$stat, function(s) as.numeric(s[[1L]]), 0), one(h$group1_level))
  names(hv)[names(hv) %in% "Events"] <- "Total"
  ev <- evt_events(e$ard, "TRT01A")
  expect_identical(stats::setNames(ev$events, ev$TRT01A)[sort(names(hv))], hv[sort(names(hv))])
  expect_length(hv, 3L)
})

test_that("SR1309: total_label names the Total column, the events column is Events; no from stops", {
  evt_skip()
  d <- evt_study(withr::local_tempdir())
  r <- evt_run(d, "E-evt", c(evt_ae[1:3], "  event_count: true",
                             "  total: true", "  total_label: All", evt_ae[4:6]))
  txt <- paste(readLines(r$rtf, warn = FALSE), collapse = "\n")
  expect_true(grepl("Events", txt, fixed = TRUE))
  expect_true(grepl("All", txt, fixed = TRUE))
  # (a row of the subjects only: no records, so no from is needed)
  expect_no_error(evt_run(d, "E-evf", c("  by: [TRT01A]", "  event_count: true", "  events:",
                                        "    - {id: SAF, label: Safety, where: !r SAFFL == \"Y\", data: adsl_sub}"), rtf = FALSE))
})

test_that("SR1318: the events cell of a row of the subjects is empty in the finished table, the others' are as before", {
  evt_skip()
  d <- evt_study(withr::local_tempdir())
  for (tot in c("false", "true")) {
    r <- evt_run(d, paste0("E-evs", tot), c("  from: ADAE", "  where: !r TRTEMFL == \"Y\"", "  by: [TRT01A]",
                                           paste0("  total: ", tot), "  event_count: true", "  events:",
                                           "    - {id: ANY, label: Any TEAE}",
                                           "    - {id: NOBODY, label: Any fatal TEAE, where: !r AEOUT == \"NO SUCH\"}",
                                           "    - {id: DIED, label: Died, where: !r DTHFL == \"Y\", data: adsl_sub}"))
    ev <- evt_events(r$ard, "TRT01A")
    expect_setequal(ev$id, c("ANY", "NOBODY"))
    expect_identical(sort(ev$events[ev$id == "ANY"]), if (tot == "true") c(326, 444, 770) else c(326, 444))
    txt <- paste(readLines(r$rtf, warn = FALSE), collapse = "\n")
    # the cells of a row (the RTF: `\\cell` ends each, its text after `\\ri0 `)
    cells <- function(label) {
      rows <- strsplit(txt, "\\row", fixed = TRUE)[[1L]]
      row <- rows[grepl(label, rows, fixed = TRUE)]
      expect_length(row, 1L)
      x <- strsplit(row, "\\cell", fixed = TRUE)[[1L]]
      x <- x[grepl("\\ri0", x, fixed = TRUE)]
      x <- sub("^.*\\\\ri0 ?", "", x)
      trimws(gsub("\\u160?", " ", x, fixed = TRUE))
    }
    died <- cells("Died")
    any <- cells("Any TEAE")
    n_col <- if (tot == "true") 3L else 2L
    expect_length(died, 1L + 2L * n_col)
    # (the label, then n (%) and events of each group: the events' cells are empty)
    expect_true(all(nzchar(died[1L + seq(1L, 2L * n_col, by = 2L)])))
    expect_identical(died[1L + seq(2L, 2L * n_col, by = 2L)], rep("", n_col))
    expect_true(all(nzchar(any[-1L])))
    # (a row on the records that nobody has: 0 events, printed as 0, not empty)
    nobody <- cells("Any fatal TEAE")
    expect_identical(nobody[1L + seq(2L, 2L * n_col, by = 2L)], rep("0", n_col))
  }
})

test_that("SR1309: with the default event_count (false) the ARD and the table are as they were", {
  evt_skip()
  d <- evt_study(withr::local_tempdir())
  r <- evt_run(d, "E-ev0", evt_ae, rtf = FALSE)
  expect_true(all(r$ard$stat_name %in% c("n", "N", "p")))
  expect_false(any(grepl("^group[0-9]+$", names(r$ard)) & vapply(r$ard, function(v) "MEASURE" %in% v, NA)))
})

test_that("SR1310: a row's indent puts its label under the one above; none (0) leaves it as it was", {
  ev <- evt_rows(list(id = "ANY", label = "Any TEAE"),
                 list(id = "REL", label = "Related", indent = 1),
                 list(id = "SER", label = "Serious", indent = 2),
                 list(id = "NONE", label = "None", indent = 0))
  r <- evt_resolve(by = "TRT01A", from = "ADAE", events = ev)
  card <- r$content[[which(vapply(r$content, function(cd) identical(cd$fn, "plan_labels"), NA))[1L]]]$args$variable
  expect_identical(card$ANY, "Any TEAE")
  expect_identical(card$REL, paste0(strrep(" ", 4L), "Related"))
  expect_identical(card$SER, paste0(strrep(" ", 8L), "Serious"))
  expect_identical(card$NONE, "None")
  # (indent is a whole number of levels, 0 or more: it is named in the error)
  for (bad in list(-1, 1.5, "deep")) {
    e <- tryCatch(evt_resolve(by = "TRT01A", from = "ADAE",
                              events = evt_rows(list(id = "A", label = "A", indent = bad))), error = identity)
    expect_s3_class(e, "error")
    expect_match(conditionMessage(e), "indent", info = format(bad))
  }
})

test_that("SR1310: the indented label is in the table", {
  evt_skip()
  d <- evt_study(withr::local_tempdir())
  r <- evt_run(d, "E-evi", c("  from: ADAE", "  where: !r TRTEMFL == \"Y\"", "  by: [TRT01A]", "  events:",
                             "    - {id: ANY, label: Any TEAE}",
                             "    - {id: REL, label: Related, where: !r AEREL == \"RELATED\", indent: 1}"))
  txt <- paste(readLines(r$rtf, warn = FALSE), collapse = "\n")
  expect_true(grepl("Any TEAE", txt, fixed = TRUE))
  expect_true(grepl("Related", txt, fixed = TRUE))
  expect_false(grepl("indent", paste(names(r$ard), collapse = " ")))
})

test_that("SR1276: with no record at all t_event prints the empty text; records that meet no row keep their rows of 0; empty_text empty keeps the rows", {
  evt_skip()
  txt <- "No observations meet the reporting criteria."
  none <- c("  from: ADAE", "  by: [TRT01A]", "  where: !r USUBJID == \"NO-SUCH-ID\"",
            "  events:", "    - {id: ANY, label: Any TEAE}")
  # (no record at all: the sentence alone, no column header, no row)
  d <- evt_study(withr::local_tempdir())
  r <- evt_run(d, "E-EMPTY", none)
  rtf <- paste(readLines(r$rtf, warn = FALSE), collapse = "\n")
  expect_true(grepl(txt, rtf, fixed = TRUE))
  expect_false(grepl("Any TEAE", rtf, fixed = TRUE))
  expect_false(grepl("n (%)", rtf, fixed = TRUE))
  # (records, but none meets the row: the row of 0 stays, no sentence)
  r0 <- evt_run(d, "E-ZERO", c("  from: ADAE", "  by: [TRT01A]", "  events:",
                               "    - {id: NONE, label: Nothing met, where: !r AEOUT == \"NO SUCH\"}"))
  rtf0 <- paste(readLines(r0$rtf, warn = FALSE), collapse = "\n")
  expect_false(grepl(txt, rtf0, fixed = TRUE))
  expect_true(grepl("Nothing met", rtf0, fixed = TRUE))
  # (the sentence off: the rows of 0 as they are; a sentence of the report's own)
  re <- evt_run(d, "E-OFF", c(none, "  empty_text: !unset"))
  rtfe <- paste(readLines(re$rtf, warn = FALSE), collapse = "\n")
  expect_false(grepl(txt, rtfe, fixed = TRUE))
  expect_true(grepl("Any TEAE", rtfe, fixed = TRUE))
  rw <- evt_run(d, "E-OWN", c(none, "  empty_text: Nothing to show."))
  expect_true(grepl("Nothing to show.", paste(readLines(rw$rtf, warn = FALSE), collapse = "\n"), fixed = TRUE))
})
