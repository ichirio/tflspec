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
    expect_identical(unique(r$ard$analysis_id), c("BIGN", ids))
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

test_that("SR0948: a row's data is one of rec_sub, adsl_sub; the error names the template, events, the row and the values (every rows column of enum[...])", {
  for (bad in c("ADSL", "adae")) {
    ev <- evt_rows(list(id = "SAF", label = "Safety", where = tfl_r("SAFFL == \"Y\""), data = bad))
    e <- tryCatch(evt_resolve(by = "TRT01A", from = "ADAE", events = ev), error = conditionMessage)
    expect_match(e, "t_event's events", fixed = TRUE, info = bad)
    expect_match(e, "row SAF", fixed = TRUE, info = bad)
    expect_match(e, "rec_sub, adsl_sub", fixed = TRUE, info = bad)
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
  expect_match(e, "rec_sub, adsl_sub", fixed = TRUE)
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
  expect_identical(unique(r$ard$analysis_id), c("BIGN", "SAF", "SER"))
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

test_that("SR0959: max_rows pages the rows; heading and value_header make the column headings", {
  evt_skip()
  d <- evt_study(withr::local_tempdir())
  r <- evt_run(d, "E-12", c(evt_ae[1:3], "  max_rows: 3", "  heading: Condition rows",
                            "  value_header: \"{col} / N={n}\"", evt_ae[4:10]))
  txt <- paste(readLines(r$rtf, warn = FALSE), collapse = "\n")
  expect_match(txt, "Condition rows", fixed = TRUE)
  expect_match(txt, "Drug X / N=", fixed = TRUE)
  # 7 rows, 3 a page: 3 pages (page breaks between)
  expect_gte(lengths(regmatches(txt, gregexpr("\\\\sect(?![a-z])", txt, perl = TRUE))), 2L)
})

test_that("SR0960: no record counts, severity breakdowns or risk differences in this version", {
  evt_skip()
  d <- evt_study(withr::local_tempdir())
  r <- evt_run(d, "E-13", evt_ae, rtf = FALSE)
  expect_true(all(r$ard$stat_name %in% c("n", "N", "p")))
  a <- tfl_arg_defs(template = "tflspec_v1/t_event")
  expect_false(any(grepl("severity|risk|diff|grade|records|n_events", a$name)))
})

# one statistic of each row and column of an ARD ("" the Total column)
evt_stat <- function(a, stat) {
  flat <- function(v) vapply(v, function(x) if (length(x) && !is.na(x[[1L]])) as.character(x[[1L]]) else "", "")
  k <- a$analysis_id != "BIGN" & a$stat_name == stat
  stats::setNames(as.integer(unlist(a$stat[k])), paste(a$analysis_id[k], flat(a$group1_level[k]), sep = "@"))
}

test_that("SR1309 SR1317 SR1318: event_count adds the number of records of each row beside n (%), in each group and the Total", {
  evt_skip()
  d <- evt_study(withr::local_tempdir())
  r <- evt_run(d, "E-6", c(evt_ae, "    - {id: MALE, label: Male, where: !r SEX == \"M\", data: adsl_sub}", "  total: true", "  event_count: true", "  event_count_header: No. of events"))
  saf <- tflspec::adsl[tflspec::adsl$SAFFL == "Y", ]
  ae <- tflspec::adae[tflspec::adae$TRTEMFL %in% "Y" & tflspec::adae$USUBJID %in% saf$USUBJID, ]
  arm <- saf$TRT01A[match(ae$USUBJID, saf$USUBJID)]
  got <- evt_stat(r$ard, "n_event")
  for (id in c("ANY", "SER", "NONE")) {
    on <- evt_keys[[id]](ae)
    want <- c(sum(on & arm == "Drug X"), sum(on & arm == "Control"), sum(on))
    expect_identical(unname(got[paste(id, c("Drug X", "Control", ""), sep = "@")]), want, info = id)
  }
  # a row on the subjects: their own rows
  expect_identical(got[["MALE@"]], sum(saf$SEX %in% "M"))
  # the subjects are as without it
  r0 <- evt_run(d, "E-7", c(evt_ae, "  total: true"), rtf = FALSE)
  n <- evt_stat(r$ard, "n")
  expect_identical(n[!startsWith(names(n), "MALE")], evt_stat(r0$ard, "n"))
  txt <- paste(readLines(r$rtf, warn = FALSE), collapse = "\n")
  expect_match(txt, "No. of events", fixed = TRUE)
  # value_header is the heading of one column a group: not with two
  expect_error(evt_resolve(by = "TRT01A", from = "ADAE", event_count = TRUE, value_header = "{col}",
                           events = evt_rows(list(id = "ANY", label = "Any"))), "value_header")
})

test_that("SR1310: an events row's indent indents its label; a value that is no whole number stops", {
  ev <- evt_rows(list(id = "SER", label = "Serious"), list(id = "REL", label = "Related", indent = 1),
                 list(id = "X", label = "Both", indent = 2))
  r <- evt_resolve(by = "TRT01A", from = "ADAE", events = ev)
  lab <- Filter(function(i) identical(i$fn, "plan_labels"), r$content)[[1L]]$args$variable
  nb <- function(k) strrep("\u00a0", k)
  expect_identical(unlist(lab), c(SER = "Serious", REL = paste0(nb(4), "Related"), X = paste0(nb(8), "Both")))
  for (bad in list(1.5, -1, "a")) {
    ev[[2L]]$indent <- bad
    expect_error(evt_resolve(by = "TRT01A", from = "ADAE", events = ev), "indent", info = bad)
  }
})

test_that("several by variables: a spanner line for each in the header, the first with its N (SR1319)", {
  r <- evt_resolve(by = c("TRT01A", "SEX"), from = "ADAE", heading = "Term",
                   events = evt_rows(list(id = "ANY", label = "Any")))
  h <- Filter(function(i) identical(i$fn, "plan_col_header"), r$content)[[1L]]$args$header
  txt <- unlist(lapply(h, function(x) as.character(x$text)))
  expect_identical(txt, c("{col1}\n(N={n1})", "{col2}", "Term", "n (%)"))
})
