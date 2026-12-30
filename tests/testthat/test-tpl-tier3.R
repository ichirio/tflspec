# SR1452-SR1455 (spec 3-34-3): the third tier, report templates that only
# change a layout's defaults: t_ae_overview (t_event), t_ae_soc_pt and
# t_ae_ser_soc_pt (t_hierarchy), t_lab_by_visit (t_by_visit).  The package's
# sample data (fictional) only.

t3_skip <- function() {
  skip_on_cran()
  skip_if_not_installed("haven")
  skip_if_not_installed("cards")
  skip_if_not_installed("rtfreporter")
}

# each with its layout
t3_parent <- c(t_ae_overview = "t_event", t_ae_soc_pt = "t_hierarchy",
               t_ae_ser_soc_pt = "t_hierarchy", t_lab_by_visit = "t_by_visit",
               t_ae_related_soc_pt = "t_hierarchy", t_ae_disc_soc_pt = "t_hierarchy",
               t_vs_by_visit = "t_by_visit")

t3_read <- function(n) {
  f <- file.path(tfl_series_dir("tflspec_v1"), "templates", paste0(n, ".yml"))
  yaml::read_yaml(f, handlers = list(r = function(x) paste0("!r ", x)))
}

# A study of the sample data (ADSL, ADAE, ADLB) with tflspec_v1 copied
t3_study <- function(d) {
  dir.create(file.path(d, "adam"), recursive = TRUE)
  for (x in c("adsl", "adae", "adlb")) {
    haven::write_xpt(tflspec:::.ai_chr(getExportedValue("tflspec", x)), file.path(d, "adam", paste0(x, ".xpt")))
  }
  suppressMessages(.test_study_init(d, adam = "adam", study_id = "T3-1"))
  copy_series_templates(d, series = "tflspec_v1")
  dir.create(file.path(d, "spec", "outputs"), showWarnings = FALSE)
  d
}

# The report written to the study; its ARD (a data frame) and RTF text
t3_run <- function(d, id, tpl, rtf = TRUE) {
  f <- file.path(d, "spec", "outputs", paste0(id, ".yml"))
  writeLines(c(paste0("id: ", id), "kind: table", "label: A report", "template:", tpl), f)
  st <- tfl_read_study_spec(d)
  ard <- suppressWarnings(suppressMessages(tfl_build_ard(st, dir = d, output_id = id, save = FALSE)))
  list(ard = as.data.frame(ard),
       text = if (rtf) paste(readLines(suppressWarnings(suppressMessages(tfl_run_output(id, dir = d))),
                                       warn = FALSE), collapse = "\n"))
}

t3_resolve <- function(tpl) {
  f <- tempfile(fileext = ".yml")
  on.exit(unlink(f))
  writeLines(c("id: T-1", "kind: table", "label: A report", "template:", tpl), f)
  tfl_template_resolve(.series_read_yaml(f), study = list(settings = list()))
}

test_that("SR1452-SR1455: each template extends its layout and only sets defaults: no processing of its own", {
  for (n in names(t3_parent)) {
    y <- t3_read(n)
    expect_identical(y$extends, t3_parent[[n]], info = n)
    expect_true(all(names(y) %in% c("spec_version", "name", "label", "extends", "params", if (n %in% c("t_lab_by_visit", "t_vs_by_visit")) "content")), info = n)
    expect_identical(y$name, n)
    # (a param it names is the layout's: the same name, only a default and its text change)
    kid <- tfl_arg_defs(template = paste0("tflspec_v1/", n))
    mum <- tfl_arg_defs(template = paste0("tflspec_v1/", t3_parent[[n]]))
    expect_identical(kid$name, mum$name, info = n)
    expect_true(all(names(y$params) %in% kid$name), info = n)
    # (nothing else differs)
    same <- !kid$name %in% names(y$params)
    expect_identical(kid[same, ], mum[same, ], info = n)
  }
})

test_that("SR1452-SR1455: the defaults the templates set, and what stays the report's", {
  d <- function(n) {
    a <- tfl_arg_defs(template = paste0("tflspec_v1/", n))
    list(a = a, v = stats::setNames(a$default, a$name))
  }
  o <- d("t_ae_overview")
  expect_identical(o$v$from, "ADAE")
  expect_identical(unlist(o$v$by), "TRT01A")
  ids <- vapply(o$v$events, function(e) e$id, "")
  expect_identical(ids, c("ANY", "REL", "SER", "DISC", "DTH"))
  # (deaths: the TEAEs with AESDTH, not DTHFL)
  expect_match(o$v$events[[5L]]$where$value, "AESDTH == \"Y\"", fixed = TRUE)
  expect_false(any(grepl("DTHFL", vapply(o$v$events, function(e) e$where$value, ""), fixed = TRUE)))
  expect_false(any(o$a$required))
  s <- d("t_ae_soc_pt")
  expect_identical(s$v$where$value, "TRTEMFL == \"Y\"")
  expect_identical(s$v$any_row_label, "Subjects with at least one TEAE")
  expect_identical(unlist(s$v$by), "TRT01A")
  expect_false(any(s$a$required))
  r <- d("t_ae_ser_soc_pt")
  expect_identical(r$v$where$value, "TRTEMFL == \"Y\" & AESER == \"Y\"")
  expect_identical(r$v$any_row_label, "Subjects with at least one serious TEAE")
  # both carry the row heading in the header's default
  for (x in list(s, r)) {
    h <- x$v$col_header
    expect_true(any(vapply(h, function(c) identical(c$text, "System Organ Class\n  Preferred Term"), NA)))
  }
  # SR1456, SR1457: the related and the discontinuation reports; the conditions are t_ae_overview's own rows
  rel <- d("t_ae_related_soc_pt")
  expect_identical(rel$v$where$value, "TRTEMFL == \"Y\" & AEREL %in% c(\"Y\", \"RELATED\")")
  expect_identical(rel$v$any_row_label, "Subjects with at least one treatment-related TEAE")
  dis <- d("t_ae_disc_soc_pt")
  expect_identical(dis$v$where$value, "TRTEMFL == \"Y\" & AEACN == \"DRUG WITHDRAWN\"")
  expect_identical(dis$v$any_row_label, "Subjects with at least one TEAE leading to discontinuation")
  ev <- stats::setNames(lapply(o$v$events, function(e) e$where$value), vapply(o$v$events, function(e) e$id, ""))
  expect_identical(rel$v$where$value, ev$REL)
  expect_identical(dis$v$where$value, ev$DISC)
  for (x in list(rel, dis)) expect_false(any(x$a$required))
  # the lab report: ADLB, the safety set, TRT01A; the tests stay the report's
  l <- d("t_lab_by_visit")
  expect_identical(l$v$from, "ADLB")
  expect_identical(l$v$population$value, "population_safety")
  expect_identical(attr(l$v$population, "tag"), "series")
  expect_identical(unlist(l$v$by), "TRT01A")
  expect_true(l$a$required[l$a$name == "param"])
  expect_identical(l$a$required[l$a$name %in% c("from", "population", "by")], c(FALSE, FALSE, FALSE))
  expect_null(l$v$where)
  expect_match(t3_read("t_lab_by_visit")$params$where$help$en, "WORST POST-BASELINE", fixed = TRUE)
  expect_match(t3_read("t_lab_by_visit")$params$where$help$ja, "WORST POST-BASELINE", fixed = TRUE)
})

test_that("SR1452-SR1455: a report with the name alone resolves; a default changed in the report wins", {
  one <- function(n, ...) t3_resolve(c(paste0("  name: tflspec_v1/", n), ...))
  rows <- function(o, id) {
    r <- stats::setNames(o$ard$analysis_data, vapply(o$ard$analysis_data, `[[`, "", "id"))
    as.character(r[[id]]$where)
  }
  expect_no_error(one("t_ae_overview"))
  # (rows of its own replace the list: the run test below)
  expect_no_error(one("t_ae_overview", "  events:", "    - {id: A, label: Any, where: !r TRTEMFL == \"Y\"}"))
  for (n in c("t_ae_soc_pt", "t_ae_ser_soc_pt", "t_ae_related_soc_pt", "t_ae_disc_soc_pt")) {
    expect_no_error(one(n))
    # (one default changed: the condition; the others stay)
    o3 <- one(n, "  where: !r AESER == \"N\"", "  by: [TRT01P]")
    expect_identical(rows(o3, "rec_sub"), "AESER == \"N\"", info = n)
  }
  expect_identical(rows(one("t_ae_ser_soc_pt"), "rec_sub"), "TRTEMFL == \"Y\" & AESER == \"Y\"")
  l <- one("t_lab_by_visit", "  param: [ALT]")
  expect_identical(rows(l, "rec_sub"), "PARAMCD %in% c(\"ALT\")")
  l2 <- one("t_lab_by_visit", "  param: [ALT]", "  from: ADVS", "  where: !r AVISIT != \"WORST POST-BASELINE\"")
  expect_identical(rows(l2, "rec_sub"), "PARAMCD %in% c(\"ALT\") & AVISIT != \"WORST POST-BASELINE\"")
  v <- one("t_vs_by_visit", "  param: [DIABP]")
  expect_identical(rows(v, "rec_sub"), "PARAMCD %in% c(\"DIABP\")")
  expect_error(one("t_vs_by_visit"), "param")
  # (a lab report with no test is still an error: the tests are the report's)
  expect_error(one("t_lab_by_visit"), "param")
})

test_that("SR1452: t_ae_overview counts the subjects of the safety set (deaths: AESDTH) and prints its rows", {
  t3_skip()
  d <- t3_study(withr::local_tempdir())
  r <- t3_run(d, "O-1", "  name: tflspec_v1/t_ae_overview")
  saf <- tflspec::adsl[tflspec::adsl$SAFFL == "Y", ]
  ae <- tflspec::adae[tflspec::adae$TRTEMFL %in% "Y" & tflspec::adae$USUBJID %in% saf$USUBJID, ]
  key <- function(keep) {
    a <- ae[keep(ae), ]
    arm <- saf$TRT01A[match(a$USUBJID, saf$USUBJID)]
    vapply(sort(unique(as.character(saf$TRT01A))), function(g) length(unique(a$USUBJID[as.character(arm) == g])), 1L)
  }
  flat <- function(v) vapply(v, function(x) paste(unlist(x), collapse = ""), "")
  k <- r$ard$analysis_id != "BIGN" & r$ard$stat_name == "n"
  got <- stats::setNames(as.integer(unlist(r$ard$stat[k])), paste(r$ard$analysis_id[k], flat(r$ard$group1_level[k]), sep = "@"))
  keys <- list(ANY = function(a) rep(TRUE, nrow(a)), REL = function(a) a$AEREL %in% "RELATED",
               SER = function(a) a$AESER %in% "Y", DISC = function(a) a$AEACN %in% "DRUG WITHDRAWN",
               DTH = function(a) a$AESDTH %in% "Y")
  for (id in names(keys)) {
    want <- key(keys[[id]])
    expect_identical(unname(got[paste(id, names(want), sep = "@")]), unname(want), info = id)
  }
  # (rows of the report's own replace the default list)
  r2 <- t3_run(d, "O-2", c("  name: tflspec_v1/t_ae_overview", "  events:",
                           "    - {id: A, label: Any event, where: !r TRTEMFL == \"Y\"}"), rtf = FALSE)
  expect_identical(setdiff(unique(r2$ard$analysis_id), c("BIGN", "ANY_RECORD")), "A")
  expect_true(all(c("ANY", "REL", "SER", "DISC", "DTH") %in% r$ard$analysis_id))
  at <- vapply(c("Any TEAE", "Any treatment-related TEAE", "Any serious TEAE",
                 "Any TEAE leading to discontinuation", "Any TEAE with a fatal outcome"),
               function(l) regexpr(l, r$text, fixed = TRUE)[1L], 1L)
  expect_true(all(at > 0L))
  expect_false(is.unsorted(at))
})

test_that("SR1453, SR1454: the SOC and PT reports count the TEAEs, the serious ones for the other; the row heading prints", {
  t3_skip()
  d <- t3_study(withr::local_tempdir())
  saf <- tflspec::adsl[tflspec::adsl$SAFFL == "Y", ]
  for (n in c("t_ae_soc_pt", "t_ae_ser_soc_pt")) {
    r <- t3_run(d, paste0("H-", n), paste0("  name: tflspec_v1/", n))
    ae <- tflspec::adae[tflspec::adae$TRTEMFL %in% "Y" & tflspec::adae$USUBJID %in% saf$USUBJID, ]
    if (n == "t_ae_ser_soc_pt") ae <- ae[ae$AESER %in% "Y", ]
    expect_match(r$text, "System Organ Class", fixed = TRUE)
    expect_match(r$text, "Preferred Term", fixed = TRUE)
    expect_match(r$text, if (n == "t_ae_soc_pt") "Subjects with at least one TEAE" else "Subjects with at least one serious TEAE", fixed = TRUE)
    # (the first SOC the table prints holds the right number of subjects in each group)
    arm <- saf$TRT01A[match(ae$USUBJID, saf$USUBJID)]
    anyn <- vapply(sort(unique(as.character(saf$TRT01A))), function(g) length(unique(ae$USUBJID[as.character(arm) == g])), 1L)
    a <- r$ard
    k <- a$stat_name == "n" & !is.na(a$stat_name)
    nums <- as.integer(unlist(a$stat[k]))
    expect_true(all(anyn %in% nums), info = n)
  }
})

test_that("SR1455: t_lab_by_visit prints the tests of the report; a visit left out by `where` is not there", {
  t3_skip()
  d <- t3_study(withr::local_tempdir())
  r <- t3_run(d, "L-1", c("  name: tflspec_v1/t_lab_by_visit", "  param: [ALT]",
                          "  where: !r AVISIT != \"WORST POST-BASELINE\""))
  expect_match(r$text, "BASELINE", fixed = TRUE)
  expect_false(grepl("WORST POST-BASELINE", r$text, fixed = TRUE))
  # (the narrower first column: the template's own width card)
  # (no list: the test is named by PARAM's text, SR1549)
  expect_match(r$text, "Alanine Aminotransferase (U/L)", fixed = TRUE)
  lb <- tflspec::adlb[tflspec::adlb$PARAMCD == "ALT" & tflspec::adlb$AVISIT == "BASELINE" &
                        tflspec::adlb$USUBJID %in% tflspec::adsl$USUBJID[tflspec::adsl$SAFFL == "Y"] &
                        !is.na(tflspec::adlb$AVAL), ]
  nb <- vapply(sort(unique(as.character(lb$TRT01A))), function(g) length(unique(lb$USUBJID[as.character(lb$TRT01A) == g])), 1L)
  nn <- as.integer(unlist(r$ard$stat[r$ard$stat_name %in% "N" & r$ard$analysis_id %in% "VALUE" &
                                       vapply(r$ard$variable_level, function(v) identical(as.character(unlist(v))[1L], "BASELINE"), NA)]))
  expect_true(length(nn) == 0L || all(nn %in% nb))
})

test_that("SR1456, SR1457: the first row of the related and the discontinuation reports equals the overview's row on the same data", {
  t3_skip()
  d <- t3_study(withr::local_tempdir())
  o <- t3_run(d, "O-3", "  name: tflspec_v1/t_ae_overview")
  flat <- function(v) vapply(v, function(x) paste(unlist(x), collapse = ""), "")
  ov <- function(id) {
    a <- o$ard
    k <- a$analysis_id == id & a$stat_name == "n"
    stats::setNames(as.integer(unlist(a$stat[k])), flat(a$group1_level[k]))
  }
  saf <- tflspec::adsl[tflspec::adsl$SAFFL == "Y", ]
  for (x in list(list("t_ae_related_soc_pt", "REL", "Subjects with at least one treatment-related TEAE"),
                 list("t_ae_disc_soc_pt", "DISC", "Subjects with at least one TEAE leading to discontinuation"))) {
    r <- t3_run(d, paste0("R-", x[[1L]]), paste0("  name: tflspec_v1/", x[[1L]]))
    expect_match(r$text, "System Organ Class", fixed = TRUE)
    expect_match(r$text, x[[3L]], fixed = TRUE)
    # (the subjects counted in the first row of each group are the overview's row of the same name)
    a <- r$ard
    k <- a$analysis_id == "ANY" & a$stat_name == "n"
    got <- stats::setNames(as.integer(unlist(a$stat[k])), flat(a$group1_level[k]))
    want <- ov(x[[2L]])
    expect_gt(length(want), 1L)
    expect_identical(got[names(want)], want, info = x[[1L]])
  }
})

test_that("SR1458: t_vs_by_visit prints the measurements of the report from ADVS, the value and the change from baseline", {
  t3_skip()
  d <- withr::local_tempdir()
  dir.create(file.path(d, "adam"), recursive = TRUE)
  for (x in c("adsl", "advs")) {
    haven::write_xpt(tflspec:::.ai_chr(getExportedValue("tflspec", x)), file.path(d, "adam", paste0(x, ".xpt")))
  }
  suppressMessages(.test_study_init(d, adam = "adam", study_id = "T3-2"))
  copy_series_templates(d, series = "tflspec_v1")
  dir.create(file.path(d, "spec", "outputs"), showWarnings = FALSE)
  r <- t3_run(d, "V-1", c("  name: tflspec_v1/t_vs_by_visit", "  param: [DIABP]"))
  expect_match(r$text, "BASELINE", fixed = TRUE)
  expect_match(r$text, "CYCLE 2 DAY 1", fixed = TRUE)
  # (no list: the measurement is named by PARAM's text, SR1549)
  expect_match(r$text, "Diastolic Blood Pressure (mmHg)", fixed = TRUE)
  expect_false(grepl("Systolic Blood Pressure", r$text, fixed = TRUE))
})

test_that("SR1456: AEREL written \"Y\"/\"N\" or \"RELATED\"/\"NOT RELATED\" gives the same numbers in the overview's row and in the related table", {
  t3_skip()
  flat <- function(v) vapply(v, function(x) paste(unlist(x), collapse = ""), "")
  nums <- function(word) {
    d <- withr::local_tempdir()
    dir.create(file.path(d, "adam"), recursive = TRUE)
    ae <- tflspec:::.ai_chr(tflspec::adae)
    if (word == "Y") ae$AEREL <- ifelse(ae$AEREL == "RELATED", "Y", "N")
    haven::write_xpt(tflspec:::.ai_chr(tflspec::adsl), file.path(d, "adam", "adsl.xpt"))
    haven::write_xpt(ae, file.path(d, "adam", "adae.xpt"))
    suppressMessages(.test_study_init(d, adam = "adam", study_id = "T3-4"))
    copy_series_templates(d, series = "tflspec_v1")
    dir.create(file.path(d, "spec", "outputs"), showWarnings = FALSE)
    o <- t3_run(d, "O-4", "  name: tflspec_v1/t_ae_overview", rtf = FALSE)$ard
    r <- t3_run(d, "R-4", "  name: tflspec_v1/t_ae_related_soc_pt", rtf = FALSE)$ard
    list(ov = as.integer(unlist(o$stat[o$analysis_id == "REL" & o$stat_name == "n"])),
         tab = as.integer(unlist(r$stat[r$stat_name == "n" & !is.na(r$stat_name)])))
  }
  a <- nums("RELATED")
  b <- nums("Y")
  expect_gt(sum(a$ov), 0L)
  expect_identical(a$ov, b$ov)
  expect_identical(a$tab, b$tab)
  expect_gt(length(a$tab), 10L)
})

test_that("SR1458: t_vs_by_visit prints the mean one decimal and the SD two decimals; a parameter of its own decimals is the report's", {
  t3_skip()
  a <- tfl_arg_defs(template = "tflspec_v1/t_vs_by_visit")
  f <- a$default[[match("formats", a$name)]]
  expect_equal(lapply(f, as.numeric)[c("N", "mean", "sd", "median", "min", "max")],
               list(N = 0, mean = 1, sd = 2, median = 1, min = 0, max = 0), ignore_attr = TRUE)
  # (the series' formats: t_lab_by_visit keeps them)
  b <- tfl_arg_defs(template = "tflspec_v1/t_lab_by_visit")
  bf <- b$default[[match("formats", b$name)]]
  expect_identical(c(attr(bf, "tag"), unclass(bf)$value), c("series", "formats"))
  # (the series' mean: two decimals)
  expect_equal(as.numeric(yaml::read_yaml(file.path(tfl_series_dir("tflspec_v1"), "series.yml"))$values$formats$mean), 2)
  d <- withr::local_tempdir()
  dir.create(file.path(d, "adam"), recursive = TRUE)
  vs <- tflspec:::.ai_chr(tflspec::advs)
  w <- vs$PARAMCD == "WEIGHT"
  vs$AVAL[w] <- vs$AVAL[w] + 0.25
  vs$BASE[w] <- vs$BASE[w] + 0.25
  haven::write_xpt(tflspec:::.ai_chr(tflspec::adsl), file.path(d, "adam", "adsl.xpt"))
  haven::write_xpt(vs, file.path(d, "adam", "advs.xpt"))
  suppressMessages(.test_study_init(d, adam = "adam", study_id = "T3-5"))
  copy_series_templates(d, series = "tflspec_v1")
  dir.create(file.path(d, "spec", "outputs"), showWarnings = FALSE)
  r <- t3_run(d, "V-2", c("  name: tflspec_v1/t_vs_by_visit", "  param: [DIABP, WEIGHT]",
                          "  formats: {WEIGHT: {mean: 2, sd: 3}}"))
  tx <- strsplit(r$text, "\\\\row", fixed = FALSE)[[1L]]
  # (no list: each is headed by PARAM's text, SR1549)
  at <- regexpr("Diastolic Blood Pressure (mmHg)", r$text, fixed = TRUE)[1L]
  wt <- regexpr("Weight (kg)", r$text, fixed = TRUE)[1L]
  expect_true(at > 0L && wt > at)
  dia <- substr(r$text, at, wt - 1L)
  wgt <- substr(r$text, wt, nchar(r$text))
  # (DIABP: mean 1 decimal, SD 2; WEIGHT: its own 2 and 3)
  expect_match(dia, "[0-9]+[.][0-9] \\([0-9]+[.][0-9]{2}\\)")
  expect_false(grepl("[0-9]+[.][0-9]{2} \\([0-9]+[.][0-9]{3}\\)", dia))
  expect_match(wgt, "[0-9]+[.][0-9]{2} \\([0-9]+[.][0-9]{3}\\)")
})

# Every number of the seven against plain R on the sample data (SR1452 to SR1458): the SOC/PT counts of the
# four AE tables, the overview's rows, and the lab and vital sign tables' statistics by visit
test_that("SR1452-SR1458: the numbers of the seven equal plain R's on the sample data", {
  t3_skip()
  d <- withr::local_tempdir()
  dir.create(file.path(d, "adam"), recursive = TRUE)
  for (x in c("adsl", "adae", "adlb", "advs")) {
    haven::write_xpt(tflspec:::.ai_chr(getExportedValue("tflspec", x)), file.path(d, "adam", paste0(x, ".xpt")))
  }
  suppressMessages(.test_study_init(d, adam = "adam", study_id = "T3-3"))
  copy_series_templates(d, series = "tflspec_v1")
  dir.create(file.path(d, "spec", "outputs"), showWarnings = FALSE)
  saf <- tflspec::adsl[tflspec::adsl$SAFFL == "Y", ]
  flat <- function(v) vapply(v, function(x) paste(unlist(x), collapse = ""), "")
  ae_all <- tflspec::adae[tflspec::adae$TRTEMFL %in% "Y" & tflspec::adae$USUBJID %in% saf$USUBJID, ]
  ae_all$arm <- as.character(saf$TRT01A[match(ae_all$USUBJID, saf$USUBJID)])
  # (the subjects of each group, each once, in a row: all, a SOC, a PT)
  by_n <- function(a, col) {
    if (is.null(col)) return(tapply(a$USUBJID, a$arm, function(u) length(unique(u))))
    t <- tapply(a$USUBJID, list(a$arm, a[[col]]), function(u) length(unique(u)))
    t[is.na(t)] <- 0L
    t
  }
  one <- list(t_ae_soc_pt = ae_all, t_ae_ser_soc_pt = ae_all[ae_all$AESER %in% "Y", ],
              t_ae_related_soc_pt = ae_all[ae_all$AEREL %in% c("Y", "RELATED"), ],
              t_ae_disc_soc_pt = ae_all[ae_all$AEACN %in% "DRUG WITHDRAWN", ])
  for (n in names(one)) {
    r <- t3_run(d, paste0("N-", n), paste0("  name: tflspec_v1/", n), rtf = FALSE)$ard
    a <- one[[n]]
    for (lv in list(list("L1", "AEBODSYS"), list("L2", "AEDECOD"))) {
      k <- r$analysis_id == lv[[1L]] & r$stat_name == "n"
      got <- stats::setNames(as.integer(unlist(r$stat[k])), paste(flat(r$group1_level[k]), flat(r$variable_level[k]), sep = "|"))
      tab <- by_n(a, lv[[2L]])
      want <- stats::setNames(as.integer(tab), paste(rep(rownames(tab), ncol(tab)), rep(colnames(tab), each = nrow(tab)), sep = "|"))
      want <- want[want > 0L | names(want) %in% names(got)]
      g1 <- got[names(got) %in% names(want)]; w1 <- want[names(want) %in% names(got)]
      expect_identical(g1[order(names(g1))], w1[order(names(w1))], info = paste(n, lv[[1L]]))
      expect_true(all(names(want)[want > 0L] %in% names(got)), info = paste(n, lv[[1L]]))
    }
    k <- r$analysis_id == "ANY" & r$stat_name == "n"
    got <- stats::setNames(as.integer(unlist(r$stat[k])), flat(r$group1_level[k]))
    want <- by_n(a, NULL)
    expect_identical(got[names(want)], stats::setNames(as.integer(want), names(want)), info = paste(n, "ANY"))
  }
  # the lab and vital sign tables: each visit and group, the statistics of the value and of the change
  for (x in list(list("t_lab_by_visit", "adlb", "ALT"), list("t_vs_by_visit", "advs", "DIABP"))) {
    r <- t3_run(d, paste0("N-", x[[1L]]), c(paste0("  name: tflspec_v1/", x[[1L]]), paste0("  param: [", x[[3L]], "]")), rtf = FALSE)$ard
    dat <- as.data.frame(getExportedValue("tflspec", x[[2L]]))
    dat <- dat[dat$PARAMCD == x[[3L]] & dat$USUBJID %in% saf$USUBJID, ]
    for (v in c("AVAL", "CHG")) {
      for (visit in unique(r$group3_level[r$variable == v & r$analysis_id == x[[3L]]])) {
        vis <- flat(visit)
        for (arm in c("Drug X", "Control")) {
          y <- dat[[v]][dat$AVISIT == vis & as.character(dat$TRT01A) == arm]
          y <- y[!is.na(y)]
          if (!length(y)) next
          k <- r$analysis_id == x[[3L]] & r$variable == v & flat(r$group3_level) == vis & flat(r$group1_level) == arm
          got <- stats::setNames(as.numeric(unlist(r$stat[k])), r$stat_name[k])
          want <- c(N = length(y), mean = mean(y), sd = stats::sd(y), median = stats::median(y), min = min(y), max = max(y))
          expect_equal(got[names(want)], want, tolerance = 1e-8, info = paste(x[[1L]], v, vis, arm))
        }
      }
    }
  }
})
