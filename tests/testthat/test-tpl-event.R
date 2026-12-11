# SR0945-SR0960 (spec 3-23): tflspec_v1/tflspec_event, the subjects meeting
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
evt_run <- function(d, id, tpl, rtf = TRUE) {
  f <- file.path(d, "spec", "outputs", paste0(id, ".yml"))
  writeLines(c(paste0("id: ", id), "kind: table", "label: Subjects by condition",
               "template:", "  name: tflspec_v1/tflspec_event", tpl), f)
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
                            template = c(list(name = "tflspec_v1/tflspec_event"), tpl))
  ev <- list(list(id = "SAF", label = "Safety", where = tfl_r("SAFFL == \"Y\""), data = "adsl_sub"))
  a <- tfl_arg_defs(template = "tflspec_v1/tflspec_event")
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
