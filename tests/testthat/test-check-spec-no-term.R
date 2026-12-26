# tfl_check_spec(): a nested count's records with no SOC or preferred term (SR1528): a warning
# with how many, the rows that count them and the way to show them; the rows it names are held
# against the table itself.  Fictional data.

nt_study <- function(d) {
  dir.create(file.path(d, "adam"))
  arm <- rep(c("A", "B"), each = 3)
  id <- paste0("Q-", 101:106)
  haven::write_xpt(data.frame(STUDYID = "NT", USUBJID = id, SAFFL = c(rep("Y", 5), "N"), TRT01A = arm, TRT01P = arm),
                   file.path(d, "adam", "adsl.xpt"))
  nt_ae(d, "CARD", "Palp")
  suppressMessages(.test_study_init(d, adam = "adam", study_id = "NT-1"))
  copy_series_templates(d, series = "tflspec_v1")
}
nt_ae <- function(d, soc, pt) {
  haven::write_xpt(data.frame(STUDYID = "NT", USUBJID = paste0("Q-", c(101, 101, 102, 104, 105, 106)), TRT01A = rep(c("A", "B"), each = 3),
                              AESEQ = 1:6, TRTEMFL = "Y", AESER = c("Y", "N", "Y", "N", "N", "N"), AESEV = "MILD",
                              AEBODSYS = soc, AEDECOD = pt), file.path(d, "adam", "adae.xpt"))
}
nt_lines <- function(more = NULL, template = "t_hierarchy", levels = "  hierarchy: [AEBODSYS, AEDECOD]") {
  c("spec_version: 3", "kind: table", "label: Events", "template:", paste0("  name: tflspec_v1/", template), "  by: [TRT01A]",
    "  population: SAF", levels, more, "content: []")
}
nt_check <- function(d, lines) {
  writeLines(c("id: NT", lines), file.path(d, "spec", "outputs", "NT.yml"))
  ck <- suppressMessages(suppressWarnings(tfl_check_spec(d)))
  ck[grepl("missing_level", ck$message), ]
}
nt_worst <- c("  worst_var: AESEV", "  worst_levels: [MILD]")

test_that("SR1528 the check warns of records without a term: how many, where they count, the way out", {
  skip_on_cran()
  skip_if_not_installed("haven")
  d <- withr::local_tempdir()
  nt_study(d)
  soc <- c("CARD", "CARD", "CARD", "GAS", "GAS", "GAS")
  pt <- c("Palp", "Palp", "Palp", "Nausea", "Nausea", "Nausea")
  nt_ae(d, soc, pt)
  expect_equal(nrow(nt_check(d, nt_lines())), 0L)
  # two records of Q-101 and one of Q-104; Q-106 is not in the population
  nt_ae(d, soc, replace(pt, c(1, 2, 4, 6), ""))
  ck <- nt_check(d, nt_lines())
  expect_identical(ck$level, "warning")
  way <- "To show them, give the missing value a level of its own in the data row rec_sub: derive: 'AEDECOD = missing_level(AEDECOD, \"Uncoded\")'"
  expect_identical(ck$message, paste0("3 records of 2 subjects have no AEDECOD (AEBODSYS is there).  They are counted in the first row (any event), ",
                                      "not in the rows of AEBODSYS and AEDECOD.  ", way))
  # (the worst level's count has them in the SOC's rows)
  expect_match(nt_check(d, nt_lines(nt_worst))$message,
               "counted in the first row (any event) and the rows of AEBODSYS, not in the rows of AEDECOD.", fixed = TRUE)
  # only the report's own records; no first row: in no row
  one <- nt_check(d, nt_lines(c("  where: !r AESER == \"Y\"", "  any_row: false")))$message
  expect_match(one, "^1 record of 1 subject has no AEDECOD \\(AEBODSYS is there\\)\\.  It is in no row of the table\\.  To show it, ")
  # a difference column makes the count twice, the warning once
  expect_equal(nrow(nt_check(d, nt_lines("  ref_group: B"))), 1L)
  # numbers alone: no subject
  expect_no_match(ck$message, "Q-1")
  # the way out, as the warning writes it: nothing to say, and the records have their row
  out <- c("data:", "  - id: rec_sub", "    derive: 'AEDECOD = missing_level(AEDECOD, \"Uncoded\")'")
  l <- append(nt_lines(), out, after = 8L)
  expect_equal(nrow(nt_check(d, l)), 0L)
  x <- pg_run(d, l, "NT")
  # (under CARD, then under GAS)
  un <- Filter(function(r) identical(trimws(r[1L]), "Uncoded"), x$rows)
  expect_identical(lapply(un, function(r) trimws(r[2:3])), list(c("1 (33.3)", "0"), c("0", "1 (50.0)")))
})

test_that("SR1528 the rows the check names are those of the table, for the plain and the worst level's count", {
  skip_on_cran()
  skip_if_not_installed("haven")
  d <- withr::local_tempdir()
  nt_study(d)
  # Q-102's only record: no term, then no SOC, then neither
  for (lack in list("AEDECOD", "AEBODSYS", c("AEBODSYS", "AEDECOD"))) {
    soc <- rep("CARD", 6)
    pt <- rep("Palp", 6)
    if ("AEBODSYS" %in% lack) soc[3] <- ""
    if ("AEDECOD" %in% lack) pt[3] <- ""
    nt_ae(d, soc, pt)
    for (more in list(NULL, nt_worst)) {
      info <- paste(paste(lack, collapse = "+"), if (length(more)) "worst")
      m <- nt_check(d, nt_lines(more))$message
      expect_length(m, 1L)
      expect_match(m, paste("1 record of 1 subject has no", paste(lack, collapse = " and ")), fixed = TRUE, info = info)
      counted <- sub(", not in the rows of.*$", "", sub("^.*  It is counted in ", "", m))
      x <- pg_run(d, nt_lines(more), "NT")
      a_of <- function(row) as.integer(sub(" .*$", "", pg_row(x, row)[1L]))
      # (arm A: Q-101 in every row, Q-102 where the check says)
      expect_equal(a_of("Subjects with at least one event"), 1L + grepl("the first row", counted), info = info)
      expect_equal(a_of("CARD"), 1L + grepl("AEBODSYS", counted), info = info)
      expect_equal(a_of("Palp"), 1L + grepl("AEDECOD", counted), info = info)
    }
  }
})
