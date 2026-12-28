# SR1527 (3-1-21)
# tfl_check_spec(): a group of the report's `by` variable that has subjects in the population and no record
# the report shows, where the template leaves it out of the output (a listing's page, a figure's curve): a
# warning with numbers only.  Fictional data.

gg_study <- function(d, records_of_c = TRUE) {
  dir.create(file.path(d, "adam"))
  id <- paste0("G-", 101:107)
  arm <- c("A", "A", "B", "B", "C", "C", "C")
  haven::write_xpt(data.frame(STUDYID = "GG", USUBJID = id, SAFFL = "Y", ITTFL = "Y", TRT01A = arm, TRT01P = arm),
                   file.path(d, "adam", "adsl.xpt"))
  k <- if (records_of_c) rep(TRUE, 7) else arm != "C"
  haven::write_xpt(data.frame(STUDYID = "GG", USUBJID = id[k], TRT01A = arm[k], PARAMCD = "OS", AVAL = seq_len(7)[k],
                              CNSR = 0L, SAFFL = "Y", ITTFL = "Y"), file.path(d, "adam", "adtte.xpt"))
  haven::write_xpt(data.frame(STUDYID = "GG", USUBJID = id[k], TRT01A = arm[k], PARAMCD = "ALT", AVISIT = "BASELINE",
                              AVAL = seq_len(7)[k] * 1.5, CHG = 0, SAFFL = "Y", ITTFL = "Y"), file.path(d, "adam", "adlb.xpt"))
  suppressMessages(.test_study_init(d, adam = "adam", study_id = "GG-1"))
  copy_series_templates(d, series = "tflspec_v1")
}
gg_check <- function(d, lines, template, id = "GG") {
  kind <- if (startsWith(template, "f_")) "figure" else "table"
  writeLines(c(paste0("id: ", id), "spec_version: 3", paste0("kind: ", kind), "label: Report", "template:", paste0("  name: tflspec_v1/", template), lines),
             file.path(d, "spec", "outputs", paste0(id, ".yml")))
  ck <- suppressMessages(suppressWarnings(tfl_check_spec(d)))
  ck[grepl("no record that the report shows", ck$message), ]
}
gg_km <- c("  population: ITT", "  param: OS", "  by: TRT01A")
gg_listing <- c("  population: SAF", "  from: ADLB", "  by: [TRT01A]", "  across: PARAMCD")

test_that("the check warns of a group with subjects and no record, where the template leaves it out", {
  skip_on_cran()
  skip_if_not_installed("haven")
  d <- withr::local_tempdir()
  gg_study(d)
  # every group has records: nothing
  expect_equal(nrow(gg_check(d, gg_km, "f_km")), 0L)
  expect_equal(nrow(gg_check(d, gg_listing, "t_listing_summary")), 0L)
  # group C has three subjects and no record
  gg_study(d <- withr::local_tempdir(), records_of_c = FALSE)
  km <- gg_check(d, gg_km, "f_km")
  expect_identical(km$level, "warning")
  expect_identical(km$message, paste0("the group C of TRT01A has 3 subjects in the report's population and no record that the report shows: ",
                                      "it is not in the figure: it has no curve, no legend entry and no row of the risk table."))
  ls <- gg_check(d, gg_listing, "t_listing_summary")
  expect_match(ls$message, "^the group C of TRT01A has 3 subjects .* it is not on the listing: its page is not made\\.$")
  # numbers alone: no subject is named
  expect_no_match(c(km$message, ls$message), "G-1")
  # a condition on another variable that takes the group's records away is the same
  gg_study(d <- withr::local_tempdir())
  other <- "  where: !r AVAL < 6"
  w <- gg_check(d, c(gg_listing, other), "t_listing_summary")
  expect_match(w$message, "group C of TRT01A has 3 subjects")
  # a group outside the population is no group of it
  ad <- haven::read_xpt(file.path(d, "adam", "adsl.xpt"))
  ad$SAFFL[ad$TRT01A == "C"] <- "N"
  haven::write_xpt(ad, file.path(d, "adam", "adsl.xpt"))
  expect_equal(nrow(gg_check(d, c(gg_listing, other), "t_listing_summary")), 0L)
  # a template that prints the column with zeros is not on the list
  expect_false("t_event" %in% names(.group_gone_templates))
})

test_that("a group the report's own condition leaves out is no warning, unless the condition names a value the data does not have", {
  skip_on_cran()
  skip_if_not_installed("haven")
  d <- withr::local_tempdir()
  gg_study(d)
  n <- function(where) gg_check(d, c(gg_listing, paste0("  where: !r ", where)), "t_listing_summary")$message
  # two of three groups on purpose, in the forms people write
  for (w in c("TRT01A %in% c(\"A\", \"B\")", "TRT01A != \"C\"", "AVAL > 0 & (TRT01A %in% c(\"A\", \"B\"))"))
    expect_length(n(w), 0L)
  # a slip: the real group is left out and nobody meant it
  m <- paste(n("TRT01A %in% c(\"A\", \"B \")"), collapse = " ")   # (one row a group)
  expect_match(m, "group B of TRT01A has 2 subjects", fixed = TRUE)
  expect_match(m, "The report's condition on TRT01A names \"B \", which the data does not have.", fixed = TRUE)
  # the group is chosen, and another condition takes its records
  expect_match(n("TRT01A %in% c(\"A\", \"C\") & AVAL < 6"), "group C of TRT01A has 3 subjects", fixed = TRUE)
})

test_that("the templates the check looks at are templates of the series", {
  have <- sub("\\.yml$", "", list.files(system.file("series", "tflspec_v1", "templates", package = "tflspec")))
  expect_true(all(names(.group_gone_templates) %in% have))
})
