# t_event's risk difference column (SR1484-SR1487): ref_group, compare, the pair
# in the heading, a value in every row.  Fictional data (helper-event-diff.R):
# arms P (control, 20), A (20), B (16, women only); the expected numbers are made
# by hand in base R from the formulas (Wilson limits, Newcombe's MOVER).

ed_skip <- function() {
  skip_on_cran()
  for (p in c("haven", "cards", "ratesci", "rtfreporter", "yaml")) skip_if_not_installed(p)
}

test_that("SR1484 SR1485: with two groups the column holds the difference, its limits and the pair in the heading, every row", {
  ed_skip()
  r <- ed_run("  ref_group: P", by_codes = c("P", "A"), where = "TRT01A != \"B\"")
  h <- ed_hand(ed_data(), "P", "A")
  # hand values: 15/20 - 12/20 = 15.0 (-13.4, 40.4); 0 against 0 of 20: +-16.1
  expect_identical(sprintf("%.1f", h$estimate[h$id == "ANY"]), "15.0")
  d <- ed_diff_rows(r$ard)
  expect_identical(d$id, c("ANY", "SER", "NONE", "DEATH"))
  expect_equal(d[c("estimate", "conf.low", "conf.high")], h[c("estimate", "conf.low", "conf.high")],
               ignore_attr = TRUE, tolerance = 1e-8)
  for (cell in ed_cell(h)) expect_true(grepl(cell, r$rtf, fixed = TRUE), info = cell)
  expect_true(grepl("Drug X vs Placebo\\line Risk difference (%)\\line (95% CI)", r$rtf, fixed = TRUE))
  expect_match(ed_cell(h)[h$id == "NONE"], "0.0 (-16.1, 16.1)", fixed = TRUE)
})

test_that("SR1484 SR1485: with three groups a column for each group compared, its pair in the heading; compare picks the groups", {
  ed_skip()
  r <- ed_run("  ref_group: P")
  h <- ed_hand(ed_data(), "P", c("A", "B"))
  d <- ed_diff_rows(r$ard)
  d <- d[order(match(d$id, h$id), match(d$cmp, h$pair)), ]
  expect_identical(d$cmp, h$pair)
  expect_equal(d[c("estimate", "conf.low", "conf.high")], h[c("estimate", "conf.low", "conf.high")],
               ignore_attr = TRUE, tolerance = 1e-8)
  for (cell in ed_cell(h)) expect_true(grepl(cell, r$rtf, fixed = TRUE), info = cell)
  for (p in c("Drug X vs Placebo", "Drug Y vs Placebo")) {
    expect_true(grepl(paste0(p, "\\line Risk difference (%)\\line (95% CI)"), r$rtf, fixed = TRUE), info = p)
  }
  # (compare writes one: a single column, as with two groups)
  r1 <- ed_run(c("  ref_group: P", "  compare: [B]"))
  h1 <- ed_hand(ed_data(), "P", "B")
  expect_identical(sort(unique(ed_diff_rows(r1$ard)$id)), sort(h1$id))
  expect_true(grepl("Drug Y vs Placebo\\line Risk difference (%)", r1$rtf, fixed = TRUE))
  expect_false(grepl("Drug X vs Placebo", r1$rtf, fixed = TRUE))
})

test_that("SR1484: a page of page_by has its own difference; a group with no subject on the page has a dash", {
  ed_skip()
  r <- ed_run(c("  ref_group: P", "  page_by: SEX"))
  for (s in c("F", "M")) {
    h <- ed_hand(ed_data(), "P", c("A", "B"), sex = s)
    for (cell in ed_cell(h)) expect_true(grepl(cell, r$rtf, fixed = TRUE), info = paste(s, cell))
  }
  # (page M: arm B has N = 0, its difference is not made)
  hm <- ed_hand(ed_data(), "P", "B", sex = "M")
  expect_true(all(is.na(hm$estimate)))
  expect_match(r$rtf, "Drug Y\\line (N=0)", fixed = TRUE)
})

test_that("SR1484: the difference of every row comes from its own two groups' subjects, a row on the subjects too", {
  ed_skip()
  r <- ed_run("  ref_group: P")
  d <- ed_diff_rows(r$ard)
  # DEATH is a row on adsl_sub: 1 of 20 against 0 of 20 = 5.0 (-11.6, 23.6)
  x <- d[d$id == "DEATH" & grepl("^A", d$cmp), ]
  expect_equal(c(x$estimate, x$conf.low, x$conf.high), c(5, -11.63, 23.61), tolerance = 1e-3)
})

test_that("SR1486: ref_group with event_count and compare without ref_group stop with their words", {
  ed_skip()
  err <- function(extra) tryCatch({ ed_run(extra); NA_character_ }, error = conditionMessage)
  expect_match(err(c("  ref_group: P", "  event_count: true")), "event_count and ref_group", fixed = TRUE)
  expect_match(err("  compare: [A]"), "compare needs ref_group", fixed = TRUE)
})

test_that("SR1487: without ref_group the resolved report is as it was: no difference analysis, card or column", {
  ed_skip()
  r <- ed_run()
  expect_identical(unique(as.character(r$ard$analysis_id)), c("BIGN", "ANY", "SER", "NONE", "DEATH", "ANY_RECORD"))
  ids <- vapply(r$spec$content, function(z) as.character(z$id %||% NA_character_), "")
  expect_false(any(grepl("risk_diff", ids)))
  expect_false(grepl("Risk difference", r$rtf, fixed = TRUE))
  expect_false(grepl(" vs ", r$rtf, fixed = TRUE))
})

test_that("SR1483 SR1485: t_event and t_hierarchy give the same heading for the same groups (one, two and three comparisons, with and without a code list)", {
  ed_skip()
  cases <- list(
    list(c("  ref_group: P", "  compare: [A]"), c("P", "A", "B")),
    list(c("  ref_group: P"), c("P", "A")),
    list(c("  ref_group: P", "  compare: [A, B]"), c("P", "A", "B")),
    list(c("  ref_group: P"), c("P", "A", "B")))
  for (k in seq_along(cases)) {
    e <- ed_head(ed_run(cases[[k]][[1L]], by_codes = cases[[k]][[2L]], where = if (length(cases[[k]][[2L]]) == 2L) "TRT01A != \"B\"")$spec)
    h <- ed_head(ed_run(cases[[k]][[1L]], by_codes = cases[[k]][[2L]], template = "t_hierarchy",
                        where = if (length(cases[[k]][[2L]]) == 2L) "TRT01A != \"B\"")$spec)
    expect_gt(length(e), 0L)
    expect_identical(e, h, info = paste("case", k))
  }
})

test_that("SR1483 SR1485: without a code list one comparison keeps the plain heading; two or more groups not named stop and say to write compare", {
  ed_skip()
  r <- ed_run("  ref_group: P", by_codes = character(), where = "TRT01A != \"B\"")
  expect_true(grepl("Risk difference (%)\\line (95% CI)", r$rtf, fixed = TRUE))
  expect_false(grepl(" vs ", r$rtf, fixed = TRUE))
  expect_equal(ed_diff_rows(r$ard)$estimate, ed_hand(ed_data(), "P", "A")$estimate, tolerance = 1e-8)
  e <- tryCatch({ ed_run("  ref_group: P", by_codes = character()); NA_character_ }, error = conditionMessage)
  expect_match(e, "compare", fixed = TRUE)
  # (named: the groups of the pair are in the heading)
  r2 <- ed_run(c("  ref_group: P", "  compare: [A, B]"), by_codes = character())
  expect_equal(nrow(ed_diff_rows(r2$ard)), 8L)
})

test_that("SR1484: a group with no subject on a page has a dash in the difference column, in t_event and in t_hierarchy alike", {
  ed_skip()
  dash <- "\\qc\\li0\\ri0 - \\cell"
  for (tpl in c("t_event", "t_hierarchy")) {
    r <- ed_run(c("  ref_group: P", "  compare: [B]", "  page_by: SEX"), template = tpl)
    at <- regexpr("SEX: M", r$rtf, fixed = TRUE)
    # (the page of the men: B has no subject, a dash; the page of the women: a difference)
    expect_true(grepl(dash, substring(r$rtf, at), fixed = TRUE), info = tpl)
    expect_false(grepl(dash, substring(r$rtf, 1L, at), fixed = TRUE), info = tpl)
  }
})

test_that("SR1276: with no record at all t_event prints the empty text; records that meet no row keep their rows of 0; empty_text empty keeps the rows", {
  ed_skip()
  txt <- "No observations meet the reporting criteria."
  # (no record at all: the analysis set's subjects have none)
  r <- ed_run("  where: !r TRTEMFL == \"NO\"")
  expect_true(grepl(txt, r$rtf, fixed = TRUE))
  expect_false(grepl("Any TEAE", r$rtf, fixed = TRUE))
  expect_false(grepl("n (%)", r$rtf, fixed = TRUE))
  # (records, but none meets the row: the row of 0 stays, no sentence)
  none <- "    - {id: NONE, label: Nothing met, where: !r AESEV == \"NO SUCH\"}"
  r0 <- ed_run(events = none)
  expect_false(grepl(txt, r0$rtf, fixed = TRUE))
  expect_true(grepl("Nothing met", r0$rtf, fixed = TRUE))
  # (the sentence off: the rows of 0 as they are)
  re <- ed_run(c("  where: !r TRTEMFL == \"NO\"", "  empty_text: !unset"))
  expect_false(grepl(txt, re$rtf, fixed = TRUE))
  expect_true(grepl("Any TEAE", re$rtf, fixed = TRUE))
  # (a sentence of the report's own)
  rw <- ed_run(c("  where: !r TRTEMFL == \"NO\"", "  empty_text: Nothing to show."))
  expect_true(grepl("Nothing to show.", rw$rtf, fixed = TRUE))
})

test_that("SR1464 SR1483 t_event: the difference columns follow the group columns -- the report's list in another order, with labels, a planned group nobody has", {
  ed_skip()
  ref <- "  ref_group: P"
  agree <- function(h, ref_name, order = NULL) {
    others <- setdiff(h$groups, ref_name)
    expect_equal(h$pairs, paste(order %||% others, "vs", ref_name))
  }
  # (the report's list in another order: the columns in it, the pairs after it, compare not written)
  r1 <- ed_run(ref, by_codes = c("B", "P", "A"))
  h <- ed_head_cells(r1$rtf)
  expect_equal(h$groups, c("Drug Y", "Placebo", "Drug X"))
  agree(h, "Placebo")
  # (labels: the columns show them and the pairs name the same)
  lab <- c(P = "Control", A = "High dose", B = "Low dose")
  r2 <- ed_run(ref, labels = lab)
  h <- ed_head_cells(r2$rtf)
  expect_equal(h$groups, c("Control", "High dose", "Low dose"))
  agree(h, "Control")
  # (compare written in another order than the groups: its order holds, the names are the columns')
  r3 <- ed_run(c(ref, "  compare: [B, A]"), labels = lab)
  h <- ed_head_cells(r3$rtf)
  expect_equal(h$groups, c("Control", "High dose", "Low dose"))
  agree(h, "Control", order = c("Low dose", "High dose"))
  # (a group the list plans that nobody has: its column stands, its difference cells are a dash, no stop)
  r4 <- ed_run(ref, by_codes = c("P", "A", "B", "Z"), labels = c(P = "Placebo", A = "Drug X", B = "Drug Y", Z = "Drug Z"))
  h <- ed_head_cells(r4$rtf)
  expect_equal(h$groups, c("Placebo", "Drug X", "Drug Y", "Drug Z"))
  agree(h, "Placebo")
  expect_true(grepl("\\\\ri0 - ?\\\\cell", r4$rtf))
  # (the same for t_hierarchy: the two templates agree on the pairs)
  r5 <- ed_run(ref, by_codes = c("B", "P", "A"), template = "t_hierarchy")
  expect_equal(ed_head_cells(r5$rtf), ed_head_cells(r1$rtf))
})

test_that("SR1464 SR1483 t_event: three groups, no compare and no code list of the report's: the program stops and says the line to write", {
  ed_skip()
  expect_error(ed_run("  ref_group: P", by_codes = character()), "Write the line `compare: \\[(A, B|B, A)\\]`")
})

test_that("SR1484 t_event and t_hierarchy: the difference cells line up -- the number, the decimal point and the closing bracket in line, the padding before the bracket; a dash too", {
  ed_skip()
  for (tpl in c("t_event", "t_hierarchy")) {
    r <- ed_run(c("  ref_group: P", "  compare: [A, B]", "  page_by: SEX"), template = tpl)
    cols <- ed_diff_cells(r$raw, 2L)
    for (cl in cols) {
      expect_gt(length(cl), 3L)
      # (one width, the padding in front: the cells' last character is the bracket, or the dash)
      expect_length(unique(nchar(cl)), 1L)
      num <- cl[grepl("(", cl, fixed = TRUE)]
      expect_length(unique(regexpr(".", num, fixed = TRUE)), 1L)
      expect_length(unique(regexpr(")", num, fixed = TRUE)), 1L)
    }
    all_cells <- unlist(cols)
    # (a dash: the page of the men has no subject of group B; mixed signs and one and two digits before the point)
    expect_true(any(grepl("^ *- *$", all_cells)), info = tpl)
    expect_true(any(grepl("^ *-[0-9]", all_cells)), info = tpl)
    expect_true(any(grepl("^ *[0-9]\\.", all_cells)), info = tpl)
    expect_true(any(grepl("^ *[0-9][0-9]\\.", all_cells)), info = tpl)
  }
})
