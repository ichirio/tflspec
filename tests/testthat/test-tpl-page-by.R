# SR1305 SR1312 SR1313 SR1314 (spec 3-1-15): `page_by` of t_summary, t_event
# and t_hierarchy: a page for each value of a subject variable, each page
# the table of that value's subjects alone.  The package's sample data
# (fictional) only.

pb_skip <- function() {
  skip_on_cran()
  skip_if_not_installed("haven")
  skip_if_not_installed("cards")
  skip_if_not_installed("rtfreporter")
}

# A study of the sample data (ADSL, ADAE); `na` subjects of the first
# arm's list get no SEX, `two` one subject a second value of SEX
pb_study <- function(d, na = 0L, two = FALSE) {
  dir.create(file.path(d, "adam"), recursive = TRUE)
  sl <- tflspec::adsl
  if (na > 0L) sl$SEX[seq_len(na)] <- NA
  for (x in c("adsl", "adae")) {
    v <- if (x == "adsl") sl else getExportedValue("tflspec", x)
    haven::write_xpt(tflspec:::.ai_chr(v), file.path(d, "adam", paste0(x, ".xpt")))
  }
  if (two) {
    sl2 <- rbind(sl, transform(sl[1L, ], SEX = setdiff(c("F", "M"), sl$SEX[1L])))
    haven::write_xpt(tflspec:::.ai_chr(sl2), file.path(d, "adam", "adsl.xpt"))
  }
  suppressMessages(.test_study_init(d, adam = "adam", study_id = "PB-1"))
  copy_series_templates(d, series = "tflspec_v1")
  dir.create(file.path(d, "spec", "outputs"), showWarnings = FALSE)
  d
}

# The report of a template; its ARD and RTF
pb_run <- function(d, id, name, tpl, rtf = FALSE) {
  f <- file.path(d, "spec", "outputs", paste0(id, ".yml"))
  writeLines(c(paste0("id: ", id), "kind: table", "label: Page test",
               "codelists:", "  TRT01A:", "    - value: Drug X", "    - value: Control",
               "template:", paste0("  name: tflspec_v1/", name), "  population: SAF", tpl), f)
  st <- tfl_read_study_spec(d)
  ard <- suppressWarnings(suppressMessages(tfl_build_ard(st, dir = d, output_id = id, save = FALSE)))
  list(ard = as.data.frame(ard),
       rtf = if (rtf) suppressWarnings(suppressMessages(tfl_run_output(id, dir = d))))
}

pb_chr <- function(v) vapply(v, function(x) if (length(x)) as.character(unlist(x))[1L] else NA_character_, "")

# An ARD's rows as text; with `sex`, the rows of that page, the page's
# group left out (the rows of the table of those subjects alone)
pb_cells <- function(a, sex = NULL) {
  gk <- grep("^group[0-9]+$", names(a), value = TRUE)
  keep <- rep(TRUE, nrow(a))
  parts <- list()
  for (k in gk) {
    nm <- as.character(a[[k]]); lv <- pb_chr(a[[paste0(k, "_level")]])
    if (!is.null(sex)) {
      s <- nm %in% "SEX"
      keep <- keep & !(s & !lv %in% sex)
      nm[s] <- NA; lv[s] <- NA
    }
    parts[[length(parts) + 1L]] <- ifelse(is.na(nm), "", paste0(nm, "=", lv))
  }
  cell <- function(v) vapply(v, function(x) if (is.null(x) || !length(x)) "" else
    paste(format(unlist(x), digits = 12), collapse = "|"), "")
  grp <- vapply(seq_len(nrow(a)), function(i) {
    g <- character()
    for (k in gk) {
      nm <- as.character(a[[k]][i]); if (is.na(nm) || (!is.null(sex) && nm == "SEX")) next
      g <- c(g, paste0(nm, "=", pb_chr(a[[paste0(k, "_level")]][i])))
    }
    paste(sort(g), collapse = ",")
  }, "")
  txt <- paste(sub("^(AE_)", "", a$analysis_id), grp, as.character(a$variable),
               cell(a$variable_level), a$stat_name, cell(a$stat), sep = " / ")
  # (a page's own variable rows are not a table's: SEX as a variable)
  keep <- keep & !as.character(a$variable) %in% "SEX"
  sort(txt[keep])
}

pb_pages <- function(a) unique(pb_chr(a$group1_level[a$analysis_id == "BIGN" & a$group1 %in% "SEX"]))

pb_cases <- list(
  summary = list("t_summary", c("  by: [TRT01A]", "  continuous: [AGE]", "  categorical: [RACE]", "  total: true"), "where"),
  event = list("t_event", c("  from: ADAE", "  where: !r TRTEMFL == \"Y\"", "  by: [TRT01A]", "  total: true",
                            "  events:", "    - {id: ANY, label: Any TEAE}",
                            "    - {id: SER, label: Serious, where: !r AESER == \"Y\"}",
                            "    - {id: NONE, label: Nobody, where: !r AEOUT == \"NO SUCH\"}"), "subject_where"),
  hierarchy = list("t_hierarchy", c("  from: ADAE", "  where: !r TRTEMFL == \"Y\"", "  by: [TRT01A]", "  total: true",
                                    "  hierarchy: [AEBODSYS, AEDECOD]"), "subject_where"),
  hierarchy_count = list("t_hierarchy", c("  from: ADAE", "  where: !r TRTEMFL == \"Y\"", "  by: [TRT01A]", "  total: true",
                                          "  hierarchy: [AEBODSYS, AEDECOD]", "  event_count: true",
                                          "  min_pct: 5"), "subject_where"),
  hierarchy_rd = list("t_hierarchy", c("  from: ADAE", "  where: !r TRTEMFL == \"Y\"", "  by: [TRT01A]", "  total: true",
                                        "  hierarchy: [AEBODSYS, AEDECOD]", "  risk_diff: true", "  risk_diff_arms: [Drug X, Control]",
                                        "  min_pct: 5"), "subject_where")
)

test_that("SR1305 SR1312 page_by: each page is the table of that value's subjects alone, in the three templates", {
  pb_skip()
  skip_if_not_installed("ratesci")
  d <- pb_study(file.path(tempdir(), "pb-eq"))
  on.exit(unlink(d, recursive = TRUE))
  for (nm in names(pb_cases)) {
    cs <- pb_cases[[nm]]
    paged <- pb_run(d, "P-1", cs[[1L]], c(cs[[2L]], "  page_by: SEX"))$ard
    expect_identical(pb_pages(paged), c("F", "M"), info = nm)
    for (s in c("F", "M")) {
      one <- pb_run(d, "P-2", cs[[1L]], c(cs[[2L]], sprintf("  %s: !r SEX == \"%s\"", cs[[3L]], s)))$ard
      expect_identical(pb_cells(paged, s), pb_cells(one), info = paste(nm, s))
    }
  }
})

test_that("SR1312 page_by: the pages' N add up to the table's N, and match the data's counts", {
  pb_skip()
  d <- pb_study(file.path(tempdir(), "pb-n"))
  on.exit(unlink(d, recursive = TRUE))
  plain <- pb_run(d, "P-3", "t_summary", c(pb_cases$summary[[2L]]))$ard
  paged <- pb_run(d, "P-4", "t_summary", c(pb_cases$summary[[2L]], "  page_by: SEX"))$ard
  nn <- function(a) {
    k <- a$analysis_id == "BIGN" & a$stat_name == "n"
    tab <- tapply(as.integer(unlist(a$stat[k])), pb_chr(a$group1_level[k]), sum)
    tab
  }
  # (the page's N by arm: hand counts of the sample data)
  sl <- tflspec::adsl[tflspec::adsl$SAFFL == "Y", ]
  hand <- table(sl$SEX, sl$TRT01A)
  expect_identical(unname(hand["F", c("Drug X", "Control")]), c(41L, 30L))
  expect_identical(unname(hand["M", c("Drug X", "Control")]), c(39L, 48L))
  bg <- paged[paged$analysis_id == "BIGN" & paged$stat_name == "n", ]
  got <- tapply(as.integer(unlist(bg$stat)), list(pb_chr(bg$group1_level), pb_chr(bg$variable_level)), sum)
  expect_identical(unname(got["F", c("Drug X", "Control")]), c(41L, 30L))
  expect_identical(unname(got["M", c("Drug X", "Control")]), c(39L, 48L))
  # (the pages add up to the table without pages, each arm)
  pl <- plain[plain$analysis_id == "BIGN" & plain$stat_name == "n", ]
  expect_equal(as.numeric(colSums(got[, c("Drug X", "Control")])),
                   as.numeric(tapply(as.integer(unlist(pl$stat)), pb_chr(pl$variable_level), sum)[c("Drug X", "Control")]))
  # (the Total's N of a page: the arms' together; the pages' Totals add up)
  tot <- paged[paged$analysis_id != "BIGN" & paged$stat_name == "N" & paged$variable %in% "AGE" &
                 !paged$group1 %in% "TRT01A" & !paged$group2 %in% "TRT01A", ]
  expect_equal(sort(as.integer(unlist(tot$stat))), c(71L, 87L))
  ptot <- plain[plain$analysis_id != "BIGN" & plain$stat_name == "N" & plain$variable %in% "AGE" &
                  is.na(plain$group1), ]
  expect_equal(sum(as.integer(unlist(tot$stat))), as.integer(unlist(ptot$stat)))
})

test_that("SR1305 page_by: subjects with no value are a last page, Missing; a plain table is unchanged", {
  pb_skip()
  d <- pb_study(file.path(tempdir(), "pb-na"), na = 4L)
  on.exit(unlink(d, recursive = TRUE))
  paged <- pb_run(d, "P-5", "t_summary", c(pb_cases$summary[[2L]], "  page_by: SEX"))$ard
  expect_identical(pb_pages(paged), c("F", "M", "Missing"))
  one <- pb_run(d, "P-6", "t_summary", c(pb_cases$summary[[2L]],
                                         "  where: !r is.na(SEX)"))$ard
  # (the levels of the other pages show as 0, as a table keeps its levels)
  expect_true(all(pb_cells(one) %in% pb_cells(paged, "Missing")))
  rtf <- pb_run(d, "P-7", "t_summary", c(pb_cases$summary[[2L]], "  page_by: SEX"), rtf = TRUE)$rtf
  expect_match(paste(readLines(rtf, warn = FALSE), collapse = "\n"), "Missing", fixed = TRUE)
})

test_that("SR1313 SR1314 page_by: page_heading names a page; a long page runs over pages of its own", {
  pb_skip()
  d <- pb_study(file.path(tempdir(), "pb-head"))
  on.exit(unlink(d, recursive = TRUE))
  r <- pb_run(d, "P-8", "t_hierarchy", c(pb_cases$hierarchy[[2L]], "  page_by: SEX",
                                          "  page_heading: 'Sex: {value}'", "  max_rows: 12"), rtf = TRUE)
  txt <- paste(readLines(r$rtf, warn = FALSE), collapse = "\n")
  expect_match(txt, "Sex: F", fixed = TRUE)
  expect_match(txt, "Sex: M", fixed = TRUE)
  expect_gt(lengths(regmatches(txt, gregexpr("Sex: F", txt, fixed = TRUE))), 1L)
})

test_that("page_by: a page variable that is not one row a subject stops, naming the variable", {
  pb_skip()
  d <- pb_study(file.path(tempdir(), "pb-two"), two = TRUE)
  on.exit(unlink(d, recursive = TRUE))
  expect_error(pb_run(d, "P-9", "t_summary", c(pb_cases$summary[[2L]], "  page_by: SEX")), "SEX")
})
