# ---- listing: `by` divides the listing (a page or a block a value) ----------------

# invented records: 4, 5 and 3 of three severities; a record is two rows (its
# blank one), so 22 rows hold 11 records
lby_data <- function() {
  data.frame(
    USUBJID = sprintf("S-%02d", c(1, 1, 2, 3, 1, 2, 2, 4, 5, 3, 4, 6)),
    AEDECOD = sprintf("Event %02d", 1:12),
    AESEV = rep(c("MILD", "MODERATE", "SEVERE"), c(4, 5, 3)),
    SITEID = rep(c("101", "102"), 6),
    stringsAsFactors = FALSE)
}
lby_cols <- list(list(vars = "USUBJID", label = "Subject"), list(vars = "AEDECOD", label = "Event"))
lby_sev <- list(vars = "AESEV", label = "Severity")
lby_x <- function(...) tfl_template_expand("listing", list(data = "ADAE", ...))
lby_arg <- function(x, fn) Filter(function(it) identical(it$fn, fn), x$content)[[1L]]$args
lby_fns <- function(x) vapply(x$content, `[[`, "", "fn")
lby_listing_vars <- function(x) vapply(lby_arg(x, "plan_listing")$cols, function(cl) paste(cl$args$vars, collapse = "+"), "")

# a study of the invented records, the report a listing template, its RTF
lby_run <- function(args, rows = seq_len(12L), extends = "none", env = parent.frame()) {
  d <- withr::local_tempdir(.local_envir = env)
  dir.create(file.path(d, "adam"))
  haven::write_xpt(lby_data()[rows, ], file.path(d, "adam", "adae.xpt"))
  haven::write_xpt(.ai_chr(tflspec::adsl), file.path(d, "adam", "adsl.xpt"))
  suppressMessages(.test_study_init(d, adam = "adam", study_id = "XYZ"))
  # (the page tflplanner::tfl_ai_study_init() wrote, fixtures/ai-init: what is checked is
  # the listing's pages and their heading, not the page's bands)
  copy_init_series(d)
  o <- tfl_output("L-1", "listing", label = "AEs",
                  template = c(list(name = "listing"), c(list(data = "ADAE"), args)),
                  page = list(titles = list(`1` = list(center = "Listing 1"))))
  tfl_write_output(o, file.path(d, "spec", "outputs", "L-1.yml"))
  f <- withr::with_dir(d, suppressMessages(tfl_run_output("L-1", d, overwrite = TRUE)))
  x <- paste(readLines(f, warn = FALSE), collapse = "\n")
  # the page breaks (a section or a page command) cut the RTF into its pages:
  # each page's events and heading line
  secs <- strsplit(x, "\\\\(sect|page)(?![a-z])", perl = TRUE)[[1L]]
  secs <- secs[grepl("Event [0-9]+", secs)]
  list(events = lapply(secs, function(s)
         as.integer(sub("Event ", "", regmatches(s, gregexpr("Event [0-9]+", s))[[1L]]))),
       heading = vapply(secs, function(s) {
         h <- regmatches(s, regexpr("(AESEV|Severity): [A-Z]+", s))
         if (length(h)) h else NA_character_
       }, "", USE.NAMES = FALSE),
       n = function(txt) vapply(secs, function(s) lengths(regmatches(s, gregexpr(txt, s, fixed = TRUE))), 1L,
                                    USE.NAMES = FALSE),
       rtf = x, dir = d)
}
lby_skip <- function() {
  skip_on_cran()
  skip_if_not_installed("haven")
  skip_if_not_installed("rtfreporter")
  skip_if_not_installed("withr")
}

test_that("the templates sheet: the population column (or the args cell's) is the template's set argument (A2-T)", {
  t <- data.frame(output_id = c("A", "B", "C", "D", "E"), kind = "table", label = "x",
                  population = c("ITT", NA, "SAF", "SAF", "ITT"),
                  template = c("demog", "demog", "demog", "demog", "hierarchical"), by = "TRT01A", where = NA,
                  args = c(NA, "population=ITT", "population=SAF", "population=ITT", NA))
  rows <- data.frame(output_id = c("A", "B", "C", "D", "E"), param = "continuous", value = "AGE", label = NA)
  # (D: two different ones stop; the others read)
  expect_error(tflspec:::.tpl_sheets_decode(t, rows), "the set is written twice", fixed = TRUE)
  t <- t[t$output_id != "D", ]
  r <- tflspec:::.tpl_sheets_decode(t, rows)
  # (the column, else the cell's: the set argument; never `common:`)
  expect_identical(vapply(r[c("A", "B", "C")], function(x) x$template$args$population, ""),
                   c(A = "ITT", B = "ITT", C = "SAF"))
  expect_true(all(vapply(r, function(x) is.null(x$common), NA)))
  expect_identical(r$E$template$args$population, "ITT")
})
