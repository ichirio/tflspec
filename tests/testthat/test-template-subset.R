# The standard filter pair of every template: which subjects (`subset`, on
# the analysis set's ADSL) and which records (`where`)

# tflspec's adtte: ggsurvfit's, attached by an earlier test, has no TRT01A
# (under devtools::test() the helpers' copy is behind it)
adtte <- tflspec::adtte

subset_skip <- function() {
  skip_on_cran()
  skip_if_not_installed("cards")
  skip_if_not_installed("dplyr")
  skip_if_not_installed("haven")
}

# the package's ADSL with a PART (every other subject in Part 1); ADAE has none
subset_adsl <- function() {
  sl <- adsl
  sl$PART <- ifelse(seq_len(nrow(sl)) %% 2L == 1L, "Part 1", "Part 2")
  sl
}

test_that("in a study: a listing of ADAE (no PART) with subset lists Part 1's subjects only", {
  subset_skip()
  d <- tempfile()
  on.exit(unlink(d, recursive = TRUE))
  dir.create(file.path(d, "adam"), recursive = TRUE)
  sl <- subset_adsl()
  haven::write_xpt(tflspec:::.ai_chr(sl), file.path(d, "adam", "adsl.xpt"))
  haven::write_xpt(tflspec:::.ai_chr(adae), file.path(d, "adam", "adae.xpt"))
  .test_study_init(d, adam = "adam", study_id = "SUB-L")
  copy_series_templates(d, series = "tflspec_v1")
  o <- tfl_output("L-9-1", "listing", label = "AEs, Part 1",
                  template = list(name = "listing", where = "TRTEMFL == \"Y\"", subset = "PART == \"Part 1\"", columns = list(list(vars = "USUBJID", label = "Subject"),
                                   list(vars = "AEDECOD", label = "PT")), data = "ADAE"))
  f <- file.path(d, "spec", "outputs", "L-9-1.yml")
  tfl_write_output(o, f)
  st <- tfl_read_study_spec(d)
  ro <- tfl_resolve_output(tfl_read_output(f), st)
  # the program as the sheets write it: the listing's rows, its rework
  sh <- suppressMessages(tfl_sheets_from_spec(st, list(`L-9-1` = ro), templates = "expand"))
  rework <- stats::na.omit(sh$planner$process_code[sh$planner$output_id == "L-9-1"])
  code <- tfl_listing_code(tfl_listing_spec(sh$listing, check = FALSE), "L-9-1",
                           sh$ard$datasets, rework = rework, part = "data")
  expect_true(any(grepl("adsl <- ", code, fixed = TRUE)))
  e <- new.env(parent = .fig_pkg_env("dplyr"))
  old <- setwd(d)
  on.exit(setwd(old), add = TRUE)
  eval(parse(text = tfl_helpers_code()), envir = e)
  eval(parse(text = code), envir = e)
  p1 <- sl$USUBJID[sl$PART == "Part 1"]
  te <- adae[adae$TRTEMFL == "Y", ]
  expect_true(nrow(e$data) > 0L)
  expect_true(all(e$data$USUBJID %in% p1))
  expect_identical(nrow(e$data), sum(te$USUBJID %in% p1))
})

test_that("in a study: demog and the TEAE table of Part 1's subjects; N and counts theirs; A = B", {
  subset_skip()
  d <- tempfile()
  on.exit(unlink(d, recursive = TRUE))
  dir.create(file.path(d, "adam"), recursive = TRUE)
  sl <- subset_adsl()
  haven::write_xpt(tflspec:::.ai_chr(sl), file.path(d, "adam", "adsl.xpt"))
  haven::write_xpt(tflspec:::.ai_chr(adae), file.path(d, "adam", "adae.xpt"))
  .test_study_init(d, adam = "adam", study_id = "SUB-1")
  copy_series_templates(d, series = "tflspec_v1")
  dm <- list(by = "TRT01A", continuous = "AGE", categorical = c("AGEGR1", "SEX"))
  sub <- list(subset = "PART == \"Part 1\"")
  outs <- list(
    tfl_set_report_set(tfl_output("T-9-1", "table", label = "Demographics, Part 1", template = c(list(name = "demog"), c(dm, sub))), "SAF"),
    tfl_set_report_set(tfl_output("T-9-2", "table", label = "TEAEs, Part 1", template = c(list(name = "hierarchical"), do.call(ae_soc_args, sub))), "SAF"),
    # the same set's name in another report, every subject: its own
    tfl_set_report_set(tfl_output("T-9-3", "table", label = "Demographics", template = c(list(name = "demog"), dm)), "SAF"))
  for (o in outs) tfl_write_output(o, file.path(d, "spec", "outputs", paste0(o$id, ".yml")))
  st <- tfl_read_study_spec(d)
  code <- paste(tfl_ard_code(st, output_id = "T-9-2", save = FALSE, part = "body"),
                collapse = "\n")
  # the denominator: the analysis set and the subset, two filter() calls; the
  # target subjects, then the target records
  expect_match(code, paste0("adsl_sub <- adsl |>\n  filter(SAFFL == \"Y\") |>\n",
                            "  filter(PART == \"Part 1\")"), fixed = TRUE)
  expect_match(code, paste0("    select(adsl_sub, USUBJID, TRT01A),\n    by = \"USUBJID\",\n",
                            "    relationship = \"many-to-one\"\n  ) |>\n",
                            "  filter(TRTEMFL == \"Y\")"), fixed = TRUE)
  ard <- suppressMessages(tfl_build_ard(st, dir = d, save = FALSE))
  saf <- sl[sl$SAFFL == "Y", ]
  p1 <- saf[saf$PART == "Part 1", ]
  n_of <- function(a, o, id) {
    r <- a[a$output_id == o & a$analysis_id == id & a$variable == "TRT01A" &
             a$stat_name == "n", ]
    stats::setNames(unlist(r$stat), as.character(unlist(r$variable_level)))
  }
  expect_identical(as.integer(n_of(ard, "T-9-1", "BIGN")[c("Drug X", "Control")]),
                   as.integer(table(p1$TRT01A)[c("Drug X", "Control")]))
  expect_identical(as.integer(n_of(ard, "T-9-3", "BIGN")[c("Drug X", "Control")]),
                   as.integer(table(saf$TRT01A)[c("Drug X", "Control")]))
  # the AE table: Part 1's subjects with a TEAE, over Part 1's N
  te <- adae[adae$TRTEMFL == "Y" & adae$USUBJID %in% p1$USUBJID, ]
  any <- ard[ard$output_id == "T-9-2" & ard$stat_name %in% c("n", "N") &
               vapply(ard$variable_level, function(v) identical(unlist(v), TRUE) ||
                        is.null(unlist(v)), NA), ]
  arm <- vapply(any$group1_level, function(v) as.character(unlist(v))[1L], "")
  over <- any[any$variable == "..ard_hierarchical_overall.." & arm == "Drug X", ]
  expect_identical(as.integer(unlist(over$stat[over$stat_name == "n"])),
                   length(unique(te$USUBJID[te$TRT01A == "Drug X"])))
  expect_identical(as.integer(unlist(over$stat[over$stat_name == "N"])),
                   sum(p1$TRT01A == "Drug X"))
  # A (the call) = B (the items)
  tab <- function(p) {
    t <- as.data.frame(suppressMessages(rtfreporter::plan_apply(p, "table")))
    t[] <- lapply(t, as.character)
    t
  }
  for (id in c("T-9-1", "T-9-2")) {
    ro <- tfl_resolve_output(tfl_read_output(file.path(d, "spec", "outputs",
                                                       paste0(id, ".yml"))), st)
    a <- ard[ard$output_id == id, ]
    b <- tab(suppressMessages(tfl_content_run(ro, a)))
    e <- new.env()
    e$ard <- a
    suppressMessages(eval(parse(text = tfl_content_code(ro, pipe = "|>")), envir = e))
    expect_identical(tab(e$plan), b)
  }
})

test_that("a figure (km) of Part 1's subjects: A = B = the template SPEC", {
  skip_on_cran()
  skip_if_not_installed("ggsurvfit")
  skip_if_not_installed("dplyr")
  skip_if_not_installed("haven")
  d <- tempfile()
  on.exit(unlink(d, recursive = TRUE))
  data <- tplfig_study(d, c("adsl", "adtte"), "KM-SUB")
  sl <- subset_adsl()
  haven::write_xpt(tflspec:::.ai_chr(sl), file.path(d, "adam", "adsl.xpt"))
  data$adsl <- as.data.frame(haven::read_xpt(file.path(d, "adam", "adsl.xpt")))
  o <- tfl_set_report_set(tfl_output("F-9-2", "figure", label = "KM curves, Part 1",
                  template = list(name = "km",
                                  param = "PFS", by = "TRT01A", risk_table = FALSE,
                                              subset = "PART == \"Part 1\"")), "SAF")
  x <- tplfig_check(o, d, data)
  txt <- paste(x$a, collapse = "\n")
  expect_match(txt, "PART == \"Part 1\"", fixed = TRUE)
  env <- new.env(parent = .fig_pkg_env(c(attr(x$a, "libs"), "tflspec")))
  for (n in names(data)) assign(n, data[[n]], envir = env)
  eval(parse(text = tfl_fig_setup_code()), env)
  eval(parse(text = tfl_helpers_code()), env)
  # (the program reads the study's files: its subjects part first; run in the
  # study, as tplfig_check() runs it)
  wd <- setwd(d)
  on.exit(setwd(wd), add = TRUE, after = FALSE)
  eval(parse(text = x$a), env)
  setwd(wd)
  p1 <- sl$USUBJID[sl$SAFFL == "Y" & sl$PART == "Part 1"]
  expect_setequal(unique(env$adtte_sub$USUBJID),
                  intersect(p1, adtte$USUBJID[adtte$PARAMCD == "PFS"]))
})
