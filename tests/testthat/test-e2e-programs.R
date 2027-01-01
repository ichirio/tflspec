# The ARD programs of a study, run end to end by a child R that has no
# tflspec (the programs run on base R, cards and dplyr): a template's
# derive step on a data that lacks its order variable, a text comparison on
# a list column, and the denominator's join of a column the subjects' data
# does not have.

ep_skip <- function() {
  skip_on_cran()
  skip_if_not_installed("cards")
  skip_if_not_installed("dplyr")
  skip_if_not_installed("haven")
}
ep_study <- function(root, datasets) {
  d <- file.path(root, "study")
  dir.create(file.path(d, "adam"), recursive = TRUE)
  for (x in datasets) {
    haven::write_xpt(tflspec:::.ai_chr(getExportedValue("tflspec", x)),
                     file.path(d, "adam", paste0(x, ".xpt")))
  }
  .test_study_init(d, adam = "adam", study_id = "EP-1")
  copy_series_templates(d, series = "tflspec_v1")
  d
}
# the output's program, run by a child R from the study folder (the child
# looks for packages where this R does; system2(env = ) is Unix-only); the
# ARD it made, and what the child printed
ep_run_child <- function(d, id) {
  rscript <- file.path(R.home("bin"), "Rscript")
  withr::local_envvar(R_LIBS = paste(.libPaths(), collapse = .Platform$path.sep))
  st <- tfl_read_study_spec(d)
  code <- tfl_ard_code(st, output_id = id, save = FALSE, dir = d)
  withr::local_dir(d)
  writeLines(c(code, "saveRDS(ard, 'ard.rds')"), "prog.R")
  out <- suppressWarnings(system2(rscript, "prog.R", stdout = TRUE, stderr = TRUE))
  # (and the child's exit status, so that a failure says it: a program that
  # stops prints its error; a child that printed nothing at all did not run R)
  st <- attr(out, "status")
  out <- c(out, sprintf("[the child R (%s): exit status %s]", rscript, if (is.null(st)) 0L else st))
  list(ard = if (file.exists("ard.rds")) readRDS("ard.rds"), out = out, code = code)
}

test_that("reorder_by(): the order variable's order, or the values' own with a message", {
  e <- new.env()
  eval(parse(text = tfl_helpers_code(), encoding = "UTF-8"), envir = e)
  d <- data.frame(PARAM = c("ALT", "AST", "ALT"), PARAMN = c(2, 1, 2))
  expect_identical(levels(e$reorder_by(d$PARAM, d$PARAMN)), c("AST", "ALT"))
  expect_message(f <- dplyr::mutate(d, PARAM = e$reorder_by(PARAM, NOPE))$PARAM,
                 "the data has no NOPE")
  expect_identical(levels(f), c("ALT", "AST"))
})

test_that("a denominator's by column the subjects' data lacks (AESEV): the records' own", {
  ep_skip()
  d <- ep_study(withr::local_tempdir(), c("adsl", "adae"))
  f <- file.path(d, "spec", "outputs", "T-AE.yml")
  tfl_write_output(tfl_set_report_set(spec_output("table",
    "T-AE", label = "TEAE by severity",
    ard = list(
      analysis_data = list(
        list(id = "adsl_sub", from = "ADSL", population = "SAF"),
        list(id = "adae_sub", from = "ADAE", subjects_in = "adsl_sub",
             where = tfl_r("TRTEMFL == \"Y\""))),
      analyses = list(
        list(id = "BIGN", method = "categorical", data = "adsl_sub", variables = "TRT01A"),
        list(id = "TEAE", method = "hierarchical", data = "adae_sub",
             by = c("TRT01A", "AESEV"), variables = c("AEBODSYS", "AEDECOD"),
             denominator = "adsl_sub", args = "over_variables = TRUE"))),
    data = list(source = "ard", object = "ard"),
    content = list(tfl_item("table_plan", list(cols = c("TRT01A", "AESEV"),
                                               rows = list(group1 = "AEBODSYS"),
                                               label = "AEDECOD")))), "SAF"), f)
  r <- ep_run_child(d, "T-AE")
  # the join takes from ADSL only what it has; AESEV is dropped from nothing
  expect_true(any(grepl("select(-any_of(names(select(adsl_sub, any_of(c(\"TRT01A\", \"AESEV\"))))))",
                        r$code, fixed = TRUE)))
  expect_true(any(grepl("select(adsl_sub, USUBJID, TRT01A, any_of(\"AESEV\"))",
                        r$code, fixed = TRUE)))
  expect_false(is.null(r$ard), info = paste(r$out, collapse = "\n"))
  expect_false(any(grepl("doesn't exist", r$out)))
  a <- r$ard[r$ard$analysis_id %in% "TEAE", ]
  expect_true(any(a$group2 %in% "AESEV"))
  expect_setequal(unique(unlist(a$group2_level[a$group2 %in% "AESEV"])),
                  unique(adae$AESEV[adae$TRTEMFL == "Y"]))
})

# t_ae_sev_soc_pt (SR1512): the template alone, and with the toxicity grade,
# end to end; the subjects at their worst level of a row, counted in plain R
sev_plain <- function(var, levs, key = NULL, value = NULL) {
  adsl <- tflspec::adsl
  adsl$TRT01A <- as.character(adsl$TRT01A)
  saf <- adsl[adsl$SAFFL %in% "Y" & !is.na(adsl$TRT01A) & nzchar(adsl$TRT01A), c("USUBJID", "TRT01A")]
  ae <- tflspec::adae[tflspec::adae$TRTEMFL %in% "Y", setdiff(names(tflspec::adae), "TRT01A")]
  ae <- merge(ae, saf, by = "USUBJID")
  if (!is.null(key)) ae <- ae[ae[[key]] %in% value, ]
  ae$rank <- match(as.character(ae[[var]]), levs)
  w <- stats::aggregate(rank ~ USUBJID + TRT01A, ae, max)
  tab <- table(factor(w$TRT01A, unique(saf$TRT01A)), factor(levs[w$rank], levs))
  stats::setNames(as.integer(t(tab)), paste(rep(rownames(tab), each = length(levs)), levs))
}
sev_ard <- function(ard, var, levs, key = NULL, value = NULL) {
  a <- ard[ard$stat_name == "n" & ard$analysis_id != "BIGN", ]
  chr <- function(x) vapply(x, function(y) paste(y, collapse = "|"), "")
  a <- if (is.null(key)) a[chr(a$variable) == "..ard_hierarchical_overall..", ] else a[chr(a$variable) == key & chr(a$variable_level) == value, ]
  a <- a[chr(a$group2) == var, ]
  arms <- unique(chr(a$group1_level))
  stats::setNames(as.integer(unlist(a$stat)), paste(chr(a$group1_level), chr(a$group2_level)))[
    paste(rep(arms, each = length(levs)), levs)]
}
sev_run <- function(extra = NULL) {
  d <- ep_study(withr::local_tempdir(.local_envir = parent.frame()), c("adsl", "adae"))
  writeLines(c("id: T-SEV", "kind: table", "label: TEAE by severity", "template:",
               "  name: tflspec_v1/t_ae_sev_soc_pt", extra), file.path(d, "spec", "outputs", "T-SEV.yml"))
  ep_run_child(d, "T-SEV")
}

test_that("SR1512: t_ae_sev_soc_pt with its defaults: the subjects at their worst AESEV, as plain R counts them", {
  ep_skip()
  r <- sev_run()
  expect_false(is.null(r$ard), info = paste(r$out, collapse = "\n"))
  lv <- c("MILD", "MODERATE", "SEVERE")
  expect_equal(sev_ard(r$ard, "AESEV", lv), sev_plain("AESEV", lv))
  expect_equal(sev_ard(r$ard, "AESEV", lv, "AEBODSYS", "GASTROINTESTINAL DISORDERS"),
               sev_plain("AESEV", lv, "AEBODSYS", "GASTROINTESTINAL DISORDERS"))
  expect_equal(sev_ard(r$ard, "AESEV", lv, "AEDECOD", "Diarrhoea"),
               sev_plain("AESEV", lv, "AEDECOD", "Diarrhoea"))
})

test_that("SR1512: t_ae_sev_soc_pt with the toxicity grade (ATOXGR, 1 to 5), as plain R counts them", {
  ep_skip()
  r <- sev_run(c("  worst_var: ATOXGR", "  worst_levels: [\"1\", \"2\", \"3\", \"4\", \"5\"]"))
  expect_false(is.null(r$ard), info = paste(r$out, collapse = "\n"))
  lv <- as.character(1:5)
  expect_equal(sev_ard(r$ard, "ATOXGR", lv), sev_plain("ATOXGR", lv))
  expect_equal(sev_ard(r$ard, "ATOXGR", lv, "AEDECOD", "Neutropenia"),
               sev_plain("ATOXGR", lv, "AEDECOD", "Neutropenia"))
})

test_that("SR1512: t_ae_sev_soc_pt adds no processing: t_hierarchy's, with its own defaults and the footnote", {
  tp <- .series_read_yaml(system.file("series", "tflspec_v1", "templates", "t_ae_sev_soc_pt.yml", package = "tflspec"))
  expect_identical(tp$extends, "t_hierarchy")
  expect_null(tp$data); expect_null(tp$analysis); expect_null(tp$content)
  expect_match(tp$page$footnotes[["1"]]$left, "once in each row, at the worst severity", fixed = TRUE)
})
