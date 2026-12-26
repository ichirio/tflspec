# An arm of the study with subjects in the population and no record the report shows: what each shipped
# template does.  Three arms made from the example data (A 5, B 3, C 3 subjects), arm C then
#   no_records:  no record of C in any record dataset (its subjects stay in ADSL)
#   where:       the report's `where` drops every record of C
# and the printed table, or the made plot, is read (not the RTF text).
# Held as it is today:
#   - a table's arm column (a figure's arm) is there, with zeros / blanks / dashes;
#   - the templates in .group_gone_templates (R/check_spec_group_gone.R) leave the arm out: the check says
#     so with a warning; each is held as it is and comes off that list, here and there, when it is mended.
# The templates are those of the installed series: a new one needs its report in `ep_reports`
# (helper-every-param.R) or a reason in `aw_not_run`.

aw_not_run <- c(
  t_pk_conc = "the example data have no ADPC",
  f_rate_plot = "not by arm: one row for each term",
  f_forest_hr = "an arm's row without events is another change (its arm stays, the forest-no-event work)")
aw_arm <- "Drug Y"

aw_data <- function() {
  dsn <- c("adsl", "adae", "adlb", "advs", "adtte", "adrs", "adex")
  d <- lapply(stats::setNames(dsn, dsn), function(n) as.data.frame(getExportedValue("tflspec", n)))
  has <- Reduce(intersect, lapply(d[-1], function(x) unique(as.character(x$USUBJID))))
  s <- d$adsl[as.character(d$adsl$USUBJID) %in% has & d$adsl$SAFFL == "Y" & d$adsl$ITTFL == "Y", ]
  s$TRT01A <- as.character(s$TRT01A)
  A <- head(as.character(s$USUBJID[s$TRT01A == "Control"]), 5)
  B <- head(as.character(s$USUBJID[s$TRT01A == "Drug X"]), 3)
  C <- head(setdiff(as.character(s$USUBJID[s$TRT01A == "Drug X"]), B), 3)
  arm <- c(stats::setNames(rep("Control", 5), A), stats::setNames(rep("Drug X", 3), B), stats::setNames(rep(aw_arm, 3), C))
  num <- c(Control = 1L, `Drug X` = 2L, `Drug Y` = 3L)
  d <- lapply(d, function(x) {
    x <- x[as.character(x$USUBJID) %in% names(arm), , drop = FALSE]
    a <- unname(arm[as.character(x$USUBJID)])
    for (v in intersect(c("TRT01A", "TRT01P", "ARM", "ACTARM", "TRTA", "TRTP"), names(x))) x[[v]] <- a
    for (v in intersect(c("TRT01AN", "TRT01PN", "TRTAN", "TRTPN"), names(x))) x[[v]] <- unname(num[a])
    for (v in names(x)) if (is.factor(x[[v]])) x[[v]] <- as.character(x[[v]])
    x
  })
  list(data = d, C = C)
}

aw_study <- function(data) {
  d <- file.path(withr::local_tempdir(.local_envir = parent.frame()), "study")
  dir.create(file.path(d, "adam"), recursive = TRUE)
  for (n in names(data)) haven::write_xpt(tflspec:::.ai_chr(data[[n]]), file.path(d, "adam", paste0(n, ".xpt")))
  .test_study_init(d, adam = "adam", study_id = "AW-1")
  copy_init_series(d)
  d
}

# The text of what the report shows: a table's printed cells and headings, a figure's data, scales and panels
aw_shown <- function(d, short, extra = character()) {
  id <- paste0("X-", gsub("_", "-", short))
  rep <- ep_reports[[short]]
  if (any(grepl("^  where:", extra))) rep <- rep[!startsWith(rep, "  where:")]
  if (identical(short, "f_scatter_ref")) {
    f1 <- "PARAMCD == \"ALT\" & AVISIT == \"CYCLE 2 DAY 1\""
    extra <- if (length(extra)) sub("^  where: !r ", paste0("  where: !r ", f1, " & "), extra) else paste0("  where: !r ", f1)
  }
  if (identical(short, "t_response")) extra <- c(extra, "  responders: [PR]")
  unlink(list.files(file.path(d, "spec", "outputs"), full.names = TRUE))
  writeLines(c(paste0("id: ", id), "label: Sweep", rep, extra), file.path(d, "spec", "outputs", paste0(id, ".yml")))
  old <- setwd(d)
  on.exit(setwd(old))
  st <- tfl_read_study_spec(".")
  o <- tfl_read_output(file.path("spec", "outputs", paste0(id, ".yml")))
  ct <- suppressWarnings(suppressMessages(tflspec:::.output_build_content(o, st)))
  if (identical(o$kind, "figure")) {
    ps <- if (inherits(ct, "ggplot")) list(ct) else Filter(function(x) inherits(x, "ggplot"), unlist(ct, recursive = TRUE))
    return(unlist(lapply(ps, function(pl) {
      b <- ggplot2::ggplot_build(pl)
      c(unlist(lapply(c(list(pl$data), lapply(pl$layers, function(l) l$data), b$data),
                      function(x) if (is.data.frame(x)) unlist(lapply(x, function(v) as.character(unlist(v)))))),
        unlist(lapply(b$plot$scales$scales, function(x) tryCatch(as.character(x$get_limits()), error = function(e) NULL))),
        unlist(lapply(b$layout$layout, as.character)))
    })))
  }
  tbs <- suppressMessages(rtfreporter::plan_apply(ct))
  unlist(lapply(tbs, function(x) c(names(x$data), as.character(unlist(x$data)), as.character(unlist(x$col_header)))))
}

test_that("every template of the series is run here, or has its reason", {
  have <- sub("\\.yml$", "", list.files(system.file("series", "tflspec_v1", "templates", package = "tflspec"),
                                         pattern = "^[tf]_.*\\.yml$"))
  expect_identical(setdiff(have, c(names(ep_reports), names(aw_not_run))), character())
  expect_true(all(names(.group_gone_templates) %in% have))
})

test_that("an arm with subjects and no record: its column or curve is there, or the template is on the check's list", {
  skip_on_cran()
  skip_if_not_installed("haven")
  md <- aw_data()
  inC <- function(x) as.character(x$USUBJID) %in% md$C
  no_rec <- md$data
  for (n in setdiff(names(no_rec), "adsl")) no_rec[[n]] <- no_rec[[n]][!inC(no_rec[[n]]), , drop = FALSE]
  cases <- list(
    no_records = list(data = no_rec, extra = function(short) character()),
    where = list(data = md$data, extra = function(short) {
      if (short %in% c("t_summary", "t_disposition", "t_dm_baseline")) return(NULL)
      w <- switch(short,
                  t_lab_shift = "AVISIT == \"WORST POST-BASELINE\" & TRT01A != \"Drug Y\"",
                  t_listing_summary = "AVISIT == \"BASELINE\" & TRT01A != \"Drug Y\"",
                  "TRT01A != \"Drug Y\"")
      paste0("  where: !r ", w)
    }))
  have <- sub("\\.yml$", "", list.files(system.file("series", "tflspec_v1", "templates", package = "tflspec"),
                                         pattern = "^[tf]_.*\\.yml$"))
  for (cs in names(cases)) {
    d <- aw_study(cases[[cs]]$data)
    for (short in setdiff(intersect(have, names(ep_reports)), names(aw_not_run))) {
      extra <- cases[[cs]]$extra(short)
      if (is.null(extra)) next
      shown <- aw_shown(d, short, extra)
      there <- any(grepl(aw_arm, shown, fixed = TRUE))
      lab <- sprintf("%s, %s", short, cs)
      if (short %in% names(.group_gone_templates)) {
        expect_false(there, label = paste(lab, "(on .group_gone_templates: mended? take it off the list)"))
      } else {
        expect_true(there, label = paste(lab, "shows the arm"))
      }
    }
  }
})
