# A model's reference arm is the report's `ref`, whatever the code list's
# order; the list orders only what is shown (tflspec#1342).  Fictional data,
# the arms coded A (Drug X) and P (Control).

frf_study <- function(reports) {
  d <- tempfile("frf")
  dir.create(file.path(d, "adam"), recursive = TRUE)
  # (the arms recoded: Control P, the other arm A)
  code <- function(x) {
    x <- as.data.frame(x)
    for (v in intersect(c("TRT01A", "TRT01P"), names(x))) {
      a <- as.character(x[[v]])
      x[[v]] <- ifelse(is.na(a), NA_character_, ifelse(a == "Control", "P", "A"))
    }
    x
  }
  for (nm in c("adsl", "adtte")) {
    e <- new.env()
    utils::data(list = nm, package = "tflspec", envir = e)
    x <- code(e[[nm]])
    stopifnot(setequal(stats::na.omit(unique(x$TRT01A)), c("A", "P")))
    haven::write_xpt(x, file.path(d, "adam", paste0(nm, ".xpt")))
  }
  invisible(.test_study_init(d, adam = "adam", study_id = "FRF"))
  invisible(suppressMessages(copy_series_templates(d, "tflspec_v1/f_forest_hr")))
  out <- file.path(d, "spec", "outputs")
  dir.create(out, recursive = TRUE, showWarnings = FALSE)
  for (k in names(reports)) {
    writeLines(c(paste0("id: ", k), "kind: figure", paste("label:", k), reports[[k]]),
               file.path(out, paste0(k, ".yml")))
  }
  d
}

# the overall hazard ratio of an arm against the model's reference
frf_hr <- function(d, id) {
  st <- tfl_read_study_spec(d)
  ard <- local({
    w <- setwd(d)
    on.exit(setwd(w))
    out <- NULL
    utils::capture.output(out <- suppressWarnings(suppressMessages(tfl_build_ard(st, output_id = id))))
    out
  })
  a <- ard[ard$analysis_id %in% "HR" & ard$stat_name %in% "estimate", , drop = FALSE]
  lv <- vapply(a$variable_level, function(v) if (length(v)) as.character(v[[1L]]) else NA_character_, "")
  g1 <- vapply(a$group1_level, function(v) if (length(v)) as.character(v[[1L]]) else NA_character_, "")
  keep <- !is.na(lv) & g1 %in% "ALL"
  est <- suppressWarnings(as.numeric(vapply(a$stat, function(v) if (length(v)) as.character(v[[1L]]) else NA_character_, "")))
  keep <- keep & !is.na(est)
  stats::setNames(est[keep], lv[keep])
}

test_that("f_forest_hr: the reference is ref, whatever the code list's order", {
  skip_on_cran()
  for (p in c("haven", "cards", "cardx", "survival", "broom.helpers")) skip_if_not_installed(p)
  base <- c("template:", "  name: tflspec_v1/f_forest_hr", "  population: ITT", "  param: OS",
            "  by: TRT01A", "  subgroup_vars: [SEX]",
            "  conditions:", "    - {subgroup: SEX, subgroup_lvl: F, where: !r SEX == \"F\"}")
  a_first <- c("codelists:", "  TRT01A: [{value: A, label: Drug X}, {value: P, label: Control}]")
  d <- frf_study(list(
    `F-NOLIST` = c(base, "  ref: P"),
    `F-LIST` = c(base, "  ref: P", a_first),
    `F-DEFAULT` = c(base, a_first)))
  # (the reference arm's row: an estimate of 1)
  ref_of <- function(x) names(x)[abs(x - 1) < 1e-8]
  no_list <- frf_hr(d, "F-NOLIST")
  with_list <- frf_hr(d, "F-LIST")
  expect_identical(ref_of(no_list), "P")
  # (the code list's first arm A is not the reference: still P, the same HR)
  expect_identical(ref_of(with_list), "P")
  expect_equal(with_list[sort(names(with_list))], no_list[sort(names(no_list))])
  # (no ref: the first arm in the code list's order, A; P against it)
  default <- frf_hr(d, "F-DEFAULT")
  expect_identical(ref_of(default), "A")
  expect_equal(default[["P"]], 1 / no_list[["A"]], tolerance = 1e-6)
})

test_that("SR0836 f_forest_hr: a comparison that is the reference arm stops the figure", {
  skip_on_cran()
  for (p in c("haven", "cards", "cardx", "survival", "broom.helpers", "ggplot2")) skip_if_not_installed(p)
  base <- c("template:", "  name: tflspec_v1/f_forest_hr", "  population: ITT", "  param: OS",
            "  by: TRT01A", "  ref: P")
  d <- frf_study(list(`F-SAME` = c(base, "  comparison: P"), `F-OTHER` = c(base, "  comparison: A")))
  st <- tfl_read_study_spec(d)
  run <- function(id) {
    ard <- suppressWarnings(suppressMessages(tfl_build_ard(st, d, output_id = id, save = FALSE)))
    ro <- tfl_resolve_output(tfl_read_outputs(d)[[id]], st)
    tfl_content_run(ro, list(ard = ard), study = st)
  }
  expect_error(suppressWarnings(run("F-SAME")), "`comparison` (P) is the reference arm", fixed = TRUE)
  expect_no_error(suppressWarnings(run("F-OTHER")))
})
