# tflspec_v1's samples of series functions (R/, package tflspecv1) and
# their templates: each gives the output of the card template to use
# (t_summary, t_shift, f_km); the analysis functions keep each
# analysis's own id; inst/examples/dm-three-forms is what its make.R makes.
# Fictional data only (the package's adsl, adlb, adtte).

skip_if_not_installed("rtfreporter")
skip_if_not_installed("haven")

# a fictional study with the whole tflspec_v1 copied (R/ too) and the reports
sf_study <- function(env = parent.frame()) {
  as_study(withr::local_tempdir(.local_envir = env))
}
sf_report <- function(d, id, template, kind = "table", lines = character(), more = character()) {
  writeLines(c(paste0("id: ", id), paste0("kind: ", kind), paste0("label: ", id), "template:",
               paste0("  name: tflspec_v1/", template), if (length(lines)) paste0("  ", lines), more),
             file.path(d, "spec", "outputs", paste0(id, ".yml")))
}

# The definition table of the two demographics samples, as a report gives it
sf_dm_rows <- c("dm_rows:",
                "  - {variable: AGE, type: continuous, statistics: [N, mean, sd, median, min, max]}",
                "  - {variable: SEX, type: categorical}")

# A figure report with a template, drawn in the study folder (the working
# folder): the datasets its steps read or its data rows (and its ARD when it
# has analyses), the template's design run, the PNG under `out_dir`
sf_fig_draw <- function(st, o, out_dir) {
  data <- tflspec:::.contents_fig_data(o, st, ".")
  if (length(o$ard$analyses %||% list())) {
    data$ard <- suppressMessages(tfl_build_ard(st, dir = ".", output_id = o$id, save = FALSE))
  }
  fig <- suppressMessages(suppressWarnings(tfl_content_run(o, data, study = st)))
  dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)
  png <- file.path(out_dir, paste0(o$id, ".png"))
  ggplot2::ggsave(png, fig, width = 9, height = 5, dpi = 72)
  list(plot = fig, png = png)
}

# Reports built in process, as a study's programs build them: the study's
# helpers and the copy's R/ loaded (study_setup.R's), then each report's ARD,
# its content and its RTF (a figure's PNG and ggplot_build() data too)
sf_build <- function(d, ids) {
  out <- file.path(d, "rtf")
  dir.create(out, showWarnings = FALSE)
  before <- ls(globalenv(), all.names = TRUE)
  withr::defer(rm(list = setdiff(ls(globalenv(), all.names = TRUE), before), envir = globalenv()))
  tflspec:::.study_setup_eval(globalenv())
  for (f in list.files(file.path(d, "spec", "series", "tflspec_v1", "R"), "[.]R$", full.names = TRUE)) {
    sys.source(f, globalenv())
  }
  withr::local_dir(d)
  st <- tfl_read_study_spec(".")
  res <- list()
  for (id in ids) {
    msgs <- character()
    o <- tfl_resolve_output(tfl_read_output(file.path("spec", "outputs", paste0(id, ".yml"))), st)
    f <- file.path(out, paste0(id, ".rtf"))
    if (identical(o$kind, "figure")) {
      fig <- suppressMessages(sf_fig_draw(st, o, out))
      png <- file.path(out, paste0(id, ".png"))
      file.rename(fig$png, png)
      built <- ggplot2::ggplot_build(fig$plot)$data
      doc <- tfl_report(o, content = fig$plot, study = st)
      a <- NULL
    } else {
      a <- suppressWarnings(suppressMessages(tfl_build_ard(st, dir = ".", output_id = id, save = FALSE)))
      a <- a[a$output_id %in% id, , drop = FALSE]
      # (the content's messages kept: widen_ard()'s rows not used among them)
      p <- suppressWarnings(withCallingHandlers(tfl_content_run(o, a, study = st), message = function(m) {
        msgs <<- c(msgs, conditionMessage(m))
        invokeRestart("muffleMessage")
      }))
      doc <- tfl_report(o, content = p, study = st)
      png <- NULL
      built <- NULL
    }
    suppressMessages(rtfreporter::generate_rtfreport(doc, f, overwrite = TRUE))
    res[[id]] <- list(rtf = f, ard = a, png = png, built = built, messages = msgs)
  }
  res
}

# an RTF's lines but the date's and the running header's (its title and
# number are the report's own)
sf_body <- function(f) {
  x <- readLines(f, warn = FALSE)
  x[!grepl("[0-9]{2}:[0-9]{2}\\\\cell|\\\\creatim|^\\{\\\\header", x)]
}

test_that("tflspec_v1's functions: package tflspecv1, each with its definition", {
  s <- tfl_series_read("tflspec_v1")
  expect_identical(s$package, "tflspecv1")
  expect_setequal(names(s$functions),
                  paste0("tflspecv1::", c("sample_dm_ard_rows", "sample_dm_table", "sample_shift_ard",
                                          "sample_km_plot", "sample_km_legend_theme")))
  expect_length(attr(s$functions, "undefined"), 0L)
  expect_identical(s$functions[["tflspecv1::sample_km_plot"]]$figure, "plot")
  expect_identical(s$functions[["tflspecv1::sample_dm_table"]]$stage, "mapping")
})

test_that("the study copy gets R/, and study_setup.R sources it", {
  d <- sf_study()
  r <- file.path(d, "spec", "series", "tflspec_v1", "R")
  expect_setequal(list.files(r), list.files(file.path(tfl_series_dir("tflspec_v1"), "R")))
  setup <- tfl_setup_program("study_setup", study = tfl_read_study_spec(d))
  expect_true(any(grepl("file.path(path_spec, \"series\", \"tflspec_v1\", \"R\")", setup, fixed = TRUE)))
  expect_false("library(tflspecv1)" %in% setup)
})

test_that("DM: the three forms give one table, and each analysis keeps its id", {
  d <- sf_study()
  ex <- system.file("examples", "dm-three-forms", "spec", package = "tflspec")
  ids <- c("T-DM-1", "T-DM-2", "T-DM-3")
  file.copy(file.path(ex, paste0(ids, ".yml")), file.path(d, "spec", "outputs"), overwrite = TRUE)
  r <- sf_build(d, ids)
  expect_identical(sf_body(r[["T-DM-2"]]$rtf), sf_body(r[["T-DM-1"]]$rtf))
  expect_identical(sf_body(r[["T-DM-3"]]$rtf), sf_body(r[["T-DM-1"]]$rtf))
  for (id in ids) {
    expect_setequal(unique(r[[id]]$ard$analysis_id), c("BIGN", "AGE", "AGEGR1", "SEX", "RACE"))
    expect_identical(nrow(r[[id]]$ard), nrow(r[["T-DM-1"]]$ard), info = id)
  }
})

test_that("Lab shift: sample_shift_fn gives t_shift's table and ids; two conditions on one parameter, two ids", {
  d <- sf_study()
  rec <- c("data:", "  - id: rec_sub", "    where: !r PARAMCD %in% c(\"ALT\", \"HGB\") & !ABLFL %in% \"Y\"",
           paste0("    then: !r 'dplyr::arrange(match(ANRIND, c(\"HIGH\", \"LOW\", \"NORMAL\"))) |> ",
                  "dplyr::distinct(USUBJID, PARAMCD, .keep_all = TRUE)'"))
  for (pt in c("false", "true")) {
    sf_report(d, paste0("T-SH1-", pt), "t_shift", more = rec,
              lines = c("by: [TRT01A]", paste0("post_total: ", pt), "analysis_ids: {ALT: SH_ALT, HGB: SH_HGB}"))
    sf_report(d, paste0("T-SH3-", pt), "sample_shift_fn", more = rec,
              lines = c("by: [TRT01A]", paste0("post_total: ", pt), "conditions:",
                        "  - {analysis_id: SH_ALT, param: ALT}", "  - {analysis_id: SH_HGB, param: HGB}"))
  }
  # (what the conditions add: one parameter, two analyses by a visit)
  sf_report(d, "T-SH-VIS", "sample_shift_fn",
            more = c("data:", "  - id: rec_sub", "    where: !r PARAMCD %in% \"ALT\" & !ABLFL %in% \"Y\""),
            lines = c("by: [TRT01A]", "conditions:",
                      "  - {analysis_id: ALT_C2, param: ALT, where: 'AVISIT == \"CYCLE 2 DAY 1\"'}",
                      "  - {analysis_id: ALT_C3, param: ALT, where: 'AVISIT == \"CYCLE 3 DAY 1\"'}"))
  r <- sf_build(d, c("T-SH1-false", "T-SH3-false", "T-SH1-true", "T-SH3-true", "T-SH-VIS"))
  for (pt in c("false", "true")) {
    a1 <- r[[paste0("T-SH1-", pt)]]
    a3 <- r[[paste0("T-SH3-", pt)]]
    expect_identical(sf_body(a3$rtf), sf_body(a1$rtf), info = pt)
    expect_identical(table(a3$ard$analysis_id), table(a1$ard$analysis_id), info = pt)
  }
  v <- r[["T-SH-VIS"]]$ard
  expect_setequal(unique(v$analysis_id), c("BIGN", "ALT_C2", "ALT_C3", "ANY_RECORD"))
  n <- table(v$analysis_id)
  expect_identical(n[["ALT_C2"]], n[["ALT_C3"]])
  expect_gt(n[["ALT_C2"]], 0L)
})

test_that("KM: sample_km_fn and sample_km_hybrid draw f_km's figure", {
  skip_if_not_installed("ggsurvfit")
  d <- sf_study()
  for (x in list(c("F-KM1", "f_km"), c("F-KM2", "sample_km_fn"), c("F-KM3", "sample_km_hybrid"))) {
    sf_report(d, x[1], x[2], kind = "figure", lines = c("by: [TRT01A]", "population: ITT", if (x[2] == "f_km") "param: OS"))
  }
  r <- sf_build(d, c("F-KM1", "F-KM2", "F-KM3"))
  for (id in c("F-KM2", "F-KM3")) {
    expect_identical(unname(tools::md5sum(r[[id]]$png)), unname(tools::md5sum(r[["F-KM1"]]$png)), info = id)
    expect_equal(r[[id]]$built, r[["F-KM1"]]$built, info = id)
    expect_identical(sf_body(r[[id]]$rtf), sf_body(r[["F-KM1"]]$rtf), info = id)
  }
})

test_that("inst/examples/dm-three-forms: programs/ and output/ are what make.R makes", {
  ex <- system.file("examples", "dm-three-forms", package = "tflspec")
  to <- withr::local_tempdir()
  before <- ls(globalenv(), all.names = TRUE)
  withr::defer(rm(list = setdiff(ls(globalenv(), all.names = TRUE), before), envir = globalenv()))
  withr::local_dir(ex)
  # (the code as a study writes it: the packages its setup attaches without
  # `pkg::`, whatever an earlier test left)
  withr::local_options(tflspec.plain_ns = NULL, tflspec.attached = NULL, tflspec.user_attached = NULL)
  env <- new.env()
  assign("dm3_to", to, envir = env)
  suppressWarnings(suppressMessages(source("make.R", local = env)))
  for (f in list.files("programs")) {
    expect_identical(readLines(file.path(to, "programs", f)), readLines(file.path("programs", f)), info = f)
  }
  for (f in list.files("output")) {
    expect_identical(sf_body(file.path(to, "output", f)), sf_body(file.path("output", f)), info = f)
  }
  expect_setequal(list.files(file.path(to, "output")), list.files("output"))
})

# ---- the params of the sample templates act on the output (#1130) ----

test_that("sample_dm_fn: value_labels, a map of code to text, labels the values (#1130)", {
  d <- sf_study()
  sf_report(d, "T-DM-VL", "sample_dm_fn",
            lines = c("by: [TRT01A]", "value_labels: {SEX: {F: Women, M: Men}}", sf_dm_rows))
  r <- sf_build(d, "T-DM-VL")
  b <- paste(readLines(r[["T-DM-VL"]]$rtf, warn = FALSE), collapse = "\n")
  expect_match(b, "Women", fixed = TRUE)
  expect_match(b, "Men", fixed = TRUE)
})

test_that("total: a Total column headed by total_label, as the built-in demographics (#1130)", {
  d <- sf_study()
  tpls <- c("t_summary", "sample_dm_rows", "sample_dm_fn")
  for (t in tpls) {
    more <- if (identical(t, "t_summary")) c("population: SAF", "continuous: [AGE]", "categorical: [SEX]") else
      sf_dm_rows
    sf_report(d, paste0(t, "-no"), t, lines = c("by: [TRT01A]", "total: false", more))
    sf_report(d, paste0(t, "-yes"), t, lines = c("by: [TRT01A]", "total: true", more))
    sf_report(d, paste0(t, "-lab"), t, lines = c("by: [TRT01A]", "total: true", "total_label: All Subjects", more))
  }
  r <- sf_build(d, c(outer(tpls, c("no", "yes", "lab"), paste, sep = "-")))
  txt <- function(id) paste(readLines(r[[id]]$rtf, warn = FALSE), collapse = "\n")
  for (t in tpls) {
    expect_false(grepl("Total", txt(paste0(t, "-no")), fixed = TRUE), info = t)
    expect_match(txt(paste0(t, "-yes")), "Total", fixed = TRUE, info = t)
    expect_match(txt(paste0(t, "-lab")), "All Subjects", fixed = TRUE, info = t)
    # (the overall rows are read: none left over)
    expect_false(any(grepl("rows were not used", r[[paste0(t, "-yes")]]$messages, fixed = TRUE)), info = t)
  }
})

test_that("sample_dm_ard_rows(): a row's statistics are a list, in its order; an empty one the type's", {
  e <- new.env()
  sys.source(file.path(tfl_series_dir("tflspec_v1"), "R", "sample_dm_ard_rows.R"), e)
  d <- subset(as.data.frame(tflspec::adsl), SAFFL == "Y")
  rows <- list(list(variable = "AGE", type = "continuous", statistics = c("median", "N")),
               list(analysis_id = "S", variable = "SEX", type = "categorical"))
  a <- e$sample_dm_ard_rows(d, TRT01A, rows)
  expect_identical(unique(a$stat_name[a$analysis_id == "AGE"]), c("median", "N"))
  expect_setequal(a$stat_name[a$analysis_id == "S"], c("n", "N", "p"))
  # (the same table as a data frame)
  df <- data.frame(analysis_id = c("", "S"), variable = c("AGE", "SEX"), type = c("continuous", "categorical"))
  df$statistics <- I(list(c("median", "N"), NULL))
  b <- e$sample_dm_ard_rows(d, TRT01A, df)
  expect_identical(as.data.frame(b)[c("stat_name", "analysis_id")], as.data.frame(a)[c("stat_name", "analysis_id")])
})

test_that("the two demographics samples ask for their definition table; a new report starts from its sample", {
  for (t in c("sample_dm_rows", "sample_dm_fn")) {
    a <- tfl_arg_defs(template = paste0("tflspec_v1/", t))
    a <- a[a$name == "dm_rows", ]
    expect_true(a$required, info = t)
    expect_length(a$sample[[1L]], 4L)
    d <- sf_study()
    sf_report(d, "T-DM-NO", t, lines = "by: [TRT01A]")
    e <- tryCatch(tfl_resolve_output(tfl_read_output(file.path(d, "spec", "outputs", "T-DM-NO.yml")),
                                     tfl_read_study_spec(d)), error = conditionMessage)
    expect_match(e, "dm_rows", fixed = TRUE, info = t)
  }
})

test_that("f_forest_hr's conditions say what each column is", {
  a <- tfl_arg_defs(template = "tflspec_v1/f_forest_hr")
  cols <- a$columns[[which(a$name == "conditions")]]
  expect_identical(names(cols), c("subgroup", "subgroup_lvl", "where"))
  for (k in cols) expect_true(all(nzchar(c(k$label_en, k$label_ja, k$type, k$description))))
  expect_identical(cols$where$input, "condition")
})
