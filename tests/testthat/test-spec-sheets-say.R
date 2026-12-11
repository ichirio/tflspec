# The sheet round trip says what it does not keep (#689, part 2): the notes
# reach the person, what stops a conversion is dropped with a note, and the
# flat workbook leaves what it has no column for

# a small study from the text of its files (name under spec/ -> lines)
rts_study <- function(files = list(), study = NULL, env = parent.frame()) {
  d <- withr::local_tempdir(.local_envir = env)
  dir.create(file.path(d, "spec", "outputs"), recursive = TRUE)
  writeLines(c("datasets:", "  - dataset: ADSL", "    level: ADaM", "    path: adam/adsl.xpt",
               "  - dataset: ADTTE", "    level: ADaM", "    path: adam/adtte.xpt",
               "populations:", "  - id: SAF", "    dataset: ADSL", "    where: !r SAFFL == \"Y\"",
               "    label: Safety Population"), file.path(d, "spec", "data.yml"))
  write_study_yml(d, study %||% c("study_id: MIN-1", "title: minimal", "settings:",
                          "  output_path: output/tfl", "  program_dir: programs/tfl",
                          "  file: '{output_id}.rtf'", "keys:", "  id: USUBJID"))
  # (its page and default cards: its copy of the series, plan 23 P4)
  copy_series_templates(d, series = "tflspec_v1")
  if (is.null(files[["defaults.yml"]])) files[["defaults.yml"]] <- "codelists: {}"
  for (nm in names(files)) {
    f <- file.path(d, "spec", nm)
    dir.create(dirname(f), showWarnings = FALSE, recursive = TRUE)
    writeLines(files[[nm]], f)
  }
  d
}

rts_table <- function(id = "T-1", style = "standard_letter, tflspec_v1/standard_table_style", ...) {
  c(paste0("id: ", id), "kind: table", "label: One", "common: {population: SAF}",
    paste0("template: {name: [tflspec_v1/", style, "]}"), ...,
    "content:", "  - table_plan: {cols: TRT01A, rows: {group: variable}}")
}

# YAML -> sheets -> YAML, the messages kept
rts_trip <- function(d, env = parent.frame(), ...) {
  to <- withr::local_tempdir(.local_envir = env)
  msgs <- character()
  keep <- function(m) { msgs <<- c(msgs, conditionMessage(m)); invokeRestart("muffleMessage") }
  sh <- withCallingHandlers(tfl_sheets_from_yaml(d), message = keep)
  copy_series_templates(to, series = "tflspec_v1")
  r <- withCallingHandlers(tfl_yaml_from_sheets(sh, to, overwrite = TRUE, ...), message = keep)
  list(sh = sh, r = r, to = to, msgs = msgs,
       nc = yaml::read_yaml(file.path(to, "spec", "_not_converted.yml"))$not_converted)
}

test_that("the sheets' notes are written to _not_converted.yml, and counted in one message", {
  # (the study's ADaM metadata: no sheet holds it)
  d <- rts_study(list("defaults.yml" = c("adam_meta:", "  variables:",
                                         "    - {dataset: ADSL, variable: SEX, codelist: CL.SEX}",
                                         "  codelists:",
                                         "    - {codelist: CL.SEX, name: Sex, value: F, decode: Female, order: 1}"),
                      "outputs/T-1.yml" = rts_table()))
  x <- rts_trip(d)
  expect_gt(nrow(x$sh$not_converted), 0L)
  parts <- vapply(x$nc, function(e) e$sheet, "")
  expect_true("adam_meta" %in% parts)
  expect_identical(sum(grepl("could not hold", x$msgs)), 1L)
  expect_match(x$msgs[grepl("could not hold", x$msgs)],
               paste0("tfl_yaml_from_sheets(): ", nrow(x$sh$not_converted), " part"), fixed = TRUE)
  # the converter's own notes are still there, and the return lists all of them
  expect_true(all(x$sh$not_converted$reason %in% x$r$not_converted$reason))
})

test_that("a study that lost nothing says nothing, and its list is the converter's own", {
  d <- rts_study(list("outputs/T-1.yml" = rts_table()))
  x <- rts_trip(d)
  expect_identical(nrow(x$sh$not_converted), 0L)
  expect_identical(length(x$msgs), 0L)
  expect_identical(length(x$nc), nrow(x$r$not_converted))
})

# -- item 2: a figure written as items -------------------------------------------

rts_fig <- function(id = "F-1", top = NULL, data_extra = NULL) {
  c(paste0("id: ", id), "kind: figure", "label: Fig one", "common: {population: SAF}",
    "template: {name: [tflspec_v1/standard_letter, tflspec_v1/standard_figure_style]}", top,
    "data:", data_extra, "  steps:", "    - {step: read, dataset: ADTTE}", "    - {step: param, value: PFS}",
    "content:", "  - ggplot: {data: data, mapping: {x: AVAL, y: AGE}}", "  - geom_point: {size: 2}",
    "  - scale_x_continuous: {limits: !r 'c(0, 10)'}", "  - labs: {x: Time}")
}

test_that("a figure written as items comes back with its items and data, either figures =", {
  d <- rts_study(list("outputs/F-1.yml" = rts_fig()))
  a <- tfl_read_outputs(d)[["F-1"]]
  for (fg in c("design", "items")) {
    x <- rts_trip(d, figures = fg)
    b <- tfl_read_outputs(x$to)[["F-1"]]
    expect_length(b$content, 4L)
    expect_identical(b$content, a$content, info = fg)
    expect_identical(b$data$steps, a$data$steps, info = fg)
    # (its analysis set `common: {population: SAF}` comes back on its data:
    # canon 11-15, a figure's set is its data's, A2-1)
    expect_identical(b$data[["population"]], "SAF", info = fg)
    expect_null(b$common[["population"]], info = fg)
    expect_false(any(x$sh$not_converted$output %in% "F-1"), info = fg)
  }
  # the design list as a file (spec/figures/<id>.yml) keeps the items too
  f <- withr::local_tempfile(fileext = ".yml")
  tfl_write_fig_design(x$sh$figures[["F-1"]], f)
  expect_match(paste(readLines(f), collapse = "\n"), "limits: !r c(0, 10)", fixed = TRUE)
  y <- .conv_read_fig(f)
  expect_identical(lapply(y$content, .item_from_list), a$content)
})

test_that("what a figure of items has no place for is named in the notes, by report id", {
  d <- rts_study(list("outputs/F-1.yml" = rts_fig(top = "ggplot2_version: 4.0.0")))
  x <- rts_trip(d)
  expect_false(any(x$sh$not_converted$output %in% "F-1"))
  expect_identical(tfl_read_outputs(x$to)[["F-1"]]$ggplot2_version, "4.0.0")
  # the designer's plot settings beside the items are the design list's too
  d1 <- rts_study(list("outputs/F-1.yml" = rts_fig(top = c("plot:", "  title: T", "  theme: minimal"))))
  x1 <- rts_trip(d1)
  expect_false(any(x1$sh$not_converted$output %in% "F-1"))
  expect_identical(tfl_read_outputs(x1$to)[["F-1"]]$plot, tfl_read_outputs(d1)[["F-1"]]$plot)
  d2 <- rts_study(list("outputs/F-1.yml" = sub("steps:", "object: ard\n  steps:", rts_fig(), fixed = TRUE)))
  x2 <- rts_trip(d2)
  nc <- x2$sh$not_converted
  expect_match(nc$reason[nc$output %in% "F-1"], "object is not kept", fixed = TRUE)
  expect_true(any(vapply(x2$nc, function(e) identical(e$output, "F-1"), NA)))
})

# -- item 3: options: has no place on the sheets; a report's style is its template cell --

test_that("options.yml options: are named in the notes; a report's style goes through its template cell", {
  d <- rts_study(list(
    "options.yml" = c("options:", "  rtfreporter.png_device: ragg"),
    "outputs/T-1.yml" = rts_table("T-1", "small_letter, tflspec_v1/standard_table_style"),
    "outputs/T-2.yml" = rts_table("T-2")))
  x <- rts_trip(d)
  nc <- x$sh$not_converted
  expect_match(nc$reason[nc$part == "options"], "rtfreporter.png_device", fixed = TRUE)
  expect_false(any(nc$part %in% c("styles", "style")))
  # and they reach the person: the file, one message
  expect_true("options" %in% vapply(x$nc, function(e) e$sheet, ""))
  expect_identical(sum(grepl("could not hold", x$msgs, fixed = TRUE)), 1L)
  # the style a report names: its template cell, and back (plan 23 P10)
  rp <- x$sh$table$report
  expect_identical(rp$template[match(c("T-1", "T-2"), rp$output_id)],
                   c("tflspec_v1/small_letter | tflspec_v1/standard_table_style",
                     "tflspec_v1/standard_letter | tflspec_v1/standard_table_style"))
  outs <- tfl_read_outputs(x$to)
  expect_identical(outs[["T-1"]]$template, list(name = "tflspec_v1/small_letter+standard_table_style"))
  expect_identical(outs[["T-2"]]$template, list(name = "tflspec_v1/standard_letter+standard_table_style"))
})

test_that("a study with none of them has no such note", {
  x <- rts_trip(rts_study(list("outputs/T-1.yml" = rts_table())))
  expect_false(any(x$sh$not_converted$part %in% c("options", "styles", "style")))
})

# -- item 4: the study's code lists -------------------------------------------------

# the sample study (its report keeps its own TRT01A list; the study's lists,
# defaults.yml's, reach no report and no pattern holds one)
rts_cl_study <- function(env = parent.frame()) {
  d <- withr::local_tempdir(.local_envir = env)
  file.copy(list.files(system.file("extdata", "spec-yaml", package = "tflspec"), full.names = TRUE),
            d, recursive = TRUE)
  writeLines(c("datasets:", "  - dataset: ADSL", "    level: ADaM", "    path: adam/adsl.xpt",
               "populations:", "  - id: SAF", "    dataset: ADSL", '    where: !r SAFFL == "Y"',
               "    label: Safety Population"), file.path(d, "data.yml"))
  write_study_yml(d, c("study_id: S-1", "title: t", "keys:", "  id: USUBJID"))
  d
}

test_that("the study's code lists cross the sheets (A7); its ADaM metadata is named in the notes", {
  d <- rts_cl_study()
  x <- rts_trip(d)
  nc <- x$sh$not_converted
  expect_identical(sum(nc$part == "codelists"), 0L)
  expect_identical(unique(x$sh$study_codelists$name), c("SEX", "AGEGR1"))
  expect_identical(tfl_read_study_spec(x$to)$codelists, tfl_read_study_spec(d)$codelists)
  expect_identical(sum(nc$part == "adam_meta"), 1L)
  written <- x$nc[vapply(x$nc, function(e) identical(e$sheet, "adam_meta"), NA)]
  expect_length(written, 1L)
  expect_true(any(grepl("[0-9]+ parts?", x$msgs)))
})

test_that("a report's own code list makes the round trip: its program is the same", {
  skip_if_not_installed("cards")
  d <- rts_cl_study()
  x <- rts_trip(d)
  ard <- function(dir) {
    paste(tfl_ard_code(tfl_read_study_spec(dir), output_id = "T-14-1-1", save = FALSE), collapse = "\n")
  }
  before <- ard(d)
  expect_match(before, "set_levels(TRT01A = cl_trt01a", fixed = TRUE)
  # (the ARD program's list: codes only, CANON-3)
  expect_match(before, "cl_trt01a <- c(\"Drug X\", \"Control\")", fixed = TRUE)
  expect_identical(ard(x$to), before)
})

# -- item 5: what stopped the whole conversion ---------------------------------------

test_that("a pattern file stops the sheets: an old form, whatever it holds", {
  for (cs in list(c("content:", "  - plan_cells: {categorical: '{n}'}"),
                  c("content:", "  - plan_footnotes: {pages: [Note]}"),
                  "content: !r 'function(x) x'")) {
    d <- rts_study(list("patterns/p.yml" = cs, "outputs/T-1.yml" = rts_table()))
    expect_error(tfl_sheets_from_yaml(d), "spec/patterns/: p.yml (a pattern file) is no longer read",
                 fixed = TRUE, class = "tflspec_old_form")
  }
})

test_that("a study.yml settings: key the sheet does not read is kept, not a stop", {
  # (settings: is a closed list, spec-keys-v2: `params` is one of it, its
  # inner form open)
  study <- c("study_id: MIN-1", "title: minimal", "settings:",
             "  treatment: TRT01A", "  params:", "    retries: 3", "    custom: {a: 1, b: [x, y]}")
  d <- rts_study(list("outputs/T-1.yml" = rts_table()), study = study)
  x <- rts_trip(d)
  st <- yaml::read_yaml(file.path(x$to, "study.yml"))$settings
  # (the rounding is the study's force, defaults.yml `force:`: not a setting)
  expect_null(st$rounding)
  expect_identical(st$treatment, "TRT01A")
  # (the value as study.yml had it, where the sheet's text says the same)
  expect_identical(st$params$retries, 3L)
  expect_identical(st$params$custom, list(a = 1L, b = c("x", "y")))
  expect_identical(length(x$msgs), 0L)
})

test_that("a vector setting is written back as the vector", {
  study <- c("study_id: MIN-1", "title: minimal", "settings:", "  params: [a, b]")
  x <- rts_trip(rts_study(list("outputs/T-1.yml" = rts_table()), study = study))
  st <- yaml::read_yaml(file.path(x$to, "study.yml"))$settings
  expect_identical(st$params, c("a", "b"))
  # (the rounding is the study's force, defaults.yml `force:`: not a setting)
  expect_null(st$rounding)
})

test_that("a typed key study.yml never had still stops, with or without sheets$study", {
  d <- rts_study(list("outputs/T-1.yml" = rts_table()),
                 study = c("study_id: MIN-1", "title: minimal", "settings:", "  treatment: TRT01A"))
  sh <- tfl_sheets_from_yaml(d)
  sh$table$study <- rbind(sh$table$study, data.frame(key = "roundng", value = "sas"))
  to <- withr::local_tempdir()
  copy_series_templates(to, series = "tflspec_v1")
  expect_error(tfl_yaml_from_sheets(sh, to, overwrite = TRUE), "it does not read")
  sh$study <- NULL
  expect_error(tfl_yaml_from_sheets(sh, to, overwrite = TRUE), "it does not read")
  # a key study.yml had is kept
  sh <- tfl_sheets_from_yaml(d)
  tfl_yaml_from_sheets(sh, to, overwrite = TRUE)
  expect_identical(yaml::read_yaml(file.path(to, "study.yml"))$settings$treatment, "TRT01A")
})

# -- item 6: the flat workbook ----------------------------------------------------------

rts_flat_study <- function(env = parent.frame()) {
  rts_study(list(
    "data.yml" = c("datasets:", "  - dataset: ADSL", "    level: ADaM", "    path: adam/adsl.xpt",
                   "populations:", "  - id: SAF", "    dataset: ADSL", '    where: !r SAFFL == "Y"',
                   "    label: Safety Population",
                   "records:", "  - {id: SAE, dataset: ADSL, where: !r AESER == 'Y', label: Serious events}",
                   "objects:", "  - {id: n_saf, code: !r 200L, label: Subjects of the safety set}",
                   "groups:", "  - id: AGEG", "    label: Age group", "    levels:",
                   "      - {level: Young, where: !r AGE < 65}", "      - {level: Old, where: !r AGE >= 65}"),
    "outputs/T-1.yml" = rts_table(),
    "outputs/T-2.yml" = c(rts_table("T-2")[1:5], "page:", "  titles:", "    1: {center: Own, row_height_twips: 500}",
                          rts_table("T-2")[-(1:5)])),
    study = c("study_id: MIN-1", "title: minimal", "settings:",
              "  output_path: output/tfl", "  program_dir: programs/tfl",
              "  file: '{output_id}.rtf'", "keys:", "  id: USUBJID"),
    env = env)
}

# the study's page (its copied series' standard): lines with heights
rts_flat_page <- function(d) {
  f <- file.path(.study_series_root(d), "tflspec_v1", "templates", "standard_letter.yml")
  l <- readLines(f)
  at <- grep("^page:", l)
  writeLines(c(l[seq_len(at - 1L)], "page:",
               "  header:", "    1: {left: A, row_height_twips: 360}",
               "    2: {left: B, right: C}", "  footer:", "    1: {left: F, row_height_twips: 240}",
               "  titles:", "    1: {center: T, row_height_twips: 400}",
               "  footnotes:", "    1: {left: N, row_height_twips: 200}",
               "  rtf_document:", "    watermark: {fn: rtf_watermark, args: {text: DRAFT, angle: 30.0}}"), f)
  d
}

# a study's YAML files as parsed lists, the tags kept
rts_parsed <- function(d) {
  fs <- list.files(d, "[.]ya?ml$", recursive = TRUE, full.names = TRUE)
  stats::setNames(lapply(fs, yaml::read_yaml, handlers = .yaml_handlers()), sub(d, "", fs, fixed = TRUE))
}

test_that("an unedited write and import changes nothing: the lines' heights stay", {
  skip_if_not_installed("openxlsx")
  skip_if_not_installed("readxl")
  d <- rts_flat_page(rts_flat_study())
  before <- rts_parsed(d)
  xl <- withr::local_tempfile(fileext = ".xlsx")
  tfl_write_spec_xlsx(d, xl)
  msgs <- character()
  r <- withCallingHandlers(tfl_import_spec_xlsx(d, xl, write = TRUE),
                           message = function(m) { msgs <<- c(msgs, conditionMessage(m)); invokeRestart("muffleMessage") })
  expect_identical(nrow(r$changes), 0L)
  expect_identical(r$added, character())
  expect_identical(r$missing, character())
  expect_identical(r$ignored, character())
  expect_identical(msgs, character())
  expect_identical(rts_parsed(d), before)
  # the heights are there (the study's page: its series' standard)
  y <- yaml::read_yaml(file.path(.study_series_root(d), "tflspec_v1", "templates", "standard_letter.yml"),
                       handlers = .yaml_handlers())
  pg <- y$page
  expect_identical(pg$header[["1"]]$row_height_twips, 360L)
  expect_identical(pg$titles[["1"]]$row_height_twips, 400L)
  expect_identical(pg$footnotes[["1"]]$row_height_twips, 200L)
  expect_identical(pg$footer[["1"]]$row_height_twips, 240L)
})

test_that("an edit to a line's text keeps the line's height", {
  skip_if_not_installed("openxlsx")
  skip_if_not_installed("readxl")
  d <- rts_flat_page(rts_flat_study())
  xl <- withr::local_tempfile(fileext = ".xlsx")
  tfl_write_spec_xlsx(d, xl)
  wb <- openxlsx::loadWorkbook(xl)
  h <- openxlsx::read.xlsx(wb, "titles")
  h$center[h$output_id %in% "T-2" & h$line == "1"] <- "Own (edited)"
  openxlsx::writeData(wb, "titles", h)
  openxlsx::saveWorkbook(wb, xl, overwrite = TRUE)
  r <- tfl_import_spec_xlsx(d, xl, write = TRUE)
  expect_identical(r$changes$to[r$changes$sheet == "titles"], "center=Own (edited); row_height_twips=500")
  y <- yaml::read_yaml(file.path(d, "spec", "outputs", "T-2.yml"), handlers = .yaml_handlers())
  expect_identical(y$page$titles[["1"]]$center, "Own (edited)")
  expect_identical(y$page$titles[["1"]]$row_height_twips, 500L)
  # (a row with no report is the series' look, changed in its copy: an old form)
  h <- openxlsx::read.xlsx(wb, "titles")
  h[nrow(h) + 1L, ] <- NA
  h$line[nrow(h)] <- "9"
  h$center[nrow(h)] <- "A (edited)"
  openxlsx::writeData(wb, "titles", h)
  openxlsx::saveWorkbook(wb, xl, overwrite = TRUE)
  expect_error(tfl_import_spec_xlsx(d, xl, write = FALSE), "tfl_series_look_from_sheets", class = "tflspec_old_form")
})

test_that("an edit to the records or objects sheet is said, per sheet, and not taken in", {
  skip_if_not_installed("openxlsx")
  skip_if_not_installed("readxl")
  d <- rts_flat_study()
  xl <- withr::local_tempfile(fileext = ".xlsx")
  w <- tfl_write_spec_xlsx(d, xl)
  expect_true(all(c("records", "objects") %in% w$sheets))
  wb <- openxlsx::loadWorkbook(xl)
  r1 <- openxlsx::read.xlsx(wb, "records")
  r1$label[1L] <- "EDITED"
  openxlsx::writeData(wb, "records", r1)
  openxlsx::saveWorkbook(wb, xl, overwrite = TRUE)
  msgs <- character()
  r <- withCallingHandlers(tfl_import_spec_xlsx(d, xl, write = TRUE),
                           message = function(m) { msgs <<- c(msgs, conditionMessage(m)); invokeRestart("muffleMessage") })
  expect_identical(r$ignored, "records")
  expect_length(msgs, 1L)
  expect_match(msgs, "the records sheet was changed", fixed = TRUE)
  expect_identical(nrow(r$changes), 0L)
  y <- yaml::read_yaml(file.path(d, "spec", "data.yml"), handlers = .yaml_handlers())
  expect_identical(y$records[[1L]]$label, "Serious events")
  # both sheets edited: a message each
  wb <- openxlsx::loadWorkbook(xl)
  o1 <- openxlsx::read.xlsx(wb, "objects")
  o1$label[1L] <- "EDITED TOO"
  openxlsx::writeData(wb, "objects", o1)
  openxlsx::saveWorkbook(wb, xl, overwrite = TRUE)
  msgs <- character()
  r2 <- withCallingHandlers(tfl_import_spec_xlsx(d, xl, write = FALSE),
                            message = function(m) { msgs <<- c(msgs, conditionMessage(m)); invokeRestart("muffleMessage") })
  expect_setequal(r2$ignored, c("records", "objects"))
  expect_length(msgs, 2L)
})

test_that("the data catalog's groups are listed in _not_in_xlsx", {
  skip_if_not_installed("openxlsx")
  w <- tfl_write_spec_xlsx(rts_flat_study(), withr::local_tempfile(fileext = ".xlsx"))
  expect_false("groups" %in% w$sheets)
  n <- w$not_in_xlsx
  expect_true(any(n$part == "groups"))
  expect_match(n$reason[n$part == "groups"], "no sheet", fixed = TRUE)
  # a study with none says nothing of them
  w2 <- tfl_write_spec_xlsx(rts_study(list("outputs/T-1.yml" = rts_table())), withr::local_tempfile(fileext = ".xlsx"))
  expect_false(any(w2$not_in_xlsx$part == "groups"))
})
