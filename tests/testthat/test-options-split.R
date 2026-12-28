# The options split (PR-3a package 4, plan 21.12): the look options (the font
# and size) are the series style's `page: rtf_style:`, the other options are
# options.yml's `options:`, and defaults.yml's `options:` is an old form that
# names both places.  Fictional data only.

os_dir <- function(defaults = character(), options = character()) {
  d <- withr::local_tempdir(.local_envir = parent.frame())
  dir.create(file.path(d, "spec"))
  writeLines(c("spec_version: 3", "study_id: STUDY-OS"), file.path(d, "study.yml"))
  if (length(defaults)) writeLines(defaults, file.path(d, "spec", "defaults.yml"))
  if (length(options)) writeLines(options, file.path(d, "spec", "options.yml"))
  d
}

test_that("the look options are one closed list: the page's font and size, as the setup writes them", {
  expect_identical(names(tflspec:::.look_options), unname(tflspec:::.page_options))
  expect_setequal(names(tflspec:::.look_options),
                  c("rtfreporter.font", "rtfreporter.font_lang", "rtfreporter.font_size_half_points"))
})

test_that("defaults.yml `options:` stops, naming each key's new place", {
  d <- os_dir(c("options:", "  rtfreporter.font_size_half_points: 16", "  rtfreporter.font: Arial",
                "  rtfreporter.png_device: ragg", "  cards.round_type: round-to-even"))
  copy_series_templates(d, series = "tflspec_v1")
  e <- tryCatch(tfl_read_study_spec(d), tflspec_spec_keys = function(e) e)
  expect_s3_class(e, "tflspec_spec_keys")
  expect_identical(e$keys, "options")
  expect_identical(e$problems$form, "defaults_options")
  msg <- conditionMessage(e)
  # the look keys: the style's page; the rounding: options.yml `rounding:`; the rest: options.yml `options:`
  expect_match(msg, "page:\n        rtf_style: {font_size_half_points: 16, font: Arial}", fixed = TRUE)
  expect_match(msg, "spec/options.yml:\n      rounding: r\n      options:\n        rtfreporter.png_device: ragg",
               fixed = TRUE)
  expect_match(msg, "the series style's", fixed = TRUE)
  # the old forms' list says it too
  expect_true("defaults_options" %in% tflspec:::.old_forms()$id)
  # a font_lang is the page's rtf_document
  d2 <- os_dir(c("options:", "  rtfreporter.font_lang: {east_asian: ja}"))
  copy_series_templates(d2, series = "tflspec_v1")
  e2 <- tryCatch(tfl_read_study_spec(d2), tflspec_spec_keys = function(e) e)
  expect_match(conditionMessage(e2), "rtf_document: {font_lang: {east_asian: ja}}", fixed = TRUE)
})

test_that("options.yml `options:` is read; the setup writes it, after the font and size", {
  d <- os_dir(options = c("rounding: sas", "options:", "  rtfreporter.png_device: ragg",
                          "  rtfreporter.ard_pipe: '|>'"))
  copy_series_templates(d, series = "tflspec_v1")
  st <- tfl_read_study_spec(d)
  expect_identical(st$options$options, list(rtfreporter.png_device = "ragg", rtfreporter.ard_pipe = "|>"))
  code <- tflspec:::.study_setup_code(st)
  expect_match(paste(code, collapse = "\n"), "rtfreporter.png_device = \"ragg\"", fixed = TRUE)
  # the writer keeps them, in the file's order: rounding, tokens, options
  f <- tempfile(fileext = ".yml")
  on.exit(unlink(f), add = TRUE)
  tfl_write_study_part(st, "options", f)
  expect_identical(names(yaml::read_yaml(f)), c("spec_version", "rounding", "options"))
  expect_identical(yaml::read_yaml(f)$options$rtfreporter.png_device, "ragg")
  # no file, none
  expect_identical(tfl_read_study_spec(os_dir())$options$options, list())
})

test_that("SR0361 options.yml `options:` stops on a look option, a rounding option and another package's option", {
  one <- function(k) {
    d <- os_dir(options = c("options:", paste0("  ", k, ": 1")))
    tryCatch(tfl_read_study_spec(d), tflspec_spec_keys = function(e) e)
  }
  e <- one("rtfreporter.font_size_half_points")
  expect_s3_class(e, "tflspec_spec_keys")
  expect_identical(e$keys, "options: rtfreporter.font_size_half_points")
  expect_match(conditionMessage(e), "a look option: the series style's", fixed = TRUE)
  expect_match(conditionMessage(e), "rtf_style: font_size_half_points", fixed = TRUE)
  expect_identical(one("rtfreporter.rounding")$problems$form, "options_rounding")
  expect_identical(one("digits")$problems$form, "options_name")
  # the option is not a map
  d <- os_dir(options = "options: [a, b]")
  expect_match(conditionMessage(tryCatch(tfl_read_study_spec(d), tflspec_spec_keys = function(e) e)),
               "is a map of rtfreporter's and tflspec's options", fixed = TRUE)
})

test_that("SR0693 the look options come from the style's page: font and size in the setup", {
  d <- os_dir(options = c("options:", "  rtfreporter.png_device: ragg"))
  copy_series_templates(d, series = "tflspec_v1")
  # (the style's page: the study's copy of the series, canon 12-01 :515)
  f <- file.path(tflspec:::.study_series_root(d), "tflspec_v1", "templates", "page_standard.yml")
  pg <- tflspec:::.series_read_yaml(f)$page
  pg$rtf_style <- list(font = "Arial", font_size_half_points = 16L)
  pg$rtf_document <- list(font_lang = list(east_asian = "ja"))
  set_series_page(d, pg)
  st <- tfl_read_study_spec(d)
  code <- paste(tflspec:::.study_setup_code(st), collapse = "\n")
  expect_match(code, "rtfreporter.font = \"Arial\"", fixed = TRUE)
  expect_match(code, "rtfreporter.font_size_half_points = 16", fixed = TRUE)
  expect_match(code, "rtfreporter.font_lang = c(east_asian = \"ja\")", fixed = TRUE)
  # (the order: the look first, then options.yml's options)
  expect_lt(regexpr("rtfreporter.font =", code, fixed = TRUE), regexpr("rtfreporter.png_device", code, fixed = TRUE))
})

# ---- the figure style (plan 21.11) -------------------------------------------

test_that("SR0726 a series figure template reads its chain's figure_style:", {
  root <- withr::local_tempdir()
  src <- system.file("series", "tflspec_v1", package = "tflspec")
  file.copy(src, root, recursive = TRUE)
  writeLines(c("name: km_big", "extends: f_km_fn", "figure_style:", "  settings:",
               "    - {key: base_size, value: \"14\", note: \"\"}"),
             file.path(root, "tflspec_v1", "templates", "km_big.yml"))
  writeLines(c("name: km_cards", "extends: f_km", "figure_style:", "  settings:",
               "    - {key: base_size, value: \"14\", note: \"\"}"),
             file.path(root, "tflspec_v1", "templates", "km_cards.yml"))
  writeLines(c("name: km_red", "extends: f_km_fn", "figure_style:", "  colours:",
               "    - {palette: treatment, colour: red}"),
             file.path(root, "tflspec_v1", "templates", "km_red.yml"))
  withr::local_options(tflspec.series_dir = normalizePath(root, winslash = "/"))
  rep <- function(nm) {
    f <- tempfile(fileext = ".yml")
    on.exit(unlink(f), add = TRUE)
    writeLines(c("id: F-1", "kind: figure", "label: KM", "template:", paste0("  name: tflspec_v1/", nm),
                 "  population: FAS", "  param: OS", "  by: TRT01A"), f)
    tflspec:::.series_read_yaml(f)
  }
  o <- tfl_template_resolve(rep("km_big"), study = list(settings = list()))
  fs <- attr(o, "figure_style")
  # (SR0726: only what differs from tflspec's own: the one row the template writes)
  expect_identical(names(fs), "settings")
  expect_identical(fs$settings$key, "base_size")
  expect_identical(fs$settings$value, "14")
  expect_identical(nrow(fs$settings), 1L)
  # the program sets it for the content call
  code <- tfl_content_code(o)
  expect_true(any(code == "tfl_settings$value[tfl_settings$key %in% \"base_size\" & is.na(tfl_settings$type)] <- \"14\""))
  expect_false(any(grepl("data.frame(", code, fixed = TRUE)))
  expect_false(any(grepl("options(tflspec.fig_style", code, fixed = TRUE)))
  # the lines work in a program: after the setup, the figure function reads 14 (it read 10: the program's
  # option was not what it reads), the other rows are the standard's
  env <- new.env(parent = globalenv())
  eval(parse(text = tfl_fig_setup_code()), env)
  expect_identical(env$pp_default_options("km")$base_size, "10")
  eval(parse(text = grep("^tfl_settings", code, value = TRUE)), env)
  expect_identical(env$pp_default_options("km")$base_size, "14")
  expect_identical(env$tfl_num("censor_size", "km"), 3)
  # the same for a card figure's program, one line too
  cards <- tfl_template_resolve(rep("km_cards"), study = list(settings = list()))
  ccode <- tfl_content_code(cards)
  expect_identical(sum(grepl("^tfl_settings", ccode)), 1L)
  expect_false(any(grepl("data.frame(", ccode, fixed = TRUE)))
  # a colours table that differs stays whole (a palette is read by its name)
  o2 <- tfl_template_resolve(rep("km_red"), study = list(settings = list()))
  c2 <- tfl_content_code(o2)
  expect_true(any(grepl("^tfl_palettes <- list[(]", c2)))
  expect_false(any(grepl("^tfl_settings", c2)))
  # the packaged one holds tflspec's own catalog: none differs
  expect_null(attr(tfl_template_resolve(rep("f_km_fn"), study = list(settings = list())), "figure_style"))
})
