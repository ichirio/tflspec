# A report names several templates (canon 12-08: `template: name:` a list
# of definitions of one series whose steps do not overlap, the rule of
# several `extends:`): the reader keeps them as one name,
# "<series>/<a>+<b>", folded as a definition that extends them and writes
# nothing of its own; the file and the sheets give the list back.

test_that("a report's several templates: read as one name, written as the list", {
  f <- withr::local_tempfile(fileext = ".yml")
  writeLines(c("id: T-1", "kind: table", "template:",
               "  name: [tflspec_v1/standard_letter, tflspec_v1/standard_table_style]"), f)
  o <- tfl_read_output(f)
  expect_identical(o$template$name, "tflspec_v1/standard_letter+standard_table_style")
  tfl_write_output(o, f)
  y <- yaml::read_yaml(f)
  expect_identical(unlist(y$template$name), c("tflspec_v1/standard_letter", "tflspec_v1/standard_table_style"))
  expect_identical(tfl_read_output(f)$template$name, o$template$name)
  # (one name stays one name)
  expect_identical(tflspec:::.tpl_name_in("tflspec_v1/tflspec_summary"), "tflspec_v1/tflspec_summary")
  expect_identical(tflspec:::.tpl_name_out("tflspec_v1/tflspec_summary"), "tflspec_v1/tflspec_summary")
})

test_that("several templates: the chain of each in the order written; a style when each is", {
  d <- tflspec:::.tpl_def("tflspec_v1/standard_letter+standard_table_style")
  expect_identical(attr(d, "chain"),
                   c("standard_letter", "standard_table_style", "standard_letter+standard_table_style"))
  expect_identical(attr(d, "style"), "standard_letter+standard_table_style")
  expect_true(tflspec:::.tpl_is_style_name("tflspec_v1/standard_letter+standard_table_style"))
  expect_true(tflspec:::.tpl_is_style_name(list("tflspec_v1/standard_letter",
                                                "tflspec_v1/standard_table_style")))
  # its page is standard_letter's, its cards standard_table_style's
  expect_identical(d$page$rtf_page$paper_size, "letter")
  expect_identical(vapply(d$content, function(x) x$id, ""),
                   vapply(tflspec:::.tpl_def("tflspec_v1/standard_table_style")$content,
                          function(x) x$id, ""))
})

test_that("SR0058: several templates whose steps overlap, of two series, or written twice stop", {
  expect_error(tflspec:::.tpl_def("tflspec_v1/standard_letter+small_letter"),
               "the report names standard_letter and small_letter, and both set the page step")
  expect_error(tflspec:::.tpl_name_in(c("tflspec_v1/standard_letter", "other_v1/standard_table_style")),
               "lists definitions of one series")
  expect_error(tflspec:::.tpl_name_in(c("tflspec_v1/standard_letter", "tflspec_v1/standard_letter")),
               "each <series>/<definition> once")
  expect_error(tflspec:::.tpl_def("tflspec_v1/standard_letter+no_such"), "no_such")
})

test_that("the sheets' template cell: several names by ' | '", {
  expect_identical(tflspec:::.tpl_sheet_name_in("tflspec_v1/standard_letter | tflspec_v1/standard_table_style", "T-1"),
                   "tflspec_v1/standard_letter+standard_table_style")
  expect_identical(tflspec:::.tpl_sheet_name_in("tflspec_v1/tflspec_summary", "T-1"), "tflspec_v1/tflspec_summary")
  expect_null(tflspec:::.tpl_sheet_name_in(NA_character_, "T-1"))
  expect_null(tflspec:::.tpl_sheet_name_in(" ", "T-1"))
})

test_that("a report on [standard_letter, standard_table_style]: a definition's code and RTF", {
  skip_on_cran()
  skip_if_not_installed("haven")
  root <- withr::local_tempdir("several")
  d <- as_study(root)
  unlink(list.files(file.path(d, "spec", "outputs"), full.names = TRUE))
  # (the same two as one definition of the study's copy of the series)
  writeLines(c("name: letter_table", "label: Letter table", "extends: [standard_letter, standard_table_style]"),
             file.path(tflspec:::.study_series_root(d), "tflspec_v1", "templates", "letter_table.yml"))
  body <- c("label: Demographics", "kind: table",
            "analysis:", "  - id: AGE", "    method: continuous", "    data: adsl_sub",
            "    by: [TRT01A]", "    variables: [AGE]", "    statistics: [N, mean, sd]",
            "data:", "  - id: adsl_sub", "    from: ADSL", "    population: SAF",
            "content:", "  - table_plan: {cols: TRT01A, rows: {group: variable}}",
            "  - plan_cells: {continuous: {\"n\": \"{N}\", Mean (SD): \"{mean} ({sd})\"}}")
  tpl <- c(one = "  name: tflspec_v1/letter_table",
           two = "  name: [tflspec_v1/standard_letter, tflspec_v1/standard_table_style]")
  for (k in names(tpl)) {
    writeLines(c(paste0("id: X-", k), "template:", tpl[[k]], body),
               file.path(d, "spec", "outputs", paste0("X-", k, ".yml")))
  }
  st <- tfl_read_study_spec(d)
  outs <- tfl_read_outputs(d)
  expect_identical(outs[["X-two"]]$template$name, "tflspec_v1/standard_letter+standard_table_style")
  code <- function(k) {
    o <- outs[[paste0("X-", k)]]
    r <- suppressMessages(tfl_resolve_output(o, st))
    x <- list(content = suppressMessages(tfl_content_code(r, study = st)),
              ard = suppressMessages(tfl_ard_code(st, output_id = o$id, save = FALSE)))
    lapply(x, function(v) unname(unlist(strsplit(gsub(paste0("X-", k), "@", v, fixed = TRUE), "\n",
                                                 fixed = TRUE))))
  }
  a <- code("one")
  b <- code("two")
  expect_identical(b$ard, a$ard)
  # (the cards' source in the comments: the style's name, or the study default)
  strip <- function(x) gsub("# \\((study style: [^)]*|study default)\\)", "", x)
  expect_identical(strip(b$content), strip(a$content))
  skip_if_not_installed("rtfreporter")
  ard <- suppressMessages(tfl_build_ard(st, dir = d, save = FALSE))
  rtf <- function(k) {
    id <- paste0("X-", k)
    o <- tfl_resolve_output(outs[[id]], st)
    plan <- suppressMessages(tfl_content_run(o, ard[ard$output_id == id, ]))
    out <- file.path(root, paste0(id, ".rtf"))
    # (the small ARD has no header count: that one warning is the same for both forms)
    withCallingHandlers(suppressMessages(rtfreporter::generate_rtfreport(tfl_report(o, content = plan, study = st),
                                                                         out, overwrite = TRUE)),
                        warning = function(w) if (grepl("could not be read from the ARD", conditionMessage(w),
                                                        fixed = TRUE)) invokeRestart("muffleWarning"))
    txt <- gsub(id, "@", readLines(out, warn = FALSE), fixed = TRUE)
    gsub("Generated on: [^}\\]*|\\(creatim|revtim)[^}]*", "", txt)
  }
  expect_identical(rtf("two"), rtf("one"))
})
