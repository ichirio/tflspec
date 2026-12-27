# A stop on an old word of a file carries the word, what to write instead (or that it is to be taken out)
# and, for a key that stands under another, that one: a program shows the person where to look from the
# fields, not from the message's text.

old_word <- function(expr) tryCatch({ force(expr); NULL }, tflspec_old_word = function(e) e)

test_that("a figure style's `colors:` stops with its fields", {
  e <- old_word(tflspec:::.fig_style_study(list(colors = list(list(palette = "p", colour = "red")))))
  expect_s3_class(e, "tflspec_old_word")
  expect_identical(c(e$key, e$write, e$under), c("colors", "colours", "figure_style"))
  expect_false(e$take_out)
  expect_match(conditionMessage(e), "old name of the colour table", fixed = TRUE)
})

resolve_report <- function(name, args, kind = "table") {
  f <- withr::local_tempfile(fileext = ".yml", .local_envir = parent.frame())
  writeLines(c("id: R-1", paste0("kind: ", kind), "label: A report", "template:",
               paste0("  name: ", name), paste0("  ", args)), f)
  tfl_template_resolve(tflspec:::.series_read_yaml(f), study = list(settings = list()))
}

test_that("a renamed argument stops with the word to write; a taken away one with `take_out`", {
  e <- old_word(resolve_report("tflspec_v1/t_survival", c("param: PFS", "by: TRT01P", "population: ITT", "stats: [median]")))
  expect_identical(c(e$key, e$write), c("stats", "rows"))
  expect_false(e$take_out)
  cols <- "columns: [{vars: [USUBJID], label: Subject, width: 12}]"
  e <- old_word(resolve_report("tflspec_v1/l_records", c("from: ADAE", cols, "formats: {mean: 2}"), kind = "listing"))
  expect_identical(e$key, "formats")
  expect_true(e$take_out)
  expect_true(is.na(e$write))
})
