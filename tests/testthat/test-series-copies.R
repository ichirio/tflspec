# The committed study fixtures hold their own copy of tflspec_v1 (plan 23,
# Q-F): every file of a copy is the installed series' file but the
# definitions the fixture edits (its page in the four page styles, its cards in
# standard_table_style.yml, its own sets) and the study's own definitions, so a
# change to the installed series shows as a drift here.  "The same" is
# tflplanner's tfl_template_status() rule: the same text, line ends aside.

copy_text <- function(f) gsub("\r", "", paste(readLines(f, warn = FALSE, encoding = "UTF-8"), collapse = "\n"))

expect_copy_same <- function(copy, edited, own = character()) {
  inst <- tfl_series_dir("tflspec_v1")
  # (series.yml and the definitions: a copy holds no README)
  rel <- function(d) sort(grep("^(series[.]yml|templates/)", list.files(d, recursive = TRUE), value = TRUE))
  have <- rel(copy)
  want <- rel(inst)
  defs <- function(x) sub("^templates/(.*)[.]yml$", "\\1", x)
  expect_setequal(setdiff(have, want), if (length(own)) paste0("templates/", own, ".yml") else character())
  expect_identical(setdiff(want, have), character(), label = paste(copy, "misses"))
  same <- setdiff(intersect(have, want), paste0("templates/", edited, ".yml"))
  for (f in same) {
    expect_identical(copy_text(file.path(copy, f)), copy_text(file.path(inst, f)),
                     label = paste(basename(dirname(dirname(copy))), f))
  }
  for (f in paste0("templates/", edited, ".yml")) {
    expect_true(f %in% have, label = paste(copy, f))
  }
}

test_that("each committed study's copy of tflspec_v1 is the installed one but its edits", {
  sv <- function(...) file.path(..., "series", "tflspec_v1")
  pf <- test_path("fixtures", "programs-family", "study")
  # (a study's own page edits are in each of the four page styles)
  pages <- c("standard_letter", "small_letter", "standard_a4", "small_a4")
  for (s in c("sample", "sample-company")) {
    expect_copy_same(sv(pf, s, "spec"), c(pages, "standard_table_style"))
  }
  expect_copy_same(sv(test_path("fixtures", "setup-family", "study", "spec")),
                   c(pages, "standard_table_style"), own = "wide")
  expect_copy_same(sv(system.file("extdata", "spec-yaml", package = "tflspec")), "standard_table_style")
  expect_copy_same(sv(test_path("fixtures", "twin")), c(pages, "standard_table_style"))
  expect_copy_same(sv(test_path("fixtures", "ai-init")), c(pages, "standard_table_style"))
})
