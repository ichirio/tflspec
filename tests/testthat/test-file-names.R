# A report's file name from the study's pattern: {output_id} as ever, the
# parts of its number, the shell's own id; [ ... ] dropped when a field in
# it is empty

test_that("the pattern's fields: the number's parts, the shell's code, [ ] dropped when empty", {
  e <- list(shell_code = "151_t_dem_sub_01")
  p <- "[m{part_no}_]{shell_code}.rtf"
  expect_identical(.file_name_fill(p, "t.15.1.5.1.a", e), "m1_151_t_dem_sub_01.rtf")
  expect_identical(.file_name_fill(p, "t.15.1.5.1.b", e), "m2_151_t_dem_sub_01.rtf")
  expect_identical(.file_name_fill(p, "t.15.1.5.1", e), "151_t_dem_sub_01.rtf")
  expect_identical(.file_name_fill("{type}_{num:2}_{num}.rtf", "t.15.1.5.1.a"), "t_151_15.1.5.1.rtf")
  expect_identical(.file_name_fill("{output_id}.rtf", "T-14-1-1"), "T-14-1-1.rtf")
  # no shell code: its optional part goes, a bare field is empty
  expect_identical(.file_name_fill("{num:2}[_{shell_code}].rtf", "t.15.1.5.1"), "151.rtf")
  # an unknown field stops, with the fields a pattern takes; a field in the other case says the right spelling
  expect_error(.file_name_fill("{nope}.rtf", "t.1.1"), "`{nope}` that is not a field of it. It takes `{output_id}`, `{type}`, `{num}`, `{num:N}`", fixed = TRUE)
  expect_error(.file_name_fill("{OUTPUT_ID}.rtf", "T-14-1-1"), "write `{output_id}`, in lower case", fixed = TRUE)
  expect_error(.file_name_fill("{NUM:2}.rtf", "t.1.1"), "write `{num:2}`", fixed = TRUE)
  expect_null(.file_name_unknown("{output_id}_{num:3}[_{shell_code}].rtf"))
  # a value's odd characters are made file-safe
  expect_identical(.file_name_fill("{shell_code}.rtf", "t.1.1", list(shell_code = "t dm/1")), "t_dm_1.rtf")
})

test_that("the shell's code: the first cell of its top rows in the form; the study's own form", {
  cells <- data.frame(sheet = "s", row = c(1L, 1L, 2L, 9L), col = c(1L, 2L, 1L, 1L),
                      ref = "", text = c("Table 15.1.5.1", "151_t_dem_sub_01", "t_other_01", "t_late_09"),
                      stringsAsFactors = FALSE)
  expect_identical(.shell_code_of(cells), "151_t_dem_sub_01")
  expect_identical(.shell_code_of(cells, "^t_[a-z]+_[0-9]+$"), "t_other_01")
  expect_true(is.na(.shell_code_of(cells[1L, ])))
})

test_that("a report's RTF path: the study's pattern with its TOC entry's code; a part takes its number's", {
  st <- list(study = list(settings = list(file = "[m{part_no}_]{shell_code}.rtf",
                                          output_path = "output/tfl")),
             toc = list(outputs = list(list(id = "t.15.1.5.1", shell_code = "151_t_dem_sub_01"))))
  class(st) <- "tfl_study_spec"
  o <- spec_output("table", "t.15.1.5.1.a")
  expect_identical(.output_rtf_path(o, st), file.path("output/tfl", "m1_151_t_dem_sub_01.rtf"))
  o$id <- "t.15.1.5.1"
  expect_identical(.output_rtf_path(o, st), file.path("output/tfl", "151_t_dem_sub_01.rtf"))
})

test_that("{type} is the report's kind when it is given: the ID is typed as it is", {
  expect_identical(.file_name_fill("{type}_{num}.rtf", "14.1.1", list(kind = "figure")), "f_14.1.1.rtf")
  expect_identical(.file_name_fill("{type}_{num}.rtf", "14.1.1", list(kind = "listing")), "l_14.1.1.rtf")
  expect_identical(.file_name_fill("{type}_{num}.rtf", "14.1.1"), "_14.1.1.rtf")
  # the kind given wins over an ID's letter; none given: the letter, as before
  expect_identical(.file_name_fill("{type}.rtf", "T-14.1.1", list(kind = "figure")), "f.rtf")
  expect_identical(.file_name_fill("{type}.rtf", "T-14.1.1"), "t.rtf")
  # the common case stays byte for byte: T-14-1-1, a table
  for (pat in c("{type}_{num}.rtf", "{output_id}.rtf", "{type}{num:2}[_{shell_code}].rtf")) {
    expect_identical(.file_name_fill(pat, "T-14-1-1", list(kind = "table")),
                     .file_name_fill(pat, "T-14-1-1"))
    expect_identical(.file_name_fill(pat, "F-14-2-1", list(kind = "figure")),
                     .file_name_fill(pat, "F-14-2-1"))
  }
  # the sheet path: .ard_spec_fill_id() with the kind
  expect_identical(.ard_spec_fill_id("{type}_{output_id}.rtf", "9", "listing"), "l_9.rtf")
})

test_that("tfl_check_spec() gives an error row for a pattern with a field it does not take", {
  d <- withr::local_tempdir()
  as_study(d)
  d <- file.path(d, "study")
  sy <- file.path(d, "study.yml")
  l <- readLines(sy)
  l <- l[!grepl("^  file: ", l)]
  writeLines(append(l, "  file: '{OUTPUT_ID}.rtf'", grep("^settings:", l)), sy)
  withr::local_dir(d)
  st <- suppressWarnings(tfl_read_study_spec("."))
  r <- suppressMessages(tfl_check_spec(st))
  hit <- r[r$part == "study" & r$item == "settings: file", , drop = FALSE]
  expect_identical(nrow(hit), 1L)
  expect_identical(hit$level, "error")
  expect_match(hit$message, "write `{output_id}`, in lower case", fixed = TRUE)
})
