# spec: SR0685 (3-3-4, the table "page_standard": the footer's last line),
# SR0697 (3-4-4) and SR0698 (3-4-5, page_small: the same lines) -- the
# footer's last line names the program that ran by its absolute path,
# {PROGRAM_FULL}, then the date and time (tflspec#1300).

pf_line <- "{PROGRAM_FULL}       Generated on: {DATETIME}"

pf_last <- function(dir, nm) {
  y <- yaml::read_yaml(file.path(dir, "templates", paste0(nm, ".yml")))
  y$page$footer$last
}

test_that("page_standard and page_small end the footer with {PROGRAM_FULL} and the date and time", {
  inst <- system.file("series", "tflspec_v1", package = "tflspec")
  ext <- system.file("extdata", "spec-yaml", "series", "tflspec_v1", package = "tflspec")
  for (dir in c(inst, ext)) for (nm in c("page_standard", "page_small")) {
    # (page_standard's last footer lines: the program and time, then the book page's slot, tflspec#1369)
    expect_identical(pf_last(dir, nm), c(list(list(left = pf_line)), if (nm == "page_standard") list(list(center = "{BOOK_PAGE}"))),
                     label = paste(dir, nm))
  }
})

test_that("the line prints the program's absolute path, then the date", {
  skip_if_not_installed("rtfreporter")
  d <- tempfile("pfull")
  dir.create(d)
  on.exit(unlink(d, recursive = TRUE), add = TRUE)
  old <- setwd(d)
  on.exit(setwd(old), add = TRUE)
  out <- file.path(d, "t.rtf")
  doc <- rtfreporter::rtf_document(program = "t_pfull.R") |>
    rtfreporter::rtf_section(footer = rtfreporter::rtf_footer(list(c(l = pf_line)))) |>
    rtfreporter::rtf_tables(rtfreporter::rtftable(data.frame(x = "a")))
  suppressMessages(rtfreporter::generate_rtfreport(doc, out, overwrite = TRUE))
  txt <- paste(readLines(out, warn = FALSE), collapse = "\n")
  # the folder the program is in is part of what prints: {PROGRAM} alone
  # would be the name as given
  expect_match(txt, paste0(basename(d), "[\\\\/]+t_pfull\\.R       Generated on: "))
})
