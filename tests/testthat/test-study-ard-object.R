# Only the object named `ard` joins the study ARD (canon 11-29, #1037): a
# report's ARD program names its ARD `ard` and saves that object; several
# ARDs are bound into it; a report's own R code that makes the ARD; a report
# with analyses and no `ard`, a stop that shows the bind form

sa_spec <- function(items = list(list(analysis_id = "A", variables = "SEX"))) {
  base <- list(method = "categorical", population_id = "SAF", by = "TRTA")
  sp <- exact_spec(utils::modifyList(base, items[[1L]]))
  for (it in items[-1L]) {
    sp$analyses <- rbind(sp$analyses, exact_spec(utils::modifyList(base, it))$analyses)
  }
  sp
}

# One report's ARD program as a study runs it (programs/ard/<id>.R): the
# study's helpers and setup, then the program, in the study folder; its rows
# of the study ARD back
sa_run_report <- function(sp, dir) {
  code <- tfl_ard_code(sp, output_id = "T", part = "body", save = TRUE, dir = dir)
  e <- new.env(parent = globalenv())
  eval(parse(text = tfl_helpers_code()), envir = e)
  withr::with_dir(dir, {
    withr::with_package("cards", withr::with_package("dplyr", {
      capture.output({
        eval(parse(text = tfl_ard_code(sp, part = "setup")), envir = e)
        eval(parse(text = code), envir = e)
      })
    }, quietly = TRUE), quietly = TRUE)
    list(code = code, ard = e$ard, study = readRDS(file.path("output", "ard", "ard.rds")))
  })
}

test_that("one ARD: the program names it `ard` and saves that object", {
  skip_if_not_installed("cards")
  adam <- exact_data()
  dir <- exact_dir(adam)
  on.exit(unlink(dir, recursive = TRUE))
  sp <- sa_spec()
  # (no save: the program leaves `ard`)
  expect_true("ard <- .ard_a" %in% tfl_ard_code(sp, output_id = "T", save = FALSE))
  r <- sa_run_report(sp, dir)
  expect_true("ard <- .ard_a" %in% r$code)
  expect_match(r$code[max(which(nzchar(r$code)))], "^save_ard\\(ard, report_id, definition = ")
  # the study ARD holds the object `ard`, tagged with output_id and analysis_id
  expect_identical(as.data.frame(r$study), as.data.frame(r$ard))
  expect_identical(unique(r$study$output_id), "T")
  expect_identical(unique(r$study$analysis_id), "A")
})

test_that("two ARDs: bound into `ard`, the one object saved, each analysis_id kept", {
  skip_if_not_installed("cards")
  adam <- exact_data()
  dir <- exact_dir(adam)
  on.exit(unlink(dir, recursive = TRUE))
  sp <- sa_spec(list(list(analysis_id = "A", variables = "SEX"),
                     list(analysis_id = "B", variables = "RACE")))
  r <- sa_run_report(sp, dir)
  expect_true("ard <- bind_items(.ard_a, .ard_b)" %in% r$code)
  expect_identical(sum(grepl("save_ard(", r$code, fixed = TRUE)), 1L)
  expect_setequal(unique(r$study$analysis_id), c("A", "B"))
  expect_identical(nrow(r$study), nrow(r$ard))
  # (the study's program: each report's `ard` into the list, then one)
  t2 <- sp$analyses
  t2$output_id <- "T2"
  sp$analyses <- rbind(sp$analyses, t2)
  code <- tfl_ard_code(sp, save = FALSE)
  expect_identical(sum(code == "ards[[report_id]] <- ard"), 2L)
  expect_identical(code[max(which(nzchar(code)))], "ard <- bind_items(ards)")
  ard <- suppressMessages(tfl_build_ard(sp, dir = dir, save = TRUE))
  saved <- readRDS(file.path(dir, "output", "ard", "ard.rds"))
  expect_identical(as.data.frame(saved), as.data.frame(ard))
  expect_setequal(unique(paste(saved$output_id, saved$analysis_id)),
                  c("T A", "T B", "T2 A", "T2 B"))
})

test_that("a report's own R code makes its ARD; a model beside it stays out of `ard`", {
  skip_if_not_installed("cards")
  adam <- exact_data()
  dir <- exact_dir(adam)
  on.exit(unlink(dir, recursive = TRUE))
  sp <- sa_spec(list(list(analysis_id = "OWN", method = "custom", by = NA_character_,
                          code = "cards::ard_summary(data, by = TRTA, variables = AGE)"),
                     list(analysis_id = "FIT", method = "stats::lm", by = NA_character_,
                          args = "AGE ~ SEX")))
  sp$analyses$type <- c(NA, "model")
  r <- sa_run_report(sp, dir)
  expect_true("ard <- .ard_own" %in% r$code)
  expect_identical(unique(r$study$analysis_id), "OWN")
  expect_true(all(c("AGE") %in% r$study$variable))
  # (its item named `ard` by the report: that object is the report's ARD, written once)
  sp1 <- sa_spec(list(list(analysis_id = "OWN", method = "custom", by = NA_character_,
                           code = "cards::ard_summary(data, variables = AGE)")))
  sp1$analyses$name <- "ard"
  code <- tfl_ard_code(sp1, output_id = "T", save = FALSE)
  expect_false("ard <- ard" %in% code)
  expect_true(any(grepl("^ard <- ", code)))
  ard <- suppressMessages(tfl_build_ard(sp1, dir = dir, output_id = "T", save = FALSE))
  expect_identical(unique(ard$analysis_id), "OWN")
})

test_that("analyses and no `ard`: a classed stop that shows the bind form", {
  sp <- sa_spec(list(list(analysis_id = "FIT", method = "stats::lm", by = NA_character_,
                          args = "AGE ~ SEX")))
  sp$analyses$type <- "model"
  e <- tryCatch(tfl_ard_code(sp, output_id = "T", save = FALSE), error = function(e) e)
  expect_s3_class(e, "tflspec_no_report_ard")
  expect_identical(e$output_id, "T")
  expect_identical(e$analyses, "FIT")
  expect_match(conditionMessage(e), "T: the report has no object named `ard`", fixed = TRUE)
  expect_match(conditionMessage(e), "(its analyses FIT make no ARD)", fixed = TRUE)
  expect_match(conditionMessage(e),
               "`ard <- bind_rows(ard_1, ard_2) |> tidy_ard_column_order()`", fixed = TRUE)
  # (the saved program and the study's program alike)
  expect_error(tfl_ard_code(sp, output_id = "T", part = "body", save = TRUE),
               class = "tflspec_no_report_ard")
  expect_error(tfl_ard_code(sp, save = FALSE), class = "tflspec_no_report_ard")
})
