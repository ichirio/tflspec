# Moved out of tests/testthat/test-tpl-pk.R (attic).

test_that("pk_conc expands to a listing with its summary laid under it", {
  x <- tfl_template_expand("pk_conc", list(population = "PK", blq = "BLQFL == \"Y\"",
                                           split_at = "4 hr"))
  fns <- vapply(x$content, `[[`, "", "fn")
  expect_identical(fns[1:3], c("table_plan", "plan_cells", tflspec:::.spec_part$fn))
  expect_true(all(c("plan_blanks", "plan_col_header", "plan_paginate_rows",
                    "plan_paginate_cols") %in% fns))
  expect_identical(x$data, list(source = "dataset", data = "adpc_sub"))
  part <- x$content[[3L]]$args
  expect_identical(part$data$source, "ard")
  expect_identical(vapply(part$content, `[[`, "", "fn"), c("normalize_ard", "table_plan", "plan_cells"))
  # the listing's records: the time points in order, a BLQ sample missing
  ad <- x$ard$analysis_data
  expect_identical(vapply(ad, `[[`, "", "id"), c("adsl_sub", "adpc_sub", "adpc_summ"))
  expect_match(unclass(ad[[2L]]$derive), "ATPT = reorder_by(ATPT, ATPTN)", fixed = TRUE)
  expect_match(unclass(ad[[2L]]$derive), "AVAL = ifelse((BLQFL == \"Y\") %in% TRUE, -Inf, AVAL)", fixed = TRUE)
  expect_match(unclass(ad[[3L]]$where), "!is.na(AVAL)", fixed = TRUE)
  expect_identical(x$ard$analyses[[1L]]$by, c("PARAM", "TRT01A", "ATPT"))
  # the page name: the groups' values, a line each
  pr <- Filter(function(it) identical(it$fn, "plan_paginate_rows"), x$content)[[1L]]
  expect_identical(pr$args$heading, "{PARAM}\n{TRT01A}")
})

test_that("pk_conc builds through the study's program to an RTF, a page an arm", {
  skip_on_cran()
  skip_if_not_installed("haven")
  skip_if_not_installed("cards")
  skip_if_not_installed("rtfreporter")
  skip_if_not(exists(tflspec:::.spec_part$fn, envir = asNamespace("rtfreporter")),
              "rtfreporter without the parts verb")
  s <- pk_study(withr::local_tempdir())
  r <- pk_report(s$dir, list(population = "SAF", blq = "BLQFL == \"Y\"", split_at = "4 hr"))
  pg <- suppressMessages(rtfreporter::plan_apply(r$plan, "pages"))
  # two arms x two column blocks
  expect_length(pg, 4L)
  # the blank row between the listing and the summary: the table's, not
  # the study's plan_blanks() between groups
  bl <- Filter(function(it) identical(it$fn, "plan_blanks"), r$ro$content)
  expect_identical(bl[[length(bl)]]$args$where, "between_parts")
  # the program: the summary's plan from the ARD, laid under the listing's
  # from the records (the items, not one template call)
  code <- tfl_content_code(r$ro)
  expect_true(any(grepl("^summary <- ard \\|>", code)))
  expect_true(any(grepl("plan_append(part = summary, name = \"summary\")", code, fixed = TRUE)))
  expect_false(any(grepl("tfl_tpl(", code, fixed = TRUE)))
  f <- suppressMessages(tfl_run_output("T-PK", dir = s$dir))
  f <- file.path(s$dir, "output", "tfl", "T-PK.rtf")
  expect_true(file.exists(f))
  rtf <- paste(readLines(f, warn = FALSE), collapse = "\n")
  expect_match(rtf, "Summary Statistics", fixed = TRUE)
  expect_match(rtf, "Drug X (ng/mL)", fixed = TRUE)
})

test_that("pk_conc: a where with | keeps its brackets in the summary's records", {
  w <- "ATPT == \"24 hr\" | ATPT == \"8 hr\""
  x <- tfl_template_expand("pk_conc", list(population = "PK", where = w))
  ad <- x$ard$analysis_data
  # the listing's records: the condition alone; the summary's: bracketed
  expect_identical(as.character(ad[[2L]]$where), w)
  expect_identical(as.character(ad[[3L]]$where), paste0("(", w, ") & !is.na(AVAL)"))
  pc <- pk_adpc(adsl)
  k <- pc[eval(parse(text = ad[[3L]]$where), pc), ]
  expect_true(all(k$ATPT %in% c("24 hr", "8 hr")))
  expect_false(anyNA(k$AVAL))
  y <- tfl_template_expand("pk_conc", list(population = "PK", where = "BLQFL == \"N\""))
  expect_identical(as.character(y$ard$analysis_data[[3L]]$where), "BLQFL == \"N\" & !is.na(AVAL)")
})
