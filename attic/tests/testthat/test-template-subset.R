# Moved out of tests/testthat/test-template-subset.R (attic).

test_that("every table and figure template takes subset; a records template where", {
  t <- tfl_templates()
  has <- function(n, p) p %in% names(tflspec:::.tpl_get(n, "test")$params)
  # (km_table and stat_block read the report's own ARD: no data of their own)
  own <- setdiff(t$name[t$package == "tflspec"], c("km_table", "stat_block"))
  expect_true(all(vapply(own, has, NA, p = "subset")))
  expect_true(all(vapply(setdiff(own, c("demog", "stf_t02_demog", "disposition", "summary")), has, NA,
                         p = "where")))
  p <- tflspec:::.tpl_get("hierarchical", "test")$params
  expect_identical(vapply(p[c("population", "subset", "where")], `[[`, "", "group"),
                   c(population = "target", subset = "target", where = "target"))
  expect_identical(p$subset$type, "text")
  # tfl_test_templates(): one without them is said
  tfl_template("tsub_ae", kind = "table", layout = "hierarchical",
               params = list(tfl_param("population", "SAF", study = "output.population")),
               body = function(a, ctx) list(
                 ard = list(analysis_data = list(list(id = "adae_x", from = "ADAE",
                                                      population = a$population)),
                            analyses = list()),
                 data = list(source = "ard"), content = list()))
  on.exit(rm(list = "tsub_ae", envir = tflspec:::.tpl_registry))
  r <- tfl_test_templates("tsub_ae")
  expect_setequal(r$status, c("no subset", "no where (a records template)"))
  tt <- tfl_test_templates(own)
  expect_identical(nrow(tt), 0L)
})

test_that("expanded: subset on the set's ADSL; a records data takes its subjects", {
  x <- tfl_template_expand("hierarchical", ae_soc_args(population = "SAF", subset = "PART == \"Part 1\""))
  d <- x$ard$analysis_data
  expect_identical(as.character(d[[1L]]$where), "PART == \"Part 1\"")
  expect_identical(d[[2L]]$subjects, "adsl_sub")
  # a records data of the set itself: an ADSL data of the set first
  y <- tfl_template_expand("lab_shift", list(population = "SAF", visit = "WEEK 2",
                                             params = "ALT", subset = "PART == \"Part 1\"",
                                             where = "ANL01FL == \"Y\""))
  d <- y$ard$analysis_data
  expect_identical(vapply(d, `[[`, "", "id"), c("adsl_sub", "adlb_sub", "adlb_total", "adlb_den"))
  expect_identical(as.character(d[[1L]]$where), "PART == \"Part 1\"")
  # (its code keeps a subject once: it reads the subset's subjects)
  expect_match(d[[2L]]$code, "dplyr::select(adsl_sub, USUBJID, TRT01A)", fixed = TRUE)
  expect_match(d[[2L]]$code, "& ANL01FL == \"Y\")", fixed = TRUE)
  # (the page N's data set reads the set's records, so the subset's subjects)
  expect_identical(d[[3L]]$from, "ADLB")
  expect_match(d[[3L]]$code, "dplyr::bind_rows(adlb_sub, dplyr::mutate(adlb_sub, BNRIND = \"Total\"))",
               fixed = TRUE)
  expect_identical(d[[4L]]$from, "adlb_sub")
  # every record: a records data of the set takes the subjects
  y <- tfl_template_expand("lab_shift", list(population = "SAF", visit = "WEEK 2",
                                             params = "ALT", subset = "PART == \"Part 1\"",
                                             where = "ANL01FL == \"Y\"", worst = NULL,
                                             header_n = "tested"))
  d <- y$ard$analysis_data
  expect_identical(vapply(d, `[[`, "", "id"), c("adsl_sub", "adlb_sub", "adlb_den"))
  expect_null(d[[2L]]$population)
  expect_identical(d[[2L]]$subjects, "adsl_sub")
  expect_match(as.character(d[[2L]]$where), "& ANL01FL == \"Y\"$")
  # (the page N's data set reads the set's records, so the subset's subjects)
  expect_identical(d[[3L]]$from, "adlb_sub")
  expect_match(d[[3L]]$code, "dplyr::distinct(adlb_sub, USUBJID", fixed = TRUE)
  # an "or" in brackets
  z <- tfl_template_expand("demog", list(population = "SAF", by = "TRT01A", continuous = "AGE",
                                         subset = "PART == \"A\" | AGE > 70"))
  expect_identical(as.character(z$ard$analysis_data[[1L]]$where), "PART == \"A\" | AGE > 70")
  # a figure: the set's semi join keeps them too; none given: one of its own
  f <- tfl_template_expand("km", list(param = "PFS", by = "TRT01A", subset = "PART == \"Part 1\""))
  j <- f$data$steps[[2L]]
  expect_identical(c(j$step, j$dataset, j$where, j$how), c("join", "ADSL", "PART == \"Part 1\"", "semi"))
  # a listing has no analysis set: the records of ADSL's subjects it keeps
  l <- tfl_template_expand("listing", list(data = "ADAE", subset = "PART == \"Part 1\"",
                                           columns = list(list(vars = "USUBJID"))))
  expect_null(l$data$where)
  expect_null(l$data$steps)
  # (a semi join piped onto its records row, spec 9-3)
  expect_match(as.character(l$ard$analysis_data[[1L]]$then),
               "adsl |> dplyr::filter(PART == \"Part 1\") |> dplyr::select(USUBJID)", fixed = TRUE)
})
