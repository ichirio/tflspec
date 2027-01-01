# The data check counts the columns a data row's own R makes (tflplanner
# 4-2-2-2): the steps of a `then:` are read; mutate() names count, a step that
# cannot be read leaves the analysis out; and T01 says nothing of a row key
# that a template's own text names (SR1510)

test_that("4-2-2-2: .then_made reads the steps of a then", {
  r <- .then_made("dplyr::mutate(tfl_status = factor(CNSR), n2 = 1) |> dplyr::filter(n2 == 1)")
  expect_false(r$unknown)
  expect_setequal(r$made, c("tfl_status", "n2"))
  expect_equal(.then_made("dplyr::arrange(USUBJID) |> dplyr::distinct()"),
               list(made = character(), unknown = FALSE))
  expect_equal(.then_made(NA), list(made = character(), unknown = FALSE))
  # (the series' helpers that add no column are steps that keep them)
  r2 <- .then_made("tfl_check_ref(\"TRT01A\", \"Drug X\", arg = \"ref_group\") |> dplyr::mutate(TRT01A = 1)")
  expect_equal(r2, list(made = "TRT01A", unknown = FALSE))
  expect_false(.then_made("one_record_each(\"PARAMCD\") |> range_levels(c(\"BNRIND\"))")$unknown)
  # a helper function, a step that takes columns away, a block, text that is no R
  for (txt in c("tte_time(\"months\") |> dplyr::mutate(a = 1)", "dplyr::select(USUBJID)",
                "dplyr::rename(b = a)", "dplyr::transmute(b = a)",
                "dplyr::left_join(other, by = \"USUBJID\")", "{ x <- 1; x }", "dplyr::mutate(a = ")) {
    expect_true(.then_made(txt)$unknown, info = txt)
  }
})

rdc_source <- function(then) {
  d <- ep_study(tempfile())
  sh <- suppressWarnings(tfl_sheets_from_yaml(d, templates = "expand"))
  x <- .review_ard_sheets(sh$ard)
  x$analysis_data$then[x$analysis_data$output_id == "X-t_survival" &
                         x$analysis_data$data_id == "adtte_sub"] <- then
  a <- .review_flat(.items_by_row(x))
  i <- which(a$output_id == "X-t_survival" & a$analysis_id == "STATUS")
  .review_source(x, a, i)
}

test_that("4-2-2-2: the columns a data row's then makes are the analysis' own; an unknown step leaves it out", {
  s <- rdc_source("dplyr::mutate(tfl_status = factor(CNSR)) |> dplyr::filter(CNSR >= 0)")
  expect_true("tfl_status" %in% s$extra)
  expect_false("NOPE" %in% s$extra)
  # (the template's own: a helper function makes the columns)
  expect_null(rdc_source("tte_time(\"months\") |> dplyr::mutate(tfl_status = 1)"))
  expect_null(rdc_source("dplyr::select(USUBJID)"))
})

test_that("SR1510: T01 says nothing of a row key the template's own text names", {
  d <- ep_study(tempfile())
  sh <- suppressWarnings(tfl_sheets_from_yaml(d, templates = "expand"))
  r <- tfl_review_spec(sh$table, sh$ard, sh$listing, rules = "T01")
  expect_equal(nrow(r), 0L, info = paste(r$output_id, r$message, collapse = "\n"))
  # a name only the report's own value holds is still reported (and every
  # row without the table of templates)
  sh$table[["_templates"]] <- NULL
  r2 <- tfl_review_spec(sh$table, sh$ard, sh$listing, rules = "T01")
  expect_true(any(r2$output_id %in% c("X-t_listing_summary", "X-t_pk_conc")))
})

test_that("4-2-2-2: a helper that says adds-no-column beside its definition is a step that keeps the columns", {
  h <- .helpers_add_no_column()
  expect_true(all(c("tfl_check_ref", "drop_no_group", "one_record_each", "range_levels") %in% h))
  expect_false(any(c("tte_time", "lab_grade_shift") %in% h))
  # (one that does not say it is a step the review cannot read)
  expect_true(.then_made("tte_time(\"months\")")$unknown)
})

test_that("SR1511: a study's own methods file made before makes still gets the shipped one for a method it has as shipped", {
  m <- tfl_ard_methods()
  old <- m[setdiff(names(m), "makes")]
  expect_equal(.method_makes(old, "km"), "probs=prob | times=time")
  # (a method the study changed -- another call -- has none of its own)
  old$call[old$method == "km"] <- "mypkg::my_km"
  expect_equal(.method_makes(old, "km"), "")
  expect_equal(.method_makes(m, "continuous"), "")
})

test_that("SR1511: the review with a study's own methods file made before makes has no prob or time warning", {
  d <- ep_study(tempfile())
  sh <- suppressWarnings(tfl_sheets_from_yaml(d, templates = "expand"))
  m <- tfl_ard_methods()
  old <- m[setdiff(names(m), "makes")]
  withr::local_options(tflspec.ard_methods = old)
  r <- tfl_review_spec(sh$table, sh$ard, sh$listing, rules = c("T02", "T04"))
  expect_equal(nrow(r), 0L, info = paste(r$output_id, r$message, collapse = "\n"))
})
