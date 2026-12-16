# ae_pt_freq: AEs by preferred term alone, most frequent first, >= x% (#383)

ptf_ard <- function() {
  saf <- adsl[adsl$SAFFL == "Y", ]
  ae <- adae[adae$SAFFL == "Y" & adae$TRTEMFL == "Y", ]
  cards::ard_stack_hierarchical(ae, variables = AEDECOD, by = TRT01A, denominator = saf,
                                id = USUBJID, over_variables = TRUE)
}
ptf_cl <- list(TRT01A = c("Drug X", "Control"))
ptf_fn <- function(x) vapply(x$content, `[[`, "", "fn")
ptf_arg <- function(x, fn, arg) Filter(function(it) identical(it$fn, fn), x$content)[[1L]]$args[[arg]]
# the ARD step that keeps the terms (the plan filters no rows: canon 1.42)
ptf_post <- function(x) {
  p <- x$ard$analyses[[1L]]$post
  if (!is.null(p)) as.character(p)
}

test_that("expanded: one level, sorted by the code list's first group, the ARD's filter as asked", {
  x <- tfl_template_expand("ae_pt_freq", list(population = "SAF"), codelists = ptf_cl)
  expect_identical(ptf_fn(x), c("normalize_ard", "table_plan", "plan_sort", "plan_col_header",
                                "plan_paginate_rows"))
  expect_identical(ptf_arg(x, "plan_sort", "keys"), c(".overall", "-n[Drug X]", "label"))
  expect_identical(x$ard$analyses[[1L]]$variables, "AEDECOD")
  expect_identical(as.character(x$ard$analysis_data[[2L]]$where), "TRTEMFL == \"Y\"")
  # no code list: all the columns' counts
  y <- tfl_template_expand("ae_pt_freq", list(population = "SAF"))
  expect_identical(ptf_arg(y, "plan_sort", "keys"), c(".overall", "-n", "label"))
  expect_null(ptf_post(x))
  # min_pct in any / all / the Total column: a step of the ARD, no plan item; sort_by
  a <- tfl_template_expand("ae_pt_freq", list(population = "SAF", min_pct = 5), codelists = ptf_cl)
  expect_identical(ptf_post(a), "keep_min_pct(5)")
  expect_false("plan_filter" %in% ptf_fn(a))
  b <- tfl_template_expand("ae_pt_freq", list(population = "SAF", min_pct = 10, min_pct_in = "all"))
  expect_identical(ptf_post(b), "keep_min_pct(10, \"all\")")
  expect_false("plan_filter" %in% ptf_fn(b))
  # (ae_pt_freq has no Total column: min_pct_in = "total" stops)
  expect_error(tfl_template_expand("ae_pt_freq", list(population = "SAF", min_pct = 5,
                                                      min_pct_in = "total")),
               "Total column.*\"any\"")
  t <- tfl_template_expand("ae_pt_freq", list(population = "SAF", min_pct_in = "total"))
  expect_identical(ptf_arg(t, "plan_sort", "keys")[2L], "-n[Total]")
  # hierarchical: "total" with the Total column; without it, a stop
  h <- tfl_template_expand("hierarchical", ae_soc_args(population = "SAF", min_pct = 5,
                                             min_pct_in = "total", total = TRUE))
  expect_identical(as.character(h$ard$analyses[[1L]]$post), "keep_min_pct(5, \"total\")")
  expect_error(tfl_template_expand("hierarchical", ae_soc_args(population = "SAF", min_pct = 5,
                                                     min_pct_in = "total")),
               "total = TRUE")
  s <- tfl_template_expand("ae_pt_freq", list(population = "SAF", sort_by = "Control"),
                           codelists = ptf_cl)
  expect_identical(ptf_arg(s, "plan_sort", "keys")[2L], "-n[Control]")
  expect_error(tfl_template_expand("ae_pt_freq", list(population = "SAF", min_pct_in = "some")))
})

test_that("the table: the overall row first, the PTs by Drug X's subjects, the ARD filtered", {
  skip_if_not_installed("cards")
  ard <- ptf_ard()
  tab <- function(p) as.data.frame(suppressMessages(rtfreporter::plan_apply(p, "table")))
  all_pt <- tab(tpl_ae_pt_freq(ard, "SAF", codelists = ptf_cl))
  expect_identical(all_pt$label[1L], "Any TEAE")
  n1 <- as.integer(sub(" .*", "", all_pt[["Drug X"]][-1L]))
  expect_false(is.unsorted(rev(n1)))
  # (the terms kept are the ARD's: the step the template's program writes)
  ard_any <- cards::filter_ard_hierarchical(ard, p >= 0.2)
  ard_all <- cards::filter_ard_hierarchical(ard, all(p >= 0.2))
  any20 <- tab(tpl_ae_pt_freq(ard_any, "SAF", min_pct = 20, codelists = ptf_cl))
  all20 <- tab(tpl_ae_pt_freq(ard_all, "SAF", min_pct = 20, min_pct_in = "all", codelists = ptf_cl))
  expect_lt(nrow(any20), nrow(all_pt))
  expect_lt(nrow(all20), nrow(any20))
  # A (the call) = B (the items as the report's content)
  x <- tfl_template_expand("ae_pt_freq", list(population = "SAF", min_pct = 20), codelists = ptf_cl)
  b <- suppressMessages(spec_content_run(spec_output("table", "T-1", content = x$content), ard_any))
  expect_identical(tab(b), any20)
})
