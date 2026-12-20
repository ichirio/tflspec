# Moved out of tests/testthat/test-data-section.R (attic).

test_that("no generated program has pop_ objects, intersect() or a semi_join(); local() only around SPEC code of several statements", {
  ds_skip()
  d <- ds_study(withr::local_tempdir())
  tp <- tfl_templates()
  nms <- c("demog", "stf_t02_demog", "summary", "disposition", "hierarchical", "ae_pt_freq",
           "ae_max_grade", "ae_overview", "ae_eair", "lab_shift", "shift", "lab_abnormal",
           "param_change", "ancova", "orr", "listing")
  nms <- intersect(nms, tp$name)
  os <- lapply(nms, ds_output)
  st <- do.call(ds_write, c(list(d), os))
  for (i in seq_along(nms)) {
    code <- ds_code(d, st, os[[i]]$id, tp$kind[tp$name == nms[i]])
    # (the program's own part: the helper block holds set_levels()'s intersect())
    code <- unlist(strsplit(code, "\n", fixed = TRUE))
    code <- code[seq_along(code) >= match("# ---- data ----", code)]
    expect_false(any(grepl("pop_[a-z]", code)), info = nms[i])
    # (A1, the user 2026-11-24: SPEC code runs in its own step; one
    # expression is written as it is, so a local() holds several)
    locals <- list()
    find <- function(e) {
      if (!is.call(e)) return(invisible())
      if (identical(e[[1L]], as.name("local"))) locals[[length(locals) + 1L]] <<- e[[2L]]
      a <- as.list(e)[-1L]
      for (k in seq_along(a)) if (is.call(a[[k]])) find(a[[k]])
    }
    ex <- parse(text = code, keep.source = FALSE)
    for (k in seq_along(ex)) find(ex[[k]])
    for (b in locals) {
      expect_true(is.call(b) && identical(b[[1L]], as.name("{")) && length(b) > 2L, info = nms[i])
    }
    expect_false(any(grepl("intersect(", code, fixed = TRUE)), info = nms[i])
    expect_false(any(grepl("semi_join", code, fixed = TRUE)), info = nms[i])
    expect_equal(sum(code == "# ---- data ----"), 1L, info = nms[i])
  }
})
