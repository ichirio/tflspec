# Every param of every template through the YAML files and into the code: part 1 of 3
# (helper-every-param-walk.R).  Fictional data only.

test_that("every template in the package has a report here", {
  expect_setequal(paste0("tflspec_v1/", names(ep_reports)), ep_templates())
})

test_that("the series' count_cell is the count's cell of every table that counts", {
  d <- ep_study(withr_tempdir())
  tables <- c("t_summary", "t_event", "t_hierarchy", "t_shift")
  cells <- function() {
    st <- tfl_read_study_spec(d)
    os <- tfl_read_outputs(d)
    vapply(tables, function(nm) {
      o <- suppressMessages(tfl_resolve_output(os[[paste0("X-", nm)]], st))
      cards <- Filter(function(i) identical(i$fn, "plan_cells"), o$content)
      paste(unlist(lapply(cards, function(i) as.character(unlist(i$args$categorical)))), collapse = " | ")
    }, "")
  }
  # (a 0 is style_table's `0`, but in the shift table)
  zero <- c("n == 0 ~ '0' | ", "n == 0 ~ '0' | ", "n == 0 ~ '0' | ", "")
  expect_identical(unname(cells()), paste0(zero, "{n} ({p:.1f%})"))
  set_series_values(d, "tflspec_v1", list(count_cell = "{n} [{p:.0f%}]"))
  expect_identical(unname(cells()), paste0(zero, "{n} [{p:.0f%}]"))
})

# the cases an issue holds: they pass once it is fixed (then take them off
# ep_issues and this skip)
for (iss in unique(ep_issues)) {
  local({
    n <- iss
    test_that(paste0("the template cases of ", n, " survive the YAML file"), {
      skip(n)
      d <- ep_study(withr_tempdir())
      tpls <- paste0("tflspec_v1/", unique(sub("[.].*$", "", names(ep_issues)[ep_issues == n])))
      for (tpl in tpls) {
        r <- ep_walk_tpl(d, tpl)
        p <- ep_problems(r[ep_issue_of(r) %in% n, , drop = FALSE])
        expect(length(p) == 0L, paste(c(paste0(tpl, ":"), p), collapse = "\n  "))
      }
    })
  })
}

test_that("every template param survives the YAML file and reaches the code (part 1 of 3)", {
  skip_on_cran()
  skip_if_not_installed("haven")
  ep_walk_part(1)
})
