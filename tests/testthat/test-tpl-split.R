test_that("split on hierarchical changes the breaks of the table", {
  skip_on_cran()
  skip_if_not_installed("haven")
  skip_if_not_installed("cards")
  skip_if_not_installed("rtfreporter")
  d <- tempfile("sp-study")
  on.exit(unlink(d, recursive = TRUE))
  dir.create(file.path(d, "adam"), recursive = TRUE)
  for (x in c("adsl", "adae")) {
    haven::write_xpt(tflspec:::.ai_chr(getExportedValue("tflspec", x)),
                     file.path(d, "adam", paste0(x, ".xpt")))
  }
  .test_study_init(d, adam = "adam", study_id = "SP-1")
  copy_init_series(d)
  run <- function(id, args) {
    f <- file.path(d, "spec", "outputs", paste0(id, ".yml"))
    tfl_write_output(tfl_set_report_set(tfl_output(id, "table",
                                template = c(list(name = "hierarchical"), do.call(ae_soc_args, args))), "SAF"), f)
    st <- tfl_read_study_spec(d)
    ard <- suppressMessages(tfl_build_ard(st, output_id = id, dir = d, save = FALSE))
    ro <- tfl_resolve_output(tfl_read_output(f), st)
    pages <- suppressMessages(rtfreporter::plan_apply(
      suppressMessages(tfl_content_run(ro, ard)), "pages"))
    lapply(pages, function(p) as.data.frame(p$data))
  }
  a <- run("T-SP1", list(population = "SAF"))
  a2 <- run("T-SP2", list(population = "SAF", split = "group_force"))
  b <- run("T-SP3", list(population = "SAF", split = "group_safe"))
  # (the default is group_force: written out it is the same pages)
  expect_identical(a, a2)
  # group_safe cuts the pages elsewhere
  expect_false(identical(a, b))
  # a split with no row budget stops (the template's max_rows is 22)
  expect_error(run("T-SP4", list(population = "SAF", split = "none")), "no effect with split")
})
