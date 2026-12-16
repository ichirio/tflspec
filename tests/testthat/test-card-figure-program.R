# A figure whose content is cards, its report program as the planner asks
# for it: the report's design is the sheets' (a list that has no place for
# cards).  The program, run, draws what a session draws; one that draws
# nothing fails here.  Fictional data only.

test_that("a card figure's program, run, draws the figure tfl_content_run() draws", {
  skip_on_cran()
  for (p in c("ggsurvfit", "survival", "haven", "cards", "patchwork")) skip_if_not_installed(p)
  d <- withr::local_tempdir()
  dir.create(file.path(d, "adam"))
  adam <- tfl_example_adam()
  for (x in c("ADSL", "ADTTE")) {
    haven::write_xpt(.ai_chr(adam[[x]]), file.path(d, "adam", paste0(tolower(x), ".xpt")))
  }
  invisible(.test_study_init(d, adam = "adam", study_id = "CARDS"))
  copy_series_templates(d, series = "tflspec_v1")
  out <- file.path(d, "spec", "outputs")
  dir.create(out, showWarnings = FALSE, recursive = TRUE)
  for (t in c("km_1", "sample_km_fn", "sample_km_hybrid")) {
    writeLines(c("id: F-1", "kind: figure", "label: KM",
                 sprintf("template: {name: tflspec_v1/%s, population: FAS, param: OS, by: TRT01P}", t)),
               file.path(out, "F-1.yml"))
    st <- tfl_read_study_spec(d)
    o <- tfl_read_outputs(d)[["F-1"]]
    sh <- tfl_sheets_from_yaml(d, templates = "expand")
    # (the app reads the report as cards, not as a design's layers)
    expect_gt(length(sh$figures[["F-1"]]$content), 0L)
    design <- do.call(tfl_fig_design, sh$figures[["F-1"]][intersect(names(sh$figures[["F-1"]]), c("data", "plot"))])
    r <- list(id = "F-1", type = "figure", program = "F-1.R", file = "F-1.rtf",
              adata = list(ids = c("adsl_sub", "adtte_sub"), reads = character()), ard_source = list(kind = "none"),
              output = o, spec_output = o, design = design, size = list(width_in = 7, height_in = 4))
    code <- tfl_report_program(r, study = st, shared = list(ard = .ard_spec_of_study(st)$spec), part = "data")
    # the data part run as it is, on the study's data (its setup file sourced is the one evaluated here)
    code <- grep("^source[(]", unlist(strsplit(code, "\n", fixed = TRUE)), invert = TRUE, value = TRUE)
    e <- new.env(parent = .fig_pkg_env(c("dplyr", "survival", "ggplot2", "ggsurvfit", "patchwork")))
    eval(parse(text = tfl_fig_setup_code()), e)
    list2env(as.list(.helpers_env()), e)
    e$fig_sized <- function(plot, ...) plot
    for (f in list.files(file.path(d, "spec", "series"), "[.]R$", recursive = TRUE, full.names = TRUE)) {
      sys.source(f, e)
    }
    list2env(stats::setNames(lapply(adam[c("ADSL", "ADTTE")], .ai_chr), c("adsl", "adtte")), e)
    suppressWarnings(suppressMessages(eval(parse(text = code, keep.source = FALSE), e)))
    p <- e$content %||% e$plot
    expect_gt(length(p$layers), 0L)
    ro <- tfl_resolve_output(o, st)
    # (the series' own functions are the study setup's, so given here by name)
    made <- c("adsl_sub", "adtte_sub", grep("^sample_km_", ls(e), value = TRUE))
    q <- suppressWarnings(suppressMessages(tfl_content_run(ro, mget(made, e), study = st)))
    expect_identical(length(p$layers), length(q$layers))
    for (i in seq_along(p$layers)) {
      expect_equal(suppressWarnings(ggplot2::layer_data(p, i)), suppressWarnings(ggplot2::layer_data(q, i)),
                   ignore_attr = TRUE, info = paste(t, i))
    }
  }
})
