source("dev/eval-1097/setup.R")
# build reports in process; the series' R/ functions sourced as study_setup.R would
ev_build <- function(d, ids, out = file.path(d, "rtf")) {
  dir.create(out, showWarnings = FALSE)
  for (f in list.files(file.path(d, "spec", "series", "tflspec_v1", "R"), "[.]R$", full.names = TRUE)) sys.source(f, globalenv())
  old <- setwd(d); on.exit(setwd(old))
  st <- tfl_read_study_spec(".")
  # (as study_setup.R: the figure setup's functions -- theme_tfl(),
  # scale_colour_tfl() -- and the series' R/ in one environment)
  tflspec:::.study_setup_eval(globalenv())
  res <- list()
  for (id in ids) {
    o <- tfl_resolve_output(tfl_read_output(file.path("spec", "outputs", paste0(id, ".yml"))), st)
    f <- file.path(out, paste0(id, ".rtf"))
    res[[id]] <- tryCatch({
      if (identical(o$kind, "figure")) {
        fig <- tflspec:::.ai_tpl_fig_draw(st, o, out)
        file.rename(fig$png, file.path(out, paste0(id, ".png")))
        saveRDS(ggplot2::ggplot_build(fig$plot)$data, file.path(out, paste0(id, "-built.rds")))
        doc <- tfl_report(o, content = fig$plot, study = st)
      } else {
        a <- suppressMessages(tfl_build_ard(st, dir = ".", output_id = id, save = FALSE))
        a <- a[a$output_id %in% id, , drop = FALSE]
        saveRDS(a, file.path(out, paste0(id, "-ard.rds")))
        p <- suppressMessages(tfl_content_run(o, a, study = st))
        doc <- tfl_report(o, content = p, study = st)
      }
      suppressMessages(rtfreporter::generate_rtfreport(doc, f, overwrite = TRUE))
      f
    }, error = function(e) paste("ERROR:", conditionMessage(e)))
  }
  res
}
