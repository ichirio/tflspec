run_code <- function(code, extra = list()) {
  for (pk in c("dplyr", "ggplot2", "ggsurvfit", "patchwork", "survival")) {
    suppressWarnings(suppressMessages(library(pk, character.only = TRUE)))
  }
  env <- new.env(parent = globalenv())
  adam <- tfl_example_adam()
  for (nm in names(adam)) assign(tolower(nm), adam[[nm]], envir = env)
  for (nm in names(extra)) assign(nm, extra[[nm]], envir = env)
  code <- sub('fig_path   <- [^\n]*', sprintf('fig_path   <- "%s"', normalizePath(tempfile(fileext = ".png"), "/", mustWork = FALSE)), code)
  eval(parse(text = code), envir = env)
  env
}


# a check's build rows of the study's reports (`tfl_check_spec(build = TRUE)`
# makes the same rows)
check_build <- function(study, output_id = NULL) {
  if (is.character(study)) study <- tfl_read_study_spec(study)
  outs <- suppressWarnings(tfl_read_outputs(study$dir, skip_bad = TRUE))
  out <- tflspec:::.check_build_rows(outs[output_id %||% names(outs)], study)
  rownames(out) <- NULL
  out
}

# a report's object-name check rows (as tfl_check_spec() gives them)
name_check <- function(output, study = NULL) {
  tflspec:::.check_object_rows(output, output$id, tflspec:::.obj_study_datasets(study))
}
