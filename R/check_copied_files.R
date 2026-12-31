# The files of a study's copy of its series (spec/series/<series>/) that this
# tflspec refuses: tfl_check_spec()'s own errors on them, each with its file.
# tfl_check_spec() makes its rows with the same functions, so that the two
# cannot differ; tflplanner renews the files named here (its spec 7-6-4-3).

# The rows of one copied template `f` of series `series`, on its own: values
# of the wrong type, its own form (a file that does not read as a definition),
# the maps its readers do not close, its params (`notes` FALSE: the errors alone)
.check_copied_template_rows <- function(f, series, dir, notes = TRUE) {
  type <- .spec_key_type_rows(f, "template")
  e <- tryCatch({
    .tpl_def_check(.tpl_def_read(f, .series_handlers()), sub("[.]ya?ml$", "", basename(f)), f)
    NULL
  }, error = function(e) e)
  own <- if (inherits(e, "tflspec_spec_keys")) .spec_keys_check_rows(e$problems) else
    # (a value of the wrong type stops the read too: its row says it better)
    if (!is.null(e) && !nrow(type)) {
      .check_rows(output_id = NA_character_, part = "file", item = basename(f), level = "error",
                  message = paste("the copied template cannot be read:", .ai_one_line(conditionMessage(e))))
    }
  raw <- tryCatch(.yaml_read_file(f, handlers = .yaml_handlers()), error = function(e) NULL)
  rbind(type, own, .closed_maps_rows(raw, basename(f), "template"), .check_template_param_rows(f, series, dir, notes))
}

# The template files of the study's copies of its series: their `series`, by path
.copied_template_files <- function(dir) {
  sd <- .study_path("series", dir)
  f <- if (dir.exists(sd)) list.files(sd, "[.]ya?ml$", recursive = TRUE, full.names = TRUE) else character()
  f <- f[basename(dirname(f)) == "templates"]
  stats::setNames(basename(dirname(dirname(f))), f)
}

# The refused files: `file`, relative to the folder that holds series/ (spec/)
# with "/", and `message`, one row an error; no rows when all are read
.check_copied_files <- function(dir) {
  root <- .study_series_root(dir)
  out <- list(data.frame(file = character(), message = character(), stringsAsFactors = FALSE))
  add <- function(file, r) {
    r <- r[r$level == "error", , drop = FALSE]
    if (nrow(r)) out[[length(out) + 1L]] <<- data.frame(file = file, message = r$message, stringsAsFactors = FALSE)
  }
  tpl <- .copied_template_files(dir)
  for (f in names(tpl)) {
    add(paste0("series/", tpl[[f]], "/templates/", basename(f)), .check_copied_template_rows(f, tpl[[f]], dir, notes = FALSE))
  }
  for (s in .study_series_copies(dirname(root))) {
    add(paste0("series/", s, "/", .study_file("options")), .check_copied_options_rows(root, s))
  }
  # (the part files the study reads; one the copy has not is no file to name)
  std <- .study_standards(dir)
  for (k in names(std)) {
    if (is.character(std[[k]])) {
      add(paste0("series/", basename(dirname(std[[k]])), "/", basename(std[[k]])),
          .check_part_rows(std[[k]], .standards_parts[[k]], basename(std[[k]])))
    }
  }
  # (series.yml and the R/ files: the rows name the file)
  fn <- .series_fn_check_rows(dir)
  for (i in seq_len(nrow(fn))) add(fn$item[i], fn[i, , drop = FALSE])
  do.call(rbind, out)
}
