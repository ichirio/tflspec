# A small study folder for the tests: a copy of what tflplanner's
# tflplanner::tfl_ai_study_init() writes (study.yml, spec/data.yml, spec/defaults.yml,
# spec/options.yml) from the ADaM files of a folder, so the tests that need
# a study to run on do not depend on the AI kit (tflplanner's).  The helpers
# it needs are copied with a `.test_` prefix; the ones that stay in tflspec
# (.write_text_utf8(), .rounding_lines() ...) are called as
# they are.

.test_study_init <- function(dir, adam = "adam", study_id = "STUDY-01", title = NULL,
                             overwrite = FALSE) {
  fn <- ".test_study_init()"
  adam_dir <- if (grepl("^(/|[A-Za-z]:)", adam)) adam else file.path(dir, adam)
  files <- .test_adam_files(adam_dir)
  if (!length(files)) {
    .ard_stop(sprintf(paste0("%s: no .xpt, .sas7bdat, .rds or .parquet file in %s; copy the ADaM files ",
                             "there, or give `adam` as their folder from %s."), fn,
                      sQuote(adam_dir, FALSE), sQuote(dir, FALSE)))
  }
  paths <- file.path(dir, c("study.yml", "spec/data.yml", "spec/defaults.yml", "spec/options.yml"))
  there <- paths[file.exists(paths)]
  if (length(there) && !isTRUE(overwrite)) {
    .ard_stop(sprintf("%s: %s already there; pass `overwrite = TRUE`.", fn,
                      paste(sQuote(basename(there), FALSE), collapse = ", ")))
  }
  dir.create(file.path(dir, "spec", "outputs"), recursive = TRUE, showWarnings = FALSE)
  nm <- toupper(tools::file_path_sans_ext(files))
  # (an ADaM folder in the study, given whole, from the study folder: the
  # study then reads it wherever it is copied; one outside it, whole)
  if (grepl("^(/|[A-Za-z]:)", adam)) {
    root <- paste0(normalizePath(dir, winslash = "/", mustWork = FALSE), "/")
    q <- normalizePath(adam, winslash = "/", mustWork = FALSE)
    same <- if (.Platform$OS.type == "windows") startsWith(tolower(q), tolower(root)) else
      startsWith(q, root)
    if (same) adam <- substring(q, nchar(root) + 1L)
  }
  rel <- gsub("\\\\", "/", file.path(adam, files))
  pops <- .test_adam_populations(file.path(adam_dir, files[nm == "ADSL"]), fn)
  study <- list(spec_version = .spec_version, study_id = study_id, title = title %||% study_id,
                settings = list(output_path = "output/tfl",
                                program_dir = "programs/tfl", file = "{output_id}.rtf"),
                keys = list(id = "USUBJID"))
  data <- list(
    datasets = lapply(seq_along(nm), function(i) list(dataset = nm[i], level = "ADaM",
                                                      path = rel[i])),
    # (the flags' sets, and every subject of ADSL as a set of its own: a
    # report of all subjects names ALL)
    populations = c(lapply(seq_len(nrow(pops)), function(i) list(
      id = pops$id[i], dataset = "ADSL", where = tfl_r(sprintf("%s == \"Y\"", pops$flag[i])),
      label = pops$label[i])),
      list(list(id = "ALL", dataset = "ADSL", label = "All subjects (every subject of ADSL)"))))
  .write_text_utf8(.test_yaml_text(study), paths[1L])
  .write_text_utf8(.test_yaml_text(data), paths[2L])
  .write_text_utf8(.test_defaults_yml(), paths[3L])
  .write_text_utf8(c(.rounding_lines("sas"), .test_standard_token_lines()), paths[4L])
  invisible(normalizePath(paths, winslash = "/"))
}

.test_yaml_text <- function(x) {
  sub("\n$", "", yaml::as.yaml(x, indent.mapping.sequence = TRUE,
                               handlers = .yaml_out_handlers()))
}

.test_adam_read_one <- function(f, fn) {
  ext <- tolower(tools::file_ext(f))
  if (ext == "rds") return(as.data.frame(readRDS(f)))
  if (ext == "parquet") {
    .ard_need("arrow", paste(fn, "reading a .parquet file"))
    return(as.data.frame(arrow::read_parquet(f)))
  }
  if (!requireNamespace("haven", quietly = TRUE)) {
    .ard_stop(sprintf("%s: reading .%s files needs the haven package: install.packages(\"haven\").",
                      fn, ext))
  }
  d <- if (ext == "xpt") haven::read_xpt(f) else haven::read_sas(f)
  lab <- attr(d, "label", exact = TRUE)
  d <- as.data.frame(d)
  attr(d, "label") <- lab
  d
}

# The analysis sets: ADSL's population flags (a name ending in FL whose
# label says population, set or analysis, or one of the usual names).
.test_adam_populations <- function(adsl_file, fn) {
  none <- data.frame(id = character(), flag = character(), label = character(),
                     stringsAsFactors = FALSE)
  if (!length(adsl_file)) return(none)
  d <- .test_adam_read_one(adsl_file[1L], fn)
  fl <- grep("FL$", names(d), value = TRUE)
  lab <- vapply(fl, function(v) {
    l <- attr(d[[v]], "label", exact = TRUE)
    if (is.character(l) && length(l) == 1L) l else NA_character_
  }, "")
  usual <- c(SAFFL = "SAF", FASFL = "FAS", ITTFL = "ITT", PPROTFL = "PPS", EFFFL = "EFF",
             RANDFL = "RAND", ENRLFL = "ENRL", COMPLFL = "COMPL", PKFL = "PK")
  pop <- fl %in% names(usual) |
    grepl("(?i)population|analysis set|\\bset\\b", ifelse(is.na(lab), "", lab), perl = TRUE)
  fl <- fl[pop]
  if (!length(fl)) return(none)
  id <- ifelse(fl %in% names(usual), usual[fl], sub("FL$", "", fl))
  label <- ifelse(is.na(lab[fl]) | !nzchar(lab[fl]), paste(id, "Population"),
                  sub("(?i)\\s+flag$", "", lab[fl], perl = TRUE))
  data.frame(id = unname(id), flag = fl, label = unname(label), stringsAsFactors = FALSE)
}

# The tokens of the core series' options.yml (inst/series/tflspec_v1/, read
# through the series' folder), as the new study's options.yml writes them
.test_standard_token_lines <- function() {
  f <- file.path(tfl_series_dir("tflspec_v1"), "options.yml")
  tk <- if (file.exists(f)) .yaml_read(f)$tokens
  if (!length(tk)) return(character())
  c("# the company's tokens: the sample standard's (the header says {COMPANY}, {STATUS})",
    .test_yaml_text(list(tokens = tk)))
}

.test_defaults_yml <- function() {
  c("# The whole study's code lists (codelists:), ADaM metadata (adam_meta:),",
    "# figure style (figure_style:) and ARD statistics (ard_statistics:).  The",
    "# page and the cards every report starts from are the study's copy of a",
    "# series: spec/series/<series>/templates/standard*.yml.  This study has",
    "# no copy yet; copy its series as the next step, with",
    "# tflplanner::tfl_copy_templates().")
}

# The four reports of the AI kit's oncology example (T-14-1-1, T-14-2-1,
# T-14-3-1, T-14-3-5: fixtures/onco-reports, report files as the kit's
# example answer gave them), put into the study's spec/outputs.
.test_onco_reports <- function(dir) {
  out <- file.path(dir, "spec", "outputs")
  dir.create(out, recursive = TRUE, showWarnings = FALSE)
  file.copy(list.files(testthat::test_path("fixtures", "onco-reports"), full.names = TRUE), out)
  invisible(list.files(out, full.names = TRUE))
}

# The ADaM files of a folder, one a dataset (tflplanner's
# .ai_adam_dataset_files()): the first of .sas7bdat, .xpt, .rds, .parquet
.test_adam_files <- function(dir) {
  exts <- c("sas7bdat", "xpt", "rds", "parquet")
  files <- list.files(dir, pattern = sprintf("[.](%s)$", paste(exts, collapse = "|")), ignore.case = TRUE)
  if (!length(files)) return(files)
  nm <- toupper(tools::file_path_sans_ext(basename(files)))
  o <- order(nm, match(tolower(tools::file_ext(files)), exts))
  files <- files[o][!duplicated(nm[o])]
  files[order(toupper(tools::file_path_sans_ext(basename(files))))]
}
