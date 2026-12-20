# The data section of a generated program (DATA-PART 3, step DP-1): one
# `# ---- data ----`, the analysis set built once as <dataset>_sub, each
# records dataset one pipe (drop the same-named columns, one inner_join,
# the condition), <dataset>_den for a denominator; names never read from a
# value.

ds_study <- function(root) {
  d <- file.path(root, "study")
  dir.create(file.path(d, "adam"), recursive = TRUE)
  for (x in c("adsl", "adae", "adlb", "advs", "adtte", "adrs", "adtr", "adex")) {
    haven::write_xpt(tflspec:::.ai_chr(getExportedValue("tflspec", x)),
                     file.path(d, "adam", paste0(x, ".xpt")))
  }
  haven::write_xpt(tflspec:::.ai_chr(pk_adpc(tflspec::adsl)), file.path(d, "adam", "adpc.xpt"))
  .test_study_init(d, adam = "adam", study_id = "DS-1")
  copy_series_templates(d, series = "tflspec_v1")
  d
}

# a template report of the catalog's example, its analysis set `population`
ds_output <- function(nm, id = paste0("X-", gsub("_", "-", nm)), population = "SAF", args = list()) {
  tp <- tfl_templates()
  a <- utils::modifyList(tflspec:::.tpl_examples[[nm]], args, keep.null = FALSE)
  if (nm %in% c("demog", "stf_t02_demog", "summary", "disposition")) a$population <- NULL
  if ("population" %in% names(tflspec:::.tpl_get(nm, "test")$params) && !is.null(a$population)) {
    a$population <- population
  }
  o <- tfl_output(id, tp$kind[tp$name == nm], label = nm, template = c(list(name = nm), a))
  # (a listing has no set parameter: its set is on the data row that makes its
  # records, spec 9-3)
  if (identical(o$kind, "listing")) {
    o$data <- list(source = "dataset", data = "adae_sub")
    o$ard <- list(analysis_data = list(list(id = "adae_sub", from = "ADAE", population = population)))
    return(o)
  }
  # (another template with no set parameter: the set goes on the subjects row it
  # makes, which the writer reads from the template with the study)
  s <- if (is.na(tflspec:::.tpl_set_param(nm))) tfl_read_study_spec(system.file("extdata", "spec-yaml", package = "tflspec"))
  tfl_set_report_set(o, population, s)
}

ds_write <- function(d, ...) {
  for (o in list(...)) tfl_write_output(o, file.path(d, "spec", "outputs", paste0(o$id, ".yml")))
  tfl_read_study_spec(d)
}

# the program of a report: a table's ARD program, a listing's content code
ds_code <- function(d, st, id, kind = "table") {
  if (identical(kind, "listing")) {
    ro <- tfl_resolve_output(tfl_read_output(file.path(d, "spec", "outputs", paste0(id, ".yml"))), st)
    return(tfl_content_code(ro, study = st))
  }
  suppressMessages(tfl_ard_code(st, id))
}

# the lines from `# ---- data ----` to the analyses (or the listing's own code)
ds_section <- function(code) {
  code <- unlist(strsplit(code, "\n", fixed = TRUE))
  from <- match("# ---- data ----", code)
  stopifnot(!is.na(from))
  rest <- code[-seq_len(from)]
  stop_at <- grep("^# ---- |^lst <- ", rest)
  c(code[from], if (length(stop_at)) rest[seq_len(stop_at[1L] - 1L)] else rest)
}

ds_skip <- function() {
  skip_on_cran()
  skip_if_not_installed("haven")
  skip_if_not_installed("cards")
  skip_if_not_installed("rtfreporter")
}

test_that("the data section of demog, hierarchical, lab_shift and a listing", {
  ds_skip()
  d <- ds_study(withr::local_tempdir())
  st <- ds_write(d, ds_output("demog"), ds_output("hierarchical", id = "X-ae-soc-pt", args = ae_soc_args()), ds_output("lab_shift"),
                 ds_output("listing"))
  expect_snapshot(cat(ds_section(ds_code(d, st, "X-demog")), sep = "\n"))
  expect_snapshot(cat(ds_section(ds_code(d, st, "X-ae-soc-pt")), sep = "\n"))
  expect_snapshot(cat(ds_section(ds_code(d, st, "X-lab-shift")), sep = "\n"))
  expect_snapshot(cat(ds_section(ds_code(d, st, "X-listing", "listing")), sep = "\n"))
})

test_that("one template in two analysis sets prints the same object names", {
  ds_skip()
  d <- ds_study(withr::local_tempdir())
  nms <- c("demog", "hierarchical", "lab_shift")
  a <- lapply(nms, ds_output, population = "SAF")
  b <- lapply(nms, function(nm) ds_output(nm, id = paste0("Y-", gsub("_", "-", nm)),
                                          population = "ITT"))
  st <- do.call(ds_write, c(list(d), a, b))
  objs <- function(id) {
    sec <- ds_section(ds_code(d, st, id))
    sub(" <-.*$", "", grep("^[A-Za-z_.0-9]+ <- ", sec, value = TRUE))
  }
  for (i in seq_along(nms)) expect_identical(objs(a[[i]]$id), objs(b[[i]]$id), info = nms[i])
})
