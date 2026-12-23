# The arguments a report SPEC writes, full and minimal (spec 5-5-3:
# SR1287-SR1294), and the keys they rest on (SR1282-SR1284, SR1295-SR1297).
# Fictional data only.

rp_output <- function(nm, args = list()) {
  f <- withr::local_tempfile(fileext = ".yml")
  writeLines(c(paste0("id: X-", nm), paste0("label: ", nm), ep_reports[[nm]]), f)
  o <- tfl_read_output(f)
  o$template$args[names(args)] <- args
  o
}

# through a file and back
rp_file <- function(o) {
  f <- withr::local_tempfile(fileext = ".yml")
  tfl_write_output(o, f)
  tfl_read_output(f)
}

# what the report makes: the resolved report, without where each value came from
rp_made <- function(o, study = NULL) {
  r <- tfl_template_resolve(o, study = study)
  attr(r, "origins") <- NULL
  r
}

# partner arguments beside each template's report: given and not given
rp_cases <- function() {
  cells <- list(list(line = "1", cols = ".values", text = "{col}"))
  c(lapply(stats::setNames(nm = names(ep_reports)), function(nm) list(nm, list())),
    list(hier_header = list("t_hierarchy", list(col_header = cells)),
         hier_parts = list("t_hierarchy", list(heading = "SOC", value_header = "{col}")),
         hier_worst = list("t_hierarchy", list(worst_var = "AESEV")),
         shift_header = list("t_shift", list(col_header = cells)),
         shift_parts = list("t_shift", list(heading = "Base")),
         visit_header = list("t_by_visit", list(col_header = cells)),
         visit_parts = list("t_by_visit", list(value_label = "Result")),
         rec_by = list("l_records", list(by = "AESEV")),
         rec_block = list("l_records", list(by = "AESEV", by_break = "block")),
         rec_heading = list("l_records", list(by = "AESEV", by_heading = "Severity: {value}")),
         pk_blq = list("t_pk_conc", list(blq = tfl_r("ANRIND == \"LOW\""))),
         pk_label = list("t_pk_conc", list(blq = tfl_r("ANRIND == \"LOW\""), blq_label = "<LLOQ")),
         formats = list("t_summary", list(formats = list(mean = 3)))))
}

test_that("SR1289 SR1290 SR1293 full writes every argument and makes the same report", {
  for (k in names(rp_cases())) {
    cs <- rp_cases()[[k]]
    o <- rp_output(cs[[1L]], cs[[2L]])
    full <- rp_file(tfl_report_params(o))
    d <- tfl_arg_defs(template = paste0("tflspec_v1/", cs[[1L]]))
    out <- setdiff(d$name, names(full$template$args))
    # (left out: !fixed, and those that cannot go with, or without, another)
    pairs <- c(d$name[lengths(d$instead_of) > 0L | lengths(d$only_with) > 0L], unlist(d$instead_of))
    expect_identical(setdiff(out, c(pairs, d$name[d$default_kind %in% "fixed"])), character(), info = k)
    expect_identical(rp_made(full), rp_made(o), info = k)
    # and back: what the report said, its source dataset and required ones
    min <- rp_file(tfl_report_params(full, params = "minimal"))
    expect_identical(rp_made(min), rp_made(o), info = k)
    expect_true(all(names(min$template$args) %in%
                      c(names(o$template$args), d$name[d$required], "from", "subject_from")), info = k)
  }
})

test_that("SR1290 the program of a full report is the minimal one's", {
  skip_on_cran()
  root <- withr::local_tempdir("rp")
  d <- as_study(root)
  code <- function(o) {
    tryCatch(suppressMessages(tfl_report_code(o, study = st)), error = function(e) conditionMessage(e))
  }
  invisible(suppressMessages(copy_series_templates(d, paste0("tflspec_v1/", names(ep_reports)))))
  st <- tfl_read_study_spec(d)
  for (nm in names(ep_reports)) {
    o <- rp_output(nm)
    was <- code(o)
    expect_true(any(grepl("<-", was, fixed = TRUE)), info = nm)
    expect_identical(code(rp_file(tfl_report_params(o, st))), was, info = nm)
  }
})

test_that("SR1293 only the arguments in use are written", {
  wrote <- function(nm, args = list()) names(tfl_report_params(rp_output(nm, args))$template$args)
  cells <- list(list(line = "1", cols = ".values", text = "{col}"))
  expect_false("col_header" %in% wrote("t_hierarchy"))
  expect_true(all(c("heading", "value_header", "worst_var") %in% wrote("t_hierarchy")))
  a <- wrote("t_hierarchy", list(col_header = cells))
  expect_true("col_header" %in% a)
  expect_false(any(c("heading", "value_header") %in% a))
  expect_false("value_header" %in% wrote("t_hierarchy", list(worst_var = "AESEV")))
  # one set to nothing takes no other's place, and stays the report's own
  b <- tfl_report_params(rp_output("t_hierarchy", list(worst_var = tfl_unset())))
  expect_true("value_header" %in% names(b$template$args))
  expect_s3_class(b$template$args$worst_var, "tfl_unset")
  expect_s3_class(tfl_report_params(b, params = "minimal")$template$args$worst_var, "tfl_unset")
  expect_false(any(c("by_break", "by_heading") %in% wrote("l_records")))
  expect_true(all(c("by_break", "by_heading") %in% wrote("l_records", list(by = "AESEV"))))
})

test_that("SR1288 minimal: the required arguments, the source dataset, what the report gives", {
  o <- tfl_report_params(tfl_output("T-1", "table", template = list(
    name = "tflspec_v1/t_summary", max_rows = 12L)), params = "minimal")
  expect_identical(o$template$args, list(from = "ADSL", max_rows = 12L, population = NULL, by = NULL))
  f <- withr::local_tempfile(fileext = ".yml")
  tfl_write_output(o, f)
  expect_true("  by: ~" %in% readLines(f))
  # a figure design's preset, a style: as they are
  p <- tfl_output("T-2", "table", template = list(name = c("tflspec_v1/page_standard", "tflspec_v1/style_table")))
  expect_identical(tfl_report_params(p), p)
})

test_that("SR1289 the analysis set the report says beside its arguments stays its one place", {
  o <- rp_output("t_hierarchy")
  o$data <- c(list(population = "ENR"), NULL)
  full <- tfl_report_params(o)
  expect_null(full$template$args$population)
  expect_identical(rp_made(full), rp_made(o))
})

test_that("SR1297 the arguments a report changes, for the app's badges", {
  full <- tfl_report_params(rp_output("t_summary", list(max_rows = 12L)))
  expect_setequal(.tpl_changed_args(full$template),
                  c("population", "by", "continuous", "categorical", "max_rows"))
})

# a study with its own series of one template, `params` its extra lines
rp_study <- function(params, check = character(), env = parent.frame()) {
  st <- withr::local_tempdir("rp", .local_envir = env)
  writeLines(c("spec_version: 3", "study_id: STUDY-RP"), file.path(st, "study.yml"))
  copy_series_templates(st, "tflspec_v1/t_summary")
  f <- list.files(st, "^t_summary[.]yml$", recursive = TRUE, full.names = TRUE)
  writeLines(c("name: one", "extends: t_summary", "params:", params, check),
             file.path(dirname(f), "one.yml"))
  st
}

test_that("SR1293 SR1295 a default that takes another argument's place is written, and the other is not", {
  st <- rp_study(character())
  f <- list.files(st, "^one[.]yml$", recursive = TRUE, full.names = TRUE)
  copy_series_templates(st, "tflspec_v1/t_hierarchy")
  writeLines(c("name: one", "extends: t_hierarchy", "params:", "  worst_var:", "    default: AESEV"), f)
  out <- function(...) tfl_output("T-1", "table", study = st, template = list(
    name = "tflspec_v1/one", population = "SAF", by = "TRT01A", ...))
  full <- names(tfl_report_params(out(), st)$template$args)
  expect_true("worst_var" %in% full)
  expect_false("value_header" %in% full)
  # turned off by the report, the other is free
  expect_no_error(tfl_template_resolve(out(worst_var = tfl_unset(), value_header = "{col}"), study = st))
  expect_error(tfl_template_resolve(out(worst_var = "AETOXGR", value_header = "{col}"), study = st),
               "takes the place of")
})

test_that("SR1290 a full report has no check message the minimal one has not", {
  d <- withr::local_tempdir("rpc")
  writeLines(c("spec_version: 3", "study_id: STUDY-RP"), file.path(d, "study.yml"))
  copy_series_templates(d, "tflspec_v1/t_dm_baseline")
  st <- tfl_read_study_spec(d)
  st$codelists <- list(SEX = list(list(value = "F", label = "Female"), list(value = "M", label = "Male")))
  o <- tfl_output("T-1", "table", template = list(name = "tflspec_v1/t_dm_baseline", categorical = "SEX"))
  full <- tfl_report_params(o, st)
  expect_true("RACE" %in% names(full$template$args$value_labels))
  expect_identical(nrow(tfl_check_study_refs(st, list(full))), nrow(tfl_check_study_refs(st, list(o))))
  full$template$args$value_labels$RACE <- tfl_r("study$codelists$MYRACE")
  expect_match(tfl_check_study_refs(st, list(full))$message, "MYRACE", fixed = TRUE)
})

test_that("SR1282 SR1283 SR1289 a sample value is written in a new full report only", {
  st <- rp_study(c("  continuous:", "    sample: [AGE]", "  categorical:", "    sample: [SEX, RACE]"))
  d <- tfl_arg_defs(template = "tflspec_v1/one", study_dir = st)
  expect_identical(d$sample[[match("categorical", d$name)]], c("SEX", "RACE"))
  made <- function(args, ...) {
    o <- tfl_output("T-1", "table", study = st, template = c(list(name = "tflspec_v1/one", by = "TRT01A"), args))
    tfl_report_params(o, st, ...)$template$args[c("continuous", "categorical")]
  }
  both <- list(continuous = "AGE", categorical = c("SEX", "RACE"))
  none <- stats::setNames(list(NULL, NULL), names(both))
  expect_identical(made(list(), sample = TRUE), both)
  expect_identical(made(list()), none)
  # one of the two is enough: the other gets no sample
  expect_identical(made(list(continuous = "BMIBL"), sample = TRUE),
                   list(continuous = "BMIBL", categorical = NULL))
  # resolving never uses it
  expect_error(tfl_template_resolve(list(id = "T-1", kind = "table", template = list(
    name = "tflspec_v1/one", population = "SAF", by = "TRT01A")), study = st), "Give continuous or categorical")
  # to minimal, a value written from a sample stays (SR1291)
  o <- tfl_output("T-1", "table", study = st, template = list(name = "tflspec_v1/one"))
  m <- tfl_report_params(tfl_report_params(o, st, sample = TRUE), st, "minimal")
  expect_identical(m$template$args[c("continuous", "categorical")], both)
})

test_that("SR1289 SR1293 a sample value counts for the argument that needs it, and is no second place for the set", {
  st <- rp_study(character())
  copy_series_templates(st, "tflspec_v1/l_records")
  f <- list.files(st, "^one[.]yml$", recursive = TRUE, full.names = TRUE)
  writeLines(c("name: one", "extends: l_records", "params:",
               "  by:", "    sample: [AESEV]"), f)
  o <- tfl_output("T-1", "listing", study = st, template = list(
    name = "tflspec_v1/one", from = "ADAE", columns = list(list(vars = "AEDECOD", label = "Term"))))
  a <- tfl_report_params(o, st, sample = TRUE)$template$args
  expect_identical(a$by, "AESEV")
  expect_true(all(c("by_break", "by_heading") %in% names(a)))
  copy_series_templates(st, "tflspec_v1/f_trend")
  writeLines(c("name: one", "extends: f_trend", "params:", "  population:", "    sample: SAF"), f)
  fig <- function() tfl_report_params(tfl_output("F-1", "figure", study = st, template = list(
    name = "tflspec_v1/one", by = "TRT01A")), st, sample = TRUE)$template$args$population
  expect_identical(fig(), "SAF")
})

test_that("SR1284 default: and sample: of one argument stop; a child's default replaces the sample", {
  st <- rp_study(c("  max_rows:", "    sample: 10"))
  expect_error(tfl_arg_defs(template = "tflspec_v1/one", study_dir = st),
               "tflspec_v1/one.*max_rows.*default: or sample:, not both")
})

# (the arguments a report always chooses itself: no sample, SR1299)
# ("ref": the reference group is one of the study's groups, no default and no sample, SR0833)
rp_per_report <- c("by", "population", "param", "columns", "ref")

test_that("SR1282 SR1299 every required argument of a series template has a default, a sample, or is chosen per report", {
  skip_if(!nzchar(system.file("series", package = "tflspec")), "no series")
  some <- function(v) !is.null(v) && !inherits(v, "tfl_unset") && length(v) > 0L
  missing <- character()
  for (f in list.files(system.file("series", "tflspec_v1", "templates", package = "tflspec"), "[.]yml$")) {
    nm <- sub("[.]yml$", "", f)
    # (read through extends:, as a report of it reads it)
    d <- tfl_arg_defs(template = paste0("tflspec_v1/", nm))
    bare <- d$required & !vapply(d$default, some, NA) & !vapply(d$sample, some, NA) &
      !d$name %in% rp_per_report
    missing <- c(missing, sprintf("%s: %s", nm, d$name[bare]))
  }
  expect_identical(missing, character())
})

test_that("SR1283 a report of each series template made from its samples resolves once the arguments without one are given", {
  st <- as_study(withr::local_tempdir())
  spec <- yaml::read_yaml(file.path(st, "spec", "data.yml"))
  ds <- function(nm) getExportedValue("tflspec", tolower(nm))
  # the first value an argument's choices give in this study (its first
  # source word; the data a vars() or levels() reads is the report's `from`,
  # or the subjects' for a subject data row)
  first <- function(choices, args) {
    w <- choices[[1L]]
    inner <- sub("^[a-z_]+[(](.*)[)]$", "\\1", w)
    # (levels(<var>, <data>): the data a second part names)
    parts <- trimws(strsplit(inner, ",")[[1L]])
    arg_of <- function(x) args[[sub("^from_args[(](.*)[)]$", "\\1", x)]]
    data <- if (length(parts) > 1L) {
      if (startsWith(parts[[2L]], "from_args(")) arg_of(parts[[2L]]) else parts[[2L]]
    } else if (startsWith(inner, "adsl")) "ADSL" else args$from
    inner <- parts[[1L]]
    switch(sub("[(].*$", "", w),
           populations = spec$populations[[1L]]$id,
           study_data = spec$datasets[[1L]]$dataset,
           vars = names(ds(data))[[1L]],
           levels = {
             var <- if (startsWith(inner, "from_args(")) arg_of(inner) else inner
             sort(unique(ds(data)[[var]]))[[1L]]
           },
           stop("no first value for ", w))
  }
  some <- function(v) !is.null(v) && !inherits(v, "tfl_unset") && length(v) > 0L
  stopped <- character()
  for (nm in names(ep_reports)) {
    kind <- sub("^kind: ", "", ep_reports[[nm]][[1L]])
    o <- tfl_output("X-1", kind, study = st, template = list(name = paste0("tflspec_v1/", nm)))
    full <- tfl_report_params(o, st, "full", sample = TRUE)
    d <- tfl_arg_defs(template = paste0("tflspec_v1/", nm), study_dir = st)
    args <- full$template$args
    for (i in which(d$required & !vapply(d$name, function(p) some(args[[p]]), NA))) {
      cols <- d$columns[[i]]
      args[[d$name[[i]]]] <- if (identical(d$input[[i]], "table")) {
        # (one row: its required columns)
        need <- Filter(function(cl) isTRUE(cl$required), cols)
        list(lapply(need, function(cl) first(cl$choices, args)))
      } else {
        first(d$choices[[i]], args)
      }
    }
    full$template$args <- args
    err <- tryCatch({
      tfl_template_resolve(full, study = st)
      NULL
    }, error = function(e) conditionMessage(e))
    stopped <- c(stopped, if (!is.null(err)) sprintf("%s: %s", nm, err))
  }
  expect_identical(stopped, character())
})

test_that("SR1292 a later change of the template's default does not reach a full report", {
  st <- rp_study(c("  max_rows:", "    default: 10"))
  o <- tfl_output("T-1", "table", study = st, template = list(name = "tflspec_v1/one", by = "TRT01A"))
  full <- tfl_report_params(o, st)
  f <- list.files(st, "^one[.]yml$", recursive = TRUE, full.names = TRUE)
  writeLines(sub("default: 10", "default: 20", readLines(f)), f)
  rows <- function(x) attr(tfl_template_resolve(x, study = st), "args")$max_rows
  o$template$args$population <- full$template$args$population <- "SAF"
  o$template$args$continuous <- full$template$args$continuous <- "AGE"
  expect_equal(rows(full), 10)
  expect_equal(rows(o), 20)
})

test_that("SR1294 reading and writing convert neither form", {
  o <- rp_file(rp_output("t_summary"))
  expect_identical(names(rp_file(o)$template$args), names(o$template$args))
  full <- rp_file(tfl_report_params(o))
  expect_identical(names(rp_file(full)$template$args), names(full$template$args))
})

test_that("SR1295 SR1296 SR1297 instead_of and only_with stop on values that are not the default", {
  st <- rp_study(c("  total_label:", "    only_with: total", "  max_rows:", "    instead_of: [missing_row]"))
  res <- function(...) {
    tfl_template_resolve(list(id = "T-1", kind = "table", template = list(
      name = "tflspec_v1/one", population = "SAF", by = "TRT01A", continuous = "AGE", ...)), study = st)
  }
  def <- function(p) tflspec:::.tpl_defaults("tflspec_v1/one", st)$defaults[[p]]
  expect_error(res(total_label = "All"), "total_label needs total\\. Give total too")
  expect_no_error(res(total_label = def("total_label")))
  expect_no_error(res(total = TRUE, total_label = "All"))
  expect_error(res(max_rows = 9L, missing_row = !isTRUE(def("missing_row"))),
               "max_rows takes the place of missing_row\\. Give max_rows or missing_row, not both")
  expect_no_error(res(max_rows = 9L, missing_row = def("missing_row")))
  expect_error(tfl_arg_defs(template = "tflspec_v1/one", study_dir = rp_study(
    c("  max_rows:", "    only_with: maxrows"))), "only_with: \"maxrows\" is not another argument")
})
