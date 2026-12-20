# A report's program and its resolved form: each report resolved, each
# series and template file read and hashed once in a call, whatever the
# number of reports (tflspec#1377, CONTRIBUTING's Performance rule).  The
# package's sample data (fictional) only.

co_skip <- function() {
  skip_on_cran()
  skip_if_not_installed("haven")
}

# A study of `m` template reports of the sample data, a t_summary and a
# t_event in turn
co_study <- function(m, env = parent.frame()) {
  d <- file.path(withr::local_tempdir(.local_envir = env), "study")
  dir.create(file.path(d, "adam"), recursive = TRUE)
  for (x in c("adsl", "adae")) {
    haven::write_xpt(tflspec:::.ai_chr(getExportedValue("tflspec", x)),
                     file.path(d, "adam", paste0(x, ".xpt")))
  }
  suppressMessages(.test_study_init(d, adam = "adam", study_id = "CO-1"))
  copy_series_templates(d, series = "tflspec_v1")
  dir.create(file.path(d, "spec", "outputs"), showWarnings = FALSE)
  tpl <- list(
    c("  name: tflspec_v1/t_summary", "  population: SAF", "  by: [TRT01A]",
      "  continuous: [AGE]", "  categorical: [SEX]"),
    c("  name: tflspec_v1/t_event", "  by: [TRT01A]", "  from: ADAE",
      "  events:", "    - {id: ANYAE, label: Any TEAE}"))
  for (i in seq_len(m)) {
    id <- sprintf("T-%d", i)
    writeLines(c(paste0("id: ", id), "kind: table", "label: Subjects", "template:",
                 tpl[[(i - 1L) %% 2L + 1L]]),
               file.path(d, "spec", "outputs", paste0(id, ".yml")))
  }
  d
}

co_report <- function(o) {
  list(id = o$id, type = "table", program = paste0(o$id, ".R"), file = paste0(o$id, ".rtf"),
       output = o, ard_object = "ard")
}

# The calls to the slow steps while each report's program is made, one
# tfl_report_program() call a report: resolves (by report), series reads,
# files hashed
co_calls <- function(d) {
  ns <- asNamespace("tflspec")
  n <- list(resolve = 0L, series = 0L, md5 = 0L)
  by_id <- character()
  hashed <- character()
  resolve <- ns$.resolve_output
  series <- ns$.series_read_at_now
  md5 <- ns$.file_md5_now
  local_mocked_bindings(
    .resolve_output = function(output, ...) {
      n$resolve <<- n$resolve + 1L
      by_id <<- c(by_id, output$id)
      resolve(output, ...)
    },
    .series_read_at_now = function(...) {
      n$series <<- n$series + 1L
      series(...)
    },
    .file_md5_now = function(file) {
      n$md5 <<- n$md5 + 1L
      hashed <<- c(hashed, file)
      md5(file)
    })
  # (the md5 memo of the session: empty, so that the count starts here)
  rm(list = ls(ns$.file_md5_memo, all.names = TRUE), envir = ns$.file_md5_memo)
  st <- tfl_read_study_spec(d)
  outs <- tfl_read_outputs(d)
  progs <- lapply(outs, function(o) {
    suppressWarnings(suppressMessages(tfl_report_program(co_report(o), study = st,
                                                         shared = list(report_setup = TRUE))))
  })
  c(n, list(by_id = table(by_id), hashed = table(hashed), reports = length(outs), progs = progs))
}

test_that("guard: a report's program resolves the report once, whatever the number of reports (#1377)", {
  co_skip()
  skip_if_not_installed("rtfreporter")
  c2 <- co_calls(co_study(2L))
  c6 <- co_calls(co_study(6L))
  # (each report resolved once in its call, though its data, content and
  # page parts each ask for it)
  expect_true(all(c2$by_id == 1L))
  expect_true(all(c6$by_id == 1L))
  expect_identical(length(c6$by_id), 6L)
  # (a series read at most a few times a report, the same each report)
  expect_lte(c6$series, 3L * c2$series)
  # (each file hashed once in the session while it is as it was: as many
  # hashes for 6 reports as for 2)
  expect_true(all(c6$hashed == 1L))
  expect_identical(c6$md5, c2$md5)
})

test_that("a kept value is not used once the call is over: a template changed between calls is read again (#1377)", {
  co_skip()
  d <- co_study(1L)
  st <- tfl_read_study_spec(d)
  o <- tfl_read_outputs(d)[["T-1"]]
  r1 <- suppressWarnings(suppressMessages(tfl_resolve_output(o, st)))
  f <- file.path(d, "spec", "series", "tflspec_v1", "templates", "t_summary.yml")
  a1 <- tfl_arg_defs(template = "tflspec_v1/t_summary", study_dir = d)
  y <- readLines(f)
  at <- grep("^    default: ADSL$", y)[1L]
  expect_false(is.na(at))
  y[at] <- "    default: ADAE"
  writeLines(y, f)
  # (its definition, its arguments' table and the report as resolved: new)
  a2 <- tfl_arg_defs(template = "tflspec_v1/t_summary", study_dir = d)
  expect_identical(a2$default[[match("from", a2$name)]], "ADAE")
  expect_identical(a1$default[[match("from", a1$name)]], "ADSL")
  r2 <- suppressWarnings(suppressMessages(tfl_resolve_output(o, st)))
  expect_false(identical(r1, r2))
  # (the same call twice, the files as they are: the same report)
  r3 <- suppressWarnings(suppressMessages(tfl_resolve_output(o, st)))
  expect_identical(r2, r3)
})

test_that("guard: the sheets' cells are checked a value of a column at a time, not cell by cell (#1377)", {
  n <- 0L
  val <- tflspec:::.ard_spec_value
  local_mocked_bindings(.ard_spec_value = function(...) {
    n <<- n + 1L
    val(...)
  })
  sheet <- function(k) {
    data.frame(output_id = sprintf("T-%d", seq_len(k)), column = "c1",
               rel_width = rep(c("2", "3"), length.out = k), hide = "FALSE",
               stringsAsFactors = FALSE)
  }
  n <- 0L
  s10 <- tfl_table_spec(columns = sheet(10L))
  n10 <- n
  n <- 0L
  s100 <- tfl_table_spec(columns = sheet(100L))
  expect_identical(n, n10)
  expect_identical(s100$columns$rel_width[1:10], s10$columns$rel_width)
  # (a cell that is not what its column takes is still its own problem, by row)
  bad <- sheet(4L)
  bad$rel_width[c(2L, 4L)] <- "wide"
  bad$hide[4L] <- "maybe"
  p <- tflspec:::.table_spec_problems(list(columns = bad))$problems
  expect_identical(p$field, c("rel_width", "rel_width", "hide"))
  expect_identical(nrow(unique(p[c("output_id", "field")])), 3L)
})

test_that("guard: the bridge checks the table sheets once a call, not once a report (#1377)", {
  skip_on_cran()
  n <- 0L
  chk <- tflspec:::.table_spec_problems
  local_mocked_bindings(.table_spec_problems = function(...) {
    n <<- n + 1L
    chk(...)
  })
  # (the sample study's own-content table, written k times)
  conv <- function(k) {
    d <- file.path(withr::local_tempdir(), "study")
    file.copy(system.file("extdata", "spec-yaml", package = "tflspec"), dirname(d), recursive = TRUE)
    file.rename(file.path(dirname(d), "spec-yaml"), d)
    f <- file.path(d, "outputs", "T-14-1-1.yml")
    y <- readLines(f)
    for (i in seq_len(k - 1L)) {
      writeLines(sub("^id: T-14-1-1$", sprintf("id: T-%d", i), y), file.path(d, "outputs", sprintf("T-%d.yml", i)))
    }
    sh <- suppressWarnings(suppressMessages(tfl_sheets_from_yaml(d)))
    n <<- 0L
    suppressWarnings(suppressMessages(tfl_yaml_from_sheets(sh, file.path(d, "back"), overwrite = TRUE)))
    expect_length(list.files(file.path(d, "back"), "^T-.*[.]yml$", recursive = TRUE), k)
    n
  }
  n2 <- conv(2L)
  n6 <- conv(6L)
  expect_identical(n6, n2)
})
