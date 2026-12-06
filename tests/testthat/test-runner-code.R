# The runner of the official runs (G4, slice M): tflspec ships the base-R file
# and checks the manifest of the study's programs that goes in front of it

runner_manifest <- function() {
  list(
    root = "runs",
    study = "S-1",
    spec = "spec",
    spec_md5 = "0123456789abcdef0123456789abcdef",
    programs = list(
      ard = c("programs/ard/ard_t_demo.R", "programs/ard/ard_t_ae.R"),
      tfl = c("programs/tfl/t_demo.R", "programs/tfl/t_ae.R")),
    ard_outputs = c(ard_t_demo.R = "T-1", ard_t_ae.R = "T-2"),
    report_ids = c(`programs/tfl/t_demo.R` = "T-1",
                   `programs/tfl/t_ae.R` = "T-2"),
    needs = list(`programs/tfl/t_ae.R` = "T-1"),
    unresolved = c(`programs/tfl/t_demo.R` = "no source"),
    runs = list(list(name = "main", reports = c("T-1", "T-2"), mode = "all",
                     copy_data = FALSE, problem = ""),
                list(name = "Ard-only", reports = "T-1", mode = "ard",
                     copy_data = TRUE, problem = "T-1: no source")),
    outputs = list(`programs/tfl/t_demo.R` = "output/tfl/t_demo.rtf",
                   `programs/tfl/t_ae.R` = c("output/tfl/t_ae.rtf",
                                             "output/tfl/t_ae.pdf")),
    support = list(ard = "programs/ard/setup.R",
                   tfl = c("programs/tfl/setup.R", "spec/study.yml"),
                   all = character()),
    data = list(`programs/ard/ard_t_demo.R` = "data/adsl.csv",
                `programs/ard/ard_t_ae.R` = character()),
    data_vars = c(`data/adsl.csv` = "path_adam"),
    data_dirs = c(adam = "data/adam", sdtm = "data/sdtm", other = "data/other"),
    sources = "programs/ard/functions/f.R",
    check_code = c("programs/company_setup.R", "programs/study_user.R"),
    kind = "run",
    paths = list())
}

test_that("tfl_runner_file() is the shipped runner", {
  f <- tfl_runner_file()
  expect_true(nzchar(f))
  expect_true(file.exists(f))
})

test_that("tfl_runner_code(): the head, then the runner's lines", {
  code <- tfl_runner_code(runner_manifest())
  runner <- readLines(tfl_runner_file(), warn = FALSE, encoding = "UTF-8")
  n <- length(code) - length(runner)
  expect_gt(n, 10L)
  expect_identical(utils::tail(code, length(runner)), runner)
  head_lines <- code[seq_len(n)]
  expect_match(head_lines[[1L]], "^# ---- the study's programs")
  expect_identical(head_lines[[2L]], ".batch_root <- \"runs\"")
  expect_identical(head_lines[[3L]], ".batch_study <- \"S-1\"")
  expect_identical(head_lines[[4L]], ".batch_spec <- \"spec\"")
  expect_true(".batch_stamp <- \"0123456789abcdef0123456789abcdef\"" %in% head_lines)
  # (the study ARD's place is fixed: no field names it)
  expect_false(any(startsWith(head_lines, ".batch_ard ")))
  expect_identical(head_lines[[n]], "")
  for (nm in c("programs", "ard_outputs", "report_ids", "needs", "unresolved", "runs",
               "outputs", "support", "data", "data_vars", "data_dirs", "sources",
               "check_code", "kind", "paths")) {
    expect_true(any(startsWith(head_lines, paste0(".batch_", nm, " <- "))), nm)
  }
  # no call line: the caller adds it
  expect_false(any(grepl("^run_batch[(]", code)))
})

test_that("tfl_runner_code(): the head is the values, as R", {
  code <- tfl_runner_code(runner_manifest())
  env <- new.env()
  head_end <- which(code == "")[[1L]]
  eval(parse(text = code[seq_len(head_end)]), env)
  m <- runner_manifest()
  expect_identical(env$.batch_root, m$root)
  expect_identical(env$.batch_programs, m$programs)
  expect_identical(env$.batch_ard_outputs, m$ard_outputs)
  expect_identical(env$.batch_report_ids, m$report_ids)
  expect_identical(env$.batch_needs, m$needs)
  expect_identical(env$.batch_unresolved, m$unresolved)
  expect_identical(env$.batch_runs, m$runs)
  expect_identical(env$.batch_stamp, m$spec_md5)
  expect_identical(env$.batch_outputs, m$outputs)
  expect_identical(env$.batch_support, m$support)
  expect_identical(env$.batch_data, m$data)
  expect_identical(env$.batch_data_vars, m$data_vars)
  expect_identical(env$.batch_data_dirs, m$data_dirs)
  expect_identical(env$.batch_sources, m$sources)
  expect_identical(env$.batch_check_code, m$check_code)
  expect_identical(env$.batch_kind, "run")
  expect_identical(env$.batch_paths, list())
})

test_that("tfl_runner_code(): a preview's paths are written as R", {
  m <- runner_manifest()
  m$kind <- "preview"
  m$paths <- list(data = c(ADSL = "C:/x/adsl.rds"), output = "C:/x/out")
  code <- tfl_runner_code(m)
  env <- new.env()
  eval(parse(text = code[seq_len(which(code == "")[[1L]])]), env)
  expect_identical(env$.batch_kind, "preview")
  expect_identical(env$.batch_paths, m$paths)
  m$paths <- list(data = character())
  code <- tfl_runner_code(m)
  eval(parse(text = code[seq_len(which(code == "")[[1L]])]), env)
  expect_identical(env$.batch_paths, m$paths)
})

test_that("tfl_runner_code(): kind and paths are checked", {
  m <- runner_manifest()
  m$kind <- "other"
  expect_error(tfl_runner_code(m), "manifest[$]kind`")
  m <- runner_manifest()
  m$paths <- list(data = c(ADSL = "a.rds"))
  expect_error(tfl_runner_code(m), "manifest[$]paths`.*run")
  m$kind <- "preview"
  expect_no_error(tfl_runner_code(m))
  m$paths <- list(data = "a.rds")
  expect_error(tfl_runner_code(m), "manifest[$]paths`.*named")
  m$paths <- list(elsewhere = "a")
  expect_error(tfl_runner_code(m), "manifest[$]paths`")
  m$paths <- list(output = c("a", "b"))
  expect_error(tfl_runner_code(m), "manifest[$]paths`.*output")
})

test_that("tfl_runner_code(): a study with no programs still gives the head", {
  m <- runner_manifest()
  m$programs <- list(ard = character(), tfl = character())
  m$ard_outputs <- character()
  m$report_ids <- character()
  m$needs <- list()
  m$unresolved <- character()
  m$runs <- list()
  m$outputs <- list()
  m$data <- list()
  code <- tfl_runner_code(m)
  expect_true(".batch_report_ids <- character()" %in% code)
  expect_true(".batch_needs <- list()" %in% code)
  expect_true(".batch_runs <- list()" %in% code)
})

test_that("tfl_runner_code(): an empty element stays character()", {
  m <- runner_manifest()
  m$runs[[1L]]$reports <- character()
  m$outputs[["programs/tfl/t_demo.R"]] <- character()
  code <- tfl_runner_code(m)
  env <- new.env()
  eval(parse(text = code[seq_len(which(code == "")[[1L]])]), env)
  expect_identical(env$.batch_runs, m$runs)
  expect_identical(env$.batch_outputs, m$outputs)
  expect_identical(env$.batch_data, m$data)
})

test_that("tfl_runner_code(): two ARD programs with one file name stop", {
  m <- runner_manifest()
  m$programs$ard[[2L]] <- "programs/ard/sub/ard_t_demo.R"
  expect_error(tfl_runner_code(m), "manifest[$]programs`.*ard_t_demo")
})

test_that("tfl_runner_code(): a missing field stops, naming it", {
  for (f in names(runner_manifest())) {
    m <- runner_manifest()
    m[[f]] <- NULL
    expect_error(tfl_runner_code(m), paste0("manifest[$]", f, "`"), info = f)
  }
  expect_error(tfl_runner_code("runs"), "named list")
  expect_error(tfl_runner_code(c(runner_manifest(), list(extra = 1))),
               "manifest[$]extra`")
  # the retired `ard` (the study ARD's file) is not a field any more
  expect_error(tfl_runner_code(c(runner_manifest(), list(ard = "output/ard/ard.rds"))),
               "manifest[$]ard` is not a field of the manifest")
})

test_that("tfl_runner_code(): a field of the wrong type stops, naming it", {
  wrong <- list(
    root = 1, study = character(), spec = NA_character_, programs = list(ard = "a"),
    ard_outputs = c("T-1"), report_ids = list("T-1"), needs = "T-1",
    unresolved = c("x"),
    runs = list("T-1"), outputs = c(a = "b"), support = list(ard = "a"),
    data = 1, data_vars = c("path_adam"), data_dirs = 1, sources = NA_character_,
    check_code = list("a"), kind = "x", paths = "a", spec_md5 = 1)
  for (f in names(wrong)) {
    m <- runner_manifest()
    m[[f]] <- wrong[[f]]
    expect_error(tfl_runner_code(m), paste0("manifest[$]", f, "`"), info = f)
  }
  m <- runner_manifest()
  m$programs$tfl <- 1:2
  expect_error(tfl_runner_code(m), "manifest[$]programs`")
  m <- runner_manifest()
  m$needs[[1L]] <- 1
  expect_error(tfl_runner_code(m), "manifest[$]needs`")
  m <- runner_manifest()
  m$root <- NA_character_
  expect_error(tfl_runner_code(m), "manifest[$]root`")
})

test_that("tfl_runner_code(): the names must agree", {
  m <- runner_manifest()
  names(m$needs) <- "programs/tfl/t_other.R"
  expect_error(tfl_runner_code(m), "manifest[$]needs`.*t_other")
  m <- runner_manifest()
  names(m$unresolved) <- "programs/tfl/t_other.R"
  expect_error(tfl_runner_code(m), "manifest[$]unresolved`.*t_other")
  m <- runner_manifest()
  names(m$ard_outputs)[[1L]] <- "ard_t_other.R"
  expect_error(tfl_runner_code(m), "manifest[$]ard_outputs`.*ard_t_other")
  m <- runner_manifest()
  m$report_ids <- m$report_ids[1L]
  expect_error(tfl_runner_code(m), "manifest[$]report_ids`.*t_ae")
  m <- runner_manifest()
  m$outputs <- m$outputs[2L]
  expect_error(tfl_runner_code(m), "manifest[$]outputs`.*t_demo")
})

test_that("the runner file is base R", {
  pd <- utils::getParseData(parse(tfl_runner_file(), keep.source = TRUE))
  pkg <- unique(pd$text[pd$token == "SYMBOL_PACKAGE"])
  expect_true(all(pkg %in% c("utils", "tools", "stats")), info = toString(pkg))
  calls <- pd$text[pd$token == "SYMBOL_FUNCTION_CALL"]
  # (loadNamespace() only in session_info.txt: the versions of the packages
  # the run's programs used, read after they ran)
  expect_false(any(calls %in% c("library", "require")))
  # requireNamespace() only asks whether an optional engine is there (logrx)
  rn <- grep("requireNamespace(", readLines(tfl_runner_file()), fixed = TRUE, value = TRUE)
  expect_true(all(grepl("requireNamespace(\"logrx\"", rn, fixed = TRUE)), info = toString(rn))
  expect_false(any(grepl("^(tfl|tflspec|tflplanner)", pkg)))
  # no call of tflspec's or tflplanner's functions
  expect_false(any(grepl("^(tfl_|tflplanner)", calls)))
})

test_that("tfl_runner_code() parses", {
  expect_no_error(parse(text = tfl_runner_code(runner_manifest())))
})

test_that("tfl_runner_code(): data_dirs is named by the layout keys", {
  m <- runner_manifest()
  m$data_dirs <- c("data/adam", "data/sdtm")
  expect_error(tfl_runner_code(m), "manifest[$]data_dirs`")
})

test_that("tfl_runner_code(): the run definitions are checked for their shape only", {
  bad <- function(f, value, i = 1L) {
    m <- runner_manifest()
    m$runs[[i]][[f]] <- value
    m
  }
  # a definition with a problem is not a bad manifest: the runner refuses it
  expect_no_error(tfl_runner_code(bad("problem", "the study has no report T-9")))
  expect_no_error(tfl_runner_code(bad("mode", "weird")))
  expect_error(tfl_runner_code(bad("name", c("a", "b"))), "manifest[$]runs`.*name")
  expect_error(tfl_runner_code(bad("name", NA_character_)), "manifest[$]runs`.*name")
  expect_error(tfl_runner_code(bad("reports", 1)), "manifest[$]runs`.*reports")
  expect_error(tfl_runner_code(bad("reports", NA_character_)), "manifest[$]runs`.*reports")
  expect_error(tfl_runner_code(bad("mode", NULL)), "manifest[$]runs`.*entry 1")
  expect_error(tfl_runner_code(bad("copy_data", NA)), "manifest[$]runs`.*copy_data")
  expect_error(tfl_runner_code(bad("copy_data", "TRUE")), "manifest[$]runs`.*copy_data")
  expect_error(tfl_runner_code(bad("problem", NA_character_)), "manifest[$]runs`.*problem")
  expect_error(tfl_runner_code(bad("extra", "x")), "manifest[$]runs`.*entry 1")
  m <- runner_manifest()
  m$runs <- c(a = m$runs[1L])
  expect_error(tfl_runner_code(m), "manifest[$]runs`.*unnamed list")
  m <- runner_manifest()
  m$runs <- data.frame(name = "a")
  expect_error(tfl_runner_code(m), "manifest[$]runs`")
  # a name that needs quoting is written as R
  m <- runner_manifest()
  m$runs[[1L]]$name <- "a\"b\\c"
  code <- tfl_runner_code(m)
  env <- new.env()
  eval(parse(text = code[seq_len(which(code == "")[[1L]])]), env)
  expect_identical(env$.batch_runs[[1L]]$name, "a\"b\\c")
})

test_that("tfl_runner_code(): the head carries tflspec's table of the packages code needs", {
  code <- tfl_runner_code(runner_manifest())
  env <- new.env()
  eval(parse(text = code[seq_len(which(code == "")[[1L]])]), env)
  expect_identical(env$.batch_code_pkgs, tflspec:::.code_pkgs)
  expect_identical(env$.batch_ard_fn_pkgs, tflspec:::.ard_fn_pkgs)
  expect_identical(env$.batch_pkg_uses, tflspec:::.pkg_uses)
  x <- c("cox <- survival::coxph(f, data = d)", "cardx::ard_regression(cox, exponentiate = TRUE)",
         "cardx::ard_emmeans_mean_difference(d)", "fit(package = 'mmrm')", "my_ard_survival_x(d)")
  for (one in c(x, paste(x, collapse = "\n"))) {
    expect_identical(env$.batch_pkgs_in_code(one), tflspec:::.pkgs_in_code(one))
  }
  expect_identical(env$.batch_pkgs_in_code(x[[2L]]), "broom.helpers")
})
