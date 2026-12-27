# What a function's `...` is (inst/dict/dots.csv, data-raw/dict/dots.R,
# tflspec#1075 item 6): one row per function of the dictionary with `...`,
# its kinds proposed from the code and the help and confirmed by a person,
# and the checks that act on a confirmed kind.

# the rows the checks read, for one test (`rows`: the file's columns)
with_dots_rows <- function(rows, code) {
  old <- .dict_dots_store$rows
  on.exit(assign("rows", old, envir = .dict_dots_store))
  assign("rows", rows, envir = .dict_dots_store)
  force(code)
}

dots_row <- function(package, fn, kind, status = "confirmed") {
  data.frame(package = package, fn = fn, kind = kind, receivers = "", status = status, note = "",
             stringsAsFactors = FALSE)
}

test_that("SR0961 each function of the dictionary with `...` has one row of known kinds", {
  skip_on_cran()
  d <- .dict_dots_file()
  expect_named(d, c("package", "fn", "kind", "receivers", "status", "note"))
  expect_false(anyDuplicated(paste(d$package, d$fn)) > 0L)
  expect_true(all(d$status %in% c("auto", "confirmed")))
  kinds <- strsplit(d$kind, "|", fixed = TRUE)
  expect_true(all(unlist(kinds) %in% .dots_kinds))
  expect_true(all(lengths(kinds) >= 1L))
  # receivers only where they are passed on
  expect_true(all(!nzchar(d$receivers) | grepl("forwards", d$kind, fixed = TRUE)))
  # every installed function of the scope with `...` has its row, and
  # (absent is not ignored) a function without one has none
  fm <- .dict_formals()
  with_dots <- unique(paste(fm$package, fm$fn)[fm$has_dots])
  without <- setdiff(unique(paste(fm$package, fm$fn)), with_dots)
  expect_identical(setdiff(with_dots, paste(d$package, d$fn)), character())
  auto <- d$status == "auto"
  # at a package's oldest supported version a function that gained `...`
  # later has no `...` yet (inst/dict/arg_changes.csv, as test-dict-drift.R)
  ch <- .dict_arg_changes_file()
  ch <- ch[ch$arg == "..." & ch$change == "added", , drop = FALSE]
  at_min <- vapply(seq_len(nrow(ch)), function(i) {
    requireNamespace(ch$package[i], quietly = TRUE) &&
      utils::packageVersion(ch$package[i]) == ch$min_version[i]
  }, NA)
  later <- paste(ch$package, ch$fn)[at_min]
  expect_identical(setdiff(intersect(without, paste(d$package, d$fn)[auto]), later), character())
})

test_that("SR0962 the proposal reads the body, check_dots_*() and the help", {
  b <- .dict_dots_body
  expect_identical(b(function(x, ...) stats::median(x, ...))$kinds, "forwards")
  expect_identical(b(function(x, ...) stats::median(x, ...))$receivers, "median")
  expect_identical(b(function(...) list(...))$kinds, "reads")
  expect_identical(b(function(...) c(...))$kinds, "variadic")
  expect_identical(b(function(...) ...length())$kinds, "variadic")
  # never named: not used
  expect_identical(b(function(x, ...) x)$kinds, "ignored")
  # a check decides over the calls
  expect_identical(b(function(x, ...) {
    rlang::check_dots_empty()
    stats::median(x, ...)
  })$kinds, "ignored")
  expect_identical(b(function(x, ...) {
    rlang::check_dots_used()
    x
  })$kinds, "ignored")
  # a default passes them on too
  expect_identical(b(function(x, control = list(...), ...) x)$kinds, "reads")
  # a generic: its methods
  g <- function(x, ...) UseMethod("g")
  expect_identical(b(g)$receivers, "(S3 methods)")
  # the help's words
  expect_identical(.dict_dots_rd_kinds("Not used: an argument not named above is an error."), "ignored")
  expect_identical(.dict_dots_rd_kinds("These dots are for future extensions and must be empty."), "ignored")
  expect_identical(.dict_dots_rd_kinds("Arguments passed on to discrete_scale"), "forwards")
  expect_identical(.dict_dots_rd_kinds("Named values."), NULL)
})

test_that("SR0962 a confirmed row is never overwritten by the proposal", {
  old <- rbind(dots_row("p", "f", "variadic"), dots_row("p", "g", "reads", "auto"),
               dots_row("p", "gone", "reads", "auto"), dots_row("p", "kept", "ignored"))
  old$note[1L] <- "a person looked"
  new <- rbind(dots_row("p", "f", "forwards", "auto"), dots_row("p", "g", "forwards", "auto"),
               dots_row("p", "h", "unknown", "auto"))
  m <- .dict_dots_merge(old, new)
  expect_identical(m$fn, c("f", "g", "h", "kept"))
  expect_identical(m$kind, c("variadic", "forwards", "unknown", "ignored"))
  expect_identical(m$status, c("confirmed", "auto", "auto", "confirmed"))
  expect_identical(m$note[1L], "a person looked")
})

test_that("SR0963 only a confirmed kind is acted on", {
  rows <- rbind(dots_row("p", "f", "variadic"), dots_row("p", "g", "variadic", "auto"),
                dots_row("p", "h", "reads|forwards"), dots_row("p", "m.data.frame", "ignored"),
                dots_row("p", "m", "forwards"))
  expect_identical(.dots_kind("p::f", rows = rows), "variadic")
  expect_identical(.dots_kind("p::g", rows = rows), character())
  expect_identical(.dots_kind("p::h", rows = rows), c("reads", "forwards"))
  expect_identical(.dots_kind("f", package = "p", rows = rows), "variadic")
  # a generic: its data.frame method's row first, when the check reads
  # the method's formals; else its own
  expect_identical(.dots_kind("p::m", method = TRUE, rows = rows), "ignored")
  expect_identical(.dots_kind("p::m", rows = rows), "forwards")
  expect_identical(.dots_kind("p::none", rows = rows), character())
})

test_that("SR0963 a card's name its function does not use is an error naming the function", {
  # rtf_style(): `...` confirmed ignored (its code stops on another name)
  p <- tfl_schema_check(tfl_item("rtf_style", list(font_size_half_points = 18L, nope = 1L)))
  expect_identical(p$arg, "nope")
  expect_identical(p$level, "error")
  expect_match(p$message, "rtf_style has no argument `nope` and takes no other", fixed = TRUE)
  # as an auto row (no person looked): the check as before, a warning
  d <- .dict_dots_file()
  d$status[d$package == "rtfreporter" & d$fn == "rtf_style"] <- "auto"
  with_dots_rows(d, {
    p <- tfl_schema_check(tfl_item("rtf_style", list(nope = 1L)))
    expect_identical(p$level, "warning")
    expect_match(p$message, "rtf_style has no argument `nope`", fixed = TRUE)
  })
  # variadic: the name is a value, not an unknown argument
  d$kind[d$package == "rtfreporter" & d$fn == "rtf_style"] <- "variadic"
  d$status[d$package == "rtfreporter" & d$fn == "rtf_style"] <- "confirmed"
  with_dots_rows(d, {
    expect_identical(nrow(tfl_schema_check(tfl_item("rtf_style", list(nope = 1L)))), 0L)
  })
})

test_that("SR0963 an analysis's keys by the kind of its function's `...`", {
  skip_if_not_installed("cardx")
  # a generic's keys are its own formals': its method's kind does not
  # take them away (ard_survival_survfit's data.frame method is confirmed)
  expect_true(.analysis_item_keys("cardx::ard_survival_survfit")$any)
  # ard_aod_wald_test(): confirmed ignored, so no other key
  expect_false(.analysis_item_keys("cardx::ard_aod_wald_test")$any)
  d <- .dict_dots_file()
  hit <- d$package == "cardx" & d$fn == "ard_aod_wald_test"
  d$status[hit] <- "auto"
  with_dots_rows(d, expect_true(.analysis_item_keys("cardx::ard_aod_wald_test")$any))
  d$status[hit] <- "confirmed"
  d$kind[hit] <- "variadic"
  with_dots_rows(d, expect_true(.analysis_item_keys("cardx::ard_aod_wald_test")$any))
})

test_that("SR0963 conf.typ on ard_survival_survfit stops, naming conf.typ", {
  skip_if_not_installed("cardx")
  skip_if_not_installed("survival")
  row <- list(method = "cardx::ard_survival_survfit", population_id = "SAF", dataset = "ADTTE",
              args = "y = \"survival::Surv(AVAL, 1 - CNSR)\", conf.typ = \"log\"")
  expect_error(exact_spec(row), "conf.typ", fixed = TRUE)
})

test_that("SR0963 an ARD row's argument by the kind of the function's `...`", {
  skip_if_not_installed("cardx")
  skip_if_not_installed("survival")
  row <- list(method = "cardx::ard_survival_survfit", population_id = "SAF", dataset = "ADTTE",
              args = "y = \"survival::Surv(AVAL, 1 - CNSR)\", times = 30, conf.typ = \"log\"")
  # ard_survival_survfit()'s data.frame method: confirmed ignored -- the
  # name it does not have is an error naming the row, the function and it
  expect_error(exact_spec(row), "ard_survival_survfit() has no argument `conf.typ`", fixed = TRUE)
  expect_error(exact_spec(row), "T / A", fixed = TRUE)
  d <- .dict_dots_file()
  hit <- d$package == "cardx" & d$fn == "ard_survival_survfit.data.frame"
  # unconfirmed: passed on, as before (no row of passed_args.csv: not judged)
  d$status[hit] <- "auto"
  with_dots_rows(d, expect_no_warning(exact_spec(row)))
  # variadic: any name
  d$status[hit] <- "confirmed"
  d$kind[hit] <- "variadic"
  with_dots_rows(d, expect_no_warning(exact_spec(row)))
  # reads: the catalog's names are known, another is not
  d$kind[hit] <- "reads"
  with_dots_rows(d, expect_warning(exact_spec(row), "no argument `conf.typ`", fixed = TRUE))
  with_dots_rows(d, expect_warning(exact_spec(row), "read by name", fixed = TRUE))
})
