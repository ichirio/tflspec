# The text of a field is a name, a word, text or R: a function a field names is
# looked up, never evaluated, and a name field holds a name (spec: a field's
# kind, R/field_text.R).  Each trace test puts a call of file.create() into
# the field and the file must not be there afterwards.

ft_trace <- function() file.path(tempdir(), "TRACE_field_text")
ft_payload <- function(how = c("call", "assign")) {
  how <- match.arg(how)
  if (how == "call") sprintf('file.create("%s")', ft_trace()) else sprintf('ard_x <- file.create("%s")', ft_trace())
}

test_that("a function a field names is looked up by its name, and nothing else is evaluated", {
  unlink(ft_trace())
  expect_true(is.function(.fn_lookup("base::paste")))
  expect_true(is.function(.fn_lookup("paste")))
  expect_true(is.function(.fn_lookup("cards::ard_summary")))
  expect_null(.fn_lookup("no_such_function_anywhere"))
  for (how in c("call", "assign")) {
    expect_null(.fn_lookup(ft_payload(how)))
    expect_null(.method_fun(ft_payload(how)))
    expect_identical(.data_arg(ft_payload(how), function(x) FALSE), "data")
    expect_false(.takes_fmt_fun(ft_payload(how)))
    .post_problem(ft_payload(how))
  }
  # (a name that is a call in disguise)
  for (bad in c("(file.create)", "base::file.create(\"x\")", "a b", "pkg::", "::f", "f(x)")) {
    expect_false(.fn_ref_ok(bad), info = bad)
  }
  expect_false(file.exists(ft_trace()))
})

test_that("every column of an ARD definition's sheets has a kind", {
  for (sheet in names(.ard_spec_sheets)) {
    expect_identical(sort(names(.ard_field_kinds[[sheet]])), sort(.ard_spec_sheets[[sheet]]), info = sheet)
  }
  expect_true(all(unlist(.ard_field_kinds) %in% c("id", "name", "names", "fn", "r", "text", "words")))
  expect_setequal(names(.ard_field_kinds), names(tfl_ard_spec_template()))
})

# the analysis row of a one-analysis ARD definition (helper-ard-exact.R)
ft_spec <- function(sheet = "analyses", col = NULL, value = NULL) {
  sp <- unclass(exact_spec(list(population_id = "SAF", method = "continuous", by = "TRT01A",
                                variables = "AGE", dataset = "ADSL")))
  S <- .ard_spec_sheets
  if (sheet == "analysis_data") {
    row <- list(output_id = "T", data_id = "d1", from = "ADSL", population_id = "SAF")
    sp$analysis_data <- as.data.frame(lapply(stats::setNames(S$analysis_data, S$analysis_data),
                                             function(cn) as.character(row[[cn]] %||% NA)), stringsAsFactors = FALSE)
    sp$analyses$dataset <- NA_character_
    sp$analyses$population_id <- NA_character_
    sp$analyses$data <- "d1"
  }
  if (!is.null(col) && col %in% names(sp[[sheet]])) sp[[sheet]][1L, col] <- value
  sp
}

# (the fields that name columns are R where a person writes them -- a column
# selection -- so a call there goes into the program; tfl_spec_r_exprs() lists
# them, a call as an error, for whoever takes a spec from somebody else)
ft_columns <- list(analysis_data = c("keep", "distinct"), analyses = c("by", "strata", "variables"))

test_that("a call in a name field stops the definition, or is not R in its program; nothing runs", {
  skip_if_not_installed("cards")
  for (sheet in c("analyses", "analysis_data", "datasets", "populations")) {
    kinds <- .ard_field_kinds[[sheet]]
    for (col in setdiff(names(kinds)[kinds %in% c("id", "name", "names", "fn")], ft_columns[[sheet]])) {
      for (how in c("call", "assign")) {
        unlink(ft_trace())
        sp <- ft_spec(sheet, col, ft_payload(how))
        code <- tryCatch(suppressWarnings(suppressMessages(tfl_ard_code(tfl_ard_spec(sp), save = FALSE))),
                         error = function(e) NULL)
        # (in a program only as text or in a comment)
        if (!is.null(code)) {
          expect_false("file.create" %in% all.names(parse(text = unlist(code))), info = paste(sheet, col, how))
        }
        expect_false(file.exists(ft_trace()), info = paste(sheet, col, how))
      }
    }
  }
})

test_that("a call in any field that names columns is a row with an error in tfl_spec_r_exprs()", {
  for (sheet in names(ft_columns)) for (col in ft_columns[[sheet]]) for (how in c("call", "assign")) {
    d <- withr::local_tempdir()
    data <- list(id = "adae_sub", from = "ADAE", population = "SAF")
    ana <- list(id = "A1", method = "continuous", data = "adae_sub", variables = "AGE")
    if (sheet == "analysis_data") data[[col]] <- ft_payload(how) else ana[[col]] <- ft_payload(how)
    yaml::write_yaml(list(id = "T-1", kind = "table", template = list(name = "tflspec_v1/t_summary"),
                          label = "Fictional summary", data = list(data), analysis = list(ana)),
                     file.path(d, "T-1.yml"))
    r <- tfl_spec_r_exprs(d)
    hit <- r[r$kind == "column" & endsWith(r$item, paste0("$", col)), ]
    expect_identical(nrow(hit), 1L, info = paste(col, how))
    expect_false(anyNA(hit$error), info = paste(col, how))
  }
})

test_that("a field of R is not run by reading the definition or writing its program", {
  skip_if_not_installed("cards")
  for (sheet in c("analyses", "analysis_data", "datasets", "populations")) {
    kinds <- .ard_field_kinds[[sheet]]
    for (col in names(kinds)[kinds %in% c("r", "text", "words")]) {
      unlink(ft_trace())
      sp <- ft_spec(sheet, col, ft_payload("call"))
      spec <- tryCatch(suppressWarnings(suppressMessages(tfl_ard_spec(sp))), error = function(e) NULL)
      if (!is.null(spec)) {
        try(suppressWarnings(suppressMessages(tfl_ard_code(spec, save = FALSE))), silent = TRUE)
      }
      expect_false(file.exists(ft_trace()), info = paste(sheet, col))
    }
  }
})

test_that("tfl_spec_r_exprs() gives the fields that name columns as rows, a call in one as an error", {
  d <- withr::local_tempdir()
  y <- c("id: T-1", "kind: table", "template: {name: tflspec_v1/t_summary}", "label: Fictional summary",
         "data:", "  - id: adae_sub", "    from: ADAE", "    keep: 'AEBODSYS | file.create(\"x\")'",
         "analysis:",
         "  - {id: A1, method: continuous, data: adae_sub, variables: [AGE, BMIBL], by: TRT01A}",
         "  - {id: A2, method: continuous, data: adae_sub, variables: 'file.create(\"x\")', strata: SEX}")
  writeLines(y, file.path(d, "T-1.yml"))
  r <- tfl_spec_r_exprs(d)
  col <- r[r$kind == "column", ]
  good <- col[is.na(col$error), ]
  expect_true(all(c("analysis$A1$variables", "analysis$A1$by", "analysis$A2$strata") %in% good$item))
  expect_true(all(vapply(good$expr, function(e) all(vapply(e, is.name, NA)), NA)))
  bad <- col[!is.na(col$error), ]
  expect_setequal(bad$item, c("data$adae_sub$keep", "analysis$A2$variables"))
  expect_true(all(vapply(bad$expr, is.null, NA)))
  expect_match(bad$error[1L], "only a plain name|only plain column names")
})

test_that("tfl_spec_r_exprs(resolved = TRUE) reads what a template takes from its arguments, where it lands", {
  skip_on_cran()
  src <- system.file("sample", "DMY-001-SAMPLE", package = "tflspec")
  skip_if(!nzchar(src))
  d <- file.path(withr::local_tempdir(), "st")
  dir.create(dirname(d), showWarnings = FALSE)
  file.copy(src, dirname(d), recursive = TRUE)
  file.rename(file.path(dirname(d), "DMY-001-SAMPLE"), d)
  f <- file.path(d, "spec", "outputs", "14.1.6.yml")
  trace <- ft_trace()
  unlink(trace)
  y <- readLines(f, encoding = "UTF-8")
  y <- sub("^  where: ~", sprintf("  where: 'file.create(\"%s\") | TRUE'", trace), y)
  y <- sub("^  by: TRT01P", sprintf("  by: 'file.create(\"%s\")'", trace), y)
  writeLines(y, f, useBytes = TRUE)
  st <- tfl_read_study_spec(d)
  o <- tfl_read_output(f)
  written <- tfl_spec_r_exprs(o, study = st)
  expect_false(any(grepl("file.create", written$text)))
  both <- tfl_spec_r_exprs(o, study = st, resolved = TRUE)
  hit <- both[grepl("file.create", both$text), ]
  expect_true(any(hit$kind == "field" & hit$item == "data$adsl_sub$where"))
  expect_true(any(hit$kind == "column" & !is.na(hit$error)))
  expect_false(file.exists(trace))
  # a report that cannot be resolved is a row, not a pass
  bad <- tfl_read_output(f)
  bad$template$name <- "tflspec_v1/no_such_template"
  r <- tfl_spec_r_exprs(bad, study = st, resolved = TRUE)
  expect_true(any(r$kind == "unreadable" & grepl("could not be resolved", r$error)))
})

test_that("a name field written with !r is R, not a name row", {
  d <- withr::local_tempdir()
  writeLines(c("id: T-1", "kind: table", "template: {name: tflspec_v1/t_summary}", "label: Fictional summary",
               "data:", "  - id: adae_sub", "    from: ADAE",
               "analysis:",
               "  - {id: A1, method: continuous, data: adae_sub, variables: !r starts_with(\"AE\")}"),
             file.path(d, "T-1.yml"))
  r <- tfl_spec_r_exprs(d)
  expect_false(any(r$kind == "column" & grepl("variables", r$item)))
  expect_true(any(r$kind == "r" & grepl("starts_with", r$text)))
})

test_that("a function registered with the study is looked up by its bare name, as before", {
  assign("ard_fld_test_own", function(data, by = NULL) data, envir = globalenv())
  withr::defer(rm("ard_fld_test_own", envir = globalenv()))
  expect_true(is.function(.fn_lookup("ard_fld_test_own")))
  expect_true(is.function(.method_fun("ard_fld_test_own")))
  expect_null(.fn_lookup("no_such_fld_fn"))
  expect_null(.fn_lookup("file.create(\"x\")"))
})

test_that("every param of every shipped template, with those of what it extends, is seen by its declared kind; a map's names too", {
  skip_on_cran()
  root <- withr::local_tempdir()
  d <- ep_study(root)
  st <- tfl_read_study_spec(d)
  payload <- "file.create(\"TRACE_every_param\")"
  n <- 0L
  for (nm in names(ep_reports)) {
    ps <- tryCatch(.tpl_def(paste0("tflspec_v1/", nm), d)$params, error = function(e) NULL)
    if (is.null(ps)) next
    base <- readLines(file.path(d, "spec", "outputs", paste0("X-", nm, ".yml")), encoding = "UTF-8")
    for (p in names(ps)) {
      ty <- if (is.list(ps[[p]])) ps[[p]]$type
      ty <- if (is.character(ty) && length(ty) == 1L) ty else ""
      scalar_kind <- ty %in% c("number", "integer", "logical", "boolean") || grepl("^enum\\[[^]]*\\]$", ty)
      forms <- c(sprintf("  %s: '%s'", p, payload),
                 if (grepl("^map", ty)) sprintf("  %s: {'%s': x}", p, payload))
      for (line in forms) {
        y <- base
        at <- grep(sprintf("^  %s:", p), y)
        if (length(at)) y <- y[-at]
        i <- grep("^template:", y)
        y <- append(y, line, after = i + 1L)
        f <- file.path(root, "one.yml")
        writeLines(y, f, useBytes = TRUE)
        r <- suppressMessages(suppressWarnings(tfl_spec_r_exprs(f, study = st)))
        hit <- r[grepl("file.create", r$text, fixed = TRUE) | grepl("file.create", r$error, fixed = TRUE), ]
        info <- paste(nm, p, ty, line)
        if (scalar_kind && !grepl("^map", ty)) {
          expect_true(any(hit$kind == "param"), info = info)
        } else {
          expect_true(nrow(hit) > 0L || any(r$kind == "unreadable"), info = info)
        }
        n <- n + 1L
      }
    }
  }
  expect_gt(n, 100L)
})

test_that("a function the template itself calls is the template's; what is given to it is read", {
  e <- quote(tfl_code_labels(file.create("x"), 1) + dplyr::mutate(a) + function(z, w = 2) z[, 1])
  r <- .r_exprs_neutral(e, own = c("tfl_code_labels", "dplyr::mutate"))
  expect_equal(r, quote(c(file.create("x"), 1) + c(a) + function(z, w = 2) z[, 1]))
})

test_that("a pkg::name the template writes as a value is the template's", {
  expect_equal(.r_exprs_neutral(quote(f(ggplot2::.pt, other::x)), own = "ggplot2::.pt"), quote(f(0, other::x)))
})
