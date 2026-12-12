# A value with a quote or a backslash in a template's argument is written
# into the generated code escaped: the code parses and holds the value as it
# was given (tflspec#1179, E1)

# The R code a template expanded to: its `where`, `derive`, `code`, `post`
# and `steps` fields and every `!r` value
qc_code <- function(x, nm = "") {
  if (is.list(x)) {
    return(unlist(Map(function(el, n) qc_code(el, n), unclass(x), names(x) %||% rep("", length(x))),
                  use.names = FALSE))
  }
  if (is.character(x) && (inherits(x, "tfl_r") || nm %in% c("where", "derive", "code", "post", "steps"))) {
    return(as.character(x))
  }
  character()
}

# The string constants of some R code
qc_strings <- function(e) {
  if (is.character(e)) return(e)
  if (is.call(e) || is.expression(e)) return(unlist(lapply(as.list(e), qc_strings)))
  character()
}

# The code of the template parses, and the value is one of its strings
qc_expect <- function(name, args, value) {
  x <- tfl_template_expand(name, args)
  code <- qc_code(x)
  lits <- character()
  for (s in code) {
    # (an argument list, `a = 1, b = 2`, is code inside a call)
    e <- tryCatch(parse(text = s), error = function(err) {
      tryCatch(parse(text = paste0("f(", s, ")")), error = function(err2) {
        fail(sprintf("%s: code does not parse for %s: %s", name, encodeString(value), s))
        NULL
      })
    })
    lits <- c(lits, qc_strings(e))
  }
  expect_true(value %in% lits, info = paste(name, encodeString(value)))
}

qc_values <- c("A\"B", "A\\B", "A\"\\\\B\\")

test_that("the quoting helper escapes a quote and a backslash", {
  for (v in qc_values) {
    expect_identical(eval(parse(text = q(v))), v)
  }
  expect_identical(q(c("a", NA)), c("\"a\"", "NA"))
  expect_identical(q("A\tB\nC"), "\"A\\tB\\nC\"")
  expect_identical(q(1.5), "\"1.5\"")
})

test_that("the quoting helper writes a letter beyond ASCII so that R reads it back", {
  v <- c("\u30c6\u30b9\u30c8 \"a\"", "caf\u00e9\\", "\U0001F600", "plain")
  # (where R runs in UTF-8 the letter stays as it is: the code stays readable)
  if (isTRUE(l10n_info()[["UTF-8"]])) expect_identical(q(v[1L]), "\"\u30c6\u30b9\u30c8 \\\"a\\\"\"")
  for (s in v) expect_identical(eval(parse(text = q(s), encoding = "UTF-8")), s)
  # (elsewhere it is \u escaped, never base R's <U+30C6>)
  a <- vapply(v, .q_ascii, "", USE.NAMES = FALSE)
  expect_identical(a[1:3], c("\"\\u30c6\\u30b9\\u30c8 \\\"a\\\"\"", "\"caf\\u00e9\\\\\"",
                             "\"\\U0001f600\""))
  expect_false(any(grepl("<U+", a, fixed = TRUE)))
  for (i in seq_along(v)) expect_identical(eval(parse(text = a[i])), v[i])
})

test_that("ancova writes the parameter, visit, reference arm and arm variable quoted", {
  for (v in qc_values) {
    qc_expect("ancova", list(population = "SAF", data = "ADVS", param = v, visit = v, ref = v), v)
  }
})

test_that("lab_abnormal writes the levels, parameters and normal value quoted", {
  for (v in qc_values) {
    qc_expect("lab_abnormal", list(population = "SAF", levels = c(v, "HIGH"), params = v,
                                   baseline_normal = TRUE, baseline_value = v), v)
  }
})

test_that("pk_conc writes the row and BLQ labels quoted", {
  for (v in qc_values) {
    qc_expect("pk_conc", list(population = "SAF", blq = "BLQFL == \"Y\"", summary_label = v,
                              blq_label = v, subject = v), v)
  }
})

test_that("shift writes the missing and Total labels, levels and parameter names quoted", {
  for (v in qc_values) {
    qc_expect("shift", list(population = "SAF", missing_label = v, total_label = v), v)
    qc_expect("shift", list(population = "SAF", worst = c(v, "HIGH"),
                            worst_by = stats::setNames(list("LOW, HIGH"), v)), v)
    qc_expect("lab_shift", list(population = "SAF", visit = v, params = v), v)
  }
})

test_that("ae_eair, ae_max_grade and km_table write their labels quoted", {
  for (v in qc_values) {
    qc_expect("ae_eair", list(population = "SAF", overall = v), v)
    qc_expect("ae_max_grade", list(population = "SAF", grade_levels = c(v, "2"), overall = v), v)
    qc_expect("km_table", list(by_levels = c("A", "B"), median_label = v, time_prefix = v), v)
  }
})

test_that("param_change and orr write the parameters, visits and responders quoted", {
  for (v in qc_values) {
    qc_expect("param_change", list(population = "SAF", data = "ADLB", by = "TRT01A", params = v, visits = v), v)
    qc_expect("orr", list(population = "SAF", responders = v, param = v, ci_method = v), v)
  }
})

test_that("the missing-level code and the copy hints quote what they are given", {
  for (v in qc_values) {
    code <- .tpl_demog_missing_code("adsl_sub", c(v, "SEX"), label = v)
    expect_true(v %in% qc_strings(parse(text = code)))
    expect_true(v %in% qc_strings(parse(text = .tpl_missing_level_code("adsl_sub", c(v, "SEX")))))
    expect_true(v %in% qc_strings(parse(text = .study_copy_hint(v, v))))
    hint <- sub("^.* again with ", "", .study_series_copy_hint(v, v, template = v))
    expect_true(v %in% qc_strings(parse(text = hint)))
  }
})

test_that("normal values give the same code as before", {
  x <- tfl_template_expand("ancova", list(population = "SAF", data = "ADVS", param = "SYSBP",
                                          visit = "CYCLE 2 DAY 1", ref = "Drug Y"))
  expect_identical(as.character(x$ard$analysis_data[[2L]]$where),
                   "PARAMCD == \"SYSBP\" & AVISIT == \"CYCLE 2 DAY 1\"")
  expect_match(x$ard$analyses[[3L]]$code, "ref <- \"Drug Y\"", fixed = TRUE)
})
