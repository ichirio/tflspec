# A rule of a template's check: may name `marks:`, the fields a screen marks
# (the one to change first, the missing or conflicting one after it), apart
# from `args:` (one of them is enough).  It does not change the check.

chm_rules <- function() {
  dir <- system.file("series", "tflspec_v1", "templates", package = "tflspec")
  files <- list.files(dir, "[.]yml$", full.names = TRUE)
  out <- list()
  for (f in files) {
    nm <- sub("[.]yml$", "", basename(f))
    chk <- tflspec:::.tpl_def_read(f, tflspec:::.series_handlers())$check
    for (i in seq_along(chk)) out[[length(out) + 1L]] <- c(list(template = nm, item = i), chk[[i]])
  }
  out
}

test_that("SR1509 every rule of a shipped template has marks: or args:, and each name is an argument", {
  rules <- chm_rules()
  expect_gt(length(rules), 20L)
  for (r in rules) {
    at <- sprintf("%s item %d", r$template, r$item)
    nm <- unlist(c(r$marks, r$args), use.names = FALSE)
    expect_true(length(nm) > 0L, info = at)
    params <- tfl_arg_defs(template = paste0("tflspec_v1/", r$template))$name
    expect_true(all(nm %in% params), info = paste(at, ": ", paste(setdiff(nm, params), collapse = ", ")))
    # (args: is one of them enough; they are marked too)
    if (!is.null(r$marks)) expect_true(all(unlist(r$args) %in% unlist(r$marks)), info = at)
  }
})

test_that("SR1509 only the rules where one of the fields is enough keep a group in args:", {
  groups <- Filter(function(r) length(r$args) > 1L, chm_rules())
  got <- vapply(groups, function(r) paste0(r$template, ": ", paste(unlist(r$args), collapse = "+")), "")
  expect_setequal(got, c("t_summary: continuous+categorical", "f_rate_plot: row_var+events"))
})

chm_run <- function(check, env = list(), params = names(env), unset = character()) {
  env <- tflspec:::.tr_derive(NULL, env, params, "t/x", character())
  tflspec:::.tr_check(check, env, params, character(), "t/x", "who()", unset = unset)
}

test_that("SR1509 marks: is a key of a check item; a name that is no param stops as args: does", {
  fail <- list(value = "{a}")
  expect_error(chm_run(list(list(fail = fail, message = "m", marks = list("nope", "a"))), list(a = TRUE)),
               "item 1: marks names nope, which is not a param of the template", fixed = TRUE)
  expect_error(chm_run(list(list(fail = fail, message = "m", marks = list(1))), list(a = TRUE)),
               "item 1: marks lists the template's params")
  expect_error(chm_run(list(list(fail = fail, message = "m", why = 1)), list(a = TRUE)),
               "its keys: fail, message, args, marks")
  # (a param that a template below unsets stays allowed)
  expect_error(chm_run(list(list(fail = fail, message = "m", marks = list("z", "a"))), list(a = TRUE), unset = "z"),
               "^who\\(\\): t/x: m$")
})

test_that("SR1509 marks: does not change the check: the message, the stop, the pass", {
  fail <- list("if" = "{a}", then = TRUE)
  for (mk in list(NULL, list("a", "b"))) {
    chk <- list(list(fail = fail, message = "a with b: {b}.", marks = mk))
    e <- tryCatch(chm_run(chk, list(a = TRUE, b = "Q")), error = identity)
    expect_identical(conditionMessage(e), "who(): t/x: a with b: Q.")
    expect_false(inherits(e, "tflspec_template_args_missing"))
    expect_null(chm_run(chk, list(a = FALSE, b = "Q")))
  }
  # (marks alone never make the fields "missing": only args: does, and only when all of them are empty)
  chk <- list(list(fail = list(value = "{a}"), message = "m", marks = list("b", "c")))
  e <- tryCatch(chm_run(chk, list(a = TRUE, b = NULL, c = NULL)), error = identity)
  expect_false(inherits(e, "tflspec_template_args_missing"))
  chk <- list(list(fail = list(value = "{a}"), message = "m", args = list("b"), marks = list("a", "b")))
  e <- tryCatch(chm_run(chk, list(a = TRUE, b = NULL)), error = identity)
  expect_s3_class(e, "tflspec_template_args_missing")
  expect_identical(e$args, "b")
})

chm_stop <- function(tpl, kind = "table", ...) {
  tryCatch(tfl_template_resolve(list(id = "T-1", kind = kind, template = c(list(name = tpl), list(...)))),
           error = identity)
}

test_that("SR1509 a conflict between two fields is a plain stop, never the 'give one of these' stop", {
  conflicts <- list(
    chm_stop("tflspec_v1/t_response", population = "SAF", param = "AVAL", by = "TRT01A", from = "ADRS",
             strata = "SEX", test = "chisq"),
    chm_stop("tflspec_v1/t_response", population = "SAF", param = "AVAL", by = "TRT01A", from = "ADRS",
             strata = "SEX", stats = "rate"),
    chm_stop("tflspec_v1/t_hierarchy", population = "SAF", by = c("TRT01A", "SEX"), ref_group = "Placebo",
             hierarchy = c("AEBODSYS", "AEDECOD"), from = "ADAE"),
    chm_stop("tflspec_v1/f_rate_plot", kind = "figure", population = "SAF", row_var = "AEBODSYS",
             events = list(list(label = "Any", where = "TRUE"))))
  for (e in conflicts) {
    expect_s3_class(e, "error")
    expect_false(inherits(e, "tflspec_template_args_missing"))
  }
  expect_match(conditionMessage(conflicts[[1]]), "strata is used by the Cochran-Mantel-Haenszel test only", fixed = TRUE)
})

test_that("SR1509 a field a rule needs and the report leaves out is still the note to fill it in", {
  e <- chm_stop("tflspec_v1/t_response", population = "SAF", param = "AVAL", by = "TRT01A", from = "ADRS",
                stats = c("rate", "diff"))
  expect_s3_class(e, "tflspec_template_args_missing")
  expect_identical(e$args, "ref_group")
  e <- chm_stop("tflspec_v1/t_summary", population = "SAF", by = "TRT01A")
  expect_s3_class(e, "tflspec_template_args_missing")
  expect_setequal(e$args, c("continuous", "categorical"))
})

chm_sample <- function(tpl, kind = "table", extra = list()) {
  st <- withr::local_tempdir("chm", .local_envir = parent.frame())
  writeLines(c("spec_version: 3", "study_id: STUDY-CHM"), file.path(st, "study.yml"))
  copy_series_templates(st, paste0("tflspec_v1/", tpl))
  f <- list.files(st, paste0("^", tpl, "[.]yml$"), recursive = TRUE, full.names = TRUE)
  writeLines(c("name: one", paste0("extends: ", tpl), "params:", "  ref_group:", "    sample: Placebo"),
             file.path(dirname(f), "one.yml"))
  o <- tfl_output("T-1", kind, study = st, template = c(list(name = "tflspec_v1/one", by = "TRT01A"), extra))
  tfl_report_params(o, st, "full", sample = TRUE)$template$args
}

test_that("SR1509 the sample form of a report writes ref_group when compare is given", {
  for (tpl in c("t_response", "t_survival", "f_km", "t_hierarchy", "t_event")) {
    a <- chm_sample(tpl, if (tpl == "f_km") "figure" else "table", list(compare = "Drug X"))
    expect_identical(a$ref_group, "Placebo", info = tpl)
    expect_identical(a$compare, "Drug X", info = tpl)
  }
})

test_that("SR1509 t_hierarchy's and t_event's rules mark the field to change first, then the other", {
  hier <- function(tpl = "t_hierarchy", ...) {
    extra <- if (tpl == "t_hierarchy") list(hierarchy = c("AEBODSYS", "AEDECOD")) else
      list(events = list(list(id = "A", label = "Any", where = tfl_r("TRUE"))))
    do.call(chm_stop, c(list(paste0("tflspec_v1/", tpl), population = "SAF", from = "ADAE"), extra, list(...)))
  }
  marked <- function(e, text) {
    expect_s3_class(e, "tflspec_template_refused")
    expect_match(conditionMessage(e), text, fixed = TRUE)
    e$args
  }
  # (two by variables with ref_group: change by first)
  expect_identical(marked(hier(by = c("TRT01A", "SEX"), ref_group = "Placebo"), "ref_group takes one by variable"),
                   c("by", "ref_group"))
  expect_identical(marked(hier("t_event", by = c("TRT01A", "SEX"), ref_group = "Placebo"), "ref_group takes one by variable"),
                   c("by", "ref_group"))
  # (a conflict of two layouts)
  expect_identical(marked(hier(by = "TRT01A", ref_group = "Placebo", worst_var = "AESEV"), "two layouts"),
                   c("ref_group", "worst_var"))
  expect_identical(marked(hier(by = "TRT01A", event_count = TRUE, worst_var = "AESEV"), "event_count and worst_var"),
                   c("event_count", "worst_var"))
  expect_identical(marked(hier(by = "TRT01A", event_count = TRUE, ref_group = "Placebo"), "event_count and ref_group"),
                   c("event_count", "ref_group"))
  # (a field that asks for ref_group: the one written first, the missing one after it)
  expect_identical(marked(hier(by = "TRT01A", compare = "Drug X"), "compare needs ref_group"), c("compare", "ref_group"))
  expect_identical(marked(hier(by = "TRT01A", sort_by = "risk_diff"), "sort_by risk_diff"), c("sort_by", "ref_group"))
  expect_identical(marked(hier(by = "TRT01A", min_diff = 5), "min_diff is a risk difference"), c("min_diff", "ref_group"))
  # (sort_column that its sort order does not use)
  expect_identical(marked(hier(by = "TRT01A", sort_by = "levels", sort_column = "Drug X"), "sort_column picks"),
                   c("sort_column", "sort_by"))
})
