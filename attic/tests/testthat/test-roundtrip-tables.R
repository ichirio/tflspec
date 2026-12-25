# Moved out of tests/testthat/test-roundtrip-tables.R (attic).

# a program with each call's named arguments in one order, and its
# statements too: the sheets give a call's named arguments back in their own
# order, which is the same call (and plan_levels()' code lists, at the head,
# follow its arguments)
rt_sorted <- function(code) {
  srt <- function(e) {
    if (!is.call(e)) return(e)
    a <- as.list(e)
    args <- lapply(a[-1L], function(x) if (missing(x)) x else srt(x))
    nm <- names(args) %||% rep("", length(args))
    o <- order(nzchar(nm), nm)
    as.call(c(list(srt(a[[1L]])), args[o]))
  }
  ex <- parse(text = code, keep.source = FALSE)
  sort(vapply(ex, function(e) paste(deparse(srt(e)), collapse = "\n"), ""))
}

# ---- every table and listing template ----------------------------------------
# Expanded with its example arguments, written to YAML and read back (the
# form a study keeps it in), then through the sheets.  The program is the
# same but for the order of a call's named arguments (the shift tables'
# plan_levels() come back in the sheets' order).  Two differences
# belong to the issue's other tables and are left out of the program's
# comparison: a records table's data (pk_conc, "Data of a table") and a
# report's own `style:` (stf_t02_demog, "Shared files").
rt_open <- c(pk_conc = "data of a records table (#689, Data of a table)",
             stf_t02_demog = "a report's style: (#689, Shared files)")

test_that("every table and listing template comes back as it was expanded", {
  skip_if_not_installed("openxlsx")
  s <- tfl_read_study_spec(system.file("extdata", "spec-yaml", package = "tflspec"))
  tt <- tfl_templates()
  tt <- tt[tt$kind %in% c("table", "listing"), , drop = FALSE]
  # (the walk is not empty: tables and listings both)
  expect_true(all(c("table", "listing") %in% tt$kind))
  for (i in seq_len(nrow(tt))) {
    nm <- tt$name[i]
    ex <- tflspec:::.tpl_get(nm, "test")$example %||% tflspec:::.tpl_examples[[nm]] %||% list()
    pop <- ex$population %||% "SAF"
    ex$population <- NULL
    o <- tfl_set_report_set(tfl_output("X-1", tt$kind[i], label = nm,
                    template = list(name = nm, args = ex)), pop, s)
    e <- suppressMessages(suppressWarnings(tfl_template_to_spec(o, s)))
    f <- withr::local_tempfile(fileext = ".yml")
    tfl_write_output(e, f)
    e <- suppressMessages(tfl_read_output(f))
    # (each template makes content; the sheets say nothing aloud)
    expect_gt(length(e$content), 0L)
    sh <- expect_no_warning(suppressMessages(tfl_sheets_from_spec(s, list(`X-1` = e))), message = nm)
    to <- withr::local_tempdir()
    # (a convert writes no series copy: the study keeps the copy it had)
    copy_series_templates(to, series = "tflspec_v1")
    copy_series_from(system.file("extdata", "spec-yaml", package = "tflspec"), to)
    suppressMessages(suppressWarnings(tfl_yaml_from_sheets(sh, to, overwrite = TRUE)))
    b <- suppressMessages(suppressWarnings(tfl_read_outputs(to)))[["X-1"]]
    expect_setequal(rt_key(b$content, sorted = TRUE), rt_key(e$content, sorted = TRUE))
    expect_identical(length(b$content), length(e$content), info = nm)
    expect_false(any(grepl("does not come back|the sheets give it", sh$not_converted$reason)), info = nm)
    if (nm %in% names(rt_open)) next
    expect_identical(rt_canon(b$data), rt_canon(rt_data(e)), info = nm)
    code <- function(x, st) suppressMessages(tfl_content_code(tfl_resolve_output(x, st), pipe = "|>"))
    expect_identical(rt_sorted(code(b, tfl_read_study_spec(to))), rt_sorted(code(e, s)), info = nm)
  }
})
