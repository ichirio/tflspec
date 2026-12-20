# Moved out of tests/testthat/test-template-spec.R (attic).

ts_ard <- function() {
  saf <- adsl[adsl$SAFFL == "Y", ]
  cards::bind_ard(
    cards::ard_tabulate(saf, variables = TRT01A),
    cards::ard_summary(saf, by = TRT01A, variables = AGE),
    cards::ard_tabulate(saf, by = TRT01A, variables = c(AGEGR1, SEX)))
}

test_that("A (the template's call) = B (its items) = the items written out, as tables", {
  skip_if_not_installed("cards")
  s <- ts_study()
  ard <- ts_ard()
  o <- ts_output()
  ro <- tfl_resolve_output(o, s)
  code <- tfl_content_code(ro, pipe = "|>")
  expect_match(code, "# template demog", fixed = TRUE, all = FALSE)
  expect_match(paste(code, collapse = "\n"), "plan <- tflspec::tfl_tpl(\n  ard,\n  \"demog\",", fixed = TRUE)
  # (the code lists are the ARD's: no codelists = for a template of cards' analyses)
  expect_false(any(grepl("codelists =", code, fixed = TRUE)))
  expect_match(code, "study defaults:", fixed = TRUE, all = FALSE)
  expect_match(code, "# (own)", fixed = TRUE, all = FALSE)
  expect_false(any(grepl("table_plan(", code, fixed = TRUE)))
  e <- new.env()
  e$ard <- ard
  suppressMessages(eval(parse(text = code), envir = e))
  tab <- function(p) suppressMessages(rtfreporter::plan_apply(p, "table"))
  b <- suppressMessages(tfl_content_run(ro, ard))
  expect_identical(tab(e$plan), tab(b))
  # B written out: a code SPEC, the same table
  w <- tfl_template_to_spec(o, s)
  # (B names its style, a definition of the study's series, plan 23 STOP 2)
  expect_true(.tpl_is_style_name(w$template$name, s$dir))
  expect_null(w$template$args)
  expect_true("template:demog" %in% vapply(w$content, `[[`, "", "from"))
  expect_identical(tab(suppressMessages(tfl_content_run(tfl_resolve_output(w, s), ard))), tab(b))
  # the items, by asking for them
  items <- tfl_content_code(ro, template = "items")
  expect_match(items, "# (template demog)", fixed = TRUE, all = FALSE)
  expect_match(items, "table_plan(", fixed = TRUE, all = FALSE)
})

test_that("every template as a template SPEC: resolved as its items written out (B), the study's layers on both", {
  # about 10 s or more; CI runs it on every configuration
  skip_on_cran()
  s <- ts_study()
  # its analysis set, as data.yml defines it (a figure's subjects)
  s$data$populations <- list(list(id = "SAF", dataset = "ADSL", where = tfl_r("SAFFL == \"Y\"")))
  tp <- tfl_templates()
  for (nm in names(.tpl_examples)) {
    # (a template whose data stage is the report's: its data: steps)
    own <- if (any(vapply(.tpl_get(nm, "test")$params, function(p) isTRUE(p$hidden) &&
                            identical(p$step, "data"), NA))) {
      list(steps = list(list(step = "read", dataset = "ADTTE"), list(step = "param", value = "PFS")))
    }
    ex <- .tpl_examples[[nm]]
    # (demog's analysis set is the report's `population:`, not an argument)
    if (nm %in% c("demog", "stf_t02_demog", "summary", "disposition")) ex$population <- NULL
    o <- tfl_set_report_set(tfl_output(paste0("X-", nm), tp$kind[tp$name == nm],
                    template = list(name = nm, args = ex), data = own), "SAF", s)
    ro <- tfl_resolve_output(o, s)
    w <- tfl_template_to_spec(o, s)
    # (B names the style A folds on and writes what differs from it, plan 23
    # STOP 2: it resolves to A's calls)
    rb <- tfl_resolve_output(w, s)
    # (the same calls: each card's function and arguments; where an argument
    # came from is A's template and B's own, by design)
    # (an empty argument list compares as list(), named or not; a sequence
    # of single values, c() or list(), as the one vector the program writes;
    # an argument NULL as one not given)
    norm <- function(x) {
      if (!is.list(x) || inherits(x, "tfl_r")) return(x)
      x <- Filter(Negate(is.null), lapply(unclass(x), norm))
      if (!length(x)) return(list())
      one <- vapply(x, function(v) is.atomic(v) && length(v) == 1L, NA)
      if (is.null(names(x)) && all(one)) unlist(x) else x
    }
    calls <- function(r) lapply(r$content, function(it) list(fn = it$fn, args = norm(it$args)))
    expect_identical(calls(rb), calls(ro), info = nm)
  }
})

test_that("shift: the study's plan_stub(name, before) keeps the template's stub columns (vars)", {
  s <- ts_study()
  o <- tfl_set_report_set(tfl_output("X-shift", "table",
                  template = list(name = "shift", args = .tpl_examples$shift)), "SAF")
  st <- Filter(function(it) identical(it$fn, "plan_stub"), tfl_resolve_output(o, s)$content)
  expect_length(st, 1L)
  # (a page a parameter: the parameter in the titles, not in the stub)
  expect_identical(st[[1L]]$args$vars, "BNRIND")
  expect_false(.tpl_is_look(tfl_item("plan_stub", list(vars = "a", before = TRUE))))
  expect_true(.tpl_is_look(tfl_item("plan_stub", list(before = TRUE))))
  expect_true(.tpl_is_look(tfl_item("plan_style", list(font_size = 8))))
})
