# `when:` on a template's cards, data rows and analysis rows, and on a
# report's own cards (plan 18, canon tfl_dev 240089e).  The templates are
# written here, in a series of their own (tflwhen), so the forms and their
# stops are tried on a table and a figure; the shipped templates' own use is
# in the last tests.

tw_params <- c(
  "params:",
  "  flag:",
  "    type: logical", "    input: pick", "    choices: fixed", "    default: true",
  "    step: content", "    tier: usual", "    description: A switch.",
  "  mode:",
  "    type: enum[a|b|c]", "    input: pick", "    choices: fixed", "    default: a",
  "    step: content", "    tier: usual", "    description: A choice.",
  "  name:",
  "    type: string", "    input: text", "    default: x",
  "    step: content", "    tier: other", "    description: A text.")

# the table template: two data rows and two analysis rows, each with a
# `when:`, and two cards; `card_when` is the written `when:` line of the
# first card (a form to try)
tw_table <- function(card_when = "when: \"{flag}\"") {
  c("name: when_t", "label: When table", tw_params,
    "derive:", "  twice: {value: \"{flag}\"}",
    "data:",
    "  - {id: d1, from: ADSL}",
    "  - {id: d2, from: ADSL, when: \"{flag}\"}",
    "  - {id: d3, from: ADSL, when: {mode: [b, c]}}",
    "analysis:",
    "  - {id: A1, method: categorical, data: d1, variables: [SEX]}",
    "  - {id: A2, method: categorical, data: d1, variables: [RACE], when: \"{flag}\"}",
    "  - {id: A3, method: categorical, data: d1, variables: [AGEGR1], when: {mode: b}}",
    "content:",
    "  - table_plan: {cols: SEX}",
    "  - plan_total:", "      position: last", paste0("    ", card_when),
    "  - plan_empty: {text: \"{name}\"}", "    when: {mode: c}",
    "page:", "  titles: ~", "  footnotes: ~")
}

# the figure template: the same, the cards a ggplot's
tw_figure <- function() {
  c("name: when_f", "label: When figure", tw_params,
    "data:",
    "  - {id: d1, from: ADTTE}",
    "  - {id: d2, from: ADTTE, when: \"{flag}\"}",
    "  - {id: d3, from: ADTTE, when: {mode: [b, c]}}",
    "analysis:",
    "  - {id: A1, method: continuous, data: d1, variables: [AVAL]}",
    "  - {id: A2, method: continuous, data: d1, variables: [CHG], when: \"{flag}\"}",
    "  - {id: A3, method: continuous, data: d1, variables: [BASE], when: {mode: b}}",
    "content:",
    "  - ggplot: {}",
    "  - geom_point: {}", "    when: \"{flag}\"",
    "  - geom_line: {}", "    when: {mode: c}",
    "  - theme_tfl: {}",
    "page:", "  titles: ~", "  footnotes: ~")
}

# a series of its own, `tflwhen`, with the given template files (named
# list: file stem -> lines); the option points tflspec at it for the test
tw_series <- function(templates, env = parent.frame()) {
  root <- withr::local_tempdir("series", .local_envir = env)
  d <- file.path(root, "tflwhen")
  dir.create(file.path(d, "templates"), recursive = TRUE)
  sy <- readLines(system.file("series", "tflspec_v1", "series.yml", package = "tflspec"),
                  encoding = "UTF-8", warn = FALSE)
  writeLines(sub("^name: tflspec_v1$", "name: tflwhen", sy), file.path(d, "series.yml"), useBytes = TRUE)
  for (nm in names(templates)) {
    writeLines(templates[[nm]], file.path(d, "templates", paste0(nm, ".yml")), useBytes = TRUE)
  }
  withr::local_options(tflspec.series_dir = normalizePath(root, winslash = "/"), .local_envir = env)
  invisible(root)
}

tw_rep <- function(name = "when_t", kind = "table", content = NULL, ...) {
  r <- list(id = "X-1", kind = kind, template = c(list(name = paste0("tflwhen/", name)), list(...)))
  if (!is.null(content)) r$content <- content
  r
}
tw_fns <- function(o) vapply(o$content, function(i) i$fn, "")
tw_ids <- function(x) unname(vapply(x, function(i) i$id %||% "", ""))
tw_np <- function(o) attr(o, "not_placed")

test_that(".card_split: the function and the reserved keys; one function only", {
  s <- tflspec:::.card_split(list(add_risktable = list(a = 1), when = "{x}"), "t")
  expect_identical(s$card, list(add_risktable = list(a = 1)))
  expect_identical(s$reserved, list(when = "{x}"))
  expect_null(tflspec:::.card_split(list(add_risktable = list(a = 1)), "t"))
  expect_null(tflspec:::.card_split("text", "t"))
  expect_error(tflspec:::.card_split(list(a = 1, b = 2, when = "{x}"), "template t: card 3"),
               "template t: card 3: a card is one function.*it has a, b")
  expect_error(tflspec:::.card_split(list(when = "{x}"), "t"), "a card is one function.*no function")
})

test_that("SR0101 when: \"{x}\" places an item when the logical param is true", {
  tw_series(list(when_t = tw_table(), when_f = tw_figure()))
  # a table: a data row, an analysis row and a card each
  on <- tfl_template_resolve(tw_rep(flag = TRUE))
  off <- tfl_template_resolve(tw_rep(flag = FALSE))
  expect_true("plan_total" %in% tw_fns(on))
  expect_false("plan_total" %in% tw_fns(off))
  expect_true("A2" %in% tw_ids(on$ard$analyses))
  expect_false("A2" %in% tw_ids(off$ard$analyses))
  expect_true("d2" %in% tw_ids(on$ard$analysis_data))
  expect_false("d2" %in% tw_ids(off$ard$analysis_data))
  # a figure: the same
  fon <- tfl_template_resolve(tw_rep("when_f", "figure", flag = TRUE))
  foff <- tfl_template_resolve(tw_rep("when_f", "figure", flag = FALSE))
  expect_true("geom_point" %in% tw_fns(fon))
  expect_false("geom_point" %in% tw_fns(foff))
  expect_true("A2" %in% tw_ids(fon$ard$analyses))
  expect_false("A2" %in% tw_ids(foff$ard$analyses))
  expect_true("d2" %in% tw_ids(fon$ard$analysis_data))
  expect_false("d2" %in% tw_ids(foff$ard$analysis_data))
})

test_that("SR0101 when: {x: value} places an item when the param equals the value (or one of a list)", {
  tw_series(list(when_t = tw_table(), when_f = tw_figure()))
  for (m in c("a", "b", "c")) {
    o <- tfl_template_resolve(tw_rep(mode = m))
    expect_identical("plan_empty" %in% tw_fns(o), m == "c", info = m)
    expect_identical("A3" %in% tw_ids(o$ard$analyses), m == "b", info = m)
    expect_identical("d3" %in% tw_ids(o$ard$analysis_data), m %in% c("b", "c"), info = m)
    f <- tfl_template_resolve(tw_rep("when_f", "figure", mode = m))
    expect_identical("geom_line" %in% tw_fns(f), m == "c", info = m)
    expect_identical("A3" %in% tw_ids(f$ard$analyses), m == "b", info = m)
    expect_identical("d3" %in% tw_ids(f$ard$analysis_data), m %in% c("b", "c"),
                     info = m)
  }
})

test_that("`when:` is taken off the items placed; nothing downstream sees it", {
  tw_series(list(when_t = tw_table(), when_f = tw_figure()))
  o <- tfl_template_resolve(tw_rep(flag = TRUE, mode = "c"))
  expect_false(any(vapply(o$content, function(i) "when" %in% names(i$args), NA)))
  expect_false(any(vapply(o$ard$analyses, function(a) "when" %in% names(a), NA)))
  expect_false(any(vapply(o$ard$analysis_data, function(a) "when" %in% names(a), NA)))
})

test_that("a bad form, a non-param and a non-logical param stop, naming the template and the item", {
  bad <- function(w, ...) {
    tw_series(list(when_t = tw_table(w)))
    tfl_template_resolve(tw_rep(...))
  }
  expect_error(bad("when: \"flag\""),
               "template tflwhen/when_t: card 2 \\(plan_total\\): when: \"flag\" is not a form of `when:`")
  expect_error(bad("when: \"{flag} and {mode}\""), "when: \"\\{flag\\} and \\{mode\\}\" is not a form")
  expect_error(bad("when: !r flag"), "template tflwhen/when_t: card 2 \\(plan_total\\): when: .* is not a form")
  expect_error(bad("when: {flag: true, mode: a}"), "when: .* is not a form")
  expect_error(bad("when: [\"{flag}\", \"{mode}\"]"), "when: .* is not a form")
  expect_error(bad("when: {mode: {a: 1}}"), "when: \\{mode: 1\\} is not a form")
  expect_error(bad("when: {nope: 1}"), "when: \\{nope: 1\\}: nope is not a param of the template")
  expect_error(bad("when: \"{nope}\""), "nope is not a param of the template")
  expect_error(bad("when: \"{mode}\""), "when: \"\\{mode\\}\" needs a logical param")
  expect_error(bad("when: \"{name}\""), "needs a logical param")
})

test_that("when: names a derive: value too (SR0104): TRUE places the item, nothing leaves it out", {
  tw_series(list(when_t = tw_table("when: \"{twice}\"")))
  expect_true("plan_total" %in% tw_fns(tfl_template_resolve(tw_rep(flag = TRUE))))
  expect_false("plan_total" %in% tw_fns(tfl_template_resolve(tw_rep(flag = FALSE))))
})

test_that("SR0104 when: a derive: value alone must be TRUE or FALSE; `{derived: value}` tests its value", {
  # (twice here is the text param `name`: "x", not a switch)
  t <- tw_table("when: \"{twice}\"")
  t[t == "  twice: {value: \"{flag}\"}"] <- "  twice: {value: \"{name}\"}"
  tw_series(list(when_t = t))
  expect_error(tfl_template_resolve(tw_rep()),
               "card 2 \\(plan_total\\): when: \"\\{twice\\}\": twice is a name of derive: and its value is not TRUE or FALSE")
  t2 <- t
  t2[grepl("when: \"\\{twice\\}\"", t2)] <- "    when: {twice: x}"
  tw_series(list(when_t = t2))
  expect_true("plan_total" %in% tw_fns(tfl_template_resolve(tw_rep())))
  t2[grepl("when: \\{twice: x\\}", t2)] <- "    when: {twice: y}"
  tw_series(list(when_t = t2))
  expect_false("plan_total" %in% tw_fns(tfl_template_resolve(tw_rep())))
})

test_that("a data row and an analysis row's bad forms stop too; a report's data row has no `when:`", {
  t <- tw_table()
  t[t == "  - {id: d2, from: ADSL, when: \"{flag}\"}"] <- "  - {id: d2, from: ADSL, when: \"{mode}\"}"
  tw_series(list(when_t = t))
  expect_error(tfl_template_resolve(tw_rep()),
               "template tflwhen/when_t: data row 2 \\(d2\\): when: \"\\{mode\\}\" needs a logical param")
  t <- tw_table()
  t[grepl("id: A3", t)] <- "  - {id: A3, method: categorical, data: d1, variables: [AGEGR1], when: {mode: b, flag: true}}"
  tw_series(list(when_t = t))
  expect_error(tfl_template_resolve(tw_rep()), "template tflwhen/when_t: analysis row 3 \\(A3\\): when: .* is not a form")
  tw_series(list(when_t = tw_table()))
  r <- tw_rep()
  r$data <- list(list(id = "d4", from = "ADSL", when = "{flag}"))
  expect_error(tfl_template_resolve(r), "a report's data row does not carry it")
})

test_that("a list param never equals; the compare is text after as.character", {
  c1 <- tflspec:::.when_read(list(n = 1L), data.frame(name = "n", type = "number"), "w")
  expect_identical(tflspec:::.when_test(c1, list(n = 1))$placed, TRUE)
  expect_identical(tflspec:::.when_test(c1, list(n = "1"))$placed, TRUE)
  expect_false(tflspec:::.when_test(c1, list(n = list(1)))$placed)
  expect_false(tflspec:::.when_test(c1, list(n = c(1, 1)))$placed)
  expect_false(tflspec:::.when_test(c1, list(n = NULL))$placed)
  c2 <- tflspec:::.when_read(list(f = TRUE), data.frame(name = "f", type = "logical"), "w")
  expect_true(tflspec:::.when_test(c2, list(f = TRUE))$placed)
  expect_false(tflspec:::.when_test(c2, list(f = FALSE))$placed)
})

test_that("not_placed lists each item left out: kind, id, position, fn, reason", {
  tw_series(list(when_t = tw_table(), when_f = tw_figure()))
  o <- tfl_template_resolve(tw_rep(flag = FALSE, mode = "a"))
  np <- tw_np(o)
  expect_s3_class(np, "data.frame")
  expect_identical(names(np), c("kind", "layer", "id", "position", "fn", "reason", "param",
                                "expect", "value"))
  expect_identical(np$layer, rep("template", 6L))
  # the condition as data (a screen words it itself)
  expect_identical(np$param, c("flag", "mode", "flag", "mode", "flag", "mode"))
  expect_identical(np$expect[[1L]], TRUE)
  expect_identical(np$expect[[2L]], c("b", "c"))
  expect_identical(np$value[[1L]], FALSE)
  expect_identical(np$value[[2L]], "a")
  expect_identical(np$kind, c("data", "data", "analysis", "analysis", "card", "card"))
  expect_identical(np$id, c("d2", "d3", "A2", "A3", NA, NA))
  expect_identical(np$position, c(2L, 3L, 2L, 3L, 2L, 3L))
  expect_identical(np$fn, c(NA, NA, NA, NA, "plan_total", "plan_empty"))
  expect_identical(np$reason, c("flag is false", "mode is not one of b, c", "flag is false",
                                "mode is not b", "flag is false", "mode is not c"))
  # nothing left out: an empty frame of the same columns
  all <- tfl_template_resolve(tw_rep(flag = TRUE, mode = "b"))
  expect_identical(names(tw_np(all)), names(np))
  expect_identical(tw_np(all)$fn, "plan_empty")
  none <- tfl_template_resolve(tw_rep(flag = TRUE, mode = "c"))
  expect_identical(nrow(tw_np(none)), 1L)
  # a figure
  f <- tfl_template_resolve(tw_rep("when_f", "figure", flag = FALSE, mode = "a"))
  expect_identical(tw_np(f)$fn, c(NA, NA, NA, NA, "geom_point", "geom_line"))
})

test_that("SR0105 a report's own card carries `when:` on the template's params", {
  tw_series(list(when_t = tw_table()))
  card <- list(plan_empty = list(text = "Nothing."), when = list(mode = "b"))
  keep <- list(plan_hide = list(cols = "SEX"), when = "{flag}")
  on <- tfl_template_resolve(tw_rep(mode = "b", content = list(card, keep)))
  off <- tfl_template_resolve(tw_rep(mode = "a", flag = FALSE, content = list(card, keep)))
  expect_identical(sum(tw_fns(on) == "plan_empty"), 1L)
  expect_identical(sum(tw_fns(on) == "plan_hide"), 1L)
  expect_identical(sum(tw_fns(off) == "plan_empty"), 0L)
  expect_identical(sum(tw_fns(off) == "plan_hide"), 0L)
  # (the report's own cards after the template's: positions are the report's)
  np <- tw_np(off)
  expect_true(all(c("plan_empty", "plan_hide") %in% np$fn))
  expect_identical(np$reason[np$position == 1L & np$fn == "plan_empty"], "mode is not b")
  # no `when:` reaches the content
  expect_false(any(vapply(on$content, function(i) "when" %in% names(i$args), NA)))
  # a bad form in a report's card stops, naming the report
  expect_error(tfl_template_resolve(tw_rep(content = list(list(plan_empty = list(text = "x"),
                                                              when = "{mode}")))),
               "report X-1 \\(template tflwhen/when_t\\): card 1 \\(plan_empty\\): when: \"\\{mode\\}\" needs a logical")
  expect_error(tfl_template_resolve(tw_rep(content = list(list(plan_empty = list(text = "x"),
                                                              plan_total = list(), when = "{flag}")))),
               "a card is one function")
})

test_that("a card without `when:` is as it was (no check of its keys here)", {
  tw_series(list(when_t = tw_table()))
  o <- tfl_template_resolve(tw_rep(flag = TRUE, mode = "a"))
  expect_identical(tw_fns(o)[1:2], c("table_plan", "plan_total"))
})

test_that("shipped templates: f_km's optional layers and t_hierarchy's Total come and go by `when:`", {
  km <- function(...) tfl_template_resolve(list(id = "F-9", kind = "figure", template = c(list(
    name = "tflspec_v1/f_km", population = "FAS", by = "TRT01P", param = "OS"), list(...))), study = list(settings = list()))
  np_of <- function(o, fn) { np <- tw_np(o); np[np$fn %in% fn, , drop = FALSE] }
  expect_true("add_risktable" %in% tw_fns(km(risktable = TRUE)))
  expect_false("add_risktable" %in% tw_fns(km(risktable = FALSE)))
  np <- np_of(km(risktable = FALSE), "add_risktable")
  expect_identical(np$reason, "risktable is false")
  expect_identical(nrow(np_of(km(risktable = TRUE), "add_risktable")), 0L)
  # the band only for a pointwise band (a value, not a logical)
  expect_true("add_confidence_interval" %in% tw_fns(km(conf_band = "pointwise")))
  expect_false("add_confidence_interval" %in% tw_fns(km(conf_band = "none")))
  expect_true("add_censor_mark" %in% tw_fns(km(censor_mark = TRUE)))
  expect_false("add_quantile" %in% tw_fns(km(median_line = FALSE)))
  hi <- function(...) tfl_template_resolve(list(id = "X", kind = "table", template = c(list(
    name = "tflspec_v1/t_hierarchy", from = "ADAE", by = "TRT01A",
    hierarchy = c("AEBODSYS", "AEDECOD")), list(...))))
  expect_true("plan_total" %in% tw_fns(hi(total = TRUE)))
  expect_false("plan_total" %in% tw_fns(hi(total = FALSE)))
  expect_identical(np_of(hi(total = FALSE), "plan_total")$reason, "total is false")
  # (the risk difference's card and analysis, off with it)
  expect_false("plan_compare" %in% tw_fns(hi(total = FALSE)))
  expect_true("plan_compare" %in% tw_fns(hi(risk_diff = TRUE, risk_diff_arms = c("Drug X", "Control"))))
})

test_that("conditions: every item that carried a `when:`, placed or not, with `placed` and `layer`", {
  tw_series(list(when_t = tw_table()))
  card <- list(plan_hide = list(cols = "SEX"), when = list(mode = c("b", "c")))
  o <- tfl_template_resolve(tw_rep(flag = TRUE, mode = "b", content = list(card)))
  cd <- attr(o, "conditions")
  expect_identical(names(cd), c("kind", "layer", "id", "position", "fn", "reason", "param",
                                "expect", "value", "placed"))
  expect_identical(cd$kind, c("data", "data", "analysis", "analysis", "card", "card", "card"))
  expect_identical(cd$layer, c(rep("template", 6L), "report"))
  expect_identical(cd$position, c(2L, 3L, 2L, 3L, 2L, 3L, 1L))
  expect_identical(cd$placed, c(TRUE, TRUE, TRUE, TRUE, TRUE, FALSE, TRUE))
  expect_identical(cd$reason, c("flag is true", "mode is one of b, c", "flag is true", "mode is b",
                                "flag is true", "mode is not c", "mode is one of b, c"))
  # the left-out rows are not_placed, without `placed`
  np <- tw_np(o)
  expect_identical(np, {
    x <- cd[!cd$placed, setdiff(names(cd), "placed")]
    rownames(x) <- NULL
    x
  })
  expect_identical(np$fn, "plan_empty")
  # a report's own card left out: layer "report"
  off <- tfl_template_resolve(tw_rep(flag = TRUE, mode = "a", content = list(card)))
  expect_identical(attr(off, "conditions")$layer[7L], "report")
  expect_identical(tw_np(off)$layer[tw_np(off)$fn %in% "plan_hide"], "report")
  # nothing carried a `when:`: empty frames of the same columns
  tw_series(list(when_t = c("name: when_t", "label: W", tw_params,
                            "data:", "  - {id: d1, from: ADSL}",
                            "content:", "  - table_plan: {cols: SEX}",
                            "page:", "  titles: ~", "  footnotes: ~")))
  none <- tfl_template_resolve(tw_rep())
  expect_identical(nrow(attr(none, "conditions")), 0L)
  expect_identical(names(attr(none, "conditions")), names(cd))
  expect_identical(nrow(tw_np(none)), 0L)
  expect_identical(names(tw_np(none)), names(np))
})

test_that("a report file's own card with `when:`: read, resolved, written back, kept, and stopped without a template", {
  tw_series(list(when_t = tw_table()))
  rep_lines <- function(mode) c("id: X-1", "kind: table",
                                paste0("template: {name: tflwhen/when_t, mode: ", mode, "}"),
                                "content:", "  - plan_empty: {text: \"Nothing.\"}",
                                "    when: {mode: b}", "  - plan_hide: {cols: SEX}",
                                "    when: \"{flag}\"")
  f <- tempfile(fileext = ".yml")
  g <- tempfile(fileext = ".yml")
  on.exit(unlink(c(f, g)), add = TRUE)
  writeLines(rep_lines("b"), f)
  o <- tfl_read_output(f)
  expect_s3_class(o$content[[1L]], "tfl_item")
  expect_identical(o$content[[1L]]$fn, "plan_empty")
  expect_identical(o$content[[1L]]$args, list(text = "Nothing."))
  expect_identical(o$content[[1L]]$when, list(mode = "b"))
  expect_identical(o$content[[2L]]$when, "{flag}")
  expect_output(print(o), "plan_empty\\(text\\) when: \\{mode: b\\}")
  # resolved: placed by the param, `when:` gone
  on <- tfl_template_resolve(o)
  expect_identical(sum(tw_fns(on) == "plan_empty"), 1L)
  expect_identical(sum(tw_fns(on) == "plan_hide"), 1L)
  expect_false(any(vapply(on$content, function(i) "when" %in% names(i), NA)))
  cn <- attr(on, "conditions")
  expect_identical(cn$layer[cn$fn %in% "plan_empty"], c("template", "report"))
  writeLines(rep_lines("a"), f)
  off <- tfl_template_resolve(tfl_read_output(f))
  expect_identical(sum(tw_fns(off) == "plan_empty"), 0L)
  np2 <- tw_np(off)
  expect_identical(np2$reason[np2$fn %in% "plan_empty"], c("mode is not c", "mode is not b"))
  expect_identical(np2$layer[np2$fn %in% "plan_empty"], c("template", "report"))
  # the same from the file's path (a raw list)
  expect_identical(sum(tw_fns(tfl_template_resolve(f)) == "plan_empty"), 0L)
  # round trip: read -> write -> read
  tfl_write_output(o, g)
  expect_true(any(grepl("when:", readLines(g), fixed = TRUE)))
  expect_identical(tfl_read_output(g)$content, o$content)
  # a card edit keeps its condition
  expect_identical(tfl_item_own(o$content[[1L]])$when, list(mode = "b"))
  expect_identical(tfl_item_own(o$content[[1L]], below = tfl_item("plan_empty", list(text = "x")))$when,
                   list(mode = "b"))
  # the same args as below: its own only when its `when:` differs from below's
  same <- tfl_item(o$content[[1L]]$fn, o$content[[1L]]$args)
  expect_identical(tfl_item_own(o$content[[1L]], below = same)$when, list(mode = "b"))
  expect_null(tfl_item_own(o$content[[1L]], below = o$content[[1L]]))
  expect_null(tfl_item_own(same, below = same))
  # tfl_item(): only the shape is checked
  expect_error(tfl_item("plan_empty", when = 3), "`when` is one text")
  expect_error(tfl_item("plan_empty", when = c("a", "b")), "`when` is one text")
  expect_null(tfl_item("plan_empty")$when)
  # a code SPEC report (its template its kind's style): stops, naming the card
  writeLines(c("id: X-2", "kind: table", "template: {name: [tflspec_v1/page_standard, tflspec_v1/style_table]}",
               "content:", "  - plan_empty: {text: x}",
               "    when: {mode: b}"), f)
  expect_error(tfl_read_output(f),
               "X-2: card 1 \\(plan_empty\\): `when:` is for a template report's own cards \\(it reads the template's params\\)\\.")
})

test_that("a card whose arguments all resolve to nothing is dropped with its id; a template below replaces it by id", {
  base <- c("name: hide_t", "label: Hide table",
            "params:", "  hide:", "    type: string", "    input: text",
            "    step: content", "    tier: other", "    description: A column to hide.",
            "content:",
            "  - table_plan: {cols: SEX}",
            "  - plan_hide: \"{hide}\"", "    id: hide",
            "  - plan_empty: {text: x}", "    id: empty",
            "page:", "  titles: ~", "  footnotes: ~")
  child <- c("name: hide_child", "label: Hide child", "extends: hide_t",
             "content:",
             "  - plan_hide: {cols: [AGE]}", "    id: hide")
  tw_series(list(hide_t = base, hide_child = child))
  o <- expect_no_error(tfl_template_resolve(tw_rep("hide_t")))
  expect_identical(tw_fns(o), c("table_plan", "plan_empty"))
  expect_false(any(vapply(o$content, function(i) "id" %in% names(i) && is.null(i$fn), NA)))
  r <- tfl_template_resolve(tw_rep("hide_child"))
  expect_identical(tw_fns(r), c("table_plan", "plan_hide", "plan_empty"))
})

# ---- a report's own cards of one verb: `when:`, `id:` and `!unset` are kept ------

test_that("a report's own cards that carry `when:`, an `id:` or `!unset` are not put together at read", {
  a <- tfl_item("plan_blanks", list(where = "between_groups"), when = list(mode = "a"))
  b <- tfl_item("plan_blanks", list(where = "none"), when = list(mode = "b"))
  expect_silent(out <- tflspec:::.plan_merge_repeats(list(a, b), "X-1", own = TRUE))
  expect_length(out, 2L)
  expect_identical(vapply(out, function(i) i$when[[1L]], ""), c("a", "b"))
  # (an id, an `!unset`: the same; a plain pair beside them is still one call)
  u <- tfl_item("plan_cells", list()); u$unset <- TRUE; u$id <- "cells"
  c1 <- tfl_item("plan_cells", list(na = "-"))
  c2 <- tfl_item("plan_cells", list(default = "{n}"))
  expect_length(tflspec:::.plan_merge_repeats(list(u, c1), "X-1", own = TRUE), 2L)
  expect_length(tflspec:::.plan_merge_repeats(list(c1, u), "X-1", own = TRUE), 2L)
  expect_message(m <- tflspec:::.plan_merge_repeats(list(u, c1, c2), "X-1", own = TRUE), "plan_cells\\(\\) called more than once")
  expect_length(m, 2L)
  expect_true(isTRUE(m[[1L]]$unset))
  expect_identical(m[[2L]]$args, list(na = "-", default = "{n}"))
  # (the fold's own repeats, not a report file's cards: put together as before)
  expect_message(tflspec:::.plan_merge_repeats(list(c1, c2), "X-1", quiet = FALSE), "called more than once")
  expect_length(tflspec:::.plan_merge_repeats(list(u, c1), "X-1", quiet = TRUE), 1L)
  # a report SPEC file's rule is the same with them: two cards of a verb that does not stack stop
  e <- tryCatch(tflspec:::.plan_merge_repeats(list(a, b), "X-1", file = "X-1.yml"), error = identity)
  expect_match(conditionMessage(e), "plan_blanks() in more than one card", fixed = TRUE)
})

test_that("a template report's two cards of a verb with `when:` read, resolve and write back by their conditions", {
  tw_series(list(when_t = tw_table()))
  f <- tempfile(fileext = ".yml")
  g <- tempfile(fileext = ".yml")
  on.exit(unlink(c(f, g)), add = TRUE)
  rep_lines <- function(mode) c("id: X-1", "kind: table",
                                paste0("template: {name: tflwhen/when_t, mode: ", mode, "}"),
                                "content:",
                                "  - plan_blanks: {where: between_groups}", "    when: {mode: a}",
                                "  - plan_blanks: {where: none}", "    when: {mode: b}")
  where_of <- function(mode) {
    writeLines(rep_lines(mode), f)
    o <- tfl_read_output(f)
    expect_length(o$content, 2L)
    r <- tfl_template_resolve(o)
    b <- Filter(function(i) identical(i$fn, "plan_blanks"), r$content)
    expect_length(b, 1L)
    b[[1L]]$args$where
  }
  expect_identical(where_of("a"), "between_groups")
  expect_identical(where_of("b"), "none")
  # (written back, both cards stay)
  writeLines(rep_lines("a"), f)
  tfl_write_output(tfl_read_output(f), g)
  expect_length(tfl_read_output(g)$content, 2L)
})

test_that("a template report's `!unset` card and its own card of the verb: the own arguments stay, either order", {
  tw_series(list(when_t = tw_table("id: tot")))
  f <- tempfile(fileext = ".yml")
  on.exit(unlink(f), add = TRUE)
  head <- c("id: X-1", "kind: table", "template: {name: tflwhen/when_t}", "content:")
  un <- c("  - plan_total: !unset", "    id: tot")
  own <- "  - plan_total: {position: first}"
  for (cards in list(c(un, own), c(own, un))) {
    writeLines(c(head, cards), f)
    r <- tfl_template_resolve(tfl_read_output(f))
    tot <- Filter(function(i) identical(i$fn, "plan_total"), r$content)
    expect_length(tot, 1L)
    expect_identical(tot[[1L]]$args$position, "first")
  }
})

test_that("a report's data row `!unset {id: x}` reads for a table and a figure, is written with its id, and removes the row", {
  tw_series(list(when_t = tw_table(), when_f = tw_figure()))
  ids_of <- function(o) tw_ids(o$ard$analysis_data)
  for (k in c("table", "figure")) {
    f <- tempfile(fileext = ".yml")
    g <- tempfile(fileext = ".yml")
    h <- tempfile(fileext = ".yml")
    on.exit(unlink(c(f, g, h)), add = TRUE)
    writeLines(c("id: X-1", paste0("kind: ", k),
                 paste0("template: {name: tflwhen/", if (k == "table") "when_t" else "when_f", "}"),
                 "data:", "  - !unset {id: d2}"), f)
    o <- tfl_read_output(f)
    expect_false("d2" %in% ids_of(tfl_template_resolve(o)), info = k)
    tfl_write_output(o, g)
    expect_true(any(grepl("id: d2", readLines(g), fixed = TRUE)), info = k)
    back <- tfl_read_output(g)
    r <- tfl_template_resolve(back)
    expect_true("d1" %in% ids_of(r), info = k)
    expect_false("d2" %in% ids_of(r), info = k)
    # (and once more: the second write is the first)
    tfl_write_output(back, h)
    expect_identical(readLines(h), readLines(g), info = k)
  }
  # an `!unset` with no id is written as it was: `!unset ''`
  expect_identical(tflspec:::.unset_out(tfl_unset()), structure("", tag = "!unset"))
})

test_that("SR1263: a named plot's own cards carry when:", {
  f <- tw_figure()
  at <- match("  - ggplot: {}", f)
  f[at + 0:5] <- c("  - p1:", "      - ggplot: {}", "      - geom_point: {}", "        when: \"{flag}\"",
                   "      - geom_line: {}", "        when: {mode: c}")
  f <- append(f, c("    when: {mode: [a, c]}", "  - wrap_plots: {plots: [p1]}"), at + 5L)
  f <- f[f != "  - theme_tfl: {}"]
  tw_series(list(when_f = f))
  o <- tfl_template_resolve(tw_rep("when_f", "figure", flag = FALSE, mode = "c"))
  code <- paste(tfl_content_code(o), collapse = "\n")
  expect_match(code, "geom_line", fixed = TRUE)
  expect_false(grepl("geom_point", code, fixed = TRUE))
  np <- tw_np(o)
  np <- np[np$kind == "layer", ]
  expect_identical(c(np$id, np$fn, np$reason), c("p1", "geom_point", "flag is false"))
  # the plot itself left out: none of its cards is read
  o <- attr(tfl_template_resolve(tw_rep("when_f", "figure", mode = "b")), "conditions")
  expect_false("layer" %in% o$kind)
})
