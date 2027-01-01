# A template definition and its `extends:` chain (R/tpl_chain.R, plan 21):
# the chain read in the leaf's own series folder, folded root -> leaf.  The
# test-only series tflspec_chain (fixtures/series/tflspec_chain): base <-
# child <- grandchild, and empty.  Definitions that stop are written into a
# copy of the series here.

ch_dir <- function() normalizePath(test_path("fixtures", "series"), winslash = "/")

local_chain_series <- function(env = parent.frame()) {
  withr::local_options(tflspec.series_dir = ch_dir(), .local_envir = env)
}

# a copy of tflspec_chain in a temporary series folder, with `extra` more
# definitions (name -> lines); the option pointed at it
local_chain_copy <- function(extra = list(), env = parent.frame()) {
  root <- withr::local_tempdir("chain", .local_envir = env)
  d <- file.path(root, "tflspec_chain")
  dir.create(file.path(d, "templates"), recursive = TRUE)
  src <- file.path(ch_dir(), "tflspec_chain")
  file.copy(file.path(src, "series.yml"), d)
  file.copy(list.files(file.path(src, "templates"), full.names = TRUE), file.path(d, "templates"))
  for (n in names(extra)) writeLines(extra[[n]], file.path(d, "templates", paste0(n, ".yml")))
  withr::local_options(tflspec.series_dir = normalizePath(root, winslash = "/"), .local_envir = env)
  d
}

ch_report <- function(template, ...) {
  list(id = "T-1", kind = "table", label = "A table",
       template = c(list(name = paste0("tflspec_chain/", template)), list(...)))
}

ch_ids <- function(rows) vapply(rows, function(r) as.character(r$id), "")

test_that("SR0041 SR0045 SR0071 SR0072 SR0265 the chain is read root first; its params merge by name, a definition key by key", {
  local_chain_series()
  d <- tflspec:::.tpl_def("tflspec_chain/child")
  expect_identical(attr(d, "chain"), c("base", "child"))
  expect_identical(basename(attr(d, "file")), "child.yml")
  expect_identical(basename(attr(d, "files")), c("base.yml", "child.yml"))
  expect_identical(d$name, "child")
  expect_identical(d$label, "Child")
  expect_null(d$extends)
  # added at the end; `note: !unset` removed
  expect_identical(names(d$params), c("population", "by", "total", "heading", "extra"))
  # only a default: the parent's type and the rest stay
  expect_identical(d$params$total$type, "logical")
  expect_true(d$params$total$default)
  expect_identical(d$params$total$step, "analysis")
  # a type changed: the parent's default stays
  expect_identical(d$params$heading$type, "enum[Characteristic|Parameter]")
  expect_identical(d$params$heading$default, "Characteristic")
  from <- attr(d, "from")
  expect_identical(from$params[["population"]], "base")
  expect_identical(from$params[["total"]], "child")
  expect_identical(from$defaults[["total"]], "child")
  expect_identical(from$defaults[["heading"]], "base")
  expect_false("note" %in% names(from$params))
  # tfl_arg_defs() reads the same chain
  a <- tfl_arg_defs(template = "tflspec_chain/child")
  expect_identical(a$name, c("population", "by", "total", "heading", "extra"))
  expect_identical(a$type[a$name == "total"], "logical")
  expect_true(a$default[a$name == "total"][[1L]])
  expect_identical(a$values[a$name == "heading"][[1L]], c("Characteristic", "Parameter"))
})

test_that("SR0078 the nearest default wins; `default: !unset` stays a value", {
  local_chain_series()
  g <- tfl_arg_defs(template = "tflspec_chain/grandchild")
  expect_identical(g$default[g$name == "extra"][[1L]], "from grandchild")
  expect_identical(g$type[g$name == "extra"], "string")
  o <- tfl_template_resolve(ch_report("grandchild", by = "TRT01A"))
  expect_identical(attr(o, "args")$extra, "from grandchild")
  expect_true(attr(o, "args")$total)
  # a child's `default: !unset`: the param stays, its default none
  local_chain_copy(list(off = c("name: off", "extends: child", "params:", "  extra:", "    default: !unset")))
  x <- tflspec:::.tpl_def("tflspec_chain/off")
  expect_true("extra" %in% names(x$params))
  expect_s3_class(x$params$extra$default, "tfl_unset")
  expect_null(attr(tfl_template_resolve(ch_report("off", by = "TRT01A")), "args")$extra)
})

test_that("SR0051 SR0052 SR0048 data and analysis rows merge by id: a key rewritten, a row appended, `!unset`, `code:` whole", {
  local_chain_series()
  o <- tfl_template_resolve(ch_report("child", by = "TRT01A"))
  # adae_sub removed; adsl_sub's `where` added, its other keys kept
  expect_identical(ch_ids(o$ard$analysis_data), "adsl_sub")
  r <- o$ard$analysis_data[[1L]]
  expect_identical(r$from, "ADSL")
  expect_identical(r$population, "SAF")
  expect_identical(as.character(r$where), "AGE >= 18")
  # CAT's variables rewritten (its method kept); AGE appended
  an <- o$ard$analyses
  expect_identical(ch_ids(an), c("BIGN", "CAT", "AGE"))
  expect_identical(an[[2L]]$method, "categorical")
  expect_identical(as.character(unlist(an[[2L]]$variables)), c("SEX", "RACE"))
  expect_identical(an[[3L]]$method, "continuous")
  d <- tflspec:::.tpl_def("tflspec_chain/child")
  expect_identical(attr(d, "from")$analysis[["AGE"]], "child")
  expect_identical(attr(d, "from")$analysis[["BIGN"]], "base")
  # a row with code: replaces the row whole
  g <- tflspec:::.tpl_def("tflspec_chain/grandchild")
  expect_identical(names(g$data[[1L]]), c("id", "code"))
  expect_identical(attr(g, "from")$data[["adsl_sub"]], "grandchild")
  # `!unset` on an id no row has stops
  local_chain_copy(list(gone = c("name: gone", "extends: base", "data:", "  - !unset {id: nothere}")))
  expect_error(tflspec:::.tpl_def("tflspec_chain/gone"), "!unset \\{id: nothere\\}` names no row")
})

test_that("the same row merge for a report's data rows over the template's, `!unset` too", {
  local_chain_series()
  rep <- ch_report("base", by = "TRT01A")
  rep$data <- list(list(id = "adsl_sub", where = tfl_r("SAFFL == \"Y\"")),
                   structure(tfl_unset(), id = "adae_sub"),
                   list(id = "extra_rows", from = "ADCM"))
  o <- tfl_template_resolve(rep)
  expect_identical(ch_ids(o$ard$analysis_data), c("adsl_sub", "extra_rows"))
  expect_identical(o$ard$analysis_data[[1L]]$from, "ADSL")
  expect_identical(as.character(o$ard$analysis_data[[1L]]$where), "SAFFL == \"Y\"")
  rows <- tflspec:::.rows_over(list(list(id = "a", from = "X", where = "w")),
                               list(list(id = "a", code = tfl_r("X"))))$rows
  expect_identical(names(rows[[1L]]), c("id", "code"))
})

test_that("`default: !series` reads the study's copy of the series", {
  local_chain_series()
  expect_identical(attr(tfl_template_resolve(ch_report("child", by = "TRT01A")), "args")$population,
                   "SAF")
  st <- withr::local_tempdir("chainstudy")
  write_study_yml(st, c("study_id: CH-1"))
  to <- file.path(st, "spec", "series", "tflspec_chain")
  copy_series_templates(st, templates = "tflspec_chain/child", dir = ch_dir())
  set_series_values(st, "tflspec_chain", list(population_safety = "FAS"))
  o <- tfl_template_resolve(ch_report("child", by = "TRT01A"), study = st)
  expect_identical(attr(o, "args")$population, "FAS")
  expect_identical(attr(o, "origins")[["population"]], "series")
  # the parent is read from the copy too: none copied, it stops
  unlink(file.path(to, "templates", "base.yml"))
  expect_error(tfl_template_resolve(ch_report("child", by = "TRT01A"), study = st),
               "child extends base, and there is no .*base[.]yml")
  expect_error(tfl_template_resolve(ch_report("child", by = "TRT01A"), study = st),
               "tflspec_chain is older than this tflspec: copy the series again with tflplanner::tfl_copy_templates\\(")
  # (a package's own series: no copy to say)
  local_chain_copy(list(orphan = c("name: orphan", "extends: nothere")))
  e <- tryCatch(tflspec:::.tpl_def("tflspec_chain/orphan"), error = conditionMessage)
  expect_false(grepl("copy the series again", e, fixed = TRUE))
})

test_that("a study's copy with the old keys or no `name:` says to copy the series again", {
  st <- withr::local_tempdir("chainold")
  write_study_yml(st, c("study_id: CH-2"))
  td <- file.path(st, "spec", "series", "tflspec_chain", "templates")
  dir.create(td, recursive = TRUE)
  file.copy(file.path(ch_dir(), "tflspec_chain", "series.yml"), dirname(td))
  writeLines(c("template: oldtpl", "params: {}"), file.path(td, "oldtpl.yml"))
  writeLines(c("label: No name"), file.path(td, "noname.yml"))
  e <- expect_error(tflspec:::.tpl_def("tflspec_chain/oldtpl", st), class = "tflspec_spec_keys")
  # (all the study has not changed in one call, an old copy being old in many files; the one alone too)
  expect_match(conditionMessage(e), "copy the series again with with(tflplanner::tfl_template_status(", fixed = TRUE)
  expect_match(conditionMessage(e), "(every template the study has not changed; oldtpl alone: ", fixed = TRUE)
  expect_match(conditionMessage(e), "tflplanner::tfl_recopy_templates\\(.*tflspec_chain/oldtpl")
  call <- sub("^.*copy the series again with (.*) \\(every template.*$", "\\1", gsub("\n", " ", conditionMessage(e)))
  expect_identical(all.names(parse(text = call)[[1L]])[1:2], c("with", "::"))
  expect_error(tflspec:::.tpl_def("tflspec_chain/noname", st),
               "this copy does not: the study's copy of series tflspec_chain is older than this tflspec: copy the series again with")
})

test_that("SR0043 SR0273 a cycle stops, printing the loop; a missing parent stops, naming its file", {
  local_chain_copy(list(
    cyc_a = c("name: cyc_a", "extends: cyc_b"),
    cyc_b = c("name: cyc_b", "extends: cyc_a"),
    self = c("name: self", "extends: self"),
    orphan = c("name: orphan", "extends: nothere")))
  expect_error(tflspec:::.tpl_def("tflspec_chain/cyc_a"), "extends: goes round: cyc_a -> cyc_b -> cyc_a",
               fixed = TRUE)
  expect_error(tflspec:::.tpl_def("tflspec_chain/self"), "goes round: self -> self", fixed = TRUE)
  expect_error(tflspec:::.tpl_def("tflspec_chain/orphan"), "orphan extends nothere, and there is no .*nothere[.]yml")
  # (a parent in another series is never looked for: a series is closed)
  expect_error(tfl_arg_defs(template = "tflspec_chain/orphan"), "nothere")
})

test_that("a definition's old keys stop with the new form; its name is its file's", {
  local_chain_copy(list(
    olddef = c("name: olddef", "params:", "  x: {type: number}", "defaults:", "  x: 1"),
    oldtpl = c("template: oldtpl", "params: {}"),
    wrong = c("name: other"),
    noname = c("label: No name"),
    badext = c("name: badext", "extends: tflspec_chain/base"),
    typo = c("name: typo", "parms: {}")))
  e <- expect_error(tflspec:::.tpl_def("tflspec_chain/olddef"), class = "tflspec_spec_keys")
  expect_match(conditionMessage(e), "`defaults:` block is no longer read", fixed = TRUE)
  expect_match(conditionMessage(e), "`params: <name>: default: <value>`", fixed = TRUE)
  expect_identical(e$problems$form, "template_defaults")
  e <- expect_error(tflspec:::.tpl_def("tflspec_chain/oldtpl"), class = "tflspec_spec_keys")
  expect_match(conditionMessage(e), "write `name: <its file's name>`", fixed = TRUE)
  expect_error(tflspec:::.tpl_def("tflspec_chain/wrong"), "write `name: wrong` \\(its file's name\\), not `name: other`")
  expect_error(tflspec:::.tpl_def("tflspec_chain/noname"), "write `name: noname`")
  expect_error(tflspec:::.tpl_def("tflspec_chain/badext"), "`extends:` names the definition it extends")
  e <- expect_error(tflspec:::.tpl_def("tflspec_chain/typo"), class = "tflspec_spec_keys")
  expect_match(conditionMessage(e), "did you mean `params:`?", fixed = TRUE)
  # the old forms' table has both rows
  f <- tflspec:::.old_forms()
  expect_true(all(c("template_defaults", "template_template") %in% f$id))
})

test_that("SR0038 the empty template (its name only) reads and resolves", {
  local_chain_series()
  d <- tflspec:::.tpl_def("tflspec_chain/empty")
  expect_identical(attr(d, "chain"), "empty")
  expect_identical(unclass(d)[names(d)], list(name = "empty"))
  expect_identical(nrow(tfl_arg_defs(template = "tflspec_chain/empty")), 0L)
  o <- tfl_template_resolve(ch_report("empty"))
  expect_s3_class(o, "tfl_output")
  expect_identical(o$kind, "table")
  expect_length(o$ard$analysis_data, 0L)
  expect_length(o$content, 0L)
})

test_that("tfl_check_spec(): a param with no type (only a default, or a label and a default), typed nowhere, stops", {
  st <- withr::local_tempdir("chaincheck")
  write_study_yml(st, c("study_id: CH-2"))
  to <- file.path(st, "spec", "series", "tflspec_chain")
  dir.create(file.path(to, "templates"), recursive = TRUE)
  src <- file.path(ch_dir(), "tflspec_chain")
  file.copy(file.path(src, "series.yml"), to)
  file.copy(list.files(file.path(src, "templates"), full.names = TRUE), file.path(to, "templates"))
  writeLines(c("name: untyped", "extends: base", "params:", "  newp: {default: 3}"),
             file.path(to, "templates", "untyped.yml"))
  dir.create(file.path(st, "spec", "outputs"))
  writeLines(c("id: T-U", "kind: table", "label: Untyped",
               "template:", "  name: tflspec_chain/untyped", "  by: TRT01A"),
             file.path(st, "spec", "outputs", "T-U.yml"))
  s <- tfl_read_study_spec(st)
  r <- tflspec:::.tpl_chain_check_rows(tfl_read_output(file.path(st, "spec", "outputs", "T-U.yml")), s, "T-U")
  expect_identical(r$level, "error")
  expect_identical(r$item, "tflspec_chain/untyped: params: newp")
  expect_match(r$message, "untyped gives `newp` no `type:`", fixed = TRUE)
  # SR0427: a param with a label and a default but no type is one too
  writeLines(c("name: untyped", "extends: base", "params:", "  newp: {label: New, default: 3}"),
             file.path(to, "templates", "untyped.yml"))
  r <- tflspec:::.tpl_chain_check_rows(tfl_read_output(file.path(st, "spec", "outputs", "T-U.yml")), s, "T-U")
  expect_identical(r$level, "error")
  expect_identical(r$item, "tflspec_chain/untyped: params: newp")
  # (and tfl_check_spec() reports it)
  p <- suppressWarnings(suppressMessages(tfl_check_spec(s, adam = FALSE)))
  expect_true(any(p$level == "error" & p$item == "tflspec_chain/untyped: params: newp"))
  # a child that types it: no row
  writeLines(c("name: untyped", "extends: base", "params:", "  newp: {type: number, default: 3}"),
             file.path(to, "templates", "untyped.yml"))
  expect_identical(nrow(tflspec:::.tpl_chain_check_rows(
    tfl_read_output(file.path(st, "spec", "outputs", "T-U.yml")), s, "T-U")), 0L)
})

test_that("a page-only child of a layout is a layout; a style's chain is styles only; a layout's page is its styles' (P1)", {
  local_chain_copy(list(
    pc = c("name: pc", "extends: base", "page:", "  rtf_page: {margin_left_in: 0.5}"),
    sty = c("name: sty", "page:", "  rtf_page: {margin_left_in: 0.7}"),
    sty2 = c("name: sty2", "label: Sty2", "extends: sty"),
    lay = c("name: lay", "extends: sty2", "params:", "  population: {type: string, default: SAF}",
            "content:", "  - table_plan: {cols: TRT01A}")))
  d <- tflspec:::.tpl_def("tflspec_chain/pc")
  expect_identical(attr(d, "style"), NA_character_)
  expect_identical(d$page$rtf_page$margin_left_in, 0.5)
  # (a style that extends a style with nothing of its own is one; its
  # layout's page is the styles' it extends, folded, P1)
  s <- tflspec:::.tpl_def("tflspec_chain/sty2")
  expect_identical(attr(s, "style"), "sty2")
  expect_identical(s$page$rtf_page$margin_left_in, 0.7)
  l <- tflspec:::.tpl_def("tflspec_chain/lay")
  expect_identical(attr(l, "style"), "sty2")
  expect_identical(l$page$rtf_page$margin_left_in, 0.7)
})

test_that("SR0050 `~` is not written: the parent's value stays (label, content, derive, params, a row's key, a card's argument)", {
  local_chain_copy(list(
    t1 = c("name: t1", "extends: base", "derive:", "  lab: {if: \"{total}\", is: true, then: Yes}"),
    t2 = c("name: t2", "extends: t1", "label: ~", "content: ~", "derive: ~",
           "params:", "  note: ~", "  total: {default: ~}",
           "data:", "  - id: adae_sub", "    where: ~"),
    t3 = c("name: t3", "extends: t1", "derive:", "  lab: ~",
           "content:", "  - table_plan: {cols: ~, label: {label: X}}")))
  d1 <- tflspec:::.tpl_def("tflspec_chain/t1")
  d2 <- tflspec:::.tpl_def("tflspec_chain/t2")
  expect_identical(d2$label, "Base")
  expect_identical(d2$content, d1$content)
  expect_identical(d2$derive, d1$derive)
  expect_identical(d2$params, d1$params)
  expect_identical(attr(d2, "from")$defaults[["total"]], "base")
  expect_identical(d2$data, d1$data)
  d3 <- tflspec:::.tpl_def("tflspec_chain/t3")
  expect_identical(d3$derive, d1$derive)
  expect_identical(d3$content[[1L]]$table_plan$cols, "{by}")
  expect_identical(d3$content[[1L]]$table_plan$label$label, "X")
  # (a report's data row over its template's: the same)
  r <- tflspec:::.rows_over(list(list(id = "a", from = "ADSL", where = "X")), list(list(id = "a", where = NULL)))
  expect_identical(r$rows, list(list(id = "a", from = "ADSL", where = "X")))
})

test_that("a row's keys are read whole, not by a prefix (`$`)", {
  # `codelist:` is no `code:`: the row merges key by key
  r <- tflspec:::.rows_over(list(list(id = "a", from = "ADSL")), list(list(id = "a", codelist = "y")))
  expect_identical(r$rows, list(list(id = "a", from = "ADSL", codelist = "y")))
  # an analysis row's `data_note:` is no `data:`
  out <- list(ard = list(analysis_data = list(list(id = "adsl_sub")),
                         analyses = list(list(id = "X", data_note = "nosuch"))))
  expect_identical(nrow(tflspec:::.tpl_dangling_rows(out, "T-1", "s/t")), 0L)
})

test_that("`!unset` of a param that only has a default, and `params: !unset`: no untyped row; tfl_check_spec() runs", {
  st <- withr::local_tempdir("chainunset")
  write_study_yml(st, c("study_id: CH-3"))
  to <- file.path(st, "spec", "series", "tflspec_chain")
  dir.create(file.path(to, "templates"), recursive = TRUE)
  src <- file.path(ch_dir(), "tflspec_chain")
  file.copy(file.path(src, "series.yml"), to)
  file.copy(list.files(file.path(src, "templates"), full.names = TRUE), file.path(to, "templates"))
  writeLines(c("name: untyped", "extends: base", "params:", "  newp: {default: 3}"),
             file.path(to, "templates", "untyped.yml"))
  writeLines(c("name: gone", "extends: untyped", "params:", "  newp: !unset"),
             file.path(to, "templates", "gone.yml"))
  writeLines(c("name: allgone", "extends: untyped", "params: !unset"),
             file.path(to, "templates", "allgone.yml"))
  dir.create(file.path(st, "spec", "outputs"))
  writeLines(c("id: T-G", "kind: table", "label: Gone",
               "template:", "  name: tflspec_chain/gone", "  by: TRT01A"),
             file.path(st, "spec", "outputs", "T-G.yml"))
  s <- tfl_read_study_spec(st)
  g <- tflspec:::.tpl_def("tflspec_chain/gone", s$dir)
  expect_identical(attr(g, "untyped"), character())
  expect_identical(nrow(tflspec:::.tpl_chain_check_rows(
    tfl_read_output(file.path(st, "spec", "outputs", "T-G.yml")), s, "T-G")), 0L)
  p <- suppressWarnings(suppressMessages(tfl_check_spec(st, adam = FALSE)))
  expect_false(any(grepl("params: newp", p$item, fixed = TRUE)))
  # `params: !unset`: no param, no default's definition, none untyped
  a <- tflspec:::.tpl_def("tflspec_chain/allgone", s$dir)
  expect_null(a$params)
  expect_identical(unname(attr(a, "from")$params), character())
  expect_identical(unname(attr(a, "from")$defaults), character())
  expect_identical(attr(a, "untyped"), character())
  # a template check that stops is an error row of its report, not tfl_check_spec()'s stop
  testthat::local_mocked_bindings(.tpl_chain_check_rows = function(...) stop("boom"))
  p <- suppressWarnings(suppressMessages(tfl_check_spec(st, adam = FALSE)))
  b <- p[grepl("boom", p$message, fixed = TRUE), , drop = FALSE]
  expect_identical(nrow(b), 1L)
  expect_identical(b$level, "error")
  expect_identical(b$output_id, "T-G")
})

test_that("SR0048 `<key>: !unset` in a row removes the key: a same-id row, a new row, and `!unset {id: x}` the row", {
  local_chain_copy(list(
    mid = c("name: mid", "extends: base", "analysis:", "  - id: CAT", "    missing_row: true"),
    leaf = c("name: leaf", "extends: mid", "analysis:", "  - id: CAT", "    missing_row: !unset",
             "  - id: NEW", "    method: continuous", "    x: !unset",
             "  - !unset {id: BIGN}")))
  mid <- tflspec:::.tpl_def("tflspec_chain/mid")
  expect_identical(mid$analysis[[2L]]$missing_row, TRUE)
  d <- tflspec:::.tpl_def("tflspec_chain/leaf")
  expect_identical(ch_ids(d$analysis), c("CAT", "NEW"))
  expect_false("missing_row" %in% names(d$analysis[[1L]]))
  expect_identical(d$analysis[[1L]]$method, "categorical")
  expect_identical(as.character(unlist(d$analysis[[1L]]$variables)), "SEX")
  expect_identical(names(d$analysis[[2L]]), c("id", "method"))
  # the function, on its own
  r <- tflspec:::.rows_over(list(list(id = "a", from = "X", where = "w")),
                            list(list(id = "a", where = tfl_unset())))$rows
  expect_identical(r, list(list(id = "a", from = "X")))
})

test_that("`extends:` names its file by its exact letter case: a file that differs in case is named, not read", {
  local_chain_copy(list(kid = c("name: kid", "extends: Base")))
  expect_true("base.yml" %in% list.files(file.path(getOption("tflspec.series_dir"), "tflspec_chain", "templates")))
  e <- tryCatch(tflspec:::.tpl_def("tflspec_chain/kid"), error = identity)
  expect_s3_class(e, "error")
  expect_match(conditionMessage(e), "kid extends Base, and there is no .*Base[.]yml")
  expect_match(conditionMessage(e), "(there is base.yml: write `extends: base`)", fixed = TRUE)
  # (the exact name reads)
  local_chain_copy(list(kid = c("name: kid", "extends: base")))
  expect_identical(attr(tflspec:::.tpl_def("tflspec_chain/kid"), "chain"), c("base", "kid"))
})

test_that("several parents (canon 12-07): each parent's chain in the written order, then the definition", {
  local_chain_copy(list(
    pg = c("name: pg", "page:", "  rtf_style: {font_size_half_points: 16}"),
    look = c("name: look", "content:", "  - id: st", "    plan_style: {align_count_pct: true}"),
    look2 = c("name: look2", "extends: look"),
    two = c("name: two", "label: Two", "extends: [pg, look2]")))
  d <- tflspec:::.tpl_def("tflspec_chain/two")
  expect_identical(attr(d, "chain"), c("pg", "look", "look2", "two"))
  expect_identical(basename(attr(d, "files")), c("pg.yml", "look.yml", "look2.yml", "two.yml"))
  expect_null(d$extends)
  expect_identical(d$page$rtf_style$font_size_half_points, 16L)
  expect_identical(attr(d, "from")$content, "look")
  # (both parents are styles, and so is `two`: a style's keys only)
  expect_identical(attr(d, "style"), "two")
  # one name as before
  expect_identical(attr(tflspec:::.tpl_def("tflspec_chain/child"), "chain"), c("base", "child"))
})

test_that("SR0058: several parents whose steps overlap stop, naming the step and the two parents", {
  local_chain_copy(list(
    pg = c("name: pg", "page:", "  rtf_style: {font_size_half_points: 16}"),
    pg2 = c("name: pg2", "page:", "  rtf_page: {margin_left_in: 0.5}"),
    pg_kid = c("name: pg_kid", "label: Kid", "extends: pg"),
    cards = c("name: cards", "content:", "  - plan_style: {align_count_pct: true}"),
    cparam = c("name: cparam", "params:", "  heading: {type: string, step: content, description: A heading.}"),
    both = c("name: both", "extends: [pg, pg2]"),
    deep = c("name: deep", "extends: [cards, pg_kid, pg2]"),
    by_param = c("name: by_param", "extends: [cards, cparam]"),
    fine = c("name: fine", "extends: [pg, cparam]"),
    twice = c("name: twice", "extends: [pg, pg]"),
    round = c("name: round", "extends: [pg, round]"),
    gone = c("name: gone", "extends: [pg, nothere]")))
  expect_error(tflspec:::.tpl_def("tflspec_chain/both"),
               "both extends pg and pg2, and both set the page step", fixed = TRUE)
  # (a parent's own parents count)
  expect_error(tflspec:::.tpl_def("tflspec_chain/deep"),
               "deep extends pg_kid and pg2, and both set the page step", fixed = TRUE)
  # (a param counts in its own step)
  expect_error(tflspec:::.tpl_def("tflspec_chain/by_param"),
               "by_param extends cards and cparam, and both set the content step", fixed = TRUE)
  expect_identical(attr(tflspec:::.tpl_def("tflspec_chain/fine"), "chain"), c("pg", "cparam", "fine"))
  expect_error(tflspec:::.tpl_def("tflspec_chain/twice"), "or a list of them")
  expect_error(tflspec:::.tpl_def("tflspec_chain/round"), "goes round: round -> round", fixed = TRUE)
  expect_error(tflspec:::.tpl_def("tflspec_chain/gone"), "gone extends nothere, and there is no .*nothere[.]yml")
})

test_that("SR1187 the check reports a definition that extends two or more templates with processing", {
  st <- withr::local_tempdir("chaincheck")
  write_study_yml(st, c("study_id: CH-3"))
  to <- file.path(st, "spec", "series", "tflspec_chain")
  dir.create(file.path(to, "templates"), recursive = TRUE)
  src <- file.path(ch_dir(), "tflspec_chain")
  file.copy(file.path(src, "series.yml"), to)
  file.copy(list.files(file.path(src, "templates"), full.names = TRUE), file.path(to, "templates"))
  def <- list(
    p1 = c("name: p1", "params:", "  heading: {type: string, step: content, description: A heading.}"),
    p2 = c("name: p2", "params:", "  note: {type: string, step: analysis, description: A note.}"),
    pg = c("name: pg", "page:", "  rtf_style: {font_size_half_points: 16}"),
    cards = c("name: cards", "content:", "  - plan_style: {align_count_pct: true}"),
    two = c("name: two", "extends: [p1, p2]"),
    three = c("name: three", "extends: [p1, pg, p2]"),
    kid = c("name: kid", "extends: p1"),
    deep = c("name: deep", "extends: [kid, p2]"),
    one_style = c("name: one_style", "extends: [p1, pg]"),
    styles = c("name: styles", "extends: [pg, cards]"))
  for (n in names(def)) writeLines(def[[n]], file.path(to, "templates", paste0(n, ".yml")))
  dir.create(file.path(st, "spec", "outputs"))
  rows <- function(tpl) {
    writeLines(c("id: T-X", "kind: table", "label: X", "template:", paste0("  name: tflspec_chain/", tpl)),
               file.path(st, "spec", "outputs", "T-X.yml"))
    s <- tfl_read_study_spec(st)
    r <- tflspec:::.tpl_chain_check_rows(tfl_read_output(file.path(st, "spec", "outputs", "T-X.yml")), s, "T-X")
    r[grepl(": extends$", r$item), , drop = FALSE]
  }
  r <- rows("two")
  expect_identical(r$level, "error")
  expect_identical(r$item, "tflspec_chain/two: extends")
  expect_match(r$message, "`two` extends p1, p2, and p1 and p2 have processing", fixed = TRUE)
  expect_match(r$message, "Extend one of them", fixed = TRUE)
  # (a style between them is not counted; the parents' own parents are)
  expect_match(rows("three")$message, "and p1 and p2 have processing", fixed = TRUE)
  expect_match(rows("deep")$message, "`deep` extends kid, p2, and kid and p2 have processing", fixed = TRUE)
  # one with processing and styles, and styles only: no row
  expect_identical(nrow(rows("one_style")), 0L)
  expect_identical(nrow(rows("styles")), 0L)
  # tfl_check_spec() reports it
  rows("two")
  p <- suppressWarnings(suppressMessages(tfl_check_spec(tfl_read_study_spec(st), adam = FALSE)))
  expect_true(any(p$level == "error" & p$item == "tflspec_chain/two: extends"))
})

test_that("a definition is read once while its folder's files are the same", {
  d <- local_chain_copy()
  memo <- tflspec:::.tpl_def_memo
  rm(list = ls(memo, all.names = TRUE), envir = memo)
  n <- 0L
  make <- tflspec:::.tpl_def_make
  local_mocked_bindings(.tpl_def_make = function(...) {
    n <<- n + 1L
    make(...)
  })
  a <- tflspec:::.tpl_def("tflspec_chain/child")
  for (i in 1:3) expect_identical(tflspec:::.tpl_def("tflspec_chain/child"), a)
  expect_identical(n, 1L)
  # (a file of its folder changed: read again)
  cat("\n", file = file.path(d, "templates", "base.yml"), append = TRUE)
  expect_identical(attr(tflspec:::.tpl_def("tflspec_chain/child"), "chain"), c("base", "child"))
  expect_identical(n, 2L)
})
