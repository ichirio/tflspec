# A template definition's cards over its chain (creators first, merged by
# argument; modifiers by `id:`) and its kinds (inst/spec/kinds.yml; plan
# 12.3, 12.4, 21; R/tpl_chain.R).  The test-only series tflspec_chain
# (fixtures/series/tflspec_chain); definitions that stop are written into a
# copy of it.

kd_dir <- function() normalizePath(test_path("fixtures", "series"), winslash = "/")

local_kd_series <- function(env = parent.frame()) {
  withr::local_options(tflspec.series_dir = kd_dir(), .local_envir = env)
}

local_kd_copy <- function(extra = list(), env = parent.frame()) {
  root <- withr::local_tempdir("kinds", .local_envir = env)
  d <- file.path(root, "tflspec_chain")
  dir.create(file.path(d, "templates"), recursive = TRUE)
  src <- file.path(kd_dir(), "tflspec_chain")
  file.copy(file.path(src, "series.yml"), d)
  file.copy(list.files(file.path(src, "templates"), full.names = TRUE), file.path(d, "templates"))
  for (n in names(extra)) writeLines(extra[[n]], file.path(d, "templates", paste0(n, ".yml")))
  withr::local_options(tflspec.series_dir = normalizePath(root, winslash = "/"), .local_envir = env)
  d
}

kd_fns <- function(cards) vapply(cards, function(c) tflspec:::.tpl_card_fn(c), "")

kd_cards1 <- c(
  "name: cards1", "extends: base", "content:",
  "  - plan_cells: {categorical: \"{n}\"}", "    id: cells",
  "  - plan_total: {position: last}", "    id: total",
  "  - plan_sort: {keys: [variable]}",
  "  - table_plan: {label: {label: Characteristic}}",
  "  - normalize_ard: {}")
kd_cards2 <- c(
  "name: cards2", "extends: cards1", "content:",
  "  - plan_cells: {categorical: \"{n} ({p}%)\"}", "    id: cells",
  "  - plan_total: !unset", "    id: total",
  "  - plan_col_header: {header: Group}")

test_that("SR0049 SR0054 cards: creators first and merged by argument, modifiers in chain order by `id:`", {
  local_kd_copy(list(cards1 = kd_cards1, cards2 = kd_cards2))
  d1 <- tflspec:::.tpl_def("tflspec_chain/cards1")
  expect_identical(kd_fns(d1$content),
                   c("normalize_ard", "table_plan", "plan_cells", "plan_total", "plan_sort"))
  # the creator's arguments: base's kept, cards1's added
  tp <- d1$content[[2L]]$table_plan
  expect_identical(tp$cols, "{by}")
  expect_identical(tp$rows$group, "variable")
  expect_identical(tp$label$label, "Characteristic")
  expect_identical(attr(d1, "from")$content, c("cards1", "cards1", "cards1", "cards1", "cards1"))

  d2 <- tflspec:::.tpl_def("tflspec_chain/cards2")
  # cells replaced where it was, total removed, a new modifier appended
  expect_identical(kd_fns(d2$content),
                   c("normalize_ard", "table_plan", "plan_cells", "plan_sort", "plan_col_header"))
  expect_identical(d2$content[[3L]]$plan_cells$categorical, "{n} ({p}%)")
  expect_identical(d2$content[[3L]]$id, "cells")
  expect_identical(attr(d2, "from")$content, c("cards1", "cards1", "cards2", "cards1", "cards2"))

  # the arguments reader folds the same way
  a2 <- tflspec:::.tpl_def("tflspec_chain/cards2", tags = "arg")
  expect_identical(kd_fns(a2$content), kd_fns(d2$content))

  # resolved: `id:` taken off the cards, their order kept
  o <- tfl_template_resolve(list(id = "T-1", kind = "table",
                                 template = list(name = "tflspec_chain/cards2", by = "TRT01A")))
  fns <- vapply(o$content, function(it) it$fn, "")
  expect_identical(fns[fns != "plan_labels"],
                   c("normalize_ard", "table_plan", "plan_cells", "plan_sort", "plan_col_header"))
  expect_false(any(vapply(o$content, function(it) "id" %in% names(it$args), NA)))
})

test_that("cards that stop: a creator with `id:` or `!unset`, an `!unset` of no card", {
  local_kd_copy(list(
    c_id = c("name: c_id", "extends: base", "content:", "  - table_plan: {cols: x}", "    id: tp"),
    c_unset = c("name: c_unset", "extends: base", "content:", "  - table_plan: !unset"),
    u_none = c("name: u_none", "extends: base", "content:", "  - plan_total: !unset", "    id: nope"),
    u_noid = c("name: u_noid", "extends: base", "content:", "  - plan_total: !unset")))
  expect_error(tflspec:::.tpl_def("tflspec_chain/c_id"), "creator card .* has no `id:` and no `!unset`")
  expect_error(tflspec:::.tpl_def("tflspec_chain/c_unset"), "creator card")
  expect_error(tflspec:::.tpl_def("tflspec_chain/u_none"), "no card above has id nope")
  expect_error(tflspec:::.tpl_def("tflspec_chain/u_noid"), "and it has none")
})

test_that("SR0063 a definition's kinds: the intersection of its chain's kind-bound blocks and cards", {
  local_kd_series()
  b <- tflspec:::.tpl_def("tflspec_chain/base")
  expect_identical(attr(b, "kinds"), "table")
  expect_identical(attr(b, "kind_items")$item, "content: table_plan")
  # the empty template binds no kind (and is a table when the report says none)
  e <- tflspec:::.tpl_def("tflspec_chain/empty")
  expect_identical(attr(e, "kinds"), character())
  expect_identical(nrow(attr(e, "kind_items")), 0L)
  expect_identical(tflspec:::.tpl_kind_of(e), "table")
  # the package's series: a listing by plan_listing, a figure by `figure:` or its plot's cards
  withr::local_options(tflspec.series_dir = NULL)
  expect_identical(attr(tflspec:::.tpl_def("tflspec_v1/l_records"), "kinds"), "listing")
  expect_identical(attr(tflspec:::.tpl_def("tflspec_v1/f_km_fn"), "kinds"), "figure")
  expect_identical(attr(tflspec:::.tpl_def("tflspec_v1/f_km"), "kinds"), "figure")
  expect_identical(attr(tflspec:::.tpl_def("tflspec_v1/t_summary"), "kinds"), "table")
  # a report with no kind of its own takes its template's one kind
  expect_identical(tflspec:::.tpl_kind_of(tflspec:::.tpl_def("tflspec_v1/f_km_fn")), "figure")
})

test_that("SR0719 SR0728 the shipped styles: a table with style_figure, and style_table with style_figure, stop on the kind", {
  withr::local_options(tflspec.series_dir = NULL)
  chk <- function(name, kind) {
    tflspec:::.tpl_kind_check_rows(tflspec:::.tpl_def(name), kind, "X-1", name)
  }
  # (figure_style: a table or a listing does not inherit it)
  for (kind in c("table", "listing")) {
    r <- chk("tflspec_v1/page_standard+style_figure", kind)
    expect_identical(r$level, "error")
    expect_match(r$message, paste0("the report is a ", kind, ", and its template "), fixed = TRUE)
    expect_match(r$message, "makes a figure: style_figure: figure_style: (figure)", fixed = TRUE)
  }
  expect_identical(nrow(chk("tflspec_v1/page_standard+style_figure", "figure")), 0L)
  # (the figure's cards in a template that has style_table: no one kind)
  r <- chk("tflspec_v1/page_standard+style_table+style_figure", "table")
  expect_identical(r$level, "error")
  expect_match(r$message, "no one kind", fixed = TRUE)
  expect_match(r$message, "style_table: content: plan_cells (table)", fixed = TRUE)
  expect_match(r$message, "style_figure: figure_style: (figure)", fixed = TRUE)
  # (a figure template, f_km, in a table report)
  r <- chk("tflspec_v1/f_km", "table")
  expect_identical(r$level, "error")
  expect_match(r$message, "makes a figure: ", fixed = TRUE)
})

test_that("SR0065 SR0066 SR0428 the kind stop: a report outside its template's kinds, or no kind in common", {
  local_kd_copy(list(
    mixed = c("name: mixed", "extends: base", "content:", "  - plan_listing: {type: multiline}")))
  b <- tflspec:::.tpl_def("tflspec_chain/base")
  r <- tflspec:::.tpl_kind_check_rows(b, "listing", "L-1", "tflspec_chain/base")
  expect_identical(nrow(r), 1L)
  expect_identical(r$level, "error")
  expect_identical(r$item, "tflspec_chain/base: kind")
  expect_match(r$message, "the report is a listing, and its template tflspec_chain/base makes a table: ",
               fixed = TRUE)
  expect_match(r$message, "base: content: table_plan (table)", fixed = TRUE)
  expect_identical(nrow(tflspec:::.tpl_kind_check_rows(b, "table", "T-1", "tflspec_chain/base")), 0L)
  # an empty template fits every report
  e <- tflspec:::.tpl_def("tflspec_chain/empty")
  expect_identical(nrow(tflspec:::.tpl_kind_check_rows(e, "figure", "F-1", "tflspec_chain/empty")), 0L)
  # a table's creator and a listing's: no kind in common, each named with its definition
  m <- tflspec:::.tpl_def("tflspec_chain/mixed")
  expect_identical(attr(m, "kinds"), character())
  r <- tflspec:::.tpl_kind_check_rows(m, "table", "T-1", "tflspec_chain/mixed")
  expect_match(r$message, "no one kind", fixed = TRUE)
  expect_match(r$message, "base: content: table_plan (table); mixed: content: plan_listing (listing)",
               fixed = TRUE)
})

test_that("SR0042 the check rows of a report's template: kind, dangling ids, depth", {
  local_kd_copy(c(
    list(dang = c("name: dang", "extends: base", "analysis:", "  - id: CAT", "    data: nosuch")),
    stats::setNames(lapply(1:6, function(i) c(paste0("name: d", i), paste0("extends: ", c("base", paste0("d", 1:5))[i]))),
                    paste0("d", 1:6))))
  rep <- function(name, kind = "table") {
    tflspec:::.output_from_list(list(id = "T-1", kind = kind,
                                     template = list(name = paste0("tflspec_chain/", name), by = "TRT01A")))
  }
  r <- tflspec:::.tpl_chain_check_rows(rep("base", "listing"), list(), "T-1")
  expect_identical(r$item, "tflspec_chain/base: kind")
  r <- tflspec:::.tpl_chain_check_rows(rep("dang"), list(), "T-1")
  expect_identical(r$item, "tflspec_chain/dang: analysis: CAT: data")
  expect_match(r$message, "`data: nosuch` names no data row (the data rows: adsl_sub, adae_sub).", fixed = TRUE)
  # seven definitions: a note; six: none
  r <- tflspec:::.tpl_chain_check_rows(rep("d6"), list(), "T-1")
  expect_identical(r$level, "note")
  expect_match(r$message, "base -> d1 -> d2 -> d3 -> d4 -> d5 -> d6", fixed = TRUE)
  expect_identical(nrow(tflspec:::.tpl_chain_check_rows(rep("d5"), list(), "T-1")), 0L)
})

test_that("SR0053 a card's analysis_id that names no analysis row (not when the rows make their ids)", {
  out <- list(ard = list(analysis_data = list(list(id = "adsl_sub")),
                         analyses = list(list(id = "BIGN", data = "adsl_sub"), list(id = "HR", data = "adsl_sub"))),
              content = list(tfl_item("my_note", list(analysis_id = "HR, KM")),
                             tfl_item("my_note", list(analysis_id = "BIGN"))))
  r <- tflspec:::.tpl_dangling_rows(out, "F-1", "s/t")
  expect_identical(r$item, "s/t: content: my_note: analysis_id")
  expect_match(r$message, "`analysis_id: KM` names no analysis row (the analysis rows: BIGN, HR).", fixed = TRUE)
  out$ard$analyses[[2L]]$analyses <- list(per = "variable")
  expect_identical(nrow(tflspec:::.tpl_dangling_rows(out, "F-1", "s/t")), 0L)
})

test_that("`kind:` in a definition is an old form; study_templates' kind comes from the table", {
  local_kd_copy(list(oldkind = c("name: oldkind", "kind: figure")))
  e <- tryCatch(tflspec:::.tpl_def("tflspec_chain/oldkind"), error = function(e) e)
  expect_s3_class(e, "tflspec_spec_keys")
  expect_match(conditionMessage(e), "kinds come from its blocks and cards", fixed = TRUE)
})

test_that("`style:` in a definition is an old form: a definition extends its style", {
  local_kd_copy(list(oldstyle = c("name: oldstyle", "style: tfl_standard")))
  e <- tryCatch(tflspec:::.tpl_def("tflspec_chain/oldstyle"), error = function(e) e)
  expect_s3_class(e, "tflspec_spec_keys")
  expect_match(conditionMessage(e), "write `extends: [<its page style>, <its look>]`", fixed = TRUE)
})

test_that("cards: two of one `id:` in a definition stop; an `!unset` names the card's function too", {
  local_kd_copy(list(
    dup = c("name: dup", "extends: base", "content:",
            "  - plan_sort: {keys: [a]}", "    id: s",
            "  - plan_hide: {cols: [x]}", "    id: s"),
    srt = c("name: srt", "extends: base", "content:", "  - plan_sort: {keys: [a]}", "    id: s"),
    wrongfn = c("name: wrongfn", "extends: srt", "content:", "  - plan_hide: !unset", "    id: s"),
    qual = c("name: qual", "extends: srt", "content:", "  - tflspec::plan_sort: !unset", "    id: s")))
  expect_error(tflspec:::.tpl_def("tflspec_chain/dup"), "template dup: content: two cards have id s",
               fixed = TRUE)
  expect_error(tflspec:::.tpl_def("tflspec_chain/wrongfn"),
               "`- plan_hide: !unset` names id s, and the card of that id above is a plan_sort", fixed = TRUE)
  # (`pkg::` is the same function)
  expect_identical(kd_fns(tflspec:::.tpl_def("tflspec_chain/qual")$content), "table_plan")
})

test_that("a creator written `pkg::fn` is the creator: merged by argument, first", {
  local_kd_copy(list(
    qcr = c("name: qcr", "extends: base", "content:",
            "  - plan_sort: {keys: [a]}",
            "  - tflspec::table_plan: {label: {label: X}}")))
  d <- tflspec:::.tpl_def("tflspec_chain/qcr")
  expect_identical(kd_fns(d$content), c("tflspec::table_plan", "plan_sort"))
  tp <- d$content[[1L]][["tflspec::table_plan"]]
  expect_identical(tp$cols, "{by}")
  expect_identical(tp$label$label, "X")
  expect_identical(attr(d, "from")$content, c("qcr", "qcr"))
})

test_that("a card a later definition removes binds no kind", {
  local_kd_copy(list(
    k1 = c("name: k1", "content:", "  - plan_listing: {type: multiline}",
           "  - plan_sort: {keys: [a]}", "    id: s"),
    k2 = c("name: k2", "extends: k1", "content:", "  - plan_sort: !unset", "    id: s")))
  expect_identical(attr(tflspec:::.tpl_def("tflspec_chain/k1"), "kinds"), character())
  d <- tflspec:::.tpl_def("tflspec_chain/k2")
  expect_identical(attr(d, "kinds"), "listing")
  ki <- attr(d, "kind_items")
  expect_identical(ki$definition, "k1")
  expect_identical(ki$item, "content: plan_listing")
})

test_that("SR0062 the kinds and the tabular kinds come from kinds.yml, the one table of which card is used in which kind", {
  y <- yaml::read_yaml(system.file("spec", "kinds.yml", package = "tflspec"))
  expect_identical(tflspec:::.kinds(), unlist(y$kinds))
  expect_identical(tflspec:::.kind_tabular(), c("table", "listing"))
})

test_that("a figure's analysis_id may name its ARD source table's analysis rows", {
  rd <- function(lines) {
    f <- tempfile(fileext = ".yml")
    on.exit(unlink(f))
    writeLines(lines, f)
    tfl_read_output(f)
  }
  tab <- rd(c("id: T-2", "kind: table", "label: KM",
              "template: {name: [tflspec_v1/page_standard, tflspec_v1/style_table]}", "data:", "  - id: adsl_sub", "    from: ADSL",
              "analysis:", "  - {id: KM, method: custom, data: adsl_sub, code: !r 'NULL'}",
              "  - {id: HR, method: custom, data: adsl_sub, code: !r 'NULL'}"))
  fig <- rd(c("id: F-3", "kind: figure", "label: KM",
              "template: {name: [tflspec_v1/page_standard, tflspec_v1/style_figure]}", "page: {report: {ard_source: 'table:T-2'}}"))
  ids <- tflspec:::.tpl_fig_source_ids(fig, list(), "F-3", list(`T-2` = tab))
  expect_identical(as.vector(ids), c("KM", "HR"))
  out <- list(content = list(tfl_item("ard_number", list(analysis_id = "KM")),
                             tfl_item("ard_number", list(analysis_id = "HR"))))
  expect_identical(nrow(tflspec:::.tpl_dangling_rows(out, "F-3", "s/t", ids)), 0L)
  # an id the table does not define is still a row
  out$content[[2L]]$args$analysis_id <- "HRX"
  r <- tflspec:::.tpl_dangling_rows(out, "F-3", "s/t", ids)
  expect_identical(nrow(r), 1L)
  expect_match(r$message, "`analysis_id: HRX` names no analysis row (the analysis rows: none; of T-2, the ARD it reads: KM, HR).",
               fixed = TRUE)
  # a source table the study does not have: one row of its own, none a card
  ids <- tflspec:::.tpl_fig_source_ids(fig, list(), "F-3", list())
  expect_identical(attr(ids, "missing"), "T-2")
  expect_identical(nrow(tflspec:::.tpl_dangling_rows(out, "F-3", "s/t", ids)), 0L)
})
