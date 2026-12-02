# A page configuration is a page set: complete for the page step (the
# settings and the fixed lines of the four bands in two blocks, `first` and
# `last`); the page step reads it, the study's page (`page: defaults:`,
# what it changes over every set), the template, the report and what is
# forced over it (canon 11-29, the page sets row).

pc_dir <- function(defaults = NULL, study = NULL, env = parent.frame()) {
  d <- withr::local_tempdir(.local_envir = env)
  src <- system.file("extdata", "spec-yaml", package = "tflspec")
  file.copy(list.files(src, full.names = TRUE), d, recursive = TRUE)
  if (!is.null(defaults)) writeLines(defaults, file.path(d, "defaults.yml"))
  if (!is.null(study)) write_study_yml(d, study)
  d
}
pc_defaults <- c("content:", "  defaults:", "    - plan_cells: {categorical: \"{n} ({p:.1f%})\"}")
# (after pc_defaults: acme's content, the content step's set, then its page set)
pc_acme <- c(
  "  styles:",
  "    acme:",
  "      - plan_paginate_rows: {max_rows: 20}",
  "styles:",
  "  acme:",
  "    page:",
  "      rtf_page: {orientation: portrait, margin_left_in: 0.75}",
  "      rtf_style: {font_size_half_points: 16}",
  "      header:",
  "        first:",
  "          - {left: \"ACME\", right: \"Page {PAGE} of {TOTAL_PAGES}\"}",
  "        last:",
  "          - {center: \"{OUTPUT_LABEL}\"}",
  "      footer:",
  "        last:",
  "          - {left: \"{PROGRAM}\", right: \"{DATETIME}\"}",
  "          - {left: \"Confidential\"}")
pc_code <- function(o, s) paste(tfl_report_code(tfl_resolve_output(o, s), content = "plan", study = s),
                                collapse = "\n")
pc_report <- function(d) tfl_read_outputs(d)[["T-14-1-1"]]

test_that("a defaults.yml with page: stops, naming the page configuration", {
  d <- pc_dir(c(pc_defaults, "page:", "  header:", "    1: {left: X}"))
  expect_error(tfl_read_study_spec(d), "a page set is complete, under `styles: <name>: page:`",
               class = "tflspec_spec_keys")
})

test_that("extends: {page: ...} stops: the page comes from the page configuration", {
  expect_error(tfl_output("T-1", "table", extends = list(page = "defaults")),
               "the page comes from the page configuration \\(styles:\\)")
  d <- pc_dir()
  f <- file.path(d, "outputs", "T-14-1-1.yml")
  writeLines(sub("extends: [defaults]", "extends: {page: none}", readLines(f), fixed = TRUE), f)
  expect_error(tfl_read_outputs(d), "the page comes from the page configuration")
})

test_that("a study set named as a series' style is the study's: its own set comes first", {
  # (plan 21: no built-in sets; the series' styles are definitions of the series)
  for (nm in c("standard", "small_table")) {
    d <- pc_dir(c(pc_defaults, "styles:", sprintf("  %s:", nm), "    page: {rtf_page: {orientation: portrait}}"))
    s <- tfl_read_study_spec(d)
    expect_identical(tflspec:::.tpl_style_set(nm, s)$page$rtf_page$orientation, "portrait", info = nm)
    ts <- tfl_styles(s)
    expect_identical(ts$source[ts$name == nm], "study", info = nm)
  }
})

test_that("a configuration's keys are a closed list", {
  env <- environment()
  bad <- function(lines) pc_dir(c(pc_defaults, "styles:", "  acme:", lines), env = env)
  expect_error(tfl_read_study_spec(bad(c("    page: {rtf_bogus: {a: 1}}"))), "no key 'rtf_bogus'")
  expect_error(tfl_read_study_spec(bad(c("    data: {}"))), "move its keys to `data: styles: <name>:`",
               class = "tflspec_spec_keys")
  expect_error(tfl_read_study_spec(bad(c("    page: {tokens: {A: b}}"))), "page: tokens:` is no longer read", class = "tflspec_old_form")
  expect_error(tfl_read_study_spec(bad(c("    page: {header: {first: [{left: a}], 1: {left: b}}}"))),
               "mixes numbered lines and the blocks")
  # titles are a band of a configuration too
  s <- tfl_read_study_spec(bad(c("    page: {titles: {first: [{center: T}]}}")))
  expect_identical(names(s$styles$acme$page$titles), "first")
})

test_that("a band prints the configuration's first lines, the body, then the last lines", {
  d <- pc_dir(c(pc_defaults, pc_acme))
  s <- tfl_read_study_spec(d)
  o <- pc_report(d)
  o$style <- "acme"
  o$page$header <- list(`1` = list(left = "BODY"))
  ro <- tfl_resolve_output(o, s)
  hl <- vapply(ro$page$header, function(l) paste(unlist(l), collapse = "|"), "")
  expect_identical(unname(hl), c("ACME|Page {PAGE} of {TOTAL_PAGES}", "BODY", "{OUTPUT_LABEL}"))
  # the configuration's settings; the report's own change one
  expect_identical(ro$page$rtf_page$margin_left_in, 0.75)
  o$page$rtf_page <- list(orientation = "landscape")
  ro2 <- tfl_resolve_output(o, s)
  expect_identical(ro2$page$rtf_page$orientation, "landscape")
  expect_identical(ro2$page$rtf_page$margin_left_in, 0.75)
  # the configuration's content half is a layer of the content step
  fns <- vapply(ro$content, `[[`, "", "fn")
  expect_identical(ro$content[[match("plan_paginate_rows", fns)]]$args$max_rows, 30L)
  o$content <- Filter(function(it) it$fn != "plan_paginate_rows", o$content)
  fns <- vapply(tfl_resolve_output(o, s)$content, `[[`, "", "fn")
  expect_identical(tfl_resolve_output(o, s)$content[[match("plan_paginate_rows", fns)]]$args$max_rows, 20L)
})

test_that("footer: {last: {1: !unset}} drops the configuration's program line, the others stay", {
  d <- pc_dir(c(pc_defaults, pc_acme))
  s <- tfl_read_study_spec(d)
  o <- pc_report(d)
  o$style <- "acme"
  expect_match(pc_code(o, s), "{PROGRAM}", fixed = TRUE)
  o$page$footer <- list(last = list(`1` = tfl_unset()))
  code <- pc_code(o, s)
  expect_false(grepl("{PROGRAM}", code, fixed = TRUE))
  expect_match(code, "Confidential", fixed = TRUE)
  # a whole band off
  o$page$footer <- tfl_unset()
  expect_false(grepl("Confidential", pc_code(o, s), fixed = TRUE))
})

test_that("the default configuration: study.yml settings.style, else standard; study tokens from study.yml", {
  d <- pc_dir(c(pc_defaults, pc_acme), "study_id: ACME-01\nsettings: {style: acme}\ntokens: {COMPANY: Acme Pharma, STATUS: DRAFT}")
  s <- tfl_read_study_spec(d)
  o <- pc_report(d)
  expect_identical(tfl_resolve_output(o, s)$page$rtf_page$orientation, "portrait")
  expect_identical(tfl_resolve_output(o, s)$tokens$COMPANY, "Acme Pharma")
  o$style <- "standard"
  ro <- tfl_resolve_output(o, s)
  expect_null(ro$page$rtf_page$orientation)
  expect_identical(ro$tokens$COMPANY, "Acme Pharma")
  expect_null(ro$page$tokens)
  # a report's own token wins
  o$tokens <- list(COMPANY = "Own")
  expect_identical(tfl_resolve_output(o, s)$tokens$COMPANY, "Own")
  # no settings.style: the series' standard
  s2 <- tfl_read_study_spec(pc_dir())
  expect_identical(tfl_styles(s2)$name[tfl_styles(s2)$default], "standard")
  expect_error(tfl_resolve_output({o2 <- pc_report(d); o2$style <- "nope"; o2}, s), "no set 'nope'")
})

test_that("the study's page (page: defaults:) lies over the set a report picks, a series' style too; template and report over both", {
  # (canon 11-29, the page sets row: the set complete, the study's differences over it)
  page <- c("page:", "  defaults:",
            "    header:", "      first:", "        '1': {left: STUDY}",
            "    footer:", "      last:", "        '1': !unset", "        '9': {left: Source}")
  d <- pc_dir(c(pc_defaults, pc_acme, page), "settings: {style: acme}")
  s <- tfl_read_study_spec(d)
  expect_identical(s$defaults$page$header$first[["1"]]$left, "STUDY")
  o <- pc_report(d)
  ro <- tfl_resolve_output(o, s)
  hl <- vapply(ro$page$header, function(l) paste(unlist(l), collapse = "|"), "")
  # (line 1 a cell at a time: its left the study's, its right the set's)
  expect_identical(unname(hl), c("STUDY|Page {PAGE} of {TOTAL_PAGES}", "{OUTPUT_LABEL}"))
  fl <- vapply(ro$page$footer, function(l) paste(unlist(l), collapse = "|"), "")
  expect_identical(unname(fl), c("Confidential", "Source"))
  expect_identical(ro$page$rtf_page$margin_left_in, 0.75)
  # a series' style: its complete page, the study's over it
  o$style <- "small_table"
  ro <- tfl_resolve_output(o, s)
  expect_identical(ro$page$header[[1L]]$left, "STUDY")
  expect_identical(ro$page$header[[1L]]$right, "{STATUS}")
  expect_identical(ro$page$rtf_style$font_size_half_points, 14L)
  expect_false(any(grepl("{PROGRAM}", unlist(ro$page$footer), fixed = TRUE)))
  # the report's own line over both
  o$page$header <- list(first = list(`1` = list(left = "OWN")))
  expect_identical(tfl_resolve_output(o, s)$page$header[[1L]]$left, "OWN")
  # written and read back: the study's page and the set as they were
  s$dir <- d
  tfl_write_study_part(s, "defaults")
  back <- tfl_read_study_spec(d)
  expect_identical(back$defaults$page, s$defaults$page)
  expect_identical(back$styles$acme$page, s$styles$acme$page)
  expect_identical(back$styles$acme$content[[1L]]$fn, "plan_paginate_rows")
})

test_that("a set's name alone (`<name>: {}`) is no page set; a bare set in memory is written so and reads back the same", {
  # (item 12 of the 6047381 review: `{}` holds the name, the page step
  # chooses nothing for it -- the default set's page; `{page: {}}` is a
  # page set with nothing in it)
  d <- pc_dir(c(pc_defaults, "styles:", "  bare: {}", "  blank: {page: {}}"))
  s <- tfl_read_study_spec(d)
  expect_null(s$styles$bare$page)
  expect_true(is.list(s$styles$blank$page))
  expect_length(s$styles$blank$page, 0L)
  expect_identical(tflspec:::.tpl_style_set("bare", s)$page, tflspec:::.tpl_style_set("standard", s)$page)
  expect_length(tflspec:::.tpl_style_set("blank", s)$page, 0L)
  s$styles$bare2 <- tflspec:::.style_set_from_steps(list(), "bare2", page = FALSE)
  s$dir <- d
  tfl_write_study_part(s, "defaults")
  expect_true(all(c("  bare: {}", "  bare2: {}") %in% readLines(file.path(d, "defaults.yml"))))
  back <- tfl_read_study_spec(d)
  for (n in c("bare", "bare2", "blank")) expect_identical(back$styles[[n]], s$styles[[n]], info = n)
})

test_that("a name of the content step only: the page step chooses nothing (the default set's page); a name no step has stops", {
  # (canon 11-28 CANON-1: a step with no set of the chosen name does nothing)
  tight <- c("  styles:", "    tight:", "      - plan_paginate_rows: {max_rows: 9}")
  page <- c("page:", "  defaults:", "    footer:", "      last:", "        '9': {left: Source}")
  # (no settings.style: the series' standard's page, the study's over it)
  d <- pc_dir(c(pc_defaults, tight, page))
  s <- tfl_read_study_spec(d)
  expect_null(s$styles$tight$page)
  o <- pc_report(d)
  o$content <- Filter(function(it) it$fn != "plan_paginate_rows", o$content)
  o$style <- "tight"
  ro <- tfl_resolve_output(o, s)
  fns <- vapply(ro$content, `[[`, "", "fn")
  expect_identical(ro$content[[match("plan_paginate_rows", fns)]]$args$max_rows, 9L)
  o0 <- o
  o0$style <- NULL
  expect_identical(ro$page, tfl_resolve_output(o0, s)$page)
  o0$style <- "standard"
  expect_identical(ro$page, tfl_resolve_output(o0, s)$page)
  expect_identical(ro$page$footer[[length(ro$page$footer)]]$left, "Source")
  # (settings.style names the study's own set: its page)
  d2 <- pc_dir(c(pc_defaults, tight, pc_acme[-(1:3)], page), "settings: {style: acme}")
  s2 <- tfl_read_study_spec(d2)
  ro2 <- tfl_resolve_output(o, s2)
  o0$style <- "acme"
  expect_identical(ro2$page, tfl_resolve_output(o0, s2)$page)
  expect_identical(ro2$page$rtf_page$margin_left_in, 0.75)
  expect_identical(ro2$page$header[[1L]]$left, "ACME")
  fns <- vapply(ro2$content, `[[`, "", "fn")
  expect_identical(ro2$content[[match("plan_paginate_rows", fns)]]$args$max_rows, 9L)
  # (the setup's objects of that name are the default set's header and footer)
  code <- paste(tfl_report_setup_code(s2), collapse = "\n")
  expect_match(code, "header_tight <- rtf_header(", fixed = TRUE)
  # written and read back: no page set of that name is written
  s2$dir <- d2
  tfl_write_study_part(s2, "defaults")
  back <- tfl_read_study_spec(d2)
  expect_null(back$styles$tight$page)
  expect_identical(back$styles$tight$content[[1L]]$fn, "plan_paginate_rows")
  expect_false("  tight: {}" %in% readLines(file.path(d2, "defaults.yml")))
  # a name no step has stops, with the near name
  o$style <- "tigth"
  expect_error(tfl_resolve_output(o, s2), "no set 'tigth'.*did you mean 'tight'")
  expect_error(tflspec:::.tpl_style_set("tigth", s2), "no set \"tigth\".*did you mean \"tight\"")
})

test_that("the study's page takes a whole block away: footer: {last: !unset}", {
  page <- c("page:", "  defaults:", "    footer:", "      last: !unset")
  d <- pc_dir(c(pc_defaults, pc_acme, page), "settings: {style: acme}")
  s <- tfl_read_study_spec(d)
  expect_s3_class(s$defaults$page$footer$last, "tfl_unset")
  expect_true(length(s$styles$acme$page$footer$last) > 0L)
  o <- pc_report(d)
  ro <- tfl_resolve_output(o, s)
  # (acme's last footer lines gone: the report's page has no footer line left)
  expect_length(ro$page$footer, 0L)
  expect_false(grepl("Confidential", pc_code(o, s), fixed = TRUE))
  # (over a series' style too)
  o$style <- "small_table"
  expect_false(any(grepl("{PROGRAM}", unlist(tfl_resolve_output(o, s)$page$footer), fixed = TRUE)))
  # written and read back: the marker kept
  s$dir <- d
  tfl_write_study_part(s, "defaults")
  expect_s3_class(tfl_read_study_spec(d)$defaults$page$footer$last, "tfl_unset")
})

test_that("a series' styles are its style definitions, the report's series' only; the study's own set first; series.yml styles: is an old form", {
  # (plan 21: a style is a definition of the series, templates/<name>.yml
  # with a style's keys only; the series is closed)
  d <- pc_dir(c(pc_defaults, "page:", "  defaults:", "    footer:", "      last:",
                "        '9': {left: Source}"))
  sd <- file.path(d, "series", "acme_v1")
  dir.create(file.path(sd, "templates"), recursive = TRUE)
  writeLines(c("name: acme_v1", "values: {}"), file.path(sd, "series.yml"))
  writeLines(c("name: acme_small", "label: Acme small", "page:", "  rtf_style: {font_size_half_points: 12}",
               "  header:", "    first:", "      '1': {left: ACME}"),
             file.path(sd, "templates", "acme_small.yml"))
  s <- tfl_read_study_spec(d)
  expect_true("acme_small" %in% tflspec:::.style_names(s, "acme_v1"))
  expect_false("acme_small" %in% tflspec:::.style_names(s))
  o <- pc_report(d)
  # (`<series>/<style>` names a series' style for a report on none of its templates)
  o$style <- "acme_v1/acme_small"
  ro <- tfl_resolve_output(o, s)
  expect_identical(ro$page$header[[1L]]$left, "ACME")
  expect_identical(ro$page$rtf_style$font_size_half_points, 12L)
  expect_identical(ro$page$footer[[1L]]$left, "Source")
  # a plain name is of the report's series (tflspec_v1 for a report on none)
  o$style <- "acme_small"
  expect_error(tfl_resolve_output(o, s), "no set 'acme_small'.*series tflspec_v1")
  expect_identical(tflspec:::.tpl_style_set("acme_small", s, "acme_v1")$page$header$first[["1"]]$left, "ACME")
  expect_identical(tflspec:::.output_series(list(template = list(name = "acme_v1/demog"))), "acme_v1")
  expect_null(tflspec:::.output_series(list(template = list(name = "tflspec_summary"))))
  expect_null(tflspec:::.output_series(o))
  # the study's own set of that name comes first
  writeLines(c(pc_defaults, "styles:", "  acme_small:", "    page: {header: {first: {'1': {left: MINE}}}}"),
             file.path(d, "defaults.yml"))
  s2 <- tfl_read_study_spec(d)
  expect_identical(tflspec:::.tpl_style_set("acme_small", s2, "acme_v1")$page$header$first[["1"]]$left, "MINE")
  expect_identical(tfl_styles(s2)$source[tfl_styles(s2)$name == "acme_small"], "study")
  # a layout that extends a style is no style
  writeLines(c("name: acme_t", "label: A layout", "extends: acme_small", "params: {}"),
             file.path(sd, "templates", "acme_t.yml"))
  expect_false("acme_t" %in% tflspec:::.style_names(s, "acme_v1"))
  expect_null(tflspec:::.style_def_page("acme_t", "acme_v1", d))
  # series.yml `styles:` is an old form
  writeLines(c("name: acme_v1", "styles:", "  acme_small: {page: {}}"), file.path(sd, "series.yml"))
  expect_error(tfl_series_read("acme_v1", dir = file.path(d, "series")), "series.yml `styles:`",
               class = "tflspec_old_form")
})

test_that("the setup file writes each configuration's header and footer as header_<name> / footer_<name>", {
  d <- pc_dir(c(pc_defaults, pc_acme), "study_id: ACME-01\nsettings: {style: acme}\ntokens: {COMPANY: Acme Pharma, STATUS: DRAFT}")
  s <- tfl_read_study_spec(d)
  code <- tfl_report_setup_code(s)
  # (the study's own sets; a series' style when it is the default)
  for (x in c("header_acme", "footer_acme")) expect_true(any(startsWith(code, paste(x, "<-"))), info = x)
  expect_false(any(grepl("header_standard|header_small_table", code)))
  # the study's tokens and the default configuration's font size
  expect_match(paste(code, collapse = "\n"), "STUDY_ID = \"ACME-01\"", fixed = TRUE)
  expect_match(paste(code, collapse = "\n"), "COMPANY = \"Acme Pharma\"", fixed = TRUE)
  expect_match(paste(code, collapse = "\n"), "rtfreporter.font_size_half_points = 16", fixed = TRUE)
  # acme's header: its first line, then its last line
  i <- grep("^header_acme <-", code)
  hdr <- paste(code[i:(grep("^footer_acme <-", code) - 1L)], collapse = "\n")
  expect_lt(regexpr("ACME", hdr, fixed = TRUE), regexpr("OUTPUT_LABEL", hdr, fixed = TRUE))
  # a report of the setup file names its configuration's band, and leaves the
  # study's font size and tokens to the options
  o <- pc_report(d)
  rc <- paste(tfl_report_code(o, setup = TRUE, study = s), collapse = "\n")
  expect_match(rc, "header = header_acme", fixed = TRUE)
  expect_match(rc, "footer = footer_acme", fixed = TRUE)
  expect_false(grepl("COMPANY", rc, fixed = TRUE))
  o$style <- "small_table"
  rc <- paste(tfl_report_code(o, setup = TRUE, study = s), collapse = "\n")
  # (a series' style that is not the default has no object: its band is written out)
  expect_false(grepl("header_small_table", rc, fixed = TRUE))
  expect_match(rc, "Protocol: {STUDY_ID}", fixed = TRUE)
  expect_match(rc, "font_size_half_points = 14", fixed = TRUE)
  # a report with a body line writes its band out
  o <- pc_report(d)
  o$page$header <- list(`1` = list(left = "BODY"))
  rc <- paste(tfl_report_code(o, setup = TRUE, study = s), collapse = "\n")
  expect_false(grepl("header = header_acme", rc, fixed = TRUE))
  expect_match(rc, "BODY", fixed = TRUE)
})

test_that("YAML -> sheets -> YAML keeps the configurations' lines, a report's per-line overrides, its style and a default not named standard", {
  skip_if_not_installed("openxlsx")
  env <- environment()
  rt_styles <- c(
    "styles:",
    "  acme:",
    "    page:",
    "      rtf_page: {orientation: portrait}",
    "      header:",
    "        first:",
    "          '1': {left: ACME, right: \"Page {PAGE} of {TOTAL_PAGES}\"}",
    "          '2': {left: \"Protocol: {STUDY_ID}\"}",
    "      footer:",
    "        last:",
    "          '99': {left: \"{PROGRAM}\"}",
    "  wide:",
    "    page:",
    "      rtf_page: {orientation: landscape}",
    "      header:",
    "        first:",
    "          '1': {left: WIDE}")
  d <- pc_dir(c(pc_defaults, rt_styles), "study_id: ACME-01
settings: {style: acme}
tokens: {COMPANY: Acme Pharma, STATUS: DRAFT}", env = env)
  o <- pc_report(d)
  # first / last per-line overrides: an !unset, a new text; a body line
  o$page$header <- list(first = list(`2` = tfl_unset()))
  o$page$footer <- list(`50` = list(left = "Note"), last = list(`99` = list(left = "Own")))
  tfl_write_output(o, file.path(d, "outputs", "T-14-1-1.yml"))
  o2 <- o
  o2$id <- "T-2"
  o2$style <- "wide"
  o2$page$header <- NULL
  o2$page$footer <- NULL
  tfl_write_output(o2, file.path(d, "outputs", "T-2.yml"))
  s <- tfl_read_study_spec(d)
  outs <- tfl_read_outputs(d)
  sh <- tfl_sheets_from_yaml(d)
  # (the sheets: the lines keep their numbers; an override is the same number)
  hd <- sh$table$header
  expect_identical(hd$line[is.na(hd$output_id)], c("1", "2"))
  expect_identical(hd$left[!is.na(hd$output_id) & hd$output_id == "T-14-1-1"], "(none)")
  expect_identical(hd$line[!is.na(hd$output_id) & hd$output_id == "T-14-1-1"], "2")
  ft <- sh$table$footer
  expect_identical(sort(ft$line[ft$output_id %in% "T-14-1-1"]), c("50", "99"))
  expect_false(any(c("first", "last") %in% c(hd$line, ft$line)))
  expect_identical(sh$table$report$pattern[sh$table$report$output_id %in% "T-2"], "@wide")
  to <- withr::local_tempdir()
  suppressMessages(tfl_yaml_from_sheets(sh, to, overwrite = TRUE))
  s2 <- tfl_read_study_spec(to)
  outs2 <- tfl_read_outputs(to)
  expect_identical(s2$study$settings$style, "acme")
  for (nm in c("acme", "wide")) {
    expect_equal(s2$styles[[nm]]$page$header, s$styles[[nm]]$page$header, info = nm)
    expect_equal(s2$styles[[nm]]$page$footer, s$styles[[nm]]$page$footer, info = nm)
    expect_equal(s2$styles[[nm]]$page$rtf_page, s$styles[[nm]]$page$rtf_page, info = nm)
  }
  expect_identical(outs2[["T-2"]]$style, "wide")
  expect_null(outs2[["T-14-1-1"]]$style)
  h2 <- outs2[["T-14-1-1"]]$page$header
  expect_s3_class(h2$first[["2"]], "tfl_unset")
  f2 <- outs2[["T-14-1-1"]]$page$footer
  expect_identical(f2$last[["99"]]$left, "Own")
  expect_identical(f2[["50"]]$left, "Note")
  # the reports resolve to the same pages
  lines <- function(p) lapply(p, function(l) paste(unlist(l), collapse = "|"))
  for (id in c("T-14-1-1", "T-2")) {
    r1 <- tfl_resolve_output(outs[[id]], s)$page
    r2 <- tfl_resolve_output(outs2[[id]], s2)$page
    for (b in c("header", "footer")) expect_identical(lines(r2[[b]]), lines(r1[[b]]), info = paste(id, b))
    expect_identical(r2$rtf_page$orientation, r1$rtf_page$orientation, info = id)
  }
  # and the sheets of the result are the sheets again
  sh2 <- tfl_sheets_from_yaml(to)
  for (k in c("header", "footer")) {
    a <- sh$table[[k]]; b <- sh2$table[[k]]
    key <- function(x) paste(x$output_id, x$line, x$left, x$center, x$right)
    expect_setequal(key(b), key(a))
  }
  # both routes name the setup's objects after the default configuration
  expect_identical(sh$table$study$value[sh$table$study$key == "style"], "acme")
  sp <- tfl_table_spec(sh$table[intersect(names(sh$table), c("study", names(tflspec:::.ard_spec_schema())))])
  for (code in list(tfl_report_setup_code(s), tfl_report_setup_code(sp))) {
    expect_true(any(startsWith(code, "header_acme <-")))
    expect_true(any(startsWith(code, "footer_acme <-")))
  }
})

# A study with three configurations: acme (the default), compact (acme's
# header and footer, another page) and wide (its own header); a report each
pc_three <- function(env) {
  hd <- c("      header:",
          "        first:",
          "          '1': {left: ACME, right: \"Page {PAGE} of {TOTAL_PAGES}\"}",
          "          '2': {left: \"Protocol: {STUDY_ID}\"}",
          "      footer:",
          "        last:",
          "          '99': {left: \"{PROGRAM}\"}")
  styles <- c("styles:", "  acme:", "    page:", "      rtf_page: {orientation: portrait}", hd,
              "  compact:", "    page:", "      rtf_page: {orientation: landscape, margin_left_in: 0.5}", hd,
              "  wide:", "    page:", "      rtf_page: {orientation: landscape}",
              "      header:", "        first:", "          '1': {left: WIDE}",
              "      footer:", "        last:", "          '99': {left: \"{PROGRAM}\"}")
  d <- pc_dir(c(pc_defaults, styles), "study_id: ACME-01\nsettings: {style: acme}\ntokens: {COMPANY: Acme Pharma, STATUS: DRAFT}", env = env)
  o <- pc_report(d)
  for (k in list(c("T-2", "compact"), c("T-3", "wide"))) {
    o2 <- o
    o2$id <- k[1L]
    o2$style <- k[2L]
    tfl_write_output(o2, file.path(d, "outputs", paste0(k[1L], ".yml")))
  }
  d
}
pc_sheets_spec <- function(sh) {
  tfl_table_spec(sh$table[intersect(names(sh$table), c("study", names(tflspec:::.ard_spec_schema())))])
}

test_that("the sheets route names a report's page configuration like the YAML route: header_<style>, with an object for each", {
  env <- environment()
  d <- pc_three(env)
  s <- tfl_read_study_spec(d)
  outs <- tfl_read_outputs(d)
  sh <- tfl_sheets_from_yaml(d)
  sp <- pc_sheets_spec(sh)
  # (the configuration whose header is the default's: its own object, as the YAML route has it)
  for (id in c("T-14-1-1", "T-2", "T-3")) {
    want <- c("T-14-1-1" = "acme", "T-2" = "compact", "T-3" = "wide")[[id]]
    a <- paste(tfl_report_code(outs[[id]], setup = TRUE, study = s), collapse = "\n")
    b <- paste(tfl_report_code(sp, id, setup = TRUE), collapse = "\n")
    for (code in list(a, b)) {
      expect_match(code, sprintf("header = header_%s", want), fixed = TRUE, info = id)
      expect_match(code, sprintf("footer = footer_%s", want), fixed = TRUE, info = id)
    }
  }
  # the setups say the same objects, in the same order
  objects <- function(code) code[seq(min(grep("^header_", code)), length(code))]
  expect_identical(objects(tfl_report_setup_code(sp)), objects(tfl_report_setup_code(s)))
  expect_true(all(c("header_compact", "footer_compact", "header_wide", "footer_wide") %in%
                    sub(" <-.*", "", grep("^(header|footer)_", tfl_report_setup_code(sp), value = TRUE))))
  # a report's own header line is written out, not named
  sp$header <- rbind(sp$header, data.frame(output_id = "T-2", line = "7", left = "BODY",
                                           center = NA, right = NA, row_height_twips = NA))
  code <- paste(tfl_report_code(sp, "T-2", setup = TRUE), collapse = "\n")
  expect_false(grepl("header = header_compact", code, fixed = TRUE))
  expect_match(code, "BODY", fixed = TRUE)
})

test_that("the sheets bridge: the study's page (page: defaults:) is said not kept as its own; the reports' pages the same back in YAML", {
  page <- c("page:", "  defaults:", "    header:", "      first:", "        '1': {left: STUDY}",
            "    footer:", "      last:", "        '9': {left: Source}")
  d <- pc_dir(c(pc_defaults, pc_acme, page), "settings: {style: acme}")
  s <- tfl_read_study_spec(d)
  sh <- tfl_sheets_from_yaml(d)
  nc <- sh$not_converted
  expect_true(any(nc$part == "page" & grepl("page: defaults:", nc$reason, fixed = TRUE)))
  to <- withr::local_tempdir()
  suppressMessages(tfl_yaml_from_sheets(sh, to, overwrite = TRUE))
  s2 <- tfl_read_study_spec(to)
  o <- pc_report(d)
  o2 <- tfl_read_outputs(to)[["T-14-1-1"]]
  lines <- function(p) lapply(p, function(l) paste(unlist(l), collapse = "|"))
  for (b in c("header", "footer")) {
    expect_identical(lines(tfl_resolve_output(o2, s2)$page[[b]]), lines(tfl_resolve_output(o, s)$page[[b]]), info = b)
  }
  # (a study with no page of its own: no such note)
  d0 <- pc_dir(c(pc_defaults, pc_acme), "settings: {style: acme}")
  expect_false(any(tfl_sheets_from_yaml(d0)$not_converted$part == "page" &
                     grepl("page: defaults:", tfl_sheets_from_yaml(d0)$not_converted$reason, fixed = TRUE)))
})

test_that("the sheets bridge: settings.style a series' style, the study none of its own -- the name alone, the series' style not hidden", {
  d <- pc_dir(pc_defaults, "settings: {style: small_table}")
  s <- tfl_read_study_spec(d)
  expect_null(s$styles$small_table)
  sh <- tfl_sheets_from_yaml(d)
  to <- withr::local_tempdir()
  suppressMessages(tfl_yaml_from_sheets(sh, to, overwrite = TRUE))
  y <- yaml::read_yaml(file.path(to, "spec", "defaults.yml"))
  # (no `{page: []}` of that name: it would hide the series' style)
  expect_null(y$styles$small_table$page)
  s2 <- tfl_read_study_spec(to)
  expect_identical(s2$study$settings$style, "small_table")
  expect_null(s2$styles$small_table$page)
  expect_identical(tflspec:::.tpl_style_set("small_table", s2)$page$rtf_style$font_size_half_points, 14L)
})

test_that("the sheets bridge writes the new form: styles with first / last blocks, a report's style:, no patterns file", {
  env <- environment()
  d <- pc_three(env)
  sh <- tfl_sheets_from_yaml(d)
  to <- withr::local_tempdir()
  suppressMessages(tfl_yaml_from_sheets(sh, to, overwrite = TRUE))
  expect_false(dir.exists(file.path(to, "spec", "patterns")))
  y <- yaml::read_yaml(file.path(to, "spec", "defaults.yml"))
  # (a band's lines are in its blocks, the default one's too, a plain line `first`)
  expect_identical(names(y$styles$acme$page$header), "first")
  expect_identical(names(y$styles$compact$page$header), "first")
  # (no report says a footer line: the default one's lines are `first`, as the split goes by the reports' numbers)
  expect_true(all(names(y$styles$acme$page$footer) %in% c("first", "last")))
  expect_identical(names(y$styles$wide$page$header), "first")
  outs <- tfl_read_outputs(to)
  expect_identical(outs[["T-2"]]$style, "compact")
  expect_identical(as.character(unlist(outs[["T-2"]]$extends)), "defaults")
  expect_identical(outs[["T-3"]]$style, "wide")
  # the same as the study written the YAML way
  s2 <- tfl_read_study_spec(to)
  s1 <- tfl_read_study_spec(d)
  for (nm in c("acme", "compact", "wide")) {
    expect_equal(s2$styles[[nm]]$page$header, s1$styles[[nm]]$page$header, info = nm)
  }
})

test_that("a configuration with nothing that differs from the default is still a known name on the sheets", {
  env <- environment()
  hd <- c("      header:", "        first:", "          '1': {left: ACME}")
  d <- pc_dir(c(pc_defaults, "styles:", "  acme:", "    page:", "      rtf_page: {orientation: portrait}", hd,
                "  plain:", "    page:", "      rtf_page: {orientation: portrait}", hd,
                "  wide:", "    page:", "      rtf_page: {orientation: landscape}", hd),
              "settings: {style: acme}", env = env)
  o <- pc_report(d)
  o$id <- "T-2"
  o$style <- "plain"
  tfl_write_output(o, file.path(d, "outputs", "T-2.yml"))
  sh <- tfl_sheets_from_yaml(d)
  rp <- sh$table$report
  # (plain: one empty row of the report sheet; wide has rows of its own and no marker)
  expect_identical(sum(rp$output_id %in% "@plain"), 1L)
  expect_identical(sum(sh$table$page$output_id %in% "@plain"), 0L)
  expect_identical(sum(rp$output_id %in% "@wide"), 0L)
  expect_identical(rp$pattern[rp$output_id %in% "T-2"], "@plain")
  # (the sheets take the report's pattern cell: no "no page pattern of that name")
  expect_no_error(pc_sheets_spec(sh))
  sp <- pc_sheets_spec(sh)
  expect_identical(attr(tflspec:::.ard_spec_scope(sp, "T-2"), "pattern"), "plain")
  # and a configuration with a line of its own has no marker row
  sh2 <- tfl_sheets_from_yaml(pc_three(env))
  expect_identical(sum(sh2$table$report$output_id %in% c("@compact", "@wide")), 0L)
})
