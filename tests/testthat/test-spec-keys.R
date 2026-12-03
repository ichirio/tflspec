# The keys each SPEC file takes (R/spec_keys.R): one closed list, every key
# a file does not take in one classed stop, and tfl_check_spec()'s rows
# (canon 11-28 :465, spec-keys-v2.md 2-4).

keys_err <- function(expr) tryCatch(expr, tflspec_spec_keys = function(e) e)

test_that("one list: study.yml, its settings, ai and keys, a report and its ai", {
  k <- tflspec:::.spec_keys_all()
  expect_setequal(unique(k$part), c("study", "settings", "ai", "keys", "report", "report_ai",
                                    "defaults", "defaults_step", "defaults_page", "defaults_set", "options",
                                    "template"))
  expect_false(anyDuplicated(paste(k$part, k$key)) > 0L)
  expect_setequal(k$key[k$part == "ai"], c("run", "review", "language", "requests_per_chat", "carry",
                                           "max_rounds", "shell_footnotes", "shell_code"))
  expect_identical(k$key[k$part == "keys"], c("id", "source", "study_id"))
  expect_false(any(c("series", "rounding", "shell_code", "layers") %in% k$key[k$part %in% c("study", "settings", "report")]))
  # (the report's in the writer's order: codelists before data, last_step last)
  r <- k$key[k$part == "report"]
  expect_lt(match("codelists", r), match("data", r))
  expect_lt(match("template", r), match("data", r))
  expect_identical(r[length(r)], "last_step")
  expect_identical(tflspec:::.output_keys$key, r)
  # (the old keys each have their old form)
  expect_true(all(tflspec:::.spec_keys_old$form %in% tflspec:::.old_forms()$id))
})

test_that("study.yml: every key it does not take in one classed stop, each with what to do", {
  d <- withr::local_tempdir()
  write_study_yml(d, c("study_id: S-1", "titel: x", "my_memo: 1", "series: {a: 1}",
                       "settings:", "  output_pth: out", "  shell_code: '^t_'", "  rounding: r",
                       "ai:", "  footnotes_at: table", "  ask_when: always", "  titles_in_header: [A]",
                       "keys:", "  id: USUBJID", "  rounding: sas"))
  e <- keys_err(tfl_read_study_spec(d))
  expect_s3_class(e, c("tflspec_spec_keys", "tflspec_spec_form"))
  expect_setequal(e$keys, c("titel", "my_memo", "series", "settings: output_pth", "settings: shell_code",
                            "settings: rounding", "ai: footnotes_at", "ai: ask_when",
                            "ai: titles_in_header", "keys: rounding"))
  p <- e$problems
  expect_identical(p$kind[p$key == "titel"], "typo")
  expect_identical(p$near[p$key == "titel"], "title")
  expect_identical(p$kind[p$key == "my_memo"], "unknown")
  expect_identical(p$form[p$key == "settings: rounding"], "settings_rounding")
  expect_identical(p$form[p$key == "ai: footnotes_at"], "ai_footnotes_at")
  m <- conditionMessage(e)
  expect_match(m, "study.yml: 10 keys it does not take:", fixed = TRUE)
  expect_match(m, "`titel`: not a key: a typo? did you mean `title:`?", fixed = TRUE)
  expect_match(m, "`my_memo`: not a key. Your own memo: write it in a `#` comment. A new need", fixed = TRUE)
  expect_match(m, "`ai: footnotes_at`: study.yml `ai: footnotes_at` is no longer read: write `ai: shell_footnotes:`",
               fixed = TRUE)
  expect_match(m, "`settings: shell_code`: study.yml `settings: shell_code` is no longer read: .* `ai: shell_code:`")
  expect_match(m, "      rounding: r", fixed = TRUE)
  expect_match(m, "study.yml takes `spec_version`", fixed = TRUE)
  expect_match(m, "study.yml `settings:` takes `output_path`", fixed = TRUE)
  # (the study as read without them, for a GUI that still opens it)
  expect_s3_class(e$spec, "tfl_study_spec")
  expect_identical(e$spec$study$study_id, "S-1")
  # tfl_check_spec(): a row a key, the study checked all the same
  r <- tfl_check_spec(d)
  kr <- r[r$part == "file", , drop = FALSE]
  expect_identical(nrow(kr), 10L)
  expect_true(all(kr$level == "error" & is.na(kr$output_id)))
  expect_true("study.yml: settings: output_pth" %in% kr$item)
  # (a row keeps the YAML to write: the options.yml line of an old rounding)
  expect_match(kr$message[kr$item == "study.yml: settings: rounding"], "rounding: r", fixed = TRUE)
  # (the spec beside the stop holds none of them: a reader of it goes on)
  expect_null(e$spec$study$titel)
  expect_null(e$spec$study$settings$rounding)
  expect_null(e$spec$study$ai$ask_when)
  expect_identical(e$spec$study$keys$id, "USUBJID")
  expect_identical(tflspec:::.tr_study(e$spec$study, "x"), e$spec$study)
  expect_s3_class(tflspec:::.study_spec_or_null(d), "tfl_study_spec")
})

test_that("study.yml settings: the keys a study's templates declare they read are taken", {
  d <- withr::local_tempdir()
  write_study_yml(d, c("study_id: S-1", "settings:", "  house_rule: x", "  sd_missing: '-'"))
  expect_identical(keys_err(tfl_read_study_spec(d))$keys, "settings: house_rule")
  dir.create(file.path(d, "spec", "series", "acme_v1", "templates"), recursive = TRUE)
  writeLines(c("name: t", "args:", "  rule: !study settings.house_rule"),
             file.path(d, "spec", "series", "acme_v1", "templates", "t.yml"))
  expect_s3_class(tfl_read_study_spec(d), "tfl_study_spec")
  expect_true("house_rule" %in% tflspec:::.settings_declared(d))
  expect_true(all(c("sd_missing", "style") %in% tflspec:::.settings_declared()))
  # (`!study {...}` with its keys in any order; a series of the option
  # tflspec.series_dir)
  writeLines(c("name: t", "args:", "  rule: !study {fallback: 1, key: settings.house_rule}"),
             file.path(d, "spec", "series", "acme_v1", "templates", "t.yml"))
  expect_true("house_rule" %in% tflspec:::.settings_declared(d))
  od <- withr::local_tempdir()
  dir.create(file.path(od, "own_v1"))
  writeLines("  x: !study 'settings.own_rule'", file.path(od, "own_v1", "t.yml"))
  withr::local_options(tflspec.series_dir = od)
  expect_true("own_rule" %in% tflspec:::.settings_declared())
  # (the converter's study, its folder not known: only the old settings stop)
  expect_identical(tflspec:::.study_yml_form_check(list(settings = list(house = 1))),
                   list(settings = list(house = 1)))
  expect_identical(keys_err(tflspec:::.study_yml_form_check(list(settings = list(rounding = "r"))))$keys,
                   "settings: rounding")
})

test_that("keys: study_id is taken (the ARS reader's and writer's)", {
  expect_identical(NROW(tflspec:::.study_yml_key_problems(list(keys = list(study_id = "S-1")))), 0L)
})

test_that("spec/defaults.yml ai: is an old form: the AI kit's settings are study.yml's", {
  d <- withr::local_tempdir()
  write_study_yml(d, "study_id: S-1")
  dir.create(file.path(d, "spec"))
  writeLines(c("ai:", "  shell_footnotes: table", "  mystery: 1"), file.path(d, "spec", "defaults.yml"))
  e <- keys_err(tfl_read_study_spec(d))
  expect_identical(e$keys, "ai")
  expect_identical(e$file, "spec/defaults.yml")
  expect_identical(e$problems$form, "defaults_ai")
  expect_match(conditionMessage(e), "study.yml `ai:`", fixed = TRUE)
  expect_identical(keys_err(tflspec:::.ai_spec_settings(d))$file, "spec/defaults.yml")
  r <- tfl_check_spec(d)
  expect_true("defaults.yml: ai" %in% r$item[r$part == "file"])
})

test_that("spec/defaults.yml: the whole study's keys, the page sets, then a block a step; every key it does not take in one stop", {
  d <- withr::local_tempdir()
  write_study_yml(d, "study_id: S-1")
  dir.create(file.path(d, "spec"))
  f <- file.path(d, "spec", "defaults.yml")
  k <- tflspec:::.spec_keys_all()
  expect_identical(k$key[k$part == "defaults"],
                   c("codelists", "adam_meta", "figure_style", "ard_statistics",
                     "styles", "data", "content", "page"))
  expect_identical(k$key[k$part == "defaults_step"], c("defaults", "styles"))
  expect_identical(k$key[k$part == "defaults_page"], "defaults")
  expect_identical(k$key[k$part == "defaults_set"], "page")
  # the current form reads: the page sets complete, the data and content
  # steps' defaults and sets, the study's page over every set
  writeLines(c("styles:",
               "  compact:",
               "    page:",
               "      rtf_style: {font_size_half_points: 14}",
               "      header:", "        first:", "          '1': {left: SET, right: R}",
               "data:", "  defaults: {}",
               "content:", "  defaults:", "    - plan_blanks: {where: between_groups}",
               "  styles:", "    compact:", "      - plan_paginate_rows: {max_rows: 30}",
               "page:", "  defaults:", "    header:", "      first:", "        '1': {left: ACME}"), f)
  s <- tfl_read_study_spec(d)
  expect_identical(s$defaults$content[[1L]]$fn, "plan_blanks")
  expect_identical(s$defaults$page$header$first[["1"]]$left, "ACME")
  expect_identical(s$styles$compact$content[[1L]]$fn, "plan_paginate_rows")
  expect_setequal(names(s$styles$compact$page), c("rtf_style", "header"))
  # (a set as a report takes it: the set's page with the study's over it,
  # a line by its cells)
  set <- tflspec:::.tpl_style_set("compact", s)
  expect_identical(set$page$header$first[["1"]], list(left = "ACME", right = "R"))
  expect_identical(set$page$rtf_style$font_size_half_points, 14L)
  # (and a series' style: its complete page, the study's over it)
  std <- tflspec:::.tpl_style_set("standard", s)$page
  expect_identical(std$header$first[["1"]]$left, "ACME")
  expect_identical(std$header$first[["2"]]$left, "Protocol: {STUDY_ID}")
  # every key it does not take at once: the top, a step's block, a page
  # set's, a typo's near name
  writeLines(c("codelist: {}", "styles:", "  compact:", "    paeg: {}", "content:", "  default: []",
               "  styles: {}", "page:", "  defaults: {}", "  defualts: {}", "mystery: 1"), f)
  e <- keys_err(tfl_read_study_spec(d))
  expect_setequal(e$keys, c("codelist", "styles: compact: paeg", "content: default", "page: defualts",
                            "mystery"))
  m <- conditionMessage(e)
  expect_match(m, "`codelists`", fixed = TRUE)
  expect_match(m, "`defaults`", fixed = TRUE)
  expect_match(m, "`page`", fixed = TRUE)
  # (the read beside the stop: the study without them)
  expect_s3_class(e$spec, "tfl_study_spec")
  # the page sets and a step's named sets are maps by name
  writeLines(c("content:", "  styles: [a, b]"), f)
  expect_identical(keys_err(tfl_read_study_spec(d))$keys, "content: styles")
  writeLines(c("styles: [a, b]"), f)
  expect_identical(keys_err(tfl_read_study_spec(d))$keys, "styles")
  # a name of the content step only reads: the page step has no set of it
  # (CANON-1: a step with none does nothing)
  writeLines(c("content:", "  styles:", "    tight:", "      - plan_blanks: {}"), f)
  s <- tfl_read_study_spec(d)
  expect_null(s$styles$tight$page)
  expect_identical(s$styles$tight$content[[1L]]$fn, "plan_blanks")
  # a page set named as a series' style reads: the study's own (plan 21: no built-in sets)
  writeLines(c("styles:", "  small_table:", "    page: {}"), f)
  expect_length(tfl_read_study_spec(d)$styles$small_table$page, 0L)
})

test_that("spec/defaults.yml: the old forms stop, each with what to write instead (no alias)", {
  d <- withr::local_tempdir()
  write_study_yml(d, "study_id: S-1")
  dir.create(file.path(d, "spec"))
  f <- file.path(d, "spec", "defaults.yml")
  form_of <- function(lines) {
    writeLines(lines, f)
    e <- keys_err(tfl_read_study_spec(d))
    stats::setNames(e$problems$form, e$problems$key)
  }
  expect_identical(form_of(c("styles:", "  compact:", "    page: {}", "    content:", "      - plan_blanks: {}")),
                   c("styles: compact: content" = "defaults_styles"))
  expect_identical(form_of(c("styles:", "  compact:", "    data: {population: SAF}")),
                   c("styles: compact: data" = "defaults_styles_data"))
  expect_identical(form_of(c("page:", "  styles:", "    compact:", "      rtf_style: {font_size_half_points: 14}")),
                   c("page: styles" = "defaults_page_styles"))
  expect_identical(form_of(c("content:", "  - plan_blanks: {}")), c(content = "defaults_content"))
  expect_identical(form_of(c("content: !r plan_blanks()")), c(content = "defaults_content"))
  expect_identical(form_of(c("page:", "  header:", "    first:", "      '1': {left: X}")),
                   c(page = "defaults_page"))
  expect_identical(form_of(c("data:", "  population: SAF")), c(data = "defaults_data"))
  expect_identical(form_of(c("ard:", "  analyses: []")), c(ard = "defaults_analysis"))
  expect_identical(form_of(c("analysis:", "  analyses: []")), c(analysis = "defaults_analysis"))
  expect_identical(form_of(c("ai:", "  run: codex")), c(ai = "defaults_ai"))
  # (the whole `options:` block: its keys are in two places, plan 21.12)
  expect_identical(form_of(c("options: {digits: 3}")), c(options = "defaults_options"))
  expect_identical(form_of(c("options: {rtfreporter.rounding: sas}")), c(options = "defaults_options"))
  writeLines("options: {rtfreporter.rounding: sas}", f)
  msg <- conditionMessage(keys_err(tfl_read_study_spec(d)))
  expect_match(msg, "spec/options.yml:\n      rounding: sas", fixed = TRUE)
  # (a page set's content part: where it goes; the set itself reads)
  writeLines(c("styles:", "  compact:", "    page: {}", "    content:", "      - plan_blanks: {}"), f)
  e <- keys_err(tfl_read_study_spec(d))
  expect_match(conditionMessage(e), "content: styles: <name>:", fixed = TRUE)
  expect_identical(names(e$spec$styles), "compact")
  # (a flat page: a page set is complete, the study's page `page: defaults:`)
  writeLines(c("page:", "  header:", "    first:", "      '1': {left: X}"), f)
  m <- conditionMessage(keys_err(tfl_read_study_spec(d)))
  expect_match(m, "styles: <name>: page:", fixed = TRUE)
  expect_match(m, "page: defaults:", fixed = TRUE)
})

test_that("a typo's near name: the edits scale with the key's length", {
  nn <- tflspec:::.near_name
  expect_true(is.na(nn("by", c("id", "data"))))
  expect_true(is.na(nn("date", c("data", "id"))))
  expect_true(is.na(nn("rule", c("run", "review"))))
  expect_identical(nn("titel", c("title", "tokens")), "title")
  expect_identical(nn("wher", c("where", "id")), "where")
  expect_identical(nn("contnet", c("content", "contents")), "content")
  expect_identical(nn("idd", c("id", "data")), "id")
})

test_that("a study one key stops is checked without it: the key once, the reports' checks run", {
  d <- withr::local_tempdir()
  file.copy(list.files(system.file("extdata", "spec-yaml", package = "tflspec"), full.names = TRUE), d,
            recursive = TRUE)
  writeLines(c("id: T-SUM", "kind: table", "label: Demographics", "common:", "  population: SAF",
               "  treatment: TRT01A", "template:", "  name: tflspec_v1/tflspec_summary", "  by: [TRT01A]", "  continuous: [AGE]",
               "content:", "  - plan_cells: {categorical: '{n:.0f} ({p:.1%})'}"),
             file.path(d, "outputs", "T-SUM.yml"))
  invisible(copy_series_templates(d))
  write_study_yml(d, c("spec_version: 2", "settings: {adam_levels: define_xml, rouding: r}"))
  r <- tfl_check_spec(d)
  hit <- grepl("rouding", paste(r$item, r$message))
  expect_identical(sum(hit), 1L)
  expect_identical(r$item[hit], "study.yml: settings: rouding")
  expect_true(any(r$output_id %in% "T-SUM" & grepl("plan_cells", r$item)))
})

test_that("plot: a figure's settings of maps are plot:, plots: {} is none", {
  d <- withr::local_tempdir()
  f <- file.path(d, "F-1.yml")
  for (p in c("plot: {colours: {CR: darkgreen}}", "plot: {legend_labels: {A: Drug A}}", "plots: {}")) {
    writeLines(c("id: F-1", "kind: figure", "template: {name: tflspec_v1/standard_figure}", p), f)
    expect_s3_class(tfl_read_output(f), "tfl_output")
  }
  writeLines(c("id: F-1", "kind: figure", "template: {name: tflspec_v1/standard_figure}", "plot: {colours: {CR: x}, km: {data: [], content: []}}"), f)
  expect_identical(keys_err(tfl_read_output(f))$keys, "plot")
})

test_that("force: an old form of defaults.yml; the spec beside the stop keeps the file's block", {
  d <- withr::local_tempdir()
  write_study_yml(d, "study_id: S-1")
  dir.create(file.path(d, "spec"))
  f <- file.path(d, "spec", "defaults.yml")
  writeLines(c("force:", "  content:", "    - plan_digit: {rounding: half}", "content:",
               "  defaults:", "    - plan_blanks: {where: between_groups}"), f)
  e <- keys_err(tfl_read_study_spec(d))
  expect_identical(e$keys, "force")
  expect_identical(e$problems$form, "defaults_force")
  tfl_write_study_part(e$spec, "defaults")
  expect_true(any(grepl("rounding: half", readLines(f), fixed = TRUE)))
  # tfl_study_rounding(): one value
  s <- tfl_read_study_spec(system.file("extdata", "spec-yaml", package = "tflspec"))
  expect_error(tfl_study_rounding(s, c("sas", "r")), "one value")
  # a report with no kind: "?"
  g <- file.path(d, "T-1.yml")
  writeLines(c("id: T-1", "plot: {x_label: a}"), g)
  expect_match(conditionMessage(keys_err(tfl_read_output(g))), "not of a ? one", fixed = TRUE)
})

test_that("ai: the keys it takes; shell_footnotes read, the old names stop", {
  d <- withr::local_tempdir()
  write_study_yml(d, c("study_id: X", "ai:", "  shell_footnotes: table", "  max_rounds: 2"))
  s <- tflspec:::.ai_spec_settings(d)
  expect_identical(s$shell_footnotes, "table")
  expect_identical(s$max_rounds, 2L)
  write_study_yml(d, c("study_id: X", "ai:", "  mystery: 1"))
  e <- keys_err(tflspec:::.ai_spec_settings(d))
  expect_s3_class(e, "tflspec_spec_keys")
  expect_identical(e$keys, "ai: mystery")
})

test_that("ai: shell_code is read from study.yml's ai:", {
  d <- withr::local_tempdir()
  write_study_yml(d, c("study_id: X", "ai:", "  shell_code: '^S[0-9]+$'"))
  expect_s3_class(tfl_read_study_spec(d), "tfl_study_spec")
  expect_identical(yaml::read_yaml(file.path(d, "study.yml"))$ai$shell_code, "^S[0-9]+$")
})

test_that("a report: every key it does not take, its maps' too, in one stop naming the file", {
  d <- withr::local_tempdir()
  f <- file.path(d, "T-1.yml")
  writeLines(c("id: T-1", "kind: table", "template: {name: tflspec_v1/standard_table}", "contnet: []", "layers: [{layer: point}]",
               "ggplot2_version: '4.0'", "last_step: content", "outputs: []",
               "ai: {assumptions: [a], mood: ok}", "common: {population: SAF, popn: x}",
               "data:", "  - {id: ADSL, from: ADSL, wherre: x}",
               "analysis:", "  analyses:", "    - {id: AGE, methd: continuous}"), f)
  e <- keys_err(tfl_read_output(f))
  expect_s3_class(e, "tflspec_spec_keys")
  expect_identical(e$file, "T-1.yml")
  expect_setequal(e$keys, c("contnet", "layers", "ggplot2_version", "last_step", "outputs", "ai: mood",
                            "common: popn", "data: ADSL: wherre", "analysis: analyses: AGE: methd"))
  p <- e$problems
  expect_identical(p$near[p$key == "contnet"], "content")
  expect_identical(p$kind[p$key == "ggplot2_version"], "kind")
  expect_identical(p$kind[p$key == "last_step"], "later")
  expect_identical(p$form[p$key == "layers"], "report_layers")
  expect_identical(p$form[p$key == "outputs"], "report_outputs")
  m <- conditionMessage(e)
  expect_match(m, "^T-1.yml: 9 keys it does not take:")
  expect_match(m, "`ggplot2_version`: a key of a figure report, not of a table one", fixed = TRUE)
  expect_match(m, "Your own memo: write it under `note:` or in a `#` comment", fixed = TRUE)
  expect_match(m, "a table report takes `id`, `kind`, `label`", fixed = TRUE)
  # last_step: page is read
  writeLines(c("id: T-1", "kind: table", "template: {name: tflspec_v1/standard_table}", "last_step: page"), f)
  expect_identical(tfl_read_output(f)$last_step, "page")
})

test_that("plot / plots: the value's shape names the other key; contents: is an old form", {
  d <- withr::local_tempdir()
  f <- file.path(d, "F-1.yml")
  writeLines(c("id: F-1", "kind: figure", "template: {name: tflspec_v1/standard_figure}", "plot: {km: {theme: bw}}", "contents: [{plan_x: {}}]"), f)
  e <- keys_err(tfl_read_output(f))
  expect_setequal(e$keys, c("plot", "contents"))
  expect_match(conditionMessage(e), "`plot`: holds plots by name, which is `plots:`", fixed = TRUE)
  expect_identical(e$problems$form[e$problems$key == "contents"], "contents")
  expect_match(conditionMessage(e), "`contents`: a report's `contents:", fixed = TRUE)
  writeLines(c("id: F-1", "kind: figure", "template: {name: tflspec_v1/standard_figure}", "plots: {theme: bw}", "content: {plan_x: {}}"), f)
  e <- keys_err(tfl_read_output(f))
  expect_setequal(e$keys, c("plots", "content"))
  expect_match(conditionMessage(e), "several objects on the report's pages are named items of it",
               fixed = TRUE)
})

test_that("tfl_check_spec(): a report's keys are rows, not one unreadable file", {
  d <- withr::local_tempdir()
  write_study_yml(d, "study_id: S-1")
  dir.create(file.path(d, "spec", "outputs"), recursive = TRUE)
  writeLines(c("id: T-1", "kind: table", "template: {name: tflspec_v1/standard_table}", "contnet: []", "mood: ok"), file.path(d, "spec", "outputs", "T-1.yml"))
  r <- tfl_check_spec(d)
  kr <- r[r$part == "file", , drop = FALSE]
  expect_identical(kr$item, c("T-1.yml: contnet", "T-1.yml: mood"))
  expect_true(all(kr$output_id == "T-1" & kr$level == "error"))
})

test_that("the writer writes the list's order: the layer pickers, codelists before data", {
  o <- spec_output("table", "T-1", label = "L", data = list(source = "ard"),
                  codelists = list(SEX = c(M = "Male")),
                  content = list(tfl_item("plan_cells", list(categorical = "{n}"))))
  o$template <- list(name = "x")
  o$note <- "n"
  y <- tflspec:::.output_to_list(o)
  expect_identical(names(y), intersect(tflspec:::.output_keys$key, names(y)))
  expect_lt(match("codelists", names(y)), match("content", names(y)))
  expect_lt(match("template", names(y)), match("codelists", names(y)))
  o$mystery <- 1
  e <- keys_err(tfl_write_output(o, tempfile(fileext = ".yml")))
  expect_identical(e$keys, "mystery")
})

test_that("options.yml: one form; a value it does not take is the classed stop", {
  d <- withr::local_tempdir()
  write_study_yml(d, "study_id: S-1")
  dir.create(file.path(d, "spec"))
  writeLines("rounding: half", file.path(d, "spec", "options.yml"))
  e <- keys_err(tfl_read_study_spec(d))
  expect_s3_class(e, "tflspec_spec_keys")
  expect_identical(e$keys, "rounding")
  expect_match(conditionMessage(e), "takes \"sas\" or \"r\", not \"half\"", fixed = TRUE)
  expect_null(tfl_study_rounding(e$spec))
  writeLines(c("rounding: sas", "page: {}"), file.path(d, "spec", "options.yml"))
  expect_identical(keys_err(tfl_read_study_spec(d))$keys, "page")
  # tfl_study_rounding(): the one reader and writer
  unlink(file.path(d, "spec", "options.yml"))
  s <- tfl_read_study_spec(d)
  expect_null(tfl_study_rounding(s))
  s <- tfl_study_rounding(s, "r")
  expect_identical(tfl_study_rounding(s), "r")
  f <- tfl_write_study_part(s, "options")
  expect_identical(basename(f), "options.yml")
  expect_identical(readLines(f)[1L], tflspec:::.rounding_yaml("r"))
  expect_identical(tfl_study_rounding(tfl_read_study_spec(d)), "r")
  expect_null(tfl_study_rounding(tfl_study_rounding(s, NULL)))
  expect_error(tfl_study_rounding(list()), "tfl_read_study_spec")
})

test_that("the ARD sheets' study key rounding is an old form: the study's options.yml", {
  p <- tflspec:::.spec_keys_find(list(id = "USUBJID", rounding = "sas"), "keys", "the ARD sheets' study sheet",
                                 "keys", ok = c(tflspec:::.spec_keys_of("keys"), "adam_levels"))
  expect_identical(p$form, "ard_study_rounding")
  expect_match(p$text, "spec/options.yml `rounding: sas`", fixed = TRUE)
})

test_that("the study key output is an old form: the ARD's place is fixed (#1027)", {
  p <- tflspec:::.spec_keys_find(list(id = "USUBJID", output = "output/ard/ard.rds"), "keys",
                                 "study.yml", "keys", ok = tflspec:::.spec_keys_of("keys"))
  expect_identical(p$form, "ard_study_output")
  expect_match(p$text, "output/ard/report/<id>.rds", fixed = TRUE)
  expect_match(p$text, "remove the key", fixed = TRUE)
})

test_that("CG-3: the tables sheet's header_n is col_header_values; header_n stops naming it", {
  sp <- tfl_table_spec(tables = data.frame(cols = "BGRADE", col_header_values = "n = page | N = table"))
  expect_identical(tflspec:::.ard_spec_table_args(sp)$col_header_values, list(n = "page", N = "table"))
  expect_error(tfl_table_spec(tables = data.frame(cols = "BGRADE", header_n = "table")),
               "it is named `col_header_values`", fixed = TRUE)
})

# ---- an analysis's keys: its own and its function's arguments -----------------
# (coordinator rule 11-29, #924)

# A report file of one analysis (its method and keys `extra`), read
ak_read <- function(method, extra = character()) {
  f <- tempfile(fileext = ".yml")
  on.exit(unlink(f))
  writeLines(c("id: T-1", "kind: table", "template: {name: tflspec_v1/standard_table}", "data:", "  - {id: adsl_sub, from: ADSL}",
               "analysis:", "  analyses:", "    - id: A", paste0("      method: ", method),
               "      data: adsl_sub", "      variables: [AGE]", paste0("      ", extra),
               "content: []"), f)
  tfl_read_output(f)
}

test_that("an analysis takes its own keys and the schema's arguments of its method", {
  # cards::ard_summary (the schema's): stat_label, statistic are its arguments
  expect_no_warning(o <- ak_read("cards::ard_summary", c("stat_label: {AGE: {mean: Average}}",
                                                         "statistic: !r 'list(AGE = c(\"mean\"))'")))
  expect_false(is.null(o$ard$analyses[[1L]]$stat_label))
  # a keyword's function: categorical is cards::ard_tabulate
  expect_no_warning(ak_read("categorical", "stat_label: {AGE: {n: Count}}"))
  # neither a key nor an argument: a stop, the hint among the arguments too
  e <- keys_err(ak_read("cards::ard_summary", "stat_lable: {AGE: {mean: Average}}"))
  expect_s3_class(e, "tflspec_spec_keys")
  expect_match(conditionMessage(e),
               "`analysis: analyses: A: stat_lable`: not a key: a typo? did you mean `analysis: analyses: A: stat_label:`?",
               fixed = TRUE)
  expect_match(conditionMessage(e), "an analysis of cards::ard_summary takes `id`", fixed = TRUE)
  expect_error(ak_read("cards::ard_summary", "nmae: x"), "`analysis: analyses: A: nmae`: not a key.",
               fixed = TRUE, class = "tflspec_spec_keys")
  # a name of both is the analysis's own: ard_categorical_ci's `method` goes in args
  expect_no_warning(o <- ak_read("cardx::ard_categorical_ci", "args: !r 'method = \"wilson\"'"))
  expect_identical(o$ard$analyses[[1L]]$method, "cardx::ard_categorical_ci")
  # a keyword with no function (custom) takes its own keys only
  expect_error(ak_read("custom", "stat_label: x"), "not a key", class = "tflspec_spec_keys")
})

test_that("a function the schema does not know: its formals; one that cannot be found: any key", {
  # a study's own function (fictional), found as the program finds it
  assign("ak_fn_plain", function(data, variables, conf_level = 0.95) NULL, envir = globalenv())
  assign("ak_fn_dots", function(data, variables, ...) NULL, envir = globalenv())
  on.exit(rm(list = c("ak_fn_plain", "ak_fn_dots"), envir = globalenv()), add = TRUE)
  expect_no_warning(ak_read("ak_fn_plain", "conf_level: 0.9"))
  expect_error(ak_read("ak_fn_plain", "conf_levl: 0.9"), "did you mean `analysis: analyses: A: conf_level:`?",
               fixed = TRUE, class = "tflspec_spec_keys")
  expect_error(ak_read("ak_fn_plain", "anything: 1"), "an analysis of ak_fn_plain takes", fixed = TRUE,
               class = "tflspec_spec_keys")
  # a function with `...`: any key goes to it; one a typo away from a key is warned of
  expect_no_warning(o <- ak_read("ak_fn_dots", "anything: 1"))
  expect_false(is.null(o$ard$analyses[[1L]]$anything))
  expect_warning(ak_read("ak_fn_dots", "variabls: [SEX]"),
                 "`analysis: analyses: A: variabls`: a typo? did you mean `analysis: analyses: A: variables:`?",
                 fixed = TRUE)
  # a function that cannot be found: no stop here (its own check says so),
  # a typo warned of
  expect_no_warning(ak_read("ak_fn_gone", "conf_level: 0.9"))
  expect_warning(ak_read("cards::ard_no_such_fn", "variabls: [SEX]"), "did you mean `analysis: analyses: A: variables:`?",
                 fixed = TRUE)
})
