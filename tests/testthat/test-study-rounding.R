# The study's rounding has one place, spec/options.yml `rounding:` (the
# 12-01 decisions, PR-1; before it defaults.yml `force:`, canon 1.33).  It is
# written once, in the setup every report and ARD program sources (options(
# rtfreporter.rounding = , cards.round_type = )); a table's own
# plan_digits(rounding = ) of another value is warned of and takes the
# study's; the old places of the rounding stop.

sr_study <- function(rounding = "sas") {
  st <- tfl_read_study_spec(system.file("extdata", "spec-yaml", package = "tflspec"))
  tfl_study_rounding(st, rounding)
}
sr_output <- function(content = list(), kind = "table") {
  spec_output(kind, "T-9", common = list(population = "SAF"), content = c(list(
    tfl_item("table_plan", list(cols = "TRT01A")),
    tfl_item("plan_digits", list(AGE = 0))), content))
}
# a copy of the spec-yaml study (its files beside outputs/), defaults.yml
# with `dflt` lines over its own first lines, study.yml with `study` lines
# and options.yml with the `opts` lines (none: no file)
sr_dir <- function(dflt = character(), study = character(), opts = character()) {
  d <- tempfile("sr-study")
  dir.create(file.path(d, "outputs"), recursive = TRUE)
  src <- system.file("extdata", "spec-yaml", package = "tflspec")
  file.copy(file.path(src, "outputs", "T-14-1-1.yml"), file.path(d, "outputs"))
  writeLines(c(dflt, readLines(file.path(src, "defaults.yml"))), file.path(d, "defaults.yml"))
  writeLines(c(readLines(file.path(src, "study.yml")), study), file.path(d, "study.yml"))
  if (length(opts)) writeLines(opts, file.path(d, "options.yml"))
  d
}

test_that("options.yml `rounding:` holds the study's rounding; the setup writes it", {
  d <- sr_dir(opts = "rounding: r")
  on.exit(unlink(d, recursive = TRUE), add = TRUE)
  copy_series_templates(d, series = "tflspec_v1")
  st <- tfl_read_study_spec(d)
  expect_identical(tflspec:::.study_rounding(st), "r")
  expect_identical(st$options$rounding, "r")
  expect_identical(tfl_study_rounding(st), "r")
  # (no layer's card: the defaults' content does not have it)
  expect_false(any(vapply(st$defaults$content, function(it) identical(it$fn, "plan_digits"), NA)))
  setup <- tfl_report_setup_code(st)
  expect_true(any(grepl("rtfreporter.rounding = \"r\"", setup, fixed = TRUE)))
  expect_true(any(grepl("cards.round_type = \"round-to-even\"", setup, fixed = TRUE)))
  expect_identical(tfl_study_setup_code(st)[1:2], c(
    "# the study's rounding (every ARD and report program)",
    "options(rtfreporter.rounding = \"r\", cards.round_type = \"round-to-even\")"))
  # a study that says none: no options()
  st0 <- tfl_read_study_spec(system.file("extdata", "spec-yaml", package = "tflspec"))
  expect_null(tflspec:::.study_rounding(st0))
  expect_false(any(grepl("rounding|round_type", tfl_report_setup_code(st0))))
})

test_that("options.yml takes `rounding`, `tokens` and `options`; a key it does not take and a bad value stop", {
  # a key it does not take
  d <- sr_dir(opts = c("rounding: sas", "roundin: r"))
  on.exit(unlink(d, recursive = TRUE), add = TRUE)
  copy_series_templates(d, series = "tflspec_v1")
  e <- tryCatch(tfl_read_study_spec(d), tflspec_spec_keys = function(e) e)
  expect_s3_class(e, "tflspec_spec_keys")
  expect_match(conditionMessage(e), "options.yml takes `rounding`, `tokens`, `options`", fixed = TRUE)
  # the value is sas or r, spelled so
  d2 <- sr_dir(opts = "rounding: iec60559")
  on.exit(unlink(d2, recursive = TRUE), add = TRUE)
  copy_series_templates(d2, series = "tflspec_v1")
  e <- tryCatch(tfl_read_study_spec(d2), tflspec_spec_keys = function(e) e)
  expect_identical(e$keys, "rounding")
  expect_match(conditionMessage(e), "takes \"sas\" or \"r\", not \"iec60559\"", fixed = TRUE)
  # tokens are a map
  d3 <- sr_dir(opts = "tokens: [a, b]")
  on.exit(unlink(d3, recursive = TRUE), add = TRUE)
  expect_error(tfl_read_study_spec(d3), "is a map", fixed = TRUE)
  # a study with no options.yml: no rounding, no tokens
  d4 <- sr_dir()
  on.exit(unlink(d4, recursive = TRUE), add = TRUE)
  copy_series_templates(d4, series = "tflspec_v1")
  st <- tfl_read_study_spec(d4)
  expect_null(st$options$rounding)
  expect_identical(st$options$tokens, list())
})

test_that("defaults.yml `force:` is an old form: it stops, naming options.yml `rounding:`", {
  d <- sr_dir(c("force:", "  content:", "    - plan_digits: {rounding: r}"))
  on.exit(unlink(d, recursive = TRUE), add = TRUE)
  copy_series_templates(d, series = "tflspec_v1")
  e <- tryCatch(tfl_read_study_spec(d), tflspec_spec_keys = function(e) e)
  expect_s3_class(e, "tflspec_spec_keys")
  expect_identical(e$keys, "force")
  expect_identical(e$problems$form, "defaults_force")
  expect_match(conditionMessage(e), "spec/defaults.yml `force:` is no longer read: the study's rounding is spec/options.yml `rounding: r`",
               fixed = TRUE)
  expect_true("defaults_force" %in% tflspec:::.old_forms()$id)
})

test_that("options.yml `tokens:` is the lowest layer of the token lookup", {
  # (the sample's study.yml says COMPANY, STATUS and ANALYSIS_TYPE)
  d <- sr_dir(opts = c("rounding: sas", "tokens:", "  COMPANY: Options Co", "  STATUS: DRAFT0",
                       "  EXTRA: from options"))
  on.exit(unlink(d, recursive = TRUE), add = TRUE)
  copy_series_templates(d, series = "tflspec_v1")
  st <- tfl_read_study_spec(d)
  expect_identical(st$options$tokens$EXTRA, "from options")
  tk <- tflspec:::.study_tokens(st)
  # study.yml over options.yml; options.yml where study.yml says none
  expect_identical(tk$COMPANY, "Sample Pharma")
  expect_identical(tk$STATUS, "DRAFT")
  expect_identical(tk$EXTRA, "from options")
  expect_identical(tk$ANALYSIS_TYPE, "Final Analysis")
  # a report's own top-level tokens: goes over both
  pg <- tflspec:::.tokens_resolve(
    spec_output("table", "T-1", tokens = list(COMPANY = "Own", EXTRA = "own too")), st)
  expect_identical(pg$tokens$COMPANY, "Own")
  expect_identical(pg$tokens$EXTRA, "own too")
  expect_identical(pg$tokens$STATUS, "DRAFT")
  # the options.yml's tokens alone: the study has none of its own
  d2 <- sr_dir(opts = c("tokens:", "  EXTRA: from options"))
  on.exit(unlink(d2, recursive = TRUE), add = TRUE)
  writeLines("spec_version: 2", file.path(d2, "study.yml"))
  expect_identical(tflspec:::.study_tokens(tfl_read_study_spec(d2)), list(EXTRA = "from options"))
})

test_that("the old places of the rounding stop, naming the file and `force:`", {
  # study.yml `settings: rounding`
  d <- sr_dir(study = "  rounding: r")
  on.exit(unlink(d, recursive = TRUE), add = TRUE)
  writeLines(sub("^settings: \\{adam_levels: define_xml\\}$", "settings:\n  adam_levels: define_xml",
                 readLines(file.path(d, "study.yml"))), file.path(d, "study.yml"))
  copy_series_templates(d, series = "tflspec_v1")
  e <- tryCatch(tfl_read_study_spec(d), error = function(e) e)
  expect_s3_class(e, "tflspec_spec_keys")
  expect_identical(e$problems$form, "settings_rounding")
  expect_match(conditionMessage(e), "study.yml: a key it does not take:", fixed = TRUE)
  expect_match(conditionMessage(e), "`settings: rounding`: study.yml `settings: rounding` is no longer read",
               fixed = TRUE)
  expect_match(conditionMessage(e), "the study's rounding is spec/options.yml `rounding: r`", fixed = TRUE)
  expect_match(conditionMessage(e), "\n      rounding: r", fixed = TRUE)
  # a plan_digits(rounding = ) card in defaults.yml's content step
  d2 <- sr_dir()
  on.exit(unlink(d2, recursive = TRUE), add = TRUE)
  writeLines(c("content:", "  defaults:", "    - plan_digits: {rounding: sas}"), file.path(d2, "defaults.yml"))
  copy_series_templates(d2, series = "tflspec_v1")
  e <- tryCatch(tfl_read_study_spec(d2), error = function(e) e)
  expect_identical(e$form, "content_rounding")
  expect_match(conditionMessage(e), "spec/defaults.yml `content: defaults:`", fixed = TRUE)
  expect_match(conditionMessage(e), "spec/options.yml `rounding: sas`", fixed = TRUE)
  # ... and in a set of the content step
  d3 <- sr_dir()
  on.exit(unlink(d3, recursive = TRUE), add = TRUE)
  writeLines(c("content:", "  styles:", "    house:", "      - plan_digits: {rounding: r, AGE: 1}"),
             file.path(d3, "defaults.yml"))
  copy_series_templates(d3, series = "tflspec_v1")
  e <- tryCatch(tfl_read_study_spec(d3), error = function(e) e)
  expect_identical(e$form, "content_rounding")
  expect_match(conditionMessage(e), "`content: styles: house:`", fixed = TRUE)
  # cards' option, by cards' names: the options.yml that says the same, `rounding: r`
  for (v in list(c("round-to-even", "r"), c("round-half-up", "sas"))) {
    # (in defaults.yml, the whole `options:` is an old form that names it; in options.yml
    # `options:` the rounding's own option is one)
    d5 <- sr_dir(c("options:", paste0("  cards.round_type: ", v[1L])))
    copy_series_templates(d5, series = "tflspec_v1")
    e5 <- tryCatch(tfl_read_study_spec(d5), tflspec_spec_keys = function(e) e)
    unlink(d5, recursive = TRUE)
    expect_identical(e5$problems$form, "defaults_options")
    expect_match(conditionMessage(e5), paste0("spec/options.yml:\n      rounding: ", v[2L]), fixed = TRUE)
    d4 <- sr_dir(opts = c("options:", paste0("  cards.round_type: ", v[1L])))
    copy_series_templates(d4, series = "tflspec_v1")
    e <- tryCatch(tfl_read_study_spec(d4), tflspec_spec_keys = function(e) e)
    unlink(d4, recursive = TRUE)
    expect_identical(e$problems$form, "options_rounding")
    expect_match(conditionMessage(e), paste0("rounding: ", v[2L], "
|rounding: ", v[2L], "$"), info = v[1L])
    expect_match(conditionMessage(e), paste0("spec/options.yml `rounding: ", v[2L], "`"), fixed = TRUE)
  }
  expect_match(tflspec:::.old_forms()$was[tflspec:::.old_forms()$id == "options_rounding"],
               "`rtfreporter.rounding`, `cards.round_type`", fixed = TRUE)
  # both are in the old forms' list the spec_version stop gives
  expect_true(all(c("settings_rounding", "content_rounding") %in% tflspec:::.old_forms()$id))
})

test_that("the study's rounding is the setup's option, not the report's code", {
  st <- sr_study("sas")
  setup <- tfl_report_setup_code(st)
  expect_true(any(grepl("rtfreporter.rounding = \"sas\"", setup, fixed = TRUE)))
  code <- tfl_content_code(tfl_resolve_output(sr_output(), st))
  expect_false(any(grepl("rounding", code, fixed = TRUE)))
  expect_true(any(grepl("plan_digits(AGE = 0)", code, fixed = TRUE)))
  # the resolved report has no card of it: an in-process run sets the
  # option as the setup does (.study_rounding_option())
  ro <- tfl_resolve_output(sr_output(), st)
  r <- unlist(lapply(Filter(function(it) it$fn == "plan_digits", ro$content), function(it) it$args$rounding))
  expect_null(r)
})

test_that("a table's own rounding: the study's, warned of when it differs; a listing is left alone", {
  a <- sr_study("sas")
  b <- sr_study("r")
  expect_false(identical(tfl_report_setup_code(a), tfl_report_setup_code(b)))
  expect_identical(tfl_content_code(tfl_resolve_output(sr_output(), a)),
                   tfl_content_code(tfl_resolve_output(sr_output(), b)))
  # another value: a warning, and the forced value (the setup's: not in the code)
  own <- sr_output(list(tfl_item("plan_digits", list(rounding = "r"))))
  expect_warning(ro <- tfl_resolve_output(own, a), class = "tflspec_force_over")
  expect_warning(tfl_resolve_output(own, a), "the study's rounding is \"sas\"", fixed = TRUE)
  r <- unlist(lapply(Filter(function(it) it$fn == "plan_digits", ro$content), function(it) it$args$rounding))
  expect_identical(r, "sas")
  code <- suppressWarnings(tfl_content_code(tfl_resolve_output(own, a)))
  expect_false(any(grepl("rounding", code, fixed = TRUE)))
  # the forced value itself: nothing to say
  expect_no_warning(ro <- tfl_resolve_output(own, b))
  expect_false(any(grepl("rounding", tfl_content_code(ro), fixed = TRUE)))
  # an !unset of it cannot take it off: a warning, the forced value
  un <- sr_output(list(tfl_item("plan_digits", list(rounding = tfl_unset()))))
  expect_warning(tfl_resolve_output(un, a), "plan_digits(rounding = !unset) is not used", fixed = TRUE)
  # (the provenance says where the value came from)
  ro <- suppressWarnings(tfl_resolve_output(own, a, provenance = TRUE))
  pd <- Filter(function(it) it$fn == "plan_digits" && !is.null(it$args$rounding), ro$content)
  expect_identical(pd[[1L]]$arg_from[["rounding"]], "force")
  # a listing has no table content: skipped, in silence
  li <- sr_output(list(tfl_item("plan_digits", list(rounding = "r"))), kind = "listing")
  expect_no_warning(tfl_resolve_output(li, a))
  # a study that says none: a report's own rounding stays, in its code
  st0 <- sr_study(NULL)
  expect_no_warning(ro <- tfl_resolve_output(own, st0))
  expect_true(any(grepl("rounding = \"r\"", tfl_content_code(ro), fixed = TRUE)))
  expect_false(any(grepl("rtfreporter.rounding", tfl_report_setup_code(st0), fixed = TRUE)))
})

test_that("a content of objects: the study's rounding reaches each object's calls", {
  a <- sr_study("sas")
  rd <- function(txt) {
    f <- tempfile(fileext = ".yml")
    on.exit(unlink(f), add = TRUE)
    writeLines(txt, f)
    tfl_read_output(f)
  }
  obj <- rd(c("id: T-9", "kind: table", "template: {name: tflspec_v1/standard_table}", "content:",
              "  - name: plan", "    from: ard", "    calls:",
              "      - table_plan: {cols: TRT01A}",
              "      - plan_digits: {rounding: r}",
              "  - name: plan2", "    from: ard", "    calls:",
              "      - table_plan: {cols: TRT01A}",
              "      - plan_digits: {rounding: !unset}"))
  w <- character()
  ro <- withCallingHandlers(tfl_resolve_output(obj, a), tflspec_force_over = function(c) {
    w <<- c(w, c$value)
    invokeRestart("muffleWarning")
  })
  expect_setequal(w, c("\"r\"", "!unset"))
  r <- unlist(lapply(ro$content, function(card) lapply(Filter(function(it) it$fn == "plan_digits",
                                                              card$items), function(it) it$args$rounding)))
  expect_true(all(r == "sas"))
  expect_true(all(vapply(ro$content, function(card) card$form, "") == "map"))
})

test_that("tfl_check_spec() lists a rounding the study's replaces", {
  skip_on_cran()
  d <- sr_dir(opts = "rounding: sas")
  on.exit(unlink(d, recursive = TRUE), add = TRUE)
  f <- file.path(d, "outputs", "T-14-1-1.yml")
  x <- readLines(f)
  at <- grep("^  - plan_digits: \\{continuous:", x)
  expect_length(at, 1L)
  x[at] <- sub("{continuous:", "{rounding: r, continuous:", x[at], fixed = TRUE)
  writeLines(x, f)
  p <- tfl_check_spec(d, adam = FALSE)
  hit <- p[p$output_id %in% "T-14-1-1" & p$item %in% "plan_digits$rounding", , drop = FALSE]
  expect_identical(nrow(hit), 1L)
  expect_identical(hit$level, "warning")
  expect_match(hit$message, "the study's rounding is \"sas\"", fixed = TRUE)
})

test_that("the writers write options.yml: tfl_write_study_part(), the converter, the sheets", {
  d <- sr_dir(opts = c("rounding: r", "tokens:", "  COMPANY: Sample Pharma"))
  on.exit(unlink(d, recursive = TRUE), add = TRUE)
  copy_series_templates(d, series = "tflspec_v1")
  st <- tfl_read_study_spec(d)
  # the builder's path: tfl_study_rounding(), written by tfl_write_study_part()
  st <- tfl_study_rounding(st, "sas")
  tfl_write_study_part(st, "options")
  y <- yaml::read_yaml(file.path(d, "options.yml"))
  expect_identical(y$rounding, "sas")
  expect_identical(y$tokens, list(COMPANY = "Sample Pharma"))
  # (defaults.yml is no builder's: its writer stops)
  expect_error(tfl_write_study_part(st, "defaults"), "no builder writes here", fixed = TRUE)
  expect_identical(tflspec:::.study_rounding(tfl_read_study_spec(d)), "sas")
  # (none: the rounding is gone, the tokens are kept)
  st <- tfl_study_rounding(st, NULL)
  tfl_write_study_part(st, "options")
  y <- yaml::read_yaml(file.path(d, "options.yml"))
  expect_null(y$rounding)
  expect_identical(y$tokens, list(COMPANY = "Sample Pharma"))
  expect_null(tflspec:::.study_rounding(tfl_read_study_spec(d)))
  expect_error(tfl_study_rounding(st, "half"), "takes \"sas\" or \"r\"", fixed = TRUE)
  # the sheets: the study sheet's key `rounding` is the study's, both ways
  st <- tfl_study_rounding(st, "r")
  expect_identical(st$options$tokens$COMPANY, "Sample Pharma")
  sh <- tfl_sheets_from_spec(st, tfl_read_outputs(d))
  expect_identical(sh$table$study$value[sh$table$study$key == "rounding"], "r")
  expect_null(sh$study$settings$rounding)
  to <- tempfile("sr-yaml")
  on.exit(unlink(to, recursive = TRUE), add = TRUE)
  # (sheets with no study_options, into a folder with no options.yml: the
  # company's tokens are kept in study.yml)
  sh0 <- sh
  sh0$study_options <- NULL
  copy_series_templates(to, series = "tflspec_v1")
  suppressWarnings(suppressMessages(tfl_yaml_from_sheets(sh0, to)))
  expect_null(yaml::read_yaml(file.path(to, "study.yml"))$settings$rounding)
  expect_identical(yaml::read_yaml(file.path(to, "study.yml"))$tokens$COMPANY, "Sample Pharma")
  expect_identical(yaml::read_yaml(file.path(to, "spec", "options.yml")), list(rounding = "r"))
  # (the study's default cards, its copy's standard_table: no rounding card)
  y <- yaml::read_yaml(file.path(to, "spec", "series", "tflspec_v1", "templates", "standard_table.yml"))
  expect_false(any(grepl("rounding", unlist(y$content), fixed = TRUE)))
  # tfl_yaml_from_sheets() over a folder that has options.yml: only `rounding:`
  # is set, the file's `tokens:` stay
  writeLines(c("rounding: sas", "tokens:", "  COMPANY: Sample Pharma"), file.path(to, "spec", "options.yml"))
  suppressWarnings(suppressMessages(tfl_yaml_from_sheets(sh, to, overwrite = TRUE)))
  expect_identical(yaml::read_yaml(file.path(to, "spec", "options.yml")),
                   list(rounding = "r", tokens = list(COMPANY = "Sample Pharma")))
  # (the sheets carry the company's tokens: a fresh folder, as a bridge
  # converts into, keeps them out of study.yml too)
  expect_identical(sh$study_options$tokens, list(COMPANY = "Sample Pharma"))
  to2 <- tempfile("sr-yaml2")
  on.exit(unlink(to2, recursive = TRUE), add = TRUE)
  copy_series_templates(to2, series = "tflspec_v1")
  suppressWarnings(suppressMessages(tfl_yaml_from_sheets(sh, to2)))
  expect_null(yaml::read_yaml(file.path(to2, "study.yml"))$tokens$COMPANY)
  # (and a token options.yml holds with the same text is not copied into
  # study.yml, where it would shadow the company's)
  expect_null(yaml::read_yaml(file.path(to, "study.yml"))$tokens$COMPANY)
  # tfl_ai_study_init(): the rounding in options.yml, not in study.yml
  ai <- tempfile("sr-ai")
  on.exit(unlink(ai, recursive = TRUE), add = TRUE)
  dir.create(file.path(ai, "adam"), recursive = TRUE)
  saveRDS(tflspec::adsl, file.path(ai, "adam", "adsl.rds"))
  tfl_ai_study_init(ai, adam = "adam", study_id = "SR-AI")
  copy_series_templates(ai, series = "tflspec_v1")
  expect_null(yaml::read_yaml(file.path(ai, "study.yml"))$settings$rounding)
  # (and the sample standard's tokens, inst/extdata/standard/options.yml)
  expect_identical(yaml::read_yaml(file.path(ai, "spec", "options.yml")),
                   list(rounding = "sas", tokens = list(COMPANY = "Sample Pharma", STATUS = "DRAFT")))
  expect_identical(tflspec:::.study_rounding(tfl_read_study_spec(ai)), "sas")
})

test_that("a rounding write keeps options.yml `tokens:`: the internal setter, a file with other keys", {
  sp <- tempfile("sr-set")
  dir.create(sp)
  on.exit(unlink(sp, recursive = TRUE), add = TRUE)
  # no file and no rounding: nothing is written
  expect_null(tflspec:::.options_yml_set_rounding(sp, NULL))
  expect_false(file.exists(file.path(sp, "options.yml")))
  tflspec:::.options_yml_set_rounding(sp, "r")
  expect_identical(yaml::read_yaml(file.path(sp, "options.yml")), list(rounding = "r"))
  writeLines(c("rounding: r", "tokens:", "  COMPANY: Sample Pharma", "  STATUS: DRAFT"),
             file.path(sp, "options.yml"))
  tflspec:::.options_yml_set_rounding(sp, "sas")
  expect_identical(yaml::read_yaml(file.path(sp, "options.yml")),
                   list(rounding = "sas", tokens = list(COMPANY = "Sample Pharma", STATUS = "DRAFT")))
  tflspec:::.options_yml_set_rounding(sp, NULL)
  expect_identical(yaml::read_yaml(file.path(sp, "options.yml")),
                   list(tokens = list(COMPANY = "Sample Pharma", STATUS = "DRAFT")))
})

test_that("the workbook's study rounding: in the setup, not in each table's code", {
  sp <- tfl_table_spec(
    tables = data.frame(output_id = "T1", cols = "TRT01A", stringsAsFactors = FALSE),
    study = data.frame(key = "rounding", value = "sas", stringsAsFactors = FALSE))
  expect_identical(tflspec:::.study_rounding(sp), "sas")
  expect_true(any(grepl("rtfreporter.rounding = \"sas\"", tfl_report_setup_code(sp), fixed = TRUE)))
  expect_false(any(grepl("rounding", tfl_table_code(sp, "T1", normalize = FALSE), fixed = TRUE)))
  # the defaults' content the converter writes has no card of it
  items <- tflspec:::.plan_content_from_sheets(sp, NA)
  expect_false(any(vapply(items, function(it) identical(it$fn, "plan_digits"), NA)))
})

# ---- cards formats the ARD's numbers: the study's rounding reaches it ----

sr_ard_spec <- function(rounding = NULL) {
  sp <- exact_spec(list(method = "categorical", population_id = "SAF",
                        by = "TRT01A", variables = "SEX"))
  if (!is.null(rounding)) {
    sp$study[nrow(sp$study) + 1L, "key"] <- "rounding"
    sp$study[nrow(sp$study), "value"] <- rounding
  }
  sp
}
# the numbers cards formats under the options a setup's lines set
sr_cards_under <- function(setup, x, digits = 1) {
  # (a setup line may set rtfreporter's option too: both put back)
  old <- options(cards.round_type = NULL, rtfreporter.rounding = NULL)
  on.exit(options(old), add = TRUE)
  for (l in grep("cards.round_type", setup, value = TRUE, fixed = TRUE)) eval(str2lang(l))
  cards::label_round(digits)(x)
}

test_that("the setup a program writes sets cards' rounding with the study's", {
  st_sas <- tfl_report_setup_code(sr_study("sas"))
  st_r <- tfl_report_setup_code(sr_study("r"))
  expect_true(any(grepl("cards.round_type = \"round-half-up\"", st_sas, fixed = TRUE)))
  expect_true(any(grepl("cards.round_type = \"round-to-even\"", st_r, fixed = TRUE)))
  expect_false(any(grepl("cards.round_type", tfl_report_setup_code(
    tfl_read_study_spec(system.file("extdata", "spec-yaml", package = "tflspec"))), fixed = TRUE)))
  # the workbook's study rounding
  wb <- function(v) tfl_table_spec(
    tables = data.frame(output_id = "T1", cols = "TRT01A", stringsAsFactors = FALSE),
    study = data.frame(key = "rounding", value = v, stringsAsFactors = FALSE))
  expect_true(any(grepl("round-to-even", tfl_report_setup_code(wb("r")), fixed = TRUE)))
  expect_true(any(grepl("round-half-up", tfl_report_setup_code(wb("sas")), fixed = TRUE)))
  # and the numbers that setup gives: a tie at 1 decimal, and at none
  expect_identical(sr_cards_under(st_r, c(0.25, 2.5), 0), c("0", "2"))
  expect_identical(sr_cards_under(st_r, 0.25), "0.2")
  expect_identical(sr_cards_under(st_sas, c(0.25, 2.45)), c("0.3", "2.5"))
  expect_identical(sr_cards_under(st_sas, 2.5, 0), "3")
})

test_that("the ARD program's setup sets cards' rounding with the study's", {
  none <- tfl_ard_code(sr_ard_spec(), part = "setup")
  expect_false(any(grepl("cards.round_type", none, fixed = TRUE)))
  r <- tfl_ard_code(sr_ard_spec("r"), part = "setup")
  s <- tfl_ard_code(sr_ard_spec("sas"), part = "setup")
  expect_true(any(grepl("cards.round_type = \"round-to-even\"", r, fixed = TRUE)))
  expect_true(any(grepl("cards.round_type = \"round-half-up\"", s, fixed = TRUE)))
  # (the whole program carries it too)
  expect_true(any(grepl("round-to-even", tfl_ard_code(sr_ard_spec("r"), save = FALSE), fixed = TRUE)))
  expect_identical(sr_cards_under(r, c(0.25, 2.5), 0), c("0", "2"))
  expect_identical(sr_cards_under(s, c(0.25, 2.5), 0), c("0", "3"))
  expect_identical(sr_cards_under(r, 0.25), "0.2")
  expect_identical(sr_cards_under(s, 0.25), "0.3")
})

test_that("a YAML study's ARD setup carries its rounding", {
  skip_on_cran()
  for (v in c("sas", "r")) {
    dir <- tempfile("sr-ard")
    dir.create(file.path(dir, "spec", "outputs"), recursive = TRUE)
    write_study_yml(dir, c("study_id: SR-1", "keys:", "  id: USUBJID"))
    writeLines(paste0("rounding: ", v), file.path(dir, "spec", "options.yml"))
    writeLines(c("datasets:", "  - dataset: ADSL", "    level: ADaM", "    path: data/adam/adsl.rds",
                 "populations:", "  - id: SAF", "    dataset: ADSL", "    where: !r SAFFL == \"Y\""),
               file.path(dir, "spec", "data.yml"))
    writeLines(c("outputs:", "  - id: T-1", "    kind: table"), file.path(dir, "spec", "toc.yml"))
    writeLines(c("id: T-1", "kind: table", "template: {name: tflspec_v1/standard_table}", "analysis:", "  analyses:",
                 "    - id: AGE", "      method: continuous", "      population: SAF",
                 "      by: [ARM]", "      variables: [AGE]", "content:", "  - table_plan: {cols: ARM}"),
               file.path(dir, "spec", "outputs", "T-1.yml"))
    copy_series_templates(dir, series = "tflspec_v1")
    st <- tfl_read_study_spec(dir)
    expect_identical(tflspec:::.study_rounding(st), v)
    setup <- tfl_ard_code(st, part = "setup")
    expect_true(any(grepl(if (v == "r") "cards.round_type = \"round-to-even\"" else
                            "cards.round_type = \"round-half-up\"", setup, fixed = TRUE)))
    unlink(dir, recursive = TRUE)
  }
})

test_that("an in-process run sets cards' rounding and puts the options back", {
  old <- options(rtfreporter.rounding = NULL, cards.round_type = NULL)
  on.exit(options(old), add = TRUE)
  op <- tflspec:::.study_rounding_option(sr_study("r"))
  expect_identical(getOption("rtfreporter.rounding"), "r")
  expect_identical(getOption("cards.round_type"), "round-to-even")
  expect_identical(cards::label_round(1)(0.25), "0.2")
  options(op)
  expect_null(getOption("rtfreporter.rounding"))
  expect_null(getOption("cards.round_type"))
  op <- tflspec:::.study_rounding_option(sr_study("sas"))
  expect_identical(getOption("cards.round_type"), "round-half-up")
  expect_identical(cards::label_round(1)(0.25), "0.3")
  options(op)
  expect_null(getOption("cards.round_type"))
  # a study that says none leaves both
  options(cards.round_type = "round-to-even")
  st <- sr_study(NULL)
  expect_identical(tflspec:::.study_rounding_option(st), list())
  expect_identical(getOption("cards.round_type"), "round-to-even")
  # tfl_build_ard() leaves cards' option as it found it
  options(cards.round_type = NULL)
  sp <- sr_ard_spec("r")
  d <- exact_dir(exact_data())
  suppressMessages(tfl_build_ard(sp, dir = d, save = FALSE))
  expect_null(getOption("cards.round_type"))
})

test_that("the sheets' setup writes the rounding and cards' in one options() call, as the YAML route", {
  for (v in c("sas", "r")) {
    setup <- tfl_report_setup_code(tfl_table_spec(study = c(rounding = v)))
    hit <- grep("rtfreporter.rounding", setup, value = TRUE, fixed = TRUE)
    expect_length(hit, 1L)
    expect_match(hit, "cards.round_type", fixed = TRUE)
    expect_length(grep("cards.round_type", setup, fixed = TRUE), 1L)
  }
})
