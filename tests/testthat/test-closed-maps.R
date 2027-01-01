# Spec 9-1-1-10 (SR1525), plan_cells() keys 9-1-1-11 (SR1526).
# Maps whose reader goes on with a key it does not take (SR1337 sweep): the one
# table .closed_maps() in R/spec_keys.R, said by tfl_check_spec() and not at the
# read.  Every key a reader reads is in its entry, taken from the readers' CODE
# (not from the shipped files), each entry says a wrong key at its level, and
# nothing shipped gives a finding.

keys_read_by <- function(fns, arg = "d") {
  txt <- unlist(lapply(fns, function(f) paste(deparse(get(f, envir = asNamespace("tflspec"))), collapse = "\n")))
  m <- unlist(regmatches(txt, gregexpr(sprintf("\\b%s(\\$|\\[\\[\")[a-z_]+", arg), txt)))
  unique(sub(sprintf("^%s(\\$|\\[\\[\")", arg), "", m))
}
cm_entry <- function(file, path) {
  for (e in tflspec:::.closed_maps()) if (identical(e$file, file) && identical(e$path, path)) return(e)
  stop("no entry")
}

test_that("a param's keys: every key the readers read is in the table (SR1525)", {
  read <- keys_read_by(c(".arg_row", ".arg_values", ".arg_range", ".arg_names_key", ".arg_passes_to",
                         ".arg_placeholders", ".arg_columns"), "d")
  read <- c(read, keys_read_by(".arg_columns", "cd"))
  read <- setdiff(read, c("data", "label_en", "label_ja", "help_en", "help_ja", "maps_to"))   # (`d$data`: a variable; the rest: what .arg_columns() writes; `maps_to`: an old form, read to be refused)
  expect_true(length(read) > 20L)
  expect_identical(setdiff(read, tflspec:::.closed_param_keys), character())
  expect_true(all(c("ard_arg", "missing", "item_id", "only_with", "passes_to") %in% tflspec:::.closed_param_keys))
})

test_that("a derive entry takes its operation's options, from .tr_derive_ops (SR1525)", {
  f <- tflspec:::.closed_derive_keys
  expect_setequal(f(list(`if` = "{x}", then = "a", `else` = "b"), "derive"), c("if", "then", "else", "is", "has"))
  expect_setequal(f(list(pairs = "{x}", key = "k", value = "v"), "derive"), c("pairs", "key", "value", "indent"))
  expect_null(f(list(zzz = 1), "derive"))
})

test_that("each entry says a wrong key at its level, with the near key and the keys it takes (SR1525)", {
  y <- yaml::yaml.load(paste(c(
    "params:", "  p: {type: string, defualt: a, input: text}",
    "derive:", "  d: {join: '{p}', sepp: ','}"), collapse = "\n"))
  r <- tflspec:::.closed_maps_rows(y, "t.yml", "template")
  expect_identical(r$level, c("error", "error"))
  expect_match(r$message[1L], "did you mean `params: p: default:`", fixed = TRUE)
  expect_match(r$message[1L], "a param takes `choices`", fixed = TRUE)
  expect_match(r$message[2L], "did you mean `derive: d: sep:`", fixed = TRUE)
  # (warning level: a key of one's own may be kept)
  r <- tflspec:::.closed_maps_rows(list(outputs = list(list(id = "T-1", lable = "x", mine = 1))), "toc.yml", "toc")
  expect_identical(r$level, c("warning", "warning"))
  expect_match(r$message[1L], "did you mean `outputs: [1]: label:`", fixed = TRUE)
  expect_match(r$message[2L], "is not a key tflspec reads", fixed = TRUE)
  r <- tflspec:::.closed_maps_rows(list(adam_meta = list(variables = list(list(dataset = "ADSL", codelst = "CL")))),
                                   "define_xml.yml", "define_xml")
  expect_identical(r$level, "error")
  expect_match(r$message, "did you mean `adam_meta: variables: [1]: codelist:`", fixed = TRUE)
  r <- tflspec:::.closed_maps_rows(list(codelists = list(SEX = list(list(value = "F", lable = "Female")))), "T-1.yml", "report")
  expect_identical(r$level, "warning")
  r <- tflspec:::.closed_maps_rows(list(page = list(report = list(ard_sorce = "x"))), "T-1.yml", "report")
  expect_match(r$message, "did you mean `page: report: ard_source:`", fixed = TRUE)
  r <- tflspec:::.closed_maps_rows(list(page = list(footer = list(`1` = list(left = "a"), zzz = 1))), "T-1.yml", "report")
  expect_identical(r$level, "error")
  expect_match(r$message, "`page: footer: zzz`: a line of `page:` is a map of cells", fixed = TRUE)
  r <- tflspec:::.closed_maps_rows(list(figure_style = list(colours = list(list(naem = "a")),
                                                            settings = list(list(kye = "a")))), "defaults.yml", "defaults")
  expect_identical(r$level, c("warning", "error"))
})

test_that("a param's old `maps_to:` names `passes_to:`, a column's too (SR1525)", {
  y <- yaml::yaml.load(paste(c(
    "params:", "  p: {type: string, maps_to: t.x}",
    "  q: {type: table, columns: {c: {type: string, maps_to: t.y}}}"), collapse = "\n"))
  r <- tflspec:::.closed_maps_rows(y, "t.yml", "template")
  expect_identical(r$level, c("error", "error"))
  expect_identical(r$message, sprintf("`%s`: is no longer read; write `passes_to:` (the same value).",
                                      c("params: p: maps_to", "params: q: columns: c: maps_to")))
  # (another unknown key keeps its own line)
  r <- tflspec:::.closed_maps_rows(yaml::yaml.load("params: {p: {type: string, zzz: 1}}"), "t.yml", "template")
  expect_match(r$message, "is not a key of a param and is not read", fixed = TRUE)
})

test_that("a figure style's old `colors:` stops and names `colours:` (SR0723)", {
  y <- list(figure_style = list(colors = list(list(palette = "p", colour = "red"))))
  for (kind in c("defaults", "template")) {
    r <- tflspec:::.closed_maps_rows(y, "x.yml", kind)
    expect_identical(r$level, "error")
    expect_match(r$message, "old name of the colour table: write `figure_style: colours:`", fixed = TRUE)
  }
  expect_error(tflspec:::.fig_style_study(y$figure_style), "write `figure_style: colours:`", fixed = TRUE)
  expect_error(tfl_setup_program("fig_setup", standards = list(figure_colors = data.frame())), "`figure_colours`", fixed = TRUE)
})

test_that("`like:` in a param is not a key: an error, with the keys a param takes (SR1525)", {
  y <- yaml::yaml.load(paste(c("params:", "  p: {type: string, input: text, like: q}", "  q: {type: string, input: text}"),
                             collapse = "\n"))
  r <- tflspec:::.closed_maps_rows(y, "t.yml", "template")
  expect_identical(r$level, "error")
  expect_match(r$message, "`params: p: like`: is not a key of a param", fixed = TRUE)
  expect_false("like" %in% tflspec:::.closed_param_keys)
})

test_that("the study still opens: a wrong key in these maps is read, tfl_check_spec() says it (SR1525)", {
  d <- file.path(withr::local_tempdir(), "study")
  dir.create(d)
  file.copy(test_path("fixtures", "programs-family", "study", "sample"), dirname(d), recursive = TRUE)
  d <- file.path(dirname(d), "sample")
  f <- file.path(d, "spec", "toc.yml")
  txt <- readLines(f)
  txt <- append(txt, "    lable: x", after = 2L)
  writeLines(txt, f)
  expect_no_error(tfl_read_study_spec(d))
  r <- tfl_check_spec(d, build = FALSE)
  i <- grepl("toc.yml: outputs: [1]: lable", r$item, fixed = TRUE)
  expect_true(any(i))
  expect_identical(unique(r$level[i]), "warning")
})

test_that("nothing shipped gives a finding: the series' templates, the samples and the fixtures (SR1525)", {
  roots <- c(system.file("series", package = "tflspec"), system.file("extdata", package = "tflspec"),
             test_path("fixtures"))
  files <- unlist(lapply(roots[nzchar(roots)], list.files, "[.]ya?ml$", recursive = TRUE, full.names = TRUE))
  expect_true(length(files) > 300L)
  tags <- c("!r", "!unset", "!series", "!tfl_call", "!expr", "!file")
  h <- tflspec:::.yaml_handlers()
  got <- character()
  for (f in files) {
    y <- tryCatch(tflspec:::.yaml_read_file(f, handlers = h), error = function(e) NULL)
    if (!is.list(y)) next
    b <- basename(f)
    kind <- if (grepl("/templates/", f, fixed = TRUE)) "template" else if (identical(b, "toc.yml")) "toc" else
      if (identical(b, "defaults.yml")) "defaults" else if (grepl("/adam_meta/", f, fixed = TRUE)) "define_xml" else
      if (grepl("/outputs/", f, fixed = TRUE)) "report" else next
    r <- tflspec:::.closed_maps_rows(y, b, kind)
    if (NROW(r)) got <- c(got, paste(f, r$item))
  }
  expect_identical(got, character())
})

# ---- plan_cells() keys that name nothing --------------------------------------

cell_rows <- function(content_yaml, extra = character()) {
  f <- tempfile(fileext = ".yml")
  writeLines(c("id: T-1", "kind: table", "template: {name: [tflspec_v1/page_standard, tflspec_v1/style_table]}",
               "label: x", "data:", "  - id: adsl", "    from: ADSL",
               "analysis:", "  - id: CONT", "    method: continuous", "    data: adsl", "    by: [TRT01A]",
               "    variables: [AGE]", "    derive: {AGEX: 1}",
               "  - id: CAT", "    method: categorical", "    data: adsl", "    by: [TRT01A]", "    variables: [SEX]",
               extra, "content:", "  - table_plan: {cols: TRT01A, rows: {group: variable}}", content_yaml), f)
  o <- tfl_read_output(f)
  tflspec:::.check_cell_key_rows(o, "T-1")
}

test_that("a plan_cells() key that names nothing is an error with the near name (SR1526)", {
  r <- cell_rows(c("  - plan_cells:", "      contnuous: {n: '{N}'}"))
  expect_identical(r$level, "error")
  expect_match(r$message, "names `contnuous`", fixed = TRUE)
  expect_match(r$message, "Did you mean `continuous`?", fixed = TRUE)
  r <- cell_rows(c("  - plan_cells:", "      AGEE: '{mean}'"))
  expect_match(r$message, "Did you mean `AGE`?", fixed = TRUE)
})

test_that("every kind of name the report knows is taken (SR1526)", {
  ok <- c("continuous", "categorical", "default", "AGE", "SEX", "TRT01A", "AGEX", "CONT", "tabulate", "hierarchical",
          "total_n", "dichotomous")
  for (k in ok) {
    expect_null(cell_rows(c("  - plan_cells:", sprintf("      %s: '{n}'", k))), info = k)
  }
  # (the other settings of the verb, and a `{param}` of a template)
  expect_null(cell_rows(c("  - plan_cells:", "      na: '-'", "      stats: cells", "      '{x}': '{n}'")))
  # (a name another card brings: a stat group)
  expect_null(cell_rows(c("  - plan_stat_groups: {orr: [n, p]}", "  - plan_cells:", "      orr: '{n}'")))
})

test_that("where the names cannot be known it is a warning, not an error (SR1526)", {
  r <- cell_rows(c("  - plan_cells:", "      zzz: '{n}'"), c("  - id: OWN", "    method: custom", "    data: adsl"))
  expect_identical(r$level, "warning")
  expect_match(r$message, "an analysis is code", fixed = TRUE)
  f <- tempfile(fileext = ".yml")
  writeLines(c("id: T-1", "kind: table", "template: {name: [tflspec_v1/page_standard, tflspec_v1/style_table]}", "label: x",
               "data: {source: dataset, dataset: ADPC}", "content:",
               "  - table_plan: {cols: ATPT, rows: {s: !r '~ \"{USUBJID}\"'}, value: AVAL}",
               "  - plan_cells:", "      USUBJD: '{value}'"), f)
  r <- tflspec:::.check_cell_key_rows(tfl_read_output(f), "T-1")
  expect_identical(r$level, "warning")
})

test_that("a plan_append part's own plan_cells() is looked at too, and a template's (SR1526)", {
  r <- cell_rows(c("  - plan_append:", "      name: p", "      data: {source: ard}", "      content:",
                   "        - plan_cells:", "            contnuous: {n: '{N}'}"))
  expect_identical(r$level, "error")
  y <- yaml::yaml.load("params: {v: {default: AGE}}\nanalysis: [{id: A, variables: '{v}'}]\ncontent:\n  - plan_cells: {AGE: '{mean}', continuos: '{n}'}")
  r <- tflspec:::.check_cell_key_template_rows(y, "t.yml")
  expect_match(r$message, "Did you mean `continuous`?", fixed = TRUE)
  expect_identical(NROW(r), 1L)
})

test_that("the sample's T-14-1-1: `contnuous:` is found (SR1526)", {
  d <- file.path(withr::local_tempdir(), "sample")
  file.copy(test_path("fixtures", "programs-family", "study", "sample"), dirname(d), recursive = TRUE)
  f <- file.path(d, "spec", "outputs", "T-14-1-1.yml")
  writeLines(sub("^      continuous:$", "      contnuous:", readLines(f)), f)
  r <- tfl_check_spec(d, output_id = "T-14-1-1", adam = FALSE, build = FALSE)
  i <- grepl("plan_cells(contnuous)", r$item, fixed = TRUE)
  expect_true(any(i))
  expect_identical(unique(r$level[i]), "error")
})

test_that("no shipped report, sample or fixture gives a plan_cells() finding (SR1526)", {
  roots <- test_path("fixtures", "programs-family", "study")
  got <- character()
  for (s in list.files(roots, full.names = TRUE)) {
    r <- tryCatch(tfl_check_spec(s, adam = FALSE, build = FALSE), error = function(e) NULL)
    i <- if (!is.null(r)) grepl("^plan_cells", r$item) else logical()
    if (any(i)) got <- c(got, paste(basename(s), r$output_id[i], r$item[i]))
  }
  expect_identical(got, character())
})

test_that("the names a method makes itself are no unknown plan_cells() key (SR1526)", {
  ctx <- tflspec:::.cell_key_contexts()
  # (the package's own function's variables, a call's context, the variables an argument names)
  expect_true(all(c("adj_mean", "adj_diff", "stats_t_test", "emmeans_emmeans", "prob", "time") %in% ctx))
  r <- tflspec:::.cell_key_rows_of(c("adj_mean", "adj_diff", "stats_t_test"), character(), NULL, "T-1", "plan_cells()")
  expect_null(r)
  r <- tflspec:::.cell_key_rows_of("adj_mena", character(), NULL, "T-1", "plan_cells()")
  expect_match(r$message, "Did you mean `adj_mean`?", fixed = TRUE)
})

test_that("SR0011 spec_version stands first in every file kind the closed maps read, with no finding of its own", {
  skip_if_not_installed("haven")
  d <- as_study(withr::local_tempdir())
  sp <- file.path(d, "spec")
  writeLines(c("outputs:", "  - {id: T-1, kind: table, label: Demographics}"), file.path(sp, "toc.yml"))
  before <- tfl_check_spec(d, adam = FALSE)
  # every file kind that takes it: the first line `spec_version: 3` where it is not there
  files <- c(file.path(d, "study.yml"), list.files(sp, "[.]ya?ml$", full.names = TRUE),
             list.files(file.path(sp, "outputs"), "[.]ya?ml$", full.names = TRUE),
             file.path(sp, "series", "tflspec_v1", c("series.yml", "options.yml")),
             list.files(file.path(sp, "series", "tflspec_v1", "templates"), "[.]yml$", full.names = TRUE))
  for (f in files) {
    x <- readLines(f, warn = FALSE)
    if (!any(grepl("^spec_version:", x))) writeLines(c("spec_version: 3", x), f)
  }
  after <- tfl_check_spec(d, adam = FALSE)
  mine <- function(r) paste(r$part, r$item, r$message)
  expect_false(any(grepl("spec_version", mine(after))))
  expect_setequal(mine(after), mine(before))
})
