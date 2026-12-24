# Basic normal-path tests of chapter 1 and 2 requirements (functional spec,
# tfl_dev spec/tflspec/01-template-spec.md, 02-parts-spec.md), named by their
# IDs.  One check of each requirement only; the edges and errors come after
# the spec settles.  Fictional data only.

rbm_def <- function(name) tflspec:::.tpl_def(paste0("tflspec_v1/", name))

rbm_fns <- function(name) vapply(rbm_def(name)$content, tflspec:::.tpl_card_fn, "")

test_that("SR0270 SR0269 SR0280 SR0027 SR0026 SR0290 SR0354 the shipped series folder: series.yml, a file a template, the styles in templates/, the parts files, R/", {
  d <- system.file("series", "tflspec_v1", package = "tflspec")
  expect_true(file.exists(file.path(d, "series.yml")))
  expect_true(dir.exists(file.path(d, "R")))
  parts <- c("options.yml", "ard_methods.yml", "ard_statistics.yml", "code_templates.yml", "setup_code.yml")
  expect_true(all(file.exists(file.path(d, parts))))
  tp <- list.files(file.path(d, "templates"), "[.]yml$")
  expect_true(all(c("page_standard.yml", "page_small.yml", "style_table.yml", "style_figure.yml") %in% tp))
  # each file defines the template of its own name
  for (f in tp) {
    y <- tflspec:::.series_read_yaml(file.path(d, "templates", f))
    expect_identical(y$name, sub("[.]yml$", "", f), info = f)
  }
  # the series' name is `name:`, not its package's
  s <- tfl_series_read("tflspec_v1")
  expect_identical(s$name, "tflspec_v1")
  expect_identical(s$package, "tflspecv1")
})

test_that("SR0267 the series are searched only in the places of 1-2-1-1: no option, no other folder", {
  withr::local_options(tflspec.series_dir = NULL, tflspec.series_packages = NULL)
  dirs <- tflspec:::.series_search_dirs(NULL)
  dirs <- dirs[nzchar(dirs)]
  expect_identical(normalizePath(dirs, winslash = "/"),
                   normalizePath(system.file("series", package = "tflspec"), winslash = "/"))
})

test_that("SR1254 SR1255 derive: wrap breaks a text at a width; pick takes each name's text from a map, else the other map, else the name", {
  e <- tflspec:::.tr_derive(list(
    w = list(wrap = "{t}", width = 10),
    p = list(pick = "{nm}", from = "{m}", `else` = "{o}")),
    list(t = "Time since randomization", nm = c("a", "b", "c"), m = list(a = "A text"), o = list(b = "B text")),
    c("t", "nm", "m", "o"), "t/x")
  expect_true(grepl("\n", e$w, fixed = TRUE))
  expect_identical(e$p, c("A text", "B text", "c"))
})

test_that("SR0039 a report that uses the empty template writes its four steps itself", {
  withr::local_options(tflspec.series_dir = normalizePath(test_path("fixtures", "series"), winslash = "/"))
  o <- tfl_template_resolve(list(
    id = "T-1", kind = "table", label = "A table",
    template = list(name = "tflspec_chain/empty"),
    data = list(list(id = "adsl_sub", from = "adsl")),
    analysis = list(list(id = "CAT", method = "categorical", data = "adsl_sub", variables = list("SEX"))),
    content = list(list(plan_empty = list(text = "Nothing.")))))
  expect_identical(vapply(o$content, function(i) i$fn, ""), "plan_empty")
  expect_identical(vapply(o$ard$analyses, function(a) a$id, ""), "CAT")
})

test_that("SR0149 a listing's content has one plan_listing", {
  expect_identical(sum(rbm_fns("l_records") == "plan_listing"), 1L)
})

test_that("SR0153 a figure's content ends with rtfplot", {
  for (n in c("f_box", "f_trend")) {
    f <- rbm_fns(n)
    expect_identical(f[length(f)], "rtfplot", info = n)
  }
})

test_that("SR0362 the look of the output is the style's rtf_style", {
  p <- tflspec:::.tpl_def("tflspec_v1/page_standard")
  expect_true("rtf_style" %in% names(p$page))
})

test_that("SR0391 the KM confidence interval is log-log, from the ARD method's default", {
  expect_identical(tflspec:::.km_conf_type_default(), "log-log")
})

test_that("SR0580 a function ggplot2 renamed takes its new name's arguments (coord_trans -> coord_transform)", {
  skip_if_not_installed("ggplot2", "4.0.0")
  expect_identical(tflspec:::.schema_gg_takes("coord_trans"), tflspec:::.schema_gg_takes("coord_transform"))
  expect_true(length(tflspec:::.schema_gg_takes("coord_trans")) > 0L)
})

# a copy of the fixture series tflspec_chain in a temporary folder with `extra`
# more definitions (name -> lines), the option pointed at it
rbm_series <- function(extra = list(), env = parent.frame()) {
  root <- withr::local_tempdir("rbm", .local_envir = env)
  d <- file.path(root, "tflspec_chain")
  dir.create(file.path(d, "templates"), recursive = TRUE)
  src <- test_path("fixtures", "series", "tflspec_chain")
  file.copy(file.path(src, "series.yml"), d)
  file.copy(list.files(file.path(src, "templates"), full.names = TRUE), file.path(d, "templates"))
  for (n in names(extra)) writeLines(extra[[n]], file.path(d, "templates", paste0(n, ".yml")))
  withr::local_options(tflspec.series_dir = normalizePath(root, winslash = "/"), .local_envir = env)
  d
}

rbm_report <- function(name, ...) {
  list(id = "T-1", kind = "table", label = "A table",
       template = c(list(name = paste0("tflspec_chain/", name), by = "TRT01A"), list(...)))
}

test_that("SR0296 a series' templates are read from the templates/ folder beside its series.yml", {
  d <- rbm_series()
  def <- tflspec:::.tpl_def("tflspec_chain/child")
  expect_identical(normalizePath(dirname(attr(def, "file")), winslash = "/"),
                   normalizePath(file.path(d, "templates"), winslash = "/"))
})

test_that("SR0084 an argument's value is the report's, else the nearest default", {
  rbm_series()
  mine <- tfl_template_resolve(rbm_report("grandchild", extra = "mine"))
  expect_identical(attr(mine, "args")$extra, "mine")
  expect_identical(attr(tfl_template_resolve(rbm_report("grandchild")), "args")$extra, "from grandchild")
})

test_that("SR0061 SR0145 SR0148 SR0150 each kind has its cards, and figure_style is a figure's key", {
  k <- tflspec:::.tpl_kinds_table()
  expect_identical(k$blocks$figure_style, "figure")
  expect_identical(tflspec:::.tpl_card_kinds("plan_cells"), "table")
  expect_identical(tflspec:::.tpl_card_kinds("plan_listing"), "listing")
  expect_identical(tflspec:::.tpl_card_kinds("ggplot"), "figure")
  expect_identical(tflspec:::.tpl_card_kinds("geom_point"), "figure")
  expect_true("plan_hide" %in% k$cards$listing)
  expect_false("plan_cells" %in% k$cards$listing)
})

test_that("SR0067 SR0068 the styles define the page and the look: page_standard a page, style_table the table's cards", {
  p <- tflspec:::.tpl_def("tflspec_v1/page_standard")
  expect_true(all(c("rtf_page", "rtf_style") %in% names(p$page)))
  st <- vapply(tflspec:::.tpl_def("tflspec_v1/style_table")$content, tflspec:::.tpl_card_fn, "")
  expect_true(all(c("plan_cells", "plan_stub", "plan_col_header") %in% st))
  f <- list.files(system.file("series", "tflspec_v1", "templates", package = "tflspec"))
  expect_true(all(c("page_standard.yml", "page_small.yml", "style_table.yml", "style_figure.yml") %in% f))
})

test_that("SR1256 a card argument !r \"{x}\" with no value for x is left out, as \"{x}\" is", {
  rbm_series(list(opt = c("name: opt", "extends: base", "params:", "  pmt:", "    type: string", "    input: text",
                          "    step: content", "    tier: other", "content:",
                          "  - plan_empty: {text: !r \"{pmt}\", type: note}"))) 
  o <- tfl_template_resolve(rbm_report("opt"))
  it <- Filter(function(i) identical(i$fn, "plan_empty"), o$content)
  expect_false(length(it) > 0L && "text" %in% names(it[[1L]]$args))
  given <- tfl_template_resolve(rbm_report("opt", pmt = "hello"))
  expect_true(any(vapply(given$content, function(i) identical(i$fn, "plan_empty"), NA)))
})

test_that("SR1163 a data row whose from is an argument with no value is left out when nothing reads it", {
  rbm_series(list(fr = c("name: fr", "extends: base", "params:", "  from:", "    type: string", "    input: pick",
                         "    choices: objects(data)", "    step: data", "    tier: other",
                         "data:", "  - id: rec_sub", "    from: \"{from}\"")))
  o <- tfl_template_resolve(rbm_report("fr"))
  expect_false("rec_sub" %in% vapply(o$ard$analysis_data, function(r) r$id, ""))
  o2 <- tfl_template_resolve(rbm_report("fr", from = "ADAE"))
  expect_true("rec_sub" %in% vapply(o2$ard$analysis_data, function(r) r$id, ""))
})

test_that("SR0146 a table's program puts the default normalize_ard() before table_plan when the content has no normalize_ard card", {
  skip_on_cran()
  skip_if_not_installed("haven")
  d <- as_study(withr::local_tempdir())
  f <- file.path(d, "spec", "outputs", "T-14-1-1.yml")
  o <- tfl_read_output(f)
  o$content <- Filter(function(i) !identical(i$fn, "normalize_ard"), o$content)
  tfl_write_output(o, f)
  st <- tfl_read_study_spec(d)
  o <- tfl_read_output(f)
  expect_false("normalize_ard" %in% vapply(o$content, function(i) i$fn, ""))
  r <- list(id = "T-14-1-1", type = "table", program = "T-14-1-1.R", file = "T-14-1-1.rtf",
            steps = list(data = NA_character_, content = NA_character_), process = NA_character_,
            output = o, spec_output = o)
  p <- paste(tfl_report_program(r, study = st, shared = list(ard = tflspec:::.ard_spec_of_study(st)$spec),
                                date = as.Date("2026-01-01"), generator = "tflspec 0.0.0"), collapse = "\n")
  i <- regexpr("normalize_ard", p, fixed = TRUE)
  j <- regexpr("table_plan", p, fixed = TRUE)
  expect_true(i > 0L && j > 0L && i < j)
})

test_that("SR0151 every shipped figure template's content starts with the card that makes the figure", {
  d <- system.file("series", "tflspec_v1", "templates", package = "tflspec")
  for (n in sub("[.]yml$", "", list.files(d, "^f_.*[.]yml$"))) {
    def <- rbm_def(n)
    if (!identical(attr(def, "kinds"), "figure")) next
    c1 <- def$content[[1L]]
    fn <- tflspec:::.tpl_card_fn(c1)
    # (named plots: the card names the plots, the first card in it makes the first)
    inner <- c1[[fn]]
    if (is.list(inner) && is.null(names(inner))) fn <- tflspec:::.tpl_card_fn(inner[[1L]])
    expect_true("figure" %in% tflspec:::.tpl_card_kinds(fn), info = n)
  }
})

test_that("SR1345 the keys of a data row and of an analysis item carry their labels and help in en and ja, in the order they are shown", {
  d <- tfl_arg_defs(fn = "data")
  expect_identical(d$name[1:2], c("id", "from"))
  expect_true(all(nzchar(d$label_en) & nzchar(d$label_ja) & nzchar(d$help_en) & nzchar(d$help_ja)))
  a <- tfl_arg_defs(fn = "analysis")
  expect_identical(a$name[1L], "id")
  expect_true(all(nzchar(a$label_en) & nzchar(a$label_ja)))
})

test_that("SR1333 the key a subjects_in row joins by is its subjects_by (USUBJID without it)", {
  skip_on_cran()
  skip_if_not_installed("haven")
  d <- as_study(withr::local_tempdir())
  code <- function(by) {
    f <- file.path(d, "spec", "outputs", "T-14-1-1.yml")
    o0 <- tfl_read_output(f)
    on.exit(tfl_write_output(o0, f), add = TRUE)
    o <- o0
    row <- list(id = "adae_x", from = "ADAE", subjects_in = "adsl_sub")
    if (!is.null(by)) row$subjects_by <- by
    o$ard$analysis_data[[length(o$ard$analysis_data) + 1L]] <- row
    o$ard$analyses[[length(o$ard$analyses) + 1L]] <- list(
      id = "WALK", method = "cards::ard_tabulate", data = "adae_x", by = "TRT01A", variables = "AESEV")
    tfl_write_output(o, f)
    st <- tfl_read_study_spec(d)
    paste(suppressWarnings(suppressMessages(tfl_ard_code(st, output_id = "T-14-1-1", save = FALSE))), collapse = "\n")
  }
  expect_identical(code(NULL), code("USUBJID"))
  expect_false(identical(code("SITEID"), code(NULL)))
  expect_match(code("SITEID"), "SITEID", fixed = TRUE)
})

test_that("SR0140 a template's content resolves to a flat list of function cards", {
  rbm_series()
  o <- tfl_template_resolve(rbm_report("base"))
  expect_true(length(o$content) >= 1L)
  expect_true(all(vapply(o$content, function(i) is.character(i$fn) && length(i$fn) == 1L, NA)))
})

test_that("SR1340 every argument definition has its input form and its tier", {
  for (d in list(tfl_arg_defs(fn = "data"), tfl_arg_defs(fn = "analysis"), tfl_arg_defs(fn = "plan_cells"),
                 tfl_arg_defs(template = "tflspec_v1/t_summary"))) {
    expect_true(all(d$input %in% c("pick", "text", "condition", "table", "r")))
    expect_true(all(d$tier %in% c("required", "key", "usual", "other")))
  }
})

test_that("SR0549 a series function is one file with one function and its roxygen comment", {
  r <- system.file("series", "tflspec_v1", "R", package = "tflspec")
  for (f in list.files(r, "[.][Rr]$", full.names = TRUE)) {
    ex <- parse(f, keep.source = FALSE)
    fns <- vapply(ex, function(e) is.call(e) && is.call(e[[3L]]) && identical(e[[3L]][[1L]], as.name("function")), NA)
    expect_identical(sum(fns), 1L, info = basename(f))
    expect_true(any(grepl("^#'", readLines(f, warn = FALSE))), info = basename(f))
  }
})

test_that("SR1205 SR1206 SR1257 a figure SPEC: a model item in analysis, the card reads its object by name (x: !r fit), content only draws", {
  f <- withr::local_tempfile(fileext = ".yml")
  writeLines(c("id: F-1", "kind: figure", "template: {name: [tflspec_v1/page_standard, tflspec_v1/style_figure]}",
               "label: KM", "data: [{id: adtte_sub, from: ADTTE}]", "analysis:",
               "  - {id: fit, type: model, data: adtte_sub, code: !r 'survfit2(Surv(AVAL, CNSR == 0) ~ 1, data = data)'}",
               "content:", "  - ggsurvfit: {x: !r fit, linewidth: 0.3}", "  - rtfplot: {render_dpi: 300}"), f)
  o <- tfl_read_output(f)
  expect_identical(o$ard$analyses[[1L]]$type, "model")
  expect_identical(vapply(o$content, function(i) i$fn, ""), c("ggsurvfit", "rtfplot"))
  expect_match(paste(tfl_content_code(o), collapse = "\n"), "content <- ggsurvfit(x = fit, linewidth = 0.3)", fixed = TRUE)
})

test_that("SR0158 a rate step's label is its label_cell template, one line by default", {
  v <- function(k) switch(k, label_cell = "{rate:.0f}% ({x})", name = "s", NULL)
  expect_match(paste(tflspec:::.fig_label_code(v, "rate"), collapse = ""), "rate", fixed = TRUE)
  expect_error(tflspec:::.fig_label_code(function(k) switch(k, label_cell = "{nosuch}", name = "s", NULL), "rate"),
               "nosuch")
})
