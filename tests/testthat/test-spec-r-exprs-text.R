# The texts a function makes code of (inst/spec/text_code.csv): each is found
# and given as the code it stands for (spec 5-11-18).  The traces are
# harmless: a function that writes a file in a temporary folder.

.txt_scan <- function(e, made = character()) {
  vapply(.text_code_scan(e, made), function(r) paste0(
    paste(r$at, collapse = "$"), ": ", if (is.null(r$expr)) "(when it runs)" else paste(vapply(r$expr, .fig_deparse, ""), collapse = "; ")), "")
}

test_that("a text that is code is a row of kind `text`, with its place and the code it stands for", {
  d <- withr::local_tempdir()
  writeLines(c("id: F-1", "kind: figure", "label: Fictional figure",
               "template: {name: [tflspec_v1/page_standard, tflspec_v1/style_figure]}",
               "data: [{id: adlb_sub, from: ADLB, where: 'AVAL > 1'}]",
               "content:",
               "  - ggplot: {data: adlb_sub, mapping: {x: AVISITN, y: AVAL}}",
               "  - stat_summary: {geom: point, fun: median}",
               "  - geom_smooth: {method: glm, method.args: {family: binomial}}",
               "  - facet_wrap: {facets: 'g(PARAMCD)'}",
               "  - scale_y_continuous: {labels: {fn: label_glue, package: scales, args: {pattern: '{g(x)} mg'}}}",
               "  - labs: {title: 'Mean of {n} subjects', caption: 'made by {g()}'}"),
             file.path(d, "F-1.yml"))
  r <- tfl_spec_r_exprs(d)
  r <- r[r$kind == "text", ]
  got <- stats::setNames(vapply(r$expr, function(e) .fig_deparse(e[[1L]]), ""), sub("^content[$]", "", r$item))
  expect_identical(got[["stat_summary$args$fun"]], "median()")
  expect_identical(got[["geom_smooth$args$method"]], "glm()")
  expect_match(got[["geom_smooth$args$method.args$family"]], "^binomial\\(\\)$")
  expect_identical(got[["facet_wrap$args$facets"]], "vars(g(PARAMCD))")
  expect_true("g(x)" %in% got && "g()" %in% got)
  expect_false(any(grepl("n", r$text[r$text == "Mean of {n} subjects"])))
})

test_that("a text that is R is read as R alone, a block in its braces is no glue", {
  d <- withr::local_tempdir()
  writeLines(c("id: T-1", "kind: table", "template: {name: tflspec_v1/t_summary}", "label: Fictional table",
               "data: [{id: a, from: ADSL, then: 'f <- function(df) { g(df) }'}]"), file.path(d, "T-1.yml"))
  r <- tfl_spec_r_exprs(d)
  expect_identical(r$kind[r$item == "data$a$then"], "field")
})

test_that("a text the program pastes in as code is a row, without `!r` too", {
  d <- withr::local_tempdir()
  draft <- function(...) {
    writeLines(c("id: F-1", "kind: figure", "label: Fictional figure",
                 "template: {name: [tflspec_v1/page_standard, tflspec_v1/style_figure]}",
                 "content:", "  - ggplot: {data: df, mapping: {x: AVISITN, y: AVAL}}", ...), file.path(d, "F-1.yml"))
    r <- tfl_spec_r_exprs(d)
    r[vapply(r$expr, function(e) "g" %in% unlist(lapply(e, all.names)), NA), c("item", "kind")]
  }
  expect_identical(unlist(draft("  - layer_code: {code: 'p <- p + g()'}"), use.names = FALSE),
                   c("content$layer_code$args$code", "field"))
  # (a layer's data is a name, whatever it holds: test-fig-content.R)
  expect_identical(nrow(draft("  - geom_point: {data: 'x | g()'}")), 0L)
})

test_that("an analysis row's arguments are read as its method's", {
  d <- withr::local_tempdir()
  writeLines(c("id: T-1", "kind: table", "template: {name: tflspec_v1/t_summary}", "label: Fictional table",
               "analysis:",
               "  - {id: A1, method: 'cardx::ard_regression', args: 'formula = AVAL ~ TRT01P, method = \"coxph\", package = \"survival\", method.args = list(na.action = \"g\")'}",
               "  - {id: A2, method: 'cardx::ard_continuous_ci', args: 'method = \"t.test\"'}"),
             file.path(d, "T-1.yml"))
  r <- tfl_spec_r_exprs(d)
  r <- r[r$kind == "text", ]
  expect_identical(r$item, c("analysis$A1$args$method", "analysis$A1$args$method.args$na.action"))
  expect_identical(vapply(r$expr, function(e) .fig_deparse(e[[1L]]), ""), c("survival::coxph()", "g()"))
})

test_that("a described function of the report's series is said to be registered where a function's name is taken; the series' functions are listed", {
  root <- withr::local_tempdir()
  dir.create(file.path(root, "demo_v1", "R"), recursive = TRUE)
  writeLines(c("name: demo_v1", "package: demoseries"), file.path(root, "demo_v1", "series.yml"))
  writeLines(c("#' A fictional function", "#' @section tflspec:", "#' ```yaml", "#' description: \"A fictional function.\"",
               "#' stage: mapping", "#' ```", "own_mean <- function(x) x"), file.path(root, "demo_v1", "R", "own_mean.R"))
  writeLines("own_fmt <- function(x) x", file.path(root, "demo_v1", "R", "own_fmt.R"))
  withr::local_options(tflspec.series_dir = root)
  d <- withr::local_tempdir()
  writeLines(c("id: F-1", "kind: figure", "label: Fictional figure", "template: {name: demo_v1/demo_figure}", "content:",
               "  - ggplot: {data: df, mapping: {x: AVISITN, y: AVAL}}",
               "  - stat_summary: {geom: point, fun: own_mean, fun.min: own_fmt, fun.max: max}",
               "  - labs: {title: '{own_mean(1)}'}"), file.path(d, "F-1.yml"))
  r <- tfl_spec_r_exprs(d)
  t <- r[r$kind == "text", ]
  expect_identical(stats::setNames(t$registered, t$text), c(own_mean = TRUE, own_fmt = NA, max = NA, "{own_mean(1)}" = NA))
  expect_identical(attr(r, "own_functions")[c("own_mean", "own_fmt")], c(own_mean = TRUE, own_fmt = FALSE))
  # a file of the series that does not read: its own words by its name
  local_mocked_bindings(.series_fns_for = function(...) {
    structure(list("demoseries::own_mean" = list()), undefined = "own_two", wrong = c(own_two = "it defines 2 functions"))
  })
  own <- .r_exprs_own(list(NULL), NULL)
  expect_identical(own[["own_two"]], FALSE)
  expect_identical(attr(own, "wrong"), c(own_two = "it defines 2 functions"))
})

test_that("texts by their kind: a name, code, glue, and what is known only when the program runs", {
  expect_identical(.txt_scan(quote(stat_summary(fun = c("mean", "pk::sd")))), c("fun: mean()", "fun: pk::sd()"))
  expect_identical(.txt_scan(quote(stat_summary(fun = mean, fun.max = stats::sd))), c("fun: mean()", "fun.max: stats::sd()"))
  expect_identical(.txt_scan(quote(geom_line(stat = "summary", fun = function(y) y))), character())
  expect_identical(.txt_scan(quote(stat_summary(fun = paste0("a", "b")))), "fun: (when it runs)")
  # a value the report gives a name itself may be a text
  expect_identical(.txt_scan(quote(stat_summary(fun = f)), "f"), "fun: (when it runs)")
  expect_identical(.txt_scan(quote(ggplot2::facet_wrap("PARAMCD"))), "facets: vars(PARAMCD)")
  expect_identical(.txt_scan(quote(facet_wrap(~PARAMCD))), character())
  # a scale's labels: a function written bare, a quoted text a label
  expect_identical(.txt_scan(quote(scale_x_discrete(labels = g))), "labels: g()")
  expect_identical(.txt_scan(quote(scale_x_discrete(labels = c("a", "b")))), character())
  # a word that is no function
  expect_identical(.txt_scan(quote(geom_smooth(method = "auto"))), character())
  # a shortened argument name, as R completes it
  expect_identical(.txt_scan(quote(geom_smooth(method = "lm", method.args = list(fam = "g")))), c("method: lm()", "method.args$fam: g()"))
  # a model's formula as a text, by its name or by position
  expect_identical(.txt_scan(quote(lm("y ~ g(x)", data = df))), "formula: vars(y ~ g(x))")
  expect_identical(.txt_scan(quote(coxph(formula = "Surv(t, e) ~ g(x)"))), "formula: vars(Surv(t, e) ~ g(x))")
  expect_identical(.txt_scan(quote(lm(y ~ x, weights = w, subset = "a"))), character())
  # behind another call it is known only when the program runs, whatever the call
  for (x in expression(lm(unique("y ~ g()")), lm(sort("y ~ g()")), lm(setdiff("y ~ g()", "a")), lm(c("a", "y ~ g()")[2]), lm(max("a", "y ~ g()")),
                       lm(coalesce(NA, "y ~ g()")), lm(list(a = "y ~ g()")$a), lm(if_else(TRUE, "y ~ g()", "a")), lm(formula = rev("y ~ g()")),
                       facet_wrap(unique("g()")), facet_grid(rows = pk::h("g() ~ ."), cols = vars(a)), gls(y ~ x, weights = h("~ g()")))) {
    expect_true(any(grepl("(when it runs)", .txt_scan(x), fixed = TRUE)), info = .fig_deparse(x))
  }
  expect_identical(.txt_scan(quote(lm(d$f)), "d"), "formula: (when it runs)")
  # a name there may hold a text, and so may a column
  for (x in expression(lm(fml), lm(formula = df$w), facet_wrap(cols), facet_grid(rows = sort("~ g()")), facet_wrap(list(a = "g()")$a),
                       summarise(across(x, mean, .names = nm)), summarise(across(x, mean, .names = unique("{.col}_a"))),
                       summarise(across(x, h, .unpack = nm)), scales::label_glue(p), add_pvalue(caption = unique("{p.value}")))) {
    expect_true(any(grepl("(when it runs)", .txt_scan(x), fixed = TRUE)), info = .fig_deparse(x))
  }
  expect_identical(.txt_scan(quote(summarise(across(x, ~ .x, .unpack = "{g()}")))), ".unpack: g()")
  # the name of an argument or of an entry, and one in backticks
  expect_identical(.txt_scan(as.call(list(quote(labs), "{g()}" = "a"))), ": g()")
  expect_identical(.txt_scan(quote(mutate(d, z = list("{g()}" = 1)))), "z: g()")
  expect_identical(.txt_scan(call("vars", as.name("{g()}"))), ": g()")
  # a helper's own `method`, a word, is not the beginning of `method.args`
  expect_identical(.txt_scan(quote(ard_own_difference(d, by = "ARM", method = "newcombe"))), character())
  expect_identical(.txt_scan(quote(lm(form = "y ~ g()", d))), "formula: vars(y ~ g())")
  # an empty argument keeps the others' places; a generic's by each of its methods
  expect_identical(.txt_scan(quote(lm("y ~ g()", d, ))), "formula: vars(y ~ g())")
  expect_identical(.txt_scan(quote(glm("y ~ g()", , d))), "formula: vars(y ~ g())")
  expect_identical(.txt_scan(quote(glm(y ~ x, "g", d))), "family: g()")
  expect_identical(.txt_scan(quote(aov(y ~ s, d, , , list(s = "g")))), "contrasts: g()")
  expect_identical(.txt_scan(quote(cards::ard_strata(d, SEX, , "g"))), ".f: g()")
  expect_true("method: g()" %in% .txt_scan(quote(cardx::ard_regression(d, y ~ x, "g"))))
  expect_true("tidy_fun: g()" %in% .txt_scan(quote(cardx::ard_regression(m, "g"))))
  expect_identical(.txt_scan(quote(ard_survival_survfit(d, y = unique("g()"), variables = "a"))), "y: (when it runs)")
  expect_identical(.txt_scan(quote(ard_pairwise(d, variable = ARM, .f = \(df) lm("y ~ g()", df)))), ".f$formula: vars(y ~ g())")
  # what gives no text stays
  for (x in expression(lm(y ~ g + x), lm(y ~ x, weights = 1 / w), lm(y ~ x, weights = df$w), summarise(across(x, ~ .x, .names = "{.col}_m")),
                       summarise(across(x, ~ .x, .unpack = TRUE)), ard_summary(d, by = nm), facet_grid(rows = vars(a), cols = vars(b)),
                       ggplot2::facet_wrap(ggplot2::vars(a, b)), coxph(survival::Surv(t, e) ~ g), gls(y ~ x, weights = varIdent(form = ~ 1 | v)),
                       ard_survival_survfit(y = survival::Surv(t, e == 0), variables = "g"), lme(y ~ x, random = list(id = ~ 1)))) {
    expect_identical(.txt_scan(x), character(), info = .fig_deparse(x))
  }
  # braces: in any text, also with a brace in a quoted text; a column's name alone calls nothing
  expect_identical(.txt_scan("a {g('}')} b"), ": g(\"}\")")
  expect_identical(.txt_scan("{n} ({p}) {{col1}}"), character())
  expect_identical(.txt_scan(quote(mutate(x = paste0("{", y, "}")))), "x: (when it runs)")
  expect_identical(.txt_scan(quote(mutate(x = paste0("{n} ", y)))), character())
})

test_that("the tokens of our own texts and ggplot2's words are no code", {
  ours <- c("{PROGRAM_FULL}", "{DATETIME}", "{DATETIME:%Y-%m-%d %H:%M}", "{BOOK_PAGE}", "{PAGE} / {TOTAL_PAGES}", "{type}",
            "{n} ({p}%)", "{n}/{N} ({p:.1f%})", "{N:d}", "{N:.0f}", "{mean:.1f} ({sd:.2f})", "{mean:.4s}", "{p:%}", "{p.value:.3f}",
            "{conf.low:.2f}, {conf.high:.2f}", "{n:Placebo}", "{{col1}}\n(N={{n}})", "{{col{index}}}", "Time ({time_unit})",
            "{by}", "{parent variable: level}", "x^{2}", "a { b } c", "(a) {b}")
  for (x in ours) {
    expect_identical(.txt_scan(x), character(), info = x)
    expect_identical(.txt_scan(call("labs", title = x)), character(), info = x)
  }
  # every text of the series' templates
  files <- list.files(system.file("series", "tflspec_v1", "templates", package = "tflspec"), "yml$", full.names = TRUE)
  # (some of them are R, a block in braces among it)
  known <- c("ifelse", "if", "Surv", "sprintf", "paste0", "paste", "<-", "[", "{")
  for (f in files) {
    calls <- unlist(lapply(unlist(.yaml_read_spec(f, handlers = .yaml_handlers())), function(x) {
      if (is.character(x)) lapply(.text_code_scan(x), function(r) lapply(r$expr, .text_head))
    }))
    expect_true(all(as.character(unlist(calls)) %in% known), info = basename(f))
  }
  # a layer's stat, geom and position by their words
  expect_identical(.txt_scan(quote(geom_line(stat = "summary", position = "dodge", key_glyph = "path"))), character())
  expect_identical(.txt_scan(quote(stat_summary(geom = "errorbar", position = "identity"))), character())
  expect_identical(.txt_scan(quote(scale_y_continuous(trans = "log10", position = "right"))), character())
})

test_that("each row of the list: the text runs where the list says so, and the scan gives it", {
  skip_on_cran()
  for (p in c("ggplot2", "scales", "dplyr", "cards", "cardx", "survival", "nlme")) skip_if_not_installed(p)
  mark <- withr::local_tempfile()
  name <- "tfl_trace_fn"
  assign(name, function(...) {
    file.create(mark)
    a <- list(...)
    if (length(a)) a[[1L]] else 1
  }, envir = globalenv())
  withr::defer(rm(list = name, envir = globalenv()))
  withr::local_pdf(NULL)
  df <- data.frame(x = 1:12 + 0, y = rep(c(1, 3, 2), 4), g = rep(c("a", "b"), 6), z = rep(0:1, 6),
                   time = 12:1 + 0, stringsAsFactors = FALSE)
  base <- quote(ggplot2::ggplot(df, ggplot2::aes(x, y)) + ggplot2::geom_point())
  fig <- function(e) call("+", base, e)
  model <- function(a, method = "glm", f = quote(z ~ g)) {
    as.call(c(quote(cardx::ard_regression), list(quote(df), formula = f, method = method), a))
  }
  calls <- list(
    name = list(
      function(v) fig(bquote(ggplot2::stat_summary(fun = .(v)))),
      function(v) fig(bquote(ggplot2::stat_summary(fun.data = .(v)))),
      function(v) fig(bquote(ggplot2::geom_line(stat = "summary", fun.max = .(v)))),
      function(v) fig(bquote(ggplot2::geom_smooth(method = .(v), formula = y ~ x))),
      function(v) fig(bquote(ggplot2::geom_smooth(method = "glm", formula = y ~ x, method.args = list(family = .(v))))),
      function(v) fig(bquote(ggplot2::geom_smooth(method = "lm", formula = y ~ x, method.args = list(na.action = .(v))))),
      function(v) model(NULL, method = v),
      function(v) model(list(method.args = call("list", family = v))),
      function(v) model(list(method.args = call("list", na.action = v))),
      function(v) model(list(method.args = call("list", contrasts = call("list", g = v)))),
      function(v) model(list(tidy_fun = v)),
      function(v) bquote(cards::ard_strata(df, .by = "g", .f = .(v))),
      function(v) bquote(stats::glm(z ~ g, family = .(v), data = df)),
      function(v) bquote(stats::lm(y ~ x, data = df, na.action = .(v))),
      function(v) bquote(stats::lm(y ~ g, data = df, contrasts = list(g = .(v)))),
      function(v) bquote(scales::trans_breaks(.(v), "sqrt")(1:3))),
    code = list(
      function(v) fig(bquote(ggplot2::facet_wrap(.(v)))),
      function(v) fig(bquote(ggplot2::facet_grid(rows = .(paste(v, "~ ."))))),
      function(v) bquote(stats::lm(.(paste("y ~", v)), data = df)),
      function(v) bquote(stats::glm(formula = .(paste("z ~", v)), family = "binomial", data = df)),
      function(v) bquote(nlme::gls(y ~ x, data = df, weights = .(paste("~", v)))),
      function(v) fig(bquote(ggplot2::facet_wrap(facets = c("g", .(v))))),
      function(v) fig(bquote(ggplot2::geom_smooth(method = "lm", formula = .(paste("y ~", v))))),
      function(v) bquote(cardx::ard_survival_survfit(df[-2], y = .(sprintf("survival::Surv(%s, z)", sub("x", "time", v, fixed = TRUE))), variables = "g", times = 1))),
    glue = list(
      function(v) bquote(scales::label_glue(.(v))("a")),
      function(v) bquote(dplyr::summarise(df, dplyr::across(x, mean, .names = .(v)))),
      function(v) bquote(cards::ard_summary(df, variables = .(v)))))
  text <- c(name = name, code = paste0(name, "(x)"), glue = paste0("{", name, "('a')}"))
  for (k in names(calls)) for (f in calls[[k]]) {
    e <- f(text[[k]])
    unlink(mark)
    try(suppressWarnings(suppressMessages({
      v <- eval(e)
      if (inherits(v, "ggplot")) ggplot2::ggplotGrob(v)
    })), silent = TRUE)
    info <- .fig_deparse(e)
    expect_true(file.exists(mark), info = info)
    found <- unlist(lapply(.text_code_scan(e), function(r) lapply(r$expr, all.names)))
    expect_true(name %in% found, info = info)
  }
})

test_that("an argument that takes a function has its row in the list: a new one is not forgotten", {
  takes <- function(type) length(type) == 1L && grepl("function|lambda|tilde", type)
  gg <- .csv_read(system.file("fig", "gg_args.csv", package = "tflspec"), colClasses = "character", na.strings = "")
  kinds <- c(layer = "geom_x", scale = "scale_x", facet = "facet_x")
  need <- unlist(lapply(names(kinds), function(k) {
    a <- gg$arg[gg$kind == k & vapply(gg$type, takes, NA)]
    if (length(a)) paste(kinds[[k]], a)
  }))
  sch <- .schema_all(figure = FALSE)
  need <- c(need, unlist(lapply(names(sch), function(f) {
    a <- names(Filter(function(x) takes(x$type), sch[[f]]$args))
    if (length(a)) paste(f, a)
  })))
  # looked at: a value or a layer's data, written as the code it is and read as that
  seen <- c("data", "panel", "plot", "full", "rows", "n")
  has <- vapply(strsplit(need, " ", fixed = TRUE), function(x) {
    x[2L] %in% seen || x[2L] %in% .text_code_args(x[1L])$arg || "*" %in% .text_code_args(x[1L])$arg
  }, NA)
  expect_identical(unique(need[!has]), character())
  t <- .text_code_table()
  expect_setequal(unique(t$kind), c("name", "model", "code", "glue", "message", "bare", "r", "column", "number", "none"))
  expect_identical(anyDuplicated(t[c("fn", "arg")]), 0L)
})

test_that("the check of a `geom:` card calls only what is named as a layer; another function is said to be not checked", {
  skip_if_not_installed("ggplot2")
  ran <- FALSE
  assign("tfl_own_band", function(...) {
    ran <<- TRUE
    ggplot2::geom_point()
  }, envir = globalenv())
  withr::defer(rm(list = "tfl_own_band", envir = globalenv()))
  .not_checked_open()
  withr::defer(.not_checked_close())
  p <- tfl_schema_check(tfl_item("geom", list(geom = "tfl_own_band", params = list(anything = 1))))
  expect_identical(NROW(p), 0L)
  expect_false(ran)
  expect_identical(.not_checked_take(), "arguments of tfl_own_band not checked: the function isn't known here")
  # one nobody has is a problem as before, a layer is looked at
  expect_gt(NROW(tfl_schema_check(tfl_item("geom", list(geom = "nobodys_band")))), 0L)
  expect_false(is.null(.schema_ggplot_entry("geom_area")))
  expect_null(.schema_ggplot_entry("base::date"))
})

test_that("the sample study's reports are read, as written and as their templates make them, and no text of them is refused as unknown", {
  skip_on_cran()
  # (a list passed on given as one text: read as a function's name)
  expect_identical(.txt_scan(quote(geom_smooth(method = "lm", method.args = "g"))), c("method: lm()", "method.args: g()"))
  d <- test_path("fixtures", "programs-family", "study", "sample")
  r <- suppressWarnings(tfl_spec_r_exprs(file.path(d, "spec", "outputs"), study = d, resolved = TRUE))
  expect_identical(paste(r$output_id, r$error)[r$kind == "unreadable"], character())
  expect_identical(paste(r$output_id, r$item, r$text)[r$kind == "text" & !is.na(r$error)], character())
})

test_that("what a card of tflspec's own puts into the program as it is, is a name or a number", {
  d <- withr::local_tempdir()
  got <- function(...) {
    writeLines(c("id: F-1", "kind: figure", "label: Fictional figure",
                 "template: {name: [tflspec_v1/page_standard, tflspec_v1/style_figure]}", "content:", ...), file.path(d, "F-1.yml"))
    r <- tfl_spec_r_exprs(d)
    r[r$kind == "column", ]
  }
  r <- got("  - km_curves: {time: AVAL, censor: CNSR, by: TRT01P, x_label: 'g()'}")
  expect_identical(r$text, c("AVAL", "CNSR", "TRT01P"))
  expect_true(all(is.na(r$error)))
  # the content functions are cards like the dictionary's
  for (f in names(.fig_content_table())) {
    writeLines(c("id: F-1", "kind: figure", "label: Fictional figure",
                 "template: {name: [tflspec_v1/page_standard, tflspec_v1/style_figure]}", "content:",
                 sprintf("  - %s: {x_label: 'by {g()}', hr_cell: '{estimate:.2f}'}", f)), file.path(d, "F-1.yml"))
    x <- tfl_spec_r_exprs(d)
    expect_true(x$registered[x$kind == "name" & x$text == f], info = f)
    # (its texts are read as any other's)
    expect_identical(vapply(x$expr[x$kind == "text"], function(e) .fig_deparse(e[[1L]]), ""), "g()", info = f)
  }
  bad <- list(c("km_curves", "time", "AVAL + g()"), c("km_curves", "censor", "g()"), c("km_curves", "by", "{g()}"),
              c("tfl_risk_panel", "by", "x; g()"), c("tfl_n_panel", "group", "g()"), c("tfl_text_column", "columns", "n | g()"),
              c("tfl_ard_number", "x", "g()"), c("tfl_ard_number", "size", "3 + g()"))
  for (b in bad) {
    r <- got(sprintf("  - %s: {%s: '%s'}", b[1L], b[2L], b[3L]))
    expect_match(r$error, paste0("^`", b[2L], "` holds"), info = paste(b, collapse = " "))
  }
  expect_match(got("  - tfl_ard_number: {group: {'g(), A': x}}")$error, "may stand there")
  # no such argument is forgotten: the model's of a content function, and those
  # of our own cards by their types
  tb <- .fig_content_table()
  for (f in names(tb)) expect_identical(setdiff(.fig_model_args(tb[[f]]), .text_code_args(f)$arg), character(), info = f)
  sch <- .schema_all(figure = FALSE)
  for (f in c("tfl_risk_panel", "tfl_text_column", "tfl_n_panel", "tfl_ard_number")) {
    a <- names(Filter(function(x) any(grepl("column|object|number", x$type)), sch[[f]]$args))
    expect_identical(setdiff(a, c(.text_code_args(f)$arg, "level")), character(), info = f)
  }
})

test_that("what a call hands on to a function given as a value is read as that function's own call", {
  has <- function(e, x) expect_true(x %in% .txt_scan(e), info = .fig_deparse(e))
  # by name, in `...`
  has(quote(cards::ard_strata(d, .by = SEX, .f = cardx::ard_regression, formula = a ~ b, method = "g")), "method: g()")
  has(quote(tfl_ard_min_n(d, fn = cardx::ard_regression, min_n = 2, method = "g")), "method: g()")
  has(quote(ard_or_none(d, cardx::ard_regression, method.args = list(family = "g"))), "method.args$family: g()")
  has(quote(dplyr::across(x, stats::lm, formula = "y ~ g()", data = d)), "formula: vars(y ~ g())")
  has(quote(dplyr::across(x, list(a = mean, b = lm), formula = "y ~ g()")), "formula: vars(y ~ g())")
  # in a list
  has(quote(stat_manual(fun = stats::lm, args = list(formula = "y ~ g()"))), "formula: vars(y ~ g())")
  has(quote(stat_function(fun = glm, args = list(family = "g"))), "family: g()")
  has(quote(stat_summary(fun = "lm", fun.args = list(formula = "y ~ g()"))), "formula: vars(y ~ g())")
  has(quote(do.call("lm", list("y ~ g()", d))), "formula: vars(y ~ g())")
  # by position, whatever the call gives it first
  has(quote(Map(cardx::ard_regression, list(d), list(a ~ b), "g")), "method: g()")
  has(quote(purrr::map2(l, m, cardx::ard_regression, "g")), "method: g()")
  has(quote(lapply(l, cardx::ard_regression, a ~ b, "g")), "method: g()")
  # a list that is not written out
  has(quote(stat_summary(fun = lm, fun.args = lst)), ": (when it runs)")
  # what hands on nothing that is code
  expect_identical(.txt_scan(quote(stat_summary(fun = mean, fun.args = list(na.rm = TRUE)))), "fun: mean()")
  expect_identical(.txt_scan(quote(across(c(a, b), mean, na.rm = TRUE))), ".fns: mean()")
  expect_identical(.txt_scan(quote(ard_or_none(d, cards::ard_summary, by = ARM, variables = AGE))), "fn: cards::ard_summary()")
  expect_identical(.txt_scan(quote(ard_by_pair(d, by = "ARM", ref_group = "A", fn = function(d) cards::ard_tabulate(d, by = ARM)))), character())
  # each of the study's helpers that takes a function has its row (`what` is a wording there)
  h <- .helpers_env()
  for (f in ls(h)) for (a in setdiff(intersect(names(formals(h[[f]])), .text_fn_args), "what")) {
    if (is.function(h[[f]]) && !grepl("^[.]", f)) expect_true(a %in% .text_code_args(f)$arg, info = paste(f, a))
  }
})

test_that("a function that reads a text as code is no value, but in a slot of a model's", {
  no <- function(e, x) {
    r <- .text_code_scan(e)
    said <- vapply(r, function(k) k$text, "")[vapply(r, function(k) identical(k$error, .text_reads_code_words), NA)]
    expect_true(x %in% said, info = .fig_deparse(e))
  }
  # a text of the data would be its formula
  no(quote(across(W, stats::lm, data = d)), "stats::lm")
  no(quote(across(W, list(a = mean, b = lm))), "lm")
  no(quote(scale_x_continuous(labels = stats::lm)), "stats::lm")
  no(quote(scale_x_continuous(breaks = glm)), "glm")
  no(quote(facet_wrap(~a, labeller = lm)), "lm")
  no(quote(stat_summary(fun = "lm")), "lm")
  no(quote(cards::ard_strata(d, .by = a, .f = cardx::ard_regression)), "cardx::ard_regression")
  no(quote(ard_summary(d, statistic = ~ list(m = lm))), "lm")
  no(quote(f <- survival::coxph), "survival::coxph")
  no(quote(function(x, g = lm) g(x)), "lm")
  no(quote(stats::lm), "stats::lm")
  # where the formula stands beside it, called with its formula, and any other function
  for (e in expression(geom_smooth(method = stats::lm, formula = y ~ x), geom_smooth(method = "lm"), cardx::ard_regression(d, y ~ x, method = lm),
                       ard_strata(d, .by = a, .f = function(x) stats::lm(y ~ x, x)), ard_strata(d, .by = a, .f = ~ stats::lm(y ~ x, .x)),
                       cardx::ard_regression(d, y ~ x, method = "lm", tidy_fun = broom::tidy), d$lm,
                       cards::ard_summary(d, statistic = ~ cards::continuous_summary_fns("mean")), across(a, stats::median))) {
    r <- .text_code_scan(e)
    expect_false(any(vapply(r, function(k) !is.null(k$error), NA)), info = .fig_deparse(e))
  }
})

test_that("the names a report gives its data and its own objects are rows", {
  d <- withr::local_tempdir()
  writeLines(c("id: F-1", "kind: figure", "label: Fictional figure",
               "template: {name: [tflspec_v1/page_standard, tflspec_v1/style_figure]}",
               "data: [{id: range_levels, from: ADSL}, {id: adsl_sub, from: ADSL}]",
               "analysis: [{id: med, type: value, code: !r 'stats::median(adsl_sub$AGE)'}]",
               "content:", "  - ggplot: {data: adsl_sub, mapping: {x: AGE, y: AGE}}"), file.path(d, "F-1.yml"))
  r <- tfl_spec_r_exprs(d)
  r <- r[r$kind == "object", ]
  expect_identical(stats::setNames(r$text, r$item), c("data$range_levels$id" = "range_levels", "data$adsl_sub$id" = "adsl_sub", "analysis$med$id" = "med"))
})

test_that("a call in the braces of a map's name is a row, in a figure's card and in a table's", {
  d <- withr::local_tempdir()
  got <- function(...) {
    writeLines(c("id: T-1", "label: Fictional report", ...), file.path(d, "T-1.yml"))
    r <- tfl_spec_r_exprs(d)
    r <- r[r$kind == "text", ]
    vapply(r$expr, function(e) .fig_deparse(e[[1L]]), "")
  }
  fig <- c("kind: figure", "template: {name: [tflspec_v1/page_standard, tflspec_v1/style_figure]}", "content:",
           "  - ggplot: {data: df, mapping: {x: AVISITN, y: AVAL}}")
  expect_true("g()" %in% got(fig, "  - labs: {'{g()}': Fictional}"))
  expect_true("g()" %in% got("kind: table", "template: {name: tflspec_v1/t_summary}", "content:", "  - plan_labels: {'{g()}': Fictional}"))
  expect_identical(got("kind: table", "template: {name: tflspec_v1/t_summary}", "content:", "  - plan_labels: {'{n}': Fictional, AGE: Age}"),
                   character())
})

test_that("the columns named in an analysis's `ards:` list are rows, one that is no plain name an error", {
  d <- withr::local_tempdir()
  row <- function(by) {
    writeLines(c("id: T-1", "kind: table", "template: {name: tflspec_v1/t_summary}", "label: Fictional table",
                 "analysis:", sprintf("  - {id: A1, method: continuous, variables: [AGE], ards: [{by: TRT01A}, {by: '%s'}]}", by)),
               file.path(d, "T-1.yml"))
    r <- tfl_spec_r_exprs(d)
    r[grepl("ards", r$item, fixed = TRUE), ]
  }
  r <- row("SEX | TRT01A")
  expect_identical(r$kind, c("column", "column"))
  expect_true(all(is.na(r$error)))
  r <- row("x <- g()")
  expect_identical(which(!is.na(r$error)), 2L)
  expect_match(r$error[2L], "`by` holds `x <- g()`", fixed = TRUE)
  # every field of its analysis, by the same kinds
  one <- function(field, v) {
    writeLines(c("id: T-1", "kind: table", "template: {name: tflspec_v1/t_summary}", "label: Fictional table", "analysis:",
                 "  - id: A1", "    method: continuous", "    variables: [AGE]", "    ards:", "      - by: SEX",
                 sprintf("        %s: '%s'", field, v)), file.path(d, "T-1.yml"))
    r <- tfl_spec_r_exprs(d)
    r[grepl(paste0("ards.*", field), r$item), ]
  }
  for (k in c("variables", "strata", "data")) expect_false(anyNA(one(k, "x <- g()")$error), info = k)
  for (k in c("args", "where", "derive", "post", "code")) {
    v <- one(k, if (k %in% c("args", "derive")) "a = g()" else "g()")
    expect_true(nrow(v) > 0L && "g" %in% unlist(lapply(v$expr[[1L]], all.names)), info = k)
  }
  expect_identical(one("method", "g")$kind, "name")
})

test_that("a call of a function nobody knows is read without a warning", {
  for (s in c("f(a)", "x$g(1)", "zz_nope(1)", "(function(d) d)(1)", "dplyr::across(a, notafun)")) {
    expect_no_warning(.text_code_scan(parse(text = s)[[1L]]))
  }
})

test_that("an entry of method.args is read by the model beside it; a weight that is a column is no text", {
  expect_identical(.txt_scan(quote(ard_regression(d, formula = AVAL ~ TRT01A, method = "mmrm", package = "mmrm",
                                                  method.args = list(method = "Satterthwaite", weights = WTS))))[-1L],
                   "method.args$weights: (when it runs)")
  # (the family's row, where the model is not said: a function's name)
  expect_match(.txt_scan(quote(ard_x(d, method.args = list(method = "g")))), "g()", fixed = TRUE)
  expect_match(.txt_scan(quote(ard_regression(d, method = "glm", method.args = list(method = "g")))), "g()", fixed = TRUE, all = FALSE)
  for (m in c("lm", "glm", "glm.nb", "geeglm", "polr", "coxph", "survfit", "survreg")) {
    e <- bquote(ard_regression(d, method = .(m), method.args = list(weights = WTS)))
    expect_no_match(.txt_scan(e), "weights", info = m)
  }
  # gls and lme take a text for their variances
  expect_match(.txt_scan(quote(ard_regression(d, method = "gls", method.args = list(weights = "~ g(x)")))), "g(x)", fixed = TRUE, all = FALSE)
  # the formula in a text of nlme's structures, and of emmeans
  expect_match(.txt_scan(quote(varIdent(form = "~ g(x)"))), "g(x)", fixed = TRUE)
  expect_match(.txt_scan(quote(corAR1(0.1, "~ g(x)"))), "g(x)", fixed = TRUE)
  expect_match(.txt_scan(quote(emmeans(m, "g(x)"))), "g(x)", fixed = TRUE)
  expect_identical(.txt_scan(quote(varIdent(form = ~ 1 | AVISIT))), character())
  # a step on the ARD: its expressions are R as they stand, its format a function
  expect_identical(.txt_scan(quote(add_calculated_row(expr = sd / sqrt(N), stat_name = "se"))), character())
  expect_match(.txt_scan(quote(add_calculated_row(expr = mean, stat_name = "m", fmt_fun = g))), "^fmt_fun: g\\(\\)$")
})

test_that("only the dictionary and the methods tflspec ships register a method: not one a study or an option brings", {
  st <- withr::local_tempdir()
  file.copy(test_path("fixtures", "programs-family", "study", "sample"), st, recursive = TRUE)
  st <- file.path(st, "sample")
  has <- function() .r_exprs_methods(st)
  shipped <- has()
  expect_true(all(c("continuous", "cards::ard_summary", "cardx::ard_regression") %in% shipped))
  dir.create(file.path(st, "spec", "series", "tflspec_v1"), recursive = TRUE, showWarnings = FALSE)
  local_mocked_bindings(.study_standards = function(...) list(ard_methods = file.path(st, "own_methods.yml")))
  writeLines(c("spec_version: 3", "methods:",
               "  - {method: own_kind, label: Own, call: 'fictional::run', kind: continuous}",
               "  - {method: own_words, label: Own, call: 'cards::ard_summary', kind: continuous}",
               "  - {method: categorical, label: Counts, call: 'fictional::run', kind: categorical}"),
             file.path(st, "own_methods.yml"))
  withr::local_options(tflspec.ard_functions = data.frame(call = "fictional::other"),
                       tflspec.ard_methods = data.frame(method = "opt", call = "fictional::opt"))
  now <- has()
  expect_false(any(c("own_kind", "fictional::run", "fictional::other", "opt", "fictional::opt", "categorical") %in% now))
  expect_true(all(c("own_words", "continuous", "cards::ard_summary") %in% now))
})
