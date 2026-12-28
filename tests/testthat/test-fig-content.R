# A figure's content as function calls, plot by plot (R/fig_content.R):
# the file's form, its rules, the code, and the designer's designs
# converted to it (the same figure).

# tflspec's adtte: ggsurvfit's, attached by an earlier test, has no TRT01A
# (under devtools::test() the helpers' copy is behind it)
adtte <- tflspec::adtte

fc_output <- function(x, id = "F-1") {
  o <- spec_output("figure", id, data = x$data, content = x$content)
  f <- tempfile(fileext = ".yml")
  tfl_write_output(o, f)
  tfl_read_output(f)
}

test_that("a figure's plots, its R items and rtfplot read and write as they are", {
  o <- spec_output("figure", "F-1", content = list(
    tfl_plot("km", list(tfl_item("ggsurvfit", list(x = "fit")),
                        tfl_item("add_censor_mark", list(shape = 4)),
                        tfl_item(".r", list(code = tfl_r("annotate(\"text\", x = 1, y = 1, label = \"A\")"))))),
    tfl_plot("risk", list(tfl_item("tfl_risk_panel", list(fit = "fit", title = "At risk")))),
    tfl_item("wrap_plots", list(plots = c("km", "risk"), ncol = 1L, heights = c(3, 1))),
    tfl_item("rtfplot", list(render_dpi = 300L))))
  f <- withr::local_tempfile(fileext = ".yml")
  tfl_write_output(o, f)
  y <- readLines(f)
  expect_true(any(y == "  - km:"))
  expect_true(any(grepl("^      - !r annotate", y)))
  back <- tfl_read_output(f)
  expect_s3_class(back$content[[1L]], "tfl_plot")
  expect_identical(back$content[[1L]]$fn, "km")
  expect_identical(vapply(back$content[[1L]]$items, `[[`, "", "fn"), c("ggsurvfit", "add_censor_mark", ".r"))
  expect_identical(back$content[[4L]]$fn, "rtfplot")
  expect_true(.fig_new_content(back$content))
  # the designer's pieces are not this form
  expect_false(.fig_new_content(list(tfl_item("km_curve", list()))))
})

test_that("the reading rules: plots or items, a plot starts with what makes it, rtfplot last", {
  p <- function(name, fn) tfl_plot(name, list(tfl_item(fn, list())))
  expect_error(.fig_split_content(list(p("a", "ggplot"), tfl_item("labs", list()))), "not both")
  expect_error(.fig_split_content(list(p("labs", "ggplot"))), "a function's name")
  expect_error(.fig_split_content(list(p("a", "geom_line"))), "starts with the function")
  expect_error(.fig_split_content(list(tfl_item("ggplot", list()), tfl_item("rtfplot", list()),
                                       tfl_item("labs", list()))), "last")
  s <- .fig_split_content(list(tfl_item("ggplot", list()), tfl_item("labs", list(x = "X")),
                               tfl_item("rtfplot", list(render_dpi = 300))))
  expect_length(s$plots, 1L)
  expect_null(s$plots[[1L]]$name)
  expect_identical(s$image$render_dpi, 300)
})

test_that("an item and its call, both ways", {
  it <- tfl_item("geom_errorbar", list(mapping = list(x = "AVISIT", ymin = "lo", ymax = tfl_r("mean + se")),
                                       data = "sm", width = 0.2,
                                       position = tfl_call("position_dodge", list(width = 0.3))))
  e <- .fig_item_lang(it)
  expect_identical(.fig_deparse(e), paste0("geom_errorbar(mapping = aes(x = AVISIT, ymin = lo, ymax = mean + se), ",
                                           "data = sm, width = 0.2, position = position_dodge(width = 0.3))"))
  back <- .fig_lang_item(e)
  expect_identical(back$fn, "geom_errorbar")
  expect_identical(back$args$mapping$x, "AVISIT")
  expect_s3_class(back$args$position, "tfl_call")
  # ggsurvfit's fit is its `x`, an object, written bare
  expect_identical(.fig_deparse(.fig_item_lang(tfl_item("ggsurvfit", list(x = "fit", linewidth = 0.3)))),
                   "ggsurvfit(x = fit, linewidth = 0.3)")
  # NULL is !r NULL; !unset is a layering's and warns
  expect_identical(as.character(.fig_lang_value(NULL)), "NULL")
  expect_warning(.fig_value_lang(tfl_unset(), "colour"), "!r NULL")
})

test_that("SR0511 an item's arguments as R text and back (the builder's R form)", {
  expect_identical(tfl_args_to_r("table_plan", list(cols = "TRT", rows = list(group = "variable"))),
                   'cols = "TRT", rows = c(group = "variable")')
  a <- tfl_args_from_r("table_plan", 'cols = "TRT", rows = c(group = "variable")')
  expect_identical(a$rows, list(group = "variable"))
  expect_identical(nrow(attr(a, "problems")), 0L)
  # a NULL argument is kept as the R text NULL, on every R (#305)
  expect_identical(unclass(tfl_args_from_r("plan_total", "label = NULL")$label),
                   unclass(tfl_r("NULL")))
  a <- tfl_args_from_r("plan_filter", "p >= 0.05")
  expect_s3_class(a$where, "tfl_r")
  g <- tfl_args_from_r("geom_line", "aes(x = AVISIT, y = mean), linewidth = 0.5, position = position_dodge(width = 0.3)")
  expect_identical(g$mapping, list(x = "AVISIT", y = "mean"))
  expect_identical(tfl_args_to_r("geom_line", g),
                   "mapping = aes(x = AVISIT, y = mean), linewidth = 0.5, position = position_dodge(width = 0.3)")
  expect_true(any(attr(tfl_args_from_r("geom_line", "linewidht = 1"), "problems")$level == "warning"))
  expect_error(tfl_args_from_r("labs", "x = ("), "not R")
})

test_that("the extension packages' functions: in the catalog, called as pkg::fn", {
  for (fn in c("geom_text_repel", "geom_label_repel", "geom_richtext", "new_scale_colour", "new_scale_fill",
               "facet_nested", "facet_nested_wrap", "facetted_pos_scales", "element_markdown",
               "element_textbox_simple")) {
    expect_false(is.null(tfl_schema(fn)$figure), info = fn)
  }
  it <- tfl_item("theme", list(axis.title.y = tfl_call("element_markdown", list(size = 9))))
  expect_identical(.fig_deparse(.fig_item_lang(it)), "theme(axis.title.y = ggtext::element_markdown(size = 9))")
  expect_identical(.fig_deparse(.fig_item_lang(tfl_item("new_scale_colour", list()))),
                   "ggnewscale::new_scale_colour()")
  o <- spec_output("figure", "F-1",
                  content = list(tfl_item("ggplot", list(data = "df", mapping = list(x = "AGE", y = "WEIGHTBL", label = "USUBJID"))),
                                 tfl_item("geom_point", list()),
                                 tfl_item("geom_text_repel", list(size = 2, max.overlaps = 5)),
                                 tfl_item("rtfplot", list())))
  code <- tfl_content_code(o)
  expect_true(any(grepl("ggrepel::geom_text_repel(size = 2, max.overlaps = 5)", code, fixed = TRUE)))
  expect_true("ggrepel" %in% attr(.fig_content_code(o), "needs"))
  skip_if_not_installed("ggrepel")
  adsl <- tfl_example_adam()$ADSL
  p <- suppressWarnings(spec_content_run(o, list(df = adsl[1:20, ])))
  expect_s3_class(p, "ggplot")
})

test_that("tfl_args_from_r(): an integer of the schema back as one, the arguments in their written order", {
  a <- tfl_args_from_r("plan_paginate_rows", "max_rows = 26")
  expect_identical(a$max_rows, 26L)
  expect_identical(tfl_args_from_r("plan_paginate_rows", tfl_args_to_r("plan_paginate_rows", list(max_rows = 26L)))$max_rows, 26L)
  g <- tfl_args_from_r("geom_line", "linewidth = 0.5, aes(x = AVISIT, y = mean), position = position_dodge(width = 0.3)")
  expect_identical(names(g), c("linewidth", "mapping", "position"))
  expect_identical(names(tfl_args_from_r("geom_line", tfl_args_to_r("geom_line", g))), names(g))
})

test_that("a figure of items is its report program's part: the study's helpers and units, none defined (A3)", {
  # (its program runs after the study's setup, which has tte_time(),
  # fmt_num() and days_per_*: no head)
  # (its data is its data rows, made by the program before it: #1268)
  o <- spec_output("figure", "F-1",
                  content = list(
                    tfl_item(".r", list(code = tfl_r("ggplot(df, aes(AVAL, CNSR))"))),
                    tfl_item(".r", list(code = tfl_r("geom_text(aes(label = fmt_num(AVAL, 1)))")))))
  code <- unlist(strsplit(as.character(tfl_content_code(o)), "\n", fixed = TRUE))
  expect_true(any(grepl("label = fmt_num(AVAL, 1)", code, fixed = TRUE)))
  expect_false(any(grepl("^if [(]!exists", code)))
  expect_false(any(grepl("(tte_time|fmt_num|days_per_week) <-", code)))
  expect_no_error(parse(text = code))
})

test_that("a call's names are quoted alike on one line and with an argument a line", {
  long <- strrep("a long title ", 6L)
  for (x in list(list("A b" = "t"), list("x = g(), b" = "t"), list(title = quote(`A b`)), list(data = quote(`x <- g()`)),
                 list(mapping = quote(aes(x = `A b`))), list(colour = quote(`if`)))) {
    short <- as.call(c(quote(labs), x))
    e <- as.call(c(quote(labs), x, list(caption = long)))
    txt <- .fig_term_text(e)
    expect_match(txt, "\n", fixed = TRUE)
    # it reads back as the same call, and the argument is written as in the short one
    expect_identical(str2lang(txt), e)
    expect_match(txt, sub("\\)$", "", sub("^labs\\(", "", .fig_term_text(short))), fixed = TRUE)
  }
  e <- as.call(list(as.name("A b"), x = 1, y = long))
  expect_identical(str2lang(.fig_term_text(e)), e)
  # in a report: a layer's data and an argument's name that are no names of R
  o <- spec_output("figure", "F-1", content = list(
    tfl_item("ggplot", list(data = "df", mapping = list(x = "AVISITN", y = "AVAL"))),
    tfl_item("geom_point", list(data = "x <- g()", colour = "grey40", alpha = 0.4, size = 1.2, stroke = 0.3, show.legend = FALSE)),
    tfl_item("labs", list("x = g(), b" = "t", caption = long))))
  code <- as.character(tfl_content_code(o))
  ex <- parse(text = code)
  expect_match(paste(code, collapse = "\n"), "geom_point(\n", fixed = TRUE)
  expect_false("g" %in% all.names(ex))
  expect_true("x <- g()" %in% all.names(ex))
})
