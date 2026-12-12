# A guard whose `!r` tag was lost stops in the reader (#893,
# R/spec_r_tags.R): the schema's type decides, never the text.

# a report file of these content lines, read
rt_read <- function(lines) {
  d <- tempfile("rtag")
  dir.create(d)
  on.exit(unlink(d, recursive = TRUE), add = TRUE)
  f <- file.path(d, "T-9-1.yml")
  writeLines(c("id: T-9-1", "kind: table", "template: {name: [tflspec_v1/standard_letter, tflspec_v1/standard_table_style]}", "content:", lines), f)
  tfl_read_output(f)
}

test_that("a guard chain read with `!r` is a tfl_r", {
  o <- rt_read(c("  - plan_cells:",
                 "      categorical: !r 'c(n == 0 ~ \"0\", \"{n}\")'",
                 "      continuous:",
                 "        \"Mean (SD)\": [!r 'N < 3 ~ \"{mean:.1f} (-)\"', \"{mean:.1f} ({sd:.2f})\"]"))
  a <- o$content[[1]]$args
  expect_s3_class(a$categorical, "tfl_r")
  expect_identical(a$categorical, tfl_r("c(n == 0 ~ \"0\", \"{n}\")"))
  ms <- a$continuous[["Mean (SD)"]]
  expect_s3_class(ms[[1]], "tfl_r")
  expect_identical(ms[[2]], "{mean:.1f} ({sd:.2f})")
})

test_that("a guard read as a quoted string into a guard-only argument stops", {
  # (the schema has no argument of guards alone: one is added here)
  real <- .schema_all
  local_mocked_bindings(.schema_all = function(figure = TRUE) {
    c(real(figure), list(plan_zero = list(
      package = "rtfreporter",
      args = list(zero = list(type = "guard"), cells = list(type = "list<guard>"),
                  text = list(type = "template|guard")))))
  })
  # with the tag: read
  o <- rt_read(c("  - plan_zero:", "      zero: !r 'n == 0 ~ \"0\"'"))
  expect_identical(o$content[[1]]$args$zero, tfl_r("n == 0 ~ \"0\""))
  # quoted: stops, naming the argument, the report and how to write it
  e <- expect_error(rt_read(c("  - plan_zero:", "      zero: 'n == 0 ~ \"0\"'")),
                    "plan_zero(zero = ) takes R here (a guard)", fixed = TRUE)
  expect_match(conditionMessage(e), "T-9-1", fixed = TRUE)
  expect_match(conditionMessage(e), "`!r 'n == 0 ~ \"0\"'`", fixed = TRUE)
  # written without the tag (a plain scalar): the same
  expect_error(rt_read(c("  - plan_zero:", "      zero: n == 0 ~ \"0\"")), "tag was lost")
  # a list of guards, one of them untagged
  expect_error(rt_read(c("  - plan_zero:",
                         "      cells: [!r 'n == 0 ~ \"0\"', 'p < 0.001 ~ \"<0.1%\"']")),
               "plan_zero(cells = ) takes R here", fixed = TRUE)
  # the old `{fn:, args:}` form is not read (canon 11-10 :378)
  expect_error(rt_read(c("  - fn: plan_zero", "    args: {zero: 'n == 0 ~ \"0\"'}")),
               "write it `- plan_zero: {<args>}`", fixed = TRUE, class = "tflspec_old_form")
  # an item whose map is itself a call (`- call: {fn:, args:}`): checked as that call
  expect_error(rt_read(c("  - call: {fn: plan_zero, args: {zero: 'n == 0 ~ \"0\"'}}")),
               "plan_zero(zero = )", fixed = TRUE)
  o <- rt_read(c("  - call: {fn: survfit2, package: ggsurvfit, args: {formula: !r 'y ~ x'}}"))
  expect_s3_class(o$content[[1]]$args, "tfl_call")
  # a quote inside is doubled, as YAML's single quotes write it
  expect_error(rt_read(c("  - plan_zero:", "      zero: \"A == 'x' ~ 'y'\"")),
               "`!r 'A == ''x'' ~ ''y'''`", fixed = TRUE)
  # template|guard: a string is a template, read as it is
  o <- rt_read(c("  - plan_zero:", "      text: 'n == 0 ~ \"0\"'"))
  expect_identical(o$content[[1]]$args$text, "n == 0 ~ \"0\"")
})

test_that("a string in a slot of only R opens as written; the check says what it is", {
  # plan_filter's where (list<r>|r): a neutral string is read as R
  o <- rt_read(c("  - plan_filter: {where: p > 0.05}"))
  expect_s3_class(o$content[[1]]$args$where, "tfl_r")
  # any other string as written (tflplanner opens it; the check refuses it)
  o <- rt_read(c("  - plan_filter: {where: 'between(AGE, 18, 65)'}"))
  expect_identical(o$content[[1]]$args$where, "between(AGE, 18, 65)")
  expect_match(tfl_schema_check(o$content[[1]])$message, "not a neutral condition", fixed = TRUE)
  o <- rt_read(c("  - plan_filter: {where: !r 'between(AGE, 18, 65)'}"))
  expect_identical(o$content[[1]]$args$where, tfl_r("between(AGE, 18, 65)"))
  # a formula's slot (plan_cell_style's where)
  o <- rt_read(c("  - plan_cell_style: {where: 'between(p, 0, 1)', bold: true}"))
  expect_identical(o$content[[1]]$args$where, "between(p, 0, 1)")
})

test_that("an `r` slot that writes a string keeps it, as the code writes it", {
  o <- rt_read(c("  - plan_columns: {cell_format: right_align}",
                 "  - plan_paginate_cols: {col_header: Continued}"))
  expect_identical(o$content[[1]]$args$cell_format, "right_align")
  expect_identical(o$content[[2]]$args$col_header, "Continued")
})

test_that("a type with a member of text keeps a plain string", {
  # template|map<...>|call<cell_rows>|list<guard|template>
  o <- rt_read(c("  - plan_cells:",
                 "      categorical: \"{n} ({p:.1f%})\"",
                 "      continuous: {\"Mean (SD)\": [\"{mean:.1f} ({sd:.2f})\"]}"))
  expect_identical(o$content[[1]]$args$categorical, "{n} ({p:.1f%})")
  # string|r
  o <- rt_read(c("  - plan_col_header: {span: Treatment}"))
  expect_identical(o$content[[1]]$args$span, "Treatment")
  # map<string, column|guard>
  o <- rt_read(c("  - table_plan: {cols: TRT01A, rows: {soc: AEBODSYS, pt: AEDECOD}}"))
  expect_identical(o$content[[1]]$args$rows$soc, "AEBODSYS")
})

test_that("the rule reads the type only", {
  ty <- function(t) .schema_type(t)
  lost <- .r_tag_lost
  g <- "n == 0 ~ \"0\""
  expect_true(lost(g, ty("guard")))
  expect_true(lost(list(tfl_r(g), g), ty("list<guard>")))
  expect_true(lost(c(a = g), ty("map<string, guard>")))
  expect_false(lost(tfl_r(g), ty("guard")))
  expect_false(lost(g, ty("template|guard")))
  expect_false(lost(g, ty("template|list<guard|template>")))
  expect_false(lost(list(tfl_r(g), "{n}"), ty("list<guard|template>")))
  # a type with no guard: the reader keeps its strings (r, formula)
  expect_false(lost("right_align", ty("r")))
  expect_false(lost("f(x)", ty("list<r>|r")))
  expect_false(lost("f(x)", ty("formula")))
  expect_false(lost("abc", ty("list<number>|r")))
  # a guard beside an r: the string is taken by the r
  expect_false(lost(g, ty("guard|r")))
  # a value no member fits, as R or not, is the check's (tfl_schema_check())
  expect_false(lost(list(a = 1), ty("guard")))
  expect_false(lost(NULL, ty("guard")))
  expect_false(lost(tfl_unset(), ty("guard")))
})

# every argument of the shipped schema (its own args and a probe of its
# `...`), with its type
rt_shipped_types <- function() {
  all <- .schema_all(figure = FALSE)
  out <- list()
  for (fn in names(all)) {
    ent <- all[[fn]]
    for (a in c(names(ent$args), if (!is.null(ent$dots)) ent$dots$key %||% "a_row")) {
      ty <- .schema_arg_type(ent, a)
      if (!is.null(ty)) out[[paste0(fn, "(", a, " = )")]] <- ty
    }
  }
  out
}

test_that("every shipped argument with a guard keeps a template written as text", {
  # (#893: each type that has a guard also takes a template or a column as
  # a string, so a plain string is that, read as it is: no valid spec
  # stops; the check fires only on a type that takes a string as a guard
  # alone, which no shipped argument has -- see the issue's comment)
  g <- "n == 0 ~ \"0\""
  ty <- Filter(function(t) .schema_has(t, "guard"), rt_shipped_types())
  expect_gt(length(ty), 0L)
  for (nm in names(ty)) {
    t <- ty[[nm]]
    expect_false(.r_tag_lost("{n}", t), label = nm)
    expect_false(.r_tag_lost(g, t), label = nm)
    expect_false(.r_tag_lost(list(tfl_r(g), "{n}"), t), label = nm)
  }
  # the guard-bearing slots of the cells, read with `!r`: a tfl_r each
  o <- rt_read(c("  - plan_compare:",
                 "      pval: [!r 'p.value < 0.001 ~ \"<0.001\"', \"{p.value:.3f}\"]",
                 "  - table_plan:",
                 "      cols: TRT01A",
                 "      rows: {soc: AEBODSYS, any: !r '~\"Any event\"'}"))
  expect_s3_class(o$content[[1]]$args$pval[[1]], "tfl_r")
  expect_identical(o$content[[1]]$args$pval[[2]], "{p.value:.3f}")
  expect_s3_class(o$content[[2]]$args$rows$any, "tfl_r")
  expect_identical(o$content[[2]]$args$rows$soc, "AEBODSYS")
})

test_that("every shipped `r` argument keeps a plain string (it is R already)", {
  # (a string in an `r` slot is never a template's text: the code writes it
  # as R, or the check refuses it -- the reader does not stop on it.  Read
  # through .r_tag_check(), the reader's own check, one argument at a time)
  all <- .schema_all(figure = FALSE)
  n <- 0L
  for (fn in names(all)) {
    for (a in names(all[[fn]]$args)) {
      t <- .schema_arg_type(all[[fn]], a)
      if (is.null(t) || .schema_has(t, "guard") ||
          !(.schema_has(t, "r") || .schema_has(t, "formula"))) next
      n <- n + 1L
      args <- stats::setNames(list("n == 0 ~ \"0\""), a)
      expect_identical(.r_tag_check(fn, args), args, label = paste0(fn, "(", a, " = )"))
    }
  }
  expect_gt(n, 0L)
})

test_that("the example study and its reports still read", {
  d <- system.file("extdata", "spec-yaml", package = "tflspec")
  for (f in list.files(file.path(d, "outputs"), pattern = "[.]yml$", full.names = TRUE)) {
    expect_no_error(tfl_read_output(f))
  }
  expect_no_error(tfl_read_study_spec(d))
})
