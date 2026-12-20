# Moved out of tests/testthat/test-tpl-demog.R (attic).

b1_item <- function(x, fn) Filter(function(it) identical(it$fn, fn), x$content)
b1_run <- function(d, o) {
  tfl_write_output(o, file.path(d, "spec", "outputs", "T-9.yml"))
  st <- tfl_read_study_spec(d)
  ard <- suppressMessages(tfl_build_ard(st, output_id = "T-9", dir = d, save = FALSE))
  ro <- tfl_resolve_output(tfl_read_outputs(d)[["T-9"]], st)
  p <- suppressMessages(tfl_content_run(ro, ard))
  list(table = as.data.frame(suppressMessages(rtfreporter::plan_apply(p, "table"))),
       st = st, ro = ro, ard = ard)
}

test_that("demog and stf_t02_demog are templates of their own: no parent", {
  for (n in c("demog", "stf_t02_demog")) {
    t <- tflspec:::.tpl_registry[[n]]
    expect_null(t$from)
    expect_null(t$root)
    expect_identical(t$body, tflspec:::.tpl_demog_body)
    expect_identical(tflspec:::.tpl_get(n, "t")$params, t$params)
  }
  expect_match(tflspec:::.tpl_registry$stf_t02_demog$label, "(FDA STF Table 2)", fixed = TRUE)
  # the summary is as it was
  expect_null(tflspec:::.tpl_registry$summary$from)
})

test_that("a required argument left empty is a classed error a GUI reads (template, args)", {
  for (n in c("demog", "stf_t02_demog")) {
    e <- tryCatch(tfl_template_expand(n, list(population = "SAF", by = "TRT01A")), error = identity)
    expect_s3_class(e, "tflspec_template_args_missing")
    expect_identical(e$template, n)
    expect_identical(e$args, c("continuous", "categorical"))
    expect_true(e$any)
    expect_match(conditionMessage(e), "give `continuous` or `categorical`")
    e <- tryCatch(tfl_template_expand(n, list(population = "SAF", continuous = "AGE")), error = identity)
    expect_s3_class(e, "tflspec_template_args_missing")
    expect_identical(e$template, n)
    expect_identical(e$args, "by")
    expect_false(e$any)
    expect_match(conditionMessage(e), "needs 'by'")
  }
})

test_that("the variables and `by` are required: the plain required-argument error", {
  for (n in c("demog", "stf_t02_demog")) {
    expect_error(tfl_template_expand(n, list(population = "SAF", by = "TRT01A")),
                 "give `continuous` or `categorical`")
    expect_error(tfl_template_expand(n, list(population = "SAF", continuous = "AGE")), "needs 'by'")
    expect_no_error(tfl_template_expand(n, list(population = "SAF", by = "TRT01A", continuous = "AGE")))
    expect_no_error(tfl_template_expand(n, list(population = "SAF", by = "TRT01A", categorical = "SEX")))
    p <- tfl_template_params(n)
    expect_null(p$continuous$default)
    expect_null(p$categorical$default)
    expect_null(p$by$default)
    expect_true(p$by$required)
  }
  # the variables are as written, not the data's
  x <- tfl_template_expand("demog", b1_args())
  an <- function(id) Filter(function(a) identical(a$id, id), x$ard$analyses)[[1L]]
  expect_null(an("CONT")$optional)
  expect_identical(an("CAT")$variables, c("AGEGR1", "SEX"))
})

test_that("`by` is not filled from the study's treatment", {
  s <- b1_study()
  s$study$settings$treatment <- "TRT01A"
  for (n in c("demog", "stf_t02_demog")) {
    o <- b1_out(n, list(continuous = "AGE"))
    expect_error(tfl_resolve_output(o, s), "needs 'by'")
    expect_null(tfl_template_params(n)$by$study)
  }
  # summary, disposition, ae_overview, param_change too (batch 2)
  for (n in c("summary", "disposition", "ae_overview", "param_change")) {
    expect_null(tfl_template_params(n)$by$study, info = n)
  }
  # other templates still take it (their batches are later)
  expect_identical(tflspec:::.tpl_get("hierarchical", "t")$params$by$study, "settings.treatment")
})

test_that("continuous_statistics, categorical_statistics, stack and where are gone: the plain unknown-parameter error", {
  for (k in c("continuous_statistics", "categorical_statistics", "stack", "where")) {
    a <- b1_args()
    a[[k]] <- "x"
    for (n in c("demog", "stf_t02_demog")) {
      expect_error(tfl_template_expand(n, a), sprintf("has no parameter '%s'", k), info = paste(n, k))
    }
  }
})

test_that("formats: the default is the active statistics catalog's (a company catalog's digits)", {
  fm <- function(x, id) Filter(function(a) identical(a$id, id), x$ard$analyses)[[1L]]$formats
  cat0 <- tfl_ard_statistics()
  cat1 <- cat0
  cat1$fmt[cat1$statistic == "sd" & cat1$kind == "continuous"] <- "xx.xxx"
  cat1$fmt[cat1$statistic == "mean" & cat1$kind == "continuous"] <- "xx.xx"
  cat1$fmt[cat1$statistic == "p" & cat1$kind == "categorical"] <- "xx.xx%"
  withr::local_options(tflspec.ard_statistics = cat1)
  x <- tfl_template_expand("demog", b1_args())
  expect_match(fm(x, "CONT"), "mean=2 | sd=3", fixed = TRUE)
  expect_identical(fm(x, "CAT"), "p=xx.xx%")
  # (given by name over the catalog's)
  y <- tfl_template_expand("demog", b1_args(formats = list(sd = 4)))
  expect_match(fm(y, "CONT"), "mean=2 | sd=4", fixed = TRUE)
  # (stf_t02_demog's formats are fixed values (canon 1.30): the catalog does not reach them)
  expect_identical(fm(tfl_template_expand("stf_t02_demog", b1_fda()), "CAT"), "p=xx.x%")
  # the built-in catalog: the digits the template had
  withr::local_options(tflspec.ard_statistics = cat0)
  z <- tfl_template_expand("demog", b1_args())
  expect_identical(fm(z, "CONT"), "N=0 | mean=1 | sd=2 | median=1 | min=0 | max=0")
  expect_identical(fm(z, "CAT"), "p=xx.x%")
})

test_that("the statistics computed are the ones formats names, plus any the cells name", {
  x <- tfl_template_expand("demog", b1_args())
  stat <- Filter(function(a) identical(a$id, "CONT"), x$ard$analyses)[[1L]]$statistics
  expect_setequal(stat, c("N", "mean", "sd", "median", "min", "max"))
  y <- tfl_template_expand("demog", b1_args(cells = list(n = "{N}", `Q1, Q3` = "{q1}, {q3}")))
  st2 <- Filter(function(a) identical(a$id, "CONT"), y$ard$analyses)[[1L]]$statistics
  expect_true(all(c("p25", "p75", "mean") %in% st2))
  cells <- b1_item(y, "plan_cells")[[1L]]$args$continuous
  expect_identical(cells[["Q1, Q3"]], "{p25}, {p75}")
  z <- tfl_template_expand("demog", list(population = "SAF", by = "TRT01A", categorical = "SEX"))
  expect_false("CONT" %in% vapply(z$ard$analyses, `[[`, "", "id"))
})

test_that("formats: the ARD's digits, by statistic and by variable; the default is today's", {
  x <- tfl_template_expand("demog", b1_args(continuous = c("AGE", "TRTDURD"),
                                           formats = list(TRTDURD = list(mean = 0, sd = 1))))
  cont <- Filter(function(a) identical(a$id, "CONT"), x$ard$analyses)[[1L]]
  expect_match(cont$formats, "mean=1 | sd=2", fixed = TRUE)
  expect_match(cont$formats, "TRTDURD:mean=0 | TRTDURD:sd=1", fixed = TRUE)
  cat <- Filter(function(a) identical(a$id, "CAT"), x$ard$analyses)[[1L]]
  expect_identical(cat$formats, "p=xx.x%")
  cells <- b1_item(x, "plan_cells")[[1L]]$args$continuous
  expect_identical(cells[["Median"]], "{median}")
  expect_identical(unlist(cells[["Mean (SD)"]]), c("{mean} ({sd})", "{mean} (-)"))
  expect_true(tfl_template_params("demog")$formats$merge)
  d <- b1_folder(na = FALSE)
  r <- b1_run(d, b1_out("demog", list(by = "TRT01A", continuous = c("AGE", "TRTDURD"), categorical = "SEX",
                                     formats = list(TRTDURD = list(mean = 0, sd = 1)))))
  txt <- unlist(lapply(r$table, as.character))
  expect_true(any(grepl("^60\\.1 \\(9\\.59\\)$", txt)))
  expect_true(any(grepl("^189 \\(135\\.0\\)$", txt)))
  expect_true(any(grepl("^41 \\(51\\.3\\)$", txt)))
})

test_that("missing_row counts the subjects with no value, last; categorical_levels shows 0 rows", {
  d <- b1_folder()
  r <- b1_run(d, b1_out("demog", list(
    by = "TRT01A", continuous = "AGE", categorical = c("SEX", "RACE"),
    missing_row = TRUE, missing_label = "Not recorded",
    categorical_levels = list(RACE = c("WHITE", "ASIAN", "BLACK OR AFRICAN AMERICAN", "OTHER", "UNKNOWN")))))
  lab <- as.character(r$table$label)
  key <- as.character(r$table$group)
  race <- lab[key == "Race, n (%)"]
  expect_setequal(race, c("WHITE", "ASIAN", "BLACK OR AFRICAN AMERICAN", "OTHER", "UNKNOWN", "Not recorded"))
  expect_true("Not recorded" %in% lab[key == "Sex, n (%)"])
  vals <- function(g) {
    k <- which(key == g & lab == "Not recorded")
    sum(as.numeric(sub(" .*$", "", unlist(r$table[k, -(1:2), drop = FALSE]))))
  }
  expect_identical(vals("Race, n (%)"), 3)
  expect_identical(vals("Sex, n (%)"), 2)
  k <- which(key == "Race, n (%)" & lab == "UNKNOWN")
  expect_true(all(grepl("^0 ", unlist(r$table[k, -(1:2), drop = FALSE]))))
  # FALSE: no such row; a value the list lacks stops
  r2 <- b1_run(d, b1_out("demog", list(by = "TRT01A", categorical = "SEX", missing_row = FALSE)))
  expect_false(any(grepl("Missing", unlist(lapply(r2$table, as.character)))))
  expect_error(b1_run(d, b1_out("demog", list(by = "TRT01A", categorical = "RACE",
                                              categorical_levels = list(RACE = c("ASIAN", "WHITE"))))),
               "code list does not")
  expect_error(tfl_template_expand("demog", b1_args(categorical_levels = list(RACE = "ASIAN"))),
               "not in `categorical`")
  expect_error(tfl_template_expand("demog", b1_args(missing_row = TRUE, missing_label = c("a", "b"))),
               "one text")
  # (stf_t02_demog's own levels for variables the report does not use are ignored)
  expect_no_error(tfl_template_expand("stf_t02_demog", b1_args()))
})

test_that("total: a Total column last, labelled by total_label", {
  x <- tfl_template_expand("demog", b1_args(total = TRUE, total_label = "All subjects"))
  expect_identical(b1_item(x, "plan_total")[[1L]]$args, list(label = "All subjects", position = "last"))
  expect_length(b1_item(tfl_template_expand("demog", b1_args()), "plan_total"), 0L)
  expect_true(Filter(function(a) identical(a$id, "CONT"), x$ard$analyses)[[1L]]$overall)
})

test_that("header_n and col_header: the arm heading text, {n} dropped with none; the layout's own header by default", {
  x <- tfl_template_expand("demog", b1_args())
  # (the old study header is the layouts' own default on spec-v3, canon CG-5)
  expect_identical(vapply(b1_item(x, "plan_col_header")[[1L]]$args$header, function(e) e$text %||% "", ""),
                   c("", "{col}", "Characteristic", "(N={n})"))
  expect_length(b1_item(tfl_template_expand("demog", b1_args(col_header = tfl_unset())), "plan_col_header"), 0L)
  z <- tfl_template_expand("demog", b1_args(col_header = "{col}\n(N={n})"))
  expect_identical(b1_item(z, "plan_col_header")[[1L]]$args$header[[2L]]$text, "{col}\n(N={n})")
  w <- tfl_template_expand("demog", b1_args(col_header = "{col}\nN={n}", header_n = "none"))
  expect_identical(b1_item(w, "plan_col_header")[[1L]]$args$header[[2L]]$text, "{col}")
  # the percentages are over the analysis set the headings' N counts (canon 1.31): no `denominator`
  y <- tfl_template_expand("demog", b1_args())
  expect_identical(Filter(function(a) identical(a$id, "BIGN"), y$ard$analyses)[[1L]]$data, "adsl_sub")
  expect_identical(Filter(function(a) identical(a$id, "CAT"), y$ard$analyses)[[1L]]$denominator, "adsl_sub")
  expect_error(tfl_template_expand("demog", b1_args(header_n = "tested")), "header_n")
  for (n in c("demog", "stf_t02_demog")) {
    expect_error(tfl_template_expand(n, b1_args(denominator = "adsl_itt")), "there is no `denominator` parameter")
  }
  expect_identical(tfl_template_params("demog")$header_n$choices, c("denominator", "set", "none"))
})

test_that("widths: NULL is the content's, auto the row title 35%, numbers are relative", {
  cl <- list(TRT01A = c("Drug X", "Control"))
  expect_length(b1_item(tfl_template_expand("demog", b1_args(), codelists = cl), "plan_columns"), 0L)
  x <- tfl_template_expand("demog", b1_args(widths = "auto"), codelists = cl)
  expect_equal(b1_item(x, "plan_columns")[[1L]]$args$widths, c(35, 32.5, 32.5))
  y <- tfl_template_expand("demog", b1_args(widths = "auto", total = TRUE), codelists = cl)
  expect_equal(b1_item(y, "plan_columns")[[1L]]$args$widths, c(35, rep(65 / 3, 3)))
  z <- tfl_template_expand("demog", b1_args(widths = c(40, 20, 20)), codelists = cl)
  expect_equal(b1_item(z, "plan_columns")[[1L]]$args$widths, c(40, 20, 20))
  expect_length(b1_item(tfl_template_expand("demog", b1_args(widths = "auto")), "plan_columns"), 0L)
  expect_error(tfl_template_expand("demog", b1_args(widths = c(40, -1))), "relative widths")
  expect_error(tfl_template_expand("demog", b1_args(widths = "wide")), "relative widths")
  # stf_t02_demog's default is auto
  expect_identical(tfl_template_params("stf_t02_demog")$widths$default, "auto")
  expect_null(tfl_template_params("demog")$widths$default)
})

test_that("the defaults are today's output: the layout's header and its stub, no blank rows, 30 rows", {
  x <- tfl_template_expand("demog", b1_args())
  # (the old study header is the layouts' own default on spec-v3, canon CG-5)
  expect_identical(vapply(x$content, `[[`, "", "fn"),
                   c("table_plan", "plan_cells", "plan_labels", "plan_col_header", "plan_stub",
                     "plan_paginate_rows"))
  expect_identical(b1_item(x, "plan_paginate_rows")[[1L]]$args, list(max_rows = 30L, split = "group_safe"))
  y <- tfl_template_expand("demog", b1_args(max_rows = 20, blanks = FALSE, heading = "Characteristic"))
  expect_identical(b1_item(y, "plan_paginate_rows")[[1L]]$args, list(max_rows = 20L, split = "group_safe"))
  expect_identical(b1_item(y, "plan_blanks")[[1L]]$args, list(first = FALSE, last = FALSE))
  expect_identical(b1_item(y, "plan_stub")[[1L]]$args,
                   list(name = "row_label", before = TRUE, heading = "Characteristic"))
  b <- tfl_template_expand("demog", b1_args(blanks = TRUE, blanks_counted = TRUE))
  expect_identical(b1_item(b, "plan_blanks")[[1L]]$args, list(where = "between_groups", counted = TRUE))
  g <- tfl_template_expand("demog", b1_args(border_group = list(bottom = TRUE)))
  expect_identical(b1_item(g, "plan_style")[[1L]]$args$border_group,
                   tfl_call("rtf_border", list(bottom = TRUE)))
})

test_that("tfl_tpl_args(): where each demog value comes from", {
  s <- b1_study()
  a <- tfl_tpl_args("demog", study = s)
  expect_identical(a$layer[a$param == "blanks"], "study: plan_blanks.where")
  expect_identical(a$layer[a$param == "by"], "template")
  b <- tfl_tpl_args("demog")
  # (max_rows refers to the study (canon 1.29): with none, its fallback)
  expect_identical(b$layer[b$param == "max_rows"], "fallback")
  # (the analysis set: a shown parameter, the report's, A2-T Q2)
  expect_true("population" %in% b$param)
})

test_that("flat args read; every parameter in one part", {
  mk <- function(t) tfl_set_report_set(tfl_output("T-1", "table", template = t), "SAF")
  flat <- tflspec:::.tpl_spec_of(mk(list(name = "demog", by = "TRT01A", total_label = "All")))
  expect_identical(flat$args$total_label, "All")
  for (n in c("demog", "stf_t02_demog")) {
    p <- names(tfl_template_params(n))
    parts <- tflspec:::.tpl_registry[[n]]$parts
    expect_setequal(c(parts$ard, parts$content), setdiff(p, "population"))
    expect_length(intersect(parts$ard, parts$content), 0L)
  }
  # a report runs end to end and reads back
  d <- b1_folder(na = FALSE)
  o <- tfl_set_report_set(tfl_output("T-9", "table", template = list(
    name = "demog", by = "TRT01A", continuous = "AGE", categorical = c("SEX", "RACE"), total = TRUE,
    total_label = "All subjects", blanks = FALSE, widths = c(40, 20, 20, 20)),
    codelists = list(TRT01A = list(list(value = "Drug X", label = "Drug X"),
                                   list(value = "Control", label = "Control")))), "SAF")
  r <- b1_run(d, o)
  expect_identical(tfl_read_outputs(d)[["T-9"]]$template$args$total_label, "All subjects")
  expect_true("All subjects" %in% names(r$table))
  # A = B: the program and the build give the same table
  code <- tfl_content_code(r$ro, pipe = "|>")
  e <- new.env()
  e$ard <- r$ard
  suppressMessages(eval(parse(text = code), envir = e))
  expect_identical(as.data.frame(suppressMessages(rtfreporter::plan_apply(e$plan, "table"))), r$table)
})

test_that("stf_t02_demog: the FDA look as its own defaults; it runs", {
  d <- b1_folder()
  x <- tfl_template_expand("stf_t02_demog", b1_fda())
  expect_identical(b1_item(x, "plan_total")[[1L]]$args$label, "Total Population")
  hdr <- b1_item(x, "plan_col_header")[[1L]]
  expect_identical(hdr$args$header[[2L]]$text, "{col}\nN={n}")
  expect_identical(hdr$args$header[[1L]]$text, "Characteristic")
  expect_identical(b1_item(x, "plan_stub")[[1L]]$args$heading, "Characteristic")
  expect_identical(b1_item(x, "plan_blanks")[[1L]]$args, list(first = FALSE, last = FALSE))
  # (the rule under each block is the style set "stf_t02"'s, not a default of the template)
  expect_null(unlist(lapply(b1_item(x, "plan_style"), function(it) it$args$border_group)))
  ro <- tfl_resolve_output(b1_out("stf_t02_demog", b1_fda()[-1L]), b1_study())
  expect_true(any(vapply(b1_item(ro, "plan_style"), function(it) !is.null(it$args$border_group), NA)))
  expect_identical(b1_item(x, "plan_cells")[[1L]]$args$continuous[["Median (min, max)"]],
                   "{median} ({min}, {max})")
  # the study's look does not reach it: its look is fixed
  s <- b1_study()
  tp <- attr(tfl_resolve_output(b1_out("stf_t02_demog", b1_fda()[-1L]), s), "template")
  expect_length(tp$study, 0L)
  r <- b1_run(d, b1_out("stf_t02_demog", b1_fda()[-1L],
                        codelists = list(TRT01A = list(list(value = "Drug X", label = "Drug X"),
                                                       list(value = "Control", label = "Control")))))
  expect_true("Total Population" %in% names(r$table))
  grp <- as.character(r$table$group)
  expect_true(all(c("Sex, n (%)", "Age, years", "Country of participation, n (%)") %in% grp))
  expect_true("Median (min, max)" %in% as.character(r$table$label))
})

test_that("tfl_tpl: the arms come from the ARD for the widths (stf_t02_demog's auto)", {
  skip_if_not_installed("cards")
  saf <- tflspec::adsl[tflspec::adsl$SAFFL == "Y", ]
  fm <- list(cards::everything() ~ list(N = 0, mean = 1, sd = 2, median = 1, min = 0, max = 0))
  ard <- cards::bind_ard(
    cards::ard_tabulate(saf, variables = TRT01A),
    cards::apply_fmt_fun(cards::ard_summary(saf, by = TRT01A, variables = AGE, fmt_fun = fm)),
    cards::apply_fmt_fun(cards::ard_tabulate(saf, by = TRT01A, variables = SEX,
      fmt_fun = cards::everything() ~ list(p = cards::label_round(1, scale = 100)))))
  p <- tpl_demog(ard, population = "SAF", by = "TRT01A", continuous = "AGE", categorical = "SEX")
  tab <- as.data.frame(suppressMessages(rtfreporter::plan_apply(p, "table")))
  expect_true(all(c("Drug X", "Control") %in% names(tab)))
  p2 <- tfl_tpl(ard, "stf_t02_demog", population = "SAF", by = "TRT01A", continuous = "AGE", categorical = "SEX")
  expect_s3_class(p2, "table_plan")
  # (the template's `auto` widths: the row title 35%, the three columns -- two arms and the Total -- share the rest)
  w <- tfl_template_expand("stf_t02_demog", b1_fda(), codelists = list(TRT01A = c("Drug X", "Control")))
  expect_equal(b1_item(w, "plan_columns")[[1L]]$args$widths, c(35, rep(65 / 3, 3)))
})

test_that("widths auto: a report with no code list for the arms takes them from the ARD, as tfl_tpl() does", {
  d <- b1_folder(na = FALSE)
  o <- b1_out("stf_t02_demog", b1_fda()[-1L])
  tfl_write_output(o, file.path(d, "spec", "outputs", "T-9.yml"))
  st <- tfl_read_study_spec(d)
  ard <- suppressMessages(tfl_build_ard(st, output_id = "T-9", dir = d, save = FALSE))
  ro <- tfl_resolve_output(tfl_read_outputs(d)[["T-9"]], st)
  # (resolved: no plan_columns, the arms are not known)
  expect_length(b1_item(ro, "plan_columns"), 0L)
  ro$content <- tflspec:::.tpl_auto_widths(ro, ard)
  fns <- vapply(ro$content, `[[`, "", "fn")
  expect_identical(sum(fns == "plan_columns"), 1L)
  expect_identical(which(fns == "plan_columns") + 1L, which(fns == "plan_paginate_rows"))
  expect_equal(b1_item(ro, "plan_columns")[[1L]]$args$widths, c(35, rep(65 / 3, 3)))
  # a plan_columns the report gives is left alone; widths NULL (demog) makes none
  ro2 <- tfl_resolve_output(tfl_read_outputs(d)[["T-9"]], st)
  ro2$content <- c(ro2$content, list(tfl_item("plan_columns", list(widths = c(40, 30, 30, 0)))))
  expect_identical(sum(vapply(tflspec:::.tpl_auto_widths(ro2, ard), `[[`, "", "fn") == "plan_columns"), 1L)
  o3 <- b1_out("demog", c(list(by = "TRT01A"), list(continuous = "AGE")))
  tfl_write_output(o3, file.path(d, "spec", "outputs", "T-9.yml"))
  ro3 <- tfl_resolve_output(tfl_read_outputs(d)[["T-9"]], st)
  # (no widths of its own: the style's plan_columns stays, style_table's
  # 40 / 18, canon 12-06 -- not one from the ARD)
  pc3 <- b1_item(list(content = tflspec:::.tpl_auto_widths(ro3, ard)), "plan_columns")
  expect_length(pc3, 1L)
  expect_equal(pc3[[1L]]$args$widths, list(row_label = 40, .values = 18))
  # the run itself
  p <- suppressMessages(tfl_content_run(ro, ard))
  expect_s3_class(p, "table_plan")
})

test_that("`!unset` in detail: cells omitted, sd_missing no guard, header_n no N, style none", {
  x <- tfl_template_expand("demog", b1_args(cells = tfl_unset(), count_cell = "{n} ({p})"))
  expect_identical(names(b1_item(x, "plan_cells")[[1L]]$args), "categorical")
  expect_length(b1_item(tfl_template_expand("demog", b1_args(cells = tfl_unset())), "plan_cells"), 0L)
  y <- tfl_template_expand("demog", b1_args(sd_missing = tfl_unset()))
  expect_identical(b1_item(y, "plan_cells")[[1L]]$args$continuous[["Mean (SD)"]], "{mean} ({sd})")
  z <- tfl_template_expand("stf_t02_demog", b1_fda(header_n = tfl_unset()))
  expect_identical(b1_item(z, "plan_col_header")[[1L]]$args$header[[2L]]$text, "{col}")
  s <- b1_study()
  # (stf_t02_demog fixes its style, canon 1.32: `!unset` is another value, a stop;
  # demog's unset style lays no set)
  expect_error(tfl_resolve_output(b1_out("stf_t02_demog", b1_fda(style = tfl_unset())[-1L]), s),
               "fixes its style")
  r <- tfl_resolve_output(b1_out("demog", b1_args(style = tfl_unset())[-1L]), s)
  expect_identical(r$page$rtf_page$orientation, "landscape")  # (the series page's)
  expect_false(any(vapply(r$content, function(it) identical(it$args$font, "Arial"), NA)))
  # NA and NULL stay distinct from unset
  expect_length(b1_item(tfl_template_expand("demog", c(b1_args(), list(max_rows = NULL))), "plan_paginate_rows")[[1L]]$args$max_rows, 0L)
})

test_that("demog: max_rows and widths reference the study standard (canon 1.29), rounding is no parameter (1.40); stf_t02_demog: none", {
  # (the study's cards: its copy of the series, canon 12-01 :515)
  d <- withr::local_tempdir()
  src <- system.file("extdata", "spec-yaml", package = "tflspec")
  file.copy(list.files(src, full.names = TRUE), d, recursive = TRUE)
  set_series_cards(d, c("  - plan_paginate_rows: {max_rows: 18}",
                        "  - plan_columns: {widths: {row_label: 40, .values: 18}}"))
  s <- tfl_read_study_spec(d)
  cols <- function(r) Filter(function(it) it$fn == "plan_columns", r$content)
  rows <- function(r) Filter(function(it) it$fn == "plan_paginate_rows", r$content)[[1L]]$args$max_rows
  digits <- function(r) Filter(function(it) it$fn == "plan_digits", r$content)
  for (n in c("demog", "stf_t02_demog")) {
    a <- (if (n == "demog") b1_args() else b1_fda())[-1L]
    base <- tfl_resolve_output(b1_out(n, a), b1_study())
    # the study says nothing: no plan_digits item, 30 rows (today's output)
    expect_length(digits(base), 0L)
    expect_identical(rows(base), 30L)
    r <- tfl_resolve_output(b1_out(n, a), s)
    # the study's rounding is its setup's (canon 1.40): no plan_digits item here
    expect_length(digits(r), 0L)
    if (n == "demog") {
      expect_identical(rows(r), 18L)
      # (the widths by column name, as the study's plan_columns(widths = ) gives them)
      expect_equal(cols(r)[[1L]]$args$widths, list(row_label = 40, .values = 18))
      expect_setequal(intersect(c("max_rows", "widths"), attr(r, "template")$study), c("max_rows", "widths"))
    } else {
      # canon 1.30: the template's values, not the study's
      expect_identical(rows(r), 30L)
      expect_false(any(c("max_rows", "widths", "rounding") %in% attr(r, "template")$study))
    }
    # the report's own value wins
    r2 <- tfl_resolve_output(b1_out(n, c(a, list(max_rows = 9))), s)
    expect_identical(rows(r2), 9L)
  }
  p <- tfl_template_params("demog")
  expect_identical(p$widths$study, "plan_columns.widths")
  expect_identical(p$max_rows$study, "plan_paginate_rows.max_rows")
  expect_null(p$widths$default)
  expect_identical(p$max_rows$default, 30L)
  expect_false("rounding" %in% names(p))
  q <- tfl_template_params("stf_t02_demog")
  expect_identical(q$widths$default, "auto")
  expect_identical(q$max_rows$default, 30L)
})

test_that("stf_t02_demog is values only (canon 1.30): no reference; formats and missing_row fixed", {
  p <- tfl_template_params("stf_t02_demog")
  refs <- names(Filter(function(x) length(x$study) && !isFALSE(x$study), p))
  # (`population` is the report's field, until its removal)
  expect_identical(setdiff(refs, "population"), character())
  a <- tfl_tpl_args("stf_t02_demog")
  expect_false(any(c("formats", "missing_row", "denominator") %in% a$param))
  expect_error(tfl_template_expand("stf_t02_demog", b1_fda(formats = list(mean = 2))),
               "there is no `formats` parameter")
  expect_error(tfl_template_expand("stf_t02_demog", b1_fda(missing_row = FALSE)),
               "there is no `missing_row` parameter")
  # the digits are the built-in catalog's, whatever a company catalog says
  fm <- function(x, id) Filter(function(a) identical(a$id, id), x$ard$analyses)[[1L]]$formats
  old <- options(tflspec.ard_statistics = local({
    st <- tflspec:::.series_part("statistics")
    st$fmt[st$statistic == "mean"] <- "xx.xx"
    st
  }))
  on.exit(options(old), add = TRUE)
  expect_match(fm(tfl_template_expand("demog", b1_args()), "CONT"), "mean=2", fixed = TRUE)
  x <- tfl_template_expand("stf_t02_demog", b1_fda())
  expect_identical(fm(x, "CONT"), "N=0 | mean=1 | sd=2 | median=1 | min=0 | max=0")
  expect_identical(fm(x, "CAT"), "p=xx.x%")
  # the Missing step is there, the % over the analysis set
  expect_true("adsl_miss" %in% vapply(x$ard$analysis_data, `[[`, "", "id"))
  expect_identical(Filter(function(a) identical(a$id, "CAT"), x$ard$analyses)[[1L]]$denominator, "adsl_sub")
})

test_that("the `unset` flag is shown for the migrated templates, NA for the others", {


  # (extends [defaults], batch 2 (ii)): summary, disposition, ae_overview and


  # param_change are migrated too


  for (n in c("demog", "stf_t02_demog", "summary", "disposition", "ae_overview", "param_change")) {


    a <- tfl_tpl_args(n)


    expect_false(anyNA(a$unset), info = n)


    expect_true(all(a$unset %in% c("omit", "stop", "step_off")), info = n)


    pr <- tfl_template_params(n)


    expect_identical(unname(vapply(pr[a$param], function(p) p$unset, "")), a$unset)


    # (the flag the body checks)


    expect_identical(unname(vapply(tflspec:::.tpl_registry[[n]]$params, `[[`, "", "unset")),


                     unname(vapply(pr, `[[`, "", "unset")))


  }


  # (extends [defaults], batch 2 (ii)): hierarchical, not migrated, is the NA case


  expect_true(all(is.na(tfl_tpl_args("hierarchical")$unset)))


  expect_true(all(is.na(vapply(tfl_template_params("hierarchical"), function(p) p$unset, ""))))


})

sr_study_b1 <- function(settings) {
  d <- withr::local_tempdir()
  file.copy(list.files(system.file("extdata", "spec-yaml", package = "tflspec"), full.names = TRUE), d,
            recursive = TRUE)
  write_study_yml(d, list(study_id = "SR-1", settings = c(list(treatment = "TRT01P"), settings)))
  tfl_read_study_spec(d)
}

# tflplanner's sample study writes the same settings another way: the unnamed
# cell (`default`) and the header as cells (`header`); a reference may name
# several keys, read in order
b1_planner_defaults <- c(
  "content:", "  - normalize_ard: {}", "  - plan_cells:", "      default: '{n:.0f} ({p:.1f%})'",
  "  - plan_col_header:", "      header:", "        - line: '1'", "          cols: row_label",
  "        - line: '1'", "          cols: .values", "          span: each", "          text: '{col}'",
  "        - line: '2'", "          cols: row_label", "          text: Characteristic",
  "        - line: '2'", "          cols: .values", "          span: each", "          text: (N={n})",
  "  - plan_stub:", "      name: row_label", "      before: true", "      heading: ''",
  "  - plan_blanks:", "      where: between_groups")

test_that("a reference may name several keys: plan_cells.default and plan_col_header.header", {
  d <- b1_folder(defaults = b1_planner_defaults)
  o <- b1_out("demog", b1_args()[-1L])
  r <- b1_run(d, o)
  # the categorical rows are there, with the study's cell
  expect_true(any(grepl("^ *[0-9]+ +[(][0-9.]+[)]$", unlist(r$table[-1L]))))
  hdr <- b1_item(r$ro, "plan_col_header")[[1L]]
  expect_null(hdr$args$lines)
  expect_identical(vapply(hdr$args$header, function(e) e$text %||% "", ""),
                   c("", "{col}", "Characteristic", "(N={n})"))
  code <- paste(tfl_content_code(r$ro, pipe = "|>"), collapse = "
")
  # (the old study header is the layouts' own default on spec-v3, canon CG-5)
  # (the header is the template's own default now: no study reference, no argument in the call)
  expect_no_match(code, "col_header = list(", fixed = TRUE)
  expect_match(code, "count_cell", fixed = TRUE)
  expect_match(code, "{n:.0f} ({p:.1f%})", fixed = TRUE)
  # (A = B: the program gives the same table)
  e <- new.env()
  e$ard <- r$ard
  suppressMessages(eval(parse(text = code), envir = e))
  expect_identical(as.data.frame(suppressMessages(rtfreporter::plan_apply(e$plan, "table"))), r$table)
  # the help shows the key that was found
  a <- tfl_tpl_args("demog", r$st, "SAF")
  expect_identical(a$layer[a$param == "count_cell"], "study: plan_cells.default")
  expect_identical(a$study_key[a$param == "count_cell"], "plan_cells.default")
  # none found: the first key, and the key text names them all
  a0 <- tfl_tpl_args("demog", b1_study(), "SAF")
  expect_identical(a0$study_key[a0$param == "count_cell"], "plan_cells.categorical")
  expect_match(tflspec:::.tpl_ref_text(c("plan_cells.categorical", "plan_cells.default")),
               "plan_cells.categorical, plan_cells.default", fixed = TRUE)
  # a single key: as before
  expect_identical(tflspec:::.tpl_study_find("settings.params", NULL, sr_study_b1(list(params = 1)))$value, 1)
})
