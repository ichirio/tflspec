# The values `args` and `post` write, judged by the argument's kind in the
# catalog (tfl_ard_args()): said when the definition is read, a warning as
# for an argument the function does not have.

test_that("SR0259 a value that does not fit its argument's kind is said", {
  skip_if_not_installed("cards")
  skip_if_not_installed("cardx")
  ci <- function(args) list(method = "proportion_ci", population_id = "SAF",
                            by = "TRT01A", variables = "SEX", args = args)
  expect_warning(exact_spec(ci("conf.level = 95")),
                 "ard_categorical_ci\\(conf.level = \\) is between 0 and 1")
  expect_warning(exact_spec(ci("conf.level = \"0.9\"")),
                 "conf.level = \\) is a number; got \"0.9\"")
  expect_warning(exact_spec(ci("method = \"wilson_cc\"")),
                 "method = \\) is one of \"waldcc\", \"wald\"")
  expect_warning(exact_spec(ci("method = \"wilson\", value = \"Y\"")),
                 "value = \\) is a list \\(list\\(mean = 1L\\)\\) or a formula \\(AGE ~ list\\(mean = 1L\\)\\)")
  expect_warning(exact_spec(list(method = "hierarchical", population_id = "SAF",
                                 by = "TRT01A", variables = "SEX | AGEGR1",
                                 args = "over_variables = \"yes\"")),
                 "T / A: ard_stack_hierarchical\\(over_variables = \\) is TRUE or FALSE; got \"yes\"")
  # the values that fit, a name and a call pass
  expect_no_warning(exact_spec(ci(paste(
    "conf.level = 0.9, method = \"wilson\", value = list(SEX = \"F\")"))))
  expect_no_warning(exact_spec(ci("conf.level = level")))
  expect_no_warning(exact_spec(ci("conf.level = 1 - 0.05")))
  expect_no_warning(exact_spec(list(method = "continuous", population_id = "SAF",
                                    variables = "AGE",
                                    args = "fmt_fun = AGE ~ list(mean = 1L)")))
})

test_that("the value of each kind is judged", {
  p <- function(arg, code, kind, choices = "", fn = "")
    .arg_value_problem(arg, str2lang(code), kind, choices, fn)
  expect_null(p("overall", "TRUE", "logical"))
  expect_match(p("overall", "1", "logical"), "TRUE or FALSE")
  expect_null(p("times", "c(6, 12, -1)", "number"))
  expect_match(p("times", "c(6, \"12\")", "number"), "is a number")
  expect_null(p("type", "\"risk\"", "choice", "survival | risk | cumhaz"))
  expect_match(p("type", "\"hazard\"", "choice", "survival | risk | cumhaz"),
               "is one of \"survival\", \"risk\", \"cumhaz\"; got \"hazard\"")
  expect_null(p("unit_label", "\"years\"", "text"))
  expect_match(p("unit_label", "100", "text"), "text in quotes")
  expect_null(p("y", "\"survival::Surv(AVAL, 1 - CNSR)\"", "formula"))
  expect_null(p("formula", "AVAL ~ TRT01P", "formula"))
  expect_match(p("formula", "1", "formula"), "is a formula")
  expect_match(p("y", "\"Surv(AVAL,\"", "formula"), "does not read as R")
  expect_null(p("id", "USUBJID", "column"))
  expect_match(p("id", "1", "column"), "a column of the data")
  # code: by its shape
  expect_null(p("method.args", "list(var.equal = TRUE)", "code"))
  expect_match(p("method.args", "\"var.equal\"", "code"), "a list: list")
  expect_null(p("tidy_fun", "broom::tidy", "code"))
  expect_match(p("tidy_fun", "\"tidy\"", "code"), "a function")
  expect_null(p("x", "lm(AGE ~ TRT01A, data = data)", "code"))
  expect_match(p("x", "\"fit\"", "code"), "R that makes the object")
  expect_null(p("stats_to_remove", "c(\"term\", \"label\")", "code"))
  expect_null(p("stats_to_remove", "term", "code"))
  expect_null(p("filter", "n >= 2", "code"))
  expect_match(p("filter", "\"n >= 2\"", "code"), "not in quotes")
  expect_null(p("sort", "\"alphanumeric\"", "code", "descending | alphanumeric"))
  expect_null(p("sort", "list(AEDECOD = \"descending\")", "code",
                "descending | alphanumeric"))
  expect_match(p("sort", "\"frequency\"", "code", "descending | alphanumeric"),
               "\"descending\", \"alphanumeric\"")
  # an argument of any R: not judged; one function's own shape first
  expect_null(p("weights", "\"w\"", "code"))
  expect_null(p("value", "0", "code", fn = "replace_null_statistic"))
  expect_match(p("value", "0", "code", fn = "ard_tabulate_value"), "a list")
  expect_null(p("fmt_fun", "2L", "code", fn = "add_calculated_row"))
  # NA is the program's (a default written out)
  expect_null(p("conf.level", "NA", "number"))
})

test_that("the arguments of one function's own shape are judged", {
  p <- function(arg, code, fn)
    .arg_value_problem(arg, str2lang(code), "code", "", fn)
  # the stratified Wilson weights: numbers between 0 and 1 adding up to 1
  expect_null(p("weights", "c(0.5, 0.3, 0.2)", "ard_categorical_ci"))
  expect_null(p("weights", "rep(0.25, 4L)", "ard_categorical_ci"))
  expect_null(p("weights", "w", "ard_categorical_ci"))
  expect_match(p("weights", "c(0.5, 0.6)", "ard_categorical_ci"),
               "numbers between 0 and 1 that add up to 1")
  expect_match(p("weights", "\"w\"", "ard_categorical_ci"), "add up to 1")
  # the levels a pairwise analysis compares: a vector
  expect_null(p("include", "c(\"Placebo\", \"Drug A\")", "ard_pairwise"))
  expect_null(p("include", "\"Placebo\"", "ard_pairwise"))
  expect_null(p("include", "levels(data$TRT01A)[1:2]", "ard_pairwise"))
  expect_match(p("include", "list(\"Placebo\")", "ard_pairwise"),
               "the levels compared, as a vector")
  expect_match(p("include", "TRUE", "ard_pairwise"), "as a vector")
  # a calculated statistic's format: decimals, "xx.x" or a function
  expect_null(p("fmt_fun", "2L", "add_calculated_row"))
  expect_null(p("fmt_fun", "\"xx.x\"", "add_calculated_row"))
  expect_null(p("fmt_fun", "\"xx.xx%\"", "add_calculated_row"))
  expect_null(p("fmt_fun", "cards::label_round(1)", "add_calculated_row"))
  expect_null(p("fmt_fun", "function(x) format(x, nsmall = 1)", "add_calculated_row"))
  expect_match(p("fmt_fun", "1.5", "add_calculated_row"), "a whole number of decimals")
  expect_match(p("fmt_fun", "\"x.x.x\"", "add_calculated_row"), "a format")
  expect_match(p("fmt_fun", "\"xx%.x\"", "add_calculated_row"), "a format")
  expect_match(p("fmt_fun", "TRUE", "add_calculated_row"), "a format")
  expect_match(p("fmt_fun", "list(se = 2L)", "add_calculated_row"), "a format")
  # the value a NULL statistic gets: one value
  expect_null(p("value", "0", "replace_null_statistic"))
  expect_null(p("value", "\"NE\"", "replace_null_statistic"))
  expect_null(p("value", "NA", "replace_null_statistic"))
  expect_match(p("value", "c(0, 1)", "replace_null_statistic"), "one value")
  expect_match(p("value", "list(0)", "replace_null_statistic"), "one value")
})

test_that("cards takes the formats the check lets through", {
  skip_if_not_installed("cards")
  for (f in c("xx", "xx.x", "xx.xx%", "x.x")) {
    expect_true(.fmt_string_ok(f), label = f)
    expect_true(is.function(cards::alias_as_fmt_fun(f)), label = f)
  }
  for (f in c("x", "x.x.x", "xx%.x", "%xx", "9.9")) {
    expect_false(.fmt_string_ok(f), label = f)
    expect_error(cards::alias_as_fmt_fun(f), label = f)
  }
})

test_that("a post step's calculated row is judged and runs", {
  skip_if_not_installed("cards")
  hier <- function(post) list(method = "continuous", population_id = "SAF",
                              by = "TRT01A", variables = "AGE",
                              statistics = "N | mean | sd", post = post)
  expect_warning(exact_spec(hier(paste(
    "cards::add_calculated_row(expr = sd / sqrt(N), stat_name = \"se\",",
    "fmt_fun = \"x.x.x\")"))),
    "add_calculated_row\\(fmt_fun = \\) is a whole number of decimals")
  expect_warning(exact_spec(hier(
    "cards::update_ard_fmt_fun(stat_names = \"mean\", fmt_fun = \"2 decimals\")")),
    "update_ard_fmt_fun\\(fmt_fun = \\) is a whole number of decimals")
  expect_warning(exact_spec(hier(
    "cards::update_ard_fmt_fun(stat_names = \"mean\", fmt_fun = 2L, filtr = TRUE)")),
    "`post` update_ard_fmt_fun\\(\\) has no argument `filtr`")
  expect_warning(exact_spec(hier("cards::replace_null_statistic(value = c(0, 1))")),
                 "replace_null_statistic\\(value = \\) is one value")
  expect_no_warning(exact_spec(hier(paste(
    "cards::add_calculated_row(expr = sd / sqrt(N), stat_name = \"se\",",
    "fmt_fun = \"xx.xx\") | cards::replace_null_statistic(value = 0)"))))
  # what the check lets through, cards runs
  ard <- cards::ard_summary(cards::ADSL, by = ARM, variables = AGE,
                            statistic = ~ cards::continuous_summary_fns(c("N", "mean", "sd")))
  se <- cards::add_calculated_row(ard, expr = sd / sqrt(N), stat_name = "se",
                                  fmt_fun = "xx.xx")
  se <- cards::apply_fmt_fun(se)
  v <- se$stat_fmt[se$stat_name == "se"]
  expect_true(all(grepl("^ ?[0-9]+[.][0-9]{2}$", unlist(v))))
})

test_that("a function not of cards or cardx is not judged by the catalog's kinds", {
  expect_identical(.ard_arg_value_problems("T / A", "stats::t.test", "mu = \"a\""),
                   character())
})

test_that("a post step's arguments and values are said", {
  skip_if_not_installed("cards")
  hier <- function(post) list(method = "hierarchical", population_id = "SAF",
                              dataset = "ADSL", by = "TRT01A",
                              variables = "SEX | AGEGR1", post = post)
  expect_warning(exact_spec(hier("cards::filter_ard_hierarchical(filtr = n > 1)")),
                 "`post` filter_ard_hierarchical\\(\\) has no argument `filtr`")
  expect_warning(exact_spec(hier("cards::filter_ard_hierarchical(filter = \"n > 1\")")),
                 "filter_ard_hierarchical\\(filter = \\) is an expression")
  expect_warning(exact_spec(hier("cards::sort_ard_hierarchical(sort = \"frequency\")")),
                 "sort_ard_hierarchical\\(sort = \\) is \"descending\"")
  expect_no_warning(exact_spec(hier(paste(
    "cards::filter_ard_hierarchical(filter = n > 1, keep_empty = TRUE) |",
    "cards::sort_ard_hierarchical(sort = \"alphanumeric\")"))))
  # a step of another package, or the study's own, is the program's
  expect_no_warning(exact_spec(hier("dplyr::filter(stat_name != \"N\")")))
})

test_that("the catalog describes the post helpers' arguments", {
  skip_if_not_installed("cards")
  for (fn in c("add_calculated_row", "filter_ard_hierarchical",
               "sort_ard_hierarchical", "update_ard_stat_label",
               "update_ard_fmt_fun")) {
    a <- tfl_ard_args(paste0("cards::", fn))
    expect_true(all(nzchar(a$hint[-1L])), label = fn)
  }
  s <- tfl_ard_args("cards::sort_ard_hierarchical")
  expect_identical(s$choices[s$arg == "sort"], "descending | alphanumeric")
})

test_that("a custom row's cards / cardx calls are judged as args and post are", {
  skip_if_not_installed("cards")
  skip_if_not_installed("cardx")
  custom <- function(code) list(method = "custom", population_id = "SAF",
                                code = code)
  # a name the function does not have
  expect_warning(exact_spec(custom(
    "cards::ard_tabulate(data, by = TRT01A, variables = SEX, denominatr = population)")),
    "T / A: `code` ard_tabulate\\(\\) has no argument `denominatr`")
  # a value that does not fit, inside a pipe and a stack
  expect_warning(exact_spec(custom(paste(
    "data |> cardx::ard_categorical_ci(by = TRT01A, variables = SEX,",
    "method = \"wilson_cc\")"))),
    "ard_categorical_ci\\(method = \\) is one of \"waldcc\"")
  expect_warning(exact_spec(custom(paste(
    "cards::ard_stack(data, .by = TRT01A,",
    "cards::ard_summary(variables = AGE, fmt_fun = 1L))"))),
    "ard_summary\\(fmt_fun = \\) is a list")
  # several lines, an assignment, a post helper
  expect_warning(exact_spec(custom(paste(
    "x <- cards::ard_hierarchical(data, by = TRT01A, variables = c(AESOC, AEDECOD))",
    "cards::sort_ard_hierarchical(x, sort = \"frequency\")", sep = "\n"))),
    "sort_ard_hierarchical\\(sort = \\) is \"descending\"")
  # what fits, and what is not cards' or cardx's, passes
  expect_no_warning(exact_spec(custom(paste(
    "data |> dplyr::filter(AGE > 18) |>",
    "  cards::ard_tabulate(by = TRT01A, variables = SEX, denominator = population) |>",
    "  cards::update_ard_fmt_fun(stat_names = \"p\", fmt_fun = \"xx.x%\")"))))
  expect_no_warning(exact_spec(custom("my_ard(data, denominatr = 1)")))
  # the calls found: outermost first, those in their arguments too
  ex <- parse(text = "cards::ard_stack(data, cards::ard_summary(variables = AGE)) |> f()")
  calls <- .ard_code_calls(ex)
  expect_identical(vapply(calls, function(e) deparse(e[[1L]]), ""),
                   c("cards::ard_stack", "cards::ard_summary"))
})

test_that("a custom row's calls by the plain name of a cards / cardx function are judged too", {
  skip_if_not_installed("cards")
  skip_if_not_installed("cardx")
  custom <- function(code) list(method = "custom", population_id = "SAF",
                                code = code)
  # after library(cards): ard_tabulate() is cards::ard_tabulate()
  expect_warning(exact_spec(custom(paste(
    "library(cards)",
    "ard_tabulate(data, by = TRT01A, variables = SEX, denominatr = population)",
    sep = "\n"))),
    "T / A: `code` ard_tabulate\\(\\) has no argument `denominatr`")
  # cardx's, in a pipe
  expect_warning(exact_spec(custom(paste(
    "data |> ard_categorical_ci(by = TRT01A, variables = SEX,",
    "method = \"wilson_cc\")"))),
    "ard_categorical_ci\\(method = \\) is one of \"waldcc\"")
  # a name the code binds is its own, not cards'
  expect_no_warning(exact_spec(custom(paste(
    "ard_tabulate <- function(data, ...) cards::ard_tabulate(data, ...)",
    "ard_tabulate(data, by = TRT01A, variables = SEX, denominatr = 1)",
    sep = "\n"))))
  expect_no_warning(exact_spec(custom(paste(
    "f <- function(ard_summary) ard_summary(data, mean = 1)",
    "f(function(...) NULL)", sep = "\n"))))
  # what fits passes, a re-exported selector is not judged as cards'
  expect_no_warning(exact_spec(custom(paste(
    "ard_tabulate(data, by = TRT01A, variables = everything(),",
    "denominator = population)"))))
  ex <- parse(text = "x <- ard_summary(data, variables = AGE)\nmean(x$stat)")
  calls <- .ard_code_calls(ex)
  expect_identical(vapply(calls, function(e) deparse(e[[1L]]), ""),
                   "cards::ard_summary")
  expect_identical(.code_bound_names(parse(text = paste(
    "a <- 1; 2 -> b; assign(\"cc\", 3)", "for (i in 1:2) NULL",
    "g <- function(x, y = 1) x", sep = "\n"))),
    c("a", "b", "cc", "i", "g", "x", "y"))
  ex <- .ard_exports()
  expect_identical(ex[["ard_tabulate"]], "cards")
  expect_identical(ex[["ard_stats_t_test"]], "cardx")
  expect_false("everything" %in% names(ex))
})

test_that("a call that makes the value is the program's for every shape", {
  skip_if_not_installed("cards")
  skip_if_not_installed("cardx")
  p <- function(arg, code, kind, fn = "")
    .arg_value_problem(arg, str2lang(code), kind, "", fn)
  expect_null(p("fmt_fun", "stats::setNames(list(2L), \"mean\")", "code"))
  expect_null(p("stat_label", "mk()", "code"))
  expect_null(p("method.args", "utils::modifyList(base, list(var.equal = TRUE))", "code"))
  expect_null(p("stats_to_remove", "setdiff(a, b)", "code"))
  expect_null(p("tidy_fun", "purrr::partial(f, conf.level = 0.9)", "code"))
  expect_null(p("sort", "make_sort()", "code"))
  # a value written as it is still has to fit
  expect_match(p("fmt_fun", "\"a\"", "code"), "a list \\(list\\(mean = 1L\\)\\)")
  expect_match(p("stats_to_remove", "list(\"a\")", "code"), "names in quotes")
  expect_match(p("method.args", "~ x", "code"), "a list: list")
  sm <- function(args) list(method = "continuous", population_id = "SAF",
                            variables = "AGE", args = args)
  expect_no_warning(exact_spec(sm(
    "fmt_fun = stats::setNames(list(2L), \"mean\")")))
  expect_warning(exact_spec(sm("fmt_fun = \"a\"")),
                 "ard_summary\\(fmt_fun = \\) is a list")
})

test_that("a name R matches by its beginning is the argument's", {
  skip_if_not_installed("cards")
  skip_if_not_installed("cardx")
  expect_identical(.args_not_matched(c("denom", "denominatr", "by"),
                                     c("data", "variables", "by", "denominator", "...")),
                   "denominatr")
  # after the `...` only the whole name; two arguments begin alike: R stops
  expect_identical(.args_not_matched(c("na", "n"), c("x", "n.a", "n.b", "...", "na.rm")),
                   c("na", "n"))
  expect_identical(.args_not_matched("na.rm", c("x", "...", "na.rm")), character())
  tab <- function(args) list(method = "categorical", population_id = "SAF",
                             by = "TRT01A", variables = "SEX", args = args)
  expect_no_warning(exact_spec(tab("denom = \"cell\"")))
  expect_warning(exact_spec(tab("denomx = \"cell\"")),
                 "ard_tabulate\\(\\) has no argument `denomx`")
  # in a post step and a custom row's code too
  hier <- function(post) list(method = "hierarchical", population_id = "SAF",
                              dataset = "ADSL", by = "TRT01A",
                              variables = "SEX | AGEGR1", post = post)
  expect_no_warning(exact_spec(hier("cards::filter_ard_hierarchical(filt = n > 1)")))
  expect_warning(exact_spec(hier("cards::filter_ard_hierarchical(filtr = n > 1)")),
                 "no argument `filtr`")
  expect_no_warning(exact_spec(list(method = "custom", population_id = "SAF",
    code = "cards::ard_tabulate(data, by = TRT01A, variables = SEX, denom = \"cell\")")))
})

test_that("a post step by the plain name of a cards / cardx function is judged", {
  skip_if_not_installed("cards")
  skip_if_not_installed("cardx")
  cont <- function(post) list(method = "continuous", population_id = "SAF",
                              by = "TRT01A", variables = "AGE",
                              statistics = "N | mean | sd", post = post)
  expect_warning(exact_spec(cont("add_calculated_row(nope = 1)")),
                 "`post` add_calculated_row\\(\\) has no argument `nope`")
  expect_no_warning(exact_spec(cont(
    "add_calculated_row(expr = sd / sqrt(N), stat_name = \"se\")")))
  expect_warning(exact_spec(cont(
    "cards::add_calculated_row(nope = 1)")), "no argument `nope`")
  # a name cards and cardx do not export is the study's own: not judged
  expect_no_warning(exact_spec(cont("my_step(nope = 1)")))
})

test_that("SR1241: conf.level of an analysis is its computed limits' level", {
  skip_if_not_installed("cards")
  an <- function(stats, args) list(method = "continuous", population_id = "SAF", by = "TRT01A", variables = "AGE",
                                   statistics = stats, args = args)
  expect_no_warning(exact_spec(an("mean | mean_lcl | mean_ucl", "conf.level = 0.9")))
  expect_warning(exact_spec(an("mean | mean_lcl", "conf.level = 90")), "T / A: conf.level is between 0 and 1")
  # no statistic takes it: cards' own function has none
  expect_warning(exact_spec(an("mean | sd", "conf.level = 0.9")), "conf.level")
  code <- function(stats, args) {
    x <- tfl_ard_program(exact_spec(an(stats, args)), "T")
    # (without the definition's fingerprint)
    gsub("\\s+", " ", paste(x[!grepl("definition = ", x)], collapse = "\n"))
  }
  x <- code("N | mean | se | mean_lcl | mean_ucl", "conf.level = 0.9")
  expect_match(x, "tfl_stats[\"se\"]", fixed = TRUE)
  expect_match(gsub("purrr::", "", x), "map( tfl_stats[c(\"mean_lcl\", \"mean_ucl\")], partial, conf.level = 0.9 )",
               fixed = TRUE)
  # the functions' own level: as without it
  expect_identical(code("mean | mean_lcl", "conf.level = 0.95"), code("mean | mean_lcl", NA_character_))
  # every limit of the catalog takes a level, and gives the t interval's
  st <- tfl_ard_statistics("continuous")
  lim <- st[st$statistic %in% c("mean_lcl", "mean_ucl", "geo_lcl", "geo_ucl"), ]
  expect_setequal(.level_stats(), lim$statistic)
  v <- c(3, 5, 9, 4)
  got <- stats::setNames(lapply(lim$fun, function(f) eval(str2lang(f))(v, conf.level = 0.8)), lim$statistic)
  expect_equal(c(got$mean_lcl, got$mean_ucl), as.numeric(stats::t.test(v, conf.level = 0.8)$conf.int))
  expect_equal(c(got$geo_lcl, got$geo_ucl), exp(as.numeric(stats::t.test(log(v), conf.level = 0.8)$conf.int)))
})

test_that("the data rows of a definition checked again are not worked out again; another sheet's are", {
  x <- list(analysis_data = data.frame(output_id = "T", data_id = c("b", "a"), from = c("a", "ADSL"),
                                       where = c("(none)", " AGE > 1 ")))
  n <- 0L
  real <- .adata_order_made
  local_mocked_bindings(.adata_order_made = function(ad) {
    n <<- n + 1L
    real(ad)
  })
  ids <- function(x) .adata_sheet(list(analysis_data = .none_left_out(x$analysis_data)))
  one <- ids(x)
  expect_identical(one$data_id, c("a", "b"))
  expect_true(is.na(one$where[2L]))
  expect_equal(.adata_sheet(list(analysis_data = one)), one, ignore_attr = "row.names")
  k <- n
  expect_identical(ids(x), one)
  expect_equal(.adata_sheet(list(analysis_data = one)), one, ignore_attr = "row.names")
  expect_identical(n, k)
  x$analysis_data$data_id[2L] <- "c"
  expect_identical(ids(x)$data_id, c("b", "c"))
  expect_gt(n, k)
})

test_that("a definition's check reads a function's arguments once, whatever the number of its analyses", {
  skip_if_not_installed("cards")
  an <- function(id, digits) list(output_id = "T", analysis_id = id, method = "continuous", args = digits)
  a <- do.call(rbind, lapply(1:5, function(i) as.data.frame(an(paste0("A", i), "stat_label = 1"))))
  a$statistics <- NA_character_
  read <- character()
  real <- tfl_ard_args
  local_mocked_bindings(tfl_ard_args = function(call) {
    read <<- c(read, call)
    real(call)
  })
  # (the problem said for each analysis)
  p <- .ard_args_unknown(list(analyses = a))
  expect_length(read, 1L)
  one <- .ard_args_unknown(list(analyses = a[1L, ]))
  expect_length(p, 5L * length(one))
  expect_length(read, 2L)
})
