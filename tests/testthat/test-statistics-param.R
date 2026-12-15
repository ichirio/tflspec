# tflspec_summary's `statistics` param: the continuous analysis computes the
# statistics its cells name, then those `statistics` adds -- no fixed list.
# A name the catalog has not got stops, saying how to add one: a row in the
# standard's ard_statistics.yml (tfl_read_ard_statistics()).

sp_report <- function(id, analysis = list(), content = list()) {
  tpl <- c(list(name = "tflspec_v1/tflspec_summary", population = "SAF"),
           utils::modifyList(list(by = "TRT01A", continuous = "AGE", categorical = "SEX"),
                             analysis), content)
  list(id = id, kind = "table", label = "Summary", template = tpl)
}

sp_cont <- function(out) {
  a <- out$ard$analyses
  a[[match("AGE", vapply(a, function(r) r$id %||% "", ""))]]
}

test_that("tflspec_summary: the ARD has the statistics the cells name, then `statistics`", {
  st <- list(settings = list(output_path = "output/tfl"))
  # the default cells: the six, in the cells' order
  b <- tfl_template_resolve(sp_report("T-1"), study = st)
  expect_identical(sp_cont(b)$statistics, c("N", "mean", "sd", "median", "min", "max"))
  expect_null(attr(b, "args")$statistics)
  # Q1 / Q3 in the cells: p25 and p75 in the ARD
  q <- sp_report("T-2", content = list(cells = list(n = "{N}", Median = "{median}",
                                                    `Q1, Q3` = "{p25:.1f}, {p75:.1f}")))
  expect_identical(sp_cont(tfl_template_resolve(q, study = st))$statistics,
                   c("N", "median", "p25", "p75"))
  # only n and mean: only those, then what `statistics` adds (once each)
  nm <- sp_report("T-3", analysis = list(statistics = c("p5", "mean", "p95")),
                  content = list(cells = list(n = "{N}", Mean = "{mean}")))
  expect_identical(sp_cont(tfl_template_resolve(nm, study = st))$statistics,
                   c("N", "mean", "p5", "p95"))
  # the param: a pick of the statistics, as an analysis's statistics
  d <- tfl_arg_defs(template = "tflspec_v1/tflspec_summary")
  p <- d[d$name == "statistics", ]
  expect_identical(p$type, "list<string>")
  expect_identical(unlist(p$choices), "stats")
  expect_true(p$ordered)
})

test_that("derive: tokens gives the cells' statistics, unique the elements once each", {
  env <- list(cells = list(a = "{N}", b = "{mean:.1f} ({sd:.2f})", c = "{{x}} {mean}"),
              more = c("sd", "p5"), none = NULL)
  one <- function(d) tflspec:::.tr_derive_one(d, env, "derive: x")
  expect_identical(one(list(tokens = "{cells}")), c("N", "mean", "sd"))
  expect_null(one(list(tokens = "{none}")))
  expect_identical(one(list(unique = c("{more}", "{more}", "{none}"))), c("sd", "p5"))
  expect_null(one(list(unique = "{none}")))
})

# an ARD definition of one continuous analysis asking for `statistics`
sp_min_spec <- function(statistics) {
  x <- tfl_ard_spec_template()
  x$datasets <- data.frame(dataset = "ADSL", path = "adsl.rds")
  x$populations <- data.frame(population_id = "SAF", dataset = "ADSL", where = "SAFFL == \"Y\"")
  x$analyses <- data.frame(output_id = "T1", analysis_id = "AGE", method = "continuous",
                           population_id = "SAF", by = "TRT01A", variables = "AGE",
                           statistics = statistics)
  x
}

test_that("a name not in the catalog stops, naming the catalog and how to add one", {
  x <- sp_min_spec("N|gmean_pos")
  expect_error(tfl_ard_spec(x), paste0(
    "no continuous statistic gmean_pos \\(see tfl_ard_statistics\\(\\); to add one, ",
    "add a row to the standard's ard_statistics.yml, tfl_read_ard_statistics\\(\\)\\)"))
  # a catalog with the row has it
  own <- rbind(tfl_ard_statistics(), data.frame(
    statistic = "gmean_pos", kind = "continuous", group = "study",
    label = "Geometric mean (values > 0)", fmt = "xx.xx",
    fun = "function(x) exp(mean(log(x[x > 0])))", note = NA_character_,
    min_n = NA_character_))
  expect_s3_class(tfl_ard_spec(x, statistics = own), "tfl_ard_spec")
})

test_that("a study's ard_statistics.yml row is computed for a summary asking for it", {
  skip_on_cran()
  skip_if_not_installed("haven")
  skip_if_not_installed("cards")
  d <- withr::local_tempdir()
  dir.create(file.path(d, "adam"))
  haven::write_xpt(tflspec:::.ai_chr(tflspec::adsl), file.path(d, "adam", "adsl.xpt"))
  .test_study_init(d, adam = "adam", study_id = "STAT-1")
  copy_series_templates(d, series = "tflspec_v1")
  set_series_cards(d, c("  - plan_cells: {categorical: \"{n} ({p})\"}"))
  set_series_page(d, list())
  # the study's copy of the standard's catalog, with a row of its own
  cat <- tfl_ard_statistics()
  cat <- rbind(cat, cat[nrow(cat), ])
  cat[nrow(cat), c("statistic", "kind", "group", "label", "fmt", "fun", "note")] <- list(
    "gmean_pos", "continuous", "study", "Geometric mean (values > 0)", "xx.xx",
    "function(x) exp(mean(log(x[x > 0])))", NA_character_)
  f <- file.path(d, "ard_statistics.yml")
  tfl_write_ard_statistics(cat, f)
  o <- tfl_output("T-9", "table", template = list(
    name = "tflspec_v1/tflspec_summary", population = "SAF", by = "TRT01A", continuous = "AGE",
    categorical = "SEX", statistics = "gmean_pos",
    cells = list(n = "{N}", Mean = "{mean}", `Q1, Q3` = "{p25}, {p75}")))
  tfl_write_output(o, file.path(d, "spec", "outputs", "T-9.yml"))
  st <- tfl_read_study_spec(d)
  # (the study's copy of the catalog, given as its part file: the study's ARD
  # definition is checked against it too, and the program computes the row)
  ard <- as.data.frame(suppressMessages(tfl_build_ard(st, dir = d, output_id = "T-9", save = FALSE,
                                                      statistics = f)))
  age <- ard[ard$analysis_id == "AGE", ]
  # the cells' statistics only, then the study's own one
  expect_setequal(unique(age$stat_name), c("N", "mean", "p25", "p75", "gmean_pos"))
  a <- tflspec::adsl
  a <- a[a$SAFFL %in% "Y", ]
  want <- tapply(a$AGE, as.character(a$TRT01A), function(x) exp(mean(log(x[x > 0]))))
  g <- age[age$stat_name == "gmean_pos" & !is.na(age$group1), ]
  arm <- vapply(g$group1_level, function(e) as.character(unlist(e))[1L], "")
  expect_equal(stats::setNames(vapply(g$stat, function(e) as.numeric(unlist(e)), 0), arm)[names(want)],
               c(want))
  # without the row: the name is unknown, and the message says how to add it
  expect_error(suppressMessages(tfl_build_ard(st, dir = d, output_id = "T-9", save = FALSE)),
               "no continuous statistic gmean_pos.*ard_statistics.yml")
})
