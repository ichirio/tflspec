# A list of fixed words (list<enum[...]>) with a word that is none of them:
# the check's message names the word (tflplanner#1415)

test_that("a wrong word in a list of fixed words is named, with the words there are", {
  p <- tfl_schema_check(tfl_item("tfl_km_summary", list(stats = c("n", "mean", "median"))))
  expect_identical(p$level, "error")
  expect_identical(p$arg, "stats")
  expect_identical(p$message, "has \"mean\"; it takes one of n, events, median, median_ci, hr, hr_ci, pvalue")
  # two wrong ones, and a sequence as the YAML reader gives it
  p <- tfl_schema_check(tfl_item("tfl_km_summary", list(stats = list("mean", "n", "sd"))))
  expect_match(p$message, "^has \"mean\", \"sd\"; it takes one of n, ")
  # the words there are, in any order: no problem
  expect_identical(nrow(tfl_schema_check(tfl_item("tfl_km_summary", list(stats = c("hr", "n"))))), 0L)
})

test_that("any list of fixed words, alone or beside another type; other wrong values keep their message", {
  ty <- .schema_type("list<enum[a|b]>")
  expect_identical(.schema_fits(c("a", "x"), ty), "has \"x\"; it takes one of a, b")
  expect_identical(.schema_fits("x", .schema_type("list<enum[a|b]>|r")), "has \"x\"; it takes one of a, b")
  expect_identical(.schema_fits(c(a = "x"), ty), "is character x; it takes list<one of a, b>")
  expect_identical(.schema_fits(list("a", 1), ty), "is a sequence; it takes list<one of a, b>")
  either <- .schema_type("enum[a|b|all]|list<enum[a|b]>")
  expect_identical(.schema_fits(c("a", "x"), either), "has \"x\"; it takes one of a, b")
  expect_identical(.schema_fits("x", either), "is character x; it takes one of a, b, all or list<one of a, b>")
  # one of the words, no list: as before
  expect_identical(.schema_fits("x", .schema_type("enum[a|b]")), "is character x; it takes one of a, b")
})

test_that("a template's list of fixed words: the check names the argument and the word, as for one word; the report still resolves", {
  d <- withr::local_tempdir()
  file.copy(list.files(system.file("extdata", "spec-yaml", package = "tflspec"), full.names = TRUE), d, recursive = TRUE)
  unlink(file.path(d, "outputs", "*"))
  put <- function(id, ...) writeLines(c(paste("id:", id), "kind: figure", "label: KM curves", "template:", "  name: tflspec_v1/f_km",
                                        "  population: SAF", "  param: OS", "  by: TRT01P", ...),
                                      file.path(d, "outputs", paste0(id, ".yml")))
  put("F-1", "  summary_stats: [n, mean, median]")
  put("F-2", "  risktable_stats: [n.risk, atrisk]")
  put("F-3", "  summary_stats: [median, n]", "  risktable_stats: [cum.event, n.risk]")
  p <- tfl_check_spec(d, output_id = c("F-1", "F-2", "F-3"), adam = FALSE)
  p <- p[p$level %in% "error" & grepl("is one of|has \"", p$message), , drop = FALSE]
  expect_identical(p$output_id, c("F-1", "F-2"))
  expect_identical(p$item, c("template(summary_stats)", "template(risktable_stats)"))
  expect_match(p$message[1L], "f_km's summary_stats is one of n, events, median, median_ci, hr, hr_ci, pvalue; the report gives \"mean\".", fixed = TRUE)
  expect_match(p$message[2L], "f_km's risktable_stats is one of n.risk, cum.event, cum.censor, n.event, n.censor; the report gives \"atrisk\".", fixed = TRUE)
  # (one word outside its words: the same sentence)
  put("F-4", "  y_type: nonsense")
  one <- tfl_check_spec(d, output_id = "F-4", adam = FALSE)
  one <- one$message[one$level %in% "error"]
  expect_identical(one, "tfl_template_resolve(): tflspec_v1/f_km's y_type is one of survival, risk; the report gives \"nonsense\".")
  expect_identical(p$message[1L], sub("y_type is one of survival, risk; the report gives \"nonsense\"",
                                      "summary_stats is one of n, events, median, median_ci, hr, hr_ci, pvalue; the report gives \"mean\"", one, fixed = TRUE))
  st <- tfl_read_study_spec(d)
  expect_no_error(suppressMessages(tfl_resolve_output(tfl_read_output(file.path(d, "outputs", "F-1.yml")), st)))
})
