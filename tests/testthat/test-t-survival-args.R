# t_survival's arguments and their defaults (SR1416, SR1429).

test_that("SR1416, SR1429, SR1489: t_survival has the arguments of the summary table, with the defaults", {
  a <- tfl_arg_defs(template = "tflspec_v1/t_survival")
  expect_true(all(c("from", "subject_from", "param", "by", "population", "time_unit", "where",
                    "subject_where", "time", "censor", "conf_level", "conf_type", "ref_group",
                    "compare", "ties", "strata", "stats", "times", "param_label", "labels",
                    "formats", "count_cell", "col_header", "max_rows") %in% a$name))
  def <- function(x) a$default[[which(a$name == x)]]
  flat <- function(x) gsub("[^a-z]", "", tolower(paste(unlist(x), collapse = "")))
  expect_identical(flat(def("stats")), "eventscensoredmedianratehr")
  expect_identical(flat(def("param_label")), "timetoevent")
  expect_identical(flat(def("ties")), "efron")
  expect_true(a$tier[a$name == "population"] == "required")
})
