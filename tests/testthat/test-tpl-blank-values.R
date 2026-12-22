# Blank text values (an .xpt holds "" for a missing value), subjects with no
# record, a missing event day and a stub folded first: the templates on
# invented data (the package's datasets, with the cases put in)

bv_skip <- function() {
  skip_on_cran()
  skip_if_not_installed("cards")
  skip_if_not_installed("cardx")
  skip_if_not_installed("haven")
  skip_if_not_installed("rtfreporter")
}

# a study of these datasets (a list of name = data frame)
bv_study <- function(root, data) {
  d <- file.path(root, "study")
  dir.create(file.path(d, "adam"), recursive = TRUE)
  for (n in names(data)) {
    haven::write_xpt(tflspec:::.ai_chr(data[[n]]), file.path(d, "adam", paste0(n, ".xpt")))
  }
  suppressMessages(.test_study_init(d, adam = "adam", study_id = "BV-1"))
  copy_init_series(d)
  d
}

bv_put <- function(d, id, name, args, population = "SAF") {
  tfl_write_output(tfl_set_report_set(tfl_output(id, "table", label = id,
                              template = c(list(name = name), args)), population),
                   file.path(d, "spec", "outputs", paste0(id, ".yml")))
}

# the output's ARD as a data frame, its list columns as text
bv_ard <- function(d, id) {
  a <- suppressMessages(tfl_build_ard(tfl_read_study_spec(d), output_id = id, dir = d, save = FALSE))
  a <- as.data.frame(a)
  for (v in intersect(c("group1_level", "variable_level", "stat"), names(a))) {
    a[[v]] <- vapply(a[[v]], function(x) if (length(x)) as.character(x[[1L]]) else NA_character_, "")
  }
  a[, intersect(c("analysis_id", "group1", "group1_level", "variable", "variable_level", "stat_name",
                  "stat"), names(a))]
}

# one statistic of a variable's level in an arm (group1 = the arm)
bv_stat <- function(a, variable, level, arm, stat, analysis = NULL) {
  k <- a$variable == variable & a$variable_level %in% level & a$group1_level %in% arm &
    a$stat_name == stat
  if (!is.null(analysis)) k <- k & a$analysis_id == analysis
  as.numeric(a$stat[k])
}

test_that(".tpl_stub_first(): only the keys the study's stub folds first are renamed", {
  item <- tfl_item
  items <- list(item("table_plan", list(cols = "ARM", rows = list(group = "variable", sub = "SUB"))),
                item("plan_row_group", list(mode = "value", collapse = list("group", "sub"))),
                item("plan_col_header", list(header = list(
                  list(line = "2", cols = "group", text = "x"),
                  list(line = "2", cols = ".values", span = "each", text = "{col}")))))
  stub <- list(item("plan_stub", list(name = "row_label", before = TRUE)))
  r <- .tpl_stub_first(items, stub)
  expect_identical(unlist(r[[2L]]$args$collapse), "row_label")
  expect_identical(r[[3L]]$args$header[[1L]]$cols, "row_label")
  expect_identical(r[[3L]]$args$header[[2L]]$cols, ".values")
  # folded last (the default), or no stub: as it was
  expect_identical(.tpl_stub_first(items, list(item("plan_stub", list(name = "row_label")))), items)
  expect_identical(.tpl_stub_first(items, list()), items)
  # the template's own vars say which keys fold
  own <- c(items, list(item("plan_stub", list(vars = "group", name = "row_label"))))
  r2 <- .tpl_stub_first(own, stub)
  expect_identical(unlist(r2[[2L]]$args$collapse), c("row_label", "sub"))
})
