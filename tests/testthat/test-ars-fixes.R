# The ARS review fixes: what tfl_ars() leaves out of an analysis (its records,
# its groups, the item columns that change what is counted), how a condition's
# values are read back, numbers to 15 digits, define's value-level conditions,
# adam_meta codes the YAML reads as numbers, and a write that keeps the old
# file when it fails (SR0660, SR0661, SR0664, SR0667).

fx_df <- function(...) {
  rows <- list(...)
  cols <- unique(unlist(lapply(rows, names)))
  as.data.frame(lapply(stats::setNames(cols, cols), function(cn)
    vapply(rows, function(r) as.character(r[[cn]] %||% NA), "")),
    stringsAsFactors = FALSE)
}

# a spec of ADSL and ADAE; `...` add sheets (records, groups)
fx_spec <- function(analyses, ...) {
  s <- c(list(
    study = fx_df(list(key = "id", value = "USUBJID"),
                  list(key = "study_id", value = "PILOT01")),
    datasets = fx_df(list(dataset = "ADSL", path = "adsl.rds"),
                     list(dataset = "ADAE", path = "adae.rds")),
    populations = fx_df(list(population_id = "SAF", dataset = "ADSL",
                             where = "SAFFL == \"Y\"")),
    analyses = analyses), list(...))
  if (!"purpose" %in% names(s$analyses)) {
    s$analyses$purpose <- "SECONDARY OUTCOME MEASURE"
  }
  tfl_ard_spec(s)
}

fx_an <- function(ars, id) {
  Filter(function(a) identical(a$id, id), ars$analyses)[[1L]]
}

fx_unmapped <- function(ars, item = NULL) {
  u <- tfl_ars_unmapped(ars)
  if (is.null(item)) u else u[u$item %in% item, , drop = FALSE]
}

# ---- 1. records and groups reach the ARS ------------------------------------

test_that("an analysis's records are its dataset and data subset in the ARS", {
  sp <- fx_spec(
    fx_df(list(output_id = "T-1", analysis_id = "SAE", method = "subjects",
               population_id = "SAF", records = "SAE", by = "TRT01A")),
    records = fx_df(list(record_id = "SAE", dataset = "ADAE",
                         where = "AESER == \"Y\" & AEREL %in% c(\"RELATED\", \"POSSIBLY\")")))
  ars <- tfl_ars(sp)
  a <- fx_an(ars, "An_T-1_SAE")
  expect_identical(a$dataset, "ADAE")
  expect_false(is.null(a$dataSubsetId))
  ds <- Filter(function(s) identical(s$id, a$dataSubsetId), ars$dataSubsets)[[1L]]
  expect_identical(.ars_r_cond(ds),
                   "AESER == \"Y\" & AEREL %in% c(\"RELATED\", \"POSSIBLY\")")
  expect_identical(ds$compoundExpression$whereClauses[[1L]]$condition$dataset, "ADAE")
  # and the analysis's own condition with it, the records' first
  sp$analyses$where <- "AESEV == \"SEVERE\""
  ars <- tfl_ars(sp)
  ds <- Filter(function(s) identical(s$id, fx_an(ars, "An_T-1_SAE")$dataSubsetId),
               ars$dataSubsets)[[1L]]
  expect_identical(.ars_r_cond(ds), paste0(
    "AESER == \"Y\" & AEREL %in% c(\"RELATED\", \"POSSIBLY\") & AESEV == \"SEVERE\""))
})

test_that("records with a condition the ARS cannot write say the selection is missing", {
  sp <- fx_spec(
    fx_df(list(output_id = "T-1", analysis_id = "SAE", method = "subjects",
               population_id = "SAF", records = "SAE", by = "TRT01A")),
    records = fx_df(list(record_id = "SAE", dataset = "ADAE",
                         where = "grepl(\"PAIN\", AETERM)")))
  ars <- tfl_ars(sp)
  u <- fx_unmapped(ars, "analyses$where")
  expect_identical(nrow(u), 1L)
  expect_identical(u$where, "T-1 / SAE")
  expect_match(u$reason, "grepl(\"PAIN\", AETERM)", fixed = TRUE)
  expect_match(u$reason, "no ARS WhereClause", fixed = TRUE)
})

fx_groups_spec <- function(where = c("AGE < 65", "AGE >= 65")) {
  fx_spec(
    fx_df(list(output_id = "T-2", analysis_id = "AGEG", method = "categorical",
               population_id = "SAF", groups = "AGEG", by = "TRT01A",
               variables = "SEX")),
    groups = fx_df(list(group_id = "AGEG", label = "Age group", level = "Under 65", where = where[1L]),
                   list(group_id = "AGEG", label = "Age group", level = "65 or over", where = where[2L])))
}

test_that("an analysis's groups are a grouping with a condition a group", {
  ars <- tfl_ars(fx_groups_spec())
  a <- fx_an(ars, "An_T-2_AGEG")
  gid <- vapply(a$orderedGroupings, `[[`, "", "groupingId")
  expect_true("AG_ADSL_AGEG" %in% gid)
  g <- Filter(function(z) identical(z$id, "AG_ADSL_AGEG"), ars$analysisGroupings)[[1L]]
  expect_false(g$dataDriven)
  expect_identical(g$name, "Age group")
  expect_null(g$groupingVariable)
  expect_identical(vapply(g$groups, `[[`, "", "name"), c("Under 65", "65 or over"))
  expect_identical(vapply(g$groups, function(z) .ars_r_cond(z), ""),
                   c("AGE < 65", "AGE >= 65"))
  expect_identical(g$groups[[2L]]$condition$dataset, "ADSL")
  expect_identical(nrow(fx_unmapped(ars, "groups")), 0L)
  skip_if_not_installed("jsonvalidate")
  expect_identical(nrow(tfl_check_ars(ars)), 0L)
})

test_that("groups with a level the ARS cannot write are left out and said", {
  ars <- tfl_ars(fx_groups_spec(c("AGE < 65", "is.na(AGE)")))
  a <- fx_an(ars, "An_T-2_AGEG")
  expect_false(any(grepl("AGEG", vapply(a$orderedGroupings, `[[`, "", "groupingId"))))
  u <- fx_unmapped(ars, "groups")
  expect_identical(nrow(u), 1L)
  expect_identical(u$where, "T-2 / AGEG")
  expect_match(u$reason, "is.na(AGE)", fixed = TRUE)
  expect_match(u$reason, "grouped by it in the program, not in the ARS", fixed = TRUE)
})

test_that("a grouping by conditions comes back as the groups sheet", {
  ars <- tfl_ars(fx_groups_spec())
  f <- withr::local_tempfile(fileext = ".json")
  tfl_write_ars_json(ars, f)
  sp <- tfl_ars_to_specs(tfl_read_ars_json(f))
  an <- sp$ard$analyses
  expect_identical(an$groups[an$analysis_id == "AGEG"], "AG_ADSL_AGEG")
  g <- sp$ard$groups
  expect_identical(g$group_id, c("AG_ADSL_AGEG", "AG_ADSL_AGEG"))
  expect_identical(g$level, c("Under 65", "65 or over"))
  expect_identical(g$where, c("AGE < 65", "AGE >= 65"))
  # by is the arm only
  expect_identical(an$by[an$analysis_id == "AGEG"], "TRT01A")
})

# ---- 1. nothing else is lost without a word ---------------------------------

fx_item_spec <- function(...) {
  fx_spec(fx_df(c(list(output_id = "T-3", analysis_id = "LAB", method = "continuous",
                       population_id = "SAF", by = "TRT01A", variables = "AVAL"),
                  list(...))))
}

test_that("each column of an item that changes what is counted is exported or listed", {
  chk <- function(item, ...) {
    ars <- tfl_ars(fx_item_spec(...))
    u <- fx_unmapped(ars, item)
    expect_identical(nrow(u), 1L, label = item)
    expect_identical(u$where, "T-3 / LAB", label = item)
    u$reason
  }
  expect_match(chk("derive", derive = "AVAL2 = AVAL * 2"), "AVAL2 = AVAL * 2", fixed = TRUE)
  expect_match(chk("levels", levels = "VISIT = c(\"W1\", \"W2\")"), "W1", fixed = TRUE)
  expect_match(chk("missing_row", missing_row = "true"), "missing values", fixed = TRUE)
  expect_match(chk("from", from = ".ard_other"), ".ard_other", fixed = TRUE)
  expect_match(chk("optional", optional = "true"), "any_of", fixed = TRUE)
  expect_match(chk("params", params = "param", where = "PARAMCD == \"{param}\""),
               "PARAMCD == \"{param}\"", fixed = TRUE)
  # a column left blank says nothing
  expect_identical(nrow(fx_unmapped(tfl_ars(fx_item_spec()),
                                    c("derive", "levels", "missing_row", "from",
                                      "optional", "params", "conditions", "ards"))), 0L)
})

test_that("a where that reads the item's params is not a data subset", {
  ars <- tfl_ars(fx_item_spec(params = "param", where = "PARAMCD == \"{param}\""))
  expect_null(fx_an(ars, "An_T-3_LAB")$dataSubsetId)
  expect_null(ars$dataSubsets)
})

test_that("an item's condition rows are listed with what each selects", {
  sp <- fx_item_spec(params = "where")
  sp$conditions <- fx_df(list(output_id = "T-3", analysis_id = "LAB", row = "1",
                              where = "PARAMCD == \"ALT\""),
                         list(output_id = "T-3", analysis_id = "LAB", row = "2",
                              where = "PARAMCD == \"AST\""))
  sp <- tfl_ard_spec(unclass(sp))
  u <- fx_unmapped(tfl_ars(sp), "params")
  expect_identical(nrow(u), 1L)
  expect_match(u$reason, "2 rows", fixed = TRUE)
  expect_match(u$reason, "PARAMCD == \"ALT\"", fixed = TRUE)
  expect_match(u$reason, "PARAMCD == \"AST\"", fixed = TRUE)
})

test_that("a data row's subjects_by is listed", {
  sp <- fx_spec(fx_df(list(output_id = "T-4", analysis_id = "AE", method = "subjects",
                           by = "TRT01A", data = "adae_sub")),
                analysis_data = fx_df(
                  list(output_id = "T-4", data_id = "adsl_sub", from = "ADSL", population_id = "SAF"),
                  list(output_id = "T-4", data_id = "adae_sub", from = "ADAE",
                       subjects_in = "adsl_sub", subjects_by = "USUBJID | SITEID")))
  u <- fx_unmapped(tfl_ars(sp), "analysis_data$subjects_by")
  expect_identical(nrow(u), 1L)
  expect_match(u$reason, "USUBJID | SITEID", fixed = TRUE)
})

# ---- 2. a text code that looks like a number keeps its quotes ---------------

test_that("a WhereClause value is a number only when R writes that number", {
  v <- function(x, ordering = FALSE) .r_value_text(x, ordering)
  expect_identical(v(c("001", "1", "1.0", "65", "0.5", "-1", "1e3", "+5", "Inf", "NaN", "0x1A", "")),
                   c("\"001\"", "1", "\"1.0\"", "65", "0.5", "-1", "\"1e3\"", "\"+5\"",
                     "\"Inf\"", "\"NaN\"", "\"0x1A\"", "\"\""))
  # at most 15 digits
  expect_identical(v("123456789012345"), "123456789012345")
  expect_identical(v("1234567890123456"), "\"1234567890123456\"")
  # ordering is of numbers: a plain decimal stays one in any form
  expect_identical(v(c("65", "65.0", "010", "A"), ordering = TRUE),
                   c("65", "65.0", "010", "\"A\""))
  # a number the JSON holds as a number is one
  expect_identical(v(list(100000, 0.1)), c("100000", "0.1"))
})

test_that("SITEID == \"001\" survives the ARS and selects the same subjects", {
  d <- data.frame(SITEID = c("001", "002", "1"), AGE = c(9, 65, 70), stringsAsFactors = FALSE)
  for (w in c("SITEID == \"001\"", "SITEID %in% c(\"001\", \"002\")", "SITEID != \"001\"",
              "AGE >= 65", "AGE < 65", "AGE > 9", "AGE <= 9", "AGE == 65", "AGE %in% c(9, 70)",
              "SITEID == 1", "!(SITEID %in% c(\"001\"))")) {
    back <- .ars_r_cond(.ars_where(w, "ADSL"))
    expect_identical(eval(str2lang(back), d), eval(str2lang(w), d), label = w)
  }
  expect_identical(.ars_r_cond(.ars_where("SITEID == \"001\"", "ADSL")), "SITEID == \"001\"")
  # a numeric column against the text form of a number it writes exactly
  n <- data.frame(X = c(1, 2, 10))
  expect_identical(n$X == "1", c(TRUE, FALSE, FALSE))
  # text compared as text is no number comparison: the ordering stays numeric
  expect_true("9" >= "65")
  expect_false(9 >= 65)
  expect_identical(.ars_r_cond(.ars_where("AGE >= 65", "ADSL")), "AGE >= 65")
})

test_that("a read ARS keeps a text code's quotes through the spec", {
  sp <- fx_spec(fx_df(list(output_id = "T-1", analysis_id = "A", method = "continuous",
                           population_id = "SAF", by = "TRT01A", variables = "AGE",
                           where = "SITEID == \"001\" & VER != \"2.10\" & AGE >= 65")))
  sp$populations$where <- "SITEID == \"001\" & VER != \"2.10\""
  f <- withr::local_tempfile(fileext = ".json")
  tfl_write_ars_json(tfl_ars(sp), f)
  back <- tfl_ars_to_specs(tfl_read_ars_json(f))
  expect_identical(back$ard$populations$where, "SITEID == \"001\" & VER != \"2.10\"")
  expect_identical(back$ard$analyses$where, "SITEID == \"001\" & VER != \"2.10\" & AGE >= 65")
})

# ---- 3. numbers in conditions to 15 digits -----------------------------------

test_that("a number in a condition is written to 15 digits, not 7", {
  val <- function(w) unlist(.ars_where(w, "D")$condition$value)
  expect_identical(val("B == 1234567.891"), "1234567.891")
  expect_identical(val("B >= 0.1234567891"), "0.1234567891")
  expect_identical(val("B < 1e-5"), "0.00001")
  expect_identical(val("B == 123456789012345"), "123456789012345")
  expect_identical(val("B == 65"), "65")
  expect_identical(val("B == 0.1"), "0.1")
  # and it reads back the same
  expect_identical(.ars_r_cond(.ars_where("B == 1234567.891", "D")), "B == 1234567.891")
})

# ---- 4. define's value-level conditions --------------------------------------

test_that("a define's RangeCheck value keeps its quotes unless it is a plain number", {
  cc <- .define_condition
  expect_identical(cc("LBTESTCD", "EQ", "010"), "LBTESTCD == \"010\"")
  expect_identical(cc("X", "EQ", "1.0"), "X == \"1.0\"")
  expect_identical(cc("X", "IN", c("Inf", "A")), "X %in% c(\"Inf\", \"A\")")
  expect_identical(cc("X", "EQ", "1e3"), "X == \"1e3\"")
  expect_identical(cc("X", "IN", c("1", "A")), "X %in% c(1, \"A\")")
  expect_identical(cc("AGE", "GE", "65"), "AGE >= 65")
  expect_identical(cc("AGE", "LT", "65.0"), "AGE < 65.0")
  expect_identical(cc("X", "NE", "7"), "X != 7")
  expect_identical(cc("X", "NOTIN", c("001", "2")), "!X %in% c(\"001\", 2)")
})

# ---- 5. adam_meta codes the YAML read as numbers -----------------------------

test_that("an adam_meta code the YAML read as a number is a warning to quote it", {
  y <- yaml::yaml.load(paste0(
    "variables:\n  - {dataset: ADSL, variable: SITEID, codelist: CL.S}\n",
    "codelists:\n  - {codelist: CL.S, value: 001, decode: Site 1}\n",
    "  - {codelist: CL.S, value: '010', decode: Site 10}\n"),
    handlers = .yaml_handlers())
  m <- .adam_meta_read(y)
  expect_identical(m$codelists$value, c("1", "010"))
  p <- attr(m, "problems")
  expect_identical(nrow(p), 1L)
  expect_identical(p$level, "warning")
  expect_identical(p$code, "1")
  expect_match(p$message, "codelists, row 1: value 1 is a number in spec/defaults.yml, not text", fixed = TRUE)
  expect_match(p$message, "Quote it as written (`value: \"1\"`)", fixed = TRUE)
  # all quoted: none
  y$codelists[[1L]]$value <- "001"
  expect_null(attr(.adam_meta_read(y), "problems"))
})

test_that("tfl_check_spec gives the adam_meta warning a row of its own", {
  d <- withr::local_tempdir()
  dir.create(file.path(d, "adam"))
  haven::write_xpt(data.frame(USUBJID = "A", SITEID = "001", stringsAsFactors = FALSE),
                   file.path(d, "adam", "adsl.xpt"))
  .test_study_init(d, adam = "adam", study_id = "FX-1")
  cat("adam_meta:\n  variables:\n    - {dataset: ADSL, variable: SITEID, codelist: CL.S}\n",
      "  codelists:\n    - {codelist: CL.S, value: 001, decode: Site 1}\n",
      file = file.path(d, "spec", "defaults.yml"), append = TRUE, sep = "")
  ck <- tfl_check_spec(d, adam = FALSE)
  row <- ck[ck$part == "study" & ck$item == "adam_meta: codelists", , drop = FALSE]
  expect_identical(nrow(row), 1L)
  expect_identical(row$level, "warning")
  expect_match(row$message, "value 1 is a number", fixed = TRUE)
})

# ---- 6. a failed write leaves the file as it was -----------------------------

test_that("tfl_write_ars_json builds the text first: a failure keeps the old file", {
  ars <- tfl_ars(fx_groups_spec())
  f <- withr::local_tempfile(fileext = ".json")
  tfl_write_ars_json(ars, f)
  old <- readBin(f, "raw", 1e6)
  bad <- ars
  bad$analyses[[1L]]$oops <- new.env()
  expect_error(tfl_write_ars_json(bad, f))
  expect_identical(readBin(f, "raw", 1e6), old)
  # no file made where there was none, and no temporary file left
  g <- file.path(dirname(f), "new.json")
  expect_error(tfl_write_ars_json(bad, g))
  expect_false(file.exists(g))
  expect_identical(list.files(dirname(f), pattern = "[.]tmp$", all.files = TRUE), character())
  # a good write replaces the file
  tfl_write_ars_json(ars, f)
  expect_identical(readBin(f, "raw", 1e6), old)
})

# ---- 7. every shipped template: no condition of its program is lost silently --
#
# The conditions the ARD program of a template's report filters by -- a
# `dplyr::filter()`, a `quote()` of a condition row, a groups' tribble -- are
# each a comparison in the ARS (an analysis set, a data subset, a group) or
# said in the unmapped list, whose reasons give the condition they leave out.

# each template's report: its kind and the arguments it needs (as
# test-generated-fns-defined.R); a template added to the series needs a line
fx_reports <- list(
  t_dm_baseline = list("table", list(continuous = list("AGE"), categorical = list("SEX"))),
  f_forest_hr = list("figure", list(param = "OS", subgroup_vars = list("SEX"), by = "TRT01A", conditions = list(
    list(subgroup = "SEX", subgroup_lvl = "F", where = tfl_r("SEX == \"F\""))))),
  f_km = list("figure", list(population = "ITT", param = "OS", by = "TRT01A")),
  f_km_fn = list("figure", list(population = "ITT", param = "OS", by = "TRT01A")),
  sample_dm_fn = list("table", list(by = list("TRT01A"))),
  sample_dm_rows = list("table", list(by = list("TRT01A"))),
  sample_km_fn = list("figure", list(by = list("TRT01A"), population = "ITT")),
  sample_km_hybrid = list("figure", list(by = list("TRT01A"), population = "ITT")),
  sample_shift_fn = list("table", list(by = list("TRT01A"), conditions = list(
    list(analysis_id = "SH_ALT", param = "ALT"), list(analysis_id = "SH_HGB", param = "HGB")),
    where = tfl_r("PARAMCD %in% c(\"ALT\", \"HGB\") & !ABLFL %in% \"Y\""))),
  f_box = list("figure", list(population = "SAF", from = "ADLB", param = "ALT",
                              by = "TRT01A", value = "AVAL")),
  t_by_visit = list("table", list(population = "SAF", from = "ADLB", param = list("ALT"),
                                  by = list("TRT01A"))),
  t_event = list("table", list(by = list("TRT01A"), events = list(
    list(id = "ANY", label = "Any TEAE")), from = "ADAE")),
  t_hierarchy = list("table", list(from = "ADAE", by = list("TRT01A"),
                                   hierarchy = list("AEBODSYS", "AEDECOD"))),
  l_records = list("listing", list(from = "ADAE", columns = list(
    list(vars = list("USUBJID"), label = "Subject"),
    list(vars = list("AEDECOD"), label = "Preferred term")))),
  t_listing_summary = list("table", list(population = "SAF", from = "ADLB",
                                         by = list("TRT01A"), param_var = "PARAMCD", across = "AVISIT")),
  t_pk_conc = list("table", list(population = "SAF", from = "ADLB",
                                 by = list("TRT01A"), across = "AVISIT")),
  t_shift = list("table", list(by = list("TRT01A"))),
  t_summary = list("table", list(population = "SAF", by = list("TRT01A"), continuous = list("AGE"),
                                 categorical = list("SEX"))),
  f_trend = list("figure", list(population = "SAF", from = "ADLB", param = "ALT",
                                by = "TRT01A", value = "CHG")),
  `t_hierarchy#options` = list("table", list(
    from = "ADAE", by = list("TRT01A"), hierarchy = list("AEBODSYS", "AEDECOD"),
    any_row = FALSE, total = TRUE, min_pct = 5, count_cell = "n")),
  `t_hierarchy#worst` = list("table", list(
    from = "ADAE", by = list("TRT01A"), hierarchy = list("AEBODSYS", "AEDECOD"),
    worst_var = "AESEV", worst_levels = list("MILD", "MODERATE", "SEVERE")))
)

fx_template_names <- function() {
  dir <- system.file("series", "tflspec_v1", "templates", package = "tflspec")
  f <- sub("[.]yml$", "", list.files(dir, "[.]yml$"))
  setdiff(f, tflspec:::.style_def_names("tflspec_v1"))
}

# the conditions of an R expression, one comparison each (`&`, `|`, `!` and
# brackets open), as text without spaces
fx_strip <- function(e) {
  if (!is.call(e)) return(e)
  if (identical(e[[1L]], as.name("("))) return(fx_strip(e[[2L]]))
  as.call(lapply(as.list(e), fx_strip))
}
fx_atoms <- function(e) {
  e <- fx_strip(e)
  f <- if (is.call(e)) as.character(e[[1L]])[1L] else ""
  if (f %in% c("&", "&&", "|", "||")) return(c(fx_atoms(e[[2L]]), fx_atoms(e[[3L]])))
  if (f == "!") return(fx_atoms(e[[2L]]))
  # (x %in% "Y" is x %in% c("Y"))
  if (f == "%in%" && !(is.call(e[[3L]]) && identical(e[[3L]][[1L]], as.name("c")))) {
    e[[3L]] <- call("c", e[[3L]])
  }
  # (a condition is a comparison or a test; a data frame, a join, a column is not)
  if (!is.call(e) || !f %in% c("==", "!=", "<", "<=", ">", ">=", "%in%", "is.na", "grepl",
                               "startsWith", "between", "any", "all")) return(character())
  gsub("[[:space:]]", "", paste(deparse(e), collapse = ""))
}
fx_atoms_of_text <- function(txt) {
  e <- tryCatch(str2lang(txt), error = function(err) NULL)
  if (is.null(e)) character() else fx_atoms(e)
}

# what an ARD program filters by: filter() arguments, quote()d conditions,
# the `where` column of a tribble (a string each)
fx_program_conditions <- function(code) {
  out <- character()
  walk <- function(e) {
    if (!is.call(e)) return(invisible())
    f <- sub("^.*::", "", paste(deparse(e[[1L]]), collapse = ""))
    args <- as.list(e)[-1L]
    if (f == "filter") {
      for (a in args[!nzchar(names(args) %||% rep("", length(args)))]) {
        if (!grepl("^!!", paste(deparse(a), collapse = ""))) out <<- c(out, fx_atoms(a))
      }
    } else if (f == "quote" && length(args) == 1L) {
      out <<- c(out, fx_atoms(args[[1L]]))
    } else if (f == "tribble") {
      cols <- vapply(args, function(a) is.call(a) && identical(a[[1L]], as.name("~")), NA)
      nm <- vapply(args[cols], function(a) as.character(a[[2L]]), "")
      cells <- args[!cols]
      if (length(nm) && "where" %in% nm) {
        at <- seq(match("where", nm), length(cells), by = length(nm))
        for (c in cells[at]) if (is.character(c) && !identical(c, "TRUE")) {
          out <<- c(out, fx_atoms_of_text(c))
        }
      }
    }
    for (a in args) if (!missing(a)) walk(a)
  }
  for (e in parse(text = paste(code, collapse = "\n"), keep.source = FALSE)) walk(e)
  unique(out)
}

# the conditions an ARS has: its analysis sets, data subsets and groups
fx_ars_conditions <- function(ars) {
  w <- c(ars$analysisSets, ars$dataSubsets,
         unlist(lapply(ars$analysisGroupings, `[[`, "groups"), recursive = FALSE))
  unique(unlist(lapply(w, function(z) fx_atoms_of_text(.ars_r_cond(z)))))
}

test_that("each condition of every shipped template's ARD program is in the ARS or said", {
  skip_if_not_installed("haven")
  expect_setequal(sub("#.*$", "", names(fx_reports)), fx_template_names())
  d <- withr::local_tempdir()
  for (x in c("adsl", "adae", "adlb", "adtte", "adrs")) {
    haven::write_xpt(tflspec:::.ai_chr(getExportedValue("tflspec", x)),
                     file.path(d, paste0(x, ".xpt")))
  }
  dd <- file.path(d, "study")
  dir.create(file.path(dd, "adam"), recursive = TRUE)
  file.copy(file.path(d, paste0(c("adsl", "adae", "adlb", "adtte", "adrs"), ".xpt")),
            file.path(dd, "adam"))
  suppressMessages(.test_study_init(dd, adam = "adam", study_id = "FX-1"))
  copy_series_templates(dd, series = "tflspec_v1")
  invisible(suppressMessages(set_series_values(dd, "tflspec_v1", list(population_efficacy = "ITT"))))
  dir.create(file.path(dd, "spec", "outputs"), showWarnings = FALSE)
  one <- function(expr) suppressWarnings(suppressMessages(expr))
  att <- c("cards", "dplyr", "rtfreporter")
  checked <- 0L
  lost <- list()
  for (nm in names(fx_reports)) {
    id <- paste0("X-", gsub("#", "-", nm, fixed = TRUE))
    o <- tfl_output(id, fx_reports[[nm]][[1L]], label = nm, template = list(
      name = paste0("tflspec_v1/", sub("#.*$", "", nm)), args = fx_reports[[nm]][[2L]]))
    f <- file.path(dd, "spec", "outputs", paste0(id, ".yml"))
    tfl_write_output(o, f)
    st <- tfl_read_study_spec(dd)
    sp <- one(tflspec:::.ard_spec_of_study(st, output_id = id))
    prog <- tryCatch(one(tfl_ard_program(sp$spec, id, dir = dd, codelists = sp$codelists,
                                         attached = att)),
                     error = function(e) {
                       if (!grepl("^No analyses for", conditionMessage(e))) stop(e)
                       NULL
                     })
    unlink(f)
    if (is.null(prog)) next
    ars <- one(tfl_ars(sp$spec, dir = dd))
    said <- gsub("[[:space:]]|[()]", "", paste(tfl_ars_unmapped(ars)$reason, collapse = "\n"))
    have <- fx_ars_conditions(ars)
    for (cnd in setdiff(fx_program_conditions(prog), have)) {
      # (a filter of the ARD's own columns is no condition of the data)
      if (grepl("^(variable|stat_name|stat|context|analysis_id|group[0-9]|label)", cnd)) next
      checked <- checked + 1L
      if (!grepl(gsub("[()]", "", cnd), said, fixed = TRUE)) {
        lost[[length(lost) + 1L]] <- paste(nm, cnd)
      }
    }
  }
  expect_identical(unlist(lost), NULL)
})
