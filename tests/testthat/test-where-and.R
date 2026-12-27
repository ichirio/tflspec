# A `where:` list is ALL its conditions ("and", row 1-10-11, SR0862), in every form it is written and in every
# place a condition is read: a report's new data row, a template's row, an analysis row, data.yml's populations,
# records and group levels, the written sheets and the programs.  A grid: each form in each place, on the
# cell the sheets hold and on the subjects the program's filter keeps, against plain R.  A condition with a
# `|` of its own stays one item (it comes in brackets next to another); a single condition is as it was.

wa_c1 <- 'SEX == "F"'
wa_c2 <- "AGE > 60"
wa_c_or <- "AGE > 80 | AGE < 30"
# (each form as the YAML text after `where: `, with the items it holds)
wa_forms <- list(
  tagged = list(yaml = "[!r 'SEX == \"F\"', !r 'AGE > 60']", items = c(wa_c1, wa_c2)),
  untagged = list(yaml = "['SEX == \"F\"', 'AGE > 60']", items = c(wa_c1, wa_c2)),
  mixed = list(yaml = "[!r 'SEX == \"F\"', 'AGE > 60']", items = c(wa_c1, wa_c2)),
  tagged_block = list(yaml = "\n__IND__- !r SEX == \"F\"\n__IND__- !r AGE > 60", items = c(wa_c1, wa_c2)),
  untagged_block = list(yaml = "\n__IND__- SEX == \"F\"\n__IND__- AGE > 60", items = c(wa_c1, wa_c2)),
  or_inside = list(yaml = "['AGE > 80 | AGE < 30', 'SEX == \"F\"']", items = c(wa_c_or, wa_c1)),
  one_text = list(yaml = "'SEX == \"F\"'", items = wa_c1),
  one_tagged = list(yaml = "!r SEX == \"F\"", items = wa_c1),
  one_in_list = list(yaml = "['SEX == \"F\"']", items = wa_c1),
  one_or = list(yaml = "!r AGE > 80 | AGE < 30", items = wa_c_or)
)

# (the map form, SR1531: the same conditions as a map of variable and value)
wa_c3 <- 'SAFFL == "Y"'
wa_c_blank <- 'SEX == "F" | is.na(SEX) | SEX == ""'
wa_forms_map <- list(
  map_one = list(yaml = "{SEX: F}", items = wa_c1),
  map_values = list(yaml = "{RACE: [WHITE, ASIAN]}", items = 'RACE %in% c("WHITE", "ASIAN")'),
  map_two = list(yaml = "{SEX: F, SAFFL: Y}", items = c(wa_c1, wa_c3)),
  map_number = list(yaml = "{AGE: [65, 70]}", items = "AGE %in% c(65, 70)"),
  map_blank = list(yaml = "{SEX: [F, ~]}", items = wa_c_blank),
  map_in_list = list(yaml = "[{SEX: F}, !r 'AGE > 60']", items = c(wa_c1, wa_c2)),
  map_list_or = list(yaml = "[{SEX: [F, ~]}, 'AGE > 60']", items = c(wa_c_blank, wa_c2))
)
wa_all <- c(wa_forms, wa_forms_map)

# the subjects of ADSL that meet every item, in plain R
wa_adsl <- function() as.data.frame(tflspec::adsl)
wa_expect <- function(items) {
  d <- wa_adsl()
  sum(Reduce(`&`, lapply(items, function(i) eval(parse(text = i), d)), TRUE), na.rm = TRUE)
}
# the subjects a sheet's where cell keeps (a cell holding the list as YAML, a data row's, joined first)
wa_cell_count <- function(cell) {
  txt <- tflspec:::.where_cells_joined(cell)
  sum(eval(parse(text = txt), wa_adsl()), na.rm = TRUE)
}
# the written program's filter(): the subjects it keeps from ADSL
wa_filter_count <- function(code, pat) {
  ln <- unlist(strsplit(code, "\n", fixed = TRUE))
  at <- grep(pat, ln)
  stopifnot(length(at) >= 1L)
  # (the filter( ... ) of the lines from there on, until its closing)
  txt <- paste(ln[at[1L]:min(length(ln), at[1L] + 6L)], collapse = " ")
  m <- regmatches(txt, regexpr("filter\\(.*?\\) *\\|>", txt))
  stopifnot(length(m) == 1L)
  call <- str2lang(sub(" *\\|> *$", "", m))
  call[[1L]] <- quote(dplyr::filter)
  nrow(eval(as.call(c(as.list(call)[1L], list(wa_adsl()), as.list(call)[-1L]))))
}

wa_study <- function(env = parent.frame(), data_rows = character(), analysis_rows = character(), data_yml = character()) {
  d <- as_study(withr::local_tempdir(.local_envir = env))
  f <- file.path(d, "spec", "outputs", "T-14-1-1.yml")
  y <- readLines(f)
  if (length(data_rows)) y <- append(y, data_rows, after = grep("^data:", y)[1L])
  if (length(analysis_rows)) y <- append(y, analysis_rows, after = grep("^analysis:", y)[1L])
  writeLines(y, f)
  if (length(data_yml)) {
    g <- file.path(d, "spec", "data.yml")
    writeLines(c(readLines(g), data_yml), g)
  }
  d
}
wa_where <- function(form, indent) sub("__IND__", strrep(" ", indent), gsub("__IND__", strrep(" ", indent), form$yaml, fixed = TRUE), fixed = TRUE)

wa_sheets <- function(d) suppressMessages(tfl_sheets_from_yaml(d))$ard

test_that("SR0862 SR1531 a report's new data row: every form of a list keeps the subjects that meet all of it", {
  skip_if_not_installed("haven")
  for (nm in names(wa_all)) {
    fm <- wa_all[[nm]]
    d <- wa_study(data_rows = c("  - id: extra", "    from: ADSL", paste0("    where: ", wa_where(fm, 6))))
    sh <- wa_sheets(d)
    cell <- sh$analysis_data$where[sh$analysis_data$data_id %in% "extra" & sh$analysis_data$output_id %in% "T-14-1-1"]
    expect_identical(wa_cell_count(cell), wa_expect(fm$items), info = nm)
  }
})

test_that("SR0862 SR1531 an analysis row: every form of a list keeps the subjects that meet all of it", {
  skip_if_not_installed("haven")
  for (nm in names(wa_all)) {
    fm <- wa_all[[nm]]
    d <- wa_study(analysis_rows = c("  - id: WHERE_T", "    method: cards::ard_summary", "    data: adsl_sub",
                                    "    variables: [AGE]", paste0("    where: ", wa_where(fm, 6))))
    sh <- wa_sheets(d)
    cell <- sh$analyses$where[sh$analyses$analysis_id %in% "WHERE_T"]
    expect_identical(wa_cell_count(cell), wa_expect(fm$items), info = nm)
  }
})

test_that("SR0862 SR1531 data.yml: a population's, a record set's and a group level's list keeps the subjects that meet all of it", {
  skip_if_not_installed("haven")
  for (nm in names(wa_all)) {
    fm <- wa_all[[nm]]
    w <- wa_where(fm, 6)
    d <- wa_study(data_yml = c("records:", "  - id: REC_WA", "    dataset: ADSL", paste0("    where: ", w), "    label: R"))
    g <- file.path(d, "spec", "data.yml")
    y <- readLines(g)
    # (the population after the last one, the group at the end)
    i <- max(grep("^    label: ", y[seq_len(grep("^records:", y)[1L] - 1L)]))
    y <- append(y, c("  - id: POP_WA", "    dataset: ADSL", paste0("    where: ", wa_where(fm, 6)), "    label: P"), after = i)
    writeLines(c(y, "groups:", "  - id: GRP_WA", "    label: G", "    levels:", "      - level: L1",
                 paste0("        where: ", wa_where(fm, 10))), g)
    sh <- wa_sheets(d)
    expect_identical(wa_cell_count(sh$populations$where[sh$populations$population_id %in% "POP_WA"]), wa_expect(fm$items), info = paste(nm, "population"))
    expect_identical(wa_cell_count(sh$records$where[sh$records$record_id %in% "REC_WA"]), wa_expect(fm$items), info = paste(nm, "records"))
    expect_identical(wa_cell_count(sh$groups$where[sh$groups$group_id %in% "GRP_WA"]), wa_expect(fm$items), info = paste(nm, "group"))
  }
})

test_that("SR0862 the written program's filter keeps the same subjects: a data row, an analysis row and a population", {
  skip_if_not_installed("haven")
  for (nm in c("tagged", "untagged", "mixed", "or_inside", "one_text", names(wa_forms_map))) {
    fm <- wa_all[[nm]]
    w <- wa_where(fm, 6)
    d <- wa_study()
    f <- file.path(d, "spec", "outputs", "T-14-1-1.yml")
    y <- readLines(f)
    at <- grep("^  - id: adsl_sub$", y)[1L]
    writeLines(append(y, paste0("    where: ", w), after = at + 1L), f)
    st <- tfl_read_study_spec(d)
    code <- withr::with_dir(d, suppressMessages(tfl_ard_code(st, output_id = "T-14-1-1", save = FALSE)))
    expect_identical(wa_filter_count(code, "^adsl_sub <- "), wa_expect(fm$items), info = paste(nm, "data row"))
  }
})

test_that("SR0862 a template's own row: the report's list is added to the template's condition, every form", {
  skip_if_not_installed("haven")
  base <- function(w) list(id = "T-X", kind = "table",
                           template = list(name = "tflspec_v1/t_summary", from = "ADSL", population = "SAF", by = "TRT01A",
                                           continuous = "AGE", where = wa_c2),
                           data = list(list(id = "adsl_sub", where = w)))
  row_of <- function(r) r$ard$analysis_data[[which(vapply(r$ard$analysis_data, function(x) identical(as.character(unlist(x$id))[1L], "adsl_sub"), NA))]]
  forms <- list(tagged = list(tfl_r(wa_c1), tfl_r(wa_c1)), untagged = c(wa_c1, "SEX == \"F\""), one = wa_c1,
                or_inside = c(wa_c_or, wa_c1), mixed = list(tfl_r(wa_c1), "SEX == \"F\""))
  for (nm in names(forms)) {
    w <- forms[[nm]]
    r <- tfl_template_resolve(base(w), study = list(settings = list()))
    row <- row_of(r)
    # (the template's `AGE > 60` and every item the report wrote, the same condition once)
    items <- unique(c(wa_c2, as.character(unlist(w))))
    expect_identical(sum(eval(parse(text = as.character(unclass(row$where))), wa_adsl()), na.rm = TRUE), wa_expect(items), info = nm)
  }
})

test_that("SR0862 the sheets read back: a where cell is the same cell after the study is written and read again, an R `|` in it stays R's", {
  skip_if_not_installed("haven")
  for (nm in c("tagged", "or_inside", "one_or")) {
    fm <- wa_forms[[nm]]
    d <- wa_study(data_rows = c("  - id: extra", "    from: ADSL", paste0("    where: ", wa_where(fm, 6))))
    sh <- suppressMessages(tfl_sheets_from_yaml(d))
    out <- withr::local_tempdir()
    copy_series_templates(out, series = "tflspec_v1")
    suppressMessages(tfl_yaml_from_sheets(sh, out))
    back <- suppressMessages(tfl_sheets_from_yaml(out))
    pick <- function(x) x$ard$analysis_data$where[x$ard$analysis_data$data_id %in% "extra"]
    expect_identical(pick(back), pick(sh), info = nm)
    expect_identical(wa_cell_count(pick(back)), wa_expect(fm$items), info = nm)
  }
})

test_that("SR1531 a template's own row and its `where` argument: a map is added to the template's condition, as the same R does", {
  skip_if_not_installed("haven")
  base <- function(w = NULL, targ = NULL) {
    t <- list(name = "tflspec_v1/t_summary", from = "ADSL", population = "SAF", by = "TRT01A", continuous = "AGE")
    if (!is.null(targ)) t$where <- targ
    list(id = "T-X", kind = "table", template = t, data = if (!is.null(w)) list(list(id = "adsl_sub", where = w)))
  }
  row_n <- function(o) {
    r <- tfl_template_resolve(o, study = list(settings = list()))
    row <- r$ard$analysis_data[[which(vapply(r$ard$analysis_data, function(x) identical(as.character(unlist(x$id))[1L], "adsl_sub"), NA))]]
    sum(eval(parse(text = tflspec:::.where_flat(row$where)), wa_adsl()), na.rm = TRUE)
  }
  # (the data row's map, the template's own `where` argument as a map, as R)
  expect_identical(row_n(base(w = list(SEX = "F"), targ = tfl_r(wa_c2))), wa_expect(c(wa_c1, wa_c2)))
  expect_identical(row_n(base(w = list(SEX = "F", SAFFL = "Y"))), wa_expect(c(wa_c1, wa_c3)))
  expect_identical(row_n(base(targ = list(SEX = "F", SAFFL = "Y"))), wa_expect(c(wa_c1, wa_c3)))
  expect_identical(row_n(base(targ = list(RACE = c("WHITE", "ASIAN")))), wa_expect('RACE %in% c("WHITE", "ASIAN")'))
  expect_identical(row_n(base(w = list(SEX = list("F", NULL)), targ = tfl_r(wa_c2))), wa_expect(c(wa_c_blank, wa_c2)))
})

test_that("SR1532 a blank joined with another condition by & keeps the records the brackets say, not the text only", {
  d <- data.frame(S = c("F", "M", NA, "", "F", NA), A = c(1, 1, 1, 1, 0, 0), stringsAsFactors = FALSE)
  j <- tflspec:::.where_to_r(list(S = list("F", NULL), A = 1L))
  expect_identical(j, '(S == "F" | is.na(S) | S == "") & A == 1')
  expect_identical(sum(eval(parse(text = j), d)), 3L)
  # (without the brackets the second condition would fall into the "or": 5 records)
  expect_identical(sum(eval(parse(text = 'S == "F" | is.na(S) | S == "" & A == 1'), d)), 5L)
  # (the same in a list with another condition, as the program joins them)
  l <- as.character(unclass(tflspec:::.where_join(list(list(S = list("F", NULL)), tfl_r("A == 1")))))
  expect_identical(sum(eval(parse(text = l), d)), 3L)
})

test_that("SR1533 SR1534 Y N ON OFF stay text, a quoted true is text, an unquoted true is refused with the way to write it", {
  f <- withr::local_tempfile(fileext = ".yml")
  writeLines(c("a: {where: {A: Y, B: N, C: ON, D: OFF, E: 'true', F: [yes, no]}}", "b: {where: {A: true}}"), f)
  y <- tflspec:::.yaml_read_file(f, handlers = tflspec:::.yaml_handlers())
  expect_identical(unname(tflspec:::.where_map_r(y$a$where)),
                   c('A == "Y"', 'B == "N"', 'C == "ON"', 'D == "OFF"', 'E == "true"', 'F %in% c("yes", "no")'))
  expect_error(tflspec:::.where_map_r(y$b$where), "write the text in quotes", ignore.case = TRUE)
})

test_that("SR1531 a template's {if:, then:, else:} map still works beside a where map", {
  skip_if_not_installed("haven")
  d <- as_study(withr::local_tempdir())
  f <- file.path(d, "spec", "outputs", "T-14-1-1.yml")
  y <- readLines(f)
  writeLines(append(y, c("    where: {SEX: F}"), after = grep("^  - id: adsl_sub$", y)[1L] + 1L), f)
  st <- tfl_read_study_spec(d)
  code <- withr::with_dir(d, suppressMessages(tfl_ard_code(st, output_id = "T-14-1-1", save = FALSE)))
  expect_identical(wa_filter_count(code, "^adsl_sub <- "), wa_expect(wa_c1))
  # (t_lab_shift's own map in its steps: the template's `{if: , then: , else: }` is read as before)
  r <- tfl_template_resolve(list(id = "T-X", kind = "table",
    template = list(name = "tflspec_v1/t_lab_shift", from = "ADLB", population = "SAF", by = "TRT01A", param = "ALT",
                    where = list(SEX = "F"))), study = list(settings = list()))
  rec <- r$ard$analysis_data[[which(vapply(r$ard$analysis_data, function(x) identical(as.character(unlist(x$id))[1L], "rec_sub"), NA))]]
  w <- as.character(unclass(tflspec:::.where_flat(rec$where)))
  expect_match(w, "%in% c(r\"---(ALT)---\") & (SEX == \"F\")", fixed = TRUE)
})

test_that("SR0862 no place reads a where list as the lists that mean each: every sheet with a where column is in the grid", {
  covered <- c("populations", "records", "groups", "analysis_data", "analyses")
  has_where <- names(Filter(function(cols) "where" %in% cols, tflspec:::.ard_spec_sheets))
  expect_setequal(has_where, covered)
})

test_that("SR0862 the one place: every form is the same list of items, a single condition is untouched", {
  n <- tflspec:::.where_norm
  expect_identical(n(c("A == 1", "B == 2")), list("A == 1", "B == 2"))
  expect_identical(n(list(tfl_r("A == 1"), c("B == 2", "C == 3"))), list(tfl_r("A == 1"), "B == 2", "C == 3"))
  expect_identical(n("A == 1"), "A == 1")
  expect_identical(n(tfl_r("A == 1")), tfl_r("A == 1"))
  expect_identical(n(tfl_unset()), tfl_unset())
  expect_null(n(NULL))
  j <- tflspec:::.where_join(c("A == 1 | B == 2", "C == 3"))
  expect_identical(as.character(unclass(j)), "(A == 1 | B == 2) & C == 3")
  expect_identical(tflspec:::.where_flat(c("A == 1", "B == 2")), "A == 1 & B == 2")
  expect_identical(tflspec:::.where_flat("A == 1"), "A == 1")
  expect_true(is.na(tflspec:::.where_flat(list())))
})

test_that("SR0862 brackets by R's own parse: an item that binds less tightly than & is bracketed, the others are as they were", {
  j <- function(...) as.character(unclass(tflspec:::.where_join(list(...))))
  expect_identical(j("if (TRUE) A == 1 else TRUE", "B == 2"), "(if (TRUE) A == 1 else TRUE) & B == 2")
  expect_identical(j("A == 1 | B == 2", "C == 3"), "(A == 1 | B == 2) & C == 3")
  expect_identical(j("A == 1 || B == 2", "C == 3"), "(A == 1 || B == 2) & C == 3")
  expect_identical(j("x ~ y", "C == 3"), "(x ~ y) & C == 3")
  expect_identical(j("f <- function(z) z", "C == 3"), "(f <- function(z) z) & C == 3")
  for (it in c("A == 1", "A %in% c(1, 2)", "!A", "!A == 1", "is.na(A)", "A", "(A | B)", "A & B", "A + 1 > 2"))
    expect_identical(j(it, "C == 3"), paste0(it, " & C == 3"), info = it)
  # (and what the program computes: the second condition is never in the else)
  d <- data.frame(A = c(1, 1, 2), B = c(2, 3, 2))
  txt <- j("if (TRUE) A == 1 else TRUE", "B == 2")
  expect_identical(sum(eval(parse(text = txt), d)), 1L)
})
