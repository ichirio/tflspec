# SR0943 (1-9-2-7): derive: pairs, a map from a table's two columns.
# SR0944 (1-11-6-1): a condition row's `data`, the data row it runs on
# instead of the item's (blank: the item's).

test_that("SR0943: pairs makes a map from a table's rows, in their order", {
  env <- list(rows = list(list(id = "ANY", label = "Any TEAE"),
                          list(id = "SER", label = "Serious"),
                          list(label = "no id"),
                          list(id = "NOL")))
  e <- tflspec:::.tr_derive(list(m = list(pairs = "{rows}", key = "id", value = "label"),
                                 none = list(pairs = "{nothing}", key = "id", value = "label")),
                            c(env, list(nothing = NULL)), c("rows", "nothing"), "t/x")
  expect_identical(e$m, list(ANY = "Any TEAE", SER = "Serious"))
  expect_null(e$none)
  expect_error(tflspec:::.tr_derive(list(m = list(pairs = "{rows}", key = "id")),
                                    env, "rows", "t/x"), "pairs takes key: and value:")
  twice <- list(rows = list(list(id = "A", label = "x"), list(id = "A", label = "y")))
  expect_error(tflspec:::.tr_derive(list(m = list(pairs = "{rows}", key = "id", value = "label")),
                                    twice, "rows", "t/x"), "id A is in two rows")
})

cd_df <- function(...) as.data.frame(list(...), stringsAsFactors = FALSE)

# a report of subjects with a record of each condition: two rows on the
# records (the item's data), one on the subjects (a row's own data)
cd_spec <- function(cond) {
  x <- tfl_ard_spec(list(
    study = cd_df(key = "id", value = "USUBJID"),
    datasets = cd_df(dataset = c("ADSL", "ADAE"), path = c("adsl.rds", "adae.rds")),
    populations = cd_df(population_id = "SAF", dataset = "ADSL", where = "SAFFL == \"Y\""),
    analysis_data = cd_df(output_id = "T1", data_id = c("adsl_sub", "rec_sub"),
                          from = c("ADSL", "ADAE"), population_id = c("SAF", NA),
                          subjects_in = c(NA, "adsl_sub"), add = c(NA, "TRT01A"),
                          where = c(NA, "TRTEMFL == \"Y\"")),
    analyses = cd_df(output_id = "T1", analysis_id = c("BIGN", "EVT"),
                     method = c("categorical", "subjects"), data = c("adsl_sub", "rec_sub"),
                     by = c(NA, "TRT01A"), variables = c("TRT01A", NA))))
  x$analyses$params <- c(NA, "where")
  x$analyses$conditions <- I(list(NULL, cond))
  x
}

test_that("SR0944: a condition row runs on its own data; a blank one on the item's", {
  cond <- cd_df(analysis_id = c("ANY", "SER", "SAFR"), data = c(NA, NA, "adsl_sub"),
                where = c(NA, "AESER == \"Y\"", "SEX == \"F\""))
  x <- cd_spec(cond)
  code <- paste(tfl_ard_code(x, output_id = "T1", save = FALSE), collapse = "\n")
  # the data itself in the table, the function's argument `data`
  expect_match(code, "quote(TRUE), \"ANY\", rec_sub", fixed = TRUE)
  expect_match(code, "quote(SEX == \"F\"), \"SAFR\", adsl_sub", fixed = TRUE)
  expect_match(code, "function(where, analysis_id, data)", fixed = TRUE)
  expect_match(code, "data <- data |>", fixed = TRUE)

  skip_if_not_installed("cards")
  dir <- tempfile("cd")
  dir.create(dir)
  on.exit(unlink(dir, recursive = TRUE))
  saveRDS(cards::ADSL, file.path(dir, "adsl.rds"))
  saveRDS(cards::ADAE, file.path(dir, "adae.rds"))
  ard <- suppressMessages(tfl_build_ard(x, dir = dir, output_id = "T1", save = FALSE))
  saf <- cards::ADSL[cards::ADSL$SAFFL == "Y", ]
  ae <- cards::ADAE[cards::ADAE$TRTEMFL == "Y" & cards::ADAE$USUBJID %in% saf$USUBJID, ]
  n_of <- function(id) {
    k <- ard$analysis_id == id & ard$stat_name == "n" &
      vapply(ard$variable_level, function(v) isTRUE(as.logical(unlist(v))), NA)
    as.integer(sum(unlist(ard$stat[k])))
  }
  expect_identical(n_of("ANY"), length(unique(ae$USUBJID)))
  expect_identical(n_of("SER"), length(unique(ae$USUBJID[ae$AESER == "Y"])))
  expect_identical(n_of("SAFR"), sum(saf$SEX == "F"))
})

test_that("SR0944: when every row gives its own data, the item's data is not made", {
  cond <- cd_df(analysis_id = c("F", "M"), data = c("adsl_sub", "adsl_sub"),
                where = c("SEX == \"F\"", "SEX == \"M\""))
  code <- paste(tfl_ard_code(cd_spec(cond), output_id = "T1", save = FALSE), collapse = "\n")
  expect_false(grepl("rec_sub", code, fixed = TRUE))
  expect_match(code, "quote(SEX == \"F\"), \"F\", adsl_sub", fixed = TRUE)
})

test_that("SR0944, SR0956: a data row whose dataset is an empty argument: needed only when read", {
  fn <- tflspec:::.tr_from_needed
  raw <- list(list(id = "adsl_sub", from = "ADSL"),
              list(id = "rec_sub", from = "{from}", subjects_in = "adsl_sub"))
  rows <- list(list(id = "adsl_sub", from = "ADSL"),
               list(id = "rec_sub", subjects_in = "adsl_sub"))
  item <- function(data) list(list(id = "BIGN", data = "adsl_sub"),
                              list(id = "EVT", data = "rec_sub",
                                   conditions = data.frame(analysis_id = c("A", "B"), data = data,
                                                           stringsAsFactors = FALSE)))
  # every row on the subjects: rec_sub is not placed, the item reads its rows' data
  out <- fn(raw, rows, item(c("adsl_sub", "adsl_sub")), c("from", "by"), "s/t")
  expect_identical(vapply(out$rows, `[[`, "", "id"), "adsl_sub")
  expect_identical(out$items[[2L]]$data, "adsl_sub")
  # a row on the records (blank: the item's rec_sub): from is a missing argument
  e <- tryCatch(fn(raw, rows, item(c(NA, "adsl_sub")), c("from", "by"), "s/t"), error = identity)
  expect_s3_class(e, "tflspec_template_args_missing")
  expect_identical(e$args, "from")
  expect_match(conditionMessage(e), "reads the data row rec_sub.*argument from; give from")
})
