# A dataset's own R, `then:` of spec/data.yml (spec 4-3-7)

then_cat <- function(...) {
  th <- c(...)
  data.frame(dataset = names(th), path = paste0("data/adam/", tolower(names(th)), ".rds"), then = unname(th))
}

test_that("the setup makes study$adam by the blanks, the levels and the then (4-3-7-1, 4-3-7-2, 4-3-7-3)", {
  meta <- list(
    variables = data.frame(dataset = "ADSL", variable = "SEX", codelist = "CL.SEX"),
    codelists = data.frame(codelist = "CL.SEX", value = c("M", "F"), name = NA, decode = NA, order = NA, rank = NA))
  cat <- then_cat(ADSL = "dplyr::mutate(OLD = AGE > 60) |>\n  dplyr::filter(!is.na(SEX)) # the known",
                  ADAE = "dplyr::semi_join(study$adam$ADSL, by = \"USUBJID\") |> dplyr::bind_rows(data.frame(USUBJID = \"X\"))",
                  ADVS = NA)
  code <- .study_data_lines(cat, meta = meta, adam_levels = "define_xml")
  expect_match(paste(code, collapse = "\n"), "study$adam$adsl, by", fixed = TRUE)
  dir <- withr::local_tempdir()
  dir.create(file.path(dir, "data", "adam"), recursive = TRUE)
  saveRDS(data.frame(USUBJID = c("1", "2", "3"), AGE = c(50, 70, 80), SEX = c("F", "M", "")), file.path(dir, cat$path[1L]))
  saveRDS(data.frame(USUBJID = c("1", "3"), AETERM = c("", "a")), file.path(dir, cat$path[2L]))
  saveRDS(data.frame(USUBJID = ""), file.path(dir, cat$path[3L]))
  run <- function(code) {
    env <- new.env(parent = globalenv())
    env$path_adam <- file.path(dir, "data", "adam")
    eval(parse(text = c("library(dplyr, warn.conflicts = FALSE)", tfl_helpers_code())), env)
    withr::with_dir(dir, eval(parse(text = code), env))
    env
  }
  env <- run(code)
  withr::with_dir(dir, {
    expect_identical(env$adsl$USUBJID, c("1", "2"))
    expect_identical(levels(env$adsl$SEX), c("M", "F"))
    expect_identical(as.character(env$adsl$SEX), c("F", "M"))
    expect_identical(env$adsl$OLD, c(FALSE, TRUE))
    expect_identical(env$adae$USUBJID, c("1", "X"))
    expect_true(is.na(env$adae$AETERM[1L]))
    expect_identical(env$study$adam_org$adsl$SEX, c("F", "M", ""))
    expect_true(is.na(env$study$adam$advs$USUBJID))
  })
  # a dataset with no `then` has the code it always had
  one <- .study_data_lines(then_cat(ADVS = NA))
  expect_true("delayedAssign(\"advs\", blank_as_na(study$adam_org$advs), assign.env = study$adam)" %in% one)
  expect_false(any(grepl("adam_then", one)))
  # what fails when the data is read names the dataset, through another's too
  bad <- run(.study_data_lines(then_cat(ADSL = "dplyr::filter(NOSUCH > 1)", ADAE = "dplyr::semi_join(study$adam$ADSL, by = \"USUBJID\")")))
  withr::with_dir(dir, {
    expect_error(bad$adae, "ADSL: its `then:` in spec/data.yml: .*NOSUCH")
  })
  bad <- run(.study_data_lines(then_cat(ADSL = "nrow()")))
  withr::with_dir(dir, expect_error(bad$adsl, "ADSL: its `then:` in spec/data.yml: its result is no data frame (integer)", fixed = TRUE))
})

test_that("a then that is no R, or reads what is not there or itself, stops and names the dataset (4-3-7-3, 4-3-7-5)", {
  said <- function(...) .dataset_then_problems(then_cat(...))
  expect_identical(nrow(said(ADSL = NA, ADAE = "dplyr::filter(A > 1)")), 0L)
  p <- said(ADSL = "dplyr::mutate(")
  expect_identical(p$dataset, "ADSL")
  expect_match(p$message, "does not read as R")
  expect_match(said(ADSL = "dplyr::filter(A)\ndplyr::filter(B)")$message, "not the steps of a pipe")
  expect_match(said(ADSL = "dplyr::semi_join(study$adam$ADXX)")$message, "study$adam$ADXX, which is no dataset", fixed = TRUE)
  expect_match(said(ADSL = "dplyr::semi_join(study$adam$adsl)")$message, "the dataset itself")
  p <- said(ADSL = "f(study$adam$ADAE)", ADAE = "f(study$adam$ADLB)", ADLB = "f(study$adam$ADSL)", ADVS = "f(study$adam$ADSL)")
  expect_identical(p$dataset, c("ADSL", "ADAE", "ADLB"))
  expect_match(p$message[1L], "ADAE, ADLB, which reads ADSL again")
  expect_error(.study_data_lines(then_cat(ADSL = "f(study$adam$ADSL)")), "spec/data.yml: datasets: ADSL: `then:` reads")
  # (a name in a text or a comment is none)
  expect_identical(nrow(said(ADSL = "f(\"study$adam$NO\") # study$adam$NO")), 0L)
})

test_that("a study's file: derive stops, a bad then is a row, a changed then is another ARD (4-3-7-5, 4-3-7-7)", {
  dir <- withr::local_tempdir()
  file.copy(test_path("fixtures", "programs-family", "study", "sample"), dir, recursive = TRUE)
  root <- file.path(dir, "sample")
  f <- file.path(root, "spec", "data.yml")
  y <- readLines(f, encoding = "UTF-8")
  at <- grep("dataset: ADAE", y)[1L]
  at <- at + which(grepl("path:", y[-seq_len(at)]))[1L]
  put <- function(line) {
    writeLines(append(y, line, at), f, useBytes = TRUE)
    suppressMessages(tfl_read_study_spec(root))
  }
  expect_error(put("    derive: X = 1"), "ADAE.*derive.*then:")
  s <- put("    then: !r dplyr::semi_join(study$adam$ADXX, by = \"USUBJID\")")
  r <- suppressMessages(tfl_check_spec(s))
  r <- r[grepl("then", r$item) & r$level == "error", ]
  expect_identical(r$item, "data.yml: datasets$ADAE$then")
  expect_match(r$message, "ADXX")
  ard <- function(s) .ard_spec_of_study(s)$spec
  a0 <- ard(put(character()))
  a1 <- ard(put("    then: !r dplyr::filter(TRTEMFL == \"Y\")"))
  expect_identical(a1$datasets$then[a1$datasets$dataset == "ADAE"], "dplyr::filter(TRTEMFL == \"Y\")")
  md5 <- function(a, id) tfl_ard_spec_hash(a, id, root)
  mine <- union(a0$analyses$output_id[a0$analyses$dataset %in% "ADAE"],
                a0$analysis_data$output_id[a0$analysis_data$from %in% "ADAE"])
  id <- intersect(a0$analyses$output_id, mine)[1L]
  expect_false(is.na(id))
  expect_false(identical(md5(a0, id), md5(a1, id)))
  other <- setdiff(a0$analyses$output_id, mine)
  expect_gt(length(other), 0L)
  expect_identical(md5(a0, other[1L]), md5(a1, other[1L]))
  # (and one whose data row reads the dataset in its R)
  used <- a0$analysis_data[a0$analysis_data$output_id %in% other, ]
  used <- used[paste(used$output_id, used$data_id) %in% paste(a0$analyses$output_id, a0$analyses$data), ][1L, ]
  reads <- function(a) {
    i <- which(a$analysis_data$output_id == used$output_id & a$analysis_data$data_id == used$data_id)
    a$analysis_data$then[i] <- "dplyr::semi_join(study$adam$ADAE, by = \"USUBJID\")"
    md5(a, used$output_id)
  }
  expect_false(identical(reads(a0), reads(a1)))
})

test_that("a program that reads the files itself reads first what a then reads, and the checks leave such a dataset (4-3-7-4, 4-3-7-6)", {
  cat <- then_cat(ADSL = NA, ADAE = "dplyr::semi_join(study$adam$ADSL, by = \"USUBJID\")")
  code <- tfl_read_data_code(cat, "ADAE")
  expect_match(code[1L], "^adsl <- ")
  expect_match(paste(code, collapse = "\n"), "semi_join(adsl, by", fixed = TRUE)
  expect_silent(parse(text = code))
  expect_identical(.datasets_read(cat, c("ADAE", "ADSL")), c("ADSL", "ADAE"))
  st <- structure(list(data = list(datasets = list(list(dataset = "ADSL", path = "a.rds"),
                                                   list(dataset = "ADAE", path = "b.rds", then = "dplyr::filter(A > 1)"))),
                       dir = "."), class = "tfl_study_spec")
  get <- .ne_na_reader(st, list(ADSL = data.frame(A = 1), ADAE = data.frame(A = 1)))
  expect_s3_class(get("ADSL"), "data.frame")
  expect_null(get("ADAE"))
})
