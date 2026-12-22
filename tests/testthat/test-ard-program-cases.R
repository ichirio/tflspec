# ARD programs: hard cases checked against plain R (#1465)

pc_data <- function(dir) {
  adsl <- data.frame(
    USUBJID = sprintf("DMY-%03d", 1:11),
    TRT01A = c(rep("Drug X", 5), rep("Placebo", 5), NA),
    SAFFL = c(rep("Y", 10), "N"), ENRLFL = "Y", stringsAsFactors = FALSE)
  adae <- data.frame(
    USUBJID = c("DMY-001", "DMY-001", "DMY-002", "DMY-003", "DMY-006", "DMY-007", "DMY-011", "DMY-011"),
    AEBODSYS = c("A", "A", "A", "B", "A", "B", "A", "B"),
    AEDECOD = c("a1", "a2", "a1", "b1", "a1", "b1", "a1", "b1"),
    AESEV = c("MILD", "SEVERE", "MILD", "SEVERE", "MILD", "MILD", "MILD", "MILD"),
    stringsAsFactors = FALSE)
  saveRDS(adsl, file.path(dir, "adsl.rds"))
  saveRDS(adae, file.path(dir, "adae.rds"))
  list(adsl = adsl, adae = adae)
}

pc_spec <- function(analyses, analysis_data = NULL, populations = TRUE) {
  d <- function(...) as.data.frame(list(...), stringsAsFactors = FALSE)
  tfl_ard_spec(list(
    study = d(key = "id", value = "USUBJID"),
    datasets = d(dataset = c("ADSL", "ADAE"), path = c("adsl.rds", "adae.rds")),
    populations = if (populations) d(population_id = c("SAF", "ENR"), dataset = "ADSL",
                                     where = c("SAFFL == \"Y\"", "ENRLFL == \"Y\"")) else
      d(population_id = character(), dataset = character(), where = character()),
    analysis_data = analysis_data, analyses = analyses))
}

pc_get <- function(ard, id, stat, ...) {
  u <- as.data.frame(cards::unlist_ard_columns(ard))
  u <- u[u$analysis_id == id & u$stat_name == stat, , drop = FALSE]
  u
}

test_that("the Total's N leaves out subjects with no by value: the default denominator and the one in args", {
  skip_on_cran()
  skip_if_not_installed("cards")
  dir <- withr::local_tempdir()
  pc_data(dir)
  an <- data.frame(output_id = "T1", analysis_id = c("SOC", "TAB"),
    method = c("cards::ard_stack_hierarchical", "cards::ard_tabulate"), dataset = "ADAE",
    population_id = "ENR", by = "TRT01A", variables = c("AEBODSYS | AEDECOD", "AESEV"),
    overall = "yes", args = c(NA, "denominator = adsl_sub"), stringsAsFactors = FALSE)
  sp <- pc_spec(an)
  txt <- paste(tfl_ard_code(sp, save = FALSE, part = "body"), collapse = "\n")
  expect_match(txt, "denominator = filter(adsl_sub, !is.na(TRT01A)", fixed = TRUE)
  ard <- suppressMessages(tfl_build_ard(sp, dir = dir, save = FALSE))
  u <- as.data.frame(cards::unlist_ard_columns(ard))
  # plain R: 10 subjects have an arm (DMY-011, enrolled but not in the safety set, has none)
  tot <- u[u$analysis_id == "SOC" & is.na(u$group1_level) & u$variable == "AEBODSYS" &
             u$variable_level == "A" & u$stat_name == "N", ]
  expect_equal(unique(tot$stat), 10)
  tab <- u[u$analysis_id == "TAB" & is.na(u$group1_level) & u$stat_name == "N", ]
  expect_equal(unique(tab$stat), 10)
})

test_that("keep with a distinct column that is not kept: the column stays in the select", {
  skip_on_cran()
  dir <- withr::local_tempdir()
  pc_data(dir)
  an <- data.frame(output_id = "T1", analysis_id = "SEV", method = "cards::ard_tabulate",
    data = "ae", by = "TRT01A", variables = "AESEV",
    denominator = "adsl_sub", stringsAsFactors = FALSE)
  ad <- data.frame(output_id = "T1", data_id = c("adsl_sub", "ae"), from = c("ADSL", "ADAE"),
                   population_id = "SAF", add = c(NA, "TRT01A"), keep = c(NA, "AESEV"),
                   distinct = c(NA, "USUBJID | AEBODSYS"), stringsAsFactors = FALSE)
  sp <- pc_spec(an, ad)
  ard <- suppressMessages(tfl_build_ard(sp, dir = dir, save = FALSE))
  u <- as.data.frame(cards::unlist_ard_columns(ard))
  n <- u[u$stat_name == "n" & u$group1_level == "Drug X" & u$variable_level == "MILD", "stat"]
  # plain R: first record of each subject and body system
  ae <- readRDS(file.path(dir, "adae.rds"))
  ae <- merge(ae, readRDS(file.path(dir, "adsl.rds"))[c("USUBJID", "TRT01A")])
  ae <- ae[!duplicated(ae[c("USUBJID", "AEBODSYS")]), ]
  expect_equal(n, sum(ae$TRT01A %in% "Drug X" & ae$AESEV == "MILD"))
})

test_that("denominator population with no population: an error where the program stops, a warning where the column is used", {
  an <- data.frame(output_id = "T1", analysis_id = "SOC", method = "cards::ard_stack_hierarchical",
    dataset = "ADAE", by = "TRT01A", variables = "AEBODSYS | AEDECOD", stringsAsFactors = FALSE)
  expect_error(pc_spec(an), "no `population_id`")
  an2 <- data.frame(output_id = "T1", analysis_id = "TAB", method = "cards::ard_tabulate",
    dataset = "ADAE", by = "TRT01A", variables = "AESEV", denominator = "population",
    stringsAsFactors = FALSE)
  expect_warning(pc_spec(an2), "no `population_id`")
  # a row that reads a data row has its subjects (the data row's population)
  ad <- data.frame(output_id = "T1", data_id = c("adsl_sub", "ae"), from = c("ADSL", "ADAE"),
                   population_id = c("SAF", NA), subjects_in = c(NA, "adsl_sub"),
                   stringsAsFactors = FALSE)
  an4 <- transform(an, dataset = NA_character_, data = "ae")
  expect_no_error(pc_spec(an4, ad))
  # a population (or another denominator) says nothing
  an$population_id <- "SAF"
  expect_no_warning(pc_spec(an))
  an3 <- transform(an, population_id = NA_character_, denominator = "column")
  expect_no_warning(pc_spec(an3))
})

test_that("a denominator of numbers per arm: a subject with no arm is out of the count", {
  skip_on_cran()
  skip_if_not_installed("cards")
  dir <- withr::local_tempdir()
  pc_data(dir)
  an <- data.frame(output_id = "T1", analysis_id = "TAB", method = "cards::ard_tabulate",
    dataset = "ADAE", population_id = "ENR", by = "TRT01A", variables = "AESEV",
    denominator = "c(\"Drug X\" = 5, \"Placebo\" = 5)", stringsAsFactors = FALSE)
  sp <- pc_spec(an)
  ard <- suppressMessages(suppressWarnings(tfl_build_ard(sp, dir = dir, save = FALSE)))
  u <- as.data.frame(cards::unlist_ard_columns(ard))
  n <- u[u$stat_name == "n" & u$group1_level == "Drug X" & u$variable_level == "MILD", "stat"]
  ae <- readRDS(file.path(dir, "adae.rds"))
  # plain R: records per arm (the subject is counted once per level)
  expect_equal(n, length(unique(ae$USUBJID[ae$USUBJID %in% sprintf("DMY-%03d", 1:5) & ae$AESEV == "MILD"])))
})

test_that("arrange and distinct on one row: a warning that shows the way that works", {
  skip_on_cran()
  dir <- withr::local_tempdir()
  pc_data(dir)
  an <- data.frame(output_id = "T1", analysis_id = "SEV", method = "cards::ard_tabulate",
    data = "ae", by = "TRT01A", variables = "AESEV",
    denominator = "adsl_sub", stringsAsFactors = FALSE)
  ad <- data.frame(output_id = "T1", data_id = c("adsl_sub", "ae"), from = c("ADSL", "ADAE"),
                   population_id = "SAF", add = c(NA, "TRT01A"),
                   derive = c(NA, "SEVN = ifelse(AESEV == \"SEVERE\", 2, 1)"),
                   keep = c(NA, "SEVN | AESEV"), arrange = c(NA, "-SEVN"), distinct = c(NA, "USUBJID"),
                   stringsAsFactors = FALSE)
  expect_warning(pc_spec(an, ad), "`distinct` runs before `arrange`")
  # the way the warning shows: arrange, then the step in `then`
  ad$distinct <- NA_character_
  ad$then <- c(NA, "dplyr::distinct(USUBJID, .keep_all = TRUE)")
  expect_no_warning(sp <- pc_spec(an, ad))
  ard <- suppressMessages(tfl_build_ard(sp, dir = dir, save = FALSE))
  u <- as.data.frame(cards::unlist_ard_columns(ard))
  sev <- u[u$stat_name == "n" & u$group1_level == "Drug X" & u$variable_level == "SEVERE", "stat"]
  # plain R: the worst record of each subject (DMY-001 and DMY-003)
  expect_equal(sev, 2)
})
