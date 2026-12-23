# A report's code lists applied to the data before its ARD is made.

test_that("code lists make the listed columns factors of the codes: no labels in the ARD", {
  skip_on_cran()
  skip_if_not_installed("cards")
  adam <- exact_data()
  dir <- exact_dir(adam)
  sp <- exact_spec(list(method = "categorical", dataset = "ADSL",
                        population_id = "SAF", by = "ARM",
                        variables = "AGEGR1 | SEX"))
  cl <- data.frame(output_id = "T",
                   variable = c("AGEGR1", "AGEGR1", "AGEGR1", "AGEGR1", "SEX", "SEX"),
                   value = c("<65", "65-80", ">80", "Unknown", "M", "F"),
                   label = c("Under 65", NA, NA, NA, "Male", "Female"),
                   order = c("1", "2", "3", "4", "1", "2"))
  code <- paste(tfl_ard_code(sp, part = "body", codelists = cl), collapse = "\n")
  # the lists at the program's head, codes only (the labels are the report
  # program's plan_labels()); put on the data the analysis reads
  expect_match(code, "cl_agegr1 <- c(\"<65\", \"65-80\", \">80\", \"Unknown\")", fixed = TRUE)
  expect_match(code, "cl_sex <- c(\"M\", \"F\")", fixed = TRUE)
  expect_false(grepl("Male|Under 65", code))
  expect_match(code, paste0("adsl_sub <- adsl |>\n  filter(SAFFL == \"Y\") |>\n",
                            "  set_levels(AGEGR1 = cl_agegr1, SEX = cl_sex)"), fixed = TRUE)
  ard <- suppressMessages(tfl_build_ard(sp, dir = dir, save = FALSE, codelists = cl))
  ag <- ard[ard$variable == "AGEGR1", ]
  lv <- unique(vapply(ag$variable_level, as.character, ""))
  expect_identical(lv, c("<65", "65-80", ">80", "Unknown"))   # the codes, in order, the empty one too
  n0 <- unlist(ag$stat[ag$stat_name == "n" &
                         vapply(ag$variable_level, as.character, "") == "Unknown"])
  expect_true(all(n0 == 0))
  sx <- unique(vapply(ard$variable_level[ard$variable == "SEX"], as.character, ""))
  expect_identical(sx, c("M", "F"))
  expect_false(any(c("Male", "Female", "Under 65") %in% unlist(ard$variable_level)))
  # a value the list does not have stops the program, and says which
  short <- cl[cl$value != "F", ]
  expect_error(suppressMessages(tfl_build_ard(sp, dir = dir, save = FALSE, codelists = short)),
               "SEX has values its code list does not: \"F\"", fixed = TRUE)
  # a value the population or the condition leave out need not be listed
  # (a screen failure's arm in a table of the safety population)
  sp2 <- exact_spec(list(method = "categorical", dataset = "ADSL",
                         population_id = "SAF", by = "ARM", where = "ARM != \"Placebo\"",
                         variables = "SEX"))
  cl2 <- data.frame(output_id = "T", variable = "ARM",
                    value = c("Xanomeline High Dose", "Xanomeline Low Dose"),
                    order = c("1", "2"))
  a2 <- suppressMessages(tfl_build_ard(sp2, dir = dir, save = FALSE, codelists = cl2))
  arms <- unique(vapply(a2$group1_level, function(v) as.character(v[[1L]]), ""))
  expect_identical(arms[!is.na(arms)][1:2], c("Xanomeline High Dose", "Xanomeline Low Dose"))
  expect_false("Placebo" %in% arms)
  # a condition on a listed variable the analysis reads is written in its
  # codes, as in the ADaM data: a label stops, and says the code
  sp3 <- exact_spec(list(method = "categorical", dataset = "ADSL",
                         population_id = "SAF", by = "ARM", where = "SEX == \"Female\"",
                         variables = "SEX"))
  expect_error(tfl_ard_code(sp3, codelists = cl), "SEX: write \"F\" for \"Female\"", fixed = TRUE)
  # (and the ARS, which reads the code lists from the table spec)
  expect_error(tfl_ars(sp3, table_spec = list(codelists = cl), dir = dir),
               "SEX: write \"F\" for \"Female\"", fixed = TRUE)
  sp3b <- sp3
  sp3b$analyses$where <- "SEX == \"F\""
  expect_no_error(tfl_ard_code(sp3b, codelists = cl))
  sp3c <- sp3
  sp3c$analyses$where <- "SEX %in% c(\"M\", \"Male\")"
  expect_error(tfl_ard_code(sp3c, codelists = cl), "write \"M\" for \"Male\"", fixed = TRUE)
  # without code lists: as before
  plain <- suppressMessages(tfl_build_ard(sp, dir = dir, save = FALSE))
  expect_false(any(vapply(plain$variable_level[plain$variable == "AGEGR1"],
                          as.character, "") == "Unknown"))
  # the fingerprint changes with code lists, and with a label
  expect_identical(tfl_ard_spec_hash(sp, "T"), tfl_ard_spec_hash(sp, "T", codelists = NULL))
  expect_false(identical(tfl_ard_spec_hash(sp, "T"), tfl_ard_spec_hash(sp, "T", codelists = cl)))
  relabel <- cl
  relabel$label[5L] <- "Men"
  # (a label is not the ARD's: a label-only change keeps the fingerprint)
  expect_identical(tfl_ard_spec_hash(sp, "T", codelists = cl),
                   tfl_ard_spec_hash(sp, "T", codelists = relabel))
  # another report's rows are not this one's
  cl4 <- cl; cl4$output_id <- "T1"
  expect_null(.codelist_levels(cl4, "T"))
  expect_false(any(grepl("set_levels", tfl_ard_code(sp, part = "body", codelists = cl4),
                         fixed = TRUE)))
  # a code list is a report's: a row without one stops, and so does a
  # table without the column
  cl3 <- cl; cl3$output_id[2L] <- NA
  expect_error(tfl_ard_code(sp, codelists = cl3), "Row 2 of the code lists (AGEGR1 / 65-80)",
               fixed = TRUE)
  expect_error(tfl_ard_code(sp, codelists = cl[-1L]), "no `output_id` column", fixed = TRUE)
})

test_that("only the variables a report's analyses read; the study's program a part a report", {
  skip_on_cran()
  skip_if_not_installed("cards")
  adam <- exact_data()
  dir <- exact_dir(adam)
  sp <- exact_spec(list(method = "categorical", dataset = "ADSL",
                        population_id = "SAF", by = "ARM", variables = "AGEGR1"))
  b <- sp$analyses
  b$output_id <- "U"
  b$analysis_id <- "B"
  b$variables <- "SEX"
  sp$analyses <- rbind(sp$analyses, b)
  cl <- data.frame(output_id = c("T", "T", "T", "T", "U", "U"),
                   variable = c("AGEGR1", "AGEGR1", "AGEGR1", "SEX", "SEX", "SEX"),
                   value = c(">80", "<65", "65-80", "F", "M", "F"),
                   # U's with labels: a list put twice on the same data
                   # stopped the study's program (#235)
                   label = c(NA, NA, NA, NA, "Male", "Female"),
                   order = c("1", "2", "3", "1", "1", "2"))
  # one report's program: only what its analyses read (T reads no SEX)
  t1 <- tfl_ard_code(sp, output_id = "T", part = "body", codelists = cl)
  expect_true(any(grepl("cl_agegr1 <- c(\">80\", \"<65\", \"65-80\")", t1, fixed = TRUE)))
  expect_false(any(grepl("cl_sex", t1, fixed = TRUE)))
  # the fingerprint likewise: T's SEX row is not part of it
  expect_identical(tfl_ard_spec_hash(sp, "T", codelists = cl),
                   tfl_ard_spec_hash(sp, "T", codelists = cl[-4L, ]))
  expect_false(identical(tfl_ard_spec_hash(sp, "T", codelists = cl),
                         tfl_ard_spec_hash(sp, "T", codelists = cl[-1L, ])))
  # the study's: each part its code lists and its data read with them
  all <- tfl_ard_code(sp, save = FALSE, codelists = cl)
  u <- which(all == "# ---- U ----")
  expect_true(any(grepl("cl_agegr1 <-", all[seq_len(u)], fixed = TRUE)))
  expect_true(any(grepl("cl_sex <- c(\"M\", \"F\")", all[u:length(all)], fixed = TRUE)))
  # put once, on what the analyses read: not on the dataset as well (#235)
  expect_identical(sum(grepl("set_levels(SEX = cl_sex)", all[u:length(all)], fixed = TRUE)), 1L)
  expect_identical(sum(grepl("^adsl <- readRDS", all)), 2L)
  ard <- suppressMessages(tfl_build_ard(sp, dir = dir, save = FALSE, codelists = cl))
  lv <- function(v) unique(vapply(ard$variable_level[ard$variable == v], as.character, ""))
  expect_identical(lv("AGEGR1"), c(">80", "<65", "65-80"))
  expect_identical(lv("SEX"), c("M", "F"))
  # each the same as its own program's
  for (o in c("T", "U")) {
    one <- suppressMessages(tfl_build_ard(sp, dir = dir, save = FALSE,
                                          output_id = o, codelists = cl))
    # (the study ARD's columns in bind_items()' order: a one-item report's as made)
    expect_equal(one, ard[ard$output_id == o, names(one)], ignore_attr = TRUE)
  }
  # no code lists: the study's program reads the data once, as before
  plain <- tfl_ard_code(sp, save = FALSE)
  expect_identical(sum(grepl("^adsl <- readRDS", plain)), 1L)
})

test_that("the study's program: an analysis data that is its population under a name gets the code lists too", {
  skip_on_cran()
  skip_if_not_installed("cards")
  adam <- exact_data()
  dir <- exact_dir(adam)
  base <- exact_spec(list(method = "categorical", dataset = "ADSL", population_id = "SAF",
                          by = "ARM", variables = "SEX"))
  S <- .ard_spec_sheets
  sp <- tfl_ard_spec(list(
    study = base$study, datasets = base$datasets, populations = base$populations,
    analysis_data = exact_sheet(lapply(c("T", "U"), function(o)
      list(output_id = o, data_id = "adsl_sub", from = "ADSL", population_id = "SAF")),
      S$analysis_data),
    analyses = exact_sheet(lapply(c("T", "U"), function(o)
      list(output_id = o, analysis_id = "A", method = "categorical", data = "adsl_sub",
           by = "ARM", variables = "SEX")), S$analyses)))
  cl <- data.frame(output_id = c("T", "T", "U", "U"), variable = "SEX", value = c("M", "F", "M", "F"),
                   label = c("Male", "Female", "Male", "Female"), order = c("1", "2", "1", "2"))
  all <- tfl_ard_code(sp, save = FALSE, codelists = cl)
  # (the study's part: adsl_sub <- adsl_sub, the code lists on adsl_sub)
  expect_true(any(grepl("adsl_sub <- adsl_sub", all, fixed = TRUE)))
  ard <- suppressMessages(tfl_build_ard(sp, dir = dir, save = FALSE, codelists = cl))
  sx <- unique(vapply(ard$variable_level[ard$variable == "SEX"], as.character, ""))
  expect_identical(sx, c("M", "F"))
  for (o in c("T", "U")) {
    one <- suppressMessages(tfl_build_ard(sp, dir = dir, save = FALSE, output_id = o, codelists = cl))
    # (the study ARD's columns in bind_items()' order: a one-item report's as made)
    expect_equal(one, ard[ard$output_id == o, names(one)], ignore_attr = TRUE)
  }
})

test_that("a code list row with a `list` cell and no code stops the program, naming the list (M3)", {
  # (a reference the study has not got: the sheets keep its `list` cell with
  # no code; a program written from those rows stops, never drops it)
  sp <- exact_spec(list(method = "categorical", dataset = "ADSL", population_id = "SAF",
                        by = "ARM", variables = "ETHNIC"))
  cl <- data.frame(output_id = "T", variable = "ETHNIC", value = NA, label = NA, order = NA,
                   list = "ETHNIC")
  expect_error(tfl_ard_code(sp, part = "body", codelists = cl), "`list` cell \"ETHNIC\"", fixed = TRUE)
  # (rows with codes and a `list` cell: as given, when the study is not known)
  ok <- data.frame(output_id = "T", variable = "ETHNIC", value = c("HISPANIC OR LATINO", "NOT HISPANIC OR LATINO"),
                   label = NA, order = c("1", "2"), list = "ETHNIC")
  expect_match(paste(tfl_ard_code(sp, part = "body", codelists = ok), collapse = "\n"), "cl_ethnic <- c(", fixed = TRUE)
})
