# SR0357: a study with no `rounding:` uses the default (r), in the ARD and in the display

# 32 fictional subjects: Drug X 1 F of 16 (6.25 %), mean AGE 2.25
rd_study <- function(rounding = NULL, options_file = TRUE) {
  d <- withr::local_tempdir(.local_envir = parent.frame())
  dir.create(file.path(d, "adam"))
  adsl <- data.frame(USUBJID = sprintf("DMY-%03d", 1:32), TRT01A = rep(c("Drug X", "Placebo"), each = 16),
                     TRT01AN = rep(1:2, each = 16), SAFFL = "Y", ITTFL = "Y", stringsAsFactors = FALSE)
  adsl$SEX <- c("F", rep("M", 15), "F", "F", "F", rep("M", 13))
  adsl$AGE <- c(rep(2, 12), 3, 3, 3, 3, rep(4, 12), 0, 0, 0, 0)
  adsl$AGE[1:16] <- c(rep(2, 12), 3, 3, 3, 3) - c(rep(0, 12), 0, 0, 0, 0)
  adsl$AGE[1:16] <- c(2, 2, 2, 2, 2, 2, 2, 2, 2, 2, 2, 2, 3, 3, 3, 3)
  haven::write_xpt(adsl, file.path(d, "adam", "adsl.xpt"))
  suppressMessages(.test_study_init(d, adam = "adam", study_id = "DMY-001"))
  copy_series_templates(d, series = "tflspec_v1")
  op <- file.path(d, "spec", "options.yml")
  keep <- readLines(op)
  keep <- keep[!grepl("^rounding|^#.*rounding", keep)]
  if (!is.null(rounding)) keep <- c(paste0("rounding: ", rounding), keep)
  if (options_file) writeLines(keep, op) else unlink(op)
  writeLines(c("id: T-1", "kind: table", "label: Demography", "template:", "  name: tflspec_v1/t_dm_baseline",
               "  continuous: [AGE]", "  categorical: [SEX]", "  by: [TRT01A]"),
             file.path(d, "spec", "outputs", "T-1.yml"))
  d
}

# the table's two values by rounding: the mean 2.25 and the percentage 6.25
rd_want <- list(sas = c(mean = "2.3", pct = "6.3"), r = c(mean = "2.2", pct = "6.2"))

# what the ARD's formatted values and the RTF show for them
rd_shown <- function(d) {
  st <- tfl_read_study_spec(d)
  ard <- as.data.frame(suppressWarnings(suppressMessages(tfl_build_ard(st, dir = d, output_id = "T-1", save = FALSE))))
  one <- function(name, var, lv = NULL) {
    k <- ard$stat_name == name & ard$variable == var &
      vapply(ard$group1_level, function(g) identical(as.character(g), "Drug X"), NA)
    if (!is.null(lv)) k <- k & vapply(ard$variable_level, function(g) identical(as.character(g), lv), NA)
    unlist(ard$stat_fmt[k])
  }
  x <- paste(readLines(suppressWarnings(suppressMessages(tfl_run_output("T-1", dir = d))), warn = FALSE), collapse = "\n")
  list(ard = c(mean = one("mean", "AGE"), pct = one("p", "SEX", "F")),
       rtf = c(mean = grepl(paste0(rd_want$sas[["mean"]], " (0.45)"), x, fixed = TRUE) * 1 +
                 grepl(paste0(rd_want$r[["mean"]], " (0.45)"), x, fixed = TRUE) * 2,
               pct = grepl(paste0("(", rd_want$sas[["pct"]], ")"), x, fixed = TRUE) * 1 +
                 grepl(paste0("(", rd_want$r[["pct"]], ")"), x, fixed = TRUE) * 2))
}
# (rtf: 1 the sas value shown, 2 the r value shown)
rd_which <- c(sas = 1, r = 2)

test_that("SR0357: no rounding, no options.yml: the setup writes the default's options() and says why", {
  def <- tflspec:::.rounding_default()
  cards <- c(sas = "round-half-up", r = "round-to-even")
  said <- tfl_study_setup_code(tfl_read_study_spec(rd_study(def)))
  none <- tfl_study_setup_code(tfl_read_study_spec(rd_study()))
  nofile <- tfl_study_setup_code(tfl_read_study_spec(rd_study(options_file = FALSE)))
  line <- sprintf("options(rtfreporter.rounding = \"%s\", cards.round_type = \"%s\")", def, cards[[def]])
  expect_true(line %in% said)
  expect_true(line %in% none)
  expect_true(line %in% nofile)
  say <- grep("^# (the study sets no rounding|`rounding: sas`)", none, value = TRUE)
  expect_length(say, 2L)
  expect_match(say[1L], paste(def, "is used"), fixed = TRUE)
  expect_match(say[2L], "rounding: sas", fixed = TRUE)
  expect_length(grep("^# the study sets no rounding", said), 0L)
  # the options() line is the same as when the study says the default
  expect_identical(none[!none %in% say & !startsWith(none, "# the study's rounding")],
                   said[!startsWith(said, "# the study's rounding")])
  # the other one stays what it says
  other <- setdiff(c("sas", "r"), def)
  o <- tfl_study_setup_code(tfl_read_study_spec(rd_study(other)))
  expect_true(sprintf("options(rtfreporter.rounding = \"%s\", cards.round_type = \"%s\")", other, cards[[other]]) %in% o)
})

test_that("SR0357: an unknown rounding stops, naming sas and r", {
  e <- tryCatch(tfl_read_study_spec(rd_study("half-up")), error = conditionMessage)
  expect_match(e, "\"sas\" or \"r\"", fixed = TRUE)
  expect_error(tfl_study_rounding(tfl_read_study_spec(rd_study("sas")), "up"), "\"sas\" or \"r\"", fixed = TRUE)
})

test_that("SR0357: one table: 2.25 and 6.25 % in the ARD and the display, as the study's rounding says; none says the default", {
  skip_on_cran()
  skip_if_not_installed("haven")
  skip_if_not_installed("cards")
  skip_if_not_installed("rtfreporter")
  withr::local_options(rtfreporter.rounding = NULL, cards.round_type = NULL)
  def <- tflspec:::.rounding_default()
  expect_true(def %in% c("sas", "r"))
  cases <- list(none = def, sas = "sas", r = "r")
  for (k in names(cases)) {
    got <- rd_shown(rd_study(if (k == "none") NULL else k))
    want <- rd_want[[cases[[k]]]]
    expect_identical(unname(got$ard), unname(want), info = k)
    expect_identical(unname(got$rtf), rep(unname(rd_which[[cases[[k]]]]), 2L), info = k)
  }
  # (the session's option is put back)
  expect_null(getOption("rtfreporter.rounding"))
})

test_that("SR0357: the ARD program of a study with no rounding sets cards' option", {
  skip_if_not_installed("haven")
  d <- rd_study()
  code <- suppressWarnings(tfl_ard_code(tfl_read_study_spec(d), output_id = "T-1", save = FALSE, part = "setup"))
  want <- if (identical(tflspec:::.rounding_default(), "sas")) "round-half-up" else "round-to-even"
  expect_true(any(grepl(want, code, fixed = TRUE)))
})

test_that("SR0357: an ARD with significant digits leaves no study's rounding in the session", {
  skip_if_not_installed("haven")
  withr::local_options(rtfreporter.rounding = NULL, cards.round_type = NULL)
  d <- rd_study("sas")
  cat("  formats: {mean: 3s}\n", file = file.path(d, "spec", "outputs", "T-1.yml"), append = TRUE)
  st <- tfl_read_study_spec(d)
  # (the program sets it: its formats round by rtfreporter's option)
  code <- suppressWarnings(tfl_ard_code(st, output_id = "T-1", save = FALSE, part = "setup"))
  expect_true(any(grepl("rtfreporter.rounding = \"sas\"", code, fixed = TRUE)))
  suppressWarnings(suppressMessages(tfl_build_ard(st, dir = d, output_id = "T-1", save = FALSE)))
  expect_null(getOption("rtfreporter.rounding"))
  expect_null(getOption("cards.round_type"))
})
