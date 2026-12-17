# The study helpers a figure reads an ARD with (#293): ard_value(),
# ard_stats(), ard_fingerprint() -- base R, as the generated programs call
# them, on a cards ARD as a table's ARD program saves it.

helper_env <- function() {
  e <- new.env()
  sys.source(system.file("helpers", "study_helpers.R", package = "tflspec"), envir = e)
  e
}

km_ard <- function() {
  skip_if_not_installed("cardx")
  skip_if_not_installed("survival")
  d <- data.frame(time = c(5, 8, 12, 20, 25, 3, 9, 15, 30, 40),
                  status = c(1, 1, 0, 1, 0, 1, 0, 1, 1, 0),
                  ARM = rep(c("A", "B"), each = 5))
  fit <- survival::survfit(survival::Surv(time, status) ~ ARM, data = d)
  a <- cards::bind_ard(cardx::ard_survival_survfit(fit, probs = 0.5),
                       cardx::ard_survival_survfit(fit, times = c(0, 10, 20)),
                       .quiet = TRUE)
  a <- cards::apply_fmt_fun(a)
  dplyr::mutate(a, output_id = "T-1", analysis_id = "KM", .before = 1L)
}

test_that("ard_value() gives one statistic: its text, its value, or stops", {
  e <- helper_env()
  a <- km_ard()
  est <- unlist(a$stat[a$variable == "prob" & a$stat_name == "estimate" &
                         vapply(a$group1_level, as.character, "") == "A"])
  expect_identical(e$ard_value(a, "KM", "prob", "estimate", ARM = "A", level = 0.5),
                   unlist(a$stat_fmt[a$variable == "prob" & a$stat_name == "estimate" &
                                       vapply(a$group1_level, as.character, "") == "A"]))
  # with digits: the study's rounding, as a table cell "{estimate:.1f}"
  expect_identical(e$ard_value(a, "KM", "prob", "estimate", ARM = "A", level = 0.5, digits = 1),
                   sprintf("%.1f", rtfreporter::round_num(est, 1)))
  # no group: a row each, so not one
  expect_error(e$ard_value(a, "KM", "prob", "estimate", level = 0.5), "2 rows .* not one")
  expect_error(e$ard_value(a, "KM", "prob", "estimate", ARM = "C", level = 0.5), "0 rows")
  # a missing value: `na`
  a$stat[a$variable == "prob" & a$stat_name == "conf.high"] <- list(NA_real_)
  expect_identical(e$ard_value(a, "KM", "prob", "conf.high", ARM = "B", level = 0.5), "NE")
  expect_identical(e$ard_value(a, "KM", "prob", "conf.high", ARM = "B", level = 0.5, na = "-"), "-")
})

test_that("fmt_num() rounds by the study's rule, as a table cell does", {
  e <- helper_env()
  withr::local_options(rtfreporter.rounding = "sas")
  expect_identical(e$fmt_num(0.125, 2), "0.13")
  expect_identical(e$fmt_num(120.5, 0), "121")
  expect_identical(e$fmt_num(c(2.675, NA, -0.125), 2), c("2.68", "NE", "-0.13"))
  expect_identical(e$fmt_num(NA, 1, na = "-"), "-")
  expect_identical(e$fmt_num("1.25", 1), "1.3")
  withr::local_options(rtfreporter.rounding = "r")
  expect_identical(e$fmt_num(0.125, 2), "0.12")
  expect_identical(e$fmt_num(120.5, 0), "120")
  expect_identical(e$fmt_num(NA_real_, 2), "NE")
})

test_that("fmt_pvalue(): <0.001, else 3 decimals by the study's rounding", {
  e <- helper_env()
  withr::local_options(rtfreporter.rounding = "sas")
  expect_identical(e$fmt_pvalue(c(0.0004, 0.0125, 0.5, NA)),
                   c("<0.001", "0.013", "0.500", NA))
  expect_identical(e$fmt_pvalue(0.0125, na = "NE"), "0.013")
})

test_that("ard_stats() gives statistics as a data frame, a row per group and level", {
  e <- helper_env()
  a <- km_ard()
  nr <- e$ard_stats(a, "KM", "time", "n.risk", by = "ARM")
  expect_identical(names(nr), c("ARM", "time", "n.risk"))
  expect_identical(as.character(nr$ARM), rep(c("A", "B"), each = 3))
  expect_identical(nr$time, rep(c(0, 10, 20), 2))
  expect_identical(nr$n.risk[nr$time == 0], c(5, 5))
  two <- e$ard_stats(a, "KM", "time", c("estimate", "conf.low"))
  expect_identical(names(two), c("ARM", "time", "estimate", "conf.low"))
  expect_error(e$ard_stats(a, "KM", stats = "nope"), "no rows")
})

test_that("ard_stats() keeps the order of a factor's levels; levels that are numbers stay text", {
  e <- helper_env()
  d <- data.frame(ARM = factor(c("X", "X", "C", "C"), levels = c("X", "C")),
                  DAY = factor(c(10, 2, 10, 2), levels = c(2, 10)), AVAL = 1:4)
  a <- cards::ard_summary(d, by = c(ARM, DAY), variables = AVAL)
  a$analysis_id <- "A"
  s <- e$ard_stats(a, "A", "AVAL", "mean", by = c("ARM", "DAY"))
  expect_identical(levels(s$ARM), c("X", "C"))
  expect_setequal(as.numeric(s$DAY), c(2, 10))
})

test_that("ard_fingerprint() reads the report's record (output/ard/report/<id>.csv)", {
  e <- helper_env()
  withr::local_dir(withr::local_tempdir())
  expect_identical(e$ard_fingerprint("T-1"), "")
  dir.create("output/ard/report", recursive = TRUE)
  utils::write.csv(data.frame(output_id = "T-1", definition = "abc"),
                   "output/ard/report/T-1.csv", row.names = FALSE)
  utils::write.csv(data.frame(output_id = "T-2", definition = ""),
                   "output/ard/report/T-2.csv", row.names = FALSE)
  expect_identical(e$ard_fingerprint("T-1"), "abc")
  expect_identical(e$ard_fingerprint("T-2"), "")
  expect_identical(e$ard_fingerprint("T-3"), "")
})

test_that("read_ard() gives a report's own ARD file, or stops naming the ARD program", {
  e <- helper_env()
  withr::local_dir(withr::local_tempdir())
  # no file yet
  expect_error(e$read_ard("T-1"),
               "There is no ARD of T-1 (output/ard/report/T-1.rds): run programs/ard/T-1.R first.",
               fixed = TRUE)
  ard <- data.frame(output_id = "T-1", analysis_id = "A",
                    stat_name = c("n", "p"), stat = c(1, 0.5))
  dir.create("output/ard/report", recursive = TRUE)
  saveRDS(ard, "output/ard/report/T-1.rds")
  got <- e$read_ard("T-1")
  expect_identical(got, ard)
  # a file with no rows stops, as the generated reads do (the file's and the
  # program's names made from the id as tflplanner makes them)
  saveRDS(ard[0, ], "output/ard/report/T_3.rds")
  expect_error(e$read_ard("T 3"),
               "The ARD of T 3 has no rows: run programs/ard/T_3.R first.",
               fixed = TRUE)
  expect_error(e$read_ard(c("T-1", "T-2")), "one output id")
})

test_that("save_ard() writes the report's own file and record, collect_ard() the study's", {
  e <- helper_env()
  withr::local_dir(withr::local_tempdir())
  a1 <- data.frame(output_id = "T-1", analysis_id = "A", stat_name = "n", stat = 1)
  a2 <- data.frame(output_id = "T-2", analysis_id = "B", stat_name = c("n", "p"), stat = c(2, 0.5))
  a0 <- data.frame(output_id = "T-0", analysis_id = "C", stat_name = "n", stat = 3)
  utils::capture.output({
    e$save_ard(a2, "T-2", definition = "d2")
    e$save_ard(a1, "T-1", definition = "d1")
    e$save_ard(a0, "T-0", definition = "d0")
  })
  expect_identical(sort(list.files("output/ard/report")),
                   c("T-0.csv", "T-0.rds", "T-1.csv", "T-1.rds", "T-2.csv", "T-2.rds"))
  # no shared file is written by a report
  expect_false(file.exists("output/ard/ard.rds"))
  expect_false(file.exists("output/ard/ard_status.csv"))
  expect_identical(readRDS("output/ard/report/T-2.rds"), a2)
  expect_identical(e$ard_fingerprint("T-2"), "d2")
  rec <- utils::read.csv("output/ard/report/T-2.csv", colClasses = "character")
  expect_identical(rec$rows, "2")
  # a failed ARD program's record (the runner's): an error, no definition
  utils::write.csv(data.frame(output_id = "T-9", definition = "", built = "x", rows = "",
                              error = "failed"),
                   "output/ard/report/T-9.csv", row.names = FALSE)
  # the study ARD: `ids` first, in their order, then the other files
  out <- utils::capture.output(ard <- e$collect_ard(c("T-1", "T-2")))
  expect_match(out, "3 report(s), 4 rows into output/ard/ard.rds", fixed = TRUE)
  expect_identical(ard, dplyr::bind_rows(a1, a2, a0))
  expect_identical(readRDS("output/ard/ard.rds"), ard)
  st <- utils::read.csv("output/ard/ard_status.csv", colClasses = "character")
  expect_identical(st$output_id, c("T-1", "T-2", "T-0", "T-9"))
  expect_identical(st$definition, c("d1", "d2", "d0", ""))
  expect_identical(st$error, c("", "", "", "failed"))
  # the reports' files are left as they are
  expect_true(file.exists("output/ard/report/T-1.rds"))
})

test_that("a figure's ARD pieces: the code reads `ard`, the checks look in it", {
  a <- km_ard()
  d <- tfl_fig_design(
    data = list(list(step = "read", dataset = "ADTTE"),
                list(step = "survfit", name = "fit", time = "AVAL", censor = "CNSR", by = "ARM"),
                list(step = "ard_stats", name = "nr", analysis_id = "KM", variable = "time",
                     stats = "n.risk", by = "ARM")),
    plot = list(colour_by = "ARM"),
    layers = list(list(layer = "km_curve"),
                  list(layer = "ard_number", analysis_id = "KM", variable = "prob", level = 0.5,
                       stat = "estimate", group = "ARM = A", label = "Median (A): {value}")))
  code <- tfl_fig_design_code(d, "F-1", setup = TRUE, save = FALSE, name = "plot")
  expect_true(attr(code, "ard"))
  expect_false(attr(tfl_fig_design_code(tfl_fig_template("km_simple", group = "TRT01P"), setup = TRUE), "ard"))
  expect_true("nr <- ard_stats(ard, \"KM\", variable = \"time\", stats = \"n.risk\", by = \"ARM\")" %in% code)
  # the number's text in the data part, under a name the plot uses
  i <- which(code == "ard_label_1 <- paste0(")
  expect_length(i, 1L)
  expect_identical(code[i + 1:3], c("  \"Median (A): \",",
    "  ard_value(ard, \"KM\", \"prob\", \"estimate\", ARM = \"A\", level = 0.5)", ")"))
  expect_true(any(grepl("label = ard_label_1", code, fixed = TRUE)))
  # a script of its own says it needs the ARD
  expect_true(any(startsWith(tfl_fig_design_code(d, "F-1"), "# Input ARD: ard")))
  expect_identical(nrow(tfl_check_fig_design(d, ard = a)), 0L)
  # the group as a YAML map is the same
  d2 <- d
  d2$layers[[2]]$group <- list(ARM = "A")
  expect_identical(tfl_fig_design_code(d2, "F-1"), tfl_fig_design_code(d, "F-1"))
  bad <- d
  bad$layers[[2]]$group <- "ARM = Z"
  bad$data[[3]]$analysis_id <- "HR"
  p <- tfl_check_fig_design(bad, ard = a)
  expect_identical(p$field, c("analysis_id", "group"))
  expect_match(p$problem[1], "no analysis HR in the ARD")
  expect_match(p$problem[2], "no ARM = Z")
  # no ARD given: not checked
  expect_identical(nrow(tfl_check_fig_design(bad)), 0L)
})

test_that("the ARD pieces run: the figure prints the number the ARD has", {
  skip_if_not_installed("ggsurvfit")
  a <- km_ard()
  e <- helper_env()
  e$ard <- a
  e$adtte <- data.frame(AVAL = c(5, 8, 12, 20, 25, 3, 9, 15, 30, 40),
                        CNSR = 1 - c(1, 1, 0, 1, 0, 1, 0, 1, 1, 0),
                        ARM = rep(c("A", "B"), each = 5))
  d <- tfl_fig_design(
    data = list(list(step = "read", dataset = "ADTTE"),
                list(step = "survfit", name = "fit", time = "AVAL", censor = "CNSR", by = "ARM")),
    plot = list(colour_by = "ARM"),
    layers = list(list(layer = "km_curve"),
                  list(layer = "ard_number", analysis_id = "KM", variable = "prob", level = 0.5,
                       stat = "estimate", group = "ARM = B", label = "Median (B): {value}")))
  code <- tfl_fig_design_code(d, "F-1", save = FALSE)
  suppressMessages(eval(parse(text = code), envir = e))
  b <- ggplot2::ggplot_build(e$fig)
  labels <- unlist(lapply(b$data, function(x) x$label))
  expect_true(paste0("Median (B): ", e$ard_value(a, "KM", "prob", "estimate", ARM = "B", level = 0.5)) %in% labels)
})

test_that("an ard_number's label names other statistics of its address", {
  a <- km_ard()
  l <- list(layer = "ard_number", analysis_id = "KM", variable = "prob", level = 0.5,
            stat = "estimate", group = "ARM = A",
            label = "Median {value} (95% CI {conf.low}, {conf.high})", digits = 1)
  d <- tfl_fig_design(
    data = list(list(step = "read", dataset = "ADTTE"),
                list(step = "survfit", name = "fit", time = "AVAL", censor = "CNSR", by = "ARM")),
    plot = list(colour_by = "ARM"),
    layers = list(list(layer = "km_curve"), l))
  code <- tfl_fig_design_code(d, "F-1", setup = TRUE, save = FALSE, name = "plot")
  # a text and a number a line, in the data part
  i <- which(code == "ard_label_1 <- paste0(")
  expect_length(i, 1L)
  expect_identical(code[i + 1L], "  \"Median \",")
  expect_match(code[i + 2L], "^  ard_value[(]ard, \"KM\", \"prob\", \"estimate\"")
  expect_identical(code[i + 3L], "  \" (95% CI \",")
  expect_match(code[i + 4L], "^  ard_value[(]ard, \"KM\", \"prob\", \"conf.low\"")
  expect_match(code[i + 6L], "^  ard_value[(]ard, \"KM\", \"prob\", \"conf.high\"")
  expect_identical(code[i + 7:8], c("  \")\"", ")"))
  expect_identical(nrow(tfl_check_fig_design(d, ard = a)), 0L)
  expect_identical(.ard_label_stats(l), c("estimate", "conf.low", "conf.high"))
  # a statistic the address does not have, named in the label
  d$layers[[2]]$label <- "{value} ({conf.lo})"
  p <- tfl_check_fig_design(d, ard = a)
  expect_match(p$problem, "no statistic conf.lo")
  # no placeholder: the number alone; one: as before
  d$layers[[2]]$label <- "the median"
  expect_true(any(grepl("ard_label_1 <- ard_value(ard, \"KM\", \"prob\", \"estimate\"",
                        tfl_fig_design_code(d, "F-1"), fixed = TRUE)))
  # the number drawn is the ARD's
  skip_if_not_installed("ggsurvfit")
  e <- helper_env()
  e$ard <- a
  e$adtte <- data.frame(AVAL = c(5, 8, 12, 20, 25, 3, 9, 15, 30, 40),
                        CNSR = 1 - c(1, 1, 0, 1, 0, 1, 0, 1, 1, 0),
                        ARM = rep(c("A", "B"), each = 5))
  d$layers[[2]]$label <- "Median {value} (95% CI {conf.low}, {conf.high})"
  suppressMessages(eval(parse(text = tfl_fig_design_code(d, "F-1", save = FALSE)), envir = e))
  labels <- unlist(lapply(ggplot2::ggplot_build(e$fig)$data, function(x) x$label))
  want <- paste0("Median ", e$ard_value(a, "KM", "prob", "estimate", ARM = "A", level = 0.5, digits = 1),
                 " (95% CI ", e$ard_value(a, "KM", "prob", "conf.low", ARM = "A", level = 0.5, digits = 1),
                 ", ", e$ard_value(a, "KM", "prob", "conf.high", ARM = "A", level = 0.5, digits = 1), ")")
  expect_true(want %in% labels)
})

test_that("drop_empty_groups(): a group with N = 0 and nothing else loses its rows", {
  e <- new.env()
  sys.source(system.file("helpers", "study_helpers.R", package = "tflspec"), envir = e)
  ard <- data.frame(group1 = "AVISIT", group1_level = I(list("BASELINE", "BASELINE", "WEEK 2", "WEEK 2")),
                    variable = "CHG", stat_name = c("N", "mean", "N", "mean"),
                    stat = I(list(0, NA_real_, 12, 1.5)), stringsAsFactors = FALSE)
  r <- e$drop_empty_groups(ard)
  expect_identical(unlist(r$group1_level), c("WEEK 2", "WEEK 2"))
  expect_identical(nrow(e$drop_empty_groups(ard[0L, ])), 0L)
  no_group <- data.frame(variable = "AGE", stat_name = "N", stat = I(list(0)))
  expect_identical(nrow(e$drop_empty_groups(no_group)), 1L)
})

test_that("keep_min_pct(): the terms of a percentage of subjects or more, in any / all / the Total column", {
  skip_if_not_installed("cards")
  e <- helper_env()
  saf <- adsl[adsl$SAFFL == "Y", ]
  ae <- adae[adae$SAFFL == "Y" & adae$TRTEMFL == "Y", ]
  stack <- function(...) cards::ard_stack_hierarchical(ae, variables = c(AEBODSYS, AEDECOD), ...,
                                                      denominator = saf, id = USUBJID, over_variables = TRUE)
  # (the arms' ARD with the Total column bound under it, as a template's program makes it)
  ard <- dplyr::bind_rows(stack(by = TRT01A), stack())
  lv <- function(x) vapply(x, function(v) if (length(v)) as.character(v[[1L]]) else NA_character_, "")
  # a term's percentage in each column: the Total's rows have no `by` group
  # (the term's SOC is group1), an arm's have TRT01A as group1 (its SOC group2)
  pct <- function(by) {
    r <- ard[ard$variable %in% "AEDECOD" & ard$stat_name == "p" &
               (ard$group1 %in% "TRT01A") == by, ]
    split(unlist(r$stat), lv(r$variable_level))
  }
  arm <- pct(TRUE)
  tot <- pct(FALSE)
  pts <- function(x) sort(unique(lv(x$variable_level[x$variable %in% "AEDECOD"])))
  soc <- function(x) sort(unique(lv(x$variable_level[x$variable %in% "AEBODSYS"])))
  expect_gt(length(arm), 10L)
  for (pct_ in c(5, 20, 40)) {
    p <- pct_ / 100
    k_any <- e$keep_min_pct(ard, pct_)
    expect_identical(pts(k_any), sort(names(arm)[vapply(arm, function(v) any(v >= p), NA)]))
    expect_identical(pts(e$keep_min_pct(ard, pct_, "all")),
                     sort(names(arm)[vapply(arm, function(v) all(v >= p), NA)]))
    expect_identical(pts(e$keep_min_pct(ard, pct_, "total")),
                     sort(names(tot)[vapply(tot, function(v) v >= p, NA)]))
  }
  # a term keeps its rows in every column, the Total's too; what is not a term stays
  k <- e$keep_min_pct(ard, 20)
  kept <- pts(k)
  expect_gt(nrow(k[k$variable %in% "AEDECOD" & !k$group1 %in% "TRT01A", ]), 0L)
  expect_identical(sum(k$variable %in% "AEDECOD"), sum(ard$variable %in% "AEDECOD" &
    lv(ard$variable_level) %in% kept))
  expect_identical(sum(!k$context %in% "hierarchical" | startsWith(k$variable, "..")),
                   sum(!ard$context %in% "hierarchical" | startsWith(ard$variable, "..")))
  # a SOC stays when a term below it passes (not on its own percentage)
  under <- k$variable %in% "AEDECOD" & k$group1 %in% "TRT01A"
  expect_identical(soc(k), sort(unique(lv(k$group2_level[under]))))
  r <- ard[ard$variable %in% "AEBODSYS" & ard$stat_name == "p" & ard$group1 %in% "TRT01A", ]
  soc_arm <- split(unlist(r$stat), lv(r$variable_level))
  own <- names(soc_arm)[vapply(soc_arm, function(v) any(v >= 0.2), NA)]
  expect_gt(length(setdiff(own, soc(k))), 0L)
  # "total" on an ARD with no Total column stops, naming the way out;
  # no records, nothing to drop
  expect_error(e$keep_min_pct(stack(by = TRT01A), 5, "total"), "Total column.*\"any\"")
  expect_identical(e$keep_min_pct(ard[0L, ], 5), ard[0L, ])
})

test_that("set_levels() makes a factor of the codes: no labels, and a data made from another keeps them", {
  e <- new.env()
  sys.source(system.file("helpers", "study_helpers.R", package = "tflspec"), envir = e)
  cl <- c(LOW = "Low", NORMAL = "Normal", HIGH = "High")
  d <- data.frame(WORST = c("HIGH", "LOW", NA), stringsAsFactors = FALSE)
  once <- e$set_levels(d, WORST = cl)
  expect_identical(levels(once$WORST), c("LOW", "NORMAL", "HIGH"))
  expect_identical(as.character(once$WORST), c("HIGH", "LOW", NA))
  twice <- e$set_levels(once, WORST = cl)
  expect_identical(twice$WORST, once$WORST)
  # a list without names: the values themselves; a narrowed list: its levels only
  expect_identical(levels(e$set_levels(d, WORST = names(cl))$WORST), c("LOW", "NORMAL", "HIGH"))
  expect_identical(levels(e$set_levels(d, WORST = cl[c("LOW", "HIGH")])$WORST), c("LOW", "HIGH"))
  # a label is no code: it stops
  expect_error(e$set_levels(data.frame(WORST = "High"), WORST = cl), "WORST has values its code list does not")
  expect_error(e$set_levels(data.frame(WORST = "Mid"), WORST = cl), "WORST has values its code list does not")
})

test_that("set_levels(): a blank text value is missing, not a value the list lacks; an unknown one still stops", {
  e <- new.env()
  sys.source(system.file("helpers", "study_helpers.R", package = "tflspec"), envir = e)
  cl <- c(LOW = "Low", NORMAL = "Normal", HIGH = "High")
  d <- data.frame(WORST = c("HIGH", "", NA, "  ", "LOW"), stringsAsFactors = FALSE)
  r <- e$set_levels(d, WORST = cl)
  expect_identical(levels(r$WORST), c("LOW", "NORMAL", "HIGH"))
  expect_identical(is.na(r$WORST), c(FALSE, TRUE, TRUE, TRUE, FALSE))
  expect_identical(as.character(r$WORST[c(1L, 5L)]), c("HIGH", "LOW"))
  expect_error(e$set_levels(data.frame(WORST = c("", "Mid")), WORST = cl),
               "WORST has values its code list does not: \"Mid\"", fixed = TRUE)
  # a factor with the codes already still works, its blank staying missing
  f <- e$set_levels(r, WORST = cl)
  expect_identical(f$WORST, r$WORST)
})

test_that("tag_ard() refuses what is not a cards ARD (a custom analysis's plain data frame)", {
  e <- new.env()
  sys.source(system.file("helpers", "study_helpers.R", package = "tflspec"), envir = e)
  expect_error(e$tag_ard(data.frame(AEBODSYS = "x", p.value = 0.5), "T", "FISHER"),
               "analysis FISHER: its code must return a cards ARD.*columns AEBODSYS, p.value")
  expect_error(e$tag_ard(0.5, "T", "FISHER"), "an object of class numeric")
  ok <- e$tag_ard(data.frame(variable = "x", stat_name = "n", stat = 1), "T", "A")
  expect_identical(ok$output_id, "T")
})

test_that("save_ard(): a file it cannot replace stops it before its record says built", {
  # the shipped text has the check
  expect_true(any(grepl("if (!file.rename(tmp, f)) {", tfl_helpers_code(), fixed = TRUE)))
  e <- helper_env()
  withr::local_dir(withr::local_tempdir())
  a1 <- data.frame(output_id = "T-1", stat = 1)
  expect_output(e$save_ard(a1, "T-1", sources = NULL), "T-1: 1 rows into")
  f <- e$report_ard_file("T-1")
  expect_identical(readRDS(f), a1)
  # the file open in another program (Windows): file.rename() gives FALSE
  e$file.rename <- function(from, to) FALSE
  a2 <- data.frame(output_id = "T-1", stat = 2)
  expect_error(e$save_ard(a2, "T-1", sources = NULL), "could not be written")
  # the report's ARD file as it was
  expect_identical(readRDS(f), a1)
})

# fictional time-to-event records, one parameter
tte_data <- function(aval, unit) {
  data.frame(USUBJID = sprintf("S-%02d", seq_along(aval)), PARAMCD = "OS",
             AVAL = aval, AVALU = unit, CNSR = c(0, 1, 2)[seq_along(aval)])
}

test_that("tte_time() converts AVAL from its AVALU to the unit asked for", {
  e <- helper_env()
  d <- e$tte_time(tte_data(c(1, 2, 0.5), "MONTHS"), "days")
  expect_equal(d$AVAL, c(1, 2, 0.5) * 30.4375)
  expect_identical(d$AVALU, rep("DAYS", 3))
  # the other columns as they were (CNSR is not touched)
  expect_identical(d$CNSR, c(0, 1, 2))
  expect_identical(d$USUBJID, c("S-01", "S-02", "S-03"))
  m <- e$tte_time(tte_data(c(30.4375, 365.25), "DAYS"), "months")
  expect_equal(m$AVAL, c(1, 12))
  expect_identical(m$AVALU, c("MONTHS", "MONTHS"))
  expect_equal(e$tte_time(tte_data(c(14, 7), "DAYS"), "weeks")$AVAL, c(2, 1))
  expect_equal(e$tte_time(tte_data(2, "WEEKS"), "days")$AVAL, 14)
  expect_equal(e$tte_time(tte_data(c(12, 6), "MONTHS"), "years")$AVAL, c(1, 0.5))
  expect_equal(e$tte_time(tte_data(1, "YEARS"), "days")$AVAL, 365.25)
  # the unit asked for in any case; the same unit leaves AVAL as it is
  i <- tte_data(c(5L, 9L), "DAYS")
  expect_identical(e$tte_time(i, "DAYS")$AVAL, c(5L, 9L))
  expect_identical(e$tte_time(i)$AVALU, c("DAYS", "DAYS"))
})

test_that("tte_time(): AVALU in any case, none is DAYS, an empty data passes", {
  e <- helper_env()
  low <- e$tte_time(tte_data(c(1, 3), c("months", "Months")), "days")
  expect_equal(low$AVAL, c(1, 3) * 30.4375)
  expect_identical(low$AVALU, c("DAYS", "DAYS"))
  f <- tte_data(2, "MONTHS")
  f$AVALU <- factor(f$AVALU)
  expect_equal(e$tte_time(f)$AVAL, 2 * 30.4375)
  # no AVALU column: the times are days
  no <- tte_data(c(61, 30), "DAYS")
  no$AVALU <- NULL
  r <- e$tte_time(no, "weeks")
  expect_equal(r$AVAL, c(61, 30) / 7)
  expect_identical(r$AVALU, c("WEEKS", "WEEKS"))
  # an empty data: as it is, whatever its unit column
  empty <- tte_data(c(1, 2), c("DAYS", "MONTHS"))[0, ]
  expect_identical(e$tte_time(empty, "months"), empty)
})

test_that("tte_time() stops on two units, an unknown or a missing unit", {
  e <- helper_env()
  expect_error(e$tte_time(tte_data(c(1, 30), c("MONTHS", "DAYS"))),
               "two or more units (AVALU DAYS, MONTHS)", fixed = TRUE)
  expect_error(e$tte_time(tte_data(c(1, 30), c("MONTHS", "HOURS"))),
               "AVALU HOURS is not DAYS, WEEKS, MONTHS or YEARS", fixed = TRUE)
  expect_error(e$tte_time(tte_data(c(1, 30), c("MONTHS", NA))),
               "AVALU is missing on 1 record(s)", fixed = TRUE)
  expect_error(e$tte_time(tte_data(c(1, 30), c("", " "))),
               "AVALU is missing on 2 record(s)", fixed = TRUE)
  expect_error(e$tte_time(data.frame(AVALU = "DAYS")), "the data has no AVAL", fixed = TRUE)
  for (u in list("hours", NA_character_, c("days", "months"), character())) {
    expect_error(e$tte_time(tte_data(1, "DAYS"), u),
                 "the unit must be one of days, weeks, months, years", info = toString(u))
  }
})

test_that("tte_time(): the study's days_per_* win; else tfl_time_unit_days()", {
  e <- helper_env()
  one <- function(unit) e$tte_time(tte_data(1, unit), "days")$AVAL
  d <- tfl_time_unit_days()
  expect_identical(c(days_per_week = one("WEEKS"), days_per_month = one("MONTHS"),
                     days_per_year = one("YEARS")), d)
  # the study's setup sets one: it is used, the others stay
  e$days_per_month <- 30
  expect_identical(one("MONTHS"), 30)
  expect_identical(e$tte_time(tte_data(60, "DAYS"), "months")$AVAL, 2)
  expect_identical(one("YEARS"), d[["days_per_year"]])
  # a function of that name is not a number of days
  e$days_per_week <- function() 5
  expect_identical(one("WEEKS"), d[["days_per_week"]])
})

test_that(".tte_surv() writes the event as CNSR == 0, and the method help says it", {
  expect_identical(tflspec:::.tte_surv("AVAL", "CNSR"), "survival::Surv(AVAL, CNSR == 0)")
  expect_identical(tflspec:::.tte_surv("time", "cens"), "survival::Surv(time, cens == 0)")
  m <- tfl_ard_methods()
  note <- m$note[m$method %in% c("km", "logrank", "regression", "km_diff")]
  expect_length(note, 4L)
  expect_true(all(grepl("survival::Surv(AVAL, CNSR == 0)", note, fixed = TRUE)))
  expect_false(any(grepl("1 - CNSR", m$note, fixed = TRUE)))
  # the helper is one a program calls by name
  expect_true("tte_time" %in% tflspec:::.ard_helper_names)
})

test_that("ard_event_count(): a nested count's records by group and level; a record with no value of a level is not counted", {
  skip_if_not_installed("cards")
  e <- .helpers_env()
  pop <- data.frame(USUBJID = as.character(1:4), ARM = c("A", "A", "B", "B"))
  ae <- data.frame(USUBJID = c("1", "1", "2", "3", "3"), ARM = c("A", "A", "A", "B", "B"),
                   SOC = c("S1", "S1", "S2", "S1", "S1"), PT = c("P1", "P1", "P2", "P1", NA))
  ard <- suppressMessages(cards::ard_stack_hierarchical(
    ae, variables = c(SOC, PT), by = ARM, denominator = pop, id = USUBJID, over_variables = TRUE))
  x <- as.data.frame(e$ard_event_count(ard, ae))
  one <- function(v) vapply(v, function(i) if (length(i) && !is.na(i[[1L]])) as.character(i[[1L]]) else "", "")
  ev <- x[x$stat_name == "n_event", ]
  key <- paste(one(ev$group1_level), ev$variable, one(ev$variable_level))
  n <- stats::setNames(as.integer(unlist(ev$stat)), key)
  expect_identical(n[["A SOC S1"]], 2L)
  expect_identical(n[["B PT P1"]], 1L)
  expect_identical(n[["B SOC S1"]], 1L)
  expect_identical(unname(n[grepl("overall", key)]), c(3L, 1L))
  # nothing else changes
  expect_identical(nrow(x) - nrow(ev), nrow(ard))
  expect_false(any(ev$variable %in% "ARM"))
})
