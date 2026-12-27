# Moved out of tests/testthat/test-tpl-lab-abnormal.R (attic).

# lab_abnormal: subjects with laboratory values in abnormal categories, n/N (%)

# (the sample ADLB has no PARAMN: the parameters by name)
la_args <- list(population = "SAF", levels = c("LOW", "HIGH"), where = "ONTRTFL == \"Y\"",
                param_order = NULL)
la_tab <- function(p) {
  t <- as.data.frame(suppressMessages(rtfreporter::plan_apply(p, "table")))
  t[] <- lapply(t, function(v) if (is.factor(v)) as.character(v) else v)
  t
}
la_skip <- function() {
  skip_if_not_installed("cards")
  skip_if_not_installed("dplyr")
}


# the ARD as the study's program makes it: the records kept, the N (the
# subjects with a value of the parameter) and each subject once a category
la_ard <- function(x, lb = adlb) {
  eval(parse(text = tfl_helpers_code()))  # reorder_by()
  saf <- adsl[adsl$SAFFL == "Y", ]
  d <- x$ard$analysis_data
  adlb_sub <- lb[lb$USUBJID %in% saf$USUBJID, ]
  if (length(d[[2L]]$where)) adlb_sub <- adlb_sub[eval(parse(text = d[[2L]]$where), adlb_sub), ]
  adlb_sub <- eval(parse(text = sprintf("dplyr::mutate(adlb_sub, %s)", d[[2L]]$derive)))
  adlb_n <- eval(parse(text = d[[3L]]$code))
  adlb_cat <- if (length(d) == 5L) {
    adlb_worst <- eval(parse(text = d[[4L]]$code))
    eval(parse(text = d[[5L]]$code))
  } else {
    v <- adlb_sub[eval(parse(text = d[[4L]]$where), adlb_sub), ]
    v <- eval(parse(text = sprintf("dplyr::mutate(v, %s)", d[[4L]]$derive)))
    dplyr::distinct(v, USUBJID, TRT01A, PARAM, ANRIND)
  }
  ct <- rlang::sym(x$ard$analyses[[2L]]$variables)
  cards::bind_ard(
    cards::ard_tabulate(saf, variables = TRT01A),
    cards::ard_tabulate(adlb_cat, by = c(TRT01A, PARAM), variables = !!ct,
                        denominator = adlb_n))
}
# a small criterion: ALT and AST above 1, 1.1 and 1.2 x ULN (levels 1-3)
la_crit <- function() {
  lb <- adlb
  r <- lb$AVAL / lb$ANRHI
  lb$MCRIT1ML <- ifelse(r > 1.2, "3", ifelse(r > 1.1, "2", ifelse(r > 1, "1", "0")))
  lb
}
# the subjects of an arm and a parameter in a level (at or above it: cumulative)
la_count <- function(lb, param, arm, keep) {
  saf <- adsl$USUBJID[adsl$SAFFL == "Y"]
  r <- lb[lb$USUBJID %in% saf & lb$PARAM == param & lb$TRT01A == arm, ]
  c(n = length(unique(r$USUBJID[keep(r)])), N = length(unique(r$USUBJID)))
}

test_that("expanded: the records kept, the N's data, each subject once a category", {
  x <- tfl_template_expand("lab_abnormal", la_args)
  d <- x$ard$analysis_data
  expect_identical(vapply(d, `[[`, "", "id"),
                   c("adsl_sub", "adlb_sub", "adlb_n", "adlb_cat"))
  expect_identical(as.character(d[[2L]]$where), "ONTRTFL == \"Y\"")
  expect_identical(d[[3L]]$code, "dplyr::distinct(adlb_sub, USUBJID, TRT01A, PARAM)")
  expect_identical(as.character(d[[4L]]$where), "ANRIND %in% c(\"LOW\", \"HIGH\")")
  expect_identical(d[[4L]]$distinct, "USUBJID | TRT01A | PARAM | ANRIND")
  an <- x$ard$analyses[[2L]]
  expect_identical(an$denominator, "adlb_n")
  expect_identical(an$by, c("TRT01A", "PARAM"))
  # the parameters, baseline normal: the records kept
  y <- tfl_template_expand("lab_abnormal", c(la_args[-3L], list(
    params = c("ALT", "AST"), baseline_normal = TRUE)))
  expect_identical(as.character(y$ard$analysis_data[[2L]]$where),
                   "PARAMCD %in% c(\"ALT\", \"AST\") & BNRIND == \"NORMAL\"")
  # cumulative: the worst level, then every level up to it
  z <- tfl_template_expand("lab_abnormal", list(population = "SAF", category = "MCRIT1ML",
                                                levels = c("1", "2", "3"), cumulative = TRUE))
  expect_identical(vapply(z$ard$analysis_data, `[[`, "", "id")[4:5],
                   c("adlb_worst", "adlb_cat"))
  expect_match(z$ard$analysis_data[[4L]]$code, "max(match(MCRIT1ML, c(\"1\", \"2\", \"3\")))",
               fixed = TRUE)
  expect_error(tfl_template_expand("lab_abnormal", list(population = "SAF", cumulative = TRUE)),
               "needs `levels`")
})

test_that("LOW / HIGH: n/N (%), N the subjects with a value of the parameter", {
  la_skip()
  x <- tfl_template_expand("lab_abnormal", la_args)
  t <- la_tab(do.call(tpl_lab_abnormal, c(list(la_ard(x)), la_args)))
  expect_identical(names(t), c("group", "label", "Drug X", "Control"))
  expect_identical(unique(t$label), c("LOW", "HIGH"))
  alt <- "Alanine Aminotransferase (U/L)"
  k <- la_count(adlb[adlb$ONTRTFL == "Y", ], alt, "Drug X", function(r) r$ANRIND == "HIGH")
  expect_identical(t[["Drug X"]][t$group == alt & t$label == "HIGH"],
                   sprintf("%d/%d (%.1f)", k[["n"]], k[["N"]], 100 * k[["n"]] / k[["N"]]))
})

test_that("a parameter with no subject in any category: its rows, 0/N (0.0)", {
  la_skip()
  lb <- adlb
  lb$ANRIND[lb$PARAMCD == "BILI"] <- "NORMAL"
  x <- tfl_template_expand("lab_abnormal", la_args)
  expect_identical(as.character(x$ard$analysis_data[[2L]]$derive), "PARAM = factor(PARAM)")
  t <- la_tab(do.call(tpl_lab_abnormal, c(list(la_ard(x, lb)), la_args)))
  bili <- t[t$group == "Bilirubin (umol/L)", ]
  expect_identical(bili$label, c("LOW", "HIGH"))
  k <- la_count(lb[lb$ONTRTFL == "Y", ], "Bilirubin (umol/L)", "Drug X", function(r) FALSE)
  expect_identical(bili[["Drug X"]], rep(sprintf("0/%d (0.0)", k[["N"]]), 2L))
  expect_length(unique(t$group), 6L)
})

test_that("the parameters in PARAMN's order (param_order), not by name", {
  la_skip()
  x0 <- tfl_template_expand("lab_abnormal", list(population = "SAF"))
  expect_identical(as.character(x0$ard$analysis_data[[2L]]$derive),
                   "PARAM = reorder_by(PARAM, PARAMN)")
  lb <- adlb
  # PLAT first, ALT last: the reverse of the names' order
  ord <- c(PLAT = 1, NEUT = 2, HGB = 3, BILI = 4, AST = 5, ALT = 6)
  lb$PARAMN <- unname(ord[lb$PARAMCD])
  a <- la_args[names(la_args) != "param_order"]
  x <- tfl_template_expand("lab_abnormal", a)
  t <- la_tab(do.call(tpl_lab_abnormal, c(list(la_ard(x, lb)), a)))
  expect_identical(unique(t$group)[c(1L, 6L)],
                   c("Platelets (10^9/L)", "Alanine Aminotransferase (U/L)"))
})

test_that("cumulative: a subject in every level up to their worst", {
  la_skip()
  a <- list(population = "SAF", category = "MCRIT1ML", levels = c("1", "2", "3"),
            cumulative = TRUE, params = c("ALT", "AST"), param_order = NULL)
  lb <- la_crit()
  x <- tfl_template_expand("lab_abnormal", a)
  t <- la_tab(do.call(tpl_lab_abnormal, c(list(la_ard(x, lb)), a)))
  ast <- "Aspartate Aminotransferase (U/L)"
  for (lev in 1:3) {
    k <- la_count(lb, ast, "Control", function(r) r$MCRIT1ML %in% as.character(lev:3))
    expect_identical(t$Control[t$group == ast & t$label == as.character(lev)],
                     sprintf("%d/%d (%.1f)", k[["n"]], k[["N"]], 100 * k[["n"]] / k[["N"]]),
                     info = lev)
  }
})

test_that("baseline normal: n and N of the subjects normal at baseline", {
  la_skip()
  a <- c(la_args, list(baseline_normal = TRUE))
  x <- tfl_template_expand("lab_abnormal", a)
  t <- la_tab(do.call(tpl_lab_abnormal, c(list(la_ard(x)), a)))
  hgb <- "Hemoglobin (g/L)"
  lb <- adlb[adlb$ONTRTFL == "Y" & adlb$BNRIND == "NORMAL", ]
  k <- la_count(lb, hgb, "Drug X", function(r) r$ANRIND == "LOW")
  expect_identical(t[["Drug X"]][t$group == hgb & t$label == "LOW"],
                   sprintf("%d/%d (%.1f)", k[["n"]], k[["N"]], 100 * k[["n"]] / k[["N"]]))
  k0 <- la_count(adlb[adlb$ONTRTFL == "Y", ], hgb, "Drug X", function(r) r$ANRIND == "LOW")
  expect_lt(k[["N"]], k0[["N"]])
})

test_that("A (the call) = B (the items as the report's content)", {
  la_skip()
  cum <- list(population = "SAF", category = "MCRIT1ML", levels = c("1", "2", "3"),
              cumulative = TRUE, param_order = NULL)
  for (a in list(la_args, cum)) {
    x <- tfl_template_expand("lab_abnormal", a)
    ard <- la_ard(x, la_crit())
    ta <- la_tab(do.call(tpl_lab_abnormal, c(list(ard), a)))
    b <- suppressMessages(spec_content_run(spec_output("table", "T-1", content = x$content),
                                          rtfreporter::normalize_ard(ard)))
    expect_identical(la_tab(b), ta, info = a$category)
  }
})

test_that("the RTF: the heading, the arm and its N, a parameter over its categories", {
  la_skip()
  x <- tfl_template_expand("lab_abnormal", la_args)
  p <- do.call(tpl_lab_abnormal, c(list(la_ard(x)), la_args))
  f <- tempfile(fileext = ".rtf")
  on.exit(unlink(f))
  suppressWarnings(suppressMessages(rtfreporter::generate_rtfreport(
    rtfreporter::rtf_tables(rtfreporter::rtf_document(), rtfreporter::plan_apply(p)), f)))
  r <- paste(readLines(f), collapse = "\n")
  n <- sum(adsl$SAFFL == "Y" & adsl$TRT01A == "Control")
  expect_match(r, sprintf("Control\\line (N=%d)", n), fixed = TRUE)
  expect_match(r, "Parameter / Category", fixed = TRUE)
})

test_that("a where with | keeps its brackets: only the selected parameters' records", {
  w <- "ONTRTFL == \"Y\" | ABLFL == \"Y\""
  x <- tfl_template_expand("lab_abnormal", list(population = "SAF", levels = c("LOW", "HIGH"),
                                                params = "ALT", where = w, baseline_normal = TRUE,
                                                param_order = NULL))
  wh <- as.character(x$ard$analysis_data[[2L]]$where)
  expect_identical(wh, paste0("(", w, ") & PARAMCD %in% c(\"ALT\") & BNRIND == \"NORMAL\""))
  kept <- adlb[eval(parse(text = wh), adlb), ]
  expect_gt(nrow(kept), 0L)
  expect_identical(unique(kept$PARAMCD), "ALT")
  expect_identical(unique(kept$BNRIND), "NORMAL")
})

test_that("in a study: the ARD program runs, the table from its ARD", {
  skip_on_cran()
  la_skip()
  skip_if_not_installed("haven")
  d <- tempfile()
  on.exit(unlink(d, recursive = TRUE))
  dir.create(file.path(d, "adam"), recursive = TRUE)
  for (x in c("adsl", "adlb")) {
    haven::write_xpt(tflspec:::.ai_chr(getExportedValue("tflspec", x)),
                     file.path(d, "adam", paste0(x, ".xpt")))
  }
  .test_study_init(d, adam = "adam", study_id = "LA-1")
  copy_series_templates(d, series = "tflspec_v1")
  o <- tfl_set_report_set(tfl_output("T-9-3", "table", label = "Laboratory abnormalities", template = c(list(name = "lab_abnormal"), la_args)), "SAF")
  tfl_write_output(o, file.path(d, "spec", "outputs", "T-9-3.yml"))
  st <- tfl_read_study_spec(d)
  ard <- suppressMessages(tfl_build_ard(st, output_id = "T-9-3", dir = d, save = FALSE))
  expect_true(nrow(ard) > 0L)
  ro <- tfl_resolve_output(tfl_read_output(file.path(d, "spec", "outputs", "T-9-3.yml")), st)
  t <- la_tab(suppressMessages(tfl_content_run(ro, ard)))
  expect_true(nrow(t) > 0L)
  expect_identical(unique(t$label), c("LOW", "HIGH"))
  expect_length(unique(t$group), 6L)
})
