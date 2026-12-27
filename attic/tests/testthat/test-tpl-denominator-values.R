# Moved out of tests/testthat/test-tpl-denominator-values.R (attic).

test_that("ae_pt_freq and ae_max_grade take denominator, with its documentation", {
  doc <- function(nm) {
    a <- tfl_tpl_args(nm)
    a$doc[a$param == "denominator"]
  }
  for (tpl in names(dv_args)) {
    expect_true("denominator" %in% tfl_tpl_args(tpl)$param, info = tpl)
    expect_match(doc(tpl), "analysis data", fixed = TRUE, info = tpl)
    expect_match(doc(tpl), "\"data\"", fixed = TRUE, info = tpl)
  }
  expect_identical(doc("ae_pt_freq"), doc("hierarchical"))
  expect_identical(doc("ae_max_grade"), doc("hierarchical"))
})

test_that("numbers named by the values of by: the names, the numbers, the arms", {
  tpl <- "hierarchical"
  # no names, or a blank one
  expect_error(dv_expand(tpl, denominator = c(10, 8)),
               dv_msg(tpl, paste0("denominator: several numbers are named by the values of TRT01A, ",
                                  "c(\"Drug X\" = 60, \"Control\" = 55).")), fixed = TRUE)
  expect_error(dv_expand(tpl, denominator = stats::setNames(c(10, 8), c("Drug X", ""))),
               "several numbers are named by the values of TRT01A", fixed = TRUE)
  # a name twice
  expect_error(dv_expand(tpl, denominator = c("Drug X" = 10, "Drug X" = 8)),
               dv_msg(tpl, "denominator names \"Drug X\" twice."), fixed = TRUE)
  # the numbers
  expect_error(dv_expand(tpl, denominator = c("Drug X" = 10, Control = 0)),
               dv_msg(tpl, paste0("denominator: the numbers are the subjects of each column: ",
                                  "positive whole numbers.")), fixed = TRUE)
  expect_error(dv_expand(tpl, denominator = c("Drug X" = 10, Control = 7.5)),
               "positive whole numbers", fixed = TRUE)
  expect_error(dv_expand(tpl, denominator = "c(\"Drug X\" = 10, \"Control\" = 7.5)"),
               dv_msg(tpl, paste0("denominator \"c(\"Drug X\" = 10, \"Control\" = 7.5)\": numbers are ",
                                  "whole and each named by a value of TRT01A: ",
                                  "c(\"Drug X\" = 60, \"Control\" = 55).")), fixed = TRUE)
  # an arm missing, a name that is no arm (the code list of `by`)
  expect_error(dv_expand(tpl, denominator = c("Drug X" = 10)),
               dv_msg(tpl, paste0("denominator has no number for \"Control\", a value of TRT01A: ",
                                  "give one for each (Drug X, Control).")), fixed = TRUE)
  expect_error(dv_expand(tpl, denominator = c("Drug X" = 10, Control = 8, Placebo = 9)),
               dv_msg(tpl, "denominator names \"Placebo\", not a value of TRT01A (Drug X, Control)."),
               fixed = TRUE)
  # (a code list as the YAML holds it: rows of value / label)
  cl <- list(TRT01A = list(list(value = "Drug X", label = "Drug X (mg)"),
                           list(value = "Control", label = "Control")))
  expect_error(tfl_template_expand(tpl, c(list(population = "SAF", denominator = c("Drug X (mg)" = 10,
                                                                                    Control = 8)),
                                          ae_soc_args()),
                                   codelists = cl),
               "denominator names \"Drug X (mg)\", not a value of TRT01A (Drug X, Control).",
               fixed = TRUE)
  expect_silent(tfl_template_expand(tpl, c(list(population = "SAF", denominator = c("Drug X" = 10,
                                                                                     Control = 8)),
                                           ae_soc_args()),
                                    codelists = cl))
  # (no code list: the arms are the data's, which a template cannot see)
  expect_silent(tfl_template_expand(tpl, c(list(population = "SAF", denominator = c("Drug X" = 10)),
                                           ae_soc_args())))
})

# ---- header_n follows the denominator ----

dv_hdr <- function(x) {
  it <- Filter(function(i) identical(i$fn, "plan_col_header"), x$content)
  unlist(lapply(it[[1L]]$args$header, function(h) unlist(h$text)))
}
dv_why <- paste0("differs from the percentages' denominator; a header N apart from it ",
                 "is not supported yet: use header_n = \"denominator\" or \"none\".")

test_that("header_n: \"denominator\" is the denominator's N, \"none\" takes it away", {
  for (tpl in names(dv_args)) {
    for (v in list(20, c("Drug X" = 10, Control = 8), "adsl_itt", "adsl_part", "data")) {
      x <- dv_expand(tpl, denominator = v)
      expect_identical(dv_expand(tpl, denominator = v, header_n = "denominator"), x, info = tpl)
      expect_true(any(grepl("(N={n", dv_hdr(x), fixed = TRUE)), info = tpl)
      y <- dv_expand(tpl, denominator = v, header_n = "none")
      expect_false(any(grepl("N=", dv_hdr(y), fixed = TRUE)), info = tpl)
      expect_identical(y$ard, x$ard, info = tpl)
      # (the set and the tested subjects: only when they are the denominator)
      if (!identical(v, "data")) {
        expect_error(dv_expand(tpl, denominator = v, header_n = "tested"),
                     sprintf("%s: header_n = \"tested\" %s", tpl, dv_why), fixed = TRUE)
      }
      if (!identical(v, "adsl_sub")) {
        expect_error(dv_expand(tpl, denominator = v, header_n = "set"),
                     sprintf("%s: header_n = \"set\" %s", tpl, dv_why), fixed = TRUE)
      }
    }
    # the analysis set's own id is the set
    x <- dv_expand(tpl, denominator = "adsl_sub", header_n = "set")
    expect_identical(x, dv_expand(tpl), info = tpl)
    # "data" is the tested subjects
    x <- dv_expand(tpl, denominator = "data", header_n = "tested")
    expect_identical(x, dv_expand(tpl, denominator = "data"), info = tpl)
  }
  ch <- function(nm) tfl_tpl_args(nm)$doc[tfl_tpl_args(nm)$param == "header_n"]
  expect_identical(ch("ae_pt_freq"), ch("hierarchical"))
  expect_identical(ch("ae_max_grade"), ch("hierarchical"))
})

# ---- expansions ----

test_that("the default is the analysis set; the set's own id is the same expansion", {
  for (tpl in names(dv_args)) {
    x <- dv_expand(tpl)
    expect_true(all(vapply(dv_dens(x), identical, NA, "adsl_sub")), info = tpl)
    expect_identical(dv_expand(tpl, denominator = "adsl_sub"), x, info = tpl)
    expect_identical(dv_expand(tpl, denominator = NULL), x, info = tpl)
  }
})

test_that("a number is every column's N; a text of numbers is read as the numbers", {
  for (tpl in names(dv_args)) {
    x <- dv_expand(tpl, denominator = 20)
    expect_true(all(vapply(dv_dens(x), identical, NA, 20L)), info = tpl)
    expect_identical(dv_ids(x), dv_ids(dv_expand(tpl)), info = tpl)
    expect_identical(dv_expand(tpl, denominator = 20L), x, info = tpl)
    expect_identical(dv_expand(tpl, denominator = "20"), x, info = tpl)
  }
})

test_that("numbers named by the values of by: a vector, a YAML map, or its text", {
  v <- c("Drug X" = 10, Control = 8)
  w <- c("Drug X" = 10L, Control = 8L)
  for (tpl in names(dv_args)) {
    x <- dv_expand(tpl, denominator = v)
    expect_true(all(vapply(dv_dens(x), identical, NA, w)), info = tpl)
    expect_identical(dv_expand(tpl, denominator = as.list(v)), x, info = tpl)
    expect_identical(dv_expand(tpl, denominator = "c(\"Drug X\" = 10, \"Control\" = 8)"), x,
                     info = tpl)
    # (the order of the names is the user's)
    y <- dv_expand(tpl, denominator = v[2:1])
    expect_true(all(vapply(dv_dens(y), identical, NA, w[2:1])), info = tpl)
  }
})

test_that("\"data\" is the records' subjects: one analysis data of the set's subjects and arms", {
  for (tpl in names(dv_args)) {
    x <- dv_expand(tpl, denominator = "data")
    ids <- dv_ids(x)
    den <- grep("_den$", ids, value = TRUE)
    expect_length(den, 1L)
    d <- x$ard$analysis_data[[match(den, ids)]]
    expect_identical(as.character(d$code), sprintf("dplyr::distinct(%s, USUBJID, TRT01A)", d$from),
                     info = tpl)
    expect_true(all(vapply(dv_dens(x), identical, NA, den)), info = tpl)
  }
})

test_that("an analysis set's data id: the template makes it from ADSL, narrowed by subset", {
  for (tpl in names(dv_args)) {
    x <- dv_expand(tpl, denominator = "adsl_itt")
    ids <- dv_ids(x)
    expect_identical(ids[1:2], c("adsl_sub", "adsl_den"), info = tpl)
    d <- x$ard$analysis_data[[2L]]
    expect_identical(d$from, "ADSL", info = tpl)
    expect_identical(d$population, "ITT", info = tpl)
    expect_true(all(vapply(dv_dens(x), identical, NA, "adsl_den")), info = tpl)
    # (the subset narrows both sets)
    s <- dv_expand(tpl, denominator = "adsl_itt", subset = "SEX == \"F\"")
    for (k in 1:2) {
      expect_match(as.character(s$ard$analysis_data[[k]]$where), "SEX", fixed = TRUE, info = tpl)
    }
  }
  # (another report's own data: the report's `analysis:` makes it, so it is not added)
  x <- dv_expand("hierarchical", denominator = "adsl_part")
  expect_identical(dv_ids(x), dv_ids(dv_expand("hierarchical")))
  expect_identical(dv_dens(x)[[1L]], "adsl_part")
})

# ---- the refusals ----

test_that("a number that is not a positive whole number stops", {
  for (tpl in names(dv_args)) {
    for (v in list(0, -3, 2.5, NA_real_)) {
      expect_error(dv_expand(tpl, denominator = v),
                   dv_msg(tpl, sprintf(paste0("denominator = %s: a number is the subjects of every ",
                                              "column: a positive whole number."), format(v))),
                   fixed = TRUE, info = paste(tpl, v))
    }
  }
  expect_error(dv_expand("hierarchical", denominator = "0"),
               "hierarchical: denominator = 0: a number is the subjects of every column: a positive whole number.",
               fixed = TRUE)
})

test_that("anything else stops with the list of what denominator takes", {
  for (tpl in names(dv_args)) {
    for (v in list(TRUE, "Adsl", "adsl saf", character(), c("a", "b"), list(1, 2))) {
      expect_error(dv_expand(tpl, denominator = v), dv_all_msg(tpl), fixed = TRUE,
                   info = paste(tpl, deparse(v)))
    }
  }
  expect_error(dv_expand("hierarchical", denominator = "-5"), dv_all_msg("hierarchical"), fixed = TRUE)
})

test_that("an analysis data the report does not have stops, naming what it has", {
  dv_skip()
  s <- dv_study(withr::local_tempdir())
  o <- tfl_set_report_set(tfl_output("T-DV", "table",
                  template = list(name = "hierarchical", population = "SAF", hierarchy = c("AEBODSYS", "AEDECOD"),
                                                                  denominator = "adsl_zzz")), "SAF")
  st <- tfl_read_study_spec(s$dir)
  expect_error(tfl_resolve_output(o, st),
                 paste0("T-DV: template hierarchical: denominator \"adsl_zzz\" is not an analysis data ",
                        "of the report (adsl_sub, adae_sub). The template makes adsl_sub and, for another ",
                        "analysis set, adsl_<id> (the object adsl_den); the report's own come from its `analysis:`."),
                 fixed = TRUE)
  # (a number, "data", an analysis set of the study: no complaint)
  for (v in list(5, "data", "adsl_itt")) {
    o$template$args$denominator <- v
    expect_no_warning(tfl_resolve_output(o, st))
  }
})

test_that("hierarchical, ae_pt_freq: n, N and % of each denominator, and the header's N", {
  dv_skip()
  s <- dv_study(withr::local_tempdir())
  h <- dv_by_hand(s)
  own <- list(analysis_data = list(list(
    id = "adsl_female", from = "ADSL", population = "SAF",
    where = tfl_r("SEX == \"F\""))))
  # women of the safety set: Drug X 1, 2, 4; Control 7, 9, 10, 11
  fem <- c("Drug X" = 3L, Control = 4L)
  forms <- list(
    set = list(den = NULL, N = h$set),
    data = list(den = "data", N = h$tested),
    one = list(den = 20, N = c("Drug X" = 20L, Control = 20L)),
    vec = list(den = c("Drug X" = 10, Control = 8), N = c("Drug X" = 10L, Control = 8L)),
    itt = list(den = "adsl_itt", N = h$itt),
    own = list(den = "adsl_female", N = fem))
  for (tpl in c("hierarchical", "ae_pt_freq")) {
    for (nm in names(forms)) {
      f <- forms[[nm]]
      a <- c(if (!is.null(f$den)) list(denominator = f$den), if (tpl == "ae_pt_freq") list(overall = "Any TEAE"),
             if (tpl == "hierarchical") ae_soc_args())
      r <- dv_report(s, tpl, a, own = if (nm == "own") own)
      info <- paste(tpl, nm)
      # the header: each arm's N
      for (arm in h$arms) {
        expect_true(any(grepl(sprintf("%s (N=%d)", arm, f$N[[arm]]), r$header, fixed = TRUE)),
                    info = paste(info, arm, paste(r$header, collapse = " | ")))
      }
      for (arm in h$arms) {
        # a preferred term, and the any-event row (the sentinel)
        for (pt in c("Headache", "Nausea")) {
          c1 <- dv_cells(r$ard, "AEDECOD", pt, arm)
          expect_equal(c1[["n"]], h$cnt(pt = pt, arm = arm), info = paste(info, arm, pt))
          expect_equal(c1[["N"]], f$N[[arm]], info = paste(info, arm, pt))
          expect_equal(c1[["p"]], h$cnt(pt = pt, arm = arm) / f$N[[arm]], info = paste(info, arm, pt))
        }
        c2 <- dv_cells(r$ard, "..ard_hierarchical_overall..", "TRUE", arm)
        expect_equal(c2[["n"]], h$tested[[arm]], info = paste(info, arm, "any"))
        expect_equal(c2[["N"]], f$N[[arm]], info = paste(info, arm, "any"))
        expect_equal(c2[["p"]], h$tested[[arm]] / f$N[[arm]], info = paste(info, arm, "any"))
      }
    }
  }
})

test_that("hierarchical: a subset narrows the analysis sets the denominator reads", {
  dv_skip()
  s <- dv_study(withr::local_tempdir())
  h <- dv_by_hand(s)
  # the women are subjects 1, 2, 4 (Drug X) and 7, 9, 10, 11 (Control), all in the
  # safety set and in the ITT set
  sl <- s$adsl
  f <- sl[sl$SEX == "F", ]
  itt_f <- vapply(h$arms, function(a) sum(f$TRT01A == a), 0L)
  r <- dv_report(s, "hierarchical", ae_soc_args(denominator = "adsl_itt", subset = "SEX == \"F\""))
  for (arm in h$arms) {
    expect_true(any(grepl(sprintf("%s (N=%d)", arm, itt_f[[arm]]), r$header, fixed = TRUE)),
                info = paste(arm, paste(r$header, collapse = " | ")))
    c1 <- dv_cells(r$ard, "AEDECOD", "Headache", arm)
    expect_equal(c1[["N"]], itt_f[[arm]], info = arm)
    n <- length(unique(s$adae$USUBJID[s$adae$AEDECOD == "Headache" & s$adae$TRT01A == arm &
                                       s$adae$USUBJID %in% f$USUBJID & s$adae$SAFFL == "Y"]))
    expect_equal(c1[["n"]], n, info = arm)
  }
})

test_that("ae_max_grade: the subjects' highest grade over each denominator, and the header's N", {
  dv_skip()
  s <- dv_study(withr::local_tempdir())
  h <- dv_by_hand(s)
  forms <- list(
    set = list(den = NULL, N = h$set),
    data = list(den = "data", N = h$tested),
    one = list(den = 20, N = c("Drug X" = 20L, Control = 20L)),
    vec = list(den = c("Drug X" = 10, Control = 8), N = c("Drug X" = 10L, Control = 8L)),
    itt = list(den = "adsl_itt", N = h$itt))
  # by hand: a subject's highest severity of Headache: subject 2 SEVERE (mild, then
  # severe); subject 1 MILD (Drug X); subject 7 MODERATE (Control)
  top <- list("Drug X" = c(MILD = 1L, MODERATE = 0L, SEVERE = 1L),
              Control = c(MILD = 0L, MODERATE = 1L, SEVERE = 0L))
  for (nm in names(forms)) {
    f <- forms[[nm]]
    r <- dv_report(s, "ae_max_grade", c(if (!is.null(f$den)) list(denominator = f$den),
                                         list(grade_levels = c("MILD", "MODERATE", "SEVERE"))))
    for (arm in h$arms) {
      expect_true(any(grepl(sprintf("%s (N=%d)", arm, f$N[[arm]]), r$header, fixed = TRUE)),
                  info = paste(nm, arm, paste(r$header, collapse = " | ")))
      for (g in names(top[[arm]])) {
        if (top[[arm]][[g]] == 0L) next
        c1 <- dv_cells(r$ard, "AESEV", g, arm, analysis = "AE_MAX_PT", pt = "Headache")
        expect_equal(c1[["n"]], top[[arm]][[g]], info = paste(nm, arm, g))
        expect_equal(c1[["N"]], f$N[[arm]], info = paste(nm, arm, g))
        expect_equal(c1[["p"]], top[[arm]][[g]] / f$N[[arm]], info = paste(nm, arm, g))
      }
    }
  }
})

test_that("a named vector is a small data frame in the program; a number is a number", {
  dv_skip()
  s <- dv_study(withr::local_tempdir())
  f <- file.path(s$dir, "spec", "outputs", "T-DV.yml")
  code <- function(den) {
    tfl_write_output(tfl_set_report_set(tfl_output("T-DV", "table",
                                template = list(name = "hierarchical",
                                                population = "SAF", hierarchy = c("AEBODSYS", "AEDECOD"),
                                                            denominator = den)), "SAF"), f)
    st <- tfl_read_study_spec(s$dir)
    paste(suppressMessages(tfl_ard_code(st, output_id = "T-DV")), collapse = "\n")
  }
  expect_match(code(c("Drug X" = 10, Control = 8)),
               paste0("denominator = data.frame(TRT01A = rep(c(\"Drug X\", \"Control\"), c(10L, 8L)), ",
                      "USUBJID = seq_len(18L))"), fixed = TRUE)
  expect_match(code(20), "denominator = 20L", fixed = TRUE)
  expect_match(code("adsl_itt"), "denominator = adsl_den", fixed = TRUE)
  expect_match(code("adsl_itt"), "adsl_den <- filter(adsl, ITTFL == \"Y\")", fixed = TRUE)
})
