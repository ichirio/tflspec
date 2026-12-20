# Moved out of tests/testthat/test-tpl-denominator-values2.R (attic).

d2_flag_dens <- function(x) lapply(x$ard$analyses[-1L], function(a) a$denominator)

# ---- summary, demog, disposition: expansions ----

test_that("summary family: no denominator is the analysis set, passed explicitly; the parameter has its documentation", {
  for (tpl in c("summary", "disposition")) {
    x <- d2_expand(tpl)
    cat <- d2_an(x, if (tpl == "disposition") "DISP" else "CAT")
    # (canon 1.38: the analysis set, not cards' "column")
    expect_identical(cat$denominator, "adsl_sub", info = tpl)
    expect_identical(d2_expand(tpl, denominator = NULL), x, info = tpl)
    a <- tfl_tpl_args(tpl)
    expect_true("denominator" %in% a$param, info = tpl)
    expect_match(a$doc[a$param == "denominator"], "analysis data", fixed = TRUE, info = tpl)
    expect_match(a$doc[a$param == "denominator"], "not moved", fixed = TRUE, info = tpl)
  }
  doc <- function(nm) {
    a <- tfl_tpl_args(nm)
    a$doc[a$param == "denominator"]
  }
  # (demog and stf_t02_demog have none: their percentages are over the analysis set)
  expect_false("denominator" %in% tfl_tpl_args("demog")$param)
  expect_false("denominator" %in% tfl_tpl_args("stf_t02_demog")$param)
  expect_error(d2_expand("demog", denominator = 20), "there is no `denominator` parameter")
  # ("data" is for ae_overview and the stack templates, not here)
  expect_false(grepl("\"data\"", doc("summary"), fixed = TRUE))
  expect_false(grepl("\"data\"", doc("disposition"), fixed = TRUE))
  expect_match(doc("summary"), "not for `total` = TRUE", fixed = TRUE)
})

# ---- summary family: refusals ----

test_that("summary family: \"data\" on ADSL, a stack by arm, no categorical", {
  for (tpl in c("summary", "disposition")) {
    expect_error(d2_expand(tpl, denominator = "data"),
                 sprintf(paste0("%s: denominator = \"data\" is for a `data` other than ADSL (the ",
                                "subjects with a record kept): ADSL is already one row a subject, the ",
                                "analysis set. Leave it out, or give a number, numbers named by the ",
                                "values of TRT01A, or an analysis data's id (adsl_sub counts every ",
                                "subject of the set)."), tpl), fixed = TRUE, info = tpl)
  }
  expect_error(tfl_template_expand("summary", list(population = "SAF", by = "TRT01A", continuous = "AGE",
                                                    denominator = 20)),
               paste0("summary: denominator is the base of the categorical variables' percentages, ",
                      "and the table has none: give `categorical`, or leave denominator out."),
               fixed = TRUE)
})

# ---- ae_overview: expansions ----

test_that("ae_overview: the default is the analysis set; each form goes to every flag", {
  x <- d2_expand("ae_overview")
  # (passed explicitly, canon 1.38)
  expect_true(all(vapply(d2_flag_dens(x), identical, NA, "adsl_sub")))
  expect_identical(d2_expand("ae_overview", denominator = "adsl_sub"), x)
  expect_identical(d2_expand("ae_overview", denominator = NULL), x)
  a <- tfl_tpl_args("ae_overview")
  expect_identical(a$doc[a$param == "denominator"], tfl_tpl_args("hierarchical")$doc[
    tfl_tpl_args("hierarchical")$param == "denominator"])
  one <- d2_expand("ae_overview", denominator = 20)
  expect_true(all(vapply(d2_flag_dens(one), identical, NA, 20L)))
  expect_identical(d2_ids(one), d2_ids(x))
  expect_identical(d2_expand("ae_overview", denominator = "20"), one)
  v <- d2_expand("ae_overview", denominator = c("Drug X" = 10, Control = 8))
  expect_true(all(vapply(d2_flag_dens(v), identical, NA, c("Drug X" = 10L, Control = 8L))))
  # (the header N is the same BIGN on the set)
  expect_identical(d2_an(one, "BIGN"), d2_an(x, "BIGN"))
  expect_identical(d2_an(v, "BIGN"), d2_an(x, "BIGN"))
  # another analysis set, narrowed by subset
  i <- d2_expand("ae_overview", denominator = "adsl_itt", subset = "SEX == \"F\"")
  expect_identical(d2_ids(i)[1:3], c("adsl_sub", "adsl_den", "adae_sub"))
  expect_true(all(vapply(d2_flag_dens(i), identical, NA, "adsl_den")))
  expect_identical(i$ard$analysis_data[[2L]]$population, "ITT")
  for (k in 1:2) expect_match(as.character(i$ard$analysis_data[[k]]$where), "SEX", fixed = TRUE)
  # a report's own analysis data
  p <- d2_expand("ae_overview", denominator = "adsl_part")
  expect_identical(d2_ids(p), d2_ids(x))
  expect_true(all(vapply(d2_flag_dens(p), identical, NA, "adsl_part")))
  # "data": the subjects with an event kept
  d <- d2_expand("ae_overview", denominator = "data")
  expect_identical(d2_ids(d), c("adsl_sub", "adae_sub", "adae_den"))
  expect_identical(as.character(d$ard$analysis_data[[3L]]$code),
                   "dplyr::distinct(adae_sub, USUBJID, TRT01A)")
  expect_true(all(vapply(d2_flag_dens(d), identical, NA, "adae_den")))
})

test_that("ae_overview: header_n \"denominator\" counts the arms' N from the data of the percentages", {
  gn <- function(...) d2_an(d2_expand("ae_overview", ...), "BIGN")$data
  # (header_n \"set\", the default: the analysis set whatever the denominator is)
  for (v in list(NULL, 20, c("Drug X" = 10, Control = 8), "adsl_itt", "data")) {
    expect_identical(gn(denominator = v), "adsl_sub")
    expect_identical(gn(denominator = v, header_n = "set"), "adsl_sub")
  }
  expect_identical(gn(header_n = "denominator"), "adsl_sub")
  expect_identical(gn(denominator = "adsl_sub", header_n = "denominator"), "adsl_sub")
  expect_identical(gn(denominator = "adsl_itt", header_n = "denominator"), "adsl_den")
  expect_identical(gn(denominator = "adsl_part", header_n = "denominator"), "adsl_part")
  expect_identical(gn(denominator = "data", header_n = "denominator"), "adae_den")
  # "none": no N, the denominator as it is
  n <- d2_expand("ae_overview", denominator = "data", header_n = "none")
  expect_false("BIGN" %in% vapply(n$ard$analyses, function(a) a$id, ""))
  expect_true(all(vapply(d2_flag_dens(d2_expand("ae_overview", denominator = 20, header_n = "none")),
                         identical, NA, 20L)))
  # a number has no data to count from
  for (v in list(20, c("Drug X" = 10, Control = 8))) {
    expect_error(d2_expand("ae_overview", denominator = v, header_n = "denominator"),
                 paste0("ae_overview: header_n = \"denominator\" with a denominator that is a number ",
                        "has no data to count the arms' N from: use header_n = \"set\" or \"none\", ",
                        "or give the denominator as an analysis data."), fixed = TRUE)
  }
  ch <- tfl_tpl_args("ae_overview")
  expect_match(ch$doc[ch$param == "header_n"], "not with a number", fixed = TRUE)
})

# ---- orr: no denominator (the rate row has none) ----

test_that("orr has no denominator parameter", {
  expect_false("denominator" %in% tfl_tpl_args("orr")$param)
  expect_error(d2_expand("orr", denominator = "adsl_itt"), "no parameter 'denominator'", fixed = TRUE)
})

# ---- a number with a Total column ----

test_that("a single number with total = TRUE stops; numbers by arm and a data id do not", {
  hier <- list(hierarchy = c("AEBODSYS", "AEDECOD"))
  for (tpl in c("summary", "hierarchical")) {
    a <- c(list(population = "SAF", total = TRUE),
           if (tpl == "summary") list(by = "TRT01A", categorical = "SEX"),
           if (tpl == "hierarchical") hier)
    ex <- function(den) tfl_template_expand(tpl, c(a, list(denominator = den)), codelists = d2_codelists,
                                            population = d2_pops)
    for (v in list(20, "20")) {
      expect_error(ex(v), sprintf(paste0("%s: denominator = 20 with total = TRUE: one number is each ",
                                         "arm's N and would be the Total column's too; give numbers ",
                                         "named by the values of TRT01A (the Total column is their sum), ",
                                         "or an analysis data's id."), tpl), fixed = TRUE, info = tpl)
    }
    expect_silent(ex(c("Drug X" = 10, Control = 8)))
    expect_silent(ex("adsl_itt"))
    # (without a Total column the number is fine)
    if (tpl %in% c("summary", "hierarchical")) {
      a$total <- FALSE
      expect_silent(ex(20))
    }
  }
})
