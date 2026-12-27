# A small study the review finds nothing wrong with: two tables (a
# demographics table and an adverse events table) and a listing.
# Each case of fixtures/review-cases.R changes one thing of it.
.rv_study <- function() {
  df <- function(...) data.frame(..., stringsAsFactors = FALSE)
  ard <- list(
    study = df(key = "id", value = "USUBJID"),
    datasets = df(dataset = c("ADSL", "ADAE"), level = "ADaM",
                  path = c("adsl.rds", "adae.rds"), derive = NA),
    populations = df(population_id = "SAF", dataset = "ADSL",
                     where = 'SAFFL == "Y"', derive = NA),
    analysis_data = df(
      output_id = c("T-1", "T-2", "T-2"),
      data_id = c("adsl_sub", "adsl_sub", "adae_sub"),
      from = c("ADSL", "ADSL", "ADAE"),
      population_id = c("SAF", "SAF", NA),
      subjects_in = c(NA, NA, "adsl_sub"),
      where = c(NA, NA, 'TRTEMFL == "Y"')),
    analyses = df(
      output_id = c("T-1", "T-1", "T-1", "T-2", "T-2"),
      analysis_id = c("BIGN", "AGE", "SEX", "BIGN", "TEAE"),
      method = c("categorical", "continuous", "categorical", "categorical",
                 "hierarchical"),
      data = c("adsl_sub", "adsl_sub", "adsl_sub", "adsl_sub", "adae_sub"),
      by = c(NA, "TRT01A", "TRT01A", NA, "TRT01A"),
      variables = c("TRT01A", "AGE", "SEX", "TRT01A", "AEBODSYS | AEDECOD"),
      statistics = c(NA, "N | mean | sd", "n | p", NA, NA),
      denominator = c(NA, NA, NA, NA, "adsl_sub")))
  spec <- list(
    tables = df(output_id = c("T-1", "T-2"), cols = "TRT01A",
                rows = c("group = variable", "group1 = AEBODSYS | label = AEDECOD")),
    variables = df(output_id = "T-1", variable = c("AGE", "SEX"),
                   label = c("Age (years)", "Sex, n (%)")),
    codelists = df(output_id = c("T-1", "T-1", "T-1", "T-1"),
                   variable = c("TRT01A", "TRT01A", "SEX", "SEX"),
                   value = c("Drug", "Placebo", "F", "M"), order = c(1, 2, 1, 2)),
    cells = df(output_id = c("T-1", "T-1", NA),
               variable = c("continuous", "continuous", NA),
               row = c("n", "Mean (SD)", NA),
               template = c("{N}", "{mean} ({sd})", "{n} ({p:.1f%})")),
    digits = df(output_id = "T-1", variable = NA, statistic = c("mean", "sd"),
                digits = c(1, 2)))
  listings <- list(
    listings = df(output_id = "L-1", dataset = "ADAE", where = 'AESEV == "SEVERE"',
                  sort = "USUBJID"),
    listing_cols = df(output_id = c("L-1", "L-1"), vars = c("USUBJID", "AEDECOD"),
                      label = c("Subject", "Preferred term")))
  list(spec = spec, ard = ard, listings = listings)
}

# the review of a study
.rv_review <- function(s, ...) tfl_review_spec(s$spec, s$ard, s$listings, ...)
