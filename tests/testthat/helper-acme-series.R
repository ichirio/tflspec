# A company's series under a name of its own, `acme_v1`, for the tests that
# nothing of a study is taken from tflspec_v1: a copy of it with one value
# changed in every part file (`acme_shipped()`: the shipped values, none of
# which a study of the series may show).  Written into `root`/acme_v1.
acme_series <- function(root) {
  d <- file.path(root, "acme_v1")
  dir.create(root, recursive = TRUE, showWarnings = FALSE)
  file.copy(tfl_series_dir("tflspec_v1"), root, recursive = TRUE)
  file.rename(file.path(root, "tflspec_v1"), d)
  change <- function(file, from, to) {
    f <- file.path(d, file)
    x <- readLines(f, encoding = "UTF-8", warn = FALSE)
    stopifnot(any(grepl(from, x, fixed = TRUE)))
    writeLines(gsub(from, to, x, fixed = TRUE), f, useBytes = TRUE)
  }
  change("series.yml", "name: tflspec_v1", "name: acme_v1")
  change("series.yml", "conf_type: log-log", "conf_type: plain")
  change("series.yml", "label: Female", "label: Women")
  change("options.yml", "Sample Pharma", "Acme Pharma")
  change("code_templates.yml", "# this report's rows of the study ARD", "# Acme: the rows of the study ARD")
  change("setup_code.yml", "days_per_week <- 7", "days_per_week <- 8")
  change("templates/page_standard.yml", "font: Courier New", "font: Arial")
  change("templates/style_figure.yml", "key: \"base_size\", value: \"10\"", "key: \"base_size\", value: \"11\"")
  cat("# Acme's own\n", file = file.path(d, "R", "sample_shift_ard.R"), append = TRUE)
  m <- tfl_read_ard_methods(file.path(d, "ard_methods.yml"))
  m$defaults <- gsub("log-log", "plain", m$defaults, fixed = TRUE)
  m$defaults[m$method == "continuous"] <- "stat_label = everything() ~ list(mean = \"Acme mean\")"
  tfl_write_ard_methods(m, file.path(d, "ard_methods.yml"))
  s <- tfl_read_ard_statistics(file.path(d, "ard_statistics.yml"))
  s$fun[s$statistic == "se"] <- "function(x) 1000"
  s$fmt[s$statistic == "median" & s$kind == "continuous"] <- "xx.xxxx"
  tfl_write_ard_statistics(s, file.path(d, "ard_statistics.yml"))
  invisible(d)
}

acme_shipped <- function() {
  c("log-log", "Sample Pharma", "# this report's rows of the study ARD", "days_per_week <- 7",
    "Courier New")
}
