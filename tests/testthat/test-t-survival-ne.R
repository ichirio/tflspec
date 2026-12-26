# The NE cells of t_survival over many small groups: no cell drops a number that is there (the cases of the
# median, quartiles, rates and hazard ratio are the ones a survfit or a Cox result has; a combination thought
# impossible would show here as a blank or a number missing from its cell).

test_that("SR1419, SR1429: over many small groups, each cell shows every number its ARD has, NE only where one is missing", {
  d <- ts_study()
  ts_many_groups(d, 120L)
  ts_report(d, "T-NEM", c("param: PFS", "by: TRT01P", "population: ITT", "ref_group: G001", "time_unit: days",
                          "stats: [median, quartiles, rate, hr]", "times: [3, 10, 40]"))
  r <- ts_build(d, "T-NEM")[[1L]]
  tab <- as.data.frame(rtfreporter::plan_apply(r$plan, "table"))
  groups <- setdiff(names(tab), c("group", "label", "row_label", "page"))
  expect_gt(length(groups), 100L)
  a <- r$ard
  # (the table aligns its cells with spaces: the text without them)
  clean <- function(x) gsub("[[:space:]\u00a0]+", "", x)
  fmt <- function(x, dec, scale = 1, high = FALSE) {
    x <- vapply(x, function(z) if (length(z)) as.numeric(z[[1L]]) else NA_real_, 0)
    ifelse(is.na(x) | (high & is.infinite(x)), "NE", formatC(x * scale, format = "f", digits = dec))
  }
  txt <- function(e, l, h, dec, scale = 1) paste0(fmt(e, dec, scale), " (", fmt(l, dec, scale), ", ", fmt(h, dec, scale, high = TRUE), ")")
  lv <- function(x) vapply(x, function(z) if (length(z)) as.character(z[[1L]]) else "", "")
  stat <- function(id, g, name, level = NULL) {
    k <- a$analysis_id == id & a$stat_name == name & lv(a$group1_level) == g
    if (!is.null(level)) k <- k & lv(a$variable_level) == level
    a$stat[k]
  }
  row_of <- function(pattern) which(grepl(pattern, tab[[intersect(c("label", "row_label"), names(tab))[1L]]], fixed = TRUE))[1L]
  rows <- list(med = list(row_of("Median"), "KM", "0.5", 1, 1), q1 = list(row_of("25th"), "KM", "0.25", 1, 1),
               q3 = list(row_of("75th"), "KM", "0.75", 1, 1), r3 = list(row_of("3 days"), "RATE", "3", 1, 100),
               r10 = list(row_of("10 days"), "RATE", "10", 1, 100), r40 = list(row_of("40 days"), "RATE", "40", 1, 100))
  n_cells <- 0L
  for (g in groups) for (nm in names(rows)) {
    x <- rows[[nm]]
    e <- stat(x[[2L]], g, "estimate", x[[3L]]); l <- stat(x[[2L]], g, "conf.low", x[[3L]]); h <- stat(x[[2L]], g, "conf.high", x[[3L]])
    want <- clean(txt(e, l, h, x[[4L]], x[[5L]]))
    # (a rate with nobody at risk and an estimate above 0: the group's last time was a censoring, NE (NE, NE))
    if (identical(x[[2L]], "RATE")) {
      nr <- as.numeric(unlist(stat("RATE", g, "n.risk", x[[3L]])))
      if (length(nr) && nr == 0 && !is.na(e[[1L]]) && as.numeric(e[[1L]][[1L]]) > 0) want <- "NE(NE,NE)"
    }
    expect_identical(clean(tab[[g]][x[[1L]]]), want, info = paste(g, nm))
    n_cells <- n_cells + 1L
  }
  hr <- row_of("HR")
  for (g in setdiff(groups, "G001")) {
    expect_identical(clean(tab[[g]][hr]),
                     clean(txt(stat("COX", g, "estimate"), stat("COX", g, "conf.low"), stat("COX", g, "conf.high"), 2L)), info = paste(g, "HR"))
    n_cells <- n_cells + 1L
  }
  expect_gt(n_cells, 800L)
  # (the cases were all met: a cell NE with a limit, an estimate with no limit, an upper limit left out)
  cells <- clean(unlist(tab[groups]))
  expect_true(any(grepl("^NE\\([0-9.]+,NE\\)$", cells)))
  expect_true(any(grepl("^[0-9.]+\\(NE,NE\\)$", cells)))
  expect_true(any(grepl("^[0-9.]+\\([0-9.]+,NE\\)$", cells)))
})
