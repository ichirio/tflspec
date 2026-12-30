# tflspec_v1/f_rate_plot (spec 3-28, SR1045-SR1083, SR1248): the percentage of
# subjects of each group beside the risk difference, a row a term.  The sample
# data (fictional) only; the numbers by hand from adae and adsl.

rp_skip <- function() {
  skip_on_cran()
  skip_if_not_installed("haven")
  skip_if_not_installed("cards")
  skip_if_not_installed("ratesci")
  skip_if_not_installed("patchwork")
  skip_if_not_installed("rtfreporter")
}

rp_study <- function(d) {
  dir.create(file.path(d, "adam"), recursive = TRUE)
  for (x in c("adsl", "adae")) {
    haven::write_xpt(tflspec:::.ai_chr(getExportedValue("tflspec", x)), file.path(d, "adam", paste0(x, ".xpt")))
  }
  .test_study_init(d, adam = "adam", study_id = "RP-1")
  copy_series_templates(d, series = "tflspec_v1", dir = test_path("fixtures", "twin", "series"))
  d
}

# A report of f_rate_plot (or of another template, `name`); its ARD
rp_ard_of <- function(d, id, tpl, name = "f_rate_plot", kind = "figure") {
  f <- file.path(d, "spec", "outputs", paste0(id, ".yml"))
  writeLines(c(paste0("id: ", id), paste0("kind: ", kind), "label: X", "template:",
               paste0("  name: tflspec_v1/", name), "  population: SAF", "  by: TRT01A", tpl,
               "data:", "  - id: rec_sub", "    where: !r TRTEMFL == \"Y\""), f)
  invisible(copy_series_templates(d, series = "tflspec_v1"))
  st <- tfl_read_study_spec(d)
  tfl_write_output(tfl_template_to_spec(tfl_read_output(f), st), f)
  st <- tfl_read_study_spec(d)
  as.data.frame(suppressMessages(suppressWarnings(tfl_build_ard(st, dir = d, output_id = id, save = FALSE))))
}

rp_arms <- c("  ref_group: Control", "  compare: [Drug X]")

# one stat of the ARD rows of an analysis, by term and group
rp_stat <- function(a, id, term, arm, s, by = "variable_level") {
  v <- function(x) vapply(x, function(z) if (length(z)) as.character(z[[1L]]) else NA_character_, "")
  i <- a$analysis_id == id & v(a[[by]]) == term & v(a$group1_level) %in% arm & a$stat_name == s
  as.numeric(a$stat[[which(i)[1L]]])
}

# the rows, by hand: the subjects of the safety set with a TEAE of the term
rp_hand <- function(var, term, arm) {
  adsl <- tflspec::adsl[tflspec::adsl$SAFFL %in% "Y" & tflspec::adsl$TRT01A %in% arm, ]
  ae <- tflspec::adae[tflspec::adae$TRTEMFL %in% "Y" & tflspec::adae[[var]] %in% term &
                        tflspec::adae$USUBJID %in% adsl$USUBJID, ]
  c(n = length(unique(ae$USUBJID)), N = nrow(adsl))
}

# Newcombe's hybrid score interval of a difference of two proportions
rp_newcombe <- function(x1, n1, x2, n2, z = stats::qnorm(0.975)) {
  w <- function(x, n) {
    p <- x / n
    ctr <- (p + z^2 / (2 * n)) / (1 + z^2 / n)
    h <- z * sqrt(p * (1 - p) / n + z^2 / (4 * n^2)) / (1 + z^2 / n)
    c(p = p, lo = ctr - h, hi = ctr + h)
  }
  a <- w(x1, n1)
  b <- w(x2, n2)
  d <- a[["p"]] - b[["p"]]
  c(estimate = d, low = d - sqrt((a[["p"]] - a[["lo"]])^2 + (b[["hi"]] - b[["p"]])^2),
    high = d + sqrt((a[["hi"]] - a[["p"]])^2 + (b[["p"]] - b[["lo"]])^2))
}

rp_runs <- local({
  cache <- NULL
  function() {
    if (is.null(cache)) {
      d <- rp_study(file.path(tempdir(), "rp-study"))
      cache <<- list(d = d,
                     rv = rp_ard_of(d, "RP-1", c(rp_arms, "  row_var: AEDECOD")),
                     th = rp_ard_of(d, "TH-1", c("  from: ADAE", "  hierarchy: [AEDECOD]", "  any_row: false",
                                                 "  ref_group: Control", "  compare: [Drug X]"),
                                    name = "t_hierarchy", kind = "table"),
                     ev = rp_ard_of(d, "RP-2", c(rp_arms, "  events:",
                                                 "    - {id: ANY, label: Any TEAE, where: !r TRTEMFL == \"Y\"}",
                                                 "    - {id: SER, label: Serious, where: !r AESER == \"Y\"}",
                                                 "    - {id: NONE, label: None, where: !r AEDECOD == \"Nothing\"}")),
                     te = rp_ard_of(d, "TE-1", c("  from: ADAE", "  events:",
                                                 "    - {id: ANY, label: Any TEAE, where: !r TRTEMFL == \"Y\"}",
                                                 "    - {id: SER, label: Serious, where: !r AESER == \"Y\"}"),
                                    name = "t_event", kind = "table"))
    }
    cache
  }
})

# a small ARD by hand: rate rows of `terms`, and the differences `rd` (a row
# a term: estimate, conf.low, conf.high in proportions; NA rows for none)
rp_fake <- function(terms, n1, n2, rd, N = c(10, 10)) {
  arms <- c("Drug X", "Control")
  bign <- do.call(rbind, lapply(1:2, function(k) data.frame(
    analysis_id = "BIGN", group1 = NA_character_, group1_level = NA_character_, variable = "TRT01A",
    variable_level = arms[k], stat_name = "n", stat = N[k], stringsAsFactors = FALSE)))
  rate <- do.call(rbind, lapply(seq_along(terms), function(i) do.call(rbind, lapply(1:2, function(k) {
    n <- c(n1[i], n2[i])[k]
    data.frame(analysis_id = "RATE", group1 = "TRT01A", group1_level = arms[k], variable = "AEDECOD",
               variable_level = terms[i], stat_name = c("n", "N", "p"), stat = c(n, N[k], n / N[k]),
               stringsAsFactors = FALSE)
  }))))
  diff <- do.call(rbind, lapply(seq_along(terms), function(i) data.frame(
    analysis_id = "RD_RATE", group1 = NA_character_, group1_level = NA_character_, variable = "AEDECOD",
    variable_level = terms[i], stat_name = c("estimate", "conf.low", "conf.high"),
    stat = unlist(rd[i, c("estimate", "conf.low", "conf.high")]), stringsAsFactors = FALSE)))
  rbind(bign, rate, diff)
}
rp_rd <- function(est) data.frame(estimate = est, conf.low = est - 0.1, conf.high = est + 0.1)
rp_p <- list(row_var = "AEDECOD", ref_group = "Control", compare = "Drug X")
# the parts of a rate plot, side by side: 1 the row names, 2 the groups'
# percentages, 3 the differences, 4 the text columns (when it has any)
# a page with fewer rows than max_rows (the last, or the only one) holds the
# four parts in a plot of their own, above a spacer
rp_page <- function(g) if (inherits(g$patches$plots[[1L]], "patchwork")) g$patches$plots[[1L]] else g
rp_part <- function(g, k) {
  g <- rp_page(g)
  c(g$patches$plots, list(g))[[k]]
}

test_that("SR1045 SR1046 SR1047 SR1048 SR1049 SR1050 f_rate_plot: layout, parts, data rows, required and default arguments", {
  rep <- function(tpl) list(id = "X", kind = "figure", template = c(list(name = "tflspec_v1/f_rate_plot"), tpl))
  ok <- list(population = "SAF", by = "TRT01A", ref_group = "Control", row_var = "AEDECOD")
  r <- tfl_template_resolve(rep(ok))
  expect_identical(vapply(r$ard$analysis_data, `[[`, "", "id"), c("adsl_sub", "rec_sub"))
  expect_identical(r$ard$analysis_data[[2L]]$from, "ADAE")
  a <- tfl_arg_defs(template = "tflspec_v1/f_rate_plot")
  expect_setequal(a$name[a$required], c("population", "by", "ref_group"))
  def <- function(k) unlist(a$default[[which(a$name == k)]])
  expect_identical(def("risk_diff_method"), "newcombe")
  h <- tfl_arg_defs(template = "tflspec_v1/t_hierarchy")
  expect_identical(def("conf_level"), unlist(h$default[[which(h$name == "conf_level")]]))
  expect_null(a$default[[which(a$name == "population")]])
  y <- yaml::read_yaml(file.path(tfl_series_dir("tflspec_v1"), "templates", "f_rate_plot.yml"))
  expect_identical(y$extends, c("page_standard", "style_figure"))
  expect_error(tfl_template_resolve(rep(ok[-1L])), "population")
})

test_that("SR1051 f_rate_plot: row_var and events together, or neither, is an error that says to give one", {
  rep <- function(tpl) list(id = "X", kind = "figure", template = c(list(
    name = "tflspec_v1/f_rate_plot", population = "SAF", by = "TRT01A", ref_group = "Control"), tpl))
  ev <- list(list(id = "ANY", label = "Any", where = tfl_r("TRTEMFL == \"Y\"")))
  expect_error(tfl_template_resolve(rep(list(row_var = "AEDECOD", events = ev))), "row_var and events.*one of them")
  expect_error(tfl_template_resolve(rep(list())), "row_var .* or events.*one of them")
  expect_no_error(tfl_template_resolve(rep(list(events = ev))))
})

test_that("SR1057 f_rate_plot: ref_group is required; a group the data lack, in ref_group or compare, stops naming the groups of the data", {
  rep <- function(...) list(id = "X", kind = "figure", template = list(
    name = "tflspec_v1/f_rate_plot", population = "SAF", by = "TRT01A", row_var = "AEDECOD", ...))
  expect_error(tfl_template_resolve(rep()), "ref_group")
  expect_no_error(tfl_template_resolve(rep(ref_group = "Control")))
  expect_no_error(tfl_template_resolve(rep(ref_group = "Control", compare = c("Drug X", "Drug Y"))))
  rp_skip()
  d <- rp_runs()$d
  for (x in c("  ref_group: Nope", "  ref_group: Control\n  compare: [Nope]")) {
    expect_error(rp_ard_of(d, "RP-8", c(strsplit(x, "\n")[[1L]], "  row_var: AEDECOD")),
                 "the groups of TRT01A in the data are", info = x)
  }
})

test_that("SR1052 SR1053 SR1056 SR1058 SR1059 SR1060 f_rate_plot: n, N, percent and the difference equal the hand numbers and t_hierarchy's", {
  rp_skip()
  r <- rp_runs()
  a <- r$rv
  expect_identical(unique(as.character(a$analysis_id)), c("BIGN", "RATE", "RD_RATE"))
  for (term in c("Nausea", "Alopecia")) {
    for (arm in c("Drug X", "Control")) {
      h <- rp_hand("AEDECOD", term, arm)
      expect_equal(rp_stat(a, "RATE", term, arm, "n"), h[["n"]])
      expect_equal(rp_stat(a, "RATE", term, arm, "N"), h[["N"]])
      expect_equal(rp_stat(a, "RATE", term, arm, "p"), h[["n"]] / h[["N"]])
    }
    d <- rp_newcombe(rp_hand("AEDECOD", term, "Drug X")[["n"]], 80, rp_hand("AEDECOD", term, "Control")[["n"]], 78)
    expect_equal(rp_stat(a, "RD_RATE", term, NA, "estimate"), d[["estimate"]])
    expect_equal(rp_stat(a, "RD_RATE", term, NA, "conf.low"), d[["low"]], tolerance = 1e-6)
    expect_equal(rp_stat(a, "RD_RATE", term, NA, "conf.high"), d[["high"]], tolerance = 1e-6)
    # t_hierarchy's difference of the same term (its one level L1)
    for (s in c("estimate", "conf.low", "conf.high")) {
      expect_equal(rp_stat(a, "RD_RATE", term, NA, s), rp_stat(r$th, "RD_L1", term, NA, s))
    }
  }
  # the groups' N is BIGN's
  expect_equal(unique(rp_stat(a, "BIGN", "Drug X", NA, "n", by = "variable_level")), 80)
})

test_that("SR1054 SR1055 SR1059 f_rate_plot events: n, N, percent are t_event's; a group with none counts 0; a row of all zeros stays", {
  rp_skip()
  r <- rp_runs()
  a <- r$ev
  expect_identical(unique(as.character(a$analysis_id)), c("BIGN", "ANY", "SER", "NONE", "RD_ANY", "RD_SER", "RD_NONE"))
  v <- function(x) vapply(x, function(z) if (length(z)) as.character(z[[1L]]) else NA_character_, "")
  pick <- function(d, id, arm, s) as.numeric(d$stat[[which(d$analysis_id == id & v(d$group1_level) %in% arm & d$stat_name == s)[1L]]])
  for (id in c("ANY", "SER")) for (arm in c("Drug X", "Control")) for (s in c("n", "N", "p")) {
    expect_equal(pick(a, id, arm, s), pick(r$te, id, arm, s), info = paste(id, arm, s))
  }
  expect_equal(pick(a, "NONE", "Drug X", "n"), 0)
  expect_equal(pick(a, "NONE", "Control", "N"), 78)
})

test_that("SR1061 SR1062 f_rate_plot: min_pct keeps the rows that reach it, in both kinds of rows; min_pct_in total adds Total", {
  rp_skip()
  d <- rp_runs()$d
  a <- rp_ard_of(d, "RP-3", c(rp_arms, "  row_var: AEDECOD", "  min_pct: 25"))
  v <- function(x) vapply(x, function(z) if (length(z)) as.character(z[[1L]]) else NA_character_, "")
  kept <- unique(v(a$variable_level[a$analysis_id == "RATE" & !is.na(v(a$group1_level))]))
  pct <- vapply(kept, function(t) max(rp_stat(a, "RATE", t, "Drug X", "p"), rp_stat(a, "RATE", t, "Control", "p")), 0)
  expect_true(length(kept) > 0L && all(pct >= 0.25))
  # a dropped term has neither its percentage rows nor its difference rows
  expect_setequal(unique(v(a$variable_level[a$analysis_id == "RD_RATE"])), kept)
  e <- rp_ard_of(d, "RP-4", c(rp_arms, "  min_pct: 90", "  events:",
                              "    - {id: ANY, label: Any TEAE, where: !r TRTEMFL == \"Y\"}",
                              "    - {id: SER, label: Serious, where: !r AESER == \"Y\"}"))
  expect_true("ANY" %in% e$analysis_id && !"SER" %in% e$analysis_id && !"RD_SER" %in% e$analysis_id)
  t <- rp_ard_of(d, "RP-5", c(rp_arms, "  row_var: AEDECOD", "  min_pct: 5", "  min_pct_in: total"))
  expect_true(any(is.na(v(t$group1_level)) & t$analysis_id == "RATE" & !is.na(v(t$variable_level)) & t$variable %in% "AEDECOD"))
})

test_that("SR1478 f_rate_plot: min_pct_in a group's name judges the rows on that group's percentage alone; a name that is no group stops", {
  rp_skip()
  d <- rp_runs()$d
  v <- function(x) vapply(x, function(z) if (length(z)) as.character(z[[1L]]) else NA_character_, "")
  terms <- function(a) unique(v(a$variable_level[a$analysis_id == "RATE" & !is.na(v(a$group1_level))]))
  base <- c(rp_arms, "  row_var: AEDECOD", "  min_pct: 25")
  any_ <- terms(rp_ard_of(d, "RP-8", base))
  ctl <- rp_ard_of(d, "RP-9", c(base, "  min_pct_in: Control"))
  drug <- rp_ard_of(d, "RP-10", c(base, "  min_pct_in: Drug X"))
  # (each kept term reaches 25 % in the group named; rows only the other group reaches are gone)
  for (k in list(list(ctl, "Control"), list(drug, "Drug X"))) {
    kept <- terms(k[[1L]])
    expect_true(length(kept) > 0L, info = k[[2L]])
    expect_true(all(vapply(kept, function(t) rp_stat(k[[1L]], "RATE", t, k[[2L]], "p"), 0) >= 0.25), info = k[[2L]])
    expect_true(length(kept) <= length(any_), info = k[[2L]])
  }
  expect_false(setequal(terms(ctl), terms(drug)))
  expect_error(rp_ard_of(d, "RP-11", c(base, "  min_pct_in: Placebo")), "Placebo")
})

test_that("SR1063 SR1064 SR1065 SR1066 rate_plot: the points and lines are the ARD's values, the difference in percentage points, a line at 0", {
  skip_if_not_installed("patchwork")
  ard <- rp_fake(c("A", "B"), c(1, 2), c(3, 2), rp_rd(c(0.2, -0.1)))
  # (the ARD's p, not n / N: a value of the ARD is drawn as it is)
  ard$stat[ard$analysis_id == "RATE" & ard$variable_level == "A" & ard$group1_level == "Drug X" & ard$stat_name == "p"] <- 0.5
  g <- rate_plot(ard, rp_p)
  left <- rp_part(g, 2L)
  right <- rp_part(g, 3L)
  expect_equal(sort(left$data$pct[left$data$y == max(left$data$y)]), sort(c(50, 30)))
  expect_setequal(as.character(left$data$arm), c("Drug X", "Control"))
  expect_equal(right$data$estimate, c(20, -10))
  expect_equal(right$data$conf.low, c(10, -20))
  vline <- Filter(function(l) inherits(l$geom, "GeomVline"), right$layers)
  expect_equal(vline[[1L]]$data$xintercept %||% vline[[1L]]$geom_params$xintercept %||% vline[[1L]]$aes_params$xintercept, 0)
  expect_s3_class(right$scales$get_scales("x"), "ScaleContinuousPosition")
})

test_that("SR1067 SR1068 rate_plot: favours are two labels under the right axis; other counts are an error", {
  skip_if_not_installed("patchwork")
  ard <- rp_fake("A", 1, 2, rp_rd(0.1))
  g <- rate_plot(ard, c(rp_p, list(favours = c("Favours Drug X", "Favours Control"))))
  ann <- Filter(function(l) inherits(l$geom, "GeomCustomAnn"), rp_part(g, 3L)$layers)
  expect_length(ann, 1L)
  labels <- unname(vapply(ann[[1L]]$geom_params$grob$children, function(x) x$label, ""))
  expect_identical(labels, c("Favours Drug X", "Favours Control"))
  expect_error(rate_plot(ard, c(rp_p, list(favours = "Drug X"))), "favours is two labels, left and right of 0; 1 given")
})

test_that("SR1069 SR1070 SR1071 SR1072 SR1073 SR1074 rate_plot: sorted by the signed difference, ties and unestimable rows in the ARD's order", {
  skip_if_not_installed("patchwork")
  terms <- c("A", "B", "C", "D", "E")
  rd <- rp_rd(c(0.10, 0.10, NA, 0.30, -0.20))
  ard <- rp_fake(terms, 1:5, 1:5, rd)
  ard$stat[ard$analysis_id == "RD_RATE" & ard$variable_level == "C"] <- NA
  order_of <- function(...) rp_part(rate_plot(ard, c(rp_p, list(...))), 3L)$data$label
  expect_identical(order_of(), c("D", "A", "B", "E", "C"))
  expect_identical(order_of(sort_by = "none"), terms)
  expect_error(rate_plot(ard, c(rp_p, list(sort_by = "alpha"))), "sort_by is risk_diff")
  y <- yaml::read_yaml(file.path(tfl_series_dir("tflspec_v1"), "templates", "f_rate_plot.yml"))
  expect_identical(y$derive$rp_sort_by_default, list(`if` = "{row_var}", then = "risk_diff", `else` = "none"))
})

test_that("SR1075 rate_plot: the titles carry the confidence level", {
  skip_if_not_installed("patchwork")
  ard <- rp_fake("A", 1, 2, rp_rd(0.1))
  title <- function(...) rp_part(rate_plot(ard, c(rp_p, list(...))), 3L)$labels$x
  expect_match(title(conf_level = 0.9), "Risk difference (%) (90% CI)", fixed = TRUE)
  expect_match(title(), "(95% CI)", fixed = TRUE)
  expect_match(title(risk_diff_label = "RD"), "RD", fixed = TRUE)
})

test_that("SR1495 rate_plot: the digits of a text column line up as the tables' do: decimal points and the n and the N, the bracket with its number", {
  skip_if_not_installed("patchwork")
  # a negative value, 100.0 beside 5.3, 5/100 beside 10/20
  ard <- rp_fake(c("A", "B", "C", "D"), c(1, 10, 2, 3), c(30, 2, 20, 2), rp_rd(c(1, 0.053, -0.1, 0.2)), N = c(300, 20))
  g <- rate_plot(ard, c(rp_p, list(n_by_arm = c("Drug X", "Control"))))
  tx <- rp_part(g, 4L)
  # the cells' text is as it was: the base data are the whole cells
  expect_true(all(c("20.0 (10.0, 30.0)") %in% tx$data$label))
  whole <- tx$layers[[3L]]$data   # whole parts, right-aligned at one x per number slot
  rest <- tx$layers[[4L]]$data    # decimals and the text between, left-aligned
  expect_true(all(tx$layers[[3L]]$aes_params$hjust == 1, tx$layers[[4L]]$aes_params$hjust == 0))
  # every decimal part ("." and its digits) of a slot starts at the x its whole parts end at
  pts <- rest[startsWith(rest$label, "."), ]
  expect_true(all(round(pts$x, 6) %in% round(whole$x, 6)))
  # the whole parts of one slot end at one x: one x for several rows
  expect_true(any(table(round(whole$x, 6)) > 1L))
  # the opening bracket is the first character of the lower limit's whole part
  expect_true(any(startsWith(whole$label, "(")))
  expect_false(any(rest$label %in% c(" (", "(")))
  # 100.0 and 5.3 end their whole parts at one x
  x100 <- whole$x[whole$label == "100" & abs(whole$y - whole$y[whole$label == "100"][1L]) < 1e-9]
  x5 <- whole$x[whole$label == "5"]
  expect_true(length(x100) > 0L)
  expect_true(any(abs(x5 - x100[[1L]]) < 1e-6) || length(x5) == 0L)
})

test_that("SR1076 SR1077 rate_plot: n/N and the difference are text columns; row names are the values or the labels", {
  skip_if_not_installed("patchwork")
  ard <- rp_fake(c("A", "B"), c(1, 2), c(3, 2), rp_rd(c(0.2, -0.1)))
  g <- rate_plot(ard, c(rp_p, list(n_by_arm = c("Drug X", "Control"), row_labels = list(A = "Alpha"))))
  expect_identical(rp_part(g, 1L)$data$label, c("Alpha", "B"))
  expect_identical(rp_part(g, 4L)$data$label, c("1/10", "2/10", "3/10", "2/10", "20.0 (10.0, 30.0)", "-10.0 (-20.0, 0.0)"))
  # no text columns: no fourth part
  expect_length(rp_page(rate_plot(ard, c(rp_p, list(risk_diff_text = FALSE))))$patches$plots, 2L)
  g2 <- rate_plot(ard, c(rp_p, list(risk_diff_cell = "{estimate:.2f%} [{conf.low:.0f%}]")))
  expect_identical(rp_part(g2, 4L)$data$label[1L], "20.00 [10]")
  expect_error(rate_plot(ard, c(rp_p, list(risk_diff_cell = "{nope}"))), "risk_diff_cell")
})

test_that("SR1064 SR1076 SR1077 f_rate_plot: groups coded A and B with labels in the report's code list: the legend, the n/N heading and the difference show the labels, B before A", {
  rp_skip()
  skip_if_not_installed("patchwork")
  d <- withr::local_tempdir()
  data <- tplfig_study(d, c("adsl", "adae"), "RP-L", recode = tplfig_arm_recode)
  expect_true(all(c("A", "B") %in% data$adsl$TRT01A))
  f <- file.path(d, "spec", "outputs", "RP-L.yml")
  writeLines(c("id: RP-L", "kind: figure", "label: Rates", "template:", "  name: tflspec_v1/f_rate_plot",
               "  population: SAF", "  by: TRT01A", "  ref_group: B", "  compare: [A]", "  row_var: AEDECOD",
               "  where: !r TRTEMFL == \"Y\"", "  n_by_arm: [A]", "  max_rows: 100", tplfig_arm_colours(), tplfig_arm_codelist()), f)
  st <- tfl_read_study_spec(d)
  tfl_write_output(tfl_template_to_spec(tfl_read_output(f), st), f)
  st <- tfl_read_study_spec(d)
  ard <- as.data.frame(suppressMessages(suppressWarnings(tfl_build_ard(st, dir = d, output_id = "RP-L", save = FALSE))))
  ro <- tfl_resolve_output(tfl_read_output(f), st)
  g <- suppressMessages(tfl_content_run(ro, c(data, list(ard = ard)), study = st))
  lab <- tplfig_arm_labels(rp_part(g, 2L))
  expect_identical(lab$codes, c("B", "A"))
  expect_identical(lab$labels, c("Control", "Drug X"))
  # the colours the report gives by code stay with their group, B first now
  pts <- ggplot2::ggplot_build(rp_part(g, 2L))$data[[1L]]
  expect_identical(unique(pts$colour[pts$group == 1L]), "#0000FF")
  expect_identical(unique(pts$colour[pts$group == 2L]), "#FF0000")
  # the n/N column says the label of A; the difference is A minus B, by hand from the labels' data
  expect_true("Drug X n/N" %in% rp_part(g, 4L)$layers[[2L]]$data$label)
  est <- rp_part(g, 3L)$data
  h1 <- rp_hand("AEDECOD", "Nausea", "Drug X")
  h2 <- rp_hand("AEDECOD", "Nausea", "Control")
  expect_equal(est$estimate[est$label == "Nausea"], 100 * rp_newcombe(h1[["n"]], h1[["N"]], h2[["n"]], h2[["N"]])[["estimate"]])
})

test_that("SR1078 SR1079 the shared parts draw a hazard ratio (reference 1, log) and a difference (reference 0, linear)", {
  lim <- c(0.5, 2)
  rows <- data.frame(y = 1:2, conf.low = c(0.4, 1), conf.high = c(1, 3))
  e <- .fig_interval_arrows(rows, lim, log = TRUE)
  expect_equal(e$xend, c(0.5, 2))
  expect_equal(e$x, c(0.5 * exp(log(4) * 0.04), 2 * exp(-log(4) * 0.04)))
  l <- .fig_interval_arrows(rows, c(0.5, 2), log = FALSE)
  expect_equal(l$x, c(0.5 + 1.5 * 0.04, 2 - 1.5 * 0.04))
  o <- function(k, d) d
  for (ref in c(1, 0)) {
    g <- .fig_interval_layers(ggplot2::ggplot(data.frame(estimate = 1, conf.low = 0, conf.high = 2, y = 1),
                                              ggplot2::aes(.data$estimate, .data$y)), NULL, ref = ref, opt = o)
    expect_equal(Filter(function(x) inherits(x$geom, "GeomVline"), g$layers)[[1L]]$data$xintercept, ref)
  }
  # the same row positions and column widths
  expect_identical(.fig_row_y(3L), 3:1)
  expect_identical(.fig_text_columns(list(N = c("5", "10"), HR = c("1", "2")))$rows, c("5   1 ", "10  2 "))
  # forest_hr and rate_plot call the parts
  # (forest_hr hands one comparison to .forest_hr_one() and several to .forest_hr_many())
  expect_true(all(vapply(list(.forest_hr_one, .forest_hr_many), function(f) ".fig_interval_layers" %in% all.names(body(f)), NA)))
  expect_true(".fig_interval_layers" %in% all.names(body(.rate_plot_page)))
})

test_that("SR1080 SR1087 SR1088 SR1089 rate_plot: more rows than max_rows go to pages on the same axes and columns, a row as high on the last page", {
  skip_if_not_installed("patchwork")
  terms <- paste0("T", 1:7)
  ard <- rp_fake(terms, 1:7, 7:1, rp_rd(seq(0.3, -0.3, length.out = 7)))
  ard$variable_level[ard$variable_level == "T7"] <- "A much longer name of a row"
  pg <- rate_plot(ard, c(rp_p, list(max_rows = 3, n_by_arm = "Drug X")))
  expect_length(pg, 3L)
  expect_identical(vapply(pg, function(p) nrow(rp_part(rp_page(p), 3L)$data), 0L), c(3L, 3L, 1L))
  lim <- function(p, k) rp_part(rp_page(p), k)$scales$get_scales("x")$limits
  for (k in 2:4) expect_identical(lim(pg[[1L]], k), lim(pg[[3L]], k))
  # (the same widths on every page: the longest name is on one page only)
  expect_identical(pg[[1L]]$patches$layout$widths, rp_page(pg[[3L]])$patches$layout$widths)
  # (the last page's row is at the top of its figure, as the first row of a full page is)
  expect_identical(rp_part(rp_page(pg[[3L]]), 3L)$data$y, 1)
  # no more rows than max_rows: one plot, not a list
  expect_s3_class(rate_plot(ard, rp_p), "ggplot")
})

test_that("SR1081 rate_plot: each axis title wraps at axis_title_width, and at what its panel holds", {
  skip_if_not_installed("patchwork")
  ard <- rp_fake("A", 1, 2, rp_rd(0.1))
  g <- rate_plot(ard, c(rp_p, list(axis_title_width = 10)))
  expect_match(rp_part(g, 3L)$labels$x, "\n")
  expect_match(rp_part(g, 2L)$labels$x, "\n")
  expect_false(grepl("\n", rp_part(rate_plot(ard, rp_p), 3L)$labels$x))
})

test_that("SR1082 f_rate_plot: the arguments other templates have are defined as they are", {
  mine <- tfl_arg_defs(template = "tflspec_v1/f_rate_plot")
  same <- function(other, args) for (k in args) {
    o <- tfl_arg_defs(template = paste0("tflspec_v1/", other))
    for (col in c("type", "default")) {
      expect_identical(mine[[col]][mine$name == k], o[[col]][o$name == k], info = paste(other, k, col))
    }
  }
  same("t_hierarchy", c("from", "min_pct", "min_pct_in", "risk_diff_method", "conf_level", "empty_text", "risk_diff_cell"))
  same("f_box", c("by", "colours", "legend_position", "legend_title", "legend_n", "axis_title_width"))
  # (t_event's rows have a column `indent` more: the indent of a table's row, none in a figure)
  te <- tfl_arg_defs(template = "tflspec_v1/t_event")
  expect_identical(sub(", indent>", ">", te$type[te$name == "events"]), mine$type[mine$name == "events"])
  same("f_forest_hr", c("favours", "n_by_arm"))
})

test_that("SR1083 rate_plot: no row left is the empty_text, not an error", {
  skip_if_not_installed("patchwork")
  ard <- rp_fake("A", 1, 2, rp_rd(0.1))
  ard <- ard[ard$analysis_id == "BIGN", ]
  g <- rate_plot(ard, c(rp_p, list(empty_text = "Nothing to show.")))
  expect_s3_class(g, "ggplot")
  expect_identical(ggplot2::ggplot_build(g)$data[[1L]]$label, "Nothing to show.")
})

test_that("SR1248 rate_plot: rate_max, risk_diff_min and risk_diff_max set the axes; the default is from the data", {
  skip_if_not_installed("patchwork")
  ard <- rp_fake(c("A", "B"), c(1, 2), c(3, 2), rp_rd(c(0.2, -0.1)))
  g <- rate_plot(ard, c(rp_p, list(rate_max = 80, risk_diff_min = -50, risk_diff_max = 60)))
  expect_equal(rp_part(g, 3L)$scales$get_scales("x")$limits, c(-50, 60))
  expect_equal(rp_part(g, 2L)$scales$get_scales("x")$limits, c(0, 80))
  lim <- rp_part(rate_plot(ard, rp_p), 3L)$scales$get_scales("x")$limits
  expect_true(lim[1L] < 0 && lim[2L] > 30)
  expect_error(rate_plot(ard, c(rp_p, list(risk_diff_min = 5, risk_diff_max = 1))), "risk_diff_min")
})

test_that("SR1086 SR1093 the written program of f_rate_plot makes one figure a page, the preview the same", {
  rp_skip()
  d <- rp_runs()$d
  a <- rp_ard_of(d, "RP-6", c(rp_arms, "  row_var: AEDECOD", "  max_rows: 10", "  min_pct: 10"))
  expect_true("RATE" %in% a$analysis_id)
  # (the ARD is the same for any max_rows)
  b <- rp_ard_of(d, "RP-7", c(rp_arms, "  row_var: AEDECOD", "  max_rows: 30", "  min_pct: 10"))
  expect_identical(a$stat, b$stat)
  st <- tfl_read_study_spec(d)
  o <- tfl_template_to_spec(tfl_read_output(file.path(d, "spec", "outputs", "RP-6.yml")), st)
  code <- paste(tfl_content_code(o), collapse = "\n")
  expect_match(code, "rate_plot(", fixed = TRUE)
  expect_match(code, "max_rows = 10", fixed = TRUE)
})

# the labelled report of f_rate_plot, the arguments given as `lines`: its plot
rp_labelled <- function(lines, id = "RP-K") {
  d <- withr::local_tempdir(.local_envir = parent.frame())
  data <- tplfig_study(d, c("adsl", "adae"), id, recode = tplfig_arm_recode)
  f <- file.path(d, "spec", "outputs", paste0(id, ".yml"))
  writeLines(c(paste0("id: ", id), "kind: figure", "label: Rates", "template:", "  name: tflspec_v1/f_rate_plot",
               "  population: SAF", "  by: TRT01A", "  ref_group: B", "  compare: [A]", "  row_var: AEDECOD",
               "  where: !r TRTEMFL == \"Y\"", "  n_by_arm: [A]", "  max_rows: 100", lines, tplfig_arm_codelist()), f)
  st <- tfl_read_study_spec(d)
  tfl_write_output(tfl_template_to_spec(tfl_read_output(f), st), f)
  st <- tfl_read_study_spec(d)
  ard <- as.data.frame(suppressMessages(suppressWarnings(tfl_build_ard(st, dir = d, output_id = id, save = FALSE))))
  ro <- tfl_resolve_output(tfl_read_output(f), st)
  suppressMessages(tfl_content_run(ro, c(data, list(ard = ard)), study = st))
}

test_that("SR1410 f_rate_plot: colours keyed by the groups' labels go to the groups; a key that is none stops and names the groups", {
  rp_skip()
  skip_if_not_installed("patchwork")
  pts <- ggplot2::ggplot_build(rp_part(rp_labelled(tplfig_arm_colours("label")), 2L))$data[[1L]]
  expect_identical(unique(pts$colour[pts$group == 1L]), "#0000FF")
  expect_identical(unique(pts$colour[pts$group == 2L]), "#FF0000")
  expect_error(rp_labelled("  colours: {Drug Q: red}"),
               "`colours` names \"Drug Q\": the groups of TRT01A are .*B \\(Control\\)")
})

test_that("SR1410 f_rate_plot: shapes keyed by the groups' labels go to the groups; a key that is none stops and names the groups", {
  rp_skip()
  skip_if_not_installed("patchwork")
  shp <- function(keys) ggplot2::ggplot_build(rp_part(rp_labelled(tplfig_arm_shapes(keys)), 2L))$data[[1L]]$shape
  expect_identical(shp("label"), shp("code"))
  expect_identical(length(unique(shp("label"))), 2L)
  expect_error(rp_labelled("  shapes: {Drug Q: square}"), "`shapes` names \"Drug Q\": the groups of TRT01A are")
})

test_that("SR1064 rate_plot: the two figures side by side clip alike, so their frames are the same line", {
  skip_if_not_installed("patchwork")
  g <- rate_plot(rp_fake(c("T1", "T2"), 1:2, 2:1, rp_rd(c(0.1, -0.1))), rp_p)
  expect_identical(rp_part(g, 2L)$coordinates$clip, rp_part(g, 3L)$coordinates$clip)
})

test_that("SR1089 rate_plot: the last page with fewer rows is only as high as its rows, a row as high as on the other pages", {
  skip_if_not_installed("patchwork")
  terms <- paste0("T", 1:7)
  ard <- rp_fake(terms, 1:7, 7:1, rp_rd(seq(0.3, -0.3, length.out = 7)))
  pg <- rate_plot(ard, c(rp_p, list(max_rows = 3)))
  # (the last page has one row: nothing is cut)
  last <- pg[[3L]]
  expect_identical(as.numeric(last$patches$layout$heights), c(1.8, 2))
  expect_identical(nrow(rp_part(rp_page(last), 3L)$data), 1L)
  # a full page is drawn as before
  expect_null(pg[[1L]]$patches$layout$heights)
})

# an ARD of three groups by hand: the rate rows of each group and the
# differences of the two groups compared (Drug X, Drug Y) against Control, each
# difference row with its `compare`
rp_fake3 <- function(terms = c("A", "B")) {
  arms <- c("Drug X", "Drug Y", "Control")
  bign <- do.call(rbind, lapply(1:3, function(k) data.frame(
    analysis_id = "BIGN", group1 = NA_character_, group1_level = NA_character_, variable = "TRT01A",
    variable_level = arms[k], stat_name = "n", stat = 10, compare = NA_character_, stringsAsFactors = FALSE)))
  n <- rbind(c(2, 4, 1), c(5, 1, 3))[seq_along(terms), , drop = FALSE]
  rate <- do.call(rbind, lapply(seq_along(terms), function(i) do.call(rbind, lapply(1:3, function(k) {
    data.frame(analysis_id = "RATE", group1 = "TRT01A", group1_level = arms[k], variable = "AEDECOD",
               variable_level = terms[i], stat_name = c("n", "N", "p"), stat = c(n[i, k], 10, n[i, k] / 10),
               compare = NA_character_, stringsAsFactors = FALSE)
  }))))
  diff <- do.call(rbind, lapply(seq_along(terms), function(i) do.call(rbind, lapply(1:2, function(k) {
    est <- (n[i, k] - n[i, 3L]) / 10
    r <- data.frame(analysis_id = "RD_RATE", group1 = NA_character_, group1_level = NA_character_,
                    variable = "AEDECOD", variable_level = terms[i],
                    stat_name = c("estimate", "conf.low", "conf.high"), stat = c(est, est - 0.2, est + 0.2),
                    stringsAsFactors = FALSE)
    r$compare <- arms[k]
    r
  }))))
  rbind(bign, rate, diff)
}

test_that("SR1090 SR1091 rate_plot: several comparisons are drawn a row each under the other, in the group's colour and marker shape, a text column each", {
  skip_if_not_installed("patchwork")
  g <- rate_plot(rp_fake3(), list(row_var = "AEDECOD", ref_group = "Control", compare = c("Drug X", "Drug Y"),
                                  n_by_arm = "Control"))
  right <- rp_part(g, 3L)
  # (a row of each comparison: the first compared above the second, within the row's place)
  expect_identical(nrow(right$data), 4L)
  expect_identical(levels(right$data$grp), c("Drug X", "Drug Y", "Control"))
  expect_identical(as.character(right$data$grp), c("Drug X", "Drug X", "Drug Y", "Drug Y"))
  top <- right$data[right$data$y > 1.5, ]
  expect_true(top$y[top$grp == "Drug X"] > top$y[top$grp == "Drug Y"])
  # (a difference is its group's minus the control group's, in percentage points)
  expect_equal(sort(right$data$estimate[right$data$grp == "Drug X"]), sort(c(10, 20)))
  expect_equal(sort(right$data$estimate[right$data$grp == "Drug Y"]), sort(c(30, -20)))
  # one colour and one marker shape for a group in both figures
  left <- rp_part(g, 2L)
  expect_identical(unname(left$scales$get_scales("colour")$palette(3L)), unname(right$scales$get_scales("colour")$palette(3L)))
  expect_identical(unname(left$scales$get_scales("shape")$palette(3L)), unname(right$scales$get_scales("shape")$palette(3L)))
  expect_length(unique(unname(left$scales$get_scales("shape")$palette(3L))), 3L)
  # the text columns: n/N, then a difference column for each comparison named by its groups
  tx <- rp_part(g, 4L)
  expect_setequal(unique(tx$layers[[2L]]$data$label),
                  c("Control n/N", "Drug X vs Control", "Drug Y vs Control"))
  # a heading over the two difference columns says what the numbers are
  lab <- unlist(lapply(tx$layers, function(l) l$aes_params$label))
  expect_true("Risk difference (%) (95% CI)" %in% lab)
  # more than two groups present, one comparison: the same heading, the column names its groups
  g1 <- rate_plot(rp_fake3(), list(row_var = "AEDECOD", ref_group = "Control", compare = "Drug X", n_by_arm = "Control"))
  tx1 <- rp_part(g1, 4L)
  expect_true("Risk difference (%) (95% CI)" %in% unlist(lapply(tx1$layers, function(l) l$aes_params$label)))
  expect_setequal(unique(tx1$layers[[2L]]$data$label), c("Control n/N", "Drug X vs Control"))
  # exactly two groups: no heading, the column as it is
  g2 <- rate_plot(rp_fake(c("T1", "T2"), 1:2, 2:1, rp_rd(c(0.1, 0))), c(rp_p, list(n_by_arm = "Control")))
  tx2 <- rp_part(g2, 4L)
  expect_false(any(grepl(" vs ", unlist(lapply(tx2$layers, function(l) c(l$aes_params$label, l$data$label))))))
})

test_that("SR1090 rate_plot: the axis holds the intervals of every comparison; one comparison is drawn as before, in one colour", {
  skip_if_not_installed("patchwork")
  ard <- rp_fake3()
  g2 <- rate_plot(ard, list(row_var = "AEDECOD", ref_group = "Control", compare = c("Drug X", "Drug Y")))
  lim <- rp_part(g2, 3L)$scales$get_scales("x")$limits
  expect_true(lim[1L] <= -40 && lim[2L] >= 50)
  g1 <- rate_plot(ard, list(row_var = "AEDECOD", ref_group = "Control", compare = "Drug X"))
  right <- rp_part(g1, 3L)
  expect_identical(nrow(right$data), 2L)
  expect_null(right$data$grp)
  # (the groups' marker shapes go with their colours, with one comparison too)
  expect_false(is.null(rp_part(g1, 2L)$scales$get_scales("shape")))
  # compare not written: the comparisons the ARD has
  g0 <- rate_plot(ard, list(row_var = "AEDECOD", ref_group = "Control"))
  expect_identical(nrow(rp_part(g0, 3L)$data), 4L)
})

test_that("SR1091 rate_plot: the control group in compare, a group the ARD lacks and a group twice are errors", {
  skip_if_not_installed("patchwork")
  ard <- rp_fake3()
  p <- list(row_var = "AEDECOD", ref_group = "Control")
  expect_error(rate_plot(ard, c(p, list(compare = c("Drug X", "Control")))), "compare has the control group, Control")
  expect_error(rate_plot(ard, c(p, list(compare = c("Drug X", "Drug X")))), "twice")
  expect_error(rate_plot(ard, c(p, list(compare = "Nope"))), "not a group of the ARD")
})

test_that("SR1089 rate_plot: one page of few rows is short too, its rows as high as on a full page", {
  skip_if_not_installed("patchwork")
  ard <- rp_fake(c("T1", "T2", "T3"), 1:3, 3:1, rp_rd(c(0.1, 0, -0.1)))
  g <- rate_plot(ard, c(rp_p, list(max_rows = 10)))
  expect_s3_class(g, "ggplot")
  # (3 rows of the 10 places: the figures 3.8 rows high, 7 rows of room below)
  expect_identical(as.numeric(g$patches$layout$heights), c(3.8, 7))
  expect_identical(nrow(rp_part(g, 3L)$data), 3L)
  # a page of as many rows as max_rows is a plain figure
  full <- rate_plot(ard, c(rp_p, list(max_rows = 3)))
  expect_null(full$patches$layout$heights)
})

test_that("SR1090 f_rate_plot: several groups compared give a difference row each, a column compare, the numbers by hand", {
  rp_skip()
  d <- withr::local_tempdir()
  rp_study(d)
  # (a third group: the Drug X subjects with an odd number of the subject id's last digit)
  adsl <- tflspec:::.ai_chr(tflspec::adsl)
  odd <- adsl$TRT01A == "Drug X" & as.integer(sub("^.*?([0-9]+)$", "\\1", adsl$USUBJID)) %% 2L == 1L
  adsl$TRT01A[odd] <- "Drug Y"
  haven::write_xpt(adsl, file.path(d, "adam", "adsl.xpt"))
  a <- rp_ard_of(d, "RP-3G", c("  ref_group: Control", "  row_var: AEDECOD"))
  expect_setequal(unique(as.character(a$compare[a$analysis_id == "RD_RATE"])), c("Drug X", "Drug Y"))
  expect_true(all(is.na(a$compare[a$analysis_id != "RD_RATE"])))
  for (g in c("Drug X", "Drug Y")) {
    n <- function(arm) rp_stat(a, "RATE", "Nausea", arm, "n")
    N <- function(arm) rp_stat(a, "RATE", "Nausea", arm, "N")
    h <- rp_newcombe(n(g), N(g), n("Control"), N("Control"))
    i <- which(a$analysis_id == "RD_RATE" & a$variable_level == "Nausea" & a$compare %in% g & a$stat_name == "estimate")
    expect_equal(as.numeric(a$stat[[i]]), h[["estimate"]])
  }
  # compare written: only those; the control group's own group is an error
  b <- rp_ard_of(d, "RP-3H", c("  ref_group: Control", "  compare: [Drug Y]", "  row_var: AEDECOD"))
  expect_identical(unique(as.character(b$compare[b$analysis_id == "RD_RATE"])), "Drug Y")
})

test_that("rate_plot: the row names, headings and text columns are drawn black", {
  skip_if_not_installed("patchwork")
  ard <- rp_fake(c("A", "B"), c(1, 2), c(3, 2), rp_rd(c(0.2, -0.1)))
  g <- rate_plot(ard, c(rp_p, list(n_by_arm = c("Drug X", "Control"), favours = c("Favours Drug X", "Favours Control"))))
  for (k in c(1L, 4L)) {
    txt <- Filter(function(l) inherits(l$geom, "GeomText"), rp_part(g, k)$layers)
    expect_true(length(txt) > 0L)
    for (l in txt) expect_identical(l$aes_params$colour, "black")
  }
})

test_that("SR1072 SR0861 f_rate_plot: the order is sort_by, as t_hierarchy's; sort is an unknown argument", {
  rep <- function(tpl) list(id = "X", kind = "figure", template = c(list(name = "tflspec_v1/f_rate_plot"), tpl))
  ok <- list(population = "SAF", by = "TRT01A", ref_group = "Control", row_var = "AEDECOD")
  expect_no_error(tfl_template_resolve(rep(c(ok, list(sort_by = "none")))))
  expect_error(tfl_template_resolve(rep(c(ok, list(sort = "none")))), "sort")
  y <- yaml::read_yaml(file.path(tfl_series_dir("tflspec_v1"), "templates", "f_rate_plot.yml"))
  expect_true("sort_by" %in% names(y$params))
  expect_false("sort" %in% names(y$params))
})

test_that("SR1224 SR1563: f_rate_plot: with one group named in shapes or colours, every group is drawn", {
  rp_skip()
  skip_if_not_installed("patchwork")
  for (x in c("  shapes: {Control: triangle}", "  colours: {Control: black}")) {
    pts <- ggplot2::ggplot_build(rp_part(rp_labelled(x), 2L))$data[[1L]]
    expect_gt(length(unique(pts$group)), 1L)
    expect_false(anyNA(pts$shape), info = x)
    expect_false(anyNA(pts$colour) || "grey50" %in% pts$colour, info = x)
  }
})
