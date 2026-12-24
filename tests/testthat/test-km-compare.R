# f_km's compare (SR0939, SR1445): `compare` and `ref_group`, the log-rank test of
# each compared group against the reference from the two groups' records, and
# the summary table below the panel.  Fictional data (as test-forest-two-arms.R:
# the study's values are the codes P, A, B with a code list).

kc_labels <- c("codelists:", "  TRT01A: [{value: P, label: Control}, {value: A, label: Drug X}, {value: B, label: Drug Y}]")

kc_study <- function(reports, three = TRUE, tpl = "tflspec_v1/f_forest_hr") {
  d <- tempfile("f2")
  dir.create(file.path(d, "adam"), recursive = TRUE)
  e <- new.env()
  utils::data(list = c("adsl", "adtte"), package = "tflspec", envir = e)
  ids <- as.character(e$adsl$USUBJID[as.character(e$adsl$TRT01A) %in% "Drug X"])
  y <- ids[seq_along(ids) %% 2L == 0L]
  for (nm in c("adsl", "adtte")) {
    x <- as.data.frame(e[[nm]])
    for (v in intersect(c("TRT01A", "TRT01P"), names(x))) {
      a <- as.character(x[[v]])
      # (the study's values are codes, shown by a code list: P Control, A Drug X, B Drug Y)
      code <- ifelse(a %in% "Control", "P", ifelse(a %in% "Drug X", "A", NA_character_))
      if (three) code[as.character(x$USUBJID) %in% y & a %in% "Drug X"] <- "B"
      x[[v]] <- code
    }
    haven::write_xpt(x, file.path(d, "adam", paste0(nm, ".xpt")))
  }
  invisible(.test_study_init(d, adam = "adam", study_id = "F2"))
  invisible(suppressMessages(copy_series_templates(d, tpl)))
  out <- file.path(d, "spec", "outputs")
  dir.create(out, recursive = TRUE, showWarnings = FALSE)
  for (k in names(reports)) {
    writeLines(c(paste0("id: ", k), "kind: figure", paste("label:", k), reports[[k]], kc_labels),
               file.path(out, paste0(k, ".yml")))
  }
  d
}

kc_ard <- function(d, id) {
  st <- tfl_read_study_spec(d)
  local({
    w <- setwd(d)
    on.exit(setwd(w))
    out <- NULL
    utils::capture.output(out <- suppressWarnings(suppressMessages(tfl_build_ard(st, output_id = id))))
    out
  })
}


kc_km <- function(extra = character()) {
  c("template:", "  name: tflspec_v1/f_km", "  param: OS", "  by: TRT01A", "  population: SAF",
    "  ref_group: P", "  summary_stats: [n, hr, pvalue]", extra)
}
kc_lr <- function(ard) {
  a <- as.data.frame(ard[ard$analysis_id %in% "LOGRANK" & vapply(ard$stat_name, as.character, "") %in% "p.value", , drop = FALSE])
  lv <- vapply(a$variable_level, function(v) if (length(v)) as.character(v[[1L]]) else NA_character_, "")
  stats::setNames(vapply(a$stat, function(v) as.numeric(v[[1L]]), 0), lv)
}
kc_p <- function(adtte, ref, g, strata = FALSE) {
  x <- adtte[adtte$PARAMCD == "OS" & adtte$SAFFL == "Y" & adtte$TRT01A %in% c(ref, g), , drop = FALSE]
  f <- if (strata) survival::Surv(AVAL, CNSR == 0) ~ TRT01A + survival::strata(SEX) else survival::Surv(AVAL, CNSR == 0) ~ TRT01A
  s <- survival::survdiff(f, data = x)
  stats::pchisq(s$chisq, length(s$n) - 1L, lower.tail = FALSE)
}

test_that("SR0939 f_km pvalue with ref_group: one log-rank test of each group against the control, from the two groups' records (three groups, with and without strata)", {
  skip_on_cran()
  for (p in c("haven", "cards", "cardx", "survival", "broom.helpers")) skip_if_not_installed(p)
  d <- kc_study(list(`F-K` = kc_km(), `F-KS` = kc_km("  strata: [SEX]")), tpl = "tflspec_v1/f_km")
  adtte <- as.data.frame(haven::read_xpt(file.path(d, "adam", "adtte.xpt")))
  for (id in c("F-K", "F-KS")) {
    p <- kc_lr(kc_ard(d, id))
    expect_setequal(names(p), c("A", "B"))
    for (g in c("A", "B")) expect_equal(unname(p[[g]]), kc_p(adtte, "P", g, id == "F-KS"), tolerance = 1e-6)
  }
})

test_that("SR0939 f_km pvalue without ref_group: the one test of all the groups, as before; two arms unchanged", {
  skip_on_cran()
  for (p in c("haven", "cards", "cardx", "survival", "broom.helpers")) skip_if_not_installed(p)
  d <- kc_study(list(`F-K` = c("template:", "  name: tflspec_v1/f_km", "  param: OS", "  by: TRT01A",
                               "  population: SAF", "  summary_stats: [pvalue]")), tpl = "tflspec_v1/f_km")
  p <- kc_lr(kc_ard(d, "F-K"))
  expect_length(p, 1L)
  expect_true(is.na(names(p)))
  d2 <- kc_study(list(`F-K` = kc_km()), three = FALSE, tpl = "tflspec_v1/f_km")
  adtte <- as.data.frame(haven::read_xpt(file.path(d2, "adam", "adtte.xpt")))
  p2 <- kc_lr(kc_ard(d2, "F-K"))
  expect_length(p2, 1L)
  expect_equal(unname(p2[[1L]]), kc_p(adtte, "P", "A"), tolerance = 1e-6)
})

test_that("SR0939 f_km compare: only the listed groups are compared; one the data lack, or ref_group itself, stops naming the groups", {
  skip_on_cran()
  for (p in c("haven", "cards", "cardx", "survival", "broom.helpers")) skip_if_not_installed(p)
  d <- kc_study(list(`F-K` = kc_km("  compare: [A]"), `F-KX` = kc_km("  compare: [Z]"),
                     `F-KR` = kc_km("  compare: [P]")), tpl = "tflspec_v1/f_km")
  a <- kc_ard(d, "F-K")
  # (one group compared: the one test of the two groups' records)
  adtte <- as.data.frame(haven::read_xpt(file.path(d, "adam", "adtte.xpt")))
  expect_length(kc_lr(a), 1L)
  expect_equal(unname(kc_lr(a)[[1L]]), kc_p(adtte, "P", "A"), tolerance = 1e-6)
  # (the groups' own numbers stay for every group)
  expect_setequal(unique(unlist(a$group1_level[a$analysis_id %in% "EVENTS"])), c("P", "A", "B"))
  st <- tfl_read_study_spec(d)
  for (id in c("F-KX", "F-KR")) {
    e <- tryCatch({ w <- setwd(d); on.exit(setwd(w)); suppressWarnings(suppressMessages(tfl_build_ard(st, output_id = id))); NULL },
                  error = function(e) conditionMessage(e))
    expect_match(if (is.null(e)) "" else e, "Give the comparison groups in `compare`")
    expect_match(if (is.null(e)) "" else e, "groups of TRT01A in the data are")
  }
})

test_that("SR0939 ard_survdiff_pairs(): each group against the reference, labelled; two groups as the plain test", {
  skip_if_not_installed("cardx")
  skip_if_not_installed("survival")
  helpers <- new.env(parent = globalenv())
  sys.source(system.file("helpers", "study_helpers.R", package = "tflspec"), envir = helpers)
  set.seed(3)
  d <- data.frame(t = stats::rexp(90), c = stats::rbinom(90, 1, 0.7), g = factor(rep(c("P", "A", "B"), 30), levels = c("P", "A", "B")))
  f <- survival::Surv(t, c == 0) ~ g
  r <- as.data.frame(helpers$ard_survdiff_pairs(d, formula = f, .pairs = "P"))
  p <- r[r$stat_name == "p.value", ]
  expect_identical(vapply(p$variable_level, `[[`, "", 1L), c("A", "B"))
  expect_identical(vapply(p$ref_level, `[[`, "", 1L), c("P", "P"))
  for (g in c("A", "B")) {
    w <- stats::pchisq(survival::survdiff(f, data = d[d$g %in% c("P", g), ])$chisq, 1, lower.tail = FALSE)
    expect_equal(p$stat[[match(g, vapply(p$variable_level, `[[`, "", 1L))]], w, tolerance = 1e-8)
  }
  two <- d[d$g != "B", ]
  expect_identical(as.data.frame(helpers$ard_survdiff_pairs(two, formula = f, .pairs = "P")),
                   as.data.frame(cardx::ard_survival_survdiff(two, formula = f)))
})

test_that("SR1445 tfl_km_summary(position = 'below'): a plot of its own under the figure, its height absolute; the corners are as before", {
  skip_if_not_installed("patchwork")
  ard <- tibble::tibble(analysis_id = "EVENTS", group1 = "ARM", group1_level = list("A", "A"),
                        variable = "CNSR", variable_level = list(0, 0), stat_name = c("n", "N"),
                        stat = list(5, 10), error = list(NULL, NULL))
  l <- tfl_km_summary(ard, stats = "n", position = "below")
  expect_s3_class(l, "tfl_km_below")
  p <- ggplot2::ggplot(data.frame(x = 0:1, y = 1:0), ggplot2::aes(x, y)) + ggplot2::geom_step() + l
  expect_s3_class(p, "patchwork")
  hs <- p$patches$layout$heights
  expect_length(hs, 2L)  # (the figure, and the table's part with its own height)
  expect_equal(unclass(hs)[[2L]][[1L]] > 0, TRUE)
  # the corners keep the layer that sits in the panel
  lc <- tfl_km_summary(ard, stats = "n", position = "top_right")
  expect_s3_class(lc, "LayerInstance")
})

test_that("SR1445 f_km: summary_position below is the default; a corner is written as given", {
  skip_on_cran()
  one <- function(extra) {
    f <- tempfile(fileext = ".yml")
    writeLines(c("id: F-K", "kind: figure", "template:", "  name: tflspec_v1/f_km", "  param: OS", "  by: TRT01A",
                 "  population: SAF", "  summary_stats: [n]", extra), f)
    paste(unlist(tfl_template_resolve(tfl_read_output(f), study = list(settings = list()))$content), collapse = " ")
  }
  expect_match(one(character()), "below", fixed = TRUE)
  expect_match(one("  summary_position: top_right"), "top_right", fixed = TRUE)
})

test_that("SR1448 SR1449 f_km ties: efron, breslow and exact are each coxph(ties = ) on the two groups' records (tied event times); the default is efron", {
  skip_on_cran()
  for (p in c("haven", "cards", "cardx", "survival", "broom.helpers")) skip_if_not_installed(p)
  rep <- function(extra) c("template:", "  name: tflspec_v1/f_km", "  param: OS", "  by: TRT01A", "  population: SAF",
                           "  ref_group: P", "  summary_stats: [hr]", extra)
  d <- kc_study(list(`F-E` = rep("  ties: exact"), `F-B` = rep("  ties: breslow"),
                     `F-F` = rep("  ties: efron"), `F-D` = rep(character())), tpl = "tflspec_v1/f_km")
  f <- file.path(d, "adam", "adtte.xpt")
  adtte <- as.data.frame(haven::read_xpt(f))
  adtte$AVAL <- round(adtte$AVAL / 60) * 60 + 1   # (many tied times)
  haven::write_xpt(adtte, f)
  est <- function(id, g) {
    a <- as.data.frame(kc_ard(d, id))
    a <- a[a$analysis_id %in% "COX" & vapply(a$stat_name, as.character, "") %in% "estimate", ]
    a$stat[[which(vapply(a$variable_level, function(v) as.character(v[[1L]]), "") %in% g)[1L]]]
  }
  pair <- function(g, ties) {
    x <- adtte[adtte$PARAMCD == "OS" & adtte$SAFFL == "Y" & adtte$TRT01A %in% c("P", g), ]
    x$grp <- stats::relevel(factor(x$TRT01A), ref = "P")
    unname(exp(stats::coef(survival::coxph(survival::Surv(AVAL, CNSR == 0) ~ grp, data = x, ties = ties))))
  }
  for (g in c("A", "B")) {
    expect_equal(est("F-E", g), pair(g, "exact"), tolerance = 1e-6)
    expect_equal(est("F-B", g), pair(g, "breslow"), tolerance = 1e-6)
    expect_equal(est("F-F", g), pair(g, "efron"), tolerance = 1e-6)
    expect_equal(est("F-D", g), pair(g, "efron"), tolerance = 1e-6)
  }
  expect_false(isTRUE(all.equal(pair("A", "exact"), pair("A", "efron"), tolerance = 1e-9)))
})

test_that("SR1445 f_km without summary_stats: no table card, no summary analyses; the figure is as before", {
  skip_on_cran()
  f <- tempfile(fileext = ".yml")
  writeLines(c("id: F-K", "kind: figure", "template:", "  name: tflspec_v1/f_km", "  param: OS", "  by: TRT01A",
               "  population: SAF"), f)
  txt <- paste(unlist(tfl_template_resolve(tfl_read_output(f), study = list(settings = list()))$content), collapse = " ")
  expect_false(grepl("tfl_km_summary", txt, fixed = TRUE))
  expect_false(grepl("clip", txt, fixed = TRUE))
})

test_that("SR1445 tfl_km_summary: a group with no subjects is no row of the table (also below)", {
  ev <- function(g, n) tibble::tibble(analysis_id = "EVENTS", group1 = "ARM", group1_level = list(g, g),
                                      variable = "CNSR", variable_level = list(0, 0), stat_name = c("n", "N"),
                                      stat = list(n, n + 3), error = list(NULL, NULL))
  ard <- rbind(ev("A", 2), ev("B", 0), ev("C", 4))
  ard$stat[ard$group1_level == "B"] <- list(0, 0)
  for (pos in c("below", "top_right")) {
    r <- tflspec:::.kms_rows(ard, "n", list(km = "KM", events = "EVENTS", cox = "COX", logrank = "LOGRANK"),
                             list(n = "N"), tflspec:::.kms_digits, identity, wide = identical(pos, "below"))
    expect_equal(vapply(r, `[[`, "", 1L)[-1L], c("A", "C"))
  }
})

# the legend's keys have the curves' colours (read from the built figure, not
# from text): the table below must not change the scales, also with a group
# dropped by the report's rows (two of three) or a study of two groups
kc_legend <- function(three, extra = character(), table = TRUE) {
  d <- kc_study(list(`F-K` = c("template:", "  name: tflspec_v1/f_km", "  param: OS", "  by: TRT01A",
                               "  population: SAF", "  ref_group: P",
                               if (table) "  summary_stats: [n, hr, pvalue]", extra)),
                three = three, tpl = "tflspec_v1/f_km")
  st <- tfl_read_study_spec(d)
  ard <- kc_ard(d, "F-K")
  adam <- list(adsl = as.data.frame(haven::read_xpt(file.path(d, "adam", "adsl.xpt"))),
               adtte = as.data.frame(haven::read_xpt(file.path(d, "adam", "adtte.xpt"))))
  o <- tfl_read_outputs(d)[["F-K"]]
  ro <- tfl_resolve_output(o, st)
  w <- setwd(d)
  on.exit(setwd(w))
  p <- suppressWarnings(suppressMessages(tfl_content_run(ro, c(adam, list(ard = ard)), study = st)))
  p1 <- if (inherits(p, "patchwork")) p[[1L]] else p
  keys <- ggplot2::get_guide_data(p1, "colour")
  b <- suppressWarnings(suppressMessages(ggplot2::ggplot_build(p1)))
  curves <- unique(unlist(lapply(b$data, function(x) if ("colour" %in% names(x)) x$colour)))
  list(p = p, keys = keys$colour, curves = curves)
}

# the panel's height, as a share of the figure's: the figure drawn on a
# device of a fixed size, the first panel's viewport read back
kc_panel_share <- function(p, w = 7, h = 5) {
  grDevices::pdf(NULL, width = w, height = h)
  on.exit(grDevices::dev.off())
  grid::grid.newpage()
  g <- if (inherits(p, "patchwork")) patchwork::patchworkGrob(p) else ggplot2::ggplotGrob(p)
  grid::grid.draw(g)
  vps <- grid::grid.ls(viewports = TRUE, grobs = FALSE, print = FALSE)$name
  vp <- vps[grepl("^panel", vps)][1L]
  grid::upViewport(0)
  grid::downViewport(vp)
  as.numeric(grid::convertHeight(grid::unit(1, "npc"), "in")) / h
}

test_that("SR1445 f_km with the table below: the legend's keys have the curves' colours (3 groups, 2 of 3, a study of 2)", {
  skip_on_cran()
  for (p in c("ggsurvfit", "patchwork", "haven", "cards", "cardx", "survival", "broom.helpers")) skip_if_not_installed(p)
  for (case in list(list(three = TRUE, extra = character(), n = 3L),
                    list(three = TRUE, extra = c("  where: !r TRT01A %in% c('P', 'A')", "  subject_where: !r TRT01A %in% c('P', 'A')"), n = 2L),
                    list(three = FALSE, extra = character(), n = 2L))) {
    r <- kc_legend(case$three, case$extra)
    expect_s3_class(r$p, "patchwork")
    expect_length(r$keys, case$n)
    expect_false(anyNA(r$keys))
    expect_false(any(tolower(r$keys) %in% c("grey50", "gray50", "#7f7f7f", "#808080", "grey")))
    expect_setequal(r$keys, intersect(r$curves, r$keys))
    expect_equal(length(unique(r$keys)), case$n)
  }
})

test_that("SR1445 f_km with the table below: the y title wraps at the smaller of axis_title_width and 25", {
  skip_on_cran()
  ytitle <- function(extra) {
    f <- tempfile(fileext = ".yml")
    writeLines(c("id: F-K", "kind: figure", "template:", "  name: tflspec_v1/f_km", "  param: OS", "  by: TRT01A",
                 "  population: SAF", "  y_label: Probability of progression-free survival", extra), f)
    x <- unlist(tfl_template_resolve(tfl_read_output(f), study = list(settings = list()))$content)
    unname(x[grepl("args.y$", names(x))])
  }
  with_table <- "  summary_stats: [n]"
  expect_equal(ytitle(c(with_table, "  axis_title_width: 50")), "Probability of\nprogression-free survival")
  expect_equal(ytitle(c(with_table, "  axis_title_width: 20")), "Probability of\nprogression-free\nsurvival")
  expect_equal(ytitle(c(with_table, "  summary_position: top_right", "  axis_title_width: 50")),
               "Probability of progression-free survival")
  expect_equal(ytitle("  axis_title_width: 50"), "Probability of progression-free survival")
})

test_that("SR1445 f_km: the summary table and the numbers at risk each come and go; the panel takes the room of a part that is left out", {
  skip_on_cran()
  for (p in c("ggsurvfit", "patchwork", "haven", "cards", "cardx", "survival", "broom.helpers")) skip_if_not_installed(p)
  fig <- function(table, risk) kc_legend(TRUE, if (!risk) "  risktable: false", table = table)
  both <- fig(TRUE, TRUE)
  no_table <- fig(FALSE, TRUE)
  no_risk <- fig(TRUE, FALSE)
  neither <- fig(FALSE, FALSE)
  for (r in list(both, no_table, no_risk, neither)) {
    expect_length(r$keys, 3L)  # the legend has its three keys, with the curves' colours
    expect_setequal(r$keys, intersect(r$curves, r$keys))
    expect_equal(length(unique(r$keys)), 3L)
  }
  # the table is a part of its own: a patchwork part more
  parts <- function(r) if (inherits(r$p, "patchwork")) length(r$p$patches$plots) + 1L else 1L
  expect_equal(c(parts(both), parts(no_table), parts(no_risk), parts(neither)), c(3L, 2L, 2L, 1L))
  s <- vapply(list(both, no_table, no_risk, neither), function(r) kc_panel_share(r$p), 0)
  expect_gt(s[2L], s[1L])
  expect_gt(s[3L], s[1L])
  expect_gt(s[4L], max(s[2L], s[3L]))
  # without both parts: the figure as a plain ggsurvfit, its panel the usual share
  expect_false(inherits(neither$p, "patchwork"))
})
