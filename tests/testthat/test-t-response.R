# t_response: the response rate table (SR1431 to SR1444, SR1472 to SR1475), against numbers
# counted from the records alone (binom.test(), a logistic model, the tests of stats).  The
# package's fictional adsl and adrs, the 160 randomised subjects; three groups are made by
# splitting Drug X in two, as a dose study has them.

rs_study <- function(env = parent.frame(), drop = character(), twice = FALSE) {
  d <- file.path(withr::local_tempdir(.local_envir = env), "s")
  suppressMessages(tplfig_study(d, c("adsl", "adrs"), id = "RS-1"))
  a <- list.files(d, "^ad(sl|rs)[.]xpt$", recursive = TRUE, full.names = TRUE)
  for (f in a) {
    x <- as.data.frame(haven::read_xpt(f))
    half <- as.integer(sub("^.*-", "", x$USUBJID)) %% 2L == 0L
    x$TRT01P <- ifelse(x$TRT01P %in% "Drug X", ifelse(half, "Drug X low", "Drug X high"), as.character(x$TRT01P))
    if (grepl("adrs", f)) {
      x <- x[!x$USUBJID %in% drop, ]
      if (twice) x <- rbind(x, x[x$PARAMCD == "BOR", ][1L, ])
    }
    haven::write_xpt(x, f, version = 5)
  }
  suppressMessages(copy_series_templates(d, "tflspec_v1/t_response"))
  d
}
rs_data <- function(d) {
  f <- function(n) as.data.frame(haven::read_xpt(list.files(d, paste0("^", n, "[.]xpt$"), recursive = TRUE, full.names = TRUE)[1L]))
  s <- f("adsl")
  s <- s[s$ITTFL %in% "Y", ]
  r <- f("adrs")
  r <- r[r$PARAMCD %in% "BOR", ]
  s$cat <- r$AVALC[match(s$USUBJID, r$USUBJID)]
  s$resp <- s$cat %in% c("CR", "PR")
  s
}
rs_lines <- function(...) {
  c("kind: table", "label: Response", "codelists:", "  AVALC:",
    paste0("    - {value: ", c("CR", "PR", "SD", "PD", "NE"), "}"), "  TRT01P:",
    paste0("    - {value: ", c("Control", "Drug X low", "Drug X high"), "}"),
    "template:", "  name: tflspec_v1/t_response", "  param: BOR", "  by: TRT01P", "  population: ITT", paste0("  ", c(...)))
}
# the report's table (rows down the page) and its ARD
rs_table <- function(d, ...) {
  f <- file.path(d, "spec", "outputs", "R-1.yml")
  writeLines(c("id: R-1", rs_lines(...)), f)
  st <- tfl_read_study_spec(d)
  a <- suppressMessages(tfl_build_ard(st, dir = d, output_id = "R-1", save = FALSE))
  o <- tfl_resolve_output(tfl_read_output(f), st)
  p <- tfl_content_run(o, a[setdiff(names(a), c("output_id", "population_id"))], study = st)
  list(ard = a, table = as.data.frame(suppressMessages(rtfreporter::plan_apply(p, "table"))))
}
rs_groups <- c("Control", "Drug X low", "Drug X high")

test_that("SR1431 SR1433 SR1434 SR1436: responders and exact limits per group, the categories, of the header's N", {
  skip_if_not_installed("cardx")
  skip_if_not_installed("haven")
  d <- rs_study()
  s <- rs_data(d)
  t <- rs_table(d)$table
  expect_identical(unique(as.character(t$group)), c("Response rate (CR + PR)", "Best overall response, n (%)"))
  expect_identical(as.character(t$label), c("Responders, n (%)", "95% CI", "CR", "PR", "SD", "PD", "NE"))
  for (g in rs_groups) {
    x <- sum(s$resp[s$TRT01P == g])
    n <- sum(s$TRT01P == g)
    ci <- 100 * stats::binom.test(x, n)$conf.int
    expect_identical(t[[g]][1:2], c(sprintf("%d (%.1f)", x, 100 * x / n), sprintf("(%.1f, %.1f)", ci[1L], ci[2L])), info = g)
    k <- vapply(c("CR", "PR", "SD", "PD", "NE"), function(v) sum(s$cat[s$TRT01P == g] == v), 0)
    expect_identical(gsub(" +", " ", t[[g]][3:7]), unname(ifelse(k == 0, "0", sprintf("%.0f (%.1f)", k, 100 * k / n))), info = g)
  }
})

test_that("SR1435 SR1437 SR1438 SR1440 SR1475: each group against the control, in its own column, in the order of stats", {
  skip_if_not_installed("cardx")
  skip_if_not_installed("ratesci")
  skip_if_not_installed("haven")
  d <- rs_study()
  s <- rs_data(d)
  t <- rs_table(d, "ref_group: Control", "stats: [rate, pvalue, diff, odds_ratio, categories]", "test: cmh", "strata: [STRATA1]")$table
  cmp <- t[t$group == "Comparison vs Control", ]
  expect_identical(as.character(cmp$label), c("p-value", "Difference, % (95% CI)", "Odds ratio (95% CI)"))
  expect_true(all(!nzchar(trimws(cmp$Control))))
  wilson <- function(x, n) suppressWarnings(stats::prop.test(x, n, correct = FALSE)$conf.int)
  for (g in rs_groups[-1L]) {
    z <- s[s$TRT01P %in% c("Control", g), ]
    arm <- factor(z$TRT01P, c("Control", g))
    x <- tapply(z$resp, arm, sum)
    n <- tapply(z$resp, arm, length)
    p <- x / n
    w0 <- wilson(x[[1L]], n[[1L]])
    w1 <- wilson(x[[2L]], n[[2L]])
    diff <- 100 * c(p[[2L]] - p[[1L]], p[[2L]] - p[[1L]] - sqrt((p[[2L]] - w1[1L])^2 + (w0[2L] - p[[1L]])^2),
                    p[[2L]] - p[[1L]] + sqrt((w1[2L] - p[[2L]])^2 + (p[[1L]] - w0[1L])^2))
    q <- c(x[[2L]], n[[2L]] - x[[2L]], x[[1L]], n[[1L]] - x[[1L]])
    or <- exp(log(q[1L] * q[4L] / (q[2L] * q[3L])) + c(0, -1, 1) * stats::qnorm(0.975) * sqrt(sum(1 / q)))
    cmh <- stats::mantelhaen.test(table(arm, z$resp, z$STRATA1), correct = FALSE)$p.value
    expect_identical(cmp[[g]], c(sprintf("%.4f", cmh), sprintf("%.1f (%.1f, %.1f)", diff[1L], diff[2L], diff[3L]),
                                 sprintf("%.2f (%.2f, %.2f)", or[1L], or[2L], or[3L])), info = g)
  }
})

test_that("SR1437 SR1440: fisher and chisq (no continuity correction); a group left out of compare has no value", {
  skip_if_not_installed("cardx")
  skip_if_not_installed("haven")
  d <- rs_study()
  s <- rs_data(d)
  z <- s[s$TRT01P %in% c("Control", "Drug X high"), ]
  tab <- table(z$TRT01P, z$resp)
  want <- c(fisher = stats::fisher.test(tab)$p.value, chisq = stats::chisq.test(tab, correct = FALSE)$p.value)
  for (k in names(want)) {
    t <- rs_table(d, "ref_group: Control", "compare: [Drug X high]", "stats: [rate, pvalue]", paste("test:", k))$table
    t <- t[t$label == "p-value", ]
    expect_identical(t[["Drug X high"]], sprintf("%.4f", want[[k]]), info = k)
    expect_identical(trimws(c(t$Control, t[["Drug X low"]])), c("", ""), info = k)
  }
})

test_that("SR1434 SR1443 SR1473: a subject with no record is in the denominator and in a last Missing row", {
  skip_if_not_installed("cardx")
  skip_if_not_installed("haven")
  s <- rs_data(rs_study())
  out <- s$USUBJID[s$TRT01P == "Control" & s$resp][1:2]
  t <- rs_table(rs_study(drop = out))$table
  n <- sum(s$TRT01P == "Control")
  x <- sum(s$resp[s$TRT01P == "Control"]) - 2L
  expect_identical(t$Control[1L], sprintf("%d (%.1f)", x, 100 * x / n))
  expect_identical(as.character(t$label[nrow(t)]), "Missing")
  expect_identical(gsub(" +", " ", t$Control[nrow(t)]), sprintf("2 (%.1f)", 100 * 2 / n))
})

test_that("SR1444 SR1475: an odds ratio with no responder in a group is NE; the limits follow conf_level, the texts too", {
  skip_if_not_installed("cardx")
  skip_if_not_installed("haven")
  d <- rs_study()
  s <- rs_data(d)
  none <- Find(function(v) any(tapply(s$cat == v, s$TRT01P, sum) == 0), c("NE", "CR", "PD"))
  skip_if(is.null(none))
  zero <- names(which(tapply(s$cat == none, s$TRT01P, sum) == 0))[1L]
  ref <- setdiff(rs_groups, zero)[1L]
  t <- rs_table(d, paste0("responders: [", none, "]"), paste("ref_group:", ref), paste0("compare: [", zero, "]"),
                "stats: [rate, odds_ratio]", "conf_level: 0.9")$table
  expect_identical(as.character(t$label), c("Responders, n (%)", "90% CI", "Odds ratio (90% CI)"))
  expect_identical(t[[zero]][c(1L, 3L)], c("0", "NE"))
})

test_that("SR1441 SR1442 SR1472 SR1474: what cannot be stops, saying what to write", {
  skip_if_not_installed("cardx")
  skip_if_not_installed("haven")
  d <- rs_study()
  stops <- function(..., study = d) tryCatch({ suppressWarnings(rs_table(study, ...)); "no stop" }, error = conditionMessage)
  expect_match(stops("stats: [rate, odds_ratio]"), "odds_ratio needs ref_group", fixed = TRUE)
  expect_match(stops("stats: [rate, pvalue]"), "pvalue needs ref_group", fixed = TRUE)
  expect_match(stops("stats: [rate, diff]"), "diff needs ref_group", fixed = TRUE)
  expect_match(stops("compare: [Drug X low]"), "compare needs ref_group", fixed = TRUE)
  # (the default stats have a diff and leave it out without ref_group, silently)
  expect_identical(stops(), "no stop")
  expect_match(stops("ref_group: Control", "test: cmh"), "cmh needs strata", fixed = TRUE)
  expect_match(stops("ref_group: Control", "stats: [pvalue]", "test: cmh"), "cmh needs strata", fixed = TRUE)
  expect_match(stops("ref_group: Control", "stats: [pvalue]", "strata: [STRATA1]"), "write test: cmh", fixed = TRUE)
  expect_match(stops("ref_group: Control", "test: cmh", "strata: [STRATA1]"), "add pvalue to stats", fixed = TRUE)
  expect_match(stops("responders: [CR, Pr]"), "Pr is not a value of AVALC; its values are CR, PR, SD, PD, NE", fixed = TRUE)
  expect_match(stops("ref_group: Controll", "stats: [pvalue]"), "the groups of TRT01P in the data are Control", fixed = TRUE)
  expect_match(stops(study = rs_study(twice = TRUE)), "1 subject has more than one record of BOR (the first: ", fixed = TRUE)
})

test_that("SR1438: the control group keeps its column, empty, with comparison rows alone too", {
  skip_if_not_installed("cardx")
  skip_if_not_installed("haven")
  d <- rs_study()
  r <- rs_table(d, "ref_group: Control", "stats: [pvalue, odds_ratio]")
  expect_identical(intersect(names(r$table), rs_groups), rs_groups)
  expect_identical(trimws(r$table$Control), c("", ""))
  expect_true(all(nzchar(trimws(r$table[["Drug X high"]]))))
})

test_that("SR1432 SR1435 SR1436 SR1439 SR1440: the arguments that must be given, and the defaults", {
  a <- tfl_arg_defs(template = "tflspec_v1/t_response")
  expect_setequal(a$name[a$tier == "required"], c("param", "by", "population"))
  # (the shipped file itself: the defaults as written)
  df <- lapply(yaml::read_yaml(file.path(tfl_series_dir("tflspec_v1"), "templates", "t_response.yml"),
                               handlers = list(series = as.character, r = as.character))$params, `[[`, "default")
  expect_identical(df$responders, c("CR", "PR"))
  expect_identical(df$stats, c("rate", "diff", "categories"))
  expect_identical(c(df$rate_ci_method, df$risk_diff_method, df$test), c("clopper-pearson", "newcombe", "fisher"))
  expect_identical(unlist(df$formats), c(rate = 1L, diff = 1L, odds_ratio = 2L, pvalue = 4L))
  expect_null(df$ref_group)
})

test_that("SR1435 SR1437 SR1439: with ref_group alone the difference is shown, no odds ratio and no p-value; value_labels and labels", {
  skip_if_not_installed("cardx")
  skip_if_not_installed("ratesci")
  skip_if_not_installed("haven")
  d <- rs_study()
  t <- rs_table(d, "ref_group: Control", "value_labels: {AVALC: {CR: Complete response}}", "labels: {rate_ci: Exact limits}")$table
  expect_identical(as.character(t$label), c("Responders, n (%)", "Exact limits", "Difference, % (95% CI)", "Complete response",
                                            "PR", "SD", "PD", "NE"))
})

test_that("SR1440: nobody, or everybody, responds in both groups: the p-value's cell is NE as the odds ratio's, the other group's is its own", {
  skip_on_cran()
  for (p in c("cardx", "haven", "ratesci")) skip_if_not_installed(p)
  d <- rs_study()
  f <- list.files(d, "^adrs[.]xpt$", recursive = TRUE, full.names = TRUE)
  base <- as.data.frame(haven::read_xpt(f))
  s <- rs_data(d)
  # (a record for each subject, so that everybody can respond)
  lack <- s[!s$USUBJID %in% base$USUBJID[base$PARAMCD == "BOR"], ]
  if (nrow(lack)) {
    add <- base[rep(which(base$PARAMCD == "BOR")[1L], nrow(lack)), ]
    add[c("USUBJID", "TRT01P")] <- lack[c("USUBJID", "TRT01P")]
    base <- rbind(base, add)
  }
  tests <- list(fisher = "test: fisher", chisq = "test: chisq", cmh = c("test: cmh", "strata: [SEX]"))
  for (all in c("PD", "CR")) {
    x <- base
    x$AVALC[x$PARAMCD == "BOR" & x$TRT01P %in% rs_groups[1:2]] <- all
    haven::write_xpt(x, f, version = 5)
    s <- rs_data(d)
    two <- s[s$TRT01P %in% rs_groups[c(1L, 3L)], ]
    for (n in names(tests)) {
      t <- suppressWarnings(rs_table(d, "ref_group: Control", "stats: [odds_ratio, pvalue]", tests[[n]]))$table
      cell <- function(row, g) trimws(as.character(t[t$label == row, g]))
      info <- paste(all, n)
      expect_identical(cell("p-value", rs_groups[2L]), "NE", info = info)
      expect_identical(cell("Odds ratio (95% CI)", rs_groups[2L]), "NE", info = info)
      expect_identical(cell("p-value", rs_groups[1L]), "", info = info)
      p <- switch(n,
        fisher = stats::fisher.test(two$TRT01P, two$resp)$p.value,
        chisq = stats::chisq.test(two$TRT01P, two$resp)$p.value,
        cmh = stats::mantelhaen.test(table(two$TRT01P, two$resp, two$SEX), correct = FALSE)$p.value)
      expect_identical(cell("p-value", rs_groups[3L]), if (p < 1e-4) "<0.0001" else sprintf("%.4f", p), info = info)
    }
  }
})

test_that("t_response prints a p-value below the last decimal as <0.0001 and <0.01 as well", {
  skip_if_not_installed("cardx")
  skip_if_not_installed("haven")
  d <- rs_study()
  # (every subject of Drug X high responds, none of Control does)
  for (f in list.files(d, "^adrs[.]xpt$", recursive = TRUE, full.names = TRUE)) {
    x <- as.data.frame(haven::read_xpt(f))
    s <- as.data.frame(haven::read_xpt(list.files(d, "^adsl[.]xpt$", recursive = TRUE, full.names = TRUE)[1L]))
    grp <- s$TRT01P[match(x$USUBJID, s$USUBJID)]
    k <- x$PARAMCD == "BOR"
    x$AVALC[k & grp == "Drug X high"] <- "CR"
    x$AVALC[k & grp == "Control"] <- "PD"
    haven::write_xpt(x, f, version = 5)
  }
  for (x in list(list(4, "<0.0001"), list(2, "<0.01"))) {
    t <- rs_table(d, "ref_group: Control", "compare: [Drug X high]", "stats: [rate, pvalue]",
                  paste0("formats: {pvalue: ", x[[1L]], "}"))$table
    expect_identical(trimws(t[["Drug X high"]][t$label == "p-value"]), x[[2L]], info = x[[1L]])
  }
})
