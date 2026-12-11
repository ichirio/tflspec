# ============================================================================
#  The catalogs an ARD spec is checked against and written from
# ----------------------------------------------------------------------------
#  Which methods an analysis may name (tfl_ard_methods()) and which statistics it
#  may ask for (tfl_ard_statistics()).  The built-in ones below are the default;
#  a company's own are passed as `methods =` / `statistics =` to the
#  functions that use them (a data frame, or the path of its part file,
#  ard_methods.yml / ard_statistics.yml: R/ard_parts.R, R/part_files.R).  The options
#  tflspec.ard_methods / tflspec.ard_statistics carry them inside a call
#  (.set_catalogs(), .with_code_context()); nothing new reads them.
# ============================================================================

# The statistics an ARD analysis may ask for.  `kind` says which methods
# give it: continuous (in statistic = of ard_summary()), categorical
# (ard_tabulate(), ard_tabulate_value(), hierarchical ...), missing
# (ard_missing()) or result (what a CI / test / model gives: statistics
# keeps some of them).  A continuous statistic without `fun` is cards' own
# (continuous_summary_fns()); one with `fun` is computed by that function
# of the non-missing values, written into the ARD program.  `fmt` is the
# format stat_fmt gets unless the method or the analysis says another:
# xx.x (1 decimal), xx.x% (a proportion as a percent), xx.x*1000 (times
# 1000), a number of decimals, or pvalue (<0.001 / 0.xxx).
.ard_statistics_builtin <- function() {
  q <- function(p) sprintf(
    "function(x) stats::quantile(x, %s, type = 2, names = FALSE)", p)
  ci <- function(sign, tr = "x", back = "") sprintf(
    "function(x) %s(mean(%s) %s stats::qt(0.975, length(x) - 1) * stats::sd(%s) / sqrt(length(x)))",
    back, tr, sign, tr)
  pos <- function(body) paste0("function(x) if (any(x <= 0)) NA_real_ else ",
                               body)
  gci <- function(sign) pos(sprintf(
    "exp(mean(log(x)) %s stats::qt(0.975, length(x) - 1) * stats::sd(log(x)) / sqrt(length(x)))",
    sign))
  rows <- list(
    # continuous: cards
    c("N", "continuous", "cards", "Number of non-missing values", "xx", ""),
    c("mean", "continuous", "cards", "Mean", "xx.x", ""),
    c("sd", "continuous", "cards", "SD", "xx.xx", ""),
    c("median", "continuous", "cards", "Median", "xx.x", ""),
    c("p25", "continuous", "cards", "Q1 (25th percentile)", "xx.x", ""),
    c("p75", "continuous", "cards", "Q3 (75th percentile)", "xx.x", ""),
    c("min", "continuous", "cards", "Min", "xx", ""),
    c("max", "continuous", "cards", "Max", "xx", ""),
    # continuous: computed
    c("se", "continuous", "spread", "SE of the mean", "xx.xx",
      "function(x) stats::sd(x) / sqrt(length(x))"),
    c("var", "continuous", "spread", "Variance", "xx.xx",
      "stats::var"),
    c("cv", "continuous", "spread", "CV (%)", "xx.x",
      "function(x) stats::sd(x) / mean(x) * 100"),
    c("range", "continuous", "spread", "Range (max - min)", "xx",
      "function(x) max(x) - min(x)"),
    c("iqr", "continuous", "spread", "IQR (Q3 - Q1)", "xx.x",
      "function(x) diff(stats::quantile(x, c(0.25, 0.75), type = 2, names = FALSE))"),
    c("sum", "continuous", "spread", "Sum", "xx", "sum"),
    c("p5", "continuous", "percentiles", "5th percentile", "xx.x", q("0.05")),
    c("p10", "continuous", "percentiles", "10th percentile", "xx.x", q("0.10")),
    c("p90", "continuous", "percentiles", "90th percentile", "xx.x", q("0.90")),
    c("p95", "continuous", "percentiles", "95th percentile", "xx.x", q("0.95")),
    c("mean_lcl", "continuous", "confidence limits",
      "Mean: lower 95% confidence limit (t)", "xx.x", ci("-")),
    c("mean_ucl", "continuous", "confidence limits",
      "Mean: upper 95% confidence limit (t)", "xx.x", ci("+")),
    c("geo_mean", "continuous", "log scale", "Geometric mean", "xx.xx",
      pos("exp(mean(log(x)))")),
    c("geo_sd", "continuous", "log scale", "Geometric SD", "xx.xx",
      pos("exp(stats::sd(log(x)))")),
    c("geo_cv", "continuous", "log scale", "Geometric CV (%)", "xx.x",
      pos("sqrt(exp(stats::sd(log(x))^2) - 1) * 100")),
    c("geo_lcl", "continuous", "log scale",
      "Geometric mean: lower 95% confidence limit", "xx.xx", gci("-")),
    c("geo_ucl", "continuous", "log scale",
      "Geometric mean: upper 95% confidence limit", "xx.xx", gci("+")),
    c("log_mean", "continuous", "log scale", "Mean of log values", "xx.xxx",
      pos("mean(log(x))")),
    c("log_sd", "continuous", "log scale", "SD of log values", "xx.xxx",
      pos("stats::sd(log(x))")),
    # categorical
    c("n", "categorical", "counts", "n (subjects / records in the level)",
      "xx", ""),
    c("N", "categorical", "counts", "N (the denominator)", "xx", ""),
    c("p", "categorical", "counts", "Percent (n / N)", "xx.x%", ""),
    c("n_cum", "categorical", "counts", "Cumulative n", "xx", ""),
    c("p_cum", "categorical", "counts", "Cumulative percent", "xx.x%", ""),
    # missing
    c("N_obs", "missing", "missing", "Number of records", "xx", ""),
    c("N_miss", "missing", "missing", "Missing", "xx", ""),
    c("N_nonmiss", "missing", "missing", "Non-missing", "xx", ""),
    c("p_miss", "missing", "missing", "Percent missing", "xx.x%", ""),
    c("p_nonmiss", "missing", "missing", "Percent non-missing", "xx.x%", ""),
    # results of CIs, tests, models, survival
    c("estimate", "result", "estimates", "Estimate", "xx.xx", ""),
    c("conf.low", "result", "estimates", "Lower confidence limit", "xx.xx", ""),
    c("conf.high", "result", "estimates", "Upper confidence limit", "xx.xx", ""),
    c("std.error", "result", "estimates", "Standard error", "xx.xxx", ""),
    c("estimate1", "result", "estimates", "Estimate of group 1", "xx.xx", ""),
    c("estimate2", "result", "estimates", "Estimate of group 2", "xx.xx", ""),
    c("statistic", "result", "tests", "Test statistic", "xx.xx", ""),
    c("parameter", "result", "tests", "Degrees of freedom", "xx.x", ""),
    c("p.value", "result", "tests", "p-value", "pvalue", ""),
    c("conf.level", "result", "estimates", "Confidence level", "xx.xx", ""),
    c("n.risk", "result", "survival", "Number at risk", "xx", ""),
    c("n.event", "result", "survival", "Number of events", "xx", ""))
  m <- do.call(rbind, rows)
  d <- data.frame(statistic = m[, 1], kind = m[, 2], group = m[, 3],
                  label = m[, 4], fmt = m[, 5], fun = m[, 6],
                  stringsAsFactors = FALSE)
  d$note <- ""
  d$note[d$group == "log scale"] <- "computed on log(x); NA when a value is 0 or below"
  d$note[d$statistic == "N" & d$kind == "continuous"] <- "the missing are counted by the method `missing`"
  d$fun[!nzchar(d$fun)] <- NA
  d$note[!nzchar(d$note)] <- NA
  d
}

# The keywords an analysis's `method` may name, and the call each stands for.
.ard_methods_builtin <- function() {
  # the event as every writer writes it
  s <- .tte_surv("AVAL", "CNSR")
  d <- data.frame(
    method = c("continuous", "categorical", "dichotomous", "missing",
               "hierarchical", "max", "subjects", "total_n",
               "proportion_ci", "mean_ci", "ttest", "wilcox", "chisq",
               "fisher", "cmh", "prop_diff", "lsmeans", "lsmeans_diff", "km",
               "logrank", "abnormal", "incidence_rate", "regression", "anova",
               "kruskal", "paired_ttest", "paired_wilcox", "mcnemar",
               "km_diff", "custom"),
    # the name a person reads (a GUI's choice, a heading); `note` says more
    label = c("Summary statistics", "Counts and percents",
              "Count of one level", "Missing counts",
              "Nested counts (e.g. SOC / PT)", "Worst level per subject",
              "Subjects with a record", "Number of subjects",
              "Proportion with CI", "Mean with CI", "t test",
              "Wilcoxon rank-sum test", "Chi-square test",
              "Fisher's exact test", "Cochran-Mantel-Haenszel test",
              "Difference in proportions", "Least-squares means",
              "Difference in least-squares means", "Kaplan-Meier estimates",
              "Log-rank test", "Abnormal post-baseline values",
              "Incidence rate", "Model estimates", "ANOVA / ANCOVA table",
              "Kruskal-Wallis test", "Paired t test",
              "Wilcoxon signed-rank test", "McNemar's test",
              "Difference in Kaplan-Meier estimates", "Custom R code"),
    call = c("cards::ard_summary", "cards::ard_tabulate",
             "cards::ard_tabulate_value", "cards::ard_missing",
             "cards::ard_stack_hierarchical", "cardx::ard_tabulate_max",
             "(subjects)", "cards::ard_total_n",
             "cardx::ard_categorical_ci", "cardx::ard_continuous_ci",
             "cardx::ard_stats_t_test", "cardx::ard_stats_wilcox_test",
             "cardx::ard_stats_chisq_test", "cardx::ard_stats_fisher_test",
             "cardx::ard_stats_mantelhaen_test", "cardx::ard_stats_prop_test",
             "cardx::ard_emmeans_emmeans", "cardx::ard_emmeans_contrast",
             "cardx::ard_survival_survfit", "cardx::ard_survival_survdiff",
             "cardx::ard_tabulate_abnormal", "cardx::ard_incidence_rate",
             "cardx::ard_regression", "cardx::ard_car_anova",
             "cardx::ard_stats_kruskal_test", "cardx::ard_stats_paired_t_test",
             "cardx::ard_stats_paired_wilcox_test",
             "cardx::ard_stats_mcnemar_test", "cardx::ard_survival_survfit_diff",
             "(code)"),
    kind = c("continuous", "categorical", "categorical", "missing",
             "categorical", "categorical", "categorical", "none", "none",
             "none", "none", "none", "none", "none", "none", "none", "none",
             "none", "none", "none", "none", "none", "none", "none", "none",
             "none", "none", "none", "none", "none"),
    defaults = c("", "", "", "", "denominator = population, id = <id>",
                 "denominator = population, id = <id>", "", "", "", "",
                 "", "", "", "", "", "", "", "", "", "", "", "", "", "", "",
                 "", "", "", "", ""),
    statistics = c("", "", "", "", "", "", "", "", "", "", "", "", "",
                   "", "", "", "", "", "", "", "", "", "", "", "", "", "",
                   "", "", ""),
    formats = c("", "", "", "", "", "", "", "", paste(
      "estimate=xx.x% | conf.low=xx.x% | conf.high=xx.x%"),
      "estimate=xx.x | conf.low=xx.x | conf.high=xx.x", "", "", "", "",
      "", "", "", "", "", "", "", "", "", "", "", "", "", "", "", ""),
    note = c(
      "summary statistics of numeric variables",
      "counts and percents of each level",
      "counts of one level (args: value = list(VAR = \"Y\"))",
      "missing and non-missing counts",
      "nested subject counts, outermost variable first (SOC | PT)",
      "the worst level per subject; variables = the graded variable",
      "subjects with a record of the data (after where); variables = a name for the count",
      "number of subjects; variables blank",
      "confidence interval of a proportion (args: method = \"wilson\" ...); statistics keep some of estimate, conf.low, conf.high",
      "confidence interval of a mean (args: conf.level = 0.9 ...); statistics keep some of estimate, conf.low, conf.high",
      "two-sample t test between the `by` groups (two of them)",
      "Wilcoxon rank-sum test between the `by` groups (two of them)",
      "chi-square test of variables x by",
      "Fisher's exact test of variables x by",
      "CMH test of variables x by, within the strata (strata column, e.g. a stratification factor)",
      "difference in proportions between the two `by` groups, with its CI; variables = a logical / 0-1 response",
      "LS means of a model by arm, e.g. ANCOVA (args: formula = CHG ~ TRT01P + BASE, method = \"lm\", response_type = \"continuous\"); by and variables blank",
      "differences in LS means between arms, with CI and p-value (args as for lsmeans); by and variables blank",
      sprintf("Kaplan-Meier survival at times, or quantiles of the time to event (args: y = \"%s\", times = c(6, 12) or probs = 0.5); variables = the arm; the interval's transformation is method.args = list(conf.type = ) of the defaults column: log-log (SAS PROC LIFETEST's default, which differs from survfit's own default, log) unless args gives method.args; a company's ARD methods may say another", s),
      sprintf("log-rank test between arms (args: formula = %s ~ TRT01P); by and variables blank", s),
      "subjects with an abnormal post-baseline value, by baseline (args: postbaseline = ANRIND, baseline = BNRIND, id = USUBJID); variables blank",
      "events per person-time with CI (args: time = <person-time column>, count = <events column>, id = USUBJID); variables blank",
      sprintf("a model's estimates with CI, e.g. a Cox model's hazard ratio (args: formula = %s ~ TRTA, method = \"coxph\", package = \"survival\", exponentiate = TRUE) or a logistic model's odds ratio (method = \"glm\", method.args = list(family = binomial), exponentiate = TRUE); by and variables blank", s),
      "a model's ANOVA table, type II or III (args: x = lm(CHG ~ TRTA + BASE, data = data), type = \"III\"); by and variables blank",
      "Kruskal-Wallis test across the `by` groups (two or more)",
      "paired t test between the two `by` levels (e.g. two visits) of each subject (args: id = USUBJID)",
      "Wilcoxon signed-rank test between the two `by` levels of each subject (args: id = USUBJID)",
      "McNemar's test of variables x by, paired data (one record a subject, e.g. a baseline and a post-baseline response)",
      sprintf("differences in Kaplan-Meier survival between the arms at times, with CI (args: x = survival::survfit(%s ~ TRTA, data = data), times = c(6, 12)); by and variables blank; x is your own survfit() call and gets nothing added: write conf.type = in it (the sample standard's default for the interval is log-log, SAS PROC LIFETEST's default, while survfit's own is log; a company's ARD methods may say another)", s),
      "any R code in `code`; data and population are bound"),
    stringsAsFactors = FALSE)
  # the Kaplan-Meier interval's transformation: the sample standard's is
  # log-log (SAS PROC LIFETEST's default), not survfit's own, log.  The one
  # place a figure reads it too (.km_conf_type_default()); a company's
  # catalog says its own.
  d$defaults[d$method %in% c("km", "km_diff")] <- 'method.args = list(conf.type = "log-log")'
  # since 2026-11-03: AE event counts and the one-sample, balance, rate and
  # one-way tests clinical tables use, each its function by another name
  more <- data.frame(
    method = c("hierarchical_count", "onesample_ttest", "onesample_wilcox",
               "smd", "poisson", "oneway", "aov", "mcnemar_long"),
    label = c("Nested event counts", "One-sample t test",
              "One-sample Wilcoxon signed-rank test",
              "Standardized mean difference", "Poisson rate test",
              "One-way ANOVA (Welch)", "Analysis of variance",
              "McNemar's test, long data"),
    call = c("cards::ard_stack_hierarchical_count",
             "cardx::ard_stats_t_test_onesample",
             "cardx::ard_stats_wilcox_test_onesample", "cardx::ard_smd_smd",
             "cardx::ard_stats_poisson_test", "cardx::ard_stats_oneway_test",
             "cardx::ard_stats_aov", "cardx::ard_stats_mcnemar_test_long"),
    kind = "none", defaults = c("denominator = population", rep("", 7L)),
    statistics = "", formats = "",
    note = c(
      "events (records, not subjects) at each level of a hierarchy, e.g. AEBODSYS | AEDECOD; with by and denominator for the overall column (args: overall = TRUE)",
      "one-sample t test of each variable's mean against mu, e.g. the change from baseline in each arm (by), with CI (args: mu = 0)",
      "one-sample Wilcoxon signed-rank test of each variable against mu, in each `by` group (args: mu = 0, conf.int = TRUE)",
      "standardized mean difference between the two `by` groups, e.g. baseline balance (args: std.error = TRUE)",
      "exact Poisson test of a rate, or the ratio of two arms' rates (by, two levels); variables are the events and the person-time columns, in that order",
      "one-way ANOVA across the groups, not assuming equal variances (args: formula = AGE ~ TRT01A); by and variables blank",
      "analysis of variance of a model (args: formula = CHG ~ TRTA + BASE); by and variables blank",
      "McNemar's test on long data, a record per subject and `by` level, e.g. baseline and week 12 responses (args: id = USUBJID)"),
    stringsAsFactors = FALSE)
  # since 2026-11-04: the record counts, labels, nested-model test, effect
  # sizes, Mood's test and the model checks, each its function by another
  # name
  more2 <- data.frame(
    method = c("records", "labels", "nested_models", "regression_basic",
               "cohens_d", "hedges_g", "paired_cohens_d", "paired_hedges_g",
               "mood", "vif", "wald"),
    label = c("Number of records", "Variable labels",
              "Test of nested models", "Model estimates (basic)",
              "Cohen's d", "Hedges' g", "Paired Cohen's d",
              "Paired Hedges' g", "Mood's test of scale",
              "Variance inflation factors", "Wald test of model terms"),
    call = c("cards::ard_tabulate_rows", "cards::ard_attributes",
             "cardx::ard_stats_anova", "cardx::ard_regression_basic",
             "cardx::ard_effectsize_cohens_d", "cardx::ard_effectsize_hedges_g",
             "cardx::ard_effectsize_paired_cohens_d",
             "cardx::ard_effectsize_paired_hedges_g",
             "cardx::ard_stats_mood_test", "cardx::ard_car_vif",
             "cardx::ard_aod_wald_test"),
    kind = "none", defaults = "", statistics = "", formats = "",
    note = c(
      "the number of records (rows, not subjects) in each `by` group, e.g. the number of adverse events per arm; variables blank",
      "the variables' labels (and classes), e.g. for a table's row headings",
      "nested models compared, e.g. a treatment-by-subgroup interaction (args: formulas = list(AVALC ~ TRTA + SEX, AVALC ~ TRTA * SEX), method = \"glm\", method.args = list(family = binomial)); by and variables blank",
      "a model's estimates with fewer columns than `regression` (args: formula = CHG ~ TRTA + BASE, method = \"lm\"); by and variables blank",
      "Cohen's d between the two `by` groups, with CI",
      "Hedges' g (Cohen's d corrected for small samples) between the two `by` groups, with CI",
      "Cohen's d of paired data, the two `by` levels of each subject (args: id = USUBJID)",
      "Hedges' g of paired data, the two `by` levels of each subject (args: id = USUBJID)",
      "Mood's two-sample test of scale between the `by` groups (two of them)",
      "variance inflation factors of a model's terms (args: x = lm(CHG ~ TRTA + BASE + AGE, data = data)); by and variables blank",
      "Wald tests of a model's terms (args: x = glm(AVALN ~ TRTA + SEX, family = binomial, data = data)); by and variables blank"),
    stringsAsFactors = FALSE)
  # since 2026-11-05: the functions that run other analyses (the rows whose
  # `parent` names this one), each its function by another name
  more3 <- data.frame(
    method = names(.ard_wrapper_keywords),
    label = c("Several analyses together", "Within each subgroup",
              "Each pair of groups"),
    call = unname(.ard_wrapper_keywords),
    kind = "none", defaults = "", statistics = "", formats = "",
    note = c(
      "runs the analyses whose `parent` is this one on the same data, by the same `by` (e.g. a demographics table's summaries and counts; overall = TRUE for a Total column)",
      "runs the analysis whose `parent` is this one within each level of `strata` (and `by`), e.g. a response rate's difference in each subgroup of a forest plot's table",
      "runs the analysis whose `parent` is this one for each pair of levels of the one column in `variables`, e.g. each arm against placebo (args: include = \"Placebo\")"),
    stringsAsFactors = FALSE)
  last <- nrow(d)
  d <- rbind(d[-last, ], more, more2, more3, d[last, ])
  rownames(d) <- NULL
  # a method that calls no function (SR0924): `subjects` counts the
  # subjects with a record, `custom` is its row's R code; "" calls `call`
  d$form <- ifelse(d$method == "subjects", "subjects", ifelse(d$method == "custom", "code", ""))
  # a categorical method's program counts a blank text value as missing,
  # not as a level (SR0923; a company's catalog may say otherwise)
  d$blank_as_missing <- ifelse(d$method == "categorical", "true", "")
  d
}

#' The methods an analysis row may name
#'
#' An analysis's `method` is one of these keywords, or the name of any
#' function, `pkg::fun` (every `cards::ard_*` and `cardx::ard_*` among
#' them), which is called as `pkg::fun(data, by = , variables = , ...)` with
#' the analysis data first, `by` and `variables` when the row gives them,
#' and the row's `args` after them.  A function whose first argument is not
#' the data (`cardx::ard_survival_survdiff(formula, data)`) takes it the same
#' way once `args` names the first one (`formula = ...`).  The row's
#' `strata` and `denominator` columns are passed as those arguments.
#'
#' The function a keyword calls (its `call`: `cards::ard_summary`,
#' `cards::ard_stack_hierarchical` ...) is that keyword's analysis: it gets
#' the same `statistic =` from `statistics`, the same defaults and the same
#' formats, so either name writes the same code.
#'
#' A function of the study's own is a method too, by its plain name
#' (`ard_riskdiff_mn`), when the study key `source` names the R file that
#' defines it (the ARD program sources it first).  It is called the same
#' way: it takes the analysis data first, `by` and `variables` as bare
#' column names, and gives a cards ARD (class `card`); `population` is
#' there to pass in `args` (`denominator = population`).
#'
#' In `args` and `code`, `data` is the analysis data and `population` the
#' population's subjects.  `args` is read as the arguments of a call, in
#' any order.
#'
#' The `defaults` are read as the arguments of a call too (a nested
#' `list(...)` is one argument).  A row's `args` that gives the same name
#' replaces the default whole: `method.args = list(...)` of a row replaces
#' the default's `method.args`.  The Kaplan-Meier interval's transformation
#' is one: the `defaults` of `km` and `km_diff` are `method.args =
#' list(conf.type = "log-log")` in the sample standard, which is SAS PROC
#' LIFETEST's default and differs from survfit's own default, log.  A
#' company's methods (`methods =`, `options(tflspec.ard_methods = )`) may say
#' another.  The Kaplan-Meier figures read it when their own `conf_type` is
#' not given.  A row that writes the model itself (`x =
#' survival::survfit(...)`) is the author's own R call and gets nothing added.
#'
#' Each keyword has a `label` -- the name a person reads, for a GUI's choice
#' or a heading -- and a one-line `note`, and names its function (`(subjects)` and `(code)` are the two
#' built into the engine), its `kind` -- how its `statistics` are passed:
#' `continuous`, `categorical` or `none` -- the arguments it gets unless
#' `args` gives them (`<id>` stands for the subject key), its default
#' statistics and formats.
#'
#' The catalog is the built-in one unless a function that uses it is given
#' `methods =`: a data frame, or the path of its part file
#' (`ard_methods.yml`, [tfl_read_ard_methods()]).
#'
#' A catalog without a `label` column (one written before it was added)
#' gets the method's own name as its label.
#'
#' @return A data frame: `method`, `label`, `call`, `kind`, `defaults`,
#'   `statistics`, `formats`, `note`, `form` (a method that calls no
#'   function: `subjects`, `code`; blank: it calls `call`) and
#'   `blank_as_missing` (`true`: the report program counts a blank text value
#'   as missing, not as a level).
#' @examples
#' tfl_ard_methods()[, c("method", "label", "note")]
#' @export
tfl_ard_methods <- function() {
  m <- getOption("tflspec.ard_methods") %||% .ard_methods_builtin()
  m[] <- lapply(m, function(v) ifelse(is.na(v), "", v))
  if (!"label" %in% names(m)) m$label <- ""
  m$label[!nzchar(m$label)] <- m$method[!nzchar(m$label)]
  m[c("method", "label", setdiff(names(m), c("method", "label")))]
}

# The default transformation of the Kaplan-Meier interval: the `conf.type` of
# the `method.args = list(...)` in the `defaults` of the `km` method of the
# ARD methods catalog in use (tfl_ard_methods()).  NULL when the catalog
# says none (survfit's own default, log, then applies).  The figures' KM fit
# reads it when their own conf type is not given.
.km_conf_type_default <- function(keys = tfl_ard_methods()) {
  k <- match("km", keys$method)
  d <- if (!is.na(k)) keys$defaults[k]
  if (!length(d) || is.na(d) || !nzchar(d)) return(NULL)
  a <- tryCatch(.args_list(d), error = function(e) list())
  ma <- a[["method.args"]]
  ct <- if (is.call(ma)) as.list(ma)[-1L][["conf.type"]]
  if (is.character(ct) && length(ct) == 1L && !is.na(ct) && nzchar(ct)) ct else NULL
}

#' The statistics an ARD analysis may ask for
#'
#' Each statistic's `kind` -- which methods give it: `continuous`,
#' `categorical`, `missing`, or `result` (what a confidence interval, a test
#' or a model gives) --, its label, the format its `stat_fmt` gets unless the
#' method or the analysis gives another, and, for the continuous statistics
#' cards does not compute itself (CV, geometric mean, percentiles ...), the R
#' function written into the ARD program.
#'
#' An analysis's `formats` are `statistic=format` pairs, `|` between them
#' (`mean=xx.xx | sd=xx.xxx`); `VARIABLE:statistic=format` for one variable
#' only.  A format is `xx.x` (as many x after the point as decimals),
#' `xx.x%` (a proportion as a percent), `xx.x*1000` (the value times 1000,
#' with that many decimals: a rate per 1,000 person-years written from a
#' rate per person-year), a number of decimals, or `pvalue` (`<0.001`, else
#' 3 decimals).
#'
#' The catalog is the built-in one unless a function that uses it is given
#' `statistics =`: a data frame, or the path of its part file
#' (`ard_statistics.yml`, [tfl_read_ard_statistics()]).
#'
#' @param kind Only the statistics of these kinds; `NULL` for all.
#' @return A data frame: `statistic`, `kind`, `group`, `label`, `fmt`,
#'   `fun`, `note`.
#' @export
tfl_ard_statistics <- function(kind = NULL) {
  d <- getOption("tflspec.ard_statistics") %||% .ard_statistics_builtin()
  if (!is.null(kind)) d <- d[d$kind %in% kind, , drop = FALSE]
  rownames(d) <- NULL
  d
}

# Use `statistics` / `methods` (when given: a data frame, or the path of its
# part file, .spec_part_file()) for the rest of the CALLER:
#   old <- .set_catalogs(statistics, methods); on.exit(options(old), add = TRUE)
.set_catalogs <- function(statistics = NULL, methods = NULL) {
  new <- list(tflspec.ard_statistics = .spec_part_file(statistics, "statistics"),
              tflspec.ard_methods = .spec_part_file(methods, "methods"))
  new <- new[!vapply(new, is.null, NA)]
  if (length(new)) options(new) else list()
}

#' An empty ARD spec
#'
#' The five sheets with their columns and no rows, and the `study` key a
#' new spec starts with: `id` (the subject key).  The ARD's place is fixed
#' (each report's `output/ard/report/<id>.rds`, a run's collected
#' `output/ard/ard.rds`), so no key names it.
#'
#' @return A list of data frames: `study`, `datasets`, `populations`,
#'   `analysis_data`, `analyses`.
#' @export
tfl_ard_spec_template <- function() {
  out <- lapply(.ard_spec_sheets, function(cols)
    as.data.frame(stats::setNames(replicate(length(cols), character(),
                                            simplify = FALSE), cols),
                  stringsAsFactors = FALSE))
  out$study <- data.frame(key = "id", value = .subject_key(),
                          stringsAsFactors = FALSE)
  out
}
