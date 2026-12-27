# The value maker of the every-argument walks (test-every-arg-yaml.R,
# test-every-param-yaml.R): for one row of tfl_arg_defs(), 2-3 values that
# its type takes and that differ from its default, `!unset` too where the
# argument allows it.  A type or an input form this file does not know stops,
# naming the function and the argument: a new one cannot slip through.
# Fictional values only (the bundled ADaM data's column names).

# the input forms and the type kinds known here (a new one stops)
as_forms <- c("pick", "text", "condition", "table", "r")
as_kinds <- c("string", "integer", "number", "logical", "column", "level", "stat",
              "template", "enum", "colour", "date", "function", "tilde", "r",
              "formula", "guard", "object", "call", "list", "vec", "map", "rows",
              "step", "either")

# a scalar kind's values: two of them, all valid for the kind
as_scalars <- list(
  string = c("Text A", "Text B"),
  integer = c(3L, 5L),
  number = c(2.5, 4.25),
  column = c("AGE", "SEX"),
  level = c("F", "M"),
  stat = c("mean", "sd"),
  template = c("{mean} ({sd})", "{n}"),
  colour = c("#1F77B4", "#D62728"),
  date = c("2024-01-31", "2024-06-30"),
  `function` = c("mean", "median"),
  tilde = c("y ~ x", "~ AGE")
)

# R code as `!r`, by kind
as_r <- list(
  r = c("AGE > 65", "SEX == \"F\""),
  formula = c("~ AGE", "~ SEX"),
  guard = c("AGE > 65 ~ \"Older\"", "SEX == \"F\" ~ \"Female\""),
  object = c("adsl", "adae")
)

# a call<fn>: one call of each function a type names, and its arguments
as_calls <- list(
  rtf_border = function() tfl_call("rtf_border", list(top = TRUE, bottom = TRUE)),
  rtf_border_line = function() tfl_call("rtf_border_line", list(style = "double")),
  rtf_col_header = function() tfl_call("rtf_col_header", list(rows = list(c("A", "B")))),
  cell_rows = function() tfl_call("cell_rows", list(Mean = "{mean}")),
  continuous_summary_fns = function() {
    tfl_call("continuous_summary_fns", list(summaries = c("N", "mean")), package = "cards")
  },
  listing_col = function() tfl_call("listing_col", list(vars = "USUBJID")),
  rtf_watermark = function() tfl_call("rtf_watermark", list(text = "DRAFT")),
  vars = function() tfl_call("vars", list("SEX"), package = "ggplot2"),
  unit = function() tfl_call("unit", list(1, "cm"), package = "grid")
)

as_stop <- function(where, what) {
  stop(sprintf("arg_samples(): %s: %s -- teach helper-arg-samples.R this one.", where, what),
       call. = FALSE)
}

# values of a parsed type (tflspec:::.schema_type()), `n` of them at most;
# a value made of `!r` keeps its tag
as_values <- function(ty, where, n = 2L) {
  k <- ty$kind
  if (!k %in% as_kinds) as_stop(where, sprintf("type kind \"%s\"", k))
  if (k %in% names(as_scalars)) return(utils::head(as.list(as_scalars[[k]]), n))
  if (k %in% names(as_r)) return(lapply(utils::head(as_r[[k]], n), tfl_r))
  switch(k,
    logical = utils::head(list(TRUE, FALSE), n),
    enum = {
      v <- unlist(ty$args)
      utils::head(as.list(unique(c(v[1L], v[length(v)]))), n)
    },
    call = {
      fns <- unlist(ty$args)
      if (!length(fns)) return(list(as_calls$rtf_border()))
      fns <- sub("^.*::", "", fns)
      # (a pattern, label_*: one of the names R knows is no sample here)
      known <- fns[fns %in% names(as_calls)]
      if (!length(known)) as_stop(where, sprintf("call<%s>", paste(fns, collapse = ", ")))
      lapply(utils::head(known, n), function(f) as_calls[[f]]())
    },
    list = {
      el <- as_values(ty$args[[1L]], where, 2L)
      if (length(el) < 2L) el <- c(el, el)
      list(if (all(vapply(el, as_scalar, NA))) unlist(el) else el)
    },
    vec = {
      keys <- as_keys(ty$args[[1L]], where)
      el <- as_values(ty$args[[2L]], where, 2L)
      if (length(el) < 2L) el <- c(el, el)
      if (all(vapply(el, as_scalar, NA))) {
        list(stats::setNames(unlist(el), keys))
      } else {
        list(stats::setNames(el, keys))
      }
    },
    map = {
      keys <- as_keys(ty$args[[1L]], where)
      el <- as_values(ty$args[[2L]], where, 2L)
      if (length(el) < 2L) el <- c(el, el)
      list(stats::setNames(el, keys))
    },
    rows = {
      f <- unlist(ty$args)
      list(stats::setNames(as.data.frame(lapply(f, function(x) c("A", "B")),
                                         stringsAsFactors = FALSE), f))
    },
    step = as_stop(where, sprintf("step<%s> (give it in as_special)", unlist(ty$args))),
    either = {
      # the first value of each member, then the first member's second
      out <- list()
      for (m in ty$args) {
        v <- tryCatch(as_values(m, where, 1L), error = function(e) {
          if (grepl("teach helper-arg-samples", conditionMessage(e))) stop(e)
          NULL
        })
        out <- c(out, v)
      }
      out <- c(out, as_values(ty$args[[1L]], where, 2L)[-1L])
      utils::head(out[!duplicated(vapply(out, as_key, ""))], n)
    })
}

# one plain value (not R code, not a vector of several)
as_scalar <- function(e) is.atomic(e) && !is.object(e) && length(e) == 1L && is.null(names(e))

# two keys of a map's or a named vector's key type
as_keys <- function(ty, where) {
  k <- ty$kind
  v <- switch(k,
    string = c("AGE", "SEX"),
    column = c("AGE", "SEX"),
    stat = c("mean", "sd"),
    level = c("F", "M"),
    enum = unique(c(unlist(ty$args)[1L], utils::tail(unlist(ty$args), 1L))),
    as_stop(where, sprintf("a key of kind \"%s\"", k)))
  v
}

# an issue's number by each of `keys` (a named vector)
as_tag <- function(issue, keys) stats::setNames(rep(issue, length(keys)), keys)

# a value's identity, for leaving out repeats and the default
as_key <- function(v) paste(deparse(unclass(v)), collapse = "")

# values a few arguments take that their type cannot say, by `fn.arg`
# (valid in the walks' study: its data rows adsl_sub and adae_sub, its
# populations, the ARD's statistics)
as_special <- list(
  plan_append.data = function() list(list(source = "dataset", dataset = "ADSL"),
                                    list(source = "dataset", dataset = "ADAE")),
  plan_append.content = function() list(
    list(tfl_item("table_plan", list(cols = "TRT01A")))),
  plan_col_header.header = function() list(
    data.frame(line = c(1L, 1L), cols = c("Drug X", "Control"), text = c("A", "B"),
               stringsAsFactors = FALSE)),
  data.id = function() list("adae_one", "adae_two"),
  data.from = function() list("ADSL", "adsl_sub"),
  data.population = function() list("SAF", "ITT", tfl_unset()),
  # (a row's variables from another of its report's rows, SR1195)
  data.join = function() {
    list(list(data = "adsl_sub", vars = list(BASE_AGE = "AGE"), by = "USUBJID"),
         list(data = "adsl_sub", vars = list("AGE", "SEX"), by = "USUBJID"))
  },
  data.levels = function() list(list(SEX = c("F", "M")), list(SEX = c("M", "F"), RACE = c("WHITE", "ASIAN"))),
  data.subjects_in = function() list("adsl_sub", "none", tfl_unset()),
  # (the join's by, 1-10-3-2: with subjects_in, ea_with)
  data.subjects_by = function() list(c("STUDYID", "USUBJID"), tfl_unset()),
  data.code = function() list(tfl_r("adae_sub <- adae")),
  data.then = function() list(tfl_r("head(10)")),
  analysis.method = function() list("cards::ard_tabulate"),
  analysis.data = function() list("adae_sub"),
  analysis.statistics = function() list(c("N", "mean"), tfl_unset()),
  analysis.denominator = function() list("adsl_sub", tfl_unset()),
  analysis.formats = function() list(list(mean = 2L, sd = 3L), tfl_unset()),
  analysis.conditions = function() list(list(list(sexv = "F"), list(sexv = "M"))),
  data.add = function() list(c("AGE", "SEX"), tfl_unset()),
  analysis.ards = function() list(list(list(by = "TRT01A", variables = "AGE"))),
  analysis.analysis_ids = function() list(list(AGE = "AGE_ID")),
  analysis.post = function() list(tfl_r("dplyr::filter(stat_name != \"N\")"), tfl_unset()),
  analysis.code = function() list(tfl_r("cards::ard_tabulate(adsl_sub, by = TRT01A, variables = SEX)")),
  ard_tabulate.denominator = function() list("column", "cell", tfl_unset()),
  ard_hierarchical.denominator = function() list("adsl_sub", tfl_unset()),
  ard_stack_hierarchical.denominator = function() list("adsl_sub", tfl_unset()),
  ard_categorical_ci.denominator = function() list("column", "cell", tfl_unset()),
  ard_tabulate_value.denominator = function() list("column", "cell", tfl_unset()),
  ard_stats_oneway_test.formula = function() list(tfl_r("AGE ~ TRT01A")),
  ard_stats_t_test.conf.level = function() list(0.9),
  ard_stats_wilcox_test.conf.level = function() list(0.9),
  ard_stats_fisher_test.conf.level = function() list(0.9),
  ard_categorical_ci.conf.level = function() list(0.9),
  # the templates' params (tflspec_v1), valid for the walks' study
  # (the source dataset: another dataset of the study than the default)
  `tflspec_v1/*.from` = function(def) {
    list(if (identical(def$default[[1L]], "ADLB")) "ADAE" else "ADLB")
  },
  `tflspec_v1/*.subject_from` = function() list("ADLB"),
  `tflspec_v1/*.denominator` = function() list("adsl_all"),
  # (a width in characters: whole numbers, the template's default 50 aside)
  `tflspec_v1/*.axis_title_width` = function() list(30L, 70L, tfl_unset()),
  `tflspec_v1/*.col_header_n_data` = function() list("adsl_all"),
  # (a header with a line or a cell for each column variable the table has: a cell's {col1} {col2} ...)
  `tflspec_v1/*.col_header` = function() list(list(
    list(line = "1", cols = "row_label", text = "A"),
    list(line = "1", cols = ".values", span = "each", text = "{col1} {col2} {col3}"))),
  `tflspec_v1/*.formats` = function() list(list(mean = 3L, sd = 4L, p = "xx.xx%"), tfl_unset()),
  `tflspec_v1/*.population` = function() list("ITT", "EFF", tfl_unset()),
  `tflspec_v1/*.continuous` = function() list(c("AGE", "TRTDURD"), tfl_unset()),
  `tflspec_v1/*.categorical` = function() list(c("SEX", "RACE"), tfl_unset()),
  `tflspec_v1/*.value_labels` = function() list(list(SEX = list(F = "Women", M = "Men")), tfl_unset()),
  `tflspec_v1/*.by` = function(def) {
    if (identical(def$type, "column")) list("TRT01P") else list("TRT01P", c("TRT01A", "SEX"))
  },
  # (a table whose own table_plan has the columns TRT01A; t_shift's
  # header spans one by column.  tflspec_test/: the test series'
  # templates, helper-series.R)
  `tflspec_test/lab_tox_shift.by` = function() list("TRT01A"),
  `tflspec_test/orr_subgroup.by` = function() list("TRT01A"),
  `tflspec_v1/t_shift.by` = function() list("TRT01P"),
  `tflspec_v1/sample_shift_fn.by` = function() list("TRT01P"),
  `tflspec_v1/t_hierarchy.analysis_ids` = function() list(list(ANY = "ANY_AE", L2 = "PT"), tfl_unset()),
  `tflspec_v1/t_ae_sev_soc_pt.analysis_ids` = function() list(list(ANY = "ANY_AE", L2 = "PT"), tfl_unset()),
  # (the BDS templates: the sample ADLB's parameters and statistics)
  `tflspec_v1/t_by_visit.param` = function() list(c("AST", "HGB")),
  `tflspec_v1/t_by_visit.statistics` = function() list(c("N", "mean", "sd")),
  `tflspec_v1/t_by_visit.analysis_ids` = function() list(list(ALT = "ALT_V"), tfl_unset()),
  `tflspec_v1/f_trend.param` = function() list("AST"),
  `tflspec_v1/f_trend.value` = function() list("AVAL"),
  `tflspec_v1/f_trend.param_var` = function() list("PARAM"),
  `tflspec_v1/f_trend.estimate` = function() list("median"),
  `tflspec_v1/f_trend.lower` = function() list("min"),
  `tflspec_v1/f_trend.upper` = function() list("max"),
  `tflspec_v1/f_trend.colours` = function() list(c(`Drug X` = "#1F77B4", Control = "#D62728")),
  `tflspec_v1/f_trend.shapes` = function() list(c(`Drug X` = "triangle", Control = "square")),
  `tflspec_v1/f_trend.linetypes` = function() list(c(`Drug X` = "solid", Control = "dashed")),
  `tflspec_v1/f_trend.ref_y` = function() list(c(0, 10)),
  `tflspec_v1/f_trend.y_min` = function() list(0),
  `tflspec_v1/f_trend.y_max` = function() list(100),
  `tflspec_v1/f_trend.y_breaks` = function() list(c(0, 50, 100)),
  `tflspec_v1/f_trend.x_breaks` = function() list(c(0, 2, 4)),
  `tflspec_v1/f_trend.conf_level` = function() list(0.9),
  `tflspec_v1/f_trend.axis_title_width` = function() list(30),
  `tflspec_v1/f_scatter_ref.shapes` = function() list(c(`Drug X` = "triangle", Control = "square")),
  `tflspec_v1/f_scatter_ref.colours` = function() list(c(`Drug X` = "#1F77B4", Control = "#D62728")),
  `tflspec_v1/f_scatter_ref.ref_x` = function() list(c(1, 3)),
  `tflspec_v1/f_scatter_ref.ref_y` = function() list(c(1, 3)),
  `tflspec_v1/f_scatter_ref.x_min` = function() list(0),
  `tflspec_v1/f_scatter_ref.x_max` = function() list(100),
  `tflspec_v1/f_scatter_ref.y_min` = function() list(0),
  `tflspec_v1/f_scatter_ref.y_max` = function() list(100),
  `tflspec_v1/f_scatter_ref.x_breaks` = function() list(c(0, 50, 100)),
  `tflspec_v1/f_scatter_ref.y_breaks` = function() list(c(0, 50, 100)),
  `tflspec_v1/f_scatter_ref.axis_title_width` = function() list(30),
  `tflspec_v1/f_scatter_ref.quadrant_labels` = function() list(c(top_left = "High", bottom_right = "Low")),
  `tflspec_v1/f_box.shapes` = function() list(c(`Drug X` = "triangle", Control = "square")),
  `tflspec_v1/f_box.ref_y` = function() list(c(0, 10)),
  `tflspec_v1/f_box.y_min` = function() list(0),
  `tflspec_v1/f_box.y_max` = function() list(100),
  `tflspec_v1/f_box.y_breaks` = function() list(c(0, 50, 100)),
  `tflspec_v1/f_box.x_breaks` = function() list(c(0, 2, 4)),
  `tflspec_v1/f_box.axis_title_width` = function() list(30),
  `tflspec_v1/f_box.param` = function() list("AST"),
  `tflspec_v1/f_box.value` = function() list("CHG"),
  `tflspec_v1/f_box.param_var` = function() list("PARAM"),
  `tflspec_v1/f_box.colours` = function() list(c(`Drug X` = "#1F77B4", Control = "#D62728")),
  `tflspec_v1/f_forest_hr.compare` = function() list("Drug X", "Control", tfl_unset()),
  `tflspec_v1/f_forest_hr.ref_group` = function() list("Control", "Drug X"),
  `tflspec_v1/f_forest_hr.n_by_arm` = function() list(c("Drug X", "Control"), tfl_unset()),
  `tflspec_v1/f_km.param` = function() list("PFS"),
  `tflspec_v1/f_km.where` = function() list(tfl_r("SEX == \"F\"")),
  `tflspec_v1/f_km.time` = function() list("ADY"),
  `tflspec_v1/f_km.censor` = function() list("PARAMN"),
  `tflspec_v1/f_km.conf_level` = function() list(0.9),
  `tflspec_v1/f_km.compare` = function() list("Drug X"),
  `tflspec_v1/f_km.ref_group` = function() list("Control"),
  `tflspec_v1/f_forest_hr.conf_level` = function() list(0.9),
  # (a log axis about 1; a text of the row's statistics)
  `tflspec_v1/f_forest_hr.x_min` = function() list(0.2),
  `tflspec_v1/f_forest_hr.x_max` = function() list(4),
  `tflspec_v1/f_forest_hr.hr_cell` = function() list("{estimate:.1f} [{conf.low:.1f}-{conf.high:.1f}]"),
  `tflspec_v1/f_forest_hr.min_events` = function() list(5L, tfl_unset()),
  `tflspec_v1/f_forest_hr.strata` = function() list("SEX", tfl_unset()),
  # (log-log is the KM method's default in the sample standard, log is survfit's
  # own: the step writes the first, and nothing for the second)
  `tflspec_v1/f_km.conf_type` = function() list("plain", "arcsin"),
  `tflspec_v1/sample_km_fn.conf_type` = function() list("plain", "arcsin"),
  `tflspec_v1/sample_km_hybrid.conf_type` = function() list("plain", "arcsin"),
  `tflspec_v1/f_km.colours` = function() list(c(`Drug A` = "#1F77B4", `Drug B` = "#D62728")),
  `tflspec_v1/f_km.linetypes` = function() list(c(`Drug A` = "solid", `Drug B` = "dashed")),
  `tflspec_test/lab_tox_shift.conditions` = function() list(list(
    list(tox_dir = "High", param = "Bilirubin (umol/L)"))),
  `tflspec_test/listing.from` = function() list("ADLB"),
  `tflspec_test/listing.columns` = function() list(c("USUBJID", "AESEV"), tfl_unset()),
  `tflspec_test/listing.by` = function() list("AESEV", tfl_unset()),
  `tflspec_test/orr_subgroup.category` = function() list("AVALC", tfl_unset()),
  `tflspec_test/orr_subgroup.responder` = function() list("Non-response", tfl_unset()),
  # (rows whose column is an enum[...]: its values, not "A" and "B")
  `tflspec_v1/t_event.events` = function() list(data.frame(
    id = c("A", "B"), label = c("A", "B"), where = c("A", "B"), data = c("rec_sub", "adsl_sub"),
    stringsAsFactors = FALSE)),
  `tflspec_v1/sample_dm_rows.dm_rows` = function() list(data.frame(
    analysis_id = c("A", "B"), variable = c("A", "B"), type = c("continuous", "categorical"),
    statistics = c("A", "B"), format = c("A", "B"), label = c("A", "B"), order = c("A", "B"),
    stringsAsFactors = FALSE)),
  `tflspec_v1/sample_dm_fn.dm_rows` = function() list(data.frame(
    analysis_id = c("A", "B"), variable = c("A", "B"), type = c("continuous", "categorical"),
    statistics = c("A", "B"), format = c("A", "B"), label = c("A", "B"), order = c("A", "B"),
    stringsAsFactors = FALSE)),
  `tflspec_v1/t_hierarchy.hierarchy` = function() list(c("AESOC", "AEDECOD")),
  `tflspec_v1/t_ae_sev_soc_pt.hierarchy` = function() list(c("AESOC", "AEDECOD")),
  `tflspec_v1/t_pk_conc.statistics` = function() list(c("p25", "p75"), tfl_unset()),
  `tflspec_v1/t_listing_summary.statistics` = function() list(c("p25", "p75"), tfl_unset()),
  `tflspec_v1/t_listing_summary.analysis_ids` = function() list(list(CHEMISTRY = "CHEM")),
  `tflspec_v1/l_records.subject_vars` = function() list(c("AGE", "SEX"), tfl_unset()),
  `tflspec_v1/l_records.sort` = function() list(c("AESEV", "AEDECOD"), tfl_unset()),
  `tflspec_v1/l_records.columns` = function() list(list(
    list(vars = "USUBJID", label = "Subject"), list(vars = "AESEV", label = "Severity"))),
  `tflspec_v1/l_records.by` = function() list("AESEV", tfl_unset()),
  `tflspec_v1/t_shift.baseline` = function() list("BTOXGR", tfl_unset()),
  `tflspec_v1/t_shift.post` = function() list("ATOXGR", tfl_unset()),
  `tflspec_v1/t_shift.param_var` = function() list("PARAM", tfl_unset()),
  `tflspec_v1/t_hierarchy.sort_by` = function() list("levels", list(AEDECOD = "levels")),
  `tflspec_v1/t_ae_sev_soc_pt.sort_by` = function() list("levels", list(AEDECOD = "levels")),
  `tflspec_v1/t_hierarchy.sort_column` = function() list("AEDECOD", tfl_unset()),
  `tflspec_v1/t_ae_sev_soc_pt.sort_column` = function() list("AEDECOD", tfl_unset()),
  # (the risk difference's two groups and the worst level's column: the sample
  # data's)
  `tflspec_v1/t_hierarchy.ref_group` = function() list("Control"),
  `tflspec_v1/t_ae_sev_soc_pt.ref_group` = function() list("Control"),
  `tflspec_v1/t_hierarchy.compare` = function() list("Drug X"),
  `tflspec_v1/t_ae_sev_soc_pt.compare` = function() list("Drug X"),
  `tflspec_v1/t_hierarchy.risk_diff_method` = function() list("newcombe"),
  `tflspec_v1/t_ae_sev_soc_pt.risk_diff_method` = function() list("newcombe"),
  `tflspec_v1/t_hierarchy.conf_level` = function() list(0.9),
  `tflspec_v1/t_ae_sev_soc_pt.conf_level` = function() list(0.9),
  `tflspec_v1/t_event.ref_group` = function() list("Control"),
  `tflspec_v1/t_event.compare` = function() list("Drug X"),
  `tflspec_v1/t_event.risk_diff_method` = function() list("newcombe"),
  `tflspec_v1/t_event.conf_level` = function() list(0.9),
  `tflspec_v1/f_rate_plot.risk_diff_method` = function() list("newcombe"),
  `tflspec_v1/f_rate_plot.conf_level` = function() list(0.9),
  `tflspec_v1/f_rate_plot.widths` = function() list(c(2, 1, 1)),
  `tflspec_v1/f_rate_plot.events` = function() list(data.frame(
    id = c("A", "B"), label = c("A", "B"), where = c("A", "B"), data = c("rec_sub", "adsl_sub"),
    stringsAsFactors = FALSE)),
  `tflspec_v1/t_response.ref_group` = function() list("Control"),
  `tflspec_v1/t_response.compare` = function() list("Drug X"),
  `tflspec_v1/t_response.risk_diff_method` = function() list("newcombe"),
  `tflspec_v1/t_response.responders` = function() list("CR"),
  `tflspec_v1/t_response.stats` = function() list(c("categories", "rate")),
  `tflspec_v1/t_response.labels` = function() list(list(rate_head = "Text A", responders = "Text B")),
  `tflspec_v1/t_response.formats` = function() list(list(rate = 2L)),
  `tflspec_v1/t_response.test` = function() list("chisq"),
  `tflspec_v1/t_response.strata` = function() list("STRATA1"),
  `tflspec_v1/t_survival.ref_group` = function() list("Control"),
  `tflspec_v1/t_survival.compare` = function() list("Drug X"),
  `tflspec_v1/t_survival.ties` = function() list("breslow"),
  `tflspec_v1/t_survival.strata` = function() list("STRATA1"),
  `tflspec_v1/t_survival.stats` = function() list(c("events", "median", "range")),
  `tflspec_v1/t_survival.times` = function() list(c(6, 12)),
  `tflspec_v1/t_survival.labels` = function() list(list(events = "Text A", median = "Text B")),
  `tflspec_v1/t_survival.formats` = function() list(list(median = 2L)),
  # (an argument with a range, min: and max:: values inside it)
  `tflspec_v1/f_scatter_ref.point_alpha` = function() list(0.5, 0.25),
  `tflspec_v1/t_hierarchy.worst_var` = function() list("AESEV"),
  `tflspec_v1/t_ae_sev_soc_pt.worst_var` = function() list("ATOXGR"),
  `tflspec_v1/t_hierarchy.worst_levels` = function() list(c("MILD", "MODERATE", "SEVERE")),
  `tflspec_v1/t_ae_sev_soc_pt.worst_levels` = function() list(c("1", "2", "3", "4", "5")),
  # (statistics of the catalog the default cells do not name: the ARD has more)
  `tflspec_v1/t_summary.statistics` = function() list(c("p25", "p75"), "geo_mean", tfl_unset()),
  # (a variable nests under one level of one parent)
  `tflspec_v1/t_summary.nest` = function() list(list(AGE = list(SEX = "F"))),
  `tflspec_v1/t_dm_baseline.nest` = function() list(list(AGE = list(SEX = "F"))),
  `tflspec_v1/t_disposition.nest` = function() list(list(DCTREAS = list(EOTSTT = "COMPLETED"))),
  # (the layouts that extend t_summary have its statistics param)
  `tflspec_v1/t_dm_baseline.statistics` = function() list(c("p25", "p75"), "geo_mean", tfl_unset()),
  `tflspec_v1/sample_dm_rows.statistics` = function() list(c("p25", "p75"), "geo_mean", tfl_unset())
)

# (the third tier changes only a layout's defaults: its params are the layout's, so are their samples)
as_kids <- c(t_ae_overview = "t_event", t_ae_soc_pt = "t_hierarchy", t_ae_ser_soc_pt = "t_hierarchy",
              t_lab_by_visit = "t_by_visit", t_ae_related_soc_pt = "t_hierarchy", t_ae_disc_soc_pt = "t_hierarchy",
              t_vs_by_visit = "t_by_visit")
for (as_kid in names(as_kids)) {
  as_child <- as_kids[[as_kid]]
  as_from <- grep(paste0("^tflspec_v1/", as_child, "[.]"), names(as_special), value = TRUE)
  for (as_k in as_from) {
    as_special[[sub(paste0("/", as_child, "[.]"), paste0("/", as_kid, "."), as_k)]] <- as_special[[as_k]]
  }
}

#' 2-3 values of an argument, valid for its type and not its default
#'
#' @param def One row of tfl_arg_defs().
#' @param fn The function (or template) it is an argument of, for messages.
#' @param default The value it has when absent (a template's `!series`
#'   default: the series' value).
#' @return A list of values; `tfl_unset()` last where the argument's
#'   `unset` allows it.
arg_samples <- function(def, fn = "?", default = def$default[[1L]]) {
  where <- paste0(fn, "(", def$name, ")")
  form <- def$input
  if (is.na(form) || !form %in% as_forms) as_stop(where, sprintf("input form \"%s\"", form))
  sp <- as_special[[paste0(fn, ".", def$name)]] %||%
    as_special[[paste0(sub("/.*$", "/*", fn), ".", def$name)]]
  vals <- if (!is.null(sp)) (if (length(formals(sp))) sp(def) else sp()) else {
    fixed <- unlist(def$values[[1L]])
    if (length(fixed) && is.atomic(fixed) && identical(form, "pick") &&
        !grepl("^list<", def$type)) {
      as.list(unique(c(fixed[1L], fixed[length(fixed)])))
    } else {
      as_values(tflspec:::.schema_type(def$type), where, 3L)
    }
  }
  # (an R form with a type that is not R: its R too)
  if (identical(form, "r") && !any(vapply(vals, inherits, NA, "tfl_r"))) {
    vals <- c(vals, list(tfl_r("NULL")))
  }
  # not the default (a special's sole value that is the default stays: a
  # param with one choice, the walk's ep_allow says it changes nothing)
  d <- default
  same <- vals
  if (!is.null(d) && !inherits(d, "tfl_tagged")) {
    vals <- vals[vapply(vals, function(v) as_key(as_read(v)), "") != as_key(as_read(d))]
  }
  if (!is.null(sp) && !any(vapply(vals, Negate(inherits), NA, "tfl_unset"))) vals <- c(vals, same)
  unset <- vapply(vals, inherits, NA, "tfl_unset")
  vals <- utils::head(vals[!unset], 3L)
  if (!length(vals)) as_stop(where, "no value differs from its default")
  if (identical(def$unset, "omit") || any(unset)) vals <- c(vals, list(tfl_unset()))
  vals
}

# ---- the walks' study ---------------------------------------------------------

# A study of the bundled ADaM data (the fictional sample study,
# inst/extdata/spec-yaml, its T-14-1-1, on adsl and adae), in a temp folder:
# its reports' files are written and read back there.
as_study <- function(root) {
  d <- file.path(root, "study")
  dir.create(file.path(d, "adam"), recursive = TRUE)
  for (x in c("adsl", "adae", "adlb", "adtte", "adrs", "advs")) {
    haven::write_xpt(tflspec:::.ai_chr(getExportedValue("tflspec", x)),
                     file.path(d, "adam", paste0(x, ".xpt")))
  }
  suppressMessages(.test_study_init(d, adam = "adam", study_id = "SAMPLE-1"))
  copy_series_templates(d, series = "tflspec_v1")
  dir.create(file.path(d, "spec", "outputs"), showWarnings = FALSE)
  # (T-14-1-1 with a second data row, adae_sub, an analysis may name)
  t1 <- readLines(system.file("extdata", "spec-yaml", "outputs", "T-14-1-1.yml", package = "tflspec"))
  at <- grep("^    from: ADSL$", t1)
  t1 <- append(t1, c("  - id: adae_sub", "    from: ADAE"), at)
  t1 <- append(t1, c("  - id: AE", "    method: cards::ard_tabulate", "    data: adae_sub",
                     "    by: [TRT01A]", "    variables: [AESEV]"), grep("^codelists:", t1) - 1L)
  writeLines(t1,
             file.path(d, "spec", "outputs", "T-14-1-1.yml"))
  writeLines(c("id: L-1", "kind: listing", "label: Adverse events",
               "template: {name: tflspec_v1/page_standard}",
               "data: [{id: adae_sub, from: ADAE, population: SAF}]",
               "content:", "  - plan_listing:", "      cols:",
               "        - {fn: listing_col, args: {vars: [USUBJID], label: Subject}}",
               "        - {fn: listing_col, args: {vars: [AEDECOD], label: Preferred term}}",
               "page:", "  titles: {'1': {center: Listing 1}}"),
             file.path(d, "spec", "outputs", "L-1.yml"))
  writeLines(c("id: F-1", "kind: figure", "label: Age by treatment duration",
               "template: {name: [tflspec_v1/page_standard, tflspec_v1/style_figure]}",
               # (cards: the plot draws the report's data row, #1268)
               "data: [{id: adsl_sub, from: ADSL, population: SAF}]",
               "content:", "  - ggplot: {data: adsl_sub, mapping: {x: AGE, y: TRTDURD}}", "  - geom_point: {}",
               "page:", "  titles: {'1': {center: Figure 1}}"),
             file.path(d, "spec", "outputs", "F-1.yml"))
  d
}

# a value as the reader gives it back: a named vector is a map, read as a
# named list; a data frame its rows, each a map of its cells (the reader's
# own normalisation, nothing more)
as_read <- function(v) {
  if (is.data.frame(v)) {
    return(lapply(seq_len(nrow(v)), function(i) as_read(as.list(v[i, , drop = FALSE]))))
  }
  if (inherits(v, c("tfl_r", "tfl_unset"))) return(v)
  if (is.atomic(v) && length(names(v))) return(as.list(v))
  if (is.list(v)) {
    cls <- class(v)
    v <- lapply(unclass(v), as_read)
    class(v) <- if (identical(cls, "list")) NULL else cls
  }
  v
}
