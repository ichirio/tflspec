# The shipped series folder inst/series/tflspec_v1: every file parses, and
# every template has the keys, params and "{name}" spots a loader needs

series_dir <- function() {
  system.file("series", "tflspec_v1", package = "tflspec")
}

series_tag_handlers <- function() {
  id <- function(x) x
  list(series = id, study = id, fixed = id, unset = id, r = id)
}

series_read <- function(f) {
  yaml::read_yaml(f, handlers = series_tag_handlers())
}

# (the shipped series' templates; `dir` another series folder: the test
# series of the purpose templates that left tflspec_v1, canon 2026-11-24)
# A series' layouts (its style definitions left out: series_styles())
series_templates <- function(dir = series_dir(), layered = FALSE) {
  fs <- list.files(file.path(dir, "templates"), "[.]yml$",
                   full.names = TRUE)
  ys <- stats::setNames(lapply(fs, series_read), basename(fs))
  ys <- Filter(function(y) !tflspec:::.tpl_is_style_def(y), ys)
  # (a layout that extends another layout -- sample_dm_rows over
  # t_summary -- writes only what it changes: its file is not a whole
  # template; `layered = TRUE` for those alone)
  # (`extends:` one name or several, canon 12-07)
  on_layout <- vapply(ys, function(y) any(paste0(unlist(y$extends) %||% "", ".yml") %in% names(ys)), NA)
  ys[if (layered) on_layout else !on_layout]
}

# A series' style definitions (plan 21: a style's keys only)
series_styles <- function(dir = series_dir()) {
  fs <- list.files(file.path(dir, "templates"), "[.]yml$",
                   full.names = TRUE)
  ys <- stats::setNames(lapply(fs, series_read), basename(fs))
  Filter(function(y) tflspec:::.tpl_is_style_def(y), ys)
}

test_that("the series' styles: two page styles and two looks, none extending another", {
  skip_if(!nzchar(series_dir()), "the series folder is not installed")
  st <- series_styles()
  pages <- c("page_standard", "page_small")
  expect_setequal(names(st), paste0(c(pages, "style_table", "style_figure"), ".yml"))
  expect_true(all(vapply(st, function(y) is.null(y$extends), TRUE)))
  # (a page style the whole page, every value written; a look no page)
  for (p in paste0(pages, ".yml")) {
    expect_setequal(names(st[[p]]$page$rtf_page),
                    c("paper_size", "orientation", "margin_top_in", "margin_bottom_in",
                      "margin_left_in", "margin_right_in"))
    expect_setequal(names(st[[p]]$page$rtf_style), c("font", "font_size_half_points"))
  }
  expect_identical(st[["page_small.yml"]]$page$rtf_page$margin_left_in, 0.5)
  expect_identical(st[["page_small.yml"]]$page$rtf_style$font_size_half_points, 14L)
  expect_null(st[["style_table.yml"]]$page)
  expect_null(st[["style_figure.yml"]]$page)
  expect_false(is.null(st[["style_figure.yml"]]$figure_style))
  # each layout extends one of them
  lay <- unlist(lapply(series_templates(), function(y) unlist(y$extends) %||% ""))
  expect_true(all(paste0(lay, ".yml") %in% names(st)))
})

# Every "{x}" name in a value: the name before a ":" or the closing brace
series_spots <- function(x) {
  s <- unlist(x, use.names = FALSE)
  s <- as.character(s[vapply(s, is.character, logical(1))])
  m <- regmatches(s, gregexpr("\\{[A-Za-z_][A-Za-z0-9_.]*(:[^}]*)?\\}", s))
  m <- unlist(m, use.names = FALSE)
  unique(sub("^\\{([A-Za-z_][A-Za-z0-9_.]*).*$", "\\1", m))
}

test_that("a definition that extends a layout (the samples of series functions, a report template) folds and reads", {
  skip_if(!nzchar(series_dir()), "the series folder is not installed")
  lay <- series_templates(layered = TRUE)
  expect_setequal(names(lay), c("sample_dm_rows.yml", "sample_shift_fn.yml", "t_ae_sev_soc_pt.yml", "t_disposition.yml", "t_dm_baseline.yml", "t_lab_shift.yml",
                                "t_ae_overview.yml", "t_ae_soc_pt.yml", "t_ae_ser_soc_pt.yml", "t_lab_by_visit.yml",
                                "t_ae_related_soc_pt.yml", "t_ae_disc_soc_pt.yml", "t_vs_by_visit.yml"))
  for (nm in names(lay)) {
    a <- tfl_arg_defs(template = paste0("tflspec_v1/", sub("[.]yml$", "", nm)))
    expect_true(nrow(a) > 0L, info = nm)
    # (the samples change the processing: their own params for the analysis
    # variables; the report templates, t_dm_baseline, t_disposition, t_lab_shift and t_ae_sev_soc_pt, keep their layout's)
    # (the third tier: the layout's params, whatever it has -- test-tpl-tier3.R)
    if (grepl("^t_(ae|vs)_|^t_lab_by_", nm)) next
    expect_identical(any(c("analysis_ids", "continuous") %in% a$name), nm %in% c("t_dm_baseline.yml", "t_disposition.yml", "t_lab_shift.yml"), info = nm)
  }
})

test_that("every file in the tflspec_v1 series folder parses", {
  d <- series_dir()
  skip_if(!nzchar(d), "the series folder is not installed")
  fs <- list.files(d, "[.]yml$", recursive = TRUE, full.names = TRUE)
  expect_gte(length(fs), 8L)
  for (f in fs) {
    expect_no_error(series_read(f))
  }
  s <- series_read(file.path(d, "series.yml"))
  expect_identical(s$name, "tflspec_v1")
  expect_true(is.list(s$values))
  expect_null(s$values$header_n)
  expect_null(s$values$overall_row)
  expect_identical(s$values$population_pk, "PK")
  expect_identical(s$values$formats_pk$mean, "4s")
  # each description is one text, of a key of values:
  expect_true(length(s$descriptions) > 0L)
  expect_identical(setdiff(names(s$descriptions), names(s$values)), character())
  expect_true(all(vapply(s$descriptions, is.character, logical(1))))
})

test_that("every template has its keys, a BIGN item and ids on its items", {
  skip_if(!nzchar(series_dir()), "the series folder is not installed")
  ts <- series_templates()
  # (none is lost on the way: at least the 20 of 2026-12-25, those that extend
  # another layout below not counted; a new template needs no change here)
  expect_gte(length(ts), 20L)
  # (a listing counts nothing: l_records has no analysis step; nor
  # do f_km's samples, their figure drawn from the data's steps)
  no_analysis <- c("l_records.yml", "sample_km_fn.yml", "sample_km_hybrid.yml")
  # (f_km's analysis rows are its summary table's (SR0938) and its
  # legend's N, each with a `when:`; t_listing_summary and t_pk_conc have
  # no BIGN: their column headings have no N)
  no_bign <- c("t_listing_summary.yml", "t_pk_conc.yml")
  for (nm in names(ts)) {
    t <- ts[[nm]]
    keys <- c("name", "label", "params", "data", if (!nm %in% no_analysis) "analysis")
    for (k in keys) {
      expect_false(is.null(t[[k]]), info = paste(nm, k))
    }
    if (nm %in% no_analysis) {
      expect_null(t$analysis, info = nm)
      next
    }
    ids <- vapply(t$analysis, function(a) {
      if (is.null(a$id)) NA_character_ else a$id
    }, character(1))
    expect_false(anyNA(ids), info = nm)
    # (a figure without a header has no BIGN item: f_trend, f_box, f_scatter_ref; nor
    # t_listing_summary, no_bign above)
    if (!nm %in% c("f_trend.yml", "f_box.yml", "f_scatter_ref.yml")) {
      expect_identical("BIGN" %in% ids, !nm %in% no_bign, info = nm)
    }
  }
})

test_that("the percentages' denominator is BIGN's or its own row and the items say how analysis ids are made", {
  skip_if(!nzchar(series_dir()), "the series folder is not installed")
  # (the shipped templates and the test series' ones: demog, ae_soc_pt,
  # lab_tox_shift, orr_subgroup, listing)
  ts <- c(series_templates(), series_templates(test_path("fixtures", "series", "tflspec_test")))
  # (at least: a new template needs no change here)
  expect_gte(length(ts), 25L)
  for (nm in c("demog", "ae_soc_pt", "lab_tox_shift", "t_shift", "t_summary",
               "t_hierarchy")) {
    a <- ts[[paste0(nm, ".yml")]]$analysis
    ids <- vapply(a, function(x) x$id, character(1))
    den <- unlist(lapply(a, function(x) x$denominator))
    expect_identical(sum(ids == "BIGN"), 1L, info = nm)
    # (the shipped three: the header's N and the percentages' denominator
    # two params, canon 11-28 CANON-6; the test series': the BIGN item)
    if (startsWith(nm, "t_")) {
      expect_identical(unique(den), "{denominator_row}", info = nm)
      expect_identical(a[[match("BIGN", ids)]]$data, "{col_header_n_data}", info = nm)
    } else {
      expect_identical(unique(den), "BIGN", info = nm)
    }
  }
  lab <- ts[["lab_tox_shift.yml"]]
  expect_identical(lab$params$conditions$type,
                   "rows<tox_dir,param>")
  expect_null(lab$params$graded_params)
  shift <- lab$analysis[[2]]
  for (f in c("orr_subgroup.yml", "f_forest_hr.yml")) {
    t <- ts[[f]]
    expect_null(t$params$overall_row, info = f)
    expect_identical(t$params$subgroup_vars$type, "list<column>", info = f)
  }
  expect_identical(shift$analyses$per, c("PARAMCD", "tox_dir"))
  tsh <- ts[["t_shift.yml"]]
  expect_true(isTRUE(tsh$params$by$required))
  expect_identical(tsh$params$from$default, "ADLB")
  expect_identical(as.character(unlist(tsh$params$count_cell$default)), "count_cell")
  expect_identical(tsh$analysis[[2]]$analyses$per, "{param_var}")
  expect_null(shift$analysis_id)
  ts_ae <- ts[["ae_soc_pt.yml"]]$analysis[[2]]
  expect_identical(ts_ae$analyses$per, "level")
  expect_null(ts[["orr_subgroup.yml"]]$analysis[[2]]$analyses)
  ls <- ts[["listing.yml"]]$params
  expect_null(ls$from$required)
  expect_null(ls$columns$required)
  expect_identical(ls$columns$tier, "other")
  tl <- ts[["l_records.yml"]]
  expect_true(isTRUE(tl$params$from$required))
  expect_true(isTRUE(tl$params$columns$required))
  expect_identical(tl$params$columns$type, "rows<vars,label,width,collapse_repeats>")
  expect_identical(tl$params$by_break$default, "page")
  # its look the style it extends (plan 21: `style:` an old form)
  expect_null(tl$style)
  expect_identical(tl$extends, "page_small")
  expect_identical(ts[["listing.yml"]]$extends, tl$extends)
  pk <- ts[["t_pk_conc.yml"]]
  expect_true(isTRUE(pk$params$by$required))
  expect_identical(pk$params$population$default, "population_pk")
  expect_identical(pk$params$formats$default, "formats_pk")
  expect_identical(pk$params$formats$step, "content")
  expect_null(pk$style)
  expect_identical(pk$extends, "page_small")
  expect_identical(pk$analysis[[1]]$analyses$per, "{param_var}")
  cmp <- ts[["f_forest_hr.yml"]]$params$compare
  expect_identical(cmp$type, "list<level>")
  expect_identical(cmp$input, "pick")
  expect_identical(cmp$step, "analysis")
  expect_identical(cmp$tier, "usual")
  expect_match(cmp$description, "compared with the control group", fixed = TRUE)
  # the time's unit is the study helper's, not a division written in the template
  expect_identical(as.character(ts[["f_km_fn.yml"]]$data[[2]]$then), "tte_time(\"{time_unit}\")")
  expect_null(ts[["f_km_fn.yml"]]$data[[2]]$derive)
  expect_null(ts[["f_km_fn.yml"]]$params$days_per_month)
  expect_null(ts[["f_km.yml"]]$params$days_per_month)
  expect_match(ts[["f_forest_hr.yml"]]$derive$cox_formula$`else`, "survival::Surv({time}, {censor} == 0)", fixed = TRUE)
  expect_equal(ts[["ae_soc_pt.yml"]]$params$min_pct$default, 0)
  expect_identical(ts[["orr_subgroup.yml"]]$data[[1]]$population,
                   "population_efficacy")
  expect_null(ts[["demog.yml"]]$params$continuous$required)
  expect_null(ts[["demog.yml"]]$params$categorical$required)
  dm <- ts[["demog.yml"]]$analysis
  expect_identical(dm[[2]]$analyses$per, "variable")
  expect_null(dm[[2]]$analysis_ids)
})

# SR0073: the shipped series' params each carry a `step:`.  Not tested: that an
# argument is defined once in `params:`, and a user template's `step:` check
# (tflspec#1124).
test_that("SR0073 every param is an argument definition with closed words", {
  skip_if(!nzchar(series_dir()), "the series folder is not installed")
  inputs <- c("pick", "text", "condition", "table")
  steps <- c("data", "analysis", "content", "page")
  sources <- tfl_choice_sources()$word
  for (nm in names(series_templates())) {
    ps <- series_templates()[[nm]]$params
    expect_true(length(ps) > 0L && !is.null(names(ps)), info = nm)
    for (p in names(ps)) {
      def <- ps[[p]]
      where <- paste(nm, p)
      expect_true(is.list(def), info = where)
      expect_true(all(c("type", "input", "step") %in% names(def)),
                  info = where)
      expect_true(def$input %in% inputs, info = where)
      expect_true(def$step %in% steps, info = where)
      expect_true(is.character(def$description) && nzchar(def$description),
                  info = where)
      if (!is.null(def$choices)) {
        words <- trimws(strsplit(def$choices, ",\\s*(?![^()]*\\))",
                                 perl = TRUE)[[1]])
        words <- sub("\\(.*$", "", words)
        expect_true(all(words %in% sources), info = where)
      }
    }
  }
})

test_that("every \"{x}\" in a derive: entry names a param or an earlier derived name", {
  skip_if(!nzchar(series_dir()), "the series folder is not installed")
  for (nm in names(series_templates())) {
    t <- series_templates()[[nm]]
    known <- names(t$params)
    for (k in names(t$derive)) {
      # (an each:'s `to` reads its rows' columns and {item}; "{{" is a brace;
      # a decimal inside one, "{{p:.{digits}f}}", is still looked at)
      e <- t$derive[[k]]
      if (!is.null(e$each)) e$to <- NULL
      e <- rapply(e, function(s) gsub("\\{\\{[^{}]*", "", s), classes = "character",
                  how = "replace")
      bad <- setdiff(series_spots(e), known)
      expect_true(length(bad) == 0L, info = paste(nm, k, paste(bad, collapse = " ")))
      expect_false(k %in% names(t$params), info = paste(nm, k))
      known <- c(known, k)
    }
  }
})

test_that("every \"{x}\" in data and analysis names a param or a condition column", {
  skip_if(!nzchar(series_dir()), "the series folder is not installed")
  known <- c("conditions", "where", "subgroup", "subgroup_lvl", "tox_dir",
             "graded_params", "worst", "base")
  for (nm in names(series_templates())) {
    t <- series_templates()[[nm]]
    ok <- c(names(t$params), names(t$derive), known)
    expect_true(all(series_spots(t$data) %in% ok), info = paste(nm, "data"))
    for (a in t$analysis) {
      ok_a <- c(ok, unlist(a$params))
      bad <- setdiff(series_spots(a), ok_a)
      expect_true(length(bad) == 0L,
                  info = paste(nm, a$id, paste(bad, collapse = " ")))
    }
  }
})

test_that("SR0322 a layout's resolved SPEC names the actual data rows, not the argument", {
  skip_if(!nzchar(series_dir()), "the series folder is not installed")
  f <- withr::local_tempfile(fileext = ".yml")
  writeLines(c("id: T-1", "kind: table", "template:", "  name: tflspec_v1/t_summary",
               "  population: SAF", "  by: TRT01A", "  continuous: [AGE]", "  categorical: [SEX]"), f)
  o <- tfl_template_resolve(tflspec:::.series_read_yaml(f), study = list(settings = list()))
  a <- stats::setNames(o$ard$analyses, vapply(o$ard$analyses, function(x) x$id, ""))
  expect_identical(a$BIGN$data, "adsl_sub")
  expect_identical(a$SEX$denominator, "adsl_sub")
})

test_that("SR0691 page_standard's header status is the {STATUS} token, DRAFT by default", {
  skip_if(!nzchar(series_dir()), "the series folder is not installed")
  st <- series_styles()[["page_standard.yml"]]
  expect_identical(st$page$header$first[["1"]]$right, "{STATUS}")
  opts <- series_read(file.path(series_dir(), "options.yml"))
  expect_identical(opts$tokens$STATUS, "DRAFT")
})
