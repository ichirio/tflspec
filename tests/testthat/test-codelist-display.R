# SR0366 SR1560: a code list's values carry `colour`, `fill`, `shape` and
# `linetype` for figures -- the figure's own argument first, then the code
# list (the report's before the study's), then the figure style; tables,
# listings, numbers and ARDs as they were.  A made-up study of three arms
# coded A, B and C.

grDevices::pdf(NULL)
withr::defer(grDevices::dev.off(), testthat::teardown_env())

cld_pal <- c("#0072B2", "#D55E00", "#009E73")   # the figure style's treatment colours

cld_cl <- function(b = "", a = "", c = "") {
  c("codelists:", "  TRT01A:",
    paste0("    - {value: A, label: Arm A", a, "}"),
    paste0("    - {value: B, label: Arm B", b, "}"),
    paste0("    - {value: C, label: Arm C", c, "}"))
}

# the figure reports, one a template that draws groups: its arguments
cld_reports <- list(
  f_km = "population: ITT, param: OS, by: TRT01A, risktable: false",
  f_km_fn = "population: ITT, param: OS, by: TRT01A",
  sample_km_fn = "population: ITT, by: TRT01A, risktable: false",
  sample_km_hybrid = "population: ITT, by: TRT01A, risktable: false",
  f_box = "population: SAF, from: ADLB, param: ALT, by: TRT01A, value: AVAL",
  f_trend = "population: SAF, from: ADLB, param: ALT, by: TRT01A, value: CHG, interval: ribbon",
  f_scatter_ref = "population: SAF, from: ADLB, by: TRT01A, x: BASE, y: AVAL, where: !r PARAMCD == \"ALT\" & AVISIT == \"CYCLE 2 DAY 1\"",
  f_rate_plot = "population: SAF, by: TRT01A, ref_group: A, compare: [B, C], row_var: AEBODSYS",
  f_forest_hr = paste("population: ITT, param: OS, by: TRT01A, ref_group: A, compare: [B, C],",
                      "subgroup_vars: [SEX], conditions: [{subgroup: SEX, subgroup_lvl: F, where: !r SEX == \"F\"}]"))

cld_cache <- new.env()
cld_study <- function() {
  if (!is.null(cld_cache$dir)) return(cld_cache)
  d <- tempfile("cld")
  dir.create(file.path(d, "adam"), recursive = TRUE)
  ids <- sort(unique(as.character(tflspec::adsl$USUBJID)))
  # (the arms in the data's rows are not in their sorted order)
  arm <- stats::setNames(rep_len(c("C", "A", "B"), length(ids)), ids)
  dat <- list()
  for (nm in c("adsl", "adtte", "adlb", "adae")) {
    x <- as.data.frame(tflspec:::.ai_chr(getExportedValue("tflspec", nm)))
    for (v in intersect(c("TRT01A", "TRT01P"), names(x))) {
      x[[v]] <- unname(arm[as.character(x$USUBJID)])
      # (the arm's number with it, one to one)
      if (paste0(v, "N") %in% names(x)) x[[paste0(v, "N")]] <- match(x[[v]], c("A", "B", "C"))
    }
    # (a group of its own, a text no program makes a factor; its rows EUR, ASI, AME)
    x$GRP <- unname(stats::setNames(rep_len(c("EUR", "ASI", "AME"), length(ids)), ids)[as.character(x$USUBJID)])
    dat[[nm]] <- x
    haven::write_xpt(x, file.path(d, "adam", paste0(nm, ".xpt")))
  }
  invisible(.test_study_init(d, adam = "adam", study_id = "CLD"))
  invisible(suppressMessages(copy_series_templates(d, series = "tflspec_v1")))
  dir.create(file.path(d, "spec", "outputs"), recursive = TRUE, showWarnings = FALSE)
  cld_cache$dir <- d
  cld_cache$data <- dat
  cld_cache$defaults <- readLines(file.path(d, "spec", "defaults.yml"))
  cld_cache
}

cld_quiet <- function(x) {
  out <- NULL
  utils::capture.output(out <- suppressWarnings(suppressMessages(x)))
  out
}

# the report `template` with the arguments `more`, the report's list `report`
# and the study's `study` (the lines of cld_cl()): its code and figure
cld_figure <- function(template, more = NULL, report = NULL, study = NULL, data = identity, args = cld_reports[[template]]) {
  s <- cld_study()
  w <- setwd(s$dir)
  on.exit(setwd(w))
  writeLines(c(s$defaults, study), file.path("spec", "defaults.yml"))
  id <- paste0("F-", template)
  writeLines(c(paste0("id: ", id), "kind: figure", "label: F",
               paste0("template: {name: tflspec_v1/", template, ", ",
                      paste(c(args, more), collapse = ", "), "}"), report),
             file.path("spec", "outputs", paste0(id, ".yml")))
  st <- tfl_read_study_spec(s$dir)
  ro <- cld_quiet(tfl_resolve_output(tfl_read_output(file.path("spec", "outputs", paste0(id, ".yml"))), st))
  # (the ARD reads no display attribute: one a template is enough)
  k <- paste(template, args)
  if (is.null(s$ard[[k]])) s$ard[[k]] <- cld_quiet(tfl_build_ard(st, output_id = id, save = FALSE))
  code <- cld_quiet(tfl_content_code(ro, study = st))
  p <- cld_quiet(tfl_content_run(ro, c(data(s$data), list(ard = as.data.frame(s$ard[[k]]))), study = st))
  list(code = paste(code, collapse = "\n"), plot = p)
}

cld_skip <- function() {
  skip_on_cran()
  for (p in c("haven", "cards", "cardx", "survival", "ggsurvfit", "patchwork", "rtfreporter")) skip_if_not_installed(p)
}

# the values the figure's scale of `aes` gives its groups, in the arms'
# order (the first part of a stack that has the scale, or part `part`)
cld_scale <- function(p, aes, part = NULL) {
  if (!is.null(part)) p <- p[[part]]
  # (a patchwork may hold another: each plot of it in turn)
  if (inherits(p, "patchwork")) {
    for (i in seq_len(length(p$patches$plots) + 1L)) {
      v <- cld_scale(p[[i]], aes)
      if (!is.null(v)) return(v)
    }
    return(NULL)
  }
  sc <- suppressWarnings(ggplot2::ggplot_build(p))$plot$scales$get_scales(aes)
  if (is.null(sc)) return(NULL)
  lim <- as.character(sc$get_limits())
  unname(sc$map(lim[order(lim)]))
}

# the one point shape a figure with no shape scale draws
cld_drawn_shape <- function(p) {
  parts <- if (inherits(p, "patchwork")) lapply(seq_len(length(p$patches$plots) + 1L), function(i) p[[i]]) else list(p)
  for (g in parts) {
    for (d in suppressWarnings(ggplot2::ggplot_build(g))$data) {
      if (length(d$shape) && !anyNA(d$shape)) {
        v <- unique(d$shape)
        # (ggsurvfit names its censor mark "plus", point shape 3)
        return(if (identical(v, "plus")) 3 else as.numeric(v))
      }
    }
  }
  NULL
}

test_that("SR1560 every series figure template that draws groups is drawn here", {
  dir <- system.file("series", "tflspec_v1", "templates", package = "tflspec")
  names <- sub("[.]yml$", "", list.files(dir, pattern = "[.]yml$"))
  draws <- names[vapply(names, function(n) {
    f <- tryCatch(.tpl_def(paste0("tflspec_v1/", n), NULL), error = function(e) NULL)
    identical(.tpl_kind_of(f), "figure") && "by" %in% names(f$params)
  }, NA)]
  expect_setequal(draws, names(cld_reports))
})

test_that("SR0366 SR1560 the study's list colours one group of three; the other two are as they were", {
  cld_skip()
  colour <- ", colour: \"#7F7F7F\""
  for (t in setdiff(names(cld_reports), "f_forest_hr")) {
    was <- cld_figure(t, study = cld_cl())
    now <- cld_figure(t, study = cld_cl(b = colour))
    expect_identical(cld_scale(was$plot, "colour"), cld_pal, info = t)
    expect_identical(cld_scale(now$plot, "colour"), c(cld_pal[1L], "#7F7F7F", cld_pal[3L]), info = t)
    expect_match(now$code, "cl_trt01a_colour <- c(B = \"#7F7F7F\")", fixed = TRUE, info = t)
    expect_false(grepl("cl_trt01a_colour", was$code, fixed = TRUE), info = t)
  }
  # (the forest's groups are its comparisons, B and C against A)
  now <- cld_figure("f_forest_hr", study = cld_cl(b = colour))
  expect_identical(cld_scale(now$plot, "colour"), c("#7F7F7F", cld_pal[2L]))
})

test_that("SR1560 a figure whose content the report writes has the study's list's keys by the variable's name too", {
  cld_skip()
  s <- cld_study()
  withr::local_dir(s$dir)
  writeLines(c(s$defaults, cld_cl(b = ", colour: \"#7F7F7F\", shape: 17")), file.path("spec", "defaults.yml"))
  f <- file.path(s$dir, "spec", "outputs", "F-own.yml")
  withr::defer(unlink(f))
  code <- function(list = NULL) {
    writeLines(c("id: F-own", "kind: figure", "label: F",
                 "template: {name: [tflspec_v1/page_standard, tflspec_v1/style_figure]}", list,
                 "data:", "  - {id: adsl_saf, from: ADSL, where: {SAFFL: Y}}",
                 "content:", "  - ggplot: {data: !r adsl_saf}", "  - geom_bar: {mapping: {x: TRT01A}}"), f)
    st <- tfl_read_study_spec(s$dir)
    paste(cld_quiet(tfl_content_code(cld_quiet(tfl_resolve_output(tfl_read_output(f), st)), study = st)), collapse = "\n")
  }
  got <- code()
  expect_match(got, "cl_trt01a_colour <- c(B = \"#7F7F7F\")", fixed = TRUE)
  expect_match(got, "cl_trt01a_shape <- c(B = 17)", fixed = TRUE)
  # (as with the report's own list)
  keys <- function(x) grep("^cl_trt01a_", strsplit(x, "\n")[[1L]], value = TRUE)
  expect_identical(keys(got), keys(code(cld_cl(b = ", colour: \"#7F7F7F\", shape: 17"))))
})

test_that("SR1560 the figure's argument goes before the list, the report's list before the study's", {
  cld_skip()
  for (t in c("f_km", "f_km_fn", "sample_km_hybrid", "f_box", "f_trend", "f_scatter_ref", "f_rate_plot")) {
    f <- cld_figure(t, more = "colours: {C: \"#FF0000\"}",
                    study = cld_cl(a = ", colour: \"#111111\"", b = ", colour: \"#222222\"", c = ", colour: \"#333333\""),
                    report = cld_cl(b = ", colour: \"#444444\""))
    expect_identical(cld_scale(f$plot, "colour"), c("#111111", "#444444", "#FF0000"), info = t)
  }
  # (an argument by the group's label, and no list: as it was, the others are not the list's)
  f <- cld_figure("f_km_fn", more = "colours: {Arm C: \"#FF0000\"}", report = cld_cl())
  expect_identical(cld_scale(f$plot, "colour"), c(cld_pal[1L], cld_pal[2L], "#FF0000"))
})

test_that("SR1560 a value with no fill is filled with its colour; a fill alone leaves the lines", {
  cld_skip()
  for (t in c("f_km", "f_trend", "sample_km_hybrid", "sample_km_fn")) {
    more <- if (t == "f_km") "conf_band: pointwise" else if (t != "f_trend") "conf_band: pointwise"
    f <- cld_figure(t, more = more, study = cld_cl(a = ", colour: \"#111111\"",
                                                     b = ", colour: \"#222222\", fill: \"#EEEEEE\"",
                                                     c = ", fill: \"#DDDDDD\""))
    expect_identical(cld_scale(f$plot, "colour"), c("#111111", "#222222", cld_pal[3L]), info = t)
    expect_identical(cld_scale(f$plot, "fill"), c("#111111", "#EEEEEE", "#DDDDDD"), info = t)
    f <- cld_figure(t, more = more, study = cld_cl(b = ", fill: \"#EEEEEE\""))
    expect_identical(cld_scale(f$plot, "colour"), cld_pal, info = t)
    expect_identical(cld_scale(f$plot, "fill"), c(cld_pal[1L], "#EEEEEE", cld_pal[3L]), info = t)
  }
})

test_that("SR0366 SR1560 the list's shape and line type are drawn where the figure has them", {
  cld_skip()
  b <- ", shape: triangle, linetype: dashed"
  for (t in c("f_km", "f_km_fn", "f_box", "f_trend", "f_scatter_ref", "f_rate_plot", "f_forest_hr")) {
    f <- cld_figure(t, study = cld_cl(b = b))
    s <- as.numeric(cld_scale(f$plot, "shape"))
    at <- if (t == "f_forest_hr") 1L else 2L
    expect_identical(s[[at]], 17, info = t)
    # (the other groups' as they were: the rate plot's third marker is 17 itself)
    was <- cld_figure(t, study = cld_cl())$plot
    others <- cld_scale(was, "shape")
    # (no shape scale without the list: every group had the one shape drawn)
    others <- if (is.null(others)) rep(cld_drawn_shape(was), length(s)) else others
    expect_identical(s[-at], as.numeric(others)[-at], info = t)
  }
  for (t in c("f_km", "f_km_fn", "f_trend", "sample_km_fn", "sample_km_hybrid")) {
    f <- cld_figure(t, study = cld_cl(b = b))
    expect_identical(as.character(cld_scale(f$plot, "linetype")), c("solid", "dashed", "solid"), info = t)
  }
  # (the figure's own shapes and line types first)
  f <- cld_figure("f_trend", more = "shapes: {B: 15}, linetypes: {B: dotted}", study = cld_cl(b = b))
  expect_identical(as.numeric(cld_scale(f$plot, "shape"))[[2L]], 15)
  expect_identical(as.character(cld_scale(f$plot, "linetype"))[[2L]], "dotted")
})

test_that("SR1560 a group with no value and a value of the list that no record has draw as they did", {
  cld_skip()
  # (D is in no record; C has no colour)
  f <- cld_figure("f_box", study = c(cld_cl(a = ", colour: \"#111111\""),
                                     "    - {value: D, label: Arm D, colour: \"#999999\"}"))
  expect_identical(cld_scale(f$plot, "colour"), c("#111111", cld_pal[2L], cld_pal[3L]))
  # the number of subjects under the figure has the groups' colours
  expect_identical(cld_scale(f$plot, "colour", part = 2L), c("#111111", cld_pal[2L], cld_pal[3L]))
})

# ---- the check -------------------------------------------------------------------

test_that("SR0366 tfl_check_spec() names the list, the value and what is allowed; `color` names `colour`", {
  cld_skip()
  s <- cld_study()
  w <- setwd(s$dir)
  on.exit(setwd(w))
  unlink(list.files(file.path("spec", "outputs"), full.names = TRUE))
  writeLines(c(s$defaults, cld_cl(a = ", colour: \"greyish\"", b = ", color: red", c = ", shape: 31")),
             file.path("spec", "defaults.yml"))
  writeLines(c("id: F-CHK", "kind: figure", "label: F",
               "template: {name: tflspec_v1/f_km, population: ITT, param: OS, by: TRT01A}",
               cld_cl(a = ", linetype: wavy", b = ", fill: \"#12\"")),
             file.path("spec", "outputs", "F-CHK.yml"))
  p <- cld_quiet(tfl_check_spec(tfl_read_study_spec(s$dir), adam = FALSE))
  e <- p$message[p$level == "error" & grepl("code list TRT01A", p$message, fixed = TRUE)]
  has <- function(x) expect_true(any(grepl(x, e, fixed = TRUE)), info = x)
  has("code list TRT01A, value \"A\": colour \"greyish\" is not a colour")
  has("code list TRT01A, value \"B\": `color` is not a key of a code list's value: write `colour`.")
  has("code list TRT01A, value \"C\": shape \"31\" is not a point shape. Write a number from 0 to 25 or one of:")
  has("code list TRT01A, value \"A\": linetype \"wavy\" is not a line type. Write one of: blank, solid, dashed")
  has("code list TRT01A, value \"B\": fill \"#12\" is not a colour")
  expect_length(e, 5L)
  # (none of the keys is an unknown one)
  expect_false(any(grepl("is not a key tflspec reads", p$message, fixed = TRUE)))
  # (and the figure is drawn, the wrong ones left out)
  f <- cld_figure("f_km", study = cld_cl(a = ", colour: \"greyish\", shape: 31", b = ", color: red"))
  expect_identical(cld_scale(f$plot, "colour"), cld_pal)
})

# ---- tables, listings, numbers, the file ------------------------------------------

cld_full <- function() {
  cld_cl(a = ", colour: \"#111111\", fill: grey80, shape: 17, linetype: dashed", b = ", colour: steelblue")
}

test_that("SR1560 a table's and a listing's programs and results, and the ARD's fingerprint, are as they were", {
  cld_skip()
  s <- cld_study()
  w <- setwd(s$dir)
  on.exit(setwd(w))
  unlink(list.files(file.path("spec", "outputs"), full.names = TRUE))
  run <- function(study, report) {
    writeLines(c(s$defaults, study), file.path("spec", "defaults.yml"))
    writeLines(c("id: T-DM", "kind: table", "label: DM",
                 "template: {name: tflspec_v1/t_dm_baseline, population: SAF, by: TRT01A, continuous: [AGE], categorical: [SEX]}", report),
               file.path("spec", "outputs", "T-DM.yml"))
    writeLines(c("id: L-DM", "kind: listing", "label: L",
                 "template: {name: tflspec_v1/l_records, population: SAF, from: ADSL, columns: [{vars: [USUBJID], label: Subject}, {vars: [TRT01A], label: Arm}]}", report),
               file.path("spec", "outputs", "L-DM.yml"))
    st <- tfl_read_study_spec(s$dir)
    lapply(stats::setNames(nm = c("T-DM", "L-DM")), function(id) {
      code <- cld_quiet(tfl_report_code(tfl_read_output(file.path("spec", "outputs", paste0(id, ".yml"))), study = st))
      ard <- if (id == "T-DM") cld_quiet(tfl_build_ard(st, output_id = id, save = FALSE))
      f <- cld_quiet(tfl_run_output(id, dir = s$dir))
      list(code = grep("Generated|[0-9]{4}-[0-9]{2}-[0-9]{2}", unlist(code), invert = TRUE, value = TRUE),
           ard = if (!is.null(ard)) as.data.frame(ard)$stat,
           fingerprint = if (id == "T-DM") {
             sh <- cld_quiet(tfl_sheets_from_spec(st, tfl_read_outputs(s$dir)))
             tfl_ard_spec_hash(tfl_ard_spec(sh$ard), id, dir = s$dir, codelists = sh$table$codelists)
           },
           rtf = grep("[0-9]{4}-[0-9]{2}-[0-9]{2}|[0-9]{2}:[0-9]{2}", readLines(f, warn = FALSE), invert = TRUE, value = TRUE))
    })
  }
  was <- run(cld_cl(), cld_cl())
  now <- run(cld_full(), cld_full())
  expect_identical(now, was)
})

test_that("SR0366 a report's list is written back word for word, the study's through the sheets", {
  s <- cld_study()
  w <- setwd(s$dir)
  on.exit(setwd(w))
  unlink(list.files(file.path("spec", "outputs"), full.names = TRUE))
  f <- file.path("spec", "outputs", "F-RT.yml")
  writeLines(c("id: F-RT", "kind: figure", "label: F",
               "template: {name: tflspec_v1/f_km, population: ITT, param: OS, by: TRT01A}", cld_full()), f)
  tfl_write_output(tfl_read_output(f), f)
  once <- readLines(f)
  tfl_write_output(tfl_read_output(f), f)
  expect_identical(readLines(f), once)
  expect_identical(tfl_read_output(f)$codelists$TRT01A[[1L]],
                   list(value = "A", label = "Arm A", colour = "#111111", fill = "grey80", shape = 17L, linetype = "dashed"))
  expect_match(paste(once, collapse = "\n"), "colour: '#111111'|colour: \"#111111\"")

  writeLines(c(s$defaults, cld_full()), file.path("spec", "defaults.yml"))
  st <- tfl_read_study_spec(s$dir)
  sheets <- cld_quiet(tfl_sheets_from_spec(st, tfl_read_outputs(s$dir)))
  expect_identical(sheets$study_codelists$colour[sheets$study_codelists$name == "TRT01A"], c("#111111", "steelblue", NA))
  expect_identical(sheets$table$codelists$fill[sheets$table$codelists$value == "A"], "grey80")
  to <- tempfile("cldw")
  cld_quiet(tfl_yaml_from_sheets(sheets, to))
  d <- .series_read_yaml(file.path(to, "spec", "defaults.yml"))
  expect_identical(d$codelists$TRT01A, .series_read_yaml(file.path("spec", "defaults.yml"))$codelists$TRT01A)
  o <- tfl_read_output(file.path(to, "spec", "outputs", "F-RT.yml"))
  expect_identical(o$codelists$TRT01A, tfl_read_output(f)$codelists$TRT01A)
})

test_that("SR0366 sheets of a study with no display attribute have no column for them", {
  s <- cld_study()
  w <- setwd(s$dir)
  on.exit(setwd(w))
  unlink(list.files(file.path("spec", "outputs"), full.names = TRUE))
  writeLines(c(s$defaults, cld_cl()), file.path("spec", "defaults.yml"))
  writeLines(c("id: F-RT", "kind: figure", "label: F",
               "template: {name: tflspec_v1/f_km, population: ITT, param: OS, by: TRT01A}", cld_cl()),
             file.path("spec", "outputs", "F-RT.yml"))
  sheets <- cld_quiet(tfl_sheets_from_spec(tfl_read_study_spec(s$dir), tfl_read_outputs(s$dir)))
  keys <- c("colour", "fill", "shape", "linetype")
  expect_length(intersect(names(sheets$study_codelists), keys), 0L)
  expect_length(intersect(names(sheets$table$codelists), keys), 0L)
})

# ---- the groups with no key ------------------------------------------------------

# every layer's colour, fill, shape and line type of every plot of a figure
cld_drawn <- function(p) {
  if (inherits(p, "patchwork")) {
    return(do.call(c, lapply(seq_len(length(p$patches$plots) + 1L), function(i) cld_drawn(p[[i]]))))
  }
  if (!inherits(p, "ggplot")) return(list())
  lapply(suppressWarnings(ggplot2::ggplot_build(p))$data, function(d) {
    d <- d[intersect(c("x", "y", "colour", "fill", "shape", "linetype"), names(d))]
    d[] <- lapply(d, as.character)
    # (one look, two spellings: a scale says "solid" and "plus", a layer's own 1 and 3)
    if (length(d$linetype)) d$linetype[d$linetype %in% "1"] <- "solid"
    if (length(d$shape)) d$shape[d$shape %in% "plus"] <- "3"
    d
  })
}

test_that("SR1560 the groups with no key are drawn as with the list without keys, whatever the order of the data", {
  cld_skip()
  key <- c("codelists:", "  GRP:", paste0("    - {value: ASI, colour: \"#123456\", fill: \"#654321\", ",
                                         "shape: star, linetype: \"1313\"}"))
  # (the study's list taken by the variable's name orders the groups too, keys or not)
  plain <- c("codelists:", "  GRP:", "    - {value: ASI}")
  as_factor <- function(d) lapply(d, function(x) {
    x$GRP <- factor(x$GRP, c("ASI", "EUR", "AME"))
    x
  })
  has <- function(d, marks) {
    Reduce(`|`, lapply(intersect(c("colour", "fill"), names(d)), function(a) d[[a]] %in% marks), logical(nrow(d)))
  }
  for (t in names(cld_reports)) {
    args <- gsub("by: TRT01A", "by: GRP", cld_reports[[t]])
    args <- gsub("ref_group: A, compare: [B, C]", "ref_group: AME, compare: [ASI, EUR]", args, fixed = TRUE)
    for (data in list(text = identity, factor = as_factor)) {
      was <- cld_drawn(cld_figure(t, study = plain, data = data, args = args)$plot)
      now <- cld_drawn(cld_figure(t, study = key, data = data, args = args)$plot)
      expect_length(now, length(was))
      # (ASI's own rows: its colour or fill, which no other group has; with no key, the
      # one colour of the style that is then in no row)
      mine <- c("#123456", "#654321")
      used <- unlist(lapply(now, function(d) unlist(d[intersect(c("colour", "fill"), names(d))])))
      had <- setdiff(if (t == "f_forest_hr") cld_pal[1:2] else cld_pal, used)
      expect_length(had, 1L)
      keyed <- 0L
      for (i in seq_along(now)) {
        b <- has(now[[i]], mine)
        keyed <- keyed + sum(b)
        # (a line's data gain a `shape` column it does not draw when shapes are mapped)
        cols <- intersect(names(now[[i]]), names(was[[i]]))
        # each mark by its place and look, in any order
        marks <- function(d) if (nrow(d)) do.call(paste, d[cols]) else character()
        x <- marks(now[[i]][!b, , drop = FALSE])
        y <- marks(was[[i]][!has(was[[i]], had), , drop = FALSE])
        expect_identical(setdiff(x, y), character(), info = paste(t, "layer", i))
        # (with shapes, f_km draws its censor marks by a layer of its own, which may
        # hold one mark less than add_censor_mark()'s)
        expect_lte(length(setdiff(y, x)), if (t %in% c("f_km", "f_km_fn")) 1L else 0L)
      }
      expect_gt(keyed, 0L)
    }
  }
})

test_that("SR1560 tfl_group_keys() takes the groups in ggplot2's order, and the style's colours by name where named", {
  e <- new.env()
  e$cl_region_colour <- c(EUROPE = "#111111")
  pal <- unname(tfl_fig_palettes()[["treatment"]])
  g <- c("EUROPE", "ASIA", NA, "EUROPE")
  expect_identical(tfl_group_keys(NULL, g, "REGION", env = e), c(ASIA = pal[1L], EUROPE = "#111111"))
  expect_identical(tfl_group_keys(NULL, factor(g, c("EUROPE", "AFRICA", "ASIA")), "REGION", env = e),
                   c(EUROPE = "#111111", ASIA = pal[2L]))
  expect_identical(tfl_group_keys(NULL, c(10, 2, 1), "REGION", env = e),
                   stats::setNames(pal[1:3], c("1", "2", "10")))
  st <- tfl_fig_style()
  named <- st$colours[st$colours$palette == "treatment", ][1:2, ]
  named$value <- c("EUROPE", "ASIA")
  named$colour <- c("#AAAAAA", "#BBBBBB")
  st$colours <- rbind(st$colours[st$colours$palette != "treatment", ], named)
  withr::local_options(tflspec.fig_style = st)
  expect_identical(tfl_group_keys(NULL, c("EUROPE", "ASIA", "OTHER"), "REGION", env = e),
                   c(ASIA = "#BBBBBB", EUROPE = "#111111", OTHER = "grey50"))
})
