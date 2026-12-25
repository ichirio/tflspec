# The code SPEC's figure content card (`- km_curves: {...}`): a series
# figure template written out (tfl_template_to_spec()), through YAML and the
# sheets, and its program (tfl_content_code()).  Fictional data only.

fk_lines <- function() {
  list(
    km = c("id: F-21", "kind: figure", "label: Kaplan-Meier", "data:", "  - id: adsl_sub", "    population: ITT",
           "template:", "  name: tflspec_v1/f_km_fn", "  population: ITT", "  param: OS", "  time_unit: months",
           "  by: TRT01A"),
    forest = c("id: F-22", "kind: figure", "label: Forest", "data:", "  - id: adsl_sub", "    population: ITT",
               "template:", "  name: tflspec_v1/f_forest_hr", "  ref_group: Drug X", "  param: OS", "  subgroup_vars: [SEX]",
               "  by: TRT01A", "  compare: [Drug X]",
               "  conditions:", "    - {subgroup: SEX, subgroup_lvl: F, where: !r SEX == \"F\"}"))
}

fk_adtte <- function() {
  set.seed(20261117)
  n <- 40L
  data.frame(
    TRT01A = rep(c("Control", "Drug X"), each = n / 2L),
    SEX = rep(c("F", "M"), times = n / 2L),
    AVAL = round(c(stats::rexp(n / 2L, 1 / 200), stats::rexp(n / 2L, 1 / 320)) + 1),
    CNSR = stats::rbinom(n, 1L, 0.3),
    stringsAsFactors = FALSE)
}

fk_spec <- function(lines, d) {
  f <- file.path(d, "spec", "outputs", paste0(sub("^id: ", "", lines[1L]), ".yml"))
  writeLines(lines, f)
  on.exit(unlink(f))
  invisible(copy_series_templates(d))
  tfl_template_to_spec(tfl_read_output(f), tfl_read_study_spec(d))
}

# the lines after the first (a comment saying where the call came from)
fk_body <- function(code) as.character(code)[-1L]

test_that("SR0155 tfl_template_to_spec() writes the content function's card for a series figure template", {
  skip_on_cran()
  skip_if_not_installed("haven")
  d <- file.path(tempdir(), "fig-key-1")
  unlink(d, recursive = TRUE)
  on.exit(unlink(d, recursive = TRUE))
  tplfig_study(d, c("adsl", "adtte"), id = "FK-1")
  km <- fk_spec(fk_lines()$km, d)
  # (B names the style its template's chain folds on, canon 12-01 :520)
  expect_identical(km$template$name, "tflspec_v1/page_standard+style_figure")
  expect_null(km$figure)
  k <- .fig_content_card(km)
  expect_identical(k$name, "km_curves")
  # the model's arguments, then the function's params
  expect_identical(names(k$args)[1:3], c("by", "time", "censor"))
  expect_identical(k$args$by, "TRT01A")
  expect_identical(k$args$time_unit, "months")
  expect_identical(k$args$legend_position, "bottom")
  fo <- fk_spec(fk_lines()$forest, d)
  # (axis_title_width: the study's figure style's, 50, as resolved)
  expect_identical(.fig_content_key(fo), list(name = "forest_hr", args = list(compare = "Drug X", compare_layout = "colours",
                                                                    overall_label = "All subjects",
                                                                    size_by_n = FALSE, bold_headings = FALSE, n_text = TRUE,
                                                                    hr_cell = "{estimate:.2f} ({conf.low:.2f}, {conf.high:.2f})",
                                                                    conf_level = 0.95,
                                                                    axis_title_width = 50)))
})

test_that("the card goes through YAML and the sheets, and writes the same call as the template's path", {
  skip_on_cran()
  skip_if_not_installed("haven")
  d <- file.path(tempdir(), "fig-key-2")
  unlink(d, recursive = TRUE)
  on.exit(unlink(d, recursive = TRUE))
  tplfig_study(d, c("adsl", "adtte"), id = "FK-2")
  st <- tfl_read_study_spec(d)
  for (k in c("km", "forest")) {
    lines <- fk_lines()[[k]]
    spec <- fk_spec(lines, d)
    # YAML
    f <- file.path(d, "spec", "outputs", paste0(spec$id, ".yml"))
    tfl_write_output(spec, f)
    txt <- paste(readLines(f), collapse = "\n")
    expect_match(txt, paste0("content:\n  - ", .fig_content_card(spec)$name, ":\n"), fixed = TRUE, info = k)
    back <- tfl_read_output(f)
    expect_equal(.fig_content_key(back), .fig_content_key(spec), info = k)
    # the program: the same call as the template's own path
    ref <- tfl_content_code(tfl_template_resolve(tflspec:::.series_read_yaml(
      { g <- tempfile(fileext = ".yml"); writeLines(lines, g); g }), study = st$study))
    expect_identical(fk_body(tfl_content_code(back)), fk_body(ref), info = k)
    expect_identical(fk_body(tfl_content_code(spec)), fk_body(ref), info = k)
    # the sheets, and YAML from the sheets has it again
    sh <- suppressWarnings(tfl_sheets_from_yaml(d))
    out <- file.path(tempdir(), paste0("fig-key-out-", k))
    unlink(out, recursive = TRUE)
    copy_series_templates(out, series = "tflspec_v1")
    suppressMessages(suppressWarnings(tfl_yaml_from_sheets(sh, out)))
    g <- list.files(out, paste0("^", spec$id, "[.]yml$"), recursive = TRUE, full.names = TRUE)
    expect_length(g, 1L)
    expect_equal(.fig_content_key(tfl_read_output(g[[1L]])), .fig_content_key(spec), info = k)
    unlink(out, recursive = TRUE)
    unlink(f)
  }
})

test_that("a code SPEC's figure program runs to a ggplot", {
  skip_on_cran()
  skip_if_not_installed("ggplot2", "3.5.2")
  skip_if_not_installed("ggsurvfit")
  skip_if_not_installed("survival")
  skip_if_not_installed("cards")
  skip_if_not_installed("cardx")
  skip_if_not_installed("broom.helpers")
  skip_if_not_installed("haven")
  d <- file.path(tempdir(), "fig-key-3")
  unlink(d, recursive = TRUE)
  on.exit(unlink(d, recursive = TRUE))
  tplfig_study(d, c("adsl", "adtte"), id = "FK-3")
  tt <- fk_adtte()
  km <- fk_spec(fk_lines()$km, d)
  bign <- cards::ard_tabulate(tt, variables = "TRT01A")
  bign$analysis_id <- "BIGN"
  st <- tfl_read_study_spec(d)
  p <- tfl_content_run(tfl_resolve_output(km, st), list(adtte_sub = tt, ard = bign), study = st)
  expect_s3_class(p, "ggplot")
  expect_no_error(ggplot2::ggplot_build(p))
})

test_that("a missing model argument, an unknown argument, and the card beside others stop", {
  o <- spec_output("figure", "F-9")
  o$content <- list(tfl_item("km_curves", list(by = "TRT01A")))
  expect_error(tfl_content_code(o), "the card km_curves needs time, censor")
  o$content <- list(tfl_item("forest_hr", list(colour = "red")))
  expect_error(tfl_content_code(o), "forest_hr() takes no argument colour", fixed = TRUE)
  o$content <- list(tfl_item("forest_hr", list()), tfl_item("ggplot", list()))
  expect_error(tfl_content_code(o), "is that card alone in `content:`", fixed = TRUE)
})
