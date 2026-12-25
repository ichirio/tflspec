# Basic normal-path tests of chapter 3 requirements that had no test named by
# their IDs (functional spec 03-series-tflspec-v1.md): the automatic column
# header of four layouts (SR0319, SR0758, SR0776, SR0974, SR1125), the page
# styles (SR0685, SR0697, SR0698), the layouts' defaults (SR0859), f_forest_hr's
# common arguments (SR1250), the meaning of a name (SR0861), the designer's
# figures (SR0159).  One check of each requirement; the edges and errors come
# after the spec settles.  Fictional data only.

rbp_study <- list(settings = list())
rbp_auto <- function(name, ...) {
  tfl_col_header_auto(list(id = "X", kind = "table", template = c(list(name = paste0("tflspec_v1/", name)), list(...))),
                      study = rbp_study)
}
rbp_text <- function(a) a$text[!is.na(a$text)]
rbp_resolve <- function(name, ..., kind = "table") {
  tfl_template_resolve(list(id = "X", kind = kind, label = "A report",
                            template = c(list(name = paste0("tflspec_v1/", name)), list(...))), study = rbp_study)
}

test_that("SR0319 the column header is the automatic one, or the one written in col_header", {
  base <- list(population = "SAF", by = "TRT01A", continuous = "AGE")
  auto <- do.call(rbp_auto, c(list("t_summary"), base))
  o <- do.call(rbp_resolve, c(list("t_summary"), base))
  expect_identical(unclass(attr(o, "col_header"))$keys, "TRT01A")
  own <- list(list(line = "1", cols = "row_label", text = "Parameter"),
              list(line = "1", cols = ".values", span = "each", text = "{col}"))
  o <- do.call(rbp_resolve, c(list("t_summary"), base, list(col_header = own)))
  hd <- NULL
  for (it in unclass(o)[["content"]]) {
    if (identical(unclass(it)[["fn"]], "plan_col_header")) hd <- unclass(it)[["args"]][["header"]]
  }
  expect_true(any(grepl("Parameter", unlist(hd), fixed = TRUE)))
  expect_false(any(grepl("Parameter", unlist(auto), fixed = TRUE)))
})

test_that("SR0758 t_hierarchy's automatic header: the group's name and N, and n (%) under them; a reference group adds a risk difference column", {
  a <- rbp_auto("t_hierarchy", from = "ADAE", by = "TRT01A", hierarchy = c("AEBODSYS", "AEDECOD"))
  expect_true("{col}\n(N={n})\nn (%)" %in% rbp_text(a))
  b <- rbp_auto("t_hierarchy", from = "ADAE", by = "TRT01A", hierarchy = c("AEBODSYS", "AEDECOD"), ref_group = "Drug X")
  expect_true("risk_diff" %in% b$cols)
})

test_that("SR0776 t_shift's automatic header: the group's name and N, the categories under them, and Baseline over the row labels", {
  a <- rbp_auto("t_shift", by = "TRT01A")
  expect_true("{col1} (N={n})" %in% rbp_text(a))
  expect_true("{col}" %in% rbp_text(a))
  expect_true("Baseline" %in% rbp_text(a))
})

test_that("SR0974 t_by_visit's automatic header: Value and Change from Baseline under the group, Visit over the row labels", {
  a <- rbp_auto("t_by_visit", population = "SAF", from = "ADLB", param = "ALT", by = "TRT01A")
  expect_true(all(c("Visit", "Value", "Change from Baseline") %in% rbp_text(a)))
})

test_that("SR1125 t_listing_summary's automatic header: Subject ID over the row labels, the values of across over the value columns", {
  a <- rbp_auto("t_listing_summary", population = "SAF", from = "ADLB", by = "TRT01A", across = "PARAMCD")
  expect_true("Subject ID" %in% rbp_text(a))
  expect_true("{col}" %in% rbp_text(a))
})

test_that("SR0685 page_standard sets the page the table says: Letter landscape, 0.75 in margins, Courier New 9 pt, six header lines, the program line in the footer", {
  pg <- unclass(rbp_resolve("page_standard"))$page
  expect_identical(pg$rtf_page, list(paper_size = "letter", orientation = "landscape", margin_top_in = 0.75,
                                     margin_bottom_in = 0.75, margin_left_in = 0.75, margin_right_in = 0.75))
  expect_identical(pg$rtf_style$font, "Courier New")
  expect_identical(pg$rtf_style$font_size_half_points, 18L)
  expect_true(isTRUE(pg$rtf_tables$auto_section))
  expect_identical(names(pg$header$first), as.character(1:6))
  expect_match(paste(unlist(pg$footer$last), collapse = " "), "{PROGRAM_FULL}", fixed = TRUE)
})

test_that("SR0697 SR0698 page_small: the margins 0.5 in left and right and 7 pt text; the header and footer lines as page_standard's", {
  std <- unclass(rbp_resolve("page_standard"))$page
  pg <- unclass(rbp_resolve("page_small"))$page
  expect_identical(pg$rtf_page$margin_left_in, 0.5)
  expect_identical(pg$rtf_page$margin_right_in, 0.5)
  expect_identical(pg$rtf_page$paper_size, "letter")
  expect_identical(pg$rtf_page$margin_top_in, 0.75)
  expect_identical(pg$rtf_style$font_size_half_points, 14L)
  expect_identical(pg$header, std$header)
  expect_identical(pg$footer, std$footer)
})

test_that("SR0859 the layouts' defaults are the table's: the series' values resolved, the plain ones as written", {
  a <- attr(rbp_resolve("t_hierarchy", by = "TRT01A"), "args")
  expect_identical(a$population, "SAF")
  expect_identical(a$total, FALSE)
  expect_identical(a$total_label, "Total")
  expect_identical(a$missing_label, "Missing")
  expect_identical(a$max_rows, 24L)
  expect_identical(a$from, "ADAE")
  s <- attr(rbp_resolve("t_summary", population = "SAF", by = "TRT01A", continuous = "AGE"), "args")
  expect_identical(s$max_rows, 26L)
  expect_identical(s$from, "ADSL")
  expect_true(s$missing_row)
  f <- attr(rbp_resolve("f_forest_hr", by = "TRT01A", param = "PFS", ref_group = "Control", kind = "figure"), "args")
  expect_identical(f$population, "FAS")
  expect_identical(f$from, "ADTTE")
  expect_identical(attr(rbp_resolve("l_records", from = "ADAE", columns = list(list(vars = "USUBJID")), kind = "listing"),
                        "args")$max_rows, 36L)
})

test_that("SR1250 f_forest_hr has none of the y axis and legend arguments of the common figure arguments", {
  nm <- tfl_arg_defs(template = "tflspec_v1/f_forest_hr")$name
  gone <- c("y_label", "y_breaks", "y_min", "y_max", "ref_y", "legend_position", "legend_title", "legend_n",
            "colours", "shapes", "linetypes")
  expect_identical(intersect(nm, gone), character())
  expect_true(all(c("x_label", "x_min", "x_max") %in% nm))
})

test_that("SR0861 an argument of one name has one meaning in every template: its kind of value (a column, a map, a list, a choice word ...), in the templates that have it", {
  tpls <- sub("[.]yml$", "", list.files(system.file("series", "tflspec_v1", "templates", package = "tflspec"), "[.]yml$"))
  tpls <- setdiff(tpls, c("page_standard", "page_small", "style_table", "style_figure", "style_listing"))
  defs <- lapply(tpls, function(t) tfl_arg_defs(template = paste0("tflspec_v1/", t))[, c("name", "type")])
  all <- do.call(rbind, defs)
  all <- all[all$name != "...", ]
  # (the kind of value, by name: one or a list of them is one meaning -- `by` is a column or a
  # list of columns; an `enum[...]` is a choice word whatever its words, and `enum[...]|map<column,
  # enum[...]>` (one for all, or one by variable) is the same kind; a list of columns, a number, `r`
  # and a map are other kinds)
  kind1 <- function(x) {
    x <- sub("^list<(.*)>$", "\\1", x)
    while (grepl("[[<][^][<>]*[]>]", x, perl = TRUE)) x <- gsub("[[<][^][<>]*[]>]", "", x, perl = TRUE)
    if (x %in% c("enum", "enum|map")) "enum" else x
  }
  kind <- function(x) vapply(x, kind1, "", USE.NAMES = FALSE)
  kinds <- tapply(all$type, all$name, function(x) length(unique(kind(x))))
  expect_identical(names(kinds)[kinds > 1L], character())
})

test_that("SR0159 the designer's figures F-14-2-3 and F-14-2-4 of the sample study are reports of f_km and f_forest_hr", {
  d <- test_path("fixtures", "programs-family", "study", "sample", "spec", "outputs")
  expect_identical(tfl_read_output(file.path(d, "F-14-2-3.yml"))$template$name, "tflspec_v1/f_km")
  expect_identical(tfl_read_output(file.path(d, "F-14-2-4.yml"))$template$name, "tflspec_v1/f_forest_hr")
})

test_that("SR0987 f_trend draws with the look of f_box: the same theme call and the same figure style", {
  code <- function(tpl) {
    o <- rbp_resolve(tpl, population = "SAF", from = "ADLB", param = "ALT", by = "TRT01A",
                     value = if (tpl == "f_trend") "CHG" else "AVAL", kind = "figure")
    paste(tfl_content_code(o), collapse = "\n")
  }
  theme <- function(x) regmatches(x, regexpr("theme_tfl\\([^)]*\\)", x))
  expect_identical(theme(code("f_trend")), theme(code("f_box")))
  expect_identical(length(theme(code("f_box"))), 1L)
  fs <- function(tpl) unclass(rbp_resolve(tpl, population = "SAF", from = "ADLB", param = "ALT", by = "TRT01A",
                                          value = "AVAL", kind = "figure"))$figure_style
  expect_identical(fs("f_trend"), fs("f_box"))
})
