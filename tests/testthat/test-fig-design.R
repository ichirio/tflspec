run_design <- function(design, adam = tfl_example_adam(), ard = NULL) {
  code <- tfl_fig_design_code(design, "t")
  e <- new.env()
  for (n in names(adam)) assign(tolower(n), adam[[n]], envir = e)
  # a figure reading an ARD: the ARD, and the study helpers that read it
  if (!is.null(ard)) {
    assign("ard", ard, envir = e)
    eval(parse(text = tfl_helpers_code()), envir = e)
  }
  dir <- tempfile("fig")
  dir.create(dir)
  owd <- setwd(dir)
  on.exit(setwd(owd), add = TRUE)
  pdf(NULL)
  on.exit(dev.off(), add = TRUE)
  suppressMessages(eval(parse(text = code), envir = e))
  list(code = code, fig = e$fig, png = file.exists(e$fig_path))
}

test_that("the pieces are described, the catalog's layers with them", {
  p <- tfl_fig_parts()
  expect_setequal(unique(p$section), c("data", "plot", "layers"))
  expect_true(all(c("read", "join", "survfit", "summary", "km_curve", "risk_table",
                    "line", "errorbar", "ribbon", "boxplot", "text_repel") %in% p$piece))
  expect_equal(p$kind[p$piece == "hline" & p$field == "yintercept"], "values")
  expect_true("data" %in% p$field[p$piece == "line"])
  expect_false("data" %in% p$field[p$piece == "hline"])
})

test_that("your own code, and any function, fit in", {
  d <- tfl_fig_design(
    data = list(list(step = "read", dataset = "ADLB"),
                list(step = "data_code", code = "df <- df[df$AVAL > 0, ]"),
                list(step = "derive", variable = "LOGV", expr = "log(AVAL)")),
    plot = list(x_label = "Visit"),
    layers = list(list(layer = "geom", geom = "geom_boxplot",
                       aes = "x = AVISIT | y = LOGV", params = "outlier.shape = NA"),
                  list(layer = "layer_code", code = "p <- p + ggplot2::ggtitle('mine')")))
  r <- run_design(d)
  expect_true(r$png)
  expect_true(any(grepl("adlb_sub <- adlb_sub[adlb_sub$AVAL > 0, ]", r$code, fixed = TRUE)))
  expect_true(any(grepl("geom_boxplot(data = adlb_sub, aes(x = AVISIT, y = LOGV), outlier.shape = NA)",
                        r$code, fixed = TRUE)))
})

test_that("the checks find what does not fit the data", {
  adam <- tfl_example_adam()
  d <- tfl_fig_design(
    data = list(list(step = "read", dataset = "ADTTE"),
                list(step = "param", value = "NOPE"),
                list(step = "join", dataset = "ADSL", vars = "TRT01A, NOVAR"),
                list(step = "flag", variable = "XFL"),
                list(step = "zap")),
    stats = list(list(step = "survfit", time = "AVAL", censor = "CNSR", by = "TRT01A")),
    plot = list(legend = "left", colour_by = "TRT01A"),
    layers = list(list(layer = "censor_mark"),
                  list(layer = "line", data = "sm", x = "A", y = "B")))
  p <- tfl_check_fig_design(d, adam)
  has <- function(part, pat) any(startsWith(p$part, part) & grepl(pat, p$problem))
  expect_true(has("data[2]", "no PARAMCD NOPE"))
  expect_true(has("data[3]", "NOVAR"))
  expect_true(has("data[4]", "XFL"))
  expect_true(has("data[5]", "unknown"))
  expect_true(has("plot", "not one of"))
  expect_true(has("layers[1]", "needs the KM curves"))
  expect_true(has("layers[2]", "no data or statistics named sm"))
  d2 <- tfl_fig_design(layers = list(list(layer = "hline", yintercept = 0),
                                      list(layer = "km_curve")))
  expect_true(any(grepl("first layer", tfl_check_fig_design(d2)$problem)))
})

test_that("a figure's own colours over the palette, and its legend title (#577)", {
  d <- tfl_fig_design(
    data = list(list(step = "read", dataset = "ADSL")),
    plot = list(colour_by = "TRT01A", colours = list(`Drug B` = "grey40"), legend_title = "Treatment"),
    layers = list(list(layer = "point", x = "TRT01A", y = "TRTDURD", colour = "TRT01A")))
  code <- tfl_fig_design_code(d, save = FALSE)
  txt <- paste(code, collapse = "
")
  expect_match(txt, "pal <- replace(setNames(rep_len(", fixed = TRUE)
  expect_match(txt, "lv), c(\"Drug B\"), c(\"grey40\"))", fixed = TRUE)
  expect_match(txt, "labs(colour = \"Treatment\", fill = \"Treatment\"", fixed = TRUE)
  expect_false(grepl("legend.title = element_blank()", txt, fixed = TRUE))
  r <- run_design(d)
  expect_true(r$png)
  # with the setup, and as text
  d$plot$colours <- "Drug B = grey40, Drug A = #D62728"
  code <- paste(tfl_fig_design_code(d, setup = TRUE, save = FALSE), collapse = "
")
  expect_match(code, "pal <- replace(tfl_colours(\"treatment\", levels(factor(adsl_sub$TRT01A))), c(\"Drug B\", \"Drug A\"), c(\"grey40\", \"#D62728\"))",
               fixed = TRUE)
  x <- tfl_fig_content_from_design(d)
  fns <- vapply(x$content, function(it) it$fn, "")
  expect_true("scale_colour_manual" %in% fns)
  expect_false("scale_colour_tfl" %in% fns)
  # without: as before
  d$plot$colours <- NULL
  d$plot$legend_title <- NULL
  expect_match(paste(tfl_fig_design_code(d, save = FALSE), collapse = "
"),
               "legend.title = element_blank()", fixed = TRUE)
})

test_that("ref_label with facet_by is drawn inside each panel, and asks for no margin", {
  mk <- function(facet) {
    plot <- list(x_label = "Visit", y_label = "Value")
    if (facet) plot$facet_by <- "TRT"
    tfl_fig_design(
      data = list(list(step = "code", code = paste0(
        'df <- data.frame(TRT = rep(c("A", "B"), each = 3), x = rep(1:3, 2), ',
        'y = c(1, 2, 3, 2, 3, 4))'))),
      plot = plot,
      layers = list(list(layer = "geom", geom = "geom_line", data = "df", aes = "x = x | y = y"),
                    list(layer = "ref_label", y = "2.5", label = "Limit")))
  }
  lines_of <- function(facet) tfl_fig_design_code(mk(facet), save = FALSE, name = "fig")
  # (the code is wrapped over lines: its words, one space apart)
  flat <- function(facet) gsub("[[:space:]]+", " ", paste(lines_of(facet), collapse = " "))
  code_f <- flat(TRUE)
  expect_match(code_f, "aes(x = -Inf, y = y, label = label), hjust = -0.1, vjust = -0.5,",
               fixed = TRUE)
  expect_false(grepl("margin(5.5, 50", code_f, fixed = TRUE))
  expect_false(grepl("clip", code_f, fixed = TRUE))

  # without panels: the label right of the panel, the margin and clip off, as before
  code_n <- flat(FALSE)
  expect_match(code_n, "annotate(\"text\", x = Inf, y = 2.5, label = \"Limit\", hjust = -0.3",
               fixed = TRUE)
  expect_match(code_n, "margin(5.5, 50, 5.5, 5.5)", fixed = TRUE)
  expect_match(code_n, "coord_cartesian(clip = \"off\")", fixed = TRUE)

  # drawn: the label row sits at the left edge of every panel
  env <- new.env()
  pdf(NULL)
  on.exit(dev.off(), add = TRUE)
  suppressMessages(eval(parse(text = lines_of(TRUE)), envir = env))
  b <- ggplot2::ggplot_build(env$fig)
  rows <- Filter(function(d) "label" %in% names(d), b$data)
  expect_length(rows, 1L)
  rows <- rows[[1L]]
  expect_equal(nrow(rows), 2L)
  expect_setequal(as.character(rows$PANEL), c("1", "2"))
  expect_true(all(rows$x == -Inf))
  expect_true(all(rows$y == 2.5))
})

test_that("plot.colours as text: split at the commas between pairs, and a call is said not to be a colour", {
  own <- function(x) .fig_own_colours(list(colours = x))
  expect_identical(own("CR = darkgreen, PD = #D62728"), c(CR = "darkgreen", PD = "#D62728"))
  expect_identical(own("CR=darkgreen,PD=#D62728"), c(CR = "darkgreen", PD = "#D62728"))
  expect_error(own("X = rgb(1,0,0), Y = blue"), "`rgb(1,0,0)` is a call, not a colour R reads", fixed = TRUE)
  expect_error(own("X = blue, Y = rgb(1,0,0)"), "hex code")
  expect_error(own("X = blue, Y"), "value = colour pairs")
  expect_identical(own(c(X = "blue")), c(X = "blue"))
})

test_that("a report's content code carries no study helper: the program's setup has them (A3)", {
  code <- c("adlb_sub <- order_levels(adlb_sub)", "lab <- fmt_num(x, 2)")
  expect_true(length(tflspec:::.fig_script_head(code)) > 0L)
  expect_length(tflspec:::.fig_script_head(code, setup = TRUE), 0L)
  old <- options(tflspec.fig_in_program = TRUE)
  on.exit(options(old), add = TRUE)
  expect_length(tflspec:::.fig_script_head(code), 0L)
})

test_that("a script of its own names every package its own code calls as pkg::fn", {
  # forest_or's own code calls rtfreporter::round_num(): the script needs it
  expect_identical(tflspec:::.fig_script_needs("lab <- rtfreporter::round_num(x, 1)"),
                   "rtfreporter")
  # pkg:::fn is a call of the package too
  expect_identical(tflspec:::.fig_script_needs("y <- scales:::percent(x)"), "scales")
  # R's base packages are installed with R: not named
  expect_identical(tflspec:::.fig_script_needs("m <- stats::median(x)"), character())
  expect_identical(tflspec:::.fig_script_needs(c("m <- stats::median(x)",
                                                 "g <- grid::unit(1, 'mm')",
                                                 "v <- utils::head(x)")), character())
  # a package the script attaches with library() is not named
  expect_identical(tflspec:::.fig_script_needs("y <- scales::percent(x)", libs = "scales"),
                   character())
  # a pkg:: in a comment or a string is not a call
  expect_length(tflspec:::.fig_script_needs("x <- 1 # scales::percent"), 0L)
  expect_length(tflspec:::.fig_script_needs("x <- 'scales::percent(y)'"), 0L)
  # the own code's packages, the writer's and the carried helpers' together, once
  expect_setequal(tflspec:::.fig_script_needs(c("a <- rtfreporter::round_num(x, 1)",
                                                "b <- fmt_num(x, 1)"), needs = "ggtext"),
                  c("ggtext", "rtfreporter"))
  # code in pieces that do not parse together is read piece by piece
  expect_identical(tflspec:::.fig_script_needs(c("p <- f(", "y <- scales::percent(x)")),
                   "scales")
  # with the study's setup, or in a program: what the writer recorded, as is
  expect_identical(tflspec:::.fig_script_needs("a <- rtfreporter::round_num(x, 1)", setup = TRUE),
                   character())
  old <- options(tflspec.fig_in_program = TRUE)
  on.exit(options(old), add = TRUE)
  expect_identical(tflspec:::.fig_script_needs("a <- rtfreporter::round_num(x, 1)",
                                               needs = "ggtext"), "ggtext")
})

# ---- axis_title_width (tflspec#603-4, canon 11-28) ---------------------------------

fd_t90 <- "Mean Change from Baseline in Diastolic Blood Pressure (mmHg) with 95% Confidence Intervals"
fd_t90_50 <- "Mean Change from Baseline in Diastolic Blood\nPressure (mmHg) with 95% Confidence Intervals"

fd_axis <- function(...) {
  tfl_fig_design(
    data = list(list(step = "read", dataset = "ADSL")),
    plot = list(...),
    layers = list(list(layer = "point", x = "TRTDURD", y = "TRTDURD")))
}
# the code as one text; a title as the program writes it (its "\n" escaped)
fd_code <- function(d) paste(tfl_fig_design_code(d, save = FALSE), collapse = "\n")
fd_lit <- function(x) encodeString(x, quote = "\"")

test_that("a designed figure's wrapped axis title is the drawn one", {
  skip_if_not_installed("ggplot2", "3.5.2")
  r <- run_design(fd_axis(y_label = fd_t90))
  expect_identical(ggplot2::get_labs(r$fig)$y, fd_t90_50)
  r <- run_design(fd_axis(y_label = fd_t90, axis_title_width = tfl_unset()))
  expect_identical(ggplot2::get_labs(r$fig)$y, fd_t90)
})


test_that("a time's unit is a named constant of the setup, never a column", {
  expect_identical(tfl_time_unit_days(),
                   c(days_per_week = 7, days_per_month = 30.4375, days_per_year = 365.25))
  expect_true(any(grepl('if (!exists("days_per_month")) days_per_month <- 30.4375',
                        tfl_fig_setup_code(), fixed = TRUE)))
  d <- tfl_fig_design(
    data = list(list(step = "read", dataset = "ADAE"),
                list(step = "time_unit", variable = "ADY", unit = "months")),
    layers = list(list(layer = "point", x = "ADY", y = "AESEQ")))
  # a study's program: the setup defines the constant
  prog <- strsplit(paste(tfl_fig_design_code(d, "F1", setup = TRUE), collapse = "\n"), "\n")[[1]]
  expect_true(any(grepl("mutate(ADY = ADY / days_per_month)", prog, fixed = TRUE)))
  expect_false(any(grepl("30.4375", prog, fixed = TRUE)))
  # a script of its own defines it
  own <- strsplit(paste(tfl_fig_design_code(d, "F1"), collapse = "\n"), "\n")[[1]]
  expect_true(any(grepl("^if [(]!exists[(]\"days_per_month\"[)][)]", own)))
})
