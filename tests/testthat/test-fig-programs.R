# A designed figure's program, as a report program has it (the study's
# figure setup sourced before it, #293): two sections, `# ---- data ----`
# and `# ---- plot ----`, one pipe an object, one `+` chain into `plot`.

fig_program_code <- function(case) {
  as.character(tfl_fig_design_code(case$design, case$id, setup = TRUE, save = FALSE,
                                   name = "plot", codelists = case$codelists))
}

test_that("a step after a named object changes it, in its pipe; code lists go on df first", {
  cl <- data.frame(output_id = "F", variable = "TRT01A", value = c("B", "A"),
                   label = NA, order = 1:2)
  d <- tfl_fig_design(
    data = list(list(step = "read", dataset = "ADSL"),
                list(step = "summary", name = "sm", value = "AGE", by = "TRT01A"),
                list(step = "derive", variable = "lo2", expr = "lo * 2")),
    plot = list(colour_by = "TRT01A"),
    layers = list(list(layer = "point", data = "sm", x = "TRT01A", y = "mean")))
  code <- paste(tfl_fig_design_code(d, "F", setup = TRUE, codelists = cl), collapse = "\n")
  expect_match(code, "adsl_sub <- adsl |>\n  order_levels() |>\n  set_levels(TRT01A = cl_trt01a)", fixed = TRUE)
  expect_match(code, "mutate(se = sd / sqrt(n), lo = mean - se, hi = mean + se) |>\n  mutate(lo2 = lo * 2)",
               fixed = TRUE)
})

test_that("the user's layer code is a statement on p, after the settings", {
  d <- tfl_fig_design(
    data = list(list(step = "read", dataset = "ADSL")),
    plot = list(legend = "bottom"),
    layers = list(list(layer = "hline", yintercept = 0),
                  list(layer = "layer_code", code = "p <- p + ggplot2::ggtitle('mine')"),
                  list(layer = "hline", yintercept = 1),
                  list(layer = "layer_code", code = "p <- p + ggplot2::theme(legend.title = ggplot2::element_text())")))
  code <- tfl_fig_design_code(d, setup = TRUE, save = FALSE, name = "plot")
  i <- which(code == "p <- p + ggplot2::ggtitle('mine')")
  j <- which(startsWith(code, "p <- p + ggplot2::theme(legend.title"))
  expect_length(i, 1L)
  # both layers and every setting before it: the user's code has the last word
  before <- paste(code[seq_len(i)], collapse = "
")
  expect_match(before, "p <- ggplot() +", fixed = TRUE)
  expect_match(before, "yintercept = 1", fixed = TRUE)
  expect_match(before, "legend.position = \"bottom\"", fixed = TRUE)
  expect_true(j > i)
  expect_identical(code[[length(code)]], "plot <- p")
  expect_false(inherits(tryCatch(parse(text = code), error = function(e) e), "error"))
})

test_that("an axis title written empty is no title", {
  d <- tfl_fig_design(data = list(list(step = "read", dataset = "ADSL")),
                      plot = list(x_label = "", y_label = "Age"),
                      layers = list(list(layer = "point", x = "TRT01A", y = "AGE")))
  code <- paste(tfl_fig_design_code(d), collapse = "
")
  expect_match(code, "labs(x = NULL, y = \"Age\")", fixed = TRUE)
  d$plot$x_label <- NULL
  expect_match(paste(tfl_fig_design_code(d), collapse = "
"), "labs(y = \"Age\")", fixed = TRUE)
})

# a fictional study (DMY-001, Example Pharma): Placebo = 1, Drug B = 2,
# Drug A = 3, so the arms' alphabetical order is not their TRT01PN order
lv_adtte <- function() {
  arms <- c("Drug A", "Placebo", "Drug B")
  n <- c(3, 1, 2)
  i <- rep(1:3, each = 8)
  data.frame(USUBJID = sprintf("DMY-001-%02d", seq_along(i)),
             TRT01P = arms[i], TRT01PN = n[i], FASFL = "Y",
             PARAMCD = "OS", AVAL = 10 * (seq_along(i) %% 8 + 1) + i,
             AVALU = "DAYS", CNSR = rep(c(0, 1), 12), stringsAsFactors = FALSE)
}

lv_fig_data <- function(code, adtte = lv_adtte(), ...) {
  code <- as.character(code)
  code <- code[seq_len(grep("^# ---- plot", code)[1L] - 1L)]
  env <- new.env(parent = .fig_pkg_env(c("dplyr", "ggsurvfit")))
  assign("adtte", adtte, envir = env)
  # (the figure setup's days: the data part uses them)
  env$days_per_week <- 7
  env$days_per_month <- 30.4375
  env$days_per_year <- 365.25
  for (n in names(list(...))) assign(n, list(...)[[n]], envir = env)
  eval(parse(text = tfl_helpers_code()), env)
  eval(parse(text = .fig_strip_library(code)), env)
  env
}

test_that("a drawn design's arms: order_levels() on its read and its ADSL join, with or without the setup", {
  # (TRT01A by TRT01AN, no code list: the tables' rule, PRINCIPLES 11-28)
  adsl <- data.frame(USUBJID = sprintf("S%02d", 1:6),
                     TRT01A = rep(c("Placebo", "Drug B", "Drug A"), 2),
                     TRT01AN = rep(c(1, 2, 3), 2), AGE = 30:35, WEIGHTBL = 60:65,
                     stringsAsFactors = FALSE)
  d <- tfl_fig_design(
    data = list(list(step = "read", dataset = "ADSL")),
    layers = list(list(layer = "point", x = "AGE", y = "WEIGHTBL", colour = "TRT01A")))
  for (setup in c(FALSE, TRUE)) {
    code <- paste(tfl_fig_design_code(d, "F-1", setup = setup, save = FALSE), collapse = "\n")
    expect_match(code, "adsl |>\n  order_levels()", fixed = TRUE)
  }
  # a join of ADSL's arms: the same step, written as before
  d2 <- tfl_fig_design(
    data = list(list(step = "read", dataset = "ADTTE"),
                list(step = "join", dataset = "ADSL", by = "USUBJID", vars = "TRT01A")),
    layers = list(list(layer = "point", x = "AVAL", y = "CNSR", colour = "TRT01A")))
  code2 <- paste(tfl_fig_design_code(d2, "F-2", save = FALSE), collapse = "\n")
  expect_match(code2, "adsl |> order_levels() |> select(USUBJID, TRT01A)", fixed = TRUE)
  # run: the arms in their TRT01AN order
  skip_if_not_installed("ggplot2")
  env <- new.env(parent = .fig_pkg_env(c("dplyr", "ggplot2")))
  env$adsl <- adsl
  eval(parse(text = tfl_helpers_code()), env)
  eval(parse(text = .fig_strip_library(as.character(tfl_fig_design_code(d, "F-1", save = FALSE)))),
       env)
  expect_identical(levels(env$adsl_sub$TRT01A), c("Placebo", "Drug B", "Drug A"))
  expect_s3_class(env$fig, "ggplot")
  # a script of its own (setup = FALSE) runs with no study helpers given:
  # it carries its order_levels()
  env2 <- new.env(parent = .fig_pkg_env(c("dplyr", "ggplot2")))
  env2$adsl <- adsl
  eval(parse(text = .fig_strip_library(as.character(
    tfl_fig_design_code(d, "F-1", setup = FALSE, save = FALSE)))), env2)
  expect_true(exists("order_levels", envir = env2, inherits = FALSE))
  expect_identical(levels(env2$adsl_sub$TRT01A), c("Placebo", "Drug B", "Drug A"))
})

test_that("a figure that joins ADSL orders a records data's arm by ADSL's", {
  skip_if_not_installed("ggsurvfit")
  adtte <- lv_adtte()
  adtte$TRT01PN <- NULL
  adsl <- adtte[!duplicated(adtte$USUBJID), c("USUBJID", "TRT01P")]
  adsl$TRT01PN <- c(Placebo = 1, `Drug B` = 2, `Drug A` = 3)[adsl$TRT01P]
  d <- tfl_fig_design(
    data = list(list(step = "read", dataset = "ADTTE"),
                list(step = "join", dataset = "ADSL", by = "USUBJID", vars = "TRT01PN")),
    plot = list(colour_by = "TRT01P"), layers = list())
  code <- tfl_fig_design_code(d, "F-9", setup = TRUE)
  expect_true(any(grepl("order_levels(from = adsl)", code, fixed = TRUE)))
  env <- lv_fig_data(code, adtte = adtte, adsl = adsl)
  expect_identical(levels(env$adtte_sub$TRT01P), c("Placebo", "Drug B", "Drug A"))
})

test_that("the preview (tfl_content_run) and the program give the figure's arms the same order", {
  skip("designer moves to attic: #1268 B")
  skip_if_not_installed("ggplot2")
  steps <- list(list(step = "read", dataset = "ADTTE"))
  out <- spec_output("figure", "F-9", data = list(source = "code", steps = steps),
                    content = list(tfl_item("point", list(x = "TRT01P", y = "AVAL"))))
  # the program has the step, so does the preview's code
  expect_true(any(grepl("order_levels()", tfl_content_code(out), fixed = TRUE)))
  p <- spec_content_run(out, list(adtte = lv_adtte()))
  expect_identical(levels(p$layers[[1]]$data$TRT01P), c("Placebo", "Drug B", "Drug A"))
  # the same through the program's own text, run with the helpers
  env <- new.env(parent = .fig_pkg_env("ggplot2"))
  env$adtte <- lv_adtte()
  eval(parse(text = tfl_helpers_code()), env)
  eval(parse(text = .fig_strip_library(tfl_content_code(out))), env)
  expect_identical(levels(env$content$layers[[1]]$data$TRT01P), levels(p$layers[[1]]$data$TRT01P))
})

# a design whose filter drops one arm (Drug B): the legend, the strata and the
# colours have the arms present only, in TRT01PN order; the colours are the
# palette's by position among the arms present (as they were before the
# arms were ordered by number)
lv_fig_run <- function(d, ...) {
  code <- as.character(tfl_fig_design_code(d, "F-9", setup = TRUE, save = FALSE))
  env <- new.env(parent = .fig_pkg_env(c("dplyr", "ggplot2", "ggsurvfit", "patchwork")))
  list2env(list(...), env)
  eval(parse(text = tfl_fig_setup_code()), env)
  eval(parse(text = tfl_helpers_code()), env)
  grDevices::pdf(NULL)
  on.exit(grDevices::dev.off())
  suppressWarnings(suppressMessages(eval(parse(text = .fig_strip_library(code)), env)))
  p <- env$fig
  if (inherits(p, "patchwork")) p <- p[[1]]
  b <- suppressWarnings(ggplot2::ggplot_build(p))
  # (the hex colours: the arms'; a reference line is "grey50")
  cols <- unique(stats::na.omit(unlist(lapply(b$data, function(z) z$colour))))
  list(env = env, breaks = as.vector(b$plot$scales$get_scales("colour")$get_breaks()),
       colours = cols[grepl("^#", cols)])
}

lv_with_filter <- function(d, after, expr) {
  i <- which(vapply(d$data, function(s) identical(s$step, after), NA))[1L]
  d$data <- append(d$data, list(list(step = "filter", expr = expr)), after = i)
  d
}

