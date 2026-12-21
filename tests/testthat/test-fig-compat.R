# ggplot2 3.5 / 4.0 (issue #37): the compat table, the target version, the
# code written for it, the check's errors and the advice's fixes.

# ---- the table checks itself against the installed ggplot2 ------------------

# the names a ggplot2 function takes: its formals, theme()'s elements, a
# layer's aesthetics and parameters
gg_accepts <- function(fn) {
  f <- getExportedValue("ggplot2", fn)
  out <- names(formals(f))
  if (fn == "theme") out <- c(out, names(ggplot2::get_element_tree()))
  if (grepl("^(geom|stat)_", fn)) {
    l <- tryCatch(f(), error = function(e) NULL)
    if (inherits(l, "Layer")) {
      out <- c(out, l$geom$aesthetics(), l$geom$parameters(TRUE), l$stat$parameters(TRUE))
    }
  }
  unique(out)
}

# ---- the target -------------------------------------------------------------

# ---- the code ---------------------------------------------------------------

label_layer <- list(layer = "call", fn = "geom_label", data = "df",
                    aes = list(x = "AVAL", y = 0.5, label = "USUBJID"),
                    args = list(label.size = 0.3))

# ---- the check: errors only -------------------------------------------------

# ---- the advice: deprecations, with a fix -----------------------------------

test_that("the script written for the installed ggplot2 runs without dropped arguments", {
  adam <- tfl_example_adam()
  d <- tfl_fig_design(
    data = list(list(step = "read", dataset = "ADSL")),
    layers = list(
      list(layer = "call", fn = "ggplot", base = TRUE, data = "df",
           aes = list(x = "TRTDURD", y = "TRTDURD", label = "SEX")),
      # 4.0's name: written as label.size for 3.5
      list(layer = "call", fn = "geom_label", args = list(linewidth = 0.2))))
  code <- tfl_fig_design_code(d, "t")
  e <- new.env()
  for (n in names(adam)) assign(tolower(n), adam[[n]], envir = e)
  dir <- withr::local_tempdir()
  withr::local_dir(dir)
  pdf(NULL)
  on.exit(dev.off(), add = TRUE)
  warns <- character()
  withCallingHandlers(
    suppressMessages(eval(parse(text = code), envir = e)),
    warning = function(w) {
      warns <<- c(warns, conditionMessage(w))
      invokeRestart("muffleWarning")
    })
  expect_false(any(grepl("Ignoring unknown parameters", warns)))
  expect_true(file.exists(e$fig_path))
})

test_that(".fig_gg_floor is the ggplot2 minimum of DESCRIPTION", {
  imp <- utils::packageDescription("tflspec", fields = "Imports")
  m <- regmatches(imp, regexpr("ggplot2 [(]>= *[0-9.]+[)]", imp))
  expect_length(m, 1L)
  expect_equal(gsub("[^0-9.]|^[.]+", "", sub("ggplot2 [(]>=", "", m)), tflspec:::.fig_gg_floor)
})
