# Several `by` variables in every table template (SR0918, SR1319): the report
# builds, and its heading has each group of the first variable with its own N.
# Fictional data only (the package's adsl, adae, adlb).

test_that("SR0918 SR1319: every table template takes two by variables, the first's groups in the heading", {
  skip_on_cran()
  skip_if_not_installed("rtfreporter")
  skip_if_not_installed("haven")
  skip_if_not_installed("cardx")
  d <- as_study(withr::local_tempdir())
  # (the study's helpers and the sample functions, as study_setup.R loads them)
  before <- ls(globalenv(), all.names = TRUE)
  withr::defer(rm(list = setdiff(ls(globalenv(), all.names = TRUE), before), envir = globalenv()))
  .study_setup_eval(globalenv())
  for (f in list.files(file.path(d, "spec", "series", "tflspec_v1", "R"), "[.]R$", full.names = TRUE)) {
    sys.source(f, globalenv())
  }
  # (one record a subject and cell, as a real report picks them)
  more <- list(t_pk_conc = "  where: !r PARAMCD == \"ALT\" & AVISIT %in% c(\"BASELINE\", \"CYCLE 2 DAY 1\")",
               t_listing_summary = "  where: !r AVISIT == \"BASELINE\"",
               t_by_visit = "  where: !r AVISIT == \"CYCLE 2 DAY 1\"",
               t_shift = "  where: !r PARAMCD == \"ALT\" & AVISIT == \"WORST POST-BASELINE\"",
               sample_shift_fn = "  where: !r PARAMCD %in% c(\"ALT\", \"HGB\") & AVISIT == \"WORST POST-BASELINE\"")
  # (sample_dm_fn: its function makes the plan, under style_table's header; #1326)
  tabs <- Filter(function(nm) {
    a <- tfl_arg_defs(template = paste0("tflspec_v1/", nm))
    "kind: table" %in% ep_reports[[nm]] && identical(a$type[a$name == "by"], "list<column>")
  }, setdiff(names(ep_reports), "sample_dm_fn"))
  expect_true(all(c("t_summary", "t_hierarchy", "t_event", "t_by_visit", "t_shift") %in% tabs))
  found <- character()
  for (nm in tabs) {
    x <- grep("^  (by|where):", ep_reports[[nm]], value = TRUE, invert = TRUE)
    # (REGION1: no template reads it itself)
    x <- append(x, c("  by: [TRT01A, REGION1]", more[[nm]]), grep("^  name:", x))
    id <- paste0("B-", nm)
    writeLines(c(paste0("id: ", id), paste0("label: ", nm), x), file.path(d, "spec", "outputs", paste0(id, ".yml")))
    said <- character()
    r <- tryCatch(withCallingHandlers(suppressMessages(tfl_run_output(id, dir = d)), warning = function(w) {
      said <<- c(said, conditionMessage(w))
      invokeRestart("muffleWarning")
    }), error = function(e) e)
    if (inherits(r, "error")) {
      found <- c(found, paste0(nm, ": ", conditionMessage(r)))
      next
    }
    f <- list.files(d, paste0("^", id, "[.]rtf$"), recursive = TRUE, full.names = TRUE)
    txt <- paste(readLines(f[[1L]], warn = FALSE), collapse = "\n")
    ok <- vapply(c("Drug X", "Control"), grepl, NA, x = txt, fixed = TRUE)
    if (!all(ok)) found <- c(found, paste0(nm, ": no heading ", paste(names(ok)[!ok], collapse = ", ")))
    if (grepl("N=NA", txt, fixed = TRUE)) found <- c(found, paste0(nm, ": N=NA"))
    found <- c(found, sprintf("%s: %s", nm, grep("could not be read", said, value = TRUE)))
  }
  expect_identical(found, character())
})
