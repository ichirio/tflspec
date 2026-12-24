# The same demographics table in three forms: specs -> programs -> RTF
#
#   spec/       the three reports (YAML), one template each
#   programs/   what tflspec writes from each: its analyses (the ARD) and
#               its content (the table's plan)
#   output/     the three RTF files
#
# A fictional study is made in a temporary folder: the package's adsl, a
# copy of the series tflspec_v1 (with its R/ functions), and the three
# reports.  Run it from this folder (a copy of it):
#
#   file.copy(system.file("examples", "dm-three-forms", package = "tflspec"),
#             ".", recursive = TRUE)
#   setwd("dm-three-forms"); source("make.R")
#
# It needs tflspec, cards, dplyr, haven and rtfreporter.  `dm3_to`, when
# set, is the folder programs/ and output/ are written in (the tests'
# fresh run); else this one.

library(tflspec)
# (the programs call rtfreporter's functions bare, as study_setup.R attaches it)
library(rtfreporter)
to <- normalizePath(get0("dm3_to", ifnotfound = "."), winslash = "/", mustWork = TRUE)
ids <- c("T-DM-1", "T-DM-2", "T-DM-3")

# 1. the study: the package's fictional adsl, the series, the reports
d <- file.path(tempfile("dm3"), "study")
dir.create(file.path(d, "adam"), recursive = TRUE)
haven::write_xpt(tflspec::adsl, file.path(d, "adam", "adsl.xpt"))
dir.create(file.path(d, "spec", "outputs"), recursive = TRUE, showWarnings = FALSE)
writeLines(c("spec_version: 3", "study_id: DM3-SAMPLE", "keys: {id: USUBJID}",
             "settings: {output_path: output/tfl, program_dir: programs/tfl}"),
           file.path(d, "study.yml"))
writeLines(c("datasets:", "  - {dataset: ADSL, level: ADaM, path: adam/adsl.xpt}",
             "populations:", "  - id: SAF", "    dataset: ADSL", "    where: !r SAFFL == \"Y\"",
             "    label: Safety Population"),
           file.path(d, "spec", "data.yml"))
writeLines(c("rounding: sas", "tokens: {COMPANY: Sample Pharma, STATUS: DRAFT}"),
           file.path(d, "spec", "options.yml"))
dir.create(file.path(d, "spec", "series"), recursive = TRUE, showWarnings = FALSE)
invisible(file.copy(system.file("series", "tflspec_v1", package = "tflspec"),
          file.path(d, "spec", "series"), recursive = TRUE, overwrite = TRUE))
# (the footer names this program without its folder: these files are shipped)
page <- file.path(d, "spec", "series", "tflspec_v1", "templates", "page_standard.yml")
writeLines(sub("{PROGRAM_FULL}", "{PROGRAM_NAME}", readLines(page), fixed = TRUE), page)
invisible(file.copy(file.path("spec", paste0(ids, ".yml")), file.path(d, "spec", "outputs"), overwrite = TRUE))
st <- tfl_read_study_spec(d)

# 2. the programs: each report's analyses and content as tflspec writes them
dir.create(file.path(to, "programs"), showWarnings = FALSE)
for (id in ids) {
  o <- tfl_resolve_output(tfl_read_output(file.path(d, "spec", "outputs", paste0(id, ".yml"))), st)
  ard <- suppressWarnings(tfl_ard_code(st, output_id = id, save = FALSE, dir = d))
  ard <- ard[grep("^# ---- analyses", ard):length(ard)]
  writeLines(c(sprintf("# %s: %s", id, o$label), "",
               "# ==== the analyses (the ARD) ====", ard, "",
               "# ==== the content (the table's plan) ====", tfl_content_code(o, study = st)),
             file.path(to, "programs", paste0(id, ".R")))
}

# 3. the RTF: each report built (the series' R/ functions loaded, as the
#    study's study_setup.R loads them, with the study's helpers)
dir.create(file.path(to, "output"), showWarnings = FALSE)
eval(parse(text = tfl_helpers_code()), envir = globalenv())  # programs/study_helpers.R
for (f in list.files(file.path(d, "spec", "series", "tflspec_v1", "R"), "[.]R$", full.names = TRUE)) {
  sys.source(f, globalenv())
}
old <- setwd(d)
for (id in ids) {
  o <- tfl_resolve_output(tfl_read_output(file.path("spec", "outputs", paste0(id, ".yml"))), st)
  a <- suppressMessages(tfl_build_ard(st, dir = ".", output_id = id, save = FALSE))
  a <- a[a$output_id %in% id, , drop = FALSE]
  plan <- suppressWarnings(suppressMessages(tfl_content_run(o, a, study = st)))
  doc <- tfl_report(o, content = plan, study = st)
  suppressMessages(rtfreporter::generate_rtfreport(doc, file.path(to, "output", paste0(id, ".rtf")),
                                                   overwrite = TRUE, program = "make.R"))
}
setwd(old)
