# ============================================================================
#  Program    : programs/tfl/F-14-2-3.R
#  Output     : F-14-2-3 (figure) -> output/tfl/F-14-2-3.rtf
#  Description: KM curves of the time to first skin disorder (designed)
#  Generated  : <masked>
#  The data and content parts make `content` (the report's cards); the report part is written from spec/.
#  Edit its `content:` in spec/outputs/F-14-2-3.yml, not this code.
# ============================================================================

stopifnot("run it from the study folder" = file.exists("study.yml"))
# this run of the program: the study's setup runs once in it
options(tflplanner.run = basename(tempfile("run")))
# the study's setup: its packages, data, helpers and rounding, the reports' page
source("programs/study_setup.R")
# the ADaM it uses, as the study's setup reads them
adsl <- study$adam$adsl
adtte <- study$adam$adtte
# the figure style of the company standards, the figures' packages, and the figure checks
source("programs/tfl/fig_setup.R")

report_id <- "F-14-2-3"

# the ARD of T-14-2-2 (its own file, made by programs/ard/T-14-2-2.R)
ard <- read_ard("T-14-2-2")
# (the definition it was made from: the report records it)
ard_built <- ard_fingerprint("T-14-2-2")

# the figure's key does not hold:
stop("tfl_write_output(): F-14-2-3: a key it does not take:\n  - `plot`: a figure report's `plot:`, `plots:` and `compose:` (a figure designer's settings) is no longer read: write the figure's settings as its content's cards after its first card (`- labs: {...}`, `- theme: {...}`, `- scale_colour_manual: {...}`).\n  a figure report takes `spec_version`, `id`, `kind`, `label`, `template`, `codelists`, `data`, `analysis`, `content`, `tokens`, `page`, `figure`, `ggplot2_version`, `note`, `ai`.")

# ---- report ----------------------------------------------------------------
stop("tflplanner: the definition of F-14-2-3 does not hold: tfl_write_output(): F-14-2-3: a key it does not take:\n  - `plot`: a figure report's `plot:`, `plots:` and `compose:` (a figure designer's settings) is no longer read: write the figure's settings as its content's cards after its first card (`- labs: {...}`, `- theme: {...}`, `- scale_colour_manual: {...}`).\n  a figure report takes `spec_version`, `id`, `kind`, `label`, `template`, `codelists`, `data`, `analysis`, `content`, `tokens`, `page`, `figure`, `ggplot2_version`, `note`, `ai`.")

# the end of this run
options(tflplanner.run = NULL)
