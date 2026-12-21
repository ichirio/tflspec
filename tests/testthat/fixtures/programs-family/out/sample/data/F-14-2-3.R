# the figure style of the company standards, the figures' packages, and the figure checks
source("programs/tfl/fig_setup.R")

# the ARD of T-14-2-2 (its own file, made by programs/ard/T-14-2-2.R)
ard <- read_ard("T-14-2-2")
# (the definition it was made from: the report records it, #293)
ard_built <- ard_fingerprint("T-14-2-2")

# the figure's key does not hold:
stop("tfl_write_output(): F-14-2-3: a key it does not take:\n  - `plot`: a figure report's `plot:`, `plots:` and `compose:` (a figure designer's settings) is no longer read: write the figure's settings as its content's cards after its first card (`- labs: {...}`, `- theme: {...}`, `- scale_colour_manual: {...}`).\n  a figure report takes `spec_version`, `id`, `kind`, `label`, `template`, `codelists`, `data`, `analysis`, `content`, `tokens`, `page`, `figure`, `ggplot2_version`, `note`, `ai`.")
