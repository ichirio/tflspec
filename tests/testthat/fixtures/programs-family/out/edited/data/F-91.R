# the figure style of the company standards, the figures' packages, and the figure checks
source("programs/tfl/fig_setup.R")

# ---- data: your code -------------------------------------------------------
# the report's data: ADSL (data catalog)
adsl <- readRDS("data/adam/adsl.rds")
adsl <- blank_as_na(adsl)

# this figure's ARD (its own file, made by programs/ard/F-91.R)
ard <- read_ard("F-91")
# (the definition it was made from: the report records it, #293)
ard_built <- ard_fingerprint("F-91")

# your code: leaves `df`
df <- adsl

df <- report_data(df, "df")

# ---- content: the figure ---------------------------------------------------
stop("tflplanner: the figure of F-91.R is still to be written.")
