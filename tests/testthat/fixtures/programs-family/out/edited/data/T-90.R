# ---- data: your code -------------------------------------------------------
# your code: leaves `data` (or `ard`, normalized below)
data <- head(adsl)

data <- report_data(data, "data")

# ---- content: your code ----------------------------------------------------
# your code: leaves `content`
plan <- table_plan(data, cols = "ARM")

content <- report_content(content)
