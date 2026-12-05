source("dev/eval-1097/build.R")
d <- ev_study("~/scratch/e1097/st2")
S <- file.path(d, "spec", "series", "tflspec_v1")
ka <- c("by: TRT01P", "population: ITT", "x_breaks: [0, 6, 12, 18, 24]")
rep2 <- function(id, tpl, kind, args = character(), more = character()) {
  ev_report(d, id, tpl, kind = kind, args = args)
  if (length(more)) cat(more, file = file.path(d, "spec", "outputs", paste0(id, ".yml")), sep = "\n", append = TRUE)
}
# DM base, format change (a param), Q1/Q3 (the template: a statistic and a cell row)
for (f in 1:2) {
  t <- c("dm_cards", "dm_fn")[f]
  rep2(paste0("T-DM", f), t, "table")
  rep2(paste0("T-FMT", f), t, "table", c("formats: {mean: 2, sd: 2}"))
  rep2(paste0("T-Q", f), paste0(t, "_q"), "table")
  rep2(paste0("T-APP", f), t, "table", more = c("content:", "  - plan_blanks: {where: none}"))
  rep2(paste0("F-KM", f), c("km_1", "km_fn")[f], "figure", ka)
  rep2(paste0("F-RT", f), c("km_1", "km_fn")[f], "figure", c(ka, "risktable: false"))
  rep2(paste0("F-LEG", f), c("km_1", "km_fn")[f], "figure", c(ka, "legend_position: top"))
  rep2(paste0("F-MED", f), c("km_1", "km_fn")[f], "figure", c(ka, "median_line: true"))
  rep2(paste0("F-APP", f), c("km_1", "km_fn")[f], "figure", ka, more = c("content:", "  - labs: {caption: \"Fictional data.\"}"))
}
# the Q1/Q3 change, as each form makes it in its template (copies of the study's)
writeLines(c(readLines(file.path(S, "templates", "dm_cards.yml")),
  "  cells:", "    default:", "      \"n\": \"{N}\"", "      Mean (SD): \"{mean} ({sd})\"", "      Median: \"{median}\"",
  "      Q1, Q3: \"{p25}, {p75}\"", "      Min, Max: \"{min}, {max}\"",
  "analysis:", "  - id: CONT", "    statistics: [N, mean, sd, median, p25, p75, min, max]"),
  file.path(S, "templates", "dm_cards_q.yml"))
q <- readLines(file.path(S, "templates", "dm_fn.yml"))
q <- sub("^name: dm_fn$", "name: dm_fn_q", q)
i <- grep("^      Median: \"\\{median\\}\"$", q); q <- append(q, "      Q1, Q3: \"{p25}, {p75}\"", i)
i <- grep("^    missing_text: ", q); q <- append(q, "    continuous_stats: [N, mean, sd, median, p25, p75, min, max]", i)
writeLines(q, file.path(S, "templates", "dm_fn_q.yml"))
sub("^name: dm_cards$", "name: dm_cards_q", readLines(file.path(S, "templates", "dm_cards_q.yml"))) |>
  writeLines(file.path(S, "templates", "dm_cards_q.yml"))
ids <- sub("[.]yml$", "", list.files(file.path(d, "spec", "outputs"), "^[TF]-.*[12][.]yml$"))
res <- ev_build(d, ids)
out <- file.path(d, "rtf")
for (b in unique(sub("[12]$", "", ids))) {
  r <- c(res[[paste0(b, 1)]], res[[paste0(b, 2)]])
  same <- if (any(startsWith(r, "ERROR"))) paste(r, collapse = " | ") else {
    a <- readBin(r[1], "raw", file.size(r[1])); z <- readBin(r[2], "raw", file.size(r[2]))
    if (identical(a, z)) "RTF identical" else "RTF differs"
  }
  png <- file.path(out, paste0(b, 1:2, ".png"))
  if (all(file.exists(png))) same <- paste(same, if (identical(unname(tools::md5sum(png[1])), unname(tools::md5sum(png[2])))) "PNG identical" else "PNG differs")
  cat(sprintf("%-6s %s\n", b, same))
}
