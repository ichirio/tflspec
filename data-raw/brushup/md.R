# The coverage tables of iter00, as Markdown (for the iteration record).
a <- readRDS("data-raw/brushup/ard_coverage.rds")
esc <- function(x) gsub("|", "\\|", gsub("\n", " ", x), fixed = TRUE)
cat("| id | 分類 | 関数 | 書き方 | 一致 | 値の数 | メモ |\n|---|---|---|---|---|---|---|\n")
for (i in seq_len(nrow(a))) {
  cat(sprintf("| %s | %s | `%s` | %s | %s | %s | %s |\n", a$id[i], a$group[i],
              a$fun[i], a$status[i], if (isTRUE(a$same[i])) "OK" else "NG",
              a$n[i], esc(a$note[i])))
}
