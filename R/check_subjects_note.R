# ---- a row kept to the subjects, said once (SR0237) ----------------------------
#
# A records row (`from:` a dataset of records, not the subjects') with no
# `subjects_in`, no `population` and no `code` is kept to the subjects of the
# report's subjects row `adsl_sub`, above it (spec 1-10-3-1 SR0237; every
# way in sets it, .adata_subjects_in_default()).  Nothing where the report
# is read says so: tfl_check_spec() says it as a note, by the ROW and not by
# the kind of report -- a row the person wrote (the report file's own, also
# beside a template's rows; the template's own rows are left out): which row,
# whose subjects, and that `subjects_in: none` gives every subject.  It goes
# when the key is written, either way.

.check_subjects_note_rows <- function(o, id, ro = o) {
  rows <- .data_rows(ro)
  if (!length(rows)) return(.check_rows())
  mine <- vapply(.data_rows(o), function(a) .na_scalar(unlist(a[["id"]])), "")
  col <- function(k) vapply(rows, function(a) .na_scalar(unlist(a[[k]])), "")
  ad <- data.frame(output_id = id, data_id = col("id"), from = col("from"), population_id = col("population"),
                   code = col("code"), subjects_in = col("subjects_in"), stringsAsFactors = FALSE)
  if (anyNA(ad$data_id)) return(.check_rows())
  # (a resolved report holds its rows once in `data:` and once in its ARD: each row once)
  ad <- ad[!duplicated(ad$data_id), , drop = FALSE]
  made <- .adata_subjects_in_default(ad)
  hit <- which(is.na(ad$subjects_in) & !is.na(made$subjects_in) & ad$data_id %in% mine)
  if (!length(hit)) return(.check_rows())
  .check_rows(output_id = id, part = "data", item = paste0("data$", ad$data_id[hit]), level = "note",
              message = sprintf(paste0("data row `%s` (%s) has no `subjects_in`: it is kept to the subjects of `%s` ",
                                       "(the report's analysis set). Write `subjects_in: %s` to say so, or ",
                                       "`subjects_in: none` to give every subject."),
                                ad$data_id[hit], ad$from[hit], made$subjects_in[hit], made$subjects_in[hit]))
}

# ---- a row that reads every subject (SR1556, spec 1-10-3-1-1) -------------------
#
# The report's set stands on a subjects row that is not named `adsl_sub`
# (say `adsl_saf`), and a records row of another dataset, written by the
# person, has none of `subjects_in`, `population`, `code` and is not made from
# a row above: SR0237 keeps only to the row named `adsl_sub`, so that row
# reads every subject.  A warning, by the ROW (the template's own rows are
# left out), the same for a table, a figure, a listing and code alike.

.check_reads_all_rows <- function(o, id, ro = o) {
  rows <- .data_rows(ro)
  if (!length(rows)) return(.check_rows())
  mine <- vapply(.data_rows(o), function(a) .na_scalar(unlist(a[["id"]])), "")
  col <- function(k) vapply(rows, function(a) .na_scalar(unlist(a[[k]])), "")
  ad <- data.frame(data_id = col("id"), from = col("from"), population_id = col("population"),
                   code = col("code"), subjects_in = col("subjects_in"), stringsAsFactors = FALSE)
  if (anyNA(ad$data_id)) return(.check_rows())
  ad <- ad[!duplicated(ad$data_id), , drop = FALSE]
  blank <- function(v) is.na(v) | !nzchar(trimws(v))
  subj <- toupper(ad$from) %in% .subject_data() | !blank(ad$population_id)
  hit <- integer()
  for (i in which(blank(ad$subjects_in) & blank(ad$population_id) & blank(ad$code) & !subj &
                  ad$data_id %in% mine)) {
    above <- ad$data_id[seq_len(i - 1L)]
    # (made from another data row, wherever that one is written: R/ard_adata.R)
    if ("adsl_sub" %in% above || ad$from[i] %in% ad$data_id) next
    srows <- above[subj[seq_len(i - 1L)] & !above %in% "adsl_sub"]
    if (length(srows)) hit <- c(hit, i)
  }
  if (!length(hit)) return(.check_rows())
  sets <- vapply(hit, function(i) {
    above <- ad$data_id[seq_len(i - 1L)]
    paste(above[subj[seq_len(i - 1L)]], collapse = ", ")
  }, "")
  .check_rows(output_id = id, part = "data", item = paste0("data$", ad$data_id[hit]), level = "warning",
              message = sprintf(paste0("data row `%s` (%s) reads every subject of the dataset: it has no `subjects_in`, ",
                                       "and only a subjects row named `adsl_sub` is kept to by default; the report's set ",
                                       "stands on `%s`. Write `subjects_in: %s` to keep to the set, or ",
                                       "`subjects_in: none` if every subject is meant."),
                                ad$data_id[hit], ad$from[hit], sets, sub(",.*$", "", sets)))
}
