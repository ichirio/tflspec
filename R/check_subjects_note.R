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
