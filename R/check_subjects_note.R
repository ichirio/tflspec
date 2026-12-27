# ---- an own figure's records row kept to the subjects (SR0237) ------------------
#
# A records row (`from:` a dataset of records, not the subjects') with no
# `subjects_in`, no `population` and no `code` is kept to the subjects of the
# report's subjects row `adsl_sub`, above it (spec 1-10-3-1 SR0237; every
# way in sets it, .adata_subjects_in_default()).  A figure that names no
# template of its own (only styles), or a table of its own R code, says nothing of it where it is read, so
# tfl_check_spec() says it as a note: which row, whose subjects, and that
# `subjects_in: none` gives every subject.  It goes when the key is written,
# either way.  Not for a table of analyses, a listing, nor a report of a template.

.check_subjects_note_rows <- function(o, id, ro = o) {
  # (a figure of its own, or a table of its own code -- no analyses: its data are read by its R or
  # its cards, not by an analysis; a table of analyses and a listing say it elsewhere)
  own_table <- identical(o[["kind"]], "table") && !length(Filter(is.list, ro[["ard"]][["analyses"]] %||% list()))
  if (!identical(o[["kind"]], "figure") && !own_table) return(.check_rows())
  tn <- tryCatch(.tpl_spec_of(o)$name, error = function(e) NULL)
  if (!is.null(tn) && !all(grepl("^(page|style|standard)_", basename(.tpl_name_parts(tn))))) return(.check_rows())
  rows <- .data_rows(ro)
  if (!length(rows)) return(.check_rows())
  col <- function(k) vapply(rows, function(a) .na_scalar(unlist(a[[k]])), "")
  ad <- data.frame(output_id = id, data_id = col("id"), from = col("from"), population_id = col("population"),
                   code = col("code"), subjects_in = col("subjects_in"), stringsAsFactors = FALSE)
  if (anyNA(ad$data_id)) return(.check_rows())
  # (a resolved report holds its rows once in `data:` and once in its ARD: each row once)
  ad <- ad[!duplicated(ad$data_id), , drop = FALSE]
  made <- .adata_subjects_in_default(ad)
  hit <- which(is.na(ad$subjects_in) & !is.na(made$subjects_in))
  if (!length(hit)) return(.check_rows())
  .check_rows(output_id = id, part = "data", item = paste0("data$", ad$data_id[hit]), level = "note",
              message = sprintf(paste0("data row `%s` (%s) has no `subjects_in`: it is kept to the subjects of `%s` ",
                                       "(the report's analysis set). Write `subjects_in: %s` to say so, or ",
                                       "`subjects_in: none` to give every subject."),
                                ad$data_id[hit], ad$from[hit], made$subjects_in[hit], made$subjects_in[hit]))
}
