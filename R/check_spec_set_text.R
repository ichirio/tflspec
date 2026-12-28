# ============================================================================
#  tfl_check_spec(): the header's text of the analysis set against the data's
# ============================================================================
#
#  Spec 4-2-3-2.  `{OUTPUT_POPULATION}` is made from the label of the set the
#  report's data carry (4-2-3).  A text the report's `tokens:` write for it
#  wins, and nothing rewrites it: when the data's set is changed later, the
#  header goes on saying the old one over other numbers.  So a written text
#  that is not the label is said, both texts in the note; so is one over data
#  of no set.  Not said of a report whose data carry several sets: no text is
#  made for it, its own is the one it needs (4-2-3-1).

# The check's rows of report `o` as written; `ro` is it resolved (its
# template's data rows with its own)
.check_set_text_rows <- function(o, id, study, ro = o) {
  tk <- .page_args(o[["tokens"]])
  if (!"OUTPUT_POPULATION" %in% names(tk)) return(.check_rows())
  text <- .na_scalar(unlist(tk[["OUTPUT_POPULATION"]]))
  if (is.na(text)) text <- ""
  if (length(.rows_sets(.data_rows(ro))) > 1L) return(.check_rows())
  label <- .page_own_tokens(ro, study)$OUTPUT_POPULATION
  if (identical(text, label)) return(.check_rows())
  .check_rows(
    output_id = id, part = "page", item = "tokens$OUTPUT_POPULATION", level = "note",
    message = if (is.null(label)) {
      sprintf(paste0(
        "the header prints \"%s\" ({OUTPUT_POPULATION}, written in the report's `tokens:`) and the report's data ",
        "have no analysis set. Check the text, or give the data its set (`population:`)."), text)
    } else {
      sprintf(paste0(
        "the header prints \"%s\" ({OUTPUT_POPULATION}, written in the report's `tokens:`) and the analysis set of ",
        "the report's data is \"%s\". Check the text, or remove it from `tokens:`: the header then prints the ",
        "label of the data's set."), text, label)
    })
}
