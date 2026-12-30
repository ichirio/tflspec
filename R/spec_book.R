# ============================================================================
#  Spec workbooks: the sheets of each kind of spec
# ============================================================================
#
#  An old definition workbook (read by tfl_read_table_spec() and the
#  conversion to YAML) may hold the sheets of several kinds of spec: each
#  reader takes its own sheets and passes over the others' sheets and the
#  others' `study` keys.  What a column means: tfl_spec_columns().
# ============================================================================

# The sheets of each kind of spec, in their order.
.spec_kind_sheets <- function() {
  s <- names(.ard_spec_schema())
  list(ard     = setdiff(names(.ard_spec_sheets), "study"),
       table   = s[seq_len(which(s == "col_header"))],
       report  = s[seq(which(s == "report"), length(s))],
       listing = names(.listing_sheets))
}

# The `study` keys each kind reads.
.spec_kind_keys <- list(ard = c("id", "source"),
                        table = "rounding",
                        report = c("output_path", "program_dir"),
                        listing = character())

#' What each column of a spec workbook means
#'
#' The help the spec workbooks carry as comments on their header cells, as
#' one table: every column of every sheet -- ARD, table, report and listing
#' -- with the form of its value, its unit and what a blank cell means, and
#' an example.  A row with no `column` describes the sheet; rows whose
#' `sheet` is in parentheses are about the whole workbook (`output_id`,
#' `note`, the tokens).
#'
#' @param sheet Sheet names to keep the rows of, or `NULL` for every row.
#'   A row naming several sheets (`"titles / footnotes"`) is kept for each.
#' @return A data frame of text columns: `sheet`, `column` (`NA` on a sheet's
#'   own row), `description`, `example` (`NA` when there is none).  A name in
#'   `sheet` that is no sheet gives no rows, without an error.
#' @examples
#' head(tfl_spec_columns("tables"))
#' tfl_spec_columns("analyses")
#' @export
tfl_spec_columns <- function(sheet = NULL) {
  # the sheets' columns of the schema file (inst/spec/schema.yml, `.sheets`):
  # a sheet's own row first, then its columns, in their order
  rows <- list()
  row <- function(sh, column, e) {
    data.frame(sheet = sh, column = column, description = e$description %||% NA_character_,
               example = e$example %||% NA_character_, stringsAsFactors = FALSE)
  }
  for (sh in .schema_sheets()) {
    if (!is.null(sh$description)) rows[[length(rows) + 1L]] <- row(sh$sheet, NA_character_, sh)
    for (cl in sh$columns) rows[[length(rows) + 1L]] <- row(sh$sheet, cl$column, cl)
  }
  d <- do.call(rbind, rows)
  rownames(d) <- NULL
  if (is.null(sheet)) return(d)
  keep <- vapply(strsplit(d$sheet, " / ", fixed = TRUE),
                 function(s) any(trimws(s) %in% sheet), NA)
  d <- d[keep, , drop = FALSE]
  rownames(d) <- NULL
  d
}
