# A table definition's sheets in a workbook, as the study's old definition
# folders hold them (spec/table_spec.xlsx): what tfl_read_table_spec() and
# tfl_convert_sheets_to_yaml() read.  (tflspec writes no such workbook: the
# definition workbooks of spec 10-3 are gone.)
book_write <- function(spec, path) {
  sh <- Filter(function(d) is.data.frame(d) && ncol(d) > 0L, unclass(tfl_table_spec(spec)))
  wb <- openxlsx::createWorkbook()
  for (s in names(sh)) {
    openxlsx::addWorksheet(wb, s)
    openxlsx::writeData(wb, s, sh[[s]], keepNA = FALSE)
  }
  openxlsx::saveWorkbook(wb, path, overwrite = TRUE)
  invisible(path)
}
