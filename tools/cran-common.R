# Shared by cran-exports.R and cran-build.R.
# the text of a file that runs on CRAN
cran_text <- function(file) {
  exprs <- parse(file, keep.source = TRUE)
  src <- vapply(attr(exprs, "srcref"), function(s) paste(as.character(s), collapse = "\n"), "")
  # helpers of the file that skip on CRAN (ep_skip <- function() { skip_on_cran() ... })
  skipper <- character()
  for (i in seq_along(exprs)) {
    e <- exprs[[i]]
    if (is.call(e) && identical(e[[1L]], as.name("<-")) && is.name(e[[2L]]) &&
        grepl("skip_on_cran", src[i], fixed = TRUE)) skipper <- c(skipper, as.character(e[[2L]]))
  }
  is_test <- vapply(exprs, function(e) is.call(e) && identical(e[[1L]], as.name("test_that")), NA)
  skips <- vapply(src, function(s) grepl("skip_on_cran", s, fixed = TRUE) ||
                    any(vapply(skipper, function(k) grepl(paste0("\\b", k, "\\("), s), NA)), NA)
  # a file whose own top-level code skips (skip_on_cran() outside a test) runs nothing
  if (any(!is_test & skips & !vapply(exprs, function(e) is.call(e) && identical(e[[1L]], as.name("<-")), NA))) return("")
  paste(src[!(is_test & skips)], collapse = "\n")
}
