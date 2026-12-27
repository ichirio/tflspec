# the data part tfl_fig_content_from_r() writes: its data row's code, a line
# an element (#1268: a row of `code:`, not a code step)
fig_rows_code <- function(x) if (length(x$data)) strsplit(as.character(x$data[[1L]]$code), "\n", fixed = TRUE)[[1L]]
