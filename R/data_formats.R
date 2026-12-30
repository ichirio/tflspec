# Dataset file formats: one table, extension -> package, reader, the R code that
# reads it, and how to get the column names without reading the rows.
# Every place that reads a dataset file (tfl_read_adam(), the AI tools, adam_meta,
# the generated code) goes through here, so a format is added once (#1183).

.data_formats <- list(
  sas7bdat = list(pkg = "haven", what = "reading a .sas7bdat file",
                  code = "haven::read_sas(%s)",
                  read = function(p) haven::read_sas(p),
                  cols = function(p) names(haven::read_sas(p, n_max = 0L)),
                  head = function(p) haven::read_sas(p, n_max = 0L),
                  pick = function(p, cols) do.call(haven::read_sas, list(p, col_select = cols))),
  xpt = list(pkg = "haven", what = "reading an .xpt file",
             code = "haven::read_xpt(%s)",
             read = function(p) haven::read_xpt(p),
             cols = function(p) names(haven::read_xpt(p, n_max = 0L)),
             head = function(p) haven::read_xpt(p, n_max = 0L),
             pick = function(p, cols) do.call(haven::read_xpt, list(p, col_select = cols))),
  rds = list(pkg = NULL, what = "reading an .rds file",
             code = "readRDS(%s)",
             read = function(p) readRDS(p),
             cols = function(p) names(readRDS(p))),
  parquet = list(pkg = "arrow", what = "reading a .parquet file",
                 code = "arrow::read_parquet(%s)",
                 read = function(p) as.data.frame(arrow::read_parquet(p)),
                 cols = function(p) arrow::read_parquet(p, as_data_frame = FALSE)$schema$names,
                 pick = function(p, cols) as.data.frame(do.call(arrow::read_parquet, list(p, col_select = cols))),
                 # (the types from the file's footer: no row is read)
                 head = function(p) as.data.frame(arrow::arrow_table(
                   schema = arrow::ParquetFileReader$create(p)$GetSchema()))),
  csv = list(pkg = NULL, what = "reading a .csv file",
             code = "read_csv_data(%s)",
             read = function(p) .csv_data_read(p),
             cols = function(p) names(.csv_read(p, nrows = 1L))),
  # an .rda / .RData file holds one dataset: the object it has
  rda = list(pkg = NULL, what = "reading an .rda file",
             code = "local({ e <- new.env(); load(%s, envir = e); e[[ls(e)[1L]]] })",
             read = function(p) {
               e <- new.env()
               load(p, envir = e)
               e[[ls(e)[1L]]]
             },
             cols = NULL),
  rdata = NULL
)
.data_formats$rdata <- .data_formats$rda

# A CSV dataset as the study helper read_csv_data() reads it: the session and
# the written program read one way.  The helper is the one in
# inst/helpers/study_helpers.R, taken from there (the program carries it).
.csv_data_read <- function(path) {
  env <- new.env(parent = baseenv())
  eval(parse(text = .study_helper_defs()[["read_csv_data"]]), env)
  env$read_csv_data(path)
}

# The order a dataset kept in several forms is read in (adsl.sas7bdat before
# adsl.xpt before adsl.rds ...): the formats a study's data folder may hold.
.data_exts <- c("sas7bdat", "xpt", "rds", "parquet", "csv")

# What tfl_read_adam() takes from a folder
.data_folder_exts <- c("xpt", "sas7bdat", "rds", "rda", "rdata")

.data_format <- function(path) {
  .data_formats[[tolower(tools::file_ext(path))]]
}

# A dataset file as a data frame (NULL package: base R)
.data_read <- function(path) {
  f <- .data_format(path)
  if (is.null(f)) stop("No reader for .", tools::file_ext(path), call. = FALSE)
  if (!is.null(f$pkg)) .ard_need(f$pkg, f$what)
  if (!isTRUE(.data_keep$on)) return(f$read(path))
  # (kept for the check's pass, or for the caller's session: tfl_check_findings(
  # keep_data = TRUE); a file is read again when its size or time changed)
  st <- .data_stamp(path)
  e <- .data_keep$files[[path]]
  if (!is.null(e) && identical(e$stamp, st)) return(e$data)
  d <- f$read(path)
  .data_keep$files[[path]] <- list(stamp = st, data = d)
  d
}

# What the datasets read in a pass are kept in, and for how long
.data_keep <- new.env(parent = emptyenv())
.data_keep$on <- FALSE
.data_keep$files <- list()
.data_stamp <- function(path) {
  i <- file.info(path)
  list(size = i$size, mtime = as.numeric(i$mtime))
}
# What was read of a data file, kept while the file is the same (its size and
# time of change): `key` names what was read, `read(path)` reads it.  A read
# that stops keeps nothing.  At most `.data_file_kept_max` are held, the one
# read longest ago going first.
.data_file_cache <- new.env(parent = emptyenv())
.data_file_cache$kept <- list()
.data_file_kept_max <- 50L
.data_file_kept <- function(path, key, read) {
  stamp <- .data_stamp(path)
  at <- paste(normalizePath(path, mustWork = FALSE), key, sep = "\n")
  e <- .data_file_cache$kept[[at]]
  if (!is.null(e) && identical(e$stamp, stamp)) return(e$value)
  value <- read(path)
  kept <- .data_file_cache$kept
  kept[[at]] <- NULL
  kept[[at]] <- list(stamp = stamp, value = value)
  .data_file_cache$kept <- utils::tail(kept, .data_file_kept_max)
  value
}

# The columns `cols` of a dataset file, those it has; only they are read where
# the format can
.data_read_columns <- function(path, cols) {
  f <- .data_format(path)
  if (is.null(f$pick)) {
    d <- as.data.frame(.data_read(path))
    return(d[intersect(cols, names(d))])
  }
  .ard_need(f$pkg, f$what)
  as.data.frame(f$pick(path, intersect(cols, f$cols(path))))
}

# Start a pass that keeps what it reads; `keep` TRUE leaves it for the next
# call (the caller lets it go with a call that has `keep` FALSE).  Returns a
# function that ends the pass.
.data_keep_open <- function(keep = FALSE) {
  .data_keep$on <- TRUE
  function() {
    if (!isTRUE(keep)) {
      .data_keep$files <- list()
      .data_keep$on <- FALSE
    }
  }
}

# The column names of a dataset file, without its rows where the format allows
# (NULL for a format with no such reader)
.data_cols <- function(path) {
  f <- .data_format(path)
  if (is.null(f) || is.null(f$cols)) return(NULL)
  if (!is.null(f$pkg)) .ard_need(f$pkg, f$what)
  # (a dataset kept in the pass: its names, no second read)
  e <- if (isTRUE(.data_keep$on)) .data_keep$files[[path]]
  if (!is.null(e) && identical(e$stamp, .data_stamp(path))) return(names(e$data))
  f$cols(path)
}

# The names of a dataset file's numeric columns, kept (.data_file_kept()): a
# report is resolved at every edit in an app.  A format with no reader of the
# header alone is read whole, once per change of the file.  A file that does
# not read: none (the program that reads it stops, saying why)
.data_numeric_cols <- function(path) {
  tryCatch(.data_file_kept(path, "numeric columns", function(p) {
    df <- suppressMessages(suppressWarnings(.data_types_read(p)))
    names(df)[vapply(df, is.numeric, NA)]
  }), error = function(e) character())
}

# A dataset with its columns' types: without its rows where the format allows
.data_types_read <- function(path) {
  f <- .data_format(path)
  if (is.null(f$head)) .data_read(path) else f$head(path)
}

# The R code that reads a dataset file, with `path_code` (already quoted) in it
.data_code <- function(path, path_code) {
  f <- .data_format(path)
  if (is.null(f)) stop("No reader for .", tools::file_ext(path), call. = FALSE)
  sprintf(f$code, path_code)
}

# A pattern for list.files(): the files of these extensions
.data_pattern <- function(exts) {
  sprintf("[.](%s)$", paste(exts, collapse = "|"))
}
