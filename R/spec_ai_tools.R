# General tools that tflspec's own code uses (a message on one line, reading
# an ADaM dataset, the ADaM files of a folder, the functions a listing's
# content may call, report numbers, writing a text file).  They stay in
# tflspec when the AI kit moves to tflplanner (they were in the R/ai_*.R
# files).

# The ADaM files of a folder, one a dataset: of a dataset in several forms
# (adsl.sas7bdat and adsl.xpt, adsl.xpt and adsl.rds), the one read is the
# first of .sas7bdat, .xpt, .rds, .parquet (#523)
.ai_adam_exts <- c("sas7bdat", "xpt", "rds", "parquet")
.ai_adam_files <- function(dir, full = FALSE) {
  files <- list.files(dir, pattern = "[.](xpt|sas7bdat|rds|parquet)$", ignore.case = TRUE,
                      full.names = full)
  if (!length(files)) return(files)
  nm <- toupper(tools::file_path_sans_ext(basename(files)))
  rank <- match(tolower(tools::file_ext(files)), .ai_adam_exts)
  o <- order(nm, rank)
  files <- files[o][!duplicated(nm[o])]
  files[order(toupper(tools::file_path_sans_ext(basename(files))))]
}

# A data frame's factors as character (as an XPT file holds them).
.ai_chr <- function(d) {
  lab <- lapply(d, attr, "label", exact = TRUE)
  d[] <- lapply(d, function(v) if (is.factor(v)) as.character(v) else v)
  for (n in names(d)) attr(d[[n]], "label") <- lab[[n]]
  d
}

# A dataset file as a data frame: .xpt / .sas7bdat (haven), .rds, .parquet (arrow).
# A figure's dataset as its program reads it: study$adam's, the blanks as
# NA (blank_as_na(), the study helper: a character column's "" and a
# factor's "" level), then the levels of the code lists the study's
# adam_meta maps to `dataset`'s variables (adam_levels: define_xml | define_spec)
.ai_read_adam <- function(path, dataset = NULL, study = NULL) {
  d <- .ai_read_dataset(path)
  for (v in names(d)) {
    x <- d[[v]]
    if (is.character(x)) {
      x[!is.na(x) & x == ""] <- NA
    } else if (is.factor(x) && any(levels(x) == "")) {
      x <- factor(as.character(x), levels = setdiff(levels(x), ""), ordered = is.ordered(x))
    } else {
      next
    }
    d[[v]] <- x
  }
  .adam_meta_levels(d, dataset, study)
}

.ai_read_dataset <- function(path) {
  ext <- tolower(tools::file_ext(path))
  if (ext == "rds") return(readRDS(path))
  if (ext == "parquet") {
    .ard_need("arrow", "reading a .parquet file")
    return(as.data.frame(arrow::read_parquet(path)))
  }
  if (!requireNamespace("haven", quietly = TRUE)) {
    .ard_stop(sprintf("reading %s needs the haven package.", basename(path)))
  }
  d <- if (ext == "xpt") haven::read_xpt(path) else haven::read_sas(path)
  as.data.frame(d)
}

# The functions a listing's content may call
.ai_listing_functions <- c("plan_listing", "plan_paginate_rows", "plan_blanks")

.ai_one_line <- function(x) trimws(gsub("\\s+", " ", x))

# A report number inside a text: an optional kind (Table, Figure, Listing,
# T, F, L, or the Japanese words), then two numbers or more.
.ai_id_regex <- paste0(
  "(?i)(?<![A-Za-z0-9])(?:(table|figure|listing|tab|fig|lst|t|f|l|",
  "\u8868|\u56f3|\u4e00\u89a7)[ ._-]?)?",
  # (a part's letter: as written, t15.1.5.1a, t15.1.5.1.a, -a or _a; one
  # letter, no word after it)
  "([0-9]{1,3}(?:[._-][0-9]{1,3}){1,5}(?:[._-]?[a-z](?![a-z]))?)(?![0-9])")

# Full-width letters, digits and punctuation (\uff01-\uff5e, as Japanese
# workbooks may write a number: \uff14.1.1) as their ASCII ones; the
# ideographic space as a space.
.ai_half_width <- function(x) {
  if (!length(x) || !any(grepl("[\uff01-\uff5e\u3000]", x, perl = TRUE))) return(x)
  vapply(x, function(z) {
    if (is.na(z)) return(z)
    u <- utf8ToInt(z)
    w <- u >= 0xff01L & u <= 0xff5eL
    u[w] <- u[w] - 0xfee0L
    u[u == 0x3000L] <- 32L
    intToUtf8(u)
  }, "", USE.NAMES = FALSE)
}

# A report number's key: the kind's letter (T, F, L; none when not said),
# then its numbers joined with dots.
.ai_id_key <- function(x) {
  x <- trimws(.ai_half_width(x))
  out <- rep(NA_character_, length(x))
  ok <- grepl(.ai_id_regex, x, perl = TRUE)
  num <- vapply(x, function(z) {
    if (!grepl(.ai_id_regex, z, perl = TRUE)) return(NA_character_)
    n <- sub(paste0("(?s)^.*?", .ai_id_regex, ".*$"), "\\2", z, perl = TRUE)
    # (a part's letter after a separator is the letter written straight on:
    # 15.1.5.1.a, 15.1.5.1-a and 15.1.5.1a are one key, 15.1.5.1A)
    sub("[.]([A-Z])$", "\\1", toupper(gsub("[._-]", ".", n)))
  }, "", USE.NAMES = FALSE)
  tp <- .ai_id_type(x)
  letter <- c(table = "T", figure = "F", listing = "L")[tp]
  out[ok] <- paste0(ifelse(is.na(letter[ok]), "", letter[ok]), num[ok])
  out
}

.ai_id_type <- function(x) {
  k <- tolower(vapply(x, function(z) {
    if (!grepl(.ai_id_regex, z, perl = TRUE)) return("")
    sub(paste0("(?s)^.*?", .ai_id_regex, ".*$"), "\\1", z, perl = TRUE)
  }, "", USE.NAMES = FALSE))
  out <- rep(NA_character_, length(k))
  out[k %in% c("table", "tab", "t", "\u8868")] <- "table"
  out[k %in% c("figure", "fig", "f", "\u56f3")] <- "figure"
  out[k %in% c("listing", "lst", "l", "\u4e00\u89a7")] <- "listing"
  out
}

# Text (one string, or lines) to a file as UTF-8 bytes whatever the
# session's locale (a Japanese Windows R in CP932 too), "\n" line ends.
.ai_write_text <- function(text, file) {
  text <- paste(enc2utf8(as.character(text)), collapse = "\n")
  # a file the agent reads: its paths from ai/, the agent's folder (#528)
  if (.ai_for_agent(file)) text <- .ai_paths_from_ai(text)
  # its folder made if need be (file = "ai/toc_shell.md" in a new study)
  dir.create(dirname(file), recursive = TRUE, showWarnings = FALSE)
  con <- file(file, open = "wb")
  on.exit(close(con), add = TRUE)
  writeBin(charToRaw(enc2utf8(paste0(text, "\n"))), con)
  invisible(file)
}
