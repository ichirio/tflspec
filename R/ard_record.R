# The record of an ARD: what it was made from, kept beside it (7-4-1 to 7-4-6).
#
# output/ard/report/<id>.rds   the report's ARD
# output/ard/report/<id>.record.tsv   its record (this file)
# output/ard/report/<id>.csv   the status row `collect_ard()` binds (as before)
#
# The record is a long table of `item`, `key`, `value` (tab separated, UTF-8
# without BOM, a tab, a line end or a backslash in a value written as \t, \n
# \r, \\), whose last line says how many lines came before it: a file that
# stops short reads as "no record".  Items are looked at by item and key,
# never by position, so a column a company's workbook gains later changes
# nothing here.

.ard_rec_version <- 1L
.ard_rec_how <- c("run", "trial", "app")
# a data file bigger than this has no md5 in the record (its time decides)
.ard_rec_md5_max <- function() as.numeric(getOption("tflspec.ard_md5_max_mb", 200)) * 1024^2

# ---- the file ---------------------------------------------------------------

.ard_rec_esc <- function(x) {
  x <- as.character(x)
  x[is.na(x)] <- ""
  x <- gsub("\\", "\\\\", x, fixed = TRUE)
  x <- gsub("\t", "\\t", x, fixed = TRUE)
  x <- gsub("\n", "\\n", x, fixed = TRUE)
  gsub("\r", "\\r", x, fixed = TRUE)
}

.ard_rec_unesc <- function(x) {
  vapply(x, function(s) {
    if (!grepl("\\", s, fixed = TRUE)) return(s)
    ch <- strsplit(s, "")[[1L]]
    out <- character()
    i <- 1L
    while (i <= length(ch)) {
      if (ch[i] == "\\" && i < length(ch)) {
        nx <- ch[i + 1L]
        out <- c(out, switch(nx, t = "\t", n = "\n", r = "\r", nx))
        i <- i + 2L
      } else {
        out <- c(out, ch[i])
        i <- i + 1L
      }
    }
    paste(out, collapse = "")
  }, "", USE.NAMES = FALSE)
}

# the record `rec` (item, key, value) into `file`, whole or not at all
.ard_rec_write <- function(rec, file) {
  lines <- c("item\tkey\tvalue",
             paste(.ard_rec_esc(rec$item), .ard_rec_esc(rec$key), .ard_rec_esc(rec$value), sep = "\t"))
  lines <- c(lines, paste0("end\t\t", nrow(rec)))
  tmp <- paste0(file, ".tmp")
  con <- file(tmp, "wb")
  ok <- FALSE
  on.exit({
    if (!ok) {
      try(close(con), silent = TRUE)
      unlink(tmp)
    }
  })
  writeLines(enc2utf8(lines), con, sep = "\n", useBytes = TRUE)
  close(con)
  ok <- TRUE
  if (!file.rename(tmp, file)) {
    unlink(tmp)
    stop("The record ", file, " could not be written.", call. = FALSE)
  }
  invisible(file)
}

# The record in `file` as a data frame, or NULL: none, or one that is not whole
.ard_rec_read <- function(file) {
  if (!file.exists(file)) return(NULL)
  x <- tryCatch(readLines(file, warn = FALSE, encoding = "UTF-8"), error = function(e) NULL)
  if (length(x) < 2L || !identical(x[1L], "item\tkey\tvalue")) return(NULL)
  Encoding(x) <- "UTF-8"
  n <- length(x)
  last <- x[n]
  if (!grepl("^end\t\t[0-9]+$", last) || as.integer(sub("^end\t\t", "", last)) != n - 2L) return(NULL)
  body <- x[2:(n - 1L)]
  p1 <- regexpr("\t", body, fixed = TRUE)
  if (any(p1 < 0L)) return(NULL)
  rest <- substring(body, p1 + 1L)
  p2 <- regexpr("\t", rest, fixed = TRUE)
  if (any(p2 < 0L)) return(NULL)
  data.frame(item = .ard_rec_unesc(substring(body, 1L, p1 - 1L)),
             key = .ard_rec_unesc(substring(rest, 1L, p2 - 1L)),
             value = .ard_rec_unesc(substring(rest, p2 + 1L)),
             stringsAsFactors = FALSE)
}

# ---- what a record holds ----------------------------------------------------

.ard_rec_paths <- function(dir, id) {
  rds <- file.path(dir, tfl_study_layout()[["ard"]], "report", paste0(.file_safe(id), ".rds"))
  list(rds = rds, csv = sub("[.]rds$", ".csv", rds), tsv = sub("[.]rds$", ".record.tsv", rds))
}

# size and whole seconds of a file's time, then its md5 (a copy may keep the
# size and change the time, so the md5 is the last word, not the first)
.ard_rec_stat <- function(f, md5 = TRUE) {
  if (!file.exists(f)) return(NULL)
  info <- file.info(f)
  list(size = as.numeric(info$size), time = floor(as.numeric(info$mtime)),
       md5 = if (md5 && info$size <= .ard_rec_md5_max()) unname(tools::md5sum(f)) else "")
}

.ard_rec_data_value <- function(s) paste(format(s$size, scientific = FALSE), format(s$time, scientific = FALSE), s$md5, sep = "|")

.ard_rec_parse <- function(v) {
  p <- strsplit(paste0(v, "|"), "|", fixed = TRUE)[[1L]]
  list(size = suppressWarnings(as.numeric(p[1L])), time = suppressWarnings(as.numeric(p[2L])),
       md5 = if (length(p) >= 3L) p[3L] else "")
}

# the study's folder as the record names it: a path in it as it is from the
# study folder, with `/`; one outside as it is written
.ard_rec_rel <- function(path, dir) {
  p <- gsub("\\\\", "/", path)
  d <- sub("/+$", "", gsub("\\\\", "/", normalizePath(dir, "/", mustWork = FALSE)))
  pn <- gsub("\\\\", "/", normalizePath(p, "/", mustWork = FALSE))
  if (startsWith(pn, paste0(d, "/"))) substring(pn, nchar(d) + 2L) else sub("^(\\./+)+", "", p)
}

# a path from the study folder, or as it is when it is absolute
.ard_rec_at <- function(dir, p) {
  if (grepl("^([A-Za-z]:|/|~)", p)) p else file.path(dir, p)
}

# The data files the study's catalog (spec/data.yml) names, each as the run
# reads it: a name (the catalog's path, relative to the study, with `/`) and
# where the run finds it -- under the data root run_paths.R says when the
# path is in one of the study's data folders (an official run, a trial), else
# from the study folder.  None when there is no catalog.
.ard_rec_data_files <- function(dir) {
  f <- file.path(dir, tfl_study_layout()[["spec"]], "data.yml")
  if (!file.exists(f)) return(character())
  y <- tryCatch(yaml::read_yaml(f), error = function(e) NULL)
  p <- unlist(lapply(y$datasets, function(z) as.character(z$path %||% NA_character_)))
  p <- unique(p[!is.na(p) & nzchar(p)])
  p <- sub("^(\\./+)+", "", gsub("\\\\", "/", p))
  root <- dir
  rp <- file.path(dir, "run_paths.R")
  if (file.exists(rp)) {
    e <- new.env()
    tryCatch(sys.source(rp, envir = e), error = function(err) NULL)
    r <- get0(".tfl_data_root", envir = e, inherits = FALSE)
    if (is.character(r) && length(r) == 1L && !is.na(r)) root <- r
  }
  lay <- tfl_study_layout()
  dd <- unname(unlist(lay[c("adam", "sdtm", "other")]))
  inside <- vapply(p, function(x) any(startsWith(x, paste0(dd, "/"))), NA)
  at <- ifelse(inside, file.path(root, p), vapply(p, function(x) .ard_rec_at(dir, x), ""))
  stats::setNames(at, p)
}

# the series' R files a run sources (spec/series/<series>/R/*.R), relative
.ard_rec_series_files <- function(dir) {
  root <- file.path(dir, tfl_study_layout()[["spec"]], "series")
  if (!dir.exists(root)) return(character())
  f <- list.files(root, "[.][Rr]$", recursive = TRUE)
  f <- f[grepl("(^|/)R/[^/]+$", f)]
  sort(file.path(tfl_study_layout()[["spec"]], "series", f))
}

# the setup files a record names: key (company, setup, user) to path
.ard_rec_setup_files <- function(sources = NULL) {
  if (length(sources)) return(sources)
  files <- .setup_paths(tfl_study_layout())[c("company_setup", "study_setup", "study_user")]
  stats::setNames(unname(files), c("company", "setup", "user"))
}

.ard_rec_packages <- function() {
  p <- unique(c(as.character(getOption("tflspec.attached")), "tflspec", "rtfreporter",
                intersect(c("cards", "cardx", "dplyr", "tidyr"), loadedNamespaces())))
  p <- sort(p[nzchar(p)])
  p[vapply(p, requireNamespace, NA, quietly = TRUE)]
}

.ard_rec_pkg_version <- function(p) {
  tryCatch(as.character(utils::packageVersion(p)), error = function(e) "")
}

# The study's settings that change the numbers, as its own files say them
# (not what the process that wrote the record had set, which another process
# could not know): `rounding` (spec/options.yml), and for each variable that
# adam_meta gives a code list (`adam_meta <dataset>.<variable> <list>`) the
# list's codes in order; its labels are no part of it (2-3-6)
.ard_rec_settings <- function(dir) {
  f <- file.path(dir, tfl_study_layout()[["spec"]], "options.yml")
  y <- if (file.exists(f)) tryCatch(yaml::read_yaml(f), error = function(e) NULL)
  out <- c(rounding = as.character(y$rounding %||% ""))
  spec <- tryCatch(tfl_read_study_spec(dir), error = function(e) NULL)
  meta <- if (!is.null(spec)) tryCatch(.adam_meta_used(spec), error = function(e) NULL)
  if (!is.null(meta)) {
    ln <- .adam_meta_hash_lines(meta, .study_catalog(spec)$dataset)
    ln <- ln[ln != "adam_meta:"]
    at <- regexpr(": ", ln, fixed = TRUE)
    if (length(ln)) {
      out <- c(out, stats::setNames(substring(ln, at + 2L), paste("adam_meta", substring(ln, 1L, at - 1L))))
    }
  }
  out
}

# the md5 of a text (UTF-8 bytes)
.ard_rec_md5_text <- function(text) {
  f <- tempfile("ard-rec-")
  on.exit(unlink(f))
  writeLines(enc2utf8(text), f, useBytes = TRUE)
  unname(tools::md5sum(f))
}

# the md5 of a setup file as an ARD depends on it (study_helpers.R's setup_md5())
.ard_setup_md5 <- function(file) {
  if (!file.exists(file)) return("")
  b <- readBin(file, "raw", file.size(file))
  from <- grepRaw("\n# ==== common:", b, fixed = TRUE)
  to <- grepRaw("\n# ==== page:", b, fixed = TRUE)
  if (length(from) && length(to) && to > from) {
    tmp <- tempfile(fileext = ".R")
    on.exit(unlink(tmp), add = TRUE)
    writeBin(b[(from + 1L):to], tmp)
    file <- tmp
  }
  unname(tools::md5sum(file))
}

# The md5 of the report's ARD program as it stands: its lines after the
# banner (the first two rules), line ends as \n; "" when there is none.  The
# program is the data code; the banner's date and checksum are not it.
.ard_rec_code_md5 <- function(dir, id) {
  f <- file.path(dir, tfl_study_layout()[["programs_ard"]], .ard_program_name(id))
  if (!file.exists(f)) return("")
  x <- sub("\r$", "", readLines(f, warn = FALSE, encoding = "UTF-8"))
  rules <- grep("^# =+$", x)
  if (length(rules) >= 2L) x <- x[-seq_len(rules[2L])]
  .ard_rec_md5_text(paste(x, collapse = "\n"))
}

# The fingerprint of the report's ARD definition as the study's spec files
# give it now: the one the ARD program tflspec writes for it names (the same
# code, `tfl_ard_code()`, as `tfl_build_ard()` runs); NULL when it cannot be
# worked out
.ard_rec_definition_now <- function(dir, id) {
  tryCatch({
    spec <- tfl_read_study_spec(dir)
    code <- tfl_ard_code(spec, output_id = id, save = TRUE, part = "body", dir = dir)
    m <- regmatches(code, regexpr("definition = \"[0-9a-f]{32}\"", code))
    if (!length(m)) return(NULL)
    first <- sub("^definition = \"([0-9a-f]{32})\"$", "\\1", m[1L])
    # the same definition as a program of the app has it: without the study's
    # rounding row (the setup says it), and without its adam_meta too.  The
    # two are items of the record of their own (.ard_rec_settings()), so a
    # change of either is still seen
    more <- tryCatch({
    st <- .ard_spec_of_study(spec, output_id = id, asked = TRUE)
    one <- function(s) tfl_ard_spec_hash(structure(s, class = "tfl_ard_spec"), id, dir = dir,
                                         codelists = st$codelists)
    a <- unclass(st$spec)
    if (is.data.frame(a$study)) a$study <- a$study[!a$study$key %in% "rounding", , drop = FALSE]
    b <- a
    b$adam_meta <- NULL
    c(one(a), one(b))
    }, error = function(e) character())
    unique(c(first, more))
  }, error = function(e) NULL)
}

.ard_rec_add <- function(x, item, key, value) {
  if (!length(key)) return(x)
  rbind(x, data.frame(item = item, key = key, value = as.character(value), stringsAsFactors = FALSE))
}

# ---- tfl_ard_save() ---------------------------------------------------------

#' Save an ARD with its record
#'
#' One report's ARD (the object `ard`) into its own file,
#' `output/ard/report/<id>.rds`, and beside it what it was made from, its
#' record (`<id>.record.tsv`, read by [tfl_ard_record()], judged by
#' [tfl_ard_check()]), and the status row `<id>.csv` that `collect_ard()`
#' binds.  This is what `save_ard()` in a study's `programs/study_helpers.R`
#' calls.
#'
#' The record holds: the definition's fingerprint ([tfl_ard_spec_hash()]), the
#' md5 of the report's ARD program when the ARD has no definition (its own
#' program: its lines after the banner are the code), the study's setup files' md5s (`sources`), the md5
#' of each R file of the series the setup sources, each data file's size, time
#' and md5 (`data`), the packages and their versions, the study's rounding and the codes adam_meta gives its variables (labels are no part of it),
#' when it was built, its rows, its error, how it was made (`how`) and the
#' ARD file's own size and md5.  A path in the study is kept relative to it,
#' with `/`, so a study copied or moved is the same study.
#'
#' It is written whole or not at all, in this order: the old record goes, the
#' ARD is put in place, the new record is put in place.  A stop between always
#' leaves an ARD with no record, never one with the record of another ARD.
#' When the old record cannot be taken away (a file open elsewhere), nothing
#' is written and the function stops, so the old ARD and its record still
#' belong together.  When the new record cannot be written, the ARD stays
#' without one and a warning says so.
#'
#' A data file bigger than the option `tflspec.ard_md5_max_mb` (default 200)
#' has no md5 in the record: its time decides.
#'
#' @param ard The report's ARD.
#' @param output_id The report's id.
#' @param definition The ARD definition's fingerprint ([tfl_ard_spec_hash()]).
#' @param sources The setup files, a named character (`company`, `setup`,
#'   `user`: their paths from the study folder); default the option
#'   `tflspec.ard_sources`.
#' @param data The data files the ARD reads: a named character, the name the
#'   file's path as the study's catalog says it, the value where the file is
#'   now; default the study's catalog (`spec/data.yml`), each file where the
#'   run reads it (under the data root `run_paths.R` names, as an official run
#'   has it).
#' @param how `"run"` (an official run), `"trial"` (a trial run), `"app"` (the
#'   app); default the environment variable `TFL_ARD_HOW`.  Any other value is
#'   written as `"other"`.
#' @param dir The study folder.
#' @return The ARD, invisibly.
#' @seealso [tfl_ard_record()], [tfl_ard_check()]
#' @export
tfl_ard_save <- function(ard, output_id, definition = NA_character_,
                         sources = getOption("tflspec.ard_sources"),
                         data = NULL,
                         how = Sys.getenv("TFL_ARD_HOW", ""), dir = ".") {
  f <- .ard_rec_paths(dir, output_id)
  dir.create(dirname(f$rds), recursive = TRUE, showWarnings = FALSE)
  # 1. the old record away: one that cannot go stops the save, the old ARD
  # and its record still belong together
  for (g in c(f$tsv, f$csv)) {
    if (file.exists(g) && !isTRUE(suppressWarnings(file.remove(g)))) {
      stop(sprintf(paste0("tfl_ard_save(): the old record %s cannot be taken away (is it open ",
                          "elsewhere?): the ARD was not written."), g), call. = FALSE)
    }
  }
  # 2. the ARD in place
  tmp <- paste0(f$rds, ".tmp")
  saveRDS(ard, tmp)
  if (!file.rename(tmp, f$rds)) {
    unlink(tmp)
    stop(sprintf("save_ard(): %s could not be written (is it open elsewhere?).", f$rds), call. = FALSE)
  }
  # 3. the new record
  built <- format(Sys.time(), "%Y-%m-%d %H:%M:%S")
  row <- data.frame(output_id = output_id, definition = definition, built = built,
                    rows = as.character(nrow(ard)), error = "", stringsAsFactors = FALSE)
  for (k in names(sources)) {
    row[[k]] <- .ard_setup_md5(.ard_rec_at(dir, sources[[k]]))
  }
  rec <- .ard_rec_make(f$rds, output_id, built, nrow(ard), how, definition, sources, data, dir)
  done <- tryCatch({
    .ard_rec_write(rec, f$tsv)
    utils::write.csv(row, f$csv, row.names = FALSE)
    TRUE
  }, error = function(e) FALSE)
  if (!done) {
    unlink(c(f$tsv, paste0(f$tsv, ".tmp"), f$csv))
    warning(sprintf("tfl_ard_save(): the record of %s could not be written: the ARD has none.",
                    output_id), call. = FALSE)
  }
  cat(sprintf("%s: %d rows into %s\n", output_id, nrow(ard), f$rds))
  invisible(ard)
}

.ard_rec_make <- function(rds, id, built, rows, how, definition, sources, data, dir) {
  how <- if (length(how) == 1L && !is.na(how) && how %in% .ard_rec_how) how else "other"
  rec <- data.frame(item = character(), key = character(), value = character(), stringsAsFactors = FALSE)
  rec <- .ard_rec_add(rec, "meta", c("record_version", "output_id", "built", "rows", "error", "how", "writer"),
                      c(.ard_rec_version, id, built, rows, "", how,
                        paste("tflspec", .ard_rec_pkg_version("tflspec"))))
  s <- .ard_rec_stat(rds)
  rec <- .ard_rec_add(rec, "file", "rds", paste(format(s$size, scientific = FALSE), s$md5, sep = "|"))
  rec <- .ard_rec_add(rec, "definition", "ard", if (is.na(definition)) "" else definition)
  # (an ARD made from a definition has its code in the definition's fingerprint:
  # a new layout of the generated program is no change.  One with no
  # definition is made by the person's own program: its text is the code)
  own <- is.na(definition) || !nzchar(definition)
  rec <- .ard_rec_add(rec, "code", "program", if (own) .ard_rec_code_md5(dir, id) else "")
  src <- .ard_rec_setup_files(sources)
  rec <- .ard_rec_add(rec, "setup", names(src), vapply(src, function(p) .ard_setup_md5(.ard_rec_at(dir, p)), ""))
  sf <- .ard_rec_series_files(dir)
  rec <- .ard_rec_add(rec, "series", sf, vapply(sf, function(p) .fp_file_md5_kept(file.path(dir, p)), ""))
  if (is.null(data)) data <- .ard_rec_data_files(dir)
  if (length(data)) {
    keys <- vapply(names(data), function(k) .ard_rec_rel(k, dir), "")
    vals <- vapply(data, function(p) {
      st <- .ard_rec_stat(p)
      if (is.null(st)) "missing" else .ard_rec_data_value(st)
    }, "")
    rec <- .ard_rec_add(rec, "data", keys, vals)
  }
  pk <- .ard_rec_packages()
  rec <- .ard_rec_add(rec, "package", pk, vapply(pk, .ard_rec_pkg_version, ""))
  st <- .ard_rec_settings(dir)
  .ard_rec_add(rec, "setting", names(st), st)
}

# ---- tfl_ard_record() -------------------------------------------------------

#' Read an ARD's record
#'
#' The record [tfl_ard_save()] wrote beside an ARD, as a data frame of
#' `item`, `key` and `value`.  An ARD with no record -- one made before the
#' record, one whose record could not be written, one a stop left without --
#' has `NULL`: "no record" is not an error.
#'
#' @param output_id The report's id.
#' @param dir The study folder.
#' @return A data frame (`item`, `key`, `value`), or `NULL`.
#' @seealso [tfl_ard_save()], [tfl_ard_check()]
#' @export
tfl_ard_record <- function(output_id, dir = ".") {
  .ard_rec_read(.ard_rec_paths(dir, output_id)$tsv)
}

# ---- tfl_ard_check() --------------------------------------------------------

#' Is an ARD the one the study makes now
#'
#' Compares an ARD's record ([tfl_ard_record()]) with the study as it is: the
#' ARD file itself, the setup files, the R files of the series, the data files
#' (size and time; when only the time differs and the size is the same, the
#' md5 decides, so a study that was copied is the same study), the packages'
#' versions and the settings.  An ARD with no record is `"no record"`, never
#' the same.  A change of a code list's labels alone does not make an ARD
#' different: the definition's fingerprint ([tfl_ard_spec_hash()]) leaves
#' labels out.
#'
#' The definition's fingerprint is worked out from the study's spec files (as
#' the ARD program tflspec writes for the report names it), or taken from
#' `definition` when the caller has it.  "same" is said only when everything was
#' compared: when the definition cannot be worked out, an ARD that differs in
#' nothing else is `"unknown"` (`same` is `FALSE`), and `not_judged` names what
#' was not compared.  An ARD made from a definition has its code in the
#' definition's fingerprint, so a new layout of the generated program (a package
#' update) changes nothing; an ARD with no definition is made by the person's own
#' program, whose lines after the banner are compared.
#'
#' @param output_id The report's id.
#' @param dir The study folder.
#' @param definition The fingerprint(s) that count as the definition now (a
#'   vector: the current one and those an earlier program wrote for the same
#'   definition), or `NULL`: worked out from the spec files.
#' @return A list: `status` (`"same"`, `"differs"`, `"unknown"` or `"no record"`), `same`
#'   (`TRUE` or `FALSE`), `differs` (a data frame of `item`, `key`, `was`,
#'   `now`: what differs) and `not_judged` (the items not compared).
#' @seealso [tfl_ard_save()], [tfl_ard_record()]
#' @export
tfl_ard_check <- function(output_id, dir = ".", definition = NULL) {
  rec <- tfl_ard_record(output_id, dir)
  none <- data.frame(item = character(), key = character(), was = character(),
                     now = character(), stringsAsFactors = FALSE)
  if (is.null(rec)) {
    return(list(status = "no record", same = FALSE, differs = none, not_judged = character()))
  }
  d <- none
  diff <- function(item, key, was, now) {
    d[nrow(d) + 1L, ] <<- list(item, key, was, now)
  }
  val <- function(item) stats::setNames(rec$value[rec$item == item], rec$key[rec$item == item])
  # the ARD file itself
  f <- .ard_rec_paths(dir, output_id)$rds
  fv <- val("file")[["rds"]]
  st <- .ard_rec_stat(f)
  if (is.null(st)) {
    diff("file", "rds", fv, "missing")
  } else {
    was <- strsplit(paste0(fv, "|"), "|", fixed = TRUE)[[1L]]
    if (!identical(was[1L], format(st$size, scientific = FALSE)) ||
        (length(was) >= 2L && nzchar(was[2L]) && !identical(was[2L], st$md5))) {
      diff("file", "rds", fv, paste(format(st$size, scientific = FALSE), st$md5, sep = "|"))
    }
  }
  not <- character()
  # the definition: worked out from the study's spec files, or as the caller
  # says it (a vector: the fingerprints that count, the current one first)
  if (is.null(definition)) definition <- .ard_rec_definition_now(dir, output_id)
  if (is.null(definition)) not <- c(not, "definition") else {
    was <- val("definition")[["ard"]] %||% ""
    if (!was %in% definition) diff("definition", "ard", was, definition[1L])
  }
  # the ARD program, when the ARD is made by the person's own (no definition)
  cw <- val("code")[["program"]] %||% ""
  if (nzchar(cw)) {
    cn <- .ard_rec_code_md5(dir, output_id)
    if (!identical(cw, cn)) diff("code", "program", cw, cn)
  }
  # the setup files and the series' R files
  src <- .ard_rec_setup_files()
  s <- val("setup")
  for (k in names(s)) {
    now <- if (k %in% names(src)) .ard_setup_md5(.ard_rec_at(dir, src[[k]])) else ""
    if (!identical(s[[k]], now)) diff("setup", k, s[[k]], now)
  }
  sv <- val("series")
  sf <- .ard_rec_series_files(dir)
  for (k in union(names(sv), sf)) {
    was <- if (k %in% names(sv)) sv[[k]] else "(none)"
    now <- if (k %in% sf) .fp_file_md5_kept(file.path(dir, k)) else "(none)"
    if (!identical(was, now)) diff("series", k, was, now)
  }
  # the data files: size and time, then the md5 (a copy keeps the size)
  dv <- val("data")
  for (k in names(dv)) {
    p <- if (grepl("^([A-Za-z]:|/|~)", k)) k else file.path(dir, k)
    cur <- .ard_rec_stat(p, md5 = FALSE)
    was <- .ard_rec_parse(dv[[k]])
    if (is.null(cur)) {
      if (!identical(dv[[k]], "missing")) diff("data", k, dv[[k]], "missing")
    } else if (!identical(was$size, cur$size)) {
      diff("data", k, dv[[k]], .ard_rec_data_value(cur))
    } else if (!identical(was$time, cur$time)) {
      same <- nzchar(was$md5) && identical(unname(tools::md5sum(p)), was$md5)
      if (!same) diff("data", k, dv[[k]], .ard_rec_data_value(cur))
    }
  }
  # the packages and the settings
  pv <- val("package")
  for (k in names(pv)) {
    now <- .ard_rec_pkg_version(k)
    if (!identical(pv[[k]], now)) diff("package", k, pv[[k]], now)
  }
  se <- val("setting")
  nowset <- .ard_rec_settings(dir)
  for (k in names(se)) {
    now <- if (k %in% names(nowset)) nowset[[k]] else ""
    if (!identical(se[[k]], now)) diff("setting", k, se[[k]], now)
  }
  # (same is said only of what was all judged: with an item not compared the
  # answer is "unknown", and `same` is FALSE)
  status <- if (nrow(d)) "differs" else if (length(not)) "unknown" else "same"
  list(status = status, same = identical(status, "same"), differs = d, not_judged = not)
}
