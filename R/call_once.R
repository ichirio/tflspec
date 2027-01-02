# Work done once a call (tflspec#1377).
#
# tflplanner asks for each report's program (tfl_report_program()) and its
# resolved form (tfl_resolve_output()) one report at a time, and each of
# those calls resolved the same report several times (its data part, its
# content part, its page, its figure's key ...), each time looking up,
# reading and hashing the study's and the series' files again: about 0.4 s
# a report, most of it the same work.  In a call of those makers -- a pass,
# .call_once_open() ... .call_once_close() -- that work is done once and
# kept for the rest of the call:
#   - the keep lives as long as the outer call (no memo across calls: a file
#     changed between two calls is read again);
#   - the makers write no file, so the files read in a call stay as they
#     are while it runs;
#   - a value is kept under its kind and the hash of what it is made from
#     (the report, the study, the `tflspec.*` and `rtfreporter.*` options);
#   - a call that stops is not kept (the next one stops again, as before);
#   - the warnings and messages a call gave are given again, in the same
#     order, each time it is taken from the keep: a caller sees what it saw
#     before.
# The pass of R/outputs_once.R (a check over the study's reports) is
# another: it keeps the study's reports read.

.call_once <- new.env(parent = emptyenv())
.call_once$on <- FALSE
.call_once$keep <- NULL

# Open the keep for a call: TRUE when this call opened it (and closes it,
# `on.exit(.call_once_close())`), FALSE inside a pass already open (the
# outer call's keep is used)
.call_once_open <- function() {
  if (isTRUE(.call_once$on)) return(FALSE)
  .call_once$on <- TRUE
  .call_once$keep <- new.env(hash = TRUE, parent = emptyenv())
  TRUE
}

.call_once_close <- function() {
  .call_once$on <- FALSE
  .call_once$keep <- NULL
  invisible()
}

# The options a kept value may depend on: the package's and rtfreporter's
# (the code context, R/code_context.R) but the series functions in scope,
# which the resolve sets itself from the report
.call_once_options <- function() {
  op <- options()
  op <- op[grepl("^(tflspec|rtfreporter)[.]", names(op)) &
             !names(op) %in% .code_options[["series_fns"]]]
  op[order(names(op))]
}

# `f()` (a function of no arguments), kept in an open pass under `kind` and
# `key` (any value: what `f()` is made from); outside a pass, `f()`
.once <- function(kind, key, f) {
  if (!isTRUE(.call_once$on)) return(f())
  k <- paste(kind, rlang::hash(key))
  hit <- .call_once$keep[[k]]
  if (!is.null(hit)) {
    .conditions_again(hit$conditions)
    # (the key problems it raised, raised again: gathered by a reader that
    # gathers them, R/spec_keys.R, else they stop as the first time)
    for (p in hit$key_problems) .spec_keys_raise(p)
    .lists_ask(hit$lists)
    return(hit$value)
  }
  outer <- .spec_keys_state$log
  .spec_keys_state$log <- list()
  on.exit(.spec_keys_state$log <- if (!is.null(outer)) c(outer, .spec_keys_state$log), add = TRUE)
  made <- .lists_asked(function() .with_conditions_kept(f))
  hit <- c(made$value, list(key_problems = .spec_keys_state$log, lists = made$asked))
  .call_once$keep[[k]] <- hit
  hit$value
}

# `f()`'s value and the warnings and messages it gave (which still reach the
# caller): list(value = , conditions = ); .conditions_again() gives them again
.with_conditions_kept <- function(f) {
  conditions <- list()
  keep <- function(cnd) conditions[[length(conditions) + 1L]] <<- cnd
  value <- withCallingHandlers(f(), warning = keep, message = keep)
  list(value = value, conditions = conditions)
}

.conditions_again <- function(conditions) {
  for (cnd in conditions) {
    if (inherits(cnd, "warning")) warning(cnd) else message(cnd)
  }
  invisible()
}

# ---- files: their md5 while they are as they were ------------------------------
#
# A template's definition is kept while the files of its series folder are
# the same (.tpl_def_key()): each read of a definition hashed every file of
# the folder again.  A file's md5 is kept here under its path, its size and
# its modification time: a file written again (another time or size) is
# hashed again.  The memo lives in the session.
.file_md5_memo <- new.env(hash = TRUE, parent = emptyenv())

.file_md5 <- function(files) {
  if (!length(files)) return(character())
  info <- file.info(files, extra_cols = FALSE)
  stamp <- paste(info$size, format(as.numeric(info$mtime), digits = 17L), sep = ":")
  out <- character(length(files))
  for (i in seq_along(files)) {
    hit <- .file_md5_memo[[files[[i]]]]
    if (!is.na(info$size[[i]]) && !is.null(hit) && identical(hit[["stamp"]], stamp[[i]])) {
      out[[i]] <- hit[["md5"]]
      next
    }
    out[[i]] <- .file_md5_now(files[[i]])
    if (!is.na(out[[i]])) {
      if (length(.file_md5_memo) > 5000L) rm(list = ls(.file_md5_memo, all.names = TRUE), envir = .file_md5_memo)
      .file_md5_memo[[files[[i]]]] <- c(stamp = stamp[[i]], md5 = out[[i]])
    }
  }
  out
}
.file_md5_now <- function(file) unname(tools::md5sum(file))

# ---- pure work: its value kept by what it is made from ------------------------
#
# A function of its arguments alone (no file, no option, no clock) gives the
# same value for the same arguments, in any call: a report's chain resolved
# with its series' values (.series_resolve()), the study's figure style, a
# card's `!r` check.  The cold path (tflspec#1392: a session's first status
# or save, a report a call) did that work again for every report of a
# template.  `f()` is kept here under `kind` and the hash of `key` (every
# argument `f()` reads): across calls, in the session; a value made with a
# warning or a message gives them again each time it is taken (as .once()); a
# call that stops is not kept.  The memo is dropped whole past its size.
.pure_memo <- new.env(hash = TRUE, parent = emptyenv())
.pure_memo_max <- 5000L

# What a value kept across calls may depend on besides its key: the
# package's and rtfreporter's options (.call_once_options())
.kept_state <- function() list(.call_once_options())

.keep_pure <- function(kind, key, f) {
  k <- paste(kind, rlang::hash(key))
  hit <- .pure_memo[[k]]
  if (!is.null(hit)) {
    .conditions_again(hit$conditions)
    # (the key problems it raised, raised again: gathered by a reader that
    # gathers them, R/spec_keys.R, else they stop as the first time)
    for (p in hit$key_problems) .spec_keys_raise(p)
    .lists_ask(hit$lists)
    return(hit$value)
  }
  outer <- .spec_keys_state$log
  .spec_keys_state$log <- list()
  on.exit(.spec_keys_state$log <- if (!is.null(outer)) c(outer, .spec_keys_state$log), add = TRUE)
  made <- .lists_asked(function() .with_conditions_kept(f))
  hit <- c(made$value, list(key_problems = .spec_keys_state$log, lists = made$asked))
  if (length(.pure_memo) >= .pure_memo_max) rm(list = ls(.pure_memo, all.names = TRUE), envir = .pure_memo)
  .pure_memo[[k]] <- hit
  hit$value
}
