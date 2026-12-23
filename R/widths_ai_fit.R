# ============================================================================
#  A listing's column widths fitted to its data (11/06, the user)
# ----------------------------------------------------------------------------
#  Choosing the widths is the hardest part of a listing, and rtfreporter has a
#  function that estimates them from the page, the font and the data:
#  fit_listing_widths().  So where the study's data can be read, the columns of
#  a listing that have no width get the fitted one, written as an ordinary
#  number to change (listing_col(width = ); for a listing template (l_records), the
#  `width` of its entry in `columns:` under `template:`).  Where it cannot (no
#  data yet, a column the data lacks, an old rtfreporter, a page too narrow
#  for the columns), the listing gets the first guess, .widths_listing_guess(),
#  as before.  Reading the data never stops the writer.
# ============================================================================

# The argument of a template that holds a listing's columns: the one of
# type `rows<..., width, ...>` (`columns` in l_records), from the template's
# own definition (its `extends:` chain included), not from its name.  NA for
# a template that has none (or none that can be read).
.ai_listing_columns_arg <- function(template, study_dir = ".") {
  if (!is.character(template) || length(template) != 1L || is.na(template)) return(NA_character_)
  d <- tryCatch(tfl_arg_defs(template = template, study_dir = study_dir), error = function(e) NULL)
  if (is.null(d) || !nrow(d)) return(NA_character_)
  has_width <- vapply(d$type, function(t) {
    startsWith(t, "rows<") && "width" %in% .type_members(sub("^rows<(.*)>$", "\\1", t), sep = ",")
  }, NA)
  if (sum(has_width) != 1L) return(NA_character_)
  d$name[has_width]
}

# Where a listing's columns are, and which have no width: a code listing's
# one plan_listing item (`at`), or a listing template's columns argument
# (`arg`, .ai_listing_columns_arg()); `miss` the positions of the columns
# with no width (a column that is not an entry with `vars`, a plain name,
# is no column of the template: the report stops elsewhere, it is left alone).  NULL for
# anything else (several plan_listing items, a report's own code).
.widths_listing_cols <- function(o, study_dir = ".") {
  if (!identical(o$kind, "listing") || inherits(o$content, "tfl_r")) return(NULL)
  at <- which(vapply(o$content %||% list(), function(it) .card_is_head(it$fn, "listing"), NA))
  if (length(at) == 1L) {
    cols <- o$content[[at]]$args$cols %||% list()
    if (!length(cols)) return(NULL)
    miss <- vapply(cols, function(cl) inherits(cl, "tfl_call") && is.null(cl$args$width), NA)
    return(list(how = "code", at = at, n = length(cols), miss = which(miss)))
  }
  if (length(at)) return(NULL)
  arg <- .ai_listing_columns_arg(o$template$name, study_dir)
  cols <- if (!is.na(arg)) o$template$args[[arg]]
  if (is.na(arg) || !is.list(cols) || !length(cols)) return(NULL)
  miss <- vapply(cols, function(cl) is.list(cl) && is.null(cl$width), NA)
  list(how = "template", arg = arg, n = length(cols), miss = which(miss))
}

# Does the listing have a column whose width is to be set (a code listing's
# by .widths_unset(), or a listing template's)?
.widths_listing_todo <- function(o, study_dir = ".") {
  if (length(.widths_unset(list(o = o)))) return(TRUE)
  info <- .widths_listing_cols(o, study_dir)
  !is.null(info) && identical(info$how, "template") && length(info$miss) > 0L
}

# The fit's time grows with the number of records (about 30 s at 500,000),
# and its widths come from a quantile of the cells' widths, so a sample gives
# them as well: on 50,000 and 500,000 records the 5,000-row sample gave the
# same widths.  So above this many records the fit is made on an even-spaced
# sample of that size (no random numbers: the same data, the same widths).
.ai_fit_rows <- 5000L

.widths_fit_sample <- function(recs, n = .ai_fit_rows) {
  if (nrow(recs) <= n) return(recs)
  recs[unique(round(seq(1, nrow(recs), length.out = n))), , drop = FALSE]
}

# The widths fit_listing_widths() gives the listing's columns -- one a
# column, in order -- from its data as its program reads it (the `where`,
# the subjects, the code lists: .listing_data_of()), at the report's page
# and font.  The working directory is the study folder; `st` the study.  An
# error says why it cannot (the caller falls back to the guess).
.widths_listing_fit <- function(o, st, sheets = NULL) {
  fit <- tryCatch(getExportedValue("rtfreporter", "fit_listing_widths"),
                  error = function(e) NULL)
  if (!is.function(fit)) stop("rtfreporter has no fit_listing_widths()", call. = FALSE)
  ro <- tfl_resolve_output(o, st)
  pl <- .content_table_pipeline(ro$content, "listing")
  step <- Filter(function(cl) .card_is_head(cl$fun, "listing"), pl$steps)
  if (length(step) != 1L) stop("the report has no one plan_listing()", call. = FALSE)
  a <- lapply(step[[1L]]$args, .spec_eval, env = emptyenv())
  nm <- names(a) %||% rep("", length(a))
  cols <- unname(a[!nzchar(nm)])
  # a column the plan hides (the `listing` template's `by` variable it does
  # not print, plan_hide()) prints nothing and needs no width: left out of
  # the fit, so the printed columns share the page, and NA for it
  hidden <- unlist(lapply(Filter(function(cl) .card_has_role(.schema_fn_name(cl$fun), "hide"), pl$steps), function(cl) {
    unlist(lapply(cl$args, .spec_eval, env = emptyenv()))
  }))
  shown <- !vapply(cols, function(cl) length(cl$vars) > 0L && all(cl$vars %in% hidden), NA)
  if (!any(shown)) stop("the listing prints no column", call. = FALSE)
  all_cols <- cols
  cols <- cols[shown]
  opts <- a[nzchar(nm) & names(a) %in% c("type", "sep", "spacer", "spacer_rel_width",
                                         "layout", "wrap")]
  opts <- Filter(Negate(is.null), opts)
  spec <- do.call(rtfreporter::listing_spec, c(list(cols), opts))
  s <- if (!is.null(sheets)) .ard_spec_of_study(st, output_id = ro$id, sheets = sheets)
  recs <- suppressMessages(suppressWarnings(as.data.frame(
    .listing_data_of(ro, st, ".", ard = s$spec, codelists = s$codelists))))
  if (!nrow(recs)) stop("the listing's data has no records", call. = FALSE)
  gone <- setdiff(unique(unlist(lapply(all_cols, function(cl) cl$vars))), names(recs))
  if (length(gone)) {
    stop(sprintf("%s not in the listing's data", paste(gone, collapse = ", ")), call. = FALSE)
  }
  recs <- .widths_fit_sample(recs)
  pg <- .page_args(ro$page$rtf_page)
  sty <- .page_style(ro$page)
  font <- sty$table$font %||% sty$font
  size <- sty$table$font_size_half_points %||% sty$font_size_half_points %||% 18L
  fitted <- suppressMessages(suppressWarnings(fit(
    recs, spec, page = if (length(pg)) pg, font = if (is.character(font) && length(font) == 1L) font,
    font_size_half_points = as.integer(size))))
  w <- vapply(fitted$cols, function(cl) as.integer(cl$width), 1L)
  if (length(w) != length(cols) || anyNA(w)) stop("the columns could not be matched", call. = FALSE)
  out <- rep(NA_integer_, length(all_cols))
  out[shown] <- w
  out
}

# The listings among `outs` given widths where their columns have none:
# fitted to the data where it can be read (.widths_listing_fit()), else
# the guess (.widths_listing_guess(): a code listing's; a listing template
# has none to give, so it is left as it is).  A column with a width is
# never touched: the fit only gives the others theirs.  Reading the data
# never stops it.  `dir` the study folder; `vars` the ADaM's variables, for
# the guess.  Returns the outputs, and the ids of the listings given
# `written` widths, `fitted` ones among them.
.widths_listing_set <- function(outs, dir, vars = NULL, sheets = NULL) {
  written <- fitted <- character()
  todo <- names(outs)[vapply(outs, function(o) {
    identical(o$kind, "listing") && .widths_listing_todo(o, dir)
  }, NA)]
  if (!length(todo)) return(list(outs = outs, written = written, fitted = fitted))
  old <- tryCatch(setwd(dir), error = function(e) NULL)
  if (!is.null(old)) on.exit(setwd(old), add = TRUE)
  st <- if (!is.null(old)) .study_spec_or_null(".")
  # (the study read into sheets once for all the listings, not once a listing)
  sh <- sheets
  if (is.null(sh) && !is.null(st)) sh <- tryCatch(tfl_sheets_from_yaml(".", templates = "expand"), error = function(e) NULL)
  for (id in todo) {
    o <- outs[[id]]
    info <- .widths_listing_cols(o)  # (the study folder is the working directory here)
    w <- if (!is.null(st) && !is.null(info)) {
      tryCatch(.widths_listing_fit(o, st, sheets = sh), error = function(e) NULL)
    }
    # (the template's own columns: a hidden `by` column the template adds
    # after them is not one of them)
    if (!is.null(w) && identical(info$how, "template") && length(w) > info$n &&
        all(is.na(w[-seq_len(info$n)]))) {
      w <- w[seq_len(info$n)]
    }
    if (!is.null(w) && length(w) == info$n) {
      for (k in info$miss[!is.na(w[info$miss])]) {
        if (identical(info$how, "code")) {
          o$content[[info$at]]$args$cols[[k]]$args$width <- w[k]
        } else {
          o$template$args[[info$arg]][[k]]$width <- w[k]
        }
      }
      outs[[id]] <- o
      fitted <- c(fitted, id)
      written <- c(written, id)
    } else if (!identical(info$how, "template")) {
      outs[[id]] <- .widths_listing_guess(o, vars)
      written <- c(written, id)
    }
  }
  list(outs = outs, written = written, fitted = fitted)
}
