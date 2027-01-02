# A code list's display attributes for figures (specification 2-3-3, 2-3-3-1):
# a value may carry `colour`, `fill`, `shape` and `linetype`, in a report's
# list and in the study's (spec/defaults.yml `codelists:`), all optional.
#
#   {value: Placebo, colour: "#7F7F7F", linetype: dashed}
#
# A figure takes each group's from its own argument, then the code list (the
# report's list before the study's, attribute by attribute), then the figure
# style.  A value with no `fill` is filled with its `colour`.  Tables,
# listings, numbers and ARDs read none of them.  The values reach a figure's
# program as lines of it, `cl_<variable>_<attribute>`, which
# tfl_group_keys() reads.

.cl_display_keys <- c("colour", "fill", "shape", "linetype")

# The line types ggplot2 knows by name (the point shapes: .cl_shape_numbers)
.cl_linetype_names <- c("blank", "solid", "dashed", "dotted", "dotdash", "longdash", "twodash")

# What is wrong with the value `x` of the attribute `key`, else NULL: the
# words after "code list X, value \"a\": "
.cl_display_wrong <- function(key, x) {
  if (identical(key, "color")) return("`color` is not a key of a code list's value: write `colour`.")
  one <- is.atomic(x) && length(x) == 1L && !is.na(x)
  shown <- paste0("\"", paste(unlist(x), collapse = " "), "\"")
  if (key %in% c("colour", "fill")) {
    ok <- one && is.character(x) && !grepl("^[0-9]*$", x) &&
      !inherits(try(grDevices::col2rgb(x), silent = TRUE), "try-error")
    if (!ok) {
      return(paste0(key, " ", shown, " is not a colour. Write an R colour name (grey50, steelblue) ",
                    "or \"#RRGGBB\", in quotes."))
    }
  } else if (identical(key, "shape")) {
    ok <- one && !is.na(.cl_shape_number(x))
    if (!ok) {
      return(paste0("shape ", shown, " is not a point shape. Write a number from 0 to 25 or one of: ",
                    paste(names(.cl_shape_numbers), collapse = ", "), "."))
    }
  } else {
    ok <- one && (as.character(x) %in% .cl_linetype_names ||
                    (is.character(x) && grepl("^([1-9a-fA-F]{2}){1,4}$", x)))
    if (!ok) {
      return(paste0("linetype ", shown, " is not a line type. Write one of: ",
                    paste(.cl_linetype_names, collapse = ", "), "; or a dash pattern such as \"44\"."))
    }
  }
  NULL
}

# The display attributes of a list's rows (`{value, label, colour, ...}`):
# by value, the keys each row has, as written (`color` too, for the check);
# NULL when no row has one
.cl_display_rows <- function(rows) {
  out <- list()
  for (r in rows) {
    if (!is.list(r) || is.null(r$value)) next
    a <- r[intersect(names(r), c(.cl_display_keys, "color"))]
    a <- a[!vapply(a, is.null, NA)]
    v <- as.character(r$value)[1L]
    if (length(a) && is.null(out[[v]])) out[[v]] <- a
  }
  if (length(out)) out
}

# The problems of a list's attributes (.cl_display_rows()), a row each:
# `code`, `message`
.cl_display_problems <- function(display, name) {
  out <- list()
  for (v in names(display)) {
    for (key in names(display[[v]])) {
      wrong <- .cl_display_wrong(key, display[[v]][[key]])
      if (!is.null(wrong)) {
        out[[length(out) + 1L]] <- data.frame(
          code = v, message = sprintf("code list %s, value \"%s\": %s", name, v, wrong),
          stringsAsFactors = FALSE)
      }
    }
  }
  do.call(rbind, out)
}

# The attributes a figure's group variable `v` has: the report's list
# (`report_cl`, a reference reads the study's list it names) over the study's
# list of the variable's name (`study_cl`, its attribute "display"), by value
# and attribute.  A list per attribute of the text by value, the wrong ones
# left out (tfl_check_spec() names them); NULL when there is none.
.cl_display <- function(v, report_cl, study_cl) {
  if (!is.character(v) || length(v) != 1L || is.na(v)) return(NULL)
  study <- attr(study_cl, "display")
  l <- report_cl[[v]]
  .lists_ask(c(v, if (.cl_is_ref(l)) as.character(l$list)))
  report <- if (.cl_is_ref(l)) {
    d <- study[[as.character(l$list)]]
    if (length(l$codes)) d[intersect(names(d), unlist(l$codes))] else d
  } else .cl_display_rows(l)
  good <- function(d) {
    lapply(d, function(a) {
      a[vapply(names(a), function(k) k != "color" && is.null(.cl_display_wrong(k, a[[k]])), NA)]
    })
  }
  report <- good(report)
  merged <- good(study[[v]])
  for (code in names(report)) {
    merged[[code]] <- c(report[[code]], merged[[code]][setdiff(names(merged[[code]]), names(report[[code]]))])
  }
  out <- list()
  for (key in .cl_display_keys) {
    x <- unlist(lapply(merged, function(a) if (!is.null(a[[key]])) as.character(a[[key]])))
    # (a shape by name is its number in the program: one kind of value)
    if (key == "shape" && length(x)) x <- stats::setNames(.cl_shape_number(x), names(x))
    if (length(x)) out[[key]] <- x
  }
  if (length(out)) out
}

# A figure's program lines of its group variables' attributes, `display`
# (by variable, .cl_display()):  cl_trt01a_colour <- c(P = "#7F7F7F")
.cl_display_lines <- function(display) {
  if (!length(display)) return(NULL)
  nm <- function(x) ifelse(make.names(x) == x, x, q(x))
  lines <- unlist(lapply(names(display), function(v) {
    lapply(names(display[[v]]), function(key) {
      x <- display[[v]][[key]]
      val <- if (key == "shape") x else q(x)
      to <- paste0(.cl_name(v), "_", key)
      paste(to, "<-", .lay(.cl("c", as.list(paste(nm(names(x)), "=", val))), lead = nchar(to) + 4L))
    })
  }))
  c("# ---- the code lists' colours, shapes and line types of the groups ----", lines, "")
}

# The attributes of a figure report's groups: what its template's fold found
# (the study's lists too), else what its own lists say
.cl_display_of_output <- function(output) {
  d <- attr(output, "cl_display")
  if (!is.null(d)) return(d)
  cl <- output$codelists
  out <- lapply(stats::setNames(names(cl), names(cl)), function(v) .cl_display(v, cl, NULL))
  out <- out[!vapply(out, is.null, NA)]
  if (length(out)) out
}

# A template's fold: the group variable's (`by`) attributes (`display`), and
# the arguments they stand for set where the report gives none, so that the
# template draws by group (its derive: asks whether they are given): the
# value is R's NULL, and tfl_group_keys() takes the list's
.cl_display_args <- function(env, params, derive, display) {
  asked <- unlist(derive, use.names = FALSE)
  stands <- list(colours = c("colour", "fill"), shapes = "shape", linetypes = "linetype")
  for (p in intersect(names(stands), params)) {
    if (is.null(env[[p]]) && any(stands[[p]] %in% names(display)) && paste0("{", p, "}") %in% asked) {
      env[[p]] <- tfl_r("NULL")
    }
  }
  env
}

# tfl_check_spec()'s rows of the reports' own lists with a wrong colour,
# shape or line type (R/check_spec.R)
.check_codelist_display_rows <- function(outputs) {
  rows <- list()
  for (o in outputs) {
    for (v in names(o$codelists)) {
      l <- o$codelists[[v]]
      if (.cl_is_ref(l)) next
      p <- .cl_display_problems(.cl_display_rows(l), v)
      for (i in seq_len(NROW(p))) {
        rows[[length(rows) + 1L]] <- data.frame(
          output_id = o$id, part = "codelists", item = paste("codelists:", v), level = "error",
          message = p$message[i], rule = NA_character_, stringsAsFactors = FALSE)
      }
    }
  }
  do.call(rbind, rows)
}

# The attributes of row `i` of a sheet's rows, as a list's row has them (a
# blank cell: none; a shape's number as a number)
.cl_display_cells <- function(d, i) {
  out <- list()
  for (k in intersect(.cl_display_keys, names(d))) {
    x <- as.character(d[[k]][i])
    if (is.na(x) || !nzchar(trimws(x))) next
    out[[k]] <- if (k == "shape" && grepl("^[0-9]+$", trimws(x))) as.integer(trimws(x)) else trimws(x)
  }
  out
}
