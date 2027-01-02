# ============================================================================
#  The review of a study's definition
# ----------------------------------------------------------------------------
#  Every check, wherever it runs, answers as rows of one data frame: the
#  report, the level (error: cannot be used; check: valid, probably wrong;
#  hand: something the rules require is missing, set it by hand), the area,
#  where it is (sheet, the row's key, the column), the message, a hint and
#  the rule.  The rules are a catalog (inst/review/rules.csv): what the
#  tests, the filters and a translation key on.  What the constructors find
#  is rule S01; the rest are what is valid but probably wrong, judged from
#  one report's definition and the catalogs.  The rules that need the
#  study's data or its ARD run (the facts of the data and of the ARD) are
#  tflplanner's study review; nothing here stops.
# ============================================================================

#' The rules of the review
#'
#' The catalog of what [tfl_review_spec()] and [tfl_check_code()] (area
#' `program`) check: each rule's id, its
#' level (`error`: the definition cannot be used; `check`: valid, probably
#' wrong; `hand`: something the rules require is missing, to be set by
#' hand), its area, what it needs (`spec`: the definition, `catalog`: the
#' methods and statistics), which package runs it (`tflspec`), the message
#' (a template: `%s` filled in) and a hint.  A rule that is not in the
#' catalog does not exist.  The rules of the study review (the report list,
#' the files, the data, the ARD run) are tflplanner's own catalog.
#'
#' @return A data frame: `rule`, `level`, `area`, `needs`, `checked_by`,
#'   `message`, `hint`.
#' @seealso [tfl_review_spec()]
#' @examples
#' r <- tfl_review_rules()
#' r[r$checked_by == "tflspec", c("rule", "level", "area", "needs")]
#' @export
tfl_review_rules <- function() {
  p <- system.file("review", "rules.csv", package = "tflspec")
  r <- .csv_read(p, stringsAsFactors = FALSE, na.strings = character())
  r$hint[is.na(r$hint)] <- ""
  r
}

.review_levels <- c("error", "check", "hand")

# the sheets in the order a workbook has them, for the sort
.review_sheet_order <- c("_tflplanner", "study", "tables", "variables",
                         "codelists", "cells", "digits", "layout", "columns",
                         "style", "cell_styles", "col_header", "report",
                         "page", "header", "footer", "titles", "footnotes",
                         "tokens", "datasets", "populations", "records", "objects", "analysis_data",
                         "analyses", "listings", "listing_cols", "design")

.review_empty <- function() {
  out <- data.frame(output_id = character(), level = character(),
                    area = character(), sheet = character(), row = character(),
                    field = character(), message = character(),
                    template = character(),
                    hint = character(), rule = character(), draft = logical(),
                    stringsAsFactors = FALSE)
  out$args <- list()
  out$fix <- list()
  out
}

# One row of the review: the rule's level, area, message and hint from
# the catalog unless given; `args` fill the message's template (the
# rule's, or `template`: one of tfl_review_templates(), so an app can
# translate the sentence and put the values in)
.rv <- function(rule, output_id = NA_character_, sheet = "", row = "",
                field = "", args = character(), level = NULL, area = NULL,
                message = NULL, hint = NULL, fix = NULL, template = NULL,
                cat = .review_cat()) {
  k <- match(rule, cat$rule)
  args <- as.character(args)
  template <- template %||% cat$message[k]
  if (is.null(message)) {
    message <- tryCatch(do.call(sprintf, c(list(template), as.list(args))),
                        error = function(e) paste(args, collapse = " "))
  }
  out <- data.frame(output_id = as.character(output_id),
                    level = level %||% cat$level[k],
                    area = area %||% cat$area[k],
                    sheet = sheet, row = ifelse(is.na(row), "", row),
                    field = ifelse(is.na(field), "", field),
                    message = message, template = template,
                    hint = hint %||% cat$hint[k],
                    rule = rule, draft = FALSE, stringsAsFactors = FALSE)
  out$args <- list(args)
  out$fix <- list(fix)
  out
}

#' The sentences of the review beyond its rules
#'
#' A row of [tfl_review_spec()] carries its sentence in `template` and the
#' values that fill it in `args` (`message` is the two put together).  For
#' most rows the template is the rule's message ([tfl_review_rules()]);
#' the rules whose message is the whole sentence (`%s`) take one of these
#' when the check knows its words: a table against its ARD (T06, T07), a
#' listing's columns (L01, L02).  T06, T07 and L02 are rules of tflplanner's
#' study review, so [tfl_review_rules()] does not list them.  An app
#' translates a template once and puts the values in.
#'
#' @return A data frame: `rule`, `name`, `template`.
#' @seealso [tfl_review_spec()], [tfl_review_rules()]
#' @examples
#' tfl_review_templates()
#' @export
tfl_review_templates <- function() {
  data.frame(rule = unname(.review_template_rule[names(.review_templates)]),
             name = names(.review_templates),
             template = unname(.review_templates), stringsAsFactors = FALSE)
}

.review_templates <- c(
  ard_key = "the table's %s name %s, which is neither a group nor a variable of the ARD",
  ard_cells_var = "the cells are written for %s, which the ARD does not analyse",
  ard_stat = "a template reads {%s}, a statistic the ARD does not have",
  listing_cols = "listing %s: no columns in `listing_cols`",
  listing_vars = "listing %s, column %s: no `vars`",
  listing_dataset = "The listing %s reads the dataset %s, which is not in the catalog.",
  listing_sort = "The listing %s sorts by %s, which %s does not have.",
  listing_col = "Column %s of the listing %s shows %s, which %s does not have.")
.review_template_rule <- c(
  ard_key = "T07", ard_cells_var = "T07", ard_stat = "T06",
  listing_cols = "L01", listing_vars = "L01", listing_dataset = "L02",
  listing_sort = "L02", listing_col = "L02")

# the catalog, read once a session
.review_cat <- function() {
  if (is.null(.review_env$cat)) .review_env$cat <- tfl_review_rules()
  .review_env$cat
}
.review_env <- new.env(parent = emptyenv())

# The constructors' rows (.spec_problems_keyed()'s) as rule S01
.rv_from_problems <- function(p, area) {
  if (is.null(p) || !nrow(p)) return(list())
  lapply(seq_len(nrow(p)), function(i)
    .rv("S01", p$output_id[i], p$sheet[i], p$row[i], p$field[i],
        args = p$message[i], area = area))
}

#' Review a study's definition
#'
#' Lists, for the whole study, what is wrong with its definition (`error`:
#' it cannot be used -- every problem the constructors [tfl_table_spec()],
#' [tfl_ard_spec()] and [tfl_listing_spec()] stop or report on), what is valid but probably wrong (`check`), and
#' what is missing and has to be set by hand (`hand`).  Nothing stops: a
#' definition that cannot be built is reviewed as the sheets it is.  Each
#' rule judges a report from its definition and the catalogs only; the
#' checks against the study's data and its ARD run are tflplanner's study
#' review.  The rules are [tfl_review_rules()].
#'
#' @param spec The table definition: a [tfl_table_spec()] or a list of its
#'   sheets (`tables`, `variables`, `cells` ...).  A list may have one more
#'   element, `_templates` (`output_id`, `template`: the template each report
#'   was expanded from; [tfl_sheets_from_spec()] with `templates = "expand"`
#'   makes it), a [tfl_table_spec()] the same table as its attribute
#'   `"templates"`: the rules T02 and T04 then say nothing of a name that
#'   stands in the report's template itself, whether or not its block is on.
#'   Without it every row is judged.  `NULL` (default): no table definition
#'   is reviewed.
#' @param ard The ARD definition: a [tfl_ard_spec()] or a list of its
#'   sheets (`datasets`, `populations`, `analyses` ...); `NULL` (default):
#'   none.
#' @param listings The listing definition: a [tfl_listing_spec()] or a
#'   list of its two sheets; `NULL` (default): none.
#' @param output_id Only these reports; `NULL` reviews every report the
#'   sheets name, and the study-wide rows (`output_id` `NA`: the defaults,
#'   the data).
#' @param rules Only these rules: their ids (`"T03"`) or areas (`"table"`).
#' @return A `tfl_review`: a data frame, one row per item -- `output_id`,
#'   `level` (`error`, `check`, `hand`), `area` (`report`, `codelists`,
#'   `ard`, `ard_run`, `table`, `listing`, `figure`, `data`, `spec`),
#'   `sheet`, `row` (the row's key, as the sheet is keyed: the variable,
#'   the analysis_id, `variable / context / row` on `cells`), `field` (the
#'   column), `message`, `template` (the sentence the values fill:
#'   the rule's message or one of [tfl_review_templates()]), `hint`,
#'   `rule`, `draft` (`FALSE` here; for a program that imports definitions to
#'   mark the rows it brings),
#'   `args` (the values that fill `template`, for a translation) and
#'   `fix` (a one-step fix, where a rule gives one).  Errors first, then checks, then what to
#'   set by hand; within a level by report and sheet.
#' @seealso [tfl_review_rules()]
#' @examples
#' ard <- list(
#'   datasets = data.frame(dataset = "ADSL", path = "adsl.rds"),
#'   populations = data.frame(population_id = "SAF", dataset = "ADSL",
#'                            where = 'SAFFL == "Y"'),
#'   analyses = data.frame(output_id = "T-1", analysis_id = "AGE",
#'                         method = "continuous", population_id = "SAF",
#'                         dataset = "ADSL", by = "TRT01A",
#'                         variables = "AGE | TRT01A"))
#' r <- tfl_review_spec(ard = ard)
#' as.data.frame(r)[, c("output_id", "level", "rule", "message")]
#' summary(r)
#' @export
tfl_review_spec <- function(spec = NULL, ard = NULL, listings = NULL,
                            output_id = NULL, rules = NULL) {
  out <- list()
  put <- function(x) {
    if (is.data.frame(x)) x <- list(x)
    out <<- c(out, x)
  }
  # a rule that fails on an odd value is one row naming it, never a lost
  # review
  run <- function(rule, expr) {
    tryCatch(put(expr), error = function(e) {
      put(.rv("review", args = c(rule, conditionMessage(e))))
    })
  }
  # ---- the definitions, as their constructors read them (S01)
  sp <- NULL
  # the template of each report, beside the sheets (`_templates`: output_id,
  # template; none: every row is judged, SR1510)
  # (a spec object carries it as its attribute "templates")
  tpl_of <- if (inherits(spec, "tfl_table_spec")) attr(spec, "templates") else
    if (is.list(spec) && !is.data.frame(spec)) spec[["_templates"]]
  # (no sheet of the grammar: left out before the constructors read the list)
  if (is.list(spec) && !inherits(spec, "tfl_table_spec") && !is.data.frame(spec)) {
    spec <- spec[setdiff(names(spec), "_templates")]
  }
  if (!is.null(spec)) {
    if (inherits(spec, "tfl_table_spec")) {
      sp <- spec
    } else if (is.list(spec) && !is.data.frame(spec)) {
      res <- tryCatch(suppressMessages(.table_spec_problems(spec)),
                      error = function(e) e)
      if (inherits(res, "error")) {
        put(.rv("S01", area = "spec", args = conditionMessage(res)))
      } else {
        put(.rv_from_problems(res$problems, "table"))
        sp <- res$sp
      }
    } else {
      put(.rv("S01", area = "spec", args = paste(
        "The table definition is not a list of sheets but", .what(spec))))
    }
  }
  x <- NULL
  if (!is.null(ard)) {
    if (is.list(ard) && !is.data.frame(ard)) {
      x <- tryCatch(.review_ard_sheets(ard), error = function(e) e)
      if (inherits(x, "error")) {
        put(.rv("S01", area = "spec", args = conditionMessage(x)))
        x <- NULL
      } else {
        run("S01", .rv_from_problems(.ard_spec_problems(x), "ard"))
      }
    } else {
      put(.rv("S01", area = "spec", args = paste(
        "The ARD definition is not a list of sheets but", .what(ard))))
    }
  }
  lf <- NULL
  if (!is.null(listings)) {
    lf <- tryCatch(if (inherits(listings, "tfl_listing_spec")) listings else
      tfl_listing_spec(listings, check = FALSE), error = function(e) e)
    if (inherits(lf, "error")) {
      put(.rv("S01", area = "spec", args = conditionMessage(lf)))
      lf <- NULL
    } else {
      run("S01", .rv_listing_problems(lf))
    }
  }
  # ---- the rules
  if (!is.null(x)) {
    run("A06", .rule_a06(x))
    run("A08", .rule_a08(x))
    run("A15", .rule_a15(x))
  }
  if (!is.null(sp)) {
    run("T", .rules_table(sp, x, tpl_of))
    if (!is.null(x)) run("C01", .rule_c01(sp, x))
  }
  r <- do.call(rbind, c(list(.review_empty()), out))
  .review_finish(r, output_id, rules)
}

# Narrow, sort, class
.review_finish <- function(r, output_id = NULL, rules = NULL) {
  if (!is.null(output_id)) r <- r[r$output_id %in% output_id, , drop = FALSE]
  if (!is.null(rules)) {
    r <- r[r$rule %in% rules | r$area %in% rules | r$rule == "review", ,
           drop = FALSE]
  }
  key <- paste(r$output_id, r$level, r$sheet, r$row, r$field, r$message,
               sep = "\r")
  r <- r[!duplicated(key), , drop = FALSE]
  sh <- match(r$sheet, .review_sheet_order)
  sh[is.na(sh)] <- length(.review_sheet_order) + 1L
  o <- order(match(r$level, .review_levels), !is.na(r$output_id), r$output_id,
             sh, method = "radix")
  r <- r[o, , drop = FALSE]
  rownames(r) <- NULL
  class(r) <- c("tfl_review", "data.frame")
  r
}

#' @export
print.tfl_review <- function(x, ...) {
  n <- table(factor(x$level, .review_levels))
  cat(sprintf("<tfl_review> %d error%s, %d to check, %d to set by hand\n",
              n[["error"]], if (n[["error"]] == 1L) "" else "s", n[["check"]],
              n[["hand"]]))
  if (!nrow(x)) return(invisible(x))
  where <- paste(x$sheet, x$row, x$field, sep = " | ")
  where <- gsub("( \\| )+$", "", gsub("^( \\| )+", "", where))
  lines <- sprintf("%-5s %-4s %-12s %s: %s", x$level, x$rule,
                   ifelse(is.na(x$output_id), "(study)", x$output_id),
                   where, gsub("\n\\s*", " ", x$message))
  cat(paste0("  ", lines), sep = "\n")
  invisible(x)
}

#' @export
summary.tfl_review <- function(object, ...) {
  id <- ifelse(is.na(object$output_id), "(study)", object$output_id)
  ids <- unique(id)
  out <- data.frame(output_id = ids, stringsAsFactors = FALSE)
  for (l in .review_levels) {
    out[[l]] <- vapply(ids, function(i) sum(id == i & object$level == l), 1L,
                       USE.NAMES = FALSE)
  }
  out
}

# ---- the definitions as sheets ---------------------------------------------

# An ARD definition as its five sheets in shape, whatever was given
.review_ard_sheets <- function(ard) {
  x <- lapply(names(.ard_spec_sheets), function(s) {
    d <- ard[[s]]
    if (is.null(d)) d <- data.frame()
    d <- .normalize_ard_sheet(d, s)
    # (a data row's `where` list, YAML in its cell: the one condition)
    if (identical(s, "analysis_data") && nrow(d)) d$where <- .where_cells_joined(d$where)
    d
  })
  names(x) <- names(.ard_spec_sheets)
  structure(x, class = "tfl_ard_spec")
}

# The listing definition's problems: a listing without its columns is
# something to set (L01), the rest cannot be used (S01)
.rv_listing_problems <- function(lf) {
  p <- .listing_problems(lf)
  hand <- grepl(": no columns in `listing_cols`$|: no `vars`$", p$message)
  # listing <id>: ... / listing <id>, column <n>: ...
  pats <- c(listing_vars = "^listing (.+), column ([0-9]+): no `vars`$",
            listing_cols = "^listing (.+): no columns in `listing_cols`$")
  c(.rv_from_problems(p[!hand, , drop = FALSE], "listing"),
    lapply(which(hand), function(i) {
      for (nm in names(pats)) {
        at <- regmatches(p$message[i], regexec(pats[[nm]], p$message[i]))[[1L]]
        if (length(at)) {
          return(.rv("L01", p$output_id[i], p$sheet[i], p$row[i], p$field[i],
                     args = at[-1L], template = .review_templates[[nm]]))
        }
      }
      .rv("L01", p$output_id[i], p$sheet[i], p$row[i], p$field[i],
          args = p$message[i])
    }))
}

# ---- what a report's analyses read -----------------------------------------

# The analyses with those inside a parent given the parent's data, set,
# condition and groups (the parents that only run them dropped)
.review_flat <- function(a) {
  a$data <- .data_col(a)
  par <- a$parent %||% rep(NA_character_, nrow(a))
  for (i in which(!is.na(par))) {
    p <- which(a$output_id == a$output_id[i] & a$analysis_id == par[i])[1L]
    if (!is.na(p) && is.na(a$data[i])) a$data[i] <- a$data[p]
  }
  .ard_spec_flat(a)
}

# Where in the item's condition rows a finding is: " (conditions row 2:
# subgroup SEX, subgroup_lvl F)" when the row changed the text the finding
# is about (`field`), else nothing: a finding that does not depend on the
# row is the same for every row and is reported once
.row_note <- function(a, i, field) {
  if (is.null(a$cond_row) || is.na(a$cond_row[i]) ||
      !field %in% strsplit(a$filled[i], "|", fixed = TRUE)[[1L]]) return("")
  sprintf(" (%s)", a$cond_row[i])
}

# the names a `derive` makes (`TRTA = TRT01A | AGEGR = ...`)
.derive_names <- function(x) {
  d <- unlist(lapply(x, .split_bar))
  d <- d[grepl("^[A-Za-z.][A-Za-z0-9._]*\\s*=[^=]", d)]
  trimws(sub("=.*$", "", d))
}

# What the R of a data row's `then:` makes (SR for the data check, A01): the
# columns its steps add, and whether a step is one the review cannot read.  A
# pipe of `mutate()` (the names it gives are columns) and of the steps that
# keep every column (`filter`, `arrange`, `distinct`, `slice*`, `group_by`,
# `ungroup`, and the series' helpers that add none) is read; any other step (a helper function, `select`, `rename`,
# `transmute`, a join, a block) is unknown: the analyses on the data are then
# left out of the check against the data, as with `code:`, never reported
# for a column the R may make.
# dplyr's own verbs that keep every column, and the arguments of mutate() that
# are no new column (not names of the series' functions)
.then_keep_verbs <- c("filter", "arrange", "distinct", "slice", "slice_head", "slice_tail",
                      "slice_min", "slice_max", "slice_sample", "group_by", "ungroup")
.then_mutate_options <- c(".by", ".keep", ".before", ".after")

# The helpers a data row may call that add no column: those whose comment
# beside the definition has the line `# adds-no-column` -- the study helpers
# of the package and the `R/` of the series folders (a company's own series
# says it of its own helpers; a helper without the line is a step the review
# cannot read).  Read again only when a file changed.
.helpers_no_column_memo <- new.env(parent = emptyenv())
.helpers_add_no_column <- function() {
  files <- system.file("helpers", "study_helpers.R", package = "tflspec")
  dirs <- tryCatch(.series_search_dirs(), error = function(e) character())
  for (d in dirs) {
    files <- c(files, Sys.glob(file.path(d, "*", "R", "*.R")), Sys.glob(file.path(d, "R", "*.R")))
  }
  files <- unique(files[nzchar(files) & file.exists(files)])
  info <- file.info(files)
  key <- paste(files, info$mtime, info$size)
  if (identical(.helpers_no_column_memo$key, key)) return(.helpers_no_column_memo$names)
  out <- character()
  for (f in files) {
    ln <- tryCatch(readLines(f, warn = FALSE, encoding = "UTF-8"), error = function(e) character())
    mark <- grep("^#\\s*adds-no-column\\b", ln)
    for (i in mark) {
      j <- i + 1L
      while (j <= length(ln) && grepl("^#", ln[j])) j <- j + 1L
      m <- regmatches(ln[j], regexec("^([A-Za-z.][A-Za-z0-9._]*)\\s*<-\\s*function", ln[j]))[[1L]]
      if (length(m) == 2L) out <- c(out, m[2L])
    }
  }
  .helpers_no_column_memo$key <- key
  .helpers_no_column_memo$names <- unique(out)
  .helpers_no_column_memo$names
}

.then_made <- function(txt) {
  txt <- as.character(txt)[1L]
  if (is.na(txt) || !nzchar(trimws(txt))) return(list(made = character(), unknown = FALSE))
  e <- tryCatch(parse(text = txt, keep.source = FALSE), error = function(err) NULL)
  if (is.null(e) || length(e) != 1L) return(list(made = character(), unknown = TRUE))
  # (and the helpers that say `adds-no-column` beside their definition)
  keep <- c(.then_keep_verbs, .helpers_add_no_column())
  keep_all <- c("mutate", keep)
  made <- character()
  unknown <- FALSE
  x <- e[[1L]]
  repeat {
    if (is.symbol(x)) break
    if (!is.call(x)) { unknown <- TRUE; break }
    f <- x[[1L]]
    fn <- if (is.symbol(f)) as.character(f) else if (is.call(f) && length(f) == 3L &&
              as.character(f[[1L]]) %in% c("::", ":::")) paste0(as.character(f[[2L]]), "::", as.character(f[[3L]]))
    else NA_character_
    fn <- sub("^dplyr::", "", fn)
    if (is.na(fn) || length(x) < 2L || !(fn %in% keep_all)) { unknown <- TRUE; break }
    if (fn == "mutate") {
      nm <- names(x)[-1L]
      nm <- if (is.null(nm)) character() else nm[nzchar(nm)]
      if (any(nm %in% .then_mutate_options)) { unknown <- TRUE; break }
      made <- c(made, nm)
    }
    # (the data the step takes: its first argument, when that has no name and
    # is a name or a call of a function; a pipe's continuation has none, and
    # the first argument of `filter(AVAL > 0)` is an operator's condition)
    nms <- names(x)
    nxt <- if (is.null(nms) || !nzchar(nms[2L])) x[[2L]]
    if (is.null(nxt) || is.symbol(nxt) || !is.call(nxt)) break
    if (is.call(nxt) && is.symbol(nxt[[1L]]) && !grepl("^[A-Za-z.]", as.character(nxt[[1L]]))) break
    x <- nxt
  }
  list(made = unique(made), unknown = unknown)
}

# What analysis `i` of `a` (flat) reads: its dataset, analysis set, every
# condition on the way (one text) and the columns made on the way (derive,
# add); NULL when its data is made by code
.review_source <- function(x, a, i) {
  ad <- .adata_of(x$analysis_data, a$output_id[i])
  pops <- x$populations
  dcol <- .data_col(a)[i]
  pop_derive <- function(p) .derive_names(pops$derive[pops$population_id %in% p])
  if (!is.na(dcol)) {
    ch <- .adata_chain(ad, dcol)
    if (is.null(ch)) return(NULL)
    rows <- ad[match(ch, ad$data_id), , drop = FALSE]
    if (any(!is.na(rows$code %||% NA))) return(NULL)
    # (the R each row runs after it, `then:`: the columns its mutate() makes;
    # a step that cannot be read leaves the analysis out)
    th <- lapply(rows[["then"]] %||% rep(NA_character_, nrow(rows)), .then_made)
    if (any(vapply(th, function(z) z$unknown, NA))) return(NULL)
    ds <- .adata_dataset(ad, dcol)
    pop <- .adata_pop(ad, dcol)
    wh <- c(rows$where, a$where[i])
    extra <- c(.derive_names(rows$derive), .join_names(rows[["join"]]),
               unlist(lapply(rows$add, .split_bar)), pop_derive(pop),
               unlist(lapply(th, function(z) z$made)))
  } else {
    ds <- a$dataset[i]
    pop <- a$population_id[i]
    if (is.na(ds) && !is.na(pop)) ds <- pops$dataset[match(pop, pops$population_id)]
    wh <- a$where[i]
    extra <- pop_derive(pop)
  }
  wh <- wh[!is.na(wh)]
  # (the R of the dataset itself: read as a data row's)
  dt <- .then_made(x$datasets$then[toupper(x$datasets$dataset) %in% toupper(ds)])
  if (dt$unknown) return(NULL)
  list(dataset = if (is.na(ds)) NA_character_ else toupper(ds),
       population_id = if (is.na(pop)) NA_character_ else pop,
       where = if (!length(wh)) NA_character_ else if (length(wh) == 1L) wh else
         paste0("(", wh, ")", collapse = " & "),
       extra = unique(c(extra, dt$made)))
}

# the plain names of a `|` list (a name, not a tidyselect call)
.bar_names <- function(x) {
  v <- .split_bar(x)
  v[grepl("^[A-Za-z.][A-Za-z0-9._]*$", v)]
}

# A method's kind in the catalog (NA: a function the catalog does not know)
.method_kind <- function(m, keys = tfl_ard_methods()) {
  vapply(m, function(one) {
    k <- .method_key(one, keys)
    if (is.na(k)) NA_character_ else keys$kind[k]
  }, "", USE.NAMES = FALSE)
}

# ---- rules on the ARD definition -------------------------------------------

# A06: a grouping variable also analysed
.rule_a06 <- function(x) {
  a <- .items_by_row(x)
  out <- list()
  for (i in seq_len(nrow(a))) {
    by <- .bar_names(a$by[i])
    st <- .bar_names(a$strata[i] %||% NA)
    v <- .bar_names(a$variables[i])
    for (k in unique(c(intersect(by, v), intersect(st, v), intersect(by, st)))) {
      out[[length(out) + 1L]] <- .rv("A06", a$output_id[i], "analyses",
                                     a$analysis_id[i], if (k %in% by) "by" else "strata",
                                     args = c(paste0(a$analysis_id[i], .row_note(a, i, "by")), k))
    }
  }
  out
}

# A08: statistics of a kind the method does not give (the continuous case
# is tfl_ard_spec()'s error)
.rule_a08 <- function(x) {
  a <- .items_by_row(x)
  st <- tfl_ard_statistics()
  keys <- tfl_ard_methods()
  out <- list()
  for (i in which(!is.na(a$statistics))) {
    kind <- .method_kind(a$method[i], keys)
    if (is.na(kind) || !kind %in% c("categorical", "missing")) next
    bad <- setdiff(.split_bar(a$statistics[i]), st$statistic[st$kind == kind])
    if (length(bad)) {
      out[[length(out) + 1L]] <- .rv("A08", a$output_id[i], "analyses",
                                     a$analysis_id[i], "statistics",
                                     args = c(paste0(a$analysis_id[i], .row_note(a, i, "statistics")),
                                              kind, paste(bad, collapse = ", ")))
    }
  }
  out
}

# the names the ARD program and the ARD use themselves
.ard_own_names <- c("variable", "variable_level", "context", "stat_name",
                    "stat", "stat_label", "stat_fmt", "fmt_fun", "fmt_fn",
                    "warning", "error", "output_id", "analysis_id",
                    "population_id")
.ard_own_name <- function(v) v %in% .ard_own_names | grepl("^group[0-9]+(_level)?$", v)

# A15: a column named as one of the ARD's own; a derived name that is an R
# reserved word (a data_id named as another object is tfl_ard_spec()'s)
.rule_a15 <- function(x) {
  out <- list()
  a <- .items_by_row(x)
  for (i in seq_len(nrow(a))) {
    for (cn in c("by", "strata", "variables")) {
      for (v in .bar_names(a[[cn]][i] %||% NA)) {
        if (.ard_own_name(v)) {
          out[[length(out) + 1L]] <- .rv("A15", a$output_id[i], "analyses",
                                         a$analysis_id[i], cn,
                                         args = c(sprintf("`%s` of %s%s", cn, a$analysis_id[i],
                                                          .row_note(a, i, cn)), v))
        }
      }
    }
  }
  reserved <- c("if", "else", "repeat", "while", "function", "for", "next",
                "break", "TRUE", "FALSE", "NULL", "Inf", "NaN", "NA", "in",
                "NA_integer_", "NA_real_", "NA_character_")
  sheets <- list(populations = "population_id",
                 analysis_data = "data_id")
  for (s in names(sheets)) {
    d <- x[[s]]
    for (i in seq_len(nrow(d))) {
      for (v in .derive_names(d$derive[i])) {
        if (.ard_own_name(v) || v %in% reserved) {
          out[[length(out) + 1L]] <- .rv(
            "A15", if (s == "analysis_data") d$output_id[i] else NA_character_,
            s, .na_or(d[[sheets[[s]]]][i], ""), "derive",
            args = c("a derived column", v))
        }
      }
    }
  }
  out
}

# ---- rules on the table definition -----------------------------------------

# A report's row of a one-row sheet (`tables`): its own, else the default
.review_rows <- function(d, o) {
  if (is.null(d) || !nrow(d)) return(d)
  mine <- d[!is.na(d$output_id) & d$output_id == o, , drop = FALSE]
  if (nrow(mine)) mine else d[is.na(d$output_id), , drop = FALSE]
}

# What a report's analyses have for a table to read: the names the review
# takes as groups and variables.  The one place the table rules ask (T01,
# T02, T04): every by, strata and variables of the items and of the calls
# nested in them (`ards`), the names their `args`, `code` and `post` read,
# the ids of the rows their conditions make (a `post` that sets `variable`
# from the analysis id makes the table's variables of them).  `free`: the
# report's own R changes the data's names in a way the review cannot follow
# (a post that mutates, renames or joins, other than the one that names the
# rows' ids): its rules then say nothing.
.review_have <- function(a) {
  names <- .ard_read_vars(a)
  txt <- unlist(lapply(c("args", "code", "post"), function(cn) a[[cn]]))
  txt <- txt[!is.na(txt) & nzchar(txt)]
  # (a name the code writes as a string: `variable = "FAS"`)
  lit <- unlist(regmatches(txt, gregexpr("\"[^\"]+\"|'[^']+'", txt)))
  names <- c(names, gsub("^.|.$", "", lit))
  # (a column the study's helpers add: the number of events beside the
  # groups, ard_event_count() / hierarchical's `events =`, as a column MEASURE)
  if (any(grepl("ard_event_count|\\bevents\\s*=", txt))) names <- c(names, "MEASURE")
  # (a variable the call makes itself, the methods' `makes` column: km's
  # `probs =` makes `prob`, `times =` makes `time`, SR1511)
  names <- c(names, .review_made_names(a, txt))
  ids <- character()
  by_id <- any(grepl("analysis_id", txt, fixed = TRUE))
  if (by_id) {
    ids <- as.character(a$analysis_id)
    for (cd in a$conditions) {
      if (is.data.frame(cd) && "analysis_id" %in% names(cd)) ids <- c(ids, as.character(cd$analysis_id))
    }
  }
  rest <- gsub("(dplyr::)?(mutate|transmute)\\(\\s*variable\\s*=\\s*\\.env\\$analysis_id\\s*\\)", "", txt)
  free <- any(grepl("\\b(mutate|transmute|rename|summari[sz]e|across|pivot_[a-z]+|bind_rows|[a-z]+_join|reframe)\\b|:=",
                    rest))
  list(names = unique(c(names, ids[!is.na(ids)])), free = free)
}

# The names the methods' `makes` column gives an analysis: the variable of
# each argument the analysis writes (`probs = `) in its args, or its
# calls' (`ards`)
.review_made_names <- function(a, txt) {
  m <- tfl_ard_methods()
  calls <- if (is.list(a$ards)) unlist(a$ards, recursive = FALSE)
  meths <- c(as.character(a$method), vapply(calls, function(e) as.character(e$method %||% NA), ""))
  all_txt <- c(txt, unlist(lapply(calls, function(e) e$args)))
  out <- character()
  for (k in unique(meths[!is.na(meths)])) {
    mk <- .makes_parse(.method_makes(m, k))
    for (arg in names(mk)) {
      if (any(grepl(paste0("(^|[^A-Za-z0-9_.])", arg, "\\s*="), all_txt))) out <- c(out, mk[[arg]])
    }
  }
  out
}

# A method's `makes` (SR1511): the catalog in use has it, or else the series'
# shipped file does, for a method the catalog (a study's own copy made before
# the column) still has as shipped, the same call
.method_makes <- function(m, k) {
  i <- match(k, m$method)
  if (is.na(i)) return("")
  own <- if ("makes" %in% names(m)) m$makes[i] else ""
  if (!is.na(own) && nzchar(own)) return(own)
  shipped <- .shipped_methods()
  j <- match(k, shipped$method)
  if (!is.na(j) && "makes" %in% names(shipped) && identical(shipped$call[j], m$call[i])) {
    return(shipped$makes[j] %||% "")
  }
  ""
}

# The ARD methods the installed series ships, read once a session; NULL-like
# empty table when they cannot be read
.shipped_methods_memo <- new.env(parent = emptyenv())
.shipped_methods <- function() {
  if (is.null(.shipped_methods_memo$m)) {
    .shipped_methods_memo$m <- tryCatch({
      d <- tfl_read_ard_methods(file.path(tfl_series_dir("tflspec_v1"), "ard_methods.yml"))
      d[] <- lapply(d, function(v) ifelse(is.na(v), "", v))
      d
    }, error = function(e) data.frame(method = character(), call = character(), makes = character()))
  }
  .shipped_methods_memo$m
}

# The names a report's template writes in its own text (SR1510): every key
# and word of the template's definition, its `extends:` chain folded, whether
# the block that writes it is on or not.  `tpl_of`: the table of the reports'
# templates (`output_id`, `template`); NULL, or a template that cannot be
# read: none, every row is judged
.review_template_names <- function(tpl_of, o) {
  if (!is.data.frame(tpl_of) || !all(c("output_id", "template") %in% names(tpl_of))) return(character())
  nm <- tpl_of$template[tpl_of$output_id %in% o]
  nm <- nm[!is.na(nm) & nzchar(nm)]
  if (!length(nm)) return(character())
  dir <- attr(tpl_of, "study_dir")
  def <- tryCatch(.template_read(nm[1L], dir), error = function(e) NULL)
  if (is.null(def)) def <- tryCatch(.template_read(nm[1L]), error = function(e) NULL)
  if (is.null(def)) return(character())
  # (the parameters' descriptions are prose, not names the template writes:
  # of a parameter only its default is)
  def$params <- lapply(def$params, function(p) p[["default"]])
  out <- character()
  walk <- function(z) {
    if (is.list(z)) {
      out <<- c(out, names(z))
      for (e in z) walk(e)
    } else if (is.character(z)) {
      # (and the `{name}` a text holds: a row's label `{USUBJID}`)
      out <<- c(out, z, unlist(regmatches(z, gregexpr("(?<=\\{)[A-Za-z.][A-Za-z0-9._]*(?=\\})", z, perl = TRUE))))
    }
  }
  walk(unclass(def))
  out <- unique(out[!is.na(out) & grepl("^[A-Za-z_.][A-Za-z0-9_.]*$", out)])
  out
}

# The column and row keys of a table's plan as the program writes it; the
# plan could not be read (`unreadable`) when the sheets do not make one
.review_plan_roles <- function(sp, o, tb) {
  its <- if (inherits(sp, "tfl_table_spec")) {
    tryCatch(.plan_content_from_sheets(sp, o), error = function(e) NULL)
  }
  keys <- function(role) {
    v <- NULL
    for (it in its) if (.card_is_head(it$fn, "table") && !is.null(it$args[[role]])) v <- it$args[[role]]
    if (is.null(v)) .role_keys(tb[[role]][1L]) else
      .role_keys(paste(vapply(v, function(z) paste(as.character(unlist(z)), collapse = " | "), ""), collapse = " | "))
  }
  # (a plan_cells() the sheets could not hold, in content_more, is cells too)
  has_cells <- any(vapply(its, function(it) .card_has_editor(it$fn, "cells"), NA))
  list(cols = keys("cols"), rows = keys("rows"), cells = has_cells,
       unreadable = is.null(its))
}

# The names a cells row's `variable` holds that are kinds of cells, not
# variables: plan_cells()'s own kinds and every method the catalog has
# (`hierarchical_count`, `mean_ci`, `tabulate` ...).  The one list the table
# rules and the ARD-read rules leave out.
.review_kind_names <- function() {
  # (and the cards functions' short names a cells row may stand for, and
  # plan_compare()'s comparison)
  unique(c(.cells_kinds, as.character(tfl_ard_methods()$method),
           "tabulate", "summary", "risk_diff"))
}

# the keys a `cols` / `rows` role list names (`group1 = AEBODSYS`)
.role_keys <- function(x) {
  k <- trimws(sub("^.*=", "", .split_bar(x)))
  setdiff(k[nzchar(k)], c("variable", "label", "variable_level", "context",
                          "stat_name"))
}

# The table rules, report by report
.rules_table <- function(sp, x, tpl_of = NULL) {
  a_all <- if (!is.null(x)) .review_flat(.items_by_row(x)) else NULL
  ids <- .ard_first_seen(c(sp$tables$output_id, sp$cells$output_id,
                           sp$variables$output_id, sp$digits$output_id,
                           a_all$output_id))
  st <- tfl_ard_statistics()
  keys <- tfl_ard_methods()
  kind_stats <- function(k) st$statistic[st$kind == k]
  result_stats <- kind_stats("result")
  out <- list()
  add <- function(r) out[[length(out) + 1L]] <<- r
  # (the table spec as its object, made once for every report's plan)
  sp_obj <- NULL
  sp_of <- function() {
    if (is.null(sp_obj)) sp_obj <<- if (inherits(sp, "tfl_table_spec")) sp else
      tryCatch(tfl_table_spec(sp), error = function(e) NA)
    sp_obj
  }
  for (o in ids) {
    a <- if (is.null(a_all)) NULL else a_all[a_all$output_id == o, , drop = FALSE]
    has_a <- !is.null(a) && nrow(a) > 0L
    tb <- .review_rows(sp$tables, o)
    # a table report: its own tables row, or analyses
    is_table <- has_a || any(sp$tables$output_id %in% o)
    if (!is_table) next
    cells_own <- sp$cells[sp$cells$output_id %in% o, , drop = FALSE]
    cells_def <- sp$cells[is.na(sp$cells$output_id), , drop = FALSE]
    # the table's plan as the program writes it (its sheets' rows, the
    # defaults and the content_more a sheet cell cannot hold): the column
    # and row keys the review reads are its, not the `cols` cell's alone
    # (read when a rule needs it: a table whose sheets say it all is not
    # made into a plan)
    plan_kept <- NULL
    plan_of <- function() {
      if (is.null(plan_kept)) plan_kept <<- .review_plan_roles(sp_of(), o, tb)
      plan_kept
    }
    more <- nrow(tb) > 0L && "content_more" %in% names(tb) && !is.na(tb$content_more[1L])
    # a table whose content is the report's own R code (the report sheet's
    # `content_code`): the sheets hold no plan, and a rule that cannot see
    # says nothing (T09, T10)
    own_code <- is.data.frame(sp$report) && "content_code" %in% names(sp$report) &&
      any(!is.na(sp$report$content_code[sp$report$output_id %in% o]) &
            nzchar(trimws(sp$report$content_code[sp$report$output_id %in% o])))
    # T09: no column key
    if (!own_code && (!nrow(tb) || is.na(tb$cols[1L]))) {
      # (a plan the sheets cannot make, with its content_more unread: silent)
      if (!nrow(tb) || !(length(plan_of()$cols) || (isTRUE(plan_of()$unreadable) && more))) {
        add(.rv("T09", o, "tables", "", "cols", args = o))
      }
    }
    # T10: analyses but no cells row that applies
    if (has_a && !own_code && !nrow(cells_own) && !nrow(cells_def) && !plan_of()$cells) {
      add(.rv("T10", o, "cells", "", "", args = o))
    }
    if (!has_a) next
    kinds <- .method_kind(a$method, keys)
    # what the review cannot see into: code of one's own, a function the
    # catalog does not know
    have <- .review_have(a)
    opaque <- any(is.na(kinds)) || any(a$method %in% "custom") || have$free
    # (what the report's analyses group by and analyse, as the program has
    # it: the nested calls, the conditions' ids, the names a post names)
    seen_names <- have$names
    # (the names the report's template writes itself, SR1510)
    tpl_own <- .review_template_names(tpl_of, o)
    asked <- unique(unlist(lapply(a$statistics, .split_bar)))
    # T01: a column / row key no analysis groups by or analyses
    if (!opaque && nrow(tb)) {
      for (role in c("cols", "rows")) {
        role_keys <- if (more) plan_of()[[role]] else .role_keys(tb[[role]][1L])
        for (k in setdiff(role_keys, seen_names)) {
          # (a key that is the template's own, or whose `{name}`s are: a
          # subject's row from a data row, `~ "{USUBJID}"`)
          kn <- unlist(regmatches(k, gregexpr("(?<=\\{)[A-Za-z.][A-Za-z0-9._]*(?=\\})", k, perl = TRUE)))
          if (k %in% tpl_own || (length(kn) && all(kn %in% tpl_own))) next
          add(.rv("T01", o, "tables", "", role, args = c(role, k, o)))
        }
      }
    }
    if (!opaque) {
      # T02: a variables row for a variable not analysed nor grouped by
      vr <- sp$variables[sp$variables$output_id %in% o, , drop = FALSE]
      for (v in setdiff(vr$variable, c(seen_names, tpl_own))) {
        add(.rv("T02", o, "variables", v, "variable", args = c(v, o)))
      }
      # T04: cells rows for a variable the report has no analysis of
      cv <- setdiff(stats::na.omit(unique(cells_own$variable)),
                    .review_kind_names())
      for (v in setdiff(cv, c(seen_names, tpl_own))) {
        i <- which(cells_own$variable %in% v)[1L]
        add(.rv("T04", o, "cells", .cells_key(cells_own, i), "variable",
                args = c(v, o)))
      }
    }
    # T03: a statistic of the other kind (when the report's ARD is there,
    # the study review drops it: T06 says what it really has, D11)
    a_vars <- lapply(a$variables, .bar_names)
    analyses_of <- function(v) vapply(a_vars, function(z) v %in% z, NA)
    var_kind <- function(v) {
      k <- unique(kinds[analyses_of(v)])
      k[!is.na(k)]
    }
    for (i in seq_len(nrow(cells_own))) {
      v <- cells_own$variable[i]
      vk <- if (is.na(v)) unique(stats::na.omit(kinds[kinds != "none"])) else
        if (v %in% c("continuous", "categorical", "missing")) v else var_kind(v)
      vk <- setdiff(vk, "none")
      if (length(vk) != 1L) next
      own <- kind_stats(vk)
      # what the variable's analyses ask for by name is theirs
      # (a kind's cells: what the analyses of that kind ask for, not every
      # analysis's: a continuous analysis asking `mean` does not excuse it
      # in a categorical template)
      mine <- if (is.na(v)) asked else if (v %in% c("continuous", "categorical", "missing")) {
        unlist(lapply(a$statistics[kinds %in% v], .split_bar))
      } else unlist(lapply(a$statistics[analyses_of(v)], .split_bar))
      other <- setdiff(unlist(lapply(setdiff(c("continuous", "categorical",
                                               "missing"), vk), kind_stats)),
                       c(own, result_stats, mine))
      for (s in intersect(.template_stats(cells_own$template[i]), other)) {
        add(.rv("T03", o, "cells", .cells_key(cells_own, i), "template",
                args = c(if (is.na(v)) o else v, s,
                         st$kind[match(s, st$statistic)], vk)))
      }
    }
  }
  out
}

# the statistics a template reads ({mean}, {n:d})
.template_stats <- function(tpl) {
  tpl <- tpl[!is.na(tpl)]
  tok <- unlist(regmatches(tpl, gregexpr("\\{[^{}]+\\}", tpl)))
  unique(sub("[:}].*$", "", sub("^\\{", "", tok)))
}

.cells_key <- function(d, i) {
  paste(vapply(c("variable", "context", "row"), function(k) .na_or(d[[k]][i], ""), ""),
        collapse = " / ")
}

# What a table reads that an ARD does not have: the column and row keys
# that are neither a group nor a variable of it, the variables the cells
# are written for that it does not analyse, the statistics the templates
# read that it does not have (each once, at the first cells row reading
# it).  tfl_check_ard()'s three rules, and the review's T07 / T06: one
# row each, `check` (cols, rows, cells, statistics), `message`, `sheet`,
# `row`, `field`.
.ard_read_problems <- function(tb, ce, have_vars, have_groups, have_stats) {
  rows <- list()
  # the message is the template with its values (kept apart for a review)
  add <- function(check, template, args, sheet, row, field) {
    rows[[length(rows) + 1L]] <<- list(
      check = check, message = do.call(sprintf, c(list(template), as.list(args))),
      sheet = sheet, row = row, field = field, template = template, args = args)
  }
  if (NROW(tb)) {
    for (role in intersect(c("cols", "rows"), names(tb))) {
      for (k in .role_keys(tb[[role]][1L])) {
        if (!k %in% c(have_groups, have_vars)) {
          add(role, .review_templates[["ard_key"]], c(role, k), "tables", "", role)
        }
      }
    }
  }
  if (NROW(ce)) {
    vv <- setdiff(stats::na.omit(unique(ce$variable)),
                  .review_kind_names())
    for (v in setdiff(vv, have_vars)) {
      add("cells", .review_templates[["ard_cells_var"]], v,
          "cells", .cells_key(ce, which(ce$variable %in% v)[1L]), "variable")
    }
    for (s in setdiff(.template_stats(ce$template), have_stats)) {
      i <- which(vapply(ce$template, function(t) s %in% .template_stats(t), NA))[1L]
      add("statistics", .review_templates[["ard_stat"]], s,
          "cells", .cells_key(ce, i), "template")
    }
  }
  col <- function(nm) vapply(rows, function(r) as.character(r[[nm]]), "")
  out <- data.frame(check = col("check"), message = col("message"),
                    sheet = col("sheet"), row = col("row"), field = col("field"),
                    template = col("template"), stringsAsFactors = FALSE)
  out$args <- lapply(rows, `[[`, "args")
  out
}

# C01: a code list of a variable the report does not read
.rule_c01 <- function(sp, x) {
  cl <- sp$codelists
  if (!nrow(cl)) return(list())
  a <- .items_by_row(x)
  out <- list()
  for (o in unique(stats::na.omit(cl$output_id))) {
    ao <- a[a$output_id %in% o, , drop = FALSE]
    # a report whose ARD is not made here (a figure, a listing, an ARD taken
    # in): its code lists are read by code the review does not see
    if (!nrow(ao) || any(ao$method %in% "custom") ||
        any(is.na(.method_kind(ao$method)))) next
    read <- .ard_read_vars(.review_flat(ao))
    tb <- .review_rows(sp$tables, o)
    keys <- if (NROW(tb)) c(.role_keys(tb$cols[1L]), .role_keys(tb$rows[1L]))
    for (v in setdiff(unique(cl$variable[cl$output_id %in% o]), c(read, keys))) {
      out[[length(out) + 1L]] <- .rv("C01", o, "codelists", v, "variable",
                                     args = c(v, o))
    }
  }
  out
}
