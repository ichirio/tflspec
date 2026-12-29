# ============================================================================
#  The analysis data: named data an analysis reads (sheet `analysis_data`)
# ============================================================================
#
#  A row makes one data, under its `data_id` -- the object's name in the ARD
#  program too: from a dataset or another analysis data of the report (made
#  first, whatever the order they are written in: .adata_order()), the subjects
#  of a population (or of an analysis data: `subjects_in`, the subjects a
#  report's own analysis set kept), the records a condition keeps, columns
#  of the population's (or that data's) added by the subject key, columns
#  derived (the code lists made factors of them too), the columns kept, and
#  one row for each set of values of some columns (a denominator per
#  subject and phase).  In that order; then `then`, R piped onto the end of
#  the data (several steps in one pipe; anything R does).  Or, when the
#  columns cannot say it,
#  `code`: R that makes the data itself (the program's objects in reach:
#  the datasets, pop_<population>, the other analysis data), the other
#  columns but `from` left blank.  An analysis names one in `data` (instead of `dataset` /
#  `population_id`) and may name one as its `denominator`.  The analysis
#  data is a report's (`output_id`): its name means one thing in that
#  report, and another report may give the same name another meaning (an
#  adsl_sub of a Phase I table and of a Phase II table).  A report's rows
#  name only its own rows and the study's datasets.
# ============================================================================

# the sheet, in shape (none: no rows)
.adata_sheet <- function(x) {
  d <- x$analysis_data
  if (is.null(d)) d <- data.frame()
  # (normalized once while the sheet is the same: every report's
  # fingerprint and check asks for it as a study opens)
  .adata_kept("sheet", d, .adata_sheet_made)
}
.adata_sheet_made <- function(d) {
  out <- .normalize_ard_sheet(d, "analysis_data")
  # (a `where` list, YAML in its cell: the one condition, R/data_rows.R)
  if (nrow(out)) out$where <- .where_cells_joined(out$where)
  # (`subjects_in: none`, the key's fixed value, keeps all: blank -- unless
  # the report has a row of that name, #927)
  if (nrow(out) && !is.null(out$subjects_in)) {
    none <- out$subjects_in %in% "none" &
      !paste(out$output_id, "none") %in% paste(out$output_id, out$data_id)
    out$subjects_in[none] <- NA_character_
  }
  if (nrow(out) > 1L) out <- out[.adata_order(out)$order, , drop = FALSE]
  out
}
.adata_memo <- new.env(parent = emptyenv())

# `make(d)`, kept under `what` for the last sheets asked for: a check asks for
# the sheet as given and as it is in shape, in turn
.adata_kept <- function(what, d, make) {
  for (e in .adata_memo[[what]]) if (identical(e$raw, d)) return(e$out)
  out <- make(d)
  .adata_memo[[what]] <- c(list(list(raw = d, out = out)), utils::head(.adata_memo[[what]], 3L))
  out
}

# The order the data rows are made in: a row after those of its report it
# reads (`from`, `subjects_in`, `join`, the names in its `code` and `then`),
# the order as written otherwise.  `circle`: the reports whose rows read each
# other in a circle, each with the rows' names (left in the order as written)
.adata_order <- function(ad) .adata_kept("order", ad, .adata_order_made)
.adata_order_made <- function(ad) {
  circle <- list()
  order <- seq_len(nrow(ad))
  for (o in unique(stats::na.omit(ad$output_id))) {
    rows <- which(ad$output_id == o)
    ids <- ad$data_id[rows]
    if (anyNA(ids) || anyDuplicated(ids)) next
    reads <- lapply(rows, function(i) {
      d <- ad[i, , drop = FALSE]
      # (R of its own names itself, or an object it makes: not another row)
      own <- c(d$data_id, .code_makes(c(d$code, d$then)))
      match(intersect(c(d$from, d$subjects_in, .adata_joined(d, d$data_id),
                        setdiff(.adata_code_reads(ad[rows, , drop = FALSE], d$data_id), own)), ids), ids)
    })
    done <- integer()
    left <- seq_along(rows)
    while (length(left)) {
      k <- left[vapply(left, function(i) all(reads[[i]] %in% done), NA)][1L]
      if (is.na(k)) break
      done <- c(done, k)
      left <- setdiff(left, k)
    }
    if (length(left)) {
      # (the circle itself, not the rows that read one of it)
      at <- left[1L]
      while (!anyDuplicated(at)) at <- c(at, intersect(reads[[at[length(at)]]], left)[1L])
      circle[[o]] <- ids[at[seq(match(at[length(at)], at), length(at))]]
      next
    }
    if (is.unsorted(done)) order[rows] <- rows[done]
  }
  list(order = order, circle = circle)
}

# A report's data rows (its `data:` list) in that order
.data_rows_ordered <- function(rows) {
  if (length(rows) < 2L || !is.null(names(rows)) || !all(vapply(rows, is.list, NA))) return(rows)
  cell <- function(r, k) {
    v <- if (inherits(r[[k]], "tfl_unset")) NULL else as.character(unlist(r[[k]]))
    if (length(v)) paste(v, collapse = "\n") else NA_character_
  }
  keys <- c(data_id = "id", from = "from", subjects_in = "subjects_in", join = "join", code = "code", then = "then")
  ad <- as.data.frame(lapply(keys, function(k) vapply(rows, cell, "", k)))
  ad$output_id <- "report"
  rows[.adata_order(ad)$order]
}

# The names R text assigns (`x <- ...`, `x = ...`)
.code_makes <- function(text) {
  out <- character()
  walk <- function(e) {
    if (!is.call(e)) return()
    if (length(e) == 3L && (identical(e[[1L]], as.name("<-")) || identical(e[[1L]], as.name("="))) && is.name(e[[2L]]))
      out <<- c(out, as.character(e[[2L]]))
    for (z in as.list(e)) if (!missing(z)) walk(z)
  }
  for (t in text[!is.na(text)]) for (e in tryCatch(as.list(parse(text = t, keep.source = FALSE)), error = function(e) list())) walk(e)
  out
}

# The subjects of a records row with no `subjects_in` (spec 1-10-3-1
# SR0237), on the sheet as written (.ard_spec_shaped(): before `none` is
# made blank): the report's subject-level row adsl_sub when a row above has
# that id; not a row of a population or of the subject-level data (ADSL:
# a subject row, as adsl_all), of code (it makes its data itself), of a
# data above (it has that data's subjects already), nor adsl_sub itself
.adata_subjects_in_default <- function(out) {
  sid <- "adsl_sub"
  na <- function(cn) {
    v <- out[[cn]]
    if (is.null(v)) rep(TRUE, nrow(out)) else is.na(v) | !nzchar(trimws(as.character(v)))
  }
  blank <- na("subjects_in") & na("population_id") & na("code") & !out$data_id %in% sid &
    !toupper(out$from) %in% .subject_data()
  for (i in which(blank)) {
    rows <- which(out$output_id %in% out$output_id[i])
    above <- out$data_id[rows[rows < i]]
    if (sid %in% above && !out$from[i] %in% out$data_id[rows]) out$subjects_in[i] <- sid
  }
  out
}

# a report's rows of the sheet
.adata_of <- function(ad, output_id) {
  ad[!is.na(ad$output_id) & ad$output_id %in% output_id, , drop = FALSE]
}

# an analyses sheet's `data` column (blank when it has none)
.data_col <- function(a) a$data %||% rep(NA_character_, nrow(a))

# Each condition row's data (SR0944): its own `data`, else the item's
.cond_row_data <- function(cd, item_data) {
  v <- if ("data" %in% names(cd)) as.character(unlist(cd$data)) else rep(NA_character_, nrow(cd))
  ifelse(is.na(v) | !nzchar(trimws(v)), item_data, trimws(v))
}

# The data an item's condition rows run on (SR0944), the item's own when a
# row gives none; NULL for an item without condition rows
.item_cond_data <- function(r) {
  cd <- if (!is.null(r$conditions)) .item_conditions(r)
  if (is.null(cd)) return(NULL)
  unique(.cond_row_data(cd, .data_col(r)))
}

# The analysis data the analyses `a` read: each one's `data`, or, for an
# item whose condition rows give their own (SR0944), the data those rows
# run on -- the item's `data` only when a row runs on it
.items_data <- function(a) {
  if (!nrow(a)) return(character())
  dcol <- .data_col(a)
  if (is.null(a$conditions)) return(dcol)
  unlist(lapply(seq_len(nrow(a)), function(i) {
    cd <- .item_cond_data(a[i, , drop = FALSE])
    if (is.null(cd)) dcol[i] else cd
  }))
}

# A name the ARD program gives no other object: R's, starting with a
# lower-case letter
.adata_name_ok <- function(id) {
  grepl("^[a-z][a-z0-9_.]*$", id) & make.names(id) == id
}

# The rows a data is made from, from the first to itself (its `from`
# followed while it names an analysis data), or NULL when one is missing or
# they go round
.adata_chain <- function(ad, id) {
  out <- character()
  while (!is.na(id) && id %in% ad$data_id) {
    if (id %in% out) return(NULL)
    out <- c(id, out)
    id <- ad$from[match(id, ad$data_id)]
  }
  if (!length(out)) NULL else out
}

# The analysis set of a data: its own population, else that of the data
# whose subjects it keeps, else the nearest above it (NA when none)
.adata_pop <- function(ad, id, seen = character()) {
  for (d in rev(.adata_chain(ad, id))) {
    i <- match(d, ad$data_id)
    p <- ad$population_id[i]
    if (!is.na(p)) return(p)
    s <- ad$subjects_in[i] %||% NA
    if (!is.na(s) && !s %in% c(seen, d)) return(.adata_pop(ad, s, c(seen, d)))
  }
  NA_character_
}

# The analysis data whose subjects an analysis data keeps (`subjects_in`; the
# nearest one, from the data itself up the rows it is made from), or NULL
# when none: the report's analysis set as it counts them, a subset applied
.adata_subjects_of <- function(ad, id) {
  if (is.null(ad) || length(id) != 1L || is.na(id)) return(NULL)
  for (d in rev(.adata_chain(ad, id))) {
    s <- ad$subjects_in[match(d, ad$data_id)] %||% NA
    if (!is.na(s)) return(s)
  }
  NULL
}

# The data a row's `add` takes its columns from: the data whose subjects it
# keeps, else its analysis set's (`pop_<id>`); NA when none
.adata_add_from <- function(ad, id) {
  for (d in rev(.adata_chain(ad, id))) {
    i <- match(d, ad$data_id)
    if (!is.na(ad$subjects_in[i] %||% NA)) return(ad$subjects_in[i])
    if (!is.na(ad$population_id[i])) return(paste0("pop_", .r_name(ad$population_id[i])))
  }
  NA_character_
}

# The columns the subjects of `.adata_add_from()` are kept by: the
# `subjects_by` of the row whose `subjects_in` that is (spec 1-10-3-2), else
# the subject key `subj`
.adata_subjects_by <- function(ad, id, subj) {
  for (d in rev(.adata_chain(ad, id))) {
    i <- match(d, ad$data_id)
    if (!is.na(ad$subjects_in[i] %||% NA)) {
      by <- .split_bar(ad$subjects_by[i] %||% NA)
      return(if (length(by)) by else subj)
    }
    if (!is.na(ad$population_id[i])) return(subj)
  }
  subj
}

# Is the data row `id` one row a subject by how it is made: from the subjects'
# dataset (a step of its own only changes columns, or the program checks one
# row a group), or with a `distinct` whose columns the groups `by` tell apart?
# Not known (its own R, records): FALSE.  (A `join` never gives a second row:
# the program stops on one, .join_steps())
.adata_one_row <- function(ad, id, subj, by = character()) {
  ch <- .adata_chain(ad, id)
  rows <- ad[match(ch, ad$data_id), , drop = FALSE]
  if (!nrow(rows) || !all(is.na(rows$code %||% NA))) return(FALSE)
  own <- vapply(ch, function(d) {
    st <- .then_steps(ad$then[match(d, ad$data_id)] %||% NA)
    .own_groups_step(ad[ad$data_id %in% d, , drop = FALSE], d) && !all(vapply(st, .only_mutate, NA)) &&
      is.na(ad$population_id[match(d, ad$data_id)])
  }, NA)
  if (any(own)) return(FALSE)
  if (toupper(rows$from[1L]) %in% .subject_data()) return(TRUE)
  any(vapply(lapply(rows$distinct %||% NA, .split_bar), function(v)
    length(v) > 0L && subj %in% v && all(v %in% c(subj, by)), NA))
}

# Is the data the item `r` reads one row a subject (.adata_one_row(); an item
# with no data row: its dataset, or its analysis set's, is the subjects')?
.item_one_row <- function(x, r, subj, by = character()) {
  d <- .data_col(r)
  if (!is.na(d)) return(.adata_one_row(x$analysis_data, d, subj, by))
  ds <- .analysis_ds(x, r)
  if (is.null(ds)) .pop_one_row(x, r$population_id) else toupper(ds) %in% .subject_data()
}

# Is the analysis set `pid` of the subjects' dataset (one row a subject)?
.pop_one_row <- function(x, pid) {
  toupper(x$populations$dataset[match(pid, x$populations$population_id)]) %in% .subject_data()
}

# The subjects of the data `id`, each once in each group of `by` (those it
# has), as the program writes it
.adata_distinct <- function(id, subj, by = character()) {
  v <- unique(c(subj, by))
  .cl("dplyr::distinct", list(id, if (length(v) == 1L) v else
    sprintf("dplyr::pick(dplyr::any_of(%s))", .lay(.c_str(v), width = Inf))))
}

# The dataset a data is first made from
.adata_dataset <- function(ad, id) {
  ch <- .adata_chain(ad, id)
  if (is.null(ch)) return(NA_character_)
  ad$from[match(ch[1L], ad$data_id)]
}

# The analysis data the analyses `a` read (`data`, a `denominator`), with
# the rows they are made from, in the sheet's order
.adata_used <- function(ad, a) {
  if (!nrow(ad)) return(character())
  ids <- intersect(c(.items_data(a), a$denominator %||% character()), ad$data_id)
  # with the data whose subjects they keep (and theirs)
  all <- character()
  while (length(new <- setdiff(unique(unlist(lapply(ids, function(id)
    .adata_chain(ad, id)))), all))) {
    all <- c(all, new)
    ids <- intersect(c(stats::na.omit(ad$subjects_in[match(new, ad$data_id)]),
                       .adata_joined(ad, new), .adata_code_reads(ad, new)), ad$data_id)
  }
  ad$data_id[ad$data_id %in% all]
}

# The analysis data the code of the rows `ids` reads by name (a data made
# by `code` may read another of its report's: a template's subset set)
.adata_code_reads <- function(ad, ids) {
  code <- c(ad$code[match(ids, ad$data_id)] %||% NA,
            ad$then[match(ids, ad$data_id)] %||% NA)
  code <- code[!is.na(code)]
  if (!length(code)) return(character())
  unique(unlist(lapply(code, function(x) {
    intersect(tryCatch(all.names(parse(text = x, keep.source = FALSE)),
                       error = function(e) character()), ad$data_id)
  })))
}

# A row's condition that is the template's and the report's together
# (`# condition of ...` before each, SR1379): after the filter, the message
# that no record meets them all, naming each condition and whose it is.  NULL
# for a condition of one origin
.where_none_step <- function(whr, id) {
  if (!grepl("^# condition of ", whr)) return(NULL)
  parts <- strsplit(sub("^# condition of ", "", whr), "\n# condition of ")[[1L]]
  say <- vapply(parts, function(p) {
    o <- sub("\n.*$", "", p)
    cnd <- trimws(sub(" *&\\s*$", "", trimws(sub("^[^\n]*\n", "", p))))
    sprintf("%s: %s", o, gsub("\\s+", " ", cnd))
  }, "", USE.NAMES = FALSE)
  msg <- sprintf("Data row %s: no record meets all the conditions (%s).", id, paste(say, collapse = "; "))
  sprintf("say_no_records(%s)", deparse(msg))
}

# The pieces of a `then` (R text): its steps at the top-level `|>`s, each
# one a step of the data's pipe (the text itself when it does not split)
.then_steps <- function(x) {
  if (is.null(x) || !length(x) || is.na(x) || !nzchar(trimws(x))) return(character())
  ch <- strsplit(x, "", fixed = TRUE)[[1L]]
  n <- length(ch)
  depth <- 0L
  quote <- ""
  cut <- integer()
  i <- 1L
  while (i <= n) {
    c <- ch[i]
    if (nzchar(quote)) {
      if (c == "\\") i <- i + 1L else if (c == quote) quote <- ""
    } else if (c %in% c("\"", "'", "`")) {
      quote <- c
    } else if (c == "#") {
      # a comment: to the end of its line
      while (i < n && ch[i + 1L] != "\n") i <- i + 1L
    } else if (c %in% c("(", "[", "{")) {
      depth <- depth + 1L
    } else if (c %in% c(")", "]", "}")) {
      depth <- max(0L, depth - 1L)
    } else if (c == "|" && depth == 0L && i < n && ch[i + 1L] == ">") {
      cut <- c(cut, i)
      i <- i + 1L
    }
    i <- i + 1L
  }
  from <- c(1L, cut + 2L)
  to <- c(cut - 1L, n)
  out <- trimws(vapply(seq_along(from), function(k)
    if (to[k] >= from[k]) paste(ch[from[k]:to[k]], collapse = "") else "", ""))
  out[nzchar(out)]
}

# The problems of the sheet and of the analyses' `data`, as rows
# (.spec_problems_keyed()'s)
.adata_problems <- function(x, a) {
  ad <- .adata_sheet(x)
  pr <- list(.spec_problems_empty())
  # a row of the sheet's, and an analysis's
  add_d <- function(i, field, message) {
    pr[[length(pr) + 1L]] <<- .spec_problem(message, "analysis_data",
      ad$output_id[i], if (is.na(ad$data_id[i])) "" else ad$data_id[i], field)
  }
  add_a <- function(i, field, message) {
    pr[[length(pr) + 1L]] <<- .ard_problem(a, i, field, message)
  }
  tag <- function(i) sprintf("analysis_data %s%s",
    if (is.na(ad$output_id[i])) "" else paste0(ad$output_id[i], " / "),
    if (is.na(ad$data_id[i])) sprintf("row %d", i) else ad$data_id[i])
  pops <- x$populations$population_id
  dss <- x$datasets$dataset
  # the names the program gives other objects
  taken <- c(.r_name(dss), paste0("pop_", .r_name(pops)),
             "data", "population", "ard", "ards", "status")
  # an analysis data is a report's: each row names its report, and the
  # rows above it are those of the same report
  for (i in which(is.na(ad$output_id))) {
    add_d(i, "output_id", sprintf(paste(
      "%s: `output_id` is blank -- an analysis data is a report's (one made",
      "before tflspec 0.0.24.9055 is the study's: give its rows their report)"),
      tag(i)))
  }
  circles <- .adata_order(ad)$circle
  for (o in unique(stats::na.omit(ad$output_id))) {
  rows <- which(ad$output_id == o)
  ad_o <- ad[rows, , drop = FALSE]
  # rows that read each other: said once, with their names (nothing more is said
  # of what they read)
  round <- circles[[o]]
  if (length(round)) {
    add_d(rows[match(round[1L], ad_o$data_id)], "from", sprintf(paste(
      "%s: the analysis data read each other in a circle (%s): make one of them",
      "from something else"), o, paste(round, collapse = " reads ")))
  }
  for (k in seq_along(rows)) {
    i <- rows[k]
    above <- if (length(round)) ad_o$data_id else ad$data_id[rows[seq_len(k - 1L)]]
    id <- ad$data_id[i]
    if (is.na(id)) {
      add_d(i, "data_id", sprintf("%s: `data_id` is blank", tag(i)))
      next
    }
    # (the report's one name check, R/object_list.R)
    np <- .obj_name_problem(id, "data", others = taken)
    if (identical(np, "rule")) {
      add_d(i, "data_id", sprintf(paste(
        "%s: `data_id` is the data's name in the ARD program -- a lower-case",
        "letter first, then letters, digits, _ or ."), tag(i)))
    } else if (!is.na(np)) {
      add_d(i, "data_id", sprintf(
        "%s: `data_id` is the name of another object of the ARD program (a dataset, pop_<population>, data, population, ard ...)",
        tag(i)))
    }
    if (id %in% ad$data_id[rows[seq_len(k - 1L)]]) {
      add_d(i, "data_id", sprintf("%s: `data_id` repeated in the report", tag(i)))
    }
    from <- ad$from[i]
    if (is.na(from)) {
      add_d(i, "from", sprintf("%s: `from` is blank (a dataset, or an analysis data of the report)", tag(i)))
    } else if (!from %in% c(dss, above)) {
      near <- .near_name(from, c(dss, above))
      add_d(i, "from", sprintf(
        "%s: `from` %s is neither a dataset of the study nor an analysis data of the report (datasets: %s).%s",
        tag(i), from, paste(dss, collapse = ", "),
        if (!is.na(near)) sprintf(" Did you mean `%s`?", near) else ""))
    }
    p <- ad$population_id[i]
    if (!is.na(p) && !p %in% pops) {
      add_d(i, "population_id", sprintf("%s: population %s is not in `populations`", tag(i), p))
    }
    # each derive piece `name = expression`, as R reads it (a `|` of R's own
    # inside parentheses is not a separator): the walker's reading and words
    # (R/check_spec_r_parse.R), as for `then`, `code` and `where` below
    m <- .r_ard_problem(ad$derive[i] %||% NA, "derive")
    if (!is.null(m)) add_d(i, "derive", sprintf("%s: `derive` %s", tag(i), m))
    # `arrange`: each element a column, -column (descending) or desc(column)
    for (piece in .split_bar(ad$arrange[i] %||% NA)) {
      if (!grepl(.arrange_re, piece)) {
        add_d(i, "arrange", sprintf(
          "%s: `arrange` element %s is not a column, -column or desc(column)",
          tag(i), sQuote(piece, FALSE)))
      }
    }
    # `then`: R, piped onto the end of the data
    m <- .r_ard_problem(ad$then[i] %||% NA, "then")
    if (!is.null(m)) add_d(i, "then", sprintf("%s: `then` %s", tag(i), m))
    s <- ad$subjects_in[i]
    if (!is.na(s)) {
      if (!s %in% above) {
        add_d(i, "subjects_in", sprintf(
          "%s: `subjects_in` %s is not an analysis data of the report", tag(i), s))
      }
      if (!is.na(p)) {
        add_d(i, "subjects_in", sprintf(paste(
          "%s: the subjects are a population's (`population_id`) or an",
          "analysis data's (`subjects_in`); not both"), tag(i)))
      }
    }
    # `subjects_by`: the columns the subjects of `subjects_in` are kept by
    # (spec 1-10-3-2)
    sby <- .split_bar(ad$subjects_by[i] %||% NA)
    if (length(sby) && is.na(s)) {
      add_d(i, "subjects_by", sprintf(paste(
        "%s: `subjects_by` (%s) is the columns the subjects of `subjects_in` are kept by,",
        "and the row has no `subjects_in`"), tag(i), paste(sby, collapse = ", ")))
    }
    for (v in sby[make.names(sby) != sby]) {
      add_d(i, "subjects_by", sprintf("%s: `subjects_by` %s is not a variable name", tag(i), sQuote(v, FALSE)))
    }
    code <- ad$code[i] %||% NA
    if (!is.na(code)) {
      m <- .r_ard_problem(code, "code")
      if (!is.null(m)) add_d(i, "code", sprintf("%s: `code` %s", tag(i), m))
      # (`population_id` with `code`: the set's subjects are made first,
      # in reach as <dataset>_sub; the other columns are for a data the
      # columns make)
      also <- c("subjects_in", "subjects_by", "where", "add", "derive", "arrange", "keep", "distinct", "then", "join", "levels")
      also <- also[vapply(also, function(cn) !is.na(ad[[cn]][i] %||% NA), NA)]
      if (length(also)) {
        add_d(i, "code", sprintf(paste(
          "%s: `code` makes the data itself; %s are for a data the columns make",
          "(leave them blank, or the code blank)"), tag(i),
          paste0("`", also, "`", collapse = ", ")))
      }
      next
    }
    if (length(.split_bar(ad$add[i])) && is.na(.adata_add_from(ad_o, id))) {
      add_d(i, "add", sprintf(paste(
        "%s: `add` takes columns from the population's data or the data of",
        "`subjects_in`, and it has neither (here or in the data it is made from)"), tag(i)))
    }
    m <- .r_ard_problem(ad$where[i], "where")
    if (!is.null(m)) add_d(i, "where", sprintf("%s: `where` %s", tag(i), m))
    # (its joins: other rows above it; a name once)
    has <- .split_bar(ad$add[i])
    for (j in .join_parts(ad$join[i] %||% NA, .subject_key(x))) {
      if (is.null(j)) {
        add_d(i, "join", sprintf("%s: `join` is %s", tag(i), .join_form))
        next
      }
      if (!j$data %in% above) {
        add_d(i, "join", sprintf("%s: `join` %s is not an analysis data of the report", tag(i), j$data))
      }
      if (length(twice <- intersect(names(j$vars), has))) {
        add_d(i, "join", sprintf("%s: `join` gives %s, which the row already has", tag(i), paste(twice, collapse = ", ")))
      }
      has <- c(has, names(j$vars))
    }
  }
  }
  # an analysis reads (and divides by) its own report's analysis data
  dcol <- .data_col(a)
  den <- a$denominator %||% rep(NA_character_, nrow(a))
  for (i in which(!is.na(dcol) | den %in% ad$data_id)) {
    t <- paste(a$output_id[i], a$analysis_id[i], sep = " / ")
    own <- .adata_of(ad, a$output_id[i])$data_id
    if (!is.na(dcol[i]) && !dcol[i] %in% own) {
      add_a(i, "data", sprintf(paste(
        "%s: data %s is not an analysis data of %s%s"), t, dcol[i], a$output_id[i],
        if (dcol[i] %in% ad$data_id) " (another report's: copy it into this one)" else ""))
    }
    if (!is.na(den[i]) && den[i] %in% ad$data_id && !den[i] %in% own) {
      add_a(i, "denominator", sprintf(
        "%s: denominator %s is not an analysis data of %s (another report's)",
        t, den[i], a$output_id[i]))
    }
    if (is.na(dcol[i])) next
    both <- .data_both(dcol[i], a$dataset[i], a$population_id[i], c("dataset", "population_id"))
    if (length(both)) add_a(i, "data", sprintf("%s: an analysis %s", t, .data_both_text(both)))
  }
  do.call(rbind, pr)
}

# The comment above a built dataset (DATA-PART 6, N11): what it is -- the
# subjects, the records, the denominator -- and where each step takes its
# input from (a definition has no label: its id names it).  Lines of at most
# 80 columns.
.adata_comment <- function(id, what = NULL) {
  txt <- paste(c(paste0(id, ":"), what), collapse = " ")
  paste0("# ", strwrap(txt, width = 78L, simplify = TRUE))
}

# The lines that make the analysis data `ids` (in their order); `levels`:
# the code lists, each data made factors again (.derive_steps()); `reads`:
# each data's columns the analyses read (kept whatever `keep` says); `dens`:
# the data an analysis divides by (the denominators)
.adata_lines <- function(x, ids, subj, levels = NULL,
                         reads = list(), needs = list(), dens = character(),
                         order = list(), groups = character()) {
  ad <- .adata_sheet(x)
  out <- character()
  lv <- if (length(levels)) .levels_step
  for (id in ids) {
    r <- ad[match(id, ad$data_id), ]
    # written as R: its value is the data (.code_piece(): one expression as
    # it is, else in a scope of its own, so what else it assigns stays there)
    if (!is.na(r$code %||% NA)) {
      # what it is, from its keys, above it
      out <- c(out, .adata_comment(id, if (!is.na(r$from %||% NA))
        sprintf("made by its code, from %s.", r$from) else "made by its code."))
      code <- trimws(r$code)
      # (made from another analysis data, which has the code lists on
      # already: none after it -- a level its code adds, demog's Missing,
      # stays)
      lv_c <- if (!(r$from %||% NA) %in% ad$data_id) lv
      made <- .code_piece(code, id, "last", steps = list(lv_c))
      out <- c(out, made)
      next
    }
    from_data <- r$from %in% ad$data_id
    src <- if (from_data) r$from else .r_name(r$from)
    pid <- r$population_id
    pop <- if (!is.na(pid)) paste0("pop_", .r_name(pid))
    pop_ds <- if (!is.na(pid)) x$populations$dataset[
      x$populations$population_id == pid][1L]
    # the subjects an analysis data above kept (a report's own analysis set)
    if (!is.na(r$subjects_in)) pop <- r$subjects_in
    whr <- if (!is.na(r$where)) r$where
    flt <- if (!is.null(whr)) c(sprintf("dplyr::filter(%s)", whr), .where_none_step(whr, id))
    add <- .split_bar(r$add)
    keep <- .split_bar(r$keep)
    dis <- .split_bar(r$distinct)
    # (a pooled group: a subject's records stand once in each of its groups,
    # so what keeps one record a subject keeps it in each)
    own_grp <- if (!is.na(r$subjects_in)) .own_groups(ad, id)
    grp_by <- if (!is.null(own_grp)) .own_groups_by(ad, own_grp, groups)
    if (length(dis) && length(grp_by)) dis <- unique(c(dis, intersect(grp_by, .split_bar(r$add))))
    arr <- .split_bar(r$arrange %||% NA)
    thn <- .then_steps(r$then %||% NA)
    # (a page variable is one value a subject, in each of its groups too)
    if (length(thn) && is.na(r$subjects_in) && !is.null(.own_groups(ad, id))) {
      thn <- sub("(page_subjects\\(\"[^\"]*\", \"[^\"]*\")\\)$", "\\1, groups = TRUE)", thn)
    }
    # (the one record of a subject and test, in each of its treatments)
    if (length(gk <- .group_keys(ad, id, groups, subj))) {
      thn <- sub("(?s)^(lab_grade_shift\\(.*)\\)$", paste0("\\1, by = ", .lay(.c_str(gk), width = Inf), ")"), thn, perl = TRUE)
    }
    joins <- .join_parts(r$join %||% NA, subj)
    # the subject-level columns it takes: those asked for (`add`), and the
    # groups the analyses' denominators count by (their by, strata)
    # (not the columns the population's derive makes: a record's TRTA,
    # APERIOD ... are its own)
    pops <- x$populations
    take <- c(add, setdiff(needs[[id]], c(.derive_names(
      pops$derive[pops$population_id %in% .adata_pop(ad, id)]),
      unlist(lapply(joins, function(j) names(j$vars))))))
    # three stages: the denominator (the population's subjects: its own
    # data), the target subjects (the records joined to them, the subjects'
    # columns replacing theirs), the target records (the report's condition,
    # after the join).  A data of the subjects already: `add` takes its
    # columns by the same join
    add_from <- .adata_add_from(ad, id)
    sby <- .adata_subjects_by(ad, id, subj)
    if (is.null(pop) && length(add) && !is.na(add_from)) {
      base <- src
      steps0 <- c(.subjects_join(add_from, subj, add, by = sby), flt)
      kind <- "made"
    } else if (is.null(pop)) {
      base <- src
      steps0 <- flt
      kind <- "made"
    } else if (!from_data && is.na(r$subjects_in) && identical(r$from, pop_ds)) {
      # the population itself (its dataset): its subjects, the condition
      base <- pop
      steps0 <- flt
      kind <- "subjects"
    } else {
      base <- src
      nd <- setdiff(take, add)
      # (a denominator of another dataset than the set's has its own groups,
      # when the set's subjects have none: a crossover's row for each treatment)
      first <- if (id %in% dens && !from_data && !is.na(pid)) 0L else 1L
      steps0 <- c(.subjects_join(pop, subj, c(add, utils::head(nd, first)), utils::tail(nd, length(nd) - first),
                                 by = sby, many = !is.null(own_grp)), flt)
      kind <- "records"
    }
    # what it is, above it
    lab_pop <- if (!is.na(pid)) {
      k <- match(pid, x$populations$population_id)
      pl <- x$populations$label[k] %||% NA
      sprintf("population %s%s", pid, if (!is.na(pl)) sprintf(" (%s)", pl) else "")
    }
    what <- switch(kind,
      subjects = paste0("the subjects. ", lab_pop, if (!is.null(whr)) "; subset"),
      # (its condition is the filter line below: no "where" of its own, which
      # ended the comment with nothing after it)
      records = sprintf("the records. %s of the subjects of %s%s",
                        toupper(if (from_data) .adata_dataset(ad, id) %||% src else r$from),
                        pop, if (length(take)) sprintf(", %s from ADSL", paste(take, collapse = ", ")) else ""),
      made = if (id %in% dens) "the denominator." else sprintf("made from %s.", src))
    # (the columns of other data rows, by their key)
    jn <- .join_steps(id, base, joins)
    if (length(joins)) {
      what <- paste0(sub("[.]$", "", what), paste(vapply(joins, function(j) sprintf(
        "; %s from %s", paste(names(j$vars), collapse = ", "), j$data), ""), collapse = ""), ".")
    }
    out <- c(out, .adata_comment(id, what), jn$checks)
    # what follows the rows, in the order of the row's keys (spec 1-10-13,
    # 1-10-16; tflplanner 3-6-6-3, tflspec#1383 F): the subjects and `add`
    # (one join) and `where` above, then `join`, `derive`, `keep`,
    # `levels` (the code lists, then the row's own), `distinct`, `arrange`,
    # and the row's own R (`then`)
    # the order of the values of the variables the analyses show, by their
    # numeric partner (AVISIT by AVISITN), after the derive, and only where
    # no code list or levels of the row's own give one (tflspec#1462)
    # (and the keys the rows are arranged by: a listing's pages and rows)
    ord <- setdiff(c(order[[id]], .arrange_reads(arr)),
                   c(names(levels), .levels_vars(r$levels %||% NA), subj))
    ord <- ord[!grepl("^(TRT|ARM|ACTARM)", ord)]
    # With a `then` (the row's own R, which must not see a factor this step
    # made): the keys it arranges by are ordered first, made text again after
    # the arrange, and the variables are ordered again after the `then`, so
    # that the ones it makes are ordered too
    arrv <- intersect(ord, .arrange_reads(arr))
    pre <- if (length(thn)) arrv else ord
    steps <- c(steps0, jn$steps, .derive_steps(r$derive),
               if (length(pre)) .order_levels_step(pre, one_to_one = TRUE),
               # the columns kept: the subject, those the analyses read on
               # it (their by, strata, variables), the ones asked for, and
               # those `levels`, `distinct` and `arrange` read
               if (length(keep)) sprintf("dplyr::select(%s)",
                                         paste(c(unique(c(subj, keep, reads[[id]], .levels_reads(r$levels %||% NA),
                                                          dis, .arrange_reads(arr))),
                                                 # (the partners the order after `then` reads)
                                                 if (length(thn) && length(ord))
                                                   sprintf("dplyr::any_of(%s)", .lay(.c_str(.partner_name(ord)), width = Inf))),
                                               collapse = ", ")),
               # the same rows as the data it is made from: the same levels --
               # but a dataset read as it is has none yet
               if (length(c(steps0, jn$steps, .split_bar(r$derive), dis, add)) ||
                   (is.null(pop) && !from_data)) lv,
               # the row's own levels
               .row_levels_steps(r$levels %||% NA),
               if (length(dis)) sprintf("dplyr::distinct(%s, .keep_all = TRUE)",
                                        paste(dis, collapse = ", ")),
               # the rows' order, last of the keys (a factor by its levels;
               # to choose the row `distinct` keeps, `then:` arranges first)
               if (length(arr)) sprintf("dplyr::arrange(%s)",
                                        paste(.arrange_terms(arr), collapse = ", ")),
               if (length(thn) && length(arrv)) .order_levels_step(arrv, back_to_text = TRUE),
               # the R the row adds after its keys, as written (a step each)
               thn,
               # (a subject stands once in each of its groups, never twice in one)
               if (is.na(r$subjects_in) && !is.na(r$population_id) && !is.null(.own_groups(ad, id)))
                 sprintf("one_row_a_group(%s)", paste(c(q(subj), if (length(g <- .own_groups_by(ad, id, groups)))
                   .lay(.c_str(g), width = Inf)), collapse = ", ")),
               # (the row's own R that keeps one record a subject, of its
               # first group: the other groups would have none)
               if (length(thn) && length(grp_by) &&
                   grepl("\\b(distinct|duplicated|slice(_[a-z]+)?|top_n)\\s*\\(", paste(thn, collapse = " ")))
                 sprintf("groups_left(%s, %s, %s)", own_grp, q(subj), .lay(.c_str(grp_by), width = Inf)),
               if (length(thn) && length(ord)) .order_levels_step(ord, one_to_one = TRUE))
    out <- c(out, .make_code(id, base, steps))
  }
  out
}

# An `arrange` element: a column, -column (descending) or desc(column)
.arrange_re <- "^(-?[A-Za-z.][A-Za-z0-9._]*|desc[(][A-Za-z.][A-Za-z0-9._]*[)])$"

# `arrange` elements as dplyr::arrange()'s terms: -X as dplyr::desc(X)
.arrange_terms <- function(x) {
  x <- sub("^desc[(](.*)[)]$", "-\\1", trimws(x))
  ifelse(startsWith(x, "-"), sprintf("dplyr::desc(%s)", substring(x, 2L)), x)
}

# The columns `arrange` elements read
.arrange_reads <- function(x) {
  if (!length(x)) return(character())
  sub("^-", "", sub("^desc[(](.*)[)]$", "\\1", trimws(x)))
}
