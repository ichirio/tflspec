# ---- subjects in more than one group: a pooled group ---------------------------
#
# A report adds a pooled group in the data: its subjects' row (`adsl_sub`)
# has a `then:` that gives the subjects of two doses a second row, of the
# group "Drug A 10 + 20 mg".  The group's columns count them like any other
# group's.  What is of all the groups together must count such a subject
# once: the Total column, its N and its events, min_pct in the Total, the
# order by the total.  One test of all the groups cannot be right: it stops.
#
# All of it is written only for a report whose subjects' row has a step of
# its own (.own_groups()); every other program is as it was.

# The templates' own steps that give no subject a second row: a page variable's
# (page_subjects()), the disposition's levels (status_levels()), or the one after the other
.one_row_step <- function(st) {
  grepl("^((page_subjects|status_levels)\\([^()]*\\)(\\s*\\|>\\s*)?)+$", trimws(st))
}

# Has the data row `id` (or one it is made from) a step of R of its own
# (`then`) that may give a subject a second row?
.own_groups_step <- function(ad, id) {
  for (d in .adata_chain(ad, id)) {
    st <- .then_steps(ad$then[match(d, ad$data_id)] %||% NA)
    st <- trimws(gsub("(^|\n)\\s*#[^\n]*", "\\1", st))
    if (any(nzchar(st) & !.one_row_step(st))) return(TRUE)
  }
  FALSE
}

# The subjects' row of the data row `id` -- the one whose subjects it keeps,
# or itself when it is made from an analysis set -- when that row has a step
# of its own; else NULL
.own_groups <- function(ad, id) {
  if (is.null(ad) || !NROW(ad) || length(id) != 1L || is.na(id) || !id %in% ad$data_id) return(NULL)
  s <- .adata_subjects_of(ad, id)
  if (is.null(s)) {
    ch <- .adata_chain(ad, id)
    if (all(is.na(ad$population_id[match(ch, ad$data_id)]))) return(NULL)
    s <- id
  }
  if (s %in% ad$data_id && .own_groups_step(ad, s)) s
}

# The columns that say a subject's group: the `by` of the report's analyses
# (`by`), else the columns the records take from the subjects' row (`add`)
.own_groups_by <- function(ad, id, by = character()) {
  if (length(by)) return(by)
  unique(unlist(lapply(ad$add[(ad$subjects_in %||% rep(NA, nrow(ad))) %in% id], .split_bar)))
}

# The condition that keeps a subject's rows of its first group (first_group(),
# study helper), for the calls without the groups (.by_shown_step()): NULL
# but while an item of such a report is written (.ard_item_made())
.once_cond <- function(by, den = FALSE) {
  o <- .ctx("once")
  # (records that are a group's own, .period_groups(): all of them stay)
  if (is.null(o) || (!den && isTRUE(o$records))) return(NULL)
  sprintf("first_group(%s, %s)", o$subjects, paste(c(o$id, .split_bar(by)), collapse = ", "))
}

# ---- a subject under several treatments, one after the other (a crossover) ----
#
# The subjects' data have a row for each treatment of a subject, and records
# are kept by the subject and the treatment (`subjects_by: [USUBJID, TRTA]`).
# A group counts its own records (.group_keys()); the Total counts a subject
# once: its N, its denominators, the subjects' rows.  Unlike a pooled group's,
# the records of such a subject are different ones in each group: the Total
# reads them all.

# The columns of `by` that `subjects_by` matches the records of the data row
# `id` by, besides the subject key: none in a report of one row a subject
.group_keys <- function(ad, id, by, subj) {
  if (is.null(ad) || !NROW(ad) || length(id) != 1L || is.na(id)) return(character())
  setdiff(intersect(.adata_subjects_by(ad, id, subj), by), subj)
}

# The data row of such subjects that the item `r` reads, or keeps the subjects
# of; else NULL.  They are the subjects of a row that matches by a group of
# the report `a`, or the headings' data when it is another dataset than the
# analysis set's (t_summary: `data: - {id: adsl_sub, from: ADPER}`)
.period_groups <- function(x, a, r, subj) {
  ad <- x$analysis_data
  id <- .data_col(r)
  if (is.null(ad) || !NROW(ad) || length(id) != 1L || is.na(id)) return(NULL)
  o <- a$output_id == r$output_id
  by <- unlist(lapply(a$by[o], .split_bar))
  s <- ad$subjects_in[vapply(ad$data_id, function(d) length(.group_keys(ad, d, by, subj)) > 0L, NA)]
  b <- match(vapply(which(o & a$analysis_id %in% .bign_id), function(i) .data_col(a[i, ]), ""), ad$data_id)
  set <- x$populations$dataset[match(ad$population_id[b], x$populations$population_id)]
  s <- c(s, ad$data_id[b][!is.na(set) & !ad$from[b] %in% c(set, ad$data_id)])
  hit <- intersect(c(id, .adata_subjects_of(ad, id)), s)
  if (length(hit)) hit[1L]
}

# Before the Total's summary of values, for such subjects: a stop when the data
# have one under several groups (`by`; the study helper values_one_group(),
# SR1507).  Before its count of the subjects' own categories: a stop when a subject's
# differ between its groups (one_category()).  NULL for any other call.  (What the
# Total does with such a subject is decided here alone: to count it in
# each of its categories, this step is a distinct() as .once_records()'s)
.once_values <- function(r, by) {
  o <- .ctx("once")
  if (isTRUE(o$categories) && !is.na(r$variables %||% NA)) {
    at <- list()
    v <- .split_bar(r$variables)
    if (isTRUE(o$records)) {
      # (a shift's cell is the two categories together, in each test: the analysis's `per`)
      per <- .split_bar(r$analysis_per %||% NA)
      g <- .split_bar(r$by)
      v <- setdiff(c(g, v), if (length(per)) per else g)
      at <- list(within = if (length(per)) .c_str(intersect(c(g, .split_bar(r$variables)), per)) else if (length(g)) .c_str(g) else "character()")
      if (!length(v)) return(NULL)
    }
    return(.cl("one_category", c(list(q(o$id), .c_str(.split_bar(by)), .c_str(v), q(paste("report", r$output_id))), at)))
  }
  if (!isTRUE(o$values)) return(NULL)
  .cl("values_one_group", c(q(o$id), list(.c_str(.split_bar(by))), q(as.character(r$analysis_id))))
}

# The records of the Total's count of categories, for such subjects: one a
# subject in each category (and in each of the call's own groups), however many
# treatments it has it under.  NULL for any other call
.once_records <- function(r) {
  o <- .ctx("once")
  if (!isTRUE(o$records) || !isTRUE(o$categories)) return(NULL)
  v <- .split_bar(r$variables)
  if (length(v) > 1L) {
    .ard_stop(sprintf(paste0("%s: a subject stands under several groups (%s), and the Total column counts it once ",
                             "in each category: for that an analysis counts one variable, this one has %s.  ",
                             "Give each variable an analysis of its own, or leave the Total out."),
                      r$analysis_id, o$subjects, paste(v, collapse = ", ")))
  }
  sprintf("dplyr::distinct(%s, .keep_all = TRUE)", paste(unique(c(o$id, .split_bar(r$by), v)), collapse = ", "))
}

# The item `r` on the data `dname` of a report with groups of its own (`s` its
# subjects' row): list(r, pre, post), the item, the lines before it (one
# test of all the groups stops) and after it (BIGN's Total)
.once_item <- function(r, dname, name, s, subj, by, keys) {
  if (!is.na(r$post %||% NA)) {
    r$post <- sub("ard_event_count(data,", sprintf(
      "ard_event_count(data, once = with(data, first_group(%s, %s)), groups = %s,",
      s, paste(c(subj, .split_bar(r$by)), collapse = ", "), .lay(.c_str(.split_bar(r$by)), width = Inf)),
                  r$post, fixed = TRUE)
  }
  k <- .method_key(r$method, keys)
  call <- if (is.na(k)) as.character(r$method) else keys$call[k]
  pre <- if (length(by) && grepl("(^|::)ard_(stats_|survival_survdiff|survey_)", call)) {
    sprintf("one_group_each(%s, %s, %s, %s)", dname, q(subj), .lay(.c_str(by), width = Inf), q(r$analysis_id))
  }
  list(r = r, pre = pre, post = .once_bign(r, name, s, subj))
}

# BIGN's N of all the groups, each subject once (total_n_once(), study
# helper); NULL for another item
.once_bign <- function(r, name, s, subj) {
  if (!identical(as.character(r$analysis_id), .bign_id) || is.na(r$variables %||% NA)) return(NULL)
  pg <- .split_bar(r$by %||% NA)
  sprintf("%s <- total_n_once(%s, %s, %s, %s%s)", name, name, s, q(subj),
          .lay(.c_str(.split_bar(r$variables)), width = Inf),
          if (length(pg)) paste0(", page = ", q(pg[1L])) else "")
}

# Does the report `output` (resolved) have such a subjects' row?
.output_own_groups <- function(output) {
  rows <- output$ard$analysis_data %||% output$analysis_data
  if (!is.list(rows)) return(FALSE)
  any(vapply(rows, function(r) {
    if (!is.list(r) || is.null(r[["population"]]) || is.null(r[["then"]])) return(FALSE)
    th <- as.character(unlist(lapply(r[["then"]], as.character)))
    st <- unlist(lapply(th, .then_steps))
    st <- trimws(gsub("(^|\n)\\s*#[^\n]*", "\\1", st))
    any(nzchar(st) & !.one_row_step(st))
  }, NA))
}

# The order by the total of all the columns (`-n`, `-n@soc`) counts a pooled
# group's subjects again.  With a Total column (its heading `total`) the order is that column's, the same order for a table without
# such a group; else the table stops when its subjects stand in two groups
# (the study helper stop_sorted_twice()): list(content, check)
.sort_once <- function(content, total) {
  check <- FALSE
  rx <- "^(-?n(@[^\\[]+)?)$"
  for (i in seq_along(content)) {
    if (!.card_has_editor(.schema_fn_name(content[[i]]$fn), "sort_keys")) next
    k <- content[[i]]$args$keys
    hit <- vapply(k, function(z) is.character(z) && !inherits(z, "tfl_r") && length(z) == 1L && grepl(rx, z), NA)
    if (!any(hit)) next
    if (is.null(total)) check <- TRUE else {
      k[hit] <- lapply(k[hit], function(z) sprintf("%s[%s]", z, total))
      content[[i]]$args$keys <- if (is.list(content[[i]]$args$keys)) k else unlist(k)
    }
  }
  list(content = content, check = check)
}
