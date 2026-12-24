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

# Has the data row `id` (or one it is made from) a step of R of its own
# (`then`)?  page_subjects(), a template's step for a page variable, gives no
# subject a second row
.own_groups_step <- function(ad, id) {
  for (d in .adata_chain(ad, id)) {
    st <- .then_steps(ad$then[match(d, ad$data_id)] %||% NA)
    st <- trimws(gsub("(^|\n)\\s*#[^\n]*", "\\1", st))
    if (any(nzchar(st) & !startsWith(st, "page_subjects("))) return(TRUE)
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
.once_cond <- function(by) {
  o <- .ctx("once")
  if (is.null(o)) return(NULL)
  sprintf("first_group(%s, %s)", o$subjects, paste(c(o$id, .split_bar(by)), collapse = ", "))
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
  post <- if (identical(as.character(r$analysis_id), .bign_id) && !is.na(r$variables %||% NA)) {
    pg <- .split_bar(r$by %||% NA)
    sprintf("%s <- total_n_once(%s, %s, %s, %s%s)", name, name, s, q(subj),
            .lay(.c_str(.split_bar(r$variables)), width = Inf),
            if (length(pg)) paste0(", page = ", q(pg[1L])) else "")
  }
  list(r = r, pre = pre, post = post)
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
    any(nzchar(st) & !startsWith(st, "page_subjects("))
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
