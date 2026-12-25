# SR1387 (K30, chapter 5-11)
# A report's own cell template (`default`, or a bare one) that the ARD rows it
# is for never reach (tfl_check_spec(build = TRUE), the app's preview reads the
# rows): rtfreporter picks a cell template by variable, then context, then
# kind (continuous, categorical), then `default`, so a row with a level goes to
# the style's `categorical` template and a `default` stays unused, the cells
# print "-" and nothing says so.  What no template named is rtfreporter's own
# tally of the unused ARD rows (its "ard_ignored", said as a note while the
# table is laid out); this reads that tally -- no second matching rule -- and
# says the rows whose statistic the report's own `default` template is for.
# A statistic the report only computes (no token of its template) says nothing.

# The unused ARD rows rtfreporter said while a table was laid out: its note's
# lines, "  context  statistic  rows  reason".  Fragile: the note is text, and it
# shows the eight largest groups only.  The clean way is an attribute on
# plan_apply()'s result (its "ard_ignored", which widen_ard(notes = "attr")
# has and plan_cells(notes = ) cannot ask for); until rtfreporter has it,
# test-check-unreached-default.R makes the note with the real rtfreporter and
# reads it back, so that a changed format fails there, not quietly here.
.unused_rows_read <- function(msgs) {
  lines <- unlist(strsplit(as.character(msgs), "\n", fixed = TRUE))
  m <- regmatches(lines, regexec("^  (\\S+) +(\\S+) +([0-9,]+)  (no template named it)$", lines))
  m <- Filter(length, m)
  if (!length(m)) return(NULL)
  data.frame(context = vapply(m, `[`, "", 2L), stat_name = vapply(m, `[`, "", 3L),
             rows = as.integer(gsub(",", "", vapply(m, `[`, "", 4L))), stringsAsFactors = FALSE)
}

# (the keys of a plan_cells that stand for "the rest": its own `default`, a bare one)
.cells_default_keys <- c("default", "")
.cells_card <- "plan_cells"
# (an item of the report's content; a report's own content code is no item)
.is_plan_cells <- function(it) inherits(it, "tfl_item") && .schema_fn_name(it$fn %||% "") %in% .cells_card

# The statistics a report's own cell templates (`default`, bare) name, `{n}`
# or `{p:.1f%}`: NULL when it gives none of its own
.own_default_stats <- function(content) {
  tpl <- list()
  for (it in Filter(.is_plan_cells, content)) {
    a <- it$args
    tpl <- c(tpl, a[(names(a) %||% rep("", length(a))) %in% .cells_default_keys])
  }
  txt <- unlist(lapply(tpl, function(x) if (inherits(x, "tfl_r")) character() else as.character(unlist(x))))
  txt <- txt[!is.na(txt)]
  if (!length(txt)) return(NULL)
  tok <- unlist(regmatches(txt, gregexpr("\\{[A-Za-z0-9_.]+", txt)))
  unique(sub("^\\{", "", tok))
}

# The check's row for one report: `msgs` rtfreporter's notes while its table
# was laid out, `built` the content (its normalized ARD), `own` the report's
# own content, `tpl_from` the cell templates its resolved plan_cells holds besides
# its own (a named vector: the template, by the name of the definition it
# stands in, NA when that is not found)
.check_unreached_rows <- function(id, msgs, built, own, tpl_from) {
  ig <- .unused_rows_read(msgs)
  stats <- .own_default_stats(own)
  if (is.null(ig) || is.null(stats)) return(NULL)
  ig <- ig[ig$stat_name %in% stats, , drop = FALSE]
  if (!nrow(ig)) return(NULL)
  ard <- Filter(is.data.frame, lapply(if (inherits(built, "table_plan")) list(built) else built,
                                      function(x) if (is.list(x)) x[["data"]]))
  out <- list()
  for (i in seq_len(nrow(ig))) {
    var <- character()
    for (d in ard) {
      if (all(c("context", "stat_name", "variable") %in% names(d))) {
        k <- d$context %in% ig$context[i] & d$stat_name %in% ig$stat_name[i]
        var <- unique(c(var, as.character(unlist(d$variable[k]))))
      }
    }
    n <- ig$rows[i]
    before <- paste(sprintf("`%s` cell template%s", names(tpl_from), ifelse(is.na(tpl_from), "",
                                                                          sprintf(" of `%s`", tpl_from))),
                    collapse = " and the ")
    out[[i]] <- .check_rows(
        rule = "K30",
      output_id = id, part = "build", item = "plan_cells.default", level = "warning",
      message = sprintf(paste0("%d value%s of %s (context %s) %s printed nowhere: %s the %s, which goes ",
                               "before your `default`, and it has no place for %s. Name your template ",
                               "by their context: `%s: ...`."),
                        n, if (n == 1L) "" else "s",
                        if (length(var)) paste(var, collapse = ", ") else "the report",
                        ig$context[i], if (n == 1L) "is" else "are",
                        if (n == 1L) "it takes" else "they take",
                        if (length(tpl_from)) before else "another cell template",
                        if (n == 1L) "it" else "them", ig$context[i]))
  }
  do.call(rbind, out)
}

# The cell templates a report's resolved plan_cells holds that it did not
# write itself, each with the definition of its template chain that has it
# (`categorical` of style_table): a named character vector
.cell_templates_before <- function(output, study) {
  cells <- function(o) {
    unique(unlist(lapply(Filter(.is_plan_cells, o$content), function(i) names(i$args))))
  }
  skip <- c("default", "", "na", "notes")
  own <- cells(output)
  all <- tryCatch(cells(tfl_resolve_output(output, study)), error = function(e) character())
  before <- setdiff(all, c(own, skip))
  out <- stats::setNames(rep(NA_character_, length(before)), before)
  # (a chain of styles is one name, its tips joined by "+": each style by itself)
  nm <- as.character(unlist(output$template$name))
  nm <- unlist(lapply(nm, function(x) {
    at <- sub("[^/]*$", "", x)
    paste0(at, strsplit(sub("^.*/", "", x), "+", fixed = TRUE)[[1L]])
  }))
  for (tn in nm) {
    r <- tryCatch(tfl_template_resolve(list(id = "X", kind = output$kind, template = list(name = tn))),
                  error = function(e) NULL)
    for (a in intersect(before, if (!is.null(r)) cells(r))) {
      if (is.na(out[[a]])) out[[a]] <- sub("^.*/", "", tn)
    }
  }
  out
}
