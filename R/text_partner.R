# ---- the text a person reads for a code of PARAMCD (SR1549) -----------------
# Where no code list labels a value of PARAMCD, a table and a figure show the
# text of PARAM that goes with it in the records, read when the program runs.
# The ARD, its keys and its fingerprint hold the codes as ever.  The pair and
# the rule are param_labels()' (inst/helpers/study_helpers.R): the programs run
# without tflspec, so the rule is there, and here only what calls it.

# The pair: the code's variable and the text's
.text_pair <- function() {
  f <- formals(.helpers_env()$param_labels)
  list(code = f$code, text = f$text)
}

# Which of a list's rows ({value, label}) name a label
.cl_labelled <- function(rows) {
  vapply(rows, function(r) !is.null(r$label) && !is.na(r$label[1L]) && nzchar(trimws(r$label[1L])), NA)
}

# What a resolved report needs for the pair's texts: NULL for a report that
# shows no value of PARAMCD (none of its analyses reads it), else
#   rows        the data rows its analyses on PARAMCD read (their ids)
#   datasets    the datasets those rows are made from (names as programs read them)
#   own         the labels its own code list gives, c(code = label)
#   unlabelled  the codes a list names without a label
#   define      define.xml gives the codes labels (adam_labels())
.param_text_plan <- function(output, lists = attr(output, "study_codelists"),
                             meta = attr(output, "study_data")$adam_meta) {
  if (!(output$kind %||% "table") %in% c("table", "figure")) return(NULL)
  code <- .text_pair()$code
  figure <- identical(output$kind, "figure")
  an <- output$ard$analyses
  if (!is.list(an)) an <- list()
  # (an analysis reads the code in its groups and variables, or takes it as
  # its function's argument for the parameter's variable)
  reads <- vapply(an, function(i) {
    cells <- lapply(i[c("by", "strata", "variables", "ards", "analyses", "analysis_per", "param_var")], function(x) unlist(x, use.names = FALSE))
    any(.names_word(unlist(cells, use.names = FALSE), code))
  }, FUN.VALUE = NA)
  # (a figure shows the code where its content says so, with or without analyses)
  if (!figure && !any(reads)) return(NULL)
  used <- as.character(unlist(lapply(an[reads], function(i) as.character(unlist(i[["data"]])))))
  used <- unique(trimws(unlist(strsplit(used[!is.na(used)], "[|,]"))))
  dr <- .output_data_rows(output)
  ids <- vapply(dr, function(r) as.character(r[["id"]] %||% NA)[1L], "")
  root <- function(id) {
    for (k in seq_len(length(dr) + 1L)) {
      at <- match(id, ids)
      if (is.na(at)) return(id)
      from <- as.character(dr[[at]][["from"]] %||% dr[[at]][["dataset"]] %||% NA)[1L]
      if (is.na(from) || identical(from, id)) return(NA_character_)
      id <- from
    }
    NA_character_
  }
  # (a figure's records: its analyses', else its data rows that are not the others' subjects)
  records <- intersect(used, ids)
  if (figure && !length(records)) {
    records <- setdiff(ids, unlist(lapply(dr, function(r) as.character(unlist(r[["subjects_in"]])))))
  }
  datasets <- unique(tolower(stats::na.omit(vapply(c(used, if (figure) records), root, ""))))
  cl <- output$codelists[[code]]
  rows <- if (!is.null(cl) && !isTRUE(attr(cl, "open")) && all(vapply(cl, is.list, NA))) cl else list()
  has <- if (length(rows)) .cl_labelled(rows) else logical()
  own <- stats::setNames(vapply(rows[has], function(r) as.character(r$label)[1L], ""),
                         vapply(rows[has], function(r) as.character(r$value)[1L], ""))
  study_bare <- attr(lists, "unlabelled")[[code]]
  labelled <- c(names(own), setdiff(names(lists[[code]]), study_bare))
  bare <- c(study_bare, vapply(rows[!has], function(r) as.character(r$value)[1L], ""))
  define <- FALSE
  if (!is.null(meta$variables) && !is.null(meta$codelists$decode)) {
    m <- meta$variables$codelist[meta$variables$variable == code]
    define <- any(!is.na(meta$codelists$decode[meta$codelists$codelist %in% m]))
  }
  list(rows = records, datasets = datasets, own = own, labelled = unique(labelled),
       unlabelled = setdiff(unique(bare), labelled), define = define)
}

# Whether each text names `word` as a whole name (PARAMCD, not PARAMCD2)
.names_word <- function(x, word) {
  grepl(paste0("(^|[^A-Za-z0-9._])", word, "([^A-Za-z0-9._]|$)"), x)
}

# An argument's text in a program
.text_r <- function(x) {
  if (inherits(x, "tfl_r")) return(paste(as.character(unclass(x)), collapse = "\n"))
  paste(deparse(x, width.cutoff = 500L), collapse = " ")
}

# The call of param_labels() a program has: `records` the R of the records,
# `given` the R of the labels the report has already, the first winning
.param_labels_call <- function(plan, records, given = character()) {
  given <- c(if (length(plan$own)) .text_r(plan$own), given,
             if (plan$define) sprintf("adam_labels(%s)", q(.text_pair()$code)))
  args <- c(records, given,
            if (length(plan$unlabelled)) paste("unlabelled =", .text_r(plan$unlabelled)))
  sprintf("param_labels(%s)", paste(args, collapse = ", "))
}

# The one place a report's labels of PARAMCD are made: a table's plan_labels()
# entry, a figure's scales and facets.  `values`: NULL writes the call into the
# program; the run without a program gives the records and works it out.
.param_text_content <- function(output, run = NULL) {
  plan <- .param_text_plan(output)
  if (identical(output$kind, "figure")) return(.fig_labels(output, plan))
  if (is.null(plan)) return(output$content)
  .param_text_table(output$content, plan, run)
}

.param_text_table <- function(content, plan, run) {
  if (inherits(content, "tfl_r") || !is.list(content) || !length(plan$datasets)) return(content)
  code <- .text_pair()$code
  at <- .labels_item_at(content)
  own <- if (!is.na(at)) content[[at]]$args[[code]]
  # (one unnamed text is the variable's own heading: keyed by its name)
  if (!is.null(own) && !inherits(own, "tfl_r")) {
    own <- unlist(own)
    if (is.null(names(own))) own <- stats::setNames(own, code)
  }
  value <- if (is.null(run)) {
    # (by name in [[ ]]: a name the program uses would make it read the dataset
    # at its head, and stop there where it runs from its ARD alone)
    records <- sprintf("study$adam[[%s]]", vapply(plan$datasets, q, ""))
    if (length(records) > 1L) records <- sprintf("list(%s)", paste(records, collapse = ", "))
    tfl_r(.param_labels_call(plan, records, if (!is.null(own)) .text_r(own)))
  } else if (inherits(own, "tfl_r")) {
    return(content)
  } else {
    run(plan, own)
  }
  if (is.na(at)) {
    if (is.null(value)) return(content)
    return(.insert_by_rank(content, tfl_item("plan_labels", stats::setNames(list(value), code))))
  }
  content[[at]]$args[[code]] <- value
  content
}

# The run of a table without its program (tfl_content_run()): the same
# function on the study's datasets as read
.param_text_run <- function(output, study = NULL) {
  at <- if (is.list(study)) study else attr(output, "study_data")
  function(plan, given) {
    h <- .helpers_env()
    # (the records unevaluated, as the program hands them: param_labels() reads
    # them, and where it cannot, shows the codes and says why)
    h$param_labels(lapply(plan$datasets, function(d) .param_pairs(at, d, at$dir %||% ".")), plan$own, given,
                   if (plan$define) h$adam_labels(.text_pair()$code, at$adam_meta),
                   unlabelled = plan$unlabelled)
  }
}

# The pair's two columns of a study's dataset, kept while its file is the same:
# a preview is drawn again at every edit
.param_pairs <- function(study, dataset, dir) {
  path <- .study_dataset_file(study, dataset, dir)
  if (is.null(path)) return(NULL)
  pair <- unlist(.text_pair(), use.names = FALSE)
  .data_file_kept(path, paste(pair, collapse = ","), function(path) {
    d <- .data_read_columns(path, pair)
    d[] <- lapply(d, function(x) {
      x <- as.character(x)
      x[!is.na(x) & !nzchar(x)] <- NA
      x
    })
    unique(d)
  })
}

# A figure's content with the labels of its report's lists where ggplot2 shows
# codes of itself: the strips of a facet, a labeller for each of its variables
# that has a list in the program (cl_<variable>).  For PARAMCD the call with
# PARAM's text, there and where a scale says tfl_code_labels("PARAMCD")
.fig_labels <- function(output, plan) {
  content <- output$content
  if (inherits(content, "tfl_r") || !is.list(content)) return(content)
  lv <- .codelist_levels(.codelists_rows(output$codelists, output$id), output$id)
  vars <- as.character(names(lv)[!vapply(lv, function(l) is.null(names(l)), NA)])
  calls <- stats::setNames(sprintf("tfl_code_labels(%s)", vapply(vars, q, "")), vars)
  if (length(plan$rows)) {
    code <- .text_pair()$code
    records <- if (length(plan$rows) > 1L) sprintf("list(%s)", paste(plan$rows, collapse = ", ")) else plan$rows
    calls[[code]] <- sprintf("tfl_code_labels(%s, %s)", q(code),
                             .param_labels_call(plan, records, sprintf("get0(%s)", q(.cl_name(code)))))
  }
  if (!length(calls)) return(content)
  .fig_labels_walk(content, calls)
}

# `calls`: each variable's labels as a call, by the variable's name.  A scale
# that says tfl_code_labels("<var>") takes the variable's call; a facet on
# variables of `calls` that has no labeller gets one
.fig_labels_walk <- function(content, calls) {
  plain <- sprintf("tfl_code_labels(%s)", vapply(names(calls), q, ""))
  walk <- function(x) {
    if (inherits(x, "tfl_r")) {
      at <- match(trimws(paste(as.character(unclass(x)), collapse = "\n")), plain)
      return(if (is.na(at)) x else tfl_r(calls[[at]]))
    }
    if (inherits(x, "tfl_item") || inherits(x, "tfl_call")) {
      if (length(x$args)) x$args <- walk(x$args)
      # (a plot's own items, under its card)
      if (length(x$items)) x$items <- walk(x$items)
      if (!is.na(.fig_facet_base(x$fn)) && is.null(x$args$labeller)) {
        by <- unlist(lapply(x$args[intersect(c("facets", "rows", "cols"), names(x$args))], .text_r))
        on <- intersect(unlist(regmatches(by, gregexpr("[A-Za-z][A-Za-z0-9._]*", by))), names(calls))
        if (length(on)) {
          x$args$labeller <- tfl_r(sprintf("ggplot2::labeller(%s)",
                                           paste(on, "=", unlist(calls[on]), collapse = ", ")))
        }
      }
      return(x)
    }
    if (is.list(x)) x[] <- lapply(x, walk)
    x
  }
  walk(content)
}

# The check's notes on the codes that stay codes: one with two or more texts in
# the records, and one whose text another code has too.  The whole datasets are
# read, as the program reads them; the codes are those the report's analyses
# keep.  `x`: the study's ARD definition, `ao`: the report's analyses
.param_text_report <- function(id, o, x, ao, get_df) {
  plan <- .param_text_plan(o)
  rows <- list(.check_rows())
  if (is.null(plan)) return(rows[[1L]])
  pair <- .text_pair()
  found <- lapply(toupper(plan$datasets), function(ds) {
    d <- get_df(ds)
    if (all(c(pair$code, pair$text) %in% names(d))) {
      data.frame(ds = rep(ds, nrow(d)), code = as.character(d[[pair$code]]),
                 text = as.character(d[[pair$text]]))
    }
  })
  d <- do.call(rbind, found)
  if (is.null(d)) return(rows[[1L]])
  d <- d[!is.na(d$code) & !is.na(d$text) & nzchar(trimws(d$text)), ]
  ds <- paste(unique(d$ds), collapse = ", ")
  d <- unique(d[c("code", "text")])
  kept <- setdiff(unique(d$code), plan$labelled)
  # (of the analyses by the code, whichever keeps it)
  by <- which(.names_word(paste(ao$by, ao$variables), pair$code))
  if (length(by)) {
    kept <- unique(unlist(lapply(by, function(i) {
      .narrow_codes(stats::setNames(list(kept), pair$code),
                    .analysis_conditions(x, ao[i, , drop = FALSE]))[[1L]]
    })))
  }
  # (a text with a line break: the sentence stays on one line)
  one_line <- function(x) gsub("[\r\n]+", " ", x)
  say <- function(key, args) {
    rows[[length(rows) + 1L]] <<- .check_say(.check_sentences[[key]], args, rule = "K31", output_id = id,
                                             part = "content", item = "codelists", level = "note")
  }
  two <- unique(d$code[duplicated(d$code)])
  for (k in intersect(kept, two)) {
    say("param_texts", c(k, sum(d$code == k), ds, one_line(paste(sort(d$text[d$code == k], method = "radix"), collapse = "; "))))
  }
  for (t in unique(d$text[duplicated(d$text)])) {
    codes <- d$code[d$text == t]
    if (length(setdiff(intersect(codes, kept), two))) say("param_same", c(paste(codes, collapse = ", "), one_line(t), ds))
  }
  do.call(rbind, rows)
}

# (run by tfl_check_spec() with data: what breaks in it is said as any check's
# own error is, .nc_check())
.check_param_text_rows <- function(study, adam, ids, outs, get_df = NULL) {
  if (is.null(adam) || isFALSE(adam) || is.null(study$dir) || !length(ids)) return(.check_rows())
  x <- tryCatch(suppressMessages(suppressWarnings(.check_ard_spec(study))), error = function(e) NULL)
  get_df <- get_df %||% .ne_na_reader(study, adam)
  if (is.null(x) || is.null(get_df)) return(.check_rows())
  a <- .normalize_ard_sheet(x$analyses, "analyses")
  rows <- list(.check_rows())
  for (id in ids) {
    o <- tryCatch(tfl_resolve_output(outs[[id]], study), error = function(e) NULL)
    if (is.null(o) || !is.list(o$content) || inherits(o$content, "tfl_r")) next
    rows[[length(rows) + 1L]] <- .param_text_report(id, o, x, a[a$output_id %in% id, , drop = FALSE], get_df)
  }
  do.call(rbind, rows)
}
