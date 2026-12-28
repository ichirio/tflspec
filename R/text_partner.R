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
    words <- unlist(cells, use.names = FALSE)
    any(grepl(paste0("(^|[^A-Za-z0-9._])", code, "([^A-Za-z0-9._]|$)"), words))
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
  datasets <- unique(tolower(stats::na.omit(vapply(used, root, ""))))
  # (a figure's records: its analyses', else its data rows that are not the others' subjects)
  records <- intersect(used, ids)
  if (figure && !length(records)) {
    records <- setdiff(ids, unlist(lapply(dr, function(r) as.character(unlist(r[["subjects_in"]])))))
  }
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
  if (is.null(plan)) return(output$content)
  if (identical(output$kind, "figure")) return(.param_text_figure(output$content, plan))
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
    records <- lapply(plan$datasets, function(d) .study_dataset_read(at, d, at$dir %||% "."))
    h <- .helpers_env()
    h$param_labels(records, plan$own, given,
                   if (plan$define) h$adam_labels(.text_pair()$code, at$adam_meta),
                   unlabelled = plan$unlabelled)
  }
}

# A figure: the labels of a scale tfl_code_labels("PARAMCD") makes, and the
# strips of a facet on PARAMCD, from the records its data rows made
.param_text_figure <- function(content, plan) {
  if (!length(plan$rows)) return(content)
  code <- .text_pair()$code
  records <- if (length(plan$rows) > 1L) sprintf("list(%s)", paste(plan$rows, collapse = ", ")) else plan$rows
  call <- sprintf("tfl_code_labels(%s, %s)", q(code),
                  .param_labels_call(plan, records, sprintf("get0(%s)", q(paste0("cl_", tolower(code))))))
  plain <- sprintf("tfl_code_labels(%s)", q(code))
  walk <- function(x) {
    if (inherits(x, "tfl_r")) {
      return(if (identical(trimws(as.character(unclass(x))), plain)) tfl_r(call) else x)
    }
    if (inherits(x, "tfl_item") || inherits(x, "tfl_call")) {
      if (length(x$args)) x$args <- walk(x$args)
      f <- .fig_facet_base(x$fn)
      if (!is.na(f) && is.null(x$args$labeller)) {
        by <- unlist(lapply(x$args[intersect(c("facets", "rows", "cols"), names(x$args))], .text_r))
        if (code %in% unlist(regmatches(by, gregexpr("[A-Za-z][A-Za-z0-9._]*", by)))) {
          x$args$labeller <- tfl_r(sprintf("ggplot2::labeller(%s = %s)", code, call))
        }
      }
      return(x)
    }
    if (is.list(x)) x[] <- lapply(x, walk)
    x
  }
  walk(content)
}

# The check's note: a code with no label that has two or more texts in the
# records, so it stays a code.  The whole dataset is read, as the program
# reads it, for the codes the report's analyses keep.  `x`: the study's ARD
# definition, `ao`: the report's analyses; NULL for none
.param_text_report <- function(id, o, x, ao, get_df) {
  plan <- .param_text_plan(o)
  if (is.null(plan)) return(NULL)
  pair <- .text_pair()
  out <- character()
  for (ds in toupper(plan$datasets)) {
    d <- get_df(ds)
    if (!all(c(pair$code, pair$text) %in% names(d))) next
    d <- unique(data.frame(code = as.character(d[[pair$code]]), text = as.character(d[[pair$text]])))
    d <- d[!is.na(d$code) & !is.na(d$text) & nzchar(trimws(d$text)), ]
    codes <- setdiff(unique(d$code[duplicated(d$code)]), plan$labelled)
    # (of the analyses by the code, whichever keeps it)
    by <- which(grepl(pair$code, paste(ao$by, ao$variables), fixed = TRUE))
    if (length(by)) {
      codes <- unique(unlist(lapply(by, function(i) {
        .narrow_codes(stats::setNames(list(codes), pair$code),
                      .analysis_conditions(x, ao[i, , drop = FALSE]))[[1L]]
      })))
    }
    for (k in codes) {
      out <- c(out, sprintf("%s %s: %s has %d texts in %s (%s), so the code is shown.", pair$code, k,
                            pair$text, sum(d$code == k), ds, paste(d$text[d$code == k], collapse = "; ")))
    }
  }
  if (length(out)) paste(out, collapse = " ")
}
