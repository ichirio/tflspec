# A report's own R content (`content: !r`, canon 11-28: "content: a plot
# or a table_plan made and handed on").  Two rules, the same in a session
# (tfl_content_run(): the preview, tfl_run_output(), the check's build) and
# in the report's program (tfl_report_program()):
#
#   * one way its code sees the report's data: the report's own data rows
#     (its analysis data, by id: ard.analysis_data), the study's ADaM the
#     code names (data.yml's datasets), and `ard` when the report has
#     analyses -- never tflspec's sample data on the search path
#     (.own_content_data(), .own_reads_given(); the program:
#     .rp_own_content_inputs());
#   * one contract for what it gives, for every kind: a ggplot, an rtfplot,
#     a table_plan, a data frame or rtftable pages, or a list of them;
#     anything else stops with a condition of class `tfl_content_contract`
#     naming the report and what it gave (report_content(), written once in
#     fig_setup.R; the session runs that same text).

# ---- the contract ---------------------------------------------------------------

# The kinds whose own content code reads the report's data by name (a
# listing's own code reads its records, as before)
.own_data_kinds <- c("table", "figure")

# The program's check of a report's own content (report_content() in the
# page section of study_setup.R, .setup_content_checks), run here as the
# program runs it:
# the same text, so the same rule and the same message.  Only the check:
# what the session gives is what the code left (a ggplot stays a ggplot).
.own_contract_env <- new.env(parent = emptyenv())
.own_content_contract <- function(x, id) {
  if (is.null(.own_contract_env$check)) {
    env <- new.env(parent = baseenv())
    # (the check only: a ggplot is not drawn here)
    assign("rtfplot", function(p, ...) p, envir = env)
    eval(parse(text = .setup_content_checks), env)
    .own_contract_env$check <- get("report_content", envir = env)
  }
  .own_contract_env$check(x, id)
  invisible(x)
}

# ---- the data its code sees ---------------------------------------------------------

# The code of a report's own content: its data steps and the content
.own_content_text <- function(output) {
  c(.content_r_steps(output), as.character(unclass(output$content)))
}

# The names code reads (every symbol it names) and the names it assigns
# (the left side of `<-`, `=`, `<<-`, `->`); NULL when it does not parse
# (R says so when it runs)
.own_code_names <- function(code) {
  ex <- tryCatch(parse(text = code, keep.source = FALSE), error = function(e) NULL)
  if (is.null(ex)) return(NULL)
  assigned <- character()
  walk <- function(e) {
    if (!is.call(e)) return(invisible())
    f <- e[[1L]]
    if (is.symbol(f) && as.character(f) %in% c("<-", "=", "<<-") && length(e) == 3L &&
        is.symbol(e[[2L]])) {
      assigned <<- c(assigned, as.character(e[[2L]]))
    }
    for (a in as.list(e)[-1L]) if (!missing(a)) walk(a)
  }
  for (e in ex) walk(e)
  list(reads = unique(all.names(ex)), assigned = unique(assigned))
}

# The sample datasets tflspec ships (adsl, adae ...): on the search path
# when tflspec is attached, never a report's data
.own_bundled_names <- function() {
  tryCatch(as.character(utils::data(package = "tflspec")$results[, "Item"]),
           error = function(e) character())
}

# A dataset a report's own code names that the data given does not hold,
# and the code does not make itself, would be found on the search path --
# tflspec's sample data, silently: a clear stop instead (class
# `tfl_content_data`), for a table and a figure alike
.own_reads_given <- function(output, given) {
  nm <- .own_code_names(.own_content_text(output))
  if (is.null(nm)) return(invisible(TRUE))
  miss <- setdiff(intersect(nm$reads, .own_bundled_names()), c(given, nm$assigned))
  if (length(miss)) {
    msg <- sprintf(paste0("%s: the report's own code reads %s, which is not among the report's ",
                          "data (%s): list it in spec/data.yml (its ADaM) or in the report's ",
                          "ard.analysis_data; tflspec's sample data is never a report's."),
                   output$id %||% "the report", paste(toupper(miss), collapse = ", "),
                   if (length(given)) paste(given, collapse = ", ") else "none")
    stop(structure(class = c("tfl_content_data", "error", "condition"),
                   list(message = msg, call = NULL)))
  }
  invisible(TRUE)
}

# The report's analysis data ids (ard.analysis_data), in its order
.own_adata_ids <- function(output) {
  ids <- vapply(.output_data_rows(output), function(a) {
    if (is.list(a)) as.character(a$id %||% NA_character_)[1L] else NA_character_
  }, "")
  unique(ids[!is.na(ids) & nzchar(ids)])
}

# Whether the report has analyses of its own (an ARD to read): any item;
# a figure's, one that makes an ARD (its values and models are its own
# objects, SR1204)
.own_has_analyses <- function(output) {
  an <- output$ard$analyses %||% list()
  if (!identical(output$kind, "figure")) return(length(an) > 0L)
  any(vapply(an, function(a) is.list(a) && as.character(a$type %||% "ard")[1L] %in% "ard", NA))
}

# The objects a report's own content reads, from the study's files in the
# study folder `dir`, by name: a figure's datasets its read steps name
# (.contents_fig_data()), the report's analysis data (its data part of the
# ARD program, tfl_ard_code(part = "data"): the datasets it reads and the
# data rows by id), each dataset of data.yml its code names (adsl, adae),
# and `ard` -- the report's rows of the study ARD -- when it has analyses
.own_content_data <- function(output, study, dir = ".") {
  data <- if (identical(output$kind, "figure")) .contents_fig_data(output, study, dir) else list()
  ids <- setdiff(.own_adata_ids(output), names(data))
  # (and its own objects, its value and model items, made after them)
  items <- .rows_df(.output_analysis_rows(output)$analyses, .ard_spec_sheets$analyses)
  if (length(ids) || length(.ard_object_items(items))) {
    old <- .ctx_set(list(plain_ns = TRUE, study_setup = FALSE))
    on.exit(.ctx_set(old), add = TRUE)
    code <- tfl_ard_code(study, output$id, part = "data", data = ids)
    # the helpers and the code in one environment, as a program has them in
    # one (its global one): adam_codes() reads the `study$adam_meta` the
    # code's head makes (#1057: helpers in an environment of their own did
    # not see it).  The data are what the code made, the helpers aside.
    env <- new.env(parent = .own_code_parent(FALSE, dir))
    eval(parse(text = tfl_helpers_code()), env)
    helpers <- c(ls(env), "study")
    wd <- setwd(dir)
    on.exit(setwd(wd), add = TRUE)
    .eval_study_code(code, env, study, ".", output_id = output$id)
    for (n in setdiff(ls(env), c(names(data), helpers))) data[[n]] <- get(n, envir = env)
  }
  nm <- .own_code_names(.own_content_text(output))
  ds <- study$data$datasets %||% list()
  have <- tolower(vapply(ds, function(z) as.character(z$dataset %||% NA_character_)[1L], ""))
  for (r in setdiff(intersect(have, nm$reads), c(names(data), nm$assigned))) {
    z <- ds[[match(r, have)]]
    p <- z$path
    .data_file_must_exist(toupper(r), p, dir)
    if (!grepl("^([A-Za-z]:)?[/\\\\]", p)) p <- file.path(dir, p)
    data[[r]] <- .ai_read_adam(p, toupper(r), study)
  }
  if (.own_has_analyses(output) && is.null(data$ard)) {
    a <- suppressMessages(tfl_build_ard(study, dir = dir, output_id = output$id, save = FALSE))
    if (!is.null(a$output_id)) a <- a[a$output_id %in% output$id, , drop = FALSE]
    data$ard <- a
  }
  # a figure that reads another report's ARD (`ard_source: table:<id>`): the
  # program reads it from that report's file, so the content has it as `ard`
  if (identical(output$kind, "figure") && is.null(data$ard) && !.own_has_analyses(output)) {
    src <- .reads_fig_source(output, output$id, FALSE)
    if (identical(src$kind, "table")) data$ard <- .own_source_ard(src$id, output$id, study, dir)
  }
  data
}

# The ARD of the report `id` that figure `fig` reads (`ard_source:
# table:<id>`): its saved file (output/ard/report/<id>.rds) when it is there
# and was made from the definition as it is now, else built from the
# definition (not saved).  A report that is not in the study, or whose ARD
# cannot be made, stops with its name and the figure's.
.own_source_ard <- function(id, fig, study, dir = ".") {
  say <- function(why) stop(sprintf("%s reads the ARD of %s (`ard_source: table:%s`), %s",
                                    fig, id, id, why), call. = FALSE)
  have <- tryCatch(names(tfl_read_outputs(dir, skip_bad = TRUE)), error = function(e) NULL)
  if (!is.null(have) && !id %in% have) say("and there is no report with that id in the study.")
  f <- file.path(dir, .report_ard_file(id))
  rec <- sub("\\.rds$", ".csv", f)
  if (file.exists(f) && file.exists(rec)) {
    now <- tryCatch({
      code <- tfl_ard_code(study, output_id = id, part = "body", save = TRUE, dir = dir)
      m <- regmatches(code, regexpr("definition = \"[^\"]*\"", code))
      if (length(m)) sub("^definition = \"(.*)\"$", "\\1", m[1L])
    }, error = function(e) NULL)
    was <- tryCatch(.csv_read(rec, colClasses = "character")$definition[1L], error = function(e) NULL)
    if (length(now) && length(was) && identical(now, was)) {
      a <- tryCatch(readRDS(f), error = function(e) NULL)
      if (is.data.frame(a) && nrow(a)) return(a)
    }
  }
  a <- tryCatch(suppressMessages(tfl_build_ard(study, dir = dir, output_id = id, save = FALSE)),
                error = function(e) say(sprintf("which cannot be made: %s", conditionMessage(e))))
  if (!NROW(a)) say("which has no rows: no record meets its analysis set and `where`.")
  if (!is.null(a$output_id)) a <- a[a$output_id %in% id, , drop = FALSE]
  a
}

# ---- the run ---------------------------------------------------------------------------

# What a report's own code finds by name, as in its program: the packages
# the program has attached -- the study setup's library() lines (cards,
# dplyr, rtfreporter: setup_code.yml of the copy of its series in the study
# folder `dir`, the core series' with none) and, for a
# figure, fig_setup.R's (ggplot2, patchwork) and ggsurvfit -- whether or not the session
# has attached them (#1057: plan_style() was not found without
# library(rtfreporter)).  Each package's exports in an environment of its
# own, the last attached nearest the code, as on a program's search path;
# then the session's global environment.  Made once a session.
.own_code_parent <- function(fig = FALSE, dir = NULL) {
  code <- .part_in_study("setup_code", dir)$code
  pkgs <- sub("^library\\((\\w+)\\)$", "\\1", grep("^library\\(\\w+\\)$", code, value = TRUE))
  # (a figure's: those of fig_setup.R, and ggsurvfit, which its program attaches
  # when its code calls survfit2() or ggsurvfit(); a package not installed is
  # left out below, the code's call then stops as it does)
  if (fig) pkgs <- c(pkgs, setdiff(c(.fig_setup_libs, "ggsurvfit"), pkgs))
  key <- paste(pkgs, collapse = ",")
  if (!is.null(.own_parent_memo[[key]])) return(.own_parent_memo[[key]])
  parent <- globalenv()
  for (p in pkgs) {
    if (!requireNamespace(p, quietly = TRUE)) next
    ns <- asNamespace(p)
    ex <- getNamespaceExports(p)
    e <- new.env(parent = parent)
    list2env(mget(ex, envir = ns, inherits = TRUE, ifnotfound = list(NULL)), envir = e)
    attr(e, "name") <- paste0("package:", p)
    parent <- e
  }
  .own_parent_memo[[key]] <- parent
  parent
}
.own_parent_memo <- new.env(parent = emptyenv())

# the content as the report's own code, run as the program runs it: the
# objects it reads bound by their names (`data` a named list: the datasets,
# the analysis data, `ard`; a data frame: the output's object, `ard` by
# default), the data's steps, then the code; what it leaves in `content`
# is the content, held to the contract
.content_own_run <- function(output, data, dir = NULL) {
  fig <- identical(output$kind, "figure")
  # (the packages its program has attached, whatever the session has: #1057)
  env <- new.env(parent = .own_code_parent(fig, dir))
  named <- is.list(data) && !is.data.frame(data) && !is.null(names(data))
  if (named) {
    # the code reads the objects by their names (adsl, adae, adsl_f, ard)
    for (n in names(data)) assign(n, data[[n]], envir = env)
  } else {
    assign(output$data$object %||% "ard", data, envir = env)
  }
  steps <- .content_r_steps(output)
  code <- c(steps, as.character(output$content))
  if (fig && named) {
    # after the study's figure setup, as its program does
    eval(parse(text = tfl_fig_setup_code()), env)
  }
  # (the study's helpers: the ARD's readers; any the code calls, tte_time()
  # of a time to event, fmt_num() of a number)
  if ((fig && named && !is.null(data$ard)) || .calls_helper(code)) {
    eval(parse(text = tfl_helpers_code()), env)
  }
  .own_reads_given(output, ls(env))
  if (length(steps)) eval(parse(text = steps), env)
  eval(parse(text = as.character(output$content)), env)
  if (!exists("content", envir = env, inherits = FALSE)) {
    .ard_stop("tfl_content_run(): the report's own code leaves no `content`.")
  }
  content <- get("content", envir = env, inherits = FALSE)
  # a report that places several objects (`page: layout:`): its code leaves
  # them as a named list, each held to the layout's rule (R/page_objects.R)
  if (.has_layout(output)) return(.layout_objects_check(output, content))
  .own_content_contract(content, output$id %||% "the report")
  content
}
