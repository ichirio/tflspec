# ============================================================================
#  A report's content object, built from the study's files: the data read,
#  its ARD built, its content run -- what tfl_run_output() writes to RTF
#  and `tfl_check_spec(build = TRUE)` makes.  A report of several objects (content
#  objects placed by `page: layout:`) is R/page_objects.R's.
# ============================================================================

# A figure's data: its data rows (spec 1-10), each by its id -- the data
# part of the study's ARD program run from the study folder; the content
# reads them by name
.contents_fig_data <- function(o, study, dir) {
  data <- list()
  ids <- unique(unlist(lapply(.output_data_rows(o), function(r) if (is.list(r)) r$id)))
  if (length(ids)) {
    old <- .ctx_set(list(plain_ns = TRUE, study_setup = FALSE))
    on.exit(.ctx_set(old), add = TRUE)
    # (its values and models are made where its content runs, .fig_rows_eval())
    code <- .ard_code(study, o$id, part = "data", data = ids, objects = character())
    env <- new.env(parent = globalenv())
    eval(parse(text = tfl_helpers_code()), env)
    wd <- setwd(dir)
    on.exit(setwd(wd), add = TRUE)
    .eval_study_code(code, env, study, ".", output_id = o$id)
    for (id in ids) data[[id]] <- get(id, envir = env)
    # (kept for a content that stops: .fig_empty_restop() reads it)
    attr(data, "tfl_data_env") <- env
  }
  data
}

# A figure's data row with no records, in .empty_data_message()'s words:
# the report's data rows (a figure's are no ARD analysis's), the first
# empty one in their order, its dataset and analysis set through the rows
# it is made from, and every `where` on the way.  NULL when none is empty.
.fig_empty_message <- function(data, study, output_id) {
  o <- .read_one_output(output_id, study$dir)
  if (is.null(o)) return(NULL)
  rows <- .output_data_rows(tfl_resolve_output(o, study))
  rows <- Filter(function(r) is.list(r) && !is.null(r$id), rows)
  ids <- vapply(rows, function(r) as.character(r$id), "")
  empty <- ids[ids %in% names(data) & vapply(ids, function(i) {
    x <- data[[i]]
    is.data.frame(x) && !nrow(x)
  }, NA)]
  if (!length(empty)) return(NULL)
  n <- empty[1L]
  where <- character()
  pop <- NA_character_
  ds <- NA_character_
  cur <- n
  for (hop in 1:10) {
    r <- rows[[match(cur, ids)]]
    if (!is.null(r$where)) where <- c(where, paste(as.character(r$where), collapse = " "))
    if (is.na(pop) && !is.null(r$population)) pop <- as.character(r$population)[1L]
    up <- c(r$subjects_in, r$from)
    up <- as.character(up[up %in% ids])[1L]
    if (is.na(ds) && !is.null(r$from) && !r$from %in% ids) ds <- as.character(r$from)[1L]
    if (is.na(up)) break
    cur <- up
  }
  pops <- tryCatch(.ard_spec_of_study(study, output_id = output_id)$spec$populations,
                   error = function(e) NULL)
  pop_where <- if (!is.na(pop) && !is.null(pops)) pops$where[pops$population_id %in% pop][1L]
  pop_where <- if (length(pop_where)) pop_where else NA_character_
  where <- unique(where[nzchar(where)])
  paste0(
    sprintf("The report %s reads no records: its data %s is empty", output_id, n),
    sprintf(" (dataset %s", if (is.na(ds)) "not known" else ds),
    if (!is.na(pop)) sprintf(", analysis set %s%s", pop,
                             if (is.na(pop_where)) "" else sprintf(" [%s]", pop_where)),
    if (length(where)) sprintf(", where %s", paste(where, collapse = " & ")),
    "). The analysis set and the `where` leave no record; compare them with the data.")
}

# A figure's content that stopped on data with no records: said as the ARD
# step says it (.empty_data_message(): the report, its data, the dataset,
# the analysis set, the `where`), with the stop it gave.  Looked for on the
# failure path only; any other stop is the content's own.
.fig_empty_restop <- function(e, data, study, output_id) {
  env <- attr(data, "tfl_data_env", exact = TRUE)
  empty <- if (is.environment(env)) {
    tryCatch(.empty_data_message(env, study, output_id) %||%
               .fig_empty_message(data, study, output_id), error = function(e2) NULL)
  }
  if (is.null(empty)) stop(e)
  stop(structure(class = c("tflspec_empty_data", "error", "condition"),
                 list(message = paste0(empty, "\nThe build stopped with: ",
                                       conditionMessage(e)), call = NULL)))
}

# A listing's records (the `data:` row it prints, spec 9-3): the data part of
# its program (tfl_listing_code(part = "data"): the dataset, or the
# report's analysis data, its analysis set's subjects, its condition, its
# code lists, its order) run from the study folder.  `ard`, `codelists`: the
# study's ARD definition and the reports' code lists (.ard_spec_of_study())
# when the caller has them already
.listing_data_of <- function(o, study, dir = ".", ard = NULL, codelists = NULL) {
  # (its printed row as the listing sheets say records, when it says no
  # more, .records_code())
  d <- .listing_map_of(o) %||% o$data %||% list()
  txt <- function(x) {
    v <- unlist(lapply(x, as.character))
    if (!length(v)) NA_character_ else paste(v, collapse = " | ")
  }
  # (`[[`: `d$data` would be `dataset` by partial matching)
  l <- data.frame(output_id = o$id, dataset = txt(d[["dataset"]]), data = txt(d[["data"]]),
                  population_id = txt(d[["population"]]), where = txt(d[["where"]]),
                  sort = txt(d[["sort"]]),
                  stringsAsFactors = FALSE)
  sp <- tfl_listing_spec(l, data.frame(output_id = o$id, vars = .subject_key(ard)), check = FALSE)
  old <- .ctx_set(list(plain_ns = TRUE, study_setup = FALSE))
  on.exit(.ctx_set(old), add = TRUE)
  if (is.null(ard)) {
    s <- .ard_spec_of_output(o, study)
    ard <- s$spec
    codelists <- codelists %||% s$codelists
  }
  rw <- .records_rework(d)
  code <- .listing_code(sp, o$id, NULL, rw, "multiline", codelists, "data", ard,
                        narrow = identical(o$kind, "table"))
  if (is.null(code)) .ard_stop(sprintf("%s: the listing names no dataset.", o$id))
  env <- new.env(parent = globalenv())
  eval(parse(text = tfl_helpers_code()), env)
  wd <- setwd(dir)
  on.exit(setwd(wd), add = TRUE)
  .eval_study_code(code, env, study, ".", output_id = o$id)
  recs <- get("data", envir = env, inherits = FALSE)
  # (the data's steps are done in it: the content run does not run them again)
  if (!is.null(rw) && is.data.frame(recs)) attr(recs, "tfl_steps_done") <- TRUE
  recs
}

# A report's content object -- the plan of a table or a listing, the
# figure(s) -- from the study's files, in the study folder (the working
# directory): the data read, its ARD built, its content run.  What
# tfl_run_output() writes to RTF, and what `tfl_check_spec(build = TRUE)` makes to know
# that the report can be made.
.output_build_content <- function(output, st) {
  # (each stage named in what stops it: "the ARD: ...", "the table: ...")
  # (the content contract's stop and the own code's data stop keep their
  # class: tfl_content_contract, tfl_content_data)
  stage <- function(what, expr) {
    tryCatch(expr, error = function(e) {
      if (inherits(e, c("tfl_content_contract", "tfl_content_data", "tflspec_empty_data"))) {
        .own_restop(e, what)
      }
      .ard_stop(paste0(what, ": ", conditionMessage(e)))
    })
  }
  kind <- output$kind %||% "table"
  ro <- stage("resolving the report", tfl_resolve_output(output, st))
  own <- inherits(ro$content, "tfl_r")
  if (own && kind %in% .own_data_kinds && !identical(ro$data$source, "dataset")) {
    # the report's own content code: the objects it reads, as its program
    # reads them (.own_content_data()), never tflspec's sample data
    data <- stage(paste0("the ", kind, "'s data"), .own_content_data(ro, st, "."))
    stage(paste("the", kind), suppressMessages(tfl_content_run(ro, data, study = st)))
  } else if (!own && any(vapply(ro$content, .is_part, NA))) {
    # a table with parts: each object it reads, by name -- the ARD, a
    # listing's records (the table's own data, a part's)
    objects <- stage("the parts' data", .parts_objects(ro, st, "."))
    stage(paste("the", kind), suppressMessages(tfl_content_run(ro, objects)))
  } else if (identical(ro$data$source, "dataset")) {
    # a listing's records (its own, or a template's: decided on the report
    # as resolved): its data step, as its program reads them
    recs <- stage("the listing's records", .listing_data_of(ro, st, "."))
    stage(paste("the", kind), suppressMessages(tfl_content_run(ro, recs, study = st)))
  } else if (identical(kind, "figure")) {
    data <- stage("the figure's data", .contents_fig_data(ro, st, "."))
    if (.own_has_analyses(ro)) {
      data$ard <- stage("the ARD", tfl_build_ard(st, ".", output_id = ro$id, save = FALSE))
    }
    # (the warnings stay: the template's own -- subjects or records left out,
    # bars cut off -- are the user's to see, as a table's are)
    # (its subjects: the report's analysis set, made from the study, A2)
    stage("the figure", tryCatch(suppressMessages(tfl_content_run(ro, data, study = st)),
                                 error = function(e) .fig_empty_restop(e, data, st, ro$id)))
  } else {
    ard <- stage("the ARD", suppressMessages(tfl_build_ard(st, dir = ".", output_id = ro$id, save = FALSE)))
    if (!is.null(ard$output_id)) ard <- ard[ard$output_id %in% ro$id, , drop = FALSE]
    # (content objects: a `from:` that names a study dataset reads it, study)
    stage(paste("the", kind), suppressMessages(tfl_content_run(ro, ard, study = st)))
  }
}

# a classed stop of a report's own content, again with the stage it
# stopped in before its message (its class kept)
.own_restop <- function(e, what) {
  e$message <- paste0(what, ": ", conditionMessage(e))
  stop(e)
}

#' Build a report's RTF from its YAML file
#'
#' One line to make a report's RTF from the study's files: the report read
#' from `spec/outputs/`, its ARD built, its content run, its RTF written
#' where [tfl_report_path()] says.  A report whose content makes several
#' objects has them on its pages as its `page: layout:` places them
#' (see [tfl_read_output()], "Several objects in one report").
#'
#' @param output A report's id, its YAML file, or a [tfl_output()].
#' @param dir The study folder.
#' @param overwrite Write over an RTF already there.
#' @param layout The study's folders ([tfl_study_layout()]), `NULL`: the default
#'   layout.  The RTF goes to `settings: output_path` when the study names one,
#'   else to the layout's `tfl` folder; the ARD a report reads is in the layout's
#'   `ard` folder.
#' @return The RTF's path, invisibly.
#' @seealso [tfl_report()], [tfl_content_run()]
#' @export
tfl_run_output <- function(output, dir = ".", overwrite = TRUE, layout = NULL) {
  old_layout <- .layout_follow(layout, "tfl_run_output()")
  if (!is.null(old_layout)) on.exit(.ctx_set(old_layout), add = TRUE)
  asked <- if (is.character(output) && length(output) == 1L) output
  if (!is.null(asked)) {
    output <- if (file.exists(output)) tfl_read_output(output) else .read_one_output(output, dir)
  }
  if (!inherits(output, "tfl_output")) {
    have <- tryCatch(names(tfl_read_outputs(dir)), error = function(e) character())
    .ard_stop(sprintf("tfl_run_output(): no report %s in %s. Its reports: %s.",
                      if (!is.null(asked)) encodeString(asked, quote = "'") else "(not a report)",
                      dir, if (length(have)) paste(have, collapse = ", ") else "(none)"))
  }
  old <- setwd(dir)
  on.exit(setwd(old), add = TRUE)
  st <- tfl_read_study_spec(".")
  # the study's rounding (a half away from zero, as SAS: 63.75 is 63.8),
  # which the programs' setup sets: here too
  old_r <- .study_rounding_option(st)
  on.exit(options(old_r), add = TRUE)
  content <- .output_build_content(output, st)
  f <- .output_write_rtf(output, content, st, tfl_report_path(output, study = st), overwrite)
  invisible(normalizePath(f, winslash = "/", mustWork = FALSE))
}

# A report's RTF from its content (.output_build_content()): the report laid
# out (tfl_report()) and written (generate_rtfreport()).  A table's plan is
# run only here -- its plan_*() items, its widths -- so this is the step that
# says the report can be made: tfl_run_output() writes the RTF with it, and
# the check's build (.check_build_rows()) writes it to a temporary file
.output_write_rtf <- function(output, content, st, file, overwrite = TRUE, notes = NULL) {
  dir.create(dirname(file), recursive = TRUE, showWarnings = FALSE)
  # (rtfreporter's notes while the table is laid out are said to nobody here;
  # the check's build keeps them in `notes`, an environment: .check_unreached_rows())
  withCallingHandlers(
    rtfreporter::generate_rtfreport(tfl_report(output, content = content, study = st),
                                    file, overwrite = overwrite),
    message = function(m) {
      if (!is.null(notes)) notes$msgs <- c(notes$msgs, conditionMessage(m))
      invokeRestart("muffleMessage")
    })
  file
}
