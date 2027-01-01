# The YAML spec as the sheets tflplanner's screens still work on (stage 1's
# adapter): the inverse of the one-time conversion.  The report list and
# the page parts come back as the report sheets and the `_tflplanner`
# sheet, a report's `content:` as the table sheets through the bridge
# (`.plan_sheets_from_content()`), the data as the ARD sheets, a listing's
# items as the listing sheets, a figure's parts as its design list.

#' The YAML spec as sheets
#'
#' `tfl_sheets_from_yaml()` reads a study's YAML spec and gives it as sheets
#' (data frames), for an app's grids and for functions that read sheets.  A
#' report file that cannot be read is left out, with a warning.  The sheets hold reports
#' only: a report's rows are its own (the files as written, not layered; what
#' reads the sheets layers them), and the study's look (its copied series' `page_standard`
#' page and `style_table` cards) is no row with a blank `output_id`: a
#' look is edited per series, in that series' copy.  (The study's own tokens,
#' `study.yml`'s `tokens:`, are the `tokens` sheet's rows with a blank
#' `output_id`.)  `tfl_sheets_from_spec()` does the same from a spec
#' already read (or changed in memory, not written yet):
#' `tfl_sheets_from_yaml(dir)` is
#' `tfl_sheets_from_spec(tfl_read_study_spec(dir), tfl_read_outputs(dir))`.
#'
#' A report written as its own items names the styles of the study's series
#' it is written on, its page and its look (`<series>/page_standard |
#' <series>/style_table`, several names by " | "): the
#' `template` cell of its row on the `report` sheet, always filled, which
#' `tfl_yaml_from_sheets()` writes back (a blank cell: its kind's style of
#' the study's series).  A report on another template is a row of the
#' `templates` sheet.
#'
#' @param dir The study folder (or its `spec/`).
#' @param templates What a report written as a template SPEC becomes.
#'   `"sheet"` (the default): one row of the `templates` sheet (and its
#'   `template_rows`, and its `conditions` as rows of the ARD's
#'   `conditions` sheet with `analysis_id` blank), by the template's name
#'   and arguments, as [tfl_yaml_from_sheets()] reads them back (an
#'   argument the cells cannot hold, and the report's own data rows,
#'   analysis and cards, as YAML: `template_maps`); the report's page parts,
#'   codelists and report row are the other sheets' as for any report. Nothing is expanded; a
#'   report is written out as its items only by [tfl_template_to_spec()],
#'   called on purpose.  `"expand"`: the report is expanded first
#'   ([tfl_template_to_spec()]) and its items are on the table and ARD
#'   sheets, for what is made from the items (the ARD, the preview).
#' @param study The study's spec, as [tfl_read_study_spec()] reads it.
#' @param outputs The reports, as [tfl_read_outputs()] reads them: a list of
#'   `tfl_output` (as written, not resolved), named by id.
#' @param groups Which sheets to make (all of them by default).  `"content"`:
#'   the table sheets of `table` other than those below (`tables`,
#'   `variables`, `cells`, ...).  `"codelists"`: `table$codelists`,
#'   `study_codelists`.  `"report"`: `table`'s `report`, `page`, `header`,
#'   `footer`, `titles`, `footnotes` and `tokens`, `planner`, `templates`,
#'   `template_rows`, `template_maps`.  `"ard"`, `"listing"`, `"figures"`:
#'   the element of that name.  `"study"`: `table$study`, `study`,
#'   `study_options`.  A group not asked for is not made (nor checked): it is
#'   there, with no rows (`study`: `NULL`), and `not_converted` says nothing
#'   of it.  The sheets of the groups asked for are those of a call for all.
#'   The content group is the slow one (each table's items are read back).
#' @return A list: `table` (the table and report sheets, with `study`: its
#'   key `rounding` the study's, `spec/options.yml` `rounding:`, which
#'   [tfl_yaml_from_sheets()] writes back there),
#'   `planner` (the `_tflplanner` sheet: the report list and the setup),
#'   `ard` (the ARD sheets), `listing` (`listings`, `listing_cols` and
#'   `figures`, a row a figure with its `datasets` and `ard`),
#'   `figures` (a figure's design list, by id), `study` (study.yml's
#'   fields), `templates` and `template_rows` (the template reports; with
#'   `templates = "expand"` both are empty), `template_maps` (`output_id`,
#'   `param`: a template report's arguments the other cells cannot hold --
#'   a map, a list of maps such as `col_header`, an explicit `~` -- each
#'   one `template_rows` row whose `value` is the argument as YAML; and the
#'   report's own `data:` rows, `analysis:` and `content:` cards, as the
#'   params `.data`, `.analysis` and `.content`, each its key's YAML),
#'   `study_codelists` (the study's code lists,
#'   `spec/defaults.yml` `codelists:`: `name`, `value`, `label`, `order`, a
#'   code a row, `label` blank when the list has none), `study_options`
#'   (`tokens`: `spec/options.yml`'s company tokens, which the default
#'   rows show and [tfl_yaml_from_sheets()] keeps out of study.yml),
#'   `not_converted`
#'   (what the sheets cannot hold).  With `templates = "expand"`, a report
#'   that cannot be expanded is kept as it is, with a warning;
#'   `attr(, "not_expanded")` holds the reason, named by report id.
#' @examples
#' d <- system.file("extdata", "spec-yaml", package = "tflspec")
#' sh <- tfl_sheets_from_yaml(d)
#' sh$planner$output_id
#' # the same from the spec in memory, a title changed and not written
#' s <- tfl_read_study_spec(d)
#' outs <- tfl_read_outputs(d)
#' outs[["T-14-1-1"]]$label <- "Demographics (draft)"
#' tfl_sheets_from_spec(s, outs)$planner$description
#' @export
tfl_sheets_from_yaml <- function(dir, templates = c("sheet", "expand")) {
  tfl_sheets_from_spec(tfl_read_study_spec(dir), tfl_read_outputs(dir, skip_bad = TRUE),
                       templates = templates)
}

# A report's data rows: its ARD's analysis data; a figure's written with no
# template of its own (a page and a style only), its flat `data:` list (a
# template's figure has them in both places)
.output_data_rows <- function(o) {
  ad <- o$ard$analysis_data
  if (length(ad) || !identical(o$kind, "figure")) return(lapply(ad %||% list(), .data_row_in))
  d <- o$data
  if (!is.list(d) || inherits(d, "tfl_r") || !is.null(names(d))) return(list())
  lapply(Filter(function(r) is.list(r) && !inherits(r, "tfl_unset"), d), .data_row_in)
}

# A report's ARD analysis data as rows of the analysis_data sheet (its set
# put on the rows that take it): the sheets' rows, and a figure's rows
# made in a session (.fig_rows_eval())
.output_adata_rows <- function(o, s) {
  lapply(.output_data_rows(o), function(a) {
    a <- .entry_pop_inject(a, .rows_set(o), .pop_from(s$data$populations, .rows_set(o)))
    # (a `where` list: its items as YAML in the cell, R/data_rows.R)
    if (!is.null(a[["where"]])) a[["where"]] <- .where_cell(a[["where"]])
    m <- lapply(a, .sheet_cell)
    m$data_id <- m$id
    m$id <- NULL
    if (!is.null(m$population)) {
      m$population_id <- m$population
      m$population <- NULL
    }
    c(list(output_id = o$id), m)
  })
}

# A report's analysis items as rows of the analyses sheet, with the rows of
# their conditions and calls (list(analyses, conditions, ards)): the sheets'
# rows, and a figure's items read in a session (.fig_rows_eval()).  `cell`:
# a value as a cell; `note(output_id, where, text)`: what a sheet cannot hold
.output_analysis_rows <- function(o, cell = .sheet_cell, note = function(...) NULL) {
  id <- o$id
  analyses <- list()
  cond_rows <- list()
  ards_rows <- list()
  # (an analysis with analysis_ids: an analysis a variable, as a
  # template's `analyses: {per: variable, ids}`)
  ans <- unlist(lapply(o$ard$analyses %||% list(), .analysis_ids_split, output_id = id),
                recursive = FALSE)
  for (a in ans) {
    if (!is.null(a$denominator)) a$denominator <- .den_cell(a$denominator)
    # (`by: []`: no columns, said so)
    if ("by" %in% names(a) && !length(a$by)) a$by <- tfl_unset()
    # an item's condition rows and its calls: rows of their own sheets
    # (a row's own analysis_id as row_analysis_id); its levels a cell
    cond_rows <- c(cond_rows, .item_rows_out(a$conditions, id, a$id, cell))
    ards_rows <- c(ards_rows, .item_rows_out(a$ards, id, a$id, cell))
    a$conditions <- NULL
    a$ards <- NULL
    if (is.list(a$levels) && !is.null(names(a$levels))) a$levels <- .levels_cell(a$levels)
    # formats, a map (a name's own a map of its own): the sheet's text,
    # checked once (tfl_formats(): a nested key PARAMCD:<value>:<stat>,
    # SR1188); a value that is neither one value nor a name's own map is
    # left to .analysis_keys_carried(), which stops on it, and a wrong
    # format to the report's own check: another report's ARD is not stopped
    if (is.list(a$formats) && !is.null(names(a$formats)) &&
        all(vapply(a$formats, function(e) (is.atomic(e) && length(e) == 1L) || inherits(e, "tfl_r") ||
                     (is.list(e) && !is.object(e) && !is.null(names(e))), NA))) {
      fm <- tryCatch(tfl_formats(a$formats), error = function(e) e)
      if (!inherits(fm, "error")) {
        a$formats <- fm
      } else if (any(vapply(a$formats, is.list, NA))) {
        .ard_stop(sprintf("analysis %s (report %s): %s", a$id %||% "?", id %||% "?", conditionMessage(fm)))
      }
    }
    # (a map on a column as its pieces, the function's other arguments in
    # args: nothing left for cell() to drop)
    # (`name:` / `from:`: the item's R name and its input, columns of the
    # analyses sheet, written into the ARD program; a nested item is part
    # of its parent's call and has neither)
    if (!is.null(a$parent) && (!is.null(a$name) || !is.null(a$from))) {
      .ard_stop(sprintf(paste0("`name:` / `from:` on a nested item (%s, in %s) cannot be written: ",
                               "it is a part of its parent's call, not an object of its own; ",
                               "put them on the parent."), a$id %||% "?", a$parent))
    }
    a <- .analysis_keys_carried(a, id)
    m <- .cells_with_where(a, cell); m$analysis_id <- m$id; m$id <- NULL
    if (!is.null(m$population)) { m$population_id <- m$population; m$population <- NULL }
    if (!is.null(a$ref)) note(id, paste0("analyses.", a$id), "a reference to another report's analysis (ref) has no sheet")
    analyses[[length(analyses) + 1L]] <- c(list(output_id = id), m)
  }
  list(analyses = analyses, conditions = cond_rows, ards = ards_rows)
}

#' @rdname tfl_sheets_from_yaml
#' @export
tfl_sheets_from_spec <- function(study, outputs, templates = c("sheet", "expand"),
                                 groups = c("content", "codelists", "report", "ard", "listing",
                                            "figures", "study")) {
  templates <- match.arg(templates)
  groups <- match.arg(groups, several.ok = TRUE)
  want <- function(g) g %in% groups
  content <- want("content")
  report <- want("report")
  # (a table's normalize_ard() is checked against the report's analyses)
  need_ard <- want("ard") || content
  # the style of the study's series a report written as its own items names
  # (`<series>/page_small`: "page_small"); NULL for a report on another
  # template, a template report
  style_of <- function(o) {
    ts <- .tpl_spec_of(o)
    if (!is.null(ts) && .tpl_is_style_name(ts$name, study$dir)) sub("^[^/]*/", "", ts$name)
  }
  if (!inherits(study, "tfl_study_spec")) {
    .ard_stop("tfl_sheets_from_spec(): `study` is a study's spec, tfl_read_study_spec().")
  }
  if (!is.list(outputs) || inherits(outputs, "tfl_output") ||
      !all(vapply(outputs, inherits, NA, "tfl_output"))) {
    .ard_stop("tfl_sheets_from_spec(): `outputs` is a list of reports, tfl_read_outputs().")
  }
  s <- study
  outs <- outputs
  # the TOC's order (the sheets' rows, the ARD program's sections), then the rest
  toc_ids <- vapply(s$toc$outputs %||% list(), function(e) e$id %||% NA_character_, "")
  ids <- vapply(outs, function(o) o$id, "")
  outs <- outs[order(match(ids, toc_ids, nomatch = length(toc_ids) + 1L), seq_along(ids))]
  # a template SPEC is one row of the `templates` sheet; only
  # `templates = "expand"` writes its items out first, and an expanded
  # report is its items on the sheets (the template it still names, the
  # one its items fold on, is no templates row)
  not_expanded <- character()
  expanded_from <- character()
  if (identical(templates, "expand")) {
    outs <- lapply(outs, function(o) {
      if (is.null(.tpl_spec_of(o)) || !is.null(style_of(o))) return(o)
      tryCatch({
        x <- tfl_template_to_spec(o, s)
        attr(x, "expanded") <- TRUE
        expanded_from[o$id] <<- .tpl_spec_of(o)$name
        x
      }, error = function(e) {
        # (said here, and kept in the result's "not_expanded": the ARD and
        # the programs stop on it, .stop_not_expanded())
        warning(sprintf("%s: kept as it is (its template not expanded): %s", o$id,
                        conditionMessage(e)), call. = FALSE)
        not_expanded[o$id] <<- conditionMessage(e)
        o
      })
    })
  }
  trows <- list()
  tparam_rows <- list()
  tmap_rows <- list()
  bridge <- .bridge_fn(".plan_sheets_from_content")
  if (!is.null(bridge)) bridge <- .bridge_cached(bridge)
  nc <- list()
  note <- function(output, part, reason) nc[[length(nc) + 1L]] <<- data.frame(
    output = .na_scalar(output), part = part, reason = reason, stringsAsFactors = FALSE)
  rows <- list()
  add <- function(sheet, r) { if (length(r)) rows[[sheet]] <<- c(rows[[sheet]], list(r)) }
  cell <- function(v) .sheet_cell(v)

  # -- the table sheets: the bridge, scope by scope --------------------------
  table_rows <- function(items, id) {
    # normalize_ard() is the tables row's overall_label / stack columns (its
    # hierarchy is the ARD's analysis): taken out before the bridge
    is_nz <- vapply(items, function(it) .card_is_data_step(it$fn), NA)
    nz <- items[is_nz]
    items <- items[!is_nz]
    # the defaults have no tables row to read the arguments from, and a
    # second normalize_ard() no row of its own: all of them are kept whole
    # with the items the sheets cannot say (#689).  A single one is tried on
    # the tables row below, and kept too when reading the row does not give
    # it back (one with no arguments included).
    whole <- length(nz) > 1L ||
      (is.na(id) && any(vapply(nz, function(it) length(it$args) > 0L, NA)))
    if (length(nz) && !whole && !is.na(id)) norm_rows[id] <<- list(nz[[1L]]$args %||% list())
    more <- if (whole) nz else list()
    nz <- nz[seq_len(min(1L, length(nz)))]
    key <- if (is.na(id)) ".defaults" else id
    if (!length(items)) { if (length(more)) more_rows[[key]] <<- more; return() }
    if (is.null(bridge)) { note(id, "content", "no bridge from the layers to the sheets (tflspec's .plan_sheets_from_content)"); return() }
    # (the bridge reads normalize_ard()'s stack: the columns the plan makes)
    # each item on the sheets, read back and compared: what does not come
    # back as written goes, as YAML, in the tables row's content_more --
    # the item's rest, or the item whole -- never on both (#448, #689)
    said <- .sheets_said(items, nz, id, bridge)
    sp <- said$sp
    more <- c(more, said$more)
    if (length(more)) more_rows[[key]] <<- more
    for (sh in names(sp)) {
      d <- sp[[sh]]
      if (!is.data.frame(d) || !nrow(d)) next
      if (!"output_id" %in% names(d)) d$output_id <- id
      d$output_id[is.na(d$output_id) & !is.na(id)] <- id
      for (i in seq_len(nrow(d))) add(sh, as.list(d[i, , drop = FALSE]))
    }
    if (!content) return(invisible())
    for (x in said$notes) note(id, "content", x)
    # (what does not come back from the sheets even as YAML: said aloud, by
    # report and verb)
    for (x in said$unkept) {
      warning(sprintf("%s: %s", if (is.na(id)) "defaults" else id, x), call. = FALSE)
    }
  }
  # the study sheet: study.yml's settings (a report's file and program are
  # the report sheet's), its key `rounding` the study's rounding as its one
  # reader gives it (.study_rounding(): spec/options.yml `rounding:`)
  settings <- if (want("study") || report) s$study$settings %||% list()
  rnd <- if (want("study")) .study_rounding(s, default = FALSE)
  study_sheet <- function() {
    st <- settings[setdiff(names(settings), c("file", "program"))]
    # (the study's rounding first, as next writes it)
    if (!is.null(rnd)) st <- c(list(rounding = rnd), st[setdiff(names(st), "rounding")])
    st <- data.frame(key = as.character(names(st)), value = vapply(st, cell, ""), stringsAsFactors = FALSE)
    rownames(st) <- NULL
    st
  }
  norm_rows <- list()
  more_rows <- list()
  steps_more <- list()
  # (the sheets hold reports only: the study's default cards, its copied
  # series' style_table, are a series edit, made in that series' copy, not
  # rows with no output_id; #1078)

  # -- the page parts ----------------------------------------------------------
  add_band_line <- function(band, id, line, cells) {
    r <- list(output_id = id, line = line)
    if (inherits(cells, "tfl_unset")) { r$left <- "(none)"; add(band, r); return(invisible()) }
    for (cn in c("left", "center", "right", "row_height_twips")) {
      if (!is.null(cells[[cn]])) r[[cn]] <- cell(cells[[cn]])
    }
    add(band, r)
  }
  # a configuration band's lines by their sheet number
  band_lines <- function(page, band) {
    cb <- .page_config_band(page[[band]], band, "the page configuration") %||% list()
    nums <- .cfg_numbers(cb)
    out <- list()
    for (blk in .page_blocks) for (k in names(cb[[blk]])) out[[nums[[blk]][[k]] %||% k]] <- cb[[blk]][[k]]
    out
  }
  # a band's rows: `m` the lines as written (a configuration's blocks, or a
  # report's body lines and `first` / `last` overrides); `nums` the sheets'
  # numbers of the configuration's lines (.cfg_numbers(): `first` from 1,
  # `last` ending at 99; the import reads such a number as an override)
  band_rows <- function(band, m, id, nums, config) {
    add_line <- function(line, cells) add_band_line(band, id, line, cells)
    if (config) {
      for (blk in .page_blocks) {
        for (k in names(m[[blk]])) add_line(nums[[blk]][[k]] %||% k, m[[blk]][[k]])
      }
      return(invisible())
    }
    ob <- .page_own_band(m)
    # (an override says the configuration line's number)
    for (blk in .page_blocks) {
      if (inherits(ob[[blk]], "tfl_unset")) {
        note(id, paste0("page.", band), paste0("`", blk, ": !unset` (the whole block taken away) ",
                                               "has no row on the sheets: not kept"))
        next
      }
      for (k in names(ob[[blk]])) add_line(nums[[blk]][[k]] %||% k, ob[[blk]][[k]])
    }
    # (a body line takes a number the configuration does not use, else it would
    # read as an override of that line: when one would, all of the report's
    # lines are numbered after the configuration's, in their order -- one
    # moved alone would come back out of order)
    taken <- c(unlist(nums$first), unlist(nums$last))
    body <- names(ob$body)
    lines <- body
    if (any(body %in% taken)) {
      # (the free numbers after the first lines, below the last lines' range
      # that ends at 99; past 99 only when those run out -- review of #1116, L3)
      num <- function(x) suppressWarnings(as.numeric(unlist(x)))
      after <- max(num(nums$first), 0, na.rm = TRUE)
      free <- setdiff(if (after < 99) seq.int(after + 1, 99) else numeric(), num(taken))
      lines <- if (length(free) >= length(body)) {
        as.character(as.integer(free[seq_along(body)]))
      } else {
        as.character(as.integer(max(num(taken), 0, na.rm = TRUE) + seq_along(body)))
      }
      note(id, paste0("page.", band), paste0(
        "lines ", paste(body, collapse = ", "), " take numbers of the page configuration's lines ",
        "on the sheets; written as lines ", paste(lines, collapse = ", ")))
    }
    for (j in seq_along(body)) add_line(lines[[j]], ob$body[[body[[j]]]])
  }
  # a page: its bands (rows by line), tokens, and the rtfreporter arguments
  # as the page and report columns; `cfg` the configuration's page a report's
  # lines are numbered against (NULL for the configuration's own rows)
  page_rows <- function(page, id, cfg = NULL, config = is.null(cfg), base = NULL) {
    for (band in .page_bands) {
      m <- page[[band]]
      if (!is.null(base)) {
        # a `@name` configuration lies over the default rows, as a pattern's rows
        # do: its rows are what differs; a default line it lacks is (none)
        xl <- band_lines(page, band)
        bl <- base$lines[[band]]
        for (n in names(xl)) if (!identical(bl[[n]], xl[[n]])) add_band_line(band, id, n, xl[[n]])
        for (n in setdiff(names(bl), names(xl))) add_band_line(band, id, n, tfl_unset())
        next
      }
      if (inherits(m, "tfl_unset") || is.null(m)) next
      cb <- .page_config_band(if (config) m else cfg[[band]], band, "the page configuration")
      nums <- .cfg_numbers(cb)
      band_rows(band, m, id, nums, config)
    }
    for (nm in names(page$tokens)) add("tokens", list(output_id = id, name = nm, value = cell(page$tokens[[nm]])))
    pr <- .page_columns(page)
    if (!is.null(base)) {
      for (sh in names(pr)) pr[[sh]] <- pr[[sh]][!vapply(names(pr[[sh]]), function(k) identical(pr[[sh]][[k]], base$pr[[sh]][[k]]), NA)]
    }
    for (sh in c("page", "report")) if (length(pr[[sh]])) add(sh, c(list(output_id = id), pr[[sh]]))
    for (k in setdiff(names(page), .page_known)) note(id, paste0("page.", k), "no sheet for it")
  }
  # the study's default page (.study_default_page(): its copied series'
  # `standard` style) is not written as rows (the sheets hold reports only,
  # #1078): it numbers the lines a report's rows are written against
  if (report) {
    dpage <- .study_default_page(s)
    # (the study's own tokens are rows with a blank output_id, study.yml's `tokens:`)
    dtk <- .study_tokens(s, fields = FALSE)
    for (nm in names(dtk)) add("tokens", list(output_id = NA_character_, name = nm, value = cell(dtk[[nm]])))
    base <- list(lines = stats::setNames(lapply(.page_bands, function(b) band_lines(dpage, b)), .page_bands),
                 pr = .page_columns(dpage))
  }

  # -- the ARD's study-wide sheets ----------------------------------------------
  ard <- list()
  data <- if (need_ard) s$data else list()
  keys <- if (need_ard) s$study$keys %||% list() else list()
  ard$study <- data.frame(key = names(keys), value = vapply(keys, cell, ""), stringsAsFactors = FALSE)
  # (settings: adam_levels other than none on the ARD's study sheet: the
  # ARD's fingerprint, tfl_ard_spec_hash(), counts it)
  al <- if (need_ard) .study_adam_levels(s) else "none"
  if (!identical(al, "none")) {
    ard$study <- rbind(ard$study[!ard$study$key %in% "adam_levels", , drop = FALSE],
                       data.frame(key = "adam_levels", value = al, stringsAsFactors = FALSE))
  }
  ard$datasets <- .rows_df(lapply(data$datasets %||% list(), function(e) lapply(e, cell)), .ard_spec_sheets$datasets)
  ard$populations <- .rows_df(lapply(data$populations %||% list(), function(e) {
    m <- .cells_with_where(e, cell); if (!is.null(m$id)) { m$population_id <- m$id; m$id <- NULL }; m
  }), .ard_spec_sheets$populations)
  # named sets of records (data.yml `records:`)
  ard$records <- .rows_df(lapply(data$records %||% list(), function(e) {
    m <- .cells_with_where(e, cell); if (!is.null(m$id)) { m$record_id <- m$id; m$id <- NULL }; m
  }), .ard_spec_sheets$records)
  # named values: the study's (data.yml `objects:`), then the reports'
  objs <- lapply(data$objects %||% list(), function(e) {
    m <- lapply(e, cell); m$object_id <- m$id; m$id <- NULL; c(list(output_id = NA_character_), m)
  })
  # condition-defined groups: a row a level (data.yml `groups:`, each with
  # its `levels:`, a level and the condition its records meet)
  ard$groups <- .rows_df(unlist(lapply(data$groups %||% list(), function(g) {
    lapply(g$levels %||% list(), function(l) {
      list(group_id = cell(g$id), label = cell(g$label), level = cell(l$level),
           where = if (is.null(l$where)) cell(l$where) else .where_flat(l$where))
    })
  }), recursive = FALSE), .ard_spec_sheets$groups)
  adata <- list(); analyses <- list(); cond_rows <- list(); ards_rows <- list()
  listings <- list(); listing_cols <- list(); fig_rows <- list()
  figures <- list()
  toc_index <- stats::setNames(s$toc$outputs %||% list(), vapply(s$toc$outputs %||% list(), function(e) e$id %||% "", ""))

  # -- each report ----------------------------------------------------------------
  planner <- list()
  for (id in names(outs)) {
    o <- outs[[id]]
    e <- toc_index[[id]] %||% list()
    # (a report on a style of the series is written as its own items: no
    # templates row, its style the `pattern` cell, P10)
    sty <- style_of(o)
    tpl <- if (!isTRUE(attr(o, "expanded")) && is.null(sty)) .tpl_spec_of(o)
    # (a listing's printed row that says no more than the listing sheets'
    # columns: its listings row and the planner's process_code, as the
    # sheets say a listing's records -- not an analysis_data row; the
    # converter makes the row again, .conv_output())
    lmap <- if (is.null(tpl)) .listing_map_of(o)
    if (!is.null(lmap)) {
      rid <- .na_scalar(unlist(o$data[["data"]]))
      o$ard$analysis_data <- Filter(function(a) !identical(.na_scalar(unlist(a[["id"]])), rid),
                                    o$ard$analysis_data)
      o$data <- lmap
    }
    # (a table's or listing's steps: R in process_code; a step that is not
    # R, all of them as YAML in its content_more, the cell blank)
    tl <- o$kind %in% .kind_tabular()
    pcode <- if (tl) .steps_cell(o$data$steps) else .first_r_step(o$data$steps)
    if (tl && is.na(pcode) && length(o$data$steps)) {
      steps_more[[id]] <- tfl_item(.more_steps_fn, list(steps = .data_steps_in(o$data)$steps))
      note(id, "data", paste0("data.steps: a step that is not R, which process_code (R) cannot hold: ",
                              "the steps are kept whole in content_more (YAML)"))
    }
    if (report) {
    pset <- .planner_set(o, e[["population"]], tpl)
    tocset <- .na_scalar(unlist(e[["population"]]))
    if (!is.na(tocset) && !identical(pset, tocset)) {
      .sheets_not_kept(sprintf(paste0("%s: the TOC's analysis set %s is not kept: the report's data names ",
                                      "%s, and the sheets' population column is the report's set"),
                               id, .na_scalar(unlist(e[["population"]])),
                               if (is.na(.report_set(o))) "none" else .report_set(o)))
      note(id, "planner", paste0("the TOC's analysis set ", .na_scalar(unlist(e[["population"]])),
                                 " is not kept: the report's data does not name it"))
    }
    planner[[length(planner) + 1L]] <- list(
      output_id = id, description = cell(e$label %||% o$label), setup_code = NA_character_,
      process_code = pcode,
      # (the report's analysis set: its data's own, a listing's or a figure's,
      # else `common: population` until `common` goes -- canon 11-15; the
      # TOC's line only where it adds nothing to the report, .planner_set();
      # tfl_check_spec() says a TOC line that differs, .check_set_rows())
      section = cell(e$section),
      population = cell(pset),
      datasets = cell(e$datasets %||% .records_dataset(o)), batches = cell(e$sets))
    if (!is.null(.records_dataset(o)) && !is.null(o$data$where)) {
      note(id, "data", "a records table's where (its dataset's condition) stays in YAML")
    }
    # the report row: its kind, its pattern, its file and program
    rr <- list(output_id = id, type = o$kind)
    # (a report written as its own items: its template, the style it names,
    # in the `template` cell, always -- the sheets give it back, P10)
    # (several, canon 12-08: one cell, the names by " | ")
    if (is.null(tpl) && is.list(o$template) && is.character(o$template$name)) {
      rr$template <- paste(.tpl_name_parts(o$template$name), collapse = " | ")
    }
    for (k in c("file", "program")) if (!is.null(e[[k]])) rr[[k]] <- cell(e[[k]])
    # the report row: its kind, pattern, file and program here, its
    # rtfreporter arguments from page_rows() -- one row
    before <- length(rows$report %||% list())
    # (the report's style's page: its template's chain; a report on no
    # template has none)
    cfg <- if (is.null(.tpl_spec_of(o))) list() else .report_fold_style(o, s)$set$page %||% list()
    page_rows(o$page, id, cfg = cfg)
    # (the report's rows of the tokens sheet are its top-level `tokens:`)
    for (nm in names(o$tokens)) add("tokens", list(output_id = id, name = nm, value = cell(o$tokens[[nm]])))
    after <- rows$report %||% list()
    if (length(after) > before) {
      extra <- after[[length(after)]]
      for (k in setdiff(names(extra), "output_id")) rr[[k]] <- extra[[k]]
      rows$report <- after[-length(after)]
    }
    if (is.null(tpl)) {
      if (inherits(o$content, "tfl_r")) rr$content_code <- cell(o$content)
      if (identical(o$data$source, "code") && !is.null(o$data$code)) rr$data_code <- cell(o$data$code)
      # the ARD's name in the report's program, when not ard
      if (!is.null(o$data$object) && !identical(o$data$object, "ard")) rr$ard_object <- cell(o$data$object)
    }
    add("report", rr)
    }
    # (a reference to the study's list: its rows as the programs get them,
    # each with the reference in its `list` cell, which is what is read back;
    # a list or code the study has not got: the cell alone, no codes -- the
    # study opens, the check and the programs say it)
    for (v in if (want("codelists")) names(.written_codelists(o$codelists))) {
      ref <- if (.cl_is_ref(o$codelists[[v]])) o$codelists[[v]]
      vrows <- if (is.null(ref)) o$codelists[[v]] else .cl_ref_rows_or_cell(ref, v, s$codelists, id)
      for (i in seq_along(vrows)) {
        cl <- vrows[[i]]
        add("codelists", c(list(output_id = id, variable = v, value = cell(cl$value), label = cell(cl$label),
                                order = if (is.null(cl$value)) NA_character_ else as.character(i),
                                under = cell(cl$under), list = if (!is.null(ref)) .cl_ref_cell(ref, paste0("tfl_sheets_from_spec(): ", id, ", ", v)) else NA_character_),
                           lapply(cl[intersect(names(cl), .cl_display_keys)], cell)))
      }
    }
    # a template report: its name and arguments on the templates sheet, and
    # that is all of the template; the items are made again from them
    if (!is.null(tpl) && !report && !need_ard) next
    if (!is.null(tpl)) {
      enc <- .tpl_sheets_encode(id, o$kind, .na_scalar(o$label), tpl, .tpl_set_given(o, s$dir))
      trows[[length(trows) + 1L]] <- enc$row
      tparam_rows <- c(tparam_rows, enc$rows)
      # (its condition rows: the conditions sheet's, analysis_id blank)
      cond_rows <- c(cond_rows, enc$cond)
      # (the arguments the other cells cannot hold -- maps, lists of maps,
      # `~` -- are its template_rows rows of YAML, named here, #1373)
      for (m in enc$maps) tmap_rows[[length(tmap_rows) + 1L]] <- list(output_id = id, param = m)
      if (length(enc$lost)) {
        .sheets_not_kept(sprintf("%s: template arguments the templates sheet cannot hold are not kept: %s",
                                 id, paste(enc$lost, collapse = ", ")))
        note(id, "template", paste0("template arguments the templates sheet cannot hold: ",
                                    paste(enc$lost, collapse = ", ")))
      }
      # (its own items -- data rows, analysis, cards -- are template_rows
      # rows of YAML too, `.data` / `.analysis` / `.content`, named on
      # template_maps, #1379)
      own <- .tpl_own_rows(id, o)
      tparam_rows <- c(tparam_rows, own$rows)
      for (ow in own$rows) tmap_rows[[length(tmap_rows) + 1L]] <- list(output_id = id, param = ow$param)
      if (length(own$lost)) {
        .sheets_not_kept(sprintf("%s: the report's own %s are not kept: no YAML can write them",
                                 id, paste(own$lost, collapse = ", ")))
        note(id, "template", paste0("the report's own ", paste(own$lost, collapse = ", "),
                                    " are not kept: no YAML can write them"))
      }
      next
    }
    code_content <- inherits(o$content, "tfl_r")
    # the datasets a report written by hand reads, and whether it reads its
    # ARD: the listing/figure workbook's figures row
    if (want("listing") && (!is.null(o$data$datasets) || isTRUE(o$data$ard))) {
      fig_rows[[length(fig_rows) + 1L]] <- list(
        output_id = id, datasets = if (!is.null(o$data$datasets)) paste(unlist(o$data$datasets), collapse = " | ") else NA_character_,
        ard = if (isTRUE(o$data$ard)) "TRUE" else NA_character_)
    }
    # the report's ARD analyses and analysis data, whatever its kind
    if (need_ard) {
      adata <- c(adata, .output_adata_rows(o, s))
      for (e in o$ard$objects %||% list()) {
        m <- lapply(e, cell); m$object_id <- m$id; m$id <- NULL
        objs[[length(objs) + 1L]] <- c(list(output_id = id), m)
      }
      it <- .output_analysis_rows(o, cell, if (want("ard")) note else function(...) NULL)
      analyses <- c(analyses, it$analyses)
      cond_rows <- c(cond_rows, it$conditions)
      ards_rows <- c(ards_rows, it$ards)
    }
    if (o$kind == "table") {
      # (without the content group, only a table whose labels give code list
      # rows goes through the bridge and its check)
      if (!code_content && (content || want("codelists") && .content_codes(o$content))) {
        tryCatch(table_rows(o$content, id), error = function(e) note(
          id, "content", paste("its content could not be put on the sheets:", conditionMessage(e))))
      }
    } else if (o$kind == "listing" && want("listing")) {
      lr <- list(output_id = id)
      for (k in c("dataset", "data", "where", "sort")) if (!is.null(o$data[[k]])) lr[[k]] <- cell(o$data[[k]])
      # (its analysis set: its own, else the report's, .data_population();
      # a listing of an analysis data has that data's, on the data's row:
      # only a set written beside it is kept, which the checks refuse,
      # .data_both())
      pop <- if (is.null(o$data[["data"]])) .data_population(o$data, o) else o$data[["population"]]
      if (!all(is.na(unlist(pop)))) lr$population_id <- cell(pop)
      # what the listing sheets' columns cannot say is kept as YAML: the
      # items in the listing's content_more, a column's other arguments in
      # its row's more (read back by .conv_output(): nothing lost)
      more <- list()
      said <- character()
      for (it in if (code_content) list() else o$content) {
        a <- it$args
        if (.card_is_head(it$fn, "listing") && !it$fn %in% said) {
          said <- c(said, it$fn)
          for (cl in a$cols %||% list()) {
            # (a column written as a plain list, as R code or the xlsx import
            # gives it, is the same call)
            if (!inherits(cl, "tfl_call") && is.list(cl) && identical(cl$fn, "listing_col")) {
              cl <- tfl_call("listing_col", cl$args %||% list(), package = cl$package)
            }
            if (!inherits(cl, "tfl_call")) next
            row <- c(list(output_id = id), lapply(cl$args[intersect(names(cl$args), .listing_col_said)], cell))
            rest <- cl$args[setdiff(names(cl$args), .listing_col_said)]
            if (length(rest)) row$more <- .sheet_more_out(rest)
            listing_cols[[length(listing_cols) + 1L]] <- row
          }
          ks <- setdiff(names(a), "cols")
          for (k in intersect(ks, .listing_row_said)) lr[[k]] <- cell(a[[k]])
          if (length(setdiff(ks, .listing_row_said))) {
            more <- c(more, list(tfl_item(it$fn, a[setdiff(ks, .listing_row_said)])))
          }
        } else if (identical(it$fn, "plan_blanks") && identical(names(a), "where") &&
                   identical(a$where, "records") && is.null(lr$blank_row)) {
          lr$blank_row <- "TRUE"
        } else if (identical(it$fn, "plan_paginate_rows") && identical(names(a), "max_rows") &&
                   is.null(lr$max_rows)) {
          lr$max_rows <- cell(a$max_rows)
        } else more <- c(more, list(it))
      }
      if (!is.null(steps_more[[id]])) more <- c(more, list(steps_more[[id]]))
      if (length(more)) lr$content_more <- .sheet_more_out(more, items = TRUE)
      # (its note: its listings row's, as a table's is its tables row's)
      if (!is.null(o$note)) lr$note <- cell(o$note)
      listings[[length(listings) + 1L]] <- lr
    } else if (o$kind == "figure" && want("figures") && (.fig_has_content_card(o) || .fig_is_cards(o, s$dir))) {
      # a figure of items (R/fig_content.R; a content function's card,
      # `- km_curves: {...}`): its data and items as they are,
      # the design list's `content` (read back by .conv_output(), #689)
      # (its template when it is not a style of the series: a style is the
      # report's `template` cell, P10)
      fd <- list(data = o$data$steps, content = .items_to_list(o$content))
      if (!is.null(o$template) && is.null(style_of(o))) fd <- c(list(template = o$template), fd)
      for (k in c("ggplot2_version", "figure", "note")) if (!is.null(o[[k]])) fd[[k]] <- o[[k]]
      figures[[id]] <- fd
      # what the design list has no place for is said, by the report
      # (its analysis set is the planner's population column, .report_set())
      lost <- c(setdiff(names(o$data), c("steps", "code", "datasets", "ard", "source", "population")),
                if (!is.null(o$data$source) && !identical(o$data$source, "code")) "source")
      lost <- c(lost, setdiff(names(o), c(.output_fields, "template", "ggplot2_version",
                                          "figure", "note")))
      if (length(lost)) {
        note(id, "figure", paste0("a figure of items: ", paste(unique(lost), collapse = ", "),
                                   " is not kept (the design list has no place for it)"))
      }
    } else if (o$kind == "figure" && want("figures")) {
      # (a figure designer's layers as its content: an old form)
      if (!code_content && length(o$content)) {
        .old_form_stop("fig_design", paste0("tfl_sheets_from_spec(): report ", id))
      }
      fd <- .fig_design_of_output(o, study$dir)
      fd$template <- if (!is.null(o$template) && is.null(style_of(o))) o$template
      if (!is.null(o$figure)) fd$figure <- o$figure
      # a figure that is its own code and nothing of the designer's has no
      # design (its note none to ride on); else its note is the design
      # list's, as a table's is its tables row's
      if (!(code_content && identical(names(fd), "layers"))) {
        if (!is.null(o$note)) fd$note <- o$note
        figures[[id]] <- fd
      } else if (!is.null(o$note)) {
        note(id, "note", paste0("the figure's note is not kept: a figure of its own code has no ",
                                "design list to hold it"))
      }
    }
  }
  # options.yml's options: have no sheet or column to be put on: said (#689)
  if (want("study") && length(s$options$options)) {
    note(NA_character_, "options", paste0(
      "options.yml options: (", paste(names(s$options$options), collapse = ", "), ") is not kept: no sheet or column holds it"))
  }
  # the study's own lists, by name (defaults.yml `codelists:`): the
  # study_codelists sheet, a code a row in its order, its label when the list
  # has labels (a report's `{list: SEX}` names one); its ADaM metadata: no
  # sheet holds it
  # (its own only: a list its series have stays in the series)
  own_cl <- if (want("codelists")) .study_own_codelists(s$codelists)
  scl_rows <- unlist(lapply(names(own_cl), function(nm) {
    x <- own_cl[[nm]]
    codes <- as.character(names(x) %||% unname(x))
    lab <- if (is.null(names(x))) rep(NA_character_, length(x)) else as.character(unname(x))
    shown <- attr(own_cl, "display")[[nm]]
    lapply(seq_along(codes), function(i) c(list(name = nm, value = codes[[i]], label = lab[[i]],
                                                order = as.character(i)),
                                           lapply(shown[[codes[[i]]]][intersect(names(shown[[codes[[i]]]]), .cl_display_keys)], cell)))
  }), recursive = FALSE)
  if (want("study") && nrow(s$adam_meta$variables %||% data.frame())) {
    note(NA_character_, "adam_meta", paste0(
      "the study's ADaM metadata (defaults.yml adam_meta:) stays in YAML, not on the sheets: ",
      "a study written from the sheets has not got it, so study$adam has no levels from it"))
  }
  # the setup code on the planner sheet's study row
  if (report) {
    planner <- c(list(list(output_id = NA_character_, description = "(every report)",
                           setup_code = if (!is.null(s$study$setup)) cell(s$study$setup) else NA_character_,
                           process_code = NA_character_, section = NA_character_, population = NA_character_,
                           datasets = NA_character_, batches = NA_character_)), planner)
  }
  ard$objects <- .rows_df(objs, .ard_spec_sheets$objects)
  ard$analysis_data <- .rows_df(adata, c("output_id", .ard_spec_sheets$analysis_data))
  ard$analyses <- .rows_df(analyses, .ard_spec_sheets$analyses)
  ard$conditions <- .rows_df(cond_rows, .ard_spec_sheets$conditions)
  ard$ards <- .rows_df(ards_rows, .ard_spec_sheets$ards)

  # the table and report sheets as data frames (the study sheet from study.yml's
  # settings, and its key `rounding` from the study's options.yml `rounding:`)
  table <- list()
  # every report's file and program go back to the report sheet's study row
  fp <- if (report) settings[intersect(c("file", "program"), names(settings))]
  # (the default style is the default rows' page configuration; its name
  # stays a study row; the rounding is the study's, study_sheet())
  table$study <- if (want("study")) study_sheet() else
    data.frame(key = character(), value = character(), stringsAsFactors = FALSE)
  # (a sheet's group; the others are the table content)
  of <- c(codelists = "codelists", stats::setNames(rep("report", length(.ard_spec_pattern_sheets)),
                                                   .ard_spec_pattern_sheets))
  for (sh in c(names(.ard_spec_schema()), .ard_spec_pattern_sheets)) {
    g <- if (sh %in% names(of)) of[[sh]] else "content"
    table[[sh]] <- .rows_df(if (want(g)) rows[[sh]] else list(),
                            c("output_id", setdiff(.sheet_columns(sh), "output_id")))
  }
  if (length(fp)) {
    rp <- table$report
    i <- which(is.na(rp$output_id))
    if (!length(i)) { rp[nrow(rp) + 1L, ] <- NA; i <- nrow(rp) }
    for (k in names(fp)) { if (!k %in% names(rp)) rp[[k]] <- NA_character_; rp[[k]][i[1L]] <- cell(fp[[k]]) }
    table$report <- rp
  }
  # a report's note: its tables row's
  for (id in if (content) names(outs)) {
    nt <- outs[[id]]$note
    if (is.null(nt) || !identical(outs[[id]]$kind, "table")) next
    tb <- table$tables
    i <- match(id, tb$output_id)
    if (is.na(i)) { tb[nrow(tb) + 1L, ] <- NA; i <- nrow(tb); tb$output_id[i] <- id }
    if (!"note" %in% names(tb)) tb$note <- NA_character_
    tb$note[i] <- as.character(nt)
    table$tables <- tb
  }
  # a table's normalize_ard() arguments: what the columns can say (overall,
  # stack, stack_sep, stack_nest) is always on its tables row; when reading
  # the row (and the report's hierarchical analysis) gives all the
  # arguments back, that is all; else the rest -- hierarchy, keys,
  # drop_contexts, drop_key_variables, which have no column, or a hierarchy
  # other than the first hierarchical analysis's -- is an item in
  # content_more, possibly with no arguments (.nz_with_row() reads the two
  # together)
  for (id in if (content) names(norm_rows)) {
    a <- norm_rows[[id]]
    tb <- table$tables
    i <- match(id, tb$output_id)
    if (is.na(i)) { tb[nrow(tb) + 1L, ] <- NA; i <- nrow(tb); tb$output_id[i] <- id }
    put <- function(col, v) { if (!col %in% names(tb)) tb[[col]] <<- NA_character_; tb[[col]][i] <<- v }
    if (!is.null(a[["overall"]])) put("overall_label", as.character(a[["overall"]]))
    if (!is.null(a[["stack"]])) {
      put("stack", paste(vapply(names(a[["stack"]]), function(n) {
        v <- a[["stack"]][[n]]
        parts <- if (is.list(v)) vapply(v, function(p) paste(unlist(p), collapse = " * "), "") else v
        paste0(n, " = ", paste(parts, collapse = ", "))
      }, ""), collapse = " | "))
      if (!is.null(a[["stack_sep"]])) put("stack_sep", q(as.character(a[["stack_sep"]])))
      if (isTRUE(a[["stack_nest"]])) put("stack_nest", "TRUE")
    }
    table$tables <- tb
    got <- tryCatch(.conv_normalize_args(list(tables = tb), ard, id), error = function(e) NULL)
    # (an overall runs only with a hierarchy: one a card leaves to the ARD is the
    # one read back; a stack alone runs without, so its missing hierarchy means something)
    if (!is.null(got) && !is.null(a[["overall"]]) && is.null(a[["hierarchy"]]) && !is.null(got[["hierarchy"]])) {
      a[["hierarchy"]] <- got[["hierarchy"]]
    }
    # (nothing read back: the report's normalize_ard() with no arguments is
    # not made again from the row, so it is kept as it is)
    if (is.null(got) || !length(got) || !identical(.nz_canon(got), .nz_canon(a))) {
      # (a stack_sep / stack_nest with no stack: the row cannot say it)
      on_row <- c("overall", "stack", if (!is.null(a[["stack"]])) c("stack_sep", "stack_nest"))
      rest <- a[setdiff(names(a), on_row)]
      more_rows[[id]] <- c(list(tfl_item("normalize_ard", rest)), more_rows[[id]])
    }
  }
  # (a table's data steps that are not all R: with its items)
  for (id in if (content) names(steps_more)) {
    if (identical(outs[[id]]$kind, "table")) more_rows[[id]] <- c(more_rows[[id]], list(steps_more[[id]]))
  }
  # a table's items the sheets cannot say on its tables row (content_more)
  for (key in if (content) names(more_rows)) {
    tb <- table$tables
    oid <- if (identical(key, ".defaults")) NA_character_ else key
    i <- match(oid, tb$output_id)
    if (is.na(i)) { tb[nrow(tb) + 1L, ] <- NA; i <- nrow(tb); tb$output_id[i] <- oid }
    if (!"content_more" %in% names(tb)) tb$content_more <- NA_character_
    tb$content_more[i] <- .sheet_more_out(more_rows[[key]], items = TRUE)
    table$tables <- tb
  }
  if (!want("ard")) ard <- lapply(ard, function(d) d[0L, , drop = FALSE])
  out <- list(table = table, planner = .rows_df(planner, c("output_id", "description", "setup_code", "process_code",
                                                     "section", "population", "datasets", "batches")),
       ard = ard,
       listing = list(listings = .rows_df(listings, .listing_sheets$listings),
                      listing_cols = .rows_df(listing_cols, .listing_sheets$listing_cols),
                      figures = .rows_df(fig_rows, c("output_id", "datasets", "ard"))),
       figures = figures,
       study = if (want("study") && !is.null(s$study)) structure(s$study, study_dir = s$dir),
       templates = .rows_df(trows, c("output_id", "kind", "label", "population", "template", "by",
                                     "where", "args")),
       template_rows = .rows_df(tparam_rows, c("output_id", "param", "value", "label")),
       template_maps = .rows_df(tmap_rows, c("output_id", "param")),
       study_codelists = .rows_df(scl_rows %||% list(), .study_codelists_columns),
       study_options = list(tokens = if (want("study")) s$options$tokens %||% list() else list()),
       not_converted = if (length(nc)) do.call(rbind, nc) else
         data.frame(output = character(), part = character(), reason = character(), stringsAsFactors = FALSE))
  attr(out, "not_expanded") <- not_expanded
  # the template each expanded report came from, an inner sheet of the table
  # sheets (`_templates`, no part of their grammar, never written to a file):
  # tfl_review_spec() leaves a template's own variables and cells rows out of
  # T02 and T04 by it (SR1510)
  if (content && length(expanded_from)) {
    out$table[["_templates"]] <- structure(
      data.frame(output_id = names(expanded_from), template = unname(expanded_from),
                 stringsAsFactors = FALSE), study_dir = s$dir)
  }
  out
}

# Do a table's items give code list rows through the bridge?  Only a label of
# a column the plan makes does (a stack's pair, the statistics' groups)
.content_codes <- function(items) {
  own <- c(".stat_group", unlist(lapply(items, function(it) {
    n <- if (.card_is_data_step(it$fn)) names(it$args[["stack"]])
    c(n, if (length(n)) paste0(n, "_level"))
  })))
  any(vapply(items, function(it) any(names(it$args) %in% own), NA))
}

# a sheet's columns as the readers know them (the schema's, else the
# report half's)
.sheet_columns <- function(sh) {
  sc <- .ard_spec_schema()[[sh]]
  if (!is.null(sc)) return(sc)
  switch(sh,
    report = c("output_id", "type", "template", "file", "program", "pattern", "extends"),
    page = "output_id",
    header = , footer = , titles = , footnotes = c("output_id", "line", "left", "center", "right",
                                                   "row_height_twips"),
    tokens = c("output_id", "name", "value"),
    "output_id")
}

# a value as a sheet's cell: a vector `a | b`, an !r its text, an !unset
# "(none)", a logical TRUE / FALSE, a map or a call: not a cell (NA)
.sheet_cell <- function(v) {
  if (is.null(v)) return(NA_character_)
  if (inherits(v, "tfl_unset")) return("(none)")
  if (inherits(v, "tfl_r")) return(as.character(v))
  if (inherits(v, "tfl_call")) return(NA_character_)
  # (a field left blank: a blank cell, not the text NA)
  if (is.atomic(v) && length(v) == 1L && is.na(v)) return(NA_character_)
  if (is.list(v)) {
    if (!is.null(names(v))) return(NA_character_)
    v <- unlist(v)
  }
  if (is.logical(v)) v <- ifelse(v, "TRUE", "FALSE")
  paste(as.character(v), collapse = " | ")
}

# A map's fields as sheet cells, a `where` as ONE condition (.where_flat():
# a list of conditions is "and", never the " | " of the lists that mean each)
.cells_with_where <- function(e, cell) {
  m <- lapply(e, cell)
  if (is.list(e) && !is.null(e[["where"]]) && !inherits(e[["where"]], c("tfl_unset", "tfl_call"))) {
    m["where"] <- list(.where_flat(e[["where"]], paste0("`", as.character(unlist(e[["id"]]) %||% "?")[1L], "`, `where`")))
  }
  m
}

# An item's rows (its conditions: a data frame or a list of maps; its
# ards: a list of maps) as sheet rows: output_id, analysis_id, row, then
# the row's cells (`cell`); a row's own analysis_id as row_analysis_id
.item_rows_out <- function(rows, output_id, analysis_id, cell = .sheet_cell) {
  if (is.null(rows) || !length(rows)) return(list())
  if (is.data.frame(rows)) {
    rows <- lapply(seq_len(nrow(rows)), function(k) lapply(rows, function(v) {
      e <- v[[k]]
      if (is.list(v) && !inherits(e, "tfl_r")) unlist(e) else e
    }))
  }
  if (!is.list(rows) || !is.null(names(rows))) return(list())
  lapply(seq_along(rows), function(k) {
    m <- .cells_with_where(rows[[k]], cell)
    if (!is.null(m$analysis_id)) { m$row_analysis_id <- m$analysis_id; m$analysis_id <- NULL }
    c(list(output_id = output_id, analysis_id = analysis_id, row = as.character(k)), m)
  })
}

# An item's levels (a map: a variable, its levels) as a cell, `VAR = expr |
# ...`: a text "a" (or several, c("a", "b")) as R, an !r as written
.levels_cell <- function(lv) {
  rhs <- vapply(lv, function(v) {
    if (inherits(v, "tfl_r")) return(as.character(unclass(v)))
    # (a data row's `{order_by: <variable>}`)
    if (is.list(v) && identical(names(v), "order_by")) return(sprintf("order_by(%s)", as.character(v$order_by)))
    v <- as.character(unlist(v))
    paste(deparse(if (length(v) == 1L) v[[1L]] else v), collapse = "")
  }, "")
  paste(sprintf("%s = %s", names(lv), rhs), collapse = " | ")
}

# The levels cell as the map it was: a text or several as text, else !r
.levels_map <- function(x) {
  parts <- .split_bar(x)
  if (!length(parts)) return(NULL)
  out <- list()
  for (p in parts) {
    v <- trimws(sub("=.*$", "", p))
    rhs <- trimws(sub("^[^=]*=", "", p))
    e <- tryCatch(str2lang(rhs), error = function(e) NULL)
    val <- if (is.character(e) && length(e) == 1L) {
      e
    } else if (is.call(e) && identical(e[[1L]], as.name("order_by")) && length(e) == 2L) {
      list(order_by = as.character(e[[2L]]))
    } else if (is.call(e) && identical(e[[1L]], as.name("c")) &&
               all(vapply(as.list(e)[-1L], is.character, NA))) {
      as.list(vapply(as.list(e)[-1L], identity, ""))
    } else tfl_r(rhs)
    out[v] <- list(val)
  }
  out
}

# An analysis's keys as the analyses sheet carries them (#924, #925): one
# rule, so that cell() drops nothing.
#   - a key the sheet has a column for (or the reader knows, .yaml_known_keys)
#     whose value is a map (formats: {mean: 2}, derive: {X: <R>}): its
#     pieces `name = value`, `|` between them, as the column's text says
#     them (formats: [mean=2], derive: "X = <R>");
#   - any other key is an argument of the analysis's function (stat_label,
#     fmt_fun, conf.level, ...): `name = <R>` added to its args, the
#     function's positional dots (ard_stack()'s analyses) each unnamed; an
#     !unset argument is not given.
# What cannot be carried stops, naming the key and the analysis: a map
# whose values are not single values, a key that args gives too.
.analysis_keys_carried <- function(a, output_id) {
  who <- sprintf("analysis %s (report %s)", a$id %||% "?", output_id %||% "?")
  known <- .yaml_known_keys$analysis
  for (k in intersect(names(a), setdiff(known, c("ref", "where")))) {
    v <- a[[k]]
    if (!is.list(v) || is.object(v) || is.null(names(v)) || !length(v)) next
    # (`missing_under`: {variable: {parent: level}}, plan_nest()'s form; its text
    # `variable = parent: level`, `|` between them)
    if (identical(k, "missing_under") && all(vapply(v, function(e) is.list(e) && length(e) == 1L &&
          !is.null(names(e)) && is.atomic(e[[1L]]) && length(e[[1L]]) == 1L, NA))) {
      a[[k]] <- paste(sprintf("%s = %s: %s", names(v), vapply(v, function(e) names(e), ""),
                              vapply(v, function(e) as.character(e[[1L]]), "")), collapse = " | ")
      next
    }
    if (identical(k, "missing_under")) {
      # (written by the template from the report's `nest`: the name the user knows)
      bad <- names(v)[!vapply(v, function(e) is.list(e) && length(e) == 1L && !is.null(names(e)) &&
                                is.atomic(e[[1L]]) && length(e[[1L]]) == 1L, NA)]
      .ard_stop(sprintf(paste0("%s: `nest` puts a variable under one level of one other variable ",
                               "({nested variable: {parent variable: level}}); %s has more or none."),
                        who, paste(bad, collapse = ", ")))
    }
    one <- vapply(v, function(e) (is.atomic(e) && length(e) == 1L) || inherits(e, "tfl_r"), NA)
    if (!all(one)) {
      .ard_stop(sprintf("%s: `%s` is a map of single values (name: value); %s is not one.",
                        who, k, paste(names(v)[!one], collapse = ", ")))
    }
    a[[k]] <- paste(sprintf("%s = %s", names(v), vapply(v, function(e) as.character(unclass(e)), "")),
                    collapse = " | ")
  }
  more <- setdiff(names(a), known)
  if (!length(more)) return(a)
  # (an !unset args gives nothing: the keys are the arguments then)
  args <- if (!is.null(a$args) && !inherits(a$args, "tfl_unset")) .sheet_cell(a$args) else NA_character_
  twice <- intersect(more, .args_given(args))
  if (length(twice)) {
    .ard_stop(sprintf("%s: `%s` is written as a key and in args; write it once.",
                      who, paste(twice, collapse = "`, `")))
  }
  dots <- tryCatch(tfl_schema(as.character(a$method %||% ""))$dots, error = function(e) NULL)
  pos <- if (identical(dots$style, "positional")) dots$key
  put <- unlist(lapply(more, function(k) {
    v <- a[[k]]
    if (inherits(v, "tfl_unset")) return(character())
    if (identical(k, pos) && is.list(v) && !is.object(v) && is.null(names(v))) {
      return(vapply(v, .analysis_arg_r, ""))
    }
    paste0(.spec_name(k), " = ", .analysis_arg_r(v))
  }))
  a[more] <- NULL
  if (length(put)) a$args <- paste(c(if (!is.na(args)) args, put), collapse = ", ")
  a
}

# A value of an analysis's key as R: an !r its text, a call its function
# with its arguments, a map list(), a list of single values of one type c()
.analysis_arg_r <- function(v) {
  conv <- function(x) {
    if (inherits(x, "tfl_r")) return(.spec_expr(paste(as.character(unclass(x)), collapse = "\n")))
    if (inherits(x, "tfl_call")) {
      fn <- if (!is.null(x$package) && !grepl("::", x$fn, fixed = TRUE)) {
        paste0(x$package, "::", x$fn)
      } else x$fn
      return(do.call(.spec_call, c(list(fn), lapply(x$args, conv))))
    }
    if (is.list(x) && !is.object(x)) {
      flat <- is.null(names(x)) && length(x) &&
        all(vapply(x, function(e) is.atomic(e) && length(e) == 1L, NA)) &&
        length(unique(vapply(x, function(e) class(e)[1L], ""))) == 1L
      return(if (flat) unlist(x) else lapply(x, conv))
    }
    x
  }
  .spec_code_line(conv(v))
}

# An analysis with analysis_ids (a variable's analysis_id) as an analysis a
# variable, as a template's `analyses: {per: variable, ids}` makes them
# (.item_per_variable()); a list of one analysis without.  An id for a
# variable the analysis has not stops.
.analysis_ids_split <- function(a, output_id) {
  if (!is.list(a)) return(list(a))
  ids <- a$analysis_ids
  a$analysis_ids <- NULL
  if (is.null(ids) || inherits(ids, "tfl_unset") || !length(ids)) return(list(a))
  vars <- as.character(unlist(a$variables))
  bad <- setdiff(names(ids), vars)
  if (is.null(names(ids)) || length(bad)) {
    .ard_stop(sprintf("analysis %s (report %s): `analysis_ids` is a map of its variables (%s); %s is not one.",
                      a$id %||% "?", output_id %||% "?", paste(vars, collapse = ", "),
                      paste(if (length(bad)) bad else "a list", collapse = ", ")))
  }
  .item_per_variable(a, ids)
}

# rows (named lists of cells) as a data frame of text with the columns
# given first, then the rows' others
.rows_df <- function(rows, cols) {
  cols <- c(cols, setdiff(unique(unlist(lapply(rows, names))), cols))
  d <- lapply(cols, function(cn) vapply(rows, function(r) {
    v <- r[[cn]]
    if (is.null(v) || !length(v)) NA_character_ else as.character(v)[1L]
  }, "", USE.NAMES = FALSE))
  structure(d, names = cols, class = "data.frame", row.names = .set_row_names(length(rows)))
}

# normalize_ard()'s arguments in one form to compare (the sheets give them
# back as a bar-split vector, YAML may hold a list of single values): names
# in order, a list of single values as a vector
.nz_canon <- function(x) {
  if (is.list(x)) {
    x <- lapply(unclass(x), .nz_canon)
    if (!is.null(names(x))) x <- x[order(names(x))]
    else if (length(x) && all(vapply(x, function(e) is.atomic(e) && length(e) == 1L, NA))) x <- unlist(x)
    return(x)
  }
  attributes(x) <- NULL
  x
}

# A table's normalize_ard() item from content_more with the tables row's
# overall_label, stack, stack_sep and stack_nest on it, where the row has
# them (they win over the same names in the item): the item holds what the
# columns cannot say, and its arguments stand as written -- the hierarchy
# comes from it, not from the hierarchical analysis.  `tables`: the table's
# tables rows (the first is read).  With none or two such items, `items` as
# they are (a second normalize_ard() is whole, with no row).
.nz_with_row <- function(items, tables) {
  is_nz <- vapply(items, function(it) .card_is_data_step(it$fn), NA)
  if (sum(is_nz) != 1L || !is.data.frame(tables) || !nrow(tables)) return(items)
  # (a table's own row, not the defaults' blank one)
  t <- tables
  if ("output_id" %in% names(t) && any(!is.na(t$output_id))) t <- t[!is.na(t$output_id), , drop = FALSE]
  t <- t[1L, , drop = FALSE]
  t$output_id <- "x"
  row <- .conv_normalize_args(list(tables = t), NULL, "x")
  k <- which(is_nz)
  args <- items[[k]]$args %||% list()
  for (n in intersect(names(row), c("overall", "stack", "stack_sep", "stack_nest"))) args[n] <- list(row[[n]])
  items[[k]]$args <- args
  items
}

# a table's rework step: the first `!r` among its data steps (a figure's
# steps are maps, not R)
.first_r_step <- function(steps) {
  for (s in steps %||% list()) if (inherits(s, "tfl_r")) return(as.character(s))
  NA_character_
}

# A table's or listing's data steps in the planner sheet's process_code, R
# that tflplanner pastes into the program and edits as R: one `!r` step as
# its text; several, their texts with a separator line between them (a
# comment, .steps_sep), which .steps_from_cell() splits on -- every step
# as it was (#689).  NA when a step is not R (the caller keeps the steps
# whole in content_more).
.steps_sep <- "# ---- step ----"
.steps_cell <- function(steps) {
  steps <- .data_steps_in(list(steps = steps))$steps
  if (!length(steps) || !all(vapply(steps, inherits, NA, "tfl_r"))) return(NA_character_)
  paste(vapply(steps, as.character, ""), collapse = paste0("\n", .steps_sep, "\n"))
}
.steps_from_cell <- function(txt) {
  txt <- gsub("\r\n?", "\n", txt)
  l <- strsplit(txt, "\n", fixed = TRUE)[[1L]]
  at <- trimws(l) == .steps_sep
  if (!any(at)) return(list(tfl_r(txt)))
  k <- cumsum(at)
  st <- lapply(split(l[!at], k[!at]), function(x) paste(x, collapse = "\n"))
  unname(lapply(Filter(function(x) nzchar(trimws(x)), st), tfl_r))
}
# The entry of content_more that keeps a report's data steps the planner
# row cannot hold (`- rework: {steps: [...]}`): no card, the sheets' own
.more_steps_fn <- "rework"
# The steps content_more keeps, NULL when none
.steps_from_more <- function(txt) {
  if (!length(txt)) return(NULL)
  more <- do.call(c, c(list(list()), lapply(txt, .sheet_more_in, items = TRUE)))
  for (it in more) if (identical(it$fn, .more_steps_fn) && length(it$args$steps)) return(it$args$steps)
  NULL
}

.page_known <- c("header", "footer", "titles", "footnotes", "tokens", "page", "report",
                 "rtf_page", "rtf_style", "rtf_document", "rtf_tables", "rtf_titles", "rtf_footnotes",
                 "rtf_figures", "rtf_header", "rtf_footer", "generate_rtfreport")

# `page:`'s rtfreporter arguments as the page and report sheets' columns
# (the inverse of the converter's .page_put()): list(page = , report = ),
# each a named list of cells
.page_columns <- function(page) {
  cell <- .sheet_cell
  page <- .page_old_format_check(page)
  pr <- list(page = list(), report = list())
  for (sh in names(.page_map)) {
    m <- .page_map[[sh]]
    for (col in names(m)) {
      fn <- sub("[.].*$", "", m[[col]])
      arg <- if (grepl(".", m[[col]], fixed = TRUE)) sub("^[^.]*[.]", "", m[[col]]) else col
      # (a call written `!unset` -- left out -- has no arguments: no cell)
      v <- if (is.list(page[[fn]])) page[[fn]][[arg]]
      # (a call -- a watermark's look, rtf_watermark() -- is no cell: page_more)
      if (!is.null(v) && !inherits(v, "tfl_call")) pr[[sh]][[col]] <- cell(v)
    }
  }
  ft <- page$rtf_document$font_table
  # (a family per script slot, a language per slot: "latin = X | east_asian = Y")
  slots <- function(v) {
    v <- .font_slots_value(v)
    if (is.null(names(v))) cell(v) else paste(names(v), "=", unname(v), collapse = " | ")
  }
  if (length(ft) && !is.null(ft[[1L]]$name)) pr$page$font <- slots(ft[[1L]]$name)
  if (length(page$rtf_document$font_lang)) pr$page$font_lang <- slots(page$rtf_document$font_lang)
  if (inherits(page$header, "tfl_unset")) pr$report$page_header <- "FALSE"
  if (inherits(page$footer, "tfl_unset")) pr$report$page_footer <- "FALSE"
  for (a in c("width_twips", "height_twips")) {
    v <- page$rtf_figures[[a]]
    if (!is.null(v)) pr$report[[if (a == "width_twips") "figure_width_in" else "figure_height_in"]] <-
      if (is.numeric(v)) format(v / 1440) else cell(v)
  }
  for (k in names(page$report)) pr$report[[k]] <- cell(page$report[[k]])
  # what no column says (the titles' row height, the bands' look, a second
  # font ...): kept as YAML in the page sheet's page_more, read back as it was
  more <- .page_more(page)
  if (length(more)) {
    txt <- yaml::as.yaml(.calls_out(more), indent.mapping.sequence = TRUE,
                         handlers = .yaml_out_handlers())
    pr$page$page_more <- sub("\n$", "", txt)
  }
  pr
}

# The rtfreporter arguments of a page no page or report sheet column says:
# list(<fn> = list(<arg> = value)); a font table of more than one font whole
.page_more <- function(page) {
  page <- .page_old_format_check(page)
  said <- character()
  for (sh in names(.page_map)) {
    m <- .page_map[[sh]]
    said <- c(said, ifelse(grepl(".", m, fixed = TRUE), m, paste(m, names(m), sep = ".")))
  }
  said <- c(said, "rtf_document.font_lang", "rtf_figures.width_twips", "rtf_figures.height_twips")
  if (inherits(page$rtf_document$watermark, "tfl_call")) {
    said <- setdiff(said, "rtf_document.watermark")
  }
  ft <- page$rtf_document$font_table
  if (length(ft) <= 1L) said <- c(said, "rtf_document.font_table")
  out <- list()
  for (fn in intersect(names(page), c("rtf_page", "rtf_style", "rtf_document",
                                      "rtf_tables", "rtf_figures", "rtf_titles", "rtf_footnotes",
                                      "rtf_header", "rtf_footer", "generate_rtfreport"))) {
    a <- page[[fn]]
    if (!is.list(a) || inherits(a, "tfl_unset")) next
    for (k in names(a)) if (!paste(fn, k, sep = ".") %in% said) out[[fn]][[k]] <- a[[k]]
  }
  out
}
