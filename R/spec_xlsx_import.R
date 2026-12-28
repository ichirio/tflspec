# Taking a workbook of the flat view back into the YAML spec: only the rows
# the workbook holds, each matched by its key to the item it came from.
# What the workbook cannot hold (content, !r structures, calls) is not
# touched.  Design: spec-format-redesign 5 (the round trip's guarantee).

#' Take an edited flat-view workbook back into the YAML spec
#'
#' The workbook [tfl_write_spec_xlsx()] wrote, edited in Excel, read back:
#' each row is matched by its key (`toc`: `id`; `datasets`: `dataset`;
#' `populations`: `id`; `analysis_data` and `analyses`: `output_id` + `id`;
#' `codelists`: `output_id` + `variable` + `value` (every row names its report); `tokens`: `output_id` +
#' `name`; `header` / `footer` / `titles` / `footnotes`: `output_id` +
#' `line` (a line number, or `first 4` / `last 1` for an entry of the
#' `first:` / `last:` block, `first` with `(none)` for the block's own
#' `!unset`; any other line stops); `page` / `report`: `output_id`; `listing_cols`: `output_id` +
#' `vars`) and the item it names is updated with the row's cells; a row
#' with a new key is added; an item the workbook no longer has is reported
#' (`missing`), not removed.  Cells read as the converter reads sheets: `a
#' | b` a list, `(none)` an `!unset`, the columns that hold R as `!r`.
#' The workbook holds reports only: a row with no `output_id` on the page and
#' table sheets (a study-wide look row) is an old form that stops -- a look
#' is edited per series, in that series' copy; no series copy is written.  (The
#' `tokens` sheet's rows with no report are `study.yml`'s `tokens:`: read back.)
#' Nothing else of the YAML files changes: a line's height
#' (`row_height_twips`), which the workbook has no column for, stays as it
#' is.  The `records` and `objects` sheets are written but not read back; a
#' change made to one in the workbook is said in a message and listed in
#' `ignored`.  A code list that refers to one of the study's lists (its
#' `list` cell, [tfl_read_study_spec()]) is read back as the cell says; its
#' rows are the study's codes and labels, and an edit to them is said in a
#' message and listed in `ignored` (`codelists: <report> / <variable>`).
#' The rows of one variable that give different `list` cells (one blank and
#' one not, too) stop the import.  Before it writes, the
#' changed files are checked as [tfl_check_spec()] checks a study (on a
#' scratch copy, no data, no build): an `error` row the files did not have
#' already (a code list or code the study has not got, a report that cannot
#' be read, ...) stops the import, naming each, and nothing is written.
#' Errors the files already had do not stop it.
#'
#' @param dir The study folder (or its `spec/`).
#' @param path The workbook.
#' @param write Write the changed YAML files? `FALSE` only reports.
#' @return Invisibly, a list: `changes` (a data frame: `sheet`, `key`,
#'   `column`, `from`, `to`), `added` (keys new to the spec), `missing`
#'   (keys of the spec the workbook lacks), `ignored` (the sheets that were
#'   changed in the workbook but are not read back, `records` and `objects`,
#'   and the reports' code lists whose rows of a reference were edited;
#'   each also said in a message), `files` (written).
#' @keywords internal
#' @noRd
# The import from Excel is off the package's surface (tflspec#1473): the code
# and its tests stay.  To bring it back: `@export` in place of the two tags
# above, roxygen2::roxygenise(), and its entries in _pkgdown.yml.
tfl_import_spec_xlsx <- function(dir, path, write = TRUE) {
  if (!file.exists(path)) stop("tfl_import_spec_xlsx(): no file ", path, call. = FALSE)
  spec <- .spec_dir(dir)
  sheets <- readxl::excel_sheets(path)
  rd <- function(s) if (s %in% sheets) as.data.frame(readxl::read_excel(path, s, col_types = "text"), stringsAsFactors = FALSE) else NULL
  st <- .imp_state()
  touched <- character()

  # the files, read as plain lists (the tags kept), written only when changed
  files <- list()
  get_file <- function(rel) {
    if (is.null(files[[rel]])) {
      f <- file.path(if (identical(rel, "study.yml")) dir else spec, rel)
      y <- if (file.exists(f)) .yaml_read(f, handlers = .yaml_handlers()) %||% list() else list()
      # (`y0`: the file as read, for the check before writing)
      files[[rel]] <<- list(path = f, y = y, y0 = y)
    }
    files[[rel]]$y
  }
  set_file <- function(rel, y) { files[[rel]]$y <<- y; touched <<- union(touched, rel) }
  out_rel <- function(id) {
    f <- list.files(file.path(spec, "outputs"), paste0("^", id, "\\.ya?ml$"), recursive = TRUE, full.names = TRUE)
    if (length(f)) sub(paste0("^", normalizePath(spec, "/"), "/"), "", normalizePath(f[1L], "/")) else file.path("outputs", paste0(id, ".yml"))
  }
  scope_rel <- function(output_id) {
    if (is.na(output_id) || !nzchar(output_id)) "defaults.yml"
    # (a `@<name>` scope, a page configuration of the sheets, is an old
    # form: a study's other style is a definition of its copied series, Q-C)
    else if (startsWith(output_id, "@")) {
      .old_form_stop("sheet_style_rows", "tfl_import_spec_xlsx()",
                     was = sprintf("the rows of %s (a page configuration of the sheets)",
                                   sQuote(output_id, FALSE)))
    }
    else out_rel(output_id)
  }

  # the page of a scope: a report's `page:`; the defaults' is the study's
  # `page_standard` page of its copied series (.study_default_page()), which
  # the workbook does not change: a change to the default rows stops
  page_orig <- list()
  page_fixed <- paste0("the default page rows are the study's page, the style `page_standard` of its ",
                       "copied series (spec/series/<series>/templates/page_standard.yml); change it there, not in ",
                       "the workbook.")
  page_get <- function(rel) {
    y <- get_file(rel)
    if (!identical(rel, "defaults.yml")) return(y$page %||% list())
    pg <- .page_resolve(.study_default_page(tfl_read_study_spec(dir)), NULL, NULL)
    if (is.null(page_orig[[rel]])) page_orig[[rel]] <<- pg
    pg
  }
  page_set <- function(rel, page) {
    # (the default page as the file says it, unchanged: the file is not written)
    if (identical(rel, "defaults.yml") && identical(page, page_orig[[rel]])) return(invisible())
    if (identical(rel, "defaults.yml") && !is.null(page_fixed)) {
      stop("tfl_import_spec_xlsx(): ", page_fixed, call. = FALSE)
    }
    y <- get_file(rel)
    y$page <- page
    set_file(rel, y)
  }

  # a list of maps (rows) under `path_in` of the file `rel`, updated by key
  update_rows <- function(sheet, rel, path_in, key_cols, id_col = NULL, r_cols = character(), list_cols = character(), rename = character()) {
    d <- rd(sheet)
    if (is.null(d) || !nrow(d)) return()
    y <- get_file(rel)
    rows <- .get_in(y, path_in) %||% list()
    seen <- character()
    for (i in seq_len(nrow(d))) {
      key <- paste(vapply(key_cols, function(k) .na_scalar(d[[k]][i]), ""), collapse = " / ")
      seen <- c(seen, key)
      m <- list()
      for (cn in setdiff(names(d), c("output_id", key_cols[key_cols == "output_id"]))) {
        v <- .conv_cell(d[[cn]][i], cn, r_cols, list_cols, function(...) NULL, NA, sheet, i)
        nm <- if (cn %in% names(rename)) rename[[cn]] else cn
        if (!is.null(v)) m[[nm]] <- v
      }
      kvals <- lapply(key_cols[key_cols != "output_id"], function(k) if (k %in% names(rename)) rename[[k]] else k)
      j <- .find_row(rows, kvals, vapply(key_cols[key_cols != "output_id"], function(k) .na_scalar(d[[k]][i]), ""))
      if (is.na(j)) {
        rows[[length(rows) + 1L]] <- m
        st$added <- c(st$added, paste0(sheet, ": ", key))
      } else {
        for (nm in names(m)) {
          old <- rows[[j]][[nm]]
          if (!identical(.flat_text(old), .flat_text(m[[nm]]))) {
            st$changes[[length(st$changes) + 1L]] <- data.frame(
              sheet = sheet, key = key, column = nm, from = .flat_text(old), to = .flat_text(m[[nm]]), stringsAsFactors = FALSE)
            rows[[j]][[nm]] <- m[[nm]]
          }
        }
      }
    }
    have <- vapply(rows, function(r) paste(vapply(key_cols[key_cols != "output_id"], function(k) {
      nm <- if (k %in% names(rename)) rename[[k]] else k
      .flat_text(r[[nm]]) }, ""), collapse = " / "), "")
    keyed_seen <- vapply(seen, function(k) sub("^[^/]* / ", "", k), "")
    gone <- setdiff(have, c(keyed_seen, seen))
    if (length(gone)) st$missing <- c(st$missing, paste0(sheet, ": ", gone))
    y <- .set_in(y, path_in, rows)
    set_file(rel, y)
  }

  # a code list is a report's: a row with no report stops the import, as in a table spec
  .codelists_check(rd("codelists"))

  # the sheets hold reports only: a row with no report on the page and table
  # sheets (a study-wide look row) is a series edit, an old form (#1078)
  # (the tokens sheet's rows with no report are study.yml's `tokens:`, read back)
  look <- setdiff(unique(c(setdiff(names(.ard_spec_schema()), c("codelists", "digits")), .ard_spec_pattern_sheets)),
                  "tokens")
  .conv_study_rows_stop(stats::setNames(lapply(look, rd), look), "tfl_import_spec_xlsx()")

  # the records and objects sheets are written but not read back: a sheet
  # that was edited in Excel is said, per sheet, not ignored in silence (#689)
  no_note <- function(...) NULL
  was <- tryCatch({
    s0 <- tfl_read_study_spec(dir)
    o0 <- suppressWarnings(tfl_read_outputs(dir, skip_bad = TRUE))
    list(records = .flat_records_rows(s0, no_note),
         objects = c(.flat_study_objects_rows(s0, no_note),
                     unlist(lapply(names(o0), function(id) .flat_report_objects_rows(o0[[id]], id, no_note)),
                            recursive = FALSE)))
  }, error = function(e) list())
  for (sh in names(was)) {
    d <- rd(sh)
    if (!is.null(d) && .flat_sheet_edited(d, was[[sh]])) {
      st$ignored <- c(st$ignored, sh)
      message("tfl_import_spec_xlsx(): the ", sh, " sheet was changed in the workbook; the import does not read it, ",
              "so the change is not taken in (edit data.yml, or the report's analysis: objects).")
    }
  }

  # study-wide rows
  update_rows("toc", "toc.yml", "outputs", "id", list_cols = c("sets", "datasets"))
  update_rows("datasets", "data.yml", "datasets", "dataset", r_cols = "derive")
  update_rows("populations", "data.yml", "populations", "id", r_cols = c("where", "derive"))
  # rows by report (or defaults)
  by_scope <- function(sheet, fun) {
    d <- rd(sheet)
    if (is.null(d) || !nrow(d)) return()
    oid <- if ("output_id" %in% names(d)) d$output_id else rep(NA_character_, nrow(d))
    for (sc in unique(ifelse(is.na(oid), "", oid))) {
      part <- d[ifelse(is.na(oid), "", oid) == sc, , drop = FALSE]
      fun(if (nzchar(sc)) sc else NA_character_, part)
    }
  }
  by_scope("analysis_data", function(id, part) {
    .adata_label_check(part)
    .imp_rows_of(st, part, "analysis_data", scope_rel(id), c("analysis", "analysis_data"), "id",
                                                            r_cols = c("where", "derive", "code", "then"), list_cols = c("subjects_by", "add", "arrange", "keep", "distinct"), get_file = get_file, set_file = set_file)
  })
  by_scope("analyses", function(id, part) .imp_rows_of(st, part, "analyses", scope_rel(id), c("analysis", "analyses"), "id",
                                                        r_cols = c("where", "args", "post", "code"), list_cols = c("by", "strata", "variables", "statistics", "formats"), get_file = get_file, set_file = set_file))
  by_scope("listing_cols", function(id, part) {
    # best-effort: the listing_col calls of plan_listing, by vars
    rel <- scope_rel(id)
    y <- get_file(rel)
    k <- which(vapply(y$content %||% list(), function(it) is.list(it) && identical(names(it), "plan_listing"), NA))
    if (!length(k)) { st$missing <- c(st$missing, paste0("listing_cols: ", id, " (no plan_listing)")); return() }
    pl <- y$content[[k[1L]]]$plan_listing
    rows <- lapply(pl$cols %||% list(), function(cl) cl$args %||% list())
    for (i in seq_len(nrow(part))) {
      m <- list()
      for (cn in setdiff(names(part), "output_id")) {
        v <- .conv_cell(part[[cn]][i], cn, character(), "vars", function(...) NULL, NA, "listing_cols", i)
        if (!is.null(v)) m[[cn]] <- v
      }
      kv <- .flat_text(m$vars)
      j <- .find_row(rows, list("vars"), kv)
      key <- paste(id, kv, sep = " / ")
      if (is.na(j)) { rows[[length(rows) + 1L]] <- m; st$added <- c(st$added, paste0("listing_cols: ", key)) }
      else for (nm in names(m)) if (!identical(.flat_text(rows[[j]][[nm]]), .flat_text(m[[nm]]))) {
        st$changes[[length(st$changes) + 1L]] <- data.frame(sheet = "listing_cols", key = key, column = nm,
                                                          from = .flat_text(rows[[j]][[nm]]), to = .flat_text(m[[nm]]), stringsAsFactors = FALSE)
        rows[[j]][[nm]] <- m[[nm]]
      }
    }
    pl$cols <- lapply(rows, function(r) list(fn = "listing_col", args = r))
    y$content[[k[1L]]]$plan_listing <- pl
    set_file(rel, y)
  })
  study_cl <- NULL
  by_scope("codelists", function(id, part) {
    if (is.na(id)) return()
    rel <- scope_rel(id)
    y <- get_file(rel)
    for (v in unique(part$variable)) {
      pv <- part[part$variable == v, , drop = FALSE]
      # a reference to the study's list (the `list` cell): the reference, as
      # the cell says it; its rows are the study's, not read back
      lc <- .cl_list_cell(pv)
      cw <- paste0("tfl_import_spec_xlsx(): report ", id, ", variable ", v)
      was <- y$codelists[[v]]
      was_cell <- if (.cl_is_ref(was)) .cl_ref_cell(.cl_ref_norm(was, v, id))
      if (!is.null(lc) || !is.null(was_cell)) {
        to_cell <- if (!is.null(lc)) .cl_ref_cell(.cl_ref_from_cell(lc, cw))
        if (!identical(was_cell, to_cell)) {
          st$changes[[length(st$changes) + 1L]] <- data.frame(sheet = "codelists", key = paste(id, v, sep = " / "),
                                                            column = "list", from = was_cell %||% NA_character_,
                                                            to = to_cell %||% NA_character_, stringsAsFactors = FALSE)
        }
        if (!is.null(lc)) {
          if (!identical(was_cell, to_cell)) y$codelists[[v]] <- .cl_ref_from_cell(lc, cw)
          # (its rows edited: not read back, said and listed in `ignored`; the
          # rows were written from the reference the file had)
          if (is.null(study_cl)) {
            study_cl <<- .study_spec_or_null(dir)$codelists %||% list()
          }
          base <- if (!is.null(was_cell)) .cl_ref_norm(was, v, id) else .cl_ref_from_cell(lc, cw)
          want <- tryCatch(.cl_ref_rows(base, v, study_cl, id, "tfl_import_spec_xlsx()"), error = function(e) NULL)
          if (!is.null(want) && .cl_ref_rows_edited(pv, want)) {
            st$ignored <- c(st$ignored, paste0("codelists: ", id, " / ", v))
            message("tfl_import_spec_xlsx(): codelists ", id, " / ", v, ": the rows of a reference to the study's list ",
                    base$list, " are the study's codes and labels and are not read back; change the `list` cell ",
                    "or the study's list (spec/defaults.yml `codelists:`).")
          }
          next
        }
        # (the reference taken off: the rows, written in place)
        was <- NULL
      }
      rows <- was %||% list()
      for (i in seq_len(nrow(pv))) {
        j <- .find_row(rows, list("value"), pv$value[i])
        m <- list(value = pv$value[i])
        if (!is.na(pv$label[i])) m$label <- pv$label[i]
        un <- if (is.null(pv$under) || is.na(pv$under[i]) || !nzchar(pv$under[i])) NULL else pv$under[i]
        if (!is.null(un)) m$under <- un
        shown <- .cl_display_cells(pv, i)
        m <- c(m, shown)
        key <- paste(if (is.na(id)) "" else id, v, pv$value[i], sep = " / ")
        if (is.na(j)) { rows[[length(rows) + 1L]] <- m; st$added <- c(st$added, paste0("codelists: ", key)) }
        else if (!identical(.flat_text(rows[[j]]$label), .flat_text(m$label))) {
          st$changes[[length(st$changes) + 1L]] <- data.frame(sheet = "codelists", key = key, column = "label",
                                                            from = .flat_text(rows[[j]]$label), to = .flat_text(m$label), stringsAsFactors = FALSE)
          rows[[j]]$label <- m$label
        }
        if (!is.na(j) && !identical(.flat_text(rows[[j]]$under), .flat_text(un))) {
          st$changes[[length(st$changes) + 1L]] <- data.frame(sheet = "codelists", key = key, column = "under",
                                                            from = .flat_text(rows[[j]]$under), to = .flat_text(un), stringsAsFactors = FALSE)
          rows[[j]]$under <- un
        }
        # (colour, fill, shape, linetype: of a workbook that has the column)
        for (k in intersect(.cl_display_keys, if (!is.na(j)) names(pv))) {
          if (identical(.flat_text(rows[[j]][[k]]), .flat_text(shown[[k]]))) next
          st$changes[[length(st$changes) + 1L]] <- data.frame(sheet = "codelists", key = key, column = k,
                                                            from = .flat_text(rows[[j]][[k]]), to = .flat_text(shown[[k]]), stringsAsFactors = FALSE)
          rows[[j]][[k]] <- shown[[k]]
        }
      }
      y$codelists[[v]] <- rows
    }
    set_file(rel, y)
  })
  for (band in c("header", "footer", "titles", "footnotes")) {
    by_scope(band, function(id, part) {
      rel <- scope_rel(id)
      pg <- page_get(rel)
      m <- pg[[band]] %||% list()
      for (i in seq_len(nrow(part))) {
        line <- as.character(part$line[i])
        # (a block's entry, `first 4`, goes under its block; the block's name
        # alone with (none) is the block's own !unset)
        at <- .flat_line_place(line, sprintf("%s row %d", band, i))
        blk <- at$block
        bm <- if (!is.na(blk) && is.list(m[[blk]]) && !inherits(m[[blk]], "tfl_unset")) m[[blk]] else list()
        if (!is.na(blk) && is.na(at$key)) {
          if (!identical(.flat_text(part$left[i] %||% NA), "(none)")) {
            stop(sprintf("%s row %d: line `%s` alone is the block's (none); its lines are `%s <number>`.",
                         band, i, line, line), call. = FALSE)
          }
          was <- m[[blk]]
          m[[blk]] <- tfl_unset()
          if (!inherits(was, "tfl_unset")) {
            st$changes[[length(st$changes) + 1L]] <- data.frame(sheet = band,
              key = paste(if (is.na(id)) "" else id, line, sep = " / "), column = "line",
              from = .flat_text(was), to = "(none)", stringsAsFactors = FALSE)
          }
          next
        }
        old <- if (is.na(blk)) m[[at$key]] else bm[[at$key]]
        cells <- list()
        for (cn in intersect(c("left", "center", "right"), names(part))) {
          v <- .conv_cell(part[[cn]][i], cn, character(), character(), function(...) NULL, NA, band, i)
          if (!is.null(v)) cells[[cn]] <- v
        }
        # (a line's own height, rtfreporter#125)
        h <- suppressWarnings(as.integer(part[["row_height_twips"]][i] %||% NA))
        if (length(h) && !is.na(h)) cells$row_height_twips <- h
        if (length(cells) && all(vapply(cells, inherits, NA, "tfl_unset"))) cells <- tfl_unset()
        # (the flat workbook writes left, center and right only: a line's height,
        # which it has no column for, stays as the YAML has it, #689)
        old_h <- if (is.list(old) && !inherits(old, "tfl_unset")) old$row_height_twips
        if (!"row_height_twips" %in% names(part) && !is.null(old_h) && is.list(cells)) {
          cells$row_height_twips <- old_h
        }
        key <- paste(if (is.na(id)) "" else id, line, sep = " / ")
        if (is.null(old)) st$added <- c(st$added, paste0(band, ": ", key))
        else if (!identical(.flat_text(old), .flat_text(cells))) {
          st$changes[[length(st$changes) + 1L]] <- data.frame(sheet = band, key = key, column = "line",
                                                            from = .flat_text(old), to = .flat_text(cells), stringsAsFactors = FALSE)
        }
        if (is.na(blk)) {
          m[[at$key]] <- cells
        } else {
          bm[[at$key]] <- cells
          m[[blk]] <- bm
        }
      }
      pg[[band]] <- m
      page_set(rel, pg)
    })
  }
  by_scope("tokens", function(id, part) {
    rel <- scope_rel(id)
    # (the study's tokens are study.yml's `tokens:`, a report's its top-level `tokens:`)
    study_tk <- identical(rel, "defaults.yml")
    if (study_tk) rel <- "study.yml"
    y <- get_file(rel)
    m <- y$tokens %||% list()
    for (i in seq_len(nrow(part))) {
      v <- .conv_cell(part$value[i], "value", character(), character(), function(...) NULL, NA, "tokens", i)
      # (a named row with no value: the token given as empty, `''`, as the
      # workbook writes it -- a token is taken away by taking its row away)
      if (is.null(v)) v <- ""
      key <- paste(if (is.na(id)) "" else id, part$name[i], sep = " / ")
      if (is.null(m[[part$name[i]]])) st$added <- c(st$added, paste0("tokens: ", key))
      else if (!identical(.flat_text(m[[part$name[i]]]), .flat_text(v))) {
        st$changes[[length(st$changes) + 1L]] <- data.frame(sheet = "tokens", key = key, column = "value",
                                                          from = .flat_text(m[[part$name[i]]]), to = .flat_text(v), stringsAsFactors = FALSE)
      }
      m[[part$name[i]]] <- v
    }
    y$tokens <- m
    set_file(rel, y)
  })
  for (sh in c("page", "report")) {
    by_scope(sh, function(id, part) {
      rel <- scope_rel(id)
      page <- page_get(rel)
      # (the page as the writer read it, calls resolved: a watermark is a call;
      # unedited, its cell is what the page says)
      before <- .page_columns(.calls_in(page))[[sh]]
      # (as the converter reads the row, .conv_page(): a report's `pattern`
      # and `extends` cells are old forms that stop; its `type`, `template`,
      # `file`, `program` and `note` cells are no page setting)
      who <- sprintf("report %s", sQuote(id))
      cell <- function(cn) {
        v <- if (cn %in% names(part)) as.character(part[[cn]][1L])
        if (length(v) && !is.na(v) && nzchar(trimws(v))) trimws(v)
      }
      if (!is.null(cell("pattern"))) .conv_bare_pattern_stop(cell("pattern"), who)
      if (!is.null(cell("extends"))) .old_form_stop("report_extends", who)
      for (cn in setdiff(names(part), c("output_id", "note", "type", "template", "pattern", "extends",
                                        "file", "program"))) {
        v <- .conv_cell(part[[cn]][1L], cn, character(), character(), function(...) NULL, NA, sh, 1L)
        if (is.null(v)) next
        if (!identical(.flat_text(before[[cn]]), .flat_text(v))) {
          st$changes[[length(st$changes) + 1L]] <- data.frame(sheet = sh, key = if (is.na(id)) "" else id, column = cn,
                                                            from = .flat_text(before[[cn]]), to = .flat_text(v), stringsAsFactors = FALSE)
          page <- .page_put(page, sh, cn, v, function(...) NULL, id)
        }
      }
      page_set(rel, page)
    })
  }


  written <- character()
  if (write) {
    # converted, then checked with tfl_check_spec() on a copy, and written
    # only when the check has no new error (spec 10-1-2-4)
    .imp_check_new(dir, files[touched])
    for (rel in touched) {
      f <- files[[rel]]$path
      .imp_write_yaml(files[[rel]]$y, f)
      written <- c(written, f)
    }
  }
  ch <- if (length(st$changes)) do.call(rbind, st$changes) else
    data.frame(sheet = character(), key = character(), column = character(), from = character(), to = character(), stringsAsFactors = FALSE)
  invisible(list(changes = ch, added = st$added, missing = st$missing, ignored = st$ignored, files = written))
}

.imp_state <- function() {
  e <- new.env(); e$changes <- list(); e$added <- character(); e$missing <- character()
  e$ignored <- character(); e
}

# The import's check before it writes (spec 10-1-2-4, SR0610): the changed
# files are written into a scratch copy of the study's definition, the copy
# is checked with tfl_check_spec() (no build, no data), and an `error` row
# the new text has and the old has not stops, nothing written.  Both checks
# run on a copy, so a path the check resolves is the same for both.  A study
# the check cannot read before the import has no old errors: every error of
# the converted result is new.  One it cannot read after stops.
.imp_check_new <- function(dir, files) {
  if (!length(files)) return(invisible())
  spec <- .spec_dir(dir)
  root <- tempfile("tflspec-import-")
  on.exit(unlink(root, recursive = TRUE), add = TRUE)
  dir.create(root)
  if (identical(normalizePath(spec, "/"), normalizePath(dir, "/"))) {
    file.copy(list.files(dir, full.names = TRUE, all.files = FALSE), root, recursive = TRUE)
    spec_to <- root
  } else {
    file.copy(spec, root, recursive = TRUE)
    if (file.exists(file.path(dir, "study.yml"))) file.copy(file.path(dir, "study.yml"), root)
    spec_to <- file.path(root, basename(spec))
  }
  chk <- function() tryCatch(
    suppressWarnings(suppressMessages(tfl_check_spec(root, adam = FALSE))),
    error = function(e) e)
  old <- chk()
  for (rel in names(files)) {
    f <- file.path(if (identical(rel, "study.yml")) root else spec_to, rel)
    .imp_write_yaml(files[[rel]]$y, f)
  }
  new <- chk()
  if (inherits(new, "error")) {
    stop("tfl_import_spec_xlsx(): nothing written: the study cannot be read after the workbook's changes (",
         .ai_one_line(conditionMessage(new)), ")", call. = FALSE)
  }
  err <- function(d) d[d$level %in% "error", , drop = FALSE]
  add <- err(new)
  # (an error is the same as an old one when its report, part, item and
  # message are: both checks ran on copies at one path, so messages compare;
  # a study the check cannot read before the import has no old error, every
  # error of the converted result is new)
  if (!inherits(old, "error")) {
    key <- function(d) paste(d$output_id, d$part, d$item, d$message, sep = "
")
    add <- add[!key(add) %in% key(err(old)), , drop = FALSE]
  }
  if (nrow(add)) {
    stop("tfl_import_spec_xlsx(): nothing written: the workbook's changes add errors that tfl_check_spec() reports:
  ",
         paste(sprintf("%s, %s %s: %s", ifelse(is.na(add$output_id), "(study)", add$output_id), add$part, add$item, add$message),
               collapse = "
  "),
         call. = FALSE)
  }
  invisible()
}

.imp_write_yaml <- function(y, f) {
  dir.create(dirname(f), recursive = TRUE, showWarnings = FALSE)
  .write_utf8_lf(yaml::as.yaml(y, indent.mapping.sequence = TRUE, handlers = .yaml_out_handlers()), f)
}

# Is a sheet of the workbook other than the rows it was written from?  Text
# cells, a blank as NA; the columns in either order.
.flat_sheet_edited <- function(d, rows) {
  blank <- function(x) { x <- as.character(x); x[!is.na(x) & !nzchar(trimws(x))] <- NA_character_; x }
  d <- d[rowSums(!is.na(d)) > 0L, , drop = FALSE]
  if (!length(rows)) return(nrow(d) > 0L)
  e <- .rows_frame(rows)
  if (nrow(e) != nrow(d)) return(TRUE)
  for (cn in union(names(e), names(d))) {
    a <- if (cn %in% names(e)) blank(e[[cn]]) else rep(NA_character_, nrow(e))
    b <- if (cn %in% names(d)) blank(d[[cn]]) else rep(NA_character_, nrow(d))
    if (!identical(a, b)) return(TRUE)
  }
  FALSE
}

# the rows of one report's list (analysis.analyses ...) or its content items of
# one function (a listing's columns), updated by key
.imp_rows_of <- function(st, part, sheet, rel, path_in, key_col, r_cols = character(), list_cols = character(),
                         get_file, set_file, content_fn = NULL) {
  y <- get_file(rel)
  # a table's or listing's definitions are the file's flat `data:` list (DP-2);
  # the subjects definition says nothing of the report's own set
  pop <- NULL
  if (identical(sheet, "analysis_data") && y$kind %in% c("table", "listing") &&
      (is.null(y$data) || is.null(names(y$data)))) {
    path_in <- "data"
    # (the set the sheets wrote on it, .rows_set(), of the report as read:
    # its place map under `analysis: data:` is its data map)
    pop <- .rows_set(list(data = y[["analysis"]][["data"]]))
  }
  # a report's analyses are its `analysis:` list (spec SR0120); in a map
  # only beside the step's other parts (a figure's analysis_data, DP-2)
  if (identical(path_in, c("analysis", "analyses")) && !.is_map(y[["analysis"]])) path_in <- "analysis"
  if (length(path_in) == 2L && identical(path_in[1L], "analysis") && length(y[["analysis"]]) &&
      !.is_map(y[["analysis"]])) y[["analysis"]] <- list(analyses = y[["analysis"]])
  if (is.null(content_fn)) rows <- .get_in(y, path_in) %||% list()
  else rows <- lapply(Filter(function(it) is.list(it) && identical(names(it), content_fn), y$content %||% list()), function(it) it[[1L]])
  id <- .na_scalar(part$output_id[1L])
  for (i in seq_len(nrow(part))) {
    m <- list()
    for (cn in setdiff(names(part), "output_id")) {
      v <- .conv_cell(part[[cn]][i], cn, r_cols, list_cols, function(...) NULL, NA, sheet, i)
      if (!is.null(v)) m[[cn]] <- v
    }
    if (length(pop) && !is.na(pop)) m <- .entry_pop_strip(m, pop, .pop_from(get_file("data.yml")$populations, pop))
    kv <- .flat_text(m[[key_col]])
    j <- .find_row(rows, list(key_col), kv)
    key <- paste(id, kv, sep = " / ")
    if (is.na(j)) { rows[[length(rows) + 1L]] <- m; st$added <- c(st$added, paste0(sheet, ": ", key)) }
    else for (nm in names(m)) if (!identical(.flat_text(rows[[j]][[nm]]), .flat_text(m[[nm]]))) {
      st$changes[[length(st$changes) + 1L]] <- data.frame(sheet = sheet, key = key, column = nm,
                                                        from = .flat_text(rows[[j]][[nm]]), to = .flat_text(m[[nm]]), stringsAsFactors = FALSE)
      rows[[j]][[nm]] <- m[[nm]]
    }
  }
  if (is.null(content_fn)) y <- .set_in(y, path_in, rows)
  else {
    others <- Filter(function(it) !(is.list(it) && identical(names(it), content_fn)), y$content %||% list())
    y$content <- c(lapply(rows, function(r) stats::setNames(list(r), content_fn)), others)
  }
  set_file(rel, y)
}

.get_in <- function(y, path) { for (p in path) y <- y[[p]]; y }
.set_in <- function(y, path, value) {
  if (length(path) == 1L) { y[[path]] <- value; return(y) }
  y[[path[1L]]] <- .set_in(y[[path[1L]]] %||% list(), path[-1L], value)
  y
}
# the index of the row whose key fields equal `vals`; NA when none
.find_row <- function(rows, key_names, vals) {
  for (j in seq_along(rows)) {
    ok <- all(vapply(seq_along(key_names), function(k) identical(.flat_text(rows[[j]][[key_names[[k]]]]), vals[[k]]), NA))
    if (ok) return(j)
  }
  NA_integer_
}
# a value as the text a cell would show (for comparing)
.flat_text <- function(v) {
  if (is.null(v)) return(NA_character_)
  if (inherits(v, "tfl_unset")) return("(none)")
  if (inherits(v, "tfl_r")) return(as.character(v))
  if (is.list(v)) {
    if (!is.null(names(v))) return(paste(names(v), vapply(v, .flat_text, ""), sep = "=", collapse = "; "))
    v <- unlist(v)
  }
  if (is.logical(v)) v <- ifelse(v, "TRUE", "FALSE")
  paste(as.character(v), collapse = " | ")
}
