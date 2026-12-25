# Template reports on the report SPEC's sheets (tfl_sheets_from_spec(),
# tfl_yaml_from_sheets()): sheet `templates` (one row a report: its
# template and the arguments that are one value), sheet `template_rows`
# (the arguments that are lists: one row a value) and sheet `template_maps`
# (the arguments the other cells cannot hold -- a map, a list of maps such
# as `col_header`, an explicit `~`: named there, their value as YAML in the
# `value` cell of their one template_rows row, #1373).  A template
# report's own items -- its `data:` rows, `analysis:` and `content:`
# cards, which no other cell holds -- are template_rows rows of the same
# kind: param `.data`, `.analysis`, `.content` (a name no template param
# has), value the key's YAML as the report file writes it, named on
# template_maps (#1379).

# The sheets (as data frames of text) as the reports' template SPECs: the
# templates sheet `t`, the template_rows `rows`, the conditions sheet
# `conds` (a template's condition rows: its analysis_id blank), and the
# template_maps sheet `maps` (`output_id`, `param`: a template_rows row of
# such a param is its value as YAML)
.tpl_sheets_decode <- function(t, rows, conds = NULL, maps = NULL) {
  fn <- "tfl_yaml_from_sheets()"
  val <- function(x) if (is.null(x) || is.na(x) || !nzchar(trimws(x))) NULL else trimws(x)
  out <- list()
  # (each template's set parameter read once, not once a report)
  set_params <- character()
  for (i in seq_len(nrow(t))) {
    id <- t$output_id[i]
    # (the `population` column is the template's set parameter, whatever
    # its name: the one that fills its subjects row, .tpl_set_param(); a
    # template that names none takes the column as `population`)
    tname <- val(t$template[i]) %||% ""
    if (!tname %in% names(set_params)) set_params <- c(set_params, stats::setNames(.tpl_set_param(tname), tname))
    sp <- unname(set_params[match(tname, names(set_params))])
    if (is.na(sp)) sp <- "population"
    pop <- val(t$population[i])
    # (a series template's `where` is R, `type: r`: written `!r`)
    wh <- val(t$where[i])
    if (!is.null(wh) && .tpl_is_file_name(.tpl_sheet_name_parts(tname))) wh <- tfl_r(wh)
    args <- Filter(Negate(is.null), list(by = val(t$by[i]), where = wh))
    if (!is.null(pop)) args[[sp]] <- pop
    for (kv in strsplit(val(t$args[i]) %||% "", ";", fixed = TRUE)[[1L]]) {
      kv <- trimws(strsplit(kv, "=", fixed = TRUE)[[1L]])
      if (length(kv) < 2L) next
      v <- paste(kv[-1L], collapse = "=")
      # (the set in the column and in the `args` cell: given once, A2-T Q6)
      if (identical(kv[1L], sp) && !is.null(pop) && !identical(pop, v)) {
        .ard_stop(sprintf("%s: %s: %s.", fn, id, .set_twice_text(
          sprintf("the `population` column (%s)", pop), sprintf("the `args` cell's `%s` (%s)", sp, v))))
      }
      args[[kv[1L]]] <- .tpl_cell_value(v)
    }
    r <- if (is.data.frame(rows)) rows[rows$output_id %in% id, , drop = FALSE]
    held <- if (is.data.frame(maps) && nrow(maps)) maps$param[maps$output_id %in% id] else character()
    yml <- list()
    # (the report's own items, .tpl_own_params: not arguments, read by
    # .tpl_own_in())
    for (p in setdiff(unique(r$param), .tpl_own_params)) {
      k <- r[r$param == p, , drop = FALSE]
      # (an argument the other cells cannot hold: its one row's value is YAML)
      if (p %in% held) {
        yml[p] <- list(.tpl_yaml_cell_in(k$value[1L], id, p))
        next
      }
      args[[p]] <- k$value
      lab <- k$label[!is.na(k$label) & nzchar(k$label)]
      if (length(lab)) {
        args$labels <- c(args$labels, stats::setNames(lab, k$value[!is.na(k$label) & nzchar(k$label)]))
      }
    }
    cd <- .tpl_cond_rows_in(conds, id)
    if (length(cd)) args$conditions <- cd
    for (p in names(yml)) args[p] <- list(yml[[p]])
    out[[id]] <- list(id = id, kind = val(t$kind[i]) %||% "table", label = val(t$label[i]),
                      extends = NULL, template = list(name = .tpl_sheet_name_in(val(t$template[i]), id),
                                                       args = args))
  }
  out
}

# An `args` cell's value as the YAML reads it: a whole number an integer
# (26), a number with a point a double (26.0), TRUE / FALSE logical, else
# the text
.tpl_cell_value <- function(v) {
  if (grepl("^[-+]?[0-9]+$", v)) {
    n <- suppressWarnings(as.integer(v))
    if (!is.na(n)) return(n)
  }
  n <- suppressWarnings(as.numeric(v))
  if (!is.na(n)) return(n)
  if (v %in% c("TRUE", "FALSE")) return(as.logical(v))
  v
}

# ... and a one value as the `args` cell writes it: a whole double with its
# point (26.0), so that it is read back a double
.tpl_cell_text <- function(v) {
  if (is.double(v) && is.finite(v) && v == round(v) && abs(v) < 1e15) return(sprintf("%.1f", v))
  as.character(v)
}

# A value as the YAML of a cell (the report file's form: !r, !unset, a map,
# a list of maps, `~`), and back
.tpl_yaml_cell_out <- function(v) {
  sub("\n$", "", yaml::as.yaml(v, indent.mapping.sequence = TRUE, handlers = .yaml_out_handlers()))
}
.tpl_yaml_cell_in <- function(txt, id, p) {
  if (is.null(txt) || is.na(txt)) return(NULL)
  tryCatch(yaml::yaml.load(.yaml_flow_tags(txt), handlers = .yaml_handlers()), error = function(e) {
    .ard_stop(sprintf("tfl_yaml_from_sheets(): %s: the template_rows value of `%s` is not YAML: %s",
                      id, p, conditionMessage(e)))
  })
}

# A `template` cell's names (" | "), as written
.tpl_sheet_name_parts <- function(x) {
  p <- trimws(strsplit(x, "|", fixed = TRUE)[[1L]])
  if (length(p) > 1L) as.list(p) else p
}

# A `template` cell as read: one name, or several by " | " (canon 12-08)
# kept as one (.tpl_name_in()); NULL for none
.tpl_sheet_name_in <- function(x, who) {
  if (is.null(x) || is.na(x) || !nzchar(trimws(x))) return(NULL)
  .tpl_name_in(trimws(strsplit(x, "|", fixed = TRUE)[[1L]]), who)
}

# A report's template SPEC as its rows of the sheets: the form
# .tpl_sheets_decode() reads.  `population`, `by` and `where` of one
# value are the sheet's own columns; other arguments of one value are in the
# `args` cell (`name = value; name = value`); a list of values is a row a
# value on `template_rows`, the heading of a value (`labels`) in its row's
# `label`.  The template's condition rows (`conditions`, a list of maps or a
# data frame: a row a condition) are rows of the ARD's conditions sheet,
# their analysis_id blank.  An argument these cells do not give back as it
# is written -- a map (`formats`, `analysis_ids`), a list of maps
# (`col_header`), an explicit `~`, a value with `;` -- found by reading the
# rows back, is one template_rows row whose value is the argument's YAML,
# and is named in `maps` (the template_maps sheet), #1373.  Returns the
# `templates` row, the `template_rows` rows, the `conditions` rows, `maps`,
# and `lost`: the names of the arguments that still do not come back the
# same (none, unless an argument cannot be written as YAML).
.tpl_sheets_encode <- function(id, kind, label, spec, population = NULL) {
  args <- spec$args %||% list()
  # (the `population` column is the template's set parameter, .tpl_set_param();
  # a report that does not give it has the set it says beside it,
  # `population` (.tpl_set_given(): not the template's default, which it
  # has without the column), written there: the sheets write the set where
  # it is read)
  sp <- .tpl_set_param(spec$name %||% "")
  if (is.null(args[[sp]]) && .tpl_one_value(population) && !is.na(sp)) args[[sp]] <- as.character(population)
  if (is.na(sp)) sp <- "population"
  tcell <- paste(.tpl_name_parts(spec$name), collapse = " | ")
  # (the arguments held as YAML grow until what is read back is the same:
  # one taken out of the cells can change another's -- a heading in `labels`)
  held <- character()
  for (k in seq_len(length(args) + 1L)) {
    enc <- .tpl_sheets_cells(id, kind, label, args, sp, tcell, held)
    back <- .tpl_sheets_decode(enc$t1, enc$r1, enc$c1, enc$m1)[[id]]$template$args
    bad <- names(args)[!vapply(names(args), function(nm) .tpl_same_arg(nm, args, back), NA)]
    if (!length(setdiff(bad, held))) break
    held <- union(held, bad)
  }
  list(row = enc$row, rows = enc$rws, cond = enc$cond, lost = bad, maps = held)
}

# One value a cell holds
.tpl_one_value <- function(v) is.atomic(v) && length(v) == 1L && !is.na(v) && nzchar(as.character(v))

# An argument read back from the sheets is the one written: the same YAML
# (26 is not 26.0, `~` is not left out); condition rows by their cells
.tpl_same_arg <- function(nm, args, back) {
  if (!nm %in% names(back)) return(FALSE)
  if (identical(nm, "conditions") && is.data.frame(args[[nm]])) {
    return(identical(.tpl_cond_norm(args[[nm]]), .tpl_cond_norm(back[[nm]])))
  }
  y <- function(v) tryCatch(.tpl_yaml_cell_out(v), error = function(e) NA_character_)
  a <- y(args[[nm]])
  !is.na(a) && identical(a, y(back[[nm]]))
}

# ... the cells, with the arguments `held` as YAML rows
.tpl_sheets_cells <- function(id, kind, label, args, sp, tcell, held) {
  cols <- list()
  cells <- character()
  prm <- list()
  cond <- if (!"conditions" %in% held && .tpl_is_cond_rows(args$conditions)) {
    .item_rows_out(args$conditions, id, NA_character_)
  }
  for (nm in setdiff(names(args), c("labels", held, if (length(cond)) "conditions"))) {
    v <- args[[nm]]
    if (is.list(v) && is.null(names(v)) && length(v) &&
        all(vapply(v, function(e) is.atomic(e) && length(e) == 1L && !is.na(e), NA))) v <- unlist(v)
    if (!is.atomic(v) || !is.null(names(v)) || !length(v) || anyNA(v)) next
    if (length(v) == 1L && nm %in% c(sp, "by", "where") && nzchar(v)) {
      cols[[if (identical(nm, sp)) "population" else nm]] <- as.character(v)
      next
    }
    if (length(v) == 1L) v <- .tpl_cell_text(v)
    v <- as.character(v)
    if (length(v) == 1L && nzchar(v) && !grepl("[;=]", paste0(nm, v))) {
      cells <- c(cells, paste0(nm, " = ", v))
    } else {
      prm[[nm]] <- v
    }
  }
  lab <- if (!"labels" %in% held) args$labels
  lab <- if (is.atomic(lab) || is.list(lab)) unlist(lab) else NULL
  labels <- list()
  for (n in names(lab)) {
    hit <- names(prm)[vapply(prm, function(v) n %in% v, NA)]
    if (!length(hit)) {
      sc <- which(vapply(cells, function(x) identical(sub("^[^=]* = ", "", x), n), NA))
      if (length(sc)) {
        nm <- sub(" = .*$", "", cells[sc[1L]])
        prm[[nm]] <- n
        cells <- cells[-sc[1L]]
        hit <- nm
      }
    }
    if (length(hit)) labels[[length(labels) + 1L]] <- list(param = hit[1L], value = n, label = lab[[n]])
  }
  rws <- list()
  for (p in names(prm)) for (v in prm[[p]]) {
    l <- NA_character_
    for (x in labels) if (identical(x$param, p) && identical(x$value, v)) { l <- x$label; break }
    rws[[length(rws) + 1L]] <- list(output_id = id, param = p, value = v, label = l)
  }
  # (an argument held as YAML: one row, its value the YAML, in the
  # report's order; one no YAML can write has none, and is said)
  for (p in intersect(names(args), held)) {
    y <- tryCatch(.tpl_yaml_cell_out(args[[p]]), error = function(e) NULL)
    if (is.null(y)) next
    rws[[length(rws) + 1L]] <- list(output_id = id, param = p, value = y, label = NA_character_)
  }
  row <- list(output_id = id, kind = kind, label = label, population = cols$population,
              template = tcell, by = cols$by, where = cols$where,
              args = if (length(cells)) paste(cells, collapse = "; "))
  f <- function(x) if (is.null(x) || is.na(x)) NA_character_ else x
  t1 <- data.frame(output_id = id, kind = f(kind), label = f(label), population = f(row$population),
                   template = f(tcell), by = f(row$by), where = f(row$where),
                   args = f(row$args), stringsAsFactors = FALSE)
  r1 <- if (length(rws)) data.frame(output_id = vapply(rws, `[[`, "", "output_id"),
                                    param = vapply(rws, `[[`, "", "param"),
                                    value = vapply(rws, `[[`, "", "value"),
                                    label = vapply(rws, function(r) f(r$label), ""),
                                    stringsAsFactors = FALSE)
  c1 <- if (length(cond)) .rows_df(cond, .ard_spec_sheets$conditions)
  m1 <- data.frame(output_id = rep(id, length(held)), param = intersect(names(args), held),
                   stringsAsFactors = FALSE)
  list(row = row, rws = rws, cond = cond, t1 = t1, r1 = r1, c1 = c1, m1 = m1)
}

# A template argument that is a map (`formats`, `analysis_ids`)
.tpl_is_map_arg <- function(v) !is.null(names(v)) && !inherits(v, "tfl_r") && !is.data.frame(v)

# A template report's template read back from the sheets, in order: the
# order of the report's file already at `f` when that is the same
# template's, else the template's own order of its params (a report made
# in full, tfl_report_params(), is in it; `study_dir` the folder its series
# is read from).  The arguments the sheets name as held as YAML (`maps`,
# the template_maps sheet) are their template_rows rows; sheets made
# before #1373 named a map without that row, and a map not on the sheets
# is taken from that file.  One the file does not give back either is
# named in a warning (class tflspec_sheets_not_kept) and a note (`note`,
# tfl_yaml_from_sheets()'s)
.tpl_maps_back <- function(tpl, f, maps, id, note, study_dir = NULL) {
  old <- if (file.exists(f)) tryCatch(tfl_read_output(f), error = function(e) NULL)
  ot <- if (inherits(old, "tfl_output")) tryCatch(.tpl_spec_of(old), error = function(e) NULL)
  a <- tpl$args %||% list()
  if (!is.null(ot) && identical(ot$name, tpl$name)) {
    for (nm in setdiff(names(ot$args), c(names(a), "labels"))) {
      if (nm %in% maps || .tpl_is_map_arg(ot$args[[nm]])) a[nm] <- list(ot$args[[nm]])
    }
    ord <- names(ot$args)
  } else {
    ord <- tryCatch(tfl_arg_defs(template = .tpl_name_in(tpl$name), study_dir = study_dir)$name,
                    error = function(e) character())
  }
  if (length(a)) tpl$args <- a[c(intersect(ord, names(a)), setdiff(names(a), ord))]
  gone <- setdiff(maps, names(tpl$args))
  if (length(gone)) {
    .sheets_not_kept(sprintf("%s: template arguments the templates sheet cannot hold are not kept: %s",
                             id, paste(gone, collapse = ", ")))
    note(id, "template", NA, NA, paste0("template arguments the templates sheet cannot hold (no report ",
                                        "file to take them from): ", paste(gone, collapse = ", ")))
  }
  tpl
}

# A warning that a part of the spec is not kept on the sheets or back from
# them: class tflspec_sheets_not_kept (tflplanner mutes it where it builds
# its view; the workbook export says it), #1373
.sheets_not_kept <- function(msg) {
  warning(structure(class = c("tflspec_sheets_not_kept", "warning", "condition"),
                    list(message = msg, call = NULL)))
}

# A template report's own items -- its `data:` rows, `analysis:` and
# `content:` cards -- as template_rows rows: the param a key's (`.data`,
# `.analysis`, `.content`), the value the key's YAML as the report file
# writes it (tfl_write_output()), #1379.  A data row is a row by its `id`
# (spec 1-10-17-1: one of a template row's id overrides that row), and is
# carried as written.  Returns the rows, and `lost`: the keys no YAML can
# write (none, unless a value is no YAML's)
.tpl_own_params <- c(data = ".data", analysis = ".analysis", content = ".content")
.tpl_own_rows <- function(id, o) {
  if (is.list(o$content) && !inherits(o$content, "tfl_r")) o$content <- .neutral_out_items(o$content)
  y <- tryCatch(.output_to_list(o), error = function(e) list())
  rows <- list()
  lost <- character()
  for (k in names(.tpl_own_params)) {
    if (!length(y[[k]])) next
    txt <- tryCatch(.tpl_yaml_cell_out(y[[k]]), error = function(e) NULL)
    if (is.null(txt)) {
      lost <- c(lost, k)
      next
    }
    rows[[length(rows) + 1L]] <- list(output_id = id, param = .tpl_own_params[[k]], value = txt,
                                      label = NA_character_)
  }
  list(rows = rows, lost = lost)
}

# ... and back: the report `out` (from the sheets, its own items none)
# with those of its template_rows rows `rows` -- read as the report file
# would be (.output_from_list(); `study_dir` the folder written) -- or
# NULL when the sheets carry none (sheets made before #1379: .tpl_own_back())
.tpl_own_in <- function(out, rows, maps, study_dir = NULL) {
  id <- out$id
  held <- if (is.data.frame(maps) && nrow(maps)) maps$param[maps$output_id %in% id] else character()
  r <- if (is.data.frame(rows) && nrow(rows)) rows[rows$output_id %in% id & rows$param %in% held, , drop = FALSE]
  if (is.null(r) || !any(r$param %in% .tpl_own_params)) return(NULL)
  y <- .output_to_list(out)
  y[names(.tpl_own_params)] <- NULL
  for (k in names(.tpl_own_params)) {
    v <- r$value[r$param == .tpl_own_params[[k]]]
    if (length(v)) y[k] <- list(.tpl_yaml_cell_in(v[1L], id, .tpl_own_params[[k]]))
  }
  b <- .output_from_list(y, study_dir = study_dir)
  for (k in c("content", "ard", "data")) if (length(b[[k]])) out[k] <- list(b[[k]])
  out
}

# A template report's own items, which sheets made before #1379 do not
# hold -- its cards (`content:`), analysis rows and data -- from its file
# `f` being written over, when that file names the same template; else the
# report as it is
.tpl_own_back <- function(out, f) {
  old <- if (file.exists(f)) tryCatch(tfl_read_output(f), error = function(e) NULL)
  ot <- if (inherits(old, "tfl_output")) tryCatch(.tpl_spec_of(old), error = function(e) NULL)
  if (is.null(ot) || !identical(ot$name, out$template$name)) return(out)
  for (k in c("content", "ard", "data")) if (length(old[[k]])) out[k] <- list(old[[k]])
  out
}

# A template's `conditions` written as rows: a data frame, or a list of
# maps (a row a condition)
.tpl_is_cond_rows <- function(v) {
  is.data.frame(v) ||
    (is.list(v) && is.null(names(v)) && length(v) > 0L &&
       all(vapply(v, function(e) is.list(e) && !is.null(names(e)), NA)))
}

# A template's condition rows from the conditions sheet `cs`: the report's
# rows with a blank analysis_id, in `row` order, each a map of its cells
# (a blank cell no key; row_analysis_id the row's analysis_id, `where` an R
# condition, as an item's rows read); NULL for none
.tpl_cond_rows_in <- function(cs, output_id) {
  if (!is.data.frame(cs) || !nrow(cs)) return(NULL)
  blank <- function(v) is.na(v) | !nzchar(trimws(as.character(v)))
  d <- cs[cs$output_id %in% output_id & blank(cs$analysis_id), , drop = FALSE]
  if (!nrow(d)) return(NULL)
  d <- d[order(suppressWarnings(as.integer(d$row))), , drop = FALSE]
  keys <- setdiff(names(d), c(.ard_spec_sheets$conditions, "note"))
  d <- d[, keys, drop = FALSE]
  names(d)[names(d) == "row_analysis_id"] <- "analysis_id"
  .cond_rows_yaml(d)
}

# Condition rows in one form to compare: a row its cells as text, by key
# (the order of a row's keys says nothing); none for no rows
.tpl_cond_norm <- function(v) {
  if (is.data.frame(v)) {
    v <- lapply(seq_len(nrow(v)), function(k) lapply(v, function(x) x[[k]]))
  }
  if (!length(v)) return(NULL)
  lapply(v, function(r) {
    u <- unlist(r)
    u <- u[!is.na(u)]
    u <- u[order(names(u))]
    list(names = names(u), value = as.character(u))
  })
}
