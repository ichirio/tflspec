# ============================================================================
#  The table and report definition: the workbook, read, written, checked,
#  and turned into a plan (tfl_table_plan(), R/spec_code_content.R) or written from
#  one (tfl_as_table_spec()).  This is the spec side of tflspec: it reaches
#  the plan only through table_plan() and its verbs, plan_apply() and
#  plan_layers() -- never through the plan's own fields.
# ============================================================================

# ============================================================================
#  the definition file
# ============================================================================
#
#  A definition file is a WORKBOOK with one sheet per grain, so that each
#  fact is written once, at the grain it belongs to:
#
#      study      one row per study fact      rounding (key / value)
#      tables     one row per report          cols, rows, label, sort ...
#      variables  one row per variable        display label, order, levels
#      cells      one row per line of a cell  template, guard, digits
#      layout     one row per report          pages, groups, blanks, stub
#      columns    one row per printed column  width, row title, decimals
#      style      one row per report          border, heights, font
#      cell_styles one row per styling        cells chosen, bold, colour
#      col_header one row per header cell     line, columns, span, text
#
#  `study` holds what is ONE for the whole study by definition -- the
#  rounding family, so that no two tables of one study can disagree.  The
#  others start with `output_id` and follow ONE rule: a blank
#  `output_id` is a study-wide default, and a row naming the report
#  replaces the default row with the same key.  A sheet added later -- the
#  titles, the footnotes, the page header -- joins under the same rule, so
#  the names it will take are reserved now (`.ard_spec_reserved`).

.ard_spec_version <- 1L

# The display sheets carry values of more than one type, and a cell of a
# workbook is text.  Each column says what it holds, so a value is checked
# where it is written -- `pages_max_rows = twenty` names its sheet and row
# at read time, not as an error from as_rtftables() three stages later.
#   int   a whole number              list  `a | b | c`
#   num   a number                    ids   `a | b`, or `1 | 2` (positions)
#   bool  TRUE / FALSE (yes / no)     flex  TRUE / FALSE, or an `ids` list
#   text  as written; quote it ("...") to keep leading or trailing spaces
#   blanks  a named rule (between_groups), or row positions `0 | 5 | -1`
.ard_spec_types <- list(
  layout = c(
    pages_max_rows = "int", pages_split = "text",
    pages_break_before = "ids",
    pages_min_group_rows = "int", pages_cont_label = "text",
    pages_page_by = "list", pages_heading = "text", pages_heading_at = "text",
    pages_na_label = "text",
    group_col = "text", group_mode = "text", group_collapse = "flex",
    group_page = "bool", group_keep = "bool", group_heading = "text",
    group_heading_at = "text",
    blank_where = "blanks", blank_first = "bool", blank_last = "bool",
    blank_counted = "bool",
    stub_vars = "list", stub_name = "text", stub_indent = "int",
    stub_summary = "text", stub_before = "bool", stub_heading = "text",
    colpages_every = "int", colpages_at = "ids", colpages_keep = "ids",
    colpages_order = "list", colpages_cut_by = "text",
    colpages_fit = "bool", colpages_allow_span_break = "bool"),
  style = c(
    border = "text", align_count_pct = "bool", auto_width = "bool",
    row_height_twips = "int", row_height_exact = "bool",
    header_row_height_twips = "int", blank_row_height_twips = "int",
    cell_padding_left_twips = "int", cell_padding_right_twips = "int",
    cell_padding_top_twips = "int", cell_padding_bottom_twips = "int",
    font = "text", font_size_half_points = "int", table_align = "text",
    cell_valign = "text", markup = "text", blank_row_normalize = "text",
    border_header = "sides", border_spanning = "sides",
    border_body = "sides", border_first_row = "sides",
    border_last_row = "sides", border_group = "sides",
    # the table's default look (rtf_table_style()'s fields) and width
    header_align = "text", header_bold = "bool", header_italic = "bool",
    align = "text", bold = "bool", italic = "bool", underline = "bool",
    table_width_twips = "int", table_width_pct = "num",
    table_width_pct_of_writable = "num",
    # plan_col_header()'s: how the header text sits
    col_header_align = "text"),
  # one row per plan_cell_style(): the cells chosen by `cols`, `header`
  # and `where` (an R condition over the table's columns), and their look
  cell_styles = c(
    cols = "list", header = "bool", where = "text", bold = "bool",
    italic = "bool", align = "text", color = "text", background = "text",
    underline = "bool", indent_twips = "int"),
  columns = c(
    column = "text", rel_width = "num", row_title = "bool",
    decimal_split = "bool", hide = "bool"),
  col_header = c(
    line = "int", cols = "text", span = "text", text = "text",
    align = "text", bold = "bool", border_top = "text",
    border_bottom = "text"),
  # the report half
  report = c(
    # (template: the template a report written as its own items names, a
    # style of the study's series; tfl_yaml_from_sheets() writes it back)
    type = "text", template = "text", file = "text", program = "text", auto_section = "bool",
    section_align = "text", auto_title = "bool", title_align = "text",
    table_font_size_half_points = "int", title_font_size_half_points = "int",
    footnote_font_size_half_points = "int", page_header = "bool",
    page_footer = "bool", watermark = "text", page_break = "bool", space_before = "int",
    first_rows = "int", cont_title = "text", figure_width_in = "text",
    figure_height_in = "text", ard_source = "text", pattern = "text", extends = "text",
    data_code = "text", content_code = "text", ard_object = "text",
    treatment = "text", population_label = "text"),
  page = c(
    paper_size = "text", orientation = "text", width_in = "num",
    height_in = "num", margin_top_in = "num", margin_bottom_in = "num",
    margin_left_in = "num", margin_right_in = "num",
    header_dist_in = "num", footer_dist_in = "num",
    font = "text", font_lang = "text", font_size_half_points = "int", title_format = "text",
    footnote_format = "text", title_width = "text",
    footnote_width = "text", markup = "text", page_more = "text"),
  header    = c(line = "int", left = "text", center = "text", right = "text",
                row_height_twips = "int"),
  footer    = c(line = "int", left = "text", center = "text", right = "text",
                row_height_twips = "int"),
  titles    = c(line = "int", left = "text", center = "text", right = "text",
                row_height_twips = "int"),
  footnotes = c(line = "int", left = "text", center = "text", right = "text",
                row_height_twips = "int"),
  # tokens of one's own: {STUDY} in a header, footer, title or footnote
  tokens    = c(name = "text", value = "text"))

.ard_spec_unquote <- function(x) {
  q <- regmatches(x, regexec("^([\"'])(.*)\\1$", x))[[1L]]
  if (length(q)) q[3L] else x
}

# One cell to its value.  NA stays NULL: a blank cell says nothing, and
# nothing is what the verb it feeds then receives.
.ard_spec_value <- function(x, type, where) {
  if (is.null(x) || is.na(x)) return(NULL)
  # a sheet writes an !unset as "(none)": no value, not a wrong one (the
  # round trip to YAML reads it back as !unset, convert.R)
  if (!identical(type, "text") && identical(trimws(x), "(none)")) return(NULL)
  bad <- function(what) {
    .ard_stop(sprintf("%s must be %s; got %s.", where, what, sQuote(x)))
  }
  bool <- function(v) {
    v <- toupper(trimws(v))
    if (v %in% c("TRUE", "YES", "Y", "1")) return(TRUE)
    if (v %in% c("FALSE", "NO", "N", "0")) return(FALSE)
    NA
  }
  ids <- function(v) {
    p <- .ard_spec_split(v)
    n <- suppressWarnings(as.integer(p))
    if (length(p) && !anyNA(n) && all(grepl("^[0-9]+$", p))) n else p
  }
  switch(type,
    int = {
      v <- suppressWarnings(as.numeric(x))
      if (is.na(v) || v != round(v)) bad("a whole number")
      as.integer(v)
    },
    num = {
      v <- suppressWarnings(as.numeric(x))
      if (is.na(v)) bad("a number")
      v
    },
    bool = {
      v <- bool(x)
      if (is.na(v)) bad("TRUE or FALSE")
      v
    },
    flex = {
      # a number here is a column position, never TRUE
      v <- if (grepl("^[0-9 |]+$", x)) NA else bool(x)
      if (!is.na(v)) v else ids(x)
    },
    list = .ard_spec_split(x),
    ids  = ids(x),
    blanks = {
      # row positions (0 before the first row, -1 after the last) are
      # whole numbers, as plan_blanks(where = ) takes them; else a rule
      p <- .ard_spec_split(x)
      if (length(p) && all(grepl("^-?[0-9]+$", p))) as.integer(p) else
        if (length(p) == 1L) p else bad("a named rule (between_groups) or row positions (0 | 5 | -1)")
    },
    sides = {
      # the rules of one kind of row: the sides drawn, or `none`
      v <- tolower(.ard_spec_split(x))
      if (identical(v, "none")) return(character())
      if (!length(v) || !all(v %in% c("top", "bottom", "left", "right"))) {
        bad("sides from top | bottom | left | right, or none")
      }
      v
    },
    text = gsub("\\n", "\n", gsub("\r\n", "\n",
                                   .ard_spec_unquote(x), fixed = TRUE),
                fixed = TRUE))
}

# A row of a display sheet as a named list of typed values (NULLs dropped).
.ard_spec_typed <- function(row, sheet) {
  ty <- .ard_spec_types[[sheet]]
  out <- list()
  for (cn in names(ty)) {
    v <- .ard_spec_value(row[[cn]], ty[[cn]],
                         sprintf("`%s$%s`", sheet, cn))
    if (!is.null(v)) out[[cn]] <- v
  }
  out
}


.ard_spec_schema <- function() {
  list(
    tables    = c("output_id", "cols", "rows", "label", "stats", "value",
                  "sep", "sort", "sort_stat", "na", "col_header_values", "total",
                  "total_position", "overall_label", "stat_groups", "stack",
                  "stack_sep", "stack_nest", "compare", "compare_by", "compare_position",
                  "show_keys", "keep_where", "keep_any", "keep_parents", "content_more"),
    variables = c("output_id", "variable", "label", "order", "levels",
                  "empty_levels", "under"),
    # the study's code list: a value's text and place (`list`: the study's
    # list a report's refers to, R/codelist_ref.R)
    codelists = c("output_id", "variable", "value", "label", "order", "under", "list"),
    cells     = c("output_id", "variable", "context", "row", "when",
                  "template", "digits", "signif"),
    # the statistics' decimals: every analysis variable's (variable blank),
    # and the exceptions of one variable
    digits    = c("output_id", "variable", "statistic", "digits"),
    # the table half: what as_rtftables() / rtftable() are told, read by
    # tfl_table_plan() and resolved like the plan's own verbs
    layout    = c("output_id", names(.ard_spec_types$layout)),
    columns   = c("output_id", names(.ard_spec_types$columns)),
    style     = c("output_id", names(.ard_spec_types$style)),
    cell_styles = c("output_id", names(.ard_spec_types$cell_styles)),
    col_header = c("output_id", names(.ard_spec_types$col_header)),
    # the report half: tfl_read_report_spec() / tfl_report()
    report    = c("output_id", names(.ard_spec_types$report)),
    page      = c("output_id", names(.ard_spec_types$page)),
    header    = c("output_id", names(.ard_spec_types$header)),
    footer    = c("output_id", names(.ard_spec_types$footer)),
    titles    = c("output_id", names(.ard_spec_types$titles)),
    footnotes = c("output_id", names(.ard_spec_types$footnotes)),
    tokens    = c("output_id", names(.ard_spec_types$tokens)))
}

# The facts the `study` sheet may state, one value each for the whole
# study, and what each accepts.
.ard_spec_study_keys <- list(rounding = c("r", "sas"),
                             # any text: where the files go, where the
                             # programs are (for {PROGRAM})
                             output_path = NULL, program_dir = NULL,
                             # the name of the default page configuration
                             # (the default page rows' set; YAML settings.style)
                             style = NULL,
                             # study$adam: whose levels it gets, or none
                             # (YAML settings.adam_levels)
                             adam_levels = c("define_xml", "define_spec", "none"))

# What a report's own row replaces a default row by.  `tables` has one row
# per report, so its key is the report itself.
.ard_spec_keys <- list(tables    = character(),
                       variables = "variable",
                       codelists = c("variable", "value"),
                       cells     = c("variable", "context", "row"),
                       digits    = c("variable", "statistic"),
                       layout    = character(),
                       columns   = "column",
                       style     = character(),
                       # the cell styles are one list of rules: a report's
                       # own rows replace the defaults whole
                       cell_styles = NA_character_,
                       # a header is one thing: a report's own cells replace
                       # the default header whole (see .ard_spec_scope)
                       col_header = NA_character_,
                       report    = character(),
                       page      = character(),
                       # the line sheets: the line is the key
                       header    = "line",
                       footer    = "line",
                       titles    = "line",
                       footnotes = "line",
                       # a report's own value replaces the default of its name
                       tokens    = "name")

# Page patterns: a named set of the report half's default rows -- the
# rows of these sheets whose output_id is "@<name>" (@Compact) -- that a
# report chooses with report$pattern.  A pattern says only what differs
# from the blank rows (Standard); a report's own rows go over its pattern's
# (.ard_spec_scope()).  An "@" is not a report's ID, so they never mix.
.ard_spec_pattern_sheets <- c("report", "page", "header", "footer",
                              "titles", "footnotes", "tokens")
.ard_spec_pattern_rx <- "^[A-Za-z][A-Za-z0-9_]*$"
.ard_spec_is_pattern <- function(id) !is.na(id) & startsWith(id, "@")

# Sheets a later version will read (the rest of the RTF deliverable).  A
# workbook that already carries one is told so, not refused: the file can be
# written ahead of the reader.
.ard_spec_reserved <- c("figures")

# Columns an older workbook may still carry, and what became of them when
# the plan verbs were redesigned (rtfreporter#498).  No column is read under
# its former name: the workbook is told what to write instead.
.ard_spec_retired <- list(
  layout = c(stub_into = "renamed `stub_name`",
             colpages_carry = "renamed `colpages_keep`",
             group_show = "renamed `group_keep`",
             pages_by = paste0("removed: one page per value is ",
                               "`group_page = TRUE` with `group_col`")),
  # names that said no unit (iter02 of the brush-up, #64)
  columns = c(width = "renamed `rel_width` (a relative width)"),
  report = c(
    table_font_size = "renamed `table_font_size_half_points`",
    title_font_size = "renamed `title_font_size_half_points`",
    footnote_font_size = "renamed `footnote_font_size_half_points`"))

# A sheet in the shape the schema says: every column present, text trimmed,
# blank cells NA, wholly blank rows gone.  A column the sheet does not read is
# an error -- a typo in a header would otherwise be a setting that silently
# never applies -- except `note`, which is there for people.
.ard_spec_sheet <- function(d, sheet) {
  allowed <- .ard_spec_schema()[[sheet]]
  # (an empty sheet, as it always reads: made once a session)
  if (is.null(d) || (is.data.frame(d) && !nrow(d) && all(names(d) %in% allowed))) {
    key <- paste(c(sheet, allowed), collapse = "\r")
    got <- .ard_spec_sheet_empty[[key]]
    if (is.null(got)) {
      got <- .ard_spec_sheet_read(NULL, sheet, allowed)
      assign(key, got, envir = .ard_spec_sheet_empty)
    }
    return(got)
  }
  .ard_spec_sheet_read(d, sheet, allowed)
}
.ard_spec_sheet_empty <- new.env(parent = emptyenv())
.ard_spec_sheet_read <- function(d, sheet, allowed) {
  if (is.null(d)) d <- data.frame()
  d <- as.data.frame(d, stringsAsFactors = FALSE, check.names = FALSE)
  names(d) <- trimws(names(d))
  extra <- setdiff(names(d), c(allowed, "note"))
  if (length(extra)) {
    home <- vapply(extra, function(cn) {
      # (an old form of the sheets: R/spec_old_forms.R)
      why <- if (identical(sheet, "tables") && identical(cn, "header_n")) {
        sub("^the tables sheet's column `header_n` is no longer read: ", "",
            .old_form_text("header_n_column"))
      } else .ard_spec_retired[[sheet]][cn]
      if (!is.null(why) && !is.na(why)) return(paste0(" (", why, ")"))
      if (cn %in% names(.ard_spec_study_keys)) {
        return(" (one per study: a key of the `study` sheet)")
      }
      hit <- names(Filter(function(s) cn %in% s, .ard_spec_schema()))
      if (length(hit)) paste0(" (a `", hit[1L], "` column)") else ""
    }, "")
    .ard_stop(paste0(
      "The `", sheet, "` sheet has ",
      if (length(extra) == 1L) "a column" else "columns",
      " it does not read: ",
      paste0(sQuote(extra), home, collapse = ", "), ".\n",
      "  Its columns are: ", paste(allowed, collapse = ", "), ".\n",
      "  Free text goes in a `note` column."))
  }
  n <- nrow(d)
  out <- lapply(allowed, function(cn) {
    v <- if (cn %in% names(d)) d[[cn]] else rep(NA, n)
    if (identical(cn, "order")) return(suppressWarnings(as.numeric(v)))
    v <- trimws(as.character(v))
    v[!is.na(v) & !nzchar(v)] <- NA_character_
    v
  })
  out <- as.data.frame(stats::setNames(out, allowed),
                       stringsAsFactors = FALSE)
  if ("note" %in% names(d)) out$note <- as.character(d$note)
  body <- setdiff(allowed, "output_id")
  keep <- rowSums(!is.na(out[body])) > 0L
  # (a report row of only `@<name>` is a pattern with no page content: its place, #662)
  if (identical(sheet, "report")) keep <- keep | .ard_spec_is_pattern(out$output_id)
  out[keep, , drop = FALSE]
}

# One key per row, as a string, for the "same key" of the scoping rule.
.ard_spec_rowkey <- function(d, sheet) {
  cols <- .ard_spec_keys[[sheet]]
  if (!length(cols) || !nrow(d)) return(rep("", nrow(d)))
  do.call(paste, c(lapply(d[cols], function(v) ifelse(is.na(v), "", v)),
                   sep = "\r"))
}

# Two rows for one key in one scope.  In `cells` that is a chain (the rows
# are tried in sheet order), so only `tables` and `variables` can clash.
.ard_spec_dupes <- function(sp) {
  p <- .ard_spec_dupe_problems(sp)
  if (nrow(p)) .ard_stop(p$message[1L])
  invisible(NULL)
}

# every repeated key, one row each (keyed as the sheet is)
.ard_spec_dupe_problems <- function(sp) {
  out <- list()
  # one row per report on the sheets keyed by the report alone
  for (sh in c("tables", "layout", "style", "report", "page")) {
    t <- sp[[sh]]
    for (i in which(duplicated(t$output_id))) {
      id <- t$output_id[i]
      out[[length(out) + 1L]] <- .spec_problems_keyed(.pb(paste0(
        "The `", sh, "` sheet has two rows for ",
        if (is.na(id)) "the default (blank `output_id`)" else sQuote(id),
        ".\n  One row per report; merge them."), i), t, sh)
    }
  }
  for (sh in c("variables", "codelists", "digits", "columns", "header",
                "footer", "titles", "footnotes", "tokens")) {
    v <- sp[[sh]]
    if (is.null(v)) next
    key <- .ard_spec_keys[[sh]]
    kv <- do.call(paste, c(lapply(key, function(k) v[[k]]), sep = " / "))
    k <- paste(v$output_id, kv, sep = "\r")
    for (i in which(duplicated(k))) {
      out[[length(out) + 1L]] <- .spec_problems_keyed(.pb(paste0(
        "The `", sh, "` sheet has two rows for ", sQuote(kv[i]),
        if (!is.na(v$output_id[i])) paste0(" in ", sQuote(v$output_id[i]))
        else " among the defaults",
        ".\n  One row per ", paste(key, collapse = " / "), "; merge them."), i),
        v, sh)
    }
  }
  if (length(out)) do.call(rbind, out) else .spec_problems_empty()
}

# The `cell_styles` rows as plan_cell_style() takes them: something to
# style, a `where` that is an R condition, no `where` on the header, and
# -- as rtfreporter keeps one conditional rule per look -- one `where` row
# per look and report.
.ard_spec_check_cell_styles <- function(d) {
  .pb_stop_first(.ard_spec_cell_style_problems(d))
}

.ard_spec_cell_style_problems <- function(d) {
  out <- .pb_none()
  add <- function(m, i, f = "") out <<- rbind(out, .pb(m, i, f))
  looks <- c("bold", "italic", "align", "color", "background", "underline",
             "indent_twips")
  for (i in seq_len(nrow(d))) {
    r <- d[i, , drop = FALSE]
    at <- sprintf("`cell_styles` row %d", i)
    if (all(is.na(unlist(r[intersect(looks, names(r))])))) {
      add(paste0(at, " styles nothing: give bold, italic, underline, ",
                 "align, indent_twips, color or background."), i)
    }
    if (!is.na(r$where)) {
      ok <- tryCatch(is.call(str2lang(r$where)) || is.name(str2lang(r$where)),
                     error = function(e) FALSE)
      if (!ok) {
        add(sprintf("%s: `where` is not an R condition: %s", at,
                    sQuote(r$where)), i, "where")
        next
      }
      hdr <- tryCatch(.ard_spec_value(r$header, "bool", at),
                      error = function(e) NULL)
      if (isTRUE(hdr)) {
        add(paste0(at, ": the header has no rows for `where` to ",
                   "choose; leave one of them blank."), i, "header")
      }
    }
  }
  w <- which(!is.na(d$where))
  for (k in looks) {
    v <- w[!is.na(d[[k]][w])]
    dup <- duplicated(ifelse(is.na(d$output_id[v]), "", d$output_id[v]))
    for (j in v[dup]) {
      add(sprintf(paste0(
        "`cell_styles`: two rows with a `where` set `%s` for %s; a plan keeps ",
        "one conditional rule per look.\n  Join the conditions with | in ",
        "one row."), k, if (is.na(d$output_id[j])) "the defaults"
        else sQuote(d$output_id[j])), j, k)
    }
  }
  out
}

# The `study` sheet: `key` / `value`, one row per fact.  A named vector or
# list is taken too, so `study = c(rounding = "sas")` reads as it looks.
.ard_spec_study <- function(d) {
  if (is.null(d)) d <- data.frame(key = character(), value = character())
  if (!is.data.frame(d)) {
    if (is.null(names(d)) || !all(nzchar(names(d)))) {
      .ard_stop("`study` must be a key / value frame or a named vector.")
    }
    d <- data.frame(key = names(d), value = as.character(unlist(d)),
                    stringsAsFactors = FALSE)
  }
  d <- as.data.frame(d, stringsAsFactors = FALSE, check.names = FALSE)
  names(d) <- trimws(names(d))
  extra <- setdiff(names(d), c("key", "value", "note"))
  if (length(extra) || !all(c("key", "value") %in% names(d))) {
    .ard_stop(paste0("The `study` sheet has the columns `key` and `value` ",
                     "(and `note`), one row per study fact."))
  }
  out <- data.frame(key = trimws(as.character(d$key)),
                    value = trimws(as.character(d$value)),
                    stringsAsFactors = FALSE)
  out$value[!is.na(out$value) & !nzchar(out$value)] <- NA_character_
  # the rounding in either case ("SAS" is "sas"), held in lower case
  k <- !is.na(out$key) & out$key == "rounding" & !is.na(out$value)
  out$value[k] <- tolower(out$value[k])
  if ("note" %in% names(d)) out$note <- as.character(d$note)
  out <- out[!is.na(out$key) & nzchar(out$key), , drop = FALSE]
  # the keys of an ARD spec sharing the workbook are the ARD spec's (and its
  # retired `output`, which the ARD spec stops on)
  out <- out[!out$key %in% c(.spec_kind_keys$ard, "output"), , drop = FALSE]
  bad <- setdiff(out$key, names(.ard_spec_study_keys))
  if (length(bad)) {
    .ard_stop(sprintf("The `study` sheet has %s %s; it reads: %s.",
                      if (length(bad) == 1L) "a key it does not read:" else
                        "keys it does not read:",
                      paste(sQuote(bad), collapse = ", "),
                      paste(names(.ard_spec_study_keys), collapse = ", ")))
  }
  # a key left blank states nothing: drop it where another row states it
  # (two workbooks both list every key, one of them blank)
  said <- out$key[!is.na(out$value)]
  out <- out[!is.na(out$value) | !out$key %in% said, , drop = FALSE]
  out <- out[!(is.na(out$value) & duplicated(out$key)), , drop = FALSE]
  if (any(duplicated(out$key))) {
    .ard_stop(sprintf(paste0("The `study` sheet states %s twice; a study ",
                             "has one."), sQuote(out$key[duplicated(out$key)][1L])))
  }
  for (k in out$key) {
    v <- out$value[out$key == k]
    ok <- .ard_spec_study_keys[[k]]
    if (!is.na(v) && !is.null(ok) && !v %in% ok) {
      .ard_stop(sprintf("`study` %s must be %s; got %s.", sQuote(k),
                        paste(sQuote(ok), collapse = " or "), sQuote(v)))
    }
  }
  rownames(out) <- NULL
  out
}

.ard_spec_study_value <- function(sp, key) {
  st <- sp$study
  if (is.null(st) || !nrow(st)) return(NA_character_)
  v <- st$value[st$key == key]
  if (length(v)) v[1L] else NA_character_
}

# The layout before #474's rework was ONE sheet with every column on it.
# Say what moved where rather than listing columns it does not know.
.ard_spec_old_layout <- function(d) {
  .ard_stop(paste0(
    "This is the one-sheet layout, which is no longer read.  A definition ",
    "file now has\n  three sheets, one per grain:\n",
    "    tables     output_id, cols, rows, label, sort, ...\n",
    "    variables  output_id, variable, label, order, levels\n",
    "    cells      output_id, variable, context, row, when, template, ",
    "digits, signif\n",
    "  `label` / `order` / `levels` move to `variables` (once per variable), ",
    "`round` becomes\n  `rounding` on the `study` sheet (one per study), and the ",
    "rest stays on `cells`.  ",
    "tfl_table_spec_template() writes the new layout."))
}

#' A workbook-shaped definition of how an ARD becomes a table
#'
#' @description
#' `tfl_table_spec()` validates the definition that [rtfreporter::widen_ard()] accepts as
#' `spec =`, and [tfl_read_table_spec()] builds one from a workbook.  It holds
#' what would otherwise be repeated in every script --- which keys go
#' across and down, the display label and order of each variable, and the
#' template and digits of every row --- in **one sheet per grain**, so
#' that each fact is written once:
#'
#' | sheet | one row per | holds |
#' |---|---|---|
#' | `study` | study fact | the rounding family (`key` / `value`) |
#' | `tables` | report | the roles and the table-wide options |
#' | `variables` | variable | display label, order, level order |
#' | `cells` | line of a cell | template, guard, digits |
#' | `digits` | statistic | its decimals, for every variable or one |
#' | `layout` | report | pages, groups, blank rows, stub |
#' | `columns` | printed column | width, row title, decimal split, hidden |
#' | `style` | report | border, row heights, font |
#' | `cell_styles` | styling | the cells chosen, bold, italic, colour |
#' | `col_header` | header cell | line, columns, span, text, borders |
#'
#' The first four say how the ARD becomes a table data frame; the last
#' four how that becomes `rtftable` pages.  [rtfreporter::table_plan()] reads them all
#' (`tfl_table_plan(data, )`), as the first layers of a plan, so a verb
#' written after it still wins.
#'
#' @section `study`:
#' What is **one for the whole study** by definition, as `key` / `value`
#' rows.  Today that is `rounding` --- `r` (half to even) or `sas` (half
#' away from zero), see [rtfreporter::round_num()] --- so that no two tables of one
#' study can round differently.  Blank leaves it to
#' `getOption("rtfreporter.rounding")`.
#'
#' @section One rule on the other sheets:
#' Every sheet but `study` starts with `output_id`.  **Blank means a study-wide
#' default; a row naming the report replaces the default row with the same
#' key** --- the whole `tables` row for that report, the `variables` row
#' for that variable, the `cells` rows for that variable / context / row.
#' So one workbook can hold a house style and every report's own changes to
#' it.  [tfl_read_table_spec()] narrows it to one report with `output_id =`.
#'
#' @section Page patterns:
#' The report half (`report`, `page`, `header`, `footer`, `titles`,
#' `footnotes`, `tokens`) can hold **named page patterns** besides the
#' blank rows: rows whose `output_id` is `@` and a name (`@Compact`) --- a
#' compact page for the PK tables, say.  A pattern says only what differs
#' from the blank rows (Standard), by the same rule; a report chooses it
#' with `report$pattern` (blank: Standard).  A report's own rows go over
#' its pattern's, its pattern's over Standard's, and `(none)` takes a line
#' out at either level.  Standard's header, footer, tokens and font stay
#' the study's setup ([tfl_report_setup_code()]); what a pattern changes is
#' written in the program of each report that uses it.
#'
#' Explicit [rtfreporter::widen_ard()] arguments win over the spec, and the spec wins
#' over the defaults.
#'
#' Lists inside a cell are `|`-separated (`TRTA | SEX`).  A column
#' called `note` is allowed on any sheet and never read; any other column a
#' sheet does not know is an error, so a mistyped header cannot become a
#' setting that silently never applies.
#'
#' @section `tables`:
#' \describe{
#'   \item{`cols`}{Column keys, outermost first: `TRTA | SEX`.}
#'   \item{`rows`}{Row keys, in output order.  `name = column` renames
#'     (`group1 = AEBODSYS`); a quoted value is a constant heading
#'     (`group1 = "Worst Post-Baseline Values"`).}
#'   \item{`label`}{The row-label source, in the same notation
#'     (`label = AEDECOD`).  Blank keeps `.label`; `NA` builds it to tell
#'     rows apart and then drops it; `NULL` leaves it out.}
#'   \item{`stats`, `value`, `na`}{How a cell is filled, as
#'     [rtfreporter::plan_cells()] takes them: `stats = rows` puts each
#'     statistic on a row of its own.}
#'   \item{`sort`}{`TRUE`, `FALSE`, or the keys in order, `-` for
#'     descending: `.overall | group1 | .depth | -n | label`.}
#'   \item{`sort_stat`}{The statistic totalled across the columns for a
#'     frequency order ([rtfreporter::plan_sort()]'s `stat`).}
#'   \item{`sep`}{What joins several column keys into one column's name
#'     (`Placebo____n` by default; `_` gives `Placebo_n`), the name the
#'     `columns` sheet refers to ([rtfreporter::plan_columns()]'s `sep`).}
#'   \item{`col_header_values`}{Which population a `col_header` text's `{n}` is,
#'     on pages split by a group value: `page` (each page's own --- the
#'     subjects with that lab test) or `table` (the analysis set, the
#'     ARD rows without the page key).  Several at once name their
#'     tokens: `n = page | N = table` gives `{n}` and `{N}`.  Blank: the
#'     page's, with a warning when the ARD states both.  See
#'     [rtfreporter::plan_col_header()]'s `values`.}
#'   \item{`total`}{The heading of a **Total column** (`Total`): the ARD's
#'     overall rows --- the analyses run again without their `by`
#'     (`analyses$overall`) --- as one more column, its `{n}` the study
#'     total ([rtfreporter::plan_total()]).  Blank: none.  No `ARM =
#'     "Total"` in the data: the ARD and the ARS keep only what the data
#'     has.}
#'   \item{`total_position`}{Where the Total column goes among the column
#'     key's values: `last` (blank) or `first`.}
#'   \item{`overall_label`}{The row of a hierarchy's overall counts -- the
#'     subjects with at least one event, from a `hierarchical` analysis with
#'     `args` `over_variables = TRUE` -- and what it prints ("Subjects with
#'     at least one TEAE").  It is the normalization's
#'     ([rtfreporter::normalize_ard()]'s `overall`): the report's program
#'     writes it with [tfl_normalize_code()].  Blank: no such row.}
#'   \item{`stack`}{Subgroups as one pair of keys, its layers after `=`:
#'     `subgroup = ALL, SEX, AGEGR1, AGEGR1 * SEX` (`*` crosses variables,
#'     `|` between several keys), or the strata slots, `subgroup = group2,
#'     group3`: the normalization's ([rtfreporter::normalize_ard()]'s
#'     `stack`), written by [tfl_normalize_code()].  `rows` then names
#'     `subgroup` and `subgroup_level`, whatever group slot each variable
#'     came in.  Blank: none.}
#'   \item{`stack_sep`}{What joins a crossed layer's names and levels
#'     (`AGEGR1 / SEX`, `65-80 / F`).  Blank: ` / `.}
#'   \item{`stack_nest`}{`TRUE`: a crossed layer's outer levels in a key of
#'     their own, `<name>_outer`, its innermost in `<name>_level`, so `rows`
#'     `grp = subgroup | outer = subgroup_outer | lvl = subgroup_level` with
#'     a stub prints the outer level as a heading.  Blank: `FALSE`.}
#'   \item{`compare`, `compare_by`, `compare_position`}{Comparison columns
#'     ([rtfreporter::plan_compare()]): their names (`p | diff`), each
#'     reading the ARD's comparison records -- a test's p-value, a
#'     difference and its CI, the column key with no value -- onto the row
#'     of their variable.  A column's templates are the `cells` rows whose
#'     `variable` is its name (one a `context` when a test prints another
#'     way).  `compare_by` splits the comparisons into columns, one a
#'     level; `compare_position` is `last` (blank) or `first`.}
#'   \item{`keep_where`, `keep_any`, `keep_parents`}{Rows kept by a
#'     condition over the record ([rtfreporter::plan_filter()]): one R
#'     condition in its guard language (`p >= 0.05`; several joined by `&`);
#'     `keep_any = FALSE` asks it of every column, not any; `keep_parents =
#'     drop` judges a parent row (a SOC) by its own counts instead of
#'     keeping it with its children.  Blank: every row.}
#'   \item{`show_keys`}{Row keys the table also shows as variables, `|`
#'     between them (`SEX | AGEGR1`): their own counts stay in the body,
#'     a block of their own beside a subgroup layer
#'     ([rtfreporter::table_plan()]'s `show_keys`).  Blank: none.}
#'   \item{`stat_groups`}{One record's statistics in named groups, `|`
#'     between groups, `,` between a group's statistics: `n = N | orr_ci =
#'     n, estimate, conf.low, conf.high` ([rtfreporter::plan_stat_groups()]).
#'     The key `.stat_group` then names them in `cols` (`TRT01A |
#'     .stat_group`: N in one column, the rate and CI in the next), and a
#'     `cells` row's `variable` may be a group's name.  Blank: none.}
#' }
#'
#' @section `variables`:
#' \describe{
#'   \item{`variable`}{An analysis variable, or any column key (`BGRADE`,
#'     `ATPT`, or the label column's own name).}
#'   \item{`label`}{Display text replacing the variable's name.}
#'   \item{`order`}{Number; the order the variables appear in
#'     (`plan_levels(variable = c("AGE", "SEX"))`: the values of the ARD's
#'     `variable` column; one not numbered comes after, in the ARD's order).}
#'   \item{`levels`}{The order of its values (the codes the ARD holds): `Grade 0 | Grade 1 | Total`;
#'     `F = Female | M = Male` gives each value its text too (a named order,
#'     `plan_levels(SEX = c(F = "Female", M = "Male"))`).}
#'   \item{`empty_levels`}{`show` (blank, the default) or `hide`: whether
#'     its values that no record has -- a code list's value, counted 0 in
#'     every column of an ARD made with the study's code lists -- get a row
#'     (`plan_levels(.drop_empty = )`).}
#'   \item{`under`}{Its rows under one level of another variable,
#'     `RACE: Asian` (that variable, a colon, the level as the table shows
#'     it): after that row, one stub indent deeper, its own heading dropped
#'     (`plan_nest()`); the sub-categories of a race from a second analysis
#'     on the same data.}
#' }
#'
#' @section `cells`:
#' \describe{
#'   \item{`variable`, `context`}{What the row applies to.  Either may be
#'     blank; both blank is the default for everything.  `variable` may
#'     also be a context or kind (`continuous`, `categorical`), as a
#'     `cells` map key may.}
#'   \item{`row`}{The row label (`Mean (SD)`).  Blank means one row per
#'     level, labelled by the level.}
#'   \item{`when`}{Optional guard, ordinary R over the statistics:
#'     `n == 0`.  **Several rows with the same variable / context / row are
#'     one chain**, tried in sheet order; the first whose guard holds and
#'     whose template resolves wins.}
#'   \item{`template`}{The cell recipe: `{mean} ({sd})`.}
#'   \item{`digits`}{Decimal places for tokens that name none, per token
#'     when comma-separated: `1,2` for `{mean} ({sd})`.}
#'   \item{`signif`}{Significant digits; wins over `digits`.}
#' }
#' A token with no format and no `digits` takes its statistic's decimals
#' from the `digits` sheet.
#'
#' For a `stats = rows` table (one statistic per row, the raw value in the
#' cell) a row with **no template** is instead that statistic's display
#' format: `row` names the statistic as the label column prints it (`N`,
#' `Mean`) and `digits` / `signif` say how many, for every value column
#' (`plan_digits(.rows = c(Mean = 2, SD = "3s"))`).
#'
#' @section `digits`:
#' The decimals of each statistic, so that a template is written once
#' (`{mean} ({sd})`) and the decimals once:
#' \describe{
#'   \item{`variable`}{Blank: every analysis variable (the table's rule).  A
#'     variable: its exception, over the rule.}
#'   \item{`statistic`}{The statistic, as the ARD names it: `mean`, `sd`,
#'     `p` (a percent: `1` prints `61.6`) ...}
#'   \item{`digits`}{Its decimals, a whole number; or significant digits,
#'     `3s` (`{mean:.3s}`).}
#' }
#' A token of a template that says its own format (`{mean:.2f}`) or the
#' row's `digits` win.  A table of `tables$value = stat_fmt` prints the
#' ARD's own text (`stat_fmt`): the sheet does not apply to it.
#'
#' @section `layout`:
#' One row per report, each column one argument of the plan verb its
#' prefix names:
#' \describe{
#'   \item{`pages_*`}{[rtfreporter::plan_paginate_rows()]: `max_rows`, `split`,
#'     `break_before` (the column `pages_break_before`: row positions to cut before, `20 | 40`, with
#'     `split = rows`), `min_group_rows`, `cont_label`, `page_by` (BY
#'     pages: the column(s) partitioning the body first, the row budget
#'     inside each), `heading` (each BY page's name from a template,
#'     `Treatment: {value} (N={n})`), `heading_at` (where that name prints:
#'     `section`, `title` or `none`).}
#'   \item{`group_*`}{`mode` and `collapse` of [rtfreporter::plan_row_group()].
#'     `group_page = TRUE` is [rtfreporter::plan_paginate_group()]: one page per
#'     value of `group_col` (blank: the outermost row key), and
#'     `group_keep = FALSE` leaves that column unprinted, and
#'     `group_heading` names each page from a template (`{value}`, `{n}`),
#'     and `group_heading_at` says where the name prints (`section`, the
#'     section header; `title`, under the titles; `none`): the default of
#'     the report's `rtf_tables(auto_section = , auto_title = )`.}
#'   \item{`blank_*`}{[rtfreporter::plan_blanks()]: `where`, `first`, `last`,
#'     `counted`.}
#'   \item{`stub_*`}{[rtfreporter::plan_stub()]: `vars`, `name`, `indent`, `summary`,
#'     `before`, `heading` (the stub column's heading; `""`, quoted, for none).}
#'   \item{`colpages_*`}{[rtfreporter::plan_paginate_cols()]: `every`, `at`,
#'     `cut_by` (a separator in the column names, `____`: one block per
#'     key), `keep`, `fit` (`TRUE`: every block on page 1's scale; `FALSE`:
#'     each column keeps its width), `allow_span_break`, `order`.}
#' }
#'
#' @section `cell_styles`:
#' One row per [rtfreporter::plan_cell_style()], in order; a report's own
#' rows replace the default rows whole.
#' \describe{
#'   \item{`cols`}{The columns styled, `|` between them (`.values` for every
#'     value column); blank, every column.}
#'   \item{`header`}{`TRUE` styles the column header instead of the body.}
#'   \item{`where`}{An R condition over the table's columns choosing the
#'     rows (`label == "Any TEAE"`, `is.na(label)`); blank, every row.  A
#'     plan keeps one conditional rule per look, so two rows with a `where`
#'     may not set the same look -- join their conditions with `|`.}
#'   \item{`bold`, `italic`, `underline`, `align`, `color`, `background`,
#'     `indent_twips`}{The look: `TRUE` / `FALSE`, `left` / `center` /
#'     `right`, a colour (`#CC0000`), a left indent in twips (not on the
#'     header).}
#' }
#'
#' @section `columns`:
#' One row per printed column, by **name** --- the finished table's, so
#' a folded stub is the name given to `stub_name`.  `.values` stands for
#' every spread column, however many the data turned out to have.
#' \describe{
#'   \item{`rel_width`}{Relative width.  Named columns win over `.values`;
#'     when widths are given, every printed column needs one.}
#'   \item{`row_title`}{`TRUE` for a row-heading column.}
#'   \item{`decimal_split`}{`TRUE` to line up the decimal points
#'     ([rtfreporter::set_decimal_split()]).}
#'   Together with `style`'s `auto_width`, these are
#'   [rtfreporter::plan_columns()].
#'   \item{`hide`}{`TRUE` to use the column without printing it.}
#' }
#'
#' @section `style`:
#' One row per report, each column an argument of
#' [rtfreporter::plan_style()]: `border`, `align_count_pct`, `font`,
#' `font_size_half_points`, `row_height_twips`, `row_height_exact`,
#' `header_row_height_twips`, `blank_row_height_twips`,
#' `cell_padding_left_twips`, `cell_padding_right_twips`,
#' `cell_padding_top_twips`, `cell_padding_bottom_twips`, `cell_valign`,
#' `table_align`, `markup`, `blank_row_normalize`, and the rules of one
#' kind of row, `border_header`, `border_spanning`, `border_body`,
#' `border_first_row`, `border_last_row`, `border_group` (the rule under
#' each row group's last row): the sides drawn (`top | bottom`)
#' or `none`, as [rtfreporter::rtf_border()] takes them.  `border` and the
#' `border_*` columns are one or the other.  The table's default look,
#' `header_align`, `header_bold`, `header_italic`, `align`, `bold`,
#' `italic`, `underline` ([rtfreporter::rtf_table_style()]'s fields, made
#' into one style with the `border_*` columns), and its width,
#' `table_width_twips`, `table_width_pct`, `table_width_pct_of_writable`.
#' `auto_width` is [rtfreporter::plan_columns()]'s and `col_header_align`
#' [rtfreporter::plan_col_header()]'s.
#'
#' Values are checked where they are written: a number, `TRUE` / `FALSE`
#' or a `|`-list, as the column needs.  Quote a text value (`" (Cont.)"`)
#' to keep its leading or trailing spaces.
#'
#' @section `col_header`:
#' **One row per header cell**; `line` 1 is the top row.  A report's own
#' cells replace the default header whole.
#' \describe{
#'   \item{`cols`}{The columns the cell sits over, `|`-separated: a
#'     column name, `.values` (every spread column), a position or range
#'     (`3`, `3:31`, `3:last`), or `KEY = value` --- the spread columns
#'     whose column key `KEY` has that value (`variable = n`).}
#'   \item{`span`}{Blank: one cell over all of `cols`.  `each`: one cell
#'     per column.  A column key (`TRTA`): one cell per value of that
#'     key, over its columns --- an arm's spanner, however many arms.}
#'   \item{`text`}{The label.  A line break is Alt+Enter or `\n`.  The
#'     tokens of [rtfreporter::plan_col_header()] work: `{col}` (the column's own
#'     value), `{col1}`, `{col2}` (its keys, outermost first), `{n}` (the
#'     population of what the cell stands for: its column, or over an
#'     arm's spanner the arm), `{n1}`, `{n2}` (the population at that
#'     depth of the keys) and `{n:sum}` (the total over the cell's
#'     columns).  `{n}` is read from the ARD whenever a text uses it; a
#'     number the ARD does not state prints `NA` with a warning, and
#'     `plan_col_header(values = )` after `tfl_table_plan()` supplies it.
#'     Quote a text to keep leading spaces: `"  Category"`.}
#'   \item{`align`, `bold`, `border_top`, `border_bottom`}{As
#'     [rtfreporter::col_cell()] / [rtfreporter::rtf_border()] take them (`single`, `none`, ...).}
#' }
#'
#' @section Reserved for the rest of the report:
#' A later version will read the sheet `figures` under the same
#' `output_id` rule,
#' so the whole RTF deliverable can be defined in one workbook.  They are reported, not refused, when present today.  An
#' `about` sheet (`key` / `value`) may state `spec_version`; sheets whose
#' name starts with `_` are ignored.
#'
#' @param tables,variables,cells,digits,layout,columns,style,col_header,cell_styles
#'   Data frames with the columns above; missing columns are added as `NA`.
#' @param report,page,header,footer,titles,footnotes,tokens The report sheets, as
#'   data frames with the columns [tfl_read_report_spec()] describes.  `tables` may instead be a named list of the
#'   sheets, or an `tfl_table_spec` (returned as it is).
#' @param study The `study` sheet: a `key` / `value` frame, or a named
#'   vector such as `c(rounding = "sas")`.
#'
#' @return An object of class `tfl_table_spec`: a list of the sheets' data
#'   frames.
#'
#' @section The table engine:
#' The ARD functions and the plan are rtfreporter's:
#' `help("ard-tables", package = "rtfreporter")`.
#'
#' @seealso [tfl_read_table_spec()], [tfl_write_table_spec()], [tfl_table_spec_template()]
#' @export
tfl_table_spec <- function(tables = NULL, variables = NULL, cells = NULL,
                       study = NULL, layout = NULL, columns = NULL,
                       style = NULL, col_header = NULL, report = NULL,
                       page = NULL, header = NULL, footer = NULL,
                       titles = NULL, footnotes = NULL, cell_styles = NULL,
                       tokens = NULL, digits = NULL) {
  if (inherits(tables, "tfl_table_spec")) return(tables)
  if (is.data.frame(tables) && "template" %in% names(tables) &&
      is.null(variables) && is.null(cells)) {
    .ard_spec_old_layout(tables)
  }
  args <- list(study = study, tables = tables, variables = variables,
               cells = cells, layout = layout, columns = columns,
               style = style, cell_styles = cell_styles,
               col_header = col_header, report = report,
               page = page, header = header, footer = footer,
               titles = titles, footnotes = footnotes, tokens = tokens,
               digits = digits)
  if (is.list(tables) && !is.data.frame(tables)) args <- tables
  res <- .table_spec_problems(args)
  p <- res$problems
  if (nrow(p)) .spec_stop(p$message[1L], p, "tflspec_table_spec_error")
  sp <- res$sp
  class(sp) <- "tfl_table_spec"
  sp
}

# The sheets of a table definition in shape, and every problem of them
# (.spec_problems_keyed()'s rows) in the order tfl_table_spec() meets them:
# it stops on the first.  A sheet that cannot be read is one problem, and
# is then read without the columns it does not read; a cell that is not
# what its column takes is one problem.
.table_spec_problems <- function(args) {
  pr <- list()
  # (a check with no problem adds no rows)
  put <- function(p) if (NROW(p)) pr[[length(pr) + 1L]] <<- p
  keyed <- function(p, d, sheet) put(.spec_problems_keyed(p, d, sheet))
  sheets <- c("study", names(.ard_spec_schema()))
  bad <- setdiff(names(args), sheets)
  if (length(bad) || (length(args) && is.null(names(args)))) {
    put(.spec_problem(paste0("A spec list holds the sheets ",
                             paste(sheets, collapse = ", "), "; it also had: ",
                             paste(sQuote(bad), collapse = ", "))))
    args <- if (is.null(names(args))) list() else args[intersect(names(args), sheets)]
  }
  study <- tryCatch(.ard_spec_study(args$study), error = function(e) {
    put(.spec_problem(conditionMessage(e), "study"))
    .ard_spec_study(NULL)
  })
  read_sheet <- function(sh) {
    tryCatch(.ard_spec_sheet(args[[sh]], sh), error = function(e) {
      d <- tryCatch(as.data.frame(args[[sh]], stringsAsFactors = FALSE,
                                  check.names = FALSE), error = function(e) NULL)
      extra <- if (is.null(d)) character() else
        setdiff(trimws(names(d)), c(.ard_spec_schema()[[sh]], "note"))
      put(.spec_problem(conditionMessage(e), sh,
                        field = if (length(extra)) extra[1L] else ""))
      if (!is.null(d)) {
        names(d) <- trimws(names(d))
        d <- d[intersect(names(d), c(.ard_spec_schema()[[sh]], "note"))]
      }
      tryCatch(.ard_spec_sheet(d, sh), error = function(e) .ard_spec_sheet(NULL, sh))
    })
  }
  sp <- c(list(study = study),
          stats::setNames(lapply(names(.ard_spec_schema()), read_sheet),
                          names(.ard_spec_schema())))
  keyed(.ard_spec_token_problems(sp$tokens), sp$tokens, "tokens")
  keyed(.codelists_problems(sp$codelists), sp$codelists, "codelists")
  sp <- .codelist_variable_rows(sp)
  keyed(.ard_spec_digit_problems(sp$digits), sp$digits, "digits")
  t <- sp$tables
  for (what in c("stats", "value")) {
    ok <- switch(what, stats = c("cells", "rows"), value = c("stat", "stat_fmt"))
    i <- which(!is.na(t[[what]]) & !t[[what]] %in% ok)
    keyed(.pb(sprintf("`tables$%s` must be %s; got %s.", what,
                      paste(sQuote(ok), collapse = " or "), sQuote(t[[what]][i])),
              i, rep(what, length(i))), t, "tables")
  }
  v <- sp$variables
  i <- which(is.na(v$variable))
  keyed(.pb(rep("Every `variables` row needs a `variable`.", length(i)), i,
            rep("variable", length(i))), v, "variables")
  el <- tolower(trimws(v$empty_levels))
  i <- which(!is.na(el) & !el %in% c("show", "hide"))
  keyed(.pb(sprintf("`variables$empty_levels` must be 'show' or 'hide'; got %s.",
                    sQuote(v$empty_levels[i])), i,
            rep("empty_levels", length(i))), v, "variables")
  # a report is a table, a listing or a figure; its own code is a step's
  # (data_code, content_code), not a type
  rp <- sp$report
  ty <- tolower(trimws(rp$type %||% rep(NA_character_, nrow(rp))))
  i <- which(!is.na(ty) & nzchar(ty) & !ty %in% c("table", "listing", "figure"))
  keyed(.pb(as.character(ifelse(ty[i] == "user",
                   paste0("`report$type` user is no longer a type: the report's own code ",
                          "is its `content_code` (or `data_code`), and its type table, ",
                          "listing or figure."),
                   sprintf("`report$type` must be table, listing or figure; got %s.",
                           sQuote(rp$type[i])))),
            i, rep("type", length(i))), rp, "report")
  # a figure's size: a number of inches, fit (the page's body) or blank
  for (cn in c("figure_width_in", "figure_height_in")) {
    fv <- rp[[cn]] %||% rep(NA_character_, nrow(rp))
    bad <- which(vapply(fv, function(x) inherits(tryCatch(.fig_size_cell(x), error = function(e) e), "error"), NA))
    keyed(.pb(sprintf("`report$%s` is a number of inches or fit; got %s.", cn, sQuote(fv[bad])),
              bad, rep(cn, length(bad))), rp, "report")
  }
  # under: another variable, a colon, one of its levels
  un <- v$under %||% rep(NA_character_, nrow(v))
  i <- which(!is.na(un) & !grepl("^[^:]+:\\s*\\S", un))
  keyed(.pb(sprintf("`variables$under` is a variable, a colon and one of its levels (RACE: Asian); got %s.",
                    sQuote(un[i])), i, rep("under", length(i))), v, "variables")
  # a row with no template is a stats = rows display format, which needs
  # the format it is there to give
  ce <- sp$cells
  i <- which(is.na(ce$template) & is.na(ce$digits) & is.na(ce$signif))
  keyed(.pb(sprintf(paste0(
    "`cells` row %d has no `template`, and no `digits` / `signif` ",
    "either.\n  A row is a template, or -- for a stats = rows table -- ",
    "the format of one statistic."), i), i, rep("template", length(i))),
    ce, "cells")
  i <- which(is.na(sp$columns$column))
  keyed(.pb(rep("Every `columns` row needs a `column`.", length(i)), i,
            rep("column", length(i))), sp$columns, "columns")
  ch <- sp$col_header
  i <- which(is.na(ch$line) | is.na(ch$cols))
  keyed(.pb(rep("Every `col_header` row needs a `line` and `cols`.", length(i)),
            i, ifelse(is.na(ch$line[i]), "line", "cols")), ch, "col_header")
  keyed(.ard_spec_cell_style_problems(sp$cell_styles), sp$cell_styles,
        "cell_styles")
  for (sh in names(.ard_spec_schema())) keyed(.ard_spec_pattern_problems(sp, sh),
                                              sp[[sh]], sh)
  # where a report's ARD comes from: its ARD definition (blank, or own),
  # an ARD made elsewhere and taken in (import:<the file in input/ard/>),
  # or -- a figure's -- a table's (table:<its output_id>)
  src <- sp$report$ard_source %||% character()
  i <- which(!is.na(src) & !grepl("^(import|table):[^[:space:]]|^own$", src))
  keyed(.pb(sprintf(paste0(
    "`report$ard_source` is blank or own (the report's ARD definition), ",
    "import:<file> (an ARD taken in) or table:<output_id> (a figure: ",
    "that table's ARD); not %s."), sQuote(src[i])), i,
    rep("ard_source", length(i))), sp$report, "report")
  # every cell is what its column takes
  for (sh in names(.ard_spec_types)) {
    d <- sp[[sh]]
    ty <- .ard_spec_types[[sh]]
    out <- .pb_none()
    for (i in seq_len(nrow(d))) {
      for (cn in names(ty)) {
        m <- tryCatch({
          .ard_spec_value(d[[cn]][i], ty[[cn]], sprintf("`%s$%s`", sh, cn))
          NULL
        }, error = function(e) conditionMessage(e))
        if (!is.null(m)) out <- rbind(out, .pb(m, i, cn))
      }
    }
    keyed(out, d, sh)
  }
  put(.ard_spec_dupe_problems(sp))
  p <- do.call(rbind, c(list(.spec_problems_empty()), pr))
  rownames(p) <- NULL
  list(sp = sp, problems = p)
}

#' @export
print.tfl_table_spec <- function(x, ...) {
  ids <- .ard_first_seen(stats::na.omit(unlist(lapply(x, `[[`, "output_id"))))
  ids <- ids[!.ard_spec_is_pattern(ids)]
  cat("<tfl_table_spec>",
      if (!is.null(attr(x, "output_id"))) paste0(" for ",
        sQuote(attr(x, "output_id")))
      else if (length(ids)) paste0(" for ", length(ids), " report",
                                   if (length(ids) > 1L) "s" else "",
                                   ": ", paste(ids, collapse = ", "))
      else "", "\n", sep = "")
  st <- x$study
  if (!is.null(st) && nrow(st)) {
    cat("  study      ", paste0(st$key, " = ",
                                ifelse(is.na(st$value), "(blank)", st$value),
                                collapse = ", "), "\n", sep = "")
  }
  for (s in names(.ard_spec_schema())) {
    cat(sprintf("  %-10s %3d row%s\n", s, nrow(x[[s]]),
                if (nrow(x[[s]]) == 1L) "" else "s"))
  }
  invisible(x)
}

# The problems of the page patterns on one sheet: an "@" row on a sheet a
# pattern has no rows of, a name not a pattern's, a report choosing a
# pattern no row defines, a pattern or the blank row choosing one.
.ard_spec_pattern_problems <- function(sp, sheet) {
  d <- sp[[sheet]]
  if (is.null(d) || !nrow(d)) return(.pb_none())
  id <- d$output_id
  at <- which(.ard_spec_is_pattern(id))
  if (!sheet %in% .ard_spec_pattern_sheets) {
    return(.pb(sprintf(paste0(
      "`%s`: %s is a page pattern's row; a pattern has rows of %s only."),
      sheet, sQuote(id[at]), paste(.ard_spec_pattern_sheets, collapse = ", ")),
      at, rep("output_id", length(at))))
  }
  nm <- substring(id[at], 2L)
  bad <- at[!grepl(.ard_spec_pattern_rx, nm)]
  out <- .pb(sprintf(paste0(
    "`%s$output_id` %s: a page pattern is @ and a name -- a letter, then ",
    "letters, digits or _ (@Compact)."), sheet, sQuote(id[bad])),
    bad, rep("output_id", length(bad)))
  if (!identical(sheet, "report")) return(out)
  p <- d$pattern %||% rep(NA_character_, nrow(d))
  p <- sub("^@", "", trimws(p))
  said <- which(!is.na(p) & nzchar(p))
  defined <- unique(substring(unlist(lapply(sp[.ard_spec_pattern_sheets], function(x)
    x$output_id[.ard_spec_is_pattern(x$output_id)])), 2L))
  i <- said[is.na(id[said])]
  out <- rbind(out, .pb(rep(paste0(
    "`report$pattern` on the default row (blank output_id): the default rows ",
    "are Standard; a report chooses its pattern on its own row."), length(i)),
    i, rep("pattern", length(i))))
  i <- said[.ard_spec_is_pattern(id[said])]
  out <- rbind(out, .pb(sprintf(paste0(
    "`report$pattern` on %s: a pattern is the blank rows' changes, it ",
    "chooses no other."), sQuote(id[i])), i, rep("pattern", length(i))))
  i <- said[!is.na(id[said]) & !.ard_spec_is_pattern(id[said]) & !p[said] %in% defined]
  rbind(out, .pb(sprintf(paste0(
    "`report$pattern` %s: no page pattern of that name (no row's output_id ",
    "is %s).%s"), sQuote(p[i]), sQuote(paste0("@", p[i])),
    if (length(defined)) paste0(" The patterns: ", paste(defined, collapse = ", "), ".") else ""),
    i, rep("pattern", length(i))))
}

# Narrow a workbook to one report, applying the one rule on every sheet.
# `NULL` is fine for a workbook that defines one report (or none, only
# defaults); for several it has to be said which.
.ard_spec_scope <- function(sp, output_id = NULL) {
  if (!is.null(attr(sp, "output_id"))) {
    if (is.null(output_id) || identical(output_id, attr(sp, "output_id"))) {
      return(sp)
    }
  }
  ids <- .ard_first_seen(stats::na.omit(unlist(
    lapply(sp[names(.ard_spec_schema())], `[[`, "output_id"))))
  ids <- ids[!.ard_spec_is_pattern(ids)]
  if (is.null(output_id)) {
    if (length(ids) > 1L) {
      .ard_stop(paste0(
        "This spec defines ", length(ids), " reports (",
        paste(sQuote(ids), collapse = ", "), "); say which one:\n",
        "    tfl_read_table_spec(path, output_id = ", dQuote(ids[1L], FALSE), ")"))
    }
    if (!length(ids)) {
      if (NROW(sp$page)) attr(sp, "page_study") <- .page_study_cols(sp$page, output_id)
      return(sp)
    }
    output_id <- ids
  }
  if (!length(ids)) {
    # a file of defaults serves any report -- it is this one's (its
    # {output_id}, its own tokens)
    if (is.character(output_id) && length(output_id) == 1L && !is.na(output_id)) {
      attr(sp, "output_id") <- output_id
    }
    # every page row is the study's: the font, languages and size it says are
    # the setup's options(), as for a report narrowed from its own rows
    if (NROW(sp$page)) attr(sp, "page_study") <- .page_study_cols(sp$page, output_id)
    return(sp)
  }
  if (!is.character(output_id) || length(output_id) != 1L ||
      is.na(output_id)) {
    .ard_stop("`output_id` must be a single string.")
  }
  has_default <- any(vapply(sp[names(.ard_spec_schema())],
                            function(d) any(is.na(d$output_id)), NA))
  if (!output_id %in% ids) {
    if (!has_default) {
      .ard_stop(sprintf(paste0(
        "`output_id`: this spec has no row for %s and no default rows ",
        "either, so nothing would apply.\n  It defines: %s"),
        sQuote(output_id), paste(sQuote(ids), collapse = ", ")))
    }
    # Most reports in a shared file are covered by its defaults, so this is
    # normal; it is still worth saying, because a mistyped id looks exactly
    # the same from here.
    message(sprintf(paste0(
      "tfl_read_table_spec(): no row names %s, so the default rows are used.",
      "\n  The file defines: %s"),
      sQuote(output_id), paste(sQuote(ids), collapse = ", ")))
  }
  tokens_study <- character()
  page_study <- character()
  bands_own <- c(header = FALSE, footer = FALSE)
  # (the report's own rows alone, not its pattern's: a header or footer that
  # is the page configuration's, said by name, needs none of the report's)
  bands_report <- c(header = FALSE, footer = FALSE)
  # the study's own header and footer rows (Standard): a report's program
  # names the lines it shares with them (tfl_report_code(setup = TRUE))
  bands_study <- list()
  # the report's page pattern: its rows go under the report's own, over
  # the blank rows (Standard) -- as if the report had written them, merged
  # first with its own by the same rule
  pat <- .ard_spec_report_pattern(sp$report, output_id)
  # (a pattern with page rows is the page configuration of its name, the YAML
  # route's `style:`; NA: the study's default one)
  style <- if (!is.na(pat) && pat %in% .sheets_config_names(sp)) pat else NA_character_
  for (s in names(.ard_spec_schema())) {
    d <- sp[[s]]
    prow <- if (!is.na(pat) && s %in% .ard_spec_pattern_sheets)
      d[d$output_id %in% paste0("@", pat), , drop = FALSE]
    d <- d[is.na(d$output_id) | d$output_id == output_id, , drop = FALSE]
    if (s %in% names(bands_report)) bands_report[[s]] <- any(!is.na(d$output_id))
    if (NROW(prow)) d <- .ard_spec_over_pattern(d, prow, s, output_id)
    mine <- !is.na(d$output_id)
    # a header or footer of the report's own (not the study's): written in
    # its program, not left to the study's setup (tfl_report_setup_code())
    if (s %in% names(bands_own)) {
      bands_own[[s]] <- any(mine)
      bands_study[[s]] <- d[!mine, , drop = FALSE]
    }
    if (!length(.ard_spec_keys[[s]])) {
      # one row: the report's own values over the defaults, column by column
      if (sum(mine) && sum(!mine)) {
        row <- d[!mine, , drop = FALSE]
        own <- d[mine, , drop = FALSE]
        for (cn in names(own)) if (!is.na(own[[cn]])) row[[cn]] <- own[[cn]]
        # the items no column says: the defaults' and the report's both (a
        # study's plan_stub(heading = ) beside a report's own item)
        cm <- "content_more"
        if (cm %in% names(own) && !is.na(own[[cm]]) && !is.na(d[[cm]][!mine][1L])) {
          row[[cm]] <- .sheet_more_out(c(.sheet_more_in(d[[cm]][!mine][1L], items = TRUE),
                                         .sheet_more_in(own[[cm]], items = TRUE)), items = TRUE)
        }
        d <- row
      }
    } else if (identical(.ard_spec_keys[[s]], NA_character_)) {
      if (any(mine)) d <- d[mine, , drop = FALSE]
    } else {
      k <- .ard_spec_rowkey(d, s)
      d <- d[mine | !(k %in% k[mine]), , drop = FALSE]
    }
    # the study's tokens (its default rows, no report's own): the ones a
    # program may leave to options(rtfreporter.tokens = ) (tfl_report_setup_code())
    if (identical(s, "tokens")) tokens_study <- trimws(d$name[is.na(d$output_id)])
    # the page's font and size the study's row gives and the report's does
    # not: left to the setup's options() (tfl_report_setup_code())
    if (identical(s, "page")) {
      pg <- sp[[s]]
      if (!is.na(pat)) pg$output_id[pg$output_id %in% paste0("@", pat)] <- output_id
      page_study <- .page_study_cols(pg, output_id)
    }
    d$output_id <- rep(output_id, nrow(d))
    rownames(d) <- NULL
    sp[[s]] <- d
  }
  attr(sp, "output_id") <- output_id
  attr(sp, "pattern") <- pat
  attr(sp, "tokens_study") <- tokens_study
  attr(sp, "page_study") <- page_study
  attr(sp, "bands_own") <- bands_own
  attr(sp, "bands_report") <- bands_report
  attr(sp, "style") <- style
  attr(sp, "bands_study") <- bands_study
  sp
}

# The page pattern a report chooses (its own report row's `pattern`), NA
# for Standard (blank)
.ard_spec_report_pattern <- function(report, output_id) {
  p <- report$pattern
  if (is.null(p)) return(NA_character_)
  p <- p[report$output_id %in% output_id]
  p <- trimws(p[!is.na(p)])
  p <- p[nzchar(p)]
  if (length(p)) sub("^@", "", p[1L]) else NA_character_
}

# A report's own rows of one sheet over its pattern's (the first of the two
# stages: the result is the report's own, then put over the blank rows as
# always).  One-row sheets cell by cell, line sheets and tokens by their key
# -- a report's "(none)" line takes the pattern's line out, as the
# pattern's takes Standard's out.
.ard_spec_over_pattern <- function(d, prow, sheet, output_id) {
  own <- d[!is.na(d$output_id), , drop = FALSE]
  base <- d[is.na(d$output_id), , drop = FALSE]
  if (!length(.ard_spec_keys[[sheet]])) {
    row <- prow[1L, , drop = FALSE]
    if (nrow(own)) for (cn in names(own)) if (!is.na(own[[cn]][1L])) row[[cn]] <- own[[cn]][1L]
    mine <- row
  } else {
    kp <- .ard_spec_rowkey(prow, sheet)
    ko <- if (nrow(own)) .ard_spec_rowkey(own, sheet) else character()
    mine <- rbind(own, prow[!kp %in% ko, , drop = FALSE])
  }
  mine$output_id <- rep(output_id, nrow(mine))
  rbind(base, mine)
}

# The study-wide options of the page sheet, rtfreporter's options they are
.page_options <- c(font = "rtfreporter.font",
                   font_lang = "rtfreporter.font_lang",
                   font_size_half_points = "rtfreporter.font_size_half_points")

# Of the page's study-wide options, the ones the study's row (blank
# `output_id`) says and the report's own row does not
.page_study_cols <- function(d, output_id) {
  said <- function(rows) {
    names(.page_options)[vapply(names(.page_options), function(cn)
      !is.null(d[[cn]]) && any(!is.na(d[[cn]][rows]) & nzchar(trimws(d[[cn]][rows]))), NA)]
  }
  setdiff(said(is.na(d$output_id)), said(d$output_id %in% output_id))
}

# `a | b | c` -> c("a", "b", "c")
.ard_spec_split <- function(x) {
  if (is.null(x) || is.na(x)) return(character())
  v <- trimws(strsplit(x, "|", fixed = TRUE)[[1L]])
  v[nzchar(v)]
}

# One reference, as written in a `tables` cell: `col`, `name = col`, or a
# quoted constant (`name = "Worst Post-Baseline Values"`), which is the
# formula-template form of the argument.
.ard_spec_ref <- function(x) {
  m <- regmatches(x, regexec("^([A-Za-z.][A-Za-z0-9._]*)\\s*=\\s*(.+)$", x))[[1L]]
  nm <- if (length(m)) m[2L] else ""
  v  <- trimws(if (length(m)) m[3L] else x)
  q <- regmatches(v, regexec("^([\"'])(.*)\\1$", v))[[1L]]
  val <- if (length(q)) eval(call("~", q[3L]), baseenv()) else v
  list(name = nm, value = val)
}

.ard_spec_refs <- function(x) {
  parts <- lapply(.ard_spec_split(x), .ard_spec_ref)
  if (!length(parts)) return(NULL)
  nms  <- vapply(parts, `[[`, "", "name")
  vals <- lapply(parts, `[[`, "value")
  if (any(vapply(vals, inherits, NA, "formula"))) {
    # a list keeps no name for an element that had none, and an unnamed
    # row key then has no output column; its own name is the one it means
    own <- !nzchar(nms) & !vapply(vals, inherits, NA, "formula")
    nms[own] <- unlist(vals[own])
    return(stats::setNames(vals, nms))
  }
  v <- unlist(vals)
  if (any(nzchar(nms))) names(v) <- nms
  v
}

# The table-wide arguments one `tables` row supplies, as widen_ard() takes
# them.  Only what the row says is returned: an argument it leaves blank
# keeps widen_ard()'s own default.
.ard_spec_table_args <- function(sp) {
  out <- list()
  # (the study's rounding, its force: an in-process build applies it here)
  out$rounding <- .study_rounding(sp)
  t <- sp$tables
  if (!nrow(t)) return(out)
  t <- t[1L, , drop = FALSE]
  if (!is.na(t$cols)) out$cols <- .ard_spec_split(t$cols)
  # row keys the table also shows as variables (table_plan(show_keys = ))
  if ("show_keys" %in% names(t) && !is.na(t$show_keys) && nzchar(trimws(t$show_keys))) {
    out$show_keys <- .split_bar(t$show_keys)
  }
  if (!is.na(t$rows)) out$rows <- .ard_spec_refs(t$rows)
  if (!is.na(t$label)) {
    out["label"] <- list(switch(t$label, "NA" = NA, "NULL" = NULL,
                                .ard_spec_refs(t$label)))
  }
  for (a in c("stats", "value", "sep", "sort_stat", "na")) {
    if (!is.na(t[[a]])) out[[a]] <- t[[a]]
  }
  if (!is.na(t$sort)) {
    out$sort <- switch(toupper(t$sort), "TRUE" = TRUE, "FALSE" = FALSE,
                       .ard_spec_split(t$sort))
  }
  if ("col_header_values" %in% names(t) && !is.na(t$col_header_values)) {
    out$col_header_values <- .ard_spec_col_header_values(t$col_header_values)
  }
  # a record's statistics in groups (plan_stat_groups())
  if ("stat_groups" %in% names(t) && !is.na(t$stat_groups) && nzchar(trimws(t$stat_groups))) {
    out$stat_groups <- .ard_spec_stat_groups(t$stat_groups)
  }
  # a Total column: its heading, and its place (plan_total())
  if ("total" %in% names(t) && !is.na(t$total) && nzchar(trimws(t$total))) {
    out$total <- trimws(t$total)
    pos <- if ("total_position" %in% names(t)) t$total_position else NA
    if (!is.na(pos)) {
      pos <- tolower(trimws(pos))
      if (!pos %in% c("first", "last")) {
        .ard_stop(sprintf(
          "`tables$total_position` is first or last; got %s.", sQuote(pos)))
      }
      out$total_position <- pos
    }
  }
  out
}

# `stat_groups`: "n = N | orr_ci = n, estimate, conf.low" as plan_stat_groups()
# takes it, list(n = "N", orr_ci = c("n", "estimate", "conf.low"))
.ard_spec_stat_groups <- function(x, col = "stat_groups", what = "statistic",
                                  example = "n = N | orr_ci = n, estimate, conf.low, conf.high") {
  parts <- .split_bar(x)
  bad <- parts[!grepl("^[^=]+=.+$", parts)]
  if (length(bad)) {
    .ard_stop(sprintf(paste0(
      "`tables$%s`: %s is not `name = %s, %s`.  ",
      "Write the groups as `%s`."),
      col, paste(sQuote(bad), collapse = ", "), what, what, example))
  }
  nm <- trimws(sub("=.*$", "", parts))
  st <- lapply(sub("^[^=]+=", "", parts), function(v) trimws(strsplit(v, ",", fixed = TRUE)[[1L]]))
  stats::setNames(st, nm)
}

# `col_header_values`: which population a header's {n} is -- `page` or
# `table` -- or several tokens at once, `n = page | N = table`: as it is,
# plan_col_header(values = ) (canon 11-28 CG-3)
.ard_spec_col_header_values <- function(x) {
  items <- .ard_spec_split(x)
  ok <- c("page", "table")
  bad <- function(v) .ard_stop(sprintf(paste0(
    "`tables$col_header_values`: %s is not a population.  Write `page` (each ",
    "page's own, e.g. the\n  subjects with that lab test), `table` (the ",
    "population), or several:\n  `n = page | N = table`."), sQuote(v)))
  named <- grepl("=", items, fixed = TRUE)
  if (!any(named)) {
    if (length(items) != 1L || !items %in% ok) bad(x)
    return(items)
  }
  if (!all(named)) bad(x)
  kv <- regmatches(items, regexec("^\\s*([A-Za-z][A-Za-z0-9_.]*)\\s*=\\s*(\\S+)\\s*$",
                                  items))
  out <- list()
  for (i in seq_along(kv)) {
    m <- kv[[i]]
    if (length(m) != 3L || !m[3L] %in% ok) bad(items[i])
    out[[m[2L]]] <- m[3L]
  }
  out
}

.ard_spec_variables <- function(sp) {
  v <- sp$variables
  if (any(!is.na(v$order))) v <- v[order(v$order, na.last = TRUE), , drop = FALSE]
  v
}

# The code list's rows of each variable, in their order: numbered first,
# then the rest as written.
.ard_spec_codelists <- function(sp) {
  cl <- sp$codelists
  if (is.null(cl) || !nrow(cl)) return(list())
  cl <- cl[!is.na(cl$variable) & !is.na(cl$value), , drop = FALSE]
  o <- suppressWarnings(as.numeric(cl$order))
  cl <- cl[order(is.na(o), o, seq_len(nrow(cl))), , drop = FALSE]
  split(cl, factor(cl$variable, levels = unique(cl$variable)))
}

# plan_labels(): a variable's heading (variables$label) -- what the ARD
# does not have.  Its values' text comes from the code lists too, in
# .ard_spec_value_labels(): the ARD holds the codes.
.ard_spec_labels <- function(sp) {
  v <- .ard_spec_variables(sp)
  v <- v[!is.na(v$label), , drop = FALSE]
  if (!nrow(v)) return(NULL)
  stats::setNames(v$label, v$variable)
}

# The code list of `variable` (an earlier form: the variables' headings,
# its values the variables' names) as the variables' labels -- a variable's
# own label in the variables sheet wins -- and out of the code lists.
.codelist_variable_rows <- function(sp) {
  cl <- sp$codelists
  if (is.null(cl) || !nrow(cl)) return(sp)
  k <- !is.na(cl$variable) & cl$variable == "variable"
  if (!any(k)) return(sp)
  v <- sp$variables
  for (i in which(k & !is.na(cl$label))) {
    o <- cl$output_id[i]
    hit <- which(v$variable %in% cl$value[i] &
                   (if (is.null(v$output_id)) TRUE else v$output_id %in% o))
    if (!length(hit)) {
      v[nrow(v) + 1L, ] <- NA
      hit <- nrow(v)
      if (!is.null(v$output_id)) v$output_id[hit] <- o
      v$variable[hit] <- cl$value[i]
    }
    if (is.na(v$label[hit[1L]])) v$label[hit[1L]] <- cl$label[i]
  }
  message("The code lists' rows of `variable` (variables' headings) are the ",
          "variables sheet's labels now: moved there.")
  sp$variables <- v
  sp$codelists <- cl[!k, , drop = FALSE]
  sp
}

# plan_levels(.drop_empty = ): the variables whose values no record has
# are not shown (variables$empty_levels = hide).
.ard_spec_drop_empty <- function(sp) {
  v <- sp$variables
  if (is.null(v$empty_levels)) return(NULL)
  hide <- !is.na(v$empty_levels) & tolower(trimws(v$empty_levels)) == "hide"
  out <- unique(v$variable[hide])
  if (length(out)) out
}

# plan_nest(): the variables whose rows go under one level of another
# (variables$under = "RACE: Asian"), as c(RACE = "Asian") by the nested one
.ard_spec_nest <- function(sp) {
  v <- sp$variables
  if (is.null(v$under)) return(list())
  k <- !is.na(v$under) & nzchar(trimws(v$under))
  out <- lapply(v$under[k], function(u) {
    stats::setNames(trimws(sub("^[^:]*:", "", u)), trimws(sub(":.*$", "", u)))
  })
  stats::setNames(out, v$variable[k])
}

# The key columns the plan itself makes, not the data: a stack's pair
# (`tables$stack`: `subgroup` and `subgroup_level`) and the groups of
# statistics (`.stat_group`).  The ARD program cannot put a code list on
# them (they are not in the data), so the plan does: their values' order
# (plan_levels) and text (plan_labels).
.ard_spec_plan_cols <- function(sp) {
  t <- sp$tables
  stk <- if (!is.null(t) && nrow(t) && "stack" %in% names(t)) t$stack[1L] else NA
  nm <- if (!is.na(stk) && nzchar(trimws(stk))) names(.ard_spec_stat_groups(stk, "stack", "layer"))
  c(nm, if (length(nm)) paste0(nm, "_level"), ".stat_group")
}

# plan_levels(): a variable's own `levels` (variables sheet), else the code
# list's order of its values -- as the ARD has them: the codes (the ARD
# program makes the listed columns factors of them; the labels are
# plan_labels()').  A column the plan makes takes its order from the plan
# (the stack's layers), and its code list only its labels (plan_labels()): a
# list that names some of its values does not drop the others.
.ard_spec_levels <- function(sp) {
  v <- sp$variables[!is.na(sp$variables$levels), , drop = FALSE]
  out <- stats::setNames(lapply(v$levels, function(x) .levels_named(.ard_spec_split(x))), v$variable)
  cls <- .ard_spec_codelists(sp)
  own <- .ard_spec_plan_cols(sp)
  for (cl in cls) {
    var <- cl$variable[1L]
    if (var %in% own) next
    if (is.null(out[[var]])) out[[var]] <- as.character(cl$value)
  }
  if (!length(out)) return(NULL)
  out
}

# A levels cell's entries: `F = Female` a value and its text (plan_levels()
# takes it so, rtfreporter 0.8.2.9075), any other entry the value as it is
.levels_named <- function(x) {
  k <- grepl(" = ", x, fixed = TRUE)
  if (!any(k)) return(x)
  out <- ifelse(k, sub("^.*? = ", "", x, perl = TRUE), x)
  names(out) <- ifelse(k, sub(" = .*$", "", x), "")
  out
}

# plan_levels(variable = ): the variables' order (the variables sheet's
# `order`), as the rows show them.  A variable nested under another's level
# (`under`) has its place from plan_nest(), and a column the plan makes is
# not a value of `variable`.
.ard_spec_variable_order <- function(sp) {
  v <- .ard_spec_variables(sp)
  k <- !is.na(v$order) & !v$variable %in% .ard_spec_plan_cols(sp)
  if (!is.null(v$under)) k <- k & (is.na(v$under) | !nzchar(trimws(v$under)))
  if (!any(k)) return(NULL)
  unique(v$variable[k])
}

# plan_labels() of the values: each code-listed variable the report's
# analyses group by or analyse, its code list's labels by code (`SEX =
# c(F = "Female", M = "Male")`, the list as its ARD program narrows it:
# .ard_spec_read_lists(); all the listed variables, whole, without the ARD
# definition `ard_spec`), and of a column the plan makes, its code list's
# labels by value (`subgroup = c(ALL = "All Subjects", SEX = "Sex")`).  A
# list with no labels gives no entry.  Without `derived` (a spec file's
# content), only a plan column's: the variables' lists are the study's.
.ard_spec_value_labels <- function(sp, ard_spec = NULL, derived = TRUE) {
  own <- .ard_spec_plan_cols(sp)
  out <- list()
  for (cl in .ard_spec_codelists(sp)) {
    var <- cl$variable[1L]
    if (!var %in% own || is.null(cl$label) || all(is.na(cl$label))) next
    k <- !is.na(cl$label)
    out[[var]] <- stats::setNames(cl$label[k], cl$value[k])
  }
  if (!isTRUE(derived)) return(out)
  lists <- .ard_spec_read_lists(sp, ard_spec)
  for (var in names(lists)) {
    cl <- lists[[var]]
    if (is.null(names(cl)) || !length(cl)) next
    out[[var]] <- stats::setNames(unname(cl), names(cl))
  }
  out
}

# Rewrite "{mean} ({sd})" + digits "1,2" into "{mean:.1f} ({sd:.2f})", so what
# the spec asked for is visible in the template itself.  `signif` wins over
# `digits`; a token that already carries an inline spec is left alone.
.ard_apply_digits <- function(tpl, digits, sgnf) {
  toks <- .ard_tokens(tpl)
  if (!length(toks)) return(tpl)
  num <- function(v) {
    if (length(v) != 1L || is.na(v) || !nzchar(as.character(v)))
      return(integer(0))
    suppressWarnings(as.integer(trimws(strsplit(as.character(v), ",")[[1]])))
  }
  dg <- num(digits); sg <- num(sgnf)
  if (!length(dg) && !length(sg)) return(tpl)
  out <- tpl
  for (i in seq_along(toks)) {
    p <- .ard_token_parts(toks[i])
    if (nzchar(p$spec)) next
    pick <- function(v) if (!length(v)) NA_integer_ else v[min(i, length(v))]
    s <- pick(sg)
    new <- if (!is.na(s)) paste0(".", s, "s") else {
      dd <- pick(dg)
      if (is.na(dd)) NA_character_ else paste0(".", dd, "f")
    }
    if (is.na(new)) next
    out <- sub(toks[i], paste0("{", p$name, ":", new, "}"), out, fixed = TRUE)
  }
  out
}

# One `cells` row as one element of a chain: its template with the digits
# written in, guarded by `when` when there is one.  The guard is parsed
# here, so a malformed one names its row.
.ard_spec_chain_el <- function(r, i, rule = NULL) {
  tpl <- .ard_apply_rules(.ard_apply_digits(r$template, r$digits, r$signif),
                          rule)
  if (is.na(r$when)) return(tpl)
  cond <- tryCatch(str2lang(r$when), error = function(e) {
    .ard_stop(sprintf("`cells` row %d: `when` is not valid R: %s\n  %s",
                      i, sQuote(r$when), conditionMessage(e)))
  })
  eval(call("~", cond, tpl), baseenv())
}

# The `cells` sheet as widen_ard()'s `cells` map.  Rows sharing variable /
# context / row are one chain, in sheet order; the map key is the variable,
# the context, both (a variable summarised two ways), or `default`.
.ard_spec_cells <- function(sp) {
  s <- sp$cells
  s <- s[!is.na(s$template), , drop = FALSE]    # the rest are rows formats
  # a row for a comparison column (tables$compare) is plan_compare()'s
  s <- s[!(s$variable %in% .ard_spec_compare_names(sp)), , drop = FALSE]
  if (!nrow(s)) return(NULL)
  rules <- .ard_spec_digit_rules(sp)
  ord <- .ard_spec_variables(sp)$variable
  key <- ifelse(!is.na(s$variable) & !is.na(s$context),
                paste(s$variable, s$context, sep = "\r"),
                ifelse(!is.na(s$variable), s$variable,
                       ifelse(!is.na(s$context), s$context, "default")))
  first <- .ard_first_seen(key)
  rank <- match(sub("\r.*$", "", first), ord)
  first <- first[order(is.na(rank), rank)]
  # a key's rows as a recipe, the decimals of `var` (NA: the table's rule)
  # written into the tokens that say none
  recipe <- function(idx, var) {
    rule <- .ard_spec_rule_for(rules, var)
    rows <- s$row[idx]
    rows[is.na(rows)] <- ""
    labs <- .ard_first_seen(rows)
    chains <- lapply(labs, function(lb) {
      els <- lapply(idx[rows == lb], function(i)
        .ard_spec_chain_el(s[i, , drop = FALSE], i, rule))
      if (all(vapply(els, is.character, NA))) unlist(els) else els
    })
    guarded <- any(vapply(chains, is.list, NA))
    if (identical(labs, "")) chains[[1L]]
    else if (guarded) do.call(rtfreporter::cell_rows, stats::setNames(chains, labs))
    else stats::setNames(chains, labs)
  }
  kinds <- c("continuous", "categorical")
  var_of <- function(k) {
    v <- s$variable[match(k, key)]
    if (is.na(v) || v %in% kinds) NA_character_ else v
  }
  out <- list()
  for (k in first) out[[k]] <- recipe(which(key == k), var_of(k))
  # a variable with decimals of its own and no rows of its own: the rows of
  # the kind (or the default) that print those statistics, its decimals in
  for (v in setdiff(names(rules$by), s$variable)) {
    stats_v <- names(rules$by[[v]])
    for (k in intersect(c(kinds, "default"), first)) {
      idx <- which(key == k)
      used <- unique(unlist(lapply(s$template[idx], .ard_template_stats)))
      if (!length(intersect(used, stats_v))) next
      out[[v]] <- recipe(idx, v)
      break
    }
  }
  out
}

# `tables$keep_where` / `keep_any` / `keep_parents`: plan_filter() from the
# sheet.  The condition is R over the record's statistics and keys, checked
# here for being R, so a typo is said at the sheet and not in the program.
.ard_spec_filter <- function(sp) {
  t <- sp$tables
  if (!nrow(t) || !"keep_where" %in% names(t) || is.na(t$keep_where[1L]) ||
      !nzchar(trimws(t$keep_where[1L]))) return(NULL)
  w <- trimws(t$keep_where[1L])
  ok <- tryCatch({ str2lang(w); TRUE }, error = function(e) conditionMessage(e))
  if (!isTRUE(ok)) {
    .ard_stop(sprintf("`tables$keep_where`: %s is not R: %s", sQuote(w), ok))
  }
  get1 <- function(k) if (k %in% names(t) && !is.na(t[[k]][1L]) &&
                          nzchar(trimws(t[[k]][1L]))) trimws(t[[k]][1L])
  any <- get1("keep_any")
  par <- get1("keep_parents")
  list(where = w,
       any = if (!is.null(any) && identical(toupper(any), "FALSE")) FALSE,
       parents = if (identical(par, "drop")) "drop")
}

# `tables$compare`: the comparison columns' names, `p | diff`
.ard_spec_compare_names <- function(sp) {
  t <- sp$tables
  if (!nrow(t) || !"compare" %in% names(t) || is.na(t$compare[1L]) ||
      !nzchar(trimws(t$compare[1L]))) return(character(0))
  .split_bar(t$compare[1L])
}

# plan_compare() from the sheets: each column's templates are the `cells`
# rows whose `variable` is its name -- one chain, or one a context (a
# Fisher test printed another way) with the rows of no context the default.
.ard_spec_compare <- function(sp) {
  nm <- .ard_spec_compare_names(sp)
  if (!length(nm)) return(NULL)
  s <- sp$cells
  s <- s[!is.na(s$template) & s$variable %in% nm, , drop = FALSE]
  rule <- .ard_spec_rule_for(.ard_spec_digit_rules(sp), NA_character_)
  one <- function(idx) {
    els <- lapply(idx, function(i) .ard_spec_chain_el(s[i, , drop = FALSE], i, rule))
    if (all(vapply(els, is.character, NA))) unlist(els) else els
  }
  # rows with a `row` are lines (cell_rows()), each beside the body's line
  # of that label
  chain <- function(idx) {
    rw <- s$row[idx]
    if (all(is.na(rw))) return(one(idx))
    rw[is.na(rw)] <- ""
    labs <- .ard_first_seen(rw)
    do.call(rtfreporter::cell_rows, stats::setNames(
      lapply(labs, function(lb) one(idx[rw == lb])), labs))
  }
  cols <- lapply(nm, function(v) {
    idx <- which(s$variable == v)
    if (!length(idx)) {
      .ard_stop(sprintf(paste0(
        "`tables$compare` names %s, and no `cells` row has `variable` = %s:
",
        "  write its templates there (a p-value: `<0.001` when `p.value < 0.001`, else `{p.value:.3f}`)."),
        sQuote(v), v))
    }
    ctx <- s$context[idx]
    if (all(is.na(ctx))) return(chain(idx))
    keys <- .ard_first_seen(ifelse(is.na(ctx), "default", ctx))
    stats::setNames(lapply(keys, function(k)
      chain(idx[ifelse(is.na(ctx), "default", ctx) == k])), keys)
  })
  names(cols) <- nm
  t <- sp$tables
  by <- if ("compare_by" %in% names(t) && !is.na(t$compare_by[1L]) &&
              nzchar(trimws(t$compare_by[1L]))) trimws(t$compare_by[1L])
  pos <- if ("compare_position" %in% names(t) && !is.na(t$compare_position[1L]) &&
               identical(trimws(t$compare_position[1L]), "first")) "first"
  list(cols = cols, by = by, position = pos)
}

# The statistics a template names: "{mean} ({sd:.2f})" -> mean, sd
.ard_template_stats <- function(tpl) {
  vapply(.ard_tokens(tpl), function(t) .ard_token_parts(t)$name, "",
         USE.NAMES = FALSE)
}

# The `digits` sheet as rules: `all` (statistic -> decimals, or "3s" for
# three significant digits) and `by` (variable -> its own); NULL when there
# is none, or when the table prints the ARD's own text (tables$value =
# stat_fmt), which has no decimals to set.
.ard_spec_digit_rules <- function(sp) {
  d <- sp$digits
  if (is.null(d) || !nrow(d)) return(NULL)
  if (identical(.ard_spec_table_args(sp)[["value"]], "stat_fmt")) return(NULL)
  dg <- tolower(trimws(as.character(d$digits)))
  num <- grepl("^[0-9]+$", dg)
  dg[num] <- as.character(as.integer(dg[num]))
  st <- trimws(d$statistic)
  all <- is.na(d$variable)
  by <- lapply(split(seq_len(nrow(d))[!all], d$variable[!all]), function(i)
    stats::setNames(dg[i], st[i]))
  list(all = stats::setNames(dg[all], st[all]), by = by)
}

.ard_spec_rule_for <- function(rules, var) {
  if (is.null(rules)) return(NULL)
  r <- rules$all
  if (!is.na(var) && !is.null(rules$by[[var]])) {
    own <- rules$by[[var]]
    r[names(own)] <- own
  }
  r
}

.ard_spec_check_digits <- function(d) {
  .pb_stop_first(.ard_spec_digit_problems(d))
}

.ard_spec_digit_problems <- function(d) {
  if (is.null(d) || !nrow(d)) return(.pb_none())
  blank <- which(is.na(d$statistic) | !nzchar(trimws(d$statistic)))
  out <- .pb(rep("Every `digits` row needs a `statistic` (mean, sd, p ...).",
                 length(blank)), blank, rep("statistic", length(blank)))
  dg <- trimws(as.character(d$digits))
  n <- suppressWarnings(as.numeric(dg))
  sig <- grepl("^[1-9][0-9]*[sS]$", dg)
  bad <- which(!sig & (is.na(n) | n < 0 | n != round(n)))
  rbind(out, .pb(sprintf(paste0(
    "`digits$digits` is a whole number of decimals (0, 1, 2 ...) or ",
    "significant digits (\"3s\"); got %s for %s."),
    sQuote(d$digits[bad]), sQuote(d$statistic[bad])),
    bad, rep("digits", length(bad))))
}

# a statistic that is a proportion prints as a percent ("{p:.1f%}")
.ard_pct_stats <- c("p", "p_cum", "p_miss", "p_nonmiss")

# The tokens a template leaves without a format, given their statistic's
# decimals: "{mean} ({sd})" + c(mean = 1, sd = 2) -> "{mean:.1f} ({sd:.2f})",
# and c(mean = "3s") -> "{mean:.3s}" (three significant digits)
.ard_apply_rules <- function(tpl, rule) {
  if (!length(rule)) return(tpl)
  out <- tpl
  for (tok in .ard_tokens(tpl)) {
    p <- .ard_token_parts(tok)
    if (nzchar(p$spec) || is.na(rule[p$name])) next
    r <- as.character(rule[[p$name]])
    spec <- paste0(".", r, if (!grepl("s$", r)) "f",
                   if (p$name %in% .ard_pct_stats) "%")
    out <- sub(tok, paste0("{", p$name, ":", spec, "}"), out, fixed = TRUE)
  }
  out
}

# Workbook sheets -> the three frames.  Reserved sheets are reported, `_`
# sheets and empty ones ignored, `about` checked for the version; anything
# else is a sheet nobody reads, and says so.
.ard_spec_from_sheets <- function(sheets, where) {
  nm <- names(sheets)
  low <- tolower(nm)
  if (!any(low %in% c("study", names(.ard_spec_schema())))) {
    one <- sheets[[1L]]
    if (length(sheets) >= 1L && "template" %in% names(one)) {
      .ard_spec_old_layout(one)
    }
    .ard_stop(paste0(sQuote(where), " has none of the sheets `tables`, ",
                     "`variables`, `cells`."))
  }
  if ("about" %in% low) {
    a <- sheets[[which(low == "about")[1L]]]
    if (all(c("key", "value") %in% names(a))) {
      ver <- suppressWarnings(as.integer(a$value[a$key == "spec_version"]))
      if (length(ver) && !is.na(ver[1L]) && ver[1L] > .ard_spec_version) {
        .ard_stop(sprintf(paste0(
          "%s is spec_version %d; this tflspec reads up to %d.  ",
          "Update the package."), sQuote(where), ver[1L], .ard_spec_version))
      }
    }
  }
  empty <- vapply(sheets, function(d) !nrow(d), NA) & low != "study"
  # the sheets of another spec sharing the workbook (tfl_write_specs())
  theirs <- low %in% unlist(.spec_kind_sheets()[c("ard", "listing")])
  skip <- startsWith(nm, "_") | low == "about" | empty | theirs
  res <- low %in% .ard_spec_reserved & !skip
  if (any(res)) {
    message(sprintf(paste0(
      "tfl_read_table_spec(): %s %s reserved for a later version and not read yet."),
      paste(sQuote(nm[res]), collapse = ", "),
      if (sum(res) == 1L) "is" else "are"))
  }
  other <- !skip & !res & !low %in% c("study", names(.ard_spec_schema()))
  if (any(other)) {
    .ard_stop(paste0(
      sQuote(where), " has ",
      if (sum(other) == 1L) "a sheet" else "sheets", " nobody reads: ",
      paste(sQuote(nm[other]), collapse = ", "), ".\n",
      "  Rename it to start with `_` to keep it as notes."))
  }
  get <- function(s) {
    i <- which(low == s)
    if (length(i)) sheets[[i[1L]]] else NULL
  }
  tfl_table_spec(stats::setNames(lapply(c("study", names(.ard_spec_schema())),
                                    get),
                             c("study", names(.ard_spec_schema()))))
}

# A definition is ONE file holding several sheets, which is what a workbook
# is; a CSV holds one table, so it cannot be one.  Say so by extension
# rather than letting readxl fail on a file it cannot open.
.ard_spec_xlsx_path <- function(path, fn) {
  if (!is.character(path) || length(path) != 1L ||
      !grepl("[.]xlsx$", path, ignore.case = TRUE)) {
    .ard_stop(paste0(
      "`", fn, "()` takes an .xlsx workbook: a definition is one file ",
      "with the sheets\n  `tables`, `variables` and `cells`, which a CSV ",
      "(one table per file) cannot hold."))
  }
  invisible(path)
}

#' Read an ARD table definition from a workbook
#'
#' @param path An `.xlsx` workbook (needs \pkg{readxl}) with the sheets
#'   of [tfl_table_spec()] (`study`, `tables`, `variables`, `cells`, `layout`,
#'   `columns`, `style`, `col_header`).  Any of them may be absent.  A definition is one file with several sheets,
#'   so it is an Excel workbook and nothing else.
#' @param output_id The report to narrow the workbook to.  Rows with a blank
#'   `output_id` are the study's defaults and stay; a row naming this
#'   report replaces the default with the same key.  `NULL` (default)
#'   reads the whole workbook; what needs one report --- [rtfreporter::table_plan()],
#'   [tfl_report()] --- then takes a workbook of one report as it is and
#'   asks which of several.
#'
#' @return An [tfl_table_spec()].
#'
#' @section The table engine:
#' The ARD functions and the plan are rtfreporter's:
#' `help("ard-tables", package = "rtfreporter")`.
#'
#' @seealso [tfl_table_spec()], [tfl_write_table_spec()]
#' @export
tfl_read_table_spec <- function(path, output_id = NULL) {
  if (!is.character(path) || !length(path)) {
    .ard_stop("`path` must name one or more .xlsx workbooks.")
  }
  for (f in path) .ard_spec_xlsx_path(f, "tfl_read_table_spec")
  sheets <- list()
  from <- character()
  for (f in path) {
    if (!file.exists(f)) .stop_no_file(f, "tfl_read_table_spec")
    nms <- readxl::excel_sheets(f)
    for (sh in nms) {
      low <- tolower(sh)
      # notes and the version stamp may repeat; a sheet that says something
      # may be said once
      if (startsWith(sh, "_") || low == "about") {
        if (!low %in% tolower(names(sheets))) {
          sheets[[sh]] <- .xlsx_lf(as.data.frame(readxl::read_excel(
            f, sheet = sh, col_types = "text"), stringsAsFactors = FALSE))
        }
        next
      }
      d <- .xlsx_lf(as.data.frame(readxl::read_excel(f, sheet = sh,
                                                     col_types = "text"),
                                  stringsAsFactors = FALSE))
      hit <- match(low, tolower(names(sheets)))
      if (!is.na(hit)) {
        old <- names(sheets)[hit]
        # an empty sheet says nothing, and `study` is facts: one workbook's
        # keys and another's are the study's (a key said twice still errs)
        if (!nrow(d)) next
        if (!nrow(sheets[[old]])) {
          sheets[[old]] <- d
          from[[old]] <- basename(f)
          next
        }
        if (identical(low, "study")) {
          keep <- intersect(names(sheets[[old]]), names(d))
          sheets[[old]] <- rbind(sheets[[old]][keep], d[keep])
          next
        }
        .ard_stop(sprintf(paste0(
          "The sheet %s has rows in both %s and %s.\n  One workbook says ",
          "each thing: keep its rows in one of them."), sQuote(sh),
          sQuote(from[[old]]), sQuote(basename(f))))
      }
      sheets[[sh]] <- d
      from[[sh]] <- basename(f)
    }
  }
  sp <- .ard_spec_from_sheets(sheets, paste(basename(path), collapse = " + "))
  # the whole study, unless one report is asked for: a workbook is edited,
  # combined and compared whole, and whatever needs ONE report
  # (table_plan(), tfl_report(), tfl_report_path()) narrows it and says so
  if (is.null(output_id)) sp else .ard_spec_scope(sp, output_id)
}

#' Write a table or report definition to a workbook
#'
#' Each writer writes the sheets its kind of spec needs and no more:
#' `tfl_write_table_spec()` the table sheets (`tables`, `variables`,
#' `cells`, `layout`, `columns`, `style`, `col_header`),
#' `tfl_write_report_spec()` the report sheets (`report`, `page`, `header`,
#' `footer`, `titles`, `footnotes`, `tokens`), each with the `study` sheet (showing the
#' keys that kind reads: `rounding`; `output_path`, `program_dir`) and an
#' `about` sheet stating `spec_version`.  Its own sheets are written even
#' when empty, so their columns are there to fill in; a sheet of the other
#' half is written only when the spec has rows in it, so nothing is dropped.
#' What each column means is a comment on its header cell
#' ([tfl_spec_columns()]).  Both halves in one workbook:
#' [tfl_write_specs()].
#'
#' @param spec An [tfl_table_spec()] (or what it accepts).
#' @param path Destination `.xlsx`.
#'
#' @return `path`, invisibly.
#'
#' @section The table engine:
#' The ARD functions and the plan are rtfreporter's:
#' `help("ard-tables", package = "rtfreporter")`.
#'
#' @seealso [tfl_table_spec()], [tfl_read_table_spec()]
#' @export
tfl_write_table_spec <- function(spec, path) {
  .ard_spec_xlsx_path(path, "tfl_write_table_spec")
  sp <- tfl_table_spec(spec)
  # the study sheet always shows its keys, blank or not, so the one place
  # the study's rounding is decided is visible in every workbook
  sheets <- c(list(study = .spec_study_sheet(sp$study, "table")),
              .spec_half_sheets(sp, "table"),
              list(about = .spec_about()))
  .write_spec_book(sheets, path)
}

#' Scaffold a definition workbook from an ARD
#'
#' Walks the ARD and writes the three [tfl_table_spec()] sheets: one `tables` row,
#' one `variables` row per analysis variable (its levels filled in for a
#' categorical one), and one `cells` row per row template --- a continuous
#' variable gets the templates its statistics can fill, a categorical one
#' `{n} ({p})`.  Edit the labels, templates and digits, and hand it back
#' through `spec =`.
#'
#' @param ard A cards/cardx ARD.
#' @param path Optional destination; when given the spec is also written there
#'   with [tfl_write_table_spec()].
#' @param cols The column keys for the `tables` row, if known.
#' @param output_id The report the rows belong to; `NULL` writes them as
#'   defaults.
#'
#' @return An [tfl_table_spec()], invisibly when `path` is given.
#'
#' @section The table engine:
#' The ARD functions and the plan are rtfreporter's:
#' `help("ard-tables", package = "rtfreporter")`.
#'
#' @seealso [tfl_table_spec()], `plan_template(form = "spread")`
#' @export
tfl_table_spec_template <- function(ard, path = NULL, cols = NULL,
                              output_id = NULL) {
  d <- rtfreporter::normalize_ard(ard, drop_key_variables = FALSE)
  if (".key_own" %in% names(d)) d <- d[!(d$.key_own %in% TRUE), , drop = FALSE]
  vars <- .ard_first_seen(d$variable)
  id <- if (is.null(output_id)) NA_character_ else output_id
  vrows <- list(); crows <- list()
  cell <- function(v, ctx, row, tpl) data.frame(
    output_id = id, variable = v, context = ctx, row = row,
    when = NA_character_, template = tpl, digits = NA_character_,
    signif = NA_character_, stringsAsFactors = FALSE)
  for (i in seq_along(vars)) {
    v <- vars[i]
    s <- d[d$variable == v, , drop = FALSE]
    ctx <- s$context[1L]
    lv <- NA_character_
    if (identical(ctx, "continuous") || identical(ctx, "summary")) {
      have <- .ard_first_seen(s$stat_name)
      cand <- list(c("n", "{N}"), c("Mean (SD)", "{mean} ({sd})"),
                   c("Median", "{median}"), c("Min, Max", "{min}, {max}"))
      for (cc in cand) {
        need <- gsub("[{}]", "", .ard_tokens(cc[2]))
        if (all(need %in% have)) {
          crows[[length(crows) + 1L]] <- cell(v, NA_character_, cc[1], cc[2])
        }
      }
    } else {
      l <- .ard_first_seen(stats::na.omit(s$variable_level))
      if (length(l)) lv <- paste(l, collapse = " | ")
      crows[[length(crows) + 1L]] <- cell(v, NA_character_, NA_character_,
                                          "{n} ({p})")
    }
    vrows[[i]] <- data.frame(output_id = id, variable = v, label = v,
                             order = i, levels = lv,
                             stringsAsFactors = FALSE)
  }
  tables <- data.frame(output_id = id,
                       cols = if (length(cols)) paste(cols, collapse = " | ")
                              else NA_character_,
                       stringsAsFactors = FALSE)
  sp <- tfl_table_spec(tables,
                 if (length(vrows)) do.call(rbind, vrows) else NULL,
                 if (length(crows)) do.call(rbind, crows) else NULL)
  if (is.null(path)) return(sp)
  tfl_write_table_spec(sp, path)
  invisible(sp)
}



# ============================================================================
#  the report half: from the table's pages to an RTF document
# ============================================================================
#
#  The same workbook rules, one level up.  `report` and `page` have one row
#  per report (blank output_id = the study's default); `header`, `footer`,
#  `titles` and `footnotes` have one row per LINE, and the line number is
#  the key -- so the study's page header is written once, on lines 1-2 of
#  the defaults, a report's titles follow on its own lines 3.., and a
#  run-information footer on line 99 closes every report's footnotes.

# One band of rows (header, footer, titles, footnotes) as the rows its
# constructor takes: c(l = , c = , r = ), in line order.  A line with no
# text is a blank line, which is how a title block gets its spacing.  A
# line that says `(none)` is no line at all: a report's row of that kind
# takes the study's line of the same number out instead of replacing it
# (the run line 99 a report does without).
.ard_spec_omit <- "(none)"

# ---- the tokens sheet --------------------------------------------------------
# Tokens of one's own -- {STUDY}, {CUTOFF} -- for a report's header, footer,
# titles and footnotes: rtfreporter::rtf_document(tokens = ).  One row a
# token (output_id, name, value); a blank output_id is the study's default,
# a report's row of the same name replaces it, and "(none)" takes it out.
# The names follow rtfreporter's rule: upper case, a letter then letters,
# digits or _, never one of rtfreporter's own tokens.
.ard_spec_own_rx <- "^[A-Z][A-Z0-9_]*$"
# (rtfreporter's own tokens, as the installed rtfreporter lists them: rtf_text_tokens(),
# its own ones, not a session's `own` ones; no list of ours)
.rtf_own_tokens <- function() {
  d <- rtfreporter::rtf_text_tokens()
  gsub("[{}]", "", d$token[d$kind != "own"])
}

.ard_spec_check_tokens <- function(d) {
  .pb_stop_first(.ard_spec_token_problems(d))
}

.ard_spec_token_problems <- function(d) {
  if (is.null(d) || !nrow(d)) return(.pb_none())
  nm <- trimws(d$name)
  blank <- which(is.na(nm) | !nzchar(nm))
  out <- .pb(rep("Every `tokens` row needs a `name` (STUDY, DATA_CUTOFF ...).",
                 length(blank)), blank, rep("name", length(blank)))
  bad <- setdiff(which(!grepl(.ard_spec_own_rx, nm)), blank)
  out <- rbind(out, .pb(sprintf(paste0(
    "`tokens$name` is upper case -- a letter, then letters, digits or _ ",
    "(STUDY, DATA_CUTOFF): not %s."), sQuote(nm[bad])), bad,
    rep("name", length(bad))))
  own <- which(nm %in% .rtf_own_tokens())
  rbind(out, .pb(sprintf(paste0(
    "`tokens`: {%s} is rtfreporter's own token; give yours ",
    "another name."), nm[own]), own, rep("name", length(own))))
}

# The report's own tokens, there for any report: its ID, its label as
# printed ("Table 14.1.1"), and what a TOC says of it (title, analysis set,
# section) -- the last three written by whoever keeps the report list
# (tflplanner) in the tokens sheet, "" when not.  A row of the sheet with
# the same name wins.  (STUDY_ID is the study's: .study_field_tokens().)
# ({OUTPUT_SECTION} is an ordinary token: its value is given, `tokens:` or
# `tokens =`)
.ard_spec_output_tokens <- c("OUTPUT_ID", "OUTPUT_LABEL", "OUTPUT_TITLE",
                             "OUTPUT_POPULATION")
# the kinds' words in OUTPUT_LABEL; the tokens sheet's rows of these names
# (a study's or the company's: Table -> a Japanese word) say others
.ard_spec_kind_words <- c(table = "Table", listing = "Listing", figure = "Figure")

# "Table 14.1.1" from T-14-1-1: the kind (the ID's first letter T / L / F,
# else the report's type) and the number (from the ID's first digit, its
# separators made dots: 14-1-1 -> 14.1.1, 14-1-1S -> 14.1.1S).  An ID with
# no digit is its own label.
.ard_spec_output_label <- function(id, type = NA, words = .ard_spec_kind_words) {
  if (is.null(id) || is.na(id)) return("")
  at <- regexpr("[0-9]", id)
  if (at < 0L) return(id)
  num <- substring(id, at)
  num <- gsub("[^0-9A-Za-z]+", ".", num)
  num <- sub("\\.+$", "", num)
  first <- toupper(substr(id, 1L, 1L))
  kind <- switch(first, T = "table", L = "listing", F = "figure",
                 if (!is.na(type) && type %in% names(words)) type else NA)
  if (is.na(kind)) return(num)
  paste(words[[kind]], num)
}

# A report's tokens (the sheet already scoped to it), as rtf_document()
# takes them: a named list; NULL when there is none.  The report's own
# tokens (OUTPUT_ID ...) are given when its header, footer, titles or
# footnotes say one, so a report that says none is written as before.
# `study = FALSE` leaves out the study's tokens (its default rows), set
# once for every report by options(rtfreporter.tokens = ).
.ard_spec_tokens <- function(sp, r = list(), study = TRUE) {
  d <- sp$tokens
  out <- list()
  if (!is.null(d) && nrow(d)) {
    v <- ifelse(is.na(d$value), "", d$value)
    keep <- !trimws(v) %in% .ard_spec_omit
    out <- stats::setNames(as.list(v[keep]), trimws(d$name[keep]))
  }
  used <- .ard_spec_used_tokens(sp)
  want <- intersect(.ard_spec_output_tokens, used)
  if (length(want)) {
    id <- attr(sp, "output_id") %||% NA_character_
    words <- .ard_spec_kind_words
    for (k in names(words)) {
      w <- out[[paste0("OUTPUT_KIND_", toupper(k))]]
      if (!is.null(w) && nzchar(w)) words[[k]] <- w
    }
    own <- list(OUTPUT_ID = if (is.na(id)) "" else id,
                OUTPUT_LABEL = .ard_spec_output_label(id, r$type %||% NA, words))
    for (k in setdiff(want, names(out))) out[[k]] <- own[[k]] %||% ""
    # the report's own last, in their order (label, title, analysis set)
    mine <- intersect(.ard_spec_output_tokens, names(out))
    out <- out[c(setdiff(names(out), mine), mine)]
  }
  if (!study) {
    # unscoped (a file of defaults only): its rows are the study's
    st <- attr(sp, "tokens_study") %||%
      if (!is.null(d)) trimws(d$name[is.na(d$output_id)])
    out <- out[setdiff(names(out), st)]
  }
  if (!length(out)) return(NULL)
  out
}

# The {NAME} tokens a report's header, footer, titles and footnotes say
.ard_spec_used_tokens <- function(sp) {
  txt <- unlist(lapply(c("header", "footer", "titles", "footnotes"), function(sh) {
    d <- sp[[sh]]
    if (is.null(d) || !nrow(d)) return(character())
    unlist(d[intersect(c("left", "center", "right"), names(d))])
  }))
  txt <- txt[!is.na(txt)]
  m <- unlist(regmatches(txt, gregexpr("\\{[A-Z][A-Z0-9_]*\\}", txt)))
  unique(substr(m, 2L, nchar(m) - 1L))
}

# A line of a band that says nothing once its tokens are filled: every
# token it has is "" and the rest is blank or brackets ("<{OUTPUT_POPULATION}>"
# for a report the TOC gave no analysis set).  Such a line is left out.
.ard_spec_empty_line <- function(cells, tokens) {
  if (!length(tokens)) return(FALSE)
  txt <- paste(cells[!is.na(cells)], collapse = " ")
  m <- unlist(regmatches(txt, gregexpr("\\{[A-Z][A-Z0-9_]*\\}", txt)))
  if (!length(m)) return(FALSE)
  nm <- substr(m, 2L, nchar(m) - 1L)
  if (!all(nm %in% names(tokens))) return(FALSE)
  if (any(nzchar(trimws(unlist(tokens[nm]))))) return(FALSE)
  rest <- gsub("\\{[A-Z][A-Z0-9_]*\\}", "", txt)
  !nzchar(gsub("[][[:space:]<>():;,.|/-]", "", rest))
}

.ard_spec_band <- function(sp, sheet, tokens = NULL) {
  d <- sp[[sheet]]
  if (is.null(d) || !nrow(d)) return(NULL)
  d <- d[order(suppressWarnings(as.numeric(d$line))), , drop = FALSE]
  cells <- intersect(c("left", "center", "right"), names(d))
  gone <- Reduce(`|`, lapply(d[cells], function(v) trimws(v) %in% .ard_spec_omit),
                 rep(FALSE, nrow(d)))
  d <- d[!gone, , drop = FALSE]
  if (!nrow(d)) return(NULL)
  empty <- vapply(seq_len(nrow(d)), function(i)
    .ard_spec_empty_line(unlist(d[i, cells]), tokens), NA)
  d <- d[!empty, , drop = FALSE]
  if (!nrow(d)) return(NULL)
  lapply(seq_len(nrow(d)), function(i) {
    r <- .ard_spec_typed(d[i, , drop = FALSE], sheet)
    cells <- c(l = r[["left"]] %||% NA, c = r[["center"]] %||% NA,
               r = r[["right"]] %||% NA)
    cells <- cells[!is.na(cells)]
    # a blank line is centred, as an unnamed c("") is; a line's own height
    .page_line(cells, r[["row_height_twips"]], sheet)
  })
}

# `{output_id}` -- and the parts of its number (R/file_names.R) -- in a
# report's file or program name.
.ard_spec_fill_id <- function(x, id) .file_name_fill(x, id)

.ard_spec_report_row <- function(sp) {
  r <- if (nrow(sp$report)) .ard_spec_typed(sp$report[1L, ], "report") else list()
  id <- attr(sp, "output_id") %||% NA_character_
  r$file <- .ard_spec_fill_id(r$file %||% "{output_id}.rtf", id)
  # the program: said in the sheet, else left to rtfreporter -- the file
  # name of the program that runs, and the report's ID only when no file
  # name is found (program_fallback)
  # (exact names: `r$program` would match `program_fallback` partially)
  r[["program"]] <- .ard_spec_fill_id(r[["program"]], id)
  if (is.null(r[["program"]]) && !is.na(id)) r[["program_fallback"]] <- id
  r
}

#' Read a report definition: the table and everything around it
#'
#' @description
#' A **report definition** is the [tfl_table_spec()] sheets plus the ones that
#' say how a report's pages are dressed:
#'
#' | sheet | one row per | holds |
#' |---|---|---|
#' | `report` | report | `type`, `file`, `program`, `auto_section`, font sizes |
#' | `page` | report | paper, orientation, margins, the document's text defaults |
#' | `header` | line of the page header | `line`, `left`, `center`, `right` |
#' | `footer` | line of the page footer | the same |
#' | `titles` | line above the table | the same |
#' | `footnotes` | line below the table | the same |
#' | `tokens` | token of one's own | `name`, `value`: `{STUDY}` in any cell |
#'
#' plus `study` keys `output_path` (where the RTF files go) and
#' `program_dir` (where the programs are, for `{PROGRAM}`).
#'
#' The one `output_id` rule applies, and on the line sheets **the line is
#' the key**: the study's page header is written once, as default lines 1
#' and 2, a report's titles follow on its own lines 3, 4, ..., and a
#' run-information line 99 in the default footer
#' (`{PROGRAM}      Generated on: {DATETIME}`) closes every report's
#' footnotes.  A line with no text is a blank line; a report's line that
#' says `(none)` (in any of its cells) takes the default line of that
#' number out instead -- the run line a report does without.  The page tokens
#' (`{PAGE}`, `{TOTAL_PAGES}`, ...) and the run tokens ([rtfreporter::generate_rtfreport()])
#' work in every cell.
#'
#' The `tokens` sheet names tokens of one's own: `name` `STUDY`, `value`
#' `ABC-123`, and a header, footer, title or footnote says `{STUDY}`
#' ([rtfreporter::rtf_document()]'s `tokens`).  A blank `output_id` is the
#' study's default; a report's row of the same name replaces it, and one
#' that says `(none)` takes it out.  A name is upper case -- a letter, then
#' letters, digits or `_` -- and not one of rtfreporter's own tokens.
#'
#' The sheets may be in **one workbook or several** --- a `report.xlsx` a
#' lead keeps (the list of outputs, titles, footnotes) and a `tables.xlsx`
#' the programmers keep: give `path` as a vector and the sheets are read
#' together.  A sheet found in two of them is an error.
#'
#' @param path One or more `.xlsx` workbooks.
#' @param output_id The report to narrow the definition to.
#'
#' @return A [tfl_table_spec()] carrying the report sheets as well; it serves
#'   `tfl_table_plan()` and [tfl_report()] alike.
#'
#' @section `report`:
#' `type` (`table`, `listing`, `figure`; default `table`), `file` (default
#' `{output_id}.rtf`), `program` (joined to `study$program_dir` for
#' `{PROGRAM}`; blank: the file name of the program that runs, and
#' `{output_id}` only when none is found -- rtfreporter's
#' `program_fallback`), `auto_section`, `section_align`,
#' `auto_title`, `title_align` (as [rtfreporter::rtf_tables()] takes them),
#' `page_break`, `space_before`, `first_rows`, `cont_title` (on the page of the
#' content before it: [rtfreporter::rtf_tables()]; a figure the first two), and
#' `table_font_size_half_points`, `title_font_size_half_points`,
#' `footnote_font_size_half_points`,
#' and `page_header` / `page_footer` (`FALSE` drops that running band for
#' the report, the study's default lines included), `watermark` (a word
#' drawn behind every page, `rtf_document(watermark = )`: `DRAFT`), and
#' `figure_width_in` / `figure_height_in` (a figure report's figure size in
#' inches, [rtfreporter::rtf_figures()]).
#'
#' @section `page`:
#' `paper_size`, `orientation`, `width_in`, `height_in`, `margin_top_in`,
#' `margin_bottom_in`, `margin_left_in`, `margin_right_in`,
#' `header_dist_in`, `footer_dist_in` (the page, as [rtfreporter::rtf_document()] takes
#' it), `font` (the document's font: `rtf_document(font_table = )`), and
#' `font_size_half_points`, `title_format`, `footnote_format`,
#' `title_width`, `footnote_width`, `markup` ([rtfreporter::rtf_style()]'s shared level).
#' The study's row (blank `output_id`) of `font` and `font_size_half_points`
#' is the company's: [tfl_report_setup_code()] writes it once as
#' `options(rtfreporter.font = , rtfreporter.font_size_half_points = )`.
#'
#' @section The table engine:
#' The ARD functions and the plan are rtfreporter's:
#' `help("ard-tables", package = "rtfreporter")`.
#'
#' @seealso [tfl_report()], [tfl_report_path()], [tfl_read_table_spec()]
#' @export
tfl_read_report_spec <- function(path, output_id = NULL) {
  tfl_read_table_spec(path, output_id)
}

#' Build a report's RTF document from its definition
#'
#' `tfl_report()` is the document half of a report definition: the page,
#' the running header and footer, the titles and footnotes, and the
#' table's pages --- an [rtfreporter::table_plan()] or anything [rtfreporter::rtf_tables()] takes ---
#' in one [rtfreporter::rtf_document()] ready for [rtfreporter::generate_rtfreport()].  The document
#' carries its program, so `{PROGRAM}` needs nothing more, and its file
#' ([tfl_report_path()]: `rtf_document(file = )`), so `generate_rtfreport(doc)`
#' writes there; a path given to it wins.  A YAML report's file needs its
#' `study`.
#'
#' ```r
#' spec <- tfl_read_report_spec(c("report.xlsx", "tables.xlsx"), output_id = id)
#' plan <- ard |> normalize_ard() |> tfl_table_plan(spec)
#' generate_rtfreport(tfl_report(spec, content = plan))   # to tfl_report_path(spec)
#' ```
#'
#' @param spec A report definition ([tfl_read_report_spec()]) narrowed to one
#'   report, or the path(s) to read it from; or a report of the YAML spec
#'   ([tfl_output()], resolved: [tfl_resolve_output()]), its `page:` the
#'   calls -- `rtf_page`, `rtf_style` (an old `rtf_default_format`: its shared level), `rtf_document`,
#'   `rtf_tables` / `rtf_figures`, `rtf_titles`, `rtf_footnotes`, each its
#'   arguments, and the lines of `header`, `footer`, `titles` and `footnotes`
#'   (the report's `tokens` are its top-level `tokens:`, not part of `page:`).
#' @param output_id The report, when `spec` is a path or still defines
#'   several.
#' @param content The report's content: an [rtfreporter::table_plan()] or `rtftable`
#'   pages for a table or listing, figures for a `type = figure` report.  A
#'   YAML report that places several objects (`page: layout:`): its objects
#'   by name ([tfl_content_run()]), each the layout places checked before
#'   anything is rendered (class `tfl_page_layout`).
#' @param study For a YAML report: the study ([tfl_read_study_spec()]), for
#'   its program (the TOC's `program`, else `settings: program`, in
#'   `settings: program_dir`).  A report's titles and footnotes print where
#'   they are written: `page: titles` above the table, `page: footnotes`
#'   below it, `page: header` / `page: footer` in the running header and
#'   footer (canon 11-12: no setting moves them).
#'
#' @param tokens A named list of text, `list(OUTPUT_SECTION = "Demographics")`:
#'   tokens of a YAML report's own layer, the same layer as its top-level
#'   `tokens:` (the two together are the report's tokens, over study.yml's
#'   and options.yml's).  A name in both the report's `tokens:` and `tokens =`
#'   stops, naming the token and the report.  For a YAML report
#'   ([tfl_output()]) only.
#'
#' @return An [rtfreporter::rtf_document()].
#'
#' @section The table engine:
#' The ARD functions and the plan are rtfreporter's:
#' `help("ard-tables", package = "rtfreporter")`.
#'
#' @seealso [tfl_read_report_spec()], [tfl_report_path()]
#' @export
tfl_report <- function(spec, output_id = NULL, content, study = NULL, tokens = NULL) {
  if (!is.null(output_id) && !(is.character(output_id) &&
                               length(output_id) == 1L)) {
    .ard_stop(paste0(
      "tfl_report(): `output_id` must be a single string; got ",
      .what(output_id), ".\n  The arguments are tfl_report(spec, output_id, ",
      "content): name the content -- tfl_report(spec, content = plan)."))
  }
  if (missing(content)) {
    .ard_stop("tfl_report(): give the report's `content` (a plan, pages or figures).")
  }
  # the rtfreporter calls the definition stands for (R/spec_code_report.R): run
  # here, written out by tfl_report_code() -- one list, so the two agree
  # (a report that places several objects, `page: layout:`: its content the
  # objects by name, tfl_content_run(); each placed one checked before
  # anything is rendered, R/page_objects.R)
  cname <- "content"
  spec <- .tokens_for_spec(spec, tokens, "tfl_report()")
  if (inherits(spec, "tfl_output") && !isTRUE(attr(spec, "resolved")) && !is.null(study)) {
    spec <- tfl_resolve_output(spec, study)
  }
  if (inherits(spec, "tfl_output") && .has_layout(spec)) {
    content <- .layout_objects_check(spec, content)
    cname <- stats::setNames(paste0(".object_", names(content)), names(content))
  }
  steps <- if (inherits(spec, "tfl_output")) {
    .page_report_steps(spec, study, cname)
  } else {
    .report_spec_steps(.ard_spec_scope(.as_spec(spec, "table", "tfl_report",
                                                output_id = output_id), output_id),
                       "content")
  }
  env <- new.env(parent = emptyenv())
  env$content <- content
  if (!is.null(names(cname))) for (nm in names(cname)) assign(cname[[nm]], content[[nm]], envir = env)
  for (st in steps) {
    env$doc <- .spec_eval(st, env)
  }
  env$doc
}

#' Where a report's RTF file goes
#'
#' `file.path(study$output_path, report$file)`, with `{output_id}` filled:
#' the path [rtfreporter::generate_rtfreport()] writes to.  For a report of
#' the YAML spec ([tfl_output()]): its own `file` (its TOC entry's), else
#' `study.yml`'s `settings: file`
#' (`"{output_id}.rtf"` when none says it), in `settings: output_path` as
#' it is written (a relative one from the working directory).
#'
#' The file is a pattern.  Beside `{output_id}`, the parts of the report's
#' number fill it: `{type}` (`t`, `f`, `l`), `{num}` (`15.1.5.1`), `{num:N}`
#' (its first N levels joined: `{num:2}` is `151`), `{part}` (`a`),
#' `{part_no}` (`1`); and `{shell_code}`, the id written at the top of the
#' report's shell (its TOC entry's `shell_code`, which `tflplanner::tfl_ai_prepare()`
#' reads: a cell of the shell's first rows in the form `t_dem_01` or
#' `151_t_dem_01`, or `study.yml`'s `ai: shell_code`, a regular
#' expression).  A part's entry is its number's.  `[ ... ]` is left out
#' when a field in it is empty: `[m{part_no}_]{shell_code}.rtf` is
#' `m1_151_t_dem_01.rtf` for part a, `151_t_dem_01.rtf` for a report with
#' no parts.
#'
#' @param spec A report definition ([tfl_read_report_spec()]) narrowed to one
#'   report, or the path(s) to read it from; or a report of the YAML spec
#'   ([tfl_output()]).
#' @param study For a YAML report: the study ([tfl_read_study_spec()]), for
#'   its settings and TOC.
#' @inheritParams tfl_report
#' @return A single path.
#'
#' @section The table engine:
#' The ARD functions and the plan are rtfreporter's:
#' `help("ard-tables", package = "rtfreporter")`.
#'
#' @seealso [tfl_report()]
#' @export
tfl_report_path <- function(spec, output_id = NULL, study = NULL) {
  if (inherits(spec, "tfl_output")) {
    if (!inherits(study, "tfl_study_spec")) {
      .ard_stop("tfl_report_path(): a YAML report needs its `study` (tfl_read_study_spec()).")
    }
    return(.output_rtf_path(spec, study))
  }
  .sheet_rtf_path(.ard_spec_scope(.as_spec(spec, "table", "tfl_report_path",
                                          output_id = output_id), output_id))
}

#' Whether a report's RTF file may be written over
#'
#' What [rtfreporter::generate_rtfreport()]'s `overwrite` is for a report of
#' the YAML spec: its page's `generate_rtfreport: {overwrite: }` (the
#' report's own, its pattern's or the study's defaults), `TRUE` when none
#' says it -- a report's program writes its file again each run.
#'
#' @param output A report of the YAML spec ([tfl_output()]).
#' @param study The study ([tfl_read_study_spec()]), for its layers.
#' @return `TRUE` or `FALSE`.
#' @examples
#' d <- system.file("extdata", "spec-yaml", package = "tflspec")
#' tfl_report_overwrite(tfl_read_outputs(d)[["T-14-1-1"]], tfl_read_study_spec(d))
#' @seealso [tfl_report_path()]
#' @export
tfl_report_overwrite <- function(output, study = NULL) {
  if (!inherits(output, "tfl_output")) .ard_stop("tfl_report_overwrite(): `output` is a tfl_output.")
  if (!isTRUE(attr(output, "resolved")) && inherits(study, "tfl_study_spec")) {
    output <- tfl_resolve_output(output, study)
  }
  v <- .page_args(output$page$generate_rtfreport)$overwrite
  if (is.null(v)) TRUE else isTRUE(v)
}

# The document's file, rtf_document(file = ): the report's path, unless it
# still has an `{output_id}` no report filled (a definition of no one report)
.rtf_file_said <- function(path) {
  if (is.null(path) || length(path) != 1L || is.na(path) || !nzchar(path) ||
      grepl("{output_id}", path, fixed = TRUE)) return(NULL)
  path
}

# A report's RTF path from the sheets (a definition narrowed to one
# report): its report row's file, in the study's output_path
.sheet_rtf_path <- function(sp) {
  r <- .ard_spec_report_row(sp)
  out <- .ard_spec_study_value(sp, "output_path")
  if (is.na(out)) r$file else file.path(out, r$file)
}

#' Write a plan as a table definition workbook
#'
#' @description
#' `tfl_as_table_spec()` turns an [rtfreporter::table_plan()] --- typically one a report
#' already has as code --- into a [tfl_table_spec()], the definition
#' [tfl_write_table_spec()] writes as an Excel workbook.  It is how an existing
#' report becomes the **template for a new study**: write the workbook,
#' edit its labels, levels and output ids, and read it back with
#' `tfl_table_plan(data, tfl_read_table_spec(path, output_id = ))`.
#'
#' Everything is read from what the plan **resolves to**, against its own
#' data: the roles, levels, labels and cell templates (digits written in),
#' the pages, groups, blank rows and stub, the column widths **by name**
#' (`.values` when every value column shares one), and the column header
#' --- with a literal that is a column's own key value turned back into
#' `{col}` / `{col1}`, a repeated per-column cell into `span = each`, and
#' one spanner per arm into `span = <key>`, so the header keeps up with a
#' study that has a different number of arms or time points.
#'
#' What a workbook cannot say is **listed, not dropped**: a `plan_after()`
#' step (except `set_decimal_split()`, which becomes
#' `columns$decimal_split` on the value columns), a guarded label, a
#' column-scoped `labels` entry, `plan_cell_style()`, a literal `n`.  The
#' result is then run back through `tfl_table_plan()` on the plan's data,
#' and whether it gives **the same pages** is reported.
#'
#' @param x An [rtfreporter::table_plan()], a **named list** of them (the names are the
#'   output ids; one workbook for the study), or anything [tfl_table_spec()]
#'   takes.
#' @param output_id The report the rows belong to.  `NULL` writes them as
#'   defaults (blank `output_id`).
#' @param compare `TRUE` (default) rebuilds the pages from the workbook and
#'   compares their RTF, byte by byte, with the plan's (the titles and
#'   footnotes aside: they are the report's).  The RTF is what a reader
#'   gets: two page objects that differ in how they hold the same output
#'   compare as the same.
#'
#' @return A [tfl_table_spec()], with attributes `"not_converted"` (what the
#'   workbook could not carry) and `"same_pages"` (`TRUE` / `FALSE`: the
#'   same RTF, or `NA` when not compared).
#'
#' @section Lifecycle:
#' **Spike.**  See [rtfreporter::table_plan()].
#'
#' @examples
#' if (requireNamespace("cards", quietly = TRUE) &&
#'     requireNamespace("rtfreporter", quietly = TRUE)) {
#'   ard <- cards::ard_stack(cards::ADSL, .by = TRT01A,
#'                           cards::ard_continuous(variables = AGE))
#'   p <- rtfreporter::table_plan(rtfreporter::normalize_ard(ard), cols = "TRT01A")
#'   spec <- tfl_as_table_spec(p, output_id = "T14-1-1")
#'   f <- tempfile(fileext = ".xlsx")
#'   tfl_write_table_spec(spec, f)
#'
#'   # a whole study at once
#'   tfl_as_table_spec(list(DM = p, AGE = p))
#' }
#' @seealso [tfl_table_spec()], [tfl_write_table_spec()], [rtfreporter::table_plan()]
#' @export
tfl_as_table_spec <- function(x, output_id = NULL, compare = TRUE) {
  if (inherits(x, "tfl_table_spec")) return(x)
  if (is.list(x) && !inherits(x, "table_plan") && length(x) &&
      all(vapply(x, inherits, NA, "table_plan"))) {
    ids <- names(x)
    if (is.null(ids) || any(!nzchar(ids)) || anyDuplicated(ids)) {
      .ard_stop(paste0("A list of plans needs unique names: they are the ",
                       "output ids of the workbook."))
    }
    parts <- lapply(ids, function(id) tfl_as_table_spec(x[[id]], id, compare))
    rnd <- unique(stats::na.omit(vapply(parts, function(s)
      .study_rounding(s) %||% NA_character_, "")))
    if (length(rnd) > 1L) {
      .ard_stop(paste0("The plans round differently (",
                       paste(rnd, collapse = " / "), "); a study has one ",
                       "rounding.  Make them agree first."))
    }
    sheets <- setdiff(names(.ard_spec_schema()), character())
    out <- lapply(sheets, function(s) do.call(rbind, lapply(parts, `[[`, s)))
    names(out) <- sheets
    out$study <- if (length(rnd)) c(rounding = rnd) else NULL
    sp <- tfl_table_spec(out)
    attr(sp, "not_converted") <- unlist(lapply(seq_along(parts), function(i)
      if (length(attr(parts[[i]], "not_converted")))
        paste0(ids[i], ": ", attr(parts[[i]], "not_converted"))))
    attr(sp, "same_pages") <- stats::setNames(
      vapply(parts, function(s) attr(s, "same_pages") %||% NA, NA), ids)
    return(sp)
  }
  if (!inherits(x, "table_plan")) return(tfl_table_spec(x))
  .plan_to_spec(x, output_id, compare)
}

# One kind of row's rules as the `style` sheet writes them: the sides drawn
# (`top | bottom`), or `none`.  Only a default rule on the four outer sides
# converts; a style, width, colour or inside rule stays in code (NULL).
.spec_border_sides <- function(b) {
  if (!inherits(b, "rtf_border")) return(NULL)
  plain <- rtfreporter::rtf_border(top = TRUE)$top
  if (!is.null(b$inside_h) || !is.null(b$inside_v)) return(NULL)
  sides <- c("top", "bottom", "left", "right")
  on <- sides[!vapply(b[sides], is.null, NA)]
  if (!all(vapply(b[on], identical, NA, plain))) return(NULL)
  if (length(on)) paste(on, collapse = " | ") else "none"
}

# ---------------------------------------------------------------------------
#  A plan written as code, back to a workbook
# ---------------------------------------------------------------------------
#
#  The inverse of tfl_table_plan(): every layer the workbook can say is
#  written to its sheet, read from what the plan RESOLVES to rather than
#  from how it was typed, so two plans that mean the same thing give the
#  same workbook.  What a sheet cannot say -- a function, a guarded label,
#  a positional list that no name reproduces -- is named, not dropped in
#  silence, and the workbook is run back through tfl_table_plan() against
#  the plan's own data to say whether it gives the same pages.  All of it
#  is read through plan_layers() and plan_apply(): nothing here
#  looks inside a plan.
.plan_to_spec <- function(p, output_id, compare) {
  id <- if (is.null(output_id)) NA_character_ else output_id
  lost <- character()
  miss <- function(...) lost <<- c(lost, sprintf(...))
  q <- function(x) if (grepl("^\\s|\\s$", x)) paste0("\"", x, "\"") else x
  qq <- function(v) vapply(v, function(x) if (is.na(x)) NA_character_ else q(x), "")
  bar <- function(x) paste(x, collapse = " | ")

  # everything is read from what the plan resolves to and from
  # plan_layers(): never from the plan's own fields
  a <- suppressMessages(rtfreporter::plan_apply(p, "args"))
  s <- a$widen
  L <- suppressMessages(rtfreporter::plan_layers(p))
  pages <- L$pages
  pnames <- L$columns$names
  spread <- L$columns$spread
  ly <- L$layers

  if ("stat" %in% names(L$roles)) {
    miss("table_plan(stat = ): naming your statistic columns stays in code")
  }

  # -- tables ---------------------------------------------------------------
  ref <- function(v, nm) {
    if (inherits(v, "formula")) {
      if (length(v) == 3L) return(NA_character_)
      v <- paste0("\"", eval(v[[2L]], environment(v)), "\"")
    } else v <- as.character(v)
    if (nzchar(nm) && !identical(nm, v)) paste(nm, "=", v) else v
  }
  refs <- function(x, what) {
    if (is.null(x)) return(NA_character_)
    nms <- names(x) %||% rep("", length(x))
    out <- vapply(seq_along(x), function(i) ref(x[[i]], nms[i]), "")
    if (anyNA(out)) {
      miss("%s: a guarded (condition ~ template) element stays in code", what)
      out <- out[!is.na(out)]
    }
    if (length(out)) bar(out) else NA_character_
  }
  lab <- if (!"label" %in% names(s)) NA_character_
    else if (is.null(s$label)) "NULL"
    else if (length(s$label) == 1L && !is.list(s$label) && is.na(s$label)) "NA"
    else if (identical(unname(s$label), ".label") && is.null(names(s$label)))
      NA_character_
    else refs(s$label, "label")
  srt <- s$sort
  tables <- data.frame(
    output_id = id,
    cols = bar(unlist(s$cols)),
    rows = refs(s$rows, "rows"),
    label = lab,
    stats = s$stats %||% NA_character_,
    value = s$value %||% NA_character_,
    sep = if (is.null(s$sep) || identical(s$sep, "____")) NA_character_
          else s$sep,
    sort = if (is.null(srt)) NA_character_
           else if (is.logical(srt)) as.character(srt) else bar(srt),
    sort_stat = s$sort_stat %||% NA_character_,
    na = if (is.null(s$na) || is.na(s$na)) NA_character_ else q(s$na),
    show_keys = if (length(s$show_keys)) bar(s$show_keys) else NA_character_,
    stringsAsFactors = FALSE)

  # -- variables --------------------------------------------------------------
  lbl <- s$labels
  if (is.list(lbl)) {
    plain <- vapply(lbl, function(v) is.character(v) && length(v) == 1L &&
                      is.null(names(v)), NA)
    if (any(!plain)) {
      miss("labels: a column-scoped entry stays in code (plan_labels())")
    }
    lbl <- unlist(lbl[plain])
  }
  hide <- unique(unlist(ly$levels$drop_empty))
  # the variables' order is plan_levels(variable = )'s (a label sets no
  # order); `variable` itself is no data variable
  vo <- s$levels[["variable"]]
  vo <- if (is.character(vo)) vo else character()
  lev <- s$levels[setdiff(names(s$levels), "variable")]
  vars <- unique(c(vo, names(lbl), names(lev), hide))
  variables <- data.frame(
    output_id = rep(id, length(vars)), variable = vars,
    label = unname(ifelse(vars %in% names(lbl), lbl[vars], NA_character_)),
    order = ifelse(vars %in% vo, match(vars, vo), NA),
    levels = vapply(vars, function(v)
      if (is.null(lev[[v]])) NA_character_ else bar(lev[[v]]), ""),
    empty_levels = ifelse(vars %in% hide, "hide", NA_character_),
    stringsAsFactors = FALSE)
  # plan_nest(): a variable's rows under a level of another
  nest <- ly$nest$nest
  if (length(nest)) {
    for (child in setdiff(names(nest), variables$variable)) {
      variables[nrow(variables) + 1L, ] <- list(id, child, NA, NA, NA, NA)
    }
    variables$under <- vapply(variables$variable, function(v)
      if (is.null(nest[[v]])) NA_character_
      else paste0(nest[[v]]$parent, ": ", nest[[v]]$level), "")
  }

  # -- cells ------------------------------------------------------------------
  crow <- function(var, ctx, row, when, tpl, digits = NA, signif = NA)
    data.frame(output_id = id, variable = var, context = ctx, row = row,
               when = when, template = tpl, digits = digits,
               signif = signif, stringsAsFactors = FALSE)
  cl <- list()
  if (length(L$cells) && !identical(s$stats, "rows")) {
    for (ce in L$cells) {
      e <- ce$entry
      for (i in seq_along(e$chains)) {
        rw <- if (is.null(e$labels) || !nzchar(e$labels[i])) NA_character_
              else e$labels[i]
        for (el in e$chains[[i]]) {
          wh <- if (is.null(el$cond)) NA_character_
                else paste(deparse(el$cond), collapse = " ")
          cl[[length(cl) + 1L]] <- crow(ce$variable, ce$context, rw, wh, el$tpl)
        }
      }
    }
  }
  # plan_digits(.rows = ): one statistic's digits in every value column,
  # the `cells` rows with no template
  rd <- ly[["digits"]]$.rows
  for (st in names(rd)) {
    v <- as.character(rd[[st]])
    sig <- grepl("s$", v)
    cl[[length(cl) + 1L]] <- crow(NA, NA, st, NA, NA,
      if (!sig) v else NA, if (sig) sub("s$", "", v) else NA)
  }
  # plan_compare(): its columns' templates, `variable` the column's name
  cmp <- L$compare
  for (ce in cmp$cols) {
    e <- ce$entry
    for (i in seq_along(e$chains)) {
      rw <- if (is.null(e$labels) || !nzchar(e$labels[i])) NA_character_ else e$labels[i]
      for (el in e$chains[[i]]) {
        wh <- if (is.null(el$cond)) NA_character_
              else paste(deparse(el$cond), collapse = " ")
        cl[[length(cl) + 1L]] <- crow(ce$column, ce$context, rw, wh, el$tpl)
      }
    }
  }
  # plan_filter(): its conditions, one R condition (several joined by &)
  fl <- ly$filter$filter
  tables$keep_where <- if (length(fl$conds))
    paste(vapply(fl$conds, function(e) paste(deparse(e), collapse = " "), ""),
          collapse = " & ") else NA_character_
  tables$keep_any <- if (isFALSE(fl$any)) "FALSE" else NA_character_
  tables$keep_parents <- if (identical(fl$parents, "drop")) "drop" else NA_character_
  tables$compare <- if (length(cmp$cols))
    paste(unique(vapply(cmp$cols, `[[`, "", "column")), collapse = " | ") else NA_character_
  tables$compare_by <- cmp$by %||% NA_character_
  tables$compare_position <- if (identical(cmp$position, "first")) "first" else NA_character_
  cells <- if (length(cl)) do.call(rbind, cl) else NULL

  # -- layout -----------------------------------------------------------------
  lay <- list(output_id = id)
  put <- function(nm, v) {
    if (is.null(v)) return(invisible())
    lay[[nm]] <<- if (is.logical(v) && length(v) == 1L) as.character(v)
                  else if (is.character(v) && length(v) == 1L) q(v)
                  else bar(v)
  }
  st <- ly[["stub"]]
  if (length(st)) {
    put("stub_vars", st$vars); put("stub_name", st$name)
    put("stub_indent", st$indent); put("stub_summary", st$group_summary)
    if (isTRUE(st$before)) put("stub_before", TRUE)
    put("stub_heading", st$heading)
  }
  g <- ly[["group"]]
  put("group_mode", g$group_by); put("group_collapse", g$collapse_repeats)
  if (isTRUE(g$.page)) {
    put("group_page", TRUE); put("group_col", g$group_col)
    if (identical(g$.keep, FALSE)) put("group_keep", FALSE)
    put("group_heading", g[[".heading"]])
    put("group_heading_at", g[[".heading_at"]])
  }
  b <- ly[["blanks"]]
  if (is.numeric(b$blank_rows) && length(b$blank_rows) &&
      all(b$blank_rows == round(b$blank_rows))) {
    put("blank_where", paste(as.integer(b$blank_rows), collapse = " | "))
  } else if (!is.null(b$blank_rows) && !(is.character(b$blank_rows) &&
                                         length(b$blank_rows) == 1L)) {
    miss("plan_blanks(where = ): only a named rule (\"between_groups\") or row positions convert")
  } else put("blank_where", b$blank_rows)
  put("blank_first", b$blank_row_first); put("blank_last", b$blank_row_end)
  put("blank_counted", b$count_blank_rows)
  pg <- ly[["pages"]]
  put("pages_max_rows", pg$max_rows); put("pages_split", pg$split)
  put("pages_min_group_rows", pg$min_group_rows)
  put("pages_cont_label", pg$cont_label)
  put("pages_break_before", pg$split_rows)
  put("pages_page_by", pg$page_by)
  put("pages_heading", pg[[".heading"]])
  put("pages_heading_at", pg[[".heading_at"]])
  put("pages_na_label", pg[[".na_label"]])
  cp <- ly[["colpages"]]
  put("colpages_every", cp$every); put("colpages_at", cp$at)
  put("colpages_keep", cp$keep); put("colpages_order", cp$order)
  put("colpages_fit", cp$fit)
  put("colpages_allow_span_break", cp$allow_span_break)
  if (is.character(cp$cut_by) && length(cp$cut_by) == 1L) {
    put("colpages_cut_by", cp$cut_by)
  } else if (!is.null(cp$cut_by)) {
    miss("plan_paginate_cols(cut_by = ): only a separator converts (blocks are `colpages_at`)")
  }
  if ("col_header" %in% names(cp)) {
    miss("plan_paginate_cols(col_header = ) stays in code")
  }
  layout <- if (length(lay) > 1L) as.data.frame(lay, stringsAsFactors = FALSE)

  # -- style and columns ------------------------------------------------------
  sty <- ly[["style"]]
  style <- list(output_id = id)
  sc <- ly[["columns"]]
  # the default look is kept as `.style_<field>` in the plan
  if (length(sty)) names(sty) <- sub("^[.]style_", "", names(sty))
  for (nm in names(sty)) {
    v <- sty[[nm]]
    if (startsWith(nm, "border_")) {
      sides <- .spec_border_sides(v)
      if (is.null(sides)) miss("plan_style(%s = ): only a plain rtf_border() converts", nm)
      else style[[nm]] <- sides
    } else if (nm %in% names(.ard_spec_types$style) && is.atomic(v) &&
               length(v) == 1L) {
      style[[nm]] <- as.character(v)
    } else if (nm %in% names(.ard_spec_types$style)) {
      miss("plan_style(%s = ): only a single value converts", nm)
    } else {
      miss("plan_style(%s = ) stays in code", nm)
    }
  }
  if (!is.null(sc$auto_width)) style$auto_width <- as.character(sc$auto_width)
  if (!is.null(sc$cell_format)) {
    miss("plan_columns(cell_format = ): a function stays in code")
  }
  if (!is.null(sc$column_widths_twips)) {
    miss("plan_columns(column_widths_twips = ) stays in code (rel_width with table_width_twips sets the same widths)")
  }
  hl <- ly[["header"]]
  ha <- hl[["text_align"]]
  if (is.character(ha) && length(ha) == 1L) style$col_header_align <- ha
  else if (!is.null(ha)) miss("plan_col_header(col_header_align = ): only a single value converts")
  if (!is.null(hl[["names_sep"]])) {
    miss("plan_col_header(header_sep = ) stays in code (a definition's column names are joined by tables$sep)")
  }
  style <- if (length(style) > 1L) as.data.frame(style, stringsAsFactors = FALSE)

  # -- cell styles ------------------------------------------------------------
  # by column or in the header (a value), and by condition: a look written
  # `~ ifelse(<condition>, <value>, NA)`, which is what plan_cell_style(where
  # = ) makes; a look computed row by row otherwise stays in code
  csr <- list()
  cs_row <- function(cols = NA, header = NA, where = NA, look) {
    r <- data.frame(output_id = id, cols = cols, header = header,
                    where = where, bold = NA_character_,
                    italic = NA_character_, align = NA_character_,
                    color = NA_character_, background = NA_character_,
                    underline = NA_character_, indent_twips = NA_character_,
                    stringsAsFactors = FALSE)
    for (k in names(look)) r[[k]] <- as.character(look[[k]])
    csr[[length(csr) + 1L]] <<- r
  }
  looks <- c("bold", "italic", "align", "color", "background", "underline",
             "indent_twips")
  for (l in ly[["restyle"]]) {
    ar <- l$args
    lk <- ar[intersect(names(ar), looks)]
    plain <- all(vapply(lk, function(v) is.atomic(v) && length(v) == 1L, NA))
    if (!is.null(ar$border) || !plain) {
      miss("plan_cell_style(border = ) and a look that is not one value stay in code")
      next
    }
    cs_row(cols = if (length(ar$cols)) bar(ar$cols) else NA,
           header = if (identical(l$fun, "style_header")) "TRUE" else NA,
           look = lk)
  }
  for (k in intersect(names(ly[["styles"]]), looks)) {
    f <- ly[["styles"]][[k]]
    one <- function(f) {
      e <- if (inherits(f, "formula") && length(f) == 2L) f[[2L]]
      if (is.call(e) && identical(e[[1L]], as.name("ifelse")) &&
          length(e) == 4L && length(e[[4L]]) == 1L && is.na(e[[4L]]) &&
          is.atomic(e[[3L]]) && length(e[[3L]]) == 1L) {
        list(where = paste(deparse(e[[2L]]), collapse = " "), value = e[[3L]])
      }
    }
    if (inherits(f, "formula")) {
      o <- one(f)
      if (is.null(o)) {
        miss("plan_cell_style(%s = ~ ...): a look computed row by row stays in code (write it with where = )", k)
      } else cs_row(where = o$where, look = stats::setNames(list(o$value), k))
    } else if (is.list(f) && length(f) && !is.null(names(f))) {
      os <- lapply(f, one)
      same <- !any(vapply(os, is.null, NA)) &&
        length(unique(lapply(os, deparse))) == 1L
      if (!same) {
        miss("plan_cell_style(%s = ): a look that differs by column stays in code", k)
      } else cs_row(cols = bar(names(f)), where = os[[1L]]$where,
                    look = stats::setNames(list(os[[1L]]$value), k))
    }
  }
  cell_styles <- if (length(csr)) do.call(rbind, csr)

  colw <- rep(NA_real_, length(pnames)); names(colw) <- pnames
  w <- L$columns$widths
  # widths one a column in order (plan_columns(widths = ) without names),
  # read back from the pages
  positional <- length(sc$widths) && is.null(names(sc$widths))
  if (positional && length(w) == length(pnames)) colw[] <- w
  if (length(sc$widths) && !is.null(names(sc$widths))) {
    for (k in names(sc$widths)) {
      if (identical(k, ".values")) colw[spread] <- sc$widths[[k]]
      else if (k %in% pnames) colw[[k]] <- sc$widths[[k]]
    }
  }
  rt <- sc$row_title
  rt <- if (is.null(rt)) character() else if (is.numeric(rt)) pnames[rt] else rt
  hide <- setdiff(a$rtf$drop_cols %||% character(),
                  if (identical(g$.keep, FALSE))
                    c(g$group_col, L$group_col) else NULL)
  dec <- sc$decimal %||% character()
  for (l in ly[["after"]]) {
    for (f in l$steps) {
      if (any(grepl("set_decimal_split", deparse(f), fixed = TRUE))) {
        dec <- c(dec, ".values")
        miss("plan_after(set_decimal_split()): taken as the value columns")
      } else {
        miss("a plan_after() step stays in code")
      }
    }
  }
  one_w <- length(spread) && all(!is.na(colw[spread])) &&
    length(unique(colw[spread])) == 1L
  crows <- list()
  cadd <- function(col, width = NA, title = NA, dsplit = NA, hid = NA)
    crows[[length(crows) + 1L]] <<- data.frame(
      output_id = id, column = col, rel_width = as.character(width),
      row_title = title, decimal_split = dsplit, hide = hid,
      stringsAsFactors = FALSE)
  for (nm in setdiff(pnames, if (one_w) spread)) {
    if (is.na(colw[[nm]]) && !nm %in% c(rt, dec, hide)) next
    cadd(nm, colw[[nm]], if (nm %in% rt) "TRUE" else NA,
         if (nm %in% dec) "TRUE" else NA)
  }
  if (one_w || ".values" %in% dec) {
    cadd(".values", if (one_w) colw[[spread[1L]]] else NA, NA,
         if (".values" %in% dec) "TRUE" else NA)
  }
  for (nm in hide) cadd(nm, hid = "TRUE")
  columns <- if (length(crows)) do.call(rbind, crows)

  # -- col_header -------------------------------------------------------------
  H <- L$header
  col_header <- NULL
  if (!is.null(H$cells)) {
    hc <- H$cells
    hc$text <- qq(hc$text)
    col_header <- cbind(data.frame(output_id = rep(id, nrow(hc)),
                                   stringsAsFactors = FALSE), hc)
  }
  if (identical(H$source, "resolved") && isTRUE(H$literal_n)) {
    miss("plan_col_header(values = ): a literal N stays in code (use {n})")
  }
  tables$col_header_values <- H$n_text %||% NA_character_
  # plan_stat_groups(): the statistics in groups
  sg <- ly$stat_groups$stat_groups
  tables$stat_groups <- if (length(sg)) paste(sprintf("%s = %s", names(sg),
    vapply(sg, paste, "", collapse = ", ")), collapse = " | ") else NA_character_
  # plan_total(): the Total column
  tt <- ly$total
  tables$total <- tt$label %||% NA_character_
  tables$total_position <- if (identical(tt$position, "first")) "first" else
    NA_character_

  # -- titles / footnotes -----------------------------------------------------
  # a plan's titles and footnotes are the report's: they go to the
  # `titles` / `footnotes` sheets, which tfl_report() reads (a title is
  # centred, a footnote at the left, as the plan puts them)
  band <- function(k, side) {
    b <- ly[[k]]
    if (is.null(b)) return(NULL)
    if (!identical(names(b), "block")) {
      miss("plan_%s(pages = ): %s that differ by page stay in code", k, k)
      return(NULL)
    }
    lines <- b$block
    ok <- vapply(lines, function(z) is.character(z) && length(z) == 1L, NA)
    if (!all(ok)) {
      miss("plan_%s(): a line that is not plain text stays in code", k)
    }
    txt <- unlist(lines[ok])
    if (!length(txt)) return(NULL)
    data.frame(output_id = id, line = as.character(seq_along(txt)),
               left = if (side == "left") txt else NA_character_,
               center = if (side == "center") txt else NA_character_,
               right = NA_character_, stringsAsFactors = FALSE)
  }
  titles <- band("titles", "center")
  footnotes <- band("footnotes", "left")

  study <- if (!is.null(s$rounding)) c(rounding = s$rounding)
  sp <- tfl_table_spec(tables, variables, cells, study = study, layout = layout,
                   columns = columns, style = style, col_header = col_header,
                   titles = titles, footnotes = footnotes,
                   cell_styles = cell_styles)

  same <- NA
  if (isTRUE(compare)) {
    back <- tryCatch(suppressMessages(rtfreporter::plan_apply(
      rtfreporter::plan_cells(tfl_table_plan(L$data, sp), notes = FALSE),
      "pages")),
      error = function(e) e)
    # the titles and footnotes are compared as sheets: the report puts
    # them on the pages, not the plan the workbook gives
    bare <- function(pg) lapply(pg, function(t) {
      attr(t, "rtf_titles") <- NULL
      attr(t, "rtf_footnotes") <- NULL
      t
    })
    same <- !inherits(back, "error") &&
      identical(.spec_rtf(bare(back)), .spec_rtf(bare(pages)))
    if (inherits(back, "error")) {
      miss("the workbook does not run: %s", conditionMessage(back))
    }
  }
  if (length(lost) || isFALSE(same)) {
    message(sprintf(
      "tfl_as_table_spec()%s: %s\n%s",
      if (is.na(id)) "" else paste0(" [", id, "]"),
      if (isTRUE(same)) "the workbook gives the same RTF as the plan"
      else if (isFALSE(same)) "the workbook does NOT give the same RTF"
      else "not compared",
      if (length(lost)) paste0("  not converted:\n",
                               paste0("    - ", unique(lost), collapse = "\n"))
      else ""))
  }
  attr(sp, "not_converted") <- unique(lost)
  attr(sp, "same_pages") <- same
  sp
}

# A YAML report's RTF path (tfl_report_path(); the document's file too):
# the report's own file (its TOC entry's -- where the converter puts a
# report row's file; a report file has no `settings:`, canon 11-12 :380),
# else the study's settings: file, else "{output_id}.rtf"; in the study's
# output_path (as it is: a relative one from the working directory), or
# bare when it has none
.output_rtf_path <- function(output, study) {
  id <- output$id
  set <- study$study$settings
  # (a part's entry is its number's: its shell_code)
  entry <- .file_toc_entry(study, id)
  file <- .file_name_fill(.page_toc_entry(study, id)[["file"]] %||%
                            set$file %||% "{output_id}.rtf", id, entry)
  out <- set$output_path %||% NA_character_
  if (is.na(out)) file else file.path(out, file)
}
