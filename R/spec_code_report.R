# ============================================================================
#  A report definition -> the rtfreporter calls
# ----------------------------------------------------------------------------
#  tfl_report_code(), tfl_report_setup_code(), tfl_report_tokens().
#  (Moved from R/spec_code.R.)
# ============================================================================

# ---- reports ---------------------------------------------------------------

# The rtfreporter calls a report definition stands for, as `doc <- ...`
# steps: what tfl_report() runs and what tfl_report_code() writes.
# `content` is the name of the report's content in the program.
.report_spec_steps <- function(sp, content = "content", setup = FALSE) {
  r <- .ard_spec_report_row(sp)
  pg <- if (nrow(sp$page)) .ard_spec_typed(sp$page[1L, ], "page") else list()
  # (all of it for a figure's size: its font's lines too)
  pg_all <- pg
  # the study's font, its languages and size: the setup's options() say them
  # (what the study's row says and the report's own does not: .page_study_cols(),
  # in .ard_spec_scope(), also for a file of defaults only)
  if (setup) pg[attr(sp, "page_study")] <- NULL
  geo <- c("paper_size", "orientation", "width_in", "height_in",
           "margin_top_in", "margin_bottom_in", "margin_left_in",
           "margin_right_in", "header_dist_in", "footer_dist_in")
  page <- pg[intersect(geo, names(pg))]
  fmt <- pg[intersect(c("font_size_half_points", "title_format",
                        "footnote_format", "title_width", "footnote_width",
                        "markup"), names(pg))]
  for (w in intersect(c("title_width", "footnote_width"), names(fmt))) {
    v <- suppressWarnings(as.numeric(fmt[[w]]))
    if (!is.na(v)) fmt[[w]] <- v
  }
  dir <- .ard_spec_study_value(sp, "program_dir")
  in_dir <- function(p) .program_in_dir(dir, p)
  # a program written in the sheet is said; with none, the report's ID is
  # rtfreporter's last resort, after the file name of the program that runs
  prog <- in_dir(r[["program"]])
  fallback <- in_dir(r[["program_fallback"]])
  doc <- .spec_sym("doc")
  tokens <- .ard_spec_tokens(sp, r)
  # the study's tokens left to options(rtfreporter.tokens = ): the
  # document's own then (rtfreporter fills from both, the document's first)
  doc_tokens <- if (setup) .ard_spec_tokens(sp, r, study = FALSE) else tokens
  # the RTF file the document is written to (tfl_report_path())
  file <- .rtf_file_said(.sheet_rtf_path(sp))
  st <- list(.spec_call("rtf_document",
                        # (a family, or one per script slot as the YAML route has it:
                        # "latin = X | east_asian = Y"; font_lang the same)
                        font_table = if (!is.null(pg[["font"]]))
                          list(list(name = .font_slots_value(.conv_slots(pg[["font"]])))),
                        font_lang = .font_slots_value(.conv_slots(pg[["font_lang"]])),
                        page = if (length(page)) page,
                        style = if (length(fmt)) do.call(.spec_call, c(list("rtf_style"), fmt)),
                        watermark = r$watermark,
                        program = prog,
                        program_fallback = fallback,
                        tokens = doc_tokens,
                        file = file))
  # a report may go without the study's running header or footer -- one
  # that puts its run line under the table instead, say
  band <- function(sheet) {
    if (identical(r[[paste0("page_", sheet)]], FALSE)) return(NULL)
    # the study's, defined once by the setup code: the report says its name
    # (rtfreporter leaves out a line its tokens leave empty), unless the
    # report has its own
    # (the report's own lines are its own; a pattern's are its page
    # configuration's, which the setup says by name: header_<name>)
    own <- attr(sp, "bands_report") %||% attr(sp, "bands_own")
    if (setup && !isTRUE(own[[sheet]]) && length(.ard_spec_band(sp, sheet))) {
      nm <- attr(sp, "style")
      return(.spec_sym(.setup_band_object(sheet, if (is.null(nm) || is.na(nm)) .sheets_style_name(sp) else nm)))
    }
    b <- .ard_spec_band(sp, sheet, tokens)
    if (!length(b)) return(NULL)
    .spec_call(paste0("rtf_", sheet), b)
  }
  hdr <- band("header")
  ftr <- band("footer")
  if (length(hdr) || length(ftr)) {
    st[[length(st) + 1L]] <- .spec_call("rtf_section", doc, header = hdr,
                                        footer = ftr)
  }
  if (identical(r$type %||% "table", "figure")) {
    # its size on the page (tfl_fig_page_size()): a number or the page's
    # body (fit) said; blank, the figure's own size (rtfreporter's)
    twips <- function(v) as.integer(round(v * 1440))
    lines <- length(.ard_spec_band(sp, "titles")) + length(.ard_spec_band(sp, "footnotes"))
    sz <- .fig_page_size(r, pg_all, lines)
    st[[length(st) + 1L]] <- .spec_call("rtf_figures", doc, .spec_sym(content),
      width_twips = if (sz$mode[["width"]] != "native") twips(sz$width_in),
      height_twips = if (sz$mode[["height"]] != "native") twips(sz$height_in),
      page_break = if (isFALSE(r$page_break)) FALSE,
      space_before = if (isFALSE(r$page_break) && !identical(r$space_before, 0L)) r$space_before)
  } else {
    # (a table's font size is its plan's, plan_style(): .plan_spec_steps();
    # a listing's is on its pages, as_rtftables(listing = ): tfl_listing_code())
    st[[length(st) + 1L]] <- .spec_call("rtf_tables", doc, .spec_sym(content),
      auto_section = r$auto_section,
      section_label_align = r$section_align,
      auto_title = r$auto_title,
      title_label_align = r$title_align,
      # on the page of the content before it (said only when not a new page)
      page_break = if (isFALSE(r$page_break)) FALSE,
      space_before = if (isFALSE(r$page_break) && !identical(r$space_before, 0L)) r$space_before,
      first_rows = r$first_rows, cont_title = r$cont_title)
  }
  tt <- .ard_spec_band(sp, "titles", tokens)
  if (length(tt)) {
    st[[length(st) + 1L]] <- .spec_call("rtf_titles", doc, list(tt),
      font_size_half_points = r$title_font_size_half_points)
  }
  fn <- .ard_spec_band(sp, "footnotes", tokens)
  if (length(fn)) {
    st[[length(st) + 1L]] <- .spec_call("rtf_footnotes", doc, list(fn),
      font_size_half_points = r$footnote_font_size_half_points)
  }
  st
}

# the bands the setup code writes (a header and a footer object each) and the
# name of the configuration the sheets' default rows are (the study sheet's
# `style` row of the sheets, else the series' standard page style,
# page_standard, canon 12-07): the objects are
# header_<name> and footer_<name>, as the YAML spec's setup writes them
.setup_band_names <- c(header = "header", footer = "footer")
.sheets_style_name <- function(sp) {
  nm <- .ard_spec_study_value(sp, "style")
  if (is.character(nm) && length(nm) == 1L && !is.na(nm) && nzchar(nm)) nm else .page_style_default
}

#' The study's setup code for its report programs
#'
#' What every report of a study shares, as code written once: the study's
#' font and size (the page sheet's default row: `font`,
#' `font_size_half_points`) as `options(rtfreporter.font = ,
#' rtfreporter.font_size_half_points = )`, its
#' tokens (the tokens sheet's default rows, a blank `output_id`:
#' `COMPANY`, `STUDY_ID` ...) as
#' `options(rtfreporter.tokens = list(...))`, and its running header and
#' footer (the header and footer sheets' default rows) as
#' `header_page_standard <- rtf_header(..., drop_empty_rows = TRUE)` and
#' `footer_page_standard <- rtf_footer(...)` (a line a report's tokens leave
#' empty is left out of that report's file).  The `page_standard` of these
#' names is the page configuration's name (for a definition, the study
#' sheet's `style` when it says one); a page pattern with its own page
#' settings gets a header and footer of its name.  The study's rounding, when
#' it says one, is set too (`options(rtfreporter.rounding = ,
#' cards.round_type = )`).
#' A study's report programs source it and are written with
#' `tfl_report_code(setup = TRUE)`: each then says only its own tokens
#' (`OUTPUT_LABEL`, `OUTPUT_TITLE` ...), and the study's values are in one
#' place, in the definition and in the code.
#'
#' For a study of the YAML spec, give the study ([tfl_read_study_spec()]):
#' the page of its copy of the series (`page_standard.yml` `page:`) gives the
#' study's `rtf_document: font_table` (the first font's name),
#' `rtf_style: font_size_half_points`, `header` and
#' `footer`, and `study.yml`'s `tokens:` its tokens -- and the lines are the ones
#' `tfl_report_code(output, setup = TRUE, study = )` refers to.  The study's
#' rounding and the `options:` of `spec/options.yml` are set here too.
#'
#' @param spec A report definition (the study's default rows: one with
#'   several reports serves), or a study's spec ([tfl_read_study_spec()]).
#' @return The code, one element per line; none (`character(0)`) when there
#'   is nothing to set.
#' @examples
#' sp <- tfl_table_spec(
#'   header = data.frame(output_id = NA, line = c("1", "2"),
#'                       left = c("{COMPANY}", "PROTOCOL: {STUDY_ID}"),
#'                       right = c(NA, "Page {PAGE} of {TOTAL_PAGES}")),
#'   tokens = data.frame(output_id = NA, name = c("COMPANY", "STUDY_ID"),
#'                       value = c("Sample Pharma", "ABC-123")))
#' cat(tfl_report_setup_code(sp), sep = "\n")
#' @export
tfl_report_setup_code <- function(spec) {
  if (inherits(spec, "tfl_study_spec")) {
    # (the same for every report of a study: kept while its spec files are
    # as they were, tflspec#1392 -- tflplanner asks it for each report; its
    # reports are in `spec`, no file of theirs is read here)
    stamp <- .spec_files_stamp(spec$dir, outputs = FALSE)
    if (is.null(stamp)) return(.study_setup_code(spec))
    return(.keep_pure("study_setup_code", list(spec, .kept_state(), stamp),
                      function() .study_setup_code(spec)))
  }
  sp <- .as_spec(spec, "table", "tfl_report_setup_code")
  study <- function(d) if (!is.null(d)) d[is.na(d$output_id), , drop = FALSE]
  out <- character()
  # the company's font and size, for every report
  pg <- study(sp$page)
  if (!is.null(pg) && nrow(pg)) {
    pg <- .ard_spec_typed(pg[1L, ], "page")[names(.page_options)]
    pg <- pg[!vapply(pg, is.null, NA)]
    # (a family, or one per script slot: "latin = X | east_asian = Y", as the
    # YAML route writes it; font_lang the same, a language per slot)
    for (k in intersect(c("font", "font_lang"), names(pg))) pg[[k]] <- .font_slots_value(.conv_slots(pg[[k]]))
    if (length(pg)) {
      names(pg) <- .page_options[names(pg)]
      out <- c(out, .spec_call_code(do.call(.spec_call, c(list("options"), pg)), 0L))
    }
  }
  # the study's rounding, once for every report
  # (and the same value for cards, in the same call, as the YAML route writes it)
  # (the study's setup file sets it when option tflspec.study_setup is TRUE)
  rnd <- .study_rounding(sp, default = FALSE)
  if (!is.null(rnd) && !isTRUE(.ctx("study_setup"))) {
    ct <- .cards_round_type(rnd)
    ro <- c(list("options", rtfreporter.rounding = rnd), if (!is.null(ct)) list(cards.round_type = ct))
    out <- c(out, .spec_call_code(do.call(.spec_call, ro), 0L))
  }
  d <- study(sp$tokens)
  if (!is.null(d) && nrow(d)) {
    v <- ifelse(is.na(d$value), "", d$value)
    keep <- !trimws(v) %in% .ard_spec_omit
    if (any(keep)) {
      tok <- stats::setNames(as.list(v[keep]), trimws(d$name[keep]))
      out <- c(out, .spec_call_code(.spec_call("options", rtfreporter.tokens = tok), 0L))
    }
  }
  # the header and footer of each page configuration: the default rows' (named
  # by the study's style), then each pattern with page rows -- its rows over
  # the default ones, a (none) line gone -- as the YAML route's setup writes them
  dflt <- .sheets_style_name(sp)
  for (cfg in unique(c(dflt, .sheets_config_names(sp)))) {
    for (sheet in names(.setup_band_names)) {
      one <- sp
      rows <- study(sp[[sheet]])
      if (!identical(cfg, dflt) && !is.null(rows)) {
        prow <- sp[[sheet]][!is.na(sp[[sheet]]$output_id) & sp[[sheet]]$output_id == paste0("@", cfg), , drop = FALSE]
        if (nrow(prow)) {
          keep <- !(.ard_spec_rowkey(rows, sheet) %in% .ard_spec_rowkey(prow, sheet))
          prow$output_id <- rep(NA_character_, nrow(prow))
          rows <- rbind(rows[keep, , drop = FALSE], prow)
        }
      }
      one[[sheet]] <- rows
      b <- .ard_spec_band(one, sheet)
      if (!length(b)) next
      # a line of tokens of one's own goes when a report's are empty
      own <- setdiff(.ard_spec_used_tokens(one[sheet]), .rtf_own_tokens())
      nm <- .setup_band_object(sheet, cfg)
      call <- .spec_call(paste0("rtf_", sheet), b, drop_empty_rows = if (length(own)) TRUE)
      out <- c(out, paste(nm, "<-", .spec_call_code(call, 0L, lead = nchar(nm) + 4L)))
    }
  }
  if (!length(out)) return(character())
  .drop_attached_ns(unlist(strsplit(out, "\n", fixed = TRUE)))
}

#' A report's tokens
#'
#' The values a report's header, footer, titles and footnotes fill their
#' `{TOKENS}` with -- the study's, the report's own rows, and the report's
#' own tokens it says (`OUTPUT_LABEL` "Table 14.1.1" ...) -- as
#' [tfl_report_code()] gives them to `rtf_document(tokens = )`: for a
#' preview of the page.
#'
#' For a YAML report with its `study`, the set is the full resolved one: the
#' study's `tokens:` over options.yml's (for a token the page uses that neither
#' gives, the one in its series copy's options.yml `tokens:`), and the study's fields as the tokens
#' `STUDY_<FIELD>` (`study_id` gives `{STUDY_ID}`, `title` `{STUDY_TITLE}`, and
#' so on): the fields marked `token: true` in `inst/spec/study_fields.yml`
#' ([tfl_study_fields()]).  Only a marked field is a token; file bookkeeping
#' fields (`spec_version`, `created`, `updated`) are not study facts and are
#' not marked.  A `tokens:` name of study.yml that equals one of these stops.
#'
#' @param spec A report definition ([tfl_read_table_spec()]) narrowed to one
#'   report; or a report of the YAML spec ([tfl_output()]), as read or
#'   resolved.
#' @param study For a YAML report as read: the study
#'   ([tfl_read_study_spec()]), its tokens and fields.
#' @inheritParams tfl_report
#' @return A character vector of the values, named by token; empty when there
#'   is none.
#' @examples
#' sp <- tfl_table_spec(
#'   report = data.frame(output_id = "T-14-1-1", type = "table"),
#'   header = data.frame(output_id = NA, line = "1", center = "{OUTPUT_LABEL}"))
#' tfl_report_tokens(sp, "T-14-1-1")
#' @export
tfl_report_tokens <- function(spec, output_id = NULL, study = NULL, tokens = NULL) {
  spec <- .tokens_for_spec(spec, tokens, "tfl_report_tokens()")
  if (inherits(spec, "tfl_output")) return(.output_tokens(spec, study))
  sp <- .ard_spec_scope(.as_spec(spec, "table", "tfl_report_tokens"), output_id)
  tk <- .ard_spec_tokens(sp, .ard_spec_report_row(sp))
  if (is.null(tk)) return(stats::setNames(character(), character()))
  vapply(tk, as.character, "")
}

#' The code of a report's document, from its definition
#'
#' Writes the rtfreporter calls a report definition stands for -- the
#' page, the running header and footer, the content, the titles and
#' footnotes -- as one pipe, `doc <- rtf_document(...)` followed by one
#' `rtf_*()` call a step: what [tfl_report()] does, as a program that needs only
#' rtfreporter.  The document says its file, `rtf_document(file = )` --
#' [tfl_report_path()]'s path -- so `generate_rtfreport(doc)` writes it.
#'
#' @inheritParams tfl_report
#' @param content The name of the report's content in the program: a plan
#'   ([tfl_table_code()]), `rtftable` pages ([tfl_listing_code()]) or the
#'   figures.
#' @param doc The name the document is assigned to.
#' @param setup `TRUE`: the program runs after the study's setup code
#'   ([tfl_report_setup_code()]), so it leaves out what that defines: the
#'   study's tokens (rtfreporter fills from the document's first, then
#'   `options(rtfreporter.tokens = )`), and the study's header and footer,
#'   said by name (`header_page_standard`, `footer_page_standard`; a line the
#'   report's tokens leave empty, a blank `<{OUTPUT_POPULATION}>`, is left out
#'   when the file is written) -- unless the report has its own, which is
#'   written here.
#'   `FALSE` (default): the program stands alone.  For a YAML report, the
#'   study's are the page of its copy of the series (`page_standard.yml`), the
#'   report's the page of its template's chain and its own: give the report
#'   as read ([tfl_read_output()]) and its `study`.
#' @return The code, one element per line.
#' @examples
#' spec <- tfl_read_table_spec(
#'   system.file("extdata", "ard-spec", c("report.xlsx", "study.xlsx"),
#'               package = "tflspec"), output_id = "DM")
#' cat(tfl_report_code(spec, content = "plan"), sep = "\n")
#' @export
tfl_report_code <- function(spec, output_id = NULL, content = "content",
                            doc = "doc", setup = FALSE, study = NULL, tokens = NULL) {
  spec <- .tokens_for_spec(spec, tokens, "tfl_report_code()")
  if (inherits(spec, "tfl_output")) {
    return(.with_series_fns(spec, .report_steps_code(
      .page_report_steps(spec, study, content, isTRUE(setup)), doc),
      study_dir = .series_study_dir(study)))
  }
  sp <- .ard_spec_scope(.as_spec(spec, "table", "tfl_report_code"), output_id)
  .report_steps_code(.report_spec_steps(sp, content, isTRUE(setup)), doc)
}

# the document's calls as one pipe: rtf_document() |> rtf_section() |>
# rtf_tables() ...
.report_steps_code <- function(steps, doc) {
  # the document's program: its path through the study's path variables
  # (tflspec.paths), as the program's other paths are
  for (k in intersect(c("program", "program_fallback"), names(steps[[1L]]$args))) {
    v <- steps[[1L]]$args[[k]]
    if (is.character(v) && length(v) == 1L) steps[[1L]]$args[[k]] <- .spec_sym(.path_code(v))
  }
  # one object, one pipe: rtf_document() |> rtf_section() |> rtf_tables() ...
  more <- length(steps) > 1L
  out <- paste(doc, "<-", .spec_call_code(steps[[1L]], 0L,
                                          lead = nchar(doc) + 4L + if (more) 3L else 0L))
  for (i in seq_along(steps)[-1L]) {
    st <- steps[[i]]
    if (length(st$args) && inherits(st$args[[1L]], "tfl_spec_sym") &&
        identical(st$args[[1L]]$name, "doc")) {
      st$args <- st$args[-1L]
    }
    lead <- 2L + if (i < length(steps)) 3L else 0L
    out <- paste0(out, " |>\n  ", gsub("\n", "\n  ", .spec_call_code(st, 0L, lead = lead),
                                       fixed = TRUE))
  }
  .drop_attached_ns(unlist(strsplit(out, "\n", fixed = TRUE)))
}

# The report sheet's table_font_size_half_points of a definition narrowed to
# one report (its own row, else the study's), an integer; NULL when it says
# none or has no report sheet
.ard_spec_report_font <- function(sp) {
  r <- sp$report
  if (is.null(r) || !nrow(r) || !"table_font_size_half_points" %in% names(r)) return(NULL)
  v <- r$table_font_size_half_points
  id <- attr(sp, "output_id")
  own <- if (!is.null(id)) v[!is.na(r$output_id) & r$output_id == id] else character()
  dflt <- v[is.na(r$output_id) | !nzchar(r$output_id)]
  x <- c(own[!is.na(own) & nzchar(own)], dflt[!is.na(dflt) & nzchar(dflt)])
  if (!length(x)) return(NULL)
  n <- suppressWarnings(as.integer(x[1L]))
  if (is.na(n)) NULL else n
}
