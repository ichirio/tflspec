# ---- a report's page: as its document calls ----------------------------------
#
# A report's `page:` (resolved: the study's defaults, its pattern and its
# own, tfl_resolve_output()) is the rtfreporter calls that dress its pages,
# each key one function and its arguments:
#
#   rtf_page, rtf_style               the page and the document's style,
#                                     rtf_document()'s page and style
#   rtf_document                      font_table, watermark, program ...
#   rtf_tables / rtf_figures          the content's own arguments
#   rtf_titles / rtf_footnotes        their font size ...
#   header, footer, titles, footnotes the lines, by their number: each
#                                     {left, center, right}
#
# (the report's tokens, {NAME: value}, are its top-level `tokens:`, the
# resolved report's `$tokens`: not part of `page:`)
#
# .page_report_steps() makes the same calls .report_spec_steps() makes from
# the report sheets: rtf_document() |> rtf_section() |> rtf_tables() (or
# rtf_figures()) |> rtf_titles() |> rtf_footnotes().

.page_report_steps <- function(output, study = NULL, content = "content",
                               setup = FALSE) {
  # what is the study's (its defaults) and what the report's (its pattern
  # and its own): the setup code says the study's once
  split <- if (setup) .page_split(output, study)
  if (!isTRUE(attr(output, "resolved")) && !is.null(study)) {
    output <- tfl_resolve_output(output, study)
  }
  pg <- output$page %||% list()
  id <- output$id %||% NA_character_
  kind <- output$kind %||% "table"
  # (a token with no value stops, as tfl_check_spec() says it; a report
  # that was not resolved has not got its study's tokens to say)
  if (isTRUE(attr(output, "resolved"))) {
    miss <- .page_missing_tokens(pg, output$tokens, .report_page_value_cols(output))
    if (nrow(miss)) stop(paste(.page_missing_text(miss, id), collapse = "\n"), call. = FALSE)
  }
  tokens <- .page_tokens(output$tokens, pg, id, kind, .page_own_tokens(output, study))
  args_of <- function(fn) .page_args(pg[[fn]])
  doc_a <- args_of("rtf_document")
  fmt <- .page_style(pg)
  for (w in intersect(c("title_width", "footnote_width"), names(fmt))) {
    v <- suppressWarnings(as.numeric(fmt[[w]]))
    if (!is.na(v)) fmt[[w]] <- v
  }
  page <- args_of("rtf_page")
  # (all of it for a figure's size: its font's lines too)
  fmt_all <- fmt
  doc_tokens <- tokens
  if (setup) {
    # the study's font and size, its tokens: the setup's options() say them
    if ("font" %in% split$page_study) doc_a$font_table <- NULL
    if ("font_lang" %in% split$page_study) doc_a$font_lang <- NULL
    if ("font_size_half_points" %in% split$page_study) fmt$font_size_half_points <- NULL
    doc_tokens <- tokens[setdiff(names(tokens), split$tokens_study)]
    if (!length(doc_tokens)) doc_tokens <- NULL
  }
  # the program: the TOC's, else the study's (settings: program:
  # "{output_id}.R"), in the study's program folder; with none, the
  # report's ID is rtfreporter's last resort (program_fallback)
  entry <- .page_toc_entry(study, id)
  # (the page's own rtf_document: program / program_fallback first)
  prog <- .ard_spec_fill_id(doc_a[["program"]] %||% entry[["program"]] %||%
                              study$study$settings[["program"]], id, output$kind)
  dir <- study$study$settings$program_dir %||% NA_character_
  in_dir <- function(p) .program_in_dir(dir, p)
  # the RTF file the document is written to (tfl_report_path()), with a study
  file <- if (inherits(study, "tfl_study_spec")) .rtf_file_said(.output_rtf_path(output, study))
  doc <- .spec_sym("doc")
  st <- list(.spec_call("rtf_document",
                        font_table = .font_table_value(doc_a$font_table),
                        font_lang = .font_slots_value(doc_a$font_lang),
                        page = if (length(page)) page,
                        style = if (length(fmt)) do.call(.spec_call, c(list("rtf_style"), fmt)),
                        # a word, or its look too: {fn: rtf_watermark, args: }
                        watermark = .page_call_value(doc_a$watermark),
                        # colours declared ahead ("#RRGGBB"), a vector
                        color_table = if (length(doc_a$color_table))
                          as.character(unlist(doc_a$color_table)),
                        program = in_dir(prog),
                        program_fallback = if (is.null(prog) && !is.na(id))
                          in_dir(doc_a[["program_fallback"]] %||% id),
                        tokens = doc_tokens,
                        file = file))
  hdr <- .page_section_band(pg, "header", tokens, split)
  ftr <- .page_section_band(pg, "footer", tokens, split)
  if (length(hdr) || length(ftr)) {
    st[[length(st) + 1L]] <- .spec_call("rtf_section", doc, header = hdr, footer = ftr)
  }
  tt <- .page_band(pg, "titles", tokens)
  fn <- .page_band(pg, "footnotes", tokens)
  flow <- .page_flow_args
  # several objects placed by `page: layout:` (R/page_objects.R): each its
  # own call, the output's titles above the first, its footnotes below the
  # last
  if (.has_layout(output)) {
    return(c(st, .page_layout_steps(output, pg, tokens, tt, fn, content, args_of)))
  }
  if (identical(kind, "figure")) {
    fa <- args_of("rtf_figures")
    # (the report sheet says page_break, space_before for both kinds: under
    # rtf_tables; the figure's own win)
    ft <- args_of("rtf_tables")
    fa <- c(fa, ft[setdiff(intersect(c("page_break", "space_before"), names(ft)), names(fa))])
    # a figure of items: its image is its rtfplot item (R/fig_content.R)
    img <- if (.fig_new_content(output$content)) .fig_split_content(output$content)$image
    # its size on the page: inches as twips, or the page's body (fit)
    # worked out from the page; blank, the figure's own size
    # (a size that fills the page: the page's other lines counted, the long
    # ones as they wrap)
    sz <- .fig_report_size(img, pg, tokens)
    twips <- function(v) as.integer(round(v * 1440))
    if (!is.null(img)) {
      # drawn at its size on the page, at its resolution: what the page
      # shows is the plot as drawn, never stretched into the box
      # (a plot function that gives a list of plots, a page each -- the rate
      # plot -- is drawn by fig_rtfplots(), R/fig_paginate.R: one rtfplot() a
      # page, all drawn alike; any other figure keeps its rtfplot() call)
      fig <- .spec_call(if (.fig_paged_content(output$content)) "fig_rtfplots" else "rtfplot", .spec_sym(content),
                        render_width = sz$width_in, render_height = sz$height_in,
                        render_dpi = as.numeric(img$render_dpi %||% 300), png_device = fa$png_device)
      st[[length(st) + 1L]] <- do.call(.spec_call, c(list("rtf_figures", doc, fig, align = fa$align), flow(fa)))
    } else {
      st[[length(st) + 1L]] <- do.call(.spec_call, c(list("rtf_figures", doc, .spec_sym(content),
        width_twips = if (sz$mode[["width"]] != "native") twips(sz$width_in),
        height_twips = if (sz$mode[["height"]] != "native") twips(sz$height_in),
        align = fa$align, render_width = fa$render_width, render_height = fa$render_height,
        render_dpi = fa$render_dpi, png_device = fa$png_device), flow(fa)))
    }
  } else {
    ta <- .page_name_once(args_of("rtf_tables"), output$content)
    st[[length(st) + 1L]] <- do.call(.spec_call, c(list("rtf_tables", doc, .spec_sym(content)),
      ta[intersect(c("auto_section", "section_label_align", "auto_title",
                     "title_label_align"), names(ta))], flow(ta)))
  }
  # the titles' and footnotes' own style: rtf_titles() / rtf_footnotes()'s
  # arguments as the page says them
  band_style <- c("font_size_half_points", "row_height_twips", "markup", "font", "align")
  if (length(tt)) {
    a <- args_of("rtf_titles")
    if (!is.null(a[["font"]])) a[["font"]] <- .font_slots_value(a[["font"]])
    if (!is.null(a[["border"]])) a[["border"]] <- .page_call_value(a[["border"]])
    st[[length(st) + 1L]] <- do.call(.spec_call, c(list("rtf_titles", doc, list(tt)),
                                                   a[intersect(c(band_style, "border"), names(a))]))
  }
  if (length(fn)) {
    a <- args_of("rtf_footnotes")
    if (!is.null(a[["font"]])) a[["font"]] <- .font_slots_value(a[["font"]])
    if (!is.null(a[["border"]])) a[["border"]] <- .page_call_value(a[["border"]])
    st[[length(st) + 1L]] <- do.call(.spec_call, c(list("rtf_footnotes", doc, list(fn)),
                                                   a[intersect(c(band_style, "border"), names(a))]))
  }
  st
}

# A report of several objects (`page: layout:`): an rtf_tables() call each,
# in its layout's order (.page_layout_rows(): the one placement rule), with
# the row's place -- page_break (not written: a new page, TRUE, as
# rtfreporter's; `false` goes on under the object before), space_before,
# first_rows, cont_title -- and titles / footnotes: the output's titles
# above the first object (over the row's), its footnotes below the last.
# rtf_titles() / rtf_footnotes() are not used: they would take every
# object's.  `content`: each object's name in the program, named by the
# object (else the object's own name).  Tables and listings (phase 1; a
# figure stops before, .layout_objects_check()).
.page_layout_steps <- function(output, pg, tokens, tt, fn, content, args_of) {
  lay <- .page_layout_rows(output)
  nms <- names(lay)
  doc <- .spec_sym("doc")
  ta <- .page_name_once(args_of("rtf_tables"), output$content)
  steps <- list()
  for (k in seq_along(nms)) {
    nm <- nms[k]
    row <- lay[[nm]]
    sym <- if (!is.null(names(content)) && nm %in% names(content)) content[[nm]] else nm
    rt <- .page_band(list(titles = row$titles), "titles", tokens)
    rf <- .page_band(list(footnotes = row$footnotes), "footnotes", tokens)
    titles <- c(if (k == 1L) tt, rt)
    foot <- c(rf, if (k == length(nms)) fn)
    pb <- k == 1L || !isFALSE(row$page_break)
    flow <- .page_flow_args(c(list(page_break = pb),
                              row[intersect(c("space_before", "first_rows", "cont_title"), names(row))]))
    tb <- if (length(titles)) list(titles)
    fb <- if (length(foot)) list(foot)
    steps[[k]] <- do.call(.spec_call, c(list("rtf_tables", doc, .spec_sym(sym)),
      ta[intersect(c("auto_section", "section_label_align", "auto_title",
                     "title_label_align"), names(ta))],
      list(titles = tb, footnotes = fb), flow))
  }
  steps
}

# The running header or footer as rtf_section() takes it: rtf_header(lines).
# After the study's setup code (`split`), a report whose band is its
# configuration's lines as they are (no body line, no line changed) says the
# configuration's by name (header_<name>, footer_<name>).
.page_section_band <- function(pg, band, tokens, split = NULL) {
  b <- .page_band(pg, band, tokens)
  if (!length(b)) return(NULL)
  fn <- paste0("rtf_", band)
  # the band's own look: rtf_header() / rtf_footer()'s arguments as the
  # page says them (page.rtf_header, page.rtf_footer)
  style <- .band_style(pg, band)
  call <- function(lines) do.call(.spec_call, c(list(fn, lines), style))
  nm <- split$band_obj[[band]]
  if (is.null(nm)) return(call(b))
  # (the configuration's band by name only when its look is the configuration's too)
  same_look <- identical(style, split$band_style_cfg[[band]] %||% list())
  if (same_look && identical(b, .page_band(split$cfg_flat, band, tokens))) return(.spec_sym(nm))
  call(b)
}

# A running band's look as the page says it (page.rtf_header /
# page.rtf_footer): rtfreporter's rtf_header() / rtf_footer() arguments
# but its rows, a font per script slot as a named vector
.band_style_args <- c("border", "width_twips", "width", "row_height_twips",
                      "font_size_half_points", "font", "markup", "cell_padding_left_twips",
                      "cell_padding_right_twips", "cell_padding_top_twips",
                      "cell_padding_bottom_twips", "drop_empty_rows", "color")
.band_style <- function(pg, band) {
  a <- .page_args(pg[[paste0("rtf_", band)]])
  a <- a[intersect(.band_style_args, names(a))]
  if (!is.null(a[["font"]])) a[["font"]] <- .font_slots_value(a[["font"]])
  lapply(a, .page_call_value)
}

# a page argument that is a call (a border: {fn: rtf_border, args: ...})
# as the program writes and runs it
.page_call_value <- function(v) {
  if (!inherits(v, "tfl_call")) return(v)
  do.call(.spec_call, c(list(v$fn), lapply(v$args, .page_call_value)))
}

# The document's style as the page says it: rtfreporter's rtf_style()
# arguments (page.rtf_style: its shared keys, and its sections table,
# titles, footnotes, header, footer, each a map)
.page_style <- function(pg) {
  .page_old_format_check(pg)
  out <- .page_args(pg$rtf_style)
  for (s in intersect(.page_style_sections, names(out))) {
    out[[s]] <- lapply(.page_args(out[[s]]), .page_call_value)
  }
  if (!is.null(out[["font"]])) out[["font"]] <- .font_slots_value(out[["font"]])
  out
}
.page_style_sections <- c("table", "titles", "footnotes", "header", "footer")

# A page (`page`, a map of its keys; `who` names it) that still holds the
# old key `rtf_default_format` stops: an old form, its keys are rtf_style's
.page_old_format_check <- function(page, who = "page") {
  if (is.list(page) && "rtf_default_format" %in% names(page)) {
    .old_form_stop("page_rtf_default_format", who)
  }
  page
}

# the object the setup code gives a configuration's header or footer
.setup_band_object <- function(band, name) paste0(band, "_", gsub("[^A-Za-z0-9_.]", "_", name))

# A content's place on the page, as rtfreporter's rtf_tables() /
# rtf_figures() take it: on the page of the content before it
# (page_break = FALSE), the empty lines between (space_before), a table's
# rows on that page (first_rows) and the title of the pages after
# (cont_title).  `a` a map of arguments (a report's page.rtf_tables, or one
# content's place in a report of several); only these kept, and only when
# not a new page (the default, said by nothing).
.page_flow_args <- function(a) {
  a <- a[intersect(c("page_break", "space_before", "first_rows", "cont_title"), names(a))]
  if (!isFALSE(a$page_break)) a$page_break <- NULL
  if (!isFALSE(a$page_break) || identical(as.integer(a$space_before), 0L)) a$space_before <- NULL
  a
}

# A font as rtfreporter takes it (its Fonts per script): one family, or a
# family per script slot (latin, east_asian, complex, hansi) -- YAML's map
# a named character vector; a font table's entries each so; font_lang the
# same, a language per slot.  NULL stays NULL.
.font_slots_value <- function(x) {
  if (is.null(x) || !length(x)) return(NULL)
  if (is.list(x) && !is.null(names(x))) return(unlist(x))
  x
}
.font_table_value <- function(ft) {
  if (is.null(ft) || !length(ft) || !is.list(ft)) return(ft)
  lapply(ft, function(f) {
    if (is.list(f) && !is.null(f$name)) f$name <- .font_slots_value(f$name)
    f
  })
}

# a function's arguments as page: says them: a map, unset ones gone
# The report's own values for the bands' tokens besides its id and label:
# its title (`label:`) and its analysis set's label (data.yml's), so that
# a study header printing {OUTPUT_TITLE} / {OUTPUT_POPULATION} shows them
# without the report's `tokens:` (#518)
.page_own_tokens <- function(output, study = NULL) {
  own <- list()
  lab <- output$label
  if (is.character(lab) && length(lab) == 1L && !is.na(lab) && nzchar(lab)) own$OUTPUT_TITLE <- lab
  # (the report's analysis set as its data says it, .report_set(): a
  # template report read as written, its set argument; P8: the one set its
  # merged data rows carry -- two or more distinct sets give no value, the
  # report writes `tokens:`, canon 12-01 :533)
  pop <- if (length(.rows_sets(.data_rows(output))) > 1L) NA_character_ else .report_set(output, study$dir)
  if (is.character(pop) && length(pop) == 1L && !is.na(pop) && nzchar(pop)) {
    def <- Filter(function(p) identical(p$id, pop), study$data$populations %||% list())
    pl <- if (length(def)) def[[1L]]$label
    own$OUTPUT_POPULATION <- if (is.character(pl) && length(pl) == 1L && nzchar(pl)) pl else pop
  }
  own
}

# Whether a resolved report's page prints {OUTPUT_TITLE} and the report has no
# title to give it: .page_tokens() then gives the token "" and the title
# vanishes without a word.  The program says so (record_report(untitled =
# TRUE)) and the official run warns.  FALSE for a page that does not print
# {OUTPUT_TITLE}, and for a report whose label or `tokens:` gives it.
.output_untitled <- function(output, study = NULL) {
  if (!isTRUE(attr(output, "resolved")) && !is.null(study)) output <- tfl_resolve_output(output, study)
  pg <- output$page %||% list()
  used <- unlist(lapply(c("header", "footer", "titles", "footnotes"), function(s) unlist(.page_args(pg[[s]]))))
  if (!any(grepl("{OUTPUT_TITLE}", as.character(used), fixed = TRUE))) return(FALSE)
  # (the report's own `titles:` print a text, not only tokens: the reader has
  # a title, so no warning)
  own <- as.character(unlist(.page_args(pg[["titles"]])))
  own <- trimws(gsub("\\{[A-Z][A-Z0-9_]*\\}", "", own[!is.na(own)]))
  if (any(nzchar(own))) return(FALSE)
  tk <- .page_args(output$tokens)
  v <- if ("OUTPUT_TITLE" %in% names(tk)) as.character(tk[["OUTPUT_TITLE"]]) else
    .page_own_tokens(output, study)$OUTPUT_TITLE
  !(is.character(v) && length(v) == 1L && !is.na(v) && nzchar(v))
}

# The output tokens a page's header and titles print ({OUTPUT_LABEL},
# {OUTPUT_TITLE}, {OUTPUT_POPULATION}): a study header that prints them
# makes a report's own `page: titles` print the titles twice (#518)
.page_output_tokens_used <- function(pg) {
  used <- unlist(lapply(c("header", "titles"), function(s) unlist(.page_args(pg[[s]]))))
  used <- unique(unlist(regmatches(as.character(used),
                                   gregexpr("(?<=\\{)[A-Z][A-Z0-9_]*(?=\\})", as.character(used), perl = TRUE))))
  intersect(c("OUTPUT_LABEL", "OUTPUT_TITLE", "OUTPUT_POPULATION"), used)
}

.page_args <- function(m) {
  if (is.null(m) || inherits(m, "tfl_unset") || !length(m)) return(list())
  Filter(function(v) !inherits(v, "tfl_unset") && !is.null(v), m)
}

# a figure's size as page: has it: twips back to inches, a word (fit) as is
.page_twips_in <- function(v) {
  if (is.null(v)) return(NULL)
  n <- suppressWarnings(as.numeric(v))
  if (is.na(n)) v else n / 1440
}

# A figure's size on the page (inches): its rtfplot item's render_width /
# render_height (a number, or fit: the page's body), else the page's
# rtf_figures (twips), else the figure's own; `page` the report's page:
# (resolved), `lines` its titles' and footnotes' lines
.fig_image_size <- function(img, page, lines = 0L, native = c(6.5, 4.5)) {
  fa <- .page_args(page$rtf_figures)
  pg <- c(.page_args(page$rtf_page), .page_style(page))
  r <- list(figure_width_in = img$render_width %||% .page_twips_in(fa$width_twips),
            figure_height_in = img$render_height %||% .page_twips_in(fa$height_twips))
  .fig_page_size(r, pg, lines, native)
}

# ... as the report places it: a size that fills the page leaves room for the
# page's other lines, the long ones as they wrap
.fig_report_size <- function(img, page, tokens, native = c(6.5, 4.5)) {
  band <- function(b) .page_band(page, b, tokens)
  running <- length(band("header")) + length(band("footer"))
  .fig_image_size(img, page, function(w) .fig_fit_lines(band("titles"), band("footnotes"), page, running, w),
                  native)
}

# the report's entry of the study's TOC
.page_toc_entry <- function(study, id) {
  for (e in study$toc$outputs %||% list()) if (identical(e$id, id)) return(e)
  list()
}

# The report's tokens, as rtf_document() takes them: the report's `tokens:`
# (`tokens`, the resolved report's `$tokens`), then the report's own
# (OUTPUT_ID, OUTPUT_LABEL) when its lines say them -- as .ard_spec_tokens()
# gives them from the tokens sheet.
.page_tokens <- function(tokens, pg, id, kind, own = list()) {
  tk <- .page_args(tokens)
  out <- lapply(tk, function(v) if (is.na(v)) "" else as.character(v))
  used <- unlist(lapply(c("header", "footer", "titles", "footnotes"), function(s)
    unlist(.page_args(pg[[s]]))))
  used <- unique(unlist(regmatches(used, gregexpr("(?<=\\{)[A-Z][A-Z0-9_]*(?=\\})", used,
                                                  perl = TRUE))))
  want <- intersect(.ard_spec_output_tokens, used)
  if (length(want)) {
    words <- .ard_spec_kind_words
    for (k in names(words)) {
      w <- out[[paste0("OUTPUT_KIND_", toupper(k))]]
      if (!is.null(w) && nzchar(w)) words[[k]] <- w
    }
    own <- c(list(OUTPUT_ID = if (is.na(id)) "" else id,
                  OUTPUT_LABEL = .ard_spec_output_label(id, kind, words)), own)
    for (k in setdiff(want, names(out))) out[[k]] <- own[[k]] %||% ""
    mine <- intersect(.ard_spec_output_tokens, names(out))
    out <- out[c(setdiff(names(out), mine), mine)]
  }
  if (!length(out)) return(NULL)
  out
}

# The tokens a resolved page's bands say that have no value: one row a token
# and line -- `token`, `band`, `line`.  `tokens`, the resolved report's.  A token is `{NAME}` in a line of the
# page's header, footer, titles or footnotes with NAME upper case (a letter,
# then letters, digits or _): the cells of a table (`{N}`, `{mean}`, `{n}`
# of plan_cells and a column header) are not in these bands, and rtfreporter's
# own tokens (`{PAGE}`, `{PROGRAM}` ... .ard_spec_rtf_tokens; `{DATETIME:fmt}`
# has a `:`) and the report's own (OUTPUT_*, .ard_spec_output_tokens) are
# values, and so are `extra`, the columns the report pages on (rtfreporter
# fills `{<column>}` with each page's value: .report_page_value_cols()).
# `''` is a value.
.page_missing_tokens <- function(pg, tokens, extra = character()) {
  have <- c(names(.page_args(tokens)), .rtf_own_tokens(), .ard_spec_output_tokens, extra)
  rx <- "(?<=\\{)[A-Z][A-Z0-9_]*(?=\\})"
  out <- list()
  for (band in c("header", "footer", "titles", "footnotes")) {
    m <- .page_args(pg[[band]])
    for (ln in names(m)) {
      txt <- as.character(unlist(.page_args(m[[ln]])))
      txt <- txt[!is.na(txt)]
      tok <- unique(unlist(regmatches(txt, gregexpr(rx, txt, perl = TRUE))))
      for (t in setdiff(tok, have)) out[[length(out) + 1L]] <- data.frame(
        token = t, band = band, line = ln, stringsAsFactors = FALSE)
    }
  }
  if (!length(out)) return(data.frame(token = character(), band = character(),
                                      line = character(), stringsAsFactors = FALSE))
  do.call(rbind, out)
}

# The columns a resolved report pages on: rtfreporter fills `{<column>}` of a
# title, footnote, header or footer with the page's value of each (the "Page
# values" of rtf_tables()).  They are the values of the content's arguments
# whose schema entry says `page_value: true` (plan_paginate_group's `col`,
# plan_paginate_rows's `page_by`, inst/spec/schema.yml): the rule is in the
# definitions, not here.
.report_page_value_cols <- function(output) {
  cols <- character()
  walk <- function(items) {
    if (inherits(items, "tfl_r") || !is.list(items)) return(items)
    for (it in items) {
      fn <- .schema_fn_name(as.character(it$fn %||% ""))
      for (a in .schema_page_value_args(fn)) cols <<- c(cols, as.character(unlist(it$args[[a]])))
    }
    items
  }
  .cards_apply(output$content, output$kind, walk)
  unique(cols[!is.na(cols) & nzchar(cols)])
}

# The tokens `{NAME}` the page's bands (`pg`) print
.page_tokens_printed <- function(pg) {
  txt <- unlist(lapply(c("header", "footer", "titles", "footnotes"), function(band) {
    m <- .page_args(pg[[band]])
    unlist(lapply(m, function(ln) as.character(unlist(.page_args(ln)))))
  }))
  txt <- txt[!is.na(txt)]
  unique(unlist(regmatches(txt, gregexpr("(?<=\\{)[A-Z][A-Z0-9_]*(?=\\})", txt, perl = TRUE))))
}

# A resolved report (`ro`) whose page prints COMPANY with the value the series
# gives as a sample (its options.yml `tokens:`: Sample Pharma in tflspec_v1):
# the study gave none of its own.  A warning, SR1369 (K29); the series' own
# default is what it is compared with.  (Not STATUS: its sample word, DRAFT,
# is what a real study prints until it is final.)
.page_sample_token_rows <- function(ro, study, id) {
  dflt <- .page_args(study$series_tokens)
  have <- .page_args(ro$tokens)
  out <- .check_rows()
  for (tk in intersect("COMPANY", .page_tokens_printed(ro$page %||% list()))) {
    v <- as.character(unlist(have[[tk]]))[1L]
    d <- as.character(unlist(dflt[[tk]]))[1L]
    if (is.na(v) || is.na(d) || !identical(v, d)) next
    out <- rbind(out, .check_rows(rule = "K29",
      output_id = id, part = "page", item = paste0("{", tk, "}"), level = "warning",
      message = sprintf(paste0("{%s} prints \"%s\", the series' sample value. Give the real one in the ",
                               "study's spec/options.yml (`tokens:`), or in the report's `tokens:`."),
                        tk, v)))
  }
  out
}

# What to say of a token with no value (a row of .page_missing_tokens()), one
# line each; `id`, the report, when the line names it
.page_missing_text <- function(miss, id = NULL) {
  sprintf("{%s} has no value (%s line %s%s): give it in the report's `tokens:` (or `tokens =`), or under `tokens:` in study.yml or options.yml (`''` prints empty)",
          miss$token, miss$band, miss$line,
          if (is.null(id)) "" else paste0(" of report ", id))
}

# A band's lines in their order, each c(l =, c =, r =) as rtf_header() and
# rtf_titles() take them: a line its tokens leave empty is left out, a
# blank line is centred.
.page_band <- function(pg, band, tokens) {
  m <- .page_args(pg[[band]])
  if (!length(m)) return(NULL)
  m <- m[order(suppressWarnings(as.numeric(names(m))))]
  m <- lapply(m, .page_args)
  lines <- lapply(m, function(cells) {
    v <- c(l = cells$left %||% NA, c = cells$center %||% NA, r = cells$right %||% NA)
    v <- v[!is.na(v)]
    # (a written `\n` is a line break, as the finished RTF has it: .listing_label())
    v[] <- .listing_label(v)
    v
  })
  keep <- !vapply(lines, function(v) .ard_spec_empty_line(v, tokens), NA)
  if (!any(keep)) return(NULL)
  unname(Map(function(v, cells) .page_line(v, cells$row_height_twips, band),
             lines[keep], m[keep]))
}

# rtfreporter's mark of where a page's heading goes in the titles (a row of
# its own: rtf_text_tokens())
.page_heading_mark <- "{PAGE_HEADING}"

# A band's line as rtfreporter takes it: its cells, c(l = , c = , r = ) (a
# blank line centred); with a height of its own (`row_height_twips`, over
# the band's) a row list -- a title's list(text = , align = ,
# row_height_twips = ), a header's, footer's or footnote's list(columns = ,
# row_height_twips = ) (rtfreporter#125)
.page_line <- function(cells, height, band) {
  if (!length(cells)) cells <- c(c = "")
  # a title row that is only the mark of the page's heading ({PAGE_HEADING},
  # rtfreporter's) is written as the row list, its alignment in `align`:
  # rtfreporter reads the mark in a row's text, which a named c(l = ) is not
  if (identical(band, "titles") && length(cells) == 1L &&
      identical(unname(cells[[1L]]), .page_heading_mark)) {
    return(c(list(text = .page_heading_mark,
                  align = c(l = "left", c = "center", r = "right")[[names(cells)]]),
             if (length(height) && !is.na(height)) list(row_height_twips = as.integer(height))))
  }
  if (!length(height) || is.na(height)) return(cells)
  h <- as.integer(height)
  if (!identical(band, "titles")) return(list(columns = cells, row_height_twips = h))
  if (length(cells) > 1L) {
    .ard_stop(sprintf(paste("a title line with a height of its own has one text (left, center or",
                            "right); this one has %s."), paste(names(cells), collapse = ", ")))
  }
  list(text = unname(cells[[1L]]),
       align = c(l = "left", c = "center", r = "right")[[names(cells)]],
       row_height_twips = h)
}

# A page's name prints in one place: where the content says (`heading_at`,
# a template's "title").  The page style's word for the other place
# (`auto_section: true`) is for the reports whose content says none
.page_name_once <- function(ta, content) {
  at <- .content_heading_at(content)
  if ("title" %in% at && !"section" %in% at && isTRUE(ta[["auto_section"]])) ta[["auto_section"]] <- NULL
  if ("section" %in% at && !"title" %in% at && isTRUE(ta[["auto_title"]])) ta[["auto_title"]] <- NULL
  ta
}
.content_heading_at <- function(x) {
  if (!is.list(x)) return(NULL)
  at <- x[["heading_at"]]
  c(if (is.character(at)) at, unlist(lapply(unname(x), .content_heading_at)))
}
