# The SPEC coverage table: every exported rtfreporter function and argument
# against what a tflspec SPEC (the YAML spec's content: and page:, the
# sheets' columns) can write.  Writes inst/dev/spec-coverage-rtfreporter.csv and the
# numbers for inst/dev/spec-coverage.md.
#
# Run from the tflspec folder, with rtfreporter@next and this tflspec
# installed:  Rscript dev/spec_coverage.R
#
# covered:
#   yes      a SPEC writes it: a content item checked by the schema
#            (inst/spec/schema.yml), or a page: argument the report code
#            passes on (R/spec_report.R), or a value tflspec fills itself
#   partial  it can be written, but not as the function's own argument (an
#            equivalent plan verb says it), or a content item the schema
#            does not know (no type check, no rank, no help)
#   no       a SPEC cannot write it
# A note starting "[helper]" is an API that is no SPEC item by design (an
# option, an inspection helper, a file assembler); the summary gives the
# percentage with and without them.

stopifnot(requireNamespace("rtfreporter"), requireNamespace("tflspec"))
`%||%` <- function(a, b) if (is.null(a)) b else a

ns <- getNamespaceExports("rtfreporter")
ns <- sort(ns[vapply(ns, function(f) is.function(getExportedValue("rtfreporter", f)), NA)])
sch <- tflspec::tfl_schema()
sch <- sch[vapply(sch, function(e) identical(e$package %||% "rtfreporter", "rtfreporter"), NA)]

# the page: functions (R/spec_report.R passes on the schema's arguments)
page_fns <- c("rtf_page", "rtf_style", "rtf_document", "rtf_tables",
              "rtf_figures", "rtf_titles", "rtf_footnotes", "rtf_header",
              "rtf_footer", "generate_rtfreport")
# arguments tflspec fills itself (the pipe, the page's lines, the study)
implicit <- list(
  rtf_document = c(page = "page.rtf_page",
                   style = "page.rtf_style (an old SPEC's page.rtf_default_format read into it)",
                   tokens = "page.tokens (+ OUTPUT_ID / OUTPUT_LABEL)",
                   file = "the study's RTF path (toc / settings)"),
  rtf_tables = c(doc = "the pipe", tables = "the content",
                 titles = "page.titles (contents: per object)",
                 footnotes = "page.footnotes (contents: per object)"),
  rtf_figures = c(doc = "the pipe", figures = "the content",
                  titles = "page.titles (contents: per object)",
                  footnotes = "page.footnotes (contents: per object)"),
  rtf_titles = c(doc = "the pipe", titles = "page.titles"),
  rtf_footnotes = c(doc = "the pipe", footnotes = "page.footnotes"),
  rtf_header = c(rows = "page.header lines"),
  rtf_footer = c(rows = "page.footer lines"),
  rtf_section = c(doc = "the pipe", header = "page.header / rtf_header",
                  footer = "page.footer / rtf_footer"),
  rtfplot = c(x = "the figure content", render_width = "rtf_figures / rtfplot item",
              render_height = "rtf_figures / rtfplot item",
              render_dpi = "rtf_figures / rtfplot item",
              png_device = "rtf_figures.png_device",
              align = "rtf_figures.align"),
  generate_rtfreport = c(doc = "the pipe", file_path = "the study's RTF path"),
  normalize_ard = c(x = "data: (the ARD)"),
  listing_col = c(),
  widen_ard = c())
# rtf_tables' look: said by the plan verbs (the plan's attributes are read)
via_plan <- c(
  border = "plan_style(border)", font = "plan_style(font)",
  row_height_twips = "plan_style", row_height_exact = "plan_style",
  header_row_height_twips = "plan_style", blank_row_height_twips = "plan_style",
  cell_padding_left_twips = "plan_style", cell_padding_right_twips = "plan_style",
  cell_valign = "plan_style", table_align = "plan_style", markup = "plan_style",
  blank_row_normalize = "plan_style", table_width_twips = "plan_style",
  table_width_pct = "plan_style", table_width_pct_of_writable = "plan_style",
  col_header = "plan_col_header", col_header_align = "plan_col_header",
  spanning_header = "plan_col_header(lines)", col_rel_width = "plan_columns(widths)",
  column_widths_twips = "plan_columns(widths)", row_title = "plan_columns(row_title)",
  blank_rows = "plan_blanks",
  style = "plan_style (rtf_table_style()'s fields: border_header ... underline)")
# rtf_tables(col_spec = ): the columns' look, by number; plan_cell_style()
# says it by name (its pages' col_spec)
via_plan <- c(via_plan, col_spec = "plan_cell_style(cols =)")
# rtf_table_style()'s fields: plan_style() takes each as its own argument
via_style <- c(names(formals(rtfreporter::rtf_table_style)))
# widen_ard()'s arguments: a SPEC writes the plan, whose plan_apply() builds
# widen_ard()'s argument list from the roles and the plan verbs
# (rtfreporter's .plan_spread_args(): the names never change), so each is
# said by the verb that owns it, not as widen_ard()'s own (since 2026-11-14)
via_widen <- c(x = "the pipe (table_plan(x))",
               cols = "table_plan(cols)", rows = "table_plan(rows)",
               label = "table_plan(label)", show_keys = "table_plan(show_keys)",
               stats = "plan_cells(stats)", value = "table_plan(value) / plan_cells(value)",
               cells = "plan_cells(...)", na = "plan_cells(na)", notes = "plan_cells(notes)",
               levels = "plan_levels(...)", labels = "plan_labels(...)",
               sort = "plan_sort(...)", sort_stat = "plan_sort(stat)",
               sep = "plan_columns(sep)", rounding = "plan_digits(rounding)",
               stat_groups = "plan_stat_groups(...)", compare = "plan_compare(...)",
               filter = "plan_filter(...)")
# The other functions plan_apply() calls with the plan verbs' values
# (rtfreporter's ?plan_verbs, "Where each argument goes": the verbs keep
# the names of the function that does the job), since 2026-11-15.  Each
# such argument is said by its verb, not as the function's own: partial,
# as widen_ard()'s.  `x` / `data` is the table plan_apply() builds; the
# generics' `...` are their methods' arguments, which the verb names.
via_verbs <- list(
  listing_spec = c(cols = "plan_listing(...)", type = "plan_listing(type)",
                   sep = "plan_listing(sep)", spacer = "plan_listing(spacer)",
                   spacer_rel_width = "plan_listing(spacer_rel_width)",
                   layout = "plan_listing(layout)", wrap = "plan_listing(wrap)",
                   align = "plan_listing(align)", record = "plan_listing(record)",
                   blank_row = "plan_blanks(where = \"records\" / \"none\")",
                   blank_row_first = "plan_blanks(first)"),
  set_blank_rows = c(data = "the table plan_apply() builds", blank_rows = "plan_blanks(where)",
                     blank_row_first = "plan_blanks(first)", blank_row_end = "plan_blanks(last)"),
  stub_cols = c(data = "the table plan_apply() builds", vars = "plan_stub(vars)",
                label = "plan_stub(name)", indent = "plan_stub(indent)",
                group_summary = "plan_stub(group_summary)"),
  stub_spec = c(vars = "plan_stub(vars, before = FALSE)", label = "plan_stub(name)",
                indent = "plan_stub(indent)", group_summary = "plan_stub(group_summary)"),
  rtftable = c(data = "the table plan_apply() builds",
               col_header = "plan_col_header(header)",
               col_header_align = "plan_col_header(col_header_align)",
               col_spec = "plan_cell_style(cols =)", row_title = "plan_columns(row_title)",
               border = "plan_style(border)", blank_rows = "plan_blanks(where)",
               style = "plan_style (rtf_table_style()'s fields)",
               col_rel_width = "plan_columns(widths)",
               column_widths_twips = "plan_columns(column_widths_twips)",
               cell_styles = "plan_cell_style(where =)"),
  as_rtftables = c(x = "the table plan_apply() builds",
                   ... = paste("plan_paginate_group(), plan_paginate_rows(), plan_row_group(),",
                               "plan_hide(), plan_blanks(), plan_sort(), plan_columns(auto_width,",
                               "cell_format), plan_col_header(header_sep), plan_style()")),
  paginate_cols = c(x = "the table plan_apply() builds",
                    ... = "plan_paginate_cols(at, cut_by, every, keep, col_header, fit ...)"),
  set_decimal_split = c(x = "the table plan_apply() builds", ... = "plan_columns(decimal)"),
  set_col_header = c(x = "the table plan_apply() builds",
                     ... = "plan_col_header(header / lines, values)"),
  style_header = c(x = "the table plan_apply() builds",
                   ... = "plan_cell_style(header = TRUE, row, cols, bold ...)"),
  style_cols = c(x = "the table plan_apply() builds",
                 ... = "plan_cell_style(cols, bold, align, color ...)"),
  style_zone = c(x = "the table plan_apply() builds",
                 ... = "plan_style(border, border_header ... border_group)"))
# rtftable()'s look: plan_style()'s arguments of the same name
via_verbs$rtftable <- c(via_verbs$rtftable, local({
  same <- setdiff(intersect(names(formals(rtfreporter::rtftable)),
                            names(formals(rtfreporter::plan_style))),
                  names(via_verbs$rtftable))
  stats::setNames(paste0("plan_style(", same, ")"), same)
}))
# the program a report says it was written by: rtf_document(program =,
# program_fallback =), which tflspec fills (generate_rtfreport()'s are the
# same value given at the end)
via_doc <- c(program = "rtf_document(program =)",
             program_fallback = "rtf_document(program_fallback =)")
# deprecated and superseded arguments: no SPEC item by design
deprecated <- c(rtf_tables.read_gt = "deprecated: as_rtftables() reads a gt table",
                rtf_section.secinfo = "superseded by header = / footer =",
                generate_rtfreport.report = "superseded by doc",
                rtf_document.default_format = "deprecated: style = rtf_style() (page.rtf_style)",
                rtf_style.... = "not an argument: rtf_style() takes no other (an error)")
# rtf_tables()' table-format arguments, which copy rtftable()'s: deprecated
# in rtfreporter 0.8.x, removed in 0.9.0 (the plan verbs say them)
fmt_args <- get0(".rtf_tables_fmt_args", asNamespace("rtfreporter"), ifnotfound = character())
fmt_args <- setdiff(fmt_args, "read_gt")
deprecated[paste0("rtf_tables.", fmt_args)] <- paste(
  "deprecated in rtfreporter 0.8.x (removed in 0.9.0): the table's own, its plan's")
# rtfreporter's deprecated exports (removed in 0.9.0; its own API measure
# leaves them out): no SPEC item by design
dep_fns <- get0(".deprecated_exports", asNamespace("rtfreporter"), ifnotfound = character())
# APIs that are no SPEC item by design
helper <- c(
  rtfreporter_ai_manual = "AI manual", rtfreporter_options = "package options",
  rtfreporter_reset_defaults = "package options", rtf_config = "package options",
  list_ard_keys = "inspection", plan_header_tokens = "inspection",
  plan_n_candidates = "inspection", plan_template = "writes a plan skeleton",
  text_width_in = "measurement", listing_disp_width = "measurement",
  listing_code = "writes code", listing_wrap_code = "writes code",
  assemble_rtf = "file assembly", assemble_files = "file assembly",
  assemble_toc = "file assembly", assemble_spec = "file assembly",
  assemble_from_spec = "file assembly", assemble_folder = "file assembly",
  toc_heading = "file assembly", toc_entry = "file assembly",
  rtf_replace_text = "post-processing of a file", rtf_text_tokens = "inspection",
  rtfreporter_validation_kit = "validation kit",
  plan_apply = "runs the plan: rtf_tables() takes the plan itself")
out_of_scope <- c(plan_layers = "plan_layer / table_plan layers: designed in another session")

rows <- list()
add <- function(fn, arg, cov, where, note = "") {
  rows[[length(rows) + 1L]] <<- data.frame(package = "rtfreporter", `function` = fn,
                                           argument = arg, covered = cov,
                                           where = where, note = note, check.names = FALSE)
}
data_args <- c("x", "plan", ".plan", "data", "doc")
for (fn in ns) {
  f <- formals(getExportedValue("rtfreporter", fn))
  args <- names(f)
  if (!length(args)) args <- "(none)"
  e <- sch[[fn]]
  imp <- implicit[[fn]] %||% character()
  for (a in args) {
    if (fn %in% dep_fns) {
      add(fn, a, "no", "", "[helper] deprecated in rtfreporter (removed in 0.9.0)")
    } else if (fn %in% names(helper)) {
      add(fn, a, "no", "", paste("[helper]", helper[[fn]]))
    } else if (fn %in% names(out_of_scope)) {
      add(fn, a, "no", "", paste("[out of scope]", out_of_scope[[fn]]))
    } else if (a %in% names(imp)) {
      add(fn, a, "yes", imp[[a]], "filled by tflspec")
    } else if (fn %in% page_fns) {
      if (fn == "rtf_document" && a == "watermark" &&
          !grepl("rtf_watermark", e$args$watermark$type %||% "", fixed = TRUE)) {
        add(fn, a, "partial", "page.rtf_document.watermark", "a word only: no rtf_watermark() look")
      } else if (!is.null(e) && a %in% names(e$args)) {
        add(fn, a, "yes", paste0("page.", fn, ".", a), "schema.yml; R/spec_report.R")
      } else if (paste(fn, a, sep = ".") %in% names(deprecated)) {
        add(fn, a, "no", "", paste("[helper]", deprecated[[paste(fn, a, sep = ".")]]))
      } else if (fn == "rtf_tables" && a %in% names(via_plan)) {
        add(fn, a, "partial", paste0("content: ", via_plan[[a]]), "said by the plan verb, not page.rtf_tables")
      } else if (fn == "generate_rtfreport" && a %in% names(via_doc)) {
        add(fn, a, "partial", via_doc[[a]], "said by rtf_document(), which tflspec fills")
      } else {
        add(fn, a, "no", "", "page: does not pass it on")
      }
    } else if (!is.null(e)) {
      where <- if (fn %in% c("rtf_border", "rtf_border_line", "rtf_col_header", "listing_col", "cell_rows", "rtf_watermark",
                        "blank_rows_by_change", "blank_rows_by_rule"))
        paste0("{fn: ", fn, "} value") else paste0("content: ", fn)
      if (a %in% data_args) add(fn, a, "yes", "the pipe", "")
      else if (a == "..." && !is.null(e$dots)) add(fn, a, "yes", where, "schema dots grammar")
      else if (a %in% names(e$args)) add(fn, a, "yes", where, "schema.yml type")
      else add(fn, a, "yes", where, "formals pass through (no schema type)")
    } else if (fn == "rtf_table_style" && a %in% via_style) {
      add(fn, a, "partial", paste0("content: plan_style(", a, ")"),
          "said by plan_style()'s own argument, not an rtf_table_style() value")
    } else if (fn == "widen_ard" && a %in% names(via_widen)) {
      add(fn, a, "partial", paste0("content: ", via_widen[[a]]),
          "said by table_plan() / the plan verb that owns it; plan_apply() calls widen_ard() with it")
    } else if (a %in% names(via_verbs[[fn]])) {
      add(fn, a, "partial", paste0("content: ", via_verbs[[fn]][[a]]),
          "said by the plan verb that owns it; plan_apply() calls the function with it")
    } else if (paste(fn, a, sep = ".") %in% names(deprecated)) {
      add(fn, a, "no", "", paste("[helper]", deprecated[[paste(fn, a, sep = ".")]]))
    } else if (grepl("^plan_", fn)) {
      add(fn, a, "partial", paste0("content: ", fn),
          "runs as a content item, but schema.yml has no entry (no check, rank or help)")
    } else if (fn %in% names(implicit)) {
      add(fn, a, "no", "", "tflspec calls it, this argument is not said")
    } else {
      add(fn, a, "no", "", "lower-level API: a SPEC cannot call it")
    }
  }
}
cov <- do.call(rbind, rows)
utils::write.csv(cov, "inst/dev/spec-coverage-rtfreporter.csv", row.names = FALSE, na = "")

pct <- function(d) {
  w <- c(yes = 1, partial = 0.5, no = 0)
  sprintf("%.1f%% (yes %d, partial %d, no %d of %d)", 100 * mean(w[d$covered]),
          sum(d$covered == "yes"), sum(d$covered == "partial"), sum(d$covered == "no"), nrow(d))
}
spec <- cov[!startsWith(cov$note, "[helper]"), ]
cat("all arguments:      ", pct(cov), "\n")
cat("SPEC-relevant:      ", pct(spec), "\n")
fns <- tapply(cov$covered, cov$`function`, function(v) if (all(v == "no")) "no" else if (all(v == "yes")) "yes" else "partial")
cat("functions:          ", paste(names(table(fns)), table(fns), collapse = ", "), "\n")
