#' tflspec functions tflplanner uses
#'
#' The AI kit, which moves to tflplanner, and tflplanner's study review (the
#' rules against the study's data and its ARD run) call these tflspec
#' functions (and read these objects).  They are internal: their names and
#' arguments may change at any time, and no one else should use them.  The
#' list will get shorter.
#'
#' @name tflspec-for-tflplanner
#' @aliases .adam_meta_used .adata_chain .adata_dataset .adata_of .adata_pop
#'   .adata_subjects_in_default
#'   .ai_asm_write .ai_assumption_value .ai_confirm_rows .ai_facts_series
#'   .ai_folder_assumptions .ai_half_width .ai_has_widths .ai_id_key
#'   .ai_id_regex .ai_id_type .ai_is_ja .ai_listing_widths_set .ai_one_line
#'   .ai_paths_from_ai .ai_read_adam .ai_spec_settings .ai_table_widths
#'   .ai_widths_again .ai_widths_assumptions .ai_widths_on_read
#'   .ai_widths_print .ai_widths_read .ai_widths_remember .ai_widths_unset
#'   .ai_write_text .analysis_items .ard_need .ard_read_problems .ard_read_vars
#'   .ard_spec_shaped .ard_spec_split .ard_stop .arg_type_problem .arrange_re
#'   .bar_names .call_once_close .call_once_open .calls_helper .ch_frame
#'   .ch_lines .check_copied_files .check_rel_path .cl_is_ref .cl_ref_from_cell
#'   .content_parts .content_to_check
#'   .conv_is_tpl_spec .csv_read .csv_write .data_file_must_exist .data_items
#'   .define_vl_empty .derive_names .fig_pkg_env .fig_strip_library .file_safe
#'   .is_map .is_part .is_r .items_by_row .join_names .levels_reads
#'   .listing_args .listing_data_of .listing_row .method_kind .method_variables .na_or .na_scalar
#'   .old_form_text .output_from_list .outputs_dir .own_content_data
#'   .page_config_flat .page_known .page_output_tokens_used .parts_objects
#'   .pop_unknown_text .population_flags .report_codelists .report_fold_series
#'   .report_set .review_ard_sheets .review_empty .review_finish .review_flat
#'   .review_kind_names .review_levels .review_rows .review_source
#'   .review_templates .rounding_default .rounding_lines .row_note .rv
#'   .schema_formals .schema_split .series_spec_file .series_style_below
#'   .series_template_file .series_template_rows .series_templates
#'   .series_templates_dir .shell_code_of .spec_dir .spec_kind_sheets
#'   .spec_version .split_bar .study_file .study_files .study_part_file
#'   .study_path .study_rounding_option .study_series_root .study_set_ids
#'   .study_spec_or_null .style_def_page .style_series_default .subject_data
#'   .subject_key .table_spec_problems .then_made .toc_fields .tpl_args_placed
#'   .tpl_changed_args .tpl_is_file_name .tpl_is_style_name .tpl_set_arg
#'   .tpl_source_in .tpl_spec_in .tpl_spec_of .yaml_flow_tags .yaml_handlers
#'   .yaml_out_handlers .yaml_read .yaml_read_file .yaml_write pp_shape_names
#'   .where_in .where_to_map .where_to_r
#' @section .ch_frame() and .ch_lines():
#' A column header's cells, and the line each cell stands on, for a header card
#' that locks lines by the rule of `col_header`'s check.
#' `.ch_frame(cells)`: `cells` is a list of cell maps (`line`, `cols`, `span`,
#' `text`, and `align`, `bold`, `border_top`, `border_bottom` when set), as a
#' template or a report writes them (a plan_col_header()'s `header`), or such
#' a data frame; the value is a data frame of those eight text columns, `NA`
#' where a cell sets none.
#' `.ch_lines(frame, keys, must = character())`: `frame` is that data frame;
#' `keys` the table's column variables as a character vector, the outermost
#' first (a plan's column variables, `table_plan(cols = )` in order); `must`
#' the columns a cell has to sit on (the risk difference's, `"risk_diff"`),
#' none by default.  The value is a data frame (`line`, `variable`): a row for
#' each key (or `must` column) a cell of the line names, by a span of its
#' name or `{col}` / `{col1}` in the text; one row with `NA` for a line that
#' names none.
#' @section .where_to_r() and .where_to_map():
#' A condition written as a map of variable and value (`{AESER: Y}`,
#' `{AESEV: [MODERATE, SEVERE]}`, `~` a blank) and the R it says.
#' `.where_to_r(map)`: `map` a named list (the YAML map as read: a text, a
#' number, a list of them, NULL for `~`); the value is the R condition as one
#' text, the variables joined with `&`; an error with the way to write it for
#' what a map may not hold.  `.where_to_map(r)`: `r` a condition as R text;
#' the value is the map it says, or NULL when it does not fit one (a range,
#' "not", an "or" across variables, a function, one variable twice).  It reads
#' the blank forms `is.na(X) | X == ""` and `X %in% c("Y", NA, "")`.  A map
#' made into R and back is the same map (a "007" stays text, 1 a number).
#' `.where_in(w)`: a data row's `where` as the file writes it (a map, a list of
#' maps and `!r` texts, one `!r`) as the report holds it: the condition as R, with
#' the form it was written in beside it, so that the file is written again as a map
#' while the R is the one the map says; a changed condition is a new value and has no form.
#' @keywords internal
#' @rawNamespace export(.adam_meta_used)
#' @rawNamespace export(.adata_chain)
#' @rawNamespace export(.adata_dataset)
#' @rawNamespace export(.adata_of)
#' @rawNamespace export(.adata_pop)
#' @rawNamespace export(.ai_asm_write)
#' @rawNamespace export(.ai_assumption_value)
#' @rawNamespace export(.ai_confirm_rows)
#' @rawNamespace export(.ai_facts_series)
#' @rawNamespace export(.ai_folder_assumptions)
#' @rawNamespace export(.ai_half_width)
#' @rawNamespace export(.ai_has_widths)
#' @rawNamespace export(.ai_id_key)
#' @rawNamespace export(.ai_id_regex)
#' @rawNamespace export(.ai_id_type)
#' @rawNamespace export(.ai_is_ja)
#' @rawNamespace export(.ai_listing_widths_set)
#' @rawNamespace export(.ai_one_line)
#' @rawNamespace export(.ai_paths_from_ai)
#' @rawNamespace export(.ai_read_adam)
#' @rawNamespace export(.ai_spec_settings)
#' @rawNamespace export(.ai_table_widths)
#' @rawNamespace export(.ai_widths_again)
#' @rawNamespace export(.ai_widths_assumptions)
#' @rawNamespace export(.ai_widths_on_read)
#' @rawNamespace export(.ai_widths_print)
#' @rawNamespace export(.ai_widths_read)
#' @rawNamespace export(.ai_widths_remember)
#' @rawNamespace export(.ai_widths_unset)
#' @rawNamespace export(.ai_write_text)
#' @rawNamespace export(.analysis_items)
#' @rawNamespace export(.ard_need)
#' @rawNamespace export(.ard_read_problems)
#' @rawNamespace export(.ard_read_vars)
#' @rawNamespace export(.ard_spec_shaped)
#' @rawNamespace export(.ard_spec_split)
#' @rawNamespace export(.ard_stop)
#' @rawNamespace export(.arg_type_problem)
#' @rawNamespace export(.arrange_re)
#' @rawNamespace export(.bar_names)
#' @rawNamespace export(.call_once_close)
#' @rawNamespace export(.call_once_open)
#' @rawNamespace export(.calls_helper)
#' @rawNamespace export(.ch_frame)
#' @rawNamespace export(.ch_lines)
#' @rawNamespace export(.check_copied_files)
#' @rawNamespace export(.check_rel_path)
#' @rawNamespace export(.cl_is_ref)
#' @rawNamespace export(.cl_ref_from_cell)
#' @rawNamespace export(.content_parts)
#' @rawNamespace export(.content_to_check)
#' @rawNamespace export(.conv_is_tpl_spec)
#' @rawNamespace export(.csv_read)
#' @rawNamespace export(.csv_write)
#' @rawNamespace export(.data_file_must_exist)
#' @rawNamespace export(.data_items)
#' @rawNamespace export(.define_vl_empty)
#' @rawNamespace export(.derive_names)
#' @rawNamespace export(.fig_pkg_env)
#' @rawNamespace export(.fig_strip_library)
#' @rawNamespace export(.file_safe)
#' @rawNamespace export(.is_map)
#' @rawNamespace export(.is_part)
#' @rawNamespace export(.is_r)
#' @rawNamespace export(.items_by_row)
#' @rawNamespace export(.join_names)
#' @rawNamespace export(.levels_reads)
#' @rawNamespace export(.listing_args)
#' @rawNamespace export(.listing_row)
#' @rawNamespace export(.listing_data_of)
#' @rawNamespace export(.method_kind)
#' @rawNamespace export(.method_variables)
#' @rawNamespace export(.na_or)
#' @rawNamespace export(.na_scalar)
#' @rawNamespace export(.old_form_text)
#' @rawNamespace export(.output_from_list)
#' @rawNamespace export(.outputs_dir)
#' @rawNamespace export(.own_content_data)
#' @rawNamespace export(.page_config_flat)
#' @rawNamespace export(.page_known)
#' @rawNamespace export(.page_output_tokens_used)
#' @rawNamespace export(.parts_objects)
#' @rawNamespace export(.pop_unknown_text)
#' @rawNamespace export(.population_flags)
#' @rawNamespace export(.report_codelists)
#' @rawNamespace export(.report_fold_series)
#' @rawNamespace export(.report_set)
#' @rawNamespace export(.review_ard_sheets)
#' @rawNamespace export(.review_empty)
#' @rawNamespace export(.review_finish)
#' @rawNamespace export(.review_flat)
#' @rawNamespace export(.review_kind_names)
#' @rawNamespace export(.review_levels)
#' @rawNamespace export(.review_rows)
#' @rawNamespace export(.review_source)
#' @rawNamespace export(.review_templates)
#' @rawNamespace export(.rounding_default)
#' @rawNamespace export(.rounding_lines)
#' @rawNamespace export(.row_note)
#' @rawNamespace export(.rv)
#' @rawNamespace export(.schema_formals)
#' @rawNamespace export(.schema_split)
#' @rawNamespace export(.series_spec_file)
#' @rawNamespace export(.series_style_below)
#' @rawNamespace export(.series_template_file)
#' @rawNamespace export(.series_template_rows)
#' @rawNamespace export(.series_templates)
#' @rawNamespace export(.series_templates_dir)
#' @rawNamespace export(.shell_code_of)
#' @rawNamespace export(.spec_dir)
#' @rawNamespace export(.spec_kind_sheets)
#' @rawNamespace export(.spec_version)
#' @rawNamespace export(.split_bar)
#' @rawNamespace export(.study_file)
#' @rawNamespace export(.study_files)
#' @rawNamespace export(.study_part_file)
#' @rawNamespace export(.study_path)
#' @rawNamespace export(.study_rounding_option)
#' @rawNamespace export(.study_series_root)
#' @rawNamespace export(.study_set_ids)
#' @rawNamespace export(.study_spec_or_null)
#' @rawNamespace export(.style_def_page)
#' @rawNamespace export(.style_series_default)
#' @rawNamespace export(.subject_data)
#' @rawNamespace export(.adata_subjects_in_default)
#' @rawNamespace export(.subject_key)
#' @rawNamespace export(.table_spec_problems)
#' @rawNamespace export(.toc_fields)
#' @rawNamespace export(.tpl_args_placed)
#' @rawNamespace export(.tpl_changed_args)
#' @rawNamespace export(.tpl_is_file_name)
#' @rawNamespace export(.tpl_is_style_name)
#' @rawNamespace export(.tpl_set_arg)
#' @rawNamespace export(.tpl_source_in)
#' @rawNamespace export(.tpl_spec_in)
#' @rawNamespace export(.then_made)
#' @rawNamespace export(.tpl_spec_of)
#' @rawNamespace export(.yaml_flow_tags)
#' @rawNamespace export(.where_in)
#' @rawNamespace export(.where_to_map)
#' @rawNamespace export(.where_to_r)
#' @rawNamespace export(.yaml_handlers)
#' @rawNamespace export(.yaml_out_handlers)
#' @rawNamespace export(.yaml_read)
#' @rawNamespace export(.yaml_read_file)
#' @rawNamespace export(.yaml_write)
#' @rawNamespace export(pp_shape_names)
NULL

# (its rule is .report_printed_titles(), R/combine_rtf.R: tflplanner#1208)
#' @section tfl_report_printed_titles():
#' One report's printed titles, for tflplanner: its AI check of the printed
#' titles (K05) and the combined RTF's table of contents
#' ([tfl_combine_rtf()]) read the same lines.  A character vector, one
#' element a line.
#'
#' * `fill = TRUE`: the lines as printed, as [tfl_combine_rtf()]'s TOC line
#'   reads them: the lines of the page's header or titles that print the
#'   report's own tokens (`{OUTPUT_LABEL}`, `{OUTPUT_TITLE}`,
#'   `{OUTPUT_POPULATION}`), their tokens filled (`"(Safety Population)"`),
#'   then the page's own `titles` lines; a line whose token is empty left
#'   out, a line given twice kept once.
#' * `fill = FALSE`: the bare values of the report's own tokens the page
#'   prints (`"Safety Population"`), in the order the page names them, then
#'   the page's own `titles` lines; none when the page prints none of the
#'   report's own tokens or the report cannot be resolved.
#'
#' Whether a study's header prints the titles at all (the AI kit's
#' `titles_in_header`) is the caller's to check.
#'
#' @param spec The study: its folder (the one with study.yml), or the study
#'   read with [tfl_read_study_spec()].
#' @param output_id The report's id, a single string.
#' @param fill `TRUE` (default) or `FALSE`: the lines with their tokens
#'   filled, or the tokens' bare values.
#' @rdname tflspec-for-tflplanner
#' @export
tfl_report_printed_titles <- function(spec, output_id, fill = TRUE) {
  fn <- "tfl_report_printed_titles()"
  if (!is.character(output_id) || length(output_id) != 1L || is.na(output_id) || !nzchar(output_id)) {
    .ard_stop(fn, ": `output_id` is a report's id, a single string.")
  }
  .printed_titles_fill_check(fn, fill)
  spec <- .printed_titles_spec(fn, spec)
  outs <- if (!is.null(spec$dir)) tfl_read_outputs(spec$dir) else list()
  o <- outs[[output_id]]
  if (is.null(o)) {
    .ard_stop(fn, ": the study has no report ", output_id, ".")
  }
  # (the titles read from the report's page and tokens, its content not
  # folded: .report_for_titles(), tflspec#1368)
  if (.call_once_open()) on.exit(.call_once_close(), add = TRUE)
  .printed_titles_of(o, spec, fill)
}

#' @section tfl_reports_printed_titles():
#' The printed titles of several reports, or of every report, in one call
#' (tflplanner's K05 over a study): the study's reports are read
#' once.  A named list, never simplified: its names the ids in
#' the order given (`output_ids = NULL`: every report, in
#' [tfl_read_outputs()]'s order), each element what
#' `tfl_report_printed_titles(spec, id, fill)` gives (`character()` when
#' the report prints none).  A report that fails (an id the study has not,
#' a report that cannot be read or fails even as read) stops no other: its
#' element is the condition, of class `tflspec_printed_titles_error`
#' (an `error`), its message naming the id.  The call stops only on a bad
#' `spec` or `fill`, or `output_ids` neither a character vector nor `NULL`.
#'
#' @param output_ids The reports' ids, a character vector; `NULL` (default)
#'   every report of the study.
#' @rdname tflspec-for-tflplanner
#' @export
tfl_reports_printed_titles <- function(spec, output_ids = NULL, fill = TRUE) {
  fn <- "tfl_reports_printed_titles()"
  if (!is.null(output_ids) && !is.character(output_ids)) {
    .ard_stop(fn, ": `output_ids` is a character vector of report ids, or NULL.")
  }
  .printed_titles_fill_check(fn, fill)
  spec <- .printed_titles_spec(fn, spec)
  # (one read of the study's reports: a file that cannot be read is left
  # out with tfl_read_outputs()'s warning, its report then not found)
  outs <- if (!is.null(spec$dir)) {
    tryCatch(tfl_read_outputs(spec$dir, skip_bad = TRUE), error = function(e) e)
  } else list()
  read_error <- if (inherits(outs, "error")) conditionMessage(outs)
  if (!is.null(read_error)) {
    outs <- list()
    if (is.null(output_ids)) {
      warning(fn, ": the study's reports cannot be read: ", read_error, call. = FALSE)
    }
  }
  ids <- output_ids %||% names(outs) %||% character()
  if (.call_once_open()) on.exit(.call_once_close(), add = TRUE)
  fail <- function(id, why) {
    structure(class = c("tflspec_printed_titles_error", "error", "condition"),
              list(message = paste0(fn, ": ", id, ": ", why), call = NULL, output_id = id))
  }
  res <- lapply(ids, function(id) {
    if (is.na(id) || !nzchar(id)) return(fail(id, "not a report id."))
    o <- if (is.null(read_error)) outs[[id]]
    if (is.null(o)) {
      return(fail(id, if (is.null(read_error)) "the study has no such report." else
        paste("the study's reports cannot be read:", read_error)))
    }
    tryCatch(.printed_titles_of(o, spec, fill),
             error = function(e) fail(id, conditionMessage(e)))
  })
  names(res) <- ids
  res
}

.printed_titles_fill_check <- function(fn, fill) {
  if (!is.logical(fill) || length(fill) != 1L || is.na(fill)) {
    .ard_stop(fn, ": `fill` is TRUE or FALSE.")
  }
  invisible()
}

.printed_titles_spec <- function(fn, spec) {
  if (is.character(spec) && length(spec) == 1L) spec <- tfl_read_study_spec(spec)
  if (!inherits(spec, "tfl_study_spec")) {
    .ard_stop(fn, ": `spec` is a study read with tfl_read_study_spec(), or its folder.")
  }
  spec
}

# One report's printed titles (`o` as read): tfl_report_printed_titles()'s
# and tfl_reports_printed_titles()'s rule
.printed_titles_of <- function(o, spec, fill) {
  if (fill) {
    # (as tfl_combine_rtf()'s TOC line: the report as read when it cannot
    # be resolved)
    ro <- .report_for_titles(o, spec)
    return(.report_printed_titles(ro %||% o, spec, resolved = !is.null(ro))$titles)
  }
  ro <- suppressWarnings(.report_for_titles(o, spec))
  if (is.null(ro)) return(character())
  pg <- ro$page %||% list()
  used <- .page_output_tokens_used(pg)
  if (!length(used)) return(character())
  tk <- tryCatch(tfl_report_tokens(ro, study = spec), error = function(e) character())
  v <- unname(as.character(tk[intersect(used, names(tk))]))
  own <- vapply(pg$titles %||% list(), function(l) {
    x <- unlist(l[intersect(c("left", "center", "right"), names(l))])
    trimws(paste(x[!is.na(x) & nzchar(x)], collapse = " "))
  }, "")
  c(v[nzchar(v)], unname(own))
}
