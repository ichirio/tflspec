# Moved out of R/quick-common.R (attic; not built into the package).

pp_q_data_expr <- function(data) {
  expr <- .ctx("data_expr") %or% .option_default("tflspec.data_expr")
  gsub("{ds}", pp_ds_name(data), gsub("{DS}", data, expr, fixed = TRUE), fixed = TRUE)
}

pp_q_load <- function(datasets) {
  datasets <- unique(datasets)
  out <- character()
  for (d in datasets) {
    rhs <- pp_q_data_expr(d)
    if (rhs != pp_ds_name(d)) out <- c(out, sprintf("%s <- %s", pp_ds_name(d), rhs))
  }
  if (!length(out)) out <- sprintf("# Input data frames: %s", paste(pp_ds_name(datasets), collapse = ", "))
  out
}

# filter() code from a named list of values; numbers stay unquoted.
pp_q_filter <- function(conds, df = NULL) {
  conds <- conds[!vapply(conds, is.null, logical(1))]
  if (!length(conds)) return(NULL)
  terms <- vapply(names(conds), function(v) {
    x <- conds[[v]]
    num <- if (!is.null(df) && v %in% names(df)) is.numeric(df[[v]]) else is.numeric(x)
    lit <- if (num) format(x) else q(x)
    if (length(x) == 1) sprintf("%s == %s", v, lit) else sprintf("%s %%in%% c(%s)", v, paste(lit, collapse = ", "))
  }, character(1))
  sprintf("filter(%s)", paste(terms, collapse = ", "))
}

pp_q_pop <- function(pop) if (is.null(pop)) NULL else sprintf('filter(%s == "Y")', pop)

# Extra record condition written by the user (R code), e.g. 'AVISIT != "Retrieval"'.
pp_q_where <- function(where) if (is.null(where)) NULL else sprintf("filter(%s)", where)

# ADSL variables joined into a BDS dataset.
pp_q_adsl_join <- function(vars, key = "USUBJID") {
  vars <- unique(vars[!vapply(vars, is.null, logical(1))])
  vars <- setdiff(unlist(vars), key)
  if (!length(vars)) return(NULL)
  v <- paste(q(vars), collapse = ", ")
  c(sprintf("select(-any_of(c(%s)))", v),
    sprintf("left_join(adsl |> select(%s, all_of(c(%s))), by = %s)", key, v, q(key)))
}

# Evaluate a data step on the ADaM data at generation time (for literal
# codelists). Returns NULL when data or columns are missing.
pp_q_eval <- function(adam, data, conds = list(), adsl_vars = NULL, key = "USUBJID", where = NULL) {
  if (is.null(adam) || is.null(adam[[data]])) return(NULL)
  df <- adam[[data]]
  if (length(adsl_vars) && data != "ADSL" && !is.null(adam$ADSL)) {
    sl <- adam$ADSL
    # paired numeric codes (TRT01AN for TRT01A) give the order of the values
    keep <- intersect(c(key, adsl_vars, paste0(adsl_vars, "N")), names(sl))
    df <- df[setdiff(names(df), setdiff(keep, key))]
    df <- merge(df, sl[keep], by = key, all.x = TRUE, sort = FALSE)
  }
  for (v in names(conds)) {
    if (is.null(conds[[v]])) next
    if (!v %in% names(df)) return(NULL)
    df <- df[as.character(df[[v]]) %in% as.character(conds[[v]]), , drop = FALSE]
  }
  if (!is.null(where)) {
    keep <- tryCatch(eval(parse(text = where)[[1]], df, baseenv()), error = function(e) NULL)
    if (is.logical(keep) && length(keep) == nrow(df)) df <- df[keep %in% TRUE, , drop = FALSE]
  }
  df
}

# Named colour vector for the values of `var`. Literal when `df` is known,
# otherwise computed when the script runs from `df_name`.
pp_q_pal <- function(obj, df, var, df_name, palette = "treatment", values = NULL) {
  pals <- tfl_fig_palettes()
  if (!palette %in% names(pals)) stop("Unknown palette: ", palette, call. = FALSE)
  pal <- pals[[palette]]
  fallback <- if (is.null(names(pal))) pal else pals$okabe_ito
  if (is.null(values) && !is.null(df) && var %in% names(df)) values <- pp_values(df, var)
  if (is.null(values)) {
    if (!is.null(names(pal))) {
      return(sprintf("%s <- %s", obj, vec_code(pal)))
    }
    return(sprintf("%s_lv <- if (is.factor(%s$%s)) levels(%s$%s) else sort(unique(na.omit(%s$%s)))\n%s <- setNames(rep_len(%s, length(%s_lv)), %s_lv)",
                   obj, df_name, var, df_name, var, df_name, var, obj, vec_code(unname(fallback)), obj, obj))
  }
  k <- 0
  cols <- vapply(values, function(v) {
    if (!is.null(names(pal)) && v %in% names(pal)) return(unname(pal[v]))
    k <<- k + 1
    fallback[(k - 1) %% length(fallback) + 1]
  }, character(1))
  sprintf("%s <- %s", obj, vec_code(stats::setNames(cols, values)))
}

# Group palette plus a factor() so that plots follow the palette order
# (e.g. TRT01AN order instead of alphabetical).
pp_q_group_pal <- function(obj, df, var, df_name, palette) {
  c(pp_q_pal(obj, df, var, df_name, palette),
    sprintf("%s <- %s |> mutate(%s = factor(%s, levels = names(%s)))", df_name, df_name, var, var, obj))
}

pp_q_script <- function(pid, what, title, libs, data, plot, width, height, dpi = 300, units = "in",
                        file = NULL) {
  code <- paste(c(
    pp_seq_header(pid, what, title, libs, code = c(unlist(data), plot)),
    section("data"),
    paste(data[!vapply(data, is.null, logical(1))], collapse = "\n\n"),
    "",
    section("the figure"),
    paste(plot, collapse = "\n"),
    "fig",
    "",
    pp_seq_save(pid, width, height, dpi, units)
  ), collapse = "\n")
  pp_seq_finish(code, file)
}

pp_q_check_cols <- function(adam, data, cols) {
  if (is.null(adam)) return(invisible())
  if (is.null(adam[[data]])) stop("Dataset ", data, " not in `adam`.", call. = FALSE)
  miss <- setdiff(unlist(cols), names(adam[[data]]))
  if (length(miss)) stop(data, " has no column(s): ", paste(miss, collapse = ", "), call. = FALSE)
  invisible()
}

pp_q_param_label <- function(adam, data, param, fallback) {
  df <- if (!is.null(adam)) adam[[data]] else NULL
  if (!is.null(df) && all(c("PARAMCD", "PARAM") %in% names(df))) {
    lab <- unique(df$PARAM[df$PARAMCD %in% param])
    if (length(lab) == 1) return(lab)
  }
  fallback
}
