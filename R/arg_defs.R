# ============================================================================
#  Argument definitions: one source for every card (function dictionary and template)
# ----------------------------------------------------------------------------
#  canon 11-14 (line 461) and the user's principle of 2026-11-16: a template
#  SPEC and the function dictionary share one mechanism.  A template is one large card
#  made from its `params:`, a function card one small card made from a function definition
#  (inst/spec/schema.yml).  tfl_arg_defs() reads either and returns the same
#  table, so the screen (tflplanner) and the AI kit read one definition.
#
#    tfl_arg_defs(fn = "plan_cells")             a schema function's args
#    tfl_arg_defs(fn = "data")                   the keys of a data: row
#    tfl_arg_defs(fn = "analysis")               the keys of an analysis item
#    tfl_arg_defs(template = "tflspec_v1/t_summary") a template's params:
# ============================================================================

# the 5 input forms: pick (choose from a list; one or several follows the
# type: list<...> = several, logical = a switch), text (type it; a number type
# is a number box), condition (write a condition, the columns as candidates),
# table (fill a table), r (an R expression: the one form with a "write in R"
# field; canon 17dfbb8)
.arg_input_forms <- c("pick", "text", "condition", "table", "r")

# the closed list of tflplanner's special editors (contract v3 section 9,
# point 16).  A definition (an argument, or a `dots:` entry) writes
# `editor: <word>` to name the editor the planner draws for it; unset, the
# planner draws the field from its input and type.  An argument with an
# editor still has its `input:` (the value form, for the CUI and the AI kit).
#   roles         table_plan's ordered column roles (cols, rows, label)
#   cells         plan_cells' per-variable statistic templates
#   header_lines  plan_col_header's header lines
#   digits        plan_digits' decimals per variable and statistic
#   levels        plan_levels' ordered values per variable
#   sort_keys     plan_sort's per-level sort keys
.arg_editors <- c("roles", "cells", "header_lines", "digits", "levels", "sort_keys")

# the closed list of choice sources: R/arg_choice_sources.R (tfl_choice_sources())

.arg_steps <- c("data", "analysis", "content", "page")
# required: must be given; key: shown even at its default; usual and other:
# folded
.arg_tiers <- c("required", "key", "usual", "other")
# A param's roles (`role:`, one argument a card at most): `population`, the
# report's analysis set; `source`, a data row's source dataset key; `group`,
# the groups' variable (the treatment); `records`, the records' dataset when
# a template picks two (the other is the subjects')
.arg_roles <- c("population", "source", "group", "records")
# what "(none)" (`!unset`) does, tfl_param()'s words (canon 1.17-1.20):
# omit (the argument is left out), step_off (its step is not made), stop
# (the body needs a value: "(none)" is not offered)
.arg_unset_words <- c("omit", "step_off", "stop")

# the YAML tags a template's values may carry, kept as written (the value is
# resolved for a study later: tfl_template_resolve())
.arg_tags <- c("series", "study", "fixed", "unset", "r")

# A tagged YAML value as written: the value with its tag (a template's
# defaults stay unresolved here).
.arg_tagged <- function(tag) {
  force(tag)
  function(x) structure(list(value = x), class = "tfl_tagged", tag = tag)
}

# (YAML 1.1's implicit booleans, n, y, yes, no, on, off, stay text as
# .yaml_handlers() keeps them: a cells key `n:` is the statistic n)
.arg_yaml_handlers <- function() {
  c(stats::setNames(lapply(.arg_tags, .arg_tagged), .arg_tags),
    .yaml_handlers()[c("bool#yes", "bool#no")])
}

# A value as a report has it: its `!r` code and `!unset` as tfl_r() and
# tfl_unset() write them (a sample value goes into a report as it is)
.arg_report_value <- function(x) {
  if (inherits(x, "tfl_tagged")) {
    return(switch(attr(x, "tag"), r = tfl_r(as.character(unlist(x$value))), unset = tfl_unset(), x))
  }
  if (is.list(x) && !is.object(x)) x[] <- lapply(x, .arg_report_value)
  x
}

.arg_default_kind <- function(x) {
  if (is.null(x)) return(NA_character_)
  if (inherits(x, "tfl_unset")) return("unset")
  if (inherits(x, "tfl_tagged")) {
    tag <- attr(x, "tag")
    return(switch(tag, series = "series", study = "study", fixed = "fixed",
                  unset = "unset", "value"))
  }
  "value"
}

# A type's members: split at `|` outside <> and [] (`enum[a|b]` and
# `map<string, column|r>` are one member each)
.type_members <- function(type, sep = "|") {
  ch <- strsplit(as.character(type %||% "string")[1L], "", fixed = TRUE)[[1L]]
  depth <- cumsum(ch %in% c("<", "[")) - cumsum(ch %in% c(">", "]"))
  cut <- which(ch == sep & depth == 0L)
  if (!length(cut)) return(trimws(paste(ch, collapse = "")))
  from <- c(1L, cut + 1L)
  to <- c(cut - 1L, length(ch))
  trimws(vapply(seq_along(from), function(i) {
    paste(ch[seq_len(to[i] - from[i] + 1L) + from[i] - 1L], collapse = "")
  }, ""))
}

# A table's columns from its type, where the definition writes none (the
# field contract, section 4): the first table member's.  map<K, V> and
# vec<K, V> (or a list of them) give a key column of K and a value column of
# V, each with the input section 2 gives it, a value that is itself a map its
# own key and value; rows<f1, f2, ..> gives a column a field.  NULL: no
# table member (step<content>, whose items are cards).
.arg_type_columns <- function(type) {
  m <- sub("^list<((map|vec)<.*>)>$", "\\1", .type_members(type))
  t <- m[grepl("^(map|vec|rows)<", m)][1L]
  if (is.na(t)) return(NULL)
  inner <- .type_members(sub("^[a-z]+<(.*)>$", "\\1", t), sep = ",")
  if (startsWith(t, "rows<")) {
    out <- lapply(inner, function(f) list(label = list(en = f, ja = f)))
    return(stats::setNames(out, inner))
  }
  list(key = .arg_type_column(inner[1L], "key"),
       value = .arg_type_column(inner[length(inner)], "value"))
}

# ... one column: its type, input and label (by what the key is: a column,
# a statistic, else a name; the value "Value")
.arg_type_column <- function(type, role) {
  label <- if (identical(role, "value")) list(en = "Value", ja = "\u5024") else
    switch(.type_deciding(type),
           column = list(en = "Column", ja = "\u5217"),
           stat = list(en = "Statistic", ja = "\u7d71\u8a08\u91cf"),
           list(en = "Name", ja = "\u540d\u524d"))
  col <- list(type = type, input = .arg_input_for_type(type), label = label)
  if (grepl("^(map|vec)<", .type_deciding(type))) col$columns <- .arg_type_columns(.type_deciding(type))
  col
}

# The member that decides the field: the first that is not `r` ("r" when r
# is all there is)
.type_deciding <- function(type) {
  m <- .type_members(type)
  m <- m[m != "r"]
  if (length(m)) m[1L] else "r"
}

# the input one member takes (the field contract, 2026-11-22, section 2)
.arg_member_input <- function(m) {
  if (grepl("^(rows|map|vec|step)<", m) || grepl("^list<(map|vec)<", m)) return("table")
  if (identical(m, "logical") || startsWith(m, "enum[") ||
      grepl("^(list<)?(column|level|stat)>?$", m) || startsWith(m, "list<enum[")) return("pick")
  if (m %in% c("r", "formula", "guard") || grepl("^list<(r|call)[<>]", m)) return("r")
  # (the rest -- string, number, colour, template, date, and object, call and
  # call<fn>, which the planner draws by the type: a pick of the objects, the
  # call's own small form -- is text: decided 2026-11-22, the call form in F3)
  "text"
}

# the input form a type takes when the definition does not say: the first
# member that is not `r` decides it.  (A `where` says `input: condition`
# itself; no argument's name decides it.)
.arg_input_for_type <- function(type) {
  .arg_member_input(.type_deciding(type))
}

# a schema function's stage as a step: the content stage's mapping and
# finishing, the page's output
.arg_step_for_stage <- function(stage) {
  if (identical(stage, "output")) "page" else "content"
}

# the plan_paginate_*() functions are the page step
.arg_page_fns <- c("plan_paginate_rows", "plan_paginate_cols", "plan_paginate_group")

# What a schema function's argument gets where schema.yml is silent: a
# statistic member (`stat`, `list<stat>`) picks from the statistics' names.
# That is a rule of the type.  A column argument's choices (columns(ard), columns,
# vars) and an ordered list (`ordered: true`) are written in the definition,
# not worked out here from the function's name or package.
.arg_schema_fill <- function(args) {
  for (n in names(args)) {
    d <- args[[n]]
    if (is.list(d) && is.null(d$choices) &&
        any(grepl("^(list<)?stat>?$", .type_members(as.character(d$type %||% "string"))))) {
      args[[n]]$choices <- "stats"
    }
  }
  args
}

# The fixed values of a type's members: each `enum[..]` member's words (a
# `list<enum[..]>`'s too), and TRUE / FALSE when a `logical` is beside other
# members (`logical|enum[single|double]`: TRUE, FALSE, single, double;
# `logical|string`: TRUE, FALSE; a plain logical has none: a switch)
.arg_enum_values <- function(type) {
  m <- .type_members(type %||% "")
  m <- sub("^list<(enum[[].*[]])>$", "\\1", m)
  e <- m[startsWith(m, "enum[")]
  vals <- unlist(lapply(e, function(x) strsplit(sub("^enum[[]([^]]*)[]].*$", "\\1", x), "|", fixed = TRUE)[[1L]]))
  if ("logical" %in% m && sum(m != "r") > 1L) vals <- c("TRUE", "FALSE", vals)
  if (!length(vals)) return(NULL)
  unique(vals)
}

# Why a value does not fit an argument's type, or NULL.  The message says
# what the argument takes ("`n` takes a whole number, not "abc"."), so that
# a field can show it.  The one place that judges a value by its type: the
# types that state what they take are checked -- number, integer, logical,
# enum[..] (alone or together); a type with any other member (string,
# column, a list, a call ...) takes what that member takes, so nothing is
# said.  R code (!r, a call), !unset and a value not given (NULL, NA, "")
# are never a problem.  A literal against `number|r` is judged as a number.
# The text carries attributes `kinds`, `enum`, `value` and `arg` for an app
# that says it in its own language.
.arg_type_problem <- function(value, type, arg = NULL, min = NA_real_, max = NA_real_) {
  if (is.null(value) || is.null(type) || length(type) != 1L || is.na(type) || !nzchar(type)) return(NULL)
  if (inherits(value, c("tfl_r", "tfl_unset", "tfl_call")) || is.object(value)) return(NULL)
  if (length(value) != 1L || is.list(value) || is.na(value) || !nzchar(trimws(as.character(value)))) return(NULL)
  m <- setdiff(.type_members(type), "r")
  checkable <- m %in% c("number", "integer", "logical") | startsWith(m, "enum[")
  if (!length(m) || !all(checkable)) return(NULL)
  txt <- trimws(as.character(value))
  num <- if (is.numeric(value)) as.numeric(value) else suppressWarnings(as.numeric(txt))
  is_num <- !is.na(num) && (is.numeric(value) || grepl("^[-+]?([0-9]+[.]?[0-9]*|[.][0-9]+)([eE][-+]?[0-9]+)?$", txt))
  enum <- .arg_enum_values(paste(m[startsWith(m, "enum[")], collapse = "|"))
  ok <- ("number" %in% m && is_num) ||
    ("integer" %in% m && is_num && num == round(num)) ||
    ("logical" %in% m && (is.logical(value) || txt %in% c("TRUE", "FALSE"))) ||
    (length(enum) && txt %in% enum)
  if (ok && is_num && "number" %in% m || ok && is_num && "integer" %in% m) {
    # (a number outside the range the definition gives)
    if (!is.null(min) && !is.null(max) &&
        ((!is.na(min) && num < min) || (!is.na(max) && num > max))) {
      return(structure(
        sprintf("%stakes a number %s, not %s.", if (!is.null(arg)) paste0("`", arg, "` ") else "",
                .arg_range_text(min, max), encodeString(txt, quote = "\"")),
        kinds = "range", enum = character(), value = txt, arg = arg, range = c(min = min, max = max)))
    }
  }
  if (ok) return(NULL)
  words <- c(if ("number" %in% m) "a number",
             if ("integer" %in% m && !"number" %in% m) "a whole number",
             if ("logical" %in% m) "TRUE or FALSE",
             if (length(enum)) paste0("one of ", paste(enum, collapse = ", ")))
  kinds <- c(if ("number" %in% m) "number", if ("integer" %in% m && !"number" %in% m) "integer",
             if ("logical" %in% m) "logical", if (length(enum)) "enum")
  structure(
    sprintf("%stakes %s, not %s.", if (!is.null(arg)) paste0("`", arg, "` ") else "",
            paste(words, collapse = " or "), encodeString(txt, quote = "\"")),
    # (what an app says in its own language: the kinds the argument takes,
    # the words of its enum, the value as given)
    kinds = kinds, enum = enum, value = txt, arg = arg)
}

# The range of a number argument's definition: c(min = , max = ), NA for an
# end not written.  min: and max: are numbers, for a number or an integer
# argument, and min is not above max.
.arg_range <- function(d, type, where_arg) {
  out <- c(min = NA_real_, max = NA_real_)
  for (k in names(out)) {
    v <- d[[k]]
    if (is.null(v) || inherits(v, "tfl_unset")) next
    if (!(is.numeric(v) && length(v) == 1L && !is.na(v))) {
      stop(sprintf("%s: %s is one number.", where_arg, k), call. = FALSE)
    }
    out[[k]] <- as.numeric(v)
  }
  if (!all(is.na(out)) && !any(c("number", "integer") %in% .type_members(type))) {
    stop(sprintf("%s: min and max are for a number or integer argument, not %s.", where_arg, type),
         call. = FALSE)
  }
  if (!anyNA(out) && out[["min"]] > out[["max"]]) {
    stop(sprintf("%s: min (%s) is above max (%s).", where_arg, format(out[["min"]]),
                 format(out[["max"]])), call. = FALSE)
  }
  out
}

# The range as words: "from 1 to 10", "at least 1", "at most 10"; "" for none
.arg_range_text <- function(min = NA_real_, max = NA_real_) {
  if (is.null(min)) min <- NA_real_
  if (is.null(max)) max <- NA_real_
  if (!is.na(min) && !is.na(max)) sprintf("from %s to %s", format(min), format(max))
  else if (!is.na(min)) sprintf("at least %s", format(min))
  else if (!is.na(max)) sprintf("at most %s", format(max))
  else ""
}

# A label or a help as written: `{en: , ja: }` or a plain text (English, ja
# NA).  Returns c(en, ja).
.arg_en_ja <- function(x, where, what) {
  na <- c(en = NA_character_, ja = NA_character_)
  if (is.null(x)) return(na)
  if (is.list(x) && !is.null(names(x))) {
    bad <- setdiff(names(x), c("en", "ja"))
    ok <- !length(bad) && all(vapply(x, function(v) is.null(v) || (is.character(v) && length(v) == 1L), NA))
    if (ok) {
      return(c(en = as.character(x$en %||% NA_character_), ja = as.character(x$ja %||% NA_character_)))
    }
  } else if (is.character(x) && length(x) == 1L) {
    return(c(en = x, ja = NA_character_))
  }
  stop(sprintf("%s: %s is a text or {en: , ja: }.", where, what), call. = FALSE)
}

# A definition's fixed values with their labels: the values written as
# plain values or as `{value: , label: {en, ja}}`, else an enum type's; a
# `labels:` map (value: label) labels them too.  list(values, labels): the
# values a character vector (NULL for none), the labels a data frame
# (value, label_en, label_ja) or NULL when no value has one.
.arg_values <- function(d, type, where) {
  # ([[ ]]: a `$` would read `labels` for a missing `label`)
  raw <- d[["values"]]
  if (is.null(raw)) {
    vals <- .arg_enum_values(type)
    lab <- vector("list", length(vals))
  } else {
    raw <- if (is.list(raw) && !is.null(names(raw)) && "value" %in% names(raw)) list(raw) else as.list(raw)
    vals <- vapply(raw, function(v) {
      if (is.list(v)) v <- v[["value"]]
      if (is.null(v) || length(v) != 1L || is.list(v)) {
        stop(sprintf("%s: values: an entry is a value or {value: , label: }.", where), call. = FALSE)
      }
      as.character(v)
    }, "")
    lab <- lapply(raw, function(v) if (is.list(v)) v[["label"]])
  }
  if (!length(vals)) return(list(values = NULL, labels = NULL))
  extra <- d[["labels"]]
  if (!is.null(extra) && (!is.list(extra) || is.null(names(extra)))) {
    stop(sprintf("%s: labels: is a map, a value or a column to its label.", where), call. = FALSE)
  }
  ens <- lapply(seq_along(vals), function(i) {
    .arg_en_ja(extra[[vals[i]]] %||% lab[[i]], where, sprintf("the label of value %s", vals[i]))
  })
  en <- vapply(ens, `[[`, "", "en")
  ja <- vapply(ens, `[[`, "", "ja")
  labels <- if (any(!is.na(en) | !is.na(ja))) {
    data.frame(value = vals, label_en = en, label_ja = ja, stringsAsFactors = FALSE)
  }
  # (plain values stay as written)
  list(values = if (is.atomic(d[["values"]]) && !is.null(d[["values"]])) d[["values"]] else vals,
       labels = labels)
}

# A table's columns as written, each named column's definition given its
# label_en / label_ja / help_en / help_ja (from its own `label:` / `help:`,
# or the argument's `labels:` map); "params" and other entries kept.
.arg_columns <- function(cols, labels, where) {
  if (!is.list(cols) || is.null(names(cols))) return(cols)
  for (k in names(cols)[nzchar(names(cols))]) {
    cd <- cols[[k]]
    if (!is.list(cd)) next
    w <- sprintf("%s: column `%s`", where, k)
    l <- .arg_en_ja(labels[[k]] %||% cd[["label"]], w, "label")
    h <- .arg_en_ja(cd[["help"]], w, "help")
    cd$label_en <- l[["en"]]
    cd$label_ja <- l[["ja"]]
    cd$help_en <- if (is.na(h[["en"]])) as.character(cd[["description"]] %||% NA_character_) else h[["en"]]
    cd$help_ja <- h[["ja"]]
    # a map's value that is itself a map has its own key / value columns
    if (is.list(cd[["columns"]])) cd$columns <- .arg_columns(cd[["columns"]], NULL, w)
    cols[[k]] <- cd
  }
  cols
}

# A table's new_row as written: the values a row the user adds starts
# with, by column; each a named column of `cols`.  NULL for none.
.arg_new_row <- function(nr, cols, where) {
  if (is.null(nr)) return(NULL)
  if (!is.list(nr) || is.null(names(nr)) || !all(nzchar(names(nr)))) {
    stop(sprintf("%s: new_row is a map, column: value.", where), call. = FALSE)
  }
  known <- if (is.list(cols)) names(cols)[nzchar(names(cols))] else character()
  bad <- setdiff(names(nr), known)
  if (length(bad)) {
    stop(sprintf("%s: new_row column `%s` is not one of the table's columns (%s).", where, bad[1L],
                 if (length(known)) paste(known, collapse = ", ") else "none written"),
         call. = FALSE)
  }
  nr
}

# A passes_to as written (`passes_to:`; `maps_to:` is an old form, an error that
# says to write passes_to:): where the value goes, "<fn>.<arg>" or "<fn>.<arg>.<name>"
# (the study keys' grammar), one or a list.  character() for none.
.arg_passes_re <- "^[A-Za-z][A-Za-z0-9_]*[.][.]?[A-Za-z_][A-Za-z0-9_]*([.][A-Za-z0-9_]+)?$"
.arg_passes_to <- function(d, where) {
  if (!is.null(d[["maps_to"]])) {
    stop(sprintf("%s: `maps_to:` is no longer read; write `passes_to:`.", where), call. = FALSE)
  }
  x <- d[["passes_to"]]
  if (is.null(x)) return(character())
  ok <- (is.character(x) || (is.list(x) && all(vapply(x, function(v) is.character(v) && length(v) == 1L, NA)))) &&
    length(x) > 0L
  x <- if (ok) as.character(unlist(x)) else character()
  if (!ok || anyNA(x) || !all(grepl(.arg_passes_re, x))) {
    stop(sprintf(paste0("%s: passes_to: is \"<fn>.<arg>\" or \"<fn>.<arg>.<name>\" ",
                        "(\"plan_blanks.where\"), one or a list."), where), call. = FALSE)
  }
  x
}

# A `groups:` list (a function's or a template's): one entry `{id, label}`
# a group, in the card's order.  A data frame (id, label_en, label_ja); no
# rows when there is none.
.arg_groups <- function(groups, where) {
  empty <- data.frame(id = character(), label_en = character(), label_ja = character(),
                      stringsAsFactors = FALSE)
  if (is.null(groups) || !length(groups)) return(empty)
  if (!is.list(groups) || !is.null(names(groups))) {
    stop(sprintf("%s: groups: is a list of {id: , label: {en: , ja: }}.", where), call. = FALSE)
  }
  rows <- lapply(groups, function(g) {
    id <- if (is.list(g)) g[["id"]]
    if (!is.character(id) || length(id) != 1L || !grepl("^[A-Za-z][A-Za-z0-9_]*$", id)) {
      stop(sprintf("%s: groups: each entry is {id: , label: }, the id a name (letters, digits, _).",
                   where), call. = FALSE)
    }
    l <- .arg_en_ja(g[["label"]], sprintf("%s: group `%s`", where, id), "label")
    data.frame(id = id, label_en = l[["en"]], label_ja = l[["ja"]], stringsAsFactors = FALSE)
  })
  out <- do.call(rbind, rows)
  if (anyDuplicated(out$id)) {
    stop(sprintf("%s: groups: the id %s is given twice.", where,
                 encodeString(out$id[anyDuplicated(out$id)], quote = "\"")), call. = FALSE)
  }
  out
}

# The table's columns that hold a list
.arg_list_cols <- c("default", "choices", "values", "value_labels", "columns", "new_row", "fixed_rows",
                    "passes_to", "sample", "instead_of", "only_with", "placeholders")

# The table of rows made by .arg_row(): a column at a time (a data frame a
# row, bound, took most of a template's time)
.arg_rows_table <- function(rows, where) {
  cols <- lapply(stats::setNames(nm = names(rows[[1L]])), function(k) {
    v <- unname(lapply(rows, `[[`, k))
    if (k %in% .arg_list_cols) return(I(v))
    bad <- which(lengths(v) != 1L)
    if (length(bad)) {
      stop(sprintf("%s: argument `%s`: %s: is one value.", where, rows[[bad[1L]]]$name, k), call. = FALSE)
    }
    unlist(v)
  })
  structure(cols, row.names = .set_row_names(length(rows)), class = "data.frame")
}

# One row of the table, as a list, from one definition (a list as written in
# the schema or a template's params:).
.arg_row <- function(name, d, step, where) {
  if (!is.list(d)) d <- list(default = d)
  where_arg <- sprintf("%s: argument `%s`", where, name)
  type <- as.character(d$type %||% "string")
  input <- as.character(d$input %||% .arg_input_for_type(type))
  if (!input %in% .arg_input_forms) {
    stop(sprintf("%s: argument `%s`: input %s is not one of %s.", where, name,
                 encodeString(input, quote = "\""), paste(.arg_input_forms, collapse = ", ")),
         call. = FALSE)
  }
  editor <- d[["editor"]] %||% NA_character_
  if (!(is.character(editor) && length(editor) == 1L &&
        (is.na(editor) || editor %in% .arg_editors))) {
    stop(sprintf("%s: argument `%s`: editor %s is not one of %s.", where, name,
                 encodeString(paste(as.character(editor), collapse = ", "), quote = "\""),
                 paste(.arg_editors, collapse = ", ")), call. = FALSE)
  }
  st <- as.character(d$step %||% step)
  if (!st %in% .arg_steps) {
    stop(sprintf("%s: argument `%s`: step %s is not one of %s.", where, name,
                 encodeString(st, quote = "\""), paste(.arg_steps, collapse = ", ")),
         call. = FALSE)
  }
  choices <- d$choices
  vl <- .arg_values(d, type, where_arg)
  values <- vl$values
  if (is.null(choices) && length(values)) choices <- "fixed"
  .arg_check_choices(choices, where_arg)
  words <- sub("[(].*$", "", .arg_choice_words(choices))
  # (a text member beside a pick -- a string, a number, an integer, or a
  # list of them -- lets it take a value not in the list: row_title's
  # column numbers, wrap's text)
  beside <- any(grepl("^(list<)?(string|number|integer)>?$", .type_members(type)))
  free <- d$free %||% (if (input == "pick" && (length(words) || beside)) {
    any(words %in% .arg_free_sources) || beside
  } else NA)
  ordered <- d$ordered %||% (if (input == "pick" && startsWith(.type_deciding(type), "list<")) FALSE else NA)
  has_default <- "default" %in% names(d)
  default <- if (has_default) d$default else NULL
  required <- isTRUE(d$required) || (identical(d$tier, "required") && !has_default)
  tier <- as.character(d$tier %||% (if (required) "required" else "usual"))
  if (length(tier) != 1L || !tier %in% .arg_tiers) {
    stop(sprintf("%s: tier %s is not one of %s.", where_arg,
                 encodeString(paste(tier, collapse = ", "), quote = "\""),
                 paste(.arg_tiers, collapse = ", ")), call. = FALSE)
  }
  unset <- as.character(d[["unset"]] %||% (if (required) "stop" else "omit"))
  if (length(unset) != 1L || !unset %in% .arg_unset_words) {
    stop(sprintf("%s: unset %s is not one of %s.", where_arg,
                 encodeString(paste(unset, collapse = ", "), quote = "\""),
                 paste(.arg_unset_words, collapse = ", ")), call. = FALSE)
  }
  # a sample value is no default: a typical value to edit, written in a
  # report made in full, never used in resolving (SR1282-SR1284)
  if (!is.null(d[["sample"]]) && !is.null(default) && !.tpl_is_unset(default)) {
    stop(sprintf("%s: give default: or sample:, not both (a sample is for an argument with no default).",
                 where_arg), call. = FALSE)
  }
  # min: / max: -- the range a number argument takes, both ends inside
  # (1-8-18); either alone
  range <- .arg_range(d, type, where_arg)
  instead_of <- .arg_names_key(d, "instead_of", where_arg)
  only_with <- .arg_names_key(d, "only_with", where_arg)
  placeholders <- .arg_placeholders(d[["placeholders"]], where_arg)
  group <- d[["group"]] %||% NA_character_
  if (!(is.character(group) && length(group) == 1L)) {
    stop(sprintf("%s: group is one group's id.", where_arg), call. = FALSE)
  }
  member_of <- d[["member_of"]] %||% NA_character_
  if (!(is.character(member_of) && length(member_of) == 1L)) {
    stop(sprintf("%s: member_of is the name of one argument (a list).", where_arg), call. = FALSE)
  }
  # (a param's role: .arg_roles)
  role <- d[["role"]] %||% NA_character_
  if (!(is.character(role) && length(role) == 1L && (is.na(role) || role %in% .arg_roles))) {
    stop(sprintf("%s: role is one of %s.", where_arg, paste(.arg_roles, collapse = ", ")), call. = FALSE)
  }
  label <- .arg_en_ja(d[["label"]], where_arg, "label")
  help <- .arg_en_ja(d[["help"]], where_arg, "help")
  description <- as.character(d[["description"]] %||% help[["en"]])
  if (!length(description) || is.na(description)) description <- ""
  # (a table whose definition writes no columns: gets them from its type)
  cols <- d[["columns"]] %||% (if (identical(input, "table")) .arg_type_columns(type))
  list(
    name = name,
    label_en = label[["en"]],
    label_ja = label[["ja"]],
    help_en = if (is.na(help[["en"]]) && nzchar(description)) description else help[["en"]],
    help_ja = help[["ja"]],
    step = st,
    group = group,
    input = input,
    type = type,
    required = required,
    default = default,
    default_kind = if (has_default) .arg_default_kind(default) else NA_character_,
    unset = unset,
    choices = .arg_choice_words(choices),
    values = values,
    value_labels = vl$labels,
    free = as.logical(free),
    ordered = as.logical(ordered),
    columns = .arg_columns(cols, d[["labels"]], where_arg),
    new_row = .arg_new_row(d[["new_row"]], d[["columns"]], where_arg),
    fixed_rows = NULL,
    tier = tier,
    passes_to = .arg_passes_to(d, where_arg),
    member_of = member_of,
    role = role,
    sample = .arg_report_value(d[["sample"]]),
    min = range[["min"]],
    max = range[["max"]],
    instead_of = instead_of,
    only_with = only_with,
    placeholders = placeholders,
    description = description,
    editor = editor,
    # the `...` row only (from .arg_schema_dots()): how the dots' entries are
    # written; NA on every other row
    dots_style = as.character(d[["dots_style"]] %||% NA_character_),
    dots_key = as.character(d[["dots_key"]] %||% NA_character_),
    dots_map = as.logical(d[["dots_map"]] %||% NA)
  )
}

# ... kept by the definition: the templates of a series share most of their
# arguments (`where` is only what a stop names, and a stop is not kept)
.arg_row_memo <- new.env(hash = TRUE, parent = emptyenv())
.arg_row_kept <- function(name, d, step, where) {
  key <- rlang::hash(list(name, d, step))
  hit <- .arg_row_memo[[key]]
  if (!is.null(hit)) return(hit)
  row <- .arg_row(name, d, step, where)
  if (length(.arg_row_memo) > 5000L) rm(list = ls(.arg_row_memo, all.names = TRUE), envir = .arg_row_memo)
  .arg_row_memo[[key]] <- row
  row
}

# A definition's key that names other arguments (`instead_of:`,
# `only_with:`): one name or a list; character() for none
.arg_names_key <- function(d, key, where) {
  x <- d[[key]]
  if (is.null(x)) return(character())
  v <- if (is.character(x) || is.list(x)) unlist(x, use.names = FALSE)
  if (!is.character(v) || !length(v) || anyNA(v) || !all(nzchar(v))) {
    stop(sprintf("%s: %s: is the name of another argument, or a list of names.", where, key), call. = FALSE)
  }
  v
}

# A text's placeholders (`placeholders:`): the names of the `{...}` it
# takes in place of each column's own value (`col`: {col}, {col1} ...); a
# text with none of them prints the same over every column.  character()
# for none.
.arg_placeholders <- function(x, where) {
  if (is.null(x)) return(character())
  v <- if (is.character(x) || is.list(x)) unlist(x, use.names = FALSE)
  if (!is.character(v) || !length(v) || anyNA(v) || !all(grepl("^[A-Za-z_][A-Za-z0-9_]*$", v))) {
    stop(sprintf("%s: placeholders: is a placeholder's name ({col}: col), or a list of names.", where),
         call. = FALSE)
  }
  v
}

# The table of a definition list (`defs`, by argument) and its `groups:`
# (attr "groups": id, label_en, label_ja, in the card's order).  An
# argument's group must be one of them; a member_of one of the arguments.
.arg_table <- function(defs, step, where, groups = NULL) {
  g <- .arg_groups(groups, where)
  if (!length(defs)) {
    out <- .arg_rows_table(list(.arg_row("x", list(), step, where)), where)[0L, , drop = FALSE]
  } else {
    out <- .arg_rows_table(Map(function(n, d) .arg_row_kept(n, d, step, where), names(defs), defs), where)
  }
  for (i in seq_len(nrow(out))) {
    .arg_check_choice_deps(out$choices[[i]], out$name, sprintf("%s: argument `%s`", where, out$name[i]))
  }
  bad <- !is.na(out$group) & !out$group %in% g$id
  if (any(bad)) {
    stop(sprintf("%s: argument `%s`: group %s is not in groups: (%s).", where, out$name[bad][1L],
                 encodeString(out$group[bad][1L], quote = "\""),
                 if (nrow(g)) paste(g$id, collapse = ", ") else "none written"), call. = FALSE)
  }
  bad <- !is.na(out$member_of) & (!out$member_of %in% out$name | out$member_of == out$name)
  if (any(bad)) {
    stop(sprintf("%s: argument `%s`: member_of %s is not another argument of the card.", where,
                 out$name[bad][1L], encodeString(out$member_of[bad][1L], quote = "\"")),
         call. = FALSE)
  }
  for (r in .arg_roles) {
    if (sum(out$role %in% r) > 1L) {
      stop(sprintf("%s: role %s is on more than one argument (%s); give it to one.", where, r,
                   paste(out$name[out$role %in% r], collapse = ", ")), call. = FALSE)
    }
  }
  for (key in c("instead_of", "only_with")) for (i in seq_len(nrow(out))) {
    bad <- setdiff(out[[key]][[i]], setdiff(out$name, out$name[i]))
    if (length(bad)) {
      stop(sprintf("%s: argument `%s`: %s: %s is not another argument.", where, out$name[i], key,
                   encodeString(bad[1L], quote = "\"")), call. = FALSE)
    }
  }
  attr(out, "groups") <- g
  out
}

# ---- the keys of a data: row and of an analysis item ------------------------
# (the cards of a report SPEC; the same keys in a template)

# A data row's display attributes (tflplanner 3-6-6-3): shown are id and
# from (required), population, subjects_in, where and add (key); the other
# keys are folded (usual, other; subjects_by is usual).  `rows:` is the kind of
# data row a key is for (spec 1-10-17-1 SR1334, 1-10-17-2 SR1335):
# `subject` (a row with population), `records` (a row with subjects_in:
# subjects_by needs it, and population and subjects_in are not both on a
# row) or `all`.  `add` is offered on a records row only; a subject-level
# row with `add` is still accepted (it takes the columns of its analysis
# set: .adata_add_from()), the screen just does not offer it.  The defaults
# are the ones the resolver applies to a blank key: subjects_in adsl_sub,
# when the report has it above
# (.adata_subjects_in_default(), SR0237); subjects_by the study's subject
# key, study.yml `keys: id`, else USUBJID (.adata_subjects_by(),
# .subject_key()).
.data_row_arg_defs <- function() {
  .arg_with_texts(list(
    id = list(rows = "all", type = "string", input = "text", required = TRUE, tier = "required",
              description = "The name of the R object the row makes; analysis items and other rows read it by this name."),
    from = list(rows = "all", type = "string", input = "pick", choices = "objects(data), study_data", free = FALSE,
                role = "source", required = TRUE, tier = "required",
                description = "The dataset the row reads: a study dataset or a row above."),
    population = list(rows = "subject", type = "string", input = "pick", choices = "populations", free = FALSE,
                      tier = "key",
                      description = "The analysis set the row keeps (data.yml's where)."),
    subjects_in = list(rows = "records", type = "string", input = "pick", choices = "objects(data), fixed", free = FALSE,
                       values = "none", default = "adsl_sub", tier = "key",
                       description = paste("The row whose subjects are kept (inner join); blank: the report's",
                                           "subject-level row adsl_sub, when one is above; none keeps all.")),
    subjects_by = list(rows = "records", type = "list<column>", input = "pick", choices = "vars(from_args(subjects_in))",
                       ordered = TRUE, tier = "usual", only_with = "subjects_in",
                       default = .arg_tagged("study")(list(key = "keys.id", fallback = "USUBJID")),
                       description = "The columns the subjects of subjects_in are kept by (default: USUBJID)."),
    where = list(rows = "all", type = "r", input = "condition", choices = "vars(from_args(from))",
                 tier = "key",
                 description = "The records kept: R (`!r AESER == \"Y\"`), or a map of variable and value (`{AESER: Y}`, `{AESEV: [MODERATE, SEVERE]}`, `~` a blank)."),
    add = list(rows = "records", type = "list<column>", input = "pick", choices = "vars(from_args(subjects_in))",
               tier = "key", description = "Columns of the subjects' row added by USUBJID."),
    join = list(rows = "all", type = "map<string,string>", input = "table", tier = "other",
                description = "Variables of another row added by a key: {data, vars, by}; by: the subject when not given."),
    derive = list(rows = "all", type = "map<column,r>", input = "table", choices = "vars(from_args(from))",
                  description = "Columns made: name = R."),
    keep = list(rows = "all", type = "list<column>", input = "pick", choices = "vars(from_args(from))", ordered = TRUE,
                description = "The columns kept (USUBJID and add: always)."),
    levels = list(rows = "all", type = "map<column,list<level>>", input = "table", choices = "vars(from_args(from))",
                  description = "A variable's values in order, or {order_by: <variable>}; no code list is put on it."),
    distinct = list(rows = "all", type = "list<column>", input = "pick", choices = "vars(from_args(from))",
                    description = "One row a set of these columns."),
    arrange = list(rows = "all", type = "list<column>", input = "pick", choices = "vars(from_args(from))", ordered = TRUE,
                   description = "The row order (a minus for descending)."),
    then = list(rows = "all", type = "r", input = "r", tier = "key",
                description = "R after the keys above, on the row's data."),
    code = list(rows = "all", type = "r", input = "r", tier = "other",
                description = "R for a row the keys cannot say."),
    new_id = list(rows = "all", type = "string", input = "text", tier = "other",
                  description = paste("In a report: renames the template's row of this name, in place. The template's own",
                                      "references follow the new name; a reference the report wrote with the old",
                                      "name is a check error."))
  ), .data_row_texts)
}

# Definitions with their labels and help from a table of texts (name =
# c(label en, label ja, help en, help ja)); a definition's own win
.arg_with_texts <- function(defs, texts) {
  for (n in intersect(names(defs), names(texts))) {
    t <- texts[[n]]
    defs[[n]]$label <- defs[[n]]$label %||% list(en = t[[1L]], ja = t[[2L]])
    defs[[n]]$help <- defs[[n]]$help %||% list(en = t[[3L]], ja = t[[4L]])
  }
  defs
}

.analysis_item_arg_defs <- function() {
  methods <- as.character(tfl_ard_methods()$method)
  .arg_with_texts(list(
    id = list(type = "string", input = "text", required = TRUE, tier = "required",
              description = "The item's id: the ARD's analysis_id (a variable's own id: analysis_ids)."),
    label = list(type = "string", input = "text", description = "The item's name for people."),
    type = list(type = "enum[ard|model|value]", input = "pick", default = "ard",
                description = paste("What the item makes: an ARD, a model or a value.",
                                    "The ARD items are bound into `ard`, the one object that joins the study ARD.")),
    method = list(type = "string", input = "pick", choices = "fixed", values = methods, free = TRUE,
                  required = TRUE, tier = "required",
                  description = "The function called (categorical, continuous, hierarchical, ...)."),
    data = list(type = "string", input = "pick", choices = "objects(data)", free = FALSE,
                required = TRUE, tier = "required", description = "The data: row the item reads."),
    params = list(type = "list<string>", input = "text", tier = "other",
                  description = "The columns of the conditions table, in order."),
    conditions = list(type = "rows<map<string,string|r>>", input = "table",
                      # (the item's params are the columns; these two have their own form)
                      columns = list("params", where = list(type = "r", input = "condition"),
                                     analysis_id = list(type = "string", input = "text",
                                                        required = FALSE)),
                      tier = "other",
                      description = "One row a run of the item: a split of the data or one analysis."),
    where = list(type = "r", input = "condition", choices = "vars(from_args(data))", tier = "key",
                 description = "The records the item uses (a condition row's where: \"{where}\")."),
    derive = list(type = "map<column,r>", input = "table", choices = "vars(from_args(data))", tier = "other",
                  description = "Columns made for the item: name = R."),
    levels = list(type = "map<column,list<level>>", input = "table", choices = "vars(from_args(data))",
                  tier = "other", description = "The values of a column, in order (set_levels)."),
    by = list(type = "list<column>", input = "pick", choices = "vars(from_args(data))", ordered = TRUE,
              tier = "key", description = "The grouping columns."),
    variables = list(type = "list<column>", input = "pick", choices = "vars(from_args(data))", ordered = TRUE,
                     tier = "key", description = "The analysis variables."),
    statistics = list(type = "list<string>", input = "pick", choices = "stats", ordered = TRUE,
                      tier = "key", description = "The statistics kept."),
    denominator = list(type = "string", input = "pick", choices = "objects(data)", free = FALSE,
                       tier = "key", description = "The data: row of the % denominator."),
    overall = list(type = "logical", input = "pick", description = "A total over the by groups."),
    formats = list(type = "map<string,number|string>", input = "table", choices = "stats", free = TRUE,
                   description = "Digits by statistic; VAR:stat for one variable."),
    analysis_ids = list(type = "map<column,string>", input = "table", choices = "from_args(variables)",
                        tier = "other",
                        description = "A variable's analysis_id (default: the variable's name)."),
    args = list(type = "r", input = "r", tier = "other",
                description = "The function's other arguments, as R."),
    ards = list(type = "rows<map<string,list<column>>>", input = "table",
                columns = list(by = list(type = "list<column>", input = "pick", choices = "vars(from_args(data))"),
                               variables = list(type = "list<column>", input = "pick",
                                                choices = "vars(from_args(data))")),
                tier = "other",
                description = "Several calls of the method, one analysis_id (no id of their own)."),
    post = list(type = "r", input = "r", tier = "other", description = "R on the item's result."),
    code = list(type = "r", input = "r", tier = "other",
                description = "R for an item the keys cannot say.")
  ), .analysis_item_texts)
}

# ---- a template's params: ---------------------------------------------------

# The rows a template writes with fixed values in the same list as a table
# param's "{name}" (forest_hr's conditions: the ALL row): for each of `args`
# a data frame, its attribute "position" each row's place, "before" or "after"
# "{name}"; NULL when there are none.  The body is walked once for all.
.arg_fixed_rows <- function(body, args) {
  spots <- paste0("{", args, "}")
  found <- vector("list", length(args))
  # (`open`: the names looked for here -- not under a list that has the name)
  walk <- function(x, open) {
    open <- open[vapply(found[open], is.null, NA)]
    if (!length(open) || !is.list(x)) return(invisible())
    if (is.null(names(x))) {
      text <- vapply(x, function(e) if (is.character(e) && length(e) == 1L && is.null(attributes(e))) e else NA_character_, "")
      at <- match(spots[open], text)
      is_map <- if (!all(is.na(at))) which(vapply(x, function(e) is.list(e) && !is.null(names(e)), NA))
      for (k in which(!is.na(at))) if (length(is_map)) {
        found[[open[k]]] <<- list(rows = x[is_map], pos = ifelse(is_map < at[k], "before", "after"))
      }
      open <- open[is.na(at)]
    }
    for (e in x) if (is.list(e)) walk(e, open)
  }
  walk(body, seq_along(args))
  cell <- function(v) {
    if (is.null(v)) return(NA_character_)
    if (inherits(v, "tfl_r")) return(as.character(unclass(v)))
    if (inherits(v, "tfl_tagged")) return(as.character(unlist(v$value))[1L])
    paste(as.character(unlist(v)), collapse = ", ")
  }
  lapply(found, function(f) {
    if (is.null(f)) return(NULL)
    cols <- unique(unlist(lapply(f$rows, names)))
    df <- as.data.frame(stats::setNames(lapply(cols, function(cn)
      vapply(f$rows, function(r) cell(r[[cn]]), "")), cols), stringsAsFactors = FALSE)
    attr(df, "position") <- f$pos
    df
  })
}

# What to say when a study's copy has no file for "<series>/<template>": a
# template the series has but the study has not copied (the copy call), a
# name that is a typo (the nearest name and the names the copy has), or a
# series that is not there (the series there are).  `parts`: series, template.
.template_missing_text <- function(study_dir, template, parts) {
  root <- file.path(.study_series_root(study_dir), parts[1L])
  names_in <- function(dir) {
    td <- .series_templates_dir(dir)
    sub("[.]yml$", "", list.files(td, "[.]yml$"))
  }
  src <- NULL
  for (d in .series_search_dirs()) {
    if (nzchar(d) && file.exists(.series_spec_file(file.path(d, parts[1L])))) {
      src <- file.path(d, parts[1L])
      break
    }
  }
  in_src <- if (is.null(src)) character() else names_in(src)
  if (parts[2L] %in% in_src) {
    return(sprintf("template %s is not copied into the study: copy it with %s.", template,
                   .study_copy_hint(study_dir, template)))
  }
  have <- if (dir.exists(root)) names_in(root) else character()
  if (length(have) || !is.null(src)) {
    pool <- unique(c(have, in_src))
    near <- .near_name(parts[2L], pool)
    return(sprintf("series %s has no template %s%s. Its templates: %s.", parts[1L], parts[2L],
                   if (!is.na(near)) sprintf(" (did you mean %s/%s?)", parts[1L], near) else "",
                   paste(pool, collapse = ", ")))
  }
  all <- unique(unlist(lapply(.series_search_dirs(), function(d) {
    if (!nzchar(d) || !dir.exists(d)) return(character())
    x <- list.dirs(d, full.names = FALSE, recursive = FALSE)
    x[file.exists(.series_spec_file(file.path(d, x)))]
  })))
  near <- .near_name(parts[1L], all)
  sprintf("no series %s%s. The series there are: %s.", parts[1L],
          if (!is.na(near)) sprintf(" (did you mean %s?)", near) else "",
          if (length(all)) paste(all, collapse = ", ") else "(none found)")
}

# The template file of "<series>/<template>": with `study_dir`, the study's
# copy (spec/series/<series>/templates/<template>.yml) and nothing else; else
# the first series folder that has it (the option tflspec.series_dir, the
# company packages' series, the package's own series: .series_search()).
.template_file <- function(template, study_dir = NULL) {
  # (a report's several templates: each one's file, the first's given --
  # they are of one series folder)
  parts <- .tpl_name_parts(template)
  if (length(parts) > 1L) {
    return(vapply(parts, .template_file, "", study_dir = study_dir, USE.NAMES = FALSE)[[1L]])
  }
  # (an old built-in style name, bare or after a series: it is never read)
  old <- sub("^.*/", "", as.character(template)[1L])
  if (.is_old_style_name(old)) .old_style_stop(old, sprintf("template %s", template))
  # (an old name of the bundled series' templates, canon 12-14)
  .tpl_old_name_check(template, sprintf("template %s", template), study_dir)
  if (!is.character(template) || length(template) != 1L || !grepl("^[^/]+/[^/]+$", template)) {
    stop(sprintf("template %s: write <series>/<template>, e.g. \"tflspec_v1/t_summary\".",
                 encodeString(as.character(template)[1L], quote = "\"")), call. = FALSE)
  }
  parts <- strsplit(template, "/", fixed = TRUE)[[1L]]
  if (!grepl("^[a-z][a-z0-9_]*$", parts[1L])) {
    stop(sprintf("series %s: a series name is lower case letters, digits and _, starting with a letter.",
                 encodeString(parts[1L], quote = "\"")), call. = FALSE)
  }
  if (!is.null(study_dir)) {
    f <- .series_template_file(file.path(.study_series_root(study_dir), parts[1L]), parts[2L])
    if (file.exists(f)) return(f)
    # (a retired template: its replacement, not a copy that cannot be made)
    note <- .series_retired_note(template)
    if (nzchar(note)) {
      stop(sprintf("template %s is not copied into the study (no %s): %s.", template, f, note),
           call. = FALSE)
    }
    stop(.template_missing_text(study_dir, template, parts), call. = FALSE)
  }
  dirs <- .series_search_dirs()
  dirs <- dirs[nzchar(dirs)]
  for (d in dirs) {
    f <- .series_template_file(file.path(d, parts[1L]), parts[2L])
    if (file.exists(f)) return(f)
  }
  note <- .series_retired_note(template)
  stop(sprintf("template %s: no file %s in the series folders (%s).%s", template,
               .series_template_file(parts[1L], parts[2L]),
               paste(dirs, collapse = ", "), if (nzchar(note)) paste0(" ", note, ".") else ""),
       call. = FALSE)
}

# The `groups:` of the series a template file belongs to (its folder's
# series.yml, next to templates/); NULL when it writes none
.arg_series_groups <- function(file) {
  .once("series_groups", file, function() .arg_series_groups_now(file))
}
.arg_series_groups_now <- function(file) {
  f <- .series_spec_file(dirname(dirname(file)))
  if (!file.exists(f)) return(NULL)
  .yaml_read(f, handlers = .arg_yaml_handlers())[["groups"]]
}

# A template's definition as tfl_arg_defs() reads it: its `extends:` chain
# folded (.tpl_def()), each tag a tfl_tagged value; attribute "file" the
# leaf's file
.template_read <- function(template, study_dir = NULL) {
  .tpl_def(template, study_dir, tags = "arg")
}

#' The definitions of the arguments a card takes
#'
#' One definition of every argument, for the function cards and the
#' templates' cards alike: the screen (tflplanner) and the AI kit read this
#' table only.  A function card calls a function of the function dictionary
#' (`inst/spec/schema.yml`)
#' or one of its two row cards (`"data"`, `"analysis"`); a template is one
#' large card made from its `params:`.
#'
#' @param fn A function of the schema (`"plan_cells"`), or `"data"` (the keys
#'   of a `data:` row) or `"analysis"` (the keys of an analysis item).  A
#'   schema function in the card table `inst/spec/arg_tiers.csv` (`fn`,
#'   `arg`, `tier`) takes its arguments' `tier` from it: the arguments it
#'   lists are the function's `key` ones (in place of its `visible:` list
#'   and `main: true`), the rest folded; a `tier:` written in schema.yml
#'   wins.  Give `fn` or `template`, one of the two; a function the schema
#'   does not have is an error.
#' @param template A template, `"<series>/<template>"` (`"tflspec_v1/t_summary"`).
#'   Its file is found in the series folders: the option `tflspec.series_dir`
#'   (tflplanner sets it to its home's `standards/series/`), the company
#'   packages' (the option `tflspec.series_packages`), the series tflspec ships.
#' @param study_dir A study folder: the template is read from the study's
#'   copy (`tflplanner::tfl_copy_templates()`) instead, a template of the study's own
#'   (copied with `as`) too.  `NULL` (default) for the series folders.
#' @return A data frame, one row an argument in the definition's order (the
#'   card's order); a schema function with `...` (its `dots:`) has a last
#'   row `...`, of the dots' type.  Its attribute `"groups"` is the card's
#'   groups in their order, a data frame `id`, `label_en`, `label_ja` from
#'   the function's `groups:` list or, for a template, its series'
#'   `series.yml` (a template's own `groups:` replaces it), entries `{id: ,
#'   label: {en: , ja: }}`; no rows when none is written (one unnamed
#'   group).  For `fn`, its attribute `"fn"` is the function's one-row data
#'   frame of [tfl_fn_defs()] (its join, the argument the pipe fills, what
#'   it gives; `"data"` is the `data_row` row), `NULL` when it has none.
#'   The columns:
#'   \describe{
#'     \item{name}{the argument.}
#'     \item{label_en, label_ja}{its label, from `label: {en: , ja: }`; a
#'       plain `label:` is English (`label_ja` `NA`); `NA` when there is none.}
#'     \item{help_en, help_ja}{its help, from `help: {en: , ja: }` or a
#'       plain `help:` (English), else the description.}
#'     \item{step}{`data`, `analysis`, `content` or `page`: the card's part.}
#'     \item{group}{the id of its group (one of the attribute `"groups"`),
#'       from `group:`; groups divide a step.  `NA`: the unnamed group.}
#'     \item{input}{`pick`, `text`, `condition`, `table` or `r` (an R
#'       expression, the one form whose field can be written in R; the
#'       default for a type `r`, `formula` or `guard`; `condition` is what a
#'       definition such as a `where` writes as its `input:`).}
#'     \item{type}{the data type, in the schema's notation: `logical`,
#'       `number`, `string`, `r`, `column`, `level`, `list<...>` (several),
#'       `enum[a|b]`, `map<...>`, `vec<...>`, `rows<...>` (a table),
#'       `template`, and their unions with `|`.}
#'     \item{required}{`TRUE` for an argument that has no default and must be
#'       given.}
#'     \item{default}{(a list column) the default as written; a tagged value
#'       (`!series K`, `!study K`, `!study {key: K, fallback: V}`, `!fixed v`, `!r`) is a `tfl_tagged` object.
#'       It is resolved for a study by [tfl_template_resolve()].  A schema
#'       function's argument with no default written takes the function's own
#'       default when that is one `TRUE` or `FALSE` and the argument's type is
#'       a logical kind; any other formal default gives none.}
#'     \item{default_kind}{`value`, `study`, `series`, `unset` or `fixed`;
#'       `NA` when there is no default.}
#'     \item{unset}{what "(none)" (`!unset`) does, from `unset:` (the words
#'       of a template parameter): `omit` (the argument is left out), `step_off`
#'       (its step is not made) or `stop` (it needs a value: "(none)" is not
#'       offered); by default `stop` for a required argument, else `omit`.}
#'     \item{choices}{(a list column) the sources of the choices, in order:
#'       the closed words of [tfl_choice_sources()] (14: `vars(<data>)`,
#'       `levels(<var>)`, `codelist(<name>)`, `columns(<object>)`,
#'       `populations`, `study_data`, `objects(<kind>)`, `stats`,
#'       `format_sets`, `styles`, `figure_style(<palette|marker>)`, `tokens`,
#'       `fixed`, `from_args(<arg>, ...)`).  Another word stops; an old
#'       word (`report_data`, `ard`, `study_info`) stops naming the new one,
#'       and so does `levels(<arg>)` of an argument of the card (write
#'       `levels(from_args(<arg>))`).}
#'     \item{values}{(a list column) the fixed values (`fixed`, an `enum`).
#'       `values:` writes each as a value or `{value: , label: {en: , ja: }}`.}
#'     \item{value_labels}{(a list column) the values' labels, a data frame
#'       `value`, `label_en`, `label_ja` (from the values' `label:` or the
#'       argument's `labels:` map, value: label); `NULL` when none has one.}
#'     \item{free}{`TRUE` for a pick that also takes a value not in the list;
#'       `NA` where this does not apply.}
#'     \item{ordered}{`TRUE` for a pick of several whose order matters; `NA`
#'       where this does not apply.}
#'     \item{columns}{(a list column) a table's columns, defined the same way;
#'       `"params"` for a template's conditions table (its columns are the item's
#'       `params:`); in a list, an unnamed `"params"` marks where the item's
#'       params go (an item's conditions: `"params"`, `where`, an optional
#'       `analysis_id`).  A named column's definition also has `label_en`,
#'       `label_ja`, `help_en`, `help_ja`, from its own `label:` / `help:`
#'       or the argument's `labels:` map (column: label).  A `map<K, V>`'s
#'       two columns are written `columns: {key: {label: }, value: {label: }}`;
#'       a value that is itself a map has its own `columns:` (the same form).}
#'     \item{new_row}{(a list column) a table's values for a row the user
#'       adds, by column (`new_row: {key: subgroup}`); `NULL` when none.  Each
#'       name must be one of the argument's `columns:`.}
#'     \item{fixed_rows}{(a list column) a template's table param: the rows
#'       the template writes with fixed values next to its `"{name}"` (the
#'       ALL row of forest_hr's conditions), a data frame whose attribute
#'       `"position"` gives each row's place, `"before"` or `"after"` the
#'       report's rows; `NULL` otherwise.}
#'     \item{tier}{the display attribute: `required` (must be given),
#'       `key` (shown even at its default), `usual` or `other` (both shown
#'       folded).  A schema
#'       function's argument in its `visible:` list or marked `main: true` is
#'       `key`.}
#'     \item{passes_to}{(a list column) where the value goes, as written in
#'       `passes_to:`:
#'       `"<fn>.<arg>"` or `"<fn>.<arg>.<name>"`, the study keys' grammar,
#'       one or several; empty for none.}
#'     \item{member_of}{the list argument it is a member of (written
#'       `member_of:`, after its parent); `NA` otherwise.}
#'     \item{role}{the argument's role (`role:`, one argument a card at
#'       most): `"population"`, a template's analysis set; `"source"`, a
#'       data row's source dataset (`fn = "data"`: `from`); `"group"`, a
#'       template's groups' variable (the treatment); `"records"`, a
#'       template's records' dataset when it picks two datasets (the other
#'       is the subjects'); `NA` otherwise.  A role param's pick takes only
#'       the listed values (`free` is `FALSE`).}
#'     \item{rows}{(`fn = "data"` only) the kind of data row the key is
#'       for: `"subject"` (a row with `population`), `"records"` (a row
#'       with `subjects_in`) or `"all"`.}
#'     \item{sample}{(a list column) a template argument's sample value
#'       (`sample:`): a typical value to edit for each study, which
#'       [tfl_report_params()] writes in a new report; it is no default and
#'       is never used in resolving.  `NULL` when none.  An argument with a
#'       `default:` value takes none.}
#'     \item{min,max}{(numeric columns) the range a number or integer
#'       argument takes, both ends inside (`min:`, `max:`); `NA` for an end
#'       not written.}
#'     \item{instead_of}{(a list column) the arguments this one takes the
#'       place of (`instead_of:`):
#'       a report gives this one or those.  Empty for none.}
#'     \item{only_with}{(a list column) the arguments this one needs
#'       (`only_with:`; `by_heading`: `by`): a report that gives this one
#'       gives those too.  Empty for none.}
#'     \item{placeholders}{(a list column) a text's placeholders
#'       (`placeholders:`): the names of the
#'       placeholders it takes for each column's own value (`col`: `{col}`,
#'       `{col1}` ...).  A text with none of them prints the same over every
#'       column.  Empty for none.}
#'     \item{description}{one line.}
#'     \item{editor}{the tflplanner special editor the definition names, from
#'       `editor:`: one of `roles`, `cells`, `header_lines`, `digits`,
#'       `levels`, `sort_keys` (no other word is taken); `NA` when none (the
#'       planner draws the field from `input` and `type`).  A row with an
#'       editor still has its `input`, the value form for the CUI and the AI
#'       kit.  A schema function's `dots:` may write it too (the `...` row).}
#'     \item{dots_style}{the `...` row only: `named` (the item's other keys are
#'       the entries, by name) or `positional` (the entries are the value of
#'       the one key `dots_key`), from the `dots:` entry's `style:`; `NA` on
#'       every other row.}
#'     \item{dots_key}{the `...` row only: the key of positional dots
#'       (`plan_sort`: `keys`); `NA` for named dots and on other rows.}
#'     \item{dots_map}{the `...` row only: `TRUE` when R code may also give
#'       the entries as one named vector (`plan_labels(c(AGE = "Age"))`);
#'       `NA` on other rows.}
#'   }
#'
#'   A definition stops, saying what to write, for an unknown `tier` or
#'   `unset` or `editor` word, a `group` not in `groups:`, a `member_of` that is not
#'   another argument, a malformed `passes_to`, a label or help that is
#'   neither a text nor `{en: , ja: }`, and a choice word outside the 14.
#' @seealso [tfl_schema()] (the schema's functions), [tfl_choice_sources()] (the choice
#'   sources), [tfl_template_resolve()]
#'   (a report's template with its values filled in, and where each came from).
#' @examples
#' d <- tfl_arg_defs(fn = "analysis")
#' d[, c("name", "input", "type", "tier")]
#' head(tfl_arg_defs(fn = "plan_cells")[, c("name", "input", "type")])
#' @export
tfl_arg_defs <- function(fn = NULL, template = NULL, study_dir = NULL) {
  if (is.null(fn) == is.null(template)) {
    stop("tfl_arg_defs(): give `fn` or `template`, one of them.", call. = FALSE)
  }
  if (!is.null(template)) {
    y <- .template_read(template, study_dir)
    # the groups: the series' series.yml (one list for all its templates,
    # canon db1bae9); a template's own groups: replaces it
    groups <- y[["groups"]] %||% .arg_series_groups(attr(y, "file"))
    # (kept by what it is made from, the definition and its groups: every
    # resolve of a report made the same table again, tflspec#1377)
    key <- rlang::hash(list(template, y, groups))
    hit <- .arg_defs_memo[[key]]
    if (!is.null(hit)) return(hit)
    said <- FALSE
    out <- withCallingHandlers(.arg_defs_template(template, y, groups),
                               warning = function(w) said <<- TRUE,
                               message = function(m) said <<- TRUE)
    if (!said) {
      if (length(.arg_defs_memo) > 500L) rm(list = ls(.arg_defs_memo, all.names = TRUE), envir = .arg_defs_memo)
      .arg_defs_memo[[key]] <- out
    }
    return(out)
  }
  fn <- as.character(fn)[1L]
  if (identical(fn, "data")) {
    defs <- .data_row_arg_defs()
    out <- .arg_table(defs, "data", "data row")
    # (the kind of data row a key is for, `rows:`: subject, records or all)
    out$rows <- vapply(defs, function(d) d$rows, "", USE.NAMES = FALSE)
    attr(out, "fn") <- .fn_def_row(fn)
    return(out)
  }
  if (identical(fn, "analysis")) {
    out <- .arg_table(.analysis_item_arg_defs(), "analysis", "analysis item")
    attr(out, "fn") <- .fn_def_row(fn)
    return(out)
  }
  ent <- tfl_schema(fn)
  if (is.null(ent)) {
    stop(sprintf("tfl_arg_defs(): %s is not a function of the schema.",
                 encodeString(fn, quote = "\"")), call. = FALSE)
  }
  args <- .arg_schema_key(.arg_schema_fill(.arg_schema_dots(ent$args %||% list(), ent$dots)),
                          ent$visible, fn)
  args <- .arg_formal_defaults(args, ent$formal_defaults)
  # (an argument the schema says is not offered, `offered: false`, is no field: the cards and
  # the AI kit do not show it -- plan_digits()' `rounding`, options.yml's)
  args <- args[!vapply(args, function(d) is.list(d) && isFALSE(d$offered), NA)]
  step <- if (fn %in% .arg_page_fns) "page" else .arg_step_for_stage(ent$stage)
  out <- .arg_table(args, step, fn, ent[["groups"]])
  attr(out, "fn") <- .fn_def_row(fn)
  out
}

# The names a report's `template:` map keeps for itself, which no argument can have
# (any other name is free: `version`, `series` and `label` work as arguments)
.template_reserved_params <- c("name", "args")

# A template's argument table (tfl_arg_defs(template = )): `y` its definition
# (.template_read()), `groups` its card's groups
.arg_defs_template <- function(template, y, groups) {
  defs <- y$params %||% list()
  if (!is.list(defs) || (length(defs) && is.null(names(defs)))) {
    stop(sprintf("template %s: params: is a map of argument definitions.", template),
         call. = FALSE)
  }
  # (a report's `template:` holds `name:` and the arguments side by side, and
  # its old `args:` form is refused: an argument of these names could never be given)
  reserved <- intersect(names(defs), .template_reserved_params)
  if (length(reserved)) {
    stop(sprintf("template %s: params: `%s` cannot be an argument's name: a report's `template:` takes %s as its own keys, beside the arguments. Choose another name for it.",
                 template, reserved[[1L]], paste0("`", .template_reserved_params, ":`", collapse = ", ")),
         call. = FALSE)
  }
  out <- .arg_table(defs, "analysis", sprintf("template %s", template), groups)
  y$params <- NULL
  y[["groups"]] <- NULL
  out$fixed_rows <- I(.arg_fixed_rows(y, out$name))
  out
}
.arg_defs_memo <- new.env(hash = TRUE, parent = emptyenv())

# An argument whose definition writes no `default` takes the function's own
# default when that is one non-NA logical (`formal_defaults`, from
# .schema_add_formals()) and the argument's type is a logical kind (its
# deciding member is `logical`), as the planner's card does.  A written
# default wins; `...` gets none; a required argument keeps its tier, so
# `required` does not change.
.arg_formal_defaults <- function(args, formal_defaults) {
  for (n in setdiff(names(formal_defaults), "...")) {
    d <- args[[n]]
    v <- formal_defaults[[n]]
    if (!is.list(d) || "default" %in% names(d) || isTRUE(d$required) ||
        identical(d$tier, "required")) next
    if (!(is.logical(v) && length(v) == 1L && !is.na(v)) ||
        !identical(.type_deciding(as.character(d$type %||% "string")), "logical")) next
    args[[n]]["default"] <- list(v)
  }
  args
}

# A schema function's `...` (its `dots:`): one row, last, with the dots'
# type and description; an args entry `...` (its label) adds to it.  No
# dots: an args entry `...` stays as written.  An args entry with no type
# of its own names what the dots take (the positional dots' `key:`, a
# named dots' name: plan_sort keys, plan_filter where, plan_cells
# default): it takes the dots' type
.arg_schema_dots <- function(args, dots) {
  if (!is.list(dots)) return(args)
  for (n in setdiff(names(args), "...")) {
    if (is.list(args[[n]]) && is.null(args[[n]]$type)) {
      args[[n]]$type <- dots$type %||% "string"
      if (is.null(args[[n]]$input)) args[[n]]$input <- dots$input
    }
  }
  d <- list(type = dots$type %||% "string", description = dots$description %||% "")
  if (!is.null(dots$input)) d$input <- dots$input
  if (!is.null(dots$choices)) d$choices <- dots$choices
  if (!is.null(dots$values)) d$values <- dots$values
  if (isTRUE(dots$free)) d$free <- TRUE
  if (!is.null(dots$label)) d$label <- dots$label
  if (!is.null(dots$editor)) d$editor <- dots$editor
  d$dots_style <- dots$style %||% NA_character_
  d$dots_key <- dots$key %||% NA_character_
  d$dots_map <- isTRUE(dots$map)
  own <- args[["..."]]
  if (is.list(own)) for (k in names(own)) d[k] <- list(own[[k]])
  args[["..."]] <- NULL
  args[["..."]] <- d
  args
}

# A schema function's display attributes (`tier`): a function in the card
# table (inst/spec/arg_tiers.csv, spec 1-22-8-1 SR1341) takes its rows --
# the arguments listed are its whole `key` set, the rest folded; another
# function's `key` comes from its `visible:` list and its arguments'
# `main: true`.  A tier written in schema.yml and a required argument keep
# theirs.
.arg_schema_key <- function(args, visible, fn = NULL) {
  tab <- .arg_tier_table()
  rows <- if (!is.null(fn)) tab[tab$fn == fn, , drop = FALSE]
  visible <- as.character(unlist(visible))
  for (n in names(args)) {
    d <- args[[n]]
    if (!is.list(d) || !is.null(d$tier) || isTRUE(d$required)) next
    if (length(rows) && nrow(rows)) {
      if (n %in% rows$arg) args[[n]]$tier <- rows$tier[match(n, rows$arg)]
    } else if (n %in% visible || isTRUE(d$main)) {
      args[[n]]$tier <- "key"
    }
  }
  args
}

# The card table of display attributes: fn, arg, tier (read once)
.arg_tier_store <- new.env(parent = emptyenv())
.arg_tier_table <- function() {
  if (is.null(.arg_tier_store$tab)) {
    f <- system.file("spec", "arg_tiers.csv", package = "tflspec")
    .arg_tier_store$tab <- if (nzchar(f)) {
      .csv_read(f, colClasses = "character", stringsAsFactors = FALSE)
    } else {
      data.frame(fn = character(), arg = character(), tier = character())
    }
  }
  .arg_tier_store$tab
}
