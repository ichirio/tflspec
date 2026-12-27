# ============================================================================
#  The type of each key's value (spec ch.9, SR0008): the key's definition
#  has a type and tfl_check_spec() reports a value that is not of it as an
#  `error`.  The types of study.yml's own keys are in
#  inst/spec/study_fields.yml (the `type` of each field); the other files'
#  keys are `.spec_key_types` below -- one row a key of .spec_keys
#  (R/spec_keys.R), so a key added there gets its check by its row here (a
#  test fails until it has one).
#
#  A type is one word or several joined by `|` (the value is any of them):
#    text     one value: a string or a number (`phase: 3`)
#    integer  one whole number
#    logical  `true` or `false`
#    map      keys with values (an empty map too)
#    list     a sequence of values (an empty one too)
#    code     one text of R code (a block text)
#    any      no check (the key's value is a form of its own, or it has not
#             one type yet): its row says so, it is not forgotten
#  A value written as `!r`, `!unset` ... is not looked at (what it is is
#  known when it runs).  A `key:` with no value is not looked at either.
#  A sequence of one text reads as that text (the YAML reader), so
#  `study_id: [A]` is the text A.
# ============================================================================

.spec_key_types <- local({
  t <- function(p, keys, type) data.frame(part = p, key = keys, type = type, stringsAsFactors = FALSE)
  rbind(
    t("settings", c("output_path", "program_dir", "file", "adam_levels_file"), "text"),
    t("settings", c("program", "adam_levels", "adam_levels_applied", "treatment", "sd_missing",
                    "formats", "format_sets"), "any"),
    t("settings", "params", "map"),
    t("ai", c("run", "language", "shell_footnotes"), "text"),
    t("ai", c("requests_per_chat", "max_rounds", "repair_rounds"), "integer"),
    t("ai", "connection", "text"),
    t("ai", c("carry", "shell_code"), "text|list"),
    t("ai", "review", "map|text"),
    t("keys", c("id", "source", "study_id"), "any"),
    t("report", c("spec_version"), "integer"),
    t("report", c("id", "kind", "label"), "text"),
    t("report", "template", "text|map"),
    t("report", c("codelists", "tokens", "page", "ai"), "map"),
    t("report", c("data", "analysis"), "map|list"),
    t("report", "content", "list|code"),
    t("report", "note", "any"),
    t("report", "ggplot2_version", "text"),
    t("report_ai", c("assumptions", "confirm"), "any"),
    t("defaults", "spec_version", "integer"),
    t("defaults", c("codelists", "adam_meta", "figure_style"), "map"),
    t("options", "spec_version", "integer"),
    t("options", c("rounding"), "text"),
    t("options", c("tokens", "options"), "map"),
    t("template", "spec_version", "integer"),
    t("template", c("name", "label"), "any"),
    t("template", "ai", "logical"),
    t("template", "extends", "text|list"),
    t("template", c("params", "groups", "derive", "check", "data", "analysis", "content", "page",
                    "figure_style"), "any"),
    # spec/data.yml's sets, a series' series.yml and a `page:` line: closed
    # lists (SR0004); their values are read where they are used, no type yet
    t("data_yml", "spec_version", "integer"),
    t("data_yml", c("datasets", "populations", "records", "objects", "groups"), "any"),
    t("data_datasets", c("dataset", "level", "path", "derive"), "any"),
    t("data_populations", c("id", "dataset", "where", "derive", "label"), "any"),
    t("data_records", c("id", "dataset", "where", "label", "any_label"), "any"),
    t("data_objects", c("id", "code", "label"), "any"),
    t("data_groups", c("id", "label", "levels"), "any"),
    t("data_levels", c("level", "where"), "any"),
    t("series_yml", c("spec_version", "name", "package", "label", "released", "needs", "fixes",
                      "values", "descriptions", "codelists", "groups", "styles"), "any"),
    t("page_line", c("left", "center", "right", "row_height_twips"), "any"))
})

# The types of every part: study.yml's fields from inst/spec/study_fields.yml
# (its `type`; a `timestamp` is any one value), the rest as above
.spec_key_types_all <- function() {
  s <- .study_fields_table()
  ty <- ifelse(s$type == "timestamp", "text", s$type)
  rbind(data.frame(part = "study", key = s$key, type = ty, stringsAsFactors = FALSE), .spec_key_types)
}

# Is the value `x` of the type(s) `type`?  A value the reader makes lazy
# (`!r`, `!unset`, a call) is not looked at
.spec_type_fits <- function(x, type) {
  if (is.null(x) || inherits(x, c("tfl_call", "tfl_item", "tfl_r", "tfl_unset"))) return(TRUE)
  one <- function(ty) {
    switch(ty,
      any = TRUE,
      text = is.atomic(x) && length(x) == 1L && !is.logical(x) && !is.na(x),
      integer = is.numeric(x) && length(x) == 1L && !is.na(x) && x == round(x),
      logical = is.logical(x) && length(x) == 1L && !is.na(x),
      map = .is_map(x) || (is.list(x) && !length(x)),
      list = is.list(x) && is.null(names(x)) || (is.atomic(x) && !is.null(x)),
      code = is.character(x) && length(x) == 1L,
      TRUE)
  }
  any(vapply(strsplit(type, "|", fixed = TRUE)[[1L]], one, TRUE))
}

# What `x` is, for the message
.spec_type_found <- function(x) {
  if (.is_map(x)) return(sprintf("a map (keys %s)", paste0("`", utils::head(names(x), 5L), "`", collapse = ", ")))
  if (is.list(x) || length(x) != 1L) return(sprintf("a list of %d value%s", length(x), if (length(x) == 1L) "" else "s"))
  if (is.logical(x)) return(sprintf("%s (true or false)", tolower(as.character(x))))
  if (is.numeric(x)) return(sprintf("the number %s", format(x)))
  sprintf("the text \"%s\"", as.character(x))
}

# What a type is, for the message
.spec_type_words <- function(type) {
  w <- c(text = "a text (one value)", integer = "a whole number", logical = "true or false",
         map = "a map (keys with values)", list = "a list", code = "R code (one text)")
  paste(unname(w[strsplit(type, "|", fixed = TRUE)[[1L]]]), collapse = " or ")
}

# The keys of the map `x` (`part`, at `path` in `file`) whose value is not of
# the key's type: a problems frame (.spec_key_type_rows()).  The maps under
# it that are a part of their own (`sub`, the part by key) are looked at too
.spec_key_type_find <- function(x, part, file, path = character(), sub = list()) {
  out <- list()
  if (!.is_map(x)) return(out)
  ty <- .spec_key_types_all()
  ty <- ty[ty$part == part, , drop = FALSE]
  for (k in names(x)[nzchar(names(x))]) {
    i <- match(k, ty$key)
    if (!is.na(i) && !.spec_type_fits(x[[k]], ty$type[i])) {
      out[[length(out) + 1L]] <- data.frame(
        file = file, key = paste(c(path, k), collapse = ": "), type = ty$type[i],
        found = .spec_type_found(x[[k]]), stringsAsFactors = FALSE)
    }
    if (!is.null(sub[[k]])) {
      out <- c(out, .spec_key_type_find(x[[k]], sub[[k]], file, c(path, k)))
    }
  }
  out
}

# tfl_check_spec() rows (`error`, part "file") for the values in the YAML
# file `f` (`part`: "study", "report", "defaults", "options" or "template")
# that are not of their key's type: one row a key -- the file, the key, the
# type it takes, what was found.  A file that does not read gives none (its
# own row says so).
.spec_key_type_rows <- function(f, part, output_id = NA_character_) {
  if (!file.exists(f)) return(.check_rows())
  y <- tryCatch(.yaml_read_file(f, handlers = .yaml_handlers()), error = function(e) NULL)
  sub <- switch(part,
                study = list(settings = "settings", ai = "ai", keys = "keys"),
                report = list(ai = "report_ai"),
                list())
  p <- .spec_key_type_find(y, part, basename(f), sub = sub)
  if (!length(p)) return(.check_rows())
  p <- do.call(rbind, p)
  .check_rows(output_id = output_id, part = "file", item = paste0(p$file, ": ", p$key), level = "error",
              message = sprintf("`%s` takes %s; found %s.", p$key, vapply(p$type, .spec_type_words, ""),
                                p$found))
}

# The rows of the study's own files (study.yml, defaults.yml, options.yml,
# the templates its series copies hold)
.spec_key_type_study_rows <- function(dir) {
  if (is.null(dir)) return(.check_rows())
  rows <- list(
    .spec_key_type_rows(.study_path("study", dir), "study"),
    .spec_key_type_rows(.study_path("defaults", dir), "defaults"),
    .spec_key_type_rows(.study_path("options", dir), "options"))
  sd <- .study_path("series", dir)
  if (dir.exists(sd)) {
    for (f in list.files(sd, "[.]ya?ml$", recursive = TRUE, full.names = TRUE)) {
      if (basename(dirname(f)) == "templates") rows[[length(rows) + 1L]] <- .spec_key_type_rows(f, "template")
    }
  }
  do.call(rbind, rows)
}
