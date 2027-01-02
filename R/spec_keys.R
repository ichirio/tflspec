# ============================================================================
#  The keys each SPEC file takes: one closed list (canon 11-28 :465,
#  spec-keys-v2.md 2-4).  Every reader, writer and check reads it: study.yml
#  (its top level, `settings:`, `ai:`, `keys:`) and a report file (its top
#  level, its `ai:`; the maps of its analysis step and its data lines by
#  .yaml_known_keys).  A key a file does not
#  take stops at read time: every such key of one file in one classed
#  error, `tflspec_spec_keys` (of the family `tflspec_spec_form`, as
#  `tflspec_old_form` is), its fields `file`, `keys` (the key paths) and
#  `problems` (a row a key: what it is, what to do).  Each key's line ends
#  in what to do -- a typo (the nearest name), an old form (its line of the
#  old forms' table, .old_form_text(): what to write instead),
#  your own memo (`note:` or a `#` comment), a new need (an Issue) -- and
#  the keys the file takes follow.  tfl_check_spec() gives the same rows.
#  No key is dropped in silence and none is only warned of.
# ============================================================================

# The keys: `part`, the map they are keys of ("study", study.yml's top
# level, and its maps "settings", "ai", "keys"; "report", a report file's
# top level, and its "report_ai"); `key`; for a report, `kinds`, the kinds
# that have it ("" every kind), and `field`, a part tfl_output() itself
# holds (the rest ride on the report as they are).  A report's keys are in
# the order the writer writes them (canon 11-28 CANON-3): the file's form
# (spec_version, spec SR0011: read and checked, not held), who it is (id,
# kind, label), the layers it picks (template, style, extends), the named
# things several steps use (codelists), the steps (data, analysis,
# content, page), the rest, the run control (last_step).  `last_step` takes only `page` until the steps are
# built (canon 11-10 :338).  `step`: a report key that is one of its steps
# (what a report's code list is used in: .cl_step_parts()); `obj`, the name
# the read tfl_output() object holds it under (`analysis:` is `$ard`).
.spec_keys <- local({
  part <- function(p, keys, kinds = "", field = FALSE, step = FALSE, obj = keys) {
    data.frame(part = p, key = keys, kinds = kinds, field = field, step = step, obj = obj,
               stringsAsFactors = FALSE)
  }
  rbind(
    # (the "study" part is inst/spec/study_fields.yml: .spec_keys_all())
    part("settings", c("output_path", "program_dir", "program", "file", "adam_levels",
                       "adam_levels_file", "adam_levels_applied", "treatment", "sd_missing",
                       "formats", "format_sets", "params")),
    part("ai", c("run", "review", "language", "requests_per_chat", "carry", "max_rounds",
                 "connection", "repair_rounds", "shell_footnotes", "shell_code")),
    part("keys", c("id", "source", "study_id")),
    part("report", "spec_version"),
    part("report", c("id", "kind", "label"), field = TRUE),
    part("report", "template", step = TRUE),
    part("report", "codelists", field = TRUE),
    part("report", "data", field = TRUE, step = TRUE),
    part("report", "analysis", field = TRUE, step = TRUE, obj = "ard"),
    part("report", "content", field = TRUE, step = TRUE),
    part("report", c("tokens", "page"), field = TRUE),
    part("report", "ggplot2_version", kinds = "figure"),
    part("report", c("note", "ai")),
    part("report_ai", c("assumptions", "confirm")),
    # spec/defaults.yml: the whole study's things; its page and content
    # defaults are the study's copy of the series (plan 23, P4), its ARD
    # statistics the part file ard_statistics.yml (T1 2a)
    part("defaults", c("spec_version", "codelists", "adam_meta", "figure_style")),
    # spec/options.yml (review doc section 3): the study's rounding, the
    # company's tokens and the options that are not a look (plan 21.12)
    part("options", c("spec_version", "rounding", "tokens", "options")),
    # a template definition (R/tpl_chain.R; plan 21): it extends its style
    # (`style:` an old form); its kinds come from its blocks and cards
    # (inst/spec/kinds.yml), `kind:` an old form; `ai: false` keeps it out of
    # the AI's candidates (a sample: tflspec 1-5-8, SR1198)
    part("template", c("spec_version", "name", "label", "ai", "extends", "params", "groups", "derive", "check", "data",
                       "analysis", "content", "page", "figure_style")),
    # spec/data.yml (the data catalog: its sheets' columns, `id` for the
    # sets' own id) and a series' series.yml: closed lists (SR0004)
    part("data_yml", c("spec_version", "datasets", "populations", "records", "objects", "groups")),
    part("data_datasets", c("dataset", "level", "path", "then")),
    part("data_populations", c("id", "dataset", "where", "derive", "label")),
    part("data_records", c("id", "dataset", "where", "label", "any_label")),
    part("data_objects", c("id", "code", "label")),
    part("data_groups", c("id", "label", "levels")),
    part("data_levels", c("level", "where")),
    part("series_yml", c("spec_version", "name", "package", "label", "released", "needs", "fixes",
                         "values", "descriptions", "codelists", "groups", "styles")),
    # a `page:` line's cells (R/spec_report.R .page_band())
    part("page_line", c("left", "center", "right", "row_height_twips")))
})

# The keys of every part: study.yml's top level from the field definitions
# (inst/spec/study_fields.yml, tfl_study_fields()), the rest as above
# (made once: both tables are the package's own; every map a report has
# asks for it)
.spec_keys_memo <- new.env(parent = emptyenv())
.spec_keys_all <- function() {
  if (!is.null(.spec_keys_memo$all)) return(.spec_keys_memo$all)
  s <- .study_fields_table()
  study <- data.frame(part = "study", key = s$key, kinds = "", field = FALSE, step = FALSE,
                      obj = s$key, stringsAsFactors = FALSE)
  .spec_keys_memo$all <- rbind(study, .spec_keys)
}

# The old keys, by the map they were keys of, and their old form
# (.old_forms(): where each moved)
.spec_keys_old <- local({
  # one line per old key: the map it was a key of, the key, its old form
  rows <- list(
    c("study", "setup", "study_setup"),
    c("data_datasets", "derive", "datasets_derive"),
    c("study", "series_settings", "series_settings"),
    c("study", "series", "study_series"),
    c("settings", "titles_at", "titles_at"),
    c("settings", "footnotes_at", "footnotes_at"),
    c("settings", "rounding", "settings_rounding"),
    c("settings", "shell_code", "settings_shell_code"),
    c("settings", "style", "settings_style"),
    c("ai", "ask_when", "ai_ask_when"),
    c("ai", "footnotes_at", "ai_footnotes_at"),
    c("ai", "titles_in_header", "ai_titles_in_header"),
    c("keys", "rounding", "ard_study_rounding"),
    c("keys", "output", "ard_study_output"),
    c("report", "population", "population"),
    c("report", "common", "report_common"),
    c("report", "settings", "report_settings"),
    c("report", "ard", "ard_key"),
    c("report", "layers", "report_layers"),
    c("report", "plot", "fig_design_keys"),
    c("report", "plots", "fig_design_keys"),
    c("report", "compose", "fig_design_keys"),
    c("report", "outputs", "report_outputs"),
    c("report", "base", "report_outputs"),
    c("report", "contents", "contents"),
    c("report", "extends", "report_extends"),
    c("report", "style", "report_style"),
    c("report", "last_step", "report_last_step"),
    c("report", "figure", "figure_key"),
    c("defaults", "ai", "defaults_ai"),
    c("defaults", "ard", "defaults_analysis"),
    c("defaults", "analysis", "defaults_analysis"),
    c("defaults", "force", "defaults_force"),
    c("defaults", "options", "defaults_options"),
    c("defaults", "styles", "defaults_styles"),
    c("defaults", "data", "defaults_data"),
    c("defaults", "content", "defaults_content"),
    c("defaults", "page", "defaults_page"),
    c("defaults", "ard_statistics", "defaults_ard_statistics"),
    c("report_page", "tokens", "report_page_tokens"),
    c("template", "defaults", "template_defaults"),
    c("template", "template", "template_template"),
    c("template", "kind", "template_kind"),
    c("template", "style", "template_style"),
    c("template", "figure", "figure_key")
  )
  m <- do.call(rbind, rows)
  data.frame(part = m[, 1L], key = m[, 2L], form = m[, 3L], stringsAsFactors = FALSE)
})

# The keys of `part` (a report's: those of its `kind`); `more`, the keys a
# study's templates add (`settings`: .settings_declared())
.spec_keys_of <- function(part, kind = NULL, more = character()) {
  all <- .spec_keys_all()
  k <- all[all$part == part, , drop = FALSE]
  if (identical(part, "report") && !is.null(kind)) k <- k[!nzchar(k$kinds) | k$kinds == kind, , drop = FALSE]
  unique(c(k$key, more))
}

# The map a part is, as its keys' line names it
.spec_keys_label <- function(part, kind = NULL) {
  switch(part,
         study = "study.yml", settings = "study.yml `settings:`", ai = "study.yml `ai:`",
         keys = "study.yml `keys:`",
         report = if (length(kind) && nzchar(kind)) sprintf("a %s report", kind) else "a report",
         report_ai = "a report's `ai:`", report_page = "a report's `page:`", defaults = "spec/defaults.yml",
         defaults_step = "a step's block of spec/defaults.yml",
         defaults_page = "spec/defaults.yml `page:`",
         defaults_set = "a page set of spec/defaults.yml `styles:`", options = "spec/options.yml",
         template = "a template definition",
         data_yml = "spec/data.yml", data_datasets = "a dataset of spec/data.yml",
         data_populations = "a population of spec/data.yml",
         data_records = "a records row of spec/data.yml",
         data_objects = "an objects row of spec/data.yml",
         data_groups = "a group of spec/data.yml", data_levels = "a group's level of spec/data.yml",
         series_yml = "series.yml", page = "`page:`", page_line = "a line of `page:`",
         part)
}

# The problems' frame: `file`; `key`, the key's path ("settings: file");
# `kind` -- "typo" (`near` the name it is close to), "old_form" (`form` its
# old form), "unknown" (a memo, or a new need), "kind" (a key of another
# kind of report), "shape" (a key the value of another key has), "later"
# (not built yet), "value" (a value the key does not take); `text`, the
# key's line after the path; `more`, lines to write under it ("" none);
# `takes`, the keys its map takes, as a line
.spec_keys_rows <- function(file = character(), key = character(), kind = character(),
                            text = character(), near = NA_character_, form = NA_character_,
                            more = "", takes = NA_character_) {
  n <- length(key)
  if (!n) {
    # (no problem, the common case: the one empty frame, made once)
    if (is.null(.spec_keys_memo$none)) {
      .spec_keys_memo$none <- data.frame(file = character(), key = character(), kind = character(),
                                         near = character(), form = character(), text = character(),
                                         more = character(), takes = character(),
                                         stringsAsFactors = FALSE)
    }
    return(.spec_keys_memo$none)
  }
  data.frame(file = rep_len(file, n), key = key, kind = rep_len(kind, n),
             near = rep_len(near, n), form = rep_len(form, n), text = rep_len(text, n),
             more = rep_len(more, n), takes = rep_len(takes, n), stringsAsFactors = FALSE)
}

# A definition's, options.yml's or data.yml's `spec_version` (SR0011): none is allowed (the
# file is read as of the current form); one is checked by the one rule every file has
# (.spec_version_check): a number, not below the first form, not above this tflspec's.
.spec_version_rows <- function(x, file) {
  if (!is.list(x) || is.null(names(x)) || !"spec_version" %in% names(x)) return(.spec_keys_rows())
  chk <- .spec_version_check(x[["spec_version"]])
  txt <- switch(chk$state,
    bad = "is not one number: write `spec_version: %d` at the top.",
    old = sprintf("is %d, below the form this tflspec reads: write `spec_version: %d` (an old form the file has is said then).",
                  chk$n, .spec_version),
    new = sprintf("is %d; this tflspec reads up to %d. Update tflspec.", chk$n, .spec_version),
    NULL)
  if (is.null(txt)) return(.spec_keys_rows())
  if (chk$state == "bad") txt <- sprintf(txt, .spec_version)
  .spec_keys_rows(file, "spec_version", "version", txt)
}

# Keys still read but no longer written, by part: never in the list of the
# keys a map takes (a draft is told the form to write).  None now.
.spec_keys_unlisted <- list()

# The keys of the map `x` (`part`, at `path` in `file`) that it does not
# take: a frame of .spec_keys_rows().  `kind`, a report's kind; `ok`, the
# keys when the map is not one of .spec_keys (an analysis item ...), with
# `label` its name; `more`, keys a study's templates add; `dir`, the study
# folder (an old form's line names it)
.spec_keys_find <- function(x, part, file, path = character(), kind = NULL, ok = NULL,
                            label = NULL, more = character(), dir = NULL) {
  if (!is.list(x) || is.null(names(x))) return(.spec_keys_rows())
  keys <- names(x)[nzchar(names(x))]
  ok <- unique(ok %||% .spec_keys_of(part, kind, more))
  bad <- setdiff(keys, ok)
  if (!length(bad)) return(.spec_keys_rows())
  pre <- if (length(path)) paste0(paste(path, collapse = ": "), ": ") else ""
  shown <- setdiff(ok, .spec_keys_unlisted[[part]])
  takes <- sprintf("%s takes %s.", label %||% .spec_keys_label(part, kind),
                   paste0("`", shown, "`", collapse = ", "))
  # (a report's maps: its `note:` holds a memo; study.yml, a `#` comment)
  memo <- if (part %in% c("report", "report_ai", "analysis", "data")) {
    "under `note:` or in a `#` comment"
  } else {
    "in a `#` comment"
  }
  kind_shown <- if (length(kind) && !is.na(kind[1L]) && nzchar(kind[1L])) kind[1L] else "?"
  rows <- lapply(bad, function(k) {
    old <- .spec_keys_old$form[.spec_keys_old$part == part & .spec_keys_old$key == k]
    if (length(old)) {
      o <- .spec_keys_old_text(old[1L], x[[k]], dir)
      return(.spec_keys_rows(file, paste0(pre, k), "old_form", .old_form_text(old[1L], o$instead),
                             form = old[1L], more = o$more, takes = takes))
    }
    sk <- .spec_keys_all()
    all_kinds <- sk[sk$part == part & sk$key == k, , drop = FALSE]
    if (nrow(all_kinds)) {
      return(.spec_keys_rows(file, paste0(pre, k), "kind",
                             sprintf("a key of a %s report, not of a %s one; remove it.",
                                     all_kinds$kinds[1L], kind_shown), takes = takes))
    }
    near <- .near_name(k, ok)
    if (!is.na(near)) {
      return(.spec_keys_rows(file, paste0(pre, k), "typo",
                             sprintf("not a key: a typo? did you mean `%s%s:`?", pre, near),
                             near = near, takes = takes))
    }
    .spec_keys_rows(file, paste0(pre, k), "unknown", paste0(
      "not a key. Your own memo: write it ", memo, ". A new need: it is not a key yet, ",
      "ask for it in an Issue."), takes = takes)
  })
  do.call(rbind, rows)
}

# An old key's line beyond its old form's own: `instead`, what to write
# where the key's value says it (NULL: the table's text), and `more`, the
# YAML to write ("" none); `value`, the key's value; `dir`, the study folder
.spec_keys_old_text <- function(form, value, dir = NULL) {
  # (cards' names of the two roundings too: cards.round_type)
  r <- function(v) {
    if (!is.character(v) || length(v) != 1L || is.na(v)) return("sas")
    switch(v, sas = , `round-half-up` = "sas", r = , `round-to-even` = "r", "sas")
  }
  switch(form,
    settings_rounding = list(instead = .rounding_instead(r(value), "and remove the setting"),
                             more = .rounding_yaml(r(value))),
    options_rounding = list(instead = .rounding_instead(r(value), "and remove the option"),
                            more = .rounding_yaml(r(value))),
    # (the `force:` block: its rounding, the one plan_digits card inside)
    defaults_force = list(instead = .rounding_instead(r(.force_old_rounding(value))),
                          more = .rounding_yaml(r(.force_old_rounding(value)))),
    ard_study_rounding = list(instead = .rounding_instead(r(value), "and remove the row"),
                              more = .rounding_yaml(r(value))),
    series_settings = list(instead = .series_settings_instead(value, dir), more = ""),
    # (defaults.yml's `options:`: each key where it goes now, R/spec_options.R)
    defaults_options = .options_old_text(value),
    list(instead = NULL, more = ""))
}

# Raise the problems `p` (.spec_keys_rows()): none, nothing; else, while a
# reader gathers them (.spec_keys_collect()), kept; else they stop
.spec_keys_state <- new.env(parent = emptyenv())
.spec_keys_raise <- function(p) {
  if (!NROW(p)) return(invisible())
  # (a value kept across calls keeps its problems too, to raise them again
  # on a later call: .keep_pure())
  if (!is.null(.spec_keys_state$log)) .spec_keys_state$log <- c(.spec_keys_state$log, list(p))
  if (!is.null(.spec_keys_state$rows)) {
    .spec_keys_state$rows <- rbind(.spec_keys_state$rows, p)
    return(invisible())
  }
  .spec_keys_stop(p)
}

# `expr` evaluated with its problems gathered, not stopped: list(value,
# problems)
.spec_keys_collect <- function(expr) {
  old <- .spec_keys_state$rows
  .spec_keys_state$rows <- .spec_keys_rows()
  on.exit(.spec_keys_state$rows <- old, add = TRUE)
  value <- expr
  list(value = value, problems = .spec_keys_state$rows)
}

# The one stop of the problems `p`, a block a file: the file and each key's
# path and line, the YAML to write under it, then the keys its maps take.
# `spec`, what the read gives with the keys left out (a study that one key
# of study.yml stops still opens in a GUI: cnd$spec)
.spec_keys_stop <- function(p, spec = NULL) {
  files <- unique(p$file)
  msg <- unlist(lapply(files, function(f) {
    q <- p[p$file == f, , drop = FALSE]
    takes <- unique(q$takes[!is.na(q$takes)])
    more <- vapply(q$more, function(m) if (nzchar(m)) {
      paste0("\n", paste0("      ", strsplit(m, "\n", fixed = TRUE)[[1L]], collapse = "\n"))
    } else "", "")
    c(if (all(q$kind %in% "version")) sprintf("%s: its spec_version does not read:", f) else
        sprintf("%s: %s it does not take:", f,
                if (nrow(q) == 1L) "a key" else sprintf("%d keys", nrow(q))),
      sprintf("  - `%s`: %s%s", q$key, q$text, more),
      if (length(takes)) paste0("  ", takes),
      # (a file written by a newer tflspec: its keys may be this one's to come)
      .yaml_newer_text(f))
  }))
  stop(structure(class = c("tflspec_spec_keys", "tflspec_spec_form", "error", "condition"),
                 list(message = paste(msg, collapse = "\n"), call = NULL, file = files,
                      keys = p$key, problems = p, spec = spec)))
}

# The problems as tfl_check_spec() rows: part "file", the item the file and
# the key's path, level error
.spec_keys_check_rows <- function(p, output_id = NA_character_) {
  if (!NROW(p)) return(.check_rows())
  # (the YAML to write, an old form's, below the line)
  more <- ifelse(nzchar(p$more), paste0("\n", p$more), "")
  .check_rows(output_id = output_id, part = "file", item = paste0(basename(p$file), ": ", p$key),
              level = "error", message = paste0("`", p$key, "`: ", p$text, more))
}

# A study's spec where a reader goes on without one: the study read, or,
# when only its keys stop (tflspec_spec_keys), the study read without
# them (the error's `spec`); NULL when it cannot be read
.study_spec_or_null <- function(dir) {
  tryCatch(tfl_read_study_spec(dir),
           tflspec_spec_keys = function(e) e$spec,
           error = function(e) NULL)
}

# ---- study.yml ---------------------------------------------------------------

# The study's `settings:` keys its templates declare they read, beyond the
# list: a series template copied into the study (`!study
# settings.<k>`, `!study {key: settings.<k>, ...}` with its keys in any
# order) -- the study's copies (`dir` the study folder) and the series
# folders of the option tflspec.series_dir
.settings_declared <- function(dir = NULL) {
  out <- character()
  sd <- c(if (!is.null(dir)) file.path(.spec_dir(dir), .study_file("series")),
          as.character(unlist(.ctx("series_dir"))))
  for (s in sd[nzchar(sd) & dir.exists(sd)]) {
    fs <- list.files(s, "\\.ya?ml$", recursive = TRUE, full.names = TRUE)
    # (each file read once for its content: every report's program checks
    # study.yml's form, so a study of 100 reports asked 500 times)
    md5 <- .file_md5(fs)
    for (i in seq_along(fs)) out <- c(out, .settings_declared_in(fs[i], md5[i]))
  }
  k <- regmatches(out, regexpr("settings[.][A-Za-z][A-Za-z0-9_]*", out))
  unique(sub("^settings[.]", "", k))
}

# A template file's `!study settings.<k>` texts, kept by the file's content
# (its md5): the same text, the same keys
.settings_declared_in <- function(f, md5 = NA_character_) {
  hit <- if (!is.na(md5)) .settings_declared_memo[[md5]]
  if (!is.null(hit)) return(hit)
  txt <- readLines(f, warn = FALSE, encoding = "UTF-8")
  hit <- as.character(unlist(regmatches(txt, gregexpr(
    "!study\\s*(\\{[^}]*?\\bkey:\\s*)?['\"]?settings[.][A-Za-z][A-Za-z0-9_]*", txt, perl = TRUE))))
  if (!is.na(md5)) {
    if (length(.settings_declared_memo) > 5000L) {
      rm(list = ls(.settings_declared_memo, all.names = TRUE), envir = .settings_declared_memo)
    }
    .settings_declared_memo[[md5]] <- hit
  }
  hit
}
.settings_declared_memo <- new.env(hash = TRUE, parent = emptyenv())

# study.yml read as a list (`study`; `dir` the study folder, NULL when not
# known; `file` its name in the lines): the keys it, its `settings:`, `ai:`
# and `keys:` do not take.  With no folder the settings its series declare
# are not known: only the old `settings:` keys stop there.
.study_yml_key_problems <- function(study, dir = NULL, file = .study_file("study")) {
  if (!is.list(study)) return(.spec_keys_rows())
  p <- .spec_keys_find(study, "study", file, dir = dir)
  st <- study[["settings"]]
  if (.is_map(st)) {
    more <- if (!is.null(dir)) .settings_declared(dir) else
      setdiff(names(st), .spec_keys_old$key[.spec_keys_old$part == "settings"])
    p <- rbind(p, .spec_keys_find(st, "settings", file, "settings", more = more, dir = dir))
  }
  for (k in c("ai", "keys")) {
    if (.is_map(study[[k]])) p <- rbind(p, .spec_keys_find(study[[k]], k, file, k, dir = dir))
  }
  rbind(p, .study_token_shadows(study, file))
}

# The `tokens:` names of study.yml that equal a STUDY_* token the study's
# own fields make: a problem row each (a field is its token; no alias)
.study_token_shadows <- function(study, file = .study_file("study")) {
  tk <- study[["tokens"]]
  if (!.is_map(tk)) return(.spec_keys_rows())
  fld <- .study_field_tokens(study)
  hit <- intersect(names(tk), names(fld))
  if (!length(hit)) return(.spec_keys_rows())
  f <- .study_fields_table()
  field <- vapply(hit, function(n) f$key[which(f$token_name == n)[1L]], "")
  .spec_keys_rows(file, paste0("tokens: ", hit), "value",
                  sprintf("study.yml tokens: %s shadows the study's %s; remove it (the field is the token)",
                          hit, field))
}

# `study` (study.yml read as a list) without the keys of the problems `p`
# (.study_yml_key_problems(): a top-level key, or one of `settings:`,
# `ai:`, `keys:`), its attributes kept
.study_yml_clean <- function(study, p) {
  if (!is.list(study) || !NROW(p)) return(study)
  for (k in p$key) {
    path <- strsplit(k, ": ", fixed = TRUE)[[1L]]
    if (length(path) == 1L) {
      study[[path]] <- NULL
    } else if (length(path) == 2L && .is_map(study[[path[1L]]])) {
      study[[path[1L]]][[path[2L]]] <- NULL
    }
  }
  study
}

# A study's `ai:` (`ai`, from `file`, study.yml: the one place of the AI
# kit's settings, spec-keys-v2 3.9): the keys it does not take
.ai_key_problems <- function(ai, file) {
  .spec_keys_find(ai, "ai", file, "ai")
}
.ai_keys_check <- function(ai, file) {
  .spec_keys_raise(.ai_key_problems(ai, file))
  invisible()
}

# ---- spec/defaults.yml ---------------------------------------------------------

# The options options.yml's `options:` may name: rtfreporter's and
# tflspec's (spec-keys-v2 3.10); the ones the study's rounding sets (the
# rounding: .study_rounding(), the setup's options()) are options.yml's
# `rounding:`, and the look options the style's (.look_options)
.defaults_options_ok <- "^(rtfreporter|tflspec)[.]"
.rounding_options <- c("rtfreporter.rounding", "cards.round_type")

# spec/defaults.yml read as a list (`y`; `file` its name in the lines): the
# keys it does not take (.spec_keys' part "defaults": the study's code lists,
# its ADaM metadata, its figure style and its ARD statistics); its by-step
# half (`styles`, `data`, `content`, `page`) is an old form, each a row of
# .spec_keys_rows() naming the copied series' file that holds it now
.defaults_yml_key_problems <- function(y, file = "spec/defaults.yml") {
  if (!is.list(y) || is.null(names(y))) return(.spec_keys_rows())
  .spec_keys_bind(.spec_keys_find(y, "defaults", file), .spec_version_rows(y, file))
}

# `y` (spec/defaults.yml read as a list) without the keys of the problems
# `p` (.defaults_yml_key_problems(): a top-level key, a step's whole
# block, a key of a step's block or of a page set), its attributes kept
.defaults_yml_clean <- function(y, p) {
  if (!is.list(y) || !NROW(p)) return(y)
  for (k in p$key) {
    path <- strsplit(k, ": ", fixed = TRUE)[[1L]]
    if (length(path) == 1L) {
      y[[path]] <- NULL
    } else if (length(path) == 2L && is.list(y[[path[1L]]])) {
      y[[path[1L]]][[path[2L]]] <- NULL
    } else if (length(path) == 3L && is.list(y[[path[1L]]]) && is.list(y[[path[1L]]][[path[2L]]])) {
      y[[path[1L]]][[path[2L]]][[path[3L]]] <- NULL
    }
  }
  y
}

# ---- a report ----------------------------------------------------------------

# The keys an analysis item takes (coordinator rule 11-29, #924): its own
# (.yaml_known_keys$analysis) and the arguments of its method's function,
# which reach the ARD program as its args (.analysis_keys_carried()) -- the
# schema's arguments (tfl_schema()), else the installed function's formals.
# A name of both is the analysis's own: the argument is written in `args:`
# (ard_categorical_ci's `method`).  list(keys, any, fn): `fn` the function
# (NA: the method names none, a keyword such as `custom`); `any` TRUE when
# the function takes any other key -- its `...` (the schema's `dots` of
# style named, or a `...` formal) -- or when it cannot be found (its own
# check says so: the ARD sheets' validator, the program).
# In a pass (R/call_once.R: a study's read) a method's keys are found once:
# each report asked for them again, each time finding the series' methods
# catalog and the schema.  Kept only while the catalog's and the series'
# options and the libraries are the same objects, and only the keys the
# catalog or the schema give -- a study's own function (`own`) is looked up
# each time
.analysis_item_keys <- function(method) {
  if (!isTRUE(.call_once$on)) return(.analysis_item_keys_now(method))
  m <- if (is.character(method) && length(method) == 1L && !is.na(method)) method else ""
  k <- paste0("analysis_item_keys\r", m)
  ctx <- list(getOption("tflspec.ard_methods"), .ctx("series_dir"),
              getOption("tflspec.series_packages"), .libPaths())
  hit <- .call_once$keep[[k]]
  if (!is.null(hit) && identical(hit$ctx, ctx)) return(hit$value)
  v <- .analysis_item_keys_now(method)
  if (is.null(v$own)) .call_once$keep[[k]] <- list(ctx = ctx, value = v)
  v
}
.analysis_item_keys_now <- function(method) {
  own <- .yaml_known_keys$analysis
  none <- list(keys = own, any = FALSE, fn = NA_character_)
  m <- if (is.character(method) && length(method) == 1L && !is.na(method)) method else ""
  if (!nzchar(m)) return(none)
  km <- tfl_ard_methods()
  k <- .method_key(m, km)
  fn <- if (is.na(k)) m else km$call[k]
  # only a function's name (pkg::fn or fn) has arguments to look up; a
  # call written as code (an anonymous function) has none
  if (is.na(fn) || !grepl("^([A-Za-z][A-Za-z0-9.]*::)?[A-Za-z.][A-Za-z0-9._]*$", fn)) return(none)
  ent <- tryCatch(tfl_schema(fn), error = function(e) NULL)
  # (a confirmed kind of its `...`, inst/dict/dots.csv: a list of values
  # takes any key; one it does not use, none of its own)
  by_kind <- function(any) {
    dk <- .dots_kind(fn, ent$package)
    if (identical(dk, "variadic")) TRUE else if (identical(dk, "ignored")) FALSE else any
  }
  if (length(ent$args)) {
    dots <- ent$dots
    return(list(keys = unique(c(own, names(ent$args),
                                if (identical(dots$style, "positional")) dots$key)),
                any = identical(dots$style, "named") || (is.null(dots) && identical(by_kind(FALSE), TRUE)),
                fn = fn))
  }
  f <- .method_fun(m)
  # (a study's own function -- a plain name, not a keyword, that the schema
  # does not know: `own`; its arguments are its own, so a key that takes
  # any is no typo of the analysis's keys; spec: SR1265)
  own_fn <- is.na(k) && !grepl("::", fn, fixed = TRUE)
  if (is.null(f)) return(list(keys = own, any = TRUE, fn = fn, own = own_fn))
  fm <- names(formals(f))
  list(keys = unique(c(own, setdiff(fm, "..."))), any = "..." %in% fm && by_kind(TRUE), fn = fn,
       own = own_fn)
}

# An analysis item's keys where its function takes any key (`ak`,
# .analysis_item_keys()): none stops; one a typo away from a key or an
# argument (`stat_lable`) is warned of, with the name it is close to
.analysis_keys_near_warn <- function(a, ak, file, path) {
  pre <- paste0(paste(path, collapse = ": "), ": ")
  keys <- names(a)[nzchar(names(a))]
  for (k in setdiff(keys, ak$keys)) {
    near <- .near_name(k, ak$keys)
    if (is.na(near)) next
    warning(sprintf(paste0("%s: `%s%s`: a typo? did you mean `%s%s:`? It is given to %s as its ",
                           "argument `%s`."), file, pre, k, pre, near, ak$fn, k), call. = FALSE)
  }
  invisible()
}

# Two frames of problems as one (.spec_keys_rows()); an empty one adds
# nothing, and is not bound (a report's maps are mostly without a problem)
.spec_keys_bind <- function(p, q) {
  if (!NROW(q)) return(p)
  if (!NROW(p)) return(q)
  rbind(p, q)
}

# The problems of a report's keys (`y`, its file read as a list; `file`):
# the top-level keys (.spec_keys, by its kind), `last_step` other than
# `page`, a registered template's old `ard:` part, the keys of its `ai:`,
# its analysis step's maps and its data lines, and a key whose
# value has the shape of its twin's (`plot` / `plots`), or a `content:`
# written as a map
.output_key_problems <- function(y, file) {
  kind <- as.character(y[["kind"]] %||% "")[1L]
  p <- .spec_keys_find(y, "report", file, kind = kind)
  row <- function(key, kind, text, ...) .spec_keys_rows(file, key, kind, text, ...)
  # (a report's tokens are its top-level `tokens:`, not `page: tokens:`)
  if (.is_map(y[["page"]]) && "tokens" %in% names(y[["page"]])) {
    p <- .spec_keys_bind(p, .spec_keys_find(y[["page"]]["tokens"], "report_page", file, "page",
                                  ok = .page_config_keys))
  }
  # (its other keys, its calls' arguments and its lines' cells: closed lists)
  p <- .spec_keys_bind(p, .page_key_problems(y[["page"]], file))
  # (an old `page: rtf_default_format:`, rtf_style's now)
  if (.is_map(y[["page"]]) && "rtf_default_format" %in% names(y[["page"]])) {
    p <- .spec_keys_bind(p, row("page: rtf_default_format", "old_form", .old_form_text("page_rtf_default_format"),
                      form = "page_rtf_default_format"))
  }
  tpl <- y[["template"]]
  if (.is_tpl_spec(tpl) && !.tpl_is_file_name(tpl$name) && "ard" %in% names(tpl)) {
    p <- .spec_keys_bind(p, row("template: ard", "old_form", .old_form_text("template_ard"),
                      form = "template_ard"))
  }
  if (.is_map(y[["ai"]])) p <- .spec_keys_bind(p, .spec_keys_find(y[["ai"]], "report_ai", file, "ai"))
  named <- function(x) is.list(x) && !is.null(names(x))
  an <- y[["analysis"]]
  # (what a method takes, once a method: a report asks it for each of its
  # analyses, and it reads the methods catalog and the schema each time)
  aks <- list()
  item_keys <- function(m) {
    k <- paste0("m:", if (is.character(m) && length(m) == 1L && !is.na(m)) m else "")
    aks[[k]] %||% (aks[[k]] <<- .analysis_item_keys(m))
  }
  if (named(an)) {
    p <- .spec_keys_bind(p, .spec_keys_find(an, "analysis", file, "analysis",
                                  ok = .yaml_known_keys$analysis_part, label = "`analysis:`"))
    for (a in if (is.list(an$analyses) && is.null(names(an$analyses))) an$analyses) {
      if (!named(a)) next
      # (a template report's row by `id:` with no `method:` is the template's row
      # over: the fold merges it by id, .rows_over(), so the method -- and what
      # it takes -- is the template's, not known here.  No later key check of the
      # merged row exists: a key its method does not take reaches the method's
      # own call)
      ak <- item_keys(a[["method"]])
      path <- c("analysis", "analyses", a[["id"]] %||% "?")
      if (is.null(a[["method"]]) && !is.null(a[["id"]]) && .is_tpl_spec(tpl)) {
        # (only a key a typo away from one of the row's own keys stops here)
        typo <- Filter(function(k) !is.na(.near_name(k, ak$keys)), setdiff(names(a), ak$keys))
        if (length(typo)) {
          p <- .spec_keys_bind(p, .spec_keys_find(a[names(a) %in% c(ak$keys, typo)], "analysis", file, path,
                                        ok = ak$keys, label = "an analysis"))
        }
        next
      }
      if (ak$any) {
        # (a study's own function: what it takes is not known here, so no key
        # it is given is a typo)
        if (!isTRUE(ak$own)) .analysis_keys_near_warn(a, ak, file, path)
      } else {
        p <- .spec_keys_bind(p, .spec_keys_find(a, "analysis", file, path, ok = ak$keys,
                                      label = if (is.na(ak$fn)) "an analysis" else
                                        sprintf("an analysis of %s", ak$fn)))
      }
    }
  }
  d <- y[["data"]]
  if (is.list(d) && is.null(names(d))) {
    for (r in d) {
      if (named(r)) {
        p <- .spec_keys_bind(p, .spec_keys_find(r, "data", file, c("data", r$id %||% "?"),
                                      ok = .yaml_known_keys$data, label = "a data line"))
      }
    }
  }
  p <- .spec_keys_bind(p, .rework_key_problems(y[["content"]], file, y[["id"]]))
  if (.is_map(y[["content"]]) && !inherits(y[["content"]], "tfl_r")) {
    p <- .spec_keys_bind(p, row("content", "shape", paste0(
      "is a list of items (`- <fn>: {args}`); several objects on the report's pages are ",
      "named items of it (`- {name: demog, from: ard, calls: [...]}`), placed by `page: layout:`.")))
  }
  p
}

# ---- `content: rework:` (spec 1-12-7, SR1337) ---------------------------------
#
# The first item of a table's content may say what the content reads: a map of
# `source` (ard, dataset or code), `object`, `steps` (R) and `data` (a data
# row's id).  A report's `plan_append` part says the same in its `data:` and
# may hold the item in its own `content:`.  Any other key was dropped without
# a word (`code:` for `steps:`, a typo), the R with it.
.rework_fn <- "rework"
.rework_keys <- c("source", "object", "steps", "data")
# A part's own `data:` map: the keys its readers take --
#   source, object, dataset: .part_object(), .parts_objects() (R/spec_parts.R)
#   source, steps:           .records_rework() (R/spec_parts.R)
#   dataset, data, population, where, sort: .records_code(), .listing_data_of()
#                            (R/spec_parts.R, R/output_objects.R: the records the part reads)
.part_data_keys <- c("source", "object", "dataset", "data", "population", "where", "sort", "steps")
.rework_sources <- c("ard", "dataset", "code")
# (what a user writes instead of `dataset`, `where`, `population` or `sort` in a rework)
.rework_row_example <- paste(
  "data:",
  "  - {id: adsl_sub, from: ADSL, population: SAF}",
  "  - {id: recs, from: ADLB, subjects_in: adsl_sub, where: 'PARAMCD == \"ALT\"', arrange: AVAL}",
  "content:",
  "  - rework: {source: dataset, data: recs}", sep = "\n")

# The problems of the rework maps of a `content:` list (`id`, the report's
# id, for the lines' words): its `rework:` items, its parts' `data:` and the
# `rework:` items of its parts' own `content:`
.rework_key_problems <- function(content, file, id = NULL) {
  if (!is.list(content) || inherits(content, c("tfl_r", "tfl_unset")) || !is.null(names(content))) {
    return(.spec_keys_rows())
  }
  who <- if (length(id) && !is.na(id[1L])) sprintf("the report %s", id[1L]) else "the report"
  one <- function(m, path, label, keys = .rework_keys) {
    if (inherits(m, c("tfl_unset", "tfl_r")) || is.null(m) || (is.list(m) && !length(m))) return(.spec_keys_rows())
    pre <- paste0(paste(path, collapse = ": "), ": ")
    if (!.is_map(m)) {
      return(.spec_keys_rows(file, paste(path, collapse = ": "), "shape", sprintf(
        "is a map, `{source: dataset, data: <a data row's id>}` or `{object: <name>, steps: <R>}`, as %s has it.",
        label)))
    }
    # (`code:` and, in a rework, the keys of a records row have a line of their own below)
    rows_key <- c(dataset = "from", where = "where", population = "population", sort = "arrange")
    own <- c("code", if (identical(keys, .rework_keys)) names(rows_key))
    p <- .spec_keys_find(m[setdiff(names(m), own)], "rework", file, path, ok = keys, label = label)
    if (identical(keys, .rework_keys)) {
      for (k in intersect(names(rows_key), names(m))) {
        p <- .spec_keys_bind(p, .spec_keys_rows(file, paste0(pre, k), "unknown", sprintf(paste0(
          "not a key: records are kept by a `data:` row. Write the row with `%s:` and name its id here, ",
          "`rework: {source: dataset, data: <the row's id>}`. %s takes %s."), rows_key[[k]], label,
          paste0("`", keys, "`", collapse = ", ")), more = .rework_row_example, takes = NA_character_))
      }
    }
    if ("code" %in% names(m)) {
      p <- .spec_keys_bind(p, .spec_keys_rows(file, paste0(pre, "code"), "unknown", paste0(
        "not a key: write the R under `steps:`. ", label, " takes ",
        paste0("`", keys, "`", collapse = ", "), "."), takes = NA_character_))
    }
    src <- m[["source"]]
    if (is.character(src) && length(src) == 1L && !is.na(src) && !src %in% .rework_sources) {
      p <- .spec_keys_bind(p, .spec_keys_rows(file, paste0(pre, "source"), "value", sprintf(
        "is `%s`; `source:` is one of %s.", src, paste0("`", .rework_sources, "`", collapse = ", "))))
    }
    p
  }
  out <- .spec_keys_rows()
  for (el in content) {
    if (!.is_map(el)) next
    if (.rework_fn %in% names(el)) {
      out <- .spec_keys_bind(out, one(el[[.rework_fn]], c("content", .rework_fn),
                                      sprintf("the `rework:` of %s", who)))
    }
    part <- el[[.spec_part$fn]]
    if (.is_map(part)) {
      if (.is_map(part[["data"]])) {
        out <- .spec_keys_bind(out, one(part[["data"]], c("content", .spec_part$fn, "data"),
                                        sprintf("a part's `data:` in %s", who), keys = .part_data_keys))
      }
      out <- .spec_keys_bind(out, .rework_key_problems(part[["content"]], file, id))
    }
  }
  out
}

# ---- the closed lists of data.yml, series.yml and a `page:` (SR0004, SR0005) --

# spec/data.yml read as a list (`y`; `file` its name in the lines): the keys
# it, its rows and a group's levels do not take (a row path is its id,
# `populations: OLD: wher`).  `styles:` of series.yml is an old form of its own
# (.series_styles_read()), not a key problem.
.data_yml_key_problems <- function(y, file = "spec/data.yml") {
  if (!is.list(y) || is.null(names(y))) return(.spec_keys_rows())
  p <- .spec_keys_bind(.spec_keys_find(y, "data_yml", file), .spec_version_rows(y, file))
  rows <- function(part, top, row_part = part) {
    x <- y[[top]]
    if (!is.list(x) || !is.null(names(x))) return(.spec_keys_rows())
    out <- .spec_keys_rows()
    for (i in seq_along(x)) {
      r <- x[[i]]
      if (!.is_map(r)) next
      id <- .na_scalar(unlist(r[["id"]]))
      path <- c(top, if (!is.na(id)) id else if (!is.null(r[["dataset"]])) as.character(r[["dataset"]])[1L] else sprintf("row %d", i))
      out <- .spec_keys_bind(out, .spec_keys_find(r, row_part, file, path))
      if (identical(top, "groups") && is.list(r[["levels"]]) && is.null(names(r[["levels"]]))) {
        for (j in seq_along(r[["levels"]])) {
          if (.is_map(r[["levels"]][[j]])) {
            out <- .spec_keys_bind(out, .spec_keys_find(r[["levels"]][[j]], "data_levels", file,
                                                          c(path, sprintf("levels %d", j))))
          }
        }
      }
    }
    out
  }
  for (k in c("datasets", "populations", "records", "objects", "groups")) {
    p <- .spec_keys_bind(p, rows(paste0("data_", k), k))
  }
  p
}

# `y` (data.yml as a list) without the keys of the problems `p`
.data_yml_clean <- function(y, p) {
  if (!is.list(y) || !NROW(p)) return(y)
  for (k in p$key) {
    path <- strsplit(k, ": ", fixed = TRUE)[[1L]]
    if (length(path) == 1L) {
      y[[path]] <- NULL
      next
    }
    rows <- y[[path[1L]]]
    if (!is.list(rows)) next
    key <- path[length(path)]
    hit <- vapply(rows, function(r) {
      id <- if (.is_map(r)) .na_scalar(unlist(r[["id"]])) else NA_character_
      .is_map(r) && key %in% names(r) && (is.na(id) || identical(id, path[2L]) || length(path) > 3L)
    }, NA)
    for (i in which(hit)) rows[[i]][[key]] <- NULL
    y[[path[1L]]] <- rows
  }
  y
}

# A series.yml (`y`, read as a list) and the keys it does not take
.series_yml_key_problems <- function(y, file = "series.yml") {
  if (!is.list(y) || is.null(names(y))) return(.spec_keys_rows())
  .spec_keys_bind(.spec_keys_find(y, "series_yml", file), .spec_version_rows(y, file))
}

# The arguments a `page:` call (`rtf_page: {...}`) takes: the schema's, with
# rtfreporter's formals (tfl_schema()), but not the objects the report
# supplies itself
.page_call_args <- function(fn) {
  own <- .schema_all(figure = FALSE)[[fn]]
  s <- tfl_schema(fn)
  setdiff(unique(c(names(s$args), s$formals, unlist(own$also))), unlist(own$supplied))
}
# the calls `page:` holds: the schema entries that say what a report supplies
.page_call_fns <- function() {
  s <- .schema_all(figure = FALSE)
  names(s)[vapply(s, function(e) is.list(e) && !is.null(e$supplied), logical(1))]
}

# A `page:` map (`pg`) of a report, a template or a style: its keys, the
# arguments of its `rtf_*` calls and the cells of its lines.  A key that is
# not one: a typo gets the nearest name.  (`rtf_default_format` and `tokens`
# are old forms with their own stops; `rtf_style`'s sections are free maps.)
.page_key_problems <- function(pg, file, path = "page") {
  if (!.is_map(pg)) return(.spec_keys_rows())
  top <- c(.page_config_keys, "layout", "generate_rtfreport", "report")
  p <- .spec_keys_find(.keys_without(pg, c("tokens", "rtf_default_format")), "page", file, path, ok = top,
                       label = "`page:`")
  # (a code list written under `page:`: rows of value / label, as `codelists:` takes)
  for (i in which(p$kind %in% c("unknown", "typo"))) {
    k <- substring(p$key[i], nchar(paste0(paste(path, collapse = ": "), ": ")) + 1L)
    v <- pg[[k]]
    if (is.list(v) && length(v) && is.null(names(v)) &&
        all(vapply(v, function(r) is.list(r) && "value" %in% names(r), NA))) {
      p$kind[i] <- "unknown"
      p$text[i] <- sprintf(paste0("`%s` is a code list (rows of value / label), not a key of `page:`: ",
                                  "put it under `codelists:` (`codelists: {%s: [...]}`)."), k, k)
    }
  }
  if ("book_page" %in% names(pg) && !(is.logical(pg$book_page) && length(pg$book_page) == 1L && !is.na(pg$book_page))) {
    p <- .spec_keys_bind(p, .spec_keys_rows(file, paste(c(path, "book_page"), collapse = ": "), "value",
                                            "is true or false: `false` takes the book page's line out of the page."))
  }
  for (fn in intersect(.page_call_fns(), names(pg))) {
    if (.is_map(pg[[fn]])) {
      p <- .spec_keys_bind(p, .spec_keys_find(pg[[fn]], "page", file, c(path, fn),
                                              ok = .page_call_args(fn), label = sprintf("`%s:`", fn)))
    }
  }
  for (b in intersect(.page_bands, names(pg))) {
    v <- pg[[b]]
    if (!.is_map(v)) next
    blocks <- if (any(names(v) %in% .page_blocks)) v[names(v) %in% .page_blocks] else list(body = v)
    for (bn in names(blocks)) {
      lines <- blocks[[bn]]
      if (!.is_map(lines)) next
      for (ln in names(lines)) {
        cells <- lines[[ln]]
        if (!.is_map(cells)) next
        q <- .spec_keys_find(cells, "page_line", file, c(path, b, if (bn != "body") bn, ln),
                             label = "a line of `page:`")
        # (a key that is no word -- `{left: MedDRA 27.0, a dictionary.}` makes the
        # key "a dictionary." -- is a text with a comma: say to quote it)
        word <- grepl("^[A-Za-z_][A-Za-z0-9_]*$", sub("^.*: ", "", q$key))
        q$text[!word & q$kind == "unknown"] <- paste0(
          "not a cell: a text with a comma must be quoted (`left: \"text, more\"`).")
        p <- .spec_keys_bind(p, q)
      }
    }
  }
  p
}
.keys_without <- function(x, drop) x[!names(x) %in% drop]

# What data.yml's populations and datasets must be (SR1366, SR1367): an id
# or a dataset given twice, and a population with no `dataset:`, are errors
# that name it.  `y`, data.yml as a list.
.data_yml_check_rows <- function(y, file = "spec/data.yml") {
  msg <- character()
  rows <- function(top) {
    x <- y[[top]]
    if (is.list(x) && is.null(names(x))) Filter(.is_map, x) else list()
  }
  pops <- rows("populations")
  ids <- vapply(pops, function(r) .na_scalar(unlist(r[["id"]])), "")
  for (id in unique(ids[!is.na(ids) & duplicated(ids)])) {
    msg <- c(msg, sprintf("`populations:` has the id `%s` twice; an id names one analysis set, so remove or rename one.", id))
  }
  no_ds <- vapply(pops, function(r) is.null(r[["dataset"]]) || is.na(.na_scalar(unlist(r[["dataset"]]))), NA)
  for (i in which(no_ds)) {
    msg <- c(msg, sprintf(paste0("population `%s` has no `dataset:`; write the dataset it is a set of ",
                                 "(`dataset: ADSL`)."), if (is.na(ids[i])) sprintf("row %d", i) else ids[i]))
  }
  ds <- vapply(rows("datasets"), function(r) .na_scalar(unlist(r[["dataset"]])), "")
  for (d in unique(ds[!is.na(ds) & duplicated(ds)])) {
    msg <- c(msg, sprintf("`datasets:` has the dataset `%s` twice; give each dataset one row.", d))
  }
  if (length(msg)) {
    stop(sprintf("%s: %s", file, paste(msg, collapse = sprintf("\n%s: ", file))), call. = FALSE)
  }
  invisible(y)
}

# ---- the maps a file may hold that its reader does not close (spec 9-1-1-10, SR1525) ---
#
# Maps whose reader goes on with a key it does not take (a misspelt key is
# read as data and its setting lost).  They are not closed at the read: a
# study that opens today still opens.  tfl_check_spec() says each key
# (.closed_maps_rows()): its file and place, the near key if there is one, the
# keys the map takes.  ONE table; beside each entry, who reads the map.
#
#   file   where the map is: "template" (a series' template), "report",
#          "defaults" (spec/defaults.yml), "toc", "define_xml"
#          (spec/adam_meta/*.yml), "series" (a series' files)
#   path   from the file's top: a name, `*` (every name of an open map),
#          `[]` (every item of a list)
#   keys   the keys the map takes: a vector, or a function of the map
#   level  "error": the setting changes what is made and its loss can go
#          unseen; "warning": a key of one's own may be kept there
#
# NOT in the table: a template's `analysis:` items (their structure is not a report's:
# `analysis:` is a list of rows with `{{param}}` values and the report's rows over them, so
# the report's key lists do not fit; a table of their own is to be made).
#
# NOT in the table, on purpose: names open by design (`tokens:`, `values:`,
# `setup_code:`, `packages:`, a param's `default:` and `sample:` values) and
# the arguments of a card or of a ggplot call, which the called function
# reads (tfl_schema_check() and the run catch those).  The keys of a map read
# are those the READERS read, not those the shipped files use.
.closed_param_keys <- c(
  # R/arg_defs.R .arg_def_row() and its helpers (.arg_values, .arg_range, .arg_names_key,
  # .arg_passes_to, .arg_placeholders, .arg_columns, .arg_new_row)
  "choices", "default", "free", "input", "ordered", "required", "step", "tier", "type", "columns",
  "description", "dots_key", "dots_map", "dots_style", "editor", "group", "help", "label", "labels",
  "member_of", "new_row", "placeholders", "role", "sample", "unset", "values", "min", "max",
  "instead_of", "only_with", "passes_to",
  # R/check_spec_ard_arg.R (the argument linked to an analysis argument), R/tpl_resolve.R
  # (`missing:`, what to say when it is not given)
  "ard_arg", "missing",
  # a table's column map: R/tpl_resolve.R (`item_id:`)
  "item_id")

# a `derive:` entry: one operation and its options (R/tpl_resolve.R .tr_derive_ops)
.closed_derive_keys <- function(m, at) {
  ops <- names(.tr_derive_ops)
  op <- intersect(names(m), ops)
  if (length(op) > 1L) op <- op[!op %in% unlist(.tr_derive_ops[op])]
  if (length(op) != 1L) return(NULL)   # (no operation: the run says so)
  c(op, .tr_derive_ops[[op]])
}

.closed_maps <- function() {
  e <- function(file, path, keys, level, who, label)
    list(file = file, path = path, keys = keys, level = level, who = who, label = label)
  fs <- function() .fig_style_builtin()
  list(
    # R/arg_defs.R .arg_def_row() (every param of a template, and a template's column of one)
    e("template", c("params", "*"), .closed_param_keys, "error", "R/arg_defs.R", "a param"),
    e("template", c("params", "*", "columns", "*"), .closed_param_keys, "error", "R/arg_defs.R .arg_columns()",
      "a column of a param"),
    # R/tpl_resolve.R .tr_derive_one()
    e("template", c("derive", "*"), .closed_derive_keys, "error", "R/tpl_resolve.R .tr_derive_one()", "a `derive:` entry"),
    # R/ard_reads.R:166 (ard_source); R/convert.R:980 and R/spec_sheets.R:1131 (the sheets' columns kept there)
    e("template", c("page", "report"), c("ard_source", "content_code", "data_code", "ard_object", "treatment",
                                         "population_label"), "error", "R/ard_reads.R, R/convert.R", "`page: report:`"),
    e("report", c("page", "report"), c("ard_source", "content_code", "data_code", "ard_object", "treatment",
                                       "population_label"), "error", "R/ard_reads.R, R/convert.R", "`page: report:`"),
    # R/fig_style.R .fig_style_study_now(): the parts and the columns of each part's rows
    e("defaults", "figure_style", function(m, at) names(fs()), "warning", "R/fig_style.R", "`figure_style:`"),
    e("defaults", c("figure_style", "colours", "[]"), function(m, at) names(fs()$colours), "warning", "R/fig_style.R", "a colour"),
    e("defaults", c("figure_style", "markers", "[]"), function(m, at) names(fs()$markers), "warning", "R/fig_style.R", "a marker"),
    e("defaults", c("figure_style", "settings", "[]"), function(m, at) names(fs()$settings), "error", "R/fig_style.R", "a figure setting"),
    e("template", "figure_style", function(m, at) names(fs()), "warning", "R/fig_style.R, R/tpl_chain.R", "`figure_style:`"),
    e("template", c("figure_style", "colours", "[]"), function(m, at) names(fs()$colours), "warning", "R/fig_style.R", "a colour"),
    e("template", c("figure_style", "markers", "[]"), function(m, at) names(fs()$markers), "warning", "R/fig_style.R", "a marker"),
    e("template", c("figure_style", "settings", "[]"), function(m, at) names(fs()$settings), "error", "R/fig_style.R", "a figure setting"),
    # R/adam_meta.R .adam_meta_parts(): the parts and each part's columns
    e("define_xml", character(), "adam_meta", "error", "R/adam_meta.R", "the define file"),
    e("define_xml", "adam_meta", function(m, at) names(.adam_meta_parts()), "error", "R/adam_meta.R .adam_meta_read()", "`adam_meta:`"),
    e("define_xml", c("adam_meta", "*", "[]"), function(m, at) names(.adam_meta_parts()[[at[2L]]]), "error", "R/adam_meta.R", "a row of `adam_meta:`"),
    # R/codelist_ref.R (value, label, order)
    e("report", c("codelists", "*", "[]"), function(m, at) c("value", "label", "order", .cl_display_keys, if ("color" %in% names(m)) "color"),
      "warning", "R/codelist_ref.R, R/codelist_display.R", "a code list entry"),
    e("defaults", c("codelists", "*", "[]"), function(m, at) c("value", "label", "order", .cl_display_keys, if ("color" %in% names(m)) "color"),
      "warning", "R/codelist_ref.R, R/codelist_display.R", "a code list entry"),
    # R/spec_study.R, R/combine_rtf.R, R/spec_report.R (the TOC's entry)
    e("toc", character(), c("spec_version", "outputs"), "warning", "R/spec_study.R", "toc.yml"),
    e("toc", c("outputs", "[]"), c("id", "kind", "label", "section", "population", "datasets", "sets", "shell_code", "file", "title"),
      "warning", "R/spec_ard.R, R/combine_rtf.R, R/spec_report.R; tflplanner R/ai_agent.R, R/template_new_report.R (section, shell_code)", "a TOC entry"))
}

# The maps at `path` of `x`: list(value, at), `at` the place as names / [i]
.closed_at <- function(x, path) {
  out <- list(list(v = x, at = character()))
  for (s in path) {
    nxt <- list()
    for (o in out) {
      v <- o$v
      if (!is.list(v) || inherits(v, c("tfl_r", "tfl_unset", "tfl_call", "tfl_item"))) next
      if (identical(s, "[]")) {
        if (is.null(names(v))) for (i in seq_along(v)) nxt[[length(nxt) + 1L]] <- list(v = v[[i]], at = c(o$at, sprintf("[%d]", i)))
      } else if (identical(s, "*")) {
        if (!is.null(names(v))) for (n in names(v)[nzchar(names(v))]) nxt[[length(nxt) + 1L]] <- list(v = v[[n]], at = c(o$at, n))
      } else if (s %in% names(v)) {
        nxt[[length(nxt) + 1L]] <- list(v = v[[s]], at = c(o$at, s))
      }
    }
    out <- nxt
  }
  out
}

# The rows (tfl_check_spec()) for the YAML `y` of a file (`file`, its name; `kind`, the
# table's "file" column): each key of a map of .closed_maps() that the map does not take
.closed_maps_rows <- function(y, file, kind, output_id = NA_character_) {
  rows <- list()
  for (en in Filter(function(z) identical(z$file, kind), .closed_maps())) {
    for (o in .closed_at(y, en$path)) {
      m <- o$v
      if (!.is_map(m)) next
      keys <- if (is.function(en$keys)) en$keys(m, o$at) else en$keys
      if (is.null(keys)) next
      # (the place: the names and positions from the file's top)
      at <- if (length(o$at)) o$at else character()
      keys <- unique(keys)
      p <- .spec_keys_find(m, "closed", file, at, ok = keys, label = en$label)
      # (the old name of the colour table: its own line, below)
      if (identical(en$path, "figure_style")) p <- p[!grepl("(^|: )colors$", p$key), , drop = FALSE]
      if (!NROW(p)) next
      near <- p$kind == "typo"
      pre <- if (length(at)) paste0(paste(at, collapse = ": "), ": ") else ""
      who <- sprintf("%s takes %s.", en$label, paste0("`", keys, "`", collapse = ", "))
      unk <- p$kind == "unknown"
      if (identical(en$level, "warning")) {
        p$text[unk] <- sprintf("is not a key tflspec reads (it is kept as it is, and nothing uses it). %s", who)
      } else {
        p$text[unk] <- sprintf("is not a key of %s and is not read: what it sets is lost. A memo goes in a `#` comment. %s",
                               en$label, who)
      }
      # (a param's old key for where its value goes, as .arg_passes_to() says it)
      p$text[unk & grepl("(^|: )maps_to$", p$key) & "passes_to" %in% keys] <-
        "is no longer read; write `passes_to:` (the same value)."
      p$text[near] <- paste0(p$text[near], " It is not read as it stands. ", who)
      rows[[length(rows) + 1L]] <- data.frame(
        output_id = output_id, part = "file", item = paste0(basename(file), ": ", p$key), level = en$level,
        message = paste0("`", p$key, "`: ", p$text), rule = NA_character_, stringsAsFactors = FALSE)
    }
  }
  # (`figure_style: colors:` is the old name of `colours:`, SR0723: it is not read)
  if (kind %in% c("defaults", "template") && .is_map(y[["figure_style"]]) && "colors" %in% names(y[["figure_style"]])) {
    rows[[length(rows) + 1L]] <- .check_rows(
      output_id = output_id, part = "file", item = paste0(basename(file), ": figure_style: colors"), level = "error",
      message = .fig_style_colors_text())
  }
  if (kind %in% c("report", "template")) rows[[length(rows) + 1L]] <- .closed_page_lines_rows(y[["page"]], file, output_id)
  # (plan_cells() keys that name nothing: R/check_spec_static.R)
  if (identical(kind, "template")) rows[[length(rows) + 1L]] <- .check_cell_key_template_rows(y, file)
  rows <- Filter(NROW, rows)
  if (!length(rows)) return(.check_rows())
  do.call(rbind, rows)
}

# A `page:` band's line that is not a map of cells (`{left, center, right}`): `footer: {zzz: 1}`
# reads as a line named zzz with the cell 1, and the band's cells are lost.  Read by
# R/spec_page_config.R .page_config_band() and R/spec_report.R .page_band()
.closed_page_lines_rows <- function(pg, file, output_id = NA_character_) {
  if (!.is_map(pg)) return(.check_rows())
  bad <- character()
  for (b in intersect(.page_bands, names(pg))) {
    v <- pg[[b]]
    if (!.is_map(v)) next
    blocks <- if (any(names(v) %in% .page_blocks)) v[names(v) %in% .page_blocks] else list(body = v)
    for (bn in names(blocks)) {
      lines <- blocks[[bn]]
      if (!.is_map(lines)) next
      for (ln in names(lines)) {
        x <- lines[[ln]]
        if (is.null(x) || .is_map(x) || (is.list(x) && !length(x)) || inherits(x, c("tfl_r", "tfl_unset", "tfl_call"))) next
        bad <- c(bad, paste(c("page", b, if (bn != "body") bn, ln), collapse = ": "))
      }
    }
  }
  if (!length(bad)) return(.check_rows())
  .check_rows(output_id = output_id, part = "file", item = paste0(basename(file), ": ", bad), level = "error",
              message = sprintf(paste0("`%s`: a line of `page:` is a map of cells (`{left: , center: , right: }`), ",
                                       "and this is a single value: a key of the band, or a line written without its cells, ",
                                       "is not read."), bad))
}

# The check rows of the study's files with maps its readers do not close (tfl_check_spec())
.closed_maps_study_rows <- function(dir, outputs = TRUE) {
  if (is.null(dir)) return(.check_rows())
  rd <- function(f) if (file.exists(f)) tryCatch(.yaml_read_file(f, handlers = .yaml_handlers()), error = function(e) NULL)
  rows <- list(
    .closed_maps_rows(rd(.study_path("defaults", dir)), "defaults.yml", "defaults"),
    .closed_maps_rows(rd(.study_path("toc", dir)), "toc.yml", "toc"))
  am <- file.path(dir, "spec", "adam_meta")
  for (f in if (dir.exists(am)) list.files(am, "[.]ya?ml$", full.names = TRUE)) {
    rows[[length(rows) + 1L]] <- .closed_maps_rows(rd(f), basename(f), "define_xml")
  }
  # (each copied template on its own, R/check_copied_files.R)
  tpl <- .copied_template_files(dir)
  for (f in names(tpl)) rows[[length(rows) + 1L]] <- .check_copied_template_rows(f, tpl[[f]], dir)
  od <- .outputs_dir(dir)
  for (f in if (outputs && dir.exists(od)) list.files(od, "[.]ya?ml$", recursive = TRUE, full.names = TRUE)) {
    rows[[length(rows) + 1L]] <- .closed_maps_rows(rd(f), basename(f), "report",
                                                    sub("[.]ya?ml$", "", basename(f)))
  }
  do.call(rbind, rows)
}
