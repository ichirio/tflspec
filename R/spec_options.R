# ============================================================================
#  spec/options.yml (the 12-01 SPEC YAML decisions, review doc section 3,
#  rule 5): what is one value for the whole study and is not a look --
#
#    rounding: sas                    # "sas" or "r"
#    tokens:                          # the company's default words
#      COMPANY: Sample Pharma
#
#  The rounding is what every report and ARD program of the study uses,
#  whatever a layer, a template or the report itself says.  The study holds
#  it as `study$options$rounding`; the one reader is .study_rounding()
#  (exported: tfl_study_rounding(), which also sets it).  It goes to every
#  program's setup (options(rtfreporter.rounding = , cards.round_type = )),
#  to an in-process build's options (.study_rounding_option()), and over a
#  table's own plan_digits(rounding = ) when it is resolved
#  (.rounding_over()).  A study that says no rounding writes no options().
#
#  The tokens are the lowest layer of the token lookup (.study_tokens()):
#  a report's top-level `tokens:` (and `tokens =`) > study.yml `tokens:` > options.yml `tokens:`.
#  `options:` is not read here yet (it joins when the look options move into
#  the style); spec/defaults.yml `options:` is read as it was
#  (`study$defaults_options`).
# ============================================================================

# The file's one stop of its keys: spec/options.yml.  `y` (the file read),
# `file` its name for the messages; the problems of .spec_keys_rows().
.options_yml_key_problems <- function(y, file = "spec/options.yml") {
  if (!is.list(y) || is.null(names(y))) return(.spec_keys_rows())
  takes <- sprintf("%s takes `rounding` and `tokens`.", .spec_keys_label("options"))
  p <- .spec_keys_find(y[setdiff(names(y), "options")], "options", file)
  if ("options" %in% names(y)) {
    p <- rbind(p, .spec_keys_rows(file, "options", "later", paste0(
      "options.yml takes `rounding` and `tokens`; `options:` is read from defaults.yml ",
      "until the style move."), takes = takes))
  }
  bad <- function(key, what) {
    .spec_keys_rows(file, key, "value", sprintf("%s.", what),
                    more = "rounding: sas", takes = takes)
  }
  r <- y$rounding
  if ("rounding" %in% names(y) && !is.null(r) && !.rounding_ok(r)) {
    p <- rbind(p, bad("rounding", sprintf(
      "takes \"sas\" or \"r\", not %s",
      if (is.character(r)) paste0("\"", paste(r, collapse = ", "), "\"") else "that value")))
  }
  if (!is.null(y$tokens) && !.is_map(y$tokens)) {
    p <- rbind(p, bad("tokens", "is a map ({NAME: text})"))
  }
  p
}

# spec/options.yml of `spec` (the spec folder) as the study holds it:
# list(rounding = <"sas"/"r" or NULL>, tokens = <list>).  A study with no
# file has none of either (T1 makes the file required).  Every key the file
# does not take, and a value it does not take, is raised (.spec_keys_raise());
# the study then reads without it.
.options_yml_read <- function(spec) {
  f <- file.path(spec, "options.yml")
  out <- list(rounding = NULL, tokens = list())
  if (!file.exists(f)) return(out)
  y <- .yaml_read(f, handlers = .yaml_handlers())
  if (is.null(y)) return(out)
  if (!is.list(y) || (length(y) && is.null(names(y)))) {
    .spec_keys_raise(.spec_keys_rows("spec/options.yml", "options.yml", "shape", paste0(
      "is a map of `rounding` and `tokens`."), takes = "spec/options.yml takes `rounding` and `tokens`."))
    return(out)
  }
  p <- .options_yml_key_problems(y)
  .spec_keys_raise(p)
  bad <- sub(": .*$", "", p$key)
  if (!"rounding" %in% bad && .rounding_ok(y$rounding)) out$rounding <- y$rounding
  if (!"tokens" %in% bad && length(y$tokens)) out$tokens <- y$tokens
  out
}

# A rounding as it is spelled: "sas" or "r"
.rounding_ok <- function(x) is.character(x) && length(x) == 1L && !is.na(x) && x %in% c("sas", "r")

# The rounding is "sas" or "r", spelled so
.rounding_spelled <- function(x, where) {
  if (!.rounding_ok(x)) {
    stop(where, " takes \"sas\" or \"r\", not ",
         if (is.character(x)) paste0("\"", paste(x, collapse = ", "), "\"") else "that value",
         call. = FALSE)
  }
  x
}

# `rounding` as the study holds it: NULL for NULL, NA or ""; else "sas" or "r"
.rounding_of <- function(rounding) {
  if (is.null(rounding) || length(rounding) != 1L || is.na(rounding) || !nzchar(rounding)) return(NULL)
  .rounding_spelled(tolower(as.character(rounding)), "the study's rounding")
}

# The study's rounding, "sas" or "r"; NULL when the study says none.  The
# one reader: a study spec's options.yml `rounding`; a spec of the sheets (a
# table / report / ARD spec), its `study` sheet's key `rounding` (the
# sheets' place for it, which the converter writes to options.yml).
.study_rounding <- function(study) {
  if (is.list(study) && is.data.frame(study$study)) {
    st <- study$study
    v <- if (nrow(st) && all(c("key", "value") %in% names(st))) st$value[match("rounding", st$key)]
    return(if (length(v) && !is.na(v)) as.character(v) else NULL)
  }
  r <- study$options$rounding
  if (is.null(r)) NULL else as.character(r)
}

#' The study's rounding, on every report
#'
#' The one public reader and writer of the study's rounding: `spec/options.yml`
#' `rounding:`, which every report and ARD program of the study uses
#' (`options(rtfreporter.rounding = , cards.round_type = )` in their setup),
#' whatever a layer, a template or the report itself says.
#' [tfl_write_study_part()] writes it (`part = "options"`), in its one form:
#'
#' ```yaml
#' rounding: sas
#' ```
#'
#' @param study A study read with [tfl_read_study_spec()].
#' @param value `"sas"` (half away from zero) or `"r"` (half to even) to set
#'   the rounding; `NULL` (or `NA`, `""`) to say none.  Missing: the
#'   study's rounding is returned.
#' @return With `value` missing: `"sas"`, `"r"`, or `NULL` when the study
#'   says none.  Else the study, its `options$rounding` set (write it with
#'   [tfl_write_study_part()]).
#' @examples
#' d <- system.file("extdata", "spec-yaml", package = "tflspec")
#' s <- tfl_read_study_spec(d)
#' tfl_study_rounding(s)
#' s <- tfl_study_rounding(s, "r")
#' tfl_study_rounding(s)
#' @export
tfl_study_rounding <- function(study, value) {
  if (!inherits(study, "tfl_study_spec")) {
    .ard_stop("tfl_study_rounding(): `study` is a study read with tfl_read_study_spec().")
  }
  if (missing(value)) return(.study_rounding(study))
  if (!is.null(value) && length(value) != 1L) {
    .ard_stop("tfl_study_rounding(): `value` is one value, \"sas\" or \"r\" (NULL: none).")
  }
  opts <- study$options %||% list(rounding = NULL, tokens = list())
  opts["rounding"] <- list(.rounding_of(value))
  study$options <- opts
  study
}

# ---- the writers: one form ---------------------------------------------------

# options.yml's content as a list: `options` (a study's `options`, what
# .options_yml_read() gives); the rounding first, then the tokens; each only
# when the study has it
.options_out <- function(options) {
  y <- list()
  if (!is.null(options$rounding)) y$rounding <- options$rounding
  if (length(options$tokens)) y$tokens <- options$tokens
  y
}

# The study's own tokens of `tokens` (a map NAME -> text): those that
# spec/options.yml `tokens:` in the folder `spec` does not already hold with
# the same text.  The sheets carry every token a report resolves, the
# company's too; written back as study.yml's they would shadow options.yml's
# (rule 8: the company's stay in options.yml).  `company`: the company's
# tokens as the sheets carry them (`study_options$tokens`), in place of the
# file (a bridge converts into an empty folder); neither: all kept.
.tokens_not_company <- function(tokens, spec, company = NULL) {
  if (!length(tokens)) return(tokens)
  f <- file.path(spec, "options.yml")
  co <- if (!is.null(company)) company else if (file.exists(f))
    tryCatch(.yaml_read(f, handlers = .yaml_handlers())$tokens, error = function(e) NULL)
  if (!length(co) || !is.list(co)) return(tokens)
  same <- vapply(names(tokens), function(nm) {
    !is.null(co[[nm]]) && identical(as.character(co[[nm]]), as.character(tokens[[nm]]))
  }, NA)
  tokens[!same]
}

# Set the rounding of the study folder `dir`'s spec/options.yml, and nothing
# else of it: the file read as it is, `rounding:` set (dropped for NULL),
# written back, so that its `tokens:` -- and any key it holds -- stay.  No
# file and no rounding: nothing written.  The file is returned, invisibly.
.options_yml_set_rounding <- function(spec, rounding) {
  f <- file.path(spec, "options.yml")
  y <- if (file.exists(f)) .yaml_read(f, handlers = .yaml_handlers()) else NULL
  if (!is.list(y)) y <- list()
  r <- .rounding_of(rounding)
  if (is.null(r) && !file.exists(f)) return(invisible(NULL))
  y$rounding <- NULL
  y <- c(if (!is.null(r)) list(rounding = r), y)
  dir.create(spec, recursive = TRUE, showWarnings = FALSE)
  writeLines(yaml::as.yaml(y, indent.mapping.sequence = TRUE, handlers = .yaml_out_handlers()),
             f, useBytes = TRUE)
  invisible(f)
}

# options.yml's `rounding:` of `rounding`, its YAML lines
.rounding_yaml <- function(rounding) sprintf("rounding: %s", rounding)

# options.yml's `rounding:` as text lines, for the writers that write the
# file as text (character() when no rounding)
.rounding_lines <- function(rounding) {
  r <- .rounding_of(rounding)
  if (is.null(r)) return(character())
  c("# the study's rounding, used by every report (sas: half away from zero; r: half to even)",
    .rounding_yaml(r))
}

# ---- the old forms of the rounding -------------------------------------------

# A study's content layer (spec/defaults.yml `content: defaults:`, a set
# of `content: styles:`): a plan_digits(rounding = ) card there is an old form
# and stops.  `from`: the layer ("defaults", "style:<name>").
.layer_rounding_gone <- function(items, from) {
  if (inherits(items, "tfl_r")) return(invisible())
  for (it in items) {
    if (inherits(it, "tfl_item") && identical(.schema_fn_name(it$fn %||% ""), "plan_digits") &&
        !is.null(it$args$rounding)) {
      r <- it$args$rounding
      r <- if (is.character(r) && length(r) == 1L && r %in% c("sas", "r")) r else "sas"
      where <- if (identical(from, "defaults")) "spec/defaults.yml `content: defaults:`" else
        sprintf("spec/defaults.yml `content: styles: %s:`", sub("^style:", "", from))
      .old_form_stop("content_rounding", where,
                     instead = .rounding_instead(r, "and take `rounding` out of the card"),
                     more = .rounding_yaml(r))
    }
  }
  invisible()
}

# What to write instead of an old rounding: options.yml's `rounding:` (the
# stop gives its YAML below the line)
.rounding_instead <- function(rounding = "sas", more = NULL) {
  paste0("the study's rounding is spec/options.yml `rounding: ", rounding, "`",
         if (!is.null(more)) paste0(", ", more),
         " (tfl_study_rounding() sets it)")
}

# The rounding an old `force:` block of defaults.yml (`value`, as YAML read
# it) names, for the line that says what to write instead; "sas" when it
# names none
.force_old_rounding <- function(value) {
  for (cd in value$content %||% list()) {
    r <- if (.is_map(cd) && .is_map(cd[[1L]])) cd[[1L]]$rounding
    if (.rounding_ok(r)) return(r)
  }
  "sas"
}

# ---- over a report's own rounding --------------------------------------------

# A table's content resolved, with the study's rounding over it: a
# plan_digits(rounding = ) that is not the study's value, or an `!unset` of
# it in the report's own items (`own`), is warned of (a `tflspec_force_over`
# warning: `id`, `item`, `value`, `forced`, `text`) and takes the study's
# value.  The same value: nothing to say.  A report of a kind with no table
# content (listing, figure) is left as it is, in silence; so is a study that
# says no rounding.  The rounding reaches the reports that say none through
# the setup's options().  A content of objects: each object's calls, the same
# way.
.rounding_over <- function(items, study, output, own = NULL) {
  forced <- .study_rounding(study)
  kind <- output$kind %||% "table"
  if (is.null(forced) || inherits(items, "tfl_r") || !identical(kind, "table")) {
    return(items)
  }
  calls <- function(x) {
    if (!.content_cards(x, kind)) return(x)
    unlist(lapply(Filter(.content_is_object, x), function(card) card$items), recursive = FALSE)
  }
  say <- function(value) {
    text <- sprintf(paste0("plan_digits(rounding = %s) is not used: the study's rounding is ",
                           "\"%s\" (spec/options.yml `rounding:`)"), value, forced)
    warning(structure(class = c("tflspec_force_over", "warning", "condition"),
                      list(message = paste0(output$id %||% "the report", ": ", text), call = NULL,
                           id = output$id, item = "plan_digits$rounding", value = value,
                           forced = forced, text = text)))
  }
  # (an `!unset` of the rounding is gone from the resolved items: the
  # report's own say it)
  if (!inherits(own, "tfl_r")) {
    for (it in calls(own) %||% list()) {
      if (inherits(it, "tfl_item") && identical(.schema_fn_name(it$fn %||% ""), "plan_digits") &&
          inherits(it$args$rounding, "tfl_unset")) say("!unset")
    }
  }
  .cards_apply(items, kind, function(x) lapply(x, function(it) {
    if (!inherits(it, "tfl_item") || !identical(.schema_fn_name(it$fn %||% ""), "plan_digits") ||
        is.null(it$args$rounding)) return(it)
    r <- it$args$rounding
    if (is.character(r) && length(r) == 1L && identical(r, forced)) return(it)
    say(if (is.character(r) && length(r) == 1L) sprintf("\"%s\"", r) else "<R code>")
    it$args$rounding <- forced
    if (!is.null(it$arg_from)) it$arg_from[["rounding"]] <- "force"
    it
  }))
}
