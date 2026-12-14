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
#  A token a report's page says that none of them gives takes the series'
#  default: the `tokens:` of its series copies' own options.yml (tflspec_v1's
#  STATUS: DRAFT; .study_series_tokens(), .tokens_resolve()).
#
#    options:                         # rtfreporter's and tflspec's options
#      rtfreporter.png_device: ragg   # that are not a look, by name
#
#  The options go to the study's setup, after the font and size (plan 21.12).
#  The study holds them as `study$options$options`.  A look option is the
#  series style's, not the study's (.look_options); spec/defaults.yml
#  `options:` is an old form (.options_old_text()).
# ============================================================================

# The look options (plan 21.12): the font and size options the setup writes
# apart from the others -- the page's `font` and `font_lang` and
# `font_size_half_points` (.page_options, R/table_spec.R, which this list
# is, option by option).  They are a style's, in the page of the series style
# the study's reports use (`page: rtf_style: {font:, font_size_half_points:}`;
# the language of a font slot is rtf_style's neighbour, `rtf_document:
# {font_lang:}`); names: the option, values: where the style says it.  A
# closed list: every other option is options.yml's `options:`.
.look_options <- c(rtfreporter.font = "rtf_style: font",
                   rtfreporter.font_lang = "rtf_document: font_lang",
                   rtfreporter.font_size_half_points = "rtf_style: font_size_half_points")

# The look options as a line says them: `rtfreporter.font`, ...
.look_options_text <- function() paste0("`", names(.look_options), "`", collapse = ", ")

# `opts` (a map of options by name) in its three places: the look options
# (the style's), the rounding's (options.yml `rounding:`) and the rest
# (options.yml `options:`)
.options_split <- function(opts) {
  nm <- names(opts)
  list(look = opts[nm %in% names(.look_options)],
       rounding = opts[nm %in% .rounding_options],
       other = opts[!nm %in% c(names(.look_options), .rounding_options)])
}

# One option's value as a YAML flow value, for the lines that say what to write
.options_value_text <- function(v) {
  one <- function(x) {
    if (is.list(x) || !is.null(names(x))) return(.options_value_text(x))
    if (is.logical(x)) return(tolower(as.character(x)))
    if (is.numeric(x)) return(as.character(x))
    s <- as.character(x)
    if (grepl("^[A-Za-z0-9_.][A-Za-z0-9_. -]*$", s) && !tolower(s) %in% c("yes", "no", "true", "false", "null", "on", "off")) s
    else paste0("\"", gsub("\"", "\\\"", s, fixed = TRUE), "\"")
  }
  if (is.list(v) || !is.null(names(v))) {
    return(paste0("{", paste0(names(v), ": ", vapply(as.list(v), one, ""), collapse = ", "), "}"))
  }
  if (length(v) != 1L) return(paste0("[", paste(vapply(as.list(v), one, ""), collapse = ", "), "]"))
  one(v)
}

# The old form of defaults.yml's `options:` (value `o`, as read): where each
# key the study wrote goes now, and the YAML to write there:
# list(instead, more).  The look options are the series style's `page:`
# (the setup's font and size read it), the rounding options options.yml's
# `rounding:`, the others options.yml's `options:`.
.options_old_text <- function(o) {
  if (!.is_map(o)) return(list(instead = NULL, more = ""))
  s <- .options_split(o)
  more <- character()
  if (length(s$look)) {
    page <- list()
    for (k in names(s$look)) {
      at <- strsplit(.look_options[[k]], ": ", fixed = TRUE)[[1L]]
      page[[at[1L]]] <- c(page[[at[1L]]], stats::setNames(list(s$look[[k]]), at[2L]))
    }
    more <- c(more, "the series style's definition (spec/series/<series>/templates/<style>.yml):", "page:",
              unlist(lapply(names(page), function(f) {
                sprintf("  %s: %s", f, .options_value_text(page[[f]]))
              }), use.names = FALSE))
  }
  if (length(s$rounding)) {
    r <- s$rounding[[1L]]
    r <- if (is.character(r) && length(r) == 1L && r %in% c("sas", "r")) r else {
      if (identical(as.character(r), "round-half-up")) "sas" else if (identical(as.character(r), "round-to-even")) "r" else "sas"
    }
    more <- c(more, "spec/options.yml:", .rounding_yaml(r))
  }
  if (length(s$other)) {
    more <- c(more, if (!length(s$rounding)) "spec/options.yml:", "options:",
              sprintf("  %s: %s", names(s$other), vapply(s$other, .options_value_text, "")))
  }
  list(instead = NULL, more = paste(more, collapse = "\n"))
}

# The file's one stop of its keys: spec/options.yml.  `y` (the file read),
# `file` its name for the messages; the problems of .spec_keys_rows().
.options_yml_key_problems <- function(y, file = "spec/options.yml") {
  if (!is.list(y) || is.null(names(y))) return(.spec_keys_rows())
  takes <- sprintf("%s takes `rounding`, `tokens` and `options`.", .spec_keys_label("options"))
  p <- .spec_keys_find(y, "options", file)
  o <- y$options
  if ("options" %in% names(y) && !is.null(o)) {
    if (!.is_map(o)) {
      p <- rbind(p, .spec_keys_rows(file, "options", "shape", paste0(
        "is a map of rtfreporter's and tflspec's options by name (`rtfreporter.png_device: ragg`)."),
        takes = takes))
    } else {
      for (k in names(o)) {
        if (k %in% names(.look_options)) {
          p <- rbind(p, .spec_keys_rows(file, paste0("options: ", k), "value", sprintf(
            "is a look option: the series style's, not the study's (`page: %s:` in the style).",
            .look_options[[k]]), takes = takes))
          next
        }
        form <- if (k %in% .rounding_options) "options_rounding" else
          if (!grepl(.defaults_options_ok, k)) "options_name"
        if (is.null(form)) next
        t <- .spec_keys_old_text(form, o[[k]])
        p <- rbind(p, .spec_keys_rows(file, paste0("options: ", k), "old_form",
                                      .old_form_text(form, t$instead), form = form, more = t$more,
                                      takes = takes))
      }
    }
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
# list(rounding = <"sas"/"r" or NULL>, tokens = <list>, options = <list>).  A
# study with no file has none of them (T1 makes the file required).  Every key the file
# does not take, and a value it does not take, is raised (.spec_keys_raise());
# the study then reads without it.
.options_yml_read <- function(spec) {
  f <- file.path(spec, .study_file("options"))
  out <- list(rounding = NULL, tokens = list(), options = list())
  if (!file.exists(f)) return(out)
  y <- .yaml_read(f, handlers = .yaml_handlers())
  if (is.null(y)) return(out)
  if (!is.list(y) || (length(y) && is.null(names(y)))) {
    .spec_keys_raise(.spec_keys_rows(.study_path("options"), .study_file("options"), "shape", paste0(
      "is a map of `rounding`, `tokens` and `options`."), takes = "spec/options.yml takes `rounding`, `tokens` and `options`."))
    return(out)
  }
  p <- .options_yml_key_problems(y)
  .spec_keys_raise(p)
  bad <- sub(": .*$", "", p$key)
  if (!"rounding" %in% bad && .rounding_ok(y$rounding)) out$rounding <- y$rounding
  if (!"tokens" %in% bad && length(y$tokens)) out$tokens <- y$tokens
  # (an option of its own that is not taken stops alone; the rest are read)
  if (!"options" %in% bad || .is_map(y$options)) {
    drop <- sub("^options: ", "", p$key[startsWith(p$key, "options: ")])
    ok <- y$options[setdiff(names(y$options), drop)]
    if (.is_map(ok) && length(ok)) out$options <- ok
  }
  out
}

# The series' default tokens of a study (`spec`, its spec folder): the
# `tokens:` of the options.yml of each of its series copies
# (spec/series/<series>/options.yml): the value of a token a report's page
# says that the study does not give (.tokens_resolve()).  A name two copies give
# with different values is no copy's: the study gives it.  A copy whose
# options.yml does not read gives none (tfl_check_spec() says why:
# .check_standards_read()).
.study_series_tokens <- function(spec) {
  out <- list()
  clash <- character()
  for (s in .study_series_copies(spec)) {
    f <- file.path(spec, .study_file("series"), s, .study_file("options"))
    if (!file.exists(f)) next
    y <- tryCatch(.yaml_read(f, handlers = .yaml_handlers()), error = function(e) NULL)
    tk <- if (is.list(y) && .is_map(y$tokens)) .page_args(y$tokens)
    for (nm in names(tk)) {
      if (is.null(out[[nm]])) out[[nm]] <- tk[[nm]]
      else if (!identical(out[[nm]], tk[[nm]])) clash <- c(clash, nm)
    }
  }
  out[setdiff(names(out), clash)]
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
  opts <- study$options %||% list(rounding = NULL, tokens = list(), options = list())
  opts["rounding"] <- list(.rounding_of(value))
  study$options <- opts
  study
}

# ---- the writers: one form ---------------------------------------------------

# options.yml's content as a list: `options` (a study's `options`, what
# .options_yml_read() gives); the rounding first, then the tokens, then the
# options; each only when the study has it
.options_out <- function(options) {
  y <- list()
  if (!is.null(options$rounding)) y$rounding <- options$rounding
  if (length(options$tokens)) y$tokens <- options$tokens
  if (length(options$options)) y$options <- options$options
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
  f <- file.path(spec, .study_file("options"))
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
  f <- file.path(spec, .study_file("options"))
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

# ---- a rounding argument is an error -----------------------------------------

# The one sentence for a rounding written as an argument (a report's
# plan_digits(rounding = ), a template's `rounding`): the rounding is set once,
# in options.yml.  The report's and the template's stops both use it.
.rounding_set_once <- function() {
  paste0("`rounding` is set once, in spec/options.yml `rounding:` (sas or r; ",
         "tfl_study_rounding() sets it); remove the argument.")
}

# A report's content resolved: a `plan_digits(rounding = )` in it, or an
# `!unset` of it in the report's own items (`own`), stops (class
# `tflspec_rounding_arg`; SR0359), whatever its value and whether or not the
# study says a rounding.  The study's rounding reaches the reports through the
# setup's options().  A content of objects: each object's calls, the same way.
.rounding_over <- function(items, study, output, own = NULL) {
  if (inherits(items, "tfl_r")) return(items)
  kind <- output$kind %||% "table"
  is_pd <- function(it) inherits(it, "tfl_item") && identical(.schema_fn_name(it$fn %||% ""), "plan_digits")
  calls <- function(x) {
    if (inherits(x, "tfl_r") || !is.list(x)) return(list())
    if (!.content_cards(x, kind)) return(x)
    unlist(lapply(Filter(.content_is_object, x), function(card) card$items), recursive = FALSE)
  }
  stop_with <- function(value) {
    text <- sprintf("plan_digits(rounding = %s): %s", value, .rounding_set_once())
    stop(structure(class = c("tflspec_rounding_arg", "error", "condition"),
                   list(message = paste0(output$id %||% "the report", ": ", text), call = NULL,
                        id = output$id, item = "plan_digits$rounding", value = value, text = text)))
  }
  for (it in calls(items)) {
    if (!is_pd(it) || is.null(it$args$rounding)) next
    r <- it$args$rounding
    stop_with(if (is.character(r) && length(r) == 1L) sprintf("\"%s\"", r) else "<R code>")
  }
  # (an `!unset` of the rounding is gone from the resolved items: the
  # report's own say it)
  for (it in calls(own)) {
    if (is_pd(it) && inherits(it$args$rounding, "tfl_unset")) stop_with("!unset")
  }
  items
}
