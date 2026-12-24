# ============================================================================
#  The spec schema: what each argument of a spec item takes
# ----------------------------------------------------------------------------
#  A spec's `content:` is a list of items (tfl_item()), one a function call
#  by its arguments' names.  inst/spec/schema.yml says, for the functions a
#  spec may name, the TYPE of each value where the spec writes it otherwise
#  than R does (a YAML map for a named vector, rows for a data frame, `!r`
#  for an expression or a formula) and the grammar of `...` where `...` is
#  the function's body.  From it:
#    tfl_schema()        the schema, or one function's entry;
#    tfl_schema_check()  one item checked: its function, its arguments, their
#                        values;
#    .schema_to_r() / .schema_from_r()  an item's arguments as the spec holds
#                        them <-> the R values its call takes, the one place
#                        the two meet (tfl_content_code() writes the second).
# ============================================================================

.schema_cache <- new.env(parent = emptyenv())

.schema_all <- function(figure = TRUE) {
  if (is.null(.schema_cache$all)) {
    f <- system.file("spec", "schema.yml", package = "tflspec")
    all <- .yaml_read(f)
    # the sheets' columns are no function: kept apart (.schema_sheets())
    .schema_cache$sheets <- all$.sheets
    all$.sheets <- NULL
    .schema_cache$all <- all
  }
  all <- .schema_cache$all
  if (!figure) return(all)
  # a figure's layers: from the figure designer's catalog (R/spec_figure.R)
  fig <- .schema_fig_entries()
  c(all, fig[setdiff(names(fig), names(all))])
}

#' The spec schema: the arguments a spec item may give, and their types
#'
#' A spec's `content:` lists items, one a function call ([tfl_item()]): the
#' function, its arguments by name.  The schema says what each takes --
#' the type of a value where the spec writes it differently from R (a YAML
#' map for a named vector, a list of rows for a data frame, `!r` for an
#' expression), and the grammar of `...` for the functions whose body is
#' `...` (`plan_cells()`, `plan_digits()`, `plan_sort()` and ten more).
#' The same file is what the GUI's help and the AI kit's schema read.
#'
#' A figure's functions: the file has a card for those a clinical figure
#' uses (the geoms and the stats -- those with no geom of their own and
#' those with one --, scales and the limits `xlim()`, `ylim()`, `lims()`,
#' `expand_limits()`, coordinates, complete themes, `theme()` and its
#' parts `theme_sub_*()`, elements, guides, positions, `annotation_*()`,
#' a facet's `vars()` and labellers); any other function of a plot
#' `ggplot2` exports (`coord_quickmap`, `geom_sf_text`) is its
#' formals.  `ggplot2`'s other spellings (`scale_color_manual`,
#' `guide_colorbar`, `theme_grey`, `stat_bin2d`) read as the card of the
#' function they spell, and the code keeps the name written.  So
#' are the extension packages' (ggsurvfit's `add_risktable()` and themes,
#' ggrepel, ggh4x's facets and strips, ggtext's elements, ggnewscale,
#' patchwork's arrangement): those a clinical figure uses have a card, any
#' other of a plot is named `pkg::fn` (`ggh4x::facet_manual`).  The
#' arguments the functions of one kind share -- a layer's `stat`,
#' `position`, `fun.data`, `pad`; a scale's `name`, `breaks`, `labels`,
#' `sec.axis`; `theme()`'s settings, each its element -- are typed and
#' labelled by `inst/fig/gg_args.csv` for every function that takes them.
#' A geom given another `stat` (`geom_step(stat = "ecdf")`) is checked
#' with that stat's parameters too, a stat given another `geom` with that
#' geom's.  A layer takes what any layer passes on to `layer()`
#' (`key_glyph`, ggplot2 4.0's `layout`) and its position's (ggplot2 4.0's
#' `nudge_x` / `nudge_y` of `geom_text()`); an argument by ggplot2's other
#' spelling of an aesthetic (`color`, `pch`, `lty`) is checked as the one
#' it spells.  `theme()` takes ggplot2 4.0's default palettes
#' (`palette.colour.discrete` ...).
#'
#' A figure item's values are checked down to the calls inside them, each
#' by its own entry: `theme(axis.text = element_text(sizee = 9))` and
#' `scale_y_continuous(labels = scales::label_percent(acuracy = 1))` warn
#' (no such argument), `element_text(size = "big")` is an error, and so is
#' `scales::label_procent()` (scales has no such function).  A guide's
#' argument of before ggplot2 3.5.0 (`guide_legend(title.position =)`)
#' warns with the theme setting it is now.
#'
#' The types, in a short notation: `string`, `integer`, `number` (a
#' number written as arithmetic of numbers, `!r 1/5`, is one; numbers so
#' written, `!r 2^(-2:2)`, are a `list<number>`; texts built of constants,
#' `!r paste0("W", seq(0, 24, by = 4))` or `!r sprintf("Day \%d", 1:10)`,
#' are a `list<string>`, kept as written and judged by the check: one that
#' does not evaluate is an error),
#' `logical`, `enum[a|b]`, `column`, `stat`, `template`, `r` (`!r`),
#' `formula` (`!r`, written `~ <text>`), `guard` (`!r`, a two-sided
#' `cond ~ "text"`), `function` (a function by its name, `mean_se` or
#' `Hmisc::smean.cl.normal`, written bare: `fun.data = mean_se`),
#' `function<f1, f2>` (one of those functions by its name, written bare: a
#' discrete scale's `limits: rev`, a facet's `labeller: label_both`, a
#' scale's `labels: abs` or `labels: scales::percent`), `tilde`
#' (a formula as its text, `y ~ x` or `~ . / 7`, written as the formula),
#' `lambda` (a function written out as its text, `function(y) mean(y) -
#' sd(y)` or `\(x) paste0(x, "\%")`, written as the function: a summary's
#' `fun.min`, a scale's `labels`; a lambda or a formula is written as code
#' where the type also takes text),
#' `date` (a date as its text, `2024-01-01`; a sequence of them, `NA` an
#' open end, written `as.Date(c("2024-01-01", NA))`: a date scale's
#' `limits` and `breaks`, `coord_cartesian()`'s `xlim`, a reference line's
#' `xintercept`, `annotate()`'s `x`; a text of that form is a date there,
#' not a level of a discrete axis),
#' `math` (a plotmath expression as its text, `10^.x`, written bare:
#' `scales::label_math(10^.x)`); a title in plotmath, of `labs()`, a
#' scale's `name` or a guide's `title`, is the call R writes, its
#' expression as its text: `{fn: expression, args: {expr: AUC[0 - 24] ~
#' (ng/mL)}}` written `expression(AUC[0 - 24] ~ (ng/mL))` (`quote()`,
#' `bquote()` likewise),
#' `call` and `call<fn>` (`{fn:, args:}`; `call<label_*>` takes any
#' function whose name the pattern matches, of any package:
#' `{fn: scales::label_percent}`; scales' helpers of a scale's value --
#' `label_*()`, `*_format()`, `breaks_*()`, `trans_breaks()`,
#' `transform_*()`, `pal_*()`, `rescale()` -- are entries of the kind
#' `scales`, their arguments typed (`accuracy`, `suffix`,
#' `style_positive`, `base`, `width` ...); base R's that clinical figures write as
#' a value are typed where they fit: `seq()` for breaks,
#' `{fn: seq, args: {from: 0, to: 52, by: 4}}` written `seq(0, 52, by = 4)`;
#' `alpha()` for a colour; grDevices' palettes, `hcl.colors()` ...,
#' `RColorBrewer::brewer.pal()` and viridisLite's `viridis()` ..., for a
#' scale's colours; `data.frame()` of constants for a layer's `data`
#' (reference lines with a legend), its columns of one length, and
#' `subset()` for a layer's rows of a data by its name, `{fn: subset, args:
#' {x: km, subset: censored}}` written `subset(km, censored)` (read from
#' `km[km$censored, ]` and `dplyr::filter(km, censored)` too); a glm's
#' family in `method.args`, `{family: binomial}` written bare or
#' `{fn: binomial, args: {link: probit}}`; grid's grobs for
#' `annotation_custom()`'s and `guide_custom()`'s `grob` -- `textGrob()`,
#' `rectGrob()`, `roundrectGrob()`, `circleGrob()`, `linesGrob()`,
#' `segmentsGrob()`, `pointsGrob()`, `polygonGrob()` ... and `gpar()`, of
#' the kind `grob`, their arguments typed: `{fn: grid::textGrob, args:
#' {label: Favours drug, x: 0.25, gp: {fn: grid::gpar, args: {fontsize:
#' 9}}}}` written `grid::textGrob("Favours drug", x = 0.25, gp =
#' grid::gpar(fontsize = 9))`), `list<T>` (a sequence), `vec<K, V>` (a map that is a
#' named vector in R), `map<K, V>` (a map that is a named list),
#' `rows<f1, f2, ...>` (a sequence of maps that is a data frame) and `T|U`
#' (either).
#'
#' An argument's entry also says how a form shows it: `label`, its short
#' English name (a GUI translates it and writes "label (argument)"),
#' `help`, a sentence or two a form's "?" shows (the `description`
#' is what the AI kit and the reference read), and `main: true` for the
#' arguments a form shows from the start (the others folded under the
#' function's other arguments).  `colour` is a colour's text (`#RRGGBB`).
#'
#' A layer's entry (`geom_errorbar`) says its aesthetics too: `aes`, the
#' names a `mapping` takes (an unknown one warns, as ggplot2 does;
#' `color` is `colour`), `aes_required`, those it needs, and `aes_or`, a
#' required one's alternatives (`ymin` or `xmin`: a bar across).  A
#' figure's plot is checked for them: a layer missing a required
#' aesthetic, neither mapped nor given a value nor inherited from
#' `ggplot()`'s mapping, warns.
#'
#' A mapping's value is a column's name (`colour: TRTA`), or an
#' expression of a mapping's form, written as its text, untagged:
#' a call of `factor()`, `as.factor()`, `ordered()`, `as.numeric()`,
#' `as.integer()`, `as.character()`, `interaction()`, `reorder()`,
#' `rev()`, `abs()`, `sqrt()`, `exp()`, `log()` / `log2()` / `log10()` /
#' `log1p()`, `round()`, `after_stat()`, `after_scale()`, `stage()`,
#' `ifelse()`, `cut()`, `is.na()`, `nchar()`, `toupper()` / `tolower()`,
#' `substr()`, `trimws()`, `formatC()`, `prettyNum()`, `scales::percent()` /
#' `number()` / `comma()` / `pvalue()`, forcats' `fct_rev()` /
#' `fct_reorder()` / `fct_relevel()` / `fct_inorder()` / `fct_infreq()` or
#' `stringr::str_wrap()` (by `pkg::fn` or bare), or of the arithmetic or a comparison (`<`,
#' `<=`, `==`, `!=`, `%in%`, `!`, `&`, `|`), of columns, constants, their
#' arithmetic and `c()`, `sum()`, `max()`, `min()`, `mean()`, `median()`,
#' `length()`, `alpha()`, `pmin()`, `pmax()`, `cumsum()`, `[`,
#' `duplicated()`, `unique()`, `rank()`, `sd()`, `var()`, `quantile()`,
#' `IQR()`, `mad()`; a summary at its top too, `mean()`, `median()`,
#' `min()`, `max()`, `sum()`, `quantile()` (a Bland-Altman plot's
#' `yintercept: mean(AVAL - BASE) + 1.96 * sd(AVAL - BASE)`) (`x: factor(AVISITN)`,
#' `y: after_stat(density)`, `x: reorder(USUBJID, -PCHG)`,
#' `fill: after_scale(alpha(colour, 0.4))`, a waterfall's
#' `fill: PCHG <= -30` or `fill: ifelse(PCHG <= -30, "PR", "SD/PD")`;
#' in YAML a text that starts with `!` is quoted, `'!is.na(ADT)'`);
#' a number is a constant (`group: 1`).  A column whose name R does not
#' write bare is written in backticks (`` x: `A-B` ``, as code is read
#' back); written tight (`A-B`) it is read as the expression, and the
#' check warns.  Any other R is `!r`.  The check
#' warns for a text of neither form (it is written as a column of that
#' name) and for a variable of `after_stat()` the layer's stat does not
#' compute (`after_stat(densty)`).
#'
#' @param fn A function's name (`"plan_cells"`), or `NULL` for all.
#' @return The function's entry (`package`, `description`, `dots`, `args`;
#'   `rank`, its place in the recommended order, and `stage`, `"mapping"`,
#'   `"finishing"` or `"output"`; `formals`, the function's own arguments
#'   but the data's (`x`, `plan`, `.plan`, `data`, `mapping`, `ard`), and
#'   `required`, those of them with no default value; `data_args`, the
#'   data's arguments the function has, a card never shows them;
#'   `formal_defaults`, the formals whose default is a literal constant,
#'   by name),
#'   or the whole schema, a list by function; `NULL` for a function the
#'   schema does not have.
#' @examples
#' names(tfl_schema())
#' tfl_schema("plan_sort")$dots
#' @seealso [tfl_schema_check()]
#' @export
tfl_schema <- function(fn = NULL) {
  if (is.null(fn)) {
    # with the report's series' functions in scope (tflspec#1096), theirs
    # too, by name (no series function has a name of the dictionary's)
    all <- lapply(.schema_all(), .schema_public)
    fns <- .ctx("series_fns")
    for (k in names(fns)) {
      nm <- sub("^.*::", "", k)
      if (is.null(all[[nm]])) all[[nm]] <- tfl_schema(k)
    }
    return(all)
  }
  .schema_entry_cached(fn)
}

# One function's entry, built once per session and kept (tflspec#1075): a
# card, the check and the code writer ask for the same entries again and
# again, and a figure's entry is read from the catalog each time.  What an
# entry is built from besides the files is the key: the figure style, a company's
# ARD methods, the target ggplot2 version and the series' functions in
# scope (and the file's entries themselves, read once); a new key starts an
# empty store.  A function no one has (NULL) is not kept: a package
# installed later finds it.
.schema_entry_cached <- function(fn) {
  if (!is.character(fn) || length(fn) != 1L || is.na(fn) || !nzchar(fn)) return(.schema_entry(fn))
  key <- list(.schema_all(figure = FALSE), .ctx("fig_style"),
              .ctx("ard_methods"), .ctx("ggplot2_version"), .ctx("series_fns"))
  if (is.null(.schema_cache$entries) || !identical(.schema_cache$entries_key, key)) {
    .schema_cache$entries <- new.env(hash = TRUE, parent = emptyenv())
    .schema_cache$entries_key <- key
  }
  hit <- .schema_cache$entries[[fn]]
  if (!is.null(hit)) return(hit)
  ent <- .schema_entry(fn)
  if (!is.null(ent)) assign(fn, ent, envir = .schema_cache$entries)
  ent
}

.schema_entry <- function(fn) {
  nm <- .schema_fn_name(fn)
  # the file's entries first; a figure's layer, made from the designer's
  # catalog, only for a name the file does not have
  ent <- .schema_all(figure = FALSE)[[nm]]
  # ggplot2's other spelling of a function with a card (scale_color_manual):
  # that card
  if (is.null(ent) && (!grepl("::", fn, fixed = TRUE) || startsWith(fn, "ggplot2::"))) {
    to <- .schema_gg_alias(nm)
    if (!identical(to, nm) && identical(.schema_all(figure = FALSE)[[to]]$package, "ggplot2") &&
        requireNamespace("ggplot2", quietly = TRUE) && nm %in% getNamespaceExports("ggplot2")) {
      return(tfl_schema(to))
    }
  }
  # a catalog layer of ggplot2 (geom_line): its own entry over what the
  # installed layer takes -- its geom's and stat's parameters, its
  # aesthetics (they come through `...`)
  if (!is.null(ent) && identical(ent$figure, "layer") && grepl("^(geom|stat)_", nm)) {
    gg <- .schema_ggplot_entry(if (identical(ent$package, "ggplot2")) nm else paste0(ent$package, "::", nm))
    if (!is.null(gg)) {
      for (k in setdiff(names(gg$args), names(ent$args))) ent$args[[k]] <- gg$args[[k]]
      # the catalog's aesthetics (those it needs marked) and the layer's own
      cat_aes <- ent$aes %||% list()
      ent$aes_required <- names(Filter(function(a) isTRUE(a$required), cat_aes))
      # a required one's alternatives (geom_errorbar's x or y: the bars
      # upright or across)
      ors <- lapply(cat_aes[ent$aes_required], function(a) as.character(unlist(a$or)))
      ent$aes_or <- ors[lengths(ors) > 0L]
      ent$aes <- unique(c(names(cat_aes), gg$aes))
    }
  }
  # a function of the report's template's series (tflspec#1096): its own
  # entry, formals included; before the fallbacks (no series function has
  # a name of tflspec's dictionary: .series_fns_clash())
  if (is.null(ent)) {
    sf <- .series_fn_entry_in_context(fn)
    if (!is.null(sf)) return(if (!is.null(sf$figure)) .schema_fig_common(sf, nm) else sf)
  }
  ent <- ent %||% .schema_fig_entries()[[nm]] %||%
    # a ggplot2 layer function (geom_area, ggrepel::geom_text_repel): from
    # the installed package itself
    (if (grepl("^(geom|stat)_", nm)) .schema_ggplot_entry(fn)) %||%
    # any other function of a plot ggplot2 exports (scale_colour_brewer,
    # theme_bw, guide_axis): by its formals (R/spec_figure.R)
    (if (!grepl("::", fn, fixed = TRUE) || startsWith(fn, "ggplot2::")) .schema_gg_entry(nm)
     # one of an extension's (ggh4x::facet_grid2, patchwork::inset_element)
     else .schema_gg_entry(nm, sub("::.*$", "", fn)))
  if (is.null(ent)) return(NULL)
  # a figure's function: the arguments its kind shares, typed
  if (!is.null(ent$figure)) ent <- .schema_fig_common(ent, nm)
  .schema_add_formals(.schema_public(ent), nm)
}

# The keys of an entry in the file for tflspec's own checks (`page:`'s calls:
# R/spec_keys.R): not part of what tfl_schema() gives its callers
.schema_own_keys <- c("supplied", "also")
.schema_public <- function(ent) if (is.list(ent)) ent[setdiff(names(ent), .schema_own_keys)] else ent

# The function's own formals, the data's arguments left out, and `required`:
# those with no default value (`...` is never required).  `data_args`: which
# of the formals are the data's (`.schema_data_args`: `x`, `plan`, `.plan`,
# `data`, `mapping`, `ard`), the ones a card never shows.  `formal_defaults`:
# the formals whose default is a literal constant (one TRUE/FALSE, one
# number, one string, or NULL), by name; a call, a symbol or no default gives
# none.  From the installed package; none when it is not installed or has no
# such function.
.schema_data_args <- c("x", "plan", ".plan", "data", "mapping", "ard")
.schema_add_formals <- function(ent, nm) {
  pkg <- ent$package %||% "rtfreporter"
  f <- if (requireNamespace(pkg, quietly = TRUE)) {
    tryCatch(formals(getExportedValue(pkg, nm)), error = function(e) NULL)
  }
  if (is.null(f)) return(ent)
  .schema_formals_fields(ent, f)
}

# an entry's formals' fields from the formals `f` (a series function's are
# its parsed file's, R/series_fns.R)
.schema_formals_fields <- function(ent, f) {
  ent$data_args <- intersect(names(f), .schema_data_args)
  f <- f[setdiff(names(f), .schema_data_args)]
  ent$formals <- names(f)
  ent$required <- names(f)[vapply(f, function(v) is.symbol(v) && !nzchar(as.character(v)), NA) &
                             names(f) != "..."]
  lit <- vapply(f, function(v) {
    is.null(v) || (is.atomic(v) && length(v) == 1L && !is.na(v))
  }, NA) & names(f) != "..."
  ent$formal_defaults <- f[lit]
  ent
}

# `rtfreporter::plan_cells` and `plan_cells` are one entry
.schema_fn_name <- function(fn) sub("^.*::", "", fn)

# ---- the type notation -------------------------------------------------------

# "list<vec<string, number>>|string" -> a parsed type: list(kind, args), the
# alternatives of a `|` as kind "either" (each text parsed once: a code
# writer asks for the same types again and again)
.schema_type <- function(txt) {
  if (!is.character(txt) || length(txt) != 1L || is.na(txt)) return(.schema_type_parse(txt))
  key <- paste0("t:", txt)
  hit <- .schema_cache$types[[key]]
  if (!is.null(hit)) return(hit)
  if (is.null(.schema_cache$types)) .schema_cache$types <- new.env(hash = TRUE, parent = emptyenv())
  out <- .schema_type_parse(txt)
  assign(key, out, envir = .schema_cache$types)
  out
}

.schema_type_parse <- function(txt) {
  txt <- trimws(txt)
  alts <- .schema_split(txt, "|")
  if (length(alts) > 1L) {
    return(list(kind = "either", args = lapply(alts, .schema_type)))
  }
  if (grepl("^enum\\[", txt)) {
    v <- sub("^enum\\[(.*)\\]$", "\\1", txt)
    return(list(kind = "enum", args = strsplit(v, "|", fixed = TRUE)[[1L]]))
  }
  m <- regmatches(txt, regexec("^([a-z_]+)<(.*)>$", txt))[[1L]]
  if (length(m)) {
    inner <- .schema_split(m[3L], ",")
    # (function<rev>: a function of these names only)
    if (m[2L] %in% c("rows", "call", "function")) {
      return(list(kind = m[2L], args = trimws(inner)))
    }
    return(list(kind = m[2L], args = lapply(inner, .schema_type)))
  }
  list(kind = txt, args = list())
}

# split at `sep` outside < > and [ ]
.schema_split <- function(x, sep) {
  ch <- strsplit(x, "")[[1L]]
  depth <- 0L
  out <- character()
  cur <- ""
  for (c in ch) {
    if (c %in% c("<", "[")) depth <- depth + 1L
    if (c %in% c(">", "]")) depth <- depth - 1L
    if (c == sep && depth == 0L) {
      out <- c(out, cur)
      cur <- ""
    } else {
      cur <- paste0(cur, c)
    }
  }
  trimws(c(out, cur))
}

.schema_scalars <- c("string", "integer", "number", "logical", "column", "stat",
                     "template", "enum", "function", "tilde", "lambda", "date", "math")

# a date as its text, 2024-01-01 (a date scale's limits, breaks)
.schema_date_re <- "^[0-9]{4}-[0-9]{2}-[0-9]{2}$"
.schema_is_date <- function(v) {
  is.character(v) && length(v) == 1L && !is.na(v) && grepl(.schema_date_re, v) &&
    !is.na(suppressWarnings(as.Date(v, optional = TRUE)))
}

# a function by its name (mean_se, Hmisc::smean.cl.normal): a name R
# writes bare, or pkg::name
.schema_fun_name_re <- "^([A-Za-z][A-Za-z0-9.]*::)?([A-Za-z]|[.][A-Za-z._])[A-Za-z0-9._]*$"
.schema_is_fun_name <- function(v) {
  is.character(v) && length(v) == 1L && !is.na(v) && grepl(.schema_fun_name_re, v) &&
    !sub("^.*::", "", v) %in% c("TRUE", "FALSE", "NULL", "NA", "Inf", "NaN", "function",
                                "if", "else", "for", "while", "repeat", "in", "next", "break")
}

# a formula as its text (y ~ x, ~ . / 7): text that parses as one
.schema_is_tilde <- function(v) {
  if (!is.character(v) || length(v) != 1L || is.na(v) || !grepl("~", v, fixed = TRUE)) return(FALSE)
  e <- tryCatch(str2lang(v), error = function(err) NULL)
  is.call(e) && identical(e[[1L]], as.name("~"))
}

# a function written out as its text (function(x) mean(x) + sd(x), or
# \(x) ...): text that parses as one
.schema_is_lambda <- function(v) {
  if (!is.character(v) || length(v) != 1L || is.na(v) || !grepl("^\\s*(function|\\\\)\\s*\\(", v)) {
    return(FALSE)
  }
  e <- tryCatch(str2lang(v), error = function(err) NULL)
  is.call(e) && identical(e[[1L]], as.name("function"))
}

# a plotmath expression as its text (10^.x, alpha[.x]): text that parses
# as one expression, no formula and no function written out (the `expr` of
# scales::label_math(), written bare: label_math(10^.x))
.schema_is_math <- function(v) {
  if (!is.character(v) || length(v) != 1L || is.na(v) || !nzchar(trimws(v))) return(FALSE)
  e <- tryCatch(str2lang(v), error = function(err) NULL)
  (is.call(e) || is.name(e)) && !(is.call(e) && identical(e[[1L]], as.name("~"))) &&
    !(is.call(e) && identical(e[[1L]], as.name("function")))
}

# whether a call's function is one a call<...> type names: by its name
# (the package left out), or a pattern of it (label_*)
.schema_call_named <- function(f, names) {
  if (!length(names)) return(TRUE)
  nm <- .schema_fn_name(f)
  if (nm %in% names) return(TRUE)
  pat <- names[grepl("*", names, fixed = TRUE)]
  any(vapply(pat, function(p) grepl(utils::glob2rx(p), nm), NA))
}

# ---- checking an item ----------------------------------------------------------

#' Check one spec item against the schema
#'
#' One item of a spec's `content:` ([tfl_item()]): its function is one the
#' schema or its package knows; each argument is the function's (its
#' formals, or the grammar of its `...`); each value has the argument's
#' type.  What the reader of a spec file calls on every item, and what the
#' AI review reports.
#'
#' An argument the function does not have is a **warning**, not an error:
#' the last word is the installed package's formals when the code runs (a
#' newer package may have it).  An argument the schema marks `renamed_to`
#' says what it is now and since which version, in the words the GUI's
#' suggestion and the AI review also use.
#'
#' @param item A [tfl_item()] (or a list with `fn` and `args`).
#' @return The problems: a data frame (`fn`, `arg`, `level` -- `"error"` or
#'   `"warning"` -- and `message`), no rows when the item is fine.
#' @examples
#' tfl_schema_check(tfl_item("plan_sort", list(keys = c("-n", "SOC"))))
#' tfl_schema_check(tfl_item("plan_sort", list(keys = c("-n"), sort = 1)))
#' @seealso [tfl_schema()]
#' @export
tfl_schema_check <- function(item) {
  .schema_check_item(item, part = TRUE)
}

.schema_check_plain <- function(item) .schema_check_item(item, part = FALSE)

# the kinds (and the entries) plan_cells() takes besides a variable's name
.cells_kinds <- c("categorical", "continuous", "hierarchical", "dichotomous", "missing",
                  "attributes", "total_n", "default")

.schema_check_item <- function(item, part = TRUE) {
  fn <- item$fn
  out <- data.frame(fn = character(), arg = character(), level = character(),
                    message = character(), stringsAsFactors = FALSE)
  # a figure's named plot: its items, each; a figure's R item: R
  if (inherits(item, "tfl_plot")) {
    return(do.call(rbind, c(list(out), lapply(item$items, tfl_schema_check),
                            list(.schema_check_plot_aes(item)))))
  }
  if (identical(fn, ".r")) return(out)
  # a part (another plan's rows under the table's): its own items, each, and
  # the part's arguments as any item's (its data and content have no type)
  if (part && .is_part(item)) {
    inner <- lapply(.part_items(item$args$content), tfl_schema_check)
    top <- item
    top$args$content <- NULL
    if (!is.null(item$args$data) && !is.list(item$args$data)) {
      out[1L, ] <- list(fn, "data", "error", "a part's data is a map (source: ard, or source: dataset with its dataset)")
    }
    if (!length(item$args$content)) {
      out[nrow(out) + 1L, ] <- list(fn, "content", "error", "a part's content is its own table items")
    }
    top$args$data <- NULL
    return(do.call(rbind, c(list(out, .schema_check_plain(top)), inner)))
  }
  bad <- function(arg, msg, level = "error") {
    out[nrow(out) + 1L, ] <<- list(fn, arg, level, msg)
  }
  if (!is.character(fn) || length(fn) != 1L || !nzchar(fn)) {
    bad("", "the item names no function")
    return(out)
  }
  ent <- tfl_schema(fn)
  # a geom drawn by another stat (geom_step(stat = "ecdf")), a stat by
  # another geom (stat_summary(geom = "errorbar")): the other's parameters
  ent <- .schema_item_entry(ent, fn, item$args %||% list())
  # a figure's own ggplot2 layer: the layer function's aesthetics and
  # parameters (R/spec_figure.R)
  if (identical(fn, "geom") && identical(ent$figure, "layer")) .schema_check_geom(item, bad)
  # a layer's mapping: aesthetics it has (R/spec_figure.R)
  .schema_check_mapping(fn, ent, item$args$mapping, bad)
  # its values: columns, or expressions of a mapping's form (R/fig_aes.R)
  .schema_check_aes_values(fn, ent, item$args %||% list(), bad)
  f <- .schema_formals(fn, ent)
  if (is.null(ent) && is.null(f)) {
    bad("", sprintf("%s is a function neither the schema nor its package has", fn))
    return(out)
  }
  args <- item$args %||% list()
  dots <- ent$dots
  # (a figure's function has no data argument: as_labeller(x =), unit(x =))
  known <- setdiff(names(f) %||% character(),
                   c("...", "plan", ".plan", "data", if (is.null(ent$figure)) "x"))
  known <- unique(c(known, names(ent$args)))
  if (!is.null(dots) && identical(dots$style, "positional")) known <- unique(c(known, dots$key))
  # what its `...` is, when a person confirmed it (inst/dict/dots.csv): a
  # name of none of its arguments is then a value (variadic) or an error
  # (ignored); `reads` names are the schema's, as the formals' are
  dk <- if ("..." %in% names(f)) .dots_kind(fn, ent$package) else character()
  for (a in names(args)) {
    v <- args[[a]]
    if (inherits(v, "tfl_unset")) next
    # a layer's argument by ggplot2's other spelling (color, pch, lwd) is
    # the aesthetic it spells, as ggplot2 reads it
    ka <- .schema_layer_arg_name(ent, a, known)
    # a figure's arrangement item says how it joins the plots (op: "&")
    if (identical(a, "op") && !is.null(ent$figure)) {
      if (!v %in% c("+", "&")) bad(a, "op is + or &")
      next
    }
    if (!is.null(ent$args[[ka]]$renamed_to)) {
      bad(a, .schema_renamed_text(fn, a, ent$args[[ka]]), "warning")
      next
    }
    if (ka %in% names(ent$args) && !is.null(ent$args[[ka]]$type)) {
      msg <- .schema_fits(v, .schema_type(ent$args[[ka]]$type), a)
      if (!is.null(msg)) bad(a, msg)
      # the calls inside the value, each by its own entry (a figure's too:
      # theme(axis.text = element_text(sizee = 1)),
      # scale_y_continuous(labels = scales::label_percent(acuracy = 1)))
      if (is.null(msg)) {
        for (p in .schema_check_calls_in(v, figure = .fig_is_figure_fn(fn))) bad(a, p$message, p$level)
      }
    } else if (!is.null(dots) && identical(dots$style, "positional") && identical(a, dots$key)) {
      msg <- .schema_fits(v, .schema_type(dots$type), a)
      if (!is.null(msg)) bad(a, msg)
      # (a figure's calls inside them: guide_axis_stack()'s guides)
      if (is.null(msg) && !is.null(ent$figure)) {
        for (p in .schema_check_calls_in(v, figure = TRUE)) bad(a, p$message, p$level)
      }
    } else if (!is.null(.schema_removed[[fn]][[a]])) {
      bad(a, sprintf("%s(%s = ) was removed in rtfreporter 0.9.0: %s", fn, a,
                     .schema_removed[[fn]][[a]]))
    } else if (!ka %in% known && !is.null(.schema_guide_old_text(fn, ent, a))) {
      bad(a, .schema_guide_old_text(fn, ent, a), "warning")
    } else if (!ka %in% known && !is.null(ent$figure) && !is.null(.fig_legacy_arg_text(fn, a))) {
      bad(a, .fig_legacy_arg_text(fn, a), "warning")
    } else if (!ka %in% known) {
      if (identical(fn, "plan_cells") && !a %in% .cells_kinds && make.names(a) != a) {
        # a row's label as an entry of its own ("Mean (SD)": [...]) names
        # no variable: it goes under its kind (continuous: {"Mean (SD)": ...})
        bad(a, sprintf(paste0("plan_cells: `%s` is a row's label, not a variable or a kind: ",
                              "put the rows under their kind (continuous: {\"%s\": ...})"), a, a))
      } else if (!is.null(dots) && identical(dots$style, "named")) {
        msg <- .schema_fits(v, .schema_type(dots$type), a)
        if (!is.null(msg)) bad(a, msg)
      } else if (identical(dk, "variadic")) {
        next                                 # its `...` is a list of values (1-20-4-5)
      } else if (identical(dk, "ignored")) {
        bad(a, sprintf("%s has no argument `%s` and takes no other%s", fn, a,
                       if (length(known)) paste0(" (it has: ", paste(known, collapse = ", "), ")") else ""))
      } else if (!is.null(f) && "..." %in% names(f) && is.null(ent)) {
        next                                 # a function of `...` the schema does not cover
      } else {
        bad(a, sprintf("%s has no argument `%s`%s", fn, a,
                       if (length(known)) paste0(" (it has: ", paste(known, collapse = ", "), ")") else ""),
            "warning")
      }
    }
  }
  out
}

# The problems of the calls inside a value ({fn: rtf_border, args: {top:
# {fn: rtf_border_line, args: {style: wavy}}}}), each the schema has an
# entry for, by that entry: a list of (level, message), the message naming
# the call ("rtf_border_line(style = ) is ...").
.schema_check_calls_in <- function(v, figure = FALSE) {
  if (inherits(v, "tfl_call")) {
    if (is.null(tfl_schema(v$fn))) {
      if (!figure) return(list())
      # a figure's pkg::fn of an installed package that has no such
      # function (scales::label_procent): ggplot2 would stop at the draw
      pkg <- if (grepl("::", v$fn, fixed = TRUE)) sub("::.*$", "", v$fn)
      if (!is.null(pkg) && requireNamespace(pkg, quietly = TRUE) &&
          !sub("^.*::", "", v$fn) %in% getNamespaceExports(pkg)) {
        return(list(list(level = "error",
                         message = sprintf("%s has no function %s()", pkg, sub("^.*::", "", v$fn)))))
      }
      # a layer's table of constants, data.frame(y = c(-30, 20)): its
      # columns by name, of one length (or one that divides it)
      if (identical(v$fn, "data.frame")) {
        p <- .schema_check_data_frame(v$args %||% list())
        if (length(p)) return(p)
      }
      # a layer's rows of a data by name, subset(km, censored): the data's
      # name and the condition, R's text that parses
      if (identical(v$fn, "subset")) return(.schema_check_data_rows(v))
      # a plotmath title, expression(AUC[0-24]): its one argument, an
      # expression R parses
      if (v$fn %in% .fig_plotmath_fns) {
        bad <- !identical(names(v$args %||% list()), "expr") || !.fig_is_plotmath(v$args$expr)
        return(if (bad) list(list(level = "error", message = sprintf(paste0(
          "%s() takes one argument, expr: a plotmath expression as its text ",
          "(AUC[0-24]~(ng/mL))"), v$fn))) else list())
      }
      # (seq(), alpha(), as.Date(): the calls inside theirs)
      return(do.call(c, c(list(list()), lapply(v$args %||% list(), .schema_check_calls_in, figure = TRUE))))
    }
    p <- .schema_check_item(list(fn = v$fn, args = v$args %||% list()), part = FALSE)
    fn <- .schema_fn_name(v$fn)
    return(lapply(seq_len(nrow(p)), function(i) list(
      level = p$level[i],
      message = if (identical(p$fn[i], v$fn) && nzchar(p$arg[i]))
        sprintf("%s(%s = )%s%s", fn, p$arg[i],
                if (grepl("^[A-Za-z_.][A-Za-z0-9_.]*\\(", p$message[i])) ": " else " ",
                p$message[i]) else
        sprintf("%s(): %s", fn, p$message[i]))))
  }
  if (is.list(v) && !is.object(v)) {
    return(do.call(c, c(list(list()), lapply(v, .schema_check_calls_in, figure = figure))))
  }
  list()
}

# data.frame()'s problems, as .schema_check_calls_in() says them
.schema_check_data_frame <- function(a) {
  if (!length(a)) {
    return(list(list(level = "error",
                     message = "data.frame() takes its columns by name: {fn: data.frame, args: {y: [-30, 20]}}")))
  }
  cols <- a[!names(a) %in% c("stringsAsFactors", "check.names", "row.names")]
  lens <- vapply(cols, function(x) if (inherits(x, c("tfl_r", "tfl_call"))) NA_integer_ else length(x), 1L)
  lens <- lens[!is.na(lens)]
  if (length(lens) && (any(lens == 0L) || any(max(lens) %% lens != 0L))) {
    return(list(list(level = "error", message = sprintf(
      "data.frame(): its columns have %s values; each needs as many as the longest (or one)",
      paste(sprintf("%s %d", names(lens), lens), collapse = ", ")))))
  }
  list()
}

# The name a layer's argument is checked by: ggplot2's own spelling of an
# aesthetic (color is colour, pch shape, lty linetype) when the layer has
# that one and not the name given; any other as it is
.schema_layer_arg_name <- function(ent, a, known) {
  if (!identical(ent$figure, "layer") || a %in% known || !requireNamespace("ggplot2", quietly = TRUE)) {
    return(a)
  }
  std <- ggplot2::standardise_aes_names(a)
  if (std %in% known) std else a
}

# Arguments rtfreporter removed, and where what they said goes now: the
# check names the replacement (an error), and nothing else -- the GUI's
# cards, the AI's table -- offers them
.schema_removed <- list(
  rtf_tables = list(
    font_size_half_points = paste0(
      "a table's font size is its plan's, plan_style(font_size_half_points = ) ",
      "(a listing's, as_rtftables(font_size_half_points = )); in the sheets, the ",
      "report sheet's table_font_size_half_points"),
    read_attributes = "it is the table's own, rtftable(read_attributes = )"))

# The one wording of a renamed argument: what the check, the GUI's
# suggestion and the AI review all say.
.schema_renamed_text <- function(fn, arg, a) {
  since <- a$until %||% a$since
  sprintf("%s(%s = ) is now `%s`%s.", fn, arg, a$renamed_to,
          if (!is.null(since)) paste0(" (since ", since, ")") else "")
}

# An argument the schema says arrived in a later version than the one
# installed (`since: "rtfreporter 0.8.2.9047"`): said as a warning before
# the code is written, never a stop -- the last word is the installed
# package's own formals when the code runs.
.schema_need_version <- function(item) {
  ent <- tfl_schema(item$fn)
  if (is.null(ent)) return(invisible(NULL))
  for (a in intersect(names(item$args), names(ent$args))) {
    since <- ent$args[[a]]$since
    if (is.null(since)) next
    pv <- strsplit(trimws(since), "[[:space:]]+")[[1L]]
    if (length(pv) != 2L || !requireNamespace(pv[1L], quietly = TRUE)) next
    if (utils::packageVersion(pv[1L]) < pv[2L]) {
      warning(sprintf(paste0(
        "%s(%s = ) is in %s >= %s; this one is %s, so the code may not run ",
        "until it is updated."), item$fn, a, pv[1L], pv[2L],
        as.character(utils::packageVersion(pv[1L]))), call. = FALSE)
    }
  }
  invisible(NULL)
}

# the function's formals, from its package (NULL when it is not installed)
.schema_formals <- function(fn, ent) {
  pkg <- if (grepl("::", fn, fixed = TRUE)) sub("::.*$", "", fn) else ent$package %||% "rtfreporter"
  nm <- .schema_fn_name(fn)
  if (!requireNamespace(pkg, quietly = TRUE)) return(NULL)
  ns <- asNamespace(pkg)
  if (!exists(nm, envir = ns, inherits = FALSE)) return(NULL)
  formals(get(nm, envir = ns))
}

# NULL when `v` (as the spec holds it) has the type, else what is wrong
.schema_fits <- function(v, ty, a = "") {
  # texts built of constants that do not evaluate (sprintf("%d", 1.5)):
  # the code would stop there
  if (.schema_has_list(ty) && !is.null(err <- .schema_r_texts(v, why = TRUE))) {
    return(sprintf("is texts built by R that do not evaluate: %s", err))
  }
  nx <- .schema_pure_r(ty)
  if (.schema_ok(v, ty, nx)) return(if (nx) .neutral_literal_msg(v, a))
  # a slot that takes only R: a string that is no neutral condition, and
  # how to write R; a slot that also takes a string says nothing of `!r`
  if (nx) {
    m <- .neutral_refusal(v, a)
    if (!is.null(m)) return(m)
  }
  # a list of fixed words: the ones that are none of them, by name
  w <- .schema_list_words(v, ty)
  if (!is.null(w)) {
    return(sprintf("has %s; it takes %s", paste0("\"", w$bad, "\"", collapse = ", "), .schema_show(w$type)))
  }
  sprintf("is %s; it takes %s", .schema_what(v), .schema_show(ty))
}

# The words of `v` that a list of fixed words (list<enum[...]>, alone or one
# of the type's alternatives) does not have: list(bad, type), the words and
# the enum; NULL when `v` is no plain list of words or has none
.schema_list_words <- function(v, ty) {
  if (is.object(v) || !is.null(names(v)) || !length(v)) return(NULL)
  if (!all(vapply(v, function(x) is.character(x) && length(x) == 1L && !is.object(x), NA))) return(NULL)
  # (one word, where the type takes one word too: its own message has them all)
  if (ty$kind == "either" && length(v) == 1L && any(vapply(ty$args, function(t) identical(t$kind, "enum"), NA))) return(NULL)
  for (t in if (ty$kind == "either") ty$args else list(ty)) {
    if (!identical(t$kind, "list") || length(t$args) != 1L || !identical(t$args[[1L]]$kind, "enum")) next
    bad <- setdiff(unlist(v), unlist(t$args[[1L]]$args))
    if (length(bad)) return(list(bad = bad, type = t$args[[1L]]))
  }
  NULL
}

# The members a value is checked against: a bare `call` next to a family
# of calls (call|call<position_*>|string|r, a layer's position) is the
# field's pick of names, the family the calls it takes
.schema_either_members <- function(ty) {
  m <- ty$args
  is_call <- vapply(m, function(t) identical(t$kind, "call"), NA)
  bare <- is_call & !lengths(lapply(m, function(t) unlist(t$args)))
  fam <- is_call & vapply(m, function(t) any(endsWith(as.character(unlist(t$args)), "_*")), NA)
  if (any(bare) && any(fam)) m[!bare] else m
}

# `nx`: a slot of only R, where a neutral string (R/neutral.R) is a condition
.schema_ok <- function(v, ty, nx = FALSE) {
  k <- ty$kind
  if (k == "either") return(any(vapply(.schema_either_members(ty), function(t) .schema_ok(v, t, nx), NA)))
  if (k %in% c("r", "formula", "guard")) {
    return(inherits(v, c("tfl_r", "tfl_spec_expr", "tfl_spec_formula", "formula")) ||
             (nx && is.character(v) && length(v) == 1L && isTRUE(.neutral_expr(v))))
  }
  if (k == "call") {
    if (inherits(v, "cell_rows")) return("cell_rows" %in% unlist(ty$args))
    # the call written as R (`!r cell_rows("1" = "{n}")`, what a template's
    # items hold), by its function's name with or without its package
    # (`!r rtfreporter::rtf_border(top = "single")`)
    if (inherits(v, "tfl_r")) {
      e <- tryCatch(str2lang(paste(as.character(unclass(v)), collapse = "\n")),
                    error = function(err) NULL)
      if (!is.call(e)) return(FALSE)
      f <- e[[1L]]
      if (is.call(f) && identical(f[[1L]], as.name("::")) && length(f) == 3L) f <- f[[3L]]
      return(is.name(f) && .schema_call_named(as.character(f), unlist(ty$args)))
    }
    if (!inherits(v, c("tfl_call", "tfl_spec_call"))) return(FALSE)
    f <- if (inherits(v, "tfl_call")) v$fn else v$fun
    return(.schema_call_named(f, unlist(ty$args)))
  }
  if (k == "list") {
    # numbers written as arithmetic of numbers (!r 2^(-2:2), !r c(-10^(2:0), 0))
    # and texts built of constants (!r paste0("W", seq(0, 24, by = 4)))
    if (inherits(v, "tfl_r")) v <- .schema_r_numbers(v) %||% .schema_r_texts(v) %||% v
    if (inherits(v, c("tfl_r", "tfl_call"))) return(FALSE)
    el <- if (is.list(v)) v else as.list(v)
    return(all(vapply(el, function(e) .schema_ok(e, ty$args[[1L]], nx), NA)))
  }
  if (k %in% c("vec", "map")) {
    if (inherits(v, c("tfl_r", "tfl_call")) || is.data.frame(v)) return(FALSE)
    if (is.null(names(v)) || !length(v)) return(FALSE)
    el <- if (is.list(v)) v else as.list(v)
    return(all(vapply(el, function(e) .schema_ok(e, ty$args[[2L]]), NA)))
  }
  if (k == "rows") {
    if (is.data.frame(v)) return(all(names(v) %in% ty$args))
    return(is.list(v) && all(vapply(v, function(r) is.list(r) && all(names(r) %in% ty$args), NA)))
  }
  # an object made by a call (`x: !r survfit2(...)`) or the report's own by
  # its name (f_km's `x: !r km_fit`, its model item), and a figure
  # style value the program reads (!r tfl_num("censor_size", "km"),
  # tfl_fig_setup_code()'s accessors; canon 12-07: the look in one place)
  if (inherits(v, "tfl_r")) {
    if (identical(k, "object") && .schema_r_is_call(v, name = TRUE)) return(TRUE)
    if (k %in% c("number", "integer", "string", "enum") && .schema_r_is_style(v)) return(TRUE)
  }
  # a scalar; a number written as arithmetic of constants (!r 1/5, !r -0.4 * pi)
  if (k %in% c("number", "integer") && inherits(v, "tfl_r")) v <- .schema_r_number(v) %||% v
  # a logical constant written as R (table_plan(label = !r NA): no label column)
  if (identical(k, "logical") && inherits(v, "tfl_r") &&
      trimws(paste(as.character(unclass(v)), collapse = "\n")) %in% c("TRUE", "FALSE", "NA")) return(TRUE)
  # a text built of constants (labs(caption = sprintf("N = %d", 120L)))
  if (identical(k, "string") && inherits(v, "tfl_r")) {
    tx <- .schema_r_texts(v)
    if (length(tx) == 1L) v <- tx
  }
  if (is.list(v) || inherits(v, c("tfl_r", "tfl_call")) || length(v) != 1L) return(FALSE)
  switch(k,
    logical = is.logical(v),
    integer = is.numeric(v) && !is.na(v) && v == round(v),
    number = is.numeric(v),
    enum = as.character(v) %in% ty$args,
    "function" = .schema_is_fun_name(v) &&
      (!length(ty$args) || .schema_call_named(v, unlist(ty$args))),
    tilde = .schema_is_tilde(v),
    lambda = .schema_is_lambda(v),
    math = .schema_is_math(v),
    date = .schema_is_date(v) || ((is.logical(v) || is.character(v)) && is.na(v)),
    is.character(v) || is.numeric(v) || is.logical(v))
}

# Is the !r expression one call (survfit2(...), pkg::f(...)), or, with
# `name`, an object's name (km_fit)?
.schema_r_is_call <- function(v, name = FALSE) {
  e <- tryCatch(str2lang(paste(as.character(unclass(v)), collapse = "\n")), error = function(err) NULL)
  is.call(e) || (name && is.name(e))
}

# Is the !r expression a figure style value: tfl_num() or tfl_setting() of
# texts (the key, the figure type), the program's setup's accessors?
.schema_r_is_style <- function(v) {
  e <- tryCatch(str2lang(paste(as.character(unclass(v)), collapse = "\n")), error = function(err) NULL)
  is.call(e) && is.name(e[[1L]]) && as.character(e[[1L]]) %in% c("tfl_num", "tfl_setting") &&
    length(e) %in% 2:3 && all(vapply(as.list(e)[-1L], function(a) is.character(a) && length(a) == 1L, NA))
}

# An !r expression that is arithmetic of numbers (1/5, -0.4 * pi, 2^10) as
# the number it is, else NULL: a number of the spec written as R reads
.schema_r_number <- function(v) {
  e <- tryCatch(str2lang(as.character(unclass(v))), error = function(err) NULL)
  ok <- function(x) {
    if (is.numeric(x)) return(length(x) == 1L)
    if (is.name(x)) return(as.character(x) %in% c("pi", "Inf"))
    if (!is.call(x) || !is.name(x[[1L]])) return(FALSE)
    if (!as.character(x[[1L]]) %in% c("+", "-", "*", "/", "^", "(")) return(FALSE)
    all(vapply(as.list(x)[-1L], ok, NA))
  }
  if (is.null(e) || !ok(e)) return(NULL)
  n <- eval(e, baseenv())
  if (is.numeric(n) && length(n) == 1L && !is.na(n)) n
}

# An !r expression that is numbers written as arithmetic of numbers, in
# c() and `:` too (2^(-2:2), c(-10^(2:0), 0, 10^(0:2)), 0:4 * 12), and
# base R's functions of numbers (seq(0.05, 0.95, by = 0.05), range(c(0.25,
# 4)), log10(c(1, 10)), rev(), rep()), as those numbers (at most 1000),
# else NULL: numbers of the spec written as R
.schema_r_numbers_fns <- c("+", "-", "*", "/", "^", "(", ":", "c", "seq", "seq_len", "rev",
                           "sort", "range", "min", "max", "abs", "sqrt", "exp", "log", "log2",
                           "log10", "round", "signif", "rep")
# (named: seq()'s by / length.out ..., rep()'s times / each, log()'s base)
.schema_r_numbers_args <- c("", "from", "to", "by", "length.out", "times", "each", "base",
                            "digits", "decreasing")
.schema_r_numbers <- function(v) {
  e <- tryCatch(str2lang(as.character(unclass(v))), error = function(err) NULL)
  ok <- function(x) {
    if (is.numeric(x)) return(length(x) == 1L)
    if (is.name(x)) return(as.character(x) %in% c("pi", "Inf"))
    if (!is.call(x) || !is.name(x[[1L]])) return(FALSE)
    if (!as.character(x[[1L]]) %in% .schema_r_numbers_fns) return(FALSE)
    a <- as.list(x)[-1L]
    # (named: seq()'s by / length.out ..., rep()'s times / each, log()'s base)
    nm <- names(a) %||% rep("", length(a))
    all(nm %in% .schema_r_numbers_args) &&
      all(vapply(a, function(y) ok(y) || is.logical(y), NA))
  }
  if (is.null(e) || !ok(e)) return(NULL)
  n <- tryCatch(eval(e, baseenv()), error = function(err) NULL)
  if (is.numeric(n) && length(n) >= 1L && length(n) <= 1000L && !anyNA(n)) as.numeric(n)
}

# An !r expression that builds texts of constants only, as R writes a
# title (sprintf("N = %d", 120L)) or a scale's labels (paste0("W", seq(0, 24, by = 4)), sprintf("Day %d", 1:10),
# c("BL", paste("Week", c(4, 8)))): its functions and names are of the
# list below, its numbers of a sequence at most 10000; the expression, or
# NULL for any other
.schema_r_texts_fns <- c("c", "paste", "paste0", "sprintf", "format", "formatC", "seq", "[",
                         "seq_len", "rep", "rev", "toupper", "tolower", "trimws", "round",
                         ":", "+", "-", "*", "/", "^", "(")
.schema_r_texts_names <- c("pi", "LETTERS", "letters", "month.abb", "month.name")

.schema_r_texts_expr <- function(v) {
  if (!inherits(v, "tfl_r")) return(NULL)
  e <- tryCatch(str2lang(paste(as.character(unclass(v)), collapse = "\n")), error = function(err) NULL)
  texts <- FALSE
  ok <- function(x, big = FALSE) {
    if (is.character(x)) {
      texts <<- TRUE
      return(length(x) == 1L)
    }
    if (is.numeric(x) || is.logical(x)) return(length(x) == 1L && (!big || is.na(x) || abs(x) <= 10000))
    if (is.name(x)) {
      texts <<- texts || !identical(as.character(x), "pi")
      return(as.character(x) %in% .schema_r_texts_names)
    }
    if (!is.call(x) || !is.name(x[[1L]])) return(FALSE)
    f <- as.character(x[[1L]])
    if (!f %in% .schema_r_texts_fns) return(FALSE)
    if (f %in% c("paste", "paste0", "sprintf", "format", "formatC", "toupper", "tolower")) texts <<- TRUE
    all(vapply(as.list(x)[-1L], ok, NA, big = f %in% c("seq", "seq_len", "rep", ":")))
  }
  if (is.null(e) || !is.call(e) || !ok(e) || !texts) return(NULL)
  e
}

# those texts (1 to 1000 of them, no NA), else NULL; `why` TRUE: the
# error of an expression of that form that does not evaluate, as its text
.schema_r_texts <- function(v, why = FALSE) {
  e <- .schema_r_texts_expr(v)
  if (is.null(e)) return(NULL)
  r <- tryCatch(eval(e, baseenv()), error = function(err) structure(conditionMessage(err), class = "err"))
  if (inherits(r, "err")) return(if (why) unclass(r))
  if (why) return(NULL)
  if (is.character(r) && length(r) >= 1L && length(r) <= 1000L && !anyNA(r)) r
}

.schema_show <- function(ty) {
  k <- ty$kind
  if (k == "either") return(paste(vapply(ty$args, .schema_show, ""), collapse = " or "))
  if (k == "enum") return(paste0("one of ", paste(ty$args, collapse = ", ")))
  if (k %in% c("rows", "call", "function") && length(ty$args)) {
    return(paste0(k, "<", paste(ty$args, collapse = ", "), ">"))
  }
  if (length(ty$args)) return(paste0(k, "<", paste(vapply(ty$args, .schema_show, ""), collapse = ", "), ">"))
  k
}

.schema_what <- function(v) {
  if (inherits(v, "tfl_r")) return("an !r expression")
  if (inherits(v, "tfl_call")) return(paste0("a call of ", v$fn))
  if (is.data.frame(v)) return("a table")
  if (is.list(v)) return(if (is.null(names(v))) "a sequence" else "a map")
  if (length(v) != 1L) return(paste0("a sequence of ", length(v)))
  paste0(class(v)[1L], " ", format(v))
}

# ---- the spec's arguments <-> the call's ---------------------------------------

# An item's arguments as R takes them: `...` laid out (positional entries
# unnamed), each value converted by its type.
.schema_to_r <- function(fn, args) {
  ent <- tfl_schema(fn)
  dots <- ent$dots
  out <- list()
  # (a string that is no condition stops in plan_filter and in a formula's
  # slot; elsewhere -- facet_wrap(facets = "PARAM") -- it is written as before)
  strict <- identical(.schema_fn_name(fn), "plan_filter")
  for (a in names(args)) {
    v <- args[[a]]
    if (inherits(v, "tfl_unset")) {
      .ard_stop(sprintf(paste0(
        "%s: `%s` is !unset, which the spec's defaults should have resolved ",
        "before the code is written."), fn, a))
    }
    ty <- .schema_arg_type(ent, a)
    if (!is.null(dots) && identical(dots$style, "positional") && identical(a, dots$key)) {
      v <- .schema_value_to_r(v, ty, strict, a)
      el <- if (is.list(v) && !is.object(v) && is.null(names(v))) v else list(v)
      out <- c(out, el)
      names(out)[length(out) - length(el) + seq_along(el)] <- ""
      next
    }
    out[[a]] <- .schema_value_to_r(v, ty, strict, a)
  }
  out
}

# The other way: a call's arguments as the spec holds them.
.schema_from_r <- function(fn, args) {
  ent <- tfl_schema(fn)
  dots <- ent$dots
  nm <- names(args) %||% rep("", length(args))
  pos <- args[!nzchar(nm)]
  out <- list()
  # a verb that takes its entries as one named vector (`map: true`:
  # plan_labels(c(AGE = "Age")), as rtfreporter reads it): the entries
  if (length(pos) == 1L && !is.null(dots) && isTRUE(dots$map) &&
      length(pos[[1L]]) && !is.null(names(pos[[1L]])) && all(nzchar(names(pos[[1L]])))) {
    m <- as.list(pos[[1L]])
    args <- c(m, args[nzchar(nm)])
    nm <- names(args)
    pos <- list()
  }
  if (length(pos)) {
    if (is.null(dots) || !identical(dots$style, "positional")) {
      .ard_stop(sprintf("%s: an argument with no name, which the schema cannot place.", fn))
    }
    v <- if (length(pos) == 1L) pos[[1L]] else pos
    out[[dots$key]] <- .schema_value_from_r(v, .schema_type(dots$type))
  }
  for (a in nm[nzchar(nm)]) {
    out[[a]] <- .schema_value_from_r(args[[a]], .schema_arg_type(ent, a))
  }
  out
}

# The arguments of `fn` whose values name the columns a report pages on
# (`page_value: true` in schema.yml): their `{<column>}` is a page's value
.schema_page_value_args <- function(fn) {
  ent <- tryCatch(tfl_schema(fn), error = function(e) NULL)
  if (is.null(ent) || !is.list(ent$args)) return(character())
  names(ent$args)[vapply(ent$args, function(a) isTRUE(a$page_value), NA)]
}

.schema_arg_type <- function(ent, a) {
  t <- ent$args[[a]]$type
  if (!is.null(t)) return(.schema_type(t))
  d <- ent$dots
  if (!is.null(d) && (identical(d$style, "named") || identical(a, d$key))) {
    return(.schema_type(d$type))
  }
  NULL
}

# a value as R takes it, from the spec's form
.schema_value_to_r <- function(v, ty, strict = TRUE, a = "an argument") {
  # a slot of only R: each string is a neutral condition or an error, each
  # element of a list on its own (never the string as a string literal)
  if (.schema_pure_r(ty)) {
    if (is.character(v) && !inherits(v, c("tfl_r", "tfl_unset"))) {
      if (!strict && !.schema_has(ty, "formula") &&
          !all(vapply(v, function(s) isTRUE(.neutral_expr(s)), NA))) return(v)
      if (length(v) != 1L) return(lapply(as.list(v), .schema_value_to_r, ty = ty, strict = strict, a = a))
      if (!isTRUE(.neutral_expr(v))) .ard_stop(.neutral_refusal(v, a))
      v <- tfl_r(v)
    } else if (is.list(v) && !is.object(v)) {
      return(lapply(v, .schema_value_to_r, ty = ty, strict = strict, a = a))
    }
  }
  if (inherits(v, "tfl_r")) {
    txt <- as.character(unclass(v))
    # a guard (`n == 0 ~ "0"`) is the formula itself; a `where` is
    # written `~ <text>`; anything else is an expression
    if (.schema_has(ty, "guard") && grepl("~", txt, fixed = TRUE)) {
      return(stats::as.formula(txt, env = globalenv()))
    }
    if (.schema_has(ty, "formula")) return(.spec_formula(txt))
    return(.spec_expr(txt))
  }
  if (inherits(v, "tfl_call")) {
    a <- .schema_to_r(v$fn, v$args)
    if (identical(.schema_fn_name(v$fn), "cell_rows")) {
      return(do.call(rtfreporter::cell_rows, lapply(a, .schema_eval_guards)))
    }
    return(do.call(.spec_call, c(list(.schema_call_fun(v)), a)))
  }
  if (is.null(ty)) return(v)
  k <- ty$kind
  if (k == "either") {
    for (t in ty$args) if (.schema_ok(v, t)) return(.schema_value_to_r(v, t))
    return(v)
  }
  if (k == "list") {
    el <- ty$args[[1L]]
    if (is.list(v) && !is.object(v)) {
      w <- lapply(v, .schema_value_to_r, ty = el)
      if (.schema_scalar(el) && all(vapply(w, function(e) is.atomic(e) && length(e) == 1L, NA))) {
        return(.schema_coerce(unlist(w, use.names = FALSE), el))
      }
      return(w)
    }
    return(if (.schema_scalar(el)) .schema_coerce(v, el) else v)
  }
  if (k == "vec") {
    vt <- ty$args[[2L]]
    w <- if (is.list(v)) unlist(lapply(v, .schema_value_to_r, ty = vt)) else v
    return(.schema_coerce(w, vt))
  }
  if (k == "map") {
    vt <- ty$args[[2L]]
    return(lapply(v, .schema_value_to_r, ty = vt))
  }
  if (k == "rows") {
    if (is.data.frame(v)) return(v)
    cols <- ty$args
    have <- cols[vapply(cols, function(cn) any(vapply(v, function(r) !is.null(r[[cn]]), NA)), NA)]
    df <- as.data.frame(lapply(stats::setNames(have, have), function(cn)
      vapply(v, function(r) if (is.null(r[[cn]])) NA_character_ else as.character(r[[cn]]), "")),
      stringsAsFactors = FALSE)
    return(df)
  }
  .schema_coerce(v, ty)
}

# a value as the spec holds it, from R's
.schema_value_from_r <- function(v, ty) {
  if (inherits(v, "tfl_spec_expr")) return(tfl_r(v$text))
  if (inherits(v, "tfl_spec_formula")) return(tfl_r(v$text))
  if (inherits(v, "formula")) return(tfl_r(paste(deparse(v, width.cutoff = 500L), collapse = " ")))
  if (inherits(v, "tfl_spec_call")) {
    return(tfl_call(v$fun, .schema_from_r(v$fun, v$args)))
  }
  if (inherits(v, "cell_rows")) {
    a <- unclass(v)
    a <- lapply(a, function(e) if (is.list(e)) lapply(e, .schema_value_from_r, ty = NULL) else e)
    return(tfl_call("cell_rows", a))
  }
  if (is.data.frame(v)) {
    return(lapply(seq_len(nrow(v)), function(i) {
      r <- as.list(v[i, , drop = FALSE])
      r[!vapply(r, function(e) length(e) == 1L && is.na(e), NA)]
    }))
  }
  if (is.null(ty)) return(v)
  k <- ty$kind
  if (k == "either") {
    for (t in ty$args) if (.schema_ok(v, t)) return(.schema_value_from_r(v, t))
    return(v)
  }
  if (k == "vec" && is.atomic(v) && !is.null(names(v))) return(as.list(v))
  if (k == "list" && is.list(v) && !is.object(v)) return(lapply(v, .schema_value_from_r, ty = ty$args[[1L]]))
  if (k == "map" && is.list(v)) return(lapply(v, .schema_value_from_r, ty = ty$args[[2L]]))
  v
}

# A call's function as the code writes it: bare for rtfreporter's and
# tflspec's (the program attaches rtfreporter), `pkg::fn` for another
# package's (cards::continuous_summary_fns), as the call or its schema
# entry names the package.
.schema_call_fun <- function(v) {
  fn <- .schema_fn_name(v$fn)
  if (grepl("::", v$fn, fixed = TRUE)) {
    pkg <- sub("::.*$", "", v$fn)
  } else {
    pkg <- v$package %||% tfl_schema(fn)$package %||% "rtfreporter"
  }
  if (pkg %in% c("rtfreporter", "tflspec")) fn else paste0(pkg, "::", fn)
}

# guards inside cell_rows(): a `!r` there is a formula object, as R writes them
.schema_eval_guards <- function(e) {
  if (is.list(e) && !is.object(e)) {
    return(lapply(e, function(x) if (inherits(x, "tfl_spec_formula") || inherits(x, "tfl_spec_expr"))
      stats::as.formula(x$text, env = globalenv()) else x))
  }
  e
}

.schema_has <- function(ty, kind) {
  if (is.null(ty)) return(FALSE)
  if (identical(ty$kind, kind)) return(TRUE)
  any(vapply(ty$args, function(t) is.list(t) && .schema_has(t, kind), NA))
}

# whether one of a type's alternatives is a list<>
.schema_has_list <- function(ty) {
  alts <- if (identical(ty$kind, "either")) ty$args else list(ty)
  any(vapply(alts, function(t) identical(t$kind, "list"), NA))
}

.schema_scalar <- function(ty) ty$kind %in% .schema_scalars

.schema_coerce <- function(v, ty) {
  if (is.null(ty) || is.list(v)) return(v)
  k <- ty$kind
  if (k == "either") {
    for (t in ty$args) if (.schema_ok(v, t) || (is.atomic(v) && all(vapply(as.list(v), function(e) .schema_ok(e, t), NA)))) return(.schema_coerce(v, t))
    return(v)
  }
  nm <- names(v)
  out <- switch(k,
    integer = if (is.numeric(v) && all(is.na(v) | v == round(v))) as.integer(v) else v,
    number = if (is.numeric(v)) as.numeric(v) else v,
    logical = v,
    v)
  names(out) <- nm
  out
}

# The spec sheets' columns, as the schema file says them: one entry a sheet
# (its description, its columns in order, each a description and an
# example, and `at:` the argument it is)
.schema_sheets <- function() {
  if (is.null(.schema_cache$all)) .schema_all(figure = FALSE)
  .schema_cache$sheets
}

#' The help of a spec item's argument
#'
#' What the GUI's `?` and the AI kit say about one argument of a spec item:
#' the schema's description of it, or, for an argument a spec sheet's
#' column also holds (`rtf_page(paper_size = )` is the `page` sheet's
#' `paper_size`), that column's help -- one text, wherever it is read.
#'
#' @param fn A function of the spec (`"rtf_page"`, `"plan_cells"`).
#' @param arg One of its arguments.
#' @return The text, or `NA` when the schema says nothing of it.
#' @examples
#' tfl_schema_help("rtf_page", "orientation")
#' @seealso [tfl_schema()], [tfl_spec_columns()]
#' @export
tfl_schema_help <- function(fn, arg) {
  ent <- tfl_schema(fn)
  d <- ent$args[[arg]]$description
  if (!is.null(d)) return(d)
  key <- paste0(.schema_fn_name(fn), ".", arg)
  for (sh in .schema_sheets()) {
    for (cl in sh$columns) if (identical(cl$at, key)) return(cl$description)
  }
  NA_character_
}
