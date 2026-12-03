# ---- a report folded on its template's chain (PR-3b package 0) ------------------
#
# The new resolve path of PR-3b, beside the old one and wired to nothing
# yet (plan 23, package 0): a report is folded on its template's chain by
# R/tpl_chain.R's rules, the report itself the last definition, named
# "report".  No study layer (spec/defaults.yml), no style set and no
# `extends:` of the report are read: the study's page and content defaults
# live in its copy of the series (P4).
#
#   the chain        .tpl_def_folded(): the definitions root -> leaf, every
#                    one's `page:` folded too, styles and layouts alike (P1)
#   data, analysis   the report's rows over the template's by id
#                    (.rows_over(), P7); a data map is the report's own data
#                    when the template fills no analysis set from it
#   content          the report's cards over the chain's (.cards_over(..,
#                    "report"), P6), then one call per verb
#                    (.plan_merge_repeats(), the writer's step, P2)
#   page             the report's `page:` over the chain's (.page_over());
#                    the bands' `first:` / `last:` blocks are the fixed lines
#                    of the chain, the numbered lines the body
#
# Where each page value came from (P13): `attr(, "from")$page`, a named
# character vector -- for each key the definition that last set it, or
# "report":
#
#   "<key>", "<key>.<arg>"            a setting (rtf_page, rtf_style ...) and
#                                     each argument it writes
#   "<band>"                          a band (header, footer, titles,
#                                     footnotes): the last to write any of it
#   "<band>.first", "<band>.last"     a block of fixed lines: the last to
#                                     write any of its lines
#   "<band>.first.<n>", "<band>.last.<n>"   one fixed line
#   "<band>.<n>"                      one body line
#
# A registry template's report (`template: {name: demog}`, no series) folds
# on `standard_<kind>` of the study's one series (Q-A; none copied: the
# package's own tflspec_v1; several stop), the registry template's items
# between that chain and the report.

# The chain of `template` (<series>/<name>) folded root -> leaf as
# .tpl_def() folds it, every definition's `page:` folded too (P1: a
# layout's page over the pages of the styles it extends), and
# `attr(, "from")$page` (P13).  A style-only chain's page is the same as
# .tpl_def()'s.
.tpl_def_folded <- function(template, study_dir = NULL, tags = c("series", "arg")) {
  tags <- match.arg(tags)
  def <- .tpl_def(template, study_dir, tags)
  handlers <- if (identical(tags, "arg")) .arg_yaml_handlers() else .series_handlers()
  chain <- attr(def, "chain")
  files <- attr(def, "files")
  page <- list()
  from <- character()
  for (i in seq_along(files)) {
    v <- .tpl_def_read(files[[i]], handlers)[["page"]]
    if (is.null(v)) next
    page <- .page_over(page, v)
    from <- .page_from_over(from, v, chain[[i]])
  }
  def$page <- if (!is.null(page) && length(page)) page
  f <- attr(def, "from")
  f$page <- from
  attr(def, "from") <- f
  def
}

# `from` (P13: page key -> definition) after the page layer `over` of the
# definition `nm` (.page_over()'s rules: a setting by argument, a band by its
# blocks and lines, an unnamed sequence of lines replacing the body or the
# block, `!unset` taking a key, band, block or line away -- recorded as set by
# `nm`, its entries below gone)
.page_from_over <- function(from, over, nm) {
  from <- from %||% character()
  if (.tpl_is_unset(over)) return(character())
  if (!is.list(over) || !length(over)) return(from)
  under <- function(prefix) startsWith(names(from), paste0(prefix, "."))
  for (k in names(over)) {
    v <- over[[k]]
    if (is.null(v)) next
    whole <- .tpl_is_unset(v) || !is.list(v)
    if (!k %in% .page_bands) {
      if (whole || !.is_map(v)) from <- from[!under(k)]
      from[[k]] <- nm
      if (!whole && .is_map(v)) for (a in names(v)) if (!is.null(v[[a]])) from[[paste0(k, ".", a)]] <- nm
      next
    }
    if (whole) {
      from <- from[!under(k)]
      from[[k]] <- nm
      next
    }
    from[[k]] <- nm
    if (is.null(names(v))) {
      body <- grepl(paste0("^", k, "[.][^.]+$"), names(from)) &
        !names(from) %in% paste0(k, ".", .page_blocks)
      from <- from[!body]
      for (n in seq_along(v)) from[[paste0(k, ".", n)]] <- nm
      next
    }
    for (b in names(v)) {
      w <- v[[b]]
      if (is.null(w)) next
      if (!b %in% .page_blocks) {
        from[[paste0(k, ".", b)]] <- nm
        next
      }
      kb <- paste0(k, ".", b)
      if (.tpl_is_unset(w) || !is.list(w) || is.null(names(w))) from <- from[!under(kb)]
      from[[kb]] <- nm
      if (!.tpl_is_unset(w) && is.list(w)) {
        lines <- .page_lines_norm(w)
        for (n in names(lines)) if (!is.null(lines[[n]])) from[[paste0(kb, ".", n)]] <- nm
      }
    }
  }
  from
}

# A folded page as a resolved page (what tfl_resolve_output()'s page is):
# its `!unset` markers taken out, its settings and the bands' `first:` /
# `last:` blocks the configuration, the bands' numbered lines the body
# between them (.page_resolve())
.report_fold_page <- function(page) {
  pg <- .drop_unset(.page_style_norm(page %||% list()))
  if (!is.list(pg) || !length(pg)) return(list())
  sp <- .report_fold_page_split(pg)
  .page_resolve(sp$cfg, NULL, sp$own)
}

# A folded page (no `!unset` left) split: `cfg`, its settings and the bands'
# blocks; `own`, the bands' body lines
.report_fold_page_split <- function(pg) {
  cfg <- pg[setdiff(names(pg), .page_bands)]
  own <- list()
  for (b in intersect(names(pg), .page_bands)) {
    v <- pg[[b]]
    if (!is.list(v) || !length(v)) next
    if (is.null(names(v))) v <- .page_lines_norm(v)
    blk <- intersect(names(v), .page_blocks)
    if (length(blk)) cfg[[b]] <- v[blk]
    body <- v[setdiff(names(v), .page_blocks)]
    if (length(body)) own[[b]] <- body
  }
  list(cfg = cfg, own = own)
}

# The series a registry template's report takes its style from (Q-A): the
# study's one copied series; the package's own when it has copied none;
# several stop
.report_fold_series <- function(study) {
  dir <- study$dir
  s <- character()
  if (is.character(dir) && length(dir) == 1L && !is.na(dir)) {
    root <- .study_series_root(dir)
    if (dir.exists(root)) {
      s <- basename(list.dirs(root, full.names = TRUE, recursive = FALSE))
      s <- s[file.exists(file.path(root, s, "series.yml"))]
    }
  }
  if (length(s) > 1L) {
    stop(sprintf(paste0("the study copies %d series (%s): a report on a registry template takes ",
                        "standard_<kind> of the study's one series; keep one, or name ",
                        "`<series>/<template>`."), length(s), paste(s, collapse = ", ")),
         call. = FALSE)
  }
  if (length(s)) s else .style_series_default
}

# The study folder a series template is read in: the study's, when it has
# copied that series; else none (the series folders)
.report_fold_dir <- function(study, series) {
  dir <- study$dir
  if (is.character(dir) && length(dir) == 1L && !is.na(dir) &&
      file.exists(file.path(.study_series_root(dir), series, "series.yml"))) dir
}

# A report resolved by the fold: the same shape tfl_resolve_output() gives
# (attribute `resolved`), and `attr(, "from")$page` (P13).  `provenance`
# is taken for tfl_resolve_output()'s place and gives nothing more yet.
.report_fold <- function(output, study, provenance = FALSE, tokens = NULL) {
  who <- ".report_fold()"
  if (!inherits(output, "tfl_output")) stop(who, ": `output` is a tfl_output.", call. = FALSE)
  if (!inherits(study, "tfl_study_spec")) stop(who, ": `study` is a tfl_study_spec.", call. = FALSE)
  output <- .tokens_report_layer(output, tokens, who)
  output$codelists <- .codelists_refs(output$codelists, study$codelists, output$id, who)
  ts <- .tpl_spec_of(output)
  if (is.null(ts)) {
    stop(sprintf(paste0("%s: report %s names no template: every report names one, ",
                        "`template: {name: <series>/<template>}` (a code SPEC report its kind's ",
                        "style, %s/standard_%s)."),
                 who, output$id, .report_fold_series(study), output$kind %||% "table"),
         call. = FALSE)
  }
  own_said <- output$content
  # (content objects: the chain's cards go into each placed object of the
  # report's kind, as into a flat content)
  objects <- .content_cards(output$content, output$kind)
  inner <- output
  if (objects) inner$content <- list()
  out <- if (grepl("/", ts$name, fixed = TRUE)) {
    .report_fold_series_tpl(inner, study)
  } else {
    .report_fold_registry(inner, study)
  }
  from <- attr(out, "from")
  if (objects) {
    chain <- if (inherits(out$content, "tfl_r")) list() else out$content %||% list()
    placed <- .placed_objects(output)
    out$content <- lapply(output$content, function(card) {
      if (!.content_is_object(card) || !card$fn %in% placed ||
          !identical(.card_kind(card, output$kind), output$kind %||% "table")) return(card)
      cl <- .cards_over(.items_to_list(chain), .items_to_list(card$items), "report")$cards
      card$items <- .plan_merge_repeats(lapply(cl, .item_from_list), output$id)
      card
    })
  }
  add_cl <- attr(out, "fold_codelists")
  attr(out, "fold_codelists") <- NULL
  # (the report's own code lists, as tfl_resolve_output() keeps them; a
  # registry template's added)
  if (!is.null(add_cl)) out$codelists <- .tpl_add_codelists(out$codelists, add_cl)
  out$content <- .cards_apply(out$content, out$kind,
                              function(items) .any_label_default(items, out, study))
  out$content <- .cards_apply(out$content, out$kind,
                              function(items) .study_refs_prune(items, names(study$codelists)))
  attr(out, "study_codelists") <- study$codelists %||% list()
  out$content <- .cards_apply(out$content, out$kind,
                              function(items) .listing_rows_default(items, out$kind, provenance))
  out$content <- .rounding_over(out$content, study, out, own = own_said)
  attr(out, "study_rounding") <- .study_rounding(study)
  out <- .fmtsets_output(out, study)
  out$page <- .report_fold_page(out$page)
  out <- .tokens_resolve(out, study)
  out <- .page_font_to_plan(out)
  attr(out, "from") <- from
  attr(out, "resolved") <- TRUE
  out
}

# A report on a series template folded: tfl_template_resolve()'s fold
# (.tr_resolve(fold = TRUE)) as a code SPEC, its template marks dropped as
# .series_as_code() drops them
.report_fold_series_tpl <- function(output, study) {
  out <- .tr_resolve(.output_to_list(output), study = .tr_study_of(study), fold = TRUE)
  args <- if (!is.null(out$figure)) attr(out, "args")
  attr(out, "template") <- attr(out, "args") <- attr(out, "origins") <- NULL
  attr(out, "page_template") <- NULL
  if (!is.null(args)) attr(out, "args") <- args
  out
}

# A report on a registry template (`template: {name: demog}`) folded (Q-A):
# the chain of `standard_<kind>` of the study's one series, then the
# registry template's items as one definition ("template:<name>"), then
# the report's own blocks
.report_fold_registry <- function(output, study) {
  ts <- .tpl_spec_of(output)
  kind <- output$kind %||% "table"
  series <- .report_fold_series(study)
  std <- paste0(series, "/standard_", kind)
  sdir <- .report_fold_dir(study, series)
  def <- .tpl_def_folded(std, sdir)
  sr <- .tr_series(std, attr(def, "file"), sdir, ".report_fold()")
  d <- .series_resolve(def, sr, .tr_study_of(study), std)
  range <- lapply(d$content %||% list(), .item_from_list)
  lb <- list(range = range, acc = list(content = range))
  tpl <- .tpl_expand_for(output, study, lb, output$codelists)
  x <- tpl$x
  tn <- paste0("template:", ts$name)
  xo <- output
  xo$template <- NULL
  xo$data <- x$data
  xo$ard <- x$ard
  xo$content <- x$content
  xl <- .output_to_list(xo)
  y <- .output_to_list(output)
  y$template <- y$extends <- y$style <- NULL
  rows_of <- function(base, over, nm) .rows_over(base, over, nm)$rows
  y$data <- rows_of(rows_of(list(), xl$data, tn), y$data, "report")
  an <- xl$analysis %||% list()
  for (k in names(y$analysis)) {
    an[k] <- list(if (k %in% c("analyses", "analysis_data")) rows_of(an[[k]], y$analysis[[k]], "report") else
      y$analysis[[k]])
  }
  y$analysis <- if (length(an)) an
  cards <- .cards_over(d$content, xl$content, tn)$cards
  y$content <- .cards_over(cards, y$content, "report")$cards
  y$page <- .page_over(d$page %||% list(), y$page)
  if (!is.null(x$plot)) y$plot <- .tpl_plot_over(x$plot, output$plot)
  y <- y[!vapply(y, is.null, NA)]
  out <- .output_from_list(y)
  attr(out, "fold_codelists") <- x$codelists
  attr(out, "from") <- list(page = .page_from_over(attr(def, "from")$page, output$page, "report"))
  out
}

# A report's configuration as the fold gives it, for its program's split
# (the setup's objects, P3): `page`, the chain's settings and fixed lines
# (no report over them); `bands`, for header and footer, the definition
# that last changes its fixed lines (NA: none), the chain's order deciding;
# `name`, the header's
.report_fold_style <- function(output, study) {
  ts <- .tpl_spec_of(output)
  if (is.null(ts)) {
    stop(sprintf(".report_fold_style(): report %s names no template.", output$id), call. = FALSE)
  }
  if (grepl("/", ts$name, fixed = TRUE)) {
    def <- .tpl_def_folded(ts$name, study$dir)
  } else {
    series <- .report_fold_series(study)
    def <- .tpl_def_folded(paste0(series, "/standard_", output$kind %||% "table"),
                           .report_fold_dir(study, series))
  }
  chain <- attr(def, "chain")
  from <- attr(def, "from")$page
  pg <- .drop_unset(.page_style_norm(def$page %||% list()))
  cfg <- if (is.list(pg) && length(pg)) .report_fold_page_split(pg)$cfg else list()
  bands <- vapply(c(header = "header", footer = "footer"), function(b) {
    hit <- from[grepl(paste0("^", b, "[.](first|last)([.]|$)"), names(from))]
    if (!length(hit)) return(NA_character_)
    hit[[which.max(match(hit, chain))]]
  }, "")
  list(name = bands[["header"]], set = list(page = cfg), bands = bands)
}

# The definitions of the study's one series (.report_fold_series()) whose own
# page writes a header's or footer's fixed lines (`first:` / `last:`): the
# setup's objects are theirs (P3: header_standard for every report whose
# fixed lines `standard` writes last)
.fold_setup_names <- function(study) {
  series <- .report_fold_series(study)
  sdir <- .report_fold_dir(study, series)
  dir <- if (!is.null(sdir)) file.path(.study_series_root(sdir), series, "templates") else
    file.path(tfl_series_dir(series), "templates")
  files <- list.files(dir, "[.]yml$", full.names = TRUE)
  keep <- vapply(files, function(f) {
    y <- tryCatch(.tpl_def_read(f, .series_handlers()), error = function(e) NULL)
    pg <- if (is.list(y)) y[["page"]]
    is.list(pg) && any(vapply(c("header", "footer"), function(b) {
      v <- pg[[b]]
      is.list(v) && any(names(v) %in% .page_blocks)
    }, NA))
  }, NA)
  sort(sub("[.]yml$", "", basename(files[keep])))
}

# .page_split() as the fold gives it: the configuration and its band
# objects from .report_fold_style(), each band's object named after the
# definition that last changes its fixed lines (P3), when the setup writes
# one for it (.fold_setup_names())
.report_fold_split <- function(output, study) {
  if (isTRUE(attr(output, "resolved")) || is.null(study)) {
    .ard_stop(paste0("tfl_report_code(setup = TRUE): give the report as read ",
                     "(tfl_read_output(), not resolved) and its `study`."))
  }
  cfg <- .report_fold_style(output, study)
  cfg_pg <- .page_config_flat(cfg$set)
  study_pg <- .page_config_flat(list(page = .study_default_page(study)))
  own <- output$page %||% list()
  said <- function(key, sub = NULL) {
    v <- own[[key]]
    if (!is.null(sub)) v <- if (.is_map(v)) v[[sub]] else NULL
    !is.null(v) && length(v) > 0L
  }
  font_of <- function(p) .page_args(p$rtf_document)$font_table
  lang_of <- function(p) .page_args(p$rtf_document)$font_lang
  size_of <- function(p) .page_style(p)$font_size_half_points
  same <- function(get) identical(get(cfg_pg), get(study_pg))
  page_study <- c(
    if (length(font_of(study_pg)) && same(font_of) && !said("rtf_document", "font_table")) "font",
    if (length(lang_of(study_pg)) && same(lang_of) && !said("rtf_document", "font_lang")) "font_lang",
    if (!is.null(size_of(study_pg)) && same(size_of) && !said("rtf_style", "font_size_half_points") &&
        !said("rtf_default_format", "font_size_half_points")) "font_size_half_points")
  tokens_study <- setdiff(names(.study_tokens(study)), names(.page_args(output$tokens)))
  bands <- c(header = "header", footer = "footer")
  made <- .fold_setup_names(study)
  obj <- list()
  for (b in bands) {
    nm <- cfg$bands[[b]]
    if (!is.na(nm) && nm %in% made) obj[[b]] <- .setup_band_object(b, nm)
  }
  list(page_study = page_study, tokens_study = tokens_study, cfg_flat = cfg_pg,
       band_obj = obj, band_style_cfg = lapply(bands, function(b) .band_style(cfg_pg, b)))
}
