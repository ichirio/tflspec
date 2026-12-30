# ============================================================================
#  The ARD functions an analysis may call, and their arguments
# ----------------------------------------------------------------------------
#  Two layers, as for the figure calls (inst/fig/calls.csv):
#
#    - generic: any ard_*() of cards / cardx that is installed can be named
#      (`method = cards::ard_summary`), and its arguments are read from its
#      own formals() -- so a function or argument a new version adds is
#      usable before anyone describes it;
#    - catalog: inst/ard/functions.csv says what a person reads to choose
#      one (a category, a heading, a sentence, its shape) and
#      inst/ard/args.csv how each argument is filled in (its kind, a hint,
#      choices).  A company adds rows of its own -- its own functions, its
#      own hints -- with options(tflspec.ard_functions =,
#      tflspec.ard_args =); a row for the same call (and argument) wins.
#
#  The catalog describes; it does not decide what may be called.  The
#  tests compare it with the installed cards / cardx, so a version that
#  adds or renames a function is noticed.
# ============================================================================

# The built-in files, each read once in a session (tflspec#1075); a
# company's rows (the options below) are read each time, so a change to the
# option shows at once.
.ard_catalog_store <- new.env(parent = emptyenv())

.ard_catalog_csv <- function(file) {
  hit <- .ard_catalog_store[[file]]
  if (!is.null(hit)) return(if (identical(hit, FALSE)) NULL else hit)
  d <- .ard_catalog_csv_read(file)
  assign(file, if (is.null(d)) FALSE else d, envir = .ard_catalog_store)
  d
}

.ard_catalog_csv_read <- function(file) {
  f <- system.file("ard", file, package = "tflspec")
  if (!nzchar(f)) return(NULL)
  d <- .csv_read(f, colClasses = "character", na.strings = "")
  d[] <- lapply(d, function(v) ifelse(is.na(v), "", v))
  d
}

# the built-in rows, with a company's on top (same key: theirs)
.ard_catalog_rows <- function(file, option, key) {
  d <- .ard_catalog_csv(file)
  own <- getOption(option)
  if (is.null(own)) return(d)
  own <- as.data.frame(own, stringsAsFactors = FALSE)
  for (cn in setdiff(names(d), names(own))) own[[cn]] <- ""
  own[] <- lapply(own, function(v) ifelse(is.na(v), "", as.character(v)))
  k_own <- do.call(paste, c(own[key], sep = "\r"))
  k_d <- do.call(paste, c(d[key], sep = "\r"))
  rbind(d[!k_d %in% k_own, , drop = FALSE], own[names(d)])
}

# The study helper of that name, NULL when there is none
.study_helper <- function(call) {
  f <- if (is.character(call) && length(call) == 1L && !is.na(call) && startsWith(call, "ard_")) .helpers_env()[[call]]
  if (is.function(f)) f
}

# `pkg::fun` -> the function, or NULL when it cannot be found
.ard_fun <- function(call) {
  if (!grepl("::", call, fixed = TRUE)) {
    # (a study helper as a method, ard_adjusted_means(): the helpers' own)
    return(tryCatch(get(call, mode = "function"), error = function(e) .study_helper(call)))
  }
  pkg <- sub("::.*$", "", call)
  fn <- sub("^.*::", "", call)
  if (!requireNamespace(pkg, quietly = TRUE)) return(NULL)
  ns <- asNamespace(pkg)
  if (!fn %in% getNamespaceExports(pkg)) return(NULL)
  get(fn, envir = ns)
}

# The arguments a call takes on a data frame: the data.frame method of a
# generic (ard_summary(data, ...) dispatches), else the function itself.
# `data_first` is whether the first argument is the data: a data.frame
# method's first argument is (ard_survival_survfit(x = <data>)), and so is
# one named data / .data.
.ard_formals <- function(call) {
  f <- .ard_fun(call)
  if (is.null(f)) return(NULL)
  ns <- environment(f)
  fn <- sub("^.*::", "", call)
  m <- tryCatch(utils::getS3method(fn, "data.frame", envir = ns),
                error = function(e) NULL)
  fm <- if (!is.null(m)) formals(m) else formals(f)
  first <- names(fm)[1L]
  structure(fm, data_first = !is.null(m) ||
              isTRUE(first %in% c("data", ".data")))
}

# cardx re-exports cards' summaries (for its survey.design methods): one
# name, the cards one
.ard_installed <- function() {
  out <- character()
  for (pkg in c("cards", "cardx")) {
    if (!requireNamespace(pkg, quietly = TRUE)) next
    e <- getNamespaceExports(pkg)
    e <- sort(e[startsWith(e, "ard_")])
    if (pkg == "cardx" && "cards" %in% sub("::.*$", "", out)) {
      e <- setdiff(e, sub("^cards::", "", out))
    }
    out <- c(out, paste0(pkg, "::", e))
  }
  out
}

#' The ARD functions an analysis may call
#'
#' Every `ard_*()` of cards and cardx that is installed, and tflspec's study
#' helper `ard_adjusted_means` (see [tfl_helpers_code()]), with what a person
#' reads to choose one: its `category` (the group it is listed under), a
#' `label` (the heading) and a one-line `description`, and its `shape` --
#' how it takes its input:
#'
#' * `variables`: columns (`by`, `variables`, `strata`) of the data;
#' * `formula`: a model formula (`AVAL ~ TRT01P`) and the data;
#' * `model`: a fitted model, written in `args` (`x = lm(..., data = data)`);
#' * `columns`: named columns of its own (`time`, `count`; `postbaseline`);
#' * `wrapper`: runs other analyses (`ard_stack()`, `ard_strata()`,
#'   `ard_pairwise()`);
#' * `data`: the data alone.
#'
#' An analysis row names one of them as its `method` (`cards::ard_summary`),
#' as it names any function; this list is the catalog that describes them.
#' A function the catalog does not describe (one a newer cards adds) is
#' listed too, with `in_catalog = FALSE`, its help page's title as its
#' label, category `"Other"` and a blank `description` and `shape`.  `replaced_by` names the new name of an old one.  `offered` is
#' `FALSE` for what a new analysis is not to choose: the old names and the
#' functions not offered by design (below); a screen lists them only for
#' an analysis that already names one.
#'
#' The versions it is written for: cards >= 0.8.0 and cardx >= 0.3.4.
#'
#' @section Not offered, by design:
#' Listed, but not for an analysis row:
#' * the **old names** (`ard_continuous()`, `ard_categorical()`,
#'   `ard_dichotomous()`, `ard_complex()`, `ard_categorical_max()`,
#'   `ard_emmeans_mean_difference()`): the function in `replaced_by` gives
#'   the same result;
#' * the **survey design** functions (`ard_survey_svychisq()`,
#'   `ard_survey_svyranktest()`, `ard_survey_svyttest()`, and the
#'   survey.design methods of the summaries): their input is a survey design
#'   object, not the data frame an analysis row reads;
#' * **`ard_formals()`**: it records a function's argument values, a
#'   building block for writing an ARD function, not an analysis;
#' * **`ard_adjusted_means`**: tflspec's study helper; an analysis row names
#'   the keyword `adjusted_means` instead ([tfl_ard_methods()]).
#'
#' A company adds its own rows -- its own ARD functions, other headings --
#' with `options(tflspec.ard_functions = <data frame>)` (the same columns;
#' a row with the same `call` replaces the built-in one).
#'
#' @param installed `TRUE` (default) only the functions that can be called
#'   here (their package installed); `FALSE` also the catalog's rows that
#'   cannot.
#' @return A data frame: `call`, `category`, `label`, `description`,
#'   `shape`, `replaced_by`, `offered`, `program_call` (the function a
#'   report program calls instead, e.g. the study helper
#'   `ard_hierarchical_or_none` for `cards::ard_stack_hierarchical`;
#'   `ard_or_none`: the function through that helper; blank: the function
#'   itself), `installed`, `in_catalog`.
#' @seealso [tfl_ard_args()] for one function's arguments;
#'   [tfl_ard_methods()] for the keywords an analysis may name.
#' @examples
#' f <- tfl_ard_functions()
#' f[f$category == "Summaries", c("call", "label")]
#' @export
tfl_ard_functions <- function(installed = TRUE) {
  d <- .ard_catalog_rows("functions.csv", "tflspec.ard_functions", "call")
  # not offered for a new analysis: an old name, or one decided against
  # (blank in a company's rows: offered)
  d$offered <- !toupper(d$offered) %in% "FALSE" & !nzchar(d$replaced_by)
  d$in_catalog <- TRUE
  extra <- setdiff(.ard_installed(), d$call)
  if (length(extra)) {
    d <- rbind(d, data.frame(
      call = extra, category = "Other", label = vapply(extra, .ard_help_title, ""),
      description = "", shape = "", replaced_by = "", offered = TRUE, program_call = "",
      in_catalog = FALSE, stringsAsFactors = FALSE))
  }
  d$installed <- vapply(d$call, function(cl) !is.null(.ard_fun(cl)), NA)
  if (isTRUE(installed)) d <- d[d$installed, , drop = FALSE]
  rownames(d) <- NULL
  d[c("call", "category", "label", "description", "shape", "replaced_by",
      "offered", "program_call", "installed", "in_catalog")]
}

# the title of a function's help page (a function the catalog does not
# describe), or its name
.ard_help_title <- function(call) {
  pkg <- sub("::.*$", "", call)
  fn <- sub("^.*::", "", call)
  t <- tryCatch({
    db <- tools::Rd_db(pkg)
    hit <- Filter(function(rd) {
      tags <- vapply(rd, function(x) attr(x, "Rd_tag"), "")
      fn %in% unlist(lapply(rd[tags == "\\alias"], as.character))
    }, db)
    if (!length(hit)) NA_character_ else {
      rd <- hit[[1L]]
      tags <- vapply(rd, function(x) attr(x, "Rd_tag"), "")
      trimws(paste(unlist(rd[tags == "\\title"]), collapse = " "))
    }
  }, error = function(e) NA_character_)
  if (is.na(t) || !nzchar(t)) fn else t
}

#' The arguments of one ARD function, and how each is filled in
#'
#' Read from the function's own `formals()` (its data frame method), so it
#' is always the installed version's: every argument, its default (as R
#' text; `NA` when it has none and must be given) and, from the catalog
#' (`inst/ard/args.csv`, a company's rows on top), its `kind` and a `hint`.
#'
#' `kind` says what fills it: `data` (the analysis data), `columns` /
#' `column` (columns of the data), `levels` (levels of a column),
#' `denominator`, `statistics`, `number`, `logical`, `choice`, `text`,
#' `formula`, or `code` (R written as is).  An argument the catalog does not
#' describe gets one from its default: `TRUE` / `FALSE` -> `logical`, a
#' number -> `number`, one string -> `text`, a character vector (`c(...)`)
#' -> `choice`, else (no default too) `code`.
#' `choices` are the catalog's, or the values of a character vector default
#' (`method = c("waldcc", "wald", ...)`).
#'
#' `column` says where an analysis row writes it: the `by`, `variables`,
#' `strata`, `denominator` or `statistics` column, or `args` (a parent row's
#' `ard_stack(.by =)`, `ard_strata(.by =, .strata =)` and
#' `ard_pairwise(variable =)` are its `by`, `strata` and `variables`).  The data is
#' the row's own (`data`).
#'
#' A `code` argument whose function takes one shape of R has its value
#' checked by that shape: a list or formula of cards' selectors (`fmt_fun`,
#' `stat_label`), a list (`method.args`), a function (`tidy_fun`), an
#' expression of the ARD's columns (a `post` step's `filter`, `expr`,
#' `rows`), the stratified Wilson `weights` (numbers between 0 and 1 that
#' add up to 1), the levels `ard_pairwise(include =)` compares (a vector),
#' the format of one statistic (`add_calculated_row(fmt_fun =)`,
#' `update_ard_fmt_fun(fmt_fun =)`: a whole number of decimals, `"xx.x"` /
#' `"xx.x%"`, or a function), the value `replace_null_statistic(value =)`
#' gives (one value) and tidy_plus_plus()'s
#' `tidy_post_fun` (a function), `group_by` (columns of the tidied table,
#' `auto_group_by()` or NULL) and `group_labels` (labels by name).
#'
#' A company adds its own rows with `options(tflspec.ard_args = <data
#' frame>)`: `call` (or `*` for every function), `arg`, `kind`, `hint`,
#' `choices`, `tier`; a row for the same call and argument wins, and a row for the
#' function wins over a `*` row (but a company's `*` row wins over a built-in
#' row for the function).
#'
#' The arguments a function passes on through `...` to the function that
#' does the work follow its own, with `passed_to` naming that function:
#' `ard_regression(exponentiate = TRUE)` (hazard or odds ratios, to
#' `broom.helpers::tidy_plus_plus()`; so are `add_pairwise_contrasts = TRUE`
#' with `contrasts_adjust = "none"`, each pair of arms compared by emmeans,
#' `no_reference_row`, `add_estimate_to_reference_rows`, `emmeans_args`,
#' `term_labels`, `categorical_terms_pattern = "{level} vs
#' {reference_level}"`, `quiet`, `strict`,
#' `relabel_poly`, `disambiguate_terms` / `disambiguate_sep`, `group_by` /
#' `group_labels`, `tidy_post_fun`, `model_matrix_attr` and
#' `instrumental_suffix`), `ard_car_anova(type = "III")` (to
#' `car::Anova()`), `ard_stats_t_test(var.equal = TRUE)`,
#' `ard_stats_chisq_test(correct = FALSE)`,
#' `ard_stats_mantelhaen_test(exact = TRUE)` ... (to `stats`' tests),
#' `ard_continuous_ci(exact = FALSE)` (the median's CI, to
#' `stats::wilcox.test()`), `ard_smd_smd(gref = 2L)` (to `smd::smd()`),
#' `ard_effectsize_cohens_d(pooled_sd = FALSE)` (to `effectsize`),
#' `ard_survival_survdiff(timefix = FALSE)` (to `survival::survdiff()`).  They
#' are written in `args` like the function's own, and their values are
#' checked by their kind.  A name neither the function nor the one it
#' reaches has gives a warning when the spec is read (`exponentaite = TRUE` would
#' be ignored by broom's `tidy()` method of the model: log hazard ratios).  The catalog is `inst/ard/passed_args.csv`
#' (`call`, `arg`, `passed_to`, `default`, `kind`, `hint`, `choices`); a
#' company adds rows with `options(tflspec.ard_passed_args = <data frame>)`.
#'
#' The arguments of a model cardx fits itself, written in `method.args =
#' list(...)` (`list(conf.type = "log-log")` of a Kaplan-Meier estimate,
#' `list(ties = "breslow")` of a Cox model), are the model function's:
#' [tfl_ard_model_args()] lists them.
#'
#' @param call The function, as an analysis names it: `"cards::ard_summary"`.
#'   A function that cannot be found is an error.
#' @return A data frame, one row per argument (`...` and `fmt_fn` left out, the
#'   arguments it passes on through `...` after its own): `arg`, `default`,
#'   `required`, `kind`, `hint`, `choices`, `column`, `passed_to` (`""` for
#'   the function's own argument), `input` (the GUI type, from `kind`:
#'   `pick` for the data, columns, a denominator, statistics, a choice,
#'   levels or a flag, `text` for a number
#'   or a text, `r` for code and a formula) and `tier` (the display
#'   attribute: `required` for an argument with no default, else the
#'   catalog's `tier` column -- `key` shown, `usual` or `other` folded;
#'   `usual` when it gives none).
#' @examples
#' tfl_ard_args("cardx::ard_categorical_ci")
#' @export
tfl_ard_args <- function(call) {
  if (!is.character(call) || length(call) != 1L || is.na(call)) {
    .ard_stop("tfl_ard_args(): `call` is one function, e.g. \"cards::ard_summary\".")
  }
  fm <- .ard_formals(call)
  if (is.null(fm)) {
    .ard_stop(sprintf(paste0(
      "tfl_ard_args(): %s cannot be found -- is its package installed?\n",
      "  The ARD functions here: tfl_ard_functions()."), call))
  }
  data_first <- isTRUE(attr(fm, "data_first"))
  first <- names(fm)[1L]
  fm <- fm[setdiff(names(fm), c("...", "fmt_fn"))]
  cat_rows <- .ard_catalog_rows("args.csv", "tflspec.ard_args", c("call", "arg"))
  # a company's rows first, its `*` rows too: before the built-in rows of
  # the function itself
  co <- getOption("tflspec.ard_args")
  co <- if (!is.null(co)) as.data.frame(co, stringsAsFactors = FALSE)
  from_co <- function(cl, a, field) {
    if (is.null(co) || !field %in% names(co)) return(character())
    v <- co[[field]][co$call == cl & co$arg == a]
    as.character(v[!is.na(v)])
  }
  pick <- function(a, field) {
    own <- cat_rows[cat_rows$call == call & cat_rows$arg == a, field]
    any <- cat_rows[cat_rows$call == "*" & cat_rows$arg == a, field]
    v <- c(from_co(call, a, field), from_co("*", a, field), own, any)
    v <- v[nzchar(v)]
    if (length(v)) v[1L] else ""
  }
  # an argument with no default is the empty symbol, which may not be
  # touched as a value
  no_default <- vapply(fm, is.name, NA) & as.character(fm) == ""
  rows <- lapply(names(fm), function(a) {
    required <- no_default[[a]]
    d <- if (required) NULL else fm[[a]]
    dtext <- if (required) NA_character_ else
      paste(deparse(d, width.cutoff = 500L), collapse = " ")
    kind <- if (data_first && identical(a, first)) "data" else pick(a, "kind")
    if (!nzchar(kind)) kind <- .ard_arg_kind(d, required)
    ch <- pick(a, "choices")
    if (!nzchar(ch) && is.call(d) && identical(d[[1L]], as.name("c")) &&
        all(vapply(as.list(d)[-1L], is.character, NA))) {
      ch <- paste(unlist(as.list(d)[-1L]), collapse = " | ")
    }
    tier <- pick(a, "tier")
    tier <- if (required) "required" else if (tier %in% c("key", "usual", "other")) tier else "usual"
    data.frame(arg = a, default = dtext, required = required, kind = kind,
               hint = pick(a, "hint"), choices = ch,
               column = .ard_arg_column(a, kind, call), passed_to = "", tier = tier,
               stringsAsFactors = FALSE)
  })
  out <- do.call(rbind, c(rows, list(.ard_passed_args(call, names(fm)))))
  rownames(out) <- NULL
  out$input <- .ard_kind_input(out$kind)
  out[, c(setdiff(names(out), c("input", "tier")), "input", "tier"), drop = FALSE]
}

# An ARD argument's GUI type (the arg defs' `input`) from its kind: a
# column, a choice, a flag picked; a number or a text typed; code R
.ard_kind_input <- function(kind) {
  pick <- c("data", "column", "columns", "denominator", "statistics", "choice", "levels", "logical")
  ifelse(kind %in% pick, "pick", ifelse(kind %in% c("number", "text"), "text", "r"))
}

# The arguments a function passes on through `...` to the function that
# does the work (inst/ard/passed_args.csv: ard_regression(exponentiate =)
# to broom.helpers::tidy_plus_plus(), ard_car_anova(type =) to
# car::Anova(), ard_stats_t_test(var.equal =) to stats::t.test()), as
# tfl_ard_args() rows: written in `args` like the function's own.  Only
# for a function that has `...`; a name it has itself is its own.
.ard_passed_args <- function(call, own) {
  fm <- .ard_formals(call)
  if (is.null(fm) || !"..." %in% names(fm)) return(NULL)
  d <- .ard_catalog_rows("passed_args.csv", "tflspec.ard_passed_args",
                         c("call", "arg"))
  d <- d[d$call == call & !d$arg %in% own, , drop = FALSE]
  if (!nrow(d)) return(NULL)
  data.frame(arg = d$arg,
             default = ifelse(nzchar(d$default), d$default, NA_character_),
             required = FALSE, kind = ifelse(nzchar(d$kind), d$kind, "code"),
             hint = d$hint, choices = d$choices, column = "args",
             passed_to = d$passed_to, tier = "usual", stringsAsFactors = FALSE)
}

# what fills an argument the catalog does not describe, from its default
.ard_arg_kind <- function(d, required) {
  if (required) return("code")
  if (is.logical(d) && length(d) == 1L && !is.na(d)) return("logical")
  if (is.numeric(d)) return("number")
  if (is.character(d) && length(d) == 1L) return("text")
  if (is.call(d) && identical(d[[1L]], as.name("c")) &&
      all(vapply(as.list(d)[-1L], is.character, NA))) return("choice")
  "code"
}

# the analysis row's column an argument is written in.  The functions that
# run other analyses (a parent row) take theirs under other names; the
# generated code writes them from the same columns (.ard_wrapper_lines()).
.ard_arg_column <- function(arg, kind, call = "") {
  m <- c(by = "by", variables = "variables", strata = "strata",
         denominator = "denominator", statistic = "statistics")
  wrap <- list(`cards::ard_stack` = c(.by = "by"),
               `cards::ard_strata` = c(.by = "by", .strata = "strata"),
               `cards::ard_pairwise` = c(variable = "variables"))
  w <- wrap[[sub("^(cards::)?", "cards::", call)]]
  if (!is.null(w) && arg %in% names(w)) return(w[[arg]])
  if (arg %in% names(m)) return(m[[arg]])
  if (identical(kind, "data")) "data" else "args"
}

# Whether an analysis row's method analyses the row's `variables`, from the
# function catalog (functions.csv's `shape`, args.csv's arguments), so the
# AI kit's check, the methods' notes and the code the row writes agree:
#   "required"  its function takes the data's columns as `variables`
#               (shape `variables`; an argument the `variables` column
#               fills, as a Kaplan-Meier fit's arms or the one column
#               ard_pairwise() compares), or the catalog does not describe
#               it (a study's own function, the subject count);
#   "none"      what it analyses is in `args`: a formula
#               (cardx::ard_stats_oneway_test(formula = )), a model
#               (cardx::ard_car_anova(x = )), columns of its own
#               (cardx::ard_incidence_rate(time = )) or the data alone
#               (cards::ard_total_n()) -- the call is written without
#               `variables`, and its note says "variables blank";
#   NA          a `custom` row's code, a row that runs the analyses under
#               it (ard_stack(), ard_strata()), or a count of subjects
#               (form "subjects": with none its column is the analysis's
#               id): not judged here.
.method_variables <- function(m, keys = tfl_ard_methods()) {
  if (!is.character(m) || length(m) != 1L || is.na(m) || !nzchar(m)) return(NA_character_)
  k <- .method_key(m, keys)
  call <- if (is.na(k)) m else keys$call[k]
  if (.method_form(keys, k, call) %in% c("code", "subjects")) return(NA_character_)
  fns <- .ard_catalog_rows("functions.csv", "tflspec.ard_functions", "call")
  shape <- fns$shape[match(call, fns$call)]
  args <- .ard_catalog_rows("args.csv", "tflspec.ard_args", c("call", "arg"))
  own <- args$arg[args$call == call]
  fills <- vapply(own, .ard_arg_column, "", kind = "", call = call)
  if ("variables" %in% fills) return("required")
  if (identical(shape, "wrapper")) return(NA_character_)
  if (shape %in% c("formula", "model", "columns", "data")) return("none")
  "required"
}
