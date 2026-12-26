# tfl_check_spec(adam = ): a test of independent groups the user names (`method: ttest`) on
# data where a subject stands in more than one of the groups, as in a crossover study
# (SR1523), or a linear model there without the subject (`method: regression` with lm): a
# warning that names the way that has the pairs.  The program is not stopped.  Only
# where the data are known here: not of an item of condition rows, nor of a data row made by
# `code` or `then`.

# Each such method and the way that has the pairs (%s: the subject variable)
.apart_methods <- local({
  paired <- function(m) sprintf("The paired method is %s (args: id = %%s).", m)
  model <- "A model with the subject has the pairs: method: regression, with %s in its formula."
  cox <- "A Cox model by subject has the pairs: method: regression, with strata(%s) in its formula."
  c(ttest = paired("paired_ttest"), wilcox = paired("paired_wilcox"), cohens_d = paired("paired_cohens_d"),
    hedges_g = paired("paired_hedges_g"), chisq = paired("mcnemar_long"), fisher = paired("mcnemar_long"),
    prop_diff = paired("mcnemar_long"), cmh = "With the subject as its strata (strata: %s) it has the pairs.",
    kruskal = model, oneway = model, aov = model, mood = model, smd = model, poisson = model, logrank = cox, km_diff = cox, regression = model, regression_basic = model)
})

.check_apart_rows <- function(study, adam, ids, get_df = NULL) {
  if (is.null(adam) || isFALSE(adam) || is.null(study$dir)) return(.check_rows())
  x <- tryCatch(suppressMessages(suppressWarnings(.check_ard_spec(study))), error = function(e) NULL)
  if (is.null(x)) return(.check_rows())
  a <- .normalize_ard_sheet(x$analyses %||% data.frame(), "analyses")
  rows <- list(.check_rows())
  subj <- .subject_key(x)
  for (i in which(a$output_id %in% ids & a$method %in% names(.apart_methods))) {
    r <- a[i, ]
    # (the subject named in the analysis: a stratum, a cluster, a term of the model)
    if (!is.null(.item_conditions(r)) || subj %in% unlist(lapply(c(r$args, r$strata %||% NA), .words_of))) next
    g <- .apart_group(r)
    if (!length(g)) next
    df <- .lsmeans_data(x, .adata_of(.adata_sheet(x), r$output_id), r, c(g, subj), get_df %||% .ne_na_reader(study, adam))
    # (the group: the first of them that is no number, CHG ~ BASE + TRTA)
    g <- Find(function(v) v %in% names(df) && !is.numeric(df[[v]]), g)
    twice <- if (!is.null(g)) .helpers_env()$subjects_twice(df, g)
    if (!length(twice)) next
    rows[[length(rows) + 1L]] <- .check_rows(
      output_id = r$output_id, part = "ard", item = paste("analysis", r$analysis_id), level = "warning",
      message = sprintf(paste0(
        "%s: method %s takes the groups of %s as different subjects, and %d subject%s in more than one of them (the first: ",
        "%s), as in a crossover study: its p-value or interval would be wrong.  %s"),
        r$analysis_id, r$method, g, length(twice), if (length(twice) == 1L) " stands" else "s stand", twice[1L],
        sprintf(.apart_methods[[r$method]], subj)))
  }
  do.call(rbind, rows)
}

# The names in a text of R (or of columns)
.words_of <- function(x) if (is.na(x)) character() else regmatches(x, gregexpr("[A-Za-z.][A-Za-z0-9._]*", x))[[1L]]

# The variables one of which has the groups an analysis compares: its `by`, else those on the
# right of the formula in its `args`; none when neither says it, nor for a model that is not lm
.apart_group <- function(r) {
  by <- .split_bar(r$by)
  given <- if (!is.na(r$args %||% NA)) tryCatch(.args_list(r$args), error = function(e) NULL)
  model <- startsWith(r$method, "regression")
  if (model && !grepl("(^|\\W)lm\\W*$", paste(deparse(given[["method"]]), collapse = ""))) return(character())
  if (length(by) && !model) return(if (length(by) == 1L) by else character())
  f <- given[["formula"]]
  if (!is.call(f) || !identical(f[[1L]], as.name("~")) || length(f) != 3L) return(character())
  all.vars(f[[3L]])
}
