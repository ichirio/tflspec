# tfl_check_spec(adam = ): a test of independent groups the user names (`method: ttest`) on
# data where a subject stands in more than one of the groups, as in a crossover study
# (SR1523): a warning that names the paired method.  The program is not stopped.  Only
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
    kruskal = model, oneway = model, aov = model, mood = model, smd = model, poisson = model, logrank = cox, km_diff = cox)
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
    if (is.na(g)) next
    df <- .lsmeans_data(x, .adata_of(.adata_sheet(x), r$output_id), r, c(g, subj), get_df %||% .ne_na_reader(study, adam))
    twice <- if (!is.null(df)) .helpers_env()$subjects_twice(df, g)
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

# The variable of the groups a test compares: its `by`, else the first one on the right of
# the formula in its `args`; NA when neither says it
.apart_group <- function(r) {
  by <- .split_bar(r$by)
  if (length(by) == 1L) return(by)
  if (length(by) || is.na(r$args %||% NA)) return(NA_character_)
  f <- tryCatch(.args_list(r$args)[["formula"]], error = function(e) NULL)
  if (!is.call(f) || !identical(f[[1L]], as.name("~")) || length(f) != 3L) return(NA_character_)
  all.vars(f[[3L]])[1L]
}
