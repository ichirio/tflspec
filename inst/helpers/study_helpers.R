# The functions a study's generated programs call: the code lists on a
# data, a time to event in one unit, the ids in front of an analysis's
# ARD, the formats after a call, the statistics asked for, one report's
# ARD into its own file and back out of it, the study ARD collected from
# those files, a table's BIGN (the headings' N) apart from its rows, and a
# figure's reading of an ARD (one statistic,
# statistics as a data frame, the fingerprint of what was built).
# Base R, cards, dplyr and rtfreporter's round_num(): the programs run
# without tflspec.

# A code list's codes, in its order: its names when it has names (code ->
# label), else its values (a list of the values themselves).  What the data
# and the ARD hold; the labels reach a table only through plan_labels().
# (No helper is named cl_*: that is the code lists' own names, cl_<var>.)
#   codelist_codes(c(F = "Female", M = "Male"))  # c("F", "M")
codelist_codes <- function(cl) if (is.null(names(cl))) unname(cl) else names(cl)

# The code lists on a data: each listed column a factor whose levels are
# the CODES, in its list's order (a list with names: the names, the codes
# the data holds; a list without: the values themselves).  No labels are
# applied: the ARD holds what the ADaM data holds, and a code list's text
# reaches a table through the table plan (plan_labels()).  A level with no
# record stays, counted 0.  A list may be narrowed to the levels the data's
# filter leaves (cl_paramcd[c("ALT", "AST")]): set_levels() is the step
# after that filter.  A value its list does not have stops the program and
# says which (a missing value does not: it stays missing).  A blank text
# value (an XPT holds a missing text as a blank, whitespace only too) is a
# missing value: it becomes NA, is not reported, and is not a level, as in
# order_levels().
#   set_levels(adsl, SEX = c(F = "Female", M = "Male"), TRT01A = cl_trt01a)
set_levels <- function(data, ...) {
  lists <- list(...)
  for (v in intersect(names(lists), names(data))) {
    values <- codelist_codes(lists[[v]])
    x <- as.character(data[[v]])
    x[!is.na(x) & !nzchar(trimws(x))] <- NA
    unknown <- setdiff(unique(x[!is.na(x)]), values)
    if (length(unknown)) {
      stop(sprintf("%s has values its code list does not: %s.  Add them to the list.",
                   v, paste0("\"", unknown, "\"", collapse = ", ")), call. = FALSE)
    }
    data[[v]] <- structure(factor(x, levels = values), codelist = TRUE)
  }
  data
}

# The study's code lists on a data, where the report itself did not define
# the variable: each listed text column a factor whose levels are the CODES,
# the listed ones first in the list's order.  A value the data have and the
# list lacks does not stop the program: it comes after the listed ones, in
# the column's own factor order when it is a factor (order_levels() has put
# an arm in its numeric pair's order), else alphabetically.  A blank is a
# missing value.  A numeric column is left alone, and so is a column that
# has none of the list's codes (a list of another dataset's variable of the
# same name).  set_levels() is the stricter step, for the lists a report names.
#   set_study_levels(adsl, TRT01A = cl_trt01a)
set_study_levels <- function(data, ...) {
  lists <- list(...)
  for (v in intersect(names(lists), names(data))) {
    if (is.numeric(data[[v]])) next
    values <- codelist_codes(lists[[v]])
    x <- as.character(data[[v]])
    x[!is.na(x) & !nzchar(trimws(x))] <- NA
    have <- unique(x[!is.na(x)])
    if (!length(intersect(have, values))) next
    extra <- setdiff(have, values)
    if (length(extra)) {
      extra <- if (is.factor(data[[v]])) {
        c(intersect(levels(data[[v]]), extra), sort(setdiff(extra, levels(data[[v]]))))
      } else sort(extra, method = "radix")
    }
    data[[v]] <- structure(factor(x, levels = c(values, extra)), codelist = TRUE)
  }
  data
}

# After a data row's last step, for the study's list of an item or a visit
# (set_study_levels()): a listed value no record has is no level, so no row
# and no page (a by-visit table: a parameter the report's data do not have).
#   rec |> drop_study_levels("PARAMCD", "AVISIT")
drop_study_levels <- function(data, ...) {
  for (v in intersect(c(...), names(data))) {
    x <- data[[v]]
    if (!isTRUE(attr(x, "codelist"))) next
    data[[v]] <- structure(factor(x, levels = levels(x)[levels(x) %in% x]), codelist = TRUE)
  }
  data
}

# The study's code lists read by their exact name: `study$codelists$X` for a
# list the study has not got stops, naming X, the lists there are and where to
# write one, where a plain list gives NULL -- or, for RACE, the list RACEGR1
# (`$` matches the start of a name).  The setup puts a study's lists through
# it; the program's line stays `study$codelists$RACE`.
codelists_exact <- function(x) {
  registerS3method("$", "tfl_codelists", function(x, name) {
    if (!name %in% names(x)) {
      stop(sprintf(paste0("study$codelists$%s: the study has not got a code list %s (it has %s); write it in ",
                          "spec/defaults.yml `codelists:` or in its series'"),
                   name, name, if (length(names(x))) paste(names(x), collapse = ", ") else "none"),
           call. = FALSE)
    }
    .subset2(x, name)
  })
  if (!inherits(x, "tfl_codelists")) class(x) <- c("tfl_codelists", class(x))
  x
}

# The levels of a column that set_levels() put a code list on: all of the
# list's codes (the list narrowed to what the data's filter leaves, as
# set_levels() was given it), those no record has too, in the list's order.
# NULL for a column with no code list, so a plan says nothing about it and
# keeps the values the data has.  What a records table's columns read
# (plan_levels()): a column of a code list's value no record has is there
# all the same, empty.
#   plan_levels(PARAMCD = listed_levels(data$PARAMCD))
listed_levels <- function(x) if (isTRUE(attr(x, "codelist"))) levels(x)

# The codes of one code list of the study's ADaM metadata (study$adam_meta,
# the define's shape: its `codelists` table, a value a row, `codelist` the
# list's OID), in the list's order -- by `order`, then `rank`, then as the
# table has them -- for set_levels().  A list the metadata does not have
# stops the program.
#   set_levels(adsl, SEX = adam_codes("CL.SEX"))
adam_codes <- function(codelist, meta = study$adam_meta) {
  cl <- meta$codelists
  rows <- cl[!is.na(cl$codelist) & cl$codelist == codelist, , drop = FALSE]
  n <- nrow(rows)
  if (!n) stop(sprintf("The ADaM metadata has no code list %s.", codelist), call. = FALSE)
  col <- function(cn) if (cn %in% names(rows)) rows[[cn]] else rep(NA, n)
  as.character(rows$value[order(col("order"), col("rank"), seq_len(n))])
}

# A blank is missing: every character column's "" becomes NA, and so does a
# factor's (the "" level is dropped, the other levels and their order kept).
# Other types stay.  study$adam is the ADaM as read with this done, so a
# program tests a blank with is.na(), not == "" or nzchar().
#   blank_as_na(adsl)
# A missing value as a level of its own (a categorical variable's missing
# row): NA becomes `label`, the last level; the other levels and their
# order kept.  cards counts no NA, so the row needs a level.  Only where a
# value is missing in the table (over the whole table, not by group): `x` as
# it is when none is (SR1378).  `group`: the rows that are in a group
# (in_group()); a missing value of a subject no group counts is not the
# table's.  `only`: the rows the missing row is of (level_rows()): a
# variable that sits under one level of another is missing only for the
# subjects of that level; a missing value elsewhere stays missing, not counted.
#   missing_level(SEX, "Missing", in_group(TRT01A))
missing_level <- function(x, label = "Missing", group = NULL, only = NULL) {
  miss <- is.na(x)
  if (!is.null(only)) miss <- miss & only %in% TRUE
  if (!any(if (is.null(group)) miss else miss & group %in% TRUE)) return(x)
  lv <- if (is.factor(x)) levels(x) else sort(unique(as.character(x[!is.na(x)])))
  keep <- isTRUE(attr(x, "keep_levels"))
  x <- as.character(x)
  x[miss] <- label
  x <- factor(x, levels = unique(c(lv, label)))
  if (keep) attr(x, "keep_levels") <- TRUE
  x
}

# The records of a toxicity grade shift table (t_lab_shift_grade): one record a
# subject and parameter, the one with the highest grade in the direction asked
# for, and two columns, BTOXGR_GP and ATOXGR_GP, the grade at baseline and
# after it as the table groups it: "Not High" (or "Not Low": grade 0 and the
# other direction's grades), "1" to "4".  A
# record with no grade has none (its baseline is the table's Missing row).
# `param`, `keep`: the records used (the parameters; a condition on the data,
# as R).  Where the direction of a grade is read from:
#  * `grade` and `base_grade` other than ATOXGR and BTOXGR (ATOXGRH and
#    BTOXGRH, ATOXGRL and BTOXGRL): the grades as they are, 0 and above;
#  * ATOXGR and BTOXGR in a dataset with a negative grade anywhere (all its
#    records, before `keep` and `param`): the sign (negative low, above 0 high);
#  * ATOXGR and BTOXGR without one: ANRIND (BNRIND) HIGH or LOW.
# A grade that cannot be told (above 0 with ANRIND NORMAL or missing, in a
# dataset with no negative grade) and a grade that contradicts its ANRIND stop
# the table: the message gives how many records, the first subject and
# parameter, and what to write.
#   adlb |> lab_grade_shift("high", param = "ALT", keep = ONTRTFL == "Y")
lab_grade_shift <- function(data, direction, param = NULL, param_var = "PARAMCD", keep = NULL,
                            grade = "ATOXGR", base_grade = "BTOXGR", by = NULL) {
  if (!is.data.frame(data)) stop("lab_grade_shift(): `data` is a data frame.", call. = FALSE)
  if (length(direction) != 1L || !direction %in% c("high", "low")) {
    stop("lab_grade_shift(): `direction` is high or low.", call. = FALSE)
  }
  need <- c(grade, base_grade, param_var, "USUBJID", by)
  if (any(!need %in% names(data))) {
    stop(sprintf("lab_grade_shift(): the data have no column %s.", paste(setdiff(need, names(data)), collapse = ", ")), call. = FALSE)
  }
  num <- function(x) suppressWarnings(as.numeric(as.character(x)))
  as_given <- !(identical(grade, "ATOXGR") && identical(base_grade, "BTOXGR"))
  signed <- any(num(data[[grade]]) < 0 | num(data[[base_grade]]) < 0, na.rm = TRUE)
  use <- rep(TRUE, nrow(data))
  if (!is.null(param)) use <- use & data[[param_var]] %in% param
  ke <- substitute(keep)
  if (!is.null(ke)) use <- use & eval(ke, data, parent.frame()) %in% TRUE
  d <- data[use, , drop = FALSE]
  fix <- paste("Name the grade variables of the direction in `grade` and `base_grade`",
               "(ATOXGRH and BTOXGRH for high, ATOXGRL and BTOXGRL for low).")
  one <- function(g, flag, when) {
    g <- num(g)
    if (as_given) return(g)
    f <- if (is.null(flag)) rep("", length(g)) else toupper(trimws(as.character(flag)))
    f[is.na(f)] <- ""
    pos <- !is.na(g) & g > 0
    neg <- !is.na(g) & g < 0
    side <- rep(NA_character_, length(g))
    side[neg] <- "low"
    if (signed) {
      side[pos] <- "high"
      bad <- (pos & f == "LOW") | (neg & f == "HIGH")
      what <- "the grade and the range indicator contradict each other"
    } else {
      side[pos & f == "HIGH"] <- "high"
      side[pos & f == "LOW"] <- "low"
      bad <- pos & !f %in% c("HIGH", "LOW")
      what <- "the grade is above 0 and the range indicator is neither HIGH nor LOW, so the direction cannot be told"
    }
    if (any(bad)) {
      k <- which(bad)[1L]
      stop(sprintf("lab_grade_shift(): %d record%s with a %s grade: %s. The first: subject %s, parameter %s. %s",
                   sum(bad), if (sum(bad) == 1L) "" else "s", when, what,
                   d[["USUBJID"]][k], d[[param_var]][k], fix), call. = FALSE)
    }
    ifelse(is.na(g), NA_real_, ifelse(!is.na(side) & side == direction, abs(g), 0))
  }
  post <- one(d[[grade]], d[["ANRIND"]], "post-baseline")
  base <- one(d[[base_grade]], d[["BNRIND"]], "baseline")
  # (`by`: the groups of a subject under several treatments, a record in each)
  each <- unname(as.list(d[c("USUBJID", param_var, by)]))
  o <- do.call(order, c(each, list(-post, na.last = TRUE)))
  d <- d[o, , drop = FALSE]
  post <- post[o]
  base <- base[o]
  top <- !duplicated(d[c("USUBJID", param_var, by)])
  d <- d[top, , drop = FALSE]
  top_grade <- max(4, post[top], base[top], na.rm = TRUE)
  # (the text the table prints; `keep_levels`: the levels all stay in the
  # table, a grade nobody has is a row and a column of 0: drop_unused_levels())
  not <- if (direction == "high") "Not High" else "Not Low"
  lv <- c(not, as.character(seq_len(top_grade)))
  grp <- function(g) structure(factor(ifelse(is.na(g), NA_character_, ifelse(g == 0, not, as.character(g))), levels = lv),
                               keep_levels = TRUE)
  d[["BTOXGR_GP"]] <- grp(base[top])
  d[["ATOXGR_GP"]] <- grp(post[top])
  d
}

# One record a subject and test: the data as it is, or an error that says how
# many subjects have more than one, the first of them, and what to write
# (t_lab_shift counts a subject once, so it does not choose a record itself).
#   rec |> one_record_each("PARAMCD")
# adds-no-column: a step that keeps every column and adds none (the data check reads this)
one_record_each <- function(data, param_var = "PARAMCD", key = "USUBJID") {
  d <- data[c(key, param_var)]
  more <- duplicated(d) | duplicated(d, fromLast = TRUE)
  if (!any(more)) return(data)
  pairs <- unique(d[more, , drop = FALSE])
  who <- unique(as.character(pairs[[key]]))
  stop(sprintf(paste0("%d subject%s more than one record for a test. The first: subject %s, test %s. ",
                      "The table counts one record for each subject and test: narrow `where` to one, for example one visit ",
                      "(AVISIT == \"WORST POST-BASELINE\") or the flag of the records you want (ONTRTFL == \"Y\").  Where a subject ",
                      "has several treatments, keep the records of one period too (APERIOD == 1)."),
               length(who), if (length(who) == 1L) " has" else "s have",
               as.character(pairs[[key]][1L]), as.character(pairs[[param_var]][1L])), call. = FALSE)
}

# One record with a value for each row and column of a listing: the data as it is, or an
# error that says how many subjects have more, in which columns, and what to write (the
# listing shows an equal value once, its summary would count each record).  `row`: the
# variables of the row's text, `by`: the page's.  No subject is named.
#   rec |> one_value_each("AVAL", "PARAMCD", by = c("PARCAT1", "TRT01A"))
# adds-no-column: a step that keeps every column and adds none (the data check reads this)
one_value_each <- function(data, value, across, by = NULL, row = NULL, id = "USUBJID") {
  d <- as.data.frame(data)[c(value, intersect(unique(c(id, row, by, across)), names(data)))]
  d <- d[!is.na(d[[value]]), , drop = FALSE]
  more <- duplicated(d[-1L])
  if (!any(more)) return(data)
  who <- tapply(as.character(d[[id]])[more], as.character(d[[across]])[more], function(x) length(unique(x)))
  who <- sort(who, decreasing = TRUE)
  subjects <- function(n) paste(n, if (n == 1L) "subject" else "subjects")
  n <- length(unique(d[[id]][more]))
  stop(sprintf(paste0("%s %s more than one record with a value in one column of %s (%s%s).  The listing shows an equal value ",
                      "once and its summary would count each record: give a condition in `where` that picks one, for example ",
                      "ANL01FL == \"Y\"."),
               subjects(n), if (n == 1L) "has" else "have", across,
               paste0(names(who)[seq_len(min(3L, length(who)))], ": ", vapply(who[seq_len(min(3L, length(who)))], subjects, ""), collapse = ", "),
               if (length(who) > 3L) sprintf(", and %d more columns", length(who) - 3L) else ""), call. = FALSE)
}

# The reference range categories of a shift table: Low, Normal and High, in
# this order, also with nobody in them.  A column with the study's or the
# report's code list (set_levels()) has that list alone, its codes in its
# order (a value outside it stopped set_levels()); any other column has the
# three, then the other values it has (LOW LOW, ABNORMAL) in the alphabet's
# order, so that none is lost.
# The levels are kept whole (drop_unused_levels()); a missing value stays
# missing (the Missing row of the table).
#   rec |> range_levels(c("BNRIND", "ANRIND"))
# adds-no-column: a step that keeps every column and adds none (the data check reads this)
range_levels <- function(data, vars, levels = c("LOW", "NORMAL", "HIGH")) {
  for (v in intersect(vars, names(data))) {
    x <- data[[v]]
    chr <- as.character(x)
    chr[!is.na(chr) & !nzchar(trimws(chr))] <- NA
    lv <- if (is.factor(x) && isTRUE(attr(x, "codelist"))) {
      levels(x)
    } else {
      c(levels, setdiff(sort(unique(chr[!is.na(chr)])), levels))
    }
    data[[v]] <- structure(factor(chr, levels = lv), keep_levels = TRUE,
                           codelist = if (isTRUE(attr(x, "codelist"))) TRUE)
  }
  data
}

# The groups' headings with their number of subjects, "Drug X (N=80)", for a
# table that prints a group as a row heading (the column header's N is not
# there): each code of the variable `var` in the ARD's BIGN rows with its
# label and its N, as a plan_labels() entry.  The data and the ARD keep the
# codes; this is made at the end.  `labels`: the code list (a label named by
# its code), else the program's `cl_<var>`, else the codes; the order is the
# list's, then the codes it has not got, in the order of the ARD.  A code with
# no label is its own.
#   plan_labels(TRT01A = group_n_labels(ard, "TRT01A"))
group_n_labels <- function(ard, var, labels = NULL, id = "BIGN") {
  if (is.null(labels)) {
    labels <- get0(paste0("cl_", gsub("[^a-z0-9]+", "_", tolower(var))), envir = parent.frame())
  }
  # (a table's ARD has BIGN's rows set aside, bign_drop())
  kept <- attr(ard, "tfl_bign", exact = TRUE)
  if (!any(as.character(ard$analysis_id) %in% id) && is.data.frame(kept)) ard <- kept
  b <- ard[as.character(ard$analysis_id) %in% id & as.character(ard$variable) %in% var &
             as.character(ard$stat_name) %in% "n", , drop = FALSE]
  if (!nrow(b)) {
    stop(sprintf("group_n_labels(): the ARD has no %s rows of `%s` (the groups' numbers of subjects).", id, var), call. = FALSE)
  }
  code <- vapply(b$variable_level, function(x) as.character(x[[1L]]), "")
  n <- vapply(b$stat, function(x) as.numeric(x[[1L]]), 0)
  names(n) <- code
  n <- n[!duplicated(code)]
  if (is.character(labels) && !is.null(names(labels))) {
    n <- n[order(match(names(n), names(labels), nomatch = length(labels) + 1L))]
    lab <- ifelse(names(n) %in% names(labels), unname(labels[names(n)]), names(n))
  } else {
    lab <- names(n)
  }
  stats::setNames(sprintf("%s (N=%s)", lab, format(n, trim = TRUE, scientific = FALSE)), names(n))
}

# The rows of a parent variable that are at one level, the level given as
# the table prints it (its label in the code list) or as the data hold it
# (the code): TRUE where `x` is that level.  `codelist`: the study's list of
# the variable, codes as names and labels as values (NULL: none).
#   level_rows(EOSSTT, "Discontinued", study$codelists[["EOSSTT"]])
level_rows <- function(x, level, codelist = NULL) {
  codes <- c(level, if (!is.null(names(codelist))) names(codelist)[codelist %in% level])
  as.character(x) %in% codes
}

# The statuses of a disposition table (EOTSTT, EOSSTT) in the order it reads
# them: COMPLETED, ONGOING, DISCONTINUED, then any other value (sorted).  A
# column with a code list keeps its list's order; a status nobody has gets no
# level.
#   adsl_sub |> status_levels()
# adds-no-column: a step that keeps every column and adds none (the data check reads this)
status_levels <- function(data, vars = c("EOTSTT", "EOSSTT")) {
  first <- c("COMPLETED", "ONGOING", "DISCONTINUED")
  for (v in intersect(vars, names(data))) {
    x <- data[[v]]
    if (isTRUE(attr(x, "codelist"))) next
    lv <- sort(unique(as.character(x[!is.na(x)])))
    data[[v]] <- factor(as.character(x), levels = c(intersect(first, lv), setdiff(lv, first)))
  }
  data
}

# The rows that have a group: no missing value (or blank) in any of the
# columns given, as the tables count a subject with none in no group.
#   dplyr::mutate(data, SEX = missing_level(SEX, "Missing", in_group(TRT01A)))
in_group <- function(...) {
  !Reduce(`|`, lapply(list(...), function(v) is.na(v) | as.character(v) %in% ""))
}

# A CSV file as a data frame that keeps the codes it holds (SR1371, SR1372).
# Every cell is read as text (UTF-8, a byte-order mark dropped; an empty cell
# and NA are missing).  A column is a number when all its cells are plain
# numbers (12.0, -3, 1e-05) and none looks like a code: a leading zero before
# a digit (001) or a whole number of more than 15 digits.  One code keeps the
# column text.  T / F / TRUE / FALSE stay text.  Whole numbers that fit are
# integer, as read.csv() has them; a column with nothing in it is logical NA.
#   adsl <- read_csv_data("data/adam/adsl.csv")
read_csv_data <- function(file) {
  x <- utils::read.csv(file, colClasses = "character", na.strings = c("", "NA"),
                       fileEncoding = "UTF-8-BOM", stringsAsFactors = FALSE)
  plain <- "^[+-]?([0-9]+([.][0-9]*)?|[.][0-9]+)([eE][+-]?[0-9]+)?$"
  code <- "^[+-]?0[0-9]|^[+-]?[0-9]{16,}$"
  for (v in names(x)) {
    s <- x[[v]]
    full <- trimws(s[!is.na(s)])
    if (!length(full)) {
      x[[v]] <- rep(NA, length(s))
    } else if (all(grepl(plain, full)) && !any(grepl(code, full))) {
      n <- as.numeric(trimws(s))
      x[[v]] <- if (all(grepl("^[+-]?[0-9]+$", full)) && all(abs(n[!is.na(n)]) < 2^31)) as.integer(n) else n
    }
  }
  x
}

blank_as_na <- function(data) {
  for (v in names(data)) {
    x <- data[[v]]
    if (is.character(x)) {
      x[!is.na(x) & x == ""] <- NA
    } else if (is.factor(x) && any(levels(x) == "")) {
      x <- factor(as.character(x), levels = setdiff(levels(x), ""), ordered = is.ordered(x))
    } else {
      next
    }
    data[[v]] <- x
  }
  data
}

# The text a person reads for each code of PARAMCD, as c(code = text): the
# label a code list gives it (`...`, the first that has one wins), else the
# text of PARAM that goes with it in the records (`data`: a dataset, or a
# list of them), read at run time. A code with two or more texts, or none,
# or a text another code has too, stays the code. `unlabelled`: the codes a
# list names without a label. Records that cannot be read (a report made
# from its ARD alone): the codes are shown, and a message says why.
param_labels <- function(data, ..., unlabelled = character(), code = "PARAMCD", text = "PARAM") {
  given <- unlist(lapply(list(...), function(x) if (!is.null(names(x))) unlist(x)))
  given <- given[!duplicated(names(given)) & !(names(given) %in% unlabelled & given == names(given))]
  records <- tryCatch(if (is.data.frame(data)) list(data) else data, error = function(e) {
    message(text, " is not read, so ", code, "'s codes are shown: ", conditionMessage(e))
    NULL
  })
  pairs <- do.call(rbind, lapply(records, function(d) {
    if (all(c(code, text) %in% names(d))) {
      data.frame(code = as.character(d[[code]]), text = as.character(d[[text]]))
    }
  }))
  # (plan_labels() takes no empty entry: with nothing to say, a code no record has)
  nothing <- c("-" = "-")
  if (is.null(pairs)) return(if (length(given)) given else nothing)
  pairs <- unique(pairs[!is.na(pairs$code) & !is.na(pairs$text) & nzchar(trimws(pairs$text)), ])
  one <- !pairs$code %in% pairs$code[duplicated(pairs$code)] &
    !pairs$text %in% pairs$text[duplicated(pairs$text)] & !pairs$code %in% names(given)
  out <- c(given, stats::setNames(pairs$text[one], pairs$code[one]))
  if (length(out)) out else nothing
}

# The labels define.xml gives the codes of a variable (study$adam_meta's
# decode), as c(code = label): what param_labels() takes after the study's lists
adam_labels <- function(variable, meta = study$adam_meta) {
  lists <- meta$variables$codelist[meta$variables$variable == variable]
  rows <- meta$codelists[meta$codelists$codelist %in% lists & !is.na(meta$codelists$decode), ]
  stats::setNames(as.character(rows$decode), rows$value)
}

# A column in another's order, when the data has it: reorder(factor(x), by)
# for a program's data step (PARAM by PARAMN, AVISIT by AVISITN).  An order
# is not a condition that defines the report, so a data without the order
# variable does not stop the program: the values stay in their own order
# (factor(x)), and a message says so.
#   mutate(adlb, PARAM = reorder_by(PARAM, PARAMN))
reorder_by <- function(x, by) {
  what <- deparse(substitute(by))
  by <- tryCatch(by, error = function(e) NULL)
  if (is.null(by)) {
    message(sprintf("reorder_by(): the data has no %s: the values in their own order.", what))
    return(factor(x))
  }
  stats::reorder(factor(x), by)
}

# The column that holds the numeric order of a variable: its name and N
# (AVISIT by AVISITN, TRT01A by TRT01AN), PARAMCD by PARAMN (ADaM's partner
# of the parameter code).  The one place that says it: order_levels(), the
# program's order step and the data check use it.
.partner_name <- function(v) ifelse(v == "PARAMCD", "PARAMN", paste0(v, "N"))

# The order of the arms and of the categories, as factor levels set in the
# data step, before the ARD: the display order, and a comparison's
# reference, come from them.  The variables are the arm variables (TRT...,
# ARM..., ACTARM...) and those `vars` names (the categories: "SEX",
# "RACE"); each is made a factor, its levels in the order of
#   1. its code list, given as `VAR = list` in `...` (set_levels() does it,
#      with its stop on a value the list does not have);
#   2. else its numeric pair, the name and N (TRT01A by TRT01AN, SEX by
#      SEXN, RACE by RACEN, AGEGR1 by AGEGR1N): the value of the pair's
#      lowest number first, equal numbers in the order the values come;
#   3. else the fallback, which is what the ARD does without this step: the
#      column is left as it is, and cards orders a text column's values by
#      order(x, method = "radix") -- the C locale (byte order: digits, <, >,
#      upper case, _, lower case), whatever the session's locale is.
# (A factor made of a column with no pair would count a level the analysis
# set has no record of, as 0: the fallback makes none.)
# A factor already in the data keeps its levels; a column that is not text
# (a number, a date) is left as it is; a variable the data does not have is
# skipped.  A blank (a subject of no arm, a category with no value, as an
# XPT holds a missing text) is missing, not a level.  A code list given later (set_levels())
# wins.
#   adsl |> order_levels()
#   adsl |> order_levels(c("AGEGR1", "SEX", "RACE"))
#   adsl |> order_levels(c("SEX", "RACE"), TRT01A = cl_trt01a)
# `from` (a data frame, ADSL): the arm of a data with no pair of its own (a
# records data without TRT01AN) is ordered by the matching arm of `from`,
# its values kept; a value `from` does not have goes last.
#   adae |> order_levels(from = adsl)
# `one_to_one = TRUE` (a report's own step, after its derive): a category is
# put in its partner's order only when the partner is one to one with it.
#   adlb |> order_levels(c("AVISIT", "PARAM"), one_to_one = TRUE)
# `back_to_text = TRUE`: the variables `one_to_one` made factors are text again
# (the row's own R, `then:`, is written after it and sees text).
order_levels <- function(data, vars = NULL, from = NULL, ..., one_to_one = FALSE,
                         back_to_text = FALSE) {
  if (isTRUE(back_to_text)) {
    for (v in intersect(vars, names(data))) {
      if (isTRUE(attr(data[[v]], "by_partner"))) data[[v]] <- as.character(data[[v]])
    }
    return(data)
  }
  lists <- list(...)
  if (length(lists)) data <- set_levels(data, ...)
  arms <- grep("^(TRT|ARM|ACTARM)", names(data), value = TRUE)
  arms <- arms[!grepl("N$", arms)]
  for (v in unique(c(arms, vars))) {
    if (!v %in% names(data) || v %in% names(lists) || is.factor(data[[v]])) next
    n <- .partner_name(v)
    src <- data
    pair <- n
    if (!n %in% names(data) || !is.numeric(data[[n]])) {
      # the records' arm with no pair of its own: the order of the matching
      # arm of `from` (ADSL), by the values both have (TRTA by TRT01AN
      # through ADSL's TRT01A and TRT01AN); the records' values are kept
      if (!v %in% arms || !is.data.frame(from)) next
      x0 <- unique(as.character(data[[v]]))
      cand <- c(v, grep("^(TRT|ARM|ACTARM)", names(from), value = TRUE))
      cand <- cand[cand %in% names(from) & !grepl("N$", cand) &
                     paste0(cand, "N") %in% names(from)]
      cand <- Filter(function(cn) any(x0 %in% as.character(from[[cn]])), unique(cand))
      if (!length(cand)) next
      src <- from
      pair <- paste0(cand[1L], "N")
      key <- as.character(from[[cand[1L]]])
      # the map of the value to its number is one to one: a value with two
      # numbers has no order
      nn <- tapply(src[[pair]], key, function(z) length(unique(z[!is.na(z)])))
      if (any(nn[intersect(names(nn), x0)] > 1L, na.rm = TRUE)) {
        stop(sprintf("order_levels(): %s has values with more than one %s in `from`: their order is not defined.",
                     v, pair), call. = FALSE)
      }
    }
    if (!v %in% arms && !is.character(data[[v]])) next
    x <- as.character(data[[v]])
    x[!is.na(x) & !nzchar(trimws(x))] <- NA
    lv <- unique(x[!is.na(x)])
    # `one_to_one`: a category is put in its partner's order only when the
    # partner has one number for each value (the step after a report's
    # derive, which may have changed the text); a missing number, a text
    # with two numbers or a number with two texts leaves the order as it
    # is, and says so
    if (isTRUE(one_to_one) && !v %in% arms) {
      pr <- unique(data.frame(x = x[!is.na(x)], n = data[[pair]][!is.na(x)]))
      if (anyNA(pr$n) || anyDuplicated(pr$x) || anyDuplicated(pr$n)) {
        message(sprintf("order_levels(): %s is not put in the order of %s: not one number for each value.", v, pair))
        next
      }
    }
    if (identical(src, data)) key <- x
    first <- vapply(lv, function(l) suppressWarnings(min(src[[pair]][key %in% l], na.rm = TRUE)), 0)
    data[[v]] <- factor(x, levels = lv[order(first, match(lv, lv))])
    if (isTRUE(one_to_one) && !v %in% arms) attr(data[[v]], "by_partner") <- TRUE
  }
  data
}

# The arms in their numeric order when the data has it: each arm variable
# (TRT..., ARM..., ACTARM...) with the numeric pair of its name and N
# (TRT01A by TRT01AN, ARM by ARMN) is made a factor in that order, as a
# program's data step; one without its pair is left as it is.  A blank
# (a subject of no arm, as an XPT holds a missing text) is missing, not a
# level.  A code list set after wins.  order_levels() without categories.
#   adsl |> order_arms()
order_arms <- function(data) order_levels(data)

# A time to event in `unit` (days, weeks, months, years): AVAL from its
# unit, AVALU (any case; DAYS when the data has no AVALU).  One unit in the
# data: a unit not DAYS, WEEKS, MONTHS or YEARS, a missing one, or two
# units stop the program.  AVALU says the new unit after it.  The days in a
# week, month, year: the study's days_per_week / days_per_month /
# days_per_year when its setup sets them, else 7, 30.4375, 365.25.  The
# step after the parameter filter; the event is Surv(AVAL, CNSR == 0).
#   adtte |> filter(PARAMCD == "OS") |> tte_time("months")
tte_time <- function(data, unit = "days") {
  days <- c(DAYS = 1,
            WEEKS = get0("days_per_week", mode = "numeric", ifnotfound = 7),
            MONTHS = get0("days_per_month", mode = "numeric", ifnotfound = 30.4375),
            YEARS = get0("days_per_year", mode = "numeric", ifnotfound = 365.25))
  to <- toupper(as.character(unit))
  if (length(to) != 1L || is.na(to) || !to %in% names(days)) {
    stop("tte_time(): the unit must be one of days, weeks, months, years, not ",
         paste(unit, collapse = " "), call. = FALSE)
  }
  if (!nrow(data)) return(data)
  if (!"AVAL" %in% names(data)) stop("tte_time(): the data has no AVAL", call. = FALSE)
  from <- "DAYS"
  if ("AVALU" %in% names(data)) {
    u <- toupper(trimws(as.character(data$AVALU)))
    if (anyNA(u) || any(u == "")) {
      stop("tte_time(): AVALU is missing on ", sum(is.na(u) | u == ""),
           " record(s); the time's unit must be given", call. = FALSE)
    }
    from <- unique(u)
    bad <- setdiff(from, names(days))
    if (length(bad)) {
      stop("tte_time(): AVALU ", paste(bad, collapse = ", "),
           " is not DAYS, WEEKS, MONTHS or YEARS", call. = FALSE)
    }
    if (length(from) > 1L) {
      stop("tte_time(): the data has two or more units (AVALU ",
           paste(sort(from), collapse = ", "),
           "); filter it to one parameter first", call. = FALSE)
    }
  }
  if (from != to) data$AVAL <- data$AVAL * days[[from]] / days[[to]]
  data$AVALU <- to
  data
}

# The data as they are when the column `by` has `min` groups or more (its
# values in the data, the missing ones aside), else a stop that says why the
# groups are needed.  A step of a data row's pipe before the analyses that
# compare groups (f_km's hazard ratio, log-rank test).
#   adtte |> tfl_check_groups("TRT01A", why = "Take hr out of summary_stats.")
tfl_check_groups <- function(data, by, min = 2, why = NULL) {
  if (!is.data.frame(data)) stop("tfl_check_groups(): `data` is a data frame.", call. = FALSE)
  if (!is.character(by) || length(by) != 1L || !by %in% names(data)) {
    stop("tfl_check_groups(): `by` is the name of a column of `data`.", call. = FALSE)
  }
  # (no record: the data row's empty-data stop says it, or the table its sentence)
  if (!nrow(data)) return(data)
  g <- unique(as.character(data[[by]]))
  g <- g[!is.na(g)]
  if (length(g) < min) {
    stop(sprintf("tfl_check_groups(): the data have %d group%s of %s (%s); %d or more are needed.%s",
                 length(g), if (length(g) == 1L) "" else "s", by, paste(g, collapse = ", "), min,
                 if (length(why)) paste0(" ", why) else ""), call. = FALSE)
  }
  data
}

# The data as they are when `ref` is one of the values of the column `by`
# (the missing ones aside), else a stop whose first line says what to do --
# give the reference group in `ref` -- and names the groups the data have.  A
# step of a data row's pipe before an analysis against a reference group
# (f_forest_hr's hazard ratios).
#   adtte |> tfl_check_ref("TRT01A", "Control")
# adds-no-column: a step that keeps every column and adds none (the data check reads this)
tfl_check_ref <- function(data, by, ref, arg = "ref", what = "reference group", compare = NULL, one_other = FALSE) {
  if (!is.data.frame(data)) stop("tfl_check_ref(): `data` is a data frame.", call. = FALSE)
  if (!is.character(by) || length(by) != 1L || !by %in% names(data)) {
    stop("tfl_check_ref(): `by` is the name of a column of `data`.", call. = FALSE)
  }
  # (no record: the data row's empty-data stop says it, or the table its sentence)
  if (!nrow(data)) return(data)
  g <- unique(as.character(data[[by]]))
  g <- g[!is.na(g)]
  r <- if (length(ref) == 1L && !is.na(ref)) as.character(ref) else NA_character_
  if (is.na(r) || !nzchar(r) || !r %in% g) {
    stop(sprintf("Give the %s in `%s`: the groups of %s in the data are %s.",
                 what, arg, by, if (length(g)) paste(g, collapse = ", ") else "none"), call. = FALSE)
  }
  # (the groups compared with it: groups of the data, and not the reference itself)
  if (length(compare)) {
    cmp <- as.character(unlist(compare))
    miss <- cmp[!cmp %in% g]
    if (length(miss) || r %in% cmp) {
      stop(sprintf("Give the comparison groups in `compare`: %s. The groups of %s in the data are %s; the control group is %s.",
                   if (length(miss)) sprintf("%s %s not a group of the data", paste(miss, collapse = ", "), if (length(miss) == 1L) "is" else "are")
                   else sprintf("%s is the control group itself", r),
                   by, paste(g, collapse = ", "), r), call. = FALSE)
    }
  }
  if (isTRUE(one_other)) {
    # (the reference group and the one other group; with more, a stop that
    # names them -- the groups compared are written in `compare`)
    other <- setdiff(levels(droplevels(as.factor(data[[by]]))), r)
    if (length(other) > 1L) {
      stop(sprintf("Write the group compared with the control group in `compare`: the groups of %s in the data are %s.",
                   by, paste(c(r, other), collapse = ", ")), call. = FALSE)
    }
    return(data[data[[by]] %in% c(r, other), , drop = FALSE])
  }
  data
}

# ---- subjects in more than one group (a pooled group: the subjects of two
# doses once more, as the group "Drug A 10 + 20 mg") ----

# The subjects' data as they are when each subject stands once in each of
# its groups (the columns `by` the data have), else a stop.
#   adsl_sub |> one_row_a_group("USUBJID", "TRT01A")
one_row_a_group <- function(data, id, by = character()) {
  k <- as.data.frame(data)[c(id, intersect(by, names(data)))]
  twice <- duplicated(k)
  if (any(twice)) {
    stop(sprintf("The subjects' data have %d subject(s) twice in the same group%s, the first %s %s: a subject stands once in each group.",
                 length(unique(k[[id]][twice])), if (ncol(k) > 1L) paste0(" (", paste(names(k)[-1L], collapse = ", "), ")") else "",
                 id, as.character(k[[id]][twice][1L])), call. = FALSE)
  }
  data
}

# TRUE for the rows of a subject's first group, FALSE for those of its later
# ones, the groups as `subjects` has them: a condition, for what counts all
# the groups together (the Total), each subject once.  The first argument
# after `subjects` is the subject's column, then the groups'.
#   dplyr::filter(rec_sub, first_group(adsl_sub, USUBJID, TRT01A))
first_group <- function(subjects, ...) {
  nm <- vapply(as.list(substitute(list(...)))[-1L], as.character, "")
  v <- lapply(list(...), as.character)
  s <- as.data.frame(subjects)
  if (!all(nm %in% names(s))) return(rep(TRUE, length(v[[1L]])))
  s <- lapply(s[nm], as.character)
  has <- Reduce(`&`, lapply(s[-1L], function(x) !is.na(x) & nzchar(x)), !is.na(s[[1L]]))
  s <- unique(as.data.frame(s, stringsAsFactors = FALSE)[has, , drop = FALSE])
  key <- function(x) do.call(paste, c(unname(as.list(x)), sep = "\r"))
  !key(v) %in% key(s[duplicated(s[[1L]]), , drop = FALSE])
}

# The records as they are when each subject of several groups has its records
# in all of them, else a stop: a step that keeps one record a subject
# (dplyr::distinct(USUBJID, PARAMCD)) keeps the first group's, and the
# others would count 0.
#   rec_sub |> dplyr::distinct(...) |> groups_left(adsl_sub, "USUBJID", "TRT01A")
groups_left <- function(data, subjects, id, by) {
  by <- intersect(by, intersect(names(data), names(subjects)))
  if (!length(by) || !nrow(data)) return(data)
  one <- function(x) unique(as.data.frame(lapply(as.data.frame(x)[c(id, by)], as.character), stringsAsFactors = FALSE))
  s <- one(subjects)
  d <- one(data)
  n <- function(x) table(factor(x[[id]], levels = unique(s[[id]])))
  short <- n(d) > 0 & n(d) < n(s)
  if (any(short)) {
    stop(sprintf("The records of %d subject(s) are left in one of their groups only: a step that keeps one record a subject (distinct(), slice()) names the group too, e.g. dplyr::distinct(%s, %s, PARAMCD, .keep_all = TRUE).",
                 sum(short), id, paste(by, collapse = ", ")), call. = FALSE)
  }
  data
}

# Stops when a subject stands in more than one group of `data`: one test of
# all the groups takes them as different subjects.
#   one_group_each(adtte_cmp, "USUBJID", "TRT01P", "LOGRANK")
one_group_each <- function(data, id, by, what = "The test") {
  by <- intersect(by, names(data))
  if (!length(by) || !id %in% names(data)) return(invisible(data))
  g <- unique(as.data.frame(lapply(as.data.frame(data)[c(id, by)], as.character), stringsAsFactors = FALSE))
  g <- g[!is.na(g[[2L]]), , drop = FALSE]
  if (anyDuplicated(g[[1L]])) {
    stop(sprintf("%s: one test of all the groups of %s, and %d subject(s) stand in more than one of them (a pooled group): its p-value would count them as different subjects. Leave the p-value out (f_km: summary_stats without pvalue; the hazard ratios against ref_group compare two groups at a time), or keep groups that share no subject.",
                 what, paste(by, collapse = ", "), length(unique(g[[1L]][duplicated(g[[1L]])]))), call. = FALSE)
  }
  invisible(data)
}

# Has an ARD counts or summaries of all the groups of the column variable `by` together, a
# Total column's rows?  (`total` alone does not say so: a shift table has a Total of its own)
has_total_rows <- function(ard, by) {
  gk <- grep("^group[0-9]+$", names(ard), value = TRUE)
  on <- Reduce(`|`, lapply(gk, function(g) as.character(ard[[g]]) %in% by), rep(FALSE, nrow(ard)))
  any(!on & !as.character(ard$analysis_id) %in% c("BIGN", "ANY_RECORD") & as.character(ard$stat_name) %in% c("n", "N", "mean") &
        grepl("^(tabulate|summary|continuous|categorical|dichotomous|hierarchical)", as.character(ard$context)))
}

# A count's rows of data with a subject under several groups (a crossover): the column
# tfl_apart, for each row the subjects of its group that stand in another one too, by the
# groups beside it (a page).  ard_risk_diff() stops when both of its groups have the same
# one; tag_ard() takes the column off.  Any other data: the ARD as it is.
.mark_apart <- function(ard, data, by) {
  id <- intersect(c("USUBJID", "SUBJID"), names(data))[1L]
  by <- intersect(by, names(data))
  if (is.na(id) || !length(by) || !anyDuplicated(data[[id]])) return(ard)
  d <- unique(as.data.frame(lapply(as.data.frame(data)[c(id, by)], as.character), stringsAsFactors = FALSE))
  d <- d[Reduce(`&`, lapply(d, function(x) !is.na(x) & nzchar(x))), , drop = FALSE]
  marks <- rep(list(character()), nrow(ard))
  for (v in by) {
    key <- do.call(paste, c(list(rep(v, nrow(d))), unname(as.list(d[setdiff(by, v)])), list(d[[id]]), sep = "\r"))
    twice <- key %in% key[duplicated(key)]
    if (!any(twice)) next
    has <- split(key[twice], d[[v]][twice])
    for (g in grep("^group[0-9]+$", names(ard), value = TRUE)) {
      on <- which(as.character(ard[[g]]) %in% v)
      lv <- vapply(ard[[paste0(g, "_level")]][on], function(x) if (length(x)) as.character(x[[1L]]) else NA_character_, "")
      marks[on] <- Map(c, marks[on], unname(has[lv]))
    }
  }
  if (any(lengths(marks) > 0L)) ard$tfl_apart <- marks
  ard
}

# The subjects that stand under more than one value of the first of `vars` (a subject under
# several treatments); none for data without a subject variable
subjects_twice <- function(data, vars) {
  id <- intersect(c("USUBJID", "SUBJID"), names(data))[1L]
  if (is.na(id) || !length(vars) || !vars[1L] %in% names(data) || !anyDuplicated(data[[id]])) return(character())
  k <- unique(data.frame(id = as.character(data[[id]]), v = as.character(data[[vars[1L]]])))
  k <- k[!is.na(k$v) & nzchar(k$v), , drop = FALSE]
  unique(k$id[duplicated(k$id)])
}

# BIGN with the number of the subjects of all its groups together, each
# counted once, as the statistic N_once (a page's own with `page`), when a
# subject stands in more than one group; else BIGN as it is.
total_n_once <- function(ard, data, id, by, page = NULL) {
  d <- as.data.frame(data)
  ok <- Reduce(`&`, lapply(d[by], function(x) !is.na(x) & nzchar(as.character(x))), rep(TRUE, nrow(d)))
  d <- d[ok, , drop = FALSE]
  if (!anyDuplicated(d[[id]])) return(ard)
  gk <- grep("^group[0-9]+$", names(ard), value = TRUE)
  pg <- rep(NA_character_, nrow(ard))
  for (g in if (!is.null(page)) gk) {
    on <- as.character(ard[[g]]) %in% page
    pg[on] <- vapply(ard[[paste0(g, "_level")]][on], function(x) as.character(x[[1L]]), "")
  }
  add <- ard[ard$stat_name %in% "n", , drop = FALSE]
  at <- pg[ard$stat_name %in% "n"]
  add$stat_name <- "N_once"
  add$stat_label <- "Subjects of all the groups, each once"
  add$stat <- lapply(at, function(p) length(unique(if (is.na(p)) d[[id]] else d[[id]][as.character(d[[page]]) %in% p])))
  out <- dplyr::bind_rows(ard, add)
  class(out) <- class(ard)
  out
}

# Adjusted means of the groups and their differences from a control group, from
# one model: an ANCOVA (`model = "lm"`) or an MMRM (`"mmrm"`), for each level of
# `visit` if one is named (SR1503 to SR1505).  It needs the package emmeans, and
# mmrm for an MMRM.
#   chg |> ard_adjusted_means(CHG ~ TRT01A + BASE, ref_group = "Placebo")
#   chg |> ard_adjusted_means(CHG ~ TRT01A * AVISIT + BASE * AVISIT, model = "mmrm",
#                             visit = "AVISIT", ref_group = "Placebo")
# The records: `adj_mean` of each group (n, the subjects analysed; estimate,
# std.error, df, conf.low, conf.high) and `adj_diff` of each group compared, group
# minus control, under the group's own column (the same with p.value, no n; the
# control has the one record "none", a blank cell, as in_group_column()).
#   formula     the response and the fixed effects.  The covariance of an MMRM is
#               not part of it: `covariance` and `subject` say it.
#   by          the group variable; not written, the formula's first one.
#   compare     the groups compared, in this order; not written, every other group.
#   covariance  the MMRM's structure, "us" (unstructured) or another of mmrm's.
#   df          "residual" (lm); "kenward-roger" (mmrm; its linear form for "us", mmrm's
#               full form for the others), "satterthwaite" or "between-within".
#   weights     how a mean averages over the model's other factors: "equal", each
#               level the same (SAS LSMEANS), or "proportional", by their frequency in
#               the records the model takes.  SAS's OM option also counts records
#               without a response, by its documentation: with responses missing the
#               two give different means.
#   conf_level  0.95 when not written, whatever the series' own level is.
# Covariates are taken at their mean.  The differences are not adjusted for several
# comparisons (PROC GLM's PDIFF=CONTROL adjusts by default, PROC MIXED does not).
# The defaults follow SAS's documentation.  Unstructured covariance with
# "satterthwaite" and equal weights was compared with a published SAS output (the mmrm
# package's, PROC MIXED); nothing else was compared with SAS.
# An MMRM that does not converge stops: no other structure is tried.
ard_adjusted_means <- function(data, formula, ref_group, compare = NULL, by = NULL, visit = NULL, model = NULL,
                               covariance = NULL, subject = "USUBJID", df = NULL, weights = "equal", conf_level = 0.95) {
  stop_ <- function(...) stop("ard_adjusted_means(): ", sprintf(...), call. = FALSE)
  if (!inherits(formula, "formula") || length(formula) != 3L) stop_("`formula` is the model, for example CHG ~ TRT01A + BASE.")
  if ("|" %in% all.names(formula)) {
    stop_("`formula` has the fixed effects only; the covariance is `covariance` (\"us\" ...) and `subject`.")
  }
  model <- match.arg(if (is.null(model)) if (is.null(covariance)) "lm" else "mmrm" else model, c("lm", "mmrm"))
  mixed <- model == "mmrm"
  weights <- match.arg(weights, c("equal", "proportional"))
  dfs <- if (mixed) c("kenward-roger", "satterthwaite", "between-within") else "residual"
  if (is.null(df)) df <- dfs[1L]
  if (!df %in% dfs) stop_("`df` is %s for %s, not \"%s\".", paste0("\"", dfs, "\"", collapse = ", "), model, df)
  if (mixed && is.null(visit)) stop_("an MMRM needs `visit`, the variable of a subject's repeated records (visit = \"AVISIT\").")
  if (!mixed && !is.null(covariance)) stop_("`covariance` is of an MMRM: write model = \"mmrm\", or leave it out.")
  # (its word goes into the formula: one of mmrm's structures, no other text)
  covs <- c("us", "toeph", "toep", "ar1h", "ar1", "adh", "ad", "csh", "cs", "sp_exp", "sp_gau")
  if (length(covariance) && !(length(covariance) == 1L && covariance %in% covs)) {
    stop_("`covariance` is one of %s, not %s.", paste0("\"", covs, "\"", collapse = ", "), paste0("\"", covariance, "\"", collapse = ", "))
  }
  if (!mixed && !is.null(visit)) {
    stop_(paste0("the records of a subject at several visits are not independent, so `visit` needs model = \"mmrm\"; for an ",
                 "ANCOVA at each visit, give each its own data row or item, without `visit`."))
  }
  for (p in c("emmeans", if (mixed) "mmrm")) {
    if (!requireNamespace(p, quietly = TRUE)) stop_("it needs the package %s; install.packages(\"%s\").", p, p)
  }
  vars <- all.vars(formula)
  if (is.null(by)) by <- all.vars(formula[[3L]])[1L]
  need <- unique(c(vars, by, visit, if (mixed) subject))
  if (length(miss <- setdiff(need, names(data)))) stop_("the data have no column %s.", paste(miss, collapse = ", "))
  if (length(miss <- setdiff(c(by, visit), all.vars(formula[[3L]])))) {
    stop_("%s is not in the model: `formula` needs it on its right side.", paste(miss, collapse = ", "))
  }
  # the records the model takes: no value missing (a blank text is a missing one)
  d <- as.data.frame(data)
  for (v in need) if (is.character(d[[v]])) d[[v]][!nzchar(trimws(d[[v]]))] <- NA
  d <- d[!is.na(d[[by]]), , drop = FALSE]
  for (v in unique(c(by, visit, if (mixed) subject))) d[[v]] <- droplevels(as.factor(d[[v]]))
  used <- droplevels(d[stats::complete.cases(d[need]), , drop = FALSE])
  lv <- levels(used[[by]])
  has <- paste(lv, collapse = ", ")
  if (length(ref_group) != 1L || !ref_group %in% lv) {
    stop_("the control group %s has no record in the model; %s has: %s.", paste(ref_group, collapse = ", "), by, has)
  }
  if (is.null(compare)) compare <- setdiff(lv, ref_group)
  if (ref_group %in% compare) stop_("`compare` names the control group itself, %s.", ref_group)
  if (anyDuplicated(compare)) stop_("`compare` names a group twice.")
  if (length(miss <- setdiff(compare, lv))) stop_("`compare`: %s has no record in the model; %s has: %s.", paste(miss, collapse = ", "), by, has)
  if (!length(compare)) stop_("no group to compare with %s: %s has no other.", ref_group, by)
  if (!mixed && !subject %in% vars) {
    means_apart(used, by, "ard_adjusted_means(): the difference of the adjusted means", paste(deparse(formula, width.cutoff = 500L), collapse = " "), ref_group, compare)
  }
  # what the means average over or are taken at, said once
  means_over(used, by, setdiff(all.vars(formula[[3L]]), c(by, visit)), "ard_adjusted_means()", weights)
  tl <- attr(stats::terms(formula), "term.labels")
  with <- unique(unlist(lapply(tl[grepl(":", tl, fixed = TRUE)], function(t) {
    v <- all.vars(str2lang(t))
    if (by %in% v) v[vapply(used[v], is.numeric, NA)]
  })))
  if (length(with)) {
    message(sprintf(paste0("ard_adjusted_means(): the difference of the groups depends on %s (an interaction with %s in the ",
                           "model); the means and differences are at %s."), paste(with, collapse = ", "), by,
                    paste0(with, " = ", vapply(used[with], function(x) format(mean(x), digits = 4), ""), collapse = ", ")))
  }
  fit <- if (!mixed) {
    do.call(stats::lm, list(formula, data = used))
  } else {
    if (is.null(covariance)) covariance <- "us"
    form <- stats::as.formula(paste(paste(deparse(formula), collapse = " "), "+", sprintf("%s(%s | %s)", covariance, visit, subject)),
                              env = environment(formula))
    twice <- duplicated(used[c(subject, visit)])
    if (any(twice)) {
      stop_("%d record(s) more than one a subject and %s (the first: %s, %s); an MMRM takes one.", sum(twice), visit,
            as.character(used[[subject]][twice][1L]), as.character(used[[visit]][twice][1L]))
    }
    ctl <- list(method = c("kenward-roger" = "Kenward-Roger", satterthwaite = "Satterthwaite", "between-within" = "Between-Within")[[df]])
    if (df == "kenward-roger") ctl$vcov <- if (covariance == "us") "Kenward-Roger-Linear" else "Kenward-Roger"
    tryCatch(do.call(mmrm::mmrm, c(list(form, data = used), ctl)), error = function(e) {
      stop_(paste0("the MMRM with the covariance \"%s\" gave no result: %s\n  No other structure is tried.  A simpler one can be ",
                   "written, for example covariance = \"toeph\", \"ar1h\" or \"cs\", if the analysis plan allows it."),
            covariance, conditionMessage(e))
    })
  }
  spec <- stats::as.formula(paste("~", by, if (!is.null(visit)) paste("|", visit)))
  em <- suppressMessages(emmeans::emmeans(fit, spec, weights = weights, data = used))
  pair <- stats::setNames(lapply(compare, function(g) (lv == g) - (lv == ref_group)), compare)
  long <- function(x, what) {
    x <- as.data.frame(x)
    names(x)[names(x) %in% c("emmean", "lower.CL", "upper.CL", "SE")] <- c(emmean = "estimate", lower.CL = "conf.low",
      upper.CL = "conf.high", SE = "std.error")[names(x)[names(x) %in% c("emmean", "lower.CL", "upper.CL", "SE")]]
    stats_ <- if (what == "adj_mean") c("n", "estimate", "std.error", "df", "conf.low", "conf.high") else
      c("estimate", "std.error", "df", "conf.low", "conf.high", "p.value")
    dplyr::bind_rows(lapply(seq_len(nrow(x)), function(i) {
      g <- as.character(x[[if (what == "adj_mean") by else "contrast"]][i])
      at <- if (!is.null(visit)) as.character(x[[visit]][i])
      row <- used[[by]] == g & (if (is.null(at)) TRUE else used[[visit]] == at)
      x$n <- if (subject %in% names(used)) length(unique(used[[subject]][row])) else sum(row)
      rec(what, g, at, stats_, lapply(stats_, function(s) as.numeric(x[[s]][i])))
    }))
  }
  rec <- function(what, g, at, stat_name, stat) {
    k <- length(stat_name)
    lab <- c(n = "n", estimate = if (what == "adj_mean") "Adjusted mean" else "Difference", std.error = "Standard Error",
             df = "Degrees of Freedom", conf.low = "CI Lower Bound", conf.high = "CI Upper Bound", p.value = "p-value", none = "none")
    r <- dplyr::tibble(group1 = by, group1_level = rep(list(g), k))
    if (!is.null(at)) {
      r$group2 <- visit
      r$group2_level <- rep(list(at), k)
    }
    r$variable <- what
    r$variable_level <- rep(list(NULL), k)
    r$context <- "adjusted_means"
    r$stat_name <- stat_name
    r$stat_label <- unname(lab[stat_name])
    r$stat <- stat
    r$fmt_fun <- rep(list(NULL), k)
    r$warning <- rep(list(NULL), k)
    r$error <- rep(list(NULL), k)
    r
  }
  means <- long(summary(em, infer = c(TRUE, FALSE), level = conf_level), "adj_mean")
  diffs <- long(summary(emmeans::contrast(em, pair, by = visit, adjust = "none"), infer = c(TRUE, TRUE), level = conf_level, adjust = "none"),
                "adj_diff")
  at <- if (is.null(visit)) list(NULL) else as.list(levels(used[[visit]]))
  none <- dplyr::bind_rows(lapply(at, function(v) rec("adj_diff", ref_group, v, "none", list(NA))))
  cards::as_card(dplyr::bind_rows(means, none, diffs), check = FALSE)
}

# The data of a Total's summary of values, as they are: a stop when a subject
# has values under more than one group (a crossover): the Total could count it
# once only by leaving values out.
values_one_group <- function(data, id, by, what = "The Total", column = "a Total column of values") {
  k <- unique(as.data.frame(lapply(as.data.frame(data)[c(id, by)], as.character), stringsAsFactors = FALSE))
  k <- k[stats::complete.cases(k) & rowSums(k == "", na.rm = TRUE) == 0L, , drop = FALSE]
  twice <- unique(k[[id]][duplicated(k[[id]])])
  if (length(twice)) {
    stop(sprintf(paste0("%s: %s isn't possible here: %d subject%s values under several groups of %s ",
                        "(the first: %s), and the Total would count %s more than once.  Leave the Total out (`total: true`)."),
                 what, column, length(twice), if (length(twice) == 1L) " has" else "s have", paste(by, collapse = ", "), twice[1L],
                 if (length(twice) == 1L) "it" else "them"), call. = FALSE)
  }
  data
}

# The subjects' data of a Total's count of a variable whose rows take a subject once
# (a disposition, a category), as they are: a stop when a subject under several groups
# (a crossover) has another value under another one: it would stand in more than one row
# of the Total, or in the one of whichever treatment comes first.  A missing
# value is a value of its own.
one_category <- function(data, id, by, vars, what = "The Total", within = NULL) {
  stop_for <- function(v, twice) {
    stop(sprintf(paste0("%s, %s: a subject can stand in more than one row under different treatments (%d %s, the first: %s); ",
                        "leave out total: true."), what, v, length(twice), if (length(twice) == 1L) "does" else "do", twice[1L]),
         call. = FALSE)
  }
  d <- as.data.frame(data)
  text <- function(x) ifelse(is.na(x) | !nzchar(as.character(x)), "", as.character(x))
  d <- d[Reduce(`&`, lapply(by, function(b) nzchar(text(d[[b]])))), , drop = FALSE]
  if (!is.null(within)) {
    # (records: a row or cell is all the variables together, in each `within`, a test.  Categories
    # a subject has several of under one treatment do not exclude each other: no stop)
    cell <- function(v) do.call(paste, c(lapply(v, function(x) text(d[[x]])), list("", sep = "\r")))
    u <- unique(data.frame(id = as.character(d[[id]]), at = cell(within), g = cell(by), v = cell(vars)))
    if (anyDuplicated(u[c("id", "at", "g")])) return(data)
    u <- unique(u[c("id", "at", "v")])
    twice <- unique(u$id[duplicated(u[c("id", "at")])])
    if (length(twice)) stop_for(paste(vars, collapse = " by "), twice)
    return(data)
  }
  for (v in intersect(vars, names(d))) {
    k <- unique(data.frame(id = as.character(d[[id]]), v = text(d[[v]])))
    twice <- unique(k$id[duplicated(k$id)])
    if (length(twice)) stop_for(v, twice)
  }
  data
}

# Adjusted means of a linear model without the subject (its `formula` as text): a stop when a
# subject stands under more than one of the groups compared (a crossover; `ref_group` with each of
# `compare`, else all of them), as the interval and p-value of the difference would be wrong
means_apart <- function(data, group, what = "The difference of the adjusted means", formula = NULL, ref_group = NULL, compare = NULL) {
  twice <- if (group %in% names(data)) subjects_twice(data, group)
  if (length(ref_group) && length(twice)) {
    id <- as.character(data[[intersect(c("USUBJID", "SUBJID"), names(data))[1L]]])
    g <- as.character(data[[group]])
    twice <- Reduce(intersect, list(twice, id[g %in% ref_group], id[g %in% compare]))
  }
  if (length(twice)) {
    .stop_apart(what, group, twice, "interval and p-value would be wrong", sprintf(
      "Put the subject in the model with method: regression (args: formula = %s + USUBJID), or leave the comparison out.",
      if (is.null(formula)) paste("CHG ~", group) else formula))
  }
  data
}

# The data of a difference of adjusted means (lsmeans_diff), as they are: it is
# one difference, of two groups; with more of them the function called gives all the
# pairs in one record, which no cell of a table can take.  Stops then.  `subject`: the model
# has the subject in it (else two groups that share subjects stop, means_apart()).
two_groups <- function(data, group, what = "lsmeans_diff", subject = FALSE) {
  g <- if (group %in% names(data)) data[[group]] else NULL
  lv <- if (is.factor(g)) levels(droplevels(g)) else sort(unique(as.character(g[!is.na(g)])))
  if (length(lv) > 2L) {
    stop(sprintf(paste0("%s: lsmeans_diff gives one difference, between two groups, and %s has %d here: %s.  For the ",
                        "difference of each group from a control group use method: adjusted_means, with ",
                        "ref_group = \"<control group>\" (args: formula = CHG ~ %s + BASE, ref_group = ...).  Or keep ",
                        "two groups in the analysis's data."),
                 what, group, length(lv), paste(lv, collapse = ", "), group), call. = FALSE)
  }
  if (!subject) means_apart(data, group, paste0(what, ": the difference of the adjusted means"))
  data
}

# The data of adjusted means (lsmeans), as they are, with a warning that
# names the other factors of the model (`others`, those of its variables that
# are not numbers): the means are averages over their levels.
means_over <- function(data, group, others, what = "lsmeans", weights = "equal") {
  for (v in intersect(others, names(data))) {
    x <- data[[v]]
    lv <- if (is.factor(x)) levels(droplevels(x)) else unique(as.character(x[!is.na(x)]))
    if (is.numeric(x) || length(lv) < 2L) next
    warning(sprintf(paste0("%s: the adjusted means of %s are averages over the %d levels of %s (%s), %s: ",
                           "one mean a group, not one for each %s."),
                    what, group, length(lv), v, paste(c(utils::head(lv, 5L), if (length(lv) > 5L) "..."), collapse = ", "),
                    if (weights == "equal") "each level with the same weight" else "weighted by their frequency", v),
            call. = FALSE)
  }
  data
}

# Stops when a table's rows are in the order of all the columns' total and a
# subject stands in more than one column (BIGN's N_once).
stop_sorted_twice <- function(ard) {
  if (any(ard$analysis_id %in% "BIGN" & ard$stat_name %in% "N_once")) {
    stop("The rows are in the order of the total of all the columns, and a pooled group's subjects are in two of them: name the column the order is of (t_hierarchy: sort_column), or show the Total column (total: true), whose order is used.", call. = FALSE)
  }
  invisible(ard)
}

# The data without the rows that have no group: a missing value in any of the
# columns `by`, as the tables count none of them in a group.  One message
# says how many subjects (USUBJID, else records) are left out.  A step of a
# data row's pipe, before a listing that makes a page of each group.
#   adpc |> drop_no_group(c("TRT01A"))
# adds-no-column: a step that keeps every column and adds none (the data check reads this)
drop_no_group <- function(data, by) {
  gone <- Reduce(`|`, lapply(by, function(v) is.na(data[[v]]) | as.character(data[[v]]) %in% ""))
  if (!any(gone)) return(data)
  n <- if ("USUBJID" %in% names(data)) length(unique(data$USUBJID[gone])) else sum(gone)
  message(sprintf("%d %s with no %s left out.", n,
                  if ("USUBJID" %in% names(data)) "subject(s)" else "record(s)", paste(by, collapse = "/")))
  data[!gone, , drop = FALSE]
}

# A factor without the levels no value has (droplevels()), except the levels
# in `keep`: the item's missing_row label that the factor has itself stays,
# with 0 (SR1378).  Other types as they are.
#   drop_unused_levels(SEX, "Missing")
drop_unused_levels <- function(x, keep = character()) {
  if (!is.factor(x) || isTRUE(attr(x, "keep_levels"))) return(x)
  lv <- levels(x)
  factor(x, levels = lv[lv %in% c(as.character(x[!is.na(x)]), keep)], ordered = is.ordered(x))
}

# The data as it is, and a message when it has no record: a data row whose
# conditions (the template's and the report's, added together) leave none.
# A step of a data row's pipe, after its filter.
#   adpc |> dplyr::filter(a, b) |> say_no_records("Data row pc_sub: no record ...")
say_no_records <- function(data, text) {
  if (!nrow(data)) message(text)
  data
}

# The data after the study's own R of it (spec/data.yml: the dataset's
# `then:`), a data frame again; an error names the dataset, whichever program
# reads it first.
#   study$adam_org$adae |> blank_as_na() |> adam_then("ADAE", \(data) data |> dplyr::filter(TRTEMFL == "Y"))
adam_then <- function(data, dataset, then) {
  force(data)
  no <- function(text) stop(sprintf("%s: its `then:` in spec/data.yml: %s", dataset, text), call. = FALSE)
  out <- tryCatch(then(data), error = function(e) no(conditionMessage(e)))
  if (!is.data.frame(out)) no(sprintf("its result is no data frame (%s)", paste(class(out), collapse = "/")))
  out
}

# The missing value of a category as a level of its own, but only where there
# is a missing value: a column of a table that counts the records with no
# category (a shift table's category after baseline); `x` as it is when none
# of the rows in a group lacks it.
#   post_missing_level(ANRIND, "Missing", in_group(TRT01A))
post_missing_level <- function(x, label = "Missing", group = NULL) {
  missing_level(x, label, group)
}

# The subject data of a table paged by a subject variable (`page_by`): the
# variable is one row a subject, else the table stops and names it; the
# subjects with no value get the last level, `label`.  `groups`: a subject may
# have a row for each of its groups (one_row_a_group() checks them).
page_subjects <- function(data, var, label = "Missing", groups = FALSE) {
  if (!var %in% names(data)) {
    stop(sprintf("page_by: %s is not a variable of the subject data", var), call. = FALSE)
  }
  id <- intersect(c("USUBJID", "SUBJID"), names(data))[1L]
  if (!is.na(id)) {
    v <- as.character(data[[var]])
    n <- tapply(v, data[[id]], function(x) length(unique(x)))
    rows <- tabulate(match(data[[id]], unique(data[[id]])))
    if (any(n > 1L) || (!groups && any(rows > 1L))) {
      stop(sprintf(paste0("page_by: %s is not one row a subject in the subject data (a subject has ",
                          "more than one row or value); a page variable is one value a subject.  A subject ",
                          "under several treatments has a row for each: such a report has no page_by."), var),
           call. = FALSE)
    }
  }
  data[[var]] <- post_missing_level(data[[var]], label)
  data
}

# The ids in front: the report, the analysis and its analysis set.  A cards
# ARD stays one (class card), so the study ARD is one too and cards' own
# tools (as_nested_list(), compare_ard()) take it.  Analyses run together
# (cards::ard_stack()): the rows of each one's variables (`analyses`) are
# its own, the rest (the by counts, the total N) `analysis_id`'s.
tag_ard <- function(ard, report_id, analysis_id, population = NA_character_,
                    analyses = NULL) {
  need <- c("variable", "stat_name", "stat")
  if (!is.data.frame(ard) || !all(need %in% names(ard))) {
    stop(sprintf(paste0("analysis %s: its code must return a cards ARD (columns variable, ",
                        "stat_name, stat ..., as ard_summary() or ard_tabulate() make); it returned %s."),
                 analysis_id, if (is.data.frame(ard)) {
                   sprintf("a data frame with columns %s", paste(names(ard), collapse = ", "))
                 } else paste("an object of class", class(ard)[1L])), call. = FALSE)
  }
  if (length(analyses)) {
    own <- rep(names(analyses), lengths(analyses))
    id <- own[match(as.character(ard$variable), unlist(analyses))]
    analysis_id <- ifelse(is.na(id), analysis_id, id)
  }
  # (the ids a method gave its own rows -- one that runs several analyses
  # from a definition table, tflspec_v1's sample_dm_ard_rows(): kept, the
  # rest this one's)
  if ("analysis_id" %in% names(ard)) {
    given <- as.character(ard$analysis_id)
    analysis_id <- ifelse(is.na(given) | !nzchar(given), analysis_id, given)
    ard$analysis_id <- NULL
  }
  ard$tfl_apart <- NULL
  if (inherits(ard, "card")) {
    twice <- attr(ard, "tfl_twice", exact = TRUE)
    if (identical(analysis_id, "BIGN") && length(twice) && any(ard$stat_name %in% "n")) {
      # (only for data with a subject in several groups: the statistic N_twice, how many, and
      # no subject's ID: the ARD is kept in a file)
      add <- ard[which(ard$stat_name %in% "n")[1L], , drop = FALSE]
      add$stat_name <- "N_twice"
      add$stat_label <- "Subjects in several groups"
      add$stat <- list(length(twice))
      ard <- structure(dplyr::bind_rows(ard, add), class = class(ard))
    }
    attr(ard, "tfl_twice") <- NULL
    return(dplyr::mutate(ard, output_id = report_id, analysis_id = analysis_id,
                         population_id = population, .before = 1L))
  }
  attr(ard, "tfl_twice") <- NULL
  ard <- as.data.frame(ard)
  cbind(output_id = report_id, analysis_id = analysis_id,
        population_id = population, ard, stringsAsFactors = FALSE)
}

# One report's items into one ARD: the tagged ARDs of its items (tag_ard()),
# bound as they are, never a row lost (dplyr::bind_rows(); cards::bind_ard()
# does not count output_id / analysis_id in a row's key, and drops the later
# item's rows).  The columns in the order the ARD is read in: the ids
# (output_id, analysis_id, population_id), the groups in number order
# (group1, group1_level, group2, ... -- items with different numbers of
# groups get the one order), variable, variable_level, context, stat_name,
# stat_label, stat, fmt_fun, warning, error, then any other.  The class
# card stays.  A row's key is every column but analysis_id and the
# statistic's value columns (stat, stat_label, stat_fmt, fmt_fun, fmt_fn,
# warning, error): the ids, every group and its level, variable,
# variable_level, context, stat_name, and any other column a wrapper adds
# (`pairwise`); a *_level is compared as text, NULL as missing.  Two rows
# of one item with the same key stop the program (the same ard_tabulate()
# written twice, two conditions that are the same); rows of different items with the same key, analysis_id left
# out, give a warning and are all kept.
#   ard <- bind_items(ard_dm, ard_lab)
bind_items <- function(...) {
  items <- list(...)
  if (length(items) == 1L && is.list(items[[1L]]) && !is.data.frame(items[[1L]])) {
    items <- items[[1L]]
  }
  items <- Filter(Negate(is.null), items)
  ard <- dplyr::bind_rows(items)
  if (!"analysis_id" %in% names(ard)) {
    stop("bind_items(): the ARDs have no analysis_id: tag each one with tag_ard().", call. = FALSE)
  }
  if (all(vapply(items, inherits, NA, what = "card")) && !inherits(ard, "card")) {
    class(ard) <- c("card", class(ard))
  }
  # the columns in order
  nm <- names(ard)
  ids <- intersect(c("output_id", "analysis_id", "population_id"), nm)
  gn <- sort(unique(as.integer(gsub("[^0-9]", "",
                                   grep("^group[0-9]+(_level)?$", nm, value = TRUE)))))
  groups <- intersect(as.vector(rbind(paste0("group", gn), paste0("group", gn, "_level"))), nm)
  stats <- intersect(c("variable", "variable_level", "context", "stat_name", "stat_label",
                       "stat", "fmt_fun", "warning", "error"), nm)
  ard <- ard[, c(ids, groups, stats, setdiff(nm, c(ids, groups, stats))), drop = FALSE]
  # the key of a row: values as text, a missing one (or a NULL) apart
  as_key <- function(x) {
    z <- if (is.list(x)) {
      vapply(x, function(e) if (is.null(e) || !length(e)) NA_character_ else
        paste(as.character(e), collapse = ","), "")
    } else as.character(x)
    z[is.na(z)] <- "\001NA"
    z
  }
  kc <- setdiff(names(ard), c("analysis_id", "stat", "stat_label", "stat_fmt", "fmt_fun",
                              "fmt_fn", "warning", "error"))
  key <- do.call(paste, c(lapply(ard[kc], as_key), sep = "\002"))
  aid <- as.character(ard$analysis_id)
  # what a row is called in a message: its variable and statistic
  what <- paste0(as_key(ard$variable), " ", as_key(ard$stat_name))
  what <- gsub("\001NA", "NA", what, fixed = TRUE)
  more <- function(x, n = 3L) {
    x <- unique(x)
    paste0(paste(utils::head(x, n), collapse = ", "),
           if (length(x) > n) sprintf(" and %d more", length(x) - n))
  }
  # one item: the same key twice is an error
  dup <- duplicated(paste(aid, key, sep = "\003")) | duplicated(paste(aid, key, sep = "\003"), fromLast = TRUE)
  if (any(dup)) {
    msgs <- vapply(unique(aid[dup]), function(a) {
      i <- which(dup & aid == a)
      sprintf("item %s: %d rows with the same key (%s)", a, length(i), more(what[i]))
    }, "")
    stop(sprintf(paste0("bind_items(): a statistic twice in one item -- %s.  Each statistic of an ",
                        "item is one row: remove the repeated analysis or condition."),
                 paste(msgs, collapse = "; ")), call. = FALSE)
  }
  # two items: the same key is a warning, the rows stay
  multi <- tapply(aid, key, function(a) length(unique(a)) > 1L)
  rows <- which(key %in% names(multi)[multi])
  if (length(rows)) {
    pairs <- list()
    for (k in unique(key[rows])) {
      i <- which(key == k)
      ids_k <- unique(aid[i])
      same <- length(unique(as_key(ard$stat[i]))) == 1L
      for (p in utils::combn(ids_k, 2L, simplify = FALSE)) {
        pk <- paste(p, collapse = "\003")
        pairs[[pk]] <- rbind(pairs[[pk]], data.frame(
          what = what[i[1L]], same = same, stringsAsFactors = FALSE))
      }
    }
    for (pk in names(pairs)) {
      p <- strsplit(pk, "\003", fixed = TRUE)[[1L]]
      d <- pairs[[pk]]
      warning(sprintf(
        "bind_items(): items %s and %s both have %d statistic(s) with the same key: %s (%s); all rows kept.",
        p[1L], p[2L], nrow(d), more(d$what),
        if (all(d$same)) "the same values" else "values differ in some"), call. = FALSE)
    }
  }
  ard
}

# A number as text with `digits` decimals, rounded by the study's rule
# (options(rtfreporter.rounding), set once in study_setup.R): the rule a
# table's "{x:.2f}" rounds by, so a figure prints what the table prints.
# A missing value is `na`.
#   fmt_num(0.125, 2)  # "0.13" with rounding: sas; "0.12" with r
fmt_num <- function(x, digits, na = "NE") {
  x <- as.numeric(x)
  out <- sprintf(paste0("%.", digits, "f"), rtfreporter::round_num(x, digits))
  out[is.na(x)] <- na
  out
}

# A p-value as text: <0.001, else 3 decimals by the study's rounding
fmt_pvalue <- function(x, na = NA_character_) {
  x <- as.numeric(x)
  ifelse(!is.na(x) & x < 0.001, "<0.001", fmt_num(x, 3L, na = na))
}

# A statistic that needs `n` values: missing (NA) for fewer non-missing
# values, never an error or a NaN (the statistics catalog's `min_n`,
# SR1167).  What the study's tfl_stats lists it for.  `...`: the
# statistic's own arguments (a limit's conf.level).
#   se = tfl_min_n(function(x) stats::sd(x) / sqrt(length(x)), 2L)
tfl_min_n <- function(f, n) {
  force(f)
  force(n)
  function(x, ...) if (sum(!is.na(x)) < n) NA_real_ else f(x, ...)
}

# An ARD method that needs `min_n` values in a group (the methods catalog's
# `min_n`, SR1167: a mean's CI, a one-sample test).  A group (a level of
# `by`, or of the levels together) with fewer non-missing values of a
# variable than that is not sent to `fn`, which would stop on it: its rows
# are the ones `fn` gives any group (the same statistics), all missing, with
# no error.  The groups with enough values are `fn`'s as they are.  `by` and
# `variables` are selected as cards selects them; the rest is `fn`'s.
#   data |> tfl_ard_min_n(cardx::ard_continuous_ci, min_n = 2L, by = TRT01A, variables = CHG)
tfl_ard_min_n <- function(data, fn, min_n, by = NULL, variables = NULL, ...) {
  pick <- function(q) names(tidyselect::eval_select(q, data))
  by <- pick(rlang::enquo(by))
  vars <- pick(rlang::enquo(variables))
  run <- function(d, v) {
    if (length(by)) rlang::inject(fn(d, by = !!by, variables = !!v, ...)) else
      rlang::inject(fn(d, variables = !!v, ...))
  }
  key <- function(d, cols) {
    if (!length(cols)) return(rep("", nrow(d)))
    do.call(paste, c(lapply(cols, function(b) as.character(d[[b]])), sep = "\r"))
  }
  # every group: the levels of `by` together, the first the outermost
  levs <- lapply(by, function(b) {
    x <- data[[b]]
    if (is.factor(x)) levels(x) else sort(unique(x[!is.na(x)]))
  })
  groups <- if (length(by)) {
    g <- do.call(expand.grid, c(rev(stats::setNames(levs, by)), list(stringsAsFactors = FALSE)))
    g[by]
  } else structure(list(), row.names = 1L, class = "data.frame")
  gkey <- key(groups, by)
  rkey <- key(data, by)
  one <- function(v) {
    # no group at all (no records, `by` not a factor): an ARD with no rows
    # (the method itself stops on a data of no rows)
    if (!length(gkey)) {
      e <- data.frame(variable = character(), stat_name = character())
      e$stat <- list()
      e <- dplyr::as_tibble(e)
      class(e) <- c("card", class(e))
      return(e)
    }
    n <- vapply(gkey, function(k) sum(rkey == k & !is.na(data[[v]])), 1L)
    ok <- n >= min_n
    real <- if (any(ok)) {
      d <- data[rkey %in% gkey[ok], , drop = FALSE]
      for (b in by) if (is.factor(d[[b]])) d[[b]] <- droplevels(d[[b]])
      run(d, v)
    }
    if (all(ok)) return(real)
    # the rows `fn` gives a group, from made-up values of one group, twice
    # (min_n values, then one more of another size): a statistic that is the
    # same both times (method, alternative, conf.level, mu: the call's own,
    # not the data's) stays; the data's (estimate, p.value, parameter ...)
    # are missing
    made <- function(k, scale) {
      d0 <- data[rep(if (nrow(data)) 1L else NA_integer_, k), , drop = FALSE]
      for (b in by) {
        x <- rep(groups[[b]][1L], k)
        d0[[b]] <- if (is.factor(data[[b]])) factor(x) else x
      }
      d0[[v]] <- scale * as.numeric(seq_len(k))
      run(d0, v)
    }
    tmpl <- made(min_n, 1)
    again <- made(min_n + 1L, 3)
    na_of <- function(x) if (is.character(x)) NA_character_ else if (is.logical(x)) NA else NA_real_
    own <- vapply(seq_len(nrow(tmpl)), function(i) {
      j <- match(tmpl$stat_name[i], again$stat_name)
      !is.na(j) && identical(tmpl$stat[[i]], again$stat[[j]])
    }, NA)
    tmpl$stat[!own] <- lapply(tmpl$stat[!own], na_of)
    for (col in intersect(c("error", "warning"), names(tmpl))) tmpl[[col]] <- rep(list(NULL), nrow(tmpl))
    small <- lapply(which(!ok), function(i) {
      t <- tmpl
      for (j in seq_along(by)) {
        col <- paste0("group", j, "_level")
        if (col %in% names(t)) t[[col]] <- rep(list(groups[[by[j]]][i]), nrow(t))
      }
      t
    })
    out <- dplyr::bind_rows(c(list(real), small))
    if (length(by)) {
      k <- key(stats::setNames(lapply(seq_along(by), function(j) {
        vapply(out[[paste0("group", j, "_level")]], function(x) as.character(x[[1L]]), "")
      }), by), by)
      out <- out[order(match(k, gkey), seq_len(nrow(out)), na.last = FALSE), ]
    }
    class(out) <- class(tmpl)
    out
  }
  if (!length(vars)) return(run(data, NULL))
  parts <- lapply(vars, one)
  out <- dplyr::bind_rows(parts)
  class(out) <- class(parts[[1L]])
  out
}

# The formats after the call, for what takes no fmt_fun (cardx's tests and
# models, a study's own functions, code, ard_stack()'s own rows): by
# statistic (mean) or variable and statistic ("AGE:sd"); the rows of the
# variables `skip` have theirs already.  A list of ARDs
# (cards::ard_pairwise(), one per pair of groups) becomes one, each row
# keeping its ARD's name as `pairwise`.
fmt_ard <- function(ard, formats = list(), skip = character()) {
  if (is.list(ard) && !is.data.frame(ard)) {
    ard <- dplyr::bind_rows(ard, .id = "pairwise")
  }
  if (!inherits(ard, "card")) return(ard)
  f <- formats[order(grepl(":", names(formats), fixed = TRUE))]
  for (k in names(f)) {
    s <- sub("^.*:", "", k)
    v <- if (grepl(":", k, fixed = TRUE)) sub(":.*$", "", k)
    rows <- ard$stat_name == s & (is.null(v) | ard$variable %in% v) &
      !ard$variable %in% skip
    if (!any(rows)) next
    ard <- cards::update_ard_fmt_fun(
      ard, variables = dplyr::all_of(unique(ard$variable[rows])),
      stat_names = s, fmt_fun = f[[k]])
  }
  # a statistic that is text (a test's method, a reference level) stays
  # text: cardx gives some of them a number of decimals
  # (ard_survival_survfit_diff()'s method and its factor reference_level)
  txt <- vapply(ard$stat, function(x) is.character(x) || is.factor(x), NA)
  if (any(txt)) ard$fmt_fun[txt] <- list(as.character)
  cards::apply_fmt_fun(ard)
}

# Only the statistics asked for, of a method that gives more (a list of
# ARDs: each of them)
keep_stats <- function(ard, stats) {
  if (is.list(ard) && !is.data.frame(ard)) return(lapply(ard, keep_stats, stats))
  ard[ard$stat_name %in% stats, , drop = FALSE]
}

# cardx::ard_regression() for a model fitted to a part of the data (a
# subgroup): a factor term (or a text one, which R makes a factor of the
# values it finds) takes its first level as the reference.  If the part has no
# usable record of that reference (the rows with no missing value in the
# formula), R would take the next level, and its ratios would read as ratios
# against the reference.  So the row is the ARD of a model with no estimate: the
# n_obs of each level (and n_event for a Surv()), and a message naming the part
# `.row`.  The reference is the first level of the term in `.all`, the data
# before the part was cut (else in `data`); a text term's is its first value
# in sorted order.  Each plain factor or text term (not one in strata() or
# cluster()) is checked on its own: a term whose reference has no usable record
# (or no event) has no estimate in its rows, a message names it, the other terms
# keep theirs; a numeric term has no reference.  An arm with no event has no
# estimate either (a ratio of 0 or infinity).  A model of no usable record
# stops in coxph(): its answer is n = 0.  Any other model is cardx's as it is.
# `.pairs`, a reference level: three groups or more in the group term give a
# model of each other group with it (the reference's row once), not one of all.
#   data |> ard_regression_checked(.row = c(subgroup = "SEX"), .all = adtte, formula = ..., ...)
ard_regression_checked <- function(data, formula, ..., .row = NULL, .all = data, .pairs = NULL) {
  if (inherits(formula, "formula") && "Surv" %in% all.names(formula[[2L]])) {
    apart_subjects(data, formula, "The hazard ratio", names(substitute(list(...))), .pairs)
  }
  # (.pairs, the reference level of the group term: with three groups or more
  # one model of each other group and the reference, the reference's row once)
  if (length(.pairs)) {
    by <- Find(function(v) v %in% names(data) && (is.factor(data[[v]]) || is.character(data[[v]])),
               attr(stats::terms(formula), "term.labels"))
    g <- if (length(by)) as.character(data[[by]])
    others <- if (length(by) && .pairs %in% g) setdiff(unique(g[!is.na(g)]), .pairs)
    if (length(others) > 1L) {
      if (is.factor(data[[by]])) others <- intersect(levels(data[[by]]), others) else others <- sort(others)
      data[[by]] <- stats::relevel(factor(data[[by]]), ref = .pairs)
      parts <- lapply(others, function(o) {
        d <- droplevels(data[g %in% c(.pairs, o), , drop = FALSE])
        ard_regression_checked(d, formula, ..., .row = .row, .all = d)
      })
      for (k in seq_along(parts)[-1L]) {
        again <- parts[[k]]$variable %in% by & vapply(parts[[k]]$variable_level, function(v) identical(as.character(v[[1L]]), .pairs), NA)
        parts[[k]] <- parts[[k]][!again, , drop = FALSE]
      }
      return(do.call(cards::bind_ard, c(parts, list(.distinct = FALSE, .quiet = TRUE))))
    }
  }
  fit <- function() cardx::ard_regression(data, formula = formula, ...)
  # (the plain terms only: strata(X), cluster(X), I(..) and the like are no arm)
  cand <- attr(stats::terms(formula), "term.labels")
  cand <- cand[cand %in% names(data) & vapply(cand, function(v) is.factor(data[[v]]) || is.character(data[[v]]), NA)]
  mf <- tryCatch(stats::model.frame(formula, data = data), error = function(e) NULL)
  if (is.null(mf)) return(fit())
  where <- if (length(.row)) paste0(" (", paste(names(.row), .row, sep = " = ", collapse = ", "), ")") else ""
  resp <- mf[[1L]]
  surv <- inherits(resp, "Surv")
  ev <- if (surv) as.integer(resp[, ncol(resp)])
  empty <- function(arm, lv, used, why) {
    message("A condition", where, ": ", why, "; no estimate (the n of each level only).")
    n <- if (length(lv)) vapply(lv, function(l) sum(used == l), 0L) else 0L
    ard <- dplyr::tibble(variable = arm, variable_level = as.list(if (length(lv)) lv else NA_character_),
                         context = "regression", stat_name = "n_obs", stat_label = "n_obs", stat = as.list(n))
    if (surv && length(lv)) {
      ard <- dplyr::bind_rows(ard, dplyr::mutate(ard, stat_name = "n_event", stat_label = "n_event",
        stat = as.list(vapply(lv, function(l) sum(ev[used == l] == 1L), 0L))))
    }
    ard$fmt_fun <- list(NULL); ard$warning <- list(NULL); ard$error <- list(NULL)
    class(ard) <- c("card", class(ard))
    ard
  }
  if (!length(cand)) {
    if (nrow(mf) > 0L) return(fit())
    return(empty(all.vars(formula[[3L]])[1L], character(), character(), "no usable record"))
  }
  # each factor or text term: its levels (the data before the part's), the
  # levels the model's rows have, and those with no event (a Surv())
  info <- lapply(stats::setNames(cand, cand), function(t) {
    all_t <- if (t %in% names(.all)) .all[[t]] else data[[t]]
    lv <- if (is.factor(all_t)) levels(all_t) else sort(unique(as.character(all_t[!is.na(all_t)])))
    used <- if (t %in% names(mf)) as.character(mf[[t]]) else character()
    list(lv = lv, used = used,
         none = if (surv) lv[vapply(lv, function(l) !any(ev[used == l] == 1L), NA) & lv %in% used] else character())
  })
  info <- info[vapply(info, function(i) length(i$lv) > 0L, NA)]
  if (!length(info)) return(fit())
  few <- vapply(info, function(i) length(unique(i$used)) < 2L, NA)
  # (a term with a reference that has no usable record: its ratios are against
  # another level; one with a single level in the rows has no ratio at all, as
  # SEX in the subgroup SEX = M: cardx's NA, nothing to say)
  bad0 <- names(info)[vapply(info, function(i) !i$lv[1L] %in% i$used || i$lv[1L] %in% i$none, NA)]
  bad <- setdiff(bad0, names(info)[few])
  why <- function(t) {
    i <- info[[t]]
    paste("the reference", i$lv[1L], "of", t,
          if (i$lv[1L] %in% i$none && i$lv[1L] %in% i$used) "has no event" else "has no usable record")
  }
  # (no term left that has ratios, and a reference missing: the n only)
  if (all(few) && length(bad0)) return(empty(bad0[[1L]], info[[bad0[[1L]]]]$lv, info[[bad0[[1L]]]]$used, why(bad0[[1L]])))
  # (a fit that stops for a term of one level, as glm() does: the model
  # without that term, said)
  out <- tryCatch(fit(), error = function(e) {
    if (!any(few)) stop(e)
    message("A condition", where, ": the model stops with ", paste(names(info)[few], collapse = ", "),
            " (fewer than 2 levels in its rows); fitted without it.")
    formula <<- stats::update(formula, stats::as.formula(paste(". ~ . -", paste(names(info)[few], collapse = " - "))))
    fit()
  })
  est <- c("estimate", "std.error", "statistic", "p.value", "conf.low", "conf.high")
  lev <- vapply(out$variable_level, function(x) if (length(x)) as.character(x[[1L]]) else NA_character_, "")
  # (no event in any arm: cardx leaves out the rows of the estimate, which are there, missing)
  if (surv && !any(ev == 1L)) {
    key <- paste(out$variable, lev, sep = "\r")
    one <- out[out$stat_name %in% "n_event" & !key %in% key[out$stat_name %in% "estimate"], , drop = FALSE]
    more <- lapply(c("estimate", "conf.low", "conf.high"), function(s) {
      one$stat_name <- rep(s, nrow(one))
      one$stat_label <- rep(s, nrow(one))
      one$stat <- rep(list(NA_real_), nrow(one))
      one
    })
    out <- structure(do.call(rbind, c(list(out), more)), class = class(out))
    lev <- vapply(out$variable_level, function(x) if (length(x)) as.character(x[[1L]]) else NA_character_, "")
  }
  for (t in setdiff(names(info), names(info)[few])) {
    i <- info[[t]]
    blank <- if (t %in% bad) rep(TRUE, length(lev)) else lev %in% i$none
    if (!any(blank & out$variable %in% t)) next
    message("A condition", where, ": ", if (t %in% bad) why(t) else
            paste("no event in", t, paste(i$none, collapse = ", ")), "; no estimate for ",
            if (t %in% bad) t else "that level", ".")
    out$stat[out$variable %in% t & out$stat_name %in% est & blank] <- list(NA_real_)
  }
  out
}

# The stop of a comparison (`what`) that takes the groups of `by` as different subjects, for
# the subjects `twice` of more than one of them; `way`: what the user can do
.stop_apart <- function(what, by, twice, wrong, way) {
  stop(sprintf(paste0("%s compares the groups of %s as different subjects, and %d subject%s in more than one of them (the ",
                      "first: %s), as in a crossover study: its %s.  %s"),
               what, by, length(twice), if (length(twice) == 1L) " stands" else "s stand", twice[1L], wrong, way), call. = FALSE)
}

# A comparison of the groups of the model's group term as different subjects (a Cox model's hazard
# ratio, a log-rank test): a stop when a subject stands under more than one of them (a
# crossover), as its interval and p-value would be wrong.  Not when the model has the
# subject in it (strata(USUBJID), cluster(USUBJID), a `cluster =` argument), nor for
# records from a start to a stop time (Surv(start, stop, event)), a treatment that changes in time.
# `ref`: each group is compared with this one alone, so only its subjects may not stand in
# another (two pooled groups that share subjects, each against placebo, are fine).
apart_subjects <- function(data, formula, what, dots = character(), ref = NULL) {
  id <- intersect(c("USUBJID", "SUBJID"), names(data))[1L]
  if (is.na(id) || !inherits(formula, "formula") || length(formula) != 3L || !anyDuplicated(data[[id]])) return(invisible(data))
  y <- formula[[2L]]
  if (id %in% all.vars(formula) || any(c("cluster", "id") %in% dots) || (is.call(y) && length(y) > 3L)) return(invisible(data))
  by <- Find(function(v) v %in% names(data) && (is.factor(data[[v]]) || is.character(data[[v]])),
             attr(stats::terms(formula), "term.labels"))
  if (!length(by)) return(invisible(data))
  twice <- subjects_twice(data, by)
  if (length(ref)) twice <- intersect(twice, as.character(data[[id]][as.character(data[[by]]) %in% ref]))
  if (length(twice)) {
    .stop_apart(what, by, twice, "interval and p-value would be wrong",
                "Leave the comparison out; each group's own numbers can stay.")
  }
  invisible(data)
}

# The log-rank test of the groups, or -- with `.pairs`, a reference level and
# one group or more besides it in the group term -- one test of each other
# group against it, from the records of those two groups only (the strata as
# in the model), each with its group in `variable_level` and the reference in
# `ref_level`.  No adjustment for the several tests.
#   data |> ard_survdiff_pairs(formula = Surv(AVAL, CNSR == 0) ~ TRT01P, .pairs = "Placebo")
ard_survdiff_pairs <- function(data, formula, ..., .pairs = NULL) {
  if (!nrow(data)) return(.ard_no_rows())
  apart_subjects(data, formula, "The log-rank test", names(substitute(list(...))), .pairs)
  fit <- function(d) cardx::ard_survival_survdiff(d, formula = formula, ...)
  if (!length(.pairs)) return(fit(data))
  by <- Find(function(v) v %in% names(data) && (is.factor(data[[v]]) || is.character(data[[v]])),
             attr(stats::terms(formula), "term.labels"))
  g <- if (length(by)) as.character(data[[by]])
  others <- if (length(by) && .pairs %in% g) setdiff(unique(g[!is.na(g)]), .pairs)
  # (one group or more besides the reference: the groups are named in the ARD)
  if (length(others) < 1L) return(fit(data))
  if (is.factor(data[[by]])) others <- intersect(levels(data[[by]]), others) else others <- sort(others)
  parts <- lapply(others, function(o) {
    r <- fit(droplevels(data[g %in% c(.pairs, o), , drop = FALSE]))
    r$variable_level <- rep(list(o), nrow(r))
    r$ref_level <- rep(list(.pairs), nrow(r))
    r
  })
  do.call(cards::bind_ard, c(parts, list(.distinct = FALSE, .quiet = TRUE)))
}

# The rows of a comparison of each group with the reference (the ARD of
# ard_regression_checked(.pairs =) or ard_survdiff_pairs(), the compared group
# in `variable_level`) put under the compared group's own column: the rows of
# `ref_group` dropped, and -- where the model has rows of the group variable
# `by` -- the rows of other terms (strata, covariates).  Each row is the
# group (group1 = by, group1_level = the group) and its `variable` is `name`.
# The reference has one record with no value (stat_name "none"): its cell stays
# blank and its column stays, also in a table of comparisons alone.  An ARD with
# no row goes through as it is.
#   ard |> in_group_column("TRT01P", "Placebo", "HR")
in_group_column <- function(ard, by, ref_group, name) {
  if (!is.data.frame(ard) || !nrow(ard)) return(ard)
  lv <- vapply(ard$variable_level, function(x) if (length(x)) as.character(x[[1L]]) else NA_character_, "")
  keep <- !lv %in% ref_group
  if (any(ard$variable %in% by)) keep <- keep & ard$variable %in% by
  ard <- ard[keep & !is.na(lv), , drop = FALSE]
  ard <- ard[, !startsWith(names(ard), "group_"), drop = FALSE]
  ard$group1 <- rep(by, nrow(ard))
  ard$group1_level <- ard$variable_level
  ard$variable <- rep(name, nrow(ard))
  ard$variable_level <- rep(list(NULL), nrow(ard))
  if (!nrow(ard)) return(ard)
  none <- ard[1L, , drop = FALSE]
  none$group1_level <- list(ref_group)
  none$stat_name <- "none"
  none$stat <- list(NA)
  dplyr::bind_rows(none, ard)
}

# A comparison of each group with the reference, one after the other: `fn` on the
# subjects of the two groups alone (`by` a factor, the reference first), the
# compared group in `variable_level` as in_group_column() reads it.  `compare`: the
# groups compared; not written, every other group the data have.  A group that is
# not in the data, or the reference itself, stops, naming the groups.
#   resp_sub |> ard_by_pair("TRT01P", "Placebo", fn = \(d)
#     cardx::ard_stats_fisher_test(d, by = TRT01P, variables = tfl_resp))
ard_by_pair <- function(data, by, ref_group, compare = NULL, fn) {
  # (no subject at all: the table prints its sentence)
  if (!nrow(data)) return(.ard_no_rows())
  g <- as.character(data[[by]])
  have <- if (is.factor(data[[by]])) intersect(levels(data[[by]]), g) else sort(unique(g[!is.na(g)]))
  if (!ref_group %in% have) {
    stop(sprintf("Give the control group in `ref_group`: the groups of %s in the data are %s.",
                 by, paste(have, collapse = ", ")), call. = FALSE)
  }
  others <- if (length(compare)) as.character(compare) else setdiff(have, ref_group)
  bad <- setdiff(others, setdiff(have, ref_group))
  if (length(bad)) {
    stop(sprintf("`compare` (%s) is not a group to compare with %s: the other groups of %s in the data are %s.",
                 paste(bad, collapse = ", "), ref_group, by, paste(setdiff(have, ref_group), collapse = ", ")),
         call. = FALSE)
  }
  parts <- lapply(others, function(o) {
    d <- data[g %in% c(ref_group, o), , drop = FALSE]
    d[[by]] <- factor(as.character(d[[by]]), levels = c(ref_group, o))
    r <- fn(d)
    r$variable <- rep(by, nrow(r))
    r$variable_level <- rep(list(o), nrow(r))
    r[, !grepl("^group", names(r)), drop = FALSE]
  })
  dplyr::bind_rows(parts)
}

# The records as they are when each subject has one, else a stop that says how many
# subjects have more and the first of them: a step of a data row whose record is the
# subject's one value (a best overall response).
#   adrs_sub |> tfl_check_one_record("BOR")
# adds-no-column: a step that keeps every column and adds none (the data check reads this)
tfl_check_one_record <- function(data, what = "the parameter", id = "USUBJID") {
  k <- as.character(data[[id]])
  more <- unique(k[duplicated(k)])
  if (length(more)) {
    stop(sprintf(paste0("%d subject%s more than one record of %s (the first: %s); one record a subject is needed: ",
                        "give a condition in `where` (where a subject has several treatments, one period, APERIOD == 1)."), length(more), if (length(more) == 1L) " has" else "s have",
                 what, more[1L]), call. = FALSE)
  }
  data
}

# The data as they are when every one of `values` is a value of the variable `var` (a
# level of its code list, or in the data), else a stop that names the ones there are: a
# typing mistake (`responders: [CR, Pr]`) would count nobody without a word.  `arg`: the
# report's argument the values come from.  `zero`: a known scale, the codes named by their
# long names; one of them that nobody has counts 0, no stop, when the data have another of
# the scale (in a small study nobody may have a CR).  Two things are not left unsaid then:
# the data have a category of the scale spelled another way (Pr, " PR", Partial Response):
# a stop that names both; the data have other values of no category (cPR, NON-CR/NON-PD): a
# message that they are not counted.
#   resp_sub |> tfl_check_values("AVALC", c("CR", "PR"), arg = "responders",
#                                zero = c(CR = "Complete Response", PR = "Partial Response",
#                                         SD = "Stable Disease", PD = "Progressive Disease",
#                                         NE = "Not Evaluable"))
# adds-no-column: a step that keeps every column and adds none (the data check reads this)
tfl_check_values <- function(data, var, values, arg = "values", zero = character()) {
  x <- data[[var]]
  known <- if (is.factor(x)) levels(x) else sort(unique(x[!is.na(x) & nzchar(x)]))
  # (no value at all: no record, the table prints its sentence)
  if (!length(known) && all(is.na(x) | !nzchar(as.character(x)))) return(data)
  bad <- setdiff(values, known)
  scale <- if (is.null(names(zero))) as.character(zero) else names(zero)
  words <- if (is.null(names(zero))) character() else unname(zero)
  seen <- as.character(x)
  nobody <- intersect(bad, scale)
  if (any(scale %in% seen)) bad <- setdiff(bad, scale)
  if (length(nobody)) {
    # a value of the data that is a category of the scale spelled another way: equal but for
    # capitals and blanks, or the category's long name
    key <- function(z) toupper(gsub("[[:space:]]+", "", z))
    other <- setdiff(as.character(known), scale)
    code <- vapply(other, function(v) {
      hit <- scale[key(scale) == key(v) | key(words) == key(v)]
      if (length(hit)) hit[1L] else NA_character_
    }, "")
    if (any(!is.na(code))) {
      alike <- other[!is.na(code)]
      stop(sprintf(paste0("`%s`: %s is not a value of %s, but the data have %s: a category spelled another way. ",
                          "Mend the data to the one spelling (%s), or write the value as the data have it in `%s`. ",
                          "Its values are %s."),
                   arg, paste(nobody, collapse = ", "), var, paste0("\"", alike, "\" (", code[!is.na(code)], ")", collapse = ", "),
                   paste(scale, collapse = ", "), arg, paste0("\"", known, "\"", collapse = ", ")), call. = FALSE)
    }
    rest <- other[is.na(code)]
    if (length(rest) && !length(bad)) {
      message(sprintf("`%s`: %s has no record in %s and counts 0; the values %s are no category of %s and are not counted as responders. If they are, write them in `%s`.",
                      arg, paste(nobody, collapse = ", "), var, paste(rest, collapse = ", "), paste(scale, collapse = ", "), arg))
    }
  }
  if (length(bad)) {
    stop(sprintf(paste0("`%s`: %s is not a value of %s; its values are %s. A value no subject has is named ",
                        "in the report's code list (codelists: %s)."),
                 arg, paste(bad, collapse = ", "), var, paste(known, collapse = ", "), var), call. = FALSE)
  }
  data
}

# The odds ratio of a response between two groups (`by`, the reference its first level):
# a logistic model (stats::glm()) with its Wald limits (stats::confint.default(), as SAS
# PROC LOGISTIC's odds ratio table, SR1475; cardx's regression gives profile likelihood
# limits).  A group with no responder, or responders only: no estimate (NA).  The
# statistics are `or`, `or.low` and `or.high`.
#   d |> ard_odds_ratio(by = "TRT01P", response = "tfl_resp")
ard_odds_ratio <- function(data, by, response, conf_level = 0.95) {
  est <- rep(NA_real_, 3L)
  if (all(table(data[[by]], factor(data[[response]], levels = c(FALSE, TRUE))) > 0L)) {
    fit <- stats::glm(stats::reformulate(by, response), family = stats::binomial(), data = data)
    est <- unname(exp(c(stats::coef(fit)[2L], stats::confint.default(fit, parm = 2L, level = conf_level))))
  }
  dplyr::tibble(variable = by, variable_level = list(NULL), context = "odds_ratio",
                stat_name = c("or", "or.low", "or.high"),
                stat_label = c("Odds ratio", "CI lower limit", "CI upper limit"),
                stat = as.list(est), fmt_fun = list(2L), warning = list(NULL), error = list(NULL))
}

# The smallest and the largest time of each group (the ARD of continuous
# statistics min and max of the time, in the group columns) with a mark each:
# the statistics min_c and max_c, "+" when that observation is a censoring.
# The records of a group are put in the order of the time, an event before a
# censoring at the same time (as the Kaplan-Meier estimate takes them), so the
# first and the last of them are the smallest and the largest observation: a
# censoring tied with an event at the largest time makes the largest censored,
# one tied at the smallest does not make the smallest so.  The rows' variable
# is "RANGE".  `censor` is the column of the status (0 an event).
#   ard |> range_marks(data, "TRT01P", "AVAL", "CNSR")
range_marks <- function(ard, data, by, time, censor) {
  if (!is.data.frame(ard) || !nrow(ard)) return(ard)
  lv <- vapply(ard$group1_level, function(x) if (length(x)) as.character(x[[1L]]) else NA_character_, "")
  g <- as.character(data[[by]])
  mark <- function(l, last) {
    d <- data[g %in% l & !is.na(data[[time]]), , drop = FALSE]
    if (!nrow(d)) return("")
    o <- order(d[[time]], d[[censor]] != 0)
    i <- if (last) o[length(o)] else o[1L]
    if (isTRUE(d[[censor]][i] != 0)) "+" else ""
  }
  ard$variable <- rep("RANGE", nrow(ard))
  one <- function(stat, name, last) {
    r <- ard[ard$stat_name %in% stat, , drop = FALSE]
    r$stat_name <- rep(name, nrow(r))
    r$stat_label <- rep(name, nrow(r))
    r$stat <- lapply(lv[ard$stat_name %in% stat], mark, last = last)
    if ("fmt_fun" %in% names(r)) r$fmt_fun <- rep(list(NULL), nrow(r))
    if ("fmt_fn" %in% names(r)) r$fmt_fn <- rep(list(NULL), nrow(r))
    r
  }
  out <- rbind(ard, one("min", "min_c", FALSE), one("max", "max_c", TRUE))
  class(out) <- class(ard)
  out
}

# The rows of a group no record fell in dropped: a group a code list
# names that the data does not have (the baseline visit in the change's
# records, whose level the code list put back) has N = 0 and nothing else;
# its cells stay empty instead of printing 0.  The groups are the ARD's
# group columns together.
#   ard_summary(...) |> drop_empty_groups()
drop_empty_groups <- function(ard) {
  if (is.list(ard) && !is.data.frame(ard)) return(lapply(ard, drop_empty_groups))
  gl <- grep("^group[0-9]+_level$", names(ard), value = TRUE)
  if (!length(gl) || !"stat_name" %in% names(ard)) return(ard)
  key <- do.call(paste, c(lapply(ard[gl], function(v) vapply(v, function(x)
    if (is.null(x) || length(x) == 0L) "" else as.character(x)[1L], "")), sep = "\r"))
  n0 <- ard$stat_name == "N" & vapply(ard$stat, function(x) {
    if (!length(x)) return(FALSE)
    v <- suppressWarnings(as.numeric(x[[1L]]))
    length(v) == 1L && !is.na(v) && v == 0
  }, NA)
  empty <- unique(key[n0])
  ard[!key %in% empty, , drop = FALSE]
}

# The values of a group variable of an ARD (the pages of a table by a
# subject variable) in their order: the factor's levels the ARD holds
# (a code list's order, a last Missing page), else as the rows come.
#   page_levels(ard, "SEX")
#   page_levels(ard, "SEX", labels = c(F = "Female", M = "Male"))   # the pages as the table names them
page_levels <- function(ard, var, labels = NULL) {
  gk <- grep("^group[0-9]+$", names(ard), value = TRUE)
  out <- character()
  for (g in gk) {
    on <- which(as.character(ard[[g]]) %in% var)
    if (!length(on)) next
    lv <- ard[[paste0(g, "_level")]][on]
    f <- Find(is.factor, lv)
    out <- c(out, if (!is.null(f)) levels(f) else unique(vapply(lv, function(x) as.character(x[[1L]]), "")))
  }
  out <- unique(out[!is.na(out)])
  # (the table's pages carry the labels of the code list: the order names them so)
  if (is.character(labels) && !is.null(names(labels))) {
    hit <- out %in% names(labels)
    out[hit] <- unname(labels[out[hit]])
  }
  out
}

# The kinds of rows an ARD has that ard_risk_diff() and keep_min_pct() read
# (SR1019, SR1021): the nested counts of a hierarchy (context "hierarchical"
# or "hierarchical_worst") and the counts of method `subjects` (context
# "tabulate_value": a condition's n, N, p; the by variable's own counts,
# context "tabulate", are the groups' N, not a row of it).
.row_kinds <- function(ard) {
  ctx <- as.character(ard$context)
  subj <- ctx %in% "tabulate_value"
  list(hierarchical = ctx %in% c("hierarchical", "hierarchical_worst"), subjects = subj,
       contexts = unique(ctx))
}

# (`met_in`: "any", "all", "total", or the name of a group of the by
# variable -- then only that group's column is looked at)
.met_columns <- function(met_in, column) {
  if (met_in == "total") column == ""
  else if (met_in %in% c("any", "all")) rep(TRUE, length(column))
  else column == paste0(met_in, "\r")
}
.met_group_check <- function(met_in, column) {
  if (met_in %in% c("any", "all", "total") || !length(column) ||
      any(column == paste0(met_in, "\r"))) return(invisible())
  have <- unique(column[column != ""])
  stop("keep_min_pct(): met_in = \"", met_in, "\" is not a group of the by variable",
       if (length(have)) paste0(" (", paste(gsub("\r", " / ", sub("\r$", "", have)), collapse = ", "), ")"),
       "; use any, all, total or a group's name.", call. = FALSE)
}
# The rows of an ARD that keep_min_pct() leaves, as to its `subjects` rows
# (context "tabulate_value"): a condition (its variable) stays when its
# percentage reaches `pct` in "any" column, "all" of them, or the "total"
# column alone -- the rule of the nested counts' terms.  Every other row
# stays.  Returns a logical vector, one for each row of `ard`.
.subjects_rows_kept <- function(ard, pct, met_in, one) {
  sub <- ard$context %in% "tabulate_value"
  gk <- grep("^group[0-9]+$", names(ard), value = TRUE)
  column <- rep("", nrow(ard))
  for (k in gk) {
    lv <- one(ard[[paste0(k, "_level")]])
    column <- ifelse(is.na(ard[[k]]), column, paste0(column, lv, "\r"))
  }
  row <- paste(as.character(ard$variable), one(ard$variable_level), sep = "\r")
  at <- sub & ard$stat_name %in% "p"
  p <- vapply(ard$stat, function(s) if (length(s)) suppressWarnings(as.numeric(s[[1L]])) else NA_real_, 0)
  if (met_in == "total" && any(at) && !any(at & column == "")) {
    stop("keep_min_pct(): met_in = \"total\" needs the Total column, and the ARD's `subjects` rows have none: ",
         "put the Total into the ARD (the template's total: true), or use met_in = \"any\".",
         call. = FALSE)
  }
  .met_group_check(met_in, column[at])
  pass <- vapply(split(seq_along(p)[at], row[at]), function(i) {
    v <- p[i][.met_columns(met_in, column[i])]
    v <- v[!is.na(v)]
    if (!length(v)) return(FALSE)
    if (met_in == "all") all(v >= pct / 100) else any(v >= pct / 100)
  }, NA)
  !sub | row %in% names(pass)[pass]
}

# A row's path (the levels it sits under, then its own), its depth (how many
# of the hierarchy's variables, itself included) and its column (the levels of
# all its by groups; none: the Total column).  `vars`: the hierarchy's
# variables; `page`: a page variable's group, which the path says too (each
# page is a table of its own, a term is judged within it); `split_by`: rows
# whose last by group is the worst level, not a column.
.term_paths <- function(ard, gk, vars, page, split_by, one) {
  g <- lapply(gk, function(k) as.character(ard[[k]]))
  gl <- lapply(gk, function(k) one(ard[[paste0(k, "_level")]]))
  path <- rep("", nrow(ard))
  depth <- integer(nrow(ard))
  outside <- rep("", nrow(ard))
  for (k in seq_along(gk)) {
    above <- g[[k]] %in% vars
    pg <- g[[k]] %in% page
    path[above | pg] <- paste0(path[above | pg], gl[[k]][above | pg], "\r")
    depth <- depth + above
    by <- !is.na(g[[k]]) & !above & !pg
    outside[by] <- paste0(outside[by], gl[[k]][by], "\r")
  }
  column <- outside
  column[split_by] <- sub("[^\r]*\r$", "", outside[split_by])
  list(path = paste0(path, one(ard$variable_level)), depth = depth + 1L, column = column)
}

# The terms of a nested count (cards::ard_stack_hierarchical()) that `pct`
# % of subjects or more have, the other terms' rows dropped: in `met_in`
# "any" column (each arm, and the Total column when the ARD has one),
# "all" of them, the "total" column alone (an ARD with no Total column
# stops), or one group's column (`met_in` the group's name; a name that is
# no group stops; "any", "all" and "total" are the words, not groups).
# The last level's rows (the PT) stand on their own percentage;
# a level above it (the SOC) stays when a term below it does.  The overall
# row and the by variable's counts stay.  (cards::filter_ard_hierarchical()
# drops the Total column's rows.)  A count split by the worst level
# (ard_hierarchical_worst()): a term's percentage in a column is the sum of
# its levels'.  The rows of the `subjects` method (a condition's n, N, p)
# stay on the same rule: a condition stays when its percentage reaches
# `pct` in "any" column, "all" of them or the "total" column.
#   ard |> keep_min_pct(5)
#   ard |> keep_min_pct(10, "all")
#   ard |> keep_min_pct(10, "Drug X")
keep_min_pct <- function(ard, pct, met_in = "any", page = NULL) {
  # ("any", "all", "total", or a group's name: only that column)
  if (!is.character(met_in) || length(met_in) != 1L || is.na(met_in)) {
    stop("keep_min_pct(): met_in is any, all, total or the name of a group of the by variable.", call. = FALSE)
  }
  # (a page variable's own rows, the group counts a hierarchical stack gives
  # for each by variable: left out, the page's N is the BIGN rows')
  if (length(page)) ard <- ard[!as.character(ard$variable) %in% page, , drop = FALSE]
  kinds <- .row_kinds(ard)
  one <- function(x) vapply(x, function(v)
    if (length(v) && !is.na(v[[1L]])) as.character(v[[1L]]) else NA_character_, "")
  # (the subjects rows: a condition's row stays on the same rule, SR1020)
  if (any(kinds$subjects)) {
    ard <- ard[.subjects_rows_kept(ard, pct, met_in, one), , drop = FALSE]
  }
  # (rows of a count with the number of events: the group MEASURE, after
  # the by groups, splits them like the worst level)
  measured <- Reduce(`|`, lapply(grep("^group[0-9]+$", names(ard), value = TRUE),
                                  function(k) as.character(ard[[k]]) %in% "MEASURE"), FALSE)
  split_by <- ard$context %in% "hierarchical_worst" | measured
  term <- (ard$context %in% c("hierarchical", "hierarchical_count") | split_by) &
    !startsWith(as.character(ard$variable), "..")
  vars <- unique(as.character(ard$variable[term]))
  if (!any(term)) return(ard)
  gk <- grep("^group[0-9]+$", names(ard), value = TRUE)
  tp <- .term_paths(ard, gk, vars, page, split_by, one)
  path <- tp$path
  depth <- tp$depth
  column <- tp$column
  n <- length(vars)
  p <- vapply(ard$stat, function(s) if (length(s)) suppressWarnings(as.numeric(s[[1L]])) else NA_real_, 0)
  at <- term & ard$stat_name %in% "p" & !is.na(p)
  if (met_in == "total" && any(at) && !any(at & column == "")) {
    stop("keep_min_pct(): met_in = \"total\" needs the Total column, and the ARD has none: ",
         "add the Total column (ard_stack_hierarchical(overall = TRUE)), or use met_in = \"any\".",
         call. = FALSE)
  }
  # (the last level: its own percentage in each column, a split row's levels
  # summed)
  own <- at & depth == n
  cell <- paste0(path, "\n", column)
  pc <- vapply(split(p[own], cell[own]), function(x) if (length(x) > 1L) round(sum(x), 12L) else x, 0)
  pc_path <- sub("\n[^\n]*$", "", names(pc))
  pc_col <- sub("^[^\n]*\n", "", names(pc))
  .met_group_check(met_in, pc_col)
  pass <- vapply(split(seq_along(pc), pc_path), function(i) {
    v <- pc[i][.met_columns(met_in, pc_col[i])]
    if (!length(v)) return(FALSE)
    if (met_in == "all") all(v >= pct / 100) else any(v >= pct / 100)
  }, NA)
  kept <- names(pass)[pass]
  # (a level above: when a term below it stays)
  up <- unique(path[term & depth < n])
  kept <- c(kept, up[vapply(up, function(u) any(startsWith(kept, paste0(u, "\r"))), NA)])
  ard[!term | path %in% kept, , drop = FALSE]
}

# The terms of a nested count whose risk difference reaches `min_diff` (percentage
# points, signed: the group compared minus `ref_group`) in at least one of the
# comparisons (`compare`: the groups compared with the control group, as in
# ard_risk_diff(); not written: every other group), the other terms' rows
# dropped.  Rows stay by the rules of keep_min_pct(): the last level's rows
# stand on their own difference, a level above it stays when a term below it
# does, the overall row and the by variable's counts stay; the Total
# column's rows follow their term.  A term with no estimate (a group with no
# subject) is cut.  The difference is compared as computed (proportions, to
# 1e-9), not as printed.  `ref_group` is needed.  Put it after keep_min_pct()
# to ask for both.
#   ard |> keep_min_pct(5) |> keep_min_diff(10, "Placebo")
keep_min_diff <- function(ard, min_diff, ref_group = NULL, compare = NULL, page = NULL) {
  if (!length(ref_group) || is.na(ref_group[[1L]]) || !nzchar(ref_group[[1L]])) {
    stop("keep_min_diff(): the difference is taken from a control group; write it in `ref_group`.", call. = FALSE)
  }
  min_diff <- suppressWarnings(as.numeric(min_diff))
  if (length(min_diff) != 1L || is.na(min_diff)) {
    stop("keep_min_diff(): `min_diff` is a number, the difference in percentage points.", call. = FALSE)
  }
  one <- function(x) vapply(x, function(v)
    if (length(v) && !is.na(v[[1L]])) as.character(v[[1L]]) else NA_character_, "")
  term <- ard$context %in% "hierarchical" & !startsWith(as.character(ard$variable), "..")
  if (!any(term)) return(ard)
  d <- ard_risk_diff(ard, ref_group, compare, page = page)
  d <- d[d$stat_name %in% "estimate" & d$context %in% "diff_hierarchical", , drop = FALSE]
  if (!nrow(d)) return(ard[!term, , drop = FALSE])
  vars <- unique(as.character(ard$variable[term]))
  n <- length(vars)
  gk <- grep("^group[0-9]+$", names(ard), value = TRUE)
  tp <- .term_paths(ard, gk, vars, page, rep(FALSE, nrow(ard)), one)
  dk <- grep("^group[0-9]+$", names(d), value = TRUE)
  dp <- .term_paths(d, dk, vars, page, rep(FALSE, nrow(d)), one)
  est <- vapply(d$stat, function(s) if (length(s)) suppressWarnings(as.numeric(s[[1L]])) else NA_real_, 0)
  own <- !startsWith(as.character(d$variable), "..") & dp$depth == n & !is.na(est)
  hit <- own & est >= min_diff / 100 - 1e-9
  kept <- unique(dp$path[hit])
  up <- unique(tp$path[term & tp$depth < n])
  kept <- c(kept, up[vapply(up, function(u) any(startsWith(kept, paste0(u, "\r"))), NA)])
  ard[!term | tp$path %in% kept, , drop = FALSE]
}

# An ARD's columns in their code lists' order: the rows of a listed
# variable (as `variable` or a group) get its list's levels (as the ARD has
# them, the codes: codelist_codes(), what set_levels() gives the data).  For
# what does not keep its data's factor order -- cardx's survfit makes the
# arms' factor again, in alphabetical order.
# Values and rows are as they were; a value the list does not have stays.
#   relevel_ard(ard, TRT01A = cl_trt01a)
relevel_ard <- function(ard, ...) {
  if (is.list(ard) && !is.data.frame(ard)) return(lapply(ard, relevel_ard, ...))
  lists <- list(...)
  cols <- c("variable", grep("^group[0-9]+$", names(ard), value = TRUE))
  for (k in cols) {
    kl <- if (k == "variable") "variable_level" else paste0(k, "_level")
    if (!kl %in% names(ard)) next
    for (v in intersect(names(lists), unique(ard[[k]]))) {
      levs <- codelist_codes(lists[[v]])
      on <- which(ard[[k]] %in% v)
      ard[[kl]][on] <- lapply(ard[[kl]][on], function(x) {
        if (length(x) != 1L || is.na(x) || !as.character(x) %in% levs) return(x)
        factor(as.character(x), levels = levs)
      })
    }
  }
  ard
}

# A summary or a count (`fn`: cards::ard_summary, ard_tabulate,
# ard_tabulate_value, ard_missing), and the ARD of no records: cards stops
# on some data with none (a factor with no level, a column all missing).
# With records, `fn` as it is.  With none: the rows known before the
# records -- a `by` and a variable with levels (a code list's factor, a
# subject flag), a numeric variable (its summary) -- as `fn` gives them, so a
# count is 0 with its N and a summary's N 0, its other statistics missing
# (NA, not NaN); a variable whose values only the records give (text, a
# factor with no level) has no row; a `by` like that, no row at all.
# cardx::ard_survival_survfit (Kaplan-Meier, its groups in `variables`) the
# same way: its ARD, and none when survival has no record to fit.
#   adlb_sub |> ard_or_none(cards::ard_tabulate, by = TRT01A, variables = BNRIND)
ard_or_none <- function(data, fn, by = NULL, variables = NULL, ...) {
  pick <- function(q) names(tidyselect::eval_select(q, data))
  # (cardx's survfit: its data are `x`, it has no `by`)
  fit <- "x" %in% names(formals(fn))[1L]
  if (fit) return(if (nrow(data)) rlang::inject(fn(data, variables = {{ variables }}, ...)) else .ard_no_rows())
  if (nrow(data)) {
    ard <- rlang::inject(fn(data, by = {{ by }}, variables = {{ variables }}, ...))
    # (the subjects that stand under several values of the variable: tag_ard() keeps
    # them for the headings' N, BIGN, and bign_values() stops a Total)
    attr(ard, "tfl_twice") <- subjects_twice(data, pick(rlang::enquo(variables)))
    # (and those of two groups of a count of subjects: ard_risk_diff())
    if (identical(fn, cards::ard_tabulate_value)) ard <- .mark_apart(ard, data, pick(rlang::enquo(by)))
    return(ard)
  }
  by <- pick(rlang::enquo(by))
  vars <- pick(rlang::enquo(variables))
  known <- function(v) {
    x <- data[[v]]
    (is.factor(x) && length(levels(x))) || is.logical(x)
  }
  vars <- vars[vapply(vars, function(v) known(v) || (is.numeric(data[[v]]) &&
                                                      !is.factor(data[[v]])), NA)]
  if (!all(vapply(by, known, NA)) || !length(vars)) {
    return(.ard_no_rows(length(by)))
  }
  ard <- if (length(by)) fn(data, by = dplyr::all_of(by), variables = dplyr::all_of(vars), ...) else
    fn(data, variables = dplyr::all_of(vars), ...)
  # (cards' NaN of a mean of nothing: missing)
  nan <- vapply(ard$stat, function(s) length(s) == 1L && is.double(s) && is.nan(s), NA)
  ard$stat[nan] <- list(NA_real_)
  ard
}

# An ARD in which a group the data has no record of is not an error: cardx's
# interval of a rate stops on 0 of 0 (binom.test), and cards keeps that as an
# error in the rows of that group.  Those rows get no value (NA, the table
# prints a missing one) and no error; a group with records keeps its errors.
#   .ard_rate |> empty_arms_na(resp_sub, "TRT01P")
empty_arms_na <- function(ard, data, by) {
  if (!"error" %in% names(ard)) return(ard)
  bad <- which(vapply(ard$error, length, 1L) > 0L)
  for (k in seq_along(by)) {
    g <- paste0("group", k)
    if (!g %in% names(ard) || !by[k] %in% names(data)) next
    have <- unique(as.character(data[[by[k]]]))
    lv <- paste0(g, "_level")
    hit <- bad[ard[[g]][bad] %in% by[k] &
               !vapply(ard[[lv]][bad], function(x) as.character(x)[1L] %in% have, NA)]
    if (!length(hit)) next
    ard$stat[hit] <- list(NA_real_)
    ard$error[hit] <- list(NULL)
  }
  ard
}

# An ARD of no row with a card's columns and those of `groups` groups, which
# the steps after it read
.ard_no_rows <- function(groups = 1L) {
  e <- cards::ard_tabulate(data.frame(.x = factor("a")), variables = ".x")[0L, ]
  g <- list()
  for (i in seq_len(groups)) {
    g[[paste0("group", i)]] <- character()
    g[[paste0("group", i, "_level")]] <- list()
  }
  if (length(g)) {
    e <- dplyr::bind_cols(dplyr::as_tibble(g), e)
    class(e) <- c("card", setdiff(class(e), "card"))
  }
  e
}

# cards::ard_stack_hierarchical(), and the ARD of no records: cards stops
# on data with none ("all missing"), and a table of zero events is common.
# With none: the overall row (when over_variables = TRUE) n = 0 and p = 0
# with each group's N, and the by variable's counts (a header's N) -- no
# SOC / PT rows.  The same arguments as cards::ard_stack_hierarchical().
# (A nested count split by a graded column's worst level is the program's
# own call of ard_hierarchical_worst(), below.)
# The any row (over_variables = TRUE) counts a subject whose record has no
# term (a missing SOC or PT): cards leaves such a record out of the whole
# stack, so the any row is made again from the data with "(no term)" for a
# missing term, and replaces the first's; its events (`events =`) the same way.
# The SOC and PT rows stay as cards gave them.
.any_row_with_no_term <- function(ard, data, cl, env, ...) {
  data <- .no_term_filled(data, cl, env)
  if (is.null(data)) return(ard)
  .any_row_of(ard, cards::ard_stack_hierarchical(data, ...))
}

# The records that have every term of a nested count's call `cl`: those cards counts
.with_terms <- function(data, cl, env) {
  vars <- tryCatch(names(tidyselect::eval_select(cl$variables, data, env = env)),
                   error = function(e) character())
  structure(Reduce(`&`, lapply(vars, function(v) !is.na(data[[v]])), rep(TRUE, nrow(data))), vars = vars)
}

# The records with "(no term)" for a missing term; NULL when none is missing, or the
# table has no any row
.no_term_filled <- function(data, cl, env) {
  if (!isTRUE(tryCatch(eval(cl$over_variables, env), error = function(e) FALSE))) return(NULL)
  has <- .with_terms(data, cl, env)
  if (all(has)) return(NULL)
  vars <- attr(has, "vars")
  for (v in vars) {
    x <- data[[v]]
    if (is.factor(x)) x <- factor(x, levels = c(levels(x), "(no term)"))
    x[is.na(x)] <- "(no term)"
    data[[v]] <- x
  }
  data
}

# `ard` with the any row's statistics of `all`, the ARD of all the records (its any rows
# as they are when the two have not the same groups)
.any_row_of <- function(ard, all) {
  ov <- ard$variable %in% "..ard_hierarchical_overall.."
  ov2 <- all$variable %in% "..ard_hierarchical_overall.."
  same <- function(col) is.null(ard[[col]]) || identical(as.character(unlist(ard[[col]][ov])),
                                                          as.character(unlist(all[[col]][ov2])))
  if (sum(ov) != sum(ov2) || !identical(ard$stat_name[ov], all$stat_name[ov2]) ||
      !all(vapply(c("group1_level", "group2_level"), same, NA))) {
    at <- if (any(ov)) which(ov)[1L] else nrow(ard) + 1L
    i <- seq_len(nrow(ard))
    out <- dplyr::bind_rows(ard[i < at & !ov, , drop = FALSE], all[ov2, , drop = FALSE], ard[i >= at & !ov, , drop = FALSE])
    return(structure(out[intersect(names(ard), names(out))], class = class(ard)))
  }
  ard$stat[ov] <- all$stat[ov2]
  ard
}

ard_hierarchical_or_none <- function(data, ..., events = NULL) {
  if (nrow(data)) {
    # a group (an arm) the records have none of: cards counts the groups of
    # the data, so the arm would have no column.  The denominator's groups
    # are added to the data's as levels no record has: the group's N, and
    # 0 events.
    cl <- match.call()
    den <- tryCatch(eval(cl$denominator, parent.frame()), error = function(e) NULL)
    if (is.data.frame(den)) {
      for (v in intersect(all.vars(cl$by), intersect(names(data), names(den)))) {
        # (cards counts the records with every term: an arm with none of them is one, too)
        lack <- setdiff(as.character(unique(den[[v]][!is.na(den[[v]])])),
                        c(as.character(data[[v]][.with_terms(data, cl, parent.frame())]), if (is.factor(data[[v]])) levels(data[[v]])))
        if (length(lack)) {
          lv <- if (is.factor(data[[v]])) levels(data[[v]]) else sort(unique(data[[v]]))
          # (in the denominator's order: the groups' order)
          all <- if (is.factor(den[[v]])) levels(den[[v]]) else sort(unique(den[[v]]))
          data[[v]] <- factor(data[[v]], levels = c(all[all %in% c(lv, lack)], setdiff(lv, all)))
        }
      }
    }
    cl0 <- match.call()
    env0 <- parent.frame()
    # (no record has every term: the any row alone, over the ARD of no records)
    ard <- if (any(.with_terms(data, cl0, env0)) || is.null(.no_term_filled(data, cl0, env0))) {
      cards::ard_stack_hierarchical(data, ...)
    } else {
      e0 <- new.env(parent = env0)
      e0$.no_rows <- data[0L, , drop = FALSE]
      none <- cl0
      none$data <- quote(.no_rows)
      none$events <- NULL
      eval(none, e0)
    }
    ard <- .any_row_with_no_term(ard, data, cl0, env0, ...)
    if (!is.null(events)) ard <- .with_events(ard, data, cl0, env0, events)
    return(.mark_apart(ard, if (all(all.vars(cl0$by) %in% names(den))) den else data, all.vars(cl0$by)))
  }
  cl <- match.call()
  env <- parent.frame()
  den <- eval(cl$denominator, env)
  if (!is.data.frame(den) || !nrow(den)) {
    stop("ard_hierarchical_or_none(): no records, and no `denominator` data to count ",
         "the groups' N from.", call. = FALSE)
  }
  over <- isTRUE(eval(cl$over_variables, env))
  by <- all.vars(cl$by)
  # a stand-in record of the denominator for each group gives the ARD its
  # shape (every group's N)
  stand_in <- .stand_in_subjects(den, by)
  for (v in all.vars(cl$variables)) stand_in[[v]] <- "(none)"
  e <- new.env(parent = env)
  e$.stand_in <- stand_in
  cl[[1L]] <- quote(cards::ard_stack_hierarchical)
  cl$data <- quote(.stand_in)
  cl$over_variables <- TRUE
  cl$events <- NULL
  ard <- eval(cl, e)
  keep <- (over & ard$variable %in% "..ard_hierarchical_overall..") | ard$variable %in% by
  ard <- ard[keep, , drop = FALSE]
  ov <- ard$variable %in% "..ard_hierarchical_overall.."
  ard$stat[ov & ard$stat_name == "n"] <- list(0L)
  ard$stat[ov & ard$stat_name == "p"] <- list(0)
  if (!is.null(events)) ard <- .with_events(ard, data, match.call(), env, events, none = TRUE)
  .mark_apart(ard, den, by)
}

# A nested count with the number of events (records) beside the number of
# subjects: `ard` (cards::ard_stack_hierarchical()'s) and the events' rows
# (cards::ard_stack_hierarchical_count()'s, the statistic `events`, the
# context "hierarchical_count") in one ARD, a group MEASURE after `by`
# whose levels are "n (%)" and `label`, so a table spreads each group's
# columns by it.  The by variable's counts are left out (a header's N is
# the BIGN item's); no records (`none`): the overall row's 0.
.with_events <- function(ard, data, cl, env, label, none = FALSE) {
  by <- all.vars(cl$by)
  ard <- ard[!ard$variable %in% by, , drop = FALSE]
  if (none) {
    ev <- ard[ard$variable %in% "..ard_hierarchical_overall.." & ard$stat_name %in% "n", , drop = FALSE]
  } else {
    keep <- c("variables", "by", "denominator", "over_variables", "overall")
    a <- as.list(cl)[-1L]
    a <- a[names(a) %in% keep]
    count <- function(data) eval(as.call(c(list(quote(cards::ard_stack_hierarchical_count), data = data), a)), env)
    # (the any row's events: of the records its subjects are counted from)
    full <- .no_term_filled(data, cl, env)
    ev <- if (is.null(full)) {
      count(data)
    } else if (any(.with_terms(data, cl, env))) {
      .any_row_of(count(data), count(full))
    } else {
      all <- count(full)
      all[all$variable %in% "..ard_hierarchical_overall..", , drop = FALSE]
    }
    ev <- ev[!ev$variable %in% by, , drop = FALSE]
  }
  ev$context <- "hierarchical_count"
  ev$stat_name <- "events"
  ev$stat_label <- "Events"
  if (none) ev$stat <- rep(list(0L), nrow(ev))
  out <- dplyr::bind_rows(.insert_measure(ard, length(by), "n (%)"),
                          .insert_measure(ev, length(by), label))
  class(out) <- c("card", setdiff(class(out), "card"))
  out
}

# `a` with a group MEASURE (level `level`) after its first `nb` groups, the
# groups after them one number up
.insert_measure <- function(a, nb, level) {
  a <- as.data.frame(a, stringsAsFactors = FALSE)
  g <- grep("^group[0-9]+$", names(a), value = TRUE)
  ng <- length(g)
  rest <- setdiff(names(a), c(g, paste0(g, "_level")))
  out <- data.frame(row.names = seq_len(nrow(a)))
  for (p in seq_len(ng + 1L)) {
    if (p == nb + 1L) {
      out[[paste0("group", p)]] <- "MEASURE"
      out[[paste0("group", p, "_level")]] <- rep(list(level), nrow(a))
    } else {
      src <- if (p <= nb) p else p - 1L
      out[[paste0("group", p)]] <- a[[paste0("group", src)]]
      out[[paste0("group", p, "_level")]] <- a[[paste0("group", src, "_level")]]
    }
  }
  for (k in rest) out[[k]] <- a[[k]]
  out
}

# The number of events beside the number of subjects of a row of a count of
# subjects (t_event's `event_count`): `ard` is the row's ARD
# (ard_tabulate_value()'s: n, N and p of each group, and the Total's rows
# without a group), `data` the records the row counted, in the groups'
# columns.  Each n gets its events, the statistic `events` (the context
# "hierarchical_count", as ard_hierarchical_or_none(events = )'s), in one ARD
# with a group MEASURE after `by` whose levels are "n (%)" and `label`, so a
# table spreads each group's columns by it.  The events are the records of
# `data`, those the row's condition keeps, counted in the group their
# columns say, as the subjects are; the Total's: the records of the groups'
# subjects (a record with no value of a group is not counted, as of the
# Total's subjects).  A row of the subjects (`from` "adsl_sub") has no events
# of its own: it gets no `events` row, so its events cells stay empty.
#   ard |> ard_event_count(data, from = "rec_sub", label = "Events")
# `once`: which records the Total (a row of none of the `groups`) counts
# (first_group(): a subject in two groups has its records in both).
ard_event_count <- function(ard, data, from = "rec_sub", label = "Events", once = TRUE, groups = character()) {
  one <- function(x) vapply(x, function(v)
    if (length(v) && !is.na(v[[1L]])) as.character(v[[1L]]) else NA_character_, "")
  gk <- grep("^group[0-9]+$", names(ard), value = TRUE)
  out <- .insert_measure(ard, length(gk), "n (%)")
  if (!identical(as.character(from)[1L], "adsl_sub")) {
    by <- vapply(gk, function(k) {
      v <- as.character(ard[[k]])
      v <- v[!is.na(v)]
      if (length(v)) v[1L] else NA_character_
    }, "")
    at <- which(ard$stat_name %in% "n")
    shown <- function(v) {
      v <- as.character(v)
      !is.na(v) & nzchar(v)
    }
    full <- Reduce(`&`, lapply(by[!is.na(by) & by %in% names(data)], function(b) shown(data[[b]])),
                   rep(TRUE, nrow(data)))
    lev <- lapply(gk, function(k) one(ard[[paste0(k, "_level")]]))
    count <- vapply(at, function(i) {
      on <- full
      for (j in seq_along(gk)) {
        if (!is.na(ard[[gk[j]]][i]) && by[j] %in% names(data)) on <- on & as.character(data[[by[j]]]) %in% lev[[j]][i]
      }
      if (length(groups) && !any(vapply(gk, function(k) as.character(ard[[k]][i]) %in% groups, NA))) on <- on & once
      sum(on, na.rm = TRUE)
    }, 0)
    ev <- ard[at, , drop = FALSE]
    ev$stat <- as.list(as.integer(count))
    ev$context <- "hierarchical_count"
    ev$stat_name <- "events"
    ev$stat_label <- "Events"
    out <- dplyr::bind_rows(out, .insert_measure(ev, length(gk), label))
  }
  class(out) <- c("card", setdiff(class(out), "card"))
  out
}

# A nested count (SOC / PT, and the any row with over_variables = TRUE)
# split by the subject's worst level of a graded column (AESEV, AETOXGR):
# in each row a subject is counted once, under the worst level of its
# records there.  The levels lowest first: `worst_levels`, else the
# column's factor levels (its code list); neither (a plain column) stops,
# as does a value not among them.  A record with no level counts below every level,
# as `missing_label`, a level of its own (last) only when the data have
# such a record.  The worst column is a group beside `by` (group2 with one
# by column), so a table spreads each arm by the levels; the rows' context
# is "hierarchical_worst" (keep_min_pct() reads a term's percentage as the
# sum of its levels').  The other arguments are
# ard_hierarchical_or_none()'s, which a program calls in its place when it gives `worst`.
#   ard_hierarchical_worst(adae_sub, by = TRT01A, variables = c(AEBODSYS, AEDECOD),
#                          worst = AESEV, denominator = adsl_sub, id = USUBJID)
ard_hierarchical_worst <- function(data, variables, worst, denominator, id, by = NULL,
                                   over_variables = FALSE, worst_levels = NULL,
                                   missing_label = "Missing", ...) {
  cl <- match.call()
  by <- all.vars(cl$by)
  vars <- all.vars(cl$variables)
  w <- all.vars(cl$worst)
  idv <- all.vars(cl$id)
  if (length(w) != 1L || !w %in% names(data)) {
    stop("ard_hierarchical_worst(): `worst` is one column of the data (AESEV); got ",
         paste(deparse(cl$worst), collapse = " "), ".", call. = FALSE)
  }
  x <- data[[w]]
  val <- as.character(x)
  val[!is.na(val) & !nzchar(trimws(val))] <- NA
  if (!length(worst_levels) && !is.factor(x)) {
    stop("ard_hierarchical_worst(): the order of ", w, "'s levels is unknown: it is not a ",
         "factor (a code list's levels), and worst_levels is not given.  Give ",
         "worst_levels (the mildest first), or a code list for ", w, ".", call. = FALSE)
  }
  levs <- if (length(worst_levels)) as.character(worst_levels) else
    if (is.factor(x)) levels(x) else character()
  odd <- sort(setdiff(unique(val[!is.na(val)]), levs))
  if (length(odd)) {
    # (what the check says before the run, R/check_spec_worst.R: the same words)
    n <- vapply(odd, function(o) sum(val == o, na.rm = TRUE), 0L)
    own <- if (length(worst_levels)) "worst_levels" else "the code list's levels"
    rec <- function(k) paste0(k, ifelse(k == 1L, " record", " records"))
    stop("ard_hierarchical_worst(): worst_var ", w, ": ",
         if (length(odd) == 1L) {
           paste0(rec(n), " ", if (n == 1L) "has" else "have", " the level ", odd, ", which is not in ")
         } else {
           paste0(rec(sum(n)), " have levels that are not in ")
         },
         own, " (", paste(levs, collapse = ", "), ")",
         if (length(odd) > 1L) paste0(": ", paste0(odd, " (", rec(n), ")", collapse = ", ")), "; ",
         if (length(worst_levels)) "add " else "give worst_levels with ",
         if (length(odd) == 1L) "the level" else "the levels",
         if (length(worst_levels)) " to worst_levels" else " added", ".", call. = FALSE)
  }
  # (a record with no level counts only in a group: a subject no group has is not the table's)
  bycols <- intersect(by, names(data))
  in_grp <- if (length(bycols)) do.call(in_group, unname(as.list(data[bycols]))) else TRUE
  all_levs <- unique(c(levs, if (anyNA(val[in_grp %in% TRUE])) missing_label))
  # (each by group of the denominator a level, as ard_hierarchical_or_none():
  # an arm with no record still has its columns)
  for (v in intersect(by, intersect(names(data), names(denominator)))) {
    lv <- if (is.factor(denominator[[v]])) levels(denominator[[v]]) else
      sort(unique(as.character(denominator[[v]][!is.na(denominator[[v]])])))
    data[[v]] <- factor(as.character(data[[v]]), levels = union(lv, unique(as.character(data[[v]]))))
  }
  none <- !nrow(data)
  if (none) {
    # (no record: a stand-in subject of each group, counted 0 below)
    data <- .stand_in_subjects(denominator, by)
    for (v in vars) data[[v]] <- "(none)"
    val <- rep(levs[1L], nrow(data))
    if (!isTRUE(over_variables)) {
      # (no any row either: the by variable's counts alone, as
      # ard_hierarchical_or_none() gives)
      ard <- cards::ard_stack_hierarchical(data, variables = dplyr::all_of(vars),
                                           by = dplyr::all_of(by), denominator = denominator,
                                           id = dplyr::all_of(idv), over_variables = TRUE)
      return(ard[ard$variable %in% by, , drop = FALSE])
    }
  }
  # (the rank: a level above a missing one, the last level the worst)
  data$.worst_rank <- ifelse(is.na(val), 0L, match(val, levs))
  depths <- if (none) 0L else c(if (isTRUE(over_variables)) 0L, seq_along(vars))
  one <- function(k) {
    keys <- c(idv, by, vars[seq_len(k)])
    red <- dplyr::slice_max(dplyr::group_by(data, dplyr::across(dplyr::all_of(keys))),
                            .worst_rank, n = 1L, with_ties = FALSE)
    red <- dplyr::ungroup(red)
    red[[w]] <- factor(ifelse(red$.worst_rank == 0L, missing_label,
                              levs[pmax(red$.worst_rank, 1L)]), levels = all_levs)
    a <- cards::ard_hierarchical(red, variables = dplyr::all_of(c(vars[seq_len(k)], w)),
                                 by = dplyr::all_of(by), denominator = denominator,
                                 id = dplyr::all_of(idv))
    .worst_reshape(a, by, vars[seq_len(k)], w)
  }
  out <- .worst_complete(dplyr::bind_rows(lapply(depths, one)), length(by) + 1L, all_levs)
  out$context <- "hierarchical_worst"
  if (none) {
    out$stat[out$stat_name == "n"] <- list(0L)
    out$stat[out$stat_name == "p"] <- list(0)
  }
  structure(out, class = c("card", "tbl_df", "tbl", "data.frame"))
}

# A subject of the denominator for each group of `by` (the first subject
# when there is no by: the Total column)
.stand_in_subjects <- function(den, by) {
  by <- intersect(by, names(den))
  if (!length(by)) return(den[1L, , drop = FALSE])
  den[!duplicated(den[by]), , drop = FALSE]
}

# Each row of a split count in every level (group `j`): a level no subject
# of the row has, n = 0 and p = 0 with the row's N (cards counts the
# levels some subject has)
.worst_complete <- function(out, j, levels) {
  one <- function(x) vapply(x, function(v)
    if (length(v) && !is.na(v[[1L]])) as.character(v[[1L]]) else NA_character_, "")
  wk <- paste0("group", j, "_level")
  lvl <- one(out[[wk]])
  keyed <- setdiff(grep("^(group[0-9]+(_level)?|variable(_level)?)$", names(out), value = TRUE), wk)
  key <- do.call(paste, c(lapply(keyed, function(k) {
    v <- out[[k]]
    if (is.list(v)) one(v) else as.character(v)
  }), sep = "\r"))
  add <- list()
  for (k in unique(key)) {
    have <- unique(lvl[key == k])
    for (l in setdiff(levels, have)) {
      r <- out[key == k & lvl == have[1L], , drop = FALSE]
      r[[wk]] <- rep(list(factor(l, levels = levels)), nrow(r))
      r$stat[r$stat_name == "n"] <- list(0L)
      r$stat[r$stat_name == "p"] <- list(0)
      add[[length(add) + 1L]] <- r
    }
  }
  dplyr::bind_rows(c(list(out), add))
}

# cards::ard_hierarchical(variables = c(<levels above>, <worst>)) with the
# worst column made a group after `by`, and the innermost level of the
# hierarchy the row's variable (none: the any row, cards'
# "..ard_hierarchical_overall..") -- the shape of ard_stack_hierarchical()
.worst_reshape <- function(a, by, above, w) {
  a <- as.data.frame(a, stringsAsFactors = FALSE)
  g <- grep("^group[0-9]+$", names(a), value = TRUE)
  level_of <- function(v) {
    k <- g[vapply(g, function(gg) identical(unique(stats::na.omit(a[[gg]])), v), NA)]
    a[[paste0(k[1L], "_level")]]
  }
  outer <- if (length(above) > 1L) above[-length(above)] else character()
  groups <- c(by, w, outer)
  lvls <- c(lapply(by, level_of), list(a$variable_level), lapply(outer, level_of))
  out <- data.frame(row.names = seq_len(nrow(a)))
  for (j in seq_along(groups)) {
    out[[paste0("group", j)]] <- groups[[j]]
    out[[paste0("group", j, "_level")]] <- lvls[[j]]
  }
  if (length(above)) {
    out$variable <- above[length(above)]
    out$variable_level <- level_of(above[length(above)])
  } else {
    out$variable <- "..ard_hierarchical_overall.."
    out$variable_level <- rep(list(TRUE), nrow(a))
  }
  for (k in setdiff(names(a), c(g, paste0(g, "_level"), "variable", "variable_level"))) {
    out[[k]] <- a[[k]]
  }
  out
}

# The difference in the proportion of subjects between two arms, with its
# confidence interval, in each row of a nested count (SOC / PT, the any
# row) or of the `subjects` method (a condition): the difference's rows,
# the counts' rows dropped (a subjects' difference is context
# "diff_subjects").  A row an arm has no n for counts 0 there; an arm whose
# N is 0 or missing gives NA, no error.  `ref_group`: the control group, a
# level of the by column; `compare`: the groups compared with it, the
# difference of each is that group minus `ref_group`.  Not written: all the
# groups but the control group present in the ARD (`one_other = TRUE`: with
# three or more groups a stop that names them).  With one comparison the rows are as they
# were; with several each row's column COMPARISON names its pair ("Drug A -
# Placebo"), the pairs one after the other in the order of `compare`.
# method "newcombe":
# Newcombe's hybrid score interval (ratesci::moverci(type = "wilson"), the
# MOVER-Wilson interval).  The rows are cards::diff_ard_hierarchical()'s
# (the by column taken off, the groups after it one number down; context
# "diff_hierarchical", stat_name estimate) and its interval, conf.low and
# conf.high -- proportions, as p is.  A table reads them as a comparison
# column (rtfreporter's plan_compare()).
#   ard |> ard_risk_diff("Placebo", "Drug X")
ard_risk_diff <- function(ard, ref_group, compare = NULL, method = "newcombe", conf_level = 0.95, page = NULL, one_other = FALSE) {
  method <- match.arg(method, "newcombe")
  ref_group <- as.character(ref_group)
  compare <- if (length(compare)) as.character(compare)
  if (length(ref_group) != 1L || is.na(ref_group)) {
    stop("ard_risk_diff(): `ref_group` is the control group, one level of the by column.", call. = FALSE)
  }
  if (ref_group %in% compare) {
    stop("ard_risk_diff(): `compare` (", ref_group, ") is the control group itself; name another group.",
         call. = FALSE)
  }
  if (anyDuplicated(compare)) {
    stop("ard_risk_diff(): `compare` names ", compare[duplicated(compare)][1L], " twice.", call. = FALSE)
  }
  if (!requireNamespace("ratesci", quietly = TRUE)) {
    stop("ard_risk_diff(): the risk difference's interval needs the package ratesci; ",
         "install.packages(\"ratesci\").", call. = FALSE)
  }
  one <- function(x) vapply(x, function(v)
    if (length(v) && !is.na(v[[1L]])) as.character(v[[1L]]) else NA_character_, "")
  kinds <- .row_kinds(ard)
  if (nrow(ard) && !any(kinds$hierarchical) && !any(kinds$subjects) && !any(kinds$contexts %in% "tabulate")) {
    stop("ard_risk_diff(): the ARD has no rows it can read. It reads the nested counts of a hierarchy ",
         "(context \"hierarchical\") and the counts of method `subjects` (context \"tabulate_value\": ",
         "n, N); this ARD has rows of ", paste0("\"", kinds$contexts, "\"", collapse = ", "), ".",
         call. = FALSE)
  }
  gk <- grep("^group[0-9]+$", names(ard), value = TRUE)
  # (one input for both kinds of rows: a row's key, its groups, its n and
  # its N -- the nested counts' rows and the subjects' rows, SR1012)
  on <- (ard$context %in% "hierarchical" | kinds$subjects) & ard$stat_name %in% c("n", "N", "p")
  # (the groups asked for: the control group and, if written, the one compared)
  need <- c(compare, ref_group)
  has <- vapply(gk, function(k) all(need %in% one(ard[[paste0(k, "_level")]][on])), NA)
  if (!any(on)) {
    # (no hierarchical row left -- no record, or min_pct dropped all: no
    # difference's row; the table shows its empty_text)
    return(structure(ard[0L, , drop = FALSE], class = c("card", "tbl_df", "tbl", "data.frame")))
  }
  if (!any(has) && length(page) &&
      all(unlist(lapply(gk, function(k) as.character(ard[[k]][on]))) %in%
            c(page, as.character(ard$variable[on]), NA_character_))) {
    # (the rows of a table's Total column, by its page alone: no arm, no
    # difference)
    return(structure(ard[0L, , drop = FALSE], class = c("card", "tbl_df", "tbl", "data.frame")))
  }
  if (!any(has)) {
    lv <- unique(stats::na.omit(one(ard[[paste0(gk[1L], "_level")]][on])))
    stop("ard_risk_diff(): ", paste(need, collapse = " and "), if (length(need) > 1L) " are not both" else " is not",
         if (length(need) > 1L) " levels" else " a level", " of the by column (", paste(lv, collapse = ", "), ").", call. = FALSE)
  }
  byk <- gk[has][1L]
  byl <- paste0(byk, "_level")
  # (the rows whose group column is the by variable: in a Total column's rows
  # the same column holds the hierarchy's first level, whose values are no groups)
  byname <- unique(stats::na.omit(as.character(ard[[byk]][on & one(ard[[byl]]) %in% ref_group])))
  isby <- on & as.character(ard[[byk]]) %in% byname
  if (!length(compare)) {
    # (not written: all the groups but the control group)
    lv <- unique(stats::na.omit(one(ard[[byl]][isby])))
    compare <- setdiff(lv, ref_group)
    if (!length(compare)) {
      stop("ard_risk_diff(): the by column has no group but the control group (", ref_group, ").", call. = FALSE)
    }
    # (`one_other`: the table's columns are made for the groups `compare`
    # names, so with three or more groups they have to be written)
    if (isTRUE(one_other) && length(compare) > 1L) {
      stop("ard_risk_diff(): write the groups compared with the control group (", ref_group, ") in `compare`: ",
           "the groups of the by column are ", paste(c(ref_group, compare), collapse = ", "), ". ",
           "Write the line `compare: [", paste(compare, collapse = ", "), "]` in the report (or give the by variable's code list in it).",
           call. = FALSE)
    }
  }
  # (one comparison: its rows)
  pair <- function(cmp) {
    arms <- c(cmp, ref_group)
    d <- ard[isby, , drop = FALSE]
    arm <- one(d[[byl]])
    d <- d[arm %in% arms, , drop = FALSE]
    arm <- arm[arm %in% arms]
    # (a subject of both arms, .mark_apart(): the interval takes them as different ones)
    both <- Reduce(intersect, lapply(arms, function(a) unique(unlist(d[["tfl_apart"]][arm == a]))))
    both <- unique(sub("^.*\r", "", both[startsWith(as.character(both), paste0(byname[1L], "\r"))]))
    if (length(both)) {
      .stop_apart("The risk difference", byname[1L], both, "interval would be wrong",
                  "Leave out ref_group: a table's counts and percentages print without it.")
    }
    d$tfl_apart <- NULL
    # (a row of the table: every group but the by column, and its variable)
    others <- setdiff(gk, byk)
    part <- function(ks) do.call(paste, c(lapply(ks, function(k) {
      v <- d[[if (k %in% gk) paste0(k, "_level") else k]]
      paste(if (k %in% gk) d[[k]] else "", if (is.list(v)) one(v) else as.character(v))
    }), sep = "\r"))
    key <- part(c(others, "variable", "variable_level"))
    # (the groups beside the by column: with two by variables an arm's N is
    # one per value of the other)
    gkey <- if (length(others)) part(others) else rep("", nrow(d))
    num <- function(i) if (length(i)) suppressWarnings(as.numeric(d$stat[[i[1L]]])) else NA_real_
    stat_of <- function(k, a, s) num(which(key == k & arm == a & d$stat_name == s))
    keys <- unique(key[d$stat_name == "n"])
    # (an arm's N in the row's own key, else in the same groups' other rows)
    n_of <- function(k, a) {
      v <- stat_of(k, a, "N")
      if (!is.na(v)) return(v)
      i <- which(key == k)[1L]
      num(which(gkey == gkey[i] & arm == a & d$stat_name == "N"))
    }
    x1 <- vapply(keys, stat_of, 0, a = arms[1L], s = "n")
    x2 <- vapply(keys, stat_of, 0, a = arms[2L], s = "n")
    x1[is.na(x1)] <- 0
    x2[is.na(x2)] <- 0
    big1 <- vapply(keys, n_of, 0, a = arms[1L])
    big2 <- vapply(keys, n_of, 0, a = arms[2L])
    e <- ratesci::moverci(x1, big1, x2, big2,
                          contrast = "RD", type = "wilson", level = conf_level)$estimates
    e <- matrix(e, ncol = ncol(e), dimnames = dimnames(e))
    # (a group with no subject in the row's stratum: no difference, NA)
    e[!(big1 > 0 & big2 > 0) | is.na(big1) | is.na(big2), ] <- NA_real_
    rows <- lapply(seq_along(keys), function(j) {
      i <- which(key == keys[j] & d$stat_name == "n")[1L]
      r <- d[rep(i, 3L), , drop = FALSE]
      r$stat_name <- c("estimate", "conf.low", "conf.high")
      r$stat_label <- c("Risk difference", "CI lower limit", "CI upper limit")
      r$stat <- list(e[j, "est"], e[j, "lower"], e[j, "upper"])
      p <- which(key == keys[j] & d$stat_name == "p")
      if ("fmt_fun" %in% names(r) && length(p)) r$fmt_fun <- rep(d$fmt_fun[p[1L]], 3L)
      r$context <- if (d$context[i] %in% "tabulate_value") "diff_subjects" else "diff_hierarchical"
      r
    })
    out <- as.data.frame(dplyr::bind_rows(rows))
    # (the by column off: the groups after it one number down)
    out[c(byk, byl)] <- NULL
    after <- gk[as.integer(sub("^group", "", gk)) > as.integer(sub("^group", "", byk))]
    for (k in after) {
      to <- paste0("group", as.integer(sub("^group", "", k)) - 1L)
      names(out)[names(out) == k] <- to
      names(out)[names(out) == paste0(k, "_level")] <- paste0(to, "_level")
    }
    out
  }
  outs <- lapply(compare, pair)
  # (several comparisons: a column names each one's pair)
  if (length(compare) > 1L) for (i in seq_along(compare)) outs[[i]]$COMPARISON <- paste(compare[i], ref_group, sep = " vs ")
  out <- if (length(outs) == 1L) outs[[1L]] else as.data.frame(dplyr::bind_rows(outs))
  structure(out, class = c("card", "tbl_df", "tbl", "data.frame"))
}

# The risk difference of each of several groups against the control group:
# ard_risk_diff() for each group of `compare` (not written: every group of the
# by column but the control group), the rows together, a column `compare`
# naming the group each row's difference is of (that group minus the control
# group).  One group: the same rows as ard_risk_diff()'s, with the column.
#   ard |> ard_risk_diff_each("Placebo", c("Drug A 10 mg", "Drug A 20 mg"))
ard_risk_diff_each <- function(ard, ref_group, compare = NULL, method = "newcombe", conf_level = 0.95, page = NULL) {
  ref_group <- as.character(ref_group)
  compare <- if (length(compare)) unique(as.character(unlist(compare)))
  if (length(ref_group) != 1L || is.na(ref_group)) {
    stop("ard_risk_diff_each(): `ref_group` is the control group, one level of the by column.", call. = FALSE)
  }
  if (!length(compare)) {
    # (every group but the control group: the by column is the group
    # column that has it)
    gk <- grep("^group[0-9]+$", names(ard), value = TRUE)
    lv <- NULL
    for (k in gk) {
      v <- unique(stats::na.omit(vapply(ard[[paste0(k, "_level")]], function(x)
        if (length(x) && !is.na(x[[1L]])) as.character(x[[1L]]) else NA_character_, "")))
      if (ref_group %in% v) { lv <- v; break }
    }
    compare <- setdiff(lv, ref_group)
    if (!length(compare)) {
      # (no row, or the control group is no level: ard_risk_diff() says which)
      return(ard_risk_diff(ard, ref_group, NULL, method = method, conf_level = conf_level, page = page))
    }
  }
  parts <- lapply(compare, function(g) {
    r <- as.data.frame(ard_risk_diff(ard, ref_group, g, method = method, conf_level = conf_level, page = page))
    if (nrow(r)) r$compare <- g
    r
  })
  out <- as.data.frame(dplyr::bind_rows(parts))
  structure(out, class = c("card", "tbl_df", "tbl", "data.frame"))
}

# A hierarchical ARD (cards::ard_stack_hierarchical(), SOC / PT) with its
# code lists' values no subject has, counted 0 -- cards counts only the
# values some group has.  The outermost variable: each level of its factor
# (its code list) without a row gets one in every group, n = 0 and p = 0,
# N the group's.  An inner variable's value: only where `under` names the
# value one level out it sits under (as they are in the ARD); one without
# is not added, and a message says which.  The rows keep the factors'
# levels: the table's order is the code lists'.
# Under an overall row of 0 (no subject has any event) nothing is added:
# such a table shows its overall row alone; `when_none = TRUE` adds the
# code lists' values all the same.
#   complete_hierarchy(ard, c("AEBODSYS", "AEDECOD"),
#                      under = list(AEDECOD = c("Blurred vision" = "EYE DISORDERS")))
complete_hierarchy <- function(ard, variables, under = list(), when_none = FALSE) {
  ov <- ard$variable %in% "..ard_hierarchical_overall.." & ard$stat_name %in% "n"
  none <- !any(ard$variable %in% variables & ard$context %in% "hierarchical") ||
    (any(ov) && all(suppressWarnings(as.numeric(unlist(ard$stat[ov]))) %in% 0))
  if (none && !isTRUE(when_none)) return(ard)
  hier <- ard[ard$variable %in% variables & ard$context %in% "hierarchical", , drop = FALSE]
  if (!nrow(hier)) return(ard)
  gcols <- grep("^group[0-9]+$", names(ard), value = TRUE)
  one <- function(x) if (is.null(x) || !length(x) || is.na(x[[1L]])) NA_character_ else as.character(x[[1L]])
  # a row's groups that are not the hierarchy's (the by columns), and its statistic
  key_of <- function(d) vapply(seq_len(nrow(d)), function(i) {
    g <- vapply(gcols, function(k) one(d[[k]][i]), "")
    gl <- vapply(gcols, function(k) one(d[[paste0(k, "_level")]][[i]]), "")
    on <- !is.na(g) & !g %in% variables
    paste(c(g[on], gl[on], d$stat_name[i]), collapse = "\r")
  }, "")
  as_level <- function(v, levels) if (is.null(levels)) v else factor(v, levels = levels)
  added <- list()
  for (d in seq_along(variables)) {
    v <- variables[d]
    rows <- hier[hier$variable == v, , drop = FALSE]
    if (!nrow(rows)) next
    lv <- levels(rows$variable_level[[1L]])
    seen <- unique(vapply(rows$variable_level, one, ""))
    parent <- if (d > 1L) under[[v]]
    if (d == 1L) {
      miss <- setdiff(lv, seen)
    } else {
      cand <- if (is.null(lv)) names(parent) else lv
      miss <- setdiff(cand, seen)
      lost <- setdiff(miss, names(parent))
      if (length(lost)) {
        message(sprintf("complete_hierarchy(): %s: %s not added (`under` does not say its %s).",
                        v, paste0("\"", lost, "\"", collapse = ", "), variables[d - 1L]))
      }
      miss <- intersect(miss, names(parent))
    }
    if (!length(miss)) next
    # a row of each group and statistic, as the rows of the new values
    tmpl <- rows[!duplicated(key_of(rows)), , drop = FALSE]
    for (m in miss) {
      r <- tmpl
      r$variable_level <- rep(list(as_level(m, lv)), nrow(r))
      if (d > 1L) {
        # its parent's row: the parent, and the parent's own levels out
        p <- unname(parent[[m]])
        prow <- hier[hier$variable == variables[d - 1L] &
                       vapply(hier$variable_level, one, "") %in% p, , drop = FALSE]
        if (!nrow(prow)) {
          message(sprintf("complete_hierarchy(): %s: \"%s\" not added (no %s \"%s\").",
                          v, m, variables[d - 1L], p))
          next
        }
        up <- list()
        for (k in gcols) {
          g <- one(prow[[k]][1L])
          if (!is.na(g) && g %in% variables) up[[g]] <- prow[[paste0(k, "_level")]][[1L]]
        }
        up[[variables[d - 1L]]] <- prow$variable_level[[1L]]
        for (k in gcols) {
          g <- vapply(r[[k]], one, "")
          on <- !is.na(g) & g %in% names(up)
          if (any(on)) r[[paste0(k, "_level")]][on] <- up[g[on]]
        }
      }
      r$stat[r$stat_name == "n"] <- list(0L)
      r$stat[r$stat_name == "p"] <- list(0)
      if ("stat_fmt" %in% names(r)) r$stat_fmt <- rep(list(NULL), nrow(r))
      added[[length(added) + 1L]] <- r
      hier <- dplyr::bind_rows(hier, r)
    }
  }
  if (!length(added)) return(ard)
  out <- dplyr::bind_rows(ard, added)
  class(out) <- class(ard)
  out
}

# BIGN: the column headings' N, apart from the table's rows.  The ARD
# program tags them with analysis_id "BIGN" (tag_ard()).  bign_values()
# gives their n for plan_col_header(values = ): each group's, named by its
# value -- or by its label, `labels` being code = label as the table's
# plan_labels() entry -- with `total` (a Total column's heading) as their
# sum; one unnamed number when BIGN has no group; NULL when the ARD has no
# BIGN row (or no analysis_id).  bign_drop() leaves the table's rows and
# keeps BIGN's aside (attribute tfl_bign), where bign_values() reads them
# when the ARD has none: a report of several tables from one ARD, its
# program dropping them once, has the headings' N for each.  The rows of
# the subjects with a record (analysis_id "ANY_RECORD") go too, kept aside
# as attribute tfl_any_record: no table prints them.  So a report
# program runs without tflspec (tflspec's tfl_bign_values() and
# tfl_bign_drop() are these two).
#   bign <- bign_values(ard, labels = c(A = "Drug A"), total = "Total")
#   ard <- bign_drop(ard)
bign_values <- function(ard, labels = NULL, total = NULL, page = NULL) {
  kept <- attr(ard, "tfl_bign", exact = TRUE)
  has <- "analysis_id" %in% names(ard) && any(as.character(ard[["analysis_id"]]) %in% "BIGN")
  if (!has && is.data.frame(kept)) ard <- kept
  if (!all(c("analysis_id", "stat_name", "stat") %in% names(ard))) return(NULL)
  # (subjects in more than one group: the Total's N counts each once,
  # total_n_once())
  once <- ard[as.character(ard$analysis_id) %in% "BIGN" &
                as.character(ard$stat_name) %in% "N_once", , drop = FALSE]
  b <- ard[as.character(ard$analysis_id) %in% "BIGN" &
             as.character(ard$stat_name) %in% "n", , drop = FALSE]
  if (!nrow(b)) return(NULL)
  # (subjects in several groups, and no data row that says so (`subjects_by`, a set's
  # own data with a row for each treatment): the Total's rows count them again, as its N would)
  again <- ard[as.character(ard$analysis_id) %in% "BIGN" & as.character(ard$stat_name) %in% "N_twice", , drop = FALSE]
  if (nrow(again) && !nrow(once) && is.character(total) && length(total) == 1L && !is.na(total) && nzchar(total) &&
        has_total_rows(ard, as.character(again$variable)[1L])) {
    n2 <- as.numeric(unlist(again$stat))[1L]
    stop(sprintf(paste0("report %s: no Total column here: %d subject%s under several values of %s, and the ",
                        "Total would count %s once for each; leave out total: true."),
                 if ("output_id" %in% names(again)) as.character(again$output_id)[1L] else "", n2, if (n2 == 1) " stands" else "s stand",
                 as.character(again$variable)[1L], if (n2 == 1) "it" else "them"), call. = FALSE)
  }
  # (several column variables, by: [TRT01A, SEX]: BIGN tabulates each; the
  # headings' N are the first one's groups -- the others' rows would add
  # the same subjects again, in the Total's sum)
  k <- 1L
  cells <- NULL
  uv <- NA_character_
  if ("variable" %in% names(b)) {
    vr <- as.character(b$variable)
    uv <- unique(vr)
    k <- length(uv)
    if (k > 1L) {
      # (the cells' N: the last column variable's values in each group of the
      # ones before it, the rows that have the groups; named arm____value)
      gl <- grep("^group[0-9]+_level$", names(b), value = TRUE)
      lev1 <- function(col, i) {
        x <- col[[i]]
        if (length(x) && !is.na(x[[1L]])) as.character(x[[1L]]) else NA_character_
      }
      if (length(gl)) {
        has_g <- !is.na(vapply(seq_len(nrow(b)), function(i) lev1(b[[gl[[1L]]]], i), ""))
        # (the rows of every variable after the first that have their groups: the last
        # one's cells, and for three variables the middle one's, counted by the
        # subjects that have its value, whatever the later ones)
        cb <- b[vr %in% uv[-1L] & has_g, , drop = FALSE]
        if (nrow(cb)) {
          # (with a page variable it is one more group of the rows: its value is
          # the page of the cell, not a part of the cell's name)
          gname <- sub("_level$", "", gl)
          pg_of <- function(i) if (is.null(page)) rep(FALSE, length(gl)) else
            vapply(gname, function(g) as.character(cb[[g]][i]) %in% page, NA)
          cell_page <- rep(NA_character_, nrow(cb))
          key <- character(nrow(cb))
          full <- logical(nrow(cb))
          for (i in seq_len(nrow(cb))) {
            g <- vapply(gl, function(cl) lev1(cb[[cl]], i), "")
            ip <- pg_of(i)
            if (any(ip)) cell_page[i] <- g[ip][1L]
            g <- g[!ip]
            key[i] <- paste(c(g[!is.na(g)], lev1(cb$variable_level, i)), collapse = "____")
            # (the rows of a call of their own only: the groups before the variable all
            # there; with a page, the first call's rows have the page group alone)
            full[i] <- sum(!is.na(g)) == match(as.character(cb$variable[i]), uv) - 1L
          }
          cells <- stats::setNames(as.numeric(unlist(cb$stat))[full], key[full])
          attr(cells, "page") <- cell_page[full]
        }
      }
      b <- b[vr %in% vr[[1L]], , drop = FALSE]
    }
  }
  lv <- if ("variable_level" %in% names(b)) b$variable_level else rep(list(NULL), nrow(b))
  nm <- vapply(lv, function(x) if (length(x) && !is.na(x[[1L]])) as.character(x[[1L]]) else "", "")
  n <- stats::setNames(as.numeric(unlist(b$stat)), nm)
  # (`labels`: code = label of the column variables, as a list named by the variable --
  # each part of a name is relabelled by its OWN variable's labels, never another's -- or
  # one named vector, the first variable's)
  if (!(is.list(labels) && !is.object(labels))) labels <- unlist(labels)
  relab <- function(x, j) {
    l <- if (is.list(labels) && !is.object(labels)) {
      if (length(uv) >= j && !is.na(uv[j]) && uv[j] %in% names(labels)) unlist(labels[[uv[j]]])
      else if (is.na(uv[1L]) && j == 1L && length(labels)) unlist(labels[[1L]])
    } else if (j == 1L) labels
    if (is.character(l) && !is.null(names(l))) {
      hit <- x %in% names(l)
      x[hit] <- unname(l[x[hit]])
    }
    x
  }
  # (a cell's name with its parts' labels)
  lab1 <- function(x) {
    p <- strsplit(x, "____", fixed = TRUE)[[1L]]
    paste(vapply(seq_along(p), function(j) relab(p[j], j), ""), collapse = "____")
  }
  # (with more than two column variables a group of the first d variables that no
  # call counted is the sum of its cells: a subject is in one cell)
  add_sums <- function(cl) {
    if (k <= 2L || !length(cl)) return(cl)
    parts <- strsplit(names(cl), "____", fixed = TRUE)
    deep <- lengths(parts) == k
    for (d in seq(2L, k - 1L)) {
      up <- vapply(parts[deep], function(p) paste(p[seq_len(d)], collapse = "____"), "")
      sm <- tapply(cl[deep], up, sum)
      cl <- c(cl, sm[!names(sm) %in% names(cl)])
    }
    cl
  }
  # (the Total's N: of the subjects its column counts.  With several column variables a
  # subject with no value of one is in no column and not in the Total, so it is the sum
  # of the deepest cells, the denominator of the Total's %; one variable: the groups' sum)
  tot_n <- function(arms, cl, pg = NULL) {
    if (nrow(once)) {
      on <- if (is.null(pg)) rep(TRUE, nrow(once)) else Reduce(`|`, lapply(
        grep("^group[0-9]+$", names(once), value = TRUE), function(g) as.character(once[[g]]) %in% page &
          vapply(once[[paste0(g, "_level")]], function(x) if (length(x)) as.character(x[[1L]]) else "", "") %in% pg))
      return(as.numeric(unlist(once$stat))[on][1L])
    }
    deep <- if (k > 1L && length(cl)) cl[lengths(strsplit(names(cl), "____", fixed = TRUE)) == k] else NULL
    if (length(deep)) sum(deep) else sum(arms)
  }
  # one group with two different N: an error (the header would take the first).
  # The same N twice is fine.  Other rows are other groups: another report's or analysis,
  # another variable's (TRT01A "Y" and SAFFL "Y"), a page, a parameter, a
  # stratum (the group columns)
  gc <- intersect(c("output_id", "analysis_id", "variable", grep("^group[0-9]+(_level)?$", names(b), value = TRUE)), names(b))
  part <- if (length(gc)) do.call(paste, c(lapply(gc, function(col) vapply(
    b[[col]], function(x) paste(as.character(x), collapse = ","), "")), sep = "|")) else rep("", nrow(b))
  id <- paste(nm, part, sep = "|")
  for (one in unique(id[nzchar(nm)])) {
    v <- unique(n[id == one])
    if (length(v) > 1L) {
      who <- if ("output_id" %in% names(b)) unique(as.character(b$output_id[id == one])) else character()
      stop(sprintf("the header N disagrees%s: group %s has the N %s (BIGN counts each group once)",
                   if (length(who)) paste0(" in report ", paste(who, collapse = ", ")) else "",
                   nm[id == one][1L], paste(v, collapse = " and ")), call. = FALSE)
    }
  }
  if (all(!nzchar(nm))) return(list(n = unname(n[1L])))
  # (a page for each value of `page`, a subject variable: each page's own
  # N, the function a page's table calls with its rows; a column of the
  # page key's name holds the value)
  if (!is.null(page)) {
    gk <- grep("^group[0-9]+$", names(b), value = TRUE)
    pl <- rep(NA_character_, nrow(b))
    for (g in gk) {
      on <- as.character(b[[g]]) %in% page
      pl[on] <- vapply(b[[paste0(g, "_level")]][on], function(x) as.character(x[[1L]]), "")
    }
    keep <- nzchar(nm) & !is.na(pl)
    arm <- relab(nm[keep], 1L)
    # (two column variables: each page's cells, arm____value, as the table
    # without a page has them; the groups' sums for three or more)
    cpage <- attr(cells, "page", exact = TRUE)
    per <- lapply(split(seq_len(sum(keep)), pl[keep]), function(i) {
      v <- stats::setNames(as.numeric(unlist(b$stat))[keep][i], arm[i])
      pv <- unique(pl[keep][i])
      cl <- if (!is.null(cells) && length(pv) == 1L) cells[!is.na(cpage) & cpage == pv]
      if (is.character(total) && length(total) == 1L && !is.na(total) && nzchar(total) && !total %in% names(v)) {
        v <- c(v, stats::setNames(tot_n(v, cl, pv), total))
        if (k > 1L) v <- c(v, stats::setNames(v[[total]], paste(rep(total, k), collapse = "____")))
      }
      if (!is.null(cl)) {
        cl <- add_sums(cl)
        names(cl) <- vapply(names(cl), lab1, "")
        v <- c(v, cl[!names(cl) %in% names(v)])
      }
      v
    })
    fn <- function(data) {
      lv <- unique(as.character(unlist(data[[page]])))
      lv <- lv[!is.na(lv)]
      if (length(lv) == 1L && lv %in% names(per)) per[[lv]] else NULL
    }
    attr(fn, "page") <- page
    return(list(n = fn))
  }
  n <- n[nzchar(nm)]
  names(n) <- relab(names(n), 1L)
  if (is.character(total) && length(total) == 1L && !is.na(total) && nzchar(total) &&
        !total %in% names(n)) {
    n <- c(n, stats::setNames(tot_n(n, cells), total))
    # (the Total of several column variables sits under Total____Total)
    if (k > 1L) n <- c(n, stats::setNames(n[[total]], paste(rep(total, k), collapse = "____")))
  }
  if (!is.null(cells)) {
    cells <- add_sums(cells)
    names(cells) <- vapply(names(cells), lab1, "")
    n <- c(n, cells[!names(cells) %in% names(n)])
  }
  list(n = n)
}
bign_drop <- function(ard) {
  if (!"analysis_id" %in% names(ard)) return(ard)
  id <- as.character(ard$analysis_id)
  is_b <- id %in% "BIGN"
  # (the subjects with a record, ANY_RECORD: never a row of the table either;
  # kept aside, attribute tfl_any_record, for the test of a table of no
  # record)
  is_r <- id %in% "ANY_RECORD"
  if (!any(is_b | is_r)) return(ard)
  out <- ard[!(is_b | is_r), , drop = FALSE]
  if (any(is_b)) attr(out, "tfl_bign") <- ard[is_b, , drop = FALSE]
  if (any(is_r)) attr(out, "tfl_any_record") <- ard[is_r, , drop = FALSE]
  out
}

# Whether a table's ARD has no record (SR1278): the subjects with a record
# are 0 in every group.  The one place that knows where that number is:
# the ANY_RECORD rows tflspec adds (SR1275); else a nested count's first
# row (t_hierarchy's "subjects with at least one event"); else BIGN's N,
# when the table counts BIGN's subjects themselves (demog).  The rows or
# what bign_drop() kept aside of them.  A table with none of them: FALSE
# (its rows are shown).  A template's plan_empty(when = ) calls this.
records_none <- function(ard) {
  n_of <- function(d, keep) {
    if (!is.data.frame(d) || !all(c("stat_name", "stat") %in% names(d))) return(NULL)
    k <- keep(d) & as.character(d$stat_name) %in% "n"
    if (!any(k)) return(NULL)
    suppressWarnings(as.numeric(unlist(d$stat[k])))
  }
  id_is <- function(x) function(d) "analysis_id" %in% names(d) & as.character(d$analysis_id) %in% x
  over <- function(d) if ("variable" %in% names(d)) as.character(d$variable) %in% "..ard_hierarchical_overall.." else rep(FALSE, nrow(d))
  n <- NULL
  for (f in list(function() n_of(ard, id_is("ANY_RECORD")),
                 function() n_of(attr(ard, "tfl_any_record", exact = TRUE), id_is("ANY_RECORD")),
                 function() n_of(ard, over),
                 function() n_of(ard, id_is("BIGN")),
                 function() n_of(attr(ard, "tfl_bign", exact = TRUE), id_is("BIGN")))) {
    n <- f()
    if (!is.null(n)) break
  }
  !is.null(n) && all(!is.na(n) & n == 0)
}

# One statistic of an ARD, as text: the row of the analysis, the variable
# (and its level), the statistic and the groups named (`TRT01A =
# "Placebo"`); exactly one row, or the program stops and says how many.
# With `digits` the value is rounded by the study's rule (fmt_num()), as a
# table cell is; a figure's label gives `digits`.  Without it the text is
# the ARD's own (stat_fmt: the formats of study_setup.R, rounded by cards),
# which need not be a table's decimals: for reading the ARD's own text.
# A missing value is `na`.
#   ard_value(ard, "KM", "prob", "estimate", TRT01A = "Placebo", level = 0.5)
ard_value <- function(ard, analysis_id, variable, stat, ..., level = NULL,
                      digits = NULL, na = "NE") {
  chr <- function(x) {
    if (!is.list(x)) return(as.character(x))
    vapply(x, function(v) if (length(v)) as.character(v[[1L]]) else NA_character_, "")
  }
  k <- ard$analysis_id %in% analysis_id & ard$variable %in% variable &
    ard$stat_name %in% stat
  if (!is.null(level)) k <- k & chr(ard$variable_level) %in% as.character(level)
  groups <- list(...)
  for (g in names(groups)) {
    hit <- rep(FALSE, nrow(ard))
    for (col in grep("^group[0-9]+$", names(ard), value = TRUE)) {
      hit <- hit | (chr(ard[[col]]) %in% g &
                      chr(ard[[paste0(col, "_level")]]) %in% as.character(groups[[g]]))
    }
    k <- k & hit
  }
  if (sum(k) != 1L) {
    what <- paste(c(analysis_id, variable, if (!is.null(level)) paste("level", level), stat,
                    if (length(groups)) paste0(names(groups), " = ", unlist(groups))),
                  collapse = ", ")
    stop(sprintf("ard_value(): %d rows of the ARD are %s, not one.", sum(k), what),
         call. = FALSE)
  }
  i <- which(k)
  v <- if (is.list(ard$stat)) ard$stat[[i]] else ard$stat[i]
  if (!length(v) || is.na(v[[1L]])) return(na)
  if (!is.null(digits)) return(fmt_num(v[[1L]], digits, na = na))
  f <- if ("stat_fmt" %in% names(ard)) {
    if (is.list(ard$stat_fmt)) ard$stat_fmt[[i]] else ard$stat_fmt[i]
  }
  if (!length(f) || is.na(f[[1L]])) as.character(v[[1L]]) else as.character(f[[1L]])
}

# Statistics of an ARD as a data frame: a row per group (and level of the
# variable), a column per statistic (its value).  `by` names the group
# columns kept (by their variables' names: TRT01A); the variable's levels
# are a column of the variable's name; several analyses or variables add
# their columns `analysis_id`, `variable`.  A group column whose levels the
# ARD holds as a factor is a factor in their order; levels that are all
# numbers stay text, for as.numeric() to read.
#   ard_stats(ard, "KM", "time", "n.risk", by = "TRT01A")  # TRT01A, time, n.risk
ard_stats <- function(ard, analysis_id, variable = NULL, stats, by = NULL) {
  chr <- function(x) {
    if (!is.list(x)) return(as.character(x))
    vapply(x, function(v) if (length(v)) as.character(v[[1L]]) else NA_character_, "")
  }
  num <- function(x) suppressWarnings(as.numeric(chr(x)))
  k <- ard$analysis_id %in% analysis_id & ard$stat_name %in% stats
  if (!is.null(variable)) k <- k & ard$variable %in% variable
  a <- ard[k, , drop = FALSE]
  if (!nrow(a)) {
    stop(sprintf("ard_stats(): the ARD has no rows of %s, %s.",
                 paste(analysis_id, collapse = ", "), paste(stats, collapse = ", ")),
         call. = FALSE)
  }
  gcols <- grep("^group[0-9]+$", names(a), value = TRUE)
  if (is.null(by)) by <- unique(stats::na.omit(unlist(lapply(gcols, function(g) chr(a[[g]])))))
  keys <- data.frame(row.names = seq_len(nrow(a)))
  if (length(unique(a$analysis_id)) > 1L) keys$analysis_id <- a$analysis_id
  for (g in by) {
    v <- rep(NA_character_, nrow(a))
    lev <- character()
    for (col in gcols) {
      at <- chr(a[[col]]) %in% g
      l <- a[[paste0(col, "_level")]][at]
      v[at] <- chr(l)
      lev <- c(lev, unlist(lapply(if (is.list(l)) l else list(l), levels)))
    }
    lev <- unique(lev)
    ordered <- length(lev) && all(is.na(v) | v %in% lev) && anyNA(suppressWarnings(as.numeric(lev)))
    keys[[g]] <- if (ordered) factor(v, intersect(lev, v)) else v
  }
  vars <- unique(a$variable)
  if (length(vars) > 1L) keys$variable <- a$variable
  if ("variable_level" %in% names(a)) {
    lv <- chr(a$variable_level)
    if (!all(is.na(lv))) {
      nm <- if (length(vars) == 1L) vars else "level"
      keys[[nm]] <- if (all(is.na(lv) | !is.na(num(a$variable_level)))) num(a$variable_level) else lv
    }
  }
  id <- do.call(paste, c(lapply(keys, as.character), list(sep = "\r")))
  if (!ncol(keys)) id <- rep("", nrow(a))
  first <- !duplicated(id)
  out <- keys[first, , drop = FALSE]
  for (s in stats) {
    at <- a$stat_name == s
    out[[s]] <- num(a$stat)[at][match(id[first], id[at])]
  }
  rownames(out) <- NULL
  out
}

# A report's own ARD file (ext "rds") or its record (ext "csv"), in the
# fixed place of the reports' ARDs, output/ard/report/: the id with any
# character but a letter, a digit, `.`, `_` or `-` as `_`, as its ARD
# program's name
report_ard_file <- function(report_id, ext = "rds") {
  file.path("output", "ard", "report",
            paste0(gsub("[^A-Za-z0-9._-]", "_", report_id), ".", ext))
}

# The fingerprint of a report's ARD definition as its record
# (output/ard/report/<id>.csv) holds it from when its ARD was built (""
# when none was)
ard_fingerprint <- function(report_id) {
  f <- report_ard_file(report_id, "csv")
  if (!file.exists(f)) return("")
  st <- utils::read.csv(f, colClasses = "character")
  d <- st$definition[st$output_id == report_id]
  if (!length(d) || is.na(d[1L])) "" else d[1L]
}

# One report's ARD, from its own file (what save_ard() wrote), or the
# program stops: no file says which ARD program to run first; a file with no
# rows says that no record meets the report's analysis set and `where`.
# What a program reading a report's ARD calls, its own or another
# report's.
#   ard <- read_ard("T-14-2-1")
read_ard <- function(report_id) {
  if (!is.character(report_id) || length(report_id) != 1L || is.na(report_id)) {
    stop("read_ard(): `report_id` is one output id.", call. = FALSE)
  }
  prog <- file.path("programs", "ard",
                    paste0(gsub("[^A-Za-z0-9._-]", "_", report_id), ".R"))
  f <- report_ard_file(report_id)
  if (!file.exists(f)) {
    stop(sprintf("There is no ARD of %s (%s): run %s first.", report_id, f, prog),
         call. = FALSE)
  }
  ard <- readRDS(f)
  if (!nrow(ard)) {
    stop(sprintf("The ARD of %s has no rows: no record meets its analysis set and `where`.", report_id),
         call. = FALSE)
  }
  ard
}

# The md5 of a setup file as an ARD depends on it ("" when the file is not
# there): of study_setup.R its common and ARD sections only -- from its
# line "# ==== common:" to its line "# ==== page:" -- so a change of the
# reports' page (the font, a header) does not mark the ARDs outdated; of a
# file without those lines, the whole file
setup_md5 <- function(file) {
  if (!file.exists(file)) return("")
  b <- readBin(file, "raw", file.size(file))
  from <- grepRaw("\n# ==== common:", b, fixed = TRUE)
  to <- grepRaw("\n# ==== page:", b, fixed = TRUE)
  if (length(from) && length(to) && to > from) {
    tmp <- tempfile(fileext = ".R")
    on.exit(unlink(tmp), add = TRUE)
    writeBin(b[(from + 1L):to], tmp)
    file <- tmp
  }
  unname(tools::md5sum(file))
}

# One report's ARD (the object named `ard`) into its own file,
# output/ard/report/<id>.rds, and what was built into its record next to
# it, <id>.csv: the report, its definition's fingerprint, when, how many
# rows, and the md5 of the files `sources` names (the study's setup:
# option tflspec.ard_sources; of study_setup.R its common and ARD
# sections, setup_md5()).  No other report's file is read or written: the
# study ARD is collect_ard() of these files.
save_ard <- function(ard, report_id, definition = NA_character_,
                     sources = getOption("tflspec.ard_sources")) {
  f <- report_ard_file(report_id)
  dir.create(dirname(f), recursive = TRUE, showWarnings = FALSE)
  tmp <- paste0(f, ".tmp")
  saveRDS(ard, tmp)
  if (!file.rename(tmp, f)) {
    stop(sprintf("save_ard(): %s could not be written (is it open elsewhere?).", f),
         call. = FALSE)
  }
  row <- data.frame(output_id = report_id, definition = definition,
                    built = format(Sys.time(), "%Y-%m-%d %H:%M:%S"),
                    rows = as.character(nrow(ard)), error = "",
                    stringsAsFactors = FALSE)
  for (k in names(sources)) {
    row[[k]] <- setup_md5(sources[[k]])
  }
  utils::write.csv(row, report_ard_file(report_id, "csv"), row.names = FALSE)
  cat(sprintf("%s: %d rows into %s\n", report_id, nrow(ard), f))
  invisible(ard)
}

# The study ARD: every report's ARD file (output/ard/report/<id>.rds)
# bound into output/ard/ard.rds -- those of `ids` first, in that order
# (the order the run made them), then any other in the files' order -- and
# the reports' records (<id>.csv) bound into output/ard/ard_status.csv.
# Nothing is computed: the study ARD is the reports' files as they are.  A
# run calls it once, at its end; the files of the reports are left as they
# are.
#   collect_ard()
collect_ard <- function(ids = NULL) {
  dir <- file.path("output", "ard", "report")
  files <- list.files(dir, "[.]rds$", full.names = TRUE)
  if (length(ids)) {
    want <- report_ard_file(unique(ids))
    files <- c(want[want %in% files], sort(setdiff(files, want)))
  }
  ard <- do.call(dplyr::bind_rows, lapply(files, readRDS))
  if (is.null(ard)) ard <- data.frame()
  saveRDS(ard, file.path("output", "ard", "ard.rds"))
  recs <- list.files(dir, "[.]csv$", full.names = TRUE)
  if (length(ids)) {
    want <- report_ard_file(unique(ids), "csv")
    recs <- c(want[want %in% recs], sort(setdiff(recs, want)))
  }
  st <- lapply(recs, utils::read.csv, colClasses = "character")
  cols <- unique(unlist(lapply(st, names)))
  st <- lapply(st, function(s) {
    for (k in setdiff(cols, names(s))) s[[k]] <- rep("", nrow(s))
    s[cols]
  })
  st <- if (length(st)) do.call(rbind, st) else
    data.frame(output_id = character(), definition = character(), built = character(),
               rows = character(), error = character(), stringsAsFactors = FALSE)
  utils::write.csv(st, file.path("output", "ard", "ard_status.csv"), row.names = FALSE)
  cat(sprintf("the study ARD: %d report(s), %d rows into output/ard/ard.rds\n",
              length(files), nrow(ard)))
  invisible(ard)
}
