# ============================================================================
# The sentences of the check's warnings, as a template and its values
# ============================================================================
#
# A row of tfl_check_spec() that an app shows in another language carries its
# sentence as a fixed template and the values it fills in (the same two go to
# tfl_check_findings()'s `template` and `args`).  The row's own text is the
# template filled, so a person who reads the row sees the sentence the app
# translates.  `.check_sentences` is the one list of them: the app keeps a
# Japanese sentence for each, with the same slots (a test there).
#
# Slots are `%s` (a count is passed as text); a language may put a slot in
# another order with `%2$s`.

.check_sentences <- c(
  reads_all = paste0("data row `%s` (%s) reads every subject of the dataset: it has no `subjects_in`, ",
                     "and only a subjects row named `adsl_sub` is kept to by default; the report's set ",
                     "stands on `%s`. Write `subjects_in: %s` to keep to the set, or ",
                     "`subjects_in: none` if every subject is meant."),
  no_set_listing = paste0("the listing reads subjects' records and has no analysis set: write `population:` on its ",
                          "data or its analysis data rows (a population of spec/data.yml)"),
  no_set_figure = paste0("the figure reads subjects' records and has no analysis set: write `population:` on its ",
                         "data or its analysis data rows (a population of spec/data.yml)"),
  toc_only = paste0("the TOC says analysis set %s and the report's data names none: the report reads all subjects, and ",
                    "the sheets do not keep the TOC's line; write `population: %s` on its data (a table's: on its ",
                    "subjects row, tfl_set_report_set()), or remove it from the TOC"),
  K40 = paste0("the report's `then:` of the data row `%s` has the step of the template %s, `%s`, written out: ",
               "it runs twice (the program is made as written). Take it out of the report's `then:`, ",
               "or leave it if it is meant twice."),
  K41_set = paste0("the page names analysis set %s, but the data the analyses read (%s) are not kept to it. ",
                   "As they stand, the numbers are of the set %s. Write `population: %s` on %s, ",
                   "or change the analyses' `data:` to %s."),
  K41_all = paste0("the page names analysis set %s, but the data the analyses read (%s) are not kept to it. ",
                   "As they stand, the numbers are of every subject of the dataset. Write `population: %s` on %s, ",
                   "or change the analyses' `data:` to %s."),
  partner_none = paste0("%s: %s has %s as its numeric partner, but they are not one to one (a value has no number): ",
                        "the values stay in the order they are in, not in %s's"),
  partner_value = paste0("%s: %s has %s as its numeric partner, but they are not one to one (`%s` has more than one ",
                         "number): the values stay in the order they are in, not in %s's"),
  partner_number = paste0("%s: %s has %s as its numeric partner, but they are not one to one (the number %s is of ",
                          "more than one value): the values stay in the order they are in, not in %s's"),
  n_records_group = paste0("n counts records, not subjects, in %s of %s group%s: e.g. %s has %s records of %s subjects ",
                           "(subject: %s; groups: %s). Check the subject variable, the group variables, the data ",
                           "row's where, and duplicates in the data."),
  n_records_rows = paste0("n counts records, not subjects, in %s of %s group%s: e.g. the analysis's rows have %s records ",
                          "of %s subjects (subject: %s; groups: %s). Check the subject variable, the group variables, ",
                          "the data row's where, and duplicates in the data."),
  n_records_group_over = paste0("n counts records, not subjects, in %s of %s group%s: e.g. %s has %s records of %s subjects ",
                                "(subject: %s; groups: %s). Check the subject variable, the group variables, the data ",
                                "row's where, and duplicates in the data.",
                                " Its denominator, %s, has one row a subject: the percentage is of records ",
                                "over subjects (`method: subjects` counts the subjects)."),
  n_records_rows_over = paste0("n counts records, not subjects, in %s of %s group%s: e.g. the analysis's rows have %s records ",
                               "of %s subjects (subject: %s; groups: %s). Check the subject variable, the group variables, ",
                               "the data row's where, and duplicates in the data.",
                               " Its denominator, %s, has one row a subject: the percentage is of records ",
                               "over subjects (`method: subjects` counts the subjects)."),
  n_own_rows = paste0("the rows of %s are made by its own R and are counted as records, over the records of its ",
                      "denominator, %s. To count subjects on both sides write `method: subjects`."),
  param_texts = "PARAMCD `%s`: PARAM has %s texts in %s (%s), so the code is shown.",
  param_same = paste0("PARAMCD %s: one and the same PARAM (`%s`) in %s, so a code of them that no code list ",
                      "labels is shown as it is."),
  K36 = paste0("`%s`: the data and the code list of %s have no %s. The values there are %s. ",
               "Change it with `where` in the report."),
  K36_more = paste0("`%s`: the data and the code list of %s have no %s. The values there are %s and others. ",
                    "Change it with `where` in the report."),
  K37 = "%s: `%s` is not a column of %s (the condition `%s`).",
  K37_near = "%s: `%s` is not a column of %s (the condition `%s`). Did you mean `%s`?",
  K38 = "%s: a blank of `%s` is asked for (`~`), and %s has no blank `%s`.",
  K39 = paste0("%s: `%s` replaces the template's own condition `%s`, and does not read %s: ",
               "that part of the default no longer applies. Write it into `%s` too if it should."),
  K31_unlisted = paste0("%s: the data have %s that the study's code list %s (spec/defaults.yml) does not list; ",
                        "they come after the listed ones."),
  K31_unlisted_more = paste0("%s: the data have %s and others that the study's code list %s (spec/defaults.yml) ",
                             "does not list; they come after the listed ones."),
  K31_none = "%s: the study's code list %s (spec/defaults.yml) has none of the data's values (%s); it is not applied.",
  K31_none_more = paste0("%s: the study's code list %s (spec/defaults.yml) has none of the data's values ",
                         "(%s and others); it is not applied."),
  no_step = paste0("`%s`: the param `%s` has no `step:`: write `step:` and one of %s ",
                   "(the step where a person sets it)."),
  odd_step = "`%s`: the param `%s` has `step: %s`: it is one of %s.")

# A row said by a fixed sentence and its values (see above): its text is the
# template filled; the place a screen opens stays the row's own.
# `...`: the row's other columns (.check_rows()).
.check_say <- function(template, args, ...) {
  args <- as.character(unlist(args))
  row <- .check_rows(message = do.call(sprintf, c(list(template), as.list(args))), ...)
  .check_run$fields[[.check_field_key(row)]] <- list(template = template, args = args)
  row
}
