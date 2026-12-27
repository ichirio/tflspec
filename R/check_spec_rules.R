# Which rows of tfl_check_spec() only the user can settle (SR1369, K29).
#
# A draft (an AI's, a template's) can settle most rows: it writes the report
# again.  A few are about the study or the company -- the words a company
# prints in every page header, say -- that a report must not invent.  Those
# rows carry `settled_by = "user"` in the result of tfl_check_spec(); every
# other row has "".  A caller that sends a draft back (tflplanner's AI loop)
# sends it back for the unmarked rows only, and tells the person of the
# marked ones.
#
# One row of the table below a rule: `part` and `level` as the check row has
# them, `item` a regular expression the row's item matches, `why` the reason
# (for this file and the PR that adds a rule; not shown to the user).
.check_user_rules <- data.frame(
  part = c("page", "program"),
  item = c("^[{]COMPANY[}]$", "^package "),
  level = c("warning", "error"),
  why = c("the company's name and the study's status are the company's to give (options.yml tokens)",
          "a package that is not installed: the report is right, the person installs it"),
  stringsAsFactors = FALSE)

# `p`, tfl_check_spec()'s rows, with the column `settled_by` at the end:
# "user" for a row a rule of .check_user_rules says only the user can settle,
# "" for every other row
.check_settled_by <- function(p) {
  p$settled_by <- rep("", nrow(p))
  for (i in seq_len(nrow(.check_user_rules))) {
    r <- .check_user_rules[i, ]
    hit <- p$part == r$part & p$level == r$level & grepl(r$item, p$item)
    p$settled_by[hit] <- "user"
  }
  p
}
