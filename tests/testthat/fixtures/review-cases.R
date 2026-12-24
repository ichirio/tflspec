# The review's rules, one case each: one change to the clean study of
# helper-review.R (`edit`) and the row the review must give for it
# (`rule`, `output_id`, `sheet`, `row`, `field`).  test-review.R fails for a
# rule of tfl_review_rules() that no case here expects.  (The study review's
# rules against the data and the ARD run, and their cases, are tflplanner's.)
rc <- function(rule, edit, output_id, sheet, row, field, level = NULL) {
  list(rule = rule, edit = edit, output_id = output_id, sheet = sheet,
       row = row, field = field, level = level)
}

list(
  rc("S01", function(s) { s$spec$tables$stats <- c("bogus", NA); s },
     "T-1", "tables", "", "stats"),
  rc("S01", function(s) { s$ard$analyses$method[2] <- "not a method!"; s },
     "T-1", "analyses", "AGE", "method"),
  rc("S01", function(s) { s$listings$listing_cols$align <- c("middle", NA); s },
     "L-1", "listing_cols", "1", "align"),
  rc("C01", function(s) {
       s$spec$codelists <- rbind(s$spec$codelists,
         data.frame(output_id = "T-1", variable = "RACE", value = "WHITE", order = 1))
       s
     }, "T-1", "codelists", "RACE", "variable"),
  rc("A06", function(s) { s$ard$analyses$variables[3] <- "SEX | TRT01A"; s },
     "T-1", "analyses", "SEX", "by"),
  rc("A08", function(s) { s$ard$analyses$statistics[3] <- "n | mean"; s },
     "T-1", "analyses", "SEX", "statistics"),
  rc("A15", function(s) { s$ard$analyses$by[2] <- "context"; s },
     "T-1", "analyses", "AGE", "by", level = "error"),
  rc("T01", function(s) { s$spec$tables$cols[1] <- "TRT01P"; s },
     "T-1", "tables", "", "cols"),
  rc("T02", function(s) {
       s$spec$variables <- rbind(s$spec$variables,
         data.frame(output_id = "T-1", variable = "BMI", label = "BMI"))
       s
     }, "T-1", "variables", "BMI", "variable"),
  rc("T03", function(s) {
       s$spec$cells <- rbind(s$spec$cells,
         data.frame(output_id = "T-1", variable = "SEX", row = "Mean", template = "{mean}"))
       s
     }, "T-1", "cells", "SEX /  / Mean", "template"),
  rc("T04", function(s) {
       s$spec$cells <- rbind(s$spec$cells,
         data.frame(output_id = "T-1", variable = "WEIGHT", row = "n", template = "{N}"))
       s
     }, "T-1", "cells", "WEIGHT /  / n", "variable"),
  rc("T05", function(s) {
       s$spec$digits <- rbind(s$spec$digits,
         data.frame(output_id = "T-1", variable = NA, statistic = "median", digits = 1))
       s
     }, "T-1", "digits", " / median", "statistic"),
  rc("T09", function(s) { s$spec$tables$cols[2] <- NA; s },
     "T-2", "tables", "", "cols", level = "hand"),
  rc("T10", function(s) { s$spec$cells <- s$spec$cells[0, ]; s },
     "T-2", "cells", "", "", level = "hand"),
  rc("L01", function(s) { s$listings$listing_cols <- s$listings$listing_cols[0, ]; s },
     "L-1", "listings", "", "", level = "hand")
)
