# tfl_review_spec(): the rules of the catalog, each with a case that makes
# it fire (fixtures/review-cases.R), on a study it finds nothing wrong with
# (helper-review.R).

.rv_cases <- function() source(test_path("fixtures", "review-cases.R"))$value

.rv_case_review <- function(cs) .rv_review(cs$edit(.rv_study()))

test_that("the clean study has nothing to review", {
  expect_identical(nrow(.rv_review(.rv_study())), 0L)
})

test_that("SR0439 every rule tflspec runs has a case, and every case gives its row", {
  cat <- tfl_review_rules()
  # (U01-U05: tfl_check_code()'s, test-code-check.R)
  mine <- setdiff(cat$rule[cat$checked_by == "tflspec"], c("review", paste0("U0", 1:5)))
  cases <- .rv_cases()
  expect_identical(setdiff(mine, vapply(cases, `[[`, "", "rule")), character(0),
                   info = "rules of the catalog no case makes fire")
  for (cs in cases) {
    r <- .rv_case_review(cs)
    hit <- r[r$rule == cs$rule & r$sheet == cs$sheet & r$row == cs$row &
               r$field == cs$field &
               ((is.na(cs$output_id) & is.na(r$output_id)) |
                  (!is.na(r$output_id) & r$output_id %in% cs$output_id)), , drop = FALSE]
    expect_true(nrow(hit) >= 1L, info = paste(cs$rule, cs$sheet, cs$row, cs$field,
                                               "--", paste(r$rule, r$sheet, r$row, r$field,
                                                           collapse = "; ")))
    if (!is.null(cs$level) && nrow(hit)) {
      expect_identical(hit$level[1L], cs$level, info = cs$rule)
    }
    expect_true(all(r$rule %in% c(cat$rule)), info = cs$rule)
  }
})

test_that("SR1328 the catalog is whole: levels, areas, a message for each rule", {
  cat <- tfl_review_rules()
  expect_named(cat, c("rule", "level", "area", "needs", "checked_by", "message", "hint"))
  expect_false(anyDuplicated(cat$rule) > 0L)
  expect_true(all(cat$level %in% c("error", "check", "hand")))
  # (one report's definition and the catalogs: the rules that need the
  # study's data or its ARD run are tflplanner's study review)
  expect_true(all(cat$needs %in% c("spec", "catalog")))
  expect_true(all(cat$checked_by == "tflspec"))
  expect_true(all(nzchar(cat$message)))
})

test_that("SR1329 SR0436 each row's message is its template filled with its values", {
  cat <- tfl_review_rules()
  tp <- tfl_review_templates()
  expect_named(tp, c("rule", "name", "template"))
  # (T06, T07, L02: the sentences tfl_check_ard() says too; their rules are
  # tflplanner's study review's)
  expect_true(all(tp$rule %in% c(cat$rule, "T06", "T07", "L02")))
  expect_false(anyDuplicated(tp$template) > 0L)
  # the rules whose message is the whole sentence, with words of their own
  own <- "L01"
  for (cs in .rv_cases()) {
    r <- .rv_case_review(cs)
    for (i in seq_len(nrow(r))) {
      expect_identical(r$message[i], do.call(sprintf, c(list(r$template[i]), as.list(r$args[[i]]))),
                       info = paste(r$rule[i], r$message[i]))
      if (r$rule[i] %in% own) {
        expect_false(identical(r$template[i], "%s"), info = paste(r$rule[i], r$message[i]))
        expect_true(r$template[i] %in% tp$template[tp$rule == r$rule[i]],
                    info = paste(r$rule[i], r$message[i]))
      } else if (r$rule[i] %in% cat$rule) {
        expect_identical(r$template[i], cat$message[cat$rule == r$rule[i]], info = r$rule[i])
      }
    }
  }
  # the one the cases do not make: a column without vars
  s <- .rv_study()
  s$listings$listing_cols$vars[2] <- NA
  r <- tfl_review_spec(s$spec, s$ard, s$listings)
  expect_identical(r$template[r$rule == "L01"], "listing %s, column %s: no `vars`")
  expect_identical(r$args[r$rule == "L01"], list(c("L-1", "2")))
})

test_that("SR0440 the shape: columns, sort, summary, print, narrowing", {
  s <- .rv_study()
  s$spec$tables$cols[2] <- NA                   # T09, hand
  s$spec$tables$stats <- c("bogus", NA)         # S01, error
  s$ard$analyses$variables[3] <- "SEX | TRT01A" # A06, check
  r <- tfl_review_spec(s$spec, s$ard, s$listings)
  expect_s3_class(r, "tfl_review")
  expect_named(r, c("output_id", "level", "area", "sheet", "row", "field",
                    "message", "template", "hint", "rule", "draft", "args", "fix"))
  expect_identical(r$level, c("error", "check", "hand"))
  expect_false(any(r$draft))
  sm <- summary(r)
  expect_identical(sm$output_id, c("T-1", "T-2"))
  expect_identical(sm$error + sm$check + sm$hand, c(2L, 1L))
  expect_output(print(r), "1 error, 1 to check, 1 to set by hand")
  expect_identical(tfl_review_spec(s$spec, s$ard, output_id = "T-2")$rule, "T09")
  expect_identical(tfl_review_spec(s$spec, s$ard, rules = "A06")$rule, "A06")
  expect_identical(tfl_review_spec(s$spec, s$ard, rules = "table")$rule,
                   c("S01", "T09"))
})

test_that("what cannot be read is one row, and a failing rule never loses the review", {
  r <- tfl_review_spec(spec = "not sheets", ard = 1)
  expect_identical(r$rule, c("S01", "S01"))
  expect_identical(r$area, c("spec", "spec"))
  local_mocked_bindings(.rule_a06 = function(x) stop("boom"))
  s <- .rv_study()
  r <- tfl_review_spec(s$spec, s$ard)
  expect_identical(r$rule, "review")
  expect_match(r$message, "A06 could not be run: boom")
})

test_that("an invalid ARD definition is reviewed as its sheets", {
  s <- .rv_study()
  s$ard$analyses$analysis_id[2] <- NA
  s$ard$populations$population_id <- NA
  expect_error(tfl_ard_spec(s$ard), "not valid")
  r <- tfl_review_spec(ard = s$ard)
  expect_true(all(r$rule == "S01"))
  expect_true(nrow(r) >= 2L)
})

test_that("the constructors' conditions carry the problems as rows", {
  s <- .rv_study()
  s$ard$analyses$method[2] <- "not a method!"
  s$ard$analyses$population_id <- c(NA, NA, "FAS", NA, NA)
  s$ard$analyses$data[3] <- NA
  e <- tryCatch(tfl_ard_spec(s$ard), error = function(e) e)
  expect_s3_class(e, "tflspec_spec_error")
  expect_identical(e$problems$row, c("AGE", "SEX"))
  expect_identical(e$problems$field, c("method", "population_id"))
  expect_identical(conditionMessage(e), paste(c("The ARD definition is not valid:",
                                                e$problems$message), collapse = "\n  "))
  # the table definition stops on its first, as it did
  sp <- s$spec
  sp$cells$template[1] <- NA
  sp$digits$digits[2] <- "x"
  e <- tryCatch(tfl_table_spec(sp), error = function(e) e)
  expect_s3_class(e, "tflspec_table_spec_error")
  expect_identical(conditionMessage(e), e$problems$message[1L])
  expect_identical(e$problems$sheet, c("digits", "cells"))
  expect_identical(e$problems$row, c(" / sd", "continuous /  / n"))
  # the listings, all of them
  l <- s$listings
  l$listing_cols$align <- c("middle", "top")
  e <- tryCatch(tfl_listing_spec(l), error = function(e) e)
  expect_s3_class(e, "tflspec_listing_spec_error")
  expect_identical(e$problems$row, c("1", "2"))
})

test_that("the memos give what the work gives", {
  expect_identical(.split_bar("AGE | SEX "), c("AGE", "SEX"))
  expect_identical(.split_bar("AGE | SEX "), c("AGE", "SEX"))
  # R's own | inside parentheses or quotes, and ||, are not separators
  expect_identical(.split_bar('A = ifelse(is.na(X) | X != "Y", 1, 0) | B = paste("a|b") | C = X || Y'),
                   c('A = ifelse(is.na(X) | X != "Y", 1, 0)', 'B = paste("a|b")', "C = X || Y"))
  expect_identical(.split_bar(""), character())
  expect_identical(.split_bar("  "), character())
  expect_identical(.split_bar(NA), character())
  expect_identical(.fig_style_builtin(), .fig_style_builtin_make())
  # the user's style still over tflspec's own
  b <- .fig_style_builtin_make()
  own <- b
  own$colours$colour[1] <- "#123456"
  withr::local_options(tflspec.fig_style = own)
  expect_identical(tfl_fig_style()$colours$colour[1], "#123456")
})
