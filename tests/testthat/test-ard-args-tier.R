# inst/ard/args.csv's display attribute (`tier`) and tfl_ard_args()'s input
# and tier (tflspec#1395)

test_that("every args.csv row names a real argument, its tier key or folded", {
  skip_if_not_installed("cards")
  skip_if_not_installed("cardx")
  d <- tflspec:::.ard_catalog_csv("args.csv")
  expect_true("tier" %in% names(d))
  expect_true(all(d$tier %in% c("key", "usual", "other")))
  own <- d[d$call != "*", , drop = FALSE]
  # (an older cards / cardx than the catalog is written for may not have a
  # row's function or argument yet, as in test-ard-functions.R)
  written_for <- c(cards = "0.9.0", cardx = "0.3.4")
  for (i in seq_len(nrow(own))) {
    fm <- tflspec:::.ard_formals(own$call[i])
    pkg <- sub("::.*$", "", own$call[i])
    if (utils::packageVersion(pkg) < written_for[[pkg]] && !own$arg[i] %in% names(fm)) next
    expect_false(is.null(fm), info = own$call[i])
    expect_true(own$arg[i] %in% names(fm), info = paste(own$call[i], own$arg[i]))
  }
})

test_that("SR1342 tfl_ard_args() gives each argument's input and tier", {
  skip_if_not_installed("cards")
  a <- tfl_ard_args("cards::ard_summary")
  expect_identical(tail(names(a), 2L), c("input", "tier"))
  expect_true(all(a$input %in% c("pick", "text", "r")))
  expect_true(all(a$tier %in% c("required", "key", "usual", "other")))
  tier <- setNames(a$tier, a$arg)
  expect_identical(unname(tier[c("by", "statistic")]), rep("key", 2L))
  # (an argument with no default: required)
  expect_identical(unname(tier["variables"]), "required")
  expect_identical(unname(tier["fmt_fun"]), "usual")
  expect_identical(unname(tier["data"]), "required")
  input <- setNames(a$input, a$arg)
  expect_identical(unname(input[c("by", "statistic", "fmt_fun")]), c("pick", "pick", "r"))
  # (a company's row may set the tier)
  withr::local_options(tflspec.ard_args = data.frame(call = "cards::ard_summary", arg = "fmt_fun",
                                                     kind = "code", tier = "key"))
  b <- tfl_ard_args("cards::ard_summary")
  expect_identical(b$tier[b$arg == "fmt_fun"], "key")
})
