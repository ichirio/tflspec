# The function dictionary's recorded differences (inst/dict/arg_changes.csv,
# written by data-raw/dict/, tflspec#1075): each holds in the environment
# the tests run in.  At a package's oldest supported version an argument
# recorded as added is not there yet and one recorded as removed still is;
# at a newer version, the other way round.  A package that did not change
# has no row and needs nothing.  (Whether a newer release made a difference
# that has no row is the dict-drift workflow's comparison of the two
# environments.)

test_that("two environments alike make no row; a difference makes one", {
  d <- tflspec:::.dict_arg_changes
  row <- function(pkg, ver, fn, arg) {
    data.frame(package = pkg, version = ver, fn = fn, arg = arg, pos = seq_along(arg), default = "",
               required = FALSE, has_dots = FALSE, stringsAsFactors = FALSE)
  }
  old <- rbind(row("p", "1.0", "f", c("x", "a", "b")), row("p", "1.0", "g", ""), row("q", "1.0", "h", "x"))
  expect_identical(nrow(d(old, old)), 0L)
  # a new version that changes nothing: still no row
  expect_identical(nrow(d(old, transform(old, version = "2.0"))), 0L)
  new <- rbind(row("p", "2.0", "f", c("x", "a", "c")), row("p", "2.0", "k", "y"),
               row("q", "1.0", "h", "x"))
  ch <- d(old, new)
  expect_identical(paste(ch$fn, ch$arg, ch$change),
                   c("f b removed", "f c added", "g  removed", "k  added"))
  expect_true(all(ch$min_version == "1.0"))
  expect_named(ch, c("package", "fn", "arg", "change", "min_version"))
  # a package only one environment has is not a change
  expect_identical(nrow(d(old, old[old$package == "p", ])), 0L)
})

test_that("the oldest environment takes each package from the one with its lowest version", {
  row <- function(pkg, ver, arg) {
    data.frame(package = pkg, version = ver, fn = "f", arg = arg, pos = seq_along(arg), default = "",
               required = FALSE, has_dots = FALSE, stringsAsFactors = FALSE)
  }
  a <- rbind(row("p", "3.5.2", c("x", "old")), row("q", "0.9.0", "x"))
  b <- rbind(row("p", "4.0.3", "x"), row("q", "0.8.0", c("x", "old")))
  o <- tflspec:::.dict_oldest(list(a, b))
  expect_identical(o$version, c("3.5.2", "3.5.2", "0.8.0", "0.8.0"))
  expect_identical(o$arg, c("x", "old", "x", "old"))
  expect_named(o, names(a))
})

test_that("each recorded difference holds in this environment", {
  skip_on_cran()
  ch <- tflspec:::.dict_arg_changes_file()
  expect_named(ch, c("package", "fn", "arg", "change", "min_version"))
  bad <- character()
  for (pkg in unique(ch$package)) {
    if (!requireNamespace(pkg, quietly = TRUE)) next
    rows <- ch[ch$package == pkg, , drop = FALSE]
    at_min <- utils::packageVersion(pkg) == rows$min_version[1L]
    for (i in seq_len(nrow(rows))) {
      fm <- tflspec:::.dict_fn_formals(pkg, rows$fn[i])
      has <- if (nzchar(rows$arg[i])) !is.null(fm) && rows$arg[i] %in% fm$arg else !is.null(fm)
      want <- if (at_min) rows$change[i] == "removed" else rows$change[i] == "added"
      if (!identical(has, want)) {
        bad <- c(bad, sprintf("%s::%s(%s) %s since %s: %s in %s", pkg, rows$fn[i], rows$arg[i], rows$change[i],
                              rows$min_version[i], if (has) "present" else "absent",
                              utils::packageVersion(pkg)))
      }
    }
  }
  expect_identical(bad, character())
})

test_that("the dictionary's functions and arguments are read from their packages", {
  sc <- tflspec:::.dict_scope()
  expect_named(sc, c("package", "fn", "from"))
  expect_false(any(sc$package == "tflspec"))
  expect_true(all(c("schema", "ard") %in% sc$from))
  f <- tflspec:::.dict_fn_formals("cards", "ard_summary")
  skip_if(is.null(f), "cards is not installed")
  expect_true(all(c("ard_summary", "ard_summary.data.frame") %in% f$fn))
  expect_identical(f$pos[f$fn == "ard_summary"], seq_len(sum(f$fn == "ard_summary")))
  expect_null(tflspec:::.dict_fn_formals("cards", "no_such_function_1075"))
  r <- tflspec:::.dict_drift_report()
  expect_named(r, c("curated", "uncurated"))
})
