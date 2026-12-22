# The compat walk's versions and patterns worked out once (0.0.24.9096):
# the same answers as worked out each time, for every target, and after
# the compat table changes

test_that("a changed compat table is not answered from the memo", {
  old <- .fig_registry$compat
  on.exit(.fig_registry$compat <- old, add = TRUE)
  cp <- .fig_compat()
  w <- .fig_compat_walk(list(fn = "geom_point"), "3.5", "x")
  # every row said to come from a version beyond any target
  .fig_registry$compat$from <- rep("9.9.0", nrow(cp))
  w2 <- .fig_compat_walk(list(fn = "geom_point"), "3.5", "x")
  expect_true(is.list(w2))
  key_old <- paste0("ge:3.5:", paste(cp$from, collapse = "|"))
  key_new <- paste0("ge:3.5:", paste(.fig_registry$compat$from, collapse = "|"))
  expect_false(identical(.gg_memo[[key_old]], .gg_memo[[key_new]]))
  expect_false(any(.gg_memo[[key_new]]))
})
