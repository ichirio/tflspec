# What a template alone decides is made once for it, not for each report on it

test_that("a changed report on the same template asks its names and what reaches R no second time", {
  n <- c(refs = 0L, reach = 0L)
  refs <- .tpl_refs
  reach <- .tpl_reach_core_now
  local_mocked_bindings(
    .tpl_refs = function(...) { n[["refs"]] <<- n[["refs"]] + 1L; refs(...) },
    .tpl_reach_core_now = function(...) { n[["reach"]] <<- n[["reach"]] + 1L; reach(...) })
  y <- list(label = "kept once", params = list(by = list(default = "ARM")),
            derive = list(txt = list(paste = list("{by}"))), content = list(list(plan_x = list(a = "{by} {typo_here}"))))
  first <- .tpl_undefined(y)
  expect_identical(first$name, "typo_here")
  made <- n
  expect_identical(.tpl_undefined(y), first)
  expect_identical(.tpl_reach_core(list(y)), .tpl_reach_core(list(y)))
  expect_identical(n[["refs"]], made[["refs"]])
  expect_identical(n[["reach"]], made[["reach"]] + 1L)
  # another definition is asked anew
  y$params$typo_here <- list(default = "x")
  expect_identical(nrow(.tpl_undefined(y)), 0L)
  expect_identical(n[["refs"]], made[["refs"]] + 1L)
})
