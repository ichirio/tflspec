# The control group and the groups compared have one name in every template:
# `ref_group` and `compare` (t_hierarchy's risk difference, f_forest_hr's hazard
# ratios; f_km's `ref_group` as it was).  The old names (`risk_diff`,
# `risk_diff_arms`, `ref`, `comparison`) stop, naming the new ones.

cn_resolve <- function(name, ...) {
  tfl_template_resolve(list(id = "X", kind = if (grepl("f_", name)) "figure" else "table",
                            template = list(name = paste0("tflspec_v1/", name), ...)))
}
cn_stop <- function(name, ...) tryCatch({ cn_resolve(name, ...); NULL }, error = function(e) e)

test_that("SR1465 SR1323 SR1003 an old name of the control group or of the groups compared stops, with the lines to write", {
  hi <- list(from = "ADAE", by = "TRT01A")
  fo <- list(param = "OS", by = "TRT01A")
  # (t_hierarchy: risk_diff_arms [A, B] is A minus B: ref_group B, compare [A])
  e <- do.call(cn_stop, c(list("t_hierarchy"), hi, list(risk_diff = TRUE, risk_diff_arms = c("Drug X", "Control"))))
  expect_s3_class(e, "tflspec_old_form")
  expect_match(conditionMessage(e), "`risk_diff_arms`", fixed = TRUE)
  expect_match(conditionMessage(e), "`risk_diff`", fixed = TRUE)
  expect_match(conditionMessage(e), "write `ref_group: Control` and `compare: [Drug X]`", fixed = TRUE)
  e <- do.call(cn_stop, c(list("t_hierarchy"), hi, list(risk_diff_arms = c("Drug X", "Control"))))
  expect_match(conditionMessage(e), "write `ref_group: Control` and `compare: [Drug X]`", fixed = TRUE)
  # (the switch alone: the groups are not known; off: leave it out)
  e <- do.call(cn_stop, c(list("t_hierarchy"), hi, list(risk_diff = TRUE)))
  expect_match(conditionMessage(e), "`ref_group: <the control group>` and `compare: [<the group compared>]`", fixed = TRUE)
  e <- do.call(cn_stop, c(list("t_hierarchy"), hi, list(risk_diff = FALSE)))
  expect_match(conditionMessage(e), "leave it out", fixed = TRUE)
  # (f_forest_hr)
  e <- do.call(cn_stop, c(list("f_forest_hr"), fo, list(ref = "Control", comparison = "Drug X")))
  expect_s3_class(e, "tflspec_old_form")
  expect_match(conditionMessage(e), "write `ref_group: Control` and `compare: [Drug X]`", fixed = TRUE)
  e <- do.call(cn_stop, c(list("f_forest_hr"), fo, list(ref = "Control")))
  expect_match(conditionMessage(e), "write `ref_group: Control`", fixed = TRUE)
  e <- do.call(cn_stop, c(list("f_forest_hr"), fo, list(ref_group = "Control", comparison = "Drug X")))
  expect_match(conditionMessage(e), "write `compare: [Drug X]`", fixed = TRUE)
  # (the new names read)
  expect_no_error(do.call(cn_resolve, c(list("f_forest_hr"), fo, list(ref_group = "Control", compare = "Drug X"))))
  expect_no_error(do.call(cn_resolve, c(list("t_hierarchy"), hi, list(ref_group = "Control", compare = "Drug X"))))
})

test_that("SR1003 SR1323 compare is one group for now, and needs ref_group (t_hierarchy and f_forest_hr)", {
  e <- cn_stop("t_hierarchy", from = "ADAE", by = "TRT01A", ref_group = "Control", compare = c("Drug X", "Other"))
  expect_match(conditionMessage(e), "one group for now", fixed = TRUE)
  e <- cn_stop("t_hierarchy", from = "ADAE", by = "TRT01A", compare = "Drug X")
  expect_match(conditionMessage(e), "compare needs ref_group", fixed = TRUE)
  e <- cn_stop("f_forest_hr", param = "OS", by = "TRT01A", ref_group = "Control", compare = c("Drug X", "Other"))
  expect_match(conditionMessage(e), "one group for now", fixed = TRUE)
})
