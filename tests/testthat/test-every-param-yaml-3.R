# Every param of every template through the YAML files and into the code: part 3 of 3
# (helper-every-param-walk.R).  Fictional data only.

test_that("every template param survives the YAML file and reaches the code (part 3 of 3)", {
  skip_on_cran()
  skip_if_not_installed("haven")
  ep_walk_part(3)
})
