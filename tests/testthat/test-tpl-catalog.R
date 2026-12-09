# The templates' catalog: other collections' items

test_that("the catalog: every STF item once, templates registered", {
  cat <- tflspec:::.tpl_catalog()
  expect_true(all(cat$source %in% tflspec:::.tpl_sources))
  expect_true(all(cat$status %in% c("same", "close", "missing", "not_output")))
  expect_false("alias" %in% names(cat))
  tpl <- cat$template[!is.na(cat$template)]
  expect_true(all(tpl %in% tfl_templates()$name))
  # an item a template writes has one; one none writes yet has none
  expect_true(all(!is.na(cat$template[cat$status %in% c("same", "close")])))
  expect_true(all(is.na(cat$template[cat$status %in% c("missing", "not_output")])))
  stf <- tfl_templates(source = "FDA STF IG v2")
  expect_identical(sort(stf$item), sort(c(sprintf("T%02d", 1:60), sprintf("F%02d", 1:22))))
  expect_named(stf, c("source", "item", "title", "template", "status", "kind", "note"))
})

test_that("tfl_templates(): the templates; a collection's items", {
  tt <- tfl_templates()
  expect_false("aliases" %in% names(tt))
  own <- tfl_templates(source = "tflspec")
  expect_identical(sort(own$template), sort(tt$name))
  expect_error(tfl_templates(source = "FDA"), "one of")
})

test_that("a former alias is an unknown template; the tflplanner stubs are empty", {
  expect_error(tfl_template_expand("stf_t15_ae_common", list(population = "SAF")),
               "no template 'stf_t15_ae_common'; the templates: ")
  expect_error(tflspec:::.tpl_get("stf_t15_ae_common", "tfl_tpl()"),
               "tfl_tpl\\(\\): no template 'stf_t15_ae_common'; the templates: ")
  expect_error(tfl_tpl(list(), "stf_t15_ae_common"), "no template 'stf_t15_ae_common'")
  expect_null(tflspec:::.tpl_alias_target("stf_t15_ae_common", "tfl_tpl()"))
  a <- tflspec:::.tpl_aliases_of("ae_pt_freq")
  expect_identical(nrow(a), 0L)
  expect_identical(names(a), c("source", "item", "title", "alias", "template"))
  expect_true(all(vapply(a, is.character, NA)))
  expect_identical(tflspec:::.tpl_aliases_of("ae_pt_freq"), a)
})

test_that("the AI's list names a template once, with no aliases line", {
  l <- tflspec:::.ai_templates_list("table")
  expect_identical(sum(grepl("^- `ae_pt_freq`", l)), 1L)
  expect_false(any(grepl("aliases", l, fixed = TRUE)))
  p <- tflspec:::.ai_check_template(list(name = "stf_t15_ae_common",
                                         args = list(population = "SAF")), "T-1")
  expect_true(any(p$severity == "error"))
})

test_that("every collection is cited: its publication, version, date, URL and terms", {
  src <- tflspec:::.tpl_sources_table()
  cat <- tflspec:::.tpl_catalog()
  expect_true(all(unique(cat$source) %in% src$source))
  expect_false(any(is.na(src$document) | is.na(src$url) | is.na(src$accessed) | is.na(src$terms)))
  expect_true(all(grepl("^https://", src$url)))
  rs <- paste(tflspec:::.tpl_rd_sources(), collapse = "\n")
  expect_match(rs, "@section Sources:", fixed = TRUE)
  expect_match(rs, "fda.gov/media/187065", fixed = TRUE)
  expect_match(rs, "PhUSE CSS", fixed = TRUE)
  expect_match(rs, "CDISC ARS", fixed = TRUE)
  expect_match(rs, "not endorsed or recommended by FDA, PhUSE or CDISC", fixed = TRUE)
})
