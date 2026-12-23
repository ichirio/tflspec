# A report's `where:` on a data row its template has too is added to the
# template's conditions, not replacing them (SR1379; SR1334 names it as its
# exception).  Fictional data only.

tb_resolve <- function(nm, extra_args = character(), own = character(), id = "X-1") {
  lines <- c(paste0("id: ", id), paste0("label: ", nm), ep_reports[[nm]], extra_args,
             if (length(own)) c("data:", own))
  f <- withr::local_tempfile(fileext = ".yml")
  writeLines(lines, f)
  tfl_template_resolve(tfl_read_output(f), study = NULL)
}
tb_row <- function(o, id) o$data[[match(id, vapply(o$data, function(r) as.character(unlist(r$id))[1L], ""))]]
# a row's condition as one line, without the comments that say whose each part is
tb_where <- function(r) {
  w <- as.character(unclass(.where_join(r$where)))
  gsub("\\s+", " ", trimws(gsub("# condition of [^\n]*\n?", "", w)))
}

test_that("SR1379 SR0804: a report's own where on the template's data row is added: the row's condition = the argument where", {
  rows <- c(f_km = "adtte_sub", f_km_fn = "adtte_sub", f_forest_hr = "adtte_sub", sample_km_fn = "adtte_sub",
            sample_km_hybrid = "adtte_sub", f_trend = "rec_sub", f_box = "rec_sub", t_by_visit = "rec_sub")
  conds <- c(f_km = "CNSR %in% c(0, 1)", f_km_fn = "CNSR %in% c(0, 1)", f_forest_hr = "CNSR %in% c(0, 1)",
             sample_km_fn = "CNSR %in% c(0, 1)", sample_km_hybrid = "CNSR %in% c(0, 1)",
             f_trend = "!is.na(AVAL)", f_box = "!is.na(AVAL)", t_by_visit = "!is.na(AVAL)")
  for (nm in names(rows)) {
    via_arg <- tb_resolve(nm, paste0("  where: !r '", conds[[nm]], "'"))
    via_row <- tb_resolve(nm, own = c(paste0("  - id: ", rows[[nm]]), paste0("    where: !r '", conds[[nm]], "'")))
    expect_identical(tb_where(tb_row(via_row, rows[[nm]])), tb_where(tb_row(via_arg, rows[[nm]])), info = nm)
    # the template's parameter condition is still there, first
    if (nm != "t_by_visit") expect_match(tb_where(tb_row(via_row, rows[[nm]])), "PARAMCD|param", info = nm)
  }
})

test_that("SR1379: the same condition stands once; `where: !unset` takes the template's away; code: replaces the row", {
  both <- tb_resolve("f_km", own = c("  - id: adtte_sub", "    where: !r PARAMCD == \"OS\""))
  expect_identical(tb_where(tb_row(both, "adtte_sub")), "PARAMCD == \"OS\"")
  # the written condition says whose each part is, and the program says what is meant when no record is left
  two <- tb_resolve("f_km", own = c("  - id: adtte_sub", "    where: !r CNSR %in% c(0, 1)"))
  w <- as.character(unclass(.where_join(tb_row(two, "adtte_sub")$where)))
  expect_match(w, "# condition of the template f_km\nPARAMCD == \"OS\" &\n# condition of the report\nCNSR %in% c(0, 1)", fixed = TRUE)
  step <- .where_none_step(w, "adtte_sub")
  expect_match(step, "no record meets all the conditions", fixed = TRUE)
  expect_match(step, "the template f_km: PARAMCD == ", fixed = TRUE)
  expect_match(step, "the report: CNSR %in% c(0, 1)", fixed = TRUE)
  expect_null(.where_none_step("PARAMCD == \"OS\"", "adtte_sub"))
  un <- tb_resolve("f_km", own = c("  - id: adtte_sub", "    where: !unset"))
  expect_null(tb_row(un, "adtte_sub")$where)
})

test_that("SR1379: .rows_over() adds where lists, template's conditions first", {
  base <- list(list(id = "r", where = list(tfl_r("P == 1"), tfl_r("Q == 2"))))
  x <- .rows_over(base, list(list(id = "r", where = tfl_r("C == 3"))), "report")$rows[[1L]]
  expect_identical(vapply(x$where, as.character, ""),
                   c("# condition of the template", "P == 1", "Q == 2", "# condition of the report", "C == 3"))
  x <- .rows_over(base, list(list(id = "r", where = tfl_r("Q == 2"))), "report")$rows[[1L]]
  expect_identical(vapply(x$where, as.character, ""), c("P == 1", "Q == 2"))
  # a template row with a single where (an argument's): both hold
  one <- list(list(id = "r", where = "{where}"))
  x <- .rows_over(one, list(list(id = "r", where = tfl_r("C == 3"))), "report")$rows[[1L]]
  expect_identical(vapply(x$where, as.character, ""),
                   c("# condition of the template", "{where}", "# condition of the report", "C == 3"))
  # code: replaces whole
  x <- .rows_over(base, list(list(id = "r", code = tfl_r("x"), where = tfl_r("C == 3"))), "report")$rows[[1L]]
  expect_identical(as.character(x$where), "C == 3")
})


test_that("SR1379: two conditions that differ only in blanks are one; a blank inside a string makes them two", {
  base <- list(list(id = "r", where = tfl_r("PARAMCD == \"OS\"")))
  one <- function(w) as.character(unclass(.where_join(.rows_over(base, list(list(id = "r", where = tfl_r(w))), "report")$rows[[1L]]$where)))
  clean <- function(x) trimws(gsub("\\s+", " ", gsub("# condition of [^\n]*\n", "", x)))
  expect_identical(clean(one("PARAMCD   ==   \"OS\"")), "PARAMCD == \"OS\"")
  expect_identical(clean(one("PARAMCD == 'OS'")), "PARAMCD == \"OS\"")
  expect_identical(clean(one("PARAMCD == \"O S\"")), "PARAMCD == \"OS\" & PARAMCD == \"O S\"")
})
