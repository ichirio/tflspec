# A test of the CRAN set that uses a suggested package says so: its block has
# skip_if_not_installed() for it (or calls a function of the file or of a
# helper file that has), so that it skips, not fails, where the package is not
# installed (a CRAN machine's check may not have every one).  A static look,
# block by block, at the test_that() blocks of the listed files that run on CRAN:
# a `pkg::` or library(pkg) of a package of DESCRIPTION's Suggests (not one an
# import brings along) with no skip_if_not_installed / requireNamespace of its
# name in the block.  A suggested package used only inside a function the block
# calls is not seen here: the real guard is the CRAN set run with only the
# imports installed (nightly.yaml, job cran-set); this one names the file in a
# pull request.  (Runs from the source folder only: it needs DESCRIPTION and tools/.)

test_that("the blocks of the CRAN set skip for the suggested packages they use", {
  root <- normalizePath(test_path("..", ".."), mustWork = FALSE)
  skip_if_not(file.exists(file.path(root, "DESCRIPTION")) && file.exists(file.path(root, "tools", "cran-common.R")))
  source(file.path(root, "tools", "cran-common.R"), local = TRUE)
  field <- function(k) {
    x <- read.dcf(file.path(root, "DESCRIPTION"), fields = k)[1L, 1L]
    x <- trimws(sub("[(].*$", "", strsplit(gsub("\n", " ", x), ",")[[1L]]))
    x[nzchar(x)]
  }
  # (what the imports bring along is always there: ggplot2 brings scales, tibble ...)
  imp <- field("Imports")
  ip <- utils::installed.packages()
  along <- unique(unlist(tools::package_dependencies(imp[imp %in% rownames(ip)], db = ip,
                                                     which = c("Depends", "Imports", "LinkingTo"), recursive = TRUE)))
  sug <- setdiff(field("Suggests"), c("testthat", "withr", along))
  listed <- readLines(test_path("cran-files.txt"))
  listed <- listed[nzchar(listed) & !startsWith(listed, "#")]
  quoted <- function(p) paste0("[\"']", gsub(".", "[.]", p, fixed = TRUE), "[\"']")
  is_assign <- function(e) is.call(e) && is.name(e[[1L]]) && as.character(e[[1L]]) %in% c("<-", "=") && is.name(e[[2L]])
  text_of <- function(e) paste(deparse(e), collapse = "\n")
  pkgs_of <- function(e) {
    hits <- character()
    walk <- function(z) if (is.call(z)) {
      if (is.name(z[[1L]]) && as.character(z[[1L]]) %in% c("::", ":::")) hits <<- c(hits, as.character(z[[2L]]))
      if (identical(z[[1L]], as.name("library")) && length(z) > 1L) hits <<- c(hits, as.character(z[[2L]]))
      a <- as.list(z)
      for (i in seq_along(a)) if (!identical(a[[i]], quote(expr = ))) walk(a[[i]])
    }
    walk(e)
    unique(hits)
  }
  # the functions of the helper files and of the listed files that skip for a package
  skips <- list()
  for (f in c(list.files(test_path(), "^helper-.*[.]R$", full.names = TRUE), test_path(listed))) {
    for (e in parse(f, keep.source = FALSE)) {
      if (is_assign(e) && is.call(e[[3L]]) && identical(e[[3L]][[1L]], as.name("function"))) {
        body <- text_of(e[[3L]])
        got <- vapply(sug, function(p) grepl("skip_if_not_installed|requireNamespace", body) && grepl(quoted(p), body), NA)
        if (any(got)) skips[[as.character(e[[2L]])]] <- sug[got]
      }
    }
  }
  bad <- character()
  for (f in listed) {
    txt <- cran_text(test_path(f))
    if (!nzchar(txt)) next
    for (e in parse(text = txt, keep.source = FALSE)) {
      if (!(is.call(e) && identical(e[[1L]], as.name("test_that")))) next
      body <- text_of(e)
      calls <- all.names(e)
      via <- unique(unlist(skips[intersect(names(skips), calls)]))
      for (p in intersect(pkgs_of(e), sug)) {
        if (!grepl(quoted(p), body) && !(p %in% via)) bad <- c(bad, paste(f, p, "in", substr(e[[2L]], 1L, 50)))
      }
    }
  }
  expect_identical(bad, character())
})
