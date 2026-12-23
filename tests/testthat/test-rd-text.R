# Every help page as R CMD check reads it: checkRd() finds nothing (a lost
# brace, text outside a section, a misplaced \item), and its prose carries no
# internal reference.  The template pages' own text: test-tpl-docs.R

rd_pages <- function() {
  db <- tryCatch(tools::Rd_db("tflspec"), error = function(e) list())
  if (!length(db)) {
    # (a source tree, devtools::load_all(): its man/ files)
    man <- system.file("man", package = "tflspec")
    f <- if (nzchar(man)) list.files(man, "[.]Rd$", full.names = TRUE) else character()
    db <- stats::setNames(lapply(f, tools::parse_Rd), basename(f))
  }
  db
}

test_that("every Rd page passes checkRd()", {
  db <- rd_pages()
  skip_if(!length(db), "no Rd pages")
  for (nm in names(db)) {
    expect_identical(as.character(tools::checkRd(db[[nm]])), character(), label = nm)
  }
})

# No requirement or story ID (SR0237, ST0012), spec section (spec 9-3),
# issue number (#293, tflspec#1153), canon note, dated master-copy note or
# full date in a help page's prose.  Code (\code{}, \verb{}, \preformatted{}, usage, examples)
# is not read: a date or a colour there is a value.
rd_ref_pattern <- paste(
  "SR[0-9]{4}", "ST[0-9]{4}", "\\bspec [0-9]+(-[0-9]+)+", "(?i:\\bcanon\\b)",
  "\u6b63\u672c\\s?(20[0-9]{2}-)?[0-9]{2}-[0-9]{2}",
  "\\b(tflspec|tflplanner|rtfreporter)#[0-9]+",
  "(?<![&\\w])#[0-9]{2,5}(?![0-9A-Fa-f])",
  "20[0-9]{2}-[0-9]{2}-[0-9]{2}",
  sep = "|"
)
rd_code_tags <- c("\\code", "\\verb", "\\preformatted", "\\usage", "\\examples",
                  "\\alias", "\\keyword", "\\name", "\\url", "\\href", "COMMENT")

rd_prose <- function(x) {
  if (isTRUE(attr(x, "Rd_tag") %in% rd_code_tags)) return(character())
  if (is.list(x)) return(unlist(lapply(x, rd_prose), use.names = FALSE))
  as.character(x)
}

test_that("no help page's prose carries an internal reference (ID, issue, canon, date)", {
  db <- rd_pages()
  skip_if(!length(db), "no Rd pages")
  txt <- vapply(db, function(rd) gsub("\\s+", " ", paste(rd_prose(rd), collapse = "")), "")
  bad <- txt[grepl(rd_ref_pattern, txt, perl = TRUE)]
  hits <- vapply(bad, function(t) {
    paste(regmatches(t, gregexpr(rd_ref_pattern, t, perl = TRUE))[[1L]], collapse = ", ")
  }, "")
  expect(length(bad) == 0L,
         paste0("internal references in help pages:\n", paste0("  ", names(bad), ": ", hits, collapse = "\n")))
})
