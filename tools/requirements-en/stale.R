# Rscript tools/requirements-en/stale.R (from the package's root): the rows of
# inst/validation/requirements_en.csv whose Japanese statement in
# requirements.csv was changed (its md5 is another), is new or is gone.
# None at a release.
v <- function(f) utils::read.csv(file.path("inst", "validation", f), colClasses = "character", encoding = "UTF-8")
ja <- v("requirements.csv")
en <- v("requirements_en.csv")
f <- tempfile()
md5 <- vapply(ja$statement, function(s) {
  writeBin(charToRaw(enc2utf8(s)), f)
  unname(tools::md5sum(f))
}, "", USE.NAMES = FALSE)
say <- function(what, ids) if (length(ids)) cat(what, ": ", paste(ids, collapse = " "), "\n", sep = "")
say("changed", ja$id[!is.na(match(ja$id, en$id)) & md5 != en$ja_md5[match(ja$id, en$id)]])
say("new", setdiff(ja$id, en$id))
say("gone", setdiff(en$id, ja$id))
cat(nrow(ja), "requirements,", nrow(en), "in English\n")
