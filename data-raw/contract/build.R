# Builds the contract fixtures of the lookup functions (issue #1075, step 0):
# tests/testthat/fixtures/contract/<name>.rds, one file for each item of
# tests/testthat/helper-contract.R, and versions.csv (the versions of R,
# rtfreporter, ggplot2, cards, cardx, survival and every package a schema
# entry names, as they are installed now).
#
# How to run: install THIS branch of tflspec into a work library, set
# R_USER_CONFIG_DIR / R_USER_DATA_DIR / R_USER_CACHE_DIR to a work folder,
# then from the package's source folder:
#   Rscript data-raw/contract/build.R
#
# When to rebuild: only when a change of the contract is agreed (a new schema
# argument, a column added on purpose ...).  A refactor must not need it: a
# test that fails after one is a change of behaviour.  Rebuild after a
# version change of ggplot2, cards, cardx or survival only to follow it (the
# tests of an item that reads them are skipped until then).  Review the
# diff of versions.csv and say in the PR which items moved and why.

stopifnot(file.exists("DESCRIPTION"), file.exists("tests/testthat/helper-contract.R"))
suppressPackageStartupMessages(library(tflspec))
source("tests/testthat/helper-contract.R", local = TRUE)

out <- file.path("tests", "testthat", "fixtures", "contract")
dir.create(out, recursive = TRUE, showWarnings = FALSE)

for (nm in names(contract_items())) {
  saveRDS(contract_value(nm), file.path(out, paste0(nm, ".rds")), version = 2)
  cat("saved", nm, "\n")
}

pk <- contract_version_pkgs()
v <- data.frame(package = pk, version = vapply(pk, contract_version, ""),
                stringsAsFactors = FALSE)
v <- v[!is.na(v$version), , drop = FALSE]
utils::write.csv(v, file.path(out, "versions.csv"), row.names = FALSE, eol = "\n")
print(v, row.names = FALSE)
