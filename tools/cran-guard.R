# The guards of the CRAN build, in one run (nightly.yaml's `cran-set` job runs it;
# by hand: Rscript tools/cran-guard.R from the package folder):
#   1. every main exported function is called by the CRAN set (cran-exports.R);
#   2. the tarball cran-build.R makes is at most CRAN_TARBALL_MAX_MB (default 3.5)
#      and has no path over 100 bytes;
#   3. the CRAN set run from that tarball (NOT_CRAN unset, as on CRAN) has no
#      failure and takes at most CRAN_SET_MAX_SECONDS (default 300) on one core.
# Exit status 1 if any of them fails; every one is reported.
max_mb <- as.numeric(Sys.getenv("CRAN_TARBALL_MAX_MB", "3.5"))
max_s <- as.numeric(Sys.getenv("CRAN_SET_MAX_SECONDS", "300"))
rscript <- file.path(R.home("bin"), "Rscript")
rbin <- file.path(R.home("bin"), "R")
problems <- character()
note <- function(...) cat(..., "\n", sep = "")

# 1
st <- system2(rscript, c("tools/cran-exports.R", "--check"))
if (!identical(st, 0L)) problems <- c(problems, "a main exported function is not called by the CRAN set (tools/cran-exports.R)")

# 2
out <- tempfile("cran-guard-out-"); dir.create(out)
st <- system2(rscript, c("tools/cran-build.R", paste0("--out=", out)))
tb <- list.files(out, "^tflspec_.*[.]tar[.]gz$", full.names = TRUE)
if (!identical(st, 0L) || length(tb) != 1L) stop("tools/cran-build.R did not make the tarball")
mb <- file.size(tb) / 2^20
long <- sum(nchar(utils::untar(tb, list = TRUE), "bytes") > 100L)
note(sprintf("tarball: %.2f MB (limit %.1f), %d paths over 100 bytes", mb, max_mb, long))
if (mb > max_mb) problems <- c(problems, sprintf("the tarball is %.2f MB, over %.1f MB", mb, max_mb))
if (long) problems <- c(problems, sprintf("%d paths over 100 bytes in the tarball", long))

# 3
lib <- tempfile("cran-guard-lib-"); dir.create(lib)
src <- tempfile("cran-guard-src-"); dir.create(src)
utils::untar(tb, exdir = src)
st <- system2(rbin, c("CMD", "INSTALL", "--no-test-load", "-l", shQuote(lib), shQuote(file.path(src, "tflspec"))),
              stdout = FALSE, stderr = FALSE)
if (!identical(st, 0L)) stop("the tarball does not install")
Sys.unsetenv(c("NOT_CRAN", "CI"))
Sys.setenv(R_LIBS = paste(c(lib, .libPaths()), collapse = .Platform$path.sep), TESTTHAT_CPUS = "1")
t0 <- Sys.time()
old <- setwd(file.path(src, "tflspec", "tests"))
st <- system2(rscript, "testthat.R")
setwd(old)
secs <- as.numeric(Sys.time() - t0, units = "secs")
note(sprintf("the CRAN set from the tarball: %.0f s (limit %.0f), exit status %s", secs, max_s, st))
if (!identical(st, 0L)) problems <- c(problems, "the CRAN set fails from the tarball")
if (secs > max_s) problems <- c(problems, sprintf("the CRAN set took %.0f s, over %.0f s", secs, max_s))

if (length(problems)) {
  cat("CRAN GUARD FAILED:\n", paste0("  - ", problems, "\n"), sep = "")
  quit(status = 1L)
}
note("CRAN guard: all good")
