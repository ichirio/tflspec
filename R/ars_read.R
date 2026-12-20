# ============================================================================
#  CDISC ARS: reading a reporting event back as the model tfl_ars() makes
#  (tflspec's own or anyone else's), checked as tfl_check_ars() checks it
# ============================================================================

#' Read a CDISC ARS reporting event from JSON
#'
#' Reads an ARS v1.0 JSON file -- written by [tfl_write_ars_json()] or by
#' any other tool -- as the model [tfl_ars()] makes.  A reference that
#' names nothing (a method, an analysis set, a grouping ...) stops it; a
#' missing purpose or reason is warned about.
#'
#' @param path An ARS `.json` file.
#' @return A `tfl_ars`.  Its profile is `"siera"` when its methods carry
#'   siera code templates, else `"cdisc"`.
#' @seealso [tfl_check_ars()]
#' @export
tfl_read_ars_json <- function(path) {
  if (!is.character(path) || length(path) != 1L || !file.exists(path)) {
    .ard_stop("`path` must be an existing ARS .json file.")
  }
  re <- jsonlite::fromJSON(paste(readLines(path, warn = FALSE,
                                           encoding = "UTF-8"),
                                 collapse = "\n"), simplifyVector = FALSE)
  if (!is.list(re) || is.null(re$id) || is.null(re$analyses)) {
    .ard_stop(sprintf("%s is not an ARS reporting event (no id or analyses).",
                      path))
  }
  ctx <- unlist(lapply(re$methods, function(m) m$codeTemplate$context))
  profile <- if (any(ctx %in% .ars_siera_context)) "siera" else "cdisc"
  ars <- structure(re, class = "tfl_ars", profile = profile,
                   unmapped = data.frame(where = character(),
                                         item = character(),
                                         reason = character(),
                                         stringsAsFactors = FALSE))
  ck <- tfl_check_ars(ars, schema = FALSE, profile = "cdisc")
  soft <- ck$field %in% c("purpose", "reason")
  if (any(!soft)) {
    .ard_stop(paste(c(sprintf("%s does not hold together as ARS:", path),
                      sprintf("%s %s: %s", ck$part[!soft], ck$field[!soft],
                              ck$problem[!soft])), collapse = "\n  "))
  }
  if (any(soft)) {
    warning(sprintf("%d analyses without a CDISC purpose or reason.",
                    length(unique(ck$part[soft]))), call. = FALSE)
  }
  ars
}
