# A value in a few characters: NULL is NA; a named vector or list
# "name = value; ..."; long ones cut
.tpl_short <- function(x, width = 60L) {
  if (is.null(x)) return(NA_character_)
  if (inherits(x, "tfl_unset")) return("(none)")
  one <- function(v) {
    if (is.null(v)) return("NULL")
    if (inherits(v, "tfl_unset")) return("(none)")
    if (is.list(v)) return(paste0("(", .tpl_short(v, width = 1000L), ")"))
    paste(as.character(v), collapse = ", ")
  }
  s <- if (is.list(x) || (!is.null(names(x)) && length(x) > 1L)) {
    v <- vapply(seq_along(x), function(i) one(x[[i]]), "")
    nm <- names(x)
    if (!is.null(nm)) v <- ifelse(nzchar(nm), paste(nm, "=", v), v)
    paste(v, collapse = "; ")
  } else {
    one(x)
  }
  if (nchar(s) > width) s <- paste0(substr(s, 1L, width - 3L), "...")
  s
}
