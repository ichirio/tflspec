# ggplot2 3.5 / 4.0: what differs between the two, one row each, in
# inst/fig/ggplot2_compat.csv:
#   package, fn, arg   the function (and argument); `*` globs (theme_*, scale_*)
#   change             fn_added | fn_renamed | fn_deprecated | arg_added |
#                      arg_renamed | arg_removed | arg_deprecated |
#                      value_deprecated | behaviour
#   from               the ggplot2 version it happened in
#   replacement        the new name (or call) for renamed / deprecated ones
#   level              error (does not work in the target) | warning | info
#
# The schema reads its `fn_renamed` rows: a function renamed, now only `...`
# passed on to its new name, takes its new name's arguments
# (.schema_gg_takes()).

.fig_compat <- function() {
  if (is.null(.fig_registry$compat)) {
    .fig_registry$compat <- .csv_read(
      system.file("fig", "ggplot2_compat.csv", package = "tflspec", mustWork = TRUE),
      stringsAsFactors = FALSE, na.strings = "", colClasses = "character")
  }
  .fig_registry$compat
}
