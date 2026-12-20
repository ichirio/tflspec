# Is a report's `template:` a template SPEC (a map with one `name`, not a
# figure design's preset)?
.is_tpl_spec <- function(t) {
  is.list(t) && is.character(t$name) && length(t$name) == 1L && !.fig_preset_named(t)
}
