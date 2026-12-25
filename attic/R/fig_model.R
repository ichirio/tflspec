# Moved out of R/fig_model.R (attic; not built into the package).

tfl_fig_types_implemented <- function() {
  cat <- tfl_fig_catalog()
  unique(cat$type[cat$status == "implemented" & !is.na(cat$fun)])
}

# The code step of a forest plot's bold headings (`out: y_labels`, after
# the rows' step): the axis's labels, a heading bold (plotmath; bquote()
# keeps the text as it is), read by its scale_y_continuous()
.forest_labels_code <- function() {
  paste(c("y_labels <- as.expression(Map(function(l, h) if (h) bquote(bold(.(l))) else l,",
          "                              est$label, est$head))"), collapse = "\n")
}
