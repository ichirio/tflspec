# Reading a drawn figure back (tests of f_km's legend and parts)

# the colours of the drawn figure: the legend's keys (the line of each key) and
# the lines of the panel, read from the grobs
kc_drawn_colours <- function(p, w = 7, h = 5) {
  grDevices::pdf(NULL, width = w, height = h)
  on.exit(grDevices::dev.off())
  grid::grid.newpage()
  grid::grid.draw(if (inherits(p, "patchwork")) patchwork::patchworkGrob(p) else ggplot2::ggplotGrob(p))
  grid::grid.force()
  nm <- grid::grid.ls(print = FALSE)$name
  hex <- function(x) {
    x <- x[!is.na(x)]
    if (!length(x)) return(character())
    toupper(grDevices::rgb(t(grDevices::col2rgb(x)), maxColorValue = 255))
  }
  col <- function(n) hex(as.character(grid::grid.get(n)$gp$col))
  is_seg <- grepl("^GRID\\.(segments|polyline|lines)", nm)
  key_seg <- vapply(which(grepl("^key-[0-9]+-[0-9]+-bg", nm)), function(i) {
    nm[i + which(is_seg[(i + 1L):length(nm)])[1L]]
  }, "")
  keys <- unique(unlist(lapply(key_seg, col)))
  curves <- unique(unlist(lapply(setdiff(nm[is_seg], key_seg), function(n) tryCatch(col(n), error = function(e) character()))))
  texts <- unlist(lapply(unique(nm), function(n) {
    o <- tryCatch(grid::grid.get(n), error = function(e) NULL)
    if (!is.null(o$label)) as.character(unlist(o$label))
  }))
  # the legend's labels, in its order: the text after each "label-i-j" cell
  lab_at <- which(grepl("^label-[0-9]+-[0-9]+", nm))
  labels <- unlist(lapply(lab_at, function(i) {
    j <- i + which(grepl("^GRID\\.text", nm[(i + 1L):length(nm)]))[1L]
    o <- tryCatch(grid::grid.get(nm[j]), error = function(e) NULL)
    if (!is.null(o$label)) as.character(o$label)
  }))
  list(keys = keys, curves = curves, texts = texts, labels = labels)
}
