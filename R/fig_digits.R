# ---- digits that line up in a figure's text columns ---------------------------------
#
# A text column beside the rows of a figure (the rate plot's "20.0 (10.0, 30.0)",
# the forest plot's "HR (95% CI)") reads best when the decimal points of the
# estimate and of both limits stand one under the other, and the n and the N of
# "n/N" too.  A cell is split into its number pieces and its text between them;
# each number's whole part is drawn right-aligned and its decimals left-aligned
# at one x for the column, the text between follows.  The widths come from the
# widest piece, measured with the font really used.  A cell that does not have
# the column's shape (NE, NC, an empty cell, another text) is left as it is.
# These functions read no ARD and change no text: they place it.

# a number: its sign (and a "<" or ">" before it), whole part and decimals
.fig_digit_pattern <- "[<>]?-?[0-9]+(?:\\.[0-9]+)?"

# The pieces of a cell: its numbers and the text between them
# list(txt = the pieces, num = TRUE for a number); NULL for a cell without a number
.fig_digit_split <- function(x) {
  if (is.na(x) || !nzchar(x)) return(NULL)
  m <- gregexpr(.fig_digit_pattern, x, perl = TRUE)[[1L]]
  if (m[[1L]] < 0L) return(NULL)
  st <- as.integer(m)
  en <- st + attr(m, "match.length") - 1L
  txt <- character()
  num <- logical()
  at <- 1L
  for (i in seq_along(st)) {
    if (st[[i]] > at) {
      txt <- c(txt, substr(x, at, st[[i]] - 1L))
      num <- c(num, FALSE)
    }
    txt <- c(txt, substr(x, st[[i]], en[[i]]))
    num <- c(num, TRUE)
    at <- en[[i]] + 1L
  }
  if (at <= nchar(x)) {
    txt <- c(txt, substr(x, at, nchar(x)))
    num <- c(num, FALSE)
  }
  list(txt = txt, num = num)
}

# the shape of a cell: its numbers as N, the text between them as it is
.fig_digit_key <- function(sp) if (is.null(sp)) NA_character_ else paste(ifelse(sp$num, "\001", sp$txt), collapse = "\002")

# The layout of a column of cells: the shape most of its cells have (a cell of
# another shape is left as it is) and the x of each piece, in inches from the
# column's left edge, measured in `size` points; `width` is the room the
# aligned cells take.  `width_of` measures texts (default: the font really
# used; the forest plot's monospaced text measures by characters)
.fig_digit_layout <- function(cells, size = 8, width_of = function(x) .fig_text_width_in(x, size)) {
  sp <- lapply(cells, .fig_digit_split)
  key <- vapply(sp, .fig_digit_key, "")
  if (all(is.na(key))) return(NULL)
  top <- names(which.max(table(key)))
  use <- sp[which(key == top)]
  wide <- function(x) max(0, width_of(x))  # (the widest of the pieces)
  k <- length(use[[1L]]$txt)
  kind <- character(k)
  x <- numeric(k)
  at <- 0
  for (j in seq_len(k)) {
    piece <- vapply(use, function(s) s$txt[[j]], "")
    if (use[[1L]]$num[[j]]) {
      whole <- sub("[.].*$", "", piece)
      dec <- ifelse(grepl(".", piece, fixed = TRUE), sub("^[^.]*", "", piece), "")
      wi <- wide(whole)
      kind[[j]] <- "num"
      x[[j]] <- at + wi
      at <- at + wi + wide(dec)
    } else {
      kind[[j]] <- "text"
      x[[j]] <- at
      at <- at + wide(piece[1L])
    }
  }
  list(key = top, kind = kind, x = x, width = at)
}

# The pieces of `cells` to draw, as a data frame: label, x (inches from the
# column's left edge), hjust (1: a whole part, right-aligned at x; 0: the rest,
# left-aligned), and cell (the cell's index).  A cell of another shape is one
# piece at x = 0
.fig_digit_cells <- function(cells, lay) {
  out <- lapply(seq_along(cells), function(i) {
    s <- .fig_digit_split(cells[[i]])
    if (!is.null(lay) && identical(.fig_digit_key(s), lay$key)) {
      lab <- character()
      px <- numeric()
      hj <- numeric()
      for (j in seq_along(s$txt)) {
        if (lay$kind[[j]] == "num") {
          whole <- sub("[.].*$", "", s$txt[[j]])
          dec <- if (grepl(".", s$txt[[j]], fixed = TRUE)) sub("^[^.]*", "", s$txt[[j]]) else ""
          lab <- c(lab, whole, dec)
          px <- c(px, lay$x[[j]], lay$x[[j]])
          hj <- c(hj, 1, 0)
        } else {
          lab <- c(lab, s$txt[[j]])
          px <- c(px, lay$x[[j]])
          hj <- c(hj, 0)
        }
      }
      keep <- nzchar(lab)
      data.frame(label = lab[keep], x = px[keep], hjust = hj[keep], cell = i, stringsAsFactors = FALSE)
    } else if (is.na(cells[[i]]) || !nzchar(cells[[i]])) {
      NULL
    } else {
      data.frame(label = cells[[i]], x = 0, hjust = 0, cell = i, stringsAsFactors = FALSE)
    }
  })
  do.call(rbind, out) %||% data.frame(label = character(), x = numeric(), hjust = numeric(), cell = integer())
}

# The same alignment in a monospaced text: the cells with blanks, a whole part
# padded on its left and the decimals on their right to the widest of the
# column, so that the decimal points stand one under the other.  A cell of
# another shape (NE, an empty cell, another text) is left as it is
.fig_digit_pad <- function(cells) {
  sp <- lapply(cells, .fig_digit_split)
  key <- vapply(sp, .fig_digit_key, "")
  if (all(is.na(key))) return(cells)
  top <- names(which.max(table(key)))
  use <- sp[which(key == top)]
  k <- length(use[[1L]]$txt)
  part <- function(s, j) {
    t <- s$txt[[j]]
    has <- grepl(".", t, fixed = TRUE)
    list(whole = sub("[.].*$", "", t), dec = if (has) sub("^[^.]*", "", t) else "")
  }
  ww <- vapply(seq_len(k), function(j) if (use[[1L]]$num[[j]]) max(nchar(vapply(use, function(s) part(s, j)$whole, ""))) else 0L, 0L)
  wd <- vapply(seq_len(k), function(j) if (use[[1L]]$num[[j]]) max(nchar(vapply(use, function(s) part(s, j)$dec, ""))) else 0L, 0L)
  out <- cells
  for (i in which(key == top)) {
    s <- sp[[i]]
    out[[i]] <- paste(vapply(seq_len(k), function(j) {
      if (!s$num[[j]]) return(s$txt[[j]])
      p <- part(s, j)
      paste0(formatC(p$whole, width = ww[[j]]), formatC(p$dec, width = -wd[[j]]))
    }, ""), collapse = "")
  }
  out
}
