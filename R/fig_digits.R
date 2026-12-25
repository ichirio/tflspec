# ---- digits that line up in a figure's text columns ---------------------------------
#
# A text column beside the rows of a figure (the rate plot's "20.0 (10.0, 30.0)",
# the forest plot's "HR (95% CI)", "n/N") is laid out as the tables' cells are:
#
# * A cell is split into its numbers and the text between them.  A number
#   takes what is written just before it -- "<", ">", "-", an opening bracket --
#   so that the bracket moves with its number: `24.0  (9.4, 39.8)` under
#   `25.6 (10.6, 41.9)`.  "NE" and "NC" count as numbers.  A hyphen directly
#   after a digit is a separator, not a minus sign: it stays with the number
#   before it (`[0.50-1.2]`; `[-0.50--0.10]` has a minus before each number).
#   The room a number after such a separator needs goes before the opening
#   bracket of its group, not between the hyphen and the number:
#   `0.8  [0.50-1.2]` above `0.6 [0.05-12.0]`.
# * A cell's form is its text with each number replaced by "#" and its
#   decimals; an NE takes the decimals of the other cells it fits.  Within a
#   form the whole parts are right-justified and the decimals padded on the
#   right, so the decimal points, the commas, the slashes and the closing
#   brackets line up.
# * An NE or NC that a closing bracket follows at once is not padded and is no part
#   of its slot's width: it starts where the slot starts, the bracket stands right
#   after it, `(11.9, NE)`; the numbers' rows line up among themselves.
# * Across forms the whole part of every cell's first number is right-justified
#   to one place, what is written before it hanging to its left.
# * Empty cells, NA and a text with no number stay as they are.
#
# The proportional text of the rate plot is placed piece by piece (a whole part
# right-aligned at an x, the rest left-aligned), widths from the widest piece
# of the font really used; the forest plot's monospaced text is padded with
# blanks the same way.  These functions read no ARD and change no text.

# a number with what hangs before it, or NE / NC
.fig_digit_pattern <- paste0("[(\\[]?[<>]?(?:(?:(?<![0-9])-)?[0-9]+(?:\\.[0-9]+)?|",
                             "(?<![A-Za-z])(?:NE|NC)(?![A-Za-z]))")

# The pieces of a cell: its numbers and the text between them
# list(txt = the pieces, num = TRUE for a number, na = TRUE for NE / NC); NULL
# for a cell without a number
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
  list(txt = txt, num = num, na = num & grepl("(NE|NC)$", txt))
}

# a number piece as its whole part (with what hangs before it) and its decimals
.fig_digit_parts <- function(t) {
  has <- grepl(".", t, fixed = TRUE)
  list(whole = sub("[.].*$", "", t), dec = ifelse(has, sub("^[^.]*", "", t), ""))
}

# the form of a cell: its text with each number as "#" and its decimals (NE: "#?")
.fig_digit_key <- function(sp) {
  if (is.null(sp)) return(NA_character_)
  dec <- ifelse(sp$na, "?", nchar(.fig_digit_parts(sp$txt)$dec) - ifelse(nzchar(.fig_digit_parts(sp$txt)$dec), 1L, 0L))
  paste(ifelse(sp$num, paste0("\001", dec), sp$txt), collapse = "\002")
}

# The form of each cell, NE and NC joined to the commonest form they fit
.fig_digit_forms <- function(sp) {
  key <- vapply(sp, .fig_digit_key, "")
  has_na <- vapply(sp, function(s) !is.null(s) && any(s$na), NA)
  sure <- key[!is.na(key) & !has_na]
  fits <- function(k, s) {
    t <- strsplit(k, "\002", fixed = TRUE)[[1L]]
    if (length(t) != length(s$txt)) return(FALSE)
    for (j in seq_along(t)) {
      isn <- startsWith(t[[j]], "\001")
      if (isn != s$num[[j]]) return(FALSE)
      if (!isn && t[[j]] != s$txt[[j]]) return(FALSE)
    }
    TRUE
  }
  for (i in which(has_na)) {
    cand <- sure[vapply(sure, fits, NA, s = sp[[i]])]
    key[[i]] <- if (length(cand)) names(which.max(table(cand))) else gsub("\001?", "\0010", key[[i]], fixed = TRUE)
  }
  key
}

# Is piece `j` an NE / NC that a closing bracket follows at once?  Then the
# bracket stands right after it ("(11.9, NE)"): the decimals other cells have
# are not padded after it
.fig_digit_closes <- function(s, j) {
  isTRUE(s$na[[j]]) && j < length(s$txt) && !s$num[[j + 1L]] && grepl("^[])]", s$txt[[j + 1L]])
}

# The layout of a column of cells: for each form the room of each of its
# pieces, and the shift that puts the first numbers' units digits in one place;
# `width_of` measures texts (default: the font really used at `size` points;
# the forest plot's monospaced text measures by characters)
.fig_digit_layout <- function(cells, size = 8, width_of = function(x) .fig_text_width_in(x, size)) {
  sp <- lapply(cells, .fig_digit_split)
  if (all(vapply(sp, is.null, NA))) return(NULL)
  key <- .fig_digit_forms(sp)
  wide <- function(x) if (!length(x)) 0 else max(0, width_of(x))
  forms <- lapply(unique(stats::na.omit(key)), function(k) {
    use <- sp[which(key == k)]
    first <- use[[1L]]
    n <- length(first$txt)
    ww <- dw <- cw <- numeric(n)
    for (j in seq_len(n)) {
      if (first$num[[j]]) {
        # (an NE that a bracket closes at once is no part of the slot's width: it starts
        # where the slot starts and ends where it ends, `cw` its width)
        shut <- vapply(use, function(s) .fig_digit_closes(s, j), NA)
        p <- lapply(use[!shut], function(s) .fig_digit_parts(s$txt[[j]]))
        ww[[j]] <- wide(vapply(p, function(q) q$whole, ""))
        dw[[j]] <- wide(vapply(p, function(q) q$dec, ""))
        cw[[j]] <- wide(vapply(use[shut], function(s) s$txt[[j]], ""))
      } else {
        ww[[j]] <- wide(first$txt[[j]])
      }
    }
    j1 <- which(first$num)[[1L]]
    list(key = k, num = first$num, ww = ww, dw = dw, cw = cw,
         unit = sum(ww[seq_len(j1 - 1L)]) + ww[[j1]], width = sum(ww) + sum(dw) + sum(pmax(0, cw - ww - dw)))
  })
  names(forms) <- vapply(forms, function(f) f$key, "")
  top <- max(vapply(forms, function(f) f$unit, 0))
  for (k in names(forms)) forms[[k]]$shift <- top - forms[[k]]$unit
  list(forms = forms, key = key, width_of = width_of,
       width = max(vapply(forms, function(f) f$shift + f$width, 0)))
}

# The numbers of a cell that follow a separator hyphen (a hyphen directly after a
# number) inside a bracketed group, and the room each has to give: a data frame
# with j (the number's piece), g (the piece the group's opening bracket hangs
# on) and d (the room, as `width_of` measures: the slot's whole-part width less
# the number's own).  The room goes before g, so the hyphen stays with the number
# on both sides.  No group, or a group that starts with the cell's first number
# (its units digit is in the column): none
.fig_digit_hops <- function(s, f, width_of) {
  none <- data.frame(j = integer(), g = integer(), d = numeric())
  nums <- which(s$num)
  if (length(nums) < 2L) return(none)
  out <- lapply(nums[-1L], function(j) {
    if (j < 3L || s$num[[j - 1L]] || !grepl("^[-\u2013]$", s$txt[[j - 1L]]) || !s$num[[j - 2L]]) return(NULL)
    if (.fig_digit_closes(s, j)) return(NULL)
    before <- nums[nums < j]
    g <- rev(before[grepl("^[(\\[]", s$txt[before])])[1L]
    if (is.na(g) || g == nums[[1L]]) return(NULL)
    d <- f$ww[[j]] - max(0, width_of(.fig_digit_parts(s$txt[[j]])$whole))
    if (d <= 0) return(NULL)
    data.frame(j = j, g = g, d = d)
  })
  out <- out[!vapply(out, is.null, NA)]
  if (length(out)) do.call(rbind, out) else none
}

# The pieces of `cells` to draw, as a data frame: label, x (inches from the
# column's left edge), hjust (1: a whole part, right-aligned at x; 0: the rest,
# left-aligned), and cell (the cell's index).  A cell without a number is one
# piece at x = 0
.fig_digit_cells <- function(cells, lay) {
  empty <- data.frame(label = character(), x = numeric(), hjust = numeric(), cell = integer(),
                      stringsAsFactors = FALSE)
  out <- lapply(seq_along(cells), function(i) {
    s <- .fig_digit_split(cells[[i]])
    if (is.null(s)) {
      if (is.na(cells[[i]]) || !nzchar(cells[[i]])) return(NULL)
      return(data.frame(label = cells[[i]], x = 0, hjust = 0, cell = i, stringsAsFactors = FALSE))
    }
    f <- lay$forms[[lay$key[[i]]]]
    lab <- character()
    px <- numeric()
    hj <- numeric()
    at <- f$shift
    hops <- .fig_digit_hops(s, f, lay$width_of)
    # (a piece from the group's start up to its number moves right by the room)
    more <- function(j) sum(hops$d[hops$g <= j & j < hops$j])
    for (j in seq_along(s$txt)) {
      if (s$num[[j]]) {
        p <- .fig_digit_parts(s$txt[[j]])
        if (.fig_digit_closes(s, j)) {
          # an NE a bracket closes at once: from the slot's start, the bracket right after it
          lab <- c(lab, p$whole)
          px <- c(px, at + more(j))
          hj <- c(hj, 0)
          at <- at + f$cw[[j]]
        } else {
          lab <- c(lab, p$whole, p$dec)
          # (the whole part's right edge stays in its slot; the decimals follow it)
          px <- c(px, at + f$ww[[j]] + more(j), at + f$ww[[j]] + more(j))
          hj <- c(hj, 1, 0)
          at <- at + f$ww[[j]] + f$dw[[j]]
        }
      } else {
        lab <- c(lab, s$txt[[j]])
        px <- c(px, at + more(j))
        hj <- c(hj, 0)
        at <- at + f$ww[[j]]
      }
    }
    keep <- nzchar(lab)
    data.frame(label = lab[keep], x = px[keep], hjust = hj[keep], cell = i, stringsAsFactors = FALSE)
  })
  do.call(rbind, c(list(empty), out))
}

# The same in a monospaced text: the cells with blanks (a whole part padded on
# its left and the decimals on their right to the widest of the form, the first
# numbers' units digits in one column), so that the digits, the decimal points
# and the closing brackets line up.  A cell without a number is left as it is
.fig_digit_pad <- function(cells) {
  lay <- .fig_digit_layout(cells, width_of = function(x) max(nchar(x)))
  if (is.null(lay)) return(cells)
  out <- cells
  for (i in seq_along(cells)) {
    s <- .fig_digit_split(cells[[i]])
    if (is.null(s)) next
    f <- lay$forms[[lay$key[[i]]]]
    hops <- .fig_digit_hops(s, f, lay$width_of)
    out[[i]] <- paste0(strrep(" ", f$shift), paste(vapply(seq_along(s$txt), function(j) {
      # (the room a number after a separator hyphen needs: blanks before its group)
      gap <- strrep(" ", sum(hops$d[hops$g == j]))
      if (!s$num[[j]]) return(paste0(gap, s$txt[[j]]))
      p <- .fig_digit_parts(s$txt[[j]])
      if (.fig_digit_closes(s, j)) return(paste0(gap, p$whole))
      own <- sum(hops$d[hops$j == j])
      paste0(gap, formatC(p$whole, width = f$ww[[j]] - own), formatC(p$dec, width = -f$dw[[j]]))
    }, ""), collapse = ""))
  }
  out
}
