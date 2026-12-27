# ---- tflspec's own functions, written into a study's programs ----------------

# A generated program runs without tflspec (spec 6-2-7): where it calls one
# of tflspec's functions (km_curves(), forest_hr(), tfl_read_ard()), the
# study's setup files define it.  The definitions are written from this
# tflspec's own functions, so they are the ones the package runs: each
# function `roots` names and every function and value of tflspec's
# namespace they use, in turn (`shims`: a name defined by the given code
# instead of tflspec's, its own uses not followed).  Lines of R, a heading
# first.
.fn_defs_lines <- function(roots, shims = list()) {
  ns <- asNamespace("tflspec")
  objs <- ls(ns, all.names = TRUE)
  uses <- function(f) {
    if (!is.function(f)) return(character())
    fo <- unlist(lapply(formals(f), function(a) if (is.language(a)) all.names(a)))
    intersect(unique(c(all.names(body(f)), fo)), objs)
  }
  seen <- character()
  todo <- roots
  while (length(todo)) {
    n <- todo[1L]
    todo <- todo[-1L]
    if (n %in% seen) next
    seen <- c(seen, n)
    if (!n %in% names(shims)) todo <- c(todo, setdiff(uses(get(n, envir = ns)), seen))
  }
  def <- function(n) {
    lhs <- if (make.names(n) == n) n else paste0("`", n, "`")
    rhs <- if (n %in% names(shims)) shims[[n]] else {
      x <- get(n, envir = ns)
      if (is.function(x)) environment(x) <- globalenv()
      deparse(x, width.cutoff = 100L, control = c("keepNA", "keepInteger", "niceNames"))
    }
    rhs[1L] <- paste(lhs, "<-", rhs[1L])
    rhs
  }
  c(sprintf("# ---- tflspec's functions the programs call: %s",
            paste0(roots, "()", collapse = ", ")),
    "# (tflspec's own, written here: the programs run without tflspec)",
    unlist(lapply(seen, function(n) c(def(n), ""))),
    "# ---- (the end of tflspec's functions)")
}
