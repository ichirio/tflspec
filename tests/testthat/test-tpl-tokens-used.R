# Every value a template computes (a `derive:` entry) is used: by a line of the template that is not itself
# an unused computed value, by a template it extends or one that extends it -- or read by name by the engine
# (`engine_reads`).  A leftover (a value computed and used nowhere) reads as if it did something, and
# was how t_survival lost the "<0.0001" of its p-value without a word: its p_lt and p_cut were made and
# never used.  (The review of the numbers, part 1.)

tku_read <- function(n, dir) readLines(file.path(dir, paste0(n, ".yml")), warn = FALSE, encoding = "UTF-8")

# the names a derive: block defines, with the lines of each entry (an entry starts at two spaces of indent)
tku_units <- function(lines) {
  start <- grep("^derive:\\s*$", lines)
  if (!length(start)) return(list(own = lines, units = list()))
  end <- grep("^\\S", lines)
  end <- end[end > start[1L]]
  stop_at <- if (length(end)) end[1L] - 1L else length(lines)
  idx <- (start[1L] + 1L):stop_at
  if (stop_at < start[1L] + 1L) return(list(own = lines, units = list()))
  head <- idx[grepl("^  [A-Za-z_][A-Za-z0-9_.]*:", lines[idx])]
  units <- list()
  for (k in seq_along(head)) {
    to <- if (k < length(head)) head[k + 1L] - 1L else stop_at
    nm <- sub("^  ([A-Za-z_][A-Za-z0-9_.]*):.*$", "\\1", lines[head[k]])
    units[[nm]] <- lines[head[k]:to]
  }
  in_unit <- unlist(mapply(function(h, u) h:(h + length(u) - 1L), head, units, SIMPLIFY = FALSE))
  list(own = lines[setdiff(seq_along(lines), in_unit)], units = units)
}

tku_uses <- function(token, lines) {
  lines <- sub("^\\s*#.*$", "", lines)
  any(grepl(paste0("\\{", token, "[}:.]"), lines))
}

tku_leftovers <- function(dir, engine_reads = character()) {
  nm <- sub("[.]yml$", "", list.files(dir, "[.]yml$"))
  parts <- lapply(setNames(nm, nm), function(n) tku_units(tku_read(n, dir)))
  ext <- lapply(setNames(nm, nm), function(n) {
    l <- tku_read(n, dir)
    e <- sub("^extends:\\s*", "", l[grepl("^extends:", l)])
    if (!length(e)) character() else trimws(strsplit(gsub("[][]", "", e[1L]), ",")[[1L]])
  })
  anc <- function(x) {
    o <- character()
    repeat {
      nx <- setdiff(unlist(ext[x]), o)
      if (!length(nx)) break
      o <- c(o, nx)
      x <- nx
    }
    o
  }
  family <- function(n) {
    desc <- nm[vapply(nm, function(m) n %in% anc(m), NA)]
    intersect(unique(c(n, anc(n), desc, unlist(lapply(anc(n), function(a) nm[vapply(nm, function(m) a %in% anc(m), NA)])))), nm)
  }
  out <- character()
  for (n in nm) {
    fam <- family(n)
    # (the live lines: the parts outside any derive: entry, then the entries that are live, until nothing changes)
    live <- list()
    for (m in fam) live[[m]] <- parts[[m]]$own
    # (the values the engine reads by name are live, with the lines of their entries)
    for (m in fam) for (t in intersect(engine_reads, names(parts[[m]]$units))) live[[m]] <- c(live[[m]], parts[[m]]$units[[t]])
    toks <- names(parts[[n]]$units)
    dead <- setdiff(toks, engine_reads)
    repeat {
      lines <- unlist(live)
      used <- dead[vapply(dead, function(t) tku_uses(t, lines), NA)]
      if (!length(used)) break
      for (m in fam) for (t in intersect(used, names(parts[[m]]$units))) live[[m]] <- c(live[[m]], parts[[m]]$units[[t]])
      dead <- setdiff(dead, used)
    }
    # (a token of an entry in a related template: lines of its units count once it is live there)
    if (length(dead)) out <- c(out, paste0(n, ": ", dead))
  }
  out
}

test_that("every value a template computes is used by it, by what extends it or what it extends, or read by the engine", {
  dir <- file.path(system.file("series", package = "tflspec"), "tflspec_v1", "templates")
  # (read by name by the column header's engine, R/col_header.R)
  expect_identical(tku_leftovers(dir, engine_reads = c("col_header_off", "col_header_auto")), character())
})

test_that("the check finds a value computed and not used, also one that only another unused value uses", {
  d <- withr::local_tempdir()
  writeLines(c("name: a", "params:", "  x:", "    default: 1", "derive:", "  p_lt: {value: 1}", "  p_cut: {value: 2}",
               "  one: {value: \"{p_cut}\"}", "  two: {value: \"{x}\"}", "content:", "  t: \"{two}\""),
             file.path(d, "a.yml"))
  expect_setequal(tku_leftovers(d), c("a: p_lt", "a: p_cut", "a: one"))
})
