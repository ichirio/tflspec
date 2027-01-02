# A dataset's own R, `then:` of its row in spec/data.yml (spec 4-3-7): one R
# expression piped onto the data after it is read (blanks as NA, the levels of
# adam_meta).  It may read another dataset of the list, study$adam$<NAME>.
# Checked for size and speed: 2027-01-02

# The text of a `then:` (NA: none; several texts: each a line, which does not read as one)
.then_text <- function(x) {
  x <- as.character(unlist(x))
  x <- x[!is.na(x) & nzchar(trimws(x))]
  if (length(x)) paste(x, collapse = "\n") else NA_character_
}

# Where a `then` reads other datasets: a row a `study$adam$<NAME>`, the place of
# NAME in the text (line, from, to); no rows when it does not parse
.then_reads <- function(text) {
  none <- data.frame(name = character(), line = integer(), from = integer(), to = integer())
  e <- if (!is.na(text)) tryCatch(parse(text = text, keep.source = TRUE), error = function(e) NULL)
  if (is.null(e)) return(none)
  d <- utils::getParseData(e)
  d <- d[d$terminal & d$token != "COMMENT", , drop = FALSE]
  n <- nrow(d)
  if (n < 5L) return(none)
  i <- seq_len(n - 4L)
  i <- i[d$text[i] == "study" & d$text[i + 1L] == "$" & d$text[i + 2L] == "adam" & d$text[i + 3L] == "$"] + 4L
  data.frame(name = gsub("`", "", d$text[i], fixed = TRUE), line = d$line1[i], from = d$col1[i], to = d$col2[i])
}

# The datasets `ds` and those their `then:` reads, each after the ones it reads
# (`cat`: the catalog, `dataset` and `then`)
.datasets_read <- function(cat, ds) {
  out <- character()
  add <- function(x, above = character()) {
    if (x %in% c(out, above)) return()
    k <- match(x, cat$dataset)
    th <- if (!is.na(k)) cat$then[k]
    if (!is.null(th) && !is.na(th)) {
      for (r in cat$dataset[match(toupper(.then_reads(th)$name), toupper(cat$dataset))]) if (!is.na(r)) add(r, c(above, x))
    }
    out <<- c(out, x)
  }
  for (x in unique(ds[!is.na(ds)])) add(x)
  out
}

# The datasets the ARD of `a`, `ad`, `pops` (rows of the analyses, the analysis data
# and the populations) is made from, with those a `then:` reads.  One that only the
# R of a data row reads (`study$adam$<NAME>`) is among them for its own `then:`
.ard_datasets_read <- function(cat, a, ad, pops) {
  ds <- .datasets_read(cat, c(a$dataset, pops$dataset, ad$from))
  if (is.null(cat$then) || all(is.na(cat$then))) return(ds)
  own <- unlist(lapply(unique(c(ad$code, ad$then, ad$join)), function(x) .then_reads(x)$name))
  own <- .datasets_read(cat, cat$dataset[toupper(cat$dataset) %in% toupper(own)])
  union(ds, own[!is.na(cat$then[match(own, cat$dataset)])])
}

# What is wrong with the `then:`s of a catalog: a row a problem (`dataset`,
# `message`; `what`: "parse", it does not read as R, which the walk of every `!r`
# says too, "unknown", "self" or "circle"; `names`: the datasets it is about).
# tflplanner says each at the field in its own words
.dataset_then_problems <- function(cat) {
  out <- data.frame(dataset = character(), message = character(), what = character(), names = character())
  add <- function(ds, what, names, text) out[nrow(out) + 1L, ] <<- list(ds, text, what, paste(names, collapse = ", "))
  has <- which(!is.na(cat$then))
  reads <- lapply(stats::setNames(has, toupper(cat$dataset[has])), function(i) unique(toupper(.then_reads(cat$then[i])$name)))
  # the datasets `x` comes to by what it reads
  reach <- function(x, seen = character()) {
    for (r in setdiff(reads[[x]], seen)) seen <- reach(r, c(seen, r))
    seen
  }
  for (i in has) {
    ds <- cat$dataset[i]
    up <- toupper(ds)
    m <- .r_ard_problem(cat$then[i], "then")
    if (!is.null(m)) add(ds, "parse", "", paste0("`then:` ", m))
    no <- setdiff(reads[[up]], toupper(cat$dataset))
    if (length(no)) {
      add(ds, "unknown", no, sprintf("`then:` reads %s, which is no dataset of the list", paste0("study$adam$", no, collapse = ", ")))
    }
    if (up %in% reads[[up]]) {
      add(ds, "self", ds, sprintf("`then:` reads study$adam$%s, the dataset itself: the data is piped into it", ds))
    } else if (up %in% reach(up)) {
      ring <- Filter(function(r) up %in% reach(r), setdiff(reach(up), up))
      add(ds, "circle", ring, sprintf("`then:` reads %s, which reads %s again: take one of the two out", paste(ring, collapse = ", "), ds))
    }
  }
  out
}

# ... as rows of tfl_check_spec() (what does not read as R is the walk's row)
.check_dataset_then <- function(study) {
  p <- .dataset_then_problems(.study_catalog(study))
  p <- p[p$what != "parse", , drop = FALSE]
  if (!nrow(p)) return(.check_rows())
  .check_rows(output_id = NA_character_, part = "study", item = paste0(.study_file("data"), ": datasets$", p$dataset, "$then"),
              level = "error", message = p$message)
}

# The step a program pipes the data into, adam_then("ADAE", \\(data) data |> <then>);
# NULL: none.  `env`: where the other datasets are (none: objects of the program)
.dataset_then_step <- function(text, dataset, env = NULL) {
  if (is.null(text) || is.na(text)) return(NULL)
  ln <- strsplit(text, "\n", fixed = TRUE)[[1L]]
  r <- .then_reads(text)
  # (the last first: the places before it stay)
  for (i in rev(order(r$line, r$from))) {
    l <- ln[r$line[i]]
    from <- if (is.null(env)) regexpr("study\\s*[$]\\s*adam\\s*[$]\\s*`?$", substr(l, 1L, r$from[i] - 1L)) else r$from[i]
    ln[r$line[i]] <- paste0(substr(l, 1L, from - 1L), .r_name(r$name[i]), substring(l, r$to[i] + 1L))
  }
  # (its lines moved in, unless one is inside a text in quotes)
  deep <- paste0("    ", ln)
  same <- identical(parse(text = deep, keep.source = FALSE), parse(text = ln, keep.source = FALSE))
  end <- if (grepl("#", ln[length(ln)], fixed = TRUE)) "\n  )" else ")"
  paste0("adam_then(", q(dataset), ", \\(data) data |>\n", paste(if (same) deep else ln, collapse = "\n"), end)
}
