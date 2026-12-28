# The `ai:` keys of a SPEC file and of study.yml (a report's `ai:` block:
# confirm, assumptions, settings) and what reading them calls.  tflspec's own
# checks and tfl_fill_widths() read these keys, so they stay in tflspec when
# the AI kit moves to tflplanner (they were in the R/ai_*.R files).

# spec/_assumptions.yml written from its rows: each a mapping, its id and
# kind first, an empty field left out; the path
.ai_asm_write <- function(d, rows) {
  f <- .study_path("assumptions", d)
  ord <- c("id", "kind", "output_id", "where", "item", "assumption", "value", "question",
           "status", "note")
  ord <- c(intersect(ord, names(rows)), setdiff(names(rows), ord))
  lst <- lapply(seq_len(nrow(rows)), function(i) {
    r <- as.list(rows[i, ord, drop = FALSE])
    r[!vapply(r, function(z) is.null(z) || is.na(z[1L]), NA)]
  })
  .ai_write_text(yaml::as.yaml(lst, indent.mapping.sequence = TRUE), f)
  f
}

# spec/_assumptions.yml as the review's frame: output_id, sheet (where),
# item, assumption, value, question; `all`: also each row's id and kind (R/ai_assumptions.R),
# its status (`fixed` once the agent applied the person's answer) and note
.ai_folder_assumptions <- function(dir, all = FALSE) {
  extra <- c("id", "kind", "status", "note")
  empty <- data.frame(output_id = character(), sheet = character(), item = character(),
                      assumption = character(), value = character(),
                      question = character(), stringsAsFactors = FALSE)
  if (isTRUE(all)) for (k in extra) empty[[k]] <- character()
  f <- .study_path("assumptions", dir)
  if (!file.exists(f)) return(empty)
  y <- tryCatch(.yaml_read(f), error = function(e) NULL)
  if (!is.list(y) || !length(y)) return(empty)
  if (!is.null(y$assumptions)) y <- y$assumptions
  cell <- function(e, k) {
    v <- e[[k]]
    if (is.null(v) || !length(v)) NA_character_ else as.character(v[[1L]])
  }
  # `all`: every other key an item carries too (a field this version does
  # not know, a person's own), so that writing the file back keeps it
  known <- c("output_id", "where", "item", "assumption", "value", "question", extra)
  others <- if (isTRUE(all)) {
    unique(unlist(lapply(y, function(e) if (is.list(e)) setdiff(names(e), known))))
  } else character()
  others <- others[!is.na(others) & nzchar(others)]
  for (k in others) empty[[k]] <- character()
  rows <- lapply(y, function(e) {
    if (is.character(e)) e <- list(assumption = e)
    r <- data.frame(output_id = cell(e, "output_id"), sheet = cell(e, "where"),
                    item = cell(e, "item"), assumption = cell(e, "assumption"),
                    value = .ai_assumption_value(e$value),
                    question = cell(e, "question"), stringsAsFactors = FALSE)
    if (isTRUE(all)) for (k in extra) r[[k]] <- cell(e, k)
    for (k in others) r[[k]] <- .ai_assumption_value(e[[k]])
    r
  })
  do.call(rbind, c(list(empty), rows))
}

# The levels, one a kind (figure, table, listing): 0 to 3, or NA where the
# agent does not build that kind ("none": the person's check).  One value
# is every kind's; a kind not said keeps the default.  The kinds are the
# defaults' (.ai_spec_defaults$review: the kinds.yml kinds, highest level
# first).
.ai_review_levels <- function(x) {
  d <- .ai_spec_defaults$review
  kinds <- names(d)
  if (!is.list(x)) x <- stats::setNames(rep(list(x), length(kinds)), kinds)
  bad <- setdiff(names(x), kinds)
  if (length(bad)) {
    .ard_stop(sprintf("study.yml ai: review: the kinds are %s; not %s.",
                      paste(kinds, collapse = ", "), paste(bad, collapse = ", ")))
  }
  vapply(kinds, function(k) {
    vs <- unlist(if (is.null(x[[k]])) d[[k]] else x[[k]])
    if (length(vs) > 1L) {
      .ard_stop(sprintf("study.yml ai: review: %s is one value, 0 to 3 or none; not a list (%s).",
                        k, paste(format(vs), collapse = ", ")))
    }
    v <- vs[1L]
    # (YAML reads `yes` as TRUE: no level, and `no` as FALSE: none)
    if (isTRUE(v)) {
      .ard_stop(sprintf("study.yml ai: review: %s is 0 to 3, or none; not yes / true.", k))
    }
    if (isFALSE(v) || (is.character(v) && tolower(v) %in% c("none", "off", "no"))) return(NA_integer_)
    n <- suppressWarnings(as.integer(v))
    if (is.na(n) || !n %in% 0:3) {
      .ard_stop(sprintf("study.yml ai: review: %s is 0 to 3, or none; not %s.", k, format(v)))
    }
    n
  }, 1L)
}

# The series whose style the facts read: the study's one copy; a study that
# has copied none yet (prepare runs before tflplanner::tfl_copy_templates())
# reads the package's series the AI kit names, as the check's copy does
# (tflplanner:::.ai_check_table_run()).  The AI writes for one series a
# request: of several the package's own, the caller says which it is
# (tflplanner's AI tab); several without it stop, as a report's fold does
.ai_facts_series <- function(st) {
  if (is.character(st$dir) && length(st$dir) == 1L && !is.na(st$dir)) {
    have <- .study_series_copies(dirname(.study_series_root(st$dir)))
    if (!length(have) || .style_series_default %in% have) return(.style_series_default)
  }
  .report_fold_series(st)
}

# Whether a file in ai/ is one the agent reads (its instructions, requests,
# first message, repairs): their paths are from ai/.  The person's files
# (status.md, questions.md) keep theirs from the study folder.
.ai_for_agent <- function(file) {
  f <- gsub("[\\]", "/", file)
  b <- basename(f)
  in_ai <- grepl("(^|/)ai/", f)
  in_ai && (b %in% c("AGENTS.md", "agent_prompt.md", "templates.md") ||
              grepl("^instructions-.*[.]md$", b) ||
              grepl("(^|/)ai/(requests|repairs|ars)/[^/]+[.]md$", f) ||
              grepl("(^|/)ai/[.]github/", f))
}

# A text's paths from ai/: `ai/requests/x.md` is `requests/x.md`, and what
# the agent read from spec/ is ai/study_facts.md
.ai_paths_from_ai <- function(x) {
  x <- gsub("(?<![A-Za-z0-9_./-])ai/(?=[A-Za-z_.{<*])", "", x, perl = TRUE)
  x <- gsub("`spec/data[.]yml`,\\s+`spec/defaults[.]yml`", "`study_facts.md`", x, perl = TRUE)
  gsub("(?<![A-Za-z0-9_./-])spec/(data|defaults)[.]yml", "study_facts.md", x, perl = TRUE)
}

# The agent's settings: the package's defaults, under study.yml's
# `ai:` keys (run, requests_per_chat, carry, max_rounds, connection, repair_rounds, language ...)
.ai_spec_defaults <- list(
  run = "one",                           # "one": one request, its questions, its build, then a menu; "batch": all the requests, the questions at the end
  requests_per_chat = 0L,               # stop after this many requests in one chat (0: no limit)
  carry = c("all", "dataset", "section"),  # a decision applies without asking when its scope is one of these (and the agent is sure)
  max_rounds = 3L,                      # asking again about one item: this many times, then "to confirm"
  connection = NULL,                    # the API route: the name of the saved AI API connection (none: not set)
  repair_rounds = 2L,                   # the API route: how many times a check's problems go back to the AI by themselves
  shell_footnotes = "footer",           # the shell's footnotes: the page's "footer" band, or the "table"'s footnotes

  language = "en",
  titles_in_header = character(),       # the output tokens the study standard's header prints (none: the report writes its titles)
  # how deep the agent checks each kind of report it built itself (run.R):
  # 0 the check, 1 + the program, 2 + the facts, 3 + the output; "none": the person's check
  review = list(figure = 3L, table = 2L, listing = 1L)
)

# The settings, under study.yml's `ai:` keys (their one place,
# spec-keys-v2 3.9: spec/defaults.yml has no `ai:`, an old form that
# stops).  The keys `ai:` takes are the list's (R/spec_keys.R): any other
# stops, an old one (`ask_when`, `footnotes_at`, `titles_in_header`)
# saying where it went.  `titles_in_header` is the study's page's, never a
# file's.
.ai_spec_settings <- function(study_dir) {
  s <- .ai_spec_defaults
  # (the study's page: its copied series' style `standard`, the package's
  # series before one is copied, as the facts read it, R/ai_root.R -- with
  # a spec/defaults.yml or not, which holds no page)
  st <- .study_spec_or_null(study_dir)
  pg <- if (!is.null(st)) {
    .page_config_flat(list(page = .style_def_page(.page_style_default, .ai_facts_series(st), st$dir)))
  }
  if (length(pg)) s$titles_in_header <- .page_output_tokens_used(pg)
  for (f in .study_path(c("defaults", "study"), study_dir)) {
    y <- if (file.exists(f)) tryCatch(.yaml_read(f), error = function(e) NULL)
    if (is.list(y) && identical(basename(f), .study_file("defaults"))) {
      # (its keys as the study's read stops on them: `ai:` among them)
      .spec_keys_raise(.defaults_yml_key_problems(y))
      next
    }
    ai <- if (is.list(y)) y$ai else NULL
    if (!is.list(ai)) next
    .ai_keys_check(ai, f)
    for (k in intersect(names(s), names(ai))) if (!is.null(ai[[k]])) {
      # (review: kind by kind, the ones not said as before)
      s[[k]] <- if (identical(k, "review") && is.list(ai[[k]])) utils::modifyList(s[[k]], ai[[k]]) else ai[[k]]
    }
  }
  s$max_rounds <- as.integer(s$max_rounds)
  s$repair_rounds <- .ai_repair_rounds(s$repair_rounds)
  if (!is.null(s$connection)) s$connection <- as.character(unlist(s$connection))[1L]
  s$carry <- as.character(unlist(s$carry))
  s$review <- .ai_review_levels(s$review)
  s$run <- .ai_run(s$run)
  s$requests_per_chat <- .ai_requests_per_chat(s$requests_per_chat)
  s$shell_footnotes <- match.arg(as.character(s$shell_footnotes)[1L], c("footer", "table"))

  s
}

# study.yml ai: run, checked: "one" or "batch"
.ai_run <- function(x) {
  ok <- c("one", "batch")
  v <- as.character(unlist(x))[1L]
  if (is.na(v) || !v %in% ok) {
    .ard_stop(sprintf("study.yml ai: run is %s; not %s.", paste(ok, collapse = " or "),
                      format(if (is.na(v)) "" else v)))
  }
  v
}

# study.yml ai: repair_rounds, checked: an integer >= 0
.ai_repair_rounds <- function(x) {
  v <- suppressWarnings(as.numeric(unlist(x))[1L])
  if (is.na(v) || v < 0 || v != round(v)) {
    .ard_stop(sprintf("study.yml ai: repair_rounds is a whole number, 0 or more; not %s.",
                      format(paste(unlist(x), collapse = " "))))
  }
  as.integer(v)
}

# study.yml ai: requests_per_chat, checked: an integer >= 0
.ai_requests_per_chat <- function(x) {
  v <- suppressWarnings(as.numeric(unlist(x))[1L])
  if (is.na(v) || v < 0 || v != round(v)) {
    .ard_stop(sprintf("study.yml ai: requests_per_chat is a whole number, 0 or more; not %s.",
                      format(paste(unlist(x), collapse = " "))))
  }
  as.integer(v)
}

# A report's `ai: confirm` marks (its file's), as rows: output_id, where,
# item, why
.ai_confirm_rows <- function(o) {
  cf <- o$ai$confirm
  empty <- data.frame(output_id = character(), where = character(), item = character(),
                      why = character(), stringsAsFactors = FALSE)
  if (is.null(cf) || !length(cf)) return(empty)
  cell <- function(e, k) { v <- e[[k]]; if (is.null(v) || !length(v)) NA_character_ else as.character(v[[1L]]) }
  do.call(rbind, c(list(empty), lapply(cf, function(e) {
    if (!is.list(e)) e <- list(why = as.character(e))
    data.frame(output_id = o$id %||% NA_character_, where = cell(e, "where"), item = cell(e, "item"),
               why = cell(e, "why"), stringsAsFactors = FALSE)
  })))
}

# An assumption's `value` -- the value the AI used -- as text: a scalar as
# it is, a list or a vector (the arms, the variables) joined with ", "
.ai_assumption_value <- function(v) {
  if (is.null(v) || !length(v)) return(NA_character_)
  v <- unlist(v, use.names = FALSE)
  if (!length(v)) return(NA_character_)
  paste(as.character(v), collapse = ", ")
}
