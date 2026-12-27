# Hand-made numbers for the t_event difference column tests (test-event-diff.R), base R only:
# fictional arms P (control), A, B; Wilson limits and Newcombe's MOVER by the
# formulas.  Arm B has women only (page M: N = 0).
ed_data <- function() {
  mk <- function(arm, n, f) data.frame(USUBJID = sprintf("%s-%02d", arm, seq_len(n)), TRT01A = arm,
                                       SEX = ifelse(seq_len(n) <= f, "F", "M"), SAFFL = "Y",
                                       DTHFL = "", stringsAsFactors = FALSE)
  adsl <- rbind(mk("P", 20, 10), mk("A", 20, 10), mk("B", 16, 16))
  adsl$DTHFL[adsl$USUBJID == "A-03"] <- "Y"
  rec <- function(arm, ids, ser = integer(), n_rec = 2L) {
    u <- sprintf("%s-%02d", arm, ids)
    d <- data.frame(USUBJID = rep(u, each = n_rec), AESEQ = rep(seq_len(n_rec), length(u)),
                    TRTEMFL = "Y", AESER = "N", AESEV = "MILD", AEBODSYS = "SOC", AEDECOD = "PT", stringsAsFactors = FALSE)
    d$AESER[d$USUBJID %in% sprintf("%s-%02d", arm, ser) & d$AESEQ == 1L] <- "Y"
    d
  }
  # ANY subjects: P 12, A 15, B 8; SER: P 2, A 4, B 0
  adae <- rbind(rec("P", 1:12, ser = 1:2), rec("A", 1:15, ser = 1:4), rec("B", 1:8))
  adae <- merge(adae, adsl[c("USUBJID", "TRT01A", "SEX", "SAFFL")], by = "USUBJID", sort = FALSE)
  list(adsl = adsl, adae = adae)
}
ed_wilson <- function(x, n, z) {
  p <- x / n
  h <- z * sqrt(p * (1 - p) / n + z^2 / (4 * n^2))
  c((p + z^2 / (2 * n) - h) / (1 + z^2 / n), (p + z^2 / (2 * n) + h) / (1 + z^2 / n))
}
ed_newcombe <- function(x1, n1, x2, n2, level = 0.95) {
  if (!(n1 > 0 && n2 > 0)) return(c(NA_real_, NA_real_, NA_real_))
  z <- qnorm(1 - (1 - level) / 2)
  p1 <- x1 / n1; p2 <- x2 / n2
  l1 <- ed_wilson(x1, n1, z); l2 <- ed_wilson(x2, n2, z)
  c(p1 - p2, p1 - p2 - sqrt((p1 - l1[1])^2 + (l2[2] - p2)^2),
    p1 - p2 + sqrt((l1[2] - p1)^2 + (p2 - l2[1])^2))
}
ed_hand <- function(d, ref, cmp, sex = NULL) {
  sub <- d$adsl; ae <- d$adae
  if (length(sex)) { sub <- sub[sub$SEX == sex, ]; ae <- ae[ae$SEX == sex, ] }
  cnt <- function(u, g) length(unique(u[u %in% sub$USUBJID[sub$TRT01A == g]]))
  N <- function(g) sum(sub$TRT01A == g)
  cond <- list(ANY = ae$USUBJID, SER = ae$USUBJID[ae$AESER == "Y"], NONE = character(),
               DEATH = sub$USUBJID[sub$DTHFL == "Y"])
  out <- NULL
  for (id in names(cond)) for (g in cmp) {
    r <- 100 * ed_newcombe(cnt(cond[[id]], g), N(g), cnt(cond[[id]], ref), N(ref))
    out <- rbind(out, data.frame(id = id, pair = paste(g, "vs", ref), n = cnt(cond[[id]], g), N = N(g),
                                 n_ref = cnt(cond[[id]], ref), N_ref = N(ref),
                                 estimate = r[1], conf.low = r[2], conf.high = r[3]))
  }
  out
}

# A study of that data in a temp folder and one report of `template` (t_event or
# t_hierarchy), its ARD, its RTF text and its resolved code SPEC.  `by_codes`: the
# groups of TRT01A's code list; `extra`: more lines under `template:`.
ed_run <- function(extra = character(), by_codes = c("P", "A", "B"), template = "t_event",
                   where = NULL, events = NULL, labels = NULL, dir = withr::local_tempdir(.local_envir = parent.frame())) {
  d <- ed_data()
  dir.create(file.path(dir, "adam"), recursive = TRUE)
  for (x in c("adsl", "adae")) haven::write_xpt(d[[x]], file.path(dir, "adam", paste0(x, ".xpt")))
  .test_study_init(dir, adam = "adam", study_id = "ED-1")
  copy_series_templates(dir, series = "tflspec_v1")
  labs <- labels %||% c(P = "Placebo", A = "Drug X", B = "Drug Y")[by_codes]  # (none: no code list)
  y <- c("id: T-1", "kind: table", "label: Subjects", if (length(by_codes)) c("codelists:", "  TRT01A:",
         sprintf("    - {value: %s, label: %s}", names(labs), labs)),
         "template:", paste0("  name: tflspec_v1/", template), "  population: !unset", "  by: [TRT01A]",
         "  from: ADAE", if (length(where)) paste0("  subject_where: !r ", where), extra,
         if (template == "t_event") c("  events:", events %||% c(
           "    - {id: ANY, label: Any TEAE, where: !r TRTEMFL == \"Y\"}",
           "    - {id: SER, label: Serious TEAE, where: !r TRTEMFL == \"Y\" & AESER == \"Y\", indent: 1}",
           "    - {id: NONE, label: None, where: !r AESEV == \"NO SUCH\"}",
           "    - {id: DEATH, label: Death, data: adsl_sub, where: !r DTHFL == \"Y\"}"))
         else "  hierarchy: [AEBODSYS, AEDECOD]")
  f <- file.path(dir, "spec", "outputs", "T-1.yml")
  writeLines(y, f)
  st <- tfl_read_study_spec(dir)
  tfl_write_output(tfl_template_to_spec(tfl_read_output(f), st), f)
  st <- tfl_read_study_spec(dir)
  ard <- suppressMessages(tfl_build_ard(st, dir = dir, output_id = "T-1", save = FALSE))
  rtf <- suppressWarnings(suppressMessages(tfl_run_output("T-1", dir = dir)))
  raw <- paste(readLines(rtf, warn = FALSE), collapse = "\n")
  # (rtf: the padding of the aligned cells folded to one space; raw: as printed)
  list(ard = as.data.frame(ard), spec = yaml::read_yaml(f), raw = raw,
       rtf = gsub(" +", " ", gsub("\\u160?", " ", raw, fixed = TRUE)))
}

# The cell of a hand-made row, as the table prints it
ed_cell <- function(h) ifelse(is.na(h$estimate), "-", sprintf("%.1f (%.1f, %.1f)", h$estimate, h$conf.low, h$conf.high))

# The difference rows of an ARD as one row a condition and comparison
ed_diff_rows <- function(ard, page = NULL) {
  x <- ard[grepl("^diff", ard$context), ]
  if ("COMPARISON" %in% names(x)) NULL
  cmp <- if ("COMPARISON" %in% names(x)) as.character(x$COMPARISON) else rep(NA_character_, nrow(x))
  v <- function(s) vapply(which(x$stat_name == s), function(i) as.numeric(x$stat[[i]]), 0)
  i <- which(x$stat_name == "estimate")
  data.frame(id = as.character(x$variable[i]), cmp = cmp[i], estimate = 100 * v("estimate"),
             conf.low = 100 * v("conf.low"), conf.high = 100 * v("conf.high"), stringsAsFactors = FALSE)
}

# The heading lines of the difference columns of a resolved report: the text of
# each header cell that names the difference
ed_head <- function(spec) {
  cards <- spec$content
  h <- Filter(function(z) !is.null(z$plan_col_header), cards)[[1L]]$plan_col_header$header
  h <- Filter(function(z) grepl("Risk difference", z$text %||% ""), h)
  lapply(h, function(z) z[c("cols", "text")])
}

# The header cells of a run's RTF: the groups' (the cells with an N) and the difference columns' (the cells
# that say "Risk difference"), each in the order the page prints them, the text of its first line
ed_head_cells <- function(rtf) {
  row <- grep("n \\(%\\)", strsplit(rtf, "\\trowd", fixed = TRUE)[[1L]], value = TRUE)[1L]
  cells <- strsplit(row, "\\cell", fixed = TRUE)[[1L]]
  cells <- trimws(sub("^.*\\\\ri0 ", "", cells))
  first <- sub("\\\\line.*$", "", cells)
  list(groups = first[grepl("(N=", cells, fixed = TRUE)],
       pairs = first[grepl("Risk difference", cells, fixed = TRUE)])
}

# The printed cells of the difference columns of a run's RTF: for each page's body rows the last `k`
# cells, the padding spaces (no-break) as spaces; a list of character vectors, one a column
ed_diff_cells <- function(rtf, k) {
  rows <- strsplit(rtf, "\\row", fixed = TRUE)[[1L]]
  rows <- rows[lengths(gregexpr("\\cell", rows, fixed = TRUE)) > k + 1L]
  cells <- lapply(rows, function(r) {
    z <- strsplit(r, "\\cell", fixed = TRUE)[[1L]]
    gsub("\\u160?", " ", sub("^.*\\\\ri0 ", "", z), fixed = TRUE)
  })
  cells <- Filter(function(z) length(z) > k && grepl("^ *-?[0-9]|^ *- *$", z[length(z)]), cells)
  lapply(seq_len(k), function(j) vapply(cells, function(z) z[length(z) - k + j], ""))
}
