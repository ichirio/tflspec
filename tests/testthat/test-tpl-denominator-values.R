# The stack templates' `denominator`: NULL, "data", a number, numbers named by
# the values of `by`, or an analysis data's id (D2a).  Templates: hierarchical,
# ae_pt_freq, ae_max_grade.

dv_args <- list(
  hierarchical = list(hierarchy = c("AEBODSYS", "AEDECOD")),
  ae_pt_freq = list(), ae_max_grade = list())
dv_codelists <- list(TRT01A = c("Drug X", "Control"))
dv_pops <- list(list(id = "SAF", label = "Safety Analysis Set"),
                list(id = "ITT", label = "Intent-To-Treat Analysis Set"))

dv_expand <- function(name, args = list(), ...) {
  tfl_template_expand(name, c(list(population = "SAF"), dv_args[[name]], args, list(...)),
                      codelists = dv_codelists, population = dv_pops)
}
dv_dens <- function(x) lapply(x$ard$analyses, function(a) a$denominator)
dv_ids <- function(x) vapply(x$ard$analysis_data, function(d) d$id, "")
dv_msg <- function(tpl, text) sprintf("%s: %s", tpl, text)
dv_all_msg <- function(tpl) {
  sprintf(paste0("%s: denominator takes NULL (the analysis set), \"data\" (the records' subjects), ",
                 "a number, numbers named by the values of TRT01A, or an analysis data's id."), tpl)
}

# ---- a report: the unknown data id ----

dv_study <- function(root) {
  d <- file.path(root, "study")
  dir.create(file.path(d, "adam"), recursive = TRUE)
  # 12 subjects of DMY-001: 6 a arm; the safety set leaves out 6 and 12
  id <- sprintf("DMY-001-%03d", 1:12)
  sl0 <- tflspec::adsl
  sl <- rbind(sl0[sl0$TRT01A == "Drug X", ][1:6, ], sl0[sl0$TRT01A == "Control", ][1:6, ])
  sl$USUBJID <- id
  sl$TRT01A <- rep(c("Drug X", "Control"), each = 6)
  sl$SAFFL <- ifelse(seq_len(12) %in% c(6, 12), "N", "Y")
  sl$ITTFL <- "Y"
  sl$SEX <- ifelse(seq_len(12) %in% c(1, 2, 4, 7, 9, 10, 11), "F", "M")
  # treatment-emergent events (subjects 6 and 12 are outside the safety set):
  # 1 headache, nausea; 2 headache (mild, then severe); 3 nausea; 6 headache;
  # 7 headache; 8 nausea, vomiting; 12 nausea
  ae <- data.frame(
    n = c(1, 1, 2, 2, 3, 6, 7, 8, 8, 12),
    soc = c("Nervous system disorders", "Gastrointestinal disorders",
            "Nervous system disorders", "Nervous system disorders", "Gastrointestinal disorders",
            "Nervous system disorders", "Nervous system disorders", "Gastrointestinal disorders",
            "Gastrointestinal disorders", "Gastrointestinal disorders"),
    pt = c("Headache", "Nausea", "Headache", "Headache", "Nausea", "Headache", "Headache",
           "Nausea", "Vomiting", "Nausea"),
    sev = c("MILD", "MODERATE", "MILD", "SEVERE", "MILD", "MILD", "MODERATE", "SEVERE", "MILD",
            "MILD"),
    stringsAsFactors = FALSE)
  a0 <- tflspec::adae[1L, ]
  a0 <- a0[rep(1L, nrow(ae)), ]
  a0$USUBJID <- id[ae$n]
  a0$TRT01A <- sl$TRT01A[ae$n]
  a0$AEBODSYS <- ae$soc
  a0$AEDECOD <- ae$pt
  a0$AESEV <- ae$sev
  a0$TRTEMFL <- "Y"
  a0$SAFFL <- sl$SAFFL[ae$n]
  a0 <- a0[setdiff(names(a0), "TRT01AN")]
  for (x in list(list("adsl", sl), list("adae", a0))) {
    haven::write_xpt(tflspec:::.ai_chr(x[[2L]]), file.path(d, "adam", paste0(x[[1L]], ".xpt")))
  }
  .test_study_init(d, adam = "adam", study_id = "DMY-001")
  copy_init_series(d)
  list(dir = d, adsl = sl, adae = a0)
}

# a report of a template: its ARD (as a data frame) and the header's text
dv_report <- function(s, name, args, own = NULL) {
  f <- file.path(s$dir, "spec", "outputs", "T-DV.yml")
  tfl_write_output(tfl_set_report_set(tfl_output("T-DV", "table",
                              template = c(list(name = name), c(list(population = "SAF"), args)),
                              ard = own), "SAF"), f)
  st <- tfl_read_study_spec(s$dir)
  ard <- suppressMessages(tfl_build_ard(st, output_id = "T-DV", dir = s$dir, save = FALSE))
  ro <- tfl_resolve_output(tfl_read_output(f), st)
  p <- suppressMessages(tfl_content_run(ro, ard))
  pg <- suppressMessages(rtfreporter::plan_apply(p, "pages"))
  hdr <- vapply(unlist(pg[[1L]]$col_header, recursive = FALSE), function(z) {
    paste(as.character(unlist(z)), collapse = "")
  }, "")
  list(ard = as.data.frame(ard), header = gsub("\n", " ", hdr, fixed = TRUE))
}

# the counts the ARD gives a preferred term: n, N and p of the arm
dv_cells <- function(ard, var, level, arm, analysis = NULL, pt = NULL) {
  chr1 <- function(z) vapply(z, function(v) paste(as.character(unlist(v)), collapse = "|"), "")
  k <- ard$variable == var & chr1(ard$variable_level) == level & chr1(ard$group1_level) == arm
  if (!is.null(analysis)) k <- k & ard$analysis_id == analysis
  # (the term in an outer level of the row's keys)
  if (!is.null(pt)) {
    g <- setdiff(grep("^group[0-9]+_level$", names(ard), value = TRUE), "group1_level")
    k <- k & Reduce(`|`, lapply(g, function(col) chr1(ard[[col]]) == pt))
  }
  a <- ard[k, ]
  stats::setNames(as.numeric(unlist(a$stat[match(c("n", "N", "p"), a$stat_name)])), c("n", "N", "p"))
}
dv_skip <- function() {
  skip_on_cran()
  skip_if_not_installed("haven")
  skip_if_not_installed("cards")
  skip_if_not_installed("dplyr")
  skip_if_not_installed("rtfreporter")
}

# ---- the numbers, by hand, from the data ----

# subjects of the safety set with a treatment-emergent event, by hand
dv_by_hand <- function(s) {
  sl <- s$adsl
  ae <- s$adae
  saf <- sl[sl$SAFFL == "Y", ]
  ae <- ae[ae$USUBJID %in% saf$USUBJID, ]
  arms <- c("Drug X", "Control")
  cnt <- function(pt = NULL, soc = NULL, sev = NULL, arm) {
    z <- ae[ae$TRT01A == arm, ]
    if (!is.null(pt)) z <- z[z$AEDECOD == pt, ]
    if (!is.null(soc)) z <- z[z$AEBODSYS == soc, ]
    length(unique(z$USUBJID))
  }
  list(arms = arms, cnt = cnt,
       set = vapply(arms, function(a) sum(saf$TRT01A == a), 0L),
       itt = vapply(arms, function(a) sum(sl$TRT01A == a), 0L),
       tested = vapply(arms, function(a) cnt(arm = a), 0L))
}

test_that("hand counts of the fixture: the checks below rest on them", {
  dv_skip()
  s <- dv_study(withr::local_tempdir())
  h <- dv_by_hand(s)
  expect_identical(unname(h$set), c(5L, 5L))
  expect_identical(unname(h$itt), c(6L, 6L))
  expect_identical(unname(h$tested), c(3L, 2L))
  expect_identical(c(h$cnt(pt = "Headache", arm = "Drug X"), h$cnt(pt = "Headache", arm = "Control")),
                   c(2L, 1L))
  expect_identical(c(h$cnt(pt = "Nausea", arm = "Drug X"), h$cnt(pt = "Nausea", arm = "Control")),
                   c(2L, 1L))
})
