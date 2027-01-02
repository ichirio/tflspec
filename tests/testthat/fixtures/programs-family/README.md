# programs-family: the study's report and ARD programs, frozen

Golden fixtures of `test-report-programs.R` (tflspec#910, step G5-1c): the
report programs and ARD programs tflplanner wrote before they moved to
tflspec (`tfl_report_program()`, `tfl_ard_program()`).  No program's text may
change in the move; these files are the text it had.

## How they were frozen

1. Baseline: tflplanner and tflspec as on their branches
   `s1/g5-1b-setup` (tflplanner 2ed24898, tflspec 13372fd4), rtfreporter
   d305c19, installed into a library of their own.
2. Phase A (before any change): for each study below, tflplanner wrote
   - `out/<study>/tfl/<id>.R`: each report's program, `program_code()` in
     the study's code context, as a save writes it;
   - `out/<study>/data/<id>.R`: its data part as a preview makes it
     (`data_lines(todo = FALSE)`, the app's session: no study context);
   - `out/<study>/ard/ard_setup.R` and `out/<study>/ard/<id>.R`: the ARD
     setup and each output's ARD program.

   A program that gave an error holds `ERROR: <its message>`.  The date
   is 2026-11-20 and the `#  Generated  :` line is masked
   (`<masked>`), as it names the generator's version.  A file is the
   program's lines joined by `\n`, with a last `\n`.
3. Phase B (after the move): the moved tflplanner gave the same text for
   every file above, and wrote `in/<study>.rds`: the values tflplanner
   gives tflspec (`.report_values()` of each report, `.report_shared()`,
   the company's inputs `.report_standards()`, the code context's attached
   packages, the layout, the date, the ARD spec and codelists).  Values
   tflplanner gives as functions are worked out; an error a value gave is
   kept as its condition.  A study with a YAML spec has a copy of its
   `study.yml` and `spec/` in `study/<study>/`: its spec reads its series
   copies from there.  A study with ARD programs also has a byte copy of
   the study's own function files (the study key `source`, e.g.
   `programs/ard/functions/ard_cv_geomean.R`) in `study/<study>/`: an ARD
   program's fingerprint (`definition = "<md5>"`) reads their md5, so the
   test passes that folder as `dir`.  The repository's `.gitattributes`
   keeps every file here as it was made (`-text`: no line-end change on
   checkout).

## Studies

- `sample`: SAMPLE-01 (`create_sample_study()`), the default company home.
- `sample-company`: SAMPLE-01 under a company home where every input
  differs from tflplanner's own: its code templates, its settings
  (`listing_type: compact`), its figure sizes, the labels of its ARD
  statistics and methods.
- `edited`: SAMPLE-02 edited in every screen kind (as G5-0 did): a
  figure with a content key, a code SPEC report (its own R), template
  reports of each kind (`T-TPL`, `L-TPL`, `F-TPL`), figures of their own
  code, a Rework (one and two R steps), a Plot Designer figure, steps of a
  report's own code, figures
  whose ARD is their own, a table's or taken in, an ARD taken in by a
  table.
- `sheets`: a planner with no YAML spec and no study: tables, listings
  and figures from the sheets.

Two of G5-0's screen edits of `edited` did not apply when frozen: the
first listing from the data (`L-99-1`: tflplanner's `first_listing()`
is gone) and the titles with quotes (`set_page_line()` is gone).  The
listing kind is still covered by `L-16-2-7`, `L-91`, `L-92` and `L-TPL`.

The AI sample study was not frozen: it has no reports.

## spec_version

The study.yml of `sample` and `sample-company` (SAMPLE-01, as tflplanner's
`create_sample_study()` wrote it) and the setup-family's study.yml
(`tests/testthat/fixtures/setup-family/study/`, written by hand when
frozen) say `spec_version: 3` since the old forms stop (canon 11-10
:377): edited by hand, as no program's text reads the version.  SAMPLE-01
is tflplanner's one source (#891): a change to it is a PR there, not a
data-raw run.

## The rounding: `spec/options.yml`

The study's rounding has one place since the 12-01 decisions (PR-1,
`spec/options.yml` `rounding: sas`); before it was `spec/defaults.yml`
`force: {content: [{plan_digits: {rounding: sas}}]}` (canon 1.33).
The `sample` and `sample-company` copies (study.yml, spec/defaults.yml)
and the setup-family's study were moved to it by hand (study.yml's
`settings: rounding` and the defaults' `plan_digits: {rounding: sas}` card
taken out, `force:` added), and so was the study spec frozen in
`in/sample.rds` and `in/sample-company.rds` (its `study$study$settings$rounding`
and that defaults card taken out, `study$force` added; every other value
checked identical when rewritten).  No program's text in
`out/` changed.

## Changed on purpose since

- 2026-11-28 (CANON-3): the ARD programs write a report's code lists as
  codes only (`cl_sex <- c("F", "M")`), so `out/*/ard/<id>.R` of the
  reports with labelled lists were written again; only their `cl_*` lines,
  the `#  Checksum` line and the fingerprint changed.
- 2026-11-29 (tflspec#1037): only the object named `ard` joins the study
  ARD, so a report's ARD program names it: `ard <- bind_items(...)` (or
  `ard <- .ard_<id>`), then `save_ard(ard, report_id, definition = ...)`.
  `out/*/ard/<id>.R` were written again; only those last lines changed (the
  fingerprint kept as frozen: it is masked in the comparison).
- 2026-11-29 (tflspec#1038): one study setup for the ARD and the report
  programs.  `out/*/ard/ard_setup.R` is gone: what it held (the study's own
  analysis functions, `tfl_stats`, `fmt_default`,
  `options(tflspec.ard_sources)`) is the ARD section of
  `out/<study>/study_setup.R`, new: `tfl_setup_program("study_setup")` with
  the study's values in `in/<study>.rds` (its spec, the ARD definition,
  `shared$setup`, the company's ARD catalogs, the attached packages).  Every
  program sources `programs/study_setup.R` instead of `ard_setup.R` or
  `report_setup.R`; the report programs (`out/*/tfl/<id>.R`) and the data
  parts (`out/*/data/<id>.R`) no longer hold the study's setup code (it is
  in study_setup.R's common section, once).  All were written again by the
  generators; an ARD program's `definition = "<md5>"` is now the value the
  generator gives (masked in the comparison, as before).
- 2026-11-29 (#954): the ARD fingerprint is the same on every platform
  (R/fingerprint.R: no `print()`, UTF-8 bytes with `\n`, the C locale's
  order, a function file's line ends as `\n`).  Every fingerprint changed
  once, so the `definition = "<md5>"` line of each `out/*/ard/<id>.R` was
  written again (48 files), from `tfl_ard_spec_hash()` of the file's own
  inputs; no other byte changed.  The golden test no longer masks it.
- 2026-11-30 (tflspec#1038 merged with next's #954): the
  `definition = "<md5>"` line of 40 `out/*/ard/<id>.R` written again by the
  generators (#1038's programs, #954's fingerprint); no other byte changed.
  The comparison does not mask it (#954), whatever #1038's entry says.
- 2026-11-29 (tflspec#1027 part 1): each report's ARD is its own file,
  `output/ard/report/<id>.rds`, with its record `<id>.csv`; a run collects
  them into `output/ard/ard.rds` (`collect_ard()`).  Written again by the
  generators:
  - `out/*/ard/<id>.R`: the `#  Output` banner line names the report's file,
    and the comment above `save_ard()` says so (the call is as it was);
  - `out/*/data/<id>.R` and `out/*/tfl/<id>.R`: a table's data part reads
    `{ARD}`, now the report's own file (`readRDS("output/ard/report/<id>.rds")`,
    or through `path_ard`); a figure reads its ARD with `read_ard("<id>")`
    in place of reading the study ARD and filtering it;
  - the setup-family's `out/study_helpers.R`: `report_ard_file()`,
    `save_ard()` writing the report's file and record, `read_ard()` and
    `ard_fingerprint()` reading them, and `collect_ard()`.
  By hand: the study key `output` (now retired: a key `output` stops) was
  taken out of `study/sample/study.yml` and `study/sample-company/study.yml`.
  `in/*.rds` are as frozen: their ARD definitions still hold the key and
  `shared$study_ard`, which the generators no longer read.
- 2026-12-01 (PR-1, options.yml): the study's rounding moved from
  `spec/defaults.yml` `force:` to `spec/options.yml` `rounding: sas`.  Edited
  by hand (the studies are copies of tflplanner's SAMPLE-01): the `force:`
  block of `study/sample/spec/defaults.yml` and
  `study/sample-company/spec/defaults.yml` taken out and a new
  `spec/options.yml` beside each; `in/sample.rds` and `in/sample-company.rds`
  hold the study spec with `study$force` made `study$options$rounding` and
  `study$options` (the defaults' options) named `study$defaults_options`.
  The setup-family's study (`tests/testthat/fixtures/setup-family/study/`,
  `rounding: r`) and `twin/defaults-sample01.yml` moved the same way.  No
  program's text in `out/` changed.
- 2026-12-01 (PR-2, STUDY_* tokens): the fields marked `token: true` in
  `inst/spec/study_fields.yml` are tokens (`STUDY_ID`, `STUDY_TITLE` ...), so
  the setup's `options(rtfreporter.tokens = )` lists them first.  Changed:
  `setup-family/out/study_setup.R` (six `STUDY_*` entries of the fixture
  study XMP-204) and `out/sample/study_setup.R`, `out/sample-company/study_setup.R`
  (five `STUDY_*` entries of the sample study, SAMPLE-01; nine added lines each);
  written again by `setup_fx_programs()` of `test-setup-programs.R` and the
  makers of `test-report-programs.R`.  Unchanged: every other file of this
  family (`edited`, `sheets`, all report and ARD programs), and
  `_snaps/golden-rtf.md` (the studies' headers say the id as before).
- 2026-12-01 (PR-2b, plan 15 and 16.2): a report's tokens are its top-level
  `tokens:`, before `page:`; `page: tokens:` is an old form.  Changed (input
  files moved, output unchanged): the `tokens:` map of every report file
  under `study/sample/spec/outputs/` and `study/sample-company/spec/outputs/`
  (20 files each: F-14-2-1 ... T-14-3-1C) moved from `page:` to the top
  level, and in `in/sample.rds` and `in/sample-company.rds` the same move in
  each report's `output` and `spec_output` (38 each; the rest of the values as
  frozen).  Also moved the same way: `twin/T-14-1-1C.yml`, `T-14-1-1T.yml`,
  `T-14-3-1C.yml`, `T-14-3-1T.yml` and the package's sample
  `inst/extdata/spec-yaml/outputs/T-14-1-1.yml`.  `{OUTPUT_SECTION}` is an
  ordinary token (no built-in style uses it).  Unchanged: every file under
  `out/` and `_snaps/golden-rtf.md`.
- 2026-12-03 (PR-3a package 3, plan 12.2): SAMPLE-01's page set `compact`
  is named `small_table`, as the series' style (style names only).  Edited
  by hand: `study/sample/spec/defaults.yml` and
  `study/sample-company/spec/defaults.yml` (`styles: compact:` ->
  `small_table:`), the `style: compact` of their `T-14-3-1.yml` and
  `T-14-3-1C.yml`, and the same in `twin/defaults-sample01.yml`,
  `twin/T-14-3-1C.yml`, `twin/T-14-3-1T.yml`; `in/sample.rds` and
  `in/sample-company.rds` renamed the same way (the `styles` element and the
  reports' `style` values).  Changed in `out/sample/` and
  `out/sample-company/`: the setup's objects `header_compact` /
  `footer_compact` are `header_small_table` / `footer_small_table`
  (`study_setup.R`, and `header =` in `tfl/T-14-3-1.R`, `tfl/T-14-3-1C.R`);
  no other byte changed.  Unchanged: `in/edited.rds`, `out/edited/` (it
  keeps `compact`), `out/sheets/` and `_snaps/golden-rtf.md`.
- 2026-12-03 (PR-3b, plan 23 P3 and P4): every report folds on its
  template's chain, and the study's page and cards live in its copy of the
  series.  Rewritten by a one-off script (dev/, deleted after use):
  `study/sample/` and `study/sample-company/` hold `spec/series/tflspec_v1/`,
  a copy of the installed series whose `standard.yml` has the study's page
  (the old `page: defaults:` and the sets' pages, written once), whose
  `standard_table.yml` has the study's cards (the old `content: defaults:`,
  with `id:`) and whose `small_table.yml` has the study's small page;
  `spec/defaults.yml` keeps `codelists`, `adam_meta`, `figure_style` and
  `ard_statistics` (those it has); `settings.style` left `study.yml`; each
  report names `template: {name: tflspec_v1/<style>}` and has no
  `extends:` or `style:` (`style: small_table` became
  `tflspec_v1/small_table`; F-14-2-3/-4's bare `template: km_simple` /
  `forest_hr`, a figure preset, `tflspec_v1/standard_figure`).
  `in/sample.rds` and `in/sample-company.rds` hold the study spec and the reports read again from those files.
  Changed in `out/sample/` and `out/sample-company/` (22 lines each): a
  band's setup object is named after the definition that last sets its
  lines, so `study_setup.R` no longer writes `header_small_table` /
  `footer_small_table` (the same lines as `header_standard` /
  `footer_standard`, 20 lines), and `tfl/T-14-3-1.R` and `tfl/T-14-3-1C.R`
  say `header = header_standard` (1 line each).  No other byte changed.
  Unchanged: `in/edited.rds`, `in/sheets.rds`, `out/edited/`, `out/sheets/`
  and `_snaps/golden-rtf.md`.
- 2026-12-03 (PR-3b, plan 23 P3; canon 12-01 :516): the setup-family's
  study keeps its page in its copied series' `standard` style (the old
  default set `house` of `spec/defaults.yml` is the copy's `standard.yml`),
  and a setup object is named after the definition that last changes the
  band's fixed lines.  Written again by `setup_fx_programs()` of
  `test-setup-programs.R`: in `setup-family/out/study_setup.R`,
  `header_house` / `footer_house` are `header_standard` /
  `footer_standard` (2 lines).  No other byte changed.
- 2026-12-02 (PR-K, the KM interval's default): the Kaplan-Meier interval's
  default transformation is log-log, read from the ARD methods catalog's
  `defaults` of `km` (plan 17.3, canon tfl_dev 1a48d5a).  Written again by
  the generators: `out/{sample,sample-company,edited}/{tfl,data}/F-14-2-3.R`
  (km_simple's figure): the `survfit2()` line gains `, conf.type = "log-log"`;
  no other byte changed.  `out/*/ard/T-14-2-2.R` and the other KM figure
  programs (F-14-2-2: its own survfit) did not change.
- 2026-12-08 (tflspec#1157, several `extends:`, canon 12-07): tflspec_v1
  gains the styles `page_standard`, `style_table` and the
  template `standard_summary`, copied into `study/sample/` and
  `study/sample-company/` (`spec/series/tflspec_v1/templates/`) and the
  setup-family's study.  `page_standard` writes its own header and
  footer, so the setup writes their objects too (P3, unchanged): written
  again by `prog_fx_setup()` of `test-report-programs.R` and
  `setup_fx_programs()` of `test-setup-programs.R`, `out/sample/`,
  `out/sample-company/` and `setup-family/out/` `study_setup.R` gain
  `header_page_standard` / `footer_page_standard` (12 lines each).
  No other byte changed.  Unchanged: `in/*.rds`, `out/edited/`,
  `out/sheets/` and `_snaps/golden-rtf.md`.
- 2026-12-08 (the style switch, canon 12-07/12-08): tflspec_v1's styles are
  four page styles (`page_standard`, `page_small`, `standard_a4`,
  `small_a4`, every page value written) and two looks
  (`style_table`, `style_figure`); `standard`,
  `standard_table`, `standard_listing`, `standard_figure`, `small_table`,
  `small_listing` and `standard_summary` are gone.  The copies in
  `study/sample/` and `study/sample-company/` (and the setup-family's) were
  rebuilt from their own old styles: each page style holds the study's
  page (its old `standard.yml`; the small ones its old `small_table.yml`'s
  margins and font), `style_table.yml` its cards.  The reports'
  `template:` name the page and the look (`[tflspec_v1/page_standard,
  tflspec_v1/style_table]`; `small_table` ->
  `[page_small, style_table]`, `standard_listing` ->
  `page_standard`, `standard_figure` -> `[page_standard,
  style_figure]`), in the YAML and in `in/sample.rds` and
  `in/sample-company.rds`.  Written again by the generators of
  `test-report-programs.R` and `test-setup-programs.R`: in `out/sample/`
  and `out/sample-company/`, each report's `rtf_document()` writes the
  page's paper, orientation, margins and font, and its bands are the page
  style's objects (`header_page_standard`, `header_page_small`); the
  setups (and `setup-family/out/study_setup.R`) write the four page
  styles' header and footer objects and the study's font.  The study's
  small page now governs its listings too: these copies had their
  `small_table` at 16 half-points (the package's `small_table` and
  `small_listing` were both 14), so a listing on `page_small` is 16 here;
  the package's output does not change.  Unchanged:
  `in/edited.rds`, `in/sheets.rds`, `out/edited/`, `out/sheets/`.
- 2026-12-17 (tflspec#1294, the ARD of no records, spec SR1272-SR1275):
  a summary or a count in an ARD program goes through the study helper
  `ard_or_none()`, which makes the ARD of no records too.  Written again by
  the generators of `test-report-programs.R` (`out/*/ard/<id>.R`): each
  such call `ard_tabulate(...)` / `ard_summary(...)` /
  `ard_tabulate_value(...)` reads `ard_or_none(ard_tabulate, ...)` and so on
  (a one-line call is now written over several lines).  The ARD
  definitions are those of `in/*.rds` (frozen), so the analysis
  `ANY_RECORD` is not in them.  And by `setup_fx_programs()` of
  `test-setup-programs.R`: `setup-family/out/study_helpers.R` gains
  `ard_or_none()` and `records_none()`, and `bign_drop()` takes ANY_RECORD
  out too.  No other byte changed.  Unchanged: `in/*.rds`, `out/*/tfl/`,
  `out/*/data/`, `out/*/study_setup.R` and `_snaps/golden-rtf.md`.


- 2026-12-20 (tflspec#1268, spec 1-10-1-1): a report's `data:` is data rows
  only; a figure's `data:` map is no longer read.  Rewritten by a one-off script
  (not kept): the `data:` of F-14-2-1..4 in `study/sample/` and
  `study/sample-company/` and the same reports' `output` and `spec_output` in
  `in/sample.rds` and `in/sample-company.rds` -- a figure's population its
  subjects row (`{id: adsl_sub, from: ADSL, population: SAF}`), its steps a
  records row (`where`, `then`) and analysis items (F-14-2-3's `fit`, a
  `type: model` item; F-14-2-4's `est`, a `type: value` item, its rows after
  its `analysis_data` rows).  No file under `out/` changed.

## Rows a page: each template's own value (12-18)

The series has one rows-a-page value per template (`max_rows_t_summary`,
`max_rows_t_hierarchy`, ...; `max_rows` is gone): the largest count that
fits that template's usual column heading and about 4 footnote lines on
its page style.  The `sample` and `sample-company` reports that write their
own `max_rows` are coded `page_standard` + `style_table` tables: 26 (the
2-row heading's value), except T-14-1-5 and T-14-1-6, whose 5 footnote
lines need 22.  Before: T-14-0-1, T-14-1-2, T-14-1-3, T-14-2-3 24;
T-14-1-1, -1C, -1S, T-14-1-4, T-14-2-1 30; T-14-1-5, T-14-1-6 45.  They
changed in their YAML, in `in/sample.rds` and `in/sample-company.rds` (the
reports' `plan_paginate_rows` args, `output` and `spec_output`), and in
`out/<study>/tfl/<id>.R` (only the `plan_paginate_rows(max_rows = )`
line).  Unchanged: `in/edited.rds`, `in/sheets.rds`, `out/edited/`,
`out/sheets/`.

## The figure designer's figures: an old form

A figure designer's design (its layers as content, its data steps, `plot:`,
`plots:`, `compose:`) is an old form: a report program of one stops.  The
`sample` and `sample-company` F-14-2-3 and F-14-2-4 were designs; their
YAML is now a report of the series' figure templates (F-14-2-3
`tflspec_v1/f_km`, F-14-2-4 `tflspec_v1/f_forest_hr`), and
`out/<study>/{tfl,data}/` of the two is the program made from it.  In
`edited`, the designs (F-14-2-3, F-14-2-4, F-95, F-99-2, F-TPL) hold the
old form's stop (`ERROR: ...`).  `in/*.rds` did not change.

## The ADaM lines, and F-14-2-3 / F-14-2-4 made again (12-22)

- tflspec#1431 (SR0117, the listing part): a report or ARD program lists,
  right after `source(setup)`, the ADaM it reads (`adsl <- study$adam$adsl`).
  Written again by the generators of `test-report-programs.R`; the only change
  in `out/*/ard/` and `out/*/tfl/` of the studies is these added lines.
- `in/sample.rds` and `in/sample-company.rds`: the values of F-14-2-3 and
  F-14-2-4 were the old Plot Designer form (`plot:`), which stops since
  tflspec#1432, so their golden files were an error text.  Made again from
  the study files `study/<study>/spec/outputs/F-14-2-3.yml` and
  `F-14-2-4.yml` (`f_km` and `f_forest_hr` template reports): `output` and
  `spec_output` are what `tfl_read_outputs()` reads; `design` is `NULL`
  (F-14-2-4: `list(figure = TRUE)`, its template has `figure:`); `ard_source`
  is `none` for F-14-2-3 (its model makes no ARD) and `own` for F-14-2-4; `adata` lists `adsl_sub` and `adtte_sub`; `description`,
  `file`, `fig_codelists` and `size` are as frozen.  In the ARD definition
  (`ard$spec`, `shared$ard`, `shared$ard_spec`) only the rows of these two
  outputs (`analysis_data`, `analyses`, `conditions`) were replaced by the
  ones `.ard_spec_of_study()` gives, so every other ARD program (and its
  `definition = "<md5>"`) is as it was.  Written again: `out/{sample,
  sample-company}/tfl/F-14-2-3.R` and `F-14-2-4.R`, their `data/` parts and
  `ard/F-14-2-4.R`, which are programs again.  `in/edited.rds` keeps the
  Plot Designer form on purpose (`test-a2-figures.R` reads its stop).

- 2027-01-02: the key `setup:` of study.yml ended (the study's code is
  `programs/study_user.R`).  It was taken out of `study/sample/study.yml`
  and `study/sample-company/study.yml` by hand, and its block out of
  `out/{sample,sample-company,edited}/study_setup.R` (written again by the
  generators).  `in/*.rds` are as frozen: their `shared$setup` is no longer
  read.
