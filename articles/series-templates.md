# Series base templates: t_summary and t_hierarchy

A report does not have to be written from nothing. It can name a
**series base template** and write only what differs. This article shows
what such a template is, the two base templates of the `tflspec_v1`
series, `t_summary` and `t_hierarchy`, and the series values a study can
change. A last section is for the people who write templates. The data
is the package’s fictional example data (`adsl`, `adae`).

## What a series base template is

A series is a folder of templates with a version in its name. tflspec
comes with one, `tflspec_v1`. Each template is one YAML file under
`inst/series/tflspec_v1/templates/`.

A base template holds two things:

- **the processing definition**: the data rows, the analysis items, and
  the content (the rtfreporter plan) of one kind of table;
- **a full set of defaults**: a value for each argument that does not
  have to come from the report.

A report names the template under `template:` and writes its arguments
there too, next to `name:`:

``` yaml
template:
  name: tflspec_v1/t_summary
  from: ADSL
  population: SAF
  by: [TRT01A]
  continuous: [AGE]
```

The template fills its `"{name}"` spots with these values. Where the
report gives no value, the template’s default applies; an argument
written `~` (YAML null) gives no value too. To have none (the argument
not passed at all), write `!unset`; to pass `NULL` itself, write
`!r NULL`. The result is an ordinary report SPEC.

A report changes the table in two ways:

- **by an argument**: an argument under `template:` gives a value in
  place of the default. A map whose default is a series value
  (`formats`) is the exception: the report’s names go over the series’
  map one by one, a name whose value is `!unset` is removed (for
  `formats`, that statistic then takes the ARD catalog’s format), and
  the names the report does not write keep the series’ values (see
  [Series values](#series-values));
- **by an appended card**: the report’s own `content:` lists plan items
  (cards) that come after the template’s. When the template already has
  a card of the same verb, the two become one. The last one wins, and
  only the arguments the report writes change; the template’s other
  arguments stay. (A few verbs that stack, such as `plan_filter`, add a
  card instead.)

The arguments of a template, with their defaults, are listed by
[`tfl_arg_defs()`](https://ichirio.github.io/tflspec/reference/tfl_arg_defs.md):

``` r

library(tflspec)

defs <- tfl_arg_defs(template = "tflspec_v1/t_summary")
defs[, c("name", "step", "required")]
#>                 name     step required
#> 1               from     data    FALSE
#> 2         population     data     TRUE
#> 3              where     data    FALSE
#> 4                 by analysis     TRUE
#> 5            page_by analysis    FALSE
#> 6       page_heading  content    FALSE
#> 7         continuous analysis    FALSE
#> 8        categorical analysis    FALSE
#> 9              total analysis    FALSE
#> 10       total_label  content    FALSE
#> 11       missing_row analysis    FALSE
#> 12     missing_label analysis    FALSE
#> 13 col_header_n_data analysis    FALSE
#> 14       denominator analysis    FALSE
#> 15      analysis_ids analysis    FALSE
#> 16        statistics analysis    FALSE
#> 17           formats analysis    FALSE
#> 18            labels  content    FALSE
#> 19      value_labels  content    FALSE
#> 20              nest  content    FALSE
#> 21             cells  content    FALSE
#> 22        count_cell  content    FALSE
#> 23        col_header  content    FALSE
#> 24 col_header_values  content    FALSE
#> 25          max_rows  content    FALSE
#> 26        cont_label  content    FALSE
#> 27    min_group_rows  content    FALSE
#> 28        empty_text  content    FALSE
```

## A study to work in

The examples run in one small study. The chunk below writes its
`study.yml`, `spec/data.yml` (the datasets and the analysis sets) and
`spec/options.yml` (the rounding and the company’s tokens). It makes no
copy of a series; the next section copies one.

``` r

study <- file.path(tempdir(), "series-study")
dir.create(file.path(study, "adam"), recursive = TRUE, showWarnings = FALSE)
sets <- c("adsl", "adae")
for (x in sets) {
  saveRDS(get(x), file.path(study, "adam", paste0(x, ".rds")))
}
dir.create(file.path(study, "spec", "outputs"), recursive = TRUE, showWarnings = FALSE)
writeLines(c("spec_version: 3", "study_id: SERIES-1", "keys: {id: USUBJID}"),
           file.path(study, "study.yml"))
writeLines(c("datasets:", sprintf("  - {dataset: %s, level: ADaM, path: adam/%s.rds}", toupper(sets), sets),
             "populations:", "  - id: SAF", "    dataset: ADSL", "    where: !r SAFFL == \"Y\"",
             "  - id: ITT", "    dataset: ADSL", "    where: !r ITTFL == \"Y\""),
           file.path(study, "spec", "data.yml"))
writeLines(c("rounding: sas", "tokens: {COMPANY: Sample Pharma, STATUS: DRAFT}"),
           file.path(study, "spec", "options.yml"))
outputs <- file.path(study, "spec", "outputs")
```

A study reads its own copy of a series and of each template its reports
use, never the series’s folder. A study made in tflplanner has its copy
from the start. For a study made another way, as here,
`tflplanner::tfl_copy_templates()` copies the series, whole, into
`spec/series/tflspec_v1/`, and records which file came from where.
tflspec reads only the layout of the copy. Here a short helper makes the
same layout, so the examples run without tflplanner. It copies the whole
series folder: `series.yml`, every template and the part files
(`options.yml`, `ard_methods.yml`, `ard_statistics.yml`,
`code_templates.yml`, `setup_code.yml`), which
[`tfl_ard_code()`](https://ichirio.github.io/tflspec/reference/tfl_ard_code.md)
reads from the copy (it does not fall back to the package’s own):

``` r

copy_series <- function(study, series) {
  to <- file.path(study, "spec", "series")
  dir.create(to, recursive = TRUE, showWarnings = FALSE)
  file.copy(tfl_series_dir(series), to, recursive = TRUE, overwrite = TRUE)
}

invisible(copy_series(study, "tflspec_v1"))
```

One helper does the same steps for each report. It saves the report in
the study, fills its template in
([`tfl_resolve_output()`](https://ichirio.github.io/tflspec/reference/tfl_resolve_output.md)),
and returns the report, its ARD program
([`tfl_ard_code()`](https://ichirio.github.io/tflspec/reference/tfl_ard_code.md)),
its ARD
([`tfl_build_ard()`](https://ichirio.github.io/tflspec/reference/tfl_build_ard.md))
and its table program
([`tfl_content_code()`](https://ichirio.github.io/tflspec/reference/tfl_content_code.md)).

``` r

run_report <- function(file) {
  file.copy(file, file.path(outputs, basename(file)), overwrite = TRUE)
  st <- tfl_read_study_spec(study)
  out <- tfl_resolve_output(tfl_read_output(file.path(outputs, basename(file))), st)
  list(spec = out, study = st,
       ard_code = tfl_ard_code(st, output_id = out$id, save = FALSE, part = "body"),
       ard = suppressMessages(tfl_build_ard(st, dir = study, output_id = out$id, save = FALSE)),
       table_code = tfl_content_code(out, study = st))
}
```

## `t_summary`

### What it is for

`t_summary` makes a summary table of one row per subject: the
descriptive statistics of continuous variables and the counts of
categorical variables, one column a group. Demographics and baseline
characteristics are the usual uses. It reads the ADSL-like data of one
analysis set.

### Its arguments

- `by` is required: the column variable(s), the groups across.
- `continuous` and `categorical`: the variables, in the order of the
  rows. Give at least one of them. Neither has a default: the template
  holds no set of variables of its own.
- `population` is required: the analysis set, as `data.yml` names it
  (`SAF` for a safety table, an efficacy set for an efficacy one).
- `total`, `missing_row`, `formats`, `cells`, `count_cell`, `labels`,
  `max_rows` … change the look of the table.
- `statistics`: more statistics of the continuous variables for the ARD.
  The ARD has the statistics the `cells` name (`{N}`, `{mean}`, `{p25}`
  …), then these, by their names in the statistics catalog
  ([`tfl_ard_statistics()`](https://ichirio.github.io/tflspec/reference/tfl_ard_statistics.md)).

The page header prints the analysis set’s label through the token
`{OUTPUT_POPULATION}`. A template report has no `common: population`, so
the label comes from the set its `adsl_sub` row keeps (its label in
`spec/data.yml`).

Three params change the content:

- `value_labels`: the label of each value of a variable, code to text
  (`{SEX: {F: Female, M: Male}}`). Empty: the code list’s labels.
- `nest`: a variable’s rows under one level of another,
  `{nested variable: {parent variable: level}}`. Write the level as the
  table shows it.
- `col_header`: the column header lines, each a map of cell texts. Empty
  (the default): the cards of the study’s copy of `style_table.yml`
  apply.

### Example: a demographics table

``` yaml
id: T-DM
kind: table
label: Demographic characteristics
template:
  name: tflspec_v1/t_summary
  from: ADSL
  population: SAF
  by: [TRT01A]
  continuous: [AGE]
  categorical: [SEX, RACE]
  labels: {AGE: "Age (years)", SEX: Sex, RACE: Race}
  value_labels: {SEX: {F: Female, M: Male}}
```

``` r

dm <- run_report(file.path(tempdir(), "T-DM.yml"))
```

The data rows and the analyses of the ARD program:

``` r

cat(dm$ard_code, sep = "\n")
report_id <- "T-DM"

# ---- input data ----
adsl <- readRDS("adam/adsl.rds") |>
  blank_as_na() |>
  order_levels(c("SEX", "RACE"))

# ---- data ----
# adsl_sub: the subjects. population SAF
adsl_sub <- filter(adsl, SAFFL == "Y")

# ---- analyses ----
# BIGN: Subjects per group
.ard_bign <- adsl_sub |>
  mutate(across(where(is.character), ~ na_if(.x, ""))) |>
  ard_or_none(ard_tabulate, variables = TRT01A) |>
  fmt_ard(
    modifyList(
      fmt_default,
      list(
        N = 0L,
        mean = 2L,
        sd = 3L,
        median = 1L,
        min = 0L,
        max = 0L,
        p = label_round(1, scale = 100),
        `AGE:mean` = 1L,
        `AGE:sd` = 2L
      )
    )
  ) |>
  tag_ard(report_id, "BIGN", population = "SAF")

# AGE: Continuous
.ard_age <- adsl_sub |>
  ard_or_none(
    ard_summary,
    by = TRT01A,
    variables = AGE,
    statistic = ~ continuous_summary_fns(
      c("N", "mean", "sd", "median", "min", "max")
    ),
    fmt_fun = everything() ~ modifyList(
      fmt_default,
      list(
        N = 0L,
        mean = 1L,
        sd = 2L,
        median = 1L,
        min = 0L,
        max = 0L,
        p = label_round(1, scale = 100)
      )
    )
  ) |>
  apply_fmt_fun() |>
  tag_ard(report_id, "AGE", population = "SAF")

.ard_sex_data <- mutate(adsl_sub, SEX = missing_level(SEX, "Missing", in_group(TRT01A)))
# SEX: Categorical
.ard_sex <- .ard_sex_data |>
  mutate(
    across(where(is.character), ~ na_if(.x, "")),
    across(
      any_of("SEX") & where(is.factor),
      ~ drop_unused_levels(.x, "Missing")
    )
  ) |>
  ard_or_none(
    ard_tabulate,
    by = TRT01A,
    variables = SEX,
    denominator = adsl_sub,
    statistic = ~ c("n", "N", "p")
  ) |>
  fmt_ard(
    modifyList(
      fmt_default,
      list(
        N = 0L,
        mean = 2L,
        sd = 3L,
        median = 1L,
        min = 0L,
        max = 0L,
        p = label_round(1, scale = 100),
        `AGE:mean` = 1L,
        `AGE:sd` = 2L
      )
    )
  ) |>
  tag_ard(report_id, "SEX", population = "SAF")

.ard_race_data <- mutate(adsl_sub, RACE = missing_level(RACE, "Missing", in_group(TRT01A)))
# RACE: Categorical
.ard_race <- .ard_race_data |>
  mutate(
    across(where(is.character), ~ na_if(.x, "")),
    across(
      any_of("RACE") & where(is.factor),
      ~ drop_unused_levels(.x, "Missing")
    )
  ) |>
  ard_or_none(
    ard_tabulate,
    by = TRT01A,
    variables = RACE,
    denominator = adsl_sub,
    statistic = ~ c("n", "N", "p")
  ) |>
  fmt_ard(
    modifyList(
      fmt_default,
      list(
        N = 0L,
        mean = 2L,
        sd = 3L,
        median = 1L,
        min = 0L,
        max = 0L,
        p = label_round(1, scale = 100),
        `AGE:mean` = 1L,
        `AGE:sd` = 2L
      )
    )
  ) |>
  tag_ard(report_id, "RACE", population = "SAF")

ard <- bind_items(.ard_bign, .ard_age, .ard_sex, .ard_race)
```

The analyses it makes, one a variable, and `BIGN` (the subjects of each
column):

``` r

unique(dm$ard$analysis_id)
#> [1] "BIGN" "AGE"  "SEX"  "RACE"
```

The table program:

``` r

cat(dm$table_code, sep = "\n")
# BIGN: the column headings' N, apart from the table's rows
bign <- bign_values(ard)
ard <- bign_drop(ard)

plan <- ard |>
  normalize_ard() |>
  table_plan(cols = "TRT01A", rows = c(group = "variable")) |>
  # (template t_summary)
  plan_cells(
    categorical = list(n == 0 ~ "0", "{n} ({p:.1f%})"),
    continuous = list(
      n = "{N}",
      "Mean (SD)" = "{mean} ({sd})",
      Median = "{median}",
      "Min, Max" = "{min}, {max}"
    ),
    na = "-"
  ) |>
  # (template t_summary)
  plan_empty(
    text = "No observations meet the reporting criteria.",
    when = records_none(ard),
    position = "replace"
  ) |>
  # (template t_summary)
  plan_labels(
    variable = c(AGE = "Age (years)", SEX = "Sex", RACE = "Race"),
    SEX = c(F = "Female", M = "Male")
  ) |>
  # (template t_summary)
  plan_col_header(
    data.frame(
      line = c("1", "1", "2", "2"),
      cols = c("row_label", ".values", "row_label", ".values"),
      span = c(NA, "each", NA, "each"),
      text = c(NA, "{col}", "Characteristic", "(N={n})")
    ),
    values = bign
  ) |>
  # (study default)
  plan_stub(name = "row_label", heading = "", before = TRUE) |>
  # (study default)
  plan_blanks(
    where = "between_groups",
    first = TRUE,
    last = TRUE,
    counted = TRUE
  ) |>
  # (template t_summary)
  plan_paginate_rows(
    max_rows = 26,
    min_group_rows = 2,
    cont_label = " (Cont.)",
    split = "group_safe"
  ) |>
  # (study default)
  plan_columns(widths = c(row_label = 40, .values = 18)) |>
  # (study default)
  plan_style(align_count_pct = TRUE)
```

The analysis set is `SAF`, so `{OUTPUT_POPULATION}` is its label in
`spec/data.yml`. It prints where the page has the token: the series
style `page_standard` puts it in the header, on its own line.

The report program:

``` r

cat(tfl_report_code(dm$spec, content = "plan", study = dm$study), sep = "\n")
doc <- rtf_document(
  page = list(
    paper_size = "letter",
    orientation = "landscape",
    margin_top_in = 0.75,
    margin_bottom_in = 0.75,
    margin_left_in = 0.75,
    margin_right_in = 0.75
  ),
  style = rtf_style(font = "Courier New", font_size_half_points = 18),
  program_fallback = "T-DM",
  tokens = list(
    COMPANY = "Sample Pharma",
    STATUS = "DRAFT",
    STUDY_ID = "SERIES-1",
    OUTPUT_LABEL = "T-DM",
    OUTPUT_TITLE = "Demographic characteristics",
    OUTPUT_POPULATION = "SAF"
  ),
  file = "output/tfl/T-DM.rtf"
) |>
  rtf_section(
    header = rtf_header(
      list(
        c(l = "{COMPANY}", r = "{STATUS}"),
        c(l = "PROTOCOL: {STUDY_ID}", r = "Page {PAGE} of {TOTAL_PAGES}"),
        c(c = ""),
        c(c = "{OUTPUT_LABEL}"),
        c(c = "{OUTPUT_TITLE}"),
        c(c = "({OUTPUT_POPULATION})")
      )
    ),
    footer = rtf_footer(
      list(
        c(l = "{PROGRAM_FULL}       Generated on: {DATETIME}"),
        c(c = "{BOOK_PAGE}")
      )
    )
  ) |>
  rtf_tables(plan, auto_section = TRUE)
```

### Example: an appended card

The template pages the table at `max_rows` rows, and says how a page
splits (`split: group_safe`). Here the report appends a
`plan_paginate_rows` card that writes only `max_rows`:

``` yaml
id: T-DM2
kind: table
label: Demographic characteristics, shorter pages
template:
  name: tflspec_v1/t_summary
  from: ADSL
  population: SAF
  by: [TRT01A]
  continuous: [AGE]
  categorical: [SEX, RACE]
content:
  - plan_paginate_rows: {max_rows: 20}
```

The two cards become one. The report’s `max_rows` wins; the template’s
`split` stays:

``` r

dm2 <- run_report(file.path(tempdir(), "T-DM2.yml"))
cat(tail(dm2$table_code, 1), sep = "\n")
  plan_style(align_count_pct = TRUE)
```

For a single value such as `max_rows`, the argument is the simpler way.
A card is for what the template has no argument for.

## `t_hierarchy`

### What it is for

`t_hierarchy` counts the records of a dataset in a hierarchy, outer
level first: a system organ class, then a preferred term; a medication
class, then a name. Each row has the number and percentage of subjects
of each group. It is not tied to one dataset.

### Its arguments

- `from` (default `ADAE`): the dataset of the records.
- `hierarchy` (default `[AEBODSYS, AEDECOD]`): the levels of the rows,
  outer first.
- `by` is required: the column variable(s).
- `where`: a condition on the records to count, as R (`AESER == "Y"`).
  Empty (the default): every record of the analysis set’s subjects.
- `subject_where`: a condition on the subjects, besides the analysis
  set, as R (`AGE >= 65`). Empty: every subject of the set.
- `any_row` (default `true`): a first row of the subjects with at least
  one record. `any_row_label` is its text.
- `sort_column`: the group whose count orders the rows, the most
  frequent first. Empty (the default): the total of all columns. For a
  finer order, append a `plan_sort` card.
- `min_pct`: keep only the rows with at least this percentage (`0` keeps
  every row). `min_pct_in` says where it must be reached: `any` group,
  `all` groups, or the `total` column (this needs `total: true`).
- `empty_text`: the sentence printed when no record is left. Empty: no
  sentence.

The records to count are chosen by the argument `where`.

The analyses are one a depth: `ANY` (the any row), `L1` (the outer
level), `L2` (the next level), and so on. `analysis_ids` renames them,
keyed by depth (`{ANY: AEANY, L2: AEPT}`).

### Example: TEAEs by SOC and PT

``` yaml
id: T-AE
kind: table
label: Treatment-emergent adverse events by SOC and PT
data:
  - id: rec_sub
    where: !r TRTEMFL == "Y"
template:
  name: tflspec_v1/t_hierarchy
  from: ADAE
  by: [TRT01A]
  hierarchy: [AEBODSYS, AEDECOD]
```

``` r

ae <- run_report(file.path(tempdir(), "T-AE.yml"))
```

The data rows: the report’s `where:` is on `rec_sub`, added to the
template’s conditions (both hold).

``` r

cat(ae$ard_code, sep = "\n")
report_id <- "T-AE"

# ---- input data ----
adsl <- readRDS("adam/adsl.rds") |>
  blank_as_na() |>
  order_levels(c("AEBODSYS", "AEDECOD"))
adae <- readRDS("adam/adae.rds") |>
  blank_as_na() |>
  order_levels(c("AEBODSYS", "AEDECOD"), from = adsl)

# ---- data ----
# adsl_sub: the subjects. population SAF
adsl_sub <- filter(adsl, SAFFL == "Y")
# rec_sub: the records. ADAE of the subjects of adsl_sub, TRT01A, TRT01A from
# ADSL
rec_sub <- adae |>
  select(-any_of("TRT01A")) |>
  inner_join(
    select(adsl_sub, USUBJID, TRT01A),
    by = "USUBJID",
    relationship = "many-to-one"
  ) |>
  filter(TRTEMFL == "Y")

# ---- analyses ----
# BIGN: Subjects per group
.ard_bign <- adsl_sub |>
  mutate(across(where(is.character), ~ na_if(.x, ""))) |>
  ard_or_none(ard_tabulate, variables = TRT01A) |>
  fmt_ard(
    modifyList(
      fmt_default,
      list(
        N = 0L,
        mean = 2L,
        sd = 3L,
        median = 1L,
        min = 0L,
        max = 0L,
        p = label_round(1, scale = 100),
        `AGE:mean` = 1L,
        `AGE:sd` = 2L
      )
    )
  ) |>
  tag_ard(report_id, "BIGN", population = "SAF")

# HIER: Subjects by level of the hierarchy
.ard_hier <- rec_sub |>
  ard_hierarchical_or_none(
    by = TRT01A,
    variables = c(AEBODSYS, AEDECOD),
    denominator = adsl_sub,
    id = USUBJID,
    over_variables = TRUE
  ) |>
  keep_min_pct(0, "any") |>
  fmt_ard(
    modifyList(
      fmt_default,
      list(
        N = 0L,
        mean = 2L,
        sd = 3L,
        median = 1L,
        min = 0L,
        max = 0L,
        p = label_round(1, scale = 100),
        `AGE:mean` = 1L,
        `AGE:sd` = 2L
      )
    )
  ) |>
  tag_ard(report_id, "HIER", population = "SAF")
# HIER: each depth an analysis (ANY, L1, L2); the by counts are BIGN's
.ard_hier <- .ard_hier |>
  filter(!variable %in% "TRT01A") |>
  mutate(analysis_id = case_when(
    variable == "..ard_hierarchical_overall.." ~ "ANY",
    variable == "AEBODSYS" ~ "L1",
    variable == "AEDECOD" ~ "L2",
    .default = analysis_id))

ard <- bind_items(.ard_bign, .ard_hier)
```

``` r

unique(ae$ard$analysis_id)
#> [1] "BIGN" "ANY"  "L1"   "L2"
```

The table program. Its `plan_sort` comes from `sort_column` (empty: the
total of all columns):

``` r

cat(ae$table_code, sep = "\n")
# BIGN: the column headings' N, apart from the table's rows
bign <- bign_values(ard)
ard <- bign_drop(ard)

plan <- ard |>
  normalize_ard(
    hierarchy = c("AEBODSYS", "AEDECOD"),
    overall = "Subjects with at least one event"
  ) |>
  table_plan(
    cols = "TRT01A",
    rows = c(group1 = "AEBODSYS"),
    label = c(label = "AEDECOD")
  ) |>
  # (template t_hierarchy)
  plan_cells(categorical = list(n == 0 ~ "0", "{n} ({p:.1f%})"), na = "-") |>
  # (template t_hierarchy)
  plan_empty(
    text = "No observations meet the reporting criteria.",
    position = "replace"
  ) |>
  # (template t_hierarchy)
  plan_sort(c(".overall", "-n@group1", "group1", ".depth", "-n", "label")) |>
  # (template t_hierarchy)
  plan_col_header(
    data.frame(
      line = c("1", "1", "2", "2"),
      cols = c("row_label", ".values", "row_label", ".values"),
      span = c(NA, "each", NA, NA),
      text = c(NA, "{col}\n(N={n})\nn (%)", "", NA)
    ),
    values = bign
  ) |>
  # (study default)
  plan_stub(name = "row_label", heading = "", before = TRUE) |>
  # (study default)
  plan_blanks(
    where = "between_groups",
    first = TRUE,
    last = TRUE,
    counted = TRUE
  ) |>
  # (template t_hierarchy)
  plan_paginate_rows(
    max_rows = 24,
    min_group_rows = 2,
    cont_label = " (Cont.)",
    split = "group_force"
  ) |>
  # (template t_hierarchy)
  plan_columns(widths = c(row_label = 40, .values = 18)) |>
  # (study default)
  plan_style(align_count_pct = TRUE)
```

## `t_event`

### What it is for

`t_event` counts, for each condition, the subjects who meet it, one row
a condition, with the number and percentage of each group. An overview
of adverse events is one use; a table of the analysis sets is another.
The denominator is the group’s subjects (BIGN). A row no subject meets
is kept, with 0.

### Its arguments

- `events` is required: the rows, in order. Each row has an `id` (its
  analysis id), a `label` (the text it prints), a `where` (the
  condition, R) and a `data`: `rec_sub` (the records of `from`, the
  default) or `adsl_sub` (the subjects themselves).
- `by` is required: the column variable(s).
- `from`: the dataset of the records. It is needed only when a row is on
  `rec_sub`.
- `where`: a condition on the records every `rec_sub` row reads
  (`TRTEMFL == "Y"`). Empty: every record of the analysis set’s
  subjects.
- `population` (default the safety set). `!unset` keeps every subject.
- `total` (default the series’ `total`): a Total column, all the groups
  together; `total_label` is its heading.

The rows have no default. The labels are put on in the table, not in the
ARD: the ARD’s `variable` is the row’s `id`.

### Example: an overview of TEAEs

``` yaml
id: T-AEOV
kind: table
label: Overview of treatment-emergent adverse events
template:
  name: tflspec_v1/t_event
  from: ADAE
  where: !r TRTEMFL == "Y"
  by: [TRT01A]
  events:
    - {id: ANY, label: Any TEAE}
    - {id: REL, label: Any treatment-related TEAE, where: !r AEREL == "RELATED"}
    - {id: SER, label: Any serious TEAE, where: !r AESER == "Y"}
    - {id: DTH, label: Any TEAE leading to death, where: !r AESDTH == "Y"}
```

``` r

ov <- run_report(file.path(tempdir(), "T-AEOV.yml"))
unique(ov$ard$analysis_id)
#> [1] "BIGN"       "ANY"        "REL"        "SER"        "DTH"       
#> [6] "ANY_RECORD"
```

The ARD program runs one condition a row:

``` r

cat(ov$ard_code, sep = "\n")
report_id <- "T-AEOV"

# ---- input data ----
adsl <- readRDS("adam/adsl.rds") |>
  blank_as_na() |>
  order_levels()
adae <- readRDS("adam/adae.rds") |>
  blank_as_na() |>
  order_levels(from = adsl)

# ---- data ----
# adsl_sub: the subjects. population SAF
adsl_sub <- filter(adsl, SAFFL == "Y")
# rec_sub: the records. ADAE of the subjects of adsl_sub, TRT01A, TRT01A from
# ADSL
rec_sub <- adae |>
  select(-any_of("TRT01A")) |>
  inner_join(
    select(adsl_sub, USUBJID, TRT01A),
    by = "USUBJID",
    relationship = "many-to-one"
  ) |>
  filter(TRTEMFL == "Y")

# ---- analyses ----
# BIGN: Subjects per group
.ard_bign <- adsl_sub |>
  mutate(across(where(is.character), ~ na_if(.x, ""))) |>
  ard_or_none(ard_tabulate, variables = TRT01A) |>
  fmt_ard(
    modifyList(
      fmt_default,
      list(
        N = 0L,
        mean = 2L,
        sd = 3L,
        median = 1L,
        min = 0L,
        max = 0L,
        p = label_round(1, scale = 100),
        `AGE:mean` = 1L,
        `AGE:sd` = 2L
      )
    )
  ) |>
  tag_ard(report_id, "BIGN", population = "SAF")

# EVT: in each condition row (where, events_from, analysis_id)
.ard_evt_conditions <- tribble(
  ~where, ~events_from, ~analysis_id,
  quote(TRUE), "", "ANY",
  quote(AEREL == "RELATED"), "", "REL",
  quote(AESER == "Y"), "", "SER",
  quote(AESDTH == "Y"), "", "DTH"
)
.ard_evt_one <- function(where, events_from, analysis_id) {
  data <- rec_sub |>
    filter(!!where)
  # EVT: Subjects meeting each condition
  ard <- adsl_sub |>
    mutate(EVT = USUBJID %in% data$USUBJID) |>
    ard_or_none(
      ard_tabulate_value,
      by = TRT01A,
      variables = EVT,
      value = list(EVT = TRUE),
      denominator = adsl_sub
    ) |>
    mutate(variable = .env$analysis_id) |>
    fmt_ard(
      modifyList(
        fmt_default,
        list(
          N = 0L,
          mean = 2L,
          sd = 3L,
          median = 1L,
          min = 0L,
          max = 0L,
          p = label_round(1, scale = 100),
          `AGE:mean` = 1L,
          `AGE:sd` = 2L
        )
      )
    ) |>
    tag_ard(report_id, "EVT", population = "SAF")
  ard <- mutate(ard, analysis_id = if (nzchar(.env$analysis_id)) .env$analysis_id else "EVT")
  ard
}
.ard_evt <- purrr::pmap(.ard_evt_conditions, .ard_evt_one) |>
  bind_rows()

# ANY_RECORD: Subjects with a record
.ard_any_record <- adsl_sub |>
  mutate(ANY_RECORD = USUBJID %in% rec_sub$USUBJID) |>
  ard_or_none(
    ard_tabulate_value,
    by = TRT01A,
    variables = ANY_RECORD,
    value = list(ANY_RECORD = TRUE),
    statistic = ~ c("n", "N", "p"),
    fmt_fun = everything() ~ fmt_default
  ) |>
  apply_fmt_fun() |>
  tag_ard(report_id, "ANY_RECORD", population = "SAF")

ard <- bind_items(.ard_bign, .ard_evt, .ard_any_record)
```

### Example: the analysis sets

The rows are on the subjects (`data: adsl_sub`), so no `from` is needed,
and `population: !unset` keeps every subject.

``` yaml
id: T-SETS
kind: table
label: Analysis sets
template:
  name: tflspec_v1/t_event
  population: !unset
  by: [TRT01A]
  events:
    - {id: SAF, label: Safety analysis set, where: !r SAFFL == "Y", data: adsl_sub}
    - {id: ITT, label: Intent-to-treat analysis set, where: !r ITTFL == "Y", data: adsl_sub}
```

``` r

aset <- run_report(file.path(tempdir(), "T-SETS.yml"))
unique(aset$ard$analysis_id)
#> [1] "BIGN" "SAF"  "ITT"
```

## `t_listing_summary`

### What it is for

`t_listing_summary` lists one value a subject and column, the values of
one variable across (the time points, the PK parameters, the visits),
and under the same columns their summary statistics (n, Mean (SD),
Median, Min, Max): one table, a page a group (and analyte). The listing
is a table of values, not a free listing of columns; a listing of other
columns with a summary is two reports, a `l_records` and a summary,
printed one after the other.

### Its arguments

- `population`, `from`, `by` and `across` are required: the analysis
  set, the dataset of the records, the groups (a page each; the summary
  is by them too) and the variable whose values are the columns, in the
  order of the study’s code list. With no code list the columns are in
  the order they first come in the data: a subject whose first visit is
  missing can put that visit late, so give a code list when the order
  matters. A value with no record has no column.
- `where`, `subject_where`: the records kept (the analyte, the visits,
  `ANL01FL`) and the subjects kept besides the analysis set.
- `param_var`: a variable of the records that divides the pages and the
  analyses too, such as the analyte. Empty (the default): one analysis,
  `SUMM`; else one a value (`DRUGX`), renamed by `analysis_ids`.
- `value` (default `AVAL`): the value in a cell and the one summarised.
- `subject`, `subject_vars`: a subject’s row label
  (`"{USUBJID}/{AGE}/{SEX}"` with `subject_vars: [AGE, SEX]`).
- `value_cell`, `na`: the listing’s cell and the text for no value.
- `cells`, `summary_label`: the summary’s rows, as in `t_summary`.
- `statistics` (no default): more statistics for the ARD. The ARD has
  the statistics the `cells` name, then these, each once.
- `col_header` (the column header, written as cells; absent: the one the
  arguments make), `page_heading`, `split_at`, `max_rows`: the look.

### Digits

The summary’s digits are the ARD’s: `formats` (the series’ by default),
the same in every column. A parameter whose digits differ has its own
map in `formats` (a nested key), keyed by its PARAMCD, when PARAMCD is
`across` or `param_var`. A flat key (`"AGE:mean"`) stays a variable’s
own. A format may be decimals (`2`) or significant digits (`4s`).
[`tfl_formats()`](https://ichirio.github.io/tflspec/reference/tfl_formats.md)
shows how the ARD takes the map:

``` r

tfl_formats(list(N = 0, mean = 2, sd = 3, AUCLST = list(mean = "4s", sd = 1)))
#> [1] "N=0 | mean=2 | sd=3 | PARAMCD:AUCLST:mean=4s | PARAMCD:AUCLST:sd=1"
```

### Example: PK parameters by subject

``` yaml
id: T-PK
kind: table
label: PK parameters by subject
template:
  name: tflspec_v1/t_listing_summary
  population: PK
  where: !r ANL01FL == "Y"
  from: ADPP
  by: [TRT01A]
  param_var: PARCAT1
  across: PARAMCD
  col_header:
    - {line: 1, cols: row_label}
    - {line: 1, cols: .values, text: PK Parameter}
    - {line: 2, cols: row_label, text: Subject ID}
    - {line: 2, cols: .values, span: each, text: "{col}"}
  formats: {N: 0, mean: 2, sd: 3, median: 2, min: 2, max: 2,
            AUCLST: {mean: 4s, sd: 4s}}
```

## A report in full, or minimal

[`tfl_output()`](https://ichirio.github.io/tflspec/reference/tfl_r.md)
writes what you give it, and the source datasets (`from`, and
`subject_from` where a template reads records and subjects). Two other
forms come from
[`tfl_report_params()`](https://ichirio.github.io/tflspec/reference/tfl_report_params.md).
Both make the same table.

- **Full** writes every argument with its value, so that you can read
  and edit them all in one place. The values are the report’s from then
  on: a later change of the template’s default does not reach them.
  Arguments that cannot go together are not both written.
- **Minimal** writes the required arguments, the source datasets and
  what differs from the template’s defaults. A required argument with no
  value is `~`, for you to fill in.

``` r

o <- tfl_output("T-1", "table", template = list(
  name = "tflspec_v1/t_summary", population = "SAF", by = "TRT01A", continuous = "AGE"))
full <- tfl_report_params(o)
names(full$template$args)
#>  [1] "from"              "population"        "where"            
#>  [4] "by"                "page_by"           "page_heading"     
#>  [7] "continuous"        "categorical"       "total"            
#> [10] "total_label"       "missing_row"       "missing_label"    
#> [13] "col_header_n_data" "denominator"       "analysis_ids"     
#> [16] "statistics"        "formats"           "labels"           
#> [19] "value_labels"      "nest"              "cells"            
#> [22] "count_cell"        "col_header"        "col_header_values"
#> [25] "max_rows"          "cont_label"        "min_group_rows"   
#> [28] "empty_text"
names(tfl_report_params(full, params = "minimal")$template$args)
#> [1] "from"       "population" "by"         "continuous"
```

Reading and writing a report never change its form.

## Series values

Some defaults are not written in the template. They are written
`!series K`, and read from the series’s common file, `series.yml`, under
`values:`:

    spec_version: 3
    # tflspec_v1/series.yml: the series's one common file.  A template reads a
    # value here only where it writes `!series <key>`.  A study reads its own
    # copy (spec/series/tflspec_v1/series.yml, tflplanner::tfl_copy_templates()) and changes
    # a value there.  descriptions: says what each value means (one line of
    # English a key, for a screen that shows them).
    name: tflspec_v1
    # package: the R package the series' own functions (R/, beside this file)
    # would make; a company renames it in its copy (tflspec#1096)
    package: tflspecv1
    label: tflspec templates
    released: 2026-11-17
    needs: tflspec (>= 0.x)
    fixes: []
    values:
      population_safety: SAF
      population_efficacy: FAS
      population_pk: PK
      formats: {N: 0, mean: 2, sd: 3, median: 1, min: 0, max: 0, p: "xx.x%", "AGE:mean": 1, "AGE:sd": 2}
      formats_pk: {N: 0, mean: 4s, sd: 5s, se: 5s, cv: 1, median: 4s, min: 3s, max: 3s}
      total: false
      total_label: Total
      missing_label: Missing
      any_row_label: "Subjects with at least one event"
      empty_text: "No observations meet the reporting criteria."
      count_cell: "{n} ({p:.1f%})"
      max_rows_sample_dm_fn: 26
      max_rows_t_summary: 26
      max_rows_t_hierarchy: 24
      max_rows_t_event: 24
      max_rows_l_records: 36
      max_rows_t_listing_summary: 36
      max_rows_t_pk_conc: 36
      max_rows_t_by_visit: 28
      cont_label: " (Cont.)"
      min_group_rows: 2
      figure_max_rows: 16
      conf_level: 0.95
      conf_type: log-log
      time: AVAL
      censor: CNSR
      time_unit: months
      risktable_labels: {n.risk: Number of Patients at Risk}
      summary_labels: {n: N, events: Events, median: Median, hr: HR, pvalue: p-value}
    descriptions:
      population_safety: "The analysis set of the safety reports."
      population_efficacy: "The analysis set of the efficacy reports."
      population_pk: "The analysis set of the PK reports."
      formats: "The decimals (a number) or the format of each statistic; AGE:mean is that variable's own. p: \"xx.x%\": % means ×100; no % sign is printed (e.g. 34.5)."
      formats_pk: "The decimals (a number) or the significant digits (4s) of each statistic of a PK concentration table."
      total: "Whether the tables have a Total column (all the groups together)."
      total_label: "The heading of the Total column."
      missing_label: "The row label of a categorical variable's missing values."
      any_row_label: "The label of the first row: the subjects with at least one event."
      empty_text: "The text of a Table or Listing that has no records."
      count_cell: "The cell of a count and its percent; % means ×100; no % sign is printed (e.g. 12 (34.5))."
      max_rows_sample_dm_fn: "The most rows a page of sample_dm_fn holds (page_standard, a 2-row column header, about 4 footnote lines)."
      max_rows_t_summary: "The most rows a page of t_summary holds (page_standard, a 2-row column header, about 4 footnote lines)."
      max_rows_t_hierarchy: "The most rows a page of t_hierarchy holds (page_standard, a 3-line column header, about 4 footnote lines)."
      max_rows_t_event: "The most rows a page of t_event holds (page_standard, a 3-line column header, about 4 footnote lines)."
      max_rows_l_records: "The most rows a page of l_records holds (page_small; a wrapped cell's lines count as rows; about 4 footnote lines)."
      max_rows_t_listing_summary: "The most rows a page of t_listing_summary holds (page_small; a wrapped cell's lines count as rows; about 4 footnote lines)."
      max_rows_t_pk_conc: "The most rows a page of t_pk_conc holds (page_small; a wrapped cell's lines count as rows; about 4 footnote lines)."
      max_rows_t_by_visit: "The most rows a page of t_by_visit holds (page_standard, a 3-line column header, about 4 footnote lines)."
      cont_label: "The text added to a group's heading on the page it goes on to after a page break."
      min_group_rows: "The least number of rows of a group kept on a page with its heading; 0 for no such rule."
      figure_max_rows: "The most rows a page of a figure holds; more rows go on to the next pages, on the same axes."
      conf_level: "The level of the confidence intervals (0.95: 95%)."
      conf_type: "The transformation of the confidence interval of a KM curve (survfit2(conf.type = )): log-log, SAS PROC LIFETEST's default (survfit's own is log)."
      time: "The column of the time to event."
      censor: "The censoring column (0 is the event, any other value a censoring)."
      time_unit: "The unit the analysis and the axis use; AVAL is converted from its unit, AVALU, to it."
      risktable_labels: "The heading of each row of the number at risk table of a KM figure, by its statistic."
      summary_labels: "The heading of each statistic of the summary table inside a KM figure's panel, by its name. The default headings of median_ci and hr_ci are made from conf_level (e.g. Median (90% CI)); a heading given wins."
    # codelists: the series' code lists, by variable name, in spec/defaults.yml's
    # form (each row a code and its print label).  A study reads them under its
    # own: a name its defaults.yml has is the study's list, whole; the others
    # come from here.  The print labels of a column's codes are its list's labels.
    codelists:
      SEX:
        - {value: F, label: Female}
        - {value: M, label: Male}
      AGEGR1:
        - {value: '<65', label: <65 years}
        - {value: '>=65', label: '>=65 years'}
      RACE:
        - {value: WHITE, label: White}
        - {value: BLACK OR AFRICAN AMERICAN, label: Black or African American}
        - {value: ASIAN, label: Asian}
        - {value: AMERICAN INDIAN OR ALASKA NATIVE, label: American Indian or Alaska Native}
        - {value: NATIVE HAWAIIAN OR OTHER PACIFIC ISLANDER, label: Native Hawaiian or Other Pacific Islander}
        - {value: OTHER, label: Other}
      ETHNIC:
        - {value: HISPANIC OR LATINO, label: Hispanic or Latino}
        - {value: NOT HISPANIC OR LATINO, label: Not Hispanic or Latino}
        - {value: NOT REPORTED, label: Not Reported}
        - {value: UNKNOWN, label: Unknown}

A template may read the study before the series
(`!study {key: ..., fallback: !series ...}`). A series’s `values:` hold
no `!study`: the series is the study’s fallback.

A template’s page and look are definitions of the series it extends,
side by side: a page style and its kind’s look. The table templates
write

``` yaml
extends: [page_standard, style_table]
```

the figures `extends: [page_standard, style_figure]`, and the listing
template `extends: page_small`. The page styles hold the page only,
every value written: `page_standard`, `page_small` (0.5” left and right
margins, 7 pt text), both on Letter paper (a report on A4 sets
`paper_size` in its `page:`). Their footer’s last line names the program
that ran by its absolute path (`{PROGRAM_FULL}`), then the date and
time; a long path takes a second footer line, and on a portrait page
with a raised `max_rows` the rows may need to be fewer. The looks hold
no page: `style_table` the cards every table starts from, `style_figure`
the figure style. Two parents may not set the same step. A study’s own
style is a definition in its copy of the series, `templates/<name>.yml`.

A study changes them in its own copy of `series.yml`
(`spec/series/tflspec_v1/series.yml`), under `values:`. It may edit the
file, or let tflplanner’s `tfl_series_values_set()` write the values
(the rest of the file stays as it is). Here the one line is changed by
hand:

``` r

f <- file.path(study, "spec", "series", "tflspec_v1", "series.yml")
lines <- readLines(f, encoding = "UTF-8")
at <- grep("^  any_row_label:", lines)[[1L]]
lines[at] <- "  any_row_label: \"Subjects with at least one TEAE\""
writeLines(lines, f)
yaml::read_yaml(f)$values$any_row_label
#> [1] "Subjects with at least one TEAE"
```

The AE report now prints the study’s text in its first row, with no
change to the report:

``` r

ae2 <- run_report(file.path(tempdir(), "T-AE.yml"))
na <- Filter(function(i) i$fn == "normalize_ard", ae2$spec$content)
na[[1]]$args$overall
#> [1] "Subjects with at least one TEAE"
```

A report that writes a map argument whose default is `!series K` changes
only the names it writes. With the series’s `formats` above,

``` yaml
template:
  name: tflspec_v1/t_summary
  formats: {mean: 3, "AGE:sd": !unset}
```

gives `mean` 3 decimals, drops `AGE:sd`, and keeps `N`, `sd`, `median`
and the others as the series has them. A map inside the map (one
variable’s statistics) is put over in the same way. Other arguments, a
list such as `hierarchy` among them, are replaced whole.

## For template authors: `derive:`

A template may need a value that is worked out from its arguments: the
last level of a hierarchy, or a card’s arguments only when a flag is on.
The template’s `derive:` map gives such values names of their own. Each
name is one operation. The names are worked out in the order written,
once the arguments are known, and the template’s sections use them as
`"{name}"`.

The operations:

| Operation | Gives |
|----|----|
| `value: x` | `x` as it is filled in |
| `if: x, then: a, else: b` | `a` when `x` is something (not empty, `false` or `""`), else `b` (default nothing) |
| `if: x, then: a, else: b, is: v` | with `is:`, `a` when `x` is the value `v`, else `b` |
| `last: x` | the last element of the list `x` |
| `but_last: x` | all but the last (nothing for fewer than two) |
| `wrap: x, width: n` | the text `x` with line breaks, no line longer than `n` characters |
| `pick: x, from: m, else: d` | for each name in the list `x`, its text in the map `m`, else in `d`, else the name itself |
| `first: x` | the first element of the list `x` |
| `rest: x` | all but the first (nothing for fewer than two) |
| `join: x, sep: s` | the elements as one text, `s` between them (default `", "`) |
| `keys: x, prefix: p` | a map `p1: x1, p2: x2, ...` |
| `each: x, to: t` | a list: `t` filled in once an element of `x` (a row’s columns are names inside `t`; any other element is `"{item}"`; `"{index}"` is its place, from 1 or from `from:`) |
| `given: [name, ...]` | true when the report itself set any of these arguments (a default, series or study value does not count, nor one written out at the template’s default) |
| `pairs: x, key: k, value: v` | a map from the table `x`: each row’s column `k` the name, its column `v` the value |
| `tokens: x` | the names of the [name](https://github.com/christopherkenny/name) spots in the texts of `x` (the statistics a table’s cells show), once each |
| `unique: x` | the elements of the list `x` once each, in order |

Each gives nothing for an empty `x`. A value that is nothing drops its
key. A content item left with no arguments is dropped, so a step goes
away when its arguments derive to nothing.

A derived name is not an argument. A report cannot give it, it is not in
[`tfl_arg_defs()`](https://ichirio.github.io/tflspec/reference/tfl_arg_defs.md),
and it cannot take a param’s name.

Here is the `derive:` of `t_hierarchy`:

    derive:
      # the percentages' denominator: the row denominator names, else the one
      # the header's N counts (canon 11-28, CANON-6: two params, the same row
      # by default)
      denominator_row: {if: "{denominator}", then: "{denominator}", else: "{col_header_n_data}"}
      # the outer levels, the row keys group1, group2, ... (nothing for one level)
      hierarchy_outer: {but_last: "{hierarchy}"}
      # page_by: the page variable one more group of every analysis (the item's
      # by stays the groups, its Total column kept per page), the first row key,
      # a page of its own, in the code list's order, each page its own N (the
      # study helper bign_values(page = ))
      hierarchy_page_rows: {keys: ["{page_by}", "{hierarchy_outer}"], prefix: group}
      hierarchy_rows_plain: {keys: "{hierarchy_outer}", prefix: group}
      hierarchy_rows: {if: "{page_by}", then: "{hierarchy_page_rows}", else: "{hierarchy_rows_plain}"}
      hierarchy_ards: {if: "{page_by}", then: [{by: ["{by}", "{page_by}"]}]}
      hierarchy_page_then: {if: "{page_by}", then: !r 'page_subjects("{page_by}", "{missing_label}")'}
      hierarchy_page_label: {label: "{page_by}"}
      hierarchy_page_title: {if: "{page_heading}", then: "{page_heading}", else: "{hierarchy_page_label}: {{value}}"}
      hierarchy_hide: {if: "{page_by}", then: {cols: [group1]}}
      hierarchy_page_levels: {if: "{page_by}", then: {group1: !r 'page_levels(ard, "{page_by}")'}}
      hierarchy_paginate:
        if: "{page_by}"
        then: {max_rows: "{max_rows}", min_group_rows: "{min_group_rows}", cont_label: "{cont_label}", split: group_force, page_by: group1, heading: "{hierarchy_page_title}", heading_at: title}
        else: {max_rows: "{max_rows}", min_group_rows: "{min_group_rows}", cont_label: "{cont_label}", split: group_force}
      # (the number of the outermost level's group: a page variable is group1)
      hierarchy_g1_no: {if: "{page_by}", then: "2", else: "1"}
      hierarchy_page_sort: {if: "{page_by}", then: ["levels(group1)"]}
      hierarchy_args_page: {if: "{page_by}", then: ", page = \"{page_by}\"", else: ""}
      # the innermost level, the label column
      hierarchy_label: {last: "{hierarchy}"}
      # plan_empty's arguments, or nothing (no card): the sentence alone, no
      # column header, the overall row's 0 not beside it (spec 3-1-13, 3-10-8)
      hierarchy_empty: {if: "{empty_text}", then: {text: "{empty_text}", position: replace}}
      # the risk difference (ref_group, canon 12-11): the RD analysis's rows,
      # cards::diff_ard_hierarchical()'s (no group), a comparison column after
      # the groups' (plan_compare(), its name risk_diff) and its heading.
      # Nothing when ref_group is not written: the table as without it.
      hierarchy_rd_on: {if: "{ref_group}", then: true}
      # the groups compared: compare, else (not written) the report's code list of
      # the by variable without the control group; no code list: none (the
      # program's helper takes the other group of two, or stops naming the groups)
      # (the heading says the level of the limits: conf_level as a percent)
      hierarchy_rd_pct: {percent: "{conf_level}"}
      hierarchy_rd_by1: {first: "{by}"}
      hierarchy_rd_others: {codelist: "{hierarchy_rd_by1}", without: "{ref_group}"}
      hierarchy_rd_groups: {if: "{compare}", then: "{compare}", else: "{hierarchy_rd_others}"}
      hierarchy_rd_compare: {join: "{hierarchy_rd_groups}", sep: "\", \""}
      hierarchy_rd_butlast: {but_last: "{hierarchy_rd_groups}"}
      hierarchy_rd_butlast_on: {if: "{hierarchy_rd_on}", then: "{hierarchy_rd_butlast}"}
      hierarchy_rd_compare_one: {if: "{compare}", then: ", compare = \"{hierarchy_rd_compare}\"", else: ""}
      hierarchy_rd_compare_many: {value: ", compare = c(\"{hierarchy_rd_compare}\")"}
      # (compare not written and not several groups from the code list: the helper
      # takes the other group of two and stops naming the groups when there are more)
      hierarchy_rd_one_other_arg: {if: "{compare}", then: "", else: ", one_other = TRUE"}
      hierarchy_rd_one_other: {if: "{hierarchy_rd_butlast_on}", then: "", else: "{hierarchy_rd_one_other_arg}"}
      hierarchy_rd_compare_arg: {if: "{hierarchy_rd_butlast_on}", then: "{hierarchy_rd_compare_many}", else: "{hierarchy_rd_compare_one}"}
      # several groups compared (compare of two or more): a column each, named by
      # its pair ("Drug A vs Placebo", the ARD's COMPARISON), its heading the
      # pair's names over the same two lines, its width 24.  One comparison (or
      # compare not written): the one column risk_diff, as ever.
      hierarchy_rd_multi: {if: "{hierarchy_rd_butlast_on}", then: true}
      hierarchy_rd_single: {if: "{hierarchy_rd_multi}", then: false, else: "{hierarchy_rd_on}"}
      # the heading's first line names the pair, "Drug X vs Placebo" (a code list's labels), also with one comparison
      hierarchy_rd_group_rows: {codelabel: "{hierarchy_rd_groups}", of: "{hierarchy_rd_by1}", rows: true}
      hierarchy_rd_ref_label: {codelabel: "{ref_group}", of: "{hierarchy_rd_by1}"}
      hierarchy_rd_pair_head: {each: "{hierarchy_rd_group_rows}", to: {line: "1", cols: "{item} vs {ref_group}", text: "{item_label} vs {hierarchy_rd_ref_label}\nRisk difference (%)\n({hierarchy_rd_pct}% CI)"}}
      hierarchy_rd_head_one_pair: {each: "{hierarchy_rd_group_rows}", to: {line: "1", cols: risk_diff, text: "{item_label} vs {hierarchy_rd_ref_label}\nRisk difference (%)\n({hierarchy_rd_pct}% CI)"}}
      hierarchy_rd_head_one_plain: {value: {line: "1", cols: risk_diff, text: "Risk difference (%)\n({hierarchy_rd_pct}% CI)"}}
      hierarchy_rd_head_one: {if: "{hierarchy_rd_groups}", then: "{hierarchy_rd_head_one_pair}", else: "{hierarchy_rd_head_one_plain}"}
      hierarchy_rd_head_pairs: {if: "{hierarchy_rd_multi}", then: "{hierarchy_rd_pair_head}"}
      hierarchy_rd_head: {if: "{hierarchy_rd_single}", then: "{hierarchy_rd_head_one}"}
      # (three differences or more: narrower row-title and group columns, so that "17.4 (-10.8, 21.1)" stays on one line)
      hierarchy_rd_g2: {rest: "{hierarchy_rd_groups}"}
      hierarchy_rd_g3: {rest: "{hierarchy_rd_g2}"}
      hierarchy_rd_w_label: {if: "{hierarchy_rd_g3}", then: 26, else: 40}
      hierarchy_rd_w_values: {if: "{hierarchy_rd_g3}", then: 16, else: 18}
      hierarchy_rd_w_pair: {if: "{hierarchy_rd_g3}", then: 28, else: 24}
      hierarchy_rd_pair_rows: {each: "{hierarchy_rd_groups}", to: {name: "{item} vs {ref_group}", width: "{hierarchy_rd_w_pair}"}}
      hierarchy_rd_rows: {value: [{name: row_label, width: "{hierarchy_rd_w_label}"}, {name: .values, width: "{hierarchy_rd_w_values}"}, "{hierarchy_rd_pair_rows}"]}
      hierarchy_rd_widths_many: {pairs: "{hierarchy_rd_rows}", key: name, value: width}
      # the worst level (worst_var): the column keys the groups and the level;
      # the nested count's own call split by it (the study helper
      # ard_hierarchical_worst(), the program's call in place of
      # ard_hierarchical_or_none())
      hierarchy_worst_levels: {join: "{worst_levels}", sep: "\", \""}
      hierarchy_worst_levels_arg: {if: "{worst_levels}", then: ", worst_levels = c(\"{hierarchy_worst_levels}\")", else: ""}
      hierarchy_worst_arg: {if: "{worst_var}", then: ", worst = {worst_var}{hierarchy_worst_levels_arg}", else: ""}
      # (event_count: a second column a group, the number of events: the group
      # MEASURE the study helper adds, a level each)
      hierarchy_cols_events: {if: "{event_count}", then: ["{by}", "MEASURE"], else: "{by}"}
      hierarchy_cols: {if: "{worst_var}", then: ["{by}", "{worst_var}"], else: "{hierarchy_cols_events}"}
      hierarchy_events_arg: {if: "{event_count}", then: ", events = \"Events\"", else: ""}
      hierarchy_events_worst: {if: "{event_count}", then: "{worst_var}"}
      hierarchy_events_rd: {if: "{event_count}", then: "{hierarchy_rd_on}"}
      # (no any row: a table of no row has no group to read the columns from,
      # so normalize_ard() is told them)
      hierarchy_keys_plain: {if: "{any_row}", else: "{hierarchy_cols}"}
      hierarchy_keys_page: {if: "{page_by}", then: ["{hierarchy_cols}", "{page_by}"]}
      hierarchy_keys: {if: "{page_by}", then: "{hierarchy_keys_page}", else: "{hierarchy_keys_plain}"}
      # (checks: compare without ref_group; compare of more than one group)
      hierarchy_rd_no_ref: {if: "{ref_group}", then: "", else: "{compare}"}
      # min_diff: the rows whose risk difference reaches it; the same step in the counts' analysis and the difference's
      hierarchy_min_diff_step: {if: "{min_diff}", then: " | keep_min_diff({min_diff}, ref_group = \"{ref_group}\"{hierarchy_rd_compare_arg}{hierarchy_args_page})", else: ""}
      hierarchy_min_diff_no_ref: {if: "{ref_group}", then: "", else: "{min_diff}"}
      hierarchy_rd_and_worst: {if: "{worst_var}", then: "{hierarchy_rd_on}"}
      # the column header: col_header whole when the report gives it (SR1399), else the one
      # the table's own arguments make (SR1400)
      hierarchy_header_made:
        value:
          - {line: "1", cols: row_label}
          - {line: "1", cols: .values, span: each, text: "{{col}}\n(N={{n}})\nn (%)"}
          - {line: "2", cols: row_label, text: ""}
          - {line: "2", cols: .values}
          - "{hierarchy_rd_head}"
          - "{hierarchy_rd_head_pairs}"
      # (worst_var: each group's columns, a level each, under the group's own
      # heading)
      hierarchy_by_first: {first: "{by}"}
      hierarchy_header_worst_one:
        value:
          - {line: "1", cols: row_label}
          - {line: "1", cols: .values, span: "{hierarchy_by_first}", text: "{{col1}}\n(N={{n1}})"}
          - {line: "2", cols: row_label, text: ""}
          - {line: "2", cols: .values, span: each, text: "{{col}}\nn (%)"}
      hierarchy_header_events_one:
        value:
          - {line: "1", cols: row_label}
          - {line: "1", cols: .values, span: "{hierarchy_by_first}", text: "{{col1}}\n(N={{n1}})"}
          - {line: "2", cols: row_label, text: ""}
          - {line: "2", cols: .values, span: each, text: "{{col}}"}
      # (several by columns: a spanner line a by column, the first with its name
      # and N, each other with its own value, the last of them with the N of its
      # cell and nothing under the Total; then the heading and the columns of
      # each group.  As t_shift's, SR0918, SR1319)
      hierarchy_by_rest: {rest: "{by}"}
      hierarchy_rd_by_many: {if: "{hierarchy_rd_on}", then: "{hierarchy_by_rest}"}
      hierarchy_by_init: {but_last: "{by}"}
      hierarchy_by_end: {last: "{hierarchy_by_rest}"}
      # (the N of each group's cell: the second BIGN call)
      bign_cells_call: {if: "{hierarchy_by_rest}", then: {by: ["{hierarchy_by_init}", "{page_by}"], variables: ["{hierarchy_by_end}"]}}
      # (three or more by variables: the middle variable's groups counted by the subjects that have
      # its value, whatever the later variables, a call of its own)
      hierarchy_by_second: {first: "{hierarchy_by_rest}"}
      hierarchy_by_third: {rest: "{hierarchy_by_rest}"}
      bign_mid_call: {if: "{hierarchy_by_third}", then: {by: ["{hierarchy_by_first}", "{page_by}"], variables: ["{hierarchy_by_second}"]}}
      bign_ards: {if: "{hierarchy_by_rest}", then: [{variables: ["{by}"]}, "{bign_mid_call}", "{bign_cells_call}"]}
      hierarchy_inner_n: {each: "{hierarchy_by_rest}", from: 2, to: {line: "{index}", cols: .values, span: "{item}", text: "{{col{index}}} (N={{n}})"}}
      hierarchy_inner_plain: {each: "{hierarchy_by_rest}", from: 2, to: {line: "{index}", cols: .values, span: "{item}", text: "{{col{index}}}"}}
      # (a Total over one column and two by columns: the cell under it empty and the N on the
      # other cells, a later cell on one column standing over the earlier, rtfreporter #1237;
      # a Total over several columns (event_count, worst_var) or three by columns: the lines keep
      # the values only, as two cells over the same columns overlap)
      hierarchy_wide0: {if: "{event_count}", then: "{hierarchy_by_rest}", else: "{hierarchy_by_third}"}
      hierarchy_wide1: {if: "{worst_var}", then: "{hierarchy_by_rest}", else: "{hierarchy_wide0}"}
      hierarchy_plain: {if: "{total}", then: "{hierarchy_wide1}"}
      hierarchy_total_each: {each: "{hierarchy_by_rest}", from: 2, to: {line: "{index}", cols: "{hierarchy_by_end} = {total_label}", text: " "}}
      hierarchy_total_blank: {if: "{hierarchy_plain}", else: "{hierarchy_total_each}"}
      hierarchy_total_cell: {if: "{total}", then: "{hierarchy_total_blank}"}
      hierarchy_inner: {if: "{hierarchy_plain}", then: "{hierarchy_inner_plain}", else: "{hierarchy_inner_n}"}
      hierarchy_lines: {each: "{by}", from: 2, to: "{index}"}
      hierarchy_final: {last: "{hierarchy_lines}"}
      hierarchy_head_by:
        value:
          - {line: "1", cols: row_label}
          - {line: "1", cols: .values, span: "{hierarchy_by_first}", text: "{{col1}}\n(N={{n1}})"}
          - "{hierarchy_inner}"
          - "{hierarchy_total_cell}"
          - {line: "{hierarchy_final}", cols: row_label, text: ""}
          - "{hierarchy_rd_head}"
          - "{hierarchy_rd_head_pairs}"
      hierarchy_header_made_by:
        value:
          - "{hierarchy_head_by}"
          - {line: "{hierarchy_final}", cols: .values, span: each, text: "n (%)"}
      hierarchy_header_worst_by:
        value:
          - "{hierarchy_head_by}"
          - {line: "{hierarchy_final}", cols: .values, span: each, text: "{{col}}\nn (%)"}
      hierarchy_header_events_by:
        value:
          - "{hierarchy_head_by}"
          - {line: "{hierarchy_final}", cols: .values, span: each, text: "{{col}}"}
      hierarchy_header_made_k: {if: "{hierarchy_by_rest}", then: "{hierarchy_header_made_by}", else: "{hierarchy_header_made}"}
      hierarchy_header_events: {if: "{hierarchy_by_rest}", then: "{hierarchy_header_events_by}", else: "{hierarchy_header_events_one}"}
      hierarchy_header_worst: {if: "{hierarchy_by_rest}", then: "{hierarchy_header_worst_by}", else: "{hierarchy_header_worst_one}"}
      hierarchy_header_plain: {if: "{event_count}", then: "{hierarchy_header_events}", else: "{hierarchy_header_made_k}"}
      hierarchy_header_auto: {if: "{worst_var}", then: "{hierarchy_header_worst}", else: "{hierarchy_header_plain}"}
      # the header the table's own arguments make (SR1400), the column variables it must
      # name (SR1402), the column that must have a cell and the columns not on the page
      col_header_auto: {value: "{hierarchy_header_auto}"}
      col_header_keys: {value: "{hierarchy_cols}"}
      hierarchy_rd_pair_names: {each: "{hierarchy_rd_groups}", to: "{item} vs {ref_group}"}
      hierarchy_rd_must_one: {if: "{hierarchy_rd_single}", then: risk_diff}
      col_header_must: {if: "{hierarchy_rd_multi}", then: "{hierarchy_rd_pair_names}", else: "{hierarchy_rd_must_one}"}
      hierarchy_off_total: {if: "{total}", then: "", else: "{total_label}"}
      hierarchy_off_rd: {if: "{hierarchy_rd_on}", then: "", else: risk_diff}
      col_header_off: {value: ["{hierarchy_off_total}", "{hierarchy_off_rd}"]}
      hierarchy_header: {header: "{col_header}", auto: "{col_header_auto}", fit_keys: "{col_header_keys}", fit_must: "{col_header_must}"}
      # plan_sort's keys: the overall row, the outer level by its own count (not
      # for one level), the levels' own rows before those under them, then the
      # most frequent first, the label last; the count is the column
      # sort_column's, or all columns' total
      hierarchy_count: {if: "{sort_column}", then: "[{sort_column}]", else: ""}
      # (level by level: a pair of keys for every outer level, outer first -- its
      # order, frequency its count, levels its name (the code list's order, else
      # the letters'), then its name, so that a level's rows stay under it; the
      # innermost level's order last.  sort_by is read in this one line: a word a
      # variable of hierarchy, frequency for one not named)
      hierarchy_sort_values: {pick: "{hierarchy}", from: "{sort_by}", else: frequency}
      hierarchy_sort_outer: {but_last: "{hierarchy_sort_values}"}
      hierarchy_sort_inner: {last: "{hierarchy_sort_values}"}
      hierarchy_outer_firsts: {each: "{hierarchy_sort_outer}", from: "{hierarchy_g1_no}", to: "{item}{index}"}
      hierarchy_outer_counts: {each: "{hierarchy_outer}", from: "{hierarchy_g1_no}", to: {name: "frequency{index}", value: "-n@group{index}{hierarchy_count}"}}
      hierarchy_outer_names: {each: "{hierarchy_outer}", from: "{hierarchy_g1_no}", to: {name: "levels{index}", value: "group{index}"}}
      # (risk_diff: the level's own difference of the first comparison, largest first, signed, a
      # level with none last; equal differences by the level's count, then its name.  Each level
      # is three keys, a (its order), b (its tie), c (its name): the slots a1 b1 c1 a2 b2 c2 ..
      # are picked in that order, and a key that stands twice (a frequency level's b is its a)
      # once.)
      hierarchy_rd_first: {first: "{hierarchy_rd_groups}"}
      hierarchy_rd_pick: {if: "{hierarchy_rd_multi}", then: "[{hierarchy_rd_first} vs {ref_group}]", else: ""}
      hierarchy_outer_diffs: {each: "{hierarchy_outer}", from: "{hierarchy_g1_no}", to: {name: "risk_diff{index}", value: "-estimate@group{index}{hierarchy_rd_pick}"}}
      hierarchy_outer_keys: {pairs: ["{hierarchy_outer_counts}", "{hierarchy_outer_names}", "{hierarchy_outer_diffs}"], key: name, value: value}
      hierarchy_outer_first: {pick: "{hierarchy_outer_firsts}", from: "{hierarchy_outer_keys}"}
      hierarchy_outer_tie_counts: {each: "{hierarchy_outer}", from: "{hierarchy_g1_no}", to: {name: "tie_frequency{index}", value: "-n@group{index}{hierarchy_count}"}}
      hierarchy_outer_tie_names: {each: "{hierarchy_outer}", from: "{hierarchy_g1_no}", to: {name: "tie_levels{index}", value: "group{index}"}}
      hierarchy_outer_tie_diffs: {each: "{hierarchy_outer}", from: "{hierarchy_g1_no}", to: {name: "tie_risk_diff{index}", value: "-n@group{index}"}}
      hierarchy_outer_tie_keys: {pairs: ["{hierarchy_outer_tie_counts}", "{hierarchy_outer_tie_names}", "{hierarchy_outer_tie_diffs}"], key: name, value: value}
      hierarchy_outer_tie_words: {each: "{hierarchy_sort_outer}", from: "{hierarchy_g1_no}", to: "tie_{item}{index}"}
      hierarchy_outer_tie: {pick: "{hierarchy_outer_tie_words}", from: "{hierarchy_outer_tie_keys}"}
      hierarchy_slot_a: {each: "{hierarchy_outer_first}", from: "{hierarchy_g1_no}", to: {name: "a{index}", value: "{item}"}}
      hierarchy_slot_b: {each: "{hierarchy_outer_tie}", from: "{hierarchy_g1_no}", to: {name: "b{index}", value: "{item}"}}
      hierarchy_slot_c: {each: "{hierarchy_outer_first}", from: "{hierarchy_g1_no}", to: {name: "c{index}", value: "group{index}"}}
      hierarchy_slot_map: {pairs: ["{hierarchy_slot_a}", "{hierarchy_slot_b}", "{hierarchy_slot_c}"], key: name, value: value}
      hierarchy_slot_names: {each: "{hierarchy_outer_first}", from: "{hierarchy_g1_no}", to: ["a{index}", "b{index}", "c{index}"]}
      hierarchy_outer_pairs: {pick: "{hierarchy_slot_names}", from: "{hierarchy_slot_map}"}
      hierarchy_outer_sort: {unique: "{hierarchy_outer_pairs}"}
      hierarchy_inner_sort: {if: "{hierarchy_sort_inner}", is: frequency, then: ["-n{hierarchy_count}", label]}
      hierarchy_inner_sort_rd: {if: "{hierarchy_sort_inner}", is: risk_diff, then: ["-estimate{hierarchy_rd_pick}", "-n", label]}
      hierarchy_sort:
        value: ["{hierarchy_page_sort}", .overall, "{hierarchy_outer_sort}", .depth, "{hierarchy_inner_sort}", "{hierarchy_inner_sort_rd}"]
      # (check: sort_column with no level by frequency)
      hierarchy_levels_column: {if: "{hierarchy_sort_values}", has: frequency, then: "", else: "{sort_column}"}
      # (check: risk_diff with no ref_group)
      hierarchy_sort_rd: {if: "{hierarchy_sort_values}", has: risk_diff, then: true}
      hierarchy_sort_rd_no_ref: {if: "{ref_group}", then: "", else: "{hierarchy_sort_rd}"}
    check:
      - fail: {value: "{hierarchy_rd_by_many}"}
        marks: [by, ref_group]
        message: "ref_group takes one by variable: the difference is between two groups of it. With several by variables there is no such pair; give one, or leave ref_group out."
      - fail: {value: "{hierarchy_rd_no_ref}"}
        marks: [compare, ref_group]
        message: "compare needs ref_group, the control group the difference is taken from."
      - fail: {value: "{hierarchy_min_diff_no_ref}"}
        marks: [min_diff, ref_group]
        message: "min_diff is a risk difference: write ref_group, the control group the difference is taken from."
      - fail: {value: "{hierarchy_rd_and_worst}"}
        marks: [ref_group, worst_var]
        message: "ref_group (the risk difference) and worst_var are two layouts of the columns; give one of them."
      - fail: {value: "{hierarchy_levels_column}"}
        marks: [sort_column, sort_by]
        message: "sort_column picks the count of the frequency order; it is not used with sort_by levels or risk_diff."
      - fail: {value: "{hierarchy_sort_rd_no_ref}"}
        marks: [sort_by, ref_group]
        message: "sort_by risk_diff orders the rows by the risk difference: write ref_group, the control group the difference is taken from."
      - fail: {value: "{hierarchy_events_worst}"}
        marks: [event_count, worst_var]
        message: "event_count and worst_var are two layouts of the columns; give one of them."
      - fail: {value: "{hierarchy_events_rd}"}
        marks: [event_count, ref_group]
        message: "event_count and ref_group (the risk difference) are two layouts of the columns; give one of them."

The template’s `plan_total` card carries `when: "{total}"`, so with
`total: false` it is left out (see `when:` below). `hierarchy_empty` is
a map only when `empty_text` is not empty, so `plan_empty` is left out
otherwise. The TEAE table above has no Total column, so it has no
`plan_total`:

``` r

vapply(ae$spec$content, function(i) i$fn, "")
#>  [1] "normalize_ard"      "table_plan"         "plan_cells"        
#>  [4] "plan_empty"         "plan_sort"          "plan_col_header"   
#>  [7] "plan_stub"          "plan_blanks"        "plan_paginate_rows"
#> [10] "plan_columns"       "plan_style"
```

## For template authors: `when:`

A content card, a data row or an analysis row of a template may carry
`when:`, so that it is placed only for some values of the arguments. A
report’s own content card may carry it too. A card is its function with
`when:` beside it:

``` yaml
content:
  - add_risktable: {risktable_stats: n.risk, times: "{x_breaks}"}
    when: "{risktable}"
```

There are two forms and nothing else (no R):

| Form | The item is placed when |
|----|----|
| `when: "{x}"` | the argument `x` is true; `x` must be a logical argument |
| `when: {x: value}` | `x` equals `value` (compared as text; a list of values means “one of them”; a list argument never equals) |

`x` must be an argument of the template, not a derived name. Any other
form stops, naming the template (or report) and the item.

`when:` is read once the arguments and `derive:` are set, before
anything is filled in, and is taken off the items that stay. An item
left out is not hidden: the resolved output’s attribute `"not_placed"`
lists it (`kind`, `id`, `position`, `fn`, `reason`, for example
“risktable is false”). Use `when:` for an item that only comes and goes;
`derive:` stays for a value that is worked out.
