# The summary table of a KM figure, from the ARD

A layer that puts a small table inside the panel of a Kaplan-Meier
figure: each group's number of subjects, events and median time to event
(with its confidence interval), and under them the hazard ratio (with
its confidence interval) of each group against the first one and the
log-rank p-value. The numbers are read from the report's ARD, never
computed from the fit: the analyses `KM` (median,
[`cardx::ard_survival_survfit()`](https://pharmaverse.github.io/cardx/reference/ard_survival_survfit.html)
with `probs = 0.5`), `EVENTS` (events `n` and subjects `N`,
[`cards::ard_tabulate_value()`](https://pharmaverse.github.io/cards/reference/ard_tabulate_value.html)
of the censoring variable's value 0), `COX`
([`cardx::ard_regression()`](https://pharmaverse.github.io/cardx/reference/ard_regression.html)
of a Cox model, exponentiated) and `LOGRANK`
([`cardx::ard_survival_survdiff()`](https://pharmaverse.github.io/cardx/reference/ard_survival_survdiff.html)),
as the series template f_km makes them.

## Usage

``` r
tfl_km_summary(
  ard,
  stats = c("n", "events", "median_ci"),
  labels = NULL,
  conf_level = 0.95,
  formats = NULL,
  position = c("bottom_left", "bottom_right", "top_left", "top_right", "below"),
  size = 3,
  ids = c(km = "KM", events = "EVENTS", cox = "COX", logrank = "LOGRANK"),
  group_labels = NULL
)
```

## Arguments

- ard:

  The report's ARD (a data frame with `analysis_id`).

- stats:

  The statistics shown, in this order: any of `"n"`, `"events"`,
  `"median"`, `"median_ci"` (a column each, a row a group), `"hr"`,
  `"hr_ci"`, `"pvalue"` (rows under the groups; with
  `position = "below"` a column each, as the groups').

- labels:

  The heading of each statistic, by its name; one not given keeps its
  default (`N`, `Events`, `Median`, `Median (95% CI)`, `HR`,
  `HR (95% CI)`, `p-value`; the percent of the two intervals is
  `conf_level`'s).

- conf_level:

  The confidence level of the intervals the ARD holds (0.95), for the
  default headings of `median_ci` and `hr_ci`.

- formats:

  The decimals of each statistic, by its name (`median`, `median_ci`,
  `hr`, `hr_ci`, `pvalue`); one not given keeps its default.

- position:

  The corner of the panel the table takes: `"bottom_left"` (the first),
  `"bottom_right"`, `"top_left"` or `"top_right"`; or `"below"`, a part
  of its own under the figure and its numbers at risk (hides no curve;
  the comparisons are a column each, a row a group).

- size:

  The text size, in ggplot2's units (mm), as `geom_text()`'s.

- ids:

  The analysis ids of the four analyses, by role (`km`, `events`, `cox`,
  `logrank`).

- group_labels:

  The groups' text: a function of their codes (tfl_code_labels(), as the
  series template f_km gives it), or their labels named by their codes;
  `NULL`: the codes, as the ARD has them.

## Value

A ggplot2 layer (`annotation_custom()`), added with `+`.

## Details

The median and its interval have 1 decimal, `NE` when not reached; the
hazard ratio and its interval 2; the p-value 4 (`<0.0001` below that);
`formats` gives others. A hazard ratio or a p-value asked of a single
group stops: there is nothing to compare (take them out of the
statistics). The hazard ratios are against the Cox model's reference
(the ARD's `reference_row`), the first group that has subjects (`N`
above 0 in `EVENTS`) when the ARD does not say it: a group of the ARD
with none (a code list's level the data lack) has no hazard ratio row –
the Cox model leaves it out – and its row of the groups shows `N` 0.

## Examples

``` r
if (requireNamespace("cards", quietly = TRUE)) {
  ard <- cards::bind_ard(
    cards::ard_tabulate_value(data.frame(ARM = c("A", "A", "B"), CNSR = c(0, 1, 0)),
                              by = ARM, variables = CNSR, value = list(CNSR = 0)))
  ard$analysis_id <- "EVENTS"
  layer <- tfl_km_summary(ard, stats = c("n", "events"))
  ggplot2::ggplot() + layer
}
```
