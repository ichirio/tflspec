# The helper script of a study's figure programs

`tfl_fig_setup_code()` writes the figure style standard
([`tfl_fig_style()`](https://ichirio.github.io/tflspec/reference/tfl_fig_style.md))
as data – `tfl_settings`, `tfl_palettes`, `tfl_markers` – followed by
helpers in plain ggplot2:

## Usage

``` r
tfl_fig_setup_code(style = tfl_fig_style(), date = Sys.Date())

tfl_check_fig(plot, levels = NULL, quiet = FALSE)
```

## Arguments

- style:

  A figure style
  ([`tfl_fig_style()`](https://ichirio.github.io/tflspec/reference/tfl_fig_style.md)).

- date:

  The date stamped in the banner.

- plot:

  A ggplot (or a patchwork of them).

- levels:

  The values the legend must show, in this order.

- quiet:

  `TRUE` leaves out the summary message.

## Value

`tfl_fig_setup_code()`: the script, one element per line.
`tfl_check_fig()`: invisibly, a list: `problems` (each also a warning
starting "Figure check:"), `notes`, `fingerprint` (an md5 of the drawn
data, to tell whether a figure changed between two runs).

## Details

- `theme_tfl(type)` – the standard's theme, font sizes, lines and ticks;

- `scale_colour_tfl(palette)` / `scale_fill_tfl()` / `tfl_colours()` –
  the standard's palettes (an ordered one given more groups than it has
  colours repeats them, with a warning);

- `tfl_shapes(values)` / `tfl_linetypes(values)` – the arms' shapes and
  line types of the standard (`treatment_shapes`, `treatment_linetypes`;
  `NULL` when it has none);

- `tfl_marker(name)` – an event or symbol marker (`Death`, `censor`
  ...);

- `tfl_save(plot, file, type)` – `ggsave()` at the standard's size;

- `tfl_km_risk(ard, fit, divisor = 1)` – a KM figure's number at risk
  from the KM table's ARD (`cardx::ard_survival_survfit(times = )`),
  checked against the curve. The ARD's times are in the analysis data's
  unit; `divisor` turns them into the axis's (1 when they already are,
  e.g. when the table's data was converted by `tte_time()`);

- `tfl_check(plot, levels = )` – the checks of `tfl_check_fig()`.

The script also sets `options(tflspec.fig_style =)` to the same tables
(`colours` rebuilt from `tfl_palettes`), so that
[`km_curves()`](https://ichirio.github.io/tflspec/reference/km_curves.md)
and
[`forest_hr()`](https://ichirio.github.io/tflspec/reference/forest_hr.md),
which read the style from that option, draw with the study's treatment
colours like the rest of the program.

A figure program sources it (`source("programs/tfl/fig_setup.R")`) and
ends with `tfl_check(plot)`. `tfl_check_fig()` runs the same checks from
R, against the style in use.

## Examples

``` r
path <- tempfile(fileext = ".R")
writeLines(tfl_fig_setup_code(), path, useBytes = TRUE)
# The script sets the style option, so keep the old value to put back
old <- options(tflspec.fig_style = getOption("tflspec.fig_style"))
fig <- new.env()
source(path, local = fig, encoding = "UTF-8")
ggplot2::ggplot(mtcars, ggplot2::aes(wt, mpg)) +
  ggplot2::geom_point() + fig$theme_tfl()

options(old)
unlink(path)
```
