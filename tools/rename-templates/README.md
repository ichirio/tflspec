# rename-templates: the 12-14 rename of tflspec_v1's template names

A mechanical, re-runnable rename of the bundled series' template names
(canon 12-14; spec SR1191-SR1194): `standard_letter` -> `page_standard`,
`tflspec_summary` -> `t_summary`, `km_1` -> `f_km` ... (`map.tsv`).  The A4
page styles `standard_a4` and `small_a4` are removed: a report on A4 sets
`paper_size` in its own `page:`.  Not built into the package (.Rbuildignore).

## Run it

    git switch -c <branch> origin/next          # a clean tree
    python3 tools/rename-templates/rename.py . tools/rename-templates/map.tsv \
        --extra tools/rename-templates/extra.tsv --report /tmp/rename-report.md
    # the same in a tflplanner tree:
    python3 <tflspec>/tools/rename-templates/rename.py <tflplanner> \
        <tflspec>/tools/rename-templates/map.tsv \
        --extra <tflspec>/tools/rename-templates/extra.tsv

It needs Python 3 and git; Rscript for the names inside `.rds` fixtures
(`rds_rename.R`; `--rscript-wrap "<cmd>"` runs it under a wrapper,
`--no-rds` skips it).  A second run changes nothing.  Review the report
(files moved, references per name, the A4 cases, every line left as
ambiguous) before committing.

## What it does

- `git mv`s every copy of a template file (`.../tflspec_v1/templates/<old>.yml`:
  the package, `inst/extdata`, the test fixtures, tflplanner's SAMPLE-01);
  `git rm`s the A4 page styles.
- Rewrites references with word-boundary patterns (an ASCII word character
  on neither side, so `km_1` never hits `km_10` or `sample_km_1x`; longer
  names first), and the forms made from a name: `header_<style>` /
  `footer_<style>`, the input ids `..._tflspec_v1_<name>__...`.
- `forest_hr` and `km_simple` are also the R function `forest_hr()`, the
  registry templates and the figure presets: only their series forms are
  rewritten (`tflspec_v1/<name>`, `templates/<name>.yml`, a template
  file's `name:` / `extends:`, copied.yml); the rest is listed as
  ambiguous.
- copied.yml: keys and `template:` rewritten, an A4 entry dropped, an md5
  that was the copy's recomputed.
- `extra.tsv`: the decisions the generic rules cannot make (literal, per
  file): A4 prose, tests that match a prefix of an old name, bare series
  names in a few tests.

## Files it leaves alone

- `DESCRIPTION`, `NEWS.md`, the AI manual's version line.
- `R/spec_old_forms.R` (its old names part), `tests/testthat/test-spec-rename.R`:
  they hold the old -> new map on purpose.
- This folder.
- `inst/validation/requirements.csv`, `deviations.csv`,
  `traceability_review.csv`: spec-owned text (synced from tfl_dev); only
  file paths in them are rewritten.

## The fix scripts (run after the rename and the R2 merge)

- `sample_ai.py <tree>`: `ai: false` (tflspec 1-5-8, SR1198) on every copy
  of the `sample_*` templates, copied.yml md5 recomputed.
- `allow_row.py <tflspec tree>`: the name-branches-allowed.csv row for
  R/spec_rename.R's map (a one-off: that file and its rename function are
  gone, the map is in R/spec_old_forms.R).
