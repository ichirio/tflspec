# tflspec: the minimum versions of its dependencies

Each minimum in `DESCRIPTION` is the first version of that package that has
every function and argument tflspec uses: in `R/`, in the tests that always
run, and in the code its SPECs and templates write (the ARD, table and
figure programs). For each package the table names what was found, the
version that first has it, and where that is recorded. The minimum is the
latest of those versions, raised to what a dependency needs in turn
(testthat needs ps and ggplot2 needs withr of a version).

**The two ends.** *The minimum environment* is R at the minimum
`DESCRIPTION` names (`Depends: R (>= 4.3)`) with every direct dependency at
exactly its minimum (the R-CMD-check job *minimum environment*). The
suggested packages with no minimum, and every indirect dependency, come
from CRAN as it was on **2026-07-07**: the Posit Package Manager snapshot of
that date (`https://packagemanager.posit.co/cran/__linux__/noble/2026-07-07`,
for Ubuntu 24.04). That date is the first snapshot that has the newest of
the minimums, cardx 0.3.4 (on CRAN on 2026-07-06; the snapshot of
2026-07-06 still has 0.3.3). rtfreporter is installed from its `next`,
where its minimum is what `next` has. *The recommended environment* is the
latest R with the latest packages: the release jobs of the same workflow.
When a minimum is raised to a version released later, the date moves to the
first snapshot that has it.

**Required and optional.** rtfreporter and ggplot2 are in `Imports`; cards
and cardx stay in `Suggests` (a study that writes no ARD does not need
them), with the minimums below. A package only some SPECs write (the
survival, mixed-model and effect-size ones) stays in `Suggests` with no
minimum.

**The policy for a dependency that raises its own version.** When a
dependency raises its version and tflspec follows without breaking anyone
who has the older one, that is a minor version of ours; when the follow
cannot be backward compatible, it is a major version.

The rule for what sets a minimum: a use in `R/`, in a test that always runs,
or in the code the SPECs write does. These do not: a use only in a test
that skips when the version is older, and a catalogue entry the user may
pick (a function of a later version is listed, not called; the catalogue
`inst/ard/functions.csv` names the version).

| Package | Minimum | What needs it (function or argument -> version) | Source |
|---|---|---|---|
| R (`Depends`) | 4.3 | R 4.3: rtfreporter (a hard dependency) needs R >= 4.3 (rtfreporter #1044). Tried 4.2 first: cardx 0.3.1 depends on R (>= 4.2) and the minimum environment installed with it, until rtfreporter `next` raised its own floor to 4.3 and made 4.2 impossible. cardx 0.3.1 (below) depends on R (>= 4.2), and the minimum environment installs the suggested packages. What tflspec itself uses needs less: the native pipe and `\(x)` -> 4.1.0; cards 0.8.0 needs R (>= 4.1). `car`, whose dependencies (quantreg, MatrixModels, Matrix) need a newer R, is left out of that job, as it is from the R 4.2 row. | cardx 0.3.1 `DESCRIPTION`; R NEWS 4.1.0 |
| grDevices, stats, utils (`Imports`) | none | They ship with R, so their version is R's. | -- |
| ggplot2 | 3.5.2 | `coord_radial()` (the polar figures) -> 3.5.0, the first of the two ggplot2 lines the figure designs are written for (3.5.x and 4.0.x, `inst/fig/ggplot2_compat.csv`); `standardise_aes_names()`, `get_element_tree()` -> 3.3.0; `geom_bin_2d()` -> 3.3.4; `expansion()` -> 3.3.0; `geom_col()` -> 2.2.0. Raised from 3.5.0 to 3.5.2, the 3.5 release the workflow's ggplot2 3.5.x row tests: in the first minimum-environment run with 3.5.0, patchwork (the version at the snapshot) did not load ("object 'is_ggplot' is not exported by 'namespace:ggplot2'"), and ggh4x needs ggplot2 >= 3.5.2. Not counted: `coord_transform()` -> 4.0.0 (the compat test's row for it holds on either line). | ggplot2 NEWS 3.5.0, 3.5.2; `NAMESPACE` of each release; CI run 43350697356 |
| jsonlite | 2.0.0 | `toJSON(auto_unbox = , null = , na = , digits = , pretty = )`, `fromJSON(simplifyVector = , simplifyDataFrame = , simplifyMatrix = )` -> 1.0. Raised to 2.0.0, the version whose `toJSON(pretty = TRUE)` the golden prompts (`test-ai-prompt.R`) and the JSON the prompts show are written with: with 1.0 a short array of strings is printed one item to a line, with 2.0.0 on one line (the first minimum-environment run, `Snapshot of code has changed`). | jsonlite NEWS 2.0.0 (the `prettify()` rewrite in R); CI run 43353809021 |
| openxlsx | 4.2.5 | `dataValidation(type = "list")` (the drop-downs of the spec workbooks) -> 4.0.17; `write.xlsx()` / `writeData()` of a data frame with no hyperlink or formula column working on R >= 4.2 (the `&` of two lists in `writeData()`) -> 4.2.4; `write.xlsx()` with `overwrite = TRUE` as its default (the tests write a file twice with no `overwrite`) -> 4.2.5; `loadWorkbook()` of a workbook with comments (a guard on the comments' vmlDrawing) -> 4.2.3 or earlier; `createNamedRegion()`, `dataValidation()` -> 4.0.0; `writeData(keepNA = , headerStyle = )`, `writeComment()`, `createComment()`, `getSheetNames()`, `int2col()` -> 3.0.0; `addFilter()` -> 2.2.1. Raised from 4.0.0 in steps: in the first minimum-environment runs 4.0.0 failed with "Invalid 'type' argument!" (`type = "list"`), "operations are possible only for numeric, logical or complex types" (`write.xlsx()`) and "invalid 'description' argument" (`loadWorkbook()`), in 9 tests. | openxlsx NEWS 4.0.17 ("`dataValidation` type list"); `R/writeData.R` of 4.2.3 and 4.2.4; `R/loadWorkbook.R` of 4.0.0 and 4.2.3; CI run 43353809021 |
| readxl | 1.2.0 | `read_excel(.name_repair = )` -> 1.2.0, with a current tibble (1.0.0 calls `tibble::as_tibble(validate = )`, which tibble has made defunct; the same as rtfreporter's minimum); `read_excel(range = , trim_ws = , skip = )` -> 1.0.0; `excel_sheets()` -> 0.1.0. | readxl NEWS 1.2.0; rtfreporter `dependency-minimums.md` |
| rlang | none | `hash()`, `enquo()`, `enquos()`, `parse_expr()`, `eval_tidy()`, `quo_is_null()`, `as_name()` -> 0.4.10 or earlier. ggplot2 3.5.2 needs rlang (>= 1.1.0), which is what is installed. | rlang NEWS 0.4.10; ggplot2 3.5.2 `DESCRIPTION` |
| rtfreporter | 0.9.0.9000 | What its `next` has: tflspec and rtfreporter are released together, so the minimum is the version of rtfreporter's `next` when this table was made. In the minimum environment it is installed from `next` (`Remotes`). | rtfreporter `next`, `DESCRIPTION` |
| yaml | 2.3.5 | `as.yaml(handlers = )` (every spec and study file is written with it, `R/` and the tests) -> 2.2.0; the `quoted` attribute of a string (`tflplanner::tfl_ai_prepare()`'s `prepare.yml` writes its strings in quotes) -> 2.2.3; libyaml 0.2.5, which reads a flow mapping such as `{item: SEX, assumption: M / F}` -> 2.2.4; the libyaml changes `as.yaml()` relies on (`indent.mapping.sequence`), put back after 2.2.4 -> 2.3.5; `read_yaml()`, `write_yaml()` -> 2.1.15. Raised from 2.1.15 in steps: with 2.1.15 several hundred tests failed with "unused argument (handlers = )"; with 2.2.0, three tests that read or write quoted strings and a flow mapping failed. | yaml NEWS 2.2.0, 2.2.3, 2.2.4, 2.3.5; CI runs 43350697356 and 43353809021 |
| cards | 0.8.0 | `ard_tabulate_rows()` (in `R/` and in the code the templates write) -> 0.8.0; `ard_tabulate()`, `ard_summary()`, `ard_tabulate_value()`, `ard_mvsummary()` and the `ADLB` data -> 0.7.0; the others -> 0.1.0 to 0.6.1. Not counted: `diff_ard_hierarchical()` -> 0.9.0, which the catalogue lists for the user to pick (the tests that need it check for it). Unchanged. | cards NEWS 0.7.0, 0.8.0; `NAMESPACE` of each release |
| cardx | 0.3.4 | Raised from 0.3.1 (#1372): `ard_stats_mantelhaen_test()` passes its arguments to `stats::mantelhaen.test()` by name -> 0.3.4 (before, they went positionally and, on R 4.3 and on 4.6, the CMH common odds ratio's `conf.low` / `conf.high` and `p.value` were missing: `test-ard-passed-args.R`); `ard_survival_survdiff()` (the KM summary's LOGRANK analysis) giving an ARD with the `variable` column with the minimum cards -> 0.3.3 (`as_card(check = FALSE)`; 0.3.1 and 0.3.2 stopped with "The following columns are not present: \"variable\"": `test-tpl-km-1.R`). Tried with cards 0.8.0 and each of cardx 0.3.1 to 0.3.4: 0.3.4 is the first that passes both files. `ard_emmeans_emmeans()`, `ard_emmeans_contrast()` (in `R/` and in the templates' model rows) -> 0.3.1; `ard_tabulate_max()`, `ard_tabulate_abnormal()` -> 0.3.0; `ard_incidence_rate()` -> 0.2.5; `ard_stats_mantelhaen_test()` -> 0.2.4; `ard_stats_poisson_test()` -> 0.2.1; `ard_regression()`, `ard_categorical_ci()`, `ard_survival_survfit()` and the other `ard_stats_*()` -> 0.2.0 or earlier. cardx 0.3.4 imports cards (>= 0.8.0), so the cards minimum is unchanged. | cardx NEWS 0.3.4 (#343), 0.3.3, 0.3.1, 0.3.0, 0.2.5; `R/ard_stats_mantelhaen_test.R` and `R/ard_survival_survdiff.R` of 0.3.1 to 0.3.4; cardx 0.3.4 `DESCRIPTION`; CI run 50459450750 |
| siera | 0.5.6 | `tfl_ars_ard()` (`R/ars_run.R`) runs siera's programmes against the ADaM written as CSV, and what it relies on is siera 0.5.6's (the minimum set when it was written, NEWS #55); `readARS()` alone -> 0.1.0. The round-trip tests also skip below 0.5.6. Unchanged. | tflspec NEWS (the siera profile, #55); `R/ars_run.R` |
| testthat | 3.1.7 | `local_mocked_bindings()` -> 3.1.7; `expect_no_error()`, `expect_no_warning()`, `expect_no_message()` -> 3.1.5; `expect_no_match()` -> 3.0.3; `expect_snapshot()` and the third edition -> 3.0.0. | testthat NEWS 3.1.7, 3.1.5, 3.0.3, 3.0.0 |
| withr | 2.5.0 | `local_tempdir()` (92 uses in the tests) -> 2.3.0; `local_tempfile()`, `local_pdf()` -> 2.1.0; `local_options()`, `local_envvar()`, `local_dir()`, `defer()` -> 2.0.0. ggplot2 3.5.2 needs withr (>= 2.5.0). | `NAMESPACE` of each release; ggplot2 3.5.2 `DESCRIPTION` |
| purrr | 1.0.1 | `pmap()` over the condition rows in the ARD programs -> 0.2.3; 1.0.0 is the first 1.x. tidyr 1.3.1 (needed by cards 0.8.0 and cardx 0.3.4) needs purrr (>= 1.0.1), so 1.0.0 cannot be installed with them. | purrr `NEWS.md`; tidyr 1.3.1 `DESCRIPTION` |
| dplyr | none | `cross_join()`, `where()` -> 1.1.0; `across()`, `any_of()`, `slice_max()` -> 1.0.0. The minimum cards (0.8.0) needs dplyr (>= 1.1.4) and the minimum cardx (0.3.4) dplyr (>= 1.2.0), which is what is installed. | `NAMESPACE` of each release; cards 0.8.0 and cardx 0.3.4 `DESCRIPTION` |
| tibble, tidyr | none | `tribble()` -> 1.2; `tibble()` -> 1.0; cards 0.8.0 needs tidyr (>= 1.3.1), and dplyr 1.1.4 needs tibble (>= 3.2.0). | cards 0.8.0 and dplyr 1.1.4 `DESCRIPTION` |
| ggsurvfit | none, 1.1.0 in the minimum environment | The KM figure (`ggsurvfit::ggsurvfit()`, `survfit2()`) -> 0.1.0. ggsurvfit 1.2.0 needs ggplot2 >= 4.0.0, so the minimum environment installs 1.1.0, as the ggplot2 3.5.x row does. | ggsurvfit `DESCRIPTION` |
| ggrepel | none, left out of the minimum environment | `geom_text_repel()` (the label geom of some figure designs) -> 0.3. The newest at the snapshot needs withr >= 3.0.2, more than the minimum (2.5.0, from ggplot2), so it cannot be installed with it, and the tests that need it skip. | ggrepel `DESCRIPTION` |
| mmrm | 0.3.18 | `mmrm(contrasts = )` (a catalogued argument of the mixed-model rows, `inst/ard/model_args.csv`; `test-ard-model-args.R` looks each one up in the installed function) -> 0.3.18; `mmrm()`, `mmrm_control()` -> 0.1.3; `cov_struct()` -> 0.3.6. The snapshot has 0.3.18 (on CRAN on 2026-06-19). | mmrm NEWS 0.3.18 ("`mmrm()` and `fit_mmrm()` now accept a `contrasts` argument"); CI run 43353809021 |
| the other suggested packages (arrow, broom, broom.helpers, car, effectsize, emmeans, ggh4x, ggnewscale, ggtext, haven, jsonvalidate, magrittr, parameters, patchwork, rstudioapi, scales, smd, survival, writexl, xml2) | none | Used by the SPECs that name them (a model, a figure geom, a file kind) and by tests that skip when one is missing; each comes from the snapshot, as a version old enough to be a minimum could not be built from source without a system library (arrow) or would need a long chain of older packages. `car` is left out, as it is from the R 4.2 row: its dependencies (quantreg, MatrixModels, Matrix) need a newer R. | -- |

## Changes

The minimums before this table was made, and why each changed: R 4.1 ->
4.3 (rtfreporter #1044; 4.2 first, for cardx 0.3.1); testthat 3.0.0
-> 3.1.7 (`local_mocked_bindings()`); mmrm none -> 0.3.18 (`contrasts`); withr (none -> 2.5.0) follows
ggplot2 3.5.2; jsonlite, openxlsx, readxl and yaml had no minimum and now
have the one in the table; ggplot2 (3.5.0 was already there, raised to 3.5.2 by the first CI run), cards, siera and rtfreporter are unchanged. cardx 0.3.1 -> 0.3.4 (#1372: the CMH test's interval and p-value, and the LOGRANK ARD; the snapshot moved from 2026-06-20 to 2026-07-07, the first with cardx 0.3.4).
