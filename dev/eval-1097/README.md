# tflspec#1097 evaluation scripts (not for merge)

DM and KM written two ways: form 1 is template cards (dm_cards, km_1), and form 2 is
the series' own R functions (dm_fn + R/dm_ard.R and R/dm_table.R; km_fn +
R/km_plot.R). Every study is fictional and uses the package's own adsl and adtte.

- setup.R: a study, a copy of tflspec_v1 including R/, and the report files.
- build.R: builds a report in process (its ARD, plan or plot, RTF and PNG). The
  series' R/ files and the study setup functions are put in one environment,
  as study_setup.R puts them.
- variants.R: the base reports and the typical changes in both forms; compares the
  RTF bytes and the PNG md5.
- reach.R: a report that changes one part inside the content (the censor marks).
- progs.R: the generated programs in programs/ (the ARD analyses and the content).
- gui.R: the template screen's definitions (tfl_arg_defs) in each form.
- check.R: tfl_check_spec() on the study of the variants.

Run them from the package folder. The studies go to ~/scratch/e1097 (st1 to st3). Run them with
`Rscript dev/eval-1097/variants.R`.

Settling tests, after S1's reviews:
- settle_km.R compares km_1, km_ids (km_1 with card ids), km_hybrid (km_ids with R/km_legend_theme.R) and km_fn on 7 reports. It also tests a censor card changed by a study template that extends each form. Its studies are st4 and st4ref.
- settle_ars.R compares DM form 1 and form 2 on the ARD spec, tfl_ars(), tfl_check_ars(), tfl_ars_unmapped() and the built ARD's analysis ids. Its study is st5.
- settle_order.R builds DM page splits (col_header, max_rows) in both forms. Its study is st6.

Form 3, 12-05 night: form3.R compares dm_rows_a (a rows param) and dm_rows_b (the series file dm_rows.yml), both analysed row by row by R/dm_ard_rows.R, with form 1. It runs the base and the report-level changes (add, drop, reorder, a format, one variable's statistics), the ARS, and the params a report sees. Its study is st7. Form 3 needs tag_ard() (inst/helpers/study_helpers.R) to keep the ids a method gave its own rows.
