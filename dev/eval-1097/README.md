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
