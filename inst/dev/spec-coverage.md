# SPEC coverage

How much of each package the SPEC (a report's `content:` items, checked by
`tfl_schema_check()`, catalogued by `inst/spec/schema.yml`) can write.

## cards / cardx (table and listing SPEC: the ARD definition)

How much of cards' and cardx's ARD functions an analysis row (the ARD
definition's `analyses`: `method`, `by`, `variables`, `strata`,
`denominator`, `statistics`, `args`, `post`) can write.  One row an
argument: `spec-coverage-cards.csv` (columns `package`, `function`,
`argument`, `covered`, `where`, `note`, `group`, `weight`), made by
`dev/spec-coverage-cards.R` from the installed cards / cardx (their
data.frame methods' formals, as `tfl_ard_args()` reads them) and the
catalog (`inst/ard/functions.csv`, `args.csv`, `passed_args.csv`).  Scope:
every exported `ard_*()` -- its own arguments and, since 2026-10-30, the
arguments it passes on through `...` to the function doing the work
(`ard_regression(exponentiate =)` to `broom.helpers::tidy_plus_plus()`,
`ard_car_anova(type =)` to `car::Anova()`, `ard_stats_t_test(var.equal =)`
to `stats::t.test()` ...: 55 arguments of 18 functions) -- and cards' helpers
a row writes in `post` (`add_calculated_row()`, `filter_ard_hierarchical()`,
`sort_ard_hierarchical()`, `diff_ard_hierarchical()`,
`replace_null_statistic()`, `update_ard_stat_label()` and, since
2026-10-31, `update_ard_fmt_fun()`).  Since 2026-11-01 also the helpers
the generated code writes from a row's columns -- cards'
`continuous_summary_fns()` (the statistics column), `label_round()`,
`alias_as_fmt_fun()` and `apply_fmt_fun()` (the formats column) -- and
cardx's `proportion_ci_*()` (the choices of `ard_categorical_ci(method =)`,
whose arguments are `ard_categorical_ci()`'s).  Since 2026-11-06 also the
arguments of the model cardx fits itself, written in `method.args =
list(...)` or in a model's call in `x`: `survival::survfit()` (with
`survfitKM()`, where its `...` go), `survival::coxph()` (with
`coxph.control()`), `stats::glm()` (with `glm.control()`), `stats::lm()`
and `mmrm::mmrm()` (with `mmrm_control()`) -- the Kaplan-Meier, Cox,
logistic, ANCOVA and MMRM models, catalogued in `inst/ard/model_args.csv`;
since 2026-11-07 also `MASS::glm.nb()` (a negative binomial rate model,
weight 2) and `survival::survreg()` (a parametric survival model, weight
1), each with the control function its `...` reach.

* **yes**: the row's own column writes it, or the catalog describes it
  (its kind and a hint: the GUI shows it) and the check judges the value
  written in `args` / `post` by that kind (TRUE / FALSE, a number, one of
  the choices, text, a formula, a column, a list, selectors, an expression).
* **partial**: written as R in `args` / `post` and its name checked against
  the installed function, but not described, or its value taken as it is.
* **no**: a SPEC cannot write it.
* `[by design]`: not offered for a new analysis (the old names, the survey
  designs, `ard_formals()`; see `?tfl_ard_functions`) -- left out.

A function's coverage is its arguments' mean (yes 1, partial 0.5); the
percentage is the functions' mean weighted by their use in clinical tables:
3 for what demographics, disposition, AE by SOC / PT and severity, lab
summary and shift, vital signs and model-based efficacy (ANCOVA / LS means,
CMH, KM, log-rank, Cox, incidence rates) use; 2 sometimes; 1 rarely.

Since 2026-11-02 the measure also counts the ard_*() functions a method
keyword names (`tfl_ard_methods()`: the name a GUI offers and a person
reads, "Kruskal-Wallis test" rather than `cardx::ard_stats_kruskal_test`),
by weight.  A keyword writes the same code as its function, so this
measures how easily a SPEC is written, not what it can say; the argument
percentages do not move with it.

| ard_*() with a method keyword | 2026-11-02 before | 2026-11-02 after | 2026-11-03 after | 2026-11-04 before* | 2026-11-04 after | 2026-11-05 after |
|---|---:|---:|---:|---:|---:|---:|
| weight 3 | 21 of 27 | 23 of 27 | 24 of 27 | 24 of 27 | 24 of 27 | **25 of 27** |
| weight 2 | 0 of 19 | 5 of 19 | 12 of 19 | 12 of 23 | 20 of 23 | **22 of 23** |
| weight 1 | 0 of 8 | 0 of 8 | 0 of 8 | 0 of 4 | 3 of 4 | **3 of 4** |

\* 2026-11-04 corrects the weights: the measure named the effect sizes
`ard_stats_cohens_d()` / `ard_stats_paired_cohens_d()`, which cardx does
not have, so its four `ard_effectsize_*()` (Cohen's d, Hedges' g, paired)
were weight 1.  They are weight 2 now.  The argument percentages do not
move (every argument is yes).

(Without a keyword after 2026-11-05 -- weight 3: `ard_hierarchical()`
and `ard_hierarchical_count()`, the stacked counts' building blocks
(`hierarchical` / `hierarchical_count` are their stacked forms; one
keyword a function), written by their name.  Weight 2: `ard_mvsummary()`,
a summary by the study's own function (`custom` or a study function says
it more plainly).  Weight 1: `ard_identity()`, statistics already
computed.  Every cardx `ard_*()` but the survey designs has a keyword;
since 2026-11-05 so have the three that run other analyses, `ard_stack()`,
`ard_strata()` and `ard_pairwise()`.)

cards 0.9.0, cardx 0.3.4; 71 functions, 412 arguments (2026-11-01 scope:
313 of the ard_*() and post helpers' own, 72 passed on, 27 of the code
and CI helpers; `label_round(width =)` left out by design).

| Scope (2026-11-01, wider) | 2026-11-01 before | 2026-11-01 after |
|---|---:|---:|
| **cards / cardx, weighted** | **98.3%** (394 yes / 18 partial) | **99.5%** (411 / 1) |
| cards ard_*() | 100.0% | 100.0% |
| cardx ard_*() | 97.6% (237 / 17) | 100.0% (254 / 0) |
| cards post helpers | 100.0% | 100.0% |
| cards code helpers (new) | 92.5% (8 / 1) | 92.5% (8 / 1) |
| cardx CI helpers (new) | 100.0% | 100.0% |
| weight-3 functions only | 98.3% | 99.3% |

2026-11-02 (the same scope and cards / cardx): 99.5% before and after (411
yes / 1 partial); the run added keywords (above), not arguments.

2026-11-03 (the same scope; cards 0.9.0, cardx 0.3.4): **99.5% before (411
yes / 1 partial), 100.0% after (412 / 0)** -- cards' code helpers 92.5% to
100.0%: the formats column takes `xx.x*1000`, `label_round(scale =)`'s
other scales.  Weight-3 functions 99.3% to 100.0%.

2026-11-04 (the same scope; cards 0.9.0, cardx 0.3.4, still the CRAN
versions): **100.0% before and after (412 yes / 0 partial)**.  The run
added keywords (above) and a check of the names a function passes on
(below), not arguments.

2026-11-05 (the same scope; cards 0.9.0, cardx 0.3.4, still the CRAN
versions): **100.0% before and after (412 yes / 0 partial)**.  The run
added the wrappers' keywords (above) and closed two of the gaps below
(3: a `custom` row's calls by a plain name; 4: the names passed on to
`car::Anova()`), not arguments.

2026-11-06 (wider scope; cards 0.9.0, cardx 0.3.4, still the CRAN
versions; survival 3.8, mmrm 0.3.19): the model arguments are 41 more
arguments of 5 functions (weight 3; 32 more left out by design: the
population's `subset`, starting values, multi-state, computing).

| Scope (2026-11-06, wider) | 2026-11-06 before | 2026-11-06 after |
|---|---:|---:|
| **cards / cardx, weighted** | **95.9%** (412 yes / 41 partial) | **99.8%** (451 / 2) |
| cards ard_*() | 100.0% | 100.0% |
| cardx ard_*() | 100.0% | 100.0% |
| cards post helpers | 100.0% | 100.0% |
| cards code helpers | 100.0% | 100.0% |
| cardx CI helpers | 100.0% | 100.0% |
| cardx model arguments (new) | 50.0% (0 / 41) | 97.1% (39 / 2) |
| weight-3 functions only | 93.6% | 99.6% |

2026-11-07 (wider scope; cards 0.9.0, cardx 0.3.4, still the CRAN
versions; MASS 7.3-60.0.1, survival 3.8, mmrm 0.3.19): the two models are 19 more
arguments of 2 functions (by design left out: their starting values,
fitting routine, `control` written as its parts, the fit's parts).

| Scope (2026-11-07, wider) | 2026-11-07 before | 2026-11-07 after |
|---|---:|---:|
| **cards / cardx, weighted** | **99.0%** (451 yes / 21 partial) | **100.0%** (472 / 0) |
| cards ard_*() | 100.0% | 100.0% |
| cardx ard_*() | 100.0% | 100.0% |
| cards post helpers | 100.0% | 100.0% |
| cards code helpers | 100.0% | 100.0% |
| cardx CI helpers | 100.0% | 100.0% |
| cardx model arguments | 89.3% (39 / 21) | 100.0% (60 / 0) |
| weight-3 functions only | 99.6% | 100.0% |

2026-11-08 (wider scope; cards 0.9.0, cardx 0.3.4, still the CRAN
versions; broom.helpers 1.23.0): the rest of the arguments
`ard_regression()` / `ard_regression_basic()` pass on to
`broom.helpers::tidy_plus_plus()` that clinical tables use -- 12 more
arguments of each (pairwise contrasts, reference rows, labels; left out:
`model_matrix_attr`, `instrumental_suffix`, `relabel_poly`,
`disambiguate_*`, `group_by` / `group_labels` (multinomial models),
`keep_model`, `tidy_post_fun`, `quiet`, `strict` -- rarely changed).

| Scope (2026-11-08, wider) | 2026-11-08 before | 2026-11-08 after |
|---|---:|---:|
| **cards / cardx, weighted** | **99.4%** (472 yes / 24 partial) | **100.0%** (496 / 0) |
| cards ard_*() | 100.0% | 100.0% |
| cardx ard_*() | 98.8% (254 / 24) | 100.0% (278 / 0) |
| cards post helpers | 100.0% | 100.0% |
| cards code helpers | 100.0% | 100.0% |
| cardx CI helpers | 100.0% | 100.0% |
| cardx model arguments | 100.0% | 100.0% |
| weight-3 functions only | 99.4% | 100.0% |

2026-11-09 (wider scope; cards 0.9.0, cardx 0.3.4, still the CRAN
versions; car 3.1, survival 3.8): 14 more passed-on arguments of 7
functions that clinical tables use -- the Wilcoxon tests' `conf.int` (the
Hodges-Lehmann estimate and its interval) and `digits.rank`, the CMH
test's `conf.level` (the common odds ratio's interval), Fisher's
`conf.int`, `or`, `workspace` and `hybrid`, and `car::Anova()`'s
`white.adjust` (a robust, HC3 ANCOVA), `singular.ok` and
`error.estimate`.  Left out: `car::Anova(vcov. =, error.df =)` (a matrix
or function of the program's), `stats::wilcox.test(tol.root =)`,
`effectsize`'s `verbose`, the tests' `subset` / `na.action` (the
population's and the derivation's), `chisq.test(p =, rescale.p =)` and
`prop.test(p =)` (one-sample forms cardx does not run).

| Scope (2026-11-09, wider) | 2026-11-09 before | 2026-11-09 after |
|---|---:|---:|
| **cards / cardx, weighted** | **98.8%** (496 yes / 14 partial) | **100.0%** (510 / 0) |
| cards ard_*() | 100.0% | 100.0% |
| cardx ard_*() | 97.6% (278 / 14) | 100.0% (292 / 0) |
| cards post helpers | 100.0% | 100.0% |
| cards code helpers | 100.0% | 100.0% |
| cardx CI helpers | 100.0% | 100.0% |
| cardx model arguments | 100.0% | 100.0% |
| weight-3 functions only | 98.5% | 100.0% |

2026-11-10 (wider scope; cards 0.9.0, cardx 0.3.4, effectsize 1.0.3, smd
0.8.0): 3 more passed-on arguments of the effect sizes -- `reference` of
`effectsize::cohens_d()` / `hedges_g()` (the by level compared with:
"Placebo", which sets the sign) and `cohens_d(adjust =)` (the small-sample
correction).  One argument left the scope: `ard_smd_smd(na.rm =)`, which
cardx gives `smd::smd()` itself (`na.rm = TRUE`) -- written in `args` too,
it stopped the analysis, so the catalog no longer offers it.

| Scope (2026-11-10, wider) | 2026-11-10 before | 2026-11-10 after |
|---|---:|---:|
| **cards / cardx, weighted** | **99.8%** (510 yes / 3 partial) | **100.0%** (512 / 0) |
| cards ard_*() | 100.0% | 100.0% |
| cardx ard_*() | 99.6% (292 / 3) | 100.0% (294 / 0) |
| cards post helpers | 100.0% | 100.0% |
| cards code helpers | 100.0% | 100.0% |
| cardx CI helpers | 100.0% | 100.0% |
| cardx model arguments | 100.0% | 100.0% |
| weight-3 functions only | 100.0% | 100.0% |

2026-11-11 (the same scope; cards 0.9.0, cardx 0.3.4, still the CRAN
versions): **100.0% before and after (512 yes / 0 partial)**.  The run
added checks (below), not arguments: a name a function takes in `...` and
drops, and a hint to `method.args` for a model's argument written beside
the function's own.

2026-11-12 (wider scope; cards 0.9.0, cardx 0.3.4, still the CRAN
versions; geepack 1.3.13, MASS 7.3-60.0.1): two more models cardx fits
from `method` / `package` -- `geepack::geeglm()` (a GEE model: a
responder analysis over visits, weight 2) and `MASS::polr()` (a
proportional odds model of an ordinal scale, weight 2) -- 18 more
arguments of 2 functions (by design left out: their starting values,
`subset` / `na.action`, geeglm()'s fitting routine, `control` written as
its parts and `zcor`, polr()'s `model`).

| Scope (2026-11-12, wider) | 2026-11-12 before | 2026-11-12 after |
|---|---:|---:|
| **cards / cardx, weighted** | **99.0%** (512 yes / 18 partial) | **100.0%** (530 / 0) |
| cards ard_*() | 100.0% | 100.0% |
| cardx ard_*() | 100.0% | 100.0% |
| cards post helpers | 100.0% | 100.0% |
| cards code helpers | 100.0% | 100.0% |
| cardx CI helpers | 100.0% | 100.0% |
| cardx model arguments | 90.9% (60 / 18) | 100.0% (78 / 0) |
| weight-3 functions only | 100.0% | 100.0% |

2026-11-13 (wider scope; cards 0.9.0, cardx 0.3.4, still the CRAN
versions; broom.helpers 1.23.0, emmeans 2.0.4, mmrm 0.3.19): the arguments
of `emmeans::emmeans()` (and `ref_grid()`, where its `...` go) a
regression row writes in `emmeans_args = list(...)` for its pairwise
contrasts -- 15 more arguments of 1 function (weight 2: the LS means'
weights, SAS's OM, a logistic model's differences of proportions, the
covariates' values; by design left out: `object` / `specs`, which
tidy_plus_plus() gives, `data`, `options` written as its parts, `contr`,
`counterfactuals`, `fac.reduce`, the multivariate `mult.names` /
`mult.levs`, `rg.limit`).

| Scope (2026-11-13, wider) | 2026-11-13 before | 2026-11-13 after |
|---|---:|---:|
| **cards / cardx, weighted** | **99.5%** (530 yes / 15 partial) | **99.9%** (541 / 4) |
| cards ard_*() | 100.0% | 100.0% |
| cardx ard_*() | 100.0% | 100.0% |
| cards post helpers | 100.0% | 100.0% |
| cards code helpers | 100.0% | 100.0% |
| cardx CI helpers | 100.0% | 100.0% |
| cardx model arguments | 100.0% | 100.0% |
| emmeans arguments in emmeans_args (new) | 50.0% (0 / 15) | 86.7% (11 / 4) |
| weight-3 functions only | 100.0% | 100.0% |

2026-11-14 (wider scope; cards 0.9.0, cardx 0.3.4, still the CRAN
versions; broom.helpers 1.23.0, emmeans 2.0.4): the rest of
`broom.helpers::tidy_plus_plus()`'s arguments `ard_regression()` /
`ard_regression_basic()` pass on -- `quiet`, `strict`, `tidy_post_fun`,
`group_by` / `group_labels` (a multinomial model's response levels),
`relabel_poly`, `disambiguate_terms` / `disambiguate_sep`,
`model_matrix_attr`, `instrumental_suffix`: 10 more arguments of each
(left out on 2026-11-08 as rarely changed; still left out: `keep_model`,
a model column the ARD cannot hold, and `model` / `tidy_fun`, which cardx
writes itself).  And the 4 emmeans arguments left partial on 2026-11-13
(`cov.reduce`, `cov.keep`, `tran`, `nesting`) are judged.

| Scope (2026-11-14, wider) | 2026-11-14 before | 2026-11-14 after |
|---|---:|---:|
| **cards / cardx, weighted** | **99.5%** (541 yes / 24 partial) | **100.0%** (565 / 0) |
| cards ard_*() | 100.0% | 100.0% |
| cardx ard_*() | 99.3% (294 / 20) | 100.0% (314 / 0) |
| cards post helpers | 100.0% | 100.0% |
| cards code helpers | 100.0% | 100.0% |
| cardx CI helpers | 100.0% | 100.0% |
| cardx model arguments | 100.0% | 100.0% |
| emmeans arguments in emmeans_args | 86.7% (11 / 4) | 100.0% (15 / 0) |
| weight-3 functions only | 99.7% | 100.0% |

2026-11-15 (the same scope; cards 0.9.0, cardx 0.3.4, still the CRAN
versions): **100.0% before and after (565 yes / 0 partial)**.  Every
argument in scope was already described and judged, so the run adds a check
of the row's own columns rather than arguments: a `by`, `variables` or
`strata` cell that lists its columns with commas or spaces
(`PARAM, tox_dir, BTOXGRL`) instead of `|` is now an error when the
definition is read.  Before, it was written into the call as it was, and
the call gave the other columns to other arguments by their position (see
"Added 2026-11-15").

2026-11-16 (the same scope; cards 0.9.0, cardx 0.3.4, still the CRAN
versions; broom.helpers 1.23.0, emmeans 2.0.4): **100.0% before and after
(565 yes / 0 partial)**.  The run adds two checks of the scale a model
row's estimates are on, judged by the model the row fits (see "Added
2026-11-16"): `exponentiate = TRUE` on a model with no ratios (a linear
model, a glm with no family or an identity / probit link), and an LS means
row of a logistic or count model with no `response_type =
"dichotomous"`, whose estimates are log odds.  Both gave wrong numbers with
no warning.

2026-11-17 (the same scope; cards 0.9.0, cardx 0.3.4, still the CRAN
versions): **100.0% before and after (565 yes / 0 partial)**, with a
correction.  `ard_categorical_ci(strata =, weights =, max.iterations =)`
were counted yes, but a stratified Wilson row could not give numbers from
an ADaM stratum: cardx needs the stratum as a factor, ADaM's columns are
text, and cardx kept the error in the ARD, so the cells came out empty
unless a code list made the column a factor.  The run makes the generated
code give the stratum as a factor and adds checks of the settings that
fail or are dropped (see "Added 2026-11-17").

2026-11-18 (the same scope; cards 0.9.0, cardx 0.3.4, broom.helpers
1.23.0, emmeans 2.0.4, still the CRAN versions): **100.0% before and after
(565 yes / 0 partial)**.  Nothing in area A was left to add, so the run
went to rtfreporter (area C, below).

2026-11-19 (wider scope; cards 0.9.0, cardx 0.3.4, broom.helpers 1.23.0,
still the CRAN versions; nlme 3.1): nlme's two models a regression row
writes in `x` -- `nlme::gls()` (repeated measures with an unstructured
covariance, as SAS PROC MIXED's REPEATED fits them) and `nlme::lme()` (a
random intercept or slope) -- are 14 more arguments of 2 functions, weight
1 each (by design left out: `subset`, `na.action`).

| Scope (2026-11-19, wider) | 2026-11-19 before | 2026-11-19 after |
|---|---:|---:|
| **cards / cardx, weighted** | **99.5%** (565 yes / 14 partial) | **100.0%** (579 / 0) |
| cards ard_*() | 100.0% | 100.0% |
| cardx ard_*() | 100.0% | 100.0% |
| cards post helpers | 100.0% | 100.0% |
| cards code helpers | 100.0% | 100.0% |
| cardx CI helpers | 100.0% | 100.0% |
| cardx model arguments | 95.8% (78 / 14) | 100.0% (92 / 0) |
| emmeans arguments in emmeans_args | 100.0% | 100.0% |
| weight-3 functions only | 100.0% | 100.0% |

(2026-11-19 before: this branch before the run (tflspec@next b748d5a
merged) measured by this run's script -- a gls() / lme() call in `x`
reached the model, but its arguments were neither described nor their
names checked: partial.  On the 2026-11-18 scope the run starts and ends
at 100.0%.)

(2026-11-14 before: this branch before the run (tflspec@next 6fa6b81
merged; a tflspec built from it) measured by this run's script on the
wider scope -- the 20 tidy_plus_plus() arguments could be written as R in
`args` and reached it (their names known as its own), but were not
described and their values not judged; emmeans' 4 as on 2026-11-13:
partial.  On the 2026-11-13 scope the run goes from 99.9% to 100.0%.)

(2026-11-13 before: this branch before the run (tflspec@next c4aaa4e
merged) on the wider scope -- `emmeans_args` had to be a list, but its
names reached emmeans() unchecked (emmeans drops one it does not know) and
their values were not judged: partial.  The 4 partial after: `cov.reduce`,
`cov.keep`, `tran` and `nesting` -- their names checked, their R (a
function, a formula, a list of nests) taken as it is.  On the 2026-11-12
scope the run starts and ends at 100.0%.)

(2026-11-12 before: this branch before the run (tflspec@next 7af5a42
merged) on the wider scope -- the two models' arguments could be written
as R in `method.args` and reached the model, but were neither described
nor their names checked: partial.  On the 2026-11-11 scope the run starts
and ends at 100.0%.)

(2026-11-10 before: this branch before the run (tflspec@next f04b06d
merged) on the wider scope -- the 3 arguments could be written as R in
`args` and reached effectsize, but were not described and their values
not judged: partial.  On the 2026-11-09 scope the run starts and ends at
100.0%.)

(2026-11-09 before: this branch before the run (tflspec@next 0890a63
merged) on the wider scope -- the 14 arguments could be written as R in
`args` and reached their function, but were not described and their
values not judged: partial.  On the 2026-11-08 scope the run starts and
ends at 100.0%.)

(2026-11-08 before: tflspec@next 8a948f7 on the wider scope -- the 24
arguments could be written as R in `args` and reached tidy_plus_plus(),
but were not described and their values not judged: partial.  On the
2026-11-07 scope the run starts and ends at 100.0%.)

(2026-11-07 before: this branch before the run (tflspec@next d237a12
merged), measured by this run's script: `mmrm(covariance =, weights =)`
taken as R; glm.nb()'s arguments reached the model unchecked (its `...`
were not known to go to `glm.control()`), survreg()'s names were checked
but not described: partial.  On the 2026-11-06 scope the run goes from
99.8% to 100.0%.)

(2026-11-06 before: tflspec@next d220f07 on the wider scope -- a model's
argument could be written as R in `method.args` and reached the model, but
was neither described nor its name checked: partial.  On the 2026-11-05
scope the run starts and ends at 100.0%.)

(2026-11-01 before: the tflspec of this branch before the run, on the wider
scope -- the 17 newly catalogued passed-on arguments could be written as R
in `args` and reached their function, but were not described and their
values not judged: partial.  On the 2026-10-31 scope the run starts and
ends at 100.0%.)

Earlier runs, on their scope:

| Scope | 2026-10-29 before | 2026-10-29 after | 2026-10-30 before (wider scope) | 2026-10-30 after | 2026-10-31 before (+ update_ard_fmt_fun) | 2026-10-31 after |
|---|---:|---:|---:|---:|---:|---:|
| **cards / cardx, weighted** | **75.9%** (153 yes / 155 partial) | **99.3%** (304 / 4) | **93.0%** (304 / 59) | **99.3%** (359 / 4) | **99.0%** (362 / 6) | **100.0%** (368 / 0) |
| cards ard_*() | 79.9% | 99.4% | 99.4% | 99.4% | 99.4% | 100.0% |
| cardx ard_*() | 76.0% | 99.8% | 89.3% | 99.8% | 99.8% | 100.0% |
| cards post helpers | 63.9% | 96.1% | 96.1% | 96.1% | 94.2% | 100.0% |
| weight-3 functions only | 75.1% | 99.6% | 93.1% | 99.6% | 99.6% | 100.0% |

(2026-10-30 before: the tflspec of `next` measured on the wider scope -- a
passed-on argument could be written as R in `args` and reached the
function, but the catalog did not describe it and its value was not
judged: partial.  2026-10-31 before: the same, with
`update_ard_fmt_fun()` in the `post` scope -- written as R in `post`, its
names checked, its values not judged.)

### Added 2026-11-19

* **nlme's models in a regression row's `x`** (new `R/ard_nlme_args.R`,
  catalogue rows in `inst/ard/model_args.csv`): `x = nlme::gls(AVAL ~
  TRTA * AVISIT, data = data, correlation = corSymm(form = ~ AVISITN |
  USUBJID), weights = varIdent(form = ~ 1 | AVISIT))` and `x =
  nlme::lme(..., random = ~ 1 | USUBJID)`.  Their arguments are described
  (`tfl_ard_model_args("gls", "nlme")`) and judged by four new kinds:
  `twosided` (the model), `corstruct`, `varfunc` and `random`.  A name
  gls() / lme() do not have (`corelation =`) is said; the program would
  stop on it.
* **A silent error is caught: `corSymm(form = ~ 1 | USUBJID)`** (and
  `corAR1()` / `corARMA()` the same way).  With `~ 1`, nlme takes the visit
  from the order of the records, so after a subject's missed visit each
  later visit is paired with the wrong one, with no warning.  Seen with nlme
  3.1: one missed visit in a third of the subjects moved a treatment
  estimate from -0.71 (`~ VIS | ID`) to -0.59 (`~ 1 | ID`).  The check asks
  for the visit number (`~ AVISITN | USUBJID`).  Also said: the visit's
  text (`~ AVISIT | USUBJID`: nlme stops), a correlation with no subject
  after `|` or no `form` (the whole data one subject's series), and
  lme()'s `random` without the subject (lme() stops).
* **`method = "gls"` / `"lme"` is told to use `x`**: cardx fits
  `method(formula = , data = )`, and these models take `model =` /
  `fixed =`, so the program would stop.
* **The table such a row gives is said**: broom.helpers 1.23.0 cannot read
  gls()'s or lme()'s variables (their `model.frame()` fails), so cardx
  gives the coefficients by term (`TRTAXanomeline High Dose`), with no
  reference row, and stops on `add_pairwise_contrasts = TRUE`.  Every gls()
  / lme() regression row gets a warning that points to mmrm for LS means;
  `add_pairwise_contrasts = TRUE` gets a second one.  That is why both
  models are weight 1: a coefficient table, not a study's LS means.  On
  cards' ADLB the row's estimates are gls()'s own.

### Added 2026-11-17

* **A stratified Wilson CI of a proportion works through a SPEC** (a
  response rate over the randomisation strata: `method = proportion_ci`
  with `args: method = "strat_wilson"` or `"strat_wilsoncc"` and a column
  in `strata`; new `R/ard_strat_ci.R`).  cardx 0.3.4's
  `proportion_ci_strat_wilson()` stops on a stratum that is not a factor
  ("The `strata` argument must be class <factor>"), and cardx keeps that
  error in the ARD.  ADaM's stratum columns (STRAT1R, AGEGR1 ...) are text,
  so the cells came out empty.  The generated code now makes the row's own
  data first:

  ```r
  ard_a_data <- mutate(adsl_sub, AGEGR1 = as.factor(AGEGR1))
  ard_a <- ard_a_data |>
    cardx::ard_categorical_ci(by = TRT01A, variables = SEX,
                              strata = AGEGR1, method = "strat_wilson") |> ...
  ```

  `as.factor()` keeps a factor (a code list's, with its order) as it is.
  On cards' ADSL the row gives 61.6% (52.1%, 72.0%) for the placebo arm's
  women, the same as cardx called by hand on a factor.
* **The stratum's settings that fail or are dropped are warnings** when
  the definition is read (`.strat_ci_problems()`):
  * `strata` with any other method, the default `"waldcc"` included:
    cardx passes the name on unevaluated and the analysis fails ("object
    'AGEGR1' not found");
  * `weights` / `max.iterations` with any other method: dropped with no
    warning;
  * a stratified method with no stratum, or with two columns (cardx stops:
    "must be length 1"); the warning says to make one column with
    `interaction()` in the row's `derive`.
* **The weights' count is judged by the stratum's code list** when the code
  is written (`.check_strat_weights()`, a warning).  cardx recycles weights
  of the wrong length: R's warning is kept in the ARD and the limits are
  wrong.  On cards' ADSL, two weights for three age groups gave a lower
  limit of 77.6% for a proportion of 61.6%.
* The catalog's hints of `strata`, `weights` and `max.iterations` say so:
  one stratum column, made a factor; the weights in the order of the
  stratum's levels (its code list's, or sorted); dropped by other methods.

### Added 2026-11-16

* **`exponentiate = TRUE` is judged by the model** (a warning when the
  spec is read: `.exponentiate_problems()`, `R/ard_model_scale.R`).  exp()
  of a model's estimates is a ratio only on a log, logit or complementary
  log-log scale.  Seen with cardx 0.3.4 and broom.helpers 1.23.0 on cards'
  ADSL:
  * a glm with no family (gaussian) gave exp() of the differences of mean
    age (0.437 for a difference of -0.83 years), and one with `binomial(link
    = "identity")` or `"probit"` exp() of risk differences or probits,
    with no warning;
  * an lm() row is stopped by broom.helpers, and cardx keeps the error in
    the ARD: the cells come out empty; survreg()'s tidier does the same.

  The model is the one `method` / `package` names, with its family or
  link from `method.args`, or the call in `x`.  A family held in an object
  of the program, a model by a name, or a study's own tidier is not
  judged.  `glm.nb(link = sqrt)` and `polr(method = "probit")` are said
  too.  The catalog's hint for `exponentiate` says so.
* **An LS means row of a logistic model must say `response_type =
  "dichotomous"`** (a warning: `.emmeans_scale_problems()`).  cardx's
  `ard_emmeans_emmeans()` / `ard_emmeans_contrast()` (the keywords
  `lsmeans` / `lsmeans_diff`) regrid emmeans' estimates to the response
  only when `response_type = "dichotomous"`; at the default
  (`"continuous"`) a logistic model's LS means are each arm's log odds
  (0.47 for a proportion of 61.6%) and the differences are differences of
  log odds.  A glm, geeglm or glm.nb row with a link other than the
  identity and no `"dichotomous"` is now said.  The catalog's hint for
  `response_type` says so.

### Added 2026-11-15

* **A `by` / `variables` / `strata` cell lists its columns with `|`** (an
  error when the definition is read: `.ard_column_list_problems()`,
  `R/ard_spec.R`).  Each piece between the `|`s is written into the call
  as it is, so a cell `PARAM, tox_dir, BTOXGRL` gave
  `ard_tabulate(by = PARAM, tox_dir, BTOXGRL, variables = ...)`.  R then
  passes `tox_dir` to `ard_tabulate()`'s next argument by position, which is
  `strata`, so the counts change with no error.  A cell with spaces
  (`TRTA AESEV`, or a line break typed in a cell) gave a program that does
  not parse.  The error names the cell and the fix (`PARAM | tox_dir |
  BTOXGRL`).  A piece that is one R expression still passes: a selector
  (`starts_with("LB")`, `where(is.factor)`), a vector (`c(A, B)`), `-USUBJID`.
* **A lab shift table by direction, through a SPEC** (weight 3: lab
  shift).  ADaM keeps the grade toward low and toward high apart
  (`ATOXGRL` / `BTOXGRL`, `ATOXGRH` / `BTOXGRH`).  The ARD definition can
  already write such a table:
  * its `analysis_data` makes the records of each direction, with a
    direction column (`where = !is.na(BTOXGRL)`, `derive = tox_dir = "Low"`);
  * one categorical analysis for each direction, `by = PARAM | tox_dir |
    BTOXGRL`.

  The content's `normalize_ard(combine = list(worst_gr = c("ATOXGRL",
  "ATOXGRH"), base_gr = c("BTOXGRL", "BTOXGRH")))` (rtfreporter#1081, area
  C) then reads the two directions' variables as one row variable and one
  column key.  A test builds the ARD from the definition on fictional
  records, runs the generated content and checks every count against the
  records.

### Added 2026-11-14

* **emmeans' `cov.reduce`, `cov.keep`, `tran` and `nesting` are judged**
  (`R/ard_emmeans_args.R`; catalog kinds `reducer`, `keep`, `tran`,
  `nesting` in `inst/ard/model_args.csv`), in a regression row's
  `emmeans_args = list(...)`:
  * `cov.reduce`: a function not in quotes (`median`, `function(x) ...`,
    `stats::median`), TRUE / FALSE, a two-sided formula (`BASE ~ TRT01P`)
    or a list of functions / formulas by covariate.  `"median"` in quotes,
    a number or a one-sided formula stops `ref_grid()` ("Invalid
    'cov.reduce' argument") -- the ARD keeps the error, the cells are empty.
  * `cov.keep`: names in quotes or a whole number.
  * `tran`: a name the installed emmeans knows (read from its
    `.make.link()`: log, logit, sqrt, log10, log2, log1p, inverse ...) or
    `make.tran(...)`.  emmeans takes **any other name as the identity
    without a word**: reproduced on R's mtcars and in a test on cards'
    ADSL -- `tran = "logg", type = "response"` on a response made log
    beforehand gave the arms' differences on the log scale instead of
    their ratios.
  * `nesting`: `"SITEID %in% COUNTRY"` (several separated by commas) or a
    list; a number or TRUE stops emmeans.
  A test compares a row with `tran = "log", type = "response"` with
  cardx's call written by hand and with `emmeans()` itself.
* **tidy_plus_plus()'s other arguments** (`inst/ard/passed_args.csv`, 10
  rows for each regression function): `quiet`, `strict`, `relabel_poly`,
  `disambiguate_terms`, `model_matrix_attr` (TRUE / FALSE),
  `disambiguate_sep`, `instrumental_suffix` (text), `tidy_post_fun` (a
  function), `group_by` (columns of the tidied table, `auto_group_by()` or
  NULL: a new code shape, `select`) and `group_labels` (labels by name).
* Looked at but not added: **a proportional odds model's `p.values = TRUE`**
  (broom's `tidy.polr()`).  Inside cardx it never gives broom's p-values:
  `tidy.polr()` refits the model with `MASS::dropterm()` for its LR
  tests, which cannot find cardx's model data, so broom.helpers falls back
  to `parameters` and its Wald p-values (cards' ADSL, `AGEGR1 ~ SEX`: 0.4815
  through cardx, broom's LR 0.480 directly); with a 3-level factor broom
  gives none at all.  A row that wants polr's p-values writes `tidy_fun =
  broom.helpers::tidy_parameters` (Wald) -- gap 8.  `p.values` stays
  uncatalogued, so it is said for a model whose tidier does not take it
  (an lm).

### Added 2026-11-13

* **`emmeans_args = list(...)` is judged** (`R/ard_emmeans_args.R`): a
  regression row's pairwise contrasts (`add_pairwise_contrasts = TRUE`)
  are `emmeans::emmeans(object = <model>, specs = <term>, <emmeans_args>)`
  then `pairs()` and `confint(level = conf.level)` (broom.helpers 1.23.0).
  emmeans 2.0.4 gives its `...` to `ref_grid()` and `update()`, which keep
  the names they know (by their beginning) and drop the rest without a
  word: `wieghts = "proportional"` gave the equal-weights LS means
  (reproduced on R's mtcars: an LS mean of 19.88, the equal weights', instead of 22.26).
  Now said when the spec is read:
  * a name neither `emmeans()`, `ref_grid()`, `update()`'s options nor a
    model method of the installed emmeans (`mode`, `vcov.`, `lmer.df` ...)
    takes;
  * `object` / `specs` (tidy_plus_plus() replaces them), `adjust` (pairs()
    is called with Tukey or `contrasts_adjust`: verified, the emmeans
    option is overridden) and `level` / `alpha` (confint() is called with
    `conf.level`: verified);
  * `emmeans_args` without `add_pairwise_contrasts = TRUE` (emmeans() is
    never called);
  * values the catalog describes (`inst/ard/model_args.csv`, fn
    `emmeans::emmeans`): `weights` (equal, proportional -- SAS's OM --,
    outer, cells, flat, or numbers), `type`, `regrid` (response: a
    logistic model's differences of proportions), `at` (a list), `df`
    (above 0), `nuisance`, `non.nuisance`, `wt.nuis`, `offset`, `by`,
    `mode`, `bias.adjust`, `sigma`.
  `tfl_ard_model_args("emmeans", "emmeans")` lists them for a GUI.  A
  test builds a logistic row with `regrid = "response", weights =
  "proportional"`, compares it with cardx's call written by hand and with
  `emmeans()` itself, and shows the equal-weights result differs.
* **MMRM's `cov_struct()`: its other names** (gap 5): `group` is a column
  in quotes (`group = "TRTA"`: a covariance by arm; `group = TRTA` would
  stop mmrm), `heterogeneous` TRUE / FALSE, and a name `cov_struct()` does
  not have (`groups =`) is said -- mmrm would stop on it.
* Looked at but not added: emmeans arguments for `ard_emmeans_emmeans()` /
  `ard_emmeans_contrast()` -- cardx 0.3.4 checks their `...` (it stops on
  any name) and calls `emmeans::emmeans()` itself, so an LS means row
  cannot set `weights`; the regression row's pairwise contrasts can.

### Added 2026-11-12

* **A GEE model, `geepack::geeglm()`**, through `method = "geeglm",
  package = "geepack"` and `method.args = list(family = binomial, id =
  factor(USUBJID), corstr = "exchangeable")` (or a call in `x`): the
  responder analysis over visits that some efficacy tables give with
  `exponentiate = TRUE` (odds ratios with robust, sandwich intervals).
  `inst/ard/model_args.csv` describes `family`, `id`, `waves`, `corstr`
  (independence, exchangeable, ar1, unstructured ...), `std.err` (san.se,
  jack, j1s, fij), `scale.fix`, `scale.value`, `weights`, `offset`,
  `contrasts`, and the `maxit`, `epsilon` and `trace` that its `...` give
  both `glm.control()` and `geese.control()`.  Names and values are
  judged.  Two mistakes are now reported when the spec is read:
  * no `id`: geeglm() stops ("id variable not found");
  * **`id = USUBJID`**: geeglm() finds its clusters where `as.numeric(id)`
    changes.  ADaM's USUBJID is text, so the whole data is one cluster.
    The program runs, with only a warning that cardx keeps in the ARD, and
    the standard errors and p-values are wrong (a p-value of 0 on cards'
    ADLB, against 0.099 with `id = factor(USUBJID)`).  The warning says to
    write `id = factor(USUBJID)`.
* **A proportional odds model, `MASS::polr()`**, through `method =
  "polr", package = "MASS"`: an ordinal scale's odds ratios.  The catalog
  describes `method` (logistic, probit, loglog, cloglog, cauchit),
  `Hess`, `weights`, `contrasts` and `control`.  `control` is the only
  name polr()'s `...` may carry to `optim()`: polr() gives optim() its
  `par`, `fn`, `gr`, `method` and `hessian` itself, and a second one
  stops it.  broom's `tidy.polr(p.values = TRUE)` is passed on as before
  and is known.
* The tests run both: a GEE row and a polr row give the same ARD as
  cardx's call written by hand, and the GEE odds ratios are those of
  `geeglm()` fitted directly.
* geepack joins Suggests (for the tests and the example of
  `tfl_ard_model_args("geeglm", "geepack")`); MASS ships with R.

### Added 2026-11-11

* **A name a function drops is said.**  Some functions take `...` and do
  nothing with them -- neither pass them on nor check them: cardx 0.3.4's
  `ard_survival_survfit()` (its data.frame method), `ard_tabulate_max()`
  and `ard_aod_wald_test()`, and cards 0.9.0's `ard_tabulate_value()`.  A
  name they do not have was ignored without a word: `conf.type =
  "log-log"` written beside `times` (not in `method.args`) left the
  Kaplan-Meier intervals "log"; `denominater = ADSL` in an AE by maximum
  severity row left the default denominator.  It is now a warning when
  the spec is read.  Which functions drop their `...` is read from the
  installed code, as for the ones that check them.
* **A model's argument beside the function's own points to
  `method.args`.**  When the misplaced name is an argument of the model
  the row fits (`conf.type` of `survival::survfit()`, `family` of
  `stats::glm()` beside `ard_regression(method = "glm")`), the warning
  says to write it in `method.args = list(conf.type = ...)`.  The same
  hint is added to the warnings for a name `tidy_plus_plus()` and broom's
  tidier do not have, and for a name a function that checks its `...`
  does not have (`ard_stats_anova()`, `ard_emmeans_*()`).
* **Gap 4: the CMH test's passed-on names.**  cardx lists the row's `...`
  for `mantelhaen.test()` and fills only the names the row leaves out with
  the test's defaults, so no name reaches the call twice.  A test now
  checks that and compares `correct = FALSE` with
  `stats::mantelhaen.test()`.
* Looked at, not added: `ard_stats_aov()` passes `...` to `stats::aov()`,
  but its table is the sequential (type I) sums of squares, which
  `contrasts =` does not change, and `weights =` stops in cardx's call
  ("..1 used in an incorrect context").  Use `ard_car_anova()` with a
  weighted model in `x`.  `ard_stats_anova()` checks its `...` (it stops
  on any), so `anova(test = "Chisq")` cannot be passed on; its `method`
  chooses the test.

### Added 2026-11-10

* **Cohen's d / Hedges' g against a reference level**:
  `ard_effectsize_cohens_d(reference = "Placebo")` and `hedges_g()`'s --
  the difference is the other level minus the reference (by default the
  first level minus the second); `cohens_d(adjust = TRUE)` gives the
  small-sample (Hedges) correction.  A test compares the row's estimate
  with `effectsize::cohens_d(reference =)` and `hedges_g()`.
* **A name cardx writes itself is said** (all passed-on calls): cardx
  writes some of the arguments of the call that takes `...`
  (`paired = TRUE` of `ard_stats_paired_t_test()`, `paired` and `ci` of
  the effect sizes, `na.rm = TRUE` of `ard_smd_smd()`).  The same name in
  `args` reaches that call twice, and R stops ("formal argument matched by
  multiple actual arguments"); cardx keeps the error in the ARD and the
  table's cells are empty.  The names are read from the installed cardx's
  code.  A test checks that the catalog offers none of them, and so
  `ard_smd_smd(na.rm =)` left it.
* **Names passed on to effectsize and smd are checked** (gap 4):
  effectsize's `cohens_d()` / `hedges_g()` drop a name they do not have
  (`pooled_SD = FALSE` left the pooled SD without a word); `smd::smd()`
  has no `...` and stops on one.

### Added 2026-11-09

* **The Hodges-Lehmann estimate** (`ard_stats_wilcox_test()`,
  `ard_stats_paired_wilcox_test()`, `ard_stats_wilcox_test_onesample()`
  with `conf.int = TRUE`): the location shift (median difference) and its
  interval besides the p-value; `digits.rank` (above 0) makes values equal
  but for floating point ties.  A test compares the row's estimate and
  lower limit with `stats::wilcox.test(conf.int = TRUE)`.
* **The CMH common odds ratio's level** (`ard_stats_mantelhaen_test(conf.level
  =)`, between 0 and 1); a test compares the 90% limits with
  `stats::mantelhaen.test()`.
* **Fisher's options**: `conf.int` (the conditional odds ratio),
  `or` (the null odds ratio, above 0), `workspace` (a whole number, 1 or
  more: a grade by arm table that stops with FEXACT error 7 needs
  `workspace = 2e7`), `hybrid`.  `B` (fisher.test() and chisq.test()) is
  1 or more.
* **A robust ANCOVA** (`ard_car_anova(white.adjust =)`, car's
  Anova.lm(): FALSE, TRUE or one of `"hc3"`, `"hc0"` ... `"hc4"` -- the
  heteroscedasticity-consistent covariance the covariate-adjustment
  guidances suggest), `singular.ok`, and a GLM's F test's
  `error.estimate`.  A test compares the treatment p-value with
  `car::Anova(type = "III", white.adjust = "hc3")` and with the
  model-based one (they differ).  A choice that is TRUE / FALSE is judged
  as written (`white.adjust = TRUE`).
* **A catalogued name car's method of the model does not have is said**
  (gap 4): `white.adjust =` with `x = glm(...)` (Anova.glm() would ignore
  it: no robust covariance), `test.statistic =` with `x = lm(...)`.  Before,
  a name the catalog described was taken whatever the model.

### Added 2026-11-08

* **The pairwise comparisons of a model's arms** (`ard_regression()`'s
  `add_pairwise_contrasts = TRUE`, by emmeans): each arm against each
  other in one row -- `pairwise_variables` (the terms compared),
  `pairwise_reverse` (Drug A / Placebo or the other way round),
  `keep_model_terms`, `contrasts_adjust` (one of emmeans' adjustments:
  `none`, `tukey`, `bonferroni`, `holm`, `sidak`, `dunnettx`, `mvt` ...; a
  value not one of them is said) and `emmeans_args` (a list:
  `list(type = "response")`).  A test builds an ANCOVA row's contrasts
  and compares them with the arms' mean differences and the model's own
  t test; `pairwise_reverse = FALSE` turns each sign.
* **The reference rows and labels**: `no_reference_row` (columns),
  `add_estimate_to_reference_rows` (a hazard ratio of 1.00 for placebo),
  `variable_labels` (a list or formula), `term_labels` (labels by name:
  `c(SEXM = "Male")`; a vector with no names is said),
  `categorical_terms_pattern` (`"{level} vs {reference_level}"`),
  `interaction_sep`.  `ard_regression_basic()` the same, with its own
  default (`add_estimate_to_reference_rows = FALSE`).
* **A name passed on to `tidy_plus_plus()` is looked for in it and in
  broom's `tidy()` method of the model** (gap 4): `exponentaite = TRUE`
  reached broom's `tidy.coxph()` / `tidy.glm()`, whose `...` is ignored --
  the table showed log hazard (odds) ratios without a word.  The model is
  the one `method` / `package` name or the call `x` writes (`lm`, `glm`,
  `coxph`, `glm.nb` (`tidy.negbin()`), `survreg`, `mmrm` ...).  A name R
  matches by its beginning (`exponent =`) is tidy_plus_plus()'s; a study's
  own tidier (`tidy_fun =`), a model by a name (`x = fit`) or one broom has
  no method for is not judged.
* rtfreporter's new `plan_paginate_rows(na_label =)` (the name of a page
  whose BY value is blank, rtfreporter@next 29e1c24) has a schema entry
  (type, label, help); it was passed on by its formals before.

### Added 2026-11-07

* **MMRM's covariance structure judged** (`mmrm(covariance =)`, kind
  `covariance`): `method.args = list(covariance = cov_struct("toep", visits
  = "AVISIT", subject = "USUBJID"))` or `~ ar1(AVISIT | USUBJID)`, for a
  formula without a structure.  A type mmrm does not have (`"un"`, `~
  un(...)`: its `cov_types()` of the installed mmrm), `visits = AVISIT`
  not in quotes, a missing `subject`, or text (`covariance = "us"`) is a
  warning when the spec is read.
* **mmrm(weights =) judged** (kind `vector`): a vector as long as the
  data (`data$WTS`) or the program's name; a column's name in quotes
  (`weights = "WTS"`) is said -- mmrm() does not look a column up.
* **A negative binomial rate model** (`MASS::glm.nb()`: exacerbations,
  relapses, recurrent events -- PROC GENMOD's DIST=NEGBIN): `method =
  "glm.nb", package = "MASS"` in `regression` / `lsmeans` / `lsmeans_diff`
  rows, or `x = MASS::glm.nb(...)`.  Its `link` (kind `link`: `log`,
  `sqrt`, `identity`, a name or text; `link = logit` is said),
  `init.theta` (above 0), `weights`, `contrasts` and glm.control()'s
  `maxit` / `epsilon` / `trace` (its `...` go there: a name neither has is
  said, as `lnik =`).  A test builds the rate ratios from a row and
  compares them with `cardx::ard_regression(method = "glm.nb", ...)`
  called by hand.
* **A parametric survival model** (`survival::survreg()`): `dist` (one of
  weibull, exponential, lognormal, loglogistic ...), `scale` (0 or more),
  `robust`, `cluster`, `weights`, `parms`, and survreg.control()'s
  `maxiter`, `rel.tolerance`, `outer.max`, `debug`.
* A model number with a floor is judged: `init.theta = 0`, `scale = -1`,
  `maxit = 0`.
* `tfl_ard_model_args("glm.nb", "MASS")` / `("survreg", "survival")` list
  them for a GUI.

### Added 2026-11-06

* **The arguments of the model cardx fits** (`inst/ard/model_args.csv`, 41
  arguments of 5 model functions, `tfl_ard_model_args()`): the
  Kaplan-Meier interval (`km`: `method.args = list(conf.type = "log-log")`,
  SAS PROC LIFETEST's; `conf.int`, `conf.lower`, `stype`, `ctype`,
  `start.time`, `robust`, `cluster` ...), a Cox model's ties (`regression`
  with `method = "coxph"`: `method.args = list(ties = "breslow")`, PROC
  PHREG's; `robust`, `cluster`, `iter.max` ...), a logistic or Poisson
  model's `family` / `offset` (`glm`), an ANCOVA's `weights` / `contrasts`
  (`lm`), and MMRM's degrees of freedom (`lsmeans` / `lsmeans_diff` with
  `method = "mmrm", package = "mmrm"`: `method.args = list(method =
  "Kenward-Roger")`, PROC MIXED's DDFM=KR; `reml`, `vcov`).
* `tfl_ard_spec()` looks for each name in the installed model function
  and where its `...` go (`survfitKM()`, `coxph.control()`,
  `glm.control()`, `mmrm_control()`): `conf.tpye =`, `tise =`, `metod =`
  would stop the program, `wieghts =` would be ignored by `lm()` -- each
  is said when the spec is read, as a warning.  The model is the one
  `method` / `package` name (`"glm"` with the default package is
  `stats::glm`), or survival::survfit() for `km`; a study's own model
  function, or one whose `...` take anything, is not judged.  `formula =`
  / `data =` in `method.args` are cardx's own (the program would stop).
* Their values are judged by kind: one of the choices (`conf.type =
  "loglog"`, `ties = "breslov"`, `method = "KR"`), a number (`conf.int =
  95` is between 0 and 1), TRUE / FALSE, a column not in quotes
  (`cluster = "SITEID"` would stop `coxph()`), a family (`family = 1`).
* The same for a model's call written in `x`: `km_diff`'s `x =
  survival::survfit(..., conf.type = "log-log")`, `wald`'s `x = glm(...,
  fmaily = binomial)`; and in a `custom` row's cardx call.
* A test builds a `km` row with the log-log interval and compares it with
  `cardx::ard_survival_survfit(method.args = list(conf.type = "log-log"))`
  called by hand and with `survival::survfit()`'s own limits.

### Added 2026-11-05

* Three method keywords for the functions that run other analyses (the
  rows whose `parent` names this one), each its function by another name
  -- the same code:
  * `stack` -- `cards::ard_stack()`: several analyses on the same data and
    `by` (a demographics table's summaries and counts; `overall = TRUE` for
    its Total column);
  * `subgroups` -- `cards::ard_strata()`: an analysis within each level of
    `strata` (a response rate's difference in each subgroup of a forest
    plot's table);
  * `pairwise` -- `cards::ard_pairwise()`: an analysis for each pair of the
    levels of the one column in `variables`, `include = "Placebo"` for each
    arm against placebo.
  Every check of a parent row (one analysis inside `subgroups` /
  `pairwise`, ONE column for `pairwise`, no `overall` on `subgroups`) and
  the ARS's flattening take the keyword as the function.  A test writes
  the three by keyword and by function (the same code), builds the ARD and
  compares the `pairwise` p-values with `cards::ard_pairwise(include =
  "Placebo")` called by hand.
* **A `custom` row's calls by a plain name are judged too** (gap 3): after
  `library(cards)`, `ard_tabulate(data, denominatr = population)` is
  `cards::ard_tabulate()`'s call and said as one -- any function cards or
  cardx defines and exports (cards' first; not the tidyselect helpers they
  re-export), unless the code binds the name itself (`ard_tabulate <-
  ...`, a function's argument, a loop's variable).
* **A name `ard_car_anova()` passes on is looked for in `car::Anova()`'s
  method of the model** (gap 4): `x = lm(...), tpye = "III"` reaches
  `car:::Anova.lm()`, whose `...` takes nothing else -- the typo gave type
  II silently.  A name R matches by its beginning (`typ =` is `type =`)
  is the argument's.  The model is the call `x` writes (`lm`, `glm`, `coxph`,
  `stats::aov` ...; a name, `x = fit`, or a model car has no method for is
  not judged).

### Added 2026-11-04

* Eleven method keywords, each its function by another name (the same code;
  a row naming the function is the keyword's, in the ARS too):
  * `records` -- `cards::ard_tabulate_rows()`: the number of records (not
    subjects) in each `by` group, e.g. the number of adverse events per
    arm; the ARS lays it out as counts (`n`).
  * `labels` -- `cards::ard_attributes()`: the variables' labels.
  * `nested_models` -- `cardx::ard_stats_anova()`: nested models compared
    (`formulas = list(AVALC ~ TRTA + SEX, AVALC ~ TRTA * SEX)`), the
    treatment-by-subgroup interaction test of a forest plot's table; the
    ARS's operation is `p.value`.  A test builds it and compares the
    p-value with `stats::anova()` of the two `lm()` fits.
  * `regression_basic` -- `cardx::ard_regression_basic()`.
  * `cohens_d`, `hedges_g`, `paired_cohens_d`, `paired_hedges_g` --
    `cardx::ard_effectsize_*()`: effect sizes with CI, laid out as a test
    of values (`estimate`, `conf.low`, `conf.high`).
  * `mood` -- `cardx::ard_stats_mood_test()` (`p.value`).
  * `vif` -- `cardx::ard_car_vif()`; `wald` -- `cardx::ard_aod_wald_test()`
    (`p.value`): a model's checks, the model in `args` (`x = lm(...)`).
  * Each has an exact case in `fixtures/ard-cases.R` (the row's ARD against
    the hand-written call).
* **A name passed on through `...` is checked against the function it
  reaches.**  `ard_stats_t_test(var.eqaul = TRUE)` reaches
  `stats::t.test()`, whose default method ignores a name it does not
  have: the typo gave the default silently.  `tfl_ard_spec()` now warns
  when a name is neither the cardx function's, nor the catalog's
  (`passed_args.csv`), nor an argument of the function it is passed to (its
  default and formula methods too).  Only stats and survival functions are
  judged; broom.helpers, car, effectsize and smd pass `...` on again.  This
  closes most of gap 4 below.  The checks of `args` moved from
  `R/ard_spec.R` (1994 lines) to `R/ard_args_check.R`.

### Added 2026-11-03

* Eight method keywords, each its function by another name (the same code;
  a row naming the function is the keyword's, in the ARS too):
  * `hierarchical_count` -- `cards::ard_stack_hierarchical_count()`: the
    number of events (records, not subjects) by SOC / PT, the AE tables'
    "events" column; its denominator is the population unless `args` says
    another (`overall = TRUE` gives the total column);
  * `onesample_ttest` / `onesample_wilcox` --
    `cardx::ard_stats_t_test_onesample()` / `_wilcox_test_onesample()`:
    the change from baseline within each arm, with CI and p-value
    (`mu = 0`);
  * `smd` -- `cardx::ard_smd_smd()`: the standardized mean difference of
    two arms (baseline balance);
  * `poisson` -- `cardx::ard_stats_poisson_test()`: a rate, or two arms'
    rate ratio (variables: the events and the person-time columns);
  * `oneway` -- `cardx::ard_stats_oneway_test()` (Welch's one-way ANOVA) and
    `aov` -- `cardx::ard_stats_aov()` (a model's ANOVA): `formula =` in
    `args`;
  * `mcnemar_long` -- `cardx::ard_stats_mcnemar_test_long()`: McNemar's
    test on long data (a record per subject and visit, `id = USUBJID`), the
    shift tables' test.
  The ARS lays out the one-sample tests as values (estimate, CI,
  p-value), `smd` as a test of values, `mcnemar_long` as a test of counts,
  `hierarchical_count` as counts (`n`).
* A format times a number: `estimate=xx.xx*1000` is
  `cards::label_round(2, scale = 1000)` -- an incidence rate per 1,000
  person-years from cardx's rate per person-year.  The formats check takes
  it (`xx.x*`, `*0` and `xx.x%*100` are refused).
* Fix: the program's `fmt_ard()` keeps a factor statistic as text too
  (`ard_survival_survfit_diff()`'s `reference_level` was given a number
  of decimals: a warning, `stat_fmt` NA).
* Each keyword has an exact case (`tests/testthat/fixtures/ard-cases.R`).

### Added 2026-11-02

* Seven method keywords for the analyses clinical tables use most that had
  none, each its cardx function by another name (the same code; a row
  naming the function is the keyword's, in the ARS too):
  * `regression` -- `cardx::ard_regression()`: a model's estimates with CI,
    a Cox model's hazard ratio or a logistic model's odds ratio
    (`exponentiate = TRUE`);
  * `anova` -- `cardx::ard_car_anova()`: a model's ANOVA table, type II / III
    (`x = lm(CHG ~ TRTA + BASE, data = data), type = "III"`);
  * `kruskal` -- `cardx::ard_stats_kruskal_test()`;
  * `paired_ttest` / `paired_wilcox` -- `cardx::ard_stats_paired_t_test()` /
    `_paired_wilcox_test()` (two visits of each subject, `id = USUBJID`);
  * `mcnemar` -- `cardx::ard_stats_mcnemar_test()`;
  * `km_diff` -- `cardx::ard_survival_survfit_diff()`: the difference in
    Kaplan-Meier survival between arms at times, with CI.
  The ARS lays out `kruskal` as a test of values, `mcnemar` as a test of
  counts, both with `p.value`; the paired tests give `p.value`.
* Fix: a `km_diff` (`cardx::ard_survival_survfit_diff()`) row failed in the
  format step: cardx gives its text statistic `method` a number of
  decimals, which `cards::apply_fmt_fun()` cannot apply.  The program's
  `fmt_ard()` (`inst/helpers/study_helpers.R`) now keeps a text statistic
  as text.
* Each keyword has an exact case (`tests/testthat/fixtures/ard-cases.R`):
  the spec row's ARD against the hand-written cards / cardx call.

### Added 2026-11-01

* More arguments cardx functions pass on through `...`, described in
  `inst/ard/passed_args.csv` and their values judged (17 arguments of 9
  functions):
  * `ard_continuous_ci()`: `alternative` (to `stats::t.test()`), `exact`
    and `correct` (`method = "wilcox.test"`, the median's CI, to
    `stats::wilcox.test()`);
  * `ard_survival_survdiff(timefix =)` (to `survival::survdiff()`);
  * `ard_stats_mood_test(alternative =)` (to `stats::mood.test()`);
  * `ard_smd_smd()`: `gref` (the reference group) and `na.rm` (to
    `smd::smd()`);
  * the effect sizes, `ard_effectsize_cohens_d()` / `_hedges_g()`:
    `pooled_sd`, `mu`, `alternative`; their paired forms `mu`,
    `alternative` (to `effectsize`).
  The tests run them: Mood's one-sided p-value, the SMD's sign with
  `gref = 2L`, Cohen's d with `pooled_sd = FALSE`, the median's CI with
  `exact = FALSE, correct = FALSE` -- each against the function called
  directly.
* A `custom` row's code is no longer taken whole: its calls of cards' and
  cardx's functions written with their package (`cards::ard_tabulate(data,
  denominatr = population)`, `data |> cardx::ard_categorical_ci(method =
  "wilson_cc")`, `cards::ard_summary()` inside `cards::ard_stack()`, a
  `post` helper on a name the code assigns) have their arguments' names
  checked against the function (an `ard_*()` generic's data.frame method)
  and their values judged by the catalog's kinds, a warning of
  `tfl_ard_spec()` as for `args` and `post`.  The rest of the code is the
  program's.
* The measure's scope takes in the helpers the generated code writes and
  cardx's CI helpers (see above): all written by a row's columns except
  `label_round(scale =)` (100 only, by `xx.x%`: partial).

### Added 2026-10-31

* The last values taken as R are judged by their shape:
  * `ard_categorical_ci(weights = )` (the stratified Wilson weights): numbers
    between 0 and 1 that add up to 1, one a stratum (`c(0.5, 0.3, 0.2)`);
  * `ard_pairwise(include = )`: a vector of the levels compared
    (`c("Placebo", "Drug A")`), not a list or a formula;
  * `add_calculated_row(fmt_fun = )`: a whole number of decimals (`2L`), a
    format cards takes (`"xx.x"`, `"xx.x%"`: an `x`, then `x`'s, one point at
    most, `%` only at the end) or a function (`cards::label_round(1)`);
  * `replace_null_statistic(value = )`: one value (`NA`, `0`, `"NE"`).
  A call that makes the value (`rep(0.25, 4L)`) or a name is the program's.
* `update_ard_fmt_fun()` is a described `post` step (`variables`,
  `stat_names`, `fmt_fun`, `filter`): a format for some rows only, e.g. one
  arm's mean with 3 decimals (`filter = group1_level == "Placebo"`).  Its
  format is no longer lost: a `post` step that sets formats now runs after
  the format step (`fmt_ard()`, which gives every statistic its default) and
  the ARD is formatted again, `cards::apply_fmt_fun(replace = TRUE)`.
  The same for `add_calculated_row(stat_name = "se", fmt_fun = 4L)`: `se`
  has a default format, which used to win; its format is now said again
  after the format step (`update_ard_fmt_fun(stat_names = "se", fmt_fun =
  4L)`).
* `?tfl_ard_args` says which shapes a `code` argument's value is checked by.

### Added 2026-10-30

* The arguments a cardx function passes on through `...`, described and
  their values judged (`inst/ard/passed_args.csv`, `tfl_ard_args()`'s new
  `passed_to` column; a company adds rows with
  `options(tflspec.ard_passed_args =)`):
  * `ard_regression()` / `ard_regression_basic()` to
    `broom.helpers::tidy_plus_plus()`: `exponentiate` (hazard, odds and rate
    ratios), `conf.level`, `conf.int`, `intercept`, `add_reference_rows`,
    `add_header_rows`, `add_n`, `show_single_row`, `include`;
  * `ard_car_anova()` to `car::Anova()`: `type` ("II" / "III", or 2 / 3:
    a number among the choices is taken as a number), `test.statistic`;
  * the tests to `stats`: `alternative`, `mu`, `var.equal` (t tests, one-way
    ANOVA), `exact` / `correct` (Wilcoxon, CMH, McNemar, chi-square, the
    test of proportions), `simulate.p.value` / `B` (chi-square, Fisher), `r`
    (Poisson).
* The tests run them: a 2 x 2 chi-square with `correct = FALSE` is
  `chisq.test(correct = FALSE)`'s p-value, and a Cox model's row with
  `exponentiate = TRUE` gives `exp(coef(coxph()))`.

### Where the gaps are

The scope is close to its ceiling; what is left and what is next:

Every argument in scope is described and its value judged (since
2026-11-03).  What is left:

1. (closed 2026-11-03: `label_round(scale =)` is the format `xx.x*1000`.)
2. A `post` step of the study's own or of another package that sets formats
   is not moved: the format step after it gives the defaults.
3. A `custom` row's code: its cards / cardx calls written with the
   package or (since 2026-11-05) by a plain name cards / cardx exports are
   judged; a function bound to another name (`f <- cards::ard_tabulate`)
   is not.
4. A passed-on argument's name is checked (since 2026-11-04) when it
   reaches a stats or survival function, (since 2026-11-05) the
   `car::Anova()` method of a model written in `x` (since 2026-11-09 a
   catalogued name too: `white.adjust =` with a glm) and (since 2026-11-08)
   `broom.helpers::tidy_plus_plus()` with broom's tidier of the model and
   (since 2026-11-10) effectsize's `cohens_d()` / `hedges_g()` and
   `smd::smd()`; since 2026-11-10 a name cardx writes itself in that call
   (`paired =`, `na.rm =`) is said too.  (Closed 2026-11-11:
   `mantelhaen.test()`'s arguments cardx gives as a list fill only what
   the row leaves out, so none reaches the call twice.)  Since 2026-11-11
   a name a function takes in `...` and drops is said too
   (`ard_survival_survfit()`, `ard_tabulate_max()`,
   `ard_tabulate_value()`, `ard_aod_wald_test()`); since 2026-11-13 a
   name in `emmeans_args = list(...)` that emmeans() would drop (and since
   2026-11-14 a `tran` name emmeans would take as the identity).  Since
   2026-11-16 the scale of a model row's estimates is judged by its model:
   `exponentiate = TRUE` on a model with no ratios, and an LS means row of
   a logistic or count model without `response_type = "dichotomous"`.  The catalog
   names the arguments clinical tables use, not every argument of the
   function they reach (`stats::aov()`'s, `car::vif(type =)` -- a method's
   argument, not the generic's -- are not described).
5. (since 2026-11-06) A model's argument is checked for the five model
   functions catalogued (survfit, coxph, glm, lm, mmrm); another model
   (`survival::survreg()`, `MASS::glm.nb()`, a study's own)
   takes its names as written.  (Since 2026-11-07 also `MASS::glm.nb()`
   and `survival::survreg()`, and `mmrm(covariance =, weights =)` are
   judged; since 2026-11-12 also `geepack::geeglm()` and `MASS::polr()`;
   since 2026-11-19 `nlme::gls()` and `nlme::lme()` written in a
   regression row's `x` -- cardx cannot fit them from `method`, and a row
   that tries is told so.)  Left: a study's own model
   (since 2026-11-13 `cov_struct(group =, heterogeneous =)` and its names
   are judged).  A list made by the program
   (`method.args = my_args`) is the program's.
6. Not in scope by design: `rename_ard_groups_shift()` /
   `_reverse()` (the table code reads the by columns in the row's order:
   reorder `by` instead), `bind_ard()` (tflspec #118), the `mock_*()`
   shells.  A denominator of numbers is the denominator column (`86`,
   `c("Drug X" = 86, "Placebo" = 85)`); a data frame written in `args` is
   the program's.
7. (since 2026-11-13) An LS means row (`lsmeans` / `lsmeans_diff`:
   `ard_emmeans_emmeans()` / `ard_emmeans_contrast()`) cannot set
   emmeans' `weights` (SAS's OM): cardx 0.3.4 stops on any name in their
   `...`.  A regression row's pairwise contrasts can (`emmeans_args`); the
   LS means rows need a cardx change first.
8. (since 2026-11-14) A proportional odds model's p-values: `p.values =
   TRUE` (broom's `tidy.polr()`) cannot run its LR tests inside cardx
   (`MASS::dropterm()` cannot refit cardx's model), so broom.helpers falls
   back to `parameters`' Wald p-values with a message.  Write `tidy_fun =
   broom.helpers::tidy_parameters` for Wald p-values on purpose; LR
   p-values need a change in cardx or broom.
9. (since 2026-11-17) The stratified Wilson weights' count is judged only
   when the stratum has a code list (its values are known when the code is
   written); a stratum with no code list is judged by cardx when the
   program runs, which keeps R's recycling warning in the ARD.
10. (since 2026-11-19) gls() / lme() through cardx give a coefficient table
   by term, because broom.helpers cannot read their variables.  LS means
   and pairwise contrasts of such a model need a change in broom.helpers
   (reading a gls / lme model's frame) or cardx first; until then the row
   says so and points to mmrm.


## rtfreporter (table SPEC)

How much of rtfreporter's exported API (rtfreporter@next) a tflspec SPEC
(tflspec@next: the YAML spec's `content:` and `page:`, the sheets' columns
and `content_more` / `page_more`) can write.  The table, one row per
exported function and argument, is `spec-coverage-rtfreporter.csv`
(columns `package`, `function`, `argument`, `covered`, `where`, `note`);
it is made by `dev/spec_coverage.R` from the installed packages' formals
and `inst/spec/schema.yml`.

* **yes**: a SPEC writes it -- a content item the schema checks, a `page:`
  argument the report code passes on (`R/spec_report.R`), or a value
  tflspec fills itself (the pipe, the page's lines, the study's file).
* **partial**: it can be written, but not as the function's own argument
  (`rtf_tables(cell_valign = )` is `plan_style(cell_valign = )`), or a
  content item the schema has no entry for (no check, rank or help).
* **no**: a SPEC cannot write it.
* Notes `[helper]`: options, inspection helpers, code writers, file
  assemblers, the validation kit, `plan_apply()` (`rtf_tables()` takes the
  plan itself), deprecated and superseded arguments, and -- since
  2026-10-31 -- rtfreporter's own deprecated exports
  (`rtfreporter:::.deprecated_exports`: the old border constructors,
  `paginate()`, `assemble_toc()` ..., removed in 0.9.0 and left out of
  rtfreporter's own API measure) -- no SPEC item by design.  `[out of scope]`: `plan_layers()`, designed in another session.

Percentage: yes counts 1, partial 0.5.

| Run        | All arguments | SPEC-relevant (helpers out) | Functions yes / partial / no |
|------------|-------------------|----------------------------------|------------------------------|
| 2026-10-28 before | 41.9% (287 / 30 / 403 of 720) | 47.5% (287 / 30 / 319) | 38 / 7 / 90 |
| 2026-10-28 after  | 43.3% (300 / 24 / 396 of 720) | 49.1% (300 / 24 / 312) | 40 / 6 / 89 |
| 2026-10-29 before | 43.7% (305 / 25 / 397 of 727) | 49.6% (305 / 25 / 310 of 640) | 41 / 6 / 90 |
| 2026-10-29 after  | 43.8% (306 / 25 / 396 of 727) | 49.8% (306 / 25 / 309 of 640) | 41 / 6 / 90 |
| 2026-10-30 before | 43.8% (306 / 25 / 397 of 728) | 49.7% (306 / 25 / 310 of 641) | 41 / 6 / 90 |
| 2026-10-30 after  | 44.3% (310 / 25 / 393 of 728) | 50.3% (310 / 25 / 306 of 641) | 43 / 5 / 89 |
| 2026-10-31 before | 44.3% (310 / 25 / 393 of 728) | 50.3% (310 / 25 / 306 of 641) | 43 / 5 / 89 |
| 2026-10-31 after  | 45.4% (310 / 41 / 377 of 728) | 57.2% (310 / 41 / 227 of 578) | 43 / 5 / 89 |
| 2026-11-01 before | 51.7% (310 / 40 / 288 of 638) | 57.9% (310 / 40 / 220 of 570) | 43 / 5 / 66 |
| 2026-11-01 after  | 49.6% (308 / 17 / 313 of 638) | 58.1% (308 / 17 / 220 of 545) | 43 / 5 / 66 |
| 2026-11-02 before | 51.6% (325 / 19 / 304 of 648) | 58.8% (325 / 19 / 225 of 569) | 41 / 7 / 67 |
| 2026-11-02 after  | 51.8% (326 / 19 / 303 of 648) | 59.2% (326 / 19 / 222 of 567) | 42 / 6 / 67 |
| 2026-11-03 before / after | 51.8% (326 / 19 / 303 of 648) | 59.2% (326 / 19 / 222 of 567) | 42 / 6 / 67 |
| 2026-11-04 before / after | 51.6% (326 / 19 / 305 of 650) | 59.0% (326 / 19 / 224 of 569) | 41 / 7 / 67 |
| 2026-11-05 before / after | 51.6% (326 / 19 / 305 of 650) | 59.0% (326 / 19 / 224 of 569) | 41 / 7 / 67 |
| 2026-11-06 before / after | 51.6% (326 / 19 / 305 of 650) | 59.0% (326 / 19 / 224 of 569) | 41 / 7 / 67 |
| 2026-11-07 before / after | 51.6% (326 / 19 / 305 of 650) | 59.0% (326 / 19 / 224 of 569) | 41 / 7 / 67 |
| 2026-11-08 before / after | 51.7% (327 / 19 / 305 of 651) | 59.0% (327 / 19 / 224 of 570) | 41 / 7 / 67 |
| 2026-11-09 before / after | 51.7% (327 / 19 / 305 of 651) | 59.0% (327 / 19 / 224 of 570) | 41 / 7 / 67 |
| 2026-11-10 before | 51.9% (331 / 20 / 306 of 657) | 59.2% (331 / 20 / 225 of 576) | 40 / 8 / 67 |
| 2026-11-10 after  | 52.1% (332 / 20 / 305 of 657) | 59.4% (332 / 20 / 224 of 576) | 41 / 7 / 67 |
| 2026-11-11 before / after | 52.1% (332 / 20 / 305 of 657) | 59.4% (332 / 20 / 224 of 576) | 41 / 7 / 67 |
| 2026-11-12 before / after | 53.0% (332 / 20 / 293 of 645) | 59.4% (332 / 20 / 224 of 576) | 42 / 6 / 66 |
| 2026-11-13 before / after | 53.2% (332 / 20 / 291 of 643) | 59.4% (332 / 20 / 224 of 576) | 42 / 6 / 66 |
| 2026-11-14 before | 53.2% (332 / 20 / 291 of 643) | 59.4% (332 / 20 / 224 of 576) | 42 / 6 / 66 |
| 2026-11-14 after  | 54.7% (332 / 39 / 272 of 643) | 61.0% (332 / 39 / 205 of 576) | 42 / 7 / 65 |
| 2026-11-15 before | 54.7% (333 / 39 / 272 of 644) | 61.1% (333 / 39 / 205 of 577) | 42 / 7 / 65 |
| 2026-11-15 after  | 59.5% (333 / 100 / 211 of 644) | 66.4% (333 / 100 / 144 of 577) | 42 / 18 / 54 |
| 2026-11-16 before / after | 59.5% (333 / 100 / 211 of 644) | 66.4% (333 / 100 / 144 of 577) | 42 / 18 / 54 |
| 2026-11-17 before / after | 59.5% (333 / 100 / 211 of 644) | 66.4% (333 / 100 / 144 of 577) | 42 / 18 / 54 |
| 2026-11-18 before | 59.5% (333 / 100 / 211 of 644) | 66.4% (333 / 100 / 144 of 577) | 42 / 18 / 54 |
| 2026-11-18 after  | 60.9% (340 / 105 / 199 of 644) | 68.0% (340 / 105 / 132 of 577) | 44 / 19 / 51 |
| 2026-11-19 before / after | 60.9% (340 / 105 / 199 of 644) | 68.0% (340 / 105 / 132 of 577) | 44 / 19 / 51 |

(2026-11-19: rtfreporter@next 7273762 (its change since 6da4572 is the
assembling article -- PDF conversion, bookmarks, an FDA check: no change
in `R/` or `NAMESPACE`) and tflspec@next b748d5a merged.  The run went to
cards / cardx; the table is unchanged.  The SPEC-relevant gaps left
(`stub_cols(layout =, label_span =)`, which `plan_stub()` does not take;
`rtf_section(page =)`) need a change in rtfreporter first.)

(2026-11-18: rtfreporter@next 6da4572 (its changes since 27cb3e4 are
`plan_empty()` on a listing of no records, articles and validation
records: no new exported argument) and tflspec@next 6c5d6d9 merged.  The
gain: the blank-row rules `blank_rows_by_change()` (4 arguments) and
`blank_rows_by_rule()` (3) are schema values of `plan_blanks(where = )`
(no to yes), and the measure now counts `listing_spec(blank_row_first)`
and `set_blank_rows(data, blank_rows, blank_row_first, blank_row_end)` as
said by `plan_blanks()` (no to partial; checked: `plan_blanks(first =
FALSE)` takes away a listing's blank row at the top of the page).)

(2026-11-17: rtfreporter@next 27cb3e4 (its changes since 8e2d5a3 are the
header N read with relabelled column values, validation records, tests
and the README: no new exported argument) and tflspec@next bbd0d57
merged.  The run went to cards / cardx; the table is unchanged.)

(2026-11-16: rtfreporter@next 8e2d5a3 (its changes since bb25b9c are the
0.9.0 freeze's Word checks, validation records for `normalize_ard(combine
=)`'s guards, help text and regenerated examples: no new exported
argument) and tflspec@next 016511d merged, whose schema now carries
`normalize_ard(combine =)`'s entry itself.  The run went to cards / cardx;
the table is unchanged.)

(2026-11-15: rtfreporter@next bb25b9c and tflspec@next 60b8e25 merged.
rtfreporter's one new argument since 2629a3c is `normalize_ard(combine =)`
(#1081).  It reads variables that the data keeps apart (ADaM's ATOXGRL /
ATOXGRH) as one table dimension, for a lab shift table by direction.  It
was passed on by its formals already (yes, which is why "before" has one
more yes than 2026-11-14 after); this run gives it a schema entry
(`map<string, list<column>>`: type, check, help) and a test that runs a
whole shift table by direction from a SPEC.

The rest of the gain comes only from correcting the measure, as
`widen_ard()`'s did on 2026-11-14; it changes nothing a SPEC can write.
rtfreporter's `?plan_verbs` ("Where each argument goes") says which
function each verb's arguments go to, with the names unchanged, and
`plan_apply()` calls those functions with them.  So 61 arguments that were
"no" are now partial, each said by the verb that owns it:
* `listing_spec()` (10 of 11): `plan_listing()`'s arguments, and
  `blank_row` from `plan_blanks(where =)`;
* `stub_cols()` / `stub_spec()` (5 and 4): `plan_stub()`;
* `rtftable()` (28 of 29): `plan_style()`'s arguments of the same name,
  `plan_columns(widths, row_title, column_widths_twips)`,
  `plan_col_header()`, `plan_cell_style()` (`col_spec`, `cell_styles`),
  `plan_blanks()`;
* the generics' `x` / `...`: `as_rtftables()`, `paginate_cols()`
  (`plan_paginate_cols()`), `set_decimal_split()` (`plan_columns(decimal)`),
  `set_col_header()`, `style_header()` / `style_cols()`
  (`plan_cell_style()`) and `style_zone()` (`plan_style(border_*)`).

Still "no": `listing_spec(blank_row_first)` (`plan_blanks(first =)` goes to
`as_rtftables()`), `layout` and `label_span` of `stub_cols()` /
`stub_spec()`, `rtftable(read_attributes)`, and the lower-level helpers
that no verb names (`fmt_*()`, `col_cell()`, `set_blank_rows()`,
`auto_col_widths()` ...).)

(2026-11-14: rtfreporter@next 2629a3c (its changes since 93951c8 are the
CRAN review before 0.9.0 -- graphics and tools in Imports, resource files
read from the installed package only, `?plan_after`'s example, tests'
skips: no new exported argument) and tflspec@next 6fa6b81 merged.  The
measure's correction: `widen_ard()`'s 19 arguments were "no" (tflspec
calls it, the argument is not said), but a SPEC writes the plan, and
rtfreporter's `plan_apply()` builds `widen_ard()`'s argument list from the
roles and the plan verbs (`.plan_spread_args()`: `cols` / `rows` /
`label` / `show_keys` / `value` from `table_plan()`, `cells` / `stats` /
`na` / `notes` from `plan_cells()`, `levels`, `labels`, `sort` /
`sort_stat`, `sep` from `plan_columns()`, `rounding` from
`plan_digits()`, `stat_groups`, `compare`, `filter`) with the names
unchanged.  Each is now partial -- said by the verb that owns it, as
`rtf_table_style()`'s fields are by `plan_style()`'s.  Nothing new a SPEC
writes; the run went mostly to cards / cardx.)

(2026-11-13: rtfreporter@next 93951c8 (its changes since 5c7d0ac: the
table of contents -- long entries wrap before the page numbers, one page
sequence from the first page, `toc_page_numbering` removed from
`assemble_rtf()` / `assemble_folder()` --, the gt adapter's captions,
footnote marks and stub header, `stub_spec(label =)` on a promoted labels
row, `as_rtftables()` listing defaults for a list, rlistings' `max_rows`,
`blank_rows` counted over the whole body: no new exported argument a SPEC
writes) and tflspec@next c4aaa4e merged.  The two removed arguments were
helpers (file assembly), so only "all arguments" moves.  The run went to
cards / cardx.)

(2026-11-12: rtfreporter@next 5c7d0ac (its changes since dd1e0cb:
`rtf_default_format()` and `rtf_document(default_format =)` removed, as
0.9.0 plans; `assemble_rtf()`'s table of contents -- `toc_style`, a
hanging indent, `toc_title` line breaks -- and `pull_ard(levels =)` in
the data's order: no new argument a SPEC writes) and tflspec@next
7af5a42 merged.  The 12 removed arguments were helpers (deprecated), so
only "all arguments" moves; `assemble_rtf(toc_style =)` is a new helper
(file assembly).  tflspec writes no call to `rtf_default_format()`: an
old SPEC's `page.rtf_default_format` is read as `rtf_style()`'s shared
level.  The run went to cards / cardx.)

(2026-11-11: rtfreporter@next dd1e0cb (its changes since 48b954d are the
validation kit's traceability matrix and the quality plan: no new exported
argument) and tflspec@next 3e8c9c1 merged; the run went to cards / cardx --
the table is unchanged.  Gap 1 below, `rtf_section(page =)`, was looked at
again: it takes page numbers, which a SPEC does not know before the
document is laid out, so it stays a gap until rtfreporter can start a
section at an object.  Gap 3, `rtf_table_style()` as a value, needs a
`plan_style()` argument that takes one in rtfreporter first.)

(2026-11-10: rtfreporter@next 48b954d (its changes since b1182ae: the
header, footer, title and footnote borders as the whole block's,
`rtf_titles(border =)`, `plan_titles(border =)`, `plan_footnotes(border
=)`, `plan_cell_style(row =)`, `plan_style(border_group =)`, band rows'
`bold` / `italic` / `underline` as list fields) and tflspec@next f04b06d.
The plan verbs' new arguments passed on by their formals already (yes);
the run gives `plan_titles(border =)`, `plan_footnotes(border =)` and
`plan_cell_style(row =)` schema entries (type, check, help) and passes
`page.rtf_titles.border` on to `rtf_titles(border =)` (no -> yes).
`plan_style(border_group =)`'s schema entry is tflspec#762's.)

(2026-11-09: rtfreporter@next b1182ae (its changes since 29e1c24 are the
header N read from a total stated by group, a maintainer change, tests and
an internal helper dropped: no new exported argument) and tflspec@next
0890a63 merged; the run went to cards / cardx -- the table is unchanged.)

(2026-11-08: rtfreporter@next 29e1c24 (its changes since ccbcfe4 are
pagination under `page_by` -- a listing record kept whole, a stub's
heading rows on each page, a total column's {n} -- and one new argument,
`plan_paginate_rows(na_label =)`, the text a blank BY value prints as)
and tflspec@next 8a948f7.  The new argument was passed on by its formals
already (yes); the run gives it a schema entry (its type and help).  The
run went mostly to cards / cardx.)

(2026-11-07: rtfreporter@next ccbcfe4 (its changes since 1e1a693 are
widen_ard()'s labels, plan_digits()' message for a row key's value and the
{PAGE_HEADING} title row -- which tflspec#703 takes up: no new exported
argument) and tflspec@next d237a12; the run went to cards / cardx -- the
table is unchanged.)

(2026-11-06: rtfreporter@next 1e1a693 (its changes since 0872829 are text
tokens filled once, natural order of long digit runs in file names, wording
and validation records: no new exported argument) and tflspec@next d220f07;
the run went to cards / cardx -- the table is unchanged.  The gaps are the
four below.)

(2026-11-05: rtfreporter@next 0872829 (its changes since fc1a438 are the
listing's wrapping of a value with a separator, the flextable / huxtable
adapters' options, tests and quality documents: no new exported argument)
and tflspec@next 48d8a3b merged; the run went to cards / cardx -- the
table is unchanged.  The "no" rows left are the lower-level table API the
plan verbs stand for; the SPEC-relevant gaps are the four below.)

(2026-11-04: rtfreporter@next fc1a438 and tflspec@next a9c791a merged.
rtfreporter's one new argument is `render_format` ("png" or "emf", #888)
of `rtfplot()` and `rtf_figures()`: a figure's, not passed on yet, which
takes the share from 59.2% to 59.0%.  It is left to the figure SPEC's
routine: with "emf", `render_dpi` and `png_device` must not be given, and
the report code gives them for every figure.  The run went to cards /
cardx; the table and listing SPEC's share is unchanged.)

(2026-11-03: rtfreporter@next ffdf080 (its changes since 825d4d7 are checks,
pagination fixes and validation tests: no new argument) and tflspec@next
29dae66 merged; the run went to cards / cardx -- nothing new a SPEC
writes here, the table is unchanged.)

(2026-11-02 before: tflspec@next merged into the branch (#569:
`page.rtf_style`, rtfreporter's `rtf_style()`; #564 ...) and
rtfreporter@next (825d4d7: `rtf_style()`, the cells' top / bottom padding,
the bands' `color`).  After: `page.rtf_header.color` /
`page.rtf_footer.color` passed on, and the measure's corrections --
`rtf_document(style =)` is written from `page.rtf_style` (yes; it was
counted as not passed on), `rtf_document(default_format =)` is deprecated
(by `style =`) and `rtf_style(...)` is not an argument (rtfreporter stops
on one): helpers.  The corrections alone leave 58.8%.)

(2026-11-01: rtfreporter@next no longer exports its deprecated functions
(the old border constructors, `assemble_*()`, `format_count_pct()` ...: 90
arguments, 23 functions, most of them helpers already).  Nothing new a
SPEC writes in this run, which went to cards / cardx; after it: tflspec@next
(#543) no longer passes `rtf_tables(font_size_half_points =,
read_attributes =)` on, which rtfreporter deprecated with the rest of
`rtf_tables()`' table-format arguments (`rtfreporter:::.rtf_tables_fmt_args`,
removed in 0.9.0).  Those 25 are now helpers -- the plan verbs and
`rtftable()` say them -- and leave the SPEC-relevant count.)

(2026-10-31: the measure's corrections only, nothing new a SPEC writes --
rtfreporter's deprecated exports and the superseded `rtf_section(secinfo =)`
/ `generate_rtfreport(report =)` are helpers (63 arguments out of the
SPEC-relevant count); `rtf_table_style()`'s 15 fields are said by
`plan_style()`'s own arguments, `rtf_tables(col_spec = )` by
`plan_cell_style(cols =)` and `generate_rtfreport(program =,
program_fallback =)` by `rtf_document()`, which tflspec fills: partial.)

(2026-10-30 before is rtfreporter@next with one more argument,
`fmt_value_paren(rounding =)`.)

(2026-10-29 before is rtfreporter@next with 7 more arguments --
`plan_append()`, `table_plan(value = )`, `rtfreporter_validation_kit()` --
and the measure's corrections: `rtf_tables(style = )` is said by
`plan_style()`'s `rtf_table_style()` fields (partial), `read_gt` is
deprecated, the validation kit a helper.)

### Added 2026-11-18

* **Blank rows by a rule**: `plan_blanks(where = )` takes rtfreporter's
  `blank_rows_by_change()` -- a blank row at each change of a column's
  value, each SOC of an AE table, each parameter of a lab table:
  `{fn: blank_rows_by_change, args: {cols: AEBODSYS}}` -- and
  `blank_rows_by_rule()` -- before or after each row whose text matches:
  `{fn: blank_rows_by_rule, args: {col: row_label, pattern: "^Any", where:
  after}}` -- or a list of them.  The schema checks each rule's arguments
  (`group_by`: value / indent / filled / auto; `where`: before / after); the
  code calls rtfreporter's function as written.  The sheets have no column
  for a rule: converted to the sheets, the item goes whole to
  `content_more` and is listed as not converted.

### Added 2026-11-02

* A running band's text colour: `page.rtf_header.color` /
  `page.rtf_footer.color` (`"#7F7F7F"`), passed on to rtfreporter's
  `rtf_header(color =)` / `rtf_footer(color =)` in the report's call and the
  study setup's `study_header` / `study_footer`; the colour is added to the
  document's colour table.

### Added 2026-10-30

* A border's side with a look of its own: `rtf_border_line()` (`style`,
  `width`, `color`) in the schema, a side of `rtf_border()` taking
  `{fn: rtf_border_line, args: {style: double, width: 30}}`; `rtf_border()`'s
  `all`, `inside_h` and `inside_v` typed; `plan_style(border =)` takes an
  `rtf_border()` call besides "tfl" / "none".
* The schema check looks inside a call a value holds: a wrong style in
  `{fn: rtf_border, args: {top: {fn: rtf_border_line, args: {style: wavy}}}}`
  is said as `rtf_border(top = ): rtf_border_line(style = ) is ...` (table and
  listing items; the figure items are checked as before).
* `rtf_document(color_table =)`: `page.rtf_document.color_table`, passed on.

### Where the gaps are

Most "no" rows are rtfreporter's lower-level table API -- `as_rtftable()`,
the `fmt_*()`, `col_*()`, `*_col_widths()` and `listing_wrap()`
helpers -- which the plan verbs already stand for: a SPEC says the plan,
not these calls.  (Since 2026-11-18 the blank-row rules are values of
`plan_blanks(where = )`, and `set_blank_rows()` counts as said by
`plan_blanks()`.)  (Since 2026-11-14 / 2026-11-15 the
arguments `plan_apply()` passes on from a verb -- `widen_ard()`'s,
`rtftable()`'s, `listing_spec()`'s, `stub_cols()`'s, the `style_*()` /
`set_*()` / `paginate_cols()` generics' -- count as partial.)  The gaps that a SPEC
could usefully close next:

1. `rtf_section(page =)`: a section of its own header from a page on (a
   report of several objects, placed by `page: layout:`, could give each
   its own).
2. `rtfplot(width_twips =, height_twips =)` (the figure SPEC's).
3. `rtf_table_style()` as a value (`plan_style(style = )` of a company's
   own style object): its fields are said one by one today.
4. `rtf_figures(render_format =)` / `rtfplot(render_format =)` (EMF
   figures, rtfreporter#888): the figure SPEC's.

## ggplot2 (figure SPEC)

Measured by `dev/spec-coverage-ggplot2.R` (one row an argument:
`inst/dev/spec-coverage-ggplot2.csv`) with ggplot2 4.0.3.

- **yes**: the function has a card in the catalog and the argument is typed
  and labelled there or by its kind (`inst/fig/gg_args.csv`) -- the GUI shows
  it, the check types its value.
- **partial**: written and accepted by the check, but untyped, or the
  function has no card (written from its formals).
- **no**: the check does not know it (an error, or "no argument").

A function's coverage is its arguments' mean (yes 1, partial 0.5, no 0);
the percentage is the functions' mean weighted by their use in clinical
figures: 3 for what KM, forest, waterfall, spider / swimmer, box / violin,
line over time with mean +/- SE, bar, scatter, heat map and CDF plots use;
2 sometimes; 1 rarely.  Deprecated and internal arguments (`size` of line
geoms, `fun.y`, `trans`, `label.size` ...) are left out.

Three rounds.  The first counted 2015 arguments (156 functions and geoms with
a stat); the second widened the scope by 19 functions (line widths, binned / stepped / default
colour scales, scale_x_time(), guide_axis_logticks() for a forest plot's
ratio axis, guide_axis_theta() / guide_axis_stack(), filled contours) to
2303 arguments of 175 functions; the third (2026-10-31) to ggplot2's
other functions of a plot -- 89 more functions, 3409 arguments of 264:
the limits (xlim(), ylim(), lims(), expand_limits()), annotation_logticks()
/ _custom() / _raster(), a facet's vars() and labellers, the other scales
of a size, an alpha, a shape, a line type and width, a colour or fill by
date, ordinal and binned, scale_discrete_manual() and the identity scales,
coord_transform(), facet_null(), theme_test(), ggplot2 4.0's
theme_sub_*() and element_geom() / _point() / _polygon(), rel(), unit(),
arrow(), margin_auto() / _part(), guide_custom(), geom_hex() and the
rarer stat_*() (2-d bins and summaries, contours, 2-d density, quantile,
align, connect, manual).

| Scope | Start | Round 1 | Round 2 (wider scope: before / after) | Round 3 (wider scope: before / after) |
|---|---:|---:|---:|---:|
| **ggplot2: geoms (with their stats), scales, coords, themes, facets, guides, labs, positions** | **24.7%** | **94.9%** | **91.4% / 100.0%** | **84.2% / 100.0%** |
| geom_*() | 55.9% | 91.4% | 90.6% / 100.0% | 99.4% / 100.0% |
| a geom with another stat (geom_step(stat = "ecdf"), geom_pointrange(stat = "summary") ...) | 0.0% | 100.0% | 100.0% / 100.0% | 100.0% / 100.0% |
| scale_*(), the limits and expansion() / sec_axis() / dup_axis() | 8.1% | 95.9% | 87.7% / 100.0% | 80.7% / 100.0% |
| coord_*() | 34.5% | 98.8% | 98.8% / 100.0% | 92.9% / 100.0% |
| theme(), theme_sub_*(), complete themes, element_*(), margin(), rel(), unit() | 5.0% | 91.2% | 91.2% / 100.0% | 75.0% / 100.0% |
| facet_wrap() / facet_grid() / facet_null(), vars(), labellers | 57.4% | 100.0% | 100.0% / 100.0% | 32.5% / 100.0% |
| guides() and guide_*() | 10.7% | 97.3% | 86.8% / 100.0% | 97.4% / 100.0% |
| labs(), xlab(), ylab(), ggtitle(), annotate(), annotation_*() | 38.8% | 97.4% | 97.4% / 100.0% | 69.2% / 100.0% |
| position_*() | 0.0% | 100.0% | 100.0% / 100.0% | 100.0% / 100.0% |
| **stat_*()** (shown apart) | **44.2%** | **73.1%** | **73.1% / 100.0%** | **82.4% / 100.0%** |

Round 2, 2303 arguments: before 1533 yes / 770 partial / 0 no; after 2303
yes.  Round 3, 3409 arguments: before 2303 yes / 1054 partial / 52 no
(xlim(), lims(), annotation_logticks(), the labellers, vars() were an
error of the check: no kind without a prefix); after 3409 yes.  (ggplot2
4.0's `box_gp`, `whisker_gp` ... are left out: geom_boxplot() makes them
from `whisker.colour` and the like, and given too they clash.)

100% is this measure's ceiling, not ggplot2's: every argument in the scope
has a card and a type, which says the GUI shows it and the check types its
value; the tests run the code of a sample of them (test-fig-ggplot2.R).
The extension packages are measured apart (below).  Left out by design:
maps and simple features (geom_sf*, coord_sf, coord_map / _quickmap,
geom_map, annotation_map / _borders), the deprecated (geom_errorbarh,
stat_spoke), the
programming helpers (aes_*(), layer(), ggproto ...), and ggplot2's other
spellings, which are not counted: the script checks that each of the 33
(scale_color_*, guide_colorbar, guide_colorsteps, theme_grey, stat_bin2d,
geom_density2d ...) reads as its function's card.

Round 3:

- A function of a plot without the prefix has a kind: xlim(), ylim() and
  lims() a scale's, annotation_*() and expand_limits() a layer's, vars(),
  labeller() and the label_*() labellers helpers (`.schema_gg_kind()`);
  before, the check said "a function neither the schema nor its package
  has".
- `xlim(0, 52)`: a card's positional `...` is written by position and read
  back (`limits: [0, 52]` in the SPEC), not `xlim(limits = c(0, 52))`.
- ggplot2's other spellings read as the card of the function they spell
  (`.schema_gg_alias()`: scale_color_manual is scale_colour_manual's card);
  the generated code keeps the name written.
- theme_sub_*() (ggplot2 4.0) are typed as the settings they stand for:
  theme_sub_axis_bottom(text =) is axis.text.x.bottom, an element_text;
  theme_sub_legend(position =) theme()'s legend.position.
- A facet's `labeller` takes a labeller's call ({fn: label_wrap_gen, args:
  {width: 20}}, {fn: labeller, args: {PARAMCD: !r label_both}});
  facet_wrap()'s `facets` the columns (`facets: PARAMCD`), as ggplot2 takes
  them (before: only !r vars(PARAMCD)).
- 89 cards (inst/spec/schema.yml), the arguments without a kind's type
  typed there: annotation_logticks()'s `base`, `sides`, `scaled`,
  `outside`, `short` / `mid` / `long`; element_geom()'s `ink`, `paper`,
  `accent`, `fontsize` ...; stat_connect()'s `connection`; unit()'s and
  rel()'s `x`; guide_custom()'s `grob`.

Round 4 (2026-11-01): a layer's aesthetics.  The arguments' measure says
nothing of what a layer's `mapping` takes, so each aesthetic of each layer
in the scope is a row of its own (`argument` "aes: ymin": 826 rows, 719 of
ggplot2's geoms and stats, 107 of the extensions' layers): **yes** when the
check judges a mapping's names (an unknown aesthetic warns) and the card
marks it as ggplot2 does -- required (or one of its alternatives:
geom_errorbar's `ymin` or `xmin`, a bar across) when the layer's
`required_aes` say so, not required when they do not; **partial** when one
of the two holds; **no** neither.  The same weights; the arguments' table
above is unchanged (3409 arguments, 100%).

| Aesthetics | Before | After |
|---|---:|---:|
| **ggplot2, the arguments and the geoms' aesthetics together** | **89.5%** | **100.0%** |
| geom_*()'s aesthetics | 42.1% | 100.0% |
| **stat_*()'s aesthetics** (shown apart) | **47.0%** | **100.0%** |
| the extensions' layers' aesthetics (ggrepel, ggtext, ggsurvfit) | 50.0% | 100.0% |
| rows yes / partial / no | 0 / 754 / 72 | 826 / 0 / 0 |

Before, no mapping's names were checked (`geom_line(mapping = {colr:
TRTA})` passed), and 16 cards wrote the aesthetic `y` bare, which YAML
reads as TRUE: `tfl_schema("geom_line")$aes_required` was `x, TRUE`, and
`y` came last, from the installed layer.  The 72 "no" rows: the `y` of
those cards, and the cards that marked x of an "x|y" layer (geom_bar,
geom_errorbar, stat_ecdf ...) with no word of y, or a fill ggplot2 does
not need (geom_tile, geom_raster).

Round 4:

- A layer's `mapping` is checked: an aesthetic the layer (its geom and its
  stat, the stat it is given too) does not have warns, as ggplot2's
  "Ignoring unknown aesthetics" does; ggplot2's other spellings (`color`,
  `pch`, `lwd`) are its own.
- A plot is checked for the aesthetics its layers need (ggplot2's
  `required_aes`, of the stat when the stat computes them: geom_bar's x or
  y, geom_step(stat = "ecdf")'s x or y): mapped in the layer, given a
  value (`geom_hline(yintercept = 0)`) or inherited from the first item's
  `ggplot(mapping =)` unless `inherit.aes: false`.  A missing one warns
  (`geom_errorbar needs the aesthetic ymax (or xmax)`), a note of
  tfl_check_spec(); ggplot2 would stop at the draw.  A plot not begun by
  ggplot() or a mapping written as R is not judged.
- The cards (inst/spec/schema.yml, 34 layers) mark what ggplot2 needs,
  with `or:` for the alternatives (`x: {required: true, or: [y]}`), and
  write `"y"` quoted; `tfl_schema()` says them as `aes_required` and
  `aes_or`.  geom_hline / _vline / _abline say `yintercept`, `xintercept`,
  `slope` and `intercept`.

### Round 5 (2026-11-02): ggplot2's own examples, through a SPEC and back

The arguments' and the aesthetics' measures are at their ceiling: they say
a SPEC can name every argument and the check types it, not that what
ggplot2's users write reads as a SPEC and draws the same.  A third measure
does: `dev/spec-coverage-ggplot2-examples.R` takes every call of a
function in the scope in the examples of ggplot2's help pages (759 calls,
1272 uses of an argument, 138 functions; read from the installed ggplot2,
not copied), reads it as a SPEC item (`.fig_lang_item()`, what tflspec
reads from R code), checks it, writes it back (`.fig_item_lang()`) and
draws the example with that code in its place (data, layout, theme,
labels and the scales' labels compared with the original's).  One row an
argument as the examples write it: `spec-coverage-ggplot2-examples.csv`
(the same columns, and `uses`).

- **yes**: read as a typed value (not `!r`), no problem of the check on it,
  and it draws the same (`!r NULL` and a number written as arithmetic,
  `!r 1/5`, count as typed: the check judges them).
- **partial**: read as R, or with R in it, or a warning of the check; it
  draws the same.
- **no**: an error of the check, the call not read as an item, or drawn
  otherwise (or not at all).

An example that does not draw the same twice by itself (data at random,
a global theme, a package not installed) is not judged on its drawing; a
call inside a function's definition (`aes({{ x }})`) is left out.  The
same weights.

| Examples | Before | After |
|---|---:|---:|
| **ggplot2: geoms, scales, coords, themes, facets, guides, labs, positions** | **89.7%** | **94.5%** |
| weight-3 functions only | 85.0% | 91.2% |
| geom_*() | 90.6% | 95.2% |
| scale_*() | 87.2% | 92.1% |
| coord_*() | 96.1% | 99.4% |
| theme(), elements | 94.1% | 96.8% |
| facets | 82.2% | 92.4% |
| guides | 72.0% | 88.2% |
| labs(), annotate(), annotation_*() | 89.3% | 96.8% |
| position_*() | 100.0% | 100.0% |
| **stat_*()** (shown apart) | **90.8%** | **92.1%** |
| uses yes / partial / no | 986 / 248 / 35 | 1100 / 169 / 3 |

Round 5:

- The check (false problems on ggplot2's own code): a layer's argument by
  ggplot2's other spelling (`color =`, `pch =`, `lty =`) is the aesthetic
  it spells; a layer takes what it passes on to `layer()` (`key_glyph`,
  ggplot2 4.0's `layout`) and its position's (4.0's `geom_text(nudge_x =)`,
  and `nudge_x` / `nudge_y` as aesthetics); `theme()` takes 4.0's
  `palette.colour.discrete` ... (14 settings, typed); a number written as
  arithmetic of numbers (`!r 1/5`, `!r -0.4 * pi`) is a number.
- Types (`inst/fig/gg_args.csv`, schema.yml): the vector forms ggplot2
  takes (`annotate(label = c(...))`, a 2-d `binwidth`, `expand = c(0.1,
  0.1)` on the position scales' cards, a 4.0 `palette` as colours), R where
  a value may be computed (`colours`, `colour`, `fill`, `quantiles`,
  `bins`, `args`, `lineend`, the geoms' and ggplot()'s `data`),
  `margin_auto()` / `margin_part()` as a margin, `facet_grid()`'s `rows` /
  `cols` as columns.  (`|r` comes last: the GUI's field is the same.)
- The reader: `aes(displ, hwy)` is x and y; a facet's variables as its
  columns (`~A`, `vars(A, B)`, `A ~ B`, `. ~ B`); any constructor of a
  value (a position, a guide, an element, `theme()`, `unit()`, `rel()`,
  `sec_axis()`, `margin_auto()` ...) as `{fn:, args:}`, its positional
  arguments named and R in it (before: R, unless every argument was named
  and a constant); a named vector of constants as a map; `1:5` as the
  numbers.  Fix: R of several statements (`function(d) { ...; ... }`,
  `quote({ ... })`) was joined into one line that did not parse; it keeps
  its lines.
- The writer: `unit()` and `rel()` by position (`unit(0.5, "cm")`, was
  `unit(x = 0.5, units = "cm")`); `facet_grid()`'s columns as `vars(SEX)`
  (ggplot2 takes no text for rows with cols).

What is left (partial): a function given by name (`fun = mean`, `method
= lm`, `fun = dnorm`), the labels and breaks functions of scales
(`scales::label_math()`), objects of the example (`values = cols`,
`breaks = price_bins`), dates (`Sys.Date() - 30`), and grobs:
R is the SPEC's form for them.  No: `expand_limits(positions)`, a data
frame given by position.

### Round 6 (2026-11-03): a function by its name, a formula, scales' helpers

The examples' measure (round 5), rerun after three typed forms for what
was R:

| Examples | Before | After |
|---|---:|---:|
| **ggplot2: geoms, scales, coords, themes, facets, guides, labs, positions** | **94.5%** | **95.3%** |
| geom_*() | 95.2% | 95.7% |
| scale_*() | 92.1% | 93.9% |
| theme(), elements | 96.8% | 97.0% |
| coord_*(), facets, guides, labs, positions | unchanged | unchanged |
| **stat_*()** (shown apart) | **92.1%** | **97.1%** |
| uses yes / partial / no | 1100 / 169 / 3 | 1141 / 128 / 3 |

The arguments' and the aesthetics' measures stay at 100% (3409 arguments,
826 aesthetics; `spec-coverage-ggplot2.csv` unchanged).

Round 6:

- A function by its name, the type `function`: `fun`, `fun.data`,
  `fun.min`, `fun.max` (stat_summary(), stat_summary_bin(), a geom with
  `stat: summary`, stat_function() / geom_function(), stat_manual(),
  stat_summary_2d()), a scale's `oob` and `rescaler`, sec_axis()'s
  `transform`.  The SPEC writes the name (`fun.data: mean_se`,
  `fun.data: Hmisc::smean.cl.normal`, `oob: scales::oob_squish`), the
  check takes a name R writes bare (an error for `mean se`), the code
  writes it bare: `stat_summary(fun = mean, fun.min = min, fun.max =
  max)`; read back from that code as the names (before: `!r mean`).
- A formula as its text, the type `tilde`: geom_smooth()'s `formula: y ~
  poly(x, 2)`, sec_axis()'s `transform: ~ . / 7`, a lambda `fun: ~
  sum(.x^2)`, written as the formula (before: only `!r y ~ x`).
- scales' helpers as `{fn:, args:}`: a scale's `labels`
  (`{fn: scales::label_percent, args: {accuracy: 1}}`, `label_*`,
  `*_format`), `breaks` / `minor_breaks` (`breaks_width`, `breaks_pretty`,
  `extended_breaks` ...), `transform` (`transform_log`, `*_trans`),
  `palette` (`pal_brewer` ...), on the scales and on sec_axis() /
  dup_axis(); `call<label_*>` in the type notation takes a function by a
  pattern of its name.  Read from code too (`percent_format()` of the
  scales attached as `scales::percent_format`).
- From code: a smooth's `method = lm` (glm, loess) is `"lm"`, a legend's
  `key_glyph = draw_key_rect` is `"rect"`, as ggplot2 takes them.

What is left (partial): a mapping's expressions (`factor(cyl)`,
`after_stat(count)`, `after_scale(alpha(colour, 0.4))`: R in the mapping),
objects of the example (`values = cols`, `labeller = to_string`), dates
(`Sys.Date() - 30`), grobs, R inside a scales helper
(`label_math(10^.x)`).  Next: a typed form for a mapping's `after_stat()`
and `factor()` of a column.

### Round 7 (2026-11-04): a mapping's expressions

The examples' measure (round 5), rerun after a typed form for what a
mapping takes besides a column:

| Examples | Before | After |
|---|---:|---:|
| **ggplot2: geoms, scales, coords, themes, facets, guides, labs, positions** | **95.3%** | **96.1%** |
| geom_*() | 95.7% | 97.6% |
| scale_*(), coord_*(), theme(), facets, guides, labs, positions | unchanged | unchanged |
| **stat_*()** (shown apart) | **97.1%** | **98.4%** |
| uses yes / partial / no | 1141 / 128 / 3 | 1180 / 89 / 3 |

The arguments' and the aesthetics' measures stay at 100% (3409 arguments,
826 aesthetics; `spec-coverage-ggplot2.csv` unchanged).

Round 7 (R/fig_aes.R):

- A mapping's value is a column's name, or an expression of a mapping's
  form written as its text, untagged (before: `!r`): a call of factor(),
  as.factor(), ordered(), as.numeric(), as.integer(), as.character(),
  interaction(), reorder(), rev(), abs(), sqrt(), exp(), log() / log2() /
  log10() / log1p(), round(), signif(), paste() / paste0(), sprintf(),
  format(), cut_width() / cut_interval() / cut_number(), after_stat(),
  after_scale() or stage(), or arithmetic, of columns, constants and
  sum(), max(), min(), mean(), median(), length(), alpha(), pmin(),
  pmax(), cumsum(), c().  `x: factor(AVISITN)`, `y: after_stat(density)`,
  `y: after_stat(count / sum(count))`, `x: reorder(USUBJID, -PCHG)` (a
  waterfall), `ymin: mean - se` (mean +/- SE), `label: paste0(n, " (",
  pct, "%)")`, `fill: after_scale(alpha(colour, 0.4))`.  Written as it
  is; read back from code as its text.
- A constant: a number (`group: 1`, before written `` `1` ``), a text in
  its quotes (`colour: '"Overall"'`, a legend's label); a column's name in
  backticks (`` `a b` ``).
- The check: a text that is neither a column's name nor of the form warns
  (it is written as a column of that name); an after_stat()'s variable
  the layer's stat does not compute warns (`after_stat(densty)` of
  geom_histogram; of geom_step(stat = "ecdf") only `ecdf`), the
  variables by stat (count, bin, density, ecdf, summary, boxplot,
  ydensity, smooth, qq, sum, 2-d bins, contours ...) tested against the
  installed ggplot2's layer data.

What is left (partial): R outside the form (`cut_width()` is in it now;
`n[!duplicated(group)]`, `ifelse()`), objects of the example (`values =
cols`, `labeller = to_string`), dates (`Sys.Date() - 30`), grobs, R
inside a scales helper (`label_math(10^.x)`); `size` of line geoms
(deprecated, a warning by design).  Next: the guides' examples (88.2%)
and the facets' (92.4%).

### Round 8 (2026-11-05): base R's values, and conditions in a mapping

The examples' measure (round 5), rerun after typed forms for what
clinical figures write with base R in a value or a mapping:

| Examples | Before | After |
|---|---:|---:|
| **ggplot2: geoms, scales, coords, themes, facets, guides, labs, positions** | **96.1%** | **96.6%** |
| geom_*() | 97.6% | 97.9% |
| scale_*() | 93.9% | 95.4% |
| coord_*(), theme(), facets, guides, labs, positions | unchanged | unchanged |
| **stat_*()** (shown apart) | **98.4%** | **98.4%** |
| uses yes / partial / no | 1180 / 89 / 3 | 1187 / 82 / 3 |

The arguments' and the aesthetics' measures stay at 100% (3409 arguments,
826 aesthetics; `spec-coverage-ggplot2.csv` rerun, only the date scales'
`where` changes).  ggplot2's examples rarely write the forms below; the
clinical figures do (an axis of weeks, a waterfall coloured by response,
a band in a transparent grey).

- A condition is of a mapping's form (R/fig_aes.R): the comparisons (`<`,
  `<=`, `==`, `!=`, `%in%`), `!`, `&`, `|`, and `ifelse()`, `cut()`,
  `is.na()`, `nchar()`, `toupper()` / `tolower()`, `substr()`,
  `trimws()`; inside one also `[`, `duplicated()`, `unique()`, `rank()`.
  `fill: PCHG <= -30`, `fill: ifelse(PCHG <= -30, "PR", "SD/PD")`,
  `colour: cut(PCHG, c(-Inf, -30, 20, Inf))`, `shape: '!is.na(ADT)'`
  (in YAML a text that starts with `!` is quoted).  Before: `!r`.
- `seq()` is a value of breaks: `{fn: seq, args: {from: 0, to: 52, by: 4}}`,
  written `seq(0, 52, by = 4)` (a scale's `breaks` and `minor_breaks`,
  the continuous position scales' cards, a histogram's `breaks`).
- `alpha()` is a colour: a layer's `colour` / `fill`, an element's, a
  continuous scale's `low` / `mid` / `high` / `na.value`
  (`alpha("grey50", 0.4)`).
- grDevices' palettes are a scale's `colours` (gradientn, stepsn) and a
  manual scale's `values`: `hcl.colors()`, `palette.colors()`,
  `gray.colors()`, `rainbow()`, `heat.colors()`, `terrain.colors()`,
  `topo.colors()`, `cm.colors()`.
- A date: the new type `date`, a date as its text (`2024-01-01`), for
  scale_x_date() / scale_y_date()'s `limits` and `breaks`; `NA` (YAML's
  text "NA") an open end; written `as.Date(c("2024-01-01", NA))` and
  read back from it.  Before, `limits: [2024-01-01, NA]` was written as
  text, which a date scale does not take.
- These calls are read from code as `{fn:, args:}` with their positional
  arguments named (`.fig_find_value_fun()`: base R's and grDevices'
  functions, seq()'s default method), and written back by position
  (`.fig_by_position`).

What is left (partial): objects of the example (`values = cols`,
`labeller = to_string`, `breaks = price_bins`), `Sys.Date()` (not a
constant), grobs and rasters, R inside a scales helper (`label_math(10^.x)`),
a function written inline (`fun = function(x) ...`), `size` of line geoms
(deprecated, a warning by design).  Next: the guides' examples (88.2%) and
the facets' (92.4%: `facet_wrap(year ~ cyl)`, a labeller's function).

### Round 9 (2026-11-07): the clinical figures, through a SPEC and back

ggplot2's examples show its features, not what a clinical figure writes.
A fourth measure does: `dev/spec-coverage-ggplot2-clinical.R` is the code a
statistical programmer writes for the figures the weights name -- KM with
its CI band and censor marks, forest (log axis, subgroup strips), waterfall,
spider, swimmer, box / violin with jittered points, mean +/- SE over time
(the stat_summary() form and the GUI's geom_*(stat = "summary") form),
dodged and stacked bars, scatter with a smooth, eDISH, heat map, CDF
(stat_ecdf() and geom_step(stat = "ecdf")), lab by visit, density, a mean
with its CI ribbon and stat_summary_bin() / stat_ellipse(): 18 figures,
153 calls, 382 uses of an argument (written for the measure, the data made
up there).  It runs through the examples' measure, which takes a file of
figures now (`Rscript dev/spec-coverage-ggplot2-examples.R out.csv
dev/spec-coverage-ggplot2-clinical.R`); one row an argument:
`spec-coverage-ggplot2-clinical.csv`.  The same statuses and weights.

| Clinical figures | Before | After |
|---|---:|---:|
| **ggplot2: geoms, scales, coords, themes, facets, guides, labs, positions** | **96.5%** | **99.5%** |
| geom_*() | 96.9% | 98.8% |
| scale_*() | 94.3% | 100.0% |
| coord_*() | 93.8% | 100.0% |
| facets | 95.0% | 100.0% |
| theme(), guides, labs | 100.0% | 100.0% |
| **stat_*()** (shown apart) | **100.0%** | **100.0%** |
| arguments yes / partial / no | 228 / 12 / 1 | 239 / 2 / 0 |
| uses yes / partial / no | 367 / 12 / 3 | 380 / 2 / 0 |

ggplot2's own examples (round 5's measure) after the round: **96.6% to
96.7%** (uses 1186 / 83 / 3 to 1190 / 79 / 3; facets 92.4% to 93.3%).  The
arguments' and the aesthetics' measures stay at 100% (3409 arguments, 826
aesthetics; `spec-coverage-ggplot2.csv` rerun: the `where` of the cards
that type `limits`, `type`, `data` and the reference lines' settings).

Round 9:

- A negative number in `c()` is a constant (R/fig_content.R): `limits =
  c(-100, 100)`, `yintercept = c(-30, 20)`, `xlim = c(-25, 20)` read as
  numbers (before: `!r`, the waterfall's, the CDF's, the heat map's).
- A function of named ones, the type `function<f1, f2>`: one of those
  functions by its name, written bare.  A discrete scale's `limits: rev`
  (`scale_y_discrete(limits = rev)`, a forest plot's rows from the top;
  18 cards: the position, manual, brewer, hue, grey, viridis_d, shape and
  linetype scales); before, `rev` was R, and as text it was written
  `"rev"`, a level.  The levels themselves are text as before.
- A facet's labeller by its name: `labeller: label_both` (label_value,
  label_both, label_context, label_parsed), written bare; so are
  `labeller()`'s `.rows`, `.cols`, `.default` and a variable's labeller
  (`labeller(PARAMCD = label_both)`: a card's named `...` takes the
  card's `dots` type when the code is read and written).  **The generated
  code changes**: `labeller = "label_both"` is written `labeller =
  label_both` (the same strips).
- `facet_wrap(year ~ cyl)`: both sides' columns (`facets: [year, cyl]`).
- Reference lines (geom_hline / _vline / _abline) take a `linetype`,
  `colour`, `linewidth`, `alpha` a line: `yintercept: [-30, 0, 20],
  linetype: [dashed, solid, dashed]` (before: a warning).
- `scale_colour_discrete()` / `scale_fill_discrete()`'s `type`: the
  colours in order or a palette function (before typed as a brewer
  palette's `seq|div|qual`: an error of the check);
  `scale_*_continuous()`'s: `gradient`, `viridis` or a scale function.
- A layer's `data` takes a part of the plot's data as a formula of `.x`:
  `data: ~ subset(.x, censored)` (a KM plot's censor marks), written as
  the formula (before: written as a name in backticks).

What is left (partial): a layer's data subset as R of the figure's own
objects (`km[km$censored, ]`; `~ subset(.x, censored)` is the typed
form).  In ggplot2's examples: objects of the example (`values = cols`,
`labeller = to_string`), grobs, `guide_axis_stack()`'s guides by position,
`Sys.Date()`.

### Round 10 (2026-11-07): functions written out, numbers written as arithmetic

What a statistical programmer writes in place of a function's name: a
summary's ends as functions (`fun.min = function(y) mean(y) - sd(y)`), a
median and its quartiles as one (`fun.data = \(y) data.frame(...)`), a
scale's labels (`labels = function(x) sprintf("%+.1f", x)`, `labels = ~
paste("Week", .x)`), a bin width by a rule (Freedman-Diaconis), and a
forest plot's log2 breaks as powers of 2 (`breaks = 2^(-2:2)`).  Three
clinical figures that write them are added to the clinical measure
(`fig_mean_sd`, `fig_forest_log2`, `fig_hist_fd`: 21 figures, 167 calls,
415 uses); "before" is the measure of this round's figures with the
tflspec before the round.

| Clinical figures | Before | After |
|---|---:|---:|
| **ggplot2: geoms, scales, coords, themes, facets, guides, labs, positions** | **99.1%** | **99.5%** |
| geom_*() | 98.1% | 98.8% |
| scale_*() | 99.6% | 100.0% |
| coord_*(), theme(), facets, guides, labs | 100.0% | 100.0% |
| **stat_*()** (shown apart) | **98.1%** | **100.0%** |
| arguments yes / partial / no | 242 / 9 / 0 | 249 / 2 / 0 |
| uses yes / partial / no | 405 / 10 / 0 | 413 / 2 / 0 |

ggplot2's own examples: **96.7% to 96.7%** (uses 1190 / 79 / 3 to 1195 /
74 / 3; stat_*() 98.4% to 98.7%, scales 95.4% to 95.5%): `geom_function(fun
= function(x) ...)`, `geom_histogram(binwidth = function(x) ...)`,
`stat_summary_2d(fun = function(x) ...)`, `scale_x_continuous(breaks =
c(-10^(4:0), 0, 10^(0:4)))` and `aes(nudge_y = c(-0.1, 0.1, ...))` are
typed now.  The arguments' and the aesthetics' measures stay at 100%
(3409 arguments, 826 aesthetics).

Round 10:

- A new type `lambda`: a function written out as its text
  (`function(y) mean(y) - sd(y)`, `\(x) paste0(x, "%")`), checked to parse
  as a function and written as the function; read from code as its text
  (`\(x)` as `function(x)`; a body of several statements keeps its lines).
  The arguments that take one (`inst/fig/gg_args.csv` and the cards):
  `fun`, `fun.data`, `fun.min`, `fun.max` (stat_summary, stat_summary_bin
  / _2d, stat_function, a geom with stat "summary"), `binwidth`, a scale's
  `breaks`, `minor_breaks`, `labels`, `oob`, `rescaler`, sec_axis()'s
  `transform`, ggsurvfit's `pvalue_fun`.  Before: `!r` only.
- A formula `~ ...` (ggplot2's lambda) is typed for those too: `fun.data`,
  `fun.min`, `fun.max`, `binwidth`, a scale's `breaks`, `minor_breaks` and
  `labels` (before: `fun`, `rescaler` and `transform` only).
- A function written out or a formula is code before text where the type
  takes both (a scale's `labels: "~ paste('Week', .x)"` is the formula,
  not the label "~ paste(...)").  **The generated code changes** for a
  label text that parses as a formula or a function: it is written as
  code.  No template or test of this repo writes one.
- Numbers written as arithmetic of numbers, in `c()` and `:` too (`!r
  2^(-2:2)`, `!r c(-10^(2:0), 0, 10^(0:2))`, `!r 0:4 * 12`), are a
  `list<number>` (`.schema_r_numbers()`): a scale's `breaks` and `limits`,
  `xlim` ...; the check judges them (before: R, untyped).  The SPEC keeps
  them as written.

What is left (partial), clinical: a layer's data subset as R of the
figure's own objects (`km[km$censored, ]`; `~ subset(.x, censored)` is the
typed form).  In ggplot2's examples: objects of the example (`values =
cols`, `labeller = to_string`), grobs, `guide_axis_stack()`'s guides by
position, `Sys.Date()`, scales' helpers given an expression
(`scales::label_math(10^.x)`).

### Round 11 (2026-11-08): calendar dates, a part of the data by a function, everyday idioms

What the clinical figures above left out and a statistical programmer
writes every day: a timeline by calendar date (a data cut-off line, its
label, the visible range as dates), subjects by worst grade with the
stat's own counts and percentages, lab values against the normal range
(the strips by a lookup, the points above it by a function of the data),
the mean change with a bootstrap CI and the legend's keys redrawn, a heat
map in colour steps, a KM-like plot with a second axis in weeks.  Six
figures added to the clinical measure (`fig_dates`, `fig_ae_pct`,
`fig_lab_range`, `fig_mean_boot`, `fig_heat_steps`, `fig_km_axis`: 27
figures, 219 calls, 549 uses); "before" is the measure of these figures
with the tflspec before the round.  A probe of 100 more everyday calls
(scales' helpers, guides, facets' labellers, themes, positions, stats)
found the rest below.

| Clinical figures | Before | After |
|---|---:|---:|
| **ggplot2: geoms, scales, coords, themes, facets, guides, labs, positions** | **99.4%** | **99.6%** |
| geom_*() | 98.7% | 99.0% |
| scale_*() | 99.9% | 99.9% |
| theme() | 99.7% | 100.0% |
| labs(), annotate() | 99.6% | 100.0% |
| coord_*(), facets, guides | 100.0% | 100.0% |
| **stat_*()** (shown apart) | **100.0%** | **100.0%** |
| arguments yes / partial / no | 285 / 6 / 0 | 288 / 3 / 0 |
| uses yes / partial / no | 542 / 6 / 1 | 546 / 3 / 0 |

ggplot2's own examples (round 5's measure): **96.7% to 96.7%** (uses 1195 /
74 / 3, unchanged: they write none of these).  The arguments' and the
aesthetics' measures stay at 100% (3409 arguments, 826 aesthetics).

Round 11:

- A date on a date axis where a reference or a place is given: a
  reference line's `xintercept` / `yintercept`, `annotate()`'s and a
  layer's fixed `x`, `y`, `xmin`, `xmax`, `ymin`, `ymax`, `xend`, `yend`,
  `coord_cartesian()`'s `xlim` / `ylim` take `2025-01-31` (`NA` an open
  end), written `as.Date("2025-01-31")`, read back from it (before: `!r`).
  **The generated code changes** for a text of the form `YYYY-MM-DD` given
  as a layer's fixed `x` or `y` (a level of a discrete axis that looks
  like a date): it is written as a date.  No template or test of this repo
  writes one.
- A layer's `data` takes a function of the plot's data written out,
  `function(d) subset(d, AVAL > ANRHI)` (type `lambda`, as the formula `~
  subset(.x, ...)` before), written as the function.
- `legend.justification` (and `legend.key.justification`) by its sides'
  names, `[right, top]`: before, an error of the check, though ggplot2
  takes it.
- A theme's margin as a `unit()` of four sides, `theme(plot.margin =
  unit(c(1, 1, 1, 1), "cm"))` (`plot.margin`, `legend.margin`,
  `legend.box.margin`, `margins`, an element's `margin` and `padding`):
  before, an error of the check.
- A mapping's expression may call `formatC()`, `prettyNum()`,
  `scales::percent()` / `number()` / `comma()` / `pvalue()`, forcats'
  `fct_rev()` / `fct_reorder()` / `fct_relevel()` / `fct_inorder()` /
  `fct_infreq()` and `stringr::str_wrap()`, by `pkg::fn` or bare
  (`label: scales::percent(pct, accuracy = 1)`, a forest plot's `y:
  forcats::fct_rev(level)`); before, `!r`.
- `scale_*_gradientn(values = scales::rescale(c(-1, 0, 1)))`: the colours'
  places as a call (`{fn: scales::rescale, args: {x: [-1, 0, 1]}}`), its
  numbers typed.

What is left (partial), clinical: a layer's data subset as R of the
figure's own objects (`km[km$censored, ]`; `~ subset(.x, censored)` and
`function(d) subset(d, censored)` are the typed forms), a scale's labels
built by R (`c("BL", paste0("W", ...))`).  `method.args = list(family =
binomial)` reads as R; `{family: binomial}` (written `"binomial"`, which
glm() takes) is the typed form.

### Round 12 (2026-11-09): scales' helpers typed, the calls inside a value checked

The three measures were at or near their ceiling.  They did not count
what goes inside a value.  A scale's `labels`, `breaks` and `transform`
are mostly made by scales' helpers (`label_percent(accuracy = 1)`,
`breaks_width(4)`, a PK plot's log axis by `trans_breaks()` and
`math_format(10^.x)`).  Their arguments had no type, and the check never
looked inside a figure item's values at all: `theme(axis.text =
element_text(sizee = 9))`, `sec_axis(nam = "Weeks")` and
`scales::label_procent()` all passed without a word.  ggplot2 stops at
the draw on the last.

A fourth group joins the arguments' measure: 40 of scales' helpers (138
arguments), each argument written inside the scale slot that takes the
helper (`scale_y_continuous(labels = {fn: scales::label_percent, args:
{accuracy: ...}})`).  **yes**: typed and labelled by the kind `scales` and
judged by the check; **partial**: written and accepted, but untyped or
not checked; **no**: an error of the check.  Weights: 3 for the percent
and number labels and a break every n; 2 for p-values, log axes (PK
concentrations, ratios), wrapped labels and dates; 1 the rest.

| Measure | Before | After |
|---|---:|---:|
| **scales' helpers (new group, 138 arguments of 40 functions)** | **50.0%** (0 yes / 138 partial) | **100.0%** (138 / 0) |
| ggplot2's arguments (3409) and aesthetics (826), the extensions (351) | 100% | 100% |
| **ggplot2's own examples** (round 5's measure) | **96.7%** (uses 1195 / 74 / 3) | **97.6%** (1203 / 66 / 3) |
| examples: scale_*() | 95.5% | 97.7% |
| examples: stat_*() (shown apart) | 98.7% | 98.7% |
| **Clinical figures, 31 (four new, below; weighted)** | **99.2%** (uses 599 / 6 / 0) | **99.3%** (599 / 6 / 0) |
| clinical: scale_*() | 98.8% | 100.0% |
| clinical: guides | 100.0% | 87.5% (see below) |
| clinical: stat_*() (shown apart) | 100.0% | 100.0% |

Four figures added to the clinical measure (31 figures, 248 calls, 605
uses): `fig_pk_log` (mean concentration on a log axis, the LLOQ,
`annotation_logticks()`, `trans_breaks()` / `trans_format()` /
`math_format(10^.x)`), `fig_pk_ind` (each subject's profile, `breaks_log()`,
`label_number(big.mark = ",")`, a second axis by `dup_axis(name =
derive(), labels = label_log())`), `fig_pct_signed` (a signed percent
change, `label_number(style_positive = "plus", suffix = "%")`,
`label_wrap()`), `fig_forest_math` (an odds ratio on a log2 axis,
`transform_log(base = 2)`, `label_log(base = 2)`).  "Before" is these 31
figures with the tflspec before the round; round 11's 27 were 99.6%.

The clinical guides go down because the check now looks inside
`guides(fill = guide_legend(...))`.  `fig_stack` writes
`guide_legend(title.position = "top")`, an argument ggplot2 deprecated in
3.5.0 (it is now the guide's `theme = theme(legend.title.position =
"top")`).  ggplot2 4.0.3 still draws it, so it is partial, not no; the
check says what to write instead.

Round 12:

- **scales' helpers have entries of the kind `scales`.** `tfl_schema("scales::label_percent")` gives an entry built from its formals; the arguments are typed and labelled by 68 new `scales` rows of `inst/fig/gg_args.csv`:
  - numbers: `accuracy`, `scale`, `prefix`, `suffix`, `big.mark`, `decimal.mark`, `trim`, `style_positive` (`none|plus|space`), `style_negative`, `scale_cut`
  - breaks: `n`, `width`, `offset`, `base`, a time span's `unit`
  - dates: `format`, `tz`, `locale`
  - log axes: `trans`, `inv`, `expr`
  - palettes: `palette`, `type`, `direction`, `option`, `begin` / `end`
  - `rescale()`'s `x`, `to`, `from`

  A label function's `...` take `label_number()`'s arguments (`label_percent(style_positive = "plus")`); other helpers pass `...` on to another package and take any name (`breaks_pretty(min.n = 3)` goes to `pretty()`).
- **The calls inside a figure item's values are checked**, each by its own entry. An argument the function does not have is a warning (`element_text(sizee =)`, `sec_axis(nam =)`, `label_percent(acuracy =)`), a value of the wrong type is an error (`element_text(size = "big")`), and so is a `pkg::fn` of an installed package that has no such function (`scales::label_procent`). Before, only a table item's calls were checked.
- **ggplot2's guide arguments of before 3.5.0** (`title.position`, `label.position`, `keywidth`, `barheight`, `title.hjust`, `frame.colour`, `ticks.colour` ...) warn with the `theme()` setting each is now, rather than "no argument".
- **New type `math`**: a plotmath expression as its text, `expr: 10^.x`, written bare (`scales::label_math(10^.x)`). It is read back from the code as its text. `label_math()`, `math_format()`, `trans_breaks()` and `trans_format()` are written with their leading arguments by position, as people write them: `scales::trans_breaks("log10", function(x) 10^x)`.
- **`derive()`** in `sec_axis()` / `dup_axis()`'s `name` (`{fn: derive}`); a scale's `sec.axis` takes a formula alone (`sec.axis: ~ . / 7`), as ggplot2 does. Before, both were `!r`.
- **Fixes of the check** that the nested check brought out:
  - `as_labeller(x =)`: a figure function's `x` is its argument, not the data.
  - `scale_y_log10()`, `_sqrt()` and `_reverse()` take `scale_y_continuous()`'s `sec.axis` and `position`. Before, `sec.axis` warned.

**The generated code changes** for no existing spec: the forms above were
`!r` before (written as the R given), and a call already typed is written
as before (`scales::breaks_width(width = 4)` keeps its name).  What can
change is the check's report: a spec whose values hold a misspelt or
mistyped argument of a nested call now gets a warning or an error.

What is left (partial), clinical: a layer's data as a subset of the
figure's own object (`km[km$censored, ]`), a scale's labels built by R
(`c("BL", paste0("W", ...))`), the deprecated `guide_legend(title.position
=)`.  Examples: objects of the example (`values = cols`, `labeller =
to_string`), `Sys.Date() - 30`, grobs and rasters, `size` of line geoms
(deprecated), `pal_viridis()(5)` (a palette called).

### Round 13 (2026-11-10): titles in plotmath, labels by a function's name, a Q-Q plot's distribution

The three measures were at their ceiling (arguments 100%, examples
97.6%, clinical 99.3%).  This round adds nine everyday figures to the
clinical measure and runs a probe of 50 one-line figures
(about 110 calls: scales, facets, themes, guides, positions, stats).
They found four real gaps:

- a PK figure's titles in plotmath
- a butterfly chart's labels by `abs`
- a Q-Q plot's distribution, which tflspec typed as a text, although
  ggplot2 needs a function
- a Bland-Altman plot's lines at the data's mean +/- 1.96 SD, mapped

| Measure | Before | After |
|---|---:|---:|
| **Clinical figures, 40 (nine new, below; weighted)** | **98.9%** (uses 747 / 17 / 0) | **99.4%** (757 / 7 / 0) |
| clinical: scale_*() | 99.3% | 99.9% |
| clinical: labs | 99.1% | 100.0% |
| clinical: stat_*() (shown apart) | 97.6% | 100.0% |
| ggplot2's own examples | 97.6% (1203 / 66 / 3) | 97.6% (unchanged) |
| ggplot2's arguments (3409) and aesthetics (826), the extensions (351), scales' helpers (138) | 100% | 100% |

The new figures in the clinical measure (40 figures, 311 calls, 764 uses):

- `fig_butterfly`: AE incidence, one arm to each side, `labels = abs`, `coord_flip()`
- `fig_qq`: a normal Q-Q plot, `stat_qq()` / `stat_qq_line(line.p =)`
- `fig_bland`: a Bland-Altman plot, `aes(yintercept = mean(d) + 1.96 * sd(d))`
- `fig_fill`: a 100% stacked bar, `position_fill(vjust =)`, `after_stat(count)`
- `fig_mean_text`: the means as text, `geom_text(stat = "summary")`, `stat_summary_bin(breaks =)`
- `fig_hist_density`: a histogram, its density and the normal curve, `facet_grid(margins = TRUE)`
- `fig_ellipse`: `stat_ellipse(type =, level =, segments =)`, `stat_unique()`
- `fig_cdf_pad`: `stat_ecdf(pad = FALSE)`, an arrow by `annotate("segment")`, `dup_axis()`
- `fig_dose_prop`: dose proportionality, titles by `expression()` and `quote()`

The probe of 50 one-line figures went from 95.4% of its uses typed (206 of
216) to 98.1% (212 of 216).

Round 13:

- **A title in plotmath** reads as the call R writes. The expression is
  kept as its text and written back bare:
  - `labs(y = expression(AUC[0 - infinity] ~ (ng %.% h / mL)))` is
    `y: {fn: expression, args: {expr: "AUC[0 - infinity] ~ (ng %.% h / mL)"}}`;
    `quote()` and `bquote()` work the same way.
  - This applies to `labs()` (each of its titles), `xlab()` / `ylab()` /
    `ggtitle()`, a scale's `name`, a guide's `title` and `sec_axis()`'s
    `name`.
  - The check reads the expression: one that does not parse
    (`AUC[0-24`), or a call with another argument, is an error.
  - Before, all of these were `!r`.
- **A scale's `labels` takes a function by its name**, written bare:
  `abs` (a butterfly chart's counts), `toupper`, `tolower`, `format`, and
  scales' `percent`, `comma`, `number`, `pvalue`, `scientific`, `dollar`.
  - `labels: scales::percent` is written `scales::percent`; `labels: comma`
    is written `scales::comma`, because the package is not attached.
  - The type is `function<abs, toupper, ...>`, a set of names. A label
    that is not one of those names (`labels: Placebo`) is still a label.
  - The same applies to `sec_axis()`'s `labels`.
- **`stat_qq()` / `stat_qq_line()`'s `distribution` is a function**,
  given by its name and written bare (`qnorm`, `qt` with `dparams: {df:
  5}`, `stats::qexp`), or a function written out.
  - Before, it was typed as a text, so `distribution: qnorm` was written
    `"qnorm"`, which ggplot2 cannot call (it stops at the draw).
- **A mapping takes a summary of the data at its top**: `mean()`,
  `median()`, `min()`, `max()`, `sum()`, `quantile()`.
  - Inside an expression it also takes `sd()`, `var()`, `quantile()`,
    `IQR()` and `mad()`.
  - So a Bland-Altman plot's lines are typed:
    `yintercept: mean(m2 - m1) + 1.96 * sd(m2 - m1)`.

**The generated code changes** for one existing form: `distribution:
qnorm` of `stat_qq()` / `stat_qq_line()` / `geom_qq()` / `geom_qq_line()`
was written `distribution = "qnorm"`, which does not draw. It is now
written `distribution = qnorm`. Two other forms were text before and are
now written bare:

- a scale's `labels:` given as exactly one of the names above
- `oob: squish` (now `scales::squish`)

A single label equal to one of those names would have been a one-label
vector before. No template, snapshot or test of this repo writes any of
these forms.

What is left (partial), clinical: a layer's data as a subset of the
figure's own object (`km[km$censored, ]`), a scale's labels built by R
(`c("BL", paste0("W", ...))`), the deprecated `guide_legend(title.position
=)`.  Probe: a reference line at a summary of an object (`yintercept =
mean(d$y)`, the data's own object), labels by `paste("Visit", 1:6)`,
`guide_legend(byrow =)` (deprecated since 3.5.0).

### Round 14 (2026-11-11): what programmers build of constants

The three measures were at their ceiling (arguments 100%, examples
97.6%, clinical 99.4%).  This round adds ten everyday figures to the
clinical measure and runs two probes of one-line figures (85 figures,
151 calls).  They found that the gaps left are values built of
constants in the figure's own code:

- a scale's labels by `paste0()` / `sprintf()` (`labels = paste0("W", seq(0, 24, by = 4))`)
- `xlim(c(0, 250))`, which was read as R as a whole call
- reference lines with a legend, whose `data` is `data.frame(y = c(20, -30), what = c(...))`
- a logistic fit's `method.args = list(family = binomial)`
- colours by `RColorBrewer::brewer.pal()` or `viridisLite::viridis()`, and by `setNames(c(...), c(...))`
- a CI band kept in its range, `aes(ymin = pmax(lower, 0))`, and a t-based CI, `aes(ymin = mean - qt(0.975, n - 1) * se)`

| Measure | Before | After |
|---|---:|---:|
| **Clinical figures, 50 (ten new, below; weighted)** | **97.7%** (uses 947 / 13 / 1) | **99.4%** (955 / 6 / 0) |
| clinical: geom_*() | 98.3% | 99.1% |
| clinical: scale_*() | 95.4% | 99.8% |
| clinical: stat_*() (shown apart) | 100.0% | 100.0% |
| Probes, 85 one-line figures (not committed) | 94.7% of uses (249 / 13 / 1) | 99.2% (261 / 2 / 0) |
| ggplot2's own examples | 97.6% (1203 / 66 / 3) | 97.6% (1204 / 65 / 3) |
| ggplot2's arguments (3409) and aesthetics (826), the extensions (351), scales' helpers (138) | 100% | 100% |

(The examples gain `labs(alt = paste("...", "..."))`: a text built of
constants is a text where one goes.)

The new figures in the clinical measure (50 figures, 391 calls, 961 uses):

- `fig_pie`: best overall response as pies, `coord_polar(theta = "y", direction = -1)`, `theme_void()`
- `fig_lab_panels`: lab values by parameter, `facet_wrap(strip.position = "left", labeller = labeller(PARAM = label_wrap_gen(20)))`, labels by `paste0()`, `labs(tag =)`, inward ticks
- `fig_dot`: `geom_dotplot(binaxis = "y", stackdir = "center")` with the median as a crossbar
- `fig_calendar`: first and last doses on a date axis, `date_breaks` / `date_labels` / `date_minor_breaks`
- `fig_bubble`: exposure and response, `scale_size_area()`, `transform = "log10"`, `guide_legend(override.aes =)`
- `fig_heat_text`: AE incidence as a heat map with its numbers, `scale_fill_distiller()`, `guide_colourbar(position = "bottom")`
- `fig_profile`: subject profiles, `facet_grid(rows = vars(), switch = "y")`, the y axis on the right
- `fig_area`: counts stacked in reverse, `coord_flip()`, `legend.title.position`, `aspect.ratio`
- `fig_er_logit`: a logistic exposure-response fit, `method.args = list(family = binomial)`, `xlim(c(0, 250))`, `RColorBrewer::brewer.pal()`
- `fig_spider_ref`: reference lines with a legend from `data.frame()`, a band by `pmax()`, colours by `setNames()`

Round 14:

- **Texts built of constants** are typed where texts go, as numbers
  written as arithmetic are (round 10): `!r paste0("W", seq(0, 24, by =
  4))`, `!r sprintf("Day %d", 1:10)`, `!r c("BL", paste("Week", c(4,
  8)))` count as a `list<string>`, and one of length one
  (`sprintf("N = %d", 120L)`) as a `string`.
  - The functions are `c()`, `paste()`, `paste0()`, `sprintf()`,
    `format()`, `formatC()`, `seq()`, `seq_len()`, `rep()`, `rev()`,
    `toupper()`, `tolower()`, `trimws()`, `round()`, `:` and the
    arithmetic, over constants, `LETTERS`, `letters`, `month.abb` and
    `month.name` (`.schema_r_texts()`); a sequence of at most 10000.
  - The SPEC keeps them as written.  The check evaluates them: one that
    does not evaluate (`sprintf("Day %d", 1.5)`) is an error, as the
    code would stop there.  A column or an object in it is R, as before.
- **`xlim(c(0, 52))`** reads as `limits: [0, 52]`, written `xlim(0, 52)`.
  An open end is written `NA` (`ylim(-5, NA)`), not `NA_real_`.
- **A layer's `data` takes a table of constants**:
  `{fn: data.frame, args: {y: [20, -30], what: [PD, PR]}}`, written
  `data.frame(y = c(20, -30), what = c("PD", "PR"))`.  The check says
  when its columns' lengths do not fit (`y 3, g 2`).  (In YAML, quote a
  column named `y`, `n`, `yes` or `no`, or read the spec with tflspec's
  reader, which keeps them as names.)
- **A glm's family in `method.args`** is its function: `method.args =
  list(family = binomial)` reads as `{family: binomial}` and is written
  bare; a link is the family's call, `{family: {fn: binomial, args:
  {link: probit}}}`.  The names are `binomial`, `gaussian`, `Gamma`,
  `inverse.gaussian`, `poisson`, `quasibinomial`, `quasipoisson` and
  `quasi`.
- **Colours by a palette of RColorBrewer or viridisLite** (both come
  with ggplot2): `values` / `colours` take `{fn: RColorBrewer::brewer.pal,
  args: {n: 3, name: Dark2}}` and `viridisLite::viridis()` / `magma()` /
  `inferno()` / `plasma()` / `cividis()` / `turbo()`, written
  `RColorBrewer::brewer.pal(3, "Dark2")`.  A function the package does
  not have is an error.
- **`setNames(c("grey40", "red"), c("Placebo", "Drug"))`** reads as the
  map `{Placebo: grey40, Drug: red}`, written `c(Placebo = "grey40", Drug =
  "red")`.  Names from an object stay R.
- **A mapping takes `pmax()`, `pmin()`, `cumsum()`, `qt()` and
  `qnorm()` at its top and inside**: `ymin: pmax(lower, 0)`, `ymin: mean
  - qt(0.975, n - 1) * se`.

**The generated code changes** for one existing form: `method.args:
{family: binomial}` (any of the names above) was written `family =
"binomial"` and is now written `family = binomial`.  `glm()` takes both,
so the fit is the same.  No template or snapshot of this repo writes it;
one test (`test-fig-ggplot2.R`) was updated.

What is left (partial), clinical: a layer's data as a subset of the
figure's own object (`km[km$censored, ]`), colours named by an object
(`setNames(cols, arm)`), the deprecated `guide_legend(title.position =)`.
Probes: date breaks by `seq(as.Date(...), by = "1 week", ...)` (a date
scale's `date_breaks: 1 week` is the typed form), the deprecated
`guide_legend(byrow =)`.

### Round 15 (2026-11-12): an older program's spellings, read as ggplot2 4.0 writes them

The measures were at their ceiling, and the gaps left (round 14) were R
of the figure's own objects.  What a statistical programmer brings into a
SPEC most often is not a new figure but an old program: code written for
ggplot2 before 3.4 / 3.5, which ggplot2 4.0 still draws (with a
deprecation warning) but which tflspec read as written -- untyped, flagged,
or a "no argument" warning of the check.  This round adds eight such
figures to the clinical measure (`fig_old_km`, `fig_old_forest`,
`fig_old_mean`, `fig_old_pct`, `fig_old_cdf`, `fig_old_box`,
`fig_old_heat`, `fig_old_waterfall`: the clinical figures as an older
program writes them) and reads their spellings as ggplot2 4.0 writes them
(`R/fig_legacy.R`), only where ggplot2 itself takes the old spelling as
the new, so the figure draws the same.

| Measure | Before | After |
|---|---:|---:|
| **Clinical figures, 58 (eight new, weighted)** | **97.9%** (uses 1051 / 26 / 3) | **99.6%** (1080 / 3 / 0) |
| clinical: geom_*() | 96.9% | 99.1% |
| clinical: scale_*() | 98.5% | 99.9% |
| clinical: theme() | 99.4% | 100.0% |
| clinical: guides | 87.5% | 100.0% |
| clinical: stat_*() (shown apart) | 95.8% | 100.0% |
| clinical, the 50 figures of round 14 alone (uses) | 955 / 6 / 0 | 958 / 3 / 0 |
| ggplot2's own examples | 97.6% (1204 / 65 / 3) | 97.8% (1207 / 62 / 3) |
| ggplot2's arguments (3409) and aesthetics (826), the extensions (351), scales' helpers (138) | 100% | 100% |

(The round 14 figures gain `guide_colourbar(title.position = "top")` of
three heat maps; the examples `geom_hline(size =)` and
`geom_segment(size =)`.)

Round 15, read from code (`tfl_args_from_r()`, a figure's terms):

- **A line's `size` is its `linewidth`** in the layers whose geom renames
  it (ggplot2's `rename_size`, and `size` no aesthetic of its own):
  `geom_line()`, `geom_step()`, `geom_hline()` / `_vline()`,
  `geom_errorbar()`, `geom_tile()`, `geom_ribbon()`, `stat_ecdf()`,
  `stat_summary(geom = "line")` ...; `element_line()` and
  `element_rect()`'s `size`.  Not a point's or a text's size, not
  `geom_boxplot()`'s (an aesthetic too), not a bar's (ggplot2 4.0 drops
  it), not when `linewidth` is given or mapped.  The check's warning for
  a SPEC that writes it says so: "geom_line(size = ) is the line's width:
  linewidth since ggplot2 3.4.0" (before: "geom_line has no argument
  `size`").
- **`stat_summary(fun.y =, fun.ymin =, fun.ymax =)`** (and
  `stat_summary_bin()`) are `fun`, `fun.min`, `fun.max`.
- **A stat's variable by `..count..` or `stat(count)`** is `after_stat()`
  of the whole value, as ggplot2 evaluates it: `aes(y = ..count.. /
  sum(..count..))` is `after_stat(count/sum(count))`.
- **`aes_string(x = "AVISITN", y = "AVAL")`** is `aes(x = AVISITN, y =
  AVAL)` when every value is a text that is R.
- **`geom_errorbarh(height =)`** is `geom_errorbar(width =, orientation =
  "y")`, what ggplot2 4.0's `geom_errorbarh()` calls (a forest plot's bars);
  `tfl_args_from_r("geom_errorbarh", ...)` keeps the function asked for.
- **A guide's arguments of before 3.5.0 are its `theme`**, as ggplot2
  sets them: `guide_legend(title.position = "top", keywidth = 2,
  label.hjust = 0.5)` is `guide_legend(theme = theme(legend.title.position
  = "top", legend.key.width = unit(2, "lines"), legend.text =
  element_text(hjust = 0.5)))`; `title.hjust` / `title.theme`,
  `label.position`, `byrow`, `keyheight`, `barwidth` / `barheight` (in
  `default.unit`), `label = FALSE`, `frame.*`, `ticks.*`, `axis.*`.  A
  setting the guide's `theme` has wins; `ticks = FALSE` / `axis = FALSE`
  (which ggplot2 4.0 does not set) and an object where a number goes are
  left as written, with the check's warning.
- **`guides(fill = FALSE)`, a scale's `guide = FALSE`** are `"none"`.
- **`theme(legend.position = c(0.8, 0.2))`** is `legend.position =
  "inside", legend.position.inside = c(0.8, 0.2)`;
  **`legend.title.align` / `legend.text.align`** the element's `hjust`
  (`legend.title = element_text(hjust = 0.5)`, added to an
  `element_text()` given).
- **`expand_scale()`** is `expansion()`.

The SPEC is read in the new form, so the generated code is written in it;
**no code generated from an existing SPEC changes** (the writer is
untouched, and a SPEC holding an old spelling is written as before, with
the check's warning).

What is left (partial), clinical: a layer's data as a subset of the
figure's own object (`km[km$censored, ]`; `~ subset(.x, censored)` is the
typed form), colours named by an object (`setNames(cols, arm)`).

### Round 16 (2026-11-13): a program's own objects, a whole program read

What round 15 left was R of the figure's own objects (`position = pd`,
`values = cols`, `theme(axis.text.x = no_x)`), and a statistical
programmer's figure is a program, not one call: the objects it makes once
and uses in several calls, the plot built in steps, several plots
arranged by patchwork, `ggsave()`'s size.  `tfl_args_from_r()` read one
call, so each of those objects stayed `!r`.  The new
`tfl_fig_content_from_r()` (`R/fig_program.R`) reads the program into a
figure report's content and its data part; the two measures read a call
with its page's objects of constants made before it, as it does.  Four
new clinical figures, written as a program writes them (`fig_prog_mean`,
`fig_prog_forest`, `fig_prog_waterfall`, `fig_prog_cdf`: one dodge for
three layers, the arms' colours by `setNames(..., arm)`, the visits'
breaks and labels, a study theme `theme_bw() + theme(...)` added by name,
the ratio axis' breaks, an `element_blank()` and an `arrow()` made once).

| Measure | Before | After |
|---|---:|---:|
| **Clinical figures, 62 (four new, weighted)** | **99.0%** (uses 1129 / 23 / 0) | **99.7%** (1150 / 2 / 0) |
| clinical: geom_*() | 98.7% | 99.1% |
| clinical: scale_*() | 98.6% | 100.0% |
| clinical: theme() | 99.9% | 100.0% |
| clinical: labs | 99.6% | 100.0% |
| clinical: stat_*() (shown apart) | 99.9% | 100.0% |
| clinical, the 58 figures of round 15 alone (uses) | 1080 / 3 / 0 | 1081 / 2 / 0 |
| **ggplot2's own examples** | **97.8%** (1207 / 62 / 3) | **98.5%** (1230 / 39 / 3) |
| examples: theme() | 97.0% | 100.0% |
| examples: facets | 93.3% | 96.0% |
| examples: scale_*() | 97.7% | 98.2% |
| ggplot2's arguments (3409) and aesthetics (826), the extensions (351), scales' helpers (138) | 100% | 100% (rerun, unchanged) |

(The round 15 figure gaining: `fig_km`'s `scale_colour_manual(values =
setNames(c(...), arm))`, `arm` an object of constants of the page.  The
examples: `red_text` / `red_line` of `theme()` and `theme_sub_axis_bottom()`,
`dodge` of `geom_col()` / `geom_errorbar()`, `cols` of
`scale_colour_manual()`, `to_string` of the labellers, `q10` of
`geom_quantile()`, `my_arrow` of a guide's theme.)

Round 16:

- **`tfl_fig_content_from_r(code)`**: a ggplot2 program (text, lines or
  an `.R` file) as `list(data = list(source = "code", steps), content)`.
  - An object of constants is read in place of its name: `pd <-
    position_dodge(0.3)` then `geom_line(position = pd)` is `position:
    {fn: position_dodge, args: {width: 0.3}}`; `cols <- c(Placebo =
    "grey40", ...)` the map of colours; `my_theme <- theme_bw() +
    theme(...)` then `+ my_theme` its terms.  A value of constants is built
    of constants, the program's other objects of constants, and ggplot2's,
    scales', grid's, patchwork's, RColorBrewer's, viridisLite's and the
    extensions' exports and base R's value builders (`c()`, `setNames()`,
    `seq()`, `paste0()`, `range()`, `unit()`, arithmetic ...); `aes()`,
    `vars()`, a formula and a function written out (its body of
    constants) are too.  Not `ggplot()`, `Sys.Date()`, `nrow()` or any
    function of the data.
  - A name inside `aes()` / `vars()` / `after_stat()` is a column, never
    replaced; an object's part (`cols[1:2]`, `df$colour`) stays R.  An
    object whose name is left somewhere stays in the data part.
  - The plot: a `+` chain from `ggplot()` / `ggsurvfit()` / `ggcuminc()`,
    bare or assigned, and `p <- p + ...`; the plot printed or saved last
    is the figure.  `theme_set(theme_bw())` before it is its first term.
  - Plots arranged by patchwork (`p_km / p_risk`, `p1 | p2`, `p1 + p2`,
    `wrap_plots(p1, p2, ncol = 1)`, `+ plot_layout()`, `+
    plot_annotation()`, `& theme()`) are named plots (`p_km` is `km`) and
    `wrap_plots`.
  - `ggsave()`'s width / height (in its `units`, as inches), `dpi`, the
    file and its format are the `rtfplot` item (`render_width`,
    `render_height`, `render_dpi`, `format`, `file`).
  - Every other line is the data part, one code step in the program's
    order; `library()` and `print()` are left out.
  - The attributes `objects` (the names read in place) and `problems`
    (`tfl_schema_check()` of each item, with its position).
- **Numbers by base R's functions of numbers** count as numbers where a
  list of numbers goes (`.schema_r_numbers()`): `seq(0.05, 0.95, by =
  0.05)`, `range(c(0.25, 4))`, `rev()`, `sort()`, `min()` / `max()`,
  `log10()` ..., `rep()`; before only arithmetic, `c()` and `:`.  The
  SPEC keeps them as written; no generated code changes.
- `dev/spec-coverage-ggplot2-examples.R` reads a call with its page's
  objects of constants made before it.

**No code generated from an existing SPEC changes**: the writer is
untouched.  Code read through `tfl_fig_content_from_r()` writes the
objects' values in place (`position = position_dodge(width = 0.3)` in
each layer), so it draws the same.

What is left (partial), clinical: a layer's data as a subset of the
figure's own object (`km[km$censored, ]`, `sw[sw$ongoing, ]`; typed as
`~ subset(.x, censored)`).  Examples: objects of the data
(`states_map$long`, `tidy(ci)`, `df2$lineend`), `Sys.Date() - 30`,
grobs and rasters, a labeller in plotmath (`alpha^.(vs)`),
`position_rank()` / `guide_describe()` (not ggplot2 4.0.3 exports).

### Round 17 (2026-11-15): a tidyverse program, read whole and drawn again

Round 16 read a program; it did not read the way most programs are
written now: the data piped into `ggplot()`.  `adlb %>% filter(PARAMCD
== "ALT") %>% ggplot(aes(...)) + ...` was "no plot: no ggplot() in the
code", and so was a `ggsurvfit()` with its fit piped in.  A fifth
measure, `dev/spec-coverage-ggplot2-program-measure.R`, takes 19 clinical
programs written in the tidyverse's way for it
(`dev/spec-coverage-ggplot2-programs.R`, made-up ADaM-like data: lab
profiles, mean +/- SE, waterfall, KM by ggsurvfit and as a data frame,
forest, CDF, heat map, swimmer, histogram, box plot, two plots by
patchwork), reads each with `tfl_fig_content_from_r()`, writes the
content back as the figure's code (what a figure report generates), runs
that code on the same data and compares the figure with the program's
own: the layers' data, the axes' labels, the plot's labels and its
complete theme.  One row a program (`inst/dev/spec-coverage-ggplot2-programs.csv`);
a program counts 1 when it reads, runs and draws the same with no value
of R and no problem of the check, 0.5 when it draws the same with values
of R or warnings, 0 otherwise.

| Programs measure (19 programs) | Before | After |
|---|---:|---:|
| **score** | **23.7%** | **100.0%** |
| read by tfl_fig_content_from_r() | 9 | 19 |
| the code written back runs | 8 | 19 |
| draws the same | 8 | 19 |
| items' values typed / R | 94 / 11 | 241 / 0 |
| problems of the check (errors) | 2 | 0 |

The other measures were rerun with ggplot2 4.0.4 and came out unchanged:
the clinical figures 99.7% (uses 1150 / 2 / 0), ggplot2's own examples
98.5% (1230 / 39 / 3), the arguments (3409), aesthetics (826),
extensions (351) and scales' helpers (138) 100%.

Round 17 (`R/fig_program.R`):

- **The data piped into the plot** (`%>%`, the native `|>`, magrittr's
  `.` as `ggplot(data = ., ...)`), or computed in `ggplot()`'s own
  `data` (`ggplot(data = fst %>% mutate(...))`, `adlb[adlb$PARAMCD ==
  "ALT", ]`), is an object of the data part, `plot_data` (`p_data` for a
  plot `p`; a name the program uses is not taken), and the item names it.
  `ggsurvfit()`'s fit piped in is `plot_fit`.
- **A layer's data that is a part of the plot's** is its formula, `~
  subset(.x, censored)`: `km[km$censored, ]`, `subset(km, censored)`,
  `km %>% filter(censored, time > 0)` (`censored & time > 0`),
  `dplyr::filter(km, censored)` and magrittr's function `. %>%
  filter(censored)`.  Any other data computed in a layer is an object of
  the data part (`alt_geom_point <- adlb %>% filter(AVAL > 40)`).  This
  closes round 16's last clinical partial in a program (the clinical
  measure reads one call, so it still counts `km[km$censored, ]` there).
- **Terms as ggplot2 adds them**: a list of terms (`+ list(labs(...),
  theme_bw())`, or an object of them, `ref_lines <-
  list(geom_hline(...), geom_vline(...))`), `+ NULL`, `{ }`, `if (flag)
  term [else term]`, and a step `if (show_ci) { p <- p + geom_ribbon(...)
  }`, when the flag is a constant of the program: the branch it takes,
  the flag read in place.  A condition of the data stays R.
- **`theme_update()`** after `theme_set()` (or alone, on ggplot2's
  default theme) is the plot's theme with those settings.
- **`ggplot2::` before a call** is dropped (the figure's code attaches
  ggplot2); before, `ggplot2::aes()` was an error of the check
  ("an !r expression").
- `R/fig_content.R`: a list of a function's arguments (`x_scales`,
  `method.args` ...) whose values include numbers or texts built of
  constants (`list(breaks = seq(0, 60, by = 12))`) is a map still, the
  number R the check judges; before, the whole list was R.

**No code generated from an existing SPEC changes**: the writer is
untouched.  What changes is how a program is read.

What is left: a condition of the data (`if (nrow(d) > 10)`), plots made
in a function or a loop, `%+%`, `last_plot()`.

### Round 18 (2026-11-16): a plot made by a function of the program, `%+%`, `last_plot()`

Round 17 left plots made in a function.  A programmer who draws the same
figure for several parameters writes the plot once, as a function of the
program, and calls it (`lab_mean(adlb, "ALT") / lab_mean(adlb, "AST")`):
that program was "no plot: no ggplot() in the code".  Four programs join
the programs measure (`dev/spec-coverage-ggplot2-programs.R`): a plot
function called twice and stacked by patchwork, its data summarised inside
it and a default built of another argument; a function given its columns
by name (`.data[[yvar]]`, `!!sym(colvar)`); one given a column bare (`{{ y
}}`) and a layer's settings (`...`); a plot drawn again on other data
(`p_alt %+% ast`) and finished on `last_plot()`.

| Programs measure | Before | After |
|---|---:|---:|
| **score (23 programs)** | **82.6%** | **100.0%** |
| read by tfl_fig_content_from_r() | 20 | 23 |
| the code written back runs | 19 | 23 |
| draws the same | 19 | 23 |
| items' values typed / R | 248 / 0 | 289 / 0 |

The 19 programs of round 17 are unchanged (100%).  The arguments',
aesthetics', ggplot2's examples' and clinical figures' measures read one
call, which this round does not change (rerun below).

Round 18 (`R/fig_program_fn.R`, `R/fig_program.R`):

- **A plot function of the program** (`f <- function(...) { ... ggplot()
  ... }`): each call, bare, assigned, in `print()`, `ggsave(plot =)` or a
  patchwork arrangement, is read as the lines the function runs, its
  arguments (or its defaults, built of the others) in place of its
  formals; the expression it returns (`return()`, `invisible()`,
  `print()`, its last line) is the plot.  Its local objects are named for
  the call by its first text argument (`d` of `lab_mean(adlb, "ALT")` is
  `d_alt`, a line of the data part), so two calls keep their data apart
  and the plots are named `lab_mean_alt`, `lab_mean_ast`.
- **Columns named by an argument** inside `aes()` / `vars()`:
  `.data[[yvar]]`, `!!sym(yvar)` (`rlang::sym`, `ensym`, `as.name`) with
  `yvar = "CHG"`, and `{{ y }}` with `y = AVAL` given bare, are the
  column (`y: CHG`); a bare name there stays a column, never the argument.
  `...` is the arguments given at the call (`geom_boxplot(...)` with
  `width = 0.5`).
- A call inside a loop (`for`, `lapply()`, `purrr::map()` ...) is not
  read: it stays in the data part, and so does the function's definition
  (kept only while something there calls it).
- **`p %+% ast`** is `p`'s terms with `ast` as `ggplot()`'s data
  (`p %+% geom_point()`, a term, as `+`); **`last_plot()`** is the plot
  made last.

**No code generated from an existing SPEC changes**: the writer is
untouched.  What changes is how a program is read.

What is left: a condition of the data (`if (nrow(d) > 10)`), a figure
per value of a loop (several figures from one program), a plot function
that calls itself or builds its terms by `Reduce()`.

### Round 19 (2026-11-17): a layer's rows of a data by name, 2-d bins by axis, label_bquote()

What the clinical figures' measure had left were its two last partial
uses, both a layer's data that is rows of a data by its name (`km[km$censored, ]`
for a KM plot's censor marks, `sw[sw$ongoing, ]` for a swimmer's arrows):
read one call at a time, outside a program, the data is not the plot's,
so round 9's formula `~ subset(.x, censored)` does not fit, and the value
stayed R.  ggplot2's own examples had two more of the same kind of gap
(a 2-d bin's `bins = list(x = 30, y = 10)`, `label_bquote(alpha^.(vs))`).

| Measure | Before | After |
|---|---:|---:|
| **Clinical figures, 62 (weighted)** | **99.7%** (uses 1150 / 2 / 0) | **100.0%** (1152 / 0 / 0) |
| geom (clinical) | 99.1% | 100.0% |
| **ggplot2's own examples** | **98.5%** (1230 / 39 / 3) | **98.6%** (1234 / 35 / 3) |
| facet (examples) | 96.0% | 97.9% |
| geom (examples) | 98.8% | 98.9% |
| arguments (3409) and aesthetics (826) | 100.0% | 100.0% |
| programs (23) | 100.0% | 100.0% |

(R 4.3.3, ggplot2 4.0.4; the "before" is this branch with `next` merged,
before the round's commit.)

Round 19 (`R/fig_layer_data.R`):

- **A layer's rows of a data by its name**: `data: {fn: subset, args:
  {x: km, subset: censored}}`, written `subset(km, censored)`, a new
  alternative of a layer's `data` (`call<data.frame, subset>`, 26 cards
  and the `layer` kind).  Read from `subset(km, censored)`,
  `km[km$censored, ]` (`km$` taken off the columns) and
  `dplyr::filter(km, censored, time > 0)` (the conditions joined by `&`).
  The rows drawn are the same: a row whose condition is NA is not drawn
  either way.  A condition must be TRUE / FALSE as written (a comparison,
  `&`, `!`, `is.na()`, `%in%`, `grepl()` ... or a column); rows by number
  or order (`km[1:3, ]`, `km[order(km$time), ]`), an object of the program
  (`km[keep, ]`) and `filter()`'s own arguments (`.by`) stay R.  The check
  says an error for another argument, a name that is no name, or a
  condition that does not parse.  The programs' reader shares the same
  reading (`.fig_data_rows()`); it no longer takes rows by order for a
  condition (`pd[order(pd$x), ]` was `~ subset(.x, order(x))`).
- **A 2-d bin's one value an axis**: `bins` / `binwidth` of
  `geom_bin_2d()`, `geom_hex()`, `stat_bin_2d()`, `stat_bin_hex()`,
  `stat_summary_2d()`, `stat_summary_hex()` take `{x: 30, y: 10}`, written
  `list(x = 30, y = 10)` (a named vector would be taken by position), and
  `[30, 10]`.  A 1-d bin is not by axis (`geom_histogram(bins = list(x =
  30))` stays R).
- **`label_bquote()`'s `rows` / `cols` / `default`** are a plotmath
  expression written bare (`math|tilde`): `{fn: label_bquote, args: {rows:
  "alpha^.(vs)"}}` is `label_bquote(rows = alpha^.(vs))`, and `cols:
  '.(am) ~ "transmission"'` a formula.  Before, `!r`.

**Code generated from an existing SPEC does not change.**  Code read from
R does: `geom_point(data = km[km$censored, ])` is now written
`geom_point(data = subset(km, censored))` (`test-fig-legacy.R`'s case
updated).

What is left in ggplot2's own examples: values of the example's objects
(`breaks = price_bins`, `data = tidy(ci)`, `lineend = df2$lineend`), grobs
and rasters (`grid::circleGrob()`), today's date (`Sys.Date() - 30`),
`guide_axis_stack()`'s guides by position, `stat_manual()`'s quoted
expression and an `expand_limits()` of a data frame.

### Round 20 (2026-11-18): grid's grobs, guide_axis_stack()'s guides by position

The measures were at their ceiling but for what ggplot2 draws that is not
ggplot2's own: a grob of grid.  A forest plot's "<- Favours drug" and
"Favours placebo ->" under the axis are most often written
`annotation_custom(grid::textGrob(...))` with `coord_cartesian(clip =
"off")`, a box round a figure's statistics `grid::roundrectGrob()`, a
swimmer plot's key of the ongoing arrow `guide_custom(grid::segmentsGrob(...))`.
`annotation_custom()`'s and `guide_custom()`'s `grob` was `r` only: the
SPEC had `!r grid::textGrob("Favours drug", ...)`, untyped and unchecked
(a typed call was an error).  Two clinical figures that write them are
added to the clinical measure (`fig_forest_favours`, `fig_swimmer_key`:
64 figures), and grid's grobs are measured apart (as scales' helpers are),
each argument written in `annotation_custom(grob = )`, gpar()'s in a
textGrob's `gp`.

| Measure | Before | After |
|---|---:|---:|
| **Clinical figures, 64 (weighted)** | **99.7%** (uses 1178 / 4 / 0) | **100.0%** (1182 / 0 / 0) |
| guide (clinical) | 90.0% | 100.0% |
| labs and annotation_*() (clinical) | 99.1% | 100.0% |
| **ggplot2's own examples** | **98.6%** (1234 / 35 / 3) | **98.8%** (1239 / 30 / 3) |
| guide (examples) | 89.7% | 96.9% |
| labs and annotation_*() (examples) | 98.3% | 98.8% |
| **grid's grobs (11 functions, 81 arguments; new)** | **0.0%** (81 no) | **100.0%** (81 yes) |
| arguments (3409) and aesthetics (826) | 100.0% | 100.0% |
| programs (23) | 100.0% | 100.0% |

(R 4.6.2, ggplot2 4.0.4; the "before" is this branch with `next` merged,
before the round's change, measured with the new figures and rows.
Weights of grid's grobs: textGrob() and gpar() 2, the others 1.)

Round 20:

- **grid's grobs as a typed value** (`R/spec_figure.R`, kind `grob`):
  `textGrob()`, `rectGrob()`, `roundrectGrob()`, `circleGrob()`,
  `linesGrob()`, `polylineGrob()`, `segmentsGrob()`, `pointsGrob()`,
  `polygonGrob()`, `nullGrob()` and `gpar()` are entries by `grid::fn`
  (`tfl_schema("grid::textGrob")`), their arguments typed in
  `inst/fig/gg_args.csv` (40 rows: `label`, `x` / `y` as a number or a
  unit, `just`, `hjust`, `rot`, `default.units`, `gp` a `gpar()`, `arrow`,
  `pch`, `size`, `r`; gpar()'s `col`, `fill`, `alpha`, `lty`, `lwd`,
  `fontsize`, `fontface`, `fontfamily`, `lineheight` ...).
  `annotation_custom()`'s and `guide_custom()`'s `grob` take `call<textGrob,
  rectGrob, ...>|r`: `{fn: grid::textGrob, args: {label: Favours drug, x:
  0.25, gp: {fn: grid::gpar, args: {fontsize: 9}}}}`, written
  `grid::textGrob("Favours drug", x = 0.25, gp = grid::gpar(fontsize = 9))`
  (the label by position; `grid::` always, so the code needs no
  `library(grid)`).  Read from `grid::textGrob(...)` and from `textGrob(...)`
  bare (grid attached).  The check says a grob's or gpar()'s unknown
  argument (`gpar(colr = )` warns), a value of the wrong type
  (`textGrob(rot = "up")`, `gpar(fontface = "heavy")` errors) and a
  function grid has not.  Another function's grob (`ggplotGrob(p)`, a
  table's) and a grob by its object's name stay R.
- **guide_axis_stack()'s guides after the first, by position**:
  `guide_axis_stack("axis", guide_axis(cap = "both"))` reads as `{first:
  axis, guides: [axis, {fn: guide_axis, args: {cap: both}}]}` (the card's
  positional `...`, key `guides`), and is written back by position; the
  guides' calls are checked (`guide_axis(capp = )` warns).  Before, the
  whole guide was R.  A card's positional `...` inside a value (not only
  an item's, `xlim(0, 52)`) is read and written so generally
  (`.fig_positional_dots()`).

**Code generated from an existing SPEC does not change.**  Code read from
R keeps its text: `annotation_custom(grid::textGrob("Favours drug"))` is
written `annotation_custom(grob = grid::textGrob("Favours drug"))`, as any
argument read by position is named; `textGrob()` bare is written
`grid::textGrob()`.

What is left in ggplot2's own examples: values of the example's objects
(`breaks = price_bins`, `data = tidy(ci)`, `annotation_custom(grob = g)`,
`lineend = df2$lineend`), a raster, today's date (`Sys.Date() - 30`),
`stat_manual()`'s quoted expression and an `expand_limits()` of a data
frame.

### Round 21 (2026-11-19): the extension packages' own examples, through a SPEC and back

The extensions were measured by their arguments only (351, 100%): whether
a SPEC can name each and the check types it.  Read the other way -- what
the extensions' users write, read as a SPEC, checked, written back and
drawn the same -- they were not.  `dev/spec-coverage-ggplot2-examples.R
out.csv --ext` now does that with the examples of the help pages of
ggsurvfit, ggrepel, ggh4x, ggtext, ggnewscale and patchwork (read from the
installed packages, not copied; a patchwork compared plot by plot, with its
layout and annotation): 170 calls of a function in `ext_scope`
(`inst/dev/spec-coverage-ggplot2-ext-examples.csv`).  Seven more clinical
figures are added to the clinical measure (a volcano plot of AE risk, an
ROC curve, a 100% bar of best response with counts, an AE time course
with a week axis by `sec_axis()`, change from baseline +/- 95% CI dodged,
a histogram of percent by arm, a lab shift plot on log axes): 71 figures,
all read, checked and drawn the same before this round's change too.

| Measure | Before | After |
|---|---:|---:|
| **The extensions' own examples (new)** | **78.5%** (uses 233 / 19 / 47 of 299) | **95.7%** (uses 312 / 11 / 12 of 335) |
| ggsurvfit | 97.3% | 100.0% |
| ggrepel | 95.0% | 100.0% |
| ggh4x | 33.9% | 94.5% |
| ggtext | 96.4% | 100.0% |
| patchwork | 76.4% | 87.7% |
| **Clinical figures, 71 (weighted; 64 before)** | **100.0%** (uses 1318) | **100.0%** (1318 / 0 / 0) |
| ggplot2's own examples | 98.8% | 98.8% |
| arguments (3409), aesthetics (826), the extensions (351), scales' helpers (138), grid's grobs (81) | 100.0% | 100.0% |

(R 4.3.3, ggplot2 4.0.4, ggsurvfit 1.2.1, ggrepel 0.9.8, ggh4x 0.3.1,
ggtext 0.2.0, ggnewscale 0.5.2, patchwork 1.3.2.  More uses after: a call
read as R whole before is read now, each of its arguments a use.
ggnewscale's examples call none of its functions in a way the measure
judges.)

Round 21:

- **ggh4x's facets by their bare names** (`facet_grid2()`,
  `facet_wrap2()`, `facet_nested()`, `facet_nested_wrap()`, the package
  attached): before, a call of an extension's function bare could not have
  its positional arguments named (`.fig_find_fun()` looked in ggplot2,
  ggsurvfit, patchwork and scales only) and was R whole; now ggh4x's,
  ggrepel's, ggtext's and ggnewscale's are found too.  Their variables
  read as ggplot2's facets' are: `facet_grid2(cyl ~ drv)` as `{rows: cyl,
  cols: drv}`, `facet_nested_wrap(vars(cyl, drv))` as `{facets: [cyl,
  drv]}` (`.fig_facet_base()`), written back `vars(...)` as facet_grid()'s.
  A one-sided formula is the columns' variables, as ggplot2 takes it:
  `facet_grid(~ cyl)` and `facet_nested(~ vs + cyl)` read as `{cols: ...}`
  (before: `rows: !r ~cyl`).  facet_nested_wrap()'s `facets` and the facet
  kind's `rows` / `cols` take `call<vars>|list<column>|column` as
  facet_grid()'s card does.
- **An extension's call inside a value is typed**: a layer's `position`
  takes `call<position_*>` (ggrepel's `position_nudge_repel(x = ...)`;
  before any call, so a call of another function passed the check; nine
  geom cards and the layer kind), its nudge `x` / `y` a number or one a
  row; `ggsurvfit(theme = )`, `add_risktable(theme = )` and patchwork's
  `theme` take `call<theme, theme_*>` (`{fn: theme_risktable_boxed}`; a
  list of themes stays R); a facet's `strip` `call<strip_*>`
  (`strip_nested()`, `strip_split()`); patchwork's `wrap_elements(panel =,
  plot =, full =)` and `inset_element(p =)` a plot by name or one of
  grid's grobs (`{fn: grid::textGrob, args: {label: ...}}`), `free(x =)`
  a plot by name; ggtext's `element_textbox_simple(r = )` a `unit()`;
  ggsurvfit's `add_quantile(y_value =, x_value =)` `!r NULL` for no line.
  An argument whose type has `object` among its alternatives names an
  object (`.fig_objects_of()`; before only of type `object` alone).
- **A value each of calls, NULL where none**: `facetted_pos_scales(y =
  list(NULL, scale_y_continuous(transform = "reverse")))` reads as `y:
  [!r NULL, {fn: scale_y_continuous, args: {transform: reverse}}]` and is
  written `list(...)` (c() would drop the NULL and shift the panels); the
  calls are checked (`scale_x_log10()` in `y` is an error, an unknown
  argument warns).  ggh4x's `elem_list_text(margin = list(NULL, margin(t =
  5)))` the same.  The type `list<call<...>|r>` says it
  (`.fig_type_call_seq()`); scales by a condition (`cyl == 4 ~
  scale_y_log10()`) stay R.

- Fix: facet_grid()'s `rows` / `cols` given as R (`rows: !r vars(SEX)`)
  were written `vars(\`vars(SEX)\`)` (R's text taken for a column's
  name); they are written as they are.

**Code generated from an existing SPEC changes in one case**: a
facet_grid() whose `rows` or `cols` is `!r ...` (the fix above; the code
written before did not draw).  A layer's `position` given as a call of a
function that is no position is an error of the check now (it passed
before).  Code read from R:
ggh4x's facets are written `ggh4x::facet_grid2(rows = vars(cyl), cols =
vars(drv))` (by the package's name, as an extension's function always is),
and `facet_grid(~ cyl)` is written `facet_grid(cols = vars(cyl))`.

What is left in the extensions' examples: `wrap_plots()` read as a term
(a program's arrangement is read by `tfl_fig_content_from_r()`, which
takes the plots by the program's names; a term alone has none),
`wrap_plots(A = p1, B = p2, design = )` (plots by a design's letters),
`plot_layout(design = c(area(...), ...))`, a base graphics formula in
`wrap_elements(full = ~ plot(...))`, a plot built in place
(`wrap_elements(panel = p1 + ggtitle(...))`), `tag_levels = list(c("&",
"%"), "1")`, scales by a condition, and a facet's quoted text among
names (`vars(cyl, "year", year)`).

### Round 22 (2026-11-20): patchwork's arrangement as written, a strip's elements one a strip

Round 21 left patchwork at 87.7% of its own examples: `wrap_plots()`
read as a term was R whole, plots by a design's letters were "no
argument", a design of `area()`s and a level's own tags were R.  This
round reads them.

| Measure | Before | After |
|---|---:|---:|
| **The extensions' own examples (weighted)** | **96.0%** (uses 315 / 14 / 6 of 335) | **98.2%** (333 / 5 / 1 of 339) |
| patchwork | 87.7% | 95.9% |
| ggh4x | 95.6% | 96.2% |
| ggsurvfit / ggrepel / ggtext | 100.0% | 100.0% |
| ggplot2's own examples | 98.8% (1240 / 29 / 3) | 98.8% (1241 / 28 / 3) |
| Clinical figures, 71 (weighted) | 100.0% (1318) | 100.0% (1318 / 0 / 0) |
| arguments (3409), aesthetics (826), the extensions (351), scales' helpers (138), grid's grobs (81) | 100.0% | 100.0% |

(R 4.3.3, ggplot2 4.0.4, ggsurvfit 1.2.1, ggrepel 0.9.8, ggh4x 0.3.1,
ggtext 0.2.0, ggnewscale 0.5.2, patchwork 1.3.2; before = this branch
before the round's change, measured the same day.  More uses after: a
call read as R whole before is read now, each of its arguments a use.)

Round 22:

- **`wrap_plots()` as a term**: its plots by name, unnamed
  (`wrap_plots(p1, p2, ncol = 1)` is `{plots: [p1, p2], ncol: 1}`), one
  list of plots by its name (`wrap_plots(plot_list)`), written out
  (`wrap_plots(list(p1, p2))`), or picked of a list by place
  (`built[[2]]`); written back by position, as patchwork's users write
  them.  Before, the call was R whole.
- **Plots by a design's letters**: `wrap_plots(A = p1, B = p2, design =
  "AB")` reads as `plots: {A: p1, B: p2}` (before: "wrap_plots has no
  argument `A`"); the content writes `wrap_plots(A = p_km, B = p_risk,
  design = ...)`, and `tfl_fig_content_from_r()` reads a program's
  arrangement of that form.  The card's `plots` takes
  `list<string>|map<string, string>|string`.
- **A design of areas**: `plot_layout(design = c(area(1, 1), area(1, 3,
  3)))` reads as a sequence of typed `area()` calls (`design:
  string|list<call<area>>|r`), checked (another function is an error) and
  written `c(area(t = 1, l = 1), ...)`, as patchwork joins them.  A
  sequence of calls whose element takes no NULL is written `c()`; one
  that does (facetted_pos_scales' scales) stays `list()`.
- **A level's own tags**: `plot_annotation(tag_levels = list(c("&", "%"),
  "1"))` reads as `[['&', '%'], '1']` (`tag_levels:
  string|list<string|list<string>>|r`).  A sequence with a sequence in it
  is now written `list(...)`; before, c() made it one sequence
  (`c(c("&", "%"), "1")`, three levels instead of two).
- **A strip's elements one a strip**: ggh4x's `strip_themed(background_x =
  list(element_blank(), element_rect(fill = "dodgerblue")))` reads as a
  sequence of typed element calls, written `list(...)`; and
  `elem_list_rect()` / `elem_list_text()` are typed calls now (before
  they were R: the type was any `call`).  `text_x` / `text_y` take
  `call<elem_list_text, element_text, element_blank>|list<...>`,
  `background_x` / `_y` the rect's.
- **A base graphics plot in `wrap_elements()`**: `wrap_elements(full = ~
  plot(x, y))` is a formula (`tilde`) of the `panel` / `plot` / `full`
  types.
- **Texts picked of letters**: `letters[1:4]`, `LETTERS[c(1, 3)]` are
  texts of constants (the check judges them).

**Code generated from an existing SPEC changes in one case**: a sequence
with a sequence in it (only `tag_levels` takes one) is written `list()`
where it was flattened by `c()` (the code before did not do what the SPEC
said).  A strip's `text_x` / `background_x` given as a call of a function
that is no element is an error of the check now (it passed before).

What is left in the extensions' examples: a plot built in place
(`wrap_elements(panel = p1 + ggtitle(...))`,
`wrap_plots(ggsurvfit_build(p), ...)`), scales chosen by a condition
(`facetted_pos_scales(y = list(Species == "virginica" ~ ...))`), and a
facet's quoted text among names (`vars(cyl, "year", year)`).  In
ggplot2's own: values that are a data's column (`df$colour`,
`states_map$long`), dates relative to today (`Sys.Date() - 30`), a
function defined in the example (`labeller = as_labeller(appender)`,
`connection = zigzag`), a quoted expression (`stat_manual(args =
list(expr = quote(...)))`).

### The extension packages (ggsurvfit, ggrepel, ggh4x, ggtext, ggnewscale, patchwork)

The same measure, the same file (`package` says which), over the
functions of a plot of the extension packages tflspec suggests: 46
functions, 351 arguments (ggsurvfit 1.2.1, ggrepel 0.9.8, ggh4x 0.3.1,
ggtext 0.2.0, ggnewscale 0.5.2, patchwork 1.3.2).  Weights: 3 for a KM
plot's (ggsurvfit(), add_risktable(), add_censor_mark(),
add_confidence_interval(), add_pvalue(), scale_ggsurvfit()), a label that
avoids overlaps (geom_text_repel()), markdown text (element_markdown())
and patchwork's arrangement (wrap_plots(), plot_layout(),
plot_annotation()); 2 sometimes; 1 rarely.  A function with no card is
named `pkg::fn` in a SPEC (`ggh4x::facet_manual`).

| Package | 2026-10-30 before | 2026-10-30 after |
|---|---:|---:|
| **extensions, weighted** | **58.9%** (106 yes / 240 partial / 5 no) | **100.0%** (351 yes) |
| ggsurvfit | 52.8% | 100.0% |
| ggrepel | 69.6% | 100.0% |
| ggh4x | 62.2% | 100.0% |
| ggtext | 77.0% | 100.0% |
| ggnewscale | 90.0% | 100.0% |
| patchwork | 45.6% | 100.0% |

ggplot2 itself stayed at 100.0% (2303 arguments; 3409 after round 3).

Added in this run:

- An extension's function without a card is its kind's, by `pkg::fn`
  (`.schema_ext_kind()`): ggh4x's facets, strips and element lists,
  ggtext's elements and geoms, ggsurvfit's `add_*()`, patchwork's
  arrangement; before, `ggh4x::facet_grid2` was checked by its formals
  only and `patchwork::plot_spacer()` was an error ("neither the schema
  nor its package has").
- Cards for 26 more functions: ggsurvfit's `add_legend_title()`,
  `add_risktable_strata_symbol()`, `stat_stepribbon()`,
  `scale_ggsurvfit()`, `theme_ggsurvfit_default()` / `_KMunicate()`,
  `theme_risktable_default()` / `_boxed()`; ggrepel's
  `position_nudge_repel()`; ggh4x's `facet_grid2()`, `facet_wrap2()`,
  `force_panelsizes()`, `strip_nested()` / `_themed()` / `_vanilla()`,
  `elem_list_text()` / `_rect()`; ggtext's `element_textbox()`,
  `geom_textbox()`; ggnewscale's `new_scale()`; patchwork's
  `plot_spacer()`, `wrap_elements()`, `inset_element()`, `guide_area()`,
  `area()`, `free()`.
- Typed by kind (`inst/fig/gg_args.csv`, 123 rows, new kinds `plot`,
  `ggsurvfit_layer`, `compose`): the risk table's `risktable_stats`,
  `stats_label`, `risktable_group`, `risktable_height`, `combine_groups`,
  `theme`; `add_pvalue()`'s `caption`, `location`, `rho`, `pvalue_fun`;
  `add_quantile()`'s `y_value` / `x_value`; ggrepel's `box.padding`,
  `point.padding`, `min.segment.length`, `force`, `max.overlaps`, `seed`
  ...; ggh4x's `independent`, `remove_labels`, `strip`, `nest_line`,
  `bleed`, `render_empty`; ggtext's `halign`, `padding`, `box.colour`,
  `width`, `orientation`; patchwork's `design`, `guides`, `axes`,
  `tag_levels`, `inset_element()`'s place and plot (an object by name).
  A card's shown `...` arguments are typed too (add_quantile's
  `linetype`, add_censor_mark's `shape`).
- `x_scales`, `y_scales` and `stats_label` are written `list(...)`.
- Fixes: ggrepel's `direction` is `both|y|x` (it was typed as
  geom_step's `hv|vh|mid`, so `direction: y` was an error); a ggsurvfit
  theme or `stat_stepribbon()` on a plain ggplot attaches ggsurvfit, a
  patchwork function inside a plot attaches patchwork.

What made the difference, round 1:

- Any function of a plot ggplot2 exports is written and checked by its
  formals; before, a function without a card (`scale_colour_brewer`,
  `theme_bw`, `guide_axis`, `coord_trans`) was an error of the check.
- A geom given `stat:` takes that stat's parameters (`pad` for ecdf;
  `fun`, `fun.data`, `fun.min`, `fun.max`, `fun.args` for summary; `level`,
  `type`, `segments` for ellipse), a stat given `geom:` that geom's
  (`stat_summary(geom = "errorbar", width = 0.2)`).
- `fun.args`, `method.args`, `args`, `dparams`, `override.aes` are written
  `list(...)` (before: `c(...)`) and read back as a map.
- A scale's `...` are its constructor's arguments (`scale_colour_manual(name
  =, labels =, limits =)` warned before); coord_fixed()'s are
  coord_cartesian()'s; coord_trans() of ggplot2 4.0 is coord_transform()'s.
- The shared arguments are typed and labelled once by kind
  (`inst/fig/gg_args.csv`: layer, scale, coord, facet, theme, element,
  guide, position, helper, labs); theme()'s settings each take its element
  (`axis.text.x` an element_text, not an element_line), the per-side
  variants (`axis.text.x.top`) as the setting they refine.
- Cards for 14 more geoms, the 5 stats with no geom twin (stat_ecdf,
  stat_summary, stat_summary_bin, stat_ellipse, stat_unique), 8 positions,
  35 scales, expansion / sec_axis / dup_axis / margin, 4 coords, xlab /
  ylab / ggtitle, 8 complete themes, element_text / line / rect / blank and
  6 guides.

Round 2:

- Cards for the 2-d layers (geom_contour / _filled, geom_density_2d /
  _filled, geom_bin_2d), geom_quantile, geom_spoke, geom_function,
  geom_blank, and the 11 stat_*() with a geom twin (stat_smooth, stat_bin,
  stat_count, stat_boxplot, stat_density, stat_ydensity, stat_identity,
  stat_function, stat_qq, stat_qq_line, stat_sum).
- Cards for 14 scales (scale_linewidth / _manual, scale_*_discrete /
  _continuous, scale_x_binned, scale_*_steps / steps2 / fermenter,
  scale_x_time) and 3 guides (guide_axis_logticks, guide_axis_theta,
  guide_axis_stack).
- Typed by kind (inst/fig/gg_args.csv, 106 more rows): ggplot2 4.0's look
  of a part of a box plot, a violin, a crossbar or a label
  (`whisker.colour`, `staple.linewidth`, `median.linetype`, `box.colour`,
  `quantile.linetype`, `border.colour`, `text.colour`, `size.unit` ...),
  the stats' parameters (`bounds`, `xseq`, `h`, `contour_var`, `args`,
  `xlim` ...), the rarer theme settings (`axis.minor.ticks.*`,
  `legend.frame`, `legend.ticks*`, `legend.box.*`, `legend.location`,
  `plot.tag.location`, ggplot2 4.0's `panel.widths` / `panel.heights`,
  `point`, `polygon`, `geom`, `spacing`, `margins`), the complete themes'
  `header_family` / `accent`, coord_radial()'s 4.0 names, labs()'s
  `dictionary`.
- Fix: `visible: [.., y]` / `[.., n]` read as TRUE / FALSE by YAML in
  tfl_text_column, tfl_ard_number, geom_function, stat_function (quoted).
