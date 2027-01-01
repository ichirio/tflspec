# The arguments of a model cardx fits: `method.args`

cardx fits some models itself: `ard_survival_survfit()` the Kaplan-Meier
estimate
([`survival::survfit()`](https://rdrr.io/pkg/survival/man/survfit.html)),
`ard_regression()`, `ard_emmeans_emmeans()`, `ard_emmeans_contrast()`
and `ard_stats_anova()` the model their `method` and `package` name
(`"glm"`, `"coxph"` of survival, `"mmrm"` of mmrm ...). The model's own
arguments are written in `method.args = list(...)` of the analysis row's
`args`: `method.args = list(conf.type = "log-log")` (the Kaplan-Meier
interval SAS's PROC LIFETEST gives),
`method.args = list(ties = "breslow")` (a Cox model as SAS's PROC PHREG
fits it), `method.args = list(family = binomial)` (a logistic model),
`method.args = list(method = "Kenward-Roger")` (MMRM's degrees of
freedom),
`method.args = list(covariance = cov_struct("toep", visits = "AVISIT", subject = "USUBJID"))`
(MMRM's covariance when the formula has none),
`method = "glm.nb", package = "MASS"` with
`method.args = list(link = log)` (a negative binomial rate model:
exacerbations, recurrent events),
`method = "survreg", package = "survival"` with
`method.args = list(dist = "lognormal")` (a parametric survival model),
`method = "geeglm", package = "geepack"` with
`method.args = list(family = binomial, id = factor(USUBJID), corstr = "exchangeable")`
(a GEE model of a response over visits: its `id` is required, a factor
or a number, and the data sorted by it) and
`method = "polr", package = "MASS"` with
`method.args = list(Hess = TRUE)` (a proportional odds model of an
ordinal scale). The same arguments are the model's in a call written in
`x`
(`ard_survival_survfit_diff(x = survival::survfit(..., conf.type = "log-log"))`).

## Usage

``` r
tfl_ard_model_args(method, package = "base")
```

## Arguments

- method:

  The model function: `"survfit"`, `"coxph"`, `"glm"`, or `"pkg::fun"`.

- package:

  The package `method` is in, as cardx's `package =` (`"base"`: the
  search path, stats then survival).

## Value

A data frame, one row per argument the installed model function takes
(`formula`, `data`, `x`, `y` and `...` left out; those its `...` reach
after its own): `fn`, `arg`, `default`, `kind`, `hint`, `choices`,
`described` (whether the catalog describes it). NULL when the function
cannot be found.

## Details

[`tfl_ard_spec()`](https://ichirio.github.io/tflspec/reference/tfl_ard_spec.md)
looks for each name in the installed model function (and where its `...`
go: survfit()'s survfitKM(), glm()'s and glm.nb()'s glm.control(),
survreg()'s survreg.control(), coxph()'s coxph.control(), mmrm()'s
mmrm_control(), geeglm()'s glm.control() and geese.control(), polr()'s
optim(control =)) and judges the values this catalog describes by their
kind: `conf.type = "loglog"` would stop the program, `tise = "breslow"`
too, and `wieghts = W` would be ignored by
[`lm()`](https://rdrr.io/r/stats/lm.html); a covariance type mmrm does
not have (`cov_struct("un", ...)`, `~ un(AVISIT | USUBJID)`), the visit
column not in quotes, `weights = "WTS"` given to mmrm() (a vector, not a
column name), `link = logit` of glm.nb() and `init.theta = 0` too, and
so are `corstr = "exch"`, no `id` or `id = USUBJID` (text: one cluster
for the whole data) of geeglm() and `method = "logit"` of polr().
`formula` and `data` are cardx's to give.

nlme's models are catalogued too, for a regression row that writes the
model in `x`:
`x = nlme::gls(AVAL ~ TRT01P * AVISIT, data = data, correlation = corSymm(form = ~ AVISITN | USUBJID), weights = varIdent(form = ~ 1 | AVISIT))`
(repeated measures with an unstructured covariance, as SAS PROC MIXED's
REPEATED fits them) and `x = nlme::lme(..., random = ~ 1 | USUBJID)`.
Neither takes `formula =`, so a row that names them in `method` is told
to write the model in `x` (cardx would stop). `correlation` is judged as
an nlme corStruct with the subject after `|`; for `corSymm()`,
`corAR1()` and `corARMA()` a visit number before it –
`form = ~ 1 | USUBJID` takes the visits from the records' order, so a
subject's missed visit pairs each later visit with the wrong one, with
no warning. `weights` is a varFunc, lme()'s `random` a formula with the
subject after `|`. broom.helpers cannot read these models' variables, so
cardx gives their coefficients by term and stops on
`add_pairwise_contrasts = TRUE`: the row says so, and LS means are
mmrm's.

A regression row's pairwise contrasts (`add_pairwise_contrasts = TRUE`)
are emmeans': `emmeans_args = list(...)` goes to
[`emmeans::emmeans()`](https://rvlenth.github.io/emmeans/reference/emmeans.html)
through broom.helpers' `tidy_plus_plus()`, so
`tfl_ard_model_args("emmeans", "emmeans")` lists its arguments too –
`weights = "proportional"` (the LS means SAS's OM option gives),
`regrid = "response"` (differences of proportions from a logistic
model), `at = list(BASE = 50)`. emmeans() drops a name it does not know
without a word, so
[`tfl_ard_spec()`](https://ichirio.github.io/tflspec/reference/tfl_ard_spec.md)
says one (`wieghts =`), as it says `object`, `specs`, `level` and
`adjust`, which `tidy_plus_plus()` writes itself or takes from
`conf.level` and `contrasts_adjust`, and `emmeans_args` without the
pairwise contrasts. An MMRM's `cov_struct()` has its `group` (a column
in quotes: the covariance by arm) and `heterogeneous` judged too. So are
emmeans' `cov.reduce` (a function, TRUE / FALSE, a two-sided formula or
a list of them: `"median"` in quotes stops emmeans), `cov.keep` (names
or a number), `tran` (a name the installed emmeans knows: `"logg"` would
be taken as no transformation, so `type = "response"` gives differences
on the log scale instead of ratios) and `nesting`
(`"SITEID %in% COUNTRY"` or a list).

The catalog is `inst/ard/model_args.csv` (`fn`, `arg`, `default`,
`kind`, `hint`, `choices`); a company adds rows with
`options(tflspec.ard_model_args = <data frame>)`.

## Examples

``` r
tfl_ard_model_args("survfit", "survival")
#>                   fn        arg default     kind
#> 1  survival::survfit    weights    <NA> variable
#> 2  survival::survfit     subset    <NA>     code
#> 3  survival::survfit  na.action    <NA>     code
#> 4  survival::survfit      stype       1   choice
#> 5  survival::survfit      ctype       1   choice
#> 6  survival::survfit         id    <NA> variable
#> 7  survival::survfit    cluster    <NA> variable
#> 8  survival::survfit     robust    <NA>  logical
#> 9  survival::survfit     istate    <NA>     code
#> 10 survival::survfit    timefix    TRUE  logical
#> 11 survival::survfit      etype    <NA>     code
#> 12 survival::survfit      model   FALSE  logical
#> 13 survival::survfit      error    <NA>     code
#> 14 survival::survfit      entry   FALSE  logical
#> 15 survival::survfit      time0   FALSE  logical
#> 16 survival::survfit     se.fit    TRUE  logical
#> 17 survival::survfit   conf.int    0.95   number
#> 18 survival::survfit  conf.type     log   choice
#> 19 survival::survfit conf.lower   usual   choice
#> 20 survival::survfit start.time    <NA>   number
#> 21 survival::survfit  influence   FALSE  logical
#> 22 survival::survfit       type    <NA>     code
#>                                                                                                                            hint
#> 1                                                                      Case weights: a column of the data, not in quotes (WTS).
#> 2                                                                                                                              
#> 3                                                                                                                              
#> 4                                   How survival is estimated: 1 the Kaplan-Meier product (default), 2 exp(-cumulative hazard).
#> 5                           The cumulative hazard: 1 Nelson-Aalen (default), 2 with the Fleming-Harrington correction for ties.
#> 6                                                 The subject column, not in quotes (USUBJID), when a subject has several rows.
#> 7                                                 The cluster of the robust standard errors: a column, not in quotes (USUBJID).
#> 8                                                      TRUE: robust (infinitesimal jackknife) standard errors of the estimates.
#> 9                                                                                                                              
#> 10                                                        TRUE (default): times that differ only by rounding are taken as tied.
#> 11                                                                                                                             
#> 12                                                                                                                             
#> 13                                                                                                                             
#> 14                                                                                                                             
#> 15                                                                                                                             
#> 16                                                     TRUE (default): the standard errors, and so the intervals, are computed.
#> 17                                           Confidence level of the Kaplan-Meier estimates' intervals, between 0 and 1 (0.95).
#> 18 How the interval is computed: log (survival's default), log-log (SAS PROC LIFETEST's default), plain, logit, arcsin or none.
#> 19                                        The lower limit's standard error: usual (default), peto or modified (Dorey and Korn).
#> 20                                                     Survival from this time on: the estimate conditional on surviving to it.
#> 21                                                                                                                             
#> 22                                                                                                                             
#>                                          choices described
#> 1                                                     TRUE
#> 2                                                    FALSE
#> 3                                                    FALSE
#> 4                                          1 | 2      TRUE
#> 5                                          1 | 2      TRUE
#> 6                                                     TRUE
#> 7                                                     TRUE
#> 8                                                     TRUE
#> 9                                                    FALSE
#> 10                                                    TRUE
#> 11                                                   FALSE
#> 12                                                   FALSE
#> 13                                                   FALSE
#> 14                                                   FALSE
#> 15                                                   FALSE
#> 16                                                    TRUE
#> 17                                                    TRUE
#> 18 log | log-log | plain | none | logit | arcsin      TRUE
#> 19                       usual | peto | modified      TRUE
#> 20                                                    TRUE
#> 21                                                   FALSE
#> 22                                                   FALSE
tfl_ard_model_args("glm")
#>            fn         arg   default     kind
#> 1  stats::glm      family  gaussian   family
#> 2  stats::glm     weights      <NA> variable
#> 3  stats::glm      subset      <NA>     code
#> 4  stats::glm   na.action      <NA>     code
#> 5  stats::glm       start      NULL     code
#> 6  stats::glm    etastart      <NA>     code
#> 7  stats::glm     mustart      <NA>     code
#> 8  stats::glm      offset      <NA> variable
#> 9  stats::glm     control list(...)     code
#> 10 stats::glm       model      TRUE  logical
#> 11 stats::glm      method "glm.fit"     text
#> 12 stats::glm singular.ok      TRUE  logical
#> 13 stats::glm   contrasts      NULL     list
#> 14 stats::glm     epsilon     1e-08   number
#> 15 stats::glm       maxit        25   number
#> 16 stats::glm       trace     FALSE  logical
#>                                                                                                                            hint
#> 1  The error distribution and link: binomial (logistic regression: odds ratios), poisson (rates), binomial(link = "probit") ...
#> 2                                                                     Prior weights: a column of the data, not in quotes (WTS).
#> 3                                                                                                                              
#> 4                                                                                                                              
#> 5                                                                                                                              
#> 6                                                                                                                              
#> 7                                                                                                                              
#> 8                                                      An offset of the linear predictor: log(EXPDUR) for a Poisson rate model.
#> 9                                                                                                                              
#> 10                                                                                                                             
#> 11                                                                                                                             
#> 12                                                    TRUE (default): a term that cannot be estimated is dropped, not an error.
#> 13                                                                    The contrasts of the factors: list(TRT01P = "contr.sum").
#> 14                                                                             The fit's convergence tolerance (glm.control()).
#> 15                                                                           The most iterations the fit takes (glm.control()).
#> 16                                                                            TRUE: the iterations are printed (glm.control()).
#>    choices described
#> 1               TRUE
#> 2               TRUE
#> 3              FALSE
#> 4              FALSE
#> 5              FALSE
#> 6              FALSE
#> 7              FALSE
#> 8               TRUE
#> 9              FALSE
#> 10             FALSE
#> 11             FALSE
#> 12              TRUE
#> 13              TRUE
#> 14              TRUE
#> 15              TRUE
#> 16              TRUE
tfl_ard_model_args("glm.nb", "MASS")
#>              fn        arg          default     kind
#> 1  MASS::glm.nb    weights             <NA> variable
#> 2  MASS::glm.nb     subset             <NA>     code
#> 3  MASS::glm.nb  na.action             <NA>     code
#> 4  MASS::glm.nb      start             NULL     code
#> 5  MASS::glm.nb   etastart             <NA>     code
#> 6  MASS::glm.nb    mustart             <NA>     code
#> 7  MASS::glm.nb    control glm.control(...)     code
#> 8  MASS::glm.nb     method        "glm.fit"     text
#> 9  MASS::glm.nb      model             TRUE  logical
#> 10 MASS::glm.nb  contrasts             NULL     list
#> 11 MASS::glm.nb init.theta             <NA>   number
#> 12 MASS::glm.nb       link              log     link
#> 13 MASS::glm.nb    epsilon            1e-08   number
#> 14 MASS::glm.nb      maxit               25   number
#> 15 MASS::glm.nb      trace            FALSE  logical
#>                                                                                                     hint
#> 1                                              Prior weights: a column of the data, not in quotes (WTS).
#> 2                                                                                                       
#> 3                                                                                                       
#> 4                                                                                                       
#> 5                                                                                                       
#> 6                                                                                                       
#> 7                                                                                                       
#> 8                                                                                                       
#> 9                                                                                                       
#> 10                                             The contrasts of the factors: list(TRT01P = "contr.sum").
#> 11                    A starting value of the dispersion theta (above 0); by default from a Poisson fit.
#> 12 The link of the negative binomial model: log (default: rate ratios), sqrt or identity, not in quotes.
#> 13                                                      The fit's convergence tolerance (glm.control()).
#> 14                                                    The most iterations the fit takes (glm.control()).
#> 15                                                     TRUE: the iterations are printed (glm.control()).
#>                  choices described
#> 1                             TRUE
#> 2                            FALSE
#> 3                            FALSE
#> 4                            FALSE
#> 5                            FALSE
#> 6                            FALSE
#> 7                            FALSE
#> 8                            FALSE
#> 9                            FALSE
#> 10                            TRUE
#> 11                            TRUE
#> 12 log | sqrt | identity      TRUE
#> 13                            TRUE
#> 14                            TRUE
#> 15                            TRUE
tfl_ard_model_args("polr", "MASS")
#>           fn       arg  default     kind
#> 1 MASS::polr   weights     <NA> variable
#> 2 MASS::polr     start     <NA>     code
#> 3 MASS::polr    subset     <NA>     code
#> 4 MASS::polr na.action     <NA>     code
#> 5 MASS::polr contrasts     NULL     list
#> 6 MASS::polr      Hess    FALSE  logical
#> 7 MASS::polr     model     TRUE  logical
#> 8 MASS::polr    method logistic   choice
#> 9 MASS::polr   control              list
#>                                                                                                                                                           hint
#> 1                                                                                                     Case weights: a column of the data, not in quotes (WTS).
#> 2                                                                                                                                                             
#> 3                                                                                                                                                             
#> 4                                                                                                                                                             
#> 5                                                                                                    The contrasts of the factors: list(TRT01P = "contr.sum").
#> 6 TRUE: the Hessian is kept with the fit, so the standard errors need no refit (broom's tidy.polr() gives p-values with p.values = TRUE next to exponentiate).
#> 7                                                                                                                                                             
#> 8          The link of the cumulative model: logistic (the proportional odds model: odds ratios with exponentiate = TRUE), probit, loglog, cloglog or cauchit.
#> 9                                                                                 optim()'s control, where polr()'s ... go: list(maxit = 500, reltol = 1e-10).
#>                                          choices described
#> 1                                                     TRUE
#> 2                                                    FALSE
#> 3                                                    FALSE
#> 4                                                    FALSE
#> 5                                                     TRUE
#> 6                                                     TRUE
#> 7                                                    FALSE
#> 8 logistic | probit | loglog | cloglog | cauchit      TRUE
#> 9                                                     TRUE
if (requireNamespace("emmeans", quietly = TRUE)) {
  tfl_ard_model_args("emmeans", "emmeans")
}
#>                  fn             arg                               default
#> 1  emmeans::emmeans              by                                  NULL
#> 2  emmeans::emmeans      fac.reduce function(coefs) apply(coefs, 2, mean)
#> 3  emmeans::emmeans           contr                                  <NA>
#> 4  emmeans::emmeans         options             get_emm_option("emmeans")
#> 5  emmeans::emmeans         weights                                 equal
#> 6  emmeans::emmeans          offset                                  <NA>
#> 7  emmeans::emmeans            tran                                  <NA>
#> 8  emmeans::emmeans              at                                  <NA>
#> 9  emmeans::emmeans      cov.reduce                                  mean
#> 10 emmeans::emmeans        cov.keep            get_emm_option("cov.keep")
#> 11 emmeans::emmeans      mult.names                                  <NA>
#> 12 emmeans::emmeans       mult.levs                                  <NA>
#> 13 emmeans::emmeans              df                                  <NA>
#> 14 emmeans::emmeans            type                                  link
#> 15 emmeans::emmeans          regrid                                  <NA>
#> 16 emmeans::emmeans         nesting                                  <NA>
#> 17 emmeans::emmeans           sigma                                  <NA>
#> 18 emmeans::emmeans counterfactuals                                  <NA>
#> 19 emmeans::emmeans        nuisance                          character(0)
#> 20 emmeans::emmeans    non.nuisance                                  <NA>
#> 21 emmeans::emmeans         wt.nuis                                 equal
#> 22 emmeans::emmeans        rg.limit            get_emm_option("rg.limit")
#> 23 emmeans::emmeans            mode                                      
#> 24 emmeans::emmeans     bias.adjust                                 FALSE
#>       kind
#> 1     text
#> 2     code
#> 3     code
#> 4     code
#> 5   choice
#> 6   number
#> 7     tran
#> 8     list
#> 9  reducer
#> 10    keep
#> 11    code
#> 12    code
#> 13  number
#> 14  choice
#> 15  choice
#> 16 nesting
#> 17  number
#> 18    code
#> 19    text
#> 20    text
#> 21  choice
#> 22    code
#> 23    text
#> 24 logical
#>                                                                                                                                                                                                                                                                                       hint
#> 1                                                                                                                                                                                                         A factor the contrasts are made within: "AVISIT" (each visit's arm comparisons).
#> 2                                                                                                                                                                                                                                                                                         
#> 3                                                                                                                                                                                                                                                                                         
#> 4                                                                                                                                                                                                                                                                                         
#> 5                                                                  How the LS means average over the other factors of the model: equal (default; SAS's LSMEANS), proportional (in proportion to the data's frequencies: SAS's OM / OBSMARGINS), outer, cells or flat; or a numeric vector.
#> 6                                                                                                                                                                         An offset added to the predictions (a Poisson or negative binomial model's log exposure), replacing the model's.
#> 7              The transformation of the response the model was fitted on, when emmeans cannot see it (the response made log beforehand): "log" (type = "response" then gives ratios), "logit", "sqrt" ...; or make.tran(...). A name emmeans does not know is taken as no transformation.
#> 8                                                                                                                                                                           The covariates' values the LS means are taken at, as a list: list(BASE = 50) (default: each covariate's mean).
#> 9  How a covariate is reduced to the value the LS means are taken at: mean (default), median, TRUE / FALSE (FALSE: each of its distinct values), a function, a two-sided formula (BASE ~ TRT01P: the covariate predicted from the arms), or a list of these by covariate -- not in quotes.
#> 10                                                                               Covariates kept with all their values rather than reduced, by name in quotes (c("VISITNUM")), or a number: a covariate with that many distinct values or fewer is kept as a factor (emmeans' default: 2).
#> 11                                                                                                                                                                                                                                                                                        
#> 12                                                                                                                                                                                                                                                                                        
#> 13                                                                                                                                                                                              Fixed degrees of freedom for the tests and intervals (Inf: z tests); default: the model's.
#> 14                                                                                                                The scale of the estimates: link (the model's linear predictor) or response (back-transformed: odds and rate ratios; tidy_plus_plus() sets it with exponentiate = TRUE).
#> 15                                                                                                                                            Re-grid the estimates on another scale before the contrasts: response (differences of probabilities or rates rather than ratios), log, none.
#> 16                                                                                                                                                      Factors nested in others, in quotes: "SITEID %in% COUNTRY" (several separated by commas), or list(SITEID = "COUNTRY"); NULL: none.
#> 17                                                                                                                                                                      The residual SD the bias adjustment of back-transformed estimates uses (bias.adjust = TRUE); default: the model's.
#> 18                                                                                                                                                                                                                                                                                        
#> 19                                                                                                                                                                                                            Factors averaged over before the grid is built (a large model): c("SITEID").
#> 20                                                                                                                                                                                              The factors kept in the grid, all others nuisance (the opposite of nuisance): c("TRT01P").
#> 21                                                                                                                                                                                                                 How the nuisance factors are averaged: equal (default) or proportional.
#> 22                                                                                                                                                                                                                                                                                        
#> 23                                                                                                                                              The kind of estimate of a multinomial or ordinal model (polr: "latent", "linear.predictor", "cum.prob", "exc.prob", "prob", "mean.class").
#> 24                                                                                                                                                                                                          TRUE: a bias adjustment of the back-transformed estimates (type = "response").
#>                                                                                                                                                     choices
#> 1                                                                                                                                                          
#> 2                                                                                                                                                          
#> 3                                                                                                                                                          
#> 4                                                                                                                                                          
#> 5                                                                                                               equal | proportional | outer | cells | flat
#> 6                                                                                                                                                          
#> 7  logit | probit | cauchit | cloglog | identity | log | sqrt | 1/mu^2 | inverse | reciprocal | log10 | log2 | log1p | asin.sqrt | asinh.sqrt | atanh | exp
#> 8                                                                                                                                                          
#> 9                                                                                                                                                          
#> 10                                                                                                                                                         
#> 11                                                                                                                                                         
#> 12                                                                                                                                                         
#> 13                                                                                                                                                         
#> 14                                                                                                    link | response | lp | linear.predictor | unlink | mu
#> 15                                                                                                response | log | none | pass | unlink | mu | TRUE | FALSE
#> 16                                                                                                                                                         
#> 17                                                                                                                                                         
#> 18                                                                                                                                                         
#> 19                                                                                                                                                         
#> 20                                                                                                                                                         
#> 21                                                                                                                                     equal | proportional
#> 22                                                                                                                                                         
#> 23                                                                                                                                                         
#> 24                                                                                                                                                         
#>    described
#> 1       TRUE
#> 2      FALSE
#> 3      FALSE
#> 4      FALSE
#> 5       TRUE
#> 6       TRUE
#> 7       TRUE
#> 8       TRUE
#> 9       TRUE
#> 10      TRUE
#> 11     FALSE
#> 12     FALSE
#> 13      TRUE
#> 14      TRUE
#> 15      TRUE
#> 16      TRUE
#> 17      TRUE
#> 18     FALSE
#> 19      TRUE
#> 20      TRUE
#> 21      TRUE
#> 22     FALSE
#> 23      TRUE
#> 24      TRUE
if (requireNamespace("geepack", quietly = TRUE)) {
  tfl_ard_model_args("geeglm", "geepack")
}
#>                 fn         arg            default     kind
#> 1  geepack::geeglm      family           gaussian   family
#> 2  geepack::geeglm     weights               <NA> variable
#> 3  geepack::geeglm      subset               <NA>     code
#> 4  geepack::geeglm   na.action               <NA>     code
#> 5  geepack::geeglm       start               NULL     code
#> 6  geepack::geeglm    etastart               <NA>     code
#> 7  geepack::geeglm     mustart               <NA>     code
#> 8  geepack::geeglm      offset               <NA> variable
#> 9  geepack::geeglm     control geese.control(...)     code
#> 10 geepack::geeglm      method          "glm.fit"     text
#> 11 geepack::geeglm   contrasts               NULL     list
#> 12 geepack::geeglm          id               <NA> variable
#> 13 geepack::geeglm       waves               NULL variable
#> 14 geepack::geeglm        zcor               NULL     code
#> 15 geepack::geeglm      corstr       independence   choice
#> 16 geepack::geeglm   scale.fix              FALSE  logical
#> 17 geepack::geeglm scale.value                  1   number
#> 18 geepack::geeglm     std.err             san.se   choice
#> 19 geepack::geeglm     epsilon              1e-04   number
#> 20 geepack::geeglm       maxit                 25   number
#> 21 geepack::geeglm       trace              FALSE  logical
#>                                                                                                                                                                                                                                                 hint
#> 1                                                                                                    The error distribution and link: binomial (a responder analysis over visits: odds ratios with exponentiate = TRUE), poisson (counts), gaussian.
#> 2                                                                                                                                                                                          Prior weights: a column of the data, not in quotes (WTS).
#> 3                                                                                                                                                                                                                                                   
#> 4                                                                                                                                                                                                                                                   
#> 5                                                                                                                                                                                                                                                   
#> 6                                                                                                                                                                                                                                                   
#> 7                                                                                                                                                                                                                                                   
#> 8                                                                                                                                                                                   An offset of the linear predictor: log(EXPDUR) for a rate model.
#> 9                                                                                                                                                                                                                                                   
#> 10                                                                                                                                                                                                                                                  
#> 11                                                                                                                                                                                           The contrasts of the factors: list(TRTA = "contr.sum").
#> 12 The subject, not in quotes and as a factor or number: factor(USUBJID) (text gives one cluster for the whole data). Required; the data sorted by it (and the visits within it): rows of a subject that are not together are clusters of their own.
#> 13                                                                                                              The visit column, not in quotes (AVISITN): the order of the visits within a subject, for an ar1 or unstructured working correlation.
#> 14                                                                                                                                                                                                                                                  
#> 15                                                                                                             The working correlation: independence (default), exchangeable (SAS PROC GENMOD's TYPE=EXCH), ar1, unstructured, userdefined or fixed.
#> 16                                                                                                                                                                                           TRUE: the scale is fixed at scale.value, not estimated.
#> 17                                                                                                                                                                                         The fixed scale, above 0, used with scale.fix = TRUE (1).
#> 18                                                                                             The standard errors: san.se (the robust sandwich, default), jack (approximate jackknife), j1s (one-step jackknife) or fij (fully iterated jackknife).
#> 19                                                                                                                                                       The fit's convergence tolerance (glm.control() and geese.control(); geese's default 1e-04).
#> 20                                                                                                                                                                            The most iterations the fit takes (glm.control() and geese.control()).
#> 21                                                                                                                                                                             TRUE: the iterations are printed (glm.control() and geese.control()).
#>                                                                   choices
#> 1                                                                        
#> 2                                                                        
#> 3                                                                        
#> 4                                                                        
#> 5                                                                        
#> 6                                                                        
#> 7                                                                        
#> 8                                                                        
#> 9                                                                        
#> 10                                                                       
#> 11                                                                       
#> 12                                                                       
#> 13                                                                       
#> 14                                                                       
#> 15 independence | exchangeable | ar1 | unstructured | userdefined | fixed
#> 16                                                                       
#> 17                                                                       
#> 18                                              san.se | jack | j1s | fij
#> 19                                                                       
#> 20                                                                       
#> 21                                                                       
#>    described
#> 1       TRUE
#> 2       TRUE
#> 3      FALSE
#> 4      FALSE
#> 5      FALSE
#> 6      FALSE
#> 7      FALSE
#> 8       TRUE
#> 9      FALSE
#> 10     FALSE
#> 11      TRUE
#> 12      TRUE
#> 13      TRUE
#> 14     FALSE
#> 15      TRUE
#> 16      TRUE
#> 17      TRUE
#> 18      TRUE
#> 19      TRUE
#> 20      TRUE
#> 21      TRUE
tfl_ard_model_args("gls", "nlme")
#>          fn         arg default      kind
#> 1 nlme::gls       model    <NA>  twosided
#> 2 nlme::gls correlation    NULL corstruct
#> 3 nlme::gls     weights    NULL   varfunc
#> 4 nlme::gls      subset    <NA>      code
#> 5 nlme::gls      method    REML    choice
#> 6 nlme::gls   na.action na.fail      code
#> 7 nlme::gls     control  list()      list
#> 8 nlme::gls     verbose   FALSE   logical
#>                                                                                                                                                                                                                                                                                                                                                                                           hint
#> 1                                                                                                                                                                                                                           The model, a two-sided formula: AVAL ~ TRT01P * AVISIT + BASE * AVISIT (gls() has no formula =, so the model is written in a regression row's x = nlme::gls(...)).
#> 2 The within-subject correlation, an nlme corStruct: corSymm(form = ~ AVISITN | USUBJID) (unstructured, SAS PROC MIXED's TYPE=UN with varIdent), corCompSymm(form = ~ 1 | USUBJID), corAR1(form = ~ AVISITN | USUBJID). The subject after |; for corSymm / corAR1 / corARMA the visit number (1, 2, 3 ...) before it, not ~ 1 (records' order: a missed visit pairs the later visits wrongly).
#> 3                                                                                                                                                                     The variance by visit, an nlme varFunc: varIdent(form = ~ 1 | AVISIT) (a variance a visit). Not lm()'s weights: a one-sided formula ~ X makes the variance proportional to X (varFixed), the inverse of lm(weights = X).
#> 4                                                                                                                                                                                                                                                                                                                                                                                             
#> 5                                                                                                                                                                                                                                                                            How the model is fitted: REML (default, SAS PROC MIXED's) or ML (to compare models with different fixed effects).
#> 6                                                                                                                                                                                                                                                                                                                                                                                             
#> 7                                                                                                                                                                                                                                                                                                                    The fitting's settings, glsControl(): list(maxIter = 200, opt = "optim").
#> 8                                                                                                                                                                                                                                                                                                                                                Whether the fitting's iterations are printed.
#>     choices described
#> 1                TRUE
#> 2                TRUE
#> 3                TRUE
#> 4               FALSE
#> 5 REML | ML      TRUE
#> 6               FALSE
#> 7                TRUE
#> 8                TRUE
```
