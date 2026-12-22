# Moved out of R/tpl_extends.R (attic; not built into the package).

#' Where a template report's values come from
#'
#' Where each value of a template report comes from, as the report
#' resolves ([tfl_resolve_output()]): one row a parameter of its template,
#' then the plan arguments a parameter's stop value took out of the cards
#' of the report's style, then its `style`.  The program's notes and an
#' input form's labels read this one record.
#'
#' @param output A template report ([tfl_read_output()]).
#' @param study Its study ([tfl_read_study_spec()]).
#' @return A data frame: `param`, `step` (`"data"`, `"analysis"`, `"content"`;
#'   `NA` when the template does not say), `value` (a short text), `route`
#'   (`"own"`, `"study:<key>"`, `"fallback"`, `"template"`, `"fixed"`,
#'   `"unset"` or `"removed (<param>: <value>)"`), `key` (its reference to
#'   the study standard, the key read when one was), `fallback` (the value
#'   when the study has none), `fixed` (`TRUE`: the template fixes it) and
#'   `reaches` (`NA`; kept for the column's readers).
#' @examples
#' d <- system.file("extdata", "spec-yaml", package = "tflspec")
#' s <- tfl_read_study_spec(d)
#' o <- tfl_output("T-9", "table",
#'                 template = list(name = "demog", args = list(by = "TRT01A", continuous = "AGE")))
#' r <- tfl_template_routes(o, s)
#' r[r$route != "template", c("param", "value", "route")]
#' @export
tfl_template_routes <- function(output, study) {
  fn <- "tfl_template_routes()"
  if (!inherits(output, "tfl_output")) .ard_stop(sprintf("%s: `output` is a tfl_output.", fn))
  if (!inherits(study, "tfl_study_spec")) .ard_stop(sprintf("%s: `study` is a tfl_study_spec.", fn))
  if (is.null(.tpl_spec_of(output))) {
    .ard_stop(sprintf("%s: %s is not a template report (no `template: {name: <series>/<template>, ...}`).", fn, output$id))
  }
  attr(tfl_resolve_output(output, study), "template")$routes
}
