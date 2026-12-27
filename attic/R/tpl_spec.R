# Moved out of R/tpl_spec.R (attic; not built into the package).

# The study standard's value of a parameter that says where it is
# (tfl_param(study = <key>)): the one reader, for any key, with no table of
# keys.  `settings.<name>` is study.yml's `settings:`; `figure_style.<key>`
# (or `figure_style.<type>.<key>`) is defaults.yml's `figure_style:` over
# tflspec's built-in one; `output.<field>` is the report's own field;
# `km.<key>` is the company's figure style (until the Kaplan-Meier batch);
# any other first part is a verb: `<verb>.<argument>[.<name>]` is that
# argument of the verb's item in the reference's range (`range`: the report's
# layers' content merged, the style set's and the content step's files';
# none for a report whose content step lays nothing), else -- a template
# not yet migrated -- of the last item of the verb in spec/defaults.yml's
# `content:` (a part further down is a name in it).  The company's files are
# not read.  NULL when the study has none.
.tpl_study_read <- function(key, output = NULL, study = NULL, range = NULL) {
  .tpl_study_find(key, output, study, range)$value
}

# A template whose set holds its `extends` (tfl_template(extends = )): one
# layer order, the study's layers under the template's items (canon 1.27,
# .tpl_layers_below()).  A template not yet migrated (`extends` NULL) keeps
# the old order until its batch.  A variant is not migrated.
.tpl_layered <- function(name) {
  t <- tryCatch(.tpl_get(name, ".tpl_layered()"), error = function(e) NULL)
  !is.null(t$extends)
}
