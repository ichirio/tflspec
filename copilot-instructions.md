# Copilot instructions for tflspec

Before you do any work, read
[AGENTS.md](https://ichirio.github.io/AGENTS.md) (the file `AGENTS.md`
at the repository root). Before you write a series or a template, also
read
[vignettes/articles/series-authoring.Rmd](https://ichirio.github.io/vignettes/articles/series-authoring.Rmd)
(the file `vignettes/articles/series-authoring.Rmd`), and for a template
of tflspec_v1 itself
[dev/adding-a-template.md](https://ichirio.github.io/dev/adding-a-template.md)
(the file `dev/adding-a-template.md`). Do not rely on links alone: open
these files.

This repository is the R package tflspec (`DESCRIPTION` is at the root).

Write a template’s content with plan cards. Use an R function only for
something complex that cards cannot do yet. The function-built figures
in `tflspec_v1` (`f_km_fn`, `sample_km_fn`, `sample_km_hybrid`) are
samples: use the card template `f_km`. Never build a table’s content
with a function.

- Orientation, the rules to keep and the git steps:
  [AGENTS.md](https://ichirio.github.io/AGENTS.md)
- Workflow, checks and pull requests:
  [CONTRIBUTING.md](https://ichirio.github.io/CONTRIBUTING.md)
- Writing a series or a template:
  [vignettes/articles/series-authoring.Rmd](https://ichirio.github.io/vignettes/articles/series-authoring.Rmd)
- Adding a template to tflspec_v1 itself:
  [dev/adding-a-template.md](https://ichirio.github.io/dev/adding-a-template.md)

Branch from `main`, open the pull request against `main` (only the
maintainers use [`next`](https://rdrr.io/r/base/Control.html)), and
leave `Version:` and `NEWS.md` alone. Fill the “User-visible change (for
NEWS)” field of the pull request template. One change per pull request;
do not stack pull requests. Use fictional data only. R source is
ASCII-only.

**Work as a coordinator:** keep the main chat free for the developer and
do the work through subagents or background sessions (see “How an AI
agent works here” in [AGENTS.md](https://ichirio.github.io/AGENTS.md)).
