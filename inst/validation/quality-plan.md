# tflspec: Quality Plan

This plan says how tflspec's quality is assured for a release, and what the
Quality Report at that release must show.  It is written once for the first
release made under it and again for each major version.  The way changes are
made is in
[CONTRIBUTING.md](https://github.com/ichirio/tflspec/blob/main/CONTRIBUTING.md)
(*Workflow*, *Rules*, *The change record*, *Checks before a push*) and in the
workflows under `.github/workflows/`, and is not repeated here; who is
responsible for what is in section 7.

## 1. Scope

The package's exported functions, and what they make from a SPEC: the
programs for tables, listings and figures, the ARD definitions and the
checks.  Not in scope: the packages tflspec depends on, rtfreporter included
(their own quality is theirs), tflplanner, and a user's own use of the
package in their studies (the user's validation).

## 2. A risk-based approach

A wrong result of tflspec is a program, an ARD definition or a check that
says something else than the SPEC.  Not every SPEC that can be written can
be tested.  The requirements and tests go where such a result would reach the
user's report, and deepest where it is likeliest or hardest to see:

- what the functional specification says a SPEC means, and what is then
  written or checked;
- what must be stopped or reported: a wrong or unknown entry of a SPEC must
  be named, not silently read as something else;
- combinations only where they are a risk: a default and an override, a
  setting that changes another's meaning, a combination that once had a bug.
  Pairwise combinations are not required.

## 3. Requirements and tests

- **Functional Requirements (SR)** are written in Japanese in the project's
  functional specification.  `inst/validation/requirements.csv` holds those
  of the parts traced so far; it is written out from the specification and not
  edited by hand.  An id is `SR` and four digits (`SR0001`).  Requirements
  may have a parent (`parent`).  Each has an `area`, a `kind` (`behaviour`,
  `argument`, `data`, `guard` or `interaction`) and a `status`: `active`, or
  `draft`, a requirement not met yet, which is not part of a release's
  verdict.
- **English text** of the requirements is kept in
  `inst/validation/requirements_en.csv`, each with a checksum (md5) of the
  Japanese text it was made from; `tools/requirements-en/stale.R` lists the
  requirements whose Japanese text was changed since, or that have no English
  text.  A release has none.  The Japanese text decides.
- **Functional Tests (ST)** are testthat blocks mapped to the requirements in
  `inst/validation/traceability_matrix.csv`, by file and title, each with an
  id `ST` and four digits.  A test that merely calls a function is not
  coverage.
- **The Traceability Matrix (SR -> ST)** (`traceability_matrix.csv`) has three
  kinds of row:
  - a test: `file`, `test`, `ft` and `fr`, the requirements it asserts;
  - a requirement: `fr` and `implementation`, the functions that do it, with
    a help page or an article;
  - an internal function of a fully traced file that no requirement names:
    `fr` is `なし` ("none").

  It holds no results; the results are the tests' log.

An active requirement is covered when a test is mapped to it and no
requirement below it is a deviation.  A parent with a deviation below it has
its own deviation.

To be done before the first release:

- trace the parts of the specification that are not traced yet, and the
  exported functions listed in `exports_not_traced.csv`, or state in this plan
  what is left out.  Owner: maintainers; before the tag.

## 3a. Test design, and why it shows the requirements are met

Section 2 says where the tests go, and section 3 says how they are named
and mapped.  This section says why passing them shows the requirements are
met, and where that argument stops.

### How the SRs are derived, and how the list is checked

A requirement comes from the functional specification (section 3).  It is
written there, not read back from the code or the help.

`test-validation-trace.R` checks that the files are consistent and that no new
gap opens:

- ids are unique, parents exist, kinds and statuses are those of section 3,
  and an active requirement names only functions that exist as exports (or
  listed functions of other packages);
- the CSV files are strict CSV;
- each mapped test exists, and each ST id and test is given once;
- each active requirement has an implementation row that names a function and
  a help page or article, and these exist;
- each active requirement has a test or a deviation, and each deviation is
  whole, with its risk;
- every function of a fully traced file is named or "none", and every export
  of a traced file is named or listed in `exports_not_traced.csv`.

The checks that read the source tree are skipped outside it.  In the
quick-check workflow a missing tree fails.

What these checks do not show: that the specification is complete or right,
that the requirements list holds all of it, or that a mapped test asserts its
requirement.

### The techniques, and where they are used

- **Equivalence classes and boundary values** are used for arguments and
  data: the values of a SPEC entry that are treated alike, and the values at
  the edge of a rule where the edge matters.
- **Error guessing and regression cases** are used for wrong entries and for
  past bugs.  The test of a `guard` requirement checks the error, warning or
  check result given.
- **Interaction requirements** cover where two settings meet.  Only the
  combinations that are a risk are tested, not all of them.
- **End-to-end runs** write programs and run them on fictional data, some in
  an R of their own (`test-e2e-programs.R`, `test-added-processing-*.R`).
- **Pairwise combinations are not required** (section 2).

### What counts as a test of a requirement

A test counts for a requirement when it asserts what the requirement states:
the value returned, the program or definition written, the numbers the
program gives, or the error, warning or check result.  A test that only calls
a function, or only checks that it does not fail, does not count.  A test
that asserts only a part is recorded as a deviation whose reason starts with
`Partial test: `.

What the repository checks by machine is listed above.  It does not check
that a mapped test asserts its requirement.
`inst/validation/traceability_review.csv` is the place for that record, one
row a mapping (`ft`, `fr`, `verdict`, `evidence`, `fr_covered`).  It has no
rows yet.

### Functional verification and regression

The requirements are verified by the tests mapped to them.  Comparing a
written program with a stored one is not functional verification: it shows
that the text has not changed, not that it is right.  Such comparisons are
regression tests (`test-setup-programs.R`, `test-report-programs.R`, with
`tests/testthat/fixtures/setup-family/` and `programs-family/`).  A change
that alters the programs on purpose writes the stored ones again, and the
difference is reviewed.

### How the expected result is known (the oracle)

A test needs an expected result that does not come from the code under test.
The tests use these sources:

- **A rule of the functional specification**, with the expected result worked
  from it.
- **Plain R on the same data**: the numbers of a report counted without
  tflspec (`inst/validation/added-processing/cases.yml`,
  `test-e2e-programs.R`).
- **Two ways that must agree**: a report's programs and the direct run
  (`test-added-processing-*.R`).  This shows agreement, not correctness.
- **Stored programs**, as a regression oracle only (above).

### Why line coverage is an aid only

Line coverage shows which lines no test runs.  It does not show that a test
checks what a line does, and it cannot see a requirement with no code.  It
never counts for a requirement (section 4).  The repository has no coverage
workflow and sets no floor.

### The environment strategy

Section 5 lists the environments.  They are chosen to stand for the range
the package supports.  Support has two tiers:

- **The minimum versions**: the main features work.
- **The recommended versions**: the latest R and packages; everything works.

Each tier has its own environment, and those are the **required**
environments, the only ones the Quality Report's verdict rests on
(section 4, criterion 3):

- **the minimum environment**: R at the minimum `DESCRIPTION` names
  (`Depends: R (>= 4.3)`) and every direct dependency at the minimum
  `DESCRIPTION` names for it.  Suggested packages with no minimum, and every
  indirect dependency, come from a dated snapshot of the Posit Package
  Manager.  rtfreporter comes from its `next` branch.  `car` and `ggrepel`
  are left out, and `ggsurvfit` is 1.1.0.  The date and the reasons are in
  `inst/validation/dependency-minimums.md`;
- **the recommended environment**: the latest R with the latest packages:
  the CI release jobs on Ubuntu, Windows and macOS.

The other environments are **additional**, for reference: they are run and
reported in a table of their own, and a failure there is named with its
reason, but it does not enter the verdict.

| Tier | Supported | Stands for it | Why that is enough |
|---|---|---|---|
| Required | The minimum versions | Ubuntu, R 4.3, each direct dependency at its minimum (the CI job *minimum environment*) | The use of an R feature or a dependency's feature newer than its minimum fails here. |
| Required | The recommended versions | Ubuntu, Windows and macOS, R release, with the newest packages (the CI release jobs) | A new version of R or of a dependency that breaks the package shows here. |
| Required | Windows, macOS and Linux | Windows, macOS and Ubuntu, each with a CI release job | Each system runs the tests and R CMD check. |
| Additional | The previous release of R | Ubuntu, R oldrel-1 | A version between the two ends. |
| Additional | The next R | Ubuntu, R devel | A change in R that will break the package shows here first. |
| Additional | The oldest R with newer packages | Ubuntu, R 4.3 | What a user of that R can install today. |
| Additional | Both ggplot2 lines of the figure designs | Ubuntu, R release, ggplot2 3.5.2; and ggplot2 4.0 or later | The figure programs are written for both. |
| Additional | The oldest cards and cardx | Ubuntu, R release, cards 0.8.0, cardx 0.3.4 | The ARD functions at their minimum with the latest R. |

So the two ends of each range are tested.  Each minimum in `DESCRIPTION` has
its reason in `inst/validation/dependency-minimums.md`.  The `dict-drift`
workflow also compares the arguments of the functions in the dictionary
between the oldest supported versions and the latest.

What is not tested, and the risk accepted:

- **A suggested package absent.**  A test that needs one is skipped
  (`skip_if_not_installed()`), as in the jobs that leave one out.  The risk
  is a failure on a system without one that no job shows.
- **Versions between the minimum and the latest** of R or of a dependency,
  and mixes of them other than those above.
- **Other versions of an operating system**, other architectures and locales
  than those of the CI images.
- **Another RTF reader.**  The tests do not open the output in a word
  processor.

This plan accepts these risks.  The Quality Report names them again for each
release.

### Residual risk, and how a deviation is accepted

What is left after the above: a mapping that is wrong; behaviour that the
requirements do not state; parts of the specification not traced; and the
environments that are not tested.

A requirement the tests do not check, or check only in part, is a deviation:
one row of `inst/validation/deviations.csv` with the requirements (`ids`),
the `item`, the `risk` (high, medium or low) and its basis (`risk_basis`), the
`reason` it is accepted, and the `action` planned.  A maintainer accepts it
(section 7).  The Quality Report lists the deviations with their reasons.
When a test is added, its row is removed.

To be done before the first release:

- check each mapping and record it in `traceability_review.csv`, and make a
  test fail for a mapping with no record.  Owner: maintainer as developer;
  before the tag.
- review each deviation and accept it.  Owner: author / maintainer; before
  the tag.

## 4. Acceptance criteria

A release is accepted -- the Quality Report concludes *validation-ready* --
when all of these hold:

1. every active requirement mapped to tests has its tests pass;
2. every active requirement that is not covered (section 3) is a deviation in
   `inst/validation/deviations.csv` with its risk, why, and the reason it is
   accepted;
3. the tests pass on every **required** environment of section 5, at this
   version and this code, with no dependency there older than the minimum
   `DESCRIPTION` names;
4. the changes were made under the responsibilities of section 7.

`draft` requirements are not part of the verdict.  Line coverage is an aid,
not a criterion.  The additional environments are reported, not judged.  That
R CMD check succeeds on every CI job is a condition of the release procedure
(section 7), not of this verdict.

Only the CI run of a published release can conclude *validation-ready*.  Any
other run writes the report marked **DRAFT**, and a DRAFT concludes nothing.
The conclusion is the maintainers' own; no third-party audit is made.

To be done before the first release:

- make the CI run that judges these criteria and concludes (section 6).
  Owner: maintainers; before the tag.

## 5. Environments

Every CI job of the R-CMD-check workflow runs R CMD check, with the tests.
That workflow runs on a push to `main`, on a pull request that is not into
`next`, and by hand.  A release must have its run at the release's commit.

**Required** (the verdict rests on these, section 4, criterion 3):

- CI *minimum environment*: Ubuntu 24.04, R 4.3 (section 3a);
- CI *ubuntu-latest*, *windows-latest* and *macos-latest*, R release.

**Additional** (for reference, not judged), all CI on *ubuntu-latest*:

- R devel;
- R oldrel-1;
- R 4.3, without `car`;
- R release with ggplot2 3.5.2 and ggsurvfit 1.1.0;
- R release with ggplot2 4.0 or later;
- R release with cards 0.8.0 and cardx 0.3.4.

Other workflows are not release environments.  `quick-check` (a labelled pull
request into `next`) and `nightly` (`next`) run every test file from the
checkout, on R release and the oldest R `DESCRIPTION` names.
`tflplanner-suite` (by hand) runs tflplanner's tests with this tflspec.
`cran-readiness` (by hand) checks what a CRAN submission needs.

A local run on a maintainer's PC (Windows) is not required: the CI
*windows-latest* job covers that system.  One may be added for reference.

## 6. The documents, and when

| When | Plan | Report |
|---|---|---|
| The first release under this plan, and each major version | this **Quality Plan** (by hand) | the **Quality Report**, attached to the release: the results (with the skipped tests and their reasons), the environments (required, and additional), the deviations and why accepted, the conclusion against section 4; with the Traceability Matrix and each environment's sessionInfo and tests' log |
| Releases between them | the **Change Request Plan**: the release's GitHub milestone, each issue with its impact, risk and related requirements | the **Change Report**: the merged pull requests and issues, the requirements added or changed, the regression evidence (the tests, the stored programs), the environments, the deviations |

What GitHub already records -- issues, pull requests, the CI runs, the
releases -- is referred to, not copied.

### When a dependency changes

A new version of a package tflspec uses (an import, a suggested package, or
R) is followed by a release of tflspec in one of two ways:

- when tflspec can follow it without breaking anyone who has the older
  version, it is a **minor version**;
- when it cannot, it is a **major version**.

The minimums and why each is what it is are in
`inst/validation/dependency-minimums.md`; a release that raises one says so
there and in `NEWS.md`.

To be done before the first release:

- make the Quality Report, the Traceability Matrix file attached with it, and
  the CI workflow that makes them at a published release.  Owner: maintainers;
  before the tag.

## 7. Roles and responsibilities

| Role | Responsible for |
|---|---|
| Maintainers | Deciding whether an issue is taken up.  Keeping the requirements in the functional specification. |
| Contributor (works from a fork, pull request against `main`) | Making the change with its tests and help, running the tests and lint, and describing the change in the pull request. |
| Maintainer as developer (branches from `next`, pull request against `next`) | The same, with the requirements, the mapping of the tests and any deviation. |
| Author / maintainer | Reviewing and merging a contributor's pull request, and mapping its tests.  Releasing only when all tests have passed and R CMD check succeeds on every CI job of section 5, required and additional.  Accepting deviations, writing `NEWS.md`, setting the version, and the conclusion of the Quality Report. |
