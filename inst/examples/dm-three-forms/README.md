# One demographics table in three forms

The same table (the package's fictional `adsl`: age, age group, sex and
race by treatment) written three ways, to compare how a template's
analysis and content are written: as cards, or as functions of the
series (`tflspec_v1/R/`).

| Report | Template | Analysis | Content |
|---|---|---|---|
| `T-DM-1` | `tflspec_summary` | cards (an analysis a variable) | cards |
| `T-DM-2` | `sample_dm_rows` | a function, `sample_dm_ard_rows()`, on a definition table (one row an analysis variable) | cards |
| `T-DM-3` | `sample_dm_fn` | the same function | a function, `sample_dm_table()` |

Form 1, cards for both, is the default and the template to use
(`tflspec_summary`): its generated program shows each analysis and each
step of the table, readable to an R programmer. Forms 2 and 3 are samples
of how a company defines its own functions (any R, a card once its
definition is in the dictionary); their programs call the functions, and
what the functions do is in `R/`. The three tables are the same, and each
analysis keeps its own `analysis_id` (AGE, AGEGR1, SEX, RACE).

| Folder | What it is |
|---|---|
| `spec/` | the three reports (YAML) |
| `programs/` | what tflspec writes from each: its analyses and its content |
| `output/` | the three RTF files |
| `make.R` | rebuilds `programs/` and `output/` from `spec/` |

To rebuild (it needs tflspec, cards, dplyr, haven and rtfreporter):

```r
file.copy(system.file("examples", "dm-three-forms", package = "tflspec"),
          ".", recursive = TRUE)
setwd("dm-three-forms"); source("make.R")
```
