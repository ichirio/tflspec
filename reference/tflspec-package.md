# tflspec: YAML specifications for tables, listings and figures

Reads a study's specification, a folder of YAML files (the study, its
data, and one file per report), and writes the R programs that produce
its tables, listings and figures. For tables, analysis results data
(ARD) are made with 'cards' and 'cardx', laid out through a table plan
and rendered as RTF by 'rtfreporter'. Listings are rendered by
'rtfreporter' from the analysis data. Figures are drawn with 'ggplot2'
and its extension packages. The programs run without 'tflspec'.

## See also

Useful links:

- <https://github.com/ichirio/tflspec>

- <https://ichirio.github.io/tflspec/>

- Report bugs at <https://github.com/ichirio/tflspec/issues>

## Author

**Maintainer**: Yoichi Masui <ichi.r.pro@gmail.com> \[copyright holder\]

Authors:

- Yoichi Masui <ichi.r.pro@gmail.com> \[copyright holder\]

Other contributors:

- CDISC (JSON Schema of the ARS model, inst/ars/ars_ldm.json (MIT))
  \[copyright holder\]
