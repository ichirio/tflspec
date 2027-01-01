# The spec schema: the arguments a spec item may give, and their types

A spec's `content:` lists items, one a function call
([`tfl_item()`](https://ichirio.github.io/tflspec/reference/tfl_r.md)):
the function, its arguments by name. The schema says what each takes –
the type of a value where the spec writes it differently from R (a YAML
map for a named vector, a list of rows for a data frame, `!r` for an
expression), and the grammar of `...` for the functions whose body is
`...` (`plan_cells()`, `plan_digits()`, `plan_sort()` and ten more). The
same file is what the GUI's help and the AI kit's schema read.

## Usage

``` r
tfl_schema(fn = NULL)
```

## Arguments

- fn:

  A function's name (`"plan_cells"`), or `NULL` for all.

## Value

The function's entry (`package`, `description`, `dots`, `args`; `rank`,
its place in the recommended order, and `stage`, `"mapping"`,
`"finishing"` or `"output"`; `formals`, the function's own arguments but
the data's (`x`, `plan`, `.plan`, `data`, `mapping`, `ard`), and
`required`, those of them with no default value; `data_args`, the data's
arguments the function has, a card never shows them; `formal_defaults`,
the formals whose default is a literal constant, by name), or the whole
schema, a list by function; `NULL` for a function the schema does not
have.

## Details

A figure's functions: the file has a card for those a clinical figure
uses (the geoms and the stats – those with no geom of their own and
those with one –, scales and the limits `xlim()`, `ylim()`, `lims()`,
`expand_limits()`, coordinates, complete themes, `theme()` and its parts
`theme_sub_*()`, elements, guides, positions, `annotation_*()`, a
facet's `vars()` and labellers); any other function of a plot `ggplot2`
exports (`coord_quickmap`, `geom_sf_text`) is its formals. `ggplot2`'s
other spellings (`scale_color_manual`, `guide_colorbar`, `theme_grey`,
`stat_bin2d`) read as the card of the function they spell, and the code
keeps the name written. So are the extension packages' (ggsurvfit's
`add_risktable()` and themes, ggrepel, ggh4x's facets and strips,
ggtext's elements, ggnewscale, patchwork's arrangement): those a
clinical figure uses have a card, any other of a plot is named `pkg::fn`
([`ggh4x::facet_manual`](https://teunbrand.github.io/ggh4x/reference/facet_manual.html)).
The arguments the functions of one kind share – a layer's `stat`,
`position`, `fun.data`, `pad`; a scale's `name`, `breaks`, `labels`,
`sec.axis`; `theme()`'s settings, each its element – are typed and
labelled by `inst/fig/gg_args.csv` for every function that takes them. A
geom given another `stat` (`geom_step(stat = "ecdf")`) is checked with
that stat's parameters too, a stat given another `geom` with that
geom's. A layer takes what any layer passes on to `layer()`
(`key_glyph`, ggplot2 4.0's `layout`) and its position's (ggplot2 4.0's
`nudge_x` / `nudge_y` of `geom_text()`); an argument by ggplot2's other
spelling of an aesthetic (`color`, `pch`, `lty`) is checked as the one
it spells. `theme()` takes ggplot2 4.0's default palettes
(`palette.colour.discrete` ...).

A figure item's values are checked down to the calls inside them, each
by its own entry: `theme(axis.text = element_text(sizee = 9))` and
`scale_y_continuous(labels = scales::label_percent(acuracy = 1))` warn
(no such argument), `element_text(size = "big")` is an error, and so is
`scales::label_procent()` (scales has no such function). A guide's
argument of before ggplot2 3.5.0 (`guide_legend(title.position =)`)
warns with the theme setting it is now.

The types, in a short notation: `string`, `integer`, `number` (a number
written as arithmetic of numbers, `!r 1/5`, is one; numbers so written,
`!r 2^(-2:2)`, are a `list<number>`; texts built of constants,
`!r paste0("W", seq(0, 24, by = 4))` or `!r sprintf("Day \%d", 1:10)`,
are a `list<string>`, kept as written and judged by the check: one that
does not evaluate is an error), `logical`, `enum[a|b]`, `column`,
`stat`, `template`, `r` (`!r`), `formula` (`!r`, written `~ <text>`),
`guard` (`!r`, a two-sided `cond ~ "text"`), `function` (a function by
its name, `mean_se` or
[`Hmisc::smean.cl.normal`](https://rdrr.io/pkg/Hmisc/man/smean.sd.html),
written bare: `fun.data = mean_se`), `function<f1, f2>` (one of those
functions by its name, written bare: a discrete scale's `limits: rev`, a
facet's `labeller: label_both`, a scale's `labels: abs` or
`labels: scales::percent`), `tilde` (a formula as its text, `y ~ x` or
`~ . / 7`, written as the formula), `lambda` (a function written out as
its text, `function(y) mean(y) - sd(y)` or `\(x) paste0(x, "\%")`,
written as the function: a summary's `fun.min`, a scale's `labels`; a
lambda or a formula is written as code where the type also takes text),
`date` (a date as its text, `2024-01-01`; a sequence of them, `NA` an
open end, written `as.Date(c("2024-01-01", NA))`: a date scale's
`limits` and `breaks`, `coord_cartesian()`'s `xlim`, a reference line's
`xintercept`, `annotate()`'s `x`; a text of that form is a date there,
not a level of a discrete axis), `math` (a plotmath expression as its
text, `10^.x`, written bare: `scales::label_math(10^.x)`); a title in
plotmath, of `labs()`, a scale's `name` or a guide's `title`, is the
call R writes, its expression as its text:
`{fn: expression, args: {expr: AUC[0 - 24] ~ (ng/mL)}}` written
`expression(AUC[0 - 24] ~ (ng/mL))`
([`quote()`](https://rdrr.io/r/base/substitute.html),
[`bquote()`](https://rdrr.io/r/base/bquote.html) likewise), `call` and
`call<fn>` (`{fn:, args:}`; `call<label_*>` takes any function whose
name the pattern matches, of any package: `{fn: scales::label_percent}`;
scales' helpers of a scale's value – `label_*()`, `*_format()`,
`breaks_*()`, `trans_breaks()`, `transform_*()`, `pal_*()`, `rescale()`
– are entries of the kind `scales`, their arguments typed (`accuracy`,
`suffix`, `style_positive`, `base`, `width` ...); base R's that clinical
figures write as a value are typed where they fit:
[`seq()`](https://rdrr.io/r/base/seq.html) for breaks,
`{fn: seq, args: {from: 0, to: 52, by: 4}}` written
`seq(0, 52, by = 4)`; `alpha()` for a colour; grDevices' palettes,
[`hcl.colors()`](https://rdrr.io/r/grDevices/palettes.html) ...,
[`RColorBrewer::brewer.pal()`](https://rdrr.io/pkg/RColorBrewer/man/ColorBrewer.html)
and viridisLite's `viridis()` ..., for a scale's colours;
[`data.frame()`](https://rdrr.io/r/base/data.frame.html) of constants
for a layer's `data` (reference lines with a legend), its columns of one
length, and [`subset()`](https://rdrr.io/r/base/subset.html) for a
layer's rows of a data by its name,
`{fn: subset, args: {x: km, subset: censored}}` written
`subset(km, censored)` (read from `km[km$censored, ]` and
`dplyr::filter(km, censored)` too); a glm's family in `method.args`,
`{family: binomial}` written bare or
`{fn: binomial, args: {link: probit}}`; grid's grobs for
`annotation_custom()`'s and `guide_custom()`'s `grob` – `textGrob()`,
`rectGrob()`, `roundrectGrob()`, `circleGrob()`, `linesGrob()`,
`segmentsGrob()`, `pointsGrob()`, `polygonGrob()` ... and `gpar()`, of
the kind `grob`, their arguments typed:
`{fn: grid::textGrob, args: {label: Favours drug, x: 0.25, gp: {fn: grid::gpar, args: {fontsize: 9}}}}`
written
`grid::textGrob("Favours drug", x = 0.25, gp = grid::gpar(fontsize = 9))`),
`list<T>` (a sequence), `vec<K, V>` (a map that is a named vector in R),
`map<K, V>` (a map that is a named list), `rows<f1, f2, ...>` (a
sequence of maps that is a data frame) and `T|U` (either).

An argument's entry also says how a form shows it: `label`, its short
English name (a GUI translates it and writes "label (argument)"),
`help`, a sentence or two a form's "?" shows (the `description` is what
the AI kit and the reference read), and `main: true` for the arguments a
form shows from the start (the others folded under the function's other
arguments). `colour` is a colour's text (`#RRGGBB`).

A layer's entry (`geom_errorbar`) says its aesthetics too: `aes`, the
names a `mapping` takes (an unknown one warns, as ggplot2 does; `color`
is `colour`), `aes_required`, those it needs, and `aes_or`, a required
one's alternatives (`ymin` or `xmin`: a bar across). A figure's plot is
checked for them: a layer missing a required aesthetic, neither mapped
nor given a value nor inherited from `ggplot()`'s mapping, warns.

A mapping's value is a column's name (`colour: TRTA`), or an expression
of a mapping's form, written as its text, untagged: a call of
[`factor()`](https://rdrr.io/r/base/factor.html),
[`as.factor()`](https://rdrr.io/r/base/factor.html),
[`ordered()`](https://rdrr.io/r/base/factor.html),
[`as.numeric()`](https://rdrr.io/r/base/numeric.html),
[`as.integer()`](https://rdrr.io/r/base/integer.html),
[`as.character()`](https://rdrr.io/r/base/character.html),
[`interaction()`](https://rdrr.io/r/base/interaction.html),
[`reorder()`](https://rdrr.io/r/stats/reorder.factor.html),
[`rev()`](https://rdrr.io/r/base/rev.html),
[`abs()`](https://rdrr.io/r/base/MathFun.html),
[`sqrt()`](https://rdrr.io/r/base/MathFun.html),
[`exp()`](https://rdrr.io/r/base/Log.html),
[`log()`](https://rdrr.io/r/base/Log.html) /
[`log2()`](https://rdrr.io/r/base/Log.html) /
[`log10()`](https://rdrr.io/r/base/Log.html) /
[`log1p()`](https://rdrr.io/r/base/Log.html),
[`round()`](https://rdrr.io/r/base/Round.html), `after_stat()`,
`after_scale()`, `stage()`,
[`ifelse()`](https://rdrr.io/r/base/ifelse.html),
[`cut()`](https://rdrr.io/r/base/cut.html),
[`is.na()`](https://rdrr.io/r/base/NA.html),
[`nchar()`](https://rdrr.io/r/base/nchar.html),
[`toupper()`](https://rdrr.io/r/base/chartr.html) /
[`tolower()`](https://rdrr.io/r/base/chartr.html),
[`substr()`](https://rdrr.io/r/base/substr.html),
[`trimws()`](https://rdrr.io/r/base/trimws.html),
[`formatC()`](https://rdrr.io/r/base/formatc.html),
[`prettyNum()`](https://rdrr.io/r/base/formatc.html),
[`scales::percent()`](https://scales.r-lib.org/reference/percent_format.html)
/ `number()` / `comma()` / `pvalue()`, forcats' `fct_rev()` /
`fct_reorder()` / `fct_relevel()` / `fct_inorder()` / `fct_infreq()` or
[`stringr::str_wrap()`](https://stringr.tidyverse.org/reference/str_wrap.html)
(by `pkg::fn` or bare), or of the arithmetic or a comparison (`<`, `<=`,
`==`, `!=`, `%in%`, `!`, `&`, `|`), of columns, constants, their
arithmetic and [`c()`](https://rdrr.io/r/base/c.html),
[`sum()`](https://rdrr.io/r/base/sum.html),
[`max()`](https://rdrr.io/r/base/Extremes.html),
[`min()`](https://rdrr.io/r/base/Extremes.html),
[`mean()`](https://rdrr.io/r/base/mean.html),
[`median()`](https://rdrr.io/r/stats/median.html),
[`length()`](https://rdrr.io/r/base/length.html), `alpha()`,
[`pmin()`](https://rdrr.io/r/base/Extremes.html),
[`pmax()`](https://rdrr.io/r/base/Extremes.html),
[`cumsum()`](https://rdrr.io/r/base/cumsum.html), `[`,
[`duplicated()`](https://rdrr.io/r/base/duplicated.html),
[`unique()`](https://rdrr.io/r/base/unique.html),
[`rank()`](https://rdrr.io/r/base/rank.html),
[`sd()`](https://rdrr.io/r/stats/sd.html),
[`var()`](https://rdrr.io/r/stats/cor.html),
[`quantile()`](https://rdrr.io/r/stats/quantile.html),
[`IQR()`](https://rdrr.io/r/stats/IQR.html),
[`mad()`](https://rdrr.io/r/stats/mad.html); a summary at its top too,
[`mean()`](https://rdrr.io/r/base/mean.html),
[`median()`](https://rdrr.io/r/stats/median.html),
[`min()`](https://rdrr.io/r/base/Extremes.html),
[`max()`](https://rdrr.io/r/base/Extremes.html),
[`sum()`](https://rdrr.io/r/base/sum.html),
[`quantile()`](https://rdrr.io/r/stats/quantile.html) (a Bland-Altman
plot's `yintercept: mean(AVAL - BASE) + 1.96 * sd(AVAL - BASE)`)
(`x: factor(AVISITN)`, `y: after_stat(density)`,
`x: reorder(USUBJID, -PCHG)`, `fill: after_scale(alpha(colour, 0.4))`, a
waterfall's `fill: PCHG <= -30` or
`fill: ifelse(PCHG <= -30, "PR", "SD/PD")`; in YAML a text that starts
with `!` is quoted, `'!is.na(ADT)'`); a number is a constant
(`group: 1`). A column whose name R does not write bare is written in
backticks (`` x: `A-B` ``, as code is read back); written tight (`A-B`)
it is read as the expression, and the check warns. Any other R is `!r`.
The check warns for a text of neither form (it is written as a column of
that name) and for a variable of `after_stat()` the layer's stat does
not compute (`after_stat(densty)`).

## See also

[`tfl_schema_check()`](https://ichirio.github.io/tflspec/reference/tfl_schema_check.md)

## Examples

``` r
names(tfl_schema())
#>   [1] "table_plan"                  "plan_sort"                  
#>   [3] "plan_digits"                 "plan_levels"                
#>   [5] "plan_labels"                 "plan_nest"                  
#>   [7] "plan_total"                  "plan_stat_groups"           
#>   [9] "plan_cells"                  "plan_filter"                
#>  [11] "plan_compare"                "plan_stub"                  
#>  [13] "plan_paginate_group"         "plan_row_group"             
#>  [15] "plan_append"                 "plan_blanks"                
#>  [17] "plan_paginate_rows"          "plan_paginate_cols"         
#>  [19] "plan_style"                  "plan_cell_style"            
#>  [21] "plan_hide"                   "plan_empty"                 
#>  [23] "plan_col_header"             "plan_columns"               
#>  [25] "plan_listing"                "listing_col"                
#>  [27] "plan_titles"                 "plan_footnotes"             
#>  [29] "plan_after"                  "rtf_border"                 
#>  [31] "rtf_border_line"             "normalize_ard"              
#>  [33] "rtf_col_header"              "cell_rows"                  
#>  [35] "ard_summary"                 "ard_tabulate"               
#>  [37] "ard_tabulate_value"          "ard_hierarchical"           
#>  [39] "ard_stack_hierarchical"      "continuous_summary_fns"     
#>  [41] "ard_missing"                 "ard_total_n"                
#>  [43] "ard_stack"                   "ard_strata"                 
#>  [45] "ard_categorical_ci"          "ard_stats_t_test"           
#>  [47] "ard_stats_wilcox_test"       "ard_stats_chisq_test"       
#>  [49] "ard_stats_fisher_test"       "ard_stats_kruskal_test"     
#>  [51] "ard_stats_oneway_test"       "rtf_page"                   
#>  [53] "rtf_style"                   "rtf_document"               
#>  [55] "rtf_watermark"               "rtf_tables"                 
#>  [57] "rtf_figures"                 "rtf_titles"                 
#>  [59] "rtf_footnotes"               "generate_rtfreport"         
#>  [61] "rtf_header"                  "rtf_footer"                 
#>  [63] "blank_rows_by_change"        "blank_rows_by_rule"         
#>  [65] "ggplot"                      "ggsurvfit"                  
#>  [67] "ggcuminc"                    "tfl_risk_panel"             
#>  [69] "tfl_text_column"             "tfl_n_panel"                
#>  [71] "geom_line"                   "geom_point"                 
#>  [73] "geom_errorbar"               "geom_pointrange"            
#>  [75] "geom_col"                    "geom_text"                  
#>  [77] "geom_label"                  "geom_step"                  
#>  [79] "geom_area"                   "geom_ribbon"                
#>  [81] "geom_segment"                "geom_tile"                  
#>  [83] "geom_boxplot"                "geom_violin"                
#>  [85] "geom_histogram"              "geom_density"               
#>  [87] "geom_jitter"                 "geom_smooth"                
#>  [89] "geom_hline"                  "geom_vline"                 
#>  [91] "geom_abline"                 "geom_text_repel"            
#>  [93] "geom_sina"                   "annotate"                   
#>  [95] "tfl_ard_number"              "tfl_km_summary"             
#>  [97] "new_scale_colour"            "add_censor_mark"            
#>  [99] "add_confidence_interval"     "add_risktable"              
#> [101] "add_quantile"                "add_pvalue"                 
#> [103] "add_legend_title"            "add_risktable_strata_symbol"
#> [105] "scale_x_continuous"          "scale_y_continuous"         
#> [107] "scale_x_log10"               "scale_y_log10"              
#> [109] "scale_x_discrete"            "scale_colour_tfl"           
#> [111] "scale_fill_tfl"              "scale_colour_manual"        
#> [113] "scale_fill_manual"           "scale_shape_manual"         
#> [115] "scale_linetype_manual"       "coord_cartesian"            
#> [117] "coord_equal"                 "coord_flip"                 
#> [119] "facet_wrap"                  "facet_grid"                 
#> [121] "labs"                        "theme_tfl"                  
#> [123] "theme"                       "guides"                     
#> [125] "geom_bar"                    "geom_linerange"             
#> [127] "geom_crossbar"               "geom_rect"                  
#> [129] "geom_path"                   "geom_rug"                   
#> [131] "geom_freqpoly"               "geom_dotplot"               
#> [133] "geom_raster"                 "geom_polygon"               
#> [135] "geom_curve"                  "geom_count"                 
#> [137] "geom_qq"                     "geom_qq_line"               
#> [139] "stat_ecdf"                   "stat_summary"               
#> [141] "stat_summary_bin"            "stat_ellipse"               
#> [143] "stat_unique"                 "geom_blank"                 
#> [145] "geom_spoke"                  "geom_quantile"              
#> [147] "geom_contour"                "geom_contour_filled"        
#> [149] "geom_density_2d"             "geom_density_2d_filled"     
#> [151] "geom_bin_2d"                 "geom_function"              
#> [153] "stat_smooth"                 "stat_bin"                   
#> [155] "stat_count"                  "stat_boxplot"               
#> [157] "stat_density"                "stat_ydensity"              
#> [159] "stat_identity"               "stat_function"              
#> [161] "stat_qq"                     "stat_qq_line"               
#> [163] "stat_sum"                    "position_dodge"             
#> [165] "position_dodge2"             "position_jitter"            
#> [167] "position_jitterdodge"        "position_nudge"             
#> [169] "position_stack"              "position_fill"              
#> [171] "position_identity"           "scale_y_discrete"           
#> [173] "scale_x_reverse"             "scale_y_reverse"            
#> [175] "scale_x_sqrt"                "scale_y_sqrt"               
#> [177] "scale_x_date"                "scale_y_date"               
#> [179] "scale_x_datetime"            "scale_colour_brewer"        
#> [181] "scale_fill_brewer"           "scale_colour_distiller"     
#> [183] "scale_fill_distiller"        "scale_colour_gradient"      
#> [185] "scale_fill_gradient"         "scale_colour_gradient2"     
#> [187] "scale_fill_gradient2"        "scale_colour_gradientn"     
#> [189] "scale_fill_gradientn"        "scale_colour_viridis_d"     
#> [191] "scale_fill_viridis_d"        "scale_colour_viridis_c"     
#> [193] "scale_fill_viridis_c"        "scale_colour_grey"          
#> [195] "scale_fill_grey"             "scale_colour_hue"           
#> [197] "scale_fill_hue"              "scale_colour_identity"      
#> [199] "scale_fill_identity"         "scale_shape"                
#> [201] "scale_linetype"              "scale_size"                 
#> [203] "scale_size_manual"           "scale_size_area"            
#> [205] "scale_alpha"                 "scale_alpha_manual"         
#> [207] "scale_linewidth"             "scale_linewidth_manual"     
#> [209] "scale_colour_discrete"       "scale_fill_discrete"        
#> [211] "scale_colour_continuous"     "scale_fill_continuous"      
#> [213] "scale_x_binned"              "scale_colour_steps"         
#> [215] "scale_fill_steps"            "scale_colour_steps2"        
#> [217] "scale_fill_steps2"           "scale_colour_fermenter"     
#> [219] "scale_fill_fermenter"        "scale_x_time"               
#> [221] "expansion"                   "sec_axis"                   
#> [223] "dup_axis"                    "coord_fixed"                
#> [225] "coord_trans"                 "coord_polar"                
#> [227] "coord_radial"                "xlab"                       
#> [229] "ylab"                        "ggtitle"                    
#> [231] "theme_bw"                    "theme_classic"              
#> [233] "theme_minimal"               "theme_light"                
#> [235] "theme_linedraw"              "theme_gray"                 
#> [237] "theme_void"                  "theme_dark"                 
#> [239] "element_text"                "element_line"               
#> [241] "element_rect"                "element_blank"              
#> [243] "margin"                      "guide_legend"               
#> [245] "guide_colourbar"             "guide_axis"                 
#> [247] "guide_none"                  "guide_bins"                 
#> [249] "guide_coloursteps"           "guide_axis_logticks"        
#> [251] "guide_axis_theta"            "guide_axis_stack"           
#> [253] "geom_hex"                    "stat_bin_2d"                
#> [255] "stat_bin_hex"                "stat_contour"               
#> [257] "stat_contour_filled"         "stat_density_2d"            
#> [259] "stat_density_2d_filled"      "stat_summary_2d"            
#> [261] "stat_summary_hex"            "stat_quantile"              
#> [263] "stat_align"                  "stat_connect"               
#> [265] "stat_manual"                 "annotation_logticks"        
#> [267] "annotation_custom"           "annotation_raster"          
#> [269] "expand_limits"               "xlim"                       
#> [271] "ylim"                        "lims"                       
#> [273] "scale_colour_ordinal"        "scale_fill_ordinal"         
#> [275] "scale_colour_binned"         "scale_fill_binned"          
#> [277] "scale_colour_stepsn"         "scale_fill_stepsn"          
#> [279] "scale_colour_viridis_b"      "scale_fill_viridis_b"       
#> [281] "scale_colour_date"           "scale_fill_date"            
#> [283] "scale_colour_datetime"       "scale_fill_datetime"        
#> [285] "scale_y_binned"              "scale_y_datetime"           
#> [287] "scale_y_time"                "scale_alpha_continuous"     
#> [289] "scale_alpha_discrete"        "scale_alpha_binned"         
#> [291] "scale_alpha_ordinal"         "scale_alpha_identity"       
#> [293] "scale_size_continuous"       "scale_size_discrete"        
#> [295] "scale_size_binned"           "scale_size_ordinal"         
#> [297] "scale_size_identity"         "scale_size_binned_area"     
#> [299] "scale_radius"                "scale_shape_discrete"       
#> [301] "scale_shape_binned"          "scale_shape_ordinal"        
#> [303] "scale_shape_identity"        "scale_linetype_discrete"    
#> [305] "scale_linetype_binned"       "scale_linetype_identity"    
#> [307] "scale_linewidth_continuous"  "scale_linewidth_discrete"   
#> [309] "scale_linewidth_binned"      "scale_linewidth_ordinal"    
#> [311] "scale_linewidth_identity"    "scale_discrete_manual"      
#> [313] "scale_discrete_identity"     "scale_continuous_identity"  
#> [315] "coord_transform"             "facet_null"                 
#> [317] "vars"                        "labeller"                   
#> [319] "label_value"                 "label_both"                 
#> [321] "label_context"               "label_parsed"               
#> [323] "label_wrap_gen"              "label_bquote"               
#> [325] "theme_test"                  "theme_sub_axis"             
#> [327] "theme_sub_axis_x"            "theme_sub_axis_y"           
#> [329] "theme_sub_axis_bottom"       "theme_sub_axis_top"         
#> [331] "theme_sub_axis_left"         "theme_sub_axis_right"       
#> [333] "theme_sub_legend"            "theme_sub_panel"            
#> [335] "theme_sub_plot"              "theme_sub_strip"            
#> [337] "element_geom"                "element_point"              
#> [339] "element_polygon"             "rel"                        
#> [341] "unit"                        "margin_auto"                
#> [343] "margin_part"                 "arrow"                      
#> [345] "guide_custom"                "geom_label_repel"           
#> [347] "geom_richtext"               "new_scale_fill"             
#> [349] "facet_nested"                "facet_nested_wrap"          
#> [351] "facetted_pos_scales"         "element_markdown"           
#> [353] "element_textbox_simple"      "stat_stepribbon"            
#> [355] "scale_ggsurvfit"             "theme_ggsurvfit_default"    
#> [357] "theme_ggsurvfit_KMunicate"   "theme_risktable_default"    
#> [359] "theme_risktable_boxed"       "position_nudge_repel"       
#> [361] "geom_textbox"                "element_textbox"            
#> [363] "strip_nested"                "strip_themed"               
#> [365] "strip_vanilla"               "elem_list_text"             
#> [367] "elem_list_rect"              "facet_grid2"                
#> [369] "facet_wrap2"                 "force_panelsizes"           
#> [371] "new_scale"                   "wrap_plots"                 
#> [373] "plot_layout"                 "plot_annotation"            
#> [375] "plot_spacer"                 "wrap_elements"              
#> [377] "inset_element"               "guide_area"                 
#> [379] "area"                        "free"                       
#> [381] "rtfplot"                     "km_curve"                   
#> [383] "km_ci"                       "censor_mark"                
#> [385] "ref_label"                   "risk_table"                 
#> [387] "ard_number"                  "n_table"                    
#> [389] "text_column"                 "geom"                       
#> [391] "layer_code"                  "call"                       
#> [393] "line"                        "point"                      
#> [395] "errorbar"                    "pointrange"                 
#> [397] "col"                         "text"                       
#> [399] "label"                       "step"                       
#> [401] "ribbon"                      "segment"                    
#> [403] "tile"                        "boxplot"                    
#> [405] "violin"                      "histogram"                  
#> [407] "density"                     "jitter"                     
#> [409] "smooth"                      "hline"                      
#> [411] "vline"                       "abline"                     
#> [413] "text_repel"                  "sina"                       
#> [415] "errorbar_h"                 
tfl_schema("plan_sort")$dots
#> $style
#> [1] "positional"
#> 
#> $key
#> [1] "keys"
#> 
#> $type
#> [1] "list<string>|logical"
#> 
#> $description
#> [1] "The keys to sort by, most important first; a minus for descending; false for the data's order."
#> 
#> $example
#> [1] ".overall" "-n@SOC"   "SOC"      ".depth"   "-n"       "PT"      
#> 
```
