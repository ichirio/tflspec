# Longitudinal figures: individual profiles.

#' Individual profile code (spaghetti / spider)
#'
#' @inheritParams tfl_fig_forest
#' @param value Analysis variable (`AVAL`, `CHG`, `PCHG`, ...).
#' @param legend Legend preset (`none`, `right`, `bottom`, `top`, `inside`, ...).
#' @param palette Palette preset of the group (`spaghetti`, default
#'   `treatment`) or of the best response (`spider`, default `response`).
#' @param style `spaghetti` (one line per subject by visit, coloured by
#'   group, with the group means) or `spider` (percent change in tumour size
#'   over time, coloured by best overall response, with +20% / -30% lines).
#' @param x Time variable (`AVISITN` for spaghetti, `ADY` for spider).
#' @param time_unit Unit shown for a day-based `x` (`days`, `weeks`,
#'   `months`).
#' @param response PARAMCD of the best overall response in `ADRS` (spider).
#' @return A `tfl_code` object: the figure's 'ggplot2' script, a character
#'   vector of class `tfl_code` with its specification in attribute `spec`;
#'   printing it shows the script.
#' @export
tfl_fig_individual <- function(adam = NULL, style = c("spaghetti", "spider"), param = NULL, data = NULL,
                          value = NULL, x = NULL, group = NULL, pop = NULL, where = NULL,
                          response = "BOR", time_unit = "weeks", legend = "right", palette = NULL,
                          key = "USUBJID", theme = "boxed", title = NULL, width = 7.5, height = 4.5,
                          dpi = 300, units = "in", file = NULL, plot_id = "individual") {
  style <- match.arg(style)
  adam <- pp_prep_adam(adam)
  spider <- style == "spider"
  data <- data %or% if (spider) "ADTR" else "ADLB"
  param <- param %or% if (spider) "SDIAM" else "ALT"
  value <- value %or% if (spider) "PCHG" else "AVAL"
  x <- x %or% if (spider) "ADY" else "AVISITN"
  pop <- pop %or% if (spider) "FASFL" else "SAFFL"
  group <- group %or% if (spider) NULL else "TRT01A"
  palette <- palette %or% if (spider) "response" else "treatment"
  pp_q_check_cols(adam, data, c(value, x))
  div <- c(days = 1, weeks = 7, months = 30.4375)[[time_unit]]
  df <- pp_q_eval(adam, data, list(PARAMCD = param), c(group, pop), where = where)
  if (!is.null(pop) && !is.null(df)) df <- df[df[[pop]] %in% "Y", , drop = FALSE]
  steps <- c(list(pp_ds_name(data), pp_q_filter(list(PARAMCD = param), adam[[data]])),
             as.list(pp_q_adsl_join(c(group, pop), key)),
             list(pp_q_pop(pop), pp_q_where(where), sprintf("filter(!is.na(%s), !is.na(%s))", value, x)))
  if (spider) {
    bor_df <- pp_q_eval(adam, "ADRS", list(PARAMCD = response))
    steps <- c(steps,
      sprintf("left_join(adrs |> filter(PARAMCD == %s) |> select(%s, %s = AVALC), by = %s)", q(response), key, response, q(key)),
      if (div != 1) sprintf("mutate(%s = %s / %s)", x, x, format(div)))
    colour_var <- response
    pal <- pp_q_pal("pal", bor_df, "AVALC", "id_df", palette)
    if (is.null(bor_df)) pal <- sub("id_df\\$AVALC", paste0("id_df$", response), pal)
  } else {
    colour_var <- group
    pal <- pp_q_group_pal("pal", df, group, "id_df", palette)
  }
  x_lab <- if (spider) sprintf("Time (%s)", tools::toTitleCase(time_unit)) else {
    lab <- if (!is.null(adam[[data]]) && x %in% names(adam[[data]])) pp_var_label(adam[[data]][[x]]) else ""
    if (nzchar(lab)) lab else x
  }
  y_lab <- if (spider) "Change from baseline in sum of diameters (%)" else pp_q_param_label(adam, data, param, param)
  data_lines <- c(pp_q_load(c(data, "ADSL", if (spider) "ADRS")), pipe_code("id_df", steps), pal)
  plot <- plus_code("p", c(list(
    sprintf("ggplot(id_df, aes(x = %s, y = %s, group = %s, colour = %s))", x, value, key, colour_var),
    if (spider) 'geom_hline(yintercept = 0, colour = "grey40")',
    if (spider) 'geom_hline(yintercept = c(20, -30), linetype = "dashed", colour = "grey60")',
    sprintf("geom_line(alpha = %s)", if (spider) "0.8" else "0.35"),
    if (spider) "geom_point(size = 1)",
    if (!spider) sprintf('stat_summary(aes(group = %s), fun = mean, geom = "line", linewidth = 1.2)', group),
    sprintf("scale_colour_manual(values = pal, na.value = \"grey70\"%s)", if (spider) ", breaks = names(pal)" else ""),
    sprintf("labs(x = %s, y = %s%s)", pp_axis_title(x_lab), pp_axis_title(y_lab), if (!is.null(title)) paste0(", title = ", q(title)) else "")),
    as.list(pp_theme_lines(theme)), as.list(pp_q_legend(legend))))
  pp_q_script(plot_id, if (spider) "Spider plot" else "Spaghetti plot", title, c("dplyr", "ggplot2"),
              data_lines, c(plot, "fig <- p"), width, height, dpi, units, file)
}
