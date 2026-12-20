# Moved out of tests/testthat/helper-contract.R (attic): the contract items
# of tfl_fig_schema(), with fixtures/contract/figschema_*.rds.

    # 7. the figure types' arguments
    figschema_km = it(function() tfl_fig_schema("km")),
    figschema_waterfall = it(function() tfl_fig_schema("waterfall")),
    figschema_all = it(function() {
      d <- tfl_fig_schema()
      d[d$type %in% c("km", "waterfall"), , drop = FALSE]
    }),
