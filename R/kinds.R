# The report kinds, one definition: inst/spec/kinds.yml (read by
# .tpl_kinds_table(), R/tpl_chain.R).  Code that checks or branches on a
# report's kind takes them from here, not a list of its own.

# The report kinds (kinds.yml `kinds:`): table, listing, figure
.kinds <- function() .tpl_kinds_table()$kinds

# The kinds whose content is a table plan (kinds.yml `tabular:`): table,
# listing.  `kind %in% .kind_tabular()`
.kind_tabular <- function() as.character(unlist(.tpl_kinds_table()$tabular))
