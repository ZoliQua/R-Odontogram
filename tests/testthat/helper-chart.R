# Two charts read from different sources are the same chart if their documents
# agree; `source` is provenance, not content.
unclass_chart <- function(chart) {
  attributes(chart) <- attributes(chart)[c("names")]
  chart
}
