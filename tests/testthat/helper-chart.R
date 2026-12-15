# Two charts read from different sources are the same chart if their documents
# agree; `source` is provenance, not content.
unclass_chart <- function(chart) {
  attributes(chart) <- attributes(chart)[c("names")]
  chart
}

#' One Observation component, for the hand-built periodontal bundles
#'
#' @param loinc A LOINC component code, or `NULL` for a locally-coded one.
#' @param qualifier The engine-local site/surface/entrance qualifier.
#' @param quantity,boolean,integer The component's value, whichever applies.
#' @param local The engine-local component code, when `loinc` is `NULL`.
#' @noRd
perio_component <- function(loinc, qualifier, quantity = NULL, boolean = NULL,
                            integer = NULL, local = NULL) {
  system <- spec_json("axes.json")$localSystem
  component <- list(
    code = list(coding = list(
      if (is.null(loinc)) list(system = system, code = local)
      else list(system = .loinc_system, code = loinc)
    )),
    extension = list(list(
      url = .component_bodysite_url,
      valueCodeableConcept = list(coding = list(list(system = system, code = qualifier)))
    ))
  )
  if (!is.null(quantity)) component$valueQuantity <- list(value = quantity, unit = "mm")
  if (!is.null(boolean)) component$valueBoolean <- boolean
  if (!is.null(integer)) component$valueInteger <- integer
  component
}
