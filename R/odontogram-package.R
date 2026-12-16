#' odontogram: clinical dental charting, scientific indices and graphics
#'
#' Reads, writes, analyses and draws clinical dental charts.
#'
#' @section The specification is not defined here:
#'
#' The clinical contract this package implements — the axis vocabulary, the
#' chart document schema, the HL7 FHIR terminology, the behaviour of the 2017
#' periodontal classification, and the reference tooth anatomy — is published by
#' the React Advanced Odontogram engine and vendored under `inst/spec/` at a
#' pinned version. It is read-only data: a clinical axis, an enum value or a
#' bound is read from the spec rather than retyped into R source, and this
#' package runs the engine's own conformance fixtures as tests so that the two
#' implementations cannot drift apart unnoticed.
#'
#' See `vignette("introduction", package = "odontogram")` once it exists, and
#' the engine at <https://github.com/ZoliQua/React-Advanced-Odontogram>.
#'
#' @importFrom grid makeContent
#' @keywords internal
"_PACKAGE"

.onLoad <- function(libname, pkgname) {
  # The ggplot2 layer is built here rather than at build time: `ggplot2` is a
  # suggested dependency, and `ggproto()` cannot be called while byte-compiling
  # a namespace that may be installed without it.
  if (requireNamespace("ggplot2", quietly = TRUE)) {
    assign("GeomOdontogram", make_geom_odontogram(), envir = asNamespace(pkgname))
  }
  invisible()
}
