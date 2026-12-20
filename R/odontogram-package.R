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
#' @section Indices this package does not compute:
#'
#' Absence here is a decision, not an oversight, and it has three causes worth
#' telling apart. A published index whose inputs the chart does not hold cannot
#' be approximated into existence: a number this package printed for a
#' measurement nobody took would be read as that measurement.
#'
#' \describe{
#'   \item{The chart records no input}{The Smith & Knight Tooth Wear Index and
#'     the BEWE need a graded depth per surface; the chart records what wore the
#'     tooth away and not how far (see [tooth_wear_distribution()]). Dean's
#'     index and the Thylstrup-Fejerskov index need an enamel fluorosis score,
#'     and the Dental Aesthetic Index needs crowding, spacing and overjet in
#'     millimetres. No axis carries any of these. Both fluorosis and the DAI are
#'     components of the WHO oral health survey, so these are real gaps in
#'     survey coverage rather than indices out of scope -- they wait on the
#'     engine's specification, not on R code.}
#'   \item{No source this package may read}{The periodontal inflamed surface
#'     area (PISA and PESA, Nesse et al. 2008) is computed from per-tooth root
#'     surface coefficients published as a supplementary spreadsheet. The
#'     coefficients are not reproduced here and are not guessed, so the index is
#'     absent until the source is in hand. It is also no longer claimed in the
#'     package Description, where it was named before it existed.}
#'   \item{The source withdrew it}{The WHO's per-tooth treatment-need codes and
#'     its calculus criterion are not missing from [cpi_modified()]: the 2013
#'     manual withdrew them. See [cpi_sextants()] for what that means for the
#'     two Community Periodontal Index generations.}
#' }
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
