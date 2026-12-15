# The clinical vocabulary, read from the specification.
#
# Every axis, every value and every label in this file comes from
# `inst/spec/axes.json`. None of it is retyped into R source: a clinical
# vocabulary that exists in two places diverges, and the whole argument for
# vendoring the engine's contract is that it exists in one. Adding an axis in
# the engine and re-vendoring therefore surfaces it in R with no code change
# here.

#' A scalar from a parsed spec object, or a typed missing value
#'
#' The spec's optional keys are simply absent rather than null, and the
#' columns built from them have to stay type-stable across axes that do and do
#' not carry the key.
#'
#' @param x A parsed list, possibly `NULL`.
#' @param name The key to read.
#' @param default The value to use when the key is absent.
#' @return A length-one vector of `default`'s type.
#' @noRd
spec_scalar <- function(x, name, default) {
  value <- x[[name]]
  if (is.null(value) || length(value) == 0L) {
    return(default)
  }
  value[[1L]]
}

#' The clinical axes the specification declares
#'
#' One row per clinical axis in the vendored specification: the vocabulary the
#' engine charts against, as data. An axis is one clinical question asked of a
#' tooth -- tooth status, caries, mobility, pulp diagnosis -- together with the
#' payload field that answers it and how that answer is shaped.
#'
#' The axes do not cover every field of a tooth record. The per-surface and
#' per-site measurements (`cariesSeverity`, `radiographicDepth`, `perio`, `pi`,
#' `gi`, `mpi`, `mbi`, `furcation`, `plaque`, `kg`) are graded readings rather
#' than vocabulary, and carry no axis; so do `note`, `dxOverrides` and the
#' host-owned `customStates`.
#'
#' @section Axis kinds:
#' \describe{
#'   \item{`enum`}{One value from a closed list. The field holds a single
#'     string.}
#'   \item{`set`}{Any number of values from a closed list. The field holds an
#'     array of strings.}
#'   \item{`boolean`}{Charted or not. The field holds `TRUE`, or is absent.}
#'   \item{`restoration`}{An `enum` that also carries the surfaces it applies
#'     to, named by `surfaces_field`.}
#' }
#'
#' @section Gated axes:
#' `gated` marks an axis the engine filters by tooth and render context -- the
#' predicate is engine-only and is deliberately not published. So a gated axis
#' missing from a tooth record may mean *not charted* or *did not apply to this
#' tooth*, and the two cannot be told apart from the document. Never read the
#' absence of a gated axis as a negative finding.
#'
#' @section Planned interventions:
#' `plan_service` marks an axis that describes an INTERVENTION, which is the
#' only kind a planned change becomes a `ServiceRequest` for in [write_fhir()].
#' A plan chart can differ from the status chart on any axis at all, but a
#' difference on one of the others is an expected OUTCOME of some planned
#' service rather than a service itself -- the pulp being normal again after
#' endodontic treatment is not something to ask for.
#'
#' @return A data frame with one row per axis and the columns `axis`, `field`,
#'   `kind`, `finding_code`, `finding_display`, `value_group`, `skip_value`,
#'   `surfaces_field`, `svg_layer`, `gated`, `plan_service`, `flag` and
#'   `n_values`. Columns that an axis does not declare are `NA`.
#'
#' @examples
#' axes <- odontogram_axes()
#' nrow(axes)
#' head(axes[, c("axis", "kind", "finding_display")])
#'
#' # The axes that are filtered by tooth context, and so cannot be read as
#' # negative when absent:
#' axes$axis[axes$gated]
#'
#' @seealso [axis_values()] for one axis's vocabulary, [spec_info()] for which
#'   specification release these come from.
#' @export
odontogram_axes <- function() {
  cached <- .spec_cache[["axis_table"]]
  if (!is.null(cached)) {
    return(cached)
  }
  axes <- spec_json("axes.json")$axes
  table <- data.frame(
    axis = vapply(axes, function(a) a$id, character(1)),
    field = vapply(axes, function(a) a$field, character(1)),
    kind = vapply(axes, function(a) a$kind, character(1)),
    finding_code = vapply(axes, function(a) spec_scalar(a$finding, "local", NA_character_), character(1)),
    finding_display = vapply(axes, function(a) spec_scalar(a$finding, "display", NA_character_), character(1)),
    value_group = vapply(axes, spec_scalar, character(1), name = "valueGroup", default = NA_character_),
    skip_value = vapply(axes, spec_scalar, character(1), name = "skipValue", default = NA_character_),
    surfaces_field = vapply(axes, spec_scalar, character(1), name = "surfacesField", default = NA_character_),
    svg_layer = vapply(axes, spec_scalar, character(1), name = "svgLayer", default = NA_character_),
    gated = vapply(axes, spec_scalar, logical(1), name = "gated", default = FALSE),
    plan_service = vapply(axes, spec_scalar, logical(1), name = "planService", default = FALSE),
    flag = vapply(axes, spec_scalar, character(1), name = "flag", default = NA_character_),
    n_values = vapply(axes, function(a) length(a$values), integer(1)),
    stringsAsFactors = FALSE
  )
  assign("axis_table", table, envir = .spec_cache)
  table
}

#' The parsed declaration of one axis
#'
#' @param axis An axis id.
#' @return The axis's entry from `axes.json`.
#' @noRd
axis_spec <- function(axis) {
  if (!is.character(axis) || length(axis) != 1L || is.na(axis)) {
    stop("`axis` must be a single axis id.", call. = FALSE)
  }
  axes <- spec_json("axes.json")$axes
  ids <- vapply(axes, function(a) a$id, character(1))
  hit <- match(axis, ids)
  if (is.na(hit)) {
    stop(
      sprintf(
        "`%s` is not a clinical axis in this specification (engine %s, payload %s). See `odontogram_axes()`.",
        axis, spec_info()$engine$version, spec_info()$contract$payloadVersion
      ),
      call. = FALSE
    )
  }
  axes[[hit]]
}

#' The values one clinical axis can take
#'
#' The closed vocabulary of an `enum`, `set` or `restoration` axis, in the order
#' the specification declares it. That order is the clinical order -- severity,
#' or least to most charted -- and is what [axis_factor()] uses for factor
#' levels, so a table or a plot ordered by it is ordered the way the engine
#' presents the axis rather than alphabetically.
#'
#' A `boolean` axis has no vocabulary: it is charted or it is not. Asking for
#' its values returns a zero-row frame rather than an error, so code can walk
#' every axis without special-casing.
#'
#' @param axis An axis id, as in the `axis` column of [odontogram_axes()].
#'
#' @return A data frame with the columns `value` (the id written into the
#'   payload), `code` (the code in the engine's own CodeSystem), `display` (the
#'   English display name) and `svg_layer` (the chart layer the value switches
#'   on, `NA` when it draws nothing).
#'
#' @examples
#' axis_values("mobility")
#' axis_values("caries")$display
#'
#' # A boolean axis has no vocabulary:
#' nrow(axis_values("calculus"))
#'
#' @seealso [axis_factor()] to apply this vocabulary to your own data.
#' @export
axis_values <- function(axis) {
  values <- axis_spec(axis)$values
  if (is.null(values) || length(values) == 0L) {
    return(data.frame(
      value = character(), code = character(),
      display = character(), svg_layer = character(),
      stringsAsFactors = FALSE
    ))
  }
  data.frame(
    value = vapply(values, function(v) v$id, character(1)),
    code = vapply(values, function(v) spec_scalar(v$coding, "local", NA_character_), character(1)),
    display = vapply(values, function(v) spec_scalar(v$coding, "display", NA_character_), character(1)),
    svg_layer = vapply(values, spec_scalar, character(1), name = "svgLayer", default = NA_character_),
    stringsAsFactors = FALSE
  )
}

#' Apply an axis's declared vocabulary to a vector
#'
#' Turns charted values into a factor whose levels are the axis's published
#' values, in the specification's own order. Use it wherever an axis reaches a
#' model, a table or a plot: it fixes the level order once, from the contract,
#' and it refuses a value the specification does not declare instead of letting
#' a typo become a silent `NA`.
#'
#' @param x A character vector of charted values. `NA` is kept as `NA` --
#'   "not charted" is a real state and is not a vocabulary error.
#' @param axis An axis id, as in the `axis` column of [odontogram_axes()].
#' @param include_skip Whether to keep the axis's `skip_value` -- the value that
#'   means *nothing charted on this axis* -- as a level. The default drops it
#'   and maps it to `NA`, which is what it means; pass `TRUE` when you need to
#'   tell an explicit "none" apart from an unexamined tooth.
#'
#' @return A factor with the axis's declared levels.
#'
#' @examples
#' axis_factor(c("m1", "m3", NA, "none"), "mobility")
#'
#' # Keeping the skip value distinguishes "charted as normal" from "not charted":
#' levels(axis_factor("m1", "mobility", include_skip = TRUE))
#'
#' @export
axis_factor <- function(x, axis, include_skip = FALSE) {
  # The axis is checked before `x`, because which axis was asked for decides
  # whether `x` could have been valid at all.
  spec <- axis_spec(axis)
  if (identical(spec$kind, "boolean")) {
    stop(
      sprintf(
        "`%s` is a boolean axis: it is charted or it is not, and has no vocabulary to level.",
        axis
      ),
      call. = FALSE
    )
  }
  if (!is.character(x) && !is.factor(x) && !all(is.na(x))) {
    stop("`x` must be a character vector of charted values.", call. = FALSE)
  }
  x <- as.character(x)
  levels <- axis_values(axis)$value
  unknown <- setdiff(stats::na.omit(x), levels)
  if (length(unknown)) {
    stop(
      sprintf(
        "not declared values of axis `%s`: %s.\nThe specification declares: %s.",
        axis, paste(unknown, collapse = ", "),
        paste(levels, collapse = ", ")
      ),
      call. = FALSE
    )
  }
  skip <- spec_scalar(spec, "skipValue", NA_character_)
  if (!isTRUE(include_skip) && !is.na(skip)) {
    x[!is.na(x) & x == skip] <- NA_character_
    levels <- setdiff(levels, skip)
  }
  factor(x, levels = levels)
}

#' English display names for an axis's values
#'
#' @param axis An axis id, as in the `axis` column of [odontogram_axes()].
#'
#' @return A character vector of display names, named by the value id the
#'   payload carries.
#'
#' @details
#' These are the engine's English display names, the ones it publishes in its
#' own CodeSystem. They are not translations: the engine's user-facing labels
#' are keyed by `labelKey` into its i18n catalogues, which are not part of the
#' specification.
#'
#' @examples
#' axis_labels("pulpDx")
#'
#' @export
axis_labels <- function(axis) {
  values <- axis_values(axis)
  stats::setNames(values$display, values$value)
}
