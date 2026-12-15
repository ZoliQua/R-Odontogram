# The reference tooth anatomy.
#
# The engine publishes its 40 measured tooth drawings as flattened polygon
# rings, so a second implementation draws the SAME teeth rather than its own
# approximation of them. That is the point of the artifact and the reason this
# package does not carry artwork of its own.
#
# It is the one part of the published release this package does not ship
# verbatim. The 41 JSON files are 8.3 MiB; `tools/vendor-spec.R` verifies each
# against the release manifest, parses it once, and writes a single compressed
# `geometry.rds` whose rings are already the numeric matrices `grid` wants.
# `VENDORED.json` records the digest of every file it was built from, so the
# derivation is auditable against the published release rather than taken on
# trust -- see [verify_spec()].

#' The published tooth geometry, loaded once per session
#'
#' @return The whole derived object: `index` (the publisher's own tally) and
#'   `templates` (the 40 template documents).
#' @noRd
geometry_object <- function() {
  cached <- .spec_cache[["geometry.rds"]]
  if (!is.null(cached)) {
    return(cached)
  }
  path <- file.path(spec_root(), "geometry.rds")
  if (!nzchar(spec_root()) || !file.exists(path)) {
    stop(
      "The vendored tooth geometry is missing. The package was installed ",
      "without `inst/spec/geometry.rds`; reinstall it, or run ",
      "`Rscript tools/vendor-spec.R <bundle>` from a source checkout.",
      call. = FALSE
    )
  }
  object <- readRDS(path)
  .spec_cache[["geometry.rds"]] <- object
  object
}

#' The reference tooth templates
#'
#' One row per published tooth drawing: which tooth it draws, the artwork it was
#' flattened from, the size of its coordinate space, and how much of it there
#' is. A template named `<n>_occl` is that tooth's occlusal aspect; the rest are
#' the buccal aspect.
#'
#' @return A data frame with `template`, `source`, the template's coordinate
#'   space (`min_x`, `min_y`, `width`, `height`), and `layers`, `shapes`,
#'   `rings` and `points`. The counts are the engine's own, recorded when it
#'   wrote the files. A template's origin is not always 0: a drawing whose
#'   artwork extends left of it carries a negative `min_x`, and ignoring that
#'   offset shifts the tooth.
#'
#' @examples
#' templates <- tooth_templates()
#' nrow(templates)
#' head(templates, 3)
#'
#' @seealso [tooth_geometry()] for one template's outlines, [geometry_info()]
#'   for what flattening changed.
#' @export
tooth_templates <- function() {
  index <- geometry_object()$index$templates
  data.frame(
    template = index$template,
    source = index$source,
    min_x = as.numeric(index$viewBox$minX),
    min_y = as.numeric(index$viewBox$minY),
    width = as.numeric(index$viewBox$width),
    height = as.numeric(index$viewBox$height),
    layers = as.integer(index$layerCount),
    shapes = as.integer(index$shapeCount),
    rings = as.integer(index$ringCount),
    points = as.integer(index$pointCount),
    row.names = NULL,
    stringsAsFactors = FALSE
  )
}

#' One tooth's reference outlines
#'
#' The flattened drawing of a single tooth template: every layer, every shape in
#' paint order, and every shape's rings as `x`/`y` matrices ready for
#' [grid::polygonGrob()].
#'
#' @section Reading a shape:
#' A shape's `rings` are ONE path under the nonzero fill rule, so a shape with
#' several rings has holes rather than several outlines -- draw them as one
#' path, not as separate polygons. A ring with `closed = FALSE` is a stroke and
#' not an outline: closing it adds an edge the drawing does not have. A closed
#' ring does not repeat its first point.
#'
#' Each shape carries the `layer` it belongs to, as an index into `layers`, and
#' its own `style`. Paint is NOT flattened: a `fill` may be a
#' `var(--odon-*, #fallback)` theme token, which is how the engine themes its
#' charts, or a `url(#id)` referring to a gradient under `paints`.
#'
#' @param template A template name, as [tooth_templates()] gives it.
#'
#' @return A list with `template`, `viewBox`, `registration` (the clinical
#'   anchor points the engine registers drawings on, such as the CEJ height),
#'   `paints`, `layers` and `shapes`.
#'
#' @examples
#' upper_central <- tooth_geometry("11")
#' upper_central$viewBox
#' upper_central$registration[["data-cej-y"]]
#'
#' # The first ring of the first shape, as a matrix of coordinates.
#' head(upper_central$shapes[[1]]$rings[[1]]$points)
#'
#' @seealso [tooth_templates()] for the available templates.
#' @export
tooth_geometry <- function(template) {
  if (!is.character(template) || length(template) != 1L || is.na(template)) {
    stop("`template` must be a single template name.", call. = FALSE)
  }
  templates <- geometry_object()$templates
  found <- templates[[template]]
  if (is.null(found)) {
    stop(
      sprintf(
        "`%s` is not a published tooth template. See `tooth_templates()$template`.",
        template
      ),
      call. = FALSE
    )
  }
  found
}

#' What flattening the tooth drawings changed
#'
#' The reference anatomy is published as polygons rather than as the curves the
#' engine draws, so that a consumer needs only a polygon primitive and no SVG
#' renderer. This reports the bounds of that conversion, which are the terms on
#' which the two implementations draw the same teeth.
#'
#' Curves became polylines within `flatten_tolerance` template units --
#' 0.05 u is well under a device pixel on a tooth drawn 1000 px tall -- and
#' coordinates keep `coordinate_precision` decimals, so rounding stays an order
#' of magnitude below that. Transforms were applied and do not survive into the
#' published data.
#'
#' @return A list with `geometry_version`, `flatten_tolerance`,
#'   `coordinate_precision`, `template_count` and the publisher's own `notice`.
#'
#' @examples
#' geometry_info()$flatten_tolerance
#'
#' @seealso [tooth_geometry()] for the outlines themselves.
#' @export
geometry_info <- function() {
  index <- geometry_object()$index
  list(
    geometry_version = index$geometryVersion,
    flatten_tolerance = index$flattenTolerance,
    coordinate_precision = index$coordinatePrecision,
    template_count = index$templateCount,
    notice = index$notice
  )
}
