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

# ---------------------------------------------------------------------------
# Placement: which drawing goes where.
#
# `spec/geometry/` publishes forty drawings and deliberately says nothing about
# which tooth uses which -- the engine draws one side of the mouth and mirrors
# the other, so thirty-two positions are served by sixteen templates.
# `spec/anatomy.json` carries that map, and is read here rather than
# reconstructed: the quadrant rule looks obvious enough to retype and the
# transform convention is not. Both parts of it are easy to get backwards and a
# wrong one draws a plausible tooth in the wrong place.

#' Which drawing goes where
#'
#' One row per tooth per view: the template that draws it, and how that drawing
#' has to be turned to sit at that position. Four views are published -- the
#' permanent dentition and its occlusal aspect, and the same two for the
#' deciduous drawings.
#'
#' A deciduous row is keyed by the PERMANENT tooth the milk tooth occupies,
#' because that is how a chart records one: a milk tooth is a `toothSelection`
#' on a permanent position, never a 5x or 7x number. The template it names is
#' still the deciduous drawing.
#'
#' @section Applying the transform:
#' Both operations are taken about the TEMPLATE'S OWN viewBox centre -- not the
#' drawing's bounding box, and not the plotting region -- and `rotate` is
#' applied before `mirror`. `rotate` is degrees clockwise and is only ever 0 or
#' 180. `mirror` is a left-right reflection, about the VERTICAL line through
#' that centre. [anatomy_transform()] returns the published wording.
#'
#' @param view Which view to return: `"all"` (the default), or one of
#'   `"permanent"`, `"permanent_occlusal"`, `"primary"`, `"primary_occlusal"`.
#'
#' @return A data frame with `view`, `tooth`, `template`, `rotate` and `mirror`.
#'
#' @examples
#' placements <- tooth_placements("permanent")
#' nrow(placements)
#'
#' # Teeth 16 and 26 are the same drawing, reflected.
#' placements[placements$tooth %in% c(16, 26), ]
#'
#' @seealso [tooth_geometry()] for the drawing a row names,
#'   [anatomy_transform()] for how to apply `rotate` and `mirror`.
#' @export
tooth_placements <- function(view = c("all", "permanent", "permanent_occlusal",
                                      "primary", "primary_occlusal")) {
  view <- match.arg(view)
  published <- spec_json("anatomy.json")$views

  # The published keys are camelCase; the R ones are not. Mapped explicitly
  # rather than by a name transformation, so a renamed view fails here instead
  # of returning an empty frame.
  keys <- c(
    permanent = "permanent",
    permanent_occlusal = "permanentOcclusal",
    primary = "primary",
    primary_occlusal = "primaryOcclusal"
  )
  wanted <- if (identical(view, "all")) keys else keys[view]

  rows <- lapply(names(wanted), function(name) {
    entries <- published[[wanted[[name]]]]
    if (length(entries) == 0L) {
      return(NULL)
    }
    data.frame(
      view = name,
      tooth = vapply(entries, function(e) as.integer(e[["tooth"]]), integer(1L)),
      template = vapply(entries, function(e) as.character(e[["template"]]), character(1L)),
      rotate = vapply(entries, function(e) as.integer(e[["rotate"]]), integer(1L)),
      mirror = vapply(entries, function(e) isTRUE(e[["mirror"]]), logical(1L)),
      row.names = NULL,
      stringsAsFactors = FALSE
    )
  })
  do.call(rbind, rows)
}

#' How to orient a tooth drawing
#'
#' The convention [tooth_placements()]'s `rotate` and `mirror` are written in,
#' as the specification states it. It is published in words because it cannot
#' be inferred from the numbers: a reflection is a reflection whichever axis it
#' is about, and the result is a plausible tooth in the wrong place.
#'
#' @return A list with `origin`, `order`, `rotate` and `mirror`, plus the
#'   document's `profile` and `spec_version`.
#'
#' @examples
#' anatomy_transform()$mirror
#'
#' @seealso [tooth_placements()].
#' @export
anatomy_transform <- function() {
  spec <- spec_json("anatomy.json")
  c(
    spec$transform,
    list(
      profile = spec$profile,
      spec_version = spec$specVersion
    )
  )
}
