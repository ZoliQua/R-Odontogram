# The reference tooth anatomy.
#
# The geometry is the one part of the published release this package does not
# ship verbatim: it is parsed and re-serialized at vendor time. That makes the
# conversion a place a fact can be silently lost, so the central test here
# checks the stored object against the PUBLISHER's own tally of what it wrote --
# layer, shape, ring and point counts, per template. A conversion that dropped a
# ring would pass a test written against itself and fails this one.

ids_of <- function(doc) {
  layers <- unlist(lapply(doc$layers, function(x) x$id), use.names = FALSE)
  shapes <- unlist(lapply(doc$shapes, function(x) x$id), use.names = FALSE)
  unique(c(layers, shapes))
}

test_that("every published template is present and listed", {
  templates <- tooth_templates()
  expect_identical(nrow(templates), 40L)
  expect_identical(nrow(templates), geometry_info()$template_count)
  expect_identical(sort(templates$template), sort(names(geometry_object()$templates)))
  expect_false(anyDuplicated(templates$template) > 0L)
})

test_that("the stored geometry agrees with the publisher's own counts", {
  # The conversion is meant to change the SHAPE of the data and nothing else.
  # These four counts were written by the engine when it generated the JSON, so
  # they are an outside opinion about what this file should contain.
  index <- geometry_object()$index$templates
  got <- do.call(rbind, lapply(seq_len(nrow(index)), function(i) {
    doc <- tooth_geometry(index$template[[i]])
    rings <- unlist(lapply(doc$shapes, function(s) s$rings), recursive = FALSE)
    data.frame(
      template = index$template[[i]],
      layers = length(doc$layers),
      shapes = length(doc$shapes),
      rings = length(rings),
      points = sum(vapply(rings, function(r) nrow(r$points), integer(1L))),
      stringsAsFactors = FALSE
    )
  }))
  published <- data.frame(
    template = index$template,
    layers = as.integer(index$layerCount),
    shapes = as.integer(index$shapeCount),
    rings = as.integer(index$ringCount),
    points = as.integer(index$pointCount),
    stringsAsFactors = FALSE
  )
  expect_identical(got, published)
})

test_that("every ring is a matrix of coordinates", {
  # Collected rather than asserted ring by ring: there are eleven thousand of
  # them, and a failure is only useful if it names which.
  wrong <- character()
  for (name in tooth_templates()$template) {
    for (shape in tooth_geometry(name)$shapes) {
      for (ring in shape$rings) {
        pts <- ring$points
        ok <- is.matrix(pts) && is.numeric(pts) && ncol(pts) == 2L &&
          identical(colnames(pts), c("x", "y")) && !anyNA(pts) && nrow(pts) > 0L
        if (!ok) wrong <- c(wrong, paste(name, shape$id))
      }
    }
  }
  expect_identical(wrong, character(0))
})

test_that("a closed ring does not repeat its first point", {
  # The publisher's stated convention, and the reason a drawing can hand a ring
  # straight to a polygon primitive. Repeating the point would add a zero-length
  # edge that some fill rules and most stroke joins do notice.
  repeated <- character()
  for (name in tooth_templates()$template) {
    for (shape in tooth_geometry(name)$shapes) {
      for (ring in shape$rings) {
        pts <- ring$points
        if (!isTRUE(ring$closed) || nrow(pts) < 2L) next
        if (identical(pts[1L, ], pts[nrow(pts), ])) {
          repeated <- c(repeated, paste(name, shape$id))
        }
      }
    }
  }
  expect_identical(repeated, character(0))
})

test_that("an open ring is a stroke and is marked as one", {
  # Closing it would add an edge the drawing does not have, so the flag has to
  # survive the conversion. At least one template must carry one, or this test
  # is checking a field nothing ever sets.
  open <- 0L
  for (name in tooth_templates()$template) {
    for (shape in tooth_geometry(name)$shapes) {
      open <- open + sum(vapply(shape$rings, function(r) !isTRUE(r$closed), logical(1L)))
    }
  }
  expect_gt(open, 0L)
})

test_that("every shape names a layer that exists", {
  # `layer` is a zero-based index into the template's own layer list, as the
  # publisher writes it. An off-by-one here would paint every shape one layer
  # out, which is the kind of error a picture hides.
  wrong <- character()
  for (name in tooth_templates()$template) {
    doc <- tooth_geometry(name)
    indices <- vapply(doc$shapes, function(s) as.integer(s$layer), integer(1L))
    if (any(indices < 0L) || any(indices >= length(doc$layers))) {
      wrong <- c(wrong, name)
    }
  }
  expect_identical(wrong, character(0))
})

test_that("every gradient a shape refers to is published with it", {
  # Paint is deliberately not flattened: a fill may be `url(#id)`. A reference
  # with no gradient behind it would draw as black, or as nothing.
  dangling <- character()
  seen <- 0L
  for (name in tooth_templates()$template) {
    doc <- tooth_geometry(name)
    for (shape in doc$shapes) {
      refs <- unlist(shape$style, use.names = FALSE)
      refs <- refs[grepl("^url\\(#", refs)]
      for (ref in refs) {
        seen <- seen + 1L
        id <- sub("^url\\(#", "", sub("\\)$", "", ref))
        if (!(id %in% names(doc$paints))) dangling <- c(dangling, paste(name, id))
      }
    }
  }
  # There must be some, or this is checking a case the data never produces.
  expect_gt(seen, 0L)
  expect_identical(dangling, character(0))
})

test_that("every drawing instruction in the axis spec names something that exists", {
  # `axes.json` says which SVG element a clinical value activates. If a name has
  # no element anywhere in the published anatomy, that finding cannot be drawn
  # by anyone -- this package or the engine. The id may belong to a group or to
  # a single path, so both are searched.
  axes <- spec_json("axes.json")$axes
  wanted <- character()
  for (axis in axes) {
    for (value in axis$values) {
      if (!is.null(value$svgLayer)) {
        wanted <- c(wanted, unlist(value$svgLayer, use.names = FALSE))
      }
    }
  }
  wanted <- sort(unique(wanted))
  expect_gt(length(wanted), 0L)

  everywhere <- unique(unlist(
    lapply(tooth_templates()$template, function(n) ids_of(tooth_geometry(n))),
    use.names = FALSE
  ))
  expect_identical(setdiff(wanted, everywhere), character(0))
})

test_that("a lingual lesion is drawable only in the occlusal view", {
  # Not an omission: on a buccal-aspect drawing the lingual surface is behind
  # the tooth and there is nothing to paint. A chart that draws only the buccal
  # aspect therefore cannot show a lingual lesion, and the drawing code has to
  # know that rather than silently skip the shape.
  occlusal <- grepl("_occl$", tooth_templates()$template)
  buccal_view <- tooth_templates()$template[!occlusal]
  occlusal_view <- tooth_templates()$template[occlusal]
  expect_gt(length(occlusal_view), 0L)

  has <- function(names, id) {
    names[vapply(names, function(n) id %in% ids_of(tooth_geometry(n)), logical(1L))]
  }
  expect_identical(has(buccal_view, "caries-buccal"), buccal_view)
  expect_identical(has(buccal_view, "caries-lingual"), character(0))
  expect_identical(has(occlusal_view, "caries-lingual"), occlusal_view)
})

test_that("a template's origin is not assumed to be zero", {
  # At least one drawing extends left of its own origin. A consumer that reads
  # width and height but not minX puts that tooth in the wrong place.
  templates <- tooth_templates()
  expect_true(any(templates$min_x < 0))
  expect_true(all(templates$width > 0))
  expect_true(all(templates$height > 0))
})

test_that("the clinical registration points survive", {
  # The CEJ height is what every arch drawing aligns teeth on; losing it would
  # not break a single tooth and would break every chart.
  missing <- character()
  for (name in tooth_templates()$template) {
    reg <- tooth_geometry(name)$registration
    if (!"data-tooth-template" %in% names(reg)) missing <- c(missing, name)
  }
  expect_identical(missing, character(0))
  expect_identical(tooth_geometry("11")$registration[["data-tooth-template"]], "11")
  expect_true(is.finite(as.numeric(tooth_geometry("11")$registration[["data-cej-y"]])))
})

test_that("flattening reports the bounds it worked to", {
  info <- geometry_info()
  expect_identical(info$geometry_version, "1.0.0")
  expect_equal(info$flatten_tolerance, 0.05)
  expect_identical(info$coordinate_precision, 3L)
  expect_true(nzchar(info$notice))
})

test_that("the integrity check catches a tampered geometry file", {
  # It cannot be checked against a published digest -- it is derived, not
  # copied -- so what the check proves is narrower and must actually hold: the
  # file is still the bytes the vendor script wrote.
  tmp <- withr::local_tempdir()
  file.copy(list.files(spec_root(), full.names = TRUE), tmp, recursive = TRUE)
  expect_true(verify_spec_at(tmp))

  saveRDS(list(index = NULL, templates = list()), file.path(tmp, "geometry.rds"))
  expect_error(verify_spec_at(tmp), "geometry.rds", fixed = TRUE)
  expect_error(verify_spec_at(tmp), "differs from the bytes the vendor script wrote", fixed = TRUE)
})

test_that("the integrity check catches a geometry file that went missing", {
  tmp <- withr::local_tempdir()
  file.copy(list.files(spec_root(), full.names = TRUE), tmp, recursive = TRUE)

  unlink(file.path(tmp, "geometry.rds"))
  expect_error(verify_spec_at(tmp), "derived but missing on disk", fixed = TRUE)
})

test_that("the source files behind the derived geometry are recorded, not shipped", {
  # The digests are what makes the derivation auditable against the published
  # release. They must name real published files, and those files must NOT be
  # on disk -- if they were, the package would be shipping both copies.
  derived <- spec_info()$derived
  expect_identical(length(derived), 1L)
  sources <- vapply(derived[[1]]$builtFrom, function(x) x$path, character(1L))
  expect_identical(length(sources), 41L)
  expect_true(all(grepl("^geometry/", sources)))
  expect_true(all(vapply(derived[[1]]$builtFrom, function(x) nchar(x$sha256) == 64L, logical(1L))))
  expect_false(any(file.exists(file.path(spec_root(), sources))))
})

test_that("the geometry readers refuse bad input", {
  expect_error(tooth_geometry("99"), "not a published tooth template", fixed = TRUE)
  expect_error(tooth_geometry(11), "single template name", fixed = TRUE)
  expect_error(tooth_geometry(c("11", "12")), "single template name", fixed = TRUE)
  expect_error(tooth_geometry(NA_character_), "single template name", fixed = TRUE)
})

# ---------------------------------------------------------------------------
# Placement.

test_that("every tooth the package charts has a drawing", {
  # The point of the artifact. A position with no placement is a hole in a
  # chart that only a human looking at the picture would notice.
  permanent <- tooth_placements("permanent")
  expect_identical(sort(as.character(permanent$tooth)), sort(fdi_teeth()))
  expect_false(anyDuplicated(permanent$tooth) > 0L)
})

test_that("a deciduous placement is keyed by the position it sits on", {
  # A chart records a milk tooth as a selection on a permanent position, never
  # as a 5x or 7x number, so a lookup by 54 would find nothing. The template it
  # names is still the deciduous drawing.
  primary <- tooth_placements("primary")
  expect_true(all(as.character(primary$tooth) %in% fdi_teeth()))
  expect_true(all(primary$tooth %% 10 <= 5))
  expect_true(all(as.integer(primary$template) >= 51))
})

test_that("every placement names a drawing that exists", {
  # The join the drawing code will make. A name with no template behind it
  # draws nothing at all.
  placements <- tooth_placements()
  expect_identical(setdiff(placements$template, tooth_templates()$template), character(0))
  # ...and in the other direction: forty drawings shipped, forty used.
  expect_identical(setdiff(tooth_templates()$template, placements$template), character(0))
})

test_that("a mirrored pair is one drawing seen twice", {
  # Tooth 26 is tooth 16's drawing reflected. If the two ever named different
  # templates the halves of a chart would stop matching each other.
  permanent <- tooth_placements("permanent")
  by_tooth <- split(permanent, permanent$tooth)
  partner_quadrant <- c(`1` = 2L, `2` = 1L, `3` = 4L, `4` = 3L)

  for (tooth in names(by_tooth)) {
    row <- by_tooth[[tooth]]
    quadrant <- as.integer(substr(tooth, 1L, 1L))
    twin_no <- partner_quadrant[[as.character(quadrant)]] * 10L + as.integer(substr(tooth, 2L, 2L))
    twin <- by_tooth[[as.character(twin_no)]]
    expect_identical(twin$template, row$template, info = tooth)
    expect_identical(twin$rotate, row$rotate, info = tooth)
    expect_identical(twin$mirror, !row$mirror, info = tooth)
  }
})

test_that("only the occlusal views cover the posterior positions", {
  expect_identical(sort(unique(tooth_placements("permanent_occlusal")$tooth %% 10L)), 4:8)
  expect_identical(sort(unique(tooth_placements("primary_occlusal")$tooth %% 10L)), 4:5)
  expect_identical(nrow(tooth_placements("permanent_occlusal")), 20L)
})

test_that("the transform convention is published in words, not left to guess", {
  # Which reflection it is cannot be read off the numbers: a reflection is a
  # reflection either way, and the wrong one draws a plausible tooth in the
  # wrong place.
  transform <- anatomy_transform()
  expect_identical(transform$order, c("rotate", "mirror"))
  expect_match(transform$origin, "viewBox centre", fixed = TRUE)
  expect_match(transform$mirror, "VERTICAL", fixed = TRUE)
  expect_match(transform$mirror, "left-right", fixed = TRUE)
  expect_identical(transform$profile, "measured")
})

test_that("rotation only takes the two values the convention describes", {
  expect_identical(sort(unique(tooth_placements()$rotate)), c(0L, 180L))
})

test_that("the placement reader refuses a view it does not publish", {
  expect_error(tooth_placements("buccal"), "'arg' should be one of")
  expect_identical(nrow(tooth_placements()), 32L + 20L + 20L + 8L)
})
