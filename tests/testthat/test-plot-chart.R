# The drawing is checked by its STRUCTURE, never by comparing pixels. A snapshot
# image would fail on a different graphics device, a different freetype, a
# different machine -- and it would fail identically whether a tooth moved or a
# font did. What a chart has to get right is which teeth are drawn, which
# template draws each, how it is turned, where it sits relative to its
# neighbours and which shapes of it are shown. All of that is in the grob.

chart_of <- function(teeth = list(), plan = NULL) {
  payload <- list(version = "2.22", globals = list(), teeth = teeth)
  if (!is.null(plan)) {
    payload$plan <- plan
  }
  odontogram_chart(payload)
}

test_that("every permanent position is drawn, charted or not", {
  grob <- odontogram_grob(chart_of())
  expect_identical(nrow(grob$teeth), 32L)
  expect_identical(sort(grob$teeth$tooth), sort(fdi_teeth()))
  # An uncharted tooth is a sound tooth. It has to draw something, or an
  # unexamined mouth would come out toothless.
  for (entry in grob$drawn) {
    expect_gt(length(entry$shapes), 0L)
  }
})

test_that("the arches are columns from the patient's right, lower under upper", {
  grob <- odontogram_grob(chart_of())
  upper <- grob$teeth[grob$teeth$arch == "upper", ]
  lower <- grob$teeth[grob$teeth$arch == "lower", ]
  expect_identical(upper$tooth, c(paste0("1", 8:1), paste0("2", 1:8)))
  expect_identical(lower$tooth, c(paste0("4", 8:1), paste0("3", 1:8)))

  # NOT `fdi_teeth()`'s lower half, which runs from the patient's LEFT. Drawn in
  # that order the third molars would sit diagonally opposite each other.
  expect_false(identical(lower$tooth, fdi_teeth()[17:32]))

  # The two arches are each CENTRED, not aligned column by column: a lower
  # incisor is narrower than the upper one it occludes with, so the columns
  # cannot line up and the midlines are what has to.
  span <- function(rows, which_rows) {
    lefts <- vapply(which_rows, function(e) unname(e$clip[["x"]]), numeric(1L))
    widths <- vapply(which_rows, function(e) unname(e$clip[["width"]]), numeric(1L))
    c(min(lefts), max(lefts + widths))
  }
  is_upper <- grob$teeth$arch == "upper"
  upper_span <- span(upper, grob$drawn[is_upper])
  lower_span <- span(lower, grob$drawn[!is_upper])
  expect_equal(mean(upper_span), mean(lower_span), tolerance = 1e-6)

  # And the upper arch is the one at the top: the chart counts y DOWNWARDS, as
  # the artwork's own coordinates do.
  expect_lt(max(upper$y), min(lower$y))
})

test_that("the published transform is what turns each tooth", {
  grob <- odontogram_grob(chart_of())
  turned <- stats::setNames(grob$teeth$rotate, grob$teeth$tooth)
  flipped <- stats::setNames(grob$teeth$mirror, grob$teeth$tooth)
  # Quadrants 3 and 4 are the upper drawings turned over; quadrants 2 and 3 are
  # the patient's left, drawn by mirroring the right. Read from `anatomy.json`,
  # not decided here.
  expect_identical(unname(turned[c("18", "28", "38", "48")]), c(0L, 0L, 180L, 180L))
  expect_identical(unname(flipped[c("18", "28", "38", "48")]), c(FALSE, TRUE, FALSE, TRUE))
  for (tooth in fdi_teeth()) {
    place <- tooth_placements("permanent")
    row <- place[place$tooth == as.integer(tooth), ]
    expect_identical(turned[[tooth]], row$rotate)
    expect_identical(flipped[[tooth]], row$mirror)
  }
})

test_that("a milk tooth is drawn with the deciduous artwork", {
  grob <- odontogram_grob(chart_of(list(`11` = list(toothSelection = "milktooth"))))
  permanent <- tooth_placements("permanent")
  primary <- tooth_placements("primary")
  expect_identical(
    grob$teeth$template[grob$teeth$tooth == "11"],
    primary$template[primary$tooth == 11L]
  )
  # And only that tooth.
  expect_identical(
    grob$teeth$template[grob$teeth$tooth == "21"],
    permanent$template[permanent$tooth == 21L]
  )
})

test_that("a finding shows the elements the render contract names", {
  bare <- odontogram_grob(chart_of())
  carious <- odontogram_grob(chart_of(list(
    `16` = list(caries = list("caries-occlusal"))
  )))
  # An element the contract names may be a LAYER rather than a shape -- caries
  # is a `<g>` of unnamed paths -- so a shape's own id is not enough to find it.
  ids_of <- function(grob, tooth) {
    entry <- Filter(function(e) identical(e$tooth, tooth), grob$drawn)[[1L]]
    unique(unlist(lapply(entry$shapes, function(s) c(s$id, s$layers))))
  }
  expect_false("caries-occlusal" %in% ids_of(bare, "16"))
  expect_true("caries-occlusal" %in% ids_of(carious, "16"))
  # The neighbours are untouched.
  expect_identical(ids_of(bare, "17"), ids_of(carious, "17"))
})

test_that("the occlusal view draws the posterior teeth and the lingual lesions", {
  chart <- chart_of(list(`16` = list(caries = list("caries-lingual"))))
  front <- odontogram_grob(chart, view = "front")
  occlusal <- odontogram_grob(chart, view = "occlusal")
  expect_identical(nrow(occlusal$teeth), 20L)
  expect_true(all(as.integer(substring(occlusal$teeth$tooth, 2L)) >= 4L))

  ids_of <- function(grob) {
    entry <- Filter(function(e) identical(e$tooth, "16"), grob$drawn)[[1L]]
    unique(unlist(lapply(entry$shapes, function(s) c(s$id, s$layers))))
  }
  # On a buccal aspect the lingual surface is behind the tooth, so there is
  # nothing to paint. This is the one case where the view changes WHICH
  # findings are visible rather than only how they look.
  expect_false("caries-lingual" %in% ids_of(front))
  expect_true("caries-lingual" %in% ids_of(occlusal))
})

test_that("base = FALSE drops the backdrop and nothing else", {
  chart <- chart_of(list(`16` = list(caries = list("caries-occlusal"))))
  with_base <- odontogram_grob(chart)
  without <- odontogram_grob(chart, base = FALSE)
  ids_of <- function(grob) unlist(lapply(grob$drawn, function(e) {
    unlist(lapply(e$shapes, function(s) c(s$id, s$layers)))
  }))
  dropped <- setdiff(ids_of(with_base), ids_of(without))
  expect_setequal(dropped, c("base", "bone-base", "gum-base"))
  expect_true("caries-occlusal" %in% ids_of(without))
})

test_that("a colour token override reaches the shapes it names", {
  plain <- odontogram_grob(chart_of())
  tinted <- odontogram_grob(chart_of(), tokens = c("tooth-body" = "#123456"))
  fill_of <- function(grob) {
    entry <- Filter(function(e) identical(e$tooth, "11"), grob$drawn)[[1L]]
    shape <- Filter(function(s) identical(s$id, "tooth-base"), entry$shapes)[[1L]]
    shape$fill
  }
  expect_identical(fill_of(plain), "#ebebeb")
  expect_identical(fill_of(tinted), "#123456")
  expect_error(odontogram_grob(chart_of(), tokens = c("#123456")), "NAMED")
  expect_error(odontogram_grob(chart_of(), tokens = c(nonsense = "#123456")), "not colour tokens")
})

test_that("every drawn shape resolves to a paintable style", {
  grob <- odontogram_grob(chart_of(list(
    `16` = list(caries = list("caries-occlusal")),
    `21` = list(restorationType = "crown", restorationMaterial = "zircon"),
    `36` = list(toothSelection = "implant")
  )))
  for (entry in grob$drawn) {
    for (shape in entry$shapes) {
      # `NA` is legitimate -- `fill: none` on a stroked path -- but a shape with
      # neither fill nor stroke would be drawn and seen by nobody, which is the
      # signature of a paint value that failed to resolve.
      expect_true(
        !is.na(shape$fill) || !is.na(shape$colour),
        info = paste(entry$tooth, shape$id)
      )
      expect_true(is.finite(shape$width) && shape$width > 0)
      expect_true(is.finite(shape$alpha) && shape$alpha > 0 && shape$alpha <= 1)
    }
  }
})

test_that("a gradient fill becomes a flat colour, not a dropped one", {
  grob <- odontogram_grob(chart_of(), view = "occlusal")
  fills <- unlist(lapply(grob$drawn, function(e) {
    vapply(e$shapes, function(s) s$fill, character(1L))
  }))
  expect_true(any(grepl("^#[0-9A-Fa-f]{6}$", fills)))
  expect_false(any(grepl("^url\\(|^var\\(", stats::na.omit(fills))))
})

test_that("a finding the plan adds is drawn dashed", {
  chart <- chart_of(
    teeth = list(`16` = list(caries = list("caries-occlusal"))),
    plan = list(`16` = list(
      caries = list("caries-occlusal"),
      fillingSurfaces = list("occlusal"),
      fillingSurfaceMaterials = list(occlusal = "composite")
    ))
  )
  planned <- odontogram_grob(chart, side = "plan")
  entry <- Filter(function(e) identical(e$tooth, "16"), planned$drawn)[[1L]]
  proposed <- vapply(entry$shapes, function(s) isTRUE(s$proposed), logical(1L))
  expect_true(any(proposed))
  # The filling the plan adds is proposed; the tooth it sits on is not.
  ids <- vapply(entry$shapes, function(s) s$id, character(1L))
  expect_false(isTRUE(entry$shapes[[which(ids == "tooth-base")[[1L]]]]$proposed))
  expect_true(any(proposed & vapply(entry$shapes, function(s) {
    any(grepl("^filling", c(s$id, s$layers)))
  }, logical(1L))))

  # The status side of the same chart proposes nothing.
  status <- odontogram_grob(chart, side = "status")
  expect_false(any(unlist(lapply(status$drawn, function(e) {
    vapply(e$shapes, function(s) isTRUE(s$proposed), logical(1L))
  }))))
})

test_that("each tooth is clipped to its own published viewBox", {
  grob <- odontogram_grob(chart_of())
  for (i in seq_len(nrow(grob$teeth))) {
    entry <- grob$drawn[[i]]
    box <- tooth_geometry(grob$teeth$template[[i]])$viewBox
    expect_equal(entry$clip[["width"]], box$width, tolerance = 1e-9)
    expect_equal(entry$clip[["height"]], box$height, tolerance = 1e-9)
  }
  # Adjacent columns do not overlap: the backdrop of one tooth must not paint
  # over its neighbour.
  upper <- grob$teeth[grob$teeth$arch == "upper", ]
  lefts <- vapply(grob$drawn[grob$teeth$arch == "upper"],
                  function(e) unname(e$clip[["x"]]), numeric(1L))
  widths <- vapply(grob$drawn[grob$teeth$arch == "upper"],
                   function(e) unname(e$clip[["width"]]), numeric(1L))
  expect_true(all(diff(lefts) > 0))
  expect_true(all(lefts[-1L] >= (lefts + widths)[-length(lefts)] - 1e-9))
  expect_identical(nrow(upper), 16L)
})

test_that("stroke widths are converted at draw time, not frozen into the grob", {
  grob <- odontogram_grob(chart_of())
  device <- tempfile(fileext = ".png")
  grDevices::png(device, width = 400, height = 200)
  on.exit({
    grDevices::dev.off()
    unlink(device)
  }, add = TRUE)
  grid::grid.newpage()
  drawn <- grid::makeContent(grob)
  expect_identical(length(drawn$children), nrow(grob$teeth))
  first <- drawn$children[[1L]]
  expect_true(grepl("^tooth", first$name))
  widths <- vapply(first$children, function(g) g$gp$lwd, numeric(1L))
  expect_true(all(is.finite(widths) & widths > 0))
})

test_that("a chart is required, and a plan has to exist to be drawn", {
  expect_error(odontogram_grob(list(teeth = list())), class = "error")
  expect_error(odontogram_grob(chart_of(), side = "plan"), "carries no plan")
  expect_error(odontogram_grob(chart_of(), gap = -1), "non-negative")
  expect_error(odontogram_grob(chart_of(), arch_gap = NA), "non-negative")
  expect_error(odontogram_grob(chart_of(), view = "sagittal"), class = "error")
})

test_that("no switchable element is drawn unless the contract made it visible", {
  # The sharp one. The artwork ships twenty-odd elements per template VISIBLE
  # that must not be drawn until a finding asks for them -- the implant body,
  # the milk-tooth crown, and one layer per restoration material. Fall back to
  # the published `display` for those and every sound tooth comes out as an
  # implant wearing six crowns at once. `clearLayers` is what says which ids are
  # switched rather than fixed, and this is the test that holds it to that.
  switchable <- unlist(render_spec()[["clearLayers"]], use.names = FALSE)
  records <- list(
    sound = list(),
    carious = list(caries = list("caries-occlusal")),
    crowned = list(restorationType = "crown", restorationMaterial = "zircon"),
    implant = list(toothSelection = "implant"),
    milk = list(toothSelection = "milktooth")
  )
  for (name in names(records)) {
    for (view in c("front", "occlusal")) {
      chart <- chart_of(stats::setNames(list(records[[name]]), "16"))
      grob <- odontogram_grob(chart, view = view)
      entry <- Filter(function(e) identical(e$tooth, "16"), grob$drawn)[[1L]]
      drawn <- unique(stats::na.omit(unlist(lapply(entry$shapes, function(s) {
        c(s$id, s$layers)
      }))))
      allowed <- tooth_layers(records[[name]], view = view)$id
      expect_identical(
        setdiff(intersect(drawn, switchable), allowed), character(),
        info = paste(name, view)
      )
    }
  }
})

test_that("mesial points at the midline in every quadrant", {
  # What the mirror is FOR. The artwork draws one side of the mouth; the other
  # is the same drawing reflected, and getting that backwards puts every
  # approximal lesion on the wrong surface of the wrong tooth -- a chart that
  # looks entirely plausible and is wrong about which contact is carious.
  centre_of <- function(tooth) {
    chart <- chart_of(stats::setNames(
      list(list(caries = list("caries-mesial"))), tooth
    ))
    grob <- odontogram_grob(chart)
    entry <- Filter(function(e) identical(e$tooth, tooth), grob$drawn)[[1L]]
    marks <- Filter(function(s) "caries-mesial" %in% c(s$id, s$layers), entry$shapes)
    expect_gt(length(marks), 0L)
    points <- do.call(rbind, unlist(lapply(marks, function(s) s$rings), recursive = FALSE))
    c(
      lesion = mean(range(points[, "x"])),
      cell = unname(entry$clip[["x"]] + entry$clip[["width"]] / 2)
    )
  }
  # Quadrants 1 and 4 are drawn on the left of the chart, so their mesial
  # surfaces face right; quadrants 2 and 3 are on the right and face left.
  for (tooth in c("16", "46")) {
    at <- centre_of(tooth)
    expect_gt(at[["lesion"]], at[["cell"]])
  }
  for (tooth in c("26", "36")) {
    at <- centre_of(tooth)
    expect_lt(at[["lesion"]], at[["cell"]])
  }
})

test_that("an arch's teeth are aligned on their cement-enamel junctions", {
  # The CEJ is the one landmark every template publishes and the line a
  # clinician reads recession and bone level against. Aligning on the viewBox
  # instead would stagger the gum line by a couple of millimetres per tooth --
  # invisible as a bug, fatal as a measurement.
  grob <- odontogram_grob(chart_of(list(`11` = list(toothSelection = "milktooth"))))
  placed <- vapply(seq_len(nrow(grob$teeth)), function(i) {
    doc <- tooth_geometry(grob$teeth$template[[i]])
    box <- doc$viewBox
    cej <- as.numeric(doc$registration[["data-cej-y"]])
    if (identical(grob$teeth$rotate[[i]], 180L)) {
      cej <- 2 * (box$minY + box$height / 2) - cej
    }
    cej + grob$teeth$y[[i]]
  }, numeric(1L))
  for (arch in c("upper", "lower")) {
    these <- placed[grob$teeth$arch == arch]
    expect_equal(diff(range(these)), 0, tolerance = 1e-9)
  }
  # The two arches are not at the same height -- there is a gap between them.
  expect_lt(
    max(placed[grob$teeth$arch == "upper"]),
    min(placed[grob$teeth$arch == "lower"])
  )
})

test_that("the bone is outside the arch and the crowns face the occlusal plane", {
  # The one orientation fact a drawing cannot be wrong about. An SVG counts y
  # downwards and `grid` counts it upwards, so an arch drawn without thinking
  # about it comes out as a maxilla with its roots hanging below the crowns --
  # a picture that looks like a dental chart and is of an impossible mouth.
  #
  # Both landmarks here are published: the crown is found as the widest part of
  # the silhouette, which `data-crown-left`/`data-crown-right` confirm, and the
  # alveolar bone is the artwork's own `bone-base`.
  grob <- odontogram_grob(chart_of())
  place <- function(tooth) {
    entry <- Filter(function(e) identical(e$tooth, tooth), grob$drawn)[[1L]]
    centre_of <- function(id) {
      shapes <- Filter(function(s) id %in% c(s$id, s$layers), entry$shapes)
      points <- do.call(rbind, unlist(lapply(shapes, function(s) s$rings), recursive = FALSE))
      mean(range(points[, "y"]))
    }
    outline <- Filter(function(s) identical(s$id, "tooth-base"), entry$shapes)[[1L]]
    points <- do.call(rbind, outline$rings)
    at <- seq(min(points[, "y"]), max(points[, "y"]), length.out = 40L)
    widths <- vapply(at, function(y) {
      near <- abs(points[, "y"] - y) < 1.5
      if (!any(near)) NA_real_ else diff(range(points[near, "x"]))
    }, numeric(1L))
    c(crown = at[[which.max(widths)]], bone = centre_of("bone-base"))
  }
  # The chart's y runs DOWNWARDS, so a smaller value is higher on the page.
  upper <- place("11")
  expect_lt(upper[["bone"]], upper[["crown"]])
  lower <- place("41")
  expect_gt(lower[["bone"]], lower[["crown"]])

  # The published crown width is what says the widest part of the outline is
  # the crown and not a flared root -- without it this test could pass upside
  # down on a tooth whose furcation happens to be broad.
  registration <- tooth_geometry("11")$registration
  published <- as.numeric(registration[["data-crown-right"]]) -
    as.numeric(registration[["data-crown-left"]])
  entry <- Filter(function(e) identical(e$tooth, "11"), grob$drawn)[[1L]]
  outline <- Filter(function(s) identical(s$id, "tooth-base"), entry$shapes)[[1L]]
  points <- do.call(rbind, outline$rings)
  expect_equal(diff(range(points[, "x"])), published, tolerance = 0.2)
})

test_that("a finding this view cannot draw is reported, not dropped", {
  # `caries-lingual` and the lingual filling materials exist only on the
  # occlusal drawings: on a buccal aspect the lingual surface is behind the
  # tooth. Drawing the chart anyway and saying nothing would be a chart that
  # disagrees with its own data.
  chart <- odontogram_chart(list(
    version = "2.22", globals = list(),
    teeth = list(`16` = list(caries = list("caries-lingual", "caries-occlusal")))
  ))
  expect_message(
    grob <- odontogram_grob(chart),
    "caries=caries-lingual"
  )
  # The contract's own name for the finding: axis and value, not a layer id.
  expect_identical(grob$unshown, list(`16` = "caries=caries-lingual"))
  # The occlusal view draws it, so there is nothing to report there.
  expect_silent(odontogram_grob(chart, view = "occlusal"))
  expect_identical(odontogram_grob(chart, view = "occlusal")$unshown, list())
})

test_that("the other view is offered only for a tooth that has one", {
  posterior <- odontogram_chart(list(
    version = "2.22", globals = list(),
    teeth = list(`16` = list(caries = list("caries-lingual")))
  ))
  anterior <- odontogram_chart(list(
    version = "2.22", globals = list(),
    teeth = list(`11` = list(caries = list("caries-lingual")))
  ))
  expect_message(odontogram_grob(posterior), 'view = "occlusal"')
  # The occlusal set covers the posterior positions only, so a palatal lesion
  # on an incisor is shown by no view at all. Offering one would send the
  # caller after a chart that cannot exist.
  messages <- testthat::capture_messages(odontogram_grob(anterior))
  expect_true(any(grepl("caries-lingual", messages)))
  expect_false(any(grepl("occlusal", messages)))
})

test_that("a sound chart says nothing", {
  expect_silent(odontogram_grob(odontogram_chart(list(
    version = "2.22", globals = list(), teeth = list()
  ))))
})

test_that("the status and the plan can be drawn for comparison", {
  chart <- odontogram_chart(list(
    version = "2.22", globals = list(),
    teeth = list(`16` = list(caries = list("caries-occlusal"))),
    plan = list(`16` = list(restorationType = "crown", restorationMaterial = "zircon"))
  ))
  grDevices::pdf(NULL)
  on.exit(grDevices::dev.off(), add = TRUE)
  pair <- plot_chart(chart, side = "both")
  expect_identical(names(pair), c("status", "plan"))
  expect_identical(pair$status$side, "status")
  expect_identical(pair$plan$side, "plan")
  # The plan's crown is a finding the status chart does not have, so it is
  # drawn proposed; the status chart has nothing proposed at all.
  proposed_in <- function(grob) {
    sum(vapply(grob$drawn, function(tooth) {
      sum(vapply(tooth$shapes, function(s) isTRUE(s$proposed), logical(1L)))
    }, integer(1L)))
  }
  expect_gt(proposed_in(pair$plan), 0L)
  expect_identical(proposed_in(pair$status), 0L)
})
