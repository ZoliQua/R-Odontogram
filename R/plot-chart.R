# The clinical odontogram.
#
# Everything this file needs is already published and already read: the outlines
# come from `geometry.rds`, which drawing goes where from `anatomy.json`, and
# which parts of a drawing a finding shows from `render.json`. So the drawing
# code holds no clinical knowledge at all -- no layer names, no quadrant rule,
# no colour. It arranges published polygons and paints them with published
# colours, which is the whole reason the R chart and the TypeScript chart are the
# same chart rather than two drawings of the same idea.
#
# `grid` and nothing else. A clinical chart is a precise geometric drawing and
# the flattened geometry needs only a polygon primitive, so there is no system
# dependency to install and nothing to approximate.

#' The teeth a chart is drawn across, in anatomical column order
#'
#' NOT [fdi_teeth()]. That is the order a chart document stores its teeth in --
#' upper right to upper left, then lower LEFT to lower right, which is how a
#' chart is read. Drawn in that order the lower arch comes out back to front,
#' with the lower left under the upper right.
#'
#' @param view `"front"` or `"occlusal"`.
#' @return A list with `upper` and `lower`, each a character vector of FDI
#'   numbers from the patient's right to the patient's left.
#' @noRd
arch_columns <- function(view) {
  upper <- c(paste0("1", 8:1), paste0("2", 1:8))
  lower <- c(paste0("4", 8:1), paste0("3", 1:8))
  if (identical(view, "occlusal")) {
    # Only the posterior positions have an occlusal drawing; the anterior ones
    # are not missing from the artwork, they have no occlusal surface to draw.
    posterior <- function(x) x[as.integer(substring(x, 2L)) >= 4L]
    upper <- posterior(upper)
    lower <- posterior(lower)
  }
  list(upper = upper, lower = lower)
}

#' The ids of the bone and gum backdrop
#'
#' Not a clinical finding: the alveolar bone and the gingiva are drawn behind
#' every tooth so a chart looks like a mouth. `plot_chart(base = FALSE)` leaves
#' them out, which is usually what a figure wants.
#' @noRd
BACKDROP_LAYERS <- c("base", "bone-base", "gum-base")

#' Each shape's chain of enclosing layers
#'
#' Computed once per template and cached: resolving it per shape per tooth would
#' walk the same twelve-deep chains eight thousand times a chart.
#'
#' @param template A template name.
#' @return A list, one entry per shape, of 1-based layer indices from the shape's
#'   own layer outwards.
#' @noRd
layer_chains <- function(template) {
  key <- paste0("layer_chain|", template)
  cached <- .spec_cache[[key]]
  if (!is.null(cached)) {
    return(cached)
  }
  doc <- tooth_geometry(template)
  parents <- lapply(doc$layers, function(l) l$parent)
  chains <- lapply(doc$shapes, function(shape) {
    idx <- shape$layer
    chain <- integer()
    while (!is.null(idx) && length(idx) == 1L && !is.na(idx)) {
      chain <- c(chain, as.integer(idx) + 1L)
      idx <- parents[[as.integer(idx) + 1L]]
    }
    chain
  })
  assign(key, chains, envir = .spec_cache)
  chains
}

#' Every id a template carries
#'
#' Layers and shapes alike, because an `svgLayer` may name either. Used to tell
#' a finding the artwork simply does not draw in this view from one it draws and
#' leaves hidden -- the first is a chart that silently disagrees with its own
#' data, the second is ordinary.
#'
#' @param template A template name.
#' @return A character vector of ids, without duplicates.
#' @noRd
template_ids <- function(template) {
  key <- paste0("template_ids|", template)
  cached <- .spec_cache[[key]]
  if (!is.null(cached)) {
    return(cached)
  }
  doc <- tooth_geometry(template)
  ids <- c(
    vapply(doc$layers, function(l) json_scalar_chr(l$id), character(1L)),
    vapply(doc$shapes, function(s) json_scalar_chr(s$id), character(1L))
  )
  ids <- unique(ids[!is.na(ids)])
  assign(key, ids, envir = .spec_cache)
  ids
}

#' Which of the contract's rules this record fires, and whether they draw
#'
#' The same matching the renderer does, down to the context gate, but recording
#' WHICH rule fired rather than what it switched on. A rule id is `axis=value`.
#'
#' A rule that fires and switches nothing on or off is the contract stating,
#' explicitly, that this view has no drawing for that finding -- the front view
#' publishes `caries=caries-lingual` with an empty effect, because on a buccal
#' aspect the lingual surface is behind the tooth. That empty rule is the
#' signal; it is not a gap in the specification.
#'
#' @param record One tooth's record.
#' @param view A view of the render contract.
#' @return A named logical vector, rule id -> whether it draws anything.
#' @noRd
fired_rules <- function(record, view) {
  spec <- render_view(view)
  context <- render_context_for(spec, record)
  out <- logical()
  for (rule in spec[["rules"]]) {
    rule_context <- json_scalar_chr(rule[["context"]])
    if (!identical(rule_context, "any") &&
        !identical(rule_context, json_scalar_chr(context[["id"]]))) {
      next
    }
    if (!rule_applies(rule[["axes"]], record)) {
      next
    }
    id <- json_scalar_chr(rule[["id"]])
    draws <- length(rule[["on"]]) > 0L || length(rule[["off"]]) > 0L
    # A finding may have a rule per context; it draws if ANY of them does.
    out[[id]] <- isTRUE(unname(out[id])) || draws
  }
  out
}

#' What this view cannot draw of a record
#'
#' The findings whose rules fire and draw nothing. Read from the contract, never
#' from a surface named here.
#'
#' Compared at the RULE and not the layer, which is what makes it mean
#' something: the two views' drawings name their own anatomy differently --
#' cusps and fissures exist only on an occlusal template, beauty highlights only
#' on a front one -- and a layer-level difference is mostly that. A rule is
#' `axis=value`, so a difference here is a finding the chart carries.
#'
#' @param record One tooth's record.
#' @param view The view being drawn.
#' @return A character vector of rule ids, empty when the view draws everything.
#' @noRd
unshown_findings <- function(record, view) {
  fired <- fired_rules(record, view)
  names(fired)[!fired]
}

#' Which of those the other view would draw
#'
#' @param record One tooth's record.
#' @param view The view being drawn.
#' @return A character vector of rule ids.
#' @noRd
drawn_elsewhere <- function(record, view) {
  other <- if (identical(view, "front")) "occlusal" else "front"
  fired <- fired_rules(record, other)
  names(fired)[fired]
}

#' Say what this view cannot draw
#'
#' A finding the chart carries and the view has no drawing for is reported,
#' once per chart, rather than dropped. The caller gets the teeth and the
#' findings by name, so the message is actionable instead of a count.
#'
#' Not a warning: on a buccal aspect a lingual surface is genuinely behind the
#' tooth, so this is the view working as published, not a fault. It is a
#' `message()`, so `suppressMessages()` silences it like any other.
#'
#' The other view is only offered where it would actually help -- the finding
#' has to DRAW there, and the tooth has to have a drawing there at all. The
#' occlusal set covers the posterior positions, so a palatal lesion on an
#' incisor is shown by no view, and saying otherwise would send the caller
#' after a chart that cannot exist.
#'
#' @param unshown A named list of character vectors, tooth -> rule ids.
#' @param elsewhere A named list of character vectors, tooth -> rule ids the
#'   other view draws.
#' @param view The view that was drawn.
#' @return `invisible(NULL)`, called for the message.
#' @noRd
report_unshown <- function(unshown, elsewhere, view) {
  if (!length(unshown)) {
    return(invisible(NULL))
  }
  other <- if (identical(view, "front")) "occlusal" else "front"
  has_drawing <- as.character(
    tooth_placements(if (identical(other, "occlusal")) "permanent_occlusal" else "permanent")$tooth
  )
  teeth <- names(unshown)
  findings <- sort(unique(unlist(unshown, use.names = FALSE)))
  message(sprintf(
    "%d finding%s on %s %s not drawn in the %s view: %s.",
    length(findings), if (length(findings) == 1L) "" else "s",
    if (length(teeth) == 1L) "tooth" else "teeth",
    paste(teeth, collapse = ", "), view,
    paste(findings, collapse = ", ")
  ))
  helped <- teeth[vapply(teeth, function(tooth) {
    tooth %in% has_drawing &&
      length(intersect(unshown[[tooth]], elsewhere[[tooth]])) > 0L
  }, logical(1L))]
  if (length(helped)) {
    message(sprintf(
      "Pass `view = \"%s\"` to see %s on %s %s.",
      other, if (length(helped) == 1L) "it" else "them",
      if (length(helped) == 1L) "tooth" else "teeth",
      paste(helped, collapse = ", ")
    ))
  }
  invisible(NULL)
}

#' Is this element hidden?
#'
#' The published rule, in one place. An element whose id the render contract
#' made visible is shown, overriding the `display: none` the artwork ships it
#' with; an element whose id is switchable and was NOT made visible is hidden;
#' anything else falls back to the display the artwork published for it.
#'
#' That last clause is what makes a rule derived from ONE template safe on the
#' other thirty-nine. A template carries id'd pieces the probe template does not,
#' and no rule will ever name them -- treating an unnamed id as hidden would drop
#' them, and treating it as shown would reveal every inactive variant at once.
#'
#' @param id The element's id, possibly `NULL`.
#' @param style The element's published style.
#' @param visible The ids [tooth_layers()] resolved.
#' @param switchable The render contract's `clearLayers`.
#' @param hidden Ids the caller is suppressing outright, whatever the contract
#'   and the artwork say -- the bone and gum backdrop under `base = FALSE`.
#' @return `TRUE` when the element must not be drawn.
#' @noRd
element_hidden <- function(id, style, visible, switchable, hidden = character()) {
  id <- json_scalar_chr(id)
  if (!is.na(id)) {
    if (id %in% hidden) {
      return(TRUE)
    }
    if (id %in% visible) {
      return(FALSE)
    }
    if (id %in% switchable) {
      return(TRUE)
    }
  }
  identical(json_scalar_chr(style$display), "none")
}

#' One tooth's drawable shapes, in paint order
#'
#' @param template The template that draws it.
#' @param visible The ids [tooth_layers()] resolved for the record.
#' @param switchable The render contract's `clearLayers`.
#' @param hidden Ids suppressed outright.
#' @return The indices of the shapes to draw.
#' @noRd
visible_shapes <- function(template, visible, switchable, hidden = character()) {
  doc <- tooth_geometry(template)
  chains <- layer_chains(template)
  keep <- vapply(seq_along(doc$shapes), function(i) {
    shape <- doc$shapes[[i]]
    for (layer_index in chains[[i]]) {
      layer <- doc$layers[[layer_index]]
      if (element_hidden(layer$id, layer$style, visible, switchable, hidden)) {
        return(FALSE)
      }
    }
    !element_hidden(shape$id, shape$style, visible, switchable, hidden)
  }, logical(1L))
  which(keep)
}

#' Place a template's coordinates where the tooth belongs
#'
#' Applies the published transform -- `rotate` then `mirror`, both about the
#' template's own viewBox centre, `mirror` being left-right (see
#' [anatomy_transform()]) -- and then the chart's own offset. Coordinates stay
#' in TEMPLATE UNITS and in the artwork's own y-down orientation; the viewport
#' flips y once, at the end, rather than every shape doing it.
#'
#' @param points An n x 2 matrix of published coordinates.
#' @param box The template's `viewBox`.
#' @param rotate 0 or 180.
#' @param mirror Whether to reflect left-right.
#' @param dx,dy The chart offset.
#' @return The transformed matrix.
#' @noRd
place_points <- function(points, box, rotate, mirror, dx, dy) {
  cx <- box$minX + box$width / 2
  cy <- box$minY + box$height / 2
  x <- points[, 1L]
  y <- points[, 2L]
  if (identical(as.integer(rotate), 180L)) {
    x <- 2 * cx - x
    y <- 2 * cy - y
  }
  if (isTRUE(mirror)) {
    x <- 2 * cx - x
  }
  cbind(x = x + dx, y = y + dy)
}

#' Which drawing a tooth gets, given what is charted on it
#'
#' A milk tooth is charted as a `toothSelection` on a permanent position, so the
#' position alone does not say which drawing to use: the deciduous templates are
#' a separate set, keyed by that same permanent position.
#'
#' @param tooth An FDI number.
#' @param record The tooth's record.
#' @param placements The permanent placements for the view.
#' @param primary The deciduous placements for the view.
#' @return One placement row, or `NULL` when the view does not draw this tooth.
#' @noRd
placement_for <- function(tooth, record, placements, primary) {
  milk <- identical(json_scalar_chr(record[["toothSelection"]]), "milktooth")
  table <- if (milk) primary else placements
  row <- table[table$tooth == as.integer(tooth), , drop = FALSE]
  if (nrow(row) == 0L && milk) {
    # A milk tooth charted where no deciduous drawing exists -- a molar
    # position, which has no predecessor. The permanent drawing is used and the
    # caller is told, rather than the tooth quietly vanishing from the chart.
    row <- placements[placements$tooth == as.integer(tooth), , drop = FALSE]
    if (nrow(row)) {
      row$substituted <- TRUE
      return(row)
    }
  }
  if (nrow(row) == 0L) {
    return(NULL)
  }
  row$substituted <- FALSE
  row
}

#' Lay a chart out and resolve every shape it draws
#'
#' @param chart An `odontogram_chart`.
#' @param view `"front"` or `"occlusal"`.
#' @param side `"status"` or `"plan"`.
#' @param tokens Normalised token overrides.
#' @param gap Space between adjacent teeth, as a fraction of the mean width.
#' @param arch_gap Space between the arches, as a fraction of a row's height.
#' @param base Whether to draw the bone and gum backdrop.
#' @return A list with `shapes`, `teeth` (one row per drawn tooth) and the
#'   `width`/`height` of the coordinate space, in template units. `drawn` is
#'   one entry per tooth: its clip rectangle and its shapes in paint order.
#' @noRd
chart_layout <- function(chart, view, side, tokens, gap, arch_gap, base) {
  teeth <- if (identical(side, "plan")) chart$plan else chart$teeth
  if (is.null(teeth)) {
    teeth <- list()
  }
  status_teeth <- chart$teeth
  placements <- tooth_placements(if (identical(view, "occlusal")) "permanent_occlusal" else "permanent")
  primary <- tooth_placements(if (identical(view, "occlusal")) "primary_occlusal" else "primary")
  switchable <- unlist(render_spec()[["clearLayers"]], use.names = FALSE)
  columns <- arch_columns(view)

  # Pass one: which drawing each tooth gets, and how far its CEJ sits from the
  # top and bottom of its own drawing. The arches are aligned on that line --
  # the cement-enamel junction is the one landmark every drawing publishes and
  # the one a clinician reads a chart against.
  rows <- list()
  for (arch in names(columns)) {
    for (tooth in columns[[arch]]) {
      record <- teeth[[tooth]]
      if (is.null(record)) record <- list()
      place <- placement_for(tooth, record, placements, primary)
      if (is.null(place)) {
        next
      }
      doc <- tooth_geometry(place$template)
      box <- doc$viewBox
      cej <- suppressWarnings(as.numeric(json_scalar_chr(doc$registration[["data-cej-y"]])))
      if (is.na(cej)) {
        # Every published template carries one; a drawing that did not would be
        # centred on its box instead of silently drifting.
        cej <- box$minY + box$height / 2
      }
      cy <- box$minY + box$height / 2
      cej_placed <- if (identical(place$rotate, 180L)) 2 * cy - cej else cej
      rows[[length(rows) + 1L]] <- data.frame(
        tooth = tooth, arch = arch, template = place$template,
        rotate = place$rotate, mirror = place$mirror,
        substituted = place$substituted,
        width = box$width,
        # Measured in the artwork's own y-DOWN space: `above` is what ends up
        # higher on the page, which is the ROOT of an upper tooth and the crown
        # of a lower one, the lower arch being turned through 180 degrees.
        above = cej_placed - box$minY,
        below = (box$minY + box$height) - cej_placed,
        row.names = NULL, stringsAsFactors = FALSE
      )
    }
  }
  if (length(rows) == 0L) {
    stop("no tooth in this chart has a drawing in the requested view.", call. = FALSE)
  }
  info <- do.call(rbind, rows)

  pad <- gap * mean(info$width)
  heights <- vapply(c("upper", "lower"), function(arch) {
    these <- info[info$arch == arch, , drop = FALSE]
    if (nrow(these) == 0L) 0 else max(these$above) + max(these$below)
  }, numeric(1L))
  between <- arch_gap * max(heights)
  # The maxilla is at the TOP of the chart with its roots pointing up into the
  # bone, the mandible at the bottom with its roots pointing down, and the two
  # occlusal surfaces face each other across the gap. That falls out of drawing
  # the published coordinates as they stand, because an SVG counts y downwards
  # and the artwork draws every tooth crown-last: read downwards, an upper
  # tooth's root is above its crown, which is where a maxillary root goes.
  baselines <- c(
    upper = max(c(info$above[info$arch == "upper"], 0)),
    lower = heights[["upper"]] + between + max(c(info$above[info$arch == "lower"], 0))
  )

  # Pass two: the offsets. Each arch is centred on the wider one, so the two
  # line up at the midline even when one has fewer teeth drawn.
  info$x <- NA_real_
  info$y <- NA_real_
  info$baseline <- baselines[info$arch]
  spans <- vapply(c("upper", "lower"), function(arch) {
    these <- info[info$arch == arch, , drop = FALSE]
    if (nrow(these) == 0L) 0 else sum(these$width) + pad * (nrow(these) - 1L)
  }, numeric(1L))
  total_width <- max(spans)
  for (arch in c("upper", "lower")) {
    which_rows <- which(info$arch == arch)
    if (length(which_rows) == 0L) {
      next
    }
    at <- (total_width - spans[[arch]]) / 2
    for (i in which_rows) {
      box <- tooth_geometry(info$template[[i]])$viewBox
      info$x[[i]] <- at - box$minX
      cej <- cej_of(info$template[[i]], box)
      if (identical(info$rotate[[i]], 180L)) {
        cej <- 2 * (box$minY + box$height / 2) - cej
      }
      info$y[[i]] <- baselines[[arch]] - cej
      at <- at + box$width + pad
    }
  }

  drawn <- list()
  unshown <- list()
  elsewhere <- list()
  for (i in seq_len(nrow(info))) {
    tooth <- info$tooth[[i]]
    record <- teeth[[tooth]]
    if (is.null(record)) record <- list()
    visible <- tooth_layers(record, view = view)
    # A finding the render contract resolves to an id this template has no
    # element for cannot be drawn in this view. `caries-lingual` and the four
    # lingual filling materials exist ONLY on the occlusal drawings, because on
    # a buccal aspect the lingual surface is behind the tooth. Dropping them
    # quietly would be a chart that disagrees with its own data, so they are
    # counted here and reported once by the caller.
    absent <- unshown_findings(record, view)
    if (length(absent)) {
      unshown[[tooth]] <- absent
      elsewhere[[tooth]] <- drawn_elsewhere(record, view)
    }
    proposed <- character()
    if (identical(side, "plan")) {
      # The engine renders a finding the plan ADDS but the status chart does not
      # have with a distinct dashed outline. Which colour it uses is the host's
      # choice and is not published, so only the dash is reproduced here.
      status <- status_teeth[[tooth]]
      proposed <- setdiff(visible$id, tooth_layers(if (is.null(status)) list() else status, view = view)$id)
    }
    box <- tooth_geometry(info$template[[i]])$viewBox
    drawn[[length(drawn) + 1L]] <- list(
      tooth = tooth,
      # The artwork's own clip. An SVG root clips to its viewBox, so the bone
      # and gum backdrop -- which every template draws wider and taller than its
      # own box -- stops at the tooth's column in the engine too. Without it a
      # tooth's backdrop paints over its neighbours in whatever order they
      # happen to be drawn.
      clip = c(
        x = info$x[[i]] + box$minX, y = info$y[[i]] + box$minY,
        width = box$width, height = box$height
      ),
      shapes = tooth_shape_grobs(
        tooth = tooth, info = info[i, , drop = FALSE], record = record,
        visible = visible, switchable = switchable, tokens = tokens,
        proposed = proposed,
        # The backdrop is NOT a switchable layer -- the artwork ships it
        # visible and no rule ever names it -- so dropping it from the
        # resolved ids would change nothing. It has to be suppressed by name.
        hidden = if (isTRUE(base)) character() else BACKDROP_LAYERS
      )
    )
  }

  list(
    drawn = drawn,
    teeth = info,
    unshown = unshown,
    elsewhere = elsewhere,
    width = total_width,
    height = heights[["upper"]] + between + heights[["lower"]]
  )
}

#' A template's CEJ height, or its box centre when it publishes none
#'
#' @param template A template name.
#' @param box Its viewBox.
#' @return A y coordinate in template units.
#' @noRd
cej_of <- function(template, box) {
  cej <- suppressWarnings(as.numeric(json_scalar_chr(
    tooth_geometry(template)$registration[["data-cej-y"]]
  )))
  if (is.na(cej)) box$minY + box$height / 2 else cej
}

#' One tooth's shapes, resolved and placed
#'
#' @param tooth The FDI number.
#' @param info That tooth's layout row.
#' @param record Its chart record.
#' @param visible The resolved layer table.
#' @param switchable The render contract's `clearLayers`.
#' @param tokens Token overrides.
#' @param proposed Ids the plan adds that the status chart does not have.
#' @param hidden Ids suppressed outright.
#' @return A list of drawable shapes.
#' @noRd
tooth_shape_grobs <- function(tooth, info, record, visible, switchable, tokens,
                              proposed, hidden = character()) {
  doc <- tooth_geometry(info$template)
  box <- doc$viewBox
  styles <- stats::setNames(visible$opacity, visible$id)
  classes <- stats::setNames(visible$class, visible$id)
  tint <- discoloration_tint(json_scalar_chr(record[["discoloration"]]))

  chains <- layer_chains(info$template)
  out <- list()
  for (i in visible_shapes(info$template, visible$id, switchable, hidden)) {
    shape <- doc$shapes[[i]]
    id <- json_scalar_chr(shape$id)
    # The enclosing layers, innermost first. Most of the artwork's drawable
    # elements carry no id of their own -- a finding is usually a `<g>` holding
    # several unnamed paths -- so without this the grob would be a heap of
    # anonymous polygons and "find the caries" would be unanswerable.
    enclosing <- vapply(chains[[i]], function(k) json_scalar_chr(doc$layers[[k]]$id),
                        character(1L))
    enclosing <- enclosing[!is.na(enclosing)]
    fill <- resolve_paint(shape$style$fill, tokens, doc$paints)
    # Discoloration is the one finding with no element of its own: the engine
    # repaints the active crown rather than switching a layer on.
    if (!is.na(tint) && !is.na(id) && id %in% c("tooth-base", "milktooth-base")) {
      fill <- tint
    }
    colour <- resolve_paint(shape$style$stroke, tokens, doc$paints)
    alpha <- suppressWarnings(as.numeric(json_scalar_chr(shape$style$opacity)))
    if (!is.na(id) && id %in% names(styles) && !is.na(styles[[id]])) {
      # An inline opacity the render contract wrote wins over the artwork's:
      # that is the severity ramp, and the artwork's own value is the unscored
      # default it replaces.
      alpha <- suppressWarnings(as.numeric(styles[[id]]))
    }
    rings <- lapply(shape$rings, function(ring) {
      place_points(ring$points, box, info$rotate, info$mirror, info$x, info$y)
    })
    closed <- vapply(shape$rings, function(ring) isTRUE(ring$closed), logical(1L))
    out[[length(out) + 1L]] <- list(
      tooth = tooth,
      id = if (is.na(id)) NA_character_ else id,
      element = json_scalar_chr(shape$element),
      layers = enclosing,
      class = if (!is.na(id) && id %in% names(classes)) classes[[id]] else NA_character_,
      rings = rings,
      closed = closed,
      fill = fill,
      colour = colour,
      alpha = if (is.na(alpha)) 1 else alpha,
      width = stroke_width_of(shape$style[["stroke-width"]], tokens),
      proposed = !is.na(id) && id %in% proposed
    )
  }
  out
}

#' One shape as a `grid` grob
#'
#' A shape's rings are ONE path under the nonzero rule, so a shape with several
#' rings has holes rather than several outlines and must be drawn as a path, not
#' as separate polygons. A ring published `closed = FALSE` is a stroke and not an
#' outline: closing it would add an edge the drawing does not have, so those are
#' drawn as polylines instead.
#'
#' @param shape One resolved shape, as `tooth_shape_grobs()` returns them.
#' @param index Its position in the chart, for the grob name.
#' @return A grob.
#' @noRd
shape_grob <- function(shape, index) {
  label <- if (!is.na(shape$id)) {
    shape$id
  } else if (length(shape$layers)) {
    shape$layers[[1L]]
  } else {
    shape$element
  }
  name <- sprintf("tooth%s.%s.%d", shape$tooth, label, index)
  settings <- grid::gpar(
    fill = if (is.na(shape$fill)) NA else shape$fill,
    col = if (is.na(shape$colour)) NA else shape$colour,
    alpha = shape$alpha,
    lty = if (isTRUE(shape$proposed)) "dashed" else "solid"
  )
  if (all(shape$closed)) {
    points <- do.call(rbind, shape$rings)
    ids <- rep(seq_along(shape$rings), vapply(shape$rings, nrow, integer(1L)))
    return(grid::pathGrob(
      x = points[, "x"], y = points[, "y"], id = ids,
      rule = "winding", default.units = "native",
      gp = settings, name = name
    ))
  }
  points <- do.call(rbind, shape$rings)
  ids <- rep(seq_along(shape$rings), vapply(shape$rings, nrow, integer(1L)))
  grid::polylineGrob(
    x = points[, "x"], y = points[, "y"], id = ids,
    default.units = "native", gp = settings, name = name
  )
}

#' @export
makeContent.odontogram_chart_grob <- function(x) {
  # Stroke widths are published in TEMPLATE UNITS, and `grid`'s `lwd` is in
  # 1/96 inch. The conversion needs the viewport, so it happens here, at draw
  # time, rather than being frozen into the grob at a size nobody knew yet. A
  # chart drawn small and a chart drawn large then have outlines in the same
  # proportion to the teeth, which is the point of publishing the widths at all.
  per_unit <- grid::convertWidth(grid::unit(1, "native"), "bigpts", valueOnly = TRUE)
  scale <- max(per_unit * 96 / 72, 0.05)
  teeth <- lapply(x$drawn, function(entry) {
    shapes <- lapply(seq_along(entry$shapes), function(i) {
      grob <- shape_grob(entry$shapes[[i]], i)
      grob$gp$lwd <- max(entry$shapes[[i]]$width * scale, 0.1)
      grob
    })
    grid::gTree(
      children = do.call(grid::gList, shapes),
      vp = grid::viewport(
        x = grid::unit(entry$clip[["x"]] + entry$clip[["width"]] / 2, "native"),
        y = grid::unit(entry$clip[["y"]] + entry$clip[["height"]] / 2, "native"),
        width = grid::unit(entry$clip[["width"]], "native"),
        height = grid::unit(entry$clip[["height"]], "native"),
        xscale = entry$clip[["x"]] + c(0, entry$clip[["width"]]),
        yscale = entry$clip[["y"]] + c(entry$clip[["height"]], 0),
        clip = "on"
      ),
      name = paste0("tooth", entry$tooth)
    )
  })
  children <- teeth
  if (is.data.frame(x$labels) && nrow(x$labels)) {
    # Captions under each column, which only a cohort heatmap asks for: a
    # clinical chart is read by position and labelling all 32 would be noise.
    children <- c(children, list(grid::textGrob(
      label = x$labels$label,
      x = grid::unit(x$labels$x, "native"), y = grid::unit(x$labels$y, "native"),
      gp = grid::gpar(cex = 0.55, col = "#45505a"), name = "labels"
    )))
  }
  grid::setChildren(x, do.call(grid::gList, children))
}

#' A charted odontogram as a `grid` grob
#'
#' The drawing [plot_chart()] draws, as a grob rather than on a device: use it
#' to place a chart inside a layout of your own, or to compose several.
#'
#' @inheritParams plot_chart
#' @return A `gTree` of class `odontogram_chart_grob`, carrying its own viewport.
#'   Its children are one `gTree` per drawn tooth, named `tooth<FDI>`, each
#'   holding one grob per drawn shape, named `tooth<FDI>.<element id>.<n>` -- so
#'   a particular finding can be found, recoloured or removed after the fact.
#'   The children are built when the grob is drawn, because the published stroke
#'   widths are in template units and converting them needs the device. The grob
#'   also carries `unshown`: the findings this view has no drawing for, by
#'   tooth, which are reported as a message as well.
#'
#' @examples
#' chart <- odontogram_chart(list(
#'   version = "2.22", globals = list(),
#'   teeth = list(`16` = list(caries = list("caries-occlusal")))
#' ))
#' chart_grob <- odontogram_grob(chart)
#' class(chart_grob)
#' length(chart_grob$drawn)
#'
#' @seealso [plot_chart()] to draw one directly.
#' @export
odontogram_grob <- function(chart,
                            view = c("front", "occlusal"),
                            side = c("status", "plan"),
                            tokens = NULL,
                            gap = 0.08,
                            arch_gap = 0.12,
                            base = TRUE) {
  stop_if_not_chart(chart)
  view <- match.arg(view)
  side <- match.arg(side)
  if (identical(side, "plan") && is.null(chart$plan)) {
    stop(
      "this chart carries no plan. A document without a `plan` key is a status ",
      "chart only -- see `chart$plan`.",
      call. = FALSE
    )
  }
  for (argument in c("gap", "arch_gap")) {
    value <- get(argument)
    if (!is.numeric(value) || length(value) != 1L || is.na(value) || value < 0) {
      stop(sprintf("`%s` must be a single non-negative number.", argument), call. = FALSE)
    }
  }

  layout <- chart_layout(chart, view, side, normalise_tokens(tokens), gap, arch_gap, base)
  report_unshown(layout$unshown, layout$elsewhere, view)
  grid::gTree(
    drawn = layout$drawn,
    teeth = layout$teeth,
    unshown = layout$unshown,
    view = view,
    side = side,
    vp = grid::vpStack(
      # `respect` is what keeps the teeth from stretching: it fixes the ratio of
      # the null-unit row to the null-unit column, so the chart fills whichever
      # of the device's dimensions runs out first and keeps its shape in the
      # other. A plain npc viewport would draw a wide chart on a tall device as
      # a row of smeared teeth.
      grid::viewport(layout = grid::grid.layout(
        1L, 1L,
        widths = grid::unit(layout$width, "null"),
        heights = grid::unit(layout$height, "null"),
        respect = TRUE
      )),
      grid::viewport(
        layout.pos.row = 1L, layout.pos.col = 1L,
        # y is reversed, once and here. The published coordinates are the
        # artwork's, which count y DOWNWARDS like every SVG, and `grid` counts
        # it upwards; flipping the viewport rather than every polygon keeps the
        # published numbers recognisable in the grob, so a coordinate in a child
        # grob is the coordinate the specification publishes, offset by the
        # tooth's place in the arch and nothing else.
        xscale = c(0, layout$width),
        yscale = c(layout$height, 0),
        name = "odontogram"
      )
    ),
    cl = "odontogram_chart_grob",
    name = "odontogram"
  )
}

#' Draw a clinical odontogram
#'
#' Draws a charted mouth as a dental chart: the real reference anatomy, every
#' finding the chart carries, both arches, from the patient's right to the
#' patient's left.
#'
#' Nothing about the drawing is this package's invention. The outlines are the
#' engine's own measured templates ([tooth_geometry()]), which drawing goes where
#' and how it is turned comes from [tooth_placements()], which parts of a drawing
#' each finding shows comes from [tooth_layers()], and the colours are the
#' artwork's own ([odontogram_tokens()]). The R chart and the chart the engine
#' draws on screen are therefore the same chart, not two drawings of the same
#' idea.
#'
#' @section What it draws, and what it does not:
#' An **uncharted tooth is drawn**, as a sound tooth. A chart records findings,
#' and a tooth nobody wrote anything about is a tooth nobody found anything on --
#' leaving it out would turn an unexamined mouth into a toothless one.
#'
#' A **finding with no drawing** is not drawn, and there are several: mobility
#' grade, pulp subtype in Latin, CEJ visibility, root concavity, gingival
#' phenotype and Miller class are charted and tabulated but have no artwork,
#' here or in the engine. [tooth_layers()] is where to see what a record resolved
#' to; [odontogram_table()] is where to read what it says.
#'
#' A **lingual lesion does not appear on the lateral view**, because on a buccal
#' aspect the lingual surface is behind the tooth and there is nothing to paint.
#' Pass `view = "occlusal"` to see it. This is the one case where the view
#' changes which findings are visible rather than only how they look.
#'
#' It is not dropped quietly. The render contract publishes a rule for such a
#' finding with an EMPTY effect -- the view saying, in so many words, that it
#' has no drawing for it -- and every one of those is reported by name when the
#' chart is drawn, with the other view offered where that view would actually
#' show it. The grob carries the same list as `unshown`, so a caller can act on
#' it rather than read it. A chart that drew the lesion nowhere and said nothing
#' would disagree with its own data.
#'
#' @section Arch order:
#' Columns run from the patient's right to the patient's left in both arches, so
#' the upper right third molar sits above the lower right third molar. That is
#' NOT the order [fdi_teeth()] gives -- a chart document stores the lower arch
#' from the patient's LEFT, which drawn as stored puts the two arches back to
#' front against each other.
#'
#' @param chart An `odontogram_chart`, from [read_odontogram()] or
#'   [odontogram_chart()].
#' @param view Which aspect to draw: `"front"` (the buccal/labial aspect, the
#'   default) or `"occlusal"`. The occlusal view draws only the posterior
#'   positions, which are the ones with an occlusal drawing.
#' @param side Which of the chart's two states to draw: `"status"` (what was
#'   found, the default), `"plan"` (what is intended), or `"both"` for the two
#'   one above the other, labelled, for comparison. A finding the plan adds and
#'   the status chart does not have is drawn with a dashed outline, as the
#'   engine draws it; the engine's tint for it is the host's choice and is not
#'   published, so only the dash is reproduced.
#' @param tokens Colour overrides, as a named vector -- see
#'   [odontogram_tokens()] for the names and their defaults.
#' @param gap Space between adjacent teeth, as a fraction of the mean tooth
#'   width.
#' @param arch_gap Space between the two arches, as a fraction of the taller
#'   arch's height.
#' @param base Whether to draw the bone and gum backdrop the artwork carries.
#'   `FALSE` leaves the teeth on the page alone, which is usually what a figure
#'   wants.
#' @param newpage Whether to start a new page before drawing.
#'
#' @return The drawn grob, invisibly; for `side = "both"`, a named list of the
#'   two grobs (`status`, `plan`).
#'
#' @examples
#' chart <- odontogram_chart(list(
#'   version = "2.22", globals = list(),
#'   teeth = list(
#'     `16` = list(
#'       caries = list("caries-occlusal"), cariesSeverity = list(occlusal = 5L)
#'     ),
#'     `21` = list(restorationType = "crown", restorationMaterial = "zircon"),
#'     `36` = list(toothSelection = "implant"),
#'     `46` = list(toothSelection = "none", extractionWound = TRUE)
#'   )
#' ))
#' \donttest{
#' plot_chart(chart)
#'
#' # Re-coloured, with the engine's own token names.
#' plot_chart(chart, tokens = c("tooth-body" = "#f5f0e6"))
#' }
#'
#' @seealso [odontogram_grob()] to place one in a layout of your own,
#'   [plot_perio()] for the periodontal chart, [tooth_layers()] for what a tooth
#'   resolved to.
#' @export
plot_chart <- function(chart,
                       view = c("front", "occlusal"),
                       side = c("status", "plan", "both"),
                       tokens = NULL,
                       gap = 0.08,
                       arch_gap = 0.12,
                       base = TRUE,
                       newpage = TRUE) {
  side <- match.arg(side)
  if (!identical(side, "both")) {
    grob <- odontogram_grob(
      chart, view = view, side = side, tokens = tokens,
      gap = gap, arch_gap = arch_gap, base = base
    )
    if (isTRUE(newpage)) {
      grid::grid.newpage()
    }
    grid::grid.draw(grob)
    return(invisible(grob))
  }

  pair <- lapply(c("status", "plan"), function(which) {
    odontogram_grob(
      chart, view = view, side = which, tokens = tokens,
      gap = gap, arch_gap = arch_gap, base = base
    )
  })
  names(pair) <- c("status", "plan")
  if (isTRUE(newpage)) {
    grid::grid.newpage()
  }
  # STACKED, not literally side by side: a chart is four times wider than it is
  # tall, so a horizontal pair is a strip no device shows legibly. One above the
  # other keeps both at the size a single chart would have had.
  grid::pushViewport(grid::viewport(layout = grid::grid.layout(
    4L, 1L, heights = grid::unit(c(0.07, 1, 0.07, 1), "null")
  )))
  for (i in seq_along(pair)) {
    which <- names(pair)[[i]]
    grid::pushViewport(grid::viewport(layout.pos.row = 2L * i - 1L, layout.pos.col = 1L))
    grid::grid.draw(grid::textGrob(
      label = if (identical(which, "status")) "Status" else "Plan",
      x = grid::unit(0.02, "npc"), just = c("left", "centre"),
      gp = grid::gpar(fontface = "bold", cex = 0.8),
      name = paste0(which, ".label")
    ))
    grid::popViewport()
    grid::pushViewport(grid::viewport(layout.pos.row = 2L * i, layout.pos.col = 1L))
    grid::grid.draw(pair[[which]])
    grid::popViewport()
  }
  grid::popViewport()
  invisible(pair)
}
