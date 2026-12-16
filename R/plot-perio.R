# The periodontal chart.
#
# A perio chart is a MEASUREMENT drawing: the teeth are a backdrop and the
# pocket and margin curves against a millimetre grid are the content. That
# division decides nearly everything here -- the silhouette is stripped to one
# outline per tooth, and every number on the page comes from the chart document
# through the same reduction the indices use, never from the drawing.

#' The sites of each aspect, from the specification
#'
#' @return A list with `buccal` and `lingual`, each three site codes in
#'   mesial-to-distal order.
#' @noRd
perio_aspect_sites <- function() {
  sites <- unlist(perio_spec()[["reduction"]][["sites"]], use.names = FALSE)
  # The published order is the buccal row then the lingual row, each
  # mesial-mid-distal. Taken positionally rather than by name, so a site code
  # the engine renames arrives here by re-vendoring.
  list(buccal = sites[1:3], lingual = sites[4:6])
}

#' Does this tooth's mesial surface face left on the chart?
#'
#' The arch is drawn from the patient's right, so the midline is in the middle
#' and mesial points at it: left for the patient's left quadrants, right for the
#' right ones.
#'
#' @param tooth An FDI number.
#' @return `TRUE` when mesial is the left-hand site of the tooth's column.
#' @noRd
mesial_on_left <- function(tooth) {
  substring(as.character(tooth), 1L, 1L) %in% c("2", "3")
}

#' Only the tooth's own outline
#'
#' The engine's perio chart strips its drawings to one silhouette per tooth, and
#' so does this: a perio chart's teeth are a backdrop for the curves, and the
#' gum, the bone and the pulp would all sit exactly where the measurement is.
#' @noRd
PERIO_SILHOUETTE <- c("tooth-base", "milktooth-base", "implant-base")

#' One row of teeth, placed
#'
#' @param teeth FDI numbers, in column order.
#' @param records The chart's tooth records.
#' @param tokens Token overrides.
#' @param gap Space between columns, as a fraction of the mean width.
#' @return A list with `teeth` (the layout table) and `drawn` (per tooth, its
#'   clip rectangle and silhouette shapes), laid out with the CEJ at y = 0.
#' @noRd
perio_row <- function(teeth, records, tokens, gap) {
  placements <- tooth_placements("permanent")
  primary <- tooth_placements("primary")
  switchable <- unlist(render_spec()[["clearLayers"]], use.names = FALSE)

  rows <- list()
  for (tooth in teeth) {
    record <- records[[tooth]]
    if (is.null(record)) record <- list()
    place <- placement_for(tooth, record, placements, primary)
    if (is.null(place)) next
    box <- tooth_geometry(place$template)$viewBox
    cej <- cej_of(place$template, box)
    if (identical(place$rotate, 180L)) {
      cej <- 2 * (box$minY + box$height / 2) - cej
    }
    rows[[length(rows) + 1L]] <- data.frame(
      tooth = tooth, template = place$template,
      rotate = place$rotate, mirror = place$mirror,
      width = box$width,
      # Extents either side of the CEJ in the artwork's own y-DOWN space:
      # `plus` toward larger y, `minus` toward smaller. Which of the two is
      # apical depends on the arch, because the lower arch is turned over, so
      # the caller resolves it rather than this table pretending to know.
      plus = (box$minY + box$height) - cej,
      minus = cej - box$minY,
      cej = cej,
      row.names = NULL, stringsAsFactors = FALSE
    )
  }
  if (length(rows) == 0L) {
    stop("none of the requested teeth has a drawing.", call. = FALSE)
  }
  info <- do.call(rbind, rows)

  pad <- gap * mean(info$width)
  at <- 0
  info$x <- NA_real_
  for (i in seq_len(nrow(info))) {
    box <- tooth_geometry(info$template[[i]])$viewBox
    info$x[[i]] <- at - box$minX
    info$left <- NULL
    at <- at + box$width + pad
  }
  info$left <- info$x + vapply(info$template, function(t) {
    tooth_geometry(t)$viewBox$minX
  }, numeric(1L))
  info$y <- -info$cej

  drawn <- list()
  for (i in seq_len(nrow(info))) {
    tooth <- info$tooth[[i]]
    record <- records[[tooth]]
    if (is.null(record)) record <- list()
    visible <- tooth_layers(record, view = "front")
    shapes <- tooth_shape_grobs(
      tooth = tooth, info = info[i, , drop = FALSE], record = record,
      visible = visible, switchable = switchable, tokens = tokens,
      proposed = character()
    )
    shapes <- Filter(function(s) {
      any(c(s$id, s$layers) %in% PERIO_SILHOUETTE)
    }, shapes)
    box <- tooth_geometry(info$template[[i]])$viewBox
    drawn[[length(drawn) + 1L]] <- list(
      tooth = tooth,
      clip = c(
        x = info$x[[i]] + box$minX, y = info$y[[i]] + box$minY,
        width = box$width, height = box$height
      ),
      shapes = shapes
    )
  }
  list(teeth = info, drawn = drawn, width = at - pad)
}

#' The measurements of one aspect, as plottable columns
#'
#' @param sites The site table, as `perio_sites_table()` returns it.
#' @param row The row layout.
#' @param aspect `"buccal"` or `"lingual"`.
#' @return A data frame with one row per site in drawing order: `tooth`, `site`,
#'   `x`, `gm`, `cal`, `bop`. `gm`/`cal` are `NA` where nothing is charted, and
#'   the `NA` is the point of the table -- a gap in the curve is a site nobody
#'   probed, not a site that measured zero.
#' @noRd
perio_columns <- function(sites, row, aspect) {
  codes <- perio_aspect_sites()[[aspect]]
  fractions <- c(1, 3, 5) / 6
  out <- list()
  for (i in seq_len(nrow(row$teeth))) {
    tooth <- row$teeth$tooth[[i]]
    left <- row$teeth$left[[i]]
    width <- row$teeth$width[[i]]
    order_mesial_first <- mesial_on_left(tooth)
    at <- if (order_mesial_first) fractions else rev(fractions)
    for (k in seq_along(codes)) {
      site <- codes[[k]]
      hit <- sites[sites$tooth == tooth & sites$site == site, , drop = FALSE]
      out[[length(out) + 1L]] <- data.frame(
        tooth = tooth, site = site,
        x = left + at[[k]] * width,
        gm = if (nrow(hit)) hit$gm[[1L]] else NA_real_,
        cal = if (nrow(hit)) hit$cal[[1L]] else NA_real_,
        bop = if (nrow(hit)) hit$bop[[1L]] else NA,
        row.names = NULL, stringsAsFactors = FALSE
      )
    }
  }
  out <- do.call(rbind, out)
  # Left to right, which is NOT the order the sites come in: in the patient's
  # right quadrants mesial faces the midline and so sits on the RIGHT of its
  # column, and a curve drawn in site order would double back inside every
  # tooth.
  out[order(out$x), , drop = FALSE]
}

#' Split a curve into its uninterrupted runs
#'
#' @param values The y values, with `NA` where nothing is charted.
#' @return A list of index vectors, one per run of two or more charted sites.
#' @noRd
curve_runs <- function(values) {
  charted <- !is.na(values)
  if (!any(charted)) {
    return(list())
  }
  breaks <- cumsum(c(1L, diff(as.integer(charted)) != 0L))
  runs <- split(seq_along(values), breaks)
  Filter(function(idx) charted[[idx[[1L]]]] && length(idx) >= 2L, runs)
}

#' The grobs of one aspect band
#'
#' @param row The row layout.
#' @param columns The measurement columns.
#' @param dir The apical direction in chart y: `-1` for the maxilla, whose
#'   roots are higher on the page, `+1` for the mandible.
#' @param mm Template units per millimetre.
#' @param mm_max How many millimetres the grid shows.
#' @param base The y the CEJ line sits at, in the chart's own space.
#' @param colours The chart's colours.
#' @param label The band's caption.
#' @param caption_y Where the caption goes, at the band's leading edge.
#' @param coronal How far the teeth reach on the crown side.
#' @param prefix The band's name, which every grob in it is named after -- taken
#'   from the band rather than derived from its caption, so renaming a caption
#'   never renames the grobs a consumer is reaching for.
#' @return A list of grobs, drawn back to front.
#' @noRd
perio_band_grobs <- function(row, columns, dir, mm, mm_max, base, colours, label,
                             caption_y, coronal, prefix) {
  out <- list()
  span <- c(-0.02, 1.02) * row$width

  # The grid first, behind everything: the measurement is read against it.
  for (n in seq_len(mm_max)) {
    y <- base + dir * n * mm
    out[[length(out) + 1L]] <- grid::linesGrob(
      x = grid::unit(span, "native"), y = grid::unit(c(y, y), "native"),
      gp = grid::gpar(col = colours[["grid"]], lwd = if (n %% 5L == 0L) 1 else 0.5),
      name = sprintf("%s.grid.%d", prefix, n)
    )
    if (n == 1L || n %% 2L == 0L) {
      # Every second line is numbered. The grid is scaled to the teeth, so the
      # lines can sit a few device pixels apart on a small figure and a number
      # on each would be a grey smear rather than a scale.
      out[[length(out) + 1L]] <- grid::textGrob(
        label = as.character(n),
        x = grid::unit(span[[1L]] - 0.004 * row$width, "native"),
        y = grid::unit(y, "native"),
        just = c("right", "centre"),
        gp = grid::gpar(col = colours[["label"]], cex = 0.45),
        name = sprintf("%s.grid.label.%d", prefix, n)
      )
    }
  }

  for (entry in row$drawn) {
    for (k in seq_along(entry$shapes)) {
      shape <- entry$shapes[[k]]
      shape$tooth <- paste0(prefix, ".", shape$tooth)
      points <- do.call(rbind, shape$rings)
      ids <- rep(seq_along(shape$rings), vapply(shape$rings, nrow, integer(1L)))
      out[[length(out) + 1L]] <- grid::pathGrob(
        x = points[, "x"], y = base + points[, "y"], id = ids,
        rule = "winding", default.units = "native",
        gp = grid::gpar(
          fill = if (is.na(shape$fill)) NA else shape$fill,
          col = if (is.na(shape$colour)) NA else shape$colour,
          lwd = 0.6
        ),
        name = sprintf("%s.tooth%s.%d", prefix, entry$tooth, k)
      )
    }
  }

  # The CEJ. Everything above it on this band is attachment that has been lost.
  out[[length(out) + 1L]] <- grid::linesGrob(
    x = grid::unit(span, "native"), y = grid::unit(c(base, base), "native"),
    gp = grid::gpar(col = colours[["cej"]], lwd = 1.2),
    name = paste0(prefix, ".cej")
  )

  margin_y <- base + dir * columns$gm * mm
  pocket_y <- base + dir * columns$cal * mm
  for (run in curve_runs(columns$cal)) {
    out[[length(out) + 1L]] <- grid::polygonGrob(
      x = grid::unit(c(columns$x[run], rev(columns$x[run])), "native"),
      y = grid::unit(c(margin_y[run], rev(pocket_y[run])), "native"),
      gp = grid::gpar(fill = colours[["fill"]], col = NA),
      name = sprintf("%s.band.%s", prefix, run[[1L]])
    )
  }
  for (what in c("margin", "pocket")) {
    values <- if (identical(what, "margin")) margin_y else pocket_y
    for (run in curve_runs(columns$cal)) {
      out[[length(out) + 1L]] <- grid::linesGrob(
        x = grid::unit(columns$x[run], "native"),
        y = grid::unit(values[run], "native"),
        gp = grid::gpar(col = colours[[what]], lwd = 1.2),
        name = sprintf("%s.%s.%s", prefix, what, run[[1L]])
      )
    }
  }

  bleeding <- which(!is.na(columns$cal) & isTRUE_vec(columns$bop))
  if (length(bleeding)) {
    out[[length(out) + 1L]] <- grid::pointsGrob(
      x = grid::unit(columns$x[bleeding], "native"),
      y = grid::unit(pocket_y[bleeding], "native"),
      pch = 19L, size = grid::unit(0.4 * mm, "native"),
      gp = grid::gpar(col = colours[["bop"]]),
      name = paste0(prefix, ".bop")
    )
  }

  # The tooth numbers go on the crown side, clear of the grid.
  numbers_y <- base - dir * (coronal + 0.6 * mm)
  out[[length(out) + 1L]] <- grid::textGrob(
    label = row$teeth$tooth,
    x = grid::unit(row$teeth$left + row$teeth$width / 2, "native"),
    y = grid::unit(numbers_y, "native"),
    gp = grid::gpar(cex = 0.55, col = colours[["label"]]),
    name = paste0(prefix, ".numbers")
  )
  out[[length(out) + 1L]] <- grid::textGrob(
    label = label,
    x = grid::unit(span[[1L]], "native"),
    y = grid::unit(caption_y, "native"),
    just = c("left", "top"),
    gp = grid::gpar(cex = 0.6, col = colours[["label"]], fontface = "bold"),
    name = paste0(prefix, ".caption")
  )
  out
}

#' `isTRUE()` over a vector, with `NA` as `FALSE`
#' @noRd
isTRUE_vec <- function(x) !is.na(x) & x

#' The periodontal chart's own colours
#'
#' NOT the artwork's tokens -- a pocket curve, a millimetre grid and a CEJ line
#' are this package's drawing, not the engine's, so their colours are stated
#' here rather than read from a specification that does not publish them.
#'
#' @return A named character vector of colours.
#'
#' @examples
#' perio_colours()
#'
#' @seealso [plot_perio()], whose `colours` argument takes overrides for these,
#'   and [odontogram_tokens()] for the artwork's own themable colours.
#' @export
perio_colours <- function() {
  c(
    grid = "#b9c2c7",
    cej = "#c0392b",
    margin = "#e08a3c",
    pocket = "#2b5d8a",
    fill = "#2b5d8a33",
    bop = "#c0392b",
    label = "#45505a",
    tooth = "#ebebeb"
  )
}

#' Merge a user's colour overrides into the defaults
#' @noRd
normalise_perio_colours <- function(colours) {
  defaults <- perio_colours()
  if (is.null(colours) || length(colours) == 0L) {
    return(defaults)
  }
  if (is.null(names(colours)) || any(!nzchar(names(colours)))) {
    stop("`colours` must be a NAMED vector -- see `perio_colours()`.", call. = FALSE)
  }
  unknown <- setdiff(names(colours), names(defaults))
  if (length(unknown)) {
    stop(
      sprintf(
        "not colours of the periodontal chart: %s.\nSee `names(perio_colours())`.",
        paste(unknown, collapse = ", ")
      ),
      call. = FALSE
    )
  }
  defaults[names(colours)] <- as.character(colours)
  defaults
}

#' A periodontal chart as a `grid` grob
#'
#' The drawing [plot_perio()] draws, as a grob rather than on a device.
#'
#' @inheritParams plot_perio
#' @return A `gTree` of class `odontogram_perio_grob`, carrying its own
#'   viewport. Its children are named after the band they belong to --
#'   `upperbuccal.cej`, `lowerlingual.pocket.3` and so on -- so a particular
#'   element can be found and restyled after the fact. The grob also carries
#'   `bands`, one entry per aspect drawn, each with the measurement columns it
#'   plotted.
#'
#' @examples
#' chart <- odontogram_chart(list(
#'   version = "2.22", globals = list(),
#'   teeth = list(`16` = list(perio = list(
#'     pd = list(MB = 5L, B = 3L, DB = 6L), gm = list(MB = 2L, DB = 1L),
#'     bop = list("MB", "DB")
#'   )))
#' ))
#' grob <- perio_grob(chart)
#' names(grob$bands)
#'
#' @seealso [plot_perio()] to draw one directly.
#' @export
perio_grob <- function(chart,
                       arch = c("both", "upper", "lower"),
                       aspects = c("buccal", "lingual"),
                       third_molars = TRUE,
                       mm_max = 12L,
                       colours = NULL,
                       tokens = NULL,
                       gap = 0.08) {
  stop_if_not_chart(chart)
  arch <- match.arg(arch)
  aspects <- match.arg(aspects, several.ok = TRUE)
  if (!is.numeric(mm_max) || length(mm_max) != 1L || is.na(mm_max) || mm_max < 1) {
    stop("`mm_max` must be a single number of millimetres, at least 1.", call. = FALSE)
  }
  if (!is.numeric(gap) || length(gap) != 1L || is.na(gap) || gap < 0) {
    stop("`gap` must be a single non-negative number.", call. = FALSE)
  }
  mm_max <- as.integer(mm_max)
  colours <- normalise_perio_colours(colours)
  sites <- perio_sites_table(chart, third_molars = third_molars)

  arches <- if (identical(arch, "both")) c("upper", "lower") else arch
  columns_of <- list(
    upper = c(paste0("1", 8:1), paste0("2", 1:8)),
    lower = c(paste0("4", 8:1), paste0("3", 1:8))
  )
  if (!third_molars) {
    columns_of <- lapply(columns_of, function(x) x[substring(x, 2L) != "8"])
  }

  # The bands, outside in: the two aspects that face each other across the
  # occlusal plane are drawn next to each other, which is how a printed chart
  # reads and how a clinician probes.
  plan <- list()
  for (side in arches) {
    for (aspect in if (identical(side, "upper")) aspects else rev(aspects)) {
      plan[[length(plan) + 1L]] <- list(arch = side, aspect = aspect)
    }
  }

  rows <- lapply(arches, function(side) {
    perio_row(columns_of[[side]], chart$teeth, normalise_tokens(tokens), gap)
  })
  names(rows) <- arches
  width <- max(vapply(rows, function(r) r$width, numeric(1L)))

  # One millimetre is a DRAWING scale, not a measurement of the artwork: the
  # reference templates are published without one, so nothing in the
  # specification says how many template units a millimetre is. The grid is
  # scaled to the teeth instead -- `mm_max` millimetres reach the mean root
  # apex of the arch -- which keeps the chart legible whatever the artwork does
  # and never pretends the outlines are to scale.
  scales <- vapply(names(rows), function(side) {
    apical <- if (identical(side, "upper")) rows[[side]]$teeth$minus else rows[[side]]$teeth$plus
    mean(apical) / mm_max
  }, numeric(1L))

  bands <- list()
  grobs <- list()
  top <- 0
  which_entry <- 1L
  for (entry in plan) {
    row <- rows[[entry$arch]]
    mm <- scales[[entry$arch]]
    # The chart counts y downwards, as the artwork does. The maxilla's roots
    # are therefore at SMALLER y than its crowns, so its measurements run up
    # the page and the mandible's run down.
    dir <- if (identical(entry$arch, "upper")) -1 else 1
    columns <- perio_columns(sites, row, entry$aspect)
    deepest <- suppressWarnings(max(columns$cal, na.rm = TRUE))
    if (!is.finite(deepest)) deepest <- 0
    tooth_apical <- if (dir < 0) max(row$teeth$minus) else max(row$teeth$plus)
    tooth_coronal <- if (dir < 0) max(row$teeth$plus) else max(row$teeth$minus)
    apical <- max(tooth_apical, (mm_max + 2) * mm, (deepest + 1) * mm)
    coronal <- tooth_coronal + 2.5 * mm
    base <- top + (if (dir < 0) apical else coronal)
    label <- sprintf(
      "%s %s", tools::toTitleCase(entry$arch),
      if (identical(entry$aspect, "buccal")) "buccal" else "lingual / palatal"
    )
    name <- paste0(entry$arch, entry$aspect)
    bands[[name]] <- list(
      arch = entry$arch, aspect = entry$aspect, base = base, mm = mm,
      dir = dir, columns = columns
    )
    grobs <- c(grobs, perio_band_grobs(
      row, columns, dir, mm, mm_max, base, colours, label,
      caption_y = top, coronal = tooth_coronal, prefix = name
    ))
    top <- top + apical + coronal
    if (!identical(entry$arch, plan[[min(which_entry + 1L, length(plan))]]$arch)) {
      # A clear break between the arches, so one arch's tooth numbers never run
      # into the next one's.
      top <- top + 2 * mm
    }
    which_entry <- which_entry + 1L
  }

  height <- top
  grid::gTree(
    children = do.call(grid::gList, grobs),
    bands = bands,
    arch = arch,
    vp = grid::vpStack(
      grid::viewport(layout = grid::grid.layout(
        1L, 1L,
        widths = grid::unit(width * 1.08, "null"),
        heights = grid::unit(height, "null"),
        respect = TRUE
      )),
      grid::viewport(
        layout.pos.row = 1L, layout.pos.col = 1L,
        xscale = c(-0.04, 1.04) * width,
        # Reversed, exactly as `odontogram_grob()` reverses it and for the same
        # reason: the coordinates are the artwork's, and an SVG counts y down.
        yscale = c(height, 0),
        name = "perio"
      )
    ),
    cl = "odontogram_perio_grob",
    name = "perio"
  )
}

#' Draw a periodontal chart
#'
#' Draws the periodontal record the way a perio chart is read: one band per
#' aspect of each arch, the teeth in silhouette, a red cement-enamel junction
#' line, a numbered millimetre grid running apically from it, and the gingival
#' margin and pocket-base curves over the top with the attachment loss shaded
#' between them.
#'
#' @section What the curves mean:
#' Both are measured from the CEJ, apically, which is why the grid runs that
#' way. The **margin** curve is the gingival margin, `gm` -- positive is
#' recession, so a margin above the CEJ line is exposed root. The **pocket**
#' curve is the base of the pocket, at `CAL = pd + gm`: clinical attachment
#' loss, the measurement that matters, rather than probing depth, which moves
#' when the gum does. The shaded band between the two is the pocket itself. A
#' filled dot on the pocket curve is bleeding on probing.
#'
#' @section Gaps are not zeros:
#' A site nobody probed leaves a GAP in the curve. That is the whole convention
#' of a periodontal record -- absence is "not charted", never "measured zero" --
#' and a curve drawn through the gap would invent a healthy site at every tooth
#' the examiner skipped.
#'
#' @section The millimetre scale:
#' The reference anatomy is published without a scale, so nothing says how many
#' template units a millimetre is. The grid is therefore fitted to the teeth --
#' `mm_max` millimetres reach the mean root apex of the arch -- and the drawing
#' makes no claim that the outlines are life-size. The NUMBERS are the
#' measurement; the teeth are a backdrop.
#'
#' @param chart An `odontogram_chart`, from [read_odontogram()] or
#'   [odontogram_chart()].
#' @param arch Which arch to draw: `"both"` (the default), `"upper"` or
#'   `"lower"`.
#' @param aspects Which aspects of each arch: `"buccal"`, `"lingual"`, or both
#'   (the default). The lingual band reuses the same silhouette -- the artwork
#'   publishes one aspect per tooth -- so what differs between the two bands is
#'   the measurement, which is the part that matters.
#' @param third_molars Whether third molars are drawn.
#' @param mm_max How many millimetres of grid to draw. A curve deeper than this
#'   is still drawn in full; the grid simply stops being numbered.
#' @param colours Overrides for the chart's colours -- see [perio_colours()].
#' @param tokens Overrides for the artwork's colour tokens -- see
#'   [odontogram_tokens()].
#' @param gap Space between adjacent teeth, as a fraction of the mean tooth
#'   width.
#' @param newpage Whether to start a new page before drawing.
#'
#' @return The drawn grob, invisibly.
#'
#' @examples
#' chart <- odontogram_chart(list(
#'   version = "2.22", globals = list(),
#'   teeth = list(
#'     `16` = list(perio = list(
#'       pd = list(MB = 5L, B = 3L, DB = 6L, ML = 4L, L = 3L, DL = 5L),
#'       gm = list(MB = 2L, DB = 1L), bop = list("MB", "DB")
#'     )),
#'     `15` = list(perio = list(pd = list(MB = 4L, B = 2L, DB = 3L)))
#'   )
#' ))
#' \donttest{
#' plot_perio(chart)
#' plot_perio(chart, arch = "upper", aspects = "buccal")
#' }
#'
#' @seealso [plot_chart()] for the clinical odontogram,
#'   [perio_classification()] for the 2017 staging and grading of the same
#'   record, [odontogram_table()] for its numbers.
#' @export
plot_perio <- function(chart,
                       arch = c("both", "upper", "lower"),
                       aspects = c("buccal", "lingual"),
                       third_molars = TRUE,
                       mm_max = 12L,
                       colours = NULL,
                       tokens = NULL,
                       gap = 0.08,
                       newpage = TRUE) {
  grob <- perio_grob(
    chart, arch = arch, aspects = aspects, third_molars = third_molars,
    mm_max = mm_max, colours = colours, tokens = tokens, gap = gap
  )
  if (isTRUE(newpage)) {
    grid::grid.newpage()
  }
  grid::grid.draw(grob)
  invisible(grob)
}
