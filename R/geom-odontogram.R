# The ggplot2 adapter.
#
# `grid` draws the charts; this makes the same drawing available inside a
# ggplot, which is where most R users will want to put it -- beside a facet, on
# a themed panel, with a scale and a legend ggplot2 has built.
#
# It is a GEOM rather than an annotation, because the mapping is real: a row of
# data is a tooth, and a column of data decides its colour. That is exactly
# what a cohort heatmap is, and expressing it in the grammar means every scale,
# every palette and every facet ggplot2 has works on a dental arch for free.
#
# ggplot2 is a SUGGESTED dependency. Nothing here runs unless the user asks for
# it, and the package draws every chart it draws without it.

#' Dental arches in a ggplot
#'
#' Draws one tooth per row of data on the dental arch, coloured by whatever you
#' map to `fill`. Requires the `ggplot2` package.
#'
#' @details
#' The `tooth` aesthetic is an FDI number -- `"16"`, `16`, or a factor of them.
#' Everything else is an ordinary ggplot2 aesthetic, so `fill` takes any scale,
#' `facet_wrap()` works, and the legend is ggplot2's.
#'
#' The panel's coordinates are the arch's own: x runs across the arch and y
#' down it, in the reference artwork's units. They are not meaningful numbers
#' to a reader, so a chart will nearly always want `theme_void()` or at least
#' blank axes. [coord_odontogram()] sets the aspect ratio, which matters -- a
#' stretched arch is a misleading one.
#'
#' @section What it is not:
#' This draws the arch and colours it. It does NOT draw clinical findings:
#' restorations, caries and the rest come from a chart document rather than
#' from a data frame, and [plot_chart()] is the function for those. The two are
#' different jobs -- one patient's findings against a population's pattern.
#'
#' @param mapping,data,stat,position,na.rm,show.legend,inherit.aes As for any
#'   ggplot2 layer. `mapping` must supply `tooth`.
#' @param view `"front"` (the default) or `"occlusal"`.
#' @param gap Space between adjacent teeth, as a fraction of the mean width.
#' @param arch_gap Space between the arches, as a fraction of a row's height.
#' @param ... Other arguments passed to the layer, such as fixed `colour` or
#'   `linewidth`.
#'
#' @return A ggplot2 layer.
#'
#' @examples
#' if (requireNamespace("ggplot2", quietly = TRUE)) {
#'   charts <- replicate(5L, odontogram_chart(list(
#'     version = "2.22", globals = list(),
#'     teeth = list(`16` = list(caries = list("caries-occlusal")))
#'   )), simplify = FALSE)
#'   prevalence <- cohort_prevalence(charts, "decayed")
#'
#'   library(ggplot2)
#'   ggplot(prevalence, aes(tooth = tooth, fill = prevalence)) +
#'     geom_odontogram() +
#'     coord_odontogram() +
#'     scale_fill_viridis_c(labels = scales::percent) +
#'     theme_void()
#' }
#'
#' @seealso [plot_cohort()], which draws the same thing without ggplot2, and
#'   [plot_chart()] for one patient's findings.
#' @export
geom_odontogram <- function(mapping = NULL, data = NULL, stat = "identity",
                            position = "identity", ...,
                            view = c("front", "occlusal"),
                            gap = 0.08, arch_gap = 0.3,
                            na.rm = FALSE, show.legend = NA,
                            inherit.aes = TRUE) {
  require_ggplot2()
  view <- match.arg(view)
  ggplot2::layer(
    geom = GeomOdontogram, mapping = mapping, data = data, stat = stat,
    position = position, show.legend = show.legend, inherit.aes = inherit.aes,
    params = list(view = view, gap = gap, arch_gap = arch_gap, na.rm = na.rm, ...)
  )
}

#' The arch's own aspect ratio
#'
#' A dental arch stretched to fill a panel is a misleading drawing: the teeth
#' are measured anatomy, and a reader compares their proportions whether or not
#' they mean to. This fixes the ratio, and is [coord_fixed()][ggplot2::coord_fixed]
#' with nothing else to it.
#'
#' @param ... Passed to [ggplot2::coord_fixed()].
#' @return A ggplot2 coordinate system.
#'
#' @examples
#' if (requireNamespace("ggplot2", quietly = TRUE)) {
#'   class(coord_odontogram())
#' }
#'
#' @seealso [geom_odontogram()].
#' @export
coord_odontogram <- function(...) {
  require_ggplot2()
  ggplot2::coord_fixed(ratio = 1, ...)
}

#' Refuse clearly rather than fail obscurely
#' @noRd
require_ggplot2 <- function() {
  if (!requireNamespace("ggplot2", quietly = TRUE)) {
    stop(
      "the ggplot2 layer needs the ggplot2 package.\n",
      "Install it, or use `plot_cohort()` / `plot_chart()`, which draw with ",
      "`grid` and need nothing else.",
      call. = FALSE
    )
  }
  invisible(TRUE)
}

#' Where each tooth sits, and which shapes draw it
#'
#' Computed once per panel and cached by view and spacing: the layout is the
#' same for every panel of a facet, and resolving forty templates per facet
#' would make a faceted figure slow for no reason.
#'
#' @param view `"front"` or `"occlusal"`.
#' @param gap,arch_gap The spacing.
#' @return A list with `teeth`, `drawn`, `width` and `height`.
#' @noRd
arch_outlines <- function(view, gap, arch_gap) {
  key <- sprintf("arch_outlines|%s|%s|%s", view, gap, arch_gap)
  cached <- .spec_cache[[key]]
  if (!is.null(cached)) {
    return(cached)
  }
  blank <- odontogram_chart(list(version = "2.22", globals = list(), teeth = list()))
  grob <- odontogram_grob(blank, view = view, base = FALSE, gap = gap, arch_gap = arch_gap)
  outlines <- lapply(grob$drawn, function(entry) {
    entry$shapes <- Filter(function(s) {
      any(c(s$id, s$layers) %in% PERIO_SILHOUETTE)
    }, entry$shapes)
    entry
  })
  names(outlines) <- grob$teeth$tooth
  layout <- list(
    teeth = grob$teeth,
    drawn = outlines,
    width = max(vapply(outlines, function(e) unname(e$clip[["x"]] + e$clip[["width"]]), numeric(1L))),
    height = max(vapply(outlines, function(e) unname(e$clip[["y"]] + e$clip[["height"]]), numeric(1L)))
  )
  assign(key, layout, envir = .spec_cache)
  layout
}

#' @rdname geom_odontogram
#' @format NULL
#' @usage NULL
#' @export
GeomOdontogram <- NULL

#' Build the ggproto object, once ggplot2 is known to be there
#'
#' Defined at load time rather than at build time, because a package in
#' `Suggests` cannot be relied on to exist when the namespace is byte-compiled.
#' @noRd
make_geom_odontogram <- function() {
  ggplot2::ggproto(
    "GeomOdontogram", ggplot2::Geom,
    required_aes = "tooth",
    default_aes = ggplot2::aes(
      fill = "grey90", colour = "grey40", alpha = NA, linewidth = 0.3
    ),
    draw_key = ggplot2::draw_key_rect,

    setup_data = function(data, params) {
      layout <- arch_outlines(
        params$view %||% "front", params$gap %||% 0.08, params$arch_gap %||% 0.3
      )
      data$tooth <- as.character(data$tooth)
      unknown <- setdiff(data$tooth, names(layout$drawn))
      if (length(unknown)) {
        stop(
          sprintf(
            "no %s drawing for: %s.\nThe `tooth` aesthetic takes FDI numbers.",
            params$view %||% "front", paste(unique(unknown), collapse = ", ")
          ),
          call. = FALSE
        )
      }
      boxes <- do.call(rbind, lapply(data$tooth, function(tooth) {
        clip <- layout$drawn[[tooth]]$clip
        data.frame(
          xmin = unname(clip[["x"]]), xmax = unname(clip[["x"]] + clip[["width"]]),
          # y is NEGATED here and nowhere else. The artwork counts y downwards
          # and a ggplot panel counts it upwards; flipping it in the data means
          # the default scales put the maxilla on top, which is what anyone
          # reading a dental chart expects.
          ymin = unname(-(clip[["y"]] + clip[["height"]])), ymax = unname(-clip[["y"]]),
          row.names = NULL
        )
      }))
      cbind(data, boxes, x = (boxes$xmin + boxes$xmax) / 2, y = (boxes$ymin + boxes$ymax) / 2)
    },

    draw_panel = function(self, data, panel_params, coord,
                          view = "front", gap = 0.08, arch_gap = 0.3, na.rm = FALSE) {
      layout <- arch_outlines(view, gap, arch_gap)
      grobs <- list()
      for (i in seq_len(nrow(data))) {
        entry <- layout$drawn[[data$tooth[[i]]]]
        for (shape in entry$shapes) {
          rings <- lapply(shape$rings, function(ring) {
            frame <- data.frame(x = ring[, "x"], y = -ring[, "y"])
            coord$transform(frame, panel_params)
          })
          points <- do.call(rbind, rings)
          grobs[[length(grobs) + 1L]] <- grid::pathGrob(
            x = points$x, y = points$y,
            id = rep(seq_along(rings), vapply(rings, nrow, integer(1L))),
            rule = "winding", default.units = "native",
            gp = grid::gpar(
              fill = ggplot2::alpha(data$fill[[i]], data$alpha[[i]]),
              col = data$colour[[i]],
              lwd = data$linewidth[[i]] * .pt
            ),
            name = paste0("tooth", data$tooth[[i]])
          )
        }
      }
      if (length(grobs) == 0L) {
        return(grid::nullGrob())
      }
      grid::gTree(children = do.call(grid::gList, grobs), name = "odontogram")
    }
  )
}

#' ggplot2's points-per-millimetre constant
#'
#' `linewidth` is in millimetres and `grid`'s `lwd` is in 1/96 inch; ggplot2
#' calls the ratio `.pt`. Restated here rather than reached for with `:::`.
#' @noRd
.pt <- 72.27 / 25.4

#' @noRd
`%||%` <- function(x, y) if (is.null(x)) y else x
