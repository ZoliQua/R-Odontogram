# The population view.
#
# The same anatomy, used for a different question: not what is wrong with this
# mouth, but which teeth a POPULATION loses, fills or leaves carious. Drawing
# that on the real arch rather than as a bar chart is the point -- caries is
# distributed anatomically (pits and fissures first, then approximal surfaces,
# molars before premolars), and a reader recognises the pattern on a tooth map
# in a way no ordering of 32 bars reproduces.

#' The built-in per-tooth measures
#'
#' Each returns `TRUE`, `FALSE`, or `NA` for "this tooth was not at risk" --
#' and that third value is the whole point. Prevalence of caries among teeth
#' that are not there is not a number anyone wants, so a measure that excludes
#' a tooth from its own denominator says so with `NA` rather than leaving the
#' decision to whoever reads the output.
#'
#' @noRd
COHORT_MEASURES <- list(
  decayed = function(record) {
    if (!tooth_is_present(record)) {
      return(NA)
    }
    surfaces <- record[["caries"]]
    root <- json_scalar_chr(record[["rootCaries"]])
    length(surfaces) > 0L || (!is.na(root) && !identical(root, "none"))
  },
  missing = function(record) {
    # Every charted tooth is in the denominator here: a tooth can only be
    # recorded as missing if somebody looked at where it should have been.
    !tooth_is_present(record)
  },
  filled = function(record) {
    if (!tooth_is_present(record)) {
      return(NA)
    }
    restoration <- json_scalar_chr(record[["restorationType"]])
    length(record[["fillingSurfaces"]]) > 0L ||
      (!is.na(restoration) && !identical(restoration, "none"))
  },
  treated = function(record) {
    if (!tooth_is_present(record)) {
      return(NA)
    }
    restoration <- json_scalar_chr(record[["restorationType"]])
    endo <- json_scalar_chr(record[["endo"]])
    (!is.na(restoration) && !identical(restoration, "none")) ||
      (!is.na(endo) && !identical(endo, "none"))
  }
)

#' Is this tooth in the mouth?
#'
#' An implant is NOT a tooth for these purposes -- it is where a tooth used to
#' be -- but it is also not a missing tooth, because the position has been
#' restored. It is excluded from both sides of a caries measure and counted as
#' missing by the `missing` one, which is the convention the DMFT index uses.
#'
#' @param record A tooth record.
#' @return `TRUE` when a natural tooth is present.
#' @noRd
tooth_is_present <- function(record) {
  selection <- json_scalar_chr(record[["toothSelection"]])
  is.na(selection) || selection %in% c("tooth-base", "milktooth", "no-tooth-after-extraction")
}

#' How often each tooth meets a condition across a cohort
#'
#' Reduces many charts to one number per tooth position: the proportion of the
#' charts in which that tooth met the condition, over the charts in which it
#' was at risk of meeting it.
#'
#' @details
#' The denominator is the part worth reading twice. A measure returns `NA` for
#' a tooth that was not at risk -- caries on a tooth that is not there -- and an
#' `NA` is counted in neither the numerator nor the denominator. So `decayed`
#' is "of the teeth still in the mouth, how many were carious", not "of the
#' positions examined", and the two diverge sharply in an older cohort. The `n`
#' column is reported for exactly this reason: a position with three
#' contributing charts and a position with three hundred must not look alike.
#'
#' @param charts A list of `odontogram_chart` objects, from
#'   [read_odontogram()].
#' @param measure Either the name of a built-in measure -- `"decayed"`,
#'   `"missing"`, `"filled"` or `"treated"` -- or a function taking one tooth
#'   record and returning `TRUE`, `FALSE` or `NA` for "not at risk".
#' @param view `"front"` or `"occlusal"`; decides which positions are reported.
#' @param conf_level The confidence level for the interval on each position's
#'   prevalence.
#'
#' @return A data frame with one row per tooth position: `tooth`, `n` (the
#'   charts that contributed), `k` (how many met the condition), `prevalence`
#'   (`k / n`, `NA` when `n` is zero) and `conf_low`/`conf_high`, the exact
#'   interval around it.
#'
#' @section The interval is the exact one, and that is not pedantry:
#' Each position gets one observation per chart, so within a position the
#' observations really are independent and a binomial interval is exactly
#' right -- the clustering of teeth inside mouths does not bite here, because
#' no mouth contributes twice to the same row.
#'
#' What does bite is the usual approximation. A Wald interval,
#' `p +/- 1.96 * sqrt(p(1 - p) / n)`, has **zero width** at `p = 0` and at
#' `p = 1`, and a tooth position on which nobody had decay is the single
#' commonest result in a caries survey. It would report a prevalence of 0 with
#' no uncertainty from forty patients, which is a stronger claim than forty
#' patients can support. The exact (Clopper-Pearson) interval reported here
#' gives 0 to 0.088 for 0 of 40.
#'
#' Thirty-two positions means thirty-two intervals, so about one or two will
#' exclude the truth at 95% by construction. They are intervals for reading a
#' position, not for picking the worst one out of the arch and testing it.
#'
#' @examples
#' charts <- list(
#'   odontogram_chart(list(version = "2.22", globals = list(),
#'     teeth = list(`16` = list(caries = list("caries-occlusal"))))),
#'   odontogram_chart(list(version = "2.22", globals = list(),
#'     teeth = list(`16` = list(toothSelection = "none"))))
#' )
#' prevalence <- cohort_prevalence(charts, "decayed")
#' prevalence[prevalence$tooth == "16", ]
#'
#' @seealso [plot_cohort()], which draws this on the arch.
#' @export
cohort_prevalence <- function(charts, measure = "decayed", view = c("front", "occlusal"),
                              conf_level = 0.95) {
  view <- match.arg(view)
  if (!is.numeric(conf_level) || length(conf_level) != 1L ||
      is.na(conf_level) || conf_level <= 0 || conf_level >= 1) {
    stop("`conf_level` must be a single number strictly between 0 and 1.", call. = FALSE)
  }
  if (!is.list(charts) || length(charts) == 0L) {
    stop("`charts` must be a non-empty list of `odontogram_chart` objects.", call. = FALSE)
  }
  for (i in seq_along(charts)) {
    if (!is_odontogram_chart(charts[[i]])) {
      stop(
        sprintf("`charts[[%d]]` is not an `odontogram_chart`.", i),
        call. = FALSE
      )
    }
  }
  if (is.character(measure)) {
    if (length(measure) != 1L || !measure %in% names(COHORT_MEASURES)) {
      stop(
        sprintf(
          "`measure` must be a function or one of: %s.",
          paste(names(COHORT_MEASURES), collapse = ", ")
        ),
        call. = FALSE
      )
    }
    measure <- COHORT_MEASURES[[measure]]
  }
  if (!is.function(measure)) {
    stop("`measure` must be a function or the name of a built-in one.", call. = FALSE)
  }

  columns <- arch_columns(view)
  teeth <- c(columns$upper, columns$lower)
  rows <- lapply(teeth, function(tooth) {
    values <- vapply(charts, function(chart) {
      record <- chart$teeth[[tooth]]
      if (is.null(record)) record <- list()
      outcome <- measure(record)
      if (length(outcome) != 1L || !is.logical(outcome)) {
        stop(
          "`measure` must return a single TRUE, FALSE or NA for each tooth.",
          call. = FALSE
        )
      }
      outcome
    }, logical(1L))
    n <- sum(!is.na(values))
    k <- sum(values, na.rm = TRUE)
    interval <- exact_binomial_ci(k, n, conf_level)
    data.frame(
      tooth = tooth, n = n, k = k,
      prevalence = if (n == 0L) NA_real_ else k / n,
      conf_low = interval[[1L]], conf_high = interval[[2L]],
      row.names = NULL, stringsAsFactors = FALSE
    )
  })
  do.call(rbind, rows)
}

#' The default cohort ramp
#'
#' Light where nothing was found, dark where everything was. Deliberately NOT a
#' rainbow: a rainbow makes a reader compare hues, which they cannot do
#' reliably and cannot do at all with the commonest colour vision deficiency,
#' whereas lightness survives both.
#' @noRd
COHORT_PALETTE <- c("#f3f4f5", "#9b2226")

#' A cohort heatmap as a `grid` grob
#'
#' @inheritParams plot_cohort
#' @return A `gTree` of class `odontogram_chart_grob`, as [odontogram_grob()]
#'   returns, carrying the `prevalence` table it drew.
#'
#' @examples
#' charts <- replicate(3L, odontogram_chart(list(
#'   version = "2.22", globals = list(),
#'   teeth = list(`16` = list(caries = list("caries-occlusal")))
#' )), simplify = FALSE)
#' grob <- cohort_grob(charts)
#' grob$prevalence[grob$prevalence$tooth == "16", ]
#'
#' @seealso [plot_cohort()] to draw one directly.
#' @export
cohort_grob <- function(charts,
                        measure = "decayed",
                        view = c("front", "occlusal"),
                        palette = NULL,
                        absent = "#ffffff",
                        gap = 0.08,
                        arch_gap = 0.3) {
  view <- match.arg(view)
  prevalence <- cohort_prevalence(charts, measure, view = view)
  if (is.null(palette)) palette <- COHORT_PALETTE
  if (!is.character(palette) || length(palette) < 2L) {
    stop("`palette` must be two or more colours, light to dark.", call. = FALSE)
  }
  ramp <- grDevices::colorRamp(palette, space = "Lab")
  shade <- function(p) {
    if (is.na(p)) {
      return(absent)
    }
    rgb <- ramp(p)
    grDevices::rgb(rgb[[1L]], rgb[[2L]], rgb[[3L]], maxColorValue = 255)
  }

  # A sound mouth is the backdrop: every position drawn once, as a plain
  # outline, so the colour is the only thing carrying information.
  blank <- odontogram_chart(list(version = "2.22", globals = list(), teeth = list()))
  grob <- odontogram_grob(blank, view = view, base = FALSE, gap = gap, arch_gap = arch_gap)
  by_tooth <- stats::setNames(prevalence$prevalence, prevalence$tooth)
  grob$drawn <- lapply(grob$drawn, function(entry) {
    fill <- shade(by_tooth[[entry$tooth]])
    entry$shapes <- lapply(
      Filter(function(s) any(c(s$id, s$layers) %in% PERIO_SILHOUETTE), entry$shapes),
      function(s) {
        s$fill <- fill
        s$colour <- "#7a858c"
        s$alpha <- 1
        s
      }
    )
    entry
  })
  # Tooth numbers, on the crown side of each column. A clinical chart is read
  # by position; a heatmap is read tooth by tooth, and an unlabelled one makes
  # the reader count molars.
  grob$labels <- do.call(rbind, lapply(seq_len(nrow(grob$teeth)), function(i) {
    entry <- grob$drawn[[i]]
    upper <- identical(grob$teeth$arch[[i]], "upper")
    offset <- 0.05 * entry$clip[["height"]]
    data.frame(
      label = grob$teeth$tooth[[i]],
      x = unname(entry$clip[["x"]] + entry$clip[["width"]] / 2),
      y = unname(if (upper) {
        entry$clip[["y"]] + entry$clip[["height"]] + offset
      } else {
        entry$clip[["y"]] - offset
      }),
      row.names = NULL, stringsAsFactors = FALSE
    )
  }))
  grob$prevalence <- prevalence
  grob$measure <- measure
  grob
}

#' Draw a cohort heatmap on the dental arch
#'
#' Colours each tooth position by how often a condition was found at it across
#' a set of charts -- a population's caries pattern, tooth-loss pattern or
#' restoration pattern, on the arch it actually happened on.
#'
#' @details
#' Read the `n` column of [cohort_prevalence()] alongside the picture. A
#' position where only a handful of charts contributed is drawn in exactly the
#' same ink as one where hundreds did, and in a cohort with much tooth loss the
#' third molars routinely have an order of magnitude fewer. The drawing shows a
#' proportion; it cannot show how well that proportion is estimated.
#'
#' A position no chart put at risk is drawn in `absent` rather than at the
#' pale end of the ramp, because "nobody had caries here" and "nobody had a
#' tooth here" are not the same finding and must not be the same colour.
#'
#' @param charts A list of `odontogram_chart` objects.
#' @param measure The condition to count -- a built-in name or a function; see
#'   [cohort_prevalence()].
#' @param view `"front"` (the default) or `"occlusal"`.
#' @param palette Two or more colours, light to dark, for 0 to 1. The default
#'   ramps lightness rather than hue, which survives colour vision deficiency.
#' @param absent The colour for a position no chart put at risk.
#' @param legend Whether to draw the colour scale.
#' @param gap Space between adjacent teeth, as a fraction of the mean width.
#' @param arch_gap Space between the arches, as a fraction of a row's height.
#'   Wider than a clinical chart's default, to leave room for the tooth numbers
#'   that are printed between the two rows.
#' @param newpage Whether to start a new page before drawing.
#'
#' @return The drawn grob, invisibly, carrying the `prevalence` table.
#'
#' @examples
#' set.seed(1)
#' charts <- lapply(1:40, function(i) {
#'   teeth <- list()
#'   for (tooth in c("16", "26", "36", "46", "11", "21")) {
#'     if (stats::runif(1) < if (substring(tooth, 2L) == "6") 0.6 else 0.1) {
#'       teeth[[tooth]] <- list(caries = list("caries-occlusal"))
#'     }
#'   }
#'   odontogram_chart(list(version = "2.22", globals = list(), teeth = teeth))
#' })
#' \donttest{
#' plot_cohort(charts, "decayed")
#' }
#' head(cohort_prevalence(charts, "decayed"), 3)
#'
#' @seealso [cohort_prevalence()] for the numbers, [plot_chart()] for one
#'   patient, [dmft()] for the whole-mouth index.
#' @export
plot_cohort <- function(charts,
                        measure = "decayed",
                        view = c("front", "occlusal"),
                        palette = NULL,
                        absent = "#ffffff",
                        legend = TRUE,
                        gap = 0.08,
                        arch_gap = 0.3,
                        newpage = TRUE) {
  grob <- cohort_grob(
    charts, measure = measure, view = view, palette = palette,
    absent = absent, gap = gap, arch_gap = arch_gap
  )
  if (isTRUE(newpage)) {
    grid::grid.newpage()
  }
  if (!isTRUE(legend)) {
    grid::grid.draw(grob)
    return(invisible(grob))
  }
  grid::pushViewport(grid::viewport(layout = grid::grid.layout(
    2L, 1L, heights = grid::unit(c(1, 0.12), c("null", "null"))
  )))
  grid::pushViewport(grid::viewport(layout.pos.row = 1L, layout.pos.col = 1L))
  grid::grid.draw(grob)
  grid::popViewport()
  grid::pushViewport(grid::viewport(layout.pos.row = 2L, layout.pos.col = 1L))
  grid::grid.draw(cohort_legend(if (is.null(palette)) COHORT_PALETTE else palette))
  grid::popViewport(2L)
  invisible(grob)
}

#' The colour scale under a cohort heatmap
#'
#' @param palette The ramp's colours.
#' @return A grob.
#' @noRd
cohort_legend <- function(palette) {
  steps <- 100L
  ramp <- grDevices::colorRamp(palette, space = "Lab")
  colours <- vapply(seq(0, 1, length.out = steps), function(p) {
    rgb <- ramp(p)
    grDevices::rgb(rgb[[1L]], rgb[[2L]], rgb[[3L]], maxColorValue = 255)
  }, character(1L))
  grid::gTree(
    children = grid::gList(
      # One raster, not a hundred rectangles: abutting rectangles leave
      # hairline gaps wherever the device rounds their edges apart.
      grid::rasterGrob(
        image = matrix(colours, nrow = 1L),
        x = grid::unit(0.5, "npc"), y = grid::unit(0.6, "npc"),
        width = grid::unit(0.4, "npc"), height = grid::unit(0.35, "npc"),
        interpolate = TRUE, name = "scale"
      ),
      grid::textGrob(
        c("0%", "50%", "100%"),
        x = grid::unit(c(0.3, 0.5, 0.7), "npc"), y = grid::unit(0.25, "npc"),
        gp = grid::gpar(cex = 0.6, col = "#45505a"), name = "ticks"
      )
    ),
    name = "cohort-legend"
  )
}
