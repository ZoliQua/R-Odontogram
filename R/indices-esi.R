# The extent and severity index.
#
# SOURCED, from the primary paper's own abstract -- Carlos JP, Wolfe MD,
# Kingman A, "The extent and severity index: a simple method for use in
# epidemiologic studies of periodontal disease", J Clin Periodontol
# 1986;13(5):500-5, doi:10.1111/j.1600-051x.1986.tb01497.x, retrieved through
# PubMed:
#
#   * The index is bivariate: it "is calculated to summarize jointly the extent
#     and the average severity of disease within the group being studied".
#   * It is built on attachment level, not pocket depth: it "uses estimates of
#     attachment level from probing measurements".
#   * Its collection protocol is half-mouth: "14 sites in one maxillary
#     quadrant and 14 in the contralateral mandibular quadrant".
#   * Its purpose is data reduction that keeps information the older indices
#     throw away: the PI, PDI and CPITN "ignore a substantial amount of the
#     information ordinarily available".
#
# RESTING ON SECONDARY SOURCES. The abstract does not state the threshold that
# separates an affected site from an unaffected one, nor the two scores'
# formulas. Secondary descriptions agree on both: the extent score is the
# percentage of examined sites with attachment loss GREATER THAN 1 mm, and the
# severity score is the mean attachment loss per site computed over the
# affected sites alone. That is what is implemented, with the threshold exposed
# as an argument so a reader who finds the primary text can check it and a
# study using another cut can state its own. This is the same category the
# two-tooth exclusion threshold in `indices-cpi.R` falls into, and it is
# recorded for the same reason.
#
# WHAT IS DELIBERATELY NOT DONE. The 14-site half-mouth reduction is not
# applied here. It governs what an examiner COLLECTS, not how a collected
# record is scored -- the same reasoning that keeps the WHO age gate out of
# `cpi_modified()`. Discarding four of a charted tooth's six sites would throw
# away measurements that were taken, and would not make the result conform to
# anything. A caller who wants numbers comparable with the published ESI
# applies the reduction first, with `partial_mouth()`, and the example shows
# that composition.

#' The extent and severity index
#'
#' Two numbers rather than one: how much of the mouth has lost attachment, and
#' how much attachment the affected part has lost. Carlos, Wolfe and Kingman
#' (1986) introduced the pair because a single score cannot tell a mouth with a
#' little loss everywhere from a mouth with severe loss in one region, and the
#' indices of the day could not either.
#'
#' @section Why severity is `NA` and not zero in a healthy mouth:
#' Severity is a mean over the AFFECTED sites. When no site is affected the
#' mean has no terms, and the honest answer is that this mouth has no severity
#' to report -- not that its severity is zero. A zero would place a healthy
#' mouth and a mouth with 1 mm of loss at every site on either side of the same
#' number, and it would drag a population mean towards health in proportion to
#' how many healthy mouths it contained. `extent` in that mouth is a real
#' zero: sites were examined and none was affected.
#'
#' @section The threshold is strict:
#' A site counts as affected when attachment loss is GREATER THAN `threshold`,
#' not equal to it. With the published cut of 1 mm and the millimetre readings
#' a chart holds, that means 2 mm and deeper. The argument exists so that a
#' study using another cut can say so, and so that a reader can check this one.
#'
#' @section What it is computed over:
#' Every charted site with a recorded probing depth, which is the whole mouth
#' when the chart holds a full-mouth examination. The original index reduced
#' the examination to 14 sites in one maxillary and 14 in the contralateral
#' mandibular quadrant; that reduction decides what gets measured, not how the
#' measurements are scored, so it is not applied here. For numbers comparable
#' with the published index, restrict the chart first with [partial_mouth()].
#'
#' @param chart An [odontogram_chart()].
#' @param threshold Attachment loss in millimetres above which a site counts as
#'   affected. The published value is 1.
#' @param third_molars Whether third molars are in scope.
#'
#' @return A named numeric vector: `extent` (percentage of examined sites
#'   affected), `severity` (mean attachment loss in millimetres over the
#'   affected sites, or `NA` when none is), `sites_examined` and
#'   `sites_affected`.
#' @references Carlos JP, Wolfe MD, Kingman A. The extent and severity index: a
#'   simple method for use in epidemiologic studies of periodontal disease.
#'   J Clin Periodontol. 1986;13(5):500-5.
#'   \doi{10.1111/j.1600-051X.1986.tb01497.x}
#' @seealso [perio_classification()] for the 2017 staging of the same chart,
#'   and [partial_mouth()] for the half-mouth reduction the original used.
#' @export
#' @examples
#' chart <- read_odontogram(
#'   system.file("extdata", "periodontal-record.json", package = "odontogram")
#' )
#' extent_severity_index(chart)
#'
#' # Comparable with the published index, which measured two sites per tooth
#' # in one maxillary and one mandibular quadrant.
#' set.seed(1)
#' extent_severity_index(partial_mouth(chart, "nhanes-1999")$chart)
extent_severity_index <- function(chart, threshold = 1, third_molars = TRUE) {
  stop_if_not_chart(chart)
  stop_if_not_flag(third_molars, "third_molars")
  if (!is.numeric(threshold) || length(threshold) != 1L ||
      !is.finite(threshold)) {
    stop("`threshold` must be a single finite number of millimetres.",
         call. = FALSE)
  }

  sites <- perio_sites_table(chart, third_molars = third_molars)
  examined <- nrow(sites)
  affected <- sites[sites$cal > threshold, , drop = FALSE]

  c(
    extent = if (examined == 0L) NA_real_ else 100 * nrow(affected) / examined,
    severity = if (nrow(affected) == 0L) NA_real_ else mean(affected$cal),
    sites_examined = as.numeric(examined),
    sites_affected = as.numeric(nrow(affected))
  )
}
