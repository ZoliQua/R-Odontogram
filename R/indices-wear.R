# Tooth wear.
#
# The chart records wear as a CAUSE per site -- what wore the tooth away -- and
# not as a graded depth. That is a deliberate difference from the indices in
# `indices-caries.R` and `indices-perio.R`, and it decides what can honestly be
# reported here: a distribution of causes, not a severity score.
#
# The graded wear indices (Smith & Knight's TWI, the BEWE) need a 0-4 depth per
# surface that the chart does not hold. They are not implemented rather than
# approximated from a cause, because a cause carries no depth at all and any
# mapping from one to the other would be invented here and read as measured.

#' The distribution of tooth wear
#'
#' How many teeth carry each kind of wear, counted separately at the two sites
#' the chart distinguishes: the incisal or occlusal edge, and the cervical
#' margin. They are counted apart because their causes are different -- the edge
#' wears by attrition or erosion, the cervical margin by abrasion, abfraction or
#' erosion -- and a tooth may carry one, the other, or both.
#'
#' @section What this is not:
#' This is a count of CAUSES, not a severity score. The chart records what wore
#' a tooth away and not how deep the loss is, so the graded wear indices -- the
#' Smith & Knight Tooth Wear Index (1984) and the BEWE (Bartlett et al. 2008) --
#' cannot be computed from it and are deliberately absent rather than
#' approximated. Any number this package put on the depth of a lesion whose
#' depth was never recorded would be read as a measurement.
#'
#' @section Which teeth can carry it:
#' The chart offers the wear axes only on a present, natural, unrestored tooth:
#' a crown or a filling replaces the surface that would have worn. The
#' denominator reported here is therefore the teeth eligible to carry wear, not
#' all 32 positions, so the percentages are not diluted by restored teeth that
#' could never have been scored.
#'
#' @param chart An [odontogram_chart()].
#' @param third_molars Whether third molars are in scope.
#'
#' @return A list with `edge` and `cervical`, each a data frame of `wear` and
#'   `teeth` over that axis's published values with `none` dropped, and
#'   `eligible`, the number of teeth that could carry wear. `eligible` is 0 for
#'   a mouth with no such tooth, and the counts are then all zero.
#'
#' @references
#' Smith BGN, Knight JK (1984). An index for measuring the wear of teeth.
#' *British Dental Journal* 156(12), 435-438. \doi{10.1038/sj.bdj.4805394}
#'
#' Bartlett D, Ganss C, Lussi A (2008). Basic Erosive Wear Examination (BEWE): a
#' new scoring system for scientific and clinical needs. *Clinical Oral
#' Investigations* 12(S1), 65-68. \doi{10.1007/s00784-007-0181-5}
#'
#' @examples
#' chart <- read_odontogram(
#'   '{"version":"2.22","globals":{},"teeth":{
#'      "11":{"wearEdge":"attrition"},
#'      "13":{"wearEdge":"erosion","wearCervical":"abrasion"}}}'
#' )
#' tooth_wear_distribution(chart)
#'
#' @export
tooth_wear_distribution <- function(chart, third_molars = TRUE) {
  stop_if_not_chart(chart)

  teeth <- fdi_teeth()
  if (!third_molars) {
    teeth <- teeth[!is_third_molar(teeth)]
  }

  eligible <- character(0L)
  edge <- character(0L)
  cervical <- character(0L)

  for (tooth in teeth) {
    record <- chart$teeth[[tooth]]
    if (!is.list(record)) record <- list()
    if (!wear_eligible(record)) next
    eligible <- c(eligible, tooth)

    for (axis in c("wearEdge", "wearCervical")) {
      value <- json_scalar_chr(record[[axis]])
      if (is.na(value) || identical(value, "none")) next
      if (identical(axis, "wearEdge")) {
        edge <- c(edge, value)
      } else {
        cervical <- c(cervical, value)
      }
    }
  }

  list(
    edge = wear_counts("wearEdge", edge),
    cervical = wear_counts("wearCervical", cervical),
    eligible = length(eligible)
  )
}

#' Whether a tooth can carry charted wear
#'
#' The same gate the chart itself applies: a present natural tooth with no
#' restoration. A crowned or filled tooth has had the surface that would have
#' worn replaced, so it is not merely unworn -- it is not scoreable.
#'
#' @param record A tooth record.
#' @return `TRUE` when the tooth could carry wear.
#' @noRd
wear_eligible <- function(record) {
  selection <- json_scalar_chr(record[["toothSelection"]])
  if (is.na(selection)) selection <- "tooth-base"
  if (!(selection %in% c("tooth-base", "milktooth"))) return(FALSE)

  substrate <- json_scalar_chr(record[["toothSubstrate"]])
  if (!is.na(substrate) && !identical(substrate, "natural")) return(FALSE)

  restoration <- json_scalar_chr(record[["restorationType"]])
  is.na(restoration) || identical(restoration, "none")
}

#' A count per published value of a wear axis
#'
#' The rows come from the axis spec, so every value the axis can take has a row
#' even at a count of zero -- a reader comparing two mouths gets the same shape
#' from both. `none` is dropped: it is the absence of a finding, not a kind of
#' wear.
#'
#' @param axis The axis id.
#' @param observed The values seen, one per affected tooth.
#' @return A data frame of `wear` and `teeth`.
#' @noRd
wear_counts <- function(axis, observed) {
  values <- setdiff(axis_values(axis)[["value"]], "none")
  data.frame(
    wear = values,
    teeth = vapply(values, function(v) sum(observed == v), integer(1L), USE.NAMES = FALSE),
    row.names = NULL,
    stringsAsFactors = FALSE
  )
}
