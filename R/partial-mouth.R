# Partial-mouth periodontal recording protocols.
#
# SOURCED, from Beltran-Aguilar, Eke, Thornton-Evans & Petersen, "Recording
# and surveillance systems for periodontal diseases", Periodontol 2000
# 2012;60(1):40-53, doi:10.1111/j.1600-0757.2012.00446.x:
#
#   * The Ramfjord teeth, named and numbered: "maxillary right first molar
#     (tooth 16), maxillary left central incisor (tooth 11), maxillary left
#     first bicuspid (tooth 24), mandibular left first molar (tooth 36),
#     mandibular right central incisor (tooth 41) and mandibular right first
#     bicuspid (tooth 44)".
#   * The Periodontal Disease Index "originally required measurements to be
#     made on the mesial, buccal, distal and lingual sides, but later it was
#     modified to include just two sites, mesial and mid-buccal".
#   * The US national survey rule: "the examination of all teeth in one
#     maxillary and one mandibular randomly selected quadrant".
#   * NHANES 1999-2004: "only two sites, mesio-buccal and mid-buccal were
#     assessed".
#   * NHANES 2009-2012: "a full periodontal examination of all teeth and six
#     sites".
#
# A CONFLICT INSIDE THAT SOURCE, resolved here and not hidden. The sentence
# above gives the maxillary left central incisor as "tooth 11". In FDI
# notation 11 is the maxillary RIGHT central incisor; the left one is 21. The
# source's tooth NAME and its tooth NUMBER disagree, so one of them is wrong.
# This package follows the name, for a reason internal to the set rather than
# an appeal to another text: the six teeth are diagonally arranged -- upper
# right molar with upper left incisor and premolar, lower left molar with lower
# right incisor and premolar -- and 11 breaks that diagonal while 21 completes
# it. Universal numbering, in which Ramfjord's teeth are #3, #9, #12, #19, #25
# and #28, maps #9 to FDI 21. So 21 is used, and the discrepancy is recorded
# here rather than silently corrected.
#
# NOT SOURCED, and therefore a documented mapping rather than a finding. The
# protocols name sites in words ("mesial", "mid-buccal") while the chart names
# them by code (MB, B, DB, ML, L, DL). Mid-buccal is B and mesio-buccal is MB
# with no ambiguity. "Mesial", unqualified, in the modified Periodontal Disease
# Index is read here as MB, the buccal mesial site, because the same sentence
# pairs it with a buccal site and the index was reduced for speed. A reading
# that took it to mean both MB and ML would record more sites than the
# reduction intended.
#
# WHAT IS DELIBERATELY NOT DONE. The protocols are reproduced as site
# selections, not as disease estimates. This file does not decide which
# protocol is adequate: that is the subject of the literature it cites, and the
# comparison it returns is the evidence, not a verdict.

# The protocol table, as data. Site codes are the chart's own.
.partial_mouth_protocols <- list(
  `nhanes-2009` = list(
    label = "NHANES 2009-2014 full-mouth periodontal examination",
    sites = c("MB", "B", "DB", "ML", "L", "DL"),
    teeth = "all",
    quadrant_rule = "none",
    source = "Beltran-Aguilar et al. 2012; CDC OHXPER codebooks"
  ),
  `nhanes-1999` = list(
    label = "NHANES 1999-2004 partial recording",
    sites = c("MB", "B"),
    teeth = "quadrants",
    quadrant_rule = "one maxillary and one mandibular, randomly selected",
    source = "Beltran-Aguilar et al. 2012"
  ),
  `half-mouth` = list(
    label = "Half-mouth, six sites per tooth",
    sites = c("MB", "B", "DB", "ML", "L", "DL"),
    teeth = "quadrants",
    quadrant_rule = "one maxillary and one mandibular, randomly selected",
    source = "Dowsett et al. 2002; Owens et al. 2003"
  ),
  ramfjord = list(
    label = "Ramfjord index teeth, modified Periodontal Disease Index",
    sites = c("MB", "B"),
    teeth = c("16", "21", "24", "36", "41", "44"),
    quadrant_rule = "none",
    source = "Beltran-Aguilar et al. 2012 (tooth 11/21 conflict resolved)"
  ),
  `ramfjord-full` = list(
    label = "Ramfjord index teeth, original four surfaces",
    sites = c("MB", "B", "DB", "L"),
    teeth = c("16", "21", "24", "36", "41", "44"),
    quadrant_rule = "none",
    source = "Beltran-Aguilar et al. 2012 (tooth 11/21 conflict resolved)"
  ),
  cpi = list(
    label = "WHO Community Periodontal Index index teeth",
    sites = c("MB", "B", "DB", "ML", "L", "DL"),
    teeth = c("17", "16", "11", "26", "27", "47", "46", "31", "36", "37"),
    quadrant_rule = "none",
    source = "WHO Oral Health Surveys, 5th ed., Fig. 7"
  )
)

#' The published partial-mouth recording protocols
#'
#' One row per protocol this package can apply to a chart: which teeth it
#' examines, which of the six sites it records at each, and where the rule
#' comes from.
#'
#' @section Why the protocols differ so much:
#' These are not variations on one examination. A protocol is a trade made
#' under a survey's own constraints -- examiner time, patient fatigue, cost --
#' and each trade loses something different. Two sites per tooth lose the
#' interproximal lingual sites where attachment loss is deepest; index teeth
#' lose whole regions of the mouth. The literature cited in `source` reports
#' that every one of them underestimates prevalence against a full-mouth
#' examination, and by amounts that depend on the protocol, the sites and the
#' severity of disease in the sample.
#'
#' @return A data frame with one row per protocol: `protocol`, `label`,
#'   `teeth` (a comma-separated FDI list, or `all`, or `quadrants` where the
#'   teeth depend on quadrant selection), `sites` (comma-separated site codes),
#'   `sites_per_tooth`, `quadrant_rule` and `source`.
#' @seealso [partial_mouth()], which applies one of them to a chart.
#' @export
#' @examples
#' partial_mouth_protocols()
partial_mouth_protocols <- function() {
  rows <- lapply(names(.partial_mouth_protocols), function(name) {
    spec <- .partial_mouth_protocols[[name]]
    data.frame(
      protocol = name,
      label = spec$label,
      teeth = paste(spec$teeth, collapse = ", "),
      sites = paste(spec$sites, collapse = ", "),
      sites_per_tooth = length(spec$sites),
      quadrant_rule = spec$quadrant_rule,
      stringsAsFactors = FALSE
    )
  })
  out <- do.call(rbind, rows)
  out$source <- vapply(
    .partial_mouth_protocols, function(spec) spec$source, character(1),
    USE.NAMES = FALSE
  )
  out
}

#' The FDI quadrant a tooth belongs to
#' @noRd
tooth_quadrant <- function(tooth) {
  as.integer(substr(as.character(tooth), 1L, 1L))
}

#' Draw one maxillary and one mandibular quadrant
#'
#' Uses `sample()`, so the draw is reproducible under [set.seed()] and the
#' drawn pair is always returned alongside the result. A protocol that
#' randomises and does not say what it drew cannot be checked.
#' @noRd
draw_quadrants <- function() {
  c(sample(c(1L, 2L), 1L), sample(c(3L, 4L), 1L))
}

#' Strip a chart's periodontal readings down to a protocol's sites
#'
#' Only the `perio` block is touched. A partial-mouth protocol governs what a
#' periodontal examiner records, so caries, restorations and tooth status are
#' left exactly as charted; restricting them would answer a question nobody
#' asked.
#' @noRd
restrict_perio <- function(chart, teeth, sites) {
  for (tooth in names(chart$teeth)) {
    record <- chart$teeth[[tooth]]
    if (!is.list(record) || !is.list(record[["perio"]])) next
    if (!tooth %in% teeth) {
      chart$teeth[[tooth]][["perio"]] <- NULL
      next
    }
    perio <- record[["perio"]]
    for (field in c("pd", "gm")) {
      if (is.list(perio[[field]])) {
        keep <- intersect(names(perio[[field]]), sites)
        perio[[field]] <- if (length(keep) > 0L) perio[[field]][keep] else NULL
      }
    }
    for (field in c("bop", "sup")) {
      flagged <- unlist(perio[[field]], use.names = FALSE)
      if (is.character(flagged)) {
        keep <- intersect(flagged, sites)
        perio[[field]] <- if (length(keep) > 0L) as.list(keep) else NULL
      }
    }
    chart$teeth[[tooth]][["perio"]] <- if (length(perio) > 0L) perio else NULL
  }
  chart
}

#' Summary statistics a partial-mouth comparison reports
#'
#' Means and extent scores, the quantities Beck et al. (2006) used to measure
#' the bias of these protocols. `NA` means no site carried a reading, which is
#' not a mean of zero.
#' @noRd
perio_summary_stats <- function(sites) {
  measured <- sites[is.finite(sites$pd), , drop = FALSE]
  n <- nrow(measured)
  extent <- function(column, threshold) {
    if (n == 0L) return(NA_real_)
    100 * sum(measured[[column]] >= threshold, na.rm = TRUE) / n
  }
  stats <- c(
    sites_measured = as.numeric(n),
    teeth_measured = as.numeric(length(unique(measured$tooth))),
    mean_pd = if (n == 0L) NA_real_ else mean(measured$pd),
    max_pd = if (n == 0L) NA_real_ else max(measured$pd),
    mean_cal = if (n == 0L) NA_real_ else mean(measured$cal),
    max_cal = if (n == 0L) NA_real_ else max(measured$cal),
    pct_pd_ge4 = extent("pd", 4),
    pct_pd_ge5 = extent("pd", 5),
    pct_pd_ge6 = extent("pd", 6),
    pct_cal_ge3 = extent("cal", 3),
    pct_cal_ge4 = extent("cal", 4),
    pct_cal_ge5 = extent("cal", 5),
    pct_cal_ge6 = extent("cal", 6)
  )
  stats
}

#' Apply a partial-mouth recording protocol to a chart
#'
#' Takes a full-mouth chart and returns the chart a given survey protocol would
#' have produced, together with what the restriction cost. Every index in this
#' package can then be recomputed on the restricted chart and compared with the
#' same index on the original.
#'
#' This is the inverse of the usual epidemiological problem. A survey measures
#' part of a mouth and must infer the whole; here the whole mouth is known, so
#' the protocol's error can be measured instead of assumed.
#'
#' @section What is restricted, and what is not:
#' Only the `perio` block of each tooth. A partial-mouth protocol governs what
#' a periodontal examiner records, so caries, restorations, tooth status and
#' every other axis are carried over unchanged. A tooth outside the protocol
#' loses its periodontal readings entirely and is therefore reported as
#' unexamined by every periodontal function -- which is exactly what it is, and
#' is not the same as being healthy.
#'
#' @section Randomised quadrants:
#' `nhanes-1999` and `half-mouth` examine "all teeth in one maxillary and one
#' mandibular randomly selected quadrant". Leaving `quadrants` as `NULL` draws
#' that pair with [sample()], so the draw is reproducible under [set.seed()],
#' and the pair drawn is always returned in the result. Pass `quadrants`
#' explicitly to fix it -- for instance `c(1, 3)` for the diagonal selection
#' some studies specify.
#'
#' @section What the bias columns mean:
#' `bias` is the partial estimate minus the full-mouth value, so a negative
#' bias is an underestimate. `relative_bias` expresses that as a percentage of
#' the full-mouth value and is `NA` where the full-mouth value is zero, because
#' a relative error against zero is not a number. Both are properties of this
#' one mouth. Protocol bias is a population quantity: run this over a cohort
#' before concluding anything about a protocol.
#'
#' @param chart An [odontogram_chart()], charted full-mouth.
#' @param protocol One of [partial_mouth_protocols()]`$protocol`.
#' @param quadrants For the quadrant protocols, an integer pair giving one
#'   maxillary (1 or 2) and one mandibular (3 or 4) FDI quadrant. `NULL` draws
#'   one at random.
#' @param third_molars Whether third molars are in scope. The US national
#'   surveys examine 28 teeth, excluding them, so this defaults to `FALSE`.
#'
#' @return A list with:
#'   \describe{
#'     \item{`protocol`, `label`, `source`}{Which protocol was applied.}
#'     \item{`quadrants`}{The quadrant pair used, or `NULL`.}
#'     \item{`teeth`, `sites`}{The FDI teeth and site codes retained.}
#'     \item{`chart`}{The restricted chart, ready for any index.}
#'     \item{`summary`}{A data frame of `statistic`, `full_mouth`, `partial`,
#'       `bias` and `relative_bias`.}
#'   }
#' @references Beltran-Aguilar ED, Eke PI, Thornton-Evans G, Petersen PE.
#'   Recording and surveillance systems for periodontal diseases.
#'   Periodontol 2000. 2012;60(1):40-53. \doi{10.1111/j.1600-0757.2012.00446.x}
#'
#'   Beck JD, Caplan DJ, Preisser JS, Moss K. Reducing the bias of probing
#'   depth and attachment level estimates using random partial-mouth
#'   recording. Community Dent Oral Epidemiol. 2006;34(1):1-10.
#'   \doi{10.1111/j.1600-0528.2006.00252.x}
#'
#'   Dowsett SA, Eckert GJ, Kowolik MJ. The applicability of half-mouth
#'   examination to periodontal disease assessment in untreated adult
#'   populations. J Periodontol. 2002;73(9):975-81.
#'   \doi{10.1902/jop.2002.73.9.975}
#' @seealso [partial_mouth_protocols()] for the protocols as data, and
#'   [extent_severity_index()], which carries its own half-mouth protocol.
#' @export
#' @examples
#' chart <- read_odontogram(
#'   system.file("extdata", "periodontal-record.json", package = "odontogram")
#' )
#'
#' # The Ramfjord teeth, against the mouth they stand in for.
#' restricted <- partial_mouth(chart, "ramfjord")
#' restricted$summary
#'
#' # Any index can be recomputed on the restricted chart.
#' perio_classification(restricted$chart)$stage
#' perio_classification(chart)$stage
partial_mouth <- function(chart,
                          protocol = c("ramfjord", "ramfjord-full",
                                       "nhanes-1999", "nhanes-2009",
                                       "half-mouth", "cpi"),
                          quadrants = NULL,
                          third_molars = FALSE) {
  stop_if_not_chart(chart)
  protocol <- match.arg(protocol)
  stop_if_not_flag(third_molars, "third_molars")
  spec <- .partial_mouth_protocols[[protocol]]

  if (identical(spec$teeth, "quadrants")) {
    if (is.null(quadrants)) {
      quadrants <- draw_quadrants()
    } else {
      quadrants <- as.integer(quadrants)
      if (length(quadrants) != 2L || anyNA(quadrants) ||
          !any(quadrants %in% c(1L, 2L)) || !any(quadrants %in% c(3L, 4L))) {
        stop(
          "`quadrants` must name one maxillary quadrant (1 or 2) and one ",
          "mandibular quadrant (3 or 4).",
          call. = FALSE
        )
      }
    }
    teeth <- fdi_teeth()[tooth_quadrant(fdi_teeth()) %in% quadrants]
  } else {
    quadrants <- NULL
    teeth <- if (identical(spec$teeth, "all")) fdi_teeth() else spec$teeth
  }
  if (!third_molars) {
    teeth <- teeth[!is_third_molar(teeth)]
  }

  full_sites <- odontogram_table(chart, level = "site")
  restricted <- restrict_perio(chart, teeth, spec$sites)
  partial_sites <- odontogram_table(restricted, level = "site")

  full_stats <- perio_summary_stats(full_sites)
  partial_stats <- perio_summary_stats(partial_sites)
  bias <- partial_stats - full_stats
  relative <- ifelse(
    is.finite(full_stats) & full_stats != 0,
    100 * bias / full_stats,
    NA_real_
  )

  list(
    protocol = protocol,
    label = spec$label,
    source = spec$source,
    quadrants = quadrants,
    teeth = teeth,
    sites = spec$sites,
    chart = restricted,
    summary = data.frame(
      statistic = names(full_stats),
      full_mouth = unname(full_stats),
      partial = unname(partial_stats),
      bias = unname(bias),
      relative_bias = unname(relative),
      stringsAsFactors = FALSE
    )
  )
}
